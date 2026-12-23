{-# LANGUAGE DeriveGeneric #-}

{- | Small projects and sites on one public machine, from one declaration:
run __on that machine__, as root. "SreBox.MicroDNSZone" serves the names.

* __Projects__ ('sites_projects'): @NAME.'sites_projects_domain'@ goes to a
  container on this machine or to an address it can reach. All of them share
  one wildcard certificate, ordered with a DNS-01 challenge through the
  zone's microdns, and TLS ends in nginx ("Salmon.Builtin.Nodes.Nginx.Edge").
  A name no project has gets a 404, with a valid certificate.
* __Sites__ ('sites_kitchen_sink'): each is a kitchen-sink of its own, which
  holds its key, orders its certificate (TLS-ALPN-01) and renews it while it
  runs. nginx passes its connections on undecrypted
  ('NginxEdge.edge_passthrough').
* __Renewal of the wildcard__: a daily timer applies the 'Renew' part of the
  declaration again (the certificate's check, and nginx restarted when the
  certificate changed).

__The certificate authority is part of every certificate's path__, so going
from Let's Encrypt's staging to production orders a new certificate and
coming back finds the old one. kitchen-sink's state is split the same way:
it would otherwise keep a staging certificate until its renewal.

__@run down@ keeps the state directory__: account keys, keys and
certificates. A teardown followed by a turnup orders nothing, which matters
because Let's Encrypt limits the certificates of a whole registered domain.

One project or site is taken away with 'Only' its name and @run down@, then
by applying the declaration without it.
-}
module SreBox.PublicSites (
    -- * Declaration
    SitesSpec (..),
    DnsApi (..),
    Project (..),
    Backend (..),
    ContainerProject (..),
    Site (..),
    Directive (..),
    problems,

    -- * Pure parts
    directoryUrl,
    projectName,
    edgeConfigOf,
    containerOf,
    siteStart,
    siteUnit,
    siteStateDir,
    certificatePath,
    renewalJob,
    renewalDirectivePath,
    binaryPath,

    -- * Nodes
    Report (..),
    sitesOp,

    -- * The binary
    main,
) where

import Control.Exception (throwIO)
import Data.Aeson (FromJSON (..), ToJSON (..))
import qualified Data.Aeson as Aeson
import qualified Data.ByteString.Lazy as LByteString
import qualified Data.Char as Char
import Data.List (group, sort)
import Data.Maybe (isNothing)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import GHC.Generics (Generic)
import Options.Applicative (command, fullDesc, header, helper, info, long, metavar, optional, progDesc, strOption, subparser, (<**>))
import qualified Options.Applicative as Options
import Options.Generic (ParseRecord (..))
import System.Directory (createDirectoryIfMissing)
import System.FilePath (isAbsolute, takeDirectory, (</>))
import System.Posix.Files (setFileMode)

import qualified Salmon.Builtin.CommandLine as CLI
import Salmon.Builtin.Extension
import qualified Salmon.Builtin.Nodes.Acme as Acme
import qualified Salmon.Builtin.Nodes.Certificates as Certs
import qualified Salmon.Builtin.Nodes.Debian.OS as Debian
import Salmon.Builtin.Nodes.Debian.Package (Package (..), deb, packagesKept)
import qualified Salmon.Builtin.Nodes.Filesystem as FS
import qualified Salmon.Builtin.Nodes.Keys as Keys
import Salmon.Builtin.Nodes.Nginx (Upstream (..))
import qualified Salmon.Builtin.Nodes.Nginx.Edge as NginxEdge
import qualified Salmon.Builtin.Nodes.Podman as Podman
import qualified Salmon.Builtin.Nodes.Podman.Quadlet as Quadlet
import qualified Salmon.Builtin.Nodes.Readiness as Readiness
import qualified Salmon.Builtin.Nodes.Systemd as Systemd
import qualified Salmon.Builtin.Nodes.Systemd.Job as Job
import qualified Salmon.Builtin.Nodes.Ufw as Ufw
import Salmon.Op.Configure (Configure (..))
import Salmon.Op.OpGraph (inject)
import Salmon.Op.Ref (mkRef)
import Salmon.Op.Track (Track (..))
import Salmon.Reporter

import SreBox.CertSigning (AcmeConfig (..), CsrNames (..), acmeSignWith)
import qualified SreBox.CertSigning as CertSigning
import SreBox.DnsFanout (parseIPv4, renderIPv4)
import SreBox.MicroDNS (MicroDNSConfig (..))
import SreBox.TunnelEdge (postTxtLoopback)

-------------------------------------------------------------------------------
data Report
    = RunSystemd !Systemd.Report
    | RunSign !CertSigning.Report
    | RunUfw !Ufw.Report
    deriving (Show)

-------------------------------------------------------------------------------

data SitesSpec
    = SitesSpec
    { sites_address :: Text
    -- ^ the machine's public IPv4 address, for the firewall rules
    , sites_state_dir :: FilePath
    -- ^ keys, certificates and kitchen-sink's state: kept by @run down@
    , sites_run_dir :: FilePath
    -- ^ copies of the binaries, and the renewal's directive
    , sites_dns :: DnsApi
    , sites_projects_domain :: Text
    -- ^ e.g. @proj.lab.example.org@; the zone must answer for the names under it
    , sites_projects_ca :: Text
    -- ^ @letsencrypt@, @letsencrypt-staging@ or the URL of an ACME directory
    , sites_projects :: [Project]
    , sites_kitchen_sink_bin :: Maybe FilePath
    -- ^ a kitchen-sink on the machine (0.2 or later); needed with a site
    , sites_kitchen_sink :: [Site]
    , sites_ufw :: Bool
    -- ^ allow ports 80 and 443 on the address in ufw, which must be installed
    }
    deriving (Eq, Show, Generic)

-- | The registration API of the microdns that serves the zone, on 127.0.0.1.
data DnsApi
    = DnsApi
    { dns_zone :: Text
    , dns_port :: Int
    , dns_certificate :: FilePath
    , dns_secret :: FilePath
    }
    deriving (Eq, Show, Generic)

data Project
    = Project
    { project_name :: Text
    -- ^ one label
    , project_backend :: Backend
    }
    deriving (Eq, Show, Generic)

data Backend
    = -- | somewhere this machine reaches: a loopback port, a tunnel address
      At Text Int
    | InContainer ContainerProject
    deriving (Eq, Show, Generic)

data ContainerProject
    = ContainerProject
    { container_image :: Text
    -- ^ best by digest: a tag that moves is not noticed
    , container_port :: Int
    , container_loopback_port :: Int
    -- ^ published on 127.0.0.1 only
    , container_args :: [Text]
    , container_hardened :: Bool
    -- ^ 'Quadlet.hardened': no capability, a read-only image. An image whose
    -- program changes user at start (the stock nginx) needs 'False'.
    }
    deriving (Eq, Show, Generic)

data Site
    = Site
    { site_name :: Text
    -- ^ the whole name
    , site_source :: FilePath
    -- ^ kitchen-sink's source directory on the machine, outside @\/home@
    , site_port :: Int
    -- ^ a local port. kitchen-sink listens on every address: a firewall must
    -- drop it from outside.
    , site_ca :: Text
    -- ^ as 'sites_projects_ca'
    }
    deriving (Eq, Show, Generic)

instance FromJSON SitesSpec where parseJSON = Aeson.genericParseJSON (options 6)
instance ToJSON SitesSpec where toJSON = Aeson.genericToJSON (options 6)
instance FromJSON DnsApi where parseJSON = Aeson.genericParseJSON (options 4)
instance ToJSON DnsApi where toJSON = Aeson.genericToJSON (options 4)
instance FromJSON Project where parseJSON = Aeson.genericParseJSON (options 8)
instance ToJSON Project where toJSON = Aeson.genericToJSON (options 8)
instance FromJSON ContainerProject where parseJSON = Aeson.genericParseJSON (options 10)
instance ToJSON ContainerProject where toJSON = Aeson.genericToJSON (options 10)
instance FromJSON Site where parseJSON = Aeson.genericParseJSON (options 5)
instance ToJSON Site where toJSON = Aeson.genericToJSON (options 5)

-- | @{"at": {"host": H, "port": P}}@ or @{"container": {...}}@.
instance FromJSON Backend where
    parseJSON = Aeson.withObject "backend" $ \o -> do
        at <- o Aeson..:? "at"
        inside <- o Aeson..:? "container"
        case (at, inside, length o) of
            (Just a, Nothing, 1) -> Aeson.withObject "at" (\u -> At <$> u Aeson..: "host" <*> u Aeson..: "port") a
            (Nothing, Just c, 1) -> pure (InContainer c)
            _ -> fail "a backend is either \"at\" or \"container\""

instance ToJSON Backend where
    toJSON (At h p) = Aeson.object ["at" Aeson..= Aeson.object ["host" Aeson..= h, "port" Aeson..= p]]
    toJSON (InContainer c) = Aeson.object ["container" Aeson..= c]

options :: Int -> Aeson.Options
options n = Aeson.defaultOptions{Aeson.fieldLabelModifier = drop n, Aeson.rejectUnknownFields = True, Aeson.omitNothingFields = True}

-- | What the binary is given on its standard input.
data Directive
    = -- | everything
      Apply SitesSpec
    | -- | the wildcard certificate and nginx: what the daily timer applies
      Renew SitesSpec
    | -- | one project's or one site's own nodes, to take it away
      Only Text SitesSpec
    deriving (Eq, Show, Generic)

instance FromJSON Directive
instance ToJSON Directive

-------------------------------------------------------------------------------

-- | What is wrong with a declaration; empty when it can be applied.
problems :: SitesSpec -> [Text]
problems s =
    mconcat
        [ [quoted s.sites_address <> " is not an IPv4 address" | (renderIPv4 <$> parseIPv4 s.sites_address) /= Just s.sites_address]
        , ["the " <> what <> "'s path must be absolute, without a colon or a space" | (what, p) <- paths, not (plainPath p)]
        , [quoted s.sites_projects_domain <> " is not under the zone " <> s.sites_dns.dns_zone | isNothing (challengeLeaf s)]
        , [quoted ca <> " is not letsencrypt, letsencrypt-staging or an https:// URL ending in /directory" | ca <- s.sites_projects_ca : map (.site_ca) s.sites_kitchen_sink, isNothing (directoryUrl ca)]
        , ["project " <> quoted p.project_name <> " is not one lowercase label" | p <- s.sites_projects, Text.any (== '.') p.project_name]
        , ["port " <> tshow n <> " is taken by nginx or microdns, is declared twice, or is not a port" | n <- badPorts]
        , ["container of " <> quoted p.project_name <> " listens on port " <> tshow c.container_port <> ", which is not a port" | p <- s.sites_projects, InContainer c <- [p.project_backend], not (port c.container_port)]
        , ["a site needs the path of a kitchen-sink binary" | not (null s.sites_kitchen_sink), isNothing s.sites_kitchen_sink_bin]
        , NginxEdge.validate (edgeConfigOf s)
        ]
  where
    quoted t = "\"" <> t <> "\""
    port n = n >= 1 && n <= 65535
    paths :: [(Text, FilePath)]
    paths =
        [ ("state directory", s.sites_state_dir)
        , ("run directory", s.sites_run_dir)
        , ("DNS API certificate", s.sites_dns.dns_certificate)
        , ("DNS API secret", s.sites_dns.dns_secret)
        ]
            <> [("kitchen-sink binary", b) | Just b <- [s.sites_kitchen_sink_bin]]
            <> [("source of " <> site.site_name, site.site_source) | site <- s.sites_kitchen_sink]
    plainPath p = isAbsolute p && not (any (\c -> Char.isSpace c || c == ':') p)
    localPorts = [c.container_loopback_port | Project _ (InContainer c) <- s.sites_projects] <> map (.site_port) s.sites_kitchen_sink
    reserved = [53, 80, 443, s.sites_dns.dns_port, fst loopbackPorts, snd loopbackPorts]
    badPorts = [n | n <- localPorts, not (port n) || n `elem` reserved] <> [n | (n : _ : _) <- group (sort localPorts)]

tshow :: (Show a) => a -> Text
tshow = Text.pack . show

-- | The base URL "Salmon.Builtin.Nodes.Acme" appends @directory@ to.
directoryUrl :: Text -> Maybe Text
directoryUrl ca = case ca of
    "letsencrypt" -> Just "https://acme-v02.api.letsencrypt.org/"
    "letsencrypt-staging" -> Just "https://acme-staging-v02.api.letsencrypt.org/"
    _
        | "https://" `Text.isPrefixOf` ca
        , not (Text.any Char.isSpace ca) ->
            Text.stripSuffix "directory" ca
        | otherwise -> Nothing

-- | One directory name per certificate authority.
caLabel :: Text -> FilePath
caLabel = Text.unpack . Text.map (\c -> if Char.isAsciiLower c || Char.isDigit c || c `elem` (".-" :: String) then c else '_') . stripped
  where
    stripped t = maybe t id (Text.stripPrefix "https://" t)

{- | Where the wildcard's proof goes, under the zone's apex:
@_acme-challenge.proj@ for @*.proj.lab.example.org@ in @lab.example.org@.
-}
challengeLeaf :: SitesSpec -> Maybe Text
challengeLeaf s
    | s.sites_projects_domain == s.sites_dns.dns_zone = Just "_acme-challenge"
    | otherwise = ("_acme-challenge." <>) <$> Text.stripSuffix ("." <> s.sites_dns.dns_zone) s.sites_projects_domain

projectName :: SitesSpec -> Project -> Text
projectName s p = p.project_name <> "." <> s.sites_projects_domain

-------------------------------------------------------------------------------

certDir :: SitesSpec -> FilePath
certDir s = s.sites_state_dir </> "projects" </> caLabel s.sites_projects_ca

-- | The wildcard's chain, leaf first.
certificatePath :: SitesSpec -> FilePath
certificatePath s = certDir s </> "cert" </> "wildcard.pem"

wildcardKey :: SitesSpec -> Certs.Key
wildcardKey s = Certs.Key Certs.RSA2048 (certDir s </> "key") "wildcard.key"

accountKey :: SitesSpec -> Keys.JWKKeyPair
accountKey s = Keys.JWKKeyPair Keys.RSA2048 (certDir s </> "account") "account.jwk"

loopbackPorts :: (Int, Int)
loopbackPorts = (8443, 8442)

edgeConfigOf :: SitesSpec -> NginxEdge.EdgeConfig
edgeConfigOf s =
    (NginxEdge.edgeConfig (NginxEdge.EdgeTls (certificatePath s) (Certs.keyPath (wildcardKey s))) (map route s.sites_projects))
        { NginxEdge.edge_passthrough =
            [NginxEdge.Passthrough site.site_name (Upstream "127.0.0.1" site.site_port) | site <- s.sites_kitchen_sink]
        , NginxEdge.edge_loopback_ports = loopbackPorts
        , NginxEdge.edge_unknown_name = Just "404: no project has this name."
        }
  where
    route p = NginxEdge.Route (projectName s p) (upstream p.project_backend) Nothing
    upstream (At h n) = Upstream h n
    upstream (InContainer c) = Upstream "127.0.0.1" c.container_loopback_port

containerOf :: Project -> ContainerProject -> Quadlet.Container
containerOf p c =
    (if c.container_hardened then Quadlet.hardened else id) $
        (Quadlet.container (Podman.ContainerName ("project-" <> p.project_name)) c.container_image)
            { Quadlet.containerExec = c.container_args
            , Quadlet.containerPorts = [Podman.PortMapping ("127.0.0.1:" <> tshow c.container_loopback_port) (tshow c.container_port) Podman.TCPPort]
            , Quadlet.containerReady = Just (Quadlet.readyWhen (Readiness.ProbeTcp "127.0.0.1" c.container_loopback_port) 60)
            }

-------------------------------------------------------------------------------

binaryPath, kitchenSinkPath, renewalDirectivePath :: SitesSpec -> FilePath
binaryPath s = s.sites_run_dir </> "bin" </> "salmon-sites"
kitchenSinkPath s = s.sites_run_dir </> "bin" </> "kitchen-sink"
renewalDirectivePath s = s.sites_run_dir </> "renewal" </> "renew.json" -- not beside bin: each directory is one node's to remove

siteUnit :: Site -> Systemd.UnitTarget
siteUnit site = "salmon-site-" <> site.site_name <> ".service"

-- | kitchen-sink's account key, key and certificate for a site.
siteStateDir :: SitesSpec -> Site -> FilePath
siteStateDir s site = siteDir s site </> caLabel site.site_ca

siteDir :: SitesSpec -> Site -> FilePath
siteDir s site = s.sites_state_dir </> "sites" </> Text.unpack site.site_name

{- | No contact: Let's Encrypt sends no expiry mail any more, and an address
would be registered with it.
-}
siteStart :: SitesSpec -> Site -> Systemd.Start
siteStart s site =
    Systemd.Start
        (kitchenSinkPath s)
        [ "serve"
        , "--srcDir"
        , Text.pack site.site_source
        , "--servMode"
        , "SERVE"
        , "--httpsPort"
        , tshow site.site_port
        , "--acmeDomain"
        , site.site_name
        , "--acmeDirectory"
        , site.site_ca
        , "--acmeStateDir"
        , Text.pack (siteStateDir s site)
        ]

{- | Root without a capability: it reads and writes root's files, and only
under its state directory.
-}
siteConfig :: SitesSpec -> Site -> Systemd.Config
siteConfig s site = Systemd.Config Systemd.System "/etc/systemd/system" (siteUnit site) unit svc (Systemd.Install "multi-user.target")
  where
    unit = Systemd.Unit ("kitchen-sink for " <> site.site_name <> " (from Salmon)") "network-online.target"
    svc = Systemd.Service Systemd.Simple "root" "root" "0077" (siteStart s site) Systemd.OnFailure Systemd.Process (siteDir s site) hardening
    hardening =
        Systemd.noHardening
            { Systemd.harden_protect_system = Just Systemd.ProtectStrict
            , Systemd.harden_protect_home = True
            , Systemd.harden_private_tmp = True
            , Systemd.harden_no_new_privileges = True
            , Systemd.harden_read_write_paths = [siteDir s site]
            , Systemd.harden_capability_bounding_set = Just []
            , Systemd.harden_restrict_address_families = ["AF_INET", "AF_INET6", "AF_UNIX"]
            }

{- | @run up@ with the 'Renew' directive, by the binary's copy. The shell only
opens the directive as standard input; the paths are its arguments.
-}
renewalJob :: SitesSpec -> Job.Job
renewalJob s =
    (Job.job "salmon-sites-renew" ["/bin/sh", "-c", "exec \"$1\" run up < \"$2\"", "sh", Text.pack (binaryPath s), Text.pack (renewalDirectivePath s)])
        { Job.jobDescription = "renews the certificate of *." <> s.sites_projects_domain <> " when it is due (salmon)"
        , Job.jobAfter = ["network-online.target"]
        , Job.jobTimeout = Just 900
        }

-------------------------------------------------------------------------------

-- | A declaration 'problems' objects to becomes one node that throws them.
sitesOp :: Reporter Report -> Directive -> Op
sitesOp r directive = case directive of
    Apply s -> checked s $ op "public-sites" (deps (everything s)) (named s ("everything" :: Text))
    Renew s -> checked s $ op "public-sites-renewal" (deps [front r s]) (named s ("renewal" :: Text))
    Only name s -> checked s $ case [projectContainer r p c | p@(Project n (InContainer c)) <- s.sites_projects, n == name] <> [siteService r s site | site <- s.sites_kitchen_sink, site.site_name == name] of
        [] -> refused s [name <> " is neither a project in a container nor a site"]
        ops -> fmap (fmap (keepShared s)) (op "public-sites-one" (deps ops) (named s name))
  where
    named :: SitesSpec -> Text -> Extension -> Extension
    named s part ext =
        ext
            { help = "public sites on " <> s.sites_address <> ": " <> part
            , notes = ["run down keeps " <> Text.pack s.sites_state_dir]
            , ref = mkRef "public-sites" (s.sites_projects_domain, part)
            }

    checked :: SitesSpec -> Op -> Op
    checked s o = case problems s of
        [] -> packagesKept (keepingState s o)
        ps -> refused s ps

    refused :: SitesSpec -> [Text] -> Op
    refused s ps =
        op "public-sites-refused" nodeps $ \actions ->
            actions
                { help = "refuses an invalid declaration of public sites"
                , notes = ps
                , ref = mkRef "public-sites" (s.sites_projects_domain, "refused" :: Text)
                , up = throwIO (userError (Text.unpack (Text.intercalate "; " ps)))
                }

    everything :: SitesSpec -> [Op]
    everything s =
        [renewal s, front r s]
            <> [projectContainer r p c | p@(Project _ (InContainer c)) <- s.sites_projects]
            -- the first start orders a certificate, whose proof comes through nginx
            <> [siteService r s site `inject` op "public-sites-reachable" (deps [front r s]) (\a -> a{ref = mkRef "public-sites-reachable" s.sites_projects_domain}) | site <- s.sites_kitchen_sink]

    renewal :: SitesSpec -> Op
    renewal s =
        Job.scheduledJob (contramap RunSystemd r) ignoreTrack (Track (const (prerequisites s))) (renewalJob s) [Job.OnCalendar "*-*-* 04:20:00"]
    prerequisites s =
        op "public-sites-renewal-files" (deps [copyOf "/proc/self/exe" (binaryPath s), directiveFile s, front r s]) $ \a ->
            a{ref = mkRef "public-sites-renewal-files" s.sites_run_dir}
    directiveFile s = FS.filecontents (FS.FileContents (renewalDirectivePath s) (Text.decodeUtf8 (LByteString.toStrict (Aeson.encode (Renew s)))))

copyOf :: FilePath -> FilePath -> Op
copyOf = FS.fileCopyWith FS.noOwnership{FS.ownershipMode = Just 0o755}

-- | The certificate, nginx and the firewall.
front :: Reporter Report -> SitesSpec -> Op
front r s =
    op "public-sites-front" (deps (proxy : firewall)) $ \actions ->
        actions{ref = mkRef "public-sites-front" s.sites_projects_domain}
  where
    proxy =
        NginxEdge.setupFresh
            (contramap RunSystemd r)
            ignoreTrack
            Debian.nginx
            (Track (const (op "public-sites-front-files" (deps (privateState s : certificate : streamModule)) id)))
            (edgeConfigOf s)

    -- a package of its own on Debian and Ubuntu
    streamModule = [deb (Package "libnginx-mod-stream") | not (null s.sites_kitchen_sink)]

    certificate =
        acmeSignWith (contramap RunSign r) Debian.openssl CommonNameAndSAN acme ignoreTrack (domain, maybe "" id (challengeLeaf s))
    domain = Certs.Domain ("*." <> s.sites_projects_domain)
    acme =
        AcmeConfig
            { acme_cfg_account = Acme.Account (maybe "" id (directoryUrl s.sites_projects_ca)) (accountKey s) (Acme.Email "")
            , acme_cfg_pemPath = const (certificatePath s)
            , acme_cfg_csr = \d -> Certs.SigningRequest d (wildcardKey s) (certDir s </> "csr") "wildcard.csr"
            , acme_cfg_dns = dns
            , acme_cfg_renewal = Acme.defaultRenewalWindow
            }
    api = s.sites_dns
    -- only 'microdns_cfg_postTxt' is used by an order: the zone is another
    -- declaration's
    dns =
        MicroDNSConfig
            { microdns_cfg_domainName = api.dns_zone
            , microdns_cfg_apex = api.dns_zone <> "."
            , microdns_cfg_portnum = api.dns_port
            , microdns_cfg_postTxt = postTxtLoopback api.dns_certificate api.dns_secret api.dns_port
            , microdns_cfg_key = wildcardKey s
            , microdns_cfg_pemPath = api.dns_certificate
            , microdns_cfg_secretPath = api.dns_secret
            , microdns_cfg_selfCsr = Certs.SigningRequest domain (wildcardKey s) (certDir s </> "csr") "unused.csr"
            , microdns_cfg_zonefileContents = ""
            }

    firewall =
        [ Ufw.allow (contramap RunUfw r) ignoreTrack (Ufw.Allow s.sites_address n Ufw.Tcp ("salmon sites " <> s.sites_projects_domain))
        | s.sites_ufw
        , n <- [80, 443]
        ]

projectContainer :: Reporter Report -> Project -> ContainerProject -> Op
projectContainer r p c =
    Quadlet.quadletContainer (contramap RunSystemd r) ignoreTrack (Track (const (deb (Package "podman")))) (containerOf p c)

{- | One site taken away leaves the binary every site runs, and the renewal
job's beside it.
-}
keepShared :: SitesSpec -> Extension -> Extension
keepShared s ext
    | ext.ref `elem` shared = ext{down = pure (), notes = ext.notes <> ["kept by run down: shared"]}
    | otherwise = ext
  where
    shared =
        mkRef "directory" (takeDirectory (kitchenSinkPath s))
            : [mkRef "file-copy" (b, kitchenSinkPath s) | Just b <- [s.sites_kitchen_sink_bin]]

siteService :: Reporter Report -> SitesSpec -> Site -> Op
siteService r s site =
    Readiness.waitUntil (Readiness.untilProbe ("site " <> site.site_name) (Readiness.ProbeTcp "127.0.0.1" site.site_port) 60)
        `inject` Systemd.systemdServiceWatchingFresh Systemd.PlainDigest [kitchenSinkPath s] (contramap RunSystemd r) ignoreTrack files (siteConfig s site)
  where
    files = Track (const (op "public-site-files" (deps (privateState s : stateDir : [copyOf b (kitchenSinkPath s) | Just b <- [s.sites_kitchen_sink_bin]])) (\a -> a{ref = mkRef "public-site-files" site.site_name})))
    stateDir = FS.dirWith FS.noOwnership{FS.ownershipMode = Just 0o700} (FS.Directory (siteDir s site))

{- | The state directory, open to root alone: the ACME account's key is
written under the process's umask.
-}
privateState :: SitesSpec -> Op
privateState s = FS.dirWith FS.noOwnership{FS.ownershipMode = Just 0o700} (FS.Directory s.sites_state_dir)

{- | Everything under the state directory without its @down@: what is there
costs an order to make again. The state directory is made, private, before
any directory in it ('privateState' is in no order with them).
-}
keepingState :: SitesSpec -> Op -> Op
keepingState s = fmap (fmap keep)
  where
    kept =
        [ mkRef kind d
        | d <-
            [s.sites_state_dir, certDir s </> "key", certDir s </> "csr", certDir s </> "account", takeDirectory (certificatePath s)]
                <> map (siteDir s) s.sites_kitchen_sink
        , kind <- ["directory", "retained-directory"]
        ]
    keep :: Extension -> Extension
    keep ext
        | ext.ref `elem` kept =
            ext
                { up = createDirectoryIfMissing True s.sites_state_dir >> setFileMode s.sites_state_dir 0o700 >> ext.up
                , down = pure ()
                , notes = ext.notes <> ["kept by run down"]
                }
        | otherwise = ext

-------------------------------------------------------------------------------

data Seed = Seed FilePath (Maybe Text)
    deriving (Eq, Show)

instance ParseRecord Seed where
    parseRecord = subparser (command "sites" (info seed (progDesc "every project and site of a file, or one of them"))) <**> helper
      where
        seed =
            Seed
                <$> strOption (long "file" <> metavar "PATH" <> Options.help "the declaration, JSON")
                <*> optional (strOption (long "only" <> metavar "NAME" <> Options.help "one project's container or one site's service, to take it away with run down"))

{- | @salmon-sites config sites --file sites.json | sudo salmon-sites run up@,
on the machine.
-}
main :: IO ()
main = do
    cmd <- CLI.parseCommandLine (info parseRecord (fullDesc <> progDesc "Small projects and kitchen-sink sites on this machine (run up as root)" <> header "salmon-sites"))
    CLI.execCommandOrSeed reportPrint configure (Track (sitesOp reportPrint)) cmd

configure :: Configure IO Seed Directive
configure = Configure $ \(Seed path only) -> do
    s <- either (fail . ((path <> ": ") <>)) pure =<< Aeson.eitherDecodeFileStrict path
    case problems s of
        [] -> pure (maybe (Apply s) (`Only` s) only)
        ps -> fail (Text.unpack (Text.intercalate "; " ps))
