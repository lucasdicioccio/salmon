{-# LANGUAGE DeriveGeneric #-}

{- | Small projects and sites on one public machine, from one declaration:
run __on that machine__, as root. "SreBox.MicroDNSZone" serves the names.

* __Projects__ ('sites_projects'): @NAME.'sites_projects_domain'@ goes to a
  container on this machine, to an address it can reach, or to a sign-in
  front ("SreBox.SsoFront") before either. All of them share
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
* __A tunnel__ ('sites_tunnel', optional): a WireGuard hub
  ("SreBox.WireGuardMesh") that machines without a public address dial, so a
  project can be on one of them ("SreBox.TunnelledApp" is their side). The
  hub answers what the projects ask and accepts nothing new from a spoke.
  The interface is not kept over a reboot by itself: with a tunnel, the
  renewal's timer also fires after a boot and puts it back.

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
    SignIn (..),
    Hub (..),
    Spoke (..),
    Site (..),
    Directive (..),
    problems,

    -- * Pure parts
    directoryUrl,
    projectName,
    edgeConfigOf,
    containerOf,
    frontOf,
    signInSecrets,
    signInAllowList,
    addressList,
    usableSecret,
    hubHost,
    hubKeyPath,
    overlapping,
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
import qualified Data.ByteString.Char8 as ByteString
import qualified Data.ByteString.Lazy as LByteString
import qualified Data.Char as Char
import Data.List (group, sort)
import Data.Maybe (isJust, isNothing)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import GHC.Generics (Generic)
import Options.Applicative (command, fullDesc, header, helper, info, long, metavar, optional, progDesc, strOption, subparser, (<**>))
import qualified Options.Applicative as Options
import Options.Generic (ParseRecord (..))
import System.Directory (createDirectoryIfMissing)
import System.Exit (ExitCode (..))
import System.FilePath (isAbsolute, takeDirectory, (</>))
import System.Posix.Files (setFileMode)
import System.Process.ByteString (readCreateProcessWithExitCode)
import System.Process.ListLike (proc)

import Salmon.Actions.UpDown (CheckResult (..))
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
import qualified Salmon.Builtin.Nodes.Secrets as Secrets
import qualified Salmon.Builtin.Nodes.Systemd as Systemd
import qualified Salmon.Builtin.Nodes.Systemd.Job as Job
import qualified Salmon.Builtin.Nodes.Ufw as Ufw
import qualified Salmon.Builtin.Nodes.WireGuard as WG
import Salmon.Op.Configure (Configure (..))
import Salmon.Op.OpGraph (inject)
import Salmon.Op.Ref (mkRef)
import Salmon.Op.Track (Track (..))
import Salmon.Reporter

import SreBox.CertSigning (AcmeConfig (..), CsrNames (..), acmeSignWith)
import qualified SreBox.CertSigning as CertSigning
import SreBox.DnsFanout (parseIPv4, renderIPv4)
import SreBox.MicroDNS (MicroDNSConfig (..))
import qualified SreBox.SsoFront as Sso
import SreBox.TunnelEdge (postTxtLoopback)
import SreBox.TunnelKitJoin (isWireGuardKey)
import SreBox.TunnelledApp (TunnelledApp)
import qualified SreBox.TunnelledApp as TunnelledApp
import SreBox.WireGuardMesh (Binaries (..))
import qualified SreBox.WireGuardMesh as Mesh

-------------------------------------------------------------------------------
data Report
    = RunSystemd !Systemd.Report
    | RunSign !CertSigning.Report
    | RunUfw !Ufw.Report
    | RunSecrets !Secrets.Report
    | RunMesh !Mesh.Report
    | RunPeers !WG.Report
    | RunApp !TunnelledApp.Report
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
    -- (and the tunnel's port, with a tunnel)
    , sites_tunnel :: Maybe Hub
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
    | -- | somewhere this machine reaches, for who signs in and is allowed
      BehindSignIn SignIn
    deriving (Eq, Show, Generic)

{- | A sign-in front on loopback, before a TCP address. The two files are the
provider application's, put on the machine by something else, readable by
root alone; the front reads a copy that belongs to its own user.
-}
data SignIn
    = SignIn
    { signin_provider :: Text
    -- ^ @github@ or @google@
    , signin_image :: Text
    -- ^ oauth2-proxy, 7.11 or later
    , signin_client_id :: Maybe Text
    , signin_client_id_file :: Maybe FilePath
    -- ^ read by @config@ when there is no 'signin_client_id': the id is not
    -- a secret, and goes in the directive
    , signin_client_secret_file :: FilePath
    , signin_allow :: [Text]
    -- ^ GitHub logins or Google addresses. __Empty lets nobody in__, unless
    -- there is a 'signin_allow_file'.
    , signin_loopback_port :: Int
    , signin_host :: Text
    , signin_port :: Int
    , signin_allow_file :: Maybe FilePath
    -- ^ Google addresses, one per line, instead of 'signin_allow': a file put
    -- on the machine by something else, readable by root alone, for addresses
    -- that must not be in the declaration. The front reads a copy that belongs
    -- to its own user. __Empty lets nobody in.__
    , signin_message :: Maybe Text
    -- ^ 'Sso.ssoMessage': a sentence for the sign-in page and for who is
    -- refused
    , signin_private_accounts :: Maybe Bool
    -- ^ 'Sso.ssoPrivateAccounts', and 'NginxEdge.edge_private_names' for this
    -- project; not said is no
    }
    deriving (Eq, Show, Generic)

{- | The WireGuard hub. Its private key is made on the machine, at
'hubKeyPath', and stays there.
-}
data Hub
    = Hub
    { hub_interface :: Text
    , hub_subnet :: Text
    -- ^ e.g. @10.99.0.0\/24@; refused when another interface has an address
    -- that overlaps it (podman's own bridge is @10.88.0.1\/16@)
    , hub_address :: Text
    , hub_port :: Int
    -- ^ UDP, on the public address
    , hub_spokes :: [Spoke]
    }
    deriving (Eq, Show, Generic)

data Spoke
    = Spoke
    { spoke_name :: Text
    , spoke_address :: Text
    , spoke_public_key :: Text
    }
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

instance FromJSON SignIn where parseJSON = Aeson.genericParseJSON (options 7)
instance ToJSON SignIn where toJSON = Aeson.genericToJSON (options 7)
instance FromJSON Hub where parseJSON = Aeson.genericParseJSON (options 4)
instance ToJSON Hub where toJSON = Aeson.genericToJSON (options 4)
instance FromJSON Spoke where parseJSON = Aeson.genericParseJSON (options 6)
instance ToJSON Spoke where toJSON = Aeson.genericToJSON (options 6)

-- | @{"at": {"host": H, "port": P}}@, @{"container": {...}}@ or @{"sign_in": {...}}@.
instance FromJSON Backend where
    parseJSON = Aeson.withObject "backend" $ \o -> do
        at <- o Aeson..:? "at"
        inside <- o Aeson..:? "container"
        front <- o Aeson..:? "sign_in"
        case (at, inside, front, length o) of
            (Just a, Nothing, Nothing, 1) -> Aeson.withObject "at" (\u -> At <$> u Aeson..: "host" <*> u Aeson..: "port") a
            (Nothing, Just c, Nothing, 1) -> pure (InContainer c)
            (Nothing, Nothing, Just f, 1) -> pure (BehindSignIn f)
            _ -> fail "a backend is either \"at\", \"container\" or \"sign_in\""

instance ToJSON Backend where
    toJSON (At h p) = Aeson.object ["at" Aeson..= Aeson.object ["host" Aeson..= h, "port" Aeson..= p]]
    toJSON (InContainer c) = Aeson.object ["container" Aeson..= c]
    toJSON (BehindSignIn f) = Aeson.object ["sign_in" Aeson..= f]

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
    | -- | on another machine: an app behind this one's tunnel
      App TunnelledApp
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
        , concat [("sign-in of " <> quoted p.project_name <> ": ") `prefixing` frontProblemsOf p f | p@(Project _ (BehindSignIn f)) <- s.sites_projects]
        , maybe [] hubProblems s.sites_tunnel
        ]
  where
    prefixing t = map (t <>)
    frontProblemsOf p f =
        ["the provider is github or google, not " <> quoted f.signin_provider | f.signin_provider `notElem` ["github", "google"]]
            <> Sso.frontProblems (frontOf s p f)
            <> Quadlet.containerProblems (Sso.frontContainer (frontOf s p f))
            <> ["allow and allow_file are both given" | isJust f.signin_allow_file, not (null f.signin_allow)]
            <> ["allow_file holds Google addresses, and the provider is " <> quoted f.signin_provider | isJust f.signin_allow_file, f.signin_provider /= "google"]
    hubProblems h =
        either (map (("tunnel: " <>) . Mesh.renderError)) (const []) (hubHost s h)
            <> ["tunnel: " <> tshow h.hub_port <> " is not a port, or is DNS's" | not (port h.hub_port) || h.hub_port == 53]
            <> ["tunnel: " <> quoted h.hub_interface <> " is not a network interface's name" | not (ifaceOk h.hub_interface)]
            <> ["tunnel: the public key of " <> quoted k.spoke_name <> " is not a WireGuard key" | k <- h.hub_spokes, not (isWireGuardKey k.spoke_public_key)]
    ifaceOk n = not (Text.null n) && Text.length n <= 15 && Text.all (\c -> Char.isAsciiLower c || Char.isDigit c || c == '-') n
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
            <> [("client secret of " <> p.project_name, f.signin_client_secret_file) | p@(Project _ (BehindSignIn f)) <- s.sites_projects]
            <> [("allow-list of " <> p.project_name, path) | p@(Project _ (BehindSignIn SignIn{signin_allow_file = Just path})) <- s.sites_projects]
            <> [("source of " <> site.site_name, site.site_source) | site <- s.sites_kitchen_sink]
    plainPath p = isAbsolute p && not (any (\c -> Char.isSpace c || c == ':') p)
    localPorts = [c.container_loopback_port | Project _ (InContainer c) <- s.sites_projects] <> [f.signin_loopback_port | Project _ (BehindSignIn f) <- s.sites_projects] <> map (.site_port) s.sites_kitchen_sink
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
        , -- a spoke that is gone refuses nothing: it does not answer
          NginxEdge.edge_connect_timeout = 5 <$ s.sites_tunnel
        , NginxEdge.edge_private_names = [projectName s p | p@(Project _ (BehindSignIn f)) <- s.sites_projects, f.signin_private_accounts == Just True]
        }
  where
    route p = NginxEdge.Route (projectName s p) (upstream p.project_backend) Nothing
    upstream (At h n) = Upstream h n
    upstream (InContainer c) = Upstream "127.0.0.1" c.container_loopback_port
    upstream (BehindSignIn f) = Upstream "127.0.0.1" f.signin_loopback_port

containerOf :: Project -> ContainerProject -> Quadlet.Container
containerOf p c =
    (if c.container_hardened then Quadlet.hardened else id) $
        (Quadlet.container (Podman.ContainerName ("project-" <> p.project_name)) c.container_image)
            { Quadlet.containerExec = c.container_args
            , Quadlet.containerPorts = [Podman.PortMapping ("127.0.0.1:" <> tshow c.container_loopback_port) (tshow c.container_port) Podman.TCPPort]
            , Quadlet.containerReady = Just (Quadlet.readyWhen (Readiness.ProbeTcp "127.0.0.1" c.container_loopback_port) 60)
            }

-- | The front's copies of its two secrets: the provider's, and its cookies'.
signInSecrets :: SitesSpec -> Project -> (FilePath, FilePath)
signInSecrets s p = (signInDir s p </> "client.secret", signInDir s p </> "cookie.secret")

-- | The front's copy of 'signin_allow_file'.
signInAllowList :: SitesSpec -> Project -> FilePath
signInAllowList s p = signInDir s p </> "allowed-emails"

signInDir :: SitesSpec -> Project -> FilePath
signInDir s p = s.sites_state_dir </> "sso" </> Text.unpack p.project_name

{- | In the host's network: ufw forwards nothing for a container by default,
and the front must reach both the provider and the tunnel.
-}
frontOf :: SitesSpec -> Project -> SignIn -> Sso.SsoFront
frontOf s p f =
    ( Sso.ssoTo
        (Podman.ContainerName ("signin-" <> p.project_name))
        f.signin_image
        (if google then Sso.Google else Sso.GitHub)
        allowed
        (maybe "" id f.signin_client_id)
        clientSecret
        cookieSecret
        ("https://" <> projectName s p)
        (Sso.UpstreamTcp f.signin_host f.signin_port)
        (Sso.ListenHostLoopback f.signin_loopback_port)
    )
        { Sso.ssoMinimalSession = True
        , Sso.ssoMessage = f.signin_message
        , Sso.ssoPrivateAccounts = f.signin_private_accounts == Just True
        }
  where
    google = f.signin_provider == "google"
    (clientSecret, cookieSecret) = signInSecrets s p
    allowed
        | isJust f.signin_allow_file = Sso.AllowEmailsFile (signInAllowList s p)
        | null f.signin_allow = Sso.AllowNobody
        | google = Sso.AllowEmails f.signin_allow
        | otherwise = Sso.AllowGitHubLogins f.signin_allow

{- | A list of addresses as oauth2-proxy must have it (it reads the file as CSV
with @#@ comments): one per line, without blank lines, comments and the space
around an address. No address is an empty list, which lets nobody in. What is
wrong is said by line number, never with the line.
-}
addressList :: ByteString.ByteString -> Either Text ByteString.ByteString
addressList bytes = Text.encodeUtf8 . Text.unlines <$> mapM checked given
  where
    given = [(n, l) | (n, l) <- zip [1 :: Int ..] (map Text.strip (Text.lines (Text.decodeUtf8Lenient bytes))), not (Text.null l), Text.take 1 l /= "#"]
    checked (n, l)
        | ok l = Right l
        | otherwise = Left ("line " <> tshow n <> " is not an address")
    ok l = case Text.splitOn "@" l of
        [a, b] -> not (Text.null a) && not (Text.null b) && Text.all (\c -> not (Char.isSpace c || Char.isControl c || c `elem` (",;\"<>\xfffd" :: String))) l
        _ -> False

{- | A secret as the front must have it. A line break at the end, which an
editor leaves and which would be sent to the provider, is taken off; an empty
file is refused. The reason never says what is in the file.
-}
usableSecret :: ByteString.ByteString -> Either Text ByteString.ByteString
usableSecret bytes
    | ByteString.null trimmed = Left "is empty"
    | ByteString.any (`elem` ("\n\r" :: String)) trimmed = Left "has more than one line"
    | otherwise = Right trimmed
  where
    trimmed = fst (ByteString.spanEnd (`elem` ("\n\r" :: String)) bytes)

-- | Where Ubuntu's AppArmor profile of @wg@ lets it read a key.
hubKeyPath :: Hub -> FilePath
hubKeyPath h = "/etc/wireguard" </> Text.unpack h.hub_interface <> ".key"

{- | The hub's side of a mesh whose other peers all dial it. No policy names
the hub, so a spoke opens no connection to this machine.
-}
hubHost :: SitesSpec -> Hub -> Either [Mesh.MeshError] Mesh.HostSpec
hubHost s h =
    Mesh.genHost
        Mesh.MeshSeed
            { Mesh.mesh_subnet = h.hub_subnet
            , Mesh.mesh_iface = h.hub_interface
            , Mesh.mesh_port = h.hub_port
            , Mesh.mesh_privkey_path = hubKeyPath h
            , Mesh.mesh_peers = hub : map spoke h.hub_spokes
            , Mesh.mesh_policies = []
            , Mesh.mesh_routers = []
            }
        hubName
  where
    hubName = "(hub)"
    -- its own key is only for the spokes' views, which are not made here
    hub = Mesh.PeerDecl hubName h.hub_address "(made on the hub)" (Just (s.sites_address <> ":" <> tshow h.hub_port)) [] Nothing Nothing
    spoke :: Spoke -> Mesh.PeerDecl
    spoke k = Mesh.PeerDecl k.spoke_name k.spoke_address k.spoke_public_key Nothing [] Nothing Nothing

{- | The interfaces, other than the named one, with an address whose network
overlaps this one, in @ip -o -4 address show@. Two interfaces sharing a
network take each other's traffic: a tunnel on podman's would cut this
machine off from its own containers.
-}
overlapping :: Text -> Text -> Text -> [Text]
overlapping iface subnet out = case Mesh.parseCidr subnet of
    Nothing -> []
    Just net@(base, _) ->
        [ name <> " has " <> addr
        | line <- Text.lines out
        , (_ : name : "inet" : addr : _) <- [Text.words line]
        , name /= iface
        , Just other@(a, _) <- [Mesh.parseCidr (if Text.any (== '/') addr then addr else addr <> "/32")]
        , Mesh.inSubnet net a || Mesh.inSubnet other base
        ]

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
    Renew s -> checked s $ op "public-sites-renewal" (deps (front r s : tunnel r s)) (named s ("renewal" :: Text))
    App a -> TunnelledApp.appOp (contramap RunApp r) a
    Only name s -> checked s $ case [projectContainer r p c | p@(Project n (InContainer c)) <- s.sites_projects, n == name] <> [signInFront r s p f | p@(Project n (BehindSignIn f)) <- s.sites_projects, n == name] <> [siteService r s site | site <- s.sites_kitchen_sink, site.site_name == name] of
        [] -> refused s [name <> " is neither a project in a container or behind a sign-in, nor a site"]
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
    everything s = renewal s (if null (tunnel r s) then [] else others s) : others s

    others :: SitesSpec -> [Op]
    others s =
        [front r s]
            <> tunnel r s
            <> [signInFront r s p f | p@(Project _ (BehindSignIn f)) <- s.sites_projects]
            <> [projectContainer r p c | p@(Project _ (InContainer c)) <- s.sites_projects]
            -- the first start orders a certificate, whose proof comes through nginx
            <> [siteService r s site `inject` op "public-sites-reachable" (deps [front r s]) (\a -> a{ref = mkRef "public-sites-reachable" s.sites_projects_domain}) | site <- s.sites_kitchen_sink]

    -- With a tunnel the timer also has a time since boot, which has passed on
    -- a machine that is up: the job starts as the timer does. It comes after
    -- everything else then, or two passes would run at once (seen: the
    -- second held apt's lock and the first failed).
    renewal :: SitesSpec -> [Op] -> Op
    renewal s before =
        Job.scheduledJob (contramap RunSystemd r) ignoreTrack (Track (const (prerequisites s before))) (renewalJob s) (Job.OnCalendar "*-*-* 04:20:00" : [Job.OnBootSec "30s" | Just _ <- [s.sites_tunnel]])
    prerequisites s before =
        op "public-sites-renewal-files" (deps ([copyOf "/proc/self/exe" (binaryPath s), directiveFile s, front r s] <> before)) $ \a ->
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

{- | The front, standing on its own copies of the secrets. They belong to the
user the image runs as, which the host has no name for.
-}
signInFront :: Reporter Report -> SitesSpec -> Project -> SignIn -> Op
signInFront r s p f =
    Readiness.waitUntil (Readiness.untilProbe ("sign-in " <> p.project_name) (Readiness.ProbeTcp "127.0.0.1" f.signin_loopback_port) 60)
        `inject` Sso.ssoFront (contramap RunSystemd r) ignoreTrack (Track (const files)) (frontOf s p f)
  where
    files =
        op "public-site-sign-in-files" (deps ([privateState s, deb (Package "podman"), clientSecret, cookieSecret] <> allowList)) $ \a ->
            a{ref = mkRef "public-site-sign-in-files" p.project_name}
    (clientPath, cookiePath) = signInSecrets s p
    frontUser = "65532"

    clientSecret = copied usableSecret f.signin_client_secret_file clientPath
    allowList = [copied addressList path (signInAllowList s p) | Just path <- [f.signin_allow_file]]

    -- an 'IO' content leaves no digest in the notes
    copied :: (ByteString.ByteString -> Either Text ByteString.ByteString) -> FilePath -> FilePath -> Op
    copied usable from to = FS.filecontentsWith (FS.Ownership (Just frontUser) (Just frontUser) (Just 0o400)) (FS.FileContents to source)
      where
        source :: IO ByteString.ByteString
        source = either (throwIO . userError . Text.unpack . ((Text.pack from <> " ") <>)) pure . usable =<< ByteString.readFile from

    -- 32 hex digits: oauth2-proxy wants 16, 24 or 32 bytes
    cookieSecret =
        FS.ownedFile (FS.FileOwnership cookiePath (Just frontUser) (Just frontUser) 0o400)
            `inject` Secrets.sharedSecretFile (contramap RunSecrets r) Debian.openssl (Secrets.Secret Secrets.Hex 16 cookiePath)

-- | The hub, its peers exactly as declared, and its port in the firewall.
tunnel :: Reporter Report -> SitesSpec -> [Op]
tunnel r s = case s.sites_tunnel of
    Nothing -> []
    Just h ->
        [ op "public-sites-tunnel" (deps (peers h : firewall h)) $ \a ->
            a
                { help = "wireguard hub " <> h.hub_interface <> " at " <> h.hub_address
                , ref = mkRef "public-sites-tunnel" h.hub_interface
                }
        ]
  where
    peers :: Hub -> Op
    peers h =
        WG.peersExactly (contramap RunPeers r) bins.binWg bins.binIp dedicated [WG.PeerKeyValue k.spoke_public_key | k <- h.hub_spokes]
            `inject` either (const (noop "refused by problems")) (Mesh.hostOp (contramap RunMesh r) bins) (hubHost s h)
      where
        bins = Mesh.Binaries Debian.wg (Track $ \b -> subnetFree h `inject` run Debian.ip b) Debian.nft Debian.sysctl
        dedicated = WG.DedicatedIface h.hub_interface h.hub_port (WG.Ipv4Cidr h.hub_address (maybe 32 snd (Mesh.parseCidr h.hub_subnet)))
    firewall :: Hub -> [Op]
    firewall h =
        [Ufw.allow (contramap RunUfw r) ignoreTrack (Ufw.Allow s.sites_address h.hub_port Ufw.Udp ("salmon tunnel " <> s.sites_projects_domain)) | s.sites_ufw]

-- | Refuses a tunnel on a network this machine already has. It changes nothing.
subnetFree :: Hub -> Op
subnetFree h =
    op "public-sites-tunnel-subnet" nodeps $ \actions ->
        actions
            { help = "no other interface is on " <> h.hub_subnet
            , ref = mkRef "public-sites-tunnel-subnet" (h.hub_interface, h.hub_subnet)
            , check = maybe Unknown (\found -> if null found then Success else Failure (Text.intercalate ", " found)) <$> look
            , up =
                look >>= \found -> case found of
                    Nothing -> throwIO (userError "cannot list this machine's addresses (ip -o -4 address show)")
                    Just [] -> pure ()
                    Just taken -> throwIO (userError (Text.unpack ("the tunnel's network " <> h.hub_subnet <> " is taken: " <> Text.intercalate ", " taken)))
            }
  where
    look = do
        (code, out, _) <- readCreateProcessWithExitCode (proc "ip" ["-o", "-4", "address", "show"]) ""
        pure (if code == ExitSuccess then Just (overlapping h.hub_interface h.hub_subnet (Text.decodeUtf8Lenient out)) else Nothing)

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
                <> [signInDir s p | p@(Project _ (BehindSignIn _)) <- s.sites_projects]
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

data Seed
    = Seed FilePath (Maybe Text)
    | AppSeed FilePath
    deriving (Eq, Show)

instance ParseRecord Seed where
    parseRecord =
        subparser
            ( command "sites" (info seed (progDesc "every project and site of a file, or one of them"))
                <> command "app" (info app (progDesc "on a machine without a public address, as its user: an app behind the tunnel"))
            )
            <**> helper
      where
        app = AppSeed <$> strOption (long "file" <> metavar "PATH" <> Options.help "the declaration, JSON")
        seed =
            Seed
                <$> strOption (long "file" <> metavar "PATH" <> Options.help "the declaration, JSON")
                <*> optional (strOption (long "only" <> metavar "NAME" <> Options.help "one project's container or sign-in front, or one site's service, to take it away with run down"))

{- | @salmon-sites config sites --file sites.json | sudo salmon-sites run up@,
on the machine.
-}
main :: IO ()
main = do
    cmd <- CLI.parseCommandLine (info parseRecord (fullDesc <> progDesc "Small projects and kitchen-sink sites on this machine (run up as root)" <> header "salmon-sites"))
    CLI.execCommandOrSeed reportPrint configure (Track (sitesOp reportPrint)) cmd

configure :: Configure IO Seed Directive
configure = Configure $ \seed -> case seed of
    Seed path only -> do
        s <- withClientIds =<< decoded path
        accept (problems s) (maybe (Apply s) (`Only` s) only)
    AppSeed path -> do
        a <- decoded path
        accept (TunnelledApp.problems a) (App a)
  where
    decoded :: (FromJSON a) => FilePath -> IO a
    decoded path = either (fail . ((path <> ": ") <>)) pure =<< Aeson.eitherDecodeFileStrict path

    accept :: [Text] -> a -> IO a
    accept [] a = pure a
    accept ps _ = fail (Text.unpack (Text.intercalate "; " ps))

    withClientIds s = do
        ps <- mapM clientId s.sites_projects
        pure s{sites_projects = ps}
    clientId p = case p.project_backend of
        BehindSignIn f@SignIn{signin_client_id = Nothing, signin_client_id_file = Just path} -> do
            bytes <- ByteString.readFile path
            found <- either (fail . ((path <> " ") <>) . Text.unpack) (pure . Text.decodeUtf8Lenient) (usableSecret bytes)
            pure p{project_backend = BehindSignIn f{signin_client_id = Just found}}
        _ -> pure p
