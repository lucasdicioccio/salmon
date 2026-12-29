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

* __Agents__ ('AgentsHere', a command of its own): agents-exe as a service of
  this machine ("SreBox.AgentsExe"), under a name behind the same sign-in. Its
  name is written beside the declaration ('additionsDir').

* __Experiments__ ('sites_experiments', optional): names that come and go
  without a change here. Each laptop of the list publishes what it likes under
  names that end in its own ("SreBox.Experiments.Names"), through its tunnel
  ("SreBox.Experiments" is its side). All of them are behind one sign-in on a
  name of its own, unless the laptop may publish without one
  ('laptop_public') and does. See 'NginxEdge.edge_gate' for what is done
  about the session cookie, which covers the whole of 'sites_projects_domain'.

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
    Experiments (..),
    LaptopEntry (..),
    SharedSignIn (..),
    Directive (..),
    AgentsPlan (..),
    Addition (..),
    problems,

    -- * Pure parts
    additionsDir,
    withAddition,
    agentsAddition,
    readDeclaration,
    directoryUrl,
    projectName,
    edgeConfigOf,
    containerOf,
    frontOf,
    signInSecrets,
    signInAllowList,
    sharedProject,
    laptopFile,
    publishedNames,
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

import Control.Applicative ((<|>))
import Control.Exception (throwIO, try)
import Control.Monad (unless, when)
import Data.Functor.Identity (runIdentity)
import Data.Aeson (FromJSON (..), ToJSON (..))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString.Char8 as ByteString
import qualified Data.ByteString.Lazy as LByteString
import qualified Data.ByteString.Lazy.Char8 as LC8
import qualified Data.Char as Char
import Data.List (find, group, sort)
import Data.Maybe (isJust, isNothing)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Text.IO as TextIO
import GHC.Generics (Generic)
import qualified Network.HTTP.Client as HTTP
import Options.Applicative (command, fullDesc, header, helper, info, long, many, metavar, optional, progDesc, strOption, subparser, (<**>))
import qualified Options.Applicative as Options
import Options.Generic (ParseRecord (..))
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, doesFileExist, listDirectory, makeAbsolute, removeFile, renameFile)
import System.Environment (getExecutablePath)
import System.Exit (ExitCode (..))
import System.FilePath (isAbsolute, takeDirectory, takeExtension, (</>))
import System.Posix.Files (setFileMode)
import System.Process.ByteString (readCreateProcessWithExitCode)
import System.Process.ListLike (proc)

import Salmon.Actions.UpDown (CheckResult (..))
import qualified Salmon.Actions.UpDown as UpDown
import qualified Salmon.Builtin.CommandLine as CLI
import Salmon.Builtin.Extension
import qualified Salmon.Builtin.Nodes.Acme as Acme
import qualified Salmon.Builtin.Nodes.Bootstrap as Bootstrap
import qualified Salmon.Builtin.Nodes.Certificates as Certs
import qualified Salmon.Builtin.Nodes.Debian.OS as Debian
import Salmon.Builtin.Nodes.Debian.Package (Package (..), deb, packagesKept)
import qualified Salmon.Builtin.Nodes.Filesystem as FS
import Salmon.Builtin.Nodes.Gcp.Core (gcloud)
import qualified Salmon.Builtin.Nodes.Gcp.Iam as Iam
import qualified Salmon.Builtin.Nodes.Keys as Keys
import qualified Salmon.Builtin.Nodes.Netfilter as Nft
import Salmon.Builtin.Nodes.Nginx (Upstream (..))
import qualified Salmon.Builtin.Nodes.Nginx.Edge as NginxEdge
import qualified Salmon.Builtin.Nodes.Podman as Podman
import qualified Salmon.Builtin.Nodes.Podman.Quadlet as Quadlet
import qualified Salmon.Builtin.Nodes.Readiness as Readiness
import qualified Salmon.Builtin.Nodes.SecretDelivery as SecretDelivery
import qualified Salmon.Builtin.Nodes.Secrets as Secrets
import qualified Salmon.Builtin.Nodes.Self as Self
import qualified Salmon.Builtin.Nodes.Ssh as Ssh
import qualified Salmon.Builtin.Nodes.Systemd as Systemd
import qualified Salmon.Builtin.Nodes.Systemd.Job as Job
import qualified Salmon.Builtin.Nodes.Ufw as Ufw
import qualified Salmon.Builtin.Nodes.WireGuard as WG
import Salmon.Op.Configure (Configure (..))
import Salmon.Op.OpGraph (inject)
import Salmon.Op.Ref (mkRef)
import Salmon.Op.Track (Track (..))
import Salmon.Reporter

import qualified SreBox.AgentsExe as AgentsExe
import SreBox.CertSigning (AcmeConfig (..), CsrNames (..), acmeSignWith)
import qualified SreBox.CertSigning as CertSigning
import SreBox.DnsFanout (parseIPv4, renderIPv4)
import qualified SreBox.Experiments.Names as Names
import SreBox.MicroDNS (MicroDNSConfig (..))
import qualified SreBox.RemoteBootstrap as Remote
import qualified SreBox.SsoFront as Sso
import SreBox.TunnelEdge (postTxtLoopback)
import SreBox.TunnelJoin (JoinDoc (..), isWireGuardKey, joinProblems)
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
    | RunNft !Nft.Report
    | RunApp !TunnelledApp.Report
    | RunAgents !AgentsExe.Report
    | RunRemote !Remote.Report
    | RunUpload !SecretDelivery.Report
    | -- | on the machine that declares: who may read the agents' keys
      RunGrant !Iam.Report
    | -- | this machine's sites, applied again with the agents' name or without
      RunSites !(UpDown.Report Extension)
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
    , sites_experiments :: Maybe Experiments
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
    | -- | a unix socket of this machine that nginx's workers (@www-data@) can open
      AtSocket FilePath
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

-- | What laptops publish by themselves, behind one sign-in.
data Experiments
    = Experiments
    { experiments_sign_in :: SharedSignIn
    , experiments_laptops :: [LaptopEntry]
    , experiments_projects :: Maybe [Text]
    -- ^ names of 'sites_projects' to put behind the same sign-in
    }
    deriving (Eq, Show, Generic)

{- | A machine of the tunnel that may publish. Its experiments' names end in
its name, which has therefore only letters and digits.
-}
data LaptopEntry
    = LaptopEntry
    { laptop_spoke :: Text
    -- ^ a 'spoke_name' of the tunnel
    , laptop_port :: Int
    -- ^ in the tunnel
    , laptop_public :: Maybe Bool
    -- ^ may it publish names without the sign-in? Not said is no.
    }
    deriving (Eq, Show, Generic)

-- | 'SignIn' without a service of its own behind it: see there.
data SharedSignIn
    = SharedSignIn
    { shared_name :: Text
    -- ^ one label. The provider is told one callback address, once:
    -- @https:\/\/NAME.PROJECTS_DOMAIN\/oauth2\/callback@.
    , shared_provider :: Text
    , shared_image :: Text
    , shared_client_id :: Maybe Text
    , shared_client_id_file :: Maybe FilePath
    , shared_client_secret_file :: FilePath
    , shared_allow :: [Text]
    , shared_allow_file :: Maybe FilePath
    , shared_loopback_port :: Int
    , shared_message :: Maybe Text
    , shared_private_accounts :: Maybe Bool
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

instance FromJSON Experiments where parseJSON = Aeson.genericParseJSON (options 12)
instance ToJSON Experiments where toJSON = Aeson.genericToJSON (options 12)
instance FromJSON LaptopEntry where parseJSON = Aeson.genericParseJSON (options 7)
instance ToJSON LaptopEntry where toJSON = Aeson.genericToJSON (options 7)
instance FromJSON SharedSignIn where parseJSON = Aeson.genericParseJSON (options 7)
instance ToJSON SharedSignIn where toJSON = Aeson.genericToJSON (options 7)

-- | @{"at": {"host": H, "port": P}}@, @{"at_socket": PATH}@, @{"container": {...}}@ or @{"sign_in": {...}}@.
instance FromJSON Backend where
    parseJSON = Aeson.withObject "backend" $ \o -> do
        at <- o Aeson..:? "at"
        inside <- o Aeson..:? "container"
        front <- o Aeson..:? "sign_in"
        socket <- o Aeson..:? "at_socket"
        case (at, inside, front, length o) of
            (Nothing, Nothing, Nothing, 1) | Just path <- socket -> pure (AtSocket path)
            (Just a, Nothing, Nothing, 1) -> Aeson.withObject "at" (\u -> At <$> u Aeson..: "host" <*> u Aeson..: "port") a
            (Nothing, Just c, Nothing, 1) -> pure (InContainer c)
            (Nothing, Nothing, Just f, 1) -> pure (BehindSignIn f)
            _ -> fail "a backend is either \"at\", \"at_socket\", \"container\" or \"sign_in\""

instance ToJSON Backend where
    toJSON (At h p) = Aeson.object ["at" Aeson..= Aeson.object ["host" Aeson..= h, "port" Aeson..= p]]
    toJSON (AtSocket p) = Aeson.object ["at_socket" Aeson..= p]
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
    | -- | agents-exe on this machine, and its name among this machine's sites
      AgentsHere AgentsPlan
    | -- | the same on another machine, from here
      AgentsAt Remote.Destination AgentsPlan
    deriving (Eq, Show, Generic)

instance FromJSON Directive
instance ToJSON Directive

-- | agents-exe behind the shared sign-in ("SreBox.AgentsExe").
data AgentsPlan
    = AgentsPlan
    { plan_sites :: FilePath
    -- ^ the sites' declaration, on the machine that has it
    , plan_beside :: Bool
    -- ^ agents-exe is beside the running binary, where 'AgentsAt' sent it
    , plan_agents :: AgentsExe.Agents
    }
    deriving (Eq, Show, Generic)

instance FromJSON AgentsPlan where parseJSON = Aeson.genericParseJSON (options 5)
instance ToJSON AgentsPlan where toJSON = Aeson.genericToJSON (options 5)

{- | What a file of 'additionsDir' adds to a declaration: another command's
part, which stays when the declaration is applied again.
-}
data Addition
    = Addition
    { addition_projects :: [Project]
    , addition_behind_sign_in :: [Text]
    -- ^ more of 'experiments_projects'
    }
    deriving (Eq, Show, Generic)

instance FromJSON Addition where parseJSON = Aeson.genericParseJSON (options 9)
instance ToJSON Addition where toJSON = Aeson.genericToJSON (options 9)

-- | Beside a declaration: every @.json@ file in it is an 'Addition'.
additionsDir :: FilePath -> FilePath
additionsDir path = path <> ".d"

-- | A declaration and what is added to it.
withAddition :: SitesSpec -> Addition -> SitesSpec
withAddition s x =
    s
        { sites_projects = s.sites_projects <> x.addition_projects
        , sites_experiments = behind <$> s.sites_experiments
        }
  where
    behind e
        | null x.addition_behind_sign_in = e
        | otherwise = e{experiments_projects = Just (maybe [] id e.experiments_projects <> x.addition_behind_sign_in)}

-- | The name of a plan's agents under a machine's sites, or why it cannot be one.
agentsAddition :: SitesSpec -> AgentsPlan -> Either [Text] Addition
agentsAddition s plan = case (Text.stripSuffix ("." <> s.sites_projects_domain) host, s.sites_experiments) of
    (Nothing, _) -> Left [host <> " is not a name under " <> s.sites_projects_domain <> ", the domain of " <> Text.pack plan.plan_sites]
    (_, Nothing) -> Left [Text.pack plan.plan_sites <> " has no \"experiments\", so no shared sign-in to put the agents behind"]
    (Just name, Just _)
        | name `elem` map (.project_name) s.sites_projects -> Left [Text.pack plan.plan_sites <> " already has a project " <> name]
        | null ps -> Right added
        | otherwise -> Left ps
      where
        added = Addition [Project name (AtSocket (AgentsExe.frontSocket plan.plan_agents))] [name]
        ps = problems (withAddition s added)
  where
    host = AgentsExe.agentsHost plan.plan_agents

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
        , maybe [] experimentsProblems s.sites_experiments
        ]
  where
    experimentsProblems x =
        [("the experiments' sign-in: ") <> why | (p, f) <- [sharedProject x], why <- frontProblemsOf p f]
            <> ["the experiments' sign-in's name " <> quoted x.experiments_sign_in.shared_name <> " is not one lowercase label" | Text.any (== '.') x.experiments_sign_in.shared_name]
            <> ["experiments need the tunnel" | isNothing s.sites_tunnel]
            <> concat [Names.laptopNameProblems l.laptop_spoke | l <- x.experiments_laptops]
            <> ["the laptop " <> quoted l.laptop_spoke <> " is not a spoke of the tunnel" | l <- x.experiments_laptops, isNothing (spokeOf s l)]
            <> ["the laptop " <> quoted n <> " is declared twice" | (n : _ : _) <- group (sort (map (.laptop_spoke) x.experiments_laptops))]
            <> ["behind the shared sign-in, " <> quoted n <> " is not a project" | n <- maybe [] id x.experiments_projects, n `notElem` map (.project_name) s.sites_projects]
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
            <> [("client secret of the experiments", x.experiments_sign_in.shared_client_secret_file) | Just x <- [s.sites_experiments]]
            <> [("allow-list of the experiments", path) | Just x <- [s.sites_experiments], Just path <- [x.experiments_sign_in.shared_allow_file]]
            <> [("source of " <> site.site_name, site.site_source) | site <- s.sites_kitchen_sink]
    plainPath p = isAbsolute p && not (any (\c -> Char.isSpace c || c == ':') p)
    localPorts = [x.experiments_sign_in.shared_loopback_port | Just x <- [s.sites_experiments]] <> [c.container_loopback_port | Project _ (InContainer c) <- s.sites_projects] <> [f.signin_loopback_port | Project _ (BehindSignIn f) <- s.sites_projects] <> map (.site_port) s.sites_kitchen_sink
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
        , NginxEdge.edge_gate = gate <$> s.sites_experiments
        , NginxEdge.edge_sockets = [(projectName s p, path) | p@(Project _ (AtSocket path)) <- s.sites_projects]
        }
  where
    gate x =
        NginxEdge.Gate
            { NginxEdge.gate_name = projectName s (fst (sharedProject x))
            , NginxEdge.gate_front = Upstream "127.0.0.1" x.experiments_sign_in.shared_loopback_port
            , NginxEdge.gate_domain = s.sites_projects_domain
            , NginxEdge.gate_cookie = sharedCookieName
            , NginxEdge.gate_routes = [projectName s p | p <- s.sites_projects, p.project_name `elem` maybe [] id x.experiments_projects]
            , NginxEdge.gate_families = concat [families l k | l <- x.experiments_laptops, Just k <- [spokeOf s l]]
            , NginxEdge.gate_home = homePage s x
            }
    families :: LaptopEntry -> Spoke -> [NginxEdge.Family]
    families l k =
        NginxEdge.Family (Names.suffix s.sites_projects_domain l.laptop_spoke Names.SignedIn) (Just (Names.laptopHost s.sites_projects_domain l.laptop_spoke)) (Upstream k.spoke_address l.laptop_port) False
            : [NginxEdge.Family (Names.suffix s.sites_projects_domain l.laptop_spoke Names.Public) Nothing (Upstream k.spoke_address l.laptop_port) True | l.laptop_public == Just True]
    route p = NginxEdge.Route (projectName s p) (upstream p.project_backend) Nothing
    upstream (At h n) = Upstream h n
    upstream (AtSocket _) = Upstream "127.0.0.1" 0 -- not looked at: 'edge_sockets'
    upstream (InContainer c) = Upstream "127.0.0.1" c.container_loopback_port
    upstream (BehindSignIn f) = Upstream "127.0.0.1" f.signin_loopback_port

spokeOf :: SitesSpec -> LaptopEntry -> Maybe Spoke
spokeOf s l = find ((== l.laptop_spoke) . (.spoke_name)) (maybe [] (.hub_spokes) s.sites_tunnel)

sharedCookieName :: Text
sharedCookieName = "__Secure-salmon_sign_in"

-- | The shared sign-in in the shape of a project's: its files and its unit
-- are made as theirs are. Its upstream is replaced in 'frontOf'.
sharedProject :: Experiments -> (Project, SignIn)
sharedProject x = (Project i.shared_name (BehindSignIn f), f)
  where
    i = x.experiments_sign_in
    f = SignIn i.shared_provider i.shared_image i.shared_client_id i.shared_client_id_file i.shared_client_secret_file i.shared_allow i.shared_loopback_port "127.0.0.1" 1 i.shared_allow_file i.shared_message i.shared_private_accounts

-- | Which laptops may publish, for who is signed in; each lists its own.
homePage :: SitesSpec -> Experiments -> Text
homePage s x =
    "<!DOCTYPE html><title>Experiments</title><h1>Experiments</h1><ul>"
        <> Text.concat ["<li><a href='https://" <> h <> "/'>" <> l.laptop_spoke <> "</a></li>" | l <- x.experiments_laptops, let h = Names.laptopHost s.sites_projects_domain l.laptop_spoke]
        <> "</ul><p><a href='/oauth2/sign_out'>Sign out</a></p>"

{- | What a laptop's @laptop.json@ says ("SreBox.Experiments"), given the
hub's public key.
-}
laptopFile :: SitesSpec -> Text -> Text -> Either Text Aeson.Value
laptopFile s hubKey name = do
    x <- maybe (Left "the file has no experiments") Right s.sites_experiments
    l <- maybe (Left (name <> " is not a laptop of the experiments")) Right (find ((== name) . (.laptop_spoke)) x.experiments_laptops)
    h <- maybe (Left "the file has no tunnel") Right s.sites_tunnel
    k <- maybe (Left (name <> " is not a spoke of the tunnel")) Right (spokeOf s l)
    let join = JoinDoc (s.sites_address <> ":" <> tshow h.hub_port) hubKey k.spoke_address h.hub_subnet 25 [(l.laptop_port, 8080)]
    case joinProblems join of
        [] -> Right (Aeson.object ["name" Aeson..= name, "domain" Aeson..= s.sites_projects_domain, "join" Aeson..= join])
        ps -> Left (Text.intercalate "; " ps)

{- | The names a laptop says it publishes, from its own list. It is another
machine's word: only names that are its own count.
-}
publishedNames :: SitesSpec -> LaptopEntry -> LByteString.ByteString -> [(Text, Names.Access)]
publishedNames s l bytes =
    [ (h, access)
    | Just entries <- [Aeson.decode bytes :: Maybe [Aeson.Object]]
    , e <- entries
    , Just (Aeson.String h) <- [KeyMap.lookup "name" e]
    , Just (laptop, access, name) <- [Names.readHost s.sites_projects_domain h]
    , laptop == l.laptop_spoke
    , null (Names.experimentNameProblems laptop name)
    ]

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
        , Sso.ssoUpstream = if isShared then Sso.NoUpstream else Sso.UpstreamTcp f.signin_host f.signin_port
        , Sso.ssoShared = if isShared then Just (Sso.SharedSession s.sites_projects_domain sharedCookieName) else Nothing
        }
  where
    isShared = Just p.project_name == fmap (.experiments_sign_in.shared_name) s.sites_experiments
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
    AgentsHere plan -> agentsHere r plan
    AgentsAt there plan -> agentsAt r there plan
    Only name s -> checked s $ case [projectContainer r p c | p@(Project n (InContainer c)) <- s.sites_projects, n == name] <> [signInFront r s p f | p@(Project n (BehindSignIn f)) <- s.sites_projects, n == name] <> [signInFront r s p f | Just x <- [s.sites_experiments], (p, f) <- [sharedProject x], p.project_name == name] <> [siteService r s site | site <- s.sites_kitchen_sink, site.site_name == name] of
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
            <> [signInFront r s p f | Just x <- [s.sites_experiments], (p, f) <- [sharedProject x]]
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

{- | agents-exe on this machine, its name behind the sign-in of the sites
declared here, and the sites applied with it. The name goes in a file of
'additionsDir', so that applying the declaration by itself keeps it.

The declaration is looked at first: where the name cannot be put behind the
sign-in, nothing is installed.
-}
agentsHere :: Reporter Report -> AgentsPlan -> Op
agentsHere r plan = named `inject` (agents `inject` possible)
  where
    a = plan.plan_agents
    key = (AgentsExe.agents_name a, plan.plan_sites)
    fragment = additionsDir plan.plan_sites </> Text.unpack a.agents_name <> ".json"

    agents = AgentsExe.agentsOpFrom source (contramap RunAgents r) a
    source
        | plan.plan_beside = (\self -> takeDirectory self </> Text.unpack (Remote.deliveredBeside agentsBinaryName)) <$> getExecutablePath
        | otherwise = pure a.agents_binary

    possible =
        op "agents-name" nodeps $ \x ->
            x
                { help = a.agents_url <> " can go behind the sign-in of " <> Text.pack plan.plan_sites
                , ref = mkRef "agents-name" key
                , up = () <$ addition
                }

    named =
        op "agents-online" nodeps $ \x ->
            x
                { help = "puts " <> a.agents_url <> " among the sites of " <> Text.pack plan.plan_sites <> ", behind the shared sign-in"
                , notes = ["applies those sites again; run down applies them without the name"]
                , ref = mkRef "agents-online" key
                , up = do
                    (s, added) <- addition
                    createDirectoryIfMissing True (takeDirectory fragment)
                    LByteString.writeFile (fragment <> ".new") (Aeson.encode added)
                    renameFile (fragment <> ".new") fragment
                    applied (withAddition s added)
                , down = do
                    there <- doesFileExist fragment
                    when there $ do
                        s <- readDeclarationWithout [fragment] plan.plan_sites
                        case problems s of
                            [] -> removeFile fragment >> applied s
                            ps -> failing ps
                }

    addition = do
        s <- readDeclarationWithout [fragment] plan.plan_sites
        either failing (pure . (,) s) (agentsAddition s plan)

    applied s = do
        ok <- UpDown.upTree (contramap RunSites r) (pure . runIdentity) (sitesOp r (Apply s))
        unless ok $ failing ["the sites of " <> Text.pack plan.plan_sites <> " could not be applied"]
    failing :: [Text] -> IO a
    failing = throwIO . userError . Text.unpack . Text.intercalate "; "

-- | What agents-exe is called beside salmon on a machine it was sent to.
agentsBinaryName :: Text
agentsBinaryName = "agents-exe"

{- | 'agentsHere' on another machine: this binary, agents-exe and the keys go
there over ssh first.
-}
agentsAt :: Reporter Report -> Remote.Destination -> AgentsPlan -> Op
agentsAt r d plan = case AgentsExe.agentsProblems a of
    [] ->
        Remote.runThereWith
            Remote.defaultOptions
                { Remote.there_binaries = [(agentsBinaryName, Bootstrap.ThisPlatformOnly (Self.SelfPath a.agents_binary))]
                , Remote.there_before = concatMap fst sent <> AgentsExe.readersGranted (contramap RunGrant r) gcloud a
                , Remote.there_down = Just there
                }
            (contramap RunRemote r)
            "salmon-sites"
            d
            (Track (sitesOp r))
            there
    ps ->
        op "agents-refused" nodeps $ \x ->
            x{help = "refuses an invalid declaration of agents", notes = ps, ref = mkRef "agents-refused" a.agents_name, up = throwIO (userError (Text.unpack (Text.intercalate "; " ps)))}
  where
    a = plan.plan_agents
    remote = Ssh.Remote d.dest_user d.dest_host
    elevation = if d.dest_user == "root" then SecretDelivery.AsLoginUser else SecretDelivery.WithSudo
    sent = [AgentsExe.sendKey (contramap RunUpload r) (Remote.clientOpts d) remote elevation a k | k <- a.agents_keys]
    there = AgentsHere plan{plan_beside = True, plan_agents = a{AgentsExe.agents_keys = map snd sent}}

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
        [ op "public-sites-tunnel" (deps (peers h : firewall h <> [keepApart h | isJust s.sites_experiments])) $ \a ->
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
    -- a laptop believes what comes from the hub to be signed in, and the
    -- hub's kernel forwards (podman turns it on): without this, another
    -- laptop or a container here could ask a laptop directly
    keepApart :: Hub -> Op
    keepApart h =
        op "public-sites-tunnel-forwards-nothing" (deps [drops "iifname", drops "oifname"]) $ \a ->
            a{help = "nothing is forwarded into or out of the tunnel", ref = mkRef "public-sites-tunnel-forwards-nothing" h.hub_interface}
      where
        drops word = Nft.rule (contramap RunNft r) Debian.nft chain (Nft.RawRule [word, "\"" <> h.hub_interface <> "\"", "drop"])
        chain = Nft.baseChain "forward" (Nft.Table ("experiments_" <> Text.replace "-" "_" h.hub_interface) Nft.Inet) (Nft.BaseChainSpec Nft.FilterChain Nft.Forward (-10) Nft.Accept)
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
                <> [signInDir s p | p@(Project _ (BehindSignIn _)) <- s.sites_projects <> map (fst . sharedProject) (maybe [] pure s.sites_experiments)]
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
    | AgentsSeed FilePath FilePath (Maybe Elsewhere)
    deriving (Eq, Show)

-- | A machine to reach over ssh.
data Elsewhere = Elsewhere (Text, Text) (Maybe FilePath) (Maybe FilePath) [(Text, Text)] (Maybe FilePath)
    deriving (Eq, Show)

instance ParseRecord Seed where
    parseRecord =
        subparser
            ( command "sites" (info seed (progDesc "every project and site of a file, or one of them"))
                <> command "agents" (info agentsSeed (progDesc "agents-exe behind the sites' shared sign-in, on this machine or, with --at, on another"))
                <> command "app" (info app (progDesc "on a machine without a public address, as its user: an app behind the tunnel"))
            )
            <**> helper
      where
        agentsSeed =
            AgentsSeed
                <$> strOption (long "file" <> metavar "PATH" <> Options.help "the agents, their endpoints and where their keys are, JSON")
                <*> strOption (long "sites" <> metavar "PATH" <> Options.help "the sites' declaration, on the machine that has them")
                <*> optional elsewhere
        elsewhere =
            Elsewhere
                <$> Options.option (reading Remote.parseLogin) (long "at" <> metavar "USER@HOST" <> Options.help "do it on this machine, over ssh, as root or a login with passwordless sudo")
                <*> optional (strOption (long "identity" <> metavar "FILE" <> Options.help "with --at: the private key to log in with (default: what ssh would use)"))
                <*> optional (strOption (long "known-hosts" <> metavar "FILE" <> Options.help "with --at: a known-hosts file of its own; a host not in it yet is accepted and added"))
                <*> many (Options.option (reading Remote.parseSshOption) (long "ssh-option" <> metavar "KEY=VALUE" <> Options.help "with --at: an ssh_config option, e.g. Port=2222 (repeatable)"))
                <*> optional (strOption (long "binaries" <> metavar "MANIFEST" <> Options.help "with --at: a JSON file naming this binary's builds per architecture (default: send this very binary)"))
        reading f = Options.eitherReader (either (Left . Text.unpack) Right . f . Text.pack)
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
    cmd <- CLI.parseCommandLine (info ((Right <$> parseRecord) <|> (Left <$> asking <**> helper)) (fullDesc <> progDesc "Small projects and kitchen-sink sites on this machine (run up as root)" <> header "salmon-sites"))
    either answer (CLI.execCommandOrSeed reportPrint configure (Track (sitesOp reportPrint))) cmd

-- | What is only read, and printed.
data Asking
    = LaptopFile FilePath Text
    | Published FilePath
    deriving (Eq, Show)

asking :: Options.Parser Asking
asking =
    subparser
        ( command "laptop-file" (info (LaptopFile <$> file <*> strOption (long "laptop" <> metavar "NAME") <**> helper) (progDesc "print a laptop's file for salmon-publish (as root: it reads the hub's key to tell its public half)"))
            <> command "published" (info (Published <$> file <**> helper) (progDesc "ask each laptop what it publishes"))
        )
  where
    file = strOption (long "file" <> metavar "PATH" <> Options.help "the declaration, JSON")

answer :: Asking -> IO ()
answer ask = case ask of
    LaptopFile path name -> do
        s <- readDeclaration path
        accepted s
        h <- maybe (fail "the file has no tunnel") pure s.sites_tunnel
        key <- ByteString.readFile (hubKeyPath h)
        (code, out, _) <- readCreateProcessWithExitCode (proc "wg" ["pubkey"]) key
        case code of
            ExitSuccess -> either (fail . Text.unpack) (LC8.putStrLn . Aeson.encode) (laptopFile s (Text.strip (Text.decodeUtf8Lenient out)) name)
            _ -> fail "wg pubkey failed"
    Published path -> do
        s <- readDeclaration path
        accepted s
        manager <- HTTP.newManager HTTP.defaultManagerSettings{HTTP.managerResponseTimeout = HTTP.responseTimeoutMicro 5000000}
        mapM_ (listOne s manager) (maybe [] (.experiments_laptops) s.sites_experiments)
  where
    accepted s = case problems s of
        [] -> pure ()
        ps -> fail (Text.unpack (Text.intercalate "; " ps))
    listOne s manager l = do
        let asked =
                HTTP.defaultRequest
                    { HTTP.host = maybe "" (Text.encodeUtf8 . (.spoke_address)) (spokeOf s l)
                    , HTTP.port = l.laptop_port
                    , HTTP.path = "/index.json"
                    , HTTP.requestHeaders = [("Host", Text.encodeUtf8 (Names.laptopHost s.sites_projects_domain l.laptop_spoke))]
                    , HTTP.redirectCount = 0
                    }
        got <- try (HTTP.withResponse asked manager (\resp -> HTTP.brReadSome (HTTP.responseBody resp) 1000000)) :: IO (Either HTTP.HttpException LByteString.ByteString)
        case got of
            Left _ -> TextIO.putStrLn (l.laptop_spoke <> "  does not answer")
            Right body -> do
                let names = publishedNames s l body
                if null names then TextIO.putStrLn (l.laptop_spoke <> "  publishes nothing") else mapM_ (\(h, access) -> TextIO.putStrLn (l.laptop_spoke <> "  https://" <> h <> (if access == Names.Public then "  PUBLIC" <> (if l.laptop_public == Just True then "" else ", which this server does not serve") else ""))) names

readDeclaration :: FilePath -> IO SitesSpec
readDeclaration = readDeclarationWithout []

-- | A declaration with what its 'additionsDir' has, but for these files.
readDeclarationWithout :: [FilePath] -> FilePath -> IO SitesSpec
readDeclarationWithout leftOut path = do
    s <- decodedFile path
    there <- doesDirectoryExist (additionsDir path)
    names <- if there then sort <$> listDirectory (additionsDir path) else pure []
    added <- mapM decodedFile [f | n <- names, takeExtension n == ".json", let f = additionsDir path </> n, f `notElem` leftOut]
    withClientIds (foldl withAddition s added)

decodedFile :: (FromJSON a) => FilePath -> IO a
decodedFile path = either (fail . ((path <> ": ") <>)) pure =<< Aeson.eitherDecodeFileStrict path

configure :: Configure IO Seed Directive
configure = Configure $ \seed -> case seed of
    Seed path only -> do
        s <- readDeclaration path
        accept (problems s) (maybe (Apply s) (`Only` s) only)
    AppSeed path -> do
        a <- decodedFile path
        accept (TunnelledApp.problems a) (App a)
    AgentsSeed path sites at -> do
        a <- decodedFile path
        templates <- mapM withTemplate (AgentsExe.agents_agents a)
        sessions <- traverse withContainerfiles (AgentsExe.agents_sessions a)
        let plan = AgentsPlan sites False a{AgentsExe.agents_agents = templates, AgentsExe.agents_sessions = sessions}
        there <- traverse destination at
        accept (AgentsExe.agentsProblems plan.plan_agents <> ["the path of the sites' declaration is not absolute" | not (isAbsolute sites)]) (maybe (AgentsHere plan) (`AgentsAt` plan) there)
  where
    withTemplate g = case AgentsExe.agent_template_file g of
        Nothing -> pure g
        Just file -> (\t -> g{AgentsExe.agent_template = Just t, AgentsExe.agent_template_file = Nothing}) <$> TextIO.readFile file
    withContainerfiles s = (\read_ -> s{AgentsExe.sessions_images = read_}) <$> mapM withContainerfile (AgentsExe.sessions_images s)
    withContainerfile i = case AgentsExe.image_containerfile i of
        Nothing -> pure i
        Just file -> (\t -> i{AgentsExe.image_build = Just t, AgentsExe.image_containerfile = Nothing}) <$> TextIO.readFile file
    destination (Elsewhere login identity knownHosts sshOptions manifest) = do
        key <- traverse makeAbsolute identity
        known <- traverse makeAbsolute knownHosts
        binaries <- case manifest of
            Just m -> (`Bootstrap.FromManifest` Nothing) <$> makeAbsolute m
            Nothing -> Bootstrap.ThisPlatformOnly <$> Self.readSelfPath_linux
        pure (Remote.destination login binaries){Remote.dest_identity = key, Remote.dest_known_hosts = known, Remote.dest_ssh_options = sshOptions}
    accept :: [Text] -> a -> IO a
    accept [] a = pure a
    accept ps _ = fail (Text.unpack (Text.intercalate "; " ps))

-- | The client ids that are in files, read: they are not secret.
withClientIds :: SitesSpec -> IO SitesSpec
withClientIds s = do
    ps <- mapM clientId s.sites_projects
    x <- traverse sharedId s.sites_experiments
    pure s{sites_projects = ps, sites_experiments = x}
  where
    clientId p = case p.project_backend of
        BehindSignIn f@SignIn{signin_client_id = Nothing, signin_client_id_file = Just path} -> do
            found <- readId path
            pure p{project_backend = BehindSignIn f{signin_client_id = Just found}}
        _ -> pure p
    sharedId x = case x.experiments_sign_in of
        i@SharedSignIn{shared_client_id = Nothing, shared_client_id_file = Just path} -> do
            found <- readId path
            pure x{experiments_sign_in = i{shared_client_id = Just found}}
        _ -> pure x
    readId path = do
        bytes <- ByteString.readFile path
        either (fail . ((path <> " ") <>) . Text.unpack) (pure . Text.decodeUtf8Lenient) (usableSecret bytes)
