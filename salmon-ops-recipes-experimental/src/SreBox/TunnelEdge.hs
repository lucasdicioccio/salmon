{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | The edge of the self-hosted tunnel (@specs\/self-hosted-tunnel.md@,
section 4, F5): one directive, run __on the edge__, composing what F2, F3 and
F4 built.

* __WireGuard hub__ ('edgeHost'): the edge is one peer of a
  "SreBox.WireGuardMesh" seed ('meshSeedFor') whose other peers are the spokes,
  each with no endpoint (they dial in) and a @\/32@. No router, so the edge
  forwards nothing between spokes, and no policy targets the edge, so its
  input chain on the interface is established\/related then drop. The
  private key is generated on the edge and never leaves it. Every node
  running @wg@ stands on a local override of AppArmor's @wg@ profile letting
  it read that key ('wgAppArmorOverride', 'WgAppArmor'; card 3494b183).
* __Prune__: 'WG.peersExactly' on the interface, after the hub, so a spoke
  removed from the directive leaves the interface under a plain @run up@.
  Its identity guard is the declared listen port and hub address.
* __microdns__: 'MicroDNS.systemdMicroDNSWith', the edge-local variant: the
  HMAC secret and microdns's self-signed certificate and key are made on the
  edge ('UnitOptions' prerequisites), the zone is one @A@ per route plus the
  apex and @ns@ ('renderZone', microdns has no wildcard), and the unit also
  restarts on a zone change. Before microdns starts: an nft rule dropping its
  web port on every interface but @lo@ ('webPortDropRule', microdns has no
  bind-address flag) and a refusal if anything but microdns holds UDP port 53
  ('port53Free', e.g. systemd-resolved's stub; salmon does not disable it).
  The binary is at 'edge_microdns_bin' already, or, with
  'edge_microdns_upload', installed there from what the turnup uploaded
  ('microdnsBinaryInstall'), and microdns restarts when that copy changes.
* __ACME__: the wildcard alone (@*.DOMAIN@, one identifier) through
  'CertSigning.acmeSignWith' with a SAN CSR, the proof posted to microdns on
  loopback ('postTxtLoopback', TLS pinned to microdns's own certificate).
  The account key, the certificate's key and the certificate stay on the edge.
* __Proxy__: "Salmon.Builtin.Nodes.Nginx.Edge", one route table, standing on
  the certificate and the hub, restarting on a renewed certificate.
* __Restart guards__ ('restartWhenStale'): after microdns's unit and after
  nginx's, a restart when the unit file or a file the unit reads changed
  after it started, because the service nodes alone missed changes in the
  Layer 2 test (F12; see the module notes).

* __Under @run serve@__ ('edge_serve', F10, optional): with
  'ServeInstall' the directive also installs a copy of this binary, the
  directive itself with 'ServeTending', and an enabled system unit running
  @salmon-tunnel run serve --up-directive@ on it ('serveUnitConfig'). The
  tending loop re-creates what a reboot loses (the WireGuard interface, the
  nft rules) and renews the certificate when its check says it expires
  within a day. A @run up@ of the installing directive stops that unit
  before the first node it has to apply ('standingDown'), so two processes
  never act on the edge at once, and starts it again at the end.

* __What @run down@ keeps__ ('keptOnDown', spec 5.2, escalation
  @5fed85bb@ option b): the WireGuard private key and its directory, and
  the ACME account key and its directory. Every spoke's configuration and
  every issued kit carry the edge's public key, and the account is what a
  CAA @accounturi=@ would pin, so a teardown followed by a turnup must find
  them again. Also kept: microdns's directory (its secret), and every
  Debian package ('packagesKept'). The rest goes: peers, routes, the zone,
  microdns, nginx, microdns's self-signed certificate, and with
  'ServeInstall' the unit, its directive, its copy of the binary and the
  loop's socket.

* __What @run down@ deletes last__ ('tunnelTeardown', escalation
  @3ca836a5@ option B): the WireGuard interface and the @tunnel_NAME@ nft
  table, after everything on the edge that stands on them, and only if each
  carries the marker salmon set when it created it ('edgeMarker': the
  interface's alias, the table's comment); one without it is left and
  reported. Taking the edge down cuts every live spoke: spokes are other
  declarations on other machines and are not ordered before it.

What is not here: getting the directive onto the edge (the turnup binary,
F6), a GCP edge (F7), and the per-route certificate fallback.
-}
module SreBox.TunnelEdge (
    -- * The directive
    EdgeSpec (..),
    Spoke (..),
    SpokeRoute (..),
    edgeSpec,
    ServeRole (..),
    WgAppArmor (..),

    -- * Pure parts
    problems,
    meshSeedFor,
    edgeHost,
    edgePeerName,
    renderZone,
    routeName,
    wildcardName,
    nginxConfig,
    dedicatedIface,
    webPortDropRule,
    webPortChain,
    port53Holders,
    port53Verdict,
    EdgePaths (..),
    edgePaths,
    microdnsSetup,
    microdnsInstallPath,
    wgAppArmorOverride,
    ServePaths (..),
    servePaths,
    serveUnitConfig,
    serveDirectiveJson,
    acmeRenewal,

    -- * Nodes
    edgeOp,
    keptOnDown,
    keptRefs,
    tunnelTeardown,
    edgeMarker,
    edgeTableName,
    edgePeerRefs,
    edgeTeardownNote,
    ifaceTeardownNote,
    tableTeardownNote,
    ifaceShowArgv,
    ifaceMarkArgv,
    ifaceDeleteArgv,
    tableShowArgv,
    tableCreateArgv,
    tableDeleteArgv,
    Ownership (..),
    ifaceOwnership,
    tableOwnership,
    tablePresence,
    chainShowArgv,
    chainPresence,
    edgeKeptNote,
    edgePackagesNote,
    microdnsDirNote,
    microdnsCertNote,
    packagesKept,
    port53Free,
    microdnsBinaryInstall,
    sameFileBytes,
    serveBinaryCopy,
    postTxtLoopback,
    restartWhenStale,
    serverChecked,
    serverVerdict,
    standingDown,
    needsApplying,
    staleVerdict,
    Binaries (..),
    debianBinaries,
    Report (..),
    InvalidEdge (..),
) where

import Control.Exception (Exception, throwIO)
import Control.Monad (unless, when)
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Lazy as LByteString
import qualified Data.Char as Char
import Data.Aeson (FromJSON (..), ToJSON (..), object, withText, (.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Foldable (toList)
import Data.List (group, nub, sort)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Text.Encoding.Error as Text
import qualified Data.X509 as X509
import qualified Data.X509.CertificateStore as X509
import qualified Data.X509.Validation as X509
import GHC.Generics (Generic)
import qualified Network.Connection as Connection
import qualified Network.HTTP.Client as HTTP
import qualified Network.HTTP.Client.TLS as HTTPS
import qualified Network.TLS as Tls
import qualified Network.TLS.Extra as Tls
import Data.Time.Clock.POSIX (POSIXTime)
import System.Directory (copyFile, doesFileExist, removeFile, renameFile)
import System.Environment (getEnvironment)
import System.Exit (ExitCode (..))
import System.FilePath (isAbsolute, splitDirectories, takeDirectory, (<.>), (</>))
import System.IO (IOMode (..), hFileSize, withBinaryFile)
import System.Posix.Files (readSymbolicLink, setFileMode)
import System.Process (CreateProcess (env), proc)
import System.Process.ByteString (readCreateProcessWithExitCode)

import Salmon.Actions.UpDown (CheckResult (..))
import Salmon.Builtin.Extension
import qualified Salmon.Builtin.Nodes.Acme as Acme
import qualified Salmon.Builtin.Nodes.AppArmor as AA
import Salmon.Builtin.Nodes.Binary (Binary, withBinary)
import qualified Salmon.Builtin.Nodes.Certificates as Certs
import qualified Salmon.Builtin.Nodes.Filesystem as FS
import qualified Salmon.Builtin.Nodes.Debian.OS as Debian
import qualified Salmon.Builtin.Nodes.Debian.Package as DebPackage
import qualified Salmon.Builtin.Nodes.Keys as Keys
import qualified Salmon.Builtin.Nodes.Netfilter as Nft
import Salmon.Builtin.Nodes.Nginx (Upstream (..))
import qualified Salmon.Builtin.Nodes.Nginx.Edge as NginxEdge
import qualified Salmon.Builtin.Nodes.Systemd as Systemd
import qualified Salmon.Builtin.Nodes.WireGuard as WG
import Salmon.Op.OpGraph (inject)
import Salmon.Op.Ref (Ref, mkRef)
import Salmon.Op.Track
import Salmon.Reporter

import SreBox.CertSigning (AcmeConfig (..), CsrNames (..))
import qualified SreBox.CertSigning as CertSigning
import SreBox.MicroDNS (MicroDNSConfig (..), MicroDNSSetup (..))
import qualified SreBox.MicroDNS as MicroDNS
import qualified SreBox.WireGuardMesh as Mesh

-------------------------------------------------------------------------------
-- the directive

-- | One route: @LABEL.DOMAIN@ proxied to the spoke's tunnel address on @PORT@.
data SpokeRoute = SpokeRoute
    { route_label :: Text
    -- ^ a single lowercase DNS label
    , route_port :: Int
    }
    deriving (Eq, Show, Generic)

instance FromJSON SpokeRoute
instance ToJSON SpokeRoute

-- | A spoke as the edge sees it. A public key is not a secret.
data Spoke = Spoke
    { spoke_name :: Text
    , spoke_address :: Text
    -- ^ a bare IPv4 address inside the subnet
    , spoke_public_key :: Text
    , spoke_routes :: [SpokeRoute]
    }
    deriving (Eq, Show, Generic)

instance FromJSON Spoke
instance ToJSON Spoke

{- | The edge directive: everything the edge needs, with the defaults written
out ('edgeSpec'). It holds no secret: the keys are made on the edge, under
'edge_state_dir'.
-}
data EdgeSpec = EdgeSpec
    { edge_name :: Text
    -- ^ the tunnel's name: lowercase letters and digits (it names the nft table)
    , edge_domain :: Text
    -- ^ the zone microdns serves, e.g. @tun.example.com@
    , edge_public_address :: Text
    -- ^ the edge's public IPv4: the zone's records and the spokes' endpoint
    , edge_wg_iface :: Text
    -- ^ dedicated to the tunnel: the prune takes over its whole peer set
    , edge_wg_port :: Int
    , edge_address :: Text
    -- ^ the hub's address inside 'edge_subnet'
    , edge_subnet :: Text
    , edge_state_dir :: FilePath
    -- ^ where the edge keeps what it makes: WireGuard key, ACME account and
    -- certificate, microdns's secret and certificate
    , edge_microdns_bin :: FilePath
    -- ^ microdns's binary on the edge: already there, or, with
    -- 'edge_microdns_upload', where the edge installs the uploaded one
    -- ('microdnsInstallPath', the only path allowed then)
    , edge_microdns_web_port :: Int
    , edge_acme_directory :: Text
    -- ^ the ACME directory URL (Let's Encrypt's, its staging, or a test CA)
    , edge_acme_email :: Text
    , edge_spokes :: [Spoke]
    , edge_serve :: Maybe ServeRole
    -- ^ absent (the default): the directive is a one-shot graph, as before
    -- F10; see 'ServeRole'
    , edge_wg_apparmor :: Maybe WgAppArmor
    -- ^ absent (the default): 'WgAppArmorLocalOverride'; see 'WgAppArmor'.
    -- Never written out when absent, so a directive without it encodes to
    -- the same bytes as before the field existed.
    , edge_microdns_upload :: Maybe FilePath
    -- ^ absent (the default): microdns is already at 'edge_microdns_bin'.
    -- Set, a microdns binary the turnup uploaded, at this path (a relative
    -- one is from the working directory of the @run@, the ssh login's home
    -- for the turnup's call): the edge installs a copy at
    -- 'edge_microdns_bin', which must then be 'microdnsInstallPath'
    -- ('microdnsBinaryInstall'). Never written out when absent, and dropped
    -- from the serve unit's directive ('serveDirectiveJson'): the loop
    -- runs the installed copy.
    , edge_acme_renew_days :: Maybe Int
    -- ^ absent (the default): the wildcard certificate is renewed
    -- 'Acme.defaultRenewalWindow' (14 days) before it expires. Set, that
    -- many days before (1 or more; keep it shorter than the CA's
    -- certificates, or every pass orders a new one). Never written out
    -- when absent; carried to the serve unit's directive when set.
    }
    deriving (Eq, Show, Generic)

{- | Whether the edge lets AppArmor's @wg@ profile read its WireGuard key
(card 3494b183). Ubuntu 26.04 ships an enforced @wg@ profile that lets
@\/usr\/bin\/wg@ open files under @\/etc\/wireguard@ only, so @wg set
IFACE private-key PATH@ fails with @fopen: Permission denied@ for the edge's
default key path.

* 'WgAppArmorLocalOverride' (the default, also when the field is absent):
  an "Salmon.Builtin.Nodes.AppArmor" local override of the @wg@ profile
  allowing @r@ on the key file ('wgAppArmorOverride'), standing on the @wg@
  package and before every node that runs @wg@. It does nothing on a host
  without the profile ('AA.AbsentSkips'), and is not declared at all when
  the key is already under @\/etc\/wireguard\/@, which the stock profile
  allows.
* 'WgAppArmorNone': no override, e.g. on a host whose @local\/wg@ holds
  site rules salmon must not take over (the override refuses such a file).
-}
data WgAppArmor = WgAppArmorLocalOverride | WgAppArmorNone
    deriving (Eq, Show, Generic)

instance ToJSON WgAppArmor where
    toJSON WgAppArmorLocalOverride = Aeson.String "local-override"
    toJSON WgAppArmorNone = Aeson.String "none"

instance FromJSON WgAppArmor where
    parseJSON = withText "edge_wg_apparmor" $ \case
        "local-override" -> pure WgAppArmorLocalOverride
        "none" -> pure WgAppArmorNone
        other -> fail ("edge_wg_apparmor: \"local-override\" or \"none\", not " <> show other)

{- | Whether the edge directive keeps itself running under @run serve@
(F10, spec 4.2 \"Reboot\" and Q5's recommended option).

* 'ServeInstall' is what the turnup sends: every node of the edge, each
  one standing the serve unit down before it applies anything
  ('standingDown'), then the unit's binary, its directive and the unit
  itself, enabled and started.
* 'ServeTending' is what that unit runs: the edge's nodes exactly as with
  no role at all, nothing about the unit (it never stops or rewrites
  itself).
-}
data ServeRole = ServeInstall | ServeTending
    deriving (Eq, Show, Generic)

instance ToJSON ServeRole where
    toJSON ServeInstall = Aeson.String "install"
    toJSON ServeTending = Aeson.String "tending"

instance FromJSON ServeRole where
    parseJSON = withText "edge_serve" $ \case
        "install" -> pure ServeInstall
        "tending" -> pure ServeTending
        other -> fail ("edge_serve: \"install\" or \"tending\", not " <> show other)

instance FromJSON EdgeSpec

-- | Generic, minus @edge_wg_apparmor@, @edge_microdns_upload@ and
-- @edge_acme_renew_days@ when absent: the serve unit's directive file
-- ('serveDirectiveJson') of an existing edge keeps its bytes.
instance ToJSON EdgeSpec where
    toJSON s = case Aeson.genericToJSON Aeson.defaultOptions s of
        Aeson.Object o ->
            Aeson.Object
                ( (if s.edge_wg_apparmor == Nothing then KeyMap.delete "edge_wg_apparmor" else id)
                    ((if s.edge_microdns_upload == Nothing then KeyMap.delete "edge_microdns_upload" else id)
                        ((if s.edge_acme_renew_days == Nothing then KeyMap.delete "edge_acme_renew_days" else id) o))
                )
        v -> v

{- | The defaults: interface @wg-NAME@ on udp\/51820, hub @10.77.0.1@ in
@10.77.0.0\/24@, state in @\/var\/lib\/salmon-tunnel\/NAME@, microdns's
binary at @\/usr\/local\/bin\/microdns@ and its web API on 8053, Let's
Encrypt's production directory, no spoke.
-}
edgeSpec :: Text -> Text -> Text -> Text -> EdgeSpec
edgeSpec name domain publicAddress email =
    EdgeSpec
        { edge_name = name
        , edge_domain = domain
        , edge_public_address = publicAddress
        , edge_wg_iface = "wg-" <> name
        , edge_wg_port = 51820
        , edge_address = "10.77.0.1"
        , edge_subnet = "10.77.0.0/24"
        , edge_state_dir = "/var/lib/salmon-tunnel" </> Text.unpack name
        , edge_microdns_bin = "/usr/local/bin/microdns"
        , edge_microdns_web_port = 8053
        , edge_acme_directory = "https://acme-v02.api.letsencrypt.org/directory"
        , edge_acme_email = email
        , edge_spokes = []
        , edge_serve = Nothing
        , edge_wg_apparmor = Nothing
        , edge_microdns_upload = Nothing
        , edge_acme_renew_days = Nothing
        }

-------------------------------------------------------------------------------
-- pure parts

-- | The ACME node's renewal window: 'edge_acme_renew_days', else 'Acme.defaultRenewalWindow'.
acmeRenewal :: EdgeSpec -> Acme.RenewalWindow
acmeRenewal s = maybe Acme.defaultRenewalWindow Acme.renewalWindowDays s.edge_acme_renew_days

-- | The edge's peer name in 'meshSeedFor' (so no spoke may take it).
edgePeerName :: Text
edgePeerName = "edge"

-- | @LABEL.DOMAIN@.
routeName :: EdgeSpec -> SpokeRoute -> Text
routeName s r = r.route_label <> "." <> s.edge_domain

-- | @*.DOMAIN@, the one name of the certificate.
wildcardName :: EdgeSpec -> Text
wildcardName s = "*." <> s.edge_domain

{- | The mesh: the edge with an endpoint, every spoke without (each dials in
and keeps the path open), one policy per spoke letting the edge reach that
spoke's route ports (it is what a host spoke's input chain needs; the edge's
own chain gets none), no router.

The edge's own public key is the first argument. It only shows in a
spoke's view (@Mesh.genHost seed SPOKE@, the turnup's job, F6), which needs
the real key, read back from the edge once it has made it. The edge's own
view does not carry its own key, so 'edgeHost' passes a placeholder.
-}
meshSeedFor :: Text -> EdgeSpec -> Mesh.MeshSeed
meshSeedFor edgePublicKey s =
    Mesh.MeshSeed
        { Mesh.mesh_subnet = s.edge_subnet
        , Mesh.mesh_iface = s.edge_wg_iface
        , Mesh.mesh_port = s.edge_wg_port
        , Mesh.mesh_privkey_path = (edgePaths s).path_wg_private_key
        , Mesh.mesh_peers = edgePeer : fmap spokePeer s.edge_spokes
        , Mesh.mesh_policies =
            [ Mesh.Policy [edgePeerName] [spokeGroup sp] Mesh.Tcp [Mesh.PortRange p p | p <- ports]
            | sp <- s.edge_spokes
            , let ports = uniq (route_port <$> sp.spoke_routes)
            , not (null ports)
            ]
        , Mesh.mesh_routers = []
        }
  where
    edgePeer =
        Mesh.PeerDecl
            { Mesh.peer_name = edgePeerName
            , Mesh.peer_addr = s.edge_address
            , Mesh.peer_pubkey = edgePublicKey
            , Mesh.peer_endpoint = Just (s.edge_public_address <> ":" <> tshow s.edge_wg_port)
            , Mesh.peer_groups = [edgePeerName]
            , Mesh.peer_keepalive = Nothing
            , Mesh.peer_follow_endpoint = Nothing
            }
    spokePeer :: Spoke -> Mesh.PeerDecl
    spokePeer sp =
        Mesh.PeerDecl
            { Mesh.peer_name = sp.spoke_name
            , Mesh.peer_addr = sp.spoke_address
            , Mesh.peer_pubkey = sp.spoke_public_key
            , Mesh.peer_endpoint = Nothing
            , Mesh.peer_groups = [spokeGroup sp]
            , Mesh.peer_keepalive = Nothing
            , Mesh.peer_follow_endpoint = Nothing
            }
    spokeGroup :: Spoke -> Text
    spokeGroup sp = "spoke-" <> sp.spoke_name
    uniq :: [Int] -> [Int]
    uniq = nub . sort

-- | The edge's view of the mesh, or every refusal.
edgeHost :: EdgeSpec -> Either [Text] Mesh.HostSpec
edgeHost s = either (Left . fmap Mesh.renderError) Right (Mesh.genHost (meshSeedFor ownKeyUnused s) edgePeerName)
  where
    -- not a base64 key, so it equals no spoke's (the mesh refuses a shared key)
    ownKeyUnused = "(the edge's own key: not in its own view)"

-- | The interface the prune may take over, identified by its port and hub address.
dedicatedIface :: EdgeSpec -> WG.DedicatedIface
dedicatedIface s =
    WG.DedicatedIface
        { WG.dedicatedName = s.edge_wg_iface
        , WG.dedicatedListenPort = s.edge_wg_port
        , WG.dedicatedAddress = WG.Ipv4Cidr s.edge_address prefixLen
        }
  where
    prefixLen = maybe 32 snd (Mesh.parseCidr s.edge_subnet)

{- | microdns's zone file: the apex, @ns@ and one @A@ per route, all to the
edge's public address, in declared order. microdns has no wildcard and no
SOA\/NS records (spec 4.3.1); the @_acme-challenge@ TXT is posted through
its API during an order, not written here.
-}
renderZone :: EdgeSpec -> Text
renderZone s =
    Text.unlines
        [ "A " <> name <> ". " <> s.edge_public_address
        | name <- s.edge_domain : ("ns." <> s.edge_domain) : [routeName s r | sp <- s.edge_spokes, r <- sp.spoke_routes]
        ]

-- | Where the edge keeps what it makes.
data EdgePaths = EdgePaths
    { path_wg_private_key :: FilePath
    , path_acme_account_dir :: FilePath
    , path_cert_pem :: FilePath
    , path_cert_key_dir :: FilePath
    , path_cert_csr_dir :: FilePath
    , path_microdns_dir :: FilePath
    }
    deriving (Eq, Show)

edgePaths :: EdgeSpec -> EdgePaths
edgePaths s =
    EdgePaths
        { path_wg_private_key = d </> "wireguard" </> "private.key"
        , path_acme_account_dir = d </> "acme" </> "account"
        , path_cert_pem = d </> "acme" </> "cert" </> "wildcard.pem"
        , path_cert_key_dir = d </> "acme" </> "key"
        , path_cert_csr_dir = d </> "acme" </> "csr"
        , path_microdns_dir = d </> "microdns"
        }
  where
    d = s.edge_state_dir

{- | Where the edge installs an uploaded microdns ('edge_microdns_upload'):
@STATE_DIR\/bin\/microdns@, a file of the edge's own, so its @run down@
may remove it.
-}
microdnsInstallPath :: EdgeSpec -> FilePath
microdnsInstallPath s = s.edge_state_dir </> "bin" </> "microdns"

-- | The ACME account key's file name, in 'path_acme_account_dir'.
accountKeyName :: Text
accountKeyName = "account.jwk"

certKey :: EdgeSpec -> Certs.Key
certKey s = Certs.Key Certs.RSA2048 (edgePaths s).path_cert_key_dir "wildcard.key"

-- | The proxy: one route table, the wildcard certificate for every route.
nginxConfig :: EdgeSpec -> NginxEdge.EdgeConfig
nginxConfig s =
    NginxEdge.edgeConfig
        (NginxEdge.EdgeTls (edgePaths s).path_cert_pem (Certs.keyPath (certKey s)))
        [ NginxEdge.Route (routeName s r) (Upstream sp.spoke_address r.route_port) Nothing
        | sp <- s.edge_spokes
        , r <- sp.spoke_routes
        ]

-- | The input chain the web-port rule lives in: a table of the tunnel's own, policy accept.
webPortChain :: EdgeSpec -> Nft.Chain
webPortChain s =
    Nft.baseChain
        "microdns-web"
        (Nft.Table (edgeTableName s) Nft.Inet)
        (Nft.BaseChainSpec Nft.FilterChain Nft.Input 0 Nft.Accept)

{- | Drops microdns's web port on every interface but loopback: microdns
binds it on @0.0.0.0@ with no flag to change that, and @GET \/registrations@
answers without the HMAC (spec 4.3.1). Written as @nft list@ prints it, since
the rule's check matches the listed text.
-}
webPortDropRule :: EdgeSpec -> Nft.Rule
webPortDropRule s = Nft.RawRule ["iifname", "!=", "\"lo\"", "tcp", "dport", tshow s.edge_microdns_web_port, "drop"]

{- | The processes holding UDP port 53, from @ss -H -lunp sport = :53@ (one
per socket; @?@ when @ss@ could not see the owner).
-}
port53Holders :: Text -> [Text]
port53Holders out = [holder l | l <- Text.lines out, not (Text.null (Text.strip l))]
  where
    holder l = case Text.breakOn "((\"" l of
        (_, rest) | not (Text.null rest) -> Text.takeWhile (/= '"') (Text.drop 3 rest)
        _ -> "?"

{- | 'Success' when nothing but microdns holds UDP port 53, else 'Failure'
naming the holders: microdns binds @0.0.0.0:53@ and would not start beside,
e.g., systemd-resolved's stub on @127.0.0.53:53@.
-}
port53Verdict :: [Text] -> CheckResult
port53Verdict holders = case filter (/= "microdns") holders of
    [] -> Success
    others ->
        Failure
            ( "udp port 53 is held by "
                <> Text.intercalate ", " (uniqText others)
                <> ": microdns binds 0.0.0.0:53 and would not start; free the port (for systemd-resolved, DNSStubListener=no), salmon does not"
            )
  where
    uniqText = nub . sort

-------------------------------------------------------------------------------
-- validation

{- | Every refusal at once; empty when the directive is sound. The mesh's own
(addresses, subnet, duplicate names and keys) and the proxy's
('NginxEdge.validate') are included.
-}
problems :: EdgeSpec -> [Text]
problems s =
    mconcat
        [ ["tunnel name " <> q s.edge_name <> " is not 1 to 12 lowercase letters or digits" | not (tunnelName s.edge_name)]
        , ["domain " <> q s.edge_domain <> " is not a lowercase DNS name of at least two labels" | not (domainName s.edge_domain)]
        , ["public address " <> q s.edge_public_address <> " is not an IPv4 address" | Mesh.parseIpv4 s.edge_public_address == Nothing]
        , ["interface name " <> q s.edge_wg_iface <> " is not 1 to 15 of [a-z0-9_.-]" | not (ifaceName s.edge_wg_iface)]
        , [what <> " " <> tshow p <> " is not a port" | (what, p) <- [("wireguard port", s.edge_wg_port), ("microdns web port", s.edge_microdns_web_port)], p < 1 || p > 65535]
        , ["microdns web port " <> tshow s.edge_microdns_web_port <> " collides with 53, 80 or 443" | s.edge_microdns_web_port `elem` [53, 80, 443]]
        , ["path " <> q (Text.pack p) <> " is not absolute" | p <- [s.edge_state_dir, s.edge_microdns_bin], not (isAbsolute p)]
        , ["edge_microdns_upload is empty" | Just u <- [s.edge_microdns_upload], null u]
        , [ "edge_microdns_bin " <> q (Text.pack s.edge_microdns_bin) <> " is not " <> q (Text.pack (microdnsInstallPath s)) <> ": with edge_microdns_upload the edge installs microdns there, and only there"
          | Just _ <- [s.edge_microdns_upload]
          , s.edge_microdns_bin /= microdnsInstallPath s
          ]
        , ["acme directory " <> q s.edge_acme_directory <> " is not an https:// URL" | not ("https://" `Text.isPrefixOf` s.edge_acme_directory)]
        , ["acme email " <> q s.edge_acme_email <> " is not an address" | not (email s.edge_acme_email)]
        , ["edge_acme_renew_days " <> tshow d <> " is not 1 or more" | Just d <- [s.edge_acme_renew_days], d < 1]
        , ["spoke " <> q sp.spoke_name <> " has route " <> q r.route_label <> ", which is not a single lowercase DNS label" | sp <- s.edge_spokes, r <- sp.spoke_routes, not (dnsLabel r.route_label)]
        , ["route " <> q l <> " is reserved (the zone's name server)" | l <- labels, l == "ns"]
        , ["route " <> q l <> " is declared more than once" | l <- duplicates labels]
        , ["spoke " <> q sp.spoke_name <> " route " <> q r.route_label <> " has port " <> tshow r.route_port <> ", which is not a port" | sp <- s.edge_spokes, r <- sp.spoke_routes, r.route_port < 1 || r.route_port > 65535]
        , either id (const []) (edgeHost s)
        , NginxEdge.validate (nginxConfig s)
        , [ "the serve unit's socket " <> q (Text.pack sock) <> " is longer than a unix socket path may be (100 bytes here)"
          | Just _ <- [s.edge_serve]
          , let sock = (servePaths s).serve_socket
          , length sock > 100
          ]
        ]
  where
    q t = "\"" <> t <> "\""
    labels = [r.route_label | sp <- s.edge_spokes, r <- sp.spoke_routes]
    duplicates xs = [x | (x : _ : _) <- group (sort xs)]
    tunnelName n = not (Text.null n) && Text.length n <= 12 && Text.all (\c -> Char.isAsciiLower c || Char.isDigit c) n
    ifaceName n = not (Text.null n) && Text.length n <= 15 && Text.all (\c -> Char.isAsciiLower c || Char.isDigit c || c `elem` ("_.-" :: String)) n
    dnsLabel l =
        not (Text.null l)
            && Text.length l <= 63
            && Text.all (\c -> Char.isAsciiLower c || Char.isDigit c || c == '-') l
            && Text.head l /= '-'
            && Text.last l /= '-'
    domainName d = let ls = Text.splitOn "." d in length ls >= 2 && Text.length d <= 240 && all dnsLabel ls
    email e = case Text.splitOn "@" e of
        [u, h] -> not (Text.null u) && domainName h && not (Text.any (\c -> Char.isSpace c || c `elem` ("<>\"" :: String)) e)
        _ -> False

newtype InvalidEdge = InvalidEdge [Text]
    deriving (Show)

instance Exception InvalidEdge

tshow :: (Show a) => a -> Text
tshow = Text.pack . show

-------------------------------------------------------------------------------
-- nodes

data Report
    = RunMesh !Mesh.Report
    | RunPrune !WG.Report
    | RunMicroDNS !MicroDNS.Report
    | RunNft !Nft.Report
    | RunAcme !CertSigning.Report
    | RunProxy !Systemd.Report
    | RunAppArmor !AA.Report
    | TeardownLeft !Text
    -- ^ @run down@ left the interface or the nft table: salmon cannot prove
    -- it made it ('tunnelTeardown'); names and the marker only
    deriving (Show)

data Binaries = Binaries
    { bin_mesh :: Mesh.Binaries
    , bin_nginx :: Track' (Binary "nginx")
    , bin_systemctl :: Track' (Binary "systemctl")
    , bin_openssl :: Track' (Binary "openssl")
    , bin_apparmor_parser :: Track' (Binary "apparmor_parser")
    -- ^ used only by the @wg@ profile's local override ('wgAppArmorOverride')
    }

-- | Every binary from its Debian package.
debianBinaries :: Binaries
debianBinaries =
    Binaries
        { bin_mesh = Mesh.Binaries Debian.wg Debian.ip Debian.nft Debian.sysctl
        , bin_nginx = Debian.nginx
        , bin_systemctl = Debian.systemctl
        , bin_openssl = Debian.openssl
        , -- installs nothing: the override acts only where the wg profile
          -- exists, and the profile comes with AppArmor's own userspace,
          -- apparmor_parser included; installing AppArmor on a host without
          -- it is not the edge's business
          bin_apparmor_parser = ignoreTrack
        }

{- | The local override of AppArmor's @wg@ profile the edge declares (see
'WgAppArmor'), or 'Nothing': with 'WgAppArmorNone', or when the key is
already under @\/etc\/wireguard\/@ (the stock profile's
@\@{etc_rw}\/wireguard\/{,**}@ rule allows it).
-}
wgAppArmorOverride :: EdgeSpec -> Maybe AA.LocalOverride
wgAppArmorOverride s = case s.edge_wg_apparmor of
    Just WgAppArmorNone -> Nothing
    _
        | allowedByStockProfile -> Nothing
        | otherwise -> Just (AA.LocalOverride "wg" [AA.Allow (Text.pack key) "r"] AA.AbsentSkips)
  where
    key = (edgePaths s).path_wg_private_key
    parts = splitDirectories key
    allowedByStockProfile = take 3 parts == ["/", "etc", "wireguard"] && length parts > 3 && ".." `notElem` parts

-- | microdns's setup on the edge: every local path is under the state directory.
microdnsSetup :: EdgeSpec -> MicroDNSSetup
microdnsSetup s =
    MicroDNSSetup
        { microdns_setup_localBinPath = s.edge_microdns_bin
        , microdns_setup_apex = s.edge_domain <> "."
        , microdns_setup_portnum = s.edge_microdns_web_port
        , microdns_setup_localPemPath = d </> "cert.pem"
        , microdns_setup_localKeyPath = Certs.keyPath (microdnsKey s)
        , microdns_setup_localSecretPath = d </> "hmac.secret"
        , microdns_setup_zoneFileContents = renderZone s
        }
  where
    d = (edgePaths s).path_microdns_dir

microdnsKey :: EdgeSpec -> Certs.Key
microdnsKey s = Certs.Key Certs.RSA2048 ((edgePaths s).path_microdns_dir </> "key") "cert.key"

{- | The edge. A directive 'problems' objects to becomes one node that throws
them (they are in its @notes@ too: names, addresses, ports and paths only).
-}
edgeOp :: Reporter Report -> Binaries -> EdgeSpec -> Op
edgeOp r bins s = case (problems s, edgeHost s) of
    ([], Right host) -> case s.edge_serve of
        Just ServeInstall -> packagesKept (served r bins s (standingDown (serveUnit s) (build host)))
        Just ServeTending -> build host
        Nothing -> build host
    (ps, _) ->
        op "tunnel-edge-refused" nodeps $ \actions ->
            actions
                { help = "refuses an invalid tunnel edge directive " <> s.edge_name
                , notes = ps
                , ref = mkRef "tunnel-edge-refused" s.edge_name
                , up = throwIO (InvalidEdge ps)
                }
  where
    build host =
        packagesKept $ keptOnDown s $ tunnelTeardown r s $ op "tunnel-edge" (deps [proxyFresh]) $ \actions ->
            actions
                { help = "tunnel edge " <> s.edge_name <> " for *." <> s.edge_domain <> "; run down cuts every live spoke"
                , notes = [edgePackagesNote, edgeTeardownNote s]
                , ref = mkRef "tunnel-edge" s.edge_name
                }
      where
        paths = edgePaths s

        -- every node that runs wg stands on the wg profile's local override,
        -- itself standing on the wg package (whose installation may be what
        -- brings the profile); without an override, the mesh's binaries as given
        meshBins = case wgAppArmorOverride s of
            Nothing -> bins.bin_mesh
            Just o ->
                let wgOverride = AA.localOverride (contramap RunAppArmor r) bins.bin_apparmor_parser AA.defaultLayout o
                    plainWg = Mesh.binWg bins.bin_mesh
                 in bins.bin_mesh{Mesh.binWg = Track $ \b -> wgOverride `inject` run plainWg b}

        hub :: Op
        hub = serverChecked s (Mesh.hostOp (contramap RunMesh r) meshBins host)

        -- after the hub, so the interface has its port and address (the
        -- prune's identity guard) and the declared peers are in place
        prune :: Op
        prune =
            WG.peersExactly
                (contramap RunPrune r)
                meshBins.binWg
                meshBins.binIp
                (dedicatedIface s)
                [WG.PeerKeyValue sp.spoke_public_key | sp <- s.edge_spokes]
                `inject` hub

        tunnel :: Op
        tunnel = op "tunnel-edge-wireguard" (deps [prune]) $ \actions -> actions{help = "wireguard hub " <> s.edge_wg_iface <> ", peers exactly as declared"}

        -- microdns ----------------------------------------------------------
        setup = microdnsSetup s
        dns_r = contramap RunMicroDNS r

        secret :: Op
        secret = MicroDNS.dnsSecretFile dns_r setup.microdns_setup_localSecretPath

        selfCert :: Op
        selfCert =
            Certs.selfSignForDays
                365
                (contramap MicroDNS.SelfSign dns_r)
                bins.bin_openssl
                ( Certs.SelfSigned
                    setup.microdns_setup_localPemPath
                    (Certs.SigningRequest (Certs.Domain "127.0.0.1") (microdnsKey s) (paths.path_microdns_dir </> "csr") "cert.csr")
                )

        webDrop :: Op
        webDrop = Nft.rule (contramap RunNft r) meshBins.binNft (webPortChain s) (webPortDropRule s)

        -- only with an uploaded binary: its copy at the install path
        microdnsBinary :: [Op]
        microdnsBinary = [microdnsBinaryInstall u s.edge_microdns_bin | Just u <- [s.edge_microdns_upload]]

        microdnsPrereqs :: Track' MicroDNSSetup
        microdnsPrereqs = Track $ \_ ->
            op "tunnel-edge-microdns-prerequisites" (deps ([secret, selfCert, webDrop, port53Free] <> microdnsBinary)) id

        microdns :: Op
        microdns =
            MicroDNS.systemdMicroDNSWith
                dns_r
                MicroDNS.defaultUnitOptions{MicroDNS.unit_watch_zone = True, MicroDNS.unit_prerequisites = Just microdnsPrereqs}
                setup

        -- ACME ----------------------------------------------------------------
        acme :: Op
        acme =
            CertSigning.acmeSignWith
                (contramap RunAcme r)
                bins.bin_openssl
                CommonNameAndSAN
                acmeConfig
                (Track $ const microdnsFresh)
                (Certs.Domain (wildcardName s), "_acme-challenge")

        acmeConfig :: AcmeConfig
        acmeConfig =
            AcmeConfig
                { acme_cfg_account =
                    Acme.Account
                        { Acme.accountBaseUrl = s.edge_acme_directory
                        , Acme.accountKey = Keys.JWKKeyPair Keys.RSA2048 paths.path_acme_account_dir accountKeyName
                        , Acme.accountEmail = Acme.Email s.edge_acme_email
                        }
                , acme_cfg_pemPath = const paths.path_cert_pem
                , acme_cfg_csr = \d -> Certs.SigningRequest d (certKey s) paths.path_cert_csr_dir "wildcard.csr"
                , acme_cfg_dns =
                    MicroDNSConfig
                        { microdns_cfg_domainName = s.edge_domain
                        , microdns_cfg_apex = s.edge_domain <> "."
                        , microdns_cfg_portnum = s.edge_microdns_web_port
                        , microdns_cfg_postTxt =
                            postTxtLoopback setup.microdns_setup_localPemPath setup.microdns_setup_localSecretPath s.edge_microdns_web_port
                        , microdns_cfg_key = microdnsKey s
                        , microdns_cfg_pemPath = setup.microdns_setup_localPemPath
                        , microdns_cfg_secretPath = setup.microdns_setup_localSecretPath
                        , microdns_cfg_selfCsr = Certs.SigningRequest (Certs.Domain "127.0.0.1") (microdnsKey s) (paths.path_microdns_dir </> "csr") "cert.csr"
                        , microdns_cfg_zonefileContents = renderZone s
                        }
                , acme_cfg_renewal = acmeRenewal s
                }

        -- proxy ---------------------------------------------------------------
        proxy :: Op
        proxy =
            NginxEdge.setup
                (contramap RunProxy r)
                bins.bin_systemctl
                bins.bin_nginx
                (Track $ const (op "tunnel-edge-proxy-prerequisites" (deps [acme, tunnel]) id))
                (nginxConfig s)

        -- restart guards ------------------------------------------------------
        -- A unit is restarted when its unit file, or a file it reads, changed
        -- after it started ('restartWhenStale'). The service
        -- nodes alone miss two cases, both seen in the Layer 2 test (module
        -- notes): their check reads NeedDaemonReload, which the first service
        -- node's daemon-reload of a pass clears for every other unit (a new
        -- route rewrites microdns's unit, through the zone, and nginx's,
        -- through the table; microdns went first and nginx was skipped, still
        -- serving the old table, as was a package's nginx already running
        -- under the unit name the edge replaces); and the unit file's watch
        -- line is computed before the watched files are rewritten in the same
        -- pass, so the change reaches the unit only on the next pass.
        proxyFresh :: Op
        proxyFresh =
            let ncfg = nginxConfig s
                cfg = NginxEdge.systemdConfig ncfg
                target = Systemd.config_target cfg
             in restartIfStale target ((Systemd.config_unit_dir cfg </> Text.unpack target) : NginxEdge.watchedFiles ncfg) proxy

        microdnsFresh :: Op
        -- the installed binary too, when there is one (in both the installing
        -- and the tending directive): it is rewritten only when an upload differs
        microdnsFresh =
            restartIfStale
                MicroDNS.unitTarget
                ([MicroDNS.unitFilePath, MicroDNS.zoneFilePath] <> [s.edge_microdns_bin | s.edge_microdns_bin == microdnsInstallPath s])
                microdns

        restartIfStale :: Systemd.UnitTarget -> [FilePath] -> Op -> Op
        restartIfStale target files service =
            restartWhenStale (contramap RunProxy r) bins.bin_systemctl target files service

-------------------------------------------------------------------------------
-- what run down keeps

-- | Said in the notes of every node 'keptOnDown' keeps.
edgeKeptNote :: Text
edgeKeptNote = "kept by `run down`: every spoke and kit holds the edge's public key, and the ACME account is what a CAA accounturi= pins"

{- | The nodes 'keptOnDown' keeps: the WireGuard private key (@wg-write-pk@,
which has no @down@ already) and its directory, the ACME account key
(@jwk@, no @down@ either) and its directory. The account key's directory is
a plain 'FS.dir', whose @down@ refuses a non-empty directory: without this a
@run down@ of the edge reported it as failed, and a failed @down@ blocks
the nodes it stands on. The WireGuard key's directory was one too; since
feature @4c2a80a0@ the mesh host under the hub declares it as a
@shared-directory@ (no @down@), and it is that node which carries the note.
-}
keptRefs :: EdgeSpec -> [Ref]
keptRefs s =
    [ mkRef "wg-write-pk" p.path_wg_private_key
    , mkRef "shared-directory" (takeDirectory p.path_wg_private_key)
    , mkRef "jwk" (p.path_acme_account_dir, accountKeyName)
    , mkRef "directory" p.path_acme_account_dir
    ]
  where
    p = edgePaths s

{- | The edge's graph with 'keptRefs'' @down@ made a no-op and
'edgeKeptNote' added to their notes; every other node as it is. An @fmap@
over the whole graph on purpose: each of these nodes may be declared more
than once (the key's directory under the key and under the hub), and every
occurrence must say the same thing, or the fold would see two
representatives.

What @run down@ still does not keep: the certificate, its key and its CSR,
under "Salmon.Builtin.Nodes.Certificates"'s retained directories, are
renamed aside (a later @run up@ orders a new certificate); microdns's HMAC
secret and its self-signed certificate likewise.
-}
keptOnDown :: EdgeSpec -> Op -> Op
keptOnDown s = fmap (fmap keep)
  where
    kept = keptRefs s
    keep :: Extension -> Extension
    keep ext
        | ext.ref `elem` kept = ext{down = pure (), notes = ext.notes <> [edgeKeptNote | edgeKeptNote `notElem` ext.notes]}
        | ext.ref == microdnsDirRef = ext{down = pure (), notes = ext.notes <> [microdnsDirNote | microdnsDirNote `notElem` ext.notes]}
        | ext.ref == microdnsCertRef =
            ext
                { down = do
                    present <- doesFileExist microdnsPem
                    when present (removeFile microdnsPem)
                , notes = ext.notes <> [microdnsCertNote | microdnsCertNote `notElem` ext.notes]
                }
        | otherwise = ext
    microdnsDirRef = mkRef "directory" (edgePaths s).path_microdns_dir
    microdnsPem = (microdnsSetup s).microdns_setup_localPemPath
    microdnsCertRef = mkRef "openssl-selfsign" microdnsPem

{- | Said on microdns's self-signed certificate, whose @down@ 'keptOnDown'
makes remove the file. "Salmon.Builtin.Nodes.Certificates"'s @selfSign@
has no @down@ and checks only the expiry, while its key's retained
directory is renamed aside on @down@: after a @run down@ the next @run up@
made a new key and kept the old certificate, microdns served a key and a
certificate that do not match, and the ACME node's pinned TLS call to it
failed (@cannot verify CertificateVerify@), seen in the Layer 2 run. The
certificate is public; removing it makes the next @run up@ sign one for the
new key.
-}
microdnsCertNote :: Text
microdnsCertNote = "removed by `run down`: its key is renamed aside then, and the next run up signs a certificate for the new key"

{- | Said on microdns's state directory, which 'keptOnDown' keeps: no node
removes microdns's HMAC secret or its self-signed certificate (the
secret file and the certificate have no @down@, and the certificate's key
and CSR are renamed aside inside it by their retained directories), so the
directory is never empty on the way down and its plain 'FS.dir' @down@
failed (seen in the Layer 2 run). Kept like @acme\/@, which has no
directory node and holds the same kind of renamed-aside files.
-}
microdnsDirNote :: Text
microdnsDirNote = "kept by `run down`: microdns's secret and certificate stay in it, and the retained key and CSR are renamed aside inside it"

{- | Every Debian package node's @down@ made a no-op
('DebPackage.packagesKept', which lives in salmon-ops since feature
@cb9ccf13@); applied over the whole edge, the serve layer included (which
declares @systemd@ itself).

The edge keeps every package on @run down@: its packages are the machine's
(@systemd@, @iproute2@, @openssl@ are among them), not the tunnel's, and
spec 5.2 lists what @run down@ removes (routes, proxy configuration, peers),
not packages. Found by the Layer 2 run: each @deb@ node's @down@ ran
@apt-get remove -q PKG@, which failed only because apt asks for
confirmation (and refuses @systemd@ as protected), and the failures blocked
the rest of the teardown. Only @down@ changes, so no package node's
representative does; 'edgePackagesNote' on the edge's root says so.
-}
packagesKept :: Op -> Op
packagesKept = DebPackage.packagesKept

-- | Said on the edge's root: what 'keptOnDown' does to package nodes.
edgePackagesNote :: Text
edgePackagesNote = "run down removes no Debian package: they are the machine's, not the tunnel's"

-------------------------------------------------------------------------------
-- what run down deletes: the interface and the nft table (feature fbe643eb)

{- | The marker salmon puts on the two things the edge creates outside its
state directory, and only when it creates them: the WireGuard interface's
alias (@ip link set dev IFACE alias MARK@) and the nft table's comment
(@nft add table inet TABLE { comment "MARK" ; }@). @salmon:tunnel:NAME@,
the description "SreBox.TunnelTurnup" puts on the GCP edge's firewall rules.
-}
edgeMarker :: EdgeSpec -> Text
edgeMarker s = "salmon:tunnel:" <> s.edge_name

-- | @tunnel_NAME@: the nft table of the tunnel's own (microdns's web port drop).
edgeTableName :: EdgeSpec -> Text
edgeTableName s = "tunnel_" <> s.edge_name

-- | @ip -j link show dev IFACE@: whether the interface is there, and its alias.
ifaceShowArgv :: EdgeSpec -> [String]
ifaceShowArgv s = ["-j", "link", "show", "dev", Text.unpack s.edge_wg_iface]

-- | @ip link set dev IFACE alias MARK@, run only by the @up@ that created the interface.
ifaceMarkArgv :: EdgeSpec -> [String]
ifaceMarkArgv s = ["link", "set", "dev", Text.unpack s.edge_wg_iface, "alias", Text.unpack (edgeMarker s)]

-- | @ip link del dev IFACE@, run only on an interface carrying the marker.
ifaceDeleteArgv :: EdgeSpec -> [String]
ifaceDeleteArgv s = ["link", "del", "dev", Text.unpack s.edge_wg_iface]

-- | @nft -j list table inet TABLE@: whether the table is there, and its comment.
tableShowArgv :: EdgeSpec -> [String]
tableShowArgv s = ["-j", "list", "table", "inet", Text.unpack (edgeTableName s)]

{- | @nft add table inet TABLE { comment "MARK" ; }@, run only when the table
is absent. On a table that exists, @nft add table@ with a comment changes
nothing (seen with nftables 1.1.6 on kernel 7.0): it would not mark an
operator's table either, but the @up@ does not rely on it.
-}
tableCreateArgv :: EdgeSpec -> [String]
tableCreateArgv s = ["add", "table", "inet", Text.unpack (edgeTableName s), "{", "comment", "\"" <> Text.unpack (edgeMarker s) <> "\"", ";", "}"]

-- | @nft delete table inet TABLE@ (its chains and rules with it), run only on a table carrying the marker.
tableDeleteArgv :: EdgeSpec -> [String]
tableDeleteArgv s = ["delete", "table", "inet", Text.unpack (edgeTableName s)]

-- | @nft list chain inet TABLE microdns-web@: whether the web-port chain is there (its @check@).
chainShowArgv :: EdgeSpec -> [String]
chainShowArgv s = let c = webPortChain s in ["list", "chain", "inet", Text.unpack (Nft.tableName (Nft.chainTable c)), Text.unpack (Nft.chainName c)]

{- | The table's @check@ (feature @133a1b15@), from the same read as its
@down@: there, whoever made it, is 'Success' (the @up@ would add nothing);
absent is 'Failure', so @run up@ and @serve@'s tending create it again (with
the marker); a read that fails otherwise is 'Unknown'.
-}
tablePresence :: Text -> ExitCode -> ByteString.ByteString -> ByteString.ByteString -> CheckResult
tablePresence marker code out err = case tableOwnership marker code out err of
    Absent -> Failure "no such nft table"
    Undetermined _ -> Unknown
    _ -> Success

{- | The web-port chain's @check@ (feature @133a1b15@), from @nft list chain@:
listed is 'Success'; @No such file or directory@ (no chain, or no table) is
'Failure'; anything else is 'Unknown'. Without it the chain is 'Immaterial'
and a table deleted under @serve@ came back empty, the drop rule failing on
the missing chain for ever.
-}
chainPresence :: ExitCode -> ByteString.ByteString -> CheckResult
chainPresence code err = case code of
    ExitSuccess -> Success
    ExitFailure _
        | "No such file or directory" `Text.isInfixOf` Text.decodeUtf8With Text.lenientDecode err -> Failure "no such nft chain"
        | otherwise -> Unknown

-- | Whose an interface or a table is, as far as @run down@ can tell.
data Ownership
    = -- | it carries 'edgeMarker'
      Ours
    | -- | not there: nothing to delete
      Absent
    | -- | there, without the marker: left
      Foreign
    | -- | the read failed in another way: the @down@ throws rather than guess
      Undetermined !Text
    deriving (Eq, Show)

{- | From @ip -j link show dev IFACE@ (exit code, standard output, standard
error): absent when @ip@ says the device does not exist; ours when the one
link's @ifalias@ is exactly the marker; foreign when it has another alias or
none.
-}
ifaceOwnership :: Text -> ExitCode -> ByteString.ByteString -> ByteString.ByteString -> Ownership
ifaceOwnership marker code out err = case code of
    ExitFailure _
        | "does not exist" `Text.isInfixOf` decodedErr -> Absent
        | otherwise -> Undetermined ("ip link show failed: " <> decodedErr)
    ExitSuccess -> case Aeson.decodeStrict out of
        Just [Aeson.Object o] -> case KeyMap.lookup "ifalias" o of
            Just (Aeson.String a) | a == marker -> Ours
            _ -> Foreign
        _ -> Undetermined "ip -j link show did not print one link"
  where
    decodedErr = Text.strip (Text.decodeUtf8With Text.lenientDecode err)

{- | From @nft -j list table inet TABLE@: absent when @nft@ says there is no
such table (@No such file or directory@); ours when the table object's
@comment@ is exactly the marker; foreign when it has another comment or none.
-}
tableOwnership :: Text -> ExitCode -> ByteString.ByteString -> ByteString.ByteString -> Ownership
tableOwnership marker code out err = case code of
    ExitFailure _
        | "No such file or directory" `Text.isInfixOf` decodedErr -> Absent
        | otherwise -> Undetermined ("nft list table failed: " <> decodedErr)
    ExitSuccess -> case Aeson.decodeStrict out of
        Just (Aeson.Object top)
            | Just (Aeson.Array items) <- KeyMap.lookup "nftables" top
            , (t : _) <- [t | Aeson.Object item <- toList items, Just (Aeson.Object t) <- [KeyMap.lookup "table" item]] ->
                case KeyMap.lookup "comment" t of
                    Just (Aeson.String c) | c == marker -> Ours
                    _ -> Foreign
        _ -> Undetermined "nft -j list table printed no table"
  where
    decodedErr = Text.strip (Text.decodeUtf8With Text.lenientDecode err)

-- | Said on the interface node.
ifaceTeardownNote :: EdgeSpec -> Text
ifaceTeardownNote s =
    "run down deletes "
        <> s.edge_wg_iface
        <> " if its alias is "
        <> edgeMarker s
        <> " (set only by the run up that created it); one without it is left and reported. "
        <> spokesCutText

-- | Said on the nft table node.
tableTeardownNote :: EdgeSpec -> Text
tableTeardownNote s =
    "run down deletes the table "
        <> edgeTableName s
        <> " if its comment is "
        <> edgeMarker s
        <> " (set only by the run up that created it); one without it is left and reported"

-- | Said on the edge's root.
edgeTeardownNote :: EdgeSpec -> Text
edgeTeardownNote s =
    "run down deletes the interface "
        <> s.edge_wg_iface
        <> " and the nft table "
        <> edgeTableName s
        <> " last, after every node of the edge that stands on them, and only if each carries "
        <> edgeMarker s
        <> ". "
        <> spokesCutText

spokesCutText :: Text
spokesCutText = "Taking the edge down cuts every live spoke: spokes are other declarations on other machines, and nothing orders their run down before the edge's"

{- | The refs of the edge's peer nodes on its interface, one per spoke (what
"SreBox.WireGuardMesh" declares in the edge's view).
-}
edgePeerRefs :: EdgeSpec -> [Ref]
edgePeerRefs s = [mkRef "wg-peer-value" (s.edge_wg_iface, sp.spoke_public_key) | sp <- s.edge_spokes]

{- | The edge's graph with a @down@ on its WireGuard interface and its nft
table (the owner's answer to escalation @3ca836a5@, option B), applied over
the whole graph so every occurrence of a node says the same thing:

* @wg-iface@: its @up@, when the interface was not there before, then sets
  the interface's alias to 'edgeMarker'; an interface that was already there
  is never marked (it may be an operator's). Its @down@ deletes the
  interface only when the alias is the marker ('ifaceOwnership'), does
  nothing when it is gone, and leaves one without the marker, saying so
  through the reporter ('TeardownLeft'). 'ifaceTeardownNote' is added.
* @nft-table@ @tunnel_NAME@: its @up@ creates the table with the marker as
  its comment when it is absent, and is the plain @nft add table@ otherwise;
  its @down@ is the interface's, on the comment ('tableOwnership').
  'tableTeardownNote' is added. Its @check@ ('tablePresence', feature
  @133a1b15@) notices it missing, as the interface's own check does.
* the @microdns-web@ chain in that table: a @check@ ('chainPresence'), so a
  table deleted under @serve@ comes back with its chain and then the drop
  rule (whose check already lists the chain). Only @check@ changes, which is
  not part of a node's representative.
* the edge's peers ('edgePeerRefs'): their @down@ (@wg set IFACE peer K
  remove@) does nothing when the interface is gone, so a second @run down@
  succeeds. Only @down@ changes, not their representatives.

microdns's and nginx's units need nothing here any more: the plain
@systemctl stop@ they had as @down@ failed on a second @run down@ (@Unit ...
not loaded@, exit 5, seen on a fresh edge container), which blocked the
rest, so this used to give them a stop-if-active @down@. Every authored
service now has 'Systemd.disablingOnDown''s @down@ by default (projectz
feature 1760ba6f), which does that once the unit file is gone and
@disable --now@ while it is there.

Both nodes are at the bottom of the edge: every node using the interface
(the server, the peers, the prune, nginx) and every node of the table (its
chain, the web-port drop, microdns, ACME, nginx) stands on them, so the
driver takes all of those down first. A read that cannot tell throws.
-}
tunnelTeardown :: Reporter Report -> EdgeSpec -> Op -> Op
tunnelTeardown r s = fmap (fmap amend)
  where
    ifaceRef = mkRef "wg-iface" s.edge_wg_iface
    tableRef = mkRef "nft-table" (edgeTableName s)
    chainRef = mkRef "nft-chain" (edgeTableName s, Nft.chainName (webPortChain s))
    peers = edgePeerRefs s
    iface = s.edge_wg_iface
    marker = edgeMarker s
    amend :: Extension -> Extension
    amend ext
        | ext.ref == ifaceRef =
            ext
                { up = do
                    existed <- WG.linkExists iface
                    ext.up
                    unless existed (runOrThrow "ip" (ifaceMarkArgv s))
                , down = teardown "interface " iface "ip" (ifaceShowArgv s) ifaceOwnership (ifaceDeleteArgv s) "its alias"
                , notes = ext.notes <> [ifaceTeardownNote s | ifaceTeardownNote s `notElem` ext.notes]
                }
        | ext.ref == tableRef =
            ext
                { up = do
                    (code, out, err) <- readCreateProcessWithExitCode (proc "nft" (tableShowArgv s)) ""
                    case tableOwnership marker code out err of
                        Absent -> runOrThrow "nft" (tableCreateArgv s)
                        _ -> ext.up
                , down = teardown "nft table " (edgeTableName s) "nft" (tableShowArgv s) tableOwnership (tableDeleteArgv s) "its comment"
                , notes = ext.notes <> [tableTeardownNote s | tableTeardownNote s `notElem` ext.notes]
                , check = do
                    (code, out, err) <- readCreateProcessWithExitCode (proc "nft" (tableShowArgv s)) ""
                    pure (tablePresence marker code out err)
                }
        | ext.ref == chainRef =
            ext
                { check = do
                    (code, _, err) <- readCreateProcessWithExitCode (proc "nft" (chainShowArgv s)) ""
                    pure (chainPresence code err)
                }
        | ext.ref `elem` peers =
            ext{down = WG.linkExists iface >>= \present -> when present ext.down}
        | otherwise = ext
    teardown what name bin showArgv ownership deleteArgv proofName = do
        (code, out, err) <- readCreateProcessWithExitCode (proc bin showArgv) ""
        case ownership marker code out err of
            Absent -> pure ()
            Ours -> runOrThrow bin deleteArgv
            Foreign ->
                runReporter r . TeardownLeft $
                    "left the "
                        <> what
                        <> name
                        <> ": "
                        <> proofName
                        <> " is not "
                        <> marker
                        <> ", so salmon cannot prove it created it; delete it by hand if it is the tunnel's"
            Undetermined why ->
                throwIO (userError (Text.unpack ("could not establish whose " <> what <> name <> " is (" <> why <> "); not deleting")))

-- | Runs a command (no stdin inherited); throws with its exit code and standard error when it fails.
runOrThrow :: FilePath -> [String] -> IO ()
runOrThrow bin args = do
    (code, _, err) <- readCreateProcessWithExitCode (proc bin args) ""
    case code of
        ExitSuccess -> pure ()
        ExitFailure n ->
            throwIO (userError (unwords (bin : args) <> " failed (" <> show n <> "): " <> Text.unpack (Text.decodeUtf8With Text.lenientDecode err)))

-------------------------------------------------------------------------------
-- under run serve (F10)

-- | Where the serve unit's files live: @STATE_DIR\/serve\/@.
data ServePaths = ServePaths
    { serve_dir :: FilePath
    , serve_binary :: FilePath
    -- ^ the copy of this binary the unit runs
    , serve_directive :: FilePath
    -- ^ the edge directive, with 'ServeTending'
    , serve_socket :: FilePath
    -- ^ the loop's @--listen@ socket (created owner-only by @run serve@)
    }
    deriving (Eq, Show)

servePaths :: EdgeSpec -> ServePaths
servePaths s =
    ServePaths
        { serve_dir = d
        , serve_binary = d </> "salmon-tunnel"
        , serve_directive = d </> "edge.json"
        , serve_socket = d </> "serve.sock"
        }
  where
    d = s.edge_state_dir </> "serve"

-- | @salmon-tunnel-NAME.service@.
serveUnit :: EdgeSpec -> Systemd.UnitTarget
serveUnit s = "salmon-tunnel-" <> s.edge_name <> ".service"

{- | What the serve unit reads: the binary's @edge@ directive (the key
"SreBox.TunnelTurnup"'s @Directive@ decodes) for this edge with
'ServeTending'. It holds no secret, like the directive itself.
-}
serveDirectiveJson :: EdgeSpec -> LByteString.ByteString
serveDirectiveJson s = Aeson.encode (object ["edge" .= s{edge_serve = Just ServeTending, edge_microdns_upload = Nothing}])

{- | The unit: @BINARY run serve --up-directive DIRECTIVE --listen SOCKET@,
as root, enabled for @multi-user.target@. @--listen@ is what keeps the loop
alive with systemd's @\/dev\/null@ on stdin (with a listener, stdin's end
is a hang-up, not the end of the loop), and gives the operator the line
protocol on the socket (@status@, @recheck@, @history@).
-}
serveUnitConfig :: EdgeSpec -> Systemd.Config
serveUnitConfig s = Systemd.Config Systemd.System "/etc/systemd/system" (serveUnit s) unit svc install
  where
    p = servePaths s
    unit = Systemd.Unit ("salmon-tunnel " <> s.edge_name <> ": the edge directive under run serve (from Salmon)") "network-online.target"
    svc = Systemd.Service Systemd.Simple "root" "root" "0022" start Systemd.OnFailure Systemd.Process p.serve_dir Systemd.noHardening
    start = Systemd.Start p.serve_binary ["run", "serve", "--up-directive", Text.pack p.serve_directive, "--listen", Text.pack p.serve_socket]
    install = Systemd.Install "multi-user.target"

{- | Every node of the edge, with one change to each one's @up@ and
@down@: before applying, the serve unit is stopped if it is active
(@systemctl is-active@, then @systemctl stop@), so that the loop and this
@run up@ never act on the edge at the same time (the loop tends with the
directive it was started with: left running, it would put back a revoked
peer, or prune a new one, until restarted). Applying means the node's own
check, asked again, answers 'Failure' or 'Unknown' ('needsApplying'): a
node with nothing to do stops nothing, and neither does a node with no
check ('Immaterial', re-applied on every @run up@ and cheap by convention),
so an unchanged directive leaves the loop running. Help, notes and refs are
untouched, so the folded nodes are the ones the loop declares.
-}
standingDown :: Systemd.UnitTarget -> Op -> Op
standingDown target = fmap (fmap guarded)
  where
    guarded :: Extension -> Extension
    guarded ext =
        ext
            { up = ext.check >>= \c -> when (needsApplying c) (standDown target) >> ext.up
            , down = standDown target >> ext.down
            }

-- | 'Failure' and 'Unknown': what @run up@ applies, 'Immaterial' aside.
needsApplying :: CheckResult -> Bool
needsApplying = \case
    Failure _ -> True
    Unknown -> True
    _ -> False

-- | 'Systemd.stopIfActive' of a system unit: @systemctl stop UNIT@ when @systemctl is-active UNIT@ says it runs; throws if the stop fails.
standDown :: Systemd.UnitTarget -> IO ()
standDown = Systemd.stopIfActive Systemd.System

{- | The installing directive's graph: the edge (already 'standingDown'),
then the binary's copy and the directive file, then the unit, enabled and
started, then a restart when the unit file, the directive or the binary
changed after the unit started ('restartWhenStale'). The unit's @down@ is
an authored service's default ('Systemd.disablingOnDown''s), so @run down@
also removes its @multi-user.target.wants@ link.
-}
served :: Reporter Report -> Binaries -> EdgeSpec -> Op -> Op
served r bins s edge =
    op "tunnel-edge-served" (deps [fresh]) $ \actions ->
        actions
            { help = "tunnel edge " <> s.edge_name <> " under run serve (" <> unit <> ")"
            , notes =
                [ "a run up of this directive stops " <> unit <> " before the first node it applies, and starts it at the end"
                , "a run up that fails before the end leaves " <> unit <> " stopped until the next run up that succeeds, or a reboot (the unit is enabled)"
                ]
            , ref = mkRef "tunnel-edge-served" s.edge_name
            }
  where
    p = servePaths s
    unit = serveUnit s
    cfg = serveUnitConfig s
    sysR = contramap RunProxy r

    serveDir :: Op
    serveDir = FS.dir (FS.Directory p.serve_dir)

    directive :: Op
    directive = FS.filecontents (FS.FileContents p.serve_directive (Text.decodeUtf8 (LByteString.toStrict (serveDirectiveJson s))))

    binary :: Op
    binary = serveBinaryCopy p

    -- the unit's down is an authored service's default (disable --now), so run down
    -- leaves no multi-user.target.wants link to a removed unit file
    service :: Op
    service =
        Systemd.systemdService
            sysR
            bins.bin_systemctl
            (Track $ const (op "tunnel-edge-serve-prerequisites" (deps [edge, serveDir, binary, directive]) id))
            cfg

    fresh :: Op
    fresh =
        restartWhenStale
            sysR
            bins.bin_systemctl
            unit
            [Systemd.config_unit_dir cfg </> Text.unpack unit, p.serve_directive, p.serve_binary]
            service

{- | The binary the serve unit runs: a copy of the running one
(@\/proc\/self\/exe@: the binary the turnup uploaded), at
'serve_binary', mode 0755. Checked by comparing the two files' bytes;
written to a sibling, then renamed, so a loop running the old copy keeps
its file. Its @down@ removes the copy (it is this node's own file, at a path
under the tunnel's state directory) and the loop's socket, which a stopped
loop leaves behind, so that the serve directory's own @down@ finds it
empty; it runs after the unit's, which stops the loop.
-}
serveBinaryCopy :: ServePaths -> Op
serveBinaryCopy p =
    op "tunnel-edge-serve-binary" (deps [FS.dir (FS.Directory p.serve_dir)]) $ \actions ->
        actions
            { help = "the binary the serve unit runs, a copy of this one, at " <> Text.pack p.serve_binary
            , notes = ["copied from the running binary (/proc/self/exe)", "removed by run down, after the unit is stopped, with the loop's socket " <> Text.pack p.serve_socket <> " (a stopped loop leaves it)"]
            , ref = mkRef "tunnel-edge-serve-binary" p.serve_binary
            , check = do
                self <- readSymbolicLink "/proc/self/exe"
                present <- doesFileExist p.serve_binary
                if not present
                    then pure (Failure "absent")
                    else do
                        same <- sameFileBytes self p.serve_binary
                        pure (if same then Success else Failure "differs from the running binary")
            , up = do
                self <- readSymbolicLink "/proc/self/exe"
                let tmp = p.serve_binary <.> "new"
                copyFile self tmp
                setFileMode tmp 0o755
                renameFile tmp p.serve_binary
            , down = do
                present <- doesFileExist p.serve_binary
                when present (removeFile p.serve_binary)
                -- the loop does not unlink its socket when systemd stops it, and the serve
                -- directory's own down refuses a non-empty directory (seen in the Layer 2 run)
                sock <- doesFileExist p.serve_socket
                when sock (removeFile p.serve_socket)
            }

{- | Do two files hold the same bytes? Sizes first, then chunk by chunk,
each file in its own 'withBinaryFile': both handles are closed when this
returns, however early the bytes differ. A lazy read left half-consumed (the
files differ in their first chunk) kept its handle open until a garbage
collection, and GHC's file locking then refused to open the file for
writing (seen with the microdns upload's Layer 0 case); reading both whole
and strictly holds two copies of a binary in memory.
-}
sameFileBytes :: FilePath -> FilePath -> IO Bool
sameFileBytes a b =
    withBinaryFile a ReadMode $ \ha ->
        withBinaryFile b ReadMode $ \hb -> do
            sa <- hFileSize ha
            sb <- hFileSize hb
            if sa /= sb then pure False else go ha hb
  where
    go ha hb = do
        ca <- ByteString.hGet ha 65536
        cb <- ByteString.hGet hb 65536
        if ca /= cb
            then pure False
            else if ByteString.null ca then pure True else go ha hb

{- | An uploaded microdns ('edge_microdns_upload') installed at the path
microdns's unit copies from ('microdnsInstallPath'), mode 0755. Checked by
comparing the two files' bytes, so a new upload is installed once and an
unchanged one is left alone (and the restart guard, which watches the
installed file, restarts microdns only then). Written to a sibling, then
renamed. Its @down@ removes the copy, a file at a path of the edge's own;
the upload itself, in the caller's directory, is left. A relative upload
path is taken from the working directory at @check@\/@up@ time.
-}
microdnsBinaryInstall :: FilePath -> FilePath -> Op
microdnsBinaryInstall upload target =
    op "tunnel-edge-microdns-binary" (deps [FS.dir (FS.Directory (takeDirectory target))]) $ \actions ->
        actions
            { help = "microdns's binary, installed from the upload " <> Text.pack upload <> " at " <> Text.pack target
            , notes =
                [ "copied from the uploaded binary when the bytes differ, mode 0755"
                , "removed by run down; the upload is left where it is"
                ]
            , ref = mkRef "tunnel-edge-microdns-binary" target
            , check = do
                uploaded <- doesFileExist upload
                present <- doesFileExist target
                if not uploaded
                    then pure (Failure ("the upload " <> Text.pack upload <> " is absent"))
                    else
                        if not present
                            then pure (Failure "absent")
                            else do
                                same <- sameFileBytes upload target
                                pure (if same then Success else Failure "differs from the upload")
            , up = do
                let tmp = target <.> "new"
                copyFile upload tmp
                setFileMode tmp 0o755
                renameFile tmp target
            , down = do
                present <- doesFileExist target
                when present (removeFile target)
            }

{- | The hub with a @check@ on its @wg-server@ node (@wg set IFACE
listen-port P private-key F@), which has none in "Salmon.Builtin.Nodes.WireGuard"
and so answers 'Immaterial': under @run serve@ such a node parks after its
first pass. When the interface went away and the loop re-created it (the
interface's own check), the re-created interface had no private key and a
random port, and nothing set them again (seen in the Layer 2 test, F10).
Here, on the edge only, the node asks @wg show IFACE listen-port@ and
@public-key@ and compares the latter with @wg pubkey@ of the key file, read
at check time and given on a pipe ('serverVerdict'). Help, notes and refs
are unchanged; every other node is left as it is.
-}
serverChecked :: EdgeSpec -> Op -> Op
serverChecked s = fmap (fmap withCheck)
  where
    target = mkRef "wg-server" s.edge_wg_iface
    withCheck :: Extension -> Extension
    withCheck ext
        | ext.ref == target = ext{check = checkServer}
        | otherwise = ext
    iface = Text.unpack s.edge_wg_iface
    checkServer :: IO CheckResult
    checkServer = do
        (pcode, port, _) <- readCreateProcessWithExitCode (proc "wg" ["show", iface, "listen-port"]) ""
        (kcode, pub, _) <- readCreateProcessWithExitCode (proc "wg" ["show", iface, "public-key"]) ""
        keyFile <- doesFileExist (edgePaths s).path_wg_private_key
        case (pcode, kcode, keyFile) of
            (ExitSuccess, ExitSuccess, True) -> do
                key <- ByteString.readFile (edgePaths s).path_wg_private_key
                (dcode, derived, _) <- readCreateProcessWithExitCode (proc "wg" ["pubkey"]) key
                pure $ case dcode of
                    ExitSuccess -> serverVerdict s.edge_wg_port (decoded port) (decoded pub) (decoded derived)
                    ExitFailure _ -> Failure "wg pubkey refused the key file"
            (_, _, False) -> pure (Failure "the private key file is missing")
            _ -> pure (Failure ("wg show " <> s.edge_wg_iface <> " failed: no such interface?"))
    decoded = Text.strip . Text.decodeUtf8With Text.lenientDecode

{- | From @wg show IFACE listen-port@, @wg show IFACE public-key@ and @wg
pubkey@ of the key file: 'Success' when the port is the declared one and the
interface's public key is the file's; else 'Failure' saying which (public
keys only).
-}
serverVerdict :: Int -> Text -> Text -> Text -> CheckResult
serverVerdict port shownPort shownPub derived
    | shownPub == "(none)" || Text.null shownPub = Failure "the interface has no private key"
    | shownPort /= tshow port = Failure ("listen-port is " <> shownPort <> ", not " <> tshow port)
    | shownPub /= derived = Failure ("the interface's public key " <> shownPub <> " is not the key file's " <> derived)
    | otherwise = Success

{- | Restarts a system unit when a file it reads (its unit file included)
changed after its current activation began, standing on the node that
manages it. 'Systemd.restartServiceWatching' with the comparison at
microseconds (@systemctl show --timestamp=us+utc@) rather than whole seconds:
the service node before it restarts the unit in the second it rewrote the
unit file, so a whole-second comparison restarted the unit a second time on
every change, and a few passes in a row ran into systemd's start limit (seen
in the Layer 2 test: @salmon-microdns.service@ refused a restart).
-}
restartWhenStale :: Reporter Systemd.Report -> Track' (Binary "systemctl") -> Systemd.UnitTarget -> [FilePath] -> Op -> Op
restartWhenStale r systemctl target files service =
    withBinary systemctl Systemd.callSystemctl (Systemd.Up Systemd.System target) $ \restart ->
        op "tunnel-edge-restart-if-stale" (deps [service]) $ \actions ->
            actions
                { help = "restarts " <> target <> " when a file it reads changed after it started"
                , notes = ["watches " <> Text.pack f | f <- files]
                , ref = mkRef "tunnel-edge-restart-if-stale" target
                , check = staleness
                , -- a refusal for the start limit: reset-failed, restart once
                  -- more (projectz feature 1bec4981)
                  up = Systemd.pastStartLimit r Systemd.System target (restart (contramap (Systemd.CallSystemCtl (Systemd.Up Systemd.System target)) r))
                }
  where
    staleness :: IO CheckResult
    staleness = do
        environment <- getEnvironment
        let utc = ("TZ", "UTC") : ("LC_ALL", "C") : [kv | kv@(k, _) <- environment, k /= "TZ", k /= "LC_ALL"]
        (code, out, _) <-
            readCreateProcessWithExitCode
                ( (proc "systemctl" ["show", Text.unpack target, "--timestamp=us+utc", "--property=ActiveState", "--property=InactiveExitTimestamp"])
                    { env = Just utc
                    }
                )
                ""
        case code of
            ExitFailure _ -> pure Unknown
            ExitSuccess -> do
                changes <- Systemd.watchedChangeTimes files
                pure (staleVerdict (Text.lines (Text.decodeUtf8With Text.lenientDecode out)) changes)

{- | 'Failure' naming the files changed strictly after the unit's activation
began (@InactiveExitTimestamp@, at microseconds) or when the unit is not
active; 'Unknown' when it is changing state or its start cannot be read.
-}
staleVerdict :: [Text] -> [(FilePath, POSIXTime)] -> CheckResult
staleVerdict ls changes = case property "ActiveState" of
    Just "active" -> case Systemd.parseShowTimestamp =<< property "InactiveExitTimestamp" of
        Nothing -> Unknown
        Just started -> case [f | (f, ctime) <- changes, ctime > started] of
            [] -> Success
            changed -> Failure ("changed since the unit started: " <> Text.intercalate ", " (Text.pack <$> changed))
    Just st | st `elem` ["activating", "deactivating", "reloading"] -> Unknown
    Just other -> Failure ("the unit is " <> other)
    Nothing -> Failure "systemctl said nothing about the unit's state"
  where
    property name = case [Text.strip (Text.drop 1 v) | l <- ls, let (k, v) = Text.breakOn "=" l, k == name, not (Text.null v)] of
        (x : _) | not (Text.null x) -> Just x
        _ -> Nothing

{- | Refuses to let microdns start while something else holds UDP port 53
(@ss -H -lunp sport = :53@). It changes nothing: 'up' throws the reason when
the port is taken, and is a no-op otherwise. 'Unknown' when @ss@ fails.
-}
port53Free :: Op
port53Free =
    op "tunnel-edge-port53-free" nodeps $ \actions ->
        actions
            { help = "udp port 53 is free for microdns"
            , notes = ["changes nothing: refuses while another process holds udp port 53"]
            , ref = mkRef "tunnel-edge-port53-free" ("udp/53" :: Text)
            , check = maybe Unknown port53Verdict <$> holders
            , up = do
                hs <- holders
                case port53Verdict <$> hs of
                    Nothing -> throwIO (userError "cannot list udp port 53's listeners (ss -H -lunp)")
                    Just (Failure why) -> throwIO (userError (Text.unpack why))
                    Just _ -> pure ()
            }
  where
    holders :: IO (Maybe [Text])
    holders = do
        (code, out, _) <- readCreateProcessWithExitCode (proc "ss" ["-H", "-l", "-u", "-n", "-p", "sport = :53"]) ""
        pure $ case code of
            ExitSuccess -> Just (port53Holders (Text.decodeUtf8With Text.lenientDecode out))
            ExitFailure _ -> Nothing

{- | Posts a TXT value at a leaf under the apex to microdns's API on
loopback (@POST https:\/\/127.0.0.1:PORT\/register\/txt\/LEAF\/VALUE@ with
the HMAC header), over TLS pinned to microdns's own self-signed certificate
(the only trusted certificate; the name is not checked, the pin is the
check). The secret is read here, at call time, and is in nothing but the
header's HMAC. Throws on anything but 200.
-}
postTxtLoopback :: FilePath -> FilePath -> Int -> Text -> Text -> IO ()
postTxtLoopback pemPath secretPath port leaf value = do
    store <- X509.readCertificateStore pemPath
    pinned <- maybe (throwIO (userError ("cannot read microdns's certificate at " <> pemPath))) pure store
    sharedSecret <- ByteString.readFile secretPath
    let base = Tls.defaultParamsClient "127.0.0.1" ""
        params =
            base
                { Tls.clientShared = (Tls.clientShared base){Tls.sharedCAStore = pinned}
                , Tls.clientSupported = (Tls.clientSupported base){Tls.supportedCiphers = Tls.ciphersuite_default}
                , Tls.clientHooks =
                    (Tls.clientHooks base)
                        { Tls.onServerCertificate =
                            X509.validate X509.HashSHA256 X509.defaultHooks X509.defaultChecks{X509.checkLeafV3 = False, X509.checkFQHN = False}
                        }
                }
    manager <- HTTPS.newTlsManagerWith (HTTPS.mkManagerSettings (Connection.TLSSettings params) Nothing)
    req0 <- HTTP.parseRequest ("https://127.0.0.1:" <> show port <> "/register/txt/" <> Text.unpack leaf <> "/" <> Text.unpack value)
    let req = req0{HTTP.method = "POST", HTTP.requestHeaders = [MicroDNS.hmacHeader sharedSecret leaf]}
    rsp <- HTTP.httpLbs req manager
    unless (HTTP.responseStatus rsp == toEnum 200) $
        throwIO (userError ("microdns refused the TXT at " <> Text.unpack leaf <> ": " <> show (HTTP.responseStatus rsp)))
