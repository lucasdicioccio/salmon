{-# LANGUAGE DeriveGeneric #-}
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
  private key is generated on the edge and never leaves it.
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

What is not here: getting the directive onto the edge (the turnup binary,
F6), a GCP edge (F7), surviving a reboot (F10), the per-route certificate
fallback, and what @run down@ keeps (see the module notes).
-}
module SreBox.TunnelEdge (
    -- * The directive
    EdgeSpec (..),
    Spoke (..),
    SpokeRoute (..),
    edgeSpec,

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

    -- * Nodes
    edgeOp,
    port53Free,
    postTxtLoopback,
    restartWhenStale,
    staleVerdict,
    Binaries (..),
    debianBinaries,
    Report (..),
    InvalidEdge (..),
) where

import Control.Exception (Exception, throwIO)
import Control.Monad (unless)
import qualified Data.ByteString as ByteString
import qualified Data.Char as Char
import Data.Aeson (FromJSON, ToJSON)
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
import System.Environment (getEnvironment)
import System.Exit (ExitCode (..))
import System.FilePath (isAbsolute, (</>))
import System.Process (CreateProcess (env), proc)
import System.Process.ByteString (readCreateProcessWithExitCode)

import Salmon.Actions.UpDown (CheckResult (..))
import Salmon.Builtin.Extension
import qualified Salmon.Builtin.Nodes.Acme as Acme
import Salmon.Builtin.Nodes.Binary (Binary, withBinary)
import qualified Salmon.Builtin.Nodes.Certificates as Certs
import qualified Salmon.Builtin.Nodes.Debian.OS as Debian
import qualified Salmon.Builtin.Nodes.Keys as Keys
import qualified Salmon.Builtin.Nodes.Netfilter as Nft
import Salmon.Builtin.Nodes.Nginx (Upstream (..))
import qualified Salmon.Builtin.Nodes.Nginx.Edge as NginxEdge
import qualified Salmon.Builtin.Nodes.Systemd as Systemd
import qualified Salmon.Builtin.Nodes.WireGuard as WG
import Salmon.Op.OpGraph (inject)
import Salmon.Op.Ref (mkRef)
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
    -- ^ microdns's binary, already on the edge (the turnup uploads it)
    , edge_microdns_web_port :: Int
    , edge_acme_directory :: Text
    -- ^ the ACME directory URL (Let's Encrypt's, its staging, or a test CA)
    , edge_acme_email :: Text
    , edge_spokes :: [Spoke]
    }
    deriving (Eq, Show, Generic)

instance FromJSON EdgeSpec
instance ToJSON EdgeSpec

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
        }

-------------------------------------------------------------------------------
-- pure parts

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
        (Nft.Table ("tunnel_" <> s.edge_name) Nft.Inet)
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
        , ["acme directory " <> q s.edge_acme_directory <> " is not an https:// URL" | not ("https://" `Text.isPrefixOf` s.edge_acme_directory)]
        , ["acme email " <> q s.edge_acme_email <> " is not an address" | not (email s.edge_acme_email)]
        , ["spoke " <> q sp.spoke_name <> " has route " <> q r.route_label <> ", which is not a single lowercase DNS label" | sp <- s.edge_spokes, r <- sp.spoke_routes, not (dnsLabel r.route_label)]
        , ["route " <> q l <> " is reserved (the zone's name server)" | l <- labels, l == "ns"]
        , ["route " <> q l <> " is declared more than once" | l <- duplicates labels]
        , ["spoke " <> q sp.spoke_name <> " route " <> q r.route_label <> " has port " <> tshow r.route_port <> ", which is not a port" | sp <- s.edge_spokes, r <- sp.spoke_routes, r.route_port < 1 || r.route_port > 65535]
        , either id (const []) (edgeHost s)
        , NginxEdge.validate (nginxConfig s)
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
    deriving (Show)

data Binaries = Binaries
    { bin_mesh :: Mesh.Binaries
    , bin_nginx :: Track' (Binary "nginx")
    , bin_systemctl :: Track' (Binary "systemctl")
    , bin_openssl :: Track' (Binary "openssl")
    }

-- | Every binary from its Debian package.
debianBinaries :: Binaries
debianBinaries =
    Binaries
        { bin_mesh = Mesh.Binaries Debian.wg Debian.ip Debian.nft Debian.sysctl
        , bin_nginx = Debian.nginx
        , bin_systemctl = Debian.systemctl
        , bin_openssl = Debian.openssl
        }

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
    ([], Right host) -> build host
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
        op "tunnel-edge" (deps [proxyFresh]) $ \actions ->
            actions
                { help = "tunnel edge " <> s.edge_name <> " for *." <> s.edge_domain
                , ref = mkRef "tunnel-edge" s.edge_name
                }
      where
        paths = edgePaths s
        meshBins = bins.bin_mesh

        hub :: Op
        hub = Mesh.hostOp (contramap RunMesh r) meshBins host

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

        microdnsPrereqs :: Track' MicroDNSSetup
        microdnsPrereqs = Track $ \_ ->
            op "tunnel-edge-microdns-prerequisites" (deps [secret, selfCert, webDrop, port53Free]) id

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
                        , Acme.accountKey = Keys.JWKKeyPair Keys.RSA2048 paths.path_acme_account_dir "account.jwk"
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
        microdnsFresh = restartIfStale MicroDNS.unitTarget [MicroDNS.unitFilePath, MicroDNS.zoneFilePath] microdns

        restartIfStale :: Systemd.UnitTarget -> [FilePath] -> Op -> Op
        restartIfStale target files service =
            restartWhenStale (contramap RunProxy r) bins.bin_systemctl target files service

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
                , up = restart (contramap (Systemd.CallSystemCtl (Systemd.Up Systemd.System target)) r)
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
