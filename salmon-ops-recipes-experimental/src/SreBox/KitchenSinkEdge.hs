{- | kitchen-sink as the TLS edge of a tunnel, a drop-in alternative to
"Salmon.Builtin.Nodes.Nginx.Edge" (@specs\/self-hosted-tunnel.md@, 4.5 and
9.1: nginx now, kitchen-sink "with configured TLS" as the second option).

It takes the same route table ('NginxEdge.Route': a name, a plain-HTTP
upstream inside WireGuard, an optional certificate of its own) and renders
one @kitchen-sink multisite@ configuration: one site stanza per route that
proxies everything to its upstream (@SlashApiProxy host port@), no files
served, and the "ominous error" 404 for any other name.

Two ways to get certificates ('KsEdgeTls'):

* 'KsEdgeTlsFiles': certificate and key files already on the edge, exactly
  what the nginx edge takes (normally the wildcard ordered over DNS-01 by
  the edge directive). Every route without its own certificate serves it.
* 'KsEdgeTlsAcme': __kitchen-sink obtains one certificate per route name
  itself__, from the ACME directory given, and renews it in the running
  daemon (no restart). Each route name is its own order, so it depends
  neither on a wildcard nor on microdns's TXT API. __The challenge is
  TLS-ALPN-01 on the HTTPS port, not HTTP-01__: that is the only one
  kitchen-sink 0.2 (and 0.3) implements, so the ACME server must reach this
  daemon on port 443 of every route name. The feature asked for HTTP-01;
  see the module notes.

Differences from the nginx edge, on purpose:

* __No port 80 by default.__ kitchen-sink serves the same application on
  its HTTP port as on HTTPS (it has no redirect), so listening on 80 would
  proxy the routes in clear text. 'ks_edge_http_port' opts in.
* __The unit restarts on a change of the config file or of a certificate or
  key /file/__ ('Systemd.systemdServiceWatchingAfter', keyed because a key
  file must not have a plain digest in a world-readable unit); not on an
  ACME renewal, which the daemon presents at the next handshake by itself.
* The service runs with @UMask=0077@, so the ACME account key, keys and
  certificates kitchen-sink writes into 'acme_state_dir' are its own.

Nothing here reads a key or certificate at graph build: paths only.
-}
module SreBox.KitchenSinkEdge (
    -- * Declaration
    KsEdgeConfig (..),
    KsEdgeTls (..),
    AcmeSettings (..),
    ksEdgeConfig,
    fromNginxEdge,

    -- * Rendering, pure
    validate,
    multiSiteConfig,
    renderConfig,
    configPath,
    acmeStateDir,
    startArgs,
    watchedFiles,
    systemdConfig,
    InvalidKsEdgeConfig (..),

    -- * Nodes
    configFile,
    installBinary,
    setup,
) where

import Control.Exception (Exception, throwIO)
import qualified Data.Aeson as Aeson
import qualified Data.ByteString.Lazy as LByteString
import qualified Data.Char as Char
import Data.List (group, nub, sort)
import Data.Maybe (maybeToList)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import System.FilePath (isAbsolute, (</>))

import Salmon.Builtin.Extension
import Salmon.Builtin.Nodes.Binary (Binary)
import qualified Salmon.Builtin.Nodes.Filesystem as FS
import Salmon.Builtin.Nodes.Nginx (Upstream (..))
import Salmon.Builtin.Nodes.Nginx.Edge (EdgeTls (..), Route (..))
import qualified Salmon.Builtin.Nodes.Nginx.Edge as NginxEdge
import qualified Salmon.Builtin.Nodes.Systemd as Systemd
import Salmon.Op.Ref (mkRef)
import Salmon.Op.Track
import Salmon.Reporter

import KitchenSink.Engine.Config (ApiProxyConfig (..))
import KitchenSink.Engine.MultiSiteConfig

-------------------------------------------------------------------------------

-- | Where kitchen-sink's ACME certificates come from.
data AcmeSettings
    = AcmeSettings
    { acme_directory :: Text
    -- ^ @letsencrypt@, @letsencrypt-staging@ or the URL of an ACME directory
    -- (kitchen-sink's @--acmeDirectory@). No default, as in kitchen-sink:
    -- nobody gets staging certificates or production rate limits by accident.
    , acme_contacts :: [Text]
    -- ^ the account's contacts (@mailto:@ added to a bare address); public
    , acme_state_dir :: Maybe FilePath
    -- ^ where the account key, keys and certificates live on the edge;
    -- 'Nothing' is @acme-state@ in 'ks_edge_dir' ('acmeStateDir')
    , acme_fallback :: Maybe EdgeTls
    -- ^ files presented to a client sending no or an unknown name; 'Nothing'
    -- presents the first route's ACME certificate (kitchen-sink's default)
    }
    deriving (Eq, Show)

data KsEdgeTls
    = -- | files on the edge, the nginx edge's 'NginxEdge.edge_tls'
      KsEdgeTlsFiles EdgeTls
    | -- | one certificate per route name, obtained and renewed by kitchen-sink (TLS-ALPN-01)
      KsEdgeTlsAcme AcmeSettings
    deriving (Eq, Show)

data KsEdgeConfig
    = KsEdgeConfig
    { ks_edge_dir :: FilePath
    -- ^ salmon's own directory: the config file, and the ACME state by default
    , ks_edge_unit :: Systemd.UnitTarget
    , ks_edge_binary :: FilePath
    -- ^ the @kitchen-sink@ executable on the edge (0.2); 'installBinary' puts one there
    , ks_edge_https_port :: Int
    , ks_edge_http_port :: Maybe Int
    -- ^ off by default: kitchen-sink would serve the routes in clear text there
    , ks_edge_proxying_timeout_us :: Int
    -- ^ kitchen-sink's @--proxyingTimeout@, in microseconds
    , ks_edge_tls :: KsEdgeTls
    , ks_edge_routes :: [Route]
    }
    deriving (Show)

{- | The defaults: @\/opt\/rundir\/ks-edge@, the unit @salmon-ks-edge.service@,
the binary at @\/opt\/rundir\/ks-edge\/bin\/kitchen-sink@, HTTPS on 443, no
HTTP port, a one-hour proxying timeout (the nginx edge's read timeout).
-}
ksEdgeConfig :: KsEdgeTls -> [Route] -> KsEdgeConfig
ksEdgeConfig edgeTls routes =
    KsEdgeConfig
        { ks_edge_dir = "/opt/rundir/ks-edge"
        , ks_edge_unit = "salmon-ks-edge.service"
        , ks_edge_binary = "/opt/rundir/ks-edge/bin/kitchen-sink"
        , ks_edge_https_port = 443
        , ks_edge_http_port = Nothing
        , ks_edge_proxying_timeout_us = 3600 * 1000 * 1000
        , ks_edge_tls = edgeTls
        , ks_edge_routes = routes
        }

{- | The same routes as an nginx edge declaration. With 'Nothing' the nginx
edge's certificate files are served ('KsEdgeTlsFiles'); with ACME settings
kitchen-sink obtains a certificate per route and the nginx edge's
'NginxEdge.edge_tls' is not used (set 'acme_fallback' to keep it as the
default certificate). nginx-only settings (config dir, pid file, worker user,
IPv6 listeners) have no counterpart and are dropped.
-}
fromNginxEdge :: Maybe AcmeSettings -> NginxEdge.EdgeConfig -> KsEdgeConfig
fromNginxEdge acme cfg =
    ksEdgeConfig (maybe (KsEdgeTlsFiles cfg.edge_tls) KsEdgeTlsAcme acme) cfg.edge_routes

configPath :: KsEdgeConfig -> FilePath
configPath cfg = cfg.ks_edge_dir </> "multisite.json"

acmeStateDir :: KsEdgeConfig -> Maybe FilePath
acmeStateDir cfg = case cfg.ks_edge_tls of
    KsEdgeTlsFiles _ -> Nothing
    KsEdgeTlsAcme a -> Just (maybe (cfg.ks_edge_dir </> "acme-state") id a.acme_state_dir)

-- | The files given to @--tlsCertFile@\/@--tlsKeyFile@, if any.
fallbackTls :: KsEdgeConfig -> Maybe EdgeTls
fallbackTls cfg = case cfg.ks_edge_tls of
    KsEdgeTlsFiles t -> Just t
    KsEdgeTlsAcme a -> a.acme_fallback

{- | What the unit restarts on: the config file, then every certificate and
key file, each once. ACME certificates are not files salmon knows of:
kitchen-sink renews and presents them without a restart.
-}
watchedFiles :: KsEdgeConfig -> [FilePath]
watchedFiles cfg =
    nub (configPath cfg : concatMap tlsFiles (maybeToList (fallbackTls cfg) <> [t | r <- cfg.ks_edge_routes, Just t <- [r.route_tls]]))
  where
    tlsFiles :: EdgeTls -> [FilePath]
    tlsFiles t = [t.tls_cert, t.tls_key]

-------------------------------------------------------------------------------

{- | Everything that would make kitchen-sink refuse to start, or start and
route wrongly, collected. Empty means renderable. The names are the nginx
edge's rules (lowercase DNS names, so no @*@, each once); kitchen-sink's
config is JSON, so nothing needs escaping, but the same names are refused so
that a declaration valid for one edge is valid for the other.
-}
validate :: KsEdgeConfig -> [Text]
validate cfg =
    mconcat
        [ ["route name " <> quoted n <> " is not a lowercase DNS name" | n <- names, not (dnsName n)]
        , ["route name " <> quoted n <> " is declared more than once" | n <- duplicates names]
        , ["route " <> quoted r.route_name <> " has upstream host " <> quoted r.route_upstream.upstream_host <> ", which is not a host name or address" | r <- cfg.ks_edge_routes, not (hostWord r.route_upstream.upstream_host)]
        , ["route " <> quoted r.route_name <> " has upstream port " <> tshow p <> ", which is not a port" | r <- cfg.ks_edge_routes, let p = r.route_upstream.upstream_port, not (port p)]
        , ["https port " <> tshow p <> " is not a port" | let p = cfg.ks_edge_https_port, not (port p)]
        , ["http port " <> tshow p <> " is not a port" | Just p <- [cfg.ks_edge_http_port], not (port p)]
        , ["http and https ports are both " <> tshow p | Just p <- [cfg.ks_edge_http_port], p == cfg.ks_edge_https_port]
        , ["proxying timeout " <> tshow cfg.ks_edge_proxying_timeout_us <> " is not a positive number of microseconds" | cfg.ks_edge_proxying_timeout_us <= 0]
        , ["path " <> quoted (Text.pack p) <> " is not absolute" | p <- paths, not (isAbsolute p)]
        , acmeProblems
        ]
  where
    names = fmap (.route_name) cfg.ks_edge_routes
    paths = cfg.ks_edge_dir : cfg.ks_edge_binary : watchedFiles cfg <> maybeToList (acmeStateDir cfg)
    acmeProblems = case cfg.ks_edge_tls of
        KsEdgeTlsFiles _ -> []
        KsEdgeTlsAcme a ->
            [ "ACME directory " <> quoted a.acme_directory <> " is not letsencrypt, letsencrypt-staging or an http(s) URL"
            | not (acmeDirectory a.acme_directory)
            ]
                <> ["ACME contact " <> quoted c <> " is empty or holds a space" | c <- a.acme_contacts, Text.null c || Text.any Char.isSpace c]
                <> ["ACME certificates need at least one route" | null cfg.ks_edge_routes]
    acmeDirectory d =
        d `elem` ["letsencrypt", "letsencrypt-staging"]
            || (("https://" `Text.isPrefixOf` d || "http://" `Text.isPrefixOf` d) && not (Text.any Char.isSpace d))
    quoted t = "\"" <> t <> "\""
    duplicates :: (Ord a) => [a] -> [a]
    duplicates xs = [x | (x : _ : _) <- group (sort xs)]
    port p = p >= 1 && p <= 65535
    dnsName n =
        not (Text.null n)
            && Text.length n <= 253
            && all label (Text.splitOn "." n)
    label l =
        not (Text.null l)
            && Text.length l <= 63
            && Text.all (\c -> Char.isAsciiLower c || Char.isDigit c || c == '-') l
            && Text.head l /= '-'
            && Text.last l /= '-'
    hostWord h = not (Text.null h) && Text.all (\c -> Char.isAscii c && (Char.isAlphaNum c || c `elem` (".-:" :: String))) h

newtype InvalidKsEdgeConfig = InvalidKsEdgeConfig [Text]
    deriving (Show)

instance Exception InvalidKsEdgeConfig

tshow :: (Show a) => a -> Text
tshow = Text.pack . show

-------------------------------------------------------------------------------

{- | kitchen-sink's @multisite@ configuration: one stanza per route, in
declared order, proxying every path to the upstream over plain HTTP and
serving no files; an unknown name gets kitchen-sink's 404.
-}
multiSiteConfig :: KsEdgeConfig -> MultiSiteConfig
multiSiteConfig cfg =
    MultiSiteConfig (fmap stanza cfg.ks_edge_routes) FallbackWithOminousError
  where
    stanza :: Route -> SiteStanza
    stanza r =
        SiteStanza
            r.route_name
            []
            [TLSStanza Nothing (certOf r)]
            NoFiles
            (SlashApiProxy r.route_upstream.upstream_host r.route_upstream.upstream_port)

    certOf :: Route -> CertificateSource
    certOf r = case (r.route_tls, cfg.ks_edge_tls) of
        (Just t, _) -> files t
        (Nothing, KsEdgeTlsFiles t) -> files t
        (Nothing, KsEdgeTlsAcme _) -> AcmeCertificate

    files :: EdgeTls -> CertificateSource
    files t = CertificateFileSource (CertificateFiles t.tls_cert t.tls_key)

-- | The config file's contents (aeson's encoding: keys sorted, one line).
renderConfig :: KsEdgeConfig -> Text
renderConfig = Text.decodeUtf8 . LByteString.toStrict . Aeson.encode . multiSiteConfig

{- | kitchen-sink's arguments. Paths, ports, the ACME directory and contacts:
nothing secret.
-}
startArgs :: KsEdgeConfig -> [Text]
startArgs cfg =
    mconcat
        [ ["multisite", "--configFile", Text.pack (configPath cfg)]
        , ["--httpsPort", tshow cfg.ks_edge_https_port]
        , maybe [] (\p -> ["--httpPort", tshow p]) cfg.ks_edge_http_port
        , maybe [] (\t -> ["--tlsCertFile", Text.pack t.tls_cert, "--tlsKeyFile", Text.pack t.tls_key]) (fallbackTls cfg)
        , case cfg.ks_edge_tls of
            KsEdgeTlsFiles _ -> []
            KsEdgeTlsAcme a ->
                ["--acmeDirectory", a.acme_directory]
                    <> concat [["--acmeContact", c] | c <- a.acme_contacts]
                    <> maybe [] (\d -> ["--acmeStateDir", Text.pack d]) (acmeStateDir cfg)
        , ["--proxyingTimeout", tshow cfg.ks_edge_proxying_timeout_us]
        ]

-- | The unit: kitchen-sink in the foreground, as root (to bind 443), @UMask=0077@.
systemdConfig :: KsEdgeConfig -> Systemd.Config
systemdConfig cfg = Systemd.Config Systemd.System "/etc/systemd/system" cfg.ks_edge_unit unit svc install
  where
    unit = Systemd.Unit "kitchen-sink TLS edge (from Salmon)" "network-online.target"
    svc = Systemd.Service Systemd.Simple "root" "root" "0077" start Systemd.OnFailure Systemd.Process cfg.ks_edge_dir Systemd.noHardening
    start = Systemd.Start cfg.ks_edge_binary (startArgs cfg)
    install = Systemd.Install "multi-user.target"

-------------------------------------------------------------------------------

{- | The config file, whole (a dropped route is gone under a plain @run up@),
and the ACME state directory when there is one. A configuration 'validate'
objects to is not written: the node throws every objection.
-}
configFile :: KsEdgeConfig -> Op
configFile cfg = case validate cfg of
    [] -> op "ks-edge-config" (deps (file : stateDir)) $ \actions -> actions{ref = mkRef "ks-edge-config" cfg.ks_edge_dir}
    problems ->
        op "ks-edge-config" nodeps $ \actions ->
            actions
                { help = "refuses an invalid kitchen-sink edge configuration"
                , notes = problems
                , ref = mkRef "ks-edge-invalid-config" cfg.ks_edge_dir
                , up = throwIO (InvalidKsEdgeConfig problems)
                }
  where
    file = FS.filecontents $ FS.FileContents (configPath cfg) (renderConfig cfg)
    -- never removed with its contents: FS.dir's down only removes an empty directory
    stateDir = [FS.dir (FS.Directory d) | Just d <- [acmeStateDir cfg]]

-- | Copies a kitchen-sink executable already on the edge to 'ks_edge_binary'.
installBinary :: FilePath -> KsEdgeConfig -> Op
installBinary localBin cfg = FS.fileCopy localBin cfg.ks_edge_binary

{- | Writes the config and runs the edge as a unit watching it and every
certificate and key file, keyed. The 'Track'' is the caller's: what must
exist before the unit starts (the binary, typically through 'installBinary';
certificate files; the WireGuard interface the upstreams are on). With
ACME, the first start orders every route's certificate, so the names must
already resolve to this edge and its HTTPS port be reachable from the CA.
-}
setup ::
    Reporter Systemd.Report ->
    Track' (Binary "systemctl") ->
    Track' KsEdgeConfig ->
    KsEdgeConfig ->
    Op
setup r systemctl prereqs cfg =
    Systemd.systemdServiceWatchingAfter Systemd.KeyedDigest (watchedFiles cfg) r systemctl trackConfig (systemdConfig cfg)
  where
    trackConfig :: Track' Systemd.Config
    trackConfig = Track $ \_ ->
        op "ks-edge-setup" (deps [configFile cfg, run prereqs cfg]) $ \actions ->
            actions{ref = mkRef "ks-edge-setup" cfg.ks_edge_unit}
