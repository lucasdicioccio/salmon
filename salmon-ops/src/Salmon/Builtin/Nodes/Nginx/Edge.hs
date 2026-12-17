{- | nginx as the TLS edge of a tunnel (@specs\/self-hosted-tunnel.md@, 4.5,
F4): one certificate (normally a wildcard) in front of a table of routes
@NAME -> spoke address:port@, the upstream leg being plain HTTP inside
WireGuard.

A renderer beside "Salmon.Builtin.Nodes.Nginx", not options on it:
'Salmon.Builtin.Nodes.Nginx.renderVHost' and its callers render exactly
what they rendered before this module existed. What this one adds:

* __One file for the whole route table__ ('routeTablePath'), written whole by
  'FS.filecontents': a route dropped from the declaration is gone from the
  file under a plain @run up@. One file per route (what
  'Salmon.Builtin.Nodes.Nginx.configFiles' does) leaves a dropped route's
  file behind.
* __A default server on 443__ with the edge's certificate, answering 404 for
  a name with no route, and __port 80 redirecting__ every name to https.
* __Websocket headers__ (@Upgrade@ and a @Connection@ mapped from it) and an
  idle read timeout of an hour, so a quiet websocket is not cut at nginx's
  60s default.
* __A restart when a certificate or key changes__: the unit is salmon's own
  and watches the config files and every certificate and key through
  'Systemd.systemdServiceWatchingKeyed', so a renewed certificate is served
  (the defect 'SreBox.MicroDNS' and @KitchenSinkMultiSites@ both shipped:
  renewed on disk, old one served). Keyed, because the key file must not
  have a plain digest in a world-readable unit file. It is a __restart__,
  not an @nginx -s reload@: open connections (websockets included) are cut
  once per renewal or route change.

The unit replaces the package's @nginx.service@ by default (written to
@\/etc\/systemd\/system@, as 'Salmon.Builtin.Nodes.Haproxy.setup' does for
haproxy), so the package's default site, which also wants port 80, is never
loaded beside it. The edge is a dedicated machine: any other site the
package's nginx served stops being served.
-}
module Salmon.Builtin.Nodes.Nginx.Edge (
    -- * Declaration
    EdgeConfig (..),
    EdgeTls (..),
    Route (..),
    edgeConfig,

    -- * Rendering, pure
    validate,
    renderMain,
    renderRouteTable,
    mainPath,
    routeTablePath,
    pidPath,
    watchedFiles,
    systemdConfig,
    InvalidEdgeConfig (..),

    -- * Nodes
    configFiles,
    setup,
) where

import Control.Exception (Exception, throwIO)
import qualified Data.Char as Char
import Data.List (group, nub, sort)
import Data.Text (Text)
import qualified Data.Text as Text
import System.FilePath (isAbsolute, (</>))

import Salmon.Builtin.Extension
import Salmon.Builtin.Nodes.Binary (Binary, justInstall)
import qualified Salmon.Builtin.Nodes.Filesystem as FS
import Salmon.Builtin.Nodes.Nginx (Upstream (..))
import qualified Salmon.Builtin.Nodes.Systemd as Systemd
import Salmon.Op.Ref (mkRef)
import Salmon.Op.Track
import Salmon.Reporter

-------------------------------------------------------------------------------

-- | A certificate and its key, both PEM files already on the edge. Paths only: neither is read at graph build.
data EdgeTls
    = EdgeTls
    { tls_cert :: FilePath
    , tls_key :: FilePath
    }
    deriving (Eq, Show)

-- | One name served by the edge.
data Route
    = Route
    { route_name :: Text
    -- ^ the full name, e.g. @blog.tun.example.com@
    , route_upstream :: Upstream
    -- ^ where it goes, over plain HTTP (the spoke's tunnel address)
    , route_tls :: Maybe EdgeTls
    -- ^ a certificate of its own; 'Nothing' (the normal case) serves the
    -- edge's ('edge_tls'). The one-certificate-per-route fallback of the
    -- spec (4.4) for when a wildcard cannot be had.
    }
    deriving (Show)

data EdgeConfig
    = EdgeConfig
    { edge_config_dir :: FilePath
    -- ^ salmon's own directory: 'mainPath' and 'routeTablePath' are in it
    , edge_unit :: Systemd.UnitTarget
    , edge_pid_file :: FilePath
    , edge_worker_user :: Text
    -- ^ the user nginx's workers drop to (the master runs as root, to bind
    -- 80 and 443 and read the keys)
    , edge_listen_ipv6 :: Bool
    -- ^ also listen on @[::]@; off by default, since a host without IPv6
    -- would refuse to start
    , edge_tls :: EdgeTls
    -- ^ the default server's certificate, and every route's without one of its own
    , edge_routes :: [Route]
    }
    deriving (Show)

{- | The defaults: @\/etc\/nginx\/salmon-edge@, the unit @nginx.service@ (the
package's, replaced), its pid file, workers as @www-data@, IPv4 only.
-}
edgeConfig :: EdgeTls -> [Route] -> EdgeConfig
edgeConfig tls routes =
    EdgeConfig
        { edge_config_dir = "/etc/nginx/salmon-edge"
        , edge_unit = "nginx.service"
        , edge_pid_file = "/run/nginx.pid"
        , edge_worker_user = "www-data"
        , edge_listen_ipv6 = False
        , edge_tls = tls
        , edge_routes = routes
        }

mainPath :: EdgeConfig -> FilePath
mainPath cfg = cfg.edge_config_dir </> "nginx.conf"

routeTablePath :: EdgeConfig -> FilePath
routeTablePath cfg = cfg.edge_config_dir </> "routes.conf"

pidPath :: EdgeConfig -> FilePath
pidPath cfg = cfg.edge_pid_file

-- | What the unit restarts on: both config files, then every certificate and key, each once.
watchedFiles :: EdgeConfig -> [FilePath]
watchedFiles cfg =
    nub ([mainPath cfg, routeTablePath cfg] <> concatMap tlsFiles (cfg.edge_tls : [t | r <- cfg.edge_routes, Just t <- [r.route_tls]]))
  where
    tlsFiles :: EdgeTls -> [FilePath]
    tlsFiles t = [t.tls_cert, t.tls_key]

-------------------------------------------------------------------------------

{- | Everything nginx would refuse to start on, or would start on and route
wrongly (a second @server_name@ for a name is a warning and the second block
is ignored), collected rather than first-found. Empty means renderable.

The names, hosts and paths go into nginx's configuration unquoted, so
anything that could end a directive or open a block is refused rather than
escaped.
-}
validate :: EdgeConfig -> [Text]
validate cfg =
    mconcat
        [ ["route name " <> quoted n <> " is not a lowercase DNS name" | n <- names, not (dnsName n)]
        , ["route name " <> quoted n <> " is declared more than once" | n <- duplicates names]
        , ["route " <> quoted r.route_name <> " has upstream host " <> quoted r.route_upstream.upstream_host <> ", which is not a host name or address" | r <- cfg.edge_routes, not (hostWord r.route_upstream.upstream_host)]
        , ["route " <> quoted r.route_name <> " has upstream port " <> tshow p <> ", which is not a port" | r <- cfg.edge_routes, let p = r.route_upstream.upstream_port, p < 1 || p > 65535]
        , ["path " <> quoted (Text.pack p) <> " is not an absolute path nginx can read unquoted" | p <- paths, not (plainPath p)]
        , ["worker user " <> quoted cfg.edge_worker_user <> " is not a user name" | not (userName cfg.edge_worker_user)]
        ]
  where
    names = fmap (.route_name) cfg.edge_routes
    paths = cfg.edge_config_dir : cfg.edge_pid_file : watchedFiles cfg
    quoted t = "\"" <> t <> "\""
    duplicates :: (Ord a) => [a] -> [a]
    duplicates xs = [x | (x : _ : _) <- group (sort xs)]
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
    plainPath p = isAbsolute p && not (any (\c -> Char.isSpace c || c `elem` (";{}\"'#$\\" :: String)) p)
    userName u = not (Text.null u) && Text.all (\c -> Char.isAscii c && (Char.isAlphaNum c || c `elem` ("_-" :: String))) u

newtype InvalidEdgeConfig = InvalidEdgeConfig [Text]
    deriving (Show)

instance Exception InvalidEdgeConfig

tshow :: (Show a) => a -> Text
tshow = Text.pack . show

-------------------------------------------------------------------------------

{- | The main file nginx is started with (@-c@). It holds nothing that
changes with the routes: the process settings, the edge's certificate as the
@http@-level default, the websocket @map@, and the route table included.

The access log goes to the journal through @\/dev\/log@. It was
@\/dev\/stdout@, which nginx cannot open under systemd (stdout is the
journal's socket: @open() "\/dev\/stdout" failed (6: No such device or
address)@), so the unit never started; found by the tunnel's Layer 2 test.
-}
renderMain :: EdgeConfig -> Text
renderMain cfg =
    Text.unlines
        [ "# written by salmon (Salmon.Builtin.Nodes.Nginx.Edge); edits are overwritten"
        , "daemon off;"
        , "user " <> cfg.edge_worker_user <> ";"
        , "worker_processes auto;"
        , "pid " <> Text.pack cfg.edge_pid_file <> ";"
        , "error_log stderr;"
        , ""
        , "events {"
        , "    worker_connections 1024;"
        , "}"
        , ""
        , "http {"
        , "    access_log syslog:server=unix:/dev/log,tag=nginx_edge;"
        , "    server_tokens off;"
        , "    server_names_hash_bucket_size 128;"
        , ""
        , "    ssl_protocols TLSv1.2 TLSv1.3;"
        , "    ssl_certificate " <> Text.pack cfg.edge_tls.tls_cert <> ";"
        , "    ssl_certificate_key " <> Text.pack cfg.edge_tls.tls_key <> ";"
        , ""
        , "    map $http_upgrade $connection_upgrade {"
        , "        default upgrade;"
        , "        '' close;"
        , "    }"
        , ""
        , "    include " <> Text.pack (routeTablePath cfg) <> ";"
        , "}"
        ]

{- | The route table: port 80 redirecting to https, the default server on
443 answering 404, then one @server{}@ per route in declared order.
-}
renderRouteTable :: EdgeConfig -> Text
renderRouteTable cfg =
    Text.unlines $
        mconcat
            [ ["# written by salmon (Salmon.Builtin.Nodes.Nginx.Edge); edits are overwritten"]
            ,
                [ ""
                , "server {"
                ]
            , listens "80 default_server"
            ,
                [ "    server_name _;"
                , "    return 301 https://$host$request_uri;"
                , "}"
                , ""
                , "server {"
                ]
            , listens "443 ssl default_server"
            ,
                [ "    server_name _;"
                , "    return 404;"
                , "}"
                ]
            , concatMap renderRoute cfg.edge_routes
            ]
  where
    listens :: Text -> [Text]
    listens what =
        ("    listen " <> what <> ";")
            : ["    listen [::]:" <> what <> ";" | cfg.edge_listen_ipv6]

    renderRoute :: Route -> [Text]
    renderRoute r =
        mconcat
            [
                [ ""
                , "server {"
                ]
            , listens "443 ssl"
            , ["    server_name " <> r.route_name <> ";"]
            , case r.route_tls of
                Nothing -> []
                Just t ->
                    [ "    ssl_certificate " <> Text.pack t.tls_cert <> ";"
                    , "    ssl_certificate_key " <> Text.pack t.tls_key <> ";"
                    ]
            ,
                [ ""
                , "    location / {"
                , "        proxy_pass http://" <> hostPort r.route_upstream <> ";"
                , "        proxy_http_version 1.1;"
                , "        proxy_set_header Host $host;"
                , "        proxy_set_header X-Real-IP $remote_addr;"
                , "        proxy_set_header X-Forwarded-For $proxy_add_x_forwarded_for;"
                , "        proxy_set_header X-Forwarded-Proto $scheme;"
                , "        proxy_set_header Upgrade $http_upgrade;"
                , "        proxy_set_header Connection $connection_upgrade;"
                , "        proxy_read_timeout 3600s;"
                , "    }"
                , "}"
                ]
            ]

    hostPort :: Upstream -> Text
    hostPort u
        | Text.any (== ':') u.upstream_host = "[" <> u.upstream_host <> "]:" <> tshow u.upstream_port
        | otherwise = u.upstream_host <> ":" <> tshow u.upstream_port

-------------------------------------------------------------------------------

{- | Both files, whole. A configuration 'validate' objects to is not written:
the node throws every objection, since a file nginx refuses is an edge that
stays down at its next restart.
-}
configFiles :: EdgeConfig -> Op
configFiles cfg = case validate cfg of
    [] -> op "nginx-edge-config" (deps [mainFile, tableFile]) $ \actions -> actions{ref = mkRef "nginx-edge-config" cfg.edge_config_dir}
    problems ->
        op "nginx-edge-config" nodeps $ \actions ->
            actions
                { help = "refuses an invalid nginx edge configuration"
                , notes = problems
                , ref = mkRef "nginx-edge-invalid-config" cfg.edge_config_dir
                , up = throwIO (InvalidEdgeConfig problems)
                }
  where
    mainFile = FS.filecontents $ FS.FileContents (mainPath cfg) (renderMain cfg)
    tableFile = FS.filecontents $ FS.FileContents (routeTablePath cfg) (renderRouteTable cfg)

-- | The unit: @nginx -c 'mainPath'@ in the foreground (@daemon off;@ is in the file), as root.
systemdConfig :: EdgeConfig -> Systemd.Config
systemdConfig cfg = Systemd.Config Systemd.System "/etc/systemd/system" cfg.edge_unit unit svc install
  where
    unit = Systemd.Unit "nginx TLS edge (from Salmon)" "network-online.target"
    svc = Systemd.Service Systemd.Simple "root" "root" "0022" start Systemd.OnFailure Systemd.Process cfg.edge_config_dir Systemd.noHardening
    start = Systemd.Start "/usr/sbin/nginx" ["-c", Text.pack (mainPath cfg)]
    install = Systemd.Install "multi-user.target"

{- | Installs nginx, writes the two files, and runs the edge as a unit
watching them and every certificate and key, keyed.

The 'Track'' is the caller's: what must exist before the unit starts,
typically the node that obtains the certificate (an ACME order) and the
WireGuard interface the upstreams are on. A certificate missing at the first
start fails the unit's start, and so the node.
-}
setup ::
    Reporter Systemd.Report ->
    Track' (Binary "systemctl") ->
    Track' (Binary "nginx") ->
    Track' EdgeConfig ->
    EdgeConfig ->
    Op
setup r systemctl nginxBin prereqs cfg =
    Systemd.systemdServiceWatchingKeyed (watchedFiles cfg) r systemctl trackConfig (systemdConfig cfg)
  where
    trackConfig :: Track' Systemd.Config
    trackConfig = Track $ \_ ->
        op "nginx-edge-setup" (deps [configFiles cfg, justInstall nginxBin, run prereqs cfg]) $ \actions ->
            actions{ref = mkRef "nginx-edge-setup" cfg.edge_unit}
