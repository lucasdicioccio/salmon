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

__Names passed on undecrypted__ ('edge_passthrough', none by default): port
443 can be shared with a service that holds its own certificate. nginx then
reads the server name of each TLS connection (@ssl_preread@) and hands the
connection of such a name, still encrypted, to its address: TLS ends there,
and so does an ACME TLS-ALPN-01 challenge. Every other connection goes to
the routes above, which move to a loopback port. The visitor's address
reaches the routes over the PROXY protocol; the passed-on service sees
connections from this machine.
-}
module Salmon.Builtin.Nodes.Nginx.Edge (
    -- * Declaration
    EdgeConfig (..),
    EdgeTls (..),
    Route (..),
    Passthrough (..),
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
    setupFresh,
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

{- | A name whose TLS connections are handed on as they are, to a service
that ends TLS itself. The address is one nginx connects to without a resolver.
-}
data Passthrough
    = Passthrough
    { passthrough_name :: Text
    , passthrough_to :: Upstream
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
    , edge_passthrough :: [Passthrough]
    -- ^ names passed on undecrypted; with none, nothing is rendered for them.
    -- With any, 443 is a @stream@ server, which on Debian and Ubuntu needs
    -- the package @libnginx-mod-stream@.
    , edge_loopback_ports :: (Int, Int)
    -- ^ with 'edge_passthrough' only: the loopback ports of the routes and of
    -- the hop that takes the PROXY header off a passed-on connection
    , edge_unknown_name :: Maybe Text
    -- ^ one line of plain text sent with the 404 for a name with no route;
    -- 'Nothing' is nginx's own page
    , edge_connect_timeout :: Maybe Int
    -- ^ seconds a route's upstream has to take the connection before the
    -- visitor gets a 504; 'Nothing' renders nothing (nginx's 60). For
    -- upstreams that can vanish without a refusal, as the far end of a tunnel.
    , edge_private_names :: [Text]
    -- ^ routes whose access log has the path without its query, and no
    -- referer, which can be the same address: for a sign-in's callback, whose
    -- query holds a one-time code and can hold the domain of the account.
    -- With none, nothing is rendered. nginx's error log still has the whole
    -- request line of one that fails.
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
        , edge_passthrough = []
        , edge_loopback_ports = (8443, 8442)
        , edge_unknown_name = Nothing
        , edge_connect_timeout = Nothing
        , edge_private_names = []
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
        , ["passthrough " <> quoted p.passthrough_name <> " has address " <> quoted h <> ", which is not an IP address" | p <- cfg.edge_passthrough, let h = p.passthrough_to.upstream_host, not (address h)]
        , ["passthrough " <> quoted p.passthrough_name <> " has port " <> tshow n <> ", which is not a port" | p <- cfg.edge_passthrough, let n = p.passthrough_to.upstream_port, n < 1 || n > 65535]
        , ["loopback ports " <> tshow a <> " and " <> tshow b <> " are not two ports other than 80 and 443" | not (null cfg.edge_passthrough), let (a, b) = cfg.edge_loopback_ports, a == b || any (\n -> n < 1 || n > 65535 || n `elem` [80, 443]) [a, b]]
        , ["the text for an unknown name is not one line nginx can read between double quotes" | Just t <- [cfg.edge_unknown_name], Text.null t || Text.any (\c -> Char.isControl c || c `elem` ("\"\\$" :: String)) t]
        , ["the connect timeout " <> tshow n <> " is not in 1..75 seconds" | Just n <- [cfg.edge_connect_timeout], n < 1 || n > 75]
        , ["private name " <> quoted n <> " is not a route's" | n <- cfg.edge_private_names, n `notElem` fmap (.route_name) cfg.edge_routes]
        , ["path " <> quoted (Text.pack p) <> " is not an absolute path nginx can read unquoted" | p <- paths, not (plainPath p)]
        , ["worker user " <> quoted cfg.edge_worker_user <> " is not a user name" | not (userName cfg.edge_worker_user)]
        ]
  where
    names = fmap (.route_name) cfg.edge_routes <> fmap (.passthrough_name) cfg.edge_passthrough
    address h = not (Text.null h) && Text.all (\c -> Char.isDigit c || c == '.') h || Text.any (== ':') h && hostWord h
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
    Text.unlines $
        mconcat
            [
                [ "# written by salmon (Salmon.Builtin.Nodes.Nginx.Edge); edits are overwritten"
                , "daemon off;"
                , "user " <> cfg.edge_worker_user <> ";"
                , "worker_processes auto;"
                , "pid " <> Text.pack cfg.edge_pid_file <> ";"
                , "error_log stderr;"
                ]
            , ["load_module /usr/lib/nginx/modules/ngx_stream_module.so;" | passing]
            ,
                [ ""
                , "events {"
                , "    worker_connections 1024;"
                , "}"
                ]
            , if passing then renderStream cfg else []
            ,
                [ ""
                , "http {"
                , "    access_log syslog:server=unix:/dev/log,tag=nginx_edge;"
                ]
            , [ "    log_format salmon_no_query '$remote_addr - [$time_local] \"$request_method $uri $server_protocol\" $status $body_bytes_sent \"$http_user_agent\"';"
              | not (null cfg.edge_private_names)
              ]
            ,
                [ "    server_tokens off;"
                , "    server_names_hash_bucket_size 128;"
                , ""
                ]
            , if passing then ["    set_real_ip_from 127.0.0.1;", "    real_ip_header proxy_protocol;", ""] else []
            ,
                [ "    ssl_protocols TLSv1.2 TLSv1.3;"
                , "    ssl_certificate " <> Text.pack cfg.edge_tls.tls_cert <> ";"
                , "    ssl_certificate_key " <> Text.pack cfg.edge_tls.tls_key <> ";"
                , ""
                , "    map $http_upgrade $connection_upgrade {"
                , "        default upgrade;"
                , "        '' close;"
                , "    }"
                , ""
                ]
            , mconcat [["    proxy_connect_timeout " <> tshow n <> "s;", ""] | Just n <- [cfg.edge_connect_timeout]]
            ,
                [ "    include " <> Text.pack (routeTablePath cfg) <> ";"
                , "}"
                ]
            ]
  where
    passing = not (null cfg.edge_passthrough)

{- | Port 443 when some names are passed on: a first server reads the name and
sends every connection to loopback with a PROXY header, to the routes or to a
second server, which takes the header off and connects to the name's address.
One server cannot do both: @proxy_protocol@ is on or off for all it proxies.
-}
renderStream :: EdgeConfig -> [Text]
renderStream cfg =
    mconcat
        [
            [ ""
            , "stream {"
            , "    map_hash_bucket_size 128;"
            , ""
            , "    map $ssl_preread_server_name $edge_hop {"
            , "        default 127.0.0.1:" <> tshow routes <> ";"
            ]
        , ["        " <> p.passthrough_name <> " 127.0.0.1:" <> tshow bare <> ";" | p <- cfg.edge_passthrough]
        ,
            [ "    }"
            , ""
            , "    map $ssl_preread_server_name $edge_passthrough {"
            ]
        , ["        " <> p.passthrough_name <> " " <> hostPort p.passthrough_to <> ";" | p <- cfg.edge_passthrough]
        ,
            [ "    }"
            , ""
            , "    server {"
            , "        listen 443;"
            ]
        , ["        listen [::]:443;" | cfg.edge_listen_ipv6]
        ,
            [ "        ssl_preread on;"
            , "        proxy_protocol on;"
            , "        proxy_timeout 3600s;"
            , "        proxy_pass $edge_hop;"
            , "    }"
            , ""
            , "    server {"
            , "        listen 127.0.0.1:" <> tshow bare <> " proxy_protocol;"
            , "        ssl_preread on;"
            , "        proxy_timeout 3600s;"
            , "        proxy_pass $edge_passthrough;"
            , "    }"
            , "}"
            ]
        ]
  where
    (routes, bare) = cfg.edge_loopback_ports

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
            , tlsListens " default_server"
            , ["    server_name _;"]
            , case cfg.edge_unknown_name of
                Nothing -> ["    return 404;"]
                Just t -> ["    default_type text/plain;", "    return 404 \"" <> t <> "\\n\";"]
            , ["}"]
            , concatMap renderRoute cfg.edge_routes
            ]
  where
    listens :: Text -> [Text]
    listens what =
        ("    listen " <> what <> ";")
            : ["    listen [::]:" <> what <> ";" | cfg.edge_listen_ipv6]

    -- the whole of 443, or what 'renderStream' leaves to the routes
    tlsListens :: Text -> [Text]
    tlsListens suffix
        | null cfg.edge_passthrough = listens ("443 ssl" <> suffix)
        | otherwise = ["    listen 127.0.0.1:" <> tshow (fst cfg.edge_loopback_ports) <> " ssl" <> suffix <> " proxy_protocol;"]

    renderRoute :: Route -> [Text]
    renderRoute r =
        mconcat
            [
                [ ""
                , "server {"
                ]
            , tlsListens ""
            , ["    server_name " <> r.route_name <> ";"]
            , ["    access_log syslog:server=unix:/dev/log,tag=nginx_edge salmon_no_query;" | r.route_name `elem` cfg.edge_private_names]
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
setup = setupWatching Systemd.systemdServiceWatchingKeyed

{- | 'setup' with 'Systemd.systemdServiceWatchingFresh': the certificate and
the files are written before their digest is taken, so a renewed certificate or
a new route is served after the pass that brought it, and a second pass
restarts nothing.
-}
setupFresh ::
    Reporter Systemd.Report ->
    Track' (Binary "systemctl") ->
    Track' (Binary "nginx") ->
    Track' EdgeConfig ->
    EdgeConfig ->
    Op
setupFresh = setupWatching (Systemd.systemdServiceWatchingFresh Systemd.KeyedDigest)

setupWatching ::
    ([FilePath] -> Reporter Systemd.Report -> Track' (Binary "systemctl") -> Track' Systemd.Config -> Systemd.Config -> Op) ->
    Reporter Systemd.Report ->
    Track' (Binary "systemctl") ->
    Track' (Binary "nginx") ->
    Track' EdgeConfig ->
    EdgeConfig ->
    Op
setupWatching watching r systemctl nginxBin prereqs cfg =
    watching (watchedFiles cfg) r systemctl trackConfig (systemdConfig cfg)
  where
    trackConfig :: Track' Systemd.Config
    trackConfig = Track $ \_ ->
        op "nginx-edge-setup" (deps [configFiles cfg, justInstall nginxBin, run prereqs cfg]) $ \actions ->
            actions{ref = mkRef "nginx-edge-setup" cfg.edge_unit}
