{-# LANGUAGE OverloadedStrings #-}

{- | Layer 0 coverage for "Salmon.Builtin.Nodes.Nginx.Edge" (F4 of
@specs\/self-hosted-tunnel.md@): the rendered main file, route table and
unit, the refusals, the route table written whole into a temporary
directory, and that no node's public text carries a key's bytes. Also pins
'Nginx.renderVHost', which the edge must not have changed.

Nothing here runs nginx or systemd.
-}
module Test.NginxEdgeSpec (tests) where

import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Char8 as C8
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.IO as TextIO
import System.Directory (doesFileExist)
import System.FilePath ((</>))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, testCase)
import Test.Tasty.QuickCheck (counterexample, elements, forAll, testProperty)

import Salmon.Builtin.Extension
import qualified Salmon.Builtin.Nodes.Binary as Binary
import qualified Salmon.Builtin.Nodes.Filesystem as FS
import qualified Salmon.Builtin.Nodes.Nginx as Nginx
import qualified Salmon.Builtin.Nodes.Nginx.Edge as Edge
import qualified Salmon.Builtin.Nodes.Systemd as Systemd
import Salmon.Op.Actions (Act (..))
import qualified Salmon.Op.Dag as Dag
import Salmon.Op.Ref (mkRef)
import Salmon.Op.Track (Track (..))
import Salmon.Reporter (silent)
import Test.Harness (runUp, withTempDir)
import Test.ServiceOrder (Watching (..), secondPassRestartsNothing)
import Test.SystemdSpec (authoredServiceNotes)

tests :: TestTree
tests =
    testGroup
        "Salmon.Builtin.Nodes.Nginx.Edge"
        [ testCase "run down disables nginx.service: its service node carries one note, the default down of an authored service (feature 1760ba6f)" $
            assertEqual "" [["run down disables nginx.service (systemctl disable --now), so /etc/systemd/system/multi-user.target.wants/nginx.service does not dangle"]] (authoredServiceNotes (Edge.setup silent (Track (const (op "prereqs" nodeps id))) (Track (const (op "prereqs" nodeps id))) (Track (const (op "prereqs" nodeps id))) cfg))
        , testProperty "the unit file is written after the files and certificates it watches, and a second identical apply restarts nothing" $
            forAll ((,) <$> elements [False, True] <*> elements [[], [blog], [blog, wiki{Edge.route_tls = Just (Edge.EdgeTls "/etc/edge/tls/wiki.pem" "/etc/edge/tls/wiki.key")}]]) $ \(fresh, routes) ->
                let c = cfg{Edge.edge_routes = routes}
                    own = [Edge.mainPath c, Edge.routeTablePath c]
                    -- the certificates are the caller's, written by what it passes
                    theirs = Track (\c' -> op "certificates" (deps [FS.filecontents (FS.FileContents p ("" :: Text)) | p <- Edge.watchedFiles c', p `notElem` own]) id)
                 in counterexample (show (fresh, length routes)) $
                        secondPassRestartsNothing
                            (Watching (Edge.systemdConfig c) [(p, mkRef "file-contents" p) | p <- Edge.watchedFiles c])
                            ((if fresh then Edge.setupFresh else Edge.setup) silent ignoreTrack ignoreTrack theirs c)
        , testCase "the main file" $
            assertEqual "" goldenMain (Edge.renderMain cfg)
        , testCase "the route table: redirect, default 404, one server per route with websocket headers" $
            assertEqual "" goldenTable (Edge.renderRouteTable cfg)
        , testCase "the unit runs nginx on the main file, as root" $
            assertEqual "" goldenUnit (Systemd.render_config (Edge.systemdConfig cfg))
        , testCase "the unit watches both files and the certificate and key, each once" $
            assertEqual
                ""
                ["/etc/nginx/salmon-edge/nginx.conf", "/etc/nginx/salmon-edge/routes.conf", "/etc/edge/tls/cert.pem", "/etc/edge/tls/cert.key"]
                (Edge.watchedFiles cfg)
        , testCase "a route's own certificate is rendered in its server and watched" $ do
            let own = Edge.EdgeTls "/etc/edge/tls/blog.pem" "/etc/edge/tls/blog.key"
                cfg' = cfg{Edge.edge_routes = [blog{Edge.route_tls = Just own}, wiki{Edge.route_tls = Just tls}]}
                table = Edge.renderRouteTable cfg'
            assertBool "" ("    server_name blog.tun.example.com;\n    ssl_certificate /etc/edge/tls/blog.pem;\n    ssl_certificate_key /etc/edge/tls/blog.key;\n" `Text.isInfixOf` table)
            assertEqual
                ""
                ["/etc/nginx/salmon-edge/nginx.conf", "/etc/nginx/salmon-edge/routes.conf", "/etc/edge/tls/cert.pem", "/etc/edge/tls/cert.key", "/etc/edge/tls/blog.pem", "/etc/edge/tls/blog.key"]
                (Edge.watchedFiles cfg')
        , testCase "IPv6 listeners only when asked for" $ do
            assertBool "" (not ("[::]" `Text.isInfixOf` Edge.renderRouteTable cfg))
            let six = Edge.renderRouteTable cfg{Edge.edge_listen_ipv6 = True}
            assertEqual "one per route" 2 (length (filter (== "    listen [::]:443 ssl;") (Text.lines six)))
            assertBool "" ("    listen 80 default_server;\n    listen [::]:80 default_server;\n" `Text.isInfixOf` six)
            assertBool "" ("    listen 443 ssl default_server;\n    listen [::]:443 ssl default_server;\n" `Text.isInfixOf` six)
        , testCase "an IPv6 upstream is bracketed" $
            assertBool
                ""
                ( "proxy_pass http://[fd00::2]:8080;"
                    `Text.isInfixOf` Edge.renderRouteTable cfg{Edge.edge_routes = [blog{Edge.route_upstream = Nginx.Upstream "fd00::2" 8080}]}
                )
        , testCase "a route to a unix socket: its server alone changes, its upstream is not looked at" $ do
            let there p = cfg{Edge.edge_sockets = [(wiki.route_name, p)], Edge.edge_routes = [blog, wiki{Edge.route_upstream = Nginx.Upstream "" 0}]}
                one = Text.lines (Edge.renderRouteTable (there "/run/wiki.sock"))
                changed = [l | l <- one, l `notElem` Text.lines (Edge.renderRouteTable cfg)]
            assertEqual "" [] (Edge.validate (there "/run/wiki.sock"))
            assertEqual "" ["    client_max_body_size 64m;", "        proxy_pass http://unix:/run/wiki.sock;", "        proxy_buffering off;"] changed
            mapM_ (\p -> assertBool p (not (null (Edge.validate (there p))))) ["run/wiki.sock", "/run/wiki.sock:/x", "/run/w iki.sock", "/run/wiki;"]
            assertBool "no route's" (not (null (Edge.validate cfg{Edge.edge_sockets = [("other.example.com", "/run/x")]})))
            assertBool "twice" (not (null (Edge.validate cfg{Edge.edge_sockets = [(wiki.route_name, "/run/x"), (wiki.route_name, "/run/y")]})))
        , testCase "no routes is still an edge: redirect and 404" $
            assertEqual "" 2 (length (filter (== "server {") (Text.lines (Edge.renderRouteTable cfg{Edge.edge_routes = []}))))
        , testCase "a sound configuration has nothing said against it" $
            assertEqual "" [] (Edge.validate cfg)
        , testCase "objections are collected, not first-found" $
            assertEqual
                ""
                [ "route name \"Blog.tun.example.com\" is not a lowercase DNS name"
                , "route name \"a;b\" is not a lowercase DNS name"
                , "route name \"-x.example.com\" is not a lowercase DNS name"
                , "route name \"*.tun.example.com\" is not a lowercase DNS name"
                , "route name \"wiki.tun.example.com\" is declared more than once"
                , "route \"a;b\" has upstream host \"10.0.0.2; x\", which is not a host name or address"
                , "route \"-x.example.com\" has upstream port 0, which is not a port"
                , "path \"/etc/edge/tls/my cert.pem\" is not an absolute path nginx can read unquoted"
                , "path \"relative.key\" is not an absolute path nginx can read unquoted"
                , "worker user \"www data\" is not a user name"
                ]
                ( Edge.validate
                    cfg
                        { Edge.edge_worker_user = "www data"
                        , Edge.edge_tls = Edge.EdgeTls "/etc/edge/tls/my cert.pem" "relative.key"
                        , Edge.edge_routes =
                            [ blog{Edge.route_name = "Blog.tun.example.com"}
                            , wiki
                            , wiki
                            , Edge.Route "a;b" (Nginx.Upstream "10.0.0.2; x" 80) Nothing
                            , Edge.Route "-x.example.com" (Nginx.Upstream "10.0.0.2" 0) Nothing
                            , Edge.Route "*.tun.example.com" (Nginx.Upstream "10.0.0.2" 80) Nothing
                            ]
                        }
                )
        , testCase "names passed on: 443 reads the name, the routes move to loopback behind a PROXY header" $ do
            let sharing = cfg{Edge.edge_passthrough = [Edge.Passthrough "own.example.com" (Nginx.Upstream "127.0.0.1" 8444)]}
                table = Text.lines (Edge.renderRouteTable sharing)
                has t l = assertBool (Text.unpack l) (l `elem` t)
            assertEqual "" [] (Edge.validate sharing)
            mapM_
                (has (Text.lines (Edge.renderMain sharing)))
                [ "load_module /usr/lib/nginx/modules/ngx_stream_module.so;"
                , "        default 127.0.0.1:8443;"
                , "        own.example.com 127.0.0.1:8442;"
                , "        own.example.com 127.0.0.1:8444;"
                , "        listen 443;"
                , "        listen 127.0.0.1:8442 proxy_protocol;"
                , "    set_real_ip_from 127.0.0.1;"
                , "    real_ip_header proxy_protocol;"
                ]
            has table "    listen 127.0.0.1:8443 ssl default_server proxy_protocol;"
            has table "    listen 127.0.0.1:8443 ssl proxy_protocol;"
            has table "    listen 80 default_server;"
            assertBool "443 is the stream's" (not (any ("listen 443" `Text.isInfixOf`) table))
        , testCase "names passed on: refusals" $ do
            let p n h port = cfg{Edge.edge_passthrough = [Edge.Passthrough n (Nginx.Upstream h port)]}
                refused c = assertEqual (show c) 1 (length (Edge.validate c))
            mapM_
                refused
                [ p "wiki.tun.example.com" "127.0.0.1" 8444
                , p "own.example.com" "host.example.com" 8444
                , p "own.example.com" "127.0.0.1" 0
                , (p "own.example.com" "127.0.0.1" 8444){Edge.edge_loopback_ports = (8443, 443)}
                , cfg{Edge.edge_unknown_name = Just "a \"quote\""}
                , cfg{Edge.edge_connect_timeout = Just 0}
                ]
        , testCase "a private name: its server alone logs without the query; none renders nothing of it" $ do
            let names = map Edge.route_name cfg.edge_routes
                private = cfg{Edge.edge_private_names = take 1 names}
                logs = filter ("access_log" `Text.isInfixOf`) . Text.lines
                extra new old = length (Text.lines new) - length (Text.lines old)
            assertEqual "" [] (Edge.validate private)
            assertEqual "" ["    access_log syslog:server=unix:/dev/log,tag=nginx_edge salmon_no_query;"] (logs (Edge.renderRouteTable private))
            assertEqual "one line in each file" (1, 1) (extra (Edge.renderMain private) (Edge.renderMain cfg), extra (Edge.renderRouteTable private) (Edge.renderRouteTable cfg))
            assertBool "" (not (any (`Text.isInfixOf` Text.unlines (filter ("log_format" `Text.isInfixOf`) (Text.lines (Edge.renderMain private)))) ["$request ", "$request\"", "$request_uri", "$args", "$http_referer"]))
            assertBool "" (not ("salmon_no_query" `Text.isInfixOf` (Edge.renderMain cfg <> Edge.renderRouteTable cfg)))
            assertEqual "" 1 (length (Edge.validate cfg{Edge.edge_private_names = ["other.example.org"]}))
        , testCase "a text for an unknown name" $
            assertBool "" ("    return 404 \"nobody here\\n\";" `elem` Text.lines (Edge.renderRouteTable cfg{Edge.edge_unknown_name = Just "nobody here"}))
        , testCase "a dropped route is gone from the file after a plain up" $ withTempDir $ \tmp -> do
            let at = cfg{Edge.edge_config_dir = tmp </> "edge"}
            ok1 <- runUp (Edge.configFiles at)
            assertBool "first up failed" ok1
            before <- TextIO.readFile (Edge.routeTablePath at)
            assertBool "" ("wiki.tun.example.com" `Text.isInfixOf` before)
            ok2 <- runUp (Edge.configFiles at{Edge.edge_routes = [blog]})
            assertBool "second up failed" ok2
            after <- TextIO.readFile (Edge.routeTablePath at)
            assertEqual "" (Edge.renderRouteTable at{Edge.edge_routes = [blog]}) after
            assertBool "" (not ("wiki" `Text.isInfixOf` after))
            mainText <- TextIO.readFile (Edge.mainPath at)
            assertEqual "" (Edge.renderMain at) mainText
        , testCase "an invalid configuration is not written and fails the up" $ withTempDir $ \tmp -> do
            let at = cfg{Edge.edge_config_dir = tmp </> "edge", Edge.edge_routes = [blog{Edge.route_name = "a b"}]}
            ok <- runUp (Edge.configFiles at)
            assertBool "up succeeded" (not ok)
            assertBool "the route table was written" . not =<< doesFileExist (Edge.routeTablePath at)
        , testCase "the unit's watch is keyed, and no node's public text holds the key's bytes" $ withTempDir $ \tmp -> do
            let sentinel = "SENTINEL-PRIVATE-KEY-BYTES-3f9a"
                keyFile = tmp </> "cert.key"
                certFile = tmp </> "cert.pem"
            ByteString.writeFile keyFile ("-----BEGIN PRIVATE KEY-----\n" <> C8.pack sentinel <> "\n-----END PRIVATE KEY-----\n")
            ByteString.writeFile certFile "-----BEGIN CERTIFICATE-----\nnot a cert\n-----END CERTIFICATE-----\n"
            let at = cfg{Edge.edge_tls = Edge.EdgeTls certFile keyFile}
                node = Edge.setup silent fakeBin fakeBin (Track $ const noop') at
                acts = Map.elems (Dag.dagNodes (Dag.foldDag Dag.sameRepresentative (evalDeps node)))
                public = Text.unlines (concat [act.shorthand : act.extension.help : act.extension.notes | act <- acts])
                shorthands = fmap (.shorthand) acts
            assertBool "no keyed watch key node" ("systemd-unit-watch-key" `elem` shorthands)
            assertBool "the edge config node is missing" ("nginx-edge-config" `elem` shorthands)
            assertBool "the key's bytes are in public text" (not (Text.pack sentinel `Text.isInfixOf` public))
        , testCase "Nginx.renderVHost is unchanged" $
            assertEqual "" goldenVHost (Nginx.renderVHost (Nginx.VHost "a.example" 80 Nginx.Http [Nginx.Upstream "10.0.0.1" 8080, Nginx.Upstream "10.0.0.2" 8080]))
        ]
  where
    noop' :: Op
    noop' = op "prereqs" nodeps id

    fakeBin :: Track' (Binary.Binary x)
    fakeBin = Track $ const noop'

cfg :: Edge.EdgeConfig
cfg = Edge.edgeConfig tls [blog, wiki]

tls :: Edge.EdgeTls
tls = Edge.EdgeTls "/etc/edge/tls/cert.pem" "/etc/edge/tls/cert.key"

blog :: Edge.Route
blog = Edge.Route "blog.tun.example.com" (Nginx.Upstream "10.77.0.2" 8080) Nothing

wiki :: Edge.Route
wiki = Edge.Route "wiki.tun.example.com" (Nginx.Upstream "10.77.0.3" 3000) Nothing

goldenMain :: Text
goldenMain =
    Text.unlines
        [ "# written by salmon (Salmon.Builtin.Nodes.Nginx.Edge); edits are overwritten"
        , "daemon off;"
        , "user www-data;"
        , "worker_processes auto;"
        , "pid /run/nginx.pid;"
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
        , "    ssl_certificate /etc/edge/tls/cert.pem;"
        , "    ssl_certificate_key /etc/edge/tls/cert.key;"
        , ""
        , "    map $http_upgrade $connection_upgrade {"
        , "        default upgrade;"
        , "        '' close;"
        , "    }"
        , ""
        , "    include /etc/nginx/salmon-edge/routes.conf;"
        , "}"
        ]

goldenTable :: Text
goldenTable =
    Text.unlines $
        [ "# written by salmon (Salmon.Builtin.Nodes.Nginx.Edge); edits are overwritten"
        , ""
        , "server {"
        , "    listen 80 default_server;"
        , "    server_name _;"
        , "    return 301 https://$host$request_uri;"
        , "}"
        , ""
        , "server {"
        , "    listen 443 ssl default_server;"
        , "    server_name _;"
        , "    return 404;"
        , "}"
        ]
            <> route "blog.tun.example.com" "10.77.0.2:8080"
            <> route "wiki.tun.example.com" "10.77.0.3:3000"
  where
    route name upstream =
        [ ""
        , "server {"
        , "    listen 443 ssl;"
        , "    server_name " <> name <> ";"
        , ""
        , "    location / {"
        , "        proxy_pass http://" <> upstream <> ";"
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

goldenUnit :: Text
goldenUnit =
    Text.unlines
        [ "[Unit]\nDescription=nginx TLS edge (from Salmon)\nAfter=network-online.target\n"
        , ""
        , "[Service]\nType=simple\nUser=root\nGroup=root\nUMask=0022\nExecStart=/usr/sbin/nginx -c /etc/nginx/salmon-edge/nginx.conf\nRestart=on-failure\nKillMode=process\nWorkingDirectory=/etc/nginx/salmon-edge\n"
        , ""
        , "[Install]\nWantedBy=multi-user.target\n"
        ]

-- | What 'Nginx.renderVHost' rendered before the edge existed (commit 5f0c760).
goldenVHost :: Text
goldenVHost =
    Text.unlines
        [ "upstream upstream_a_example {"
        , "    server 10.0.0.1:8080;"
        , "    server 10.0.0.2:8080;"
        , "}"
        , ""
        , "server {"
        , "    listen 80;"
        , "    server_name a.example;"
        , ""
        , "    location / {"
        , "        proxy_pass http://upstream_a_example;"
        , "        proxy_set_header Host $host;"
        , "        proxy_set_header X-Real-IP $remote_addr;"
        , "        proxy_set_header X-Forwarded-For $proxy_add_x_forwarded_for;"
        , "        proxy_set_header X-Forwarded-Proto $scheme;"
        , "    }"
        , "}"
        ]
