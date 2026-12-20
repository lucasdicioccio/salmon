{-# LANGUAGE OverloadedStrings #-}

{- | Layer 2: the monitoring exporters over TLS and behind basic auth, and a
collector scraping them with the scrape configuration salmon renders.

In one rootless podman container (Debian trixie, no network, everything on
127.0.0.1): Debian's node_exporter started with 'Monitoring.agentArgs' of an
agent with 'Monitoring.agent_web_config', HAProxy started with
'Haproxy.haproxyArgs' on 'Haproxy.renderConfig' of a configuration whose
exporter has 'Haproxy.haproxy_prometheus_crt' and
'Haproxy.haproxy_prometheus_userlist', PgBouncer's @pgbouncer_exporter@
started with 'Exporter.exporterStart' of an exporter with
'Exporter.exporter_web_config' (node_exporter's file, as @mon_security@
gives both), beside a PgBouncer it logs in to, and Prometheus reading
'Monitoring.renderScrapeConfig' (through @scrape_config_files@) over
'Monitoring.renderTargets'. The operator's files (a CA and a certificate for
127.0.0.1, node_exporter's web configuration with a bcrypt hash, HAProxy's
PEM and userlist fragment with a crypt hash, the collector's password file)
are made in the container by the test, as an operator would provision them:
salmon's renderers only name their paths.

Checked: each exporter answers @\/metrics@ to the right credentials over TLS,
and refuses (401) a wrong password and no credentials, and does not serve
plain HTTP; Prometheus reports the jobs with the right password file @up@,
and a job with a wrong password file and a job with none @down@ with a 401.

Skipped loudly without @podman@. Building the image needs the network once;
later runs hit podman's layer cache.
-}
module Test.MonitoringTlsSpec (tests) where

import Control.Concurrent (threadDelay)
import Control.Exception (bracket)
import Control.Monad (unless, void)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Types as Aeson
import qualified Data.ByteString.Lazy.Char8 as LChar8
import Data.List (isInfixOf)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import qualified Data.Text as Text
import System.CPUTime (getCPUTime)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.Process (readProcessWithExitCode)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)

import qualified Salmon.Builtin.Nodes.Haproxy as Haproxy
import qualified Salmon.Builtin.Nodes.Monitoring as Monitoring
import qualified Salmon.Builtin.Nodes.PgBouncer.Exporter as Exporter
import qualified Salmon.Builtin.Nodes.Systemd as Systemd

import Test.Harness (requireExecutable, withTempDir)

tests :: TestTree
tests =
    testGroup
        "Salmon.Builtin.Nodes.Monitoring and Haproxy: exporters over TLS with basic auth, scraped by Prometheus (podman, Layer 2)"
        [ testCase "the right credentials are served over TLS, a wrong or missing password is refused, by curl and by Prometheus" $
            requireExecutable "podman" $
                withImage $ \img -> withContainer img run
        ]

-------------------------------------------------------------------------------

dir :: FilePath
dir = "/etc/salmon-test"

password, wrongPassword :: String
password = "right-horse-battery-staple"
wrongPassword = "wrong-horse-battery-staple"

agent :: Monitoring.AgentConfig
agent =
    (Monitoring.nodeExporter "127.0.0.1")
        { Monitoring.agent_web_config = Just (dir </> "node-exporter-web.yml")
        , Monitoring.agent_disable_defaults = True
        , Monitoring.agent_collectors_enabled = ["loadavg"]
        }

haproxy :: Haproxy.HaproxyConfig
haproxy =
    (Haproxy.patroniRouter [Haproxy.Member "pg1" "127.0.0.1" 5432 8008])
        { Haproxy.haproxy_config_dir = dir
        , Haproxy.haproxy_listeners = [Haproxy.Listener "leader" "127.0.0.1" 5000 Haproxy.Primary]
        , Haproxy.haproxy_prometheus = Just ("127.0.0.1", 8404)
        , Haproxy.haproxy_prometheus_crt = Just (dir </> "haproxy-metrics.pem")
        , Haproxy.haproxy_prometheus_userlist = Just (dir </> "haproxy-metrics-users.cfg")
        }

-- | The exporter, with node_exporter's web configuration, for a PgBouncer on 6432.
bouncerExporter :: Exporter.ExporterConfig
bouncerExporter =
    (Exporter.pgbouncerExporter "127.0.0.1" 6432 "pgbouncer_stats" (dir </> "stats-password"))
        { Exporter.exporter_passfile = dir </> "exporter.pgpass"
        , Exporter.exporter_web_config = Just (dir </> "node-exporter-web.yml")
        }

statsPassword :: String
statsPassword = "stats-pass"

targetsFile, scrapeFile :: FilePath
targetsFile = dir </> "targets.json"
scrapeFile = dir </> "scrape.yml"

targets :: [Monitoring.TargetGroup]
targets =
    [ Monitoring.TargetGroup (Map.fromList [("job", "node")]) [Monitoring.agentTarget "127.0.0.1" agent]
    , Monitoring.TargetGroup (Map.fromList [("job", "haproxy")]) [Monitoring.Target "127.0.0.1" 8404]
    , Monitoring.TargetGroup (Map.fromList [("job", "pgbouncer")]) [Monitoring.Target "127.0.0.1" 9127]
    ]

jobs :: [Monitoring.ScrapeJob]
jobs =
    [ secured "lab-node" "node" (Just (dir </> "scrape-password"))
    , secured "lab-haproxy" "haproxy" (Just (dir </> "scrape-password"))
    , secured "wrong-node" "node" (Just (dir </> "wrong-password"))
    , secured "wrong-haproxy" "haproxy" (Just (dir </> "wrong-password"))
    , secured "nocred-node" "node" Nothing
    , secured "nocred-haproxy" "haproxy" Nothing
    , secured "lab-pgbouncer" "pgbouncer" (Just (dir </> "scrape-password"))
    , secured "wrong-pgbouncer" "pgbouncer" (Just (dir </> "wrong-password"))
    , secured "nocred-pgbouncer" "pgbouncer" Nothing
    ]
  where
    secured name job pw =
        Monitoring.ScrapeJob
            { Monitoring.sj_name = name
            , Monitoring.sj_files = [targetsFile]
            , Monitoring.sj_keep_job = Just job
            , Monitoring.sj_ca_file = Just (dir </> "ca.pem")
            , Monitoring.sj_basic_auth = (,) "prometheus" <$> pw
            }

run :: String -> IO ()
run c = do
    assertEqual "the scrape configuration validates" [] (Monitoring.validateScrapeConfig (Monitoring.ScrapeConfig scrapeFile jobs))
    assertEqual "the agent validates" [] (Monitoring.validateAgent agent)
    assertEqual "HAProxy's configuration validates" [] (Haproxy.validate haproxy)
    assertEqual "the PgBouncer exporter validates" [] (Exporter.validateExporter bouncerExporter)

    -- the operator's files
    sh_ c $
        unwords
            [ "set -e; mkdir -p " <> dir <> "; cd " <> dir <> ";"
            , "openssl req -x509 -newkey ec -pkeyopt ec_paramgen_curve:P-256 -nodes -days 2 -subj /CN=salmon-test-ca -keyout ca.key -out ca.pem 2>/dev/null;"
            , "openssl req -newkey ec -pkeyopt ec_paramgen_curve:P-256 -nodes -subj /CN=127.0.0.1 -keyout server.key -out server.csr 2>/dev/null;"
            , "printf 'subjectAltName=IP:127.0.0.1\\n' > san.ext;"
            , "openssl x509 -req -in server.csr -CA ca.pem -CAkey ca.key -CAcreateserial -days 2 -extfile san.ext -out server.pem 2>/dev/null;"
            , "cat server.pem server.key > haproxy-metrics.pem"
            ]
    bcrypt <- trim <$> outIn c password ["sh", "-c", "htpasswd -niB prometheus | cut -d: -f2-"]
    crypt <- trim <$> outIn c password ["openssl", "passwd", "-6", "-stdin"]
    put c (dir </> "node-exporter-web.yml") $
        unlines
            [ "tls_server_config:"
            , "  cert_file: " <> dir </> "server.pem"
            , "  key_file: " <> dir </> "server.key"
            , "basic_auth_users:"
            , "  prometheus: " <> show bcrypt
            ]
    put c (dir </> "haproxy-metrics-users.cfg") $
        unlines ["userlist " <> Text.unpack Haproxy.metricsUserlist, "    user prometheus password " <> crypt]
    put c (dir </> "scrape-password") password
    put c (dir </> "wrong-password") wrongPassword
    -- a PgBouncer for the exporter to log in to (the exporter exits without one)
    put c (dir </> "userlist.txt") ("\"pgbouncer_stats\" \"" <> statsPassword <> "\"\n")
    put c (dir </> "pgbouncer.ini") $
        unlines
            [ "[databases]"
            , "[pgbouncer]"
            , "listen_addr = 127.0.0.1"
            , "listen_port = 6432"
            , "unix_socket_dir ="
            , "auth_type = md5"
            , "auth_file = " <> dir </> "userlist.txt"
            , "stats_users = pgbouncer_stats"
            , "ignore_startup_parameters = extra_float_digits"
            ]
    passfile <- either (assertFailure . Text.unpack) pure (Exporter.passfileLine bouncerExporter (Text.pack statsPassword))
    put c (Exporter.exporter_passfile bouncerExporter) (Text.unpack passfile)
    sh_ c ("chmod 0600 " <> Exporter.exporter_passfile bouncerExporter <> "; chmod a+r " <> dir </> "userlist.txt " <> dir </> "pgbouncer.ini")

    -- salmon's renderings
    put c (Haproxy.configPath haproxy) (Text.unpack (Haproxy.renderConfig haproxy))
    put c targetsFile (Text.unpack (Monitoring.renderTargets targets))
    put c scrapeFile (Text.unpack (Monitoring.renderScrapeConfig jobs))
    put c (dir </> "prometheus.yml") $
        unlines ["global:", "  scrape_interval: 2s", "  scrape_timeout: 1s", "scrape_config_files:", "  - " <> show scrapeFile]

    -- the exporters, started as their units would start them
    let exporterArgs = map Text.unpack (Monitoring.agentArgs agent)
    assertBool (show exporterArgs) (("--web.config.file=" <> dir </> "node-exporter-web.yml") `elem` exporterArgs)
    detached c ("/usr/bin/prometheus-node-exporter" : exporterArgs)
    detached c ("/usr/sbin/haproxy" : map Text.unpack (Haproxy.haproxyArgs haproxy))
    detached c ["/usr/sbin/pgbouncer", "-u", "postgres", dir </> "pgbouncer.ini"]
    waitFor "PgBouncer to listen" 30 $ (\(code, _, _) -> code == ExitSuccess) <$> exec c ["bash", "-c", "exec 3<>/dev/tcp/127.0.0.1/6432"]
    let Systemd.Start bouncerExe bouncerArgs = Exporter.exporterStart bouncerExporter
    assertBool (show bouncerArgs) (("--web.config.file=" <> Text.pack (dir </> "node-exporter-web.yml")) `elem` bouncerArgs)
    detached c (bouncerExe : map Text.unpack bouncerArgs)
    detached c ["/usr/bin/prometheus", "--config.file=" <> dir </> "prometheus.yml", "--storage.tsdb.path=/tmp/prometheus", "--web.listen-address=127.0.0.1:9090"]

    -- by hand: each exporter
    let node = "https://127.0.0.1:9100/metrics"
        box = "https://127.0.0.1:8404/metrics"
        bouncer = "https://127.0.0.1:9127/metrics"
    waitFor "node_exporter over TLS" 30 $ (== "200") <$> status c node (Just password)
    waitFor "HAProxy's exporter over TLS" 30 $ (== "200") <$> status c box (Just password)
    waitFor "pgbouncer_exporter over TLS" 30 $ (== "200") <$> status c bouncer (Just password)
    nodeBody <- body c node password
    assertBool "node_exporter's metrics" ("node_load1" `isInfixOf` nodeBody)
    boxBody <- body c box password
    assertBool "HAProxy's metrics" ("haproxy_process_" `isInfixOf` boxBody)
    bouncerBody <- body c bouncer password
    assertBool "PgBouncer's metrics, logged in" ("pgbouncer_up 1" `isInfixOf` bouncerBody)
    mapM_
        ( \url -> do
            status c url (Just wrongPassword) >>= assertEqual (url <> ", a wrong password") "401"
            status c url Nothing >>= assertEqual (url <> ", no credentials") "401"
            plain <- status c ("http" <> drop 5 url) (Just password)
            assertBool (url <> " over plain HTTP: " <> plain) (plain /= "200")
        )
        [node, box, bouncer]

    -- Prometheus, with salmon's scrape configuration
    waitFor "Prometheus to scrape every job once" 60 $ do
        ts <- activeTargets c
        pure (length ts == length jobs && all (\(_, h, _) -> h /= "unknown") ts)
    ts <- activeTargets c
    let health pool = [(h, e) | (p, h, e) <- ts, p == pool]
    mapM_ (\pool -> assertEqual pool [("up", "")] (health pool)) ["lab-node", "lab-haproxy", "lab-pgbouncer"]
    mapM_
        ( \pool -> case health pool of
            [("down", e)] -> assertBool (pool <> ": " <> e) ("401" `isInfixOf` e)
            other -> assertFailure (pool <> ": " <> show other)
        )
        ["wrong-node", "wrong-haproxy", "wrong-pgbouncer", "nocred-node", "nocred-haproxy", "nocred-pgbouncer"]

-- | @(scrapePool, health, lastError)@ of each active target.
activeTargets :: String -> IO [(String, String, String)]
activeTargets c = do
    (code, out, _) <- exec c ["curl", "-s", "http://127.0.0.1:9090/api/v1/targets?state=active"]
    if code /= ExitSuccess
        then pure []
        else pure (fromMaybe [] (Aeson.decode (LChar8.pack out) >>= Aeson.parseMaybe parse))
  where
    parse = Aeson.withObject "response" $ \o -> do
        d <- o Aeson..: "data"
        as <- d Aeson..: "activeTargets"
        traverse (Aeson.withObject "target" $ \t -> (,,) <$> t Aeson..: "scrapePool" <*> t Aeson..: "health" <*> t Aeson..: "lastError") as

-- | The HTTP status of a GET, credentials given to curl on stdin (not argv).
status :: String -> String -> Maybe String -> IO String
status c url creds = do
    (_, out, _) <- curlIn c url creds ["-s", "-o", "/dev/null", "-w", "%{http_code}"]
    pure (trim out)

body :: String -> String -> String -> IO String
body c url pw = do
    (code, out, err) <- curlIn c url (Just pw) ["-sf"]
    unless (code == ExitSuccess) $ assertFailure ("GET " <> url <> ": " <> err)
    pure out

curlIn :: String -> String -> Maybe String -> [String] -> IO (ExitCode, String, String)
curlIn c url creds flags =
    readProcessWithExitCode
        "podman"
        (["exec", "-i", c, "curl", "--cacert", dir </> "ca.pem", "-K", "-"] <> flags <> [url])
        (maybe "" (\p -> "user = \"prometheus:" <> p <> "\"\n") creds)

-------------------------------------------------------------------------------

imageTag :: String
imageTag = "localhost/salmon-test-exporter-tls:2"

containerfile :: String
containerfile =
    unlines
        [ "FROM docker.io/library/debian:trixie"
        , "RUN apt-get update && DEBIAN_FRONTEND=noninteractive apt-get install -y --no-install-recommends prometheus prometheus-node-exporter haproxy pgbouncer prometheus-pgbouncer-exporter curl openssl apache2-utils ca-certificates && apt-get clean"
        ]

withImage :: (String -> IO a) -> IO a
withImage act = withTempDir $ \tmp -> do
    writeFile (tmp </> "Containerfile") containerfile
    (code, out, err) <- readProcessWithExitCode "podman" ["build", "-q", "-t", imageTag, "-f", tmp </> "Containerfile", tmp] ""
    unless (code == ExitSuccess) $ assertFailure ("podman build failed:\n" <> out <> err)
    act imageTag

withContainer :: String -> (String -> IO a) -> IO a
withContainer img act = do
    t <- getCPUTime
    let name = "salmon-ops-recipes-test-exporter-tls-" <> show t
        start = do
            (code, out, err) <- readProcessWithExitCode "podman" ["run", "-d", "--rm", "--network", "none", "--name", name, img, "sleep", "infinity"] ""
            unless (code == ExitSuccess) $ do
                void (readProcessWithExitCode "podman" ["rm", "-f", "-t", "0", name] "")
                assertFailure ("podman run failed:\n" <> out <> err)
            pure name
        stop c = void (readProcessWithExitCode "podman" ["rm", "-f", "-t", "0", c] "")
    bracket start stop act

exec :: String -> [String] -> IO (ExitCode, String, String)
exec c args = readProcessWithExitCode "podman" (["exec", c] <> args) ""

detached :: String -> [String] -> IO ()
detached c args = do
    (code, out, err) <- readProcessWithExitCode "podman" (["exec", "-d", c] <> args) ""
    unless (code == ExitSuccess) $ assertFailure (show args <> " did not start: " <> out <> err)

sh_ :: String -> String -> IO ()
sh_ c script = do
    (code, out, err) <- exec c ["sh", "-c", script]
    unless (code == ExitSuccess) $ assertFailure ("in the container: " <> script <> "\n" <> out <> err)

-- | Runs a command with the given stdin, its stdout.
outIn :: String -> String -> [String] -> IO String
outIn c input args = do
    (code, out, err) <- readProcessWithExitCode "podman" (["exec", "-i", c] <> args) input
    unless (code == ExitSuccess) $ assertFailure (show args <> " failed in the container: " <> err)
    pure out

put :: String -> FilePath -> String -> IO ()
put c path content = do
    (code, out, err) <- readProcessWithExitCode "podman" ["exec", "-i", c, "sh", "-c", "cat > \"$1\"", "sh", path] content
    unless (code == ExitSuccess) $ assertFailure ("writing " <> path <> ": " <> out <> err)

waitFor :: String -> Int -> IO Bool -> IO ()
waitFor what seconds probe = go (seconds * 2)
  where
    go :: Int -> IO ()
    go 0 = assertFailure ("timed out waiting for " <> what)
    go n = do
        ok <- probe
        unless ok $ threadDelay 500000 >> go (n - 1)

trim :: String -> String
trim = Text.unpack . Text.strip . Text.pack
