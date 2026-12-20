{-# LANGUAGE OverloadedStrings #-}

{- | Layer 2: the unit 'Monitoring.setup' writes for node_exporter, run by a
real systemd, with and without 'Monitoring.hardening' (feature 8b42712b).

Like "Test.PgBouncerSandboxSpec", a __system-scope__ unit under systemd as
PID 1 in a rootless podman container (Debian trixie: its systemd, D-Bus and
@prometheus-node-exporter@ 1.9), since a user manager cannot be trusted to
apply the sandboxing directives. The container needs @--cap-add SYS_ADMIN@
(for systemd to build the service's namespaces) and @--security-opt
unmask=ALL@ (podman masks parts of @\/proc@ and @\/sys@ the exporter reads);
neither is about the unit.

The unit's bytes are 'Systemd.render_config' of 'Monitoring.systemdConfig',
copied in (salmon's file nodes would need root on the host), for an exporter
configured as @cp_monitoring@ configures it: the default collectors plus the
systemd collector, limited by @--collector.systemd.unit-include@ (here to
units the container has: @dbus.service@ and the exporter's own). The
exporter is started under the unhardened unit, scraped, then under the
hardened one, scraped again. Checked: every collector that succeeds without
the sandbox succeeds with it, and the hardened scrape has the same metric
names and the same file systems; the systemd collector reads unit states
over D-Bus; @netdev@ and @arp@ (rtnetlink, hence @AF_NETLINK@) succeed; the
process has no capability, @no_new_privs@ and a read-only root;
@systemd-analyze security@'s exposure score is lower; and, hardened with a
web configuration (TLS, as @mon_security@ gives it), the exporter still
reads its file, certificate and key and serves only TLS.

Skipped loudly without @podman@. Building the image needs the network once;
later runs hit podman's layer cache.
-}
module Test.MonitoringSystemdSpec (tests) where

import Control.Concurrent (threadDelay)
import Control.Exception (bracket)
import Control.Monad (unless, void)
import Data.List (isInfixOf, isPrefixOf, nub, sort)
import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe)
import qualified Data.Text as Text
import System.CPUTime (getCPUTime)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.Process (readProcessWithExitCode)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)
import Text.Read (readMaybe)

import qualified Salmon.Builtin.Nodes.Monitoring as Monitoring
import qualified Salmon.Builtin.Nodes.Systemd as Systemd

import Test.Harness (requireExecutable, withTempDir)

tests :: TestTree
tests =
    testGroup
        "Salmon.Builtin.Nodes.Monitoring's unit under systemd, plain and hardened (system scope in a podman container, Layer 2)"
        [ testCase "node_exporter serves the same collectors under Monitoring.hardening, its systemd collector over D-Bus, with no capability" $
            requireExecutable "podman" $
                withImage $ \img -> withSystemdContainer img run
        ]

-------------------------------------------------------------------------------

agent :: Monitoring.AgentConfig
agent =
    (Monitoring.nodeExporter "127.0.0.1")
        { Monitoring.agent_collectors_enabled = ["systemd"]
        , Monitoring.agent_extra_flags = ["--collector.systemd.unit-include=(dbus[.]service|prometheus-node-exporter[.]service)"]
        }

unitPath :: FilePath
unitPath = "/etc/systemd/system/" <> Text.unpack (Monitoring.agent_unit_name agent)

-- | What one scrape and the unit's process say.
data Observed = Observed
    { obs_metrics :: [String]
    , obs_collectors :: Map.Map String Bool
    , obs_filesystems :: [String]
    , obs_status :: [String]
    , obs_mounts :: [(String, String)]
    , obs_exposure :: Maybe Double
    }

run :: String -> IO ()
run c = do
    plain <- startAndScrape c agent
    hard <- startAndScrape c (Monitoring.hardenedExporter agent)

    let succeeded o = Map.keys (Map.filter id (obs_collectors o))
    assertBool "some collectors succeed unsandboxed" (length (succeeded plain) > 10)
    assertEqual "the collectors that succeed, hardened" (succeeded plain) (succeeded hard)
    assertEqual "the metric names, hardened" (obs_metrics plain) (obs_metrics hard)
    assertEqual "the file systems the filesystem collector reports, hardened" (obs_filesystems plain) (obs_filesystems hard)
    assertBool "the filesystem collector reports something" (not (null (obs_filesystems hard)))
    mapM_
        (\n -> assertEqual ("collector " <> n <> ", hardened") (Just True) (Map.lookup n (obs_collectors hard)))
        ["systemd", "netdev", "arp", "filesystem", "cpu", "meminfo"]

    -- the sandbox, as the kernel sees the process
    let field o name = maybe "" (unwords . drop 1 . words) (lastMaybe (filter ((name <> ":") `isPrefixOf`) (obs_status o)))
    assertEqual "CapBnd" "0000000000000000" (field hard "CapBnd")
    assertEqual "NoNewPrivs" "1" (field hard "NoNewPrivs")
    assertEqual "NoNewPrivs, unsandboxed" "0" (field plain "NoNewPrivs")
    let visible o point = lastMaybe [opts | (p, opts) <- obs_mounts o, p == point]
    assertBool ("/ read-only: " <> show (visible hard "/")) (maybe False ("ro" `isPrefixOf`) (visible hard "/"))

    case (obs_exposure plain, obs_exposure hard) of
        (Just p, Just h) -> assertBool ("systemd-analyze security: " <> show p <> " then " <> show h) (h < p)
        other -> assertFailure ("no exposure score from systemd-analyze security: " <> show other)

    tlsUnderHardening c

{- | The hardened unit with 'Monitoring.agent_web_config' (@mon_security@'s
web configuration): the exporter reads the file, the certificate and the key
(root's, group @prometheus@, 0640) through @ProtectSystem=strict@'s read-only
tree, serves TLS, and keeps the sandbox.
-}
tlsUnderHardening :: String -> IO ()
tlsUnderHardening c = do
    let dir = "/etc/salmon-test-tls"
        web = dir </> "node-exporter-web.yml"
        cfg = (Monitoring.hardenedExporter agent){Monitoring.agent_web_config = Just web}
    assertEqual "the configuration validates" [] (Monitoring.validateAgent cfg)
    sh_ c $
        unwords
            [ "set -e; mkdir -p " <> dir <> "; cd " <> dir <> ";"
            , "openssl req -x509 -newkey ec -pkeyopt ec_paramgen_curve:P-256 -nodes -days 2 -subj /CN=salmon-test-ca -keyout ca.key -out ca.pem 2>/dev/null;"
            , "openssl req -newkey ec -pkeyopt ec_paramgen_curve:P-256 -nodes -subj /CN=127.0.0.1 -keyout server.key -out server.csr 2>/dev/null;"
            , "printf 'subjectAltName=IP:127.0.0.1\\n' > san.ext;"
            , "openssl x509 -req -in server.csr -CA ca.pem -CAkey ca.key -CAcreateserial -days 2 -extfile san.ext -out server.pem 2>/dev/null"
            ]
    put c web (unlines ["tls_server_config:", "  cert_file: " <> dir </> "server.pem", "  key_file: " <> dir </> "server.key"])
    sh_ c ("cd " <> dir <> " && chown root:prometheus server.key server.pem node-exporter-web.yml && chmod 0640 server.key node-exporter-web.yml && chmod 0600 ca.key")
    put c unitPath (Text.unpack (Systemd.render_config (Monitoring.systemdConfig cfg)))
    sh_ c "systemctl daemon-reload && systemctl restart prometheus-node-exporter.service"
    let https = ["curl", "-sf", "--cacert", dir </> "ca.pem", "https://127.0.0.1:9100/metrics"]
    waitFor "node_exporter to answer over TLS" 30 $ (== ExitSuccess) . fst3 <$> exec c (take 4 https <> ["-o", "/dev/null"] <> drop 4 https)
    body <- lines <$> out_ c https
    assertBool "metrics over TLS" (any ("node_scrape_collector_success{" `isPrefixOf`) body)
    (plainCode, _, _) <- exec c ["curl", "-sf", "-o", "/dev/null", "http://127.0.0.1:9100/metrics"]
    assertBool "plain HTTP is no longer served" (plainCode /= ExitSuccess)
    pid <- trim <$> out_ c ["systemctl", "show", "-P", "MainPID", "prometheus-node-exporter.service"]
    status <- lines <$> out_ c ["cat", "/proc/" <> pid <> "/status"]
    assertBool "still no capability and no_new_privs" (all (`elem` status) ["CapBnd:\t0000000000000000", "NoNewPrivs:\t1"])

startAndScrape :: String -> Monitoring.AgentConfig -> IO Observed
startAndScrape c cfg = do
    put c unitPath (Text.unpack (Systemd.render_config (Monitoring.systemdConfig cfg)))
    sh_ c "systemctl daemon-reload && systemctl restart prometheus-node-exporter.service"
    waitFor "node_exporter to answer" 30 $ (== ExitSuccess) . fst3 <$> exec c ["curl", "-sf", "-o", "/dev/null", "http://127.0.0.1:9100/metrics"]
    -- a second scrape: the first may race the systemd collector's first D-Bus call
    void (exec c ["curl", "-sf", "-o", "/dev/null", "http://127.0.0.1:9100/metrics"])
    body <- lines <$> out_ c ["curl", "-sf", "http://127.0.0.1:9100/metrics"]
    active <- trim <$> out_ c ["systemctl", "is-active", "prometheus-node-exporter.service"]
    assertEqual "the unit" "active" active
    pid <- trim <$> out_ c ["systemctl", "show", "-P", "MainPID", "prometheus-node-exporter.service"]
    status <- lines <$> out_ c ["cat", "/proc/" <> pid <> "/status"]
    mounts <- mapMaybe mountOf . lines <$> out_ c ["cat", "/proc/" <> pid <> "/mountinfo"]
    (_, sec, _) <- exec c ["systemd-analyze", "security", "--no-pager", "prometheus-node-exporter.service"]
    let samples = filter (\l -> not ("#" `isPrefixOf` l) && not (null l)) body
        name = takeWhile (`notElem` ("{ " :: String))
        ours l = not (any (`isPrefixOf` l) ["go_", "process_", "promhttp_"])
        collectors =
            Map.fromList
                [ (takeWhile (/= '"') (drop 1 (dropWhile (/= '"') l)), last (words l) == "1")
                | l <- samples
                , "node_scrape_collector_success{" `isPrefixOf` l
                ]
        filesystems = sort [takeWhile (/= ' ') l | l <- samples, "node_filesystem_size_bytes{" `isPrefixOf` l]
    -- the systemd collector read a unit state over D-Bus
    assertBool
        "node_systemd_unit_state for dbus.service, active"
        (any (\l -> "node_systemd_unit_state{name=\"dbus.service\",state=\"active\"" `isPrefixOf` l && last (words l) == "1") samples)
    pure
        Observed
            { obs_metrics = sort (nub [name l | l <- samples, ours l])
            , obs_collectors = collectors
            , obs_filesystems = filesystems
            , obs_status = status
            , obs_mounts = mounts
            , obs_exposure = exposure sec
            }
  where
    -- "→ Overall exposure level for x.service: 5.6 MEDIUM :-|"
    exposure out = case [drop 1 (dropWhile (/= ':') l) | l <- lines out, "Overall exposure level" `isInfixOf` l] of
        (rest : _) -> case words rest of
            (n : _) -> readMaybe n
            _ -> Nothing
        _ -> Nothing

-------------------------------------------------------------------------------

imageTag :: String
imageTag = "localhost/salmon-test-node-exporter-hardening:2"

containerfile :: String
containerfile =
    unlines
        [ "FROM docker.io/library/debian:trixie"
        , "RUN apt-get update && DEBIAN_FRONTEND=noninteractive apt-get install -y --no-install-recommends systemd systemd-sysv dbus prometheus-node-exporter curl procps openssl ca-certificates && apt-get clean && systemctl disable prometheus-node-exporter.service"
        , "CMD [\"/sbin/init\"]"
        ]

-- | The image, built (or found in podman's cache). Left in the cache afterwards, like the pulled images of the other podman specs.
withImage :: (String -> IO a) -> IO a
withImage act = withTempDir $ \dir -> do
    writeFile (dir </> "Containerfile") containerfile
    (code, out, err) <- readProcessWithExitCode "podman" ["build", "-q", "-t", imageTag, "-f", dir </> "Containerfile", dir] ""
    unless (code == ExitSuccess) $ assertFailure ("podman build failed:\n" <> out <> err)
    act imageTag

withSystemdContainer :: String -> (String -> IO a) -> IO a
withSystemdContainer img act = do
    t <- getCPUTime
    let name = "salmon-ops-recipes-test-node-exporter-" <> show t
        start = do
            (code, out, err) <- readProcessWithExitCode "podman" ["run", "-d", "--name", name, "--cap-add", "SYS_ADMIN", "--security-opt", "unmask=ALL", img] ""
            unless (code == ExitSuccess) $ do
                void (readProcessWithExitCode "podman" ["rm", "-f", "-t", "0", name] "")
                assertFailure ("podman run failed:\n" <> out <> err)
            pure name
        stop c = void (readProcessWithExitCode "podman" ["rm", "-f", "-t", "0", c] "")
    bracket start stop $ \c -> do
        waitFor "systemd to finish booting" 90 $ do
            (_, out, _) <- exec c ["systemctl", "is-system-running"]
            pure (trim out `elem` ["running", "degraded"])
        act c

-------------------------------------------------------------------------------

exec :: String -> [String] -> IO (ExitCode, String, String)
exec c args = readProcessWithExitCode "podman" (["exec", c] <> args) ""

out_ :: String -> [String] -> IO String
out_ c args = do
    (code, out, err) <- exec c args
    unless (code == ExitSuccess) $ assertFailure (show args <> " failed in the container: " <> out <> err)
    pure out

sh_ :: String -> String -> IO ()
sh_ c script = void (out_ c ["sh", "-c", script])

put :: String -> FilePath -> String -> IO ()
put c path content = do
    (code, out, err) <- readProcessWithExitCode "podman" ["exec", "-i", c, "sh", "-c", "cat > \"$1\"", "sh", path] content
    unless (code == ExitSuccess) $ assertFailure ("writing " <> path <> " in the container: " <> out <> err)

-- | Polls once a second.
waitFor :: String -> Int -> IO Bool -> IO ()
waitFor what seconds probe = go seconds
  where
    go n = do
        ok <- probe
        unless ok $
            if n <= 0
                then assertFailure ("timed out waiting for " <> what)
                else threadDelay 1000000 >> go (n - 1)

-- | Mount point and mount options of a @mountinfo@ line.
mountOf :: String -> Maybe (String, String)
mountOf l = case words l of
    (_ : _ : _ : _ : point : opts : _) -> Just (point, opts)
    _ -> Nothing

lastMaybe :: [a] -> Maybe a
lastMaybe [] = Nothing
lastMaybe xs = Just (last xs)

trim :: String -> String
trim = Text.unpack . Text.strip . Text.pack

fst3 :: (a, b, c) -> a
fst3 (a, _, _) = a
