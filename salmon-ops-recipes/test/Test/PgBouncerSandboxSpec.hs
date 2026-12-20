{-# LANGUAGE OverloadedStrings #-}
-- 'PgBouncer.AuthUser' (cleartext) is deprecated; this spec keeps using it on purpose.
{-# OPTIONS_GHC -Wno-deprecations #-}

{- | Layer 2: 'PgBouncer.sandboxedSystemdConfig', the unit 'PgBouncer.setupSandboxed'
writes, run by a real systemd with Tier A and Tier B of
@specs\/service-sandboxing.md@ applied together (feature 0b614d85).

Tier A is systemd's own directives, and a user manager cannot be trusted to
apply them (on an AppArmor host that restricts unprivileged user namespaces
it starts the service unconfined, see the module notes), so this is a
__system-scope__ unit, under systemd as PID 1 in a rootless podman container
(Debian trixie: its systemd, pgbouncer, Postgres and bubblewrap). The
container needs @--cap-add SYS_ADMIN@ (without it systemd cannot build the
service's namespaces), @SYS_PTRACE@ (for the test to read which namespaces
pgbouncer is in: it is in a user namespace of its own) and @--security-opt unmask=ALL@ (podman covers parts of
@\/proc@, and the kernel then refuses bwrap a fresh one, the same rule
'PgBouncer.sandboxedHardening' is about). Neither is about the unit: a host
has no such masks.

The unit's bytes, the ini and the userlist are salmon's renderers' own; what
salmon does not do here is write them (its file nodes need root on the
host): they are copied in. Then: pgbouncer answers its admin console and
pools a query to Postgres; the process systemd follows is bwrap, and
pgbouncer runs in its own mount, IPC, user, PID and UTS namespaces (not
network) with no capability, @no_new_privs@,
a read-only root and @\/home@ and a writable @\/tmp@; stopping the unit
leaves no process behind. Last, the same unit with @ProtectHostname=yes@
kept fails to start with bwrap's "Can't mount proc", which is why
'PgBouncer.sandboxedHardening' leaves it out.

Skipped loudly without @podman@ or @openssl@ (which 'PgBouncer.renderUserlist'
runs on the host). Building the image needs the network once; later runs hit
podman's layer cache.
-}
module Test.PgBouncerSandboxSpec (tests) where

import Control.Concurrent (threadDelay)
import Control.Exception (bracket)
import Control.Monad (unless, void)
import Data.List (isInfixOf, isPrefixOf)
import Data.Maybe (mapMaybe)
import qualified Data.Text as Text
import System.CPUTime (getCPUTime)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.Process (readProcessWithExitCode)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)

import qualified Salmon.Builtin.Nodes.Bwrap as Bwrap
import qualified Salmon.Builtin.Nodes.PgBouncer as PgBouncer
import qualified Salmon.Builtin.Nodes.Systemd as Systemd

import Test.Harness (requireExecutable, withTempDir)

tests :: TestTree
tests =
    testGroup
        "Salmon.Builtin.Nodes.PgBouncer.setupSandboxed's unit (Tier A and B together, system scope in a podman container, Layer 2)"
        [ testCase "pgbouncer serves under systemd's directives and inside bwrap, and stops cleanly; with ProtectHostname= it cannot start" $
            requireExecutable "podman" $
                requireExecutable "openssl" $
                    withImage $ \img -> withSystemdContainer img run
        ]

-------------------------------------------------------------------------------

password :: String
password = "salmon-sandbox-test"

cfg :: PgBouncer.BouncerConfig
cfg =
    PgBouncer.BouncerConfig
        { PgBouncer.bouncer_config_dir = "/etc/pgbouncer"
        , PgBouncer.bouncer_listen_addr = "127.0.0.1"
        , PgBouncer.bouncer_listen_port = 6432
        , -- 127.0.0.1, not localhost: this container's loopback has no ::1
          -- for Postgres to listen on
          PgBouncer.bouncer_databases = [PgBouncer.BouncerDatabase "app" (PgBouncer.UpstreamDb "127.0.0.1" 5432 "app")]
        , PgBouncer.bouncer_users = [PgBouncer.AuthUser "router" (Text.pack password)]
        , PgBouncer.bouncer_pool_mode = PgBouncer.TransactionPooling
        , PgBouncer.bouncer_max_client_conn = 10
        , PgBouncer.bouncer_default_pool_size = 2
        , PgBouncer.bouncer_server_login_retry = Nothing
        , PgBouncer.bouncer_admin_users = ["router"]
        , PgBouncer.bouncer_routing_file = Nothing
        , PgBouncer.bouncer_auth = PgBouncer.Md5Auth
        , PgBouncer.bouncer_stats_users = []
        , PgBouncer.bouncer_ignore_startup_parameters = []
        }

run :: String -> IO ()
run c = do
    -- Postgres: an md5 role (pgbouncer's userlist holds md5 hashes, so it can
    -- only answer an md5 challenge upstream) and its database.
    waitFor "postgres to accept connections" 60 $ (== ExitSuccess) . fst3 <$> exec c ["pg_isready", "-q", "-h", "127.0.0.1"]
    sh_ c "sed -i 's/scram-sha-256/md5/' /etc/postgresql/*/main/pg_hba.conf"
    sh_ c $
        "su postgres -c \"psql -v ON_ERROR_STOP=1 -qc \\\"SET password_encryption = 'md5'\\\" -c \\\"CREATE ROLE router LOGIN PASSWORD '"
            <> password
            <> "'\\\" -c 'CREATE DATABASE app OWNER router' -c 'SELECT pg_reload_conf()'\""

    -- salmon's renderers, copied in
    userlist <- PgBouncer.renderUserlist (PgBouncer.bouncer_users cfg)
    put c (PgBouncer.configPath cfg) (Text.unpack (PgBouncer.renderIni cfg))
    put c (PgBouncer.userlistPath cfg) (Text.unpack userlist)
    let unit = Systemd.render_config (PgBouncer.sandboxedSystemdConfig cfg)
    put c "/etc/systemd/system/pgbouncer.service" (Text.unpack unit)
    sh_ c "systemctl daemon-reload && systemctl start pgbouncer.service"

    -- it works
    waitFor "pgbouncer's admin console" 30 $ do
        (code, out, _) <- psql c "pgbouncer" "SHOW VERSION"
        pure (code == ExitSuccess && "PgBouncer" `isInfixOf` out)
    (qcode, qout, qerr) <- psql c "app" "SELECT current_database() || '|' || current_user"
    assertEqual ("a query pooled to Postgres: " <> qerr) (ExitSuccess, "app|router") (qcode, trim qout)
    active <- out_ c ["systemctl", "is-active", "pgbouncer.service"]
    assertEqual "the unit" "active" (trim active)

    -- Tier B: systemd follows bwrap; pgbouncer is inside its namespaces
    mainPid <- trim <$> out_ c ["systemctl", "show", "-P", "MainPID", "pgbouncer.service"]
    mainComm <- trim <$> out_ c ["cat", "/proc/" <> mainPid <> "/comm"]
    assertEqual "the unit's main process" "bwrap" mainComm
    pids <- words <$> out_ c ["pgrep", "-x", "pgbouncer"]
    pid <- case pids of
        [p] -> pure p
        _ -> assertFailure ("one pgbouncer process, found " <> show pids) >> pure ""
    status <- lines <$> out_ c ["cat", "/proc/" <> pid <> "/status"]
    let field name = maybe "" (unwords . drop 1 . words) (lookupPrefix (name <> ":") status)
    assertEqual "NSpid: its own PID namespace, two levels deep" 2 (length (words (field "NSpid")))
    -- whose namespaces: systemd's (mount, IPC) and bwrap's (user, PID, UTS); the network is the host's
    let ns n = do
            mine <- trim <$> out_ c ["readlink", "/proc/" <> pid <> "/ns/" <> n]
            init' <- trim <$> out_ c ["readlink", "/proc/1/ns/" <> n]
            pure (mine /= init')
    owns <- traverse (\n -> (,) n <$> ns n) ["mnt", "ipc", "user", "pid", "uts", "net"]
    assertEqual "namespaces of its own" [("mnt", True), ("ipc", True), ("user", True), ("pid", True), ("uts", True), ("net", False)] owns
    -- Tier A (and bwrap dropping its own): nothing
    assertEqual "CapBnd" "0000000000000000" (field "CapBnd")
    assertEqual "CapEff" "0000000000000000" (field "CapEff")
    assertEqual "NoNewPrivs" "1" (field "NoNewPrivs")
    mounts <- mapMaybe mountOf . lines <$> out_ c ["cat", "/proc/" <> pid <> "/mountinfo"]
    let visible point = lastMaybe [opts | (p, opts) <- mounts, p == point]
    assertBool ("/ read-only: " <> show (visible "/")) (maybe False ("ro" `isPrefixOf`) (visible "/"))
    assertBool ("/home read-only (ProtectHome=): " <> show (visible "/home")) (maybe False ("ro" `isPrefixOf`) (visible "/home"))
    assertBool ("/tmp writable (bwrap's bind): " <> show (visible "/tmp")) (maybe False ("rw" `isPrefixOf`) (visible "/tmp"))

    -- stopping signals bwrap only (KillMode=process); the sandbox goes with it
    sh_ c "systemctl stop pgbouncer.service"
    waitFor "no pgbouncer and no bwrap left after the stop" 15 $ do
        (a, _, _) <- exec c ["pgrep", "-x", "pgbouncer"]
        (b, _, _) <- exec c ["pgrep", "-x", "bwrap"]
        pure (a /= ExitSuccess && b /= ExitSuccess)

    -- the composition that does not work, kept so a systemd that changes it is noticed
    let withHostname = PgBouncer.systemdConfigWrapped PgBouncer.hardening (Bwrap.wrapStart Bwrap.bwrapExecutable PgBouncer.sandbox) cfg
    put c "/etc/systemd/system/pgbouncer.service" (Text.unpack (Systemd.render_config withHostname))
    sh_ c "systemctl daemon-reload && systemctl reset-failed pgbouncer.service; systemctl start pgbouncer.service || true"
    waitFor "bwrap refusing its /proc under ProtectHostname=yes, in the journal" 30 $ do
        (_, out, _) <- exec c ["journalctl", "-u", "pgbouncer.service", "--no-pager", "-o", "cat", "-n", "50"]
        pure ("Can't mount proc on /proc" `isInfixOf` out)
    (pcode, _, _) <- psql c "pgbouncer" "SHOW VERSION"
    assertBool "and nothing serves" (pcode /= ExitSuccess)
    void (exec c ["systemctl", "stop", "pgbouncer.service"])

-------------------------------------------------------------------------------

imageTag :: String
imageTag = "localhost/salmon-test-pgbouncer-sandbox:1"

containerfile :: String
containerfile =
    unlines
        [ "FROM docker.io/library/debian:trixie"
        , "RUN apt-get update && DEBIAN_FRONTEND=noninteractive apt-get install -y --no-install-recommends systemd systemd-sysv dbus pgbouncer postgresql postgresql-client bubblewrap procps && apt-get clean && systemctl disable pgbouncer"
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
    let name = "salmon-ops-recipes-test-pgbouncer-sandbox-" <> show t
        start = do
            (code, out, err) <- readProcessWithExitCode "podman" ["run", "-d", "--name", name, "--cap-add", "SYS_ADMIN", "--cap-add", "SYS_PTRACE", "--security-opt", "unmask=ALL", img] ""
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

psql :: String -> String -> String -> IO (ExitCode, String, String)
psql c db query =
    readProcessWithExitCode
        "podman"
        ["exec", "-e", "PGPASSWORD=" <> password, "-e", "PGCONNECT_TIMEOUT=5", c, "psql", "-h", "127.0.0.1", "-p", "6432", "-U", "router", "-Atc", query, db]
        ""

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

lookupPrefix :: String -> [String] -> Maybe String
lookupPrefix p = lastMaybe . filter (p `isPrefixOf`)

lastMaybe :: [a] -> Maybe a
lastMaybe [] = Nothing
lastMaybe xs = Just (last xs)

trim :: String -> String
trim = Text.unpack . Text.strip . Text.pack

fst3 :: (a, b, c) -> a
fst3 (a, _, _) = a
