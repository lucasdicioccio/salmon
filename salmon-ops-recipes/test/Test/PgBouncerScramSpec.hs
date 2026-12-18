{-# LANGUAGE OverloadedStrings #-}
-- 'PgBouncer.AuthUser' (cleartext) is deprecated; this spec keeps using it on purpose.
{-# OPTIONS_GHC -Wno-deprecations #-}

{- | Layer 2 for feature 8e96116f: pgbouncer in front of a Postgres 17 whose
@pg_hba.conf@ is left at its default (@scram-sha-256@ for TCP), in a rootless
podman container (Debian trixie: its pgbouncer 1.24.1 and Postgres 17; the
image 'Test.PgBouncerSandboxSpec' builds, so the two share podman's cache).

First the defect, kept so a pgbouncer that learns to do otherwise is
noticed: with 'PgBouncer.Md5Auth' (what every declaration rendered before
the field existed: @auth_type = md5@ and an md5 userlist), a query through
the bouncer fails and pgbouncer logs @wrong password type@, since an md5 hash
cannot answer the server's SCRAM challenge. Then the fix: the same
declaration with 'PgBouncer.ScramAuth' (@auth_type = scram-sha-256@, a
cleartext userlist, @0600@ @postgres:postgres@) pools the query, the client
having authenticated to pgbouncer with SCRAM (@require_auth=scram-sha-256@
passes, @require_auth=md5@ is refused). The password holds a double quote
and a space, so the auth file's escape is exercised.

The ini and userlist are salmon's renderers' own, copied in (salmon's file
nodes would need root on the host to give the file to @postgres@); pgbouncer
runs in the foreground under @su@, not as the systemd unit
('Test.PgBouncerSandboxSpec' covers the unit). Skipped loudly without
@podman@ or @openssl@ (which 'PgBouncer.renderUserlist' runs on the host).

Last (feature 80b35765), the same 'PgBouncer.ScramAuth' declaration with the
user's password in a file ('PgBouncer.AuthUserPasswordFile', read on the
host when the userlist is rendered) pools the query too.
-}
module Test.PgBouncerScramSpec (tests) where

import Control.Concurrent (threadDelay)
import Control.Exception (bracket)
import Control.Monad (unless, void)
import Data.List (isInfixOf)
import qualified Data.ByteString.Char8 as Char8
import qualified Data.Text as Text
import System.CPUTime (getCPUTime)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.Process (readProcessWithExitCode)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertEqual, assertFailure, testCase)

import qualified Salmon.Builtin.Nodes.PgBouncer as PgBouncer

import Test.Harness (requireExecutable, withTempDir)

tests :: TestTree
tests =
    testGroup
        "Salmon.Builtin.Nodes.PgBouncer.bouncer_auth against Postgres 17's default scram-sha-256 hba (podman, Layer 2)"
        [ testCase "Md5Auth fails upstream with \"wrong password type\"; ScramAuth pools the query, with SCRAM on both sides, its password inline or in a file" $
            requireExecutable "podman" $
                requireExecutable "openssl" $
                    withImage $ \img -> withContainer img run
        ]

-------------------------------------------------------------------------------

-- | A double quote and a space: the cleartext auth file's escape is exercised.
password :: String
password = "salmon \"scram\" test"

cfg :: PgBouncer.BouncerConfig
cfg =
    PgBouncer.BouncerConfig
        { PgBouncer.bouncer_config_dir = "/etc/pgbouncer"
        , PgBouncer.bouncer_listen_addr = "127.0.0.1"
        , PgBouncer.bouncer_listen_port = 6432
        , PgBouncer.bouncer_databases = [PgBouncer.BouncerDatabase "app" (PgBouncer.UpstreamDb "127.0.0.1" 5432 "app")]
        , PgBouncer.bouncer_users = [PgBouncer.AuthUser "router" (Text.pack password)]
        , PgBouncer.bouncer_pool_mode = PgBouncer.TransactionPooling
        , PgBouncer.bouncer_max_client_conn = 10
        , PgBouncer.bouncer_default_pool_size = 2
        , PgBouncer.bouncer_admin_users = []
        , PgBouncer.bouncer_routing_file = Nothing
        , PgBouncer.bouncer_auth = PgBouncer.Md5Auth
        }

run :: String -> IO ()
run c = do
    sh_ c "pg_ctlcluster $(ls /etc/postgresql) main start"
    waitFor "postgres to accept connections" 60 $ (== ExitSuccess) . fst3 <$> exec c ["pg_isready", "-q", "-h", "127.0.0.1"]
    -- the hba is the package's: SCRAM for TCP from 127.0.0.1, nothing changed
    hba <- out_ c ["sh", "-c", "grep -E '^host +all +all +127.0.0.1/32' /etc/postgresql/*/main/pg_hba.conf"]
    assertBool ("the default hba asks for scram-sha-256: " <> hba) ("scram-sha-256" `isInfixOf` hba)
    -- a role with Postgres 17's default password_encryption (scram-sha-256)
    (code, out, err) <-
        readProcessWithExitCode
            "podman"
            -- the password through the environment and a psql variable, so no quoting of ours is involved
            ["exec", "-i", "-e", "PW=" <> password, c, "su", "postgres", "-s", "/bin/sh", "-c", "psql -v ON_ERROR_STOP=1 -q -v pw=\"$PW\""]
            "CREATE ROLE router LOGIN PASSWORD :'pw';\nCREATE DATABASE app OWNER router;\n"
    unless (code == ExitSuccess) $ assertFailure ("creating the role: " <> out <> err)
    stored <- out_ c ["su", "postgres", "-c", "psql -Atc \"SELECT left(rolpassword, 14) FROM pg_authid WHERE rolname = 'router'\""]
    assertEqual "the role's password is stored as SCRAM" "SCRAM-SHA-256$" (trim stored)

    -- the defect: Md5Auth, as every declaration rendered it
    md5List <- PgBouncer.renderUserlist cfg.bouncer_users
    startBouncer c cfg md5List
    (mcode, _, merr) <- psql c [] "SELECT 1"
    assertBool ("Md5Auth: the query must fail against a SCRAM upstream, got: " <> merr) (mcode /= ExitSuccess)
    waitFor "pgbouncer to log \"wrong password type\"" 15 $ ("wrong password type" `isInfixOf`) <$> bouncerLog c
    stopBouncer c

    -- the fix: ScramAuth
    let scram = cfg{PgBouncer.bouncer_auth = PgBouncer.ScramAuth}
    clearList <- PgBouncer.renderCleartextUserlist scram.bouncer_users
    startBouncer c scram clearList
    (qcode, qout, qerr) <- psql c [("PGREQUIREAUTH", "scram-sha-256")] "SELECT current_database() || '|' || current_user"
    assertEqual ("ScramAuth: a query pooled to Postgres, the client on SCRAM: " <> qerr) (ExitSuccess, "app|router") (qcode, trim qout)
    (rcode, _, _) <- psql c [("PGREQUIREAUTH", "md5")] "SELECT 1"
    assertBool "ScramAuth: a client that insists on md5 is refused" (rcode /= ExitSuccess)
    stopBouncer c

    -- feature 80b35765: the password from a file, read when the userlist is rendered
    passwordFromFile c scram

passwordFromFile :: String -> PgBouncer.BouncerConfig -> Assertion
passwordFromFile c scram = withTempDir $ \dir -> do
    let path = dir </> "router.pw"
    -- verbatim: no trailing newline, as the role's password has none
    Char8.writeFile path (Char8.pack password)
    let fromFile = scram{PgBouncer.bouncer_users = [PgBouncer.AuthUserPasswordFile "router" path]}
    fileList <- PgBouncer.renderCleartextUserlist fromFile.bouncer_users
    startBouncer c fromFile fileList
    (fcode, fout, ferr) <- psql c [("PGREQUIREAUTH", "scram-sha-256")] "SELECT current_database() || '|' || current_user"
    assertEqual ("ScramAuth with a password file: a query pooled to Postgres: " <> ferr) (ExitSuccess, "app|router") (fcode, trim fout)
    stopBouncer c

-- | Writes the ini and the userlist (@0600@ @postgres:postgres@) and starts pgbouncer, logging to a file.
startBouncer :: String -> PgBouncer.BouncerConfig -> Text.Text -> IO ()
startBouncer c bcfg userlist = do
    put c (PgBouncer.configPath bcfg) (Text.unpack (PgBouncer.renderIni bcfg))
    put c (PgBouncer.userlistPath bcfg) (Text.unpack userlist)
    sh_ c ("chown postgres:postgres " <> PgBouncer.userlistPath bcfg <> " && chmod 0600 " <> PgBouncer.userlistPath bcfg <> " && rm -f /tmp/pgbouncer.log")
    (code, out, err) <- readProcessWithExitCode "podman" ["exec", "-d", c, "su", "postgres", "-s", "/bin/sh", "-c", "exec pgbouncer " <> PgBouncer.configPath bcfg <> " >/tmp/pgbouncer.log 2>&1"] ""
    unless (code == ExitSuccess) $ assertFailure ("starting pgbouncer: " <> out <> err)
    waitFor "pgbouncer to listen" 30 $ (== ExitSuccess) . fst3 <$> exec c ["pg_isready", "-q", "-h", "127.0.0.1", "-p", "6432"]

stopBouncer :: String -> IO ()
stopBouncer c = do
    void (exec c ["pkill", "-x", "pgbouncer"])
    waitFor "pgbouncer to exit" 15 $ (/= ExitSuccess) . fst3 <$> exec c ["pgrep", "-x", "pgbouncer"]

bouncerLog :: String -> IO String
bouncerLog c = (\(_, o, _) -> o) <$> exec c ["cat", "/tmp/pgbouncer.log"]

-------------------------------------------------------------------------------

imageTag :: String
imageTag = "localhost/salmon-test-pgbouncer-sandbox:1"

-- | 'Test.PgBouncerSandboxSpec''s image, the same bytes, so podman builds it once.
containerfile :: String
containerfile =
    unlines
        [ "FROM docker.io/library/debian:trixie"
        , "RUN apt-get update && DEBIAN_FRONTEND=noninteractive apt-get install -y --no-install-recommends systemd systemd-sysv dbus pgbouncer postgresql postgresql-client bubblewrap procps && apt-get clean && systemctl disable pgbouncer"
        , "CMD [\"/sbin/init\"]"
        ]

withImage :: (String -> IO a) -> IO a
withImage act = withTempDir $ \dir -> do
    writeFile (dir </> "Containerfile") containerfile
    (code, out, err) <- readProcessWithExitCode "podman" ["build", "-q", "-t", imageTag, "-f", dir </> "Containerfile", dir] ""
    unless (code == ExitSuccess) $ assertFailure ("podman build failed:\n" <> out <> err)
    act imageTag

-- | No systemd: a container that sleeps, removed afterwards whatever happens.
withContainer :: String -> (String -> IO a) -> IO a
withContainer img act = do
    t <- getCPUTime
    let name = "salmon-ops-recipes-test-pgbouncer-scram-" <> show t
        start = do
            (code, out, err) <- readProcessWithExitCode "podman" ["run", "-d", "--name", name, img, "sleep", "infinity"] ""
            unless (code == ExitSuccess) $ do
                void (readProcessWithExitCode "podman" ["rm", "-f", "-t", "0", name] "")
                assertFailure ("podman run failed:\n" <> out <> err)
            pure name
        stop c = void (readProcessWithExitCode "podman" ["rm", "-f", "-t", "0", c] "")
    bracket start stop act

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

-- | psql through the bouncer as @router@, on @app@, with extra environment.
psql :: String -> [(String, String)] -> String -> IO (ExitCode, String, String)
psql c env query =
    readProcessWithExitCode
        "podman"
        ( ["exec", "-e", "PGPASSWORD=" <> password, "-e", "PGCONNECT_TIMEOUT=5"]
            <> concat [["-e", k <> "=" <> v] | (k, v) <- env]
            <> [c, "psql", "-h", "127.0.0.1", "-p", "6432", "-U", "router", "-Atc", query, "app"]
        )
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

trim :: String -> String
trim = Text.unpack . Text.strip . Text.pack

fst3 :: (a, b, c) -> a
fst3 (a, _, _) = a
