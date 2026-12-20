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

A second case (feature f39c7280), in its own container: 'PgBouncer.AuthQueryAuth'.
The lookup function is "Salmon.Builtin.Nodes.PgBouncer.AuthQuery"'s own SQL,
fed to @psql@ as the @postgres@ OS user (twice: it is idempotent), and its
check's query reads it back as 'Success'. The auth file holds the lookup
role alone (its password from a file on the host), and a client logs in
through the bouncer as @alice@, a role in no auth file, with SCRAM, and runs
a query: pgbouncer read her verifier through the function and logged in
upstream with her own SCRAM keys. A superuser and a role whose password is
stored as md5 are not given out, so neither gets in; @alice@ cannot run the
function herself. Then @auth_dbname@: the function only in @app@, a client
on a second database, @app2@, is looked up in @app@ and gets in. A schema
salmon did not make is refused.

A third case (feature 5d8b7788), in its own container: 'PgBouncer.UpstreamDbInOrder'
('PgBouncer.leaderUpstreamInOrder', the Patroni control plane's bouncers),
through two HAProxy stand-ins: TCP forwarders (perl, in the image already)
on @127.0.0.2:5000@ and @127.0.0.3:5000@ to Postgres, each connecting from
its own address so that @inet_client_addr()@ says which one a query went
through. The installed PgBouncer is at least 'PgBouncer.loadBalanceHostsMinVersion';
queries go through the first; with the first killed (its live connections
with it), the next query goes through the second, and so does the one after
(@load_balance_hosts=disable@ keeps to it). The ini is salmon's
'PgBouncer.renderIni', so @server_login_retry@ is PgBouncer's default (15 s):
the time the first query after the kill took is printed. A fourth case
(feature 6742b2c8) runs the same with @server_login_retry = 1@ and asserts
that first query took under 10 s.
-}
module Test.PgBouncerScramSpec (tests) where

import Control.Concurrent (threadDelay)
import Control.Exception (bracket)
import Control.Monad (unless, void)
import Data.List (find, isInfixOf)
import qualified Data.ByteString.Char8 as Char8
import qualified Data.Text as Text
import Data.Time.Clock (NominalDiffTime, diffUTCTime, getCurrentTime)
import System.CPUTime (getCPUTime)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.Process (readProcessWithExitCode)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertEqual, assertFailure, testCase)

import Salmon.Actions.UpDown (CheckResult (..))
import qualified Salmon.Builtin.Nodes.Haproxy as Haproxy
import qualified Salmon.Builtin.Nodes.PgBouncer as PgBouncer
import qualified Salmon.Builtin.Nodes.PgBouncer.AuthQuery as AuthQuery

import Test.Harness (requireExecutable, withTempDir)

tests :: TestTree
tests =
    testGroup
        "Salmon.Builtin.Nodes.PgBouncer.bouncer_auth against Postgres 17's default scram-sha-256 hba (podman, Layer 2)"
        [ testCase "Md5Auth fails upstream with \"wrong password type\"; ScramAuth pools the query, with SCRAM on both sides, its password inline or in a file" $
            requireExecutable "podman" $
                requireExecutable "openssl" $
                    withImage $ \img -> withContainer img run
        , testCase "UpstreamDbInOrder: with the first of two routers killed, queries go through the second (feature 5d8b7788)" $
            requireExecutable "podman" $
                withImage $ \img -> withContainer img inOrderRun
        , testCase "UpstreamDbInOrder with server_login_retry = 1: the first query after the kill takes under 10 s, not 15 (feature 6742b2c8)" $
            requireExecutable "podman" $
                withImage $ \img -> withContainer img $ \c -> do
                    took <- inOrderRunWith (Just 1) c
                    assertBool ("the first query after the kill took " <> show took) (took < 10)
        , testCase "AuthQueryAuth: a role in no auth file logs in with SCRAM and queries through pgbouncer; superusers and md5 roles are not looked up (feature f39c7280)" $
            requireExecutable "podman" $
                withImage $ \img -> withContainer img authQueryRun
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
        , PgBouncer.bouncer_server_login_retry = Nothing
        , PgBouncer.bouncer_admin_users = []
        , PgBouncer.bouncer_routing_file = Nothing
        , PgBouncer.bouncer_auth = PgBouncer.Md5Auth
        , PgBouncer.bouncer_stats_users = []
        , PgBouncer.bouncer_ignore_startup_parameters = []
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

-------------------------------------------------------------------------------
-- feature 5d8b7788: several routers, tried in order

inOrderRun :: String -> IO ()
inOrderRun = void . inOrderRunWith Nothing

-- | 'inOrderRun' with the bouncer's @server_login_retry@; the time the first query after the kill took.
inOrderRunWith :: Maybe Int -> String -> IO NominalDiffTime
inOrderRunWith retry c = do
    version <- out_ c ["pgbouncer", "--version"]
    case PgBouncer.parsePgBouncerVersion (Text.pack version) of
        Just v -> assertBool ("PgBouncer " <> show v <> " predates load_balance_hosts") (v >= PgBouncer.loadBalanceHostsMinVersion)
        Nothing -> assertFailure ("pgbouncer --version: " <> version)
    sh_ c "pg_ctlcluster $(ls /etc/postgresql) main start"
    waitFor "postgres to accept connections" 60 $ (== ExitSuccess) . fst3 <$> exec c ["pg_isready", "-q", "-h", "127.0.0.1"]
    -- the routers connect from 127.0.0.2 and 127.0.0.3, which the package's hba does not name
    sh_ c "echo 'host all all 127.0.0.0/8 scram-sha-256' >> $(ls /etc/postgresql/*/main/pg_hba.conf) && pg_ctlcluster $(ls /etc/postgresql) main reload"
    (code, out, err) <-
        readProcessWithExitCode
            "podman"
            ["exec", "-i", "-e", "PW=" <> password, c, "su", "postgres", "-s", "/bin/sh", "-c", "psql -v ON_ERROR_STOP=1 -q -v pw=\"$PW\""]
            "CREATE ROLE router LOGIN PASSWORD :'pw';\nCREATE DATABASE app OWNER router;\n"
    unless (code == ExitSuccess) $ assertFailure ("creating the role: " <> out <> err)
    put c "/tmp/router.pl" routerScript
    pidA <- startRouter c "127.0.0.2"
    _ <- startRouter c "127.0.0.3"
    up <- either (assertFailure . Text.unpack) pure (PgBouncer.leaderUpstreamInOrder ["127.0.0.2", "127.0.0.3"] (Haproxy.Listener "leader" "*" 5000 Haproxy.Primary) "app")
    let bcfg = cfg{PgBouncer.bouncer_databases = [PgBouncer.BouncerDatabase "app" up], PgBouncer.bouncer_auth = PgBouncer.ScramAuth, PgBouncer.bouncer_server_login_retry = retry}
    assertBool "the rendered ini" ("app = host=127.0.0.2,127.0.0.3 port=5000 dbname=app load_balance_hosts=disable" `Text.isInfixOf` PgBouncer.renderIni bcfg)
    assertEqual "the server_login_retry line" (fmap (\n -> "server_login_retry = " <> show n) retry) (find ("server_login_retry" `isInfixOf`) (lines (Text.unpack (PgBouncer.renderIni bcfg))))
    list <- PgBouncer.renderCleartextUserlist bcfg.bouncer_users
    startBouncer c bcfg list
    let through = do
            (qcode, qout, qerr) <- psqlWaiting c "SELECT host(inet_client_addr())"
            assertEqual ("a query through the bouncer: " <> qerr) ExitSuccess qcode
            pure (trim qout)
    first <- through
    assertEqual "the first router while it answers" "127.0.0.2" first
    sh_ c ("kill -TERM -" <> pidA)
    t0 <- getCurrentTime
    second <- through
    t1 <- getCurrentTime
    assertEqual "the second router once the first is gone" "127.0.0.3" second
    putStrLn ("  (the first query after the kill took " <> show (diffUTCTime t1 t0) <> ")")
    third <- through
    assertEqual "and it stays there" "127.0.0.3" third
    stopBouncer c
    pure (diffUTCTime t1 t0)

{- | A TCP forwarder standing in for a HAProxy box: listens on @ADDR:5000@,
connects to Postgres from @ADDR@, one forked child per connection, all in
the process group the first one leads (killing the group kills the live
connections too, as a machine that goes down). Writes its pid once it
listens.
-}
startRouter :: String -> String -> IO String
startRouter c addr = do
    let pidfile = "/tmp/router-" <> addr <> ".pid"
    (code, out, err) <- readProcessWithExitCode "podman" ["exec", "-d", c, "perl", "/tmp/router.pl", addr <> ":5000", addr, "127.0.0.1:5432", pidfile] ""
    unless (code == ExitSuccess) $ assertFailure ("starting the router " <> addr <> ": " <> out <> err)
    waitFor ("the router " <> addr <> " to listen") 15 $ (== ExitSuccess) . fst3 <$> exec c ["test", "-s", pidfile]
    trim <$> out_ c ["cat", pidfile]

routerScript :: String
routerScript =
    unlines
        [ "use strict; use IO::Socket::INET; use IO::Select;"
        , "my ($listen, $src, $to, $pidfile) = @ARGV;"
        , "setpgrp(0, 0);"
        , "$SIG{CHLD} = 'IGNORE';"
        , "my $l = IO::Socket::INET->new(LocalAddr => $listen, Listen => 64, ReuseAddr => 1) or die \"listen $listen: $!\";"
        , "open(my $fh, '>', \"$pidfile.tmp\") or die; print $fh \"$$\\n\"; close $fh; rename(\"$pidfile.tmp\", $pidfile) or die;"
        , "while (1) {"
        , "  my $c = $l->accept or next;"
        , "  my $pid = fork;"
        , "  if (!defined $pid) { close $c; next }"
        , "  if ($pid == 0) {"
        , "    close $l;"
        , "    my $u = IO::Socket::INET->new(PeerAddr => $to, LocalAddr => $src) or exit 1;"
        , "    my $s = IO::Select->new($c, $u);"
        , "    while (my @r = $s->can_read) {"
        , "      for my $h (@r) {"
        , "        my $n = sysread($h, my $buf, 65536);"
        , "        exit 0 unless $n;"
        , "        my $o = $h == $c ? $u : $c;"
        , "        my $off = 0;"
        , "        while ($off < $n) { my $w = syswrite($o, $buf, $n - $off, $off); exit 0 unless defined $w; $off += $w }"
        , "      }"
        , "    }"
        , "    exit 0;"
        , "  }"
        , "  close $c;"
        , "}"
        ]

-- | 'psql', with a minute for the bouncer to find a server (its retry is 15 s).
psqlWaiting :: String -> String -> IO (ExitCode, String, String)
psqlWaiting c query =
    readProcessWithExitCode
        "podman"
        ["exec", "-e", "PGPASSWORD=" <> password, "-e", "PGCONNECT_TIMEOUT=60", c, "psql", "-h", "127.0.0.1", "-p", "6432", "-U", "router", "-Atc", query, "app"]
        ""

-------------------------------------------------------------------------------
-- feature f39c7280: auth_query

lookupPassword :: String
lookupPassword = "lookup \"pw\" x"

alicePassword :: String
alicePassword = "alice's own pw"

authQueryRun :: String -> IO ()
authQueryRun c = withTempDir $ \dir -> do
    sh_ c "pg_ctlcluster $(ls /etc/postgresql) main start"
    waitFor "postgres to accept connections" 60 $ (== ExitSuccess) . fst3 <$> exec c ["pg_isready", "-q", "-h", "127.0.0.1"]
    (code, out, err) <-
        readProcessWithExitCode
            "podman"
            ["exec", "-i", "-e", "LPW=" <> lookupPassword, "-e", "APW=" <> alicePassword, c, "su", "postgres", "-s", "/bin/sh", "-c", "psql -X -v ON_ERROR_STOP=1 -q -v lpw=\"$LPW\" -v apw=\"$APW\""]
            ( unlines
                [ "CREATE ROLE pgbouncer_lookup LOGIN PASSWORD :'lpw';"
                , "CREATE ROLE alice LOGIN PASSWORD :'apw';"
                , "CREATE ROLE boss SUPERUSER LOGIN PASSWORD :'apw';"
                , "SET password_encryption = 'md5';"
                , "CREATE ROLE oldie LOGIN PASSWORD :'apw';"
                , "CREATE DATABASE app OWNER alice;"
                , "CREATE DATABASE app2 OWNER alice;"
                ]
            )
    unless (code == ExitSuccess) $ assertFailure ("creating the roles: " <> out <> err)
    let lookupFile = dir </> "lookup.pw"
    Char8.writeFile lookupFile (Char8.pack lookupPassword)
    let aq = PgBouncer.authQuery "pgbouncer_lookup" lookupFile
        aqCfg =
            cfg
                { PgBouncer.bouncer_users = []
                , PgBouncer.bouncer_auth = PgBouncer.AuthQueryAuth aq
                }

    -- the function, salmon's SQL, twice
    batch c "app" (AuthQuery.lookupFunctionSql aq) >>= assertEqual "the lookup function is created" ExitSuccess . fst3
    batch c "app" (AuthQuery.lookupFunctionSql aq) >>= assertEqual "and created again: idempotent" ExitSuccess . fst3
    inspected <- out_ c ["su", "postgres", "-c", "psql -X -tA -F '|' -d app -c " <> shq (Text.unpack (AuthQuery.inspectLookupFunctionSql aq))]
    assertEqual ("the check reads it back: " <> inspected) Success (AuthQuery.interpretLookupFunction "app" aq (Text.pack inspected))
    -- a schema of somebody else's, in app
    batch c "app" "CREATE SCHEMA other;" >>= assertEqual "a hand-made schema" ExitSuccess . fst3
    (ocode, _, oerr) <- batch c "app" (AuthQuery.lookupFunctionSql aq{PgBouncer.auth_query_schema = "other"})
    assertBool ("a schema salmon did not make is refused: " <> show ocode <> " " <> oerr) (ocode /= ExitSuccess && "salmon did not make it" `isInfixOf` oerr)
    -- what the function gives out, asked as postgres: alice's verifier, nothing for a superuser or an md5 role
    given <- out_ c ["su", "postgres", "-c", "psql -X -tA -d app -c " <> shq "SELECT string_agg(u || ':' || (SELECT count(*) FROM pgbouncer.salmon_user_lookup(u)) || ':' || coalesce((SELECT left(passwd, 14) FROM pgbouncer.salmon_user_lookup(u)), '-'), ',' ORDER BY u) FROM unnest(ARRAY['alice', 'boss', 'oldie', 'nobody']) u"]
    assertEqual "the lookups" "alice:1:SCRAM-SHA-256$,boss:0:-,nobody:0:-,oldie:0:-" (trim given)
    -- alice may not read verifiers herself
    (acode, _, _) <- psqlAs c "alice" alicePassword 5432 [] "app" "SELECT * FROM pgbouncer.salmon_user_lookup('alice')"
    assertBool "alice cannot run the lookup function" (acode /= ExitSuccess)

    -- the auth file: the lookup role alone
    userlist <- PgBouncer.renderAuthQueryUserlist aqCfg aq aqCfg.bouncer_users
    assertEqual "the auth file holds the lookup role only" 1 (length (lines (Text.unpack userlist)))
    assertBool "no alice in the auth file" (not ("alice" `isInfixOf` Text.unpack userlist))
    startBouncer c aqCfg userlist
    (qcode, qout, qerr) <- psqlAs c "alice" alicePassword 6432 [("PGREQUIREAUTH", "scram-sha-256")] "app" "SELECT current_database() || '|' || current_user"
    assertEqual ("AuthQueryAuth: alice, in no auth file, pooled to Postgres with SCRAM: " <> qerr) (ExitSuccess, "app|alice") (qcode, trim qout)
    (bcode, _, _) <- psqlAs c "boss" alicePassword 6432 [] "app" "SELECT 1"
    assertBool "a superuser's verifier is not given out" (bcode /= ExitSuccess)
    (mcode, _, _) <- psqlAs c "oldie" alicePassword 6432 [] "app" "SELECT 1"
    assertBool "an md5-stored role is not given out" (mcode /= ExitSuccess)
    (wcode, _, _) <- psqlAs c "alice" "not her password" 6432 [] "app" "SELECT 1"
    assertBool "a wrong password is refused" (wcode /= ExitSuccess)
    stopBouncer c

    -- auth_dbname: the function lives in app only; a client of app2 is looked up there
    let aq2 = aq{PgBouncer.auth_query_dbname = Just "app"}
        twoDbs =
            aqCfg
                { PgBouncer.bouncer_databases =
                    [ PgBouncer.BouncerDatabase "app" (PgBouncer.UpstreamDb "127.0.0.1" 5432 "app")
                    , PgBouncer.BouncerDatabase "app2" (PgBouncer.UpstreamDb "127.0.0.1" 5432 "app2")
                    ]
                , PgBouncer.bouncer_auth = PgBouncer.AuthQueryAuth aq2
                }
    userlist2 <- PgBouncer.renderAuthQueryUserlist twoDbs aq2 twoDbs.bouncer_users
    startBouncer c twoDbs userlist2
    (dcode, dout, derr) <- psqlAs c "alice" alicePassword 6432 [("PGREQUIREAUTH", "scram-sha-256")] "app2" "SELECT current_database() || '|' || current_user"
    assertEqual ("auth_dbname: alice on app2, looked up in app: " <> derr) (ExitSuccess, "app2|alice") (dcode, trim dout)
    stopBouncer c

    -- down: the function goes, the check says so
    batch c "app" (AuthQuery.dropLookupFunctionSql aq) >>= assertEqual "the function is dropped" ExitSuccess . fst3
    gone <- out_ c ["su", "postgres", "-c", "psql -X -tA -F '|' -d app -c " <> shq (Text.unpack (AuthQuery.inspectLookupFunctionSql aq))]
    assertEqual "absent after down" (Failure "function pgbouncer.salmon_user_lookup does not exist in app") (AuthQuery.interpretLookupFunction "app" aq (Text.pack gone))

-- | A SQL batch on stdin, as the @postgres@ OS user, stopping at the first error.
batch :: String -> String -> Text.Text -> IO (ExitCode, String, String)
batch c db sql =
    readProcessWithExitCode
        "podman"
        ["exec", "-i", c, "su", "postgres", "-s", "/bin/sh", "-c", "psql -X -q -v ON_ERROR_STOP=1 -d " <> db]
        (Text.unpack sql)

-- | psql as a user with a password, on a port and database.
psqlAs :: String -> String -> String -> Int -> [(String, String)] -> String -> String -> IO (ExitCode, String, String)
psqlAs c usr pw port env db query =
    readProcessWithExitCode
        "podman"
        ( ["exec", "-e", "PGPASSWORD=" <> pw, "-e", "PGCONNECT_TIMEOUT=5"]
            <> concat [["-e", k <> "=" <> v] | (k, v) <- env]
            <> [c, "psql", "-X", "-h", "127.0.0.1", "-p", show port, "-U", usr, "-Atc", query, db]
        )
        ""

-- | Single-quotes for @sh -c@.
shq :: String -> String
shq t = "'" <> concatMap (\ch -> if ch == '\'' then "'\\''" else [ch]) t <> "'"
