{-# LANGUAGE ScopedTypeVariables #-}

{- | Layer 3: the machine of "SreBox.DatabaseMachine", a whole Debian without
systemd, started by @salmon-init@ in qemu: its network, sshd and Postgres, and
what becomes of the database when the machine is restarted, stopped, held up
in its shutdown, or cut off.

Asked for with @SALMON_TEST_VMS=1@. It needs the directory that @image@ makes,
named by @SALMON_DATABASE_MACHINE@, the private key that may log in, named by
@SALMON_DATABASE_MACHINE_KEY@, and a @psql@ on this machine. @scripts\/remote-build.sh
--init-tests role@ makes all three, by the commands of the guide.

One machine goes through the cases, in their order, on a copy of that disk:
each one starts it from what the last one left.
-}
module Test.DatabaseMachineVmSpec (tests) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (withAsync)
import Control.Exception (IOException, SomeException, finally, onException, throwIO, try)
import Control.Monad (forM_, unless, void, when)
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Char8 as C8
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.List (isInfixOf, isPrefixOf)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.IO as Text
import GHC.Clock (getMonotonicTime)
import System.Directory (copyFile, createDirectoryIfMissing, findExecutable, removePathForcibly)
import System.Environment (getEnvironment, lookupEnv)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (IOMode (WriteMode), hFlush, hGetLine, hPutStrLn, stderr, withFile)
import System.IO.Temp (createTempDirectory, getCanonicalTemporaryDirectory)
import System.Process (CreateProcess (..), StdStream (..), createPipe, getProcessExitCode, interruptProcessGroupOf, proc, readCreateProcessWithExitCode, terminateProcess, waitForProcess, withCreateProcess)
import System.Timeout (timeout)
import Test.Tasty (DependencyType (..), TestTree, sequentialTestGroup, withResource)
import Test.Tasty.HUnit (Assertion, assertBool, assertEqual, assertFailure, testCase)

import Salmon.Builtin.Nodes.Binary (detachedStdin)
import qualified Salmon.Builtin.Nodes.Qemu as Qemu
import SreBox.DatabaseMachine
import Test.Harness (kvmUsable, vmTierOptInSkip, vmTierOptedIn, withSocketDir)
import Test.MinimalImageVmSpec (decode, quietPorts, seconds, until')

tests :: TestTree
tests =
    withResource prepare (either (const (pure ())) (removePathForcibly . m_dir)) $ \got ->
        let case' name act = testCase name (got >>= either (hPutStrLn stderr . ("SKIPPED: database machine: " <>)) act)
         in sequentialTestGroup
                "a machine with a database under salmon-init (Layer 3, qemu)"
                AllFinish
                [ case' "the first start: login with the key, the database from outside, each service as its user" firstStart
                , case' "nobody else logs in" nobodyElse
                , case' "nobody else gets into the database" strangers
                , case' "names are found, and what is taken from the network comes back" network
                , case' "Postgres is killed and comes back with its rows" killed
                , case' "a reboot, with a client writing" (restarts "reboot" (`ctl` "reboot"))
                , case' "ctrl-alt-del, with a client writing" (restarts "cad" (\g -> keys g "sendkey ctrl-alt-delete"))
                , case' "power-off: the machine is gone, its disk is written but not unmounted" powerOff
                , case' "halt: the machine stands still, and has its rows at the next start" halt
                , case' "a shutdown past its deadline: PID 1 ends it, and no row is lost" pastDeadline
                , case' "a hard reset, with a client writing: no row is lost" hardReset
                , case' "a hard reset just after the first start: the same host key and password" resetAtFirst
                , case' "the guide: its commands, as they are written there" guide
                ]

note :: Text -> IO ()
note = hPutStrLn stderr . Text.unpack . ("database machine: " <>)

-------------------------------------------------------------------------------
-- The machine

data Made = Made
    { m_qemu :: FilePath
    , m_dir :: FilePath
    -- ^ of these tests alone: the copy of the disk, and ssh's known hosts
    , m_from :: FilePath
    -- ^ with the disk that no machine ran on
    , m_key :: FilePath
    }

prepare :: IO (Either String Made)
prepare = do
    optedIn <- vmTierOptedIn
    from <- lookupEnv "SALMON_DATABASE_MACHINE"
    key <- lookupEnv "SALMON_DATABASE_MACHINE_KEY"
    qemu <- findExecutable "qemu-system-x86_64"
    psql' <- findExecutable "psql"
    case (from, key, qemu, psql') of
        _ | not optedIn -> pure (Left vmTierOptInSkip)
        (Nothing, _, _, _) -> pure (Left "SALMON_DATABASE_MACHINE is not set to the directory of a machine")
        (_, Nothing, _, _) -> pure (Left "SALMON_DATABASE_MACHINE_KEY is not set to the key that may log in")
        (_, _, Nothing, _) -> pure (Left "no qemu-system-x86_64")
        (_, _, _, Nothing) -> pure (Left "no psql")
        (Just f, Just k, Just q, Just _) -> do
            tmp <- getCanonicalTemporaryDirectory
            dir <- createTempDirectory tmp "salmon-database-machine"
            flip onException (removePathForcibly dir) $ do
                fresh f dir
                pure (Right (Made q dir f k))

-- | A machine that never ran, in a directory of its own.
fresh :: FilePath -> FilePath -> IO ()
fresh from dir = do
    createDirectoryIfMissing True (dir </> "database")
    forM_ ["vmlinuz", "initrd.img", "start.sh"] $ \n -> copyFile (from </> n) (dir </> "database" </> n)
    (code, _, err) <- readCreateProcessWithExitCode (proc "cp" ["--sparse=always", from </> "disk.img", dir </> "database" </> "disk.img"]) ""
    assertEqual err ExitSuccess code

data Guest = Guest
    { g_made :: Made
    , g_ssh :: Int
    , g_postgres :: Int
    , g_console :: IO ByteString.ByteString
    , g_monitor :: FilePath
    , g_exit :: IO (Maybe ExitCode)
    , g_begun :: Double
    }

-- | The machine from its power-on; its power is cut in the end, if it still has any.
withMachine :: Made -> [Text] -> (Guest -> IO a) -> IO a
withMachine m extra act = withSocketDir $ \dir -> do
    [ssh', pg] <- quietPorts 2
    kvm <- kvmUsable
    begun <- getMonotonicTime
    let console = dir </> "console.log"
        monitor = dir </> "monitor"
        start =
            defaultStart
                { start_dir = m.m_dir </> "database"
                , start_ssh_port = ssh'
                , start_postgres_port = pg
                , start_console = "file:" <> Text.pack console
                , start_kernel_args = extra
                }
        args = acceleration kvm <> startArgs start <> ["-monitor", "unix:" <> Text.pack monitor <> ",server=on,wait=off"]
        readConsole = either (\(_ :: IOException) -> "") id <$> try (ByteString.readFile console)
    detachedStdin (proc m.m_qemu (map Text.unpack args)){close_fds = True} $ \cp -> withCreateProcess cp $ \_ _ _ ph -> do
        let g = Guest m ssh' pg readConsole monitor (getProcessExitCode ph) begun
        r <- try (act g)
        (_, postgres, _) <- either (const (ssh g "tail -n 40 /var/log/postgresql/machine-*.log")) (const (pure (ExitSuccess, "", ""))) r
        terminateProcess ph
        _ <- waitForProcess ph
        case r of
            Right a -> pure a
            Left (e :: SomeException) -> do
                text <- readConsole
                note ("the end of Postgres's log:\n" <> Text.pack postgres)
                note ("the end of the console:\n" <> decode (ByteString.takeEnd 12000 text))
                throwIO e

-- | What the host types at qemu's monitor.
keys :: Guest -> Text -> Assertion
keys g what = Qemu.monitorCommand g.g_monitor what >>= assertBool "qemu's monitor"

says :: Guest -> String -> Double -> ByteString.ByteString -> Assertion
says g what limit needle = until' what limit ((needle `ByteString.isInfixOf`) <$> g.g_console)

-------------------------------------------------------------------------------
-- Its two doors

sshWith :: [String] -> Guest -> String -> IO (ExitCode, String, String)
sshWith options g script = do
    r <- timeout 60000000 (readCreateProcessWithExitCode (proc "ssh" args) "")
    maybe (pure (ExitFailure 124, "", "no answer within a minute")) pure r
  where
    args =
        ["-F", "none", "-p", show g.g_ssh, "-o", "ConnectTimeout=5", "-o", "ServerAliveInterval=5", "-o", "IdentitiesOnly=yes"]
            -- the same host key at every start, or ssh refuses
            <> ["-o", "StrictHostKeyChecking=accept-new", "-o", "UserKnownHostsFile=" <> (g.g_made.m_dir </> "known_hosts")]
            <> options
            <> [script]

ssh :: Guest -> String -> IO (ExitCode, String, String)
ssh g = sshWith ["-i", g.g_made.m_key, "-o", "BatchMode=yes", "root@127.0.0.1"] g

sshOk :: Guest -> String -> IO String
sshOk g script = do
    (code, out, err) <- ssh g script
    unless (code == ExitSuccess) $ assertFailure ("in the machine: " <> script <> ": " <> show code <> "\n" <> out <> err)
    pure out

-- | What PID 1 is asked; the connection may not live to hear the answer.
ctl :: Guest -> String -> Assertion
ctl g what = void (ssh g ("salmon-database-machine ctl " <> what))

withPassword :: Maybe String -> IO [(String, String)]
withPassword p = do
    env' <- filter (not . ("PG" `isPrefixOf`) . fst) <$> getEnvironment
    -- and no ~/.pgpass
    pure (env' <> [("PGPASSWORD", x) | Just x <- [p]] <> [("PGPASSFILE", "/dev/null"), ("PGCONNECT_TIMEOUT", "5")])

address :: Guest -> String -> String
address g more = "host=127.0.0.1 port=" <> show g.g_postgres <> " dbname=app " <> more

asOwner :: String
asOwner = "user=app sslmode=require"

psqlAs :: Guest -> String -> Maybe String -> String -> IO (ExitCode, String, String)
psqlAs g who password sql = do
    env' <- withPassword password
    r <- timeout 30000000 (readCreateProcessWithExitCode (proc "psql" ["-XAtq", "-w", "-v", "ON_ERROR_STOP=1", "-c", sql, address g who]){env = Just env'} "")
    maybe (pure (ExitFailure 124, "", "no answer within 30 s")) pure r

{- | Waits for both; the password of the database, and the time each took. The
first look of salmon at Postgres is before it listens, so the database is there
some seconds after it.
-}
ready :: Guest -> IO String
ready g = do
    until' "ssh" 180 $ do
        gone <- g.g_exit
        when (gone /= Nothing) $ assertFailure ("qemu ended: " <> show gone)
        (\(c, _, _) -> c == ExitSuccess) <$> ssh g "true"
    atSsh <- getMonotonicTime
    password <- newIORef ""
    why <- newIORef ""
    flip onException (readIORef why >>= note . ("the last answer of the database: " <>) . Text.pack) . until' "the database" 180 $ do
        (_, p, _) <- ssh g ("cat " <> passwordPath)
        writeIORef password (takeWhile (/= '\n') p)
        (code, out, err) <- psqlAs g asOwner (Just (takeWhile (/= '\n') p)) "select 1"
        writeIORef why err
        unless (code == ExitSuccess) $ threadDelay 200000
        pure (code == ExitSuccess && out == "1\n")
    atDatabase <- getMonotonicTime
    note ("power-on to login " <> seconds (atSsh - g.g_begun) <> ", to the database " <> seconds (atDatabase - g.g_begun))
    readIORef password

query :: Guest -> String -> String -> IO String
query g password sql = do
    (code, out, err) <- psqlAs g asOwner (Just password) sql
    unless (code == ExitSuccess) $ assertFailure (sql <> ": " <> show code <> "\n" <> err)
    pure out

{- | Writes rows 1, 2, 3, ... into a new table, each as its own transaction and
only after the last one was acknowledged, while the action runs. Gives the last
number that was.
-}
writing :: Guest -> String -> String -> (IO Int -> Assertion) -> IO Int
writing g password table act = do
    _ <- query g password ("create table " <> table <> " (n int primary key, said text not null)")
    acked <- newIORef (0 :: Int)
    env' <- withPassword (Just password)
    withCreateProcess (proc "psql" ["-XAtq", "-w", "-v", "ON_ERROR_STOP=1", address g asOwner]){env = Just env', std_in = CreatePipe, std_out = CreatePipe, std_err = CreatePipe, close_fds = True} $ \input out _ ph -> do
        let go i o n = do
                hPutStrLn i ("insert into " <> table <> " values (" <> show n <> ", repeat('x', 500)) returning n;")
                hFlush i
                l <- hGetLine o
                when (l == show n) $ writeIORef acked n >> go i o (n + 1)
            client = case (input, out) of
                (Just i, Just o) -> either (\(_ :: IOException) -> ()) id <$> try (go i o (1 :: Int))
                _ -> pure ()
        withAsync client $ \_ -> flip finally (terminateProcess ph) $ do
            until' "rows are written" 20 ((> 50) <$> readIORef acked)
            act (readIORef acked)
        readIORef acked

-- | Each acknowledged row, and at most the one that was on its way, without a gap.
allThere :: Guest -> String -> String -> Int -> Assertion
allThere g password table acked = do
    out <- query g password ("select count(*), coalesce(min(n), 0), coalesce(max(n), 0), count(*) filter (where length(said) = 500) from " <> table)
    note (Text.pack table <> ": " <> Text.pack (show acked) <> " rows acknowledged; count|min|max|whole now: " <> Text.strip (Text.pack out))
    case map read (words (map (\c -> if c == '|' then ' ' else c) out)) of
        [rows, first, final, whole] -> do
            assertEqual "the first" 1 first
            assertEqual "no gap" rows final
            assertEqual "each whole" rows whole
            assertBool ("of " <> show acked <> " acknowledged rows there are " <> show rows) (rows >= acked && rows <= acked + 1)
        _ -> assertFailure out

boot :: Guest -> IO String
boot g = sshOk g "cat /proc/sys/kernel/random/boot_id"

{- | Whether the last start of Postgres found a cluster that nobody had closed.
Asked of its newest log alone, from that start on: a log is not written to the
disk at once, and a power cut takes its last lines away.
-}
repaired :: Guest -> IO Bool
repaired g = (/= "0\n") <$> sshOk g "tac $(ls -t /var/log/postgresql/machine-*.log | head -n 1) | sed '/starting PostgreSQL/q' | grep -c 'was not properly shut down' || true"

-------------------------------------------------------------------------------

firstStart :: Made -> Assertion
firstStart m = withMachine m [] $ \g -> do
    password <- ready g
    let is what script wanted = sshOk g script >>= assertEqual what wanted
        has what script wanted = sshOk g script >>= \out -> assertBool (what <> ": " <> out) (wanted `isInfixOf` out)
    is "PID 1" "readlink /proc/1/exe" "/usr/sbin/salmon-init\n"
    is "nothing of systemd runs" "cat /proc/[0-9]*/comm | grep -c systemd || true" "0\n"
    is "the name" "cat /proc/sys/kernel/hostname" "database-machine\n"
    has "the address" "ip -4 address show eth0" "inet 10.0.2.15/24"
    has "the route" "ip route" "default via 10.0.2.2 dev eth0"
    is "the name server" "grep nameserver /etc/resolv.conf" "nameserver 10.0.2.3\n"
    let pid = "p=$(head -n 1 /var/lib/postgresql/*/machine/postmaster.pid); "
    is "Postgres is the account postgres" (pid <> "stat -c %U /proc/$p") "postgres\n"
    is "and in no group but its own, and the one of Debian's TLS key" (pid <> "for i in $(grep Groups: /proc/$p/status | cut -f 2); do getent group $i | cut -d : -f 1; done | grep -cvx -e postgres -e ssl-cert || true") "0\n"
    is "its TLS key is its own" ("stat -c '%a %U' /etc/salmon-database-machine/tls/key.pem") "600 postgres\n"
    is "a child of PID 1" (pid <> "grep PPid /proc/$p/status") "PPid:\t1\n"
    is "the accounts that own a server" "ps -o user= -C sshd,postgres | sort -u | xargs" "postgres root\n"
    is "root's home is closed" "stat -c '%a %U' /root" "700 root\n"
    is "nobody has a password" "cut -d : -f 2 /etc/shadow | grep -cv '^[!*]' || true" "0\n"
    encoding <- query g password "show server_encoding"
    assertEqual "the cluster's encoding" "UTF8\n" encoding
    text <- g.g_console
    assertBool "the password is long" (length password == 48)
    assertBool "and not on the console" (not (C8.pack password `ByteString.isInfixOf` text))
    is "nor in a log" ("grep -rlF " <> password <> " /run/salmon-init /var/log /etc | wc -l") "0\n"
    _ <- query g password "create table first_start as select 1 as n"
    ctl g "poweroff"
    until' "qemu ends" 60 ((/= Nothing) <$> g.g_exit)

nobodyElse :: Made -> Assertion
nobodyElse m = withMachine m [] $ \g -> do
    _ <- ready g
    let other = m.m_dir </> "other"
    (made, _, e) <- readCreateProcessWithExitCode (proc "ssh-keygen" ["-q", "-t", "ed25519", "-N", "", "-f", other]) ""
    assertEqual e ExitSuccess made
    let refused what options = do
            (code, _, err) <- sshWith options g "true"
            assertBool (what <> ": " <> show code <> " " <> err) (code == ExitFailure 255 && "Permission denied (publickey)" `isInfixOf` err)
    refused "without a key" ["-o", "PubkeyAuthentication=no", "-o", "PreferredAuthentications=password,keyboard-interactive", "-o", "NumberOfPasswordPrompts=0", "root@127.0.0.1"]
    refused "with another key" ["-i", other, "-o", "BatchMode=yes", "root@127.0.0.1"]
    refused "as another user" ["-i", m.m_key, "-o", "BatchMode=yes", "postgres@127.0.0.1"]

strangers :: Made -> Assertion
strangers m = withMachine m [] $ \g -> do
    password <- ready g
    let no what who p why = do
            (code, _, err) <- psqlAs g who p "select 1"
            assertBool (what <> ": " <> show code <> " " <> err) (code /= ExitSuccess && why `isInfixOf` err)
    no "a wrong password" asOwner (Just (reverse password <> "0")) "password authentication failed"
    no "no password" asOwner Nothing "no password supplied"
    no "without TLS" "user=app sslmode=disable" (Just password) "no pg_hba.conf entry"
    no "the administrator" "user=postgres sslmode=require" (Just password) "no pg_hba.conf entry"
    no "another database" "user=app sslmode=require dbname=postgres" (Just password) "no pg_hba.conf entry"

network :: Made -> Assertion
network m = withMachine m [] $ \g -> do
    password <- ready g
    let finds = (\(c, _, _) -> c == ExitSuccess) <$> ssh g "getent hosts deb.debian.org"
    until' "a name is found" 30 finds
    _ <- sshOk g "mv /etc/resolv.conf /root/resolv.conf"
    until' "the name servers come back" 120 ((== "nameserver 10.0.2.3\n") <$> sshOk g "grep -s nameserver /etc/resolv.conf || true")
    finds >>= assertBool "a name is found again"
    -- the control: without the file there is no answer
    (code, _, _) <- ssh g "unshare --mount sh -c 'mount --bind /dev/null /etc/resolv.conf && getent hosts deb.debian.org'"
    assertBool "without name servers none is" (code /= ExitSuccess)
    begun <- getMonotonicTime
    _ <- sshOk g "(sleep 1; ip address del 10.0.2.15/24 dev eth0) >/dev/null 2>&1 </dev/null &"
    threadDelay 2000000
    until' "the address comes back, and with it the login" 120 ((\(c, out, _) -> c == ExitSuccess && "default via 10.0.2.2" `isInfixOf` out) <$> ssh g "ip route")
    now <- getMonotonicTime
    note ("the address was gone for about " <> seconds (now - begun - 1))
    query g password "select 1" >>= assertEqual "the database, too" "1\n"

killed :: Made -> Assertion
killed m = withMachine m [] $ \g -> do
    password <- ready g
    let postmaster = sshOk g "head -n 1 /var/lib/postgresql/*/machine/postmaster.pid"
    before <- postmaster
    acked <- writing g password "killed" $ \_ -> void (sshOk g ("kill -9 " <> takeWhile (/= '\n') before))
    begun <- getMonotonicTime
    until' "it answers again" 120 ((\(c, _, _) -> c == ExitSuccess) <$> psqlAs g asOwner (Just password) "select 1")
    now <- getMonotonicTime
    note ("Postgres was gone for about " <> seconds (now - begun))
    after <- postmaster
    assertBool "another process" (before /= after)
    allThere g password "killed" acked
    repaired g >>= assertEqual "it was killed, or this shows nothing" True
    (code, _, _) <- ssh g "true"
    assertEqual "sshd was not touched" ExitSuccess code

{- | The machine starts again by itself: the services are asked to end first, so
Postgres closes its cluster, and the next start has nothing to repair.
-}
restarts :: String -> (Guest -> Assertion) -> Made -> Assertion
restarts table how m = withMachine m [] $ \g -> do
    password <- ready g
    was <- boot g
    acked <- writing g password table $ \_ -> how g >> again g was
    now <- ready g
    assertEqual "the same password" password now
    allThere g password table acked
    repaired g >>= assertEqual "Postgres had to repair its cluster" False
  where
    again g was = until' "another start" 120 ((\(c, out, _) -> c == ExitSuccess && out /= was) <$> ssh g "cat /proc/sys/kernel/random/boot_id")

powerOff :: Made -> Assertion
powerOff m = do
    acked <- withMachine m [] $ \g -> do
        password <- ready g
        -- written and not synced: only what PID 1 does at the end can keep it
        acked <- writing g password "power_off" $ \_ -> do
            _ <- sshOk g "echo late > /root/late"
            ctl g "poweroff"
            until' "qemu ends" 60 ((/= Nothing) <$> g.g_exit)
        g.g_exit >>= assertEqual "by itself" (Just ExitSuccess)
        pure acked
    state <- fileSystem m
    note ("the disk after a power-off: " <> Text.unwords state)
    assertBool "synced, not unmounted: its journal is still open" ("needs_recovery" `elem` state)
    withMachine m [] $ \g -> do
        password <- ready g
        allThere g password "power_off" acked
        sshOk g "cat /root/late" >>= assertEqual "the late file" "late\n"
        repaired g >>= assertEqual "Postgres had to repair its cluster" False

-- | The features and the state of the disk's file system, as its first block has them.
fileSystem :: Made -> IO [Text]
fileSystem m = do
    path <- maybe "/usr/sbin" (<> ":/usr/sbin:/sbin") <$> lookupEnv "PATH"
    env' <- filter ((/= "PATH") . fst) <$> getEnvironment
    (code, out, err) <- readCreateProcessWithExitCode (proc "env" ["dumpe2fs", "-h", m.m_dir </> "database" </> "disk.img"]){env = Just (("PATH", path) : env')} ""
    assertEqual err ExitSuccess code
    pure (concat [Text.words (Text.drop 1 (Text.dropWhile (/= ':') l)) | l <- Text.lines (Text.pack out), any (`Text.isPrefixOf` l) ["Filesystem features", "Filesystem state"]])

halt :: Made -> Assertion
halt m = do
    acked <- withMachine m [] $ \g -> do
        password <- ready g
        acked <- writing g password "halted" $ \_ -> do
            ctl g "halt"
            says g "the kernel stands still" 60 "System halted"
        threadDelay 2000000
        g.g_exit >>= assertEqual "qemu still runs" Nothing
        (code, _, _) <- ssh g "true"
        assertBool "and nobody is in" (code /= ExitSuccess)
        pure acked
    withMachine m [] $ \g -> do
        password <- ready g
        allThere g password "halted" acked
        repaired g >>= assertEqual "Postgres had to repair its cluster" False

{- | The supervisor is frozen, so that it tells no service to end, and a
process does not hear SIGTERM. PID 1 then sends SIGTERM to every process: not
only to Postgres, which would wait for its client, but also to the process that
serves this client. So even this is an orderly end for the database.
-}
pastDeadline :: Made -> Assertion
pastDeadline m = withMachine m ["salmon_init.slot.supervisor.shutdown_deadline=5s"] $ \g -> do
    password <- ready g
    was <- boot g
    begun <- newIORef 0
    acked <- writing g password "past_deadline" $ \_ -> do
        _ <- sshOk g "setsid sh -c 'trap \"\" TERM HUP; while :; do sleep 1; done' >/dev/null 2>&1 </dev/null & kill -STOP $(pidof salmon-database-machine)"
        ctl g "reboot"
        getMonotonicTime >>= writeIORef begun
        says g "PID 1 waits no longer" 30 "!!! shutdown deadline"
        says g "it starts again" 60 "sync, then"
        until' "another start" 120 ((\(c, out, _) -> c == ExitSuccess && out /= was) <$> ssh g "cat /proc/sys/kernel/random/boot_id")
    now <- getMonotonicTime
    asked <- readIORef begun
    note ("past the deadline: login again " <> seconds (now - asked) <> " after the reboot was asked for")
    password' <- ready g
    assertEqual "the same password" password password'
    allThere g password "past_deadline" acked
    repaired g >>= assertEqual "Postgres had to repair its cluster" False

hardReset :: Made -> Assertion
hardReset m = withMachine m [] $ \g -> do
    password <- ready g
    was <- boot g
    acked <- writing g password "hard_reset" $ \soFar -> do
        before <- soFar
        until' "more rows" 30 ((> before + 200) <$> soFar)
        keys g "system_reset"
        until' "another start" 120 ((\(c, out, _) -> c == ExitSuccess && out /= was) <$> ssh g "cat /proc/sys/kernel/random/boot_id")
    password' <- ready g
    assertEqual "the same password" password password'
    allThere g password "hard_reset" acked
    repaired g >>= assertEqual "it was a hard one, or this shows nothing" True
    query g password "select n from first_start" >>= assertEqual "the row of the first start" "1\n"

{- | What a first start makes is used the moment it is there, so it must be on
the disk by then.
-}
resetAtFirst :: Made -> Assertion
resetAtFirst old = do
    let m = old{m_dir = old.m_dir </> "first"}
    flip finally (removePathForcibly m.m_dir) $ do
        fresh m.m_from m.m_dir
        withMachine m [] $ \g -> do
            until' "the first login" 180 ((\(c, _, _) -> c == ExitSuccess) <$> ssh g "true")
            until' "Postgres is started" 120 (("salmon-init: postgres: started" `ByteString.isInfixOf`) <$> g.g_console)
            password <- sshOk g ("cat " <> passwordPath)
            was <- boot g
            keys g "system_reset"
            until' "another start" 120 ((\(c, out, _) -> c == ExitSuccess && out /= was) <$> ssh g "cat /proc/sys/kernel/random/boot_id")
            now <- ready g
            assertEqual "the same password" (takeWhile (/= '\n') password) now
            query g now "select count(*) from pg_class where relname = 'first_start'" >>= assertEqual "an empty database" "0\n"

-------------------------------------------------------------------------------

{- | Its blocks of commands but the ones that build and the one that makes the
disk, which @--init-tests role@ runs: the home is a directory of the test, and
ssh is not asked about a host key it does not know.
-}
guide :: Made -> Assertion
guide m = do
    text <- Text.readFile "../resources/database-machine.md"
    let blocks = [fst (Text.breakOn "```" x) | x <- drop 1 (Text.splitOn "```sh\n" text)]
        with' needle = [b | b <- blocks, needle `Text.isInfixOf` b]
    env' <- filter ((/= "HOME") . fst) <$> getEnvironment
    let asked = Text.unlines ["ssh() { command ssh -o StrictHostKeyChecking=no -o UserKnownHostsFile=/dev/null -o LogLevel=ERROR -i " <> Text.pack m.m_key <> " \"$@\"; }"]
        bash script = (proc "bash" ["-euo", "pipefail", "-c", Text.unpack (asked <> script)]){env = Just (env' <> [("HOME", m.m_dir)])}
        done script = do
            (code, out, err) <- readCreateProcessWithExitCode (bash script) ""
            unless (code == ExitSuccess) $ assertFailure ("the guide's " <> Text.unpack script <> ": " <> show code <> "\n" <> out <> err)
            pure out
    case (with' "start.sh", with' "psql", with' "ctl poweroff") of
        ([start], [look], [off]) -> withFile (m.m_dir </> "console") WriteMode $ \h -> do
            assertBool "the start" ("~/database/start.sh" `Text.isInfixOf` start)
            (nothing, _keep) <- createPipe
            withCreateProcess (bash start){std_in = UseHandle nothing, std_out = UseHandle h, std_err = UseHandle h, create_group = True} $ \_ _ _ ph ->
                flip finally (interruptProcessGroupOf ph >> terminateProcess ph >> waitForProcess ph) $ do
                    until' "the guide's login" 180 ((\(c, _, _) -> c == ExitSuccess) <$> readCreateProcessWithExitCode (bash "ssh -o ConnectTimeout=5 -p 2222 root@127.0.0.1 true") "")
                    until' "the guide's database" 120 ((\(c, _, _) -> c == ExitSuccess) <$> readCreateProcessWithExitCode (bash look) "")
                    out <- done look
                    assertBool ("the guide's query: " <> out) ("PostgreSQL" `isInfixOf` out)
                    _ <- done off
                    until' "the script ends" 60 ((/= Nothing) <$> getProcessExitCode ph)
        (a, b, c) -> assertFailure ("the guide has " <> show (map length [a, b, c]) <> " blocks that start, look and stop")
