{-# LANGUAGE NumericUnderscores #-}

{- | Patroni serving traffic end to end, turned up by @salmon-control-plane@
on three qemu guests (feature @27f85646@, Layer 3).

The declaration is a @cp_patroni@ one: three Patroni members (one per guest),
two HAProxy boxes (guests 1 and 2), one PgBouncer (guest 1), one application
instance (guest 1) and one nginx load balancer (guest 2). It goes through the
real binary: @config --file@, then @run up@ from the host, which copies the
binary to every guest and calls it there under @sudo@, exactly as an operator
would. The binary is the container-built one ("SreBox.GuestFixtures"): it has
to run on the host and on the guests.

__The application instance is the client.__ Its program (a shell script
written here, pushed by the deployment like any application binary) reads the
connection string the deployment wrote on its machine and, about six times a
second, opens a connection through PgBouncer, which goes through HAProxy to
whichever member answers @\/primary@, inserts a sequence number, reads it
back and asks @inet_server_addr()@. Each attempt is one line of a log under
@\/run@ on guest 1 ('Attempt'). A write is /acknowledged/ when the insert
committed and the same session read exactly one row back.

__etcd is provisioned by the test, not by salmon__: one member per guest, a
transient unit with its data under @\/dev\/shm@ (the 9p roots cannot hold
bbolt's @mmap@, see "Test.PatroniArchiveVmsSpec"). The control plane takes
etcd as existing. A member whose guest was killed comes back with no data; it
is removed and re-added by hand (@etcdctl member remove@/@add@, then started
with @--initial-cluster-state=existing@). Patroni's etcd is not declared to
salmon. Step (f) deploys a second etcd cluster with salmon's builtin, beside
it, to show its rolling restart (feature @3ab5b375@).

The scenario, with the client writing throughout:

1. turn-up: @config@ then @run up@; one leader and two streaming replicas,
   every replica reporting its timeline (over the local replication line the
   declaration carries; the control plane refuses one without it), and the client's
   acknowledged writes reach the leader;
2. (a) a planned switchover, through
   "Salmon.Builtin.Nodes.Patroni.PreferredLeader" run from the host against
   the members' REST APIs, to a member on guest 2 or 3;
3. (b) the new leader's guest killed (@sysrq b@ with its tap off the bridge
   first, as T1), a new leader elected by Patroni; the guest is then brought
   back, its etcd member re-added, and its Patroni rejoins as a replica;
4. (c) a second @run up@ of the same directive, which must change nothing:
   no unit restarted, no file under @\/etc@, @\/opt\/rundir@ or the upload
   directory written, no Postgres restarted, the leader kept, and no write
   failed meanwhile;
5. (d) the declaration with one more @pg_hba.conf@ line ('probeHbaLine',
   which refuses a role that does not exist), @config@ and @run up@: every
   member's Postgres then refuses that role by the new line, which takes a
   reload of Patroni ("Salmon.Builtin.Nodes.Patroni"'s @configReload@,
   feature @bb2a56c9@), while Postgres's and Patroni's start times, Patroni's
   pid and the leader stay as they were and @pg_conf_load_time()@ moves;
6. (e) a second @run up@ of that directive, which must change nothing, as (c);
   and at (d)'s return every member's @pg_conf_load_time()@ has already
   moved, since the reload node waits for Patroni to apply the reload
   (feature @3ab5b375@);
7. (g) the declaration with Patroni's etcd hosts in the reverse order (only
   the @etcd3@ section of @patroni.yml@ changes), @config@ and @run up@, a
   second if the first stopped at the leader ("replicas first"): Patroni is
   restarted on every member, the replicas before the old leader, which
   Patroni switches over first ("Salmon.Builtin.Nodes.Patroni"'s
   @startSettingsRestart@, the owner's answer on PR 453), the leader moving
   once (its timeline one more); a third @run up@
   restarts nothing;
8. (f) after the verdicts on the above, with the client stopped: a second
   etcd cluster, deployed by salmon ('etcdRolling'), restarted rolling, and
   held by its restart lock.

After each event: the longest time between two acknowledged writes around
it, the attempts that failed, and every acknowledged write after it routed
to the leader of the moment. At the end, every acknowledged write is in the
table exactly once ('ledgerProblems').

Guest 1 (the client, its bouncer and one HAProxy box) is never killed, by
construction: the switchover's target is never @n1@.
-}
module Test.PatroniControlPlaneVmsSpec (
    tests,
    vmTests,

    -- * What the client logs, and what is judged from it
    Attempt (..),
    acknowledged,
    parseAttempt,
    Outage (..),
    outageIn,
    ledgerProblems,
    routingProblems,
    observationChanges,
    writerScript,
) where

import Control.Concurrent (threadDelay)
import Control.Exception (SomeException, onException, try)
import Control.Monad (forM, forM_, unless, void)
import Data.Aeson (Value (..), eitherDecodeStrict, object, (.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Char8 as C8
import qualified Data.ByteString.Lazy as LByteString
import Data.List (sort)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time.Clock (diffUTCTime, getCurrentTime)
import Network.HTTP.Client (defaultManagerSettings, httpLbs, managerResponseTimeout, newManager, parseRequest, responseBody, responseStatus, responseTimeoutMicro)
import Network.HTTP.Types (statusCode)
import Numeric (showHex)
import System.Directory (doesFileExist, getPermissions, setOwnerExecutable, setPermissions)
import System.Environment (getEnvironment, lookupEnv)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (IOMode (ReadMode), hPutStrLn, stderr, withBinaryFile)
import System.IO.Temp (withSystemTempDirectory)
import System.Process (CreateProcess (..), proc, readCreateProcessWithExitCode)
import System.Timeout (timeout)
import Test.QuickCheck (Gen, choose, forAll, listOf1, (===))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))
import Test.Tasty.QuickCheck (testProperty)
import Text.Read (readMaybe)

import qualified Salmon.Actions.UpDown as UpDown
import qualified Salmon.Builtin.Nodes.Patroni.PreferredLeader as PreferredLeader
import qualified SreBox.GuestFixtures as GuestFixtures
import Test.Harness
import Test.PatroniVms

-------------------------------------------------------------------------------
-- Layer 0: the client's log and the verdicts drawn from it

{- | One attempt of the client, on guest 1's clock (milliseconds since the
epoch). 'at_server' is the address @inet_server_addr()@ answered when the
write was acknowledged, 'Nothing' when the attempt failed (whatever the
reason: no connection, a read-only server, a timeout, a missing row).
-}
data Attempt = Attempt
    { at_seq :: Int
    , at_start :: Integer
    , at_end :: Integer
    , at_server :: Maybe Text
    }
    deriving (Eq, Show)

acknowledged :: Attempt -> Bool
acknowledged a = isJust a.at_server

-- | One line of 'writerScript''s log: @SEQ START END ok ADDR@ or @SEQ START END fail RC@.
parseAttempt :: Text -> Maybe Attempt
parseAttempt l = case Text.words l of
    (s : t0 : t1 : "ok" : addr : _) -> Attempt <$> readT s <*> readT t0 <*> readT t1 <*> pure (Just addr)
    (s : t0 : t1 : "fail" : _) -> Attempt <$> readT s <*> readT t0 <*> readT t1 <*> pure Nothing
    _ -> Nothing
  where
    readT :: (Read a) => Text -> Maybe a
    readT = readMaybe . Text.unpack

{- | Write availability around an event, on the client's clock.

'out_gap_ms' is the longest time between two consecutive acknowledgements
among: the last one at or before the window's start, every one inside it,
and the first one after it (the window's end stands in for that one when
there is none yet; its start for the first when there is none before). Under
steady traffic it is the client's own cadence; across an outage it is the
outage plus one cadence. 'out_failed' counts the attempts that started in the
window and were not acknowledged.
-}
data Outage = Outage
    { out_gap_ms :: Integer
    , out_failed :: Int
    , out_acked :: Int
    }
    deriving (Eq, Show)

outageIn :: Integer -> Integer -> [Attempt] -> Outage
outageIn from to as =
    Outage
        { out_gap_ms = if null gaps then 0 else maximum gaps
        , out_failed = length [a | a <- as, not (acknowledged a), a.at_start >= from, a.at_start <= to]
        , out_acked = length inside
        }
  where
    ends = sort [a.at_end | a <- as, acknowledged a]
    before = case [e | e <- ends, e <= from] of
        [] -> [from]
        es -> [last es]
    inside = [e | e <- ends, e > from, e <= to]
    after = case [e | e <- ends, e > to] of
        [] -> [to]
        (e : _) -> [e]
    points = before <> inside <> after
    gaps = zipWith (-) (drop 1 points) points

{- | What the table says against what the client was told: an acknowledged
write that is not there was lost, one there more than once was doubled, and
one there that the client never sent came from nowhere. A write the client
was not told about (an attempt that failed after its insert committed) may be
there once: it is neither lost nor doubled. So may the one after the last
logged attempt: the client is stopped by a signal, and the attempt in flight
then can have committed without ever being logged (seen once on the guests).
-}
ledgerProblems :: [Attempt] -> [(Int, Int)] -> [Text]
ledgerProblems as rows =
    [ "acknowledged write " <> tshow (at_seq a) <> " is not in the table"
    | a <- as
    , acknowledged a
    , Map.notMember a.at_seq stored
    ]
        <> ["write " <> tshow s <> " is in the table " <> tshow n <> " times" | (s, n) <- Map.toList stored, n > 1]
        <> ["write " <> tshow s <> " is in the table but was never sent" | s <- Map.keys stored, s `notElem` sent]
  where
    stored = Map.fromListWith (+) rows
    logged = map at_seq as
    sent = (if null logged then 1 else maximum logged + 1) : logged

-- | Every acknowledged write whose start lies in the window and that was not served by the given address.
routingProblems :: Text -> Integer -> Integer -> [Attempt] -> [Text]
routingProblems leader from to as =
    [ "write " <> tshow a.at_seq <> " was served by " <> srv <> ", not by the leader " <> leader
    | a <- as
    , a.at_start >= from
    , a.at_start <= to
    , Just srv <- [a.at_server]
    , srv /= leader
    ]

-- | The lines of two observations that are not in both, each said once: @-@ before, @+@ after.
observationChanges :: [Text] -> [Text] -> [Text]
observationChanges before after =
    ["- " <> l | l <- before, l `notElem` after] <> ["+ " <> l | l <- after, l `notElem` before]

tshow :: (Show a) => a -> Text
tshow = Text.pack . show

{- | The application instance's program: @ledger-writer LOG --db-uri-file
FILE@ (the deployment hands it the flag and the file). It keeps counting
from the log's length when systemd restarts it, so a sequence number is never
reused. Each attempt is one psql session (so one PgBouncer client) bounded
to five seconds.
-}
writerScript :: String
writerScript =
    unlines
        [ "#!/bin/bash"
        , "# ledger-writer LOG --db-uri-file FILE (Test.PatroniControlPlaneVmsSpec)"
        , "log=$1"
        , "uri_file=$3"
        , "mkdir -p \"$(dirname \"$log\")\""
        , "# Debian's psql is pg_wrapper, which picks a local cluster and refuses one whose data directory"
        , "# Patroni runs (its configuration is Patroni's, not postgresql-common's); the client is plain libpq, so it runs the newest psql binary directly"
        , "psql=$(ls -d /usr/lib/postgresql/*/bin/psql | sort -V | tail -n 1)"
        , "export LC_ALL=C"
        , "seq=$(wc -l < \"$log\" 2>/dev/null || echo 0)"
        , "while :; do"
        , "  seq=$((seq + 1))"
        , "  t0=$(date +%s%3N)"
        , "  out=$(timeout 5 \"$psql\" \"$(cat \"$uri_file\")\" -X -q -t -A -v ON_ERROR_STOP=1 \\"
        , "    -c 'CREATE TABLE IF NOT EXISTS writes (seq bigint NOT NULL, at timestamptz NOT NULL DEFAULT now())' \\"
        , "    -c \"INSERT INTO writes (seq) VALUES ($seq)\" \\"
        , "    -c \"SELECT count(*) FROM writes WHERE seq = $seq\" \\"
        , "    -c 'SELECT inet_server_addr()' 2>/dev/null)"
        , "  rc=$?"
        , "  t1=$(date +%s%3N)"
        , "  set -- $out"
        , "  if [ \"$rc\" -eq 0 ] && [ \"${1:-}\" = 1 ] && [ -n \"${2:-}\" ]; then"
        , "    echo \"$seq $t0 $t1 ok ${2%/*}\" >> \"$log\""
        , "  else"
        , "    echo \"$seq $t0 $t1 fail $rc\" >> \"$log\""
        , "  fi"
        , "  sleep 0.1"
        , "done"
        ]

tests :: TestTree
tests =
    testGroup
        "Patroni control plane end to end: the client's verdicts (Layer 0)"
        [ testCase "a log line, acknowledged or failed" $ do
            parseAttempt "12 1000 1040 ok 10.99.0.13" @?= Just (Attempt 12 1000 1040 (Just "10.99.0.13"))
            parseAttempt "13 1100 6100 fail 124" @?= Just (Attempt 13 1100 6100 Nothing)
            parseAttempt "garbage" @?= Nothing
        , testCase "an outage: the gap spans the failures, from the last ack before to the first after" $ do
            let as = [ok 1 0 10, ok 2 100 110, bad 3 200 5200, bad 4 5300 5400, ok 5 5500 5510, ok 6 5600 5610]
            outageIn 150 5450 as @?= Outage 5400 2 0
        , testCase "no failure: the gap is the cadence" $
            outageIn 50 250 [ok 1 0 10, ok 2 100 110, ok 3 200 210, ok 4 300 310] @?= Outage 100 0 2
        , testCase "nothing acknowledged after the window yet: its end stands in" $
            outageIn 100 1000 [ok 1 0 50, bad 2 200 700] @?= Outage 950 1 0
        , testCase "lost, doubled and never sent; the attempt in flight at the stop may be there once" $ do
            let as = [ok 1 0 1, ok 2 2 3, bad 3 4 5, ok 4 6 7]
            ledgerProblems as [(1, 1), (2, 1), (3, 1), (4, 1)] @?= []
            ledgerProblems as [(1, 1), (2, 1), (3, 1), (4, 1), (5, 1)] @?= []
            ledgerProblems as [(1, 1), (3, 1), (4, 2), (9, 1)]
                @?= [ "acknowledged write 2 is not in the table"
                    , "write 4 is in the table 2 times"
                    , "write 9 is in the table but was never sent"
                    ]
        , testCase "routing: only acknowledged writes in the window count" $
            routingProblems "a" 10 20 [ok' 1 5 "b", ok' 2 10 "a", ok' 3 15 "b", bad 4 16 17, ok' 5 25 "b"]
                @?= ["write 3 was served by b, not by the leader a"]
        , testCase "observations: a changed line is said twice, an unchanged one never" $
            observationChanges ["x 1", "y 2"] ["x 1", "y 3"] @?= ["- y 2", "+ y 3"]
        , testProperty "steady acknowledged traffic: no failure, and the gap is at most the largest spacing" $
            forAll steady $ \spacings ->
                let ends = scanl1 (+) spacings
                    as = [Attempt i (e - 1) e (Just "a") | (i, e) <- zip [1 ..] ends]
                    o = outageIn (head ends) (last ends) as
                 in (out_failed o, out_gap_ms o <= maximum spacings) === (0, True)
        , testProperty "every acknowledged write stored once: no ledger problem" $
            forAll steady $ \spacings ->
                let as = [Attempt i 0 1 (if even s then Just "a" else Nothing) | (i, s) <- zip [1 ..] spacings]
                 in ledgerProblems as [(at_seq a, 1) | a <- as, acknowledged a] === []
        ]
  where
    ok s t0 t1 = Attempt s t0 t1 (Just "10.99.0.13")
    ok' s t0 srv = Attempt s t0 (t0 + 1) (Just srv)
    bad s t0 t1 = Attempt s t0 t1 Nothing
    steady :: Gen [Integer]
    steady = listOf1 (choose (1, 500))

-------------------------------------------------------------------------------
-- Layer 3

vmTests :: TestTree
vmTests =
    testGroup
        "Patroni control plane end to end (Layer 3, three guests)"
        [ testCase "salmon-control-plane turns up etcd-backed Patroni, HAProxy and PgBouncer; writes survive a switchover, a killed leader and a second run up; an hba change is a reload" vmScenario
        ]

-- | Each guest runs a member, etcd, and some of HAProxy, PgBouncer, nginx, the client and a salmon binary at once.
guestMemoryMb :: Int
guestMemoryMb = 1536

etcdDataDir :: FilePath
etcdDataDir = "/dev/shm/salmon-cpe-etcd"

etcdUnit :: String
etcdUnit = "salmon-cpe-etcd"

-- | Where the client logs, on guest 1 (a tmpfs: a reboot of the guest would lose it, and guest 1 is never killed).
attemptsLog :: FilePath
attemptsLog = "/run/ledger-writer/attempts"

appInstanceUnit :: String
appInstanceUnit = "salmon-app-ledger.a0.service"

connstringFile :: FilePath
connstringFile = "/opt/rundir/app-instance/ledger.a0/connstring"

memberNames :: [Text]
memberNames = ["n1", "n2", "n3"]

{- | Skips loudly where the scenario cannot run: the Patroni harness's own
prerequisites, trees that carry what the control plane needs (rebuild them
with this branch's @salmon-patroni-rootfs@), and a container-built
@salmon-control-plane@ (a host build would not load on the guests).
-}
requireControlPlanePrereqs :: (FilePath -> IO ()) -> IO ()
requireControlPlanePrereqs act = requirePatroniVmPrereqs $ do
    missing <- fmap concat . forM patroniRootfs $ \r ->
        fmap concat . forM ["usr/sbin/pgbouncer", "usr/bin/rsync", "usr/sbin/nginx"] $ \f -> do
            there <- doesFileExist (r </> f)
            pure [r </> f | not there]
    bin <- GuestFixtures.lookupGuestBinary "salmon-control-plane"
    case (missing, bin) of
        (m : _, _) -> skip ("no " <> m <> ": rebuild the patroni-N trees with salmon-patroni-rootfs (it now bakes in pgbouncer, rsync and nginx)")
        (_, Nothing) -> skip "no container-built salmon-control-plane: salmon-guest-fixtures config build --static --target salmon-control-plane | salmon-guest-fixtures run up"
        (_, Just b) -> do
            hPutStrLn stderr ("NOTE: salmon-control-plane: the container build at " <> b)
            act b
  where
    skip msg = hPutStrLn stderr ("SKIPPED: " <> msg)

vmScenario :: IO ()
vmScenario = requireControlPlanePrereqs $ \bin ->
    withPatroniVmsSized guestMemoryMb $ \vms -> case vms of
        [vm1, vm2, vm3] -> withSystemTempDirectory "salmon-cpe" $ \dir ->
            scenario bin dir vm1 vm2 vm3 `onException` (note ("the run's directory: " <> dir) >> holdOnFailure dir)
        _ -> assertFailure ("expected three guests, got " <> show (length vms))

note :: String -> IO ()
note = hPutStrLn stderr . ("NOTE: " <>)

scenario :: FilePath -> FilePath -> VmAccess -> VmAccess -> VmAccess -> IO ()
scenario bin dir vm1 vm2 vm3 = do
    let vms = [vm1, vm2, vm3]
        addrs = patroniAddrs
        guestOf n = vms !! idx n
        addrOf n = addrs !! idx n
        idx n = length (takeWhile (/= n) memberNames)
        memberOfAddr a = lookup a (zip addrs memberNames)
    -- 0. the guests as this scenario wants them, then etcd
    forM_ vms normalize
    forM_ [1, 2, 3] $ \i -> startEtcd vms i "new"
    awaitUpTo 60 "etcd answers on all three members" $ do
        (code, _) <- shQuiet vm1 (etcdctl "endpoint health --cluster")
        pure (code == ExitSuccess)
    -- 1. the pre-provisioned secrets
    superPw <- freshPassword
    replPw <- freshPassword
    appPw <- freshPassword
    forM_ vms $ \vm -> do
        void (sh vm "install -d -o postgres -g postgres -m 0750 /etc/patroni && install -d -m 0700 /etc/salmon/pg-apps")
        writeOn vm "/etc/patroni/secrets.yml" (secretsYaml superPw replPw)
        writeOn vm "/etc/salmon/pg-apps/ledger.pgpass" ("*:*:*:ledger:" <> appPw <> "\n")
        void (sh vm "chown postgres:postgres /etc/patroni/secrets.yml && chmod 0600 /etc/patroni/secrets.yml /etc/salmon/pg-apps/ledger.pgpass")
    void (sh vm1 "install -d -m 0700 /etc/salmon/pg-bouncer /run/app-secrets")
    writeOn vm1 "/etc/salmon/pg-bouncer/ledger" appPw
    writeOn vm1 "/run/app-secrets/ledger.pgpass" ("*:*:*:ledger:" <> appPw <> "\n")
    void (sh vm1 "chmod 0600 /etc/salmon/pg-bouncer/ledger /run/app-secrets/ledger.pgpass")
    -- 2. the declaration, the client's program, and ssh as the deployment will use it
    let writer = dir </> "ledger-writer"
        declFile = dir </> "declaration.json"
        directiveFile = dir </> "directive.json"
    writeFile writer writerScript
    getPermissions writer >>= setPermissions writer . setOwnerExecutable True
    LByteString.writeFile declFile (Aeson.encode (declaration addrs writer))
    wrapperDir <- sshWrapper dir (map (.vmIdentityFile) vms)
    (cfgCode, directive, cfgErr) <- runBinary bin dir wrapperDir ["config", "--file", declFile] ""
    unless (cfgCode == ExitSuccess) $ assertFailure ("config failed:\n" <> cfgErr)
    writeFile directiveFile directive
    -- 3. the turn-up
    t0 <- getCurrentTime
    up1 <- runUp' bin dir wrapperDir directive "up-1"
    t1 <- getCurrentTime
    unless up1 $ diagnose vms >>= \d -> assertFailure ("the first run up failed (see " <> dir </> "up-1.log, kept below)\n" <> d)
    note ("turn-up: run up took " <> show (round (realToFrac (diffUTCTime t1 t0) :: Double) :: Int) <> " s")
    leader0 <- awaitHealthyCluster addrs 180
    note ("turn-up: " <> Text.unpack leader0 <> " leads, two replicas streaming")
    awaitReplicaTimelines vms addrs 60
    note "turn-up: the control plane's local replication line is in every pg_hba.conf, and every replica reports its timeline"
    awaitAckedVia vm1 (addrOf leader0) 120
    -- (a) a planned switchover, to a member that is not on guest 1
    let target = if leader0 == "n3" then "n2" else "n3"
    aStart <- guestClock vm1
    switchTrace <- runUpCapturing (PreferredLeader.preferredLeader (PreferredLeader.PreferredLeader "e2e-db" target (addrOf target <> ":8008") Nothing 60))
    let switchFailures = [show r | r <- switchTrace, isFailed r]
        isFailed r = case r of
            UpDown.Failed _ _ -> True
            UpDown.Blocked _ -> True
            _ -> False
    unless (null switchFailures) $ do
        views <- forM addrs $ \a -> httpGet (a <> ":8008") "/cluster"
        d <- diagnose vms
        assertFailure ("the switchover to " <> Text.unpack target <> " failed:\n" <> unlines switchFailures <> "/cluster: " <> show [b | Just (_, b) <- views] <> "\n" <> d)
    leaderA <- awaitHealthyCluster addrs 120
    unless (leaderA == target) $ assertFailure ("after the switchover " <> Text.unpack leaderA <> " leads, not " <> Text.unpack target)
    awaitAckedVia vm1 (addrOf target) 120
    aEnd <- guestClock vm1
    -- (b) the leader's machine killed
    let victim = guestOf target
    bStart <- guestClock vm1
    void (sh victim "echo 1 > /proc/sys/kernel/sysrq; nohup sh -c 'sleep 2; echo b > /proc/sysrq-trigger' >/dev/null 2>&1 &")
    detachFromBridge victim
    leaderB <- awaitLeaderAmong [(n, addrOf n) | n <- memberNames, n /= target] 180
    awaitAckedVia vm1 (addrOf leaderB) 180
    bEnd <- guestClock vm1
    note ("failover: " <> Text.unpack leaderB <> " leads after " <> Text.unpack target <> "'s guest was killed")
    -- the killed guest back: its etcd member re-added by hand, its Patroni rejoining by itself
    reattachToBridge victim
    waitForSsh victim
    rejoinEtcd vms (idx target + 1)
    leaderB' <- awaitHealthyCluster addrs 420
    unless (leaderB' == leaderB) $ assertFailure ("the revived member's return moved the leader to " <> Text.unpack leaderB')
    note ("revival: " <> Text.unpack target <> " is a streaming replica again")
    -- (c) a second run up changes nothing
    threadDelay 15_000_000
    obs0 <- observeAll vms
    cStart <- guestClock vm1
    up2 <- runUp' bin dir wrapperDir directive "up-2"
    cEnd <- guestClock vm1
    unless up2 $ diagnose vms >>= \d -> assertFailure ("the second run up failed (see " <> dir </> "up-2.log)\n" <> d)
    threadDelay 10_000_000
    obs1 <- observeAll vms
    leaderC <- awaitHealthyCluster addrs 60
    -- (d) a changed hba line reaches the running members by a reload, not a restart (feature bb2a56c9)
    let declFile2 = dir </> "declaration-probe.json"
    LByteString.writeFile declFile2 (Aeson.encode (declarationWith [probeHbaLine] addrs writer))
    (cfgCode2, directive2, cfgErr2) <- runBinary bin dir wrapperDir ["config", "--file", declFile2] ""
    unless (cfgCode2 == ExitSuccess) $ assertFailure ("config (with the probe line) failed:\n" <> cfgErr2)
    probesBefore <- forM vms probeAnswer
    forM_ (zip memberNames probesBefore) $ \(n, a) ->
        unless (probeNoEntry `Text.isInfixOf` a) $ assertFailure (Text.unpack n <> ": before the change, the probe was not refused for want of a line: " <> Text.unpack a)
    stateBefore <- forM vms reloadState
    dStart <- guestClock vm1
    up3 <- runUp' bin dir wrapperDir directive2 "up-3"
    unless up3 $ diagnose vms >>= \d -> assertFailure ("the run up with the probe line failed (see " <> dir </> "up-3.log)\n" <> d)
    -- the reload node waits for Patroni to apply the reload (feature 3ab5b375): at run up's return, already done
    stateAtReturn <- forM vms reloadState
    dReturn <- guestClock vm1
    awaitUpTo 60 "every member's Postgres refuses the probe by the new line (pg_hba.conf rewritten and reloaded)" $
        all (probeRejected `Text.isInfixOf`) <$> forM vms probeAnswer
    dEnd <- guestClock vm1
    stateAfter <- forM vms reloadState
    leaderD <- awaitHealthyCluster addrs 60
    up3Log <- Text.lines . Text.pack <$> readFile (dir </> "up-3.log")
    let reloadsRun = length (filter ("patroni-config-reload" `Text.isInfixOf`) up3Log)
        appliedLines = filter ("Patroni applied the reload" `Text.isInfixOf`) up3Log
        reloadedAtReturn = [n | (n, b, r) <- zip3 memberNames stateBefore stateAtReturn, rs_conf_load b /= rs_conf_load r]
    -- (e) a second run up of the changed directive changes nothing
    threadDelay 15_000_000
    obs2 <- observeAll vms
    eStart <- guestClock vm1
    up4 <- runUp' bin dir wrapperDir directive2 "up-4"
    eEnd <- guestClock vm1
    unless up4 $ diagnose vms >>= \d -> assertFailure ("the second run up with the probe line failed (see " <> dir </> "up-4.log)\n" <> d)
    threadDelay 10_000_000
    obs3 <- observeAll vms
    leaderE <- awaitHealthyCluster addrs 60
    -- (g) the etcd3 hosts changed: a rolling Patroni restart, replicas first, the leader after a switchover (feature 3ab5b375, PR 453)
    let declFile3 = dir </> "declaration-hosts.json"
    LByteString.writeFile declFile3 (Aeson.encode (declarationHosts [probeHbaLine] (reverse [a <> ":2379" | a <- addrs]) addrs writer))
    (cfgCode3, directive3, cfgErr3) <- runBinary bin dir wrapperDir ["config", "--file", declFile3] ""
    unless (cfgCode3 == ExitSuccess) $ assertFailure ("config (with the etcd hosts reversed) failed:\n" <> cfgErr3)
    stateG0 <- forM vms reloadState
    -- the leader's timeline: one promotion per leader change, so "moved once" is one more
    timelineG0 <- leaderTimeline (addrOf leaderE)
    gStart <- guestClock vm1
    up5 <- runUp' bin dir wrapperDir directive3 "up-5"
    stateG1 <- forM vms reloadState
    _ <- awaitHealthyCluster addrs 180
    let restartedSince a b = [n | (n, x, y) <- zip3 memberNames a b, rs_patroni x /= rs_patroni y]
    -- a leader called before its replicas holds ("replicas first") and fails; the next pass finishes
    up6 <-
        if length (restartedSince stateG0 stateG1) == length memberNames
            then pure Nothing
            else Just <$> runUp' bin dir wrapperDir directive3 "up-6"
    stateG2 <- forM vms reloadState
    leaderG <- awaitHealthyCluster addrs 180
    timelineG <- leaderTimeline (addrOf leaderG)
    awaitAckedVia vm1 (addrOf leaderG) 120
    gEnd <- guestClock vm1
    threadDelay 10_000_000
    up7 <- runUp' bin dir wrapperDir directive3 "up-7"
    stateG3 <- forM vms reloadState
    leaderG3 <- awaitHealthyCluster addrs 60
    gLogs <- forM (["up-5"] <> ["up-6" | Just _ <- [up6]] <> ["up-7"]) $ \l -> (,) l . Text.lines . Text.pack <$> readFile (dir </> l <> ".log")
    let gSaid =
            [ (l, Text.strip (snd (Text.breakOn "patroni-start-settings-restart" x)))
            | (l, ls) <- gLogs
            , x <- concatMap (Text.splitOn "\\n") ls
            , any (`Text.isInfixOf` x) ["restarting Patroni on this member", "Patroni restarted and the member", "asking Patroni to switch over", "leads; restarting this member", "waiting: replicas first", "restart for the etcd3 settings held"]
            ]
    -- the client stopped, then the verdicts
    void (sh vm1 ("systemctl stop " <> appInstanceUnit))
    attempts <- mapMaybe parseAttempt . Text.lines . Text.pack <$> sh vm1 ("cat " <> attemptsLog)
    rows <- storedRows vm1
    let oa = outageIn aStart aEnd attempts
        ob = outageIn bStart bEnd attempts
        oc = outageIn cStart cEnd attempts
        acked = filter acknowledged attempts
        ambiguous = length [a | a <- attempts, not (acknowledged a), a.at_seq `elem` map fst rows]
        routing =
            routingProblems (addrOf leader0) 0 (aStart - 1) acked
                <> routingProblems (addrOf target) (aEnd + 1) (bStart - 1) acked
                <> routingProblems (addrOf leaderB) (bEnd + 1) (gStart - 1) acked
                <> routingProblems (addrOf leaderG) (gEnd + 1) (10 ^ (15 :: Int)) acked
        changes = observationChanges obs0 obs1
        changesE = observationChanges obs2 obs3
        od = outageIn dStart dEnd attempts
        oe = outageIn eStart eEnd attempts
        og = outageIn gStart gEnd attempts
        restartedG = restartedSince stateG0 stateG2
        postmasterOf st n = maybe "?" rs_postmaster (lookup n (zip memberNames st))
        -- the old leader's Postgres started again after every replica's (ISO timestamps, one time zone)
        leaderLast = and [postmasterOf stateG2 leaderE > postmasterOf stateG2 n | n <- memberNames, n /= leaderE]
        restarted = [n | (n, b, a) <- zip3 memberNames stateBefore stateAfter, rs_postmaster b /= rs_postmaster a || rs_patroni b /= rs_patroni a]
        notReloaded = [n | (n, b, a) <- zip3 memberNames stateBefore stateAfter, rs_conf_load b == rs_conf_load a]
        ledger = ledgerProblems attempts rows
        servers = Map.toList (Map.fromListWith (+) [(maybe "?" id (at_server a >>= memberOfAddr), 1 :: Int) | a <- acked])
    note ("attempts: " <> show (length attempts) <> ", acknowledged " <> show (length acked) <> ", failed " <> show (length attempts - length acked) <> " (of which in the table: " <> show ambiguous <> "); served by " <> show servers)
    note ("(a) switchover " <> Text.unpack leader0 <> " -> " <> Text.unpack target <> ": longest gap between acknowledged writes " <> show (out_gap_ms oa) <> " ms, " <> show (out_failed oa) <> " failed attempts, window " <> show (aEnd - aStart) <> " ms")
    note ("(b) killed " <> Text.unpack target <> "'s guest, " <> Text.unpack leaderB <> " leads: longest gap " <> show (out_gap_ms ob) <> " ms, " <> show (out_failed ob) <> " failed attempts, window " <> show (bEnd - bStart) <> " ms")
    note ("(c) second run up: " <> show (cEnd - cStart) <> " ms, longest gap " <> show (out_gap_ms oc) <> " ms, " <> show (out_failed oc) <> " failed attempts, " <> show (length changes) <> " changed observation lines")
    forM_ (take 40 changes) (note . ("(c) changed: " <>) . Text.unpack)
    forM_ (zip3 memberNames stateBefore stateAfter) $ \(n, b, a) ->
        note ("(d) " <> Text.unpack n <> ": postmaster started " <> Text.unpack (rs_postmaster b) <> " -> " <> Text.unpack (rs_postmaster a) <> "; patroni " <> Text.unpack (rs_patroni b) <> " -> " <> Text.unpack (rs_patroni a) <> "; config loaded " <> Text.unpack (rs_conf_load b) <> " -> " <> Text.unpack (rs_conf_load a))
    note ("(d) probe line added, run up: " <> show (dEnd - dStart) <> " ms until every member refused the probe by it, " <> show (out_failed od) <> " failed attempts, longest gap " <> show (out_gap_ms od) <> " ms, " <> show reloadsRun <> " lines of up-3.log name patroni-config-reload, leader " <> Text.unpack leaderC <> " -> " <> Text.unpack leaderD)
    note ("(d) at run up's return (" <> show (dReturn - dStart) <> " ms after it started), Postgres's configuration was already reloaded on " <> show reloadedAtReturn <> "; up-3.log lines saying \"Patroni applied the reload\": " <> show (length appliedLines))
    forM_ (take 6 appliedLines) (note . ("(d) said: " <>) . Text.unpack . Text.takeWhile (/= '"') . Text.take 400 . snd . Text.breakOn "Patroni applied the reload")
    note ("(e) second run up with the probe line: " <> show (eEnd - eStart) <> " ms, longest gap " <> show (out_gap_ms oe) <> " ms, " <> show (out_failed oe) <> " failed attempts, " <> show (length changesE) <> " changed observation lines")
    forM_ (take 40 changesE) (note . ("(e) changed: " <>) . Text.unpack)
    note ("(g) etcd hosts reversed: up-5 " <> (if up5 then "succeeded" else "failed") <> ", up-6 " <> maybe "not needed" (\o -> if o then "succeeded" else "failed") up6 <> ", up-7 " <> (if up7 then "succeeded" else "failed") <> "; Patroni restarted on " <> show restartedG <> " (after up-5: " <> show (restartedSince stateG0 stateG1) <> "); leader " <> Text.unpack leaderE <> " -> " <> Text.unpack leaderG <> "; " <> show (out_failed og) <> " failed attempts, longest gap " <> show (out_gap_ms og) <> " ms, window " <> show (gEnd - gStart) <> " ms")
    forM_ (zip3 memberNames stateG0 stateG2) $ \(n, b, a) ->
        note ("(g) " <> Text.unpack n <> ": postmaster started " <> Text.unpack (rs_postmaster b) <> " -> " <> Text.unpack (rs_postmaster a) <> "; patroni " <> Text.unpack (rs_patroni b) <> " -> " <> Text.unpack (rs_patroni a))
    note ("(g) the leader's timeline " <> show timelineG0 <> " -> " <> show timelineG <> " (one more per leader change)")
    forM_ (take 30 gSaid) $ \(l, x) -> note ("(g) " <> l <> " said: " <> Text.unpack (Text.take 300 x))
    forM_ (take 20 (ledger <> routing)) (note . Text.unpack)
    assertBool "the second run up moved the leader" (leaderC == leaderB)
    assertBool ("acknowledged writes lost, doubled or invented:\n" <> Text.unpack (Text.unlines ledger)) (null ledger)
    assertBool ("writes served by a member that was not leading:\n" <> Text.unpack (Text.unlines (take 20 routing))) (null routing)
    assertBool "the second run up changed something (see the NOTE lines)" (null changes)
    assertBool "a write failed during the second run up" (out_failed oc == 0)
    assertBool ("the hba change restarted Postgres or Patroni on " <> show restarted) (null restarted)
    assertBool ("the hba change did not reload Postgres's configuration on " <> show notReloaded) (null notReloaded)
    assertBool ("run up returned before the reload was applied on " <> show [n | n <- memberNames, n `notElem` reloadedAtReturn]) (length reloadedAtReturn == length memberNames)
    assertBool "the hba change moved the leader" (leaderD == leaderC && leaderE == leaderC)
    assertBool "the second run up with the probe line changed something (see the NOTE lines)" (null changesE)
    assertBool "a write failed during the second run up with the probe line" (out_failed oe == 0)
    assertBool "the switchover kept writes out for more than 30 s" (out_gap_ms oa <= 30_000)
    assertBool "the failover kept writes out for more than 90 s" (out_gap_ms ob <= 90_000)
    assertBool "no write was acknowledged at all" (length acked > 100)
    assertBool ("(g) the etcd hosts change restarted Patroni on " <> show restartedG <> ", not on every member") (length restartedG == length memberNames)
    assertBool "(g) the second pass (or the first) did not finish" (up5 || up6 == Just True)
    assertBool "(g) the leader did not move by the switchover" (leaderG /= leaderE)
    assertBool ("(g) the leader did not move exactly once: timeline " <> show timelineG0 <> " -> " <> show timelineG) (isJust timelineG0 && timelineG == fmap (+ 1) timelineG0)
    assertBool "(g) the old leader's Postgres did not start again after every replica's: not replicas first" leaderLast
    assertBool "(g) the third run up failed" up7
    assertBool ("(g) the third run up restarted Patroni on " <> show (restartedSince stateG2 stateG3)) (null (restartedSince stateG2 stateG3))
    assertBool "(g) the third run up moved the leader" (leaderG3 == leaderG)
    assertBool "(g) the rolling restart kept writes out for more than 30 s" (out_gap_ms og <= 30_000)
    -- (f) etcd deployed by salmon's builtin, restarted rolling (feature 3ab5b375)
    etcdRolling bin vms

-------------------------------------------------------------------------------
-- The declaration

declaration :: [Text] -> FilePath -> Value
declaration = declarationWith []

-- | 'declaration' with more @pg_hba.conf@ lines after the declared ones.
declarationWith :: [Text] -> [Text] -> FilePath -> Value
declarationWith extraHba addrs = declarationHosts extraHba [a <> ":2379" | a <- addrs] addrs

-- | 'declarationWith' with Patroni's etcd hosts given.
declarationHosts :: [Text] -> [Text] -> [Text] -> FilePath -> Value
declarationHosts extraHba etcdHosts addrs writer =
    object
        [ "cp_name" .= ("e2e" :: Text)
        , "cp_patroni"
            .= object
                [ "cluster_scope" .= ("e2e-db" :: Text)
                , "cluster_etcd_hosts" .= etcdHosts
                , "cluster_pg_version" .= ("17" :: Text)
                , "cluster_secrets_file" .= ("/etc/patroni/secrets.yml" :: Text)
                , "cluster_pg_hba"
                    .= ( [ "local all postgres peer" :: Text
                         , "host replication replicator " <> bridgeNet <> " scram-sha-256"
                         , "host all postgres " <> bridgeNet <> " scram-sha-256"
                         , -- Patroni's own replication connection from 127.0.0.1: the control
                           -- plane refuses a declaration without it ('awaitReplicaTimelines'
                           -- proves it reaches every member)
                           "host replication all 127.0.0.1/32 scram-sha-256"
                         ]
                            <> extraHba
                       )
                , "cluster_members" .= [object ["cm_name" .= n, "cm_ssh_user" .= ("root" :: Text), "cm_ssh_host" .= a] | (n, a) <- zip memberNames addrs]
                ]
        , "cp_haproxy_boxes"
            .= [object ["hb_name" .= ("haproxy-" <> tshow i), "hb_ssh_user" .= ("root" :: Text), "hb_ssh_host" .= a] | (i, a) <- zip [1 :: Int, 2] addrs]
        , "cp_bouncers"
            .= [object ["pb_name" .= ("bouncer-1" :: Text), "pb_ssh_user" .= ("root" :: Text), "pb_ssh_host" .= addr1, "pb_server_login_retry" .= (1 :: Int)]]
        , "cp_hba_method" .= ("scram-sha-256" :: Text)
        , "cp_member_passfile_dir" .= ("/etc/salmon/pg-apps" :: Text)
        , "cp_app_passfile_dir" .= ("/run/app-secrets" :: Text)
        , "cp_bouncer_password_dir" .= ("/etc/salmon/pg-bouncer" :: Text)
        , "cp_apps"
            .= [ object
                    [ "app_name" .= ("ledger" :: Text)
                    , "app_binary" .= writer
                    , "app_args" .= [Text.pack attemptsLog]
                    , "app_connstring_flag" .= ("--db-uri-file" :: Text)
                    , "app_http_port" .= (8080 :: Int)
                    , "app_server_name" .= ("ledger.test" :: Text)
                    , "app_instances" .= [object ["inst_label" .= ("a0" :: Text), "inst_ssh_user" .= ("root" :: Text), "inst_ssh_host" .= addr1, "inst_bouncer" .= ("bouncer-1" :: Text)]]
                    ]
               ]
        , "cp_lb"
            .= object
                [ "lb_boxes" .= [object ["box_label" .= ("lb1" :: Text), "box_address" .= addr2, "box_ssh_user" .= ("root" :: Text), "box_ssh_host" .= addr2]]
                , "lb_listen_port" .= (80 :: Int)
                , "lb_sites_dir" .= ("/etc/nginx/conf.d" :: Text)
                ]
        ]
  where
    addr1 = addrs !! 0
    addr2 = addrs !! 1
    bridgeNet = Text.intercalate "." (take 3 (Text.splitOn "." addr1) <> ["0"]) <> "/24"

secretsYaml :: String -> String -> String
secretsYaml superPw replPw =
    unlines
        [ "postgresql:"
        , "  authentication:"
        , "    superuser:"
        , "      username: postgres"
        , "      password: " <> superPw
        , "    replication:"
        , "      username: replicator"
        , "      password: " <> replPw
        ]

-- | Sixteen random bytes as hex: no quoting needed in YAML, a passfile or a connection string.
freshPassword :: IO String
freshPassword = do
    bytes <- withBinaryFile "/dev/urandom" ReadMode (`ByteString.hGet` 16)
    pure (concatMap (\b -> let h = showHex b "" in if length h == 1 then '0' : h else h) (ByteString.unpack bytes))

-------------------------------------------------------------------------------
-- Running the binary

{- | A directory holding an @ssh@ that is the system's with the harness's
options: the guests' per-boot keys and no known-hosts file. The deployment's
self-calls use ambient ssh options ('Ssh.noClientOpts'), as an operator's
@~\/.ssh\/config@ would supply them; rsync finds @ssh@ on @PATH@ too.
-}
sshWrapper :: FilePath -> [FilePath] -> IO FilePath
sshWrapper dir keys = do
    let wdir = dir </> "ssh-wrapper"
        path = wdir </> "ssh"
    void (readCreateProcessWithExitCode (proc "mkdir" ["-p", wdir]) "")
    sshPath <- findSsh
    writeFile path . unlines $
        [ "#!/bin/sh"
        , unwords $
            ["exec", sshPath, "-o BatchMode=yes -o StrictHostKeyChecking=no -o UserKnownHostsFile=/dev/null -o IdentitiesOnly=yes -o ConnectTimeout=5 -o LogLevel=ERROR"]
                <> concat [["-i", k] | k <- keys]
                <> ["\"$@\""]
        ]
    getPermissions path >>= setPermissions path . setOwnerExecutable True
    pure wdir
  where
    findSsh = do
        (code, out, _) <- readCreateProcessWithExitCode (proc "sh" ["-c", "command -v ssh"]) ""
        pure (if code == ExitSuccess then takeWhile (/= '\n') out else "/usr/bin/ssh")

runBinary :: FilePath -> FilePath -> FilePath -> [String] -> String -> IO (ExitCode, String, String)
runBinary bin dir wrapperDir args input = do
    env <- getEnvironment
    let path = wrapperDir <> maybe "" (":" <>) (lookup "PATH" env)
        env' = ("PATH", path) : filter ((/= "PATH") . fst) env
    readCreateProcessWithExitCode (proc bin args){cwd = Just dir, env = Just env'} input

-- | @run up@ of the directive, its output kept in @dir/NAME.log@; the tail goes to stderr on failure.
runUp' :: FilePath -> FilePath -> FilePath -> String -> String -> IO Bool
runUp' bin dir wrapperDir directive name = do
    (code, out, err) <- runBinary bin dir wrapperDir ["run", "up"] directive
    writeFile (dir </> name <> ".log") (out <> "\n--- stderr ---\n" <> err)
    unless (code == ExitSuccess) $
        hPutStrLn stderr ("run up (" <> name <> ") exited " <> show code <> "; its last lines:\n" <> unlines (lastN 80 (lines (out <> err))))
    pure (code == ExitSuccess)
  where
    lastN n xs = drop (length xs - n) xs

-------------------------------------------------------------------------------
-- On the guests

-- | ssh bounded, so that a killed guest reads as not answering within seconds.
sshB :: VmAccess -> String -> IO (ExitCode, String, String)
sshB vm script = sshToVm vm ["-o", "ConnectTimeout=3", "-o", "ServerAliveInterval=2", "-o", "ServerAliveCountMax=3", "bash", "-c", quoteForRemoteShell script]

sh :: VmAccess -> String -> IO String
sh vm script = do
    (code, out, err) <- sshB vm script
    unless (code == ExitSuccess) $ assertFailure (script <> " failed:\n" <> out <> "\n" <> err)
    pure out

shQuiet :: VmAccess -> String -> IO (ExitCode, String)
shQuiet vm script = (\(c, o, _) -> (c, o)) <$> sshB vm script

writeOn :: VmAccess -> FilePath -> String -> IO ()
writeOn vm path contents =
    withSystemTempDirectory "salmon-cpe-file" $ \d -> do
        let local = d </> "f"
        writeFile local contents
        scpToVm vm local path

guestClock :: VmAccess -> IO Integer
guestClock vm = do
    out <- sh vm "date +%s%3N"
    maybe (assertFailure ("not a clock: " <> out) >> pure 0) pure (readMaybe (takeWhile (/= '\n') out))

{- | What a previous run of this scenario (or another Patroni scenario) left on
a guest, removed: the units the deployment wrote and their files, the
upload directory, the secrets, the application instance and its log, etcd.
'resetGuest' has already stopped Patroni, HAProxy and Postgres and removed
their data.
-}
normalize :: VmAccess -> IO ()
normalize vm =
    void . sh vm . unwords $
        [ "systemctl stop " <> appInstanceUnit <> " pgbouncer nginx haproxy patroni " <> etcdUnit <> " 2>/dev/null;"
        , rollingCleanup
        , "systemctl disable " <> appInstanceUnit <> " pgbouncer patroni haproxy 2>/dev/null;"
        , "systemctl reset-failed 2>/dev/null;"
        , "rm -f /etc/systemd/system/patroni.service /etc/systemd/system/pgbouncer.service /etc/systemd/system/haproxy.service /etc/systemd/system/salmon-app-*.service;"
        , "rm -rf /etc/patroni /etc/salmon /opt/rundir/app-instance /root/tmp /run/ledger-writer /run/app-secrets " <> etcdDataDir <> ";"
        , "rm -f /etc/postgresql-common/createcluster.d/salmon-patroni.conf /etc/nginx/conf.d/*;"
        , -- not the haproxy.cfg an earlier run wrote: with it there, a unit file written before haproxy.cfg
          -- has the right digest by luck, and (c) cannot see that (feature d4c22539)
          "if [ -d /etc/haproxy ]; then echo '# not written by salmon' > /etc/haproxy/haproxy.cfg; fi;"
        , "systemctl daemon-reload;"
        , "systemctl stop pgbouncer 2>/dev/null; true"
        ]

etcdctl :: String -> String
etcdctl args = "ETCDCTL_API=3 etcdctl --endpoints=http://127.0.0.1:2379 --command-timeout=5s " <> args

etcdCluster :: [(Int, Text)] -> String
etcdCluster members = Text.unpack (Text.intercalate "," ["e" <> tshow i <> "=http://" <> a <> ":2380" | (i, a) <- members])

-- | etcd member @eI@ on guest I, a transient unit, a fresh data directory; @state@ is @new@ or @existing@.
startEtcd :: [VmAccess] -> Int -> String -> IO ()
startEtcd vms i state =
    void . sh (vms !! (i - 1)) . unwords $
        [ "rm -rf " <> etcdDataDir <> " && install -d -o etcd -g etcd -m 0700 " <> etcdDataDir <> " &&"
        , "systemd-run --collect --unit=" <> etcdUnit <> " -p User=etcd /usr/bin/etcd --name=e" <> show i
        , "--data-dir=" <> etcdDataDir
        , "--listen-peer-urls=http://" <> x <> ":2380 --initial-advertise-peer-urls=http://" <> x <> ":2380"
        , "--listen-client-urls=http://0.0.0.0:2379 --advertise-client-urls=http://" <> x <> ":2379"
        , "--initial-cluster=" <> etcdCluster (zip [1 ..] patroniAddrs) <> " --initial-cluster-state=" <> state <> " --initial-cluster-token=salmon-cpe"
        ]
  where
    x = Text.unpack (patroniAddrs !! (i - 1))

{- | etcd member @eI@ came back with no data (its guest was reset): removed and
re-added from guest 1, then started to join the existing cluster.
-}
rejoinEtcd :: [VmAccess] -> Int -> IO ()
rejoinEtcd vms i = do
    let x = Text.unpack (patroniAddrs !! (i - 1))
        vm1 = head vms
    out <- sh vm1 (etcdctl "member list")
    let ids = [takeWhile (/= ',') l | l <- lines out, Text.pack (", e" <> show i <> ",") `Text.isInfixOf` Text.pack l]
    forM_ ids $ \mid -> void (sh vm1 (etcdctl ("member remove " <> mid)))
    void (sh vm1 (etcdctl ("member add e" <> show i <> " --peer-urls=http://" <> x <> ":2380")))
    startEtcd vms i "existing"
    awaitUpTo 60 "etcd's revived member answers" $ do
        (code, _) <- shQuiet (vms !! (i - 1)) (etcdctl "endpoint health")
        pure (code == ExitSuccess)

-------------------------------------------------------------------------------
-- (f) etcd restarted rolling (feature 3ab5b375)

{- | Step (f): a second etcd cluster, three members (@r1@..@r3@, one per
guest, client port 2479, peer 2480, TLS), deployed by the
@salmon-control-plane@ binary itself through its etcd target
(@PatroniEtcdTarget@, the directive a @cp_etcd@ self-call carries), run on
each guest in the chain's order as the commander would. Patroni keeps the
test's own etcd (2379): this cluster serves nobody but the probe.

Three guests cannot hold a fourth member, so the change that rewrites every
member's @etcd.yml@ is the cluster token rather than a newcomer's
@initial-cluster@ entry: the same mechanism (a watched file changed, the unit
restarted), since etcd ignores both once bootstrapped.

1. seed: r1, r2, r3; then a rerun restarts nothing;
2. rolling: a writer puts a key every 0.3 s through all three endpoints;
   a new token, run on r1, r2, r3 in turn; each member restarted once, and
   healthy at the moment its run returns;
3. held: r3's etcd stopped; another token on r1 is refused by the quorum
   gate (r2 alone is no quorum of three without r1) and r1 is not
   restarted, while the writer keeps writing through r1 and r2;
4. recovered: r3 started again; r1, r2, r3 run with that token and restart
   in turn;
5. locked (the owner's answer on PR 453): @etcdctl lock@ on the restart
   lock's name held on guest 2; r1's run with a new token waits for it and
   fails, r1 not restarted; the holder interrupted, r1's run restarts it;
   a holder killed with @-9@, 35 s later (its lease is 30 s) r1's run
   restarts it again.
-}
etcdRolling :: FilePath -> [VmAccess] -> IO ()
etcdRolling bin vms = do
    let vm1 = head vms
        names = ["r1", "r2", "r3"] :: [Text]
        up i token = do
            let vm = vms !! i
            writeOn vm "/root/etcd-r.json" (C8.unpack (LByteString.toStrict (Aeson.encode (rollingDirective (names !! i) token))))
            t0 <- getCurrentTime
            (code, out) <- shQuiet vm "/root/salmon-cp-etcd run up < /root/etcd-r.json > /root/etcd-r-up.log 2>&1; rc=$?; tail -n 60 /root/etcd-r-up.log; exit $rc"
            t1 <- getCurrentTime
            pure (code == ExitSuccess, round (realToFrac (diffUTCTime t1 t0) :: Double) :: Int, out)
        upOk what i token = do
            (ok, secs, out) <- up i token
            unless ok $ assertFailure ("(f) " <> what <> ": run up of " <> Text.unpack (names !! i) <> " failed:\n" <> out)
            healthyNow <- memberHealthy (vms !! i) i
            pure (secs, healthyNow, out)
        starts = forM vms $ \vm -> Text.strip . Text.pack <$> sh vm "systemctl show -p ExecMainStartTimestampMonotonic --value etcd.service"
        saidIn out = [Text.strip l | l <- Text.lines (Text.pack out), any (`Text.isInfixOf` l) ["restarting this running member", "healthy again after its restart", "holding the restart", "restart of a running member held", "starting it costs no quorum", "holding the lock"]]
    -- certificates for the three addresses, made on guest 1, copied to the others
    void (sh vm1 rollingCertScript)
    forM_ ["ca.crt", "node.crt", "node.key"] $ \f -> do
        contents <- sh vm1 ("cat " <> rollingTlsDir </> f)
        forM_ (drop 1 vms) $ \vm -> do
            void (sh vm ("install -d -m 0755 " <> rollingTlsDir))
            writeOn vm (rollingTlsDir </> f) contents
    forM_ (drop 1 vms) $ \vm -> void (sh vm ("chmod 0644 " <> rollingTlsDir <> "/*.crt; chmod 0600 " <> rollingTlsDir <> "/node.key"))
    forM_ vms $ \vm -> scpToVm vm bin "/root/salmon-cp-etcd" >> void (sh vm "chmod 0755 /root/salmon-cp-etcd")
    -- 1. seed, then a rerun
    seeded <- forM [0, 1, 2] $ \i -> (\(s, _, _) -> s) <$> upOk "seed" i "salmon-cpe-r1"
    awaitUpTo 120 "the salmon-deployed etcd answers healthy on all three members" (and <$> forM [0, 1, 2] (\i -> memberHealthy (vms !! i) i))
    ids <- forM [0, 1, 2] $ \i -> clusterIdOf (vms !! i) i
    note ("(f) seeded r1, r2, r3 in " <> show seeded <> " s; cluster ids " <> show ids)
    s0 <- starts
    rerun <- forM [0, 1, 2] $ \i -> (\(s, _, _) -> s) <$> upOk "rerun" i "salmon-cpe-r1"
    s1 <- starts
    note ("(f) rerun in " <> show rerun <> " s; restarted: " <> show [n | (n, a, b) <- zip3 names s0 s1, a /= b])
    -- 2. rolling, under writes
    void (sh vm1 rollingWriterStart)
    threadDelay 3_000_000
    rolled <- forM [0, 1, 2] $ \i -> do
        before <- starts
        (secs, healthyNow, out) <- upOk "rolling" i "salmon-cpe-r2"
        after <- starts
        let restartedNow = [n | (n, a, b) <- zip3 names before after, a /= b]
        note ("(f) rolling: " <> Text.unpack (names !! i) <> " ran in " <> show secs <> " s, restarted " <> show restartedNow <> ", healthy at return: " <> show healthyNow)
        forM_ (saidIn out) (note . ("(f)   said: " <>) . Text.unpack)
        pure (names !! i, restartedNow, healthyNow)
    threadDelay 3_000_000
    w1 <- rollingWrites vm1
    -- 3. held: r3 down, r1 must not restart
    void (sh (vms !! 2) "systemctl stop etcd.service")
    threadDelay 2_000_000
    beforeHeld <- starts
    (heldOk, heldSecs, heldOut) <- up 0 "salmon-cpe-r3"
    afterHeld <- starts
    let heldSaid = saidIn heldOut
        r1Restarted = take 1 beforeHeld /= take 1 afterHeld
    note ("(f) held: r3 stopped; r1's run " <> (if heldOk then "SUCCEEDED" else "failed") <> " after " <> show heldSecs <> " s; r1 restarted: " <> show r1Restarted)
    forM_ (take 6 heldSaid) (note . ("(f)   said: " <>) . Text.unpack)
    w2 <- rollingWrites vm1
    -- 4. recovered
    void (sh (vms !! 2) "systemctl start etcd.service")
    awaitUpTo 60 "r3 healthy again" (memberHealthy (vms !! 2) 2)
    recovered <- forM [0, 1, 2] $ \i -> do
        before <- starts
        (secs, healthyNow, _) <- upOk "recovered" i "salmon-cpe-r3"
        after <- starts
        pure (names !! i, secs, [n | (n, a, b) <- zip3 names before after, a /= b], healthyNow)
    note ("(f) recovered (member, seconds, restarted, healthy at return): " <> show recovered)
    -- 5. locked (the owner's answer on PR 453): another driver holds the restart lock, r1 waits and is not
    -- restarted; released, r1 restarts; a holder killed with -9 frees it when its lease lapses
    let lockPid = "/run/etcd-r-lock.pid"
        holdLock vm tok =
            Text.pack
                <$> sh
                    vm
                    ( "rm -f " <> lockPid <> " /run/etcd-r-lock.out; nohup env "
                        <> rollingEtcdctl [0, 1, 2] ("lock --ttl=30 salmon/etcd-rolling-restart/" <> tok)
                        <> " > /run/etcd-r-lock.out 2>&1 < /dev/null & echo $! > "
                        <> lockPid
                        <> "; sleep 3; cat /run/etcd-r-lock.out"
                    )
        holder = vms !! 1
    heldBy <- holdLock holder "salmon-cpe-r4"
    beforeLocked <- starts
    (lockedOk, lockedSecs, lockedOut) <- up 0 "salmon-cpe-r4"
    afterLocked <- starts
    let r1RestartedLocked = take 1 beforeLocked /= take 1 afterLocked
        lockedHeld = "held by another driver" `Text.isInfixOf` Text.pack lockedOut
    note ("(f) locked: the lock held on r2's guest (" <> Text.unpack (Text.strip heldBy) <> "); r1's run " <> (if lockedOk then "SUCCEEDED" else "failed") <> " after " <> show lockedSecs <> " s; r1 restarted: " <> show r1RestartedLocked <> "; says held by another driver: " <> show lockedHeld)
    void (sh holder ("kill -INT $(cat " <> lockPid <> "); sleep 1"))
    beforeUnlocked <- starts
    (unlockedSecs, unlockedHealthy, unlockedOut) <- upOk "unlocked" 0 "salmon-cpe-r4"
    afterUnlocked <- starts
    let unlockedRestarted = [n | (n, a, b) <- zip3 names beforeUnlocked afterUnlocked, a /= b]
    note ("(f) released: r1's run took " <> show unlockedSecs <> " s, restarted " <> show unlockedRestarted <> ", healthy at return: " <> show unlockedHealthy)
    forM_ (saidIn unlockedOut) (note . ("(f)   said: " <>) . Text.unpack)
    _ <- holdLock holder "salmon-cpe-r5"
    void (sh holder ("kill -9 $(cat " <> lockPid <> ")"))
    threadDelay 35_000_000
    beforeLapsed <- starts
    (lapsedSecs, lapsedHealthy, _) <- upOk "lease lapsed" 0 "salmon-cpe-r5"
    afterLapsed <- starts
    let lapsedRestarted = [n | (n, a, b) <- zip3 names beforeLapsed afterLapsed, a /= b]
    note ("(f) a holder killed -9, 35 s later: r1's run took " <> show lapsedSecs <> " s, restarted " <> show lapsedRestarted <> ", healthy at return: " <> show lapsedHealthy)
    threadDelay 3_000_000
    void (sh vm1 "touch /run/etcd-r-stop")
    threadDelay 1_000_000
    w3 <- rollingWrites vm1
    let summary (label, ws) =
            let oks = [e | (_, _, e, True) <- ws]
                gaps = zipWith (-) (drop 1 oks) oks
             in note ("(f) writes " <> label <> ": " <> show (length ws) <> " attempts, " <> show (length [() | (_, _, _, False) <- ws]) <> " failed, longest gap between successful writes " <> show (if null gaps then 0 else maximum gaps) <> " ms")
    mapM_ summary [("through the rolling restart", w1), ("through the rolling restart and the held one", w2), ("in all", w3)]
    rollingCleanupAll vms
    -- the verdicts
    assertBool ("(f) the seed did not give one cluster id: " <> show ids) (length (filter (/= "") ids) == 3 && all (== head ids) ids)
    assertBool "(f) the rerun restarted something" (s0 == s1)
    forM_ rolled $ \(n, restartedNow, healthyNow) -> do
        assertBool ("(f) the token change restarted " <> show restartedNow <> " during " <> Text.unpack n <> "'s run, not " <> Text.unpack n <> " alone") (restartedNow == [n])
        assertBool ("(f) " <> Text.unpack n <> "'s run returned before it was healthy") healthyNow
    assertBool "(f) r1's run succeeded with r3 down: the quorum gate did not hold" (not heldOk)
    assertBool "(f) r1 was restarted with r3 down" (not r1Restarted)
    assertBool "(f) the held run does not say why" (any ("held" `Text.isInfixOf`) heldSaid)
    assertBool ("(f) the held run took " <> show heldSecs <> " s for a 30 s deadline") (heldSecs <= 60)
    forM_ recovered $ \(n, _, restartedNow, healthyNow) -> do
        assertBool ("(f) after the recovery, " <> Text.unpack n <> "'s run restarted " <> show restartedNow) (restartedNow == [n])
        assertBool ("(f) after the recovery, " <> Text.unpack n <> " was not healthy at return") healthyNow
    assertBool "(f) the writer wrote nothing" (length [() | (_, _, _, True) <- w3] > 50)
    assertBool ("(f) the lock was not held on r2's guest: " <> Text.unpack heldBy) ("salmon/etcd-rolling-restart/salmon-cpe-r4" `Text.isInfixOf` heldBy)
    assertBool "(f) r1's run succeeded while another driver held the lock" (not lockedOk)
    assertBool "(f) r1 was restarted while another driver held the lock" (not r1RestartedLocked)
    assertBool "(f) the locked run does not say the lock is held elsewhere" lockedHeld
    assertBool ("(f) the locked run took " <> show lockedSecs <> " s for a 30 s wait") (lockedSecs <= 75)
    assertBool ("(f) released, r1's run restarted " <> show unlockedRestarted) (unlockedRestarted == ["r1"] && unlockedHealthy)
    assertBool "(f) released, r1's run does not say it took the lock" (any ("holding the lock" `Text.isInfixOf`) (saidIn unlockedOut))
    assertBool ("(f) after a holder killed -9 and its lease lapsed, r1's run restarted " <> show lapsedRestarted) (lapsedRestarted == ["r1"] && lapsedHealthy)

rollingTlsDir :: FilePath
rollingTlsDir = "/etc/salmon-etcd-r"

rollingDataDir :: FilePath
rollingDataDir = "/dev/shm/salmon-cpe-etcd-r"

-- | The etcd target's directive, as a @cp_etcd@ self-call carries it.
rollingDirective :: Text -> Text -> Value
rollingDirective self token =
    object
        [ "tag" .= ("PatroniEtcdTarget" :: Text)
        , "contents"
            .= object
                [ "eset_scope" .= ("e2e-db" :: Text)
                , "eset_member" .= self
                , "eset_members" .= [object ["ems_name" .= n, "ems_address" .= a, "ems_join" .= False] | (n, a) <- zip ["r1", "r2", "r3" :: Text] patroniAddrs]
                , "eset_client_port" .= (2479 :: Int)
                , "eset_peer_port" .= (2480 :: Int)
                , "eset_cluster_token" .= token
                , "eset_data_dir" .= rollingDataDir
                , "eset_config_file" .= ("/etc/etcd/salmon-etcd.yml" :: Text)
                , "eset_user" .= ("etcd" :: Text)
                , "eset_peer_tls" .= tls
                , "eset_server_tls" .= tls
                , "eset_ready_timeout_seconds" .= (30 :: Int)
                ]
        ]
  where
    tls = object ["tp_ca" .= (rollingTlsDir </> "ca.crt"), "tp_cert" .= (rollingTlsDir </> "node.crt"), "tp_key" .= (rollingTlsDir </> "node.key")]

-- | A throwaway CA (with @keyUsage@, which Python 3.13's strict verification wants) and one certificate for every address.
rollingCertScript :: String
rollingCertScript =
    unwords
        [ "set -e; install -d -m 0755 " <> rollingTlsDir <> "; cd " <> rollingTlsDir <> ";"
        , "openssl req -x509 -newkey ec -pkeyopt ec_paramgen_curve:prime256v1 -nodes -keyout ca.key -out ca.crt -days 2 -subj /CN=salmon-test-etcd-ca"
        , "-addext basicConstraints=critical,CA:TRUE -addext keyUsage=critical,keyCertSign,cRLSign 2>/dev/null;"
        , "openssl req -newkey ec -pkeyopt ec_paramgen_curve:prime256v1 -nodes -keyout node.key -out node.csr -subj /CN=salmon-test-etcd 2>/dev/null;"
        , "printf 'subjectAltName=" <> sans <> "\\nextendedKeyUsage=serverAuth,clientAuth\\nkeyUsage=critical,digitalSignature,keyEncipherment\\nbasicConstraints=CA:FALSE\\n' > ext;"
        , "openssl x509 -req -in node.csr -CA ca.crt -CAkey ca.key -CAcreateserial -out node.crt -days 2 -extfile ext 2>/dev/null;"
        , "chmod 0644 ca.crt node.crt; chmod 0600 node.key ca.key; rm -f node.csr ca.srl ext"
        ]
  where
    sans = Text.unpack (Text.intercalate "," (["IP:" <> a | a <- patroniAddrs] <> ["IP:127.0.0.1"]))

rollingEtcdctl :: [Int] -> String -> String
rollingEtcdctl members args =
    "ETCDCTL_API=3 etcdctl --endpoints=" <> eps <> " --cacert=" <> rollingTlsDir <> "/ca.crt --cert=" <> rollingTlsDir <> "/node.crt --key=" <> rollingTlsDir <> "/node.key --command-timeout=5s " <> args
  where
    eps = Text.unpack (Text.intercalate "," ["https://" <> (patroniAddrs !! i) <> ":2479" | i <- members])

-- | @endpoint health@ of member @i@, asked on its own guest.
memberHealthy :: VmAccess -> Int -> IO Bool
memberHealthy vm i = (\(c, _) -> c == ExitSuccess) <$> shQuiet vm (rollingEtcdctl [i] "endpoint health >/dev/null 2>&1")

-- | The cluster id member @i@ reports (@endpoint status@), as text; empty when unreadable.
clusterIdOf :: VmAccess -> Int -> IO Text
clusterIdOf vm i = do
    (_, out) <- shQuiet vm (rollingEtcdctl [i] "endpoint status -w json")
    pure $ case eitherDecodeStrict (C8.pack out) :: Either String Value of
        Right (Array xs)
            | (Object o : _) <- foldr (:) [] xs
            , Just (Object st) <- KeyMap.lookup "Status" o
            , Just (Object h) <- KeyMap.lookup "header" st
            , Just v <- KeyMap.lookup "cluster_id" h ->
                Text.pack (show v)
        _ -> ""

-- | A put every 0.3 s through all three endpoints, until @/run/etcd-r-stop@ appears: @SEQ START END ok|fail@ per line.
rollingWriterStart :: String
rollingWriterStart =
    "rm -f /run/etcd-r-stop /run/etcd-r-writes; nohup sh -c 'i=0; while [ ! -e /run/etcd-r-stop ]; do i=$((i+1)); s=$(date +%s%3N); if "
        <> rollingEtcdctl [0, 1, 2] "put /rolling/$i x"
        <> " >/dev/null 2>&1; then r=ok; else r=fail; fi; echo \"$i $s $(date +%s%3N) $r\" >> /run/etcd-r-writes; sleep 0.3; done' >/dev/null 2>&1 &"

rollingWrites :: VmAccess -> IO [(Int, Integer, Integer, Bool)]
rollingWrites vm = do
    out <- sh vm "cat /run/etcd-r-writes 2>/dev/null; true"
    pure [(n, a, b, r == "ok") | l <- lines out, [n', a', b', r] <- [words l], Just n <- [readMaybe n'], Just a <- [readMaybe a'], Just b <- [readMaybe b']]

-- | What step (f) leaves on a guest, removed (also run by 'normalize', in case a run stopped half-way).
rollingCleanup :: String
rollingCleanup =
    unwords
        [ "touch /run/etcd-r-stop 2>/dev/null; systemctl disable --now etcd.service 2>/dev/null;"
        , "rm -f /etc/systemd/system/etcd.service /etc/etcd/salmon-etcd.yml /root/salmon-cp-etcd /root/etcd-r.json /root/etcd-r-up.log;"
        , "rm -rf " <> rollingTlsDir <> " " <> rollingDataDir <> "; systemctl daemon-reload;"
        ]

rollingCleanupAll :: [VmAccess] -> IO ()
rollingCleanupAll vms = forM_ vms $ \vm -> void (shQuiet vm rollingCleanup)

-- | Every row of the table, as (sequence number, how many times).
storedRows :: VmAccess -> IO [(Int, Int)]
storedRows vm = do
    out <- sh vm ("$(ls -d /usr/lib/postgresql/*/bin/psql | sort -V | tail -n 1) \"$(cat " <> connstringFile <> ")\" -X -q -t -A -F ' ' -c 'SELECT seq, count(*) FROM writes GROUP BY seq'")
    pure [(s, n) | l <- lines out, [a, b] <- [words l], Just s <- [readMaybe a], Just n <- [readMaybe b]]

{- | What a run up that changes nothing leaves as it found: each unit's main
pid and start time, every file under @\/etc@, the instance's run directory
and the upload directory with its mtime, Postgres's start time, the leader.
-}
observeAll :: [VmAccess] -> IO [Text]
observeAll vms = do
    perGuest <- forM (zip memberNames vms) $ \(n, vm) -> do
        out <-
            sh vm . unwords $
                [ "for u in patroni haproxy pgbouncer nginx " <> appInstanceUnit <> "; do"
                , "echo \"unit $u $(systemctl show -p MainPID -p ExecMainStartTimestampMonotonic --value $u 2>/dev/null | tr '\\n' ' ')\"; done;"
                , "find /etc /opt/rundir /root/tmp -xdev -type f -printf 'file %p %T@\\n' 2>/dev/null | sort;"
                , "echo \"postgres $(runuser -u postgres -- psql -p 5432 -XtAc 'SELECT pg_postmaster_start_time()' 2>&1)\""
                ]
        pure [n <> " " <> Text.pack l | l <- lines out]
    leader <- leaderAmong [(n, a) | (n, a) <- zip memberNames patroniAddrs]
    pure (concat perGuest <> ["leader " <> maybe "none" id leader])

diagnose :: [VmAccess] -> IO String
diagnose vms = fmap concat . forM (zip memberNames vms) $ \(n, vm) -> do
    (_, out, err) <- sshB vm "journalctl -u patroni -u pgbouncer -u haproxy --no-pager -n 30 2>&1; systemctl --failed --no-pager 2>&1; free -m"
    pure ("--- " <> Text.unpack n <> " ---\n" <> out <> err)

{- | The line step (d) adds: refuses one role that does not exist, from
127.0.0.1, so it changes nothing for anyone else, and Postgres's answer to
that role tells whether it has loaded the line ('probeAnswer').
-}
probeHbaLine :: Text
probeHbaLine = "host all reload_probe 127.0.0.1/32 reject"

-- | What Postgres says to the probe role without the line, and with it.
probeNoEntry, probeRejected :: Text
probeNoEntry = "no pg_hba.conf entry for host \"127.0.0.1\", user \"reload_probe\""
probeRejected = "pg_hba.conf rejects connection for host \"127.0.0.1\", user \"reload_probe\""

-- | A connection as the probe role over TCP from 127.0.0.1, never prompting; Postgres's refusal.
probeAnswer :: VmAccess -> IO Text
probeAnswer vm = do
    (_, out) <- shQuiet vm "runuser -u postgres -- psql -w -h 127.0.0.1 -p 5432 -U reload_probe -d postgres -XtAc 'SELECT 1' 2>&1"
    pure (Text.pack out)

-- | What a reload must leave alone (Postgres's and Patroni's starts) and what it must move (Postgres's last configuration load).
data ReloadState = ReloadState
    { rs_postmaster :: Text
    , rs_conf_load :: Text
    , rs_patroni :: Text
    -- ^ patroni.service's main pid and start
    }
    deriving (Eq, Show)

reloadState :: VmAccess -> IO ReloadState
reloadState vm = do
    out <-
        sh vm . unwords $
            [ "echo \"patroni $(systemctl show -p MainPID -p ExecMainStartTimestampMonotonic --value patroni | tr '\\n' ' ')\";"
            , "runuser -u postgres -- psql -p 5432 -XtA -F '|' -c 'SELECT pg_postmaster_start_time(), pg_conf_load_time()'"
            ]
    let ls = map Text.strip (Text.lines (Text.pack out))
        patroni = mconcat [Text.drop 8 l | l <- ls, "patroni " `Text.isPrefixOf` l]
        (postmaster, confLoad) = case [Text.splitOn "|" l | l <- ls, "|" `Text.isInfixOf` l] of
            ([p, c] : _) -> (p, c)
            _ -> ("?", "?")
    pure (ReloadState postmaster confLoad patroni)

-------------------------------------------------------------------------------
-- Patroni's REST API, from the host

httpGet :: Text -> Text -> IO (Maybe (Int, C8.ByteString))
httpGet hostPort path = fmap (maybe Nothing id) . timeout 6_000_000 $ do
    r <- try $ do
        mgr <- newManager defaultManagerSettings{managerResponseTimeout = responseTimeoutMicro 5_000_000}
        req <- parseRequest (Text.unpack ("http://" <> hostPort <> path))
        resp <- httpLbs req mgr
        pure (statusCode (responseStatus resp), LByteString.toStrict (responseBody resp))
    pure (either (\(_ :: SomeException) -> Nothing) Just r)

-- | The @timeline@ in a member's @GET \/patroni@ (Patroni 4.0.7 gives it for a running member).
leaderTimeline :: Text -> IO (Maybe Integer)
leaderTimeline addr = do
    r <- httpGet (addr <> ":8008") "/patroni"
    pure $ case r of
        Just (200, b) | Right (Object o) <- eitherDecodeStrict b, Just (Number t) <- KeyMap.lookup "timeline" o -> Just (round t)
        _ -> Nothing

-- | The one member answering @GET \/leader@ 200 among these, if exactly one does.
leaderAmong :: [(Text, Text)] -> IO (Maybe Text)
leaderAmong members = do
    answers <- forM members $ \(n, a) -> do
        r <- httpGet (a <> ":8008") "/leader"
        pure [n | Just (200, _) <- [r]]
    pure $ case concat answers of
        [n] -> Just n
        _ -> Nothing

awaitLeaderAmong :: [(Text, Text)] -> Int -> IO Text
awaitLeaderAmong members secs = go secs
  where
    go n = do
        l <- leaderAmong members
        case l of
            Just x -> pure x
            Nothing
                | n <= 0 -> assertFailure ("no single leader among " <> show (map fst members) <> " within " <> show secs <> " s") >> pure ""
                | otherwise -> threadDelay 1_000_000 >> go (n - 1)

{- | One leader and every other member a replica that is @streaming@ (or
@running@ on an older Patroni), as @GET \/cluster@ of any member says, and
the leader answering @\/leader@ itself. Returns the leader's name.
-}
awaitHealthyCluster :: [Text] -> Int -> IO Text
awaitHealthyCluster addrs secs = go secs
  where
    go n = do
        views <- forM addrs $ \a -> httpGet (a <> ":8008") "/cluster"
        let healthy = [l | Just (200, b) <- views, Right v <- [eitherDecodeStrict b], Just l <- [healthyLeader v]]
        case healthy of
            (l : _) -> pure l
            []
                | n <= 0 -> do
                    hPutStrLn stderr ("last /cluster answers: " <> show [b | Just (_, b) <- views])
                    assertFailure ("the cluster was not one leader and two streaming replicas within " <> show secs <> " s") >> pure ""
                | otherwise -> threadDelay 2_000_000 >> go (n - 2)
    healthyLeader :: Value -> Maybe Text
    healthyLeader (Object o) | Just (Array ms) <- KeyMap.lookup "members" o = do
        let parsed = [(str "name" m, str "role" m, str "state" m) | Object m <- foldr (:) [] ms]
            leaders = [n | (Just n, Just r, Just s) <- parsed, r == "leader", s == "running"]
            replicas = [n | (Just n, Just r, Just s) <- parsed, r `elem` ["replica", "sync_standby"], s `elem` ["streaming", "running"]]
        case leaders of
            [l] | length replicas == length memberNames - 1 -> Just l
            _ -> Nothing
    healthyLeader _ = Nothing
    str k m = case KeyMap.lookup k m of
        Just (String t) -> Just t
        _ -> Nothing

-- | Waits until the client's newest attempts include three acknowledged writes served by this address.
awaitAckedVia :: VmAccess -> Text -> Int -> IO ()
awaitAckedVia vm1 addr secs = do
    r <- try $ awaitUpTo secs ("acknowledged writes served by " <> Text.unpack addr) $ do
        (code, out) <- shQuiet vm1 ("tail -n 5 " <> attemptsLog)
        let recent = mapMaybe parseAttempt (Text.lines (Text.pack out))
        pure (code == ExitSuccess && length [() | a <- recent, a.at_server == Just addr] >= 3)
    case r of
        Right () -> pure ()
        Left (e :: SomeException) -> do
            -- what the client and its path look like, for whoever reads the failure
            (_, out, err) <-
                sshB vm1 . unwords $
                    [ "tail -n 5 " <> attemptsLog <> ";"
                    , "systemctl status --no-pager " <> appInstanceUnit <> " pgbouncer haproxy 2>&1 | tail -n 40;"
                    , "journalctl --no-pager -n 20 -u pgbouncer 2>&1;"
                    , "u=$(cat " <> connstringFile <> " 2>&1); echo \"connstring file: ${u%%:*}...\";"
                    , "timeout 5 $(ls -d /usr/lib/postgresql/*/bin/psql | sort -V | tail -n 1) \"$u\" -XtAc 'SELECT inet_server_addr()' 2>&1"
                    ]
            hPutStrLn stderr ("--- the client on guest 1 ---\n" <> out <> err)
            ioError (userError (show e))

{- | With @SALMON_TEST_HOLD_ON_FAILURE@ set, a failed scenario keeps its guests
up for that many seconds, or until a file @release@ appears in the run's
directory, before tearing them down, for a person to look.
-}
holdOnFailure :: FilePath -> IO ()
holdOnFailure dir = do
    hold <- lookupEnv "SALMON_TEST_HOLD_ON_FAILURE"
    case hold >>= readMaybe of
        Just (secs :: Int) | secs > 0 -> do
            note ("holding the guests for " <> show secs <> " s, or until " <> (dir </> "release") <> " exists (SALMON_TEST_HOLD_ON_FAILURE)")
            let wait n = do
                    released <- doesFileExist (dir </> "release")
                    unless (released || n <= 0) (threadDelay 1_000_000 >> wait (n - 1))
            wait secs
        _ -> pure ()

{- | The line for Patroni's own replication connection (declared above; the
control plane refuses a declaration without it,
'ControlPlane.Patroni.Gen.coversLocalReplication') is in
every member's @pg_hba.conf@, and @GET \/cluster@ gives every replica a
@timeline@: Patroni gets a replica's timeline over that connection, and
without the line it reports none (and logs an error at each REST call).
-}
awaitReplicaTimelines :: [VmAccess] -> [Text] -> Int -> IO ()
awaitReplicaTimelines vms addrs secs = do
    forM_ (zip memberNames vms) $ \(n, vm) -> do
        (code, _) <- shQuiet vm ("grep -qxF '" <> localReplicationLine <> "' /etc/postgresql/17/main/pg_hba.conf")
        unless (code == ExitSuccess) $
            assertFailure (Text.unpack n <> "'s pg_hba.conf has no line " <> show localReplicationLine)
    awaitUpTo secs "every replica in /cluster reports a timeline" $ do
        views <- forM addrs $ \a -> httpGet (a <> ":8008") "/cluster"
        pure (any timelines [v | Just (200, b) <- views, Right v <- [eitherDecodeStrict b]])
  where
    localReplicationLine :: String
    localReplicationLine = "host replication all 127.0.0.1/32 scram-sha-256"
    timelines :: Value -> Bool
    timelines (Object o)
        | Just (Array ms) <- KeyMap.lookup "members" o =
            let replicas = [m | Object m <- foldr (:) [] ms, KeyMap.lookup "role" m `elem` [Just (String "replica"), Just (String "sync_standby")]]
             in length replicas == length memberNames - 1 && all (\m -> isJust (KeyMap.lookup "timeline" m)) replicas
    timelines _ = False

awaitUpTo :: Int -> String -> IO Bool -> IO ()
awaitUpTo secs what probe = go secs
  where
    go n = do
        ok <- probe
        if ok
            then pure ()
            else
                if n <= 0
                    then assertFailure ("not within " <> show secs <> " s: " <> what)
                    else threadDelay 1_000_000 >> go (n - 1)
