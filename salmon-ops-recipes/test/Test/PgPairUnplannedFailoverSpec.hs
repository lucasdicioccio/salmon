{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | A client writing through pgbouncer while the primary under it dies, and
the failover the operator declares for it: @specs\/pg-switchover.md@ S3 with
S1's client, plus a second client going through PostgREST in front of the
same bouncer.

S1 ("Test.PgPairDemoSpec") shows a client sees a pause and no error across a
/planned/ switchover. S3 ("Test.PostgresSwitchoverSpec") fails over from a
crashed primary with nobody connected, and drives 'Pair.pairRole' alone.
What neither shows is the whole declaration ('Pair.pairOp': members, bouncer,
role) taking clients across an /unplanned/ one, which is what this does:

1. the pair stands up (A primary, B seeded from it) and two clients start on
   the bouncer's machine, one @psql@ insert at a time through pgbouncer, and
   one HTTP @POST@ at a time through PostgREST, which reaches Postgres
   through the same pgbouncer;
2. __A's machine dies__ (nothing on it answers, not even a shell), and the
   operator declares @primary = B, may_discard = A@: the pass promotes B and
   repoints the bouncer, and both clients recover through the /same/
   pgbouncer process (pooling survives: it is never restarted);
3. A's machine comes back, its cluster stopped (a member's cluster is not
   started at boot: the member made it @manual@ in @start.conf@, which is
   asserted here), so it never serves as a second primary; the next pass
   (same declaration) rewinds it onto B -- not a re-clone (its data
   directory's inodes are unchanged) -- with no client error at all;
4. __B's cluster is killed__ (@SIGKILL@, the machine stays up: S3 as written)
   and the operator declares @primary = A, may_discard = B@: the pass
   promotes A, repoints, and rewinds B in the same pass.

The clients may fail only between a crash and the end of the pass that
answers it (plus a grace for PostgREST to reconnect); they must succeed again
after each one; and every row either client was told was written is on the
final primary, except rows acknowledged in the last seconds before a crash --
the un-replicated tail that @may_discard@ says may go.

Step 2 is what found the defect fixed by 'Pair.memberLeftToRole': the role
node is injected after both member nodes, and the member node of a machine
that has just died always fails, so through 'Pair.pairOp' (and so
@salmon-pgpair run up@) no unplanned failover could happen at all -- the
role node was 'Blocked'. The report 'Pair.LeftToRole' is asserted at both
crashes.

Written once against a 'Lab':

* __Layer 2__ ('sandboxTests'): three rootless podman containers (Debian
  trixie with systemd as PID 1: Postgres on two, pgbouncer, PostgREST and the
  clients on the third) on a podman network of their own, so the members
  reach each other and the bouncer reaches them on real addresses. The pair
  is driven from the test process through 'Pair.pairOp', the graph
  @salmon-pgpair@ runs. Its ssh goes through a stand-in on @PATH@
  ('sshShim'): a login to one of the lab's containers becomes @podman exec@
  of the same words, any other login is handed to the real @ssh@. A
  machine's death is @podman kill -s KILL@ (systemd and everything under
  it); its return is @podman start@.
* __Layer 3__: the same scenario on the three qemu guests of
  "Test.PgPairDemoSpec" (written there, skipped loudly without their
  rootfses). A machine's death is its cluster killed and the guest
  partitioned from everything for a while; the PostgREST client runs only
  where the bouncer's rootfs has a @postgrest@.

'tests' is Layer 0: the client log's reading ('clientProblems',
'lossProblems'), 'Pair.memberLeftToRole', and the ssh stand-in, as unit cases
and QuickCheck properties.

Skipped loudly without @podman@. Building the image needs the network once
(Debian packages, and the PostgREST binary out of its upstream image); later
runs hit podman's layer cache.
-}
module Test.PgPairUnplannedFailoverSpec (
    tests,
    sandboxTests,

    -- * The scenario, for "Test.PgPairDemoSpec"'s Layer 3 lab
    Lab (..),
    Machine (..),
    unplannedFailover,
    seedLeftDeclared,

    -- * The lab's pieces, for "Test.PostgresReplicationSpec"
    withPodmanLab,
    declare,
    freshMember,
    machineOf,
    pass,
    passReports,
    shOrDie,
    psqlAs,
    trim,
    waitFor,
    assertPrimary,
    awaitStandbyOf,
    dataDirectoryIdentity,

    -- * Reading the clients' logs (pure)
    Attempt (..),
    Outage (..),
    renderAttempts,
    parseAttempts,
    clientProblems,
    lossProblems,

    -- * The ssh stand-in
    sshShim,
) where

import Control.Concurrent (threadDelay)
import Control.Exception (bracket)
import Control.Monad (forM_, unless, void, when)
import Data.IORef (atomicModifyIORef', newIORef, readIORef)
import Data.List (isInfixOf, isSuffixOf, sortOn)
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import System.CPUTime (getCPUTime)
import System.Directory (findExecutable)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
import System.Process (readProcessWithExitCode)
import Test.QuickCheck (Gen, choose, counterexample, elements, forAll, listOf, listOf1, sized, vectorOf, (===))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)
import Test.Tasty.QuickCheck (testProperty)

import Salmon.Reporter (ReporterM (..))
import qualified SreBox.PostgresPair as Pair

import Test.Harness (requireExecutable, runUp, withPrependedPath, withTempDir, writeExecutable)

-------------------------------------------------------------------------------
-- Reading the clients' logs (pure)

{- | One thing a client tried: which row, when it finished (seconds since the
epoch, by the clock of the machine the client runs on) and whether it was
told it had happened.
-}
data Attempt = Attempt
    { at_row :: Int
    , at_time :: Double
    , at_ok :: Bool
    }
    deriving (Eq, Show)

{- | A stretch in which a client may fail: from a crash to the end of the
pass that answered it, by the client machine's clock.
-}
data Outage = Outage
    { outage_from :: Double
    , outage_to :: Double
    }
    deriving (Eq, Show)

-- | The client script's log format: @row time@, one attempt per line.
renderAttempts :: [Attempt] -> String
renderAttempts as = unlines [show a.at_row <> " " <> show a.at_time | a <- as]

{- | Reads one log, the successes' or the failures' (which it was is the
argument). Only whole lines count: the last one, if the test read the file
while the client was writing it, has no newline yet and may be cut off
anywhere -- including at a place where it still reads, as a wrong time.
-}
parseAttempts :: Bool -> String -> [Attempt]
parseAttempts ok s = mapMaybe line complete
  where
    complete
        | "\n" `isSuffixOf` s = lines s
        | otherwise = take (length (lines s) - 1) (lines s)
    line l = case words l of
        [n, t] -> Attempt <$> readMaybe' n <*> readMaybe' t <*> pure ok
        _ -> Nothing
    readMaybe' :: (Read a) => String -> Maybe a
    readMaybe' w = case reads w of
        [(v, "")] -> Just v
        _ -> Nothing

{- | Everything wrong with what a client saw: a failure outside every outage
(extended by @grace@ seconds, the time a client may take to notice the
database is back), and an outage after which the client never succeeded
again before the next one began. Empty is the claim.
-}
clientProblems :: Double -> [Outage] -> [Attempt] -> [String]
clientProblems grace outages attempts =
    [ "row " <> show a.at_row <> " failed at " <> show a.at_time <> ", outside every outage"
    | a <- attempts
    , not a.at_ok
    , not (any (covers a.at_time) outages)
    ]
        <> [ "no success after the outage " <> show o <> unwords ["", "and before", show next]
           | (o, next) <- zip ordered (map outage_from (drop 1 ordered) <> [1 / 0])
           , not (any (\a -> a.at_ok && a.at_time > o.outage_to && a.at_time < next) attempts)
           ]
  where
    ordered = sortOn outage_from outages
    covers :: Double -> Outage -> Bool
    covers t o = t >= o.outage_from && t <= o.outage_to + grace

{- | Rows a client was told were written and that are not there afterwards,
other than the ones acknowledged in the @horizon@ seconds before a crash:
the tail the standby may not have received, which is what declaring
@may_discard@ accepts losing. Empty is the claim.
-}
lossProblems :: Double -> [Double] -> [Attempt] -> [Int] -> [String]
lossProblems horizon crashes acknowledged missing =
    [ "row " <> show a.at_row <> " was acknowledged at " <> show a.at_time <> " and is gone"
    | a <- acknowledged
    , a.at_ok
    , a.at_row `elem` missing
    , not (any (\c -> a.at_time <= c && a.at_time >= c - horizon) crashes)
    ]

-------------------------------------------------------------------------------
-- The ssh stand-in

{- | A script to put on @PATH@ as @ssh@: a login to one of the named hosts
runs the same words under @sh -c@ in that host's container (as ssh hands
its words to the remote shell), and any other login is passed, untouched, to
@realSsh@ (absent: refused). @podman@'s own failure (exit 125: no such
container, or it is not running) is ssh's 255, which is what the pair reads
as "unreachable". Absolute paths throughout, so the stand-in never finds
itself.
-}
sshShim :: FilePath -> Maybe FilePath -> [Text] -> String
sshShim podman realSsh hosts =
    unlines
        [ "#!/bin/bash"
        , "orig=(\"$@\")"
        , "while [ $# -gt 0 ]; do"
        , "  case \"$1\" in"
        , "    -[bcDEeFIiJLlmOoPpQRSWw]) shift 2 ;;"
        , "    -*) shift ;;"
        , "    *) break ;;"
        , "  esac"
        , "done"
        , "host=${1#*@}"
        , "case \"$host\" in"
        , "  " <> alternatives <> ")"
        , "    shift"
        , "    " <> quote podman <> " exec -i \"$host\" sh -c \"$*\""
        , "    c=$?"
        , "    [ \"$c\" -eq 125 ] && exit 255"
        , "    exit \"$c\" ;;"
        , "esac"
        , case realSsh of
            Just ssh -> "exec " <> quote ssh <> " \"${orig[@]}\""
            Nothing -> "echo 'ssh: not installed (and this is not a lab host)' >&2; exit 255"
        ]
  where
    alternatives = case hosts of
        [] -> "''"
        _ -> Text.unpack (Text.intercalate "|" (map (Text.pack . quote . Text.unpack) hosts))
    quote s = "'" <> concatMap (\c -> if c == '\'' then "'\\''" else [c]) s <> "'"

-------------------------------------------------------------------------------
-- The lab

data Machine = MachineA | MachineB | BouncerMachine
    deriving (Eq, Show)

{- | What the scenario needs of three machines, whatever they are.
'lab_sh' runs a script as root and must work on any machine that is up;
the scenario never asks it of a machine it has just crashed.
-}
data Lab = Lab
    { lab_member :: Pair.Side -> Pair.Member
    -- ^ how the pair names and reaches each member
    , lab_bouncerSsh :: (Text, Maybe FilePath)
    -- ^ where the pair's ssh goes for the bouncer, and with which key
    , lab_knownHosts :: Maybe FilePath
    , lab_bouncerAddr :: Text
    -- ^ the bouncer machine's address as the members see it (for @pg_hba@)
    , lab_sh :: Machine -> String -> IO (ExitCode, String, String)
    , lab_crashMachine :: Machine -> IO ()
    -- ^ the machine dies: nothing on it answers until 'lab_restoreMachine'
    , lab_restoreMachine :: Machine -> IO ()
    -- ^ the machine is back and answers 'lab_sh' (what it runs is its own business)
    , lab_withRest :: Bool
    -- ^ whether to run the PostgREST client too
    }

appPassword, consolePassword :: String
appPassword = "failover-app-password"
consolePassword = "failover-console-password"

-- | The declaration, as @salmon-pgpair@ would build it from its flags.
declare :: Lab -> Pair.Side -> Maybe Pair.Side -> Maybe Pair.Side -> Pair.Pair
declare lab primary mayDiscard seed =
    Pair.Pair
        { Pair.pair_name = "app"
        , Pair.pair_a = lab.lab_member Pair.A
        , Pair.pair_b = lab.lab_member Pair.B
        , Pair.pair_primary = primary
        , Pair.pair_repl_role = "replicator"
        , Pair.pair_repl_passfile = "/etc/postgresql/salmon-replication.pgpass"
        , Pair.pair_rewind_role = "rewinder"
        , Pair.pair_rewind_passfile = "/etc/postgresql/salmon-rewind.pgpass"
        , Pair.pair_ssh_known_hosts = lab.lab_knownHosts
        , Pair.pair_catch_up_seconds = 60
        , Pair.pair_seed = seed
        , Pair.pair_bouncers = [bouncer]
        , Pair.pair_may_discard = mayDiscard
        , Pair.pair_reseed = Nothing
        , Pair.pair_conn_security = Nothing
        , Pair.pair_keep_lost_member_slot = Nothing
        , -- No wal_keep_size, and none needed: a machine that dies and comes
          -- back no longer boots its cluster (the member makes it manual in
          -- start.conf), so the stale primary's crash recovery is the
          -- rejoin's own, which pins the WAL pg_rewind reads. Until feature
          -- 4aafc015 this declared {wal_keep_size = 256MB}: Debian booted the
          -- cluster as the stale primary, and that crash recovery's
          -- checkpoint recycled the WAL, so the rejoin failed with "could not
          -- find previous WAL record".
          Pair.pair_server_settings = Nothing
        , Pair.pair_start_at_boot = Nothing
        }
  where
    (bouncerHost, bouncerKey) = lab.lab_bouncerSsh
    bouncer =
        Pair.Bouncer
            { Pair.bouncer_name = bouncerHost
            , Pair.bouncer_ssh_user = "root"
            , Pair.bouncer_ssh_host = bouncerHost
            , Pair.bouncer_ssh_identity = bouncerKey
            , Pair.bouncer_console_user = "router"
            , Pair.bouncer_console_port = 6432
            , Pair.bouncer_console_passfile = "/etc/pgbouncer/console.pgpass"
            , Pair.bouncer_alias = "app"
            , Pair.bouncer_dbname = "app"
            , Pair.bouncer_routing_path = "/etc/pgbouncer/routing.ini"
            , Pair.bouncer_config_dir = "/etc/pgbouncer"
            , Pair.bouncer_listen_port = 6432
            , Pair.bouncer_more_databases = Nothing
            , Pair.bouncer_default_pool_size = Nothing
            , Pair.bouncer_max_client_conn = Nothing
            , Pair.bouncer_server_login_retry = Nothing
            }

machineOf :: Pair.Side -> Machine
machineOf Pair.A = MachineA
machineOf Pair.B = MachineB

{- | One pass of the whole declaration, the way @salmon-pgpair run up@ runs
it, and what the pair reported during it. Fails the test, with the reports,
if the pass did not succeed.
-}
pass :: String -> Pair.Pair -> IO [Pair.Report]
pass what pair = do
    (ok, reports) <- passReports pair
    unless ok $ assertFailure (what <> ": the pass failed; the pair reported:\n" <> unlines (map show reports))
    pure reports

-- | 'pass' for a pass that may be meant to fail: whether it succeeded, and the reports.
passReports :: Pair.Pair -> IO (Bool, [Pair.Report])
passReports pair = do
    ref <- newIORef []
    let r = ReporterM $ \x -> atomicModifyIORef' ref (\xs -> (x : xs, ()))
    ok <- runUp (Pair.pairOp r pair)
    reports <- reverse <$> readIORef ref
    pure (ok, reports)

-------------------------------------------------------------------------------
-- The scenario

{- | Seconds a client may keep failing after the pass that answers a crash:
PostgREST notices its connections are gone on the next request and
reconnects with a backoff.
-}
graceSeconds :: Double
graceSeconds = 45

{- | How far before a crash an acknowledged row may still be lost: the
standby streams asynchronously, so what was acknowledged just before the
primary died may never have left it.
-}
lossHorizonSeconds :: Double
lossHorizonSeconds = 5

unplannedFailover :: Lab -> IO ()
unplannedFailover lab = do
    prepare lab
    _ <- pass "standing the pair up" (declare lab Pair.A Nothing (Just Pair.B))
    awaitStandbyOf lab Pair.B Pair.A

    startClients lab
    awaitProgress lab
    bouncerPid <- pgbouncerPid lab
    identityA <- dataDirectoryIdentity lab MachineA

    -- A's machine dies under the clients
    crash1 <- now lab
    lab.lab_crashMachine MachineA
    awaitClientsNotice lab
    failover1 <- pass "the failover to B" (declare lab Pair.B (Just Pair.A) Nothing)
    end1 <- now lab
    assertLeftToRole Pair.A failover1
    assertPrimary lab Pair.B
    awaitProgress lab
    assertEqual "pgbouncer was restarted by the failover" bouncerPid =<< pgbouncerPid lab

    -- A comes back with its cluster stopped, not as the stale primary it
    -- was; the next pass rewinds it. No client may notice: the bouncer has
    -- been at B since the failover.
    awaitGrace lab end1
    lab.lab_restoreMachine MachineA
    assertClusterStopped lab MachineA
    rejoin <- pass "A's return" (declare lab Pair.B (Just Pair.A) Nothing)
    assertLeftToRole Pair.A rejoin
    awaitStandbyOf lab Pair.A Pair.B
    assertBool ("A was re-seeded, not rewound:\n" <> unlines (map show rejoin)) (not (any isReseed rejoin))
    assertEqual "A's data directory was replaced, not rewound" identityA =<< dataDirectoryIdentity lab MachineA
    awaitProgress lab

    -- S3 as written: B's cluster is killed, its machine stays up
    identityB <- dataDirectoryIdentity lab MachineB
    crash2 <- now lab
    crashCluster lab MachineB
    awaitClientsNotice lab
    failover2 <- pass "the failover back to A" (declare lab Pair.A (Just Pair.B) Nothing)
    end2 <- now lab
    assertLeftToRole Pair.B failover2
    assertPrimary lab Pair.A
    -- rewound in the same pass: it was reachable, only its cluster had died
    awaitStandbyOf lab Pair.B Pair.A
    assertEqual "B's data directory was replaced, not rewound" identityB =<< dataDirectoryIdentity lab MachineB
    awaitProgress lab
    assertEqual "pgbouncer was restarted by the second failover" bouncerPid =<< pgbouncerPid lab
    awaitGrace lab end2
    awaitProgress lab

    -- what the clients saw
    let outages = [Outage crash1 end1, Outage crash2 end2]
    forM_ (clients lab) $ \c -> do
        attempts <- stopAndRead lab c
        missing <- missingRows lab c attempts
        let acknowledged = filter at_ok attempts
            failed = filter (not . at_ok) attempts
        errs <- clientErrors lab c
        let problems = clientProblems graceSeconds outages attempts <> lossProblems lossHorizonSeconds [crash1, crash2] attempts missing
        hPutStrLn stderr $
            unwords
                [ "  " <> c.client_name <> ":"
                , show (length acknowledged)
                , "acknowledged,"
                , show (length failed)
                , "failed (all within the two outages),"
                , show (length missing)
                , "acknowledged and lost"
                ]
        assertBool
            (c.client_name <> " client:\n" <> unlines problems <> "what it was told:\n" <> unlines (take 12 (lines errs)))
            (null problems)
        assertBool (c.client_name <> " client never got anywhere") (length acknowledged > 20)
  where
    isReseed (Pair.Deciding (Pair.Reseed _)) = True
    isReseed _ = False

{- | The same two crashes with @--seed B@ left declared from the pair's first
pass to its last, as 'Pair.pair_seed' says is safe, and without clients:
what is asked is only whether each pass gets through.

The seed node is injected before the role node, like the member nodes, and
its clone reads the peer's system identifier first. Before
'Pair.seedLeftToRole' the failover pass failed at the seed node (it could
not read A, whose machine was dead) and the role node was 'Blocked': no
failover. And before the seed's clone left a matching data directory as it
was (@LeaveAsIs@), the second crash would have had the seed node
start B's crashed cluster -- a second primary -- before the role node was
asked, so that pass would have been a switchover from a resurrected B
rather than the failover the operator declared; asserted here as "promoted
A, and never stopped B".

The two rewinds are also done at the two moments that used to leave the
member unable to start: A's onto a primary that is idle at the end of a page
('rewindOntoAFullPage'), B's across the end of the checkpoint of A's promotion
('rewindAcrossTheCheckpoint').
-}
seedLeftDeclared :: Lab -> IO ()
seedLeftDeclared lab = do
    prepare lab
    let withSeed primary mayDiscard = declare lab primary mayDiscard (Just Pair.B)
    _ <- pass "standing the pair up" (withSeed Pair.A Nothing)
    awaitStandbyOf lab Pair.B Pair.A
    identityA <- dataDirectoryIdentity lab MachineA

    -- A's machine dies; the failover is declared with --seed B still there
    lab.lab_crashMachine MachineA
    failover <- pass "the failover to B, --seed B still declared" (withSeed Pair.B (Just Pair.A))
    assertLeftToRole Pair.A failover
    assertSeedLeftToRole Pair.A failover
    assertPrimary lab Pair.B

    -- A comes back and is rewound; the seed reads A again and finds B is
    -- already its cluster
    lab.lab_restoreMachine MachineA
    rejoin <- rewindOntoAFullPage lab MachineA (pass "A's return, --seed B still declared" (withSeed Pair.B (Just Pair.A)))
    -- soon: B's next checkpoint, minutes away, would end the wait too
    waitFor 20 "A to accept connections, with B idle" $ do
        (code, out, err) <- lab.lab_sh MachineA (psqlAs "SELECT 1")
        pure (code == ExitSuccess, out <> err)
    awaitStandbyOf lab Pair.A Pair.B
    assertEqual ("A's data directory was replaced, not rewound:\n" <> unlines (map show rejoin)) identityA =<< dataDirectoryIdentity lab MachineA

    -- B's cluster crashes; --seed B now names the crashed side. Just before,
    -- B fills pages A has to write in the checkpoint of its promotion (a
    -- spread checkpoint takes 0.1s for each), so that B's return finds it
    -- going on, and leaves the segment of A's checkpoint before it.
    void $ shOrDie lab MachineB (psqlAs "CREATE TABLE filler (x text)")
    void $ shOrDie lab MachineB (psqlAs "ALTER TABLE filler ALTER x SET STORAGE PLAIN")
    void $ shOrDie lab MachineB (psqlAs "INSERT INTO filler SELECT repeat('x', 6000) FROM generate_series(1, 200)")
    void $ shOrDie lab MachineB (psqlAs "SELECT pg_switch_wal()")
    identityB <- dataDirectoryIdentity lab MachineB
    crashCluster lab MachineB
    failback <- rewindAcrossTheCheckpoint lab MachineB (pass "the failover back to A, --seed B still declared" (withSeed Pair.A (Just Pair.B)))
    assertPrimary lab Pair.A
    awaitStandbyOf lab Pair.B Pair.A
    assertEqual "B's data directory was replaced, not rewound" identityB =<< dataDirectoryIdentity lab MachineB
    assertBool
        ("the failback was not a failover from a crashed B (promote A, never stop B):\n" <> unlines (map show failback))
        (any (isStep (Pair.Promote Pair.A)) failback && not (any (isStep (Pair.StopMember Pair.B)) failback))
    hPutStrLn stderr ("  decisions in the failback: " <> show [st | Pair.Deciding st <- failback])
  where
    isStep want (Pair.Deciding st) = st == want
    isStep _ _ = False

{- | Runs the action with a @pg_rewind@ on the machine that first brings the
primary it reads from to the one place where an idle primary leaves a rewound
member waiting: its last record ends exactly where a page of WAL does. It
fills the page up to the length of the record the background writer adds
within some fifteen seconds of any other (56 bytes), and waits for that one,
after which an idle primary writes nothing more.
-}
rewindOntoAFullPage :: Lab -> Machine -> IO a -> IO a
rewindOntoAFullPage lab m =
    withPgRewind lab m $
        [ "offset() { ask \"SELECT ((pg_current_wal_insert_lsn() - '0/0') % 8192)::int\"; }"
        , "say() { ask \"SELECT pg_logical_emit_message(false, 'x', repeat('y', $1))\" >/dev/null; }"
        , "for try in 1 2 3 4 5; do"
        , "  sleep 20"
        , "  before=$(offset); say 800; overhead=$(( $(offset) - before - 800 ))"
        , "  left=$(( 8192 - before - 800 - overhead - overhead - 56 ))"
        , "  [ \"$overhead\" -gt 0 ] && [ \"$left\" -gt 300 ] || { say 3000; continue; }"
        , "  say $left; sleep 25"
        , "  [ \"$(offset)\" = 24 ] && exec \"$0.real\" \"$@\""
        , "done"
        , "echo 'the primary was never idle at the end of a page' >&2; exit 1"
        ]

{- | Runs the action with a @pg_rewind@ on the machine that, if the primary's
promotion checkpoint is not over when it starts, has it end in the middle of
the rewind: after the primary's control file was read, before any file is
copied. @pg_rewind@'s first message comes between the two, so it is given a
full pipe to write it to, emptied once the checkpoint is over.
-}
rewindAcrossTheCheckpoint :: Lab -> Machine -> IO a -> IO a
rewindAcrossTheCheckpoint lab m =
    withPgRewind lab m $
        [ "over() { [ \"$(ask \"SELECT ('x' || substr(pg_walfile_name(pg_current_wal_lsn()), 1, 8))::bit(32)::int = timeline_id FROM pg_control_checkpoint()\")\" = t ]; }"
        , "over && exec \"$0.real\" \"$@\""
        , "dir=$(mktemp -d); mkfifo $dir/pipe; exec 3<>$dir/pipe"
        , "head -c 65536 /dev/zero >&3"
        , "\"$0.real\" \"$@\" >&3 2>&3 & rewind=$!"
        , "until over; do sleep 0.2; done; sleep 1"
        , "tr -d '\\0' <&3 >&2 & drain=$!"
        , "code=0; wait $rewind || code=$?"
        , "sleep 1; kill $drain; rm -r $dir; exit $code"
        ]

{- | Runs the action with the machine's @pg_rewind@ replaced by a bash script:
@ask SQL@ asks the primary being read from, @$0.real@ is the real one.
-}
withPgRewind :: Lab -> Machine -> [String] -> IO a -> IO a
withPgRewind lab m body act = do
    void . shOrDie lab m . unlines $
        [ "set -e"
        , pgVersion
        , "bin=/usr/lib/postgresql/$version/bin/pg_rewind"
        , "mv $bin $bin.real"
        , "cat > $bin <<'SALMON_EOF'"
        , "#!/bin/bash"
        , "for a in \"$@\"; do case \"$a\" in --source-server=*) source=${a#*=} ;; esac; done"
        , "ask() { psql -v ON_ERROR_STOP=1 -XtA -d \"$source\" -c \"$1\"; }"
        ]
            <> body
            <> [ "SALMON_EOF"
               , "chmod 755 $bin"
               ]
    act <* shOrDie lab m (pgVersion <> "; bin=/usr/lib/postgresql/$version/bin/pg_rewind; mv -f $bin.real $bin")

assertSeedLeftToRole :: Pair.Side -> [Pair.Report] -> IO ()
assertSeedLeftToRole side reports =
    assertBool
        ("the seed node did not leave the dead machine " <> show side <> " to the role node:\n" <> unlines (map show reports))
        (any leftHere reports)
  where
    leftHere (Pair.SeedLeftToRole _ s _) = s == side
    leftHere _ = False

{- | The machine has booted and its cluster is not running: the member made it
@manual@, so nothing started it at boot.
-}
assertClusterStopped :: Lab -> Machine -> IO ()
assertClusterStopped lab m = do
    (_, out, _) <- lab.lab_sh m "pg_lsclusters --no-header | awk '$2==\"main\" {print $4}'; cat /etc/postgresql/*/main/start.conf | grep -v '^#'"
    assertEqual ("after its machine came back, the cluster (status, then start.conf):\n" <> out) ["down", "manual"] (lines out)

assertLeftToRole :: Pair.Side -> [Pair.Report] -> IO ()
assertLeftToRole side reports =
    assertBool
        ("the member node of the dead machine " <> show side <> " did not leave it to the role node:\n" <> unlines (map show reports))
        (any leftHere reports)
  where
    leftHere (Pair.LeftToRole s _) = s == side
    leftHere _ = False

-------------------------------------------------------------------------------
-- Machines

shOrDie :: Lab -> Machine -> String -> IO String
shOrDie lab m script = do
    (code, out, err) <- lab.lab_sh m script
    unless (code == ExitSuccess) $ assertFailure ("on " <> show m <> ": " <> script <> "\n" <> out <> err)
    pure out

trim :: String -> String
trim = Text.unpack . Text.strip . Text.pack

now :: Lab -> IO Double
now lab = do
    out <- shOrDie lab BouncerMachine "date +%s.%N"
    case reads (trim out) of
        [(t, "")] -> pure t
        _ -> assertFailure ("the bouncer's clock said " <> show out) >> pure 0

-- | Polls every second.
waitFor :: Int -> String -> IO (Bool, String) -> IO ()
waitFor seconds what probe = go seconds
  where
    go n = do
        (ok, seen) <- probe
        unless ok $
            if n <= 0
                then assertFailure ("timed out waiting for " <> what <> "; last seen: " <> seen)
                else threadDelay 1000000 >> go (n - 1)

pgVersion :: String
pgVersion = "version=$(ls /usr/lib/postgresql | sort -n | tail -n1)"

psqlAs :: String -> String
psqlAs sql = "cd /tmp && sudo -u postgres psql -v ON_ERROR_STOP=1 -tAXc " <> shQuote sql

shQuote :: String -> String
shQuote s = "'" <> concatMap (\c -> if c == '\'' then "'\\''" else [c]) s <> "'"

{- | The machine's cluster dropped and created again (so no two members share
a system identifier, and nothing is left of a previous run), and the two
password files a deployment provisions put in place.
-}
freshMember :: Lab -> Machine -> IO ()
freshMember lab m =
    void . shOrDie lab m . unlines $
        [ "export LANG=C LC_ALL=C"
        , "set -e"
        , pgVersion
        , "pg_dropcluster \"$version\" main --stop 2>/dev/null || true"
        , "rm -rf \"/etc/postgresql/$version/main\" \"/var/lib/postgresql/$version/main\""
        , "pg_createcluster \"$version\" main -p 5432 -- --auth-local=peer --auth-host=md5 >/dev/null"
        , "pg_ctlcluster \"$version\" main start"
        , "printf '*:*:*:replicator:fixture-replication-password\\n' > /etc/postgresql/salmon-replication.pgpass"
        , "printf '*:*:*:rewinder:fixture-rewind-password\\n' > /etc/postgresql/salmon-rewind.pgpass"
        , "chown postgres:postgres /etc/postgresql/salmon-replication.pgpass /etc/postgresql/salmon-rewind.pgpass"
        , "chmod 0600 /etc/postgresql/salmon-replication.pgpass /etc/postgresql/salmon-rewind.pgpass"
        ]

{- | Two fresh members ('freshMember'), the application's database, role and
tables on A, and the bouncer's secrets.
-}
prepare :: Lab -> IO ()
prepare lab = do
    forM_ [MachineA, MachineB] $ \m -> do
        freshMember lab m
        void . shOrDie lab m . unlines $
            [ "set -e"
            , pgVersion
            , "echo " <> shQuote ("host all app " <> Text.unpack lab.lab_bouncerAddr <> "/32 md5") <> " >> \"/etc/postgresql/$version/main/pg_hba.conf\""
            ]
    void . shOrDie lab MachineA . unlines $
        [ "set -e"
        , pgVersion
        , psqlAs "CREATE DATABASE app"
        , psqlAs ("CREATE ROLE app LOGIN PASSWORD '" <> appPassword <> "'")
        , "cd /tmp && sudo -u postgres psql -v ON_ERROR_STOP=1 -d app -qc "
            <> shQuote "CREATE TABLE canary (n int PRIMARY KEY); CREATE TABLE canary_rest (n int PRIMARY KEY); GRANT ALL ON canary, canary_rest TO app;"
        , "pg_ctlcluster \"$version\" main reload"
        ]
    void . shOrDie lab BouncerMachine . unlines $
        [ "set -e"
        , -- a previous run's clients and PostgREST, by the pids they left
          "for f in /root/failover-*.pid; do [ -e \"$f\" ] && kill \"$(cat \"$f\")\" 2>/dev/null; done; true"
        , "systemctl stop pgbouncer 2>/dev/null || true"
        , -- the routing file is the role node's once it exists: a stale one
          -- from a previous run would route to whichever member it named
          "rm -f /etc/pgbouncer/routing.ini /etc/pgbouncer/pgbouncer.ini /root/failover-*"
        , "mkdir -p /etc/pgbouncer"
        , "md5() { printf 'md5%s' \"$(printf '%s%s' \"$2\" \"$1\" | md5sum | cut -d' ' -f1)\"; }"
        , "{"
        , "  printf '\"router\" \"%s\"\\n' \"$(md5 router " <> consolePassword <> ")\""
        , "  printf '\"app\" \"%s\"\\n' \"$(md5 app " <> appPassword <> ")\""
        , "} > /etc/pgbouncer/userlist.txt"
        , "chown postgres:postgres /etc/pgbouncer/userlist.txt"
        , "printf '*:*:*:router:" <> consolePassword <> "\\n' > /etc/pgbouncer/console.pgpass"
        , "printf '*:*:*:app:" <> appPassword <> "\\n' > /root/failover-app.pgpass"
        , "chmod 0600 /etc/pgbouncer/console.pgpass /root/failover-app.pgpass"
        , "chown postgres:postgres /etc/pgbouncer/console.pgpass"
        ]

crashCluster :: Lab -> Machine -> IO ()
crashCluster lab m = do
    void . shOrDie lab m . unlines $
        [ pgVersion
        , -- the unit's whole cgroup, so no backend outlives the postmaster
          "systemctl kill -s KILL \"postgresql@$version-main\" 2>/dev/null"
        , "pkill -9 -u postgres 2>/dev/null"
        , "true"
        ]
    waitFor 30 "the cluster to die" $ do
        (_, out, _) <- lab.lab_sh m "pg_lsclusters --no-header"
        pure (not ("online" `isInfixOf` out), out)

-- | The inodes of the data directory and of @PG_VERSION@: a rewind keeps them, a re-clone cannot.
dataDirectoryIdentity :: Lab -> Machine -> IO String
dataDirectoryIdentity lab m =
    trim <$> shOrDie lab m (pgVersion <> "; stat -c %i \"/var/lib/postgresql/$version/main\" \"/var/lib/postgresql/$version/main/PG_VERSION\"")

assertPrimary :: Lab -> Pair.Side -> IO ()
assertPrimary lab side = do
    out <- shOrDie lab (machineOf side) (psqlAs "SELECT pg_is_in_recovery()")
    assertEqual (show side <> " is not a primary") "f" (trim out)

awaitStandbyOf :: Lab -> Pair.Side -> Pair.Side -> IO ()
awaitStandbyOf lab side primary =
    waitFor 90 (show side <> " streaming from " <> show primary) $ do
        (_, out, err) <- lab.lab_sh (machineOf side) (psqlAs "SELECT pg_is_in_recovery(), status, sender_host FROM pg_stat_wal_receiver")
        let want = "t|streaming|" <> Text.unpack (lab.lab_member primary).member_host
        pure (trim out == want, out <> err)

pgbouncerPid :: Lab -> IO String
pgbouncerPid lab = trim <$> shOrDie lab BouncerMachine "pgrep -o -x pgbouncer"

-------------------------------------------------------------------------------
-- The clients

data Client = Client
    { client_name :: String
    , client_file :: String
    -- ^ the logs are @\/root\/failover-<this>.{ok,fail,err}@
    , client_table :: String
    , client_try :: String
    -- ^ a shell command that writes row @$n@, succeeding only if it was written
    }

psqlClient, restClient :: Client
psqlClient =
    Client
        { client_name = "psql through pgbouncer"
        , client_file = "psql"
        , client_table = "canary"
        , client_try = "PGPASSFILE=/root/failover-app.pgpass PGCONNECT_TIMEOUT=10 psql -h 127.0.0.1 -p 6432 -U app -d app -v ON_ERROR_STOP=1 -tAXc \"INSERT INTO canary VALUES ($n)\""
        }
restClient =
    Client
        { client_name = "PostgREST in front of pgbouncer"
        , client_file = "rest"
        , client_table = "canary_rest"
        , client_try = "curl -sS --fail-with-body --max-time 20 -X POST http://127.0.0.1:3000/canary_rest -H 'Content-Type: application/json' -d \"{\\\"n\\\": $n}\""
        }

clients :: Lab -> [Client]
clients lab = psqlClient : [restClient | lab.lab_withRest]

{- | PostgREST through the bouncer's transaction pooling: no prepared
statements and no @LISTEN@ (neither survives a pooled connection), the app
role as the anonymous one, and the password from the same passfile the psql
client uses.
-}
postgrestConf :: String
postgrestConf =
    unlines
        [ "db-uri = \"postgres://app@127.0.0.1:6432/app\""
        , "db-schemas = \"public\""
        , "db-anon-role = \"app\""
        , "db-prepared-statements = false"
        , "db-channel-enabled = false"
        , "server-host = \"127.0.0.1\""
        , "server-port = 3000"
        ]

startClients :: Lab -> IO ()
startClients lab = do
    when lab.lab_withRest $ do
        void . shOrDie lab BouncerMachine . unlines $
            [ "set -e"
            , "cat > /root/failover-postgrest.conf <<'SALMON_EOF'"
            , postgrestConf <> "SALMON_EOF"
            , "PGPASSFILE=/root/failover-app.pgpass setsid postgrest /root/failover-postgrest.conf >/root/failover-postgrest.log 2>&1 </dev/null &"
            , "echo $! > /root/failover-postgrest.pid"
            ]
        waitFor 60 "PostgREST to answer" $ do
            (code, out, err) <- lab.lab_sh BouncerMachine "curl -sS --fail --max-time 5 http://127.0.0.1:3000/canary_rest?limit=1"
            pure (code == ExitSuccess, out <> err)
    forM_ (clients lab) $ \c ->
        void . shOrDie lab BouncerMachine . unlines $
            [ "set -e"
            , "cat > /root/failover-client-" <> c.client_file <> " <<'SALMON_EOF'"
            , "#!/bin/bash"
            , "export LANG=C LC_ALL=C"
            , "n=0"
            , "while [ ! -e /root/failover-stop ]; do"
            , "  n=$((n+1))"
            , "  if out=$(" <> c.client_try <> " 2>&1); then"
            , "    echo \"$n $(date +%s.%N)\" >> /root/failover-" <> c.client_file <> ".ok"
            , "  else"
            , "    echo \"$n $(date +%s.%N)\" >> /root/failover-" <> c.client_file <> ".fail"
            , "    echo \"$n: $out\" >> /root/failover-" <> c.client_file <> ".err"
            , "  fi"
            , "  sleep 0.2"
            , "done"
            , "SALMON_EOF"
            , "chmod +x /root/failover-client-" <> c.client_file
            , "setsid /root/failover-client-" <> c.client_file <> " >/dev/null 2>&1 </dev/null &"
            , "echo $! > /root/failover-client-" <> c.client_file <> ".pid"
            ]

readAttempts :: Lab -> Client -> IO [Attempt]
readAttempts lab c = do
    (_, ok, _) <- lab.lab_sh BouncerMachine ("cat /root/failover-" <> c.client_file <> ".ok 2>/dev/null")
    (_, failed, _) <- lab.lab_sh BouncerMachine ("cat /root/failover-" <> c.client_file <> ".fail 2>/dev/null")
    pure (sortOn at_row (parseAttempts True ok <> parseAttempts False failed))

clientErrors :: Lab -> Client -> IO String
clientErrors lab c = do
    (_, errs, _) <- lab.lab_sh BouncerMachine ("cat /root/failover-" <> c.client_file <> ".err 2>/dev/null")
    pure errs

-- | Every client has had a few more writes acknowledged.
awaitProgress :: Lab -> IO ()
awaitProgress lab = forM_ (clients lab) $ \c -> do
    before <- length . filter at_ok <$> readAttempts lab c
    waitFor 120 (c.client_name <> " to make progress past " <> show before) $ do
        n <- length . filter at_ok <$> readAttempts lab c
        pure (n >= before + 5, show n <> " acknowledged")

{- | The psql client has stopped being acknowledged since the crash, so the
pass that follows runs while clients are being held or refused, not before
anybody has noticed. Stopped, not failed: when a /machine/ dies, its TCP
connections are not reset, and a query pgbouncer had in flight on one just
waits (no error, no timeout) -- the client hangs rather than fails.
-}
awaitClientsNotice :: Lab -> IO ()
awaitClientsNotice lab = go (30 :: Int) =<< acknowledged
  where
    acknowledged = length . filter at_ok <$> readAttempts lab psqlClient
    go n before = do
        threadDelay 3000000
        after <- acknowledged
        if after == before
            then pure ()
            else
                if n <= 0
                    then assertFailure ("the psql client kept being acknowledged after the crash: " <> show after)
                    else go (n - 1) after

-- | Until the grace after an outage has passed, so what follows is judged without it.
awaitGrace :: Lab -> Double -> IO ()
awaitGrace lab end = do
    t <- now lab
    let left = end + graceSeconds - t
    when (left > 0) $ threadDelay (ceiling (left * 1000000))

stopAndRead :: Lab -> Client -> IO [Attempt]
stopAndRead lab c = do
    void (shOrDie lab BouncerMachine "touch /root/failover-stop; sleep 3")
    readAttempts lab c

-- | Of the rows the client was told were written, which the primary (A, by the end) does not have.
missingRows :: Lab -> Client -> [Attempt] -> IO [Int]
missingRows lab c attempts = do
    out <- shOrDie lab MachineA ("cd /tmp && sudo -u postgres psql -d app -tAXc " <> shQuote ("SELECT n FROM " <> c.client_table))
    let present = mapMaybe readInt (lines out)
    pure [a.at_row | a <- attempts, a.at_ok, a.at_row `notElem` present]
  where
    readInt s = case reads (trim s) of
        [(n, "")] -> Just n
        _ -> Nothing

-------------------------------------------------------------------------------
-- Layer 2: three podman containers

imageTag :: String
imageTag = "localhost/salmon-test-pgpair-lab:1"

containerfile :: String
containerfile =
    unlines
        [ "FROM docker.io/postgrest/postgrest:v12.2.1 AS postgrest"
        , "FROM docker.io/library/debian:trixie"
        , "RUN apt-get update && DEBIAN_FRONTEND=noninteractive apt-get install -y --no-install-recommends systemd systemd-sysv dbus postgresql postgresql-client pgbouncer curl sudo procps iproute2 && apt-get clean && systemctl disable pgbouncer"
        , "COPY --from=postgrest /bin/postgrest /usr/local/bin/postgrest"
        , "CMD [\"/sbin/init\"]"
        ]

sandboxTests :: TestTree
sandboxTests =
    testGroup
        "Postgres pair: clients through pgbouncer and PostgREST across an unplanned failover (Layer 2, three podman containers)"
        [ testCase "a primary's machine dies, then a primary's cluster: the declared failover takes both clients across, and pgbouncer is never restarted" $
            requireExecutable "podman" (withPodmanLab unplannedFailover)
        , testCase "--seed left declared through both crashes: every pass gets through, and the seed never starts a crashed primary" $
            requireExecutable "podman" (withPodmanLab seedLeftDeclared)
        ]

podman :: [String] -> IO (ExitCode, String, String)
podman args = readProcessWithExitCode "podman" args ""

podmanOrDie :: [String] -> IO String
podmanOrDie args = do
    (code, out, err) <- podman args
    unless (code == ExitSuccess) $ assertFailure ("podman " <> unwords args <> " failed:\n" <> out <> err)
    pure out

withPodmanLab :: (Lab -> IO ()) -> IO ()
withPodmanLab act = withTempDir $ \dir -> do
    writeFile (dir </> "Containerfile") containerfile
    void (podmanOrDie ["build", "-q", "-t", imageTag, "-f", dir </> "Containerfile", dir])
    t <- getCPUTime
    let base = "salmon-pgpair-lab-" <> show (t `mod` 1000000000)
        net = base
        name m = base <> "-" <> case m of
            MachineA -> "a"
            MachineB -> "b"
            BouncerMachine -> "c"
        machines = [MachineA, MachineB, BouncerMachine]
        createNet = void (podmanOrDie ["network", "create", net])
        removeAll = do
            forM_ machines $ \m -> podman ["rm", "-f", "-t", "0", name m]
            void (podman ["network", "rm", "-f", net])
    bracket createNet (const removeAll) $ \() -> do
        subnet <- trim <$> podmanOrDie ["network", "inspect", net, "--format", "{{range .Subnets}}{{.Subnet}}{{end}}"]
        prefix <- case Text.splitOn "." (Text.takeWhile (/= '/') (Text.pack subnet)) of
            [o1, o2, o3, _] -> pure (Text.intercalate "." [o1, o2, o3] <> ".")
            _ -> assertFailure ("not an IPv4 /24 I can address: " <> subnet) >> pure ""
        let addr m = prefix <> case m of
                MachineA -> "11"
                MachineB -> "12"
                BouncerMachine -> "13"
            boot m = do
                void (podmanOrDie ["start", name m])
                awaitSystemd m
            awaitSystemd m =
                waitFor 90 (name m <> "'s systemd to finish booting") $ do
                    (_, out, _) <- podman ["exec", name m, "systemctl", "is-system-running"]
                    pure (trim out `elem` ["running", "degraded"], out)
        forM_ machines $ \m -> do
            void (podmanOrDie ["create", "--name", name m, "--hostname", name m, "--network", net, "--ip", Text.unpack (addr m), imageTag])
            boot m
        podmanPath <- maybe (assertFailure "podman vanished from PATH" >> pure "podman") pure =<< findExecutable "podman"
        realSsh <- findExecutable "ssh"
        let shimDir = dir </> "shim"
            hosts = map (Text.pack . name) machines
        void (readProcessWithExitCode "mkdir" ["-p", shimDir] "")
        writeExecutable (shimDir </> "ssh") (sshShim podmanPath realSsh hosts)
        let lab =
                Lab
                    { lab_member = \side ->
                        Pair.Member
                            { Pair.member_ssh_user = "root"
                            , Pair.member_host = addr (machineOf side)
                            , Pair.member_cluster = "main"
                            , Pair.member_port = 5432
                            , Pair.member_ssh_identity = Nothing
                            , Pair.member_ssh_host = Just (Text.pack (name (machineOf side)))
                            }
                    , lab_bouncerSsh = (Text.pack (name BouncerMachine), Nothing)
                    , lab_knownHosts = Nothing
                    , lab_bouncerAddr = addr BouncerMachine
                    , lab_sh = \m script -> podman ["exec", name m, "bash", "-c", script]
                    , lab_crashMachine = \m -> void (podmanOrDie ["kill", "-s", "KILL", name m])
                    , lab_restoreMachine = boot
                    , lab_withRest = True
                    }
        -- PATH is process-global: this sits in the serialized group, and the
        -- stand-in hands every login it does not know to the real ssh
        withPrependedPath shimDir (act lab)

-------------------------------------------------------------------------------
-- Layer 0

tests :: TestTree
tests =
    testGroup
        "Postgres pair: unplanned failover under clients (Layer 0: the client log's reading, memberLeftToRole, the ssh stand-in)"
        [ testGroup
            "reading the clients' logs"
            [ testProperty "renderAttempts and parseAttempts round-trip" $
                forAll genAttemptsOf $ \(ok, as) ->
                    parseAttempts ok (renderAttempts [a{at_ok = ok} | a <- as]) === [a{at_ok = ok} | a <- as]
            , testCase "a cut-off last line is dropped, not misread" $
                assertEqual "" [Attempt 1 10.5 True] (parseAttempts True "1 10.5\n2 1")
            , testProperty "failures inside the outages are no problem, as long as the client recovers after each" $
                forAll genOutages $ \outages ->
                    forAll (genAttemptsInside outages) $ \inside ->
                        let recovered = [Attempt 0 (o.outage_to + 1) True | o <- outages]
                         in clientProblems 0 outages (inside <> recovered) === []
            , testProperty "a failure outside every outage (and its grace) is always reported" $
                forAll genOutages $ \outages ->
                    forAll (choose (0, 1000)) $ \t ->
                        let outside = not (any (\o -> t >= o.outage_from && t <= o.outage_to + 2) outages)
                            recovered = [Attempt 0 (o.outage_to + 1) True | o <- outages]
                            problems = clientProblems 2 outages (Attempt 7 t False : recovered)
                         in counterexample (show problems) (outside == any ("row 7 failed" `isInfixOf`) problems)
            , testCase "an outage the client never recovers from is reported" $ do
                let o1 = Outage 10 20
                    o2 = Outage 50 60
                assertEqual "" [] (clientProblems 0 [o1, o2] [Attempt 1 30 True, Attempt 2 70 True])
                assertBool "no success between the two outages" (not (null (clientProblems 0 [o1, o2] [Attempt 1 5 True, Attempt 2 70 True])))
                assertBool "no success after the last" (not (null (clientProblems 0 [o1, o2] [Attempt 1 30 True])))
            , testProperty "rows lost from just before a crash are accepted, any other loss is reported" $
                forAll (listOf1 (choose (100, 1000))) $ \crashes ->
                    forAll (choose (0, 1100)) $ \t ->
                        let a = Attempt 3 t True
                            excused = any (\c -> t <= c && t >= c - 5) crashes
                         in (lossProblems 5 crashes [a] [3] == []) === excused
            , testCase "a row that is there is no loss, whenever it was acknowledged" $
                assertEqual "" [] (lossProblems 5 [100] [Attempt 3 50 True, Attempt 4 99 True] [4])
            ]
        , testGroup
            "Pair.memberLeftToRole"
            [ testProperty "a stopped cluster, always; an unreachable machine only on the side declared in pair_may_discard, never the primary; a serving one never" $
                forAll genDeclaration $ \(primary, mayDiscard) ->
                    forAll (elements [Pair.A, Pair.B]) $ \side ->
                        forAll genObserved $ \seen ->
                            let p = (basePair primary){Pair.pair_may_discard = mayDiscard}
                                expected = case seen of
                                    Pair.Stopped{} -> True
                                    Pair.Unreachable{} -> mayDiscard == Just side && side /= primary
                                    _ -> False
                             in counterexample (show (primary, mayDiscard, side, seen)) (Pair.memberLeftToRole p side seen === expected)
            , testCase "a crashed primary declared expendable is left to the role node; a running one is not" $ do
                let p = (basePair Pair.B){Pair.pair_may_discard = Just Pair.A}
                assertBool "unreachable" (Pair.memberLeftToRole p Pair.A (Pair.Unreachable "no route to host"))
                assertBool "crashed" (Pair.memberLeftToRole p Pair.A (Pair.Stopped "1" 1 (Pair.Lsn 10) False False))
                assertBool "a primary still serving" (not (Pair.memberLeftToRole p Pair.A (Pair.Primary "1" 1 (Pair.Lsn 10) [])))
                assertBool "the other side" (not (Pair.memberLeftToRole p Pair.B (Pair.Unreachable "x")))
                assertBool "nothing declared" (not (Pair.memberLeftToRole (basePair Pair.B) Pair.A (Pair.Unreachable "x")))
            , -- every machine that reboots comes back this way now (start.conf
              -- manual), the declared primary's included: the role node starts it.
              testCase "a stopped cluster is the role node's, whichever side and whatever is declared" $ do
                assertBool "the declared primary" (Pair.memberLeftToRole (basePair Pair.B) Pair.B (Pair.Stopped "1" 1 (Pair.Lsn 10) True False))
                assertBool "a standby, nothing declared" (Pair.memberLeftToRole (basePair Pair.B) Pair.A (Pair.Stopped "1" 1 (Pair.Lsn 10) False True))
            ]
        , testGroup
            "Pair.seedLeftToRole"
            [ testProperty "leaves a side to the role node exactly when memberLeftToRole would, and says which and what was seen" $
                forAll genDeclaration $ \(primary, mayDiscard) ->
                    forAll genObserved $ \seenA ->
                        forAll genObserved $ \seenB ->
                            let p = (basePair primary){Pair.pair_may_discard = mayDiscard}
                                expected =
                                    case [(s, o) | (s, o) <- [(Pair.A, seenA), (Pair.B, seenB)], Pair.memberLeftToRole p s o] of
                                        (x : _) -> Just x
                                        [] -> Nothing
                             in counterexample (show (primary, mayDiscard, seenA, seenB)) (Pair.seedLeftToRole p seenA seenB === expected)
            , testCase "--seed left declared through a failover: the dead machine it reads from, or the one it seeds, is the role node's; anything else still fails" $ do
                -- the failover: primary B, A's writes expendable, --seed B
                -- still declared from the pair's first pass
                let p = (basePair Pair.B){Pair.pair_may_discard = Just Pair.A, Pair.pair_seed = Just Pair.B}
                    dead = Pair.Unreachable "no route to host"
                    crashed = Pair.Stopped "1" 1 (Pair.Lsn 10) False False
                    standby = Pair.Standby "1" 1 Nothing (Just "10.0.0.1") (Pair.Lsn 10) (Pair.Lsn 10)
                    primaryB = Pair.Primary "1" 2 (Pair.Lsn 20) []
                assertEqual "A's machine dead, B still a standby" (Just (Pair.A, dead)) (Pair.seedLeftToRole p dead standby)
                assertEqual "A's cluster crashed" (Just (Pair.A, crashed)) (Pair.seedLeftToRole p crashed standby)
                assertEqual "A back as a stopped former primary, B promoted" (Just (Pair.A, crashed)) (Pair.seedLeftToRole p crashed primaryB)
                assertEqual "both serving: the seed's own failure" Nothing (Pair.seedLeftToRole p (Pair.Primary "1" 1 (Pair.Lsn 10) []) standby)
                assertEqual "the seeded side has no cluster" Nothing (Pair.seedLeftToRole p (Pair.Primary "1" 1 (Pair.Lsn 10) []) Pair.Absent)
                assertEqual "the declared primary dead is never left" Nothing (Pair.seedLeftToRole p standby dead)
                assertEqual "nothing declared expendable" Nothing (Pair.seedLeftToRole (basePair Pair.B){Pair.pair_seed = Just Pair.B} dead standby)
                -- --seed A after the failover (rebuild A from B) while A is still dead
                let reseedA = p{Pair.pair_seed = Just Pair.A}
                assertEqual "seeding the dead expendable side" (Just (Pair.A, dead)) (Pair.seedLeftToRole reseedA dead primaryB)
            ]
        , testGroup
            "the ssh stand-in"
            [ testCase "a lab login becomes podman exec of the same words; podman's own failure is ssh's 255; any other login goes to the real ssh" $
                withTempDir $ \dir -> do
                    let fake = dir </> "podman"
                        real = dir </> "real-ssh"
                        shim = dir </> "ssh"
                    writeExecutable fake "#!/bin/bash\nprintf '%s\\n' \"$@\"\n[ -n \"$FAKE_EXIT\" ] && exit \"$FAKE_EXIT\"\nexit 0\n"
                    writeExecutable real "#!/bin/bash\necho real-ssh \"$@\"\n"
                    writeExecutable shim (sshShim fake (Just real) ["lab-a", "lab'b"])
                    let script = "export LANG=C\necho \"it's\""
                    (code, out, _) <- readProcessWithExitCode shim (["-i", "/k", "-o", "IdentitiesOnly=yes", "-o", "BatchMode=yes", "root@lab-a"] <> Pair.remoteCommand (Pair.OnMember (Pair.pair_a (basePair Pair.A))) script) ""
                    assertEqual "exit" ExitSuccess code
                    assertEqual "argv" ["exec", "-i", "lab-a", "sh", "-c"] (take 5 (lines out))
                    -- the words, joined as ssh joins them, run by a shell, are the script
                    (_, ran, _) <- readProcessWithExitCode "sh" ["-c", unlines (drop 5 (lines out))] ""
                    assertEqual "what the remote shell runs" "it's\n" ran
                    (quotedCode, quotedOut, _) <- readProcessWithExitCode shim ["root@lab'b", "true"] ""
                    assertEqual "a quoted host" (ExitSuccess, ["exec", "-i", "lab'b", "sh", "-c", "true"]) (quotedCode, lines quotedOut)
                    (otherCode, otherOut, _) <- readProcessWithExitCode shim ["-o", "X=1", "root@elsewhere", "uptime"] ""
                    assertEqual "elsewhere" (ExitSuccess, "real-ssh -o X=1 root@elsewhere uptime") (otherCode, trim otherOut)
                    (downCode, _, _) <- readProcessWithExitCode "env" ["FAKE_EXIT=125", shim, "root@lab-a", "true"] ""
                    assertEqual "a stopped container" (ExitFailure 255) downCode
                    (failCode, _, _) <- readProcessWithExitCode "env" ["FAKE_EXIT=3", shim, "root@lab-a", "false"] ""
                    assertEqual "the script's own failure" (ExitFailure 3) failCode
            , testCase "without a real ssh, an unknown login is refused as unreachable" $
                withTempDir $ \dir -> do
                    let shim = dir </> "ssh"
                    writeExecutable shim (sshShim "/nonexistent/podman" Nothing ["lab-a"])
                    (code, _, err) <- readProcessWithExitCode shim ["root@elsewhere", "true"] ""
                    assertEqual "exit" (ExitFailure 255) code
                    assertBool err ("not installed" `isInfixOf` err)
            ]
        ]

basePair :: Pair.Side -> Pair.Pair
basePair primary =
    declare
        Lab
            { lab_member = \side -> Pair.Member "root" (if side == Pair.A then "10.0.0.1" else "10.0.0.2") "main" 5432 Nothing Nothing
            , lab_bouncerSsh = ("10.0.0.3", Nothing)
            , lab_knownHosts = Nothing
            , lab_bouncerAddr = "10.0.0.3"
            , lab_sh = \_ _ -> pure (ExitFailure 1, "", "")
            , lab_crashMachine = \_ -> pure ()
            , lab_restoreMachine = \_ -> pure ()
            , lab_withRest = False
            }
        primary
        Nothing
        Nothing

genDeclaration :: Gen (Pair.Side, Maybe Pair.Side)
genDeclaration = (,) <$> elements [Pair.A, Pair.B] <*> elements [Nothing, Just Pair.A, Just Pair.B]

genObserved :: Gen Pair.Observed
genObserved = do
    lsn <- Pair.Lsn <$> choose (0, 1000000)
    clean <- elements [True, False]
    standby <- elements [True, False]
    up <- elements [Nothing, Just "10.0.0.1", Just "10.0.0.2"]
    elements
        [ Pair.Unreachable "ssh: connect to host: No route to host"
        , Pair.Absent
        , Pair.Stopped "7" 1 lsn clean standby
        , Pair.Primary "7" 2 lsn []
        , Pair.Standby "7" 2 up up lsn lsn
        ]

genAttemptsOf :: Gen (Bool, [Attempt])
genAttemptsOf = do
    ok <- elements [True, False]
    as <- listOf (Attempt <$> choose (1, 100000) <*> (fromIntegral <$> (choose (0, 2000000000) :: Gen Int)) <*> pure ok)
    pure (ok, as)

-- | Disjoint, ordered outages.
genOutages :: Gen [Outage]
genOutages = sized $ \s -> do
    k <- choose (1, max 1 (min 4 s))
    lengths <- vectorOf k (choose (1, 50 :: Int))
    gaps <- vectorOf k (choose (10, 100))
    let starts = scanl1 (+) (zipWith (+) gaps (0 : lengths))
    pure [Outage (fromIntegral a) (fromIntegral (a + l)) | (a, l) <- zip starts lengths]

genAttemptsInside :: [Outage] -> Gen [Attempt]
genAttemptsInside outages = listOf $ do
    o <- elements outages
    t <- choose (o.outage_from, o.outage_to)
    n <- choose (1, 1000)
    pure (Attempt n t False)
