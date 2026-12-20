{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | T2 and T6 of @specs\/pg-patroni.md@.

* __T2__: partition the leader from the other machines (the DCS and the
  other member). The old leader __demotes itself__ while it is still cut
  off, another member leads, and at no moment do two members accept writes.
  A client loop writes through each member's own port, from the test
  process, all through the run, and records which writes were accepted.
* __T6__: create a database, a template and a clone through the routed
  endpoint (a 'Remote.routedAdmin' over 'MultiHost.leader', libpq's
  @target_session_attrs=read-write@), fail over (by T2's partition), and do
  it again. Both rounds work on the leader of the time. No admin statement
  ever ran on a replica: @log_statement = ddl@ is declared through the
  cluster-wide config node, and each member's server log, read per round,
  shows the round's DDL on the leader only, with no read-only error
  anywhere. The first round's declaration, run again after the failover,
  sends nothing.

One scenario ('t6ThenT2ThenT6'), written against "Test.PatroniFailoverSpec"'s
'Lab' plus a 'Cut' (how a member is partitioned and healed, how its
Postgres is reached over TCP, what its server log says), and run on two labs:

* __Layer 2__ ('sandboxTests'): three rootless podman containers on their
  own podman network (etcd, members @a@ and @b@), from one cached Debian
  trixie image. A partition is @nft@ /inside/ the member's container
  ('PostgresVms.partitionCommands', the rules the VM specs use), which
  rootless podman allows with @--cap-add NET_ADMIN@ since the container's
  network namespace is its own. It drops what comes from the etcd and
  other-member containers. The host's published ports still reach the
  member: the client loop and the routed admin still get through, as a
  client on another network would.
* __Layer 3__ ('vmTests'): the three-VM harness (etcd alone on guest 2,
  members on guests 1 and 3), the partition being the same @nft@ rules
  over ssh ('PostgresVms.partitionFrom'), which leave the host's own address
  open. Written; skips loudly where the Patroni rootfses do not exist.

Nothing here names a primary: the leader is read off @\/patroni@ at the
time, and the admin nodes reach "whichever member accepts writes" through
libpq.

'tests' is Layer 0: the dual-write verdict ('dualWrites'), the demotion
verdict ('t2Problems') and the per-round log verdict ('ddlProblems'), as unit
cases and QuickCheck properties.
-}
module Test.PatroniPartitionSpec (
    tests,
    sandboxTests,
    vmTests,
    Attempt (..),
    dualWrites,
    acceptedSpans,
    t2Problems,
    ddlProblems,
    isAdminLine,
    isReadOnlyError,

    -- * Shared with "Test.PatroniHaproxyPartitionSpec"
    Cut (..),
    SandboxLab (..),
    withSandboxLab,
    sandboxContainerfile,
    buildImage,
    superuserPassword,
    withLabContainer,
    addressOf,
) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (withAsync, wait)
import Control.Exception (SomeException, bracket, finally, try)
import Control.Monad (forM, forM_, unless, void, when)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.List (find, nub, sortOn, tails)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (UTCTime (..), addUTCTime, diffUTCTime, fromGregorian, getCurrentTime)
import System.Environment (getEnvironment)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
import System.Process (CreateProcess (..), proc, readCreateProcessWithExitCode, readProcessWithExitCode)
import Test.QuickCheck (Gen, chooseInt, counterexample, elements, forAll, listOf, shuffle, sublistOf, (===))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)
import Test.Tasty.QuickCheck (testProperty)

import Salmon.Actions.UpDown (CheckResult (..))
import Salmon.Builtin.Extension
import qualified Salmon.Builtin.Nodes.Patroni as Patroni
import Salmon.Builtin.Nodes.Patroni.ClusterConfig (ClusterConfig (..), Setting, clusterConfig, parameter)
import Salmon.Builtin.Nodes.Patroni.RollingMaintenance (RollingMaintenance (..))
import qualified Salmon.Builtin.Nodes.Podman as Podman
import qualified Salmon.Builtin.Nodes.Postgres as Postgres
import qualified Salmon.Builtin.Nodes.Postgres.MultiHost as MultiHost
import qualified Salmon.Builtin.Nodes.Postgres.Remote as Remote
import Salmon.Op.Actions (Act (..), Actions (..))
import Salmon.Op.OpGraph (OpGraph (..))
import Salmon.Op.Track (Track (..))
import Salmon.Reporter (silent)
import qualified SreBox.PostgresTemplate as PGTemplate

import Test.Harness
import Test.PatroniFailoverSpec (
    Lab (..),
    LabMember (..),
    MemberObservation (..),
    Observation (..),
    awaitHealthy,
    awaitObservation,
    awaitQuery,
    isLeaderRole,
    leaders,
    observe,
    sandboxMember,
    secretsFragment,
    t1Problems,
    withVmLab,
 )
import Test.PatroniVms (patroniAddrs)
import Test.PostgresVms (healPartition, partitionCommands, partitionFrom)

-------------------------------------------------------------------------------
-- What T2 and T6 make of what was seen (pure)

{- | One write of the client loop: which member's own port it went to, when
it was sent and when its answer came back (the test process's clock), and
whether the member committed it.
-}
data Attempt = Attempt
    { at_member :: Text
    , at_sent :: UTCTime
    , at_done :: UTCTime
    , at_accepted :: Bool
    }
    deriving (Eq, Show)

{- | Each member that accepted any write, and the span from sending its first
accepted write to the answer to its last: the period in which it is known to
have accepted writes.
-}
acceptedSpans :: [Attempt] -> [(Text, (UTCTime, UTCTime))]
acceptedSpans as =
    [ (m, (minimum (at_sent <$> mine), maximum (at_done <$> mine)))
    | m <- nub (at_member <$> accepted)
    , let mine = filter ((== m) . at_member) accepted
    ]
  where
    accepted = filter at_accepted as

{- | T2's verdict on the client loop's log: every pair of members whose
accepted-write spans overlap, one line each. Empty means no two members
accepted writes at once.

This reads each member's accepted writes as /one/ period of leadership, which
is what a run with one leadership change is. A member that led, lost the lead
and led again would have its two periods joined, so a scenario with a
failback needs its log cut at the failback before it is judged.

An overlap is judged on the client's clock, conservatively: a write is known
to have been committed somewhere between its sending and its answer, so two
spans that touch at all are reported, even where the servers' order was
the right one. Patroni leaves seconds between the old leader's demotion and
the new one's promotion (its @retry_timeout@ ends before the @ttl@ does), so
the margin costs nothing here.
-}
dualWrites :: [Attempt] -> [Text]
dualWrites as =
    [ x <> " and " <> y <> " both accepted writes: " <> x <> " from " <> showT s1 <> " to " <> showT e1 <> ", " <> y <> " from " <> showT s2 <> " to " <> showT e2
    | ((x, (s1, e1)) : rest) <- tails (sortOn fst (acceptedSpans as))
    , (y, (s2, e2)) <- rest
    , s1 <= e2 && s2 <= e1
    ]

{- | T2's verdict on one observation taken while the old leader is still cut
off: it no longer leads (it demoted itself, nobody told it to), and exactly
one other member does. Empty means T2's demotion holds.
-}
t2Problems :: Text -> Observation -> [Text]
t2Problems old o =
    [ "expected exactly one leader, saw " <> showT ls | length ls /= 1
    ]
        <> ["the partitioned leader " <> old <> " still leads" | old `elem` ls]
        <> case find ((== old) . mo_name) o.obs_members of
            Nothing -> ["the partitioned leader " <> old <> " is not observed at all"]
            Just m -> case m.mo_role of
                Nothing -> ["the partitioned leader " <> old <> " does not say what it is"]
                -- a leader role is already counted among the leaders above
                Just _ -> []
  where
    ls = leaders o

-- | A statement line of the server log that a T6 round sent: every name it creates starts with @t6_@.
isAdminLine :: Text -> Bool
isAdminLine l = "statement:" `Text.isInfixOf` l && "t6_" `Text.isInfixOf` l

-- | A statement refused because the server was read-only: a replica asked to write.
isReadOnlyError :: Text -> Bool
isReadOnlyError l = "read-only transaction" `Text.isInfixOf` l || "recovery is in progress" `Text.isInfixOf` l

{- | T6's verdict on one round: the leader of the time, the statements it
must have logged, the names nothing may touch in this round (an earlier
round's, already in place), and each member's server-log lines written during
the round. Every admin statement on another member, every read-only error
anywhere, an expected statement the leader never logged, and a statement on a
name that should have been left alone are one line each. Empty means T6 holds
for the round.
-}
ddlProblems :: Text -> [Text] -> [Text] -> [(Text, [Text])] -> [Text]
ddlProblems leader expected untouched logs =
    [ m <> ", not the leader, ran: " <> l | (m, ls) <- logs, m /= leader, l <- ls, isAdminLine l
    ]
        <> [m <> " refused a write: " <> l | (m, ls) <- logs, l <- ls, isReadOnlyError l]
        <> ["the leader " <> leader <> " never ran " <> e | e <- expected, not (any (e `Text.isInfixOf`) leaderLines)]
        <> [ "the leader " <> leader <> " ran a statement on " <> n <> ", which was already in place: " <> l
           | n <- untouched
           , l <- leaderLines
           , isAdminLine l
           , Postgres.quoteIdent n `Text.isInfixOf` l
           ]
  where
    leaderLines = concat [ls | (m, ls) <- logs, m == leader]

showT :: (Show a) => a -> Text
showT = Text.pack . show

-------------------------------------------------------------------------------
-- Layer 0

t0 :: UTCTime
t0 = UTCTime (fromGregorian 2026 12 19) 0

at :: Double -> UTCTime
at s = addUTCTime (realToFrac s) t0

{- | A run with sequential leadership: each member in turn leads for a
while, then a gap with no leader, and the next one leads. Every member gets
writes all along; only the leader of the moment accepts them.
-}
genSequentialRun :: Gen [Attempt]
genSequentialRun = do
    order <- elements [["a", "b"], ["b", "a"], ["n1", "n3"], ["a", "b", "c"]]
    periods <- forM order $ \m -> (,) m <$> chooseInt (1, 20)
    gaps <- forM order $ const (chooseInt (1, 5))
    let starts = scanl (+) 0 [d + g | ((_, d), g) <- zip periods gaps]
        windows = [(m, fromIntegral s, fromIntegral (s + d)) | ((m, d), s) <- zip periods starts]
        end = last starts
    concat <$> forM [0 .. end * 2] (\tick -> do
        let t = fromIntegral tick / 2 :: Double
        forM order $ \m -> do
            let leading = any (\(m', s, e) -> m' == m && s <= t && t + 0.2 <= e) windows
            pure (Attempt m (at t) (at (t + 0.2)) leading))

-- | The same run with one accepted write of another member placed inside the leader's span.
genOverlap :: Gen ([Attempt], Text, Text)
genOverlap = do
    run <- genSequentialRun `suchThatNonTrivial` (\r -> length (acceptedSpans r) >= 2)
    let spans = acceptedSpans run
    (x, (s, e)) <- elements spans
    y <- elements [m | (m, _) <- spans, m /= x]
    let mid = addUTCTime (diffUTCTime e s / 2) s
    pure (Attempt y mid (addUTCTime 0.1 mid) True : run, x, y)
  where
    suchThatNonTrivial g p = g >>= \r -> if p r then pure r else suchThatNonTrivial g p

line :: Text -> Text
line s = "2026-12-19 10:00:00.000 UTC [42] LOG:  statement: " <> s

tests :: TestTree
tests =
    testGroup
        "Patroni T2/T6: verdicts on writes, roles and server logs"
        [ testGroup
            "T2: no two members accept writes at once"
            [ testProperty "a run whose leaders follow one another has no dual write" $
                forAll genSequentialRun $ \r -> dualWrites r === []
            , testProperty "the order the attempts are logged in does not matter" $
                forAll genSequentialRun $ \r -> forAll (shuffle r) $ \r' -> dualWrites r' === dualWrites r
            , testProperty "one accepted write of another member inside a leader's span is reported, naming both" $
                -- the stray write may stretch its member's span over a third member's too: one line at least
                forAll genOverlap $ \(r, x, y) ->
                    let ds = dualWrites r
                     in counterexample (show ds) $
                            any (\d -> x `Text.isInfixOf` d && y `Text.isInfixOf` d) ds
            , testProperty "refused writes never count, whenever they were sent" $
                forAll genSequentialRun $ \r -> forAll (sublistOf r) $ \extra ->
                    dualWrites (r <> [w{at_member = "z", at_accepted = False} | w <- extra]) === []
            , testCase "two spans that only touch are reported: the client cannot order them" $
                assertEqual
                    ""
                    1
                    (length (dualWrites [Attempt "a" (at 0) (at 1) True, Attempt "b" (at 1) (at 2) True]))
            , testCase "the spans run from the first sending to the last answer" $
                assertEqual
                    ""
                    [("a", (at 0, at 3.5))]
                    (acceptedSpans [Attempt "a" (at 0) (at 0.5) True, Attempt "a" (at 3) (at 3.5) True, Attempt "a" (at 9) (at 9.5) False])
            ]
        , testGroup
            "T2: the partitioned leader demotes itself"
            [ testCase "demoted, the other member leads: holds" $
                assertEqual "" [] (t2Problems "a" (Observation [member "a" "replica", member "b" "primary"] Nothing))
            , testCase "Patroni's word for a demoted member is not judged, as long as it does not lead" $
                assertEqual "" [] (t2Problems "a" (Observation [member "a" "demoted", member "b" "primary"] Nothing))
            , testCase "still leading, alone or beside the new one" $ do
                assertBool "alone" (not (null (t2Problems "a" (Observation [member "a" "primary", member "b" "replica"] Nothing))))
                assertBool "beside" (not (null (t2Problems "a" (Observation [member "a" "primary", member "b" "primary"] Nothing))))
            , testCase "nobody leads yet" $
                assertEqual "" ["expected exactly one leader, saw []"] (t2Problems "a" (Observation [member "a" "replica", member "b" "replica"] Nothing))
            , testCase "a partitioned leader that does not answer has not been seen to demote" $
                assertBool "" (not (null (t2Problems "a" (Observation [MemberObservation "a" Nothing Nothing Nothing Nothing, member "b" "primary"] Nothing))))
            , testProperty "holds exactly when one member leads, not the old one, and the old one says it does not" $
                forAll (forM ["a", "b", "c"] (\n -> MemberObservation n <$> elements [Nothing, Just "primary", Just "leader", Just "replica", Just "demoted", Just "stopped"] <*> pure Nothing <*> pure Nothing <*> pure Nothing)) $ \ms ->
                    let o = Observation ms Nothing
                        oldRole = find ((== "a") . mo_name) ms >>= mo_role
                        expected = length (leaders o) == 1 && "a" `notElem` leaders o && maybe False (not . isLeaderRole) oldRole
                     in null (t2Problems "a" o) === expected
            ]
        , testGroup
            "T6: admin statements only ever reach the leader"
            [ testCase "the round's statements on the leader, nothing elsewhere: holds" $
                assertEqual
                    ""
                    []
                    ( ddlProblems
                        "a"
                        ["CREATE DATABASE \"t6_db_1\""]
                        []
                        [("a", [line "CREATE DATABASE \"t6_db_1\""]), ("b", ["LOG:  checkpoint starting: time"])]
                    )
            , testCase "a statement on a replica, and a read-only refusal, are each named" $
                assertEqual
                    ""
                    [ "b, not the leader, ran: " <> line "CREATE DATABASE \"t6_db_1\""
                    , "b refused a write: ERROR:  cannot execute CREATE DATABASE in a read-only transaction"
                    ]
                    ( ddlProblems
                        "a"
                        ["CREATE DATABASE \"t6_db_1\""]
                        []
                        [ ("a", [line "CREATE DATABASE \"t6_db_1\""])
                        , ("b", [line "CREATE DATABASE \"t6_db_1\"", "ERROR:  cannot execute CREATE DATABASE in a read-only transaction"])
                        ]
                    )
            , testCase "a statement the leader never logged means the round did not run where it should" $
                assertEqual "" ["the leader b never ran CREATE DATABASE \"t6_db_2\""] (ddlProblems "b" ["CREATE DATABASE \"t6_db_2\""] [] [("a", []), ("b", [])])
            , testCase "an earlier round's names, already in place, are left alone" $
                assertEqual
                    ""
                    ["the leader b ran a statement on t6_db_1, which was already in place: " <> line "CREATE DATABASE \"t6_db_1\""]
                    (ddlProblems "b" [] ["t6_db_1"] [("b", [line "CREATE DATABASE \"t6_db_1\""])])
            , testProperty "any admin line moved from the leader to another member is reported, naming that member" $
                forAll (elements ["a", "b", "c"]) $ \other -> forAll (listOf (elements ["t6_db_1", "t6_tpl_1", "t6_clone_1"])) $ \ns ->
                    let stmts = [line ("CREATE DATABASE " <> Postgres.quoteIdent n) | n <- ns]
                        leader = if other == "a" then "b" else "a"
                        ps = ddlProblems leader [] [] [(leader, []), (other, stmts)]
                     in length ps === length stmts
            , testCase "the log words are what PostgreSQL writes" $ do
                assertBool "statement" (isAdminLine (line "COMMENT ON DATABASE \"t6_clone_1\" IS 'salmon-clone:t6_tpl_1'"))
                assertBool "not ours" (not (isAdminLine (line "CREATE TABLE t2_writes (via text)")))
                assertBool "read-only" (isReadOnlyError "ERROR:  cannot execute CREATE DATABASE in a read-only transaction")
                assertBool "standby" (isReadOnlyError "ERROR:  cannot execute pg_create_restore_point() during recovery: recovery is in progress")
            ]
        ]
  where
    member n r = MemberObservation n (Just r) (Just "t0") (Just "42") (Just "abc 1")

-------------------------------------------------------------------------------
-- The scenario, on any lab

-- | What T2 and T6 need of a lab beyond "Test.PatroniFailoverSpec"'s 'Lab'.
data Cut = Cut
    { cut_partition :: Text -> IO ()
    -- ^ cut the named member off from the DCS and the other members, not from the test process
    , cut_heal :: Text -> IO ()
    , cut_server :: Text -> Postgres.Server
    -- ^ the member's Postgres, over TCP, from the test process
    , cut_log :: Text -> IO [Text]
    -- ^ every line its server has logged so far, oldest first
    }

-- | The test-only superuser password of 'secretsFragment'.
superuserPassword :: String
superuserPassword = "not-a-secret-1"

-- | The controller: a reload-only parameter as in T1/T3, and the statement log T6 reads.
controller :: [(Text, Text)] -> ClusterConfig
controller members = ClusterConfig declared (RollingMaintenance "demo" members Nothing Nothing 180)
  where
    declared :: [Setting]
    declared = [parameter "work_mem" "8MB", parameter "log_statement" "ddl"]

ext :: Op -> Extension
ext o = case o.node of
    Actions a -> a.extension
    Actionless -> error "no actions"

-- | One round of T6: a database, a template and a clone of it, all through the routed admin.
round6 :: Remote.Admin -> Int -> Op
round6 a k =
    op ("t6-round-" <> showT k) (deps [db, clone]) id
  where
    db = Remote.remoteDatabase silent ignoreTrack a (Postgres.Database (t6Db k))
    tpl = PGTemplate.remoteTemplate silent ignoreTrack a (PGTemplate.Template (t6Tpl k) "t6-inputs") realNoop
    clone = Remote.remoteCloneDatabase silent ignoreTrack a (Track (const tpl)) Postgres.Retain (Postgres.Clone (t6Clone k) (t6Tpl k) Nothing)

t6Db, t6Tpl, t6Clone :: Int -> Text
t6Db k = "t6_db_" <> showT k
t6Tpl k = "t6_tpl_" <> showT k
t6Clone k = "t6_clone_" <> showT k

t6Names :: Int -> [Text]
t6Names k = [t6Db k, t6Tpl k, t6Clone k]

-- | What the leader must log for round @k@ to have run there.
t6Expected :: Int -> [Text]
t6Expected k =
    [ "CREATE DATABASE " <> Postgres.quoteIdent (t6Db k)
    , "CREATE DATABASE " <> Postgres.quoteIdent (t6Tpl k)
    , "CREATE DATABASE " <> Postgres.quoteIdent (t6Clone k) <> " TEMPLATE " <> Postgres.quoteIdent (t6Tpl k)
    ]

-- | Runs the rounds' graphs up, and judges what every member logged meanwhile.
runRounds :: Lab -> Cut -> Remote.Admin -> Text -> [Int] -> Int -> IO ()
runRounds lab cut a leader rounds new = do
    let names = Patroni.pat_name . lm_config <$> lab.lab_members
    offsets <- forM names $ \n -> (,) n . length <$> cut.cut_log n
    forM_ rounds $ \k -> do
        ok <- runUp (round6 a k)
        unless ok $ lab.lab_logs >>= \l -> assertFailure ("T6 round " <> show k <> " through the routed admin failed\n" <> l)
        forM_ (t6Names k) $ \n ->
            Remote.existsCheck a (Remote.databaseExistsSql n) n >>= assertEqual ("T6: " <> Text.unpack n <> " is there") Success
    -- the server writes its log asynchronously to the statement
    threadDelay 2000000
    logs <- forM offsets $ \(n, off) -> (,) n . drop off <$> cut.cut_log n
    let problems = ddlProblems leader (t6Expected new) (concatMap t6Names (filter (/= new) rounds)) logs
    unless (null problems) $
        assertFailure ("T6: " <> Text.unpack (Text.unlines problems) <> "\nthe logs:\n" <> show logs)
    -- and what the leader made reached every member
    forM_ names $ \n -> forM_ (concatMap t6Names rounds) $ \d ->
        awaitQuery lab n ("SELECT count(*) FROM pg_database WHERE datname = '" <> Text.unpack d <> "'") "1"

-- | The client loop's one write to one member, over TCP, as a fresh session.
writeOnce :: Cut -> Text -> IO Attempt
writeOnce cut n = do
    env <- getEnvironment
    let s = cut.cut_server n
        conninfo = "host=" <> Text.unpack s.serverHost <> " port=" <> show s.serverPort <> " user=postgres dbname=postgres connect_timeout=2"
        p =
            (proc "timeout" ["5", "psql", "-X", "-w", "-qtA", "-v", "ON_ERROR_STOP=1", "-d", conninfo, "-c", "INSERT INTO t2_writes (via) VALUES ('" <> Text.unpack n <> "')"])
                { env = Just (("PGPASSWORD", superuserPassword) : ("PGOPTIONS", "-c statement_timeout=3000") : filter ((`notElem` ["PGPASSWORD", "PGOPTIONS"]) . fst) env)
                }
    sent <- getCurrentTime
    (code, _, _) <- readCreateProcessWithExitCode p ""
    done <- getCurrentTime
    pure (Attempt n sent done (code == ExitSuccess))

-- | Writes to every member, each in its own loop, until the flag is set.
writers :: Cut -> [Text] -> IORef Bool -> IORef [Attempt] -> IO ()
writers cut names stop logRef = go names
  where
    go [] = pure ()
    go (n : rest) = withAsync (loop n) $ \w -> go rest >> wait w
    loop n = do
        a <- writeOnce cut n
        atomicModifyIORef' logRef (\as -> (a : as, ()))
        done <- readIORef stop
        unless done (threadDelay 200000 >> loop n)

{- | T6 on the leader, then T2 (the partition is the failover), then T6 on
the new leader, on a lab whose members are already up and replicating.
-}
t6ThenT2ThenT6 :: Lab -> Cut -> FilePath -> IO ()
t6ThenT2ThenT6 lab cut tmp = do
    let ms = lab.lab_members
        names = Patroni.pat_name . lm_config <$> ms
        ctl = controller [(m.lm_config.pat_name, m.lm_rest) | m <- ms]
        adminPass = tmp </> "admin.pass"
        servers = cut.cut_server <$> names
        admin = Remote.routedAdmin (MultiHost.leader servers) (Postgres.ConnString (head servers) (Postgres.User "postgres") adminPass (Postgres.Database "postgres"))
    writeFile adminPass superuserPassword

    ok0 <- runUp (clusterConfig ctl)
    unless ok0 $ lab.lab_logs >>= \l -> assertFailure ("the controller's run up failed\n" <> l)
    assertEqual "controller check" Success =<< (ext (clusterConfig ctl)).check

    (before, _) <- awaitObservation lab "one leader, every other member a replica" 120 $ \o ->
        length (leaders o) == 1 && all (\m -> m.mo_role /= Nothing) o.obs_members
    let old = head (leaders before)
        survivors = filter (/= old) names
    -- @log_statement@ is a reload: wait until every member has it
    forM_ names $ \n -> awaitQuery lab n "SHOW log_statement" "ddl"

    -- T6, first round, on whichever member leads
    runRounds lab cut admin old [1] 1

    -- T2: the client loop on every member's own port, then the partition
    void $ lab.lab_psql old "CREATE TABLE IF NOT EXISTS t2_writes (via text, at timestamptz DEFAULT clock_timestamp())"
    forM_ survivors $ \n -> awaitQuery lab n "SELECT count(*) FROM pg_class WHERE relname = 't2_writes'" "1"
    stop <- newIORef False
    logRef <- newIORef []
    (cutAt, promotedAt, new, demotion) <- withAsync (writers cut names stop logRef) $ \w -> do
        let finish = atomicModifyIORef' stop (const (True, ()))
        r <- (`finally` finish) $ do
            threadDelay 3000000
            cutAt <- getCurrentTime
            cut.cut_partition old
            -- the lease expires within ttl of its last renewal (at most a loop_wait before the cut) and the
            -- other member acts on its next loop: 40s. One observation then takes up to ten seconds more, since
            -- the cut member's REST API waits on the DCS (52s seen, for a first accepted write at 43s): 75
            (promoted, promotedAt) <- awaitObservation lab "another member leading" 75 $ \o -> any (/= old) (leaders o)
            {- The old leader stops taking writes before that (Patroni shuts its Postgres down once it cannot
            reach the DCS), but its /patroni says "primary" until that shutdown is over. Still partitioned, it
            must come to say it does not lead. The client keeps writing meanwhile; the verdict on the writes
            is given whether or not this holds. -}
            demotion <- try (awaitObservation lab "the partitioned leader saying it no longer leads" 120 (null . t2Problems old))
            threadDelay 5000000
            pure (cutAt, promotedAt, head (filter (/= old) (leaders promoted)), demotion)
        wait w
        pure r
    attempts <- readIORef logRef
    let seconds a b = realToFrac (diffUTCTime a b) :: Double
        acceptedBy n p = [a | a <- attempts, a.at_member == n, a.at_accepted, p a]
        refusedBy n p = [a | a <- attempts, a.at_member == n, not a.at_accepted, p a]
    hPutStrLn stderr $
        "NOTE: " <> Text.unpack new <> " leads " <> show (seconds promotedAt cutAt) <> "s after " <> Text.unpack old <> " was cut off; "
            <> Text.unpack old
            <> either (\(_ :: SomeException) -> " never said it stopped leading") (\(_, t) -> " says it no longer leads " <> show (seconds t cutAt) <> "s after") demotion
            <> "; its last accepted write was answered "
            <> show [seconds (maximum (at_done <$> acc)) cutAt | let acc = acceptedBy old (const True), not (null acc)]
            <> "s after, its first refusal after the cut "
            <> show [seconds (minimum (at_sent <$> ref)) cutAt | let ref = refusedBy old ((> cutAt) . at_sent), not (null ref)]
            <> "s after; "
            <> show (length attempts)
            <> " writes attempted, spans accepted: "
            <> show [(n, (seconds s cutAt, seconds e cutAt)) | (n, (s, e)) <- acceptedSpans attempts]
    assertBool "the client loop reached the old leader before the cut" (not (null (acceptedBy old ((< cutAt) . at_done))))
    assertBool "the client loop reached the new leader after the failover" (not (null (acceptedBy new ((> promotedAt) . at_sent))))
    assertEqual "T2: no two members accepted writes at once" [] (dualWrites attempts)
    assertBool "T2: the old leader accepted nothing sent after the new one was seen to lead" (null (acceptedBy old ((> promotedAt) . at_sent)))
    case demotion of
        Left e -> assertFailure ("T2: the partitioned leader took writes no more, but did not demote: " <> show e)
        Right (o, _) -> assertEqual "T2" [] (t2Problems old o)

    -- heal: the old leader rejoins as a replica of the new one, with what the new one accepted
    cut.cut_heal old
    (rejoined, _) <- awaitObservation lab "the old leader back as a replica" 180 (null . t1Problems old)
    assertEqual "after the heal" [] (t1Problems old rejoined)
    newCount <- lab.lab_psql new "SELECT count(*) FROM t2_writes"
    case newCount of
        Just c -> awaitQuery lab old "SELECT count(*) FROM t2_writes" c
        Nothing -> assertFailure "the new leader does not answer"

    -- T6, second round, on the new leader; the first round's declaration is run again beside it
    when (new == old) $ assertFailure "no failover happened"
    runRounds lab cut admin new [1, 2] 2
    forM_ ms $ \m -> awaitHealthy lab m

-------------------------------------------------------------------------------
-- Layer 2: three containers on their own podman network

sandboxTests :: TestTree
sandboxTests =
    testGroup
        "Patroni T2/T6 (Layer 2, etcd and two Patroni members in three podman containers)"
        [ testCase "T6 on the leader; T2: partition it, it demotes itself, no dual writes, it rejoins; T6 on the new leader" sandboxScenario
        ]

imageTag :: String
imageTag = "localhost/salmon-test-patroni-lab:1"

-- | The lab's image, given the Debian packages to add to Patroni's, etcd's and PostgreSQL's.
sandboxContainerfile :: [String] -> String
sandboxContainerfile extra =
    unlines
        [ "FROM docker.io/library/debian:trixie"
        , "RUN apt-get update && DEBIAN_FRONTEND=noninteractive apt-get install -y --no-install-recommends postgresql postgresql-client patroni python3-etcd etcd-server curl procps nftables iproute2 ca-certificates" <> concatMap (' ' :) extra <> " && apt-get clean && pg_dropcluster --stop $(ls /usr/lib/postgresql | sort -n | tail -n1) main"
        ]

-- | The image, built (or found in podman's cache). Left in the cache afterwards, like the other podman specs' images.
withImage :: (String -> IO a) -> IO a
withImage act = buildImage imageTag (sandboxContainerfile []) >> act imageTag

-- | Builds a tagged image from a Containerfile's text (podman's cache makes a second build instant).
buildImage :: String -> String -> IO ()
buildImage tag file = withTempDir $ \dir -> do
    writeFile (dir </> "Containerfile") file
    (code, out, err) <- readProcessWithExitCode "podman" ["build", "-q", "-t", tag, "-f", dir </> "Containerfile", dir] ""
    unless (code == ExitSuccess) $ assertFailure ("podman build failed:\n" <> out <> err)

podman :: [String] -> IO (ExitCode, String, String)
podman args = readProcessWithExitCode "podman" args ""

withNetwork :: String -> IO a -> IO a
withNetwork net act =
    bracket
        (podman ["network", "create", net] >>= \(code, _, err) -> unless (code == ExitSuccess) (assertFailure ("podman network create: " <> err)))
        (const (void (podman ["network", "rm", "-f", net])))
        (const act)

-- | A container doing nothing on the network, allowed its own firewall, with the given host ports published and an init that reaps.
withLabContainer :: String -> String -> String -> [(Text, Int)] -> IO a -> IO a
withLabContainer img net name ports act =
    bracket start (const (void (podman ["rm", "-f", "-t", "0", name]))) (const act)
  where
    start = do
        (code, _, err) <-
            podman $
                -- --init: Patroni starts the postmaster detached, so PID 1 inherits it and must reap it; a
                -- `sleep` as PID 1 leaves it a zombie that Patroni's stop waits on forever
                ["run", "-d", "--init", "--name", name, "--network", net, "--cap-add", "NET_ADMIN"]
                    <> concat [["-p", "127.0.0.1:" <> Text.unpack h <> ":" <> show g] | (h, g) <- ports]
                    <> [img, "sleep", "infinity"]
        unless (code == ExitSuccess) $ assertFailure ("podman run " <> name <> ": " <> err)

addressOf :: String -> String -> IO Text
addressOf net name = do
    (code, out, err) <- podman ["inspect", "-f", "{{(index .NetworkSettings.Networks \"" <> net <> "\").IPAddress}}", name]
    let addr = Text.strip (Text.pack out)
    when (code /= ExitSuccess || Text.null addr) $ assertFailure ("no address for " <> name <> ": " <> err)
    pure addr

sandboxScenario :: IO ()
sandboxScenario = requireExecutable "podman" $ requireExecutable "psql" $ withImage $ \img -> withTempDir $ \tmp ->
    withSandboxLab img $ \sl -> t6ThenT2ThenT6 sl.sl_lab sl.sl_cut tmp

-- | The Layer 2 lab, both members laid and healthy, handed to a scenario.
data SandboxLab = SandboxLab
    { sl_lab :: Lab
    , sl_cut :: Cut
    -- ^ the partition drops only what comes from the etcd and other-member containers
    , sl_image :: String
    , sl_network :: String
    -- ^ the lab's own podman network, for a scenario's extra containers
    , sl_base :: String
    -- ^ the containers' name prefix, for a scenario's extra containers
    , sl_address :: Text -> Text
    -- ^ a member's address on that network
    , sl_dcs_address :: Text
    -- ^ the etcd container's address on that network
    , sl_exec :: Text -> [String] -> IO (ExitCode, String, String)
    -- ^ a command, as root, in the named member's container
    }

{- | Three containers from the given image on their own podman network (etcd,
members @a@ and @b@, each member's REST API and Postgres published on host
ports), the DCS started and both members laid and healthy. Everything is
removed afterwards.
-}
withSandboxLab :: String -> (SandboxLab -> IO a) -> IO a
withSandboxLab img scenario = do
    base <- Text.unpack . Podman.getContainerName <$> freshContainerName
    restA <- freeTcpPort
    pgA <- freeTcpPort
    restB <- freeTcpPort
    pgB <- freeTcpPort
    let net = base <> "-t2"
        cE = base <> "-etcd"
        cA = base <> "-a"
        cB = base <> "-b"
    withNetwork net $
        withLabContainer img net cE [] $
            withLabContainer img net cA [(restA, 8008), (pgA, 5432)] $
                withLabContainer img net cB [(restB, 8008), (pgB, 5432)] $ do
                    ipE <- addressOf net cE
                    ipA <- addressOf net cA
                    ipB <- addressOf net cB
                    let exec c user args = podman (["exec", "-i", "--user", user, c] <> args)
                        sh c user script = do
                            (code, out, err) <- exec c user ["bash", "-c", script]
                            unless (code == ExitSuccess) $ assertFailure (c <> ": " <> script <> " failed:\n" <> out <> "\n" <> err)
                            pure out
                        write c path contents = do
                            (code, _, err) <- readProcessWithExitCode "podman" ["exec", "-i", c, "bash", "-c", "cat > " <> path] contents
                            unless (code == ExitSuccess) $ assertFailure ("writing " <> path <> " in " <> c <> " failed: " <> err)
                        containerOf n = if n == "a" then cA else cB
                        ipOf n = if n == "a" then ipA else ipB
                    version <- Text.pack . head . lines <$> sh cA "root" "ls /usr/lib/postgresql | sort -n | tail -n1"
                    let memberAt n ip hostRest =
                            LabMember
                                ( (sandboxMember (Text.unpack n) 5432 8008 version)
                                    { Patroni.pat_etcd_hosts = [ipE <> ":2379"]
                                    , Patroni.pat_rest_connect_address = ip <> ":8008"
                                    , Patroni.pat_pg_listen = "0.0.0.0:5432"
                                    , Patroni.pat_pg_connect_address = ip <> ":5432"
                                    , Patroni.pat_pg_hba =
                                        [ "local all all peer"
                                        , "host all all 0.0.0.0/0 scram-sha-256"
                                        , "host replication replicator 0.0.0.0/0 scram-sha-256"
                                        ]
                                    }
                                )
                                ("127.0.0.1:" <> hostRest)
                        a = memberAt "a" ipA restA
                        b = memberAt "b" ipB restB
                        logOf n = "/tmp/patroni-" <> Text.unpack n <> ".log"
                        lay :: LabMember -> IO ()
                        lay m = do
                            let c = m.lm_config
                                ct = containerOf c.pat_name
                            _ <- sh ct "root" ("mkdir -p " <> c.pat_config_dir <> " " <> Patroni.pgConfigDir c <> " && touch " <> Patroni.pgConfigDir c <> "/postgresql.conf && chown -R postgres " <> c.pat_config_dir <> " " <> Patroni.pgConfigDir c)
                            write ct (Patroni.patroniFile c) (Text.unpack (Patroni.renderPatroni c))
                            write ct c.pat_secrets_file secretsFragment
                            void (sh ct "root" ("chown postgres " <> Patroni.patroniFile c <> " " <> c.pat_secrets_file <> " && chmod 0600 " <> c.pat_secrets_file))
                            void (sh ct "postgres" ("nohup /usr/bin/patroni " <> c.pat_config_dir <> " > " <> logOf c.pat_name <> " 2>&1 &"))
                        lab =
                            Lab
                                { lab_members = [a, b]
                                , lab_shell = \n script -> sh (containerOf n) "root" script
                                , lab_psql = \n q -> do
                                    (code, out, _) <- exec (containerOf n) "postgres" ["psql", "-X", "-p", "5432", "-tAc", q]
                                    pure (if code == ExitSuccess then Just (lastLine out) else Nothing)
                                , lab_kill = \_ -> assertFailure "T2 partitions, it does not kill"
                                , lab_revive = \_ -> assertFailure "T2 partitions, it does not kill"
                                , lab_logs = do
                                    outs <- forM [("a", cA), ("b", cB)] $ \(n, c) -> do
                                        -- Patroni's and Postgres's own lines, not the REST API's tracebacks nor refused sessions
                                        (_, out, _) <- exec c "root" ["bash", "-c", "grep -E '^[0-9]{4}-' " <> logOf n <> " | grep -vE 'shutting down|read-only transaction|STATEMENT:  INSERT' | tail -n 60; ps -eo pid,stat,etime,args | grep '[p]ostgres'"]
                                        pure ("--- " <> c <> "\n" <> out)
                                    (_, e, _) <- exec cE "root" ["bash", "-c", "tail -n 10 /tmp/etcd.log"]
                                    pure (unlines outs <> "--- etcd\n" <> e)
                                }
                        cut =
                            Cut
                                { cut_partition = \n -> do
                                    let others = [ipE] <> [ipOf o | o <- ["a", "b"], o /= n]
                                    forM_ (partitionCommands others) $ \argv -> do
                                        (code, out, err) <- exec (containerOf n) "root" argv
                                        unless (code == ExitSuccess) $ assertFailure ("partitioning " <> Text.unpack n <> ": " <> unwords argv <> "\n" <> out <> err)
                                , cut_heal = \n -> void (exec (containerOf n) "root" ["nft", "delete", "table", "inet", "salmon_test_partition"])
                                , cut_server = \n -> Postgres.Server "127.0.0.1" (read (Text.unpack (if n == "a" then pgA else pgB)))
                                , cut_log = \n -> do
                                    (_, out, _) <- exec (containerOf n) "root" ["cat", logOf n]
                                    pure (Text.lines (Text.pack out))
                                }
                    -- the DCS, alone in its container
                    _ <-
                        sh cE "root" . unwords $
                            [ "mkdir -p /var/lib/etcd-test &&"
                            , "nohup etcd --name t2 --data-dir /var/lib/etcd-test"
                            , "--listen-peer-urls http://127.0.0.1:2380 --initial-advertise-peer-urls http://127.0.0.1:2380"
                            , "--initial-cluster t2=http://127.0.0.1:2380"
                            , "--listen-client-urls http://0.0.0.0:2379 --advertise-client-urls http://" <> Text.unpack ipE <> ":2379"
                            , "> /tmp/etcd.log 2>&1 &"
                            ]
                    lay a
                    awaitHealthy lab a
                    lay b
                    awaitHealthy lab b
                    scenario (SandboxLab lab cut img net base ipOf ipE (\n -> exec (containerOf n) "root"))
  where
    lastLine out = case reverse (filter (not . null) (lines out)) of
        (l : _) -> l
        [] -> ""

-------------------------------------------------------------------------------
-- Layer 3: the three-VM harness

vmTests :: TestTree
vmTests =
    testGroup
        "Patroni T2/T6 (Layer 3, three guests)"
        [ testCase "T6 on the leader; T2: partition it, it demotes itself, no dual writes, it rejoins; T6 on the new leader" vmScenario
        ]

vmScenario :: IO ()
vmScenario = requireExecutable "psql" $ withTempDir $ \tmp ->
    withVmLab $ \lab guest -> do
        let cut =
                Cut
                    { cut_partition = \n ->
                        let (vm, own) = guest n
                         in -- the DCS's guest and the other member's; the host's address stays open
                            partitionFrom vm (filter (/= own) patroniAddrs)
                    , cut_heal = healPartition . fst . guest
                    , cut_server = \n -> Postgres.Server (snd (guest n)) 5432
                    , cut_log = \n -> do
                        (_, out, _) <- sshToVm (fst (guest n)) ["bash", "-c", quoteForRemoteShell "journalctl -u patroni --no-pager -o cat"]
                        pure (Text.lines (Text.pack out))
                    }
        t6ThenT2ThenT6 lab cut tmp
