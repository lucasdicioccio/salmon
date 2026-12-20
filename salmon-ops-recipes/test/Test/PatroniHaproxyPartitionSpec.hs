{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | Can HAProxy's @Primary@ listener see two primaries after a Patroni
partition? (feature @65d24b54@, from T2's finding in
"Test.PatroniPartitionSpec": a cut leader keeps answering @\/primary@ for
about 70s, and the new leader is promoted inside that window.)

__Layer 2__ ('sandboxTests', opt-in with
@SALMON_TEST_PATRONI_HAPROXY_PARTITION=1@, otherwise skipped loudly: about two
minutes a case): "Test.PatroniPartitionSpec"'s lab (etcd and
members @a@, @b@ in three rootless podman containers on their own network)
plus a fourth container on the same network running HAProxy with the
configuration 'Haproxy.renderConfig' writes for 'Haproxy.patroniRouter' over
the two members, with its status page on ('haproxy_stats'), so that its CSV
gives each server's state. HAProxy runs in the foreground as the unit would
start it (@-W -db -f@), as root in the container; salmon's unit is not used
(no systemd there).

The partition is the T2 one: @nft@ inside the leader's container dropping
what comes from the etcd and the other member. __HAProxy's address is not
cut__: the router still reaches both members' REST APIs and Postgres, which
is the case the question is about (a router on the old leader's side of the
cut, or one the partition does not separate from it).

Through the run, from the test process:

* HAProxy's CSV every half second: which servers behind @primary@ are UP;
* each member's @GET \/primary@ every second, with HAProxy's check timeout;
* a client writing every 200ms through HAProxy's @primary@ port, a fresh
  session each time, asking @inet_server_addr()@ before its @INSERT@, so each
  attempt knows which member it reached and whether that member took it;
* the T2 writers on each member's own port, for the members' ground truth.

What the test asserts: HAProxy never had two servers UP behind @primary@ at
once (on its own status page, sampled every half second), no two members
took writes at once (through HAProxy or directly), HAProxy routed to the old
leader before the cut and to the new one after, and after the heal it routes
to the new leader alone. The @NOTE:@ lines give the timeline: each change of
a @primary@ server's state, each member's @\/primary@ answers, where the
writes through HAProxy landed and why the refused ones were refused.

Why there is no overlap (Patroni 4.0.7's @api.py@): @\/primary@ answers 200
only while @Ha.is_leader()@, which is the member's /own/ lease expiry (its
last successful leader-key update plus @ttl@), not Postgres's role. So the cut
leader's check fails as soon as its lease runs out locally, before the key
expires in etcd and well before its Postgres has finished shutting down
(@\/patroni@ still says @primary@ then: T2's 71s is that endpoint's, not this
one's). The new leader takes the key only after it expires in etcd, then
needs @rise@ checks. HAProxy needs @fall@ checks to take the old one out, so
the margin is the new leader's delay in taking the key (seconds here) minus
@interval * (fall - rise)@ (3s with the defaults).
See @resources\/module-notes.md@ for the runs.

'tests' is Layer 0: the CSV parser and the overlap verdict.
-}
module Test.PatroniHaproxyPartitionSpec (
    tests,
    sandboxTests,
    ServerState (..),
    Sample (..),
    parseStatsCsv,
    routable,
    routableIn,
    overlaps,
    transitions,
) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (forConcurrently_, withAsync)
import Control.Exception (SomeException, finally, try)
import Control.Monad (forM_, unless, void, when)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.List (elemIndex, sortOn)
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (UTCTime (..), addUTCTime, diffUTCTime, fromGregorian, getCurrentTime)
import System.Environment (getEnvironment, lookupEnv)
import System.Exit (ExitCode (..))
import System.IO (hPutStrLn, stderr)
import System.Process (CreateProcess (..), proc, readCreateProcessWithExitCode, readProcessWithExitCode)
import Test.QuickCheck (Gen, chooseInt, counterexample, elements, forAll, listOf, (.&&.), (===))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)
import Test.Tasty.QuickCheck (testProperty)

import qualified Salmon.Builtin.Nodes.Haproxy as Haproxy
import qualified Salmon.Builtin.Nodes.Patroni as Patroni
import qualified Salmon.Builtin.Nodes.Postgres as Postgres

import Test.Harness
import Test.PostgresVms (partitionCommands)
import Test.PatroniFailoverSpec (Lab (..), LabMember (..), MemberObservation (..), Observation (..), awaitObservation, awaitQuery, leaders, t1Problems)
import Test.PatroniPartitionSpec (
    Attempt (..),
    Cut (..),
    SandboxLab (..),
    acceptedSpans,
    addressOf,
    buildImage,
    dualWrites,
    sandboxContainerfile,
    superuserPassword,
    t2Problems,
    withLabContainer,
    withSandboxLab,
 )

-------------------------------------------------------------------------------
-- What HAProxy says (pure)

-- | One server row of HAProxy's CSV.
data ServerState = ServerState
    { ss_proxy :: Text
    , ss_server :: Text
    , ss_status :: Text
    -- ^ @UP@, @DOWN@, @UP 1/3@ (failing, still in), @DOWN 1/2@ (passing, not yet in), @no check@, @MAINT@, ...
    , ss_check :: Text
    -- ^ the last check's verdict (@L7OK@, @L7STS@, @L4TOUT@, ...)
    , ss_sessions :: Int
    -- ^ sessions sent to it so far (@stot@)
    }
    deriving (Eq, Show)

{- | The server rows of HAProxy's @;csv@ status page (not the @FRONTEND@ and
@BACKEND@ rows), the columns found by the header's names. A page without the
header gives nothing.
-}
parseStatsCsv :: Text -> [ServerState]
parseStatsCsv page = case Text.lines page of
    (header : rows)
        | Just h <- Text.stripPrefix "# " header ->
            let cols = Text.splitOn "," h
                col name fields = elemIndex name cols >>= \i -> listToMaybe (drop i fields)
             in mapMaybe
                    ( \r -> do
                        let fs = Text.splitOn "," r
                        px <- col "pxname" fs
                        sv <- col "svname" fs
                        st <- col "status" fs
                        let chk = fromMaybe "" (col "check_status" fs)
                            stot = fromMaybe 0 (col "stot" fs >>= readInt)
                        if Text.null px || sv `elem` ["FRONTEND", "BACKEND"] then Nothing else Just (ServerState px sv st chk stot)
                    )
                    rows
    _ -> []
  where
    readInt t = case reads (Text.unpack t) of
        [(n, "")] -> Just n
        _ -> Nothing

-- | Whether HAProxy sends new sessions to a server in that state: @UP@, and @UP n/m@ (failing checks, not yet out).
routable :: Text -> Bool
routable s = s == "UP" || "UP " `Text.isPrefixOf` s

-- | The servers behind one proxy that HAProxy would send a new session to.
routableIn :: Text -> [ServerState] -> [Text]
routableIn px ss = [s.ss_server | s <- ss, s.ss_proxy == px, routable s.ss_status]

-- | One reading of the CSV: when it was asked for, and what it said ('Nothing': it could not be read).
data Sample = Sample
    { sm_at :: UTCTime
    , sm_servers :: Maybe [ServerState]
    }
    deriving (Eq, Show)

{- | Every maximal run of consecutive readable samples in which more than one
server behind the proxy was routable: the first and last such sample's times,
the servers seen routable in it, and the sessions HAProxy sent each server
from the sample before the run to the run's last one. Unreadable samples are
skipped, neither ending nor extending a run. A run's span is a lower bound
(it can have started up to one interval earlier and ended one later). Empty
means HAProxy never had two candidates for that proxy at once.
-}
overlaps :: Text -> [Sample] -> [(UTCTime, UTCTime, [Text], [(Text, Int)])]
overlaps px samples = go Nothing readable
  where
    readable = [(t, ss) | Sample t (Just ss) <- sortOn sm_at samples]
    many (_, ss) = length (routableIn px ss) > 1
    go _ [] = []
    go prev xs@(x : rest)
        | many x =
            let (run, after) = span many xs
                (t0', _) = head run
                (t1', lastSs) = last run
                servers = foldr (\(_, ss) acc -> foldr (\s a -> if s `elem` a then a else s : a) acc (routableIn px ss)) [] run
                before = maybe (snd (head run)) snd prev
                sessions = [(s.ss_server, s.ss_sessions - maybe s.ss_sessions ss_sessions (findServer s.ss_server before)) | s <- lastSs, s.ss_proxy == px]
             in (t0', t1', servers, sessions) : go (Just (last run)) after
        | otherwise = go (Just x) rest
    findServer :: Text -> [ServerState] -> Maybe ServerState
    findServer n ss = listToMaybe [s | s <- ss, s.ss_proxy == px, s.ss_server == n]

-- | Each time a server's status behind the proxy differs from the previous readable sample's (its first appearance included).
transitions :: Text -> [Sample] -> [(UTCTime, Text, Text, Text)]
transitions px samples = go [] [(t, ss) | Sample t (Just ss) <- sortOn sm_at samples]
  where
    go :: [(Text, Text, Text)] -> [(UTCTime, [ServerState])] -> [(UTCTime, Text, Text, Text)]
    go _ [] = []
    go prev ((t, ss) : rest) =
        let now = [(s.ss_server, s.ss_status, s.ss_check) | s <- ss, s.ss_proxy == px]
            changed = [(t, n, st, chk) | (n, st, chk) <- now, lookup n [(n', st') | (n', st', _) <- prev] /= Just st]
         in changed <> go now rest

-------------------------------------------------------------------------------
-- Layer 0

t0 :: UTCTime
t0 = UTCTime (fromGregorian 2026 12 20) 0

at :: Double -> UTCTime
at s = addUTCTime (realToFrac s) t0

tests :: TestTree
tests =
    testGroup
        "Patroni behind HAProxy: the status page and the two-primaries verdict"
        [ testCase "the server rows of a status page, by the header's column names" $
            assertEqual
                ""
                [ ServerState "primary" "a" "UP" "L7OK" 12
                , ServerState "primary" "b" "DOWN" "L7STS" 0
                ]
                (parseStatsCsv statsPage)
        , testCase "a page without the header gives nothing" $
            assertEqual "" [] (parseStatsCsv "primary,a,0,0\n")
        , testCase "UP and a failing UP are routable; DOWN, a passing DOWN, no check and MAINT are not" $ do
            assertBool "" (all routable ["UP", "UP 1/3", "UP 2/3"])
            assertBool "" (not (any routable ["DOWN", "DOWN 1/2", "no check", "MAINT", "NOLB", ""]))
        , testCase "a run of two UP servers is one overlap, with the sessions sent meanwhile" $
            assertEqual
                ""
                [(at 1, at 2, ["a", "b"], [("a", 1), ("b", 3)])]
                ( overlaps
                    "primary"
                    [ sample 0 [("a", "UP", 10), ("b", "DOWN", 0)]
                    , sample 1 [("a", "UP 1/3", 10), ("b", "UP", 1)]
                    , Sample (at 1.5) Nothing
                    , sample 2 [("a", "UP 2/3", 11), ("b", "UP", 3)]
                    , sample 3 [("a", "DOWN", 11), ("b", "UP", 5)]
                    ]
                )
        , testCase "another proxy's servers do not count" $
            assertEqual "" [] (overlaps "primary" [Sample (at 0) (Just [ServerState "replicas" "a" "UP" "" 0, ServerState "replicas" "b" "UP" "" 0, ServerState "primary" "a" "UP" "" 0])])
        , testProperty "samples with at most one routable server never overlap; one with two always does" $
            forAll genSamples $ \ss ->
                forAll (chooseInt (0, length ss)) $ \i ->
                    let two = sample (fromIntegral i + 0.25) [("a", "UP", 0), ("b", "UP 1/3", 0)]
                     in counterexample (show ss) $
                            overlaps "primary" ss === [] .&&. (length (overlaps "primary" (two : ss)) === 1)
        ]
  where
    sample s rows = Sample (at s) (Just [ServerState "primary" n st "L7OK" k | (n, st, k) <- rows])
    genSamples :: Gen [Sample]
    genSamples = do
        rows <- listOf $ do
            up <- elements [Nothing, Just "a", Just "b"]
            other <- elements ["DOWN", "DOWN 1/2", "no check", "MAINT"]
            pure [(n, if Just n == up then "UP" else other, 0) | n <- ["a", "b"]]
        pure [sample (fromIntegral i) r | (i, r) <- zip [0 :: Int ..] rows]

-- | The first lines of a real HAProxy 3.0 page, columns cut after @check_status@.
statsPage :: Text
statsPage =
    Text.unlines
        [ "# pxname,svname,qcur,qmax,scur,smax,slim,stot,bin,bout,dreq,dresp,ereq,econ,eresp,wretr,wredis,status,weight,act,bck,chkfail,chkdown,lastchg,downtime,qlimit,pid,iid,sid,throttle,lbtot,tracked,type,rate,rate_lim,rate_max,check_status,"
        , "primary,FRONTEND,,,0,1,100,12,0,0,0,0,0,,,,,OPEN,,,,,,,,,1,2,0,,,,0,0,0,1,,"
        , "primary,a,0,0,0,1,100,12,0,0,,0,,0,0,0,0,UP,1,1,0,0,0,40,0,,1,2,1,,12,,2,0,,1,L7OK,"
        , "primary,b,0,0,0,0,100,0,0,0,,0,,0,0,0,0,DOWN,1,1,0,1,1,40,40,,1,2,2,,0,,2,0,,0,L7STS,"
        , "primary,BACKEND,0,0,0,1,10,12,0,0,0,0,,0,0,0,0,UP,1,1,0,,0,40,0,,1,2,0,,12,,1,0,,1,,"
        ]

-------------------------------------------------------------------------------
-- Layer 2

sandboxTests :: TestTree
sandboxTests =
    testGroup
        "Patroni behind HAProxy (Layer 2, etcd, two Patroni members and HAProxy in four podman containers)"
        [ testCase "the leader cut from etcd and the other member, HAProxy reaching both: never two primaries behind the Primary listener, no dual write" (scenario FromDcsAndMember)
        , testCase "the leader cut from etcd only, HAProxy and the other member reaching it: never two primaries behind the Primary listener, no dual write" (scenario FromDcsOnly)
        ]

-- | What the old leader is cut from. HAProxy is never cut from it.
data Shape
    = -- | T2's partition: the etcd container and the other member
      FromDcsAndMember
    | -- | the etcd container only: the other member still reaches its REST API and Postgres
      FromDcsOnly
    deriving (Show)

partitionWith :: Shape -> SandboxLab -> Text -> IO ()
partitionWith FromDcsAndMember sl n = sl.sl_cut.cut_partition n
partitionWith FromDcsOnly sl n =
    forM_ (partitionCommands [sl.sl_dcs_address]) $ \argv -> do
        (code, out, err) <- sl.sl_exec n argv
        unless (code == ExitSuccess) $ assertFailure ("partitioning " <> Text.unpack n <> " from etcd: " <> unwords argv <> "\n" <> out <> err)

imageTag :: String
imageTag = "localhost/salmon-test-patroni-haproxy-lab:1"

-- | One write through HAProxy: which member answered it (by its address), and whether it was taken.
data Routed = Routed
    { rt_sent :: UTCTime
    , rt_done :: UTCTime
    , rt_server :: Maybe Text
    , rt_accepted :: Bool
    , rt_error :: Text
    }

-- | One @GET \/primary@ of a member's REST API: HTTP status (0: no answer within the check timeout), seconds taken.
data Probe = Probe
    { pr_member :: Text
    , pr_at :: UTCTime
    , pr_code :: Int
    , pr_seconds :: Double
    }

psqlEnv :: IO [(String, String)]
psqlEnv = do
    env <- getEnvironment
    pure (("PGPASSWORD", superuserPassword) : ("PGOPTIONS", "-c statement_timeout=3000") : filter ((`notElem` ["PGPASSWORD", "PGOPTIONS"]) . fst) env)

conninfo :: Text -> Text -> String
conninfo host port = "host=" <> Text.unpack host <> " port=" <> Text.unpack port <> " user=postgres dbname=postgres connect_timeout=2"

-- | A fresh session through HAProxy: who answers, then the write.
writeRouted :: Text -> (Text -> Text) -> IO Routed
writeRouted port nameOf = do
    env <- psqlEnv
    let p =
            (proc "timeout" ["5", "psql", "-X", "-w", "-qtA", "-v", "ON_ERROR_STOP=1", "-d", conninfo "127.0.0.1" port, "-c", "SELECT host(inet_server_addr())", "-c", "INSERT INTO t2_writes (via) VALUES ('haproxy')"])
                { env = Just env
                }
    sent <- getCurrentTime
    (code, out, err) <- readCreateProcessWithExitCode p ""
    done <- getCurrentTime
    let addr = Text.strip <$> listToMaybe (filter (not . Text.null . Text.strip) (Text.lines (Text.pack out)))
    pure (Routed sent done (nameOf <$> addr) (code == ExitSuccess) (Text.strip (Text.pack err)))

-- | A fresh session on the member's own port, as T2's writers.
writeDirect :: Cut -> Text -> IO Attempt
writeDirect cut n = do
    env <- psqlEnv
    let s = cut.cut_server n
        p =
            (proc "timeout" ["5", "psql", "-X", "-w", "-qtA", "-v", "ON_ERROR_STOP=1", "-d", conninfo (Postgres.serverHost s) (Text.pack (show (Postgres.serverPort s))), "-c", "INSERT INTO t2_writes (via) VALUES ('" <> Text.unpack n <> "')"])
                { env = Just env
                }
    sent <- getCurrentTime
    (code, _, _) <- readCreateProcessWithExitCode p ""
    done <- getCurrentTime
    pure (Attempt n sent done (code == ExitSuccess))

statsPageAt :: Text -> IO (Maybe [ServerState])
statsPageAt port = do
    (code, out, _) <- readProcessWithExitCode "curl" ["-s", "-m", "2", "http://127.0.0.1:" <> Text.unpack port <> "/;csv"] ""
    let rows = parseStatsCsv (Text.pack out)
    pure (if code == ExitSuccess && not (null rows) then Just rows else Nothing)

probePrimary :: Text -> Text -> IO Probe
probePrimary n rest = do
    t <- getCurrentTime
    (_, out, _) <- readProcessWithExitCode "curl" ["-s", "-o", "/dev/null", "-m", "5", "-w", "%{http_code} %{time_total}", "http://" <> Text.unpack rest <> "/primary"] ""
    pure $ case words out of
        [c, s] | [(code, "")] <- reads c, [(secs, "")] <- reads s -> Probe n t code secs
        _ -> Probe n t 0 5

-- | Runs the action every so many microseconds, logging what it returns, until the flag is set.
every :: Int -> IORef Bool -> IORef [a] -> IO a -> IO ()
every micros stop ref act = loop
  where
    loop = do
        x <- act
        atomicModifyIORef' ref (\xs -> (x : xs, ()))
        done <- readIORef stop
        unless done (threadDelay micros >> loop)

-- | The variable that opts in to the Layer 2 cases.
optInVariable :: String
optInVariable = "SALMON_TEST_PATRONI_HAPROXY_PARTITION"

{- | Runs the action only when 'optInVariable' is @1@, else skips loudly: the
two cases take about four minutes and build an image of their own.
-}
optIn :: IO () -> IO ()
optIn act = do
    enabled <- lookupEnv optInVariable
    if enabled == Just "1"
        then act
        else hPutStrLn stderr ("SKIPPED: " <> optInVariable <> " is not 1; this opt-in Layer 2 test runs etcd, two Patroni members and HAProxy in podman containers for about two minutes a case")

scenario :: Shape -> IO ()
scenario shape = optIn $ requireExecutable "podman" $ requireExecutable "psql" $ requireExecutable "curl" $ do
    buildImage imageTag (sandboxContainerfile ["haproxy"])
    withSandboxLab imageTag $ \sl -> do
        hpPrimary <- freeTcpPort
        hpStats <- freeTcpPort
        let lab = sl.sl_lab
            cut = sl.sl_cut
            names = Patroni.pat_name . lm_config <$> lab.lab_members
            restOf n = head [m.lm_rest | m <- lab.lab_members, m.lm_config.pat_name == n]
            cH = sl.sl_base <> "-haproxy"
            router =
                (Haproxy.patroniRouter [Haproxy.Member n (sl.sl_address n) 5432 8008 | n <- names])
                    { Haproxy.haproxy_stats = Just ("*", 8404)
                    }
            nameOf addr = fromMaybe ("?" <> addr) (listToMaybe [n | n <- names, sl.sl_address n == addr])
        withLabContainer sl.sl_image sl.sl_network cH [(hpPrimary, 5000), (hpStats, 8404)] $ do
            void (addressOf sl.sl_network cH)
            let hsh script = do
                    (code, out, err) <- readProcessWithExitCode "podman" ["exec", "-i", cH, "bash", "-c", script] ""
                    unless (code == ExitSuccess) $ assertFailure (cH <> ": " <> script <> " failed:\n" <> out <> "\n" <> err)
                    pure out
                cfgText = Text.unpack (Haproxy.renderConfig router)
            (wcode, _, werr) <- readProcessWithExitCode "podman" ["exec", "-i", cH, "bash", "-c", "mkdir -p /etc/haproxy && cat > /etc/haproxy/haproxy.cfg"] cfgText
            unless (wcode == ExitSuccess) $ assertFailure ("writing haproxy.cfg: " <> werr)
            version <- hsh "haproxy -v | head -n1"
            void (hsh "haproxy -c -f /etc/haproxy/haproxy.cfg")
            -- as the unit starts it (-W -db), in the background of the container
            void (hsh "nohup haproxy -W -db -f /etc/haproxy/haproxy.cfg > /tmp/haproxy.log 2>&1 &")
            let haproxyLog = hsh "tail -n 80 /tmp/haproxy.log"
                awaitRouting what secs ok = do
                    deadline <- addUTCTime secs <$> getCurrentTime
                    let go = do
                            page <- statsPageAt hpStats
                            now <- getCurrentTime
                            case page of
                                Just ss | ok ss -> pure ss
                                _
                                    | now > deadline -> haproxyLog >>= \l -> assertFailure (what <> " not within " <> show secs <> "s; last page: " <> show page <> "\n" <> l)
                                    | otherwise -> threadDelay 500000 >> go
                    go

            (before, _) <- awaitObservation lab "one leader, the other member a replica" 120 $ \o ->
                length (leaders o) == 1 && all (\m -> m.mo_role /= Nothing) o.obs_members
            let old = head (leaders before)
                survivor = head (filter (/= old) names)
            void $ awaitRouting "HAProxy's primary listener on the leader alone" 60 (\ss -> routableIn "primary" ss == [old])

            void $ lab.lab_psql old "CREATE TABLE IF NOT EXISTS t2_writes (via text, at timestamptz DEFAULT clock_timestamp())"
            awaitQuery lab survivor "SELECT count(*) FROM pg_class WHERE relname = 't2_writes'" "1"

            stop <- newIORef False
            samplesRef <- newIORef []
            probesRef <- newIORef []
            routedRef <- newIORef []
            directRef <- newIORef []
            let watchers =
                    [ every 500000 stop samplesRef (Sample <$> getCurrentTime <*> statsPageAt hpStats)
                    , every 200000 stop routedRef (writeRouted hpPrimary nameOf)
                    ]
                        <> [every 1000000 stop probesRef (probePrimary n (restOf n)) | n <- names]
                        <> [every 200000 stop directRef (writeDirect cut n) | n <- names]
            (cutAt, promotedAt, new, demotion) <- withAsync (forConcurrently_ watchers id) $ \_ ->
                (`finally` atomicModifyIORef' stop (const (True, ()))) $ do
                    threadDelay 5000000
                    cutAt <- getCurrentTime
                    partitionWith shape sl old
                    -- an upper bound: T2 saw 33-43s with the other member cut too; cut from etcd only, the
                    -- other member may wait for the old one's own word that it no longer leads
                    (promoted, promotedAt) <- awaitObservation lab "another member leading" 150 $ \o -> any (/= old) (leaders o)
                    demotion <- try (awaitObservation lab "the partitioned leader saying it no longer leads" 120 (null . t2Problems old))
                    -- HAProxy takes interval * fall (9s) to act on a failing check: past it, with room
                    threadDelay 20000000
                    pure (cutAt, promotedAt, head (filter (/= old) (leaders promoted)), demotion)
            -- the watchers stop at their next turn
            threadDelay 6000000
            samples <- readIORef samplesRef
            probes <- readIORef probesRef
            routed <- readIORef routedRef
            direct <- readIORef directRef

            let rel t = fromIntegral (round (realToFrac (diffUTCTime t cutAt) * 10 :: Double) :: Int) / 10 :: Double
                ovs = overlaps "primary" samples
                routedAsAttempts = [Attempt (fromMaybe "?" r.rt_server) r.rt_sent r.rt_done r.rt_accepted | r <- routed]
                routedTo n p = [r | r <- routed, r.rt_server == Just n, p r]
                primaryWindows =
                    [ (n, [rel p.pr_at | p <- sortOn pr_at probes, p.pr_member == n, p.pr_code == 200, p.pr_at > cutAt])
                    | n <- names
                    ]
                lastUp n = [rel s.sm_at | s <- sortOn sm_at samples, Just ss <- [s.sm_servers], n `elem` routableIn "primary" ss]
                errorsAfterCut = take 5 [(rel r.rt_sent, r.rt_server, r.rt_error) | r <- sortOn rt_sent routed, r.rt_sent > cutAt, not r.rt_accepted]
            hPutStrLn stderr $
                unlines
                    [ "NOTE: " <> show shape <> "; HAProxy " <> filter (/= '\n') version <> "; " <> Text.unpack old <> " cut off at 0s; " <> Text.unpack new <> " seen leading at " <> show (rel promotedAt) <> "s; "
                        <> Text.unpack old
                        <> either (\(_ :: SomeException) -> " never said it stopped leading") (\(_, t) -> " says it no longer leads at " <> show (rel t) <> "s") demotion
                    , "NOTE: two servers UP behind primary at once: "
                        <> show [(rel a, rel b, ss, sessions) | (a, b, ss, sessions) <- ovs]
                    , "NOTE: HAProxy's primary servers, each change of state after the cut (s, server, status, last check): "
                        <> show [(rel t, n, st, chk) | (t, n, st, chk) <- transitions "primary" samples, t > cutAt]
                    , "NOTE: last sample with each server UP behind primary: " <> show [(n, take 1 (reverse (lastUp n))) | n <- names]
                    , "NOTE: /primary answered 200 after the cut (first, last, count): "
                        <> show [(n, take 1 ws, take 1 (reverse ws), length ws) | (n, ws) <- primaryWindows]
                    , "NOTE: /primary answer times of " <> Text.unpack old <> " after the cut (max s): "
                        <> show (maximum (0 : [p.pr_seconds | p <- probes, p.pr_member == old, p.pr_at > cutAt]))
                    , "NOTE: through HAProxy: " <> show (length routed) <> " writes, spans accepted: "
                        <> show [(n, (rel s, rel e)) | (n, (s, e)) <- acceptedSpans routedAsAttempts]
                        <> "; reached " <> Text.unpack old <> " after the cut and refused: "
                        <> show (length (routedTo old (\r -> r.rt_sent > cutAt && not r.rt_accepted)))
                        <> ", reached nobody: "
                        <> show (length [r | r <- routed, r.rt_sent > cutAt, r.rt_server == Nothing])
                    , "NOTE: first refused writes through HAProxy after the cut: " <> show errorsAfterCut
                    , "NOTE: direct: " <> show (length direct) <> " writes, spans accepted: "
                        <> show [(n, (rel s, rel e)) | (n, (s, e)) <- acceptedSpans direct]
                    ]
            assertBool "HAProxy routed writes to the old leader before the cut" (not (null (routedTo old (\r -> r.rt_accepted && r.rt_done < cutAt))))
            assertBool "HAProxy routed writes to the new leader after the failover" (not (null (routedTo new (\r -> r.rt_accepted && r.rt_sent > promotedAt))))
            assertEqual "never two servers UP behind HAProxy's primary listener at once" [] [(rel a, rel b, ss) | (a, b, ss, _) <- ovs]
            assertEqual "no two members took writes through HAProxy at once" [] (dualWrites routedAsAttempts)
            assertEqual "no two members took writes on their own ports at once" [] (dualWrites direct)
            case demotion of
                Left e -> assertFailure ("the partitioned leader did not demote: " <> show e)
                Right _ -> pure ()
            when (new == old) $ assertFailure "no failover happened"

            -- heal: the old leader rejoins, and HAProxy's primary is the new leader alone
            cut.cut_heal old
            (rejoined, _) <- awaitObservation lab "the old leader back as a replica" 180 (null . t1Problems old)
            assertEqual "after the heal" [] (t1Problems old rejoined)
            void $ awaitRouting "HAProxy's primary listener on the new leader alone, after the heal" 60 (\ss -> routableIn "primary" ss == [new])
