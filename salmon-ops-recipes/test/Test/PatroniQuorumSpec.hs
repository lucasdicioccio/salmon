{-# LANGUAGE OverloadedStrings #-}

{- | T5 of @specs\/pg-patroni.md@: lose etcd quorum (stop two of three
members) and watch what the leader does, with @failsafe_mode@ on and off; and
pin the default the Patroni builtin runs with.

__The default is on, for a new cluster only.__ 'Patroni.renderPatroni' still
writes no @failsafe_mode@ (pinned in 'tests'), so an existing member's
@patroni.yml@ is unchanged; the setting is a bootstrap-only fragment beside it
('Patroni.newClusterDefaults'), written only where the data directory holds no
cluster yet. So a cluster the builtin creates bootstraps with it on, and a
cluster that existed before keeps what its DCS says. Either changes it later
through a cluster config declaration ('failsafeMode'), a DCS key Patroni
applies with no restart.

One scenario ('t5'), written against a 'QuorumLab' (how a member is reached,
how an etcd member is stopped and started, how a member's Patroni is frozen),
and run on two labs:

* __Layer 2__ ('sandboxTests'): three etcd members and two Patroni members in
  one rootless podman container, a new cluster bootstrapped with the
  builtin's fragment (started with @--init@, which reaps the
  postmaster a demotion stops, as T2's lab found). An
  etcd member stopped is its process terminated; started again, it is the same
  command on the same data directory. Freezing a Patroni is @SIGSTOP@ to it:
  its Postgres keeps running, its REST API stops answering.
* __Layer 3__ ('vmTests'): the three-VM harness, an etcd member on each guest
  and the Patroni members on guests 1 and 3 as @patroni.service@. Run in
  throwaway machines (@resources\/remote-build.md@) on 2026-12-28; skipped
  loudly by 'requirePatroniVmPrereqs' where its trees are missing.

What is judged is __writes__, tried through each member's own Postgres and
timestamped from the moment quorum went ('WriteSample'), not what @\/patroni@
says: a demoting leader can still call itself @primary@ for a while after it
stopped taking writes (the T2 finding on #397). Nothing here names a primary
to anything: the leader is whatever the members report, read only to know
whose writes to expect.

'tests' is Layer 0: the two verdicts ('readOnlyProblems', 'keptWritingProblems')
as unit cases and QuickCheck properties, and the pin of the default.
-}
module Test.PatroniQuorumSpec (
    tests,
    sandboxTests,
    vmTests,
    WriteSample (..),
    readOnlyProblems,
    keptWritingProblems,
    lastAcceptedBy,
) where

import Control.Concurrent (threadDelay)
import Control.Exception (SomeException, bracket, try)
import Control.Monad (forM, forM_, unless, void, when)
import Data.Aeson (Value (..), decodeStrict, object, (.=))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString.Char8 as C8
import qualified Data.ByteString.Lazy as LByteString
import Data.List (sort)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (UTCTime, addUTCTime, diffUTCTime, getCurrentTime)
import Network.HTTP.Client (defaultManagerSettings, httpLbs, managerResponseTimeout, newManager, parseRequest, responseBody, responseStatus, responseTimeoutMicro)
import Network.HTTP.Types.Status (statusCode)
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (hPutStrLn, readFile', stderr)
import System.IO.Temp (withSystemTempDirectory)
import System.Process (readProcessWithExitCode)
import Test.QuickCheck (Gen, Property, chooseInt, counterexample, elements, forAll, listOf, shuffle, (===), (==>))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)
import Test.Tasty.QuickCheck (testProperty)

import Salmon.Actions.UpDown (CheckResult (..))
import Salmon.Builtin.Extension
import Salmon.Builtin.Nodes.Etcd (TlsFiles (..))
import Salmon.Builtin.Nodes.LinuxBridge (Cidr (..))
import qualified Salmon.Builtin.Nodes.Patroni as Patroni
import Salmon.Builtin.Nodes.Patroni.ClusterConfig (ClusterConfig (..), clusterConfig, differences, failsafeMode, lookupPath, patchBody)
import Salmon.Builtin.Nodes.Patroni.RollingMaintenance (RollingMaintenance (..))
import qualified Salmon.Builtin.Nodes.Podman as Podman
import qualified Salmon.Builtin.Nodes.Systemd as Systemd
import Salmon.Op.Actions (Act (..), Actions (..))
import qualified Salmon.Op.Dag as Dag
import Salmon.Op.OpGraph (OpGraph (..))
import Salmon.Op.Ref (mkRef)
import Salmon.Reporter (silent)

import Test.Harness
import Test.PatroniVms

-------------------------------------------------------------------------------
-- What is observed, and what T5 makes of it (pure)

-- | One write tried on one member's Postgres, at a time counted from the moment quorum (or a member) was lost.
data WriteSample = WriteSample
    { ws_at :: Double
    -- ^ seconds since the loss
    , ws_member :: Text
    , ws_accepted :: Bool
    }
    deriving (Eq, Show)

{- | Failsafe off (or a member out of reach with it on): after @bound@ seconds
no member takes a write. Samples at or before the bound do not count: that is
the time Patroni is given to notice. Empty means it held; nothing tried after
the bound is a problem too, so the verdict cannot hold vacuously.
-}
readOnlyProblems :: Double -> [WriteSample] -> [Text]
readOnlyProblems bound samples =
    ["no write was tried later than " <> secs bound <> " after the loss" | null late]
        <> [ s.ws_member <> " accepted a write " <> secs s.ws_at <> " after the loss"
           | s <- late
           , s.ws_accepted
           ]
  where
    late = filter ((> bound) . ws_at) samples

{- | Failsafe on, every member reachable: the leader takes every write tried
on it, and no other member takes any. Empty means it held; no write tried on
the leader is a problem.
-}
keptWritingProblems :: Text -> [WriteSample] -> [Text]
keptWritingProblems leader samples =
    ["no write was tried on " <> leader | not (any ((== leader) . ws_member) samples)]
        <> concat
            [ [s.ws_member <> " refused a write " <> secs s.ws_at <> " after the loss" | s.ws_member == leader, not s.ws_accepted]
                <> [ s.ws_member <> " accepted a write " <> secs s.ws_at <> " after the loss: a member other than the leader took writes"
                   | s.ws_member /= leader
                   , s.ws_accepted
                   ]
            | s <- samples
            ]

-- | The last time the member took a write, for the record.
lastAcceptedBy :: Text -> [WriteSample] -> Maybe Double
lastAcceptedBy n samples = case [s.ws_at | s <- samples, s.ws_member == n, s.ws_accepted] of
    [] -> Nothing
    ts -> Just (maximum ts)

secs :: Double -> Text
secs t = Text.pack (show (fromIntegral (round (t * 10) :: Int) / 10 :: Double)) <> "s"

-------------------------------------------------------------------------------
-- Layer 0

-- | Every node of an op's graph, folded as the drivers fold it.
graphNodes :: Op -> [Act Extension]
graphNodes o = Map.elems (Dag.dagNodes (Dag.foldDag Dag.sameRepresentative (evalDeps o)))

genSample :: [Text] -> Gen WriteSample
genSample ns = WriteSample . (/ 4) . fromIntegral <$> chooseInt (0, 400) <*> elements ns <*> elements [False, True]

genSamples :: Gen [WriteSample]
genSamples = listOf (genSample ["a", "b", "c"])

-- | A member config the builtin could be given: names, tags, archive, TLS and parameters vary.
genConfig :: Gen Patroni.PatroniConfig
genConfig = do
    n <- elements ["a", "b", "n1", "member-3"]
    tags <- elements [Patroni.noTags, Patroni.dedicatedMember "backup", Patroni.noTags{Patroni.tag_nosync = True}]
    tls <- elements [Nothing, Just (TlsFiles "/pki/ca.crt" "/pki/c.crt" "/pki/c.key")]
    params <- elements [Patroni.defaultBootstrapParameters, [], [("max_connections", "200"), ("wal_log_hints", "on")]]
    arc <- elements [Nothing, Just (Patroni.Archive [Patroni.ReplicaMethod "pgbackrest" "pgbackrest restore" True True] True "archive %p" "restore %f %p" Nothing)]
    hosts <- elements [["127.0.0.1:2379"], ["10.0.0.1:2379", "10.0.0.2:2379", "10.0.0.3:2379"]]
    pure
        (sandboxMember (Text.unpack n) 5432 8008 "17")
            { Patroni.pat_tags = tags
            , Patroni.pat_etcd_tls = tls
            , Patroni.pat_bootstrap_parameters = params
            , Patroni.pat_archive = arc
            , Patroni.pat_etcd_hosts = hosts
            }

-- | One sample's acceptance flipped.
flipOne :: [WriteSample] -> Gen (WriteSample, [WriteSample])
flipOne ss = do
    i <- chooseInt (0, length ss - 1)
    let s = ss !! i
        s' = s{ws_accepted = not s.ws_accepted}
    pure (s', take i ss <> [s'] <> drop (i + 1) ss)

prop_flip :: Property
prop_flip =
    forAll (listOf (genSample ["a"])) $ \ls -> forAll (listOf (genSample ["b"])) $ \os ->
        let held = [s{ws_accepted = True} | s <- ls] <> [s{ws_accepted = False} | s <- os]
         in not (null ls) ==> forAll (flipOne held) $ \(s', broken) ->
                let ps = keptWritingProblems "a" broken
                 in counterexample (show ps) (null (keptWritingProblems "a" held) && length ps == 1 && (s'.ws_member <> " ") `Text.isPrefixOf` head ps)

tests :: TestTree
tests =
    testGroup
        "Patroni T5: etcd quorum lost, failsafe_mode"
        [ testCase "the guests' pg_hba lets Patroni ask its own Postgres for its timeline: a cut-off leader rejoins only then" $
            assertBool "refused" (Patroni.localReplicationAdmitted (vmMember "17" "n1" "10.99.0.11") /= Just False)
        , testGroup
            "failsafe off: no member takes writes once Patroni has had time to notice"
            [ testProperty "holds exactly when something was tried after the bound and nothing then was accepted" $
                forAll genSamples $ \ss ->
                    let late = filter ((> 60) . ws_at) ss
                     in null (readOnlyProblems 60 ss) === (not (null late) && not (any ws_accepted late))
            , testProperty "what happened before the bound never matters" $
                forAll genSamples $ \ss -> forAll genSamples $ \early ->
                    let early' = [s{ws_at = min 60 s.ws_at} | s <- early]
                     in readOnlyProblems 60 (early' <> ss) === readOnlyProblems 60 ss
            , testProperty "the order samples were taken in does not matter" $
                forAll genSamples $ \ss -> forAll (shuffle ss) $ \ss' ->
                    sort (readOnlyProblems 60 ss) === sort (readOnlyProblems 60 ss')
            , testCase "a leader still writing late is named, with the time" $
                assertEqual
                    ""
                    ["a accepted a write 61.0s after the loss"]
                    (readOnlyProblems 60 [WriteSample 10 "a" True, WriteSample 61 "a" True, WriteSample 62 "b" False])
            , testCase "nothing tried after the bound does not hold vacuously" $
                assertEqual "" ["no write was tried later than 60.0s after the loss"] (readOnlyProblems 60 [WriteSample 59 "a" False])
            ]
        , testGroup
            "failsafe on: the leader keeps writing, nobody else does"
            [ testProperty "holds exactly when the leader accepted all, others none, and the leader was tried" $
                forAll genSamples $ \ss ->
                    let mine = filter ((== "a") . ws_member) ss
                        others = filter ((/= "a") . ws_member) ss
                     in null (keptWritingProblems "a" ss) === (not (null mine) && all ws_accepted mine && not (any ws_accepted others))
            , testProperty "any one write flipped is reported once, naming its member" prop_flip
            , testProperty "the order samples were taken in does not matter" $
                forAll genSamples $ \ss -> forAll (shuffle ss) $ \ss' ->
                    sort (keptWritingProblems "a" ss) === sort (keptWritingProblems "a" ss')
            , testCase "two members taking writes is named as such" $
                assertEqual
                    ""
                    ["b accepted a write 3.0s after the loss: a member other than the leader took writes"]
                    (keptWritingProblems "a" [WriteSample 2 "a" True, WriteSample 3 "b" True])
            , testCase "the last accepted write is read per member" $ do
                let ss = [WriteSample 2 "a" True, WriteSample 9 "a" True, WriteSample 12 "a" False, WriteSample 20 "b" True]
                assertEqual "a" (Just 9) (lastAcceptedBy "a" ss)
                assertEqual "c" Nothing (lastAcceptedBy "c" ss)
            ]
        , testGroup
            "the default is pinned: on at bootstrap, patroni.yml unchanged"
            [ testProperty "no patroni.yml the builtin renders mentions failsafe_mode" $
                forAll genConfig $ \c -> not ("failsafe" `Text.isInfixOf` Patroni.renderPatroni c)
            , testCase "bootstrap.dcs carries exactly the timings, the lag bound and postgresql" $ do
                let yml = Text.lines (Patroni.renderPatroni (sandboxMember "a" 5432 8008 "17"))
                    dcsKeys = [Text.strip (Text.takeWhile (/= ':') l) | l <- takeWhile (Text.isPrefixOf "    ") (drop 1 (dropWhile (/= "  dcs:") yml)), not (Text.isPrefixOf "      " l)]
                assertEqual "" ["ttl", "loop_wait", "retry_timeout", "maximum_lag_on_failover", "postgresql"] dcsKeys
            , testCase "the fragment is bootstrap.dcs.failsafe_mode and nothing else, beside patroni.yml" $ do
                assertEqual "" "bootstrap:\n  dcs:\n    failsafe_mode: true\n" Patroni.renderNewClusterDefaults
                let c = sandboxMember "a" 5432 8008 "17"
                assertEqual "" "/etc/patroni-a/bootstrap-failsafe.yml" (Patroni.newClusterDefaultsFile c)
            , testCase "every member declares it once, under the setup Patroni starts on" $ do
                let c = sandboxMember "a" 5432 8008 "17"
                    acts = graphNodes (Patroni.patroniMember silent ignoreTrack ignoreTrack c)
                    mine = [a | a <- acts, a.shorthand == "patroni-new-cluster-defaults"]
                assertEqual "nodes" 1 (length mine)
                assertEqual "ref" [mkRef "patroni-new-cluster-defaults" (Patroni.newClusterDefaultsFile c)] [a.extension.ref | a <- mine]
            , testCase "opted out (pat_failsafe_at_bootstrap False): no fragment node, every other node and patroni.yml as with it on" $ do
                let on = sandboxMember "a" 5432 8008 "17"
                    off = on{Patroni.pat_failsafe_at_bootstrap = False}
                    nodesOf c = [(a.shorthand, a.extension.ref, a.extension.help, a.extension.notes) | a <- graphNodes (Patroni.patroniMember silent ignoreTrack ignoreTrack c)]
                    isFragment (s, _, _, _) = s == "patroni-new-cluster-defaults"
                assertEqual "no fragment node" [] (filter isFragment (nodesOf off))
                assertEqual "the rest unchanged" (filter (not . isFragment) (nodesOf on)) (nodesOf off)
                assertEqual "patroni.yml unchanged" (Patroni.renderPatroni on) (Patroni.renderPatroni off)
            , testCase "written only where no cluster is: the verdict" $ do
                assertEqual "fragment there" Success (Patroni.newClusterDefaultsVerdict True False)
                assertEqual "fragment there, cluster too" Success (Patroni.newClusterDefaultsVerdict True True)
                assertEqual "a member that already has data" Success (Patroni.newClusterDefaultsVerdict False True)
                assertBool "a member with no data yet" (isFailure (Patroni.newClusterDefaultsVerdict False False))
            , testCase "a member with no data yet: up writes the fragment, once" $ withTempDir $ \tmp -> do
                let frag = tmp </> "etc" </> "bootstrap-failsafe.yml"
                    node = Patroni.newClusterDefaultsAt frag (tmp </> "data")
                assertBool "check before" . isFailure =<< checkOf node
                assertBool "up" =<< runUp node
                assertEqual "written" (Text.unpack Patroni.renderNewClusterDefaults) =<< readFile' frag
                assertEqual "check after" Success =<< checkOf node
            , testCase "a member that already has data: nothing is written" $ withTempDir $ \tmp -> do
                let frag = tmp </> "etc" </> "bootstrap-failsafe.yml"
                    dat = tmp </> "data"
                    node = Patroni.newClusterDefaultsAt frag dat
                createDirectoryIfMissing True dat
                writeFile (dat </> "PG_VERSION") "17\n"
                assertEqual "check" Success =<< checkOf node
                assertBool "up" =<< runUp node
                assertBool "the fragment was written on an existing member" . not =<< doesFileExist frag
                -- and up alone (a cluster that appeared after the check) writes nothing either
                case node.node of
                    Actions a -> a.extension.up
                    Actionless -> assertFailure "no actions"
                assertBool "up wrote on an existing member" . not =<< doesFileExist frag
            , testCase "an empty data directory is no cluster; an absent one neither" $ withTempDir $ \tmp -> do
                let dat = tmp </> "data"
                assertBool "absent" . not =<< Patroni.dataDirInUse dat
                createDirectoryIfMissing True dat
                assertBool "empty" . not =<< Patroni.dataDirInUse dat
                writeFile (dat </> "postmaster.opts") ""
                assertBool "anything in it" =<< Patroni.dataDirInUse dat
            , testCase "changing it is one DCS key, patched as a boolean" $ do
                assertEqual "on" (object ["failsafe_mode" .= True]) (patchBody [failsafeMode True])
                assertEqual "off" (object ["failsafe_mode" .= False]) (patchBody [failsafeMode False])
            , testCase "a cluster without the key differs from either declaration" $ do
                let def = object ["ttl" .= (30 :: Int)]
                assertEqual "on" ["failsafe_mode: declared true, absent"] (differences [failsafeMode True] def)
                assertEqual "off" ["failsafe_mode: declared false, absent"] (differences [failsafeMode False] def)
                assertEqual "in place" [] (differences [failsafeMode True] (object ["failsafe_mode" .= True]))
            ]
        ]
  where
    checkOf :: Op -> IO CheckResult
    checkOf o = case o.node of
        Actions a -> a.extension.check
        Actionless -> assertFailure "no actions"
    isFailure r = case r of
        Failure _ -> True
        _ -> False

-------------------------------------------------------------------------------
-- The scenario, on any lab

data QMember = QMember
    { qm_config :: Patroni.PatroniConfig
    , qm_rest :: Text
    -- ^ its REST API, host:port, from the test process
    }

data QuorumLab = QuorumLab
    { ql_members :: [QMember]
    , ql_etcd :: [Int]
    -- ^ the etcd members, by number; three of them
    , ql_psql :: Text -> String -> IO (Maybe String)
    -- ^ one statement on the member's Postgres, bounded in time; 'Nothing' when it failed or did not answer
    , ql_stop_etcd :: Int -> IO ()
    , ql_start_etcd :: Int -> IO ()
    , ql_freeze :: Text -> IO ()
    -- ^ the member's Patroni stops answering anything; its Postgres keeps running
    , ql_thaw :: Text -> IO ()
    , ql_failsafe_key :: IO (Maybe Value)
    -- ^ the DCS's @\/failsafe@ key, read from etcd while it has quorum
    , ql_logs :: IO String
    }

names :: QuorumLab -> [Text]
names lab = Patroni.pat_name . qm_config <$> lab.ql_members

reached :: QMember -> Patroni.PatroniConfig
reached m = m.qm_config{Patroni.pat_rest_connect_address = m.qm_rest}

httpGet :: Text -> Text -> IO (Maybe (Int, C8.ByteString))
httpGet hostPort path = do
    r <- try $ do
        mgr <- newManager defaultManagerSettings{managerResponseTimeout = responseTimeoutMicro 5000000}
        req <- parseRequest (Text.unpack ("http://" <> hostPort <> path))
        resp <- httpLbs req mgr
        pure (statusCode (responseStatus resp), LByteString.toStrict (responseBody resp))
    pure (either (\(_ :: SomeException) -> Nothing) Just r)

roles :: QuorumLab -> IO [(Text, Maybe Text)]
roles lab = forM lab.ql_members $ \m -> do
    st <- httpGet m.qm_rest "/patroni"
    pure (m.qm_config.pat_name, st >>= \(_, b) -> either (const Nothing) Patroni.ps_role (Patroni.parseStatus b))

isLeaderRole :: Text -> Bool
isLeaderRole r = r `elem` ["primary", "leader", "master"]

failWithLogs :: QuorumLab -> String -> IO a
failWithLogs lab what = lab.ql_logs >>= \l -> assertFailure (what <> "\n" <> l)

-- | Every member healthy (its own check, from the test process), exactly one writable, and that one takes a write; returns it.
awaitSettled :: QuorumLab -> String -> IO Text
awaitSettled lab tag = do
    deadline <- addUTCTime 240 <$> getCurrentTime
    let go lastSeen = do
            checks <- forM lab.ql_members (Patroni.checkMember . reached)
            rs <- roles lab
            now <- getCurrentTime
            let ls = [n | (n, Just r) <- rs, isLeaderRole r]
            ok <- case ls of
                [l] | all (== Success) checks -> do
                    w <- lab.ql_psql l ("INSERT INTO canary VALUES ('" <> tag <> "') RETURNING 1")
                    pure (if w == Just "1" then Just l else Nothing)
                _ -> pure Nothing
            case ok of
                Just l -> pure l
                Nothing
                    | now > deadline -> failWithLogs lab ("the cluster did not settle (" <> tag <> "); last: " <> show lastSeen)
                    | otherwise -> threadDelay 2000000 >> go (checks, rs)
    go ([], [])

-- | One write on each member, every two seconds or so, for @seconds@ from @since@.
sampleWrites :: QuorumLab -> String -> UTCTime -> Double -> IO [WriteSample]
sampleWrites lab tag since seconds = go (0 :: Int) []
  where
    go i acc = do
        now <- getCurrentTime
        let t = realToFrac (diffUTCTime now since) :: Double
        if t > seconds
            then pure (reverse acc)
            else do
                ss <- forM (names lab) $ \n -> do
                    at <- getCurrentTime
                    r <- lab.ql_psql n ("INSERT INTO canary VALUES ('" <> tag <> "-" <> show i <> "') RETURNING 1")
                    pure (WriteSample (realToFrac (diffUTCTime at since)) n (r == Just "1"))
                threadDelay 1500000
                go (i + 1) (reverse ss <> acc)

-- | How long Patroni is given to demote: ttl (30) + loop_wait (10) + retry_timeout (10) + slack (10).
demoteBound :: Double
demoteBound = 60

note :: String -> IO ()
note s = hPutStrLn stderr ("NOTE: " <> s)

{- | T5 on a lab whose members are up and replicating, on a cluster that the
builtin's fragment bootstrapped: @failsafe_mode@ on from the start, with no
cluster config declared. Then the cluster config node turns it off and the
same loss is repeated.
-}
t5 :: QuorumLab -> IO ()
t5 lab = do
    let ms = lab.ql_members
        rm = RollingMaintenance "demo" [(m.qm_config.pat_name, m.qm_rest) | m <- ms] Nothing Nothing 180
        optOut = clusterConfig (ClusterConfig [failsafeMode False] rm)
        [_, e2, e3] = lab.ql_etcd

    -- the default, as a new cluster sees it: failsafe_mode on in the DCS, from bootstrap alone
    leader0 <- awaitSettled lab "settled"
    cfg <- httpGet (head ms).qm_rest "/config"
    case cfg >>= \(_, b) -> decodeStrict b of
        Just v | v /= Object KeyMap.empty -> assertEqual "a new cluster's default: failsafe_mode on in /config" (Just (Bool True)) (lookupPath ["failsafe_mode"] v)
        _ -> failWithLogs lab ("no /config: " <> show cfg)
    -- the leader records who it must reach in the DCS once it runs with failsafe_mode on
    deadline <- addUTCTime 60 <$> getCurrentTime
    let awaitKey = do
            k <- lab.ql_failsafe_key
            now <- getCurrentTime
            case k of
                Just (Object o) | sort (Key.toText <$> KeyMap.keys o) == sort (names lab) -> pure ()
                _
                    | now > deadline -> failWithLogs lab ("the DCS's /failsafe key never listed every member; last: " <> show k)
                    | otherwise -> threadDelay 2000000 >> awaitKey
    awaitKey
    note ("T5 starts with " <> Text.unpack leader0 <> " leading, failsafe_mode on from bootstrap")

    -- on: stop two of three etcd members; the leader keeps writing while it reaches every member
    lostOn <- getCurrentTime
    lab.ql_stop_etcd e2
    lab.ql_stop_etcd e3
    on <- sampleWrites lab "on" lostOn (3 * 30)
    note ("failsafe on: " <> Text.unpack leader0 <> " took " <> show (length [() | s <- on, s.ws_member == leader0, s.ws_accepted]) <> " writes over 90s without quorum")
    unless (null (keptWritingProblems leader0 on)) $
        failWithLogs lab ("T5, failsafe on: " <> show (keptWritingProblems leader0 on) <> "\nsamples: " <> show on)

    -- ... and only while it reaches every member: freeze the other member's Patroni
    let [other] = filter (/= leader0) (names lab)
    frozenAt <- getCurrentTime
    lab.ql_freeze other
    unreached <- sampleWrites lab "unreached" frozenAt (demoteBound + 20)
    lab.ql_thaw other
    note ("failsafe on, " <> Text.unpack other <> " out of reach: " <> Text.unpack leader0 <> " last took a write " <> show (lastAcceptedBy leader0 unreached) <> "s after")
    unless (null (readOnlyProblems demoteBound unreached)) $
        failWithLogs lab ("T5, failsafe on, a member out of reach: " <> show (readOnlyProblems demoteBound unreached) <> "\nsamples: " <> show unreached)
    lab.ql_start_etcd e2
    lab.ql_start_etcd e3
    leader1 <- awaitSettled lab "back-1"

    -- off, through the cluster config node: one DCS key, nothing restarted
    ok <- runUp optOut
    unless ok $ failWithLogs lab "the failsafe_mode opt-out's run up failed"
    top <- case optOut.node of
        Actions a -> pure a.extension
        Actionless -> assertFailure "no actions"
    assertEqual "opt-out check" Success =<< top.check
    leader2 <- awaitSettled lab "opted-out"
    when (leader2 /= leader1) $ note ("the opt-out moved the leader from " <> Text.unpack leader1 <> " to " <> Text.unpack leader2)

    -- off: the same loss; the leader goes read-only
    lostOff <- getCurrentTime
    lab.ql_stop_etcd e2
    lab.ql_stop_etcd e3
    off <- sampleWrites lab "off" lostOff (demoteBound + 20)
    note ("failsafe off: " <> Text.unpack leader2 <> " last took a write " <> show (lastAcceptedBy leader2 off) <> "s after quorum was lost")
    unless (null (readOnlyProblems demoteBound off)) $
        failWithLogs lab ("T5, failsafe off: " <> show (readOnlyProblems demoteBound off) <> "\nsamples: " <> show off)

    lab.ql_start_etcd e2
    lab.ql_start_etcd e3
    void (awaitSettled lab "back-2")

-------------------------------------------------------------------------------
-- Layer 2: one container, three etcd members, two Patroni members

sandboxTests :: TestTree
sandboxTests =
    testGroup
        "Patroni T5 (Layer 2, three etcd and two Patroni members in a podman sandbox)"
        [ testCase "T5: a new cluster bootstraps with failsafe on and keeps writing through two of three etcd members stopped; turned off, it goes read-only" sandboxScenario
        ]

sandboxMember :: String -> Int -> Int -> Text -> Patroni.PatroniConfig
sandboxMember name port rest version =
    Patroni.PatroniConfig
        { Patroni.pat_scope = "demo"
        , Patroni.pat_namespace = "/service/"
        , Patroni.pat_name = Text.pack name
        , Patroni.pat_etcd_hosts = ["127.0.0.1:" <> Text.pack (show (etcdClientPort i)) | i <- [1, 2, 3]]
        , Patroni.pat_etcd_tls = Nothing
        , Patroni.pat_rest_listen = "0.0.0.0:" <> Text.pack (show rest)
        , Patroni.pat_rest_connect_address = "127.0.0.1:" <> Text.pack (show rest)
        , Patroni.pat_pg_version = version
        , Patroni.pat_pg_cluster = Text.pack name
        , Patroni.pat_pg_listen = "127.0.0.1:" <> Text.pack (show port)
        , Patroni.pat_pg_connect_address = "127.0.0.1:" <> Text.pack (show port)
        , Patroni.pat_pg_hba = ["local all all peer", "host all all 127.0.0.1/32 scram-sha-256", "host replication replicator 127.0.0.1/32 scram-sha-256"]
        , Patroni.pat_bootstrap_parameters = Patroni.defaultBootstrapParameters
        , Patroni.pat_config_dir = "/etc/patroni-" <> name
        , Patroni.pat_secrets_file = "/etc/patroni-" <> name <> "/secrets.yml"
        , Patroni.pat_user = "postgres"
        , Patroni.pat_binary = "/usr/bin/patroni"
        , Patroni.pat_ready_timeout_seconds = 60
        , Patroni.pat_archive = Nothing
        , Patroni.pat_tags = Patroni.noTags
        , Patroni.pat_failsafe_at_bootstrap = True
        }

etcdClientPort, etcdPeerPort :: Int -> Int
etcdClientPort i = 2279 + 100 * i
etcdPeerPort i = 2280 + 100 * i

imageTag :: String
imageTag = "localhost/salmon-test-patroni-quorum:1"

containerfile :: String
containerfile =
    unlines
        [ "FROM docker.io/library/debian:trixie"
        , "RUN apt-get update && DEBIAN_FRONTEND=noninteractive apt-get install -y --no-install-recommends postgresql postgresql-client patroni python3-etcd etcd-server etcd-client curl procps ca-certificates && apt-get clean && pg_dropcluster --stop $(ls /usr/lib/postgresql | sort -n | tail -n1) main"
        ]

podman :: [String] -> IO (ExitCode, String, String)
podman args = readProcessWithExitCode "podman" args ""

sandboxScenario :: IO ()
sandboxScenario = requireExecutable "podman" $ withTempDir $ \dir -> do
    writeFile (dir </> "Containerfile") containerfile
    (bcode, bout, berr) <- podman ["build", "-q", "-t", imageTag, "-f", dir </> "Containerfile", dir]
    unless (bcode == ExitSuccess) $ assertFailure ("podman build failed:\n" <> bout <> berr)
    hostA <- freeTcpPort
    hostB <- freeTcpPort
    name <- Text.unpack . Podman.getContainerName <$> freshContainerName
    let start = do
            -- --init: Patroni starts the postmaster detached, so PID 1 inherits it and must reap it when a
            -- demotion stops it; a `sleep` as PID 1 leaves a zombie that Patroni's stop waits on forever
            (code, _, err) <-
                podman
                    [ "run", "-d", "--init", "--name", name
                    , "-p", "127.0.0.1:" <> Text.unpack hostA <> ":8008"
                    , "-p", "127.0.0.1:" <> Text.unpack hostB <> ":8009"
                    , imageTag, "sleep", "infinity"
                    ]
            unless (code == ExitSuccess) $ assertFailure ("podman run: " <> err)
    bracket start (const (void (podman ["rm", "-f", "-t", "0", name]))) $ \_ -> do
        let exec user args = readProcessWithExitCode "podman" (["exec", "-i", "--user", user, name] <> args) ""
            sh user script = do
                (code, out, err) <- exec user ["bash", "-c", script]
                unless (code == ExitSuccess) $ assertFailure (script <> " failed:\n" <> out <> "\n" <> err)
                pure out
            write path contents = do
                (code, _, err) <- readProcessWithExitCode "podman" ["exec", "-i", name, "bash", "-c", "cat > " <> path] contents
                unless (code == ExitSuccess) $ assertFailure ("writing " <> path <> " failed: " <> err)
        version <- Text.pack . head . lines <$> sh "root" "ls /usr/lib/postgresql | sort -n | tail -n1"
        let a = QMember (sandboxMember "a" 5432 8008 version) ("127.0.0.1:" <> hostA)
            b = QMember (sandboxMember "b" 5433 8009 version) ("127.0.0.1:" <> hostB)
            portOf n = if n == "a" then 5432 else 5433 :: Int
            cluster = Text.unpack (Text.intercalate "," ["e" <> tshow i <> "=http://127.0.0.1:" <> tshow (etcdPeerPort i) | i <- [1, 2, 3]])
            etcdCmd i =
                unwords
                    [ "etcd --name e" <> show i
                    , "--data-dir /var/lib/etcd-q/e" <> show i
                    , "--listen-peer-urls http://127.0.0.1:" <> show (etcdPeerPort i)
                    , "--initial-advertise-peer-urls http://127.0.0.1:" <> show (etcdPeerPort i)
                    , "--listen-client-urls http://127.0.0.1:" <> show (etcdClientPort i)
                    , "--advertise-client-urls http://127.0.0.1:" <> show (etcdClientPort i)
                    , "--initial-cluster " <> cluster
                    , "--initial-cluster-state new --initial-cluster-token salmon-t5"
                    ]
            startEtcd i = void (sh "postgres" ("nohup " <> etcdCmd i <> " >> /tmp/etcd-e" <> show i <> ".log 2>&1 &"))
            -- by pid, inside the container; waits until it is gone so that "stopped" means stopped
            stopEtcd i =
                void . sh "root" $
                    "p=$(pgrep -f '^etcd --name e" <> show i <> " '); [ -n \"$p\" ] && kill $p; for _ in $(seq 50); do kill -0 $p 2>/dev/null || exit 0; sleep 0.2; done; exit 1"
            patroniPid n = "$(pgrep -o -f '[/]usr/bin/patroni /etc/patroni-" <> Text.unpack n <> "$')"
            endpoints = intercalateS "," ["http://127.0.0.1:" <> show (etcdClientPort i) | i <- [1, 2, 3 :: Int]]
            lab =
                QuorumLab
                    { ql_members = [a, b]
                    , ql_etcd = [1, 2, 3]
                    , ql_psql = \n q -> do
                        (code, out, _) <- exec "postgres" ["timeout", "10", "psql", "-X", "-p", show (portOf n), "-v", "ON_ERROR_STOP=1", "-qtAc", q]
                        pure (if code == ExitSuccess then Just (lastLine out) else Nothing)
                    , ql_stop_etcd = stopEtcd
                    , ql_start_etcd = startEtcd
                    , ql_freeze = \n -> void (sh "root" ("kill -STOP " <> patroniPid n))
                    , ql_thaw = \n -> void (sh "root" ("kill -CONT " <> patroniPid n))
                    , ql_failsafe_key = do
                        (code, out, _) <- exec "postgres" ["etcdctl", "--endpoints=" <> endpoints, "--command-timeout=3s", "get", "/service/demo/failsafe", "--print-value-only"]
                        pure (if code == ExitSuccess then decodeStrict (C8.pack out) else Nothing)
                    , ql_logs = do
                        (_, out, _) <- exec "root" ["bash", "-c", "tail -n 30 /tmp/patroni-a.log; tail -n 30 /tmp/patroni-b.log; tail -n 5 /tmp/etcd-e*.log"]
                        pure out
                    }
            lay :: QMember -> IO ()
            lay m = do
                let c = m.qm_config
                _ <- sh "root" ("mkdir -p " <> c.pat_config_dir <> " " <> Patroni.pgConfigDir c <> " && touch " <> Patroni.pgConfigDir c <> "/postgresql.conf && chown -R postgres " <> c.pat_config_dir <> " " <> Patroni.pgConfigDir c)
                write (Patroni.patroniFile c) (Text.unpack (Patroni.renderPatroni c))
                -- what the builtin's newClusterDefaults writes on a member with no data yet
                write (Patroni.newClusterDefaultsFile c) (Text.unpack Patroni.renderNewClusterDefaults)
                write c.pat_secrets_file secretsFragment
                void (sh "root" ("chown postgres " <> Patroni.patroniFile c <> " " <> c.pat_secrets_file <> " && chmod 0600 " <> c.pat_secrets_file))
            startPatroni n = void (sh "postgres" ("nohup /usr/bin/patroni /etc/patroni-" <> Text.unpack n <> " > /tmp/patroni-" <> Text.unpack n <> ".log 2>&1 &"))
        _ <- sh "root" "mkdir -p /var/lib/etcd-q && chown postgres /var/lib/etcd-q"
        mapM_ startEtcd [1, 2, 3]
        _ <- sh "postgres" ("for _ in $(seq 60); do etcdctl --endpoints=" <> endpoints <> " endpoint health >/dev/null 2>&1 && exit 0; sleep 1; done; etcdctl --endpoints=" <> endpoints <> " endpoint health")
        lay a
        lay b
        startPatroni "a"
        awaitHealthy lab a
        _ <- lab.ql_psql "a" "CREATE TABLE IF NOT EXISTS canary (v text)"
        startPatroni "b"
        awaitHealthy lab b
        t5 lab
  where
    lastLine out = case reverse (filter (not . null) (lines out)) of
        (l : _) -> l
        [] -> ""
    intercalateS sep = foldr1 (\x y -> x <> sep <> y)

tshow :: Int -> Text
tshow = Text.pack . show

awaitHealthy :: QuorumLab -> QMember -> IO ()
awaitHealthy lab m = do
    deadline <- addUTCTime 300 <$> getCurrentTime
    let go = do
            v <- Patroni.checkMember (reached m)
            now <- getCurrentTime
            case v of
                Success -> pure ()
                _
                    | now > deadline -> failWithLogs lab ("member " <> Text.unpack m.qm_config.pat_name <> " never became healthy: " <> show v)
                    | otherwise -> threadDelay 2000000 >> go
    go

-- | Test-only values; the one place a credential is.
secretsFragment :: String
secretsFragment =
    unlines
        [ "postgresql:"
        , "  authentication:"
        , "    superuser:"
        , "      username: postgres"
        , "      password: not-a-secret-1"
        , "    replication:"
        , "      username: replicator"
        , "      password: not-a-secret-2"
        ]

-------------------------------------------------------------------------------
-- Layer 3: the three-VM harness (written, not run here)

vmTests :: TestTree
vmTests =
    testGroup
        "Patroni T5 (Layer 3, three guests)"
        [ testCase "T5: etcd on every guest, two stopped; a new cluster keeps writing with failsafe on from bootstrap, goes read-only once turned off" vmScenario
        ]

-- | A member on a guest: its own address, etcd on every guest, the bridge's /24 admitted.
vmMember :: Text -> Text -> Text -> Patroni.PatroniConfig
vmMember version name addr =
    (sandboxMember (Text.unpack name) 5432 8008 version)
        { Patroni.pat_etcd_hosts = [x <> ":2379" | x <- patroniAddrs]
        , Patroni.pat_rest_connect_address = addr <> ":8008"
        , Patroni.pat_pg_cluster = "main"
        , Patroni.pat_pg_listen = "0.0.0.0:5432"
        , Patroni.pat_pg_connect_address = addr <> ":5432"
        , Patroni.pat_pg_hba =
            [ "local all all peer"
            , "host all all " <> bridgeNet <> " scram-sha-256"
            , "host replication replicator " <> bridgeNet <> " scram-sha-256"
            , "host replication replicator 127.0.0.1/32 scram-sha-256"
            ]
        , Patroni.pat_config_dir = "/etc/patroni"
        , Patroni.pat_secrets_file = "/etc/patroni/secrets.yml"
        , Patroni.pat_ready_timeout_seconds = 120
        }
  where
    bridgeNet = Text.intercalate "." (take 3 (Text.splitOn "." testBridgeCidr.cidrAddr) <> ["0"]) <> "/24"

-- | etcd's data: @\/dev\/shm@, for the reason "Test.PatroniArchiveVmsSpec" gives.
etcdDataDir :: FilePath
etcdDataDir = "/dev/shm/salmon-t5-etcd"

vmScenario :: IO ()
vmScenario = requirePatroniVmPrereqs $
    withPatroniVms $ \vms -> case vms of
        [vm1, _, vm3] -> do
            let [addr1, _, addr3] = patroniAddrs
                run vm script = do
                    (code, out, err) <- sshToVm vm ["bash", "-c", quoteForRemoteShell script]
                    unless (code == ExitSuccess) $ assertFailure (script <> " failed:\n" <> out <> "\n" <> err)
                    pure out
                guest i = vms !! (i - 1)
                cluster = Text.unpack (Text.intercalate "," ["e" <> tshow i <> "=http://" <> x <> ":2380" | (i, x) <- zip [1 ..] patroniAddrs])
                startEtcd i =
                    let x = Text.unpack (patroniAddrs !! (i - 1))
                     in void . run (guest i) . unwords $
                            [ "install -d -o etcd -g etcd -m 0700 " <> etcdDataDir <> " &&"
                            , "systemd-run --collect --unit=salmon-t5-etcd -p User=etcd /usr/bin/etcd --name=e" <> show i
                            , "--data-dir=" <> etcdDataDir
                            , "--listen-peer-urls=http://" <> x <> ":2380 --initial-advertise-peer-urls=http://" <> x <> ":2380"
                            , "--listen-client-urls=http://0.0.0.0:2379 --advertise-client-urls=http://" <> x <> ":2379"
                            , "--initial-cluster=" <> cluster <> " --initial-cluster-state=new --initial-cluster-token=salmon-t5"
                            ]
                stopEtcd i = void (run (guest i) "systemctl stop salmon-t5-etcd")
            version <- Text.pack . takeWhile (/= '\n') <$> run vm1 "ls /usr/lib/postgresql | sort -n | tail -n1"
            let m1 = QMember (vmMember version "n1" addr1) (addr1 <> ":8008")
                m3 = QMember (vmMember version "n3" addr3) (addr3 <> ":8008")
                vmOf n = if n == "n1" then vm1 else vm3
                lab =
                    QuorumLab
                        { ql_members = [m1, m3]
                        , ql_etcd = [1, 2, 3]
                        , ql_psql = \n q -> do
                            (code, out, _) <- sshToVm (vmOf n) ["bash", "-c", quoteForRemoteShell ("timeout 10 runuser -u postgres -- psql -X -p 5432 -v ON_ERROR_STOP=1 -qtAc " <> quoteForRemoteShell q)]
                            pure (if code == ExitSuccess then Just (takeWhile (/= '\n') out) else Nothing)
                        , ql_stop_etcd = stopEtcd
                        , ql_start_etcd = startEtcd
                        , ql_freeze = \n -> void (run (vmOf n) "kill -STOP $(systemctl show -p MainPID --value patroni)")
                        , ql_thaw = \n -> void (run (vmOf n) "kill -CONT $(systemctl show -p MainPID --value patroni)")
                        , ql_failsafe_key = do
                            (code, out, _) <- sshToVm vm1 ["bash", "-c", quoteForRemoteShell "ETCDCTL_API=3 etcdctl --endpoints=http://127.0.0.1:2379 --command-timeout=3s get /service/demo/failsafe --print-value-only"]
                            pure (if code == ExitSuccess then decodeStrict (C8.pack out) else Nothing)
                        , ql_logs = do
                            outs <- forM [vm1, vm3] $ \vm -> do
                                (_, out, _) <- sshToVm vm ["bash", "-c", quoteForRemoteShell "journalctl -u patroni --no-pager | tail -n 40"]
                                pure out
                            pure (unlines outs)
                        }
                layOn :: VmAccess -> QMember -> IO ()
                layOn vm m = do
                    let c = m.qm_config
                    void . run vm . unwords $
                        [ "mkdir -p", c.pat_config_dir, Patroni.pgConfigDir c
                        , "&& touch " <> Patroni.pgConfigDir c <> "/postgresql.conf"
                        , "&& chown -R postgres:postgres", c.pat_config_dir, "/etc/postgresql"
                        ]
                    writeOn vm (Patroni.patroniFile c) (Text.unpack (Patroni.renderPatroni c))
                    writeOn vm (Patroni.newClusterDefaultsFile c) (Text.unpack Patroni.renderNewClusterDefaults)
                    writeOn vm c.pat_secrets_file secretsFragment
                    let unit = Patroni.unitConfig c
                    writeOn vm (Systemd.unitFilePath unit) (Text.unpack (Systemd.render_config unit))
                    void . run vm . unwords $
                        [ "chown postgres:postgres " <> Patroni.patroniFile c <> " " <> c.pat_secrets_file
                        , "&& chmod 0600 " <> c.pat_secrets_file
                        , "&& systemctl mask " <> Text.unpack (Patroni.debianClusterUnit c)
                        , "&& systemctl daemon-reload && systemctl enable --now patroni"
                        ]
            mapM_ startEtcd [1, 2, 3]
            layOn vm1 m1
            awaitHealthy lab m1
            _ <- lab.ql_psql "n1" "CREATE TABLE IF NOT EXISTS canary (v text)"
            layOn vm3 m3
            awaitHealthy lab m3
            t5 lab
            forM_ [(vm1, m1), (vm3, m3)] $ \(vm, m) ->
                void (sshToVm vm ["bash", "-c", quoteForRemoteShell ("systemctl disable --now patroni; systemctl unmask " <> Text.unpack (Patroni.debianClusterUnit m.qm_config))])
            forM_ [1, 2, 3] $ \i -> void (sshToVm (guest i) ["bash", "-c", quoteForRemoteShell ("systemctl stop salmon-t5-etcd; rm -rf " <> etcdDataDir)])
        _ -> assertFailure ("expected three guests, got " <> show (length vms))

writeOn :: VmAccess -> FilePath -> String -> IO ()
writeOn vm path contents =
    withSystemTempDirectory "salmon-t5" $ \dir -> do
        let local = dir </> "f"
        writeFile local contents
        scpToVm vm local path
