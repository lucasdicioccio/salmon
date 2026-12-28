{-# LANGUAGE OverloadedStrings #-}

{- | T1 and T3 of @specs\/pg-patroni.md@: kill the leader's machine, a new
leader appears within the TTL and the old one rejoins as a replica (T1);
afterwards, @run up@ changes nothing: no restart, no configuration write, no
role change, every check answers 'Success' (T3, "salmon does not fight
Patroni").

One scenario ('t1ThenT3'), written against a 'Lab' (what a machine is, how it
is killed and brought back, how a member is reached), and run on two labs:

* __Layer 2__ ('sandboxTests'): two Patroni members and one etcd in one
  podman container, as in "Test.PatroniClusterConfigSpec"'s T4. A "machine"
  is a member's processes: killing it is @SIGKILL@ to its Patroni and its
  postmaster, bringing it back is starting its Patroni again.
* __Layer 3__ ('vmTests'): the three-VM harness ("Test.PatroniVms"), etcd on
  guest 2 and the members on guests 1 and 3 (so killing a member never kills
  the DCS), each member a persistent, enabled @patroni.service@ rendered from
  'Patroni.unitConfig'. Killing the leader's machine is a hard reset
  (@sysrq b@) with its tap taken off the bridge first, so the rebooted guest
  cannot take its lease back before it expires; bringing it back is putting
  the tap back.

__What "run up on every member" is here.__ No binary declaring
'Patroni.patroniMember' exists to run on a guest or in the container, so the
member graph's @up@ is not run. What is asserted instead is what that @up@
would find: each member's @patroni.yml@ on disk is byte for byte
'Patroni.renderPatroni' (the file node has nothing to write) and its top
check ('Patroni.checkMember') answers 'Success' whatever its role. The
controller's graph ('clusterConfig') /is/ run, from the test process, before
and after the failover.

'tests' is Layer 0: the observation's comparison ('t3Changes'), the failover
verdict ('t1Problems') and the role-independence of the member check, as unit
cases and QuickCheck properties.
-}
module Test.PatroniFailoverSpec (
    tests,
    sandboxTests,
    vmTests,
    MemberObservation (..),
    Observation (..),
    t3Changes,
    t1Problems,
    leaders,
    isLeaderRole,
    isReplicaRole,

    -- * Shared with "Test.PatroniPartitionSpec" (T2, T6)
    Lab (..),
    LabMember (..),
    observe,
    awaitObservation,
    awaitQuery,
    awaitHealthy,
    reached,
    sandboxMember,
    secretsFragment,
    withVmLab,
) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (forConcurrently)
import Control.Exception (SomeException, try)
import Control.Monad (forM, forM_, unless, void)
import Data.Aeson (Value (..), decodeStrict, eitherDecodeStrict, encode, object, (.=))
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString.Char8 as C8
import qualified Data.ByteString.Lazy as LByteString
import Data.List (find, isInfixOf, nub, sortOn)
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (UTCTime, addUTCTime, diffUTCTime, getCurrentTime)
import Network.HTTP.Client (defaultManagerSettings, httpLbs, managerResponseTimeout, newManager, parseRequest, responseBody, responseStatus, responseTimeoutMicro)
import Network.HTTP.Types.Status (statusCode)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
import System.IO.Temp (withSystemTempDirectory)
import System.Process (readProcessWithExitCode)
import System.Timeout (timeout)
import Test.QuickCheck (Gen, chooseInt, elements, forAll, listOf1, shuffle, suchThat, (===))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (HUnitFailure, assertBool, assertEqual, assertFailure, testCase)
import Test.Tasty.QuickCheck (testProperty)

import Salmon.Actions.UpDown (CheckResult (..))
import Salmon.Builtin.Extension
import Salmon.Builtin.Nodes.LinuxBridge (Cidr (..))
import qualified Salmon.Builtin.Nodes.Patroni as Patroni
import Salmon.Builtin.Nodes.Patroni.ClusterConfig (ClusterConfig (..), Setting, clusterConfig, parameter)
import Salmon.Builtin.Nodes.Patroni.RollingMaintenance (RollingMaintenance (..))
import qualified Salmon.Builtin.Nodes.Podman as Podman
import qualified Salmon.Builtin.Nodes.Systemd as Systemd
import Salmon.Op.Actions (Act (..), Actions (..))
import Salmon.Op.OpGraph (OpGraph (..))

import Test.Harness
import Test.PatroniVms

-------------------------------------------------------------------------------
-- What is observed, and what T1 and T3 make of it (pure)

{- | One member as seen from outside, at one moment. Every field is 'Nothing'
when it could not be read (a member that does not answer is observed, not
skipped), so a member going away is a change like any other.
-}
data MemberObservation = MemberObservation
    { mo_name :: Text
    , mo_role :: Maybe Text
    -- ^ @GET \/patroni@'s @role@
    , mo_postmaster :: Maybe Text
    -- ^ @pg_postmaster_start_time()@: a Postgres restart changes it
    , mo_patroni :: Maybe Text
    -- ^ the Patroni process's pid: a Patroni restart changes it
    , mo_config :: Maybe Text
    -- ^ @patroni.yml@ on disk: digest and modification time, so a write of the same bytes still shows
    }
    deriving (Eq, Show)

-- | The cluster at one moment: every member, and the DCS's @\/config@.
data Observation = Observation
    { obs_members :: [MemberObservation]
    , obs_dcs_config :: Maybe Value
    }
    deriving (Eq, Show)

-- | @primary@ is Patroni 3+'s @\/patroni@ word, @leader@ its @\/cluster@ one, @master@ older releases'.
isLeaderRole :: Text -> Bool
isLeaderRole r = r `elem` ["primary", "leader", "master"]

isReplicaRole :: Text -> Bool
isReplicaRole r = r `elem` ["replica", "sync_standby", "standby"]

leaders :: Observation -> [Text]
leaders o = [m.mo_name | m <- o.obs_members, Just r <- [m.mo_role], isLeaderRole r]

{- | T3's verdict: everything that differs between two observations, one line
each, naming the member. Empty means nothing changed. Members are matched by
name, so their order does not matter.
-}
t3Changes :: Observation -> Observation -> [Text]
t3Changes before after =
    [ "member " <> n <> " is gone" | n <- names before, n `notElem` names after
    ]
        <> ["member " <> n <> " appeared" | n <- names after, n `notElem` names before]
        <> concat
            [ memberChanges b a
            | b <- sortOn mo_name before.obs_members
            , Just a <- [find ((== b.mo_name) . mo_name) after.obs_members]
            ]
        <> ["the cluster-wide configuration (/config) changed" | before.obs_dcs_config /= after.obs_dcs_config]
  where
    names :: Observation -> [Text]
    names o = mo_name <$> o.obs_members
    memberChanges :: MemberObservation -> MemberObservation -> [Text]
    memberChanges b a =
        [ b.mo_name <> ": role changed, " <> shown b.mo_role <> " -> " <> shown a.mo_role
        | b.mo_role /= a.mo_role
        ]
            <> [ b.mo_name <> ": Postgres restarted, started " <> shown b.mo_postmaster <> " -> " <> shown a.mo_postmaster
               | b.mo_postmaster /= a.mo_postmaster
               ]
            <> [ b.mo_name <> ": Patroni restarted, pid " <> shown b.mo_patroni <> " -> " <> shown a.mo_patroni
               | b.mo_patroni /= a.mo_patroni
               ]
            <> [ b.mo_name <> ": patroni.yml written, " <> shown b.mo_config <> " -> " <> shown a.mo_config
               | b.mo_config /= a.mo_config
               ]
    shown :: Maybe Text -> Text
    shown = maybe "(nothing)" id

{- | T1's verdict on the observation after a failover, given the member that
led before: exactly one leader, not the old one, and the old one back as a
replica. Empty means T1 holds.
-}
t1Problems :: Text -> Observation -> [Text]
t1Problems old after =
    [ "expected exactly one leader, saw " <> Text.pack (show ls) | length ls /= 1
    ]
        <> ["the old leader " <> old <> " leads again" | old `elem` ls]
        <> case find ((== old) . mo_name) after.obs_members of
            Nothing -> ["the old leader " <> old <> " is not observed at all"]
            Just m
                | Just r <- m.mo_role, isReplicaRole r -> []
                | otherwise -> ["the old leader " <> old <> " is not back as a replica (role " <> fromMaybe "unknown" m.mo_role <> ")"]
  where
    ls = leaders after

-------------------------------------------------------------------------------
-- Layer 0

genName :: Gen Text
genName = elements ["n1", "n2", "n3", "a", "b", "c", "member-7"]

genMaybe :: Gen Text -> Gen (Maybe Text)
genMaybe g = elements [False, True, True, True] >>= \b -> if b then Just <$> g else pure Nothing

genRole :: Gen Text
genRole = elements ["primary", "leader", "replica", "sync_standby", "uninitialized", "demoted"]

genMember :: Text -> Gen MemberObservation
genMember n =
    MemberObservation n
        <$> genMaybe genRole
        <*> genMaybe (elements ["2026-12-18 10:00:00+00", "2026-12-18 10:05:00+00", "2026-12-18 11:00:00+00"])
        <*> genMaybe (Text.pack . show <$> chooseInt (100, 120))
        <*> genMaybe (elements ["abc 1700000000", "abc 1700000100", "def 1700000000"])

genObservation :: Gen Observation
genObservation = do
    ns <- nub <$> listOf1 genName
    ms <- traverse genMember ns
    cfg <- elements [Nothing, Just (object ["ttl" .= (30 :: Int)]), Just (object ["ttl" .= (30 :: Int), "loop_wait" .= (10 :: Int)])]
    pure (Observation ms cfg)

-- | One field of one member made different from what it was.
perturb :: Observation -> Gen (Text, Observation)
perturb o = do
    i <- chooseInt (0, length o.obs_members - 1)
    let m = o.obs_members !! i
        other x = Just (maybe "x" (<> "'") x)
    field <- chooseInt (0, 3)
    let m' = case field of
            0 -> m{mo_role = other m.mo_role}
            1 -> m{mo_postmaster = other m.mo_postmaster}
            2 -> m{mo_patroni = other m.mo_patroni}
            _ -> m{mo_config = other m.mo_config}
    pure (m.mo_name, o{obs_members = take i o.obs_members <> [m'] <> drop (i + 1) o.obs_members})

member :: Text -> Text -> MemberObservation
member n r = MemberObservation n (Just r) (Just "t0") (Just "42") (Just "abc 1")

patroniBody :: Text -> Text -> Text -> Bool -> C8.ByteString
patroniBody scope state role pending =
    LByteString.toStrict . encode $
        object ["state" .= state, "role" .= role, "pending_restart" .= pending, "patroni" .= object ["scope" .= scope, "version" .= ("4.0.7" :: Text)]]

tests :: TestTree
tests =
    testGroup
        "Patroni T1/T3: observations and verdicts"
        [ testCase "the guests' pg_hba lets Patroni ask its own Postgres for its timeline: a cut-off leader rejoins only then" $
            assertBool "refused" (Patroni.localReplicationAdmitted (vmMember "17" "n1" "10.99.0.11" "10.99.0.12") /= Just False)
        , testGroup
            "T3: what changed"
            [ testProperty "an observation compared with itself shows no change" $
                forAll genObservation $ \o -> t3Changes o o === []
            , testProperty "the order members are observed in does not matter" $
                forAll genObservation $ \o -> forAll (shuffle o.obs_members) $ \ms ->
                    t3Changes o o{obs_members = ms} === []
            , testProperty "any one field of any one member changing is reported, naming that member" $
                forAll genObservation $ \o -> forAll (perturb o) $ \(n, o') ->
                    let cs = t3Changes o o'
                     in length cs == 1 && (n <> ": ") `Text.isPrefixOf` head cs
            , testProperty "a change is reported whichever side is called before" $
                forAll genObservation $ \o -> forAll (perturb o) $ \(_, o') ->
                    length (t3Changes o o') === length (t3Changes o' o)
            , testCase "a member that stops answering is a change, not a skip" $ do
                let before = Observation [member "a" "primary", member "b" "replica"] Nothing
                    after = before{obs_members = [member "a" "primary", MemberObservation "b" Nothing Nothing Nothing (Just "abc 1")]}
                assertEqual "" 3 (length (t3Changes before after))
            , testCase "a member gone or appeared, and the DCS config, are changes" $ do
                let before = Observation [member "a" "primary", member "b" "replica"] (Just (object ["ttl" .= (30 :: Int)]))
                    after = Observation [member "a" "primary", member "c" "replica"] (Just (object ["ttl" .= (20 :: Int)]))
                assertEqual
                    ""
                    ["member b is gone", "member c appeared", "the cluster-wide configuration (/config) changed"]
                    (t3Changes before after)
            , testCase "a role change is named as one" $
                assertEqual
                    ""
                    ["b: role changed, replica -> primary"]
                    (t3Changes (Observation [member "b" "replica"] Nothing) (Observation [member "b" "primary"] Nothing))
            ]
        , testGroup
            "T1: the failover's verdict"
            [ testCase "a new leader and the old one a replica: holds" $
                assertEqual "" [] (t1Problems "a" (Observation [member "a" "replica", member "b" "primary"] Nothing))
            , testCase "the old leader still leading" $
                assertBool "" (not (null (t1Problems "a" (Observation [member "a" "primary", member "b" "replica"] Nothing))))
            , testCase "two leaders" $
                assertBool "" (not (null (t1Problems "a" (Observation [member "a" "primary", member "b" "leader"] Nothing))))
            , testCase "no leader" $
                assertBool "" (not (null (t1Problems "a" (Observation [member "a" "replica", member "b" "replica"] Nothing))))
            , testCase "the old leader not back" $
                assertEqual
                    ""
                    ["the old leader a is not back as a replica (role unknown)"]
                    (t1Problems "a" (Observation [MemberObservation "a" Nothing Nothing Nothing Nothing, member "b" "primary"] Nothing))
            , testProperty "holds exactly when one member other than the old leader leads and the old one replicates" $
                forAll genObservation $ \o -> forAll (elements (mo_name <$> o.obs_members)) $ \old ->
                    let ls = leaders o
                        oldRole = (find ((== old) . mo_name) o.obs_members) >>= mo_role
                        expected = length ls == 1 && old `notElem` ls && maybe False isReplicaRole oldRole
                     in null (t1Problems old o) === expected
            , testCase "the role words of Patroni 4 are read: /patroni primary, /cluster leader" $ do
                assertBool "primary" (isLeaderRole "primary")
                assertBool "leader" (isLeaderRole "leader")
                assertBool "replica" (isReplicaRole "replica" && not (isLeaderRole "replica"))
                assertBool "uninitialized is neither" (not (isLeaderRole "uninitialized") && not (isReplicaRole "uninitialized"))
            ]
        , testGroup
            "T3 constrains the member check: the role is never judged"
            [ testProperty "the verdict is the same whichever role the member reports" $
                forAll (elements ["running", "starting", "restarting", "stopped", "crashed", "creating replica"]) $ \state ->
                    forAll (elements [200, 503]) $ \health ->
                        forAll (elements [False, True]) $ \pending ->
                            forAll ((,) <$> elements roles <*> elements roles) $ \(r1, r2) ->
                                Patroni.interpretMember "demo" health (patroniBody "demo" state r1 pending)
                                    === Patroni.interpretMember "demo" health (patroniBody "demo" state r2 pending)
            , testCase "after a failover both the new leader and the old one, now a replica, are Success" $ do
                assertEqual "new leader" Success (Patroni.interpretMember "demo" 200 (patroniBody "demo" "running" "primary" False))
                assertEqual "old leader, replica" Success (Patroni.interpretMember "demo" 200 (patroniBody "demo" "running" "replica" False))
            , testCase "a member rejoining (creating replica, or starting after a rewind) is Unknown, which restarts nothing" $ do
                assertEqual "" Unknown (Patroni.interpretMember "demo" 503 (patroniBody "demo" "creating replica" "replica" False))
                assertEqual "" Unknown (Patroni.interpretMember "demo" 503 (patroniBody "demo" "starting" "replica" False))
            , testProperty "a member's declaration is the same text whatever it has become: its patroni.yml names no role" $
                forAll ((,) <$> elements ["n1", "n2", "n3"] <*> chooseInt (13, 18)) $ \(n, v) ->
                    let yml = Patroni.renderPatroni (vmMember (Text.pack (show v)) n (patroniAddrs !! 0) (patroniAddrs !! 1))
                     in not (any (`Text.isInfixOf` yml) ["primary", "leader", "master"])
            ]
        ]
  where
    roles = ["primary", "leader", "replica", "sync_standby", "standby_leader"]

ext :: Op -> Extension
ext o = case o.node of
    Actions a -> a.extension
    Actionless -> error "no actions"

-------------------------------------------------------------------------------
-- The scenario, on any lab

-- | A member as laid on its machine, and how the test process reaches it.
data LabMember = LabMember
    { lm_config :: Patroni.PatroniConfig
    -- ^ what is rendered on the machine
    , lm_rest :: Text
    -- ^ its REST API, host:port, from the test process
    }

data Lab = Lab
    { lab_members :: [LabMember]
    , lab_shell :: Text -> String -> IO String
    -- ^ a script, as root, on the named member's machine; a non-zero exit fails the test
    , lab_psql :: Text -> String -> IO (Maybe String)
    -- ^ one query on the named member's Postgres; 'Nothing' when it does not answer
    , lab_kill :: Text -> IO ()
    -- ^ kill the named member's machine
    , lab_revive :: Text -> IO ()
    -- ^ bring it back (its Patroni starts as it would at boot)
    , lab_logs :: IO String
    -- ^ whatever says why, for a failure's text
    }

-- | The controller: one reload-only parameter, so declaring it restarts nothing.
declared :: [Setting]
declared = [parameter "work_mem" "8MB"]

controller :: [(Text, Text)] -> ClusterConfig
controller members = ClusterConfig declared (RollingMaintenance "demo" members Nothing Nothing 180)

memberNamed :: Lab -> Text -> LabMember
memberNamed lab n = case find ((== n) . Patroni.pat_name . lm_config) lab.lab_members of
    Just m -> m
    Nothing -> error ("no member " <> Text.unpack n)

-- | The member's config with its REST address as the test process reaches it.
reached :: LabMember -> Patroni.PatroniConfig
reached m = m.lm_config{Patroni.pat_rest_connect_address = m.lm_rest}

httpGet :: Text -> Text -> IO (Maybe (Int, C8.ByteString))
httpGet hostPort path = fmap (fromMaybe Nothing) . timeout 6000000 $ do
    -- the overall bound covers the connect too: a guest whose tap is off the bridge never answers the SYN
    r <- try $ do
        mgr <- newManager defaultManagerSettings{managerResponseTimeout = responseTimeoutMicro 5000000}
        req <- parseRequest (Text.unpack ("http://" <> hostPort <> path))
        resp <- httpLbs req mgr
        pure (statusCode (responseStatus resp), LByteString.toStrict (responseBody resp))
    pure (either (\(_ :: SomeException) -> Nothing) Just r)

observe :: Lab -> IO Observation
observe lab = do
    -- the members concurrently, so a machine that does not answer delays the observation by one timeout, not one per probe
    ms <- forConcurrently lab.lab_members $ \m -> do
        let c = m.lm_config
            n = c.pat_name
        st <- httpGet m.lm_rest "/patroni"
        let role = st >>= \(_, b) -> either (const Nothing) Patroni.ps_role (Patroni.parseStatus b)
        started <- lab.lab_psql n "SELECT pg_postmaster_start_time()::text"
        pid <- shell n ("pgrep -o -f '[/]usr/bin/patroni " <> c.pat_config_dir <> "$' || true")
        cfg <- shell n ("f=" <> Patroni.patroniFile c <> "; [ -e $f ] && echo $(sha256sum < $f | cut -c1-16) $(stat -c %Y $f) || true")
        pure (MemberObservation n role (Text.pack <$> started) pid cfg)
    dcs <- firstJust [httpGet m.lm_rest "/config" | m <- lab.lab_members]
    pure (Observation ms (dcs >>= \(code, b) -> if code == 200 then decodeStrict b else Nothing))
  where
    -- a machine that does not answer (a killed guest, its tap off the bridge) is observed as nothing,
    -- as its Postgres and REST API are; any other observation of it then differs ('t3Changes')
    shell n script = either (\(_ :: HUnitFailure) -> Nothing) nonEmpty <$> try (lab.lab_shell n script)
    nonEmpty s = case takeWhile (/= '\n') s of
        "" -> Nothing
        l -> Just (Text.pack l)
    firstJust [] = pure Nothing
    firstJust (a : as) = a >>= maybe (firstJust as) (pure . Just)

{- | Polls until the predicate holds of an observation; fails with the last one and the lab's logs.

The time returned is when that observation /started/: the members are probed
concurrently, so what a member that answers says is read at once, while the
observation itself lasts as long as the slowest probe (a probe of a machine
that does not answer runs to its timeout, several seconds on a VM).
-}
awaitObservation :: Lab -> String -> Int -> (Observation -> Bool) -> IO (Observation, UTCTime)
awaitObservation lab what seconds ok = do
    deadline <- addUTCTime (fromIntegral seconds) <$> getCurrentTime
    let go = do
            started <- getCurrentTime
            o <- observe lab
            now <- getCurrentTime
            if ok o
                then pure (o, started)
                else
                    if now > deadline
                        then do
                            logs <- lab.lab_logs
                            assertFailure (what <> " not within " <> show seconds <> "s; last observed: " <> show o <> "\n" <> logs)
                        else threadDelay 1000000 >> go
    go

awaitQuery :: Lab -> Text -> String -> String -> IO ()
awaitQuery lab n q expected = do
    deadline <- addUTCTime 120 <$> getCurrentTime
    let go lastSeen = do
            got <- lab.lab_psql n q
            now <- getCurrentTime
            case got of
                Just v | v == expected -> pure ()
                _
                    | now > deadline -> do
                        logs <- lab.lab_logs
                        assertFailure (Text.unpack n <> ": " <> q <> " never answered " <> expected <> "; last: " <> show lastSeen <> "\n" <> logs)
                    | otherwise -> threadDelay 1000000 >> go got
    go Nothing

-- | The member check from the test process, polled to 'Success'.
awaitHealthy :: Lab -> LabMember -> IO ()
awaitHealthy lab m = do
    deadline <- addUTCTime 300 <$> getCurrentTime
    let go = do
            v <- Patroni.checkMember (reached m)
            now <- getCurrentTime
            case v of
                Success -> pure ()
                _
                    | now > deadline -> do
                        logs <- lab.lab_logs
                        assertFailure ("member " <> Text.unpack m.lm_config.pat_name <> " never became healthy: " <> show v <> "\n" <> logs)
                    | otherwise -> threadDelay 2000000 >> go
    go

{- | T1, then T3, on a lab whose members are already up and replicating.

The bound on the failover is the DCS's @ttl@ (30s) plus one @loop_wait@
(10s) plus 10s of slack: the lease was last refreshed up to a @loop_wait@
before the kill, and the surviving member acts on its next loop. The time
taken is in the failure's text either way.
-}
t1ThenT3 :: Lab -> IO ()
t1ThenT3 lab = do
    let ms = lab.lab_members
        names = Patroni.pat_name . lm_config <$> ms
        ctl = controller [(m.lm_config.pat_name, m.lm_rest) | m <- ms]
        top = ext (clusterConfig ctl)

    -- the controller's declaration is in place before anything happens
    ok0 <- runUp (clusterConfig ctl)
    unless ok0 $ lab.lab_logs >>= \l -> assertFailure ("the controller's first run up failed\n" <> l)
    assertEqual "controller check before" Success =<< top.check

    (before, _) <- awaitObservation lab "one leader, every other member a replica" 120 $ \o ->
        length (leaders o) == 1 && length [() | m <- o.obs_members, Just r <- [m.mo_role], isReplicaRole r] == length ms - 1
    let old = head (leaders before)
        survivors = filter (/= old) names
    void $ lab.lab_psql old "CREATE TABLE IF NOT EXISTS canary (v text); INSERT INTO canary VALUES ('before')"
    forM_ survivors $ \n -> awaitQuery lab n "SELECT string_agg(v, ',') FROM canary" "before"

    -- T1: kill the leader's machine; the clock starts once it is cut off (on a VM, its tap off the bridge)
    lab.lab_kill old
    killedAt <- getCurrentTime
    (promoted, promotedAt) <- awaitObservation lab "a new leader" 50 $ \o ->
        case leaders o of
            [l] -> l /= old
            _ -> False
    let took = realToFrac (diffUTCTime promotedAt killedAt) :: Double
        new = head (leaders promoted)
    hPutStrLn stderr ("NOTE: " <> Text.unpack new <> " leads " <> show took <> "s after " <> Text.unpack old <> "'s machine was killed")
    assertBool ("a new leader within ttl + loop_wait + slack, took " <> show took <> "s") (took <= 50)
    awaitQuery lab new "SELECT pg_is_in_recovery()" "f"
    _ <- lab.lab_psql new "INSERT INTO canary VALUES ('after')"
    awaitQuery lab new "SELECT string_agg(v, ',' ORDER BY v) FROM canary" "after,before"

    -- the old machine comes back and rejoins as a replica of the new leader
    lab.lab_revive old
    awaitHealthy lab (memberNamed lab old)
    (rejoined, _) <- awaitObservation lab "the old leader back as a replica" 180 (null . t1Problems old)
    assertEqual "T1" [] (t1Problems old rejoined)
    awaitQuery lab new "SELECT count(*) FROM pg_stat_replication WHERE state = 'streaming'" (show (length ms - 1))
    awaitQuery lab old "SELECT string_agg(v, ',' ORDER BY v) FROM canary" "after,before"

    -- T3: run up again changes nothing, and every check answers Success
    settled <- observe lab
    ok1 <- runUp (clusterConfig ctl)
    unless ok1 $ lab.lab_logs >>= \l -> assertFailure ("the controller's run up after the failover failed\n" <> l)
    forM_ ms $ \m -> do
        assertEqual ("member check, " <> Text.unpack m.lm_config.pat_name) Success =<< Patroni.checkMember (reached m)
        onDisk <- lab.lab_shell m.lm_config.pat_name ("cat " <> Patroni.patroniFile m.lm_config)
        assertEqual
            ("patroni.yml on " <> Text.unpack m.lm_config.pat_name <> " is what is declared: its file node has nothing to write")
            (Text.unpack (Patroni.renderPatroni m.lm_config))
            onDisk
    assertEqual "controller check after" Success =<< top.check
    -- long enough for Patroni to act on anything the pass might have set off
    threadDelay 12000000
    after <- observe lab
    assertEqual "T3: nothing changed (no restart, no config write, no role change)" [] (t3Changes settled after)
    assertEqual "T3: the new leader still leads" [new] (leaders after)

-------------------------------------------------------------------------------
-- Layer 2: one container, two members, one etcd

sandboxTests :: TestTree
sandboxTests =
    testGroup
        "Patroni T1/T3 (Layer 2, two Patroni members in a podman sandbox)"
        [ testCase "T1: kill the leader, a new one within the TTL, the old one rejoins as a replica; T3: run up changes nothing" sandboxScenario
        ]

sandboxMember :: String -> Int -> Int -> Text -> Patroni.PatroniConfig
sandboxMember name port rest version =
    Patroni.PatroniConfig
        { Patroni.pat_scope = "demo"
        , Patroni.pat_namespace = "/service/"
        , Patroni.pat_name = Text.pack name
        , Patroni.pat_etcd_hosts = ["127.0.0.1:2379"]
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

sandboxScenario :: IO ()
sandboxScenario = requireExecutable "podman" $ do
    hostA <- freeTcpPort
    hostB <- freeTcpPort
    let pm h g = Podman.PortMapping h g Podman.TCPPort
    withContainerPorts (Podman.Image "debian:trixie") [pm hostA "8008", pm hostB "8009"] $ \cid -> do
        let exec user args = readProcessWithExitCode "podman" (["exec", "-i", "--user", user, cid] <> args) ""
            sh user script = do
                (code, out, err) <- exec user ["bash", "-c", script]
                unless (code == ExitSuccess) $ assertFailure (script <> " failed:\n" <> out <> "\n" <> err)
                pure out
            write path contents = do
                (code, _, err) <- readProcessWithExitCode "podman" ["exec", "-i", cid, "bash", "-c", "cat > " <> path] contents
                unless (code == ExitSuccess) $ assertFailure ("writing " <> path <> " failed: " <> err)
        podmanExec_ cid ["apt-get", "update", "-qq"]
        podmanExec_ cid ["bash", "-c", "DEBIAN_FRONTEND=noninteractive apt-get install -y -qq postgresql patroni python3-etcd etcd-server curl procps"]
        version <- Text.pack . head . lines <$> sh "root" "ls /usr/lib/postgresql | sort -n | tail -n1"
        _ <- sh "root" ("pg_dropcluster --stop " <> Text.unpack version <> " main || true")
        let a = LabMember (sandboxMember "a" 5432 8008 version) ("127.0.0.1:" <> hostA)
            b = LabMember (sandboxMember "b" 5433 8009 version) ("127.0.0.1:" <> hostB)
            portOf n = if n == "a" then 5432 else 5433 :: Int
            lay :: LabMember -> IO ()
            lay m = do
                let c = m.lm_config
                _ <- sh "root" ("mkdir -p " <> c.pat_config_dir <> " " <> Patroni.pgConfigDir c <> " && touch " <> Patroni.pgConfigDir c <> "/postgresql.conf && chown -R postgres " <> c.pat_config_dir <> " " <> Patroni.pgConfigDir c)
                write (Patroni.patroniFile c) (Text.unpack (Patroni.renderPatroni c))
                write c.pat_secrets_file secretsFragment
                void (sh "root" ("chown postgres " <> Patroni.patroniFile c <> " " <> c.pat_secrets_file <> " && chmod 0600 " <> c.pat_secrets_file))
            start n = void (sh "postgres" ("nohup /usr/bin/patroni /etc/patroni-" <> Text.unpack n <> " > /tmp/patroni-" <> Text.unpack n <> ".log 2>&1 &"))
            lab =
                Lab
                    { lab_members = [a, b]
                    , lab_shell = \_ script -> sh "root" script
                    , lab_psql = \n q -> do
                        (code, out, _) <- exec "postgres" ["psql", "-X", "-p", show (portOf n), "-tAc", q]
                        pure (if code == ExitSuccess then Just (lastLine out) else Nothing)
                    , lab_kill = \n -> do
                        -- the machine's processes, Patroni first so that it does not restart Postgres
                        let c = (memberNamed lab n).lm_config
                        void . sh "root" . unwords $
                            [ "pkill -9 -f '[/]usr/bin/patroni " <> c.pat_config_dir <> "$';"
                            , "kill -9 $(head -n1 " <> Patroni.pgDataDir c <> "/postmaster.pid);"
                            , "sleep 1; ! pgrep -f '[/]usr/bin/patroni " <> c.pat_config_dir <> "$'"
                            ]
                    , lab_revive = start
                    , lab_logs = do
                        (_, out, _) <- exec "root" ["bash", "-c", "tail -n 40 /tmp/patroni-a.log; tail -n 40 /tmp/patroni-b.log"]
                        pure out
                    }
        _ <- sh "root" "mkdir -p /var/lib/etcd-test && chown postgres /var/lib/etcd-test"
        _ <- sh "postgres" "nohup etcd --data-dir /var/lib/etcd-test > /tmp/etcd.log 2>&1 &"
        lay a
        lay b
        start "a"
        awaitHealthy lab a
        start "b"
        awaitHealthy lab b
        t1ThenT3 lab
  where
    lastLine out = case reverse (filter (not . null) (lines out)) of
        (l : _) -> l
        [] -> ""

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
-- Layer 3: the three-VM harness

vmTests :: TestTree
vmTests =
    testGroup
        "Patroni T1/T3 (Layer 3, three guests)"
        [ testCase "T1: kill the leader's machine, a new one within the TTL, the old one rejoins as a replica; T3: run up changes nothing" vmScenario
        ]

-- | A member on a guest: the guest's own address, etcd on guest 2, the bridge's /24 admitted.
vmMember :: Text -> Text -> Text -> Text -> Patroni.PatroniConfig
vmMember version name addr etcdAddr =
    (sandboxMember (Text.unpack name) 5432 8008 version)
        { Patroni.pat_etcd_hosts = [etcdAddr <> ":2379"]
        , Patroni.pat_rest_connect_address = addr <> ":8008"
        , Patroni.pat_pg_cluster = "main"
        , Patroni.pat_pg_listen = "0.0.0.0:5432"
        , Patroni.pat_pg_connect_address = addr <> ":5432"
        , Patroni.pat_pg_hba =
            [ "local all all peer"
            , "host all all " <> bridgeNet <> " scram-sha-256"
            , "host replication replicator " <> bridgeNet <> " scram-sha-256"
            , -- Patroni's own, for the member's timeline: without it a cut-off leader never rejoins (T2)
              "host replication replicator 127.0.0.1/32 scram-sha-256"
            ]
        , Patroni.pat_config_dir = "/etc/patroni"
        , Patroni.pat_secrets_file = "/etc/patroni/secrets.yml"
        , Patroni.pat_ready_timeout_seconds = 120
        }
  where
    bridgeNet = Text.intercalate "." (take 3 (Text.splitOn "." testBridgeCidr.cidrAddr) <> ["0"]) <> "/24"

-- | etcd's data on guest 2: @\/dev\/shm@, for the reason "Test.PatroniArchiveVmsSpec" gives.
etcdDataDir :: FilePath
etcdDataDir = "/dev/shm/salmon-t1-etcd"

vmScenario :: IO ()
vmScenario = withVmLab $ \lab _ -> t1ThenT3 lab

{- | The three guests as a 'Lab': etcd alone on guest 2, members @n1@ and
@n3@ on guests 1 and 3 as an enabled @patroni.service@, both healthy before
the action runs, and Patroni disabled again afterwards. The action is also
handed each member's guest and its address on the bridge. Skips loudly
('requirePatroniVmPrereqs') where the guests cannot boot.
-}
withVmLab :: (Lab -> (Text -> (VmAccess, Text)) -> IO ()) -> IO ()
withVmLab act = requirePatroniVmPrereqs $
    withPatroniVms $ \vms -> case vms of
        [vm1, vm2, vm3] -> do
            let [addr1, addr2, addr3] = patroniAddrs
                -- bounded: a killed guest (tap off the bridge) must read as not answering within seconds, not
                -- after the kernel's SYN retries (about two minutes, longer than the failover's bound)
                ssh vm args = sshToVm vm (["-o", "ConnectTimeout=3", "-o", "ServerAliveInterval=2", "-o", "ServerAliveCountMax=3"] <> args)
                run vm script = do
                    (code, out, err) <- ssh vm ["bash", "-c", quoteForRemoteShell script]
                    unless (code == ExitSuccess) $ assertFailure (script <> " failed:\n" <> out <> "\n" <> err)
                    pure out
            version <- Text.pack . takeWhile (/= '\n') <$> run vm1 "ls /usr/lib/postgresql | sort -n | tail -n1"
            let m1 = LabMember (vmMember version "n1" addr1 addr2) (addr1 <> ":8008")
                m3 = LabMember (vmMember version "n3" addr3 addr2) (addr3 <> ":8008")
                vmOf n = if n == "n1" then vm1 else vm3
                addrOf n = if n == "n1" then addr1 else addr3
                lab =
                    Lab
                        { lab_members = [m1, m3]
                        , lab_shell = run . vmOf
                        , lab_psql = \n q -> do
                            (code, out, _) <- ssh (vmOf n) ["bash", "-c", quoteForRemoteShell ("runuser -u postgres -- psql -X -p 5432 -tAc " <> quoteForRemoteShell q)]
                            pure (if code == ExitSuccess then Just (takeWhile (/= '\n') out) else Nothing)
                        , lab_kill = \n -> do
                            let vm = vmOf n
                            -- a hard reset two seconds from now, and the tap off the bridge before it lands: the
                            -- rebooted guest must not reach etcd before its lease has expired
                            void (run vm "echo 1 > /proc/sys/kernel/sysrq; nohup sh -c 'sleep 2; echo b > /proc/sysrq-trigger' >/dev/null 2>&1 &")
                            detachFromBridge vm
                        , lab_revive = \n -> do
                            let vm = vmOf n
                            reattachToBridge vm
                            waitForSsh vm
                        , lab_logs = do
                            outs <- forM [vm1, vm3] $ \vm -> do
                                (_, out, _) <- ssh vm ["bash", "-c", quoteForRemoteShell "journalctl -u patroni --no-pager | tail -n 40"]
                                pure out
                            pure (unlines outs)
                        }
                layOn :: VmAccess -> LabMember -> IO ()
                layOn vm m = do
                    let c = m.lm_config
                    void . run vm . unwords $
                        [ "mkdir -p"
                        , c.pat_config_dir
                        , Patroni.pgConfigDir c
                        , "&& touch " <> Patroni.pgConfigDir c <> "/postgresql.conf"
                        , "&& chown -R postgres:postgres"
                        , c.pat_config_dir
                        , "/etc/postgresql"
                        ]
                    writeOn vm (Patroni.patroniFile c) (Text.unpack (Patroni.renderPatroni c))
                    writeOn vm c.pat_secrets_file secretsFragment
                    let unit = Patroni.unitConfig c
                    writeOn vm (Systemd.unitFilePath unit) (Text.unpack (Systemd.render_config unit))
                    void . run vm . unwords $
                        [ "chown postgres:postgres " <> Patroni.patroniFile c <> " " <> c.pat_secrets_file
                        , "&& chmod 0600 " <> c.pat_secrets_file
                        , "&& systemctl mask " <> Text.unpack (Patroni.debianClusterUnit c)
                        , "&& systemctl daemon-reload && systemctl enable --now patroni"
                        ]
            -- the DCS, on the guest that is never killed
            void . run vm2 . unwords $
                [ "install -d -o etcd -g etcd -m 0700 " <> etcdDataDir <> " &&"
                , "systemd-run --unit=salmon-t1-etcd -p User=etcd /usr/bin/etcd --name=t1"
                , "--data-dir=" <> etcdDataDir
                , "--listen-peer-urls=http://127.0.0.1:2380 --initial-advertise-peer-urls=http://127.0.0.1:2380"
                , "--initial-cluster=t1=http://127.0.0.1:2380"
                , "--listen-client-urls=http://0.0.0.0:2379 --advertise-client-urls=http://" <> Text.unpack addr2 <> ":2379"
                ]
            layOn vm1 m1
            awaitHealthy lab m1
            layOn vm3 m3
            awaitHealthy lab m3
            act lab (\n -> (vmOf n, addrOf n))
            -- the reset guest is the next scenario's, normalized on the way in ('resetGuest')
            forM_ [(vm1, m1), (vm3, m3)] $ \(vm, m) ->
                void (sshToVm vm ["bash", "-c", quoteForRemoteShell ("systemctl disable --now patroni; systemctl unmask " <> Text.unpack (Patroni.debianClusterUnit m.lm_config))])
        _ -> assertFailure ("expected three guests, got " <> show (length vms))

writeOn :: VmAccess -> FilePath -> String -> IO ()
writeOn vm path contents =
    withSystemTempDirectory "salmon-t1" $ \dir -> do
        let local = dir </> "f"
        writeFile local contents
        scpToVm vm local path
