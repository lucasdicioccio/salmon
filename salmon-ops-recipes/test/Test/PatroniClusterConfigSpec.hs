{-# LANGUAGE OverloadedStrings #-}

{- | "Salmon.Builtin.Nodes.Patroni.ClusterConfig", the cluster-wide config node.

Layer 0 ('tests'): the patch body, the comparison of declared keys, the
decrease guard and the verdicts (unit cases and QuickCheck properties), the
nodes' public text and graph shape, and @check@\/@up@ against an in-process
fake of Patroni's REST API (warp).

Layer 2 ('sandboxTests'): T4 of @specs\/pg-patroni.md@ on two real Patroni
members and one etcd in a podman container, the nodes driven from the host
through published REST ports: a restart-only parameter is patched, the
replica restarts before the leader, @pending_restart@ clears, the check
reaches 'Success', and a second @run up@ changes nothing. T4 on the three-VM
harness (Layer 3) is not here.
-}
module Test.PatroniClusterConfigSpec (tests, sandboxTests) where

import Control.Concurrent (threadDelay)
import Control.Exception (try)
import Control.Monad (unless)
import Data.Aeson (Value (..), decode, eitherDecodeStrict, encode, object, (.=))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString.Char8 as C8
import Data.Functor.Identity (runIdentity)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef, writeIORef)
import Data.List (isInfixOf, isPrefixOf, nubBy)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Network.HTTP.Types as HTTP
import qualified Network.Wai as Wai
import qualified Network.Wai.Handler.Warp as Warp
import System.Exit (ExitCode (..))
import System.Process (readProcessWithExitCode)
import Test.QuickCheck (Gen, chooseInt, counterexample, elements, forAll, listOf, oneof, resize, sized, (===))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)
import Test.Tasty.QuickCheck (testProperty)

import Salmon.Actions.UpDown (CheckResult (..))
import Salmon.Builtin.Extension
import qualified Salmon.Builtin.Nodes.Patroni as Patroni
import Salmon.Builtin.Nodes.Patroni.ClusterConfig
import Salmon.Builtin.Nodes.Patroni.RollingMaintenance (RollingMaintenance (..), rollingMaintenance, rollingMaintenanceAfter)
import qualified Salmon.Builtin.Nodes.Podman as Podman
import Salmon.Op.Actions (Act (..), Actions (..))
import Salmon.Op.Graph (Graph (..))
import Salmon.Op.OpGraph (OpGraph (..))
import Salmon.Op.Ref (mkRef)
import qualified Salmon.Op.Window as Window

import Test.Harness (freeTcpPort, podmanExec_, requireExecutable, runUp, withContainerPorts)

tests :: TestTree
tests =
    testGroup
        "Salmon.Builtin.Nodes.Patroni.ClusterConfig"
        [ testGroup "pure" pureCases
        , testGroup "properties" properties
        , testGroup "nodes" nodeText
        , testGroup "against a fake REST API" fakeApi
        ]

-------------------------------------------------------------------------------

pureCases :: [TestTree]
pureCases =
    [ testCase "the patch body nests the declared keys, null for an absent one" $
        assertEqual
            ""
            ( object
                [ "loop_wait" .= (5 :: Int)
                , "postgresql" .= object ["parameters" .= object ["max_connections" .= ("200" :: Text), "work_mem" .= Null]]
                ]
            )
            (patchBody [parameter "max_connections" "200", dcsKey "loop_wait" (Number 5), absent ["postgresql", "parameters", "work_mem"]])
    , testCase "only declared keys are compared; a number and its text are the same" $ do
        let cfg = config [("max_connections", Number 200), ("shared_buffers", String "128MB")]
        assertEqual "" [] (differences [parameter "max_connections" "200"] cfg)
        assertEqual "" Success (configVerdict [parameter "max_connections" "200"] cfg)
    , testCase "a different, a missing, and a present-but-declared-absent key are each named" $ do
        let cfg = config [("max_connections", String "100"), ("work_mem", String "4MB")]
        assertEqual
            ""
            [ "postgresql.parameters.max_connections: declared \"200\", is \"100\""
            , "postgresql.parameters.shared_buffers: declared \"256MB\", absent"
            , "postgresql.parameters.work_mem: declared absent, is \"4MB\""
            ]
            (differences [parameter "max_connections" "200", parameter "shared_buffers" "256MB", absent ["postgresql", "parameters", "work_mem"]] cfg)
    , testCase "\"on\" is not true: values are compared as Patroni shows them" $
        assertEqual "" 1 (length (differences [dcsKey "synchronous_mode" (String "on")] (object ["ttl" .= (30 :: Int), "synchronous_mode" .= True])))
    , testCase "an empty configuration is Unknown" $ do
        assertEqual "{}" Unknown (configVerdict [parameter "max_connections" "200"] (object []))
        assertEqual "null" Unknown (configVerdict [parameter "max_connections" "200"] Null)
    , testCase "a decrease of max_connections is refused; an increase, or another parameter, is not" $ do
        let cfg = config [("max_connections", String "200")]
        assertEqual "up" [] (decreases [parameter "max_connections" "300"] cfg)
        assertEqual "same" [] (decreases [parameter "max_connections" "200"] cfg)
        assertEqual "other" [] (decreases [parameter "shared_buffers" "1MB"] cfg)
        case decreases [parameter "max_connections" "150"] cfg of
            [why] -> assertBool (Text.unpack why) ("from 200 to 150" `Text.isInfixOf` why)
            other -> assertFailure (show other)
    , testCase "absent from the DCS is Patroni's default, and so is declaring it absent" $ do
        assertEqual "below 100" 1 (length (decreases [parameter "max_connections" "50"] (object ["ttl" .= (30 :: Int)])))
        assertEqual "above 100" [] (decreases [parameter "max_connections" "150"] (object ["ttl" .= (30 :: Int)]))
        assertEqual "absent from 200 is 100" 1 (length (decreases [absent ["postgresql", "parameters", "max_connections"]] (config [("max_connections", String "200")])))
    , testCase "a value that is not an integer is refused rather than guessed" $
        assertEqual "" 1 (length (decreases [parameter "max_wal_senders" "lots"] (config [])))
    , testCase "loop_wait, and Patroni's default without it" $ do
        assertEqual "" 5 (loopWait (object ["loop_wait" .= (5 :: Int)]))
        assertEqual "" 10 (loopWait (object []))
    , testCase "the top verdict: config first, then pending, an unread member is Unknown" $ do
        let s = [parameter "shared_buffers" "256MB"]
            ok = config [("shared_buffers", String "256MB")]
        assertBool "config differs" (isFailure (appliedVerdict s (config []) [("a", Right False)]))
        assertEqual "pending" (Failure "pending_restart on b") (appliedVerdict s ok [("a", Right False), ("b", Right True)])
        assertEqual "unread" Unknown (appliedVerdict s ok [("a", Left "no"), ("b", Right True)])
        assertEqual "done" Success (appliedVerdict s ok [("a", Right False), ("b", Right False)])
    ]

config :: [(Text, Value)] -> Value
config ps = object ["ttl" .= (30 :: Int), "loop_wait" .= (10 :: Int), "postgresql" .= object ["parameters" .= Object (KeyMap.fromList [(Key.fromText k, v) | (k, v) <- ps])]]

isFailure :: CheckResult -> Bool
isFailure (Failure _) = True
isFailure _ = False

-------------------------------------------------------------------------------

-- | Patroni's @PATCH \/config@: a recursive merge, where @null@ removes the key.
merge :: Value -> Value -> Value
merge (Object base) (Object patch) = Object (KeyMap.foldrWithKey step base patch)
  where
    step k Null acc = KeyMap.delete k acc
    step k v acc = KeyMap.insert k (maybe (strip v) (`merge` v) (KeyMap.lookup k acc)) acc
merge _ patch = strip patch

-- | A value as Patroni stores it after a merge into nothing: nulls dropped.
strip :: Value -> Value
strip (Object o) = Object (KeyMap.map strip (KeyMap.filter (/= Null) o))
strip v = v

genKey :: Gen Text
genKey = elements ["postgresql", "parameters", "max_connections", "work_mem", "loop_wait", "ttl", "a", "b"]

genScalar :: Gen Value
genScalar = oneof [String <$> elements ["on", "200", "4MB", ""], Number . fromIntegral <$> chooseInt (0, 300), Bool <$> elements [True, False]]

genValue :: Gen Value
genValue = sized go
  where
    go :: Int -> Gen Value
    go n
        | n <= 1 = genScalar
        | otherwise = oneof [genScalar, Object . KeyMap.fromList <$> resize 4 (listOf ((,) . Key.fromText <$> genKey <*> go (n `div` 3)))]

-- | Declared keys with distinct paths, none a prefix of another (as one declaration would have them).
genSettings :: Gen [Setting]
genSettings = do
    raw <- listOf (Setting <$> (chooseInt (1, 3) >>= \d -> traverse (const genKey) [1 .. d]) <*> oneof [genScalar, pure Null])
    pure (nubBy (\a b -> a.set_path `isPrefixOf` b.set_path || b.set_path `isPrefixOf` a.set_path) raw)

properties :: [TestTree]
properties =
    [ testProperty "after Patroni merges the patch, no declared key differs, whatever else is there" $
        forAll genSettings $ \s -> forAll genValue $ \cfg ->
            let merged = merge (asObject cfg) (patchBody s)
             in counterexample (show (encode merged)) (differences s merged === [])
    , testProperty "patching twice is patching once" $
        forAll genSettings $ \s -> forAll genValue $ \cfg ->
            let once = merge (asObject cfg) (patchBody s)
             in merge once (patchBody s) === once
    , testProperty "sameValue is reflexive and symmetric" $
        forAll genValue $ \a -> forAll genValue $ \b ->
            sameValue a a && sameValue a b == sameValue b a
    , testProperty "an integer at or above what runs is never refused, one below always is" $
        forAll (chooseInt (0, 500)) $ \current -> forAll (chooseInt (0, 500)) $ \declared ->
            let s = [parameter "max_connections" (Text.pack (show declared))]
                cfg = config [("max_connections", String (Text.pack (show current)))]
             in null (decreases s cfg) === (declared >= current)
    , testProperty "the ref does not depend on the order of the declared keys" $
        forAll genSettings $ \s ->
            (ext (clusterConfig sample{cc_settings = s})).ref === (ext (clusterConfig sample{cc_settings = reverse s})).ref
    , testProperty "appliedVerdict is Success only with the keys in place and nothing pending" $
        forAll genSettings $ \s -> forAll genValue $ \cfg -> forAll (listOf ((,) <$> elements ["a", "b", "c"] <*> oneof [pure (Left "x"), Right <$> elements [True, False]])) $ \ms ->
            (appliedVerdict s cfg ms == Success)
                === (configVerdict s cfg == Success && all ((== Right False) . snd) ms)
    ]
  where
    asObject v@(Object _) = v
    asObject _ = Object KeyMap.empty

-------------------------------------------------------------------------------

sample :: ClusterConfig
sample =
    ClusterConfig
        [parameter "shared_buffers" "256MB", dcsKey "loop_wait" (Number 10)]
        (RollingMaintenance "demo" [("n1", "10.0.0.1:8008"), ("n2", "10.0.0.2:8008")] Nothing (Just "/etc/patroni/rest-auth") 120)

ext :: Op -> Extension
ext o = case o.node of
    Actions a -> a.extension
    Actionless -> error "no actions"

preds :: Op -> [Op]
preds o = case runIdentity o.predecessors of
    Vertices xs -> xs
    _ -> []

nodeText :: [TestTree]
nodeText =
    [ testCase "top -> rolling leader -> rolling replicas -> patch; top and leader disruptive" $ do
        let top = clusterConfig sample
        case preds top of
            [leader] -> do
                assertEqual "leader" (ext (rollingMaintenance sample.cc_restarts)).ref (ext leader).ref
                case preds leader of
                    [replicas] -> case preds replicas of
                        [patch] -> do
                            assertEqual "patch" (ext (configPatch sample)).ref (ext patch).ref
                            assertBool "patch not disruptive" (not (Window.isDisruptive (ext patch)))
                            assertEqual "patch is a leaf" 0 (length (preds patch))
                        other -> assertFailure ("replicas preds: " <> show (length other))
                    other -> assertFailure ("leader preds: " <> show (length other))
                assertBool "leader disruptive" (Window.isDisruptive (ext leader))
            other -> assertFailure ("top preds: " <> show (length other))
        assertBool "top disruptive" (Window.isDisruptive (ext top))
    , testCase "help and notes: the values and members, no credential path, no leader" $ do
        let p = ext (configPatch sample)
            t = ext (clusterConfig sample)
        assertEqual "help" "Patroni scope demo: PATCH /config with the declared keys" p.help
        assertEqual
            "notes"
            [ "postgresql.parameters.shared_buffers = \"256MB\""
            , "loop_wait = 10"
            , "members: n1 at 10.0.0.1:8008, n2 at 10.0.0.2:8008"
            , "only the declared keys are compared; the others are left to their owners"
            , "a decrease of max_connections, max_prepared_transactions, max_locks_per_transaction, max_worker_processes, max_wal_senders is refused"
            ]
            p.notes
        assertBool "no credential path" (not (any ("rest-auth" `Text.isInfixOf`) (t.help : t.notes <> p.notes)))
        assertBool "no leader" (not (any ("leader:" `Text.isInfixOf`) (t.notes <> p.notes)))
    , testCase "a changed value is a changed representative with the same ref; another key is another ref" $ do
        let a = ext (configPatch sample)
            b = ext (configPatch sample{cc_settings = [parameter "shared_buffers" "512MB", dcsKey "loop_wait" (Number 10)]})
            c = ext (configPatch sample{cc_settings = [parameter "work_mem" "8MB"]})
        assertEqual "same ref" a.ref b.ref
        assertBool "changed notes" (a.notes /= b.notes)
        assertBool "other keys, other ref" (a.ref /= c.ref)
    , testCase "rollingMaintenanceAfter [] is rollingMaintenance: existing declarations render the same" $ do
        let rm = sample.cc_restarts
            old = rollingMaintenance rm
            new = rollingMaintenanceAfter [] rm
        assertEqual "ref" (ext old).ref (ext new).ref
        assertEqual "notes" (ext old).notes (ext new).notes
        assertEqual "help" (ext old).help (ext new).help
        assertEqual "replicas notes" (fmap (.notes) (fmap ext (preds old))) (fmap (.notes) (fmap ext (preds new)))
        assertEqual "replicas are leaves" [0] (fmap (length . preds) (preds new))
    , testCase "clusterConfigAfter [] is clusterConfig, node for node; with nodes, they go before the patch only" $ do
        let chain o = ext o : concatMap chain (preds o)
            old = chain (clusterConfig sample)
            new = chain (clusterConfigAfter [] sample)
            before = op "before" nodeps $ \a -> a{ref = mkRef "before" ("x" :: Text)}
            after = clusterConfigAfter [before] sample
        assertEqual "refs" (fmap (.ref) old) (fmap (.ref) new)
        assertEqual "help" (fmap (.help) old) (fmap (.help) new)
        assertEqual "notes" (fmap (.notes) old) (fmap (.notes) new)
        assertEqual "the nodes" (fmap (.ref) (old <> [ext before])) (fmap (.ref) (chain after))
        assertEqual "patch notes" (ext (configPatch sample)).notes (ext (configPatchAfter [before] sample)).notes
    ]

-------------------------------------------------------------------------------

-- | One fake member: its configuration, its @pending_restart@, and the requests seen.
data Fake = Fake
    { fConfig :: IORef Value
    , fPending :: IORef Bool
    , fRequests :: IORef [(String, Maybe Value)]
    }

withFake :: Value -> (Fake -> ClusterConfig -> IO a) -> IO a
withFake initial act = do
    fake <- Fake <$> newIORef initial <*> newIORef False <*> newIORef []
    Warp.testWithApplication (pure (app fake)) $ \port ->
        act fake sample{cc_restarts = sample.cc_restarts{rm_members = [("n1", "127.0.0.1:" <> Text.pack (show port))], rm_credentials_file = Nothing}}
  where
    app :: Fake -> Wai.Application
    app fake req respond = case (Wai.requestMethod req, Wai.pathInfo req) of
        ("GET", ["config"]) -> readIORef fake.fConfig >>= respond . json
        ("GET", ["patroni"]) -> do
            p <- readIORef fake.fPending
            respond (json (object (["state" .= ("running" :: Text), "role" .= ("primary" :: Text), "patroni" .= object ["name" .= ("n1" :: Text), "scope" .= ("demo" :: Text)]] <> ["pending_restart" .= True | p])))
        ("PATCH", ["config"]) -> do
            body <- Wai.strictRequestBody req
            atomicModifyIORef' fake.fRequests (\xs -> (xs <> [("PATCH", decode body)], ()))
            case decode body of
                Just patch -> do
                    atomicModifyIORef' fake.fConfig (\c -> (merge c patch, ()))
                    writeIORef fake.fPending True
                    readIORef fake.fConfig >>= respond . json
                Nothing -> respond (Wai.responseLBS HTTP.status400 [] "")
        _ -> respond (Wai.responseLBS HTTP.status404 [] "")
    json v = Wai.responseLBS HTTP.status200 [(HTTP.hContentType, "application/json")] (encode (v :: Value))

fakeApi :: [TestTree]
fakeApi =
    [ testCase "check fails, up sends one PATCH, check passes, a second up sends nothing" $
        withFake (object ["ttl" .= (30 :: Int), "loop_wait" .= (0 :: Int)]) $ \fake cc0 -> do
            let cc = cc0{cc_settings = [parameter "shared_buffers" "256MB"]}
                patch = ext (configPatch cc)
            assertBool "due" . isFailure =<< patch.check
            patch.up
            assertEqual "applied" Success =<< patch.check
            assertEqual
                "one PATCH with the declared keys"
                [("PATCH", Just (object ["postgresql" .= object ["parameters" .= object ["shared_buffers" .= ("256MB" :: Text)]]]))]
                =<< readIORef fake.fRequests
            patch.up
            assertEqual "nothing more" 1 . length =<< readIORef fake.fRequests
            -- the top node waits for pending_restart to clear
            let top = ext (clusterConfig cc)
            assertEqual "pending" (Failure "pending_restart on n1") =<< top.check
            r <- try top.up
            case r of
                Left (ConfigNotApplied why) -> assertBool (Text.unpack why) ("pending_restart" `Text.isInfixOf` why)
                Right () -> assertFailure "up should have thrown"
            writeIORef fake.fPending False
            assertEqual "done" Success =<< top.check
    , testCase "a decrease is refused with nothing sent" $
        withFake (object ["loop_wait" .= (0 :: Int), "postgresql" .= object ["parameters" .= object ["max_connections" .= (200 :: Int)]]]) $ \fake cc0 -> do
            let patch = ext (configPatch cc0{cc_settings = [parameter "max_connections" "150"]})
            assertBool "due" . isFailure =<< patch.check
            r <- try patch.up
            case r of
                Left (ConfigRefused why) -> assertBool (Text.unpack why) ("max_connections" `Text.isInfixOf` why)
                Right () -> assertFailure "up should have thrown"
            assertEqual "no request" [] =<< readIORef fake.fRequests
    , testCase "an empty configuration: Unknown, and up sends nothing" $
        withFake (object []) $ \fake cc -> do
            let patch = ext (configPatch cc)
            assertEqual "" Unknown =<< patch.check
            r <- try patch.up
            case r of
                Left (ConfigHeld _) -> pure ()
                Right () -> assertFailure "up should have thrown"
            assertEqual "no request" [] =<< readIORef fake.fRequests
    , testCase "nobody listening is Unknown, not Failure" $ do
        let cc = sample{cc_restarts = sample.cc_restarts{rm_members = [("n1", "127.0.0.1:1")]}}
        assertEqual "patch" Unknown =<< (ext (configPatch cc)).check
        assertEqual "top" Unknown =<< (ext (clusterConfig cc)).check
    ]

-------------------------------------------------------------------------------

sandboxTests :: TestTree
sandboxTests =
    testGroup
        "Salmon.Builtin.Nodes.Patroni.ClusterConfig (Layer 2, two Patroni members in a podman sandbox)"
        [ testCase "T4: a restart-only parameter, replicas first, pending_restart clears, check Success, rerun changes nothing" t4
        ]

{- | Two Patroni members and one etcd in one container, no systemd (the
harness of "Test.PgBackRestSpec", without the archive). Each member's REST API
is published on a host port; the nodes run in this process against those.
-}
t4 :: IO ()
t4 = requireExecutable "podman" $ do
    hostA <- freeTcpPort
    hostB <- freeTcpPort
    let pm h g = Podman.PortMapping h g Podman.TCPPort
    withContainerPorts (Podman.Image "debian:trixie") [pm hostA "8008", pm hostB "8009"] $ \cid -> do
        podmanExec_ cid ["apt-get", "update", "-qq"]
        podmanExec_ cid ["bash", "-c", "DEBIAN_FRONTEND=noninteractive apt-get install -y -qq postgresql patroni python3-etcd etcd-server curl"]
        version <- head . lines <$> sh cid "root" "ls /usr/lib/postgresql | sort -n | tail -n1"
        sh_ cid "root" ("pg_dropcluster --stop " <> version <> " main || true")
        let member name port rest =
                Patroni.PatroniConfig
                    { Patroni.pat_scope = "demo"
                    , Patroni.pat_namespace = "/service/"
                    , Patroni.pat_name = Text.pack name
                    , Patroni.pat_etcd_hosts = ["127.0.0.1:2379"]
                    , Patroni.pat_etcd_tls = Nothing
                    , Patroni.pat_rest_listen = "0.0.0.0:" <> Text.pack (show rest)
                    , Patroni.pat_rest_connect_address = "127.0.0.1:" <> Text.pack (show rest)
                    , Patroni.pat_pg_version = Text.pack version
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
            lay name port rest = do
                let m = member name port rest
                sh_ cid "root" ("mkdir -p " <> Patroni.pat_config_dir m <> " " <> Patroni.pgConfigDir m <> " && touch " <> Patroni.pgConfigDir m <> "/postgresql.conf && chown -R postgres " <> Patroni.pgConfigDir m)
                write cid (Patroni.patroniFile m) (Text.unpack (Patroni.renderPatroni m))
                write cid (Patroni.pat_secrets_file m) secretsFragment
            start name = sh_ cid "postgres" ("nohup patroni /etc/patroni-" <> name <> " > /tmp/patroni-" <> name <> ".log 2>&1 &")
            waitMember name rest = go (90 :: Int)
              where
                go 0 = do
                    v <- Patroni.checkMember (member name 0 rest){Patroni.pat_rest_connect_address = "127.0.0.1:" <> hostOf rest}
                    logs <- sh cid "root" ("tail -n 60 /tmp/patroni-" <> name <> ".log")
                    assertFailure ("member " <> name <> " never became healthy: " <> show v <> "\n" <> logs)
                go n = do
                    v <- Patroni.checkMember (member name 0 rest){Patroni.pat_rest_connect_address = "127.0.0.1:" <> hostOf rest}
                    unless (v == Success) (threadDelay 1000000 >> go (n - 1))
            hostOf rest = if rest == (8008 :: Int) then hostA else hostB
            started port = psql cid port "SELECT pg_postmaster_start_time()::text"
            leaderName = do
                (_, out, _) <- argv cid "postgres" ["curl", "-s", "http://127.0.0.1:8008/cluster"]
                pure $ case eitherDecodeStrict (C8.pack out) of
                    Right (Object o)
                        | Just (Array ms) <- KeyMap.lookup "members" o ->
                            [n | Object m <- foldr (:) [] ms, Just (String r) <- [KeyMap.lookup "role" m], r `elem` ["leader", "primary"], Just (String n) <- [KeyMap.lookup "name" m]]
                    _ -> []
            cc s =
                ClusterConfig
                    s
                    (RollingMaintenance "demo" [("a", "127.0.0.1:" <> hostA), ("b", "127.0.0.1:" <> hostB)] Nothing Nothing 180)
            declared = [parameter "shared_buffers" "256MB", parameter "max_connections" "120"]

        sh_ cid "root" "mkdir -p /var/lib/etcd-test && chown postgres /var/lib/etcd-test"
        sh_ cid "postgres" "nohup etcd --data-dir /var/lib/etcd-test > /tmp/etcd.log 2>&1 &"
        lay "a" 5432 8008
        lay "b" 5433 8009
        start "a"
        waitMember "a" 8008
        start "b"
        waitMember "b" 8009
        waitFor cid 5432 "SELECT count(*) FROM pg_stat_replication WHERE state = 'streaming'" "1"
        assertEqual "a leads before" ["a"] =<< leaderName

        beforeA <- started 5432
        beforeB <- started 5433
        let top = ext (clusterConfig (cc declared))
        assertBool "due before" . isFailure =<< top.check

        ok <- runUp (clusterConfig (cc declared))
        unless ok $ do
            logs <- sh cid "root" "tail -n 40 /tmp/patroni-a.log; tail -n 40 /tmp/patroni-b.log"
            assertFailure ("run up failed\n" <> logs)

        assertEqual "check reaches Success" Success =<< top.check
        afterA <- started 5432
        afterB <- started 5433
        assertBool "a restarted" (afterA /= beforeA)
        assertBool "b restarted" (afterB /= beforeB)
        -- b was the replica: it restarted before the leader went anywhere
        assertBool ("the replica first: b at " <> afterB <> ", a at " <> afterA) (afterB < afterA)
        waitFor cid 5432 "SHOW shared_buffers" "256MB"
        waitFor cid 5433 "SHOW shared_buffers" "256MB"
        waitFor cid 5433 "SHOW max_connections" "120"
        leaderAfter <- leaderName
        assertEqual "the leader moved by a switchover, not a restart in place" ["b"] leaderAfter

        -- T3's half of it: a second pass changes nothing
        ok2 <- runUp (clusterConfig (cc declared))
        assertBool "second run up" ok2
        assertEqual "a untouched" afterA =<< started 5432
        assertEqual "b untouched" afterB =<< started 5433
        assertEqual "leader untouched" leaderAfter =<< leaderName

        -- and a decrease a standby must not fall below is refused with nothing sent
        refused <- runUp (clusterConfig (cc [parameter "max_connections" "110"]))
        assertBool "decrease refused" (not refused)
        (_, cfgOut, _) <- argv cid "postgres" ["curl", "-s", "http://127.0.0.1:8008/config"]
        assertBool ("config untouched: " <> cfgOut) ("\"max_connections\": \"120\"" `isInfixOf` cfgOut || "\"max_connections\":\"120\"" `isInfixOf` cfgOut)
  where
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

argv :: String -> String -> [String] -> IO (ExitCode, String, String)
argv cid user args = readProcessWithExitCode "podman" (["exec", "-i", "--user", user, cid] <> args) ""

sh :: String -> String -> String -> IO String
sh cid user script = do
    (code, out, err) <- argv cid user ["bash", "-c", script]
    unless (code == ExitSuccess) $ assertFailure (script <> " failed:\n" <> out <> "\n" <> err)
    pure out

sh_ :: String -> String -> String -> IO ()
sh_ cid user script = () <$ sh cid user script

write :: String -> FilePath -> String -> IO ()
write cid path contents = do
    (code, _, err) <- readProcessWithExitCode "podman" ["exec", "-i", cid, "bash", "-c", "cat > " <> path] contents
    unless (code == ExitSuccess) $ assertFailure ("writing " <> path <> " failed: " <> err)

psql :: String -> Int -> String -> IO String
psql cid port q = do
    (code, out, err) <- argv cid "postgres" ["psql", "-p", show port, "-tAc", q]
    unless (code == ExitSuccess) $ assertFailure (q <> " failed:\n" <> err)
    pure (concat (take 1 (reverse (filter (not . null) (lines out)))))

waitFor :: String -> Int -> String -> String -> IO ()
waitFor cid port q expected = go (60 :: Int) ""
  where
    go 0 lastSeen = assertFailure (q <> " on port " <> show port <> " never answered " <> expected <> "; last: " <> lastSeen)
    go n _ = do
        (code, out, err) <- argv cid "postgres" ["psql", "-p", show port, "-tAc", q]
        let got = concat (take 1 (lines out))
        if code == ExitSuccess && got == expected
            then pure ()
            else threadDelay 1000000 >> go (n - 1) (got <> err)
