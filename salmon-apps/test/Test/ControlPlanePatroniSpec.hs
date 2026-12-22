{- | Layer 0 coverage for the Patroni variant of @salmon-control-plane@
("ControlPlane.Patroni.Gen", "ControlPlane.Patroni.Ops"): the declaration's
fan-out as data, the rendered files, the folded graphs, and the members'
applications script run by @sh@ against a stand-in @runuser@. Nothing here
reaches a machine, an etcd, a Patroni, a HAProxy or a PgBouncer.
-}
module Test.ControlPlanePatroniSpec (tests, genSeed, planOf, seed0) where

import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Lazy as LByteString
import Data.List (isInfixOf, nub, sort)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import System.Directory (createDirectoryIfMissing, getPermissions, setOwnerExecutable, setPermissions)
import System.Environment (getEnvironment)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Process (env, proc, readCreateProcessWithExitCode)
import Test.QuickCheck (Gen, choose, counterexample, elements, forAll, shuffle, sublistOf, vectorOf, (.&&.), (===))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)
import Test.Tasty.QuickCheck (testProperty)

import Salmon.Builtin.Extension (Extension, Op, dynamics, evalDeps, help, notes, ref)
import qualified Salmon.Builtin.Nodes.Haproxy as Haproxy
import qualified Salmon.Builtin.Nodes.Patroni as Patroni
import qualified Salmon.Builtin.Nodes.Patroni.ClusterConfig as ClusterConfig
import qualified Salmon.Builtin.Nodes.Patroni.RollingMaintenance as Rolling
import qualified Salmon.Builtin.Nodes.PgBouncer as PgBouncer
import qualified Salmon.Builtin.Nodes.Self as Self
import qualified Salmon.Builtin.Nodes.Systemd as Systemd
import Salmon.Op.Actions (Act (..))
import qualified Salmon.Op.Dag as Dag
import Salmon.Op.Ref (Ref, mkRef)

import ControlPlane (Declaration (..), declarationWarnings, loadDeclaration, loadDeclarationWith)
import ControlPlane.Gen (databaseOf, roleOf)
import ControlPlane.Ops (program)
import ControlPlane.Patroni.Gen
import ControlPlane.Patroni.Ops (applicationsScript, bouncerTargetOp, clusterConfigOf, haproxyTargetOp, instanceConfig, memberTargetOp, patroniPlanOp)
import ControlPlane.Patroni.Seed
import ControlPlane.Seed (AppSeed (..), DnsSeed (..), HardwareProfile (..), InstanceSeed (..), LbBox (..), LbSeed (..), Tier (..))
import ControlPlane.Spec
import qualified SreBox.AppInstance as App
import qualified SreBox.DnsFanout as Fanout

tests :: TestTree
tests =
    testGroup
        "ControlPlane.Patroni"
        [ testGroup "the fan-out" genTests
        , testGroup "what the targets render" renderTests
        , testGroup "refusals" refusalTests
        , testGroup "the graphs" graphTests
        , testGroup "the members' applications script (sh, a stand-in runuser)" scriptTests
        , testGroup "declarations" declarationTests
        , testGroup "read traffic (cp_replicas)" replicaTests
        , testGroup "read traffic falling back to the leader (rep_leader_fallback)" fallbackTests
        , testGroup "the bouncers' pools against the members' max_connections" connectionTests
        , testGroup "profile settings after bootstrap (cluster_live_settings)" liveSettingsTests
        , testGroup "properties" propertyTests
        , testGroup "failsafe_mode at a new cluster's bootstrap (cluster_failsafe_at_bootstrap)" failsafeTests
        ]

-------------------------------------------------------------------------------

failsafeTests :: [TestTree]
failsafeTests =
    [ testCase "absent: no directive names it, and every member lays the bootstrap fragment" $ do
        let plan = planOf seed0
        assertBool "no key in the deployment's directive" (not ("failsafe" `ByteString.isInfixOf` LByteString.toStrict (Aeson.encode (PatroniControlPlane plan))))
        mapM_
            ( \m -> do
                assertBool "no key in the member's directive" (not ("failsafe" `ByteString.isInfixOf` LByteString.toStrict (Aeson.encode m.pm_setup)))
                assertBool "on" (patroniConfigOf plan.ppl_cluster m.pm_member).pat_failsafe_at_bootstrap
                assertEqual "one fragment node" 1 (fragmentNodes m)
            )
            plan.ppl_members
    , testCase "false: the directive carries it, and no member lays the fragment" $ do
        let plan = planOf (optedOut (Just False))
        assertEqual "" (Just False) plan.ppl_cluster.cs_failsafe_at_bootstrap
        assertEqual "" (Just plan) (Aeson.decode (Aeson.encode plan))
        mapM_
            ( \m -> do
                assertBool "off" (not (patroniConfigOf plan.ppl_cluster m.pm_member).pat_failsafe_at_bootstrap)
                assertEqual "no fragment node" 0 (fragmentNodes m)
            )
            plan.ppl_members
    , testCase "true: the same members as absent" $ do
        let plan = planOf (optedOut (Just True))
        mapM_ (\m -> assertEqual "one fragment node" 1 (fragmentNodes m)) plan.ppl_members
    , testCase "the seed field decodes, and reads as Nothing when left out" $ do
        assertEqual "" (Just (optedOut (Just False))) (Aeson.decode (Aeson.encode (optedOut (Just False))))
        case Aeson.toJSON seed0 of
            Aeson.Object o -> case KeyMap.lookup "cp_patroni" o of
                Just (Aeson.Object c) -> assertEqual "" (Just seed0) (Aeson.decode (Aeson.encode (Aeson.Object (KeyMap.insert "cp_patroni" (Aeson.Object (KeyMap.delete "cluster_failsafe_at_bootstrap" c)) o))))
                _ -> assertFailure "cp_patroni is not an object"
            _ -> assertFailure "the seed is not an object"
    ]
  where
    optedOut v = seed0{cp_patroni = seed0.cp_patroni{cluster_failsafe_at_bootstrap = v}}
    fragmentNodes :: PlannedMember -> Int
    fragmentNodes m = length [() | a <- Map.elems (Dag.dagNodes (foldOf (memberTargetOp m.pm_setup))), a.shorthand == "patroni-new-cluster-defaults"]

-------------------------------------------------------------------------------

replicaTests :: [TestTree]
replicaTests =
    [ testCase "absent: no directive says anything of it, no box listens for it, no bouncer routes it" $ do
        let plan = planOf seed0
            encoded = LByteString.toStrict (Aeson.encode (PatroniControlPlane plan))
        assertBool "no replica key in the deployment's directive" (not (any (`ByteString.isInfixOf` encoded) newKeys))
        mapM_ (\h -> assertEqual "" [leaderListener 5000] (haproxyConfigOf h.pha_setup).haproxy_listeners) plan.ppl_haproxies
        mapM_ (\b -> assertEqual "" Nothing b.pbo_setup.bset_replicas) plan.ppl_bouncers
        mapM_ (\i -> assertEqual "" Nothing (App.app_cfg_replica <$> either (const Nothing) Just (instanceConfig i) >>= fmap App.replica_connstring_flag)) plan.ppl_instances
    , testCase "present: every box listens on the replica port, to whichever members answer /replica?lag=N, by least connections" $ do
        let hs = (planOf seedR).ppl_haproxies
        mapM_
            ( \h -> do
                let cfg = haproxyConfigOf h.pha_setup
                    rendered = Text.unpack (Haproxy.renderConfig cfg)
                assertEqual "" [] (Haproxy.validate cfg)
                assertEqual "" [leaderListener 5000, Haproxy.Listener "replicas" "*" 5001 (Haproxy.ReplicaWithin 1048576)] cfg.haproxy_listeners
                mapM_ (\needle -> assertBool needle (needle `isInfixOf` rendered)) ["listen replicas", "bind *:5001", "option httpchk GET /replica?lag=1048576", "balance leastconn"]
            )
            hs
        assertEqual "" 1 (length (nub [(h.pha_setup){hset_name = ""} | h <- hs]))
    , testCase "present, no lag bound: /replica" $
        assertEqual "" [Haproxy.Listener "replicas" "*" 5002 Haproxy.Replica] (drop 1 (haproxyConfigOf (firstOf (planOf seedR{cp_replicas = Just (ReplicasSeed (Just 5002) Nothing [] Nothing Nothing Nothing)}).ppl_haproxies).pha_setup).haproxy_listeners)
    , testCase "present: the boxes' limit counts a pool per bouncer for each read-only alias" $ do
        let limit seed = [(haproxyConfigOf h.pha_setup).haproxy_maxconn | h <- (planOf seed).ppl_haproxies]
            profiled = Just (HardwareProfile Shared Nothing (Just 1000) (Just 80) Nothing)
        assertEqual "two roles, two bouncers of 80" [320, 320] (limit seed0{cp_profile = profiled})
        assertEqual "and one read-only alias" [480, 480] (limit seedR{cp_profile = profiled})
    , testCase "present: pgbouncer.ini routes the asking application's database a second time, as DATABASE_replica, through every box's replica port" $ do
        let b = (firstOf (planOf seedR).ppl_bouncers).pbo_setup
        assertEqual "" (Just (BouncerReplicas 5001 ["reporting"] Nothing)) b.bset_replicas
        case bouncerConfigOf b{bset_haproxies = ["haproxy-a", "haproxy-b"], bset_haproxy_hosts = ["haproxy-a.db", "10.0.0.7"], bset_haproxy_port = 5000} of
            Left e -> assertFailure (Text.unpack e)
            Right cfg ->
                assertEqual
                    ""
                    ( Text.unlines
                        [ "[databases]"
                        , "internal_tool = host=haproxy-a.db,10.0.0.7 port=5000 dbname=internal_tool load_balance_hosts=disable"
                        , "reporting = host=haproxy-a.db,10.0.0.7 port=5000 dbname=reporting load_balance_hosts=disable"
                        , "reporting_replica = host=haproxy-a.db,10.0.0.7 port=5001 dbname=reporting load_balance_hosts=disable"
                        , ""
                        , "[pgbouncer]"
                        , "listen_addr = *"
                        , "listen_port = 6432"
                        , "auth_type = scram-sha-256"
                        , "auth_file = /etc/pgbouncer/userlist.txt"
                        , "pool_mode = transaction"
                        , "max_client_conn = 200"
                        , "default_pool_size = 20"
                        ]
                    )
                    (PgBouncer.renderIni cfg)
    , testCase "present: the asking application's instances get a second connection string, to the alias on their own bouncer; the others none" $ do
        let is = (planOf seedR).ppl_instances
            replicaOf :: PatroniInstance -> Maybe (Text, Text)
            replicaOf i = either (error . show) (fmap (\rc -> (rc.replica_connstring_flag, App.publicConnstring rc.replica_connection)) . (.app_cfg_replica)) (instanceConfig i)
            host :: PatroniInstance -> Text
            host i = if i.pin_bouncer == "bouncer-a" then "bouncer-a.apps:6432" else "10.0.0.5:6433"
        assertEqual
            ""
            [ (i.pin_name, if i.pin_name == "reports.x" then Just ("--read-db=", "postgresql://reports@" <> host i <> "/reporting_replica") else Nothing)
            | i <- is
            ]
            [(i.pin_name, replicaOf i) | i <- is]
    , testCase "present: the deployment folds without conflict, its notes say it, and nothing names a leader" $ do
        let dag = foldOf (patroniPlanOp program (planOf seedR))
            top = extension <$> Dag.representativeOf dag (mkRef "control-plane-patroni" ("prod" :: Text))
        assertEqual "" 0 (length (Dag.dagConflicts dag))
        assertBool "" (maybe False (any ("read-only connection string" `Text.isInfixOf`) . (.notes)) top)
        let boxes = [e | e <- allExts dag, "HAProxy box" `Text.isPrefixOf` e.help]
        assertBool (show (map (.notes) boxes)) (not (null boxes) && all (any ("replica listener on port 5001, to whichever members answer /replica?lag=1048576" ==) . (.notes)) boxes)
    , testCase "present: a box's target says it in a note, and still folds without conflict" $ do
        let h = firstOf (planOf seedR).ppl_haproxies
            dag = foldOf (haproxyTargetOp h.pha_setup)
            top = mkRef "patroni-control-plane-haproxy" ("prod-db" :: Text, "haproxy-a" :: Text)
        assertEqual "" 0 (length (Dag.dagConflicts dag))
        assertEqual "" (Just ["replica listener on port 5001, to whichever members answer /replica?lag=1048576"]) ((.notes) . extension <$> Dag.representativeOf dag top)
    , testCase "present: the directives read back as written" $ do
        let plan = planOf seedR
        assertEqual "" (Just plan) (Aeson.decode (Aeson.encode plan))
        assertEqual "" (Just seedR) (Aeson.decode (Aeson.encode seedR))
    , testCase "a declaration with cp_replicas decodes, and one without reads as Nothing" $ do
        let withIt = "{\"rep_port\": 5001, \"rep_apps\": [{\"ra_app\": \"reports\", \"ra_connstring_flag\": \"--read-db=\"}]}"
        assertEqual "" (Just (ReplicasSeed (Just 5001) Nothing [ReplicaAppSeed "reports" "--read-db="] Nothing Nothing Nothing)) (Aeson.decode withIt)
        case Aeson.toJSON seed0 of
            Aeson.Object o -> assertEqual "" (Just seed0) (Aeson.decode (Aeson.encode (Aeson.Object (KeyMap.delete "cp_replicas" o))))
            other -> assertFailure (show other)
    , refuses "an application that is not one" "cp_replicas: the application \"nope\": is not an application" (withApps [ReplicaAppSeed "nope" "--read-db="])
    , refuses "an application listed twice" "cp_replicas: the application \"reports\" is listed twice" (withApps [ReplicaAppSeed "reports" "--a=", ReplicaAppSeed "reports" "--b="])
    , refuses "an empty flag" "cp_replicas: the application \"reports\": the flag is empty" (withApps [ReplicaAppSeed "reports" ""])
    , refuses "the application's own flag" "the flag \"--db=\" is the application's own connection string's" (withApps [ReplicaAppSeed "reports" "--db="])
    , refuses "an alias that is another application's database" "the read-only alias \"reporting_replica\" is another application's database" $
        (withApps [ReplicaAppSeed "reports" "--read-db="]){cp_apps = [tool{app_database = Just "reporting_replica"}, reports]}
    , refuses "a port that is not one" "cp_replicas: the port 70000 is not a port" seedR{cp_replicas = Just (ReplicasSeed (Just 70000) Nothing [] Nothing Nothing Nothing)}
    , refuses "the leader's port" "port 5000 is bound more than once" seedR{cp_replicas = Just (ReplicasSeed (Just 5000) Nothing [] Nothing Nothing Nothing)}
    , refuses "a negative lag bound" "cp_replicas: the lag bound -1 is negative" seedR{cp_replicas = Just (ReplicasSeed Nothing (Just (-1)) [] Nothing Nothing Nothing)}
    , refuses "a bouncer on its box's replica port" "the HAProxy box \"haproxy-a\"'s replica listener and the bouncer \"bouncer-a\" both listen on port 5001 of \"10.0.0.4\"" $
        seedR{cp_haproxy_boxes = [haproxyA{hb_ssh_host = "10.0.0.4"}, haproxyB], cp_bouncers = [bouncerA{pb_listen_port = Just 5001}, bouncerB]}
    , testCase "named: the alias suffix and the file name reach pgbouncer.ini, the instance's string and its unit" $ do
        let plan = planOf (named (Just "_ro") (Just "read-connstring"))
            b = (firstOf plan.ppl_bouncers).pbo_setup
        assertEqual "" (Just (BouncerReplicas 5001 ["reporting"] (Just "_ro"))) b.bset_replicas
        case bouncerConfigOf b of
            Left e -> assertFailure (Text.unpack e)
            Right cfg -> do
                let ini = PgBouncer.renderIni cfg
                assertBool (Text.unpack ini) ("\nreporting_ro = host=" `Text.isInfixOf` ini && "port=5001 dbname=reporting " `Text.isInfixOf` ini)
                assertBool (Text.unpack ini) (not ("_replica" `Text.isInfixOf` ini))
        let reportsX = firstOf [i | i <- plan.ppl_instances, i.pin_name == "reports.x"]
            setup = instanceSetup reportsX
            unit = Systemd.render_config (App.unitConfig App.defaultFilePaths setup)
        assertEqual "" [] (App.setupProblems setup)
        assertBool "" (maybe False (("/reporting_ro" `Text.isSuffixOf`) . App.publicConnstring . (.replica_connection)) setup.app_setup_replica)
        assertBool (Text.unpack unit) ("--read-db=/opt/rundir/app-instance/reports.x/read-connstring" `Text.isInfixOf` unit)
        assertEqual "" [] [i.pin_name | i <- plan.ppl_instances, i.pin_name /= "reports.x", i.pin_replica_alias_suffix /= Nothing || i.pin_replica_connstring_file /= Nothing]
        assertEqual "" 0 (length (Dag.dagConflicts (foldOf (patroniPlanOp program plan))))
        assertEqual "" (Just plan) (Aeson.decode (Aeson.encode plan))
    , testCase "named with the defaults: the same files as unnamed" $ do
        let explicit = named (Just "_replica") (Just "replica-connstring")
            inis seed = [PgBouncer.renderIni <$> bouncerConfigOf b.pbo_setup | b <- (planOf seed).ppl_bouncers]
            units seed = [Systemd.render_config (App.unitConfig App.defaultFilePaths (instanceSetup i)) | i <- (planOf seed).ppl_instances]
        assertEqual "" (inis seedR) (inis explicit)
        assertEqual "" (units seedR) (units explicit)
    , testCase "the new fields decode, and read as Nothing when left out" $ do
        let withNames = "{\"rep_apps\": [], \"rep_alias_suffix\": \"_ro\", \"rep_connstring_file\": \"read-connstring\"}"
        assertEqual "" (Just (ReplicasSeed Nothing Nothing [] (Just "_ro") (Just "read-connstring") Nothing)) (Aeson.decode withNames)
        assertEqual "" (Just (ReplicasSeed Nothing Nothing [] Nothing Nothing Nothing)) (Aeson.decode "{\"rep_apps\": []}")
    , refuses "an empty alias suffix" "cp_replicas: the alias suffix is empty" (named (Just "") Nothing)
    , refuses "an alias suffix that is not an identifier's" "the read-only alias \"reporting-RO\" is not a plain identifier" (named (Just "-RO") Nothing)
    , refuses "a named alias that is another application's database" "the read-only alias \"reporting_tool\" is another application's database" $
        (named (Just "_tool") Nothing){cp_apps = [tool{app_database = Just "reporting_tool"}, reports]}
    , refuses "a named alias longer than 63 characters" "is longer than 63 characters" (named (Just (Text.replicate 60 "x")) Nothing)
    , refuses "the first connection string's file" "cp_replicas: rep_connstring_file: the file name \"connstring\" is the first connection string's file" (named Nothing (Just "connstring"))
    , refuses "the binary's directory" "the file name \"bin\" is the directory of the instance's binary" (named Nothing (Just "bin"))
    , refuses "a path, not a file name" "the file name \"a/b\" is not a plain file name" (named Nothing (Just "a/b"))
    , refuses "the parent directory" "the file name \"..\" is not a plain file name" (named Nothing (Just ".."))
    , refuses "an empty file name" "the file name \"\" is not a plain file name" (named Nothing (Just ""))
    , testProperty "a generated seed with replicas unfolds and folds without conflict; the asking applications' instances, and only those, read" $
        forAll genSeed $ \seed -> forAll (sublistOf (map (.app_name) seed.cp_apps)) $ \asking ->
            let seed' = seed{cp_replicas = Just (ReplicasSeed Nothing Nothing [ReplicaAppSeed a "--read-db=" | a <- asking] Nothing Nothing Nothing)}
                plan = planOf seed'
             in counterexample (show (patroniProblems seed'))
                    ( null (patroniProblems seed')
                        .&&. length (Dag.dagConflicts (foldOf (patroniPlanOp program plan))) === 0
                        .&&. [i.pin_name | i <- plan.ppl_instances, Just _ <- [i.pin_replica_connstring_flag]]
                            === [i.pin_name | i <- plan.ppl_instances, any (\a -> (a <> ".") `Text.isPrefixOf` i.pin_name) asking]
                    )
    , testProperty "absent, the encoded directives are what they were: no key added to any of them" $
        forAll genSeed $ \seed ->
            let plan = planOf seed
                encodings =
                    LByteString.toStrict (Aeson.encode (PatroniControlPlane plan))
                        : [LByteString.toStrict (Aeson.encode (PatroniHaproxyTarget h.pha_setup)) | h <- plan.ppl_haproxies]
                            <> [LByteString.toStrict (Aeson.encode (PatroniBouncerTarget b.pbo_setup)) | b <- plan.ppl_bouncers]
             in not (any (\e -> any (`ByteString.isInfixOf` e) newKeys) encodings)
    ]
  where
    -- every key this feature added, as the JSON would spell it
    newKeys = ["\"hset_replicas\"", "\"bset_replicas\"", "\"pin_replica_connstring_flag\"", "\"pin_replica_alias_suffix\"", "\"pin_replica_connstring_file\"", "\"app_setup_replica\"", "\"cp_replicas\""]
    withApps as = seedR{cp_replicas = Just (ReplicasSeed Nothing Nothing as Nothing Nothing Nothing)}
    named suffix file = seedR{cp_replicas = (\r -> r{rep_alias_suffix = suffix, rep_connstring_file = file}) <$> seedR.cp_replicas}
    refuses name needle seed =
        testCase ("refused: " <> name) $ do
            let ps = patroniProblems seed
            assertBool (show ps) (any (needle `Text.isInfixOf`) ps)
            case genPatroni self0 seed of
                Left _ -> pure ()
                Right _ -> assertFailure "genPatroni accepted it"

-------------------------------------------------------------------------------

fallbackTests :: [TestTree]
fallbackTests =
    [ testCase "absent or false: the same plan, no key in any directive, the box still asks /replica?lag=N" $ do
        let plan = planOf seedR
            encodings =
                LByteString.toStrict (Aeson.encode (PatroniControlPlane plan))
                    : [LByteString.toStrict (Aeson.encode (PatroniHaproxyTarget h.pha_setup)) | h <- plan.ppl_haproxies]
        assertEqual "false is absent" plan (planOf (fallback (Just False)))
        assertBool "no key" (not (any ("hrep_leader_fallback" `ByteString.isInfixOf`) encodings))
        assertBool "the lag bound is still there" (any ("\"hrep_max_lag_bytes\":1048576" `ByteString.isInfixOf`) encodings)
        mapM_ (\h -> assertEqual "" (Haproxy.Listener "replicas" "*" 5001 (Haproxy.ReplicaWithin 1048576)) (last (haproxyConfigOf h.pha_setup).haproxy_listeners)) plan.ppl_haproxies
    , testCase "present, with a lag bound: every box asks /read-only?lag=N of every member, by least connections; only the check line differs" $ do
        let hs = (planOf seedF).ppl_haproxies
            before = [Haproxy.renderConfig (haproxyConfigOf h.pha_setup) | h <- (planOf seedR).ppl_haproxies]
            after = [Haproxy.renderConfig (haproxyConfigOf h.pha_setup) | h <- hs]
        mapM_
            ( \h -> do
                let cfg = haproxyConfigOf h.pha_setup
                assertEqual "" [] (Haproxy.validate cfg)
                assertEqual "" [leaderListener 5000, Haproxy.Listener "replicas" "*" 5001 (Haproxy.ReadOnlyWithin 1048576)] cfg.haproxy_listeners
            )
            hs
        assertEqual
            ""
            before
            (map (Text.replace "option httpchk GET /read-only?lag=1048576" "option httpchk GET /replica?lag=1048576") after)
        assertBool "" (all ("listen replicas\n    bind *:5001\n    option httpchk GET /read-only?lag=1048576\n" `Text.isInfixOf`) after)
    , testCase "present, no lag bound: /read-only" $
        assertEqual
            ""
            [Haproxy.Listener "replicas" "*" 5001 Haproxy.ReadOnly]
            (drop 1 (haproxyConfigOf (firstOf (planOf seedF{cp_replicas = (\r -> r{rep_max_lag_bytes = Nothing}) <$> seedF.cp_replicas}).ppl_haproxies).pha_setup).haproxy_listeners)
    , testCase "present: the bouncers, instances and members are what they were; only the boxes change" $ do
        let p0 = planOf seedR
            p1 = planOf seedF
        assertEqual "bouncers" p0.ppl_bouncers p1.ppl_bouncers
        assertEqual "instances" p0.ppl_instances p1.ppl_instances
        assertEqual "members" p0.ppl_members p1.ppl_members
        assertEqual "boxes, less the field" [h.pha_setup | h <- p0.ppl_haproxies] [(h.pha_setup){hset_replicas = (\r -> r{hrep_leader_fallback = Nothing}) <$> h.pha_setup.hset_replicas} | h <- p1.ppl_haproxies]
        assertBool "" (all (\h -> ((.hrep_leader_fallback) <$> h.pha_setup.hset_replicas) == Just (Just True)) p1.ppl_haproxies)
    , testCase "present: the deployment folds without conflict, and a box's note says the leader is included" $ do
        let plan = planOf seedF
            h = firstOf plan.ppl_haproxies
            dag = foldOf (haproxyTargetOp h.pha_setup)
            top = mkRef "patroni-control-plane-haproxy" ("prod-db" :: Text, "haproxy-a" :: Text)
        assertEqual "" 0 (length (Dag.dagConflicts (foldOf (patroniPlanOp program plan))))
        assertEqual "" 0 (length (Dag.dagConflicts dag))
        assertEqual "" (Just ["replica listener on port 5001, to whichever members answer /read-only?lag=1048576 (the leader included)"]) ((.notes) . extension <$> Dag.representativeOf dag top)
        assertEqual "the help is unchanged" ((.help) . extension <$> Dag.representativeOf (foldOf (haproxyTargetOp (firstOf (planOf seedR).ppl_haproxies).pha_setup)) top) ((.help) . extension <$> Dag.representativeOf dag top)
    , testCase "present: the directives read back as written, and the box's carries the key" $ do
        let plan = planOf seedF
        assertEqual "" (Just plan) (Aeson.decode (Aeson.encode plan))
        assertEqual "" (Just seedF) (Aeson.decode (Aeson.encode seedF))
        assertBool "" (all (\h -> "\"hrep_leader_fallback\":true" `ByteString.isInfixOf` LByteString.toStrict (Aeson.encode (PatroniHaproxyTarget h.pha_setup))) plan.ppl_haproxies)
    , testCase "the field decodes, and reads as Nothing when left out" $ do
        assertEqual "" (Just (ReplicasSeed Nothing Nothing [] Nothing Nothing (Just True))) (Aeson.decode "{\"rep_apps\": [], \"rep_leader_fallback\": true}")
        assertEqual "" (Just (HaproxyReplicas 5001 Nothing Nothing)) (Aeson.decode "{\"hrep_port\": 5001, \"hrep_max_lag_bytes\": null}")
    ]
  where
    fallback v = seedR{cp_replicas = (\r -> r{rep_leader_fallback = v}) <$> seedR.cp_replicas}
    seedF = fallback (Just True)

-------------------------------------------------------------------------------

connectionTests :: [TestTree]
connectionTests =
    [ testCase "what one member can receive: every bouncer's pool per application, plus the replica aliases'" $ do
        -- two bouncers at PgBouncer's 20, two applications, one of them reading replicas
        assertEqual "leader only" (80, 0) (memberPoolConnections seed0)
        assertEqual "with a replica alias" (80, 40) (memberPoolConnections seedR)
        assertEqual "a third HAProxy box adds none" (80, 40) (memberPoolConnections seedR{cp_haproxy_boxes = haproxyA{hb_name = "haproxy-c"} : seedR.cp_haproxy_boxes})
        assertEqual "a declared size" (60, 30) (memberPoolConnections seedR{cp_bouncers = [bouncerA{pb_default_pool_size = Just 10}, bouncerB]})
    , testCase "the limit: 100 less 3 undeclared, the declared values otherwise" $ do
        let limit = memberConnectionLimit . params seed0
        assertEqual "" (Just (100, 3)) (memberConnectionLimit seed0)
        assertEqual "" (Just (200, 15)) (limit [("max_connections", "200"), ("superuser_reserved_connections", "5"), ("reserved_connections", "10")])
        assertEqual "not an integer" Nothing (limit [("max_connections", "many")])
        assertEqual "nothing to compare" [] (memberConnectionWarnings (params seedR [("max_connections", "many")]))
    , testCase "the leader's pools fit the default, the replica alias's on top do not: one warning, with the numbers" $ do
        assertEqual "" [] (memberConnectionWarnings seed0)
        case memberConnectionWarnings seedR of
            [w] ->
                mapM_
                    (\n -> assertBool (Text.unpack w) (n `Text.isInfixOf` w))
                    ["may open 120 connections", "80 through the leader listener", "40 through the replica listener", "max_connections 100 leaves the applications' roles 97", "at least 123"]
            ws -> assertFailure (show ws)
    , testCase "the bound is exact, reserved slots included" $ do
        assertEqual "123" [] (memberConnectionWarnings (params seedR [("max_connections", "123")]))
        assertEqual "122" 1 (length (memberConnectionWarnings (params seedR [("max_connections", "122")])))
        assertEqual "123, two more reserved" 1 (length (memberConnectionWarnings (params seedR [("max_connections", "123"), ("reserved_connections", "2")])))
    , testCase "the profile's max_connections and pool size count; the cluster's own max_connections wins" $ do
        let profiled = seedR{cp_profile = Just (HardwareProfile Shared (Just (Map.fromList [("max_connections", "500")])) Nothing (Just 50) Nothing)}
        assertEqual "" (200, 100) (memberPoolConnections profiled)
        assertEqual "300 of 500" [] (memberConnectionWarnings profiled)
        assertEqual "300 of 250" 1 (length (memberConnectionWarnings (params profiled [("max_connections", "250")])))
    , testCase "a warning refuses nothing: the declaration still unfolds, and its warnings are what config prints" $ do
        assertEqual "" [] (patroniProblems seedR)
        assertBool "" (either (const False) (const True) (genPatroni self0 seedR))
        assertEqual "" (memberConnectionWarnings seedR) (declarationWarnings (PatroniDeclaration seedR))
        assertEqual "" 1 (length (declarationWarnings (PatroniDeclaration seedR)))
    , testProperty "the pools' sum is every box's maxconn, above its floor; max_connections at the sum plus the reserved is enough, one less is not" $
        forAll genSeed $ \seed ->
            let asking = [ReplicaAppSeed a.app_name "--read-db=" | a <- take 1 seed.cp_apps]
                seed' = seed{cp_replicas = Just (ReplicasSeed Nothing Nothing asking Nothing Nothing Nothing)}
                total = uncurry (+) (memberPoolConnections seed')
                warnedAt n = not (null (memberConnectionWarnings (params seed' [("max_connections", Text.pack (show (n :: Int)))])))
             in counterexample (show total) $
                    all (\h -> h.pha_setup.hset_maxconn == max 100 total) (plannedHaproxies seed')
                        && not (warnedAt (total + 3))
                        && warnedAt (total + 2)
    ]
  where
    params :: PatroniControlPlaneSeed -> [(Text, Text)] -> PatroniControlPlaneSeed
    params seed kvs = seed{cp_patroni = seed.cp_patroni{cluster_bootstrap_parameters = Just (Map.fromList kvs)}}

-- | The example, its reports application asking for a read-only connection string, replicas at most 1 MiB behind.
-------------------------------------------------------------------------------
-- Profile settings after bootstrap

liveSettingsTests :: [TestTree]
liveSettingsTests =
    [ testCase "absent: the fixture declaration configures to the bytes it did before (no profile, and a profile with settings)" $ do
        loaded <- loadDeclaration "test/fixtures/control-plane-patroni-declaration.json"
        bare <- LByteString.readFile "test/fixtures/control-plane-patroni-directive-before-live-settings.json"
        profiled <- LByteString.readFile "test/fixtures/control-plane-patroni-profiled-directive-before-live-settings.json"
        case loaded of
            Right (PatroniDeclaration cp) -> do
                assertEqual "no profile" bare (Aeson.encode (PatroniControlPlane (planOf cp)))
                assertEqual "a profile with settings" profiled (Aeson.encode (PatroniControlPlane (planOf cp{cp_profile = Just profileS})))
            other -> assertFailure (show other)
    , testCase "absent: no plan, no key in the directive, no cluster-config node" $ do
        let plan = planOf seed0{cp_profile = Just profileS}
            encoded = LByteString.toStrict (Aeson.encode (PatroniControlPlane plan))
        assertEqual "" Nothing plan.ppl_cluster_config
        assertBool "no key" (not (any (`ByteString.isInfixOf` encoded) ["ppl_cluster_config", "pcc_"]))
        assertBool "ppl_dns still shows" ("\"ppl_dns\":" `ByteString.isInfixOf` LByteString.toStrict (Aeson.encode (PatroniControlPlane (planOf seed0{cp_dns = Nothing}))))
        assertEqual "" [] [e.ref | e <- allExts (foldOf (patroniPlanOp program plan)), "Patroni scope" `Text.isPrefixOf` e.help]
    , testCase "absent, with declared bootstrap parameters and a profile: configures to the bytes it did before" $ do
        loaded <- loadDeclaration "test/fixtures/control-plane-patroni-declaration.json"
        declared <- LByteString.readFile "test/fixtures/control-plane-patroni-declared-directive-before-live-settings.json"
        case loaded of
            Right (PatroniDeclaration cp) ->
                assertEqual
                    ""
                    declared
                    (Aeson.encode (PatroniControlPlane (planOf cp{cp_profile = Just profileS, cp_patroni = cp.cp_patroni{cluster_bootstrap_parameters = clusterL.cluster_bootstrap_parameters}})))
            other -> assertFailure (show other)
    , testCase "present: every declared parameter, the profile's and the cluster's own, at the value the cluster bootstraps with (a declared bootstrap parameter wins)" $ do
        let plan = planOf seedL
        assertEqual
            ""
            (Just (PlannedClusterConfig (Map.fromList [("max_wal_senders", "12"), ("shared_buffers", "512MB"), ("work_mem", "16MB")]) (Just "/etc/salmon/patroni-rest.cred") 120))
            plan.ppl_cluster_config
        assertBool "salmon's own default is bootstrapped" (Map.member "wal_log_hints" plan.ppl_cluster.cs_bootstrap_parameters)
        assertEqual "but not owned" Nothing ((.pcc_parameters) <$> plan.ppl_cluster_config >>= Map.lookup "wal_log_hints")
        assertEqual
            "the cluster's parameters alone, no profile"
            (Just (Map.fromList [("max_wal_senders", "12"), ("work_mem", "16MB")]))
            ((.pcc_parameters) <$> (planOf seedL{cp_profile = Nothing}).ppl_cluster_config)
        assertEqual
            "the profile's alone, no cluster parameters"
            (Just (Map.fromList [("shared_buffers", "512MB"), ("work_mem", "8MB")]))
            ((.pcc_parameters) <$> (planOf seedL{cp_patroni = clusterL{cluster_bootstrap_parameters = Nothing}}).ppl_cluster_config)
        assertEqual "the bootstrap is as without it" (planOf seedL{cp_patroni = clusterL{cluster_live_settings = Nothing}}).ppl_cluster plan.ppl_cluster
        assertEqual
            "a declared settle time"
            (Just 30)
            ((.pcc_settle_seconds) <$> (planOf seedL{cp_patroni = clusterL{cluster_live_settings = Just (LiveSettingsSeed Nothing (Just 30))}}).ppl_cluster_config)
    , testCase "present: the builtin's declaration names every member at its REST address and no leader" $
        case (planOf seedL).ppl_cluster_config of
            Nothing -> assertFailure "no cluster config"
            Just pcc -> do
                let cc = clusterConfigOf (planOf seedL).ppl_cluster pcc
                assertEqual "" [ClusterConfig.parameter "max_wal_senders" "12", ClusterConfig.parameter "shared_buffers" "512MB", ClusterConfig.parameter "work_mem" "16MB"] cc.cc_settings
                assertEqual
                    ""
                    (Rolling.RollingMaintenance "prod-db" [("pg1", "10.0.0.1:8008"), ("pg2", "10.0.0.2:8008"), ("pg3", "pg3.db:8008")] Nothing (Just "/etc/salmon/patroni-rest.cred") 120)
                    cc.cc_restarts
    , testCase "present: the patch waits for every member's call; nothing else waits for it; the deployment holds it; no conflict" $ do
        let dag = foldOf (patroniPlanOp program (planOf seedL))
            patch = mkRef "patroni-cluster-config-patch" ("prod-db" :: Text, keysL)
            top = mkRef "patroni-cluster-config" ("prod-db" :: Text, keysL)
            deployment = mkRef "control-plane-patroni" ("prod" :: Text)
            others = [memberRef m | m <- ["pg1", "pg2", "pg3"]] <> [haproxyRef h | h <- ["haproxy-a", "haproxy-b"]] <> [bouncerRef b | b <- ["bouncer-a", "bouncer-b"]]
        assertBool "no conflict" (null (Dag.dagConflicts dag))
        mapM_ (\m -> assertBool (show m) (reaches dag patch (memberRef m))) ["pg1", "pg2", "pg3"]
        mapM_ (\r -> assertBool (show r) (not (reaches dag r patch))) others
        assertBool "the top after the patch" (reaches dag top patch)
        assertBool "the deployment after the top" (reaches dag deployment top)
        assertBool "the patch is not before the bouncers" (not (any (reaches dag patch) [bouncerRef b | b <- ["bouncer-a", "bouncer-b"]]))
    , testCase "present: every other node renders as without it; the deployment gains one note" $ do
        let without = allExts (foldOf (patroniPlanOp program (planOf seedL{cp_patroni = clusterL{cluster_live_settings = Nothing}})))
            with = allExts (foldOf (patroniPlanOp program (planOf seedL)))
            textOf :: Extension -> (Ref, Text, [Text])
            textOf e = (e.ref, e.help, e.notes)
            deployment = mkRef "control-plane-patroni" ("prod" :: Text)
            new = [textOf e | e <- with, e.ref `notElem` map (.ref) without]
        assertEqual "" [textOf e | e <- without, e.ref /= deployment] [textOf e | e <- with, e.ref /= deployment, e.ref `elem` map (.ref) without]
        assertEqual
            "the new nodes"
            ( sort
                [ mkRef "patroni-cluster-config" ("prod-db" :: Text, keysL)
                , mkRef "patroni-cluster-config-patch" ("prod-db" :: Text, keysL)
                , mkRef "patroni-rolling-leader" ("prod-db" :: Text)
                , mkRef "patroni-rolling-replicas" ("prod-db" :: Text)
                ]
            )
            (sort [r | (r, _, _) <- new])
        case ([e.notes | e <- without, e.ref == deployment], [e.notes | e <- with, e.ref == deployment]) of
            ([a], [b]) -> assertEqual "" (a <> ["the settings max_wal_senders, shared_buffers, work_mem kept in the running cluster's configuration"]) b
            other -> assertFailure (show other)
        assertBool "no credential path in public text" (not (any (\(_, h, ns) -> any ("patroni-rest.cred" `Text.isInfixOf`) (h : ns)) new))
    , testCase "present: members, boxes and bouncers get the same directives" $ do
        let a = planOf seedL{cp_patroni = clusterL{cluster_live_settings = Nothing}}
            b = planOf seedL
        assertEqual "" a.ppl_members b.ppl_members
        assertEqual "" a.ppl_haproxies b.ppl_haproxies
        assertEqual "" a.ppl_bouncers b.ppl_bouncers
        assertEqual "" a.ppl_instances b.ppl_instances
    , testCase "the plan round-trips through JSON, with and without" $ do
        let roundTrip plan = Aeson.eitherDecode (Aeson.encode (PatroniControlPlane plan)) >>= maybe (Left "not a Patroni plan") Right . planIn
        assertEqual "with" (Right (planOf seedL)) (roundTrip (planOf seedL))
        assertEqual "without" (Right (planOf seed0)) (roundTrip (planOf seed0))
        assertEqual "no credential" (Right (planOf seedL{cp_patroni = clusterL{cluster_live_settings = Just (LiveSettingsSeed Nothing Nothing)}})) (roundTrip (planOf seedL{cp_patroni = clusterL{cluster_live_settings = Just (LiveSettingsSeed Nothing Nothing)}}))
    , testCase "refusals" $ do
        let refused seed needle = assertBool (show (patroniProblems seed)) (any (needle `Text.isInfixOf`) (patroniProblems seed))
            live = Just (LiveSettingsSeed Nothing Nothing)
            none = "names a parameter to apply"
            bare = clusterL{cluster_bootstrap_parameters = Nothing}
        refused seedL{cp_profile = Nothing, cp_patroni = bare} none
        refused seedL{cp_profile = Just profileS{profile_pg_settings = Nothing}, cp_patroni = bare} none
        refused seedL{cp_profile = Just profileS{profile_pg_settings = Just Map.empty}, cp_patroni = clusterL{cluster_bootstrap_parameters = Just Map.empty}} none
        refused seedL{cp_patroni = clusterL{cluster_bootstrap_parameters = Just (Map.fromList [("port", "5433")])}} "the bootstrap parameter \"port\" is Patroni's own"
        refused seedL{cp_profile = Just profileS{profile_pg_settings = Just (Map.fromList [("listen_addresses", "*")])}} "the bootstrap parameter \"listen_addresses\" is Patroni's own"
        assertEqual "the cluster's parameters alone are enough" [] (patroniProblems seedL{cp_profile = Nothing})
        refused seedL{cp_patroni = clusterL{cluster_live_settings = Just (LiveSettingsSeed (Just "patroni-rest.cred") Nothing)}} "is not an absolute path"
        refused seedL{cp_patroni = clusterL{cluster_live_settings = Just (LiveSettingsSeed Nothing (Just 0))}} "live_settle_seconds 0 is not positive"
        assertEqual "accepted" [] (patroniProblems seedL{cp_patroni = clusterL{cluster_live_settings = live}})
    , testProperty "generated seeds with a profile and the opt-in fold without conflict, the patch after every member" $
        forAll genSeed $ \seed ->
            let s = seed{cp_profile = Just profileS, cp_patroni = seed.cp_patroni{cluster_live_settings = Just (LiveSettingsSeed Nothing Nothing)}}
                dag = foldOf (patroniPlanOp program (planOf s))
                patch = mkRef "patroni-cluster-config-patch" (seed.cp_patroni.cluster_scope, ["postgresql.parameters." <> k | k <- Map.keys (fromMaybe Map.empty seed.cp_patroni.cluster_bootstrap_parameters <> Map.fromList [("shared_buffers", ""), ("work_mem", "")])])
             in counterexample (show (patroniProblems s)) $
                    null (patroniProblems s)
                        && null (Dag.dagConflicts dag)
                        && all (\m -> reaches dag patch (memberRef m.cm_name)) s.cp_patroni.cluster_members
    ]
  where
    keysL = ["postgresql.parameters.max_wal_senders", "postgresql.parameters.shared_buffers", "postgresql.parameters.work_mem" :: Text]

-- | A profile with two settings, one of which the cluster below also declares for bootstrap (and the cluster declares one the profile does not).
profileS :: HardwareProfile
profileS = HardwareProfile Shared (Just (Map.fromList [("shared_buffers", "512MB"), ("work_mem", "8MB")])) Nothing Nothing Nothing

clusterL :: ClusterSeed
clusterL =
    cluster0
        { cluster_bootstrap_parameters = Just (Map.fromList [("work_mem", "16MB"), ("max_wal_senders", "12")])
        , cluster_live_settings = Just (LiveSettingsSeed (Just "/etc/salmon/patroni-rest.cred") Nothing)
        }

seedL :: PatroniControlPlaneSeed
seedL = seed0{cp_profile = Just profileS, cp_patroni = clusterL}

seedR :: PatroniControlPlaneSeed
seedR = seed0{cp_replicas = Just (ReplicasSeed Nothing (Just 1048576) [ReplicaAppSeed "reports" "--read-db="] Nothing Nothing Nothing)}

-------------------------------------------------------------------------------

genTests :: [TestTree]
genTests =
    [ testCase "the example unfolds" $
        assertEqual "" [] (patroniProblems seed0)
    , testCase "every member renders one cluster, the declared hba lines first (Patroni's local replication line among them), then one per role and HAProxy box" $ do
        let c = (planOf seed0).ppl_cluster
        assertEqual "" ["pg1", "pg2", "pg3"] (map (.ms_name) c.cs_members)
        assertEqual "" ["10.0.0.1", "10.0.0.2", "pg3.db"] (map (.ms_address) c.cs_members)
        assertEqual
            ""
            ( hba0
                <> [ "host internal_tool internal_tool 10.0.0.60/32 scram-sha-256"
                   , "host internal_tool internal_tool 10.0.0.7/32 scram-sha-256"
                   , "host reporting reports 10.0.0.60/32 scram-sha-256"
                   , "host reporting reports 10.0.0.7/32 scram-sha-256"
                   ]
            )
            c.cs_pg_hba
        assertEqual "" (Map.fromList [("wal_log_hints", "on")]) c.cs_bootstrap_parameters
        assertEqual "" ["postgresql-16", "python3-etcd"] c.cs_packages
        assertEqual "" ("/service/", "main", 5432, 8008, "/etc/patroni") (c.cs_namespace, c.cs_pg_cluster, c.cs_pg_port, c.cs_rest_port, c.cs_config_dir)
    , testCase "a declaration without Patroni's local replication line is refused, the refusal naming the line with the declaration's hba method; nothing is added (feature 3ab5b375)" $ do
        let without = seed0{cp_hba_method = "md5", cp_patroni = cluster0{cluster_pg_hba = init hba0}}
            ps = patroniProblems without
        assertBool (show ps) (any ("cluster_pg_hba has no local replication line" `Text.isInfixOf`) ps)
        assertBool (show ps) (any ("add \"host replication all 127.0.0.1/32 md5\"" `Text.isInfixOf`) ps)
        assertEqual "the only refusal" 1 (length ps)
        assertBool "genPatroni refuses it" (either (const True) (const False) (genPatroni self0 without))
    , testCase "any declared line that lets local replication in is accepted, and rendered as declared" $ do
        let covering =
                [ "host replication replicator 127.0.0.1/32 scram-sha-256"
                , "hostnossl replication,postgres all 127.0.0.0/8 md5"
                , "host replication all samehost scram-sha-256"
                ]
        mapM_
            ( \l -> do
                let hba = init hba0 <> [l]
                    c = (planOf seed0{cp_patroni = cluster0{cluster_pg_hba = hba}}).ppl_cluster
                assertBool (Text.unpack l) (coversLocalReplication l)
                assertEqual (Text.unpack l) [] (patroniProblems seed0{cp_patroni = cluster0{cluster_pg_hba = hba}})
                assertEqual (Text.unpack l) hba (take (length hba) c.cs_pg_hba)
                assertBool (Text.unpack l) (not (any ("127.0.0.1/32 scram-sha-256" `Text.isSuffixOf`) (drop (length hba) c.cs_pg_hba)))
            )
            covering
        mapM_
            (\l -> assertBool (Text.unpack l) (not (coversLocalReplication l)))
            [ "host replication replicator 10.0.0.0/24 scram-sha-256"
            , "host all all 127.0.0.1/32 scram-sha-256"
            , "hostssl replication all 127.0.0.1/32 scram-sha-256"
            , "local replication all peer"
            ]
    , testCase "each member's directive names itself and carries every application's role" $ do
        let ms = (planOf seed0).ppl_members
        assertEqual "" ["pg1", "pg2", "pg3"] (map (.pm_setup.mset_member) ms)
        assertEqual "" 1 (length (nub (map (.pm_setup.mset_applications) ms)))
        assertEqual
            ""
            [ ClusterApplication "internal_tool" "internal_tool" "/etc/salmon/pg-apps/internal_tool.pgpass"
            , ClusterApplication "reports" "reporting" "/etc/salmon/pg-apps/reports.pgpass"
            ]
            (concatMap (.pm_setup.mset_applications) (take 1 ms))
    , testCase "HAProxy boxes: one setup but for the name, every member, a limit covering every bouncer" $ do
        let hs = (planOf seed0).ppl_haproxies
        assertEqual "" ["haproxy-a", "haproxy-b"] (map (.pha_name) hs)
        assertEqual "" ["haproxy-a.db", "10.0.0.7"] (map (.pha_for_bouncers) hs)
        assertEqual "" [5000, 5000] (map (.pha_setup.hset_listen_port) hs)
        assertEqual "" 1 (length (nub [(h.pha_setup){hset_name = ""} | h <- hs]))
        assertEqual "" ["pg1", "pg2", "pg3"] (map (.ms_name) (firstOf hs).pha_setup.hset_members)
    , testCase "every bouncer routes every database to every HAProxy box's listener, in its own order, users' passwords from files" $ do
        let bs = (planOf seed0).ppl_bouncers
        assertEqual "" ["bouncer-a", "bouncer-b"] (map (.pbo_name) bs)
        assertEqual "" ["bouncer-a.apps", "10.0.0.5"] (map (.pbo_for_apps) bs)
        mapM_
            ( \b -> do
                assertEqual "" ["internal_tool", "reporting"] b.pbo_setup.bset_databases
                assertEqual "" [BouncerUser "internal_tool" "/etc/salmon/pg-bouncer/internal_tool", BouncerUser "reports" "/etc/salmon/pg-bouncer/reports"] b.pbo_setup.bset_users
            )
            bs
        -- bouncer-b pins haproxy-b (first, then the other); bouncer-a's order is the hash's, pinned here so that a change to the hash is seen
        assertEqual
            ""
            [ (expectedBoxes, map boxHost expectedBoxes, 5000)
            , (["haproxy-b", "haproxy-a"], ["10.0.0.7", "haproxy-a.db"], 5000)
            ]
            [(b.pbo_setup.bset_haproxies, b.pbo_setup.bset_haproxy_hosts, b.pbo_setup.bset_haproxy_port) | b <- bs]
        assertEqual "" [6432, 6433] (map (.pbo_setup.bset_listen_port) bs)
        assertEqual "" [(200, 20), (300, 20)] [(b.pbo_setup.bset_max_client_conn, b.pbo_setup.bset_default_pool_size) | b <- bs]
    , testCase "server_login_retry (feature 6742b2c8): absent, no key in the directive and no line in the ini; set, that bouncer's ini gains one line" $ do
        let without = planOf seed0
            with = planOf seed0{cp_bouncers = [bouncerA{pb_server_login_retry = Just 2}, bouncerB]}
            inis :: PatroniPlan -> [Text]
            inis p = [either (error . Text.unpack) PgBouncer.renderIni (bouncerConfigOf b.pbo_setup) | b <- p.ppl_bouncers]
        assertBool "no key in the directive" (not ("server_login_retry" `ByteString.isInfixOf` LByteString.toStrict (Aeson.encode (PatroniControlPlane without))))
        assertBool "no line in the ini" (not (any ("server_login_retry" `Text.isInfixOf`) (inis without)))
        case (inis without, inis with) of
            ([a0, b0], [a1, b1]) -> do
                assertEqual "" (Text.replace "default_pool_size = 20\n" "default_pool_size = 20\nserver_login_retry = 2\n" a0) a1
                assertEqual "the other bouncer is unchanged" b0 b1
            _ -> assertFailure "two bouncers"
        assertEqual "the directive round-trips" (Just with) (Aeson.decode (Aeson.encode with))
    , testCase "instances: APP.LABEL, pinned or chosen by label hash, connected to their bouncer as the apps see it" $ do
        let is = (planOf seed0).ppl_instances
        assertEqual "" ["internal-tool.a0", "internal-tool.b0", "internal-tool.a1", "reports.x"] (map (.pin_name) is)
        -- b0 is pinned; the others are labelHashBouncer's choice, pinned here so that a change to the hash is seen
        assertEqual "" "bouncer-b" (is !! 1).pin_bouncer
        assertEqual "" expectedBouncers (map (.pin_bouncer) is)
        assertEqual
            ""
            [ "postgresql://" <> role <> "@" <> host <> "/" <> db
            | (i, role, db) <- zip3 is ["internal_tool", "internal_tool", "internal_tool", "reports"] ["internal_tool", "internal_tool", "internal_tool", "reporting"]
            , let host = if i.pin_bouncer == "bouncer-a" then "bouncer-a.apps:6432" else "10.0.0.5:6433"
            ]
            [either (error . show) (App.publicConnstring . (.app_cfg_connection)) (instanceConfig i) | i <- is]
        assertEqual "" ["/run/app-secrets/internal_tool.pgpass", "/run/app-secrets/reports.pgpass"] (nub (map (.pin_passfile) is))
    , testCase "the front is the pair variant's: one configuration on every box, a fan-out per application" $ do
        let plan = planOf seed0
        assertEqual "" ["lb1", "lb2"] (map (.plb_label) plan.ppl_lbs)
        assertEqual "" 1 (length (nub (map (.plb_setup) plan.ppl_lbs)))
        assertEqual "" (Just ["tool.example.com.", "reports.example.com."]) (fmap (map Fanout.fanoutName . (.pd_fanouts)) plan.ppl_dns)
    , testCase "a profile sizes the bouncers that leave it to it, and the cluster's bootstrap under what it declares" $ do
        let sized =
                seed0
                    { cp_profile = Just (HardwareProfile Shared (Just (Map.fromList [("shared_buffers", "4GB"), ("work_mem", "8MB")])) (Just 1000) (Just 50) Nothing)
                    , cp_patroni = cluster0{cluster_bootstrap_parameters = Just (Map.fromList [("work_mem", "16MB")])}
                    }
            plan = planOf sized
        assertEqual "" [(1000, 50), (300, 50)] [(b.pbo_setup.bset_max_client_conn, b.pbo_setup.bset_default_pool_size) | b <- plan.ppl_bouncers]
        assertEqual "" (Map.fromList [("shared_buffers", "4GB"), ("wal_log_hints", "on"), ("work_mem", "16MB")]) plan.ppl_cluster.cs_bootstrap_parameters
    , testCase "the plan and the directive read back as written" $ do
        assertEqual "" (Just (planOf seed0)) (Aeson.decode (Aeson.encode (planOf seed0)))
        assertEqual "" (Just seed0) (Aeson.decode (Aeson.encode seed0))
        let member = firstOf (planOf seed0).ppl_members
        assertEqual "" (Just member.pm_setup) (Aeson.decode (Aeson.encode member.pm_setup))
    ]

-- | The HAProxy box 'labelHashBouncer' chooses for bouncer-a (bouncer-b pins haproxy-b).
expectedBox :: Text
expectedBox = fromMaybe "" (labelHashBouncer ["haproxy-a", "haproxy-b"] "bouncer-a")

-- | bouncer-a's order: the hash's choice, then the other box.
expectedBoxes :: [Text]
expectedBoxes = expectedBox : filter (/= expectedBox) ["haproxy-a", "haproxy-b"]

boxHost :: Text -> Text
boxHost b = if b == "haproxy-a" then "haproxy-a.db" else "10.0.0.7"

-- | What 'labelHashBouncer' chooses for the example's unpinned instances (b0 is pinned to bouncer-b).
expectedBouncers :: [Text]
expectedBouncers = [pick "internal-tool.a0", "bouncer-b", pick "internal-tool.a1", pick "reports.x"]
  where
    pick = fromMaybe "" . labelHashBouncer ["bouncer-a", "bouncer-b"]

-------------------------------------------------------------------------------

renderTests :: [TestTree]
renderTests =
    [ testCase "patroni.yml: scope, the member's own name and addresses, the hba lines, no credential" $ do
        let c = (planOf seed0).ppl_cluster
            yml = Text.unpack (Patroni.renderPatroni (patroniConfigOf c (c.cs_members !! 2)))
        mapM_
            (\needle -> assertBool needle (needle `isInfixOf` yml))
            [ "scope: \"prod-db\""
            , "name: \"pg3\""
            , "connect_address: \"pg3.db:8008\""
            , "connect_address: \"pg3.db:5432\""
            , "hosts: \"10.0.0.9:2379\""
            , "    - \"host reporting reports 10.0.0.7/32 scram-sha-256\""
            , "    - \"local all postgres peer\""
            , "wal_log_hints: \"on\""
            ]
        assertBool "no credential" (not ("password" `isInfixOf` yml))
    , testCase "patroni.yml: two members' files differ only by the member's own name and addresses" $ do
        let c = (planOf seed0).ppl_cluster
            render m = Patroni.renderPatroni (patroniConfigOf c m)
            (m1, m2) = case c.cs_members of
                (a : b : _) -> (a, b)
                _ -> error "the fixture has three members"
        assertEqual "" (normalise m1 (render m1)) (normalise m2 (render m2))
    , testCase "haproxy.cfg: one listener on every address, asking /primary of every member" $ do
        let h = firstOf (planOf seed0).ppl_haproxies
            cfg = haproxyConfigOf h.pha_setup
            rendered = Text.unpack (Haproxy.renderConfig cfg)
        assertEqual "" [] (Haproxy.validate cfg)
        assertEqual "" [Haproxy.Listener "leader" "*" 5000 Haproxy.Primary] cfg.haproxy_listeners
        assertBool rendered ("bind *:5000" `isInfixOf` rendered)
        assertBool rendered ("/primary" `isInfixOf` rendered)
        mapM_ (\a -> assertBool a (a `isInfixOf` rendered)) ["10.0.0.1:5432", "10.0.0.2:5432", "pg3.db:5432"]
    , testCase "haproxy's limit covers what every bouncer may open behind it (a pool per role and bouncer)" $ do
        let limit seed = [(haproxyConfigOf h.pha_setup).haproxy_maxconn | h <- (planOf seed).ppl_haproxies]
        assertEqual "" [100, 100] (limit seed0)
        assertEqual "" [320, 320] (limit seed0{cp_profile = Just (HardwareProfile Shared Nothing (Just 1000) (Just 80) Nothing)})
    , testCase "moving a bouncer to another box changes no box's file" $ do
        let render seed = [Haproxy.renderConfig (haproxyConfigOf h.pha_setup) | h <- (planOf seed).ppl_haproxies]
        assertEqual "" (render seed0) (render seed0{cp_bouncers = [bouncerA{pb_haproxy = Just "haproxy-b"}, bouncerB{pb_haproxy = Just "haproxy-a"}]})
    , testCase "pgbouncer.ini: every database through every HAProxy box's leader listener, in order, scram, transaction pooling" $ do
        let b = (firstOf (planOf seed0).ppl_bouncers).pbo_setup
        case bouncerConfigOf b{bset_haproxies = ["haproxy-a", "haproxy-b"], bset_haproxy_hosts = ["haproxy-a.db", "10.0.0.7"], bset_haproxy_port = 5000} of
            Left e -> assertFailure (Text.unpack e)
            Right cfg ->
                assertEqual
                    ""
                    ( Text.unlines
                        [ "[databases]"
                        , "internal_tool = host=haproxy-a.db,10.0.0.7 port=5000 dbname=internal_tool load_balance_hosts=disable"
                        , "reporting = host=haproxy-a.db,10.0.0.7 port=5000 dbname=reporting load_balance_hosts=disable"
                        , ""
                        , "[pgbouncer]"
                        , "listen_addr = *"
                        , "listen_port = 6432"
                        , "auth_type = scram-sha-256"
                        , "auth_file = /etc/pgbouncer/userlist.txt"
                        , "pool_mode = transaction"
                        , "max_client_conn = 200"
                        , "default_pool_size = 20"
                        ]
                    )
                    (PgBouncer.renderIni cfg)
    ]

-------------------------------------------------------------------------------

refusalTests :: [TestTree]
refusalTests =
    [ refuses "no etcd" "the cluster has no etcd host" seed0{cp_patroni = cluster0{cluster_etcd_hosts = []}}
    , refuses "an etcd host without a port" "the etcd host \"10.0.0.9\" is not host:port" seed0{cp_patroni = cluster0{cluster_etcd_hosts = ["10.0.0.9"]}}
    , refuses "no member" "the cluster has no member" seed0{cp_patroni = cluster0{cluster_members = []}}
    , refuses "two members of one name" "two members named \"pg1\"" seed0{cp_patroni = cluster0{cluster_members = take 2 members0 <> [(members0 !! 2){cm_name = "pg1"}]}}
    , refuses "two members at one address" "two members at \"10.0.0.1\"" seed0{cp_patroni = cluster0{cluster_members = take 2 members0 <> [(members0 !! 2){cm_address = Just "10.0.0.1"}]}}
    , refuses "a secrets file outside the config directory" "the cluster's secrets file \"/etc/secrets.yml\" is not a file of its config directory \"/etc/patroni\"" seed0{cp_patroni = cluster0{cluster_secrets_file = "/etc/secrets.yml"}}
    , refuses "the secrets file as patroni.yml" "is not a file of its config directory" seed0{cp_patroni = cluster0{cluster_secrets_file = "/etc/patroni/patroni.yml"}}
    , refuses "no local peer line for the superuser" "cluster_pg_hba has no \"local all postgres peer\" line" seed0{cp_patroni = cluster0{cluster_pg_hba = drop 1 hba0}}
    , refuses "no local replication line for Patroni" "cluster_pg_hba has no local replication line" seed0{cp_patroni = cluster0{cluster_pg_hba = init hba0}}
    , refuses "a setting Patroni owns" "the bootstrap parameter \"port\" is Patroni's own" seed0{cp_patroni = cluster0{cluster_bootstrap_parameters = Just (Map.fromList [("port", "5433")])}}
    , refuses "a namespace that is not a path" "the cluster's namespace \"service\" is not a /path/" seed0{cp_patroni = cluster0{cluster_namespace = Just "service"}}
    , refuses "the same port for Postgres and the REST API" "cluster_pg_port and cluster_rest_port are both 8008" seed0{cp_patroni = cluster0{cluster_pg_port = Just 8008}}
    , refuses "no bouncer" "has no bouncer for the applications to connect through" seed0{cp_bouncers = []}
    , refuses "no HAProxy box" "has no HAProxy box for the bouncers to route through" seed0{cp_haproxy_boxes = []}
    , refuses "two HAProxy boxes of one name" "two HAProxy boxes named \"haproxy-a\"" seed0{cp_haproxy_boxes = [haproxyA, haproxyB{hb_name = "haproxy-a"}], cp_bouncers = [bouncerA, bouncerB{pb_haproxy = Nothing}]}
    , refuses "a pin to no HAProxy box" "bouncer \"bouncer-b\": pins the HAProxy box \"haproxy-z\", which is not one" seed0{cp_bouncers = [bouncerA, bouncerB{pb_haproxy = Just "haproxy-z"}]}
    , refuses "a HAProxy box with a bad address" "HAProxy box \"haproxy-a\": the address \"a b\" is not a host" seed0{cp_haproxy_boxes = [haproxyA{hb_for_members = Just "a b"}, haproxyB]}
    , refuses "HAProxy boxes on different ports" "the HAProxy boxes listen on different ports (\"haproxy-a\" on 5000, \"haproxy-b\" on 5001)" seed0{cp_haproxy_boxes = [haproxyA, haproxyB{hb_listen_port = Just 5001}]}
    , refuses "two HAProxy boxes reached at one address" "two HAProxy boxes are reached by the bouncers at \"haproxy-a.db\"" seed0{cp_haproxy_boxes = [haproxyA, haproxyB{hb_for_bouncers = Just "haproxy-a.db"}]}
    , refuses "a HAProxy box reached at an IPv6 address (PgBouncer's host list cannot say it)" "has a comma, a space or a colon" seed0{cp_haproxy_boxes = [haproxyA, haproxyB{hb_for_bouncers = Just "fd00::7"}]}
    , refuses "a bouncer on its machine's HAProxy port" "the HAProxy box \"haproxy-a\" and the bouncer \"bouncer-a\" both listen on port 5000 of \"10.0.0.4\"" seed0{cp_haproxy_boxes = [haproxyA{hb_ssh_host = "10.0.0.4"}, haproxyB], cp_bouncers = [bouncerA{pb_listen_port = Just 5000}, bouncerB]}
    , refuses "dedicated: an instance on a HAProxy box" "tier dedicated: reports.x runs on \"10.0.0.7\", a machine of the database's" $
        seed0{cp_profile = Just (HardwareProfile Dedicated Nothing Nothing Nothing Nothing), cp_apps = [tool, reports{app_instances = [InstanceSeed "x" "admin" "10.0.0.7" Nothing Nothing]}]}
    , refuses "a pool above the client limit" "bouncer \"bouncer-a\": default_pool_size 50 is above max_client_conn 40" seed0{cp_bouncers = [bouncerA{pb_max_client_conn = Just 40, pb_default_pool_size = Just 50}, bouncerB]}
    , refuses "a server_login_retry that is not positive" "bouncer \"bouncer-b\": server_login_retry 0 is not positive" seed0{cp_bouncers = [bouncerA, bouncerB{pb_server_login_retry = Just 0}]}
    , refuses "a pin to no bouncer" "pins \"bouncer-z\", which is not a bouncer" seed0{cp_apps = [tool{app_instances = [InstanceSeed "a0" "admin" "10.0.1.10" (Just "bouncer-z") Nothing]}, reports]}
    , refuses "an application whose role is the superuser" "the role \"postgres\" is the cluster's superuser" seed0{cp_apps = [tool{app_name = "postgres"}, reports]}
    , refuses "a database that is not an identifier" "the database \"Bad-Name\" is not a plain identifier" seed0{cp_apps = [tool{app_database = Just "Bad-Name"}, reports]}
    , refuses "an hba method of neither kind" "cp_hba_method \"trust\" is neither md5 nor scram-sha-256" seed0{cp_hba_method = "trust"}
    , refuses "a relative bouncer password directory" "cp_bouncer_password_dir \"pw\" is not an absolute path" seed0{cp_bouncer_password_dir = "pw"}
    , refuses "dedicated: an instance on a member" "tier dedicated: reports.x runs on \"pg3.db\", a machine of the database's" $
        seed0{cp_profile = Just (HardwareProfile Dedicated Nothing Nothing Nothing Nothing), cp_apps = [tool, reports{app_instances = [InstanceSeed "x" "admin" "pg3.db" Nothing Nothing]}]}
    , refuses "the applications' own checks still apply" "application \"reports\": has no instance" seed0{cp_apps = [tool, reports{app_instances = []}]}
    , testCase "a bouncer on a HAProxy box's machine, on another port, is accepted" $
        assertEqual "" [] (patroniProblems seed0{cp_haproxy_boxes = [haproxyA{hb_ssh_host = "10.0.0.4"}, haproxyB]})
    , testCase "a HAProxy box on a member's machine, and a bouncer on another box's, is accepted (co-location is no conflict)" $
        assertEqual "" [] (patroniProblems seed0{cp_haproxy_boxes = [haproxyA{hb_ssh_host = "10.0.0.1", hb_for_members = Nothing, hb_for_bouncers = Nothing}, haproxyB{hb_ssh_host = "10.0.0.5"}]})
    , testCase "every refusal is reported, not the first" $
        assertBool "" (length (patroniProblems seed0{cp_hba_method = "trust", cp_bouncers = []}) >= 2)
    ]
  where
    refuses name needle seed =
        testCase ("refused: " <> name) $ do
            let ps = patroniProblems seed
            assertBool (show ps) (any (needle `Text.isInfixOf`) ps)
            case genPatroni self0 seed of
                Left _ -> pure ()
                Right _ -> assertFailure "genPatroni accepted it"

-------------------------------------------------------------------------------

graphTests :: [TestTree]
graphTests =
    [ testCase "the deployment: every member, every HAProxy box, every bouncer, every instance, every box" $ do
        let order = Dag.dagOrder dag0
        mapM_
            (\r -> assertBool (show r) (r `elem` order))
            ( [mkRef "control-plane-patroni" ("prod" :: Text)]
                <> [memberRef m | m <- ["pg1", "pg2", "pg3"]]
                <> [haproxyRef h | h <- ["haproxy-a", "haproxy-b"]]
                <> [bouncerRef b | b <- ["bouncer-a", "bouncer-b"]]
                <> [mkRef "control-plane-lb" ("prod" :: Text, l) | l <- ["lb1", "lb2" :: Text]]
                <> [mkRef "app-instance" n | n <- ["internal-tool.a0", "internal-tool.b0", "internal-tool.a1", "reports.x" :: Text]]
            )
    , testCase "no conflict in the deployment" $
        assertEqual "" 0 (length (Dag.dagConflicts dag0))
    , testCase "each instance waits for every member and for its own bouncer, not for the other" $
        mapM_
            ( \i -> do
                let from = mkRef "app-instance" i.pin_name
                mapM_ (\m -> assertBool (show (i.pin_name, m)) (reaches dag0 from (memberRef m))) ["pg1", "pg2", "pg3"]
                mapM_
                    (\b -> assertEqual (show (i.pin_name, b)) (b == i.pin_bouncer) (reaches dag0 from (bouncerRef b)))
                    ["bouncer-a", "bouncer-b"]
            )
            (planOf seed0).ppl_instances
    , testCase "members and HAProxy boxes wait for nothing of the deployment's" $
        mapM_
            (\r -> assertEqual (show r) [] [d | d <- reachable dag0 r, d `elem` deploymentRefs])
            ([memberRef m | m <- ["pg1", "pg2", "pg3"]] <> [haproxyRef h | h <- ["haproxy-a", "haproxy-b"]])
    , testCase "each bouncer waits for the HAProxy box it tries first only" $
        mapM_
            (\b -> assertEqual (show b.pbo_name) (map haproxyRef (take 1 b.pbo_setup.bset_haproxies)) [d | d <- reachable dag0 (bouncerRef b.pbo_name), d `elem` deploymentRefs])
            (planOf seed0).ppl_bouncers
    , testCase "on a member: the applications after Patroni, Patroni after its packages" $ do
        let setup = (firstOf (planOf seed0).ppl_members).pm_setup
            dag = foldOf (memberTargetOp setup)
            apps = mkRef "patroni-cluster-applications" ("prod-db" :: Text, "pg1" :: Text)
            member = mkRef "patroni-member" ("prod-db" :: Text, "pg1" :: Text)
            pkgs = mkRef "patroni-packages" (["patroni", "postgresql-16", "python3-etcd"] :: [Text])
        assertEqual "" 0 (length (Dag.dagConflicts dag))
        assertBool "applications after Patroni" (reaches dag apps member)
        assertBool "Patroni after its packages" (reaches dag member pkgs)
        assertBool
            "every package after the drop-in that stops postgresql-common creating a main cluster"
            (all (\r -> any ("createcluster.d/salmon-patroni.conf" `Text.isInfixOf`) [e.help | r' <- reachable dag r, Just a <- [Dag.representativeOf dag r'], let e = extension a]) [r | r <- Dag.dependenciesOf dag pkgs])
    , testCase "a member directive naming no member of the cluster is a refusing node" $ do
        let setup = (firstOf (planOf seed0).ppl_members).pm_setup
            dag = foldOf (memberTargetOp setup{mset_member = "pg9"})
        assertEqual "" [mkRef "patroni-control-plane-member" ("prod-db" :: Text, "pg9" :: Text)] (Dag.dagOrder dag)
    , testCase "on a bouncer: PgBouncer, and no HAProxy" $ do
        let b = firstOf (planOf seed0).ppl_bouncers
            dag = foldOf (bouncerTargetOp b.pbo_setup)
            top = mkRef "patroni-control-plane-bouncer" ("prod-db" :: Text, "bouncer-a" :: Text)
            units = [r | r <- Dag.dagOrder dag, reaches dag top r]
        assertEqual "" 0 (length (Dag.dagConflicts dag))
        assertBool (show units) (length units > 2)
        assertBool "pgbouncer" (any (\e -> "pgbouncer" `Text.isInfixOf` Text.toLower e.help) (allExts dag))
        assertBool "no haproxy" (not (any (\e -> "haproxy.cfg" `Text.isInfixOf` Text.toLower e.help) (allExts dag)))
    , testCase "on a bouncer: the PgBouncer version is checked (1.24.0 or later) before the service starts" $ do
        let b = firstOf (planOf seed0).ppl_bouncers
            dag = foldOf (bouncerTargetOp b.pbo_setup)
            version = mkRef "pgbouncer-version-at-least" ("1.24.0" :: Text)
            setups = [r | r <- Dag.dagOrder dag, Just a <- [Dag.representativeOf dag r], shorthand a == "pgbouncer-setup"]
        assertBool (show (Dag.dagOrder dag)) (version `elem` Dag.dagOrder dag)
        assertEqual "one setup node" 1 (length setups)
        assertBool "the setup (and so the service) after the version check" (all (\r -> reaches dag r version) setups)
    , testCase "on a bouncer: PGDG's repository is opt-in, and absent from the directive and the graph by default" $ do
        let b = firstOf (planOf seed0).ppl_bouncers
            dag = foldOf (bouncerTargetOp b.pbo_setup)
            offB = firstOf (planOf seed0{cp_bouncers = [bouncerA{pb_pgbouncer_from_pgdg = Just False}, bouncerB]}).ppl_bouncers
            kinds = [r | r <- Dag.dagOrder dag, any (`Text.isInfixOf` Text.pack (show r)) ["apt-repository", "pgbouncer-from-repository", "salmon-pgdg"]]
        assertEqual "" Nothing b.pbo_setup.bset_pgbouncer_from_pgdg
        assertEqual "false is the same directive as absent" b offB
        assertEqual "" [] kinds
        case Aeson.toJSON b.pbo_setup of
            Aeson.Object o -> assertBool "no key in the directive" (not (KeyMap.member "bset_pgbouncer_from_pgdg" o))
            other -> assertFailure (show other)
        assertEqual "no note on the bouncer" [] [n | e <- allExts dag, n <- e.notes, "PGDG" `Text.isInfixOf` n]
    , testCase "on a bouncer opting in: PgBouncer installed or upgraded from PGDG, before the version check" $ do
        let b = firstOf (planOf seed0{cp_bouncers = [bouncerA{pb_pgbouncer_from_pgdg = Just True}, bouncerB]}).ppl_bouncers
            dag = foldOf (bouncerTargetOp b.pbo_setup)
            version = mkRef "pgbouncer-version-at-least" ("1.24.0" :: Text)
            install = mkRef "pgbouncer-from-repository" ("salmon-pgdg" :: Text, "1.24.0" :: Text)
            pkg = mkRef "debian-deb" ("pgbouncer" :: Text)
            index = mkRef "apt-repository-index" ("salmon-pgdg" :: Text)
            guard = mkRef "apt-repository-no-other-source" ("/etc/apt" :: FilePath, "salmon-pgdg" :: Text)
            key = mkRef "apt-repository-key" ("/etc/apt/keyrings/salmon-pgdg.asc" :: FilePath)
        assertEqual "" (Just True) b.pbo_setup.bset_pgbouncer_from_pgdg
        assertEqual "" 0 (length (Dag.dagConflicts dag))
        assertBool "the version check after the install" (reaches dag version install)
        assertBool "the install after the repository's index" (reaches dag install index)
        assertBool "no deb node for pgbouncer (it would stop at dpkg's conffile prompt)" (pkg `notElem` Dag.dagOrder dag)
        assertBool "the key after the guard against another PGDG source" (reaches dag key guard)
        assertBool "a note on the bouncer" (any (\e -> any ("PGDG" `Text.isInfixOf`) e.notes) (allExts dag))
    , testCase "on a HAProxy box: HAProxy, and no PgBouncer" $ do
        let h = firstOf (planOf seed0).ppl_haproxies
            dag = foldOf (haproxyTargetOp h.pha_setup)
            top = mkRef "patroni-control-plane-haproxy" ("prod-db" :: Text, "haproxy-a" :: Text)
            units = [r | r <- Dag.dagOrder dag, reaches dag top r]
        assertEqual "" 0 (length (Dag.dagConflicts dag))
        assertBool (show units) (length units > 2)
        assertBool "haproxy" (any (\e -> "haproxy" `Text.isInfixOf` Text.toLower e.help) [e | r <- units, Just a <- [Dag.representativeOf dag r], let e = extension a])
        assertBool "no pgbouncer" (not (any (\e -> "pgbouncer" `Text.isInfixOf` Text.toLower e.help) (allExts dag)))
    , testCase "a hand-written bouncer directive with no HAProxy box resolved is a refusing node" $ do
        let b = firstOf (planOf seed0).ppl_bouncers
            dag = foldOf (bouncerTargetOp b.pbo_setup{bset_haproxy_hosts = []})
        assertEqual "" [mkRef "patroni-control-plane-bouncer" ("prod-db" :: Text, "bouncer-a" :: Text)] (Dag.dagOrder dag)
    , testCase "nothing public names a leader: no member is called primary or leader in any help or note" $
        mapM_
            ( \e ->
                mapM_
                    (\m -> assertBool (show (e.help : e.notes)) (not (any (\t -> any (`Text.isInfixOf` t) [m <> " is the leader", m <> " leads", "primary " <> m, "leader " <> m]) (e.help : e.notes))))
                    ["pg1", "pg2", "pg3"]
            )
            ( allExts dag0
                <> concat [allExts (foldOf (memberTargetOp m.pm_setup)) | m <- (planOf seed0).ppl_members]
                <> concat [allExts (foldOf (haproxyTargetOp h.pha_setup)) | h <- (planOf seed0).ppl_haproxies]
            )
    , testCase "a hand-written instance with no bouncer resolved is a refusing node" $ do
        let i = firstOf (planOf seed0).ppl_instances
        assertBool "" (either (const True) (const False) (instanceConfig i{pin_bouncer_host = ""}))
    ]
  where
    dag0 = foldOf (patroniPlanOp program (planOf seed0))
    deploymentRefs =
        [memberRef m | m <- ["pg1", "pg2", "pg3"]]
            <> [haproxyRef h | h <- ["haproxy-a", "haproxy-b"]]
            <> [bouncerRef b | b <- ["bouncer-a", "bouncer-b"]]
            <> [mkRef "app-instance" n | n <- ["internal-tool.a0", "internal-tool.b0", "internal-tool.a1", "reports.x" :: Text]]

memberRef :: Text -> Ref
memberRef m = mkRef "control-plane-patroni-member" ("prod" :: Text, m)

haproxyRef :: Text -> Ref
haproxyRef h = mkRef "control-plane-patroni-haproxy" ("prod" :: Text, h)

bouncerRef :: Text -> Ref
bouncerRef b = mkRef "control-plane-patroni-bouncer" ("prod" :: Text, b)

-------------------------------------------------------------------------------

scriptTests :: [TestTree]
scriptTests =
    [ testCase "the script holds paths, never a password, and asks whether the server is in recovery first" $ do
        let s' = applicationsScript setup0
        assertBool s' ("SELECT pg_is_in_recovery()" `isInfixOf` s')
        assertBool s' ("runuser -u postgres -- psql -p 5432" `isInfixOf` s')
        assertBool s' ("/etc/salmon/pg-apps/internal_tool.pgpass" `isInfixOf` s')
        assertBool s' ("CREATE DATABASE reporting OWNER reports" `isInfixOf` s')
    , testCase "not in recovery: the roles, their passwords and the databases are made" $
        withStandIn "f" True $ \(code, _, _, calls) -> do
            assertEqual "" ExitSuccess code
            assertBool calls ("CREATE ROLE internal_tool LOGIN" `isInfixOf` calls)
            assertBool calls ("ALTER ROLE reports LOGIN PASSWORD 'p''w';" `isInfixOf` calls)
            assertBool calls ("CREATE DATABASE internal_tool OWNER internal_tool" `isInfixOf` calls)
    , testCase "in recovery: nothing is made, and that is not a failure" $
        withStandIn "t" True $ \(code, out, _, calls) -> do
            assertEqual "" ExitSuccess code
            assertBool out ("in recovery" `isInfixOf` out)
            assertBool calls (not ("CREATE" `isInfixOf` calls))
    , testCase "a server that does not answer fails the script; it is not taken for a replica" $
        withStandIn "" True $ \(code, _, _, calls) -> do
            assertBool "" (code /= ExitSuccess)
            assertBool calls (not ("CREATE" `isInfixOf` calls))
    , testCase "a missing passfile fails, naming the path and nothing else" $
        withStandIn "f" False $ \(code, _, err, _) -> do
            assertBool "" (code /= ExitSuccess)
            assertBool err ("pre-provisioned file missing or unreadable: " `isInfixOf` err)
    , testCase "the password reaches psql on standard input, never in its arguments" $
        withStandIn "f" True $ \(_, _, _, calls) ->
            assertBool calls (not ("p''w" `isInfixOf` unlines [l | l <- lines calls, "ARGS " `isInfixOf` l]))
    ]
  where
    setup0 = (firstOf (planOf seed0).ppl_members).pm_setup

{- | Runs 'applicationsScript' with a @runuser@ on @PATH@ that answers
@pg_is_in_recovery()@ with the given word (empty: fails, as a server that is
not there), logs every call's arguments and standard input, and answers
@SELECT 1 FROM pg_database@ with nothing. The passfiles are written into a
temporary directory (or not), holding the password @p'w@.
-}
withStandIn :: String -> Bool -> ((ExitCode, String, String, String) -> IO ()) -> IO ()
withStandIn recovery withPassfiles k =
    withSystemTempDirectory "cp-patroni" $ \dir -> do
        let bin = dir </> "bin"
            pgapps = dir </> "pg-apps"
            logFile = dir </> "calls.log"
            stub = bin </> "runuser"
        createDirectoryIfMissing True bin
        createDirectoryIfMissing True pgapps
        writeFile logFile ""
        writeFile stub $
            unlines
                [ "#!/bin/sh"
                , "echo \"ARGS $*\" >> " <> logFile
                , "case \"$*\" in"
                , "  *pg_is_in_recovery*) " <> (if null recovery then "exit 2" else "echo " <> recovery <> "; exit 0") <> " ;;"
                , "  *\" -c \"*) exit 0 ;;"
                , "  *) cat >> " <> logFile <> " ;;"
                , "esac"
                ]
        p <- getPermissions stub
        setPermissions stub (setOwnerExecutable True p)
        let apps = [ClusterApplication "internal_tool" "internal_tool" (pgapps </> "internal_tool.pgpass"), ClusterApplication "reports" "reporting" (pgapps </> "reports.pgpass")]
        if withPassfiles
            then mapM_ (\a -> writeFile a.ca_passfile "*:*:*:x:p'w\n") apps
            else pure ()
        environment <- getEnvironment
        let path = bin <> ":" <> fromMaybe "/usr/bin:/bin" (lookup "PATH" environment)
            script = applicationsScript ((firstOf (planOf seed0).ppl_members).pm_setup){mset_applications = apps}
        (code, out, err) <- readCreateProcessWithExitCode (proc "sh" ["-s"]){env = Just (("PATH", path) : filter ((/= "PATH") . fst) environment)} script
        calls <- readFile logFile
        length calls `seq` k (code, out, err, calls)

-------------------------------------------------------------------------------

declarationTests :: [TestTree]
declarationTests =
    [ testCase "a declaration with cp_patroni loads as the Patroni variant, binaries anchored at its directory" $
        withSystemTempDirectory "cp-patroni-decl" $ \dir -> do
            let file = dir </> "deployment.json"
            LByteString.writeFile file (Aeson.encode seed0{cp_apps = [tool{app_binary = "bin/internaltool"}, reports]})
            loaded <- loadDeclaration file
            case loaded of
                Right (PatroniDeclaration cp) -> do
                    assertEqual "" (dir </> "bin/internaltool") (firstOf cp.cp_apps).app_binary
                    assertEqual "" [] (patroniProblems cp)
                other -> assertFailure (show other)
    , testCase "the pair's declaration still loads as the pair's" $ do
        loaded <- loadDeclaration "test/fixtures/control-plane-declaration.json"
        case loaded of
            Right (PairDeclaration _) -> pure ()
            other -> assertFailure (show other)
    , testCase "cp_patroni with cp_pair is refused" $
        withSystemTempDirectory "cp-patroni-decl" $ \dir -> do
            let file = dir </> "deployment.json"
                withKeys = case Aeson.toJSON seed0 of
                    Aeson.Object o -> Aeson.Object (objectOf [("cp_pair", Aeson.object [])] <> o)
                    v -> v
            LByteString.writeFile file (Aeson.encode withKeys)
            loaded <- loadDeclaration file
            case loaded of
                Left why -> assertBool why ("has no cp_pair" `isInfixOf` why)
                Right d -> assertFailure (show d)
    , testCase "--terraform-outputs without a cp_terraform is refused" $
        withSystemTempDirectory "cp-patroni-decl" $ \dir -> do
            let file = dir </> "deployment.json"
            LByteString.writeFile file (Aeson.encode seed0)
            loaded <- loadDeclarationWith (Just "outputs.json") file
            case loaded of
                Left why -> assertBool why ("--terraform-outputs was given, but the declaration has no cp_terraform" `isInfixOf` why)
                Right d -> assertFailure (show d)
    , testCase "the example declaration in the module notes' shape decodes" $ do
        loaded <- loadDeclaration "test/fixtures/control-plane-patroni-declaration.json"
        case loaded of
            Right (PatroniDeclaration cp) -> assertEqual "" [] (patroniProblems cp)
            other -> assertFailure (show other)
    ]
  where
    objectOf kvs = case Aeson.object kvs of
        Aeson.Object o -> o
        _ -> mempty

-------------------------------------------------------------------------------

propertyTests :: [TestTree]
propertyTests =
    [ testProperty "a generated seed unfolds and folds without conflict" $
        forAll genSeed $ \seed ->
            counterexample (show (patroniProblems seed)) $
                null (patroniProblems seed) && null (Dag.dagConflicts (foldOf (patroniPlanOp program (planOf seed))))
    , testProperty "an instance's bouncer depends on its name and the set of bouncers only" $
        forAll genBouncers $ \bs ->
            forAll (shuffle bs) $ \shuffled ->
                forAll genName $ \name ->
                    labelHashBouncer bs name === labelHashBouncer shuffled name
                        .&&. maybe False (`elem` bs) (labelHashBouncer bs name)
    , testProperty "removing a bouncer moves only the instances that were on it" $
        forAll genBouncers $ \bs ->
            forAll (elements bs) $ \gone ->
                forAll (vectorOf 30 genName) $ \names ->
                    let rest = filter (/= gone) bs
                     in not (null rest) ==>> all (\n -> labelHashBouncer bs n == Just gone || labelHashBouncer rest n == labelHashBouncer bs n) names
    , testProperty "a bouncer's HAProxy box: pinned, else by name; removing a box moves only its bouncers" $
        forAll genSeed $ \seed ->
            let plan = planOf seed
                boxes = map (.hb_name) seed.cp_haproxy_boxes
                byName = Map.fromList [(b.pbo_name, firstOf b.pbo_setup.bset_haproxies) | b <- plan.ppl_bouncers]
                pinsKept = and [Map.lookup b.pb_name byName == Just p | b <- seed.cp_bouncers, Just p <- [b.pb_haproxy]]
                everyOnABox = all (`elem` boxes) (Map.elems byName)
                gone = firstOf boxes
                rest = drop 1 seed.cp_haproxy_boxes
                unpinned = [b{pb_haproxy = Nothing} | b <- seed.cp_bouncers]
                before = Map.fromList [(b.pb_name, haproxyOfBouncer seed{cp_bouncers = unpinned} b) | b <- unpinned]
                after = [(b.pb_name, haproxyOfBouncer seed{cp_bouncers = unpinned, cp_haproxy_boxes = rest} b) | b <- unpinned]
                stable = null rest || all (\(n, h) -> Map.lookup n before == Just (Just gone) || Map.lookup n before == Just h) after
             in counterexample (show (byName, before, after)) (pinsKept && everyOnABox && stable)
    , testProperty "every bouncer lists every HAProxy box once, its first the box above; removing a box keeps the others' order" $
        forAll genSeed $ \seed ->
            let plan = planOf seed
                boxes = map (.hb_name) seed.cp_haproxy_boxes
                listsAll = and [sort b.pbo_setup.bset_haproxies == sort boxes && length b.pbo_setup.bset_haproxy_hosts == length boxes | b <- plan.ppl_bouncers]
                firstIsTheBox = and [Just (firstOf (haproxiesOfBouncer seed b)) == haproxyOfBouncer seed b | b <- seed.cp_bouncers]
                rest = drop 1 seed.cp_haproxy_boxes
                unpinned = [b{pb_haproxy = Nothing} | b <- seed.cp_bouncers]
                orderKept =
                    null rest
                        || and [filter (/= firstOf boxes) (haproxiesOfBouncer seed b) == haproxiesOfBouncer seed{cp_haproxy_boxes = rest} b | b <- unpinned]
             in counterexample (show [(b.pbo_name, b.pbo_setup.bset_haproxies) | b <- plan.ppl_bouncers]) (listsAll && firstIsTheBox && orderKept)
    , testProperty "adding or removing other instances moves no instance" $
        forAll genSeed $ \seed ->
            forAll (traverse (\a -> (\is -> a{app_instances = is}) <$> sublistOf a.app_instances) seed.cp_apps) $ \fewer ->
                let fewer' = [a | a <- fewer, not (null a.app_instances)]
                    before = Map.fromList [(i.pin_name, i.pin_bouncer) | i <- (planOf seed).ppl_instances]
                    after = [(i.pin_name, i.pin_bouncer) | i <- (planOf seed{cp_apps = fewer'}).ppl_instances]
                 in all (\(n, b) -> Map.lookup n before == Just b) after
    , testProperty "pins are kept; every instance has a bouncer of the deployment" $
        forAll genSeed $ \seed ->
            let plan = planOf seed
                pins = Map.fromList [(app.app_name <> "." <> i.inst_label, p) | app <- seed.cp_apps, i <- app.app_instances, Just p <- [i.inst_bouncer]]
             in all (\i -> i.pin_bouncer `elem` map (.pb_name) seed.cp_bouncers && maybe True (== i.pin_bouncer) (Map.lookup i.pin_name pins)) plan.ppl_instances
    , testProperty "many instances spread over every bouncer" $
        forAll genBouncers $ \bs ->
            let names = [Text.pack ("app.i" <> show j) | j <- [1 .. 60 :: Int]]
                used = Set.fromList [b | Just b <- map (labelHashBouncer bs) names]
             in Set.size used === length (nub bs)
    , testProperty "one role per application, a line per role and bouncer, every database routed by every bouncer" $
        forAll genSeed $ \seed ->
            let plan = planOf seed
                hba = plan.ppl_cluster.cs_pg_hba
             in take (length hba0) hba === hba0
                    .&&. length (drop (length hba0) hba) === length seed.cp_apps * length (nub [fromMaybe h.hb_ssh_host h.hb_for_members | h <- seed.cp_haproxy_boxes])
                    .&&. all (\b -> sort b.pbo_setup.bset_databases == sort (nub (map databaseOf seed.cp_apps))) plan.ppl_bouncers
                    .&&. nub (map roleOf seed.cp_apps) === map roleOf seed.cp_apps
    , testProperty "every member renders the same patroni.yml but for itself" $
        forAll genSeed $ \seed ->
            let c = (planOf seed).ppl_cluster
             in length (nub [normalise m (Patroni.renderPatroni (patroniConfigOf c m)) | m <- c.cs_members]) === 1
    , testProperty "the plan and the seed read back as written" $
        forAll genSeed $ \seed ->
            Aeson.decode (Aeson.encode seed) === Just seed
                .&&. fmap planIn (Aeson.decode (Aeson.encode (PatroniControlPlane (planOf seed)))) === Just (Just (planOf seed))
    ]
  where
    a ==>> b = not a || b

planIn :: Spec -> Maybe PatroniPlan
planIn (PatroniControlPlane p) = Just p
planIn _ = Nothing

-- | A member's patroni.yml with its own name and addresses blanked.
normalise :: MemberSpec -> Text -> Text
normalise m = Text.replace ("\"" <> m.ms_name <> "\"") "\"NAME\"" . Text.replace (m.ms_address <> ":") "ADDR:"

genBouncers :: Gen [Text]
genBouncers = do
    n <- choose (1, 5)
    pure [Text.pack ("bouncer-" <> show i) | i <- [1 .. n :: Int]]

genName :: Gen Text
genName = do
    app <- elements ["tool", "reports", "svc-x"]
    l <- choose (0, 999 :: Int)
    pure (app <> ".i" <> Text.pack (show l))

-- | A valid seed: 1-3 members, 1-3 bouncers, 1-3 applications of 1-4 instances.
genSeed :: Gen PatroniControlPlaneSeed
genSeed = do
    nMembers <- choose (1, 3)
    nBouncers <- choose (1, 3)
    nBoxes <- choose (1, 3)
    let ms = [ClusterMemberSeed (Text.pack ("pg" <> show i)) "root" (Text.pack ("10.0.0." <> show i)) Nothing | i <- [1 .. nMembers :: Int]]
    hs <-
        traverse
            ( \i -> do
                forMembers <- elements [Nothing, Just (Text.pack ("172.16.0." <> show i))]
                pure (HaproxyBoxSeed (Text.pack ("haproxy-" <> show i)) "root" (Text.pack ("10.0.0." <> show (20 + i))) forMembers Nothing Nothing)
            )
            [1 .. nBoxes :: Int]
    bs <-
        traverse
            ( \i -> do
                pin <- elements [Nothing, Nothing, Just "haproxy-1"]
                pure (BouncerSeed (Text.pack ("bouncer-" <> show i)) "root" (Text.pack ("10.0.0." <> show (10 + i))) pin Nothing Nothing Nothing Nothing Nothing Nothing)
            )
            [1 .. nBouncers :: Int]
    nApps <- choose (1, 3)
    apps <- traverse genApp [1 .. nApps :: Int]
    pure seed0{cp_patroni = cluster0{cluster_members = ms}, cp_haproxy_boxes = hs, cp_bouncers = bs, cp_apps = apps}
  where
    genApp i = do
        nInstances <- choose (1, 4)
        db <- elements [Nothing, Just (Text.pack ("db" <> show i))]
        insts <-
            traverse
                ( \j -> do
                    pin <- elements [Nothing, Nothing, Just "bouncer-1"]
                    pure (InstanceSeed (Text.pack ("i" <> show j)) "admin" (Text.pack ("10.1." <> show i <> "." <> show j)) pin Nothing)
                )
                [1 .. nInstances :: Int]
        name <- elements ["app", "tool-x", "svc"]
        pure
            AppSeed
                { app_name = name <> Text.pack (show i)
                , app_database = db
                , app_binary = "/build/app"
                , app_args = ["--port", "8080"]
                , app_connstring_flag = "--db-uri-file"
                , app_http_port = 8000 + i
                , app_server_name = Text.pack ("s" <> show i <> ".example.com")
                , app_instances = insts
                }

-------------------------------------------------------------------------------
-- Fixture: three members, two HAProxy boxes, two bouncers, two applications, two boxes, a zone.

self0 :: Self.SelfPath
self0 = Self.SelfPath "/usr/local/bin/salmon-control-plane"

planOf :: PatroniControlPlaneSeed -> PatroniPlan
planOf seed = either (error . show) id (genPatroni self0 seed)

hba0 :: [Text]
hba0 =
    [ "local all postgres peer"
    , "host replication replicator 10.0.0.0/24 scram-sha-256"
    , "host all postgres 10.0.0.0/24 scram-sha-256"
    , "host replication all 127.0.0.1/32 scram-sha-256"
    ]

members0 :: [ClusterMemberSeed]
members0 =
    [ ClusterMemberSeed "pg1" "root" "10.0.0.1" Nothing
    , ClusterMemberSeed "pg2" "root" "10.0.0.2" Nothing
    , ClusterMemberSeed "pg3" "root" "10.0.0.3" (Just "pg3.db")
    ]

cluster0 :: ClusterSeed
cluster0 =
    ClusterSeed
        { cluster_scope = "prod-db"
        , cluster_namespace = Nothing
        , cluster_etcd_hosts = ["10.0.0.9:2379"]
        , cluster_pg_version = "16"
        , cluster_pg_cluster = Nothing
        , cluster_pg_port = Nothing
        , cluster_rest_port = Nothing
        , cluster_config_dir = Nothing
        , cluster_secrets_file = "/etc/patroni/secrets.yml"
        , cluster_pg_hba = hba0
        , cluster_bootstrap_parameters = Nothing
        , cluster_packages = Nothing
        , cluster_members = members0
        , cluster_failsafe_at_bootstrap = Nothing
        , cluster_live_settings = Nothing
        }

haproxyA :: HaproxyBoxSeed
haproxyA = HaproxyBoxSeed "haproxy-a" "root" "10.0.0.6" (Just "10.0.0.60") (Just "haproxy-a.db") Nothing

haproxyB :: HaproxyBoxSeed
haproxyB = HaproxyBoxSeed "haproxy-b" "root" "10.0.0.7" Nothing Nothing (Just 5000)

bouncerA :: BouncerSeed
bouncerA = BouncerSeed "bouncer-a" "root" "10.0.0.4" Nothing (Just "bouncer-a.apps") Nothing Nothing Nothing Nothing Nothing

bouncerB :: BouncerSeed
bouncerB = BouncerSeed "bouncer-b" "root" "10.0.0.5" (Just "haproxy-b") Nothing (Just 6433) (Just 300) Nothing Nothing Nothing

seed0 :: PatroniControlPlaneSeed
seed0 =
    PatroniControlPlaneSeed
        { cp_name = "prod"
        , cp_patroni = cluster0
        , cp_haproxy_boxes = [haproxyA, haproxyB]
        , cp_bouncers = [bouncerA, bouncerB]
        , cp_hba_method = "scram-sha-256"
        , cp_member_passfile_dir = "/etc/salmon/pg-apps"
        , cp_app_passfile_dir = "/run/app-secrets"
        , cp_bouncer_password_dir = "/etc/salmon/pg-bouncer"
        , cp_apps = [tool, reports]
        , cp_lb = LbSeed [LbBox "lb1" "203.0.113.2" "admin" "10.0.2.1", LbBox "lb2" "203.0.113.1" "admin" "10.0.2.2"] 80 "/etc/nginx/conf.d"
        , cp_dns = Just (DnsSeed "my-project" "example-zone" "example.com." 300)
        , cp_profile = Nothing
        , cp_terraform = Nothing
        , cp_replicas = Nothing
        , cp_monitoring = Nothing
        , cp_etcd = Nothing
        }

tool :: AppSeed
tool =
    AppSeed
        { app_name = "internal-tool"
        , app_database = Nothing
        , app_binary = "/build/internaltool"
        , app_args = ["--port", "8080"]
        , app_connstring_flag = "--db-uri-file"
        , app_http_port = 8080
        , app_server_name = "tool.example.com"
        , app_instances =
            [ InstanceSeed "a0" "admin" "10.0.1.10" Nothing Nothing
            , InstanceSeed "b0" "admin" "10.0.1.11" (Just "bouncer-b") Nothing
            , InstanceSeed "a1" "admin" "10.0.1.12" Nothing (Just "10.1.1.12")
            ]
        }

reports :: AppSeed
reports =
    AppSeed
        { app_name = "reports"
        , app_database = Just "reporting"
        , app_binary = "/build/reports"
        , app_args = []
        , app_connstring_flag = "--db="
        , app_http_port = 9000
        , app_server_name = "reports.example.com"
        , app_instances = [InstanceSeed "x" "admin" "10.0.1.20" Nothing Nothing]
        }

-------------------------------------------------------------------------------

foldOf :: Op -> Dag.Dag Extension
foldOf = Dag.foldDag Dag.sameRepresentative . evalDeps

allExts :: Dag.Dag Extension -> [Extension]
allExts dag = map extension (Map.elems (Dag.dagNodes dag))

-- | Everything a node depends on, transitively.
reachable :: Dag.Dag Extension -> Ref -> [Ref]
reachable dag start = go Set.empty (Dag.dependenciesOf dag start)
  where
    go seen [] = Set.toList seen
    go seen (r : rs)
        | r `Set.member` seen = go seen rs
        | otherwise = go (Set.insert r seen) (Dag.dependenciesOf dag r <> rs)

reaches :: Dag.Dag Extension -> Ref -> Ref -> Bool
reaches dag from to = to `elem` reachable dag from

-- | The first of a fixture's non-empty lists.
firstOf :: [a] -> a
firstOf (x : _) = x
firstOf [] = error "an empty fixture list"
