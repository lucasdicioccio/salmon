{- | Layer 0 coverage for the Patroni variant's alert rules (@cp_monitoring@'s
@mon_alerts@, "ControlPlane.Patroni.Alerts"): absent, a monitored
declaration's directive is the bytes it was (a fixture captured from the
binary before alerts existed) and nothing is written; present, the rules,
their thresholds, the file on the commanding machine, and the refusals.
Whether Prometheus accepts the rules and fires them on synthetic series was
checked by hand with @promtool check rules@ and @promtool test rules@ (see
the module notes); nothing here runs Prometheus.
-}
module Test.ControlPlanePatroniAlertsSpec (tests) where

import qualified Data.Aeson as Aeson
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Lazy as LByteString
import Data.Functor.Identity (runIdentity)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.IO as Text
import System.Directory (doesDirectoryExist, doesFileExist)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.QuickCheck (Gen, choose, elements, forAll, (===))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)
import Test.Tasty.QuickCheck (testProperty)

import qualified Salmon.Actions.UpDown as UpDown
import Salmon.Builtin.Extension (Extension, Op, check, down, dynamics, evalDeps, help, notes, ref, up)
import qualified Salmon.Builtin.Nodes.Self as Self
import Salmon.Op.Actions (Act (..))
import qualified Salmon.Op.Dag as Dag
import Salmon.Op.Ref (Ref, mkRef)
import Salmon.Reporter (silent)

import ControlPlane (Declaration (..), loadDeclaration)
import ControlPlane.Ops (program)
import ControlPlane.Patroni.Alerts
import ControlPlane.Patroni.Gen
import ControlPlane.Patroni.Ops (patroniPlanOp)
import ControlPlane.Patroni.Seed
import ControlPlane.Spec

import Test.ControlPlanePatroniSpec (genSeed, planOf, seed0)

tests :: TestTree
tests =
    testGroup
        "ControlPlane.Patroni alert rules (mon_alerts)"
        [ testGroup "absent" absentTests
        , testGroup "present" presentTests
        , testGroup "refusals" refusalTests
        , testGroup "properties" propertyTests
        ]

alerts0 :: AlertsSeed
alerts0 = AlertsSeed "/etc/prometheus/rules/prod-db.yml" Nothing Nothing Nothing Nothing

mon0 :: MonitoringSeed
mon0 =
    MonitoringSeed
        { mon_targets_file = "/etc/prometheus/file_sd/prod-db.json"
        , mon_agent_listen = Nothing
        , mon_agent_port = Nothing
        , mon_haproxy_port = Nothing
        , mon_labels = Just (Map.fromList [("env", "prod")])
        , mon_pgbouncer = Nothing
        , mon_alerts = Nothing
        , mon_security = Nothing
        , mon_agent_hardened = Nothing
        }

seedM, seedA :: PatroniControlPlaneSeed
seedM = seed0{cp_monitoring = Just mon0}
seedA = seed0{cp_monitoring = Just mon0{mon_alerts = Just alerts0}}

withAlerts :: AlertsSeed -> PatroniControlPlaneSeed
withAlerts a = seed0{cp_monitoring = Just mon0{mon_alerts = Just a}}

rulesOf :: PatroniControlPlaneSeed -> AlertRulesSetup
rulesOf seed = case (planOf seed).ppl_alert_rules of
    Just r -> r
    Nothing -> error "no rules"

names :: AlertRulesSetup -> [Text]
names = map (.alert_name) . alertsOf

rulesRef :: Ref
rulesRef = mkRef "control-plane-patroni-alert-rules" ("prod" :: Text, "/etc/prometheus/rules/prod-db.yml" :: FilePath)

encoded :: Spec -> ByteString.ByteString
encoded = LByteString.toStrict . Aeson.encode

-------------------------------------------------------------------------------

absentTests :: [TestTree]
absentTests =
    [ testCase "the monitored fixture declaration configures to the directive it did before alerts (bytes)" $ do
        -- captured from master's binary (03a938a), its own path replaced by
        -- the one 'genPatroni' is given here
        loaded <- loadDeclaration "test/fixtures/control-plane-patroni-monitored-declaration.json"
        before <- LByteString.readFile "test/fixtures/control-plane-patroni-monitored-directive-before-alerts.json"
        case loaded of
            Right (PatroniDeclaration cp) -> do
                assertEqual "" Nothing (cp.cp_monitoring >>= (.mon_alerts))
                case genPatroni (Self.SelfPath "/usr/local/bin/salmon-control-plane") cp of
                    Left ps -> assertFailure (show ps)
                    Right plan -> assertEqual "" before (Aeson.encode (PatroniControlPlane plan))
            other -> assertFailure (show other)
    , testCase "without alerts (monitored or not), no rules in the plan, no key in the directive, no node" $
        mapM_
            ( \seed -> do
                let plan = planOf seed
                assertEqual "" Nothing plan.ppl_alert_rules
                assertBool "" (not ("\"ppl_alert_rules\"" `ByteString.isInfixOf` encoded (PatroniControlPlane plan)))
                assertEqual "" [] [e.help | e <- allExts (foldOf (patroniPlanOp program plan)), "alert" `Text.isInfixOf` Text.toLower (Text.unwords (e.help : e.notes))]
            )
            [seed0, seedM]
    ]

-------------------------------------------------------------------------------

presentTests :: [TestTree]
presentTests =
    [ testCase "the defaults: 1 MiB for 5m, the rest for 1m, no seconds rule, the env label kept" $ do
        let r = rulesOf seedA
        assertEqual "" (AlertRulesSetup "prod" "prod-db" "/etc/prometheus/rules/prod-db.yml" 1048576 Nothing "5m" "1m" ["env"] False) r
    , testCase "the rules, in order; the seconds and replica rules only when asked for or declared" $ do
        let base =
                [ "ControlPlaneTargetDown"
                , "ControlPlaneUnitNotActive"
                , "PatroniNoLeader"
                , "PatroniSeveralLeaders"
                , "PatroniNoMemberAnswers"
                , "PatroniFailsafeActive"
                , "PatroniPostgresNotRunning"
                , "PatroniReplicaNotStreaming"
                , "PatroniReplicaLagBytes"
                ]
            haproxy = ["HaproxyLeaderListenerNoMember", "HaproxyLeaderListenerSeveralMembers"]
            replicated = (withAlerts alerts0{alerts_lag_seconds = Just 60}){cp_replicas = Just (ReplicasSeed Nothing Nothing [] Nothing Nothing Nothing)}
        assertEqual "" (base <> haproxy) (names (rulesOf seedA))
        assertEqual "" (base <> ["PatroniReplicaLagSeconds"] <> haproxy <> ["HaproxyReplicaListenerNoMember"]) (names (rulesOf replicated))
    , testCase "the lag threshold follows cp_replicas' rep_max_lag_bytes when declared; alerts_lag_bytes wins over it" $ do
        let replicas lag = Just (ReplicasSeed Nothing lag [] Nothing Nothing Nothing)
            bound = (withAlerts alerts0){cp_replicas = replicas (Just 4194304)}
            unbounded = (withAlerts alerts0){cp_replicas = replicas Nothing}
            fallback = (withAlerts alerts0){cp_replicas = Just (ReplicasSeed Nothing (Just 4194304) [] Nothing Nothing (Just True))}
            explicit = (withAlerts alerts0{alerts_lag_bytes = Just 16777216}){cp_replicas = replicas (Just 4194304)}
        assertEqual "bound" 4194304 (rulesOf bound).ars_lag_bytes
        assertEqual "leader fallback, bound" 4194304 (rulesOf fallback).ars_lag_bytes
        assertEqual "no bound: the default" defaultLagBytes (rulesOf unbounded).ars_lag_bytes
        assertEqual "explicit" 16777216 (rulesOf explicit).ars_lag_bytes
        case [a | a <- alertsOf (rulesOf bound), a.alert_name == "PatroniReplicaLagBytes"] of
            [a] -> assertBool (Text.unpack a.alert_expr) (" > 4194304" `Text.isSuffixOf` a.alert_expr)
            other -> assertFailure (show other)
    , testCase "every rule selects this deployment's series only; the lag rule says its threshold; durations as declared" $ do
        let r = rulesOf (withAlerts alerts0{alerts_lag_bytes = Just 16777216, alerts_lag_for = Just "10m", alerts_for = Just "90s"})
        mapM_ (\a -> assertBool (Text.unpack a.alert_expr) ("cp_deployment=\"prod\"" `Text.isInfixOf` a.alert_expr)) (alertsOf r)
        case [a | a <- alertsOf r, a.alert_name == "PatroniReplicaLagBytes"] of
            [a] -> do
                assertBool (Text.unpack a.alert_expr) (" > 16777216" `Text.isSuffixOf` a.alert_expr)
                assertEqual "" "10m" a.alert_for
            other -> assertFailure (show other)
        assertEqual "" ["90s"] (Set.toList (Set.fromList [a.alert_for | a <- alertsOf r, a.alert_name /= "PatroniReplicaLagBytes"]))
    , testCase "the sums over the cluster keep the declaration's labels; a per-member rule keeps the member's" $ do
        let r = rulesOf seedA
            expr n = Text.concat [a.alert_expr | a <- alertsOf r, a.alert_name == n]
        assertBool "" ("sum by (cp_deployment, cp_cluster, env) (patroni_primary" `Text.isPrefixOf` expr "PatroniSeveralLeaders")
        assertBool "" ("group_right ()" `Text.isInfixOf` expr "PatroniReplicaLagBytes")
    , testCase "no rule names a member as leader or replica: no member name, no role label value (the box's listener names aside)" $ do
        let r = rulesOf seedA
            -- proxy="leader" is the name salmon gives a box's leader listener, not a member's role
            texts = concat [[Text.replace "proxy=\"leader\"" "" a.alert_expr, a.alert_summary, a.alert_description] | a <- alertsOf r]
        assertEqual "" [] [t | t <- texts, m <- ["pg1", "pg2", "pg3"], m `Text.isInfixOf` t]
        assertEqual "" [] [t | t <- texts, l <- ["role=", "leader\"", "primary\"", "replica\"", "replicas\""], l `Text.isInfixOf` t]
    , testCase "every rule says salmon acts on nothing; the severities are warning or critical" $ do
        let r = rulesOf seedA
        mapM_ (\a -> assertBool (Text.unpack a.alert_name) ("Salmon" `Text.isInfixOf` a.alert_description && "acts on nothing" `Text.isInfixOf` a.alert_description)) (alertsOf r)
        assertEqual "" (Set.fromList ["warning", "critical"]) (Set.fromList (map (.alert_severity) (alertsOf r)))
    , testCase "the rendered file: one group, every rule, every expression as a quoted string" $ do
        let r = rulesOf seedA
            text = renderRules r
        assertBool "" ("groups:\n  - name: \"salmon-control-plane-prod\"\n    rules:\n" `Text.isInfixOf` text)
        mapM_ (\a -> assertBool (Text.unpack a.alert_name) (("      - alert: " <> a.alert_name <> "\n") `Text.isInfixOf` text)) (alertsOf r)
        assertBool "" ("        expr: \"up{cp_deployment=\\\"prod\\\"} == 0\"\n" `Text.isInfixOf` text)
        assertEqual "" (length (alertsOf r)) (length (filter ("        expr: \"" `Text.isPrefixOf`) (Text.lines text)))
    , testCase "the deployment: the rules file waits for nothing and nothing but the deployment waits for it" $ do
        let dag = foldOf (patroniPlanOp program (planOf seedA))
            deployment = mkRef "control-plane-patroni" ("prod" :: Text)
        assertEqual "" 0 (length (Dag.dagConflicts dag))
        assertBool "" (reaches dag deployment rulesRef)
        assertEqual "nothing but the deployment waits for it" [deployment] (Dag.dependantsOf dag rulesRef)
        assertEqual "it waits only for its own file" (Set.fromList (reachable dag rulesRef)) (Set.fromList (reachable (foldOf (rulesFileOp (rulesOf seedA))) rulesRef))
        assertBool "" (any ("alerts: 11 alert rules (replay lag over 1048576 bytes for 5m, the rest for 1m), in /etc/prometheus/rules/prod-db.yml" `Text.isPrefixOf`) (concat [e.notes | e <- allExts dag]))
    , testCase "alerts change nothing else: the deployment's nodes are monitoring's plus the rules file's" $ do
        let without = Map.keysSet (Dag.dagNodes (foldOf (patroniPlanOp program (planOf seedM))))
            with = Map.keysSet (Dag.dagNodes (foldOf (patroniPlanOp program (planOf seedA))))
            rulesOnly = Map.keysSet (Dag.dagNodes (foldOf (rulesFileOp (rulesOf seedA))))
            deployment = mkRef "control-plane-patroni" ("prod" :: Text)
        assertEqual "" Set.empty (Set.delete deployment (without `Set.difference` with))
        assertEqual "" Set.empty ((with `Set.difference` without) `Set.difference` Set.insert deployment rulesOnly)
    , testCase "the rules file: on the commanding machine, nothing else (no ssh, no sudo, no self-call)" $ do
        let dag = foldOf (rulesFileOp (rulesOf seedA))
        assertEqual "" [] [e.help | e <- allExts dag, any (\w -> any (w `Text.isInfixOf`) (e.help : e.notes)) ["ssh", "sudo", "upload", "@"]]
    , testCase "the rules file: run up writes it where declared, run down removes the file and keeps the directory" $
        withSystemTempDirectory "cp-alerts" $ \dir -> do
            let file = dir </> "rules" </> "prod-db.yml"
                r = (rulesOf seedA){ars_file = file}
            ok <- UpDown.upTree silent (pure . runIdentity) (rulesFileOp r)
            assertBool "up" ok
            written <- Text.readFile file
            assertEqual "" (renderRules r) written
            wentDown <- UpDown.downTree silent (pure . runIdentity) (rulesFileOp r)
            assertBool "down" wentDown
            doesFileExist file >>= assertBool "the file is gone" . not
            doesDirectoryExist (dir </> "rules") >>= assertBool "the directory stays"
    , testCase "the directive with alerts round-trips through JSON" $ do
        let d = PatroniControlPlane (planOf seedA)
        assertEqual "" (Just (encoded d)) (encoded <$> Aeson.decodeStrict (encoded d))
    ]

-------------------------------------------------------------------------------

refusalTests :: [TestTree]
refusalTests =
    [ refuses "a relative rules file" "the rules file \"rules.yml\" is not an absolute path" alerts0{alerts_rules_file = "rules.yml"}
    , refuses "a rules file rule_files does not read" "does not end in .yml or .yaml" alerts0{alerts_rules_file = "/etc/prometheus/rules/prod.json"}
    , refuses "the targets file as the rules file" "the rules file is the targets file" alerts0{alerts_rules_file = "/etc/prometheus/file_sd/prod-db.yml"}
    , refuses "a lag of zero bytes" "alerts_lag_bytes 0 is not positive" alerts0{alerts_lag_bytes = Just 0}
    , refuses "negative seconds" "alerts_lag_seconds -5 is not positive" alerts0{alerts_lag_seconds = Just (-5)}
    , refuses "a duration Prometheus does not read" "alerts_lag_for \"5 min\" is not a Prometheus duration" alerts0{alerts_lag_for = Just "5 min"}
    , refuses "an empty duration" "alerts_for \"\" is not a Prometheus duration" alerts0{alerts_for = Just ""}
    , refuses "a unit alone" "alerts_for \"m\" is not a Prometheus duration" alerts0{alerts_for = Just "m"}
    , testCase "accepted: compound and millisecond durations" $
        mapM_ (\d -> assertEqual d [] (patroniProblems (withAlerts alerts0{alerts_for = Just (Text.pack d), alerts_lag_for = Just (Text.pack d)}))) ["90s", "1h30m", "500ms", "2d"]
    ]
  where
    refuses name needle a =
        testCase ("refused: " <> name) $ do
            let seed = case name of
                    "the targets file as the rules file" -> seed0{cp_monitoring = Just mon0{mon_targets_file = "/etc/prometheus/file_sd/prod-db.yml", mon_alerts = Just a}}
                    _ -> withAlerts a
            assertBool (show (patroniProblems seed)) (any (needle `Text.isInfixOf`) (patroniProblems seed))

-------------------------------------------------------------------------------

propertyTests :: [TestTree]
propertyTests =
    [ testProperty "alerts only add: the plan without its field is the monitored plan without alerts" $
        forAll genAlerted $ \(seed, a) ->
            let monitored = seed{cp_monitoring = (\m -> m{mon_alerts = Nothing}) <$> seed.cp_monitoring}
                alerted = seed{cp_monitoring = (\m -> m{mon_alerts = Just a}) <$> seed.cp_monitoring}
             in (planOf alerted){ppl_alert_rules = Nothing} === planOf monitored
    , testProperty "with alerts, a generated deployment folds without conflict, every rule selects it, and the directive round-trips" $
        forAll genAlerted $ \(seed, a) ->
            let alerted = seed{cp_monitoring = (\m -> m{mon_alerts = Just a}) <$> seed.cp_monitoring}
                plan = planOf alerted
                d = PatroniControlPlane plan
             in (length (Dag.dagConflicts (foldOf (patroniPlanOp program plan))), all (\r -> ("cp_deployment=\"" <> plan.ppl_name <> "\"") `Text.isInfixOf` r.alert_expr) (maybe [] alertsOf plan.ppl_alert_rules), encoded <$> Aeson.decodeStrict (encoded d))
                    === (0, True, Just (encoded d))
    ]

genAlerted :: Gen (PatroniControlPlaneSeed, AlertsSeed)
genAlerted = do
    seed <- genSeed
    bytes <- elements [Nothing, Just 1, Just 16777216]
    secs <- elements [Nothing, Just 30]
    lagFor <- elements [Nothing, Just "10m"]
    for' <- elements [Nothing, Just "30s", Just "1h30m"]
    n <- choose (0, 9 :: Int)
    let mon = mon0{mon_targets_file = "/srv/prom/targets-" <> show n <> ".json"}
    pure (seed{cp_monitoring = Just mon}, AlertsSeed ("/srv/prom/rules-" <> show n <> ".yml") bytes secs lagFor for')

-------------------------------------------------------------------------------

foldOf :: Op -> Dag.Dag Extension
foldOf = Dag.foldDag Dag.sameRepresentative . evalDeps

allExts :: Dag.Dag Extension -> [Extension]
allExts dag = map extension (Map.elems (Dag.dagNodes dag))

reachable :: Dag.Dag Extension -> Ref -> [Ref]
reachable dag start = go Set.empty (Dag.dependenciesOf dag start)
  where
    go seen [] = Set.toList seen
    go seen (r : rs)
        | r `Set.member` seen = go seen rs
        | otherwise = go (Set.insert r seen) (Dag.dependenciesOf dag r <> rs)

reaches :: Dag.Dag Extension -> Ref -> Ref -> Bool
reaches dag from to = to `elem` reachable dag from
