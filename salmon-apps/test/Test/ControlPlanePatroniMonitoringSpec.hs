{- | Layer 0 coverage for the Patroni variant's monitoring (@cp_monitoring@,
"ControlPlane.Patroni.Monitoring"): absent, the directive is the bytes it was
(a fixture captured from the binary before monitoring existed) and nothing of
it is rendered; present, the scrape targets, HAProxy's exporter, the agents,
the graphs and the refusals. Nothing here reaches a machine.
-}
module Test.ControlPlanePatroniMonitoringSpec (tests) where

import qualified Data.Aeson as Aeson
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Lazy as LByteString
import Data.Functor.Identity (runIdentity)
import Data.List (nub)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Text.IO as Text
import System.Directory (doesDirectoryExist, doesFileExist)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.QuickCheck (Gen, counterexample, elements, forAll, (.&&.), (===))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)
import Test.Tasty.QuickCheck (testProperty)

import qualified Salmon.Actions.UpDown as UpDown
import Salmon.Builtin.Extension (Extension, Op, check, down, dynamics, evalDeps, help, notes, ref, up)
import qualified Salmon.Builtin.Nodes.Haproxy as Haproxy
import qualified Salmon.Builtin.Nodes.Monitoring as Monitoring
import qualified Salmon.Builtin.Nodes.PgBouncer as PgBouncer
import qualified Salmon.Builtin.Nodes.PgBouncer.Exporter as Exporter
import qualified Salmon.Builtin.Nodes.Self as Self
import qualified Salmon.Builtin.Nodes.Systemd as Systemd
import Salmon.Op.Actions (Act (..))
import qualified Salmon.Op.Dag as Dag
import Salmon.Op.Ref (Ref, mkRef)
import Salmon.Reporter (silent)

import ControlPlane (Declaration (..), loadDeclaration)
import ControlPlane.Ops (program)
import ControlPlane.Patroni.Gen
import ControlPlane.Patroni.Monitoring
import ControlPlane.Patroni.Ops (bouncerTargetOp, haproxyTargetOp, memberTargetOp, patroniPlanOp)
import ControlPlane.Patroni.Seed
import ControlPlane.Spec

import Test.ControlPlanePatroniSpec (genSeed, planOf, seed0)

tests :: TestTree
tests =
    testGroup
        "ControlPlane.Patroni monitoring (cp_monitoring)"
        [ testGroup "absent" absentTests
        , testGroup "present" presentTests
        , testGroup "mon_agent_hardened" hardenedTests
        , testGroup "refusals" refusalTests
        , testGroup "properties" propertyTests
        , testGroup "PgBouncer's own metrics (mon_pgbouncer)" pgbouncerTests
        , testGroup "TLS and auth (mon_security)" securityTests
        ]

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

seedM :: PatroniControlPlaneSeed
seedM = seed0{cp_monitoring = Just mon0}

newKeys :: [ByteString.ByteString]
newKeys = ["\"ppl_scrape_targets\"", "\"mset_agent\"", "\"hset_metrics_port\"", "\"hset_agent\"", "\"bset_agent\"", "\"cp_monitoring\""] <> securityKeys

-- | The keys 'mon_security' adds to directives (absent without it).
securityKeys :: [ByteString.ByteString]
securityKeys = ["\"ag_web_config\"", "\"hset_metrics_crt\"", "\"hset_metrics_userlist\"", "\"cset_scrape_config\"", "\"mon_security\"", "\"bst_web_config\""]

-- | Every directive a plan sends: the deployment's and each machine's.
directives :: PatroniPlan -> [Spec]
directives plan =
    PatroniControlPlane plan
        : [PatroniMemberTarget pm.pm_setup | pm <- plan.ppl_members]
            <> [PatroniHaproxyTarget h.pha_setup | h <- plan.ppl_haproxies]
            <> [PatroniBouncerTarget b.pbo_setup | b <- plan.ppl_bouncers]

encoded :: Spec -> ByteString.ByteString
encoded = LByteString.toStrict . Aeson.encode

-- | The plan as it would be without monitoring.
strip :: PatroniPlan -> PatroniPlan
strip plan =
    plan
        { ppl_scrape_targets = Nothing
        , ppl_members = [pm{pm_setup = pm.pm_setup{mset_agent = Nothing}} | pm <- plan.ppl_members]
        , ppl_haproxies = [h{pha_setup = h.pha_setup{hset_metrics_port = Nothing, hset_agent = Nothing}} | h <- plan.ppl_haproxies]
        , ppl_bouncers = [b{pbo_setup = b.pbo_setup{bset_agent = Nothing, bset_stats = Nothing}} | b <- plan.ppl_bouncers]
        }

-------------------------------------------------------------------------------

absentTests :: [TestTree]
absentTests =
    [ testCase "the fixture declaration configures to the directive it did before monitoring (bytes)" $ do
        loaded <- loadDeclaration "test/fixtures/control-plane-patroni-declaration.json"
        before <- LByteString.readFile "test/fixtures/control-plane-patroni-directive-before-monitoring.json"
        case loaded of
            Right (PatroniDeclaration cp) -> do
                assertEqual "" Nothing cp.cp_monitoring
                case genPatroni (Self.SelfPath "/usr/local/bin/salmon-control-plane") cp of
                    Left ps -> assertFailure (show ps)
                    Right plan -> assertEqual "" before (Aeson.encode (PatroniControlPlane plan))
            other -> assertFailure (show other)
    , testCase "no directive carries a monitoring key" $
        mapM_ (\d -> assertBool (show (encoded d)) (not (any (`ByteString.isInfixOf` encoded d) newKeys))) (directives (planOf seed0))
    , testCase "no box renders an exporter, no target graph runs node_exporter, no targets file" $ do
        let plan = planOf seed0
        assertEqual "" Nothing plan.ppl_scrape_targets
        mapM_ (\h -> assertBool "" (not ("prometheus" `Text.isInfixOf` Haproxy.renderConfig (haproxyConfigOf h.pha_setup)))) plan.ppl_haproxies
        let targets =
                [memberTargetOp pm.pm_setup | pm <- plan.ppl_members]
                    <> [haproxyTargetOp h.pha_setup | h <- plan.ppl_haproxies]
                    <> [bouncerTargetOp b.pbo_setup | b <- plan.ppl_bouncers]
        mapM_ (\o -> assertEqual "" [] [e.help | e <- allExts (foldOf o), mentionsExporter e]) targets
        assertEqual "" [] [e.help | e <- allExts (foldOf (patroniPlanOp program plan)), any ("monitoring" `Text.isInfixOf`) e.notes]
    , testCase "a directive without the keys decodes, with Nothing in their place" $
        mapM_ (\d -> assertEqual "" (Just (encoded d)) (encoded <$> Aeson.decodeStrict (encoded d))) (directives (planOf seed0))
    ]

-------------------------------------------------------------------------------

presentTests :: [TestTree]
presentTests =
    [ testCase "every box renders HAProxy's exporter on 8404, every address; the file still validates" $
        mapM_
            ( \h -> do
                let cfg = haproxyConfigOf h.pha_setup
                    text = Haproxy.renderConfig cfg
                assertEqual "" [] (Haproxy.validate cfg)
                assertBool (Text.unpack text) ("\nfrontend prometheus\n    mode http\n    bind *:8404\n    http-request use-service prometheus-exporter if { path /metrics }\n    no log\n" `Text.isInfixOf` text)
            )
            (planOf seedM).ppl_haproxies
    , testCase "the exporter's block is the only difference a box's file has" $
        mapM_
            ( \(h, h0) -> do
                let with = Haproxy.renderConfig (haproxyConfigOf h.pha_setup)
                    without = Haproxy.renderConfig (haproxyConfigOf h0.pha_setup)
                assertEqual "" without (Text.replace "\nfrontend prometheus\n    mode http\n    bind *:8404\n    http-request use-service prometheus-exporter if { path /metrics }\n    no log\n" "" with)
            )
            (zip (planOf seedM).ppl_haproxies (planOf seed0).ppl_haproxies)
    , testCase "the scrape targets: each member's Patroni, each box's exporter, each machine's node_exporter" $ do
        let groups = collectorGroups seedM
            byJob j = [g | g <- groups, Map.lookup "job" g.sg_labels == Just j]
        assertEqual
            "patroni"
            [ (Map.fromList [("job", "patroni"), ("cp_deployment", "prod"), ("cp_cluster", "prod-db"), ("cp_member", m), ("env", "prod")], [ScrapeTarget a 8008])
            | (m, a) <- [("pg1", "10.0.0.1"), ("pg2", "10.0.0.2"), ("pg3", "pg3.db")]
            ]
            [(g.sg_labels, g.sg_targets) | g <- byJob "patroni"]
        assertEqual
            "haproxy"
            [ (Map.fromList [("job", "haproxy"), ("cp_deployment", "prod"), ("cp_cluster", "prod-db"), ("cp_haproxy_box", b), ("env", "prod")], [ScrapeTarget a 8404])
            | (b, a) <- [("haproxy-a", "haproxy-a.db"), ("haproxy-b", "10.0.0.7")]
            ]
            [(g.sg_labels, g.sg_targets) | g <- byJob "haproxy"]
        assertEqual
            "node"
            [ (Map.fromList [("job", "node"), ("cp_deployment", "prod"), ("cp_cluster", "prod-db"), ("cp_machine", host), ("cp_parts", parts), ("env", "prod")], [ScrapeTarget a 9100])
            | (host, a, parts) <-
                [ ("10.0.0.1", "10.0.0.1", "member:pg1")
                , ("10.0.0.2", "10.0.0.2", "member:pg2")
                , ("10.0.0.3", "pg3.db", "member:pg3")
                , ("10.0.0.6", "haproxy-a.db", "haproxy:haproxy-a")
                , ("10.0.0.7", "10.0.0.7", "haproxy:haproxy-b")
                , ("10.0.0.4", "bouncer-a.apps", "bouncer:bouncer-a")
                , ("10.0.0.5", "10.0.0.5", "bouncer:bouncer-b")
                ]
            ]
            [(g.sg_labels, g.sg_targets) | g <- byJob "node"]
        assertEqual "every group is one of the three" (length groups) (length (byJob "patroni" <> byJob "haproxy" <> byJob "node"))
    , testCase "the rendered file parses back to the targets and labels, and no label names a role" $ do
        let c = collectorSetup seedM
            st = scrapeTargetsOf c
            text = Monitoring.renderTargets st.scrape_groups
        assertEqual "" [] (Monitoring.validateTargets st)
        case Aeson.eitherDecodeStrict (Text.encodeUtf8 text) :: Either String [Map.Map Text Aeson.Value] of
            Left e -> assertFailure e
            Right parsed -> do
                assertEqual "" (length c.cset_groups) (length parsed)
                assertEqual
                    ""
                    [Aeson.toJSON [Monitoring.renderTarget (Monitoring.Target t.st_host t.st_port) | t <- g.sg_targets] | g <- c.cset_groups]
                    [Map.findWithDefault Aeson.Null "targets" o | o <- parsed]
        let values = concatMap (Map.elems . (.sg_labels)) c.cset_groups
        assertEqual "" [] [v | v <- values, any (`Text.isInfixOf` Text.toLower v) ["primary", "leader", "replica", "master", "standby"]]
    , testCase "a machine holding a box and a bouncer is one node_exporter target, listing both" $ do
        let seed = seedM{cp_bouncers = [b{pb_ssh_host = "10.0.0.6"} | b <- take 1 seed0.cp_bouncers] <> drop 1 seed0.cp_bouncers}
            nodes = [g | g <- collectorGroups seed, Map.lookup "job" g.sg_labels == Just "node"]
        assertEqual "" [] (patroniProblems seed)
        assertEqual "" [Just "haproxy:haproxy-a,bouncer:bouncer-a"] [Map.lookup "cp_parts" g.sg_labels | g <- nodes, Map.lookup "cp_machine" g.sg_labels == Just "10.0.0.6"]
        assertEqual "" (length (nub [Map.lookup "cp_machine" g.sg_labels | g <- nodes])) (length nodes)
    , testCase "every machine's agent is the same: Debian's exporter, its systemd collector on the three units" $ do
        let plan = planOf seedM
            agents = nub ([pm.pm_setup.mset_agent | pm <- plan.ppl_members] <> [h.pha_setup.hset_agent | h <- plan.ppl_haproxies] <> [b.pbo_setup.bset_agent | b <- plan.ppl_bouncers])
        assertEqual "" [Just (AgentSpec "0.0.0.0" 9100 ["patroni.service", "haproxy.service", "pgbouncer.service"] Nothing Nothing)] agents
        case agents of
            [Just a] -> do
                let cfg = agentConfigOf a
                assertEqual "" [] (Monitoring.validateAgent cfg)
                assertEqual
                    ""
                    ["ExecStart=/usr/bin/prometheus-node-exporter --web.listen-address=0.0.0.0:9100 --collector.systemd --collector.systemd.unit-include=(patroni[.]service|haproxy[.]service|pgbouncer[.]service)"]
                    [l | l <- Text.lines (Systemd.render_config (Monitoring.systemdConfig cfg)), "ExecStart=" `Text.isPrefixOf` l]
            _ -> assertFailure "one agent"
    , testCase "on a member, a box and a bouncer: node_exporter beside the target's graph, neither waiting for the other" $ do
        let plan = planOf seedM
            cases =
                [ (memberTargetOp pm.pm_setup, monitored ("member " <> pm.pm_member.ms_name), mkRef "patroni-cluster-applications" ("prod-db" :: Text, pm.pm_member.ms_name))
                | pm <- plan.ppl_members
                ]
                    <> [(haproxyTargetOp h.pha_setup, monitored ("HAProxy box " <> h.pha_name), mkRef "patroni-control-plane-haproxy" ("prod-db" :: Text, h.pha_name)) | h <- plan.ppl_haproxies]
                    <> [(bouncerTargetOp b.pbo_setup, monitored ("bouncer " <> b.pbo_name), mkRef "patroni-control-plane-bouncer" ("prod-db" :: Text, b.pbo_name)) | b <- plan.ppl_bouncers]
        mapM_
            ( \(o, top, own) -> do
                let dag = foldOf o
                    exporter = [r | r <- Dag.dagOrder dag, Just a <- [Dag.representativeOf dag r], mentionsExporter (extension a)]
                assertEqual (show top) 0 (length (Dag.dagConflicts dag))
                assertBool (show top) (reaches dag top own)
                assertBool (show (top, exporter)) (not (null exporter) && all (reaches dag top) exporter)
                assertBool "the target does not wait for the exporter" (not (any (reaches dag own) exporter))
                assertBool "the exporter does not wait for the target" (not (any (\r -> reaches dag r own) exporter))
            )
            cases
    , testCase "the deployment: the targets file waits for nothing and nothing but the deployment waits for it" $ do
        let dag = foldOf (patroniPlanOp program (planOf seedM))
            collector = targetsRef
            deployment = mkRef "control-plane-patroni" ("prod" :: Text)
            deploymentRefs =
                [mkRef "control-plane-patroni-member" ("prod" :: Text, m) | m <- ["pg1", "pg2", "pg3" :: Text]]
                    <> [mkRef "control-plane-patroni-haproxy" ("prod" :: Text, h) | h <- ["haproxy-a", "haproxy-b" :: Text]]
                    <> [mkRef "control-plane-patroni-bouncer" ("prod" :: Text, b) | b <- ["bouncer-a", "bouncer-b" :: Text]]
                    <> [mkRef "app-instance" n | n <- ["internal-tool.a0", "internal-tool.b0", "internal-tool.a1", "reports.x" :: Text]]
        assertEqual "" 0 (length (Dag.dagConflicts dag))
        assertBool "" (reaches dag deployment collector)
        assertEqual "" [] [r | r <- reachable dag collector, r `elem` deploymentRefs]
        assertEqual "" [] [r | r <- deploymentRefs, reaches dag r collector]
        assertBool "" (any ("monitoring: 3 members' Patroni /metrics, 2 HAProxy boxes' exporters, 7 machines' node_exporters" `Text.isPrefixOf`) (concat [e.notes | e <- allExts dag]))
    , testCase "the targets file: on the commanding machine, nothing else (no ssh, no sudo, no self-call)" $ do
        let dag = foldOf (targetsFileOp (collectorSetup seedM))
            files = [e | e <- allExts dag, "prod-db.json" `Text.isInfixOf` e.help]
        assertEqual "" 0 (length (Dag.dagConflicts dag))
        assertBool (show (map (.help) (allExts dag))) (not (null files))
        assertEqual "" [] [e.help | e <- allExts dag, mentionsExporter e]
        assertEqual "" [] [e.help | e <- allExts dag, any (\w -> any (w `Text.isInfixOf`) (e.help : e.notes)) ["ssh", "sudo", "upload", "@"]]
    , testCase "the targets file: run up writes it where declared, run down removes the file and keeps the directory" $
        withSystemTempDirectory "cp-monitoring" $ \dir -> do
            let file = dir </> "file_sd" </> "prod-db.json"
                c = (collectorSetup seedM){cset_file = file}
            ok <- UpDown.upTree silent (pure . runIdentity) (targetsFileOp c)
            assertBool "up" ok
            written <- Text.readFile file
            assertEqual "" (Monitoring.renderTargets (scrapeTargetsOf c).scrape_groups) written
            wentDown <- UpDown.downTree silent (pure . runIdentity) (targetsFileOp c)
            assertBool "down" wentDown
            doesFileExist file >>= assertBool "the file is gone" . not
            doesDirectoryExist (dir </> "file_sd") >>= assertBool "the directory stays"
    , testCase "ports and the listen address as declared" $ do
        let seed = seed0{cp_monitoring = Just mon0{mon_agent_port = Just 9200, mon_haproxy_port = Just 9201, mon_agent_listen = Just "::"}}
            plan = planOf seed
        assertEqual "" [] (patroniProblems seed)
        assertEqual "" [Just 9201] (nub [h.pha_setup.hset_metrics_port | h <- plan.ppl_haproxies])
        assertEqual "" [Just ("::", 9200)] (nub [(\a -> (a.ag_listen_addr, a.ag_port)) <$> b.pbo_setup.bset_agent | b <- plan.ppl_bouncers])
        assertBool "" (all (\h -> "    bind *:9201\n" `Text.isInfixOf` Haproxy.renderConfig (haproxyConfigOf h.pha_setup)) plan.ppl_haproxies)
    , testCase "the directives round-trip through JSON" $
        mapM_ (\d -> assertEqual "" (Just (encoded d)) (encoded <$> Aeson.decodeStrict (encoded d))) (directives (planOf seedM))
    , testCase "monitoring keeps the deployment's named nodes, changes only the seven machines' calls (their directives), adds the targets file" $ do
        let refsOf s = Set.fromList (Dag.dagOrder (foldOf (patroniPlanOp program (planOf s))))
            added = Set.toList (refsOf seedM `Set.difference` refsOf seed0)
            removed = Set.toList (refsOf seed0 `Set.difference` refsOf seedM)
            named =
                mkRef "control-plane-patroni" ("prod" :: Text)
                    : [mkRef "control-plane-patroni-member" ("prod" :: Text, m) | m <- ["pg1", "pg2", "pg3" :: Text]]
                        <> [mkRef "control-plane-patroni-haproxy" ("prod" :: Text, h) | h <- ["haproxy-a", "haproxy-b" :: Text]]
                        <> [mkRef "control-plane-patroni-bouncer" ("prod" :: Text, b) | b <- ["bouncer-a", "bouncer-b" :: Text]]
                        <> [mkRef "app-instance" n | n <- ["internal-tool.a0", "internal-tool.b0", "internal-tool.a1", "reports.x" :: Text]]
        mapM_ (\r -> assertBool (show r) (r `Set.member` refsOf seed0 && r `Set.member` refsOf seedM)) named
        assertEqual (show removed) 7 (length removed)
        assertBool (show added) (targetsRef `elem` added)
    ]
  where
    monitored :: Text -> Ref
    monitored machine = mkRef "patroni-control-plane-monitored" ("prod-db" :: Text, machine)
    targetsRef = mkRef "control-plane-patroni-scrape-targets" ("prod" :: Text, "/etc/prometheus/file_sd/prod-db.json" :: FilePath)

-------------------------------------------------------------------------------

refusalTests :: [TestTree]
refusalTests =
    [ refuses "node_exporter on Postgres' port" "node_exporter is on port 5432, which the deployment already uses for Postgres" mon0{mon_agent_port = Just 5432}
    , refuses "HAProxy's exporter on the leader listener's port" "HAProxy's exporter is on port 5000, which the deployment already uses for the HAProxy box" mon0{mon_haproxy_port = Just 5000}
    , refuses "node_exporter on a bouncer's port" "node_exporter is on port 6432, which the deployment already uses for the bouncer \"bouncer-a\"" mon0{mon_agent_port = Just 6432}
    , refuses "node_exporter on Patroni's REST port" "Patroni's REST API" mon0{mon_agent_port = Just 8008}
    , refuses "both exporters on one port" "node_exporter and HAProxy's exporter are both on port 9100" mon0{mon_haproxy_port = Just 9100}
    , refuses "a port that is not one" "mon_agent_port 70000 is not a port" mon0{mon_agent_port = Just 70000}
    , refuses "a relative targets file" "is not an absolute path" mon0{mon_targets_file = "file_sd/prod.json"}
    , refuses "a targets file Prometheus does not read" "does not end in .json, .yml or .yaml" mon0{mon_targets_file = "/etc/prometheus/file_sd/prod.txt"}
    , refuses "a label the deployment sets" "the label \"job\" is set by the deployment itself" mon0{mon_labels = Just (Map.fromList [("job", "x")])}
    , refuses "a reserved label" "starts with __" mon0{mon_labels = Just (Map.fromList [("__address__", "x")])}
    , refuses "a label that is not a label name" "label name \"bad-name\" is not a label name" mon0{mon_labels = Just (Map.fromList [("bad-name", "x")])}
    , refuses "a listen address that is not a host" "listen address \"0.0.0.0 \" is not a host" mon0{mon_agent_listen = Just "0.0.0.0 "}
    , testCase "refused: an exporter on the replica listener's port" $ do
        let seed = seedM{cp_replicas = Just (ReplicasSeed (Just 9100) Nothing [] Nothing Nothing Nothing)}
        assertBool (show (patroniProblems seed)) (any ("node_exporter is on port 9100, which the deployment already uses for the HAProxy boxes' replica listener" `Text.isInfixOf`) (patroniProblems seed))
    , testCase "the example accepted" $
        assertEqual "" [] (patroniProblems seedM)
    , testCase "the example accepted with mon_agent_hardened" $
        assertEqual "" [] (patroniProblems seed0{cp_monitoring = Just mon0{mon_agent_hardened = Just True}})
    ]
  where
    refuses name needle mon =
        testCase ("refused: " <> name) $ do
            let ps = patroniProblems seed0{cp_monitoring = Just mon}
            assertBool (show ps) (any (needle `Text.isInfixOf`) ps)

-------------------------------------------------------------------------------

propertyTests :: [TestTree]
propertyTests =
    [ testProperty "without monitoring, no directive carries any of its keys" $
        forAll genSeed $ \seed ->
            let ds = directives (planOf seed)
             in counterexample (show [encoded d | d <- ds, any (`ByteString.isInfixOf` encoded d) newKeys]) (all (\d -> not (any (`ByteString.isInfixOf` encoded d) newKeys)) ds)
    , testProperty "monitoring only adds: the plan without its fields is the plan without monitoring" $
        forAll genMonitored $ \(seed, mon) ->
            let with = seed{cp_monitoring = Just mon}
             in counterexample (show (patroniProblems with)) $
                    null (patroniProblems with) .&&. strip (planOf with) === planOf seed
    , testProperty "with monitoring, a generated deployment folds without conflict and lists every member, box and machine once" $
        forAll genMonitored $ \(seed, mon) ->
            let with = seed{cp_monitoring = Just mon}
                plan = planOf with
                groups = maybe [] (.cset_groups) plan.ppl_scrape_targets
                job j = [g | g <- groups, Map.lookup "job" g.sg_labels == Just j]
                machines = nub ([m.ms_ssh_host | m <- plan.ppl_cluster.cs_members] <> [h.pha_ssh_host | h <- plan.ppl_haproxies] <> [b.pbo_ssh_host | b <- plan.ppl_bouncers])
             in counterexample (show groups) $
                    null (Dag.dagConflicts (foldOf (patroniPlanOp program plan)))
                        && length (job "patroni") == length plan.ppl_cluster.cs_members
                        && length (job "haproxy") == length plan.ppl_haproxies
                        && length (job "node") == length machines
                        && null (Monitoring.validateTargets (scrapeTargetsOf (collectorSetup with)))
    , testProperty "the directives with monitoring round-trip through JSON" $
        forAll genMonitored $ \(seed, mon) ->
            let ds = directives (planOf seed{cp_monitoring = Just mon})
             in map (fmap encoded . Aeson.decodeStrict . encoded) ds === map (Just . encoded) ds
    ]

-------------------------------------------------------------------------------

{- | @mon_agent_hardened@ (feature 8b42712b): opt-in. Absent or @false@, every
directive is the bytes master's binary configured before the key existed
(a fixture); @true@, every machine's exporter unit gains exactly
'Monitoring.hardening''s lines and nothing else changes.
-}
hardenedTests :: [TestTree]
hardenedTests =
    [ testCase "absent: the monitored fixture declaration configures to the directive master's binary did before the key (bytes)" $ do
        loaded <- loadDeclaration "test/fixtures/control-plane-patroni-declaration-monitored.json"
        before <- LByteString.readFile "test/fixtures/control-plane-patroni-monitored-directive-before-hardening.json"
        case loaded of
            Right (PatroniDeclaration cp) -> do
                assertEqual "" (Just Nothing) ((.mon_agent_hardened) <$> cp.cp_monitoring)
                case genPatroni (Self.SelfPath "/usr/local/bin/salmon-control-plane") cp of
                    Left ps -> assertFailure (show ps)
                    Right plan -> assertEqual "" before (Aeson.encode (PatroniControlPlane plan))
            other -> assertFailure (show other)
    , testCase "false is absent: the same plan, so the same directives" $
        assertEqual "" (planOf seedM) (planOf seed0{cp_monitoring = Just mon0{mon_agent_hardened = Just False}})
    , testCase "absent: no directive carries ag_hardened, no unit a hardening line" $ do
        let plan = planOf seedM
        assertEqual "" [] [encoded d | d <- directives plan, "\"ag_hardened\"" `ByteString.isInfixOf` encoded d]
        assertEqual "" [] (concatMap (Systemd.render_hardening . Monitoring.agent_hardening . agentConfigOf) (agentsOf plan))
    , testCase "true: every machine's agent carries it, and its unit is the unhardened unit plus Monitoring.hardening's lines" $ do
        let plan = planOf hardenedSeed
            agents = agentsOf plan
        assertEqual "" [] (patroniProblems hardenedSeed)
        assertEqual "" (length (agentsOf (planOf seedM))) (length agents)
        assertEqual "" [AgentSpec "0.0.0.0" 9100 watchedUnits Nothing (Just True)] (nub agents)
        let unitOf = Systemd.render_config . Monitoring.systemdConfig . agentConfigOf
            plain = unitOf (AgentSpec "0.0.0.0" 9100 watchedUnits Nothing Nothing)
            sandboxed = unitOf (AgentSpec "0.0.0.0" 9100 watchedUnits Nothing (Just True))
            extra = Systemd.render_hardening Monitoring.hardening
        assertBool "" (not (null extra))
        assertEqual "the unhardened unit, once the hardening lines are taken out" (Text.lines plain) (filter (`notElem` extra) (Text.lines sandboxed))
        assertEqual "each hardening line once" (length (Text.lines plain) + length extra) (length (Text.lines sandboxed))
    , testCase "true: nothing but the agents changes in the plan" $
        assertEqual "" (strip (planOf seedM)) (strip (planOf hardenedSeed))
    , testCase "true: the machine calls' notes say it, the absent ones do not" $ do
        let hasNote s = any (any ("sandboxed by systemd" `Text.isInfixOf`) . (.notes)) (allExts (foldOf (patroniPlanOp program (planOf s))))
        assertBool "hardened" (hasNote hardenedSeed)
        assertBool "absent" (not (hasNote seedM))
    , testCase "true: the directives round-trip through JSON" $
        mapM_ (\d -> assertEqual "" (Just (encoded d)) (encoded <$> Aeson.decodeStrict (encoded d))) (directives (planOf hardenedSeed))
    , testCase "true with mon_security: every agent keeps its web configuration under the sandbox, the unit carries both" $ do
        let seed = seed0{cp_monitoring = Just mon0{mon_security = Just sec0, mon_agent_hardened = Just True}}
            agents = agentsOf (planOf seed)
        assertEqual "" [] (patroniProblems seed)
        assertEqual "" [AgentSpec "0.0.0.0" 9100 watchedUnits (Just sec0.msec_agent_web_config) (Just True)] (nub agents)
        let unit = Systemd.render_config (Monitoring.systemdConfig (agentConfigOf (AgentSpec "0.0.0.0" 9100 watchedUnits (Just sec0.msec_agent_web_config) (Just True))))
        assertBool "the flag" (("--web.config.file=" <> Text.pack sec0.msec_agent_web_config) `Text.isInfixOf` unit)
        assertBool "the sandbox" ("ProtectSystem=strict" `Text.isInfixOf` unit)
        assertEqual "nothing but the agents changes" (strip (planOf seedS)) (strip (planOf seed))
    , testCase "true with a web configuration under /tmp: refused (PrivateTmp would hide it); unhardened, accepted" $ do
        let sec = sec0{msec_agent_web_config = "/tmp/node-exporter-web.yml"}
            hard = seed0{cp_monitoring = Just mon0{mon_security = Just sec, mon_agent_hardened = Just True}}
            soft = seed0{cp_monitoring = Just mon0{mon_security = Just sec}}
        assertBool (show (patroniProblems hard)) (any ("PrivateTmp=yes hides from the exporter" `Text.isInfixOf`) (patroniProblems hard))
        assertEqual "" [] (patroniProblems soft)
    ]
  where
    hardenedSeed = seed0{cp_monitoring = Just mon0{mon_agent_hardened = Just True}}
    agentsOf :: PatroniPlan -> [AgentSpec]
    agentsOf plan = [a | Just a <- [pm.pm_setup.mset_agent | pm <- plan.ppl_members] <> [h.pha_setup.hset_agent | h <- plan.ppl_haproxies] <> [b.pbo_setup.bset_agent | b <- plan.ppl_bouncers]]

-- | A generated seed (a bouncer sometimes on a box's machine) and a monitoring block for it.
genMonitored :: Gen (PatroniControlPlaneSeed, MonitoringSeed)
genMonitored = do
    seed <- genSeed
    shareMachine <- elements [False, True]
    let seed' = case (shareMachine, seed.cp_haproxy_boxes, seed.cp_bouncers) of
            (True, h : _, b : bs) -> seed{cp_bouncers = b{pb_ssh_host = h.hb_ssh_host} : bs}
            _ -> seed
    agentPort <- elements [Nothing, Just 9200]
    haproxyPort <- elements [Nothing, Just 9201]
    listen <- elements [Nothing, Just "::", Just "0.0.0.0"]
    labels <- elements [Nothing, Just Map.empty, Just (Map.fromList [("env", "prod"), ("team", "db \"core\"")])]
    file <- elements ["/etc/prometheus/file_sd/db.json", "/etc/prometheus/targets/db.yml"]
    pgbouncer <- elements [Nothing, Just pgm0, Just pgm0{pgm_port = Just 9300}]
    hardened <- elements [Nothing, Just False, Just True]
    pure (seed', MonitoringSeed file listen agentPort haproxyPort labels pgbouncer Nothing Nothing hardened)

-------------------------------------------------------------------------------

collectorSetup :: PatroniControlPlaneSeed -> CollectorSetup
collectorSetup seed = case (planOf seed).ppl_scrape_targets of
    Just c -> c
    Nothing -> error "no collector"

collectorGroups :: PatroniControlPlaneSeed -> [ScrapeGroup]
collectorGroups = (.cset_groups) . collectorSetup

mentionsExporter :: Extension -> Bool
mentionsExporter e = any ("prometheus-node-exporter" `Text.isInfixOf`) (e.help : e.notes)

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

-------------------------------------------------------------------------------
-- PgBouncer's own metrics (mon_pgbouncer)

pgm0 :: PgBouncerMetricsSeed
pgm0 = PgBouncerMetricsSeed{pgm_stats_user = "pgbouncer_stats", pgm_password_file = "/etc/salmon/pg-bouncer-stats/password", pgm_port = Nothing}

seedP :: PatroniControlPlaneSeed
seedP = seed0{cp_monitoring = Just mon0{mon_pgbouncer = Just pgm0}}

-- | A bouncer's auth file users, as (name, password file): 'PgBouncer.AuthUser' has no 'Eq'.
authUsers :: PgBouncer.BouncerConfig -> [(Text, FilePath)]
authUsers c = [(u, p) | PgBouncer.AuthUserPasswordFile u p <- c.bouncer_users]

bouncerConfigs :: PatroniControlPlaneSeed -> [PgBouncer.BouncerConfig]
bouncerConfigs seed = [c | b <- (planOf seed).ppl_bouncers, Right c <- [bouncerConfigOf b.pbo_setup]]

pgbouncerTests :: [TestTree]
pgbouncerTests =
    [ testCase "monitoring without mon_pgbouncer: no bset_stats key, every bouncer's ini and auth file users as without monitoring" $ do
        mapM_ (\d -> assertBool (show (encoded d)) (not ("\"bset_stats\"" `ByteString.isInfixOf` encoded d))) (directives (planOf seedM))
        assertEqual "" (map PgBouncer.renderIni (bouncerConfigs seed0)) (map PgBouncer.renderIni (bouncerConfigs seedM))
        assertEqual "" (map authUsers (bouncerConfigs seed0)) (map authUsers (bouncerConfigs seedM))
        assertEqual "" [] [g | g <- collectorGroups seedM, Map.lookup "job" g.sg_labels == Just "pgbouncer"]
        assertEqual "" [] [e.help | b <- (planOf seedM).ppl_bouncers, e <- allExts (foldOf (bouncerTargetOp b.pbo_setup)), mentionsPgBouncerExporter e]
    , testCase "every bouncer carries the stats user and the exporter on node_exporter's address, 9127" $
        assertEqual "" [Just (BouncerStats "pgbouncer_stats" "/etc/salmon/pg-bouncer-stats/password" "0.0.0.0" 9127 Nothing)] (nub [b.pbo_setup.bset_stats | b <- (planOf seedP).ppl_bouncers])
    , testCase "the ini gains stats_users and ignore_startup_parameters, nothing else; the auth file gains the stats user, last" $
        mapM_
            ( \(with, without) -> do
                assertEqual
                    ""
                    (PgBouncer.renderIni without <> "stats_users = pgbouncer_stats\nignore_startup_parameters = extra_float_digits\n")
                    (PgBouncer.renderIni with)
                assertEqual "" (authUsers without <> [("pgbouncer_stats", "/etc/salmon/pg-bouncer-stats/password")]) (authUsers with)
            )
            (zip (bouncerConfigs seedP) (bouncerConfigs seed0))
    , testCase "the scrape targets: one pgbouncer group per bouncer, at the address the applications use" $ do
        assertEqual
            ""
            [ (Map.fromList [("job", "pgbouncer"), ("cp_deployment", "prod"), ("cp_cluster", "prod-db"), ("cp_bouncer", b), ("env", "prod")], [ScrapeTarget a 9127])
            | (b, a) <- [("bouncer-a", "bouncer-a.apps"), ("bouncer-b", "10.0.0.5")]
            ]
            [(g.sg_labels, g.sg_targets) | g <- collectorGroups seedP, Map.lookup "job" g.sg_labels == Just "pgbouncer"]
        assertEqual "the other groups are monitoring's without it" (collectorGroups seedM) [g | g <- collectorGroups seedP, Map.lookup "job" g.sg_labels /= Just "pgbouncer"]
        assertEqual "" [] (Monitoring.validateTargets (scrapeTargetsOf (collectorSetup seedP)))
    , testCase "the deployment's note counts the bouncers' exporters, only with mon_pgbouncer" $ do
        let notesOf seed = concat [e.notes | e <- allExts (foldOf (patroniPlanOp program (planOf seed)))]
        assertBool "" (any ("monitoring: 3 members' Patroni /metrics, 2 HAProxy boxes' exporters, 7 machines' node_exporters, 2 bouncers' PgBouncer exporters, listed in" `Text.isPrefixOf`) (notesOf seedP))
        assertBool "" (any ("monitoring: 3 members' Patroni /metrics, 2 HAProxy boxes' exporters, 7 machines' node_exporters, listed in" `Text.isPrefixOf`) (notesOf seedM))
    , testCase "on a bouncer: the exporter waits for PgBouncer, its unit carries no password, its passfile no digest" $
        mapM_
            ( \b -> do
                let dag = foldOf (bouncerTargetOp b.pbo_setup)
                    exts = allExts dag
                    unitRef = [r | r <- Dag.dagOrder dag, Just a <- [Dag.representativeOf dag r], any ("prometheus-pgbouncer-exporter.service" `Text.isInfixOf`) ((extension a).help : (extension a).notes)]
                    pgbouncerService = [r | r <- Dag.dagOrder dag, Just a <- [Dag.representativeOf dag r], any ("pgbouncer.service" `Text.isInfixOf`) ((extension a).help : (extension a).notes), not (mentionsPgBouncerExporter (extension a)), not ("node_exporter beside it" `Text.isInfixOf` (extension a).help)]
                assertEqual "" 0 (length (Dag.dagConflicts dag))
                assertBool (show unitRef) (not (null unitRef))
                assertBool (show pgbouncerService) (not (null pgbouncerService))
                -- the exporter's service node (not its unit file's) waits for PgBouncer's unit
                assertBool "the exporter waits for PgBouncer's service" (any (\u -> any (reaches dag u) pgbouncerService) unitRef)
                assertBool "PgBouncer does not wait for the exporter" (not (any (\p -> any (reaches dag p) unitRef) pgbouncerService))
                assertEqual "" [] [t | e <- exts, t <- e.help : e.notes, "content-hash" `Text.isInfixOf` t, "exporter.pgpass" `Text.isInfixOf` e.help]
                assertBool "" (any (\e -> any ("PgBouncer's own metrics: pgbouncer_exporter on 0.0.0.0:9127, logged in to the admin console as the stats user pgbouncer_stats" ==) e.notes) exts)
            )
            (planOf seedP).ppl_bouncers
    , testCase "the exporter's unit: env PGPASSFILE, the stats user, the bouncer's own port" $
        mapM_
            ( \b -> case b.pbo_setup.bset_stats of
                Nothing -> assertFailure "stats"
                Just st ->
                    assertEqual
                        ""
                        [ "ExecStart=/usr/bin/env PGPASSFILE=/etc/pgbouncer/exporter.pgpass /usr/bin/prometheus-pgbouncer-exporter --web.listen-address=0.0.0.0:9127 --pgBouncer.connectionString=postgres://pgbouncer_stats@127.0.0.1:"
                            <> Text.pack (show b.pbo_setup.bset_listen_port)
                            <> "/pgbouncer?sslmode=disable --pgBouncer.pid-file="
                        ]
                        [l | l <- Text.lines (Systemd.render_config (Exporter.systemdConfig (exporterConfigOf b.pbo_setup.bset_listen_port st))), "ExecStart=" `Text.isPrefixOf` l]
            )
            (planOf seedP).ppl_bouncers
    , testCase "with pb_pgbouncer_from_pgdg too: the exporter's note, then PGDG's, on the bouncer node; the exporter's package still a deb" $ do
        let seed = seedP{cp_bouncers = [b{pb_pgbouncer_from_pgdg = Just True} | b <- take 1 seedP.cp_bouncers] <> drop 1 seedP.cp_bouncers}
            b = head (planOf seed).ppl_bouncers
            dag = foldOf (bouncerTargetOp b.pbo_setup)
            top = [extension a | Just a <- [Dag.representativeOf dag (mkRef "patroni-control-plane-bouncer" (b.pbo_setup.bset_scope, b.pbo_setup.bset_name))]]
        assertEqual "" (Just True) b.pbo_setup.bset_pgbouncer_from_pgdg
        assertEqual "" 0 (length (Dag.dagConflicts dag))
        case top of
            [e] -> do
                assertEqual "two notes" 2 (length e.notes)
                assertBool (show e.notes) ("PgBouncer's own metrics" `Text.isPrefixOf` head e.notes)
                assertEqual "" "PgBouncer from PGDG's apt repository (apt.postgresql.org)" (e.notes !! 1)
            other -> assertFailure (show (map (.help) other))
        assertBool "the exporter's deb" (mkRef "debian-deb" ("prometheus-pgbouncer-exporter" :: Text) `elem` Dag.dagOrder dag)
        assertBool "PgBouncer from the repository" (mkRef "pgbouncer-from-repository" ("salmon-pgdg" :: Text, "1.24.0" :: Text) `elem` Dag.dagOrder dag)
    , testCase "the graph is built without reading the password file (it does not exist here)" $ do
        let seed = seed0{cp_monitoring = Just mon0{mon_pgbouncer = Just pgm0{pgm_password_file = "/nonexistent/salmon-test/stats"}}}
        assertEqual "" [] (patroniProblems seed)
        mapM_ (\b -> assertEqual "" 0 (length (Dag.dagConflicts (foldOf (bouncerTargetOp b.pbo_setup))))) (planOf seed).ppl_bouncers
        assertEqual "" 0 (length (Dag.dagConflicts (foldOf (patroniPlanOp program (planOf seed)))))
    , testCase "the bouncers' commanding-side nodes carry the exporter's note; only the bouncers' calls change" $ do
        let refsOf s = Set.fromList (Dag.dagOrder (foldOf (patroniPlanOp program (planOf s))))
            removed = Set.toList (refsOf seedM `Set.difference` refsOf seedP)
        assertEqual (show removed) 2 (length removed)
        assertBool "" (all (\b -> mkRef "control-plane-patroni-bouncer" ("prod" :: Text, b) `Set.member` refsOf seedP) ["bouncer-a", "bouncer-b" :: Text])
    , testCase "the directives round-trip through JSON" $
        mapM_ (\d -> assertEqual "" (Just (encoded d)) (encoded <$> Aeson.decodeStrict (encoded d))) (directives (planOf seedP))
    , testCase "the example accepted, and a port of its own" $ do
        assertEqual "" [] (patroniProblems seedP)
        let seed = seed0{cp_monitoring = Just mon0{mon_pgbouncer = Just pgm0{pgm_port = Just 9300}}}
        assertEqual "" [] (patroniProblems seed)
        assertEqual "" [Just 9300] (nub [(.bst_port) <$> b.pbo_setup.bset_stats | b <- (planOf seed).ppl_bouncers])
    , refusesP "a stats user that is an application's role" "is also an application's role" (\p -> p{pgm_stats_user = appRole})
    , refusesP "PgBouncer's own console user" "is PgBouncer's own console user" (\p -> p{pgm_stats_user = "pgbouncer"})
    , refusesP "a stats user that is not an identifier" "is not a plain lower-case identifier" (\p -> p{pgm_stats_user = "Stats"})
    , refusesP "a relative password file" "is not an absolute path" (\p -> p{pgm_password_file = "stats.pw"})
    , refusesP "the exporter on node_exporter's port" "PgBouncer's exporter and node_exporter are both on port 9100" (\p -> p{pgm_port = Just 9100})
    , refusesP "the exporter on HAProxy's exporter's port" "PgBouncer's exporter and HAProxy's exporter are both on port 8404" (\p -> p{pgm_port = Just 8404})
    , refusesP "the exporter on a bouncer's port" "PgBouncer's exporter is on port 6433, which the deployment already uses for the bouncer \"bouncer-b\"" (\p -> p{pgm_port = Just 6433})
    , refusesP "the exporter on Postgres' port" "which the deployment already uses for Postgres" (\p -> p{pgm_port = Just 5432})
    , testCase "the cp_bouncer label: reserved with mon_pgbouncer, accepted without" $ do
        let labels = Just (Map.fromList [("cp_bouncer", "x")])
        assertEqual "" [] (patroniProblems seed0{cp_monitoring = Just mon0{mon_labels = labels}})
        let ps = patroniProblems seed0{cp_monitoring = Just mon0{mon_labels = labels, mon_pgbouncer = Just pgm0}}
        assertBool (show ps) (any ("the label \"cp_bouncer\" is set by the deployment itself" `Text.isInfixOf`) ps)
    ]
  where
    appRole = case [u.bu_role | b <- (planOf seed0).ppl_bouncers, u <- b.pbo_setup.bset_users] of
        (r : _) -> r
        [] -> error "no application role"
    refusesP name needle f =
        testCase ("refused: " <> name) $ do
            let ps = patroniProblems seed0{cp_monitoring = Just mon0{mon_pgbouncer = Just (f pgm0)}}
            assertBool (show ps) (any (needle `Text.isInfixOf`) ps)

mentionsPgBouncerExporter :: Extension -> Bool
mentionsPgBouncerExporter e = any ("prometheus-pgbouncer-exporter" `Text.isInfixOf`) (e.help : e.notes)

-- mon_security

sec0 :: MonitoringSecurity
sec0 =
    MonitoringSecurity
        { msec_scrape_config_file = "/etc/prometheus/scrape/prod-db.yml"
        , msec_ca_file = "/etc/prometheus/tls/exporters-ca.pem"
        , msec_basic_auth = Just (ScrapeBasicAuth "prometheus" "/etc/prometheus/secrets/scrape-password")
        , msec_agent_web_config = "/etc/prometheus/node-exporter-web.yml"
        , msec_haproxy_crt = Just "/etc/haproxy/metrics.pem"
        , msec_haproxy_userlist = Just "/etc/haproxy/metrics-users.cfg"
        }

seedS, seedPS :: PatroniControlPlaneSeed
seedS = seed0{cp_monitoring = Just mon0{mon_security = Just sec0}}
-- with PgBouncer's own metrics too
seedPS = seed0{cp_monitoring = Just mon0{mon_pgbouncer = Just pgm0, mon_security = Just sec0}}

-- | The plan as it would be without 'mon_security'.
stripSecurity :: PatroniPlan -> PatroniPlan
stripSecurity plan =
    plan
        { ppl_scrape_targets = (\c -> c{cset_scrape_config = Nothing}) <$> plan.ppl_scrape_targets
        , ppl_members = [pm{pm_setup = pm.pm_setup{mset_agent = unweb <$> pm.pm_setup.mset_agent}} | pm <- plan.ppl_members]
        , ppl_haproxies = [h{pha_setup = h.pha_setup{hset_metrics_crt = Nothing, hset_metrics_userlist = Nothing, hset_agent = unweb <$> h.pha_setup.hset_agent}} | h <- plan.ppl_haproxies]
        , ppl_bouncers = [b{pbo_setup = b.pbo_setup{bset_agent = unweb <$> b.pbo_setup.bset_agent, bset_stats = unwebStats <$> b.pbo_setup.bset_stats}} | b <- plan.ppl_bouncers]
        }
  where
    unweb a = a{ag_web_config = Nothing}
    unwebStats st = st{bst_web_config = Nothing}

securityTests :: [TestTree]
securityTests =
    [ testCase "without it, a monitored deployment's directives carry none of its keys" $
        mapM_ (\d -> assertBool (show (encoded d)) (not (any (`ByteString.isInfixOf` encoded d) securityKeys))) (directives (planOf seedM))
    , testCase "it only adds: the plan without its fields is the monitored plan without it" $ do
        assertEqual "" [] (patroniProblems seedS)
        assertEqual "" (planOf seedM) (stripSecurity (planOf seedS))
    , testCase "the targets file is the same file with it: host names, ports and labels, no path, no credential" $
        assertEqual "" (Monitoring.renderTargets (scrapeTargetsOf (collectorSetup seedM)).scrape_groups) (Monitoring.renderTargets (scrapeTargetsOf (collectorSetup seedS)).scrape_groups)
    , testCase "every machine's node_exporter is started with the web configuration" $ do
        let plan = planOf seedS
            agents = nub ([pm.pm_setup.mset_agent | pm <- plan.ppl_members] <> [h.pha_setup.hset_agent | h <- plan.ppl_haproxies] <> [b.pbo_setup.bset_agent | b <- plan.ppl_bouncers])
        case agents of
            [Just a] -> do
                let cfg = agentConfigOf a
                assertEqual "" [] (Monitoring.validateAgent cfg)
                assertEqual
                    ""
                    ["ExecStart=/usr/bin/prometheus-node-exporter --web.listen-address=0.0.0.0:9100 --web.config.file=/etc/prometheus/node-exporter-web.yml --collector.systemd --collector.systemd.unit-include=(patroni[.]service|haproxy[.]service|pgbouncer[.]service)"]
                    [l | l <- Text.lines (Systemd.render_config (Monitoring.systemdConfig cfg)), "ExecStart=" `Text.isPrefixOf` l]
                assertBool "" (any ("web configuration (TLS, auth) from /etc/prometheus/node-exporter-web.yml" `Text.isInfixOf`) [agentNote a])
            _ -> assertFailure ("one agent: " <> show agents)
    , testCase "every machine's agent waits for its web configuration to be in place" $ do
        let plan = planOf seedS
            ops = [memberTargetOp pm.pm_setup | pm <- plan.ppl_members] <> [haproxyTargetOp h.pha_setup | h <- plan.ppl_haproxies] <> [bouncerTargetOp b.pbo_setup | b <- plan.ppl_bouncers]
        mapM_ (\o -> assertBool "" (mkRef "monitoring-agent-web-config" ("/etc/prometheus/node-exporter-web.yml" :: FilePath) `elem` Dag.dagOrder (foldOf o))) ops
    , testCase "every box: the exporter binds with TLS, asks for basic auth, and the unit loads the userlist first" $ do
        let plan = planOf seedS
        assertEqual "" 2 (length plan.ppl_haproxies)
        mapM_
            ( \h -> do
                let cfg = haproxyConfigOf h.pha_setup
                    rendered = Haproxy.renderConfig cfg
                assertEqual "" [] (Haproxy.validate cfg)
                assertBool (Text.unpack rendered) ("    bind *:8404 ssl crt /etc/haproxy/metrics.pem\n    http-request auth realm metrics unless { http_auth(salmon_metrics) }\n    http-request use-service prometheus-exporter if { path /metrics }\n" `Text.isInfixOf` rendered)
                assertEqual "" ["-W", "-db", "-f", "/etc/haproxy/metrics-users.cfg", "-f", "/etc/haproxy/haproxy.cfg"] (Haproxy.haproxyArgs cfg)
            )
            plan.ppl_haproxies
    , testCase "without it, a box's file and command line are what they were" $ do
        let plan = planOf seedM
        mapM_ (\h -> assertEqual "" ["-W", "-db", "-f", "/etc/haproxy/haproxy.cfg"] (Haproxy.haproxyArgs (haproxyConfigOf h.pha_setup))) plan.ppl_haproxies
        mapM_ (\h -> assertBool "" (not (any (`Text.isInfixOf` Haproxy.renderConfig (haproxyConfigOf h.pha_setup)) ["ssl", "http_auth"]))) plan.ppl_haproxies
    , testCase "the collector's scrape configuration: Patroni plain and without credentials, HAProxy and node over TLS with them" $ do
        case scrapeConfigOf (collectorSetup seedS) of
            Nothing -> assertFailure "no scrape configuration"
            Just sc -> do
                assertEqual "" "/etc/prometheus/scrape/prod-db.yml" sc.scrape_config_file
                assertEqual "" [] (Monitoring.validateScrapeConfig sc)
                assertEqual "" expectedScrapeConfig (Monitoring.renderScrapeConfig sc.scrape_jobs)
        assertEqual "" Nothing (scrapeConfigOf (collectorSetup seedM))
    , testCase "TLS without basic auth: no credentials anywhere, no userlist" $ do
        let seed = seed0{cp_monitoring = Just mon0{mon_security = Just sec0{msec_basic_auth = Nothing, msec_haproxy_userlist = Nothing}}}
            plan = planOf seed
        assertEqual "" [] (patroniProblems seed)
        mapM_ (\h -> assertEqual "" ["-W", "-db", "-f", "/etc/haproxy/haproxy.cfg"] (Haproxy.haproxyArgs (haproxyConfigOf h.pha_setup))) plan.ppl_haproxies
        case scrapeConfigOf (collectorSetup seed) of
            Just sc -> assertEqual "" [Nothing, Nothing, Nothing] (map (.sj_basic_auth) sc.scrape_jobs)
            Nothing -> assertFailure "no scrape configuration"
    , testCase "the deployment's notes name paths and the username, nothing else" $ do
        let dag = foldOf (patroniPlanOp program (planOf seedS))
            ns = concat [e.notes | e <- allExts dag]
        assertBool (show ns) (any ("scrape configuration in /etc/prometheus/scrape/prod-db.yml: node_exporter and HAProxy over TLS (CA /etc/prometheus/tls/exporters-ca.pem, basic auth as prometheus, password from /etc/prometheus/secrets/scrape-password), Patroni over plain HTTP" ==) ns)
        assertEqual "" 0 (length (Dag.dagConflicts dag))
    , testCase "run up writes the targets file and the scrape configuration, run down removes both and keeps the directories" $
        withSystemTempDirectory "cp-monitoring-sec" $ \dir -> do
            let targets = dir </> "file_sd" </> "prod-db.json"
                scrape = dir </> "scrape" </> "prod-db.yml"
                c0 = collectorSetup seedS
                c = c0{cset_file = targets, cset_scrape_config = (\x -> x{scs_file = scrape}) <$> c0.cset_scrape_config}
            ok <- UpDown.upTree silent (pure . runIdentity) (targetsFileOp c)
            assertBool "up" ok
            written <- Text.readFile scrape
            assertEqual "" (maybe "" (Monitoring.renderScrapeConfig . (.scrape_jobs)) (scrapeConfigOf c)) written
            assertBool "the scrape configuration reads the targets file" (Text.pack targets `Text.isInfixOf` written)
            wentDown <- UpDown.downTree silent (pure . runIdentity) (targetsFileOp c)
            assertBool "down" wentDown
            doesFileExist scrape >>= assertBool "the scrape configuration is gone" . not
            doesFileExist targets >>= assertBool "the targets file is gone" . not
            doesDirectoryExist (dir </> "scrape") >>= assertBool "the directory stays"
    , testCase "with mon_pgbouncer: it only adds, the bouncers' exporters are started with the web configuration and wait for it" $ do
        let plan = planOf seedPS
        assertEqual "" [] (patroniProblems seedPS)
        assertEqual "" (planOf seedP) (stripSecurity plan)
        assertEqual "" [Just "/etc/prometheus/node-exporter-web.yml"] (nub [st.bst_web_config | b <- plan.ppl_bouncers, Just st <- [b.pbo_setup.bset_stats]])
        mapM_
            ( \b -> case b.pbo_setup.bset_stats of
                Nothing -> assertFailure "stats"
                Just st -> do
                    let cfg = exporterConfigOf b.pbo_setup.bset_listen_port st
                        dag = foldOf (bouncerTargetOp b.pbo_setup)
                    assertEqual "" [] (Exporter.validateExporter cfg)
                    assertEqual
                        ""
                        [ "ExecStart=/usr/bin/env PGPASSFILE=/etc/pgbouncer/exporter.pgpass /usr/bin/prometheus-pgbouncer-exporter --web.listen-address=0.0.0.0:9127 --web.config.file=/etc/prometheus/node-exporter-web.yml --pgBouncer.connectionString=postgres://pgbouncer_stats@127.0.0.1:"
                            <> Text.pack (show b.pbo_setup.bset_listen_port)
                            <> "/pgbouncer?sslmode=disable --pgBouncer.pid-file="
                        ]
                        [l | l <- Text.lines (Systemd.render_config (Exporter.systemdConfig cfg)), "ExecStart=" `Text.isPrefixOf` l]
                    assertEqual "" 0 (length (Dag.dagConflicts dag))
                    -- one node for the file node_exporter and pgbouncer_exporter both read
                    assertEqual "" 1 (length [r | r <- Dag.dagOrder dag, r == mkRef "monitoring-agent-web-config" ("/etc/prometheus/node-exporter-web.yml" :: FilePath)])
                    assertBool "" (any (\e -> any ("PgBouncer's own metrics: pgbouncer_exporter on 0.0.0.0:9127, logged in to the admin console as the stats user pgbouncer_stats, web configuration (TLS, auth) from /etc/prometheus/node-exporter-web.yml" ==) e.notes) (allExts dag))
            )
            plan.ppl_bouncers
    , testCase "with mon_pgbouncer: a pgbouncer job over TLS with the credentials, the other jobs as without it" $ do
        case scrapeConfigOf (collectorSetup seedPS) of
            Nothing -> assertFailure "no scrape configuration"
            Just sc -> do
                assertEqual "" [] (Monitoring.validateScrapeConfig sc)
                assertEqual "" expectedScrapeConfigPgBouncer (Monitoring.renderScrapeConfig sc.scrape_jobs)
        let dag = foldOf (patroniPlanOp program (planOf seedPS))
            ns = concat [e.notes | e <- allExts dag]
        assertBool (show ns) (any ("scrape configuration in /etc/prometheus/scrape/prod-db.yml: node_exporter, HAProxy and pgbouncer_exporter over TLS (CA /etc/prometheus/tls/exporters-ca.pem, basic auth as prometheus, password from /etc/prometheus/secrets/scrape-password), Patroni over plain HTTP" ==) ns)
        assertEqual "" 0 (length (Dag.dagConflicts dag))
    , testCase "with mon_pgbouncer, without mon_security: no directive carries its keys" $
        mapM_ (\d -> assertBool (show (encoded d)) (not (any (`ByteString.isInfixOf` encoded d) securityKeys))) (directives (planOf seedP))
    , secRefuses "a scrape configuration Prometheus does not read" "does not end in .yml or .yaml" sec0{msec_scrape_config_file = "/etc/prometheus/scrape/prod.json"}
    , secRefuses "a relative CA file" "the collector's CA file \"ca.pem\" is not an absolute path" sec0{msec_ca_file = "ca.pem"}
    , secRefuses "a relative password file" "the collector's password file \"pw\" is not an absolute path" sec0{msec_basic_auth = Just (ScrapeBasicAuth "prometheus" "pw")}
    , secRefuses "a relative web configuration" "node_exporter's web configuration \"web.yml\" is not an absolute path" sec0{msec_agent_web_config = "web.yml"}
    , secRefuses "boxes without a certificate" "msec_haproxy_crt is needed" sec0{msec_haproxy_crt = Nothing}
    , secRefuses "basic auth without the boxes' userlist" "msec_haproxy_userlist is needed with msec_basic_auth" sec0{msec_haproxy_userlist = Nothing}
    , secRefuses "a userlist without basic auth" "msec_haproxy_userlist is set without msec_basic_auth" sec0{msec_basic_auth = Nothing}
    , secRefuses "an empty username" "has an empty username" sec0{msec_basic_auth = Just (ScrapeBasicAuth "" "/etc/prometheus/pw")}
    , secRefuses "a web configuration path with a space" "is not a path systemd passes through untouched" sec0{msec_agent_web_config = "/etc/prometheus/web config.yml"}
    , testCase "refused: the scrape configuration at the targets file's path" $ do
        let seed = seed0{cp_monitoring = Just mon0{mon_targets_file = "/etc/prometheus/x.yml", mon_security = Just sec0{msec_scrape_config_file = "/etc/prometheus/x.yml"}}}
        assertBool (show (patroniProblems seed)) (any ("the scrape configuration and the targets file are the same file" `Text.isInfixOf`) (patroniProblems seed))
    , testProperty "with it, a generated deployment validates, folds without conflict, and strips back to plain monitoring" $
        forAll genMonitored $ \(seed, mon) ->
            let plain = seed{cp_monitoring = Just mon}
                with = seed{cp_monitoring = Just mon{mon_security = Just sec0}}
                plan = planOf with
             in counterexample (show (patroniProblems with)) $
                    null (patroniProblems with)
                        .&&. null (Dag.dagConflicts (foldOf (patroniPlanOp program plan)))
                        .&&. stripSecurity plan === planOf plain
                        .&&. map (fmap encoded . Aeson.decodeStrict . encoded) (directives plan) === map (Just . encoded) (directives plan)
    ]
  where
    secRefuses name needle sec =
        testCase ("refused: " <> name) $ do
            let ps = patroniProblems seed0{cp_monitoring = Just mon0{mon_security = Just sec}}
            assertBool (show ps) (any (needle `Text.isInfixOf`) ps)

expectedScrapeConfig :: Text
expectedScrapeConfig =
    Text.unlines
        [ "# written by salmon (Salmon.Builtin.Nodes.Monitoring); edits are overwritten"
        , "scrape_configs:"
        , "  - job_name: \"prod-patroni\""
        , "    file_sd_configs:"
        , "      - files:"
        , "          - \"/etc/prometheus/file_sd/prod-db.json\""
        , "    relabel_configs:"
        , "      - source_labels: [\"job\"]"
        , "        regex: \"patroni\""
        , "        action: \"keep\""
        , "  - job_name: \"prod-haproxy\""
        , "    scheme: \"https\""
        , "    tls_config:"
        , "      ca_file: \"/etc/prometheus/tls/exporters-ca.pem\""
        , "    basic_auth:"
        , "      username: \"prometheus\""
        , "      password_file: \"/etc/prometheus/secrets/scrape-password\""
        , "    file_sd_configs:"
        , "      - files:"
        , "          - \"/etc/prometheus/file_sd/prod-db.json\""
        , "    relabel_configs:"
        , "      - source_labels: [\"job\"]"
        , "        regex: \"haproxy\""
        , "        action: \"keep\""
        , "  - job_name: \"prod-node\""
        , "    scheme: \"https\""
        , "    tls_config:"
        , "      ca_file: \"/etc/prometheus/tls/exporters-ca.pem\""
        , "    basic_auth:"
        , "      username: \"prometheus\""
        , "      password_file: \"/etc/prometheus/secrets/scrape-password\""
        , "    file_sd_configs:"
        , "      - files:"
        , "          - \"/etc/prometheus/file_sd/prod-db.json\""
        , "    relabel_configs:"
        , "      - source_labels: [\"job\"]"
        , "        regex: \"node\""
        , "        action: \"keep\""
        ]

-- | 'expectedScrapeConfig' with a pgbouncer job between HAProxy's and node_exporter's.
expectedScrapeConfigPgBouncer :: Text
expectedScrapeConfigPgBouncer =
    Text.unlines (before <> pgbouncerJob <> after)
  where
    ls = Text.lines expectedScrapeConfig
    (before, after) = break (== "  - job_name: \"prod-node\"") ls
    pgbouncerJob =
        [ "  - job_name: \"prod-pgbouncer\""
        , "    scheme: \"https\""
        , "    tls_config:"
        , "      ca_file: \"/etc/prometheus/tls/exporters-ca.pem\""
        , "    basic_auth:"
        , "      username: \"prometheus\""
        , "      password_file: \"/etc/prometheus/secrets/scrape-password\""
        , "    file_sd_configs:"
        , "      - files:"
        , "          - \"/etc/prometheus/file_sd/prod-db.json\""
        , "    relabel_configs:"
        , "      - source_labels: [\"job\"]"
        , "        regex: \"pgbouncer\""
        , "        action: \"keep\""
        ]
