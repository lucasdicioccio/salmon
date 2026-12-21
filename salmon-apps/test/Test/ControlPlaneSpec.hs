{- | Layer 0 coverage for @salmon-control-plane@: the seed's fan-out
("ControlPlane.Gen") as data, and the directive's graphs ("ControlPlane.Ops")
folded. Nothing here reaches a machine: no ssh, no rsync, no gcloud, no nginx.
-}
module Test.ControlPlaneSpec (tests, seed0, genSeed, planOf) where

import qualified Data.Aeson as Aeson
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Lazy as LByteString
import Data.Either (isRight)
import Data.List (nub, sort)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import Test.QuickCheck (Gen, choose, (.&&.), counterexample, elements, forAll, shuffle, sublistOf, vectorOf, (===))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)
import Test.Tasty.QuickCheck (testProperty)

import Salmon.Builtin.Extension (Extension, Op, dynamics, evalDeps, help, notes, ref)
import qualified Salmon.Builtin.Nodes.Nginx as Nginx
import qualified Salmon.Builtin.Nodes.Self as Self
import Salmon.Op.Actions (Act (..))
import qualified Salmon.Op.Dag as Dag
import Salmon.Op.Ref (mkRef)

import ControlPlane (loadSeed)
import ControlPlane.Gen
import ControlPlane.Ops (lbTargetOp, planOp, program)
import ControlPlane.Seed
import ControlPlane.Spec
import qualified SreBox.AppInstance as App
import qualified SreBox.DnsFanout as Fanout
import qualified SreBox.PostgresPair as Pair
import qualified SreBox.PostgresPairPrereqs as Prereqs

tests :: TestTree
tests =
    testGroup
        "ControlPlane"
        [ testGroup "the fan-out" genTests
        , testGroup "refusals" refusalTests
        , testGroup "the graphs" graphTests
        , testGroup "properties" propertyTests
        , testGroup "hardware profiles and tiers" profileTests
        , testGroup "hardware profiles and tiers: properties" profileProperties
        ]

-------------------------------------------------------------------------------

genTests :: [TestTree]
genTests =
    [ testCase "the example unfolds" $
        assertEqual "" [] (problems seed0)
    , testCase "one role, one database and one passfile per application" $ do
        let apps = (derivedPrereqs seed0).prereq_applications
        assertEqual "" ["internal_tool", "reports"] (map Prereqs.app_role apps)
        assertEqual "" ["internal_tool", "reporting"] (map Prereqs.app_database apps)
        assertEqual "" ["/etc/salmon/pg-apps/internal_tool.pgpass", "/etc/salmon/pg-apps/reports.pgpass"] (map Prereqs.app_passfile apps)
        -- every bouncer, as the members see it
        assertEqual "" [["10.0.0.30", "10.0.0.4"], ["10.0.0.30", "10.0.0.4"]] (map Prereqs.app_clients apps)
        assertEqual "" ["scram-sha-256", "scram-sha-256"] (map Prereqs.app_hba_method apps)
    , testCase "every bouncer routes every application's database, beside what it routed" $
        assertEqual
            ""
            [ ["app", "internal_tool", "reporting"]
            , ["app", "internal_tool", "reporting"]
            ]
            [map Pair.routed_alias (Pair.routedDatabases b) | b <- (derivedPair seed0).pair_bouncers]
    , testCase "instances: named APP.LABEL, pinned or chosen by label hash" $ do
        let insts = map (.pi_instance) (planOf seed0).plan_instances
        assertEqual "" ["internal-tool.a0", "internal-tool.b0", "internal-tool.a1", "reports.x"] (map App.app_name insts)
        -- b0 pinned to bouncer-b; a0, a1 and x hashed (FNV-1a of APP.LABEL,
        -- NUL, bouncer). Taken in turn, as before 2026-12, a0 was on
        -- bouncer-a: this fixture is an existing declaration whose a0 moves.
        assertEqual "" ["bouncer-b", "bouncer-b", "bouncer-b", "bouncer-a"] (map App.app_bouncer insts)
    , testCase "an instance's connection string goes to its bouncer, as the apps see it" $ do
        let insts = map (.pi_instance) (planOf seed0).plan_instances
            conns = [either (error . show) (App.publicConnstring . (.app_cfg_connection)) (App.configOnPair (planOf seed0).plan_pair i) | i <- insts]
        assertEqual
            ""
            [ "postgresql://internal_tool@10.0.0.4:6433/internal_tool"
            , "postgresql://internal_tool@10.0.0.4:6433/internal_tool"
            , "postgresql://internal_tool@10.0.0.4:6433/internal_tool"
            , "postgresql://reports@bouncer-a.apps:6433/reporting"
            ]
            conns
        assertEqual "" ["/run/app-secrets/internal_tool.pgpass"] (nub [i.app_passfile | i <- take 3 insts])
    , testCase "every box runs one configuration: a vhost per application, upstreams sorted" $ do
        let lbs = (planOf seed0).plan_lbs
        assertEqual "" ["lb1", "lb2"] (map (.plb_label) lbs)
        assertEqual "" 1 (length (nub (map (.plb_setup) lbs)))
        assertEqual
            ""
            [ ("tool.example.com", [UpstreamSpec "10.0.1.10" 8080, UpstreamSpec "10.0.1.11" 8080, UpstreamSpec "10.1.1.12" 8080])
            , ("reports.example.com", [UpstreamSpec "10.0.1.20" 9000])
            ]
            [(v.vh_server_name, v.vh_upstreams) | v <- (lbSetup seed0).lbs_vhosts]
    , testCase "the vhost as nginx gets it" $
        assertEqual
            ""
            ( Text.unlines
                [ "upstream upstream_reports_example_com {"
                , "    server 10.0.1.20:9000;"
                , "}"
                , ""
                , "server {"
                , "    listen 80;"
                , "    server_name reports.example.com;"
                , ""
                , "    location / {"
                , "        proxy_pass http://upstream_reports_example_com;"
                , "        proxy_set_header Host $host;"
                , "        proxy_set_header X-Real-IP $remote_addr;"
                , "        proxy_set_header X-Forwarded-For $proxy_add_x_forwarded_for;"
                , "        proxy_set_header X-Forwarded-Proto $scheme;"
                , "    }"
                , "}"
                ]
            )
            (Nginx.renderVHost (last (toNginx (lbSetup seed0)).nginx_vhosts))
    , testCase "each application's name fans out to every box" $ do
        let fs = fanouts seed0
        assertEqual "" (Right ["-- salmon fan-out: tool.example.com.", "A tool.example.com. 203.0.113.1", "A tool.example.com. 203.0.113.2"]) (Fanout.zoneLines (take1 fs))
        case (planOf seed0).plan_dns of
            Nothing -> assertFailure "no DNS"
            Just d -> assertEqual "" ["tool.example.com.", "reports.example.com."] (map Fanout.fanoutName d.pd_fanouts)
    , testCase "no DNS zone, no DNS" $
        assertEqual "" Nothing (planOf seed0{cp_dns = Nothing}).plan_dns
    , testCase "the plan reads back as it was written" $
        assertEqual "" (Just (planOf seed0)) (Aeson.decode (Aeson.encode (planOf seed0)))
    , testCase "the seed reads back as it was written" $
        assertEqual "" (Just seed0) (Aeson.decode (Aeson.encode seed0))
    , testCase "a bouncer already routing the database under that name is left as it was" $ do
        let seed = seed0{cp_apps = [tool{app_database = Just "app"}]}
        assertEqual "" [] (problems seed)
        assertEqual "" (map Pair.routedDatabases seed.cp_pair.pair_bouncers) (map Pair.routedDatabases (derivedPair seed).pair_bouncers)
    ]

-------------------------------------------------------------------------------

refusalTests :: [TestTree]
refusalTests =
    [ refuses "applications in the prerequisites" "must be empty" $
        seed0{cp_prereqs = (cp_prereqs seed0){Prereqs.prereq_applications = (derivedPrereqs seed0).prereq_applications}}
    , refuses "two applications whose roles collide" "two applications with the role \"internal_tool\"" $
        seed0{cp_apps = tool : tool{app_name = "internal_tool", app_server_name = "t2.example.com", app_database = Just "other"} : []}
    , refuses "two applications on one database" "two applications own the database" $
        seed0{cp_apps = [tool, reports{app_database = Just "internal_tool"}]}
    , refuses "an application with no instance" "has no instance" $
        seed0{cp_apps = [tool{app_instances = []}]}
    , refuses "two instances with one label" "two instances labelled \"a0\"" $
        seed0{cp_apps = [tool{app_instances = take 1 tool.app_instances <> take 1 tool.app_instances}]}
    , refuses "a pin to a bouncer the pair does not have" "has no bouncer named \"nope\"" $
        seed0{cp_apps = [tool{app_instances = [(take1 tool.app_instances){inst_bouncer = Just "nope"}]}]}
    , refuses "an address for a bouncer the pair does not have" "which is not a bouncer of the pair" $
        seed0{cp_bouncer_addresses = BouncerAddress "ghost" Nothing Nothing : seed0.cp_bouncer_addresses}
    , refuses "a database already routed under that name to another" "routes \"app\" to \"app_v1\"" $
        seed0{cp_pair = (cp_pair seed0){Pair.pair_bouncers = [b{Pair.bouncer_dbname = "app_v1"} | b <- (cp_pair seed0).pair_bouncers]}, cp_apps = [tool{app_database = Just "app"}]}
    , refuses "applications and no bouncer" "has no bouncer for the applications" $
        seed0{cp_pair = (cp_pair seed0){Pair.pair_bouncers = []}, cp_bouncer_addresses = []}
    , refuses "a load-balancer box address that is not IPv4" "not an IPv4 address" $
        seed0{cp_lb = (cp_lb seed0){lb_boxes = [(take1 seed0.cp_lb.lb_boxes){box_address = "lb.example.com"}]}}
    , refuses "no load-balancer box for the applications" "no address for tool.example.com." $
        seed0{cp_lb = (cp_lb seed0){lb_boxes = []}}
    , refuses "a name outside the DNS zone" "reports.example.org" $
        seed0{cp_apps = [tool, reports{app_server_name = "reports.example.org"}]}
    , refuses "a bad hba method (the prerequisites' own refusal)" "is not md5 or scram-sha-256" $
        seed0{cp_hba_method = "trust"}
    , testCase "every refusal is reported, not the first" $ do
        let bad = seed0{cp_name = "a b", cp_hba_method = "trust", cp_apps = [tool{app_http_port = 0, app_name = "Tool"}]}
        assertBool (show (problems bad)) (length (problems bad) >= 4)
    , testCase "gen refuses exactly when there are problems" $ do
        assertBool "" (isRight (gen self0 seed0))
        assertEqual "" (Left (problems seed0{cp_hba_method = "trust"})) (gen self0 seed0{cp_hba_method = "trust"})
    ]
  where
    refuses :: String -> Text -> ControlPlaneSeed -> TestTree
    refuses name needle seed = testCase name $ do
        let ps = problems seed
        assertBool (show ps) (any (needle `Text.isInfixOf`) ps)
        case gen self0 seed of
            Left _ -> pure ()
            Right _ -> assertFailure "gen accepted it"

-------------------------------------------------------------------------------

graphTests :: [TestTree]
graphTests =
    [ testCase "the deployment: the pair, each instance, each box, each record set" $ do
        let order = Dag.dagOrder dag0
        mapM_
            (\r -> assertBool (show r) (r `elem` order))
            ( [ mkRef "control-plane" ("prod" :: Text)
              , mkRef "pg-pair-with-prereqs" ("app" :: Text)
              , mkRef "control-plane-lb" ("prod" :: Text, "lb1" :: Text)
              , mkRef "control-plane-lb" ("prod" :: Text, "lb2" :: Text)
              ]
                <> [mkRef "app-instance" n | n <- ["internal-tool.a0", "internal-tool.b0", "internal-tool.a1", "reports.x" :: Text]]
            )
    , testCase "no conflict in the deployment" $
        assertEqual "" 0 (length (Dag.dagConflicts dag0))
    , testCase "each instance's remote call waits for the pair" $ do
        let onPair = Dag.dependantsOf dag0 (mkRef "pg-pair-with-prereqs" ("app" :: Text))
            calls = [r | r <- onPair, r /= mkRef "control-plane" ("prod" :: Text)]
        assertEqual (show onPair) 4 (length calls)
    , testCase "each record set waits for every box" $ do
        let lbRefs = [mkRef "control-plane-lb" ("prod" :: Text, l) | l <- ["lb1", "lb2" :: Text]]
            dependants = map (Dag.dependantsOf dag0) lbRefs
            commonRecordSets = [r | r <- concat (take 1 dependants), all (r `elem`) dependants, r /= mkRef "control-plane" ("prod" :: Text)]
        assertEqual (show dependants) 2 (length commonRecordSets)
    , testCase "without a zone, nothing waits for the boxes but the deployment" $ do
        let dag = foldOf (planOp program (planOf seed0{cp_dns = Nothing}))
        assertEqual "" [mkRef "control-plane" ("prod" :: Text)] (Dag.dependantsOf dag (mkRef "control-plane-lb" ("prod" :: Text, "lb1" :: Text)))
    , testCase "a box: the vhost files before the watching restart of nginx" $ do
        let dag = foldOf (lbTargetOp (lbSetup seed0))
            restart = mkRef "systemd-restart-watching" ("system" :: Text, "nginx.service" :: Text)
            order = Dag.dagOrder dag
        assertBool (show order) (restart `elem` order)
        assertEqual "" ["/etc/nginx/conf.d/tool.example.com.conf", "/etc/nginx/conf.d/reports.example.com.conf"] (vhostPaths (lbSetup seed0))
        assertBool (show (Dag.dependenciesOf dag restart)) (not (null (Dag.dependenciesOf dag restart)))
    , testCase "nothing public names a passfile's contents (none is ever read)" $
        mapM_ (\e -> assertBool (show e.notes) (not (any ("s3cret" `Text.isInfixOf`) (e.help : e.notes)))) (allExts dag0)
    ]
  where
    dag0 = foldOf (planOp program (planOf seed0))

-------------------------------------------------------------------------------

propertyTests :: [TestTree]
propertyTests =
    [ testProperty "a generated seed unfolds" $
        forAll genSeed $ \seed -> counterexample (show (problems seed)) (null (problems seed))
    , testProperty "every instance resolves on the derived pair" $
        forAll genSeed $ \seed ->
            let plan = planOf seed
             in all (isRight . App.configOnPair plan.plan_pair . (.pi_instance)) plan.plan_instances
    , testProperty "a pin is kept; an unpinned instance's bouncer is its label's, whatever the order or the other instances" $
        forAll genSeed $ \seed ->
            forAll (traverse (\a -> (\is -> a{app_instances = is}) <$> shuffle a.app_instances) seed.cp_apps) $ \shuffled ->
                let names = map Pair.bouncer_name seed.cp_pair.pair_bouncers
                    byName s = sort [(i.app_name, i.app_bouncer) | i <- map (.pi_instance) (planOf s).plan_instances]
                    reordered = seed{cp_pair = (cp_pair seed){Pair.pair_bouncers = reverse seed.cp_pair.pair_bouncers}}
                    expected =
                        sort
                            [ (instanceNameOf app i, fromMaybe "" (maybe (labelHashBouncer names (instanceNameOf app i)) Just i.inst_bouncer))
                            | app <- seed.cp_apps
                            , i <- app.app_instances
                            ]
                 in byName seed === expected
                        .&&. byName seed{cp_apps = shuffled} === expected
                        .&&. byName reordered === expected
    , testProperty "removing an instance moves no other one" $
        forAll genSeed $ \seed ->
            let bouncerOfEach s = Map.fromList [(i.app_name, i.app_bouncer) | i <- map (.pi_instance) (planOf s).plan_instances]
                before = bouncerOfEach seed
                dropFirst = [a{app_instances = drop 1 a.app_instances} | a <- seed.cp_apps, length a.app_instances > 1]
                kept = [a | a <- seed.cp_apps, length a.app_instances <= 1] <> dropFirst
                after = bouncerOfEach seed{cp_apps = kept}
             in Map.isSubmapOf after before
    , testProperty "label hash: every bouncer is chosen, and the choice depends only on the set" $
        forAll (choose (1, 5 :: Int)) $ \n ->
            let bouncers = [Text.pack ("b" <> show i) | i <- [1 .. n]]
                labels = [Text.pack ("app.i" <> show k) | k <- [1 .. 400 :: Int]]
                chosen = map (labelHashBouncer bouncers) labels
             in all (`elem` map Just bouncers) chosen
                    .&&. chosen === map (labelHashBouncer (reverse bouncers)) labels
                    .&&. all (\b -> Just b `elem` chosen) bouncers
    , testProperty "every bouncer routes every database, and what it routed before" $
        forAll genSeed $ \seed ->
            let dbs = map databaseOf seed.cp_apps
                before = map Pair.routedDatabases seed.cp_pair.pair_bouncers
                after = map Pair.routedDatabases (derivedPair seed).pair_bouncers
             in and [all (`elem` map Pair.routed_alias a) dbs && all (`elem` a) b | (b, a) <- zip before after]
    , testProperty "one role per application, none shared" $
        forAll genSeed $ \seed ->
            let apps = (derivedPrereqs seed).prereq_applications
             in nub (map Prereqs.app_role apps) === map Prereqs.app_role apps
    , testProperty "a vhost's upstreams are exactly its instances, at its port, whatever their order" $
        forAll genSeed $ \seed ->
            forAll (traverse (\a -> (\is -> a{app_instances = is}) <$> shuffle a.app_instances) seed.cp_apps) $ \shuffled ->
                let vs = (lbSetup seed).lbs_vhosts
                 in lbSetup seed === lbSetup seed{cp_apps = shuffled}
                        .&&. and
                            [ sort (map (.up_host) v.vh_upstreams) == sort [fromMaybe i.inst_ssh_host i.inst_lb_host | i <- app.app_instances]
                                && all ((== app.app_http_port) . (.up_port)) v.vh_upstreams
                            | (app, v) <- zip seed.cp_apps vs
                            ]
    , testProperty "each fan-out publishes exactly the boxes' addresses" $
        forAll genSeed $ \seed ->
            let boxes = sort (nub (mapMaybe (Fanout.parseIPv4 . (.box_address)) seed.cp_lb.lb_boxes))
             in all (\f -> Fanout.fanoutAddresses f == boxes) (fanouts seed)
    , testProperty "the plan and the seed read back as written" $
        forAll genSeed $ \seed ->
            Aeson.decode (Aeson.encode seed) === Just seed
                .&&. Aeson.decode (Aeson.encode (planOf seed)) == Just (planOf seed)
    , testProperty "the deployment folds without conflict, one app-instance node per instance" $
        forAll genSeed $ \seed ->
            let plan = planOf seed
                dag = foldOf (planOp program plan)
                instanceRefs = [mkRef "app-instance" i.pi_instance.app_name | i <- plan.plan_instances]
             in counterexample (show (length (Dag.dagConflicts dag)) <> " conflicts") $
                    null (Dag.dagConflicts dag) && all (`Map.member` Dag.dagNodes dag) instanceRefs
    , testProperty "the members' passfiles are paths under the declared directory, one per role" $
        forAll genSeed $ \seed ->
            let apps = (derivedPrereqs seed).prereq_applications
             in all (\a -> a.app_passfile == seed.cp_member_passfile_dir <> "/" <> Text.unpack a.app_role <> ".pgpass") apps
    ]

-- | A valid seed: 1-3 bouncers, 1-3 applications of 1-4 instances, 1-3 boxes.
genSeed :: Gen ControlPlaneSeed
genSeed = do
    nBouncers <- choose (1, 3)
    let bouncers = [mkBouncer (Text.pack ("bouncer-" <> show i)) (Text.pack ("10.0.0." <> show (10 + i))) | i <- [1 .. nBouncers :: Int]]
    nApps <- choose (1, 3)
    apps <- traverse genApp [1 .. nApps :: Int]
    nBoxes <- choose (1, 3)
    let boxes = [LbBox (Text.pack ("lb" <> show i)) (Text.pack ("203.0.113." <> show i)) "admin" (Text.pack ("10.9.0." <> show i)) | i <- [1 .. nBoxes :: Int]]
    addresses <- sublistOf [BouncerAddress b.bouncer_name (Just ("172.16.0." <> Text.pack (show i))) Nothing | (i, b) <- zip [1 :: Int ..] bouncers]
    pure
        seed0
            { cp_pair = (cp_pair seed0){Pair.pair_bouncers = bouncers}
            , cp_bouncer_addresses = addresses
            , cp_apps = apps
            , cp_lb = (cp_lb seed0){lb_boxes = boxes}
            }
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
-- Fixture: one pair with two bouncers, two applications, two boxes, a zone.

self0 :: Self.SelfPath
self0 = Self.SelfPath "/usr/local/bin/salmon-control-plane"

planOf :: ControlPlaneSeed -> Plan
planOf seed = either (error . show) id (gen self0 seed)

seed0 :: ControlPlaneSeed
seed0 =
    ControlPlaneSeed
        { cp_name = "prod"
        , cp_pair =
            Pair.Pair
                { Pair.pair_name = "app"
                , Pair.pair_a = member "10.0.0.1"
                , Pair.pair_b = member "10.0.0.2"
                , Pair.pair_primary = Pair.A
                , Pair.pair_seed = Nothing
                , Pair.pair_bouncers = [mkBouncer "bouncer-a" "10.0.0.3", mkBouncer "bouncer-b" "10.0.0.4"]
                , Pair.pair_may_discard = Nothing
                , Pair.pair_reseed = Nothing
                , Pair.pair_conn_security = Nothing
                , Pair.pair_keep_lost_member_slot = Nothing
                , Pair.pair_server_settings = Nothing
                , Pair.pair_start_at_boot = Nothing
                , Pair.pair_repl_role = "replicator"
                , Pair.pair_repl_passfile = "/etc/postgresql/repl.pgpass"
                , Pair.pair_rewind_role = "rewinder"
                , Pair.pair_rewind_passfile = "/etc/postgresql/rewind.pgpass"
                , Pair.pair_ssh_known_hosts = Nothing
                , Pair.pair_catch_up_seconds = 60
                }
        , cp_prereqs = Prereqs.defaultPrereqs
        , cp_bouncer_addresses = [BouncerAddress "bouncer-a" (Just "10.0.0.30") (Just "bouncer-a.apps")]
        , cp_hba_method = "scram-sha-256"
        , cp_member_passfile_dir = "/etc/salmon/pg-apps"
        , cp_app_passfile_dir = "/run/app-secrets"
        , cp_apps = [tool, reports]
        , cp_lb = LbSeed [LbBox "lb1" "203.0.113.2" "admin" "10.0.2.1", LbBox "lb2" "203.0.113.1" "admin" "10.0.2.2"] 80 "/etc/nginx/conf.d"
        , cp_dns = Just (DnsSeed "my-project" "example-zone" "example.com." 300)
        , cp_terraform = Nothing
        , cp_profile = Nothing
        }
  where
    member host = Pair.Member "root" host "main" 5432 Nothing Nothing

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

mkBouncer :: Text -> Text -> Pair.Bouncer
mkBouncer name host =
    Pair.Bouncer
        { Pair.bouncer_name = name
        , Pair.bouncer_ssh_user = "root"
        , Pair.bouncer_ssh_host = host
        , Pair.bouncer_ssh_identity = Nothing
        , Pair.bouncer_console_user = "router"
        , Pair.bouncer_console_port = 6432
        , Pair.bouncer_console_passfile = "/etc/pgbouncer/console.pgpass"
        , Pair.bouncer_alias = "app"
        , Pair.bouncer_dbname = "app"
        , Pair.bouncer_more_databases = Nothing
        , Pair.bouncer_default_pool_size = Nothing
        , Pair.bouncer_max_client_conn = Nothing
        , Pair.bouncer_server_login_retry = Nothing
        , Pair.bouncer_routing_path = "/etc/pgbouncer/routing.ini"
        , Pair.bouncer_config_dir = "/etc/pgbouncer"
        , Pair.bouncer_listen_port = 6433
        }

-------------------------------------------------------------------------------

foldOf :: Op -> Dag.Dag Extension
foldOf = Dag.foldDag Dag.sameRepresentative . evalDeps

allExts :: Dag.Dag Extension -> [Extension]
allExts dag = map extension (Map.elems (Dag.dagNodes dag))

-- | The first of a fixture's non-empty lists.
take1 :: [a] -> a
take1 (x : _) = x
take1 [] = error "an empty fixture list"

-------------------------------------------------------------------------------
-- Hardware profiles and tiers (specs/pg-ha-control-plane.md, section 3)

profileTests :: [TestTree]
profileTests =
    [ -- the fixture is the directive from before profiles, and from before
      -- label-hash bouncers (feature a1b1c35f): the one difference is the
      -- unpinned instance the hash puts elsewhere than the turn did,
      -- internal-tool.a0, from bouncer-a to bouncer-b. That is what an
      -- existing declaration sees on upgrade: that instance's connection
      -- string changes and its unit restarts, once; nothing else moves.
      testCase "a declaration without a profile configures to the directive it did before profiles, but for the one instance label hashing moves (bytes)" $ do
        loaded <- loadSeed "test/fixtures/control-plane-declaration.json"
        before <- LByteString.readFile "test/fixtures/control-plane-directive-before-profiles.json"
        let (prefix, rest) = ByteString.breakSubstring "\"app_name\":\"internal-tool.a0\"" (LByteString.toStrict before)
            (start, end) = ByteString.breakSubstring wasOnA prefix
            wasOnA = "\"app_bouncer\":\"bouncer-a\",\"app_bouncer_host\":\"bouncer-a.apps\""
            nowOnB = "\"app_bouncer\":\"bouncer-b\",\"app_bouncer_host\":null"
            moved = LByteString.fromStrict (start <> nowOnB <> ByteString.drop (ByteString.length wasOnA) end <> rest)
        assertBool "the fixture has a0 on bouncer-a" (not (ByteString.null end))
        case loaded of
            Left err -> assertFailure err
            Right cp -> do
                assertEqual "" Nothing cp.cp_profile
                case gen (Self.SelfPath "/usr/local/bin/salmon-control-plane") cp of
                    Left ps -> assertFailure (show ps)
                    Right plan -> assertEqual "" moved (Aeson.encode (ControlPlane plan))
    , testCase "a dedicated profile sizes the pair's members and every bouncer" $ do
        let pair = derivedPair dedicated0
        assertEqual "" [] (problems dedicated0)
        assertEqual "" (Just (Map.fromList [("max_wal_senders", "16"), ("shared_buffers", "4GB")])) pair.pair_server_settings
        assertEqual "" [Just 1000, Just 1000] (map Pair.bouncer_max_client_conn pair.pair_bouncers)
        assertEqual "" [Just 50, Just 50] (map Pair.bouncer_default_pool_size pair.pair_bouncers)
        let s' = Pair.memberScript pair Pair.A
        assertBool s' ("ALTER SYSTEM SET shared_buffers = '\\''4GB'\\''" `Text.isInfixOf` Text.pack s')
        assertBool s' ("ALTER SYSTEM SET max_wal_senders = '\\''16'\\''" `Text.isInfixOf` Text.pack s')
        assertBool s' (not ("max_wal_senders = '\\''10'\\''" `Text.isInfixOf` Text.pack s'))
    , testCase "the profile's sizes show in the member's and the bouncers' notes" $ do
        let exts = allExts (foldOf (planOp program (planOf dedicated0)))
            ns = concatMap (.notes) exts
        assertBool (show ns) ("server settings: max_wal_senders = 16, shared_buffers = 4GB" `elem` ns)
        assertBool (show ns) ("pool: default_pool_size 50, max_client_conn 1000" `elem` ns)
    , testCase "what the pair declares wins over the profile" $ do
        let declared =
                dedicated0
                    { cp_pair =
                        (cp_pair dedicated0)
                            { Pair.pair_server_settings = Just (Map.fromList [("shared_buffers", "1GB")])
                            , Pair.pair_bouncers = [(mkBouncer "bouncer-a" "10.0.0.3"){Pair.bouncer_max_client_conn = Just 300}, mkBouncer "bouncer-b" "10.0.0.4"]
                            }
                    }
            pair = derivedPair declared
        assertEqual "" (Just (Map.fromList [("max_wal_senders", "16"), ("shared_buffers", "1GB")])) pair.pair_server_settings
        assertEqual "" [Just 300, Just 1000] (map Pair.bouncer_max_client_conn pair.pair_bouncers)
        assertEqual "" [Just 50, Just 50] (map Pair.bouncer_default_pool_size pair.pair_bouncers)
    , testCase "a shared profile with nothing to size gives the plan of no profile" $
        assertEqual "" (planOf seed0) (planOf seed0{cp_profile = Just (emptyProfile Shared)})
    , testCase "the two tiers, sized alike, give one plan: the tier is data, not another recipe" $
        assertEqual "" (planOf dedicated0) (planOf dedicated0{cp_profile = fmap (\p -> p{profile_tier = Shared}) dedicated0.cp_profile})
    , testCase "a tier reads and writes as a lower-case word" $ do
        assertEqual "" (Just [Shared, Dedicated]) (Aeson.decode "[\"shared\",\"dedicated\"]")
        assertEqual "" "\"dedicated\"" (Aeson.encode Dedicated)
        assertEqual "" (Just (emptyProfile Dedicated)) (Aeson.decode "{\"profile_tier\":\"dedicated\"}")
    , refuses "dedicated: two instances on one machine" "tier dedicated: internal-tool.a0, reports.x share the machine \"10.0.1.10\"" $
        onMachine "10.0.1.10" dedicated0
    , accepts "shared: two instances on one machine" $
        onMachine "10.0.1.10" dedicated0{cp_profile = fmap (\p -> p{profile_tier = Shared}) dedicated0.cp_profile}
    , refuses "dedicated: an instance on a bouncer's machine" "tier dedicated: reports.x runs on \"10.0.0.4\", a machine of the database's" $
        onMachine "10.0.0.4" dedicated0
    , refuses "dedicated: an instance on a member's machine" "tier dedicated: reports.x runs on \"10.0.0.2\", a machine of the database's" $
        onMachine "10.0.0.2" dedicated0
    , refuses "an application with another number of instances than the profile's" "application \"reports\": the profile runs 3 instances of each application, it declares 1" $
        withProfile (\p -> p{profile_app_instance_count = Just 3}) dedicated0
    , refuses "a size that is not positive" "the profile's profile_bouncer_default_pool_size 0 is not positive" $
        withProfile (\p -> p{profile_bouncer_default_pool_size = Just 0}) dedicated0
    , refuses "a pool larger than the clients the profile lets in" "bouncer bouncer-a: default_pool_size 50 is above max_client_conn 40" $
        withProfile (\p -> p{profile_bouncer_max_client_conn = Just 40}) dedicated0
    , refuses "a setting the pair owns" "the setting wal_level is the pair's own" $
        withProfile (\p -> p{profile_pg_settings = Just (Map.fromList [("wal_level", "minimal")])}) dedicated0
    ]
  where
    onMachine h cp = cp{cp_apps = [tool, reports{app_instances = [(take1 reports.app_instances){inst_ssh_host = h}]}]}
    refuses name expected cp = testCase ("refused: " <> name) $ assertBool (show (problems cp)) (expected `elem` problems cp)
    accepts name cp = testCase ("accepted: " <> name) $ assertEqual "" [] (problems cp)

profileProperties :: [TestTree]
profileProperties =
    [ testProperty "no profile, or one with nothing to size, derives the plan of no profile" $
        forAll genSeed $ \seed ->
            forAll (elements [minBound .. maxBound]) $ \tier ->
                forAll (elements [Nothing, Just Map.empty]) $ \settings ->
                    planOf seed{cp_profile = Just (emptyProfile tier){profile_pg_settings = settings}} === planOf seed
                        .&&. profiled Nothing seed.cp_pair === seed.cp_pair
    , testProperty "without a profile no directive carries pair_server_settings" $
        forAll genSeed $ \seed ->
            not ("pair_server_settings" `ByteString.isInfixOf` LByteString.toStrict (Aeson.encode (ControlPlane (planOf seed))))
    , testProperty "the pair's declared values win; the profile fills what it leaves unset" $
        forAll ((,,) <$> genSeed <*> genProfile <*> genDeclared) $ \(seed, profile, (declaredSettings, declaredSizes)) ->
            let bouncers = zipWith (\b (c, s') -> b{Pair.bouncer_max_client_conn = c, Pair.bouncer_default_pool_size = s'}) seed.cp_pair.pair_bouncers (cycle declaredSizes)
                pair0 = seed.cp_pair{Pair.pair_bouncers = bouncers, Pair.pair_server_settings = declaredSettings}
                pair = profiled (Just profile) pair0
             in and
                    [ b.bouncer_max_client_conn == orElse b0.bouncer_max_client_conn profile.profile_bouncer_max_client_conn
                        && b.bouncer_default_pool_size == orElse b0.bouncer_default_pool_size profile.profile_bouncer_default_pool_size
                    | (b0, b) <- zip pair0.pair_bouncers pair.pair_bouncers
                    ]
                    && Pair.serverSettings pair == Map.union (Pair.serverSettings pair0) (fromMaybe Map.empty profile.profile_pg_settings)
                    && pair{Pair.pair_bouncers = [], Pair.pair_server_settings = Nothing} == pair0{Pair.pair_bouncers = [], Pair.pair_server_settings = Nothing}
    , testProperty "a profile changes no node's ref, and the deployment still folds without conflict" $
        forAll ((,) <$> genSeed <*> genProfile) $ \(seed, profile) ->
            let sized = seed{cp_profile = Just profile{profile_app_instance_count = Nothing, profile_tier = Shared}}
                refsOf s' = Map.keys (Dag.dagNodes (foldOf (planOp program (planOf s'))))
                dag = foldOf (planOp program (planOf sized))
             in counterexample (show (problems sized)) $
                    null (problems sized) .&&. refsOf sized === refsOf seed .&&. null (Dag.dagConflicts dag)
    , testProperty "dedicated refuses exactly the machines that are shared; shared refuses none of it" $
        forAll genSeed $ \seed ->
            forAll (genCollisions seed) $ \collided ->
                let shared = collided{cp_profile = Just (emptyProfile Shared)}
                    dedicated = collided{cp_profile = Just (emptyProfile Dedicated)}
                    hosts = [i.inst_ssh_host | app <- collided.cp_apps, i <- app.app_instances]
                    sharedHosts = nub [h | h <- hosts, length (filter (== h) hosts) > 1]
                    tierRefusals = tierProblems dedicated
                 in counterexample (show (problems shared, tierRefusals)) $
                        null (problems shared)
                            .&&. null (tierProblems shared)
                            .&&. length tierRefusals === length sharedHosts
                            .&&. all (\h -> any (quotedT h `Text.isInfixOf`) tierRefusals) sharedHosts
                            .&&. all (`elem` problems dedicated) tierRefusals
    , testProperty "the profile's instance count accepts exactly the applications that run that many" $
        forAll ((,) <$> genSeed <*> choose (1, 4)) $ \(seed, n) ->
            let counted = seed{cp_profile = Just (emptyProfile Shared){profile_app_instance_count = Just n}}
                wrong = [app.app_name | app <- seed.cp_apps, length app.app_instances /= n]
             in length [p | p <- problems counted, "instances of each application, it declares" `Text.isInfixOf` p] === length wrong
    , testProperty "the seed reads back as written, its profile included" $
        forAll ((,) <$> genSeed <*> genProfile) $ \(seed, profile) ->
            let s' = seed{cp_profile = Just profile}
             in Aeson.decode (Aeson.encode s') === Just s'
                    .&&. Aeson.decode (Aeson.encode (planOf s'{cp_profile = Just profile{profile_app_instance_count = Nothing, profile_tier = Shared}})) == Just (planOf s'{cp_profile = Just profile{profile_app_instance_count = Nothing, profile_tier = Shared}})
    ]
  where
    orElse (Just x) _ = Just x
    orElse Nothing y = y
    quotedT h = "\"" <> h <> "\""

-- | A sized profile whose values the recipes accept.
genProfile :: Gen HardwareProfile
genProfile = do
    tier <- elements [minBound .. maxBound]
    settings <- elements [Nothing, Just Map.empty, Just (Map.fromList [("shared_buffers", "2GB")]), Just (Map.fromList [("shared_buffers", "8GB"), ("max_connections", "400"), ("max_wal_senders", "20")])]
    conns <- elements [Nothing, Just 500, Just 2000]
    pool <- elements [Nothing, Just 10, Just 100]
    pure (HardwareProfile tier settings conns pool Nothing)

-- | What the pair itself may declare: settings, and sizes per bouncer.
genDeclared :: Gen (Maybe (Map.Map Text Text), [(Maybe Int, Maybe Int)])
genDeclared = do
    settings <- elements [Nothing, Just Map.empty, Just (Map.fromList [("shared_buffers", "1GB")]), Just (Map.fromList [("work_mem", "64MB")])]
    sizes <- vectorOf 3 ((,) <$> elements [Nothing, Just 300] <*> elements [Nothing, Just 5])
    pure (settings, sizes)

-- | Some instances moved onto another instance's machine.
genCollisions :: ControlPlaneSeed -> Gen ControlPlaneSeed
genCollisions seed = do
    let hosts = [i.inst_ssh_host | app <- seed.cp_apps, i <- app.app_instances]
    apps <-
        traverse
            ( \app -> do
                insts <-
                    traverse
                        ( \i -> do
                            move <- elements [False, False, True]
                            h <- elements hosts
                            pure (if move then i{inst_ssh_host = h, inst_lb_host = Just i.inst_ssh_host} else i)
                        )
                        app.app_instances
                pure app{app_instances = insts}
            )
            seed.cp_apps
    pure seed{cp_apps = apps}

emptyProfile :: Tier -> HardwareProfile
emptyProfile tier = HardwareProfile tier Nothing Nothing Nothing Nothing

withProfile :: (HardwareProfile -> HardwareProfile) -> ControlPlaneSeed -> ControlPlaneSeed
withProfile f cp = cp{cp_profile = fmap f cp.cp_profile}

-- | The example, on its own machines, in the dedicated tier and sized.
dedicated0 :: ControlPlaneSeed
dedicated0 =
    seed0
        { cp_profile =
            Just
                HardwareProfile
                    { profile_tier = Dedicated
                    , profile_pg_settings = Just (Map.fromList [("shared_buffers", "4GB"), ("max_wal_senders", "16")])
                    , profile_bouncer_max_client_conn = Just 1000
                    , profile_bouncer_default_pool_size = Just 50
                    , profile_app_instance_count = Nothing
                    }
        }
