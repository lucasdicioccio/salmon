{- | Layer 0 coverage for @salmon-control-plane@: the seed's fan-out
("ControlPlane.Gen") as data, and the directive's graphs ("ControlPlane.Ops")
folded. Nothing here reaches a machine: no ssh, no rsync, no gcloud, no nginx.
-}
module Test.ControlPlaneSpec (tests, seed0, genSeed, planOf) where

import qualified Data.Aeson as Aeson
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
    , testCase "instances: named APP.LABEL, pinned or taken in turn over the bouncers" $ do
        let insts = map (.pi_instance) (planOf seed0).plan_instances
        assertEqual "" ["internal-tool.a0", "internal-tool.b0", "internal-tool.a1", "reports.x"] (map App.app_name insts)
        -- a0 and a1 unpinned: bouncer-a, bouncer-b in turn; b0 pinned to bouncer-b
        assertEqual "" ["bouncer-a", "bouncer-b", "bouncer-b", "bouncer-a"] (map App.app_bouncer insts)
    , testCase "an instance's connection string goes to its bouncer, as the apps see it" $ do
        let insts = map (.pi_instance) (planOf seed0).plan_instances
            conns = [either (error . show) (App.publicConnstring . (.app_cfg_connection)) (App.configOnPair (planOf seed0).plan_pair i) | i <- insts]
        assertEqual
            ""
            [ "postgresql://internal_tool@bouncer-a.apps:6433/internal_tool"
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
    , testProperty "a pin is kept; the others are spread evenly over the bouncers" $
        forAll ((,) <$> choose (1, 4) <*> vectorOf 12 (elements [Nothing, Nothing, Just "p"])) $ \(n :: Int, pins) ->
            let bouncers = [Text.pack ("b" <> show i) | i <- [1 .. n]]
                assigned = assignBouncers bouncers pins
                free = [b | (Nothing, Just b) <- zip pins assigned]
                counts = [length (filter (== b) free) | b <- bouncers]
             in and [a == Just p | (Just p, a) <- zip pins assigned]
                    && all (`elem` bouncers) free
                    && length assigned == length pins
                    && (maximum counts - minimum counts <= 1)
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
