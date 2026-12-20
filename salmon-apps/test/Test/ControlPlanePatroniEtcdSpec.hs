{- | Layer 0 coverage for the Patroni variant's etcd (@cp_etcd@,
"ControlPlane.Patroni.Etcd"): absent, nothing of it is in any directive or
graph (the byte fixtures of "Test.ControlPlanePatroniSpec" and
"Test.ControlPlanePatroniMonitoringSpec" still compare); present, the
members' configurations, Patroni pointed at the founders over TLS, the
chained calls, the targets' graphs and the refusals. Nothing here reaches a
machine.
-}
module Test.ControlPlanePatroniEtcdSpec (tests) where

import Control.Exception (SomeException, try)
import qualified Data.Aeson as Aeson
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Lazy as LByteString
import Data.List (isInfixOf, nub, sort)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import Test.QuickCheck (Gen, choose, counterexample, elements, forAll, (.&&.), (===))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)
import Test.Tasty.QuickCheck (testProperty)

import Salmon.Builtin.Extension (Extension, Op, dynamics, evalDeps, help, ignoreTrack, notes, ref)
import qualified Salmon.Builtin.Nodes.Etcd as Etcd
import qualified Salmon.Builtin.Nodes.Patroni as Patroni
import Salmon.Op.Actions (Act (..))
import qualified Salmon.Op.Dag as Dag
import Salmon.Op.Ref (Ref, mkRef)
import Salmon.Op.Track (run)
import Salmon.Reporter (silent)

import ControlPlane.Ops (program)
import ControlPlane.Patroni.Etcd
import ControlPlane.Patroni.Gen
import ControlPlane.Patroni.Ops (memberTargetOp, patroniPlanOp)
import ControlPlane.Patroni.Seed
import ControlPlane.Spec

import Test.ControlPlanePatroniSpec (genSeed, planOf, seed0)

tests :: TestTree
tests =
    testGroup
        "ControlPlane.Patroni etcd (cp_etcd)"
        [ testGroup "absent" absentTests
        , testGroup "present" presentTests
        , testGroup "refusals" refusalTests
        , testGroup "the builtin's patient wait" waitTests
        , testGroup "properties" propertyTests
        ]

-------------------------------------------------------------------------------
-- Fixture: three founders on their own machines (one with an address of its own).

tls :: String -> TlsSeed
tls who = TlsSeed ("/etc/etcd/pki/" <> who <> "-ca.crt") ("/etc/etcd/pki/" <> who <> ".crt") ("/etc/etcd/pki/" <> who <> ".key")

etcd0 :: EtcdSeed
etcd0 =
    EtcdSeed
        { etcd_members =
            [ EtcdMemberSeed "e1" "root" "10.0.3.1" Nothing Nothing
            , EtcdMemberSeed "e2" "root" "10.0.3.2" (Just "e2.dcs") Nothing
            , EtcdMemberSeed "e3" "root" "10.0.3.3" Nothing Nothing
            ]
        , etcd_client_port = Nothing
        , etcd_peer_port = Nothing
        , etcd_cluster_token = Nothing
        , etcd_data_dir = Nothing
        , etcd_config_file = Nothing
        , etcd_user = Nothing
        , etcd_peer_tls = tls "peer"
        , etcd_server_tls = tls "server"
        , etcd_patroni_tls = TlsSeed "/etc/patroni/etcd-ca.crt" "/etc/patroni/etcd.crt" "/etc/patroni/etcd.key"
        , etcd_ready_timeout_seconds = Nothing
        }

withEtcd :: EtcdSeed -> PatroniControlPlaneSeed
withEtcd e = seed0{cp_etcd = Just e, cp_patroni = seed0.cp_patroni{cluster_etcd_hosts = []}}

seedE :: PatroniControlPlaneSeed
seedE = withEtcd etcd0

-- | The fixture with a fourth member joining.
etcdJoin :: EtcdSeed
etcdJoin = etcd0{etcd_members = etcd0.etcd_members <> [EtcdMemberSeed "e4" "root" "10.0.3.4" Nothing (Just True)]}

newKeys :: [ByteString.ByteString]
newKeys = ["\"ppl_etcd\"", "\"cs_etcd_tls\"", "\"cp_etcd\"", "PatroniEtcdTarget"]

directives :: PatroniPlan -> [Spec]
directives plan =
    PatroniControlPlane plan
        : [PatroniMemberTarget pm.pm_setup | pm <- plan.ppl_members]
            <> [PatroniHaproxyTarget h.pha_setup | h <- plan.ppl_haproxies]
            <> [PatroniBouncerTarget b.pbo_setup | b <- plan.ppl_bouncers]

encoded :: Spec -> ByteString.ByteString
encoded = LByteString.toStrict . Aeson.encode

etcdsOf :: PatroniPlan -> [PlannedEtcd]
etcdsOf plan = maybe [] id plan.ppl_etcd

etcdRef :: Text -> Ref
etcdRef n = mkRef "control-plane-patroni-etcd" ("prod" :: Text, n)

memberRef :: Text -> Ref
memberRef m = mkRef "control-plane-patroni-member" ("prod" :: Text, m)

configText :: EtcdSetup -> Text
configText s = case [m | m <- s.eset_members, m.ems_name == s.eset_member] of
    [m] -> Etcd.renderConfigFor (etcdPhaseOf m) (etcdConfigOf s m)
    _ -> error "no such member"

patroniYml :: PatroniPlan -> Text
patroniYml plan = Patroni.renderPatroni (patroniConfigOf plan.ppl_cluster (firstOf plan.ppl_cluster.cs_members))

-------------------------------------------------------------------------------

absentTests :: [TestTree]
absentTests =
    [ testCase "no directive carries an etcd key" $
        mapM_ (\d -> assertBool (show (encoded d)) (not (any (`ByteString.isInfixOf` encoded d) newKeys))) (directives (planOf seed0))
    , testCase "Patroni is pointed at the declared hosts over plain HTTP, as before" $ do
        let plan = planOf seed0
        assertEqual "" ["10.0.0.9:2379"] plan.ppl_cluster.cs_etcd_hosts
        assertEqual "" Nothing plan.ppl_cluster.cs_etcd_tls
        assertBool "" (not ("https" `Text.isInfixOf` patroniYml plan))
    , testCase "no etcd node in the deployment, no key owned on a member" $ do
        let plan = planOf seed0
        assertEqual "" [] [e.help | e <- allExts (foldOf (patroniPlanOp program plan)), "etcd member" `Text.isInfixOf` e.help]
        assertEqual "" [] [e.help | pm <- plan.ppl_members, e <- allExts (foldOf (memberTargetOp pm.pm_setup)), "etcd.key" `Text.isInfixOf` e.help]
    ]

presentTests :: [TestTree]
presentTests =
    [ testCase "Patroni lists the founders' client addresses, over TLS with its own certificate" $ do
        let plan = planOf seedE
        assertEqual "" ["10.0.3.1:2379", "e2.dcs:2379", "10.0.3.3:2379"] plan.ppl_cluster.cs_etcd_hosts
        assertEqual "" (Just (TlsPaths "/etc/patroni/etcd-ca.crt" "/etc/patroni/etcd.crt" "/etc/patroni/etcd.key")) plan.ppl_cluster.cs_etcd_tls
        let y = Text.unpack (patroniYml plan)
        mapM_ (\s -> assertBool (s <> " in\n" <> y) (s `isInfixOf` y)) ["protocol: \"https\"", "cacert: \"/etc/patroni/etcd-ca.crt\"", "cert: \"/etc/patroni/etcd.crt\"", "key: \"/etc/patroni/etcd.key\"", "hosts: \"10.0.3.1:2379,e2.dcs:2379,10.0.3.3:2379\""]
    , testCase "a newcomer is not in Patroni's hosts: patroni.yml is the same with or without it" $
        assertEqual "" (patroniYml (planOf seedE)) (patroniYml (planOf (withEtcd etcdJoin)))
    , testCase "every member renders the same configuration but for its name, its addresses and its phase" $ do
        let plan = planOf (withEtcd etcdJoin)
            texts = [(e.pet_name, configText e.pet_setup) | e <- etcdsOf plan]
            generic n t = Text.unlines [l | l <- Text.lines t, not (any (`Text.isPrefixOf` l) ["name: ", "listen-", "advertise-", "initial-advertise-", "initial-cluster-state: "])] <> n <> n
        assertEqual "" 1 (length (nub [generic "" t | (_, t) <- texts]))
        let e1 = Text.unpack (snd (firstOf texts))
            e4 = Text.unpack (maybe "" id (lookup "e4" texts))
        mapM_
            (\s -> assertBool (s <> " in\n" <> e1) (s `isInfixOf` e1))
            [ "name: e1"
            , "initial-cluster-state: new"
            , "initial-cluster: e1=https://10.0.3.1:2380,e2=https://e2.dcs:2380,e3=https://10.0.3.3:2380,e4=https://10.0.3.4:2380"
            , "initial-cluster-token: prod-db"
            , "data-dir: /var/lib/etcd/salmon"
            , "listen-client-urls: https://10.0.3.1:2379"
            , "cert-file: /etc/etcd/pki/server.crt"
            , "cert-file: /etc/etcd/pki/peer.crt"
            ]
        assertBool e4 ("initial-cluster-state: existing" `isInfixOf` e4)
    , testCase "the calls: founders in declaration order, then the newcomer, each to its own machine" $ do
        let plan = planOf (withEtcd etcdJoin{etcd_members = reverse etcdJoin.etcd_members})
        assertEqual "" ["e3", "e2", "e1", "e4"] (map (.pet_name) (etcdsOf plan))
        assertEqual "" ["10.0.3.3", "10.0.3.2", "10.0.3.1", "10.0.3.4"] (map (.pet_ssh_host) (etcdsOf plan))
        assertEqual "" (map (.pet_name) (etcdsOf plan)) [e.pet_setup.eset_member | e <- etcdsOf plan]
    , testCase "the deployment: no conflict, each etcd call after the previous one, every member's call after every etcd call, nothing else waits" $ do
        let dag = foldOf (patroniPlanOp program (planOf (withEtcd etcdJoin)))
        assertEqual "" 0 (length (Dag.dagConflicts dag))
        assertBool "e2 after e1" (reaches dag (etcdRef "e2") (etcdRef "e1"))
        assertBool "e3 after e2" (reaches dag (etcdRef "e3") (etcdRef "e2"))
        assertBool "e4 after e3" (reaches dag (etcdRef "e4") (etcdRef "e3"))
        assertBool "e1 waits for nothing of the chain" (not (any (reaches dag (etcdRef "e1") . etcdRef) ["e2", "e3", "e4"]))
        mapM_ (\m -> mapM_ (\e -> assertBool (show (m, e)) (reaches dag (memberRef m) (etcdRef e))) ["e1", "e2", "e3", "e4"]) ["pg1", "pg2", "pg3"]
        mapM_ (\e -> mapM_ (\m -> assertBool (show (e, m)) (not (reaches dag (etcdRef e) (memberRef m)))) ["pg1", "pg2", "pg3"]) ["e1", "e2", "e3", "e4"]
        let boxes = [mkRef "control-plane-patroni-haproxy" ("prod" :: Text, h) | h <- ["haproxy-a", "haproxy-b" :: Text]]
        mapM_ (\b -> assertBool (show b) (not (any (reaches dag b . etcdRef) ["e1", "e4"]))) boxes
        assertBool "the deployment's note" (any ("4 etcd members deployed here" `Text.isPrefixOf`) (concat [e.notes | e <- allExts dag]))
    , testCase "an etcd target: the builtin's member, patient, with its data directory and key files owned by etcd before the unit" $ do
        let plan = planOf seedE
            e1 = firstOf (etcdsOf plan)
            dag = foldOf (run program (PatroniEtcdTarget e1.pet_setup))
            top = mkRef "etcd-member" ("https://10.0.3.1:2380" :: Text)
            owned p = mkRef "file-ownership" (p :: FilePath)
            unit = [r | r <- Dag.dagOrder dag, Just a <- [Dag.representativeOf dag r], (extension a).help == "installs a systemd-unit and up it"]
        assertEqual "" 0 (length (Dag.dagConflicts dag))
        case Dag.representativeOf dag top of
            Nothing -> assertFailure "no etcd-member node"
            Just a -> assertBool (show (extension a).notes) (any ("waits for this endpoint's health" `Text.isPrefixOf`) (extension a).notes)
        assertBool "a unit node" (not (null unit))
        mapM_
            (\p -> mapM_ (\u -> assertBool (p <> " before " <> show u) (reaches dag u (owned p))) unit)
            ["/var/lib/etcd/salmon", "/etc/etcd/pki/server.key", "/etc/etcd/pki/peer.key"]
        assertBool "the seed guard" (any ((== "refuses to seed a member into a cluster that already exists") . (.help)) (allExts dag))
    , testCase "a newcomer's target runs the join guard, not the seed guard" $ do
        let plan = planOf (withEtcd etcdJoin)
            e4 = last (etcdsOf plan)
            helps = map (.help) (allExts (foldOf (run program (PatroniEtcdTarget e4.pet_setup))))
        assertBool "" (any ("adds this member to the running cluster" `Text.isPrefixOf`) helps)
        assertBool "" (not (any ("refuses to seed" `Text.isPrefixOf`) helps))
    , testCase "a member target gives Patroni's etcd key to postgres before Patroni's unit" $ do
        let plan = planOf seedE
            pm = firstOf plan.ppl_members
            dag = foldOf (memberTargetOp pm.pm_setup)
            key = mkRef "file-ownership" ("/etc/patroni/etcd.key" :: FilePath)
            unit = [r | r <- Dag.dagOrder dag, Just a <- [Dag.representativeOf dag r], (extension a).help == "installs a systemd-unit and up it"]
        assertBool "a unit node" (not (null unit))
        mapM_ (\u -> assertBool (show u) (reaches dag u key)) unit
        assertEqual "" 0 (length (Dag.dagConflicts dag))
    , testCase "a directive naming a member the setup does not have refuses" $ do
        let e1 = firstOf (etcdsOf (planOf seedE))
            dag = foldOf (etcdTargetOp e1.pet_setup{eset_member = "nobody"})
        assertBool "" (any ("(refused)" `Text.isSuffixOf`) (map (.help) (allExts dag)))
    , testCase "the plan, an etcd directive and the seed round-trip through JSON" $ do
        let plan = planOf (withEtcd etcdJoin)
        assertEqual "" (Just plan) (Aeson.decode (Aeson.encode plan))
        mapM_ (\e -> assertEqual "" (Just e.pet_setup) (Aeson.decode (Aeson.encode e.pet_setup))) (etcdsOf plan)
        assertEqual "" (Just (withEtcd etcdJoin)) (Aeson.decode (Aeson.encode (withEtcd etcdJoin)))
    , testCase "an IPv6 address is bracketed in every URL and host" $ do
        let plan = planOf (withEtcd etcd0{etcd_members = [EtcdMemberSeed "e1" "root" "10.0.3.1" (Just "fd00::1") Nothing]})
        assertEqual "" ["[fd00::1]:2379"] plan.ppl_cluster.cs_etcd_hosts
        assertBool "" ("https://[fd00::1]:2380" `Text.isInfixOf` configText (firstOf (etcdsOf plan)).pet_setup)
    ]

-------------------------------------------------------------------------------

refusalTests :: [TestTree]
refusalTests =
    [ refused "cluster_etcd_hosts beside cp_etcd" "cluster_etcd_hosts must be empty" seedE{cp_patroni = seedE.cp_patroni{cluster_etcd_hosts = ["10.0.0.9:2379"]}}
    , refused "no member" "cp_etcd has no member" (withEtcd etcd0{etcd_members = []})
    , refused "two newcomers" "add etcd members one at a time" (withEtcd etcdJoin{etcd_members = etcdJoin.etcd_members <> [EtcdMemberSeed "e5" "root" "10.0.3.5" Nothing (Just True)]})
    , refused "a newcomer to a cluster of one founder" "joins a cluster of one founder" (withEtcd etcd0{etcd_members = [firstOf etcd0.etcd_members, EtcdMemberSeed "e4" "root" "10.0.3.4" Nothing (Just True)]})
    , refused "a newcomer and no founder" "no member founds the cluster" (withEtcd etcd0{etcd_members = [EtcdMemberSeed "e4" "root" "10.0.3.4" Nothing (Just True)]})
    , refused "two members named alike" "two etcd members named \"e1\"" (withEtcd etcd0{etcd_members = etcd0.etcd_members <> [EtcdMemberSeed "e1" "root" "10.0.3.9" Nothing Nothing]})
    , refused "two members at one address" "two etcd members at \"10.0.3.1\"" (withEtcd etcd0{etcd_members = etcd0.etcd_members <> [EtcdMemberSeed "e9" "root" "10.0.3.1" Nothing Nothing]})
    , refused "client and peer on one port" "etcd_client_port and etcd_peer_port are both 2380" (withEtcd etcd0{etcd_client_port = Just 2380})
    , refused "a port that is not one" "etcd_peer_port 0 is not a port" (withEtcd etcd0{etcd_peer_port = Just 0})
    , refused
        "an etcd port on a member's machine taken by Postgres"
        "client port 5432 is Postgres (member pg1)'s too"
        (withEtcd etcd0{etcd_client_port = Just 5432, etcd_members = [EtcdMemberSeed "e1" "root" "10.0.0.1" Nothing Nothing]})
    , refused
        "an etcd port on a bouncer's machine taken by PgBouncer"
        "peer port 6432 is the bouncer bouncer-a's too"
        (withEtcd etcd0{etcd_peer_port = Just 6432, etcd_members = [EtcdMemberSeed "e1" "root" "10.0.0.4" Nothing Nothing]})
    , refused
        "an etcd port on a bouncer's machine taken by pgbouncer_exporter"
        "client port 9127 is the bouncer bouncer-a's pgbouncer_exporter's too"
        ( (withEtcd etcd0{etcd_client_port = Just 9127, etcd_members = [EtcdMemberSeed "e1" "root" "10.0.0.4" Nothing Nothing]})
            { cp_monitoring =
                Just
                    MonitoringSeed
                        { mon_targets_file = "/etc/prometheus/file_sd/prod-db.json"
                        , mon_agent_listen = Nothing
                        , mon_agent_port = Nothing
                        , mon_haproxy_port = Nothing
                        , mon_labels = Nothing
                        , mon_pgbouncer = Just PgBouncerMetricsSeed{pgm_stats_user = "pgbouncer_stats", pgm_password_file = "/etc/salmon/pg-bouncer-stats/password", pgm_port = Nothing}
                        , mon_alerts = Nothing
                        , mon_security = Nothing
                        , mon_agent_hardened = Nothing
                        }
            }
        )
    , refused "a relative key file" "etcd_server_tls.tls_key_file \"server.key\" is not an absolute path" (withEtcd etcd0{etcd_server_tls = (tls "server"){tls_key_file = "server.key"}})
    , refused "Patroni's key shared with an etcd member's" "etcd_patroni_tls.tls_key_file is an etcd member's key file too" (withEtcd etcd0{etcd_patroni_tls = tls "peer"})
    , refused "the packaged data directory" "is etcd's packaged default directory" (withEtcd etcd0{etcd_data_dir = Just "/var/lib/etcd/"})
    , refused "a relative data directory" "etcd_data_dir \"etcd\" is not an absolute path" (withEtcd etcd0{etcd_data_dir = Just "etcd"})
    , refused "a token with a space" "etcd_cluster_token \"a b\"" (withEtcd etcd0{etcd_cluster_token = Just "a b"})
    , refused "a bad member name" "etcd member \"E 1\": the name" (withEtcd etcd0{etcd_members = [EtcdMemberSeed "E 1" "root" "10.0.3.1" Nothing Nothing]})
    , refused "a non-positive timeout" "etcd_ready_timeout_seconds 0 is not positive" (withEtcd etcd0{etcd_ready_timeout_seconds = Just 0})
    , testCase "co-location on free ports is accepted" $
        assertEqual "" [] (patroniProblems (withEtcd etcd0{etcd_members = [EtcdMemberSeed "e1" "root" "10.0.0.1" Nothing Nothing, EtcdMemberSeed "e2" "root" "10.0.0.2" Nothing Nothing, EtcdMemberSeed "e3" "root" "10.0.0.4" Nothing Nothing]}))
    , testCase "without cp_etcd, an empty cluster_etcd_hosts is still refused" $
        assertBool "" ("the cluster has no etcd host" `elem` patroniProblems seed0{cp_patroni = seed0.cp_patroni{cluster_etcd_hosts = []}})
    ]
  where
    refused name what seed =
        testCase name $
            let ps = patroniProblems seed
             in assertBool (show ps) (any (Text.pack what `Text.isInfixOf`) ps)

-------------------------------------------------------------------------------

waitTests :: [TestTree]
waitTests =
    [ testCase "alone: waits" $ assertBool "" (Etcd.shouldWait [] [])
    , testCase "nobody answers: does not wait (a founder whose quorum the next call brings)" $
        assertBool "" (not (Etcd.shouldWait [m2, m3] [(m2, Nothing), (m3, Nothing)]))
    , testCase "somebody answers: waits" $ assertBool "" (Etcd.shouldWait [m2, m3] [(m2, Nothing), (m3, Just [])])
    , testCase "nothing answering (no etcd on these addresses): a founder with others declared returns at once; a lone member times out" $ do
        -- 127.0.0.x:12379 has no etcd; without etcdctl the ask fails the same way (no answer)
        r1 <- try (Etcd.waitHealthyIfOthersAnswer (cfgOf [m1, m2, m3]))
        r2 <- try (Etcd.waitHealthyIfOthersAnswer (cfgOf [m1]))
        case r1 of
            Left (e :: SomeException) -> assertFailure (show e)
            Right () -> pure ()
        case r2 of
            Left (e :: SomeException) -> assertBool (show e) ("did not become healthy" `isInfixOf` show e)
            Right () -> assertFailure "a lone member nobody answers for was taken as healthy"
    , testCase "default options: the same graph as etcdMember (refs, helps, notes)" $ do
        let shape o = sort [(show r, e.help, e.notes) | (r, e) <- [(r, extension a) | let d = foldOf o, r <- Dag.dagOrder d, Just a <- [Dag.representativeOf d r]]]
        assertEqual
            ""
            (shape (Etcd.etcdMember silent ignoreTrack ignoreTrack ignoreTrack (cfgOf [m1, m2, m3])))
            (shape (Etcd.etcdMemberWith Etcd.defaultMemberOptions Etcd.Seed silent ignoreTrack ignoreTrack ignoreTrack (cfgOf [m1, m2, m3])))
    ]
  where
    m1 = Etcd.Member "a" "https://127.0.0.1:12380" "https://127.0.0.1:12379"
    m2 = Etcd.Member "b" "https://127.0.0.2:12380" "https://127.0.0.2:12379"
    m3 = Etcd.Member "c" "https://127.0.0.3:12380" "https://127.0.0.3:12379"
    cfgOf ms =
        Etcd.EtcdConfig
            { Etcd.etcd_self = m1
            , Etcd.etcd_cluster = ms
            , Etcd.etcd_cluster_token = "t"
            , Etcd.etcd_data_dir = "/nonexistent/etcd"
            , Etcd.etcd_config_file = "/nonexistent/etcd.yml"
            , Etcd.etcd_user = "etcd"
            , Etcd.etcd_client_tls = Etcd.TlsFiles "/x/ca" "/x/c" "/x/k"
            , Etcd.etcd_peer_tls = Etcd.TlsFiles "/x/ca" "/x/c" "/x/k"
            , Etcd.etcd_ready_timeout_seconds = 1
            }

-------------------------------------------------------------------------------

-- | A valid etcd for a generated seed: 1-5 founders on their own machines, and a newcomer when there are two or more.
genEtcd :: Gen EtcdSeed
genEtcd = do
    n <- choose (1, 5 :: Int)
    join <- if n >= 2 then elements [False, True] else pure False
    let founders = [EtcdMemberSeed (Text.pack ("e" <> show i)) "root" (Text.pack ("10.0.3." <> show i)) Nothing Nothing | i <- [1 .. n]]
        newcomer = [EtcdMemberSeed "e9" "root" "10.0.3.9" Nothing (Just True) | join]
    order <- elements [id, reverse]
    pure etcd0{etcd_members = order founders <> newcomer}

propertyTests :: [TestTree]
propertyTests =
    [ testProperty "with etcd, a generated deployment unfolds, folds without conflict, chains every etcd call and points Patroni at the founders" $
        forAll ((,) <$> genSeed <*> genEtcd) $ \(seed, e) ->
            let cp = seed{cp_etcd = Just e, cp_patroni = seed.cp_patroni{cluster_etcd_hosts = []}}
             in case genPatroni (selfOf seed) cp of
                    Left ps -> counterexample (show ps) False
                    Right plan ->
                        let dag = foldOf (patroniPlanOp program plan)
                            names = map (.pet_name) (etcdsOf plan)
                            founders = [m | m <- e.etcd_members, m.em_join /= Just True]
                         in counterexample "conflicts" (null (Dag.dagConflicts dag))
                                .&&. sort names === sort (map (.em_name) e.etcd_members)
                                .&&. plan.ppl_cluster.cs_etcd_hosts === [m.em_ssh_host <> ":2379" | m <- founders]
                                .&&. and [reaches dag (etcdRef b) (etcdRef a) | (a, b) <- zip names (drop 1 names)]
                                .&&. (if any ((== Just True) . (.em_join)) e.etcd_members then last names === "e9" else counterexample "" True)
    , testProperty "absent, no generated directive mentions etcd beyond the declared hosts" $
        forAll genSeed $ \seed ->
            let plan = planOf seed
             in counterexample (show plan.ppl_etcd) (plan.ppl_etcd === Nothing .&&. plan.ppl_cluster.cs_etcd_tls === Nothing)
    ]
  where
    selfOf _ = (planOf seed0).ppl_self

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

firstOf :: [a] -> a
firstOf (x : _) = x
firstOf [] = error "an empty fixture list"
