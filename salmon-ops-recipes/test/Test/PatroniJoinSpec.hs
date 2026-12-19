{-# LANGUAGE OverloadedStrings #-}

{- | T7 of @specs\/pg-patroni.md@: add a member to a running cluster. Its etcd
runs the /join/ phase (@member add@ through a running member, then a start
with @initial-cluster-state: existing@), not a bootstrap; its Patroni builds
the replica from the pgBackRest archive, not by a base backup from the leader.

One scenario ('t7'), written against a 'Lab' (how a machine is reached, how
its etcd and its Patroni are started), and run on two labs:

* __Layer 2__ ('sandboxTests'): one rootless podman container (with
  @--init@, which reaps the postmasters Patroni detaches) standing for four
  machines @a@..@d@, each with an etcd member and a Patroni member on its own
  ports. @a@..@c@ are the running cluster (etcd seeded from the three,
  @a@ initialised by Patroni and backed up), @d@ is the newcomer. The
  pgBackRest repository is one directory every member reads, which is what the
  spec asks for (a shared mount).
* __Layer 3__ ('vmTests'): the three-VM harness ("Test.PatroniVms"). Three
  guests only, so the running cluster is two (guests 1 and 2, each an etcd and
  a Patroni member) and the newcomer is the third, not a fourth. The
  repository is copied from guest 1 to guest 3 after the backup, as in
  "Test.PatroniArchiveVmsSpec". Written; skipped loudly where the Patroni
  rootfses do not exist.

__What of salmon runs.__ etcd's configuration is 'Etcd.renderConfigFor' (TLS,
client certificates, the seed or the join phase) and its command line is
'Etcd.unitConfig''s; Patroni's is 'Patroni.renderPatroni' with
'patroniArchive'; pgBackRest's 'renderConf' and argument lists. The decisions
are the builtin's own, on what the cluster answered: 'Etcd.seedDecision'
(asserted to refuse the newcomer), 'Etcd.joinDecision' (adds it through a
running member, then answers 'Etcd.AlreadyListed'), 'Etcd.interpretMembers'
(the membership check), each @etcdctl@ argv is 'Etcd.etcdctl''s. What is the
test's own is the transport: @etcdctl@ is not on the host, so the argv is run
on the machine ('checkVia', 'askVia' mirror 'Etcd.checkMember' and the guards'
@askOther@) instead of the nodes' @up@\/@check@ being run from the test
process. 'Patroni.checkMember' is run as it is, from the test process,
against each member's REST API.

'tests' is Layer 0: the configurations laid down, the join as a sequence of
the builtin's decisions (properties), and the parser of @endpoint status@.
-}
module Test.PatroniJoinSpec (
    tests,
    sandboxTests,
    vmTests,
    joinSequence,
    JoinOutcome (..),
    parseClusterIds,
    etcdServeArgv,
) where

import Control.Concurrent (threadDelay)
import Control.Exception (bracket)
import Control.Monad (forM, forM_, unless, void)
import Data.Aeson (Value (..), decodeStrict)
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString.Char8 as C8
import Data.List (isInfixOf, nub)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (addUTCTime, getCurrentTime)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
import System.Process (CmdSpec (..), CreateProcess (..), readProcessWithExitCode)
import Test.QuickCheck (Gen, chooseInt, elements, forAll, vectorOf, (===), (==>))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)
import Test.Tasty.QuickCheck (testProperty)

import Salmon.Actions.UpDown (CheckResult (..))
import Salmon.Builtin.Nodes.Binary (Command (..))
import qualified Salmon.Builtin.Nodes.Etcd as Etcd
import qualified Salmon.Builtin.Nodes.Patroni as Patroni
import Salmon.Builtin.Nodes.PgBackRest
import qualified Salmon.Builtin.Nodes.Podman as Podman
import qualified Salmon.Builtin.Nodes.Systemd as Systemd

import Test.Harness
import Test.PatroniArchiveVmsSpec (archiveFor, memberFor, patroniRunArgv, pipeBetween, writeOn)
import Test.PatroniVms

-------------------------------------------------------------------------------
-- What is laid down, and the join as the builtin decides it (pure)

{- | The words etcd is started with: 'Etcd.unitConfig''s @ExecStart@, so a
member started by hand runs what its unit would.
-}
etcdServeArgv :: Etcd.EtcdConfig -> [String]
etcdServeArgv cfg = ["/usr/bin/etcd", "--config-file", cfg.etcd_config_file]

-- | 'Etcd.etcdctl''s argv for a call, to run wherever @etcdctl@ is.
etcdctlArgv :: Etcd.EtcdctlCall -> [String]
etcdctlArgv call = case cmdspec (prepare Etcd.etcdctl call) of
    RawCommand exe args -> exe : args
    ShellCommand s -> ["sh", "-c", s]

-- | @etcdctl endpoint status@, on the same flags 'Etcd.etcdctl' uses (the builtin has no such call).
endpointStatusArgv :: Etcd.TlsFiles -> Text -> [String]
endpointStatusArgv tls ep =
    [ "etcdctl"
    , "--endpoints=" <> Text.unpack ep
    , "--cacert=" <> tls.tls_ca
    , "--cert=" <> tls.tls_cert
    , "--key=" <> tls.tls_key
    , "--command-timeout=5s"
    , "endpoint"
    , "status"
    , "-w"
    , "json"
    ]

{- | The cluster id each endpoint reports in @etcdctl endpoint status -w json@
(@[{"Endpoint": .., "Status": {"header": {"cluster_id": N}}}]@). A member that
bootstrapped a cluster of its own reports another id.
-}
parseClusterIds :: C8.ByteString -> Maybe [Value]
parseClusterIds bs = do
    Array xs <- decodeStrict bs
    traverse clusterId (foldr (:) [] xs)
  where
    clusterId v = do
        Object o <- pure v
        Object st <- KeyMap.lookup "Status" o
        Object hd <- KeyMap.lookup "header" st
        KeyMap.lookup "cluster_id" hd

-- | What the join phase came to, as the builtin decides it from what the cluster answers.
data JoinOutcome = JoinOutcome
    { jo_seed_refused :: Bool
    -- ^ 'Etcd.seedDecision' refuses to bootstrap the newcomer
    , jo_added_via :: Maybe Text
    -- ^ the member @member add@ went through ('Etcd.joinDecision''s 'Etcd.AddVia')
    , jo_second_pass :: Maybe Etcd.JoinStep
    -- ^ 'Etcd.joinDecision' on what the cluster answers after the add
    , jo_check_new :: CheckResult
    -- ^ 'Etcd.interpretMembers' of the declaration with the newcomer, after the add
    , jo_check_old :: CheckResult
    -- ^ the same of the declaration without it
    }
    deriving (Eq, Show)

{- | The join against a model of the cluster: the members that answer list
every seed (and, after an add through any of them, the newcomer too: one
cluster, one member list). 'Nothing' when nobody answers.
-}
joinSequence :: [Etcd.Member] -> [Bool] -> Etcd.Member -> Maybe JoinOutcome
joinSequence seeds answering newcomer =
    case Etcd.joinDecision newcomer (answers listing) of
        Left _ -> Nothing
        Right step ->
            let via = case step of
                    Etcd.AddVia m -> Just m.member_name
                    Etcd.AlreadyListed -> Nothing
                listing' = listing <> [Etcd.Listed "" [newcomer.member_peer_url]]
             in Just
                    JoinOutcome
                        { jo_seed_refused = either (const True) (const False) (Etcd.seedDecision newcomer (answers listing))
                        , jo_added_via = via
                        , jo_second_pass = either (const Nothing) Just (Etcd.joinDecision newcomer (answers listing'))
                        , jo_check_new = Etcd.interpretMembers (seeds <> [newcomer]) listing'
                        , jo_check_old = Etcd.interpretMembers seeds listing'
                        }
  where
    listing = [Etcd.Listed m.member_name [m.member_peer_url] | m <- seeds]
    answers ls = [(m, if up then Just ls else Nothing) | (m, up) <- zip seeds answering]

-------------------------------------------------------------------------------
-- Layer 0

genSeeds :: Gen [Etcd.Member]
genSeeds = do
    n <- chooseInt (1, 5)
    pure [etcdMember (Text.pack ("e" <> show i)) ("10.0.0." <> Text.pack (show i)) | i <- [1 .. n]]

etcdMember :: Text -> Text -> Etcd.Member
etcdMember name host = Etcd.Member name ("https://" <> host <> ":2380") ("https://" <> host <> ":2379")

newcomerOf :: [Etcd.Member] -> Etcd.Member
newcomerOf seeds = etcdMember "newcomer" ("10.0.0." <> Text.pack (show (length seeds + 1)))

sampleTls :: Etcd.TlsFiles
sampleTls = Etcd.TlsFiles "/etc/t7/ca.crt" "/etc/t7/member.crt" "/etc/t7/member.key"

sampleConfig :: [Etcd.Member] -> Etcd.Member -> Etcd.EtcdConfig
sampleConfig cluster self =
    Etcd.EtcdConfig
        { Etcd.etcd_self = self
        , Etcd.etcd_cluster = cluster
        , Etcd.etcd_cluster_token = "salmon-t7"
        , Etcd.etcd_data_dir = "/var/lib/etcd-t7/" <> Text.unpack self.member_name
        , Etcd.etcd_config_file = "/etc/t7/" <> Text.unpack self.member_name <> ".yml"
        , Etcd.etcd_user = "etcd"
        , Etcd.etcd_client_tls = sampleTls
        , Etcd.etcd_peer_tls = sampleTls
        , Etcd.etcd_ready_timeout_seconds = 60
        }

tests :: TestTree
tests =
    testGroup
        "Patroni T7 join: a member added to a running cluster"
        [ testGroup
            "the join, as the builtin decides it"
            [ testProperty "with any member answering: the seed is refused, the add goes through the first answerer, a second pass adds nothing" $
                forAll genSeeds $ \seeds -> forAll (vectorOf (length seeds) (elements [False, True])) $ \up ->
                    or up
                        ==> ( let firstUp = head [m.member_name | (m, True) <- zip seeds up]
                               in fmap (\o -> (o.jo_seed_refused, o.jo_added_via, o.jo_second_pass)) (joinSequence seeds up (newcomerOf seeds))
                                    === Just (True, Just firstUp, Just Etcd.AlreadyListed)
                            )
            , testProperty "with nobody answering there is nothing to join" $
                forAll genSeeds $ \seeds ->
                    joinSequence seeds (map (const False) seeds) (newcomerOf seeds) === Nothing
            , testProperty "after the add, the declaration with the newcomer checks Success and the one without it does not" $
                forAll genSeeds $ \seeds ->
                    fmap (\o -> (o.jo_check_new, isFailure o.jo_check_old)) (joinSequence seeds (map (const True) seeds) (newcomerOf seeds))
                        === Just (Success, True)
            , testProperty "the old declaration's failure names the newcomer's peer URL, and only it" $
                forAll genSeeds $ \seeds ->
                    let nc = newcomerOf seeds
                     in fmap jo_check_old (joinSequence seeds (map (const True) seeds) nc)
                            === Just (Failure ("unexpected in the cluster: " <> nc.member_peer_url))
            ]
        , testGroup
            "what the newcomer's etcd is started on"
            [ testProperty "its config differs from a seed config of the same declaration only in initial-cluster-state" $
                forAll genSeeds $ \seeds ->
                    let nc = newcomerOf seeds
                        cfg = sampleConfig (seeds <> [nc]) nc
                        diff = [(s, j) | (s, j) <- zip (Text.lines (Etcd.renderConfigFor Etcd.Seed cfg)) (Text.lines (Etcd.renderConfigFor Etcd.Join cfg)), s /= j]
                     in diff === [("initial-cluster-state: new", "initial-cluster-state: existing")]
            , testProperty "its config lists every member, the running ones and itself" $
                forAll genSeeds $ \seeds ->
                    let nc = newcomerOf seeds
                        yml = Etcd.renderConfigFor Etcd.Join (sampleConfig (seeds <> [nc]) nc)
                     in all (\m -> (m.member_name <> "=" <> m.member_peer_url) `Text.isInfixOf` yml) (nc : seeds)
            , testProperty "the config names the TLS files by path, nothing else of them" $
                forAll genSeeds $ \seeds ->
                    let nc = newcomerOf seeds
                        yml = Etcd.renderConfigFor Etcd.Join (sampleConfig (seeds <> [nc]) nc)
                     in all (`Text.isInfixOf` yml) ["key-file: /etc/t7/member.key", "trusted-ca-file: /etc/t7/ca.crt"]
                            && not ("BEGIN" `Text.isInfixOf` yml)
            , testCase "a member started by hand runs its unit's ExecStart" $ do
                let cfg = sampleConfig [newcomerOf []] (newcomerOf [])
                    unit = Systemd.render_config (Etcd.unitConfig cfg)
                assertBool (Text.unpack unit) (("ExecStart=" <> Text.pack (unwords (etcdServeArgv cfg))) `Text.isInfixOf` unit)
            , testCase "etcdctl is called the way the builtin calls it" $ do
                let nc = newcomerOf []
                assertEqual
                    ""
                    ["etcdctl", "--endpoints=https://10.0.0.1:2379", "--cacert=/etc/t7/ca.crt", "--cert=/etc/t7/member.crt", "--key=/etc/t7/member.key", "--command-timeout=5s", "member", "add", "newcomer", "--peer-urls=https://10.0.0.1:2380"]
                    (etcdctlArgv (Etcd.MemberAdd sampleTls "https://10.0.0.1:2379" nc))
                assertEqual
                    "endpoint status shares MemberList's flags"
                    (take 6 (etcdctlArgv (Etcd.MemberList sampleTls "https://e:2379")))
                    (take 6 (endpointStatusArgv sampleTls "https://e:2379"))
            , testCase "FINDING, pinned: declaring the newcomer rewrites every running member's config (initial-cluster)" $ do
                -- etcd ignores initial-cluster once bootstrapped, but the file changes, and
                -- 'Etcd.etcdMember' watches it: redeclaring a running member with the newcomer
                -- restarts its etcd. Left as is (see resources/module-notes.md, T7).
                let seeds = [etcdMember "e1" "10.0.0.1", etcdMember "e2" "10.0.0.2", etcdMember "e3" "10.0.0.3"]
                    nc = newcomerOf seeds
                    before = Etcd.renderConfig (sampleConfig seeds (head seeds))
                    after = Etcd.renderConfig (sampleConfig (seeds <> [nc]) (head seeds))
                assertBool "the running member's file changes" (before /= after)
                assertEqual
                    "and only its initial-cluster line"
                    1
                    (length [() | (x, y) <- zip (Text.lines before) (Text.lines after), x /= y])
            ]
        , testGroup
            "the newcomer's Patroni"
            [ testProperty "it reaches the DCS only through its own etcd member, and restores into the directory it starts" $
                forAll (chooseInt (13, 18)) $ \v ->
                    let c = sandboxPatroni (Text.pack (show v)) (sandboxMachines !! 3)
                     in (c.pat_etcd_hosts, pbr_pg_path (sandboxArchive (Text.pack (show v)) (sandboxMachines !! 3)))
                            === (["127.0.0.1:" <> Text.pack (show (etcdClientPort 4))], Patroni.pgDataDir c)
            , testCase "every member's patroni.yml asks pgBackRest first and names no role" $
                forM_ sandboxMachines $ \m -> do
                    let yml = Text.unpack (Patroni.renderPatroni (sandboxPatroni "17" m))
                    assertBool yml ("  create_replica_methods:\n    - \"pgbackrest\"\n    - \"basebackup\"\n" `isInfixOf` yml)
                    assertBool yml (not (any (`isInfixOf` yml) ["primary", "leader", "master", "not-a-secret"]))
            , testCase "the members' ports are distinct" $ do
                let ports = concat [[etcdClientPort i, etcdPeerPort i, 5431 + i, 8007 + i] | i <- [1 .. 4]]
                assertEqual "" (length ports) (length (nub ports))
            ]
        , testGroup
            "endpoint status"
            [ testCase "the cluster ids are read, one per endpoint" $
                assertEqual
                    ""
                    (Just [Number 14841639068965178418, Number 14841639068965178418])
                    ( parseClusterIds
                        "[{\"Endpoint\":\"https://127.0.0.1:2379\",\"Status\":{\"header\":{\"cluster_id\":14841639068965178418,\"member_id\":1,\"revision\":5,\"raft_term\":2},\"version\":\"3.5.16\"}},{\"Endpoint\":\"https://127.0.0.1:2479\",\"Status\":{\"header\":{\"cluster_id\":14841639068965178418,\"member_id\":2}}}]"
                    )
            , testCase "anything else is Nothing" $ do
                assertEqual "" Nothing (parseClusterIds "{}")
                assertEqual "" Nothing (parseClusterIds "[{\"Endpoint\":\"x\"}]")
            ]
        ]

isFailure :: CheckResult -> Bool
isFailure (Failure _) = True
isFailure _ = False

-------------------------------------------------------------------------------
-- The scenario, on any lab

-- | One machine: an etcd member and a Patroni member, both named after it.
data Machine = Machine
    { mc_name :: Text
    , mc_etcd :: Etcd.Member
    , mc_patroni :: Patroni.PatroniConfig
    , mc_archive :: PgBackRestConfig
    , mc_rest :: Text
    -- ^ its REST API, host:port, as the test process reaches it
    }

data Lab = Lab
    { lab_existing :: [Machine]
    -- ^ the running cluster; the first is initialised by Patroni and backed up
    , lab_newcomer :: Machine
    , lab_etcd :: [Etcd.Member] -> Etcd.Member -> Etcd.EtcdConfig
    -- ^ a member's etcd configuration, given the declared cluster
    , lab_run :: Text -> [String] -> IO (ExitCode, String, String)
    -- ^ an argv, as root, on the named machine
    , lab_write :: Text -> FilePath -> String -> IO ()
    , lab_start_etcd :: Text -> Etcd.EtcdConfig -> IO ()
    -- ^ starts 'etcdServeArgv' in the background (its data directory is created first)
    , lab_start_patroni :: Machine -> IO ()
    , lab_patroni_log :: Text -> IO String
    , lab_share_repo :: Text -> Text -> IO ()
    -- ^ what a shared mount would show the second machine of the first's repository now
    , lab_logs :: IO String
    }

-- | A script, as root, on a machine; a non-zero exit fails the test.
shOn :: Lab -> Text -> String -> IO String
shOn lab n script = do
    (code, out, err) <- lab.lab_run n ["bash", "-c", script]
    unless (code == ExitSuccess) $ do
        logs <- lab.lab_logs
        assertFailure (Text.unpack n <> ": " <> script <> " failed:\n" <> out <> "\n" <> err <> "\n" <> logs)
    pure out

psqlOn :: Lab -> Machine -> String -> IO (Maybe String)
psqlOn lab m q = do
    let port = Text.unpack (Text.takeWhileEnd (/= ':') m.mc_patroni.pat_pg_connect_address)
    (code, out, _) <- lab.lab_run m.mc_name ["runuser", "-u", "postgres", "--", "timeout", "10", "psql", "-X", "-p", port, "-tAc", q]
    pure (if code == ExitSuccess then Just (takeWhile (/= '\n') out) else Nothing)

awaitQuery :: Lab -> Machine -> String -> String -> IO ()
awaitQuery lab m q expected = do
    deadline <- addUTCTime 180 <$> getCurrentTime
    let go lastSeen = do
            got <- psqlOn lab m q
            now <- getCurrentTime
            case got of
                Just v | v == expected -> pure ()
                _
                    | now > deadline -> do
                        logs <- lab.lab_logs
                        assertFailure (Text.unpack m.mc_name <> ": " <> q <> " never answered " <> expected <> "; last: " <> show lastSeen <> "\n" <> logs)
                    | otherwise -> threadDelay 1000000 >> go got
    go Nothing

-- | An @etcdctl@ argv run on a machine; 'Nothing' unless it exits 0.
etcdctlOn :: Lab -> Text -> [String] -> IO (Maybe String)
etcdctlOn lab n argv = do
    (code, out, _) <- lab.lab_run n argv
    pure (if code == ExitSuccess then Just out else Nothing)

-- | The guards' @askOther@: one member's member list, asked from a machine.
askVia :: Lab -> Text -> Etcd.EtcdConfig -> Etcd.Member -> IO (Etcd.Member, Maybe [Etcd.Listed])
askVia lab n cfg m = do
    out <- etcdctlOn lab n (etcdctlArgv (Etcd.MemberList cfg.etcd_client_tls m.member_client_url))
    pure (m, out >>= either (const Nothing) Just . Etcd.parseMemberList . C8.pack)

-- | 'Etcd.checkMember', with @etcdctl@ run on the member's machine.
checkVia :: Lab -> Text -> Etcd.EtcdConfig -> IO CheckResult
checkVia lab n cfg = do
    h <- etcdctlOn lab n (etcdctlArgv (Etcd.EndpointHealth cfg.etcd_client_tls cfg.etcd_self.member_client_url))
    case h of
        Nothing -> pure (Failure "endpoint is not healthy")
        Just _ -> do
            (_, l) <- askVia lab n cfg cfg.etcd_self
            pure (maybe (Failure "member list not answered") (Etcd.interpretMembers cfg.etcd_cluster) l)

awaitEtcd :: Lab -> Text -> Etcd.EtcdConfig -> IO ()
awaitEtcd lab n cfg = do
    deadline <- addUTCTime 120 <$> getCurrentTime
    let go = do
            v <- checkVia lab n cfg
            now <- getCurrentTime
            case v of
                Success -> pure ()
                _
                    | now > deadline -> do
                        logs <- lab.lab_logs
                        assertFailure ("etcd member " <> Text.unpack n <> " never checked Success: " <> show v <> "\n" <> logs)
                    | otherwise -> threadDelay 1000000 >> go
    go

-- | 'Patroni.checkMember' from the test process, polled to 'Success' (a replica restores and replays first).
awaitPatroni :: Lab -> Machine -> IO ()
awaitPatroni lab m = do
    deadline <- addUTCTime 300 <$> getCurrentTime
    let go = do
            v <- Patroni.checkMember m.mc_patroni{Patroni.pat_rest_connect_address = m.mc_rest}
            now <- getCurrentTime
            case v of
                Success -> pure ()
                _
                    | now > deadline -> do
                        logs <- lab.lab_logs
                        assertFailure ("Patroni member " <> Text.unpack m.mc_name <> " never became healthy: " <> show v <> "\n" <> logs)
                    | otherwise -> threadDelay 2000000 >> go
    go

{- | A member's files: directories, @patroni.yml@, the credentials fragment,
the @postgresql.conf@ Patroni renames ('Patroni.pgConfSeed'), the archive's
configuration and repository.
-}
layPatroni :: Lab -> Machine -> IO ()
layPatroni lab m = do
    let c = m.mc_patroni
        a = m.mc_archive
        repo = case a.pbr_repo of
            PosixRepo p -> p
            _ -> error "a posix repository"
    void . shOn lab m.mc_name . unwords $
        [ "mkdir -p"
        , c.pat_config_dir
        , Patroni.pgConfigDir c
        , takeDir a.pbr_config_file
        , repo
        , a.pbr_log_path
        , "&& touch " <> Patroni.pgConfigDir c <> "/postgresql.conf"
        , "&& chown -R postgres:postgres"
        , c.pat_config_dir
        , Patroni.pgConfigDir c
        , repo
        , a.pbr_log_path
        ]
    lab.lab_write m.mc_name (Patroni.patroniFile c) (Text.unpack (Patroni.renderPatroni c))
    lab.lab_write m.mc_name c.pat_secrets_file secretsFragment
    lab.lab_write m.mc_name a.pbr_config_file (Text.unpack (renderConf a))
    void (shOn lab m.mc_name ("chown postgres:postgres " <> Patroni.patroniFile c <> " " <> c.pat_secrets_file <> " && chmod 0600 " <> c.pat_secrets_file))
  where
    takeDir = reverse . drop 1 . dropWhile (/= '/') . reverse

-- | What a member's processes are right now: etcd's pid, Patroni's pid, the postmaster's start time.
processes :: Lab -> Etcd.EtcdConfig -> Machine -> IO (Text, String, String, Maybe String)
processes lab cfg m = do
    etcdPid <- shOn lab m.mc_name ("pgrep -o -f '[e]tcd --config-file " <> cfg.etcd_config_file <> "$' || true")
    patroniPid <- shOn lab m.mc_name ("pgrep -o -f '[/]usr/bin/patroni " <> m.mc_patroni.pat_config_dir <> "$' || true")
    started <- psqlOn lab m "SELECT pg_postmaster_start_time()::text"
    pure (m.mc_name, etcdPid, patroniPid, started)

{- | T7 on a lab: seed etcd from the running machines, initialise Patroni on
the first and back it up, bring up the others; then add the newcomer, etcd
by the join phase and Patroni from the archive, and assert what the join and
the archive did and that nothing else moved.
-}
t7 :: Lab -> IO ()
t7 lab = do
    let existing = lab.lab_existing
        newcomer = lab.lab_newcomer
        first = head existing
        seeds = mc_etcd <$> existing
        seedCfg :: Machine -> Etcd.EtcdConfig
        seedCfg m = lab.lab_etcd seeds m.mc_etcd
        newCfg = lab.lab_etcd (seeds <> [newcomer.mc_etcd]) newcomer.mc_etcd

    -- the seed phase, from the running machines' declaration
    forM_ existing $ \m -> do
        let cfg = seedCfg m
        answers <- mapM (askVia lab m.mc_name cfg) (filter (/= m.mc_etcd) seeds)
        assertBool ("the seed guard refused " <> Text.unpack m.mc_name) (either (const False) (const True) (Etcd.seedDecision m.mc_etcd answers))
        lab.lab_write m.mc_name cfg.etcd_config_file (Text.unpack (Etcd.renderConfigFor Etcd.Seed cfg))
        lab.lab_start_etcd m.mc_name cfg
    forM_ existing $ \m -> awaitEtcd lab m.mc_name (seedCfg m)

    -- Patroni on the running machines: the first initialised and backed up, the others after it
    mapM_ (layPatroni lab) existing
    lab.lab_start_patroni first
    awaitPatroni lab first
    awaitQuery lab first "SHOW archive_mode" "on"
    let asPostgres args = ["runuser", "-u", "postgres", "--"] <> fmap Text.unpack (Text.pack first.mc_archive.pbr_binary : args)
        pgbackrest args = do
            (code, out, err) <- lab.lab_run first.mc_name (asPostgres args)
            unless (code == ExitSuccess) $ assertFailure (show args <> " failed:\n" <> out <> "\n" <> err)
    pgbackrest (stanzaCreateArgs first.mc_archive)
    pgbackrest (backupArgs first.mc_archive Full)
    _ <- psqlOn lab first "CREATE TABLE canary (v text); INSERT INTO canary VALUES ('archived')"
    forM_ (drop 1 existing) $ \m -> lab.lab_start_patroni m >> awaitPatroni lab m
    awaitQuery lab first "SELECT count(*) FROM pg_stat_replication WHERE state = 'streaming'" (show (length existing - 1))
    _ <- psqlOn lab first "INSERT INTO canary VALUES ('later')"
    systemId <- psqlOn lab first "SELECT system_identifier::text FROM pg_control_system()"
    before <- mapM (\m -> processes lab (seedCfg m) m) existing

    -- the newcomer's etcd: the join phase
    bootstrappedBefore <- lab.lab_run newcomer.mc_name ["test", "-d", newCfg.etcd_data_dir </> "member"]
    assertBool "the newcomer's data directory holds no member yet" (fst3 bootstrappedBefore /= ExitSuccess)
    answers <- mapM (askVia lab newcomer.mc_name newCfg) seeds
    assertBool ("every running member answers: " <> show answers) (all ((/= Nothing) . snd) answers)
    assertBool
        "the seed guard refuses to bootstrap the newcomer into a cluster that does not list it"
        (either (const True) (const False) (Etcd.seedDecision newcomer.mc_etcd answers))
    step <- either (assertFailure . show) pure (Etcd.joinDecision newcomer.mc_etcd answers)
    via <- case step of
        Etcd.AddVia m -> pure m
        Etcd.AlreadyListed -> assertFailure "the newcomer was listed before any member add"
    assertEqual "the add goes through the first running member" (head seeds) via
    added <- etcdctlOn lab newcomer.mc_name (etcdctlArgv (Etcd.MemberAdd newCfg.etcd_client_tls via.member_client_url newcomer.mc_etcd))
    assertBool "etcdctl member add failed" (added /= Nothing)
    answers' <- mapM (askVia lab newcomer.mc_name newCfg) seeds
    assertEqual "a second pass of the join guard adds nothing" (Right Etcd.AlreadyListed) (Etcd.joinDecision newcomer.mc_etcd answers')
    let joinYml = Etcd.renderConfigFor Etcd.Join newCfg
    assertBool (Text.unpack joinYml) ("initial-cluster-state: existing\n" `Text.isInfixOf` joinYml)
    lab.lab_write newcomer.mc_name newCfg.etcd_config_file (Text.unpack joinYml)
    lab.lab_start_etcd newcomer.mc_name newCfg
    awaitEtcd lab newcomer.mc_name newCfg
    bootstrappedAfter <- lab.lab_run newcomer.mc_name ["test", "-d", newCfg.etcd_data_dir </> "member"]
    assertEqual "the newcomer's data directory now holds a member: a rerun's guard is satisfied" ExitSuccess (fst3 bootstrappedAfter)

    -- the join, not a bootstrap: one cluster id across every member, every member named in the list
    ids <- forM (newcomer : existing) $ \m -> do
        let cfg = if m.mc_name == newcomer.mc_name then newCfg else seedCfg m
        out <- etcdctlOn lab newcomer.mc_name (endpointStatusArgv newCfg.etcd_client_tls m.mc_etcd.member_client_url)
        pure (m.mc_name, out >>= parseClusterIds . C8.pack)
    hPutStrLn stderr ("NOTE: cluster ids " <> show ids)
    assertEqual ("one cluster: " <> show ids) 1 (length (nub (snd <$> ids)))
    assertBool ("every endpoint answered: " <> show ids) (all ((/= Nothing) . snd) ids)
    (_, listed) <- askVia lab first.mc_name (seedCfg first) first.mc_etcd
    let named = maybe [] (fmap Etcd.listed_name) listed
    assertEqual "every member is named in the list, the newcomer started" (length existing + 1) (length (filter (not . Text.null) named))
    assertEqual "the running members' check, declared with the newcomer" Success =<< checkVia lab first.mc_name (lab.lab_etcd (seeds <> [newcomer.mc_etcd]) first.mc_etcd)
    oldVerdict <- checkVia lab first.mc_name (seedCfg first)
    assertEqual
        "the running members' old declaration (without the newcomer) now fails, naming it"
        (Failure ("unexpected in the cluster: " <> newcomer.mc_etcd.member_peer_url))
        oldVerdict

    -- the newcomer's Patroni: nothing but its configuration, and its own etcd member
    lab.lab_share_repo first.mc_name newcomer.mc_name
    layPatroni lab newcomer
    lab.lab_start_patroni newcomer
    awaitPatroni lab newcomer
    logD <- lab.lab_patroni_log newcomer.mc_name
    assertBool ("Patroni did not make the replica with pgbackrest:\n" <> logD) ("replica has been created using pgbackrest" `isInfixOf` logD)
    assertBool ("the newcomer bootstrapped a cluster of its own:\n" <> logD) (not ("initialized a new cluster" `isInfixOf` logD))
    awaitQuery lab newcomer "SELECT pg_is_in_recovery()" "t"
    sysD <- psqlOn lab newcomer "SELECT system_identifier::text FROM pg_control_system()"
    assertEqual "the newcomer is a copy of the running cluster (system identifier)" systemId sysD
    awaitQuery lab newcomer "SELECT string_agg(v, ',' ORDER BY v) FROM canary" "archived,later"
    awaitQuery lab first "SELECT count(*) FROM pg_stat_replication WHERE state = 'streaming'" (show (length existing))
    _ <- psqlOn lab first "INSERT INTO canary VALUES ('streamed')"
    awaitQuery lab newcomer "SELECT string_agg(v, ',' ORDER BY v) FROM canary" "archived,later,streamed"
    awaitQuery lab first "SELECT pg_is_in_recovery()" "f"

    -- adding a member restarted nobody: no etcd, no Patroni, no Postgres of the running machines
    after <- mapM (\m -> processes lab (seedCfg m) m) existing
    assertEqual "the running machines' etcd, Patroni and Postgres are the same processes" before after
  where
    fst3 (x, _, _) = x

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

{- | A CA and one certificate for every member (server and client), for the
given addresses. Test-only material, made fresh in @dir@ on each run.
-}
certScript :: FilePath -> [Text] -> String
certScript dir addrs =
    unwords
        [ "set -e; mkdir -p " <> dir <> "; cd " <> dir <> ";"
        , "openssl req -x509 -newkey ec -pkeyopt ec_paramgen_curve:prime256v1 -nodes -keyout ca.key -out ca.crt -days 2 -subj /CN=salmon-t7-ca 2>/dev/null;"
        , "openssl req -newkey ec -pkeyopt ec_paramgen_curve:prime256v1 -nodes -keyout member.key -out member.csr -subj /CN=salmon-t7-member 2>/dev/null;"
        , "printf 'subjectAltName=" <> Text.unpack (Text.intercalate "," ["IP:" <> a | a <- addrs]) <> "\\nextendedKeyUsage=serverAuth,clientAuth\\n' > ext.cnf;"
        , "openssl x509 -req -in member.csr -CA ca.crt -CAkey ca.key -CAcreateserial -out member.crt -days 2 -extfile ext.cnf 2>/dev/null;"
        , "rm -f ca.key member.csr ext.cnf ca.srl"
        ]

-------------------------------------------------------------------------------
-- Layer 2: one container, four machines

sandboxTests :: TestTree
sandboxTests =
    testGroup
        "Patroni T7 join (Layer 2, four etcd and Patroni members in a podman sandbox)"
        [ testCase "T7: a fourth member: etcd joins (member add, existing), Patroni builds the replica from the archive, nothing else moves" sandboxScenario
        ]

etcdClientPort, etcdPeerPort :: Int -> Int
etcdClientPort i = 2279 + 100 * i
etcdPeerPort i = 2280 + 100 * i

sandboxTlsDir :: FilePath
sandboxTlsDir = "/etc/etcd-t7/tls"

sandboxTls :: Etcd.TlsFiles
sandboxTls = Etcd.TlsFiles (sandboxTlsDir </> "ca.crt") (sandboxTlsDir </> "member.crt") (sandboxTlsDir </> "member.key")

-- | The four machines' names and etcd members, in order; the last is the newcomer.
sandboxMachines :: [(Int, Text, Etcd.Member)]
sandboxMachines =
    [ (i, n, Etcd.Member n ("https://127.0.0.1:" <> itext (etcdPeerPort i)) ("https://127.0.0.1:" <> itext (etcdClientPort i)))
    | (i, n) <- zip [1 ..] ["a", "b", "c", "d"]
    ]

sandboxArchive :: Text -> (Int, Text, Etcd.Member) -> PgBackRestConfig
sandboxArchive version (i, n, _) =
    (archiveFor version)
        { pbr_pg_path = "/var/lib/postgresql/" <> Text.unpack version <> "/" <> Text.unpack n
        , pbr_pg_port = 5431 + i
        , pbr_repo = PosixRepo "/var/lib/pgbackrest-t7"
        , pbr_log_path = "/var/log/pgbackrest-t7"
        , pbr_config_file = "/etc/pgbackrest-t7/" <> Text.unpack n <> ".conf"
        }

{- | A member in the container. The running ones reach etcd through the three
seeds; the newcomer only through its own member, so that it finds the
cluster only if its etcd joined it.
-}
sandboxPatroni :: Text -> (Int, Text, Etcd.Member) -> Patroni.PatroniConfig
sandboxPatroni version machine@(i, n, _) =
    (memberFor version n "127.0.0.1" "127.0.0.1")
        { Patroni.pat_etcd_hosts =
            if i == 4
                then ["127.0.0.1:" <> itext (etcdClientPort 4)]
                else ["127.0.0.1:" <> itext (etcdClientPort j) | j <- [1, 2, 3]]
        , Patroni.pat_etcd_tls = Just sandboxTls
        , Patroni.pat_rest_listen = "0.0.0.0:" <> itext (8007 + i)
        , Patroni.pat_rest_connect_address = "127.0.0.1:" <> itext (8007 + i)
        , Patroni.pat_pg_cluster = n
        , Patroni.pat_pg_listen = "127.0.0.1:" <> itext (5431 + i)
        , Patroni.pat_pg_connect_address = "127.0.0.1:" <> itext (5431 + i)
        , Patroni.pat_pg_hba = ["local all all peer", "host all all 127.0.0.1/32 scram-sha-256", "host replication replicator 127.0.0.1/32 scram-sha-256"]
        , Patroni.pat_config_dir = "/etc/patroni-" <> Text.unpack n
        , Patroni.pat_secrets_file = "/etc/patroni-" <> Text.unpack n <> "/secrets.yml"
        , Patroni.pat_ready_timeout_seconds = 60
        , Patroni.pat_archive = Just (patroniArchive (sandboxArchive version machine))
        }

sandboxEtcd :: [Etcd.Member] -> Etcd.Member -> Etcd.EtcdConfig
sandboxEtcd cluster self =
    Etcd.EtcdConfig
        { Etcd.etcd_self = self
        , Etcd.etcd_cluster = cluster
        , Etcd.etcd_cluster_token = "salmon-t7"
        , Etcd.etcd_data_dir = "/var/lib/etcd-t7/" <> Text.unpack self.member_name
        , Etcd.etcd_config_file = "/etc/etcd-t7/" <> Text.unpack self.member_name <> ".yml"
        , Etcd.etcd_user = "postgres"
        , Etcd.etcd_client_tls = sandboxTls
        , Etcd.etcd_peer_tls = sandboxTls
        , Etcd.etcd_ready_timeout_seconds = 60
        }

imageTag :: String
imageTag = "localhost/salmon-test-patroni-join:1"

containerfile :: String
containerfile =
    unlines
        [ "FROM docker.io/library/debian:trixie"
        , "RUN apt-get update && DEBIAN_FRONTEND=noninteractive apt-get install -y --no-install-recommends postgresql postgresql-client pgbackrest patroni python3-etcd etcd-server etcd-client openssl curl procps ca-certificates && apt-get clean && pg_dropcluster --stop $(ls /usr/lib/postgresql | sort -n | tail -n1) main"
        ]

podman :: [String] -> IO (ExitCode, String, String)
podman args = readProcessWithExitCode "podman" args ""

sandboxScenario :: IO ()
sandboxScenario = requireExecutable "podman" $ withTempDir $ \dir -> do
    writeFile (dir </> "Containerfile") containerfile
    (bcode, bout, berr) <- podman ["build", "-q", "-t", imageTag, "-f", dir </> "Containerfile", dir]
    unless (bcode == ExitSuccess) $ assertFailure ("podman build failed:\n" <> bout <> berr)
    hostPorts <- mapM (const freeTcpPort) sandboxMachines
    name <- Text.unpack . Podman.getContainerName <$> freshContainerName
    let start = do
            -- --init: Patroni starts the postmaster detached, so PID 1 inherits it and must reap it
            (code, _, err) <-
                podman $
                    ["run", "-d", "--init", "--name", name]
                        <> concat [["-p", "127.0.0.1:" <> Text.unpack h <> ":" <> show (8007 + i)] | ((i, _, _), h) <- zip sandboxMachines hostPorts]
                        <> [imageTag, "sleep", "infinity"]
            unless (code == ExitSuccess) $ assertFailure ("podman run: " <> err)
    bracket start (const (void (podman ["rm", "-f", "-t", "0", name]))) $ \_ -> do
        let exec args = readProcessWithExitCode "podman" (["exec", "-i", name] <> args) ""
            sh script = do
                (code, out, err) <- exec ["bash", "-c", script]
                unless (code == ExitSuccess) $ assertFailure (script <> " failed:\n" <> out <> "\n" <> err)
                pure out
        version <- Text.pack . head . lines <$> sh "ls /usr/lib/postgresql | sort -n | tail -n1"
        let machine (m@(_, n, e), h) = Machine n e (sandboxPatroni version m) (sandboxArchive version m) ("127.0.0.1:" <> h)
            ms = machine <$> zip sandboxMachines hostPorts
            lab =
                Lab
                    { lab_existing = take 3 ms
                    , lab_newcomer = ms !! 3
                    , lab_etcd = sandboxEtcd
                    , lab_run = \_ argv -> exec argv
                    , lab_write = \_ path contents -> do
                        (code, _, err) <- readProcessWithExitCode "podman" ["exec", "-i", name, "bash", "-c", "cat > " <> path] contents
                        unless (code == ExitSuccess) $ assertFailure ("writing " <> path <> " failed: " <> err)
                    , lab_start_etcd = \n cfg ->
                        void . sh $
                            "install -d -o postgres -m 0700 "
                                <> cfg.etcd_data_dir
                                <> " && chown postgres "
                                <> cfg.etcd_config_file
                                <> " && runuser -u postgres -- bash -c 'nohup "
                                <> unwords (etcdServeArgv cfg)
                                <> " >> /tmp/etcd-"
                                <> Text.unpack n
                                <> ".log 2>&1 &'"
                    , lab_start_patroni = \m ->
                        void . sh $
                            "runuser -u postgres -- bash -c 'nohup "
                                <> m.mc_patroni.pat_binary
                                <> " "
                                <> m.mc_patroni.pat_config_dir
                                <> " > /tmp/patroni-"
                                <> Text.unpack m.mc_name
                                <> ".log 2>&1 &'"
                    , lab_patroni_log = \n -> sh ("cat /tmp/patroni-" <> Text.unpack n <> ".log")
                    , lab_share_repo = \_ _ -> pure ()
                    , lab_logs = do
                        (_, out, _) <- exec ["bash", "-c", "for f in /tmp/patroni-*.log /tmp/etcd-*.log; do echo \"== $f\"; tail -n 25 $f; done"]
                        pure out
                    }
        _ <- sh (certScript sandboxTlsDir ["127.0.0.1"] <> "; mkdir -p /var/lib/etcd-t7 && chown -R postgres /etc/etcd-t7 /var/lib/etcd-t7 && chmod 0600 " <> sandboxTlsDir <> "/member.key")
        t7 lab

-------------------------------------------------------------------------------
-- Layer 3: the three-VM harness

vmTests :: TestTree
vmTests =
    testGroup
        "Patroni T7 join (Layer 3, three guests)"
        [ testCase "T7: a third guest joins: etcd by member add and existing, Patroni from the archive, nothing else moves" vmScenario
        ]

vmTlsDir :: FilePath
vmTlsDir = "/etc/salmon-t7j/tls"

vmTls :: Etcd.TlsFiles
vmTls = Etcd.TlsFiles (vmTlsDir </> "ca.crt") (vmTlsDir </> "member.crt") (vmTlsDir </> "member.key")

-- | etcd's data on a guest: @\/dev\/shm@, for the reason "Test.PatroniArchiveVmsSpec" gives.
vmEtcdDataDir :: FilePath
vmEtcdDataDir = "/dev/shm/salmon-t7j-etcd"

vmEtcd :: [Etcd.Member] -> Etcd.Member -> Etcd.EtcdConfig
vmEtcd cluster self =
    (sandboxEtcd cluster self)
        { Etcd.etcd_data_dir = vmEtcdDataDir
        , Etcd.etcd_config_file = "/etc/salmon-t7j/etcd.yml"
        , Etcd.etcd_user = "etcd"
        , Etcd.etcd_client_tls = vmTls
        , Etcd.etcd_peer_tls = vmTls
        , Etcd.etcd_ready_timeout_seconds = 120
        }

vmScenario :: IO ()
vmScenario = requirePatroniVmPrereqs $
    withPatroniVms $ \vms -> case vms of
        [_, _, _] -> do
            let names = ["n1", "n2", "n3"]
                vmOf n = maybe (error ("no guest " <> Text.unpack n)) id (lookup n (zip names vms))
                run n argv = sshToVm (vmOf n) ["bash", "-c", quoteForRemoteShell (unwords (quoteForRemoteShell <$> argv))]
                sh n script = do
                    (code, out, err) <- sshToVm (vmOf n) ["bash", "-c", quoteForRemoteShell script]
                    unless (code == ExitSuccess) $ assertFailure (script <> " failed:\n" <> out <> "\n" <> err)
                    pure out
                etcdOf n addr = Etcd.Member n ("https://" <> addr <> ":2380") ("https://" <> addr <> ":2379")
            version <- Text.pack . takeWhile (/= '\n') <$> sh "n1" "ls /usr/lib/postgresql | sort -n | tail -n1"
            let machine (n, addr) =
                    let own = if n == "n3" then [addr] else take 2 patroniAddrs
                     in Machine
                            n
                            (etcdOf n addr)
                            ((memberFor version n addr addr){Patroni.pat_etcd_hosts = [a <> ":2379" | a <- own], Patroni.pat_etcd_tls = Just vmTls})
                            (archiveFor version)
                            (addr <> ":8008")
                ms = machine <$> zip names patroniAddrs
                lab =
                    Lab
                        { lab_existing = take 2 ms
                        , lab_newcomer = ms !! 2
                        , lab_etcd = vmEtcd
                        , lab_run = run
                        , lab_write = \n -> writeOn (vmOf n)
                        , lab_start_etcd = \n cfg ->
                            void . sh n . unwords $
                                [ "install -d -o etcd -g etcd -m 0700 " <> cfg.etcd_data_dir <> " &&"
                                , "systemd-run --collect --unit=salmon-t7j-etcd -p User=etcd"
                                , unwords (etcdServeArgv cfg)
                                ]
                        , lab_start_patroni = \m -> void (sh m.mc_name (unwords (Text.unpack <$> patroniRunArgv m.mc_patroni)))
                        , lab_patroni_log = \n -> sh n "journalctl -u salmon-t7-patroni --no-pager"
                        , lab_share_repo = \from to ->
                            pipeBetween (vmOf from) "tar -C /var/lib/pgbackrest -cf - ." (vmOf to) "mkdir -p /var/lib/pgbackrest && tar -C /var/lib/pgbackrest -xpf - && chown -R postgres:postgres /var/lib/pgbackrest"
                        , lab_logs = do
                            outs <- forM names $ \n -> do
                                (_, out, _) <- sshToVm (vmOf n) ["bash", "-c", quoteForRemoteShell "journalctl -u 'salmon-t7*' --no-pager | tail -n 30"]
                                pure ("== " <> Text.unpack n <> "\n" <> out)
                            pure (unlines outs)
                        }
            -- one CA and certificate, made on the host, laid on every guest
            withTempDir $ \dir -> do
                (code, _, err) <- readProcessWithExitCode "bash" ["-c", certScript (dir </> "tls") ("127.0.0.1" : patroniAddrs)] ""
                unless (code == ExitSuccess) $ assertFailure ("making the test certificates failed: " <> err)
                files <- forM ["ca.crt", "member.crt", "member.key"] $ \f -> (,) f <$> readFile (dir </> "tls" </> f)
                forM_ names $ \n -> do
                    void (sh n ("mkdir -p " <> vmTlsDir))
                    forM_ files $ \(f, contents) -> writeOn (vmOf n) (vmTlsDir </> f) contents
                    -- read by etcd and by Patroni (postgres): test-only material on a disposable guest
                    void (sh n ("chmod 0644 " <> vmTlsDir <> "/*"))
            t7 lab
            forM_ names $ \n ->
                void (sshToVm (vmOf n) ["bash", "-c", quoteForRemoteShell ("systemctl stop salmon-t7-patroni salmon-t7j-etcd 2>/dev/null; rm -rf " <> vmEtcdDataDir <> " /etc/salmon-t7j")])
        _ -> assertFailure ("expected three guests, got " <> show (length vms))

itext :: Int -> Text
itext = Text.pack . show
