{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
-- The deprecated setups are pinned here until they are removed.
{-# OPTIONS_GHC -Wno-deprecations #-}

{- | A standby built from nothing by "SreBox.PostgresPair" (@pair_seed@), and
the clone's guard, which is the part of the recipe that deletes things.

Claims, all about a second pass with an unchanged declaration:

* a healthy standby is not cloned again;
* a __promoted__ standby is left alone (it used to be deleted, the guard
  being @standby.signal@, which promotion removes);
* a __stranger's__ cluster in the standby's place is refused rather than
  cloned over;
* a standby made by the deprecated 'Postgres.standbyReplicationSetup' is
  adopted by a pair declared over it, not cloned again.

See @specs\/pg-switchover.md@ (P1). What happens after a primary moves is
"Test.PostgresSwitchoverSpec"'s.

Until feature @d356b623@ this drove @salmon-postgres-replication-fixture@,
i.e. 'Postgres.primaryReplicationSetup' and
'Postgres.standbyReplicationSetup', copied onto the two machines. The pair's
symmetric members replaced those two, which are deprecated: what is left for
them here is 'tests' (Layer 0), which pins what they render and says what the
pair renders in their place.

The scenarios are written once against "Test.PgPairUnplannedFailoverSpec"'s
'Lab' and run at two layers:

* __Layer 2__ ('sandboxTests'): that module's podman containers (systemd as
  PID 1), with its stand-in for @ssh@. Needs @podman@.
* __Layer 3__ ('vmTests'): two real qemu VMs, booted via
  'Test.Harness.withVmAt' on the shared test bridge, over real ssh.

Layer 3 needs the same qemu/bridge privilege requirement as "Test.QemuSmokeSpec"
(root, or the one-time capability setup in 'Test.Harness.hasVmPrivileges')
and two pre-built rootfses, one per role, each with
'Salmon.Builtin.Nodes.Debian.Debootstrap.vmEssentials' @<>@
@[Package \"postgresql\", Package \"sudo\"]@ and
'Salmon.Builtin.Nodes.Debian.Debootstrap.ensureVm9pBoot' already applied
(postgres is baked into the rootfs rather than apt-installed at test time,
same reasoning as 'Test.Harness.withVm''s own SSH-CA design: the test
bridge has no NAT\/internet route out of the guest, so nothing here can
depend on the guest reaching the network past boot). Both preconditions
skip loudly, not fail, if unmet — see 'Test.PostgresVms.requirePgVmPrereqs'.

Each tree is one command, @salmon-qemu-pg-rootfs-fixture@
("SreBox.PostgresVmRootfs": those packages plus @postgresql-client@ and
@openssl@, the 9p fix, the cluster's port pinned to 5432, @etc\/ssh@ handed
over), as root:

> sudo $(cabal list-bin salmon-qemu-pg-rootfs-fixture) postgres "$USER" /var/lib/salmon-test-vms/pg-primary/root
> sudo $(cabal list-bin salmon-qemu-pg-rootfs-fixture) postgres "$USER" /var/lib/salmon-test-vms/pg-standby/root

or without root, under @SALMON_TEST_VMS_ROOT=$R@:

> mkdir -p $R/pg-primary
> $(cabal list-bin salmon-qemu-rootless-rootfs) build $R/pg-primary/root -- \
>     $(cabal list-bin salmon-qemu-pg-rootfs-fixture) postgres "$USER" $R/pg-primary/root

(and the same for @pg-standby@).
-}
module Test.PostgresReplicationSpec (tests, sandboxTests, vmTests) where

import Control.Monad (forM_, void)
import Data.List (isInfixOf, isPrefixOf, sort)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import Test.Harness
import Test.PgPairUnplannedFailoverSpec (Lab (..), Machine (..))
import qualified Test.PgPairUnplannedFailoverSpec as PairLab
import Test.PostgresVms (primaryRootfs, requirePgVmPrereqs, standbyRootfs)
import Test.QuickCheck (Gen, choose, counterexample, elements, forAll, listOf, vectorOf, (===))
import Test.Tasty (TestTree, inOrderTestGroup, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)
import Test.Tasty.QuickCheck (testProperty)

import Salmon.Builtin.Extension (Extension (..), Op, evalDeps, ignoreTrack)
import qualified Salmon.Builtin.Nodes.Postgres as Postgres
import Salmon.Op.Actions (Act (..))
import qualified Salmon.Op.Dag as Dag
import Salmon.Op.Ref (mkRef)
import Salmon.Reporter (silent)
import qualified SreBox.PostgresPair as Pair

-------------------------------------------------------------------------------
-- Where the scenarios run

sandboxTests :: TestTree
sandboxTests =
    testGroup
        "Postgres replication (Layer 2, a pair seeded between two podman containers)"
        (cases (requireExecutable "podman" . PairLab.withPodmanLab))

vmTests :: TestTree
vmTests =
    -- one pair of VMs, two addresses: one case at a time
    inOrderTestGroup
        "Postgres replication (Layer 3, real primary/standby VMs)"
        (cases (requirePgVmPrereqs . withVmLab))

cases :: ((Lab -> IO ()) -> IO ()) -> [TestTree]
cases withLab =
    [ testCase "replicates a row, keeps a promoted standby, refuses a stranger's cluster" (withLab seedsAndGuards)
    , testCase "a standby made by the deprecated setups is adopted by the pair, not cloned again" (withLab adoptsAnOldStandby)
    ]

-- | Two guests as a 'Lab'. There is no bouncer, and these scenarios crash nobody.
withVmLab :: (Lab -> IO ()) -> IO ()
withVmLab act =
    withVmAt testVmAddr primaryRootfs $ \a ->
        withVmAt testVmAddr2 standbyRootfs $ \b ->
            act
                Lab
                    { lab_member = \side -> case side of
                        Pair.A -> memberAt testVmAddr a
                        Pair.B -> memberAt testVmAddr2 b
                    , lab_bouncerSsh = ("no-bouncer", Nothing)
                    , -- the guests are rebuilt at fixed addresses
                      lab_knownHosts = Just "/dev/null"
                    , lab_bouncerAddr = "no-bouncer"
                    , lab_sh = \m script -> case m of
                        MachineA -> onVm a script
                        MachineB -> onVm b script
                        BouncerMachine -> none "bouncer"
                    , lab_crashMachine = \_ -> none "crash"
                    , lab_restoreMachine = \_ -> none "restore"
                    , lab_withRest = False
                    }
  where
    memberAt addr vm = Pair.Member "root" addr "main" 5432 (Just (vmIdentityFile vm)) Nothing
    onVm vm script = sshToVm vm ["bash", "-c", quoteForRemoteShell script]
    none :: String -> IO a
    none what = assertFailure ("this lab has no " <> what) >> error "unreachable"

-------------------------------------------------------------------------------
-- The scenarios

-- | A is the primary, B is built from it, and nothing routes to either.
seeded :: Lab -> Pair.Pair
seeded lab = (PairLab.declare lab Pair.A Nothing (Just Pair.B)){Pair.pair_bouncers = []}

seedsAndGuards :: Lab -> IO ()
seedsAndGuards lab = do
    mapM_ (PairLab.freshMember lab) [MachineA, MachineB]
    let declared = seeded lab
    void $ PairLab.pass "standing the pair up" declared
    PairLab.awaitStandbyOf lab Pair.B Pair.A

    sql lab MachineA "CREATE TABLE salmon_repl_test (v text)"
    insert lab MachineA "replicated-ok"
    awaitRows lab MachineB ["replicated-ok"]
    assertEqual "the pair is not settled" Pair.Done =<< Pair.decide declared

    clone <- PairLab.dataDirectoryIdentity lab MachineB
    void $ PairLab.pass "the same declaration again" declared
    assertEqual "a healthy standby was cloned again" clone =<< PairLab.dataDirectoryIdentity lab MachineB

    -- The two halves of the clone guard run against the standby that was just
    -- built, in order.
    promotedStandbyIsLeftAlone declared clone
    strangersClusterIsRefused declared
  where
    -- Promotion deletes `standby.signal`, which used to be the whole guard:
    -- the next run read the new primary as "never cloned" and deleted it. The
    -- pass itself must fail: there are now two primaries, and the declaration
    -- does not say whose writes may go.
    promotedStandbyIsLeftAlone declared clone = do
        sql lab MachineB "SELECT pg_promote(true, 60)"
        insert lab MachineB "written-after-promotion"
        (ok, reports) <- PairLab.passReports declared
        let said = unlines (map show reports)
        assertBool ("a pass over two primaries was reported a success:\n" <> said) (not ok)
        assertBool ("the role node was not reached, or did not refuse:\n" <> said) (or [True | Pair.Deciding (Pair.Refuse _) <- reports])
        assertEqual ("the promoted standby's data directory was replaced:\n" <> said) clone =<< PairLab.dataDirectoryIdentity lab MachineB
        PairLab.assertPrimary lab Pair.B
        awaitRows lab MachineB ["replicated-ok", "written-after-promotion"]

    -- A different cluster at the same path is somebody else's data, whatever
    -- the directive says. The clone must refuse rather than delete it.
    strangersClusterIsRefused declared = do
        PairLab.freshMember lab MachineB
        sql lab MachineB "CREATE DATABASE precious"
        strangers <- PairLab.dataDirectoryIdentity lab MachineB
        (ok, reports) <- PairLab.passReports declared
        let said = unlines (map show reports)
        assertBool ("the clone did not refuse a stranger's cluster:\n" <> said) (not ok)
        assertBool ("refused, but not for the documented reason:\n" <> said) ("refusing to clone over" `isInfixOf` said)
        assertEqual "the refused cluster was replaced anyway" strangers =<< PairLab.dataDirectoryIdentity lab MachineB
        dbs <- query lab MachineB "SELECT datname FROM pg_database WHERE datname = 'precious'"
        assertEqual "the refused cluster was deleted anyway" "precious" dbs
        PairLab.assertPrimary lab Pair.A
        awaitRows lab MachineA ["replicated-ok"]

{- | What a deployment of the deprecated pair of setups finds when it declares
the pair over the same two machines. The old standby is made with the script
'Postgres.standbyReplicationSetup' runs, and its primary with the settings,
@pg_hba.conf@ line, role and slot 'Postgres.primaryReplicationSetup' and
'Postgres.replicationUser' make.
-}
adoptsAnOldStandby :: Lab -> IO ()
adoptsAnOldStandby lab = do
    mapM_ (PairLab.freshMember lab) [MachineA, MachineB]
    let declared = seeded lab
        a = lab.lab_member Pair.A
        b = lab.lab_member Pair.B
        old =
            Postgres.StandbySetup
                { Postgres.standby_cluster = a.member_cluster
                , Postgres.standby_primary_host = a.member_host
                , Postgres.standby_primary_port = a.member_port
                , Postgres.standby_repl_user = Postgres.User declared.pair_repl_role
                , Postgres.standby_repl_passfile = declared.pair_repl_passfile
                , Postgres.standby_slot = Just "standby_slot"
                }
    forM_ (Postgres.replicationSettings Postgres.defaultReplicationTuning) $ \(k, v) ->
        sql lab MachineA (Text.unpack ("ALTER SYSTEM SET " <> k <> " = '" <> v <> "'"))
    sql lab MachineA (Text.unpack ("CREATE ROLE " <> declared.pair_repl_role <> " REPLICATION LOGIN PASSWORD 'fixture-replication-password'"))
    void . PairLab.shOrDie lab MachineA . unlines $
        [ "set -e"
        , "version=$(ls /usr/lib/postgresql | sort -n | tail -n1)"
        , "echo '" <> Text.unpack (oldHbaLine declared.pair_repl_role (b.member_host <> "/32")) <> "' >> \"/etc/postgresql/$version/main/pg_hba.conf\""
        , "pg_ctlcluster \"$version\" main restart"
        ]
    sql lab MachineA "SELECT pg_create_physical_replication_slot('standby_slot')"
    void $ PairLab.shOrDie lab MachineB (Postgres.cloneFromPrimaryScript old)
    PairLab.awaitStandbyOf lab Pair.B Pair.A
    sql lab MachineA "CREATE TABLE salmon_repl_test (v text)"
    insert lab MachineA "before-the-pair"
    awaitRows lab MachineB ["before-the-pair"]

    clone <- PairLab.dataDirectoryIdentity lab MachineB
    void $ PairLab.pass "declaring the pair over them" declared
    assertEqual "the old standby was cloned again" clone =<< PairLab.dataDirectoryIdentity lab MachineB
    PairLab.awaitStandbyOf lab Pair.B Pair.A
    insert lab MachineA "after-the-pair"
    awaitRows lab MachineB ["before-the-pair", "after-the-pair"]
    assertEqual "the pair is not settled" Pair.Done =<< Pair.decide declared
    -- the pair's own slot comes with the member's first rejoin
    -- (resources/postgres-pair.md says what that leaves to the operator)
    slot <- query lab MachineB "SELECT slot_name FROM pg_stat_wal_receiver"
    assertEqual "the slot the standby streams with" "standby_slot" slot

sql :: Lab -> Machine -> String -> IO ()
sql lab m = void . query lab m

query :: Lab -> Machine -> String -> IO String
query lab m q = PairLab.trim <$> PairLab.shOrDie lab m (PairLab.psqlAs q)

insert :: Lab -> Machine -> String -> IO ()
insert lab m v = sql lab m ("INSERT INTO salmon_repl_test VALUES ('" <> v <> "')")

-- | Exactly these rows, in any order; a standby gets them in its own time.
awaitRows :: Lab -> Machine -> [String] -> IO ()
awaitRows lab m vs =
    PairLab.waitFor 60 (show m <> " to have the rows " <> show vs) $ do
        (_, out, err) <- lab_sh lab m (PairLab.psqlAs "SELECT v FROM salmon_repl_test")
        pure (sort (lines out) == sort vs, out <> err)

-- | The line 'Postgres.allowReplicationFrom' appends.
oldHbaLine :: Text -> Text -> Text
oldHbaLine role cidr = Text.unwords ["host", "replication", role, cidr, "md5"]

-------------------------------------------------------------------------------
-- Layer 0

tests :: TestTree
tests =
    testGroup
        "Postgres replication: the deprecated setups, and the pair in their place"
        [ testGroup
            "deprecated, and rendered as before"
            [ testCase "primaryReplicationSetup" $
                assertEqual
                    ""
                    [ ("pg-alter-system", "ALTER SYSTEM SET listen_addresses = *", [], 0)
                    , ("pg-alter-system", "ALTER SYSTEM SET max_replication_slots = 10", [], 0)
                    , ("pg-alter-system", "ALTER SYSTEM SET max_slot_wal_keep_size = 10GB", [], 0)
                    , ("pg-alter-system", "ALTER SYSTEM SET max_wal_senders = 10", [], 0)
                    , ("pg-alter-system", "ALTER SYSTEM SET wal_level = replica", [], 0)
                    , ("pg-alter-system", "ALTER SYSTEM SET wal_log_hints = on", [], 0)
                    , ("pg-cluster-ctl", "restart pg cluster main", [], 1)
                    , ("pg-hba-replication", "allow replication from 10.0.0.2/32 as replicator on main", [], 0)
                    , ("pg-primary-replication-setup", "", [], 3)
                    , ("pg-primary-wal-settings", "", [], 6)
                    , ("pg-replication-slot", "ensure replication slot standby_slot", [], 0)
                    ]
                    (rendered oldPrimary)
            , testCase "standbyReplicationSetup" $
                assertEqual
                    ""
                    [("pg-standby-setup", "clone main from 10.0.0.1 as a streaming standby", [], 0)]
                    (rendered oldStandbyOp)
            , testCase "on the same effect sites" $ do
                let has o r = assertBool (show r) (Map.member r (Dag.dagNodes (folded o)))
                has oldPrimary (mkRef "pg-hba-replication" ("main" :: Text, "replicator" :: Text, "10.0.0.2/32" :: Text))
                has oldStandbyOp (mkRef "pg-standby-setup" ("main" :: Text))
            ]
        , testGroup
            "the pair covers them"
            [ testProperty "a member sets what the primary setup sets" $
                forAll genPair $ \pair ->
                    Pair.memberSettings pair === Postgres.replicationSettings Postgres.defaultReplicationTuning
            , testProperty "a member lets the standby in with the line the primary setup appends" $
                forAll genPair $ \pair ->
                    let line = oldHbaLine pair.pair_repl_role (pair.pair_b.member_host <> "/32")
                     in counterexample (Text.unpack line) (line `elem` Pair.hbaLinesFor pair Pair.A Pair.PlainMd5)
            , testProperty "the seed starts with the clone of the standby setup, slot and restart aside" $
                forAll genPair $ \pair ->
                    let clone = Postgres.cloneFromPrimaryScriptWith Postgres.LeaveAsIs (standbyOfA pair)
                        seed = Pair.seedScript pair Pair.B
                     in counterexample seed (clone `isPrefixOf` seed)
            ]
        ]
  where
    oldPrimary = Postgres.primaryReplicationSetup silent ignoreTrack ignoreTrack 5432 "main" Postgres.defaultReplicationTuning "replicator" "10.0.0.2/32" "standby_slot"
    oldStandbyOp = Postgres.standbyReplicationSetup silent ignoreTrack oldStandby
    oldStandby =
        Postgres.StandbySetup
            { Postgres.standby_cluster = "main"
            , Postgres.standby_primary_host = "10.0.0.1"
            , Postgres.standby_primary_port = 5432
            , Postgres.standby_repl_user = Postgres.User "replicator"
            , Postgres.standby_repl_passfile = "/etc/postgresql/repl.pgpass"
            , Postgres.standby_slot = Just "standby_slot"
            }

-- | Every node: kind, @help@, @notes@, and how many nodes it waits for.
rendered :: Op -> [(Text, Text, [Text], Int)]
rendered o =
    sort
        [ (act.shorthand, act.extension.help, act.extension.notes, length (Dag.dependenciesOf dag ref'))
        | (ref', act) <- Map.toList (Dag.dagNodes dag)
        ]
  where
    dag = folded o

folded :: Op -> Dag.Dag Extension
folded = Dag.foldDag Dag.sameRepresentative . evalDeps

standbyOfA :: Pair.Pair -> Postgres.StandbySetup
standbyOfA pair =
    Postgres.StandbySetup
        { Postgres.standby_cluster = pair.pair_b.member_cluster
        , Postgres.standby_primary_host = pair.pair_a.member_host
        , Postgres.standby_primary_port = pair.pair_a.member_port
        , Postgres.standby_repl_user = Postgres.User pair.pair_repl_role
        , Postgres.standby_repl_passfile = pair.pair_repl_passfile
        , Postgres.standby_slot = Nothing
        }

genPair :: Gen Pair.Pair
genPair = do
    a <- genMember
    b <- genMember
    role <- genName
    passfile <- genName
    pure
        Pair.Pair
            { Pair.pair_name = "app"
            , Pair.pair_a = a
            , Pair.pair_b = b
            , Pair.pair_primary = Pair.A
            , Pair.pair_repl_role = role
            , Pair.pair_repl_passfile = "/etc/postgresql/" <> Text.unpack passfile
            , Pair.pair_rewind_role = "rewinder"
            , Pair.pair_rewind_passfile = "/etc/postgresql/rewind.pgpass"
            , Pair.pair_ssh_known_hosts = Nothing
            , Pair.pair_catch_up_seconds = 60
            , Pair.pair_seed = Just Pair.B
            , Pair.pair_bouncers = []
            , Pair.pair_may_discard = Nothing
            , Pair.pair_reseed = Nothing
            , Pair.pair_conn_security = Nothing
            , Pair.pair_keep_lost_member_slot = Nothing
            , Pair.pair_server_settings = Nothing
            , Pair.pair_start_at_boot = Nothing
            }
  where
    genMember = do
        octets <- vectorOf 4 (choose (1, 254 :: Int))
        cluster <- genName
        port <- choose (1024, 65535)
        pure (Pair.Member "root" (Text.intercalate "." (map (Text.pack . show) octets)) cluster port Nothing Nothing)

genName :: Gen Text
genName = Text.pack <$> ((:) <$> elements ['a' .. 'z'] <*> listOf (elements (['a' .. 'z'] <> ['0' .. '9'] <> "_")))
