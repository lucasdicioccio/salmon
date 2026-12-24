{-# LANGUAGE OverloadedStrings #-}

{- | Layer 0 coverage for "SreBox.PostgresPair": what the machines are
(@parseObserved@) and what to do about it (@nextStep@).

The whole design rests on this being decidable from an observation alone --
no progress file, so a switchover killed half-way is finished by the next
pass. That makes the table below the specification: every row is a state two
machines can genuinely be found in, including the ones where the answer is
to refuse.

The refusals are the cases worth staring at. Two primaries, a peer that
cannot be reached, a standby that is ahead of the machine we were told to
promote: each is a state where acting would lose somebody's writes, and each
becomes /allowed/ only when the operator has said so through
'PostgresPair.pair_may_discard'.
-}
module Test.PostgresPairSpec (tests) where

import qualified Control.Exception
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import Data.List (isInfixOf, isPrefixOf)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Process (readProcessWithExitCode)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import Test.QuickCheck (Gen, choose, elements, forAll, listOf, (===))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)
import Test.Tasty.QuickCheck (testProperty)

import Salmon.Builtin.Extension (Extension (..), opAct)
import qualified Salmon.Builtin.Nodes.Postgres as Postgres
import Salmon.Op.Actions (Act (..))
import Salmon.Reporter (silent)
import qualified SreBox.PostgresPair as Pair

tests :: TestTree
tests =
    testGroup
        "SreBox.PostgresPair"
        [ testGroup "what a member needs" memberTests
        , testGroup "slot names" slotNameTests
        , testGroup "what a bouncer is doing" bouncerTests
        , testGroup "one bouncer routing several databases (bouncer_more_databases)" severalDatabasesTests
        , testGroup "a bouncer's pool size and client limit (bouncer_default_pool_size, bouncer_max_client_conn)" poolTests
        , testGroup "a bouncer's server_login_retry (bouncer_server_login_retry, opt-in)" loginRetryTests
        , testGroup "parseLsn" lsnTests
        , testGroup "parseObserved" observedTests
        , testGroup "the probe script" probeTests
        , testGroup "nextStep, with the primary declared on B" stepTests
        , testGroup "nextStep, with the primary declared on A" mirrorTests
        , testGroup "stepCommand" commandTests
        , testGroup "re-seeding a standby whose slot is lost (pair_reseed)" reseedTests
        , testGroup "a slot for the member a promotion replaces (pair_keep_lost_member_slot)" lostMemberSlotTests
        , testGroup "a member reached over ssh on another address (member_ssh_host)" sshHostTests
        , testGroup "a machine reached as a login that is not root (member_ssh_user)" sshUserTests
        , testGroup "how the two members talk to each other (pair_conn_security)" securityTests
        , testGroup "more server settings on both members (pair_server_settings)" serverSettingsTests
        , testGroup "starting the clusters at boot (pair_start_at_boot, opt-out)" startAtBootTests
        ]

{- | What a step actually does to a machine. Pure, so the destructive half of
this recipe is readable without a machine to destroy.
-}
commandTests :: [TestTree]
commandTests =
    [ testCase "stopping the old primary is clean, so the standby gets the last checkpoint" $
        assertBool (script (Pair.StopMember Pair.A)) ("stop -m fast" `isInfixOf` script (Pair.StopMember Pair.A))
    , -- that same clean shutdown checkpoints, and a checkpoint recycles the
      -- WAL a later rewind reads back to where the histories parted.
      testCase "stopping a member keeps the WAL a rewind of it would need" $ do
        let s' = script (Pair.StopMember Pair.A)
        assertBool s' ("wal_keep_size" `isInfixOf` s')
        assertBool s' ("pg_reload_conf" `isInfixOf` s')
        assertBool s' (at "wal_keep_size" s' < at "stop -m fast" s')
    , testCase "and the rejoin takes that pin off again" $
        assertBool (script (Pair.Rejoin Pair.A)) ("/^wal_keep_size/d" `isInfixOf` script (Pair.Rejoin Pair.A))
    , testCase "each step runs on the machine it names" $ do
        assertEqual "" (Just "10.0.0.1") (host (Pair.StopMember Pair.A))
        assertEqual "" (Just "10.0.0.2") (host (Pair.Promote Pair.B))
    , testCase "promotion waits for the server to say it promoted" $
        assertBool (script (Pair.Promote Pair.B)) ("pg_promote(true, 60)" `isInfixOf` script (Pair.Promote Pair.B))
    , testCase "starting is a no-op on a cluster already running" $
        assertBool (script (Pair.StartMember Pair.A)) ("status" `isInfixOf` script (Pair.StartMember Pair.A))
    , testCase "rejoining rewinds onto the peer, and never re-clones" $ do
        let s = script (Pair.Rejoin Pair.A)
        assertBool s ("pg_rewind" `isInfixOf` s)
        assertBool s ("-R" `isInfixOf` s)
        assertBool s ("host=10.0.0.2" `isInfixOf` s)
        assertBool s ("user=rewinder" `isInfixOf` s)
        assertBool s (not ("pg_basebackup" `isInfixOf` s))
        assertBool s (not ("rm -rf" `isInfixOf` s))
    , -- pg_rewind finishes a crashed target's recovery by running
      -- `postgres --single -D <datadir>`, which looks for the configuration
      -- in the data directory. Debian keeps it in /etc/postgresql, so that
      -- step fails on exactly the machine a failover is about.
      testCase "a crashed member is recovered before the rewind, with a config file it can find" $ do
        let s' = script (Pair.Rejoin Pair.A)
        assertBool s' ("pg_controldata" `isInfixOf` s')
        assertBool s' ("--single" `isInfixOf` s')
        assertBool s' ("config_file=" `isInfixOf` s')
        -- and that recovery must not recycle the WAL the rewind then reads
        assertBool s' ("wal_keep_size=" `isInfixOf` s')
        -- and never a start: a server that listens is a second primary
        assertBool s' (not ("main start" `isInfixOf` takeWhile' "pg_rewind" s'))
    , testCase "a member that shut down cleanly is not recovered twice" $
        assertBool (script (Pair.Rejoin Pair.A)) ("'shut down'" `isInfixOf` script (Pair.Rejoin Pair.A))
    , -- nothing else creates it, and a standby naming a slot that is not
      -- there retries forever while looking healthy. The quoting these
      -- assertions avoid is the shell's: a slot name arrives inside SQL
      -- inside a single-quoted script, so it is spelled three ways at once.
      testCase "a rejoining member creates the slot it will stream with, and checks" $ do
        let s' = script (Pair.Rejoin Pair.A)
        assertBool s' ("CREATE_REPLICATION_SLOT salmon_pair_app_a PHYSICAL" `isInfixOf` s')
        assertBool s' ("replication=true" `isInfixOf` s')
        assertBool s' ("pg_replication_slots WHERE slot_name = " `isInfixOf` s')
        assertBool s' ("primary_slot_name = " `isInfixOf` s')
        assertBool s' (at "CREATE_REPLICATION_SLOT" s' < at "primary_slot_name = " s')
    , -- its old checkpoint's WAL goes away when the promotion's one ends
      testCase "no rewind before the primary's checkpoint is of the timeline it is on" $ do
        let s' = script (Pair.Rejoin Pair.A)
        assertBool s' ("pg_control_checkpoint()" `isInfixOf` s')
        assertBool s' (at "pg_control_checkpoint()" s' < at "pg_rewind\"" s')
        assertBool s' ("not rewinding onto it yet' >&2; exit 1" `isInfixOf` s')
    , -- an idle primary may never write the WAL the rewound member waits for
      testCase "after the rewind and before the start, the primary writes one record" $ do
        let s' = script (Pair.Rejoin Pair.A)
        assertBool s' (at "pg_rewind\"" s' < at "pg_logical_emit_message(true" s')
        assertBool s' (at "pg_logical_emit_message(true" s' < at "main start" s')
        assertBool s' ("SET synchronous_commit = local" `isInfixOf` s')
    , testCase "and drops the one it held for the peer, which nothing consumes here" $ do
        let s' = script (Pair.Rejoin Pair.A)
        assertBool s' ("pg_drop_replication_slot(slot_name)" `isInfixOf` s')
        assertBool s' ("salmon_pair_app_b" `isInfixOf` s')
        -- after the start: dropping a slot needs a server to ask
        assertBool s' (at "main start" s' < at "pg_drop_replication_slot" s')
    , testCase "a rejoined member comes back as a standby, whatever pg_rewind decided" $ do
        let s = script (Pair.Rejoin Pair.A)
        assertBool s ("standby.signal" `isInfixOf` s)
        assertBool s ("primary_conninfo" `isInfixOf` s)
        -- a slot the new primary never heard of is not a smaller problem
        -- than a conninfo pointing at the wrong machine: it is a bigger one,
        -- since the standby then retries forever instead of failing.
        assertBool s ("/^primary_slot_name/d" `isInfixOf` s)
        assertBool s ("host=10.0.0.2 port=5432 user=replicator" `isInfixOf` s)
        assertBool s ("passfile=/etc/postgresql/repl.pgpass" `isInfixOf` s)
    , testCase "the rewind password is read from its file, never carried" $
        assertBool (script (Pair.Rejoin Pair.A)) ("PGPASSFILE='/etc/postgresql/rewind.pass'" `isInfixOf` script (Pair.Rejoin Pair.A))
    , testCase "the steps that are arrivals, waits or refusals run nothing" $
        mapM_
            (\st -> assertBool (show st) (isLeft (Pair.stepCommand pair st)))
            [Pair.Done, Pair.Degraded "x", Pair.Refuse "x", Pair.AwaitCatchUp Pair.B (lsn "0/1"), Pair.AwaitStreaming Pair.A]
    , -- holding the clients, rather than dropping them
      testCase "pausing asks every bouncer, and checks that it really paused" $ do
        let s' = script Pair.PauseBouncers
        assertEqual "" (Just "10.0.0.3") (bouncerHost Pair.PauseBouncers)
        assertBool s' ("PAUSE app" `isInfixOf` s')
        assertBool s' ("-d pgbouncer" `isInfixOf` s')
        -- as awk variables, not as words spliced into its program: the
        -- shell eats the quotes on the way and awk reads a bare word, which
        -- is an empty variable that matches nothing.
        assertBool s' ("-v col='paused'" `isInfixOf` s')
        assertBool s' ("-v want='app'" `isInfixOf` s')
    , testCase "repointing rewrites the routing file, reloads, and lets the clients go" $ do
        let s' = script (Pair.RepointBouncers Pair.B)
        assertBool s' ("/etc/pgbouncer/routing.ini" `isInfixOf` s')
        assertBool s' ("app = host=10.0.0.2 port=5432 dbname=app" `isInfixOf` s')
        assertBool s' ("RELOAD" `isInfixOf` s')
        assertBool s' ("RESUME app" `isInfixOf` s')
        -- and in that order: a reload before the file is written moves
        -- nobody, and a resume before the reload moves them to the old one
        assertBool s' (at "routing.ini" s' < at "RELOAD" s')
        assertBool s' (at "RELOAD" s' < at "RESUME" s')
    , -- a restart would drop every client, which is the one thing a bouncer
      -- is in the way to prevent
      testCase "and never restarts the bouncer to do it" $
        mapM_
            (\st -> mapM_ (\verb -> assertBool (verb <> " has no business moving traffic") (not (verb `isInfixOf` script st))) ["systemctl", "restart", "pkill"])
            [Pair.PauseBouncers, Pair.RepointBouncers Pair.B]
    , testCase "a pair nothing routes through has no bouncer steps to run" $
        mapM_
            (\st -> assertEqual (show st) (Right []) (Pair.stepCommand pair{Pair.pair_bouncers = []} st))
            [Pair.PauseBouncers, Pair.RepointBouncers Pair.B]
    ]
  where
    scripts st = case Pair.stepCommand pair st of
        Right cs -> map snd cs
        Left why -> error ("expected a command for " <> show st <> ": " <> Text.unpack why)
    script st = case scripts st of
        (s : _) -> s
        [] -> error ("expected a command for " <> show st)
    host st = case Pair.stepCommand pair st of
        Right ((Pair.OnMember m, _) : _) -> Just (Pair.member_host m)
        _ -> Nothing
    isLeft (Left _) = True
    isLeft _ = False
    bouncerHost st = case Pair.stepCommand pair st of
        Right ((Pair.OnBouncer b, _) : _) -> Just (Pair.bouncer_ssh_host b)
        _ -> Nothing
    -- where a word first appears, so that two of them can be ordered
    at needle hay = length (takeWhile (not . isPrefixOf needle) (tails' hay))
    tails' [] = [[]]
    tails' xs@(_ : rest) = xs : tails' rest
    -- what the script does before the given word
    takeWhile' needle hay = case breakOn needle hay of (before, _) -> before
    breakOn needle hay = go "" hay
      where
        go acc [] = (reverse acc, [])
        go acc rest@(c : cs)
            | needle `isPrefixOf` rest = (reverse acc, rest)
            | otherwise = go (c : acc) cs

{- | A member has two addresses when the controller is outside the network
the pair talks over. The ssh one is the controller's route and nothing more:
no script, on any machine, may contain it, or a peer would be told to reach
its primary on an address it cannot route to.
-}
sshUserTests :: [TestTree]
sshUserTests =
    [ testCase "root is sent the script as it always was, with no sudo in front" $ do
        assertEqual "" ["bash", "-c"] (take 2 (Pair.remoteCommand (Pair.OnMember (Pair.memberOn pair Pair.A)) "true"))
        assertEqual "" ["bash", "-c"] (take 2 (Pair.remoteCommand (Pair.OnBouncer bouncer) "true"))
    , testCase "any other login has the whole script under one sudo that never prompts" $ do
        assertEqual "" ["sudo", "-n", "bash", "-c"] (take 4 (Pair.remoteCommand (Pair.OnMember (Pair.memberOn unprivileged Pair.A)) "true"))
        assertEqual "" ["sudo", "-n", "bash", "-c"] (take 4 (Pair.remoteCommand (Pair.OnMember (Pair.memberOn unprivileged Pair.B)) "true"))
        assertEqual "" ["sudo", "-n", "bash", "-c"] (take 4 (Pair.remoteCommand (Pair.OnBouncer unprivilegedBouncer) "true"))
    , testCase "the script is one word either way, and the same word" $ do
        let asRoot = Pair.remoteCommand (Pair.OnMember (Pair.memberOn pair Pair.A)) "echo 'it''s'; id -u"
            asOther = Pair.remoteCommand (Pair.OnMember (Pair.memberOn unprivileged Pair.A)) "echo 'it''s'; id -u"
        assertEqual "" 3 (length asRoot)
        assertEqual "" 5 (length asOther)
        assertEqual "" (drop 2 asRoot) (drop 4 asOther)
    , testCase "the locale is set inside the script, where sudo cannot reset it" $
        assertBool "" ("export LANG=C LC_ALL=C" `isInfixOf` last (Pair.remoteCommand (Pair.OnMember (Pair.memberOn unprivileged Pair.A)) "true"))
    , testCase "the login is that user's" $ do
        assertEqual "" "ops@10.0.0.1" (Pair.sshLogin (Pair.OnMember (Pair.memberOn unprivileged Pair.A)))
        assertEqual "" "ops@10.0.0.3" (Pair.sshLogin (Pair.OnBouncer unprivilegedBouncer))
    , testCase "who logs in changes no script: the privilege is the wrapper's" $ do
        assertBool "expected scripts to compare" (length (scriptsOf pair) > 15)
        assertEqual "" (scriptsOf pair) (scriptsOf unprivileged)
    ]
  where
    unprivilegedBouncer = bouncer{Pair.bouncer_ssh_user = "ops"}
    unprivileged =
        pair
            { Pair.pair_a = (Pair.pair_a pair){Pair.member_ssh_user = "ops"}
            , Pair.pair_b = (Pair.pair_b pair){Pair.member_ssh_user = "ops"}
            , Pair.pair_bouncers = [unprivilegedBouncer]
            }

-- every script this recipe can send to any machine, named for the
-- failure text
scriptsOf :: Pair.Pair -> [(String, String)]
scriptsOf p0 =
    concat
        [ [("probe " <> show side, Pair.probeScript (Pair.memberOn p side)) | side <- sides]
        , [("member " <> show side, Pair.memberScript p side) | side <- sides]
        , [("seed " <> show side, Pair.seedScript p side) | side <- sides]
        , [("bouncer setup", Pair.bouncerSetupScript p b) | b <- Pair.pair_bouncers p]
        , [("bouncer probe", Pair.bouncerProbeScript b) | b <- Pair.pair_bouncers p]
        , [ (show st, sc)
          | st <- steps
          , Right cs <- [Pair.stepCommand p st]
          , (_, sc) <- cs
          ]
        ]
  where
    p = p0{Pair.pair_seed = Just Pair.A, Pair.pair_reseed = Just Pair.A}
    sides = [Pair.A, Pair.B]
    steps =
        Pair.PauseBouncers
            : concat
                [ [Pair.StopMember s, Pair.Promote s, Pair.Rejoin s, Pair.StartMember s, Pair.Reseed s, Pair.RepointBouncers s]
                | s <- sides
                ]

sshHostTests :: [TestTree]
sshHostTests =
    [ testCase "ssh goes to the ssh address" $ do
        assertEqual "" "root@203.0.113.1" (Pair.sshLogin (Pair.OnMember (Pair.memberOn split Pair.A)))
        assertEqual "" "root@203.0.113.2" (Pair.sshLogin (Pair.OnMember (Pair.memberOn split Pair.B)))
    , testCase "and to member_host when none is declared" $ do
        assertEqual "" "10.0.0.1" (Pair.memberSshHost (Pair.memberOn pair Pair.A))
        assertEqual "" "root@10.0.0.1" (Pair.sshLogin (Pair.OnMember (Pair.memberOn pair Pair.A)))
    , testCase "a bouncer's login is unchanged" $
        assertEqual "" "root@10.0.0.3" (Pair.sshLogin (Pair.OnBouncer bouncer))
    , testCase "no rendered script contains an ssh address" $
        mapM_
            ( \(name, s) ->
                mapM_
                    (\addr -> assertBool (name <> " contains " <> addr) (not (addr `isInfixOf` s)))
                    ["203.0.113.1", "203.0.113.2"]
            )
            (scriptsOf split)
    , testCase "and every one of them is what the pair without ssh addresses renders" $ do
        assertBool "expected scripts to compare" (length (scriptsOf pair) > 15)
        assertEqual "" (scriptsOf pair) (scriptsOf split)
    , testCase "the scripts still name the peer by member_host" $ do
        assertBool "rejoin" (named "Rejoin A" "host=10.0.0.2")
        assertBool "hba" (named "member A" "10.0.0.2/32")
        assertBool "routing" (named "RepointBouncers B" "host=10.0.0.2")
    , testCase "a step addresses the member by the same name, wherever ssh goes" $
        case Pair.stepCommand split (Pair.StopMember Pair.A) of
            Right ((Pair.OnMember m, _) : _) -> do
                assertEqual "" "10.0.0.1" (Pair.member_host m)
                assertEqual "" "203.0.113.1" (Pair.memberSshHost m)
            _ -> assertFailure "expected a command on a member"
    , testCase "what a standby reports as its upstream is compared with member_host" $ do
        let decideFor p = Pair.nextStep p (streamingFrom "10.0.0.2" "0/5") (primaryAt "0/5") settled
        assertEqual "" Pair.Done (decideFor split)
        -- streaming from the ssh address would be somebody else's standby
        assertEqual
            ""
            (Pair.Rejoin Pair.A)
            (Pair.nextStep split (streamingFrom "203.0.113.2" "0/5") (primaryAt "0/5") settled)
    , testCase "a directive written before the field existed still parses" $
        case Aeson.fromJSON (dropSshHost (Aeson.toJSON (Pair.memberOn pair Pair.A))) of
            Aeson.Success m -> assertEqual "" (Pair.memberOn pair Pair.A) m
            Aeson.Error why -> assertFailure why
    ]
  where
    split =
        pair
            { Pair.pair_a = (Pair.pair_a pair){Pair.member_ssh_host = Just "203.0.113.1"}
            , Pair.pair_b = (Pair.pair_b pair){Pair.member_ssh_host = Just "203.0.113.2"}
            }
    named name needle = any (\(n, s) -> n == name && needle `isInfixOf` s) (scriptsOf split)
    dropSshHost (Aeson.Object o) = Aeson.Object (KeyMap.delete "member_ssh_host" o)
    dropSshHost v = v

-------------------------------------------------------------------------------

pair :: Pair.Pair
pair =
    Pair.Pair
        { Pair.pair_name = "app"
        , Pair.pair_a = member "10.0.0.1"
        , Pair.pair_b = member "10.0.0.2"
        , Pair.pair_primary = Pair.B
        , Pair.pair_seed = Nothing
        , Pair.pair_bouncers = [bouncer]
        , Pair.pair_may_discard = Nothing
        , Pair.pair_reseed = Nothing
        , Pair.pair_conn_security = Nothing
        , Pair.pair_keep_lost_member_slot = Nothing
        , Pair.pair_server_settings = Nothing
        , Pair.pair_start_at_boot = Nothing
        , Pair.pair_repl_role = "replicator"
        , Pair.pair_repl_passfile = "/etc/postgresql/repl.pgpass"
        , Pair.pair_rewind_role = "rewinder"
        , Pair.pair_rewind_passfile = "/etc/postgresql/rewind.pass"
        , Pair.pair_ssh_known_hosts = Nothing
        , Pair.pair_catch_up_seconds = 60
        }
  where
    member host = Pair.Member "root" host "main" 5432 Nothing Nothing

bouncer :: Pair.Bouncer
bouncer =
    Pair.Bouncer
        { Pair.bouncer_name = "bouncer-1"
        , Pair.bouncer_ssh_user = "root"
        , Pair.bouncer_ssh_host = "10.0.0.3"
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
        , Pair.bouncer_listen_port = 6432
        }

lsn :: Text -> Pair.Lsn
lsn t = maybe (error ("bad lsn in test: " <> Text.unpack t)) id (Pair.parseLsn t)

{- | Several databases of the pair behind one bouncer: one routing file, one
pause, one reload, and a probe that does not call the pair arrived until
every alias agrees.
-}
severalDatabasesTests :: [TestTree]
severalDatabasesTests =
    [ testCase "a directive written before the field existed still parses, as the one database it named" $
        case Aeson.fromJSON (dropMore (Aeson.toJSON bouncer)) of
            Aeson.Success b -> do
                assertEqual "" bouncer b
                assertEqual "" [Pair.RoutedDatabase "app" "app"] (Pair.routedDatabases b)
            Aeson.Error why -> assertFailure why
    , testCase "and one naming several round-trips" $
        case Aeson.fromJSON (Aeson.toJSON two) of
            Aeson.Success b -> assertEqual "" two b
            Aeson.Error why -> assertFailure why
    , testCase "the first database is the one the bouncer always had" $
        assertEqual
            ""
            [Pair.RoutedDatabase "app" "app", Pair.RoutedDatabase "jobs" "jobs_db"]
            (Pair.routedDatabases two)
    , testCase "the probe answers for every alias, in the order they are declared" $
        assertEqual
            ""
            [Pair.BouncerState (Just "10.0.0.2") False, Pair.BouncerState (Just "10.0.0.1") True]
            (Pair.parseBouncerStates two "name|host|port|database|paused\njobs|10.0.0.1|5432|jobs_db|1\napp|10.0.0.2|5432|app|0\npgbouncer|||pgbouncer|0\n")
    , -- which is what a database added to a bouncer already standing looks
      -- like: the routing file is the role node's, so it is the role node
      -- that has to notice
      testCase "an alias the bouncer does not know is going nowhere, whatever the others say" $
        assertEqual
            ""
            [Pair.BouncerState (Just "10.0.0.2") False, Pair.BouncerState Nothing False]
            (Pair.parseBouncerStates two "name|host|paused\napp|10.0.0.2|0\n")
    , testCase "arrived only once every alias is at the primary and none is held" $
        assertEqual "" Pair.Done (arrived [Pair.BouncerState (Just "10.0.0.2") False, Pair.BouncerState (Just "10.0.0.2") False])
    , testCase "one alias left at the old primary is a repoint, not an arrival" $
        assertEqual "" (Pair.RepointBouncers Pair.B) (arrived [Pair.BouncerState (Just "10.0.0.2") False, Pair.BouncerState (Just "10.0.0.1") False])
    , testCase "nor is one alias the bouncer has never heard of" $
        assertEqual "" (Pair.RepointBouncers Pair.B) (arrived [Pair.BouncerState (Just "10.0.0.2") False, Pair.BouncerState Nothing False])
    , testCase "nor one alias still held" $
        assertEqual "" (Pair.RepointBouncers Pair.B) (arrived [Pair.BouncerState (Just "10.0.0.2") False, Pair.BouncerState (Just "10.0.0.2") True])
    , -- the old primary is not stopped while any database still passes
      -- writes to it
      testCase "a switchover pauses until every alias is held" $ do
        assertEqual "" Pair.PauseBouncers (moving [Pair.BouncerState (Just "10.0.0.1") True, Pair.BouncerState (Just "10.0.0.1") False])
        assertEqual "" (Pair.StopMember Pair.A) (moving [Pair.BouncerState (Just "10.0.0.1") True, Pair.BouncerState (Just "10.0.0.1") True])
    , testCase "pausing holds every database, and checks each" $ do
        let s' = script Pair.PauseBouncers
        assertEqual "one command for the one bouncer" 1 (length (scripts Pair.PauseBouncers))
        assertBool s' ("PAUSE app" `isInfixOf` s')
        assertBool s' ("PAUSE jobs" `isInfixOf` s')
        assertBool s' ("-v want='app'" `isInfixOf` s')
        assertBool s' ("-v want='jobs'" `isInfixOf` s')
    , testCase "repointing writes every database into one file, reloads once, and resumes each" $ do
        let s' = script (Pair.RepointBouncers Pair.B)
        assertEqual "one command for the one bouncer" 1 (length (scripts (Pair.RepointBouncers Pair.B)))
        assertEqual "" 1 (count "[databases]" s')
        assertBool s' ("app = host=10.0.0.2 port=5432 dbname=app\njobs = host=10.0.0.2 port=5432 dbname=jobs_db\nSALMON_ROUTING" `isInfixOf` s')
        assertEqual "" 1 (count "'RELOAD'" s')
        assertBool s' ("RESUME app" `isInfixOf` s')
        assertBool s' ("RESUME jobs" `isInfixOf` s')
        -- nobody is let go before the bouncer has read where to send them
        assertBool s' (at "'RELOAD'" s' < at "RESUME app" s')
        assertBool s' (at "'RELOAD'" s' < at "RESUME jobs" s')
    , testCase "standing the bouncer up writes the same file, for the declared primary" $ do
        let s' = Pair.bouncerSetupScript several two
        assertBool s' ("[databases]\napp = host=10.0.0.2 port=5432 dbname=app\njobs = host=10.0.0.2 port=5432 dbname=jobs_db\nSALMON_ROUTING" `isInfixOf` s')
    , testCase "with one database, the scripts name nothing else" $ do
        let s' = concatMap snd (scriptsOf pair)
        assertBool s' (not ("jobs" `isInfixOf` s'))
    , testCase "a declaration with nothing wrong has no problems" $ do
        assertEqual "" [] (Pair.bouncerProblems pair)
        assertEqual "" [] (Pair.bouncerProblems several)
    , testCase "an alias routed twice is refused, since only one of the two could ever be observed" $
        assertEqual
            ""
            ["bouncer bouncer-1: the database app is routed more than once"]
            (Pair.bouncerProblems pair{Pair.pair_bouncers = [bouncer{Pair.bouncer_more_databases = Just [Pair.RoutedDatabase "app" "other"]}]})
    , testCase "and so is a name that a routing file or a shell would read as something else" $
        assertEqual
            ""
            2
            (length (Pair.bouncerProblems pair{Pair.pair_bouncers = [bouncer{Pair.bouncer_more_databases = Just [Pair.RoutedDatabase "jobs; RESUME" "x y"]}]}))
    ]
  where
    two = bouncer{Pair.bouncer_more_databases = Just [Pair.RoutedDatabase "jobs" "jobs_db"]}
    several = pair{Pair.pair_bouncers = [two]}
    -- the primary is where it is declared, and its peer streams from it
    arrived = Pair.nextStep several (streamingFrom "10.0.0.2" "0/5") (primaryAt "0/5")
    -- the primary is still on A, and B is declared
    moving = Pair.nextStep several (primaryAt "0/5") (streamingFrom "10.0.0.1" "0/5")
    scripts st = case Pair.stepCommand several st of
        Right cs -> map snd cs
        Left why -> error ("expected a command for " <> show st <> ": " <> Text.unpack why)
    script = concat . scripts
    dropMore (Aeson.Object o) = Aeson.Object (KeyMap.delete "bouncer_more_databases" o)
    dropMore v = v
    count needle hay = length (filter (isPrefixOf needle) (tails' hay))
    at needle hay = length (takeWhile (not . isPrefixOf needle) (tails' hay))
    tails' [] = [[]]
    tails' xs@(_ : rest) = xs : tails' rest

loginRetryTests :: [TestTree]
loginRetryTests =
    [ testCase "absent: no line in the ini, the notes and the directive as they were; set: one line after default_pool_size and nothing else changed" $ do
        let without = Pair.bouncerSetupScript pair bouncer
            with = Pair.bouncerSetupScript pair retrying
        assertBool without (not ("server_login_retry" `isInfixOf` without))
        assertEqual "" (Text.unpack (Text.replace "default_pool_size = 20\n" "default_pool_size = 20\nserver_login_retry = 2\n" (Text.pack without))) with
    , testCase "the notes gain a line only when it is set, so serve rewrites the ini when it changes" $ do
        assertEqual "" (notesOf bouncer <> ["server_login_retry 2 s"]) (notesOf retrying)
        assertBool "" (notesOf retrying /= notesOf retrying{Pair.bouncer_server_login_retry = Just 3})
    , testCase "the directive: no key when absent, read back when set" $ do
        case Aeson.toJSON bouncer of
            Aeson.Object o -> assertBool "no key" (not (KeyMap.member "bouncer_server_login_retry" o))
            v -> assertFailure (show v)
        assertEqual "" (Aeson.Success retrying) (Aeson.fromJSON (Aeson.toJSON retrying))
        assertEqual "" (Aeson.Success bouncer) (Aeson.fromJSON (Aeson.toJSON bouncer))
    , testCase "a value that is not positive is refused" $ do
        assertEqual "" [] (Pair.bouncerProblems (withBouncer retrying))
        assertEqual "" ["bouncer bouncer-1: server_login_retry 0 is not positive"] (Pair.bouncerProblems (withBouncer bouncer{Pair.bouncer_server_login_retry = Just 0}))
    ]
  where
    retrying = bouncer{Pair.bouncer_server_login_retry = Just 2}
    withBouncer b = pair{Pair.pair_bouncers = [b]}
    notesOf b = maybe [] (\a -> a.extension.notes) (opAct (Pair.bouncerSetup silent pair b))

-- | A standby streaming from the machine it should be streaming from.
poolTests :: [TestTree]
poolTests =
    [ testCase "a bouncer that declares neither writes the ini it always did" $ do
        let s' = Pair.bouncerSetupScript pair bouncer
        assertBool s' ("max_client_conn = 200\ndefault_pool_size = 20\n" `isInfixOf` s')
    , testCase "and its node's notes are the ones it always had, so serve sees no change" $
        assertEqual
            ""
            [ "clients reach app on port 6432"
            , "routing is /etc/pgbouncer/routing.ini, which the role node owns"
            ]
            (notesOf bouncer)
    , testCase "a declared pool size and client limit reach the ini" $ do
        let s' = Pair.bouncerSetupScript pair sized
        assertBool s' ("max_client_conn = 500\ndefault_pool_size = 50\n" `isInfixOf` s')
        assertBool s' (not ("default_pool_size = 20" `isInfixOf` s'))
    , testCase "one declared alone keeps the other's default" $ do
        let s' = Pair.bouncerSetupScript pair bouncer{Pair.bouncer_default_pool_size = Just 5}
        assertBool s' ("max_client_conn = 200\ndefault_pool_size = 5\n" `isInfixOf` s')
    , testCase "declared values show in the notes, so changing them changes the representative" $ do
        assertBool "" ("pool: default_pool_size 50, max_client_conn 500" `elem` notesOf sized)
        assertBool "" (notesOf sized /= notesOf sized{Pair.bouncer_default_pool_size = Just 51})
    , testCase "sensible values are no problem" $
        assertEqual "" [] (Pair.bouncerProblems (withBouncer sized))
    , testCase "a count that is not positive is refused" $
        assertEqual
            ""
            [ "bouncer bouncer-1: default_pool_size 0 is not positive"
            , "bouncer bouncer-1: max_client_conn -1 is not positive"
            ]
            (Pair.bouncerProblems (withBouncer bouncer{Pair.bouncer_default_pool_size = Just 0, Pair.bouncer_max_client_conn = Just (-1)}))
    , testCase "a pool larger than the clients allowed in is refused, against the default limit too" $ do
        assertEqual
            ""
            ["bouncer bouncer-1: default_pool_size 300 is above max_client_conn 200"]
            (Pair.bouncerProblems (withBouncer bouncer{Pair.bouncer_default_pool_size = Just 300}))
        assertEqual
            ""
            ["bouncer bouncer-1: default_pool_size 20 is above max_client_conn 10"]
            (Pair.bouncerProblems (withBouncer bouncer{Pair.bouncer_max_client_conn = Just 10}))
    , testCase "a directive without the fields reads as the defaults" $ do
        let stripped = case Aeson.toJSON bouncer of
                Aeson.Object o -> Aeson.Object (KeyMap.delete "bouncer_default_pool_size" (KeyMap.delete "bouncer_max_client_conn" o))
                v -> v
        assertEqual "" (Aeson.Success bouncer) (Aeson.fromJSON stripped)
    , testCase "a directive with them reads them" $
        assertEqual "" (Aeson.Success sized) (Aeson.fromJSON (Aeson.toJSON sized))
    ]
  where
    sized = bouncer{Pair.bouncer_default_pool_size = Just 50, Pair.bouncer_max_client_conn = Just 500}
    withBouncer b = pair{Pair.pair_bouncers = [b]}
    notesOf b = maybe [] (\a -> a.extension.notes) (opAct (Pair.bouncerSetup silent pair b))

streamingFrom :: Text -> Text -> Pair.Observed
streamingFrom host at = Pair.Standby "7000" 1 (Just host) (Just host) (lsn at) (lsn at)

{- | A standby pointed at a machine it is not connected to: a partition, a
standby still starting, a primary that was promoted a second ago. The
configuration is the same as 'streamingFrom''s -- only the connection is
missing, and only one of the two fields says so.
-}
pointedAt :: Text -> Text -> Pair.Observed
pointedAt host at = Pair.Standby "7000" 1 Nothing (Just host) (lsn at) (lsn at)

primaryAt :: Text -> Pair.Observed
primaryAt at = Pair.Primary "7000" 1 (lsn at) [(oldSlot (Pair.slotNameFor pair Pair.A) "reserved")]

-- | A slot as a probe from before the retained bytes reports it: a name and a status.
oldSlot :: Text -> Text -> Pair.Slot
oldSlot n st = Pair.Slot n st Nothing Nothing

-- | A primary whose slot for the peer has fallen off the end of the budget.
primaryWithLostSlot :: Text -> Pair.Observed
primaryWithLostSlot at = Pair.Primary "7000" 1 (lsn at) [(oldSlot (Pair.slotNameFor pair Pair.A) "lost")]

-- | A cluster that was shut down: its last checkpoint is the end of its WAL.
stoppedAt :: Text -> Pair.Observed
stoppedAt at = Pair.Stopped "7000" 1 (lsn at) True False

-- | A standby that was shut down: started, it comes back in recovery.
stoppedStandbyAt :: Text -> Pair.Observed
stoppedStandbyAt at = Pair.Stopped "7000" 1 (lsn at) True True

-- | A standby whose machine died: no clean stop, and standby.signal there.
crashedStandbyAt :: Text -> Pair.Observed
crashedStandbyAt at = Pair.Stopped "7000" 1 (lsn at) False True

{- | A cluster that stopped without shutting down. The position is the same
field, and it no longer means the same thing: there may be any amount of WAL
after it that nothing on disk records.
-}
crashedAt :: Text -> Pair.Observed
crashedAt at = Pair.Stopped "7000" 1 (lsn at) False False

-- | Bouncers doing what they should: pointed at B, nobody held.
settled :: [Pair.BouncerState]
settled = [Pair.BouncerState (Just "10.0.0.2") False]

paused :: [Pair.BouncerState]
paused = [Pair.BouncerState (Just "10.0.0.1") True]

atOldPrimary :: [Pair.BouncerState]
atOldPrimary = [Pair.BouncerState (Just "10.0.0.1") False]

step :: Pair.Observed -> Pair.Observed -> [Pair.BouncerState] -> Pair.Step
step = Pair.nextStep pair

-------------------------------------------------------------------------------

{- | The member node is the one that says nothing about roles: both machines
get the same declaration, and which of them is the primary is somebody
else's sentence.
-}
memberTests :: [TestTree]
memberTests =
    [ testCase "it configures a machine to be either half of the pair" $ do
        let s' = Pair.memberScript pair Pair.A
        mapM_
            (\k -> assertBool (k <> " missing") (k `isInfixOf` s'))
            ["wal_level", "wal_log_hints", "max_slot_wal_keep_size", "max_wal_senders"]
    , -- without these the peer cannot stream from it, whichever way round
      -- the pair ends up
      testCase "and to accept the peer, in both of the ways the peer arrives" $ do
        let s' = Pair.memberScript pair Pair.A
        assertBool s' ("host replication replicator 10.0.0.2/32 md5" `isInfixOf` s')
        assertBool s' ("host all rewinder 10.0.0.2/32 md5" `isInfixOf` s')
        assertBool s' ("grep -qxF" `isInfixOf` s')
    , testCase "the roles are made where roles can be made, and reach the other machine as rows" $ do
        let s' = Pair.memberScript pair Pair.A
        assertBool s' ("pg_is_in_recovery()" `isInfixOf` s')
        assertBool s' ("CREATE ROLE replicator REPLICATION LOGIN" `isInfixOf` s')
        assertBool s' ("CREATE ROLE rewinder LOGIN" `isInfixOf` s')
        assertBool s' ("pg_read_binary_file(text, bigint, bigint, boolean) TO rewinder" `isInfixOf` s')
    , -- a password on a command line is a password in ps
      testCase "a password is read on the machine and fed in on stdin, never written here" $ do
        let s' = Pair.memberScript pair Pair.A
        assertBool s' ("<<PAIR_SQL" `isInfixOf` s')
        assertBool s' ("$replpw" `isInfixOf` s')
        assertBool s' (not ("PASSWORD 'hunter" `isInfixOf` s'))
        assertBool s' (at "replpw=$(" s' < at "PASSWORD" s')
    , testCase "a setting that needs a restart gets one, and nothing else does" $ do
        let s' = Pair.memberScript pair Pair.A
        assertBool s' ("pg_settings WHERE pending_restart" `isInfixOf` s')
        assertBool s' ("pg_reload_conf()" `isInfixOf` s')
    , -- the whole reason this node exists as one node rather than two
      testCase "and it says nothing at all about which side is the primary" $ do
        let s' = Pair.memberScript pair Pair.A <> Pair.memberScript pair Pair.B
        mapM_
            (\w -> assertBool (w <> " has no business in a member's script") (not (w `isInfixOf` s')))
            ["pg_promote", "standby.signal", "pg_rewind", "standby"]
    , -- a machine that died as the primary must not boot as one after a
      -- failover: the cluster is made manual before anything needs the
      -- server, so that it is done on a member whose cluster is stopped too.
      testCase "its cluster is not started at boot: start.conf says manual, before the first psql" $ do
        let s' = Pair.memberScript pair Pair.A
        assertBool s' ("startconf=/etc/postgresql/$version/main/start.conf" `isInfixOf` s')
        assertBool s' ("grep -qx manual \"$startconf\" 2>/dev/null || printf" `isInfixOf` s')
        assertBool s' (" manual > \"$startconf\"" `isInfixOf` s')
        assertBool s' (at "startconf=" s' < at "sudo -u postgres psql" s')
        assertBool "" ("not started at boot: the role node starts it (start.conf manual)" `elem` memberNotes pair)
    , -- it does read primary_conninfo, on whichever machine is in recovery
      -- when it runs, to keep that connection as secure as the pair says:
      -- which is a question it asks the machine, not the declaration.
      testCase "nor does the declared primary change a word of it" $
        mapM_
            ( \side ->
                assertEqual
                    ""
                    (Pair.memberScript pair{Pair.pair_primary = Pair.A} side)
                    (Pair.memberScript pair{Pair.pair_primary = Pair.B} side)
            )
            [Pair.A, Pair.B]
    ]
  where
    memberNotes p = maybe [] (\a -> a.extension.notes) (opAct (Pair.member silent p Pair.A))
    at needle hay = length (takeWhile (not . isPrefixOf needle) (tails' hay))
    tails' [] = [[]]
    tails' xs@(_ : rest) = xs : tails' rest

{- | A slot name is derived, never declared, so that a member that rejoins
computes the same one the member it rejoins would.
-}
slotNameTests :: [TestTree]
slotNameTests =
    [ testCase "one per side, since both of them are somebody's standby eventually" $ do
        assertEqual "" "salmon_pair_app_a" (Pair.slotNameFor pair Pair.A)
        assertEqual "" "salmon_pair_app_b" (Pair.slotNameFor pair Pair.B)
    , -- a pair is named by whoever declares it; a slot name is Postgres's to
      -- accept, and it accepts rather less.
      testCase "anything Postgres will not take becomes an underscore" $
        assertEqual
            ""
            "salmon_pair_orders_eu_west_a"
            (Pair.slotNameFor pair{Pair.pair_name = "Orders-EU.west"} Pair.A)
    , testCase "and the whole thing fits in the 63 characters Postgres allows" $
        assertBool "" (Text.length (Pair.slotNameFor pair{Pair.pair_name = Text.replicate 200 "x"} Pair.B) <= 63)
    ]

{- | @SHOW DATABASES@ has grown columns between pgbouncer versions, so the
answer is read by column name rather than by counting.
-}
bouncerTests :: [TestTree]
bouncerTests =
    [ testCase "where it is sending clients, and that it is not holding them" $
        assertEqual
            ""
            (Pair.BouncerState (Just "10.0.0.2") False)
            (Pair.parseBouncerState bouncer "name|host|port|database|paused|disabled\napp|10.0.0.2|5432|app|0|0\npgbouncer|||pgbouncer|0|0\n")
    , testCase "holding them" $
        assertEqual
            ""
            (Pair.BouncerState (Just "10.0.0.1") True)
            (Pair.parseBouncerState bouncer "name|host|port|database|paused|disabled\napp|10.0.0.1|5432|app|1|0\n")
    , -- the columns moved, and nothing read the wrong one
      testCase "in whatever order the columns come in" $
        assertEqual
            ""
            (Pair.BouncerState (Just "10.0.0.2") True)
            (Pair.parseBouncerState bouncer "paused|pool_mode|host|name|port\n1|transaction|10.0.0.2|app|5432\n")
    , testCase "another database's row is not this pair's answer" $
        assertEqual
            ""
            (Pair.BouncerState Nothing False)
            (Pair.parseBouncerState bouncer "name|host|paused\nsomething_else|10.0.0.9|1\n")
    , testCase "and nothing readable at all is not an arrival" $
        assertEqual "" (Pair.BouncerState Nothing False) (Pair.parseBouncerState bouncer "psql: could not connect\n")
    ]

lsnTests :: [TestTree]
lsnTests =
    [ testCase "positions are compared as numbers, not as text" $
        assertBool "" (lsn "0/9000000" < lsn "1/1000000")
    , testCase "the low half is hexadecimal" $
        assertBool "" (lsn "0/A000000" > lsn "0/9FFFFFF")
    , testCase "equal positions compare equal" $
        assertEqual "" (lsn "2/3000028") (lsn "2/3000028")
    , testCase "anything else is not a position" $ do
        assertEqual "" Nothing (Pair.parseLsn "")
        assertEqual "" Nothing (Pair.parseLsn "0")
        assertEqual "" Nothing (Pair.parseLsn "0/zzz")
    ]

observedTests :: [TestTree]
observedTests =
    [ testCase "a primary" $
        assertEqual
            ""
            (Pair.Primary "7412" 3 (lsn "0/3000028") [])
            (Pair.parseObserved "status=running\nsysid=7412\ntimeline=3\nin_recovery=f\nlsn=0/3000028\nreplayed=\nupstream=\nconfigured=\n")
    , -- the one field that is a list: a machine may hold several slots, and
      -- what matters is what each one's WAL is still worth.
      testCase "a primary, with the slots it holds" $
        assertEqual
            ""
            (Pair.Primary "7412" 3 (lsn "0/3000028") [(oldSlot "salmon_pair_app_a" "lost"), (oldSlot "other" "reserved")])
            (Pair.parseObserved "status=running\nsysid=7412\ntimeline=3\nin_recovery=f\nlsn=0/3000028\nreplayed=\nupstream=\nconfigured=\nslot=salmon_pair_app_a:lost\nslot=other:reserved\n")
    , testCase "a standby, with where it streams from" $
        assertEqual
            ""
            (Pair.Standby "7412" 3 (Just "10.0.0.1") (Just "10.0.0.1") (lsn "0/4000000") (lsn "0/3FFFFFF"))
            (Pair.parseObserved "status=running\nsysid=7412\ntimeline=3\nin_recovery=t\nlsn=0/4000000\nreplayed=0/3FFFFFF\nupstream=10.0.0.1\nconfigured=10.0.0.1\n")
    , -- the partition's shape: told where to stream from, connected to nobody
      testCase "a standby that is pointed somewhere and connected to nobody" $
        assertEqual
            ""
            (Pair.Standby "7412" 3 Nothing (Just "10.0.0.1") (lsn "0/4000000") (lsn "0/4000000"))
            (Pair.parseObserved "status=running\nsysid=7412\ntimeline=3\nin_recovery=t\nlsn=0/4000000\nreplayed=\nupstream=\nconfigured=10.0.0.1\n")
    , testCase "a standby streaming from nowhere" $
        assertEqual
            ""
            (Pair.Standby "7412" 3 Nothing Nothing (lsn "0/4000000") (lsn "0/4000000"))
            (Pair.parseObserved "status=running\nsysid=7412\ntimeline=3\nin_recovery=t\nlsn=0/4000000\nreplayed=\nupstream=\nconfigured=\n")
    , testCase "a stopped cluster, read off pg_controldata" $
        assertEqual
            ""
            (Pair.Stopped "7412" 3 (lsn "0/2000060") True False)
            (Pair.parseObserved "status=stopped\nsysid=7412\nstate=shut down\ncheckpoint=0/2000060\ntimeline=3\nmin_recovery=0/0\n")
    , testCase "a stopped standby replayed past its last checkpoint" $
        assertEqual
            ""
            (Pair.Stopped "7412" 3 (lsn "0/4000000") True False)
            (Pair.parseObserved "status=stopped\nsysid=7412\nstate=shut down in recovery\ncheckpoint=0/2000060\ntimeline=3\nmin_recovery=0/4000000\n")
    , -- "in production" on a cluster that is not running is a crash.
      testCase "a cluster that stopped without shutting down" $
        assertEqual
            ""
            (Pair.Stopped "7412" 3 (lsn "0/2000060") False False)
            (Pair.parseObserved "status=stopped\nsysid=7412\nstate=in production\ncheckpoint=0/2000060\ntimeline=3\nmin_recovery=0/0\n")
    , -- an old pg_controldata, a translated one, a field that moved: none of
      -- them is a reason to believe a cluster shut down cleanly.
      testCase "a cluster state nobody recognises is not a clean stop" $
        assertEqual
            ""
            (Pair.Stopped "7412" 3 (lsn "0/2000060") False False)
            (Pair.parseObserved "status=stopped\nsysid=7412\ncheckpoint=0/2000060\ntimeline=3\n")
    , testCase "a crashed standby: its data directory still holds standby.signal" $
        assertEqual
            ""
            (Pair.Stopped "7412" 3 (lsn "0/4000000") False True)
            (Pair.parseObserved "status=stopped\nsysid=7412\nstate=in archive recovery\ncheckpoint=0/2000060\ntimeline=3\nmin_recovery=0/4000000\nstandby_signal=t\n")
    , testCase "anything but t is no standby.signal: the reading that starts nothing on its own" $
        mapM_
            ( \v ->
                assertEqual
                    v
                    (Pair.Stopped "7412" 3 (lsn "0/2000060") False False)
                    (Pair.parseObserved (Text.pack ("status=stopped\nsysid=7412\nstate=in production\ncheckpoint=0/2000060\ntimeline=3\n" <> v)))
            )
            ["standby_signal=f\n", "standby_signal=\n", "standby_signal=yes\n", ""]
    , testCase "no cluster there at all" $
        assertEqual "" Pair.Absent (Pair.parseObserved "status=absent\n")
    , -- half an answer is not an answer: acting on it is acting on a guess.
      testCase "a truncated answer is not a state" $ do
        assertBool "" (unreachable (Pair.parseObserved "status=running\nsysid=7412\n"))
        assertBool "" (unreachable (Pair.parseObserved "status=stopped\nsysid=7412\n"))
        assertBool "" (unreachable (Pair.parseObserved ""))
        assertBool "" (unreachable (Pair.parseObserved "ssh: connect to host 10.0.0.1 port 22: No route to host"))
    ]
  where
    unreachable (Pair.Unreachable _) = True
    unreachable _ = False

probeTests :: [TestTree]
probeTests =
    [ testCase "asks a running cluster, reads a stopped one off disk" $ do
        assertBool script ("pg_is_in_recovery()" `isInfixOf` script)
        assertBool script ("pg_controldata" `isInfixOf` script)
    , testCase "a running cluster reports every field the parser needs" $
        mapM_ (\k -> assertBool (k <> " missing from the probe") ((k <> "=") `isInfixOf` script)) ["sysid", "timeline", "in_recovery", "lsn", "replayed", "upstream", "configured", "slot"]
    , testCase "a stopped cluster reports what the promotion turns on" $
        mapM_ (\k -> assertBool (k <> " missing from the probe") ((k <> "=") `isInfixOf` script)) ["checkpoint", "state", "min_recovery", "standby_signal"]
    , -- the standby whose primary is gone has received nothing this
      -- session, and that is the one whose position decides a failover.
      testCase "a standby's position falls back on what it replayed" $ do
        assertBool script ("GREATEST" `isInfixOf` script)
        assertBool script ("pg_last_wal_replay_lsn" `isInfixOf` script)
    , testCase "it reads, and never writes" $
        mapM_ (\verb -> assertBool (verb <> " has no business in a probe") (not (verb `isInfixOf` script))) ["rm ", "promote", "pg_rewind", "DROP", "pg_ctlcluster \"$version\" main stop"]
    ]
  where
    script = Pair.probeScript (Pair.pair_b pair)

-------------------------------------------------------------------------------

stepTests :: [TestTree]
stepTests =
    [ testCase "B primary, A streaming from it, clients on B: nothing to do" $
        assertEqual "" Pair.Done (step (streamingFrom "10.0.0.2" "0/5000000") (primaryAt "0/5000000") settled)
    , testCase "arrived, but the clients are still held: let them go first" $
        assertEqual "" (Pair.RepointBouncers Pair.B) (step (streamingFrom "10.0.0.2" "0/5") (primaryAt "0/5") paused)
    , testCase "arrived, but the clients are still sent to the old primary" $
        assertEqual "" (Pair.RepointBouncers Pair.B) (step (streamingFrom "10.0.0.2" "0/5") (primaryAt "0/5") atOldPrimary)
    , -- a partition, and the single most tempting moment to do damage: the
      -- peer looks exactly like a standby that belongs to somebody else.
      testCase "the peer is pointed at us but not streaming: wait, do not rewind it" $
        assertEqual "" (Pair.AwaitStreaming Pair.A) (step (pointedAt "10.0.0.2" "0/5") (primaryAt "0/5") settled)
    , -- a lost slot is WAL that has been recycled: there is nothing left to
      -- stream, so waiting is not a plan and rewinding is not a fix.
      testCase "the peer's slot is lost: say so, and wait for nobody" $
        assertBool "" (degraded (step (pointedAt "10.0.0.2" "0/5") (primaryWithLostSlot "0/5") settled))
    , testCase "the peer is stopped and its slot is lost: do not rewind it either" $
        assertBool "" (degraded (step (stoppedAt "0/4") (primaryWithLostSlot "0/5") settled))
    , testCase "somebody else's lost slot is not this pair's business" $
        assertEqual
            ""
            (Pair.Rejoin Pair.A)
            (step (stoppedAt "0/4") (Pair.Primary "7000" 1 (lsn "0/5") [(oldSlot "somebody_elses" "lost")]) settled)
    , testCase "the peer streams from the wrong machine: rejoin it" $
        assertEqual "" (Pair.Rejoin Pair.A) (step (streamingFrom "10.0.0.9" "0/5") (primaryAt "0/5") settled)
    , testCase "the peer streams from nobody: rejoin it" $
        assertEqual "" (Pair.Rejoin Pair.A) (step (Pair.Standby "7000" 1 Nothing Nothing (lsn "0/5") (lsn "0/5")) (primaryAt "0/5") settled)
    , testCase "the peer is stopped: rejoin it" $ do
        assertEqual "" (Pair.Rejoin Pair.A) (step (stoppedAt "0/4") (primaryAt "0/5") settled)
        assertEqual "" (Pair.Rejoin Pair.A) (step (stoppedStandbyAt "0/4") (primaryAt "0/5") settled)
    , -- its machine died or lost power and came back with the cluster
      -- stopped (start.conf manual). Started, it is a standby; rewound, it
      -- would first need a single-user crash recovery, which refuses one.
      testCase "the peer is a standby that crashed: start it, it comes back in recovery" $
        assertEqual "" (Pair.StartMember Pair.A) (step (crashedStandbyAt "0/4") (primaryAt "0/5") settled)
    , -- the machine that died before the failover, back: what it wrote
      -- after the fork goes in a rewind, and only the operator can say so.
      testCase "the peer crashed while a primary: left stopped until its writes are declared expendable" $ do
        case step (crashedAt "0/4") (primaryAt "0/5") settled of
            Pair.Degraded why -> assertBool (Text.unpack why) ("pair_may_discard names A" `Text.isInfixOf` why)
            other -> assertFailure (show other)
        assertEqual "" (Pair.Rejoin Pair.A) (Pair.nextStep pair{Pair.pair_may_discard = Just Pair.A} (crashedAt "0/4") (primaryAt "0/5") settled)
        -- declared for the other side, it is still this side's writes
        assertBool "" (degraded (Pair.nextStep pair{Pair.pair_may_discard = Just Pair.B} (crashedAt "0/4") (primaryAt "0/5") settled))
    , testCase "the peer crashed while a primary and its slot is lost: the lost slot is what is said" $
        case step (crashedAt "0/4") (primaryWithLostSlot "0/5") settled of
            Pair.Degraded why -> assertBool (Text.unpack why) ("pair_reseed" `Text.isInfixOf` why)
            other -> assertFailure (show other)
    , testCase "the peer is unreachable: serve, and say the pair is one machine short" $
        assertBool "" (degraded (step (Pair.Unreachable "no route to host") (primaryAt "0/5") settled))
    , testCase "the peer has no cluster: seeding is not this node's job" $
        assertBool "" (degraded (step Pair.Absent (primaryAt "0/5") settled))
    , testCase "two primaries, nothing said: refuse" $
        assertBool "" (refuses (step (primaryAt "0/6") (primaryAt "0/5") settled))
    , testCase "two primaries, and the operator accepted losing A's writes" $
        assertEqual
            ""
            (Pair.StopMember Pair.A)
            (Pair.nextStep pair{Pair.pair_may_discard = Just Pair.A} (primaryAt "0/6") (primaryAt "0/5") settled)
    , -- the bouncers are never pointed while two primaries run: sending the
      -- clients to the declared one would pick a side of a split brain for
      -- the operator, and the clients already on the peer keep writing there.
      testCase "two primaries and the clients not on the declared one: refuse, do not repoint" $
        mapM_
            ( \bs -> do
                assertBool (show bs) (refuses (step (primaryAt "0/6") (primaryAt "0/5") bs))
                assertBool (show bs) (refuses (Pair.nextStep pair{Pair.pair_primary = Pair.A} (primaryAt "0/6") (primaryAt "0/5") bs))
            )
            [atOldPrimary, paused, settled <> atOldPrimary, [Pair.BouncerState Nothing False]]
    , testCase "two primaries, A's writes expendable, clients still on A: stop A before any repoint" $ do
        assertEqual "" (Pair.StopMember Pair.A) (Pair.nextStep pair{Pair.pair_may_discard = Just Pair.A} (primaryAt "0/6") (primaryAt "0/5") atOldPrimary)
        assertEqual "" (Pair.StopMember Pair.A) (Pair.nextStep pair{Pair.pair_may_discard = Just Pair.A} (primaryAt "0/6") (primaryAt "0/5") paused)
        -- and once A has stopped, the clients follow B
        assertEqual "" (Pair.RepointBouncers Pair.B) (Pair.nextStep pair{Pair.pair_may_discard = Just Pair.A} (stoppedAt "0/6") (primaryAt "0/5") atOldPrimary)
    , testProperty "two primaries never repoint a bouncer, whatever the bouncers are doing" $
        forAll (listOf genBouncerState) $ \bs ->
            all
                (\st -> st /= Pair.RepointBouncers Pair.A && st /= Pair.RepointBouncers Pair.B)
                [ Pair.nextStep pair{Pair.pair_primary = side, Pair.pair_may_discard = discard} (primaryAt "0/6") (primaryAt "0/5") bs
                | side <- [Pair.A, Pair.B]
                , discard <- [Nothing, Just (Pair.other side)]
                ]
    , -- the ordinary switchover, step by step
      testCase "switchover: hold the clients before stopping anything" $
        assertEqual "" Pair.PauseBouncers (step (primaryAt "0/5") (streamingFrom "10.0.0.1" "0/5") atOldPrimary)
    , -- the old rule stopped the primary whatever the standby was doing,
      -- which during a partition strands every record it had not got.
      testCase "switchover: the standby is not streaming, so do not stop the primary" $
        assertEqual "" (Pair.AwaitStreaming Pair.B) (step (primaryAt "0/5") (pointedAt "10.0.0.1" "0/5") atOldPrimary)
    , testCase "switchover: clients held, so stop the old primary cleanly" $
        assertEqual "" (Pair.StopMember Pair.A) (step (primaryAt "0/5") (streamingFrom "10.0.0.1" "0/5") paused)
    , testCase "switchover: the old primary stopped and the new one has its last checkpoint" $
        assertEqual "" (Pair.Promote Pair.B) (step (stoppedAt "0/5000060") (streamingFrom "10.0.0.1" "0/5000060") paused)
    , -- a crash is the case the checkpoint comparison cannot see: the peer
      -- may have written and acknowledged anything at all after it.
      testCase "failover: the peer crashed, so its checkpoint proves nothing" $
        assertBool "" (refuses (step (crashedAt "0/5000060") (streamingFrom "10.0.0.1" "0/5000060") paused))
    , testCase "failover: the peer crashed, and its writes are declared expendable" $
        assertEqual
            ""
            (Pair.Promote Pair.B)
            (Pair.nextStep pair{Pair.pair_may_discard = Just Pair.A} (crashedAt "0/5000060") (streamingFrom "10.0.0.1" "0/5000060") paused)
    , -- with the flag, waiting for a machine that will send nothing more is
      -- only a slower way to reach the same place.
      testCase "failover: expendable writes are not waited for" $
        assertEqual
            ""
            (Pair.Promote Pair.B)
            (Pair.nextStep pair{Pair.pair_may_discard = Just Pair.A} (stoppedAt "0/5000060") (streamingFrom "10.0.0.1" "0/4000000") paused)
    , -- both stopped, the declared one behind, and nothing left to stream
      -- from: waiting is a slower way of failing, so start the machine that
      -- holds the records and let the standby catch up from it.
      testCase "the declared primary is behind a stopped peer: start the peer, do not wait" $
        assertEqual
            ""
            (Pair.StartMember Pair.A)
            (step (stoppedAt "0/5000060") (Pair.Standby "7000" 1 Nothing (Just "10.0.0.1") (lsn "0/4000000") (lsn "0/4000000")) paused)
    , testCase "switchover: not caught up yet, so wait rather than lose the tail" $
        assertEqual
            ""
            (Pair.AwaitCatchUp Pair.B (lsn "0/5000060"))
            (step (stoppedAt "0/5000060") (streamingFrom "10.0.0.1" "0/4000000") paused)
    , testCase "failover: the peer cannot be confirmed stopped, so refuse" $
        assertBool "" (refuses (step (Pair.Unreachable "timed out") (streamingFrom "10.0.0.1" "0/5") atOldPrimary))
    , testCase "failover: with the writes declared expendable, hold the clients first" $
        assertEqual
            ""
            Pair.PauseBouncers
            (Pair.nextStep pair{Pair.pair_may_discard = Just Pair.A} (Pair.Unreachable "timed out") (streamingFrom "10.0.0.1" "0/5") atOldPrimary)
    , testCase "failover: clients held, promote" $
        assertEqual
            ""
            (Pair.Promote Pair.B)
            (Pair.nextStep pair{Pair.pair_may_discard = Just Pair.A} (Pair.Unreachable "timed out") (streamingFrom "10.0.0.1" "0/5") paused)
    , testCase "two standbys: promote the declared one, it is not behind" $
        assertEqual "" (Pair.Promote Pair.B) (step (streamingFrom "10.0.0.9" "0/4") (streamingFrom "10.0.0.9" "0/5") paused)
    , testCase "two standbys, and the peer is ahead: refuse rather than lose its tail" $
        assertBool "" (refuses (step (streamingFrom "10.0.0.9" "0/6") (streamingFrom "10.0.0.9" "0/5") paused))
    , testCase "both stopped: start the declared primary first" $
        assertEqual "" (Pair.StartMember Pair.B) (step (stoppedAt "0/5") (stoppedAt "0/5") paused)
    , testCase "the declared primary is a stopped standby while the peer serves: start it" $
        assertEqual "" (Pair.StartMember Pair.B) (step (primaryAt "0/5") (stoppedStandbyAt "0/4") atOldPrimary)
    , -- the machine that died before a failover, back with its cluster
      -- stopped, and declared primary again before it rejoined: starting it
      -- is salmon making a second primary.
      testCase "the declared primary would start as a primary while the peer serves as one: refuse" $ do
        assertBool "clean" (refuses (step (primaryAt "0/5") (stoppedAt "0/4") atOldPrimary))
        assertBool "crashed" (refuses (step (primaryAt "0/5") (crashedAt "0/4") atOldPrimary))
        case step (primaryAt "0/5") (crashedAt "0/4") atOldPrimary of
            Pair.Refuse why -> assertBool (Text.unpack why) ("two primaries" `Text.isInfixOf` why)
            other -> assertFailure (show other)
    , testCase "... unless the peer's writes are declared expendable" $
        assertEqual "" (Pair.StartMember Pair.B) (Pair.nextStep pair{Pair.pair_may_discard = Just Pair.A} (primaryAt "0/5") (crashedAt "0/4") atOldPrimary)
    , testCase "a declared primary that would start as a primary is started when the peer is not serving" $ do
        assertEqual "" (Pair.StartMember Pair.B) (step (crashedAt "0/5") (crashedAt "0/5") paused)
        assertEqual "" (Pair.StartMember Pair.B) (step (Pair.Unreachable "no route to host") (crashedAt "0/5") paused)
        assertEqual "" (Pair.StartMember Pair.B) (step (crashedStandbyAt "0/5") (stoppedAt "0/5") paused)
    , testCase "the declared primary is unreachable: refuse, whatever the peer is" $
        assertBool "" (refuses (step (primaryAt "0/5") (Pair.Unreachable "timed out") atOldPrimary))
    , testCase "the declared primary has no cluster: refuse" $
        assertBool "" (refuses (step (primaryAt "0/5") Pair.Absent atOldPrimary))
    , -- an identifier apart is two clusters, whatever the names say, and
      -- every step below would then be applied to a stranger's data.
      testCase "different clusters: refuse before anything else" $
        assertBool
            ""
            (refuses (step (Pair.Standby "7000" 1 (Just "10.0.0.2") (Just "10.0.0.2") (lsn "0/5") (lsn "0/5")) (Pair.Primary "9999" 1 (lsn "0/5") []) settled))
    , -- the flag says which side's writes may go, which presumes the two
      -- sides are the same cluster. It is not a licence to wipe a machine
      -- that was never part of this pair.
      testCase "different clusters: saying whose writes may go does not license it" $
        assertBool
            ""
            ( refuses
                ( Pair.nextStep
                    pair{Pair.pair_may_discard = Just Pair.A}
                    (Pair.Primary "7000" 1 (lsn "0/6") [])
                    (Pair.Primary "9999" 1 (lsn "0/5") [])
                    settled
                )
            )
    , testCase "no bouncers declared: their state cannot hold a pass back" $
        assertEqual "" Pair.Done (step (streamingFrom "10.0.0.2" "0/5") (primaryAt "0/5") [])
    ]

{- | The same pair with the declaration the other way round. The table is
written in terms of "the declared primary" and "the peer", and these say so:
a rule that reached for @pair_a@ by accident would show up here.
-}
genBouncerState :: Gen Pair.BouncerState
genBouncerState =
    Pair.BouncerState
        <$> elements [Nothing, Just "10.0.0.1", Just "10.0.0.2", Just "10.0.0.9"]
        <*> elements [False, True]

mirrorTests :: [TestTree]
mirrorTests =
    [ testCase "A primary, B streaming from it, clients on A: nothing to do" $
        assertEqual "" Pair.Done (mirror (primaryAt "0/5") (streamingFrom "10.0.0.1" "0/5") [Pair.BouncerState (Just "10.0.0.1") False])
    , testCase "switchover the other way: stop B once the clients are held" $
        assertEqual "" (Pair.StopMember Pair.B) (mirror (streamingFrom "10.0.0.2" "0/5") (primaryAt "0/5") paused)
    , testCase "promote A once B has stopped and A has its checkpoint" $
        assertEqual "" (Pair.Promote Pair.A) (mirror (streamingFrom "10.0.0.2" "0/5000060") (stoppedAt "0/5000060") paused)
    , testCase "clients are sent to A now, not to B" $
        assertEqual "" (Pair.RepointBouncers Pair.A) (mirror (primaryAt "0/5") (streamingFrom "10.0.0.1" "0/5") settled)
    ]
  where
    mirror = Pair.nextStep pair{Pair.pair_primary = Pair.A}

refuses :: Pair.Step -> Bool
refuses (Pair.Refuse _) = True
refuses _ = False

degraded :: Pair.Step -> Bool
degraded (Pair.Degraded _) = True
degraded _ = False

-------------------------------------------------------------------------------

{- | The re-seeding half of S6: the one place a pass wipes a data directory
that belongs to the pair, so it has to be shown to need /both/ things at
once -- the primary saying the slot is lost, and the operator naming the
side -- and to do nothing otherwise.
-}
reseedTests :: [TestTree]
reseedTests =
    [ testCase "lost, declared, standby not streaming: re-seed it" $
        assertEqual "" (Pair.Reseed Pair.A) (stepR (Just Pair.A) (pointedAt "10.0.0.2" "0/5") (primaryWithLostSlot "0/5"))
    , testCase "lost, declared, standby stopped: re-seed it, not rewind it" $
        assertEqual "" (Pair.Reseed Pair.A) (stepR (Just Pair.A) (stoppedAt "0/4") (primaryWithLostSlot "0/5"))
    , testCase "lost, declared, and the data directory is already gone: carry on" $ do
        assertEqual "" (Pair.Reseed Pair.A) (stepR (Just Pair.A) Pair.Absent (primaryWithLostSlot "0/5"))
        assertEqual "" (Pair.Reseed Pair.A) (stepR (Just Pair.A) (Pair.Unreachable "the probe reported no status") (primaryWithLostSlot "0/5"))
    , testCase "lost but not declared: still only said, never done" $
        assertBool "" (degraded (stepR Nothing (stoppedAt "0/4") (primaryWithLostSlot "0/5")))
    , testCase "declared for the other side: nothing about this one" $
        assertBool "" (degraded (stepR (Just Pair.B) (stoppedAt "0/4") (primaryWithLostSlot "0/5")))
    , testCase "declared, but the slot is fine: a lagging standby is never wiped" $ do
        assertEqual "" (Pair.Rejoin Pair.A) (stepR (Just Pair.A) (stoppedAt "0/4") (primaryAt "0/5"))
        assertEqual "" (Pair.AwaitStreaming Pair.A) (stepR (Just Pair.A) (pointedAt "10.0.0.2" "0/5") (primaryAt "0/5"))
    , testCase "declared, and somebody else's slot is the lost one: nothing to do with this pair" $
        assertEqual "" (Pair.Rejoin Pair.A) (stepR (Just Pair.A) (stoppedAt "0/4") (Pair.Primary "7000" 1 (lsn "0/5") [(oldSlot "somebody_elses" "lost")]))
    , testCase "declared and healthy: the pair is done" $
        assertEqual "" Pair.Done (stepR (Just Pair.A) (streamingFrom "10.0.0.2" "0/5") (primaryAt "0/5"))
    , testCase "two different clusters are refused before anything is wiped" $
        assertBool "" (isRefuse (stepR (Just Pair.A) (Pair.Stopped "OTHER" 1 (lsn "0/4") True False) (primaryWithLostSlot "0/5")))
    , testCase "the lost slot's reason says what to declare" $
        case stepR Nothing (stoppedAt "0/4") (primaryWithLostSlot "0/5") of
            Pair.Degraded why -> assertBool (Text.unpack why) ("pair_reseed" `Text.isInfixOf` why)
            other -> assertFailure (show other)
    , testCase "the script wipes only the pair's own data, then clones, then swaps the slot" $ do
        let s = reseedScriptOn Pair.A
        -- the wipe is behind the system identifier comparison
        assertBool s ("[ \"$local_sysid\" = \"$primary_sysid\" ]" `isInfixOf` s)
        assertBool s (at "IDENTIFY_SYSTEM" s < at "rm -rf" s)
        assertBool s (at "$local_sysid\" = \"$primary_sysid" s < at "rm -rf" s)
        -- and the rest is the seed script: the clone (whose own guard refuses
        -- a foreign cluster), the drop of the lost slot only after it, then
        -- the member's own slot
        assertBool s (at "rm -rf" s < at "pg_basebackup" s)
        assertBool s (at "pg_basebackup" s < at "DROP_REPLICATION_SLOT salmon_pair_app_a" s)
        assertBool s (at "DROP_REPLICATION_SLOT salmon_pair_app_a" s < at "CREATE_REPLICATION_SLOT salmon_pair_app_a" s)
        assertBool s ("could not drop the lost slot" `isInfixOf` s)
    , testCase "the script runs on the side being rebuilt and reads the primary's identity from the other" $ do
        case Pair.stepCommand pairReseed (Pair.Reseed Pair.A) of
            Right [(Pair.OnMember m, sc)] -> do
                assertEqual "" "10.0.0.1" (Pair.member_host m)
                assertBool sc ("host=10.0.0.2" `isInfixOf` sc)
            other -> assertFailure (show other)
    ]
  where
    stepR r a b = Pair.nextStep pair{Pair.pair_reseed = r} a b settled
    isRefuse (Pair.Refuse _) = True
    isRefuse _ = False
    pairReseed = pair{Pair.pair_reseed = Just Pair.A}
    reseedScriptOn side = case Pair.stepCommand pairReseed (Pair.Reseed side) of
        Right [(_, sc)] -> sc
        _ -> ""
    at needle hay = length (takeWhile (not . isPrefixOf needle) (tails' hay))
    tails' [] = [[]]
    tails' xs@(_ : rest) = xs : tails' rest

-------------------------------------------------------------------------------

{- | 'Pair.pair_keep_lost_member_slot': the new primary keeps, from before its
promotion, the WAL the member it replaces needs to be rewound and stream
again, and says how much of it there is while that member is away.

What is held: a pair that does not opt in promotes with the very script it
always did, and its role node keeps its representative; the slot is made on
the standby /before/ @pg_promote@ (a slot reserved in recovery starts at the
last restartpoint, a slot made after races the promotion's checkpoint); its
failure does not stop the promotion; it carries the name the rejoin then
streams with, so a rejoin adopts it rather than needing it dropped; and the
lost-slot rule still applies to it, so the cap is what bounds it.
-}
lostMemberSlotTests :: [TestTree]
lostMemberSlotTests =
    [ testCase "a pair that does not opt in promotes exactly as before" $ do
        assertEqual
            ""
            ( unlines
                [ "set -e"
                , "sudo -u postgres psql -p 5432 -tAX -d postgres -c 'SELECT CASE WHEN pg_promote(true, 60) THEN '\\''promoted'\\'' ELSE '\\''promotion timed out'\\'' END'"
                ]
            )
            (promoteOn pair Pair.B)
        assertEqual "" (scriptsOf pair) (scriptsOf pair{Pair.pair_keep_lost_member_slot = Just False})
        assertBool "" (not (Pair.keepsLostMemberSlot pair))
    , testCase "and its role node keeps the notes it had" $ do
        assertEqual "" (roleNotes pair) (roleNotes pair{Pair.pair_keep_lost_member_slot = Just False})
        assertEqual "" 3 (length (roleNotes pair))
    , testCase "opting in is a change the role node shows" $
        assertBool "" ("a promotion keeps a slot for the member it replaces" `elem` roleNotes keeping)
    , testCase "the slot is the peer's, made on the standby before it is promoted" $ do
        let s' = promoteOn keeping Pair.B
        assertBool s' ("pg_create_physical_replication_slot('\\''salmon_pair_app_a'\\'', true)" `isInfixOf` s')
        assertBool s' (at "pg_create_physical_replication_slot" s' < at "pg_promote" s')
        -- kept when already there: a pass that died before promoting
        assertBool s' ("WHERE NOT EXISTS" `isInfixOf` s')
        -- and the mirror: promoting A keeps B's
        assertBool "" ("salmon_pair_app_b'\\'', true)" `isInfixOf` promoteOn keeping Pair.A)
    , testCase "a lost, idle slot of that name is replaced, nothing else is dropped" $ do
        let s' = promoteOn keeping Pair.B
        assertBool s' ("wal_status = '\\''lost'\\'' AND NOT active" `isInfixOf` s')
        assertBool s' (at "pg_drop_replication_slot" s' < at "pg_create_physical_replication_slot" s')
        assertBool s' (not ("salmon_pair_app_b" `isInfixOf` s'))
    , testCase "failing to keep the slot does not stop the promotion" $ do
        let s' = promoteOn keeping Pair.B
        assertBool s' ("promoting anyway" `isInfixOf` s')
        assertEqual s' 2 (length (filter ("|| echo" `isInfixOf`) (lines s')))
    , testCase "the promotion itself is unchanged" $
        assertEqual "" (last (lines (promoteOn pair Pair.B))) (last (lines (promoteOn keeping Pair.B)))
    , testCase "a rejoin adopts the kept slot: same name, created only if missing" $ do
        let s' = stepOn keeping (Pair.Rejoin Pair.A)
        assertBool s' ("CREATE_REPLICATION_SLOT salmon_pair_app_a PHYSICAL" `isInfixOf` s')
        assertBool s' ("primary_slot_name = '\\''salmon_pair_app_a'\\''" `isInfixOf` s')
    , testCase "a returning member with its slot kept is rewound, not re-seeded" $ do
        -- crashed while a primary: rewound once its writes are declared expendable
        assertEqual "" (Pair.Rejoin Pair.A) (Pair.nextStep pair{Pair.pair_may_discard = Just Pair.A} (crashedAt "0/4") (primaryHolding (Pair.Slot "salmon_pair_app_a" "extended" (Just False) (Just 123456))) settled)
        assertEqual "" (Pair.Rejoin Pair.A) (step (stoppedAt "0/4") (primaryHolding (Pair.Slot "salmon_pair_app_a" "reserved" (Just False) (Just 123456))) settled)
    , testCase "a kept slot past the cap is the lost-slot case: re-seed, by declaration only" $ do
        assertBool "" (degraded (step (stoppedAt "0/4") (primaryHolding (Pair.Slot "salmon_pair_app_a" "lost" (Just False) Nothing)) settled))
        assertEqual
            ""
            (Pair.Reseed Pair.A)
            (Pair.nextStep pair{Pair.pair_reseed = Just Pair.A} (stoppedAt "0/4") (primaryHolding (Pair.Slot "salmon_pair_app_a" "lost" (Just False) Nothing)) settled)
    , testCase "while the member is away, the pair's state names the slot and what it retains" $
        case step (Pair.Unreachable "no route to host") (primaryHolding (Pair.Slot "salmon_pair_app_a" "extended" (Just False) (Just 16777216))) settled of
            Pair.Degraded why -> do
                assertBool (Text.unpack why) ("no route to host" `Text.isInfixOf` why)
                assertBool (Text.unpack why) ("slot salmon_pair_app_a retains 16777216 bytes of WAL (wal_status extended, inactive)" `Text.isInfixOf` why)
            other -> assertFailure (show other)
    , testCase "and so does a peer with no cluster" $
        case step Pair.Absent (primaryHolding (Pair.Slot "salmon_pair_app_a" "reserved" (Just False) (Just 42))) settled of
            Pair.Degraded why -> assertBool (Text.unpack why) ("retains 42 bytes" `Text.isInfixOf` why)
            other -> assertFailure (show other)
    , testCase "with no slot held, the reason is what it was" $
        assertEqual "" (Pair.Degraded "the peer is unreachable: x") (step (Pair.Unreachable "x") (Pair.Primary "7000" 1 (lsn "0/5") []) settled)
    , testCase "peerSlot reads only the declared primary, and only the peer's name" $ do
        let s = Pair.Slot "salmon_pair_app_a" "reserved" (Just True) (Just 0)
        assertEqual "" (Just s) (Pair.peerSlot pair (primaryHolding s))
        assertEqual "" Nothing (Pair.peerSlot pair (primaryHolding s{Pair.slot_name = "salmon_pair_app_b"}))
        assertEqual "" Nothing (Pair.peerSlot pair (stoppedAt "0/5"))
    , testCase "the probe reports each slot's activity and retained WAL" $ do
        let s' = Pair.probeScript (Pair.memberOn pair Pair.A)
        assertBool s' ("restart_lsn" `isInfixOf` s')
        assertBool s' ("pg_wal_lsn_diff" `isInfixOf` s')
    , testCase "and what it reports is read back" $
        assertEqual
            ""
            ( Pair.Primary
                "7412"
                3
                (lsn "0/3000028")
                [ Pair.Slot "salmon_pair_app_a" "extended" (Just False) (Just 16777216)
                , Pair.Slot "other" "" (Just False) Nothing
                , Pair.Slot "live" "reserved" (Just True) (Just 0)
                ]
            )
            (Pair.parseObserved "status=running\nsysid=7412\ntimeline=3\nin_recovery=f\nlsn=0/3000028\nreplayed=\nupstream=\nconfigured=\nslot=salmon_pair_app_a:extended:f:16777216\nslot=other::f:\nslot=live:reserved:t:0\n")
    , testCase "a directive written before the field existed still parses, as not keeping" $
        case Aeson.fromJSON (dropKey "pair_keep_lost_member_slot" (Aeson.toJSON pair)) of
            Aeson.Success p -> do
                assertEqual "" pair p
                assertBool "" (not (Pair.keepsLostMemberSlot p))
            Aeson.Error why -> assertFailure why
    ]
  where
    keeping = pair{Pair.pair_keep_lost_member_slot = Just True}
    promoteOn p side = stepOn p (Pair.Promote side)
    stepOn p st = case Pair.stepCommand p st of
        Right [(_, sc)] -> sc
        other -> error (show other)
    roleNotes p = maybe [] (\a -> a.extension.notes) (opAct (Pair.pairRole silent p))
    primaryHolding s = Pair.Primary "7000" 1 (lsn "0/5") [s]
    dropKey k (Aeson.Object o) = Aeson.Object (KeyMap.delete k o)
    dropKey _ v = v
    at needle hay = length (takeWhile (not . isPrefixOf needle) (tails' hay))
    tails' [] = [[]]
    tails' xs@(_ : rest) = xs : tails' rest

-------------------------------------------------------------------------------

{- | 'Pair.pair_conn_security': what the replication and rewind connections
between the two members must be.

Two things are being held here. A pair that says nothing is exactly the pair
it was before there was anything to say -- the same two @pg_hba.conf@ lines,
no @sslmode@ anywhere. And a pair that says something stronger gets it at
/both/ ends of /every/ connection: a @hostssl@ line the old @host@ line still
shadows, or one connection string left at libpq's default, is the option
doing nothing while reading as if it did.
-}
securityTests :: [TestTree]
securityTests =
    [ testCase "a pair that says nothing is host, md5: what every pair was" $ do
        assertEqual "" Pair.PlainMd5 (Pair.connSecurity pair)
        assertEqual
            ""
            ["host replication replicator 10.0.0.2/32 md5", "host all rewinder 10.0.0.2/32 md5"]
            (Pair.hbaLinesFor pair Pair.A Pair.PlainMd5)
        assertEqual "" (scriptsOf pair) (scriptsOf pair{Pair.pair_conn_security = Just Pair.PlainMd5})
    , testCase "and none of its scripts asks for TLS, or for a password stored another way" $
        mapM_
            ( \(name, sc) ->
                mapM_
                    (\w -> assertBool (name <> " contains " <> w) (not (w `isInfixOf` sc)))
                    ["sslmode", "PGSSLMODE", "password_encryption", "ssl_cert_file", "pg_hba_file_rules"]
            )
            (scriptsOf pair)
    , testCase "a directive written before the field existed still parses, as that pair" $
        case Aeson.fromJSON (dropSecurity (Aeson.toJSON pair)) of
            Aeson.Success p -> assertEqual "" pair p
            Aeson.Error why -> assertFailure why
    , testCase "every choice survives the directive" $
        mapM_
            ( \p -> case Aeson.fromJSON (Aeson.toJSON p) of
                Aeson.Success p' -> assertEqual "" p p'
                Aeson.Error why -> assertFailure why
            )
            [pair, scram, verified, certs]
    , testCase "tls-scram: the peer is let in over TLS only, proving a SCRAM password" $ do
        assertEqual
            ""
            ["hostssl replication replicator 10.0.0.2/32 scram-sha-256", "hostssl all rewinder 10.0.0.2/32 scram-sha-256"]
            (Pair.hbaLinesFor scram Pair.A (Pair.connSecurity scram))
        let s' = Pair.memberScript scram Pair.A
        assertBool s' ("echo 'hostssl replication replicator 10.0.0.2/32 scram-sha-256' >> \"$hba\"" `isInfixOf` s')
        assertBool s' ("SET password_encryption = 'scram-sha-256'; DO" `isInfixOf` s')
    , -- pg_hba.conf is first match wins, and `host` matches TLS too
      testCase "and the lines of the weaker choice are removed, not left above the new ones" $ do
        assertEqual
            ""
            [ "host replication replicator 10.0.0.2/32 md5"
            , "host all rewinder 10.0.0.2/32 md5"
            , "hostssl replication replicator 10.0.0.2/32 cert"
            , "hostssl all rewinder 10.0.0.2/32 cert"
            ]
            (Pair.hbaLinesRetired scram Pair.A (Pair.connSecurity scram))
        let s' = Pair.memberScript scram Pair.A
        assertBool s' (at "awk -v l='host replication replicator 10.0.0.2/32 md5'" s' < at "echo 'hostssl replication" s')
    , testCase "a choice never retires its own lines" $
        mapM_
            ( \p ->
                mapM_
                    (\l -> assertBool (show l) (l `notElem` Pair.hbaLinesRetired p Pair.A (Pair.connSecurity p)))
                    (Pair.hbaLinesFor p Pair.A (Pair.connSecurity p))
            )
            [pair, scram, verified, certs]
    , -- a hostssl line on a cluster with ssl off matches nothing: writing it
      -- first would cut replication in order to report that TLS is not set up
      testCase "pg_hba.conf is not touched until the cluster has said it serves TLS" $ do
        let s' = Pair.memberScript scram Pair.A
        assertBool s' ("SHOW ssl" `isInfixOf` s')
        assertBool s' (at "SHOW ssl" s' < at "\"$hba.salmon\"" s')
        assertBool s' (at "SHOW ssl" s' < at ">> \"$hba\"" s')
    , testCase "and afterwards the server is asked whether it could read the file" $
        assertBool "" ("pg_hba_file_rules WHERE error IS NOT NULL" `isInfixOf` Pair.memberScript scram Pair.A)
    , testCase "tls-scram: every connection one member makes to the other demands TLS" $ do
        let rejoin = scriptOf scram (Pair.Rejoin Pair.A)
        -- pg_rewind's source, the standby's own connection, and the slot
        assertBool rejoin ("user=rewinder dbname=postgres sslmode=require'" `isInfixOf` rejoin)
        assertBool rejoin ("passfile=/etc/postgresql/repl.pgpass sslmode=require" `isInfixOf` rejoin)
        assertBool rejoin ("replication=true sslmode=require'" `isInfixOf` rejoin)
        let reseed = scriptOf scram{Pair.pair_reseed = Just Pair.A} (Pair.Reseed Pair.A)
        assertBool reseed ("replication=true sslmode=require' -c 'IDENTIFY_SYSTEM'" `isInfixOf` reseed)
    , -- the clone builds its own connection from a host and a user
      testCase "and the first clone gets it from the environment, before it connects" $ do
        let s' = Pair.seedScript scram Pair.A
        assertBool s' ("export PGSSLMODE='require'" `isInfixOf` s')
        assertBool s' (at "export PGSSLMODE" s' < at "IDENTIFY_SYSTEM" s')
        assertBool s' (at "export PGSSLMODE" s' < at "pg_basebackup" s')
    , testCase "a CA makes the connecting side check who answered" $ do
        let rejoin = scriptOf verified (Pair.Rejoin Pair.A)
        assertBool rejoin ("sslmode=verify-full sslrootcert=/etc/postgresql/pair-ca.crt" `isInfixOf` rejoin)
        assertBool rejoin (not ("sslmode=require" `isInfixOf` rejoin))
        let seed = Pair.seedScript verified Pair.A
        assertBool seed ("export PGSSLROOTCERT='/etc/postgresql/pair-ca.crt'" `isInfixOf` seed)
    , testCase "server files are checked readable, then set, then TLS turned on" $ do
        let s' = Pair.memberScript verified Pair.A
        assertBool s' ("sudo -u postgres test -r '/etc/postgresql/server.key'" `isInfixOf` s')
        assertBool s' ("ALTER SYSTEM SET ssl_cert_file = '\\''/etc/postgresql/server.crt'\\''" `isInfixOf` s')
        assertBool s' (at "test -r" s' < at "ALTER SYSTEM SET ssl_cert_file" s')
        assertBool s' (at "ALTER SYSTEM SET ssl = " s' < at "SHOW ssl" s')
        -- no client CA was declared, so the cluster's own is left alone
        assertBool s' (not ("ssl_ca_file" `isInfixOf` s'))
    , testCase "tls-cert: the peer is let in on a certificate, and each role presents its own" $ do
        assertEqual
            ""
            ["hostssl replication replicator 10.0.0.2/32 cert", "hostssl all rewinder 10.0.0.2/32 cert"]
            (Pair.hbaLinesFor certs Pair.A (Pair.connSecurity certs))
        let rejoin = scriptOf certs (Pair.Rejoin Pair.A)
        assertBool rejoin ("user=rewinder dbname=postgres sslmode=verify-ca sslrootcert=/etc/postgresql/pair-ca.crt sslcert=/etc/postgresql/rewind.crt sslkey=/etc/postgresql/rewind.key'" `isInfixOf` rejoin)
        assertBool rejoin ("passfile=/etc/postgresql/repl.pgpass sslmode=verify-ca sslrootcert=/etc/postgresql/pair-ca.crt sslcert=/etc/postgresql/repl.crt sslkey=/etc/postgresql/repl.key" `isInfixOf` rejoin)
        let seed = Pair.seedScript certs Pair.A
        assertBool seed ("export PGSSLCERT='/etc/postgresql/repl.crt'" `isInfixOf` seed)
        assertBool seed ("export PGSSLKEY='/etc/postgresql/repl.key'" `isInfixOf` seed)
    , testCase "tls-cert: a cluster that trusts no CA is refused before the file is touched" $ do
        let s' = Pair.memberScript certs Pair.A
        assertBool s' ("ALTER SYSTEM SET ssl_ca_file = '\\''/etc/postgresql/pair-ca.crt'\\''" `isInfixOf` s')
        assertBool s' (at "SHOW ssl_ca_file" s' < at ">> \"$hba\"" s')
    , -- a choice changed under a running pair has to reach the connection
      -- the standby already has configured, or it is only true after the
      -- next rejoin -- and with certificates, broken at the next reconnect
      testCase "a standby pointed at its peer is given the connection the pair now declares" $ do
        let s' = Pair.memberScript certs Pair.A
        assertBool s' ("'host=10.0.0.2 '*)" `isInfixOf` s')
        assertBool s' ("ALTER SYSTEM SET primary_conninfo = '\\''host=10.0.0.2 port=5432 user=replicator passfile=/etc/postgresql/repl.pgpass sslmode=verify-ca" `isInfixOf` s')
    , testCase "and one whose connection already is that, is left alone" $ do
        let s' = Pair.memberScript pair Pair.A
        assertBool s' ("[ \"$conninfo\" = 'host=10.0.0.2 port=5432 user=replicator passfile=/etc/postgresql/repl.pgpass' ] || " `isInfixOf` s')
    , testCase "a path that is not a plain word is refused, all of them at once" $ do
        assertEqual "" [] (Pair.securityProblems pair)
        assertEqual "" [] (Pair.securityProblems certs)
        let bad =
                pair
                    { Pair.pair_conn_security =
                        Just
                            ( Pair.TlsClientCert
                                (Pair.Tls (Pair.VerifyCa "relative/ca.crt") Nothing)
                                (Pair.ClientCerts "/etc/a b.crt" "/etc/it's.key" "/etc/ok.crt" "/etc/$(id).key")
                            )
                    }
        assertEqual "" 4 (length (Pair.securityProblems bad))
    , testCase "every script of every choice is a script bash can read" $
        mapM_
            ( \p ->
                mapM_
                    ( \(name, sc) -> do
                        (code, _, err) <- readProcessWithExitCode "bash" ["-n"] sc
                        assertEqual (name <> ": " <> err) ExitSuccess code
                    )
                    (scriptsOf p)
            )
            [pair, scram, verified, certs]
    , -- the one part of the member script that needs no Postgres to run: what
      -- it does to the file itself
      testCase "tightening a deployed pair rewrites its own two lines and nothing else" $
        withSystemTempDirectory "salmon-pair-hba" $ \dir -> do
            let hba = dir </> "pg_hba.conf"
            writeFile hba (unlines (before <> deployed <> after))
            runHba scram hba
            got <- readFile hba
            assertEqual
                ""
                ( before
                    <> after
                    <> ["hostssl replication replicator 10.0.0.2/32 scram-sha-256", "hostssl all rewinder 10.0.0.2/32 scram-sha-256"]
                )
                (lines got)
            -- and a second pass changes nothing
            runHba scram hba
            again <- readFile hba
            assertEqual "" got again
            -- back to the weaker choice: the file is what it was, lines at the end
            runHba pair hba
            back <- readFile hba
            assertEqual "" (before <> after <> deployed) (lines back)
    , testCase "an already-deployed pair that says nothing has its file left byte for byte" $
        withSystemTempDirectory "salmon-pair-hba" $ \dir -> do
            let hba = dir </> "pg_hba.conf"
            writeFile hba (unlines (before <> deployed <> after))
            runHba pair hba
            got <- readFile hba
            assertEqual "" (unlines (before <> deployed <> after)) got
    ]
  where
    tls = Pair.Tls Pair.Encrypted Nothing
    scram = pair{Pair.pair_conn_security = Just (Pair.TlsScram tls)}
    verified =
        pair
            { Pair.pair_conn_security =
                Just
                    ( Pair.TlsScram
                        ( Pair.Tls
                            (Pair.VerifyFull "/etc/postgresql/pair-ca.crt")
                            (Just (Pair.ServerFiles "/etc/postgresql/server.crt" "/etc/postgresql/server.key" Nothing))
                        )
                    )
            }
    certs =
        pair
            { Pair.pair_conn_security =
                Just
                    ( Pair.TlsClientCert
                        ( Pair.Tls
                            (Pair.VerifyCa "/etc/postgresql/pair-ca.crt")
                            (Just (Pair.ServerFiles "/etc/postgresql/server.crt" "/etc/postgresql/server.key" (Just "/etc/postgresql/pair-ca.crt")))
                        )
                        (Pair.ClientCerts "/etc/postgresql/repl.crt" "/etc/postgresql/repl.key" "/etc/postgresql/rewind.crt" "/etc/postgresql/rewind.key")
                    )
            }

    scriptOf p st = case Pair.stepCommand p st of
        Right ((_, sc) : _) -> sc
        _ -> ""

    dropSecurity (Aeson.Object o) = Aeson.Object (KeyMap.delete "pair_conn_security" o)
    dropSecurity v = v

    before = ["# somebody else's", "local all postgres peer", "host all all 127.0.0.1/32 scram-sha-256"]
    after = ["host app app_owner 10.0.0.3/32 md5", "host replication replicator 10.0.0.9/32 md5"]
    deployed = ["host replication replicator 10.0.0.2/32 md5", "host all rewinder 10.0.0.2/32 md5"]

    -- the lines of the member script that edit the file, run on a file
    runHba p hba = do
        let edits = [l | l <- lines (Pair.memberScript p Pair.A), "\"$hba\"" `isInfixOf` l, not ("hba=" `isPrefixOf` l)]
        assertBool "expected the script to edit the file" (not (null edits))
        (code, _, err) <- readProcessWithExitCode "bash" ["-c", unlines (["set -e", "hba=\"$1\""] <> edits), "bash", hba] ""
        assertEqual err ExitSuccess code

    at needle hay = length (takeWhile (not . isPrefixOf needle) (tails' hay))
    tails' [] = [[]]
    tails' xs@(_ : rest) = xs : tails' rest

{- | What a hardware profile sizes on the members. Absent, nothing about the
member changes: its script sets the replication tuning it always did, its
notes are the ones it always had, and the field is not in the JSON.
-}
serverSettingsTests :: [TestTree]
serverSettingsTests =
    [ testCase "absent, the member sets exactly the replication tuning, as before" $ do
        assertEqual "" (Postgres.replicationSettings Postgres.defaultReplicationTuning) (Pair.memberSettings pair)
        assertEqual "" (Pair.memberScript pair Pair.A) (Pair.memberScript (with []) Pair.A)
    , testCase "absent, the member's notes are the ones it always had" $
        assertEqual "" 4 (length (memberNotes pair))
    , testCase "absent, the field is not in the JSON, and reads back absent" $ do
        let v = Aeson.toJSON pair
        case v of
            Aeson.Object o -> assertBool "pair_server_settings written" (not (KeyMap.member "pair_server_settings" o))
            _ -> assertFailure "not an object"
        assertEqual "" (Just pair) (Aeson.decode (Aeson.encode pair))
    , testCase "a declared setting is set on both members, after the replication tuning, and its restart is the pending one" $ do
        let p = with [("shared_buffers", "4GB")]
        mapM_
            ( \side -> do
                let s' = Pair.memberScript p side
                assertBool s' ("ALTER SYSTEM SET shared_buffers = '\\''4GB'\\''" `isInfixOf` s')
                assertBool s' (at "max_wal_senders" s' < at "shared_buffers" s')
                assertBool s' (at "shared_buffers" s' < at "pending_restart" s')
            )
            [Pair.A, Pair.B]
    , testCase "a size of the replication tuning replaces the default, in its place" $ do
        let settings = Pair.memberSettings (with [("max_wal_senders", "16"), ("max_slot_wal_keep_size", "50GB")])
        assertEqual "" (map fst (Postgres.replicationSettings Postgres.defaultReplicationTuning)) (map fst settings)
        assertEqual "" (Just "16") (lookup "max_wal_senders" settings)
        assertEqual "" (Just "50GB") (lookup "max_slot_wal_keep_size" settings)
    , testCase "a quote in a value is doubled, not closed (inside the shell's quoting)" $ do
        let s' = Pair.memberScript (with [("search_path", "a'b")]) Pair.A
        assertBool s' ("search_path = '\\''a'\\'''\\''b'\\''" `isInfixOf` s')
    , testCase "the settings show in the member's notes, so changing one changes the representative" $ do
        assertBool "" ("server settings: shared_buffers = 4GB" `elem` memberNotes (with [("shared_buffers", "4GB")]))
        assertBool "" (memberNotes (with [("shared_buffers", "4GB")]) /= memberNotes (with [("shared_buffers", "8GB")]))
    , testCase "plain settings are no problem" $
        assertEqual "" [] (Pair.settingsProblems (with [("shared_buffers", "4GB"), ("max_connections", "300"), ("auto_explain.log_min_duration", "5s")]))
    , testCase "the pair's own settings, odd names and odd values are refused, every one" $
        assertEqual
            ""
            [ "the setting \"Shared_Buffers\" is not a setting name (lower-case letters, digits and '_', one optional '.')"
            , "the setting \"a;b\" is not a setting name (lower-case letters, digits and '_', one optional '.')"
            , "the setting max_connections has an empty value or one with a line break"
            , "the setting ssl_cert_file is the pair's own"
            , "the setting wal_level is the pair's own"
            , "the setting work_mem has an empty value or one with a line break"
            ]
            (Pair.settingsProblems (with [("wal_level", "minimal"), ("ssl_cert_file", "/x"), ("Shared_Buffers", "1GB"), ("a;b", "1"), ("max_connections", ""), ("work_mem", "1MB\nx")]))
    , testCase "and a member with one runs nothing" $
        case opAct (Pair.member silent (with [("wal_level", "minimal")]) Pair.A) of
            Nothing -> assertFailure "no action"
            Just a -> do
                r <- try' a.extension.up
                assertBool "expected a refusal" (either (("pair_server_settings" `isInfixOf`) . show) (const False) r)
    , testProperty "absent or empty, the member's script and notes are the same" $
        forAll (elements [Nothing, Just Map.empty]) $ \m ->
            let p = pair{Pair.pair_server_settings = m}
             in (Pair.memberScript p Pair.A, Pair.memberScript p Pair.B, memberNotes p)
                    === (Pair.memberScript pair Pair.A, Pair.memberScript pair Pair.B, memberNotes pair)
    , testProperty "every declared setting is set once, with its value, and the tuning's names stay in place" $
        forAll genSettings $ \m ->
            let settings = Pair.memberSettings pair{Pair.pair_server_settings = Just m}
                tuning = Postgres.replicationSettings Postgres.defaultReplicationTuning
             in all (\(k, v) -> lookup k settings == Just v) (Map.toList m)
                    && map fst (take (length tuning) settings) == map fst tuning
                    && length settings == length tuning + Map.size (Map.filterWithKey (\k _ -> k `notElem` map fst tuning) m)
    , testProperty "the JSON reads back as written, absent included" $
        forAll ((\b m -> if b then Nothing else Just m) <$> elements [True, False] <*> genSettings) $ \m ->
            let p = pair{Pair.pair_server_settings = m}
             in Aeson.decode (Aeson.encode p) === Just p
    , testProperty "plain names with plain values are never refused" $
        forAll genSettings $ \m -> Pair.settingsProblems pair{Pair.pair_server_settings = Just m} === []
    ]
  where
    with kvs = pair{Pair.pair_server_settings = Just (Map.fromList kvs)}
    memberNotes p = maybe [] (\a -> a.extension.notes) (opAct (Pair.member silent p Pair.A))
    try' :: IO () -> IO (Either IOError ())
    try' = Control.Exception.try
    at needle hay = length (takeWhile (not . isPrefixOf needle) (tails' hay))
    tails' [] = [[]]
    tails' xs@(_ : rest) = xs : tails' rest

-- | Settings a profile could declare: plain names, plain values.
genSettings :: Gen (Map.Map Text Text)
genSettings = Map.fromList <$> listOf ((,) <$> name <*> value)
  where
    name :: Gen Text
    name = elements ["shared_buffers", "max_connections", "work_mem", "effective_cache_size", "max_wal_senders", "max_replication_slots", "max_slot_wal_keep_size", "auto_explain.log_min_duration"]
    value :: Gen Text
    value = (\n u -> Text.pack (show (n :: Int)) <> u) <$> choose (1, 4096) <*> elements ["", "MB", "GB", "kB", "s"]

{- | 'Pair.pair_start_at_boot': the per-pair opt-out from the clusters being
left for the role node after a reboot. Off, nothing renders differently from
a declaration without the field; on, @start.conf@ says @auto@.
-}
startAtBootTests :: [TestTree]
startAtBootTests =
    [ testCase "absent or false: every script, the member notes and the directive are the ones without the field" $ do
        let off = pair{Pair.pair_start_at_boot = Just False}
        assertEqual "" (scriptsOf pair) (scriptsOf off)
        assertEqual "" (memberNotes pair) (memberNotes off)
        assertBool "" (not (Pair.startsAtBoot pair) && not (Pair.startsAtBoot off))
        assertBool "" ("grep -qx manual \"$startconf\"" `isInfixOf` Pair.memberScript pair Pair.A)
        case Aeson.toJSON pair of
            Aeson.Object o -> assertBool "pair_start_at_boot written" (not (KeyMap.member "pair_start_at_boot" o))
            other -> assertFailure (show other)
    , testCase "a directive without the field parses as off" $
        case Aeson.fromJSON (Aeson.toJSON pair) of
            Aeson.Success p -> assertEqual "" pair p >> assertBool "" (not (Pair.startsAtBoot p))
            Aeson.Error why -> assertFailure why
    , testCase "on: start.conf says auto, still before the first psql, and the notes say what it costs" $ do
        mapM_
            ( \side -> do
                let s' = Pair.memberScript booting side
                assertBool s' ("grep -qx auto \"$startconf\" 2>/dev/null || printf" `isInfixOf` s')
                assertBool s' (" auto > \"$startconf\"" `isInfixOf` s')
                assertBool s' (not ("manual" `isInfixOf` s'))
                assertBool s' (at "startconf=" s' < at "sudo -u postgres psql" s')
            )
            [Pair.A, Pair.B]
        assertBool "" (any ("second primary" `Text.isInfixOf`) (memberNotes booting))
        assertBool "" (not ("not started at boot: the role node starts it (start.conf manual)" `elem` memberNotes booting))
    , testCase "on: only the member script changes" $ do
        let differing = [n | ((n, a), (_, b)) <- zip (scriptsOf pair) (scriptsOf booting), a /= b]
        assertEqual "" ["member A", "member B"] differing
    , testCase "on: round-trips through the directive" $
        case Aeson.fromJSON (Aeson.toJSON booting) of
            Aeson.Success p -> assertEqual "" booting p
            Aeson.Error why -> assertFailure why
    , -- what the opt-out brings back: the former primary boots as one. The
      -- pass refuses, and does not send clients to either side meanwhile.
      testCase "on: a former primary that booted as one meets the two-primary rule, not a repoint" $
        assertBool "" (refuses (Pair.nextStep booting (primaryAt "0/6") (primaryAt "0/5") atOldPrimary))
    ]
  where
    booting = pair{Pair.pair_start_at_boot = Just True}
    memberNotes p = maybe [] (\a -> a.extension.notes) (opAct (Pair.member silent p Pair.A))
    at needle hay = length (takeWhile (not . isPrefixOf needle) (tails' hay))
    tails' [] = [[]]
    tails' xs@(_ : rest) = xs : tails' rest
