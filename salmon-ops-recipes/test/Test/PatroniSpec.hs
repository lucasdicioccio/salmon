{-# LANGUAGE OverloadedStrings #-}

{- | Layer 0 coverage for "Salmon.Builtin.Nodes.Patroni" and the masked-unit
node it leans on: rendering, the REST verdict, and what the check reads from
@systemctl is-enabled@. The three-VM case needs the Patroni harness.
-}
module Test.PatroniSpec (tests) where

import Data.ByteString (ByteString)
import Control.Monad (forM_)
import Data.List (isInfixOf)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Test.Tasty (TestTree, testGroup)
import Test.QuickCheck (chooseInt, conjoin, counterexample, elements, forAll, listOf, oneof, vectorOf, (=/=), (===), (==>))
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)
import Test.Tasty.QuickCheck (testProperty)

import Salmon.Actions.UpDown (CheckResult (..))
import Salmon.Builtin.Nodes.Etcd (TlsFiles (..))
import Salmon.Builtin.Nodes.Patroni
import qualified Salmon.Builtin.Nodes.Patroni.PreferredLeader as PL
import qualified Salmon.Builtin.Nodes.Patroni.RollingMaintenance as RM
import qualified Salmon.Builtin.Nodes.Systemd as Systemd
import Salmon.Builtin.Nodes.Systemd (interpretIsEnabled)
import Salmon.Builtin.Extension (Extension (..), Op, evalDeps, ignoreTrack)
import qualified Salmon.Builtin.Nodes.Binary as Binary
import qualified Salmon.Builtin.NodeLog as NodeLog
import Salmon.Op.Actions (Act (..), Actions (..))
import qualified Salmon.Op.Dag as Dag
import Salmon.Op.OpGraph (OpGraph (..))
import Salmon.Op.Ref (mkRef)
import Control.Concurrent (forkIO, threadDelay)
import Control.Exception (IOException, SomeException, displayException, try)
import qualified Data.ByteString as ByteString
import Data.IORef (modifyIORef', newIORef, readIORef)
import qualified Data.Map.Strict as Map
import Data.Time (defaultTimeLocale, formatTime)
import Data.Time.Clock.POSIX (POSIXTime, getPOSIXTime, posixSecondsToUTCTime)
import System.Directory (doesFileExist)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Process.ListLike (CmdSpec (..), CreateProcess (..))
import Salmon.Reporter (ReporterM (..), silent)
import Test.SharedDirSpec (assertOnSharedDir)
import Test.SystemdSpec (authoredServiceNotes)

tests :: TestTree
tests =
    testGroup
        "Salmon.Builtin.Nodes.Patroni"
        [ testCase "run down disables patroni.service: its service node carries one note, the default down of an authored service (feature 1760ba6f)" $
            assertEqual "" [["run down disables patroni.service (systemctl disable --now), so /etc/systemd/system/multi-user.target.wants/patroni.service does not dangle"]] (authoredServiceNotes (patroniMember silent ignoreTrack ignoreTrack cfg))
        , -- Systemd.Service grew a hardening field (feature 2c7439ad); noHardening must render
          -- nothing, since a changed unit file restarts the running service.
          testCase "the unit file renders the bytes it rendered before Systemd.Service had hardening (feature 2c7439ad)" $
            assertEqual
                ""
                "[Unit]\nDescription=Patroni (from Salmon)\nAfter=network-online.target\n\n\n[Service]\nType=simple\nUser=postgres\nGroup=postgres\nUMask=0022\nExecStart=/usr/bin/patroni /etc/patroni\nRestart=on-failure\nKillMode=process\nWorkingDirectory=/var/lib/postgresql\n\n\n[Install]\nWantedBy=multi-user.target\n\n"
                (Systemd.render_config (unitConfig cfg))
        , testCase "the config declares the scope, the member and the common layout" $ do
            has "scope: \"demo\""
            has "name: \"n2\""
            has "data_dir: \"/var/lib/postgresql/16/main\""
            has "config_dir: \"/etc/postgresql/16/main\""
            has "bin_dir: \"/usr/lib/postgresql/16/bin\""
        , testCase "etcd is v3, with its TLS paths as given" $ do
            has "etcd3:"
            has "hosts: \"10.0.0.1:2379,10.0.0.2:2379\""
            has "cacert: \"/pki/ca.crt\""
            assertBool "no v2 section" (not ("\netcd:" `isInfixOf` rendered))
        , testCase "plain etcd has no TLS keys" $
            assertBool "" (not ("cacert" `isInfixOf` Text.unpack (renderPatroni cfg{pat_etcd_tls = Nothing})))
        , testCase "no credential is rendered" $ do
            assertBool "" (not ("password" `isInfixOf` rendered))
            assertBool "" (not ("authentication" `isInfixOf` rendered))
        , testCase "the render is sensitive to a change" $
            assertBool "" (renderPatroni cfg /= renderPatroni cfg{pat_name = "n3"})
        , testCase "bootstrap parameters carry wal_log_hints and the hba lines" $ do
            has "wal_log_hints: \"on\""
            has "- \"host replication repl 10.0.0.0/24 scram-sha-256\""
        , localReplicationTests
        , testCase "pg_hba is local configuration, which a replica reads too, not bootstrap's" $ do
            let (bootstrap, local) = breakOn "\npostgresql:\n" rendered
            assertBool bootstrap (not ("pg_hba" `isInfixOf` bootstrap))
            assertBool local ("  pg_hba:\n    - \"host replication repl" `isInfixOf` local)
        , testCase "the Debian unit to mask is the cluster's own" $
            assertEqual "" "postgresql@16-main.service" (debianClusterUnit cfg)
        , testCase "running and healthy is Success, whatever the role" $ do
            assertEqual "leader" Success (verdict 200 (body "running" "master"))
            assertEqual "replica" Success (verdict 200 (body "running" "replica"))
        , testCase "running while /health fails is a Failure" $
            assertBool "" (isFailure (verdict 503 (body "running" "replica")))
        , testCase "transitional states are Unknown, not Failure" $ do
            assertEqual "starting" Unknown (verdict 503 (body "starting" "replica"))
            assertEqual "restarting" Unknown (verdict 503 (body "restarting" "master"))
        , testCase "an uninitialised member is Unknown" $
            assertEqual "" Unknown (verdict 503 (body "stopped" "uninitialized"))
        , testCase "stopped and crashed are Failures naming the state" $ do
            assertBool "" (isFailure (verdict 503 (body "stopped" "replica")))
            case verdict 503 (body "crashed" "replica") of
                Failure why -> assertBool (Text.unpack why) ("crashed" `isInfixOf` Text.unpack why)
                other -> assertFailure (show other)
        , testCase "another scope is a Failure" $
            assertBool "" (isFailure (interpretMember "other" 200 (body "running" "replica")))
        , testCase "pending_restart does not change the verdict" $
            assertEqual "" Success (verdict 200 "{\"state\":\"running\",\"role\":\"replica\",\"pending_restart\":true,\"patroni\":{\"scope\":\"demo\"}}")
        , testCase "garbage is a Failure, not an exception" $
            assertBool "" (isFailure (verdict 200 "nope"))
        , testCase "is-enabled: only masked is satisfied" $ do
            assertEqual "masked" Success (interpretIsEnabled "masked\n")
            assertBool "disabled" (isFailure (interpretIsEnabled "disabled\n"))
            assertBool "enabled" (isFailure (interpretIsEnabled "enabled\n"))
            assertBool "runtime mask" (isFailure (interpretIsEnabled "masked-runtime\n"))
            assertEqual "nothing said" Unknown (interpretIsEnabled "")
        , testCase "patroni.yml stands on a shared configuration directory, which also holds the pre-provisioned secrets" $
            assertOnSharedDir "/etc/patroni" (patroniMember silent ignoreTrack ignoreTrack cfg)
        , readyWaitTests
        , reloadTests
        , reloadConfirmTests
        , startSettingsTests
        ]
  where
    rendered = Text.unpack (renderPatroni cfg)
    has s = assertBool (s <> " in:\n" <> rendered) (s `isInfixOf` rendered)
    verdict = interpretMember "demo"
    isFailure (Failure _) = True
    isFailure _ = False
    breakOn needle hay = case Text.breakOn needle (Text.pack hay) of
        (a, b) -> (Text.unpack a, Text.unpack b)

{- | 'readyStep', the member's readiness wait, on timed observations
(seconds, health, @GET \/patroni@ body; 'Nothing' for an API that does not
answer). The quiet limit is 120 s, as the control plane declares it, and the
overall limit is 'defaultMemberOptions''s.
-}
readyWaitTests :: TestTree
readyWaitTests =
    testGroup
        "waitReady: a member gives up only after the quiet limit with no progress (PR 453's turn-up)"
        [ testCase "a replica whose base backup outlasts the quiet limit is waited for (the 3-VM turn-up that failed)" $
            -- n2 of the second 3-VM run of PR 453: the API answers late, the replica waits for its
            -- leader, then pg_basebackup waits for the leader's spread checkpoint (200 s here),
            -- then Postgres replays and starts streaming; the old fixed 120 s gave up with "no verdict"
            assertEqual "" (Just Ready) . fmap fst . run $
                [(t, Nothing) | t <- [0 .. 4]]
                    <> [(t, Just (503, body "stopped" "uninitialized")) | t <- [5 .. 9]]
                    <> [(t, Just (503, body "creating replica" "uninitialized")) | t <- [10 .. 210]]
                    <> [(t, Just (503, body "starting" "replica")) | t <- [211 .. 320]]
                    <> [(321, Just (200, body "running" "replica"))]
        , testCase "each new phase restarts the quiet clock: starting gets the full quiet limit after the base backup" $
            case run ([(t, Just (503, body "creating replica" "uninitialized")) | t <- [0 .. 500]] <> [(t, Just (503, body "starting" "replica")) | t <- [501 .. 700]]) of
                Just (GiveUp why, t) -> do
                    assertEqual "gave up 120 s after starting began" 621 t
                    assertBool (Text.unpack why) ("still starting" `Text.isInfixOf` why)
                    assertBool (Text.unpack why) ("no progress for 120 s" `Text.isInfixOf` why)
                other -> assertFailure (show other)
        , testCase "a member stuck in a transitional state gives up after the quiet limit, naming the state, not \"no verdict\" alone" $
            case run [(t, Just (503, body "restarting" "master")) | t <- [0 .. 300]] of
                Just (GiveUp why, t) -> do
                    assertEqual "" 120 t
                    assertBool (Text.unpack why) ("still restarting" `Text.isInfixOf` why)
                other -> assertFailure (show other)
        , testCase "flapping between two seen phases is not progress" $
            case run [(t, Just (503, body (if even t then "starting" else "crashed") "replica")) | t <- [0 .. 300 :: Int]] of
                Just (GiveUp _, t) -> assertEqual "120 s after the second phase was first seen" 121 t
                other -> assertFailure (show other)
        , testCase "a failure keeps its own reason at the deadline" $
            case run [(t, Nothing) | t <- [0 .. 300]] of
                Just (GiveUp why, t) -> do
                    assertEqual "" 120 t
                    assertBool (Text.unpack why) ("not answering" `Text.isInfixOf` why)
                other -> assertFailure (show other)
        , testCase "a base backup that never ends gives up at the overall limit" $
            case run [(t, Just (503, body "creating replica" "uninitialized")) | t <- [0, 10 .. 4000]] of
                Just (GiveUp why, t) -> do
                    assertEqual "" 3600 t
                    assertBool (Text.unpack why) ("creating replica" `Text.isInfixOf` why)
                other -> assertFailure (show other)
        , testCase "a running, healthy member is ready on the first look" $
            assertEqual "" (Just (Ready, 0)) (run [(0, Just (200, body "running" "master"))])
        , testCase "the overall limit is an option: the default is an hour, and it renders nothing" $ do
            assertEqual "" 3600 (mo_bootstrap_wait_seconds defaultMemberOptions)
            let shown o = [(a.extension.ref, a.extension.help, a.extension.notes) | a <- graphNodes o]
            assertEqual "every node's ref, help and notes" (shown (patroniMember silent ignoreTrack ignoreTrack cfg)) (shown (patroniMemberWith defaultMemberOptions{mo_bootstrap_wait_seconds = 60} silent ignoreTrack ignoreTrack cfg))
        ]
  where
    -- the first verdict that is not KeepWaiting, with its time; Nothing when the observations run out first
    run :: [(Int, Maybe (Int, ByteString))] -> Maybe (ReadyStep, Int)
    run = go (readyWaitFrom 0)
      where
        go _ [] = Nothing
        go w ((t, o) : rest) =
            let (v, phase) = case o of
                    Nothing -> (Failure "REST API not answering: connection refused", Nothing)
                    Just (h, b) -> (interpretMember "demo" h b, memberPhase b)
             in case readyStep 120 (mo_bootstrap_wait_seconds defaultMemberOptions) w (fromIntegral t) v phase of
                    KeepWaiting w' -> go w' rest
                    done -> Just (done, t)

{- | The reload of a running Patroni when @patroni.yml@ changed under it
(feature bb2a56c9): where it sits in the member's graph, what it shows, its
verdict, and its check and @up@ against real files with @systemctl show@'s
lines given.
-}
reloadTests :: TestTree
reloadTests =
    testGroup
        "configReload: patroni.yml changes reach the running member by a reload (feature bb2a56c9)"
        [ testCase "one reload node per member, between the member and patroni.service, keyed by patroni.yml" $ do
            let dag = foldOf (patroniMember silent ignoreTrack ignoreTrack cfg)
                reloadRef = mkRef "patroni-config-reload" ("/etc/patroni/patroni.yml" :: FilePath)
                memberRef = mkRef "patroni-member" ("demo" :: Text, "n2" :: Text)
                serviceRef = mkRef "systemd-unit" ("patroni.service" :: Text)
                reloads = [a | a <- Map.elems (Dag.dagNodes dag), a.shorthand == "patroni-config-reload"]
                restartRef = mkRef "patroni-start-settings-restart" ("/etc/patroni/patroni.yml" :: FilePath)
            assertEqual "nodes" [reloadRef] [a.extension.ref | a <- reloads]
            assertEqual "the member stands on the start-settings restart, and only on it" [restartRef] (Dag.dependenciesOf dag memberRef)
            assertEqual "which stands on the reload, and only on it" [reloadRef] (Dag.dependenciesOf dag restartRef)
            assertEqual "the reload stands on the service" [serviceRef] (Dag.dependenciesOf dag reloadRef)
            assertEqual "no conflict" 0 (length (Dag.dagConflicts dag))
        , testCase "its help and notes: a reload, never a restart; pending parameters left pending; patroni.yml's content-hash, the file node's" $ do
            let nodes = graphNodes (patroniMember silent ignoreTrack ignoreTrack cfg)
                [reload] = [a | a <- nodes, a.shorthand == "patroni-config-reload"]
                fileHashes = [n | a <- nodes, a.extension.ref == mkRef "file-contents" ("/etc/patroni/patroni.yml" :: FilePath), n <- a.extension.notes, "content-hash: " `Text.isPrefixOf` n]
            assertEqual "help" "reloads Patroni (never restarts it) when /etc/patroni/patroni.yml changed after Patroni read it" reload.extension.help
            assertEqual
                "notes"
                [ "SIGHUP to Patroni's main process; Postgres is reloaded by Patroni, not restarted"
                , "a parameter that needs a restart is left pending (pending_restart); nothing here restarts"
                , "patroni.yml " <> mconcat (take 1 fileHashes)
                ]
                reload.extension.notes
            assertEqual "the file node shows one content-hash" 1 (length fileHashes)
        , testCase "an unchanged declaration shows the same reload node; a changed hba line or parameter changes its notes (Stale under run serve)" $ do
            let notesOf c = [a.extension.notes | a <- graphNodes (patroniMember silent ignoreTrack ignoreTrack c), a.shorthand == "patroni-config-reload"]
            assertEqual "same declaration" (notesOf cfg) (notesOf cfg)
            assertBool "hba" (notesOf cfg /= notesOf cfg{pat_pg_hba = pat_pg_hba cfg <> ["host all all 127.0.0.1/32 scram-sha-256"]})
            assertBool "a local parameter" (notesOf cfg /= notesOf cfg{pat_archive = Just (Archive [] True "archive" "restore" Nothing)})
        , testCase "the verdict: unchanged since the start, or reloaded since, is Success; changed and not reloaded is a Failure" $ do
            let obs = ReloadObservation (Just "active") (Just 100) (Just (50, "h1")) Nothing
            assertEqual "written before Patroni started" Success (reloadVerdict obs)
            assertEqual "written in the microsecond Patroni started" Success (reloadVerdict obs{ro_config = Just (100, "h1")})
            assertBool "written after, never reloaded" (isFailure (reloadVerdict obs{ro_config = Just (150, "h1")}))
            assertEqual "written after, that content reloaded" Success (reloadVerdict obs{ro_config = Just (150, "h1"), ro_recorded = Just "h1"})
            assertBool "written after, older content reloaded" (isFailure (reloadVerdict obs{ro_config = Just (150, "h2"), ro_recorded = Just "h1"}))
            assertEqual "not running: nothing to reload" Success (reloadVerdict obs{ro_active_state = Just "inactive", ro_config = Just (150, "h2")})
            assertEqual "failed: nothing to reload" Success (reloadVerdict obs{ro_active_state = Just "failed", ro_config = Just (150, "h2")})
            assertEqual "starting" Unknown (reloadVerdict obs{ro_active_state = Just "activating", ro_config = Just (150, "h2")})
            assertEqual "running, start unreadable" Unknown (reloadVerdict obs{ro_started = Nothing})
            assertBool "no patroni.yml" (isFailure (reloadVerdict obs{ro_config = Nothing}))
        , testCase "no reload when unchanged: on real files, up signals once after a change, and never again until the next change" $
            withSystemTempDirectory "patroni-reload" $ \tmp -> do
                let yml = tmp </> "patroni.yml"
                    marker = tmp </> ".patroni.yml.reloaded"
                    verdictAt started = reloadVerdict <$> observeReloadAt yml marker ["ActiveState=active", "ExecMainStartTimestamp=" <> showTimestamp started]
                    write t = ByteString.writeFile yml (Text.encodeUtf8 t)
                write (renderPatroni cfg)
                started <- (+ 1) <$> getPOSIXTime
                assertEqual "Patroni started after the file was written" Success =<< verdictAt started
                -- the declaration changes after Patroni started
                threadDelay 20000
                write (renderPatroni cfg{pat_pg_hba = ["host all all 127.0.0.1/32 scram-sha-256"]})
                -- what systemctl shows has microseconds; the file was written well after this start
                let before = started - 2
                assertBool "changed after the start" . isFailure =<< verdictAt before
                signals <- newIORef (0 :: Int)
                let up = reloadAt yml marker (modifyIORef' signals (+ 1))
                up
                assertEqual "signalled once" 1 =<< readIORef signals
                assertEqual "reloaded: satisfied" Success =<< verdictAt before
                -- the same bytes written again (the inode changed, the content did not): still satisfied
                write (renderPatroni cfg{pat_pg_hba = ["host all all 127.0.0.1/32 scram-sha-256"]})
                assertEqual "same bytes rewritten" Success =<< verdictAt before
                -- another change: one more reload, then satisfied again
                write (renderPatroni cfg)
                assertBool "changed again" . isFailure =<< verdictAt before
                up
                assertEqual "signalled twice in all" 2 =<< readIORef signals
                assertEqual "satisfied again" Success =<< verdictAt before
        , testCase "a signal that fails records nothing" $
            withSystemTempDirectory "patroni-reload" $ \tmp -> do
                let yml = tmp </> "patroni.yml"
                    marker = tmp </> ".patroni.yml.reloaded"
                ByteString.writeFile yml "scope: demo\n"
                r <- try (reloadAt yml marker (ioError (userError "no main process")))
                assertBool "rethrown" (either (\(_ :: IOException) -> True) (const False) r)
                assertBool "no marker" . not =<< doesFileExist marker
        , testCase "the marker is a dot file beside patroni.yml, which Patroni does not load (it loads *.yml and *.yaml)" $
            assertEqual "" "/etc/patroni/.patroni.yml.reloaded" (reloadMarkerFile cfg)
        , testCase "the signal is SIGHUP to patroni.service's main process only" $
            assertEqual "" ["systemctl", "kill", "--kill-whom=main", "--signal=SIGHUP", "patroni.service"] (argvOf (Systemd.SignalMain Systemd.System "patroni.service" "SIGHUP"))
        ]
  where
    isFailure (Failure _) = True
    isFailure _ = False
    showTimestamp :: POSIXTime -> Text
    showTimestamp t = Text.pack (formatTime defaultTimeLocale "%a %Y-%m-%d %H:%M:%S%Q UTC" (posixSecondsToUTCTime t))
    argvOf call = case cmdspec (Binary.prepare Systemd.callSystemctl call) of
        RawCommand exe args -> exe : args
        ShellCommand line -> [line]

{- | The wait after the reload's signal, and its report (feature 3ab5b375,
the owner's answer on PR 450): against real files, with Patroni's rewrite
of @postgresql.conf@ played by the test and @GET /patroni@ given.
-}
reloadConfirmTests :: TestTree
reloadConfirmTests =
    testGroup
        "configReload waits for Patroni to apply the reload, then reports pending_restart (feature 3ab5b375)"
        [ testCase "a rewritten postgresql.conf confirms the reload; the report names the pending parameters, never their values" $
            withSystemTempDirectory "patroni-confirm" $ \tmp -> do
                let conf = tmp </> "postgresql.conf"
                ByteString.writeFile conf "include 'postgresql.base.conf'\n"
                said <- newIORef []
                wait <- confirmReloadAt 10 0 conf (pure (Right ["archive_mode", "shared_buffers"])) (\t -> modifyIORef' said (t :))
                -- Patroni's cycle comes round a second later and rewrites the file
                _ <- forkIO (threadDelay 1100000 >> ByteString.writeFile conf "include 'postgresql.base.conf'\nwork_mem = '8MB'\n")
                wait
                lines' <- readIORef said
                assertEqual "one line said" 1 (length lines')
                let [l] = lines'
                assertBool ("applied: " <> Text.unpack l) ("Patroni applied the reload after " `Text.isPrefixOf` l)
                assertBool ("names: " <> Text.unpack l) ("pending_restart: yes (archive_mode, shared_buffers)" `Text.isInfixOf` l)
                assertBool ("says the etcd3 section waits for a start: " <> Text.unpack l) ("read only at Patroni's start" `Text.isInfixOf` l)
                assertBool "no value" (not ("8MB" `Text.isInfixOf` l))
        , testCase "an untouched postgresql.conf is not confirmed: the wait throws at its deadline and up records no marker" $
            withSystemTempDirectory "patroni-confirm" $ \tmp -> do
                let yml = tmp </> "patroni.yml"
                    marker = tmp </> ".patroni.yml.reloaded"
                    conf = tmp </> "postgresql.conf"
                ByteString.writeFile yml "scope: demo\n"
                ByteString.writeFile conf "include 'postgresql.base.conf'\n"
                signals <- newIORef (0 :: Int)
                r <- try (reloadAtConfirming yml marker (confirmReloadAt 2 0 conf (pure (Right [])) (const (pure ()))) (modifyIORef' signals (+ 1)))
                case r of
                    Left (e :: SomeException) -> assertBool (displayException e) ("did not rewrite" `isInfixOf` displayException e)
                    Right () -> assertFailure "confirmed without a rewrite"
                assertEqual "signalled once" 1 =<< readIORef signals
                assertBool "no marker: the next pass signals again" . not =<< doesFileExist marker
        , testCase "the order: the confirmation observes before the signal, waits after it, and the marker comes last" $
            withSystemTempDirectory "patroni-confirm" $ \tmp -> do
                let yml = tmp </> "patroni.yml"
                    marker = tmp </> ".patroni.yml.reloaded"
                ByteString.writeFile yml "scope: demo\n"
                events <- newIORef []
                let ev e = modifyIORef' events (e :)
                    markerThere = doesFileExist marker
                reloadAtConfirming yml marker (ev "observe" >> pure (markerThere >>= \m -> ev (if m then "wait (marker)" else "wait"))) (ev "signal")
                assertEqual "" ["observe", "signal", "wait"] . reverse =<< readIORef events
                assertBool "marker written" =<< markerThere
        , testCase "pending_restart from GET /patroni: the reasons' names sorted, a bare flag, none, garbage" $ do
            assertEqual "reasons" (Right ["archive_mode", "shared_buffers"]) (parsePending "{\"state\":\"running\",\"pending_restart\":true,\"pending_restart_reason\":{\"shared_buffers\":{\"old_value\":\"128MB\",\"new_value\":\"256MB\"},\"archive_mode\":{\"old_value\":\"off\",\"new_value\":\"on\"}}}")
            assertEqual "flag without reasons" (Right ["?"]) (parsePending "{\"state\":\"running\",\"pending_restart\":true}")
            assertEqual "none" (Right []) (parsePending "{\"state\":\"running\",\"role\":\"replica\"}")
            assertBool "garbage" (either (const True) (const False) (parsePending "<html>"))
        , testCase "the report: none, unknown" $ do
            assertBool "none" ("pending_restart: no." `Text.isInfixOf` reloadReport 4 (Right []))
            assertBool "unknown" ("pending_restart: unknown (REST API not answering" `Text.isInfixOf` reloadReport 4 (Left "REST API not answering: x"))
            assertBool "seconds" ("after 4 s" `Text.isInfixOf` reloadReport 4 (Right []))
        , testCase "the deadline is above Patroni's loop_wait plus one cycle; the settling time above Patroni's one-second sleep" $ do
            assertBool "deadline" (reloadConfirmSeconds >= 10 + 10 + 10)
            assertBool "settle" (reloadSettleMicros > 1000000)
        ]

{- | The rolling Patroni restart for the settings a reload does not apply
(feature 3ab5b375, the owner's answer on PR 453): the node, the section and
its fingerprint, the verdict, the record against real files, and the step
over a cluster given.
-}
startSettingsTests :: TestTree
startSettingsTests =
    testGroup
        "startSettingsRestart: a changed etcd3 section restarts Patroni, rolling (feature 3ab5b375)"
        [ testCase "its help and notes: only etcd3, one at a time, never a leader named; the etcd3 section's content-hash" $ do
            let [n] = [a | a <- graphNodes (patroniMember silent ignoreTrack ignoreTrack cfg), a.shorthand == "patroni-start-settings-restart"]
            assertEqual "help" "restarts Patroni, rolling (replicas first, the leader after a switchover by Patroni), when the etcd3 section of /etc/patroni/patroni.yml changed after Patroni started" n.extension.help
            assertEqual
                "notes"
                [ "only etcd3 hosts, protocol and TLS paths, which a reload does not apply; everything else is reloaded"
                , "one member at a time; never names a leader, never decides a member is dead"
                , "etcd3 content-hash: " <> startSettingsFingerprint (renderPatroni cfg)
                ]
                n.extension.notes
            assertBool "no leader named" (not (any ("n1" `Text.isInfixOf`) (n.extension.help : n.extension.notes)))
        , testCase "patroni.yml and every other node render as before: the file node's ref, help and notes are the file's own" $ do
            let fileNodes o = [(a.extension.ref, a.extension.help, a.extension.notes) | a <- graphNodes o, a.extension.ref == mkRef "file-contents" ("/etc/patroni/patroni.yml" :: FilePath)]
            assertEqual "one file node" 1 (length (fileNodes (patroniMember silent ignoreTrack ignoreTrack cfg)))
            assertEqual "options change nothing rendered" (fileNodes (patroniMember silent ignoreTrack ignoreTrack cfg)) (fileNodes (patroniMemberWith defaultMemberOptions{mo_rest_credentials_file = Just "/etc/patroni/rest.cred"} silent ignoreTrack ignoreTrack cfg))
        , testCase "the section is etcd3 alone: hosts and TLS paths change its fingerprint, an hba line, a tag or the scope do not" $ do
            let fp c = startSettingsFingerprint (renderPatroni c)
            assertEqual
                "the section"
                (Text.unlines ["etcd3:", "  hosts: \"10.0.0.1:2379,10.0.0.2:2379\"", "  protocol: \"https\"", "  cacert: \"/pki/ca.crt\"", "  cert: \"/pki/c.crt\"", "  key: \"/pki/c.key\""])
                (startSettingsSection (renderPatroni cfg))
            assertBool "hosts" (fp cfg /= fp cfg{pat_etcd_hosts = ["10.0.0.1:2379", "10.0.0.3:2379"]})
            assertBool "TLS paths" (fp cfg /= fp cfg{pat_etcd_tls = Just (TlsFiles "/pki/ca.crt" "/pki/c2.crt" "/pki/c2.key")})
            assertBool "TLS off" (fp cfg /= fp cfg{pat_etcd_tls = Nothing})
            assertEqual "hba" (fp cfg) (fp cfg{pat_pg_hba = ["host all all 127.0.0.1/32 scram-sha-256"]})
            assertEqual "tags" (fp cfg) (fp cfg{pat_tags = dedicatedMember "backup"})
            assertEqual "no etcd3 section" "" (startSettingsSection "scope: demo\nname: n2\n")
        , testCase "the verdict: unchanged since the start, the same section recorded, no record, not running: Success; a different section recorded for this start: Failure" $ do
            let obs = StartSettingsObservation (Just "active") (Just "T100") (Just 100) (Just (150, "e2")) (Just ("T100", "e1"))
            assertBool "changed after the start, recorded with another section" (isFailure (startSettingsVerdict obs))
            assertEqual "recorded with the same section (an hba change)" Success (startSettingsVerdict obs{sso_recorded = Just ("T100", "e2")})
            assertEqual "written before Patroni started" Success (startSettingsVerdict obs{sso_config = Just (50, "e2")})
            assertEqual "a record for an earlier process: nothing proven, no restart" Success (startSettingsVerdict obs{sso_recorded = Just ("T90", "e1")})
            assertEqual "no record: nothing proven, no restart" Success (startSettingsVerdict obs{sso_recorded = Nothing})
            assertEqual "not running" Success (startSettingsVerdict obs{sso_active_state = Just "inactive"})
            assertEqual "starting" Unknown (startSettingsVerdict obs{sso_active_state = Just "activating"})
            assertEqual "start unreadable" Unknown (startSettingsVerdict obs{sso_started = Nothing})
            assertBool "no patroni.yml" (isFailure (startSettingsVerdict obs{sso_config = Nothing}))
        , testCase "on real files: the record made before a rewrite; an hba change needs no restart, an etcd3 change does, a restart satisfies it" $
            withSystemTempDirectory "patroni-start" $ \tmp -> do
                let yml = tmp </> "patroni.yml"
                    marker = tmp </> ".patroni.yml.started"
                    shown t = ["ActiveState=active", "ExecMainStartTimestamp=" <> showTimestamp t]
                    verdictAt t = startSettingsVerdict <$> observeStartSettingsAt yml marker (shown t)
                    -- what the amended file node does: record, then write
                    rewrite t c = recordStartSettingsAt yml marker (shown t) >> ByteString.writeFile yml (Text.encodeUtf8 (renderPatroni c))
                ByteString.writeFile yml (Text.encodeUtf8 (renderPatroni cfg))
                threadDelay 20000
                started <- getPOSIXTime
                threadDelay 20000
                assertEqual "Patroni started after the file" Success =<< verdictAt started
                assertBool "no record before any rewrite" . not =<< doesFileExist marker
                rewrite started cfg{pat_pg_hba = ["host all all 127.0.0.1/32 scram-sha-256"]}
                assertBool "recorded" =<< doesFileExist marker
                assertEqual "an hba change: the record says the same etcd3 section" Success =<< verdictAt started
                rewrite started cfg{pat_etcd_hosts = ["10.0.0.9:2379"]}
                assertBool "an etcd3 change after the start: a restart is due" . isFailure =<< verdictAt started
                rewrite started cfg{pat_etcd_hosts = ["10.0.0.8:2379"]}
                assertBool "the record for this process is kept: still due" . isFailure =<< verdictAt started
                rewrite started cfg
                assertEqual "back to what Patroni started with: nothing due" Success =<< verdictAt started
                rewrite started cfg{pat_etcd_hosts = ["10.0.0.9:2379"]}
                threadDelay 20000
                restarted <- getPOSIXTime
                assertEqual "Patroni restarted after the file: nothing due" Success =<< verdictAt restarted
        , testCase "no record when Patroni is not running, or when the file on disk is newer than its process (it may not have read it)" $
            withSystemTempDirectory "patroni-start" $ \tmp -> do
                let yml = tmp </> "patroni.yml"
                    marker = tmp </> ".patroni.yml.started"
                ByteString.writeFile yml (Text.encodeUtf8 (renderPatroni cfg))
                now <- getPOSIXTime
                recordStartSettingsAt yml marker ["ActiveState=inactive", "ExecMainStartTimestamp=" <> showTimestamp (now + 5)]
                assertBool "inactive" . not =<< doesFileExist marker
                recordStartSettingsAt yml marker ["ActiveState=active", "ExecMainStartTimestamp=" <> showTimestamp (now - 60)]
                assertBool "file newer than the process" . not =<< doesFileExist marker
        , testCase "the restart is systemctl restart patroni.service; the marker is a dot file Patroni does not load" $ do
            assertEqual "" ["systemctl", "restart", "patroni.service"] (argvOf (Systemd.Up Systemd.System "patroni.service"))
            assertEqual "" "/etc/patroni/.patroni.yml.started" (startSettingsMarkerFile cfg)
        , testCase "GET /cluster's api_url as host:port; https and a missing one left out" $
            assertEqual
                ""
                [("n1", "10.0.0.1:8008"), ("n2", "10.0.0.2:8008")]
                (parseApiAddresses "{\"members\":[{\"name\":\"n1\",\"api_url\":\"http://10.0.0.1:8008/patroni\"},{\"name\":\"n2\",\"api_url\":\"http://10.0.0.2:8008/patroni\"},{\"name\":\"n3\",\"api_url\":\"https://10.0.0.3:8008/patroni\"},{\"name\":\"n4\"}]}")
        , testCase "postmaster_start_time as Patroni writes it" $ do
            assertEqual "" (Just 1798096916.5) (parsePostmasterStart "{\"postmaster_start_time\":\"2026-12-24 07:21:56.5+00:00\"}")
            assertEqual "another offset" (Just 1798096916) (parsePostmasterStart "{\"postmaster_start_time\":\"2026-12-24 08:21:56+01:00\"}")
            assertEqual "absent" Nothing (parsePostmasterStart "{\"state\":\"running\"}")
        , testCase "the step: a stale replica restarts itself, when every member is healthy" $ do
            assertEqual "" (RM.Restart "n2") (startSettingsStep "demo" "n2" (Just 1000) (view [("n1", "leader", 10), ("n2", "replica", 10), ("n3", "replica", 10)]))
            assertEqual "another member restarting: hold" True (isHold (startSettingsStep "demo" "n2" (Just 1000) (view [("n1", "leader", 10), ("n2", "replica", 10), ("n3", "starting", 10)])))
            assertEqual "no leader: hold" True (isHold (startSettingsStep "demo" "n2" (Just 1000) (view [("n1", "replica", 10), ("n2", "replica", 10)])))
        , testCase "the step: the leader waits for every replica to restart after the given time, then switches over, never to a replica not restarted" $ do
            assertEqual "a replica not restarted since: wait for it" (RM.Restart "n3") (startSettingsStep "demo" "n1" (Just 1000) (view [("n1", "leader", 10), ("n2", "replica", 2000), ("n3", "replica", 10)]))
            assertEqual "every replica restarted since: switch over" (RM.SwitchOverTo "n1" "n2") (startSettingsStep "demo" "n1" (Just 1000) (view [("n1", "leader", 10), ("n2", "replica", 2000), ("n3", "replica", 2100)]))
            assertEqual "the leader's start unreadable: hold" True (isHold (startSettingsStep "demo" "n1" Nothing (view [("n1", "leader", 10), ("n2", "replica", 2000)])))
            assertEqual "a lone leader: no candidate, left alone" True (isHold (startSettingsStep "demo" "n1" (Just 1000) (view [("n1", "leader", 10)])))
        , testCase "the time a replica must have restarted after: this member's patroni.yml change, or its Patroni start once it held for that file" $ do
            -- Patroni started at 100, patroni.yml changed at 5000
            assertEqual "strict: the file's change" (Just 5000) (replicasRestartedAfter (Just (5000, "fp")) Nothing (Just 100))
            assertEqual "held for this file: relaxed, Patroni's start" (Just 100) (replicasRestartedAfter (Just (5000, "fp")) (Just (ctimeKey 5000)) (Just 100))
            assertEqual "held for an earlier file: strict" (Just 5000) (replicasRestartedAfter (Just (5000, "fp")) (Just (ctimeKey 4000)) (Just 100))
            assertEqual "no file: nothing (holds)" Nothing (replicasRestartedAfter Nothing Nothing (Just 100))
            assertEqual "the held file's path" "/etc/patroni/.patroni.yml.restart-held" (startSettingsHeldFile cfg)
        , testCase "the step, as on the three VMs: replicas whose Postgres restarted after the leader's Patroni (a switchover, a rejoin) but before this change are not counted as restarted" $ do
            -- the leader's Patroni started at 100; n2's and n3's Postgres at 3000 and 3100 (step (b)); patroni.yml changed at 5000
            let vms = view [("n1", "leader", 10), ("n2", "replica", 3000), ("n3", "replica", 3100)]
            assertEqual "strict: wait for n2" (RM.Restart "n2") (startSettingsStep "demo" "n1" (replicasRestartedAfter (Just (5000, "fp")) Nothing (Just 100)) vms)
            assertEqual "after a hold for this file: switch over" (RM.SwitchOverTo "n1" "n2") (startSettingsStep "demo" "n1" (replicasRestartedAfter (Just (5000, "fp")) (Just (ctimeKey 5000)) (Just 100)) vms)
        ]
  where
    isFailure (Failure _) = True
    isFailure _ = False
    isHold (RM.Hold _) = True
    isHold _ = False
    showTimestamp :: POSIXTime -> Text
    showTimestamp t = Text.pack (formatTime defaultTimeLocale "%a %Y-%m-%d %H:%M:%S%Q UTC" (posixSecondsToUTCTime t))
    argvOf call = case cmdspec (Binary.prepare Systemd.callSystemctl call) of
        RawCommand exe args -> exe : args
        ShellCommand line -> [line]
    -- members by name, role (or a state other than running for a replica) and postmaster start
    view :: [(Text, Text, POSIXTime)] -> StartSettingsView
    view ms =
        StartSettingsView
            { ssv_observation =
                RM.Observation
                    (PL.ClusterView (Just "demo") [PL.Member n (roleOf r) (Just (stateOf r)) (Just 0) False | (n, r, _) <- ms] False)
                    [(n, Right (RM.MemberStatus (Just n) (Just "demo") (Just 170000) False)) | (n, _, _) <- ms]
            , ssv_postmaster_started = [(n, Just t) | (n, _, t) <- ms]
            , ssv_addresses = [(n, n <> ":8008") | (n, _, _) <- ms]
            }
    roleOf r = if r == "leader" then "leader" else "replica"
    stateOf r
        | r `elem` ["leader", "replica"] = if r == "leader" then "running" else "streaming"
        | otherwise = r

{- | Whether a declaration lets Patroni's replication connection to its own
Postgres in, without which a cut-off leader never rejoins ("Test.PatroniPartitionSpec").
-}
localReplicationTests :: TestTree
localReplicationTests =
    testGroup
        "pg_hba and Patroni's own replication connection"
        [ testCase "the network's lines do not admit it: the connection comes from 127.0.0.1" $ do
            judged (Just False) network
            judged (Just False) ["host all all 127.0.0.1/32 scram-sha-256"]
            judged (Just False) ["local all all peer", "local replication all peer", "host replication all ::1/128 md5"]
        , testCase "the forms that admit it" $
            forM_ ["127.0.0.1/32", "127.0.0.0/8", "0.0.0.0/0", "all", "samehost", "127.0.0.1 255.255.255.255", "127.0.0.0 255.0.0.0"] $ \a ->
                judged (Just True) (network <> ["host replication all " <> a <> " scram-sha-256"])
        , testCase "the first line that matches decides" $ do
            judged (Just False) ["host replication all 127.0.0.1/32 reject", "host replication all all scram-sha-256"]
            judged (Just False) ["host replication all 127.0.0.0 255.0.0.0 reject", "host replication all all scram-sha-256"]
            judged (Just True) ["host replication all 127.0.0.1/32 scram-sha-256", "host all,replication all all reject"]
        , testCase "what the lines alone do not say is not judged" $ do
            judged Nothing []
            forM_
                [ "host replication replicator 127.0.0.1/32 scram-sha-256"
                , "hostssl replication all 127.0.0.1/32 scram-sha-256"
                , "host replication all localhost scram-sha-256"
                , "host @dbs all 127.0.0.1/32 scram-sha-256"
                , "include more.conf"
                ]
                (\l -> judged Nothing [l])
        , testCase "comments and blank lines are passed over" $
            judged (Just False) ["", "# host replication all 127.0.0.1/32 md5", "host all all all md5 # replication"]
        , testCase "where Patroni connects: localhost, or the only address Postgres listens on" $ do
            assertEqual "" ["localhost", "localhost", "localhost", "10.0.0.2", "::1"] [localReplicationHost cfg{pat_pg_listen = l} | l <- ["0.0.0.0:5432", "*:5432", "10.0.0.2,127.0.0.1:5432", "10.0.0.2:5432", "::1:5432"]]
            assertEqual "the network's line covers it then" (Just True) (localReplicationAdmitted cfg{pat_pg_listen = "10.0.0.2:5432", pat_pg_hba = ["host replication all 10.0.0.0/24 md5"]})
            assertEqual "not IPv4" Nothing (localReplicationAdmitted cfg{pat_pg_listen = "::1:5432", pat_pg_hba = network})
        , testProperty "a network admits exactly the addresses that share its first bits" $
            forAll (vectorOf 4 (chooseInt (0, 255))) $ \net -> forAll (chooseInt (0, 32)) $ \bits -> forAll (vectorOf 4 (chooseInt (0, 255))) $ \other ->
                let dotted = Text.intercalate "." . fmap (Text.pack . show)
                    binary = concatMap (\o -> [odd (o `div` (2 ^ k)) | k <- [7, 6 .. 0 :: Int]])
                    -- half the time an address that shares some bits, so that both answers are seen
                    ours = take 2 net <> drop 2 other
                 in conjoin
                        [ localReplicationAdmitted cfg{pat_pg_listen = dotted a <> ":5432", pat_pg_hba = ["host replication all " <> dotted net <> "/" <> Text.pack (show bits) <> " md5"]}
                            === Just (take bits (binary a) == take bits (binary net))
                        | a <- [ours, other]
                        , dotted a `notElem` ["0.0.0.0", "127.0.0.1"]
                        ]
        , testProperty "lines that do not match change nothing, before or after" $
            forAll unrelated $ \before -> forAll unrelated $ \after -> forAll (elements [[], admitting, ["host replication all 127.0.0.1/32 reject"], ["host replication r 127.0.0.1/32 md5"]]) $ \ls ->
                not (null (before <> after <> ls)) ==>
                    localReplicationAdmitted cfg{pat_pg_hba = before <> ls <> after}
                        === (if null ls then Just False else localReplicationAdmitted cfg{pat_pg_hba = ls})
        , testProperty "the warning is there exactly when the connection is surely refused, and the line it names cures it" $
            forAll (oneof [unrelated, (<> admitting) <$> unrelated]) $ \ls ->
                let c = cfg{pat_pg_hba = ls}
                 in case localReplicationWarning c of
                        Nothing -> localReplicationAdmitted c =/= Just False
                        Just w ->
                            conjoin
                                [ localReplicationAdmitted c === Just False
                                , counterexample (Text.unpack w) (Text.isInfixOf (Text.concat admitting) w)
                                , localReplicationAdmitted c{pat_pg_hba = ls <> admitting} === Just True
                                ]
        , testCase "bringing a member up says it, in the member's own report, and still waits for the member" $ do
            let c = cfg{pat_scope = "says-local-replication", pat_rest_connect_address = "127.0.0.1:1", pat_ready_timeout_seconds = 1}
            (r, said) <- upSaying c
            assertBool ("no member there: " <> show r) (either (("did not become healthy" `isInfixOf`) . show) (const False) r)
            assertEqual "the warning" (maybe [] pure (localReplicationWarning c)) said
            (_, quiet) <- upSaying c{pat_pg_hba = c.pat_pg_hba <> admitting}
            assertEqual "nothing to say" [] quiet
        ]
  where
    -- the sinks are the process's, and other tests run beside this one: only this member's lines
    upSaying :: PatroniConfig -> IO (Either NotRunning (), [Text])
    upSaying c = do
        seen <- newIORef []
        r <- NodeLog.withSink (ReporterM (\l -> modifyIORef' seen (l :))) $ try $ case (patroniMember silent ignoreTrack ignoreTrack c).node of
            Actions a -> a.extension.up
            Actionless -> pure ()
        ls <- readIORef seen
        pure (r, [l.lineText | l <- reverse ls, l.lineRef == mkRef "patroni-member" (c.pat_scope, c.pat_name)])
    judged expected ls = assertEqual (show ls) expected (localReplicationAdmitted cfg{pat_pg_hba = ls})
    network = ["local all all peer", "host all all 10.0.0.0/24 scram-sha-256", "host replication replicator 10.0.0.0/24 scram-sha-256"]
    admitting = ["host replication all 127.0.0.1/32 scram-sha-256"]
    unrelated =
        listOf . elements $
            network <> ["host replication all 192.168.0.0/16 reject", "host all all all md5", "hostssl replication all 10.1.2.3/32 cert", "host sameuser all samehost md5", "host replication all fe80::/10 md5"]

foldOf :: Op -> Dag.Dag Extension
foldOf = Dag.foldDag Dag.sameRepresentative . evalDeps

graphNodes :: Op -> [Act Extension]
graphNodes = Map.elems . Dag.dagNodes . foldOf

body :: Text -> Text -> ByteString
body st role =
    Text.encodeUtf8 ("{\"state\":\"" <> st <> "\",\"role\":\"" <> role <> "\",\"patroni\":{\"scope\":\"demo\"}}")

cfg :: PatroniConfig
cfg =
    PatroniConfig
        { pat_scope = "demo"
        , pat_namespace = "/service/"
        , pat_name = "n2"
        , pat_etcd_hosts = ["10.0.0.1:2379", "10.0.0.2:2379"]
        , pat_etcd_tls = Just (TlsFiles "/pki/ca.crt" "/pki/c.crt" "/pki/c.key")
        , pat_rest_listen = "0.0.0.0:8008"
        , pat_rest_connect_address = "10.0.0.2:8008"
        , pat_pg_version = "16"
        , pat_pg_cluster = "main"
        , pat_pg_listen = "0.0.0.0:5432"
        , pat_pg_connect_address = "10.0.0.2:5432"
        , pat_pg_hba = ["host replication repl 10.0.0.0/24 scram-sha-256"]
        , pat_bootstrap_parameters = defaultBootstrapParameters
        , pat_config_dir = "/etc/patroni"
        , pat_secrets_file = "/etc/patroni/secrets.yml"
        , pat_user = "postgres"
        , pat_binary = "/usr/bin/patroni"
        , pat_ready_timeout_seconds = 60
        , pat_archive = Nothing
        , pat_tags = noTags
        , pat_failsafe_at_bootstrap = True
        }
