{-# LANGUAGE OverloadedStrings #-}

{- | Layer 0 coverage for "Salmon.Builtin.Nodes.Patroni" and the masked-unit
node it leans on: rendering, the REST verdict, and what the check reads from
@systemctl is-enabled@. The three-VM case needs the Patroni harness.
-}
module Test.PatroniSpec (tests) where

import Data.ByteString (ByteString)
import Data.List (isInfixOf)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)

import Salmon.Actions.UpDown (CheckResult (..))
import Salmon.Builtin.Nodes.Etcd (TlsFiles (..))
import Salmon.Builtin.Nodes.Patroni
import qualified Salmon.Builtin.Nodes.Systemd as Systemd
import Salmon.Builtin.Nodes.Systemd (interpretIsEnabled)
import Salmon.Builtin.Extension (Extension (..), Op, evalDeps, ignoreTrack)
import qualified Salmon.Builtin.Nodes.Binary as Binary
import Salmon.Op.Actions (Act (..))
import qualified Salmon.Op.Dag as Dag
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
import Salmon.Reporter (silent)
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
        , reloadTests
        , reloadConfirmTests
        ]
  where
    rendered = Text.unpack (renderPatroni cfg)
    has s = assertBool (s <> " in:\n" <> rendered) (s `isInfixOf` rendered)
    verdict = interpretMember "demo"
    isFailure (Failure _) = True
    isFailure _ = False
    breakOn needle hay = case Text.breakOn needle (Text.pack hay) of
        (a, b) -> (Text.unpack a, Text.unpack b)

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
            assertEqual "nodes" [reloadRef] [a.extension.ref | a <- reloads]
            assertEqual "the member stands on the reload, and only on it" [reloadRef] (Dag.dependenciesOf dag memberRef)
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
