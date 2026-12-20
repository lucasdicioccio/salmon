{-# LANGUAGE OverloadedStrings #-}

{- | Layer 0 coverage for "Salmon.Builtin.Nodes.PgBouncer.Exporter" and the two
ini keys it needs from "Salmon.Builtin.Nodes.PgBouncer" (@stats_users@,
@ignore_startup_parameters@): the command line, the unit, the passfile line,
the refusals, and that the password is read at @up@\/@check@ only. Nothing
here starts a process; the module notes say what was hand-run.
-}
module Test.PgBouncerExporterSpec (tests) where

import Control.Exception (IOException, try)
import qualified Data.ByteString as ByteString
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, testCase)

import Salmon.Builtin.Extension (Extension (..), Op, evalDeps, ignoreTrack, nodeps, op)
import qualified Salmon.Builtin.Nodes.PgBouncer as PgBouncer
import Salmon.Builtin.Nodes.PgBouncer.Exporter (ExporterConfig (..))
import qualified Salmon.Builtin.Nodes.PgBouncer.Exporter as Exporter
import qualified Salmon.Builtin.Nodes.Binary as Binary
import qualified Salmon.Builtin.Nodes.Systemd as Systemd
import qualified Salmon.Builtin.Nodes.User as User
import System.Process (CmdSpec (..), CreateProcess (..))
import Salmon.Op.Actions (Act (..))
import qualified Salmon.Op.Dag as Dag
import Salmon.Op.Ref (mkRef)
import Salmon.Reporter (silent)
import System.FilePath ((</>))
import Test.Harness (withTempDir)

tests :: TestTree
tests =
    testGroup
        "Salmon.Builtin.Nodes.PgBouncer.Exporter"
        [ testCase "the unit's bytes: env PGPASSFILE=..., the exporter, no password; after pgbouncer.service" $
            assertEqual
                ""
                "[Unit]\nDescription=Prometheus pgbouncer_exporter (from Salmon)\nAfter=network-online.target pgbouncer.service\n\n\n[Service]\nType=simple\nUser=pgbouncer-exporter\nGroup=pgbouncer-exporter\nUMask=0022\nExecStart=/usr/bin/env PGPASSFILE=/etc/pgbouncer/exporter.pgpass /usr/bin/prometheus-pgbouncer-exporter --web.listen-address=0.0.0.0:9127 --pgBouncer.connectionString=postgres://pgbouncer_stats@127.0.0.1:6432/pgbouncer?sslmode=disable --pgBouncer.pid-file=\nRestart=on-failure\nKillMode=process\nWorkingDirectory=/\n\n\n[Install]\nWantedBy=multi-user.target\n\n"
                (Systemd.render_config (Exporter.systemdConfig cfg))
        , testCase "a web configuration: --web.config.file right after the listen address, and a node waiting for the file" $ do
            let c = cfg{exporter_web_config = Just "/etc/prometheus/exporter-web.yml"}
                dag = Dag.foldDag Dag.sameRepresentative (evalDeps (Exporter.setup [] silent silent ignoreTrack ignoreTrack ignoreTrack c))
            assertEqual "" [] (Exporter.validateExporter c)
            assertEqual "" ["--web.listen-address=0.0.0.0:9127", "--web.config.file=/etc/prometheus/exporter-web.yml"] (take 2 (Exporter.exporterArgs c))
            assertEqual "" (Exporter.exporterArgs cfg) (filter (/= "--web.config.file=/etc/prometheus/exporter-web.yml") (Exporter.exporterArgs c))
            assertBool "" (Map.member (mkRef "monitoring-agent-web-config" ("/etc/prometheus/exporter-web.yml" :: FilePath)) (Dag.dagNodes dag))
        , testCase "without a web configuration, no web-config node" $
            assertEqual "" [] [t | t <- graphTexts (Exporter.setup [] silent silent ignoreTrack ignoreTrack ignoreTrack cfg), "web configuration" `Text.isInfixOf` t]
        , refuses "a relative web configuration" "web config \"web.yml\" is not an absolute path" cfg{exporter_web_config = Just "web.yml"}
        , testCase "an IPv6 listen address is bracketed" $
            assertEqual "" ["--web.listen-address=[::]:9200"] (take 1 (Exporter.exporterArgs cfg{exporter_listen_addr = "::", exporter_listen_port = 9200}))
        , testCase "the default configuration is accepted" $
            assertEqual "" [] (Exporter.validateExporter cfg)
        , refuses "a stats user that is not an identifier" "is not a plain lower-case identifier" cfg{exporter_stats_user = "Stats User"}
        , refuses "PgBouncer's own console user" "is PgBouncer's own console user" cfg{exporter_stats_user = "pgbouncer"}
        , refuses "a relative password file" "password file \"stats.pw\" is not an absolute path" cfg{exporter_password_file = "stats.pw"}
        , refuses "a passfile path with a space" "is not an absolute path" cfg{exporter_passfile = "/etc/pgbouncer/ex porter.pgpass"}
        , refuses "the passfile on the password file" "are both" cfg{exporter_passfile = "/etc/pgbouncer/stats.pw"}
        , refuses "the exporter on PgBouncer's port" "both on port 6432" cfg{exporter_listen_port = 6432}
        , refuses "a port that is not one" "port 70000 is not a port" cfg{exporter_listen_port = 70000}
        , refuses "a listen address that is not a host" "is not a host" cfg{exporter_listen_addr = "0.0.0.0 "}
        , testCase "the exporter's own account by default, not postgres" $
            assertEqual "" ("pgbouncer-exporter", "pgbouncer-exporter") (exporter_user cfg, exporter_group cfg)
        , refuses "running as postgres, the auth file's owner" "user \"postgres\" could read PgBouncer's auth file" cfg{exporter_user = "postgres", exporter_group = "postgres"}
        , refuses "running as root" "user \"root\" could read PgBouncer's auth file" cfg{exporter_user = "root", exporter_group = "root"}
        , refuses "the auth file's group" "group \"postgres\" is PgBouncer's auth file's" cfg{exporter_group = "postgres"}
        , refuses "a group that is not the account's own" "is created with a group of its own name" cfg{exporter_group = "monitoring"}
        , testCase "the account: a system user with its own group, no home, no shell" $
            assertEqual
                ""
                ["useradd", "--system", "--user-group", "--no-create-home", "--home-dir", "/nonexistent", "--shell", "/usr/sbin/nologin", "--comment", "salmon-created service user", "pgbouncer-exporter"]
                (argvOf (Binary.prepare User.runUserAdd (User.AddServiceUser "pgbouncer-exporter")))
        , testCase "the account exists before the passfile it owns and before the service" $ do
            let dag = Dag.foldDag Dag.sameRepresentative (evalDeps (Exporter.setup [] silent silent ignoreTrack ignoreTrack ignoreTrack cfg))
                account = mkRef "service-user" ("pgbouncer-exporter" :: Text)
                passfile = mkRef "file-contents" ("/etc/pgbouncer/exporter.pgpass" :: FilePath)
            assertBool "the account node is there" (Map.member account (Dag.dagNodes dag))
            assertBool "the passfile waits for it" (account `elem` Dag.dependenciesOf dag passfile)
        , testCase "an invalid configuration creates no account" $ do
            let texts = graphTexts (Exporter.setup [] silent silent ignoreTrack ignoreTrack ignoreTrack cfg{exporter_user = "postgres", exporter_group = "postgres"})
            assertBool "" (any ("refuses an invalid pgbouncer_exporter configuration" `Text.isInfixOf`) texts)
            assertBool "" (not (any ("creates a system account" `Text.isInfixOf`) texts))
        , testCase "the passfile line escapes : and \\ (the format's escape)" $
            assertEqual "" (Right "127.0.0.1:6432:pgbouncer:pgbouncer_stats:s3\\:cr\\\\et\n") (Exporter.passfileLine cfg "s3:cr\\et")
        , testCase "a password with a newline is refused, the text naming the path and not the password" $
            case Exporter.passfileLine cfg "hunter2\n" of
                Right _ -> assertBool "refused" False
                Left e -> do
                    assertBool (Text.unpack e) ("/etc/pgbouncer/stats.pw" `Text.isInfixOf` e)
                    assertBool (Text.unpack e) (not ("hunter2" `Text.isInfixOf` e))
        , testCase "renderPassfile reads the password file when run, verbatim" $
            withTempDir $ \dir -> do
                let path = dir </> "stats.pw"
                ByteString.writeFile path (Text.encodeUtf8 "pa:ss")
                rendered <- Exporter.renderPassfile cfg{exporter_password_file = path}
                assertEqual "" "127.0.0.1:6432:pgbouncer:pgbouncer_stats:pa\\:ss\n" rendered
        , testCase "a missing password file fails at up, not when the graph is built" $ do
            let c = cfg{exporter_password_file = "/nonexistent/salmon-test/stats.pw"}
                texts = graphTexts (Exporter.setup [] silent silent ignoreTrack ignoreTrack ignoreTrack c)
            assertBool "the graph builds and folds" (not (null texts))
            r <- try (Exporter.renderPassfile c) :: IO (Either IOException Text)
            assertBool "reading it now fails" (either (const True) (const False) r)
        , testCase "no help or note of the graph holds the password file's content or a digest of it" $ do
            let g = Exporter.setup [] silent silent ignoreTrack ignoreTrack ignoreTrack cfg
                passfileNodes = [e | a <- Map.elems (Dag.dagNodes (Dag.foldDag Dag.sameRepresentative (evalDeps g))), let e = extension a, "exporter.pgpass" `Text.isInfixOf` help e]
            assertBool "the passfile node is there" (not (null passfileNodes))
            -- the unit file's own content-hash is of public bytes; the passfile's contents are IO, so none
            assertEqual "" [] [t | e <- passfileNodes, t <- notes e, "content-hash" `Text.isInfixOf` t]
            assertEqual "" [] [t | t <- graphTexts g, "stats.pw" `Text.isInfixOf` t, "content-hash" `Text.isInfixOf` t]
        , testCase "the passfile and the service wait for the nodes given (PgBouncer's)" $ do
            let marker = op "marker" nodeps (\a -> a{ref = mkRef "marker" ("bouncer" :: Text)})
                dag = Dag.foldDag Dag.sameRepresentative (evalDeps (Exporter.setup [marker] silent silent ignoreTrack ignoreTrack ignoreTrack cfg))
                passfile = mkRef "file-contents" ("/etc/pgbouncer/exporter.pgpass" :: FilePath)
            assertBool "the passfile waits for it" (mkRef "marker" ("bouncer" :: Text) `elem` Dag.dependenciesOf dag passfile)
        , testCase "an invalid configuration: a refusal node before everything, no passfile" $ do
            let texts = graphTexts (Exporter.setup [] silent silent ignoreTrack ignoreTrack ignoreTrack cfg{exporter_stats_user = "pgbouncer"})
            assertBool "" (any ("refuses an invalid pgbouncer_exporter configuration" `Text.isInfixOf`) texts)
            assertBool "" (not (any ("exporter.pgpass" `Text.isInfixOf`) texts))
        , testCase "statsAuthUser is the same password file, for PgBouncer's auth file" $
            case Exporter.statsAuthUser cfg of
                PgBouncer.AuthUserPasswordFile u p -> assertEqual "" ("pgbouncer_stats", "/etc/pgbouncer/stats.pw") (u, p)
                _ -> assertBool "a password file user" False
        , testCase "the ini: stats_users and ignore_startup_parameters after admin_users, only when set" $ do
            let without = PgBouncer.renderIni bouncer
                with = PgBouncer.renderIni bouncer{PgBouncer.bouncer_stats_users = ["pgbouncer_stats"], PgBouncer.bouncer_ignore_startup_parameters = PgBouncer.exporterStartupParameters}
            assertBool "" (not ("stats_users" `Text.isInfixOf` without) && not ("ignore_startup_parameters" `Text.isInfixOf` without))
            assertEqual "" (Text.replace "admin_users = router\n" "admin_users = router\nstats_users = pgbouncer_stats\nignore_startup_parameters = extra_float_digits\n" without) with
        ]
  where
    refuses name needle c =
        testCase ("refused: " <> name) $ do
            let ps = Exporter.validateExporter c
            assertBool (show ps) (any (needle `Text.isInfixOf`) ps)

cfg :: ExporterConfig
cfg = Exporter.pgbouncerExporter "0.0.0.0" 6432 "pgbouncer_stats" "/etc/pgbouncer/stats.pw"

argvOf :: CreateProcess -> [String]
argvOf p = case cmdspec p of
    RawCommand exe args -> exe : args
    ShellCommand c -> [c]

graphTexts :: Op -> [Text]
graphTexts g = concat [help e : notes e | a <- Map.elems (Dag.dagNodes (Dag.foldDag Dag.sameRepresentative (evalDeps g))), let e = extension a]

bouncer :: PgBouncer.BouncerConfig
bouncer =
    PgBouncer.BouncerConfig
        { PgBouncer.bouncer_config_dir = "/etc/pgbouncer"
        , PgBouncer.bouncer_listen_addr = "*"
        , PgBouncer.bouncer_listen_port = 6432
        , PgBouncer.bouncer_databases = [PgBouncer.BouncerDatabase "app" (PgBouncer.UpstreamDb "10.0.0.1" 5432 "app")]
        , PgBouncer.bouncer_users = [PgBouncer.AuthUserPasswordFile "router" "/etc/pgbouncer/router.pw"]
        , PgBouncer.bouncer_pool_mode = PgBouncer.TransactionPooling
        , PgBouncer.bouncer_max_client_conn = 100
        , PgBouncer.bouncer_default_pool_size = 20
        , PgBouncer.bouncer_server_login_retry = Nothing
        , PgBouncer.bouncer_admin_users = ["router"]
        , PgBouncer.bouncer_routing_file = Nothing
        , PgBouncer.bouncer_auth = PgBouncer.ScramAuth
        , PgBouncer.bouncer_stats_users = []
        , PgBouncer.bouncer_ignore_startup_parameters = []
        }
