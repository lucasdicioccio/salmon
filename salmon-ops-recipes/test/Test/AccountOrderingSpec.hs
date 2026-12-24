{-# LANGUAGE OverloadedStrings #-}

{- | What salmon gives to an account waits for what creates that account
(feature 7c50260c): on a machine without the @postgres@ group, the copy of an
admin SQL script used to fail with @no such group@ when it ran before the
server's packages, and its neighbours had the same missing edge.

Layer 0 ('tests'): the edges, on the folded graph.

Layer 2 ('sandboxTests'): this test executable, re-executed in a disposable
container of the machine's own distribution (same C library) with no
@postgres@ account, brings an admin script and a pgBackRest configuration up
as root, once per driver. The packages are installed for real.
-}
module Test.AccountOrderingSpec (tests, sandboxTests, unlessAccountChild, ownImage) where

import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import System.Directory (createDirectoryIfMissing)
import System.Environment (getExecutablePath, lookupEnv)
import System.Exit (ExitCode (..), exitWith)
import System.FilePath (takeDirectory, (</>))
import System.IO (hPutStrLn, stderr)
import System.Process (readProcessWithExitCode)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)

import qualified Salmon.Actions.Concurrent as Concurrent
import qualified Salmon.Actions.UpDown as UpDown
import Salmon.Builtin.Extension
import qualified Salmon.Builtin.Nodes.Debian.OS as Debian
import qualified Salmon.Builtin.Nodes.Debian.Package as Debian (batchPackages)
import Salmon.Builtin.Nodes.Filesystem (File (..))
import qualified Salmon.Builtin.Nodes.Filesystem as FS
import qualified Salmon.Builtin.Nodes.Git as Git
import qualified Salmon.Builtin.Nodes.Patroni as Patroni
import qualified Salmon.Builtin.Nodes.PgBackRest as PgBackRest
import qualified Salmon.Builtin.Nodes.Postgres as Postgres
import Salmon.Builtin.Nodes.RunAs (Invoker (..), Mechanism (..), RunAs (..), asSelf)
import Salmon.Builtin.Nodes.User.Identity (User (..))
import Salmon.Op.Actions (Act (..))
import qualified Salmon.Op.Dag as Dag
import Salmon.Op.Ref (Ref, mkRef)
import qualified Salmon.Op.Rewrite as Rewrite
import Salmon.Op.Track (Track (..))
import Salmon.Reporter (reportPrint, silent)
import qualified SreBox.PostgresInit as PGInit
import qualified SreBox.PostgresTls as Tls
import Test.Harness (requireExecutable)

tests :: TestTree
tests =
    testGroup
        "files given to an account wait for what creates it (feature 7c50260c)"
        [ testCase "adminScript: the copy waits for the server's packages, not only psql's" $ do
            let g = Postgres.adminScript silent (installs "psql") 5432 database "appdb" (PreExisting script)
            assertWaits g (copyRef script) ["postgres", "psql"]
        , testCase "adminScriptAs: the copy waits for the invoker's identity, whatever the account" $ do
            let inv = Invoker (installs "psql") (RunAsUser ViaSudo (User "pgadmin")) (installs "identity")
                g = Postgres.adminScriptAs silent inv 5432 ignoreTrack "appdb" (PreExisting script)
            assertWaits g (copyRef script) ["identity", "psql"]
        , testCase "adminScriptAs through self gives the copy to nobody: it waits for its directories only" $ do
            let g = Postgres.adminScriptAs silent (asSelf (installs "psql")) 5432 database "appdb" (PreExisting script)
                dag = foldOf g
                kinds = [a.shorthand | r <- Set.toList (below dag (copyRef script)), Just a <- [Dag.representativeOf dag r]]
            assertEqual "" ["directory", "directory"] kinds
        , testCase "pgBackRest: log, repository and secrets wait for its install" $ do
            let g = PgBackRest.configuration (installs "pgbackrest") pgbackrest
            mapM_ (\p -> assertWaits g (ownedRef p) ["pgbackrest"]) ["/var/log/pgbackrest", "/srv/archive", secretsFile]
        , testCase "Patroni: the credentials and Postgres' configuration directory wait for its install" $ do
            let g = Patroni.patroniMember silent ignoreTrack (installs "patroni") patroni
            mapM_ (\p -> assertWaits g (ownedRef p) ["patroni"]) ["/etc/patroni/secrets.yml", Patroni.pgConfigDir patroni]
        , testCase "Postgres TLS material waits for postgresql-common" $ do
            let g = Tls.postgresClientCertAuth silent (installs "psql") (installs "pg_ctlcluster") ignoreTrack clientCerts
            mapM_ (\p -> assertWaits g (ownedRef p) ["pg_ctlcluster"]) ["/tls/server.pem", "/tls/server.key", "/tls/ca.pem"]
        , testCase "git: a clone directory given to an account waits for the invoker's identity" $ do
            let inv = Invoker ignoreTrack (RunAsUser ViaRunuser (User "builder")) (installs "identity")
                g = Git.repo silent inv (Git.Repo "/srv/src" "app" (Git.Remote "https://git.invalid/app") (Git.Branch "main"))
            assertWaits g (mkRef "directory" ("/srv/src/app" :: FilePath)) ["identity"]
        ]
  where
    script = "migrations/001.sql"
    -- a database standing on a server its own package installs
    database :: Track' Postgres.DatabaseName
    database = Track $ \_ -> op "database" (deps [op "server" (deps [install "postgres"]) (\a -> a{ref = mkRef "server" ()})]) (\a -> a{ref = mkRef "database" ()})

assertWaits :: Op -> Ref -> [Text] -> IO ()
assertWaits g r names = do
    let dag = foldOf g
    assertBool ("the node is there: " <> show r) (Map.member r (Dag.dagNodes dag))
    mapM_ (\n -> assertBool (show r <> " waits for the install of " <> Text.unpack n) (installRef n `Set.member` below dag r)) names

foldOf :: Op -> Dag.Dag Extension
foldOf = Dag.foldDag Dag.sameRepresentative . evalDeps

below :: Dag.Dag Extension -> Ref -> Set.Set Ref
below dag = go Set.empty . Dag.dependenciesOf dag
  where
    go seen [] = seen
    go seen (r : rest)
        | r `Set.member` seen = go seen rest
        | otherwise = go (Set.insert r seen) (Dag.dependenciesOf dag r <> rest)

copyRef :: FilePath -> Ref
copyRef path = mkRef "file-copy" (path, Postgres.adminScriptCopyPath path)

ownedRef :: FilePath -> Ref
ownedRef = mkRef "file-ownership"

installs :: Text -> Track' a
installs name = Track (const (install name))

install :: Text -> Op
install name = op "install" nodeps (\a -> a{ref = installRef name})

installRef :: Text -> Ref
installRef = mkRef "install"

secretsFile :: FilePath
secretsFile = "/etc/pgbackrest/conf.d/secrets.conf"

pgbackrest :: PgBackRest.PgBackRestConfig
pgbackrest =
    PgBackRest.PgBackRestConfig
        { PgBackRest.pbr_stanza = "demo"
        , PgBackRest.pbr_pg_path = "/var/lib/postgresql/16/main"
        , PgBackRest.pbr_pg_port = 5432
        , PgBackRest.pbr_repo = PgBackRest.PosixRepo "/srv/archive"
        , PgBackRest.pbr_retention_full = 2
        , PgBackRest.pbr_global = []
        , PgBackRest.pbr_stanza_options = []
        , PgBackRest.pbr_config_file = "/etc/pgbackrest/pgbackrest.conf"
        , PgBackRest.pbr_secrets_file = Just secretsFile
        , PgBackRest.pbr_log_path = "/var/log/pgbackrest"
        , PgBackRest.pbr_user = "postgres"
        , PgBackRest.pbr_run_as = Nothing
        , PgBackRest.pbr_binary = "/usr/bin/pgbackrest"
        }

patroni :: Patroni.PatroniConfig
patroni =
    Patroni.PatroniConfig
        { Patroni.pat_scope = "demo"
        , Patroni.pat_namespace = "/service/"
        , Patroni.pat_name = "n1"
        , Patroni.pat_etcd_hosts = ["10.0.0.1:2379"]
        , Patroni.pat_etcd_tls = Nothing
        , Patroni.pat_rest_listen = "0.0.0.0:8008"
        , Patroni.pat_rest_connect_address = "10.0.0.1:8008"
        , Patroni.pat_pg_version = "16"
        , Patroni.pat_pg_cluster = "main"
        , Patroni.pat_pg_listen = "0.0.0.0:5432"
        , Patroni.pat_pg_connect_address = "10.0.0.1:5432"
        , Patroni.pat_pg_hba = []
        , Patroni.pat_bootstrap_parameters = Patroni.defaultBootstrapParameters
        , Patroni.pat_config_dir = "/etc/patroni"
        , Patroni.pat_secrets_file = "/etc/patroni/secrets.yml"
        , Patroni.pat_user = "postgres"
        , Patroni.pat_binary = "/usr/bin/patroni"
        , Patroni.pat_ready_timeout_seconds = 60
        , Patroni.pat_archive = Nothing
        , Patroni.pat_tags = Patroni.noTags
        , Patroni.pat_failsafe_at_bootstrap = True
        }

clientCerts :: Tls.PostgresClientCertConfig
clientCerts =
    Tls.PostgresClientCertConfig
        { Tls.pgcc_cluster = "main"
        , Tls.pgcc_port = 5432
        , Tls.pgcc_tls = Postgres.ServerTls "/tls/server.pem" "/tls/server.key" "/tls/ca.pem"
        , Tls.pgcc_owner = "postgres"
        , Tls.pgcc_clients = [Tls.ClientAccess "app" "appdb" "10.0.0.0/8"]
        }

-------------------------------------------------------------------------------

sandboxTests :: TestTree
sandboxTests =
    testGroup
        "files given to an account a package creates (Layer 2, a container without the account)"
        [ testCase "the sequential driver" (inContainer "sequential")
        , testCase "the concurrent driver" (inContainer "concurrent")
        ]

childEnv :: String
childEnv = "SALMON_TEST_ACCOUNT_ORDERING_CHILD"

-- | One container per run, removed with it ('--rm').
inContainer :: String -> IO ()
inContainer driver = requireExecutable "podman" $ do
    image <- ownImage
    case image of
        Nothing -> skipped "this machine is neither Debian nor Ubuntu: no image shares its C library"
        Just img -> do
            exe <- getExecutablePath
            let podman args = readProcessWithExitCode "podman" (["run", "--rm", "-v", exe <> ":/salmon-test:ro"] <> args) ""
                script =
                    unlines
                        [ "set -e"
                        , "if getent group postgres; then echo 'the image has a postgres group'; exit 4; fi"
                        , "mkdir -p /w /etc/pgbackrest/conf.d"
                        , "echo 'CREATE TABLE IF NOT EXISTS probe (x int);' > " <> childScript
                        , "echo '[global]' > " <> secretsFile
                        , "/salmon-test"
                        , "stat -c '%G %a' " <> Postgres.adminScriptCopyPath childScript
                        , "stat -c '%U %a' " <> secretsFile <> " /srv/archive /var/log/pgbackrest"
                        , "runuser -u postgres -- psql -tAc \"SELECT to_regclass('probe')\" appdb"
                        ]
            (probe, _, _) <- podman [img, "/salmon-test", "--help"]
            if probe /= ExitSuccess
                then skipped ("this executable does not start in " <> img)
                else do
                    (code, out, err) <- podman ["-e", childEnv <> "=" <> driver, "-e", "LANG=C.UTF-8", "-e", "DEBIAN_FRONTEND=noninteractive", img, "bash", "-c", script]
                    case code of
                        ExitSuccess ->
                            assertEqual "owners, modes, and the script's table" ["postgres 640", "postgres 600", "postgres 750", "postgres 750", "probe"] (lastN 5 (lines out))
                        ExitFailure n -> assertFailure (unlines (("exit " <> show n) : lastN 60 (lines (out <> err))))
  where
    skipped why = hPutStrLn stderr ("SKIPPED: " <> why)
    lastN n xs = drop (length xs - n) xs

-- | This machine's distribution as an image, @docker.io\/library\/ubuntu:26.04@.
ownImage :: IO (Maybe String)
ownImage = do
    (_, out, _) <- readProcessWithExitCode "sh" ["-c", ". /etc/os-release && echo \"$ID $VERSION_ID\""] ""
    pure $ case words out of
        [d, v] | d `elem` ["debian", "ubuntu"] -> Just ("docker.io/library/" <> d <> ":" <> v)
        _ -> Nothing

childScript :: FilePath
childScript = "/w/probe.sql"

{- | Run the suite, unless this process is the child in the container: then
bring 'childGraph' up with the driver 'childEnv' names.

The directories come first in the graph, so that the sequential driver too
reaches the files before the packages unless an edge says otherwise.
The concurrent run batches the packages, as salmon's binaries do under
@run serve@: two apt-gets at once would fight over dpkg's lock.
-}
unlessAccountChild :: IO () -> IO ()
unlessAccountChild suite = do
    child <- lookupEnv childEnv
    case child of
        Nothing -> suite
        Just driver -> do
            createDirectoryIfMissing True "/w"
            let dag = foldOf childGraph
                batched = Rewrite.computedDag (Rewrite.rewrite [Debian.batchPackages reportPrint] (Rewrite.wholeGraph dag) dag)
            ok <-
                if driver == "sequential"
                    then UpDown.upDag UpDown.alwaysRequired reportPrint dag
                    else Concurrent.upDagConcurrent UpDown.alwaysRequired reportPrint Concurrent.noMailboxes Nothing batched
            exitWith (if ok then ExitSuccess else ExitFailure 3)

childGraph :: Op
childGraph =
    op "account-ordering" (deps (fmap dir directories <> [script, PgBackRest.configuration (Debian.installWith "pgbackrest") pgbackrest])) id
  where
    dir = FS.dir . FS.Directory
    directories = [Postgres.adminScriptDir, takeDirectory (Postgres.adminScriptCopyPath childScript), "/srv" </> "archive", "/var/log/pgbackrest"]
    script = Postgres.adminScript reportPrint Debian.psql 5432 (Track (PGInit.setupNakedPG reportPrint)) "appdb" (PreExisting childScript)
