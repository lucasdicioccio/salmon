{- | @salmon-migrator config template|clone@ and their connection-string form.

Layer 0: the directives existing seeds print are pinned byte for byte (the
bytes were taken from the binary before @--conninfo@ existed); the
connection-string parser ("Salmon.Builtin.Nodes.Postgres.Remote".@adminFromConninfo@)
and its refusals, whose error text never quotes the string; the public text
of the connection-string graph.

Layer 2 (rootless podman, @postgres:16-alpine@ reached over TCP only, skipped
loudly without @podman@ or @psql@): the migrator's own remote build, from
the fixture migrations, through 'Migrator.Ops.remoteBuildTemplate' with the
tools not installed through apt (@psql@ and @openssl@ must be on PATH).
-}
module Test.MigratorSpec (tests) where

import Control.Exception (bracket)
import Control.Monad (void)
import Data.Functor.Identity (runIdentity)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import qualified Data.Aeson as Aeson
import qualified Data.ByteString.Lazy.Char8 as LChar8
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time.Clock.POSIX (getPOSIXTime)
import qualified Network.Socket as Socket
import Options.Applicative (defaultPrefs, execParserPure, info, renderFailure)
import qualified Options.Applicative as Opt
import Options.Generic (ParseRecord (..))
import System.Directory (copyFile, createDirectoryIfMissing, findExecutable)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
import System.IO.Temp (withSystemTempDirectory)
import System.Environment (getEnvironment)
import System.Process (CmdSpec (..), CreateProcess (..), readCreateProcessWithExitCode, readProcessWithExitCode)
import Test.QuickCheck (choose, elements, forAll, vectorOf, (===))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)
import Test.Tasty.QuickCheck (testProperty)

import Salmon.Actions.UpDown (CheckResult (..))
import qualified Salmon.Actions.UpDown as UpDown
import Salmon.Builtin.Extension
import Salmon.Builtin.Nodes.Binary (Command (..))
import qualified Salmon.Builtin.Nodes.Postgres as Postgres
import qualified Salmon.Builtin.Nodes.Postgres.Remote as Remote
import Salmon.Op.Actions (Act (..))
import Salmon.Op.Configure (Configure (..))
import qualified Salmon.Op.Dag as Dag
import Salmon.Op.Track (run)
import Salmon.Reporter (Reporter, ReporterM (..))

import Migrator (configure, program)
import Migrator.Ops (ownershipSql, remoteBuildTemplate, remoteCloneOp)
import Migrator.Seed (Seed)
import Migrator.Spec (Spec (..))

tests :: TestTree
tests =
    testGroup
        "salmon-migrator template and clone"
        [ testGroup "existing seeds print the same directives" goldenTests
        , testGroup "connection strings" conninfoTests
        , testGroup "the connection-string graph" graphTests
        , testCase "Layer 2: template and clone over a connection string (podman, TCP only)" remoteLifecycle
        , testCase "Layer 2: the same through a CREATEDB CREATEROLE admin, not a superuser (podman, TCP only)" nonSuperuserLifecycle
        ]

-------------------------------------------------------------------------------

parseSeed :: [String] -> Either String Seed
parseSeed args = case execParserPure defaultPrefs (info parseRecord mempty) args of
    Opt.Success s -> Right s
    Opt.Failure f -> Left (fst (renderFailure f "salmon-migrator"))
    Opt.CompletionInvoked _ -> Left "completion"

directiveOf :: [String] -> IO LChar8.ByteString
directiveOf args = case parseSeed args of
    Left e -> assertFailure e >> pure ""
    Right s -> Aeson.encode <$> gen configure s

specOf :: [String] -> IO Spec
specOf args = case parseSeed args of
    Left e -> assertFailure e >> fail e
    Right s -> gen configure s

templateArgs :: [String]
templateArgs =
    [ "template"
    , "--superuser-root"
    , "test/fixtures/migrator/superuser"
    , "--owner-root"
    , "test/fixtures/migrator/owner"
    , "--db"
    , "fixture_tpl"
    , "--db-owner"
    , "fixture_owner"
    , "--db-passfile"
    , "/var/lib/salmon/fixture_owner.pass"
    , "--db-extra-user"
    , "reader"
    ]

-- | Printed by @salmon-migrator config@ at 541d6f3, before @--conninfo@.
goldenTests :: [TestTree]
goldenTests =
    [ testCase "config template" $
        directiveOf templateArgs
            >>= assertEqual
                "template"
                "{\"tag\":\"BuildTemplate\",\"templateAsOwner\":{\"setup_database\":\"fixture_tpl\",\"setup_extra_users\":[[\"reader\",\"/var/lib/salmon/reader.pass\"]],\"setup_migration\":{\"node\":{\"path\":\"test/fixtures/migrator/owner/tip.sql\"},\"preds\":{\"contents\":[{\"node\":{\"path\":\"test/fixtures/migrator/owner/base.sql\"},\"preds\":{\"contents\":[],\"tag\":\"Vertices\"}}],\"tag\":\"Vertices\"}},\"setup_tmp_secret_path\":\"/var/lib/salmon/fixture_owner.pass\",\"setup_user\":\"fixture_owner\"},\"templateAsSuperUser\":{\"setup_database\":\"fixture_tpl\",\"setup_extra_users\":[[\"reader\",\"/var/lib/salmon/reader.pass\"]],\"setup_migration\":{\"node\":{\"path\":\"test/fixtures/migrator/superuser/tip.sql\"},\"preds\":{\"contents\":[],\"tag\":\"Vertices\"}},\"setup_tmp_secret_path\":\"/var/lib/salmon/fixture_owner.pass\",\"setup_user\":\"fixture_owner\"},\"templateFingerprint\":\"d3ff724a79c0008a97f3c4c811db8ad923d6cfbabcc3f9f1980675cf6d36d8c0\"}"
    , testCase "config migrate" $
        directiveOf ["migrate", "--superuser-root", "test/fixtures/migrator/superuser", "--owner-root", "test/fixtures/migrator/owner", "--db", "fixture_db", "--db-owner", "fixture_owner", "--db-passfile", "/var/lib/salmon/fixture_owner.pass"]
            >>= assertEqual
                "migrate"
                "{\"migrateAsOwner\":{\"setup_database\":\"fixture_db\",\"setup_extra_users\":[],\"setup_migration\":{\"node\":{\"path\":\"test/fixtures/migrator/owner/tip.sql\"},\"preds\":{\"contents\":[{\"node\":{\"path\":\"test/fixtures/migrator/owner/base.sql\"},\"preds\":{\"contents\":[],\"tag\":\"Vertices\"}}],\"tag\":\"Vertices\"}},\"setup_tmp_secret_path\":\"/var/lib/salmon/fixture_owner.pass\",\"setup_user\":\"fixture_owner\"},\"migrateAsSuperUser\":{\"setup_database\":\"fixture_db\",\"setup_extra_users\":[],\"setup_migration\":{\"node\":{\"path\":\"test/fixtures/migrator/superuser/tip.sql\"},\"preds\":{\"contents\":[],\"tag\":\"Vertices\"}},\"setup_tmp_secret_path\":\"/var/lib/salmon/fixture_owner.pass\",\"setup_user\":\"fixture_owner\"},\"tag\":\"Migrate\"}"
    , testCase "config clone --retain" $
        directiveOf ["clone", "--db", "preview_x", "--template", "fixture_tpl", "--db-owner", "fixture_owner", "--retain"]
            >>= assertEqual "retained" "{\"cloneRetention\":\"Retain\",\"cloneSpec\":{\"clone_database\":\"preview_x\",\"clone_owner\":\"fixture_owner\",\"clone_template\":\"fixture_tpl\"},\"tag\":\"Clone\"}"
    , testCase "config clone" $
        directiveOf ["clone", "--db", "preview_y", "--template", "fixture_tpl"]
            >>= assertEqual "discarded" "{\"cloneRetention\":\"Discard\",\"cloneSpec\":{\"clone_database\":\"preview_y\",\"clone_owner\":null,\"clone_template\":\"fixture_tpl\"},\"tag\":\"Clone\"}"
    , testCase "migrate takes no --conninfo" $
        assertBool "refused" (either (const True) (const False) (parseSeed ["migrate", "--db", "d", "--db-owner", "o", "--db-passfile", "p", "--conninfo", "host=h user=u", "--admin-password-file", "f"]))
    ]

-------------------------------------------------------------------------------

parsed :: Text -> Either Text Remote.Admin
parsed s = Remote.adminFromConninfo s "/run/admin.pass"

-- | host, port, user, dbname and options of a parsed admin.
shape :: Remote.Admin -> (Text, Int, Text, Text, [(Text, Text)])
shape a = (Remote.adminHost a, Remote.adminPort a, (Remote.admin_conn a).connstring_user.userRole, (Remote.admin_conn a).connstring_db.getDatabase, Remote.admin_options a)

conninfoTests :: [TestTree]
conninfoTests =
    [ testCase "keyword/value, quoted values, libpq defaults" $ do
        assertEqual "plain" (Right ("db.internal", 6543, "admin", "postgres", [("sslmode", "verify-full")])) (shape <$> parsed "host=db.internal port=6543 user=admin dbname=postgres sslmode=verify-full")
        assertEqual "quoted, spaced" (Right ("db", 5432, "ad min", "it's", [])) (shape <$> parsed "host = db  user='ad min' dbname='it\\'s'")
        assertEqual "dbname defaults to the user" (Right ("db", 5432, "admin", "admin", [])) (shape <$> parsed "host=db user=admin")
        assertEqual "the last of a repeated keyword" (Right ("b", 5432, "u", "u", [])) (shape <$> parsed "host=a host=b user=u")
        assertEqual "the password file is the one given" (Right "/run/admin.pass") ((.connstring_user_pass) . Remote.admin_conn <$> parsed "host=db user=admin")
    , testCase "URIs" $ do
        assertEqual "full" (Right ("db.internal", 6543, "admin", "postgres", [("sslmode", "verify-full"), ("connect_timeout", "5")])) (shape <$> parsed "postgresql://admin@db.internal:6543/postgres?sslmode=verify-full&connect_timeout=5")
        assertEqual "postgres:// and defaults" (Right ("db", 5432, "admin", "admin", [])) (shape <$> parsed "postgres://admin@db")
        assertEqual "ipv6, percent-encoding" (Right ("::1", 5433, "a@b", "my db", [])) (shape <$> parsed "postgresql://a%40b@[::1]:5433/my%20db")
        assertEqual "user as a parameter" (Right ("db", 5432, "admin", "x", [])) (shape <$> parsed "postgresql://db/x?user=admin")
    , testCase "refusals" $ do
        let refused s = assertBool (Text.unpack s) (either (const True) (const False) (parsed s))
        mapM_
            refused
            [ "host=db user=admin password=x"
            , "host=db user=admin PASSWORD=x"
            , "host=db user=admin sslpassword=x"
            , "host=db user=admin passfile=/home/u/.pgpass"
            , "postgresql://admin:x@db/postgres"
            , "postgresql://admin@db/postgres?password=x"
            , "host=a,b user=admin"
            , "host=db port=5432,5433 user=admin"
            , "postgresql://admin@a:5432,b:5432/postgres"
            , "user=admin"
            , "host=db"
            , "host=db user=admin port=abc"
            , "host=db user=admin port=70000"
            , "host=db user='admin"
            , "host=db user"
            , "postgresql://admin@db/%zz"
            ]
    , testProperty "a password is refused and never quoted in the error" $
        forAll genSecret $ \secret ->
            let attempts =
                    [ "host=db user=admin password='" <> secret <> "'"
                    , "host=db user=admin password=" <> secret
                    , "postgresql://admin:" <> secret <> "@db/postgres"
                    , "postgresql://admin@db/postgres?password=" <> secret
                    , "host=db user=admin sslpassword=" <> secret <> " dbname=x"
                    , "host=db user='" <> secret -- unterminated: the error must not quote the fragment
                    ]
             in [either (\e -> secret `Text.isInfixOf` e) (const True) (parsed s) | s <- attempts] === fmap (const False) attempts
    , testCase "options are rendered after the declared keywords are taken out, a password never" $ do
        Right a <- pure (parsed "sslmode=require host=db user=admin dbname=postgres")
        assertEqual "conninfo" "sslmode='require' host='db' port='5432' user='admin' dbname='postgres'" (Remote.conninfo a)
    , testCase "config clone --conninfo prints a RemoteClone holding the password file's path only" $ do
        d <- directiveOf ["clone", "--db", "p", "--template", "t", "--conninfo", "postgresql://admin@db:6543/postgres?sslmode=verify-full", "--admin-password-file", "/run/admin.pass"]
        assertEqual
            "directive"
            "{\"remoteCloneAdmin\":{\"admin_conn\":{\"connstring_db\":\"postgres\",\"connstring_server\":{\"serverHost\":\"db\",\"serverPort\":6543},\"connstring_user\":\"admin\",\"connstring_user_pass\":\"/run/admin.pass\"},\"admin_options\":[[\"sslmode\",\"verify-full\"]]},\"remoteCloneRetention\":\"Discard\",\"remoteCloneSpec\":{\"clone_database\":\"p\",\"clone_owner\":null,\"clone_template\":\"t\"},\"tag\":\"RemoteClone\"}"
            d
    , testCase "--conninfo needs --admin-password-file, and a password is refused at config" $ do
        assertBool "missing file" (either (const True) (const False) (parseSeed ["clone", "--db", "p", "--template", "t", "--conninfo", "host=db user=admin"]))
        case parseSeed ["clone", "--db", "p", "--template", "t", "--conninfo", "host=db user=admin password=hunter2", "--admin-password-file", "/f"] of
            Right _ -> assertFailure "accepted a password"
            Left e -> assertBool "the error does not quote it" (not ("hunter2" `Text.isInfixOf` Text.pack e))
    ]
  where
    genSecret = do
        n <- choose (12, 24)
        Text.pack . ("Zq" <>) <$> vectorOf n (elements (['a' .. 'z'] <> ['A' .. 'Z'] <> ['0' .. '9']))

-------------------------------------------------------------------------------

nodesOf :: Op -> [Act Extension]
nodesOf o = Map.elems (Dag.dagNodes (Dag.foldDag Dag.sameRepresentative (evalDeps o)))

nodeOf :: Text -> Op -> Act Extension
nodeOf prefix o = case [a | a <- nodesOf o, prefix `Text.isPrefixOf` a.shorthand] of
    [a] -> a
    as -> error ("expected one " <> Text.unpack prefix <> " node, got " <> show (length as))

graphTests :: [TestTree]
graphTests =
    [ testCase "config template --conninfo: same setups and fingerprint as without, at the admin's site" $ do
        local <- specOf templateArgs
        remote <- specOf (templateArgs <> ["--conninfo", "host=db.internal user=admin dbname=postgres sslmode=verify-full", "--admin-password-file", "/run/admin.pass"])
        case (local, remote) of
            (BuildTemplate s1 o1 fp1, RemoteBuildTemplate a s2 o2 fp2) -> do
                assertEqual "fingerprint" fp1 fp2
                assertEqual "superuser setup" (Aeson.encode s1) (Aeson.encode s2)
                assertEqual "owner setup" (Aeson.encode o1) (Aeson.encode o2)
                assertEqual "site" "db.internal:5432" (Remote.adminSite a)
                let t = nodeOf "pg-remote-template" (run program remote)
                assertEqual "help" "builds template database fixture_tpl at db.internal:5432" t.extension.help
                assertEqual "notes" ["built from inputs " <> fp2, "rebuilt from nothing whenever the inputs change"] t.extension.notes
                assertEqual "ref" (Remote.databaseRef a "fixture_tpl") t.extension.ref
            _ -> assertFailure "expected BuildTemplate, then RemoteBuildTemplate"
    , testCase "config clone --conninfo: the remote clone node" $ do
        remote <- specOf ["clone", "--db", "p", "--template", "t", "--retain", "--conninfo", "host=db user=admin", "--admin-password-file", "/run/admin.pass"]
        let c = nodeOf "pg-remote-clone" (run program remote)
        assertEqual "help" "clone p from template t at db:5432" c.extension.help
        assertEqual "notes" ["copied once: rebuilding the template does not refresh it", "down keeps the database"] c.extension.notes
    , testCase "the ownership step grants the owner to a non-superuser admin that cannot SET ROLE to it, and only then" $
        assertEqual
            "sql"
            ( Text.unlines
                [ "SELECT NOT r.rolsuper AND NOT (pg_has_role(current_user, 'it''s', 'USAGE') AND CASE WHEN current_setting('server_version_num')::int < 160000 THEN true ELSE pg_has_role(current_user, 'it''s', 'SET') END) AS salmon_grant_owner FROM pg_roles r WHERE r.rolname = current_user \\gset"
                , "\\if :salmon_grant_owner"
                , "GRANT \"it's\" TO CURRENT_USER;"
                , "\\endif"
                , "ALTER DATABASE \"tpl\" OWNER TO \"it's\";"
                ]
            )
            (ownershipSql "tpl" "it's")
    , testCase "a migration file is sent without ON_ERROR_STOP, as locally; salmon's own statements keep it" $ do
        let a = either (error . Text.unpack) id (Remote.adminFromConninfo "host=db user=admin sslmode=verify-full" "/run/admin.pass")
            argv cmd = case cmdspec (prepare cmd (Remote.RemoteTemplateStep "t")) of
                RawCommand exe args -> exe : args
                ShellCommand sh -> [sh]
            own = argv (Remote.psqlRemoteRun a)
        assertEqual
            "migration file argv"
            [ "bash"
            , "-c"
            , "IFS= read -r -d '' PGPASSWORD || true; export PGPASSWORD; exec psql \"$@\""
            , "psql"
            , "-X"
            , "-w"
            , "-q"
            , "-v"
            , "VERBOSITY=terse"
            , "-d"
            , "sslmode='verify-full' host='db' port='5432' user='admin' dbname='admin'"
            , "-f"
            , "-"
            ]
            (argv (Remote.psqlRemoteScriptRun a))
        assertEqual "the only difference" (filter (`notElem` ["-v", "ON_ERROR_STOP=1"]) own) (filter (/= "-v") (argv (Remote.psqlRemoteScriptRun a)))
        assertBool "salmon's own statements still stop" ("ON_ERROR_STOP=1" `elem` own)
    ]

-------------------------------------------------------------------------------

{- | The migrator's remote build against PostgreSQL 16: built, locked,
skipped on a second pass, cloned (the superuser migration's extension, the
owner migration's row, the owner owning table and database, the extra user
able to log in with its generated password), rebuilt from nothing when a
migration changes (an older clone untouched), the change holding a failing
statement that the remote build carries on past exactly as the local build's
@psql -f@ does (compared on a scratch database), then both taken down. Neither
the admin password nor a generated one reaches the server log or the reports.
-}
remoteLifecycle :: IO ()
remoteLifecycle = requireExecutable "podman" $ requireExecutable "psql" $ requireExecutable "openssl" $ withSystemTempDirectory "salmon-migrator-test" $ \tmp -> do
    port <- freeTcpPort
    stamp <- (round . (* 1000) <$> getPOSIXTime) :: IO Integer
    let name = "salmon-migrator-test-" <> show stamp
        adminPw = "admin-pw-\\'q"
        runArgs = ["run", "-d", "--rm", "--name", name, "-p", "127.0.0.1:" <> show port <> ":5432", "-e", "POSTGRES_PASSWORD=" <> adminPw, "docker.io/library/postgres:16-alpine", "-c", "log_statement=all"]
    bracket (podmanOk runArgs) (const (void (readProcessWithExitCode "podman" ["rm", "-f", name] ""))) $ \_ -> do
        waitReady name
        -- the migrations are copied, so changing one later moves the fingerprint
        let suDir = tmp </> "superuser"
            ownerDir = tmp </> "owner"
            secrets = tmp </> "secrets"
        mapM_ (createDirectoryIfMissing True) [suDir, ownerDir, secrets]
        copyFile "test/fixtures/migrator/superuser/tip.sql" (suDir </> "tip.sql")
        mapM_ (\f -> copyFile ("test/fixtures/migrator/owner" </> f) (ownerDir </> f)) ["base.sql", "tip.sql"]
        writeFile (tmp </> "admin.pass") adminPw
        let conninfo = "host=127.0.0.1 port=" <> show port <> " user=postgres dbname=postgres connect_timeout=5"
            remoteArgs = ["--conninfo", conninfo, "--admin-password-file", tmp </> "admin.pass"]
            tplArgs = ["template", "--superuser-root", suDir, "--owner-root", ownerDir, "--db", "fixture_tpl", "--db-owner", "fixture_owner", "--db-passfile", secrets </> "fixture_owner.pass", "--db-extra-user", "reader"] <> remoteArgs
            cloneArgs db = ["clone", "--db", db, "--template", "fixture_tpl"] <> remoteArgs
            psqlAs role pw db statement = do
                (code, out, err) <- readProcessWithExitCode "env" ["PGPASSWORD=" <> pw, "psql", "-X", "-w", "-tA", "-d", "host=127.0.0.1 port=" <> show port <> " user=" <> role <> " dbname=" <> db, "-c", statement] ""
                pure (code, filter (/= '\n') out, err)
            sql db s = do
                (code, out, err) <- psqlAs "postgres" adminPw db s
                assertEqual (s <> ": " <> err) ExitSuccess code
                pure out
            catalog db = sql "postgres" ("SELECT datistemplate, datallowconn, datdba::regrole FROM pg_database WHERE datname = '" <> db <> "'")
            graphOf spec = case spec of
                RemoteBuildTemplate a su owner fp -> remoteBuildTemplate ignoreTrack ignoreTrack a fp su owner
                RemoteClone a ret c -> remoteCloneOp ignoreTrack a ret c
                _ -> error "expected a connection-string directive"
        reportsRef <- newReports
        let upC spec = do
                (ok, rs) <- runCapturing True (graphOf spec)
                appendReports reportsRef rs
                assertBool ("up failed: " <> show [(x.extension.help, e) | UpDown.Failed x e <- rs]) ok
                pure rs
            downC spec = fst <$> runCapturing False (graphOf spec)

        v1 <- specOf tplArgs
        _ <- upC v1
        (catalog "fixture_tpl" >>=) $ assertEqual "locked, owned by the owner" "t|f|fixture_owner"
        (nodeOf "pg-remote-template" (graphOf v1)).extension.check >>= assertEqual "the check holds" Success
        oid1 <- sql "postgres" "SELECT oid FROM pg_database WHERE datname = 'fixture_tpl'"
        rs2 <- upC v1
        assertEqual "a second pass evaluates nothing" 0 (length [() | UpDown.Eval _ <- rs2])
        (sql "postgres" "SELECT oid FROM pg_database WHERE datname = 'fixture_tpl'" >>=) $ assertEqual "and does not rebuild" oid1

        c1 <- specOf (cloneArgs "copy_one")
        _ <- upC c1
        (sql "copy_one" "SELECT body FROM notes WHERE id = 1" >>=) $ assertEqual "the owner migration's row" "salmon-template-canary"
        (sql "copy_one" "SELECT extname FROM pg_extension WHERE extname = 'citext'" >>=) $ assertEqual "the superuser migration's extension" "citext"
        (sql "copy_one" "SELECT tableowner FROM pg_tables WHERE tablename = 'notes'" >>=) $ assertEqual "the owner owns the table" "fixture_owner"
        readerPw <- readFile (secrets </> "reader.pass")
        (code, _, err) <- psqlAs "reader" readerPw "copy_one" "SELECT 1"
        assertEqual ("the extra user logs in with its generated password: " <> err) ExitSuccess code

        -- a failing statement in a migration file: the rest of the file runs
        -- and the build goes on, as with the local build's `psql -f FILE`
        appendFile (ownerDir </> "tip.sql") "INSERT INTO migrator_no_such_table VALUES (1);\nINSERT INTO notes VALUES (2, 'second');\n"
        _ <- sql "postgres" "CREATE DATABASE local_cmp"
        env0 <- getEnvironment
        let localRun path = do
                -- the local build's own argv ('Postgres.adminScript'), pointed at the container
                let cp = prepare (Postgres.psqlAdminRun port) (Postgres.AdminScript "local_cmp" path)
                    env' = [("PGHOST", "127.0.0.1"), ("PGUSER", "postgres"), ("PGPASSWORD", adminPw)] <> [kv | kv@(k, _) <- env0, k `notElem` ["PGHOST", "PGUSER", "PGPASSWORD", "PGDATABASE", "PGSERVICE"]]
                readCreateProcessWithExitCode cp{env = Just env'} ""
        mapM_ (\f -> localRun f >>= \(c, _, e) -> assertEqual (f <> ": " <> e) ExitSuccess c) [suDir </> "tip.sql", ownerDir </> "base.sql"]
        (localCode, _, localErr) <- localRun (ownerDir </> "tip.sql")
        assertEqual "locally, the file with a failing statement exits 0" ExitSuccess localCode
        assertBool ("locally, the failure is reported: " <> localErr) ("migrator_no_such_table" `Text.isInfixOf` Text.pack localErr)
        (sql "local_cmp" "SELECT count(*) FROM notes" >>=) $ assertEqual "locally, the statement after it ran" "2"
        _ <- sql "postgres" "DROP DATABASE local_cmp"
        v2 <- specOf tplArgs
        (nodeOf "pg-remote-template" (graphOf v2)).extension.check >>= \c -> assertBool ("changed inputs: " <> show c) (c /= Success)
        _ <- upC v2
        oid2 <- sql "postgres" "SELECT oid FROM pg_database WHERE datname = 'fixture_tpl'"
        assertBool "rebuilt from nothing" (oid1 /= oid2)
        c2 <- specOf (cloneArgs "copy_two")
        _ <- upC c2
        (sql "copy_two" "SELECT count(*) FROM notes" >>=) $ assertEqual "a new clone sees the change, the statement after the failing one included, as locally" "2"
        (sql "copy_one" "SELECT count(*) FROM notes" >>=) $ assertEqual "an old one does not" "1"

        mapM_ (\c -> downC c >>= assertBool "a disposable clone goes down") [c1, c2]
        downC v2 >>= assertBool "the template goes down"
        (sql "postgres" "SELECT count(*) FROM pg_database WHERE datname IN ('fixture_tpl', 'copy_one', 'copy_two')" >>=) $ assertEqual "all gone" "0"

        (_, logs, logErr) <- readProcessWithExitCode "podman" ["logs", name] ""
        ownerPw <- readFile (secrets </> "fixture_owner.pass")
        let logged = logs <> logErr
            secretsSeen = [s | s <- [adminPw, trim ownerPw, trim readerPw], Text.pack s `Text.isInfixOf` Text.pack logged]
        assertBool "statements were logged" ("ALTER DATABASE" `Text.isInfixOf` Text.pack logged)
        assertEqual "no password in the server log" [] secretsSeen
        reports <- readReports reportsRef
        assertBool "nor in the reports" (not (any (\r -> any (\s -> Text.pack s `Text.isInfixOf` Text.pack (show r)) ["admin-pw", trim ownerPw, trim readerPw]) reports))

trim :: String -> String
trim = filter (/= '\n')

podmanOk :: [String] -> IO String
podmanOk args = do
    (code, out, err) <- readProcessWithExitCode "podman" args ""
    case code of
        ExitSuccess -> pure out
        ExitFailure n -> fail ("podman " <> unwords args <> " exited " <> show n <> ": " <> err)

waitReady :: String -> IO ()
waitReady name = go (60 :: Int)
  where
    go 0 = fail "postgres did not become ready"
    go n = do
        (code, _, _) <- readProcessWithExitCode "podman" ["exec", name, "pg_isready", "-h", "127.0.0.1", "-U", "postgres"] ""
        if code == ExitSuccess then pure () else readProcessWithExitCode "sleep" ["1"] "" >> go (n - 1)

{- | The same remote build, clone, rebuild and teardown through an admin that
is not a superuser: @CREATEDB CREATEROLE@, as a managed server's. The
ownership step grants the owner to the admin (its only new statement), which
is what lets it give the template away, then lock, drop and rebuild it and
clone it @OWNER@ the owner. Then the refusals, each the server's own error
naming what is missing: an admin without @CREATEROLE@ (the owner role), one
without @CREATEDB@ (the template), and an owner that exists already and that
the admin does not administer (its password). No password reaches the
server log or the reports.
-}
nonSuperuserLifecycle :: IO ()
nonSuperuserLifecycle = requireExecutable "podman" $ requireExecutable "psql" $ requireExecutable "openssl" $ withSystemTempDirectory "salmon-migrator-test" $ \tmp -> do
    port <- freeTcpPort
    stamp <- (round . (* 1000) <$> getPOSIXTime) :: IO Integer
    let name = "salmon-migrator-nsu-test-" <> show stamp
        superPw = "super-pw-\\'q"
        adminPw = "nsu-admin-pw-\\'q"
        runArgs = ["run", "-d", "--rm", "--name", name, "-p", "127.0.0.1:" <> show port <> ":5432", "-e", "POSTGRES_PASSWORD=" <> superPw, "docker.io/library/postgres:16-alpine", "-c", "log_statement=all"]
    bracket (podmanOk runArgs) (const (void (readProcessWithExitCode "podman" ["rm", "-f", name] ""))) $ \_ -> do
        waitReady name
        let suDir = tmp </> "superuser"
            ownerDir = tmp </> "owner"
        mapM_ (createDirectoryIfMissing True) ([suDir, ownerDir] <> [tmp </> ("secrets-" <> db) | db <- ["fixture_tpl", "tpl_noroles", "tpl_nodb", "tpl_taken"]])
        copyFile "test/fixtures/migrator/superuser/tip.sql" (suDir </> "tip.sql")
        mapM_ (\f -> copyFile ("test/fixtures/migrator/owner" </> f) (ownerDir </> f)) ["base.sql", "tip.sql"]
        writeFile (tmp </> "admin.pass") adminPw
        let psqlAs role pw db statements = do
                (code, out, err) <- readProcessWithExitCode "env" (["PGPASSWORD=" <> pw, "psql", "-X", "-w", "-tA", "-d", "host=127.0.0.1 port=" <> show port <> " user=" <> role <> " dbname=" <> db] <> concatMap (\x -> ["-c", x]) statements) ""
                pure (code, filter (/= '\n') out, err)
            sql db s = do
                (code, out, err) <- psqlAs "postgres" superPw db [s]
                assertEqual (s <> ": " <> err) ExitSuccess code
                pure out
            catalog db = sql "postgres" ("SELECT datistemplate, datallowconn, datdba::regrole FROM pg_database WHERE datname = '" <> db <> "'")
            oidOf db = sql "postgres" ("SELECT oid FROM pg_database WHERE datname = '" <> db <> "'")
            remoteArgs admin = ["--conninfo", "host=127.0.0.1 port=" <> show port <> " user=" <> admin <> " dbname=postgres connect_timeout=5", "--admin-password-file", tmp </> "admin.pass"]
            tplArgs admin db owner =
                ["template", "--superuser-root", suDir, "--owner-root", ownerDir, "--db", db, "--db-owner", owner, "--db-passfile", tmp </> ("secrets-" <> db) </> (owner <> ".pass"), "--db-extra-user", "reader_" <> db]
                    <> remoteArgs admin
            cloneArgs extra db = ["clone", "--db", db, "--template", "fixture_tpl"] <> extra <> remoteArgs "salmon_admin"
            graphOf spec = case spec of
                RemoteBuildTemplate a su owner fp -> remoteBuildTemplate ignoreTrack ignoreTrack a fp su owner
                RemoteClone a ret c -> remoteCloneOp ignoreTrack a ret c
                _ -> error "expected a connection-string directive"
        -- the admins, their password kept out of the server log as a managed
        -- server's console would
        let roles =
                [ "CREATE ROLE salmon_admin LOGIN CREATEDB CREATEROLE"
                , "CREATE ROLE no_roles LOGIN CREATEDB"
                , "CREATE ROLE no_db LOGIN CREATEROLE"
                , "CREATE ROLE taken_owner LOGIN"
                ]
            passwords = [Text.unpack ("ALTER ROLE " <> r <> " PASSWORD " <> Postgres.quoteLiteral (Text.pack adminPw)) | r <- ["salmon_admin", "no_roles", "no_db"]]
        (code, _, err) <- psqlAs "postgres" superPw "postgres" (roles <> ["SET log_statement = 'none'"] <> passwords)
        assertEqual ("the admins: " <> err) ExitSuccess code
        (sql "postgres" "SELECT string_agg(rolname, ',' ORDER BY rolname) FROM pg_roles WHERE rolsuper AND rolname <> 'postgres'" >>=) $ assertEqual "no other superuser" ""
        reportsRef <- newReports
        let upC spec = do
                (ok, rs) <- runCapturing True (graphOf spec)
                appendReports reportsRef rs
                assertBool ("up failed: " <> show [(x.extension.help, e) | UpDown.Failed x e <- rs]) ok
                pure rs
            upRefused spec = do
                (ok, rs) <- runCapturing True (graphOf spec)
                appendReports reportsRef rs
                assertBool "up was refused" (not ok)
            downC spec = do
                (ok, rs) <- runCapturing False (graphOf spec)
                appendReports reportsRef rs
                pure ok
            ownerGrant = sql "postgres" "SELECT count(*), bool_and(inherit_option), bool_and(set_option) FROM pg_auth_members WHERE roleid = 'fixture_owner'::regrole AND member = 'salmon_admin'::regrole AND grantor = 'salmon_admin'::regrole"

        v1 <- specOf (tplArgs "salmon_admin" "fixture_tpl" "fixture_owner")
        _ <- upC v1
        (catalog "fixture_tpl" >>=) $ assertEqual "locked, owned by the owner" "t|f|fixture_owner"
        (ownerGrant >>=) $ assertEqual "the admin granted itself the owner, SET and INHERIT" "1|t|t"
        (nodeOf "pg-remote-template" (graphOf v1)).extension.check >>= assertEqual "the check holds" Success
        oid1 <- oidOf "fixture_tpl"
        rs2 <- upC v1
        assertEqual "a second pass evaluates nothing" 0 (length [() | UpDown.Eval _ <- rs2])
        (oidOf "fixture_tpl" >>=) $ assertEqual "and does not rebuild" oid1

        c1 <- specOf (cloneArgs [] "copy_one")
        _ <- upC c1
        (sql "copy_one" "SELECT body FROM notes WHERE id = 1" >>=) $ assertEqual "the owner migration's row" "salmon-template-canary"
        (sql "copy_one" "SELECT extname FROM pg_extension WHERE extname = 'citext'" >>=) $ assertEqual "the superuser migration's (trusted) extension, as the database's owner" "citext"
        (sql "copy_one" "SELECT tableowner FROM pg_tables WHERE tablename = 'notes'" >>=) $ assertEqual "the owner owns the table" "fixture_owner"
        (catalog "copy_one" >>=) $ assertEqual "a clone without --db-owner is the admin's" "f|t|salmon_admin"
        readerPw <- readFile (tmp </> "secrets-fixture_tpl" </> "reader_fixture_tpl.pass")
        (rcode, _, rerr) <- psqlAs "reader_fixture_tpl" readerPw "copy_one" ["SELECT 1"]
        assertEqual ("the extra user logs in with its generated password: " <> rerr) ExitSuccess rcode
        c2 <- specOf (cloneArgs ["--db-owner", "fixture_owner", "--retain"] "copy_owned")
        _ <- upC c2
        (catalog "copy_owned" >>=) $ assertEqual "a clone OWNER the owner" "f|t|fixture_owner"

        appendFile (ownerDir </> "tip.sql") "INSERT INTO notes VALUES (2, 'second');\n"
        v2 <- specOf (tplArgs "salmon_admin" "fixture_tpl" "fixture_owner")
        _ <- upC v2
        oid2 <- oidOf "fixture_tpl"
        assertBool "the owner's template dropped and rebuilt from nothing by the admin" (oid1 /= oid2)
        (catalog "fixture_tpl" >>=) $ assertEqual "locked, owned by the owner again" "t|f|fixture_owner"
        (ownerGrant >>=) $ assertEqual "no second grant" "1|t|t"

        downC c1 >>= assertBool "a disposable clone goes down"
        downC c2 >>= assertBool "a retained clone's down succeeds"
        downC v2 >>= assertBool "the owner's template goes down"
        (sql "postgres" "SELECT string_agg(datname, ',' ORDER BY datname) FROM pg_database WHERE datname IN ('fixture_tpl', 'copy_one', 'copy_owned')" >>=) $ assertEqual "only the retained clone is left" "copy_owned"

        -- the refusals: each `up` fails, and the server says what was missing
        upRefused =<< specOf (tplArgs "no_roles" "tpl_noroles" "owner_noroles")
        (sql "postgres" "SELECT shobj_description(oid, 'pg_database') FROM pg_database WHERE datname = 'tpl_noroles'" >>=) $ assertEqual "left marked as a build in progress, salmon's to replace" "salmon-template:building"
        (sql "postgres" "SELECT count(*) FROM pg_roles WHERE rolname = 'owner_noroles'" >>=) $ assertEqual "no owner role" "0"
        upRefused =<< specOf (tplArgs "no_db" "tpl_nodb" "owner_nodb")
        (sql "postgres" "SELECT count(*) FROM pg_database WHERE datname = 'tpl_nodb'" >>=) $ assertEqual "no template" "0"
        upRefused =<< specOf (tplArgs "salmon_admin" "tpl_taken" "taken_owner")
        (sql "postgres" "SELECT count(*) FROM pg_auth_members WHERE roleid = 'taken_owner'::regrole" >>=) $ assertEqual "nothing granted on a role the admin does not administer" "0"

        (_, logs, logErr) <- readProcessWithExitCode "podman" ["logs", name] ""
        let logged = Text.pack (logs <> logErr)
        mapM_
            (\e -> assertBool ("the server said: " <> e) (Text.pack e `Text.isInfixOf` logged))
            [ "ERROR:  permission denied to create role"
            , "ERROR:  permission denied to create database"
            , "ERROR:  permission denied to alter role"
            ]
        assertBool "the grant was logged" ("GRANT \"fixture_owner\" TO CURRENT_USER" `Text.isInfixOf` logged)
        assertBool "no ownership change was refused" (not ("must be able to SET ROLE" `Text.isInfixOf` logged || "must be owner of database" `Text.isInfixOf` logged))
        ownerPw <- readFile (tmp </> "secrets-fixture_tpl" </> "fixture_owner.pass")
        assertEqual "no password in the server log" [] [s | s <- [adminPw, superPw, trim ownerPw, trim readerPw], Text.pack s `Text.isInfixOf` logged]
        reports <- readReports reportsRef
        assertBool "nor in the reports" (not (any (\r -> any (\s -> Text.pack s `Text.isInfixOf` Text.pack (show r)) ["nsu-admin-pw", "super-pw", trim ownerPw, trim readerPw]) reports))

-------------------------------------------------------------------------------

type Reports = IORef [UpDown.Report Extension]

newReports :: IO Reports
newReports = newIORef []

appendReports :: Reports -> [UpDown.Report Extension] -> IO ()
appendReports acc rs = modifyIORef' acc (<> rs)

readReports :: Reports -> IO [UpDown.Report Extension]
readReports = readIORef

-- | A walk, up or down, with every report kept.
runCapturing :: Bool -> Op -> IO (Bool, [UpDown.Report Extension])
runCapturing goingUp o = do
    acc <- newIORef []
    let r = ReporterM (\x -> modifyIORef' acc (x :)) :: Reporter (UpDown.Report Extension)
    ok <- if goingUp then UpDown.upTree r (pure . runIdentity) o else UpDown.downTree r (pure . runIdentity) o
    (,) ok . reverse <$> readIORef acc

requireExecutable :: String -> IO () -> IO ()
requireExecutable name act =
    findExecutable name >>= \found -> case found of
        Just _ -> act
        Nothing -> hPutStrLn stderr ("SKIPPED: `" <> name <> "` not found on PATH; this Layer 2 test needs it installed to run for real")

freeTcpPort :: IO Int
freeTcpPort =
    bracket (Socket.socket Socket.AF_INET Socket.Stream Socket.defaultProtocol) Socket.close $ \sock -> do
        Socket.bind sock (Socket.SockAddrInet 0 0)
        fromIntegral <$> Socket.socketPort sock
