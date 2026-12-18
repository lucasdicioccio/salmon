{-# LANGUAGE OverloadedStrings #-}

{- | Template databases over a connection string:
"SreBox.PostgresTemplate".'PGTemplate.remoteTemplate' and
"Salmon.Builtin.Nodes.Postgres.Remote".'Remote.remoteCloneDatabase'.

Layer 0: refs, help and notes (and the local nodes' unchanged), no secret in
any public text, the marker guard ahead of every drop and adopt for any
name, the verdicts, and what an unreadable admin password or an unroutable
admin does. Layer 2: build, skip, rebuild, clone, refuse a foreign
database, retain, discard and drop against PostgreSQL 16 in a podman
container reached only over TCP by the host's psql, as a superuser and as a
@CREATEDB@ admin.
-}
module Test.PostgresTemplateRemoteSpec (tests, sandboxTests) where

import Control.Exception (SomeException, bracket, try)
import Control.Monad (forM_, void)
import Data.IORef
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.Process (readProcessWithExitCode)
import System.Process.ListLike (CmdSpec (..), CreateProcess (..))
import Test.QuickCheck (Gen, conjoin, counterexample, elements, forAll, listOf, listOf1, suchThat, (.&&.), (===))
import Test.Tasty (DependencyType (..), TestTree, sequentialTestGroup, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, testCase)
import Test.Tasty.QuickCheck (testProperty)

import Salmon.Actions.UpDown (CheckResult (..))
import qualified Salmon.Actions.UpDown as UpDown
import Salmon.Builtin.Extension
import Salmon.Builtin.Nodes.Binary (Command (..))
import qualified Salmon.Builtin.Nodes.Podman as Podman
import qualified Salmon.Builtin.Nodes.Postgres as Postgres
import qualified Salmon.Builtin.Nodes.Postgres.MultiHost as MultiHost
import qualified Salmon.Builtin.Nodes.Postgres.Remote as Remote
import Salmon.Op.Actions (Act (..))
import qualified Salmon.Op.Dag as Dag
import Salmon.Op.Ref (Ref, mkRef)
import Salmon.Op.Track (Track (..))
import Salmon.Reporter (silent)
import qualified SreBox.PostgresTemplate as PGTemplate

import Test.Harness

tests :: TestTree
tests =
    testGroup
        "SreBox.PostgresTemplate over a connection string (Layer 0)"
        [ testGroup "declarations" declarationTests
        , testGroup "public text" publicTextTests
        , testGroup "guards" guardTests
        , testGroup "checks and failures" checkTests
        ]

sandboxTests :: TestTree
sandboxTests =
    sequentialTestGroup
        "SreBox.PostgresTemplate over a connection string (Layer 2, podman, TCP only)"
        AllFinish
        [ testCase "build, skip, rebuild, clone, refuse a foreign database, retain, discard, drop" remoteTemplateLifecycle
        ]

-------------------------------------------------------------------------------

adminAt :: Text -> Int -> Text -> FilePath -> Remote.Admin
adminAt host port role passfile =
    Remote.admin (Postgres.ConnString (Postgres.Server host port) (Postgres.User role) passfile (Postgres.Database "postgres"))

sample :: Remote.Admin
sample = adminAt "pg-primary.internal" 5000 "admin" "/run/secrets/admin.pass"

tpl :: PGTemplate.Template
tpl = PGTemplate.Template "tpl" "abc123"

remoteTpl :: Remote.Admin -> PGTemplate.Template -> Op
remoteTpl a t = PGTemplate.remoteTemplate silent ignoreTrack a t realNoop

remoteClone :: Postgres.Retention -> Remote.Admin -> Postgres.Clone -> Op
remoteClone ret a = Remote.remoteCloneDatabase silent ignoreTrack a ignoreTrack ret

plainClone :: Postgres.Clone
plainClone = Postgres.Clone "c" "tpl" Nothing

-- | The one node of the op whose shorthand has this prefix.
nodeOf :: Text -> Op -> Act Extension
nodeOf prefix o =
    case [a | a <- Map.elems (Dag.dagNodes (Dag.foldDag Dag.sameRepresentative (evalDeps o))), prefix `Text.isPrefixOf` a.shorthand] of
        [a] -> a
        as -> error ("expected one " <> Text.unpack prefix <> " node, got " <> show (length as))

refOf :: Text -> Op -> Ref
refOf prefix o = (nodeOf prefix o).extension.ref

genName :: Gen Text
genName =
    (Text.pack <$> listOf1 (elements (['a' .. 'z'] <> ['A' .. 'Z'] <> "0123456789_ '\"\\$=-;")))
        `suchThat` (\n -> not (any (`Text.isInfixOf` Text.toUpper n) ["DROP", "CREATE", "RAISE"]))

genSecret :: Gen Text
genSecret = ("SECRET~" <>) . Text.pack <$> listOf (elements ([' ' .. '~'] <> "\n\t"))

-------------------------------------------------------------------------------

declarationTests :: [TestTree]
declarationTests =
    [ testCase "help and notes of the template and the clones" $ do
        let t = nodeOf "pg-remote-template" (remoteTpl sample tpl)
            d = nodeOf "pg-remote-clone" (remoteClone Postgres.Discard sample plainClone)
            k = nodeOf "pg-remote-clone" (remoteClone Postgres.Retain sample plainClone)
        assertEqual "template help" "builds template database tpl at pg-primary.internal:5000" t.extension.help
        assertEqual "template notes" ["built from inputs abc123", "rebuilt from nothing whenever the inputs change"] t.extension.notes
        assertEqual "clone help" "clone c from template tpl at pg-primary.internal:5000" d.extension.help
        assertEqual "discard notes" ["copied once: rebuilding the template does not refresh it", "down drops the database"] d.extension.notes
        assertEqual "retain notes" ["copied once: rebuilding the template does not refresh it", "down keeps the database"] k.extension.notes
    , testCase "a template, a clone and a database of one name at one site are one site; the local one is another" $ do
        let site = mkRef "pg-remote-db" ("pg-primary.internal" :: Text, 5000 :: Int, "c" :: Text)
        assertEqual "database" site (refOf "pg-remote-database" (Remote.remoteDatabase silent ignoreTrack sample (Postgres.Database "c")))
        assertEqual "clone" site (refOf "pg-remote-clone" (remoteClone Postgres.Discard sample plainClone))
        assertEqual "retained clone" site (refOf "pg-remote-clone" (Remote.remoteRetainedClone silent ignoreTrack sample ignoreTrack plainClone))
        assertEqual "template" site (refOf "pg-remote-template" (remoteTpl sample tpl{PGTemplate.template_database = "c"}))
        assertBool "local" (site /= refOf "pg-clone" (Postgres.disposableClone silent ignoreTrack 5000 ignoreTrack plainClone))
    , testCase "a routed admin keys them by its members and target" $ do
        let m = MultiHost.leader [Postgres.Server "a" 5432, Postgres.Server "b" 5432]
            routed = Remote.routedAdmin m (Postgres.ConnString (Postgres.Server "unused" 1) (Postgres.User "admin") "/p" (Postgres.Database "postgres"))
            site = mkRef "pg-remote-db" (MultiHost.siteText m, "tpl" :: Text)
        assertEqual "template" site (refOf "pg-remote-template" (remoteTpl routed tpl))
        assertEqual "clone" site (refOf "pg-remote-clone" (remoteClone Postgres.Retain routed plainClone{Postgres.clone_database = "tpl"}))
    , testProperty "refs are stable, follow the site and the name, and not the retention, the template or the inputs" $
        forAll genName $ \n -> forAll genName $ \h -> forAll genName $ \fp ->
            let clone ret a = refOf "pg-remote-clone" (remoteClone ret a (Postgres.Clone n "t1" Nothing))
                other = adminAt h 5001 "admin" "/p"
             in clone Postgres.Discard sample === clone Postgres.Retain sample
                    .&&. refOf "pg-remote-template" (remoteTpl sample (PGTemplate.Template n fp)) === clone Postgres.Discard sample
                    .&&. counterexample "another server" (clone Postgres.Discard sample /= clone Postgres.Discard other)
    , testProperty "the inputs are in the template's notes, so new inputs are a changed node" $
        forAll genName $ \fp1 -> forAll genName $ \fp2 ->
            let notesOf fp = (nodeOf "pg-remote-template" (remoteTpl sample tpl{PGTemplate.template_fingerprint = fp})).extension.notes
             in (notesOf fp1 == notesOf fp2) === (fp1 == fp2)
    , testCase "the local template and clone render as before; their ref is the default invoker's pg-db site" $ do
        let lt = nodeOf "pg-template" (PGTemplate.template silent ignoreTrack ignoreTrack Postgres.localServer tpl realNoop)
            lc = nodeOf "pg-clone" (Postgres.disposableClone silent ignoreTrack 5432 ignoreTrack plainClone)
            lk = nodeOf "pg-clone" (Postgres.retainedClone silent ignoreTrack 5432 ignoreTrack plainClone)
        assertEqual "template help" "builds template database tpl" lt.extension.help
        assertEqual "template notes" ["built from inputs abc123", "rebuilt from nothing whenever the inputs change"] lt.extension.notes
        -- re-keyed by feature 063ed470 (owner's answer on PR 385): 'Postgres.database''s site
        assertEqual "template ref" (mkRef "pg-db" ((5432 :: Int, "tpl" :: Text), Postgres.postgresAdminRunAs)) lt.extension.ref
        assertEqual "clone help" "clone c from template tpl" lc.extension.help
        assertEqual "clone notes" ["copied once: rebuilding the template does not refresh it", "down drops the database"] lc.extension.notes
        assertEqual "retained notes" ["copied once: rebuilding the template does not refresh it", "down keeps the database"] lk.extension.notes
        assertEqual "clone ref" (mkRef "pg-db" ((5432 :: Int, "c" :: Text), Postgres.postgresAdminRunAs)) lc.extension.ref
        assertEqual "retained ref" lc.extension.ref lk.extension.ref
    ]

-------------------------------------------------------------------------------

argvOf :: Remote.Admin -> Remote.RemoteStatement -> [String]
argvOf a s = case cmdspec (prepare (Remote.psqlRemoteRun a) s) of
    RawCommand exe args -> exe : args
    ShellCommand line -> [line]

publicTextTests :: [TestTree]
publicTextTests =
    [ testProperty "no secret in help, notes, refs or argv, even one put among the admin's options" $
        forAll genSecret $ \secret -> forAll genName $ \n -> forAll (elements ["password", "PASSWORD"]) $ \k ->
            let a = sample{Remote.admin_options = [("sslmode", "require"), (k, secret)]}
                c = Postgres.Clone n "tpl" (Just "app")
                nodes =
                    [ nodeOf "pg-remote-template" (remoteTpl a tpl{PGTemplate.template_database = n})
                    , nodeOf "pg-remote-clone" (remoteClone Postgres.Discard a c)
                    , nodeOf "pg-remote-clone" (remoteClone Postgres.Retain a c)
                    ]
                public = concat [x.extension.help : Text.pack (show x.extension.ref) : x.extension.notes | x <- nodes]
                argvs = fmap (Text.pack . unwords . argvOf a) [Remote.RemoteTemplateStep n, Remote.RemoteCloneFrom c, Remote.RemoteDropCloneOf n]
             in counterexample (show (public, argvs)) $
                    not (any ("SECRET~" `Text.isInfixOf`) (public <> argvs))
    , testProperty "every template and clone statement runs through the one argv of the admin nodes, with no environment" $
        forAll genName $ \n ->
            let c = Postgres.Clone n "tpl" Nothing
                expected = argvOf sample (Remote.RemoteCreateDB "x")
             in fmap (argvOf sample) [Remote.RemoteTemplateStep n, Remote.RemoteCloneFrom c, Remote.RemoteDropCloneOf n] === replicate 3 expected
                      .&&. (env (prepare (Remote.psqlRemoteRun sample) (Remote.RemoteTemplateStep n)) === Nothing)
    ]

-------------------------------------------------------------------------------

guardTests :: [TestTree]
guardTests =
    [ testProperty "for any name, the marker guard comes before the drop or the create it protects" $
        forAll genName $ \n ->
            let c = Postgres.Clone n "tpl" Nothing
                cases =
                    [ ("prepare", "DROP DATABASE", Postgres.templateMarker, Postgres.prepareTemplateSql n)
                    , ("drop template", "DROP DATABASE", Postgres.templateMarker, Postgres.dropTemplateSql n)
                    , ("clone", "CREATE DATABASE", Postgres.cloneMarker, Postgres.cloneDatabaseSql c)
                    , ("drop clone", "DROP DATABASE", Postgres.cloneMarker, Postgres.dropCloneSql n)
                    ]
             in conjoin
                    [ counterexample (label <> ": " <> Text.unpack sql) $
                        let (beforeGuard, guard) = Text.breakOn "RAISE EXCEPTION" sql
                            (beforeStmt, _) = Text.breakOn stmt sql
                         in not (Text.null guard)
                                && Text.length beforeGuard < Text.length beforeStmt
                                && Postgres.quoteLiteral marker `Text.isInfixOf` beforeGuard
                                && Postgres.quoteIdent n `Text.isInfixOf` sql
                    | (label, stmt, marker, sql) <- cases
                    ]
    ]

-------------------------------------------------------------------------------

genRow :: Gen (Text, Text, Text)
genRow = (,,) <$> elements ["t", "f"] <*> elements ["t", "f"] <*> elements ["", "salmon-template:building", "salmon-template:abc", "salmon-template:old", "hand made", "salmon-template:abc|x"]

checkTests :: [TestTree]
checkTests =
    [ testProperty "a template row is satisfied exactly when locked and stamped with these inputs" $
        forAll genRow $ \(istpl, allow, comment) ->
            (Postgres.interpretTemplateRow "tpl" "abc" (Text.intercalate "|" [istpl, allow, comment] <> "\n") == Success)
                === (istpl == "t" && allow == "f" && comment == "salmon-template:abc")
    , testCase "an unreadable admin password file: checks are Unknown, up fails before any statement or build" $ do
        let a = adminAt "127.0.0.1" 1 "admin" "/nonexistent/salmon-test/admin.pass"
        builds <- newIORef (0 :: Int)
        let t = nodeOf "pg-remote-template" (PGTemplate.remoteTemplate silent ignoreTrack a tpl (counting builds))
            c = nodeOf "pg-remote-clone" (remoteClone Postgres.Discard a plainClone)
        t.extension.check >>= assertEqual "template check" Unknown
        c.extension.check >>= assertEqual "clone check" Unknown
        forM_ [("template up", t.extension.up), ("template down", t.extension.down), ("clone up", c.extension.up), ("clone down", c.extension.down)] $ \(what, act) -> do
            r <- try act :: IO (Either SomeException ())
            assertBool (what <> " fails") (either (const True) (const False) r)
        readIORef builds >>= assertEqual "the build was not walked" 0
    , testCase "an admin whose member list cannot be rendered: checks are Unknown, up fails, nothing is built" $ do
        let routed = Remote.routedAdmin (MultiHost.leader []) (Postgres.ConnString (Postgres.Server "unused" 1) (Postgres.User "admin") "/p" (Postgres.Database "postgres"))
        builds <- newIORef (0 :: Int)
        let t = nodeOf "pg-remote-template" (PGTemplate.remoteTemplate silent ignoreTrack routed tpl (counting builds))
            c = nodeOf "pg-remote-clone" (remoteClone Postgres.Discard routed plainClone)
        t.extension.check >>= assertEqual "template check" Unknown
        c.extension.check >>= assertEqual "clone check" Unknown
        r <- try t.extension.up :: IO (Either SomeException ())
        assertBool "template up fails" (either (const True) (const False) r)
        readIORef builds >>= assertEqual "the build was not walked" 0
    , testCase "a retained clone's down runs nothing, even with no admin password" $ do
        let a = adminAt "127.0.0.1" 1 "admin" "/nonexistent/salmon-test/admin.pass"
        (nodeOf "pg-remote-clone" (remoteClone Postgres.Retain a plainClone)).extension.down
    ]
  where
    counting ref = op "count-build" nodeps $ \actions -> actions{ref = mkRef "count-build" (), up = modifyIORef' ref (+ 1)}

-------------------------------------------------------------------------------

{- | Against @postgres:16-alpine@, published on a free host port and reached
only through it: no @sudo@, no @podman exec@ in the nodes' path.

As the superuser: a template is built (by a build that connects over TCP to
the template database and creates a table), locked, skipped on a second
pass, rebuilt from nothing on new inputs; a clone is taken and holds only
the new build's table; a template and a clone named after a database made by
hand refuse to replace or adopt it, and a disposable clone refuses to drop
it; a retained clone's teardown keeps its data, a disposable one's drops it,
and the template's drops it. No password reaches the server log or the reports.

As a @CREATEDB@ admin: a template and a clone of its own, then both dropped.
-}
remoteTemplateLifecycle :: IO ()
remoteTemplateLifecycle = requireExecutable "podman" $ requireExecutable "psql" $ withTempDir $ \tmp -> do
    hostPort <- freeTcpPort
    name <- Text.unpack . Podman.getContainerName <$> freshContainerName
    let image = "docker.io/library/postgres:16-alpine"
        runArgs = ["run", "-d", "--name", name, "-p", "127.0.0.1:" <> Text.unpack hostPort <> ":5432", "-e", "POSTGRES_PASSWORD=admin-pw-\\'q", image, "-c", "log_statement=all"]
    bracket (podmanOk runArgs) (const (void (readProcessWithExitCode "podman" ["rm", "-f", name] ""))) $ \_ -> do
        waitReady name
        let port = read (Text.unpack hostPort) :: Int
            adminPass = tmp </> "admin.pass"
            su = adminAt "127.0.0.1" port "postgres" adminPass
            psqlAs role pass db sql = do
                (code, out, err) <- readProcessWithExitCode "env" ["PGPASSWORD=" <> pass, "psql", "-X", "-w", "-tA", "-d", "host=127.0.0.1 port=" <> Text.unpack hostPort <> " user=" <> role <> " dbname=" <> db, "-c", sql] ""
                pure (code, filter (/= '\n') out, err)
            sql db s = do
                (code, out, err) <- psqlAs "postgres" "admin-pw-\\'q" db s
                assertEqual (s <> ": " <> err) ExitSuccess code
                pure out
            catalog db = sql "postgres" ("SELECT datistemplate, datallowconn FROM pg_database WHERE datname = '" <> db <> "'")
        writeFile adminPass "admin-pw-\\'q"
        builds <- newIORef (0 :: Int)
        let build role pass db table =
                op "create-fixture-table" nodeps $ \actions ->
                    actions
                        { ref = mkRef "create-fixture-table" (db, table)
                        , up = do
                            modifyIORef' builds (+ 1)
                            (code, _, err) <- psqlAs role pass db ("CREATE TABLE " <> table <> " (id int)")
                            assertEqual err ExitSuccess code
                        }
            tplOp a fp table = PGTemplate.remoteTemplate silent ignoreTrack a (PGTemplate.Template "fixture_tpl" fp) (build "postgres" "admin-pw-\\'q" "fixture_tpl" table)
            bare a db fp = PGTemplate.remoteTemplate silent ignoreTrack a (PGTemplate.Template db fp) realNoop
            clone a db from = Remote.remoteDisposableClone silent ignoreTrack a ignoreTrack (Postgres.Clone db from Nothing)
            kept a db from = Remote.remoteRetainedClone silent ignoreTrack a ignoreTrack (Postgres.Clone db from Nothing)
            noFailures :: String -> [UpDown.Report Extension] -> IO ()
            noFailures what rs = assertBool (what <> ": " <> show [(x.extension.help, e) | UpDown.Failed x e <- rs]) (null [() | UpDown.Failed _ _ <- rs])

        allReports <- newIORef []
        let upC o = runUpCapturing o >>= \rs -> modifyIORef' allReports (rs <>) >> pure rs

        upC (tplOp su "v1" "one") >>= noFailures "the first build"
        (catalog "fixture_tpl" >>=) $ assertEqual "locked as a template" "t|f"
        (nodeOf "pg-remote-template" (tplOp su "v1" "one")).extension.check >>= assertEqual "the check holds" Success

        upC (tplOp su "v1" "one") >>= noFailures "the second pass"
        (readIORef builds >>=) $ assertEqual "unchanged inputs are not rebuilt" 1

        (nodeOf "pg-remote-template" (tplOp su "v2" "two")).extension.check >>= \c -> assertBool (show c) (c /= Success)
        upC (tplOp su "v2" "two") >>= noFailures "the rebuild"
        (readIORef builds >>=) $ assertEqual "changed inputs are rebuilt" 2

        upC (clone su "copy" "fixture_tpl") >>= noFailures "the clone"
        tables <- sql "copy" "SELECT string_agg(tablename, ',') FROM pg_tables WHERE schemaname = 'public'"
        assertEqual "a rebuild starts from nothing: only v2's table is in the copy" "two" tables
        (nodeOf "pg-remote-clone" (clone su "copy" "fixture_tpl")).extension.check >>= assertEqual "the clone check holds" Success
        rs <- upC (clone su "copy" "fixture_tpl")
        assertEqual "a second walk evaluates no clone node" 0 (length [() | UpDown.Eval x <- rs, "pg-remote-" `Text.isPrefixOf` x.shorthand])

        void (sql "postgres" "CREATE DATABASE precious")
        runUp (bare su "precious" "v1") >>= assertBool "a template refuses to replace a foreign database" . not
        runUp (clone su "precious" "fixture_tpl") >>= assertBool "a clone refuses to adopt a foreign database" . not
        (catalog "precious" >>=) $ assertEqual "and the foreign database is untouched" "f|t"

        runDown (kept su "copy" "fixture_tpl") >>= assertBool "a retained clone's teardown succeeds"
        (catalog "copy" >>=) $ assertEqual "and leaves the database" "f|t"
        (sql "copy" "SELECT count(*) FROM two" >>=) $ assertEqual "data included" "0"

        runDown (clone su "copy" "fixture_tpl") >>= assertBool "the clone goes down"
        (catalog "copy" >>=) $ assertEqual "and is gone" ""
        runDown (bare su "fixture_tpl" "v2") >>= assertBool "the template goes down"
        (catalog "fixture_tpl" >>=) $ assertEqual "and is gone" ""
        runDown (clone su "precious" "fixture_tpl") >>= assertBool "a foreign database is not dropped as a clone" . not
        runDown (bare su "precious" "v1") >>= assertBool "nor as a template" . not
        (catalog "precious" >>=) $ assertEqual "and survives" "f|t"

        -- a CREATEDB admin, not a superuser
        void (sql "postgres" "CREATE ROLE builder WITH LOGIN CREATEDB PASSWORD 'builder-pw'")
        let builderPass = tmp </> "builder.pass"
        writeFile builderPass "builder-pw"
        let builder = adminAt "127.0.0.1" port "builder" builderPass
            bTpl = PGTemplate.remoteTemplate silent ignoreTrack builder (PGTemplate.Template "b_tpl" "v1") (build "builder" "builder-pw" "b_tpl" "bt")
        upC bTpl >>= noFailures "a CREATEDB admin builds a template"
        (catalog "b_tpl" >>=) $ assertEqual "locked" "t|f"
        upC (clone builder "b_copy" "b_tpl") >>= noFailures "and clones it"
        (sql "b_copy" "SELECT string_agg(tablename, ',') FROM pg_tables WHERE schemaname = 'public'" >>=) $ assertEqual "with the build's table" "bt"
        runDown (clone builder "b_copy" "b_tpl") >>= assertBool "drops its clone"
        runDown (bare builder "b_tpl" "v1") >>= assertBool "and its template"
        (sql "postgres" "SELECT count(*) FROM pg_database WHERE datname IN ('b_tpl', 'b_copy')" >>=) $ assertEqual "both gone" "0"

        -- no password anywhere public
        (_, logs, logErr) <- readProcessWithExitCode "podman" ["logs", name] ""
        assertBool "statements were logged" ("salmon-template:v2" `isInfixOfS` (logs <> logErr))
        assertBool "the admin password was not" (not ("admin-pw" `isInfixOfS` (logs <> logErr)))
        -- the one statement holding it is the test's own CREATE ROLE, logged as sent
        assertEqual "nor the builder's, beyond the test's own CREATE ROLE" 1 (Text.count "builder-pw" (Text.pack (logs <> logErr)))
        reports <- readIORef allReports
        assertBool "nor is either in the reports" (not (any (\r -> "admin-pw" `isInfixOfS` show r || "builder-pw" `isInfixOfS` show r) reports))
  where
    isInfixOfS needle hay = Text.pack needle `Text.isInfixOf` Text.pack hay
    podmanOk args = do
        (code, out, err) <- readProcessWithExitCode "podman" args ""
        case code of
            ExitSuccess -> pure out
            ExitFailure n -> fail ("podman " <> unwords args <> " exited " <> show n <> ": " <> err)
    waitReady name = go (60 :: Int)
      where
        go 0 = fail "postgres did not become ready"
        go n = do
            (code, _, _) <- readProcessWithExitCode "podman" ["exec", name, "pg_isready", "-h", "127.0.0.1", "-U", "postgres"] ""
            if code == ExitSuccess then pure () else readProcessWithExitCode "sleep" ["1"] "" >> go (n - 1)
