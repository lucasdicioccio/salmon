{-# LANGUAGE LambdaCase #-}

{- | The connection-string admin nodes ("Salmon.Builtin.Nodes.Postgres.Remote"):
a database, a login role, a group, a membership and a grant, reached over
libpq as a named admin role.

Layer 0: the conninfo, the argv (one for every statement, free of any
secret), what goes on stdin, the SQL, the readings of the checks, and what
the declarations render. Layer 2: the nodes against PostgreSQL 16 in a
podman container reached only over TCP from the host's psql, as a superuser
admin and as a @CREATEDB CREATEROLE@ admin (the shape of a managed server).
-}
module Test.PostgresRemoteSpec (tests, sandboxTests, parseConninfo) where

import Control.Exception (bracket, try)
import Control.Monad (forM_, void)
import qualified Data.ByteString as ByteString
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.Process (readProcessWithExitCode)
import System.Process.ListLike (CmdSpec (..), CreateProcess (..))
import Test.QuickCheck (Gen, chooseInt, counterexample, elements, forAll, listOf, listOf1, sublistOf, vectorOf, (===))
import Test.Tasty (DependencyType (..), TestTree, sequentialTestGroup, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)
import Test.Tasty.QuickCheck (testProperty)

import qualified Salmon.Actions.UpDown as UpDown
import Salmon.Actions.UpDown (CheckResult (..))
import Salmon.Builtin.Extension
import Salmon.Builtin.Nodes.Binary (Command (..), CommandFailed, untrackedExec)
import Salmon.Builtin.Nodes.Filesystem (File (..))
import qualified Salmon.Builtin.Nodes.Podman as Podman
import qualified Salmon.Builtin.Nodes.Postgres as Postgres
import qualified Salmon.Builtin.Nodes.Postgres.Remote as Remote
import Salmon.Op.Actions (Act (..))
import qualified Salmon.Op.Dag as Dag
import Salmon.Op.Ref (Ref, mkRef)
import Salmon.Op.Track (Track (..))
import Salmon.Reporter (silent)

import Test.Harness

tests :: TestTree
tests =
    testGroup
        "Salmon.Builtin.Nodes.Postgres.Remote (Layer 0)"
        [ testGroup "conninfo" conninfoTests
        , testGroup "argv and stdin" argvTests
        , testGroup "SQL" sqlTests
        , testGroup "check readings" readingTests
        , testGroup "declarations" declarationTests
        ]

sandboxTests :: TestTree
sandboxTests =
    sequentialTestGroup
        "Salmon.Builtin.Nodes.Postgres.Remote (Layer 2, podman, TCP only)"
        AllFinish
        [ testCase "superuser admin and CREATEDB CREATEROLE admin: create, converge, rerun is a no-op" remoteLifecycle
        ]

pw :: Text -> Postgres.Password
pw = Postgres.Password

adminAt :: Text -> Int -> Text -> FilePath -> Remote.Admin
adminAt host port role passfile =
    Remote.admin (Postgres.ConnString (Postgres.Server host port) (Postgres.User role) passfile (Postgres.Database "postgres"))

sample :: Remote.Admin
sample = adminAt "pg-primary.internal" 5000 "admin" "/run/secrets/admin.pass"

argvOf :: Remote.Admin -> [String]
argvOf a = case cmdspec (prepare (Remote.psqlRemoteRun a) (Remote.RemoteCreateDB "x")) of
    RawCommand exe args -> exe : args
    ShellCommand line -> [line]

isInfixOfS :: String -> String -> Bool
isInfixOfS needle hay = Text.pack needle `Text.isInfixOf` Text.pack hay

-- | Anything a name may hold, quotes, backslashes, spaces and @$@ included.
genName :: Gen Text
genName = Text.pack <$> listOf1 (elements (['a' .. 'z'] <> ['A' .. 'Z'] <> "0123456789_ '\"\\$=-"))

genAsciiPassword :: Gen Text
genAsciiPassword = Text.pack <$> listOf (elements (['\t', '\n'] <> [' ' .. '~']))

genMarkedPassword :: Gen Text
genMarkedPassword = ("SECRET~" <>) <$> genAsciiPassword

genSalt :: Gen ByteString.ByteString
genSalt = ByteString.pack . fmap fromIntegral <$> (chooseInt (1, 32) >>= \n -> vectorOf n (chooseInt (0, 255)))

{- | libpq's reading of a keyword/value conninfo (@conninfo_parse@): words
of @key = value@, a value either bare or single-quoted with @\\@ escaping
the next character. Enough of it to check what 'Remote.conninfo' writes.
-}
parseConninfo :: Text -> Maybe [(Text, Text)]
parseConninfo = go . Text.unpack
  where
    go s = case dropWhile (== ' ') s of
        "" -> Just []
        s' -> do
            let (k, rest) = break (== '=') s'
            rest' <- case rest of
                '=' : r -> Just r
                _ -> Nothing
            (v, more) <- value rest'
            ((Text.pack k, Text.pack v) :) <$> go more
    value ('\'' : r) = quoted r
    value r = Just (break (== ' ') r)
    quoted ('\\' : c : r) = (\(v, m) -> (c : v, m)) <$> quoted r
    quoted ('\'' : r) = Just ("", r)
    quoted (c : r) = (\(v, m) -> (c : v, m)) <$> quoted r
    quoted [] = Nothing

-------------------------------------------------------------------------------

conninfoTests :: [TestTree]
conninfoTests =
    [ testCase "keyword/value, every value quoted, the declared ones last" $
        assertEqual
            ""
            "sslmode='verify-full' host='pg-primary.internal' port='5000' user='admin' dbname='postgres'"
            (Remote.conninfo sample{Remote.admin_options = [("sslmode", "verify-full")]})
    , testProperty "libpq reads back host, port, user and dbname as declared, whatever they hold" $
        forAll genName $ \host -> forAll genName $ \role -> forAll genName $ \db -> forAll (chooseInt (1, 65535)) $ \port ->
            let a = Remote.admin (Postgres.ConnString (Postgres.Server host port) (Postgres.User role) "/p" (Postgres.Database db))
             in parseConninfo (Remote.conninfo a)
                    === Just [("host", host), ("port", Text.pack (show port)), ("user", role), ("dbname", db)]
    , testProperty "a password among the options is dropped, whatever its case" $
        forAll genMarkedPassword $ \p -> forAll (elements ["password", "PASSWORD", "Password"]) $ \k ->
            let c = Remote.conninfo sample{Remote.admin_options = [("sslmode", "require"), (k, p)]}
             in counterexample (Text.unpack c) (not ("SECRET~" `Text.isInfixOf` c))
    , testProperty "an option cannot override where the statements go" $
        forAll genName $ \h ->
            let Just kvs = parseConninfo (Remote.conninfo sample{Remote.admin_options = [("host", h), ("dbname", h)]})
             in (lookup "host" (reverse kvs), lookup "dbname" (reverse kvs)) === (Just "pg-primary.internal", Just "postgres")
    ]

-------------------------------------------------------------------------------

argvTests :: [TestTree]
argvTests =
    [ testCase "one argv for every statement: bash reads the password, psql the script" $ do
        assertEqual
            "argv"
            [ "bash"
            , "-c"
            , "IFS= read -r -d '' PGPASSWORD || true; export PGPASSWORD; exec psql \"$@\""
            , "psql"
            , "-X"
            , "-w"
            , "-q"
            , "-v"
            , "ON_ERROR_STOP=1"
            , "-v"
            , "VERBOSITY=terse"
            , "-d"
            , "host='pg-primary.internal' port='5000' user='admin' dbname='postgres'"
            , "-f"
            , "-"
            ]
            (argvOf sample)
        let stmts = [Remote.RemoteCreateDB "d", Remote.RemoteCreateRole "u", Remote.RemoteCreateGroupRole "g", Remote.RemoteAddMember "g" "u"]
            argvs = [cmdspec (prepare (Remote.psqlRemoteRun sample) s) | s <- stmts]
        assertBool "the same for all" (all (== head argvs) argvs)
        assertBool "no environment of its own" (null (env (prepare (Remote.psqlRemoteRun sample) (Remote.RemoteCreateRole "u"))))
    , testProperty "stdin is the password, a NUL, then the script" $
        forAll genAsciiPassword $ \p -> forAll genName $ \sql ->
            Remote.adminStdin (pw p) sql === Text.encodeUtf8 p <> "\0" <> Text.encodeUtf8 sql
    , testCase "run for real: psql gets the admin password in PGPASSWORD only and the script on stdin; reports and failure text are free of it" $
        withTempDir $ \tmp -> do
            let secret = "SECRET~it's a \\ back:slash\n" :: Text
                rolePass = "SECRET~role-password"
                bin = tmp </> "bin"
                withPath p = Command $ \s -> (prepare (Remote.psqlRemoteRun sample) s){env = Just [("PATH", p <> ":/usr/bin:/bin")]}
                sql = Remote.remoteLoginRoleSql "0123456789abcdef" "app" (pw rolePass)
            mapM_ (\d -> void (readProcessWithExitCode "mkdir" ["-p", bin </> d] "")) ["ok", "failing"]
            writeExecutable (bin </> "ok" </> "psql") $
                unlines
                    [ "#!/bin/bash"
                    , "printf '%s\\n' \"$@\" > " <> show (tmp </> "argv")
                    , "printf '%s' \"$PGPASSWORD\" > " <> show (tmp </> "pgpassword")
                    , "cat > " <> show (tmp </> "stdin")
                    ]
            writeExecutable (bin </> "failing" </> "psql") $
                unlines ["#!/bin/bash", "cat > /dev/null", "echo 'psql:<stdin>:2: ERROR:  boom' >&2", "exit 3"]
            (r, readBack) <- capture
            untrackedExec (withPath (bin </> "ok")) (Remote.RemoteCreateRole "app") (Remote.adminStdin (pw secret) sql) r
            passed <- ByteString.readFile (tmp </> "pgpassword")
            stdin <- ByteString.readFile (tmp </> "stdin")
            recorded <- readFile (tmp </> "argv")
            reports <- readBack
            assertEqual "PGPASSWORD is the admin password, byte for byte" (Text.encodeUtf8 secret) passed
            assertEqual "psql's stdin is the script, and only it" (Text.encodeUtf8 sql) stdin
            assertBool "argv as executed" (not ("SECRET~" `isInfixOfS` recorded))
            assertBool "reports" (not (any (("SECRET~" `isInfixOfS`) . show) reports))

            (r', readBack') <- capture
            failed <- try (untrackedExec (withPath (bin </> "failing")) (Remote.RemoteCreateRole "app") (Remote.adminStdin (pw secret) sql) r') :: IO (Either CommandFailed ())
            reports' <- readBack'
            case failed of
                Right () -> assertFailure "a failing psql fails up"
                Left e -> assertBool (show e) (not ("SECRET~" `isInfixOfS` show e))
            assertBool "reports of the failure" (not (any (("SECRET~" `isInfixOfS`) . show) reports'))
    , testCase "a check whose admin password file cannot be read is Unknown, and nothing is run" $ do
        let a = adminAt "127.0.0.1" 1 "admin" "/nonexistent/salmon-test/admin.pass"
        Remote.remoteQuery a "SELECT 1;\n" >>= assertEqual "" (Left "the admin password file cannot be read")
        Remote.existsCheck a "SELECT 1;\n" "missing" >>= assertEqual "" Unknown
    ]

-------------------------------------------------------------------------------

sqlTests :: [TestTree]
sqlTests =
    [ testCase "CREATE DATABASE through \\gexec, guarded by pg_database" $
        assertEqual
            ""
            "SELECT 'CREATE DATABASE \"Odd''Db\"' WHERE NOT EXISTS (SELECT FROM pg_database WHERE datname = 'Odd''Db') \\gexec\n"
            (Remote.createDatabaseSql "Odd'Db")
    , testCase "a login role: created if missing, then its password set by verifier" $
        assertEqual
            ""
            ( Text.unlines
                [ "DO $salmon0$ BEGIN IF NOT EXISTS (SELECT FROM pg_roles WHERE rolname = 'app') THEN CREATE ROLE \"app\" WITH LOGIN; END IF; END $salmon0$;"
                , "SELECT current_setting('password_encryption') IN ('md5', 'on') AS salmon_md5 \\gset"
                , "\\if :salmon_md5"
                , "ALTER ROLE \"app\" WITH LOGIN PASSWORD " <> quoted (Postgres.md5Verifier "app" (pw "pencil")) <> ";"
                , "\\else"
                , "ALTER ROLE \"app\" WITH LOGIN PASSWORD " <> quoted (Postgres.scramVerifier 4096 "0123456789abcdef" (pw "pencil")) <> ";"
                , "\\endif"
                ]
            )
            (Remote.remoteLoginRoleSql "0123456789abcdef" "app" (pw "pencil"))
    , testCase "a group: no LOGIN" $
        assertEqual
            ""
            "DO $salmon0$ BEGIN IF NOT EXISTS (SELECT FROM pg_roles WHERE rolname = 'readers') THEN CREATE ROLE \"readers\"; END IF; END $salmon0$;\n"
            (Remote.createRoleIfMissingSql "readers" "")
    , testCase "a membership and a grant" $ do
        assertEqual "member" "GRANT \"readers\" TO \"app\";\n" (Remote.addMemberSql "readers" "app")
        assertEqual
            "grant"
            "GRANT CREATE, CONNECT ON DATABASE \"appdb\" TO \"app\";\n"
            (Remote.grantSql (Postgres.AccessRight (Postgres.Database "appdb") (Postgres.UserRole (Postgres.User "app")) [Postgres.CREATE, Postgres.CONNECT]))
    , testProperty "the role script never holds an ASCII password, and holds both verifiers the check accepts" $
        forAll genName $ \role -> forAll genMarkedPassword $ \p -> forAll genSalt $ \salt ->
            let sql = Remote.remoteLoginRoleSql salt role (pw p)
                scram = Postgres.scramVerifier 4096 salt (pw p)
                md5 = Postgres.md5Verifier role (pw p)
             in counterexample (Text.unpack sql) $
                    not (p `Text.isInfixOf` sql)
                        && (" PASSWORD " <> quoted scram <> ";\n") `Text.isInfixOf` sql
                        && (" PASSWORD " <> quoted md5 <> ";\n") `Text.isInfixOf` sql
                        && Postgres.interpretRoleAuthRow role (pw p) ("t|" <> scram) == Success
                        && Postgres.interpretRoleAuthRow role (pw p) ("t|" <> md5) == Success
    , testProperty "a name never ends its quoting: identifiers and literals round-trip, the DO body keeps its tag" $
        forAll genName $ \name ->
            let sql = Remote.createRoleIfMissingSql name "LOGIN"
                Just body = Text.stripPrefix "DO " sql
                tag = Text.takeWhile (/= ' ') body
                inner = Text.drop (Text.length tag) body
             in counterexample (Text.unpack sql) $
                    lexQuoted '"' (Postgres.quoteIdent name) == Just (name, "")
                        && lexQuoted '\'' (Postgres.quoteLiteral name) == Just (name, "")
                        && Text.count tag inner == 1
                        && (tag <> ";\n") `Text.isSuffixOf` inner
                        && ("rolname = " <> Postgres.quoteLiteral name <> ")") `Text.isInfixOf` sql
    , testCase "a name holding two adjacent single quotes (the seed of bug e9dc3168) round-trips" $ do
        -- The first oracle undid a doubling of single quotes that quoteIdent
        -- never does, so it rejected every name with '' in it.
        let name = "a''b\"\"c'"
        assertEqual "ident" (Just (name, "")) (lexQuoted '"' (Postgres.quoteIdent name))
        assertEqual "literal" (Just (name, "")) (lexQuoted '\'' (Postgres.quoteLiteral name))
        assertEqual "sql" "DO $salmon0$ BEGIN IF NOT EXISTS (SELECT FROM pg_roles WHERE rolname = 'a''''b\"\"c''') THEN CREATE ROLE \"a''b\"\"\"\"c'\" WITH LOGIN; END IF; END $salmon0$;\n" (Remote.createRoleIfMissingSql name "LOGIN")
    , testProperty "the rendered SQL is a function of the declaration (same input, same text)" $
        forAll genName $ \d -> forAll genName $ \u ->
            (Remote.createDatabaseSql d, Remote.addMemberSql d u, Remote.grantedSql d u)
                === (Remote.createDatabaseSql d, Remote.addMemberSql d u, Remote.grantedSql d u)
    ]

{- | PostgreSQL's lexer reading one quoted token (@q@ is @\"@ for an
identifier, @'@ for a literal with @standard_conforming_strings@): from the
opening quote to the first lone @q@, a doubled one standing for itself.
Returns the value and what follows the closing quote, so a name that ends
its quoting early leaves a non-empty rest.
-}
lexQuoted :: Char -> Text -> Maybe (Text, Text)
lexQuoted q t = Text.uncons t >>= \(c, rest) -> if c == q then go [] rest else Nothing
  where
    go acc s = case Text.uncons s of
        Nothing -> Nothing
        Just (c, s')
            | c == q -> case Text.uncons s' of
                Just (c', s'') | c' == q -> go (q : acc) s''
                _ -> Just (Text.pack (reverse acc), s')
            | otherwise -> go (c : acc) s'

quoted :: Text -> Text
quoted t = "'" <> Text.replace "'" "''" t <> "'"

-------------------------------------------------------------------------------

genRights :: Gen [Postgres.PGRight]
genRights = sublistOf [Postgres.CREATE, Postgres.CONNECT]

aclFor :: [Postgres.PGRight] -> Postgres.AccessRight
aclFor = Postgres.AccessRight (Postgres.Database "appdb") (Postgres.UserRole (Postgres.User "app"))

render :: Postgres.PGRight -> Text
render Postgres.CREATE = "CREATE"
render Postgres.CONNECT = "CONNECT"

readingTests :: [TestTree]
readingTests =
    [ testCase "exists: a row is Success, none the named Failure" $ do
        assertEqual "row" Success (Remote.interpretExists "missing" "1\n")
        assertEqual "none" (Failure "missing") (Remote.interpretExists "missing" "\n")
    , testCase "grant: the missing right is named" $
        assertEqual "" (Failure "app lacks CREATE on database appdb") (Remote.interpretGrantRows (aclFor [Postgres.CONNECT, Postgres.CREATE]) "CONNECT\nTEMPORARY\n")
    , testProperty "grant: Success exactly when every declared right is held" $
        forAll genRights $ \declared -> forAll genRights $ \held -> forAll (elements [[], ["TEMPORARY"]]) $ \others ->
            let out = Text.unlines (fmap render held <> others)
             in (Remote.interpretGrantRows (aclFor declared) out == Success) === all ((`elem` fmap render held) . render) declared
    ]

-------------------------------------------------------------------------------

actAt :: Ref -> Op -> Act Extension
actAt k o =
    maybe (error "no such node") id $
        Map.lookup k (Dag.dagNodes (Dag.foldDag Dag.sameRepresentative (evalDeps o)))

declarationTests :: [TestTree]
declarationTests =
    [ testCase "help and refs: the site is host, port and name; no notes" $ do
        let site = ("pg-primary.internal" :: Text, 5000 :: Int)
            db = actAt (mkRef "pg-remote-db" (fst site, snd site, "appdb" :: Text)) (Remote.remoteDatabase silent ignoreTrack sample (Postgres.Database "appdb"))
            g = actAt (mkRef "pg-remote-group" (fst site, snd site, "readers" :: Text)) (Remote.remoteGroup silent ignoreTrack sample (Postgres.Group "readers"))
            u = actAt (mkRef "pg-remote-user" (fst site, snd site, "app" :: Text)) (Remote.remoteUserPassFile silent ignoreTrack sample (PreExisting "/run/secrets/app.pass") (Postgres.User "app"))
            m = actAt (mkRef "pg-remote-member" (fst site, snd site, "readers" :: Text, "app" :: Text)) (Remote.remoteGroupMember silent ignoreTrack sample (Postgres.Group "readers") ignoreTrack (Postgres.UserRole (Postgres.User "app")))
            gr = actAt (mkRef "pg-remote-grant" (fst site, snd site, "appdb" :: Text, "app" :: Text)) (Remote.remoteGrant silent ignoreTrack sample ignoreTrack ignoreTrack (aclFor [Postgres.CONNECT]))
        assertEqual "db" "create db appdb at pg-primary.internal:5000" db.extension.help
        assertEqual "group" "creates group readers at pg-primary.internal:5000" g.extension.help
        assertEqual "user" "set user password for app at pg-primary.internal:5000 from file at /run/secrets/app.pass" u.extension.help
        assertEqual "member" "add app to readers at pg-primary.internal:5000" m.extension.help
        assertEqual "grant" "grant CONNECT on appdb to app at pg-primary.internal:5000" gr.extension.help
        forM_ [db, g, u, m, gr] $ \a -> assertEqual "notes" [] a.extension.notes
    , testCase "a local and a remote database of the same name are not the same node" $
        assertBool "" (mkRef "pg-db" ((5432 :: Int, "appdb" :: Text), Postgres.postgresAdminRunAs) /= mkRef "pg-remote-db" ("127.0.0.1" :: Text, 5432 :: Int, "appdb" :: Text))
    , testProperty "the ref is stable: the same declaration, the same ref; another server, another ref" $
        forAll genName $ \n -> forAll genName $ \h ->
            let refOf a = (actAt' (Remote.remoteGroup silent ignoreTrack a (Postgres.Group n))).extension.ref
                other = adminAt h 5001 "admin" "/p"
             in (refOf sample == refOf sample) && refOf sample /= refOf other
    , testProperty "nothing public holds the password of an in-memory user or the admin's" $
        forAll genMarkedPassword $ \p ->
            let a = actAt' (Remote.remoteUser silent ignoreTrack sample (Postgres.User "app") (pw p))
             in not (any ("SECRET~" `Text.isInfixOf`) (a.extension.help : a.extension.notes))
    , testCase "the existing local declarations render as before" $ do
        -- its ref carries the identity since feature 063ed470
        let local = actAt (mkRef "pg-db" ((5432 :: Int, "appdb" :: Text), Postgres.postgresAdminRunAs)) (Postgres.database silent ignoreTrack ignoreTrack 5432 (Postgres.Database "appdb"))
        assertEqual "help" "create db appdb" local.extension.help
        -- no note: the default identity adds none (owner, 2026-12-19, feature 3b1da0cf;
        -- it carried "runs as postgres via runuser" from feature f5e260b9 until then)
        assertEqual "notes" [] local.extension.notes
    ]
  where
    -- the one node whose shorthand starts with pg-remote-, the declared one
    actAt' o =
        case [a | a <- Map.elems (Dag.dagNodes (Dag.foldDag Dag.sameRepresentative (evalDeps o))), "pg-remote-" `Text.isPrefixOf` a.shorthand] of
            [a] -> a
            as -> error ("expected one pg-remote- node, got " <> show (length as))

-------------------------------------------------------------------------------

{- | Against @postgres:16-alpine@, published on a free host port and reached
only through it by the host's psql: no @sudo@, no @podman exec@ in the
nodes' path.

As the superuser: a database (one with an upper case letter and a quote in
its name), a group, a login role from a password file, its membership and a
grant; every check fails before, holds after, and a second walk runs
nothing. The role logs in over TCP to its database. A password changed by
hand is seen and put back. A wrong admin password fails @up@ and makes the
checks 'Unknown'.

As an admin with @CREATEDB CREATEROLE@ only (the shape of a managed server):
the same graph converges; the role check is 'Unknown' (@pg_authid@ is
refused), so a second walk sets the password again and leaves the rest.
-}
remoteLifecycle :: IO ()
remoteLifecycle = requireExecutable "podman" $ requireExecutable "psql" $ withTempDir $ \tmp -> do
    hostPort <- freeTcpPort
    name <- freshName
    let image = "docker.io/library/postgres:16-alpine"
        run = ["run", "-d", "--name", name, "-p", "127.0.0.1:" <> Text.unpack hostPort <> ":5432", "-e", "POSTGRES_PASSWORD=admin-pw-\\'q", image, "-c", "log_statement=all"]
    bracket (podmanOk run) (const (void (readProcessWithExitCode "podman" ["rm", "-f", name] ""))) $ \_ -> do
        waitReady name
        let port = read (Text.unpack hostPort) :: Int
            adminPass = tmp </> "admin.pass"
            appPass = tmp </> "app.pass"
            su = adminAt "127.0.0.1" port "postgres" adminPass
            graph a dbName =
                let db = Postgres.Database dbName
                    g = Postgres.Group "readers"
                    u = Postgres.User "app"
                    mkDb = Track (Remote.remoteDatabase silent ignoreTrack a)
                    mkRole = Track $ \case
                        Postgres.UserRole uu -> Remote.remoteUserPassFile silent ignoreTrack a (PreExisting appPass) uu
                        Postgres.GroupRole gg -> Remote.remoteGroup silent ignoreTrack a gg
                 in [ Remote.remoteGrant silent ignoreTrack a mkDb mkRole (Postgres.AccessRight db (Postgres.UserRole u) [Postgres.CONNECT, Postgres.CREATE])
                    , Remote.remoteGroupMember silent ignoreTrack a g mkRole (Postgres.UserRole u)
                    ]
            -- one check per node, however many of the declared ops reach it
            checksOf ops =
                sequence
                    [ a.extension.check
                    | a <- Map.elems (Map.unions [Dag.dagNodes (Dag.foldDag Dag.sameRepresentative (evalDeps o)) | o <- ops])
                    , "pg-remote-" `Text.isPrefixOf` a.shorthand
                    ]
            evals = length . filter isEval
            -- one walk over the whole declaration, as `run up` would do it
            upAll ops = runUpCapturing (op "remote-graph" (deps ops) id)
        writeFile adminPass "admin-pw-\\'q"
        writeFile appPass "app-password\n"

        -- superuser admin
        let ops = graph su "Odd'Db"
        before <- checksOf ops
        assertBool ("before: " <> show before) (all isFailure before)
        r1 <- upAll ops
        assertBool ("first walk: " <> show (failures r1)) (null (failures r1))
        after <- checksOf ops
        assertEqual "after" (fmap (const Success) after) after
        r2 <- upAll ops
        assertEqual "a second walk runs nothing" 0 (evals r2)

        -- the role logs in over TCP, to the quoted database
        (code, out, err) <- readProcessWithExitCode "env" ["PGPASSWORD=app-password\n", "psql", "-X", "-w", "-tA", "-d", "host=127.0.0.1 port=" <> Text.unpack hostPort <> " user=app dbname='Odd\\'Db'", "-c", "SELECT pg_has_role('app', 'readers', 'member')"] ""
        assertEqual (out <> err) ExitSuccess code
        assertEqual "member of readers" "t" (filter (/= '\n') out)

        -- a drift is seen and put back
        psqlAsAdmin hostPort "ALTER ROLE app PASSWORD 'changed-by-hand'"
        drifted <- checksOf ops
        assertBool ("drift seen: " <> show drifted) (any isFailure drifted)
        r3 <- upAll ops
        assertBool "a drift is put back" (null (failures r3) && evals r3 >= 1)
        checksOf ops >>= \cs -> assertEqual "converged" (fmap (const Success) cs) cs

        -- a wrong admin password: up fails, checks are Unknown
        let wrongPass = tmp </> "wrong.pass"
        writeFile wrongPass "nope"
        let wrong = adminAt "127.0.0.1" port "postgres" wrongPass
        runUp (Remote.remoteDatabase silent ignoreTrack wrong (Postgres.Database "never")) >>= assertBool "a wrong admin password fails up" . not
        Remote.existsCheck wrong (Remote.databaseExistsSql "postgres") "x" >>= assertEqual "and its check is Unknown" Unknown

        -- no password in the server log (log_statement = all)
        (_, logs, logErr) <- readProcessWithExitCode "podman" ["logs", name] ""
        assertBool "statements were logged" ("ALTER ROLE \"app\" WITH LOGIN PASSWORD 'SCRAM-SHA-256$4096:" `isInfixOfS` (logs <> logErr))
        assertBool "the role's password was not" (not ("app-password" `isInfixOfS` (logs <> logErr)))
        assertBool "the admin's was not" (not ("admin-pw" `isInfixOfS` (logs <> logErr)))

        -- a CREATEDB CREATEROLE admin, as on a managed server
        psqlAsAdmin hostPort "CREATE ROLE manager WITH LOGIN CREATEDB CREATEROLE PASSWORD 'manager-pw'"
        let mgrPass = tmp </> "manager.pass"
        writeFile mgrPass "manager-pw"
        let mgr = adminAt "127.0.0.1" port "manager" mgrPass
            mgrGraph =
                let db = Postgres.Database "managed"
                    mkDb = Track (Remote.remoteDatabase silent ignoreTrack mgr)
                    mkRole = Track $ \case
                        Postgres.UserRole uu -> Remote.remoteUserPassFile silent ignoreTrack mgr (PreExisting appPass) uu
                        Postgres.GroupRole gg -> Remote.remoteGroup silent ignoreTrack mgr gg
                 in [ Remote.remoteGrant silent ignoreTrack mgr mkDb mkRole (Postgres.AccessRight db (Postgres.UserRole (Postgres.User "tenant")) [Postgres.CONNECT])
                    , Remote.remoteGroupMember silent ignoreTrack mgr (Postgres.Group "tenants") mkRole (Postgres.UserRole (Postgres.User "tenant"))
                    ]
        m1 <- upAll mgrGraph
        assertBool ("managed walk: " <> show (failures m1)) (null (failures m1))
        mcs <- checksOf mgrGraph
        assertEqual "the role check is Unknown (pg_authid refused), the rest hold" (1, 4) (length (filter (== Unknown) mcs), length (filter (== Success) mcs))
        m2 <- upAll mgrGraph
        assertBool "a second walk fails nothing" (null (failures m2))
        assertEqual "and runs only the role, whose check cannot tell" 1 (evals m2)
  where
    isFailure (Failure _) = True
    isFailure _ = False
    isEval (UpDown.Eval a) = "pg-remote-" `Text.isPrefixOf` a.shorthand
    isEval _ = False
    failures = concatMap $ \case
        UpDown.Failed a e -> [Text.unpack a.extension.help <> ": " <> show e]
        UpDown.Blocked a -> ["blocked: " <> Text.unpack a.extension.help]
        _ -> []
    freshName = Text.unpack . Podman.getContainerName <$> freshContainerName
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
    psqlAsAdmin hostPort sql = do
        (code, out, err) <- readProcessWithExitCode "env" ["PGPASSWORD=admin-pw-\\'q", "psql", "-X", "-w", "-d", "host=127.0.0.1 port=" <> Text.unpack hostPort <> " user=postgres dbname=postgres", "-c", sql] ""
        assertEqual (out <> err) ExitSuccess code
