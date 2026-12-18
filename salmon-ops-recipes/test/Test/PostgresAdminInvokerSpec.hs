{- | The Postgres admin nodes under an 'Invoker' (feature f5e260b9, step 4 of
@specs/multi-user-privilege-separation.md@): 'Postgres.psqlAdminRun' renders
the bare command and the nodes run it as @postgres@ through
'Postgres.postgresAdmin' (@runuser -u postgres --@), where every command used
to start with @sudo -u postgres@; 'Postgres.adminScript' copies its script
@0640@, group @postgres@, where it used to @chmod a+r@ it.

Layer 0 only: argv as rendered (against a copy of the @sudo@ renderer this
replaced), and each node's @ref@, @help@ and @notes@ (the @ref@ and @help@
are those the nodes had; the notes gain the identity). No process is
started here; the Layer 2 tests in "Test.PostgresInitSpec",
"Test.PostgresUserSpec", "Test.PostgresTemplateSpec" and others run the
nodes against a containerised PostgreSQL through a @runuser@ shim.
-}
module Test.PostgresAdminInvokerSpec (tests) where

import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import System.FilePath ((</>))
import System.Process.ListLike (CmdSpec (..), CreateProcess (..))
import Test.QuickCheck (Gen, chooseInt, counterexample, elements, forAll, forAllShow, listOf, listOf1, oneof, sublistOf, (.&&.), (===))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, testCase)
import Test.Tasty.QuickCheck (testProperty)

import Salmon.Builtin.Extension
import Salmon.Builtin.Nodes.Binary (Command (..))
import Salmon.Builtin.Nodes.Filesystem (File (..))
import qualified Salmon.Builtin.Nodes.Filesystem as FS
import qualified Salmon.Builtin.Nodes.Postgres as Postgres
import Salmon.Builtin.Nodes.RunAs (Invoker (..), Mechanism (..), RunAs (..), commandAs)
import Salmon.Builtin.Nodes.User.Identity (User (..))
import Salmon.Op.Actions (Act (..))
import qualified Salmon.Op.Dag as Dag
import Salmon.Op.Ref (Ref, mkRef)
import Salmon.Reporter (silent)

tests :: TestTree
tests =
    testGroup
        "Salmon.Builtin.Nodes.Postgres admin nodes under an Invoker (Layer 0)"
        [ testGroup "argv" argvTests
        , testGroup "nodes" nodeTests
        , testGroup "adminScript" adminScriptTests
        ]

-------------------------------------------------------------------------------

argvOf :: CreateProcess -> [String]
argvOf p = case cmdspec p of
    RawCommand exe args -> exe : args
    ShellCommand line -> [line]

-- | What the nodes run: the bare command under 'Postgres.postgresAdminRunAs'.
invokedArgv :: Postgres.Port -> Postgres.PsqlAdmin -> [String]
invokedArgv port = argvOf . prepare (commandAs Postgres.postgresAdminRunAs (Postgres.psqlAdminRun port))

bareArgv :: Postgres.Port -> Postgres.PsqlAdmin -> [String]
bareArgv port = argvOf . prepare (Postgres.psqlAdminRun port)

argvTests :: [TestTree]
argvTests =
    [ testCase "the identity is postgres, by runuser" $ do
        assertEqual "" (RunAsUser ViaRunuser (User "postgres")) Postgres.postgresAdminRunAs
        assertEqual "" (RunAsUser ViaRunuser (User "postgres")) (Postgres.postgresAdmin ignoreTrack).invoker_runAs
    , testProperty "every command is the old one with runuser -u postgres -- where sudo -u postgres was" $
        forAll genPort $ \port -> forAllShow genAdmin showAdmin $ \c ->
            let old = legacySudoArgv port c
             in counterexample (show (old, invokedArgv port c)) $
                    (take 3 old === ["sudo", "-u", "postgres"])
                        .&&. (invokedArgv port c === ["runuser", "-u", "postgres", "--"] <> drop 3 old)
    , testProperty "the bare command names psql (bash for CREATE DATABASE), never a wrapper" $
        forAll genPort $ \port -> forAllShow genAdmin showAdmin $ \c ->
            take 1 (bareArgv port c) === [if isCreateDB c then "bash" else "psql"]
    , testProperty "every command connects to the given port" $
        forAll genPort $ \port -> forAllShow genAdmin showAdmin $ \c ->
            let argv = bareArgv port c
             in counterexample (show argv) $
                    ("-p" `elem` argv && show port `elem` argv) || any (("-p " <> show port) `isInfixOfS`) argv
    , testCase "an admin script, pinned" $
        assertEqual
            ""
            ["runuser", "-u", "postgres", "--", "psql", "-p", "5433", "-f", "/opt/salmon/postgres/migrations/admin/m/001.sql", "appdb"]
            (invokedArgv 5433 (Postgres.AdminScript "appdb" "/opt/salmon/postgres/migrations/admin/m/001.sql"))
    , testCase "CREATE DATABASE, pinned: the check-then-create shell runs as postgres" $
        assertEqual
            ""
            [ "runuser"
            , "-u"
            , "postgres"
            , "--"
            , "bash"
            , "-c"
            , "psql -p 5432 -tAc \"SELECT 1 FROM pg_database WHERE datname = 'appdb'\" | grep -q 1 || psql -p 5432 -c 'CREATE DATABASE appdb'"
            ]
            (invokedArgv 5432 (Postgres.CreateDB "appdb"))
    , testCase "the role commands read their SQL on stdin, pinned" $
        assertEqual
            ""
            ["runuser", "-u", "postgres", "--", "psql", "-p", "5432", "-X", "-q", "-v", "ON_ERROR_STOP=1", "-v", "VERBOSITY=terse", "-f", "-"]
            (invokedArgv 5432 (Postgres.CreateReplicationUser "repl" (Postgres.Password "SECRET~")))
    , testProperty "no password reaches argv" $
        forAll genPort $ \port -> forAll (listOf1 (elements "abc'\\ ")) $ \p ->
            let secret = "SECRET~" <> p
                argvs = [invokedArgv port c | c <- [Postgres.CreateUser "app" (Postgres.Password (Text.pack secret)), Postgres.CreateReplicationUser "r" (Postgres.Password (Text.pack secret))]]
             in counterexample (show argvs) (not (any (any ("SECRET~" `isInfixOfS`)) argvs))
    ]

isCreateDB :: Postgres.PsqlAdmin -> Bool
isCreateDB (Postgres.CreateDB _) = True
isCreateDB _ = False

isInfixOfS :: String -> String -> Bool
isInfixOfS needle hay = Text.pack needle `Text.isInfixOf` Text.pack hay

{- | @psqlAdminRun_Sudo@ as it was before this feature (less its
@ChmodAdminScript@ case, which is gone): the reference for "only the
wrapper changed".
-}
legacySudoArgv :: Postgres.Port -> Postgres.PsqlAdmin -> [String]
legacySudoArgv port c = case c of
    Postgres.AdminScript name path -> sudoPsql (portArgs <> ["-f", path, Text.unpack name])
    Postgres.CreateDB name ->
        [ "sudo"
        , "-u"
        , "postgres"
        , "bash"
        , "-c"
        , mconcat
            [ "psql -p "
            , show port
            , " -tAc \"SELECT 1 FROM pg_database WHERE datname = '"
            , Text.unpack name
            , "'\" | grep -q 1 || psql -p "
            , show port
            , " -c 'CREATE DATABASE "
            , Text.unpack name
            , "'"
            ]
        ]
    Postgres.CreateUser _ _ -> fromStdin
    Postgres.CreateReplicationUser _ _ -> fromStdin
    Postgres.AlterSystemSet param val -> sudoPsql (portArgs <> ["-c", unwords ["ALTER SYSTEM SET", Text.unpack param, "=", "'" <> Text.unpack val <> "'"]])
    Postgres.ReloadConf -> sudoPsql (portArgs <> ["-c", "SELECT pg_reload_conf();"])
    Postgres.EnsurePhysicalReplicationSlot slot ->
        sudoPsql
            ( portArgs
                <> [ "-c"
                   , mconcat
                        [ "DO $$ BEGIN IF NOT EXISTS (SELECT 1 FROM pg_replication_slots WHERE slot_name = '"
                        , Text.unpack slot
                        , "') THEN PERFORM pg_create_physical_replication_slot('"
                        , Text.unpack slot
                        , "'); END IF; END $$;"
                        ]
                   ]
            )
    Postgres.CreateGroup name ->
        sudoPsql
            ( portArgs
                <> [ "-c"
                   , mconcat
                        [ "DO $$ BEGIN IF NOT EXISTS (SELECT FROM pg_roles WHERE rolname = '"
                        , Text.unpack name
                        , "') THEN CREATE ROLE "
                        , Text.unpack name
                        , "; END IF; END $$;"
                        ]
                   ]
            )
    Postgres.GroupMembership g u -> sudoPsql (portArgs <> ["-c", unwords ["ALTER GROUP", Text.unpack g, "ADD USER", Text.unpack u]])
    Postgres.DatabaseOwnership d u -> sudoPsql (portArgs <> ["-c", unwords ["ALTER DATABASE", Text.unpack d, "OWNER TO", Text.unpack u]])
    Postgres.Grant acl ->
        sudoPsql
            ( portArgs
                <> [ "-c"
                   , unwords
                        [ "GRANT"
                        , Text.unpack (Text.intercalate "," (fmap renderRight acl.access_rights))
                        , "ON DATABASE"
                        , Text.unpack acl.access_database.getDatabase
                        , "TO"
                        , Text.unpack (Postgres.roleName acl.access_role)
                        ]
                   ]
            )
  where
    portArgs = ["-p", show port]
    sudoPsql args = ["sudo", "-u", "postgres", "psql"] <> args
    fromStdin = sudoPsql (portArgs <> ["-X", "-q", "-v", "ON_ERROR_STOP=1", "-v", "VERBOSITY=terse", "-f", "-"])
    renderRight Postgres.CREATE = "CREATE"
    renderRight Postgres.CONNECT = "CONNECT"

genPort :: Gen Postgres.Port
genPort = chooseInt (1024, 65535)

genName :: Gen Text
genName = Text.pack <$> listOf1 (elements "abcz_09")

genAdmin :: Gen Postgres.PsqlAdmin
genAdmin =
    oneof
        [ Postgres.CreateDB <$> genName
        , Postgres.CreateUser <$> genName <*> (Postgres.Password <$> genName)
        , Postgres.CreateReplicationUser <$> genName <*> (Postgres.Password <$> genName)
        , Postgres.CreateGroup <$> genName
        , Postgres.Grant <$> genAcl
        , Postgres.GroupMembership <$> genName <*> genName
        , Postgres.AdminScript <$> genName <*> ((\n -> "/opt/salmon/postgres/migrations/admin" </> Text.unpack n) <$> genName)
        , Postgres.DatabaseOwnership <$> genName <*> genName
        , Postgres.AlterSystemSet <$> genName <*> (Text.pack <$> listOf (elements "ab 1,"))
        , pure Postgres.ReloadConf
        , Postgres.EnsurePhysicalReplicationSlot <$> genName
        ]

genAcl :: Gen Postgres.AccessRight
genAcl =
    Postgres.AccessRight
        <$> (Postgres.Database <$> genName)
        <*> oneof [Postgres.UserRole . Postgres.User <$> genName, Postgres.GroupRole . Postgres.Group <$> genName]
        <*> sublistOf [Postgres.CREATE, Postgres.CONNECT]

-------------------------------------------------------------------------------

nodesOf :: Op -> Map.Map Ref (Act Extension)
nodesOf o = Dag.dagNodes (Dag.foldDag Dag.sameRepresentative (evalDeps o))

-- | The node at this 'Ref': its help and notes.
renderedAt :: Ref -> Op -> Maybe (Text, [Text])
renderedAt r o = (\a -> (a.extension.help, a.extension.notes)) <$> Map.lookup r (nodesOf o)

runsAs :: [Text]
runsAs = ["runs as postgres via runuser"]

{- | Each admin node keeps the 'Ref' and @help@ it had (so no declaration is
torn down and re-made) and gains one note, the identity (so @serve@ sees a
changed representative, re-applies the idempotent command once under the
new argv, and restarts nothing else).
-}
nodeTests :: [TestTree]
nodeTests =
    [ testProperty "database" $ forAll genPort $ \port -> forAll genName $ \db ->
        renderedAt (mkRef "pg-db" (port, db)) (Postgres.database silent ignoreTrack ignoreTrack port (Postgres.Database db))
            === Just ("create db " <> db, runsAs)
    , testProperty "user" $ forAll genName $ \u ->
        renderedAt (mkRef "pg-user" u) (Postgres.user silent ignoreTrack ignoreTrack 5432 (Postgres.User u) (Postgres.Password "p"))
            === Just ("create user " <> u, runsAs)
    , testProperty "userPassFile" $ forAll genName $ \u ->
        renderedAt (mkRef "pg-user" u) (Postgres.userPassFile silent ignoreTrack ignoreTrack 5432 (PreExisting "/run/secrets/x.pass") (Postgres.User u))
            === Just ("set user password for " <> u <> " from file at /run/secrets/x.pass", runsAs)
    , testProperty "group" $ forAll genName $ \g ->
        renderedAt (mkRef "pg-group" g) (Postgres.group silent ignoreTrack ignoreTrack 5432 (Postgres.Group g))
            === Just ("creates group " <> g, runsAs)
    , testProperty "grant" $ forAll genAcl $ \acl ->
        let role = Postgres.roleName acl.access_role
         in renderedAt (mkRef "pg-grant" role) (Postgres.grant silent ignoreTrack 5432 ignoreTrack acl)
                === Just ("grant " <> role, runsAs)
    , testProperty "databaseOnwership" $ forAll genName $ \db -> forAll genName $ \u ->
        renderedAt
            (mkRef "pg-ownership" (db, u))
            (Postgres.databaseOnwership silent ignoreTrack ignoreTrack 5432 ignoreTrack (Postgres.Database db) ignoreTrack (Postgres.UserRole (Postgres.User u)))
            === Just ("grant " <> db <> " ownership to " <> u, runsAs)
    , testProperty "groupMember, and the group it stands on" $ forAll genName $ \g -> forAll genName $ \u ->
        let o = Postgres.groupMember silent ignoreTrack ignoreTrack 5432 (Postgres.Group g) ignoreTrack (Postgres.UserRole (Postgres.User u))
         in (renderedAt (mkRef "pg-member" (g, u)) o === Just ("add " <> u <> " to " <> g, runsAs))
                .&&. (renderedAt (mkRef "pg-group" g) o === Just ("creates group " <> g, runsAs))
    , testProperty "replicationUser" $ forAll genName $ \u ->
        renderedAt (mkRef "pg-replication-user" u) (Postgres.replicationUser silent ignoreTrack ignoreTrack 5432 (Postgres.User u) (Postgres.Password "p"))
            === Just ("create replication user " <> u, runsAs)
    , testProperty "alterSystemSet" $ forAll genPort $ \port -> forAll genName $ \param ->
        renderedAt (mkRef "pg-alter-system" (port, param)) (Postgres.alterSystemSet silent ignoreTrack port param "on")
            === Just ("ALTER SYSTEM SET " <> param <> " = on", runsAs)
    , testProperty "reloadConf" $ forAll genPort $ \port ->
        fmap snd (renderedAt (mkRef "pg-reload-conf" port) (Postgres.reloadConf silent ignoreTrack port)) === Just runsAs
    , testProperty "replicationSlot" $ forAll genName $ \s ->
        renderedAt (mkRef "pg-replication-slot" s) (Postgres.replicationSlot silent ignoreTrack 5432 s)
            === Just ("ensure replication slot " <> s, runsAs)
    , testProperty "the password is in no help or note" $ forAll (listOf1 (elements "abc'~")) $ \p ->
        let secret = Text.pack ("SECRET~" <> p)
            os =
                [ Postgres.user silent ignoreTrack ignoreTrack 5432 (Postgres.User "app") (Postgres.Password secret)
                , Postgres.replicationUser silent ignoreTrack ignoreTrack 5432 (Postgres.User "repl") (Postgres.Password secret)
                ]
            public = concat [a.extension.help : a.extension.notes | o <- os, a <- Map.elems (nodesOf o)]
         in counterexample (show public) (not (any ("SECRET~" `Text.isInfixOf`) public))
    ]

-------------------------------------------------------------------------------

adminScriptTests :: [TestTree]
adminScriptTests =
    [ testCase "the node keeps its ref and help; its copy is group postgres, 0640, under the copy's old ref" $ do
        let path = "migrations/001.sql"
            tgt = "/opt/salmon/postgres/migrations/admin" </> path
            o = Postgres.adminScript silent ignoreTrack 5432 ignoreTrack "appdb" (PreExisting path)
            ns = nodesOf o
        assertEqual "the script node" (Just ("runs pg script " <> Text.pack path, runsAs)) (renderedAt (mkRef "pg-admin-script" path) o)
        assertEqual
            "the copy: fileCopy's ref and help, the ownership in its notes"
            (Just ("copies " <> Text.pack path <> " " <> Text.pack tgt, ["replaced whole, created with its owner and mode", "group postgres", "mode 0o640"]))
            (renderedAt (mkRef "file-copy" (path, tgt)) o)
        case Map.lookup (mkRef "directory" ("/opt/salmon/postgres/migrations/admin" :: FilePath)) ns of
            Nothing -> assertBool "the admin directory is a node" False
            Just a -> assertEqual "the admin directory is a plain dir: no ownership notes" [] (filter (\n -> any (`Text.isPrefixOf` n) ["owner ", "group ", "mode "]) a.extension.notes)
        assertBool "nothing in the graph mentions chmod" (not (any (\a -> any ("chmod" `Text.isInfixOf`) (a.extension.help : a.extension.notes)) (Map.elems ns)))
    , testCase "the ownership: group postgres reads, nobody else, the owner left to the process" $
        assertEqual "" (FS.Ownership Nothing (Just "postgres") (Just 0o640)) Postgres.adminScriptOwnership
    ]

-- | 'Postgres.PsqlAdmin' has no 'Show' (it may hold a password): a
-- counterexample is shown by its bare argv, which never holds one.
showAdmin :: Postgres.PsqlAdmin -> String
showAdmin = show . bareArgv 5432
