{- | The Postgres admin nodes under an 'Invoker' (feature f5e260b9, step 4 of
@specs/multi-user-privilege-separation.md@): 'Postgres.psqlAdminRun' renders
the bare command and the nodes run it as @postgres@ through
'Postgres.postgresAdmin' (@runuser -u postgres --@), where every command used
to start with @sudo -u postgres@; 'Postgres.adminScript' copies its script
@0640@, group @postgres@, where it used to @chmod a+r@ it.

Layer 0 only: argv as rendered (against a copy of the @sudo@ renderer this
replaced), and each node's @ref@, @help@ and @notes@ (the @help@ is the one
the nodes had; the notes gain the identity for any identity but the
default one, since feature 3b1da0cf; the @ref@ carries the identity, the
default one included, since feature 063ed470). No process is
started here; the Layer 2 tests in "Test.PostgresInitSpec",
"Test.PostgresUserSpec", "Test.PostgresTemplateSpec" and others run the
nodes against a containerised PostgreSQL through a @runuser@ shim.
-}
module Test.PostgresAdminInvokerSpec (tests) where

import Control.Monad (forM_)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import System.FilePath ((</>))
import System.Process.ListLike (CmdSpec (..), CreateProcess (..))
import Test.QuickCheck (Gen, chooseInt, counterexample, elements, forAll, forAllShow, listOf, listOf1, oneof, sublistOf, (.&&.), (=/=), (===))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, testCase)
import Test.Tasty.QuickCheck (testProperty)

import Salmon.Builtin.Extension
import Salmon.Builtin.Nodes.Binary (Command (..))
import Salmon.Builtin.Nodes.Filesystem (File (..))
import qualified Salmon.Builtin.Nodes.Filesystem as FS
import qualified Salmon.Builtin.Nodes.Postgres as Postgres
import Salmon.Builtin.Nodes.RunAs (Invoker (..), Mechanism (..), RunAs (..), absoluteCwd, cleanEnv, commandAs, withCwdPolicy, withEnvPolicy)
import Salmon.Builtin.Nodes.User.Identity (Group (..), User (..))
import Salmon.Op.Actions (Act (..))
import qualified Salmon.Op.Dag as Dag
import Salmon.Op.Ref (Ref, mkRef)
import Salmon.Reporter (silent)
import qualified SreBox.PostgresTemplate as PGTemplate

tests :: TestTree
tests =
    testGroup
        "Salmon.Builtin.Nodes.Postgres admin nodes under an Invoker (Layer 0)"
        [ testGroup "argv" argvTests
        , testGroup "nodes" nodeTests
        , testGroup "adminScript" adminScriptTests
        , testGroup "another invoker (the As variants)" invokerTests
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

{- | The notes of an admin node through the default invoker: none. They
carried @runs as postgres via runuser@ from PR 376 until the owner's
decision of 2026-12-19 (feature 3b1da0cf): the default identity adds no
note on any Postgres node; another identity's does ('runsAsSudo').
-}
defaultNotes :: [Text]
defaultNotes = []

{- | Each admin node keeps the @help@ it had, with no note for the default
identity.
Its 'Ref' is @(key, runAs)@, the identity in the key for the default
invoker too (feature 063ed470: one rule for every identity; until then the
default kept the bare key; the last case checks no node is left there).
-}
nodeTests :: [TestTree]
nodeTests =
    [ testProperty "database" $ forAll genPort $ \port -> forAll genName $ \db ->
        renderedAt (mkRef "pg-db" ((port, db), viaRunuser)) (Postgres.database silent ignoreTrack ignoreTrack port (Postgres.Database db))
            === Just ("create db " <> db, defaultNotes)
    , testProperty "user" $ forAll genName $ \u ->
        renderedAt (mkRef "pg-user" (u, viaRunuser)) (Postgres.user silent ignoreTrack ignoreTrack 5432 (Postgres.User u) (Postgres.Password "p"))
            === Just ("create user " <> u, defaultNotes)
    , testProperty "userPassFile" $ forAll genName $ \u ->
        renderedAt (mkRef "pg-user" (u, viaRunuser)) (Postgres.userPassFile silent ignoreTrack ignoreTrack 5432 (PreExisting "/run/secrets/x.pass") (Postgres.User u))
            === Just ("set user password for " <> u <> " from file at /run/secrets/x.pass", defaultNotes)
    , testProperty "group" $ forAll genName $ \g ->
        renderedAt (mkRef "pg-group" (g, viaRunuser)) (Postgres.group silent ignoreTrack ignoreTrack 5432 (Postgres.Group g))
            === Just ("creates group " <> g, defaultNotes)
    , testProperty "grant" $ forAll genAcl $ \acl ->
        let role = Postgres.roleName acl.access_role
         in renderedAt (mkRef "pg-grant" (role, viaRunuser)) (Postgres.grant silent ignoreTrack 5432 ignoreTrack acl)
                === Just ("grant " <> role, defaultNotes)
    , testProperty "databaseOnwership" $ forAll genName $ \db -> forAll genName $ \u ->
        renderedAt
            (mkRef "pg-ownership" ((db, u), viaRunuser))
            (Postgres.databaseOnwership silent ignoreTrack ignoreTrack 5432 ignoreTrack (Postgres.Database db) ignoreTrack (Postgres.UserRole (Postgres.User u)))
            === Just ("grant " <> db <> " ownership to " <> u, defaultNotes)
    , testProperty "groupMember, and the group it stands on" $ forAll genName $ \g -> forAll genName $ \u ->
        let o = Postgres.groupMember silent ignoreTrack ignoreTrack 5432 (Postgres.Group g) ignoreTrack (Postgres.UserRole (Postgres.User u))
         in (renderedAt (mkRef "pg-member" ((g, u), viaRunuser)) o === Just ("add " <> u <> " to " <> g, defaultNotes))
                .&&. (renderedAt (mkRef "pg-group" (g, viaRunuser)) o === Just ("creates group " <> g, defaultNotes))
    , testProperty "replicationUser" $ forAll genName $ \u ->
        renderedAt (mkRef "pg-replication-user" (u, viaRunuser)) (Postgres.replicationUser silent ignoreTrack ignoreTrack 5432 (Postgres.User u) (Postgres.Password "p"))
            === Just ("create replication user " <> u, defaultNotes)
    , testProperty "alterSystemSet" $ forAll genPort $ \port -> forAll genName $ \param ->
        renderedAt (mkRef "pg-alter-system" ((port, param), viaRunuser)) (Postgres.alterSystemSet silent ignoreTrack port param "on")
            === Just ("ALTER SYSTEM SET " <> param <> " = on", defaultNotes)
    , testProperty "reloadConf" $ forAll genPort $ \port ->
        fmap snd (renderedAt (mkRef "pg-reload-conf" (port, viaRunuser)) (Postgres.reloadConf silent ignoreTrack port)) === Just defaultNotes
    , testProperty "replicationSlot" $ forAll genName $ \s ->
        renderedAt (mkRef "pg-replication-slot" (s, viaRunuser)) (Postgres.replicationSlot silent ignoreTrack 5432 s)
            === Just ("ensure replication slot " <> s, defaultNotes)
    , testCase "no admin node through the default invoker is at its old bare Ref" $ do
        let acl = Postgres.AccessRight (Postgres.Database "app") (Postgres.UserRole (Postgres.User "u")) [Postgres.CONNECT]
            all12 =
                op
                    "all"
                    ( deps
                        [ Postgres.database silent ignoreTrack ignoreTrack 5432 (Postgres.Database "app")
                        , Postgres.user silent ignoreTrack ignoreTrack 5432 (Postgres.User "u") (Postgres.Password "p")
                        , Postgres.userPassFile silent ignoreTrack ignoreTrack 5432 (PreExisting "/run/secrets/x.pass") (Postgres.User "v")
                        , Postgres.grant silent ignoreTrack 5432 ignoreTrack acl
                        , Postgres.databaseOnwership silent ignoreTrack ignoreTrack 5432 ignoreTrack (Postgres.Database "app") ignoreTrack (Postgres.UserRole (Postgres.User "u"))
                        , Postgres.groupMember silent ignoreTrack ignoreTrack 5432 (Postgres.Group "g") ignoreTrack (Postgres.UserRole (Postgres.User "u"))
                        , Postgres.adminScript silent ignoreTrack 5432 ignoreTrack "app" (PreExisting "migrations/001.sql")
                        , Postgres.replicationUser silent ignoreTrack ignoreTrack 5432 (Postgres.User "repl") (Postgres.Password "p")
                        , Postgres.alterSystemSet silent ignoreTrack 5432 "wal_level" "replica"
                        , Postgres.reloadConf silent ignoreTrack 5432
                        , Postgres.replicationSlot silent ignoreTrack 5432 "s"
                        ]
                    )
                    id
            ns = nodesOf all12
            old =
                [ mkRef "pg-db" (5432 :: Int, "app" :: Text)
                , mkRef "pg-user" ("u" :: Text)
                , mkRef "pg-user" ("v" :: Text)
                , mkRef "pg-group" ("g" :: Text)
                , mkRef "pg-grant" ("u" :: Text)
                , mkRef "pg-ownership" ("app" :: Text, "u" :: Text)
                , mkRef "pg-member" ("g" :: Text, "u" :: Text)
                , mkRef "pg-admin-script" ("migrations/001.sql" :: FilePath)
                , mkRef "pg-replication-user" ("repl" :: Text)
                , mkRef "pg-alter-system" (5432 :: Int, "wal_level" :: Text)
                , mkRef "pg-reload-conf" (5432 :: Int)
                , mkRef "pg-replication-slot" ("s" :: Text)
                ]
            new =
                [ mkRef "pg-db" ((5432 :: Int, "app" :: Text), viaRunuser)
                , mkRef "pg-user" ("u" :: Text, viaRunuser)
                , mkRef "pg-user" ("v" :: Text, viaRunuser)
                , mkRef "pg-group" ("g" :: Text, viaRunuser)
                , mkRef "pg-grant" ("u" :: Text, viaRunuser)
                , mkRef "pg-ownership" (("app" :: Text, "u" :: Text), viaRunuser)
                , mkRef "pg-member" (("g" :: Text, "u" :: Text), viaRunuser)
                , mkRef "pg-admin-script" ("migrations/001.sql" :: FilePath, viaRunuser)
                , mkRef "pg-replication-user" ("repl" :: Text, viaRunuser)
                , mkRef "pg-alter-system" ((5432 :: Int, "wal_level" :: Text), viaRunuser)
                , mkRef "pg-reload-conf" (5432 :: Int, viaRunuser)
                , mkRef "pg-replication-slot" ("s" :: Text, viaRunuser)
                ]
        forM_ old $ \r -> assertBool ("a node at the old " <> show r) (not (Map.member r ns))
        forM_ new $ \r -> assertBool ("no node at " <> show r) (Map.member r ns)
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
        assertEqual "the script node" (Just ("runs pg script " <> Text.pack path, defaultNotes)) (renderedAt (mkRef "pg-admin-script" (path, viaRunuser)) o)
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
    , -- feature 7d6a4d9b: a relative path renders exactly as before.
      testCase "a relative path is copied under the admin directory, as before" $ do
        assertEqual "" "/opt/salmon/postgres/migrations/admin/migrations/001.sql" (Postgres.adminScriptCopyPath "migrations/001.sql")
        assertEqual "" "/opt/salmon/postgres/migrations/admin/001.sql" (Postgres.adminScriptCopyPath "001.sql")
        assertEqual "" "/opt/salmon/postgres/migrations/admin/./m/../001.sql" (Postgres.adminScriptCopyPath "./m/../001.sql")
    , testCase "an absolute path is copied into a directory of its own, never onto itself" $ do
        assertEqual "pinned" "/opt/salmon/postgres/migrations/admin/absolute/jr5vC5YRO2sk/001.sql" (Postgres.adminScriptCopyPath "/srv/migrations/001.sql")
        assertEqual "same name, another directory" "/opt/salmon/postgres/migrations/admin/absolute/19U1-k49KZhg/001.sql" (Postgres.adminScriptCopyPath "/srv/other/001.sql")
    , testCase "an absolute script's node keeps its ref and help; its copy moves off the source" $ do
        let path = "/srv/migrations/001.sql"
            tgt = "/opt/salmon/postgres/migrations/admin/absolute/jr5vC5YRO2sk/001.sql"
            o = Postgres.adminScript silent ignoreTrack 5432 ignoreTrack "appdb" (PreExisting path)
            ns = nodesOf o
        assertEqual "the script node" (Just ("runs pg script " <> Text.pack path, defaultNotes)) (renderedAt (mkRef "pg-admin-script" (path, viaRunuser)) o)
        assertEqual
            "the copy"
            (Just ("copies " <> Text.pack path <> " " <> Text.pack tgt, ["replaced whole, created with its owner and mode", "group postgres", "mode 0o640"]))
            (renderedAt (mkRef "file-copy" (path, tgt)) o)
        assertBool "no copy onto the source" (not (Map.member (mkRef "file-copy" (path, path)) ns))
        assertBool "its own directory is a node" (Map.member (mkRef "directory" ("/opt/salmon/postgres/migrations/admin/absolute/jr5vC5YRO2sk" :: FilePath)) ns)
        assertBool "the admin directory is still a node" (Map.member (mkRef "directory" ("/opt/salmon/postgres/migrations/admin" :: FilePath)) ns)
    ]

-------------------------------------------------------------------------------

viaSudo :: RunAs
viaSudo = RunAsUser ViaSudo (User "postgres")

-- | The default identity, @postgres@ via @runuser@, as every default 'Ref' carries it.
cloneOf :: Postgres.Port -> Postgres.Retention -> Text -> Text -> Maybe Text -> Op
cloneOf port ret n t owner = Postgres.cloneDatabase silent ignoreTrack port ignoreTrack ret (Postgres.Clone n t owner)

templateOf :: Postgres.Port -> Text -> Text -> Op
templateOf port n fp =
    PGTemplate.template silent ignoreTrack ignoreTrack Postgres.localServer{Postgres.serverPort = port} (PGTemplate.Template n fp) (op "build" nodeps id)

viaRunuser :: RunAs
viaRunuser = Postgres.postgresAdminRunAs

sudoInvoker :: Invoker "psql"
sudoInvoker = Postgres.postgresAdminVia ViaSudo ignoreTrack

runsAsSudo :: [Text]
runsAsSudo = ["runs as postgres via sudo"]

{- | The owner's answer on PR 376: the admin nodes take an 'Invoker' (their
@As@ variants), so a salmon that is not root can run them through @sudo@.
Every identity, the default included, is in the 'Ref' (feature 063ed470).
-}
invokerTests :: [TestTree]
invokerTests =
    [ testCase "postgresAdminVia ViaRunuser is the default invoker" $
        assertEqual "" Postgres.postgresAdminRunAs (Postgres.postgresAdminVia ViaRunuser ignoreTrack).invoker_runAs
    , testProperty "every identity carries the key, the default one included" $ forAll genName $ \k ->
        (Postgres.postgresAdminRef (Postgres.postgresAdmin ignoreTrack) "pg-user" k === mkRef "pg-user" (k, viaRunuser))
            .&&. (Postgres.postgresAdminRef (Postgres.postgresAdmin ignoreTrack) "pg-user" k =/= mkRef "pg-user" k)
            .&&. (Postgres.postgresAdminRef sudoInvoker "pg-user" k === mkRef "pg-user" (k, viaSudo))
            .&&. (Postgres.postgresAdminRef (Invoker ignoreTrack RunAsSelf ignoreTrack) "pg-user" k === mkRef "pg-user" (k, RunAsSelf))
    , testProperty "every command through sudo is sudo -n -u postgres -- and the bare command" $
        forAll genPort $ \port -> forAllShow genAdmin showAdmin $ \c ->
            argvOf (prepare (commandAs viaSudo (Postgres.psqlAdminRun port)) c)
                === ["sudo", "-n", "-u", "postgres", "--"] <> bareArgv port c
    , testProperty "database, user, userPassFile, replicationUser through sudo: their own Ref, the sudo note" $ forAll genName $ \n ->
        (renderedAt (mkRef "pg-db" ((5432 :: Int, n), viaSudo)) (Postgres.databaseAs silent ignoreTrack sudoInvoker 5432 (Postgres.Database n)) === Just ("create db " <> n, runsAsSudo))
            .&&. (renderedAt (mkRef "pg-user" (n, viaSudo)) (Postgres.userAs silent ignoreTrack sudoInvoker 5432 (Postgres.User n) (Postgres.Password "p")) === Just ("create user " <> n, runsAsSudo))
            .&&. ( renderedAt (mkRef "pg-user" (n, viaSudo)) (Postgres.userPassFileAs silent ignoreTrack sudoInvoker 5432 (PreExisting "/run/secrets/x.pass") (Postgres.User n))
                    === Just ("set user password for " <> n <> " from file at /run/secrets/x.pass", runsAsSudo)
                 )
            .&&. (renderedAt (mkRef "pg-replication-user" (n, viaSudo)) (Postgres.replicationUserAs silent ignoreTrack sudoInvoker 5432 (Postgres.User n) (Postgres.Password "p")) === Just ("create replication user " <> n, runsAsSudo))
    , testProperty "userPassFileAs under an environment policy: same Ref, the policy's note after the identity's, as userAs" $ forAll genName $ \n ->
        let pol = cleanEnv ["PATH"]
            inv = withEnvPolicy pol sudoInvoker
            envNote = "environment: clean, keeping PATH; HOME, USER, LOGNAME of the target"
         in (renderedAt (mkRef "pg-user" (n, viaSudo)) (Postgres.userPassFileAs silent ignoreTrack inv 5432 (PreExisting "/run/secrets/x.pass") (Postgres.User n))
                === Just ("set user password for " <> n <> " from file at /run/secrets/x.pass", runsAsSudo <> [envNote]))
                .&&. (fmap snd (renderedAt (mkRef "pg-user" (n, viaSudo)) (Postgres.userAs silent ignoreTrack inv 5432 (Postgres.User n) (Postgres.Password "p"))) === Just (runsAsSudo <> [envNote]))
    , testProperty "userPassFileAs under a working-directory policy: same Ref, its note last, as userAs" $ forAll genName $ \n ->
        let inv = withCwdPolicy (absoluteCwd "/srv/pg") (withEnvPolicy (cleanEnv ["PATH"]) sudoInvoker)
            envNote = "environment: clean, keeping PATH; HOME, USER, LOGNAME of the target"
            notes = runsAsSudo <> [envNote, "working directory: /srv/pg"]
         in (renderedAt (mkRef "pg-user" (n, viaSudo)) (Postgres.userPassFileAs silent ignoreTrack inv 5432 (PreExisting "/run/secrets/x.pass") (Postgres.User n))
                === Just ("set user password for " <> n <> " from file at /run/secrets/x.pass", notes))
                .&&. (fmap snd (renderedAt (mkRef "pg-user" (n, viaSudo)) (Postgres.userAs silent ignoreTrack inv 5432 (Postgres.User n) (Postgres.Password "p"))) === Just notes)
    , testProperty "group, grant, ownership, membership through sudo" $ forAll genName $ \g -> forAll genName $ \u ->
        let member = Postgres.groupMemberAs silent ignoreTrack sudoInvoker 5432 (Postgres.Group g) ignoreTrack (Postgres.UserRole (Postgres.User u))
            acl = Postgres.AccessRight (Postgres.Database g) (Postgres.UserRole (Postgres.User u)) [Postgres.CONNECT]
         in (renderedAt (mkRef "pg-member" ((g, u), viaSudo)) member === Just ("add " <> u <> " to " <> g, runsAsSudo))
                .&&. (renderedAt (mkRef "pg-group" (g, viaSudo)) member === Just ("creates group " <> g, runsAsSudo))
                .&&. (renderedAt (mkRef "pg-grant" (u, viaSudo)) (Postgres.grantAs silent sudoInvoker 5432 ignoreTrack acl) === Just ("grant " <> u, runsAsSudo))
                .&&. ( renderedAt
                        (mkRef "pg-ownership" ((g, u), viaSudo))
                        (Postgres.databaseOnwershipAs silent ignoreTrack sudoInvoker 5432 ignoreTrack (Postgres.Database g) ignoreTrack (Postgres.UserRole (Postgres.User u)))
                        === Just ("grant " <> g <> " ownership to " <> u, runsAsSudo)
                     )
    , testProperty "alterSystemSet, reloadConf, replicationSlot through sudo" $ forAll genPort $ \port -> forAll genName $ \n ->
        (renderedAt (mkRef "pg-alter-system" ((port, n), viaSudo)) (Postgres.alterSystemSetAs silent sudoInvoker port n "on") === Just ("ALTER SYSTEM SET " <> n <> " = on", runsAsSudo))
            .&&. (fmap snd (renderedAt (mkRef "pg-reload-conf" (port, viaSudo)) (Postgres.reloadConfAs silent sudoInvoker port)) === Just runsAsSudo)
            .&&. (renderedAt (mkRef "pg-replication-slot" (n, viaSudo)) (Postgres.replicationSlotAs silent sudoInvoker port n) === Just ("ensure replication slot " <> n, runsAsSudo))
    , testProperty "the As variant with the default invoker is the plain node" $ forAll genName $ \n ->
        let viaDefault = Postgres.postgresAdmin ignoreTrack
         in (renderedAt (mkRef "pg-user" (n, viaRunuser)) (Postgres.userAs silent ignoreTrack viaDefault 5432 (Postgres.User n) (Postgres.Password "p")) === Just ("create user " <> n, defaultNotes))
                .&&. (renderedAt (mkRef "pg-db" ((5432 :: Int, n), viaRunuser)) (Postgres.databaseAs silent ignoreTrack viaDefault 5432 (Postgres.Database n)) === Just ("create db " <> n, defaultNotes))
    , testProperty "a clone and a template are at the default invoker's pg-db site, never the bare one" $
        forAll genPort $ \port -> forAll genName $ \n -> forAll (elements [Postgres.Retain, Postgres.Discard]) $ \ret ->
            let site = mkRef "pg-db" ((port, n), viaRunuser)
                bare = mkRef "pg-db" (port, n)
                refs = Map.keys (nodesOf (op "both" (deps [cloneOf port ret n "t" Nothing, templateOf port n "fp"]) id))
             in counterexample (show refs) ((site `elem` refs) .&&. (bare `notElem` refs))
    , testProperty "a clone's or template's Ref depends on the port and the name only" $
        -- what keeps the re-key safe under serve: a directive can change the
        -- retention, the template, the owner or the inputs, never the Ref, so
        -- within one process a clone or template is never retired (its down
        -- run) for a Ref change; see resources/module-notes.md
        forAll genPort $ \port -> forAll genName $ \n -> forAll genName $ \t1 -> forAll genName $ \t2 -> forAll genName $ \fp ->
            let refOf o = Map.keys (Map.filter (\a -> a.shorthand `elem` ["pg-clone", "pg-template"]) (nodesOf o))
                expected = [Postgres.cloneSiteRef ignoreTrack port n]
             in (refOf (cloneOf port Postgres.Retain n t1 Nothing) === expected)
                    .&&. (refOf (cloneOf port Postgres.Discard n t2 (Just "owner")) === expected)
                    .&&. (refOf (templateOf port n fp) === expected)
                    .&&. (expected === [Postgres.postgresAdminRef (Postgres.postgresAdmin ignoreTrack) "pg-db" (port, n)])
    , testCase "a database, a clone and a template of one name are one site again: Conflicting" $ do
        let conflictsOf o = fmap (\c -> c.conflictRef) (Dag.dagConflicts (Dag.foldDag Dag.sameRepresentative (evalDeps o)))
            site = mkRef "pg-db" ((5432 :: Int, "app" :: Text), viaRunuser)
            db = Postgres.database silent ignoreTrack ignoreTrack 5432 (Postgres.Database "app")
        assertEqual "database and clone" [site] (conflictsOf (op "dc" (deps [db, cloneOf 5432 Postgres.Discard "app" "tpl" Nothing]) id))
        assertEqual "database and template" [site] (conflictsOf (op "dt" (deps [db, templateOf 5432 "app" "fp"]) id))
        assertEqual "clone and template" [site] (conflictsOf (op "ct" (deps [cloneOf 5432 Postgres.Retain "app" "tpl" Nothing, templateOf 5432 "app" "fp"]) id))
        -- through another identity a database is another site, as before
        assertEqual "sudo database and clone" [] (conflictsOf (op "sc" (deps [Postgres.databaseAs silent ignoreTrack sudoInvoker 5432 (Postgres.Database "app"), cloneOf 5432 Postgres.Discard "app" "tpl" Nothing]) id))
    , testCase "one database declared by runuser and by sudo is two nodes" $ do
        let o = op "both" (deps [Postgres.database silent ignoreTrack ignoreTrack 5432 (Postgres.Database "app"), Postgres.databaseAs silent ignoreTrack sudoInvoker 5432 (Postgres.Database "app")]) id
            ns = nodesOf o
        assertBool "the runuser one" (Map.member (mkRef "pg-db" ((5432 :: Int, "app" :: Text), viaRunuser)) ns)
        assertBool "the sudo one" (Map.member (mkRef "pg-db" ((5432 :: Int, "app" :: Text), viaSudo)) ns)
    , testCase "adminScript through sudo: its own Ref; the copy is the same file, group postgres, 0640" $ do
        let path = "migrations/001.sql"
            tgt = "/opt/salmon/postgres/migrations/admin" </> path
            o = Postgres.adminScriptAs silent sudoInvoker 5432 ignoreTrack "appdb" (PreExisting path)
        assertEqual "the script node" (Just ("runs pg script " <> Text.pack path, runsAsSudo)) (renderedAt (mkRef "pg-admin-script" (path, viaSudo)) o)
        assertEqual
            "the copy"
            (Just ("copies " <> Text.pack path <> " " <> Text.pack tgt, ["replaced whole, created with its owner and mode", "group postgres", "mode 0o640"]))
            (renderedAt (mkRef "file-copy" (path, tgt)) o)
    , testCase "the copy's group is the identity's: the account, the setpriv group, none for self" $ do
        assertEqual "sudo" (FS.Ownership Nothing (Just "pgadmin") (Just 0o640)) (Postgres.adminScriptOwnershipFor (RunAsUser ViaSudo (User "pgadmin")))
        assertEqual "setpriv" (FS.Ownership Nothing (Just "pgops") (Just 0o640)) (Postgres.adminScriptOwnershipFor (RunAsUser (ViaSetpriv (Group "pgops")) (User "postgres")))
        assertEqual "self" (FS.Ownership Nothing Nothing (Just 0o640)) (Postgres.adminScriptOwnershipFor RunAsSelf)
    ]

-- | 'Postgres.PsqlAdmin' has no 'Show' (it may hold a password): a
-- counterexample is shown by its bare argv, which never holds one.
showAdmin :: Postgres.PsqlAdmin -> String
showAdmin = show . bareArgv 5432
