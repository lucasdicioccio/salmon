{- | The Postgres queries and batches under an 'Invoker' (feature 3b1da0cf):
'Postgres.psqlQueryRun', 'Postgres.psqlBatchRun' and 'Postgres.psqlBatchIn'
render the bare @psql@ command, and the checks, the batch nodes and
'Postgres.psqlBatchOrThrowAs' run it as @postgres@ through an invoker (by
default 'Postgres.postgresAdmin', @runuser -u postgres --@), where each
used to start with @sudo -u postgres@.

Layer 0: argv as rendered (against a copy of the @sudo@ renderers this
replaced), and every converted node's @ref@, @help@ and @notes@: under the
default invoker the @help@ and @notes@ are what the node had before, and the
'Ref' carries the identity (owner's decisions of 2026-12-19: no runs-as note
for the default identity on any Postgres node; identity in every 'Ref', which
re-keyed @pg-extension@, @pg-preload-library@, @pg-role-replication@,
@pg-publication@ and @pgbouncer-auth-query-function@); under another one the
notes gain the identity too. Layer 1: the process path
('Binary.untrackedInvokerOutput') on real @sh@ children through 'asSelf', and
the real @runuser@ refusing a non-root caller, which a query, a batch and a
node's check all throw as 'WrapperFailed' (skipped as root or without it). The Layer 2 tests in "Test.PostgresUserSpec", "Test.PostgresTemplateSpec",
"Test.PgTextSearchSpec" and others run the nodes against a containerised
PostgreSQL through a @runuser@ shim.
-}
module Test.PostgresQueryInvokerSpec (tests) where

import Control.Exception (try)
import qualified Data.ByteString as ByteString
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import System.Directory (findExecutable)
import System.Exit (ExitCode (..))
import System.Posix.User (getEffectiveUserID)
import System.Process.ListLike (CmdSpec (..), CreateProcess (..), proc)
import Test.QuickCheck (Gen, chooseInt, counterexample, elements, forAll, listOf, listOf1, (.&&.), (===))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)
import Test.Tasty.QuickCheck (testProperty)

import Salmon.Builtin.Extension
import Salmon.Builtin.Nodes.Binary (Binary, Command (..), WrapperFailed (..), WrapperFailure (..), asSelf, untrackedInvokerOutput)
import Salmon.Builtin.Nodes.PgBouncer (AuthQuery (..))
import qualified Salmon.Builtin.Nodes.PgBouncer.AuthQuery as AuthQuery
import qualified Salmon.Builtin.Nodes.Postgres as Postgres
import qualified Salmon.Builtin.Nodes.Postgres.Logical as Logical
import Salmon.Builtin.Nodes.RunAs (Invoker (..), Mechanism (..), RunAs (..), commandAs)
import Salmon.Builtin.Nodes.User.Identity (User (..))
import Salmon.Op.Actions (Act (..))
import qualified Salmon.Op.Dag as Dag
import Salmon.Op.OpGraph (inject)
import Salmon.Op.Ref (Ref, mkRef)
import Salmon.Reporter (silent)
import qualified SreBox.PostgresTemplate as PGTemplate

tests :: TestTree
tests =
    testGroup
        "Salmon.Builtin.Nodes.Postgres queries and batches under an Invoker"
        [ testGroup "argv (Layer 0)" argvTests
        , testGroup "existing declarations render as before (Layer 0)" defaultTests
        , testGroup "another invoker, the As variants (Layer 0)" otherTests
        , testGroup "the process path (Layer 1)" processTests
        ]

-------------------------------------------------------------------------------

argvOf :: CreateProcess -> [String]
argvOf p = case cmdspec p of
    RawCommand exe args -> exe : args
    ShellCommand line -> [line]

genPort :: Gen Postgres.Port
genPort = chooseInt (1, 65535)

genName :: Gen Text
genName = Text.pack <$> listOf1 (elements "abcxyz_09")

genSql :: Gen Text
genSql = Text.pack <$> listOf (elements "SELECT 1|'\"; \\$")

-- | @psqlBatchIn_Sudo@ as it was before this feature.
legacyBatchArgv :: Postgres.Port -> Postgres.DatabaseName -> [String]
legacyBatchArgv port db = ["sudo", "-u", "postgres", "psql", "-p", show port, "-X", "-q", "-v", "ON_ERROR_STOP=1", "-d", Text.unpack db]

-- | @psqlQueryIn_Sudo@'s command as it was before this feature.
legacyQueryArgv :: Postgres.Port -> Postgres.DatabaseName -> Text -> [String]
legacyQueryArgv port db sql = ["sudo", "-u", "postgres", "psql", "-p", show port, "-X", "-tA", "-F", "|", "-d", Text.unpack db, "-c", Text.unpack sql]

viaRunuser :: RunAs
viaRunuser = Postgres.postgresAdminRunAs

viaSudo :: RunAs
viaSudo = RunAsUser ViaSudo (User "postgres")

argvTests :: [TestTree]
argvTests =
    [ testProperty "a batch is the old one with runuser -u postgres -- where sudo -u postgres was" $
        forAll genPort $ \port -> forAll genName $ \db ->
            let old = legacyBatchArgv port db
                new = argvOf (prepare (commandAs viaRunuser (Postgres.psqlBatchIn port db)) Postgres.PsqlBatch)
             in counterexample (show (old, new)) (new === ["runuser", "-u", "postgres", "--"] <> drop 3 old)
    , testProperty "psqlBatchRun is psqlBatchIn of the postgres database, bare" $
        forAll genPort $ \port ->
            argvOf (prepare (Postgres.psqlBatchRun port) Postgres.PsqlBatch) === drop 3 (legacyBatchArgv port "postgres")
    , testProperty "a query is the old one with runuser -u postgres -- where sudo -u postgres was; the SQL is one argument" $
        forAll genPort $ \port -> forAll genName $ \db -> forAll genSql $ \sql ->
            let old = legacyQueryArgv port db sql
                new = argvOf (prepare (commandAs viaRunuser (Postgres.psqlQueryRun port db)) sql)
             in counterexample (show (old, new)) (new === ["runuser", "-u", "postgres", "--"] <> drop 3 old)
    , testProperty "through sudo, the wrapper is sudo -n -u postgres --" $
        forAll genPort $ \port -> forAll genName $ \db ->
            argvOf (prepare (commandAs viaSudo (Postgres.psqlBatchIn port db)) Postgres.PsqlBatch)
                === ["sudo", "-n", "-u", "postgres", "--"] <> drop 3 (legacyBatchArgv port db)
    , testCase "the batch, pinned" $
        assertEqual
            ""
            ["runuser", "-u", "postgres", "--", "psql", "-p", "5433", "-X", "-q", "-v", "ON_ERROR_STOP=1", "-d", "postgres"]
            (argvOf (prepare (commandAs viaRunuser (Postgres.psqlBatchRun 5433)) Postgres.PsqlBatch))
    , testCase "the default query invoker is postgres by runuser" $
        assertEqual "" viaRunuser (Postgres.postgresQueries).invoker_runAs
    ]

-------------------------------------------------------------------------------

nodesOf :: Op -> Map.Map Ref (Act Extension)
nodesOf o = Dag.dagNodes (Dag.foldDag Dag.sameRepresentative (evalDeps o))

-- | The node at this 'Ref': its help and notes.
renderedAt :: Ref -> Op -> Maybe (Text, [Text])
renderedAt r o = (\a -> (a.extension.help, a.extension.notes)) <$> Map.lookup r (nodesOf o)

-- | No node of the graph says how it runs.
noRunsAsNote :: Op -> Bool
noRunsAsNote o = not (any (any ("runs as " `Text.isPrefixOf`) . (.extension.notes)) (Map.elems (nodesOf o)))

ext :: Text -> Postgres.PgExtension
ext db = Postgres.PgExtension "vector" db (Just 130000) True

extNotes :: [Text]
extNotes = ["upgrades the extension when the package is newer", "needs server_version_num >= 130000"]

aq :: AuthQuery
aq = AuthQuery{auth_query_user = "pgb_lookup", auth_query_password_file = "/run/secrets/pgb", auth_query_dbname = Nothing, auth_query_schema = "pgbouncer", auth_query_function = "lookup"}

aqNotes :: [Text]
aqNotes = ["port 5432", "executable by pgb_lookup alone", "gives SCRAM verifiers of non-superuser login roles only"]

pub :: Logical.Publication
pub = Logical.Publication "pub" "appdb" [Logical.publicTable "b", Logical.publicTable "a"]

pubNotes :: [Text]
pubNotes = ["port 5432", "tables: public.a, public.b"]

tpl :: PGTemplate.Template
tpl = PGTemplate.Template "tpl" "fp1"

-- | The nodes as declared through the plain names, each with its old help and notes, at a 'Ref' carrying the default identity.
defaultTests :: [TestTree]
defaultTests =
    [ testProperty "cloneDatabase (both retentions)" $ forAll genPort $ \port -> forAll genName $ \n ->
        let at = mkRef "pg-db" ((port, n), viaRunuser)
            c = Postgres.Clone n "tpl" Nothing
         in (renderedAt at (Postgres.disposableClone silent ignoreTrack port ignoreTrack c) === Just ("clone " <> n <> " from template tpl", Postgres.cloneNotes Postgres.Discard))
                .&&. (renderedAt at (Postgres.retainedClone silent ignoreTrack port ignoreTrack c) === Just ("clone " <> n <> " from template tpl", Postgres.cloneNotes Postgres.Retain))
                .&&. (Postgres.cloneSiteRef ignoreTrack port n === at)
    , testProperty "extension" $ forAll genPort $ \port -> forAll genName $ \db ->
        renderedAt (mkRef "pg-extension" ((port, db, "vector" :: Text), viaRunuser)) (Postgres.extension silent ignoreTrack port ignoreTrack (ext db))
            === Just ("extension vector in " <> db, extNotes)
    , testProperty "preloadLibrary" $ forAll genPort $ \port -> forAll genName $ \lib ->
        renderedAt (mkRef "pg-preload-library" ((port, lib), viaRunuser)) (Postgres.preloadLibrary ignoreTrack port lib)
            === Just
                ( "preload " <> lib <> " in the cluster on port " <> Text.pack (show port)
                , ["takes effect at the next restart of the cluster", "keeps the other entries of shared_preload_libraries"]
                )
    , testProperty "logicalWalLevel" $ forAll genPort $ \port ->
        renderedAt (mkRef "pg-alter-system" ((port, "wal_level" :: Text), viaRunuser)) (Logical.logicalWalLevel silent ignoreTrack port)
            === Just ("ALTER SYSTEM SET wal_level = logical", ["port " <> Text.pack (show port), "takes effect at the next restart of the cluster", "down leaves wal_level as it is"])
    , testProperty "replicationRole" $ forAll genPort $ \port -> forAll genName $ \n ->
        renderedAt (mkRef "pg-role-replication" ((port, n), viaRunuser)) (Logical.replicationRole silent ignoreTrack port n)
            === Just ("give role " <> n <> " the REPLICATION attribute", ["port " <> Text.pack (show port)])
    , testCase "publication" $
        assertEqual "" (Just ("publication pub in appdb", pubNotes)) (renderedAt (mkRef "pg-publication" ((5432 :: Int, "appdb" :: Text, "pub" :: Text), viaRunuser)) (Logical.publication silent ignoreTrack 5432 pub))
    , testProperty "logicalSlot" $ forAll genName $ \slot ->
        renderedAt (mkRef "pg-replication-slot" (slot, viaRunuser)) (Logical.logicalSlot silent ignoreTrack 5432 "appdb" slot)
            === Just ("logical replication slot " <> slot <> " in appdb", ["port 5432", "plugin pgoutput", "down leaves the slot: an unread slot keeps WAL"])
    , testCase "pgbouncer's lookupFunction" $
        assertEqual
            ""
            (Just ("pgbouncer auth_query function pgbouncer.lookup in appdb", aqNotes))
            (renderedAt (mkRef "pgbouncer-auth-query-function" ((5432 :: Int, "appdb" :: Text, "pgbouncer" :: Text, "lookup" :: Text), viaRunuser)) (AuthQuery.lookupFunction silent ignoreTrack 5432 ignoreTrack ignoreTrack "appdb" aq))
    , testCase "template" $
        assertEqual
            ""
            (Just ("builds template database tpl", PGTemplate.templateNotes tpl))
            (renderedAt (mkRef "pg-db" ((5432 :: Int, "tpl" :: Text), viaRunuser)) (templateOf ignoreTrack))
    , testCase "no converted node carries a runs-as note under the default invoker" $
        assertBool "" $
            all
                noRunsAsNote
                [ Postgres.disposableClone silent ignoreTrack 5432 ignoreTrack (Postgres.Clone "c" "tpl" Nothing)
                , Postgres.extension silent ignoreTrack 5432 ignoreTrack (ext "appdb")
                , Postgres.preloadLibrary ignoreTrack 5432 "lib"
                , Logical.logicalWalLevel silent ignoreTrack 5432
                , Logical.replicationRole silent ignoreTrack 5432 "r"
                , Logical.publication silent ignoreTrack 5432 pub
                , Logical.logicalSlot silent ignoreTrack 5432 "appdb" "s"
                , AuthQuery.lookupFunction silent ignoreTrack 5432 ignoreTrack ignoreTrack "appdb" aq
                , templateOf ignoreTrack
                ]
    , testCase "the plain names are the As variants with postgresAdmin" $ do
        let same a b = assertEqual "" (Map.map (\x -> (x.extension.help, x.extension.notes)) (nodesOf a)) (Map.map (\x -> (x.extension.help, x.extension.notes)) (nodesOf b))
        same (Postgres.extension silent ignoreTrack 5432 ignoreTrack (ext "d")) (Postgres.extensionAs silent dflt 5432 ignoreTrack (ext "d"))
        same (Postgres.preloadLibrary ignoreTrack 5432 "l") (Postgres.preloadLibraryAs dflt 5432 "l")
        same (Logical.logicalWalLevel silent ignoreTrack 5432) (Logical.logicalWalLevelAs silent dflt 5432)
        same (Logical.replicationRole silent ignoreTrack 5432 "r") (Logical.replicationRoleAs silent dflt 5432 "r")
        same (Logical.publication silent ignoreTrack 5432 pub) (Logical.publicationAs silent dflt 5432 pub)
        same (Logical.logicalSlot silent ignoreTrack 5432 "appdb" "s") (Logical.logicalSlotAs silent dflt 5432 "appdb" "s")
        same (templateOf ignoreTrack) (templateAsOf dflt)
    ]
  where
    dflt = Postgres.postgresAdmin ignoreTrack

templateOf :: Track' (Binary "psql") -> Op
templateOf psql = PGTemplate.template silent ignoreTrack psql Postgres.localServer (PGTemplate.Template "tpl" "fp1") (op "build" nodeps id)

templateAsOf :: Invoker "psql" -> Op
templateAsOf inv = PGTemplate.templateAs silent ignoreTrack inv Postgres.localServer (PGTemplate.Template "tpl" "fp1") (op "build" nodeps id)

-------------------------------------------------------------------------------

sudoInvoker :: Invoker "psql"
sudoInvoker = Postgres.postgresAdminVia ViaSudo ignoreTrack

sudoNote :: Text
sudoNote = "runs as postgres via sudo"

-- | Under @sudo@ each node is another effect site, and says how it runs.
otherTests :: [TestTree]
otherTests =
    [ testCase "cloneDatabaseAs: databaseAs's site through sudo" $
        assertEqual
            ""
            (Just ("clone c from template tpl", Postgres.cloneNotes Postgres.Retain <> [sudoNote]))
            (renderedAt (mkRef "pg-db" ((5432 :: Int, "c" :: Text), viaSudo)) (Postgres.cloneDatabaseAs silent sudoInvoker 5432 ignoreTrack Postgres.Retain (Postgres.Clone "c" "tpl" Nothing)))
    , testCase "extensionAs" $
        assertEqual
            ""
            (Just ("extension vector in d", extNotes <> [sudoNote]))
            (renderedAt (mkRef "pg-extension" ((5432 :: Int, "d" :: Text, "vector" :: Text), viaSudo)) (Postgres.extensionAs silent sudoInvoker 5432 ignoreTrack (ext "d")))
    , testCase "preloadLibraryAs" $
        assertEqual
            ""
            (Just ("preload l in the cluster on port 5432", ["takes effect at the next restart of the cluster", "keeps the other entries of shared_preload_libraries", sudoNote]))
            (renderedAt (mkRef "pg-preload-library" ((5432 :: Int, "l" :: Text), viaSudo)) (Postgres.preloadLibraryAs sudoInvoker 5432 "l"))
    , testCase "logicalWalLevelAs: alterSystemSetAs's site through sudo" $
        assertEqual
            ""
            (Just ("ALTER SYSTEM SET wal_level = logical", ["port 5432", "takes effect at the next restart of the cluster", "down leaves wal_level as it is", sudoNote]))
            (renderedAt (mkRef "pg-alter-system" ((5432 :: Int, "wal_level" :: Text), viaSudo)) (Logical.logicalWalLevelAs silent sudoInvoker 5432))
    , testCase "replicationRoleAs" $
        assertEqual
            ""
            (Just ("give role r the REPLICATION attribute", ["port 5432", sudoNote]))
            (renderedAt (mkRef "pg-role-replication" ((5432 :: Int, "r" :: Text), viaSudo)) (Logical.replicationRoleAs silent sudoInvoker 5432 "r"))
    , testCase "publicationAs" $
        assertEqual
            ""
            (Just ("publication pub in appdb", pubNotes <> [sudoNote]))
            (renderedAt (mkRef "pg-publication" ((5432 :: Int, "appdb" :: Text, "pub" :: Text), viaSudo)) (Logical.publicationAs silent sudoInvoker 5432 pub))
    , testCase "logicalSlotAs: replicationSlotAs's site through sudo" $
        assertEqual
            ""
            (Just ("logical replication slot s in appdb", ["port 5432", "plugin pgoutput", "down leaves the slot: an unread slot keeps WAL", sudoNote]))
            (renderedAt (mkRef "pg-replication-slot" ("s" :: Text, viaSudo)) (Logical.logicalSlotAs silent sudoInvoker 5432 "appdb" "s"))
    , testCase "lookupFunctionAs" $
        assertEqual
            ""
            (Just ("pgbouncer auth_query function pgbouncer.lookup in appdb", aqNotes <> [sudoNote]))
            (renderedAt (mkRef "pgbouncer-auth-query-function" ((5432 :: Int, "appdb" :: Text, "pgbouncer" :: Text, "lookup" :: Text), viaSudo)) (AuthQuery.lookupFunctionAs silent sudoInvoker 5432 ignoreTrack ignoreTrack "appdb" aq))
    , testCase "templateAs" $
        assertEqual
            ""
            (Just ("builds template database tpl", PGTemplate.templateNotes tpl <> [sudoNote]))
            (renderedAt (mkRef "pg-db" ((5432 :: Int, "tpl" :: Text), viaSudo)) (templateAsOf sudoInvoker))
    , testCase "one extension declared by runuser and by sudo is two nodes" $
        assertEqual
            ""
            2
            ( Map.size
                ( Map.filter
                    (\a -> a.extension.help == "extension vector in d")
                    (nodesOf (Postgres.extension silent ignoreTrack 5432 ignoreTrack (ext "d") `inject` Postgres.extensionAs silent sudoInvoker 5432 ignoreTrack (ext "d")))
                )
            )
    ]

-------------------------------------------------------------------------------

shCommand :: String -> Command "psql" ()
shCommand script = Command (\() -> proc "sh" ["-c", script])

processTests :: [TestTree]
processTests =
    [ testCase "asSelf: the output, the exit code, stdin a pipe with the given bytes" $ do
        got <- untrackedInvokerOutput (asSelf ignoreTrack) (shCommand "cat; echo oops >&2; exit 3") () "in"
        assertEqual "" (ExitFailure 3, "in", "oops\n") got
    , testCase "asSelf: a query's success is Right of its output" $ do
        got <- untrackedInvokerOutput (asSelf ignoreTrack) (shCommand "printf 't|x'") () ""
        assertEqual "" (ExitSuccess, "t|x", "") got
    , testCase "the real runuser refusing a non-root caller: a query, a batch and a check throw WrapperFailed" $ do
        uid <- getEffectiveUserID
        found <- findExecutable "runuser"
        case found of
            Just _ | uid /= 0 -> do
                -- runuser refuses before it looks for psql: nothing is run
                let refused :: String -> Either WrapperFailed a -> IO ()
                    refused what got = case got of
                        Left e -> do
                            assertEqual what viaRunuser e.wrapperFailed_runAs
                            case e.wrapperFailed_failure of
                                WrapperRefused _ -> pure ()
                                other -> assertFailure (what <> ": " <> show other)
                            assertBool (what <> ": " <> show e) (not ("SELECT" `Text.isInfixOf` Text.pack (show e)))
                            assertBool (what <> ": first line only") (not (ByteString.elem 10 e.wrapperFailed_stderr))
                        Right _ -> assertFailure (what <> ": not thrown")
                refused "query" =<< try (Postgres.psqlQueryAs Postgres.postgresQueries 1 "SELECT 1")
                refused "batch" =<< try (Postgres.psqlBatchOrThrowAs Postgres.postgresQueries 1 "SELECT 1;")
                -- a check fails rather than reading as Unknown (owner's decision, 2026-12-19)
                refused "pg-user's check" =<< try (Postgres.checkUserPassword 1 "r" (pure (Postgres.Password "p")))
                refused "pg-role-replication's check" =<< try (checkOf (Logical.replicationRole silent ignoreTrack 1 "r"))
            _ -> pure () -- as root, or without runuser: nothing to observe here
    , testCase "a query failing for another reason than the wrapper is still Left (nothing listens on port 1)" $ do
        found <- findExecutable "psql"
        case found of
            Just _ -> do
                got <- Postgres.psqlQueryAs (asSelf ignoreTrack) 1 "SELECT 1"
                case got of
                    Left _ -> pure ()
                    Right out -> assertFailure ("unexpected success: " <> Text.unpack out)
            Nothing -> pure () -- without psql the spawn itself fails
    ]
  where
    checkOf o = case [a.extension.check | a <- Map.elems (nodesOf o), a.extension.help == "give role r the REPLICATION attribute"] of
        [c] -> c
        _ -> fail "no single replication-role node"

