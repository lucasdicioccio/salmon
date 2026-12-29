{-# LANGUAGE LambdaCase #-}

{- | "SreBox.DatabaseService", the worker of @specs\/database-service.md@.

Layer 0: what a request can say, the labels, the verifiers, what is cut out of
an error, the readings, and what the declarations render. Layer 2: the nodes
against PostgreSQL 16 in a rootless podman container, reached over TCP as a role
with @CREATEDB CREATEROLE@ only. The tests write the verifiers, as the program
that listens would. The binary, and documents in a folder, are
"Test.DatabaseWorkerSpec" in @salmon-apps@.
-}
module Test.DatabaseServiceSpec (tests, sandboxTests) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (wait, withAsync)
import Control.Exception (SomeException, bracket, try)
import Control.Monad (foldM, forM_, unless, void, when)
import Data.Aeson (Value (..), eitherDecode, eitherDecodeStrict, encode, object, toJSON, (.=))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Lazy as LByteString
import Data.Either (isLeft, isRight)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import System.Directory (createDirectory, listDirectory)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.Posix.Files (createNamedPipe, createSymbolicLink, fileMode, getFileStatus, intersectFileModes, modificationTimeHiRes)
import System.Process (readProcessWithExitCode)
import Test.QuickCheck (Args (..), Gen, Result (output), Property, arbitrary, chooseInt, conjoin, counterexample, elements, forAll, forAllShow, frequency, ioProperty, listOf, listOf1, oneof, property, suchThat, quickCheckWithResult, stdArgs, isSuccess, vectorOf, (.&&.), (===), (==>))
import Test.Tasty (DependencyType (..), TestTree, sequentialTestGroup, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)
import Test.Tasty.QuickCheck (testProperty)

import Salmon.Actions.UpDown (CheckResult (..))
import qualified Salmon.Actions.UpDown as UpDown
import Salmon.Builtin.Extension
import qualified Salmon.Builtin.Nodes.Podman as Podman
import qualified Salmon.Builtin.Nodes.Postgres as Postgres
import qualified Salmon.Builtin.Nodes.Postgres.Remote as Remote
import Salmon.Op.Actions (Act (..))
import qualified Salmon.Op.Dag as Dag
import Salmon.Reporter (silent)
import SreBox.DatabaseService

import Test.Harness

tests :: TestTree
tests =
    testGroup
        "SreBox.DatabaseService (Layer 0)"
        [ testGroup "a request" requestTests
        , testGroup "the catalogue" catalogueTests
        , testGroup "labels" labelTests
        , testGroup "verifiers" verifierTests
        , testGroup "readings" readingTests
        , testGroup "declarations" declarationTests
        ]

sandboxTests :: TestTree
sandboxTests =
    sequentialTestGroup
        "SreBox.DatabaseService (Layer 2, podman, not a superuser)"
        AllFinish
        [ testCase "open, a login that works, another one that replaces it, close, open again: the data stays" lifecycle
        , testCase "a login reaches its own database only, and the other databases are as they were" walls
        , testCase "what is refused changes nothing on the server" refusals
        , testCase "what is not this id's is never opened, taken over or closed" identity
        , testCase "a login cannot undo what is done to it, nor hold it up" tenant
        , testCase "cut after any statement and run again: the same end" cuts
        , testCase "no password or verifier in the reports, the errors, the answers" secrecy
        , testCase "any requests, in any order, cut anywhere: as the model says" model
        ]

-------------------------------------------------------------------------------

ok :: (Show e) => Either e a -> a
ok = either (error . show) id

anId, otherId :: DatabaseId
anId = ok (mkDatabaseId "k3v9x2m4")
otherId = ok (mkDatabaseId "k3v9x2m4a")

small, tiny :: EntryName
small = ok (mkEntryName "small-postgres")
tiny = ok (mkEntryName "tiny")

nth :: Int -> LoginNumber
nth = ok . mkLoginNumber

open :: DatabaseId -> Int -> Request
open i n = Request small i (OpenWith (nth n))

close :: DatabaseId -> Request
close i = Request small i Closed

genId :: Gen DatabaseId
genId = ok . mkDatabaseId . Text.pack <$> (chooseInt (8, 32) >>= \n -> vectorOf n (elements (['a' .. 'z'] <> ['0' .. '9'])))

genRequest :: Gen Request
genRequest = do
    entry <- ok . mkEntryName . Text.pack <$> (chooseInt (1, 40) >>= \n -> vectorOf n (elements (['a' .. 'z'] <> ['0' .. '9'] <> "-")))
    Request entry <$> genId <*> oneof [OpenWith . nth <$> chooseInt (1, 999999), pure Closed]

{- | What somebody would try as an id: quotes, paths, control characters,
capitals, letters and digits that are not ASCII, SQL; alone or inside a good one.
-}
genHostile :: Gen Text
genHostile = (Text.pack <$> oneof [arbitrary, inside, elements known]) `suchThat` bad
  where
    bad t = Text.length t < 8 || Text.length t > 32 || Text.any (`notElem` (['a' .. 'z'] <> ['0' .. '9'])) t
    inside = do
        i <- Text.unpack . databaseIdText <$> genId
        k <- chooseInt (0, length i)
        c <- elements "'\"\\/.;:-_ $%\0\n\r\t\ESC\DELA\1072\65297\1633\8203\233|{}"
        pure (take k i <> [c] <> drop k i)
    known = ["", "a'b", "../../etc/passwd", "k3v9x2m4\n", "k3v9x2m4/..", "postgres", "K3V9X2M4", "\1082\&3v9x2m4", "k3v9x2m\65300", "x'; DROP DATABASE postgres; --", "$salmon0$abc", replicate 33 'a']

fieldsOf :: Request -> KeyMap.KeyMap Value
fieldsOf q = case toJSON q of
    Object o -> o
    _ -> error "a request is an object"

decodeRequest :: Value -> Either String Request
decodeRequest = eitherDecode . encode

requestTests :: [TestTree]
requestTests =
    [ testCase "the two shapes" $ do
        assertEqual "open" (Right (open anId 2)) (eitherDecode "{\"entry\":\"small-postgres\",\"id\":\"k3v9x2m4\",\"want\":\"open\",\"login\":2}")
        assertEqual "closed" (Right (close anId)) (eitherDecode "{\"entry\":\"small-postgres\",\"id\":\"k3v9x2m4\",\"want\":\"closed\"}")
    , testCase "not a request at all" $
        forM_ ["", "{}", "[]", "null", "\"k3v9x2m4\"", "{\"requests\":[]}", "{\"salmon\":1,\"id\":\"k3v9x2m4\",\"seeds\":[]}"] $ \t ->
            assertBool (show t) (isLeft (eitherDecode t :: Either String Request))
    , testProperty "written and read back" $ forAll genRequest $ \q -> decodeRequest (toJSON q) === Right q
    , testProperty "an id with anything else in it is refused, and not repeated" $
        forAll genRequest $ \q -> forAll genHostile $ \t ->
            let got = decodeRequest (Object (KeyMap.insert "id" (String t) (fieldsOf q)))
             in counterexample (show got) $
                    isLeft (mkDatabaseId t)
                        .&&. got === Left "Error in $: the id is not 8 to 32 lower-case letters (a to z) and digits (0 to 9)"
    , testProperty "an entry too" $
        forAll genRequest $ \q -> forAll (genHostile `suchThat` (isLeft . mkEntryName)) $ \t ->
            decodeRequest (Object (KeyMap.insert "entry" (String t) (fieldsOf q))) === Left "Error in $: the entry is not 1 to 40 lower-case letters (a to z), digits (0 to 9) and dashes"
    , testProperty "a field less, a field more, a field of another type: refused, without its name or value" $
        forAll genRequest $ \q -> forAll (elements (KeyMap.keys (fieldsOf q))) $ \k -> forAll (Text.pack <$> listOf arbitrary) $ \extra ->
            let o = fieldsOf q
                refused v = case decodeRequest (Object v) of
                    Left why -> counterexample why (not ("SECRET~" `isPart` why))
                    Right got -> counterexample (show got) False
             in conjoin
                    [ refused (KeyMap.delete k o)
                    , refused (KeyMap.insert (Key.fromText ("SECRET~" <> extra)) (String "SECRET~") o)
                    , refused (KeyMap.insert k (Array (pure (String "SECRET~"))) o)
                    , refused (KeyMap.insert k Null o)
                    ]
    , testProperty "a login that is no whole number from 1 to 999999 is refused" $
        forAll (elements [0, -1, 1.5, 1000000, 1e18, 1e300, 0.1]) $ \(n :: Double) ->
            isLeft (decodeRequest (Object (KeyMap.insert "login" (toJSON n) (fieldsOf (open anId 1)))))
    , testCase "closing with a login, and wanting something else" $ do
        assertBool "login" (isLeft (decodeRequest (Object (KeyMap.insert "login" (toJSON (1 :: Int)) (fieldsOf (close anId))))))
        forM_ ["Open", "remove", "", "closed "] $ \w ->
            assertBool (show w) (isLeft (decodeRequest (Object (KeyMap.insert "want" (String w) (fieldsOf (open anId 1))))))
    , testProperty "every reason has its code" $
        forAll (elements [minBound .. maxBound]) $ \x -> reasonFromCode (reasonCode x) === Just x
    ]

isPart :: String -> String -> Bool
isPart needle hay = Text.pack needle `Text.isInfixOf` Text.pack hay

-------------------------------------------------------------------------------

catalogueFields :: [(Key.Key, Value)]
catalogueFields =
    [ "server" .= ("host=127.0.0.1 port=5433 user=worker dbname=postgres" :: Text)
    , "password_file" .= ("/etc/salmon-database/worker.pass" :: Text)
    , "verifiers" .= ("/srv/verifiers" :: Text)
    , "answers" .= ("/srv/answers" :: Text)
    , "entries" .= object ["small-postgres" .= object entryFields, "tiny" .= object entryFields]
    ]

entryFields :: [(Key.Key, Value)]
entryFields = ["max_connections" .= (3 :: Int), "max_databases" .= (2 :: Int), "data_is_at" .= ("a test, nowhere" :: Text)]

readCatalogue :: [(Key.Key, Value)] -> Either String Catalogue
readCatalogue = eitherDecode . encode . object

aCatalogue :: Catalogue
aCatalogue = ok (readCatalogue catalogueFields)

catalogueTests :: [TestTree]
catalogueTests =
    [ testCase "read, with the server's own address when no other is said" $ do
        assertEqual "address" (Address "127.0.0.1" 5433) aCatalogue.catalogue_address
        assertEqual "entries" [small, tiny] (Map.keys aCatalogue.catalogue_entries)
        assertEqual "conninfo" "host='127.0.0.1' port='5433' user='worker' dbname='postgres'" (Remote.conninfo aCatalogue.catalogue_admin)
    , testCase "refused" $
        forM_
            [ ("a password in the server", ("server", String "host=h user=u password=SECRET~"))
            , ("a relative path", ("verifiers", "verifiers"))
            , ("one folder for both", ("answers", "/srv/verifiers/"))
            , ("no entry", ("entries", object []))
            , ("an entry's name", ("entries", object ["Small" .= object entryFields]))
            , ("a promise nobody keeps", ("entries", object ["tiny" .= object (("size_limit_mb", Number 1024) : entryFields)]))
            , ("a field nobody reads", ("entrys", object []))
            , ("no connection", ("entries", object ["tiny" .= object (("max_connections", Number 0) : drop 1 entryFields)]))
            ]
            $ \(what, (k, v)) -> case readCatalogue ((k, v) : filter ((/= k) . fst) catalogueFields) of
                Right _ -> assertFailure what
                Left why -> assertBool why (not ("SECRET~" `isPart` why))
    ]

-------------------------------------------------------------------------------

genStage :: Gen Stage
genStage = oneof [pure Making, pure Made, Open <$> n, Changing <$> n, Shut <$> n <*> pure "20261229T101112Z"]
  where
    n = chooseInt (0, 999999)

labelTests :: [TestTree]
labelTests =
    [ testProperty "a stage is written and read back" $ forAll genStage $ \s -> parseStage (renderStage s) === Just s
    , testProperty "any other text is no stage" $
        forAll (Text.pack <$> arbitrary) $ \t -> maybe True ((== t) . renderStage) (parseStage t) || Text.any (== '0') t
    , testProperty "the label of one id is never taken for another's, be it longer, shorter or of another entry" $
        forAll genRequest $ \a -> forAll genRequest $ \b -> forAll genStage $ \s -> forAll (chooseInt (0, 32)) $ \k ->
            let label :: Request -> Text
                label q = labelPrefix q.request_entry q.request_id
                cut = either (const b.request_id) id (mkDatabaseId (Text.take k (databaseIdText a.request_id)))
                near = a{request_id = cut}
                differs :: Request -> Bool
                differs q = (q.request_entry, q.request_id) /= (a.request_entry, a.request_id)
             in conjoin [differs q ==> not (label q `Text.isPrefixOf` (label a <> renderStage s)) | q <- [b, near, a{request_entry = b.request_entry}]]
    , testProperty "names fit in Postgres, and two ids never share one" $
        forAll genId $ \a -> forAll genId $ \b ->
            Text.length (databaseName a) <= 63 && ((databaseName a == databaseName b) == (a == b))
    ]

-------------------------------------------------------------------------------

passwordOf :: DatabaseId -> Int -> Text
passwordOf i n = "SECRET~" <> databaseIdText i <> "~" <> Text.pack (show n)

verifierText :: Text -> Text
verifierText = Postgres.scramVerifier 4096 "0123456789abcdef" . Postgres.Password

verifierTests :: [TestTree]
verifierTests =
    [ testProperty "what Postgres would keep is taken, with or without a line end" $
        forAll (Text.pack <$> listOf (elements [' ' .. '~'])) $ \p -> forAll (ByteString.pack . fmap fromIntegral <$> (chooseInt (16, 64) >>= \n -> vectorOf n (chooseInt (0, 255)))) $ \salt ->
            let v = Postgres.scramVerifier 4096 salt (Postgres.Password p)
             in fmap (take 1 . verifierSecrets) (mkVerifier v) === Just [v] .&&. fmap (take 1 . verifierSecrets) (mkVerifier (v <> "\n")) === Just [v]
    , testProperty "any other text is not: Postgres would take it for the password itself" $
        forAll (Text.pack <$> arbitrary) (maybe True (const False) . mkVerifier)
    , testProperty "nor is a verifier with one character more, less or changed, unless it is one" $
        forAll (chooseInt (0, Text.length good)) $ \k -> forAll (elements "'\"\\$: \n\0=Az09") $ \c -> forAll (elements [0, 1]) $ \gone ->
            let t = Text.take k good <> Text.singleton c <> Text.drop (k + gone) good
             in case mkVerifier t of
                    Nothing -> property True
                    Just v -> counterexample (show t) (all (Text.all (`elem` (['a' .. 'z'] <> ['A' .. 'Z'] <> ['0' .. '9'] <> "+/=:$-"))) (verifierSecrets v) && Text.length (Text.strip t) `elem` [Text.length good, Text.length good + 1])
    , testCase "too few rounds, a short salt, MD5, a password" $ do
        let refused what t = assertBool what (maybe True (const False) (mkVerifier t))
        refused "rounds" (Postgres.scramVerifier 1000 "0123456789abcdef" (Postgres.Password "p"))
        refused "salt" (Postgres.scramVerifier 4096 "0123" (Postgres.Password "p"))
        refused "md5" (Postgres.md5Verifier "db" (Postgres.Password "p"))
        refused "two" (good <> "\n" <> good)
    , testCase "the file: missing, a link, a pipe, too long, a password in it; what is there is never repeated" $ withTempDir $ \tmp -> do
        ByteString.writeFile (tmp </> "good") (Text.encodeUtf8 good)
        ByteString.writeFile (tmp </> "password") "SECRET~password\n"
        ByteString.writeFile (tmp </> "long") (Text.encodeUtf8 (good <> Text.replicate 2000 " "))
        createSymbolicLink (tmp </> "good") (tmp </> "link")
        createNamedPipe (tmp </> "pipe") 0o600
        createDirectory (tmp </> "folder")
        readVerifier (tmp </> "good") >>= assertBool "good" . isRight
        forM_ [("absent", NoVerifier), ("link", BadVerifier), ("pipe", BadVerifier), ("folder", BadVerifier), ("long", BadVerifier), ("password", BadVerifier)] $ \(f, why) ->
            readVerifier (tmp </> f) >>= \case
                Right _ -> assertFailure (f <> " was taken")
                Left (why', detail) -> do
                    assertEqual f why why'
                    assertBool (Text.unpack detail) (not ("SECRET~" `Text.isInfixOf` detail) && not ("SCRAM-SHA-256$" `Text.isInfixOf` detail))
    , testProperty "nothing of a verifier is left in what the server said" $
        forAll (listOf (oneof [elements (verifierSecrets (maybe (error "good") id (mkVerifier good))), Text.pack <$> arbitrary, pure "ERROR:  ", (`Text.take` good) <$> chooseInt (14, Text.length good)])) $ \parts ->
            let secrets = maybe [] verifierSecrets (mkVerifier good)
                said = either show show (explain secrets (Text.concat parts))
             in counterexample said (not (any ((`isPart` said) . Text.unpack) ("SCRAM-SHA-256$" : secrets)) && length said < 700 && '\n' `notElem` said)
    , testCase "a refusal of the scripts is read back, anything else is a failure" $ do
        assertEqual "refused" (Left "refused (full): no more databases of this kind are given") (either (Left . show) (Right . show) (explain [] "psql:<stdin>:12: ERROR:  salmon-refused:full\n"))
        assertEqual "with what the operator needs" (Left "refused (not-ready): every login may connect to postgres") (either (Left . show) (Right . show) (explain [] "ERROR:  salmon-refused:not-ready every login may connect to postgres\n"))
        assertEqual "failure" (Right "the database server: ERROR:  salmon-refused:nonsense") (either (Left . show) (Right . show) (explain [] "ERROR:  salmon-refused:nonsense\n"))
    ]
  where
    good = verifierText "SECRET~p"

-------------------------------------------------------------------------------

readingTests :: [TestTree]
readingTests =
    [ testCase "one row" $
        assertEqual
            ""
            (Just (Seen (Ours (Open 2)) (Ours (Open 2)) True 3 True False))
            (parseSeen "ours:open:2:|ours:open:2:|t|3|t|f\n")
    , testProperty "anything else is not known, and never good" $
        forAll (Text.pack <$> arbitrary) $ \t -> parseSeen t === Nothing
    , testProperty "each check is content with exactly one state" $
        forAll genSeen $ \seen -> forAll (chooseInt (1, 3)) $ \n ->
            let whole = case (seen.seen_login, seen.seen_database) of
                    (Ours a, Ours b) -> a == b && a /= Making
                    _ -> False
                shut = case seen.seen_login of
                    Ours (Shut _ _) -> not seen.seen_can_login
                    _ -> False
             in conjoin
                    [ (checkDatabase seen == Success) === (whole && not seen.seen_open_to_all && seen.seen_takes_connections)
                    , (checkLogin aSite (nth n) seen == Success) === (seen.seen_login == Ours (Open n) && seen.seen_can_login && seen.seen_connection_limit == 3)
                    , (checkClosed seen == Success) === shut
                    ]
    ]
  where
    genSeen = do
        a <- label
        b <- frequency [(3, pure a), (1, label)]
        Seen a b <$> arbitrary <*> elements [3, 4] <*> arbitrary <*> arbitrary
    label = frequency [(1, pure NotThere), (1, pure Foreign), (6, Ours <$> oneof [pure Making, pure Made, Open <$> n, Changing <$> n, Shut <$> n <*> pure "20261229T101112Z"])]
    n = chooseInt (1, 3)

aSite :: Site
aSite = Site small anId (aCatalogue.catalogue_entries Map.! small) []

-------------------------------------------------------------------------------

nodesOf :: Op -> [Act Extension]
nodesOf = Map.elems . Dag.dagNodes . Dag.foldDag Dag.sameRepresentative . evalDeps

declarationTests :: [TestTree]
declarationTests =
    [ testCase "what a request declares" $ do
        let helps q = fmap (\a -> (a.shorthand, a.extension.help)) (nodesOf (requestOp silent ignoreTrack aCatalogue q))
            sorted = Map.toList . Map.fromList
        assertEqual
            "open"
            [ ("database-service-answer", "write the answer for db_k3v9x2m4")
            , ("database-service-database", "open database db_k3v9x2m4 at 127.0.0.1:5433")
            , ("database-service-login", "give login number 2 to db_k3v9x2m4 at 127.0.0.1:5433")
            ]
            (sorted (helps (open anId 2)))
        assertEqual
            "close"
            [ ("database-service-answer", "write the answer for db_k3v9x2m4")
            , ("database-service-login", "close database db_k3v9x2m4 at 127.0.0.1:5433")
            ]
            (sorted (helps (close anId)))
    , testProperty "of a request to open and one to close in one graph, one is carried out" $
        forAll genId $ \i ->
            let both = op "both" (deps [requestOp silent ignoreTrack aCatalogue (open i 1), requestOp silent ignoreTrack aCatalogue (close i)]) id
             in length [() | a <- nodesOf both, a.shorthand == "database-service-login"] === 1
    , testProperty "an entry the catalogue does not have: one node, that only refuses" $
        forAll (genRequest `suchThat` ((`Map.notMember` aCatalogue.catalogue_entries) . (.request_entry))) $ \q ->
            [a.shorthand | a <- nodesOf (requestOp silent ignoreTrack aCatalogue q)] === ["database-service-answer"]
    , testProperty "every statement names its database by the quoted name only" $
        forAll genId $ \i ->
            let s = aSite{site_id = i}
                scripts = [makingScript s, schemaScript s, madeScript s, loginScript s (nth 1) (Left NoVerifier), closeScript s]
                name = databaseName i
                quoted t = Text.count (Postgres.quoteIdent name) t + Text.count (Postgres.quoteLiteral name) t
             in conjoin [counterexample (Text.unpack (scriptText x)) (Text.count name (scriptText x) === quoted (scriptText x)) | x <- scripts]
    ]

-------------------------------------------------------------------------------
-- a real server

data Lab = Lab
    { lab_port :: Int
    , lab_container :: String
    , lab_folder :: FilePath
    , lab_catalogue :: Catalogue
    }

{- | @postgres:16-alpine@ prepared as the guide says: the worker's role, and
the right every login has to connect taken off the maintenance databases. One
more database, with that right, serves somebody else and is named in the
catalogue.
-}
withLab :: (Lab -> IO ()) -> IO ()
withLab act = requireExecutable "podman" $ requireExecutable "psql" $ withTempDir $ \tmp -> do
    port <- freeTcpPort
    name <- Text.unpack . Podman.getContainerName <$> freshContainerName
    let run = ["run", "-d", "--name", name, "-p", "127.0.0.1:" <> Text.unpack port <> ":5432", "-e", "POSTGRES_PASSWORD=super-pw", "docker.io/library/postgres:16-alpine", "-c", "log_statement=none", "-c", "log_min_error_statement=panic"]
    bracket (podman run) (const (void (readProcessWithExitCode "podman" ["rm", "-f", "-v", name] ""))) $ \_ -> do
        ready name (90 :: Int)
        createDirectory (tmp </> "verifiers")
        createDirectory (tmp </> "answers")
        writeFile (tmp </> "worker.pass") "SECRET~worker"
        let c =
                either error id . readCatalogue $
                    [ "server" .= ("host=127.0.0.1 port=" <> port <> " user=worker dbname=postgres")
                    , "password_file" .= (tmp </> "worker.pass")
                    , "verifiers" .= (tmp </> "verifiers")
                    , "answers" .= (tmp </> "answers")
                    , "closed_another_way" .= [legacy]
                    , "entries" .= object ["small-postgres" .= object entryFields, "tiny" .= object entryFields]
                    ]
            lab = Lab (read (Text.unpack port)) name tmp c
        mapM_
            (super lab)
            [ "CREATE ROLE worker LOGIN CREATEDB CREATEROLE PASSWORD 'SECRET~worker'"
            , "REVOKE CONNECT ON DATABASE postgres, template1 FROM PUBLIC"
            , "GRANT CONNECT ON DATABASE postgres TO worker"
            , "CREATE ROLE legacy_app LOGIN PASSWORD 'legacy-pw'"
            , "CREATE DATABASE " <> Postgres.quoteIdent legacy
            ]
        act lab
  where
    podman args = do
        (code, _, err) <- readProcessWithExitCode "podman" args ""
        unless (code == ExitSuccess) $ fail ("podman " <> unwords (take 2 args) <> ": " <> err)
    ready _ 0 = fail "postgres did not become ready"
    ready name n = do
        (code, _, _) <- readProcessWithExitCode "podman" ["exec", name, "pg_isready", "-h", "127.0.0.1", "-U", "postgres"] ""
        unless (code == ExitSuccess) $ threadDelay 1000000 >> ready name (n - 1)

-- | Somebody else's database, with a name that tries to end every quoting.
legacy :: Text
legacy = "old'\"$salmon0$app"

psqlAs :: Lab -> Text -> Text -> Text -> [Text] -> IO (ExitCode, String)
psqlAs lab user password db sql = do
    let conn = "host=127.0.0.1 port=" <> show lab.lab_port <> " user=" <> Text.unpack user <> " dbname=" <> Text.unpack (Remote.quoteConnValue db)
    (code, out, err) <- readProcessWithExitCode "env" (["PGPASSWORD=" <> Text.unpack password, "psql", "-X", "-w", "-tA", "-v", "ON_ERROR_STOP=1", "-d", conn] <> concat [["-c", Text.unpack s] | s <- sql]) ""
    pure (code, out <> err)

super :: Lab -> Text -> IO String
super lab sql = do
    (code, out) <- psqlAs lab "postgres" "super-pw" "postgres" [sql]
    assertEqual (Text.unpack sql <> ": " <> out) ExitSuccess code
    pure out

-- | The login of an id, with the password of that number.
as :: Lab -> DatabaseId -> Int -> [Text] -> IO (ExitCode, String)
as lab i n = psqlAs lab (databaseName i) (passwordOf i n) (databaseName i)

works, refusedLogin :: Lab -> DatabaseId -> Int -> IO ()
works lab i n = as lab i n ["SELECT 1"] >>= assertEqual ("login " <> show n) (ExitSuccess, "1\n")
refusedLogin lab i n = as lab i n ["SELECT 1"] >>= \(code, out) -> assertBool ("login " <> show n <> ": " <> out) (code /= ExitSuccess && ("password authentication failed" `isPart` out || "not permitted to log in" `isPart` out))

deliver :: Lab -> DatabaseId -> Int -> IO ()
deliver lab i n = ByteString.writeFile (verifierPath lab.lab_catalogue i (nth n)) (Text.encodeUtf8 (verifierText (passwordOf i n) <> "\n"))

ask :: Lab -> Request -> IO [UpDown.Report Extension]
ask lab = runUpCapturing . requestOp silent ignoreTrack lab.lab_catalogue

evaluated :: [UpDown.Report Extension] -> [Text]
evaluated rs = [a.shorthand | UpDown.Eval a <- rs]

failuresOf :: [UpDown.Report Extension] -> [String]
failuresOf rs = [show e | UpDown.Failed _ e <- rs]

-- | Delivers the verifier, asks, and wants it done.
given :: Lab -> DatabaseId -> Int -> IO ()
given lab i n = deliver lab i n >> done lab (open i n)

done :: Lab -> Request -> IO ()
done lab q = ask lab q >>= assertEqual (show q) [] . failuresOf

answerOf :: Lab -> DatabaseId -> IO (KeyMap.KeyMap Value)
answerOf lab i = either assertFailure pure . eitherDecodeStrict =<< ByteString.readFile (answerPath lab.lab_catalogue i)

saysState :: Lab -> DatabaseId -> Text -> IO ()
saysState lab i s = answerOf lab i >>= assertEqual "answer" (Just (String s)) . KeyMap.lookup "state"

siteOf :: Lab -> DatabaseId -> Site
siteOf lab i = Site small i (lab.lab_catalogue.catalogue_entries Map.! small) lab.lab_catalogue.catalogue_closed_another_way

seenOf :: Lab -> DatabaseId -> IO Seen
seenOf lab i = Remote.remoteQuery lab.lab_catalogue.catalogue_admin (seenSql (siteOf lab i)) >>= either (assertFailure . Text.unpack) (maybe (assertFailure "unreadable") pure . parseSeen)

-- | The operator allows more databases than in the other tests.
atMost :: Int -> Lab -> Lab
atMost n lab = lab{lab_catalogue = lab.lab_catalogue{catalogue_entries = Map.map (\e -> e{entry_max_databases = n}) lab.lab_catalogue.catalogue_entries}}

-- | Everything about logins and databases, the verifiers included.
snapshot :: Lab -> IO String
snapshot lab =
    mconcat
        <$> mapM
            (super lab)
            [ "SELECT rolname, rolcanlogin, rolconnlimit, rolpassword, rolsuper, rolcreatedb, rolcreaterole, shobj_description(oid, 'pg_authid') FROM pg_authid ORDER BY rolname"
            , "SELECT datname, datdba, datacl, datallowconn, datconnlimit, shobj_description(oid, 'pg_database') FROM pg_database ORDER BY datname"
            , "SELECT roleid::regrole, member::regrole, grantor::regrole, admin_option, inherit_option, set_option FROM pg_auth_members ORDER BY 1, 2, 3"
            ]

lifecycle :: IO ()
lifecycle = withLab $ \lab -> do
    given lab anId 1
    works lab anId 1
    a <- answerOf lab anId
    assertEqual "what the asking program needs" [Just (String "ready"), Just (Number 1), Just (String "db_k3v9x2m4"), Just (String "db_k3v9x2m4"), Just (String "127.0.0.1"), Just (toJSON lab.lab_port), Just (String "none")] (fmap (`KeyMap.lookup` a) ["state", "login", "database", "user", "host", "port", "backups"])
    st <- getFileStatus (answerPath lab.lab_catalogue anId)
    assertEqual "for its owner and group" 0o640 (fileMode st `intersectFileModes` 0o777)
    as lab anId 1 ["CREATE TABLE t (x int)", "INSERT INTO t VALUES (42)", "CREATE SCHEMA s"] >>= assertEqual "it makes what it needs" ExitSuccess . fst

    -- the same again: nothing runs, nothing moves, and the verifier is not needed any more
    before <- snapshot lab
    void (readProcessWithExitCode "rm" [verifierPath lab.lab_catalogue anId (nth 1)] "")
    again <- ask lab (open anId 1)
    assertEqual "nothing ran" ([], []) (evaluated again, failuresOf again)
    snapshot lab >>= assertEqual "the server" before
    st' <- getFileStatus (answerPath lab.lab_catalogue anId)
    assertEqual "the answer" (modificationTimeHiRes st) (modificationTimeHiRes st')

    -- another login, while the first one is connected
    withSession lab anId 1 "SELECT pg_sleep(120)" $ \session -> do
        given lab anId 2
        (code, out) <- session
        assertBool ("the open session was ended: " <> out) (code /= ExitSuccess && "terminating connection" `isPart` out)
    refusedLogin lab anId 1
    works lab anId 2

    -- the limit of connections, and a changed one, which needs no verifier
    super lab "SELECT rolconnlimit FROM pg_roles WHERE rolname = 'db_k3v9x2m4'" >>= assertEqual "limit" "3\n"
    let wider = lab.lab_catalogue{catalogue_entries = Map.map (\e -> e{entry_max_connections = 5}) lab.lab_catalogue.catalogue_entries}
    void (readProcessWithExitCode "rm" [verifierPath lab.lab_catalogue anId (nth 2)] "")
    done lab{lab_catalogue = wider} (open anId 2)
    super lab "SELECT rolconnlimit FROM pg_roles WHERE rolname = 'db_k3v9x2m4'" >>= assertEqual "limit" "5\n"
    works lab anId 2

    -- close
    withSession lab anId 2 "SELECT pg_sleep(120)" $ \session -> do
        done lab (close anId)
        session >>= assertBool "ended" . (/= ExitSuccess) . fst
    refusedLogin lab anId 2
    saysState lab anId "closed"
    psqlAs lab "postgres" "super-pw" "db_k3v9x2m4" ["SELECT x FROM t"] >>= assertEqual "the data is kept" (ExitSuccess, "42\n")
    super lab "SELECT rolpassword IS NULL FROM pg_authid WHERE rolname = 'db_k3v9x2m4'" >>= assertEqual "no verifier is kept" "t\n"
    closedAt <- super lab "SELECT shobj_description(oid, 'pg_database') FROM pg_database WHERE datname = 'db_k3v9x2m4'"
    assertBool closedAt ("salmon-database-service:1:small-postgres:k3v9x2m4:closed:2:20" `isPart` closedAt)
    shut <- snapshot lab
    twice <- ask lab (close anId)
    assertEqual "again: nothing ran" ([], []) (evaluated twice, failuresOf twice)
    snapshot lab >>= assertEqual "the end date too is as it was" shut

    -- a login of before does not open it again; a new one does
    deliver lab anId 2
    ask lab (open anId 2) >>= assertEqual "stale" ["refused (closed): " <> Text.unpack (reasonText IsClosed)] . failuresOf
    snapshot lab >>= assertEqual "nothing moved" shut
    given lab anId 3
    as lab anId 3 ["SELECT x FROM t"] >>= assertEqual "with its data" (ExitSuccess, "42\n")

-- | A statement that lasts, in a session of its own; the action gets what became of it.
withSession :: Lab -> DatabaseId -> Int -> Text -> (IO (ExitCode, String) -> IO ()) -> IO ()
withSession lab i n sql act = withAsync (as lab i n [sql]) $ \running -> do
    let look k = do
            out <- super lab ("SELECT count(*) FROM pg_stat_activity WHERE state = 'active' AND usename = " <> Postgres.quoteLiteral (databaseName i))
            when (out == "0\n") $ if k == (0 :: Int) then assertFailure "the session did not start" else threadDelay 200000 >> look (k - 1)
    look 50
    act (wait running)

walls :: IO ()
walls = withLab $ \lab0 -> do
    let lab = atMost 10 lab0
    let others = "SELECT datname, datacl, datallowconn, shobj_description(oid, 'pg_database') FROM pg_database WHERE datname !~ '^db_' ORDER BY datname"
    before <- super lab others
    given lab anId 1
    given lab otherId 1
    works lab anId 1
    works lab otherId 1
    let reach i db = psqlAs lab (databaseName i) (passwordOf i 1) db ["SELECT 1"]
        refusedAt what (code, out) = assertBool (what <> ": " <> out) (code /= ExitSuccess && "User does not have CONNECT privilege" `isPart` out)
    forM_ [(anId, databaseName otherId), (otherId, databaseName anId), (otherId, "postgres"), (otherId, "template1")] $ \(i, db) ->
        reach i db >>= refusedAt (Text.unpack db)
    super lab others >>= assertEqual "the other databases" before
    psqlAs lab "legacy_app" "legacy-pw" legacy ["SELECT 1"] >>= assertEqual "their logins" (ExitSuccess, "1\n")
    psqlAs lab "legacy_app" "legacy-pw" "db_k3v9x2m4" ["SELECT 1"] >>= refusedAt "and they do not reach ours"

    -- the lines of the guide for pg_hba.conf: the rights of that other database are left alone
    reach otherId legacy >>= assertEqual "by its rights it is open to all" ExitSuccess . fst
    let hba = ["host sameuser \"/^db_[a-z0-9]+$\" all scram-sha-256", "host all \"/^db_[a-z0-9]+$\" all reject"]
    (code, _, err) <- readProcessWithExitCode "podman" ["exec", "-i", lab.lab_container, "sh", "-c", "f=/var/lib/postgresql/data/pg_hba.conf; cat - $f > /tmp/hba && cat /tmp/hba > $f"] (unlines hba)
    assertEqual err ExitSuccess code
    super lab "SELECT count(*) FROM pg_hba_file_rules WHERE error IS NOT NULL" >>= assertEqual "the lines are read" "0\n"
    void (super lab "SELECT pg_reload_conf()")
    threadDelay 1000000
    reach otherId legacy >>= \(c, out) -> assertBool out (c /= ExitSuccess && "pg_hba.conf rejects" `isPart` out)
    works lab otherId 1
    psqlAs lab "legacy_app" "legacy-pw" legacy ["SELECT 1"] >>= assertEqual "their logins still" (ExitSuccess, "1\n")
    (code', _, err') <- readProcessWithExitCode "podman" ["exec", lab.lab_container, "sed", "-i", "/db_/d", "/var/lib/postgresql/data/pg_hba.conf"] ""
    assertEqual err' ExitSuccess code'
    void (super lab "SELECT pg_reload_conf()")
    threadDelay 1000000

    -- somebody gives the right back: seen, and taken away again
    void (super lab "GRANT CONNECT ON DATABASE db_k3v9x2m4 TO PUBLIC")
    reach otherId "db_k3v9x2m4" >>= assertEqual "open to all" ExitSuccess . fst
    done lab (open anId 1)
    reach otherId "db_k3v9x2m4" >>= refusedAt "closed again"

    -- the control: without that one statement the second login opens the first database
    let third = ok (mkDatabaseId "nowall00")
        s = siteOf lab third
        a = lab.lab_catalogue.catalogue_admin
        revoke = " REVOKE ALL ON DATABASE \"db_nowall00\" FROM PUBLIC;\n"
        Script db statements = makingScript s
    assertBool "the statement is there" (any (revoke `Text.isInfixOf`) statements)
    void (runScript a [] (Script db (fmap (Text.replace revoke "") statements)))
    reach otherId "db_nowall00" >>= assertEqual "without the statement" ExitSuccess . fst

refusals :: IO ()
refusals = withLab $ \lab -> do
    given lab anId 2
    before <- snapshot lab
    let refusedWith what why q = do
            ask lab q >>= \rs -> assertBool (what <> ": " <> show (failuresOf rs)) (any (("refused (" <> Text.unpack (reasonCode why) <> ")") `isPart`) (failuresOf rs))
            snapshot lab >>= assertEqual what before
            got <- answerOf lab q.request_id
            assertEqual what [Just (String "refused"), Just (String (reasonCode why))] (fmap (`KeyMap.lookup` got) ["state", "reason"])
    refusedWith "an unknown entry" UnknownEntry (Request (ok (mkEntryName "large-postgres")) otherId (OpenWith (nth 1)))
    refusedWith "to close, too" UnknownEntry (Request (ok (mkEntryName "large-postgres")) anId Closed)
    refusedWith "another entry's" IdTaken (Request tiny anId Closed)
    deliver lab anId 1
    refusedWith "an old login" OldLogin (open anId 1)
    refusedWith "closing what is not there" NotFound (close otherId)
    refusedWith "a login without a verifier" NoVerifier (open anId 3)
    ByteString.writeFile (verifierPath lab.lab_catalogue anId (nth 3)) "SECRET~a-password\n"
    refusedWith "a password in its place" BadVerifier (open anId 3)
    done lab (open anId 2)
    saysState lab anId "ready"
    works lab anId 2

    -- the server is not ready: another database takes every login, or the worker is too strong
    let notReady what catalogue = do
            ask lab{lab_catalogue = catalogue} (open otherId 1) >>= \rs -> assertBool (show (failuresOf rs)) (any ("refused (not-ready)" `isPart`) (failuresOf rs) && any (what `isPart`) (failuresOf rs))
            snapshot lab >>= assertEqual what before
            LByteString.readFile (answerPath lab.lab_catalogue otherId) >>= \b -> assertBool "the asking side is not told which" (not ("salmon0" `isPart` show b))
    deliver lab otherId 1
    notReady "every login may connect to \"old'\"\"$salmon0$app\"" lab.lab_catalogue{catalogue_closed_another_way = []}
    writeFile (lab.lab_folder </> "super.pass") "super-pw"
    notReady "is a superuser" lab.lab_catalogue{catalogue_admin = (ok (Remote.adminFromConninfo ("host=127.0.0.1 user=postgres port=" <> Text.pack (show lab.lab_port)) (lab.lab_folder </> "super.pass")))}
    let Script db statements = makingScript (siteOf lab otherId)
    runScript' lab (Script db (fmap (Text.replace "< 160000" "< 990000") statements)) >>= assertBool "an older server" . either (isPart "refused (not-ready): PostgreSQL 16") (const False)
    snapshot lab >>= assertEqual "an older server" before

    -- no more than the operator allows, the closed ones counted
    given lab otherId 1
    done lab (close otherId)
    full <- snapshot lab
    let third = ok (mkDatabaseId "onetoomany")
    deliver lab third 1
    ask lab (open third 1) >>= assertEqual "full" ["refused (full): " <> Text.unpack (reasonText Full)] . failuresOf
    snapshot lab >>= assertEqual "full" full

    -- a server that does not answer: no refusal, and the answer stays
    saysState lab anId "ready"
    let away = lab.lab_catalogue{catalogue_admin = (ok (Remote.adminFromConninfo "host=127.0.0.1 port=1 user=worker dbname=postgres" (lab.lab_folder </> "worker.pass")))}
    ask lab{lab_catalogue = away} (open anId 2) >>= assertBool "fails" . not . null . failuresOf
    saysState lab anId "ready"

runScript' :: Lab -> Script -> IO (Either String Text)
runScript' lab s = either (\(e :: SomeException) -> Left (show e)) Right <$> try (runScript lab.lab_catalogue.catalogue_admin [] s)

identity :: IO ()
identity = withLab $ \lab0 -> do
    let lab = atMost 10 lab0
    -- the worker's role owns all of them, so only the label says whose they are
    let i n = ok (mkDatabaseId ("stranger" <> n))
        made = [("a", Nothing), ("b", Just "something"), ("c", Just "salmon-database-service:1:small-postgres:strangerx:open:1:"), ("d", Just "salmon-database-service:1:tiny:strangerd:open:1:"), ("e", Just "salmon-clone:strangere")]
        byWorker sql = psqlAs lab "worker" "SECRET~worker" "postgres" sql >>= \(code, out) -> assertEqual out ExitSuccess code
    forM_ made $ \(n, label) -> do
        let db = databaseName (i n)
        byWorker ["CREATE ROLE " <> db <> " LOGIN PASSWORD 'theirs'", "CREATE DATABASE " <> db]
        forM_ label $ \l -> byWorker ["COMMENT ON ROLE " <> db <> " IS '" <> l <> "'", "COMMENT ON DATABASE " <> db <> " IS '" <> l <> "'"]
    -- a database alone, a login alone, and a claimed login beside a database that is in use
    byWorker ["CREATE DATABASE db_strangerf"]
    byWorker ["CREATE ROLE db_strangerg LOGIN"]
    byWorker ["CREATE ROLE db_strangerh", "COMMENT ON ROLE db_strangerh IS 'salmon-database-service:1:small-postgres:strangerh:making:0:'", "CREATE DATABASE db_strangerh"]
    before <- snapshot lab
    forM_ (["f", "g", "h"] <> fmap fst made) $ \n -> do
        deliver lab (i n) 2
        ask lab (open (i n) 2) >>= \rs -> assertBool (show (n, failuresOf rs)) (any ("refused (id-taken)" `isPart`) (failuresOf rs))
        ask lab (close (i n)) >>= \rs -> assertBool (show (n, failuresOf rs)) (any ("refused (" `isPart`) (failuresOf rs))
        snapshot lab >>= assertEqual (Text.unpack n) before
    psqlAs lab "db_strangera" "theirs" "db_strangera" ["SELECT 1"] >>= assertEqual "it still works" (ExitSuccess, "1\n")

    -- ours, and then somebody drops one half
    let kept = lab.lab_catalogue.catalogue_closed_another_way <> [databaseName (i n) | n <- ["f", "h"] <> fmap fst made]
    ownDatabase lab{lab_catalogue = lab.lab_catalogue{catalogue_closed_another_way = kept}}
    void (super lab "DROP DATABASE db_k3v9x2m4")
    halved <- snapshot lab
    deliver lab anId 2
    forM_ [open anId 1, open anId 2, close anId] $ \q ->
        ask lab q >>= \rs -> assertBool (show (failuresOf rs)) (any ("refused (missing)" `isPart`) (failuresOf rs))
    snapshot lab >>= assertEqual "no empty database in its place" halved
  where
    ownDatabase lab = given lab anId 1

tenant :: IO ()
tenant = withLab $ \lab -> do
    given lab anId 1
    given lab otherId 1
    before <- snapshot lab
    forM_
        [ "COMMENT ON DATABASE db_k3v9x2m4 IS 'mine'"
        , "COMMENT ON ROLE db_k3v9x2m4 IS 'mine'"
        , "ALTER DATABASE db_k3v9x2m4 OWNER TO db_k3v9x2m4"
        , "ALTER DATABASE db_k3v9x2m4 ALLOW_CONNECTIONS true"
        , "DROP DATABASE db_k3v9x2m4a"
        , "ALTER ROLE db_k3v9x2m4 CONNECTION LIMIT 100"
        , "ALTER ROLE db_k3v9x2m4a PASSWORD 'x'"
        , "CREATE ROLE friend LOGIN"
        , "CREATE DATABASE more"
        , "SET ROLE worker"
        , "GRANT db_k3v9x2m4 TO db_k3v9x2m4a"
        , "SELECT pg_advisory_lock(1); SELECT rolpassword FROM pg_authid"
        ]
        $ \sql -> as lab anId 1 [sql] >>= \(code, out) -> assertBool (Text.unpack sql <> ": " <> out) (code /= ExitSuccess)
    -- this one says it did nothing, and succeeds
    void (as lab anId 1 ["GRANT CONNECT ON DATABASE db_k3v9x2m4 TO PUBLIC"])
    snapshot lab >>= assertEqual "all of it did nothing" before

    -- it holds its own row with a password of its own, and is thrown out all the same
    withSession lab anId 1 "BEGIN; ALTER ROLE db_k3v9x2m4 PASSWORD 'stolen'; SELECT pg_sleep(120)" $ \session -> do
        given lab anId 2
        session >>= assertBool "ended" . (/= ExitSuccess) . fst
    works lab anId 2
    refusedLogin lab anId 1
    psqlAs lab "db_k3v9x2m4" "stolen" "db_k3v9x2m4" ["SELECT 1"] >>= assertBool "the password it chose" . (/= ExitSuccess) . fst
    -- one it did set, as any login may, goes with the next login
    as lab anId 2 ["ALTER ROLE db_k3v9x2m4 PASSWORD 'its-own'"] >>= assertEqual "a login may change its password" ExitSuccess . fst
    given lab anId 3
    psqlAs lab "db_k3v9x2m4" "its-own" "db_k3v9x2m4" ["SELECT 1"] >>= assertBool "not after a new login" . (/= ExitSuccess) . fst
    works lab anId 3
    works lab otherId 1

    -- the control: without the statement that ends them, sessions outlive their login
    withSession lab anId 3 "SELECT pg_sleep(6), 'survived'" $ \session -> do
        let Script db statements = closeScript (siteOf lab anId)
            harmless = Text.replace "PERFORM pg_terminate_backend(pid)" "PERFORM 0" . Text.replace "v_quiet < 3" "false" . Text.replace "1..100" "1..3"
        runScript' lab (Script db (fmap harmless statements)) >>= assertBool "ran" . isRight
        session >>= \(code, out) -> assertBool out (code == ExitSuccess && "survived" `isPart` out)

cuts :: IO ()
cuts = withLab $ \lab0 -> do
    let lab = atMost 100 lab0
        verifierOf i n = Right (maybe (error "a verifier") id (mkVerifier (verifierText (passwordOf i n))))
        opening s i = [makingScript s, schemaScript s, madeScript s, loginScript s (nth 1) (verifierOf i 1)]
        -- every way to stop: k whole scripts, then some statements of the next one
        prefixes scripts = [take k scripts <> [x{script_statements = take j x.script_statements}] | (k, x) <- zip [0 ..] scripts, j <- [1 .. length x.script_statements]]
        shows' i = do
            seen <- seenOf lab i
            assertBool ("in between, no login of others: " <> show seen) (not (seen.seen_takes_connections && seen.seen_open_to_all))
            assertBool ("nor one that is not said: " <> show seen) (seen.seen_can_login == (case seen.seen_login of Ours (Open _) -> True; _ -> False))
        labels i = Text.replace (databaseIdText i) "ID" . Text.pack <$> super lab ("SELECT r.rolcanlogin, r.rolconnlimit, r.rolpassword IS NULL, d.datacl, d.datallowconn, regexp_replace(shobj_description(r.oid, 'pg_authid'), '[0-9]{8}T.*', 'DATE') = regexp_replace(shobj_description(d.oid, 'pg_database'), '[0-9]{8}T.*', 'DATE'), regexp_replace(shobj_description(d.oid, 'pg_database'), '[0-9]{8}T.*', 'DATE') FROM pg_roles g, pg_authid r JOIN pg_database d ON d.datname = r.rolname WHERE g.rolname = 'worker' AND r.rolname = " <> Postgres.quoteLiteral (databaseName i))
        ident what k = ok (mkDatabaseId (what <> Text.justifyRight 4 '0' (Text.pack (show (k :: Int)))))
    -- opening
    ends <- mapM
        ( \(k, _) -> do
            let i = ident "open" k
                s = siteOf lab i
            deliver lab i 1
            forM_ (prefixes (opening s i) !! k) $ \x -> runScript' lab x >>= assertBool "ran" . isRight
            shows' i
            done lab (open i 1)
            works lab i 1
            as lab i 1 ["CREATE TABLE t (x int)"] >>= assertEqual "it can work" ExitSuccess . fst
            labels i
        )
        (zip [0 ..] (prefixes (opening (siteOf lab anId) anId)))
    assertEqual "all the same" 1 (length (Map.fromList [(e, ()) | e <- ends]))
    assertBool (show (length ends)) (length ends >= 10)
    -- another login, and closing
    let after what script q end = do
            let n = length (script anId (siteOf lab anId)).script_statements
            es <- mapM
                ( \k -> do
                    let i = ident what k
                        x = script i (siteOf lab i)
                    given lab i 1
                    deliver lab i 2
                    as lab i 1 ["CREATE TABLE t (x int)"] >>= assertEqual "" ExitSuccess . fst
                    runScript' lab x{script_statements = take k x.script_statements} >>= assertBool "ran" . isRight
                    shows' i
                    done lab (q i)
                    end i
                    labels i
                )
                [1 .. n]
            assertEqual (Text.unpack what <> ": all the same") 1 (length (Map.fromList [(e, ()) | e <- es]))
    after "next" (\i s -> loginScript s (nth 2) (verifierOf i 2)) (`open` 2) (\i -> works lab i 2 >> refusedLogin lab i 1)
    after "shut" (\_ s -> closeScript s) close (\i -> refusedLogin lab i 1)

    -- the answer: a file left half-written by a dead run is not the answer, and does not stop the next one
    let i = ident "open" 0
        path = answerPath lab.lab_catalogue i
    void (readProcessWithExitCode "rm" [path] "")
    writeFile (lab.lab_folder </> "answers" </> ("." <> Text.unpack (databaseIdText i) <> ".json.salmon-new")) "{\"entr"
    done lab (open i 1)
    saysState lab i "ready"
    names <- listDirectory (lab.lab_folder </> "answers")
    assertBool (show names) (not (any ("salmon-new" `isPart`) names))

secrecy :: IO ()
secrecy = withLab $ \lab -> do
    let hidden what said = do
            let secrets = ["SECRET~", "SCRAM-SHA-256$"] <> [p | (i, n) <- [(anId, 1), (anId, 2)], p <- maybe [] verifierSecrets (mkVerifier (verifierText (passwordOf i n)))]
            forM_ secrets $ \x -> assertBool (what <> " holds " <> Text.unpack (Text.take 13 x)) (not (Text.unpack x `isPart` said))
        everything rs = concatMap (\x -> case x of
            UpDown.Failed a e -> told a <> show e
            UpDown.Eval a -> told a
            UpDown.Skip a -> told a
            UpDown.Done a -> told a
            UpDown.Blocked a -> told a
            _ -> "") rs
        told :: Act Extension -> String
        told a = Text.unpack (Text.unlines (a.shorthand : a.extension.help : a.extension.notes)) <> show a.extension
        asked q = do
            (r, own) <- capture
            rs <- runUpCapturing (requestOp r ignoreTrack lab.lab_catalogue q)
            hidden (show q) . (everything rs <>) . show =<< own
    deliver lab anId 1
    deliver lab anId 2
    mapM_ asked [open anId 1, open anId 1, open anId 2, open anId 1, close anId]
    ByteString.writeFile (verifierPath lab.lab_catalogue anId (nth 3)) (Text.encodeUtf8 (Text.dropEnd 1 (verifierText (passwordOf anId 1))))
    asked (open anId 3)
    LByteString.readFile (answerPath lab.lab_catalogue anId) >>= hidden "the answer" . show
    -- the server repeats a verifier in its own words: that is not passed on
    let v = verifierText (passwordOf anId 1)
        wrong = Script Nothing ["SELECT " <> Postgres.quoteLiteral v <> "::int;\n"]
        secrets = maybe [] verifierSecrets (mkVerifier v)
        run s = either (\(e :: SomeException) -> show e) Text.unpack <$> try (runScript lab.lab_catalogue.catalogue_admin s wrong)
    raw <- Remote.remoteQuery lab.lab_catalogue.catalogue_admin (scriptText wrong)
    assertBool "the server does say it" (either (v `Text.isInfixOf`) (const False) raw)
    run secrets >>= hidden "the error"
    run [] >>= \said -> assertBool said ("invalid input syntax" `isPart` said)

-- | What a database should be after its requests were carried out.
data Model = Absent | Opened Int | Closed' Int
    deriving (Eq, Show)

data Move = Move {move_second :: Bool, move_want :: Maybe Int, move_cut :: Maybe Int}
    deriving (Show)

{- | Random requests for two databases, some of them cut after a few statements
first. After a cut: nobody gets in who should not. After the whole request: the
model's state, a password that works exactly when it should, and the data.
-}
model :: IO ()
model = withLab $ \lab0 -> do
    let lab = atMost 1000 lab0
        moves = chooseInt (3, 7) >>= \n -> vectorOf n (Move <$> arbitrary <*> frequency [(3, Just <$> chooseInt (1, 4)), (2, pure Nothing)] <*> frequency [(1, pure Nothing), (1, Just <$> chooseInt (1, 4))])
        prop :: Property
        prop = forAllShow ((,,) <$> genId <*> genId <*> moves) show $ \(a, b, ms) -> a /= b ==> ioProperty (play lab a b ms)
    quickCheckWithResult stdArgs{chatty = False, maxSuccess = 12} prop >>= \r -> assertBool (output r) (isSuccess r)
  where
    step m want = case (m, want) of
        (Absent, Just n) -> (Opened n, True)
        (Absent, Nothing) -> (Absent, False)
        (Opened k, Just n) | n >= k -> (Opened n, True)
        (Closed' k, Just n) | n > k -> (Opened n, True)
        (_, Just _) -> (m, False)
        (Opened k, Nothing) -> (Closed' k, True)
        (Closed' k, Nothing) -> (Closed' k, True)
    play lab a b ms = do
        forM_ [a, b] $ \i -> forM_ [1 .. 4] (deliver lab i)
        (_, problems) <- foldM (turn lab a b) (Map.fromList [(a, Absent), (b, Absent)], []) ms
        pure (counterexample (unlines (reverse problems)) (null problems))
    turn lab a b (now, problems) (Move second want cut) = do
        let i = if second then b else a
            s = siteOf lab i
            was = now Map.! i
            script = case want of
                Just n -> loginScript s (nth n) (maybe (Left NoVerifier) Right (mkVerifier (verifierText (passwordOf i n))))
                Nothing -> closeScript s
            q = maybe (close i) (open i) want
            (next, accepted) = step was want
        between <- case cut of
            Just k | was /= Absent -> do
                void (runScript' lab script{script_statements = take k script.script_statements})
                seen <- seenOf lab i
                pure [ "cut: " <> show seen | seen.seen_open_to_all || seen.seen_can_login /= (case seen.seen_login of Ours (Open _) -> True; _ -> False)]
            _ -> pure []
        rs <- ask lab q
        seen <- seenOf lab i
        logins <- mapM (\n -> (== ExitSuccess) . fst <$> as lab i n ["SELECT 1"]) [1 .. 4]
        when (accepted && was == Absent) $ void (as lab i (maybe 1 id want) ["CREATE TABLE kept (x int)", "INSERT INTO kept VALUES (7)"])
        kept <- if next == Absent then pure True else (== (ExitSuccess, "7\n")) <$> psqlAs lab "postgres" "super-pw" (databaseName i) ["SELECT x FROM kept"]
        let good = case (next, seen.seen_login) of
                (Absent, NotThere) -> True
                (Opened n, Ours (Open m)) -> n == m
                (Closed' n, Ours (Shut m _)) -> n == m
                _ -> False
            expected = [next == Opened n | n <- [1 .. 4]]
            wrong =
                between
                    <> [show q <> " from " <> show was <> ": " <> show (seen, failuresOf rs) | not good || null (failuresOf rs) /= accepted]
                    <> [show q <> " from " <> show was <> ": the passwords that work are " <> show logins | logins /= expected]
                    <> [show q <> ": the data is gone" | not kept]
        pure (Map.insert i next now, wrong <> problems)
