{-# LANGUAGE LambdaCase #-}

{- | @salmon-database-worker@: its command line, and the program itself against
PostgreSQL 16 in a rootless podman container (Layer 2), the test writing the
requests and the verifiers as the program that listens will. What the nodes do
is "Test.DatabaseServiceSpec" in @salmon-ops-recipes@.
-}
module Test.DatabaseWorkerSpec (tests) where

import Control.Concurrent (threadDelay)
import Control.Exception (bracket, finally)
import Control.Monad (forM_, unless, void)
import Data.Aeson (Value, eitherDecode, encode, object, (.=))
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Lazy as LByteString
import qualified Data.ByteString.Lazy.Char8 as LChar8
import Data.List (isInfixOf, sort)
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Data.Time.Clock.POSIX (getPOSIXTime)
import qualified Network.Socket as Socket
import Options.Applicative (ParserResult (..), defaultPrefs, execParserPure, fullDesc, info, renderFailure)
import Options.Generic (ParseRecord (..))
import System.Directory (createDirectory, doesFileExist, findExecutable, listDirectory, renameFile)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (IOMode (..), hFlush, hPutStrLn, hSetBinaryMode, stderr, withFile)
import System.IO.Temp (withSystemTempDirectory)
import System.Process (CreateProcess (..), StdStream (..), proc, readProcessWithExitCode, terminateProcess, waitForProcess, withCreateProcess)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)
import Test.Tasty.QuickCheck (Gen, chooseInt, counterexample, elements, forAll, listOf, oneof, testProperty, vectorOf, (===))

import DatabaseWorker (Invocation (..), Seed (..), defaultCatalogue)
import qualified Salmon.Builtin.CommandLine as CLI
import qualified Salmon.Builtin.Nodes.Postgres as Postgres
import SreBox.DatabaseService

tests :: TestTree
tests =
    testGroup
        "salmon-database-worker"
        [ testProperty "the words of a request are read back as that request" $
            forAll genRequest $ \q -> parsed (["config"] <> wordsOf q) === Right (Invocation defaultCatalogue (CLI.Config (Seed q)))
        , testProperty "in a document too" $ forAll genRequest $ \q -> parsed (wordsOf q) === Right (Seed q)
        , testProperty "words of a document that are not a request are refused, a file or a catalogue among them" $
            forAll genRequest $ \q -> forAll (chooseInt (0, length hostileWords - 1)) $ \k ->
                let ws = (hostileWords !! k) (wordsOf q)
                 in counterexample (show ws) (either (const True) (const False) (parsed ws :: Either String Seed))
        , testCase "without a request, or a catalogue: it fails and says why" $ withSystemTempDirectory "salmon-database-worker" $ \tmp -> do
            let run' args = readProcessWithExitCode worker (["--catalogue", tmp </> "none.json"] <> args)
            (made, directive, _) <- run' ["config", "--entry", "small-postgres", "--id", "k3v9x2m4", "--login", "1"] ""
            assertEqual "a request needs no catalogue" (ExitSuccess, Right (request "k3v9x2m4" (Just 1))) (made, eitherDecode (LChar8.pack directive))
            (code, _, err) <- run' ["run", "up"] directive
            assertBool err (code /= ExitSuccess && "none.json" `isInfixOf` err)
        , testCase "Layer 2, podman: single requests, hostile ones, and documents in a folder it follows" service
        ]

worker :: FilePath
worker = "salmon-database-worker"

parsed :: (ParseRecord a) => [String] -> Either String a
parsed ws = case execParserPure defaultPrefs (info parseRecord fullDesc) ws of
    Success x -> Right x
    Failure f -> Left (fst (renderFailure f "worker"))
    CompletionInvoked _ -> Left "completion"

wordsOf :: Request -> [String]
wordsOf q =
    ["--entry", Text.unpack (entryNameText q.request_entry), "--id", Text.unpack (databaseIdText q.request_id)] <> case q.request_want of
        OpenWith n -> ["--login", show (loginNumberInt n)]
        Closed -> ["--closed"]

genRequest :: Gen Request
genRequest = do
    i <- chooseInt (8, 32) >>= \n -> vectorOf n (elements (['a' .. 'z'] <> ['0' .. '9']))
    want <- oneof [OpenWith . ok . mkLoginNumber <$> chooseInt (1, 999999), pure Closed]
    rest <- listOf (elements "abc-9")
    pure (Request (ok (mkEntryName (Text.pack ('e' : take 30 rest)))) (ok (mkDatabaseId (Text.pack i))) want)

ok :: (Show e) => Either e a -> a
ok = either (error . show) id

hostileWords :: [[String] -> [String]]
hostileWords =
    [ const []
    , take 2
    , (<> ["--login", "x"])
    , (<> ["--catalogue", "/etc/passwd"])
    , (<> ["/etc/passwd"])
    , (<> ["--closed", "--login", "1"])
    , \ws -> take 3 ws <> ["../../x"] <> drop 4 ws
    , \ws -> take 3 ws <> ["k3v9x2m4'"] <> drop 4 ws
    , \ws -> take 3 ws <> ["k3v9x2m4\n"] <> drop 4 ws
    , \ws -> take 1 ws <> ["a/b"] <> drop 2 ws
    , \ws -> take 4 ws <> ["--login", "0"]
    , \ws -> take 4 ws <> ["--login", "-1"]
    , \ws -> take 4 ws <> ["--login", "1e3"]
    ]

request :: Text -> Maybe Int -> Value
request i login = object (["entry" .= ("small-postgres" :: Text), "id" .= i] <> maybe ["want" .= ("closed" :: Text)] (\n -> ["want" .= ("open" :: Text), "login" .= n]) login)

passwordOf :: Text -> Int -> Text
passwordOf i n = "SECRET~" <> i <> "~" <> Text.pack (show n)

verifierOf :: Text -> Int -> Text
verifierOf i n = Postgres.scramVerifier 4096 "0123456789abcdef" (Postgres.Password (passwordOf i n))

service :: IO ()
service = do
    missing <- filterM' (fmap (not . isJust) . findExecutable) ["podman", "psql"]
    case missing of
        (x : _) -> hPutStrLn stderr ("SKIPPED: `" <> x <> "` not found on PATH; this Layer 2 test needs it to run for real")
        [] -> withSystemTempDirectory "salmon-database-worker" $ \tmp -> do
            port <- freePort
            name <- ("salmon-database-worker-" <>) . show . (floor :: Double -> Integer) . (* 1000) . realToFrac <$> getPOSIXTime
            podman ["run", "-d", "--name", name, "-p", "127.0.0.1:" <> port <> ":5432", "-e", "POSTGRES_PASSWORD=super-pw", "docker.io/library/postgres:16-alpine"]
            scenario tmp name port `finally` readProcessWithExitCode "podman" ["rm", "-f", "-v", name] ""
  where
    filterM' p = fmap concat . mapM (\x -> (\y -> [x | y]) <$> p x)
    podman args = do
        (code, _, err) <- readProcessWithExitCode "podman" args ""
        unless (code == ExitSuccess) $ fail ("podman: " <> err)
    freePort = bracket (Socket.socket Socket.AF_INET Socket.Stream Socket.defaultProtocol) Socket.close $ \s -> do
        Socket.bind s (Socket.SockAddrInet 0 0)
        show <$> Socket.socketPort s

scenario :: FilePath -> String -> String -> IO ()
scenario tmp name port = do
    eventually "postgres" $ (\(c, _, _) -> c == ExitSuccess) <$> readProcessWithExitCode "podman" ["exec", name, "pg_isready", "-h", "127.0.0.1", "-U", "postgres"] ""
    mapM_ (createDirectory . (tmp </>)) ["verifiers", "answers", "requests"]
    writeFile (tmp </> "worker.pass") "SECRET~worker"
    LByteString.writeFile (tmp </> "catalogue.json") . encode $
        object
            [ "server" .= ("host=127.0.0.1 port=" <> port <> " user=worker dbname=postgres")
            , "password_file" .= (tmp </> "worker.pass")
            , "verifiers" .= (tmp </> "verifiers")
            , "answers" .= (tmp </> "answers")
            , "entries" .= object ["small-postgres" .= object ["max_connections" .= (3 :: Int), "max_databases" .= (5 :: Int), "data_is_at" .= ("a test, nowhere" :: Text)]]
            ]
    mapM_
        super
        [ "CREATE ROLE worker LOGIN CREATEDB CREATEROLE PASSWORD 'SECRET~worker'"
        , "REVOKE CONNECT ON DATABASE postgres, template1 FROM PUBLIC"
        , "GRANT CONNECT ON DATABASE postgres TO worker"
        ]

    -- one request at a time
    let one i n = deliver i n >> up (encode (request i (Just n))) >>= \(code, out) -> assertEqual out ExitSuccess code
    one "aaaa1111" 1
    one "bbbb2222" 1
    works "aaaa1111" 1
    works "bbbb2222" 1
    login "bbbb2222" 1 "aaaa1111" >>= assertBool "the second does not open the first" . (/= ExitSuccess)
    before <- snapshot
    (code, out) <- up (encode (request "aaaa1111" (Just 1)))
    assertEqual out ExitSuccess code
    snapshot >>= assertEqual "the same request again" before
    forM_ (hostile <> [""]) $ \bytes -> do
        (code', out') <- up bytes
        assertBool (LChar8.unpack bytes <> ": " <> out') (code' /= ExitSuccess)
        snapshot >>= assertEqual (LChar8.unpack bytes) before
    -- taking a request down is not closing
    (code'', _, _) <- run ["run", "down"] (LChar8.unpack (encode (request "aaaa1111" (Just 1))))
    assertEqual "down" ExitSuccess code''
    snapshot >>= assertEqual "down does nothing" before

    -- a folder of documents, replaced as the program that listens will replace them
    publish "first" [directive (request "aaaa1111" (Just 1))]
    withFile (tmp </> "serve.log") WriteMode $ \logged ->
        withCreateProcess (proc worker (options <> ["run", "serve", "--follow", tmp </> "requests", "--label", "databases", "--follow-base", "1", "--follow-debounce", "0"])){std_in = CreatePipe, std_out = UseHandle logged, std_err = UseHandle logged} $ \stdin' _ _ ph ->
            flip finally (terminateProcess ph >> waitForProcess ph) $ do
                said "id=first"
                deliver "aaaa1111" 2
                deliver "cccc3333" 1
                -- good requests beside hostile ones: the good ones are carried out
                publish "second" $
                    [directive (request "aaaa1111" (Just 2)), directive (request "bbbb2222" Nothing), directive (request "cccc3333" (Just 1))]
                        <> [directive v | Right v <- fmap eitherDecode hostile]
                        <> [object ["seed" .= (["--entry", "small-postgres", "--id", "../x", "--closed"] :: [Text])], object ["seed" .= (["--entry", "small-postgres", "--id", "aaaa1111", "--closed", "--catalogue", "/etc/passwd"] :: [Text])]]
                answers "aaaa1111" "\"login\":2"
                answers "bbbb2222" "closed"
                answers "cccc3333" "ready"
                works "aaaa1111" 2
                works "cccc3333" 1
                login "aaaa1111" 1 "aaaa1111" >>= assertBool "the first login is over" . (/= ExitSuccess)
                login "bbbb2222" 1 "bbbb2222" >>= assertBool "closed" . (/= ExitSuccess)
                names <- listDirectory (tmp </> "answers")
                assertEqual "one answer an id" ["aaaa1111.json", "bbbb2222.json", "cccc3333.json", "dddd4444.json"] (sort names)
                after <- snapshot
                -- nothing listed any more, then no document at all, then no JSON
                publish "third" []
                said "id=third"
                said "0 seed(s) up"
                forM_ ["", "{", "[]", "{\"salmon\":1}"] $ \bytes -> do
                    LByteString.writeFile (tmp </> "requests" </> "new") bytes
                    renameFile (tmp </> "requests" </> "new") (tmp </> "requests" </> "databases.json")
                    threadDelay 2500000
                snapshot >>= assertEqual "an empty document changes nothing" after
                works "aaaa1111" 2
                works "cccc3333" 1
                forM_ stdin' $ \h -> hPutStrLn h "quit" >> hFlush h
                void (waitForProcess ph)
    logs <- readLog
    secrets "what serve said" logs
    listDirectory (tmp </> "answers") >>= mapM_ (\f -> readLogOf (tmp </> "answers" </> f) >>= secrets f)
  where
    options = ["--catalogue", tmp </> "catalogue.json"]
    run args input = do
        r@(_, out, err) <- readProcessWithExitCode worker (options <> args) input
        secrets (unwords args) (out <> err)
        pure r
    up bytes = (\(c, o, e) -> (c, o <> e)) <$> run ["run", "up"] (LChar8.unpack bytes)
    directive v = object ["directive" .= (v :: Value)]
    publish :: Text -> [Value] -> IO ()
    publish i seeds = do
        LByteString.writeFile (tmp </> "requests" </> "new") (encode (object ["salmon" .= (1 :: Int), "id" .= i, "seeds" .= seeds]))
        renameFile (tmp </> "requests" </> "new") (tmp </> "requests" </> "databases.json")
    deliver i n = ByteString.writeFile (tmp </> "verifiers" </> (Text.unpack i <> "." <> show n)) (Text.encodeUtf8 (verifierOf i n))
    readLogOf p = withFile p ReadMode $ \h -> hSetBinaryMode h True >> (Text.unpack . Text.decodeLatin1 <$> ByteString.hGetContents h)
    readLog = readLogOf (tmp </> "serve.log")
    said what = eventually what (isInfixOf what <$> readLog)
    answers i what = eventually (Text.unpack i <> ": " <> what) $ do
        let p = tmp </> "answers" </> (Text.unpack i <> ".json")
        there <- doesFileExist p
        if there then isInfixOf what <$> readLogOf p else pure False
    eventually :: String -> IO Bool -> IO ()
    eventually what probe = go (240 :: Int)
      where
        go 0 = do
            there <- doesFileExist (tmp </> "serve.log")
            said' <- if there then readLog else pure ""
            assertFailure ("never seen: " <> what <> "\n" <> said')
        go k = probe >>= \b -> unless b (threadDelay 250000 >> go (k - 1))
    psql user password db sql = readProcessWithExitCode "env" ["PGPASSWORD=" <> password, "psql", "-X", "-w", "-tA", "-d", "host=127.0.0.1 port=" <> port <> " user=" <> user <> " dbname=" <> db, "-c", sql] ""
    super sql = psql "postgres" "super-pw" "postgres" sql >>= \(c, o, e) -> assertEqual (sql <> e) ExitSuccess c >> pure o
    login i n db = (\(c, _, _) -> c) <$> psql ("db_" <> Text.unpack i) (Text.unpack (passwordOf i n)) ("db_" <> Text.unpack db) "SELECT 1"
    works i n = login i n i >>= assertEqual (Text.unpack i <> ", login " <> show n) ExitSuccess
    snapshot =
        mconcat
            <$> mapM
                super
                [ "SELECT rolname, rolcanlogin, rolconnlimit, rolpassword, shobj_description(oid, 'pg_authid') FROM pg_authid ORDER BY rolname"
                , "SELECT datname, datdba, datacl, datallowconn, shobj_description(oid, 'pg_database') FROM pg_database ORDER BY datname"
                ]
    secrets what text =
        forM_ (["SECRET~", "SCRAM-SHA-256$"] <> [p | i <- ["aaaa1111", "bbbb2222", "cccc3333"], n <- [1, 2], Just v <- [mkVerifier (verifierOf i n)], p <- verifierSecrets v]) $ \x ->
            assertBool (what <> " holds " <> take 13 (Text.unpack x)) (not (Text.unpack x `isInfixOf` text))

-- | Requests that must change nothing, whatever else is in the document.
hostile :: [LByteString.ByteString]
hostile =
    [ "{}"
    , "[]"
    , "{\"requests\":[]}"
    , "{\"entry\":\"large-postgres\",\"id\":\"dddd4444\",\"want\":\"open\",\"login\":1}"
    , "{\"entry\":\"small-postgres\",\"id\":\"aaaa1111'\",\"want\":\"closed\"}"
    , "{\"entry\":\"small-postgres\",\"id\":\"aaaa1111\\\"; DROP DATABASE db_aaaa1111; --\",\"want\":\"closed\"}"
    , "{\"entry\":\"small-postgres\",\"id\":\"../../etc/passwd\",\"want\":\"open\",\"login\":1}"
    , "{\"entry\":\"small-postgres\",\"id\":\"aaaa1111\\n\",\"want\":\"closed\"}"
    , "{\"entry\":\"small-postgres\",\"id\":\"AAAA1111\",\"want\":\"closed\"}"
    , "{\"entry\":\"small-postgres\",\"id\":\"\\u0430aaa1111\",\"want\":\"closed\"}"
    , "{\"entry\":\"small-postgres\",\"id\":\"aaaa1111aaaa1111aaaa1111aaaa11112\",\"want\":\"open\",\"login\":1}"
    , "{\"entry\":\"small-postgres\",\"id\":\"aaaa1111\"}"
    , "{\"entry\":\"small-postgres\",\"id\":\"aaaa1111\",\"want\":\"closed\",\"catalogue\":\"/etc/passwd\"}"
    , "{\"entry\":\"small-postgres\",\"id\":\"aaaa1111\",\"want\":\"open\",\"login\":1,\"verifier\":\"SECRET~\"}"
    , "{\"entry\":\"small-postgres\",\"id\":\"aaaa1111\",\"want\":\"open\",\"login\":0}"
    ]
