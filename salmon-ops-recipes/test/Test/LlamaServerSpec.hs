{-# LANGUAGE OverloadedStrings #-}

{- | Coverage for "Salmon.Builtin.Nodes.LlamaServer".

Layer 0 is the argument rendering and the verdicts. The Layer 2 part needs no
model: a small warp server speaks what @llama-server@ was seen to speak
(@GET \/health@ with no key, @POST \/v1\/embeddings@ wanting a bearer key and
answering @data[0].embedding@), and 'llamaCheck' asks it with the real
@curl@ (skipped loudly without one) -- which is the part worth running for
real, since it is @curl@'s configuration syntax, on stdin, that carries the
key.

What a key file without a key does is run too: the declared start command by
the real shell, and the declared unit by the real @systemd --user@, over a
stand-in server that treats its key file as @llama-server@ does
('standInProgram').
-}
module Test.LlamaServerSpec (tests, standInProgram, keyFileUnit) where

import Data.Aeson (Value, encode, object, (.=))
import Data.Functor.Identity (runIdentity)
import Control.Monad (forM_)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Text.Encoding as Text
import qualified Data.ByteString.Char8 as C8
import Data.Either (isRight)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as Text
import GHC.IO.Exception (ExitCode (..))
import qualified Network.HTTP.Types as HTTP
import qualified Network.Wai as Wai
import qualified Network.Wai.Handler.Warp as Warp
import Control.Concurrent (threadDelay)
import qualified Network.Socket as Socket
import System.Directory (createDirectoryIfMissing)
import System.FilePath (takeDirectory, (</>))
import System.Posix.Files (setFileMode)
import System.Process (readProcessWithExitCode)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase, testCaseSteps)
import Test.Tasty.QuickCheck (Gen, Property, choose, conjoin, counterexample, elements, forAll, frequency, ioProperty, listOf, listOf1, oneof, testProperty, vectorOf, withMaxSuccess, (.&&.), (===))

import Salmon.Actions.UpDown (CheckResult (..))
import Salmon.Builtin.Extension
import qualified Salmon.Builtin.Nodes.Filesystem as FS
import Salmon.Builtin.Nodes.LlamaServer
import qualified Salmon.Builtin.Nodes.Systemd as Systemd
import Salmon.Op.Actions (Act (..))
import qualified Salmon.Op.Dag as Dag
import Salmon.Op.Eval (expand)
import Salmon.Op.Ref (mkRef)
import Salmon.Reporter (silent)
import Test.Harness (requireExecutable, withTempDir, writeExecutable)
import Test.SystemdSpec (withFreshServicesNamed, withUserUnits)

release :: LlamaRelease
release = LlamaRelease "b11195" "https://example.invalid/llama.tar.gz" "abc123" "/opt/llama"

model :: ModelFile
model = ModelFile "/var/lib/models/bge-small.gguf" "def456" Nothing

server :: LlamaServer
server = defaultLlamaServer "embed" release model 384 PoolCls

tests :: TestTree
tests =
    testGroup
        "Salmon.Builtin.Nodes.LlamaServer"
        [ testGroup
            "arguments"
            [ testCase "an embedding server on loopback, pooling explicit" $
                assertEqual
                    ""
                    ["-m", "/var/lib/models/bge-small.gguf", "--embedding", "--pooling", "cls", "--host", "127.0.0.1", "--port", "8080"]
                    (serverArgs server)
            , testCase "the key file is passed by path, and context and threads when given" $
                assertEqual
                    ""
                    ["--api-key-file", "/etc/llama.key", "-c", "512", "-t", "4"]
                    (drop 9 (serverArgs server{lsApiKeyFile = Just "/etc/llama.key", lsContext = Just 512, lsThreads = Just 4}))
            , testCase "a unix socket is a host with no port" $
                assertEqual "" ["--host", "/run/llama.sock"] (take 2 (drop 5 (serverArgs server{lsListen = UnixSocket "/run/llama.sock"})))
            , testCase "the binary is inside the archive's top directory" $
                assertEqual "" "/opt/llama/llama-b11195/llama-server" (llamaBinary release)
            ]
        , testGroup
            "verdicts"
            [ testCase "healthy" $ assertEqual "" Success (interpretHealth ExitSuccess 200)
            , testCase "not listening is a failure" $ assertEqual "" (Failure "llama-server is not listening") (interpretHealth (ExitFailure 7) 0)
            , testCase "a model still loading is cannot-tell, so it is waited out" $ assertEqual "" Unknown (interpretHealth ExitSuccess 503)
            , testCase "the right dimension" $ assertEqual "" Success (interpretEmbedding 3 200 embedding3)
            , testCase "the wrong dimension names both" $
                assertEqual "" (Failure "the model produces 3 dimensions, 384 declared") (interpretEmbedding 384 200 embedding3)
            , testCase "a refused key" $ assertEqual "" (Failure "the api key was refused") (interpretEmbedding 3 401 "{}")
            , testCase "an unreadable answer is cannot-tell" $ assertEqual "" Unknown (interpretEmbedding 3 200 "not json")
            , testCase "a dimension pgvector cannot index is noted, and one it can is not" $ do
                assertEqual "" Nothing (dimensionNote 384)
                assertEqual "" Nothing (dimensionNote 2000)
                assertBool "halfvec" (maybe False ("halfvec" `Text.isInfixOf`) (dimensionNote 3072))
                assertBool "truncate" (maybe False ("truncate" `Text.isInfixOf`) (dimensionNote 8192))
            ]
        , testCase "an embedding server is rendered as it was before there was a chat server" $
            assertEqual "" "bWRHF8m7lU4A" (FS.hashBytes (Text.encodeUtf8 (Text.unlines (concatMap asPublished embedders))))
        , testProperty "without a key file the server itself is started, by the unit too" $ forAll (elements (filter (null . lsApiKeyFile) embedders)) $ \s ->
            serverCommand s === (llamaBinary (lsRelease s), serverArgs s) .&&. startOf (serverUnit s) === serverCommand s
        , testGroup
            "a key file without a key"
            [ testProperty "the declared command starts the server when the file has a key in it, and else says why, without what is in the file" (withMaxSuccess 200 commandGuarded)
            , testProperty "the check, the loader and the node that stands before the service refuse the same files" (withMaxSuccess 100 askedGuarded)
            , testCase "a file that is not there starts nothing" $ withTempDir $ \dir -> do
                (code, out, err) <- started dir (dir </> "none")
                assertEqual err (ExitFailure 78, "") (code, out)
            , testProperty "the service waits for the node that looks at the file, which is there only with a key file" $ forAll (elements embedders) $ \s ->
                let dag = Dag.foldDag Dag.sameRepresentative (runIdentity (expand (llamaServerSystemd silent ignoreTrack s)))
                    below from = let next = Set.union from (Set.fromList (concatMap (Dag.dependenciesOf dag) from)) in if next == from then from else below next
                    service = mkRef "systemd-unit" (Systemd.config_target (serverUnit s))
                 in (mkRef "llama-server-key" (lsName s) `Set.member` below (Set.singleton service)) === isJust (lsApiKeyFile s)
            , testCaseSteps "the declared unit, by a real systemd: an empty file and blank lines answer nobody, a key answers its holder" $ \step ->
                withUserUnits $ \unitDir -> requireExecutable "python3" $ requireExecutable "curl" $ withFreshServicesNamed ["llama"] unitDir $ \names -> withTempDir $ \dir -> do
                    port <- freePort
                    let s = (at dir){lsListen = Loopback port, lsApiKeyFile = Just (dir </> "keys")}
                        cfg = serverUnit s
                    writeStandIn (llamaBinary (lsRelease s))
                    keyFileUnit step (head names) (dir </> "keys") port $
                        writeFile (unitDir </> Text.unpack (head names)) . Text.unpack . Systemd.render_config $
                            cfg{Systemd.config_scope = Systemd.User, Systemd.config_service = (Systemd.config_service cfg){Systemd.service_user = "", Systemd.service_group = ""}}
            ]
        , testCase "the embedding request is JSON-encoded, and the answer is read with its width" $ do
            assertEqual "" "{\"input\":\"a \\\"b\\\"\\nc\"}" (embeddingRequest "a \"b\"\nc")
            assertEqual "" (Right [0.1, 0.2, 0.3]) (parseEmbedding 3 embedding3)
            assertEqual "" (Left "the model produces 3 dimensions, 4 declared") (parseEmbedding 4 embedding3)
            assertEqual "" (Left "not an embeddings answer") (parseEmbedding 3 "{}")
        , testCase "the key is in curl's stdin configuration and never its argv" $ do
            let cfg = curlConfig (Loopback 8080) "/v1/embeddings" (Just "{\"input\":\"x\"}") (Just "s3cret\"key")
            assertBool "in the config, quoted" ("header = \"Authorization: Bearer s3cret\\\"key\"" `Text.isInfixOf` cfg)
            assertBool "not in argv" (not (any ("s3cret" `isInfixOf'`) curlBase))
        , testCase "against a fake server, over the real curl: healthy, wrong width, wrong key, nobody home" fakeServer
        ]
  where
    embedding3 = "{\"data\":[{\"embedding\":[0.1,0.2,0.3],\"index\":0,\"object\":\"embedding\"}],\"object\":\"list\"}"
    isInfixOf' needle hay = Text.pack needle `Text.isInfixOf` Text.pack hay

-- | Servers with nothing optional and with everything, and one past pgvector's dimensions.
embedders :: [LlamaServer]
embedders =
    [ server
    , server{lsListen = Address "10.0.0.5" 8081, lsApiKeyFile = Just "/etc/llama.key", lsContext = Just 512, lsThreads = Just 4, lsUser = "llama"}
    , server{lsListen = UnixSocket "/run/llama.sock", lsDimension = 3072}
    ]

{- | The unit, and what every node of both run modes says of itself, but for
what a key file adds since: the shell before the server, and the node that
looks at the file.
-}
asPublished :: LlamaServer -> [Text]
asPublished s =
    before
        : [ Text.replace (hashed (Systemd.render_config (serverUnit s))) (hashed before) $ Text.pack (show (show act.shorthand, act.extension.help, act.extension.notes, show act.extension.ref))
          | o <- [llamaServerSystemd silent ignoreTrack s, llamaServerDaemon silent s]
          , act <- Map.elems (Dag.dagNodes (Dag.foldDag Dag.sameRepresentative (runIdentity (expand o))))
          , act.shorthand /= "llama-server-key"
          ]
  where
    -- the unit file's node says the hash of what it writes
    hashed = FS.hashBytes . Text.encodeUtf8
    before = Systemd.render_config (unguarded (serverUnit s))
    unguarded cfg = cfg{Systemd.config_service = (Systemd.config_service cfg){Systemd.service_execStart = Systemd.Start (llamaBinary (lsRelease s)) (serverArgs s)}}

startOf :: Systemd.Config -> (FilePath, [Text])
startOf cfg = (Systemd.start_path start, Systemd.start_args start)
  where
    start = Systemd.service_execStart (Systemd.config_service cfg)

-------------------------------------------------------------------------------

-- | 'server', installed under this directory.
at :: FilePath -> LlamaServer
at dir = server{lsRelease = release{llamaInstallDir = dir}}

-- | Run the declared command over this key file; the server only says its arguments.
started :: FilePath -> FilePath -> IO (ExitCode, String, String)
started dir keys = do
    let s = (at dir){lsApiKeyFile = Just keys}
        binary = llamaBinary (lsRelease s)
        (command, arguments) = serverCommand s
    createDirectoryIfMissing True (takeDirectory binary)
    writeExecutable binary "#!/bin/sh\nprintf '%s\\n' started \"$@\"\n"
    readProcessWithExitCode command (map Text.unpack arguments) ""

{- | Lines, and what @llama-server@ makes of them: it takes every line for a key
that is not empty and does not start with @#@. One of spaces only is a key that
nobody can send in a header, and is what an editor leaves behind.
-}
genKeyFile :: Gen (C8.ByteString, Bool)
genKeyFile = do
    ls <- oneof [listOf notAKey, listOf (frequency [(4, notAKey), (1, aKey)])]
    ended <- elements ["", "\n"]
    pure (C8.intercalate "\n" (map fst ls) <> ended, any snd ls)
  where
    notAKey = (\l -> (l, False)) <$> oneof [pure "", C8.pack <$> listOf1 (elements " \t\r"), C8.pack . ('#' :) <$> sentinel]
    aKey = (\space key -> (space <> C8.pack key, True)) <$> elements ["", " ", "\t"] <*> oneof [sentinel, elements ["\0zqzq", "\195\169zqzq", "-n", "\"$x\"zqzq", " #zqzq"]]
    sentinel = ("zqzq" <>) <$> (choose (0, 9) >>= \n -> vectorOf n (elements (['a' .. 'z'] <> "#$\"'\\% ")))

commandGuarded :: Property
commandGuarded = forAll genKeyFile $ \(bytes, hasKey) -> ioProperty $ withTempDir $ \dir -> do
    C8.writeFile (dir </> "keys") bytes
    (code, out, err) <- started dir (dir </> "keys")
    let arguments = map Text.unpack (serverArgs (at dir){lsApiKeyFile = Just (dir </> "keys")})
    pure . counterexample (show (code, out, err)) $
        conjoin
            [ (code, lines out) === if hasKey then (ExitSuccess, "started" : arguments) else (ExitFailure 78, [])
            , isJust (firstKey bytes) === hasKey
            , counterexample "the file is named" (hasKey || Text.pack (dir </> "keys") `Text.isInfixOf` Text.pack err)
            , counterexample "what is in it is not" (not ("zq" `Text.isInfixOf` Text.pack err))
            ]

askedGuarded :: Property
askedGuarded = forAll genKeyFile $ \(bytes, hasKey) -> ioProperty $ withTempDir $ \dir -> do
    let file = dir </> "keys"
        s = (at dir){lsListen = Loopback 1, lsApiKeyFile = Just file}
        node = [act | act <- Map.elems (Dag.dagNodes (Dag.foldDag Dag.sameRepresentative (runIdentity (expand (llamaServerSystemd silent ignoreTrack s))))), act.shorthand == "llama-server-key"]
    C8.writeFile file bytes
    verdicts <- mapM (\act -> act.extension.check) node
    key <- keyInFile file
    -- with a key it is asked, and nobody is there
    asked <- if hasKey then pure Nothing else (\c e -> Just (c, e)) <$> llamaCheck s <*> llamaEmbed s "x"
    pure . counterexample (show (verdicts, asked)) $
        conjoin
            [ map (== Success) verdicts === [hasKey]
            , isRight key === hasKey
            , asked === if hasKey then Nothing else either (\why -> Just (Failure why, Left why)) (const Nothing) key
            , counterexample "what is in the file is said" (not ("zq" `Text.isInfixOf` Text.pack (show (verdicts, asked))))
            ]

freePort :: IO Int
freePort = do
    s <- Socket.socket Socket.AF_INET Socket.Stream Socket.defaultProtocol
    Socket.setCloseOnExecIfNeeded =<< Socket.unsafeFdSocket s
    Socket.bind s (Socket.SockAddrInet 0 (Socket.tupleToHostAddress (127, 0, 0, 1)))
    port <- Socket.socketPort s
    Socket.close s
    pure (fromIntegral port)

-- | A server that reads its key file as @llama-server@ does: no key in it, and everybody is answered.
standInProgram :: Text
standInProgram =
    Text.unlines
        [ "#!/usr/bin/env python3"
        , "import http.server, sys"
        , "said = dict(zip(sys.argv, sys.argv[1:]))"
        , "keys = [k for k in open(said['--api-key-file']).read().split('\\n') if k and not k.startswith('#')]"
        , "class Answer(http.server.BaseHTTPRequestHandler):"
        , "    def do_GET(self):"
        , "        ok = not keys or self.headers.get('Authorization', '') in ['Bearer ' + k for k in keys]"
        , "        self.send_response(200 if ok else 401); self.send_header('Content-Length', '0'); self.end_headers()"
        , "    def log_message(self, *a): pass"
        , "http.server.HTTPServer(('127.0.0.1', int(said['--port'])), Answer).serve_forever()"
        ]

writeStandIn :: FilePath -> IO ()
writeStandIn binary = createDirectoryIfMissing True (takeDirectory binary) >> writeExecutable binary (Text.unpack standInProgram)

{- | A unit that systemd starts over key files of all kinds. The last argument
writes the unit; the server in it is 'standInProgram', on this port, over this file.
-}
keyFileUnit :: (String -> IO ()) -> Text -> FilePath -> Int -> IO () -> IO ()
keyFileUnit step name file port writeUnit = do
    holds "zqzq-key\n" >> writeUnit
    _ <- user ["daemon-reload"]
    forM_ [("an empty file", ""), ("blank lines", "\n \n\t\n\r\n"), ("a comment", "# zqzq\n")] $ \(what, bytes) -> do
        step what
        holds bytes
        _ <- user ["restart", Text.unpack name]
        state <- settled (`elem` ["failed", "inactive"])
        assertEqual (what <> ": the unit") "failed" state
        assertEqual (what <> ": who is answered") "000" =<< asked []
        (_, journal, _) <- readProcessWithExitCode "journalctl" ["--user", "-u", Text.unpack name, "-o", "cat", "--no-pager"] ""
        assertBool ("the reason is not in the journal: " <> journal) (("no key can be read in " <> file) `isIn` journal)
        assertBool "the journal shows what is in the file" (not ("zqzq" `isIn` journal))
        _ <- user ["reset-failed", Text.unpack name]
        pure ()
    step "a key"
    holds "# mine\n\nzqzq-key\n"
    (code, _, err) <- user ["restart", Text.unpack name]
    assertEqual err ExitSuccess code
    answered 100
    assertEqual "without a key" "401" =<< asked []
    assertEqual "with another" "401" =<< asked ["-H", "Authorization: Bearer other"]
    assertEqual "with it" "200" =<< asked ["-H", "Authorization: Bearer zqzq-key"]
    step "the file emptied, and started again"
    holds "\n"
    _ <- user ["restart", Text.unpack name]
    _ <- settled (`elem` ["failed", "inactive"])
    assertEqual "who is answered" "000" =<< asked []
  where
    holds bytes = C8.writeFile file bytes >> setFileMode file 0o600
    user args = readProcessWithExitCode "systemctl" ("--user" : args) ""
    asked more = (\(_, out, _) -> out) <$> readProcessWithExitCode "curl" (["-s", "-m", "5", "-o", "/dev/null", "-w", "%{http_code}"] <> more <> ["http://127.0.0.1:" <> show port <> "/v1/models"]) ""
    needle `isIn` hay = Text.pack needle `Text.isInfixOf` Text.pack hay
    settled ok = go (300 :: Int)
      where
        go n = do
            (_, out, _) <- user ["show", Text.unpack name, "--property=ActiveState", "--value"]
            let state = Text.unpack (Text.strip (Text.pack out))
            if ok state then pure state else if n == 0 then assertFailure ("the unit stays " <> state) else threadDelay 100000 >> go (n - 1)
    answered n = do
        code <- asked []
        if code /= "000" then pure () else if n == (0 :: Int) then assertFailure "the server does not answer" else threadDelay 100000 >> answered (n - 1)

-- | What @llama-server@ was seen to answer, with a key it insists on.
fakeApp :: Int -> Text -> IORef Bool -> Wai.Application
fakeApp dim key healthy req respond =
    case (Wai.requestMethod req, Wai.pathInfo req) of
        ("GET", ["health"]) -> do
            ok <- readIORef healthy
            respond (json (if ok then HTTP.status200 else HTTP.status503) (object ["status" .= ("ok" :: Text)]))
        ("POST", ["v1", "embeddings"])
            | lookup "Authorization" (Wai.requestHeaders req) == Just (C8.pack ("Bearer " <> Text.unpack key)) -> do
                body <- Wai.strictRequestBody req
                respond
                    ( json
                        HTTP.status200
                        (object ["object" .= ("list" :: Text), "data" .= [object ["index" .= (0 :: Int), "object" .= ("embedding" :: Text), "embedding" .= replicate dim (0.25 :: Double)]], "echo" .= (fromIntegral (length (show body)) :: Int)])
                    )
            | otherwise -> respond (json HTTP.status401 (object ["error" .= object ["message" .= ("Invalid API Key" :: Text), "code" .= (401 :: Int)]]))
        _ -> respond (json HTTP.status404 (object ["error" .= ("no" :: Text)]))
  where
    json st v = Wai.responseLBS st [(HTTP.hContentType, "application/json")] (encode (v :: Value))

fakeServer :: IO ()
fakeServer = requireExecutable "curl" $ withTempDir $ \tmp -> do
    healthy <- newIORef True
    let keyFile = tmp </> "key"
    writeFile keyFile "top-secret\n"
    setFileMode keyFile 0o600
    Warp.testWithApplication (pure (fakeApp 384 "top-secret" healthy)) $ \port -> do
        let s = server{lsListen = Loopback port, lsApiKeyFile = Just keyFile}
        assertEqual "healthy, the declared width" Success =<< llamaCheck s
        assertEqual
            "a model of another width"
            (Failure "the model produces 384 dimensions, 768 declared")
            =<< llamaCheck s{lsDimension = 768}
        assertEqual "a loader's embedding, through the same curl" (Right (replicate 384 0.25)) =<< llamaEmbed s "a text with \"quotes\" and\na newline"
        assertEqual "of another width, refused" (Left "the model produces 384 dimensions, 768 declared") =<< llamaEmbed s{lsDimension = 768} "x"
        writeFile keyFile "another-key\n"
        assertEqual "a refused key is no vector" (Left "llama-server answered 401") =<< llamaEmbed s "x"
        assertEqual "the file's key is not the server's" (Failure "the api key was refused") =<< llamaCheck s
        writeFile keyFile "top-secret\n"
        writeIORef healthy False
        assertEqual "still loading" Unknown =<< llamaCheck s
    -- the server is gone: refused connections
    assertEqual "nobody home" (Failure "llama-server is not listening") =<< llamaCheck server{lsListen = Loopback 1}
