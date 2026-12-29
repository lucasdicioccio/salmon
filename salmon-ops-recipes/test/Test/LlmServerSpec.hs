{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Coverage for "SreBox.LlmServer" without a model: the declaration, what is
rendered, what is refused, and 'llmCheck' over the real @curl@ against a small
server that speaks what @llama-server@ b13368 was seen to speak. (The run with
a model and agents-exe is in the module notes.)
-}
module Test.LlmServerSpec (tests) where

import Control.Exception (SomeException, finally, try)
import Control.Monad (forM_)
import Data.Aeson ((.=))
import qualified Data.Aeson as Aeson
import qualified Data.ByteString.Char8 as C8
import qualified Data.ByteString.Lazy as LByteString
import Data.Either (isLeft, isRight)
import Data.Functor.Identity (runIdentity)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Network.HTTP.Types as HTTP
import qualified Network.Wai as Wai
import qualified Network.Wai.Handler.Warp as Warp
import System.Directory (createDirectoryIfMissing, removePathForcibly)
import System.FilePath ((</>))
import System.Posix.Files (setFileMode)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase, testCaseSteps)
import Test.Tasty.QuickCheck (Gen, choose, counterexample, elements, forAll, frequency, ioProperty, listOf, listOf1, oneof, suchThat, testProperty, vectorOf, (.&&.), (===), (==>))

import Salmon.Actions.UpDown (CheckResult (..))
import Salmon.Builtin.Extension
import qualified Salmon.Builtin.Nodes.LlamaServer as Llama
import qualified Salmon.Builtin.Nodes.Systemd as Systemd
import Salmon.Op.Actions (Act (..))
import qualified Salmon.Op.Dag as Dag
import Salmon.Op.Eval (expand)
import Salmon.Reporter (silent)
import qualified SreBox.AgentsExe as Agents
import SreBox.LlmServer
import Test.Harness (requireExecutable, withTempDir, writeExecutable)
import Test.LlamaServerSpec (keyFileUnit, standInProgram)
import Test.SystemdSpec (withFreshServicesNamed, withUserUnits)

digest :: Text
digest = Text.replicate 64 "a"

declared :: Llm
declared =
    Llm
        { llm_name = "main"
        , llm_release = testedRelease
        , llm_model = Model "small" "https://models.example.org/small.gguf" digest (Just "Apache-2.0")
        , llm_listen = Listening "127.0.0.1" 8080 Nothing
        , llm_key_file = "/etc/salmon-llm/main.key"
        , llm_memory_mb = 4096
        , llm_threads = 4
        , llm_context = 16384
        , llm_parallel = 1
        , llm_prompt_cache_mb = 0
        , llm_thinking = Nothing
        , llm_tools = True
        }

private :: Llm
private = declared{llm_listen = Listening "10.0.0.5" 8443 (Just (Tls "llm.internal.example" "/etc/tls/llm.crt" "/etc/tls/llm.key"))}

extensions :: Llm -> [Act Extension]
extensions = Map.elems . Dag.dagNodes . Dag.foldDag Dag.sameRepresentative . runIdentity . expand . llmOp silent

-- | All that anybody can read: the units, and what the nodes say.
published :: Llm -> Text
published l =
    Text.unlines $
        [Systemd.render_config (unitConfig l), dropIn l, endpointUrl l, Text.decodeUtf8 (LByteString.toStrict (Aeson.encode l))]
            <> [Text.pack (show (show act.shorthand, act.extension.help, act.extension.notes, show act.extension.ref)) | act <- extensions l]

tests :: TestTree
tests =
    testGroup
        "LlmServer"
        [ testCase "a short declaration has the defaults, and is written back as it was read" $ do
            let short = "{\"model\":{\"name\":\"small\",\"url\":\"https://models.example.org/small.gguf\",\"sha256\":\"" <> digest <> "\",\"licence\":\"Apache-2.0\"},\"key_file\":\"/etc/salmon-llm/main.key\",\"memory_mb\":4096,\"threads\":4,\"context\":16384}"
                without field = Aeson.eitherDecodeStrict (Text.encodeUtf8 (Text.replace field "\"x\"" short)) :: Either String Llm
            assertEqual "" (Right declared) (Aeson.eitherDecodeStrict (Text.encodeUtf8 short))
            assertEqual "" [] (llmProblems declared)
            assertEqual "" [] (llmProblems private)
            forM_ ["\"memory_mb\"", "\"threads\"", "\"context\"", "\"key_file\"", "\"sha256\""] $ \f -> assertBool (Text.unpack f <> " has to be said") (isLeft (without f))
        , testCase "what cannot work, or would show the key, is refused" $ do
            let bad what l = assertBool what (not (null (llmProblems l)))
                listening a t = declared{llm_listen = Listening a 8080 t}
                model f = declared{llm_model = f declared.llm_model}
            bad "a name that is a path" declared{llm_name = "../x"}
            bad "every address" (listening "0.0.0.0" (listen_tls private.llm_listen))
            bad "every address, v6" (listening "::" (listen_tls private.llm_listen))
            bad "a public address" (listening "203.0.113.7" (listen_tls private.llm_listen))
            bad "a name for an address" (listening "localhost" Nothing)
            bad "a private address in the clear" (listening "10.0.0.5" Nothing)
            bad "a relative key file" declared{llm_key_file = "key"}
            bad "a unit's specifier in a path" declared{llm_key_file = "/etc/%i"}
            bad "a line break in a path" declared{llm_key_file = "/etc/k\nUser=root"}
            bad "a model over http" (model (\m -> m{model_url = "http://models.example.org/x"}))
            bad "a login in an address" (model (\m -> m{model_url = "https://me:secret@models.example.org/x"}))
            bad "a token in an address" (model (\m -> m{model_url = "https://models.example.org/x?token=secret"}))
            bad "a digest that leaves the directory" (model (\m -> m{model_sha256 = "../../" <> Text.drop 6 digest}))
            bad "an option for a name" (model (\m -> m{model_name = "--api-key"}))
            bad "no memory" declared{llm_memory_mb = 0}
            bad "no thread" declared{llm_threads = 0}
            bad "a context the server would round" declared{llm_context = 5000}
        , testCase "the server's arguments: the sizes, loopback, the key by its place only" $
            assertEqual
                ""
                ( ["-m", "/var/lib/salmon-llm/models/" <> digest <> ".gguf", "-c", "32768", "-np", "2", "--device", "none", "--load-mode", "none"]
                    <> ["--alias", "small", "--host", "127.0.0.1", "--port", "8080", "-t", "4", "-tb", "4", "--cache-ram", "512"]
                    <> ["--fit", "off", "--jinja", "--no-ui", "--offline", "--api-key-file", "%d/api-keys", "--reasoning", "off"]
                )
                (serveArguments declared{llm_parallel = 2, llm_prompt_cache_mb = 512, llm_thinking = Just False})
        , testCase "the unit is held to its memory, starts a few times only, and gets the key from systemd" $ do
            let has l t = assertBool (Text.unpack t) (t `elem` Text.lines (Systemd.render_config (unitConfig l) <> dropIn l))
            mapM_ (has declared) ["MemoryMax=4096M", "MemorySwapMax=0", "StartLimitBurst=3", "LimitCORE=0", "User=salmon-llm-main", "LoadCredential=api-keys:/etc/salmon-llm/main.key", "IPAddressDeny=any", "IPAddressAllow=localhost", "CapabilityBoundingSet=", "ProtectSystem=strict"]
            assertBool "no other network" (not ("10.0.0.0/8" `Text.isInfixOf` dropIn declared))
            mapM_ (has private) ["LoadCredential=tls-key:/etc/tls/llm.key", "IPAddressAllow=10.0.0.0/8 172.16.0.0/12 192.168.0.0/16 100.64.0.0/10 fc00::/7"]
        , testCase "agents-exe takes the endpoint and the key as they are" $ do
            assertEqual "" "http://127.0.0.1:8080/v1" (endpointUrl declared)
            assertEqual "" "https://llm.internal.example:8443/v1" (endpointUrl private)
            forM_ [declared, private] $ \l ->
                assertEqual "" [] . Agents.agentsProblems $
                    Agents.Agents
                        { Agents.agents_name = "agents-exe"
                        , Agents.agents_url = "https://agents.example.org"
                        , Agents.agents_binary = "/tmp/agents-exe"
                        , Agents.agents_port = 8377
                        , Agents.agents_proxy_group = "www-data"
                        , Agents.agents_endpoints = [Agents.Endpoint "local" (endpointUrl l) (Just "local") Nothing]
                        , Agents.agents_keys = [Agents.Key "local" (Agents.FromFile l.llm_key_file)]
                        , Agents.agents_agents = [Agents.Agent "chat" "answers" ["You answer."] "local" l.llm_model.model_name (Just (Agents.Compaction "local" l.llm_model.model_name 20000 Nothing)) Nothing Nothing Nothing]
                        , Agents.agents_sessions = Nothing
                        }
        , testCase "llama.cpp's estimate is read, and nothing else is taken for one" $ do
            assertEqual "" (Just 3658) (parseEstimate "Host 2136 1280 242 \n")
            assertEqual "every device" (Just 21) (parseEstimate "CUDA0 1 2 3\nHost 4 5 6\n")
            forM_ ["", "Host 1 2", "Host a b c", "0.1 I printing estimated memory in MiB"] $ \t -> assertEqual (Text.unpack t) Nothing (parseEstimate t)
        , testCase "a model that does not fit is refused with the figures" $ do
            let says ws = either (\t -> forM_ ws $ \w -> assertBool (Text.unpack (w <> " in: " <> t)) (w `Text.isInfixOf` t)) (const (assertFailure "it was taken"))
            assertEqual "" (Right ()) (fitted declared 3658 90000)
            says ["small", "16384", "3914 MiB", "memory_mb is 3000"] (fitted declared{llm_memory_mb = 3000} 3658 90000)
            says ["3914 MiB", "2000 MiB available"] (fitted declared 3658 2000)
        , testProperty "what fits is within what is declared and what is there, the prompt cache too" $
            forAll ((,,,) <$> choose (1, 9000) <*> choose (1, 9000) <*> choose (256, 9000) <*> elements [0, 512, 4000]) $ \(estimate, available, memory, cache) ->
                let l = declared{llm_memory_mb = memory, llm_prompt_cache_mb = cache}
                 in counterexample "taken" (isRight (fitted l estimate available) ==> (estimate + cache < memory .&&. estimate + cache < available))
                        .&&. counterexample "refused" (estimate + cache + 1024 <= min memory available ==> isRight (fitted l estimate available))
        , testProperty "only the machine itself and private networks are listened on" $ forAll anyAddress $ \parts@(a, b, _, _) ->
            let l = declared{llm_listen = Listening (dotted parts) 8080 (Just (Tls "llm.example" "/c" "/k"))}
                inside = a == 127 || a == 10 || (a == 172 && b `elem` [16 .. 31]) || (a == 192 && b == 168) || (a == 100 && b `elem` [64 .. 127])
             in null (llmProblems l) === inside
        , testProperty "a file without a key is refused, and one with keys gives them" $ forAll (listOf (oneof [Left <$> notKey, Right <$> anyKey])) $ \ls ->
            let keys = [k | Right k <- ls]
             in usableKeys (C8.unlines (map (either id id) ls)) `sameAs` (if null keys then Nothing else Just keys)
        , testProperty "a key with a space in it is refused without a word of it" $ forAll ((,,) <$> anyKey <*> elements [" ", "\t", "\r", "\195\169"] <*> anyKey) $ \(k, gap, k') ->
            case usableKeys (k <> gap <> k' <> "\n") of
                Right _ -> counterexample "taken" False
                Left why -> counterexample (Text.unpack why) (not (any (`Text.isInfixOf` why) [Text.decodeUtf8 k, Text.decodeUtf8 k']))
        , testProperty "the key is in nothing that anybody can read" $ forAll ((,) <$> validLlm <*> anyKey) $ \(l, key) -> ioProperty $ withTempDir $ \dir -> do
            let file = dir </> "key"
                keyed = l{llm_key_file = file}
            C8.writeFile file (key <> "\n") >> setFileMode file 0o600
            before <- pure $! published keyed
            verdicts <- mapM (\act -> act.extension.check) [act | act <- extensions keyed, "the key file of" `Text.isPrefixOf` act.extension.help]
            C8.writeFile file (key <> key <> "\n")
            pure . counterexample (show verdicts <> Text.unpack before) $
                verdicts === [Success]
                    .&&. not (Text.decodeUtf8 key `Text.isInfixOf` before)
                    -- nor anything made from it
                    .&&. before === published keyed
        , testProperty "a declaration survives its JSON" $ forAll anyLlm $ \l -> Aeson.decode (Aeson.encode l) === Just l
        , testProperty "a model's place is its digest: one file for all who name it, and never another's" $ forAll ((,) <$> anyLlm <*> anyLlm) $ \(a, b) ->
            (modelPathOf a.llm_model == modelPathOf b.llm_model) === (a.llm_model.model_sha256 == b.llm_model.model_sha256)
        , testProperty "no word of a declaration that is taken becomes another argument or line of the unit" $ forAll validLlm $ \l ->
            (length (Text.words (Text.unwords (serveArguments l))) === length (serveArguments l) .&&. not (Text.any (`elem` ("\"'\\$" :: String)) (Text.unwords (serveArguments l))))
        , testCase "why the service ended is said, and that it went over its memory" $ do
            let show_ a s r = ["Result=" <> r, "ActiveState=" <> a, "SubState=" <> s]
            assertEqual "" Nothing (unitTrouble declared (show_ "active" "running" "success"))
            assertEqual "still starting" Nothing (unitTrouble declared (show_ "activating" "start" "success"))
            forM_ [("activating", "auto-restart"), ("failed", "failed")] $ \(a, s) -> do
                assertBool "memory" (maybe False ("over memory_mb, 4096 MiB" `Text.isInfixOf`) (unitTrouble declared (show_ a s "oom-kill")))
                assertBool "journal" (maybe False ("journalctl -u salmon-llm-main" `Text.isInfixOf`) (unitTrouble declared (show_ a s "exit-code")))
        , testCase "an invalid declaration is one node that throws" $ do
            let bad = declared{llm_threads = 0}
            assertEqual "" 1 (length (extensions bad))
            r <- try (mapM_ (.extension.up) (extensions bad)) :: IO (Either SomeException ())
            assertBool "" (isLeft r)
        , testCase "the check, over the real curl: keys, context, model, tool calls" checked
        , testProperty "the unit looks at the file it hands over, at every start, and says the path of the owner's" $ forAll validLlm $ \l ->
            [w | w <- Text.lines (dropIn l), "ExecStartPre=" `Text.isPrefixOf` w] === ["ExecStartPre=/bin/sh -c " <> Systemd.literalArg Llama.keyGuard <> " sh %d/api-keys " <> Text.pack l.llm_key_file]
        , testProperty "a file that is taken here is never one the unit refuses" $ forAll (listOf (frequency [(4, notKey), (4, anyKey), (1, elements [" ", "\t", "zq zq"])])) $ \ls ->
            let bytes = C8.unlines ls in not (isRight (usableKeys bytes)) || isJust (Llama.firstKey bytes)
        , testCaseSteps "the unit and its drop-in, by a real systemd: an empty file and blank lines answer nobody, a key answers its holder" $ \step ->
            withUserUnits $ \userUnits -> requireExecutable "python3" $ requireExecutable "curl" $ withFreshServicesNamed ["llm"] userUnits $ \names -> withTempDir $ \dir -> do
                port <- Warp.testWithApplication (pure (\_ respond -> respond (Wai.responseLBS HTTP.status200 [] ""))) pure
                let l = declared{llm_key_file = dir </> "keys", llm_listen = Listening "127.0.0.1" port Nothing}
                    cfg = unitConfig l
                    program = dir </> "llama-server"
                    -- the program is the stand-in, and what only the system's own systemd does is left out
                    service = (Systemd.config_service cfg){Systemd.service_user = "", Systemd.service_group = "", Systemd.service_execStart = Systemd.Start program (serveArguments l), Systemd.service_hardening = Systemd.noHardening}
                    kept w = any (`Text.isPrefixOf` w) ["[", "StartLimit", "RestartSec", "LoadCredential", "ExecStartPre"]
                    more = userUnits </> Text.unpack (head names) <> ".d"
                writeExecutable program (Text.unpack standInProgram)
                flip finally (removePathForcibly more) $
                    keyFileUnit step (head names) (dir </> "keys") port $ do
                        writeFile (userUnits </> Text.unpack (head names)) (Text.unpack (Systemd.render_config cfg{Systemd.config_scope = Systemd.User, Systemd.config_service = service}))
                        createDirectoryIfMissing True more
                        writeFile (more </> "salmon.conf") (Text.unpack (Text.unlines (filter kept (Text.lines (dropIn l)))))
        ]
  where
    sameAs got expected = either (const Nothing) Just got === expected

-- | What @llama-server@ was seen to do, of which: no key to ask for, it asks for none.
standIn :: [Text] -> Aeson.Value -> Wai.Application
standIn keys props req respond = case Wai.pathInfo req of
    ["health"] -> say HTTP.status200 (Aeson.object ["status" .= ("ok" :: Text)])
    _ | not (null keys), maybe True (`notElem` ["Bearer " <> Text.encodeUtf8 k | k <- keys]) (lookup "Authorization" (Wai.requestHeaders req)) -> say HTTP.status401 (Aeson.object ["error" .= ("Invalid API Key" :: Text)])
    ["props"] -> say HTTP.status200 props
    ["v1", "chat", "completions"] -> say HTTP.status400 (Aeson.object ["error" .= ("'messages' is required" :: Text)])
    _ -> say HTTP.status404 (Aeson.object [])
  where
    say st v = respond (Wai.responseLBS st [(HTTP.hContentType, "application/json")] (Aeson.encode v))

checked :: IO ()
checked = requireExecutable "curl" $ withTempDir $ \dir -> do
    let file = dir </> "key"
        write bytes = C8.writeFile file bytes >> setFileMode file 0o600
        props :: Text -> Int -> Bool -> Aeson.Value
        props name context tools =
            Aeson.object
                [ "model_alias" .= name
                , "total_slots" .= (1 :: Int)
                , "default_generation_settings" .= Aeson.object ["n_ctx" .= context]
                , "chat_template_caps" .= Aeson.object ["supports_tools" .= tools, "supports_tool_calls" .= tools]
                ]
        against keys p l = Warp.testWithApplication (pure (standIn keys p)) $ \port -> llmCheck l{llm_key_file = file, llm_listen = Listening "127.0.0.1" port Nothing}
        fails what word verdict = case verdict of
            Failure t | word `Text.isInfixOf` t, not ("zq" `Text.isInfixOf` t) -> pure ()
            other -> assertFailure (what <> ": " <> show other)
        good = props "small" 16384 True
    write "# mine\n\nzq-first\nzq-second\n"
    assertEqual "as declared" Success =<< against ["zq-first", "zq-second"] good declared
    fails "a server that asks for no key" "without a key" =<< against [] good declared
    fails "another key" "refuses" =<< against ["other"] good declared
    fails "another context" "8192" =<< against ["zq-first"] (props "small" 8192 True) declared
    fails "another model" "another model" =<< against ["zq-first"] (props "big" 16384 True) declared
    fails "no tool calls" "no tool calls" =<< against ["zq-first"] (props "small" 16384 False) declared
    assertEqual "none wanted" Success =<< against ["zq-first"] (props "small" 16384 False) declared{llm_tools = False}
    write "# nothing\n\n"
    fails "a file without a key" "no key" =<< against [] good declared
    write "zq-first\n" >> setFileMode file 0o644
    fails "a file open to all" "chmod 600" =<< against ["zq-first"] good declared
    setFileMode file 0o600
    fails "nobody there" "not listening" =<< llmCheck declared{llm_key_file = file, llm_listen = Listening "127.0.0.1" 1 Nothing}

-------------------------------------------------------------------------------

anyAddress :: Gen (Int, Int, Int, Int)
anyAddress = (,,,) <$> oneof [elements [10, 100, 127, 172, 192, 0, 169], byte] <*> oneof [elements [15, 16, 31, 32, 63, 64, 127, 128, 167, 168, 169], byte] <*> byte <*> byte
  where
    byte = choose (0, 255)

dotted :: (Int, Int, Int, Int) -> Text
dotted (a, b, c, d) = Text.intercalate "." (map (Text.pack . show) [a, b, c, d])

anyKey, notKey :: Gen C8.ByteString
anyKey = (\c cs -> C8.pack ("zq" <> (c : cs))) <$> plainChar <*> vectorOf 14 plainChar
  where
    plainChar = elements (['a' .. 'z'] <> ['A' .. 'Z'] <> ['0' .. '9'] <> "-_+/=#")
notKey = oneof [pure "", C8.pack . ('#' :) <$> listOf (elements "abc 123")]

anyLlm :: Gen Llm
anyLlm = do
    name <- anyWord
    model <- Model <$> anyWord <*> (("https://models.example.org/" <>) <$> anyWord) <*> (Text.replicate 64 <$> elements ["a", "b", "0"]) <*> oneof [pure Nothing, Just <$> anyWord]
    address <- frequency [(2, pure "127.0.0.1"), (1, pure "::1"), (2, dotted <$> anyAddress)]
    tls <- oneof [pure Nothing, pure (Just (Tls "llm.internal.example" "/etc/tls/llm.crt" "/etc/tls/llm.key"))]
    port <- choose (1000, 65535)
    context <- (* 256) <$> choose (1, 600)
    Llm name testedRelease model (Listening address port tls) "/etc/salmon-llm/main.key"
        <$> choose (200, 90000)
        <*> choose (0, 64)
        <*> pure context
        <*> choose (1, 8)
        <*> choose (0, 9000)
        <*> elements [Nothing, Just True, Just False]
        <*> elements [True, False]

validLlm :: Gen Llm
validLlm = anyLlm `suchThat` (null . llmProblems)

anyWord :: Gen Text
anyWord = Text.pack <$> listOf1 (elements "abcxyz")
