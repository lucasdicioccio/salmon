{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Layer 0 coverage for "SreBox.AgentsExe": the declaration's JSON and
refusals, what is rendered, and that no key is in anything but the key file.
Nothing here runs a program. (The run on a machine is in the module notes.)
-}
module Test.AgentsExeSpec (tests) where

import Control.Exception (SomeException, try)
import Control.Monad (forM_)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString.Char8 as C8
import qualified Data.ByteString.Lazy as LByteString
import Data.Either (isLeft)
import Data.Functor.Identity (runIdentity)
import Data.List (nub)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import System.FilePath ((</>))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)
import Test.Tasty.QuickCheck (Gen, choose, counterexample, elements, forAll, ioProperty, listOf, listOf1, oneof, property, suchThat, testProperty, vectorOf, (===))

import Salmon.Builtin.Extension
import qualified Salmon.Builtin.Nodes.SecretDelivery as SecretDelivery
import qualified Salmon.Builtin.Nodes.Ssh as Ssh
import qualified Salmon.Builtin.Nodes.Systemd as Systemd
import Salmon.Op.Actions (Act (..))
import qualified Salmon.Op.Dag as Dag
import Salmon.Op.Eval (expand)
import Salmon.Reporter (silent)
import SreBox.AgentsExe

import Test.Harness (withTempDir)

declared :: Agents
declared =
    Agents
        { agents_name = "agents-exe"
        , agents_url = "https://agents.proj.example.org"
        , agents_binary = "/tmp/agents-exe"
        , agents_port = 8377
        , agents_proxy_group = "www-data"
        , agents_endpoints = [Endpoint "main" "https://llm.example.org/v1" (Just "main") Nothing, Endpoint "small" "https://small.example.net/v1" (Just "small-key") (Just "MistralV1")]
        , agents_keys = [Key "main" (FromFile "/keys/main"), Key "small-key" (FromFile "/keys/small")]
        , agents_agents = [chat]
        }

chat :: Agent
chat = Agent "chat" "answers" ["You answer."] "main" "big-model" (Just (Compaction "small" "small-model" 400000 Nothing)) Nothing Nothing

-- | The notes, help and refs of the whole graph.
publicText :: Agents -> Text
publicText a = Text.pack (show [(show act.shorthand, act.extension.help, act.extension.notes, show act.extension.ref) | act <- extensions a])

extensions :: Agents -> [Act Extension]
extensions = Map.elems . Dag.dagNodes . Dag.foldDag Dag.sameRepresentative . runIdentity . expand . agentsOp silent

rendered :: Agents -> [Text]
rendered a =
    [Text.decodeUtf8 (LByteString.toStrict (Aeson.encode (paramsValue a))), guardTable a, Systemd.render_config (unitConfig a), dropIn a, frontSocketUnit a, frontServiceUnit a, Text.unwords (serveArguments a)]
        <> concat [[templateOf g, summarizerTemplate g] | g <- a.agents_agents]

tests :: TestTree
tests =
    testGroup
        "AgentsExe"
        [ testCase "a short declaration has the defaults, and is written back as it was read" $ do
            let short = "{\"url\":\"https://agents.proj.example.org\",\"binary\":\"/tmp/agents-exe\",\"endpoints\":[{\"name\":\"main\",\"url\":\"https://llm.example.org/v1\",\"key\":\"main\"}],\"keys\":[{\"id\":\"main\",\"from\":{\"file\":\"/keys/main\"}}],\"agents\":[{\"slug\":\"chat\",\"announce\":\"answers\",\"prompt\":[\"You answer.\"],\"endpoint\":\"main\",\"model\":\"big-model\"}]}"
            case Aeson.eitherDecode short of
                Left e -> assertFailure e
                Right a -> do
                    assertEqual "" ("agents-exe", 8377, "www-data") (a.agents_name, a.agents_port, a.agents_proxy_group)
                    assertEqual "" [] (agentsProblems a)
                    assertEqual "" (Just a) (Aeson.decode (Aeson.encode a))
            forM_ ["{\"file\":\"/a\",\"value\":\"x\"}", "{\"value\":\"x\"}", "{}", "\"x\""] $ \s ->
                assertBool (show s) (isLeft (Aeson.eitherDecode s :: Either String KeySource))
            assertBool "an unknown field" (isLeft (Aeson.eitherDecode "{\"url\":\"https://a.b\",\"api_key\":\"x\"}" :: Either String Agents))
        , testCase "what cannot work, or would show a key, is refused" $ do
            assertEqual "" [] (agentsProblems declared)
            let bad what f = assertBool what (not (null (agentsProblems (f declared))))
                endpoint f = \a -> a{agents_endpoints = map f a.agents_endpoints}
                agent f = \a -> a{agents_agents = map f a.agents_agents}
            bad "an account of the machine's" (\a -> a{agents_name = "root"})
            bad "a unit's specifier" (\a -> a{agents_name = "agents-%i"})
            bad "http" (\a -> a{agents_url = "http://agents.example.org"})
            bad "a path" (\a -> a{agents_url = "https://agents.example.org/x"})
            bad "a low port" (\a -> a{agents_port = 443})
            bad "a port the kernel hands out" (\a -> a{agents_port = 40000})
            bad "no agent" (\a -> a{agents_agents = []})
            bad "an agent twice" (\a -> a{agents_agents = [chat, chat]})
            bad "an agent named as another's summarizer" (\a -> a{agents_agents = [chat, chat{agent_slug = "chat-summarizer", agent_compaction = Nothing}]})
            bad "an endpoint that is not there" (agent (\g -> g{agent_endpoint = "none"}))
            bad "a summarizer's endpoint that is not there" (agent (\g -> g{agent_compaction = Just (Compaction "none" "m" 1 Nothing)}))
            bad "a slug that ends the string it is in" (agent (\g -> g{agent_slug = "a\", x: \""}))
            bad "a key that is not there" (\a -> a{agents_keys = []})
            bad "a login in an address" (endpoint (\e -> e{endpoint_url = "https://me:secret@llm.example.org/v1"}))
            bad "a key in an address" (endpoint (\e -> e{endpoint_url = "https://llm.example.org/v1?api_key=secret"}))
            bad "a key in the clear" (endpoint (\e -> e{endpoint_url = "http://llm.example.org/v1"}))
            bad "a flavor nobody knows" (endpoint (\e -> e{endpoint_flavor = Just "other"}))
            bad "a template that was not read" (agent (\g -> g{agent_template_file = Just "/x"}))
            assertEqual "a service of this machine" [] (agentsProblems (endpoint (\e -> e{endpoint_url = "http://127.0.0.1:8000/v1"}) declared))
        , testCase "a compaction is another agent, with the second endpoint and key" $ do
            let field path v = foldl (\x k -> x >>= \case_ -> case case_ of Aeson.Object o -> KeyMap.lookup k o; _ -> Nothing) (Just v) path
                params = paramsValue declared
            assertEqual "" (Just "main") (field ["chat", "key"] params)
            assertEqual "" (Just "small-key") (field ["chat-summarizer", "key"] params)
            assertEqual "" (Just "https://small.example.net/v1") (field ["chat-summarizer", "url"] params)
            assertEqual "" (Just "MistralV1") (field ["chat-summarizer", "flavor"] params)
            assertEqual "" (Just "chat-summarizer") (field ["chat", "compaction", "summarizer"] params)
            assertEqual "" (Just (Aeson.Number 400000)) (field ["chat", "compaction", "trigger", "contextBytes"] params)
            assertBool "" ("compaction: $v.compaction" `Text.isInfixOf` templateOf chat)
            assertBool "none was asked for" (not ("compaction" `Text.isInfixOf` templateOf chat{agent_compaction = Nothing}))
        , testCase "nothing starts without the guard, and the hardening leaves rootless podman alone" $ do
            let unit = Systemd.render_config (unitConfig declared) <> dropIn declared
                has t = assertBool (Text.unpack t) (t `elem` Text.lines unit)
                hasNot t = assertBool (Text.unpack t) (not (t `Text.isInfixOf` unit))
            mapM_ has ["ExecStartPre=+/usr/sbin/nft -f /etc/agents-exe/guard.nft", "User=agents-exe", "UMask=0077", "ProtectSystem=strict", "InaccessiblePaths=-/home -/root", "PrivateTmp=yes", "ReadWritePaths=/var/lib/agents-exe", "RuntimeDirectoryMode=0700"]
            mapM_ hasNot ["ProtectHome", "NoNewPrivileges", "RestrictNamespaces", "PrivateDevices", "ProtectKernelTunables", "ProtectControlGroups", "CapabilityBoundingSet", "SystemCallFilter", "RestrictSUIDSGID"]
            assertBool "" ("tcp dport 8377 reject with tcp reset" `Text.isInfixOf` guardTable declared)
            assertBool "the proxy's socket" (all (`elem` Text.lines (frontSocketUnit declared)) ["SocketGroup=www-data", "SocketMode=0660", "ListenStream=/run/agents-exe-front.sock"])
            assertEqual "loopback, and the page's own origin" ["--bind", "127.0.0.1", "--port", "8377", "--cors-origin", "https://agents.proj.example.org"] (drop 11 (serveArguments declared))
        , testCase "the sessions and their directory stay after run down" $
            assertEqual "" [["kept by run down, with the sessions"]] [filter ("kept" `Text.isPrefixOf`) act.extension.notes | act <- extensions declared, "/var/lib/agents-exe " `Text.isInfixOf` act.extension.help]
        , testCase "an invalid declaration is one node that says why" $
            assertEqual "" 1 (length (extensions declared{agents_agents = []}))
        , testCase "a key goes to a file of root's on the other machine, by name only" $ do
            let (ops, there) = sendKey silent (Ssh.ClientOpts Nothing Nothing []) (Ssh.Remote "op" "server") SecretDelivery.WithSudo declared (Key "main" (FromFile "/keys/main"))
            assertEqual "" (1, Key "main" (FromFile "/var/lib/salmon-agents/agents-exe/keys/main")) (length ops, there)
        , testProperty "a declaration survives its JSON" $ forAll anyAgents $ \a -> Aeson.decode (Aeson.encode a) === Just a
        , testProperty "a prompt is a value: it changes the parameters and no template" $ forAll anyAgents $ \a ->
            let other = a{agents_agents = [g{agent_prompt = ["x"], agent_model = "y", agent_announce = "z"} | g <- a.agents_agents]}
             in map templateOf a.agents_agents === map templateOf other.agents_agents
        , testProperty "keys are in the key file and in nothing that is rendered or said" $ forAll ((,) <$> anyAgents <*> vectorOf 2 anyKey) $ \(a, secrets) -> ioProperty $ withTempDir $ \dir -> do
            let files = [dir </> "k" <> show n | n <- [0 .. length a.agents_keys - 1]]
                keyed = a{agents_keys = [k{key_from = FromFile f} | (k, f) <- zip a.agents_keys files]}
                given = zip files (cycle secrets)
            forM_ given $ \(f, s) -> C8.writeFile f (s <> "\n")
            got <- mapM (readKey . (.key_from)) keyed.agents_keys
            let text = Text.concat (publicText keyed : Text.decodeUtf8 (LByteString.toStrict (Aeson.encode keyed)) : rendered keyed)
                file = keyFileBytes [(k.key_id, s) | (k, Right s) <- zip keyed.agents_keys got]
            pure . counterexample (Text.unpack text) $
                got == map (Right . snd) given
                    && all (\(_, s) -> not (Text.decodeUtf8 s `Text.isInfixOf` text) && s `C8.isInfixOf` file) given
        , testProperty "the key file is the one agents-exe reads: {keys: [{id, value}]}" $ forAll (listOf ((,) <$> anyWord <*> anyKey)) $ \keys ->
            Aeson.decodeStrict (keyFileBytes keys) === Just (Aeson.object ["keys" Aeson..= [Aeson.object ["id" Aeson..= i, "value" Aeson..= Text.decodeUtf8 v] | (i, v) <- keys]])
        , testCase "a file that holds no usable key is refused without a word of it" $ withTempDir $ \dir -> do
            forM_ ["", "\n", "zq1 zq2", "zq1\nzq2", "zq1\tzq2", "zq1\195\169"] $ \bytes -> do
                C8.writeFile (dir </> "key") bytes
                got <- readKey (FromFile (dir </> "key"))
                case got of
                    Right _ -> assertFailure (show bytes)
                    Left why -> assertBool (show why) (not ("zq" `Text.isInfixOf` why))
            missing <- readKey (FromFile (dir </> "nothing"))
            assertBool "" (isLeft missing)
        , testCase "the refusal's node throws" $ do
            let bad = declared{agents_agents = []}
            r <- try (mapM_ (.extension.up) (extensions bad)) :: IO (Either SomeException ())
            assertBool "" (isLeft r)
        ]

anyWord :: Gen Text
anyWord = Text.pack <$> ((:) <$> choose ('a', 'z') <*> (take 12 <$> listOf (elements (['a' .. 'z'] <> ['0' .. '9'] <> "-"))))

-- | Long enough to be in no other text by chance.
anyKey :: Gen C8.ByteString
anyKey = C8.pack <$> vectorOf 24 (elements (['A' .. 'Z'] <> ['0' .. '9'] <> "+_.~"))

anyText :: Gen Text
anyText = Text.pack <$> listOf (elements (['a' .. 'z'] <> " \"`$\\{}\n\233%"))

anyAgents :: Gen Agents
anyAgents = do
    keys <- nub <$> listOf1 anyWord
    names <- nub <$> listOf1 anyWord
    endpoints <- mapM (\n -> Endpoint n ("https://" <> n <> ".example.org/v1") <$> oneof [pure Nothing, Just <$> elements keys] <*> elements [Nothing, Just "ClaudeV1"]) names
    slugs <- (nub <$> listOf1 anyWord) `suchThat` all (not . Text.isSuffixOf "-summarizer")
    agents <- mapM (\s -> Agent s <$> anyText <*> listOf anyText <*> elements names <*> (("m" <>) <$> anyWord) <*> oneof [pure Nothing, fmap Just (Compaction <$> elements names <*> anyWord <*> choose (1, 1000000) <*> oneof [pure Nothing, Just <$> anyText])] <*> pure Nothing <*> pure Nothing) (take 4 slugs)
    pure declared{agents_keys = [Key k (FromFile ("/keys/" <> Text.unpack k)) | k <- keys], agents_endpoints = endpoints, agents_agents = agents}
