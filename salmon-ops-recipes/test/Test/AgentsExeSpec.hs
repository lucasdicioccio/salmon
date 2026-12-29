{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Layer 0 coverage for "SreBox.AgentsExe": the declaration's JSON and
refusals, what is rendered, and that no key is in anything but the key file.
Nothing here runs a program. (The run on a machine is in the module notes.)
-}
module Test.AgentsExeSpec (tests) where

import Control.Exception (SomeException, try)
import Control.Monad (forM_, unless)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString.Char8 as C8
import qualified Data.ByteString.Lazy as LByteString
import Data.Either (isLeft)
import Data.Functor.Identity (runIdentity)
import Data.List (nub, sort, (\\))
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import System.Directory (createDirectoryIfMissing, removePathForcibly)
import System.Environment (getEnvironment)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.Posix.Files (setFileMode)
import System.Process (CreateProcess (env), proc, readCreateProcessWithExitCode)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)
import Test.Tasty.QuickCheck (Gen, (.&&.), choose, counterexample, elements, forAll, ioProperty, listOf, listOf1, oneof, property, suchThat, testProperty, vectorOf, (===))

import Salmon.Builtin.Extension
import qualified Salmon.Builtin.Nodes.Filesystem as FS
import qualified Salmon.Builtin.Nodes.SecretDelivery as SecretDelivery
import qualified Salmon.Builtin.Nodes.Ssh as Ssh
import qualified Salmon.Builtin.Nodes.Systemd as Systemd
import Salmon.Op.Actions (Act (..))
import qualified Salmon.Op.Dag as Dag
import Salmon.Op.Eval (expand)
import Salmon.Reporter (silent)
import SreBox.AgentsExe
import qualified SreBox.AgentsExe.Sessions as Sessions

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
        , agents_sessions = Nothing
        }

chat :: Agent
chat = Agent "chat" "answers" ["You answer."] "main" "big-model" (Just (Compaction "small" "small-model" 400000 Nothing)) Nothing Nothing Nothing

-- | 'declared' with an image of each kind, one of them used.
withSessions :: Agents
withSessions = declared{agents_agents = [chat, chat{agent_slug = "shell", agent_image = Just "workbench", agent_compaction = Nothing}], agents_sessions = Just sessions}

sessions :: Sessions
sessions = Sessions [Image "workbench" (Just "FROM docker.io/library/ubuntu:24.04\nRUN apt-get update\n") Nothing Nothing, Image "small" Nothing Nothing (Just "docker.io/library/alpine:3.20")] 3 1024 1.5 5000 ["10.0.0.5:8000"]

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
            forM_ ["{\"file\":\"/a\",\"value\":\"x\"}", "{\"value\":\"x\"}", "{}", "\"x\"", "{\"file\":\"/a\",\"openbao\":{\"credential\":\"/c\",\"path\":\"a\"}}", "{\"openbao\":{\"credential\":\"/c\"}}", "{\"openbao\":{\"credential\":\"/c\",\"path\":\"a\",\"token\":\"x\"}}"] $ \s ->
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
        , testCase "a key of an OpenBao store is asked for where agents-exe runs, and its field is \"value\" unless said" $ do
            let source = FromOpenBao (BaoSecret "/etc/openbao/clients/agents-exe.json" "agents-exe/main" "value")
                key = Key "main" source
                with s = declared{agents_keys = [Key "main" s, Key "small-key" (FromFile "/keys/small")]}
            assertEqual "" (Right source) (Aeson.eitherDecode "{\"openbao\":{\"credential\":\"/etc/openbao/clients/agents-exe.json\",\"path\":\"agents-exe/main\"}}")
            let (ops, there) = sendKey silent (Ssh.ClientOpts Nothing Nothing []) (Ssh.Remote "op" "server") SecretDelivery.WithSudo declared key
            assertEqual "" (0, key) (length ops, there)
            assertEqual "" [] (agentsProblems (with source))
            forM_ [BaoSecret "clients/a.json" "a" "value", BaoSecret "/c.json" "a/../b" "value", BaoSecret "/c.json" "a/*" "value", BaoSecret "/c.json" "a" ""] $ \s ->
                assertBool (show s) (not (null (agentsProblems (with (FromOpenBao s)))))
        , testCase "an endpoint without a key says so with an empty name" $ do
            let open' = declared{agents_endpoints = [e{endpoint_key = Nothing} | e <- declared.agents_endpoints]}
                named slug v = case v of
                    Aeson.Object o | Just (Aeson.Object g) <- KeyMap.lookup slug o -> KeyMap.lookup "key" g
                    _ -> Nothing
            assertEqual "" [Just "", Just ""] [named slug (paramsValue open') | slug <- ["chat", "chat-summarizer"]]
        , testCase "without sessions, everything is rendered as before there were any" $ do
            assertEqual "" "MgBLHuIIBlGn" (FS.hashBytes (Text.encodeUtf8 (Text.unlines (publicText declared : rendered declared))))
            assertBool "" (not ("sessions" `C8.isInfixOf` LByteString.toStrict (Aeson.encode declared)))
            assertEqual "an agent without an image, beside one with" (templateOf chat) (templateOf (withSessions.agents_agents !! 0))
        , testCase "an agent with an image has a tool and a container for it" $ do
            assertEqual "" [] (agentsProblems withSessions)
            let shell = withSessions.agents_agents !! 1
                field path v = foldl (\x k -> x >>= \case_ -> case case_ of Aeson.Object o -> KeyMap.lookup k o; _ -> Nothing) (Just v) path
                params = paramsValue withSessions
            assertBool "" (all (`elem` Text.lines (templateOf shell)) ["  bashToolboxes: [$a.tool({path: $v.tool})],", "  sessionSandbox: $v.sandbox,"])
            assertEqual "" (Just "localhost/salmon/workbench:latest") (field ["shell", "sandbox", "image"] params)
            assertEqual "" (Just "private") (field ["shell", "sandbox", "net"] params)
            assertEqual "nothing of the machine is asked for" Nothing (field ["shell", "sandbox", "mounts"] params)
            assertEqual "" (Just (Aeson.Number 1024)) (field ["shell", "sandbox", "resources", "memoryMb"] params)
            assertEqual "" Nothing (field ["chat", "sandbox"] params)
            assertEqual "" ["--session-sandbox", "podman", "--session-sandbox-images", "localhost/salmon/*", "--session-sandbox-max-running", "3", "--session-sandbox-host-id", "agents-exe"] (serveArguments withSessions \\ serveArguments (withSessions{agents_sessions = Nothing}))
            assertEqual "a pulled image is one built from nothing else" "FROM docker.io/library/alpine:3.20\n" (Sessions.containerfileOf (sessions.sessions_images !! 1))
        , testCase "the account connects to no private network and no other address of the machine" $ do
            let ls = map Text.strip (Text.lines (guardTable withSessions))
                at t = maybe (error (Text.unpack t)) id (lookup t (zip ls [0 :: Int ..]))
            assertBool "the port stays closed" ("tcp dport 8377 reject with tcp reset" `elem` ls)
            assertBool "only that account" ("meta skuid \"agents-exe\" jump account" `elem` ls)
            assertBool "what is named comes before what is refused" (at "ip daddr 10.0.0.5 tcp dport 8000 accept" < at "fib daddr type local reject")
            assertBool "" (any ("169.254.0.0/16" `Text.isInfixOf`) ls)
        , testCase "the unit reads what the account needs, and no image" $ do
            let own = Sessions.accountDropIn (Sessions.Account "agents-exe" "/var/lib/agents-exe") 990
            assertBool "" (all (`elem` Text.lines own) ["After=user@990.service", "Environment=XDG_RUNTIME_DIR=/run/user/990", "ReadWritePaths=/run/user/990"])
            assertBool "it can enter its containers" ("ExecStart=/usr/bin/systemd-run --user --scope --quiet --collect -- /usr/local/lib/agents-exe/agents-exe" `Text.isInfixOf` Systemd.render_config (unitConfig withSessions))
            assertBool "the hardening is the same" (all (`elem` Text.lines (Systemd.render_config (unitConfig withSessions))) ["ProtectSystem=strict", "ReadWritePaths=/var/lib/agents-exe", "PrivateTmp=yes"])
            let other = withSessions{agents_sessions = Just sessions{sessions_images = [i{image_build = ("FROM x.org/y:1\n" <$ i.image_build)} | i <- sessions.sessions_images]}}
                said a = Map.fromList [(show act.extension.ref, (act.shorthand, act.extension.help, act.extension.notes)) | act <- extensions a]
                changed = [Text.pack (show name) | (k, v@(name, _, _)) <- Map.toList (said other), Map.lookup k (said withSessions) /= Just v]
            assertEqual "another containerfile is another image and nothing else" 1 (length changed)
            assertEqual "" (Map.keys (said withSessions)) (Map.keys (said other))
        , testCase "sessions that cannot work are refused" $ do
            let bad what f = assertBool what (not (null (agentsProblems withSessions{agents_sessions = Just (f sessions)})))
                image i = \s -> s{sessions_images = i : s.sessions_images}
            bad "no image" (\s -> s{sessions_images = []})
            bad "an image that is not there" (\s -> s{sessions_images = drop 1 s.sessions_images})
            bad "an image twice" (image (Image "small" Nothing Nothing (Just "docker.io/library/alpine:3.20")))
            bad "neither built nor pulled" (image (Image "x" Nothing Nothing Nothing))
            bad "both" (image (Image "x" (Just "FROM a.b/c:1") Nothing (Just "a.b/c:1")))
            bad "a containerfile that was not read" (image (Image "x" Nothing (Just "/x") Nothing))
            bad "a name that is another tag" (image (Image "x:y" (Just "FROM a.b/c:1") Nothing Nothing))
            forM_ ["alpine:3", "library/alpine:3", "docker.io/library/alpine", "docker.io/a:1\nRUN x", "docker.io/", ""] $ \p -> bad (Text.unpack p) (image (Image "x" Nothing Nothing (Just p)))
            forM_ ["10.0.0.5", "10.0.0.5:0", "10.0.0.256:80", "10.0.0.5:80 accept", "llm:80", "10.0.0:80", "0.0.0.0/0:80"] $ \p -> bad (Text.unpack p) (\s -> s{sessions_reach = [p]})
            bad "nothing at once" (\s -> s{sessions_running = 0})
            bad "no memory" (\s -> s{sessions_memory_mb = 1})
            bad "no processor" (\s -> s{sessions_cpus = 0})
            bad "no disk" (\s -> s{sessions_disk_mb = 0})
            assertBool "an image without sessions" (not (null (agentsProblems withSessions{agents_sessions = Nothing})))
        , testProperty "a new range of subordinate ids is nobody else's" $ forAll (listOf ((,) <$> choose (0, 2000000) <*> choose (1, 200000))) $ \ranges ->
            let (from, to) = Sessions.freeRange [Text.unlines (["root:x:y", "# a comment"] <> [Text.intercalate ":" ["u", Text.pack (show f), Text.pack (show n)] | (f, n) <- ranges :: [(Int, Int)]])]
             in counterexample (show (from, to)) (to - from === 65535) .&&. property (from >= 100000 && and [f + n <= from || f > to | (f, n) <- ranges])
        , testCase "the tool runs a script in a container only, and says how it ended" $ withTempDir $ \dir -> do
            let file = dir </> "bash"
            C8.writeFile file (Text.encodeUtf8 Sessions.toolScript)
            (code, _, _) <- readCreateProcessWithExitCode (proc "sh" [file, "run"]) "echo here"
            assertEqual "on the machine itself" (ExitFailure 1) code
            outer <- getEnvironment
            let inside script = readCreateProcessWithExitCode (proc "sh" [file, "run"]){env = Just ([("AGENT_SANDBOX", "1"), ("AGENT_SANDBOX_WORKDIR", dir)] <> outer)} script
            assertEqual "" (ExitSuccess, "one\ntwo\n\n[exit code: 3]\n", "") =<< inside "echo one; echo two >&2; exit 3"
            (_, described, _) <- readCreateProcessWithExitCode (proc "sh" [file, "describe"]) ""
            assertBool "" (maybe False (const True) (Aeson.decodeStrict (C8.pack described) :: Maybe Aeson.Value))
        , testCase "over the limit, the oldest of agents-exe's goes first, and nothing of anybody else's" $ withTempDir $ \dir -> do
            let mine = "agents-exe"
                s1 = snapshotOf 'a'
                s2 = snapshotOf 'b'
            -- session a has an older snapshot and a newer, b one older than both
            aStore dir [Stored (s1 1) 200 mine 3 False, Stored (s1 2) 300 mine 3 False, Stored (s2 1) 100 mine 3 False, Stored "localhost/salmon/workbench:latest" 1 "" 5 False, Stored "localhost/agents-exe/own:latest" 1 mine 1 False] [Stored (containerOf 'c') 50 mine 3 False]
            let step limit = trim dir limit
            assertEqual "under the limit" [] =<< step 14
            assertEqual "the older of a session's two, though another's is older" [s1 1] =<< step 11
            assertEqual "then by age: a container, a snapshot" (sort [containerOf 'c', s2 1]) . sort =<< step 5
            -- an image Podman knows and the disk does not: nothing is known, so nothing goes
            aStore dir [Stored (s1 1) 200 mine 3 False, Stored "localhost/salmon/workbench:latest" 1 "" 5 False] []
            removePathForcibly (dir </> "home/.local/share/containers/storage/localhost+salmon+workbench+latest")
            assertBool "" . (/= ExitSuccess) . fst =<< runTrim dir 0
            assertEqual "" "" =<< readFile (dir </> "removed")
        , testProperty "what the limit removes carries agents-exe's label and name, and is not in use" $ forAll (listOf1 anyStored) $ \made -> ioProperty $ withTempDir $ \dir -> do
            let things = Map.elems (Map.fromList [(t.stored_name, t) | t <- made])
                (containers, images_) = span' (("agents-" `Text.isPrefixOf`) . (.stored_name)) things
            aStore dir images_ containers
            gone <- trim dir 0
            let provable :: Stored -> Bool
                provable t = t.stored_label == "agents-exe" && not t.stored_used && t.stored_name `elem` ([snapshotOf c n | c <- "abc", n <- [1 .. 9]] <> map containerOf "abc")
            pure (sort gone === sort [t.stored_name | t <- things, provable t])
        , testProperty "a declaration survives its JSON" $ forAll anyAgents $ \a -> Aeson.decode (Aeson.encode a) === Just a
        , testProperty "where a key comes from changes no node, no file and no argument" $ forAll anyAgents $ \a ->
            let sent = a{agents_keys = [k{key_from = FromFile "/keys/x"} | k <- a.agents_keys]}
             in (publicText a, rendered a) === (publicText sent, rendered sent)
        , testCase "a key of Google's is asked for where agents-exe runs: nothing is sent" $ do
            let key = Key "main" (FromGoogle (GoogleSecret "made-up-project" "llm-main" "latest" Nothing Nothing))
                (ops, there) = sendKey silent (Ssh.ClientOpts Nothing Nothing []) (Ssh.Remote "op" "server") SecretDelivery.WithSudo declared key
            assertEqual "" (0, key) (length ops, there)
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

-- | An image or a container of a store that is a directory: a name, its time, its label, its size in MB, whether it is used.
data Stored = Stored {stored_name :: Text, stored_at :: Int, stored_label :: Text, stored_mb :: Int, stored_used :: Bool}
    deriving (Show)

uuidOf :: Char -> Text
uuidOf c = Text.intercalate "-" [Text.replicate n (Text.singleton c) | n <- [8, 4, 4, 4, 12]]

snapshotOf :: Char -> Int -> Text
snapshotOf c n = "localhost/agents-exe/" <> uuidOf c <> ":snap_" <> Text.replicate 12 (Text.pack (show n))

containerOf :: Char -> Text
containerOf c = "agents-" <> uuidOf c

anyStored :: Gen Stored
anyStored =
    Stored
        <$> oneof [snapshotOf <$> elements "abc" <*> choose (1, 9), containerOf <$> elements "abc", elements ["localhost/salmon/x:latest", "localhost/agents-exe/own:latest", "docker.io/library/alpine:3", "agents-probe-x", "agents-db", "localhost/agents-exe/" <> uuidOf 'a' <> ":mine", "x/" <> snapshotOf 'a' 1]]
        <*> choose (1, 1000)
        <*> elements ["agents-exe", "agents-exe", "other", ""]
        <*> choose (1, 2)
        <*> elements [False, False, True]

span' :: (a -> Bool) -> [a] -> ([a], [a])
span' p xs = (filter p xs, filter (not . p) xs)

-- | A store and a @podman@ that answers from it.
aStore :: FilePath -> [Stored] -> [Stored] -> IO ()
aStore dir images_ containers = do
    let store = dir </> "home/.local/share/containers/storage"
    forM_ ["bin", "image", "container"] $ \d -> createDirectoryIfMissing True (dir </> d)
    createDirectoryIfMissing True store
    forM_ ([("image", t) | t <- images_] <> [("container", t) | t <- containers]) $ \(kind, t) -> do
        let key = Text.unpack (Text.replace ":" "+" (Text.replace "/" "+" t.stored_name))
        createDirectoryIfMissing True (store </> key)
        C8.writeFile (store </> key </> "data") (C8.replicate (t.stored_mb * 1024 * 1024) 'x')
        writeFile (dir </> kind </> key) (unwords [Text.unpack t.stored_name, show t.stored_at, "label=agents-exe.host=" <> Text.unpack t.stored_label, show t.stored_used] <> "\n")
    writeFile (dir </> "bin/podman") . unlines $
        [ "#!/bin/sh"
        , "D=" <> dir
        , "key() { printf %s \"$1\" | tr /: ++; }"
        , "all() { cat \"$D/$1\"/* 2>/dev/null; }"
        , "case \"$1 $2\" in"
        , "'images --format') all image | while read -r n _; do echo \"$n $(key \"$n\")\"; done ;;"
        , "'images --filter') all image | while read -r n _ l _; do [ \"$l\" = \"$3\" ] && echo \"$n\"; done; true ;;"
        , "'ps -a') all container | while read -r n _ l _; do [ \"$l\" = \"$4\" ] && echo \"$n\"; done; true ;;"
        , "'image inspect') case \"$4\" in"
        , "    *Created*) read -r _ at _ < \"$D/image/$(key \"$5\")\"; echo \"$at\" ;;"
        , "    *) shift 4; for id; do echo \"$HOME/.local/share/containers/storage/$id:\"; done ;;"
        , "    esac ;;"
        , "'container inspect') read -r _ at _ < \"$D/container/$(key \"$5\")\"; echo \"$at\" ;;"
        , "'image rm'|'container rm') f=\"$D/$1/$(key \"$3\")\"; read -r _ _ _ used < \"$f\"; [ \"$used\" = False ] || exit 2"
        , "    echo \"$3\" >> \"$D/removed\"; rm -r \"$f\" \"$HOME/.local/share/containers/storage/$(key \"$3\")\" ;;"
        , "'unshare '*) shift; exec \"$@\" ;;"
        , "*) echo \"unexpected: $*\" >&2; exit 1 ;;"
        , "esac"
        ]
    setFileMode (dir </> "bin/podman") 0o755

-- | What a run of the script with this limit in MB removes.
trim :: FilePath -> Int -> IO [Text]
trim dir limit = do
    (code, said) <- runTrim dir limit
    unless (code == ExitSuccess) $ assertFailure said
    map Text.pack . lines <$> readFile (dir </> "removed")

runTrim :: FilePath -> Int -> IO (ExitCode, String)
runTrim dir limit = do
    writeFile (dir </> "removed") ""
    writeFile (dir </> "trim") (Text.unpack (Sessions.trimScript (Sessions.Account "agents-exe" (dir </> "home")) sessions{sessions_disk_mb = limit}))
    outer <- getEnvironment
    let path = maybe "" id (lookup "PATH" outer)
    (code, out, err) <- readCreateProcessWithExitCode (proc "sh" [dir </> "trim"]){env = Just (("PATH", dir </> "bin" <> ":" <> path) : filter ((/= "PATH") . fst) outer)} ""
    pure (code, out <> err)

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
    agents <- mapM (\s -> Agent s <$> anyText <*> listOf anyText <*> elements names <*> (("m" <>) <$> anyWord) <*> oneof [pure Nothing, fmap Just (Compaction <$> elements names <*> anyWord <*> choose (1, 1000000) <*> oneof [pure Nothing, Just <$> anyText])] <*> pure Nothing <*> pure Nothing <*> pure Nothing) (take 4 slugs)
    containers <- oneof [pure Nothing, Just <$> anySessions]
    sources <- mapM (\k -> elements [FromFile ("/keys/" <> Text.unpack k), FromOpenBao (BaoSecret "/etc/openbao/clients/agents-exe.json" ("agents-exe/" <> k) "value"), FromGoogle (GoogleSecret "made-up-project" k "latest" Nothing Nothing), FromGoogle (GoogleSecret "made-up-project" k "3" (Just "/etc/google.json") (Just "serviceAccount:agents@made-up-project.iam.gserviceaccount.com"))]) keys
    let imaged g = g{agent_image = (\s -> (s.sessions_images !! 0).image_name) <$> containers}
    pure declared{agents_sessions = containers, agents_keys = [Key k source | (k, source) <- zip keys sources], agents_endpoints = endpoints, agents_agents = map imaged agents}

anySessions :: Gen Sessions
anySessions = do
    names <- nub <$> listOf1 anyWord
    made <- mapM (\n -> oneof [(\t -> Image n (Just ("FROM x.org/y:1\n" <> t)) Nothing Nothing) <$> anyText, pure (Image n Nothing Nothing (Just "x.org/y:1"))]) (take 3 names)
    Sessions made <$> choose (1, 9) <*> choose (64, 9000) <*> elements [0.5, 1, 2.25] <*> choose (100, 90000) <*> pure []
