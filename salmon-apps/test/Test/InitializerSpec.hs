{- | @salmon-init-locally@, here and over ssh.

Layer 0: what the command line reads and the directive it prints, what each
machine is asked to do, in what order, and what a remote run does before it
sends anything.

Layer 2: one remote bootstrap of a fresh Ubuntu 24.04 (a throwaway container
of @test\/initializer-l2@, with an sshd and @sudo@ and nothing else), from a
second container that is the operator's machine. The keys are made for the
run, inside the containers. Needs, else skipped loudly (reported as passing):
@podman@, the image, and a __static__ build of the binary
(@SALMON_TEST_INITIALIZER_BIN@, else where
@salmon-guest-fixtures config build --static --target salmon-init-locally@
puts it).
-}
module Test.InitializerSpec (tests, staticBinary) where

import Control.Concurrent (threadDelay)
import Control.Exception (SomeException, bracket_, try)
import Control.Monad (forM_, unless, void)
import qualified Data.Aeson as Aeson
import qualified Data.ByteString.Lazy.Char8 as LChar8
import Data.Foldable (toList)
import Data.Functor.Identity (runIdentity)
import Data.Either (isLeft)
import Data.List (isInfixOf, nub, sort)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time.Clock.POSIX (getPOSIXTime)
import Options.Applicative (defaultPrefs, execParserPure, info, renderFailure)
import qualified Options.Applicative as Opt
import Options.Generic (ParseRecord (..))
import System.Directory (doesFileExist, findExecutable)
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
import System.IO.Temp (withSystemTempDirectory)
import System.Process (readProcessWithExitCode)
import Test.QuickCheck (Gen, arbitrary, counterexample, elements, forAll, ioProperty, listOf, oneof, vectorOf, (===), (.&&.), (==>))
import qualified Test.QuickCheck as QC
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)
import Test.Tasty.QuickCheck (testProperty)

import Salmon.Actions.UpDown (CheckResult (..))
import qualified Salmon.Actions.Follow as Follow
import qualified Salmon.Actions.UpDown as UpDown
import qualified Salmon.Builtin.CommandLine as CLI
import Salmon.Builtin.Extension
import qualified Salmon.Builtin.Nodes.Bootstrap as Bootstrap
import qualified Salmon.Builtin.Nodes.Filesystem as FS
import qualified Salmon.Builtin.Nodes.Self as Self
import qualified Salmon.Builtin.Nodes.Ssh as Ssh
import Salmon.Op.Actions (Act (..))
import Salmon.Op.Configure (Configure (..))
import qualified Salmon.Op.Dag as Dag
import Salmon.Op.Ref (Ref)
import Salmon.Op.Track (run)
import Salmon.Reporter (silent)

import Initializer
import qualified SreBox.FollowService as FollowService
import qualified SreBox.GuestFixtures as GF
import qualified SreBox.Initialize as Initialize
import qualified SreBox.Recipes as Recipes
import SreBox.RemoteBootstrap

tests :: TestTree
tests =
    testGroup
        "salmon-init-locally"
        [ testGroup "the command line and the directive" directiveTests
        , testGroup "the public key" keyTests
        , testGroup "this machine" localTests
        , testGroup "another machine" remoteTests
        , testGroup "--follow" followTests
        , testGroup "what a document can declare" documentTests
        , testCase "Layer 2: a fresh Ubuntu over ssh, twice, and the refusals (podman)" layer2
        ]

-------------------------------------------------------------------------------

parseWith :: (ParseRecord a) => [String] -> Either String a
parseWith args = case execParserPure defaultPrefs (info parseRecord mempty) args of
    Opt.Success s -> Right s
    Opt.Failure f -> Left (fst (renderFailure f "salmon-init-locally"))
    Opt.CompletionInvoked _ -> Left "completion"

seedOf :: [String] -> IO Seed
seedOf = either assertFailure pure . parseWith

aKey :: Text
aKey = "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIEx1 operator@laptop"

directiveTests :: [TestTree]
directiveTests =
    [ testCase "a local directive is byte for byte what it was" $ do
        assertEqual "no key" "{\"authorizedKey\":null}" . Aeson.encode =<< gen configure =<< seedOf []
        withSystemTempDirectory "salmon-init" $ \dir -> do
            writeFile (dir </> "k.pub") (Text.unpack aKey <> "\n")
            spec <- gen configure =<< seedOf ["--authorized-key-file", dir </> "k.pub"]
            assertEqual "a key" (LChar8.pack ("{\"authorizedKey\":\"" <> Text.unpack aKey <> "\"}")) (Aeson.encode spec)
    , testCase "config, run and bootstrap" $ do
        let kind args = case parseWith args of
                Right (Usual (CLI.Config _)) -> "config"
                Right (Usual (CLI.Run _)) -> "run"
                Right (Usual (CLI.Query _)) -> "query"
                Right (BootstrapNow _) -> "bootstrap"
                Right (CheckDocument _) -> "check"
                Left _ -> "refused" :: String
        assertEqual "config" "config" (kind ["config", "--authorized-key-file", "k"])
        assertEqual "run" "run" (kind ["run", "up"])
        assertEqual "check" "check" (kind ["check", "web.json"])
        assertEqual "bootstrap" "bootstrap" (kind ["bootstrap", "--remote", "ubuntu@host", "--authorized-key-file", "k"])
        assertEqual "an identity without a remote" "refused" (kind ["bootstrap", "--identity", "k"])
        assertEqual "no login" "refused" (kind ["bootstrap", "--remote", "host"])
    , testCase "a remote seed: absolute paths, this binary by default, a manifest when named" $ do
        spec <- gen configure =<< seedOf ["--remote", "ubuntu@host", "--identity", "id", "--ssh-option", "Port=2222", "--ssh-option", "ProxyJump=a=b"]
        d <- maybe (assertFailure "no destination") pure spec.remote
        self <- Self.readSelfPath_linux
        assertEqual "login" ("ubuntu", "host") (d.dest_user, d.dest_host)
        assertBool "identity made absolute" (maybe False ((== "/") . take 1) d.dest_identity)
        assertEqual "options" [("Port", "2222"), ("ProxyJump", "a=b")] d.dest_ssh_options
        assertEqual "binaries" (Bootstrap.ThisPlatformOnly self) d.dest_binaries
        spec' <- gen configure =<< seedOf ["--remote", "ubuntu@host", "--binaries", "/m.json"]
        assertEqual "manifest" (Just (Bootstrap.FromManifest "/m.json" Nothing)) (dest_binaries <$> spec'.remote)
    , testCase "a private key is refused, and not quoted" $ withSystemTempDirectory "salmon-init" $ \dir -> do
        writeFile (dir </> "k") "-----BEGIN OPENSSH PRIVATE KEY-----\nb3BlbnNzaC1rZXk\n-----END OPENSSH PRIVATE KEY-----\n"
        (code, out, err) <- do
            r <- try (gen configure =<< seedOf ["--authorized-key-file", dir </> "k"])
            pure $ case r of
                Left (e :: SomeException) -> (ExitFailure 1, "", show e)
                Right s -> (ExitSuccess, show s, "")
        assertEqual "refused" (ExitFailure 1) code
        assertBool err (".pub" `isInfixOf` err && not ("b3Blb" `isInfixOf` (out <> err)))
    , testProperty "a directive reads back" $ forAll genSpec $ \spec -> Aeson.eitherDecode (Aeson.encode spec) === Right spec
    , testProperty "USER@HOST: what is accepted is what was typed, and is one plain word each" $ forAll genLogin $ \t ->
        case parseLogin t of
            Left _ -> QC.property True
            Right (u, h) ->
                u <> "@" <> h === t
                    .&&. counterexample "a leading dash" (not (any (("-" `Text.isPrefixOf`)) [u, h]))
                    .&&. counterexample "a shell's character" (not (Text.any (`elem` (" \t\n'\"$`;&|<>()\\/*?=" :: String)) (u <> h)))
    , testProperty "every plain login is accepted" $ forAll ((,) <$> plain <*> plain) $ \(u, h) -> parseLogin (u <> "@" <> h) === Right (u, h)
    ]

plain :: Gen Text
plain = Text.pack <$> ((:) <$> elements letters <*> listOf (elements (letters <> "0123456789.-_")))
  where
    letters = ['a' .. 'z']

genLogin :: Gen Text
genLogin = Text.pack <$> listOf (elements "ab1@.-:_ '$;\n=")

genSpec :: Gen Spec
genSpec = Spec <$> QC.liftArbitrary (oneof [pure aKey, plain]) <*> QC.liftArbitrary genDestination <*> arbitrary <*> QC.liftArbitrary genFollower <*> QC.liftArbitrary ((,) <$> plain <*> pure (Bootstrap.FromManifest "/m" Nothing))

genFollower :: Gen FollowService.Follower
genFollower = do
    scope <- elements [FollowService.SystemScope, FollowService.UserScope]
    program' <- elements [FollowService.ThisBinary, FollowService.Beside "with-app", FollowService.AtPath "/opt/app"]
    pure (aFollower{FollowService.follow_scope = scope, FollowService.follow_program = program'})

aFollower :: FollowService.Follower
aFollower =
    FollowService.Follower
        { FollowService.follow_name = "app"
        , FollowService.follow_scope = FollowService.SystemScope
        , FollowService.follow_program = FollowService.ThisBinary
        , FollowService.follow_registry = "https://fleet.example/hosts"
        , FollowService.follow_labels = ["web"]
        , FollowService.follow_keys = [FollowService.FollowKey (Just "web") aFollowKey]
        , FollowService.follow_unsigned = False
        , FollowService.follow_credential = Nothing
        , FollowService.follow_every = Nothing
        , FollowService.follow_wait = 60
        , FollowService.follow_switch = False
        }

aFollowKey :: Text
aFollowKey = "{\"crv\":\"Ed25519\",\"kty\":\"OKP\",\"x\":\"11qYAYKxCrfVS_7TyWQHOg7hcvPapiMlrwIaaPcHURo\"}"

-- | A directive with nothing of 'follow' in it.
only :: Maybe Text -> Maybe Destination -> Spec
only key d = Spec key d True Nothing Nothing

genDestination :: Gen Destination
genDestination =
    Destination
        <$> plain
        <*> plain
        <*> path
        <*> path
        <*> listOf ((,) <$> plain <*> plain)
        <*> oneof [Bootstrap.ThisPlatformOnly . Self.SelfPath . Text.unpack <$> plain, Bootstrap.FromManifest "/m" <$> QC.liftArbitrary plain]
  where
    path = QC.liftArbitrary (("/" <>) . Text.unpack <$> plain)

-------------------------------------------------------------------------------

keyTests :: [TestTree]
keyTests =
    [ testCase "accepted: a key with or without a comment, options, a line end, comments around it" $ do
        let ok what expected t = assertEqual what (Right expected) (Initialize.publicKeyLine t)
        ok "plain" aKey (aKey <> "\n")
        ok "windows line end" aKey (aKey <> "\r\n")
        ok "comment lines" aKey ("# mine\n\n" <> aKey <> "\n")
        ok "no comment" "ssh-rsa AAAAB3Nz" "ssh-rsa AAAAB3Nz"
        ok "options" ("from=\"10.0.0.0/8\",no-pty " <> aKey) ("from=\"10.0.0.0/8\",no-pty " <> aKey)
    , testCase "refused: nothing, two keys, something else" $
        forM_ ["", "\n\n", aKey <> "\n" <> aKey, "hello", "ssh-ed25519", "ssh-ed25519 hello"] $ \t ->
            assertBool (show t) (isLeft (Initialize.publicKeyLine t))
    , testProperty "accepted text is one line, and accepted again as itself" $ forAll keyish $ \t ->
        case Initialize.publicKeyLine t of
            Left _ -> QC.property True
            Right l -> Initialize.publicKeyLine l === Right l .&&. counterexample "lines" (length (Text.lines l) == 1)
    , testProperty "a refusal says nothing of what it refused" $ forAll (Text.pack <$> vectorOf 12 (elements ['A' .. 'Z'])) $ \secret ->
        forAll (elements ["-----BEGIN PRIVATE KEY-----\n" <> secret, secret, "ssh-ed25519 " <> secret, secret <> "\n" <> secret]) $ \contents ->
            not ("AAAA" `Text.isPrefixOf` secret) ==> either (not . Text.isInfixOf secret) (const False) (Initialize.publicKeyLine contents)
    ]
  where
    keyish = Text.concat <$> listOf (elements [aKey, "\n", " ", "#", "ssh-rsa AAAA", "\r", "PRIVATE KEY", "x"])

-------------------------------------------------------------------------------

dagOf :: Op -> IO (Dag.Dag Extension)
dagOf = UpDown.expandDag silent (pure . runIdentity)

-- | The nodes a graph holds, by shorthand, help and notes.
rendered :: Op -> IO [(Text, Text, [Text])]
rendered o = do
    dag <- dagOf o
    pure [(a.shorthand, a.extension.help, a.extension.notes) | r <- Dag.dagOrder dag, Just a <- [Dag.representativeOf dag r]]

localTests :: [TestTree]
localTests =
    [ testCase "the nodes it always had" $ do
        names <- sort . nub . map (\(s, _, _) -> s) <$> rendered (run (program "/root") (only (Just aKey) Nothing))
        assertEqual
            "kinds"
            ["append-line-if-missing", "apt-index", "chown", "deb", "directory", "file-contents", "group", "initialize", "passwordless", "shared-directory", "user"]
            names
    , testCase "a password field is off only when it is a star; its contents are never told" $ do
        let verdict t = case Initialize.passwordLocked t of
                Success -> "off"
                Failure why -> if "$6$" `Text.isInfixOf` why then "LEAK" else "on"
                _ -> "unknown" :: String
        assertEqual "verdicts" ["off", "on", "on", "on", "unknown"] $
            map verdict ["salmon:*:19000:0:99999:7:::\n", "salmon:$6$abc$def:19000::::::", "salmon:!:19000::::::", "salmon::19000::::::", ""]
    , testProperty "authorizing a key keeps every key there was, and twice is once" $ forAll existing $ \before ->
        ioProperty $ withSystemTempDirectory "salmon-init" $ \dir -> do
            let file = dir </> "authorized_keys"
                add = UpDown.upTree silent (pure . runIdentity) (FS.appendLineIfMissing (FS.AppendLineIfMissing file aKey))
            writeFile file before
            ok1 <- add
            once <- readStrict file
            ok2 <- add
            twice <- readStrict file
            pure $
                counterexample (show (before, once)) $
                    (ok1 && ok2)
                        .&&. twice === once
                        .&&. lines once === lines before <> [Text.unpack aKey | Text.unpack aKey `notElem` lines before]
                        .&&. QC.property (null before || take (length before) once == before)
    ]
  where
    existing :: Gen String
    existing = do
        ls <- listOf (elements ["ssh-rsa AAAAold one", "# note", "", Text.unpack aKey])
        end <- elements ["", "\n"]
        pure (drop 1 (concatMap ('\n' :) ls) <> end)
    readStrict f = do
        s <- readFile f
        length s `seq` pure s

-------------------------------------------------------------------------------

dest :: Destination
dest = destination ("ubuntu", "host.example") (Bootstrap.ThisPlatformOnly (Self.SelfPath "/self"))

-- | Every node this one waits for, directly or not, by shorthand.
below :: Dag.Dag Extension -> Ref -> Set.Set Ref
below dag r0 = go Set.empty (next r0)
  where
    next r = maybe [] toList (Map.lookup r (Dag.dagDependencies dag))
    go seen [] = seen
    go seen (r : rs)
        | Set.member r seen = go seen rs
        | otherwise = go (Set.insert r seen) (next r <> rs)

remoteTests :: [TestTree]
remoteTests =
    [ testCase "nothing is sent, not even a directory made, before ssh and sudo have answered; the call is last" $ do
        dag <- dagOf (run (program "/root") (only (Just aKey) (Just dest)))
        let named n = [r | r <- Dag.dagOrder dag, Just a <- [Dag.representativeOf dag r], a.shorthand == n]
            helpOf r = maybe "" (\a -> a.extension.help) (Dag.representativeOf dag r)
        [ready] <- pure (named "remote-ready")
        [binary] <- pure (named "bootstrap-binary")
        ([mkdir], [call]) <- pure (partitionOn ("calls mkdir" `Text.isPrefixOf`) helpOf (named "ssh:call"))
        assertBool "the binary waits for the probe" (Set.member ready (below dag binary))
        assertBool "so does the directory" (Set.member ready (below dag mkdir))
        assertBool "the binary waits for the directory" (Set.member mkdir (below dag binary))
        assertBool "the call waits for the binary" (Set.member binary (below dag call))
        assertBool "nothing of the local setup is in the local graph" (null (named "user" <> named "file-contents"))
        assertBool (Text.unpack (helpOf call)) ("calls sudo on host.example with args tmp/salmon-init-locally run up --json" `Text.isPrefixOf` helpOf call)
    , testCase "root needs no sudo" $ do
        let d = dest{dest_user = "root"}
        nodes <- rendered (run (program "/root") (only Nothing (Just d)))
        assertBool "no sudo in the call" (or ["calls tmp/salmon-init-locally" `Text.isPrefixOf` h | (_, h, _) <- nodes])
        assertEqual "nor in the probe" "true" (readyScript d)
    , testProperty "public text holds neither the key authorized nor the operator's paths to private ones" $ forAll genDestination $ \d ->
        ioProperty $ do
            nodes <- rendered (run (program "/root") (only (Just aKey) (Just d{dest_identity = Just "/home/me/.ssh/private-one"})))
            let public = Text.unlines (concat [s : h : ns | (s, h, ns) <- nodes])
            pure (counterexample (Text.unpack public) (not (any (`Text.isInfixOf` public) [aKey, "private-one"])))
    , testProperty "the same declaration is the same nodes" $ forAll genDestination $ \d -> ioProperty $ do
        let refs = Dag.dagOrder <$> dagOf (run (program "/root") (only (Just aKey) (Just d)))
        (===) <$> refs <*> refs
    , testProperty "ssh never asks, and the operator's options come first" $ forAll genDestination $ \d ->
        let extra = (clientOpts d).optExtra
            mine = [(Text.unpack k, Text.unpack v) | (k, v) <- d.dest_ssh_options]
         in take (length mine) extra === mine .&&. QC.property (("BatchMode", "yes") `elem` extra)
    , testCase "the probe, under a local sh: sudo that works, that wants a password, none" probeScript
    , testProperty "only an exit of 0 is ready, and every refusal says nothing was sent" $ \n ->
        let code = if n == 0 then ExitSuccess else ExitFailure n
         in case interpretReady dest code "sudo: a password is required" of
                Right () -> n === 0
                Left why -> counterexample (Text.unpack why) (n /= 0 && "Nothing was sent" `Text.isInfixOf` why)
    , testCase "what a refusal says" $ do
        let says ws code err = case interpretReady dest code err of
                Right () -> assertFailure "ready"
                Left why -> forM_ ws $ \w -> assertBool (Text.unpack (w <> " in: " <> why)) (w `Text.isInfixOf` why)
        says ["ubuntu cannot use sudo", "NOPASSWD", "a password is required"] (ExitFailure 42) "sudo: a password is required"
        says ["no sudo on host.example"] (ExitFailure 41) ""
        says ["did not answer", "host key"] (ExitFailure 255) "Host key verification failed."
        says ["did not answer", "No key it accepts"] (ExitFailure 255) "ubuntu@host.example: Permission denied (publickey)."
    ]
  where
    partitionOn p f xs = (filter (p . f) xs, filter (not . p . f) xs)

followTests :: [TestTree]
followTests =
    [ testCase "this machine: the setup, then this binary as a system service" $ withKey $ \dir -> do
        spec <- gen configure =<< seedOf ["--authorized-key-file", dir </> "k.pub", "--follow", "https://fleet.example", "--label", "web", "--follow-key", "web=" <> dir </> "f.pub"]
        assertEqual "" (Just aFollower{FollowService.follow_name = "init-locally", FollowService.follow_registry = "https://fleet.example"}) spec.follow
        assertBool "with the setup" spec.setup
        dag <- dagOf (run (program "/root") spec)
        let named n = [r | r <- Dag.dagOrder dag, Just a <- [Dag.representativeOf dag r], a.shorthand == n]
        [setupNode] <- pure (named "initialize")
        forM_ ["follow-state", "follow-binary", "follow-key", "systemd-service", "follow-service"] $ \n -> do
            [r] <- pure (named n)
            assertBool (Text.unpack n <> " waits for the setup") (Set.member setupNode (below dag r))
    , testCase "this machine: another binary, a directory, a service of the user" $ withKey $ \dir -> do
        spec <- gen configure =<< seedOf ["--follow", "registry", "--label", "web", "--follow-key", dir </> "f.pub", "--follow-binary", dir </> "salmon-My.app", "--follow-as-user"]
        f <- maybe (assertFailure "no follower") pure spec.follow
        assertEqual "" ("my-app", FollowService.UserScope, FollowService.AtPath (dir </> "salmon-My.app")) (f.follow_name, f.follow_scope, f.follow_program)
        assertBool "the directory made absolute" ("/" `Text.isPrefixOf` f.follow_registry)
        nodes <- rendered (run (program "/home/me") spec)
        assertBool "nothing that needs root" (null [() | (s, _, _) <- nodes, s `elem` ["user", "initialize", "deb"]])
        assertBool "under the home" (or ["/home/me/.config/systemd/user/salmon-follow-my-app.service" `Text.isInfixOf` h | (_, h, _) <- nodes])
    , testCase "--follow-switch: the follower may replace its binary; without it the directive has no word of that" $ withKey $ \dir -> do
        let flags = ["--follow", "https://fleet.example", "--label", "web", "--follow-key", dir </> "f.pub"]
        without <- gen configure =<< seedOf flags
        with <- gen configure =<< seedOf (flags <> ["--follow-switch"])
        assertEqual "" (Just False, Just True) (FollowService.follow_switch <$> without.follow, FollowService.follow_switch <$> with.follow)
        assertBool "" (not ("\"switch\"" `Text.isInfixOf` Text.pack (LChar8.unpack (Aeson.encode without))))
        assertEqual "read back" (Just with) (Aeson.decode (Aeson.encode with))
    , testCase "another machine: the other binary is delivered beside, after the probe and before the call" $ withKey $ \dir -> do
        spec <- gen configure =<< seedOf ["--remote", "ubuntu@host.example", "--follow-only", "--follow", "/srv/registry", "--label", "web", "--follow-key", dir </> "f.pub", "--follow-binary", dir </> "app"]
        assertEqual "" (Just (FollowService.Beside "with-app")) (FollowService.follow_program <$> spec.follow)
        dag <- dagOf (run (program "/root") spec)
        let named n = [(r, a.extension) | r <- Dag.dagOrder dag, Just a <- [Dag.representativeOf dag r], a.shorthand == n]
            binaries = named "bootstrap-binary"
        [(ready, _)] <- pure (named "remote-ready")
        [(call, _)] <- pure [n | n@(_, e) <- named "ssh:call", "run up --json" `Text.isInfixOf` e.help]
        assertEqual "two binaries" 2 (length binaries)
        forM_ binaries $ \(b, _) -> do
            assertBool "after the probe" (Set.member ready (below dag b))
            assertBool "before the call" (Set.member b (below dag call))
    , testCase "a service of the login asks for no sudo" $ do
        nodes <- rendered (run (program "/root") ((only Nothing (Just dest)){setup = False, follow = Just aFollower{FollowService.follow_scope = FollowService.UserScope}}))
        assertBool "in the probe or the call" (not (any (\(_, h, _) -> "sudo" `Text.isInfixOf` h) nodes))
    , testCase "refused, and said why" $ withKey $ \dir -> do
        let key = ["--follow-key", dir </> "f.pub"]
            to = ["--follow", "https://fleet.example", "--label", "web"]
            refuses what args why = do
                r <- try (gen configure =<< seedOf args)
                case r of
                    Right _ -> assertFailure (what <> " was accepted")
                    Left (e :: SomeException) -> assertBool (what <> ": " <> show e) (why `isInfixOf` show e && not ("nWGxne" `isInfixOf` show e))
        refuses "no key" to "no public key"
        refuses "a private key" (to <> ["--follow-key", dir </> "f"]) "private key"
        refuses "no label" (["--follow", "https://fleet.example"] <> key) "no label"
        refuses "a relative directory over there" (["--remote", "u@h", "--follow", "registry", "--label", "web"] <> key) "not absolute"
        refuses "a key to authorize and no setup" (to <> key <> ["--follow-only", "--authorized-key-file", dir </> "k.pub"]) "--authorized-key-file"
        refuses "a manifest without a name" (to <> key <> ["--follow-binaries", "/m"]) "--follow-name"
        assertBool "a label without --follow" (isLeft (parseWith ["config", "--label", "web"] :: Either String Command))
    , testProperty "what is sent names nothing of this machine" $ forAll genSpec $ \spec ->
        forAll genDestination $ \d -> ioProperty $ do
            nodes <- rendered (run (program "/root") spec{remote = Just d{dest_identity = Just "/home/me/private-one"}})
            pure (not (any (\(s, h, ns) -> "private-one" `Text.isInfixOf` Text.unlines (s : h : ns)) nodes))
    ]
  where
    withKey act = withSystemTempDirectory "salmon-init" $ \dir -> do
        writeFile (dir </> "k.pub") (Text.unpack aKey <> "\n")
        writeFile (dir </> "f.pub") (Text.unpack aFollowKey <> "\n")
        writeFile (dir </> "f") "{\"crv\":\"Ed25519\",\"d\":\"nWGxne_9WmC6hEr0kuwsxERJxWl7MmkZcDusAxyuf2A\",\"kty\":\"OKP\",\"x\":\"11qYAYKxCrfVS_7TyWQHOg7hcvPapiMlrwIaaPcHURo\"}"
        act dir

documentTests :: [TestTree]
documentTests =
    [ testProperty "a setup is read and written as it was, and makes the nodes it made" $ forAll genSpec $ \spec ->
        (Aeson.encode (SetUp spec) === Aeson.encode spec)
            .&&. (Aeson.eitherDecode (Aeson.encode spec) === Right (SetUp spec))
            .&&. ioProperty ((===) <$> rendered (run (directiveProgram "/root") (SetUp spec)) <*> rendered (run (program "/root") spec))
    , testCase "recipes make no salmon user" $ do
        d <- either assertFailure pure (Aeson.eitherDecode "{\"recipes\":{\"files\":[{\"path\":\"/etc/a\",\"contents\":\"\"}]}}")
        assertEqual "" (Run Recipes.noRecipes{Recipes.recipe_files = [Recipes.File "/etc/a" "" "0644" Nothing Nothing]}) d
        names <- sort . nub . map (\(s, _, _) -> s) <$> rendered (run (directiveProgram "/root") d)
        assertEqual "" ["file-contents", "recipes", "shared-directory"] names
    , testCase "a document is read whole, and what is wrong has its path" $ do
        let doc seeds = "{\"salmon\":1,\"id\":\"web@1\",\"seeds\":[" <> seeds <> "]}"
            file p = "{\"directive\":{\"recipes\":{\"files\":[{\"path\":\"" <> p <> "\",\"contents\":\"\"}]}}}"
            refused what seeds whys = case checkDocument (doc seeds) of
                Right _ -> assertFailure (what <> " was accepted")
                Left why -> forM_ whys $ \w -> assertBool (what <> ": no " <> show w <> " in " <> show why) (any (w `Text.isInfixOf`) why)
        assertEqual "good" (Right "web@1: fine, 4 entries") (checkDocument (doc (file "/etc/a" <> "," <> file "/etc/b" <> ",{\"directive\":{\"authorizedKey\":null}},{\"seed\":[\"--authorized-key-file\",\"/k.pub\"]}")))
        assertEqual "no entry" (Right "web@1: fine, 0 entries") (checkDocument (doc ""))
        refused "a relative path" (file "/etc/a" <> "," <> file "b") ["$.seeds[1].directive.recipes.files[0].path"]
        refused "the same file in two entries" (file "/etc/a" <> "," <> file "/etc/a") ["/etc/a is there twice"]
        refused "recipes and more" "{\"directive\":{\"recipes\":{},\"setup\":true}}" ["$.seeds[0].directive.setup"]
        refused "a misspelt name is not a setup" "{\"directive\":{\"recipe\":{}}}" ["$.seeds[0].directive.recipe"]
        refused "options it does not have" "{\"seed\":[\"--nope\"]}" ["$.seeds[0].seed"]
        refused "two mistakes" (file "a" <> "," <> file "b") ["seeds[0]", "seeds[1]"]
        assertBool "no document" (isLeft (checkDocument "{}"))
    , testCase "the example of the guide is one" $ do
        guide <- readFile "../resources/salmon-apps.md"
        let example = unlines (takeWhile (/= "```") (dropWhile (not . ("{\"salmon\": 1" `isInfixOf`)) (lines guide)))
        assertEqual example (Right "web@1: fine, 1 entry") (checkDocument (LChar8.pack example))
        ds <- maybe (assertFailure "no document") (pure . Follow.docSeeds) (Aeson.decode (LChar8.pack example))
        assertEqual "one entry" 1 (length ds)
    ]

probeScript :: IO ()
probeScript = withSystemTempDirectory "salmon-init" $ \dir -> do
    let probe path = (\(c, _, _) -> c) <$> readProcessWithExitCode "/bin/sh" ["-c", "PATH=\"$1\"; eval \"$2\"", "sh", path, Text.unpack (readyScript dest)] ""
        sudoIs body = do
            writeFile (dir </> "sudo") ("#!/bin/sh\n" <> body <> "\n")
            void (readProcessWithExitCode "chmod" ["755", dir </> "sudo"] "")
    probe (dir </> "none") >>= assertEqual "no sudo" (ExitFailure 41)
    sudoIs "[ \"$1\" = -n ] && exit 0; exit 9"
    probe dir >>= assertEqual "asked not to prompt" ExitSuccess
    sudoIs "exit 1"
    probe dir >>= assertEqual "wants a password" (ExitFailure 42)

-------------------------------------------------------------------------------

l2Image :: String
l2Image = "localhost/salmon-initializer-l2:1"

staticBinary :: IO (Maybe FilePath)
staticBinary = do
    named <- lookupEnv "SALMON_TEST_INITIALIZER_BIN"
    root <- GF.defaultOutputRoot
    let path = maybe (GF.flavourOutputDirFor GF.MuslStatic root </> "salmon-init-locally") id named
    there <- doesFileExist path
    pure (if there then Just path else Nothing)

layer2 :: IO ()
layer2 = do
    hasPodman <- isJust <$> findExecutable "podman"
    bin <- staticBinary
    hasImage <- if hasPodman then (\(c, _, _) -> c == ExitSuccess) <$> readProcessWithExitCode "podman" ["image", "exists", l2Image] "" else pure False
    let skip why = hPutStrLn stderr ("SKIPPED: " <> why <> "; this Layer 2 test needs it to run for real")
    case bin of
        _ | not hasPodman -> skip "`podman` not found on PATH"
        _ | not hasImage -> skip ("the image " <> l2Image <> " is not built (podman build -t " <> l2Image <> " salmon-apps/test/initializer-l2)")
        Nothing -> skip "no static salmon-init-locally (SALMON_TEST_INITIALIZER_BIN, or salmon-guest-fixtures config build --static --target salmon-init-locally)"
        Just b -> do
            suffix <- show . (`mod` (10 ^ (10 :: Int))) . (floor :: Double -> Integer) . (* 1000) . realToFrac <$> getPOSIXTime
            let net = "salmon-init-net-" <> suffix
                target = "salmon-init-target-" <> suffix
                laptop = "salmon-init-laptop-" <> suffix
                stop = do
                    forM_ [laptop, target] $ \c -> readProcessWithExitCode "podman" ["rm", "-f", "-t", "1", c] ""
                    void (readProcessWithExitCode "podman" ["network", "rm", "-f", net] "")
            bracket_ (pure ()) stop $ do
                void (podman ["network", "create", net])
                -- the target makes its host key when it starts
                void (podman ["run", "-d", "--name", target, "--network", net, l2Image, "sh", "-c", "ssh-keygen -A && exec /usr/sbin/sshd -D -e"])
                void (podman ["run", "-d", "--name", laptop, "--network", net, "-v", b <> ":/usr/local/bin/salmon-init-locally:ro,Z", "-w", "/root", l2Image, "sleep", "infinity"])
                overSsh target laptop

podman :: [String] -> IO String
podman args = do
    (code, out, err) <- readProcessWithExitCode "podman" args ""
    unless (code == ExitSuccess) $
        ioError (userError ("podman " <> unwords (take 4 args) <> " ... exited " <> show code <> ": " <> err))
    pure out

overSsh :: String -> String -> IO ()
overSsh target laptop = do
    let on c script = podman ["exec", c, "sh", "-c", script]
        there = on target
        here = on laptop
        attempt script = (\(c, o, e) -> (c, o <> e)) <$> readProcessWithExitCode "podman" ["exec", laptop, "sh", "-c", script] ""
        exitOf script = fst <$> attempt script
        ssh key login cmd = "ssh -i " <> key <> " -o IdentitiesOnly=yes -o BatchMode=yes -o ConnectTimeout=5 " <> login <> "@" <> target <> " " <> cmd
        bootstrap login extra = attempt ("salmon-init-locally bootstrap --remote " <> login <> "@" <> target <> " --identity /root/id " <> extra)
        expectOk what (code, o) = unless (code == ExitSuccess) $ assertFailure (what <> " failed: " <> o)
        expectRefused what whys (code, o) = do
            assertBool (what <> " was not refused: " <> o) (code /= ExitSuccess)
            forM_ whys $ \why -> assertBool (what <> ": no " <> show why <> " in: " <> o) (why `isInfixOf` o)
        sent o = "sending " `isInfixOf` o
        -- every file with its owner, mode, size and times: written again is changed
        snapshot = there "find / -xdev \\( -path /proc -o -path /sys -o -path /dev -o -path /run -o -path /tmp \\) -prune -o ! -type d -printf '%p %U:%G %m %s %T@ %C@\\n' | sort"

    -- the operator's key, another person's, and the one to authorize
    void (here "for k in id other new; do ssh-keygen -q -t ed25519 -N '' -C $k@test -f /root/$k; done")
    keys <- here "cat id.pub; printf %s \"$(cat other.pub)\""
    -- what a cloud image has, the last line without its end
    forM_ ["ubuntu", "asks"] $ \u ->
        podman ["exec", target, "sh", "-c", "printf %s \"$1\" > /home/" <> u <> "/.ssh/authorized_keys && chown " <> u <> ": /home/" <> u <> "/.ssh/authorized_keys && chmod 600 /home/" <> u <> "/.ssh/authorized_keys", "sh", keys]
    let authorize = "--authorized-key-file /root/new.pub"

    -- 1. a host never seen: refused, as nobody is there to be asked
    waitFor "sshd" ((== ExitSuccess) <$> exitOf ("ssh-keyscan -T 2 " <> target <> " 2>/dev/null | grep -q ed25519"))
    bootstrap "ubuntu" authorize >>= expectRefused "an unknown host key" ["host key", "Nothing was sent", "FAILED"]
    void (here ("mkdir -p /root/.ssh && ssh-keyscan " <> target <> " > /root/.ssh/known_hosts 2>/dev/null"))

    -- 2. sudo that wants a password; a key the machine does not take
    bootstrap "asks" authorize >>= expectRefused "sudo with a password" ["asks cannot use sudo", "without a password", "Nothing was sent", "NOPASSWD"]
    assertEqual "nothing was sent to that login" "" =<< there "ls /home/asks"
    attempt ("salmon-init-locally bootstrap --remote ubuntu@" <> target <> " --identity /root/new " <> authorize)
        >>= expectRefused "a key it does not take" ["did not answer", "No key it accepts"]
    assertEqual "no salmon user after the refusals" "none\n" =<< there "getent passwd salmon || echo none"

    -- 3. the bootstrap
    r1 <- bootstrap "ubuntu" authorize
    hPutStrLn stderr ("REMOTE BOOTSTRAP\n" <> snd r1)
    expectOk "the first run" r1
    assertBool "the binary was sent" (sent (snd r1))
    assertBool "the target's reports are seen here" ("remote: done" `isInfixOf` snd r1)
    assertBool "and only its reports" (not ("CommandStart" `isInfixOf` snd r1))
    assertEqual "salmon logs in with the key authorized, and has sudo" (ExitSuccess, "0\n") =<< attempt (ssh "/root/new" "salmon" "sudo -n id -u")
    assertEqual "the login's own keys are untouched" keys =<< there "cat /home/ubuntu/.ssh/authorized_keys"
    forM_ ["id", "other"] $ \k -> assertEqual ("ubuntu still logs in with " <> k) ExitSuccess =<< exitOf (ssh ("/root/" <> k) "ubuntu" "true")

    -- 4. again: nothing sent, no file written
    before <- snapshot
    threadDelay 1100000
    r2 <- bootstrap "ubuntu" authorize
    expectOk "the second run" r2
    assertBool "the binary was sent again" (not (sent (snd r2)))
    after <- snapshot
    assertEqual "files changed by the second run" [] (Set.toList (Set.difference (Set.fromList (lines after)) (Set.fromList (lines before))))
    assertEqual "files gone after the second run" [] (Set.toList (Set.difference (Set.fromList (lines before)) (Set.fromList (lines after))))

    -- 5. as salmon itself, whose key file has lost its last line end: another key is added, none is lost
    void (there "f=/home/salmon/.ssh/authorized_keys; printf %s \"$(cat $f)\" > $f.n && cat $f.n > $f && rm $f.n")
    r3 <- attempt ("salmon-init-locally config --remote salmon@" <> target <> " --identity /root/new --authorized-key-file /root/other.pub | salmon-init-locally run up")
    expectOk "as salmon, by config and run up" r3
    forM_ ["new", "other"] $ \k -> assertEqual ("salmon logs in with " <> k) ExitSuccess =<< exitOf (ssh ("/root/" <> k) "salmon" "true")

    -- 6. a failure over there is a failure here, and is told
    void (there "rm -r /home/salmon/tmp && touch /home/salmon/tmp")
    r4 <- bootstrap "ubuntu" authorize
    hPutStrLn stderr ("REMOTE FAILURE\n" <> snd r4)
    expectRefused "a setup that fails there" ["remote: failed", "FAILED"] r4

    -- nothing printed a private key
    private <- filter (not . ("-----" `isInfixOf`)) . lines <$> here "cat /root/id /root/new /root/other"
    forM_ [snd r1, snd r2, snd r3] $ \o -> assertBool "a private key was printed" (not (any (`isInfixOf` o) private))
  where
    waitFor what probe = go (40 :: Int)
      where
        go 0 = assertFailure (what <> " did not answer")
        go n = probe >>= \ok -> unless ok (threadDelay 500000 >> go (n - 1))
