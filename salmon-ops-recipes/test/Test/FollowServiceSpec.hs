{-# LANGUAGE LambdaCase #-}
{- | "SreBox.FollowService": a machine that follows its registry as a systemd
service.

Layer 0: the unit, what is refused, what public text says, when a follower
counts as following; and git itself reading the credential.

Layer 2 ('userTests'), against the user's own systemd manager, with
@salmon-ops-serve-fixture@ as the followed binary, units of a name nothing
real has and everything else in a temporary directory: a document applied, a
change applied, a refused one, a crash, a registry that is away, another
binary, and what @run down@ leaves. Skipped loudly without a user manager.
-}
module Test.FollowServiceSpec (tests, userTests) where

import Control.Concurrent (threadDelay)
import Control.Exception (IOException, bracket, finally, handle)
import Control.Monad (forM_, unless, void)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString.Lazy as LByteString
import Data.Functor.Identity (runIdentity)
import Data.IORef (modifyIORef', newIORef, readIORef)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.IO as Text
import Data.Time.Clock.POSIX (getPOSIXTime, posixSecondsToUTCTime)
import Numeric (showHex)
import System.Directory
import System.Environment (getEnvironment)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (Handle, hGetLine, hPutStrLn, stderr)
import System.IO.Temp (withSystemTempDirectory)
import System.Posix.Files (fileID, getFileStatus, setFileMode)
import System.Posix.Process (getProcessID)
import System.Posix.User (getRealUserID)
import System.Process
import Test.Harness (askUserManager)
import Test.QuickCheck (Gen, counterexample, elements, forAll, ioProperty, listOf1, oneof, sublistOf, (.&&.), (===))
import qualified Test.QuickCheck as QC
import Test.Tasty
import Test.Tasty.HUnit
import Test.Tasty.QuickCheck (testProperty)

import qualified Salmon.Actions.Follow as Follow
import qualified Salmon.Actions.Follow.Signature as Signature
import qualified Salmon.Actions.Follow.Switch as Switch
import Salmon.Actions.Query (digestBytes)
import Salmon.Actions.Serve (AppliedDocument (..))
import qualified Salmon.Actions.Serve.StatusSink as StatusSink
import qualified Salmon.Actions.UpDown as UpDown
import Salmon.Builtin.Extension
import qualified Salmon.Builtin.NodeLog as NodeLog
import qualified Salmon.Builtin.Nodes.Systemd as Systemd
import qualified Salmon.Builtin.Platform as Platform
import Salmon.Op.Actions (Act (..))
import qualified Salmon.Op.Dag as Dag
import Salmon.Reporter

import SreBox.FollowService

-------------------------------------------------------------------------------

aKey :: Text
aKey = "{\"crv\":\"Ed25519\",\"kty\":\"OKP\",\"x\":\"11qYAYKxCrfVS_7TyWQHOg7hcvPapiMlrwIaaPcHURo\"}"

aPrivateKey :: Text
aPrivateKey = "{\"crv\":\"Ed25519\",\"d\":\"nWGxne_9WmC6hEr0kuwsxERJxWl7MmkZcDusAxyuf2A\",\"kty\":\"OKP\",\"x\":\"11qYAYKxCrfVS_7TyWQHOg7hcvPapiMlrwIaaPcHURo\"}"

plain :: Follower
plain =
    Follower
        { follow_name = "app"
        , follow_scope = SystemScope
        , follow_program = ThisBinary
        , follow_registry = "https://fleet.example/hosts"
        , follow_labels = ["web", "canary"]
        , follow_keys = [FollowKey (Just "web") aKey, FollowKey Nothing aKey]
        , follow_unsigned = False
        , follow_credential = Nothing
        , follow_every = Just 60
        , follow_wait = 60
        , follow_switch = False
        }

place :: Scope -> Place
place = placeOf "/home/me"

unitText :: Follower -> Text
unitText f = Systemd.render_config (unitConfig (place f.follow_scope) f)

rendered :: Op -> IO [(Text, Text, [Text])]
rendered o = do
    dag <- UpDown.expandDag silent (pure . runIdentity) o
    pure [(a.shorthand, a.extension.help, a.extension.notes) | r <- Dag.dagOrder dag, Just a <- [Dag.representativeOf dag r]]

genFollower :: Gen Follower
genFollower = do
    labels <- listOf1 (elements ["web", "canary", "db-1", "eu.west", "h@x"])
    (registry, credentials) <-
        elements
            [ ("https://fleet.example/{label}", [Nothing])
            , ("/srv/registry", [Nothing])
            , ("dns:fleet.example", [Nothing])
            , ("s3://bucket/prefix", [Nothing])
            , ("git+https://git.example/fleet.git#main:hosts", [Nothing, Just "/etc/fleet/login"])
            , ("git+ssh://git@git.example/fleet.git", [Nothing, Just "/etc/fleet/id"])
            , ("git+git@git.example:fleet.git", [Just "/etc/fleet/id"])
            ]
    signed <- QC.arbitrary
    keys <- if signed then listOf1 (FollowKey <$> oneof [pure Nothing, Just <$> elements labels] <*> pure aKey) else pure []
    Follower
        <$> elements ["app", "a", "salmon-2_x"]
        <*> elements [SystemScope, UserScope]
        <*> elements [ThisBinary, Beside "other", AtPath "/opt/salmon"]
        <*> pure registry
        <*> pure labels
        <*> pure keys
        <*> pure (null keys)
        <*> elements credentials
        <*> elements [Nothing, Just 1, Just 3600]
        <*> elements [0, 60]
        <*> (if signed then QC.arbitrary else pure False)

tests :: TestTree
tests =
    testGroup
        "FollowService"
        [ testCase "the system unit" $ do
            let ls = filter (not . Text.null) (Text.lines (unitText plain))
            assertEqual
                ""
                [ "[Unit]"
                , "Description=salmon following web canary (from Salmon)"
                , "After=network-online.target"
                , "[Service]"
                , "Type=simple"
                , "User=root"
                , "Group=root"
                , "UMask=0022"
                , "ExecStart=/var/lib/salmon-follow/app/salmon run serve --follow https://fleet.example/hosts --label web --label canary --follow-key web=/var/lib/salmon-follow/app/key-1.pub --follow-key /var/lib/salmon-follow/app/key-2.pub --follow-base 60 --follow-cache /var/lib/salmon-follow/app/cache --listen /var/lib/salmon-follow/app/serve.sock --status-sink /var/lib/salmon-follow/app/status.json"
                , "Restart=on-failure"
                , "KillMode=process"
                , "WorkingDirectory=/var/lib/salmon-follow/app"
                , "[Install]"
                , "WantedBy=multi-user.target"
                ]
                ls
        , testCase "the user unit: no user, no root's directory, started with the user's manager" $ do
            let t = unitText plain{follow_scope = UserScope}
            forM_ ["User=", "/var/lib", "multi-user"] $ \w -> assertBool (Text.unpack t) (not (w `Text.isInfixOf` t))
            forM_ ["WantedBy=default.target", "ExecStart=/home/me/.local/state/salmon-follow/app/salmon run serve"] $ \w -> assertBool (Text.unpack t) (w `Text.isInfixOf` t)
        , testCase "a git login: its path only, and escaped for systemd" $ do
            let t = unitText plain{follow_registry = "git+https://git.example/f.git", follow_credential = Just "/etc/fleet/login"}
            assertBool (Text.unpack t) ("ExecStart=/usr/bin/env GIT_CONFIG_COUNT=1 " `Text.isInfixOf` t)
            assertBool (Text.unpack t) ("if [ \\\"$$1\\\" = get ]; then git credential-store --file=/etc/fleet/login get; fi" `Text.isInfixOf` t)
        , testCase "refused" $ do
            let refuses what f = assertBool (what <> " was accepted") (not (null (problems f)))
            assertEqual "plain" [] (problems plain)
            refuses "no label" plain{follow_labels = [], follow_keys = []}
            refuses "a label that leaves its registry" plain{follow_labels = ["../x"], follow_keys = [FollowKey Nothing aKey]}
            refuses "a key for another label" plain{follow_keys = [FollowKey (Just "db") aKey]}
            refuses "no key, unsaid" plain{follow_keys = []}
            assertEqual "no key, said" [] (problems plain{follow_keys = [], follow_unsigned = True})
            refuses "keys and unsigned" plain{follow_unsigned = True}
            refuses "a private key" plain{follow_keys = [FollowKey Nothing aPrivateKey]}
            refuses "a relative directory" plain{follow_registry = "registry"}
            refuses "a credential nobody asks for" plain{follow_credential = Just "/etc/fleet/login"}
            forM_ ["", "A", "-a", "a/b", "a b", "a%b", Text.replicate 41 "a"] $ \n -> refuses (show n) plain{follow_name = n}
            forM_ ["login", "/etc/a b", "/etc/$x", "/etc/a'b"] $ \c -> refuses c plain{follow_registry = "git+https://git.example/f.git", follow_credential = Just c}
        , testCase "a document may name the binary: a flag more, only when asked for, and only with a key" $ do
            let f = plain{follow_switch = True}
                args x = serveArgs (pathsOf (place x.follow_scope) x) x
            assertEqual "one flag more" (args plain <> ["--follow-switch", "/var/lib/salmon-follow/app/binaries"]) (args f)
            assertBool "not a word of it without" (not ("switch" `Text.isInfixOf` (unitText plain <> Text.pack (show (Aeson.encode plain)))))
            assertBool "unsigned" (not (null (problems f{follow_keys = [], follow_unsigned = True})))
        , testCase "a refused declaration is one node that fails" $ do
            nodes <- rendered (followService silent [] (place SystemScope) plain{follow_labels = []})
            assertEqual "" ["follow-service-refused"] [s | (s, _, _) <- nodes]
        , testProperty "a registry that may carry a secret is refused, and never quoted" $ forAll (Text.pack <$> listOf1 (elements ['a' .. 'z'])) $ \w ->
            let secret = "SEKRET" <> w
             in QC.conjoin
                    [ counterexample (Text.unpack reg) (not (null why) && not (any (secret `Text.isInfixOf`) why))
                    | reg <- ["https://" <> secret <> "@h/x", "https://u:" <> secret <> "@h/x", "git+https://" <> secret <> "@h/x.git", "git+ssh://git:" <> secret <> "@h/x.git", "https://h/{label}?token=" <> secret]
                    , let why = problems plain{follow_registry = reg}
                    ]
        , testCase "a private key is refused without quoting it" $ do
            assertEqual "a public one is kept" (Right aKey) (publicKeyOf (aKey <> "\n"))
            forM_ [aPrivateKey, "{\"kty\":\"oct\",\"k\":\"nWGxne\"}", "nWGxne"] $ \t -> case publicKeyOf t of
                Right _ -> assertFailure "accepted"
                Left why -> assertBool (Text.unpack why) (not ("nWGxne" `Text.isInfixOf` why))
        , testProperty "what is generated here is accepted, and reads back" $ forAll genFollower $ \f ->
            problems f === [] .&&. Aeson.eitherDecode (Aeson.encode f) === Right f
        , testProperty "no key, nor a digest of one, in the unit or in public text" $ forAll genFollower $ \f -> ioProperty $ do
            let publicOf g = do
                    nodes <- rendered (followService silent [] (place g.follow_scope) g)
                    pure (Text.unlines (unitText g : concat [s : h : ns | (s, h, ns) <- nodes]))
            public <- publicOf f
            -- a digest would differ with the key
            other <- publicOf f{follow_keys = [k{key_public = Text.replace "11qYAYKx" "22qYAYKx" k.key_public} | k <- f.follow_keys]}
            pure (counterexample (Text.unpack public) (not ("11qYAYKx" `Text.isInfixOf` public)) .&&. public === other)
        , testProperty "the same declaration is the same nodes, and another key the same places" $ forAll genFollower $ \f -> ioProperty $ do
            let refs g = Dag.dagOrder <$> UpDown.expandDag silent (pure . runIdentity) (followService silent [] (place g.follow_scope) g)
            a <- refs f
            b <- refs f
            c <- refs f{follow_keys = [k{key_public = Text.replace "11qYAYKx" "22qYAYKx" k.key_public} | k <- f.follow_keys]}
            pure (a === b .&&. a === c)
        , testProperty "following means: running, and a document of this process for each label" $ \wants (QC.NonNegative age) replay ->
            forAll (sublistOf labels) $ \have ->
                let doc = status (100 + age) (if replay then "replay" else "following") have
                    verdict = judge wants labels (shown "active") (Just doc)
                    isRunning = case verdict of Running _ -> True; _ -> False
                 in counterexample (show verdict) $
                        isRunning === (age > (0 :: Int) && (not wants || (not replay && have == labels)))
        , testCase "the reason a document was refused is among the last words" $
            assertEqual
                ""
                ["follow: refusing the document for web (sha256=00):", "Error in $.x: no", "follow: no document for db"]
                (followLines ["serve: up", "follow: refusing the document for web (sha256=00):", "Error in $.x: no", "[ab] ran", "follow: 2 failed round(s) in a row; next in 4s", "[ab] ran", "follow: no document for db", "x"])
        , testCase "a service that stopped is not waited for" $ do
            assertEqual "failed" (Stopped "failed (exit-code)") (judge True labels ["ActiveState=failed", "Result=exit-code"] Nothing)
            assertEqual "between two attempts" (NotYet "it was activating") (judge True labels ["ActiveState=activating"] Nothing)
            assertBool "no answer" (case judge True labels [] Nothing of NotYet _ -> True; _ -> False)
        , testCase "the state directory: only one salmon made is used, and removed" $ withSystemTempDirectory "salmon-follow" $ \dir -> do
            let up_ = UpDown.upTree silent (pure . runIdentity) . stateDir
                down_ = UpDown.downTree silent (pure . runIdentity) . stateDir
                is what wanted act = act >>= assertEqual what wanted
                (a, b, c, l) = (dir </> "p" </> "a", dir </> "b", dir </> "c", dir </> "l")
            is "nothing to remove" True (down_ a)
            is "made" True (up_ a)
            writeFile (a </> "kept") "x"
            is "used again" True (up_ a)
            assertBool "emptied" =<< doesFileExist (a </> "kept")
            createDirectory b >> writeFile (b </> "theirs") "x"
            is "someone's" False (up_ b)
            is "someone's, removed" False (down_ b)
            createDirectory c >> copyFile (a </> ".salmon-follow") (c </> ".salmon-follow")
            is "another's claim" False (down_ c)
            createDirectoryLink a l
            is "a link" False (down_ l)
            is "removed" True (down_ a)
            assertBool "left" . not =<< doesPathExist a
            assertBool "gone" =<< doesFileExist (b </> "theirs")
        , testCase "git reads the login from the file, and a refusal leaves it there" gitReadsLogin
        ]
  where
    labels = ["web", "canary"]
    shown st = ["ActiveState=" <> st, "InactiveExitTimestamp=Thu 1970-01-01 00:01:40.000000 UTC"]

status :: Int -> Text -> [Text] -> StatusSink.Document
status at mode have =
    StatusSink.Document "h" (posixSecondsToUTCTime (fromIntegral at)) mode [AppliedDocument l (l <> "@1") "00" (posixSecondsToUTCTime 0) | l <- have] Aeson.Null Nothing Nothing Nothing [] Nothing []

gitReadsLogin :: IO ()
gitReadsLogin = withSystemTempDirectory "salmon-follow" $ \dir ->
    findExecutable "git" >>= \case
        Nothing -> skip "git is not on PATH"
        Just _ -> do
            let file = dir </> "login"
                line = "https://robot:tok%2Fen@git.example\n"
            writeFile file line
            env0 <- getEnvironment
            let f = plain{follow_registry = "git+https://git.example/f.git", follow_credential = Just file}
                environment = [(Text.unpack k, Text.unpack v) | (k, v) <- credentialEnv f] <> [("HOME", dir), ("GIT_CONFIG_NOSYSTEM", "1"), ("GIT_TERMINAL_PROMPT", "0")] <> [kv | kv@(k, _) <- env0, k `notElem` ["HOME"]]
                git args = readCreateProcessWithExitCode ((proc "git" args){env = Just environment, cwd = Just dir})
            (code, out, err) <- git ["credential", "fill"] "protocol=https\nhost=git.example\n\n"
            assertEqual err ExitSuccess code
            assertBool out ("username=robot" `elem` lines out && "password=tok/en" `elem` lines out)
            void (git ["credential", "reject"] out)
            assertEqual "still there" line =<< readFile file

skip :: String -> IO ()
skip why = hPutStrLn stderr ("SKIPPED: " <> why <> "; this test needs it to run for real")

-------------------------------------------------------------------------------

userTests :: TestTree
userTests =
    sequentialTestGroup
        "FollowService (user scope, Layer 2)"
        AllFinish
        [ testCaseSteps "publish, change, crash, another binary, down" lifeCycle
        , testCaseSteps "a document that names another binary: same service process, nothing restarted" switchesBinary
        , testCaseSteps "a registry that is away at the first start" startsAlone
        , testCaseSteps "a git registry that wants a login" withLogin
        ]

data Rig = Rig
    { rig_dir :: FilePath
    , rig_unit_dir :: FilePath
    , rig_unit :: String
    , rig_name :: Text
    , rig_fixture :: FilePath
    , rig_key :: Signature.PrivateKey
    }

withRig :: (Rig -> IO ()) -> IO ()
withRig act = do
    uid <- getRealUserID
    (code, out, _) <- askUserManager
    unitDir <- getXdgDirectory XdgConfig ("systemd" </> "user")
    present <- doesDirectoryExist unitDir
    fixture <- findExecutable "salmon-ops-serve-fixture"
    case fixture of
        _ | uid == 0 -> skip "running as root, not as a user with a systemd manager"
        _ | code /= ExitSuccess && lines out `notElem` [["degraded"], ["starting"]] -> skip "no `systemd --user` manager is answering"
        _ | not present -> skip (unitDir <> " does not exist")
        Nothing -> skip "salmon-ops-serve-fixture is not on PATH (cabal test puts it there)"
        Just bin -> do
            now <- getPOSIXTime
            pid <- getProcessID
            let name = "t" <> showHex (floor (now * 1000) :: Integer) "" <> "-" <> show pid
                unit = "salmon-follow-" <> name <> ".service"
                clean = do
                    void (systemctl ["disable", "--now", unit])
                    forM_ [unitDir </> unit, unitDir </> "default.target.wants" </> unit] $ \p -> void (readProcessWithExitCode "rm" ["-f", p] "")
                    void (systemctl ["daemon-reload"])
                    void (systemctl ["reset-failed", unit])
            withSystemTempDirectory "salmon-follow" $ \dir -> do
                key <- Signature.generateKeyPair
                act (Rig dir unitDir unit (Text.pack name) bin key) `finally` clean

systemctl :: [String] -> IO (ExitCode, String, String)
systemctl args = readProcessWithExitCode "systemctl" ("--user" : args) ""

property :: Rig -> String -> IO String
property rig name = do
    (_, out, _) <- systemctl ["show", rig.rig_unit, "--property=" <> name, "--value"]
    pure (concat (take 1 (lines out)))

follower :: Rig -> Follower
follower rig =
    plain
        { follow_name = rig.rig_name
        , follow_scope = UserScope
        , follow_program = AtPath rig.rig_fixture
        , follow_registry = Text.pack (rig.rig_dir </> "registry")
        , follow_labels = ["web"]
        , follow_keys = [FollowKey (Just "web") (Signature.publicKeyText (Signature.publicKey rig.rig_key))]
        , follow_every = Just 1
        , follow_wait = 30
        }

placeFor :: Rig -> Place
placeFor rig = Place rig.rig_unit_dir (rig.rig_dir </> "state")

-- | Whether it worked, and what the nodes said and failed with.
applying :: Bool -> Rig -> Follower -> IO (Bool, String)
applying up_ rig f = do
    said <- newIORef []
    let keep :: (Show a) => Reporter a
        keep = ReporterM (\x -> modifyIORef' said (show x :))
        graph = followService keep [] (placeFor rig) f
    ok <-
        NodeLog.withSink keep $
            if up_ then UpDown.upTree keep (pure . runIdentity) graph else UpDown.downTree keep (pure . runIdentity) graph
    (,) ok . unlines . reverse <$> readIORef said

expect :: Bool -> IO (Bool, String) -> IO String
expect wanted act = do
    (ok, said) <- act
    assertBool said (ok == wanted)
    pure said

-- | A document of one bundle of files, signed for @web@.
document :: Rig -> Bool -> Text -> [String] -> IO LByteString.ByteString
document rig signed name files = do
    let doc = Aeson.encode (Follow.Document name [Follow.SeedWords (["--dir", rig.rig_dir, "--name", "applied"] <> concat [["--file", f] | f <- files])] Nothing)
    if signed
        then either (assertFailure . Text.unpack) pure =<< Signature.signDocumentFor rig.rig_key (either (const Nothing) Just (Follow.mkLabel "web")) doc
        else pure doc

publish :: Rig -> Bool -> Text -> [String] -> IO ()
publish rig signed name files = do
    createDirectoryIfMissing True (rig.rig_dir </> "registry")
    StatusSink.writeAtomically (rig.rig_dir </> "registry" </> "web.json") =<< document rig signed name files

applied :: Rig -> IO [FilePath]
applied rig = do
    there <- doesDirectoryExist (rig.rig_dir </> "applied")
    if there then listDirectory (rig.rig_dir </> "applied") else pure []

eventually :: String -> IO Bool -> IO ()
eventually what probe = go (120 :: Int)
  where
    go 0 = assertFailure ("never: " <> what)
    go n = probe >>= \ok -> unless ok (threadDelay 250000 >> go (n - 1))

lifeCycle :: (String -> IO ()) -> IO ()
lifeCycle step = withRig $ \rig -> do
    let f = follower rig
        paths = pathsOf (placeFor rig) f
        invocation = property rig "InvocationID"
        has files = (\there -> length there == length files && all (`elem` there) files) <$> applied rig
        unitFile = rig.rig_unit_dir </> rig.rig_unit

    step "installed: the service runs and has applied the published document"
    publish rig True "web@1" ["a", "b"]
    said1 <- expect True (applying True rig f)
    assertBool said1 ("web (document web@1)" `Text.isInfixOf` Text.pack said1)
    eventually "a and b are there" (has ["a", "b"])
    first <- invocation
    assertEqual "enabled" "enabled" =<< property rig "UnitFileState"

    step "installed again: nothing is written or restarted"
    let written = traverse (fmap fileID . getFileStatus) (unitFile : paths.path_binary : map snd paths.path_keys)
    before <- written
    void (expect True (applying True rig f))
    assertEqual "the same files" before =<< written
    assertEqual "the same process" first =<< invocation

    step "a change is published, and applied"
    publish rig True "web@2" ["b", "c"]
    eventually "c is there and a is gone" (has ["b", "c"])

    step "a document nobody signed is not"
    publish rig False "web@3" ["d"]
    threadDelay 9000000
    assertBool "d was applied" =<< has ["b", "c"]
    assertEqual "still the same process" first =<< invocation

    step "killed, with its registry away: it comes back, and does again what it had kept"
    renameDirectory (rig.rig_dir </> "registry") (rig.rig_dir </> "away")
    removeFile (rig.rig_dir </> "applied" </> "c")
    void (systemctl ["kill", "--signal=KILL", "--kill-whom=main", rig.rig_unit])
    eventually "c is back" (has ["b", "c"])
    second <- invocation
    assertBool "a new process" (second /= first)
    renameDirectory (rig.rig_dir </> "away") (rig.rig_dir </> "registry")
    publish rig True "web@4" ["c"]
    eventually "the registry is followed again" (has ["c"])

    step "another binary, that does not run: refused, the old one goes on"
    let broken = rig.rig_dir </> "broken"
        newer = rig.rig_dir </> "newer"
    writeFile broken "#!/bin/sh\nexit 3\n"
    old <- fileID <$> getFileStatus paths.path_binary
    refusal <- expect False (applying True rig f{follow_program = AtPath broken})
    assertBool refusal ("nothing was replaced" `Text.isInfixOf` Text.pack refusal)
    assertEqual "the old binary" old . fileID =<< getFileStatus paths.path_binary
    assertEqual "the old process" second =<< invocation

    step "another binary, that runs: one restart, while the old one was running"
    copyFile rig.rig_fixture newer
    appendFile newer "x"
    let f' = f{follow_program = AtPath newer}
    void (expect True (applying True rig f'))
    third <- invocation
    assertBool "a new process" (third /= second)
    void (expect True (applying True rig f'))
    assertEqual "and only one" third =<< invocation
    eventually "still applied" (has ["c"])

    step "nothing public holds the key"
    (_, journal, _) <- readProcessWithExitCode "journalctl" ["--user", "-u", rig.rig_unit, "-o", "cat", "--no-pager"] ""
    unit <- readFile unitFile
    let x = Text.takeWhile (/= '"') (Text.drop 5 (snd (Text.breakOn "\"x\":\"" (Signature.publicKeyText (Signature.publicKey rig.rig_key)))))
        digest = Signature.keyId (Signature.publicKey rig.rig_key)
    assertBool "the key was found" (Text.length x == 43)
    forM_ [("the unit", unit), ("the reports", said1 <> refusal), ("the journal", journal)] $ \(what, t) ->
        assertBool (what <> " holds the key") (not (x `Text.isInfixOf` Text.pack t))
    forM_ [("the unit", unit), ("the reports", said1 <> refusal)] $ \(what, t) ->
        assertBool (what <> " holds its digest") (not (digest `Text.isInfixOf` Text.pack t))

    step "taken back: the service and its directory, and nothing else"
    void (expect True (applying False rig f'))
    assertEqual "unknown to systemd, or stopped" "inactive" =<< property rig "ActiveState"
    forM_ [unitFile, rig.rig_unit_dir </> "default.target.wants" </> rig.rig_unit, paths.path_state] $ \p ->
        assertBool (p <> " is left") . not =<< doesPathExist p
    assertBool "what the document made stays" =<< has ["c"]
    assertBool "so does the registry" =<< doesFileExist (rig.rig_dir </> "registry" </> "web.json")
    void (expect True (applying False rig f'))

switchesBinary :: (String -> IO ()) -> IO ()
switchesBinary step = withRig $ \rig -> do
    let f = (follower rig){follow_switch = True}
        paths = pathsOf (placeFor rig) f
        standing = traverse (property rig) ["MainPID", "InvocationID", "NRestarts", "ExecMainStartTimestampMonotonic"]
        newer = rig.rig_dir </> "newer"
        -- the document as published, naming the newer binary
        naming at name files digest = do
            plainDoc <- document rig False name files
            size <- getFileSize newer
            let extra =
                    [ "published" Aeson..= (at :: Text)
                    , "binary" Aeson..= Switch.binaryMember (Map.fromList [(Platform.platformName Platform.localPlatform, Switch.Named (Text.pack ("file://" <> newer)) digest (fromIntegral size))])
                    ]
            whole <- case Aeson.decode plainDoc of
                Just (Aeson.Object o) -> pure (Aeson.encode (Aeson.Object (o <> KeyMap.fromList extra)))
                _ -> assertFailure "no object"
            signed <- either (assertFailure . Text.unpack) pure =<< Signature.signDocumentFor rig.rig_key (either (const Nothing) Just (Follow.mkLabel "web")) whole
            StatusSink.writeAtomically (rig.rig_dir </> "registry" </> "web.json") signed
        running = do
            pid <- property rig "MainPID"
            digestBytes <$> LByteString.readFile ("/proc/" <> pid <> "/exe")
        -- while systemd starts it the process may be unreadable, or not there yet
        runs program = handle (\e -> const (pure False) (e :: IOException)) ((== program) <$> running)

    step "installed, with the switch"
    publish rig True "web@1" ["a"]
    void (expect True (applying True rig f))
    before <- standing
    old <- running

    copyFile rig.rig_fixture newer
    appendFile newer "x"
    new <- digestBytes <$> LByteString.readFile newer

    step "a digest that is not the file's: the old one stays, and the status says why"
    naming "2026-01-01T00:00:00Z" "web@2" ["b"] (Text.replicate 64 "a")
    eventually "said" (Text.isInfixOf "is not what the document signs" . Text.pack <$> readFile' paths.path_status)
    assertEqual "the same process" before =<< standing
    assertEqual "the same program" old =<< running
    assertEqual "" ["a"] =<< applied rig

    step "the right one: it applies the document, in the same process"
    naming "2026-01-02T00:00:00Z" "web@3" ["b"] new
    eventually "the new program" (runs new)
    eventually "b is there" (elem "b" <$> applied rig)
    assertEqual "systemd saw nothing" before =<< standing
    void (expect True (applying True rig f))
    assertEqual "nor did another run of the installer" before =<< standing

    step "the service restarted: the installed binary starts, and becomes the one chosen"
    void (systemctl ["restart", rig.rig_unit])
    eventually "the new program" (runs new)
    void (expect True (applying False rig f))
    assertBool "the state is left" . not =<< doesPathExist paths.path_state
  where
    readFile' p = Text.unpack <$> Text.readFile p

startsAlone :: (String -> IO ()) -> IO ()
startsAlone step = withRig $ \rig -> do
    let f = follower rig
    step "no registry: the run fails and says why, the service stays"
    said <- expect False (applying True rig f{follow_wait = 1})
    forM_ ["is installed and keeps trying", "no document for web", "registry directory does not exist"] $ \w -> assertBool said (w `Text.isInfixOf` Text.pack said)
    assertEqual "" "active" =<< property rig "ActiveState"
    first <- property rig "InvocationID"

    step "waiting for no document: that is no failure"
    void (expect True (applying True rig f{follow_wait = 0}))

    step "the registry comes: applied with nobody's help, and the next run says so"
    publish rig True "web@1" ["a"]
    eventually "a is there" ((== ["a"]) <$> applied rig)
    void (expect True (applying True rig f))
    assertEqual "never restarted" first =<< property rig "InvocationID"
    void (expect True (applying False rig f))

withLogin :: (String -> IO ()) -> IO ()
withLogin step = withRig $ \rig -> do
    tools <- traverse findExecutable ["git", "python3"]
    if any (== Nothing) tools
        then skip "git or python3 is not on PATH"
        else do
            let work = rig.rig_dir </> "work"
                login = rig.rig_dir </> "login"
                git args = do
                    (code, _, err) <- readProcessWithExitCode "git" (["-C", work, "-c", "user.name=t", "-c", "user.email=t@example", "-c", "commit.gpgsign=false"] <> args) ""
                    assertEqual (unwords args <> ": " <> err) ExitSuccess code
                push name files = do
                    LByteString.writeFile (work </> "web.json") =<< document rig True name files
                    git ["add", "."]
                    git ["commit", "-q", "-m", "x"]
                    git ["update-server-info"]
            createDirectory work
            git ["init", "-q", "-b", "main"]
            push "web@1" ["a"]
            writeFile (rig.rig_dir </> "server.py") server
            bracket (startServer (rig.rig_dir </> "server.py") (work </> ".git")) (\(_, h) -> terminateProcess h >> waitForProcess h) $ \(out, _) -> do
                port <- hGetLine out
                let f = (follower rig){follow_registry = Text.pack ("git+http://127.0.0.1:" <> port <> "/#main"), follow_credential = Just login}

                step "no credential there: said, and nothing installed"
                missing <- expect False (applying True rig f)
                assertBool missing ("the registry's credential is not there" `Text.isInfixOf` Text.pack missing)
                assertBool "a unit" . not =<< doesFileExist (rig.rig_unit_dir </> rig.rig_unit)

                step "open to others: refused"
                writeFile login ("http://robot:s3cr3t-token@127.0.0.1:" <> port <> "\n")
                setFileMode login 0o644
                void (expect False (applying True rig f))

                step "there: cloned with it, then a change"
                setFileMode login 0o600
                said <- expect True (applying True rig f)
                eventually "a is there" ((== ["a"]) <$> applied rig)
                push "web@2" ["b"]
                eventually "b is there" ((== ["b"]) <$> applied rig)

                step "the token is nowhere to be read"
                (_, journal, _) <- readProcessWithExitCode "journalctl" ["--user", "-u", rig.rig_unit, "-o", "cat", "--no-pager"] ""
                unit <- readFile (rig.rig_unit_dir </> rig.rig_unit)
                (_, config, _) <- readProcessWithExitCode "grep" ["-r", "s3cr3t", rig.rig_dir </> "state"] ""
                forM_ [said, missing, journal, unit, config] $ \t -> assertBool t (not ("s3cr3t" `Text.isInfixOf` Text.pack t))

                step "taken back, the checkout too; the credential stays"
                void (expect True (applying False rig f))
                assertBool "the state is left" . not =<< doesPathExist (rig.rig_dir </> "state" </> Text.unpack rig.rig_name)
                assertBool "the credential is gone" =<< doesFileExist login
  where
    startServer :: FilePath -> FilePath -> IO (Handle, ProcessHandle)
    startServer script root = do
        (_, out, _, h) <- createProcess (proc "python3" ["-I", script, root]){std_in = NoStream, std_out = CreatePipe, std_err = NoStream}
        maybe (assertFailure "no output") (\o -> pure (o, h)) out

    server =
        unlines
            [ "import base64, functools, http.server, sys"
            , "want = 'Basic ' + base64.b64encode(b'robot:s3cr3t-token').decode()"
            , "class H(http.server.SimpleHTTPRequestHandler):"
            , "    def log_message(self, *a):"
            , "        pass"
            , "    def do_GET(self):"
            , "        if self.headers.get('Authorization') != want:"
            , "            self.send_response(401)"
            , "            self.send_header('WWW-Authenticate', 'Basic realm=\"x\"')"
            , "            self.send_header('Content-Length', '0')"
            , "            self.end_headers()"
            , "        else:"
            , "            super().do_GET()"
            , "s = http.server.ThreadingHTTPServer(('127.0.0.1', 0), functools.partial(H, directory=sys.argv[1]))"
            , "print(s.server_address[1], flush=True)"
            , "s.serve_forever()"
            ]
