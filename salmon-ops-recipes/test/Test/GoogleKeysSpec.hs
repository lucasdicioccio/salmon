{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | agents-exe's keys from Google Secret Manager ('FromGoogle'), against a
stand-in for @gcloud@ that keeps secrets, their versions and who may read them
in a directory. Nothing here talks to Google: what the stand-in says on a
refusal is written from Google's documentation and gcloud's message format.
-}
module Test.GoogleKeysSpec (tests, userTests) where

import Control.Exception (bracket, try)
import Control.Monad (foldM, forM, forM_, unless, void)
import qualified Data.Aeson as Aeson
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Char8 as C8
import Data.Either (isLeft, isRight)
import Data.List (isInfixOf, isPrefixOf, nub, sort)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Data.Time.Clock.POSIX (getPOSIXTime)
import Numeric (showHex)
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, doesPathExist, getXdgDirectory, XdgDirectory (XdgConfig), removeFile)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
import System.Posix.Files (fileID, getFileStatus)
import System.Posix.Process (getProcessID)
import System.Posix.User (getRealUserID)
import System.Process (CmdSpec (..), cmdspec, readProcessWithExitCode)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase, testCaseSteps)
import Test.Tasty.QuickCheck (Gen, arbitrary, choose, conjoin, counterexample, cover, elements, forAll, frequency, ioProperty, listOf, listOf1, oneof, property, sublistOf, testProperty, vectorOf, withMaxSuccess, (===))

import Salmon.Builtin.Extension
import Salmon.Builtin.Nodes.Binary (prepare)
import qualified Salmon.Builtin.Nodes.Filesystem as FS
import Salmon.Builtin.Nodes.Gcp.Core (Project (..))
import qualified Salmon.Builtin.Nodes.Gcp.Iam as Iam
import Salmon.Builtin.Nodes.Gcp.SecretManager (SecretAccess (..), accessEnvironment, accessSecretVersion, accessTrouble)
import qualified Salmon.Builtin.Nodes.Gcp.SecretManager as SecretManager
import qualified Salmon.Builtin.Nodes.Systemd as Systemd
import Salmon.Op.Track (Track (..))
import Salmon.Reporter (silent)
import SreBox.AgentsExe

import Test.Harness (askUserManager, runDown, runUp, runUpCapturing, withTempDir, writeExecutable)

-------------------------------------------------------------------------------
-- The stand-in

machine, federated :: Text
machine = "serviceAccount:agents@made-up-project.iam.gserviceaccount.com"
federated = "principal://iam.googleapis.com/projects/1/locations/global/workloadIdentityPools/made-up/subject/server"

{- | @DIR\/PROJECT\/SECRET\/@ has @N@ (a version's bytes), @N.off@ (it is
disabled) and @readers@. @DIR\/machine@ is who the machine is; a credential file
has the name of who it is for. @DIR\/down@: nobody answers.
-}
withGoogle :: (FilePath -> IO a) -> IO a
withGoogle act = withTempDir $ \dir -> do
    writeExecutable (dir </> "gcloud") . unlines $
        [ "#!/bin/sh"
        , "D=" <> dir
        , "echo \"$*\" >> \"$D/asked\""
        , "echo \"$CLOUDSDK_CONFIG $(stat -c %a \"$CLOUDSDK_CONFIG\" 2>&1)\" >> \"$D/configs\""
        , "say() { echo \"ERROR: (gcloud.secrets.versions.access) $1 zq-said-by-gcloud\" >&2; exit 1; }"
        , "case \"$1 $2 $3\" in"
        , "'secrets versions access')"
        , "    [ \"$5 $7 $9\" = '--secret --project --quiet' ] && [ $# = 9 ] || exit 2"
        , "    [ -e \"$D/down\" ] && say 'Unable to reach the server'"
        , "    if [ -n \"$CLOUDSDK_AUTH_CREDENTIAL_FILE_OVERRIDE\" ]; then who=$(cat \"$CLOUDSDK_AUTH_CREDENTIAL_FILE_OVERRIDE\")"
        , "    elif [ -e \"$D/machine\" ]; then who=$(cat \"$D/machine\")"
        , "    else say 'You do not currently have an active account selected.'; fi"
        , "    S=\"$D/$8/$6\"; v=$4"
        , "    grep -qxF \"$who\" \"$S/readers\" 2>/dev/null || say 'PERMISSION_DENIED: Permission denied on resource (or it may not exist).'"
        , "    [ \"$v\" = latest ] && v=$(ls \"$S\" | grep -x '[0-9]*' | sort -n | tail -1)"
        , "    { [ -n \"$v\" ] && [ -e \"$S/$v\" ]; } || say 'NOT_FOUND: Secret Version not found.'"
        , "    [ -e \"$S/$v.off\" ] && say 'FAILED_PRECONDITION: Secret Version is in DISABLED state.'"
        , "    cat \"$S/$v\" ;;"
        , "'secrets add-iam-policy-binding '*)"
        , "    [ \"$4 $6 $8 $9\" = '--project --member --role roles/secretmanager.secretAccessor' ] || exit 2"
        , "    mkdir -p \"$D/$5/$3\"; echo \"$7\" >> \"$D/$5/$3/readers\" ;;"
        , "*) exit 2 ;;"
        , "esac"
        ]
    act dir

project_ :: Text
project_ = "made-up-project"

at :: Text -> GoogleSecret
at name = GoogleSecret project_ name "latest" Nothing Nothing

gcloudOf :: FilePath -> FilePath
gcloudOf dir = dir </> "gcloud"

secretDir :: FilePath -> Text -> FilePath
secretDir dir name = dir </> Text.unpack project_ </> Text.unpack name

-- | A secret the machine may read, without a version.
aSecret :: FilePath -> Text -> IO ()
aSecret dir name = do
    createDirectoryIfMissing True (secretDir dir name)
    writeFile (secretDir dir name </> "readers") (Text.unpack machine <> "\n")

version :: FilePath -> Text -> Int -> ByteString.ByteString -> IO ()
version dir name n = ByteString.writeFile (secretDir dir name </> show n)

asked :: FilePath -> IO [String]
asked dir = do
    there <- doesPathExist (dir </> "asked")
    if there then lines . C8.unpack <$> ByteString.readFile (dir </> "asked") else pure []

-------------------------------------------------------------------------------

tests :: TestTree
tests =
    testGroup
        "agents-exe's keys from Google Secret Manager"
        [ testCase "a secret is named with its project; the version is the latest unless said" $ do
            assertEqual "" (Right (FromGoogle (at "llm-main"))) (Aeson.eitherDecode "{\"google\":{\"project\":\"made-up-project\",\"secret\":\"llm-main\"}}")
            let whole = FromGoogle (GoogleSecret project_ "llm-main" "3" (Just "/etc/agents-google.json") (Just machine))
            assertEqual "" (Just whole) (Aeson.decode (Aeson.encode whole))
            forM_ ["{\"google\":{\"project\":\"p\"}}", "{\"google\":{\"secret\":\"s\"}}", "{\"google\":{\"project\":\"p\",\"secret\":\"s\",\"key\":\"x\"}}", "{\"file\":\"/a\",\"google\":{\"project\":\"p\",\"secret\":\"s\"}}"] $ \s ->
                assertBool (show s) (isLeft (Aeson.eitherDecode s :: Either String KeySource))
        , testCase "what is no name, or lets in more than one machine, is refused" $ do
            assertEqual "" [] (agentsProblems (declared [at "llm-main", (at "b"){google_version = "12", google_credential = Just "/etc/c.json", google_reader = Just federated}]))
            forM_
                [ (at "a"){google_project = "Made-Up"}
                , (at "a"){google_project = ""}
                , (at "a"){google_project = "p/secrets/other"}
                , at "--impersonate-service-account=x"
                , at "a/versions/1"
                , at ""
                , (at "a"){google_version = "-1"}
                , (at "a"){google_version = "1 2"}
                , (at "a"){google_credential = Just "c.json"}
                ]
                (\s -> assertBool (show s) (not (null (agentsProblems (declared [s])))))
            forM_ ["allUsers", "allAuthenticatedUsers", "user:me@example.org", "group:us@example.org", "domain:example.org", "principalSet://iam.googleapis.com/projects/1/locations/global/workloadIdentityPools/made-up/*", "principal://iam.googleapis.com/", "serviceAccount:", "serviceAccount:a@b c", "agents@example.org"] $ \who ->
                assertBool (Text.unpack who) (not (null (agentsProblems (declared [(at "a"){google_reader = Just who}]))))
        , testProperty "an accepted name is one word of the command line, and no option of it" $ forAll ((,,) <$> anyName <*> anyName <*> anyName) $ \(p, s, v) ->
            let accepted = null (agentsProblems (declared [GoogleSecret p s v Nothing Nothing]))
                safe w = not ("-" `Text.isPrefixOf` w) && not (Text.null w) && not (Text.any (`elem` (" /\n\t=@:" :: String)) w)
             in cover 20 accepted "accepted" (not accepted || all safe [p, s, v])
        , testCase "an answer that is not a key is a failure, in words of ours" $ withGoogle $ \dir -> do
            aSecret dir "a"
            let reading = readKeyWith (gcloudOf dir) . FromGoogle
                refused what s = do
                    got <- reading s
                    case got of
                        Right _ -> assertFailure ("it was read: " <> show what)
                        Left why -> do
                            assertBool (show why) (what `Text.isInfixOf` why)
                            assertBool (show why) (not ("zq" `Text.isInfixOf` why))
            refused "signed in" (at "a")
            writeFile (dir </> "machine") (Text.unpack machine)
            refused "NOT_FOUND" (at "a")
            forM_ ["", "\n", "zq1 zq2", "zq1\nzq2"] $ \bytes -> version dir "a" 1 bytes >> refused "the version latest of the secret a is" (at "a")
            version dir "a" 1 "zq-first\n"
            assertEqual "" (Right "zq-first") =<< reading (at "a")
            version dir "a" 2 "zq-second"
            assertEqual "" (Right "zq-second") =<< reading (at "a")
            assertEqual "a version by its number" (Right "zq-first") =<< reading (at "a"){google_version = "1"}
            writeFile (secretDir dir "a" </> "2.off") ""
            refused "disabled or destroyed" (at "a")
            refused "PERMISSION_DENIED" (at "b")
            refused "no credential at /nowhere/c.json" (at "a"){google_credential = Just "/nowhere/c.json"}
            writeFile (dir </> "down") ""
            refused "exit 1" (at "a")
            none <- readKeyWith (dir </> "no-gcloud") (FromGoogle (at "a"))
            assertEqual "" (Left "the version latest of the secret a: gcloud could not be run") none
        , testCase "the machine signs in with the credential named, in a private directory that is gone afterwards" $ withGoogle $ \dir -> do
            createDirectoryIfMissing True (secretDir dir "a")
            writeFile (secretDir dir "a" </> "readers") (Text.unpack federated <> "\n")
            version dir "a" 1 "zq-first"
            writeFile (dir </> "machine") (Text.unpack machine)
            writeFile (dir </> "credential.json") (Text.unpack federated)
            let access = SecretAccess (Project project_) "a" "latest"
            assertBool "the machine itself may not" . isLeft =<< accessSecretVersion (gcloudOf dir) (access Nothing)
            assertEqual "" (Right "zq-first") =<< accessSecretVersion (gcloudOf dir) (access (Just (dir </> "credential.json")))
            configs <- map words . lines . C8.unpack <$> ByteString.readFile (dir </> "configs")
            assertEqual "one each" 2 (length (nub configs))
            forM_ configs $ \line -> case line of
                [path, mode] -> do
                    assertEqual "" "700" mode
                    assertEqual path False =<< doesPathExist path
                _ -> assertFailure (show line)
        , testProperty "nobody else's sign-in is used, and the rest of the environment is as it was" $ forAll (listOf ((,) <$> anyVariable <*> elements ["x", "/y"])) $ \inherited -> forAll (elements [Nothing, Just "/etc/c.json"]) $ \credential ->
            let made = accessEnvironment credential "/tmp/own" inherited
                google name = "CLOUDSDK_" `isPrefixOf` name || "GOOGLE_" `isPrefixOf` name
                ours = [("CLOUDSDK_CONFIG", "/tmp/own"), ("CLOUDSDK_CORE_DISABLE_FILE_LOGGING", "1"), ("CLOUDSDK_CORE_DISABLE_PROMPTS", "1")] <> [("CLOUDSDK_AUTH_CREDENTIAL_FILE_OVERRIDE", c) | Just c <- [credential]]
             in conjoin
                    [ filter (not . google . fst) made === filter (not . google . fst) inherited
                    , sort (filter (\(n, _) -> google n && n /= "CLOUDSDK_PYTHON") made) === sort ours
                    ]
        , testProperty "what gcloud says is never repeated" $ forAll (vectorOf 24 (elements ['A' .. 'Z'])) $ \secret -> forAll (elements ["", "PERMISSION_DENIED: ", "NOT_FOUND ", "FAILED_PRECONDITION", "invalid_grant", "UNAUTHENTICATED"]) $ \status n ->
            let why = Text.unpack (accessTrouble n (C8.pack (status <> secret))) in counterexample why (not (secret `isInfixOf` why))
        , testProperty "pass after pass: a new version is written once, the same one never, an unclear answer leaves the file" . withMaxSuccess 25 $ forAll (listOf1 anyStep) $ \steps -> ioProperty $ withGoogle $ \dir -> do
            writeFile (dir </> "machine") (Text.unpack machine)
            mapM_ (aSecret dir) secretNames
            writeFile (dir </> "sent") "zq-sent-over-ssh\n"
            let file = dir </> "keys.json"
                keys = [Key name (FromGoogle (at name)) | name <- secretNames] <> [Key "sent" (FromFile (dir </> "sent"))]
                node = keyFile (readKeyWith (gcloudOf dir)) (FS.Ownership Nothing Nothing (Just 0o400)) file keys
                pass (model, before, bad) step = do
                    let next = afterStep step model
                    applyStep dir model step
                    said <- show <$> runUpCapturing node
                    now <- stateOf file
                    let wanted = expected next
                        fine = case (wanted, before, now) of
                            (Just bytes, Just (was, i), Just (is, j)) -> is == bytes && (if was == bytes then i == j else i /= j)
                            (Just bytes, Nothing, Just (is, _)) -> is == bytes
                            (Nothing, _, _) -> now == before
                            _ -> False
                        quiet = not (any (`isInfixOf` said) ["zq-"])
                    pure (next, now, bad <> [(step, "file" :: String) | not fine] <> [(step, "it says a key") | not quiet])
            (_, _, bad) <- foldM pass (Model (Map.fromList [(n, (Map.empty, [])) | n <- secretNames]) False, Nothing, []) (map (\n -> New n 0) secretNames <> steps)
            requests <- asked dir
            pure $
                conjoin
                    [ bad === []
                    , counterexample "it asks for the declared versions and nothing else" $
                        nub (sort requests) === sort [unwords ["secrets versions access latest --secret", Text.unpack n, "--project", Text.unpack project_, "--quiet"] | n <- secretNames]
                    ]
        , testProperty "a reader is let into the secrets of its keys, and into nothing else" . withMaxSuccess 25 $ forAll anyReaders $ \declaredKeys -> ioProperty $ withGoogle $ \dir -> do
            let everything = [(p, s) | p <- ["made-up-project", "other-project"], s <- ["a", "b", "c"]]
                a = declared [(at s){google_project = p, google_reader = who} | (p, s, who) <- declaredKeys]
                argvs = [args | b <- readerBindings a, RawCommand _ args <- [cmdspec (prepare Iam.iamCommand (Iam.IamPolicyAddBinding b))]]
            forM_ everything $ \(p, s) -> do
                createDirectoryIfMissing True (dir </> Text.unpack p </> Text.unpack s)
                writeFile (dir </> Text.unpack p </> Text.unpack s </> "1") "zq-key"
            granted <- forM argvs $ \args -> (\(code, _, _) -> code) <$> readProcessWithExitCode (gcloudOf dir) args ""
            may <- forM [(who, p, s) | who <- [machine, federated], (p, s) <- everything] $ \(who, p, s) -> do
                writeFile (dir </> "machine") (Text.unpack who)
                got <- accessSecretVersion (gcloudOf dir) (SecretAccess (Project p) s "latest" Nothing)
                pure ((who, p, s), isRight got)
            pure $
                conjoin
                    [ agentsProblems a === []
                    , property (all (== ExitSuccess) granted)
                    , length (readersGranted silent ignoreTrack a) === length (nub [(p, s, who) | (p, s, Just who) <- declaredKeys])
                    , sort [k | (k, True) <- may] === sort (nub [(who, p, s) | (p, s, Just who) <- declaredKeys])
                    ]
        , testCase "the read is a command the stand-in and gcloud's reference both know" $
            case cmdspec (prepare SecretManager.secretManagerCommand (SecretManager.VersionsAccess (Project project_) "a" "latest")) of
                RawCommand program args -> assertEqual "" ("gcloud", words "secrets versions access latest --secret a --project made-up-project --quiet") (program, args)
                other -> assertFailure (show other)
        ]

declared :: [GoogleSecret] -> Agents
declared secrets =
    Agents
        { agents_name = "agents-exe"
        , agents_url = "https://agents.proj.example.org"
        , agents_binary = "/tmp/agents-exe"
        , agents_port = 8377
        , agents_proxy_group = "www-data"
        , agents_endpoints = [Endpoint "main" "https://llm.example.org/v1" (Just "k0") Nothing]
        , agents_keys = [Key (Text.pack ('k' : show n)) (FromGoogle s) | (n, s) <- zip [0 :: Int ..] secrets]
        , agents_agents = [Agent "chat" "answers" ["You answer."] "main" "big-model" Nothing Nothing Nothing Nothing]
        , agents_sessions = Nothing
        }

anyName :: Gen Text
anyName = Text.pack <$> frequency [(8, (:) <$> choose ('a', 'z') <*> (take 20 <$> listOf (elements "abz09-"))), (2, listOf1 (elements "abZ_-")), (1, take 5 <$> arbitrary), (1, listOf (elements "a -/=@:\n"))]

anyVariable :: Gen String
anyVariable = elements ["PATH", "HOME", "LANG", "https_proxy", "CLOUDSDK_CONFIG", "CLOUDSDK_CORE_ACCOUNT", "CLOUDSDK_AUTH_ACCESS_TOKEN_FILE", "CLOUDSDK_AUTH_IMPERSONATE_SERVICE_ACCOUNT", "CLOUDSDK_PYTHON", "GOOGLE_APPLICATION_CREDENTIALS", "CLOUDSDK_AUTH_CREDENTIAL_FILE_OVERRIDE"]

-- | At least one key, as 'declared' needs its first.
anyReaders :: Gen [(Text, Text, Maybe Text)]
anyReaders = do
    chosen <- sublistOf [(p, s) | p <- ["made-up-project", "other-project"], s <- ["a", "b", "c"]]
    let some' = if null chosen then [("made-up-project", "a")] else chosen
    once <- mapM (\(p, s) -> (,,) p s <$> elements [Nothing, Just machine, Just federated]) some'
    -- the same secret for two keys is one grant
    twice <- sublistOf once
    pure (once <> twice)

-------------------------------------------------------------------------------
-- Passes

secretNames :: [Text]
secretNames = ["llm-main", "llm-small"]

data Step
    = -- | a version, made from the number
      New Text Int
    | Blank Text
    | Off Text
    | On Text
    | Down
    | Up
    | Nothing'
    deriving (Eq, Show)

anyStep :: Gen Step
anyStep = do
    name <- elements secretNames
    oneof [New name <$> choose (0, 2), pure (Blank name), pure (Off name), pure (On name), pure Down, pure Up, pure Nothing', pure (On name), New name <$> choose (0, 2)]

-- | Per secret its versions and which are disabled; whether nobody answers.
data Model = Model {model_secrets :: Map.Map Text (Map.Map Int ByteString.ByteString, [Int]), model_down :: Bool}

keyBytes :: Text -> Int -> ByteString.ByteString
keyBytes name n = "zq-" <> Text.encodeUtf8 name <> C8.replicate 8 (toEnum (fromEnum 'A' + n))

afterStep :: Step -> Model -> Model
afterStep step m = case step of
    New name n -> on name (add (keyBytes name n))
    Blank name -> on name (add "")
    Off name -> on name (\(vs, off) -> (vs, nub (Map.size vs : off)))
    On name -> on name (\(vs, _) -> (vs, []))
    Down -> m{model_down = True}
    Up -> m{model_down = False}
    Nothing' -> m
  where
    on name f = m{model_secrets = Map.adjust f name (model_secrets m)}
    add bytes (vs, off) = (Map.insert (Map.size vs + 1) bytes vs, off)

applyStep :: FilePath -> Model -> Step -> IO ()
applyStep dir m step = case step of
    New name n -> version dir name (size name + 1) (keyBytes name n)
    Blank name -> version dir name (size name + 1) ""
    Off name -> writeFile (offOf name (size name)) ""
    On name -> forM_ [1 .. size name] $ \n -> remove (offOf name n)
    Down -> writeFile (dir </> "down") ""
    Up -> remove (dir </> "down")
    Nothing' -> pure ()
  where
    size name = maybe 0 (Map.size . fst) (Map.lookup name (model_secrets m))
    offOf name n = secretDir dir name </> show n <> ".off"
    remove path = void (try (removeFile path) :: IO (Either IOError ()))

-- | The key file, when every key can be read.
expected :: Model -> Maybe ByteString.ByteString
expected m
    | model_down m = Nothing
    | otherwise = (\vs -> keyFileBytes (zip secretNames vs <> [("sent", "zq-sent-over-ssh")])) <$> mapM latest secretNames
  where
    latest name = do
        (vs, off) <- Map.lookup name (model_secrets m)
        (n, bytes) <- Map.lookupMax vs
        if n `elem` off || ByteString.null bytes then Nothing else Just bytes

stateOf :: FilePath -> IO (Maybe (ByteString.ByteString, Integer))
stateOf path = do
    there <- doesPathExist path
    if there then (\bytes st -> Just (bytes, fromIntegral (fileID st))) <$> ByteString.readFile path <*> getFileStatus path else pure Nothing

-------------------------------------------------------------------------------

-- | The restart, by a real systemd: the user's own.
userTests :: TestTree
userTests = testCaseSteps "a service that reads the key file: one restart for a new version, none otherwise (Layer 2, systemd --user)" $ \step -> withUnit $ \unitDir name -> withGoogle $ \dir -> do
    writeFile (dir </> "machine") (Text.unpack machine)
    aSecret dir "llm-main"
    version dir "llm-main" 1 "zq-first"
    let file = dir </> "settings" </> "keys.json"
        starts = length . lines . C8.unpack <$> ByteString.readFile (dir </> "starts")
        service = Systemd.Service Systemd.Simple "" "" "0077" (Systemd.Start "/bin/sh" ["-c", Text.pack ("echo started >> " <> dir </> "starts; exec sleep infinity")]) Systemd.OnFailure Systemd.Process "/" Systemd.noHardening
        cfg = Systemd.Config Systemd.User unitDir name (Systemd.Unit "agents-exe's keys, a test" "default.target") service (Systemd.Install "default.target")
        -- as in 'agentsOp': the unit stands on the file and is restarted when it changed
        node source =
            Systemd.systemdServiceReading [file] silent ignoreTrack (Track (const (keyFile (readKeyWith (gcloudOf dir)) (FS.Ownership Nothing Nothing (Just 0o400)) file [Key "main" source]))) cfg
        pass what source ok count key = do
            step what
            assertEqual what ok =<< runUp (node source)
            -- the program writes its line a moment after systemd says it runs
            settled <- waitFor ((== count) <$> starts)
            unless settled $ assertEqual what count =<< starts
            void (readProcessWithExitCode "sleep" ["0.3"] "")
            assertEqual (what <> ": starts") count =<< starts
            assertEqual (what <> ": the key") (keyFileBytes [("main", key)]) =<< ByteString.readFile file
            (_, state, _) <- readProcessWithExitCode "systemctl" ["--user", "is-active", Text.unpack name] ""
            assertEqual what "active\n" state
        google = FromGoogle (at "llm-main")
    pass "the first pass" google True 1 "zq-first"
    pass "the same again" google True 1 "zq-first"
    version dir "llm-main" 2 "zq-second"
    pass "a new version" google True 2 "zq-second"
    pass "and again" google True 2 "zq-second"
    version dir "llm-main" 3 "zq-second"
    pass "a new version with the same key" google True 2 "zq-second"
    writeFile (secretDir dir "llm-main" </> "3.off") ""
    pass "the version is disabled" google False 2 "zq-second"
    removeFile (secretDir dir "llm-main" </> "3.off")
    writeFile (dir </> "down") ""
    pass "nobody answers" google False 2 "zq-second"
    removeFile (dir </> "down")
    pass "as before" google True 2 "zq-second"
    writeFile (dir </> "sent") "zq-second\n"
    pass "the same key from a file" (FromFile (dir </> "sent")) True 2 "zq-second"
    assertEqual "down" True =<< runDown (node google)
  where
    waitFor cond = go (50 :: Int)
      where
        go 0 = pure False
        go n = cond' >>= \ok -> if ok then pure True else readProcessWithExitCode "sleep" ["0.1"] "" >> go (n - 1)
        cond' = either (\e -> const False (e :: IOError)) id <$> try cond

-- | The user's unit directory and a name nothing real has, or a loud skip.
withUnit :: (FilePath -> Text -> IO ()) -> IO ()
withUnit act = do
    uid <- getRealUserID
    (code, out, _) <- askUserManager
    dir <- getXdgDirectory XdgConfig ("systemd" </> "user")
    present <- doesDirectoryExist dir
    case () of
        _
            | uid == 0 -> skip "running as root; this test is the user-scope one"
            | code /= ExitSuccess && Text.strip (Text.pack out) `notElem` ["degraded", "starting"] -> skip "no `systemd --user` manager is answering"
            | not present -> skip (dir <> " does not exist")
            | otherwise -> bracket fresh (cleanup dir) (act dir)
  where
    skip why = hPutStrLn stderr ("SKIPPED: " <> why <> "; the restart for a new key was not run under a real systemd")
    fresh = do
        now <- getPOSIXTime
        pid <- getProcessID
        pure (Text.pack ("salmon-google-keys-test-" <> showHex (floor (now * 1000000) :: Integer) "" <> "-" <> show pid <> ".service"))
    cleanup dir name = do
        let quiet args = void (readProcessWithExitCode "systemctl" ("--user" : args) "")
        quiet ["disable", "--now", Text.unpack name]
        forM_ [dir </> Text.unpack name, dir </> "default.target.wants" </> Text.unpack name] $ \p -> void (try (removeFile p) :: IO (Either IOError ()))
        quiet ["daemon-reload"]
        quiet ["reset-failed", Text.unpack name]
