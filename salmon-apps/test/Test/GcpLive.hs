{-# LANGUAGE LambdaCase #-}

{- | Layer 4: @salmon-gcp-toy@ (tier 0) and @salmon-cloudrun@ against a real
GCP project the owner provides, opted into with two environment variables
and skipped loudly without them. The setup an owner follows (the project,
its APIs, the service account's roles, its key, a budget, the teardown
check) is @resources/gcp-real-tests.md@.

This module is the harness: what is read from the environment, what is run
and with which environment, and how a run's output is read. Everything pure
here is exercised at Layer 0 by "Test.GcpLiveSpec"; 'liveRun' is the only
part that calls GCP, and __it has never been run against a real project__.

How the credential is handled:

* The key is never opened or read here. Its path is checked to name a
  regular file that only its owner may read, outside this repository, and is
  then handed to the children /through their environment only/
  ('childEnvironment'): @CLOUDSDK_AUTH_CREDENTIAL_FILE_OVERRIDE@ for every
  @gcloud@ call, @GOOGLE_APPLICATION_CREDENTIALS@ for the @gcp-adc@ node.
  It is in no argv.
* gcloud's configuration is a fresh directory per run (@CLOUDSDK_CONFIG@),
  removed afterwards, so the operator's own gcloud login, account and
  default project are never read nor changed; every inherited @CLOUDSDK_*@
  and @GOOGLE_*@ variable is dropped.
* Every text this harness writes (logs, the summary, a failure) goes through
  'redact', which replaces the key's path with the variable's name, in case
  gcloud ever quotes it in an error.
* Every @gcloud@ call carries @--quiet@ ('Core.quietly') and gets an empty
  pipe for standard input; the salmon binaries get the directive on theirs.

What is deleted: the salmon binaries' own @run down@ does the teardown that
is under test. Afterwards the harness deletes only what carries this run's
names ('belonging' is 'ThisRun'): the secret and service account
@salmon-cloudrun@ keeps on purpose, the decoy service the harness made
itself, and anything a failed @down@ left (which is reported as a problem,
not tidied away quietly). Nothing of an earlier run and nothing else in the
project is touched; leftovers of earlier runs are listed as warnings.
-}
module Test.GcpLive (
    -- * Opting in
    projectVar,
    keyFileVar,
    regionVar,
    logDirVar,
    toyBinVar,
    cloudrunBinVar,
    Settings (..),
    OptIn (..),
    optIn,
    skipMessage,
    validProjectId,

    -- * This run's names
    RunNames (..),
    runNamesAt,
    toyFamily,
    cloudrunFamily,
    toyBucket,
    toyAccount,
    toyRepository,
    turnupService,
    turnupAccountId,
    turnupAccountEmail,
    turnupSecret,
    helloImage,

    -- * Credentials
    childEnvironment,
    credentialVariable,
    redact,
    keyModeProblem,
    insideTree,

    -- * What is run
    requiredApis,
    preflightArgs,
    missingApis,
    toyConfigArgs,
    cloudrunConfigArgs,
    passArgs,
    turnupDocument,
    greetingText,
    decoyDeployArgs,

    -- * What is there
    InventoryKind (..),
    inventoryArgs,
    Item (..),
    parseInventory,
    Belonging (..),
    belonging,
    toyExpected,
    turnupExpected,
    turnupKept,
    absentFrom,
    serviceLabel,
    cleanupArgs,

    -- * Reading a pass
    PassReport (..),
    readPass,
    passProblems,
    unexpectedReapplies,
    toyCheckless,
    cloudrunCheckless,

    -- * The live run
    liveRun,
) where

import Control.Exception (SomeException, displayException, finally, try)
import Control.Monad (forM, forM_, unless, when)
import Data.Aeson (Value (..), (.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Bits ((.&.))
import qualified Data.ByteString.Lazy.Char8 as LChar8
import Data.Char (isAsciiLower, isDigit)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isPrefixOf, sort, (\\))
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Data.Time.Clock (diffUTCTime, getCurrentTime)
import Data.Time.Clock.POSIX (getPOSIXTime)
import Numeric (showOct)
import System.Directory (canonicalizePath, createDirectoryIfMissing, doesFileExist, findExecutable, getCurrentDirectory, getTemporaryDirectory, removeDirectoryRecursive)
import System.Environment (getEnvironment)
import System.Exit (ExitCode (..))
import System.FilePath (isAbsolute, splitDirectories, takeDirectory, (</>))
import System.IO (hPutStrLn, stderr)
import System.IO.Temp (createTempDirectory)
import System.Posix.Files (fileMode, getFileStatus, isRegularFile)
import System.Posix.Types (FileMode)
import System.Process (proc, readCreateProcessWithExitCode)
import qualified System.Process as Process
import Test.Tasty.HUnit (assertFailure)

import qualified Salmon.Builtin.Nodes.Gcp.Core as Core

-------------------------------------------------------------------------------
-- Opting in

-- | The project to run in. Required, with 'keyFileVar'.
projectVar :: String
projectVar = "SALMON_TEST_GCP_PROJECT"

-- | The service account's JSON key, an absolute path. Required, with 'projectVar'.
keyFileVar :: String
keyFileVar = "SALMON_TEST_GCP_KEY_FILE"

-- | The region (default @europe-west1@).
regionVar :: String
regionVar = "SALMON_TEST_GCP_REGION"

-- | Where the logs and the summary go (default: a fresh temporary directory, printed).
logDirVar :: String
logDirVar = "SALMON_TEST_GCP_LOG_DIR"

-- | The binaries, when they are not on @PATH@ (@cabal test@ puts them there).
toyBinVar, cloudrunBinVar :: String
toyBinVar = "SALMON_TEST_GCP_TOY_BIN"
cloudrunBinVar = "SALMON_TEST_GCP_CLOUDRUN_BIN"

data Settings = Settings
    { sProject :: Text
    , sKeyFile :: FilePath
    , sRegion :: Text
    , sLogDir :: Maybe FilePath
    , sToyBin :: Maybe FilePath
    , sCloudrunBin :: Maybe FilePath
    }
    deriving (Eq, Show)

data OptIn
    = -- | neither variable: the ordinary case, a skip
      NotRequested
    | -- | something is set but not enough, or not usable: a skip saying why
      -- (never with the key's path in it)
      Incomplete String
    | Requested Settings
    deriving (Eq, Show)

{- | Whether this run asked for real GCP, from the environment. Both
'projectVar' and 'keyFileVar' must be set and non-empty; one without the
other is a skip that says which is missing, not a run with a guess.
-}
optIn :: [(String, String)] -> OptIn
optIn env = case (get projectVar, get keyFileVar) of
    (Nothing, Nothing) -> NotRequested
    (Just _, Nothing) -> Incomplete (projectVar <> " is set but " <> keyFileVar <> " is not")
    (Nothing, Just _) -> Incomplete (keyFileVar <> " is set but " <> projectVar <> " is not")
    (Just project, Just key)
        | not (validProjectId (Text.pack project)) ->
            Incomplete (projectVar <> " is not a project id (6 to 30 of a-z, 0-9 and -, starting with a letter)")
        | not (isAbsolute key) -> Incomplete (keyFileVar <> " must be an absolute path")
        | not (validRegion region) -> Incomplete (regionVar <> " is not a region name (a-z, 0-9 and -)")
        | otherwise ->
            Requested
                Settings
                    { sProject = Text.pack project
                    , sKeyFile = key
                    , sRegion = region
                    , sLogDir = get logDirVar
                    , sToyBin = get toyBinVar
                    , sCloudrunBin = get cloudrunBinVar
                    }
  where
    get name = case lookup name env of
        Just v | not (null v) -> Just v
        _ -> Nothing
    region = maybe "europe-west1" Text.pack (get regionVar)
    validRegion r = not (Text.null r) && Text.all (\c -> isAsciiLower c || isDigit c || c == '-') r

-- | What a skipped run prints.
skipMessage :: OptIn -> Maybe String
skipMessage = \case
    NotRequested ->
        Just
            ( "SKIPPED (Layer 4, real GCP): set "
                <> projectVar
                <> " and "
                <> keyFileVar
                <> " to run the toy turnup and the Cloud Run turnup against a disposable project; see resources/gcp-real-tests.md"
            )
    Incomplete why -> Just ("SKIPPED (Layer 4, real GCP): " <> why <> "; nothing was run (see resources/gcp-real-tests.md)")
    Requested _ -> Nothing

-- | GCP's rule for a project id, as @salmon-gcp-toy@ checks it.
validProjectId :: Text -> Bool
validProjectId p =
    Text.length p >= 6
        && Text.length p <= 30
        && maybe False (isAsciiLower . fst) (Text.uncons p)
        && Text.all (\c -> isAsciiLower c || isDigit c || c == '-') p
        && not ("-" `Text.isSuffixOf` p)

-------------------------------------------------------------------------------
-- This run's names

{- | The names one run uses. Each run has its own (a base-36 stamp of the
time it started), so a run never meets the resources of another, and
everything it makes starts with 'toyFamily' or 'cloudrunFamily': that is
how a sweep tells this run's leftovers, an earlier run's, and the rest of
the project apart.
-}
data RunNames = RunNames
    { rnStamp :: Text
    , rnToyPrefix :: Text
    -- ^ @salmon-gcp-toy --prefix@
    , rnTurnup :: Text
    -- ^ the Cloud Run turnup's name, so the value of its services' label
    }
    deriving (Eq, Show)

toyFamily, cloudrunFamily :: Text
toyFamily = "slt-"
cloudrunFamily = "slc-"

runNamesAt :: Integer -> RunNames
runNamesAt seconds = RunNames stamp (toyFamily <> stamp) (cloudrunFamily <> stamp)
  where
    stamp = Text.justifyRight 6 '0' (base36 seconds)
    base36 n
        | n < 36 = Text.singleton (digit n)
        | otherwise = base36 (n `div` 36) <> Text.singleton (digit (n `mod` 36))
    digit d = "0123456789abcdefghijklmnopqrstuvwxyz" !! fromIntegral d

-- | What the toy names at tier 0 (see "GcpToy").
toyBucket :: Settings -> RunNames -> Text
toyBucket s rn = s.sProject <> "-" <> rn.rnToyPrefix

toyAccount :: Settings -> RunNames -> Text
toyAccount s rn = rn.rnToyPrefix <> "-sa@" <> s.sProject <> ".iam.gserviceaccount.com"

toyRepository :: RunNames -> Text
toyRepository rn = rn.rnToyPrefix <> "-repo"

-- | What the turnup declares ('turnupDocument').
turnupService, turnupAccountId, turnupSecret :: RunNames -> Text
turnupService rn = rn.rnTurnup <> "-hello"
turnupAccountId rn = rn.rnTurnup <> "-run"
turnupSecret rn = rn.rnTurnup <> "-greeting"

turnupAccountEmail :: Settings -> RunNames -> Text
turnupAccountEmail s rn = turnupAccountId rn <> "@" <> s.sProject <> ".iam.gserviceaccount.com"

-- | Google's public sample: it serves HTTP on @$PORT@ and needs nothing.
helloImage :: Text
helloImage = "us-docker.pkg.dev/cloudrun/container/hello"

-------------------------------------------------------------------------------
-- Credentials

{- | The environment every child runs with: the inherited one without any
gcloud or Google credential setting, then a gcloud of its own.

The key's path is in exactly two variables ('credentialVariable'); the
project is the default one so that a command that takes no @--project@
(@gcloud storage buckets add-iam-policy-binding@) still bills and checks
against it.
-}
childEnvironment :: Settings -> FilePath -> [(String, String)] -> [(String, String)]
childEnvironment s gcloudConfig inherited =
    filter (not . dropped . fst) inherited
        <> [ ("CLOUDSDK_CONFIG", gcloudConfig)
           , ("CLOUDSDK_CORE_PROJECT", Text.unpack s.sProject)
           , ("CLOUDSDK_CORE_DISABLE_PROMPTS", "1")
           ]
        <> [(name, s.sKeyFile) | name <- credentialVariable]
  where
    dropped name =
        "CLOUDSDK_" `isPrefixOf` name
            || "GOOGLE_" `isPrefixOf` name
            || "SALMON_TEST_GCP_" `isPrefixOf` name
            || name `elem` ["BOTO_CONFIG", "BOTO_PATH"]

-- | The variables that carry the key's path, and nothing else does.
credentialVariable :: [String]
credentialVariable = ["CLOUDSDK_AUTH_CREDENTIAL_FILE_OVERRIDE", "GOOGLE_APPLICATION_CREDENTIALS"]

-- | Any mention of the key's path, replaced by the variable's name.
redact :: Settings -> String -> String
redact s
    | null s.sKeyFile = id
    | otherwise = Text.unpack . Text.replace (Text.pack s.sKeyFile) (Text.pack ("<" <> keyFileVar <> ">")) . Text.pack

-- | Why a key with this mode is refused: group or others may read or write it.
keyModeProblem :: FileMode -> Maybe String
keyModeProblem mode
    | mode .&. 0o077 /= 0 = Just (keyFileVar <> " names a file that group or others may read or write (mode " <> showOct (mode .&. 0o777) "" <> "); chmod 600 it")
    | otherwise = Nothing

-- | Whether a path is the directory or under it (both canonical).
insideTree :: FilePath -> FilePath -> Bool
insideTree root path = splitDirectories root `isPrefixOf` splitDirectories path

-------------------------------------------------------------------------------
-- What is run

{- | The APIs the two graphs enable, plus Service Usage, which listing and
enabling them goes through. The setup guide asks for exactly these, and
the pre-flight refuses to start without them, so that a missing one is one
clear line rather than a failure half-way through a pass.
-}
requiredApis :: [Text]
requiredApis =
    [ "artifactregistry.googleapis.com"
    , "iam.googleapis.com"
    , "run.googleapis.com"
    , "secretmanager.googleapis.com"
    , "serviceusage.googleapis.com"
    , "storage.googleapis.com"
    ]

preflightArgs :: Settings -> [String]
preflightArgs s = Core.quietly ["services", "list", "--enabled", "--project", Text.unpack s.sProject, "--format=value(config.name)"]

-- | The required APIs the listing does not name.
missingApis :: String -> [Text]
missingApis listing = requiredApis \\ map Text.strip (Text.lines (Text.pack listing))

-- | @salmon-gcp-toy config@: tier 0 in the owner's project, which it neither creates nor deletes.
toyConfigArgs :: Settings -> RunNames -> FilePath -> [String]
toyConfigArgs s rn workdir =
    [ "config"
    , "--project"
    , Text.unpack s.sProject
    , "--existing-project"
    , "--region"
    , Text.unpack s.sRegion
    , "--tier"
    , "0"
    , "--prefix"
    , Text.unpack rn.rnToyPrefix
    , "--workdir"
    , workdir
    ]

cloudrunConfigArgs :: FilePath -> [String]
cloudrunConfigArgs turnupFile = ["config", "--file", turnupFile]

-- | @run up@ / @run down@, reporting one JSON object per line.
passArgs :: String -> [String]
passArgs verb = ["run", verb, "--json"]

-- | What the turnup's secret holds. Not a secret: a test value.
greetingText :: Text
greetingText = "salmon real-GCP test value, not a secret\n"

{- | The Cloud Run turnup: one service from 'helloImage', at most one
instance, callable only with IAM (nobody is invited), running as an account
the turnup makes, with a plain variable and a variable bound from a secret
the turnup makes and fills from @greetingFile@. No balancer: a forwarding
rule is billed by the hour.
-}
turnupDocument :: Settings -> RunNames -> FilePath -> Value
turnupDocument s rn greetingFile =
    Aeson.object
        [ "name" .= rn.rnTurnup
        , "project" .= s.sProject
        , "region" .= s.sRegion
        , "secrets" .= [Aeson.object ["name" .= turnupSecret rn, "source_file" .= greetingFile]]
        , "services"
            .= [ Aeson.object
                    [ "name" .= turnupService rn
                    , "image" .= helloImage
                    , "service_account" .= Aeson.object ["create" .= turnupAccountId rn]
                    , "env" .= Aeson.object ["SALMON_TEST_RUN" .= rn.rnStamp]
                    , "bind_secrets" .= [Aeson.object ["env" .= ("GREETING" :: Text), "secret" .= turnupSecret rn]]
                    , "max_instances" .= (1 :: Int)
                    ]
               ]
        ]

{- | A service of the turnup's service's name, made by the harness without
the label: what @run down@ must leave and @run up@ must refuse to deploy
over. It runs as the account the turnup kept.
-}
decoyDeployArgs :: Settings -> RunNames -> [String]
decoyDeployArgs s rn =
    Core.quietly
        [ "run"
        , "deploy"
        , Text.unpack (turnupService rn)
        , "--image"
        , Text.unpack helloImage
        , "--region"
        , Text.unpack s.sRegion
        , "--project"
        , Text.unpack s.sProject
        , "--service-account"
        , Text.unpack (turnupAccountEmail s rn)
        , "--max-instances"
        , "1"
        ]

-------------------------------------------------------------------------------
-- What is there

data InventoryKind = Buckets | ServiceAccounts | Repositories | RunServices | Secrets
    deriving (Eq, Ord, Show, Enum, Bounded)

-- | A listing of every resource of a kind in the project (region), as JSON.
inventoryArgs :: Settings -> InventoryKind -> [String]
inventoryArgs s kind = Core.quietly $ case kind of
    Buckets -> ["storage", "buckets", "list", project, "--format=json"]
    ServiceAccounts -> ["iam", "service-accounts", "list", project, "--format=json"]
    Repositories -> ["artifacts", "repositories", "list", project, "--location", region, "--format=json"]
    RunServices -> ["run", "services", "list", project, "--region", region, "--format=json"]
    Secrets -> ["secrets", "list", project, "--format=json"]
  where
    project = "--project=" <> Text.unpack s.sProject
    region = Text.unpack s.sRegion

{- | One resource: its name as the delete takes it (a bucket's name, an
account's address, a repository's, service's or secret's last path
segment) and its labels.
-}
data Item = Item
    { itemKind :: InventoryKind
    , itemName :: Text
    , itemLabels :: Map Text Text
    }
    deriving (Eq, Ord, Show)

{- | A listing, or why it could not be read. The shapes are written from the
APIs' resource documentation, __not captured__ from gcloud: a listing that
is not what this reads is an error (the sweep then says it could not tell),
never an empty project.
-}
parseInventory :: InventoryKind -> LChar8.ByteString -> Either String [Item]
parseInventory kind bytes = do
    values <- Aeson.eitherDecode bytes
    traverse item values
  where
    item :: Value -> Either String Item
    item v = case kind of
        Buckets -> do
            name <- maybe (stripUrl =<< field ["storage_url"] v) Right (either (const Nothing) Just (field ["name"] v))
            pure (Item kind name (labels ["labels"] v))
        ServiceAccounts -> (\e -> Item kind e Map.empty) <$> field ["email"] v
        Repositories -> (\n -> Item kind (lastSegment n) (labels ["labels"] v)) <$> field ["name"] v
        RunServices -> (\n -> Item kind n (labels ["metadata", "labels"] v)) <$> field ["metadata", "name"] v
        Secrets -> (\n -> Item kind (lastSegment n) (labels ["labels"] v)) <$> field ["name"] v

    field :: [Text] -> Value -> Either String Text
    field path v = case walk path v of
        Just (String t) | not (Text.null t) -> Right t
        _ -> Left (show kind <> ": an entry without " <> Text.unpack (Text.intercalate "." path))

    labels :: [Text] -> Value -> Map Text Text
    labels path v = case walk path v of
        Just (Object o) -> Map.fromList [(Key.toText k, t) | (k, String t) <- KeyMap.toList o]
        _ -> Map.empty

    walk :: [Text] -> Value -> Maybe Value
    walk [] v = Just v
    walk (k : ks) (Object o) = KeyMap.lookup (Key.fromText k) o >>= walk ks
    walk _ _ = Nothing

    stripUrl u = case Text.stripPrefix "gs://" u of
        Just rest | not (Text.null (Text.dropWhileEnd (== '/') rest)) -> Right (Text.dropWhileEnd (== '/') rest)
        _ -> Left (show kind <> ": an entry without a name")

    lastSegment = last . Text.splitOn "/"

data Belonging
    = -- | carries this run's names or its turnup's label
      ThisRun
    | -- | carries the names or label of another run of this harness
      EarlierRun
    | -- | anything else in the project: never touched
      NotOurs
    deriving (Eq, Show)

{- | Whose a resource is, by the ownership marks this harness can read: the
name's prefix (the toy's resources carry no label; their names are the
run's) and, for a Cloud Run service, the @salmon-turnup@ label
@salmon-cloudrun@ puts on it.
-}
belonging :: Settings -> RunNames -> Item -> Belonging
belonging s rn it
    | any (named local) [rn.rnToyPrefix, rn.rnTurnup] || label == Just rn.rnTurnup = ThisRun
    | any (`Text.isPrefixOf` local) [toyFamily, cloudrunFamily] || maybe False (cloudrunFamily `Text.isPrefixOf`) label = EarlierRun
    | otherwise = NotOurs
  where
    named l prefix = l == prefix || (prefix <> "-") `Text.isPrefixOf` l
    label = Map.lookup "salmon-turnup" it.itemLabels
    local = case it.itemKind of
        Buckets -> fromMaybe it.itemName (Text.stripPrefix (s.sProject <> "-") it.itemName)
        ServiceAccounts -> Text.takeWhile (/= '@') it.itemName
        _ -> it.itemName

-- | What the toy's @run up@ makes at tier 0.
toyExpected :: Settings -> RunNames -> [(InventoryKind, Text)]
toyExpected s rn = [(Buckets, toyBucket s rn), (ServiceAccounts, toyAccount s rn), (Repositories, toyRepository rn)]

-- | What the turnup's @run up@ makes.
turnupExpected :: Settings -> RunNames -> [(InventoryKind, Text)]
turnupExpected s rn = (RunServices, turnupService rn) : turnupKept s rn

-- | What the turnup's @run down@ keeps on purpose (no mark proves the turnup made them).
turnupKept :: Settings -> RunNames -> [(InventoryKind, Text)]
turnupKept s rn = [(ServiceAccounts, turnupAccountEmail s rn), (Secrets, turnupSecret rn)]

-- | Those of the wanted that the listing does not hold.
absentFrom :: [Item] -> [(InventoryKind, Text)] -> [(InventoryKind, Text)]
absentFrom items = filter (\(k, n) -> not (any (\i -> i.itemKind == k && i.itemName == n) items))

{- | The harness's own delete of a resource, for this run's only: 'Nothing'
for anything an earlier run or somebody else made.
-}
cleanupArgs :: Settings -> RunNames -> Item -> Maybe [String]
cleanupArgs s rn it
    | belonging s rn it /= ThisRun = Nothing
    | otherwise = Just . Core.quietly $ case it.itemKind of
        Buckets -> ["storage", "buckets", "delete", "gs://" <> name, project]
        ServiceAccounts -> ["iam", "service-accounts", "delete", name, project]
        Repositories -> ["artifacts", "repositories", "delete", name, "--location", region, project]
        RunServices -> ["run", "services", "delete", name, "--region", region, project]
        Secrets -> ["secrets", "delete", name, project]
  where
    name = Text.unpack it.itemName
    project = "--project=" <> Text.unpack s.sProject
    region = Text.unpack s.sRegion

-------------------------------------------------------------------------------
-- Reading a pass

-- | A pass's nodes, by what happened to them: (shorthand, help).
data PassReport = PassReport
    { prSkipped :: [(Text, Text)]
    , prEvaluated :: [(Text, Text)]
    , prFailed :: [(Text, Text)]
    , prBlocked :: [(Text, Text)]
    }
    deriving (Eq, Show)

{- | A pass's @--json@ output. Lines that are not a report object (what a
node prints itself) are not this reader's.
-}
readPass :: String -> PassReport
readPass out = foldr add (PassReport [] [] [] []) (mapMaybe report (lines out))
  where
    report :: String -> Maybe (Text, (Text, Text))
    report line = do
        Object o <- Aeson.decodeStrict (Text.encodeUtf8 (Text.pack line))
        String kind <- KeyMap.lookup "kind" o
        Object node <- KeyMap.lookup "node" o
        String shorthand <- KeyMap.lookup "shorthand" node
        let help' = case KeyMap.lookup "help" node of
                Just (String h) -> h
                _ -> ""
        pure (kind, (shorthand, help'))
    add (kind, n) r = case kind of
        "skip" -> r{prSkipped = n : r.prSkipped}
        "eval" -> r{prEvaluated = n : r.prEvaluated}
        "failed" -> r{prFailed = n : r.prFailed}
        "blocked" -> r{prBlocked = n : r.prBlocked}
        _ -> r

-- | What makes a pass a failure: a non-zero exit, a failed or blocked node.
passProblems :: String -> ExitCode -> PassReport -> [String]
passProblems label code r =
    [label <> ": exited " <> show code | code /= ExitSuccess]
        <> [label <> ": FAILED " <> node n | n <- r.prFailed]
        <> [label <> ": blocked " <> node n | n <- r.prBlocked]

{- | The nodes a second, idle @run up@ applied although they have a @check@:
a check that never says it is satisfied. Nodes with no check (the
allowlist) re-apply on every pass by design.
-}
unexpectedReapplies :: [Text] -> PassReport -> [(Text, Text)]
unexpectedReapplies checkless r = [n | n@(shorthand, _) <- r.prEvaluated, shorthand `notElem` checkless]

-- | The toy's tier-0 nodes without a check: the @gcloud@ binary and the root.
toyCheckless :: [Text]
toyCheckless = ["gcloud", "gcp-toy"]

-- | The turnup's: the @gcloud@ binary and the root.
cloudrunCheckless :: [Text]
cloudrunCheckless = ["gcloud", "cloudrun-turnup"]

node :: (Text, Text) -> String
node (shorthand, help') = Text.unpack shorthand <> " (" <> Text.unpack help' <> ")"

-------------------------------------------------------------------------------
-- The live run

data Ctx = Ctx
    { cSettings :: Settings
    , cNames :: RunNames
    , cEnv :: [(String, String)]
    , cRoot :: FilePath
    , cLogDir :: FilePath
    , cToy :: FilePath
    , cCloudrun :: FilePath
    , cCounter :: IORef Int
    , cJournal :: IORef [String]
    , cProblems :: IORef [String]
    }

{- | The whole run. __Never run against a real project.__ Every step is
attempted even after a failure, so that teardown and the sweep always
happen; the test fails at the end with every problem found.
-}
liveRun :: Settings -> IO ()
liveRun s = do
    started <- getCurrentTime
    prerequisites <- checkPrerequisites s
    (toyBin, cloudrunBin) <- either (assertFailure . redact s) pure prerequisites
    tmp <- getTemporaryDirectory
    root <- createTempDirectory tmp "salmon-gcp-live"
    let gcloudConfig = root </> "gcloud-config"
    createDirectoryIfMissing True gcloudConfig
    let logDir = fromMaybe (root </> "logs") s.sLogDir
    createDirectoryIfMissing True logDir
    names <- runNamesAt . floor <$> getPOSIXTime
    inherited <- getEnvironment
    ctx <-
        Ctx s names (childEnvironment s gcloudConfig inherited) root logDir toyBin cloudrunBin
            <$> newIORef 0
            <*> newIORef []
            <*> newIORef []
    say ctx ("Layer 4 (real GCP): project " <> Text.unpack s.sProject <> ", region " <> Text.unpack s.sRegion <> ", run " <> Text.unpack names.rnStamp)
    say ctx ("  logs: " <> logDir)
    flip finally (removeDirectoryRecursive gcloudConfig) $ do
        ready <- preflight ctx
        when ready $ do
            guarded ctx "the toy turnup" (toyCycle ctx)
            decoyMade <- either (const False) id <$> guardedResult ctx "the Cloud Run turnup" (cloudrunCycle ctx)
            safetyNet ctx decoyMade
    finished <- getCurrentTime
    say ctx ("  duration: " <> show (round (realToFrac (diffUTCTime finished started) :: Double) :: Integer) <> "s")
    problems <- reverse <$> readIORef ctx.cProblems
    journal <- reverse <$> readIORef ctx.cJournal
    writeFile (logDir </> "summary.txt") (redact s (unlines (journal <> ["", "problems:"] <> map ("  " <>) problems)))
    unless (null problems) $
        assertFailure (redact s (unlines ("real GCP run: " <> show (length problems) <> " problem(s), logs in " <> logDir : map ("  " <>) problems)))

checkPrerequisites :: Settings -> IO (Either String (FilePath, FilePath))
checkPrerequisites s = do
    gcloud <- findExecutable "gcloud"
    toy <- binary s.sToyBin "salmon-gcp-toy"
    cloudrun <- binary s.sCloudrunBin "salmon-cloudrun"
    exists <- doesFileExist s.sKeyFile
    keyProblem <-
        if not exists
            then pure (Just (keyFileVar <> " names no file"))
            else do
                st <- getFileStatus s.sKeyFile
                key <- canonicalizePath s.sKeyFile
                tree <- repositoryRoot
                pure $ case () of
                    _
                        | not (isRegularFile st) -> Just (keyFileVar <> " is not a regular file")
                        | Just why <- keyModeProblem (fileMode st) -> Just why
                        | Just r <- tree, insideTree r key -> Just (keyFileVar <> " is inside this repository; keep the key outside any checkout")
                        | otherwise -> Nothing
    -- the key first: a refused key is refused wherever this runs
    pure $ case (keyProblem, gcloud, toy, cloudrun) of
        (Just why, _, _, _) -> Left ("requested, but " <> why)
        (_, Nothing, _, _) -> Left "requested, but gcloud is not on PATH"
        (_, _, Nothing, _) -> Left ("requested, but salmon-gcp-toy is neither on PATH nor named by " <> toyBinVar)
        (_, _, _, Nothing) -> Left ("requested, but salmon-cloudrun is neither on PATH nor named by " <> cloudrunBinVar)
        (Nothing, Just _, Just t, Just c) -> Right (t, c)
  where
    binary override name = maybe (findExecutable name) (\p -> (\e -> if e then Just p else Nothing) <$> doesFileExist p) override

-- | The checkout this runs in: the nearest directory up holding @cabal.project@.
repositoryRoot :: IO (Maybe FilePath)
repositoryRoot = getCurrentDirectory >>= canonicalizePath >>= go
  where
    go dir = do
        found <- doesFileExist (dir </> "cabal.project")
        if found
            then pure (Just dir)
            else if takeDirectory dir == dir then pure Nothing else go (takeDirectory dir)

say :: Ctx -> String -> IO ()
say ctx line = do
    let l = redact ctx.cSettings line
    hPutStrLn stderr l
    modifyIORef' ctx.cJournal (l :)

problem :: Ctx -> String -> IO ()
problem ctx p = do
    say ctx ("  PROBLEM: " <> p)
    modifyIORef' ctx.cProblems (redact ctx.cSettings p :)

guarded :: Ctx -> String -> IO () -> IO ()
guarded ctx what act = () <$ guardedResult ctx what act

guardedResult :: Ctx -> String -> IO a -> IO (Either () a)
guardedResult ctx what act = do
    r <- try act
    case r of
        Right a -> pure (Right a)
        Left (e :: SomeException) -> Left () <$ problem ctx (what <> " stopped: " <> displayException e)

{- | A child, logged (redacted) to a numbered file. Standard input is the
given text through a pipe, never this process's.
-}
exec :: Ctx -> String -> FilePath -> [String] -> String -> IO (ExitCode, String, String)
exec ctx label program args input = do
    n <- modifyIORef' ctx.cCounter (+ 1) >> readIORef ctx.cCounter
    (code, out, err) <- readCreateProcessWithExitCode (proc program args){Process.env = Just ctx.cEnv} input
    let file = ctx.cLogDir </> (pad n <> "-" <> label <> ".log")
    writeFile file (redact ctx.cSettings (unlines ["$ " <> unwords (program : args), "exit: " <> show code, "--- stdout", out, "--- stderr", err]))
    pure (code, redact ctx.cSettings out, redact ctx.cSettings err)
  where
    pad n = let t = show n in replicate (3 - length t) '0' <> t

gcloud :: Ctx -> String -> [String] -> IO (ExitCode, String, String)
gcloud ctx label args = exec ctx label "gcloud" (Core.quietly args) ""

pass :: Ctx -> String -> FilePath -> String -> String -> IO PassReport
pass ctx label bin verb directive = do
    (code, out, _) <- exec ctx label bin (passArgs verb) directive
    let r = readPass out
    say ctx ("  " <> label <> ": exit " <> show code <> ", skipped " <> show (length r.prSkipped) <> ", applied " <> show (length r.prEvaluated) <> ", failed " <> show (length r.prFailed) <> ", blocked " <> show (length r.prBlocked))
    mapM_ (problem ctx) (passProblems label code r)
    pure r

preflight :: Ctx -> IO Bool
preflight ctx = do
    (code, out, err) <- gcloud ctx "preflight-services" (preflightArgs ctx.cSettings)
    case code of
        ExitSuccess -> case missingApis out of
            [] -> True <$ say ctx "  pre-flight: credentials work, every required API is enabled"
            missing -> False <$ problem ctx ("pre-flight: APIs not enabled (see the guide): " <> Text.unpack (Text.unwords missing) <> "; nothing was created")
        _ -> False <$ problem ctx ("pre-flight: could not list the project's services (" <> firstLine err <> "); nothing was created")
  where
    firstLine = takeWhile (/= '\n')

-- | Everything of every kind, or the kinds that could not be listed.
inventory :: Ctx -> String -> IO [Item]
inventory ctx label = fmap concat . forM [minBound .. maxBound] $ \kind -> do
    (code, out, err) <- gcloud ctx (label <> "-" <> show kind) (inventoryArgs ctx.cSettings kind)
    case code of
        ExitSuccess -> case parseInventory kind (LChar8.pack out) of
            Right items -> pure items
            Left why -> [] <$ problem ctx (label <> ": could not read the " <> show kind <> " listing (" <> why <> "): nothing can be concluded about them")
        _ -> [] <$ problem ctx (label <> ": could not list " <> show kind <> " (" <> takeWhile (/= '\n') err <> "): nothing can be concluded about them")

mine :: Ctx -> [Item] -> [Item]
mine ctx = filter ((== ThisRun) . belonging ctx.cSettings ctx.cNames)

shown :: [(InventoryKind, Text)] -> String
shown = unwords . map (\(k, n) -> show k <> ":" <> Text.unpack n)

toyCycle :: Ctx -> IO ()
toyCycle ctx = do
    let s = ctx.cSettings
        rn = ctx.cNames
        expected = toyExpected s rn
    say ctx "== the toy turnup (salmon-gcp-toy, tier 0)"
    (code, directive, err) <- exec ctx "toy-config" ctx.cToy (toyConfigArgs s rn (ctx.cRoot </> "toy-work")) ""
    if code /= ExitSuccess
        then problem ctx ("toy: config refused (" <> takeWhile (/= '\n') err <> "); nothing was created")
        else do
            _ <- pass ctx "toy-up-1" ctx.cToy "up" directive
            present <- inventory ctx "toy-after-up"
            case absentFrom present expected of
                [] -> say ctx ("  toy: in place: " <> shown expected)
                missing -> problem ctx ("toy: up said nothing of these, yet they are not there: " <> shown missing)
            again <- pass ctx "toy-up-2" ctx.cToy "up" directive
            forM_ (unexpectedReapplies toyCheckless again) $ \n ->
                problem ctx ("toy: the idle second up re-applied a node that has a check: " <> node n)
            _ <- pass ctx "toy-down" ctx.cToy "down" directive
            left <- mine ctx <$> inventory ctx "toy-after-down"
            let toyLeft = [(i.itemKind, i.itemName) | i <- left, belongsToToy i]
            unless (null toyLeft) $ problem ctx ("toy: down left " <> shown toyLeft)
  where
    belongsToToy :: Item -> Bool
    belongsToToy i = ctx.cNames.rnToyPrefix `Text.isInfixOf` i.itemName

-- | The Cloud Run cycle; whether the harness made the decoy (for the clean-up).
cloudrunCycle :: Ctx -> IO Bool
cloudrunCycle ctx = do
    let s = ctx.cSettings
        rn = ctx.cNames
        greeting = ctx.cRoot </> "greeting.txt"
        turnupFile = ctx.cRoot </> "turnup.json"
    say ctx "== the Cloud Run turnup (salmon-cloudrun)"
    writeFile greeting (Text.unpack greetingText)
    LChar8.writeFile turnupFile (Aeson.encode (turnupDocument s rn greeting))
    (code, directive, err) <- exec ctx "cloudrun-config" ctx.cCloudrun (cloudrunConfigArgs turnupFile) ""
    if code /= ExitSuccess
        then False <$ problem ctx ("cloudrun: config refused (" <> takeWhile (/= '\n') err <> "); nothing was created")
        else do
            _ <- pass ctx "cloudrun-up-1" ctx.cCloudrun "up" directive
            present <- inventory ctx "cloudrun-after-up"
            case absentFrom present (turnupExpected s rn) of
                [] -> say ctx ("  cloudrun: in place: " <> shown (turnupExpected s rn))
                missing -> problem ctx ("cloudrun: not there after up: " <> shown missing)
            unless (serviceLabel rn present == Just (Just rn.rnTurnup)) $
                problem ctx ("cloudrun: the service does not carry salmon-turnup=" <> Text.unpack rn.rnTurnup <> " after up")
            again <- pass ctx "cloudrun-up-2" ctx.cCloudrun "up" directive
            forM_ (unexpectedReapplies cloudrunCheckless again) $ \n ->
                problem ctx ("cloudrun: the idle second up re-applied a node that has a check: " <> node n)
            _ <- pass ctx "cloudrun-down" ctx.cCloudrun "down" directive
            afterDown <- inventory ctx "cloudrun-after-down"
            when (serviceLabel rn afterDown /= Nothing) $ problem ctx "cloudrun: down left the service"
            case absentFrom afterDown (turnupKept s rn) of
                [] -> say ctx ("  cloudrun: kept by down, as documented: " <> shown (turnupKept s rn))
                gone -> problem ctx ("cloudrun: down removed what it documents keeping: " <> shown gone)
            ownershipGuard ctx directive

{- | The delete guard: a service of the turnup's name that salmon did not
make (no label) is neither deleted by @run down@ nor deployed over by
@run up@. True once the decoy exists, so that the clean-up expects it.
-}
ownershipGuard :: Ctx -> String -> IO Bool
ownershipGuard ctx directive = do
    let rn = ctx.cNames
    say ctx "== the ownership guard (a service of the same name, without the label)"
    (code, _, err) <- gcloud ctx "decoy-deploy" (decoyDeployArgs ctx.cSettings rn)
    if code /= ExitSuccess
        then False <$ problem ctx ("guard: the decoy could not be deployed (" <> takeWhile (/= '\n') err <> "); the guard was not exercised")
        else do
            _ <- pass ctx "guard-down" ctx.cCloudrun "down" directive
            afterDown <- inventory ctx "guard-after-down"
            case serviceLabel rn afterDown of
                Just Nothing -> say ctx "  guard: down left the unlabeled service in place"
                Nothing -> problem ctx "guard: down DELETED a service salmon did not make"
                Just (Just _) -> problem ctx "guard: the decoy carries the label (the harness deployed it without one)"
            (upCode, upOut, _) <- exec ctx "guard-up" ctx.cCloudrun (passArgs "up") directive
            let refused = any ((== "gcp-cloudrun-service") . fst) (readPass upOut).prFailed
            if upCode /= ExitSuccess && refused
                then say ctx "  guard: up refused to deploy over it"
                else problem ctx "guard: up did not refuse the unlabeled service"
            afterUp <- inventory ctx "guard-after-up"
            unless (serviceLabel rn afterUp == Just Nothing) $
                problem ctx "guard: after the refused up the service is not the unlabeled decoy any more"
            pure True

{- | The turnup's service, if listed: 'Just' its @salmon-turnup@ label
('Nothing' inside for a service without one).
-}
serviceLabel :: RunNames -> [Item] -> Maybe (Maybe Text)
serviceLabel rn items = case [i | i <- items, i.itemKind == RunServices, i.itemName == turnupService rn] of
    i : _ -> Just (Map.lookup "salmon-turnup" i.itemLabels)
    [] -> Nothing

{- | After both cycles, whatever happened: delete what carries this run's
names, then list again. Deleting the kept secret and account, and the
decoy, is expected; deleting anything else means a @down@ left it, which is
a problem even though it is gone now. Something still there after that is
a LEFTOVER, loudly.
-}
safetyNet :: Ctx -> Bool -> IO ()
safetyNet ctx decoyMade = do
    let s = ctx.cSettings
        rn = ctx.cNames
        expectedHere = turnupKept s rn <> [(RunServices, turnupService rn) | decoyMade]
    say ctx "== clean-up and sweep"
    before <- mine ctx <$> inventory ctx "sweep-before-cleanup"
    forM_ before $ \i -> do
        unless ((i.itemKind, i.itemName) `elem` expectedHere) $
            problem ctx ("left by a down, deleted by the harness: " <> show i.itemKind <> ":" <> Text.unpack i.itemName)
        forM_ (cleanupArgs s rn i) $ \args -> do
            (code, _, err) <- gcloud ctx ("cleanup-" <> show i.itemKind) args
            unless (code == ExitSuccess) $
                problem ctx ("clean-up: could not delete " <> show i.itemKind <> ":" <> Text.unpack i.itemName <> " (" <> takeWhile (/= '\n') err <> ")")
    after <- inventory ctx "sweep-final"
    let left = mine ctx after
        earlier = filter ((== EarlierRun) . belonging s rn) after
    if null left
        then say ctx "  sweep: nothing carrying this run's names or label is left"
        else forM_ left $ \i -> problem ctx ("LEFTOVER: " <> show i.itemKind <> ":" <> Text.unpack i.itemName)
    forM_ (sort earlier) $ \i ->
        say ctx ("  warning: left by an earlier run (not touched): " <> show i.itemKind <> ":" <> Text.unpack i.itemName)
