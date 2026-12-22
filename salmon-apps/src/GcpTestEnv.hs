{-# LANGUAGE DeriveGeneric #-}

{- | @salmon-gcp-test-env@: the disposable project the opt-in real-GCP tests
run in (@Test.GcpLive@, Layer 4), set up from an account, a billing account
and a project name. It is @resources\/gcp-real-tests.md@ as a graph: the
project and its billing link, a budget that alerts, the APIs, the service
account the tests act as with its roles, its key, and a file to source before
@cabal test@. The last node asks GCP, as that account, whether the tests
could start.

What the operator is protected from:

* __A project this binary did not make is refused__, unless @--adopt@: a
  mistyped id would otherwise change the billing account and the IAM policy
  of a real project. What it makes carries 'envLabel'.
* __@run down@ keeps everything__, the key included, unless the declaration
  says @--delete-on-down@. Then it removes the budget and the local files and
  deletes the project, and only if the project carries 'envLabel': an adopted
  one is never deleted.
* __An organization's block on service-account keys is lifted only with
  @--lift-key-policy@__, on this project only, for as long as creating one key
  takes ('withKeyException'). A project that has a policy of its own on that
  constraint is left alone.

The key's bytes are never read here: gcloud writes the file.
-}
module GcpTestEnv (
    main,

    -- * The declaration
    Seed (..),
    ParentChoice (..),
    parseSeed,
    Spec (..),
    ParentRef (..),
    seedProblems,
    specFrom,
    chooseParent,
    program,

    -- * What the tests need
    testApis,
    vmApis,
    testRoles,
    vmRoles,
    apisOf,
    rolesOf,
    testerAccountId,
    testerEmail,
    envFileText,
    envFilePath,

    -- * Guards and verdicts (pure)
    envLabel,
    interpretProject,
    ProjectState (..),
    readProjectState,
    deletionRefusal,
    roleGranted,
    PolicyState (..),
    readPolicyState,
    keyExceptionDocument,
    keyConstraint,
    testerEnvironment,
) where

import Control.Concurrent (threadDelay)
import Control.Exception (SomeException, displayException, finally, throwIO, try)
import Control.Monad (unless, when)
import Data.Aeson (FromJSON, ToJSON, Value (..))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Char (isAsciiLower, isAsciiUpper, isDigit)
import Data.Foldable (toList)
import Data.List (isPrefixOf, (\\))
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import GHC.Generics (Generic)
import Options.Applicative (auto, flag', fullDesc, header, help, helper, info, long, metavar, option, optional, progDesc, strOption, switch, value, (<**>), (<|>))
import Options.Generic (ParseRecord (..))
import System.Directory (createDirectoryIfMissing, getHomeDirectory, getTemporaryDirectory, makeAbsolute, removePathForcibly)
import System.Environment (getEnvironment)
import System.Exit (ExitCode (..))
import System.FilePath (takeDirectory, (</>))
import System.Posix.Files (setFileMode)
import System.Posix.Process (getProcessID)
import System.Process (CreateProcess, env)
import System.Process.ByteString (readCreateProcessWithExitCode)

import Salmon.Actions.UpDown (CheckResult (..))
import qualified Salmon.Builtin.CommandLine as CLI
import Salmon.Builtin.Extension hiding (help)
import qualified Salmon.Builtin.Extension as Ext
import qualified Salmon.Builtin.Nodes.Filesystem as FS
import qualified Salmon.Builtin.Nodes.Gcp.Billing as Billing
import qualified Salmon.Builtin.Nodes.Gcp.Core as Core
import qualified Salmon.Builtin.Nodes.Gcp.Iam as Iam
import qualified Salmon.Builtin.Nodes.Gcp.ResourceManager as ResourceManager
import qualified Salmon.Builtin.Nodes.Gcp.ServiceUsage as ServiceUsage
import Salmon.Op.Configure (Configure (..))
import Salmon.Op.OpGraph (inject)
import Salmon.Op.Ref (mkRef)
import Salmon.Op.Track (Track (..))
import Salmon.Reporter (reportPrint)

main :: IO ()
main = do
    let desc = fullDesc <> progDesc "Set up the disposable GCP project salmon's real-GCP tests run in" <> header "salmon-gcp-test-env"
    cmd <- CLI.parseCommandLine (info parseRecord desc)
    CLI.execCommandOrSeed reportPrint configure program cmd

-------------------------------------------------------------------------------
-- What the tests need

-- | The APIs of the Layer 4 tier; @Test.GcpLiveSpec@ holds this equal to what its graphs enable.
testApis :: [Text]
testApis =
    [ "artifactregistry.googleapis.com"
    , "iam.googleapis.com"
    , "run.googleapis.com"
    , "secretmanager.googleapis.com"
    , "serviceusage.googleapis.com"
    , "storage.googleapis.com"
    ]

-- | For tests that make VMs.
vmApis :: [Text]
vmApis = ["compute.googleapis.com"]

-- | What each is for is in the guide's table.
testRoles :: [Text]
testRoles =
    [ "roles/serviceusage.serviceUsageConsumer"
    , "roles/storage.admin"
    , "roles/artifactregistry.admin"
    , "roles/iam.serviceAccountAdmin"
    , "roles/iam.serviceAccountUser"
    , "roles/run.developer"
    , "roles/secretmanager.admin"
    ]

-- | Instances, disks and project metadata; firewall rules.
vmRoles :: [Text]
vmRoles = ["roles/compute.instanceAdmin.v1", "roles/compute.securityAdmin"]

apisOf :: Spec -> [Text]
apisOf spec = testApis <> (if spec.withVms then vmApis else [])

rolesOf :: Spec -> [Text]
rolesOf spec = testRoles <> (if spec.withVms then vmRoles else [])

testerAccountId :: Text
testerAccountId = "salmon-tests"

testerEmail :: Spec -> Text
testerEmail spec = testerAccountId <> "@" <> spec.project <> ".iam.gserviceaccount.com"

-------------------------------------------------------------------------------
-- The declaration

data ParentChoice = InOrganization Text | InFolder Text | DiscoverParent
    deriving (Eq, Show)

data Seed = Seed
    { seedAccount :: Text
    , seedBillingAccount :: Text
    , seedProject :: Text
    , seedParent :: ParentChoice
    , seedAdopt :: Bool
    , seedBudgetAmount :: Integer
    , seedBudgetCurrency :: Maybe Text
    , seedBudgetName :: Maybe Text
    , seedKeyFile :: Maybe FilePath
    , seedNoVms :: Bool
    , seedLiftKeyPolicy :: Bool
    , seedDeleteOnDown :: Bool
    }
    deriving (Eq, Show)

instance ParseRecord Seed where
    parseRecord =
        ( Seed
            <$> strOption (long "account" <> metavar "EMAIL" <> help "the Google account that does the setup; must be gcloud's active one")
            <*> strOption (long "billing-account" <> metavar "XXXXXX-XXXXXX-XXXXXX" <> help "the billing account that pays")
            <*> strOption (long "project" <> metavar "PROJECT_ID" <> help "the project to create for the tests")
            <*> ( (InOrganization <$> strOption (long "organization" <> metavar "ORG_ID" <> help "create it here (default: the account's only organization, or none)"))
                    <|> (InFolder <$> strOption (long "folder" <> metavar "FOLDER_ID" <> help "create it in this folder"))
                    <|> pure DiscoverParent
                )
            <*> switch (long "adopt" <> help "use a project that exists and that this binary did not create (never deleted)")
            <*> option auto (long "budget" <> metavar "AMOUNT" <> value 5 <> help "monthly budget in whole units; it alerts, it does not stop spending (default 5)")
            <*> optional (strOption (long "budget-currency" <> metavar "CUR" <> help "default: the billing account's, which is the only one Google accepts"))
            <*> optional (strOption (long "budget-name" <> metavar "NAME" <> help "the budget's name on the billing account, by which an existing one is found (default: salmon tests PROJECT_ID)"))
            <*> optional (strOption (long "key-file" <> metavar "PATH" <> help "where the tests' key goes (default ~/.config/salmon-test-keys/PROJECT_ID.json)"))
            <*> (flag' True (long "no-vms" <> help "leave out the Compute API and its two roles") <|> pure False)
            <*> switch (long "lift-key-policy" <> help "if the organization blocks service-account keys, lift that for this project while the key is created")
            <*> switch (long "delete-on-down" <> help "make `run down` delete the project (only one this binary created), the budget and the key file")
        )
            <**> helper

parseSeed :: Seed -> Either [Text] Seed
parseSeed s = case seedProblems s of
    [] -> Right s
    problems -> Left problems

-- | What is refused before anything is asked of GCP.
seedProblems :: Seed -> [Text]
seedProblems s =
    ["--project must be 6 to 30 characters of [a-z0-9-], start with a letter and not end with -" | not (validProjectId s.seedProject)]
        <> ["--account must be one e-mail address" | not (validEmail s.seedAccount)]
        <> ["--billing-account must look like 0X0X0X-0X0X0X-0X0X0X" | not (validBilling s.seedBillingAccount)]
        <> ["--organization and --folder take a number" | not (validParent s.seedParent)]
        <> ["--budget must be positive" | s.seedBudgetAmount <= 0]
        <> ["--budget-currency must be three capital letters" | Just c <- [s.seedBudgetCurrency], not (validCurrency c)]
        <> ["--delete-on-down cannot be used with --adopt: a project this binary did not create is never deleted" | s.seedAdopt && s.seedDeleteOnDown]
  where
    validEmail e = case Text.splitOn "@" e of
        [user, domain] -> not (Text.null user) && Text.isInfixOf "." domain && not (Text.any (`elem` (" \t\n," :: String)) e)
        _ -> False
    validBilling b = map Text.length (Text.splitOn "-" b) == [6, 6, 6] && Text.all (\c -> isAsciiUpper c || isDigit c || c == '-') b
    validParent p = case p of
        InOrganization n -> number n
        InFolder n -> number n
        DiscoverParent -> True
    number n = not (Text.null n) && Text.all isDigit n

validCurrency :: Text -> Bool
validCurrency c = Text.length c == 3 && Text.all isAsciiUpper c

validProjectId :: Text -> Bool
validProjectId t = case Text.uncons t of
    Just (c, _) ->
        isAsciiLower c
            && Text.length t >= 6
            && Text.length t <= 30
            && Text.all (\x -> isAsciiLower x || isDigit x || x == '-') t
            && not ("-" `Text.isSuffixOf` t)
    Nothing -> False

data ParentRef = OrganizationParent Text | FolderParent Text | NoParentRef
    deriving (Eq, Show, Generic)

instance FromJSON ParentRef
instance ToJSON ParentRef

data Spec = Spec
    { account :: Text
    , billingAccount :: Text
    , project :: Text
    , parent :: ParentRef
    , adopt :: Bool
    , budgetAmount :: Integer
    , budgetCurrency :: Text
    , budgetName :: Text
    , keyFile :: FilePath
    , withVms :: Bool
    , liftKeyPolicy :: Bool
    , deleteOnDown :: Bool
    }
    deriving (Eq, Show, Generic)

instance FromJSON Spec
instance ToJSON Spec

specFrom :: Seed -> ParentRef -> Text -> FilePath -> Spec
specFrom s p currency key =
    Spec
        { account = s.seedAccount
        , billingAccount = s.seedBillingAccount
        , project = s.seedProject
        , parent = p
        , adopt = s.seedAdopt
        , budgetAmount = s.seedBudgetAmount
        , budgetCurrency = currency
        , budgetName = fromMaybe ("salmon tests " <> s.seedProject) s.seedBudgetName
        , keyFile = key
        , withVms = not s.seedNoVms
        , liftKeyPolicy = s.seedLiftKeyPolicy
        , deleteOnDown = s.seedDeleteOnDown
        }

{- | Where a project goes when the seed does not say: the account's only
organization, or nowhere when it has none. Several is a question for the
operator.
-}
chooseParent :: [Text] -> Either Text ParentRef
chooseParent listed = case filter (not . Text.null) (map (Text.takeWhileEnd (/= '/') . Text.strip) listed) of
    [] -> Right NoParentRef
    [org] -> Right (OrganizationParent org)
    orgs -> Left ("the account sees several organizations (" <> Text.intercalate ", " orgs <> "): pass --organization or --folder")

-- | Reads the organization and the billing currency when the seed leaves them out. Changes nothing.
configure :: Configure IO Seed Spec
configure = Configure $ \s -> do
    either (fail . Text.unpack . Text.intercalate "; ") (const (pure ())) (parseSeed s)
    p <- case s.seedParent of
        InOrganization org -> pure (OrganizationParent org)
        InFolder folder -> pure (FolderParent folder)
        DiscoverParent
            | s.seedAdopt -> pure NoParentRef
            | otherwise -> do
                out <- ask s ["organizations", "list", "--format=value(name)"]
                either (fail . Text.unpack) pure (chooseParent (Text.lines out))
    currency <- case s.seedBudgetCurrency of
        Just c -> pure c
        Nothing -> Text.strip <$> ask s ["billing", "accounts", "describe", Text.unpack s.seedBillingAccount, "--format=value(currencyCode)"]
    unless (validCurrency currency) (fail "could not read the billing account's currency; pass --budget-currency")
    home <- getHomeDirectory
    key <- makeAbsolute (fromMaybe (home </> ".config" </> "salmon-test-keys" </> (Text.unpack s.seedProject <> ".json")) s.seedKeyFile)
    pure (specFrom s p currency key)
  where
    ask :: Seed -> [String] -> IO Text
    ask s args = do
        (code, out, err) <- gcloudRead (Core.withAccount (Core.Account s.seedAccount) args)
        case code of
            ExitSuccess -> pure (Text.decodeUtf8Lenient out)
            ExitFailure _ -> fail ("gcloud " <> unwords (take 3 args) <> " failed: " <> Text.unpack (Core.errorLine err))

-------------------------------------------------------------------------------
-- The graph

program :: Track' Spec
program = Track environment

environment :: Spec -> Op
environment spec =
    op "gcp-test-env" (deps [ready spec, theBudget spec, envFile spec]) $ \actions ->
        actions
            { Ext.help = "the real-GCP tests' project " <> spec.project
            , notes =
                [ if spec.deleteOnDown
                    then "`run down` deletes the project, the budget and the key file"
                    else "`run down` keeps everything; see --delete-on-down"
                , "to run the tests: . " <> Text.pack (envFilePath spec)
                ]
            , ref = mkRef "gcp-test-env" spec.project
            }

projectOf :: Spec -> Core.Project
projectOf spec = Core.Project spec.project

-- | A node @run down@ leaves as it is: deleting the project removes it, or nothing should.
kept :: Op -> Op
kept = amendNode $ \e -> e{down = pure (), notes = e.notes <> ["kept by `run down`"]}

onlyWhenDeleting :: Spec -> Op -> Op
onlyWhenDeleting spec = if spec.deleteOnDown then id else kept

identity :: Spec -> Op
identity spec = Core.declaredAccount reportPrint Core.gcloud (Core.Account spec.account)

{- | The project. 'ResourceManager.project' with its three actions guarded:
one that exists without 'envLabel' is refused unless adopted, and only one
with it is ever deleted.
-}
theProject :: Spec -> Op
theProject spec = amendNode guarded builtin `inject` identity spec
  where
    builtin = ResourceManager.project reportPrint Core.gcloud (ResourceManager.ProjectSpec (projectOf spec) toParent (Map.fromList [envLabel]))
    toParent = case spec.parent of
        OrganizationParent org -> ResourceManager.Organization org
        FolderParent folder -> ResourceManager.Folder folder
        NoParentRef -> ResourceManager.NoParent
    guarded e =
        e
            { notes =
                [ if spec.adopt
                    then "adopted: a project this binary did not create is accepted, and never deleted"
                    else "a project that exists without the label " <> fst envLabel <> "=" <> snd envLabel <> " is refused"
                , if spec.deleteOnDown then "down deletes the project and everything still in it" else "kept by `run down`"
                ]
            , check = verdict <$> readProject spec
            , up = do
                state <- readProject spec
                case state of
                    NoSuchProject -> e.up
                    UnreadableProject why -> refuse ("could not be read: " <> why)
                    _ -> case verdict state of
                        Success -> pure ()
                        Failure why -> refuse why
                        other -> refuse ("could not tell what the project is: " <> Text.pack (show other))
            , down = when spec.deleteOnDown $ do
                state <- readProject spec
                case deletionRefusal state of
                    Nothing -> unless (gone state) e.down
                    Just why -> refuse why
            }
    verdict = interpretProject spec.adopt
    gone s = s `elem` [NoSuchProject, PendingDeletion]
    refuse why = throwIO (userError (Text.unpack ("project " <> spec.project <> ": " <> why)))

theBilling :: Spec -> Op
theBilling spec =
    kept (Billing.linkBillingAccount reportPrint Core.gcloud (projectOf spec) (Billing.BillingAccount spec.billingAccount))
        `inject` theProject spec

enabled :: Spec -> Text -> Op
enabled spec name =
    kept (ServiceUsage.enableService reportPrint Core.gcloud (projectOf spec) (ServiceUsage.Api name))
        `inject` theBilling spec

theBudget :: Spec -> Op
theBudget spec =
    onlyWhenDeleting spec (Billing.budgetThrough (projectOf spec) reportPrint Core.gcloud declared)
        `inject` enabled spec Billing.budgetsApi
  where
    declared =
        Billing.Budget
            { Billing.bgAccount = Billing.BillingAccount spec.billingAccount
            , Billing.bgDisplayName = spec.budgetName
            , Billing.bgUnits = spec.budgetAmount
            , Billing.bgCurrency = spec.budgetCurrency
            , Billing.bgThresholds = [Billing.ThresholdRule t Billing.CurrentSpend | t <- [0.5, 0.9, 1]]
            , Billing.bgProject = Just (projectOf spec)
            }

tester :: Spec -> Op
tester spec =
    kept (Iam.serviceAccount reportPrint Core.gcloud (projectOf spec) testerAccountId)
        `inject` enabled spec "iam.googleapis.com"

{- | A role for the tests' account on the project. The builtin's check looks
for the role and the member anywhere in the policy, so a role somebody else
holds would read as granted once the account has any other; here the binding
itself is looked for ('roleGranted').
-}
granted :: Spec -> Text -> Op
granted spec role = kept (amendNode exact builtin) `inject` tester spec
  where
    builtin = Iam.iamBinding reportPrint Core.gcloud (Iam.IamBinding (Iam.ServiceAccount (testerEmail spec)) role ("projects/" <> spec.project))
    exact e = e{check = roleCheck}
    roleCheck = do
        (code, out, err) <- gcloudRead ["projects", "get-iam-policy", Text.unpack spec.project, "--format=json"]
        pure $ case code of
            ExitFailure _ -> Failure ("could not read the project's policy: " <> Core.errorLine err)
            ExitSuccess
                | roleGranted ("serviceAccount:" <> testerEmail spec) role out -> Success
                | otherwise -> Failure (role <> " is not granted")

keyDirectory :: Spec -> Op
keyDirectory spec = FS.sharedDir (FS.Directory (takeDirectory spec.keyFile))

-- | The tests' key, readable by its owner only; an existing file is kept as it is.
theKey :: Spec -> Op
theKey spec =
    foldl inject (onlyWhenDeleting spec (amendNode careful builtin)) ([tester spec, keyDirectory spec] <> [enabled spec orgPolicyApi | spec.liftKeyPolicy])
  where
    builtin = Iam.serviceAccountKey reportPrint Core.gcloud (Iam.ServiceAccountKey (projectOf spec) testerAccountId spec.keyFile)
    careful e =
        e
            { notes = e.notes <> ["an organization's block on keys is lifted for this project while the key is created" | spec.liftKeyPolicy]
            , up = do
                if spec.liftKeyPolicy then withKeyException spec e.up else explained e.up
                setFileMode spec.keyFile 0o600
            }
    explained act = do
        result <- try act
        case result of
            Right () -> pure ()
            Left (e :: SomeException)
                | "disableServiceAccountKeyCreation" `Text.isInfixOf` Text.pack (displayException e) ->
                    throwIO (userError "the organization blocks service-account keys; --lift-key-policy lifts that for this project while the key is created")
                | otherwise -> throwIO e

envFilePath :: Spec -> FilePath
envFilePath spec = takeDirectory spec.keyFile </> (Text.unpack spec.project <> ".env")

-- | Sourced by the shell that runs the tests.
envFileText :: Spec -> Text
envFileText spec =
    Text.unlines
        [ "# written by salmon-gcp-test-env; source it, then run cabal test salmon-apps"
        , "export SALMON_TEST_GCP_PROJECT=" <> quoted spec.project
        , "export SALMON_TEST_GCP_KEY_FILE=" <> quoted (Text.pack spec.keyFile)
        ]
  where
    quoted t = "'" <> Text.replace "'" "'\\''" t <> "'"

envFile :: Spec -> Op
envFile spec = onlyWhenDeleting spec (FS.filecontentsInSharedDir (FS.FileContents (envFilePath spec) (envFileText spec))) `inject` theKey spec

{- | Asks GCP as the tests' account, with a gcloud configuration of its own,
whether every API is on. A new key and new grants take a while to be
honoured, so @up@ waits for up to two minutes. No @check@: it is the check.
-}
ready :: Spec -> Op
ready spec =
    op "gcp-test-env-ready" (deps (theKey spec : map (enabled spec) (apisOf spec) <> map (granted spec) (rolesOf spec))) $ \actions ->
        actions
            { Ext.help = "asks GCP, as the tests' account, whether the tests can start in " <> spec.project
            , notes = ["runs on every pass"]
            , ref = mkRef "gcp-test-env-ready" spec.project
            , up = Core.retryingIO 12 10000000 $ do
                (code, out, err) <- asTester spec ["services", "list", "--enabled", "--project", Text.unpack spec.project, "--format=value(config.name)"]
                case code of
                    ExitFailure _ -> throwIO (userError ("the tests' account cannot list the APIs yet: " <> Text.unpack (withoutKeyPath spec (Core.errorLine err))))
                    ExitSuccess -> case apisOf spec \\ map Text.strip (Text.lines (Text.decodeUtf8Lenient out)) of
                        [] -> pure ()
                        missing -> throwIO (userError ("not enabled: " <> Text.unpack (Text.intercalate ", " missing)))
            }

-------------------------------------------------------------------------------
-- The project: whose it is

-- | Carried by every project this binary creates.
envLabel :: (Text, Text)
envLabel = ("salmon-test-env", "gcp-tests")

data ProjectState
    = NoSuchProject
    | PendingDeletion
    | -- | made by this binary: carries 'envLabel'
      OurProject
    | SomeonesProject
    | -- | why it could not be read
      UnreadableProject Text
    deriving (Eq, Show)

readProject :: Spec -> IO ProjectState
readProject spec = readProjectState <$> gcloudRead ["projects", "describe", Text.unpack spec.project, "--format=json(lifecycleState,labels)"]

{- | GCP answers "permission denied, or it may not exist" for an id nobody
uses as for somebody else's project; both read as 'NoSuchProject', and
creating the second then fails with GCP's own "already in use".
-}
readProjectState :: (ExitCode, ByteString, ByteString) -> ProjectState
readProjectState (ExitFailure _, _, err)
    | "may not exist" `BS.isInfixOf` err || Core.isNotFound err = NoSuchProject
    | otherwise = UnreadableProject (Core.errorLine err)
readProjectState (ExitSuccess, out, _) = case Aeson.decodeStrict out of
    Just (Object o) -> case KeyMap.lookup "lifecycleState" o of
        Just (String "ACTIVE")
            | Just (Object labels) <- KeyMap.lookup "labels" o
            , KeyMap.lookup "salmon-test-env" labels == Just (String (snd envLabel)) ->
                OurProject
            | otherwise -> SomeonesProject
        Just (String "DELETE_REQUESTED") -> PendingDeletion
        _ -> UnreadableProject "unexpected lifecycle state"
    _ -> UnreadableProject "gcloud's answer is not a JSON object"

interpretProject :: Bool -> ProjectState -> CheckResult
interpretProject adopted state = case state of
    OurProject -> Success
    SomeonesProject
        | adopted -> Success
        | otherwise -> Failure ("exists and was not created by salmon-gcp-test-env (no label " <> fst envLabel <> "); --adopt uses it as it is")
    NoSuchProject -> Failure "does not exist, or is not visible to this account"
    PendingDeletion -> Failure "is pending deletion: its id cannot be reused for about 30 days"
    UnreadableProject _ -> Unknown

-- | Why @run down@ must not delete it, if so.
deletionRefusal :: ProjectState -> Maybe Text
deletionRefusal state = case state of
    OurProject -> Nothing
    NoSuchProject -> Nothing
    PendingDeletion -> Nothing
    SomeonesProject -> Just "does not carry this binary's label; refusing to delete it"
    UnreadableProject why -> Just ("could not be read, so it is not deleted: " <> why)

-- | Whether a policy (@get-iam-policy --format=json@) has the member in an unconditional binding of the role.
roleGranted :: Text -> Text -> ByteString -> Bool
roleGranted member role raw = case Aeson.decodeStrict raw of
    Just (Object o) | Just (Array bindings) <- KeyMap.lookup "bindings" o -> any grants bindings
    _ -> False
  where
    grants (Object b) =
        KeyMap.lookup "role" b == Just (String role)
            && not (KeyMap.member "condition" b)
            && case KeyMap.lookup "members" b of
                Just (Array members) -> String member `elem` toList members
                _ -> False
    grants _ = False

-------------------------------------------------------------------------------
-- The organization's block on keys

orgPolicyApi :: Text
orgPolicyApi = "orgpolicy.googleapis.com"

keyConstraint :: Text
keyConstraint = "iam.managed.disableServiceAccountKeyCreation"

-- | The project's /own/ policy on 'keyConstraint', apart from what it inherits.
data PolicyState = NoOwnPolicy | OwnPolicy | UnreadablePolicy Text
    deriving (Eq, Show)

readPolicyState :: (ExitCode, ByteString, ByteString) -> PolicyState
readPolicyState (ExitSuccess, _, _) = OwnPolicy
readPolicyState (ExitFailure _, _, err)
    | Core.isNotFound err = NoOwnPolicy
    | otherwise = UnreadablePolicy (Core.errorLine err)

keyExceptionDocument :: Text -> Text
keyExceptionDocument pid =
    Text.unlines
        [ "name: projects/" <> pid <> "/policies/" <> keyConstraint
        , "spec:"
        , "  rules:"
        , "  - enforce: false"
        ]

{- | Creates the key with the block lifted on this project, and puts the block
back however that went. A project with a policy of its own on the constraint
is somebody's decision: the key is tried under it, and nothing is changed.

The exception is removed on an error or an interrupt; a killed process leaves
it behind. A later pass that finds the key does not look for it, so the
failure text and the guide say how to.
-}
withKeyException :: Spec -> IO () -> IO ()
withKeyException spec create = do
    state <- settledPolicy (12 :: Int)
    case state of
        OwnPolicy -> create
        UnreadablePolicy why -> throwIO (userError ("could not read the project's policy on service-account keys: " <> Text.unpack why))
        NoOwnPolicy -> (lift' >> Core.retryingIO 18 10000000 create) `finally` restore
  where
    pid = Text.unpack spec.project
    describeOwn = readPolicyState <$> gcloudRead ["org-policies", "describe", Text.unpack keyConstraint, "--project", pid]
    -- the API was enabled a moment ago
    settledPolicy n = do
        state <- describeOwn
        case state of
            UnreadablePolicy _ | n > 1 -> threadDelay 10000000 >> settledPolicy (n - 1)
            _ -> pure state
    lift' = withScratch $ \scratch -> do
        let path = scratch </> "policy.yaml"
        BS.writeFile path (Text.encodeUtf8 (keyExceptionDocument spec.project))
        must ["org-policies", "set-policy", path]
    restore = do
        result <- try (Core.retryingIO 6 10000000 removeException)
        case result of
            Right () -> pure ()
            Left (e :: SomeException) ->
                throwIO . userError $
                    "THE KEY POLICY EXCEPTION IS STILL IN PLACE on "
                        <> pid
                        <> "; remove it with: gcloud org-policies delete "
                        <> Text.unpack keyConstraint
                        <> " --project="
                        <> pid
                        <> " ("
                        <> displayException e
                        <> ")"
    removeException = do
        state <- describeOwn
        case state of
            NoOwnPolicy -> pure ()
            _ -> do
                must ["org-policies", "delete", Text.unpack keyConstraint, "--project", pid]
                after <- describeOwn
                unless (after == NoOwnPolicy) (throwIO (userError "the exception is still there after deleting it"))
    must args = do
        (code, _, err) <- gcloudRead args
        unless (code == ExitSuccess) (throwIO (userError ("gcloud " <> unwords (take 2 args) <> ": " <> Text.unpack (Core.errorLine err))))

-------------------------------------------------------------------------------
-- Running gcloud

gcloudRead :: [String] -> IO (ExitCode, ByteString, ByteString)
gcloudRead = runQuietly . Core.gcloudProc

-- | An empty standard input, never this process's.
runQuietly :: CreateProcess -> IO (ExitCode, ByteString, ByteString)
runQuietly p = readCreateProcessWithExitCode p ""

{- | The environment of a gcloud that acts as the tests' account: nothing
inherited that could name another identity, and a configuration of its own.
-}
testerEnvironment :: FilePath -> FilePath -> [(String, String)] -> [(String, String)]
testerEnvironment scratch key inherited =
    [("CLOUDSDK_CONFIG", scratch), ("CLOUDSDK_AUTH_CREDENTIAL_FILE_OVERRIDE", key)]
        <> [kv | kv@(k, _) <- inherited, not (any (`isPrefixOf` k) ["CLOUDSDK_", "GOOGLE_", "BOTO_"])]

asTester :: Spec -> [String] -> IO (ExitCode, ByteString, ByteString)
asTester spec args = withScratch $ \scratch -> do
    inherited <- getEnvironment
    runQuietly (Core.gcloudProc args){env = Just (testerEnvironment scratch spec.keyFile inherited)}

withoutKeyPath :: Spec -> Text -> Text
withoutKeyPath spec = Text.replace (Text.pack spec.keyFile) "<key file>"

-- | A directory only this user can enter, removed afterwards.
withScratch :: (FilePath -> IO a) -> IO a
withScratch act = do
    tmp <- getTemporaryDirectory
    pid <- getProcessID
    let path = tmp </> ("salmon-gcp-test-env-" <> show pid)
    removePathForcibly path
    createDirectoryIfMissing False path
    setFileMode path 0o700
    act path `finally` removePathForcibly path
