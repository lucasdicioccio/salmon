{- | Layer 0: what @salmon-gcp-test-env@ declares, refuses and reads. No
gcloud is run and no node's @up@, @check@ or @down@.
-}
module Test.GcpTestEnvSpec (tests) where

import Data.Aeson (Value, object, (.=))
import qualified Data.Aeson as Aeson
import qualified Data.ByteString.Lazy as LBS
import Data.List (sort)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.IO as Text
import System.Exit (ExitCode (..))
import Test.QuickCheck hiding (Success)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)
import Test.Tasty.QuickCheck (testProperty)

import Salmon.Actions.UpDown (CheckResult (..))
import Salmon.Builtin.Extension (Extension, dynamics, evalDeps, help, notes, ref)
import Salmon.Op.Actions (Act (..))
import qualified Salmon.Op.Dag as Dag
import Salmon.Op.Ref (Ref)
import Salmon.Op.Track (Track (..))

import GcpTestEnv
import Test.GcpLive (requiredApis)

tests :: TestTree
tests =
    testGroup
        "salmon-gcp-test-env (Layer 0)"
        [ testCase "the APIs are the ones the tier's pre-flight wants" $
            assertEqual "" (sort requiredApis) (sort testApis)
        , testCase "the setup guide names every role and API" guideAgrees
        , testCase "the graph has every API and role once, and no conflict" wholeGraph
        , testCase "--no-vms leaves Compute out" withoutVms
        , testCase "everything waits for the project, which waits for the account" order
        , testCase "the key waits for its account, and for the policy API only with --lift-key-policy" keyOrder
        , testCase "run down keeps everything unless told to delete" keptByDefault
        , testCase "a project: ours, somebody's, absent, pending deletion, unreadable" projectVerdicts
        , testCase "only a labelled project may be deleted" deletions
        , testCase "a role counts only in its own unconditional binding" roles
        , testCase "a policy on the constraint: absent, there, unreadable" policies
        , testCase "the parent: none, one, several" parents
        , testCase "a seed is refused for each mistake" refusals
        , testCase "the tests' gcloud inherits no identity" testerEnv
        , testProperty "a directive survives JSON" $ \(ASpec s) -> Aeson.decode (Aeson.encode s) === Just s
        , testProperty "building the graph twice gives the same nodes" $ \(ASpec s) -> refsOf s === refsOf s
        , testProperty "no declaration of the environment collides with itself" $ \(ASpec s) -> null (Dag.dagConflicts (dagOf s))
        , testProperty "an adopted project is never one to delete" $ \v l ->
            let state = projectAnswer (if v then "ACTIVE" else "DELETE_REQUESTED") (if l then Just "other" else Nothing)
             in v ==> deletionRefusal state =/= Nothing
        , testProperty "the env file quotes whatever the path holds" $ \(ASpec s) p ->
            let path = '/' : filter (`notElem` ("\n\0\1" :: String)) p
                text = envFileText s{keyFile = path}
             in unquote (last (Text.lines text)) === "export SALMON_TEST_GCP_KEY_FILE=" <> Text.pack path
        ]

-------------------------------------------------------------------------------

base :: Spec
base =
    Spec
        { account = "someone@example.org"
        , billingAccount = "000000-111111-222222"
        , project = "salmon-tests-abc"
        , parent = OrganizationParent "123"
        , adopt = False
        , budgetAmount = 5
        , budgetCurrency = "EUR"
        , budgetName = "salmon tests"
        , keyFile = "/keys/salmon-tests-abc.json"
        , withVms = True
        , liftKeyPolicy = False
        , deleteOnDown = False
        }

newtype ASpec = ASpec Spec deriving (Show)

instance Arbitrary ASpec where
    arbitrary = do
        vms <- arbitrary
        lifted <- arbitrary
        adopted <- arbitrary
        deleting <- arbitrary
        amount <- getPositive <$> arbitrary
        p <- elements [OrganizationParent "123", FolderParent "456", NoParentRef]
        suffix <- vectorOf 5 (elements (['a' .. 'z'] <> ['0' .. '9']))
        pure (ASpec base{withVms = vms, liftKeyPolicy = lifted, adopt = adopted, deleteOnDown = deleting && not adopted, budgetAmount = amount, parent = p, project = "salmon-" <> Text.pack suffix})

seed :: Seed
seed =
    Seed
        { seedAccount = "someone@example.org"
        , seedBillingAccount = "000000-111111-22222A"
        , seedProject = "salmon-tests-abc"
        , seedParent = DiscoverParent
        , seedAdopt = False
        , seedBudgetAmount = 5
        , seedBudgetCurrency = Nothing
        , seedBudgetName = Nothing
        , seedKeyFile = Nothing
        , seedNoVms = False
        , seedLiftKeyPolicy = False
        , seedDeleteOnDown = False
        }

dagOf :: Spec -> Dag.Dag Extension
dagOf = Dag.foldDag Dag.sameRepresentative . evalDeps . run program

refsOf :: Spec -> [Ref]
refsOf = Map.keys . Dag.dagNodes . dagOf

helps :: Spec -> [Text]
helps s = [a.extension.help | a <- Map.elems (Dag.dagNodes (dagOf s))]

theOne :: Text -> Dag.Dag Extension -> IO Ref
theOne words' dag = case [rf | (rf, a) <- Map.toList (Dag.dagNodes dag), words' `Text.isInfixOf` a.extension.help] of
    [rf] -> pure rf
    found -> assertFailure (show (length found) <> " nodes say " <> Text.unpack words')

-- | Everything a node waits for, however far.
below :: Dag.Dag Extension -> Ref -> Set.Set Ref
below dag = go Set.empty . directly
  where
    directly r = Map.findWithDefault [] r (Dag.dagDependencies dag)
    go seen [] = seen
    go seen (r : rs)
        | r `Set.member` seen = go seen rs
        | otherwise = go (Set.insert r seen) (directly r <> rs)

-------------------------------------------------------------------------------

guideAgrees :: IO ()
guideAgrees = do
    guide <- Text.readFile "../resources/gcp-real-tests.md"
    assertEqual "not in the guide" [] [t | t <- testRoles <> vmRoles <> testApis <> vmApis, not (t `Text.isInfixOf` guide)]

wholeGraph :: IO ()
wholeGraph = do
    let hs = helps base
        count t = length (filter (t `Text.isInfixOf`) hs)
    assertEqual "APIs" [1 | _ <- apisOf base] [count ("enables the " <> a <> " ") | a <- apisOf base]
    assertEqual "roles" [1 | _ <- rolesOf base] [count ("grants " <> r <> " ") | r <- rolesOf base]
    assertBool "conflicts" (null (Dag.dagConflicts (dagOf base)))

withoutVms :: IO ()
withoutVms = assertEqual "" [] (filter ("compute" `Text.isInfixOf`) (helps base{withVms = False}))

order :: IO ()
order = do
    let dag = dagOf base
    projectRef <- theOne "creates GCP project" dag
    who <- theOne "asserts the account" dag
    assertBool "the project waits for the account" (who `Set.member` below dag projectRef)
    readyRef <- theOne "asks GCP, as the tests' account" dag
    budgetRef <- theOne "budget " dag
    mapM_ (\r -> assertBool "waits for the project" (projectRef `Set.member` below dag r)) [readyRef, budgetRef]
    grants <- mapM (\r -> theOne ("grants " <> r <> " ") dag) (rolesOf base)
    assertBool "ready waits for every role" (Set.fromList grants `Set.isSubsetOf` below dag readyRef)

keyOrder :: IO ()
keyOrder = do
    let lifted = dagOf base{liftKeyPolicy = True}
    key <- theOne "writes a service account key" lifted
    policyApi <- theOne "enables the orgpolicy.googleapis.com API" lifted
    sa <- theOne "creates service account" lifted
    assertBool "" (Set.fromList [policyApi, sa] `Set.isSubsetOf` below lifted key)
    assertEqual "not without it" [] (filter ("orgpolicy" `Text.isInfixOf`) (helps base))

keptByDefault :: IO ()
keptByDefault = do
    let says s t = length [() | a <- Map.elems (Dag.dagNodes (dagOf s)), a.extension.help `has` t, "kept by `run down`" `elem` a.extension.notes]
        has h t = t `Text.isInfixOf` h
        subjects = ["creates GCP project", "budget ", "writes a service account key", "creates service account", ".env"]
    assertEqual "default" [1 | _ <- subjects] (map (says base) subjects)
    assertEqual "deleting" [0, 0, 0, 1, 0] (map (says base{deleteOnDown = True}) subjects)

-- | What @gcloud projects describe@ answers.
projectAnswer :: Text -> Maybe Text -> ProjectState
projectAnswer state labelled = readProjectState (ExitSuccess, encoded (object (("lifecycleState" .= state) : ["labels" .= object ["salmon-test-env" .= l] | Just l <- [labelled]])), "")
  where
    encoded = LBS.toStrict . Aeson.encode

projectVerdicts :: IO ()
projectVerdicts = do
    assertEqual "ours" OurProject (projectAnswer "ACTIVE" (Just "gcp-tests"))
    assertEqual "no label" SomeonesProject (projectAnswer "ACTIVE" Nothing)
    assertEqual "another value" SomeonesProject (projectAnswer "ACTIVE" (Just "prod"))
    assertEqual "pending" PendingDeletion (projectAnswer "DELETE_REQUESTED" (Just "gcp-tests"))
    let failing err = readProjectState (ExitFailure 1, "", err)
    assertEqual "absent" NoSuchProject (failing "ERROR: (gcloud.projects.describe) [a@b.c] does not have permission to access projects instance [x] (or it may not exist): The caller does not have permission")
    case failing "ERROR: Reauthentication failed. cannot prompt during non-interactive execution." of
        UnreadableProject _ -> pure ()
        other -> assertFailure (show other)
    assertEqual "ours is fine" Success (interpretProject False OurProject)
    assertEqual "adopted" Success (interpretProject True SomeonesProject)
    assertEqual "unreadable" Unknown (interpretProject True (UnreadableProject "x"))
    assertBool "not adopted" (interpretProject False SomeonesProject /= Success)

deletions :: IO ()
deletions = do
    assertEqual "ours" Nothing (deletionRefusal OurProject)
    assertEqual "already gone" [Nothing, Nothing] (map deletionRefusal [NoSuchProject, PendingDeletion])
    assertBool "somebody's" (deletionRefusal SomeonesProject /= Nothing)
    assertBool "unreadable" (deletionRefusal (UnreadableProject "x") /= Nothing)

roles :: IO ()
roles = do
    let me = "serviceAccount:me@p.iam.gserviceaccount.com"
        binding r ms = object ["role" .= (r :: Text), "members" .= (ms :: [Text])]
        policy bs = LBS.toStrict (Aeson.encode (object ["bindings" .= (bs :: [Value])]))
        conditional = object ["role" .= ("roles/a" :: Text), "members" .= [me], "condition" .= object ["title" .= ("t" :: Text)]]
    assertEqual "granted" True (roleGranted me "roles/a" (policy [binding "roles/a" ["user:x@y.z", me]]))
    assertEqual "somebody else's role, and ours" False (roleGranted me "roles/a" (policy [binding "roles/a" ["user:x@y.z"], binding "roles/b" [me]]))
    assertEqual "a longer role name" False (roleGranted me "roles/a" (policy [binding "roles/a.b" [me]]))
    assertEqual "conditional" False (roleGranted me "roles/a" (policy [conditional]))
    assertEqual "not JSON" False (roleGranted me "roles/a" "oops")

policies :: IO ()
policies = do
    assertEqual "there" OwnPolicy (readPolicyState (ExitSuccess, "name: x", ""))
    assertEqual "absent" NoOwnPolicy (readPolicyState (ExitFailure 1, "", "ERROR: (gcloud.org-policies.describe) NOT_FOUND: Requested entity was not found."))
    case readPolicyState (ExitFailure 1, "", "ERROR: PERMISSION_DENIED: Organization Policy API has not been used in project p before or it is disabled.") of
        UnreadablePolicy _ -> pure ()
        other -> assertFailure (show other)
    assertBool "the document lifts this constraint on this project only" $
        all (`Text.isInfixOf` keyExceptionDocument "p-1") ["projects/p-1/policies/" <> keyConstraint, "enforce: false"]

parents :: IO ()
parents = do
    assertEqual "none" (Right NoParentRef) (chooseParent ["", " "])
    assertEqual "one" (Right (OrganizationParent "42")) (chooseParent ["organizations/42"])
    assertBool "several" (either (const True) (const False) (chooseParent ["organizations/42", "organizations/43"]))

refusals :: IO ()
refusals = do
    assertEqual "a good one" [] (seedProblems seed)
    let one s = assertEqual (show s) 1 (length (seedProblems s))
    mapM_
        one
        [ seed{seedProject = "Bad"}
        , seed{seedProject = Text.replicate 31 "a"}
        , seed{seedProject = "ends-with-"}
        , seed{seedAccount = "nobody"}
        , seed{seedBillingAccount = "my billing"}
        , seed{seedParent = InOrganization "buckets"}
        , seed{seedBudgetAmount = 0}
        , seed{seedBudgetCurrency = Just "eur"}
        , seed{seedAdopt = True, seedDeleteOnDown = True}
        ]

testerEnv :: IO ()
testerEnv =
    assertEqual
        ""
        [("CLOUDSDK_CONFIG", "/s"), ("CLOUDSDK_AUTH_CREDENTIAL_FILE_OVERRIDE", "/k"), ("PATH", "/bin")]
        (testerEnvironment "/s" "/k" [("PATH", "/bin"), ("CLOUDSDK_CORE_ACCOUNT", "me"), ("CLOUDSDK_CONFIG", "/home"), ("GOOGLE_APPLICATION_CREDENTIALS", "/x"), ("BOTO_CONFIG", "/y")])

-- | What a shell makes of a line holding one single-quoted word.
unquote :: Text -> Text
unquote = Text.replace "\1" "'" . Text.replace "'" "" . Text.replace "'\\''" "\1"
