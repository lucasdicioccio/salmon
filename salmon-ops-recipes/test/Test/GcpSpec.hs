{-# LANGUAGE OverloadedStrings #-}

{- | Layer 0 coverage for the pure @check@-verdict interpreters under
"Salmon.Builtin.Nodes.Gcp" -- each node shells out to @gcloud@/@ssh@ to get
its raw exit code and output, then hands that to a pure function that draws
the 'CheckResult'. Splitting the decision out (the same shape as
"Salmon.Builtin.Nodes.Systemd"'s @interpretShow@, see @Test.SystemdSpec@) is
what makes it testable without a real GCP project.
-}
module Test.GcpSpec (tests) where

import Control.Exception (SomeException, try)
import Data.IORef (atomicModifyIORef', modifyIORef', newIORef, readIORef)
import Data.Aeson (Value (..), decodeStrict, encode, object, toJSONList, (.=))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Lazy as LByteString
import Data.Bits (xor)
import Data.Char (isAsciiLower, isDigit)
import Data.List (foldl', isInfixOf, isPrefixOf, isSubsequenceOf, nub, sort, tails)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Data.Foldable (toList)
import Data.Time.Clock (UTCTime, addUTCTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Data.Time.Format (defaultTimeLocale, formatTime)
import Data.Time.LocalTime (hoursToTimeZone, utcToZonedTime)
import qualified Data.Map as Map
import qualified Data.Set as Set
import Data.Word (Word64)
import GHC.IO.Exception (ExitCode (..))
import System.Directory (createDirectory)
import System.Environment (getEnv)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Process (CreateProcess (env), proc, readCreateProcessWithExitCode, readProcessWithExitCode)
import System.Process.ListLike (CmdSpec (..), CreateProcess, cmdspec)
import Test.QuickCheck (Gen, Property, arbitrary, choose, conjoin, counterexample, elements, forAll, listOf, listOf1, oneof, property, (.&&.), (===), (==>))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, testCase)
import Test.Tasty.QuickCheck (testProperty)

import Salmon.Actions.UpDown (CheckResult (..))
import Salmon.Builtin.Extension (Extension (..), Op, evalDeps, ignoreTrack, nodeps, op)
import Salmon.Builtin.Nodes.Binary (prepare)
import qualified Salmon.Builtin.Nodes.Binary as Binary
import qualified Salmon.Builtin.Nodes.Gcp.ArtifactRegistry as ArtifactRegistry
import qualified Salmon.Builtin.Nodes.Gcp.Billing as Billing
import qualified Salmon.Builtin.Nodes.Gcp.CloudDns as CloudDns
import qualified Salmon.Builtin.Nodes.Gcp.CloudRun as CloudRun
import qualified Salmon.Builtin.Nodes.Gcp.Compute as Compute
import qualified Salmon.Builtin.Nodes.Gcp.Core as Core
import qualified Salmon.Builtin.Nodes.Gcp.Iam as Iam
import qualified Salmon.Builtin.Nodes.Gcp.LoadBalancing as LoadBalancing
import qualified Salmon.Builtin.Nodes.Gcp.Monitoring as Monitoring
import qualified Salmon.Builtin.Nodes.Gcp.ResourceManager as ResourceManager
import qualified Salmon.Builtin.Nodes.Gcp.SecretManager as SecretManager
import qualified Salmon.Builtin.Nodes.Gcp.ServiceUsage as ServiceUsage
import qualified Salmon.Builtin.Nodes.Gcp.Storage as Storage
import qualified Salmon.Builtin.Nodes.Rsync as Rsync
import qualified Salmon.Builtin.Nodes.Ssh as Ssh
import Salmon.Op.Actions (Act (..))
import qualified Salmon.Op.Dag as Dag
import Salmon.Op.OpGraph (inject)
import Salmon.Op.Ref (mkRef)
import Salmon.Reporter (silent)
import qualified SreBox.Gcp.CloudRunAlerts as CloudRunAlerts
import qualified SreBox.Gcp.VmProvision as VmProvision

tests :: TestTree
tests =
    testGroup
        "Salmon.Builtin.Nodes.Gcp"
        [ testGroup "Core.interpretAdc" adcTests
        , testGroup "Core.declaredAccount" accountTests
        , testGroup "Compute.interpretInstanceStatus" instanceTests
        , testGroup "Compute.instanceScopes" instanceScopeTests
        , testGroup "Compute.instanceMachineType" instanceMachineTypeTests
        , testGroup "Compute.instanceScopeChange" instanceScopeChangeTests
        , testGroup "Compute.instanceRunLimit" instanceRunLimitTests
        , testGroup "Compute.instanceOwner" instanceOwnerTests
        , testGroup "Storage.interpretBucketDescribe" bucketTests
        , testGroup "Storage bucket settings" bucketSettingsTests
        , testGroup "Storage bucket contents" bucketContentsTests
        , testGroup "ArtifactRegistry.interpretRepoDescribe" repoTests
        , testGroup "CloudRun.interpretServiceDescribe" cloudRunTests
        , testGroup "Iam" iamTests
        , testGroup "LoadBalancing" lbTests
        , testGroup "ServiceUsage" serviceUsageTests
        , testGroup "Billing.interpretBillingDescribe" billingTests
        , testGroup "ResourceManager" projectTests
        , testGroup "Compute (tier 2 resources)" vmTests
        , testGroup "Compute (tier 3 resources)" lbBackendTests
        , testGroup "Compute.firewallRule drift" firewallDriftTests
        , testGroup "describe presence (address, instance down, secret, service account, custom role)" presenceAuditTests
        , testGroup "SecretManager" secretTests
        , testGroup "CloudRun options" cloudRunOptionTests
        , testGroup "Ssh.ClientOpts" clientOptsTests
        , testGroup "Monitoring" monitoringTests
        , testGroup "CloudDns" cloudDnsTests
        , testGroup "CloudDns record sets" cloudDnsRecordTests
        , testGroup "SreBox.Gcp.CloudRunAlerts" cloudRunAlertsTests
        , testGroup "SreBox.Gcp.VmProvision.caTrustStartupScript" caTrustScriptTests
        ]

-- | Extracts the argument list of a prepared gcloud 'CreateProcess', for
-- asserting on rendered command-line shape without actually invoking gcloud.
processArgs :: CreateProcess -> [String]
processArgs p = case cmdspec p of
    RawCommand _path args -> args
    ShellCommand s -> [s]

isFailure :: CheckResult -> Bool
isFailure (Failure _) = True
isFailure _ = False

-------------------------------------------------------------------------------

adcTests :: [TestTree]
adcTests =
    [ testCase "a printed token means ADC is usable" $
        assertEqual "" Success (Core.interpretAdc ExitSuccess)
    , testCase "no token means ADC is not configured" $
        assertBool "" (isFailure (Core.interpretAdc (ExitFailure 1)))
    , testCase "every gcloud invocation is non-interactive" $ do
        -- no node's process reads the pass's standard input, so a prompt
        -- could never be answered: gcloud is told not to ask.
        assertEqual "" ["config", "get-value", "account", "--quiet"] (processArgs (Core.gcloudProc Core.activeAccountArgs))
        assertEqual "said once, wherever the caller put it" ["x", "--quiet", "--project", "p"] (processArgs (Core.gcloudProc ["x", "--quiet", "--project", "p"]))
    ]

-------------------------------------------------------------------------------

accountTests :: [TestTree]
accountTests =
    [ testCase "the active account is read from the core/account property" $
        assertEqual "" ["config", "get-value", "account"] Core.activeAccountArgs
    , testCase "the declared account being active is satisfied" $
        assertEqual "" Success (verdict ExitSuccess "deployer@example.com\n")
    , testCase "addresses compare without regard to case" $
        assertEqual "" Success (verdict ExitSuccess "Deployer@Example.com\n")
    , testCase "another active account is refused, naming both" $
        case verdict ExitSuccess "someone-else@example.com\n" of
            Failure why -> do
                assertBool "names the active one" ("someone-else@example.com" `Text.isInfixOf` why)
                assertBool "names the declared one" ("deployer@example.com" `Text.isInfixOf` why)
            other -> assertBool ("expected Failure, got " <> show other) False
    , testCase "an account that merely contains the declared one is refused" $
        assertBool "" (isFailure (verdict ExitSuccess "not-deployer@example.com\n"))
    , testCase "no active account is refused (empty stdout, or the old (unset) on stdout)" $ do
        assertBool "empty" (isFailure (verdict ExitSuccess ""))
        assertBool "unset" (isFailure (verdict ExitSuccess "(unset)\n"))
    , testCase "gcloud failing is a Failure, never a pass" $
        assertBool "" (isFailure (verdict (ExitFailure 1) "deployer@example.com\n"))
    , testCase "--account is appended to an argument list" $
        assertEqual
            ""
            ["auth", "print-access-token", "--account", "deployer@example.com"]
            (Core.withAccount declared ["auth", "print-access-token"])
    , testCase "the node never shows the address: its help and notes carry a digest" $ do
        let exts = [act.extension | act <- Map.elems (Dag.dagNodes (Dag.foldDag Dag.sameRepresentative (evalDeps (Core.declaredAccount silent ignoreTrack declared))))]
        assertEqual "one node" 1 (length exts)
        mapM_
            ( \e -> do
                let shown = e.help : e.notes
                assertBool ("no address in " <> show shown) (not (any ("example.com" `Text.isInfixOf`) shown))
                assertEqual "" ["declared account digest: " <> Core.accountDigest declared] e.notes
            )
            exts
    , testCase "the digest is pinned, ignores case and surrounding space, and tells accounts apart" $ do
        assertEqual "" "sha256:" (Text.take 7 (Core.accountDigest declared))
        assertEqual "16 hex digits" 23 (Text.length (Core.accountDigest declared))
        assertEqual "" (Core.accountDigest declared) (Core.accountDigest (Core.Account " Deployer@Example.COM\n"))
        assertBool "" (Core.accountDigest declared /= Core.accountDigest (Core.Account "someone-else@example.com"))
        -- sha256("deployer@example.com"), so the note's text cannot drift unnoticed
        assertEqual "" pinnedDigest (Core.accountDigest declared)
    ]
  where
    declared = Core.Account "deployer@example.com"
    verdict = Core.interpretAccount declared
    pinnedDigest = "sha256:7454584d6cc0ab24"

-------------------------------------------------------------------------------

instanceTests :: [TestTree]
instanceTests =
    [ testCase "RUNNING is satisfied" $
        assertEqual "" Success (Compute.interpretInstanceStatus on ExitSuccess "RUNNING")
    , testCase "TERMINATED needs bringing up" $
        assertBool "" (isFailure (Compute.interpretInstanceStatus on ExitSuccess "TERMINATED"))
    , testCase "transitional states are Unknown, not Failure" $ do
        assertEqual "provisioning" Unknown (Compute.interpretInstanceStatus on ExitSuccess "PROVISIONING")
        assertEqual "staging" Unknown (Compute.interpretInstanceStatus on ExitSuccess "STAGING")
        assertEqual "stopping" Unknown (Compute.interpretInstanceStatus on ExitSuccess "STOPPING")
    , testCase "an unrecognized status is a Failure, not a crash" $
        assertBool "" (isFailure (Compute.interpretInstanceStatus on ExitSuccess "SOME-NEW-STATUS"))
    , testCase "describe failing outright (e.g. instance absent) is a Failure" $
        assertBool "" (isFailure (Compute.interpretInstanceStatus on (ExitFailure 1) ""))
    , testCase "up creates an absent instance" $
        assertEqual "" Compute.CreateInstance (Compute.planInstanceUp on (ExitFailure 1) "")
    , testCase "up starts a stopped instance rather than re-creating it" $
        assertEqual "" Compute.StartInstance (Compute.planInstanceUp on ExitSuccess "TERMINATED")
    , testCase "up resumes a suspended instance" $
        assertEqual "" Compute.ResumeInstance (Compute.planInstanceUp on ExitSuccess "SUSPENDED")
    , testCase "up leaves a running instance alone" $
        assertEqual "" Compute.AlreadyThere (Compute.planInstanceUp on ExitSuccess "RUNNING")
    , testCase "up refuses to act on a transitional status" $
        assertEqual "" (Compute.CannotActYet "STOPPING") (Compute.planInstanceUp on ExitSuccess "STOPPING")
    , testCase "declared stopped: TERMINATED is satisfied and RUNNING is not" $ do
        assertEqual "" Success (Compute.interpretInstanceStatus off ExitSuccess "TERMINATED")
        assertBool "" (isFailure (Compute.interpretInstanceStatus off ExitSuccess "RUNNING"))
    , testCase "declared stopped: up stops a running instance and leaves a stopped one alone" $ do
        assertEqual "" Compute.StopInstance (Compute.planInstanceUp off ExitSuccess "RUNNING")
        assertEqual "" Compute.AlreadyThere (Compute.planInstanceUp off ExitSuccess "TERMINATED")
        assertEqual "" Compute.CreateInstance (Compute.planInstanceUp off (ExitFailure 1) "")
    , testCase "declared stopped: a suspended instance is not stopped blindly" $
        assertBool "" (case Compute.planInstanceUp off ExitSuccess "SUSPENDED" of Compute.CannotActYet _ -> True; _ -> False)
    , testCase "for down, a stopped instance is still present; an absent one is not" $ do
        assertEqual "" Success (Compute.interpretInstancePresence ExitSuccess "")
        assertBool "" (isFailure (Compute.interpretInstancePresence (ExitFailure 1) "ERROR: (gcloud.compute.instances.describe) Could not fetch resource:\n - The resource 'projects/p/zones/z/instances/toy-vm' was not found\n"))
        assertEqual "could not tell" Unknown (Compute.interpretInstancePresence (ExitFailure 1) "")
    , testCase "stop is rendered like start" $
        assertEqual
            ""
            (RawCommand "gcloud" ["compute", "instances", "stop", "toy-vm", "--zone", "europe-west1-b", "--project", "p", "--quiet"])
            (cmdspec (prepare Compute.computeCommand (Compute.InstancesStop toyInstance)))
    ]
  where
    on = Compute.PoweredOn
    off = Compute.PoweredOff
    toyInstance =
        Compute.Instance
            { Compute.instanceName = "toy-vm"
            , Compute.instanceProject = Core.Project "p"
            , Compute.instanceZone = Core.Zone "europe-west1-b"
            , Compute.instanceMachineType = Compute.Custom "e2-micro"
            , Compute.instanceBootDisk = Compute.BootDisk 10 Nothing (Just "ubuntu-2404-lts-amd64") (Just "ubuntu-os-cloud")
            , Compute.instanceNetwork = "default"
            , Compute.instanceSubnet = "default"
            , Compute.instanceServiceAccount = Nothing
            , Compute.instanceMetadata = Map.fromList [("enable-oslogin", "FALSE")]
            , Compute.instanceMetadataFiles = Map.fromList [("startup-script", "/tmp/w/startup-script.sh")]
            , Compute.instanceExternalAddress = Compute.ReservedExternal "toy-ip"
            , Compute.instanceInternalAddress = Compute.EphemeralInternal
            , Compute.instanceTags = ["toy-ssh"]
            , Compute.instancePower = Compute.PoweredOn
            , Compute.instanceScopes = Compute.DefaultScopes
            , Compute.instanceScopeChange = Compute.RefuseScopeChange
            , Compute.instanceMachineTypeChange = Compute.RefuseMachineTypeChange
            , Compute.instanceRunLimit = Compute.NoRunLimit
            , Compute.instanceOwner = Nothing
            , Compute.instanceGpu = Compute.NoGpu
            , Compute.instanceTermination = Compute.defaultTermination
            }

-------------------------------------------------------------------------------

instanceScopeTests :: [TestTree]
instanceScopeTests =
    [ testCase "an instance declaring no scope is the command, ref, help and notes it was" $ do
        assertEqual
            "create"
            [ "compute", "instances", "create", "toy-vm"
            , "--machine-type", "e2-micro"
            , "--boot-disk-size", "10GB"
            , "--network", "default"
            , "--subnet", "default"
            , "--zone", "europe-west1-b"
            , "--project", "p"
            , "--image-family", "ubuntu-2404-lts-amd64"
            , "--image-project", "ubuntu-os-cloud"
            , "--metadata", "enable-oslogin=FALSE"
            , "--metadata-from-file", "startup-script=/tmp/w/startup-script.sh"
            , "--address", "toy-ip"
            , "--tags", "toy-ssh"
            , "--quiet"
            ]
            (createArgs inst)
        let act = node inst
        assertEqual "ref" (mkRef "gcp-instance" ("p" :: Text.Text, "europe-west1-b" :: Text.Text, "toy-vm" :: Text.Text)) act.extension.ref
        assertEqual "help" "creates GCE instance toy-vm" act.extension.help
        assertEqual "notes" [] act.extension.notes
    , testCase "declared scopes are passed as written, after everything else" $
        assertEqual
            ""
            (init (createArgs inst) <> ["--scopes", "storage-rw,https://www.googleapis.com/auth/logging.write", "--quiet"])
            (createArgs (scoped ["storage-rw", "https://www.googleapis.com/auth/logging.write"]))
    , testCase "an empty declaration is no scope at all" $
        assertEqual "" (init (createArgs inst) <> ["--no-scopes", "--quiet"]) (createArgs (scoped []))
    , testCase "declared scopes are the same node, described differently" $ do
        assertEqual "ref" (node inst).extension.ref (node (scoped ["storage-rw"])).extension.ref
        assertEqual "help" (node inst).extension.help (node (scoped ["storage-rw"])).extension.help
        assertEqual "notes" ["scopes: storage-rw"] (node (scoped ["storage-rw"])).extension.notes
        assertEqual "none" ["scopes: none"] (node (scoped [])).extension.notes
        assertBool "another set is another description" ((node (scoped ["storage-rw"])).extension.notes /= (node (scoped ["storage-ro"])).extension.notes)
    , testCase "an alias stands for its URIs, a URI for itself" $ do
        assertEqual "alias" (Right ["https://www.googleapis.com/auth/devstorage.read_write"]) (Compute.scopeUris "storage-rw")
        assertEqual "uri" (Right ["https://www.googleapis.com/auth/cloud-platform"]) (Compute.scopeUris "https://www.googleapis.com/auth/cloud-platform")
        assertEqual "default is several" (Right 7) (length <$> Compute.scopeUris "default")
    , testCase "an unknown alias, an empty scope and a scope holding a separator are refused" $ do
        assertEqual "nothing wrong" [] (Compute.scopeProblems (Compute.DeclaredScopes ["storage-rw", "cloud-platform"]))
        assertEqual "undeclared" [] (Compute.scopeProblems Compute.DefaultScopes)
        assertEqual "each one named" 3 (length (Compute.scopeProblems (Compute.DeclaredScopes ["storage-rw", "storage-write", "", "a,b"])))
        assertEqual "no set to compare" Nothing (Compute.declaredScopeUris (Compute.DeclaredScopes ["storage-write"]))
    , testCase "the scopes are asked for in one describe" $
        assertEqual
            ""
            ["compute", "instances", "describe", "toy-vm", "--format=value(serviceAccounts[].scopes)", "--zone", "europe-west1-b", "--project", "p", "--quiet"]
            (processArgs (prepare Compute.computeCommand (Compute.InstancesDescribeScopes inst)))
    , testCase "live scopes are read whatever separates them" $ do
        let want = Set.fromList [rw, logging]
        assertEqual "semicolons" want (Compute.parseLiveScopes (rw <> ";" <> logging <> "\n"))
        assertEqual "commas" want (Compute.parseLiveScopes (logging <> "," <> rw))
        assertEqual "a list" want (Compute.parseLiveScopes ("['" <> rw <> "', '" <> logging <> "']"))
        assertEqual "no service account" Set.empty (Compute.parseLiveScopes "\n")
    , testCase "an instance holding the declared scopes is satisfied, in any order and spelling" $ do
        let declared = Compute.DeclaredScopes ["logging-write", rw]
        assertEqual "" Success (Compute.interpretInstanceScopes Compute.RefuseScopeChange declared ExitSuccess (rw <> ";" <> logging))
        assertEqual "none, none" Success (Compute.interpretInstanceScopes Compute.RefuseScopeChange (Compute.DeclaredScopes []) ExitSuccess "")
    , testCase "an instance holding other scopes is a failure naming both sets" $
        case Compute.interpretInstanceScopes Compute.RefuseScopeChange (Compute.DeclaredScopes ["storage-rw"]) ExitSuccess ro of
            Failure t -> do
                assertBool (Text.unpack t) (ro `Text.isInfixOf` t)
                assertBool (Text.unpack t) (rw `Text.isInfixOf` t)
                assertBool (Text.unpack t) ("stopped" `Text.isInfixOf` t)
            other -> assertBool (show other) False
    , testCase "more scopes than declared, or fewer, is not satisfied" $ do
        assertBool "more" (isFailure (Compute.interpretInstanceScopes Compute.RefuseScopeChange (Compute.DeclaredScopes ["storage-rw"]) ExitSuccess (rw <> ";" <> logging)))
        assertBool "fewer" (isFailure (Compute.interpretInstanceScopes Compute.RefuseScopeChange (Compute.DeclaredScopes ["storage-rw", "logging-write"]) ExitSuccess rw))
        assertBool "none held" (isFailure (Compute.interpretInstanceScopes Compute.RefuseScopeChange (Compute.DeclaredScopes ["storage-rw"]) ExitSuccess ""))
    , testCase "a failing describe is a failure, and nothing declared is never one" $ do
        assertBool "" (isFailure (Compute.interpretInstanceScopes Compute.RefuseScopeChange (Compute.DeclaredScopes ["storage-rw"]) (ExitFailure 1) ""))
        assertEqual "" Success (Compute.interpretInstanceScopes Compute.RefuseScopeChange Compute.DefaultScopes (ExitFailure 1) "")
        assertEqual "" Success (Compute.interpretInstanceScopes Compute.RefuseScopeChange Compute.DefaultScopes ExitSuccess ro)
    , testCase "an undeclarable scope fails the check and the up before any gcloud call" $ do
        let act = node (scoped ["storage-write"])
        verdict <- act.extension.check
        assertBool (show verdict) (isFailure verdict)
        r <- try act.extension.up
        case r of
            Left e -> assertBool (show e) ("storage-write" `isInfixOf` show (e :: IOError))
            Right () -> assertBool "up went through" False
    ]
  where
    rw = "https://www.googleapis.com/auth/devstorage.read_write"
    ro = "https://www.googleapis.com/auth/devstorage.read_only"
    logging = "https://www.googleapis.com/auth/logging.write"
    createArgs i = processArgs (prepare Compute.computeCommand (Compute.InstancesCreate i))
    node i = only (Compute.gceInstance silent ignoreTrack i)
    only o = case Map.elems (Dag.dagNodes (Dag.foldDag Dag.sameRepresentative (evalDeps o))) of
        [act] -> act
        acts -> error ("expected one node, got " <> show (length acts))
    scoped scopes = inst{Compute.instanceScopes = Compute.DeclaredScopes scopes}
    inst =
        Compute.Instance
            { Compute.instanceName = "toy-vm"
            , Compute.instanceProject = Core.Project "p"
            , Compute.instanceZone = Core.Zone "europe-west1-b"
            , Compute.instanceMachineType = Compute.Custom "e2-micro"
            , Compute.instanceBootDisk = Compute.BootDisk 10 Nothing (Just "ubuntu-2404-lts-amd64") (Just "ubuntu-os-cloud")
            , Compute.instanceNetwork = "default"
            , Compute.instanceSubnet = "default"
            , Compute.instanceServiceAccount = Nothing
            , Compute.instanceMetadata = Map.fromList [("enable-oslogin", "FALSE")]
            , Compute.instanceMetadataFiles = Map.fromList [("startup-script", "/tmp/w/startup-script.sh")]
            , Compute.instanceExternalAddress = Compute.ReservedExternal "toy-ip"
            , Compute.instanceInternalAddress = Compute.EphemeralInternal
            , Compute.instanceTags = ["toy-ssh"]
            , Compute.instancePower = Compute.PoweredOn
            , Compute.instanceScopes = Compute.DefaultScopes
            , Compute.instanceScopeChange = Compute.RefuseScopeChange
            , Compute.instanceMachineTypeChange = Compute.RefuseMachineTypeChange
            , Compute.instanceRunLimit = Compute.NoRunLimit
            , Compute.instanceOwner = Nothing
            , Compute.instanceGpu = Compute.NoGpu
            , Compute.instanceTermination = Compute.defaultTermination
            }

-------------------------------------------------------------------------------

{- | The machine type of an existing instance: compared by the check, and
either refused or (with the declaration's permission) reconciled by @up@.
Everything here is the pure half -- the parser, the comparison, the plan and
what is rendered; no gcloud, real or fake, is run.
-}
instanceMachineTypeTests :: [TestTree]
instanceMachineTypeTests =
    [ testCase "the machine type is asked for in one describe" $
        assertEqual
            ""
            ["compute", "instances", "describe", "toy-vm", "--format=value(machineType.basename())", "--zone", "europe-west1-b", "--project", "p", "--quiet"]
            (processArgs (prepare Compute.computeCommand (Compute.InstancesDescribeMachineType inst)))
    , testCase "set-machine-type names the declared type and never prompts" $
        assertEqual
            ""
            ["compute", "instances", "set-machine-type", "toy-vm", "--machine-type", "e2-micro", "--zone", "europe-west1-b", "--project", "p", "--quiet"]
            (processArgs (prepare Compute.computeCommand (Compute.InstancesSetMachineType inst)))
    , testCase "a live type is read as a bare name or as the URL GCP describes it with" $ do
        assertEqual "name" (Right "e2-medium") (Compute.parseLiveMachineType "e2-medium\n")
        assertEqual "url" (Right "e2-medium") (Compute.parseLiveMachineType "https://www.googleapis.com/compute/v1/projects/p/zones/europe-west1-b/machineTypes/e2-medium\n")
        assertEqual "custom" (Right "e2-custom-2-4096") (Compute.parseLiveMachineType "e2-custom-2-4096")
    , testCase "an output that is not one machine type name is not read as one" $ do
        assertBool "empty" (isLeft (Compute.parseLiveMachineType ""))
        assertBool "blank" (isLeft (Compute.parseLiveMachineType " \n"))
        assertBool "two words" (isLeft (Compute.parseLiveMachineType "e2-medium e2-small"))
        assertBool "an error message" (isLeft (Compute.parseLiveMachineType "ERROR: (gcloud.compute.instances.describe) not found"))
        assertBool "a trailing slash" (isLeft (Compute.parseLiveMachineType "zones/z/machineTypes/"))
        assertBool "other characters" (isLeft (Compute.parseLiveMachineType "E2_MEDIUM"))
    , testCase "an instance running the declared type is satisfied, under either declaration" $ do
        assertEqual "" Success (Compute.interpretInstanceMachineType refuse (Compute.Custom "e2-micro") ExitSuccess "e2-micro\n")
        assertEqual "" Success (Compute.interpretInstanceMachineType mayStop Compute.E2Medium ExitSuccess "e2-medium\n")
        assertEqual "declared as a path" Success (Compute.interpretInstanceMachineType refuse (Compute.Custom "zones/z/machineTypes/e2-micro") ExitSuccess "e2-micro\n")
    , testCase "an instance running another type is a failure naming both" $
        case Compute.interpretInstanceMachineType refuse Compute.E2Standard2 ExitSuccess "e2-medium\n" of
            Failure t -> do
                assertBool (Text.unpack t) ("runs machine type e2-medium" `Text.isInfixOf` t)
                assertBool (Text.unpack t) ("declared e2-standard-2" `Text.isInfixOf` t)
                assertBool (Text.unpack t) ("does not permit stopping it" `Text.isInfixOf` t)
            other -> assertBool (show other) False
    , testCase "a type that could not be read is a failure, never a pass" $ do
        assertBool "describe failed" (isFailure (Compute.interpretInstanceMachineType refuse Compute.E2Medium (ExitFailure 1) "e2-medium"))
        assertBool "empty" (isFailure (Compute.interpretInstanceMachineType mayStop Compute.E2Medium ExitSuccess ""))
    , testCase "without the permission, up refuses a differing type and plans no call" $ do
        let differs = Compute.MachineTypeDiffers "e2-medium" "e2-standard-2"
        case planTyped refuse on "RUNNING" differs of
            Left t -> do
                assertBool (Text.unpack t) ("e2-medium" `Text.isInfixOf` t)
                assertBool (Text.unpack t) ("e2-standard-2" `Text.isInfixOf` t)
            Right steps -> assertBool (show steps) False
        -- a stopped instance of another type is not started either: the
        -- declaration did not ask for that machine
        assertBool "stopped" (isLeft (planTyped refuse on "TERMINATED" differs))
        assertBool "declared stopped" (isLeft (planTyped refuse off "RUNNING" differs))
    , testCase "with the permission, up stops, sets the type and starts again" $ do
        let differs = Compute.MachineTypeDiffers "e2-medium" "e2-standard-2"
        assertEqual "running" (Right [Compute.StopStep, Compute.SetMachineTypeStep, Compute.StartStep]) (planTyped mayStop on "RUNNING" differs)
        assertEqual "already stopped" (Right [Compute.SetMachineTypeStep, Compute.StartStep]) (planTyped mayStop on "TERMINATED" differs)
        assertEqual "declared stopped, running" (Right [Compute.StopStep, Compute.SetMachineTypeStep]) (planTyped mayStop off "RUNNING" differs)
        assertEqual "declared stopped, stopped" (Right [Compute.SetMachineTypeStep]) (planTyped mayStop off "TERMINATED" differs)
    , testCase "with the permission, a suspended or unsettled instance is not resized" $ do
        let differs = Compute.MachineTypeDiffers "e2-medium" "e2-standard-2"
        assertBool "suspended" (isLeft (planTyped mayStop on "SUSPENDED" differs))
        assertBool "stopping" (isLeft (planTyped mayStop on "STOPPING" differs))
    , testCase "a type that could not be read stops nothing, even with the permission" $
        assertBool "" (isLeft (planTyped mayStop on "RUNNING" (Compute.MachineTypeUndetermined "no machine type could be read")))
    , testCase "the permission is a note naming the type; the node is the same node" $ do
        let permitted = node inst{Compute.instanceMachineTypeChange = Compute.MayStopToResize}
        assertEqual "ref" (node inst).extension.ref permitted.extension.ref
        assertEqual "help" (node inst).extension.help permitted.extension.help
        assertEqual "notes" ["machine type: e2-micro (may stop to resize)"] permitted.extension.notes
        assertEqual "without it, the notes it had" [] (node inst).extension.notes
    , testProperty "a machine type name is read back from a bare name, a path or a URL, whatever surrounds it" $
        forAll genTypeName $ \name ->
            forAll (elements ["", "zones/europe-west1-b/machineTypes/", "https://www.googleapis.com/compute/v1/projects/p/zones/europe-west1-b/machineTypes/"]) $ \prefix ->
                forAll genBlank $ \before ->
                    forAll genBlank $ \after ->
                        Compute.parseLiveMachineType (before <> prefix <> name <> after) === Right name
    , testProperty "whatever the output, what is read is a well-formed name the output ends with" $
        \junk ->
            let out = Text.pack junk
             in case Compute.parseLiveMachineType out of
                    Left _ -> property True
                    Right name ->
                        counterexample (show name) $
                            not (Text.null name)
                                .&&. Text.all (`elem` typeNameChars) name
                                .&&. name `Text.isSuffixOf` Text.strip out
    , testProperty "rendering a declared type and reading it back is the declared type" $
        forAll genMachineType $ \declared ->
            Compute.compareMachineType declared ExitSuccess (Compute.renderMachineType declared <> "\n") === Compute.MachineTypeAsDeclared
    , testProperty "the comparison is equality of names, and names both when they differ" $
        forAll genMachineType $ \declared ->
            forAll genTypeName $ \live ->
                let wanted = Compute.renderMachineType declared
                 in Compute.compareMachineType declared ExitSuccess live
                        === if live == wanted then Compute.MachineTypeAsDeclared else Compute.MachineTypeDiffers live wanted
    , testProperty "a failed describe decides nothing, whatever it printed" $
        forAll genMachineType $ \declared ->
            forAll genTypeName $ \out ->
                case Compute.compareMachineType declared (ExitFailure 1) out of
                    Compute.MachineTypeUndetermined _ -> True
                    _ -> False
    , testProperty "the check passes exactly when the types are equal, and its failure names both" $
        forAll genChange $ \change ->
            forAll genMachineType $ \declared ->
                forAll genTypeName $ \live ->
                    let wanted = Compute.renderMachineType declared
                     in case Compute.interpretInstanceMachineType change declared ExitSuccess live of
                            Success -> live === wanted
                            Failure t -> counterexample (Text.unpack t) (live /= wanted .&&. live `Text.isInfixOf` t .&&. wanted `Text.isInfixOf` t)
                            other -> counterexample (show other) False
    , testProperty "an instance of the declared type gets what up did before, with or without the permission" $
        forAll genChange $ \change ->
            forAll genPower $ \power ->
                forAll genStatus $ \status ->
                    mapLeft (const ()) (planTyped change power status Compute.MachineTypeAsDeclared)
                        === previousUp power (Compute.planInstanceUp power ExitSuccess status)
    , testProperty "an absent instance is created as before" $
        forAll genPower $ \power ->
            mapLeft (const ()) (Compute.instanceUpSteps power Compute.CreateInstance) === previousUp power Compute.CreateInstance
    , testProperty "without the permission the type is never set, and a declared-running machine is never stopped" $
        forAll genPower $ \power ->
            forAll genStatus $ \status ->
                forAll genVerdict $ \verdict ->
                    case planTyped refuse power status verdict of
                        Left _ -> property True
                        Right steps ->
                            counterexample (show steps) $
                                verdict === Compute.MachineTypeAsDeclared
                                    .&&. Compute.SetMachineTypeStep `notElem` steps
                                    .&&. (Compute.StopStep `notElem` steps || power == off)
    , testProperty "without the permission a differing or unread type is always a refusal" $
        forAll genPower $ \power ->
            forAll genStatus $ \status ->
                forAll genVerdict $ \verdict ->
                    verdict /= Compute.MachineTypeAsDeclared ==> isLeft (planTyped refuse power status verdict)
    , testProperty "a stop is only ever planned by a stopped declaration or by the permission meeting a differing type" $
        forAll genChange $ \change ->
            forAll genPower $ \power ->
                forAll genStatus $ \status ->
                    forAll genVerdict $ \verdict ->
                        case planTyped change power status verdict of
                            Right steps
                                | Compute.StopStep `elem` steps ->
                                    counterexample (show steps) (power == off || (change == mayStop && differing verdict))
                            _ -> property True
    , testProperty "an unread type plans nothing under either declaration" $
        forAll genChange $ \change ->
            forAll genPower $ \power ->
                forAll genStatus $ \status ->
                    isLeft (planTyped change power status (Compute.MachineTypeUndetermined "unread"))
    , testProperty "a permitted resize sets the type once, on a stopped machine, and ends in the declared power state" $
        forAll genPower $ \power ->
            forAll (elements ["RUNNING", "TERMINATED"]) $ \status ->
                forAll genDiffers $ \verdict ->
                    case planTyped mayStop power status verdict of
                        Left t -> counterexample (Text.unpack t) False
                        Right steps ->
                            counterexample (show steps) $
                                length (filter (== Compute.SetMachineTypeStep) steps) === 1
                                    .&&. simulate (status == "RUNNING") steps === Just (power == on)
    , testProperty "a permitted resize of an instance neither running nor stopped is a refusal naming both types" $
        forAll genPower $ \power ->
            forAll genStatus $ \status ->
                forAll genDiffers $ \verdict ->
                    status `notElem` ["RUNNING", "TERMINATED"] ==>
                        case (verdict, planTyped mayStop power status verdict) of
                            (Compute.MachineTypeDiffers live wanted, Left t) -> counterexample (Text.unpack t) (live `Text.isInfixOf` t .&&. wanted `Text.isInfixOf` t)
                            (_, other) -> counterexample (show other) False
    , testProperty "the permission changes no command, ref or help, and only it adds a note" $
        forAll genInstance $ \i ->
            let permitted = i{Compute.instanceMachineTypeChange = Compute.MayStopToResize}
                refused = i{Compute.instanceMachineTypeChange = Compute.RefuseMachineTypeChange}
                args c = processArgs (prepare Compute.computeCommand c)
             in conjoin
                    [ args (Compute.InstancesCreate permitted) === args (Compute.InstancesCreate refused)
                    , args (Compute.InstancesStop permitted) === args (Compute.InstancesStop refused)
                    , args (Compute.InstancesStart permitted) === args (Compute.InstancesStart refused)
                    , args (Compute.InstancesDescribeStatus permitted) === args (Compute.InstancesDescribeStatus refused)
                    , (node permitted).extension.ref === (node refused).extension.ref
                    , (node permitted).extension.help === (node refused).extension.help
                    , (node refused).extension.notes === []
                    , (node permitted).extension.notes === ["machine type: " <> Compute.renderMachineType i.instanceMachineType <> " (may stop to resize)"]
                    ]
    , testProperty "set-machine-type carries the declared type, the instance's coordinates and --quiet" $
        forAll genInstance $ \i ->
            processArgs (prepare Compute.computeCommand (Compute.InstancesSetMachineType i))
                === [ "compute", "instances", "set-machine-type", Text.unpack i.instanceName
                    , "--machine-type", Text.unpack (Compute.renderMachineType i.instanceMachineType)
                    , "--zone", "europe-west1-b"
                    , "--project", "p"
                    , "--quiet"
                    ]
    ]
  where
    on = Compute.PoweredOn
    off = Compute.PoweredOff
    refuse = Compute.RefuseMachineTypeChange
    mayStop = Compute.MayStopToResize
    -- the plan of an instance with no run limit: what it was before there
    -- was one to declare
    planTyped change power status verdict = Compute.planExistingInstance change power status verdict Compute.RunUnlimited
    isLeft :: Either a b -> Bool
    isLeft = either (const True) (const False)
    mapLeft :: (a -> c) -> Either a b -> Either c b
    mapLeft f = either (Left . f) Right
    differing v = case v of
        Compute.MachineTypeDiffers _ _ -> True
        _ -> False
    typeNameChars = ['a' .. 'z'] <> ['0' .. '9'] <> "-" :: String
    genTypeName :: Gen Text.Text
    genTypeName = oneof [elements ["e2-medium", "e2-standard-2", "n2-standard-4", "e2-custom-2-4096"], Text.pack <$> listOf1 (elements typeNameChars)]
    genBlank :: Gen Text.Text
    genBlank = Text.pack <$> listOf (elements " \t\n")
    genMachineType :: Gen Compute.MachineType
    genMachineType = oneof [elements [Compute.E2Medium, Compute.E2Standard2, Compute.N2Standard4], Compute.Custom <$> genTypeName]
    genChange = elements [refuse, mayStop]
    genPower = elements [on, off]
    genStatus :: Gen Text.Text
    genStatus =
        oneof
            [ elements ["RUNNING", "TERMINATED", "SUSPENDED", "PROVISIONING", "STAGING", "STOPPING", "SUSPENDING", "REPAIRING", ""]
            , Text.pack <$> arbitrary
            ]
    genDiffers :: Gen Compute.MachineTypeVerdict
    genDiffers = do
        live <- genTypeName
        wanted <- genTypeName
        pure (Compute.MachineTypeDiffers live (if wanted == live then wanted <> "-x" else wanted))
    genVerdict :: Gen Compute.MachineTypeVerdict
    genVerdict = oneof [pure Compute.MachineTypeAsDeclared, genDiffers, pure (Compute.MachineTypeUndetermined "unread")]
    genInstance :: Gen Compute.Instance
    genInstance = do
        name <- genTypeName
        machine <- genMachineType
        power <- genPower
        change <- genChange
        pure inst{Compute.instanceName = name, Compute.instanceMachineType = machine, Compute.instancePower = power, Compute.instanceMachineTypeChange = change}
    -- what 'up' ran for each plan before the machine type was compared,
    -- restated here from the old @bringUp@ rather than taken from the module
    previousUp :: Compute.InstancePower -> Compute.InstanceUpPlan -> Either () [Compute.InstanceStep]
    previousUp power plan = case plan of
        Compute.CreateInstance -> Right (Compute.CreateStep : [Compute.StopStep | power == off])
        Compute.StartInstance -> Right [Compute.StartStep]
        Compute.ResumeInstance -> Right [Compute.ResumeStep]
        Compute.StopInstance -> Right [Compute.StopStep]
        Compute.AlreadyThere -> Right []
        Compute.CannotActYet _ -> Left ()
    -- a machine that is running or not: a step that GCP would refuse (the
    -- type set on a running machine, a stop of a stopped one) is 'Nothing'
    simulate :: Bool -> [Compute.InstanceStep] -> Maybe Bool
    simulate running [] = Just running
    simulate running (step : rest) = case (step, running) of
        (Compute.StopStep, True) -> simulate False rest
        (Compute.StartStep, False) -> simulate True rest
        (Compute.SetMachineTypeStep, False) -> simulate False rest
        _ -> Nothing
    node i = only (Compute.gceInstance silent ignoreTrack i)
    only o = case Map.elems (Dag.dagNodes (Dag.foldDag Dag.sameRepresentative (evalDeps o))) of
        [act] -> act
        acts -> error ("expected one node, got " <> show (length acts))
    inst =
        Compute.Instance
            { Compute.instanceName = "toy-vm"
            , Compute.instanceProject = Core.Project "p"
            , Compute.instanceZone = Core.Zone "europe-west1-b"
            , Compute.instanceMachineType = Compute.Custom "e2-micro"
            , Compute.instanceBootDisk = Compute.BootDisk 10 Nothing (Just "ubuntu-2404-lts-amd64") (Just "ubuntu-os-cloud")
            , Compute.instanceNetwork = "default"
            , Compute.instanceSubnet = "default"
            , Compute.instanceServiceAccount = Nothing
            , Compute.instanceMetadata = Map.fromList [("enable-oslogin", "FALSE")]
            , Compute.instanceMetadataFiles = Map.fromList [("startup-script", "/tmp/w/startup-script.sh")]
            , Compute.instanceExternalAddress = Compute.ReservedExternal "toy-ip"
            , Compute.instanceInternalAddress = Compute.EphemeralInternal
            , Compute.instanceTags = ["toy-ssh"]
            , Compute.instancePower = Compute.PoweredOn
            , Compute.instanceScopes = Compute.DefaultScopes
            , Compute.instanceScopeChange = Compute.RefuseScopeChange
            , Compute.instanceMachineTypeChange = Compute.RefuseMachineTypeChange
            , Compute.instanceRunLimit = Compute.NoRunLimit
            , Compute.instanceOwner = Nothing
            , Compute.instanceGpu = Compute.NoGpu
            , Compute.instanceTermination = Compute.defaultTermination
            }

-------------------------------------------------------------------------------

{- | Changing the scopes of an existing instance: refused, as always, unless
the declaration permits stopping it ('Compute.MayStopToChangeScopes').
Everything here is the pure half -- the comparison, the plan and what is
rendered; no gcloud, real or fake, is run.
-}
instanceScopeChangeTests :: [TestTree]
instanceScopeChangeTests =
    [ testCase "without the permission, a scope difference fails with the words it always had" $
        assertEqual
            ""
            ( Failure
                ( "instance holds scopes " <> ro <> ", declared " <> rw
                    <> "; scopes only change on a stopped instance and this node does not stop one:"
                    <> " stop it and run gcloud compute instances set-service-account, or re-create it"
                )
            )
            (Compute.interpretInstanceScopes refuse (Compute.DeclaredScopes ["storage-rw"]) ExitSuccess ro)
    , testCase "with the permission, the failure names both sets and says so" $
        case Compute.interpretInstanceScopes mayStop (Compute.DeclaredScopes ["storage-rw"]) ExitSuccess ro of
            Failure t -> do
                assertBool (Text.unpack t) (ro `Text.isInfixOf` t)
                assertBool (Text.unpack t) (rw `Text.isInfixOf` t)
                assertBool (Text.unpack t) ("permits stopping it" `Text.isInfixOf` t)
            other -> assertBool (show other) False
    , testCase "the comparison: nothing declared, the same set, another set, unread" $ do
        assertEqual "default" Compute.ScopesAsDeclared (Compute.compareScopes Compute.DefaultScopes (ExitFailure 1) "")
        assertEqual "same" Compute.ScopesAsDeclared (Compute.compareScopes (Compute.DeclaredScopes ["storage-rw"]) ExitSuccess rw)
        assertEqual "other" (Compute.ScopesDiffer (Set.singleton ro) (Set.singleton rw)) (Compute.compareScopes (Compute.DeclaredScopes ["storage-rw"]) ExitSuccess ro)
        assertBool "describe failed" (undetermined (Compute.compareScopes (Compute.DeclaredScopes ["storage-rw"]) (ExitFailure 1) rw))
        assertBool "undeclarable" (undetermined (Compute.compareScopes (Compute.DeclaredScopes ["storage-write"]) ExitSuccess rw))
    , testCase "set-service-account names the declared scopes, the declared account if any, and never prompts" $ do
        assertEqual
            "default account"
            ["compute", "instances", "set-service-account", "toy-vm", "--scopes", "storage-rw,logging-write", "--zone", "europe-west1-b", "--project", "p", "--quiet"]
            (args (Compute.InstancesSetScopes (scoped ["storage-rw", "logging-write"])))
        assertEqual
            "declared account"
            ["compute", "instances", "set-service-account", "toy-vm", "--service-account", "vm@p.iam.gserviceaccount.com", "--scopes", "storage-rw", "--zone", "europe-west1-b", "--project", "p", "--quiet"]
            (args (Compute.InstancesSetScopes (scoped ["storage-rw"]){Compute.instanceServiceAccount = Just "vm@p.iam.gserviceaccount.com"}))
        assertEqual
            "no scope"
            ["compute", "instances", "set-service-account", "toy-vm", "--no-scopes", "--zone", "europe-west1-b", "--project", "p", "--quiet"]
            (args (Compute.InstancesSetScopes (scoped [])))
    , testCase "with the permission, up stops, sets the scopes and starts again" $ do
        assertEqual "running" (Right [Compute.StopStep, Compute.SetScopesStep, Compute.StartStep]) (plan mayStop differs on "RUNNING" asDeclared)
        assertEqual "already stopped" (Right [Compute.SetScopesStep, Compute.StartStep]) (plan mayStop differs on "TERMINATED" asDeclared)
        assertEqual "declared stopped, running" (Right [Compute.StopStep, Compute.SetScopesStep]) (plan mayStop differs off "RUNNING" asDeclared)
        assertEqual "declared stopped, stopped" (Right [Compute.SetScopesStep]) (plan mayStop differs off "TERMINATED" asDeclared)
    , testCase "with both permissions, one stop serves the type and the scopes" $
        assertEqual
            ""
            (Right [Compute.StopStep, Compute.SetScopesStep, Compute.SetMachineTypeStep, Compute.StartStep])
            (Compute.planExistingInstanceScoped mayStop differs Compute.MayStopToResize on "RUNNING" typeDiffers Compute.RunUnlimited)
    , testCase "a refused machine type is still refused, whatever the scopes permit" $
        assertBool "" (isLeft (Compute.planExistingInstanceScoped mayStop differs Compute.RefuseMachineTypeChange on "RUNNING" typeDiffers Compute.RunUnlimited))
    , testCase "unread scopes, an unsettled instance, or no permission: no call" $ do
        assertBool "unread" (isLeft (plan mayStop (Compute.ScopesUndetermined "unread") on "RUNNING" asDeclared))
        assertBool "suspended" (isLeft (plan mayStop differs on "SUSPENDED" asDeclared))
        assertBool "stopping" (isLeft (plan mayStop differs on "STOPPING" asDeclared))
        assertBool "refused" (isLeft (plan refuse differs on "TERMINATED" asDeclared))
    , testCase "the permission is a note; the node is the same node" $ do
        let permitted = node (scoped ["storage-rw"]){Compute.instanceScopeChange = mayStop}
        assertEqual "ref" (node inst).extension.ref permitted.extension.ref
        assertEqual "help" (node inst).extension.help permitted.extension.help
        assertEqual "notes" ["scopes: storage-rw", "scopes: may stop to change them"] permitted.extension.notes
        assertEqual "without it, the notes it had" ["scopes: storage-rw"] (node (scoped ["storage-rw"])).extension.notes
    , testProperty "scopes as declared plan exactly what up planned before, with or without the permission" $
        forAll genScopeChange $ \sc ->
            forAll genTypeChange $ \tc ->
                forAll genPower $ \power ->
                    forAll genStatus $ \status ->
                        forAll genTypeVerdict $ \tv ->
                            Compute.planExistingInstanceScoped sc Compute.ScopesAsDeclared tc power status tv Compute.RunUnlimited
                                === Compute.planExistingInstance tc power status tv Compute.RunUnlimited
    , testProperty "without the permission the scopes are never set, and a differing or unread set is a refusal" $
        forAll genScopeVerdict $ \sv ->
            forAll genTypeChange $ \tc ->
                forAll genPower $ \power ->
                    forAll genStatus $ \status ->
                        forAll genTypeVerdict $ \tv ->
                            case Compute.planExistingInstanceScoped refuse sv tc power status tv Compute.RunUnlimited of
                                Left _ -> property True
                                Right steps -> counterexample (show steps) (sv === Compute.ScopesAsDeclared .&&. Compute.SetScopesStep `notElem` steps)
    , testProperty "a stop is only planned by a stopped declaration, a permitted resize or the permission meeting differing scopes" $
        forAll genScopeChange $ \sc ->
            forAll genScopeVerdict $ \sv ->
                forAll genTypeChange $ \tc ->
                    forAll genPower $ \power ->
                        forAll genStatus $ \status ->
                            forAll genTypeVerdict $ \tv ->
                                case Compute.planExistingInstanceScoped sc sv tc power status tv Compute.RunUnlimited of
                                    Right steps
                                        | Compute.StopStep `elem` steps ->
                                            counterexample
                                                (show steps)
                                                (power == off || (tc == Compute.MayStopToResize && typeDiffering tv) || (sc == mayStop && scopesDiffering sv))
                                    _ -> property True
    , testProperty "a permitted scope change sets them once, on a stopped machine, and ends in the declared power state" $
        forAll genTypeChange $ \tc ->
            forAll genPower $ \power ->
                forAll (elements ["RUNNING", "TERMINATED"]) $ \status ->
                    forAll (elements [asDeclared, typeDiffers]) $ \tv ->
                        case Compute.planExistingInstanceScoped mayStop differs tc power status tv Compute.RunUnlimited of
                            Left t -> counterexample (Text.unpack t) (tc == refuseType && tv /= asDeclared)
                            Right steps ->
                                counterexample (show steps) $
                                    length (filter (== Compute.SetScopesStep) steps) === 1
                                        .&&. simulate (status == "RUNNING") steps === Just (power == on)
    , testProperty "the refusal renders nothing: no command, ref, help or note changes, and the permission only adds a note" $
        forAll genInstance $ \i ->
            let permitted = i{Compute.instanceScopeChange = mayStop}
                refused = i{Compute.instanceScopeChange = refuse}
             in conjoin
                    [ args (Compute.InstancesCreate permitted) === args (Compute.InstancesCreate refused)
                    , args (Compute.InstancesStop permitted) === args (Compute.InstancesStop refused)
                    , args (Compute.InstancesStart permitted) === args (Compute.InstancesStart refused)
                    , args (Compute.InstancesDescribeScopes permitted) === args (Compute.InstancesDescribeScopes refused)
                    , (node permitted).extension.ref === (node refused).extension.ref
                    , (node permitted).extension.help === (node refused).extension.help
                    , (node refused).extension.notes === scopeNotes i <> resizeNotes i
                    , (node permitted).extension.notes === scopeNotes i <> ["scopes: may stop to change them"] <> resizeNotes i
                    ]
    ]
  where
    on = Compute.PoweredOn
    off = Compute.PoweredOff
    refuse = Compute.RefuseScopeChange
    mayStop = Compute.MayStopToChangeScopes
    refuseType = Compute.RefuseMachineTypeChange
    rw = "https://www.googleapis.com/auth/devstorage.read_write"
    ro = "https://www.googleapis.com/auth/devstorage.read_only"
    differs = Compute.ScopesDiffer (Set.singleton ro) (Set.singleton rw)
    asDeclared = Compute.MachineTypeAsDeclared
    typeDiffers = Compute.MachineTypeDiffers "e2-medium" "e2-standard-2"
    plan sc sv power status tv = Compute.planExistingInstanceScoped sc sv refuseType power status tv Compute.RunUnlimited
    args c = processArgs (prepare Compute.computeCommand c)
    isLeft :: Either a b -> Bool
    isLeft = either (const True) (const False)
    undetermined v = case v of
        Compute.ScopesUndetermined _ -> True
        _ -> False
    typeDiffering v = case v of
        Compute.MachineTypeDiffers _ _ -> True
        _ -> False
    scopesDiffering v = case v of
        Compute.ScopesDiffer _ _ -> True
        _ -> False
    resizeNotes :: Compute.Instance -> [Text.Text]
    resizeNotes i = ["machine type: e2-micro (may stop to resize)" | i.instanceMachineTypeChange == Compute.MayStopToResize]
    scopeNotes :: Compute.Instance -> [Text.Text]
    scopeNotes i = case i.instanceScopes of
        Compute.DefaultScopes -> []
        Compute.DeclaredScopes [] -> ["scopes: none"]
        Compute.DeclaredScopes ss -> ["scopes: " <> Text.intercalate "," ss]
    genScopeChange = elements [refuse, mayStop]
    genTypeChange = elements [refuseType, Compute.MayStopToResize]
    genPower = elements [on, off]
    genStatus :: Gen Text.Text
    genStatus =
        oneof
            [ elements ["RUNNING", "TERMINATED", "SUSPENDED", "PROVISIONING", "STAGING", "STOPPING", "SUSPENDING", "REPAIRING", ""]
            , Text.pack <$> arbitrary
            ]
    genTypeVerdict = elements [asDeclared, typeDiffers, Compute.MachineTypeUndetermined "unread"]
    genScopeVerdict = elements [Compute.ScopesAsDeclared, differs, Compute.ScopesUndetermined "unread"]
    genInstance :: Gen Compute.Instance
    genInstance = do
        scopes <- elements [Compute.DefaultScopes, Compute.DeclaredScopes [], Compute.DeclaredScopes ["storage-rw"], Compute.DeclaredScopes ["cloud-platform", "logging-write"]]
        power <- genPower
        account <- elements [Nothing, Just "vm@p.iam.gserviceaccount.com"]
        tc <- genTypeChange
        pure inst{Compute.instanceScopes = scopes, Compute.instancePower = power, Compute.instanceServiceAccount = account, Compute.instanceMachineTypeChange = tc}
    -- a machine that is running or not: a step that GCP would refuse (the
    -- scopes or the type set on a running machine, a stop of a stopped one)
    -- is 'Nothing'
    simulate :: Bool -> [Compute.InstanceStep] -> Maybe Bool
    simulate running [] = Just running
    simulate running (step : rest) = case (step, running) of
        (Compute.StopStep, True) -> simulate False rest
        (Compute.StartStep, False) -> simulate True rest
        (Compute.SetScopesStep, False) -> simulate False rest
        (Compute.SetMachineTypeStep, False) -> simulate False rest
        _ -> Nothing
    node i = only (Compute.gceInstance silent ignoreTrack i)
    only o = case Map.elems (Dag.dagNodes (Dag.foldDag Dag.sameRepresentative (evalDeps o))) of
        [act] -> act
        acts -> error ("expected one node, got " <> show (length acts))
    scoped scopes = inst{Compute.instanceScopes = Compute.DeclaredScopes scopes}
    inst =
        Compute.Instance
            { Compute.instanceName = "toy-vm"
            , Compute.instanceProject = Core.Project "p"
            , Compute.instanceZone = Core.Zone "europe-west1-b"
            , Compute.instanceMachineType = Compute.Custom "e2-micro"
            , Compute.instanceBootDisk = Compute.BootDisk 10 Nothing (Just "ubuntu-2404-lts-amd64") (Just "ubuntu-os-cloud")
            , Compute.instanceNetwork = "default"
            , Compute.instanceSubnet = "default"
            , Compute.instanceServiceAccount = Nothing
            , Compute.instanceMetadata = Map.fromList [("enable-oslogin", "FALSE")]
            , Compute.instanceMetadataFiles = Map.fromList [("startup-script", "/tmp/w/startup-script.sh")]
            , Compute.instanceExternalAddress = Compute.ReservedExternal "toy-ip"
            , Compute.instanceInternalAddress = Compute.EphemeralInternal
            , Compute.instanceTags = ["toy-ssh"]
            , Compute.instancePower = Compute.PoweredOn
            , Compute.instanceScopes = Compute.DefaultScopes
            , Compute.instanceScopeChange = Compute.RefuseScopeChange
            , Compute.instanceMachineTypeChange = Compute.RefuseMachineTypeChange
            , Compute.instanceRunLimit = Compute.NoRunLimit
            , Compute.instanceOwner = Nothing
            , Compute.instanceGpu = Compute.NoGpu
            , Compute.instanceTermination = Compute.defaultTermination
            }

-------------------------------------------------------------------------------

{- | An instance with a run limit: what is rendered, what is read back, the
verdict at a given time, and what the check and @up@ make of it. Everything
here is the pure half, with the time an argument; no gcloud, real or fake,
is run and no clock is read.
-}
instanceRunLimitTests :: [TestTree]
instanceRunLimitTests =
    [ testCase "no limit renders nothing: no flag, no note" $ do
        assertEqual "flags" [] (Compute.runLimitArgs Compute.NoRunLimit)
        assertEqual "notes" [] (node inst).extension.notes
        assertEqual "nothing wrong" [] (Compute.runLimitProblems Compute.NoRunLimit)
    , testCase "a duration is passed in seconds with the STOP action, after everything else" $
        assertEqual
            ""
            (init (createArgs inst) <> ["--max-run-duration", "3600s", "--instance-termination-action", "STOP", "--quiet"])
            (createArgs (limited (Compute.MaxRunDuration 3600)))
    , testCase "a date is passed as an RFC 3339 UTC timestamp with the STOP action" $
        assertEqual
            ""
            (init (createArgs inst) <> ["--termination-time", "2026-10-12T08:30:00Z", "--instance-termination-action", "STOP", "--quiet"])
            (createArgs (limited (Compute.RunUntil (at 1791793800))))
    , testCase "a limit is the same node, described differently" $ do
        let hourly = node (limited (Compute.MaxRunDuration 3600))
        assertEqual "ref" (node inst).extension.ref hourly.extension.ref
        assertEqual "help" (node inst).extension.help hourly.extension.help
        assertEqual "notes" ["run limit: 3600s after each start, then stopped by GCP"] hourly.extension.notes
        assertEqual "date" ["run limit: until 2026-10-12T08:30:00Z, then stopped by GCP"] (node (limited (Compute.RunUntil (at 1791793800)))).extension.notes
        assertBool "another limit is another description" (hourly.extension.notes /= (node (limited (Compute.MaxRunDuration 7200))).extension.notes)
    , testCase "the limit is asked for in one describe, as JSON" $
        assertEqual
            ""
            [ "compute", "instances", "describe", "toy-vm"
            , "--format=json(lastStartTimestamp,scheduling.maxRunDuration.seconds,scheduling.terminationTime,scheduling.instanceTerminationAction)"
            , "--zone", "europe-west1-b", "--project", "p", "--quiet"
            ]
            (processArgs (prepare Compute.computeCommand (Compute.InstancesDescribeRunLimit inst)))
    , testCase "set-scheduling carries the declared limit, clears the other kind and never prompts" $ do
        assertEqual
            "duration"
            ["compute", "instances", "set-scheduling", "toy-vm", "--max-run-duration", "3600s", "--instance-termination-action", "STOP", "--clear-termination-time", "--zone", "europe-west1-b", "--project", "p", "--quiet"]
            (processArgs (prepare Compute.computeCommand (Compute.InstancesSetScheduling (limited (Compute.MaxRunDuration 3600)))))
        assertEqual
            "date"
            ["compute", "instances", "set-scheduling", "toy-vm", "--termination-time", "2026-10-12T08:30:00Z", "--instance-termination-action", "STOP", "--clear-max-run-duration", "--zone", "europe-west1-b", "--project", "p", "--quiet"]
            (processArgs (prepare Compute.computeCommand (Compute.InstancesSetScheduling (limited (Compute.RunUntil (at 1791793800))))))
    , testCase "a duration outside what GCP accepts is refused, by the check and by up, before any gcloud call" $ do
        assertEqual "30s" [] (Compute.runLimitProblems (Compute.MaxRunDuration 30))
        assertEqual "120 days" [] (Compute.runLimitProblems (Compute.MaxRunDuration (120 * 86400)))
        assertEqual "too short" 1 (length (Compute.runLimitProblems (Compute.MaxRunDuration 29)))
        assertEqual "too long" 1 (length (Compute.runLimitProblems (Compute.MaxRunDuration (120 * 86400 + 1))))
        let act = node (limited (Compute.MaxRunDuration 5))
        verdict <- act.extension.check
        assertBool (show verdict) (isFailure verdict)
        r <- try act.extension.up
        case r of
            Left e -> assertBool (show e) ("run limit cannot be declared" `isInfixOf` show (e :: IOError))
            Right () -> assertBool "up went through" False
    , testCase "a describe is read with the seconds as a string or a number, and dates with an offset or Z" $ do
        assertEqual
            "as the API writes it"
            (Right (Compute.LiveRunLimit (Just 3600) Nothing (Just "STOP") (Just (at 1791720000))))
            (Compute.parseLiveRunLimit "{\"lastStartTimestamp\": \"2026-10-11T05:00:00.000-07:00\", \"scheduling\": {\"instanceTerminationAction\": \"STOP\", \"maxRunDuration\": {\"seconds\": \"3600\"}}}\n")
        assertEqual
            "a number, a date"
            (Right (Compute.LiveRunLimit (Just 60) (Just (at 1791793800)) (Just "DELETE") Nothing))
            (Compute.parseLiveRunLimit "{\"scheduling\": {\"instanceTerminationAction\": \"DELETE\", \"maxRunDuration\": {\"seconds\": 60}, \"terminationTime\": \"2026-10-12T08:30:00Z\"}}")
        assertEqual "an instance with no limit" (Right (Compute.LiveRunLimit Nothing Nothing Nothing Nothing)) (Compute.parseLiveRunLimit "{}")
        assertEqual "nulls are absences" (Right (Compute.LiveRunLimit Nothing Nothing Nothing Nothing)) (Compute.parseLiveRunLimit "{\"lastStartTimestamp\": null, \"scheduling\": {\"maxRunDuration\": null}}")
    , testCase "an output that is not that describe, or holds a field that cannot be read, is not read" $ do
        assertBool "empty" (isLeft (Compute.parseLiveRunLimit ""))
        assertBool "an error message" (isLeft (Compute.parseLiveRunLimit "ERROR: (gcloud.compute.instances.describe) not found"))
        assertBool "a list" (isLeft (Compute.parseLiveRunLimit "[]"))
        assertBool "a duration in words" (isLeft (Compute.parseLiveRunLimit "{\"scheduling\": {\"maxRunDuration\": {\"seconds\": \"1h\"}}}"))
        assertBool "a duration that is not an object" (isLeft (Compute.parseLiveRunLimit "{\"scheduling\": {\"maxRunDuration\": \"3600s\"}}"))
        assertBool "a date in words" (isLeft (Compute.parseLiveRunLimit "{\"scheduling\": {\"terminationTime\": \"tomorrow\"}}"))
        assertBool "a start in words" (isLeft (Compute.parseLiveRunLimit "{\"lastStartTimestamp\": \"yesterday\"}"))
    , testCase "a duration's deadline is the instance's last start plus the duration" $ do
        let hour = Compute.MaxRunDuration 3600
            held = liveJson False hour (Just (at 1000000))
        assertEqual "before" (Compute.RunWithin (at 1003600)) (Compute.judgeRunLimit hour (at 1003599) ExitSuccess held)
        assertEqual "at it" (Compute.RunEnding (at 1003600)) (Compute.judgeRunLimit hour (at 1003600) ExitSuccess held)
        assertEqual "the grace over" (Compute.RunExpired (at 1003600)) (Compute.judgeRunLimit hour (at 1003900) ExitSuccess held)
        assertEqual
            "no start to count from"
            (Compute.RunLimitUndetermined "the instance holds the declared run limit and says nothing of its last start")
            (Compute.judgeRunLimit hour (at 1003900) ExitSuccess (liveJson False hour Nothing))
    , testCase "a date's deadline is the declared date, whatever the instance holds once it has passed" $ do
        let date = Compute.RunUntil (at 2000000)
        assertEqual "before, held" (Compute.RunWithin (at 2000000)) (Compute.judgeRunLimit date (at 1999999) ExitSuccess (liveJson True date Nothing))
        assertEqual "passed, held" (Compute.RunExpired (at 2000000)) (Compute.judgeRunLimit date (at 2000300) ExitSuccess (liveJson True date Nothing))
        assertEqual "passed, not held" (Compute.RunExpired (at 2000000)) (Compute.judgeRunLimit date (at 2000300) ExitSuccess "{}")
        assertEqual "just passed" (Compute.RunEnding (at 2000000)) (Compute.judgeRunLimit date (at 2000001) ExitSuccess "{}")
    , testCase "an instance holding another limit, none, or another action is named with the declared one" $ do
        let hour = Compute.MaxRunDuration 3600
            wanted = "3600s after each start, then stopped by GCP"
        assertEqual "none" (Compute.RunLimitDiffers "none" wanted) (Compute.judgeRunLimit hour (at 5) ExitSuccess "{\"lastStartTimestamp\": \"2026-10-11T05:00:00Z\"}")
        assertEqual
            "another duration"
            (Compute.RunLimitDiffers "7200s after each start, then STOP" wanted)
            (Compute.judgeRunLimit hour (at 5) ExitSuccess (liveJson False (Compute.MaxRunDuration 7200) (Just (at 1))))
        assertEqual
            "a date instead"
            (Compute.RunLimitDiffers "until 1970-01-24T03:33:20Z, then STOP" wanted)
            (Compute.judgeRunLimit hour (at 5) ExitSuccess (liveJson False (Compute.RunUntil (at 2000000)) (Just (at 1))))
        assertEqual
            "DELETE is not the declared action"
            (Compute.RunLimitDiffers "3600s after each start, then DELETE" wanted)
            (Compute.judgeRunLimit hour (at 5) ExitSuccess "{\"lastStartTimestamp\": \"2026-10-11T05:00:00Z\", \"scheduling\": {\"instanceTerminationAction\": \"DELETE\", \"maxRunDuration\": {\"seconds\": \"3600\"}}}")
        assertEqual
            "another date, not yet passed"
            (Compute.RunLimitDiffers "until 1970-01-24T03:33:20Z, then STOP" "until 1970-02-04T17:20:00Z, then stopped by GCP")
            (Compute.judgeRunLimit (Compute.RunUntil (at 3000000)) (at 5) ExitSuccess (liveJson True (Compute.RunUntil (at 2000000)) Nothing))
    , testCase "after the deadline a stopped instance is the declared state, and a running one is not" $ do
        let expired = Compute.RunExpired (at 1791793800)
        assertEqual "stopped" Success (Compute.interpretInstanceRun on expired ExitSuccess "TERMINATED")
        assertEqual "what it was without a limit" (Failure "instance is TERMINATED") (Compute.interpretInstanceRun on Compute.RunUnlimited ExitSuccess "TERMINATED")
        assertEqual "running" (Failure "instance is RUNNING past its run limit (deadline 2026-10-12T08:30:00Z)") (Compute.interpretInstanceRun on expired ExitSuccess "RUNNING")
        assertEqual "running, GCP about to stop it" Unknown (Compute.interpretInstanceRun on (Compute.RunEnding (at 1791793800)) ExitSuccess "RUNNING")
        assertEqual "stopping" Unknown (Compute.interpretInstanceRun on expired ExitSuccess "STOPPING")
        assertBool "suspended" (isFailure (Compute.interpretInstanceRun on expired ExitSuccess "SUSPENDED"))
    , testCase "after the deadline up starts nothing, and says why of anything but a stopped instance" $ do
        let expired = Compute.RunExpired (at 1791793800)
        assertEqual "stopped: nothing to do" (Right []) (plan refuse on "TERMINATED" asDeclared expired)
        assertEqual "what it did without a limit" (Right [Compute.StartStep]) (plan refuse on "TERMINATED" asDeclared Compute.RunUnlimited)
        case plan refuse on "RUNNING" asDeclared expired of
            Left t -> do
                assertBool (Text.unpack t) ("2026-10-12T08:30:00Z" `Text.isInfixOf` t)
                assertBool (Text.unpack t) ("does not stop" `Text.isInfixOf` t)
            Right steps -> assertBool (show steps) False
        assertBool "suspended is not resumed" (isLeft (plan refuse on "SUSPENDED" asDeclared expired))
        assertBool "at the deadline, wait" (isLeft (plan refuse on "RUNNING" asDeclared (Compute.RunEnding (at 1791793800))))
    , testCase "a permitted resize past the deadline sets the type and leaves the machine off" $ do
        let expired = Compute.RunExpired (at 1791793800)
            differs = Compute.MachineTypeDiffers "e2-medium" "e2-standard-2"
        assertEqual "stopped" (Right [Compute.SetMachineTypeStep]) (plan mayStop on "TERMINATED" differs expired)
        assertEqual "before the deadline it restarts" (Right [Compute.SetMachineTypeStep, Compute.StartStep]) (plan mayStop on "TERMINATED" differs (Compute.RunWithin (at 1791793800)))
        assertBool "running: not stopped for it either" (isLeft (plan mayStop on "RUNNING" differs expired))
        assertBool "refused as before" (isLeft (plan refuse on "TERMINATED" differs expired))
    , testCase "a differing limit is set on a stopped instance and refused on a running one, naming both" $ do
        let differs = Compute.RunLimitDiffers "none" "3600s after each start, then stopped by GCP"
        assertEqual "stopped" (Right [Compute.SetSchedulingStep, Compute.StartStep]) (plan refuse on "TERMINATED" asDeclared differs)
        assertEqual "declared stopped, stopped" (Right [Compute.SetSchedulingStep]) (plan refuse off "TERMINATED" asDeclared differs)
        assertEqual "declared stopped, running" (Right [Compute.StopStep, Compute.SetSchedulingStep]) (plan refuse off "RUNNING" asDeclared differs)
        case plan refuse on "RUNNING" asDeclared differs of
            Left t -> do
                assertBool (Text.unpack t) ("holds run limit none" `Text.isInfixOf` t)
                assertBool (Text.unpack t) ("declared 3600s after each start" `Text.isInfixOf` t)
            Right steps -> assertBool (show steps) False
        assertBool "suspended is not resumed without its limit" (isLeft (plan refuse on "SUSPENDED" asDeclared differs))
        case Compute.interpretInstanceRun on differs ExitSuccess "RUNNING" of
            Failure t -> assertBool (Text.unpack t) ("holds run limit none" `Text.isInfixOf` t)
            other -> assertBool (show other) False
        assertBool "stopped is a failure too: up has the limit to set" (isFailure (Compute.interpretInstanceRun on differs ExitSuccess "TERMINATED"))
    , testCase "a resize that stops the machine anyway sets a differing limit while it is stopped" $ do
        let differs = Compute.RunLimitDiffers "none" "3600s after each start, then stopped by GCP"
            retyped = Compute.MachineTypeDiffers "e2-medium" "e2-standard-2"
        assertEqual
            "running"
            (Right [Compute.StopStep, Compute.SetSchedulingStep, Compute.SetMachineTypeStep, Compute.StartStep])
            (plan mayStop on "RUNNING" retyped differs)
        assertEqual
            "stopped"
            (Right [Compute.SetSchedulingStep, Compute.SetMachineTypeStep, Compute.StartStep])
            (plan mayStop on "TERMINATED" retyped differs)
        assertBool "without the permission nothing is set" (isLeft (plan refuse on "TERMINATED" retyped differs))
    , testCase "an absent instance is created, unless its declared date has passed" $ do
        assertEqual "no limit" (Right [Compute.CreateStep]) (Compute.planAbsentInstance Compute.NoRunLimit on (at 9))
        assertEqual "a duration, whenever" (Right [Compute.CreateStep, Compute.StopStep]) (Compute.planAbsentInstance (Compute.MaxRunDuration 60) off (at 9))
        assertEqual "a date ahead" (Right [Compute.CreateStep]) (Compute.planAbsentInstance (Compute.RunUntil (at 10)) on (at 9))
        assertBool "a date passed" (isLeft (Compute.planAbsentInstance (Compute.RunUntil (at 10)) on (at 10)))
    , testProperty "without a limit the verdict is today's for every status, exit code and time, and nothing is read" $
        forAll genPower $ \power ->
            forAll genStatus $ \status ->
                forAll genCode $ \code ->
                    forAll genTime $ \now ->
                        \junk ->
                            Compute.judgeRunLimit Compute.NoRunLimit now code (Text.pack junk) === Compute.RunUnlimited
                                .&&. Compute.interpretInstanceRun power Compute.RunUnlimited code status === Compute.interpretInstanceStatus power code status
    , testProperty "before the deadline, with the limit in place, the verdict is today's for every status" $
        forAll genHeld $ \(limit, started, deadline, describe) ->
            forAll (genBefore deadline) $ \now ->
                forAll genPower $ \power ->
                    forAll genStatus $ \status ->
                        let run = Compute.judgeRunLimit limit now ExitSuccess describe
                         in counterexample (show (started, run)) $
                                run === Compute.RunWithin deadline
                                    .&&. Compute.interpretInstanceRun power run ExitSuccess status === Compute.interpretInstanceStatus power ExitSuccess status
    , testProperty "before the deadline, with the limit in place, up does what it does without a limit" $
        forAll genTime $ \deadline ->
            forAll genChange $ \change ->
                forAll genPower $ \power ->
                    forAll genStatus $ \status ->
                        forAll genTypeVerdict $ \verdict ->
                            plan change power status verdict (Compute.RunWithin deadline) === plan change power status verdict Compute.RunUnlimited
    , testProperty "the verdict moves from within to ending to expired as time passes, at the deadline and at the grace" $
        forAll genHeld $ \(limit, _, deadline, describe) ->
            forAll genTime $ \now ->
                Compute.judgeRunLimit limit now ExitSuccess describe
                    === if now < deadline
                        then Compute.RunWithin deadline
                        else
                            if now < addUTCTime Compute.runLimitGrace deadline
                                then Compute.RunEnding deadline
                                else Compute.RunExpired deadline
    , testProperty "after the deadline a declared-running instance that is stopped passes, and one that runs never does" $
        forAll genPassed $ \run ->
            Compute.interpretInstanceRun on run ExitSuccess "TERMINATED" === Success
                .&&. case (run, Compute.interpretInstanceRun on run ExitSuccess "RUNNING") of
                    (Compute.RunEnding _, Unknown) -> property True
                    (Compute.RunExpired deadline, Failure t) -> counterexample (Text.unpack t) (Compute.renderDeadline deadline `Text.isInfixOf` t)
                    (_, other) -> counterexample (show other) False
    , testProperty "after the deadline only TERMINATED and RUNNING are judged differently from today" $
        forAll genPassed $ \run ->
            forAll genStatus $ \status ->
                status `notElem` ["TERMINATED", "RUNNING"] ==>
                    Compute.interpretInstanceRun on run ExitSuccess status === Compute.interpretInstanceStatus on ExitSuccess status
    , testProperty "after the deadline up never creates, starts, resumes or stops a declared-running instance" $
        forAll genPassed $ \run ->
            forAll genChange $ \change ->
                forAll genStatus $ \status ->
                    forAll genTypeVerdict $ \verdict ->
                        case plan change on status verdict run of
                            Left _ -> property True
                            Right steps ->
                                counterexample (show steps) $
                                    status === "TERMINATED"
                                        .&&. all (`elem` [Compute.SetMachineTypeStep]) steps
                                        .&&. fmap (filter (/= Compute.StartStep)) (plan change on status verdict Compute.RunUnlimited) === Right steps
    , testProperty "after the deadline a stopped instance is never an error for up unless its machine type is" $
        forAll genPassed $ \run ->
            forAll genChange $ \change ->
                forAll genTypeVerdict $ \verdict ->
                    isLeft (plan change on "TERMINATED" verdict run) === isLeft (plan change on "TERMINATED" verdict Compute.RunUnlimited)
    , testProperty "a deadline changes nothing for an instance declared stopped" $
        forAll genPassed $ \run ->
            forAll genChange $ \change ->
                forAll genStatus $ \status ->
                    forAll genTypeVerdict $ \verdict ->
                        plan change off status verdict run === plan change off status verdict Compute.RunUnlimited
                            .&&. Compute.interpretInstanceRun off run ExitSuccess status === Compute.interpretInstanceStatus off ExitSuccess status
    , testProperty "a limit that could not be read never passes the check and plans no call" $
        forAll (oneof [Compute.MaxRunDuration <$> genDuration, Compute.RunUntil <$> genTime]) $ \limit ->
            forAll genTime $ \now ->
                forAll genChange $ \change ->
                    forAll genPower $ \power ->
                        forAll genStatus $ \status ->
                            forAll genTypeVerdict $ \verdict ->
                                \junk ->
                                    let failed = Compute.judgeRunLimit limit now (ExitFailure 1) (Text.pack junk)
                                        unread = Compute.RunLimitUndetermined "unread"
                                     in conjoin
                                            [ counterexample (show failed) (undetermined failed)
                                            , property (isFailure (Compute.interpretInstanceRun power unread ExitSuccess status))
                                            , property (isLeft (plan change power status verdict unread))
                                            ]
    , testProperty "whatever a describe printed, it is read as that describe or as nothing known" $
        forAll genDuration $ \duration ->
            forAll genTime $ \now ->
                \junk ->
                    let out = Text.pack junk
                     in case (Compute.parseLiveRunLimit out, Compute.judgeRunLimit (Compute.MaxRunDuration duration) now ExitSuccess out) of
                            (Left why, run) -> run === Compute.RunLimitUndetermined why
                            -- junk that happens to be a JSON object holds no limit
                            (Right live, run) -> counterexample (show (live, run)) (not (within run))
    , testProperty "a rendered describe is read back, whichever way its dates and seconds are written" $
        forAll genLimit $ \limit ->
            forAll (oneof [pure Nothing, Just <$> genTime]) $ \started ->
                forAll arbitrary $ \offsets ->
                    Compute.parseLiveRunLimit (liveJson offsets limit started)
                        === Right
                            ( Compute.LiveRunLimit
                                (case limit of Compute.MaxRunDuration d -> Just d; _ -> Nothing)
                                (case limit of Compute.RunUntil t -> Just t; _ -> Nothing)
                                (case limit of Compute.NoRunLimit -> Nothing; _ -> Just "STOP")
                                started
                            )
    , testProperty "an instance holding another limit than the declared one is never within it, and both are named" $
        forAll genLimit $ \declared ->
            forAll genLimit $ \held ->
                forAll genTime $ \started ->
                    forAll genTime $ \now ->
                        declared /= held && declared /= Compute.NoRunLimit ==>
                            case Compute.judgeRunLimit declared now ExitSuccess (liveJson False held (Just started)) of
                                Compute.RunLimitDiffers _ wanted -> wanted === Compute.renderRunLimit declared
                                -- a declared date that has passed is a deadline whatever is held
                                Compute.RunEnding deadline -> declared === Compute.RunUntil deadline
                                Compute.RunExpired deadline -> declared === Compute.RunUntil deadline
                                other -> counterexample (show other) False
    , testProperty "a differing limit is set once, on a stopped machine, and the plan ends in the declared power state" $
        forAll genChange $ \change ->
            forAll genPower $ \power ->
                forAll (elements ["RUNNING", "TERMINATED"]) $ \status ->
                    forAll genTypeVerdict $ \verdict ->
                        case plan change power status verdict genuinelyDiffers of
                            Left _ -> property True
                            Right steps ->
                                counterexample (show steps) $
                                    length (filter (== Compute.SetSchedulingStep) steps) === 1
                                        .&&. simulate (status == "RUNNING") steps === Just (power == on)
    , testProperty "a machine is never stopped for its limit: a stop is planned exactly when it was without one" $
        forAll genChange $ \change ->
            forAll genPower $ \power ->
                forAll genStatus $ \status ->
                    forAll genTypeVerdict $ \verdict ->
                        forAll genRun $ \run ->
                            case plan change power status verdict run of
                                Right steps
                                    | Compute.StopStep `elem` steps ->
                                        counterexample (show steps) (fmap (Compute.StopStep `elem`) (plan change power status verdict Compute.RunUnlimited) === Right True)
                                _ -> property True
    , testProperty "a differing limit only adds set-scheduling to what up did, or refuses" $
        forAll genChange $ \change ->
            forAll genPower $ \power ->
                forAll genStatus $ \status ->
                    forAll genTypeVerdict $ \verdict ->
                        case plan change power status verdict genuinelyDiffers of
                            Left _ -> property True
                            Right steps -> Right (filter (/= Compute.SetSchedulingStep) steps) === plan change power status verdict Compute.RunUnlimited
    , testProperty "a running instance declared running is never given a differing limit without a resize stopping it" $
        forAll genChange $ \change ->
            forAll genTypeVerdict $ \verdict ->
                case (plan change on "RUNNING" verdict genuinelyDiffers, verdict, change) of
                    (Right _, Compute.MachineTypeDiffers _ _, Compute.MayStopToResize) -> property True
                    (Right steps, _, _) -> counterexample (show steps) False
                    (Left _, _, _) -> property True
    , testProperty "an absent instance is created as before unless a declared date has passed" $
        forAll genLimit $ \limit ->
            forAll genPower $ \power ->
                forAll genTime $ \now ->
                    case (limit, Compute.planAbsentInstance limit power now) of
                        (Compute.RunUntil date, Left t) -> counterexample (Text.unpack t) (now >= date)
                        (Compute.RunUntil date, Right steps) -> counterexample (show steps) (now < date .&&. Right steps === Compute.instanceUpSteps power Compute.CreateInstance)
                        (_, steps) -> steps === Compute.instanceUpSteps power Compute.CreateInstance
    , testProperty "a limit only appends its flags to create and its note to the notes; no other command, ref or help changes" $
        forAll genLimit $ \limit ->
            forAll genPower $ \power ->
                forAll genChange $ \change ->
                    let bare = inst{Compute.instancePower = power, Compute.instanceMachineTypeChange = change}
                        with = bare{Compute.instanceRunLimit = limit}
                        args c = processArgs (prepare Compute.computeCommand c)
                     in conjoin
                            [ args (Compute.InstancesCreate with) === init (args (Compute.InstancesCreate bare)) <> Compute.runLimitArgs limit <> ["--quiet"]
                            , args (Compute.InstancesStop with) === args (Compute.InstancesStop bare)
                            , args (Compute.InstancesStart with) === args (Compute.InstancesStart bare)
                            , args (Compute.InstancesResume with) === args (Compute.InstancesResume bare)
                            , args (Compute.InstancesDelete with) === args (Compute.InstancesDelete bare)
                            , args (Compute.InstancesDescribeStatus with) === args (Compute.InstancesDescribeStatus bare)
                            , args (Compute.InstancesDescribeMachineType with) === args (Compute.InstancesDescribeMachineType bare)
                            , args (Compute.InstancesSetMachineType with) === args (Compute.InstancesSetMachineType bare)
                            , (node with).extension.ref === (node bare).extension.ref
                            , (node with).extension.help === (node bare).extension.help
                            , (node with).extension.notes
                                === (node bare).extension.notes <> ["run limit: " <> Compute.renderRunLimit limit | limit /= Compute.NoRunLimit]
                            ]
    , testProperty "the flags of a limit are its kind, its value and the STOP action, and none without a limit" $
        forAll genLimit $ \limit ->
            Compute.runLimitArgs limit === case limit of
                Compute.NoRunLimit -> []
                Compute.MaxRunDuration d -> ["--max-run-duration", show d <> "s", "--instance-termination-action", "STOP"]
                Compute.RunUntil t -> ["--termination-time", Text.unpack (Compute.renderDeadline t), "--instance-termination-action", "STOP"]
    , testProperty "two declared limits have the same note only when they are the same limit" $
        forAll genLimit $ \a ->
            forAll genLimit $ \b ->
                (Compute.renderRunLimit a == Compute.renderRunLimit b) === (a == b)
    ]
  where
    on = Compute.PoweredOn
    off = Compute.PoweredOff
    refuse = Compute.RefuseMachineTypeChange
    mayStop = Compute.MayStopToResize
    asDeclared = Compute.MachineTypeAsDeclared
    plan = Compute.planExistingInstance
    genuinelyDiffers = Compute.RunLimitDiffers "none" "3600s after each start, then stopped by GCP"
    isLeft :: Either a b -> Bool
    isLeft = either (const True) (const False)
    undetermined run = case run of
        Compute.RunLimitUndetermined _ -> True
        _ -> False
    within run = case run of
        Compute.RunWithin _ -> True
        _ -> False
    at :: Integer -> UTCTime
    at = posixSecondsToUTCTime . fromInteger
    -- whole seconds: a date is rendered and compared to the second
    genTime :: Gen UTCTime
    genTime = at <$> choose (1600000000, 2000000000)
    genBefore :: UTCTime -> Gen UTCTime
    genBefore deadline = do
        early <- choose (1, 200 * 86400 :: Integer)
        pure (addUTCTime (negate (fromInteger early)) deadline)
    genDuration :: Gen Integer
    genDuration = oneof [elements [30, 60, 3600, 86400, 120 * 86400], choose (30, 120 * 86400)]
    genLimit :: Gen Compute.RunLimit
    genLimit = oneof [pure Compute.NoRunLimit, Compute.MaxRunDuration <$> genDuration, Compute.RunUntil <$> genTime]
    -- a declared limit, the last start of an instance holding it, the
    -- deadline that makes, and what that instance describes itself as
    genHeld :: Gen (Compute.RunLimit, Maybe UTCTime, UTCTime, Text.Text)
    genHeld = do
        offsets <- arbitrary
        started <- genTime
        oneof
            [ do
                duration <- genDuration
                let limit = Compute.MaxRunDuration duration
                pure (limit, Just started, addUTCTime (fromInteger duration) started, liveJson offsets limit (Just started))
            , do
                date <- genTime
                let limit = Compute.RunUntil date
                pure (limit, Just started, date, liveJson offsets limit (Just started))
            ]
    genPassed :: Gen Compute.RunLimitVerdict
    genPassed = oneof [Compute.RunEnding <$> genTime, Compute.RunExpired <$> genTime]
    genRun :: Gen Compute.RunLimitVerdict
    genRun =
        oneof
            [ pure Compute.RunUnlimited
            , Compute.RunWithin <$> genTime
            , genPassed
            , pure genuinelyDiffers
            , pure (Compute.RunLimitUndetermined "unread")
            ]
    genCode = elements [ExitSuccess, ExitFailure 1]
    genChange = elements [refuse, mayStop]
    genPower = elements [on, off]
    genStatus :: Gen Text.Text
    genStatus =
        oneof
            [ elements ["RUNNING", "TERMINATED", "SUSPENDED", "PROVISIONING", "STAGING", "STOPPING", "SUSPENDING", "REPAIRING", ""]
            , Text.pack <$> arbitrary
            ]
    genTypeVerdict :: Gen Compute.MachineTypeVerdict
    genTypeVerdict =
        elements
            [ Compute.MachineTypeAsDeclared
            , Compute.MachineTypeDiffers "e2-medium" "e2-standard-2"
            , Compute.MachineTypeUndetermined "unread"
            ]
    -- what an instance holding this limit describes itself as; the dates
    -- either as GCP writes them (milliseconds, an offset) or in UTC
    liveJson :: Bool -> Compute.RunLimit -> Maybe UTCTime -> Text.Text
    liveJson offsets limit started =
        Text.decodeUtf8 . LByteString.toStrict . encode . object $
            ["lastStartTimestamp" .= stamp t | Just t <- [started]]
                <> case limit of
                    Compute.NoRunLimit -> []
                    Compute.MaxRunDuration d ->
                        ["scheduling" .= object ["instanceTerminationAction" .= ("STOP" :: Text.Text), "maxRunDuration" .= object ["seconds" .= show d]]]
                    Compute.RunUntil t ->
                        ["scheduling" .= object ["instanceTerminationAction" .= ("STOP" :: Text.Text), "terminationTime" .= stamp t]]
      where
        stamp :: UTCTime -> String
        stamp t
            | offsets = formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%S.000%Ez" (utcToZonedTime (hoursToTimeZone (-7)) t)
            | otherwise = formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%SZ" t
    -- a machine that is running or not: a step that GCP would refuse (the
    -- type or the scheduling set on a running machine, a stop of a stopped
    -- one) is 'Nothing'
    simulate :: Bool -> [Compute.InstanceStep] -> Maybe Bool
    simulate running [] = Just running
    simulate running (step : rest) = case (step, running) of
        (Compute.StopStep, True) -> simulate False rest
        (Compute.StartStep, False) -> simulate True rest
        (Compute.SetMachineTypeStep, False) -> simulate False rest
        (Compute.SetSchedulingStep, False) -> simulate False rest
        _ -> Nothing
    createArgs i = processArgs (prepare Compute.computeCommand (Compute.InstancesCreate i))
    limited limit = inst{Compute.instanceRunLimit = limit}
    node i = only (Compute.gceInstance silent ignoreTrack i)
    only o = case Map.elems (Dag.dagNodes (Dag.foldDag Dag.sameRepresentative (evalDeps o))) of
        [act] -> act
        acts -> error ("expected one node, got " <> show (length acts))
    inst =
        Compute.Instance
            { Compute.instanceName = "toy-vm"
            , Compute.instanceProject = Core.Project "p"
            , Compute.instanceZone = Core.Zone "europe-west1-b"
            , Compute.instanceMachineType = Compute.Custom "e2-micro"
            , Compute.instanceBootDisk = Compute.BootDisk 10 Nothing (Just "ubuntu-2404-lts-amd64") (Just "ubuntu-os-cloud")
            , Compute.instanceNetwork = "default"
            , Compute.instanceSubnet = "default"
            , Compute.instanceServiceAccount = Nothing
            , Compute.instanceMetadata = Map.fromList [("enable-oslogin", "FALSE")]
            , Compute.instanceMetadataFiles = Map.fromList [("startup-script", "/tmp/w/startup-script.sh")]
            , Compute.instanceExternalAddress = Compute.ReservedExternal "toy-ip"
            , Compute.instanceInternalAddress = Compute.EphemeralInternal
            , Compute.instanceTags = ["toy-ssh"]
            , Compute.instancePower = Compute.PoweredOn
            , Compute.instanceScopes = Compute.DefaultScopes
            , Compute.instanceScopeChange = Compute.RefuseScopeChange
            , Compute.instanceMachineTypeChange = Compute.RefuseMachineTypeChange
            , Compute.instanceRunLimit = Compute.NoRunLimit
            , Compute.instanceOwner = Nothing
            , Compute.instanceGpu = Compute.NoGpu
            , Compute.instanceTermination = Compute.defaultTermination
            }

bucketTests :: [TestTree]
bucketTests =
    [ testCase "describe succeeding means the bucket exists" $
        assertEqual "" Success (Storage.interpretBucketDescribe "my-bucket" ExitSuccess)
    , testCase "describe failing means the bucket is absent" $
        assertBool "" (isFailure (Storage.interpretBucketDescribe "my-bucket" (ExitFailure 1)))
    ]

-- | The bucket's settings nodes: access, lifecycle, website. The JSON here is
-- written from the storage API's resource shape, not captured from gcloud.
bucketSettingsTests :: [TestTree]
bucketSettingsTests =
    [ testGroup
        "nodes"
        [ testCase "the bucket node is described as it was" $ do
            let act = only (Storage.bucket silent ignoreTrack bkt)
            assertEqual "" (mkRef "gcp-bucket" ("site-bucket" :: Text.Text)) act.extension.ref
            assertEqual "" "creates GCS bucket site-bucket" act.extension.help
            assertEqual "" [] act.extension.notes
        , testCase "each setting is its own effect site" $ do
            let refsOf = map (\a -> a.extension.ref)
                acts =
                    [ only (Storage.bucket silent ignoreTrack bkt)
                    , only (Storage.bucketIamBinding silent ignoreTrack public)
                    , only (Storage.bucketIamBinding silent ignoreTrack writer)
                    , only (Storage.bucketLifecycle silent ignoreTrack expiry)
                    , only (Storage.bucketWebsite silent ignoreTrack site)
                    ]
            assertEqual "" (length acts) (length (nub (refsOf acts)))
        , testCase "a binding is keyed on bucket, role and member" $
            assertEqual
                ""
                (mkRef "gcp-bucket-iam-binding" ("site-bucket" :: Text.Text, "roles/storage.legacyObjectReader" :: Text.Text, "allUsers" :: Text.Text))
                (only (Storage.bucketIamBinding silent ignoreTrack public)).extension.ref
        , testCase "lifecycle and website are keyed on the bucket alone, what is declared riding in the notes" $ do
            let lc rules = only (Storage.bucketLifecycle silent ignoreTrack expiry{Storage.lifecycleRules = rules})
                ws w = only (Storage.bucketWebsite silent ignoreTrack w)
            assertEqual "" (lc []).extension.ref (lc [Storage.expireAfterDays 7]).extension.ref
            assertBool "" ((lc []).extension.notes /= (lc [Storage.expireAfterDays 7]).extension.notes)
            assertEqual "" (ws site).extension.ref (ws site{Storage.websiteNotFoundPage = Nothing}).extension.ref
            assertBool "" ((ws site).extension.notes /= (ws site{Storage.websiteNotFoundPage = Nothing}).extension.notes)
        , testCase "up refuses a declaration with a problem before anything is run" $ do
            r <- try ((only (Storage.bucketLifecycle silent ignoreTrack expiry{Storage.lifecycleRules = [unconditional]})).extension.up)
            case r of
                Left (e :: IOError) -> assertBool (show e) ("no condition" `isInfixOf` show e)
                Right () -> assertBool "expected a refusal" False
        ]
    , testGroup
        "access"
        [ testCase "members are spelled as IAM spells them" $
            assertEqual
                ""
                ["allUsers", "allAuthenticatedUsers", "serviceAccount:sa@p.iam.gserviceaccount.com", "user:a@example.org", "group:g@example.org", "domain:example.org"]
                ( map
                    Storage.renderMember
                    [ Storage.AllUsers
                    , Storage.AllAuthenticatedUsers
                    , Storage.ServiceAccountMember "sa@p.iam.gserviceaccount.com"
                    , Storage.UserMember "a@example.org"
                    , Storage.GroupMember "g@example.org"
                    , Storage.OtherMember "domain:example.org"
                    ]
                )
        , testCase "the policy is read as JSON" $
            assertEqual
                ""
                ["storage", "buckets", "get-iam-policy", "gs://site-bucket", "--format", "json", "--project", "my-project", "--quiet"]
                (args (Storage.BucketsGetIamPolicy bkt))
        , testCase "add names the bucket, member and role" $
            assertEqual
                ""
                ["storage", "buckets", "add-iam-policy-binding", "gs://site-bucket", "--member", "allUsers", "--role", "roles/storage.legacyObjectReader", "--project", "my-project", "--quiet"]
                (args (Storage.BucketsAddIamBinding public))
        , testCase "remove differs from add by its verb only" $
            assertEqual
                ""
                (map (\w -> if w == "add-iam-policy-binding" then "remove-iam-policy-binding" else w) (args (Storage.BucketsAddIamBinding writer)))
                (args (Storage.BucketsRemoveIamBinding writer))
        , testCase "the member under the role is satisfied" $ do
            assertEqual "" Success (Storage.interpretBucketPolicy public ExitSuccess policy)
            assertEqual "" Success (Storage.interpretBucketPolicy writer ExitSuccess policy)
        , testCase "the member under another role only is a failure naming role and member" $
            case Storage.interpretBucketPolicy public{Storage.bindingRole = "roles/storage.objectViewer"} ExitSuccess policy of
                Failure why -> assertBool (Text.unpack why) ("roles/storage.objectViewer" `Text.isInfixOf` why && "allUsers" `Text.isInfixOf` why)
                other -> assertBool ("expected a Failure, got " <> show other) False
        , testCase "a member that merely contains the declared one is not it" $
            assertBool "" (isFailure (Storage.interpretBucketPolicy writer{Storage.bindingMember = Storage.ServiceAccountMember "p.iam.gserviceaccount.com"} ExitSuccess policy))
        , testCase "a conditional binding is not the declared one" $
            assertBool "" (isFailure (Storage.interpretBucketPolicy conditional ExitSuccess policy))
        , testCase "a policy with no bindings grants nothing" $
            assertBool "" (isFailure (Storage.interpretBucketPolicy public ExitSuccess "{\"etag\": \"CAE=\"}"))
        , testCase "the policy not being readable is a failure, and not being a policy cannot be judged" $ do
            assertBool "" (isFailure (Storage.interpretBucketPolicy public (ExitFailure 1) ""))
            assertEqual "" Unknown (Storage.interpretBucketPolicy public ExitSuccess "bindings:\n- role: x\n")
        , testCase "a binding with no role or no member is refused" $ do
            assertBool "" (not (null (Storage.bindingProblems public{Storage.bindingRole = " "})))
            assertBool "" (not (null (Storage.bindingProblems public{Storage.bindingMember = Storage.ServiceAccountMember ""})))
            assertBool "" (isFailure (Storage.interpretBucketPolicy public{Storage.bindingRole = ""} ExitSuccess policy))
            assertEqual "" [] (Storage.bindingProblems public)
        ]
    , testGroup
        "lifecycle"
        [ testCase "the rules render as the API's lifecycle document" $
            assertEqual
                ""
                "{\"rule\":[{\"action\":{\"type\":\"Delete\"},\"condition\":{\"age\":30}},{\"action\":{\"storageClass\":\"NEARLINE\",\"type\":\"SetStorageClass\"},\"condition\":{\"age\":7,\"matchesPrefix\":[\"daily/\"]}}]}"
                (Storage.renderLifecycle [Storage.expireAfterDays 30, tiering])
        , testCase "no rule renders as an empty list" $
            assertEqual "" "{\"rule\":[]}" (Storage.renderLifecycle [])
        , testCase "set names the bucket and the file, clear the bucket alone" $ do
            assertEqual
                ""
                ["storage", "buckets", "update", "gs://site-bucket", "--lifecycle-file", "/tmp/rules.json", "--project", "my-project", "--quiet"]
                (args (Storage.BucketsSetLifecycle bkt "/tmp/rules.json"))
            assertEqual
                ""
                ["storage", "buckets", "update", "gs://site-bucket", "--clear-lifecycle", "--project", "my-project", "--quiet"]
                (args (Storage.BucketsClearLifecycle bkt))
        , testCase "the bucket is described raw, as JSON" $
            assertEqual
                ""
                ["storage", "buckets", "describe", "gs://site-bucket", "--raw", "--format", "json", "--project", "my-project", "--quiet"]
                (args (Storage.BucketsDescribeJson bkt))
        , testCase "the declared rules in any order are satisfied" $
            assertEqual "" Success (lifecycleVerdict [tiering, Storage.expireAfterDays 30] (describedWith "lifecycle" twoRules))
        , testCase "gcloud's own name for the configuration is read too" $
            assertEqual "" Success (lifecycleVerdict [Storage.expireAfterDays 30, tiering] (describedWith "lifecycle_config" twoRules))
        , testCase "null members and empty lists in a live rule are not a difference" $
            assertEqual
                ""
                Success
                ( lifecycleVerdict
                    [Storage.expireAfterDays 30]
                    (describedWith "lifecycle" "{\"rule\": [{\"action\": {\"type\": \"Delete\", \"storageClass\": null}, \"condition\": {\"age\": 30, \"matchesPrefix\": []}}]}")
                )
        , testCase "another age is a failure" $
            assertBool "" (isFailure (lifecycleVerdict [Storage.expireAfterDays 31, tiering] (describedWith "lifecycle" twoRules)))
        , testCase "a rule too many, or too few, is a failure" $ do
            assertBool "" (isFailure (lifecycleVerdict [Storage.expireAfterDays 30] (describedWith "lifecycle" twoRules)))
            assertBool "" (isFailure (lifecycleVerdict [Storage.expireAfterDays 30] "{\"name\": \"site-bucket\"}"))
        , testCase "a live condition this module has no field for is a difference" $
            assertBool
                ""
                ( isFailure
                    ( lifecycleVerdict
                        [Storage.expireAfterDays 30]
                        (describedWith "lifecycle" "{\"rule\": [{\"action\": {\"type\": \"Delete\"}, \"condition\": {\"age\": 30, \"daysSinceCustomTime\": 2}}]}")
                    )
                )
        , testCase "no rule declared is satisfied by a bucket with none, however it says so" $ do
            assertEqual "" Success (lifecycleVerdict [] "{\"name\": \"site-bucket\"}")
            assertEqual "" Success (lifecycleVerdict [] (describedWith "lifecycle" "{\"rule\": []}"))
            assertEqual "" Success (lifecycleVerdict [] (describedWith "lifecycle" "null"))
            assertBool "" (isFailure (lifecycleVerdict [] (describedWith "lifecycle" twoRules)))
        , testCase "describe failing means the bucket is absent, and output that is not JSON cannot be judged" $ do
            assertBool "" (isFailure (Storage.interpretLifecycleDescribe expiry (ExitFailure 1) ""))
            assertEqual "" Unknown (Storage.interpretLifecycleDescribe expiry ExitSuccess "name: site-bucket\n")
        , testCase "a rule with no condition, a negative count or no storage class is refused" $ do
            let problems rules = Storage.lifecycleProblems expiry{Storage.lifecycleRules = rules}
            assertEqual "" [] (problems [Storage.expireAfterDays 30, tiering])
            assertBool "" (any ("rule 2 has no condition" `Text.isPrefixOf`) (problems [Storage.expireAfterDays 30, unconditional]))
            assertBool "" (not (null (problems [Storage.expireAfterDays (-1)])))
            assertBool "" (not (null (problems [tiering{Storage.ruleAction = Storage.SetStorageClass ""}])))
            assertBool "" (isFailure (lifecycleVerdict [unconditional] (describedWith "lifecycle" twoRules)))
        ]
    , testGroup
        "website"
        [ testCase "both settings are set" $
            assertEqual
                ""
                ["storage", "buckets", "update", "gs://site-bucket", "--web-main-page-suffix", "index.html", "--web-error-page", "404.html", "--project", "my-project", "--quiet"]
                (args (Storage.BucketsSetWebsite site))
        , testCase "a setting not declared is cleared" $ do
            assertEqual
                ""
                ["storage", "buckets", "update", "gs://site-bucket", "--web-main-page-suffix", "index.html", "--clear-web-error-page", "--project", "my-project", "--quiet"]
                (args (Storage.BucketsSetWebsite site{Storage.websiteNotFoundPage = Nothing}))
            assertEqual
                ""
                ["storage", "buckets", "update", "gs://site-bucket", "--clear-web-main-page-suffix", "--clear-web-error-page", "--project", "my-project", "--quiet"]
                (args (Storage.BucketsSetWebsite (Storage.BucketWebsite bkt Nothing (Just " "))))
        , testCase "the declared settings are satisfied, under either name" $ do
            assertEqual "" Success (websiteVerdict site (describedWith "website" bothPages))
            assertEqual "" Success (websiteVerdict site (describedWith "website_config" bothPages))
        , testCase "another page is a failure naming both" $
            case websiteVerdict site (describedWith "website" "{\"mainPageSuffix\": \"index.html\", \"notFoundPage\": \"missing.html\"}") of
                Failure why -> do
                    assertBool (Text.unpack why) ("missing.html" `Text.isInfixOf` why && "404.html" `Text.isInfixOf` why)
                    assertBool (Text.unpack why) (not ("main page" `Text.isInfixOf` why))
                other -> assertBool ("expected a Failure, got " <> show other) False
        , testCase "a bucket with no website settings does not have the declared ones" $
            assertBool "" (isFailure (websiteVerdict site "{\"name\": \"site-bucket\"}"))
        , testCase "a setting left on a bucket declared without it is a failure" $
            assertBool "" (isFailure (websiteVerdict site{Storage.websiteNotFoundPage = Nothing} (describedWith "website" bothPages)))
        , testCase "nothing declared is satisfied by a bucket with nothing set" $
            assertEqual "" Success (websiteVerdict (Storage.BucketWebsite bkt Nothing Nothing) "{\"name\": \"site-bucket\"}")
        , testCase "describe failing means the bucket is absent, and output that is not JSON cannot be judged" $ do
            assertBool "" (isFailure (Storage.interpretWebsiteDescribe site (ExitFailure 1) ""))
            assertEqual "" Unknown (websiteVerdict site "name: site-bucket\n")
        , testCase "a main page suffix with a slash is refused" $ do
            assertEqual "" [] (Storage.websiteProblems site)
            assertBool "" (not (null (Storage.websiteProblems site{Storage.websiteMainPageSuffix = Just "pages/index.html"})))
            assertBool "" (isFailure (websiteVerdict site{Storage.websiteMainPageSuffix = Just "pages/index.html"} (describedWith "website" bothPages)))
        ]
    ]
  where
    args = processArgs . prepare Storage.storageCommand
    only o = case Map.elems (Dag.dagNodes (Dag.foldDag Dag.sameRepresentative (evalDeps o))) of
        [act] -> act
        acts -> error ("expected one node, got " <> show (length acts))
    bkt = Storage.Bucket "site-bucket" (Core.Project "my-project") (Core.Region "europe-west1") True
    public = Storage.BucketIamBinding bkt "roles/storage.legacyObjectReader" Storage.AllUsers
    writer = Storage.BucketIamBinding bkt "roles/storage.objectCreator" (Storage.ServiceAccountMember "backup@my-project.iam.gserviceaccount.com")
    conditional = Storage.BucketIamBinding bkt "roles/storage.objectAdmin" (Storage.UserMember "temp@example.org")
    policy =
        "{\"bindings\": [\
        \{\"members\": [\"projectOwner:my-project\"], \"role\": \"roles/storage.legacyBucketOwner\"},\
        \{\"members\": [\"allUsers\"], \"role\": \"roles/storage.legacyObjectReader\"},\
        \{\"members\": [\"user:someone@example.org\", \"serviceAccount:Backup@my-project.iam.gserviceaccount.com\"], \"role\": \"roles/storage.objectCreator\"},\
        \{\"members\": [\"user:temp@example.org\"], \"role\": \"roles/storage.objectAdmin\", \"condition\": {\"title\": \"until\", \"expression\": \"request.time < timestamp('2030-01-01T00:00:00Z')\"}}\
        \], \"etag\": \"CAI=\"}"
    expiry = Storage.BucketLifecycle bkt [Storage.expireAfterDays 30]
    tiering =
        Storage.LifecycleRule
            (Storage.SetStorageClass "NEARLINE")
            Storage.noCondition{Storage.conditionAge = Just 7, Storage.conditionMatchesPrefix = ["daily/"]}
    unconditional = Storage.LifecycleRule Storage.Delete Storage.noCondition
    twoRules =
        "{\"rule\": [\
        \{\"action\": {\"type\": \"Delete\"}, \"condition\": {\"age\": 30}},\
        \{\"action\": {\"type\": \"SetStorageClass\", \"storageClass\": \"NEARLINE\"}, \"condition\": {\"age\": 7, \"matchesPrefix\": [\"daily/\"]}}\
        \]}"
    lifecycleVerdict rules = Storage.interpretLifecycleDescribe expiry{Storage.lifecycleRules = rules} ExitSuccess
    site = Storage.BucketWebsite bkt (Just "index.html") (Just "404.html")
    bothPages = "{\"mainPageSuffix\": \"index.html\", \"notFoundPage\": \"404.html\"}"
    websiteVerdict w = Storage.interpretWebsiteDescribe w ExitSuccess
    describedWith member value =
        "{\"kind\": \"storage#bucket\", \"name\": \"site-bucket\", \"location\": \"EUROPE-WEST1\", \"" <> member <> "\": " <> value <> "}"

-------------------------------------------------------------------------------

{- | The node publishing a directory. The dry-run output is what Google Cloud
SDK 573.0.0 wrote on standard error for a real bucket (its name replaced by
@BUCKET@, nothing else edited); standard output was empty and the exit code 0
in every case but the last.
-}
bucketContentsTests :: [TestTree]
bucketContentsTests =
    [ testGroup
        "node"
        [ testCase "it is keyed on the destination, what is declared riding in the notes" $ do
            let act c = only (Storage.bucketContents silent ignoreTrack c)
            assertEqual "" (mkRef "gcp-bucket-contents" ("BUCKET" :: Text.Text, "" :: Text.Text)) (act site).extension.ref
            assertEqual "" "publishes directory site to gs://BUCKET" (act site).extension.help
            assertEqual "" (act site).extension.ref (act site{Storage.contentsSource = "other", Storage.contentsCacheRules = []}).extension.ref
            assertBool "" ((act site).extension.notes /= (act site{Storage.contentsCacheRules = []}).extension.notes)
            assertBool "" ((act site).extension.notes /= (act site{Storage.contentsOnDown = Storage.EmptyDestination}).extension.notes)
            assertBool "" ((act site).extension.ref /= (act site{Storage.contentsPrefix = "docs"}).extension.ref)
            assertEqual "" (act site{Storage.contentsPrefix = "docs"}).extension.ref (act site{Storage.contentsPrefix = "/docs/"}).extension.ref
            assertBool "" ((act site).extension.ref /= (only (Storage.bucket silent ignoreTrack siteBucket)).extension.ref)
        , testCase "the notes say which header each share of the directory gets" $
            assertEqual
                ""
                [ "source: site"
                , "extraneous objects: removed"
                , "on down: objects left"
                , "cache-control *.html: no-cache"
                , "cache-control assets/**: public, max-age=31536000, immutable"
                , "cache-control (other objects): (unset)"
                ]
                (only (Storage.bucketContents silent ignoreTrack site)).extension.notes
        , testCase "declaring the node reads nothing: a directory that does not exist is only a failed check" $
            withSystemTempDirectory "salmon-contents" $ \tmp -> do
                let act = only (Storage.bucketContents silent ignoreTrack site{Storage.contentsSource = tmp </> "absent"})
                verdict <- act.extension.check
                case verdict of
                    Failure why -> assertBool (Text.unpack why) ("does not exist" `Text.isInfixOf` why)
                    other -> assertBool ("expected a Failure, got " <> show other) False
        , testCase "up refuses a missing directory, and an empty one, before anything is run" $
            withSystemTempDirectory "salmon-contents" $ \tmp -> do
                let upOf dir = try ((only (Storage.bucketContents silent ignoreTrack site{Storage.contentsSource = dir})).extension.up)
                missing <- upOf (tmp </> "absent")
                case missing of
                    Left (e :: IOError) -> assertBool (show e) ("does not exist" `isInfixOf` show e)
                    Right () -> assertBool "expected a refusal" False
                empty <- upOf tmp
                case empty of
                    Left (e :: IOError) -> assertBool (show e) ("is empty" `isInfixOf` show e)
                    Right () -> assertBool "expected a refusal" False
                verdict <- (only (Storage.bucketContents silent ignoreTrack site{Storage.contentsSource = tmp})).extension.check
                assertBool (show verdict) (isFailure verdict)
        , testCase "up refuses a declaration with a problem" $ do
            r <- try ((only (Storage.bucketContents silent ignoreTrack site{Storage.contentsPrefix = "a/../b"})).extension.up)
            case r of
                Left (e :: IOError) -> assertBool (show e) ("dotted segment" `isInfixOf` show e)
                Right () -> assertBool "expected a refusal" False
        , testCase "down leaves the objects unless told otherwise" $
            -- nothing is run: there is no gcloud to run here
            (only (Storage.bucketContents silent ignoreTrack site{Storage.contentsSource = "/nonexistent"})).extension.down
        ]
    , testGroup
        "passes"
        [ testCase "with no rule the directory is one unrestricted pass" $
            assertEqual
                ""
                [Storage.RsyncPass "(every object)" Nothing (Just "no-store")]
                (Storage.contentsPasses site{Storage.contentsCacheRules = [], Storage.contentsDefaultCacheControl = Just " no-store "})
        , testCase "one pass per rule, each excluding what is not its own, then one for the rest" $
            assertEqual
                ""
                [ Storage.RsyncPass "*.html" (Just "^(?!(?:(?:.*/)?[^/]*\\.html)$).*$") (Just "no-cache")
                , Storage.RsyncPass
                    "assets/**"
                    (Just "^(?!(?=(?:assets/.*)$)(?!(?:(?:(?:.*/)?[^/]*\\.html))$)).*$")
                    (Just "public, max-age=31536000, immutable")
                , Storage.RsyncPass "(other objects)" (Just "^(?:(?:(?:.*/)?[^/]*\\.html)|(?:assets/.*))$") Nothing
                ]
                (Storage.contentsPasses site)
        , testCase "a glob is a regex over the relative path" $ do
            assertEqual "" "(?:(?:.*/)?[^/]*\\.html)" (Storage.globRegex "*.html")
            assertEqual "" "(?:(?:.*/)?[^/]*\\.html)" (Storage.globRegex " *.html ")
            assertEqual "" "(?:index\\.html)" (Storage.globRegex "/index.html")
            assertEqual "" "(?:assets/.*)" (Storage.globRegex "assets/**")
            assertEqual "" "(?:(?:.*/)?img/[^/]\\.png)" (Storage.globRegex "**/img/?.png")
            assertEqual "" "(?:(?:.*/)?a\\+b\\x2c\\(c\\)\\ d_e-f)" (Storage.globRegex "a+b,(c) d_e-f")
        , testCase "the invocation is the one the dry-run was captured from" $ do
            let htmlPass = head (Storage.contentsPasses site)
            assertEqual
                ""
                [ "storage"
                , "rsync"
                , "site"
                , "gs://BUCKET"
                , "--recursive"
                , "--delete-unmatched-destination-objects"
                , "--checksums-only"
                , "--cache-control=no-cache"
                , "--exclude=^(?!(?:(?:.*/)?[^/]*\\.html)$).*$"
                , "--dry-run"
                , "--project"
                , "my-project"
                , "--quiet"
                ]
                (args (Storage.BucketsRsync (Storage.contentsRsync site htmlPass){Storage.rsyncDryRun = True}))
        , testCase "up runs what the check dry-ran" $
            mapM_
                ( \p ->
                    assertEqual
                        ""
                        (filter (/= "--dry-run") (args (Storage.BucketsRsync (Storage.contentsRsync site p){Storage.rsyncDryRun = True})))
                        (args (Storage.BucketsRsync (Storage.contentsRsync site p)))
                )
                (Storage.contentsPasses site)
        , testCase "extraneous objects are left when not asked for, and the header is omitted when unset" $
            assertEqual
                ""
                ["storage", "rsync", "out/site", "gs://BUCKET/docs/v1", "--recursive", "--checksums-only", "--project", "my-project", "--quiet"]
                ( map
                    (args . Storage.BucketsRsync . Storage.contentsRsync plain)
                    (Storage.contentsPasses plain)
                    !! 0
                )
        , testCase "emptying a destination is an empty directory synced over it" $
            assertEqual
                ""
                ["storage", "rsync", "/tmp/empty", "gs://BUCKET/docs/v1", "--recursive", "--delete-unmatched-destination-objects", "--checksums-only", "--project", "my-project", "--quiet"]
                (args (Storage.BucketsRsync (Storage.emptyingRsync plain "/tmp/empty")))
        ]
    , testGroup
        "dry-run"
        [ testCase "nothing changed: the listing lines are not differences" $ do
            assertEqual "" [] (Storage.parseDryRun unchanged)
            assertEqual "" Success (verdict [unchanged, unchanged, unchanged])
        , testCase "a touched file is an mtime update, which is not a difference" $ do
            assertEqual "" [Storage.WouldSetMtime "gs://BUCKET/assets/keep.txt"] (Storage.parseDryRun touched)
            assertEqual "" Success (verdict [unchanged, touched, unchanged])
        , testCase "a changed, a deleted and an added file are read, generations dropped" $
            assertEqual
                ""
                [ Storage.WouldRemove "gs://BUCKET/404.html"
                , Storage.WouldSetMtime "gs://BUCKET/assets/keep.txt"
                , Storage.WouldCopy "file://site/assets/new.txt" "gs://BUCKET/assets/new.txt"
                , Storage.WouldCopy "file://site/index.html" "gs://BUCKET/index.html"
                ]
                (Storage.parseDryRun changed)
        , testCase "differences are a failure counting and naming the objects" $
            assertEqual
                ""
                (Failure "the contents of gs://BUCKET differ from site: 2 to copy (assets/new.txt index.html), 1 to remove (404.html)")
                (verdict [changed])
        , testCase "differences in any pass are a failure" $ do
            assertEqual
                ""
                (Failure "the contents of gs://BUCKET differ from site: 1 to copy (index.html), 1 to remove (404.html)")
                (verdict [htmlOnly, unchanged, touched])
            assertBool "" (isFailure (verdict [unchanged, unchanged, htmlOnly]))
        , testCase "without --checksums-only the touched file would have been a copy" $
            assertEqual
                ""
                (Failure "the contents of gs://BUCKET differ from site: 3 to copy (assets/keep.txt assets/new.txt index.html), 1 to remove (404.html)")
                (verdict [byMtime])
        , testCase "more than three objects are counted, not all named" $
            assertEqual
                ""
                (Failure "the contents of gs://BUCKET differ from site: 6 to copy (assets/keep.txt assets/new.txt index.html ...), 2 to remove (404.html 404.html)")
                (verdict [byMtime, byMtime])
        , testCase "a non-zero exit is a failure carrying gcloud's error" $
            assertEqual
                ""
                (Failure "could not compare the contents of gs://BUCKET (exit 1): (gcloud.storage.rsync) Did not find existing container at: nosuchdir")
                (Storage.interpretContentsDryRun site [(ExitSuccess, unchanged), (ExitFailure 1, noSuchDir), (ExitSuccess, unchanged)])
        , testCase "an error wins over differences read in another pass" $
            assertBool
                ""
                ( case Storage.interpretContentsDryRun site [(ExitSuccess, changed), (ExitFailure 1, noSuchDir)] of
                    Failure why -> "could not compare" `Text.isPrefixOf` why
                    _ -> False
                )
        , testCase "a planned action of an unknown kind cannot be judged, unless something else already differs" $ do
            let novel = unchanged <> "Would patch gs://BUCKET/index.html#1791198677028920\n"
            assertEqual "" [Storage.WouldOther "Would patch gs://BUCKET/index.html#1791198677028920"] (Storage.parseDryRun novel)
            assertEqual "" Unknown (verdict [unchanged, novel])
            assertBool "" (isFailure (verdict [changed, novel]))
        , testCase "an object whose name holds a hash or the word to is read whole" $
            assertEqual
                ""
                [ Storage.WouldCopy "file://site/how to/a#b" "gs://BUCKET/how to/a#b"
                , Storage.WouldRemove "gs://BUCKET/c#d"
                ]
                (Storage.parseDryRun "Would copy file://site/how to/a#b to gs://BUCKET/how to/a#b\r\nWould remove gs://BUCKET/c#d#1791198677019384\n")
        , testCase "objects under a prefix are named relative to it" $
            assertEqual
                ""
                (Failure "the contents of gs://BUCKET/docs/v1 differ from out/site: 1 to remove (old.html)")
                (Storage.interpretContentsDryRun plain [(ExitSuccess, "Would remove gs://BUCKET/docs/v1/old.html#1\n")])
        ]
    , testGroup
        "refusals"
        [ testCase "the declarations used here have no problem" $ do
            assertEqual "" [] (Storage.contentsProblems site)
            assertEqual "" [] (Storage.contentsProblems plain)
        , testCase "no directory, a dotted prefix, an empty or repeated glob and an empty header are refused" $ do
            let problems = Storage.contentsProblems
                rule = Storage.CacheRule
            assertBool "" (not (null (problems site{Storage.contentsSource = ""})))
            assertBool "" (not (null (problems site{Storage.contentsPrefix = "a/../b"})))
            assertBool "" (not (null (problems site{Storage.contentsPrefix = "a//b"})))
            assertBool "" (not (null (problems site{Storage.contentsCacheRules = [rule " " "no-cache"]})))
            assertEqual
                ""
                ["the glob *.html is in two rules"]
                (problems site{Storage.contentsCacheRules = [rule "*.html" "no-cache", rule "*.css" "no-cache", rule " *.html" "no-store"]})
            assertBool "" (not (null (problems site{Storage.contentsCacheRules = [rule "*.html" " "]})))
            assertBool "" (not (null (problems site{Storage.contentsCacheRules = [rule "*.html" "no-cache\nX-Other: 1"]})))
            assertBool "" (not (null (problems site{Storage.contentsDefaultCacheControl = Just ""})))
        , testCase "a declaration with a problem fails its check whatever the dry-run said" $
            assertBool "" (isFailure (Storage.interpretContentsDryRun site{Storage.contentsPrefix = ".."} [(ExitSuccess, unchanged)]))
        ]
    ]
  where
    args = processArgs . prepare Storage.storageCommand
    only o = case Map.elems (Dag.dagNodes (Dag.foldDag Dag.sameRepresentative (evalDeps o))) of
        [act] -> act
        acts -> error ("expected one node, got " <> show (length acts))
    siteBucket = Storage.Bucket "BUCKET" (Core.Project "my-project") (Core.Region "europe-west1") True
    site =
        Storage.BucketContents
            { Storage.contentsBucket = siteBucket
            , Storage.contentsPrefix = ""
            , Storage.contentsSource = "site"
            , Storage.contentsCacheRules =
                [ Storage.CacheRule "*.html" "no-cache"
                , Storage.CacheRule "assets/**" "public, max-age=31536000, immutable"
                ]
            , Storage.contentsDefaultCacheControl = Nothing
            , Storage.contentsDeleteExtraneous = True
            , Storage.contentsOnDown = Storage.LeaveObjects
            }
    plain =
        Storage.BucketContents
            { Storage.contentsBucket = siteBucket
            , Storage.contentsPrefix = "docs/v1/"
            , Storage.contentsSource = "out/site"
            , Storage.contentsCacheRules = []
            , Storage.contentsDefaultCacheControl = Nothing
            , Storage.contentsDeleteExtraneous = False
            , Storage.contentsOnDown = Storage.EmptyDestination
            }
    verdict = Storage.interpretContentsDryRun site . map (\err -> (ExitSuccess, err))
    -- 1. nothing changed
    unchanged =
        "At file://site/**, worker process 743548 thread 137918706894656 listed 4...\n\
        \At gs://BUCKET/**, worker process 743548 thread 137918706894656 listed 4...\n\
        \  \n"
    -- 2. one file touched (same bytes, newer mtime)
    touched =
        "At file://site/**, worker process 743680 thread 126006568441664 listed 4...\n\
        \At gs://BUCKET/**, worker process 743680 thread 126006568441664 listed 4...\n\
        \Would set mtime for gs://BUCKET/assets/keep.txt#1791198677004703\n\
        \  \n"
    -- 3. index.html changed, 404.html deleted locally, assets/new.txt added, keep.txt touched
    changed =
        "At file://site/**, worker process 743808 thread 128960133023552 listed 4...\n\
        \At gs://BUCKET/**, worker process 743808 thread 128960133023552 listed 4...\n\
        \Would remove gs://BUCKET/404.html#1791198677019384\n\
        \Would set mtime for gs://BUCKET/assets/keep.txt#1791198677004703\n\
        \Would copy file://site/assets/new.txt to gs://BUCKET/assets/new.txt\n\
        \Would copy file://site/index.html to gs://BUCKET/index.html#1791198677028920\n\
        \  \n"
    -- 4. same state, without --checksums-only
    byMtime =
        "At file://site/**, worker process 743939 thread 127683618424640 listed 4...\n\
        \At gs://BUCKET/**, worker process 743939 thread 127683618424640 listed 4...\n\
        \Would remove gs://BUCKET/404.html#1791198677019384\n\
        \Would copy file://site/assets/keep.txt to gs://BUCKET/assets/keep.txt#1791198677004703\n\
        \Would copy file://site/assets/new.txt to gs://BUCKET/assets/new.txt\n\
        \Would copy file://site/index.html to gs://BUCKET/index.html#1791198677028920\n\
        \  \n"
    -- 5. same state, restricted to HTML with a cache header (everything else excluded)
    htmlOnly =
        "At file://site/**, worker process 744065 thread 139602817214272 listed 1...\n\
        \At gs://BUCKET/**, worker process 744065 thread 139602817214272 listed 2...\n\
        \Would remove gs://BUCKET/404.html#1791198677019384\n\
        \Would copy file://site/index.html to gs://BUCKET/index.html#1791198677028920\n\
        \  \n"
    -- 6. source directory missing (exit 1)
    noSuchDir = "ERROR: (gcloud.storage.rsync) Did not find existing container at: nosuchdir\n"

-------------------------------------------------------------------------------

repoTests :: [TestTree]
repoTests =
    [ testCase "gcloud artifacts takes --location, not --region" $
        assertEqual
            ""
            ["artifacts", "repositories", "create", "my-repo", "--repository-format", "docker", "--location", "us-west1", "--project", "p", "--quiet"]
            ( processArgs
                ( prepare
                    ArtifactRegistry.artifactRegistryCommand
                    (ArtifactRegistry.ReposCreate (ArtifactRegistry.ArtifactRepo "my-repo" (Core.Project "p") (Core.Region "us-west1") ArtifactRegistry.Docker))
                )
            )
    , testCase "describe succeeding means the repo exists" $
        assertEqual "" Success (ArtifactRegistry.interpretRepoDescribe "my-repo" ExitSuccess "")
    , testCase "only GCP saying NOT_FOUND means the repo is absent" $
        assertBool "" (isFailure (ArtifactRegistry.interpretRepoDescribe "my-repo" (ExitFailure 1) repoNotFound))
    , testCase "a describe that failed for a reason of its own is Unknown, not absent" $ do
        -- budgetz drill, 2026-12-07: a transient describe failure made up create again, ALREADY_EXISTS on every retry
        assertEqual "transient" Unknown (ArtifactRegistry.interpretRepoDescribe "my-repo" (ExitFailure 1) repoTransient)
        assertEqual "no stderr" Unknown (ArtifactRegistry.interpretRepoDescribe "my-repo" (ExitFailure 1) "")
    , testCase "up over a transient describe, then ALREADY_EXISTS, settles without looping" $ do
        -- the node's up is Core.ensurePresent over repoPresence; script the describes it would see
        describes <- newIORef [(ExitFailure 1, repoTransient), (ExitFailure 1, repoNotFound), (ExitSuccess, "")]
        creates <- newIORef (0 :: Int)
        let ask = atomicModifyIORef' describes (\xs -> case xs of (x : rest) -> (rest, uncurry ArtifactRegistry.repoPresence x); [] -> ([], Core.Present))
            create = modifyIORef' creates (+ 1) >> ioError (userError "ALREADY_EXISTS: the repository already exists")
        outcome <- try (Core.ensurePresent 3 0 ask create)
        n <- readIORef creates
        assertBool "settled as present" (either (\(_ :: SomeException) -> False) (const True) outcome)
        assertEqual "created at most once, only after NOT_FOUND" 1 n
    , testCase "up never creates over describes that cannot tell" $ do
        creates <- newIORef (0 :: Int)
        outcome <- try (Core.ensurePresent 3 0 (pure (ArtifactRegistry.repoPresence (ExitFailure 1) repoTransient)) (modifyIORef' creates (+ 1)))
        n <- readIORef creates
        assertBool "fails" (either (\(_ :: SomeException) -> True) (const False) outcome)
        assertEqual "no create" 0 n
    , testCase "an image in a docker repository is LOCATION-docker.pkg.dev/PROJECT/REPO/IMAGE:TAG" $
        assertEqual
            ""
            (Right "us-west1-docker.pkg.dev/p/my-repo/api:1.2")
            (ArtifactRegistry.dockerImageReference (repoOf ArtifactRegistry.Docker) "api" "1.2")
    , testCase "a repository of another format, or an empty image or tag, has no image reference" $ do
        assertBool "npm" (either (const True) (const False) (ArtifactRegistry.dockerImageReference (repoOf ArtifactRegistry.Npm) "api" "1.2"))
        assertBool "no image" (either (const True) (const False) (ArtifactRegistry.dockerImageReference (repoOf ArtifactRegistry.Docker) "" "1.2"))
        assertBool "no tag" (either (const True) (const False) (ArtifactRegistry.dockerImageReference (repoOf ArtifactRegistry.Docker) "api" ""))
    ]
  where
    repoOf = ArtifactRegistry.ArtifactRepo "my-repo" (Core.Project "p") (Core.Region "us-west1")
    -- the shapes gcloud prints for an Artifact Registry describe (written from
    -- gcloud's message format, not captured from a run against GCP)
    repoNotFound = "ERROR: (gcloud.artifacts.repositories.describe) NOT_FOUND: Requested entity was not found.\n"
    repoTransient = "ERROR: (gcloud.artifacts.repositories.describe) There was a problem refreshing your current auth tokens: Connection reset by peer\n"

-------------------------------------------------------------------------------

cloudRunTests :: [TestTree]
cloudRunTests =
    [ testCase "describe succeeding with what was declared is satisfied" $
        assertEqual "" Success (verdict declared (describeJson "us-docker.pkg.dev/p/r/img:1" (Just "sa@p.iam.gserviceaccount.com") [plain "A" "1", secret "S"]))
    , testCase "a stale image is not satisfied, and the reason names both" $
        case verdict declared (describeJson "us-docker.pkg.dev/p/r/img:0" (Just "sa@p.iam.gserviceaccount.com") [plain "A" "1"]) of
            Failure why -> do
                assertBool (Text.unpack why) ("img:0" `Text.isInfixOf` why)
                assertBool (Text.unpack why) ("img:1" `Text.isInfixOf` why)
            other -> assertBool (show other) False
    , -- the substring match this replaces called these the same
      testCase "img:1 is not img:10" $ do
        assertBool "" (isFailure (verdict declared (describeJson "us-docker.pkg.dev/p/r/img:10" (Just "sa@p.iam.gserviceaccount.com") [plain "A" "1"])))
        assertBool "" (isFailure (verdict declared{CloudRun.crsImage = "us-docker.pkg.dev/p/r/img:10"} (describeJson "us-docker.pkg.dev/p/r/img:1" (Just "sa@p.iam.gserviceaccount.com") [plain "A" "1"])))
    , testCase "an image that merely appears elsewhere in the output is not the image" $
        assertBool "" (isFailure (verdict declared (Text.replace "\"containers\"" "\"note\": \"us-docker.pkg.dev/p/r/img:1\", \"containers\"" (describeJson "other:2" (Just "sa@p.iam.gserviceaccount.com") [plain "A" "1"]))))
    , testCase "a changed service account is drift" $
        assertBool "" (isFailure (verdict declared (describeJson "us-docker.pkg.dev/p/r/img:1" (Just "someone-else@p.iam.gserviceaccount.com") [plain "A" "1"])))
    , testCase "a service with no service account at all is drift" $
        assertBool "" (isFailure (verdict declared (describeJson "us-docker.pkg.dev/p/r/img:1" Nothing [plain "A" "1"])))
    , testCase "a changed, missing and extra environment variable are each drift, named and never quoted" $ do
        let why env = case verdict declared (describeJson "us-docker.pkg.dev/p/r/img:1" (Just "sa@p.iam.gserviceaccount.com") env) of
                Failure w -> w
                other -> Text.pack (show other)
        assertBool "" ("A" `Text.isInfixOf` why [plain "A" "changed-value-9"])
        assertBool "the value is not in the reason" (not ("changed-value-9" `Text.isInfixOf` why [plain "A" "changed-value-9"]))
        assertBool "" ("environment variable A is missing" `Text.isInfixOf` why [])
        assertBool "" ("environment variable EXTRA is set but not declared" `Text.isInfixOf` why [plain "A" "1", plain "EXTRA" "x"])
    , testCase "a secret-bound variable is not a plain one: extra secrets are not env drift" $
        assertEqual "" Success (verdict declared (describeJson "us-docker.pkg.dev/p/r/img:1" (Just "sa@p.iam.gserviceaccount.com") [plain "A" "1", secret "PGRST_JWT_SECRET"]))
    , testCase "output that is not the expected JSON is Unknown, not a redeploy" $ do
        assertEqual "" Unknown (verdict declared "image: us-docker.pkg.dev/p/r/img:1\n")
        assertEqual "" Unknown (verdict declared "{\"spec\": {}}")
    , testCase "describe failing means the service is absent" $
        assertBool "" (isFailure (CloudRun.interpretServiceDescribe declared (ExitFailure 1) ""))
    , testCase "the describe asks for JSON" $
        assertBool "" ("--format=json" `elem` processArgs (prepare CloudRun.cloudRunCommand (CloudRun.RunDescribe declared)))
    , testCase "for down, a service on a stale image is still present" $ do
        -- down deletes what exists; the image only matters for up.
        assertEqual "" Success (CloudRun.interpretServicePresence ExitSuccess "image: us-docker.pkg.dev/p/r/img:1\n")
        assertBool "" (isFailure (CloudRun.interpretServicePresence (ExitFailure 1) ""))
    ]

declared :: CloudRun.CloudRunService
declared =
    CloudRun.CloudRunService
        { CloudRun.crsName = "svc"
        , CloudRun.crsProject = Core.Project "p"
        , CloudRun.crsRegion = Core.Region "europe-west1"
        , CloudRun.crsImage = "us-docker.pkg.dev/p/r/img:1"
        , CloudRun.crsEnv = Map.fromList [("A", "1")]
        , CloudRun.crsServiceAccount = "sa@p.iam.gserviceaccount.com"
        , CloudRun.crsIngress = CloudRun.All
        , CloudRun.crsMaxInstances = Nothing
        , CloudRun.crsOptions = CloudRun.defaultCloudRunOptions
        }

verdict :: CloudRun.CloudRunService -> Text.Text -> CheckResult
verdict svc = CloudRun.interpretServiceDescribe svc ExitSuccess

plain :: Text.Text -> Text.Text -> Value
plain k v = object ["name" .= k, "value" .= v]

secret :: Text.Text -> Value
secret k = object ["name" .= k, "valueFrom" .= object ["secretKeyRef" .= object ["name" .= ("s" :: Text.Text), "key" .= ("latest" :: Text.Text)]]]

-- | The parts of @gcloud run services describe --format=json@ the check reads.
describeJson :: Text.Text -> Maybe Text.Text -> [Value] -> Text.Text
describeJson = describeJsonWith []

-- | The same, with annotations on the revision template.
describeJsonWith :: [(Text.Text, Text.Text)] -> Text.Text -> Maybe Text.Text -> [Value] -> Text.Text
describeJsonWith annotations image sa env =
    Text.decodeUtf8 . LByteString.toStrict . encode $
        object
            [ "spec"
                .= object
                    [ "template"
                        .= object
                            [ "metadata" .= object ["annotations" .= Map.fromList annotations]
                            , "spec"
                                .= object
                                    ( [ "containers" .= [object ["image" .= image, "env" .= env]]
                                      ]
                                        <> maybe [] (\a -> ["serviceAccountName" .= a]) sa
                                    )
                            ]
                    ]
            , "status" .= object ["latestReadyRevisionName" .= ("svc-00001" :: Text.Text)]
            ]

-------------------------------------------------------------------------------

iamTests :: [TestTree]
iamTests =
    [ testCase "service account describe succeeding means it exists" $
        assertEqual "" Success (Iam.interpretServiceAccountDescribe "sa-1" ExitSuccess "")
    , testCase "service account describe saying NOT_FOUND means it is absent" $
        assertBool "" (isFailure (Iam.interpretServiceAccountDescribe "sa-1" (ExitFailure 1) "ERROR: (gcloud.iam.service-accounts.describe) NOT_FOUND: Unknown service account\n"))
    , testCase "service account describe failing otherwise is Unknown" $
        assertEqual "" Unknown (Iam.interpretServiceAccountDescribe "sa-1" (ExitFailure 1) "")
    , testCase "a binding present in the policy is satisfied" $
        assertEqual
            ""
            Success
            ( Iam.interpretBindingPolicy
                binding
                ExitSuccess
                "bindings:\n- members:\n  - serviceAccount:sa-1@p.iam.gserviceaccount.com\n  role: roles/storage.objectViewer\n"
            )
    , testCase "a binding absent from the policy is not satisfied" $
        assertBool
            ""
            ( isFailure
                ( Iam.interpretBindingPolicy
                    binding
                    ExitSuccess
                    "bindings:\n- members:\n  - user:someone@example.com\n  role: roles/viewer\n"
                )
            )
    , testCase "get-iam-policy failing outright is not satisfied" $
        assertBool "" (isFailure (Iam.interpretBindingPolicy binding (ExitFailure 1) ""))
    , testCase "a secrets/ resource binds against the secrets group" $
        assertEqual
            ""
            ["secrets", "add-iam-policy-binding", "my-secret", "--member", "serviceAccount:sa-1@p.iam.gserviceaccount.com", "--role", "roles/secretmanager.secretAccessor", "--quiet"]
            (processArgs (prepare Iam.iamCommand (Iam.IamPolicyAddBinding secretBinding)))
    , testCase "an artifacts/repositories/ resource carries its location as a trailing flag, after the resource" $
        assertEqual
            ""
            ["artifacts", "repositories", "add-iam-policy-binding", "my-repo", "--location", "us-west1", "--member", "serviceAccount:sa-1@p.iam.gserviceaccount.com", "--role", "roles/uploader", "--quiet"]
            (processArgs (prepare Iam.iamCommand (Iam.IamPolicyAddBinding repoBinding)))
    , testCase "a project-qualified repository passes --project rather than relying on gcloud's configured project" $
        assertEqual
            ""
            ["artifacts", "repositories", "get-iam-policy", "my-repo", "--location", "us-west1", "--project", "p", "--quiet"]
            (processArgs (prepare Iam.iamCommand (Iam.IamPolicyGetBinding (binding {Iam.iamResource = "projects/p/locations/us-west1/repositories/my-repo"}))))
    , testCase "a project-qualified secret passes --project" $
        assertEqual
            ""
            ["secrets", "get-iam-policy", "my-secret", "--project", "p", "--quiet"]
            (processArgs (prepare Iam.iamCommand (Iam.IamPolicyGetBinding (binding {Iam.iamResource = "projects/p/secrets/my-secret"}))))
    , testCase "a bucket resource is rendered as the gs:// URL gcloud storage requires" $
        assertEqual
            ""
            ["storage", "buckets", "get-iam-policy", "gs://my-bucket", "--quiet"]
            (processArgs (prepare Iam.iamCommand (Iam.IamPolicyGetBinding (binding {Iam.iamResource = "buckets/my-bucket"}))))
    , testCase "role describe succeeding means the custom role exists" $
        assertEqual "" Success (Iam.interpretRoleDescribe "registryUploader" ExitSuccess "")
    , testCase "role describe saying NOT_FOUND means the custom role is absent" $
        assertBool "" (isFailure (Iam.interpretRoleDescribe "registryUploader" (ExitFailure 1) "ERROR: (gcloud.iam.roles.describe) NOT_FOUND: The role named projects/p/roles/registryUploader was not found.\n"))
    , testCase "role describe failing otherwise is Unknown" $
        assertEqual "" Unknown (Iam.interpretRoleDescribe "registryUploader" (ExitFailure 1) "")
    , testCase "a custom role is created from its definition file" $
        assertEqual
            ""
            ["iam", "roles", "create", "registryUploader", "--file", "infra/roles/registryUploader.yaml", "--project", "p", "--quiet"]
            (processArgs (prepare Iam.iamCommand (Iam.RolesCreate role)))
    , testCase "a service account key is written to its target path" $
        assertEqual
            ""
            ["iam", "service-accounts", "keys", "create", "secrets/gh-ci/uploader.key.json", "--iam-account", "uploader@p.iam.gserviceaccount.com", "--project", "p", "--quiet"]
            (processArgs (prepare Iam.iamCommand (Iam.ServiceAccountKeysCreate key)))
    , testCase "the project number is asked of gcloud projects describe, quietly" $
        assertEqual
            ""
            ["projects", "describe", "p", "--format", "value(projectNumber)", "--quiet"]
            (processArgs (prepare Iam.iamCommand (Iam.ProjectNumberDescribe (Core.Project "p"))))
    , testCase "a project number is the digits gcloud printed" $
        assertEqual "" (Right "123456789012") (Iam.interpretProjectNumber (Core.Project "p") ExitSuccess "123456789012\n")
    , testCase "no digits, other text, or a failed describe is no project number" $ do
        assertBool "empty" (isLeft (Iam.interpretProjectNumber (Core.Project "p") ExitSuccess "\n"))
        assertBool "text" (isLeft (Iam.interpretProjectNumber (Core.Project "p") ExitSuccess "ERROR: denied\n"))
        assertBool "exit" (isLeft (Iam.interpretProjectNumber (Core.Project "p") (ExitFailure 1) "123\n"))
    , testCase "the default compute service account is named after the project number" $
        assertEqual "" "123-compute@developer.gserviceaccount.com" (Iam.defaultComputeServiceAccountEmail "123")
    , testCase "a run-time binding renders its label, not a member, and resolves nothing at graph build" $ do
        let rtb =
                Iam.RunTimeIamBinding
                    { Iam.rtPrincipal = Iam.RunTimePrincipal "serviceAccount:<later>" (error "resolved at graph build")
                    , Iam.rtRole = "roles/logging.logWriter"
                    , Iam.rtResource = "projects/p"
                    }
            act = onlyNode (Iam.iamBindingAtRunTime silent ignoreTrack rtb)
        assertEqual "" "grants roles/logging.logWriter to serviceAccount:<later>" act.extension.help
        assertEqual
            ""
            (mkRef "gcp-iam-binding" ("serviceAccount:<later>" :: Text.Text, "roles/logging.logWriter" :: Text.Text, "projects/p" :: Text.Text))
            act.extension.ref
    , testCase "a run-time binding whose principal cannot be resolved fails its check" $ do
        let rtb =
                Iam.RunTimeIamBinding
                    { Iam.rtPrincipal = Iam.RunTimePrincipal "serviceAccount:<later>" (ioError (userError "no number"))
                    , Iam.rtRole = "roles/logging.logWriter"
                    , Iam.rtResource = "projects/p"
                    }
            act = onlyNode (Iam.iamBindingAtRunTime silent ignoreTrack rtb)
        res <- act.extension.check
        assertBool "an unresolvable principal is a Failure" (isFailure res)
    ]
  where
    isLeft = either (const True) (const False)
    onlyNode o = case Map.elems (Dag.dagNodes (Dag.foldDag Dag.sameRepresentative (evalDeps o))) of
        [act] -> act
        acts -> error ("expected one node, got " <> show (length acts))
    binding =
        Iam.IamBinding
            { Iam.iamPrincipal = Iam.ServiceAccount "sa-1@p.iam.gserviceaccount.com"
            , Iam.iamRole = "roles/storage.objectViewer"
            , Iam.iamResource = "projects/p"
            }
    secretBinding =
        binding
            { Iam.iamRole = "roles/secretmanager.secretAccessor"
            , Iam.iamResource = "secrets/my-secret"
            }
    repoBinding =
        binding
            { Iam.iamRole = "roles/uploader"
            , Iam.iamResource = "artifacts/repositories/us-west1/my-repo"
            }
    role =
        Iam.CustomRole
            { Iam.roleId = "registryUploader"
            , Iam.roleProject = Core.Project "p"
            , Iam.roleDefinitionFile = "infra/roles/registryUploader.yaml"
            }
    key =
        Iam.ServiceAccountKey
            { Iam.sakProject = Core.Project "p"
            , Iam.sakAccountId = "uploader"
            , Iam.sakPath = "secrets/gh-ci/uploader.key.json"
            }

-------------------------------------------------------------------------------

serviceUsageTests :: [TestTree]
serviceUsageTests =
    [ testCase "the API appearing in the enabled listing is satisfied" $
        assertEqual
            ""
            Success
            (ServiceUsage.interpretServiceList (ServiceUsage.Api "run.googleapis.com") ExitSuccess "NAME\nrun.googleapis.com\n")
    , testCase "the API absent from the enabled listing is not satisfied" $
        assertBool
            ""
            (isFailure (ServiceUsage.interpretServiceList (ServiceUsage.Api "run.googleapis.com") ExitSuccess "NAME\n"))
    , testCase "listing failing outright is not satisfied" $
        assertBool "" (isFailure (ServiceUsage.interpretServiceList (ServiceUsage.Api "run.googleapis.com") (ExitFailure 1) ""))
    ]

-------------------------------------------------------------------------------

secretTests :: [TestTree]
secretTests =
    [ testCase "a version is added from a file, never from argv" $ do
        -- argv is world-readable through /proc for the life of the process.
        let args = processArgs (prepare SecretManager.secretManagerCommand (SecretManager.VersionsAdd version))
        assertBool (show args) (["--data-file", "/certs/db.key"] `isSubsequenceOf` args)
        assertBool (show args) (["secrets", "versions", "add", "db-key"] `isSubsequenceOf` args)
    , testCase "reading back compares the exact bytes, trailing newline included" $ do
        -- Trimming would make a node that had just uploaded its own PEM
        -- report a difference on every later pass.
        assertEqual "" Success (SecretManager.interpretSecretContents "s" "abc\n" ExitSuccess "abc\n")
        assertBool "" (isFailure (SecretManager.interpretSecretContents "s" "abc\n" ExitSuccess "abc"))
        assertBool "" (isFailure (SecretManager.interpretSecretContents "s" "abc" (ExitFailure 1) ""))
    , testCase "a secret GCP does not find is absent; one that could not be described is Unknown" $ do
        assertEqual "" Success (SecretManager.interpretSecretDescribe "s" ExitSuccess "")
        assertBool "" (isFailure (SecretManager.interpretSecretDescribe "s" (ExitFailure 1) "ERROR: (gcloud.secrets.describe) NOT_FOUND: Secret [projects/1/secrets/s] not found.\n"))
        assertEqual "" Unknown (SecretManager.interpretSecretDescribe "s" (ExitFailure 1) "")
    ]
  where
    sec = SecretManager.Secret "db-key" (Core.Project "p") "automatic"
    version = SecretManager.SecretVersion sec "/certs/db.key"

cloudRunOptionTests :: [TestTree]
cloudRunOptionTests =
    [ testCase "every secret rides on ONE --set-secrets flag" $ do
        -- gcloud treats a repeated --set-secrets as a replacement, so the
        -- one-flag-per-binding form silently deploys with only the last.
        let args = processArgs (prepare CloudRun.cloudRunCommand (CloudRun.RunDeploy svc))
            flags = length (filter (== "--set-secrets") args)
        assertEqual (show args) 1 flags
        assertBool (show args) ("/opt/vault/cert.pem=svc-cert:latest,PGRST_JWT_SECRET=svc-jwt:latest" `elem` args)
    , testCase "resource knobs are passed only when set" $ do
        let bare = processArgs (prepare CloudRun.cloudRunCommand (CloudRun.RunDeploy svc{CloudRun.crsOptions = CloudRun.defaultCloudRunOptions}))
        assertBool (show bare) (not ("--set-secrets" `elem` bare))
        assertBool (show bare) (not ("--cpu" `elem` bare))
        assertBool (show bare) (not ("--allow-unauthenticated" `elem` bare))
        assertBool (show bare) (not ("--no-invoker-iam-check" `elem` bare))
        assertBool (show bare) (not ("--min-instances" `elem` bare))
        assertBool (show bare) (not ("--no-cpu-throttling" `elem` bare))
        assertBool (show bare) (not ("--cpu-throttling" `elem` bare))
        let full = processArgs (prepare CloudRun.cloudRunCommand (CloudRun.RunDeploy svc))
        assertBool (show full) (["--cpu", "1000m"] `isSubsequenceOf` full)
        assertBool (show full) (["--memory", "256Mi"] `isSubsequenceOf` full)
        assertBool (show full) (["--concurrency", "80"] `isSubsequenceOf` full)
    , testCase "disabling the invoker IAM check is a deploy flag, not an IAM write" $ do
        -- Under iam.allowedPolicyMemberDomains, --allow-unauthenticated
        -- deploys and only warns that allUsers was refused; the flag form is
        -- part of the spec, so it either lands or the deploy fails.
        let opts = CloudRun.defaultCloudRunOptions{CloudRun.croInvokerIamCheckDisabled = True}
            args = processArgs (prepare CloudRun.cloudRunCommand (CloudRun.RunDeploy svc{CloudRun.crsOptions = opts}))
        assertBool (show args) ("--no-invoker-iam-check" `elem` args)
        assertBool (show args) (not ("--allow-unauthenticated" `elem` args))
    , testCase "min instances and always-allocated CPU are deploy flags" $ do
        -- What a service with a background loop needs: an instance that
        -- stays, and CPU for it outside a request.
        let args = processArgs (prepare CloudRun.cloudRunCommand (CloudRun.RunDeploy svc{CloudRun.crsOptions = alwaysOn}))
        assertBool (show args) (["--min-instances", "1"] `isSubsequenceOf` args)
        assertBool (show args) ("--no-cpu-throttling" `elem` args)
        -- Just 0 is said, not dropped: it is how a service is put back to
        -- scaling to zero.
        let zero = processArgs (prepare CloudRun.cloudRunCommand (CloudRun.RunDeploy svc{CloudRun.crsOptions = CloudRun.defaultCloudRunOptions{CloudRun.croMinInstances = Just 0}}))
        assertBool (show zero) (["--min-instances", "0"] `isSubsequenceOf` zero)
    , testCase "declared scaling knobs are compared against the template's annotations" $ do
        let on = declared{CloudRun.crsOptions = alwaysOn}
            out anns = describeJsonWith anns "us-docker.pkg.dev/p/r/img:1" (Just "sa@p.iam.gserviceaccount.com") [plain "A" "1"]
            both = [("autoscaling.knative.dev/minScale", "1"), ("run.googleapis.com/cpu-throttling", "false")]
        assertEqual "" Success (verdict on (out both))
        -- no annotation at all is scale-to-zero and throttled
        assertBool "" (isFailure (verdict on (out [])))
        assertBool "" (isFailure (verdict on (out [("autoscaling.knative.dev/minScale", "2"), ("run.googleapis.com/cpu-throttling", "false")])))
        assertBool "" (isFailure (verdict on (out [("autoscaling.knative.dev/minScale", "1"), ("run.googleapis.com/cpu-throttling", "true")])))
        -- Just 0 is satisfied by the annotation being absent
        let zero = declared{CloudRun.crsOptions = CloudRun.defaultCloudRunOptions{CloudRun.croMinInstances = Just 0}}
        assertEqual "" Success (verdict zero (out []))
        assertBool "" (isFailure (verdict zero (out both)))
    , testCase "undeclared scaling knobs are not compared" $
        -- Whatever the service has is left alone, as the deploy leaves it.
        assertEqual
            ""
            Success
            ( verdict
                declared
                ( describeJsonWith
                    [("autoscaling.knative.dev/minScale", "3"), ("run.googleapis.com/cpu-throttling", "false")]
                    "us-docker.pkg.dev/p/r/img:1"
                    (Just "sa@p.iam.gserviceaccount.com")
                    [plain "A" "1"]
                )
            )
    , testCase "an owner label is a deploy flag, and nothing without one" $ do
        let args = processArgs (prepare CloudRun.cloudRunCommand (CloudRun.RunDeploy owned))
        assertBool (show args) (["--update-labels", "salmon-turnup=acme"] `isSubsequenceOf` args)
        let bare = processArgs (prepare CloudRun.cloudRunCommand (CloudRun.RunDeploy declared))
        assertBool (show bare) (not (any ("label" `isInfixOf`) bare))
    , testCase "ownership is asked through a listing, by name" $
        assertEqual
            ""
            ["run", "services", "list", "--filter", "metadata.name=svc", "--format=json", "--region", "europe-west1", "--project", "p", "--quiet"]
            (processArgs (prepare CloudRun.cloudRunCommand (CloudRun.RunListNamed owned)))
    , testCase "a listing says whose the service is" $ do
        let ask = CloudRun.interpretOwnership owner "svc" ExitSuccess
        assertEqual "nothing of that name" CloudRun.Absent (ask "[]")
        assertEqual "ours" CloudRun.Ours (ask (listing [("svc", [("salmon-turnup", "acme"), ("cloud.googleapis.com/location", "europe-west1")])]))
        assertEqual "no label at all" CloudRun.Foreign (ask (listing [("svc", [])]))
        assertEqual "another turnup's" CloudRun.Foreign (ask (listing [("svc", [("salmon-turnup", "other")])]))
        -- a filter that matched more than the name decides nothing
        assertEqual "a longer name is not this service" CloudRun.Absent (ask (listing [("svc-2", [("salmon-turnup", "acme")])]))
        assertEqual "nor does it vouch for this one" CloudRun.Foreign (ask (listing [("svc-2", [("salmon-turnup", "acme")]), ("svc", [])]))
    , testCase "a listing that failed or is not one decides nothing" $ do
        assertBool "" (undetermined (CloudRun.interpretOwnership owner "svc" (ExitFailure 1) "[]"))
        assertBool "" (undetermined (CloudRun.interpretOwnership owner "svc" ExitSuccess "Listed 0 items."))
        assertBool "" (undetermined (CloudRun.interpretOwnership owner "svc" ExitSuccess "{}"))
    , testCase "a service without the declared label is not satisfied, whatever it runs" $ do
        let out labels = labelled labels (describeJson "us-docker.pkg.dev/p/r/img:1" (Just "sa@p.iam.gserviceaccount.com") [plain "A" "1"])
        assertEqual "" Success (verdict owned (out [("salmon-turnup", "acme")]))
        assertBool "" (isFailure (verdict owned (out [])))
        assertBool "" (isFailure (verdict owned (out [("salmon-turnup", "other")])))
        -- and a node declared without one does not look
        assertEqual "" Success (verdict declared (out []))
    ]
  where
    owner = CloudRun.OwnerLabel "salmon-turnup" "acme"
    owned = declared{CloudRun.crsOptions = CloudRun.defaultCloudRunOptions{CloudRun.croOwner = Just owner}}
    undetermined (CloudRun.Undetermined _) = True
    undetermined _ = False
    -- the parts of @gcloud run services list --format=json@ the reading uses
    listing :: [(Text.Text, [(Text.Text, Text.Text)])] -> Text.Text
    listing entries =
        Text.decodeUtf8 . LByteString.toStrict . encode $
            [object ["metadata" .= object ["name" .= name, "labels" .= Map.fromList labels]] | (name, labels) <- entries]
    -- a describe output, with these labels on the service itself
    labelled :: [(Text.Text, Text.Text)] -> Text.Text -> Text.Text
    labelled labels described = case decodeStrict (Text.encodeUtf8 described) of
        Just (Object o) ->
            Text.decodeUtf8 . LByteString.toStrict . encode $
                Object (KeyMap.insert "metadata" (object ["name" .= ("svc" :: Text.Text), "labels" .= Map.fromList labels]) o)
        _ -> described
    alwaysOn =
        CloudRun.defaultCloudRunOptions
            { CloudRun.croMinInstances = Just 1
            , CloudRun.croCpuAlwaysAllocated = True
            }
    svc =
        CloudRun.CloudRunService
            { CloudRun.crsName = "svc"
            , CloudRun.crsProject = Core.Project "p"
            , CloudRun.crsRegion = Core.Region "europe-west1"
            , CloudRun.crsImage = "img:1"
            , CloudRun.crsEnv = Map.empty
            , CloudRun.crsServiceAccount = "sa@p.iam.gserviceaccount.com"
            , CloudRun.crsIngress = CloudRun.All
            , CloudRun.crsMaxInstances = Just 1
            , CloudRun.crsOptions =
                CloudRun.defaultCloudRunOptions
                    { CloudRun.croSecrets =
                        [ CloudRun.SecretFile "/opt/vault/cert.pem" "svc-cert" "latest"
                        , CloudRun.SecretEnvVar "PGRST_JWT_SECRET" "svc-jwt" "latest"
                        ]
                    , CloudRun.croCpu = Just "1000m"
                    , CloudRun.croMemory = Just "256Mi"
                    , CloudRun.croConcurrency = Just 80
                    }
            }

{- | The nodes moved to 'Core.ensurePresent' / 'Core.downUnlessAbsent' by
feature 435b83a2: each node's own presence function, over the sequence a
transient describe failure produces. The stderr is written from gcloud's
message format, not captured from a run against GCP.
-}
presenceAuditTests :: [TestTree]
presenceAuditTests =
    concat
        [ drill "Compute.address" Compute.addressPresence "ERROR: (gcloud.compute.addresses.describe) Could not fetch resource:\n - The resource 'projects/p/regions/r/addresses/a' was not found\n"
        , drill "Compute.gceInstance (down)" Compute.instancePresence "ERROR: (gcloud.compute.instances.describe) Could not fetch resource:\n - The resource 'projects/p/zones/z/instances/i' was not found\n"
        , drill "SecretManager.secret" SecretManager.secretPresence "ERROR: (gcloud.secrets.describe) NOT_FOUND: Secret [projects/1/secrets/s] not found.\n"
        , drill "Iam.serviceAccount" Iam.serviceAccountPresence "ERROR: (gcloud.iam.service-accounts.describe) NOT_FOUND: Unknown service account\n"
        , drill "Iam.customRole" Iam.rolePresence "ERROR: (gcloud.iam.roles.describe) NOT_FOUND: The role named projects/p/roles/r was not found.\n"
        ]
  where
    transient = "ERROR: (gcloud) There was a problem refreshing your current auth tokens: Connection reset by peer\n"
    succeeded :: Either SomeException () -> Bool
    succeeded = either (const False) (const True)
    drill name presence notFound =
        [ testCase (name <> ": not found is absent, any other failure undetermined") $ do
            assertEqual "present" Core.Present (presence ExitSuccess "")
            assertEqual "not found" Core.Absent (presence (ExitFailure 1) notFound)
            assertBool "transient" (case presence (ExitFailure 1) transient of Core.Undetermined _ -> True; _ -> False)
            assertBool "no stderr" (case presence (ExitFailure 1) "" of Core.Undetermined _ -> True; _ -> False)
        , testCase (name <> ": up over a transient describe, then ALREADY_EXISTS, creates once and settles") $ do
            describes <- newIORef [(ExitFailure 1, transient), (ExitFailure 1, notFound), (ExitSuccess, "")]
            creates <- newIORef (0 :: Int)
            let ask = atomicModifyIORef' describes (\xs -> case xs of (x : rest) -> (rest, uncurry presence x); [] -> ([], Core.Present))
                create = modifyIORef' creates (+ 1) >> ioError (userError "ALREADY_EXISTS")
            outcome <- try (Core.ensurePresent 3 0 ask create)
            n <- readIORef creates
            assertBool "settled as present" (succeeded outcome)
            assertEqual "created once, only after not found" 1 n
        , testCase (name <> ": up never creates over describes that cannot tell") $ do
            creates <- newIORef (0 :: Int)
            outcome <- try (Core.ensurePresent 3 0 (pure (presence (ExitFailure 1) transient)) (modifyIORef' creates (+ 1)))
            n <- readIORef creates
            assertBool "fails" (not (succeeded outcome))
            assertEqual "no create" 0 n
        , testCase (name <> ": down deletes when present, skips when not found, fails when it cannot tell") $ do
            deletes <- newIORef (0 :: Int)
            let del = modifyIORef' deletes (+ 1)
            Core.downUnlessAbsent (pure (presence ExitSuccess "")) del
            Core.downUnlessAbsent (pure (presence (ExitFailure 1) notFound)) del
            undetermined <- try (Core.downUnlessAbsent (pure (presence (ExitFailure 1) transient)) del)
            n <- readIORef deletes
            assertEqual "one delete" 1 n
            assertBool "loud" (not (succeeded undetermined))
        ]

lbBackendTests :: [TestTree]
lbBackendTests =
    [ testCase "a proxy-only subnet is created ACTIVE, with its purpose" $ do
        let args = processArgs (prepare Compute.computeCommand (Compute.SubnetsCreate proxySubnet))
        assertBool (show args) (["--purpose", "REGIONAL_MANAGED_PROXY"] `isSubsequenceOf` args)
        assertBool (show args) (["--role", "ACTIVE"] `isSubsequenceOf` args)
        assertBool (show args) (["--range", "192.168.100.0/24"] `isSubsequenceOf` args)
    , testCase "an ordinary subnet is not given a role" $ do
        let args = processArgs (prepare Compute.computeCommand (Compute.SubnetsCreate proxySubnet{Compute.subnetPurpose = Compute.PrivateSubnet}))
        assertBool (show args) (not ("--role" `elem` args))
    , testCase "a subnet of the wrong purpose is not the subnet that was asked for" $ do
        assertEqual "" Success (Compute.interpretSubnetDescribe "s" "REGIONAL_MANAGED_PROXY" ExitSuccess "" "REGIONAL_MANAGED_PROXY")
        assertBool "a plain subnet under that name" (isFailure (Compute.interpretSubnetDescribe "s" "REGIONAL_MANAGED_PROXY" ExitSuccess "" "PRIVATE"))
        assertBool "absent" (isFailure (Compute.interpretSubnetDescribe "s" "REGIONAL_MANAGED_PROXY" (ExitFailure 1) computeNotFound ""))
    , testCase "gcloud leaving an ordinary subnet's purpose empty still satisfies PRIVATE" $
        assertEqual "" Success (Compute.interpretSubnetDescribe "s" "PRIVATE" ExitSuccess "" "")
    , testCase "a describe that failed for a reason of its own is Unknown, not absent" $ do
        -- buckette v13: a proxy-only subnet that existed was created again
        assertEqual "subnet" Unknown (Compute.interpretSubnetDescribe "s" "REGIONAL_MANAGED_PROXY" (ExitFailure 1) transientError "")
        assertEqual "firewall rule" Unknown (Compute.interpretFirewallDescribe "fw" (ExitFailure 1) transientError)
        assertEqual "instance group" Unknown (Compute.interpretInstanceGroupDescribe "ig" (ExitFailure 1) transientError)
        assertEqual "membership" Unknown (Compute.interpretGroupMembership "web" (ExitFailure 1, "", transientError))
        assertEqual "no stderr at all" Unknown (Compute.interpretFirewallDescribe "fw" (ExitFailure 1) "")
    , testCase "only GCP saying not found is absent" $ do
        assertBool "firewall rule" (isFailure (Compute.interpretFirewallDescribe "fw" (ExitFailure 1) computeNotFound))
        assertBool "instance group" (isFailure (Compute.interpretInstanceGroupDescribe "ig" (ExitFailure 1) computeNotFound))
        assertBool "the NOT_FOUND status" (isFailure (Compute.interpretFirewallDescribe "fw" (ExitFailure 1) "ERROR: (gcloud) NOT_FOUND: no such thing"))
        assertBool "the notFound reason" (isFailure (Compute.interpretFirewallDescribe "fw" (ExitFailure 1) "{\"reason\": \"notFound\"}"))
        assertEqual "present" Success (Compute.interpretFirewallDescribe "fw" ExitSuccess "")
        assertEqual "present" Success (Compute.interpretInstanceGroupDescribe "ig" ExitSuccess "")
    , testCase "ensurePresent creates only on absent" $ do
        let run answers = do
                ref <- newIORef answers
                created <- newIORef (0 :: Int)
                let ask = atomicModifyIORef' ref (\xs -> case xs of (x : rest) -> (rest, x); [] -> ([], Core.Present))
                outcome <- try (Core.ensurePresent 3 0 ask (modifyIORef' created (+ 1)))
                n <- readIORef created
                pure (either (\(_ :: SomeException) -> False) (const True) outcome, n)
        r1 <- run [Core.Present]
        assertEqual "present: nothing to do" (True, 0) r1
        r2 <- run [Core.Absent]
        assertEqual "absent: created once" (True, 1) r2
        r3 <- run [Core.Undetermined "5xx", Core.Undetermined "5xx", Core.Present]
        assertEqual "asks again, never creates over it" (True, 0) r3
        r4 <- run (replicate 3 (Core.Undetermined "5xx"))
        assertEqual "could never tell: fails, created nothing" (False, 0) r4
    , testCase "ensurePresent settles a failed create by asking again" $ do
        asks <- newIORef [Core.Absent, Core.Present]
        creates <- newIORef (0 :: Int)
        let ask = atomicModifyIORef' asks (\xs -> case xs of (x : rest) -> (rest, x); [] -> ([], Core.Absent))
            create = modifyIORef' creates (+ 1) >> ioError (userError "already exists")
        outcome <- try (Core.ensurePresent 1 0 ask create)
        n <- readIORef creates
        assertBool "already exists, then present: fine" (either (\(_ :: SomeException) -> False) (const True) outcome)
        assertEqual "one create" 1 n
        -- a create that keeps failing while the resource stays absent still fails
        stillAbsent <- try (Core.ensurePresent 2 0 (pure Core.Absent) (ioError (userError "boom")))
        assertBool "fails after its attempts" (either (\(_ :: SomeException) -> True) (const False) stillAbsent)
    , testCase "downUnlessAbsent deletes when present, skips when absent, fails when it cannot tell" $ do
        deleted <- newIORef (0 :: Int)
        let del = modifyIORef' deleted (+ 1)
        Core.downUnlessAbsent (pure Core.Present) del
        Core.downUnlessAbsent (pure Core.Absent) del
        undetermined <- try (Core.downUnlessAbsent (pure (Core.Undetermined "exit 1")) del)
        n <- readIORef deleted
        assertEqual "one delete" 1 n
        assertBool "loud" (either (\(_ :: SomeException) -> True) (const False) undetermined)
    , testCase "the instance group is unmanaged and zonal" $ do
        let args = processArgs (prepare Compute.computeCommand (Compute.InstanceGroupsCreate group))
        assertBool (show args) (["instance-groups", "unmanaged", "create", "ig"] `isSubsequenceOf` args)
        assertBool (show args) (["--zone", "europe-west1-b"] `isSubsequenceOf` args)
    , testCase "membership is read off the listing's last path segment" $ do
        let listing = "https://www.googleapis.com/compute/v1/projects/p/zones/europe-west1-b/instances/web\n"
        assertEqual "" Success (Compute.interpretGroupMembership "web" (ExitSuccess, listing, ""))
        -- the whole reason not to use a substring match
        assertBool "a longer name containing this one" (isFailure (Compute.interpretGroupMembership "web" (ExitSuccess, "projects/p/zones/z/instances/web-canary\n", "")))
        assertBool "empty listing" (isFailure (Compute.interpretGroupMembership "web" (ExitSuccess, "", "")))
        assertBool "the group was not found" (isFailure (Compute.interpretGroupMembership "web" (ExitFailure 1, "", computeNotFound)))
        assertEqual "listing failed otherwise" Unknown (Compute.interpretGroupMembership "web" (ExitFailure 1, "", ""))
    ]
  where
    proxySubnet =
        Compute.Subnet
            { Compute.subnetName = "proxy"
            , Compute.subnetProject = Core.Project "p"
            , Compute.subnetRegion = Core.Region "europe-west1"
            , Compute.subnetNetwork = "default"
            , Compute.subnetRange = "192.168.100.0/24"
            , Compute.subnetPurpose = Compute.RegionalManagedProxy
            }
    group = Compute.InstanceGroup "ig" (Core.Project "p") (Core.Zone "europe-west1-b")
    -- the shape gcloud prints for a Compute 404 (written from gcloud's
    -- message format, not captured from a run against GCP)
    computeNotFound = "ERROR: (gcloud.compute.firewall-rules.describe) Could not fetch resource:\n - The resource 'projects/p/global/firewalls/fw' was not found\n"
    transientError = "ERROR: (gcloud.compute.networks.subnets.describe) There was a problem refreshing your current auth tokens: Connection reset by peer\n"

-------------------------------------------------------------------------------

{- | 'Compute.firewallRule' compares an existing rule with its declaration
(feature 959a5bb2). The describe JSON here is written from the Compute API's
@Firewall@ resource shape (@allowed[].IPProtocol@, @allowed[].ports@,
@sourceRanges@, @targetTags@, @network@ as a URL, @direction@), not captured
from gcloud.
-}
firewallDriftTests :: [TestTree]
firewallDriftTests =
    [ testCase "the --allow syntax is a set: order, repetition and 80-80 do not count" $ do
        assertEqual "" (Compute.parseFirewallAllow "tcp:80,tcp:22") (Compute.parseFirewallAllow " tcp:22 , tcp:80-80,tcp:22")
        assertEqual "" (Set.fromList [("tcp", Nothing), ("udp", Just "53"), ("icmp", Nothing)]) (Compute.parseFirewallAllow "tcp,udp:53,icmp")
        assertEqual "" "tcp:22,tcp:8000-8100" (Compute.renderFirewallPermits (Compute.parseFirewallAllow "tcp:8000-8100,tcp:22"))
    , testCase "a rule as declared is in place" $
        assertEqual "" Success (check (rule [allow "tcp" ["22", "443"]] ["203.0.113.0/24"] ["web"]))
    , testCase "ports grouped differently by GCP are the same rule" $
        assertEqual "" Success (check (rule [allow "tcp" ["443"], allow "tcp" ["22"]] ["203.0.113.0/24"] ["web"]))
    , testCase "a port added to the declaration is a Failure naming both, and up updates" $ do
        let live = rule [allow "tcp" ["22"]] ["203.0.113.0/24"] ["web"]
        assertEqual "" (Failure "firewall rule web-in allows tcp:22 where tcp:22,tcp:443 is declared") (check live)
        assertEqual "" (Right Compute.FirewallUpdateStep) (plan live)
    , testCase "a port removed from the declaration is noticed too" $ do
        let live = rule [allow "tcp" ["22", "443", "8080"]] ["203.0.113.0/24"] ["web"]
        assertBool "" (isFailure (check live))
        assertEqual "" (Right Compute.FirewallUpdateStep) (plan live)
    , testCase "a protocol allowed on every port is not the same as one port" $
        assertBool "" (isFailure (check (rule [allow "tcp" []] ["203.0.113.0/24"] ["web"])))
    , testCase "source ranges and target tags are compared as sets" $ do
        assertEqual "order" Success (check (rule [allow "tcp" ["22", "443"]] ["203.0.113.0/24"] ["web"]))
        assertBool "a wider range" (isFailure (check (rule [allow "tcp" ["22", "443"]] ["0.0.0.0/0"] ["web"])))
        assertBool "another tag" (isFailure (check (rule [allow "tcp" ["22", "443"]] ["203.0.113.0/24"] ["web", "db"])))
        assertBool "no tag at all (every instance)" (isFailure (check (ruleWithout "targetTags" [allow "tcp" ["22", "443"]] ["203.0.113.0/24"])))
        assertEqual "update" (Right Compute.FirewallUpdateStep) (plan (rule [allow "tcp" ["22", "443"]] ["0.0.0.0/0"] ["web"]))
    , testCase "no declared source range: ranges are not compared" $
        assertEqual "" Success (Compute.interpretFirewallRule fw{Compute.firewallSourceRanges = []} ExitSuccess (rule [allow "tcp" ["22", "443"]] ["0.0.0.0/0"] ["web"]) "")
    , testCase "another network, an egress rule or a deny rule is refused, never updated" $ do
        let onOther = withField "network" (String "https://www.googleapis.com/compute/v1/projects/p/global/networks/other") (rule [allow "tcp" ["22", "443"]] ["203.0.113.0/24"] ["web"])
            egress = withField "direction" (String "EGRESS") (rule [allow "tcp" ["22", "443"]] ["203.0.113.0/24"] ["web"])
            deny = withField "denied" (toJSONList [allowValue "tcp" ["22"]]) (ruleWithout "allowed" [] ["203.0.113.0/24"])
        assertEqual "network" (Failure "firewall rule web-in is on network other where default is declared") (check onOther)
        assertBool "egress" (isFailure (check egress))
        assertBool "deny" (isFailure (check deny))
        mapM_ (\live -> assertBool "throws" (either (const True) (const False) (plan live))) [onOther, egress, deny]
    , testCase "a rule as declared needs no update" $
        assertEqual "" (Right Compute.FirewallInPlace) (plan (rule [allow "tcp" ["22", "443"]] ["203.0.113.0/24"] ["web"]))
    , testCase "absent, undetermined and unreadable keep their meaning" $ do
        let notFound = "ERROR: (gcloud.compute.firewall-rules.describe) Could not fetch resource:\n - The resource 'projects/p/global/firewalls/web-in' was not found\n"
        assertBool "absent" (isFailure (Compute.interpretFirewallRule fw (ExitFailure 1) "" notFound))
        assertEqual "a 5xx" Unknown (Compute.interpretFirewallRule fw (ExitFailure 1) "" "ERROR: (gcloud) backendError\n")
        assertEqual "not JSON" Unknown (Compute.interpretFirewallRule fw ExitSuccess "name: web-in\n" "")
        assertEqual "a port that is not a string" Unknown (Compute.interpretFirewallRule fw ExitSuccess "{\"allowed\":[{\"IPProtocol\":\"tcp\",\"ports\":[22]}]}" "")
        assertBool "up throws on unreadable" (either (const True) (const False) (Compute.planFirewallUp fw ExitSuccess "[]" ""))
        assertBool "up throws on a failed read" (either (const True) (const False) (Compute.planFirewallUp fw (ExitFailure 1) "" "ERROR: (gcloud) backendError\n"))
    , testCase "the describe asks for JSON, the update sets every compared field" $ do
        assertEqual
            "describe"
            ["compute", "firewall-rules", "describe", "web-in", "--format=json", "--project", "p", "--quiet"]
            (processArgs (prepare Compute.computeCommand (Compute.FirewallDescribe fw)))
        assertEqual
            "update"
            ["compute", "firewall-rules", "update", "web-in", "--allow", "tcp:443,tcp:22", "--project", "p", "--source-ranges", "203.0.113.0/24", "--target-tags=web", "--quiet"]
            (processArgs (prepare Compute.computeCommand (Compute.FirewallUpdate fw)))
        assertEqual
            "no ranges, no tags: ranges untouched, tags cleared"
            ["compute", "firewall-rules", "update", "web-in", "--allow", "tcp:443,tcp:22", "--project", "p", "--target-tags=", "--quiet"]
            (processArgs (prepare Compute.computeCommand (Compute.FirewallUpdate fw{Compute.firewallSourceRanges = [], Compute.firewallTargetTags = []})))
    , testCase "the node renders what it rendered before" $ do
        let node = only (Compute.firewallRule silent ignoreTrack fw)
        assertEqual "help" "allows tcp:443,tcp:22 to web" node.extension.help
        assertEqual "notes" [] node.extension.notes
        assertEqual "ref" (mkRef "gcp-firewall-rule" ("p" :: Text.Text, "web-in" :: Text.Text)) node.extension.ref
        assertEqual "create argv unchanged" createArgv (processArgs (prepare Compute.computeCommand (Compute.FirewallCreate fw)))
    , testCase "a description marker: created with it, a rule without it is refused, down deletes only a marked rule" $ do
        let owned = fw{Compute.firewallOwner = Just "salmon:test:web"}
            live = rule [allow "tcp" ["22", "443"]] ["203.0.113.0/24"] ["web"]
            marked = withField "description" (String "salmon:test:web") live
            node = only (Compute.firewallRule silent ignoreTrack owned)
        assertEqual "create argv" (init createArgv <> ["--description", "salmon:test:web", "--quiet"]) (processArgs (prepare Compute.computeCommand (Compute.FirewallCreate owned)))
        assertEqual "update argv leaves the description alone" (processArgs (prepare Compute.computeCommand (Compute.FirewallUpdate fw))) (processArgs (prepare Compute.computeCommand (Compute.FirewallUpdate owned)))
        assertEqual "marked rule is in place" Success (Compute.interpretFirewallRule owned ExitSuccess marked "")
        assertBool "unmarked rule is a Failure" (isFailure (Compute.interpretFirewallRule owned ExitSuccess live ""))
        assertBool "unmarked rule: up throws" (either (const True) (const False) (Compute.planFirewallUp owned ExitSuccess live ""))
        assertEqual "without a marker, the description is not compared" Success (Compute.interpretFirewallRule fw ExitSuccess (withField "description" (String "anything") live) "")
        assertEqual "ours" Compute.OwnedOurs (Compute.interpretFirewallOwnership "salmon:test:web" ExitSuccess marked "")
        assertEqual "foreign" Compute.OwnedForeign (Compute.interpretFirewallOwnership "salmon:test:web" ExitSuccess live "")
        assertEqual "empty description is none" Compute.OwnedForeign (Compute.interpretFirewallOwnership "salmon:test:web" ExitSuccess (withField "description" (String "") live) "")
        assertEqual "absent" Compute.OwnedAbsent (Compute.interpretFirewallOwnership "salmon:test:web" (ExitFailure 1) "" "ERROR: (gcloud.compute.firewall-rules.describe) Could not fetch resource:\n - The resource 'projects/p/global/firewalls/web-in' was not found\n")
        assertBool "unreadable" (case Compute.interpretFirewallOwnership "salmon:test:web" ExitSuccess "name: web-in\n" "" of Compute.OwnedUndetermined _ -> True; _ -> False)
        assertEqual "notes say so" ["owned through the description salmon:test:web: a rule of this name without it is neither updated nor deleted"] node.extension.notes
        assertEqual "ref unchanged" (mkRef "gcp-firewall-rule" ("p" :: Text.Text, "web-in" :: Text.Text)) node.extension.ref
        assertEqual "firewallRuleRef is the node's ref" node.extension.ref (Compute.firewallRuleRef owned)
    , testProperty "a rule printed from the declaration is in place, in any order" $
        forAll (listOf1 (elements ["22", "80", "443", "8000-8100", "53"])) $ \ports ->
            forAll (listOf (elements ["a", "b", "c"])) $ \tags ->
                let decl = fw{Compute.firewallAllow = Text.intercalate "," (map ("tcp:" <>) ports), Compute.firewallTargetTags = tags}
                    live = rule [allow "tcp" (reverse (nub ports))] ["203.0.113.0/24"] (reverse (nub tags))
                 in Compute.interpretFirewallRule decl ExitSuccess live "" === Success
    , testProperty "one port more or less on either side is a Failure and an update" $
        forAll (listOf (elements ["22", "80", "443"])) $ \ports ->
            forAll (elements ["9000", "9001"]) $ \extra ->
                let decl = fw{Compute.firewallAllow = Text.intercalate "," (map ("tcp:" <>) ("1" : ports))}
                    live = rule [allow "tcp" ("1" : extra : ports)] ["203.0.113.0/24"] ["web"]
                 in isFailure (Compute.interpretFirewallRule decl ExitSuccess live "")
                        .&&. Compute.planFirewallUp decl ExitSuccess live "" === Right Compute.FirewallUpdateStep
    ]
  where
    fw =
        Compute.FirewallRule
            { Compute.firewallName = "web-in"
            , Compute.firewallProject = Core.Project "p"
            , Compute.firewallNetwork = "default"
            , Compute.firewallAllow = "tcp:443,tcp:22"
            , Compute.firewallSourceRanges = ["203.0.113.0/24"]
            , Compute.firewallTargetTags = ["web"]
            , Compute.firewallOwner = Nothing
            }
    createArgv =
        [ "compute", "firewall-rules", "create", "web-in"
        , "--network", "default", "--allow", "tcp:443,tcp:22"
        , "--source-ranges", "203.0.113.0/24", "--project", "p"
        , "--target-tags", "web"
        , "--quiet"
        ]
    check live = Compute.interpretFirewallRule fw ExitSuccess live ""
    plan live = Compute.planFirewallUp fw ExitSuccess live ""
    allow proto ports = (proto, ports)
    allowValue :: Text.Text -> [Text.Text] -> Value
    allowValue proto ports = object (["IPProtocol" .= proto] <> ["ports" .= ports | not (null ports)])
    ruleValue allowed ranges tags =
        KeyMap.fromList
            [ ("name", String "web-in")
            , ("network", String "https://www.googleapis.com/compute/v1/projects/p/global/networks/default")
            , ("direction", String "INGRESS")
            , ("priority", Number 1000)
            , ("allowed", toJSONList [allowValue p ps | (p, ps) <- allowed])
            , ("sourceRanges", toJSONList (map String ranges))
            , ("targetTags", toJSONList (map String tags))
            ]
    rule allowed ranges tags = LByteString.toStrict (encode (Object (ruleValue allowed ranges tags)))
    ruleWithout field allowed ranges = LByteString.toStrict (encode (Object (KeyMap.delete (Key.fromText field) (ruleValue allowed ranges []))))
    withField field v bs = case decodeStrict bs of
        Just (Object o) -> LByteString.toStrict (encode (Object (KeyMap.insert (Key.fromText field) v o)))
        _ -> bs
    only o = case Map.elems (Dag.dagNodes (Dag.foldDag Dag.sameRepresentative (evalDeps o))) of
        [act] -> act
        acts -> error ("expected one node, got " <> show (length acts))

-------------------------------------------------------------------------------

instanceOwnerTests :: [TestTree]
instanceOwnerTests =
    [ testCase "no owner renders what it rendered before; an owner adds --labels and a note, nothing else" $ do
        let plain = processArgs (prepare Compute.computeCommand (Compute.InstancesCreate inst))
            labelled = processArgs (prepare Compute.computeCommand (Compute.InstancesCreate owned))
        assertBool "no --labels by default" ("--labels" `notElem` plain)
        assertEqual "the label before --quiet" (init plain <> ["--labels", "salmon-tunnel=tun", "--quiet"]) labelled
        assertEqual "delete argv unchanged" (processArgs (prepare Compute.computeCommand (Compute.InstancesDelete inst))) (processArgs (prepare Compute.computeCommand (Compute.InstancesDelete owned)))
        assertEqual
            "the labels describe"
            ["compute", "instances", "describe", "vm", "--format=json(labels)", "--zone", "europe-west1-b", "--project", "p", "--quiet"]
            (processArgs (prepare Compute.computeCommand (Compute.InstancesDescribeLabels owned)))
        let plainNode = only (Compute.gceInstance silent ignoreTrack inst)
            ownedNode = only (Compute.gceInstance silent ignoreTrack owned)
        assertEqual "no notes by default" [] plainNode.extension.notes
        assertEqual "same ref" plainNode.extension.ref ownedNode.extension.ref
        assertEqual "instanceRef is the node's ref" plainNode.extension.ref (Compute.instanceRef inst)
        assertEqual "the note" ["owned through the label salmon-tunnel=tun: an instance of this name without it is neither managed nor deleted"] ownedNode.extension.notes
    , testCase "whose an instance is, from describe --format=json(labels)" $ do
        let label = Core.OwnerLabel "salmon-tunnel" "tun"
        assertEqual "ours" Compute.OwnedOurs (Compute.interpretInstanceOwnership label ExitSuccess "{\"labels\": {\"salmon-tunnel\": \"tun\", \"env\": \"x\"}}" "")
        assertEqual "another value" Compute.OwnedForeign (Compute.interpretInstanceOwnership label ExitSuccess "{\"labels\": {\"salmon-tunnel\": \"tun2\"}}" "")
        assertEqual "no labels" Compute.OwnedForeign (Compute.interpretInstanceOwnership label ExitSuccess "{}" "")
        assertEqual "absent" Compute.OwnedAbsent (Compute.interpretInstanceOwnership label (ExitFailure 1) "" "ERROR: (gcloud.compute.instances.describe) Could not fetch resource:\n - The resource 'projects/p/zones/z/instances/vm' was not found\n")
        assertBool "a failed describe" (case Compute.interpretInstanceOwnership label (ExitFailure 1) "" "ERROR: (gcloud) backendError\n" of Compute.OwnedUndetermined _ -> True; _ -> False)
        assertBool "not JSON" (case Compute.interpretInstanceOwnership label ExitSuccess "labels: x\n" "" of Compute.OwnedUndetermined _ -> True; _ -> False)
    ]
  where
    inst =
        Compute.Instance
            { Compute.instanceName = "vm"
            , Compute.instancePower = Compute.PoweredOn
            , Compute.instanceProject = Core.Project "p"
            , Compute.instanceZone = Core.Zone "europe-west1-b"
            , Compute.instanceMachineType = Compute.E2Medium
            , Compute.instanceBootDisk = Compute.BootDisk 10 Nothing (Just "debian-12") (Just "debian-cloud")
            , Compute.instanceNetwork = "default"
            , Compute.instanceSubnet = "default"
            , Compute.instanceServiceAccount = Nothing
            , Compute.instanceMetadata = Map.empty
            , Compute.instanceMetadataFiles = Map.empty
            , Compute.instanceExternalAddress = Compute.EphemeralExternal
            , Compute.instanceInternalAddress = Compute.EphemeralInternal
            , Compute.instanceTags = []
            , Compute.instanceScopes = Compute.DefaultScopes
            , Compute.instanceScopeChange = Compute.RefuseScopeChange
            , Compute.instanceMachineTypeChange = Compute.RefuseMachineTypeChange
            , Compute.instanceRunLimit = Compute.NoRunLimit
            , Compute.instanceOwner = Nothing
            , Compute.instanceGpu = Compute.NoGpu
            , Compute.instanceTermination = Compute.defaultTermination
            }
    owned = inst{Compute.instanceOwner = Just (Core.OwnerLabel "salmon-tunnel" "tun")}
    only o = case Map.elems (Dag.dagNodes (Dag.foldDag Dag.sameRepresentative (evalDeps o))) of
        [act] -> act
        acts -> error ("expected one node, got " <> show (length acts))

lbTests :: [TestTree]
lbTests =
    [ testCase "describe succeeding means the url map exists" $
        assertEqual "" Success (LoadBalancing.interpretLbDescribe ExitSuccess)
    , testCase "describe failing means the load balancer is absent" $
        assertBool "" (isFailure (LoadBalancing.interpretLbDescribe (ExitFailure 1)))
    , testCase "a complete, healthy balancer is Success" $
        assertEqual "" Success (LoadBalancing.interpretLbCheck ExitSuccess "HEALTH backend HEALTHY\nHEALTH backend HEALTHY\n")
    , testCase "no health lines (Cloud Run NEG) and nothing missing is Success" $
        assertEqual "" Success (LoadBalancing.interpretLbCheck ExitSuccess "")
    , testCase "a missing sub-resource is a Failure naming it" $ do
        let v = LoadBalancing.interpretLbCheck ExitSuccess "MISSING url-maps x-url-map\nHEALTH backend HEALTHY\n"
        assertBool "" (isFailure v)
        case v of
            Failure t -> assertBool "names it" ("url-maps x-url-map" `isInfixOf` Text.unpack t)
            _ -> pure ()
    , testCase "unhealthy backends (the post-up window) are Unknown, not Failure" $
        assertEqual "" Unknown (LoadBalancing.interpretLbCheck ExitSuccess "HEALTH backend HEALTHY\nHEALTH backend UNHEALTHY\n")
    , testCase "missing outranks unhealthy" $
        assertBool "" (isFailure (LoadBalancing.interpretLbCheck ExitSuccess "MISSING backend neg x\nHEALTH backend UNHEALTHY\n"))
    , testCase "a broken check script is a Failure" $
        assertBool "" (isFailure (LoadBalancing.interpretLbCheck (ExitFailure 2) ""))
    , testCase "the balancer's address is read off its forwarding rule" $
        assertEqual
            ""
            ["compute", "forwarding-rules", "describe", "x-fw", "--format", "value(IPAddress)", "--region", "europe-west1", "--project", "my-project", "--quiet"]
            (processArgs (prepare LoadBalancing.loadBalancingCommand (LoadBalancing.LbAddressDescribe (alb {LoadBalancing.albName = "x", LoadBalancing.albProject = Core.Project "my-project", LoadBalancing.albRegion = Core.Region "europe-west1"}))))
    , testCase "check script describes every sub-resource and asks for health" $ do
        let sc = Text.unpack (LoadBalancing.renderLbCheckScript alb)
        mapM_ (\w -> assertBool w (w `isInfixOf` sc)) ["url-maps describe", "target-http-proxies describe", "forwarding-rules describe", "get-health", "health-checks describe"]
    , testCase "shellQuote neutralizes a value that would otherwise break out of quoting" $ do
        assertEqual "no special characters" "'tenant-1'" (LoadBalancing.shellQuote "tenant-1")
        assertEqual
            "an embedded single quote and shell metacharacters stay inside the quoting"
            "'tenant'\\''; rm -rf / #'"
            (LoadBalancing.shellQuote "tenant'; rm -rf / #")
    , testCase "create/delete run the script with bash, not as a gcloud subcommand" $ do
        assertBool "create" (isBash (prepare LoadBalancing.loadBalancingCommand (LoadBalancing.LbCreate alb)))
        assertBool "delete" (isBash (prepare LoadBalancing.loadBalancingCommand (LoadBalancing.LbDelete alb)))
    , testCase "--quiet stays among gcloud's own flags, before a --" $
        assertEqual "" ["compute", "ssh", "vm", "--quiet", "--", "rm", "--quiet"] (Core.quietly ["compute", "ssh", "vm", "--", "rm", "--quiet"])
    , testCase "a script of gcloud calls turns prompts off before its first call" $
        -- these calls do not go through gcloudProc, where the others get --quiet
        mapM_
            ( \cmd -> case processArgs (prepare LoadBalancing.loadBalancingCommand cmd) of
                ["-c", sc] -> assertEqual (take 60 sc) (Text.unpack Core.disablePromptsLine) (takeWhile (/= '\n') sc)
                other -> assertBool (show other) False
            )
            ( [LoadBalancing.LbCreate alb, LoadBalancing.LbCheck alb, LoadBalancing.LbHealth alb, LoadBalancing.LbDelete alb]
                <> concat
                    [ [LoadBalancing.LbPartUp alb p, LoadBalancing.LbPartCheck alb p, LoadBalancing.LbPartDown alb p]
                    | p <- LoadBalancing.lbParts alb
                    ]
            )
    , testCase "scripts never swallow failures with || true" $ do
        let scripts = concatMap (processArgs . prepare LoadBalancing.loadBalancingCommand) [LoadBalancing.LbCreate alb, LoadBalancing.LbDelete alb]
        assertBool "" (not (any ("|| true" `isInfixOf`) scripts))
    , testCase "a zonal instance group is addressed by zone, not by the balancer's region" $ do
        -- The bug this pins: every gcloud call naming the group used to get
        -- the balancer's --region, which an unmanaged (zonal) group rejects
        -- outright -- so the one backend kind made of VMs salmon declared
        -- could never be attached at all.
        assertBool script ("--instance-group-zone='europe-west1-b'" `isInfixOf` script)
        assertBool script (not ("--instance-group-region" `isInfixOf` script))
        assertBool script ("set-named-ports 'ig' --project=\"$PROJECT\" --zone='europe-west1-b'" `isInfixOf` script)
    , testCase "exists() is a bare predicate, so each caller says where its resource lives" $ do
        -- It used to append --project/--region to whatever it was handed,
        -- which silently made every describe a regional one.
        assertBool script ("exists() { \"$@\" >/dev/null 2>&1; }" `isInfixOf` script)
        assertBool script ("exists gcloud compute url-maps describe 'web-url-map' --project=\"$PROJECT\" --region=\"$REGION\"" `isInfixOf` script)
    , testCase "a regional instance group keeps the regional flag" $ do
        let regionalScript = createScript alb{LoadBalancing.albBackends = [LoadBalancing.InstanceGroupBackend "ig" (LoadBalancing.InstanceGroupRegion "europe-west1") [8080]]}
        assertBool regionalScript ("--instance-group-region='europe-west1'" `isInfixOf` regionalScript)
    , testCase "rendered scripts parse as bash" $ do
        let scripts = [s' | cmd <- [LoadBalancing.LbCreate alb, LoadBalancing.LbCheck alb, LoadBalancing.LbDelete alb], (_ : s' : _) <- [processArgs (prepare LoadBalancing.loadBalancingCommand cmd)]]
        mapM_
            ( \script -> do
                (code, _, err) <- readProcessWithExitCode "bash" ["-n", "-c", script] ""
                assertEqual err ExitSuccess code
            )
            scripts
    , testCase "a plain balancer renders none of the HTTPS, rule or timeout steps" $ do
        -- of its resources: the leftovers part asks after certificates and
        -- proxies whatever is declared, since it looks for what used to be
        mapM_
            (\w -> assertBool (w <> "\n" <> resourceLines alb) (not (w `isInfixOf` resourceLines alb)))
            ["target-https-proxies", "certificate-manager", "addresses", "--address", "--timeout", "ssl-certificates"]
        -- the one import is behind a look at the map: only over one that has host rules
        assertEqual "" 1 (length [() | l <- lines script, "url-maps import" `isInfixOf` l])
        assertBool script (all ("if [ -n \"$ruled\" ]; then " `isPrefixOf`) [l | l <- lines script, "url-maps import" `isInfixOf` l])
        assertBool script ("gcloud compute url-maps create 'web-url-map' --project=\"$PROJECT\" --region=\"$REGION\" --default-service='web-backend'" `isInfixOf` script)
    , testCase "a managed certificate is an authorization per domain, a certificate over them, an HTTPS proxy and a :443 rule" $ do
        let sc = createScript full
        mapM_
            (\w -> assertBool (w <> "\n" <> sc) (w `isInfixOf` sc))
            [ "gcloud certificate-manager dns-authorizations create 'web-cert-app-example-org' --project=\"$PROJECT\" --location=\"$REGION\" --domain='app.example.org' --type=PER_PROJECT_RECORD"
            , "gcloud certificate-manager dns-authorizations create 'web-cert-api-example-org'"
            , "gcloud certificate-manager certificates create 'web-cert' --project=\"$PROJECT\" --location=\"$REGION\" --domains='app.example.org,api.example.org' --dns-authorizations='web-cert-app-example-org,web-cert-api-example-org'"
            , "gcloud compute target-https-proxies create 'web-https-proxy' --project=\"$PROJECT\" --region=\"$REGION\" --url-map='web-url-map' --url-map-region=\"$REGION\" --certificate-manager-certificates='web-cert'"
            , "--target-https-proxy='web-https-proxy' --target-https-proxy-region=\"$REGION\" --ports=443"
            , "gcloud compute addresses create 'web-ip' --project=\"$PROJECT\" --region=\"$REGION\""
            ]
    , testCase "with HTTPS both forwarding rules sit on the one reserved address" $ do
        let rules = [l | l <- lines (createScript full), "forwarding-rules create" `isInfixOf` l]
        assertEqual "" 2 (length rules)
        mapM_ (\l -> assertBool l ("--address='web-ip' --address-region=\"$REGION\"" `isInfixOf` l)) rules
    , testCase "the certificate exists before the proxy that names it, the address before the rules" $ do
        let sc = createScript full
        assertBool sc (["certificates create", "target-https-proxies create", "forwarding-rules create"] `inOrder` sc)
        assertBool sc (["addresses create", "forwarding-rules create"] `inOrder` sc)
        assertBool sc (["backend-services create 'web-slow-backend'", "url-maps import"] `inOrder` sc)
    , testCase "a certificate somebody else made is named by --ssl-certificates, and not created or deleted" $ do
        let own = full{LoadBalancing.albCertificates = [LoadBalancing.ComputeCertificate "own"]}
        let sc = createScript own
        assertBool sc ("--ssl-certificates='own' --ssl-certificates-region=\"$REGION\"" `isInfixOf` sc)
        assertBool sc (not ("certificate-manager" `isInfixOf` resourceLines own))
        assertBool sc (not ("ssl-certificates" `isInfixOf` leftoverLines own))
        assertBool "" (not ("ssl-certificates delete" `isInfixOf` deleteScript own))
        assertBool "" ("need 'ssl-certificates own'" `isInfixOf` Text.unpack (LoadBalancing.renderLbCheckScript own))
    , testCase "host rules make the URL map an import of the whole map, every run" $ do
        let sc = createScript full
        assertBool sc ("| gcloud compute url-maps import 'web-url-map' --project=\"$PROJECT\" --region=\"$REGION\" --quiet" `isInfixOf` sc)
        assertBool sc (not ("url-maps create" `isInfixOf` sc))
        assertBool sc (not ("exists gcloud compute url-maps" `isInfixOf` sc))
    , testCase "the URL map sends each host to its service and each path rule to its own" $
        assertEqual
            ""
            ( object
                [ "name" .= ("web-url-map" :: Text.Text)
                , "defaultService" .= svcUrl "web-backend"
                , "hostRules"
                    .= [ object ["hosts" .= (["app.example.org", "www.example.org"] :: [Text.Text]), "pathMatcher" .= ("m0" :: Text.Text)]
                       , object ["hosts" .= (["api.example.org"] :: [Text.Text]), "pathMatcher" .= ("m1" :: Text.Text)]
                       ]
                , "pathMatchers"
                    .= [ object
                            [ "name" .= ("m0" :: Text.Text)
                            , "defaultService" .= svcUrl "web-backend"
                            , "pathRules" .= [object ["paths" .= (["/events/*", "/poll"] :: [Text.Text]), "service" .= svcUrl "web-slow-backend"]]
                            ]
                       , object ["name" .= ("m1" :: Text.Text), "defaultService" .= svcUrl "web-api-backend"]
                       ]
                ]
            )
            (case LoadBalancing.renderUrlMap full of Object o -> Object (KeyMap.delete "description" o); other -> other)
    , testCase "a URL map with no rule is its name and default service, and is imported only over a map that has rules" $ do
        assertEqual
            ""
            (object ["name" .= ("web-url-map" :: Text.Text), "defaultService" .= svcUrl "web-backend"])
            (LoadBalancing.renderUrlMap alb)
        assertEqual "" Nothing (LoadBalancing.urlMapStamp alb)
        assertBool script ("if [ -n \"$ruled\" ]; then printf '%s\\n' '{\"defaultService\"" `isInfixOf` script)
    , testCase "a named backend service has its own resource, NEG and backends" $ do
        let sc = createScript full
        mapM_
            (\w -> assertBool (w <> "\n" <> sc) (w `isInfixOf` sc))
            [ "gcloud compute backend-services create 'web-slow-backend'"
            , "gcloud compute backend-services add-backend 'web-slow-backend' --project=\"$PROJECT\" --region=\"$REGION\" --instance-group='ig-slow' --instance-group-zone='europe-west1-c'"
            , "gcloud compute network-endpoint-groups create 'web-api-neg'"
            , "gcloud compute backend-services add-backend 'web-api-backend' --project=\"$PROJECT\" --region=\"$REGION\" --network-endpoint-group='web-api-neg'"
            ]
    , testCase "a health check shared by two services is created once" $ do
        let creates = [l | l <- lines (createScript full), "health-checks create" `isInfixOf` l]
        assertEqual (unlines creates) 1 (length creates)
    , testCase "a timeout is set on every run, not only at creation" $ do
        let sc = createScript full
        assertBool sc ("\ngcloud compute backend-services update 'web-slow-backend' --project=\"$PROJECT\" --region=\"$REGION\" --timeout=3600\n" `isInfixOf` sc)
        assertBool sc ("\ngcloud compute backend-services update 'web-backend' --project=\"$PROJECT\" --region=\"$REGION\" --timeout=60\n" `isInfixOf` sc)
        assertBool sc (not ("update 'web-api-backend'" `isInfixOf` sc))
    , testCase "the check asks after the HTTPS pieces, the timeouts, the hosts and the certificate's state" $ do
        let sc = Text.unpack (LoadBalancing.renderLbCheckScript full)
        mapM_
            (\w -> assertBool (w <> "\n" <> sc) (w `isInfixOf` sc))
            [ "target-https-proxies describe 'web-https-proxy'"
            , "forwarding-rules describe 'web-https-fw'"
            , "addresses describe 'web-ip'"
            , "certificate-manager certificates describe 'web-cert'"
            , "certificate-manager dns-authorizations describe 'web-cert-api-example-org'"
            , "value(managed.state)"
            , "value(timeoutSec)"
            , "MISSING timeout 3600s on web-slow-backend"
            , "MISSING host-rule api.example.org"
            , "get-health 'web-slow-backend'"
            , "backend-services describe 'web-api-backend'"
            ]
    , testCase "teardown takes dependants first: rules, proxies, address, certificate, authorizations, map, backends, services, health checks" $ do
        let sc = deleteScript full
        assertBool
            sc
            ( [ "forwarding-rules delete 'web-https-fw'"
              , "forwarding-rules delete 'web-fw'"
              , "target-https-proxies delete 'web-https-proxy'"
              , "target-http-proxies delete 'web-proxy'"
              , "addresses delete 'web-ip'"
              , "certificate-manager certificates delete 'web-cert'"
              , "certificate-manager dns-authorizations delete 'web-cert-app-example-org'"
              , "url-maps delete 'web-url-map'"
              , -- a NEG still attached cannot be deleted
                "backend-services remove-backend 'web-api-backend'"
              , "network-endpoint-groups delete 'web-api-neg'"
              , "backend-services delete 'web-api-backend'"
              , "backend-services delete 'web-slow-backend'"
              , "backend-services remove-backend 'web-backend'"
              , "backend-services delete 'web-backend'"
              , "health-checks delete 'hc'"
              ]
                `inOrder` sc
            )
    , testCase "with HTTPS the balancer's address is read off the HTTPS rule" $
        assertBool "" ("web-https-fw" `elem` processArgs (prepare LoadBalancing.loadBalancingCommand (LoadBalancing.LbAddressDescribe full)))
    , testCase "an authorization's record is asked for by location, as three fields" $
        assertEqual
            ""
            ["certificate-manager", "dns-authorizations", "describe", "web-cert-app-example-org", "--format", "value(dnsResourceRecord.name,dnsResourceRecord.type,dnsResourceRecord.data)", "--location", "europe-west1", "--project", "p", "--quiet"]
            (processArgs (prepare LoadBalancing.loadBalancingCommand (LoadBalancing.LbDnsAuthorizationDescribe full "web-cert-app-example-org")))
    , testCase "the authorizations are named from the certificate and the domain" $
        assertEqual
            ""
            [("app.example.org", "web-cert-app-example-org"), ("api.example.org", "web-cert-api-example-org")]
            (LoadBalancing.dnsAuthorizations full)
    , testCase "an authorization's record is three tab-separated fields" $
        assertEqual
            ""
            (Just (LoadBalancing.DnsAuthorizationRecord "_acme-challenge_abc.app.example.org." "CNAME" "0123.4.europe-west1.authorize.certificatemanager.goog."))
            (LoadBalancing.parseDnsAuthorizationRecord "_acme-challenge_abc.app.example.org.\tCNAME\t0123.4.europe-west1.authorize.certificatemanager.goog.\n")
    , testCase "an authorization with no record yet reads as nothing" $ do
        assertEqual "" Nothing (LoadBalancing.parseDnsAuthorizationRecord "")
        assertEqual "" Nothing (LoadBalancing.parseDnsAuthorizationRecord "\t\t\n")
        assertEqual "" Nothing (LoadBalancing.parseDnsAuthorizationRecord "a\tCNAME\n")
    , testCase "a certificate still provisioning is Unknown, an active one Success, a failed one a Failure naming it" $ do
        assertEqual "" Unknown (LoadBalancing.interpretLbCheck ExitSuccess "HEALTH backend HEALTHY\nCERT web-cert PROVISIONING\n")
        assertEqual "waiting" Unknown (LoadBalancing.interpretLbCheck ExitSuccess "WAITING removal of superseded certificate web-cert-0123abcd, still served by web-https-proxy\n")
        assertBool "waiting beside missing" (isFailure (LoadBalancing.interpretLbCheck ExitSuccess "WAITING removal of a\nMISSING removal of b\n"))
        assertEqual "" Success (LoadBalancing.interpretLbCheck ExitSuccess "HEALTH backend HEALTHY\nCERT web-cert ACTIVE\n")
        case LoadBalancing.interpretLbCheck ExitSuccess "CERT web-cert FAILED\n" of
            Failure t -> assertBool (Text.unpack t) ("web-cert" `isInfixOf` Text.unpack t)
            other -> assertBool (show other) False
    , testCase "a wrong timeout or an unrouted host is a Failure" $ do
        assertBool "" (isFailure (LoadBalancing.interpretLbCheck ExitSuccess "MISSING timeout 3600s on web-slow-backend\n"))
        assertBool "" (isFailure (LoadBalancing.interpretLbCheck ExitSuccess "MISSING host-rule api.example.org\nCERT web-cert ACTIVE\n"))
    , testCase "an unhealthy named service is Unknown like the default one" $
        assertEqual "" Unknown (LoadBalancing.interpretLbCheck ExitSuccess "HEALTH backend HEALTHY\nHEALTH slow UNHEALTHY\n")
    , testCase "a sound declaration has no problems" $ do
        assertEqual "" [] (LoadBalancing.albProblems alb)
        assertEqual "" [] (LoadBalancing.albProblems full)
    , testCase "every problem of a declaration is named, not the first" $ do
        let bad =
                full
                    { LoadBalancing.albServices = full.albServices <> [LoadBalancing.BackendService "slow" [] Nothing (Just 0)]
                    , LoadBalancing.albHostRules =
                        [ LoadBalancing.HostRule ["app.example.org"] (LoadBalancing.NamedService "nope") [LoadBalancing.PathRule [] LoadBalancing.DefaultService LoadBalancing.KeepPath]
                        , LoadBalancing.HostRule ["app.example.org"] LoadBalancing.DefaultService []
                        , LoadBalancing.HostRule [] LoadBalancing.DefaultService []
                        ]
                    , LoadBalancing.albCertificates = [LoadBalancing.ManagedCertificate "c" [], LoadBalancing.ComputeCertificate "own"]
                    }
        let problems = unlines (map Text.unpack (LoadBalancing.albProblems bad))
        mapM_
            (\w -> assertBool (w <> "\n" <> problems) (w `isInfixOf` problems))
            ["declared twice: slow", "undeclared backend service: nope", "names no host", "names no path", "two rules: app.example.org", "cannot share a proxy", "c names no domain", "must be positive: 0"]
    , testCase "a domain-set certificate is named after its set: order and case do not move it, one more name does" $ do
        let name ds = LoadBalancing.certificateResource (LoadBalancing.DomainSetCertificate "web-cert" ds)
        assertEqual "" (name ["app.example.org", "api.example.org"]) (name ["API.example.org", "app.example.org", "app.example.org"])
        assertBool "" (name ["app.example.org", "api.example.org"] /= name ["app.example.org", "api.example.org", "www.example.org"])
        assertEqual "" ("web-cert-" <> LoadBalancing.domainSetTag ["app.example.org"]) (name ["app.example.org"])
        assertEqual "eight hex digits" 8 (Text.length (LoadBalancing.domainSetTag ["app.example.org"]))
        assertEqual "a managed certificate keeps its declared name" "web-cert" (LoadBalancing.certificateResource (LoadBalancing.ManagedCertificate "web-cert" ["app.example.org"]))
    , testCase "a domain-set certificate's authorizations are named after its base, so a changed set reuses them" $ do
        assertEqual "" (LoadBalancing.dnsAuthorizations full) (LoadBalancing.dnsAuthorizations rotating)
        assertEqual
            ""
            (LoadBalancing.dnsAuthorizations rotating <> [("www.example.org", "web-cert-www-example-org")])
            (LoadBalancing.dnsAuthorizations rotated)
    , testCase "a changed domain set is another certificate node, the same proxy node and one cleanup node per base" $ do
        let ids a = map LoadBalancing.partId (LoadBalancing.lbParts a)
        assertBool "" (LoadBalancing.CertificatePart certV1 `elem` ids rotating)
        assertBool "" (LoadBalancing.CertificatePart certV2 `elem` ids rotated)
        assertBool "" (LoadBalancing.CertificatePart certV1 `notElem` ids rotated)
        assertBool "" (LoadBalancing.SupersededCertificatesPart "web-cert" `elem` ids rotated)
        assertBool "none for a certificate under a fixed name" (LoadBalancing.SupersededCertificatesPart "web-cert" `notElem` ids full)
        assertEqual "" [LoadBalancing.HttpsProxyPart, LoadBalancing.CertificatePart certV2] (depsOf rotated (LoadBalancing.SupersededCertificatesPart "web-cert"))
        assertBool "" (LoadBalancing.CertificatePart certV2 `elem` depsOf rotated LoadBalancing.HttpsProxyPart)
    , testCase "a problem line is a Failure naming it" $
        case LoadBalancing.interpretLbCheck ExitSuccess "CERT web-cert ACTIVE\nPROBLEM certificate web-cert expired 2026-01-01T00:00:00Z\n" of
            Failure t -> assertBool (Text.unpack t) ("certificate web-cert expired" `isInfixOf` Text.unpack t)
            other -> assertBool (show other) False
    , testCase "one name for two certificates is a problem" $ do
        let bad = full{LoadBalancing.albCertificates = [LoadBalancing.ManagedCertificate "web-cert" ["a.example.org"], LoadBalancing.DomainSetCertificate "web-cert" ["b.example.org"]]}
        let problems = unlines (map Text.unpack (LoadBalancing.albProblems bad))
        assertBool problems ("certificate declared twice: web-cert" `isInfixOf` problems)
        assertEqual "" [] (LoadBalancing.albProblems rotated)
    , testCase "the HTTPS proxy's URL map is named at creation only" $ do
        let ups = unlines [Text.unpack l | part <- LoadBalancing.lbParts rotated, part.partId == LoadBalancing.HttpsProxyPart, l <- part.partUp]
        assertEqual ups 1 (length [() | l <- lines ups, "--url-map=" `isInfixOf` l])
        assertBool ups (not (any (\l -> "update" `isInfixOf` l && "--url-map" `isInfixOf` l) (lines ups)))
    , testCase "rendered scripts with a domain-set certificate parse as bash" $ do
        let scripts = [s' | cmd <- [LoadBalancing.LbCreate rotated, LoadBalancing.LbCheck rotated, LoadBalancing.LbDelete rotated], (_ : s' : _) <- [processArgs (prepare LoadBalancing.loadBalancingCommand cmd)]]
        mapM_
            ( \sc -> do
                (code, _, err) <- readProcessWithExitCode "bash" ["-n", "-c", sc] ""
                assertEqual err ExitSuccess code
            )
            scripts
    , testCase "a group's named ports are set once, as the union over the services naming it" $ do
        let sc = createScript shared
        let sets = [l | l <- lines sc, "set-named-ports" `isInfixOf` l]
        assertEqual sc 1 (length sets)
        mapM_ (\w -> assertBool (w <> "\n" <> unlines sets) (any (w `isInfixOf`) sets)) ["web-a-backend:4272", "web-b-backend:4273"]
        -- and each service is created on, and kept on, its own port name
        mapM_
            (\w -> assertBool (w <> "\n" <> sc) (w `isInfixOf` sc))
            [ "backend-services create 'web-a-backend' --project=\"$PROJECT\" --region=\"$REGION\" --protocol=HTTP --port-name='web-a-backend'"
            , "backend-services update 'web-a-backend' --project=\"$PROJECT\" --region=\"$REGION\" --port-name='web-a-backend'"
            , "backend-services update 'web-b-backend' --project=\"$PROJECT\" --region=\"$REGION\" --port-name='web-b-backend'"
            ]
        assertBool sc (["set-named-ports 'ig'", "backend-services update 'web-a-backend'"] `inOrder` sc)
    , testCase "a Cloud Run service is given no port name" $ do
        let sc = createScript full
        assertBool sc (not ("--port-name='web-api-backend'" `isInfixOf` sc))
    , testCase "one port name on two ports of a group is a problem" $ do
        let twice = LoadBalancing.InstanceGroupBackend "ig" (LoadBalancing.InstanceGroupZone "europe-west1-b")
        let bad = alb{LoadBalancing.albBackends = [twice [8080], twice [8081]]}
        let problems = unlines (map Text.unpack (LoadBalancing.albProblems bad))
        assertBool problems ("named port web-backend" `isInfixOf` problems)
        assertEqual "" [] (LoadBalancing.albProblems shared)
    , testCase "httpLoadBalancer is the plain balancer" $
        assertEqual
            ""
            alb{LoadBalancing.albNetwork = Nothing}
            (LoadBalancing.httpLoadBalancer "web" (Core.Project "p") (Core.Region "europe-west1") alb.albBackends alb.albHealthCheck)
    , testCase "rendered scripts with every feature parse as bash" $ do
        let scripts = [s' | cmd <- [LoadBalancing.LbCreate full, LoadBalancing.LbCheck full, LoadBalancing.LbDelete full], (_ : s' : _) <- [processArgs (prepare LoadBalancing.loadBalancingCommand cmd)]]
        mapM_
            ( \sc -> do
                (code, _, err) <- readProcessWithExitCode "bash" ["-n", "-c", sc] ""
                assertEqual err ExitSuccess code
            )
            scripts
    , testCase "a declaration with no bucket, redirect or HTTP listener option renders what it rendered before those existed" $
        -- Checksums of every script (and the URL map) taken before backend
        -- buckets, redirects and the HTTP listener option were added. A
        -- balancer already up was made by these words; in particular its
        -- HTTP proxy is created once and its URL map never set again.
        assertEqual
            ""
            -- All four moved once more, on purpose and in the URL map's part
            -- alone: its check compares hosts as a set, a map with no rule
            -- is imported over one that has rules (and is rendered without
            -- empty rule lists), and a map of services carries a
            -- description. (The last also moved earlier: a pending swap is
            -- no longer a failed up.)
            [ ("plain", 2724328492292246434)
            , ("every feature", 6369177876073630455)
            , ("two services on one group", 15231005713454579927)
            , ("a domain-set certificate", 10048840134320661561)
            ]
            [ (what :: String, fnv1a (pinned a) :: Word64)
            | (what, a) <- [("plain", alb), ("every feature", full), ("two services on one group", shared), ("a domain-set certificate", rotated)]
            ]
    , testCase "a host sent to a backend bucket, a path and a host answered with a redirect" $ do
        let rendered = LoadBalancing.renderUrlMap site
        let (stamp, rest) = case rendered of
                Object o -> (KeyMap.lookup "description" o, Object (KeyMap.delete "description" o))
                other -> (Nothing, other)
        let bucketUrl = "https://www.googleapis.com/compute/v1/projects/p/regions/europe-west1/backendBuckets/web-site-bucket" :: Text.Text
        assertEqual
            ""
            ( object
                [ "name" .= ("web-url-map" :: Text.Text)
                , "defaultService" .= svcUrl "web-backend"
                , "hostRules"
                    .= [ object ["hosts" .= (["app.example.org", "www.example.org"] :: [Text.Text]), "pathMatcher" .= ("m0" :: Text.Text)]
                       , object ["hosts" .= (["api.example.org"] :: [Text.Text]), "pathMatcher" .= ("m1" :: Text.Text)]
                       , object ["hosts" .= (["static.example.org"] :: [Text.Text]), "pathMatcher" .= ("m2" :: Text.Text)]
                       , object ["hosts" .= (["example.org"] :: [Text.Text]), "pathMatcher" .= ("m3" :: Text.Text)]
                       ]
                , "pathMatchers"
                    .= [ object
                            [ "name" .= ("m0" :: Text.Text)
                            , "defaultService" .= svcUrl "web-backend"
                            , "pathRules" .= [object ["paths" .= (["/events/*", "/poll"] :: [Text.Text]), "service" .= svcUrl "web-slow-backend"]]
                            ]
                       , object ["name" .= ("m1" :: Text.Text), "defaultService" .= svcUrl "web-api-backend"]
                       , object
                            [ "name" .= ("m2" :: Text.Text)
                            , "defaultService" .= bucketUrl
                            , "pathRules"
                                .= [ object
                                        [ "paths" .= (["/old/*"] :: [Text.Text])
                                        , "urlRedirect"
                                            .= object
                                                [ "pathRedirect" .= ("/new" :: Text.Text)
                                                , "httpsRedirect" .= False
                                                , "redirectResponseCode" .= ("FOUND" :: Text.Text)
                                                , "stripQuery" .= False
                                                ]
                                        ]
                                   ]
                            ]
                       , object
                            [ "name" .= ("m3" :: Text.Text)
                            , "defaultUrlRedirect"
                                .= object
                                    [ "hostRedirect" .= ("www.example.org" :: Text.Text)
                                    , "httpsRedirect" .= True
                                    , "redirectResponseCode" .= ("MOVED_PERMANENTLY_DEFAULT" :: Text.Text)
                                    , "stripQuery" .= False
                                    ]
                            ]
                       ]
                ]
            )
            rest
        case stamp of
            Just (String t) -> assertBool (Text.unpack t) ("salmon:" `Text.isPrefixOf` t && Text.length t == 23)
            other -> assertBool (show other) False
    , testCase "the map's fingerprint follows the declaration; it is required of a map naming a bucket or a redirect only" $ do
        let stampOf a = case LoadBalancing.renderUrlMap a of
                Object o -> KeyMap.lookup "description" o
                _ -> Nothing
        assertEqual "" (String <$> LoadBalancing.urlMapStamp full) (stampOf full)
        assertBool "" (stampOf full /= Nothing && stampOf full /= stampOf site)
        assertEqual "" (stampOf site) (stampOf site)
        assertBool "" (stampOf site /= stampOf (siteTo "web.example.org"))
        let required a = "--format='value(description)' 2>/dev/null)\" = 'salmon:" `isInfixOf` Text.unpack (LoadBalancing.renderLbCheckScript a)
        let refused a = "--format='value(description)' 2>/dev/null)\" in 'salmon:" `isInfixOf` Text.unpack (LoadBalancing.renderLbCheckScript a)
        assertEqual "a bucket or a redirect: the live map must carry it" (True, False) (required site, refused site)
        assertEqual "services only: only another fingerprint speaks against the map" (False, True) (required full, refused full)
        assertEqual "no rule: no fingerprint at all" (False, False) (required alb, refused alb)
    , testCase "a backend bucket is a regional resource of its own that the URL map waits for; a redirect is no resource" $ do
        let sc = createScript site
        assertBool sc ("exists gcloud compute backend-buckets describe 'web-site-bucket' --project=\"$PROJECT\" --region=\"$REGION\" || gcloud compute backend-buckets create 'web-site-bucket' --project=\"$PROJECT\" --region=\"$REGION\" --gcs-bucket-name='example-site' --load-balancing-scheme=EXTERNAL_MANAGED" `isInfixOf` sc)
        assertBool sc (["backend-buckets create 'web-site-bucket'", "url-maps import"] `inOrder` sc)
        assertEqual
            ""
            (map LoadBalancing.BackendServicePart ["web-backend", "web-slow-backend", "web-api-backend"] <> [LoadBalancing.BackendBucketPart "web-site-bucket"])
            (depsOf site LoadBalancing.UrlMapPart)
        assertEqual
            "one more resource than without"
            [LoadBalancing.BackendBucketPart "web-site-bucket"]
            (filter (`notElem` map LoadBalancing.partId (LoadBalancing.lbParts full)) (map LoadBalancing.partId (LoadBalancing.lbParts site)))
        assertEqual "" [] (LoadBalancing.albProblems (allowing site))
    , testCase "a rule routing to a backend bucket is refused, naming the outage and the way out; the bucket alone is not" $ do
        case LoadBalancing.albProblems site of
            [t] ->
                mapM_
                    (\w -> assertBool (w <> "\n" <> Text.unpack t) (w `isInfixOf` Text.unpack t))
                    [ "hosts static.example.org to web-site-bucket"
                    , "refused on this regional load balancer"
                    , "every host on a backend service answer 503 (failed_to_pick_backend) while its backends were HEALTHY and the bucket's own host served"
                    , "drop the rule from the declaration (its albBuckets entry may stay) and run a pass: the URL map is re-imported without it"
                    , "AllowBucketRoutesKnownToHaveBrokenALiveBalancer"
                    ]
            other -> assertBool (show other) False
        -- a path rule is a route as much as a host rule's default is
        let byPath = full{LoadBalancing.albBuckets = site.albBuckets, LoadBalancing.albHostRules = [LoadBalancing.HostRule ["app.example.org"] LoadBalancing.DefaultService [LoadBalancing.PathRule ["/static/*"] (LoadBalancing.NamedBucket "site") LoadBalancing.KeepPath]]}
        case LoadBalancing.albProblems byPath of
            [t] -> assertBool (Text.unpack t) ("paths /static/* of hosts app.example.org to web-site-bucket" `isInfixOf` Text.unpack t)
            other -> assertBool (show other) False
        -- the two ways out of it: the rule dropped (bucket kept or not), and the redirects are no part of it
        assertEqual "the bucket with no rule on it" [] (LoadBalancing.albProblems unrouted)
        assertEqual "neither" [] (LoadBalancing.albProblems unrouted{LoadBalancing.albBuckets = []})
        assertBool "the redirect rules stay" (length unrouted.albHostRules == length site.albHostRules - 1)
        -- the opt-in is off unless spelled, and is said in the node's notes
        assertEqual "" LoadBalancing.RefuseBucketRoutes (LoadBalancing.httpLoadBalancer "web" (Core.Project "p") (Core.Region "europe-west1") [] Nothing).albBucketRoutes
        let notesOf a = concat [act.extension.notes | act <- Map.elems (Dag.dagNodes (dagOf (LoadBalancing.applicationLoadBalancer silent ignoreTrack a))), act.extension.help == "application load balancer web"]
        assertBool "" (any ("known to have broken a live balancer" `Text.isInfixOf`) (notesOf (allowing site)))
        assertEqual "nothing more is said of a declaration that does not opt in" (notesOf site) (filter (not . ("known to have broken" `Text.isInfixOf`)) (notesOf (allowing site)))
    , testCase "the opt-in changes no script: what is refused is rendered as what is allowed" $
        assertEqual "" (pinned site) (pinned (allowing site))
    , testCase "a path rule can rewrite the prefix it matched: a routeAction beside its service, seen by the fingerprint" $ do
        let ruled rules = full{LoadBalancing.albHostRules = [LoadBalancing.HostRule ["app.example.org"] LoadBalancing.DefaultService rules]}
        let rewriting prefix = ruled [LoadBalancing.PathRule ["/docs/*"] (LoadBalancing.NamedService "api") (LoadBalancing.RewritePrefix prefix)]
        let kept = ruled [LoadBalancing.PathRule ["/docs/*"] (LoadBalancing.NamedService "api") LoadBalancing.KeepPath]
        let pathRulesOf a = case LoadBalancing.renderUrlMap a of
                Object o | Just (Array ms) <- KeyMap.lookup "pathMatchers" o -> [rs | Object m <- toList ms, Just rs <- [KeyMap.lookup "pathRules" m]]
                _ -> []
        assertEqual
            ""
            [toJSONList [object ["paths" .= (["/docs/*"] :: [Text.Text]), "service" .= svcUrl "web-api-backend", "routeAction" .= object ["urlRewrite" .= object ["pathPrefixRewrite" .= ("/" :: Text.Text)]]]]]
            (pathRulesOf (rewriting "/"))
        assertEqual
            "no rewrite, no routeAction: the rule is what it was"
            [toJSONList [object ["paths" .= (["/docs/*"] :: [Text.Text]), "service" .= svcUrl "web-api-backend"]]]
            (pathRulesOf kept)
        -- the rewrite is in what is imported, and in what the node says of itself
        let urlMapOf a = [p | p <- LoadBalancing.lbParts a, p.partId == LoadBalancing.UrlMapPart]
        let ups = unlines [Text.unpack l | p <- urlMapOf (rewriting "/v2/"), l <- p.partUp]
        assertBool ups ("\"routeAction\":{\"urlRewrite\":{\"pathPrefixRewrite\":\"/v2/\"}}" `isInfixOf` ups)
        assertEqual
            ""
            ["hosts app.example.org to web-backend", "paths /docs/* to web-api-backend with the matched prefix rewritten to /v2/"]
            (concatMap LoadBalancing.partNotes (urlMapOf (rewriting "/v2/")))
        assertEqual "" ["hosts app.example.org to web-backend", "paths /docs/* to web-api-backend"] (concatMap LoadBalancing.partNotes (urlMapOf kept))
        -- a rewrite added, changed or dropped is another fingerprint, and one the live map must carry
        let stamps = map LoadBalancing.urlMapStamp [kept, rewriting "/", rewriting "/v2/"]
        assertEqual (show stamps) 3 (length (nub stamps))
        let required a = "--format='value(description)' 2>/dev/null)\" = 'salmon:" `isInfixOf` Text.unpack (LoadBalancing.renderLbCheckScript a)
        assertEqual "" (False, True) (required kept, required (rewriting "/"))
        assertEqual "" [] (LoadBalancing.albProblems (rewriting "/"))
        -- what no URL map takes
        let redirecting = ruled [LoadBalancing.PathRule ["/old/*"] (LoadBalancing.RedirectTo (LoadBalancing.Redirect Nothing (Just "/new") False LoadBalancing.Found)) (LoadBalancing.RewritePrefix "/x")]
        assertEqual "" ["a path rule both redirects and rewrites its path (/old/*): a redirect names its own path"] (LoadBalancing.albProblems redirecting)
        assertEqual "" ["a path rewrite must start with /: index.html"] (LoadBalancing.albProblems (rewriting "index.html"))
    , testCase "what is wrong with a bucket, a redirect or a listener option is refused" $ do
        let redirect h path https = LoadBalancing.RedirectTo (LoadBalancing.Redirect h path https LoadBalancing.MovedPermanently)
        let bad =
                alb
                    { LoadBalancing.albBuckets = [LoadBalancing.BackendBucket "site" "a", LoadBalancing.BackendBucket "site" ""]
                    , LoadBalancing.albHostRules =
                        [ LoadBalancing.HostRule ["a.example.org"] (LoadBalancing.NamedBucket "nope") [LoadBalancing.PathRule ["/x"] (redirect Nothing (Just "x") False) LoadBalancing.KeepPath]
                        , LoadBalancing.HostRule ["b.example.org"] (redirect Nothing Nothing False) []
                        , LoadBalancing.HostRule ["c.example.org"] (redirect (Just "") Nothing True) []
                        ]
                    , LoadBalancing.albHttp = LoadBalancing.RedirectToHttps LoadBalancing.MovedPermanently
                    }
        let problems = unlines (map Text.unpack (LoadBalancing.albProblems bad))
        mapM_
            (\w -> assertBool (w <> "\n" <> problems) (w `isInfixOf` problems))
            [ "backend bucket declared twice: site"
            , "backend bucket site names no Cloud Storage bucket"
            , "rule names an undeclared backend bucket: nope"
            , "a redirect names neither a host, a path nor HTTPS"
            , "a redirect's path must start with /: x"
            , "a redirect names an empty host"
            , "redirecting HTTP to HTTPS needs a certificate"
            ]
        assertBool "" (any ("no HTTP listener needs a certificate" `Text.isInfixOf`) (LoadBalancing.albProblems alb{LoadBalancing.albHttp = LoadBalancing.NoHttp}))
        mapM_ (\how -> assertEqual (show how) [] (LoadBalancing.albProblems (listening how))) [LoadBalancing.HttpCreatedOnce, LoadBalancing.ServeHttp, LoadBalancing.RedirectToHttps LoadBalancing.PermanentRedirect, LoadBalancing.NoHttp]
    , testCase "by default the HTTP proxy is created once and its URL map never set" $ do
        let ups a = unlines [Text.unpack l | part <- LoadBalancing.lbParts a, part.partId == LoadBalancing.HttpProxyPart, l <- part.partUp]
        assertEqual
            ""
            "exists gcloud compute target-http-proxies describe 'web-proxy' --project=\"$PROJECT\" --region=\"$REGION\" || gcloud compute target-http-proxies create 'web-proxy' --project=\"$PROJECT\" --region=\"$REGION\" --url-map='web-url-map' --url-map-region=\"$REGION\"\n"
            (ups full)
        assertEqual "a bucket and a redirect do not make it a declaration about port 80" (ups full) (ups site)
        mapM_ (\a -> assertBool "" (not ("target-http-proxies update" `isInfixOf` createScript a))) [alb, full, site]
        assertBool "" ("target-http-proxies update 'web-proxy'" `isInfixOf` createScript (listening LoadBalancing.ServeHttp))
    , testCase "redirecting HTTP is a second, redirect-only URL map the HTTP proxy is set on" $ do
        let ids = map LoadBalancing.partId (LoadBalancing.lbParts toHttps)
        assertEqual
            "one more resource"
            [LoadBalancing.HttpRedirectUrlMapPart]
            (filter (`notElem` map LoadBalancing.partId (LoadBalancing.lbParts full)) ids)
        assertEqual "" [LoadBalancing.HttpRedirectUrlMapPart] (depsOf toHttps LoadBalancing.HttpProxyPart)
        assertEqual "the HTTPS proxy stays on the balancer's map" [LoadBalancing.UrlMapPart, LoadBalancing.CertificatePart "web-cert"] (depsOf toHttps LoadBalancing.HttpsProxyPart)
        let rendered = LoadBalancing.renderHttpRedirectUrlMap toHttps LoadBalancing.MovedPermanently
        assertEqual
            ""
            ( object
                [ "name" .= ("web-http-redirect-url-map" :: Text.Text)
                , "defaultUrlRedirect"
                    .= object
                        [ "httpsRedirect" .= True
                        , "redirectResponseCode" .= ("MOVED_PERMANENTLY_DEFAULT" :: Text.Text)
                        , "stripQuery" .= False
                        ]
                ]
            )
            (case rendered of Object o -> Object (KeyMap.delete "description" o); other -> other)
        let sc = createScript toHttps
        assertBool sc (["url-maps import 'web-http-redirect-url-map'", "target-http-proxies create 'web-proxy' --project=\"$PROJECT\" --region=\"$REGION\" --url-map='web-http-redirect-url-map'"] `inOrder` sc)
        -- the balancer's own map is the one it was
        assertEqual "" (LoadBalancing.renderUrlMap full) (LoadBalancing.renderUrlMap toHttps)
    , testCase "no HTTP listener is no proxy and no :80 rule, and a node that removes the ones there" $ do
        let none = listening LoadBalancing.NoHttp
        let ids = map LoadBalancing.partId (LoadBalancing.lbParts none)
        assertBool "" (LoadBalancing.HttpProxyPart `notElem` ids && LoadBalancing.ForwardingRulePart `notElem` ids)
        assertBool "" (LoadBalancing.NoHttpPart `elem` ids)
        assertBool "" (LoadBalancing.HttpsForwardingRulePart `elem` ids)
        let sc = createScript none
        assertBool sc (not ("target-http-proxies create" `isInfixOf` sc) && not ("--ports=80" `isInfixOf` sc))
        assertBool sc (["forwarding-rules delete 'web-fw'", "target-http-proxies delete 'web-proxy'"] `inOrder` sc)
        assertBool "the address is read off the HTTPS rule" ("web-https-fw" `elem` processArgs (prepare LoadBalancing.loadBalancingCommand (LoadBalancing.LbAddressDescribe none)))
    , testCase "the new resources come after what they depend on, and their scripts parse as bash" $ do
        let declarations = [site, toHttps, listening LoadBalancing.ServeHttp, listening LoadBalancing.NoHttp]
        mapM_
            ( \a -> do
                let parts = LoadBalancing.lbParts a
                let ids = map LoadBalancing.partId parts
                assertEqual "no resource twice" (nub ids) ids
                mapM_
                    (\(i, part) -> mapM_ (\d -> assertBool (show part.partId <> " after " <> show d) (d `elem` take i ids)) part.partDeps)
                    (zip [0 :: Int ..] parts)
                let dag = dagOf (LoadBalancing.applicationLoadBalancer silent ignoreTrack a)
                assertEqual "one node per resource, and the root" (length parts + 1) (Map.size (Dag.dagNodes dag))
                assertEqual "nothing conflicting" 0 (length (Dag.dagConflicts dag))
            )
            declarations
        mapM_
            ( \sc -> do
                (code, _, err) <- readProcessWithExitCode "bash" ["-n", "-c", Text.unpack sc] ""
                assertEqual err ExitSuccess code
            )
            [ render a part
            | a <- declarations
            , part <- LoadBalancing.lbParts a
            , render <- [LoadBalancing.renderPartUpScript, LoadBalancing.renderPartCheckScript, LoadBalancing.renderPartDownScript]
            ]
    , testGroup "a global balancer" globalTests
    , testGroup "an internal balancer" internalTests
    , testGroup "a node per resource" nodeTests
    , testGroup "against a stand-in gcloud" $
        -- Not GCP: a shell script that keeps "resources" as files and answers
        -- describe/create/delete the way these scripts assume gcloud does.
        -- What it shows is the scripts' own logic -- guards, ordering,
        -- quoting, what a second run does -- and nothing about the API.
        [ testCase "up creates everything once, and a second up creates nothing more" $
            withFakeGcloud $ \run mutations -> do
                (code, _, err) <- run (createScript full)
                assertEqual err ExitSuccess code
                first <- mutations
                mapM_
                    (\w -> assertBool (w <> "\n" <> unlines first) (any (w `isInfixOf`) first))
                    ["target-https-proxies create web-https-proxy", "certificates create web-cert", "url-maps import web-url-map", "forwarding-rules create web-https-fw", "backend-services add-backend web-slow-backend"]
                (code2, _, err2) <- run (createScript full)
                assertEqual err2 ExitSuccess code2
                second <- drop (length first) <$> mutations
                -- the "set" verbs run again by design; nothing is created or attached twice
                assertBool (unlines second) (not (any (\l -> " create " `isInfixOf` l || "add-backend" `isInfixOf` l) second))
                assertBool (unlines second) (any ("url-maps import" `isInfixOf`) second)
        , testCase "a host rule taken out of the declaration is seen by the check and imported away" $
            withFakeGcloud $ \run mutations -> do
                _ <- mutationsOf run mutations (createScript full)
                let fewer = full{LoadBalancing.albHostRules = take 1 full.albHostRules}
                stale <- partVerdict run fewer LoadBalancing.UrlMapPart
                case stale of
                    [Failure t] -> assertBool (Text.unpack t) ("removal of undeclared host-rule api.example.org" `isInfixOf` Text.unpack t)
                    other -> assertBool (show other) False
                moved <- upPart run mutations fewer LoadBalancing.UrlMapPart
                assertEqual "" ["url-maps import web-url-map"] moved
                fresh <- partVerdict run fewer LoadBalancing.UrlMapPart
                assertEqual "" [Success] fresh
                (_, hosts, _) <- run "gcloud compute url-maps describe web-url-map --format='value(hostRules[].hosts)'"
                assertEqual "" "app.example.org,www.example.org\n" hosts
        , testCase "the last host rule taken away is one import of the rule-less map, and none after" $
            withFakeGcloud $ \run mutations -> do
                _ <- mutationsOf run mutations (createScript full)
                let none = full{LoadBalancing.albHostRules = []}
                stale <- partVerdict run none LoadBalancing.UrlMapPart
                case stale of
                    [Failure t] ->
                        mapM_
                            (\h -> assertBool (Text.unpack t) (("removal of undeclared host-rule " <> h) `isInfixOf` Text.unpack t))
                            ["app.example.org", "www.example.org", "api.example.org"]
                    other -> assertBool (show other) False
                moved <- upPart run mutations none LoadBalancing.UrlMapPart
                assertEqual "" ["url-maps import web-url-map"] moved
                fresh <- partVerdict run none LoadBalancing.UrlMapPart
                assertEqual "" [Success] fresh
                again <- upPart run mutations none LoadBalancing.UrlMapPart
                assertEqual "nothing is set on a map that has no rule" [] again
        , testCase "a map with no rule that never had one is created once and never imported" $
            withFakeGcloud $ \run mutations -> do
                first <- upPart run mutations alb LoadBalancing.UrlMapPart
                assertEqual "" ["url-maps create web-url-map"] first
                second <- upPart run mutations alb LoadBalancing.UrlMapPart
                assertEqual "" [] second
                v <- partVerdict run alb LoadBalancing.UrlMapPart
                assertEqual "" [Success] v
        , testCase "a bucket route turned off again is seen and imported away, with no command by hand" $
            withFakeGcloud $ \run mutations -> do
                _ <- mutationsOf run mutations (createScript site)
                stale <- partVerdict run full LoadBalancing.UrlMapPart
                case stale of
                    [Failure t] -> do
                        assertBool (Text.unpack t) ("removal of undeclared host-rule static.example.org" `isInfixOf` Text.unpack t)
                        assertBool (Text.unpack t) ("declared rules on web-url-map" `isInfixOf` Text.unpack t)
                    other -> assertBool (show other) False
                moved <- upPart run mutations full LoadBalancing.UrlMapPart
                assertEqual "" ["url-maps import web-url-map"] moved
                fresh <- partVerdict run full LoadBalancing.UrlMapPart
                assertEqual "" [Success] fresh
        , testCase "a host sent to another service is seen on a map salmon stamped, and not on one written before maps of services were" $
            withFakeGcloud $ \run mutations -> do
                _ <- mutationsOf run mutations (createScript full)
                let swapped =
                        full
                            { LoadBalancing.albHostRules =
                                [ LoadBalancing.HostRule ["app.example.org", "www.example.org"] (LoadBalancing.NamedService "api") []
                                , LoadBalancing.HostRule ["api.example.org"] LoadBalancing.DefaultService []
                                ]
                            }
                stale <- partVerdict run swapped LoadBalancing.UrlMapPart
                case stale of
                    [Failure t] -> assertBool (Text.unpack t) ("declared rules on web-url-map" `isInfixOf` Text.unpack t)
                    other -> assertBool (show other) False
                -- the map as a version before this one left it: no description
                (code, _, err) <- run "sed -i 's/\"description\":\"[^\"]*\",//' \"$FAKE_GCLOUD_STATE/url-maps.web-url-map\""
                assertEqual err ExitSuccess code
                (_, desc, _) <- run "gcloud compute url-maps describe web-url-map --format='value(description)'"
                assertEqual "" "" desc
                same <- partVerdict run full LoadBalancing.UrlMapPart
                assertEqual "an unstamped map with the declared hosts is left alone" [Success] same
                blind <- partVerdict run swapped LoadBalancing.UrlMapPart
                assertEqual "and its services are not seen" [Success] blind
        , testCase "the check of what up made is Success, and of nothing at all a Failure" $
            withFakeGcloud $ \run _ -> do
                let checkScript = Text.unpack (LoadBalancing.renderLbCheckScript full)
                (code0, out0, _) <- run checkScript
                let before = LoadBalancing.interpretLbCheck code0 (Text.pack out0)
                assertBool (show before) (isFailure before)
                _ <- run (createScript full)
                (code1, out1, err1) <- run checkScript
                assertEqual (out1 <> err1) Success (LoadBalancing.interpretLbCheck code1 (Text.pack out1))
        , testCase "the check notices a host dropped from the map and a timeout changed behind it" $
            withFakeGcloud $ \run _ -> do
                _ <- run (createScript full{LoadBalancing.albHostRules = take 1 full.albHostRules, LoadBalancing.albTimeoutSec = Just 30})
                (code, out, _) <- run (Text.unpack (LoadBalancing.renderLbCheckScript full))
                case LoadBalancing.interpretLbCheck code (Text.pack out) of
                    Failure t -> do
                        assertBool (Text.unpack t) ("host-rule api.example.org" `isInfixOf` Text.unpack t)
                        assertBool (Text.unpack t) ("timeout 60s on web-backend" `isInfixOf` Text.unpack t)
                        assertBool (Text.unpack t) (not ("host-rule app.example.org" `isInfixOf` Text.unpack t))
                    other -> assertBool (show other) False
        , testCase "down removes everything up made and leaves the caller's instance groups" $
            withFakeGcloud $ \run mutations -> do
                _ <- run (createScript full)
                (code, _, err) <- run (deleteScript full)
                assertEqual err ExitSuccess code
                (_, out, _) <- run "ls \"$FAKE_GCLOUD_STATE\""
                assertEqual "" "" out
                made <- mutations
                assertBool (unlines made) (not (any ("instance-groups delete" `isInfixOf`) made))
        , testCase "two services on one instance group each reach their own port" $
            -- The bug this pins: every backend service used the default port
            -- name, http, and every attach reset the group's http to its own
            -- port, so all of them sent to whichever service came last.
            withFakeGcloud $ \run _ -> do
                (code, _, err) <- run (createScript shared)
                assertEqual err ExitSuccess code
                let portOf svc =
                        run
                            ( "n=$(gcloud compute backend-services describe "
                                <> svc
                                <> " --format='value(portName)'); gcloud compute instance-groups get-named-ports ig | awk -v n=\"$n\" '$1==n{print $2}'"
                            )
                (_, a, _) <- portOf "web-a-backend"
                (_, b, _) <- portOf "web-b-backend"
                assertEqual "a" "4272\n" a
                assertEqual "b" "4273\n" b
                (code1, out1, err1) <- run (Text.unpack (LoadBalancing.renderLbCheckScript shared))
                assertEqual (out1 <> err1) Success (LoadBalancing.interpretLbCheck code1 (Text.pack out1))
        , testCase "a group's named ports somebody else set survive, and a second up changes nothing" $
            withFakeGcloud $ \run _ -> do
                _ <- run "gcloud compute instance-groups set-named-ports ig --named-ports=other:9000,web-a-backend:1"
                _ <- run (createScript shared)
                _ <- run (createScript shared)
                (_, out, _) <- run "gcloud compute instance-groups get-named-ports ig | tr '\\t' ':' | sort"
                assertEqual "" ["other:9000", "web-a-backend:4272", "web-b-backend:4273"] (lines out)
        , testCase "the check names a backend service on the wrong port name and a group missing a named port" $
            withFakeGcloud $ \run _ -> do
                _ <- run (createScript shared)
                _ <- run "gcloud compute backend-services update web-a-backend --port-name=http"
                _ <- run "gcloud compute instance-groups set-named-ports ig --named-ports=web-a-backend:4272,web-b-backend:9999"
                (code, out, _) <- run (Text.unpack (LoadBalancing.renderLbCheckScript shared))
                case LoadBalancing.interpretLbCheck code (Text.pack out) of
                    Failure t -> do
                        assertBool (Text.unpack t) ("port-name web-a-backend on web-a-backend" `isInfixOf` Text.unpack t)
                        assertBool (Text.unpack t) ("named-port web-b-backend:4273 on instance-group ig" `isInfixOf` Text.unpack t)
                        assertBool (Text.unpack t) (not ("named-port web-a-backend:4272" `isInfixOf` Text.unpack t))
                    other -> assertBool (show other) False
        , testCase "resource by resource: each up makes its own, each check answers for its own, each down removes its own" $
            withFakeGcloud $ \run _ -> do
                let parts = LoadBalancing.lbParts full
                let verdict part = do
                        (code, out, _) <- run (Text.unpack (LoadBalancing.renderPartCheckScript full part))
                        pure (LoadBalancing.interpretLbCheck code (Text.pack out))
                before <- mapM verdict parts
                -- but for the leftovers: with nothing there, nothing is left over
                assertBool (show before) (and [isFailure v == (part.partId /= LoadBalancing.LeftoversPart) | (part, v) <- zip parts before])
                mapM_
                    ( \part -> do
                        (code, _, err) <- run (Text.unpack (LoadBalancing.renderPartUpScript full part))
                        assertEqual (show part.partId <> ": " <> err) ExitSuccess code
                        v <- verdict part
                        assertEqual (show part.partId) Success v
                    )
                    parts
                -- one resource removed behind the balancer is one node's Failure
                _ <- run "rm \"$FAKE_GCLOUD_STATE\"/url-maps.web-url-map"
                after <- mapM verdict parts
                assertEqual
                    ""
                    [LoadBalancing.UrlMapPart]
                    [part.partId | (part, v) <- zip parts after, v /= Success]
                mapM_ (run . Text.unpack . LoadBalancing.renderPartUpScript full) [p | p <- parts, p.partId == LoadBalancing.UrlMapPart]
                (codeH, outH, _) <- run (Text.unpack (LoadBalancing.renderLbHealthScript full))
                assertEqual outH Success (LoadBalancing.interpretLbCheck codeH (Text.pack outH))
                assertBool outH ("HEALTH slow HEALTHY" `isInfixOf` outH)
                mapM_
                    ( \part -> do
                        (code, _, err) <- run (Text.unpack (LoadBalancing.renderPartDownScript full part))
                        assertEqual (show part.partId <> ": " <> err) ExitSuccess code
                    )
                    (reverse parts)
                (_, out, _) <- run "ls \"$FAKE_GCLOUD_STATE\""
                assertEqual "" "" out
        , testCase "an attached certificate is listed while ACTIVE, left off otherwise, and never created, marked or deleted" $
            withFakeGcloud $ \run mutations -> do
                -- somebody else's, with their own description
                _ <- run "gcloud certificate-manager certificates create cust-cert --domains=shop.example.com --description=buckette:custom-domain:web"
                let withCust = full{LoadBalancing.albCertificates = LoadBalancing.albCertificates full <> [LoadBalancing.AttachedManagedCertificate "cust-cert"]}
                let served = (\(_, o, _) -> o) <$> run "cat \"$FAKE_GCLOUD_STATE\"/target-https-proxies.web-https-proxy.certs"
                start <- length <$> mutations
                (code, _, err) <- run (createScript withCust)
                assertEqual err ExitSuccess code
                served >>= assertEqual "ACTIVE: listed beside the declared one" "web-cert,cust-cert\n"
                partVerdict run withCust LoadBalancing.HttpsProxyPart >>= assertEqual "" [Success]
                -- not ACTIVE any more: left off for the pass, said, and the pass succeeds
                _ <- run "echo PROVISIONING > \"$FAKE_GCLOUD_STATE\"/certificates.cust-cert.state"
                (code1, _, err1) <- run (createScript withCust)
                assertEqual err1 ExitSuccess code1
                assertBool err1 ("attached certificate cust-cert is not ACTIVE: PROVISIONING; left off web-https-proxy for this pass." `isInfixOf` err1)
                served >>= assertEqual "PROVISIONING: left off" "web-cert\n"
                partVerdict run withCust LoadBalancing.HttpsProxyPart >>= assertEqual "" [Success]
                (code1c, out1c, _) <- run (Text.unpack (LoadBalancing.renderLbCheckScript withCust))
                assertEqual out1c Success (LoadBalancing.interpretLbCheck code1c (Text.pack out1c))
                -- issued again: listed again
                _ <- run "echo ACTIVE > \"$FAKE_GCLOUD_STATE\"/certificates.cust-cert.state"
                partVerdict run withCust LoadBalancing.HttpsProxyPart >>= \v -> assertBool (show v) (all isFailure v)
                (code2, _, err2) <- run (createScript withCust)
                assertEqual err2 ExitSuccess code2
                served >>= assertEqual "ACTIVE again: listed" "web-cert,cust-cert\n"
                -- no longer declared: off the proxy, and left where it is
                (code3, _, err3) <- run (createScript full)
                assertEqual err3 ExitSuccess code3
                served >>= assertEqual "undeclared: off the proxy" "web-cert\n"
                (_, left, _) <- run "ls \"$FAKE_GCLOUD_STATE\" | grep -c '^certificates.cust-cert$' || true"
                assertEqual "the certificate is still there" "1\n" left
                -- absent: left off too, without failing
                _ <- run "rm -f \"$FAKE_GCLOUD_STATE\"/certificates.cust-cert*"
                (code4, _, err4) <- run (createScript withCust)
                assertEqual err4 ExitSuccess code4
                -- gcloud answers absent with an error, which is no answer: kept as it is, off
                assertBool err4 ("attached certificate cust-cert could not be read; web-https-proxy keeps it as it is: off." `isInfixOf` err4)
                served >>= assertEqual "absent: left off" "web-cert\n"
                touched <- drop start <$> mutations
                assertBool (unlines touched) (not (any ("certificates create cust-cert" `isInfixOf`) touched))
                assertBool (unlines touched) (not (any ("certificates update cust-cert" `isInfixOf`) touched))
                assertBool (unlines touched) (not (any ("certificates delete cust-cert" `isInfixOf`) touched))
        , testCase "a failed read of an attached certificate never takes it off the proxy, nor puts it on, and is Unknown" $
            withFakeGcloud $ \run mutations -> do
                _ <- run "gcloud certificate-manager certificates create cust-cert --domains=shop.example.com --description=buckette:custom-domain:web"
                let withCust = full{LoadBalancing.albCertificates = LoadBalancing.albCertificates full <> [LoadBalancing.AttachedManagedCertificate "cust-cert"]}
                let served = (\(_, o, _) -> o) <$> run "cat \"$FAKE_GCLOUD_STATE\"/target-https-proxies.web-https-proxy.certs"
                let failing = "export FAKE_GCLOUD_FAIL='certificates describe cust-cert'\n"
                let proxyParts a = [p | p <- LoadBalancing.lbParts a, p.partId == LoadBalancing.HttpsProxyPart]
                let proxyVerdict pre =
                        mapM
                            ( \p -> do
                                (c, o, _) <- run (pre <> Text.unpack (LoadBalancing.renderPartCheckScript withCust p))
                                pure (LoadBalancing.interpretLbCheck c (Text.pack o))
                            )
                            (proxyParts withCust)
                (code, _, err) <- run (createScript withCust)
                assertEqual err ExitSuccess code
                served >>= assertEqual "ACTIVE: listed" "web-cert,cust-cert\n"
                -- listed, then unreadable: the list is left as it is
                before <- length <$> mutations
                (code1, _, err1) <- run (failing <> createScript withCust)
                assertEqual err1 ExitSuccess code1
                assertBool err1 ("attached certificate cust-cert could not be read; web-https-proxy keeps it as it is: listed." `isInfixOf` err1)
                served >>= assertEqual "unreadable: still listed" "web-cert,cust-cert\n"
                touched <- drop before <$> mutations
                assertBool (unlines touched) (not (any ("target-https-proxies update" `isInfixOf`) touched))
                proxyVerdict failing >>= assertEqual "unreadable: Unknown" [Unknown]
                -- the same through the proxy's own node script
                mapM_
                    ( \p -> do
                        (c, _, e) <- run (failing <> Text.unpack (LoadBalancing.renderPartUpScript withCust p))
                        assertEqual e ExitSuccess c
                    )
                    (proxyParts withCust)
                served >>= assertEqual "unreadable through the node: still listed" "web-cert,cust-cert\n"
                -- another change goes through, the unreadable one kept beside it
                let withOther = withCust{LoadBalancing.albCertificates = LoadBalancing.albCertificates withCust <> [LoadBalancing.AttachedManagedCertificate "other-cert"]}
                _ <- run "gcloud certificate-manager certificates create other-cert --domains=other.example.com"
                (code2, _, err2) <- run (failing <> createScript withOther)
                assertEqual err2 ExitSuccess code2
                served >>= assertEqual "unreadable kept, readable added" "web-cert,cust-cert,other-cert\n"
                -- off, then unreadable: not put on either
                _ <- run "echo PROVISIONING > \"$FAKE_GCLOUD_STATE\"/certificates.cust-cert.state"
                (code3, _, err3) <- run (createScript withCust)
                assertEqual err3 ExitSuccess code3
                served >>= assertEqual "PROVISIONING: left off" "web-cert\n"
                _ <- run "echo ACTIVE > \"$FAKE_GCLOUD_STATE\"/certificates.cust-cert.state"
                (code4, _, err4) <- run (failing <> createScript withCust)
                assertEqual err4 ExitSuccess code4
                assertBool err4 ("could not be read; web-https-proxy keeps it as it is: off." `isInfixOf` err4)
                served >>= assertEqual "unreadable: still off" "web-cert\n"
                proxyVerdict failing >>= assertEqual "unreadable: Unknown" [Unknown]
                -- readable again and ACTIVE: listed
                (code5, _, err5) <- run (createScript withCust)
                assertEqual err5 ExitSuccess code5
                served >>= assertEqual "readable again: listed" "web-cert,cust-cert\n"
        , testCase "a proxy whose only certificate is attached and unreadable keeps it, and is not created without it" $
            withFakeGcloud $ \run _ -> do
                _ <- run "gcloud certificate-manager certificates create cust-cert --domains=shop.example.com"
                let onlyCust = full{LoadBalancing.albCertificates = [LoadBalancing.AttachedManagedCertificate "cust-cert"]}
                let served = (\(_, o, _) -> o) <$> run "cat \"$FAKE_GCLOUD_STATE\"/target-https-proxies.web-https-proxy.certs"
                let failing = "export FAKE_GCLOUD_FAIL='certificates describe cust-cert'\n"
                -- no proxy yet: nothing to keep, so nothing to serve, and up fails
                (code0, _, err0) <- run (failing <> createScript onlyCust)
                assertBool err0 (code0 /= ExitSuccess)
                assertBool err0 ("no certificate of web-https-proxy is ACTIVE or kept" `isInfixOf` err0)
                (code, _, err) <- run (createScript onlyCust)
                assertEqual err ExitSuccess code
                served >>= assertEqual "" "cust-cert\n"
                (code1, _, err1) <- run (failing <> createScript onlyCust)
                assertEqual err1 ExitSuccess code1
                served >>= assertEqual "unreadable: kept" "cust-cert\n"
        , testCase "an attached certificate does not hold up a domain-set swap, nor does a swap wait on it" $
            withFakeGcloud $ \run _ -> do
                _ <- run "gcloud certificate-manager certificates create cust-cert --domains=shop.example.com --description=buckette:custom-domain:web"
                _ <- run "echo PROVISIONING > \"$FAKE_GCLOUD_STATE\"/certificates.cust-cert.state"
                let plus a = a{LoadBalancing.albCertificates = LoadBalancing.albCertificates a <> [LoadBalancing.AttachedManagedCertificate "cust-cert"]}
                (code, _, err) <- run (createScript (plus rotating))
                assertEqual err ExitSuccess code
                (code1, _, err1) <- run (createScript (plus rotated))
                assertEqual err1 ExitSuccess code1
                (_, out, _) <- run "cat \"$FAKE_GCLOUD_STATE\"/target-https-proxies.web-https-proxy.certs"
                assertEqual err1 (Text.unpack certV2 <> "\n") out
        , testCase "a proxy whose certificates are all attached and none ACTIVE fails its up, saying so" $
            withFakeGcloud $ \run _ -> do
                let onlyCust = full{LoadBalancing.albCertificates = [LoadBalancing.AttachedManagedCertificate "cust-cert"]}
                (code, _, err) <- run (createScript onlyCust)
                assertBool err (code /= ExitSuccess)
                assertBool err ("no certificate of web-https-proxy is ACTIVE" `isInfixOf` err)
        , testCase "an attached certificate has no node: the proxy and the leftovers do not depend on one" $ do
            let withCust = full{LoadBalancing.albCertificates = LoadBalancing.albCertificates full <> [LoadBalancing.AttachedManagedCertificate "cust-cert"]}
            assertBool "" (LoadBalancing.CertificatePart "cust-cert" `notElem` map LoadBalancing.partId (LoadBalancing.lbParts withCust))
            assertBool "" (LoadBalancing.CertificatePart "cust-cert" `notElem` depsOf withCust LoadBalancing.HttpsProxyPart)
            assertBool "" (LoadBalancing.CertificatePart "web-cert" `elem` depsOf withCust LoadBalancing.HttpsProxyPart)
            assertEqual "" ["certificates web-cert cust-cert"] (concat [p.partNotes | p <- LoadBalancing.lbParts withCust, p.partId == LoadBalancing.HttpsProxyPart])
            let scripts = [s' | cmd <- [LoadBalancing.LbCreate withCust, LoadBalancing.LbCheck withCust, LoadBalancing.LbDelete withCust], (_ : s' : _) <- [processArgs (prepare LoadBalancing.loadBalancingCommand cmd)]]
            mapM_
                ( \sc -> do
                    (code, _, err) <- readProcessWithExitCode "bash" ["-n", "-c", sc] ""
                    assertEqual err ExitSuccess code
                )
                scripts
        , testCase "an attached certificate mixes with the managed kinds, not with compute ones, and counts towards 100 per proxy" $ do
            let plus a ns = a{LoadBalancing.albCertificates = LoadBalancing.albCertificates a <> map LoadBalancing.AttachedManagedCertificate ns}
            let problems a = unlines (map Text.unpack (LoadBalancing.albProblems a))
            assertEqual "" "" (problems (plus full ["cust-cert"]))
            assertEqual "" "" (problems (plus rotated ["cust-cert", "web-cert-cd-0123456789ab"]))
            assertBool "" ("cannot share a proxy" `isInfixOf` problems (plus full{LoadBalancing.albCertificates = [LoadBalancing.ComputeCertificate "own"]} ["cust-cert"]))
            assertBool "" ("certificate declared twice: cust-cert" `isInfixOf` problems (plus full ["cust-cert", "cust-cert"]))
            assertBool "" ("certificate declared twice: web-cert" `isInfixOf` problems (plus full ["web-cert"]))
            let names k = ["cust-" <> Text.pack (show i) | i <- [1 .. k :: Int]]
            assertEqual "one plus 99 is 100" "" (problems (plus full (names 99)))
            assertBool "" ("more than 100 certificates on one proxy: 101" `isInfixOf` problems (plus full (names 100)))
            assertBool "" ("attached certificate web-cert-0123abcd would be taken for a superseded certificate of web-cert" `isInfixOf` problems (plus rotated ["web-cert-0123abcd"]))
        , testCase "a certificate that is somebody else's and absent fails its own node's up" $
            withFakeGcloud $ \run _ -> do
                let own = full{LoadBalancing.albCertificates = [LoadBalancing.ComputeCertificate "own"]}
                results <- mapM (run . Text.unpack . LoadBalancing.renderPartUpScript own) [p | p <- LoadBalancing.lbParts own, p.partId == LoadBalancing.CertificatePart "own"]
                assertEqual "" 1 (length results)
                mapM_
                    ( \(code, _, err) -> do
                        assertBool err (code /= ExitSuccess)
                        assertBool err ("certificate own does not exist" `isInfixOf` err)
                    )
                    results
        , testCase "a changed domain set: the proxy keeps the old certificate until the new one is ACTIVE, then moves, then the old one is deleted" $
            withFakeGcloud $ \run mutations -> do
                (code, _, err) <- run (createScript rotating)
                assertEqual err ExitSuccess code
                first <- mutations
                -- the new certificate is created and is not issued yet
                -- which is a swap pending, not a failed pass: said, exit 0, and
                -- the lines after the proxy's (the cleanup, the rules) still run
                (code1, _, err1) <- run ("export FAKE_GCLOUD_NEW_CERT_STATE=PROVISIONING\n" <> createScript rotated)
                assertEqual err1 ExitSuccess code1
                assertBool err1 (("certificate " <> Text.unpack certV2 <> " is not ACTIVE yet: PROVISIONING") `isInfixOf` err1)
                assertBool err1 ("PENDING certificate swap on web-https-proxy" `isInfixOf` err1)
                assertBool err1 (("certificate " <> Text.unpack certV1 <> " is still served by web-https-proxy: not deleted") `isInfixOf` err1)
                waiting <- drop (length first) <$> mutations
                assertBool (unlines waiting) (("certificates create " <> Text.unpack certV2) `elem` waiting)
                -- only the name the old set did not cover gets an authorization
                -- (made, and then marked as this balancer's by the leftovers part)
                assertEqual (unlines waiting) ["dns-authorizations create web-cert-www-example-org", "dns-authorizations update web-cert-www-example-org"] (filter ("dns-authorizations" `isInfixOf`) waiting)
                assertBool (unlines waiting) (not (any (\l -> "target-https-proxies" `isInfixOf` l || " delete " `isInfixOf` l) waiting))
                (_, served, _) <- run "gcloud compute target-https-proxies describe web-https-proxy --format='value(sslCertificates)'"
                assertBool served (Text.unpack certV1 `isInfixOf` served)
                -- which the proxy's check reads as waiting, not as something up would fix
                proxyBefore <- partVerdict run rotated LoadBalancing.HttpsProxyPart
                assertEqual "" [Unknown] proxyBefore
                -- and so does the cleanup's, of the certificate still in service
                sweepBefore <- partVerdict run rotated (LoadBalancing.SupersededCertificatesPart "web-cert")
                assertEqual "" [Unknown] sweepBefore
                -- every part's own up succeeds meanwhile: nothing blocks the root
                mapM_
                    ( \spec -> do
                        (code, _, err) <- run (Text.unpack (LoadBalancing.renderPartUpScript rotated spec))
                        assertEqual (show spec.partId <> ": " <> err) ExitSuccess code
                    )
                    (LoadBalancing.lbParts rotated)
                stillWaiting <- drop (length first) <$> mutations
                assertBool (unlines stillWaiting) (not (any (\l -> "target-https-proxies" `isInfixOf` l || " delete " `isInfixOf` l) stillWaiting))
                -- issued: the check wants the move, and up makes it, then cleans up
                _ <- run ("echo ACTIVE > \"$FAKE_GCLOUD_STATE\"/certificates." <> Text.unpack certV2 <> ".state")
                proxyReady <- partVerdict run rotated LoadBalancing.HttpsProxyPart
                assertBool (show proxyReady) (all isFailure proxyReady)
                before <- length <$> mutations
                (code2, _, err2) <- run (createScript rotated)
                assertEqual err2 ExitSuccess code2
                moved <- drop before <$> mutations
                assertEqual
                    (unlines moved)
                    ["target-https-proxies update web-https-proxy", "certificates delete " <> Text.unpack certV1]
                    (filter (\l -> "target-https-proxies" `isInfixOf` l || "certificates" `isInfixOf` l) moved)
                (code3, out3, err3) <- run (Text.unpack (LoadBalancing.renderLbCheckScript rotated))
                assertEqual (out3 <> err3) Success (LoadBalancing.interpretLbCheck code3 (Text.pack out3))
                -- and nothing more the next time
                before' <- length <$> mutations
                _ <- run (createScript rotated)
                again <- drop before' <$> mutations
                assertBool (unlines again) (not (any (\l -> "target-https-proxies" `isInfixOf` l || "certificates" `isInfixOf` l) again))
                -- down leaves nothing
                (code4, _, err4) <- run (deleteScript rotated)
                assertEqual err4 ExitSuccess code4
                (_, left, _) <- run "ls \"$FAKE_GCLOUD_STATE\""
                assertEqual "" "" left
        , testCase "a new certificate that FAILED fails the proxy's up, and the proxy stays where it is" $
            withFakeGcloud $ \run mutations -> do
                _ <- run (createScript rotating)
                before <- length <$> mutations
                (code, _, err) <- run ("export FAKE_GCLOUD_NEW_CERT_STATE=FAILED\n" <> createScript rotated)
                assertBool err (code /= ExitSuccess)
                assertBool err (("certificate " <> Text.unpack certV2 <> " is not ACTIVE yet: FAILED") `isInfixOf` err)
                assertBool err (not ("PENDING" `isInfixOf` err))
                after <- drop before <$> mutations
                assertBool (unlines after) (not (any (\l -> "target-https-proxies" `isInfixOf` l || " delete " `isInfixOf` l) after))
        , testCase "without a domain-set certificate a certificate not ACTIVE yet fails the proxy's up, as before" $
            withFakeGcloud $ \run mutations -> do
                _ <- run (createScript full)
                let renamed = full{LoadBalancing.albCertificates = [LoadBalancing.ManagedCertificate "web-cert-next" ["app.example.org", "api.example.org"]]}
                before <- length <$> mutations
                (code, _, err) <- run ("export FAKE_GCLOUD_NEW_CERT_STATE=PROVISIONING\n" <> createScript renamed)
                assertBool err (code /= ExitSuccess)
                assertBool err ("certificate web-cert-next is not ACTIVE yet: PROVISIONING" `isInfixOf` err)
                after <- drop before <$> mutations
                assertBool (unlines after) (not (any ("target-https-proxies" `isInfixOf`) after))
        , testCase "without a domain-set certificate the HTTPS proxy's up is the script it was" $
            assertEqual
                ""
                [ "if exists gcloud compute target-https-proxies describe 'web-https-proxy' --project=\"$PROJECT\" --region=\"$REGION\"; then"
                , "  have=$(gcloud compute target-https-proxies describe 'web-https-proxy' --project=\"$PROJECT\" --region=\"$REGION\" --format='value(sslCertificates)' 2>/dev/null | tr \";,[]' \\t\" '\\n' | sed -e 's|.*/||' -e '/^$/d' | tr 'A-Z' 'a-z' | LC_ALL=C sort -u | tr '\\n' ' ')"
                , "  if [ \"$have\" != 'web-cert ' ]; then"
                , "    st=$(gcloud certificate-manager certificates describe 'web-cert' --project=\"$PROJECT\" --location=\"$REGION\" --format='value(managed.state)' 2>/dev/null) || st=''"
                , "    [ \"$st\" = ACTIVE ] || { echo 'certificate web-cert is not ACTIVE yet:'\" ${st:-absent}\"'; web-https-proxy keeps the certificates it serves until it is. Run again then.' >&2; exit 1; }"
                , "    gcloud compute target-https-proxies update 'web-https-proxy' --project=\"$PROJECT\" --region=\"$REGION\" --certificate-manager-certificates='web-cert'"
                , "  fi"
                , "else"
                , "  gcloud compute target-https-proxies create 'web-https-proxy' --project=\"$PROJECT\" --region=\"$REGION\" --url-map='web-url-map' --url-map-region=\"$REGION\" --certificate-manager-certificates='web-cert'"
                , "fi"
                ]
                (concat [map Text.unpack spec.partUp | spec <- LoadBalancing.lbParts full, spec.partId == LoadBalancing.HttpsProxyPart])
        , testCase "a certificate under a fixed name is superseded by the domain-set one of that base" $
            withFakeGcloud $ \run mutations -> do
                _ <- run (createScript full)
                before <- length <$> mutations
                (code, _, err) <- run (createScript rotated)
                assertEqual err ExitSuccess code
                moved <- drop before <$> mutations
                assertEqual
                    (unlines moved)
                    -- the last is the ownership mark on the new certificate
                    ["certificates create " <> Text.unpack certV2, "target-https-proxies update web-https-proxy", "certificates delete web-cert", "certificates update " <> Text.unpack certV2]
                    (filter (\l -> "target-https-proxies" `isInfixOf` l || "certificates" `isInfixOf` l) moved)
        , testCase "a certificate under a fixed name whose domains changed is refused, by its up and by its check" $
            withFakeGcloud $ \run _ -> do
                _ <- run (createScript full)
                let more = full{LoadBalancing.albCertificates = [LoadBalancing.ManagedCertificate "web-cert" ["app.example.org", "api.example.org", "www.example.org"]]}
                results <- mapM (run . Text.unpack . LoadBalancing.renderPartUpScript more) [p | p <- LoadBalancing.lbParts more, p.partId == LoadBalancing.CertificatePart "web-cert"]
                assertEqual "" 1 (length results)
                mapM_
                    ( \(code, _, err) -> do
                        assertBool err (code /= ExitSuccess)
                        assertBool err ("covers other names than the declared ones" `isInfixOf` err)
                        assertBool err ("DomainSetCertificate" `isInfixOf` err)
                    )
                    results
                verdicts <- partVerdict run more (LoadBalancing.CertificatePart "web-cert")
                case verdicts of
                    [Failure t] -> assertBool (Text.unpack t) ("covers other names" `isInfixOf` Text.unpack t)
                    other -> assertBool (show other) False
                -- the same names in another order and case are the same certificate
                let same = full{LoadBalancing.albCertificates = [LoadBalancing.ManagedCertificate "web-cert" ["API.example.org", "app.example.org"]]}
                sameVerdicts <- partVerdict run same (LoadBalancing.CertificatePart "web-cert")
                assertEqual "" [Success] sameVerdicts
        , testCase "a certificate the proxy still serves is not deleted: not by its own down, not as superseded" $
            withFakeGcloud $ \run mutations -> do
                _ <- run (createScript rotating)
                results <- mapM (run . Text.unpack . LoadBalancing.renderPartDownScript rotating) [p | p <- LoadBalancing.lbParts rotating, p.partId == LoadBalancing.CertificatePart certV1]
                mapM_
                    ( \(code, _, err) -> do
                        assertBool err (code /= ExitSuccess)
                        assertBool err ("still served by web-https-proxy" `isInfixOf` err)
                    )
                    results
                -- the cleanup of the next declaration, run before the proxy has moved
                _ <- run "gcloud certificate-manager certificates create web-cert-00000000 --domains=x.example.org"
                swept <- mapM (run . Text.unpack . LoadBalancing.renderPartUpScript rotated) [p | p <- LoadBalancing.lbParts rotated, p.partId == LoadBalancing.SupersededCertificatesPart "web-cert"]
                assertEqual "" 1 (length swept)
                -- left and said, the rest of the base's swept: a swap in progress, not a failure
                mapM_ (\(code, _, err) -> assertBool err (code == ExitSuccess && ("certificate " <> Text.unpack certV1 <> " is still served by") `isInfixOf` err)) swept
                made <- mutations
                assertBool (unlines made) (("certificates delete " <> Text.unpack certV1) `notElem` made)
                assertBool (unlines made) ("certificates delete web-cert-00000000" `elem` made)
        , testCase "the cleanup removes only its base's certificates, and its check names what is left" $
            withFakeGcloud $ \run _ -> do
                _ <- run (createScript rotated)
                mapM_
                    (\n -> run ("gcloud certificate-manager certificates create " <> n <> " --domains=x.example.org"))
                    ["web-cert-0123abcd", "web-cert", "web-cert-other", "web-certificate", "other-cert-0123abcd", "web-cert-0123abcdef"]
                verdicts <- partVerdict run rotated (LoadBalancing.SupersededCertificatesPart "web-cert")
                case verdicts of
                    [Failure t] -> assertBool (Text.unpack t) ("superseded certificate web-cert-0123abcd" `isInfixOf` Text.unpack t)
                    other -> assertBool (show other) False
                swept <- mapM (run . Text.unpack . LoadBalancing.renderPartUpScript rotated) [p | p <- LoadBalancing.lbParts rotated, p.partId == LoadBalancing.SupersededCertificatesPart "web-cert"]
                mapM_ (\(code, _, err) -> assertEqual err ExitSuccess code) swept
                (_, out, _) <- run "gcloud certificate-manager certificates list --format='value(name)' | sed 's|.*/||' | sort"
                assertEqual "" (sort [Text.unpack certV2, "web-cert-other", "web-certificate", "other-cert-0123abcd", "web-cert-0123abcdef"]) (lines out)
                after <- partVerdict run rotated (LoadBalancing.SupersededCertificatesPart "web-cert")
                assertEqual "" [Success] after
        , testCase "an ACTIVE certificate whose renewal failed, or that expired, is a Failure" $
            withFakeGcloud $ \run _ -> do
                _ <- run (createScript rotated)
                healthy <- partVerdict run rotated (LoadBalancing.CertificatePart certV2)
                assertEqual "" [Success] healthy
                let stateFile suffix = "\"$FAKE_GCLOUD_STATE\"/certificates." <> Text.unpack certV2 <> suffix
                _ <- run ("echo 'AUTHORIZED;FAILED' > " <> stateFile ".attempts")
                failed <- partVerdict run rotated (LoadBalancing.CertificatePart certV2)
                case failed of
                    [Failure t] -> assertBool (Text.unpack t) ("authorization attempt FAILED" `isInfixOf` Text.unpack t)
                    other -> assertBool (show other) False
                _ <- run ("rm " <> stateFile ".attempts; echo 2001-01-01T00:00:00Z > " <> stateFile ".expire")
                expired <- partVerdict run rotated (LoadBalancing.CertificatePart certV2)
                case expired of
                    [Failure t] -> assertBool (Text.unpack t) ("expired 2001-01-01T00:00:00Z" `isInfixOf` Text.unpack t)
                    other -> assertBool (show other) False
                _ <- run ("echo 2999-01-01T00:00:00Z > " <> stateFile ".expire")
                later <- partVerdict run rotated (LoadBalancing.CertificatePart certV2)
                assertEqual "" [Success] later
        , testCase "a compute certificate swapped for another is an update of the proxy, with nothing to wait for" $
            withFakeGcloud $ \run mutations -> do
                let own n = full{LoadBalancing.albCertificates = [LoadBalancing.ComputeCertificate n]}
                _ <- run "gcloud compute ssl-certificates create own-1; gcloud compute ssl-certificates create own-2"
                _ <- run (createScript (own "own-1"))
                stale <- partVerdict run (own "own-2") LoadBalancing.HttpsProxyPart
                assertBool (show stale) (all isFailure stale)
                before <- length <$> mutations
                (code, _, err) <- run (createScript (own "own-2"))
                assertEqual err ExitSuccess code
                moved <- drop before <$> mutations
                assertEqual (unlines moved) ["target-https-proxies update web-https-proxy"] (filter (\l -> "target-https-proxies" `isInfixOf` l || "certificates" `isInfixOf` l) moved)
                fresh <- partVerdict run (own "own-2") LoadBalancing.HttpsProxyPart
                assertEqual "" [Success] fresh
        , testCase "a bucket and redirects go up once, check, follow a changed redirect and a changed bucket, and come down" $
            withFakeGcloud $ \run mutations -> do
                first <- mutationsOf run mutations (createScript site)
                assertBool (unlines first) ("backend-buckets create web-site-bucket" `elem` first)
                (said, v) <- wholeVerdict run site
                assertEqual said Success v
                second <- mutationsOf run mutations (createScript site)
                assertBool (unlines second) (not (any (\l -> " create " `isInfixOf` l || "backend-buckets" `isInfixOf` l || "target-http-proxies" `isInfixOf` l) second))
                -- a redirect sent elsewhere is the same hosts, and still a different map
                let moved = siteTo "web.example.org"
                stale <- partVerdict run moved LoadBalancing.UrlMapPart
                case stale of
                    [Failure t] -> assertBool (Text.unpack t) ("declared rules on web-url-map" `isInfixOf` Text.unpack t)
                    other -> assertBool (show other) False
                _ <- mutationsOf run mutations (createScript moved)
                fresh <- partVerdict run moved LoadBalancing.UrlMapPart
                assertEqual "" [Success] fresh
                -- another Cloud Storage bucket behind the same backend bucket
                let other = moved{LoadBalancing.albBuckets = [LoadBalancing.BackendBucket "site" "example-site-2"]}
                wrong <- partVerdict run other (LoadBalancing.BackendBucketPart "web-site-bucket")
                case wrong of
                    [Failure t] -> assertBool (Text.unpack t) ("gcs-bucket example-site-2 on web-site-bucket" `isInfixOf` Text.unpack t)
                    o -> assertBool (show o) False
                third <- mutationsOf run mutations (createScript other)
                assertBool (unlines third) ("backend-buckets update web-site-bucket" `elem` third)
                (said', v') <- wholeVerdict run other
                assertEqual said' Success v'
                _ <- mutationsOf run mutations (deleteScript other)
                (_, left, _) <- run "ls \"$FAKE_GCLOUD_STATE\""
                assertEqual "" "" left
        , testCase "an HTTP proxy somebody repointed is left where they put it, pass after pass" $
            -- The second writer this pins: a deployment that points the HTTP
            -- proxy at a redirect-only map of its own. Nothing declared about
            -- port 80 means the proxy's map is not this balancer's to set.
            withFakeGcloud $ \run mutations -> do
                _ <- mutationsOf run mutations (createScript full)
                _ <- run "gcloud compute target-http-proxies update web-proxy --url-map=theirs"
                mapM_
                    ( \a -> do
                        again <- mutationsOf run mutations (createScript a)
                        assertBool (unlines again) (not (any ("target-http-proxies" `isInfixOf`) again))
                        on <- proxyMap run
                        assertEqual "" "theirs\n" on
                        (said, v) <- wholeVerdict run a
                        assertEqual said Success v
                    )
                    [full, site]
        , testCase "redirecting HTTP to HTTPS takes the proxy over, once; serving HTTP puts it back" $
            withFakeGcloud $ \run mutations -> do
                _ <- mutationsOf run mutations (createScript full)
                _ <- run "gcloud compute target-http-proxies update web-proxy --url-map=theirs"
                before <- partVerdict run toHttps LoadBalancing.HttpProxyPart
                assertBool (show before) (all isFailure before)
                taken <- mutationsOf run mutations (createScript toHttps)
                assertEqual
                    (unlines taken)
                    ["url-maps import web-http-redirect-url-map", "target-http-proxies update web-proxy"]
                    (filter (\l -> "target-http-proxies" `isInfixOf` l || "http-redirect" `isInfixOf` l) taken)
                on <- proxyMap run
                assertEqual "" "web-http-redirect-url-map\n" on
                (said, v) <- wholeVerdict run toHttps
                assertEqual said Success v
                again <- mutationsOf run mutations (createScript toHttps)
                assertBool (unlines again) (not (any ("target-http-proxies" `isInfixOf`) again))
                -- the other declaration about port 80
                let serving = listening LoadBalancing.ServeHttp
                stale <- partVerdict run serving LoadBalancing.HttpProxyPart
                case stale of
                    [Failure t] -> assertBool (Text.unpack t) ("url-map web-url-map on web-proxy" `isInfixOf` Text.unpack t)
                    other -> assertBool (show other) False
                back <- mutationsOf run mutations (createScript serving)
                assertEqual (unlines back) ["target-http-proxies update web-proxy"] (filter ("target-http-proxies" `isInfixOf`) back)
                on' <- proxyMap run
                assertEqual "" "web-url-map\n" on'
        , testCase "a balancer that redirects HTTP from the start goes up, checks and comes down" $
            withFakeGcloud $ \run mutations -> do
                made <- mutationsOf run mutations (createScript toHttps)
                assertBool (unlines made) ("target-http-proxies create web-proxy" `elem` made && "target-http-proxies update web-proxy" `notElem` made)
                on <- proxyMap run
                assertEqual "" "web-http-redirect-url-map\n" on
                (said, v) <- wholeVerdict run toHttps
                assertEqual said Success v
                _ <- mutationsOf run mutations (deleteScript toHttps)
                (_, left, _) <- run "ls \"$FAKE_GCLOUD_STATE\""
                assertEqual "" "" left
        , testCase "no HTTP listener removes the :80 rule and then the proxy, and nothing else" $
            withFakeGcloud $ \run mutations -> do
                _ <- mutationsOf run mutations (createScript full)
                let none = listening LoadBalancing.NoHttp
                before <- partVerdict run none LoadBalancing.NoHttpPart
                case before of
                    [Failure t] -> assertBool (Text.unpack t) ("removal of forwarding-rules web-fw" `isInfixOf` Text.unpack t && "removal of target-http-proxies web-proxy" `isInfixOf` Text.unpack t)
                    other -> assertBool (show other) False
                gone <- mutationsOf run mutations (createScript none)
                assertEqual (unlines gone) ["forwarding-rules delete web-fw", "target-http-proxies delete web-proxy"] (filter (\l -> " delete " `isInfixOf` l || " create " `isInfixOf` l) gone)
                (said, v) <- wholeVerdict run none
                assertEqual said Success v
                _ <- mutationsOf run mutations (deleteScript none)
                (_, left, _) <- run "ls \"$FAKE_GCLOUD_STATE\""
                assertEqual "" "" left
        , testCase "leftovers: the part is the last, after the map, the proxies and the superseded certificates, and writes no proxy" $ do
            let declarations = [alb, full, site, rotated, toHttps, listening LoadBalancing.ServeHttp, listening LoadBalancing.NoHttp]
            mapM_ (\a -> assertEqual "" [leftovers] (take 1 (reverse (map LoadBalancing.partId (LoadBalancing.lbParts a))))) declarations
            -- after every write to a declared service and health check, which it marks
            assertEqual
                ""
                [ LoadBalancing.UrlMapPart
                , LoadBalancing.HealthCheckPart "hc"
                , LoadBalancing.BackendServicePart "web-backend"
                , LoadBalancing.BackendPart "web-backend" "ig"
                , LoadBalancing.NetworkEndpointGroupPart "web-neg"
                , LoadBalancing.BackendPart "web-backend" "web-neg"
                , LoadBalancing.HttpProxyPart
                ]
                (depsOf alb leftovers)
            mapM_
                (\d -> assertBool (show d) (d `elem` depsOf site leftovers))
                [ LoadBalancing.UrlMapPart
                , LoadBalancing.BackendServicePart "web-slow-backend"
                , LoadBalancing.BackendPart "web-api-backend" "web-api-neg"
                , LoadBalancing.BackendBucketPart "web-site-bucket"
                , LoadBalancing.CertificatePart "web-cert"
                , LoadBalancing.HttpProxyPart
                , LoadBalancing.HttpsProxyPart
                ]
            assertBool "" (LoadBalancing.SupersededCertificatesPart "web-cert" `elem` depsOf rotated leftovers)
            assertBool "" (LoadBalancing.NoHttpPart `elem` depsOf (listening LoadBalancing.NoHttp) leftovers)
            assertEqual "nothing of it at teardown" [] (concat [p.partDown | a <- declarations, p <- LoadBalancing.lbParts a, p.partId == leftovers])
            assertEqual "" "salmon:lb:web" (LoadBalancing.ownershipMarker alb)
            -- while HTTP is redirected the redirect-only map is declared, and not looked at
            assertBool "" (not ("plan_redirect_map" `isInfixOf` leftoverLines toHttps))
            assertBool "" ("plan_redirect_map" `isInfixOf` leftoverLines full)
            mapM_
                ( \a ->
                    mapM_
                        (\w -> assertBool (w <> "\n" <> leftoverLines a) (not (w `isInfixOf` leftoverLines a)))
                        ["proxies update", "proxies delete", "proxies create", "url-maps import", "|| true", "ssl-certificates delete"]
                )
                declarations
        , testCase "leftovers, the first pass after an upgrade: what is declared is marked, once, and nothing is deleted" $
            withFakeGcloud $ \run mutations -> do
                let live = site{LoadBalancing.albCertificates = rotating.albCertificates}
                _ <- upBefore run mutations live
                -- what an earlier declaration left behind before anything was marked, and what is somebody else's
                _ <- run "gcloud compute backend-buckets create web-old-bucket --gcs-bucket-name=old; gcloud compute backend-buckets create web-eu-assets-bucket --gcs-bucket-name=eu; gcloud certificate-manager certificates create web-cert-gone --domains=gone.example.org; gcloud certificate-manager dns-authorizations create web-cert-gone-example-org"
                before <- partVerdict run live leftovers
                case before of
                    [Failure t] -> do
                        mapM_
                            (\w -> assertBool (w <> ": " <> Text.unpack t) (w `isInfixOf` Text.unpack t))
                            ["ownership mark on backend-buckets web-site-bucket", "ownership mark on certificates " <> Text.unpack certV1, "ownership mark on dns-authorizations web-cert-app-example-org"]
                        assertBool (Text.unpack t) (not ("removal" `isInfixOf` Text.unpack t))
                    other -> assertBool (show other) False
                first <- upPart run mutations live leftovers
                assertEqual
                    ""
                    ( sort
                        [ "backend-buckets update web-site-bucket"
                        , "backend-services update web-api-backend"
                        , "backend-services update web-backend"
                        , "backend-services update web-slow-backend"
                        , "certificates update " <> Text.unpack certV1
                        , "dns-authorizations update web-cert-api-example-org"
                        , "dns-authorizations update web-cert-app-example-org"
                        , "health-checks update hc"
                        ]
                    )
                    (sort first)
                after <- partVerdict run live leftovers
                assertEqual "" [Success] after
                second <- upPart run mutations live leftovers
                assertEqual "" [] second
                (said, v) <- wholeVerdict run live
                assertEqual said Success v
                buckets <- listOf run "compute backend-buckets"
                assertEqual "" ["web-eu-assets-bucket", "web-old-bucket", "web-site-bucket"] buckets
        , testCase "leftovers: a backend bucket no longer declared goes once the map no longer names it, and only this balancer's" $
            withFakeGcloud $ \run mutations -> do
                _ <- mutationsOf run mutations (createScript site)
                let others =
                        [ ("web-hand-bucket", "") -- this balancer's name scheme, no mark
                        , ("web-eu-assets-bucket", " --description=salmon:lb:web-eu") -- balancer web-eu's
                        , ("web-kept-bucket", " --description=theirs")
                        , ("other-site-bucket", " --description=salmon:lb:web") -- the mark, not the name
                        , ("web-bucket-site", " --description=salmon:lb:web")
                        ]
                mapM_ (\(n, d) -> run ("gcloud compute backend-buckets create " <> n <> " --gcs-bucket-name=x" <> d)) others
                -- the declaration no longer has it, the live map still does
                early <- partVerdict run full leftovers
                assertEqual "" [Unknown] early
                held <- upPart run mutations full leftovers
                assertEqual "" [] held
                gone <- mutationsOf run mutations (createScript full)
                assertEqual
                    (unlines gone)
                    ["url-maps import web-url-map", "backend-buckets delete web-site-bucket"]
                    (filter (\l -> "url-maps import" `isInfixOf` l || " delete " `isInfixOf` l) gone)
                left <- listOf run "compute backend-buckets"
                assertEqual "" (sort (map fst others)) left
                (said, v) <- wholeVerdict run full
                assertEqual said Success v
                again <- mutationsOf run mutations (createScript full)
                assertEqual (unlines again) [] (deletes again)
        , testCase "the outage: a live map with a bucket rule, the rule dropped from the declaration, one pass imports it away" $
            withFakeGcloud $ \run mutations -> do
                -- the balancer as a version without the leftovers part left it, bucket rule in the map
                _ <- upBefore run mutations site
                let liveMap = (\(_, out, _) -> out) <$> run "cat \"$FAKE_GCLOUD_STATE\"/url-maps.web-url-map"
                before <- liveMap
                assertBool before ("/backendBuckets/web-site-bucket" `isInfixOf` before && "static.example.org" `isInfixOf` before)
                -- the declaration with that one rule dropped, its bucket still declared
                stale <- partVerdict run unrouted LoadBalancing.UrlMapPart
                case stale of
                    [Failure t] -> assertBool (Text.unpack t) ("removal of undeclared host-rule static.example.org" `isInfixOf` Text.unpack t)
                    other -> assertBool (show other) False
                (said, whole) <- wholeVerdict run unrouted
                assertBool said (isFailure whole)
                -- the map's own node is enough, and does one thing
                repaired <- upPart run mutations unrouted LoadBalancing.UrlMapPart
                assertEqual "" ["url-maps import web-url-map"] repaired
                after <- liveMap
                assertBool after (not ("backendBuckets" `isInfixOf` after) && not ("static.example.org" `isInfixOf` after))
                -- every service rule and the redirect are in it as declared
                mapM_ (\w -> assertBool (w <> "\n" <> after) (w `isInfixOf` after)) ["app.example.org", "api.example.org", "/backendServices/web-slow-backend", "/backendServices/web-api-backend", "\"hosts\":[\"example.org\"]", "defaultUrlRedirect"]
                fresh <- partVerdict run unrouted LoadBalancing.UrlMapPart
                assertEqual "" [Success] fresh
                -- the rest of the pass: the bucket, still declared, is kept and marked; nothing is deleted
                rest <- mutationsOf run mutations (createScript unrouted)
                assertEqual (unlines rest) [] (deletes rest)
                assertBool (unlines rest) ("backend-buckets update web-site-bucket" `elem` rest)
                (said', v) <- wholeVerdict run unrouted
                assertEqual said' Success v
                -- and a second pass imports (the map's "set" verb) the same map
                again <- mutationsOf run mutations (createScript unrouted)
                assertEqual (unlines again) ["url-maps import web-url-map"] (filter (\l -> "url-maps" `isInfixOf` l || "backend-buckets" `isInfixOf` l) again)
                same <- liveMap
                assertEqual "" after same
                -- the bucket dropped from the declaration afterwards: marked by now, in no map, deleted
                let bare = unrouted{LoadBalancing.albBuckets = []}
                gone <- mutationsOf run mutations (createScript bare)
                assertEqual (unlines gone) ["backend-buckets delete web-site-bucket"] (deletes gone)
                (said'', v') <- wholeVerdict run bare
                assertEqual said'' Success v'
        , testCase "the outage: rule and bucket dropped at once, the map is imported first and the bucket goes only if it was ever marked" $ do
            let bare = unrouted{LoadBalancing.albBuckets = []}
            let relevant = filter (\l -> "url-maps" `isInfixOf` l || "backend-buckets" `isInfixOf` l)
            -- marked (a pass of a version with the leftovers part ran while the bucket was declared)
            withFakeGcloud $ \run mutations -> do
                _ <- mutationsOf run mutations (createScript site)
                -- the cleanup alone, before the map is imported, holds: the live map still names the bucket
                early <- partVerdict run bare leftovers
                assertEqual "" [Unknown] early
                held <- upPart run mutations bare leftovers
                assertEqual "" [] held
                made <- mutationsOf run mutations (createScript bare)
                assertEqual (unlines made) ["url-maps import web-url-map", "backend-buckets delete web-site-bucket"] (relevant made)
                buckets <- listOf run "compute backend-buckets"
                assertEqual "" [] buckets
                (said, v) <- wholeVerdict run bare
                assertEqual said Success v
            -- never marked (dropped in the first pass of a version with the leftovers part)
            withFakeGcloud $ \run mutations -> do
                _ <- upBefore run mutations site
                made <- mutationsOf run mutations (createScript bare)
                assertEqual (unlines made) ["url-maps import web-url-map"] (relevant made)
                (_, live, _) <- run "cat \"$FAKE_GCLOUD_STATE\"/url-maps.web-url-map"
                assertBool live (not ("backendBuckets" `isInfixOf` live))
                -- in no map any more, and left: nothing says it is this balancer's
                buckets <- listOf run "compute backend-buckets"
                assertEqual "" ["web-site-bucket"] buckets
                (said, v) <- wholeVerdict run bare
                assertEqual said Success v
        , testCase "leftovers: a host-set certificate given up for one under a fixed name goes after the proxy has moved, then its authorizations" $
            withFakeGcloud $ \run mutations -> do
                let fixed = full{LoadBalancing.albCertificates = [LoadBalancing.ManagedCertificate "web-fixed" ["app.example.org", "api.example.org"]]}
                _ <- mutationsOf run mutations (createScript rotating)
                -- one this balancer's naming would claim and nothing marks, and another balancer's
                _ <- run "gcloud certificate-manager certificates create web-cert-0123abcd --domains=x.example.org; gcloud certificate-manager certificates create web-other --domains=y.example.org --description=salmon:lb:other; gcloud certificate-manager dns-authorizations create web-cert-x-example-org; gcloud certificate-manager dns-authorizations create other-y --description=salmon:lb:other"
                -- the new certificate is not issued: the proxy's up fails and it keeps serving the old one
                (code, _, _) <- run ("export FAKE_GCLOUD_NEW_CERT_STATE=PROVISIONING\n" <> createScript fixed)
                assertBool "" (code /= ExitSuccess)
                held <- upPart run mutations fixed leftovers
                assertEqual (unlines held) [] (deletes held)
                waiting <- partVerdict run fixed leftovers
                assertEqual "" [Unknown] waiting
                (_, served, _) <- run "gcloud compute target-https-proxies describe web-https-proxy --format='value(sslCertificates)'"
                assertBool served (Text.unpack certV1 `isInfixOf` served)
                _ <- run "echo ACTIVE > \"$FAKE_GCLOUD_STATE\"/certificates.web-fixed.state"
                moved <- mutationsOf run mutations (createScript fixed)
                assertEqual
                    (unlines moved)
                    [ "target-https-proxies update web-https-proxy"
                    , "certificates delete " <> Text.unpack certV1
                    , "dns-authorizations delete web-cert-api-example-org"
                    , "dns-authorizations delete web-cert-app-example-org"
                    ]
                    (filter (\l -> "target-https-proxies" `isInfixOf` l || " delete " `isInfixOf` l) moved)
                certs <- listOf run "certificate-manager certificates"
                assertEqual "" ["web-cert-0123abcd", "web-fixed", "web-other"] certs
                authz <- listOf run "certificate-manager dns-authorizations"
                assertEqual "" ["other-y", "web-cert-x-example-org", "web-fixed-api-example-org", "web-fixed-app-example-org"] authz
                (said, v) <- wholeVerdict run fixed
                assertEqual said Success v
        , testCase "leftovers: the authorization of a name a set no longer covers goes once no certificate uses it" $
            withFakeGcloud $ \run mutations -> do
                _ <- mutationsOf run mutations (createScript rotated)
                -- one name fewer: the new certificate pending, the old one still served and still using the authorization
                pending <- mutationsOf run mutations ("export FAKE_GCLOUD_NEW_CERT_STATE=PROVISIONING\n" <> createScript rotating)
                assertEqual (unlines pending) [] (deletes pending)
                waiting <- partVerdict run rotating leftovers
                assertEqual "" [Unknown] waiting
                _ <- run ("echo ACTIVE > \"$FAKE_GCLOUD_STATE\"/certificates." <> Text.unpack certV1 <> ".state")
                moved <- mutationsOf run mutations (createScript rotating)
                assertEqual
                    (unlines moved)
                    ["target-https-proxies update web-https-proxy", "certificates delete " <> Text.unpack certV2, "dns-authorizations delete web-cert-www-example-org"]
                    (filter (\l -> "target-https-proxies" `isInfixOf` l || " delete " `isInfixOf` l) moved)
                (said, v) <- wholeVerdict run rotating
                assertEqual said Success v
        , testCase "leftovers: the redirect-only map goes once no proxy is on it, and the HTTP proxy is never moved for it" $
            withFakeGcloud $ \run mutations -> do
                let proxiesAndDeletes = filter (\l -> "target-http-proxies" `isInfixOf` l || " delete " `isInfixOf` l)
                _ <- mutationsOf run mutations (createScript toHttps)
                -- a declaration that sets the proxy moves it first
                back <- mutationsOf run mutations (createScript (listening LoadBalancing.ServeHttp))
                assertEqual (unlines back) ["target-http-proxies update web-proxy", "url-maps delete web-http-redirect-url-map"] (proxiesAndDeletes back)
                -- the default never sets the proxy: it stays on the redirect map, and so does the map
                _ <- mutationsOf run mutations (createScript toHttps)
                kept <- mutationsOf run mutations (createScript full)
                assertEqual (unlines kept) [] (proxiesAndDeletes kept)
                on <- proxyMap run
                assertEqual "" "web-http-redirect-url-map\n" on
                (said, v) <- wholeVerdict run full
                assertEqual said Success v
                -- somebody points the proxy at a map of their own: the map this balancer wrote goes, theirs and the proxy stay
                _ <- run "printf '%s' '{\"name\":\"theirs\",\"description\":\"redirect\"}' | gcloud compute url-maps import theirs; gcloud compute target-http-proxies update web-proxy --url-map=theirs"
                stale <- partVerdict run full leftovers
                assertBool (show stale) (all isFailure stale)
                swept <- mutationsOf run mutations (createScript full)
                assertEqual (unlines swept) ["url-maps delete web-http-redirect-url-map"] (proxiesAndDeletes swept)
                on' <- proxyMap run
                assertEqual "" "theirs\n" on'
                maps <- listOf run "compute url-maps"
                assertEqual "" ["theirs", "web-url-map"] maps
        , testCase "leftovers: a redirect map of that name somebody else wrote is not this balancer's, on the proxy or off it" $
            withFakeGcloud $ \run mutations -> do
                let untouched a = do
                        again <- mutationsOf run mutations (createScript a)
                        assertEqual (unlines again) [] (filter (\l -> "target-http-proxies" `isInfixOf` l || " delete " `isInfixOf` l) again)
                        (said, v) <- wholeVerdict run a
                        assertEqual said Success v
                _ <- mutationsOf run mutations (createScript full)
                _ <- run "printf '%s' '{\"name\":\"web-http-redirect-url-map\",\"description\":\"by hand\"}' | gcloud compute url-maps import web-http-redirect-url-map"
                mapM_ untouched [full, listening LoadBalancing.ServeHttp]
                _ <- run "gcloud compute target-http-proxies update web-proxy --url-map=web-http-redirect-url-map"
                untouched full
                on <- proxyMap run
                assertEqual "" "web-http-redirect-url-map\n" on
        , testCase "leftovers: a backend service no longer declared goes once the map no longer names it, then its health check, and only this balancer's" $
            withFakeGcloud $ \run mutations -> do
                _ <- mutationsOf run mutations (createScript withExtra)
                let others =
                        [ "gcloud compute backend-services create web-hand-backend" -- this balancer's name scheme, no mark
                        , "gcloud compute backend-services create web-eu-x-backend --description=salmon:lb:web-eu" -- balancer web-eu's
                        , "gcloud compute backend-services create other-backend --description=salmon:lb:web" -- the mark, not the name
                        , "gcloud compute health-checks create tcp hc-theirs"
                        , "gcloud compute health-checks create tcp hc-eu --description=salmon:lb:web-eu"
                        ]
                mapM_ run others
                -- the declaration no longer has it, the live map still does: held, and so is its health check
                early <- partVerdict run full leftovers
                assertEqual "" [Unknown] early
                held <- upPart run mutations full leftovers
                assertEqual "" [] held
                gone <- mutationsOf run mutations (createScript full)
                assertEqual
                    (unlines gone)
                    ["url-maps import web-url-map", "backend-services delete web-extra-backend", "health-checks delete hc-extra"]
                    (filter (\l -> "url-maps import" `isInfixOf` l || " delete " `isInfixOf` l) gone)
                services <- listOf run "compute backend-services"
                assertEqual "" ["other-backend", "web-api-backend", "web-backend", "web-eu-x-backend", "web-hand-backend", "web-slow-backend"] services
                checks <- listOf run "compute health-checks"
                assertEqual "" ["hc", "hc-eu", "hc-theirs"] checks
                (said, v) <- wholeVerdict run full
                assertEqual said Success v
                -- a second pass deletes nothing, and says what it leaves of this balancer's shape
                (code, _, err) <- run (createScript full)
                assertEqual err ExitSuccess code
                assertBool err ("left: backend-services web-hand-backend (no ownership mark, so not deleted)" `isInfixOf` err)
                assertBool err (not ("web-eu-x-backend" `isInfixOf` err))
                made <- mutations
                assertEqual (unlines made) ["backend-services delete web-extra-backend", "health-checks delete hc-extra"] (deletes made)
        , testCase "leftovers: a health check something else still uses is kept and said; one that is not TCP is never marked" $ do
            withFakeGcloud $ \run mutations -> do
                _ <- mutationsOf run mutations (createScript withExtra)
                -- a managed instance group heals with it
                _ <- run "echo hc-extra > \"$FAKE_GCLOUD_STATE\"/instance-groups-managed.mig.hc; : > \"$FAKE_GCLOUD_STATE\"/instance-groups-managed.mig"
                (code, _, err) <- run (createScript full)
                assertEqual err ExitSuccess code
                assertBool err ("left: health-checks hc-extra (a backend service or instance group still uses it)" `isInfixOf` err)
                waiting <- partVerdict run full leftovers
                assertEqual "" [Unknown] waiting
                -- and one whose users cannot be listed is kept too
                (code', _, err') <- run ("export FAKE_GCLOUD_FAIL='instance-groups-managed list'\n" <> createScript full)
                assertEqual err' ExitSuccess code'
                assertBool err' ("left: health-checks hc-extra (its users could not be listed)" `isInfixOf` err')
                _ <- run "rm \"$FAKE_GCLOUD_STATE\"/instance-groups-managed.mig*"
                freed <- mutationsOf run mutations (createScript full)
                assertEqual (unlines freed) ["health-checks delete hc-extra"] (deletes freed)
            withFakeGcloud $ \run mutations -> do
                -- somebody's HTTP health check under the declared name: never marked, so never deleted
                _ <- run "gcloud compute health-checks create tcp hc-extra; echo HTTP > \"$FAKE_GCLOUD_STATE\"/health-checks.hc-extra.type"
                (code, _, err) <- run (createScript withExtra)
                assertEqual err ExitSuccess code
                assertBool err ("left: health-checks hc-extra (not a TCP health check, left unmarked)" `isInfixOf` err)
                gone <- mutationsOf run mutations (createScript full)
                assertEqual (unlines gone) ["backend-services delete web-extra-backend"] (deletes gone)
                checks <- listOf run "compute health-checks"
                assertEqual "" ["hc", "hc-extra"] checks
        , testCase "leftovers: a delete that fails fails the part's up; a listing that fails is said and is nothing to clean" $
            withFakeGcloud $ \run mutations -> do
                _ <- mutationsOf run mutations (createScript site)
                _ <- upPart run mutations full LoadBalancing.UrlMapPart
                let up = concat [Text.unpack (LoadBalancing.renderPartUpScript full spec) | spec <- LoadBalancing.lbParts full, spec.partId == leftovers]
                (code, _, err) <- run ("export FAKE_GCLOUD_FAIL='backend-buckets delete'\n" <> up)
                assertBool err (code /= ExitSuccess)
                assertBool err ("removing backend-buckets web-site-bucket" `isInfixOf` err)
                still <- partVerdict run full leftovers
                assertBool (show still) (all isFailure still)
                (code2, _, err2) <- run ("export FAKE_GCLOUD_FAIL='certificates list'\n" <> up)
                assertEqual err2 ExitSuccess code2
                assertBool err2 ("left: certificates - (could not be listed)" `isInfixOf` err2)
                made <- mutations
                assertBool (unlines made) ("backend-buckets delete web-site-bucket" `elem` made)
        , testCase "a plain balancer goes up, checks and comes down the same way" $
            withFakeGcloud $ \run _ -> do
                (code, _, err) <- run (createScript alb)
                assertEqual err ExitSuccess code
                (code1, out1, _) <- run (Text.unpack (LoadBalancing.renderLbCheckScript alb))
                assertEqual out1 Success (LoadBalancing.interpretLbCheck code1 (Text.pack out1))
                (code2, _, err2) <- run (deleteScript alb)
                assertEqual err2 ExitSuccess code2
                (_, out, _) <- run "ls \"$FAKE_GCLOUD_STATE\""
                assertEqual "" "" out
        ]
    ]
  where
    dagOf :: Op -> Dag.Dag Extension
    dagOf = Dag.foldDag Dag.sameRepresentative . evalDeps
    depsOf a part = concat [p.partDeps | p <- LoadBalancing.lbParts a, p.partId == part]
    nodeTests =
        [ testCase "every resource comes after the ones it depends on, and names only resources that exist" $
            mapM_
                ( \a -> do
                    let parts = LoadBalancing.lbParts a
                    let ids = map LoadBalancing.partId parts
                    assertEqual "no resource twice" (nub ids) ids
                    mapM_
                        ( \(i, part) ->
                            mapM_
                                (\d -> assertBool (show part.partId <> " after " <> show d) (d `elem` take i ids))
                                part.partDeps
                        )
                        (zip [0 :: Int ..] parts)
                )
                [alb, full, shared]
        , testCase "the declared resources of a balancer with every feature" $
            assertEqual
                ""
                [ LoadBalancing.HealthCheckPart "hc"
                , LoadBalancing.NamedPortsPart "ig" (LoadBalancing.InstanceGroupZone "europe-west1-b")
                , LoadBalancing.NamedPortsPart "ig-slow" (LoadBalancing.InstanceGroupZone "europe-west1-c")
                , LoadBalancing.BackendServicePart "web-backend"
                , LoadBalancing.BackendPart "web-backend" "ig"
                , LoadBalancing.BackendServicePart "web-slow-backend"
                , LoadBalancing.BackendPart "web-slow-backend" "ig-slow"
                , LoadBalancing.BackendServicePart "web-api-backend"
                , LoadBalancing.NetworkEndpointGroupPart "web-api-neg"
                , LoadBalancing.BackendPart "web-api-backend" "web-api-neg"
                , LoadBalancing.UrlMapPart
                , LoadBalancing.DnsAuthorizationPart "web-cert-app-example-org"
                , LoadBalancing.DnsAuthorizationPart "web-cert-api-example-org"
                , LoadBalancing.CertificatePart "web-cert"
                , LoadBalancing.AddressPart
                , LoadBalancing.HttpProxyPart
                , LoadBalancing.HttpsProxyPart
                , LoadBalancing.ForwardingRulePart
                , LoadBalancing.HttpsForwardingRulePart
                , LoadBalancing.LeftoversPart
                ]
                (map LoadBalancing.partId (LoadBalancing.lbParts full))
        , testCase "the edges between resources" $ do
            assertEqual "a backend service needs its health check" [LoadBalancing.HealthCheckPart "hc"] (depsOf full (LoadBalancing.BackendServicePart "web-slow-backend"))
            assertEqual "a Cloud Run service has none" [] (depsOf full (LoadBalancing.BackendServicePart "web-api-backend"))
            assertEqual
                "an attachment needs its service and the group's named ports"
                [LoadBalancing.BackendServicePart "web-backend", LoadBalancing.NamedPortsPart "ig" (LoadBalancing.InstanceGroupZone "europe-west1-b")]
                (depsOf full (LoadBalancing.BackendPart "web-backend" "ig"))
            assertEqual
                "a second attachment on one service waits for the first"
                [LoadBalancing.BackendServicePart "web-backend", LoadBalancing.NetworkEndpointGroupPart "web-neg", LoadBalancing.BackendPart "web-backend" "ig"]
                (depsOf alb (LoadBalancing.BackendPart "web-backend" "web-neg"))
            assertEqual
                "the URL map needs every service it names"
                (map LoadBalancing.BackendServicePart ["web-backend", "web-slow-backend", "web-api-backend"])
                (depsOf full LoadBalancing.UrlMapPart)
            assertEqual
                "a certificate needs its authorizations"
                (map LoadBalancing.DnsAuthorizationPart ["web-cert-app-example-org", "web-cert-api-example-org"])
                (depsOf full (LoadBalancing.CertificatePart "web-cert"))
            assertEqual "the HTTPS proxy needs the map and the certificate" [LoadBalancing.UrlMapPart, LoadBalancing.CertificatePart "web-cert"] (depsOf full LoadBalancing.HttpsProxyPart)
            assertEqual "a rule needs its proxy and the address" [LoadBalancing.HttpsProxyPart, LoadBalancing.AddressPart] (depsOf full LoadBalancing.HttpsForwardingRulePart)
            assertEqual "without HTTPS there is no address to need" [LoadBalancing.HttpProxyPart] (depsOf alb LoadBalancing.ForwardingRulePart)
        , testCase "the balancer is a root over one node per resource, with the declared edges" $ do
            let dag = dagOf (LoadBalancing.applicationLoadBalancer silent ignoreTrack full)
            let parts = LoadBalancing.lbParts full
            assertEqual "one node per resource, and the root" (length parts + 1) (Map.size (Dag.dagNodes dag))
            let byHelp = Map.fromList [(act.extension.help, r) | (r, act) <- Map.toList (Dag.dagNodes dag)]
            let refsOf ps = Set.fromList [r | p <- ps, Just r <- [Map.lookup (LoadBalancing.partHelp p) byHelp]]
            let dependencies r = Set.fromList (Map.findWithDefault [] r (Dag.dagDependencies dag))
            assertEqual "helps tell the nodes apart" (length parts + 1) (Map.size byHelp)
            assertEqual "every resource is a node" (length parts) (Set.size (refsOf parts))
            mapM_
                ( \part ->
                    assertEqual
                        (show part.partId)
                        [refsOf [p | p <- parts, p.partId `elem` part.partDeps]]
                        (map dependencies (Set.toList (refsOf [part])))
                )
                parts
            assertEqual
                "the root depends on every resource"
                (Just (refsOf parts))
                (dependencies <$> Map.lookup "application load balancer web" byHelp)
        , testCase "prerequisites go under every resource, not only under the root" $ do
            let beforeRef = mkRef "test-before" ("x" :: Text.Text)
            let before = op "before" nodeps (\actions -> actions{help = "before", ref = beforeRef})
            let dag = dagOf (LoadBalancing.applicationLoadBalancerAfter [before] silent ignoreTrack alb)
            mapM_
                ( \(r, act) ->
                    assertBool
                        (Text.unpack act.extension.help)
                        (r == beforeRef || beforeRef `elem` Map.findWithDefault [] r (Dag.dagDependencies dag))
                )
                (Map.toList (Dag.dagNodes dag))
        , testCase "one resource's node is the balancer's own" $ do
            let part = LoadBalancing.applicationLoadBalancerPart [] silent ignoreTrack full (LoadBalancing.DnsAuthorizationPart "web-cert-app-example-org")
            case part of
                Nothing -> assertBool "no such node" False
                Just o -> do
                    let dag = dagOf (LoadBalancing.applicationLoadBalancer silent ignoreTrack full `inject` o)
                    assertEqual "nothing new" (length (LoadBalancing.lbParts full) + 1) (Map.size (Dag.dagNodes dag))
                    assertEqual "nothing conflicting" 0 (length (Dag.dagConflicts dag))
                    assertEqual "an authorization stands alone" 1 (Map.size (Dag.dagNodes (dagOf o)))
            assertBool
                "a resource the declaration does not have"
                (null (LoadBalancing.applicationLoadBalancerPart [] silent ignoreTrack alb LoadBalancing.AddressPart))
        , testCase "one resource's own prerequisites go under that resource alone: a backend bucket after its storage bucket" $ do
            let bucketed = full{LoadBalancing.albBuckets = [LoadBalancing.BackendBucket "site" "example-site", LoadBalancing.BackendBucket "docs" "example-docs"]}
            let storageRef gcs = mkRef "test-storage" (gcs :: Text.Text)
            let storage gcs = op "storage" nodeps (\actions -> actions{help = "storage " <> gcs, ref = storageRef gcs})
            let needs = LoadBalancing.afterStorageBuckets bucketed (\b -> [storage b.backendBucketGcsBucket])
            assertEqual "" (LoadBalancing.BackendBucketPart "web-site-bucket") (LoadBalancing.backendBucketPart bucketed "site")
            assertEqual "only the buckets are spoken for" [[], []] (map (map (const ()) . needs) [LoadBalancing.UrlMapPart, LoadBalancing.BackendBucketPart "web-nope-bucket"])
            let dag = dagOf (LoadBalancing.applicationLoadBalancerWith needs [] silent ignoreTrack bucketed)
            let dependants gcs = [act.extension.help | (r, act) <- Map.toList (Dag.dagNodes dag), storageRef gcs `elem` Map.findWithDefault [] r (Dag.dagDependencies dag)]
            assertEqual "" ["backend bucket web-site-bucket"] (dependants "example-site")
            assertEqual "" ["backend bucket web-docs-bucket"] (dependants "example-docs")
            assertEqual "the two storage nodes and nothing else are new" (length (LoadBalancing.lbParts bucketed) + 3) (Map.size (Dag.dagNodes dag))
            -- the node handed back for the bucket is that very node, with its prerequisite
            case LoadBalancing.applicationLoadBalancerPartWith needs [] silent ignoreTrack bucketed (LoadBalancing.backendBucketPart bucketed "site") of
                Nothing -> assertBool "no such node" False
                Just o -> do
                    let both = dagOf (LoadBalancing.applicationLoadBalancerWith needs [] silent ignoreTrack bucketed `inject` o)
                    assertEqual "nothing new" (Map.size (Dag.dagNodes dag)) (Map.size (Dag.dagNodes both))
                    assertEqual "nothing conflicting" 0 (length (Dag.dagConflicts both))
                    assertEqual "the bucket and its storage" 2 (Map.size (Dag.dagNodes (dagOf o)))
            -- and without the function the balancer is the one it was
            assertEqual
                ""
                (Dag.dagDependencies (dagOf (LoadBalancing.applicationLoadBalancer silent ignoreTrack bucketed)))
                (Dag.dagDependencies (dagOf (LoadBalancing.applicationLoadBalancerWith (const []) [] silent ignoreTrack bucketed)))
        , testCase "an invalid declaration is every node's Failure and every node's refusal, before any call" $ do
            let bad = alb{LoadBalancing.albHostRules = [LoadBalancing.HostRule ["x.example.org"] (LoadBalancing.NamedService "nope") []]}
            mapM_
                ( \act -> do
                    v <- act.extension.check
                    assertBool (Text.unpack act.extension.help <> ": " <> show v) (isFailure v)
                    r <- try act.extension.up :: IO (Either LoadBalancing.InvalidLoadBalancer ())
                    assertBool (Text.unpack act.extension.help) (either (const True) (const False) r)
                )
                (Map.elems (Dag.dagNodes (dagOf (LoadBalancing.applicationLoadBalancer silent ignoreTrack bad))))
        , testCase "a bucket route is every node's Failure and every node's refusal, before any call; without the rule, no node refuses" $ do
            let nodesOf a = Map.elems (Dag.dagNodes (dagOf (LoadBalancing.applicationLoadBalancer silent ignoreTrack a)))
            -- no gcloud is reachable from these nodes' up (ignoreTrack) nor
            -- needed by their check: a refusal is decided before either
            mapM_
                ( \act -> do
                    v <- act.extension.check
                    case v of
                        Failure t -> assertBool (Text.unpack t) ("invalid load balancer: a rule routes to a backend bucket (hosts static.example.org to web-site-bucket)" `isInfixOf` Text.unpack t)
                        other -> assertBool (Text.unpack act.extension.help <> ": " <> show other) False
                    r <- try act.extension.up :: IO (Either LoadBalancing.InvalidLoadBalancer ())
                    case r of
                        Left (LoadBalancing.InvalidLoadBalancer [t]) -> assertBool (Text.unpack t) ("drop the rule from the declaration" `isInfixOf` Text.unpack t)
                        other -> assertBool (Text.unpack act.extension.help <> ": " <> show other) False
                )
                (nodesOf site)
            assertEqual "the URL map and the bucket are among them" 2 (length [() | act <- nodesOf site, act.extension.help `elem` ["URL map web-url-map", "backend bucket web-site-bucket"]])
            -- the declaration that repairs: the same nodes, none refusing
            assertEqual "" [] (LoadBalancing.albProblems unrouted)
            assertEqual "" (length (nodesOf site)) (length (nodesOf unrouted))
        , testCase "each resource's scripts parse as bash" $
            mapM_
                ( \sc -> do
                    (code, _, err) <- readProcessWithExitCode "bash" ["-n", "-c", Text.unpack sc] ""
                    assertEqual err ExitSuccess code
                )
                [ render full part
                | part <- LoadBalancing.lbParts full
                , render <- [LoadBalancing.renderPartUpScript, LoadBalancing.renderPartCheckScript, LoadBalancing.renderPartDownScript]
                ]
        ]
    -- everything a declaration renders, part by part and as a whole
    -- the line turning gcloud's prompts off, which every script run by bash
    -- now starts with, is not part of what these checksums were taken of
    unprompted :: String -> String
    unprompted sc = case break (== '\n') sc of
        (first, _ : rest) | first == Text.unpack Core.disablePromptsLine -> rest
        _ -> sc
    pinned :: LoadBalancing.ApplicationLoadBalancer -> String
    -- ... but for the leftovers part, which has tests of its own: its lines
    -- are taken out of the whole scripts, so that these checksums are of the
    -- scripts as they were before that part existed.
    pinned a =
        unlines
            ( [ without LoadBalancing.partUp (unprompted (createScript a))
              , without LoadBalancing.partCheck (Text.unpack (LoadBalancing.renderLbCheckScript a))
              , unprompted (deleteScript a)
              , show (encode (LoadBalancing.renderUrlMap a))
              ]
                <> concat
                    [ [show p.partId, show p.partDeps, Text.unpack p.partHelp, show p.partNotes]
                        <> map Text.unpack (p.partUp <> p.partCheck <> p.partDown)
                    | p <- LoadBalancing.lbParts a
                    , p.partId /= LoadBalancing.LeftoversPart
                    ]
            )
      where
        without field sc = unlines (cut (concat [map Text.unpack (field p) | p <- LoadBalancing.lbParts a, p.partId == LoadBalancing.LeftoversPart]) (lines sc))
        cut needle hay
            | null needle = hay
            | needle `isPrefixOf` hay = drop (length needle) hay
            | otherwise = case hay of
                [] -> []
                (l : ls) -> l : cut needle ls
    fnv1a :: String -> Word64
    fnv1a = foldl' (\h c -> (h `xor` fromIntegral (fromEnum c)) * 1099511628211) 14695981039346656037
    svcUrl :: Text.Text -> Text.Text
    svcUrl n = "https://www.googleapis.com/compute/v1/projects/p/regions/europe-west1/backendServices/" <> n
    inOrder :: [String] -> String -> Bool
    inOrder [] _ = True
    inOrder (w : ws) hay = case breakOn w hay of
        Nothing -> False
        Just rest -> inOrder ws rest
    breakOn :: String -> String -> Maybe String
    breakOn w hay = case [drop (length w) t | t <- tails hay, w `isPrefixOf` t] of
        (rest : _) -> Just rest
        [] -> Nothing
    deleteScript a = case processArgs (prepare LoadBalancing.loadBalancingCommand (LoadBalancing.LbDelete a)) of
        (_ : s : _) -> s
        other -> error (show other)
    withFakeGcloud :: ((String -> IO (ExitCode, String, String)) -> IO [String] -> IO a) -> IO a
    withFakeGcloud body =
        withSystemTempDirectory "salmon-fake-gcloud" $ \dir -> do
            let fake = dir </> "gcloud.sh"
            let state = dir </> "state"
            let logFile = dir </> "mutations.log"
            createDirectory state
            writeFile logFile ""
            writeFile fake fakeGcloud
            path <- getEnv "PATH"
            -- A shell function that has bash /read/ the stand-in, rather
            -- than an executable on PATH: this suite runs its groups in
            -- parallel in one process, and exec'ing a file some other
            -- test's fork still holds open for writing is ETXTBSY.
            let run sc =
                    readCreateProcessWithExitCode
                        (proc "bash" ["-c", "gcloud() { bash \"$FAKE_GCLOUD\" \"$@\"; }\n" <> sc])
                            { env = Just [("PATH", path), ("FAKE_GCLOUD", fake), ("FAKE_GCLOUD_STATE", state), ("FAKE_GCLOUD_LOG", logFile)]
                            }
                        ""
            body run (lines <$> (readFile logFile >>= \c -> length c `seq` pure c))
    -- one VM, one instance group, two services on two ports
    shared =
        alb
            { LoadBalancing.albBackends = []
            , LoadBalancing.albServices =
                [ LoadBalancing.BackendService n [LoadBalancing.InstanceGroupBackend "ig" (LoadBalancing.InstanceGroupZone "europe-west1-b") [p]] (Just (LoadBalancing.HealthCheck ("hc-" <> n) p)) Nothing
                | (n, p) <- [("a", 4272), ("b", 4273)]
                ]
            , LoadBalancing.albHostRules =
                [ LoadBalancing.HostRule [n <> ".example.org"] (LoadBalancing.NamedService n) []
                | n <- ["a", "b"]
                ]
            }
    full =
        alb
            { LoadBalancing.albBackends = [LoadBalancing.InstanceGroupBackend "ig" (LoadBalancing.InstanceGroupZone "europe-west1-b") [8080]]
            , LoadBalancing.albTimeoutSec = Just 60
            , LoadBalancing.albServices =
                [ LoadBalancing.BackendService
                    "slow"
                    [LoadBalancing.InstanceGroupBackend "ig-slow" (LoadBalancing.InstanceGroupZone "europe-west1-c") [9090]]
                    (Just (LoadBalancing.HealthCheck "hc" 8080))
                    (Just 3600)
                , LoadBalancing.BackendService "api" [LoadBalancing.CloudRunBackend "api-svc"] Nothing Nothing
                ]
            , LoadBalancing.albHostRules =
                [ LoadBalancing.HostRule
                    ["app.example.org", "www.example.org"]
                    LoadBalancing.DefaultService
                    [LoadBalancing.PathRule ["/events/*", "/poll"] (LoadBalancing.NamedService "slow") LoadBalancing.KeepPath]
                , LoadBalancing.HostRule ["api.example.org"] (LoadBalancing.NamedService "api") []
                ]
            , LoadBalancing.albCertificates = [LoadBalancing.ManagedCertificate "web-cert" ["app.example.org", "api.example.org"]]
            }
    -- the same balancer serving a bucket on one host, redirecting a path of it, and its apex to www
    site = siteTo "www.example.org"
    siteTo www =
        full
            { LoadBalancing.albBuckets = [LoadBalancing.BackendBucket "site" "example-site"]
            , LoadBalancing.albHostRules =
                full.albHostRules
                    <> [ LoadBalancing.HostRule
                            ["static.example.org"]
                            (LoadBalancing.NamedBucket "site")
                            [LoadBalancing.PathRule ["/old/*"] (LoadBalancing.RedirectTo (LoadBalancing.Redirect Nothing (Just "/new") False LoadBalancing.Found)) LoadBalancing.KeepPath]
                       , LoadBalancing.HostRule ["example.org"] (LoadBalancing.RedirectTo (LoadBalancing.redirectToHost www)) []
                       ]
            }
    -- one address in front of a Cloud Run service replicated in three regions
    replicated =
        LoadBalancing.globalHttpLoadBalancer
            "web"
            (Core.Project "p")
            (Core.Region "europe-west1")
            [(Core.Region r, "api") | r <- ["europe-west1", "us-central1", "asia-east1"]]
    -- every feature, made global: instance groups, a plain Cloud Run backend, a certificate, a bucket
    globalFull =
        site
            { LoadBalancing.albScope = LoadBalancing.GlobalBalancer
            , LoadBalancing.albNetwork = Nothing
            , LoadBalancing.albBucketRoutes = LoadBalancing.AllowBucketRoutesKnownToHaveBrokenALiveBalancer
            , LoadBalancing.albServices =
                site.albServices
                    <> [ LoadBalancing.BackendService
                            "eu-us"
                            [ LoadBalancing.CloudRunBackendIn (Core.Region "europe-west1") "svc-eu"
                            , LoadBalancing.CloudRunBackendIn (Core.Region "us-east1") "svc-us"
                            ]
                            Nothing
                            Nothing
                       ]
            , LoadBalancing.albHttp = LoadBalancing.RedirectToHttps LoadBalancing.MovedPermanently
            }
    globalTests =
        [ testCase "a regional declaration is what httpLoadBalancer always made" $
            assertEqual "" LoadBalancing.RegionalBalancer (LoadBalancing.httpLoadBalancer "web" (Core.Project "p") (Core.Region "europe-west1") [] Nothing).albScope
        , testCase "replicas in three regions are one backend service with a NEG in each, attached one after the other" $ do
            assertEqual "" [] (LoadBalancing.albProblems replicated)
            let negs = ["web-neg-europe-west1", "web-neg-us-central1", "web-neg-asia-east1"]
            assertEqual
                ""
                ( [LoadBalancing.BackendServicePart "web-backend"]
                    <> concat [[LoadBalancing.NetworkEndpointGroupPart n, LoadBalancing.BackendPart "web-backend" n] | n <- negs]
                    <> [LoadBalancing.UrlMapPart, LoadBalancing.HttpProxyPart, LoadBalancing.ForwardingRulePart, LoadBalancing.LeftoversPart]
                )
                (map LoadBalancing.partId (LoadBalancing.lbParts replicated))
            assertEqual
                "two add-backend on one service never run at once"
                [LoadBalancing.BackendServicePart "web-backend", LoadBalancing.NetworkEndpointGroupPart "web-neg-us-central1", LoadBalancing.BackendPart "web-backend" "web-neg-europe-west1"]
                (concat [p.partDeps | p <- LoadBalancing.lbParts replicated, p.partId == LoadBalancing.BackendPart "web-backend" "web-neg-us-central1"])
        , testCase "the resources are global, the NEGs in their own regions" $ do
            let sc = createScript replicated
            mapM_
                (\w -> assertBool (w <> "\n" <> sc) (w `isInfixOf` sc))
                [ "backend-services create 'web-backend' --project=\"$PROJECT\" --global --protocol=HTTP --load-balancing-scheme=EXTERNAL_MANAGED"
                , "network-endpoint-groups create 'web-neg-us-central1' --project=\"$PROJECT\" --region='us-central1' --network-endpoint-type=serverless --cloud-run-service='api'"
                , "backend-services add-backend 'web-backend' --project=\"$PROJECT\" --global --network-endpoint-group='web-neg-asia-east1' --network-endpoint-group-region='asia-east1'"
                , "url-maps create 'web-url-map' --project=\"$PROJECT\" --global --default-service='web-backend'"
                , "target-http-proxies create 'web-proxy' --project=\"$PROJECT\" --global --url-map='web-url-map' --global-url-map"
                , "forwarding-rules create 'web-fw' --project=\"$PROJECT\" --global --load-balancing-scheme=EXTERNAL_MANAGED --target-http-proxy='web-proxy' --global-target-http-proxy --ports=80"
                ]
        , testCase "with every feature, nothing but a plain Cloud Run backend's NEG is addressed in $REGION" $ do
            assertEqual "" [] (LoadBalancing.albProblems globalFull)
            let scripts =
                    [ (p.partId, l)
                    | p <- LoadBalancing.lbParts globalFull
                    , l <- p.partUp <> p.partCheck <> p.partDown
                    , "REGION" `Text.isInfixOf` l
                    ]
            assertEqual
                (unlines (map show scripts))
                [LoadBalancing.NetworkEndpointGroupPart "web-api-neg", LoadBalancing.BackendPart "web-api-backend" "web-api-neg"]
                (nub (map fst scripts))
            let sc = createScript globalFull
            mapM_
                (\w -> assertBool (w <> "\n" <> sc) (w `isInfixOf` sc))
                [ "health-checks create tcp 'hc' --project=\"$PROJECT\" --global --port=8080"
                , "--health-checks='hc' --global-health-checks"
                , "addresses create 'web-ip' --project=\"$PROJECT\" --global"
                , "--address='web-ip' --global-address"
                , "certificates create 'web-cert' --project=\"$PROJECT\" --location=global"
                , "dns-authorizations create 'web-cert-app-example-org' --project=\"$PROJECT\" --location=global"
                , "target-https-proxies create 'web-https-proxy' --project=\"$PROJECT\" --global --url-map='web-url-map' --global-url-map --certificate-manager-certificates='web-cert'"
                , "--target-https-proxy='web-https-proxy' --global-target-https-proxy --ports=443"
                , "backend-buckets create 'web-site-bucket' --project=\"$PROJECT\" --global --gcs-bucket-name='example-site'\n"
                , "network-endpoint-groups create 'web-api-neg' --project=\"$PROJECT\" --region=\"$REGION\""
                , "url-maps import 'web-http-redirect-url-map' --project=\"$PROJECT\" --global"
                ]
            assertBool sc (not ("--network=" `isInfixOf` sc))
            assertBool "the URL map names global backend services" ("/projects/p/global/backendServices/web-backend" `isInfixOf` sc)
            assertBool "and global backend buckets" ("/projects/p/global/backendBuckets/web-site-bucket" `isInfixOf` sc)
        , testCase "rendered global scripts parse as bash" $
            mapM_
                ( \sc -> do
                    (code, _, err) <- readProcessWithExitCode "bash" ["-n", "-c", Text.unpack sc] ""
                    assertEqual err ExitSuccess code
                )
                [ render a part
                | a <- [replicated, globalFull]
                , part <- LoadBalancing.lbParts a
                , render <- [LoadBalancing.renderPartUpScript, LoadBalancing.renderPartCheckScript, LoadBalancing.renderPartDownScript]
                ]
        , testCase "a global balancer is another balancer than a regional one of the same name" $ do
            let regional = replicated{LoadBalancing.albScope = LoadBalancing.RegionalBalancer, LoadBalancing.albBackends = [LoadBalancing.CloudRunBackend "api"]}
            let refs a = Map.keysSet (Dag.dagNodes (dagOf (LoadBalancing.applicationLoadBalancer silent ignoreTrack a)))
            assertEqual "" Set.empty (Set.intersection (refs regional) (refs replicated))
            let dag = dagOf (LoadBalancing.applicationLoadBalancer silent ignoreTrack replicated)
            assertEqual "one node per resource, and the root" (length (LoadBalancing.lbParts replicated) + 1) (Map.size (Dag.dagNodes dag))
            assertEqual "nothing conflicting" 0 (length (Dag.dagConflicts dag))
            assertBool "" (any (\act -> act.extension.help == "global application load balancer web") (Map.elems (Dag.dagNodes dag)))
        , testCase "what a regional balancer cannot do, and two NEGs in one region, are problems" $ do
            let elsewhere = replicated{LoadBalancing.albScope = LoadBalancing.RegionalBalancer}
            let problems a = unlines (map Text.unpack (LoadBalancing.albProblems a))
            assertBool (problems elsewhere) ("cannot send to Cloud Run in another region: api in us-central1" `isInfixOf` problems elsewhere)
            assertBool (problems elsewhere) (not ("api in europe-west1" `isInfixOf` problems elsewhere))
            let twice = replicated{LoadBalancing.albBackends = replicated.albBackends <> [LoadBalancing.CloudRunBackend "other"]}
            assertBool (problems twice) ("web-backend has several Cloud Run backends in europe-west1" `isInfixOf` problems twice)
            let networked = replicated{LoadBalancing.albNetwork = Just "default"}
            assertBool (problems networked) ("a global load balancer takes no network" `isInfixOf` problems networked)
            assertEqual "" [] (LoadBalancing.albProblems replicated{LoadBalancing.albScope = LoadBalancing.RegionalBalancer, LoadBalancing.albBackends = take 1 replicated.albBackends})
        , testCase "against a stand-in gcloud: up creates every region's NEG once, the check then passes, down removes them" $
            withFakeGcloud $ \run mutations -> do
                first <- mutationsOf run mutations (createScript replicated)
                mapM_
                    (\w -> assertBool (w <> "\n" <> unlines first) (w `elem` first))
                    ["network-endpoint-groups create web-neg-" <> r | r <- ["europe-west1", "us-central1", "asia-east1"]]
                assertEqual (unlines first) 3 (length (filter ("add-backend" `isInfixOf`) first))
                second <- mutationsOf run mutations (createScript replicated)
                assertBool (unlines second) (not (any (\l -> " create " `isInfixOf` l || "add-backend" `isInfixOf` l) second))
                (_, verdict) <- wholeVerdict run replicated
                assertEqual "" Success verdict
                gone <- mutationsOf run mutations (deleteScript replicated)
                assertEqual (unlines gone) 3 (length (filter ("remove-backend" `isInfixOf`) gone))
                assertEqual (unlines gone) 3 (length (filter ("network-endpoint-groups delete" `isInfixOf`) gone))
        ]
    -- 'full' (instance groups, Cloud Run, a managed certificate) made internal
    internalFull = full{LoadBalancing.albScheme = LoadBalancing.InternalManaged "clients"}
    internalPlain =
        LoadBalancing.internalHttpLoadBalancer
            "web"
            (Core.Project "p")
            (Core.Region "europe-west1")
            "default"
            "clients"
            [LoadBalancing.InstanceGroupBackend "ig" (LoadBalancing.InstanceGroupZone "europe-west1-b") [8080]]
            (Just (LoadBalancing.HealthCheck "hc" 8080))
    internalTests =
        [ testCase "a declaration is external unless it says otherwise" $ do
            assertEqual "" LoadBalancing.ExternalManaged (LoadBalancing.httpLoadBalancer "web" (Core.Project "p") (Core.Region "europe-west1") [] Nothing).albScheme
            assertEqual "" LoadBalancing.ExternalManaged alb.albScheme
        , testCase "an internal balancer is the same parts and edges as its external twin" $ do
            assertEqual "" [] (LoadBalancing.albProblems internalFull)
            assertEqual "" [] (LoadBalancing.albProblems internalPlain)
            let shape a = [(p.partId, p.partDeps) | p <- LoadBalancing.lbParts a]
            assertEqual "" (shape full) (shape internalFull)
        , testCase "its backend services and rules say INTERNAL_MANAGED, its rules and address are in its subnet" $ do
            let sc = createScript internalFull
            assertBool sc (not ("EXTERNAL_MANAGED" `isInfixOf` sc))
            mapM_
                (\w -> assertBool (w <> "\n" <> sc) (w `isInfixOf` sc))
                [ "backend-services create 'web-backend' --project=\"$PROJECT\" --region=\"$REGION\" --protocol=HTTP --port-name='web-backend' --load-balancing-scheme=INTERNAL_MANAGED"
                , "backend-services create 'web-api-backend' --project=\"$PROJECT\" --region=\"$REGION\" --protocol=HTTP --load-balancing-scheme=INTERNAL_MANAGED"
                , "addresses create 'web-ip' --project=\"$PROJECT\" --region=\"$REGION\" --subnet='clients' --purpose=SHARED_LOADBALANCER_VIP"
                , "forwarding-rules create 'web-fw' --project=\"$PROJECT\" --region=\"$REGION\" --load-balancing-scheme=INTERNAL_MANAGED --network='default' --subnet='clients' --subnet-region=\"$REGION\" --address='web-ip' --address-region=\"$REGION\" --target-http-proxy='web-proxy'"
                , "forwarding-rules create 'web-https-fw' --project=\"$PROJECT\" --region=\"$REGION\" --load-balancing-scheme=INTERNAL_MANAGED --network='default' --subnet='clients' --subnet-region=\"$REGION\" --address='web-ip' --address-region=\"$REGION\" --target-https-proxy='web-https-proxy'"
                ]
            let plain = createScript internalPlain
            assertBool plain ("--subnet='clients' --subnet-region=\"$REGION\" --target-http-proxy='web-proxy'" `isInfixOf` plain)
            assertBool "no address to reserve without a certificate" (not ("addresses create" `isInfixOf` plain))
        , testCase "an external declaration's scripts carry no scheme check" $ do
            let lines' a = concat [p.partUp <> p.partCheck | p <- LoadBalancing.lbParts a]
            assertBool "" (not (any ("loadBalancingScheme" `Text.isInfixOf`) (lines' full)))
            assertBool "" (any ("loadBalancingScheme" `Text.isInfixOf`) (lines' internalFull))
        , testCase "the root says it is internal, and its notes say on which subnet" $ do
            let dag = dagOf (LoadBalancing.applicationLoadBalancer silent ignoreTrack internalPlain)
            let roots = [act | act <- Map.elems (Dag.dagNodes dag), act.extension.help == "internal application load balancer web"]
            assertEqual "" 1 (length roots)
            assertBool "" (all (\act -> "internal (INTERNAL_MANAGED) on subnet clients" `elem` act.extension.notes) roots)
            assertEqual "nothing conflicting" 0 (length (Dag.dagConflicts dag))
        , testCase "what an internal balancer cannot be is a problem" $ do
            let problems a = unlines (map Text.unpack (LoadBalancing.albProblems a))
            let global = internalPlain{LoadBalancing.albScope = LoadBalancing.GlobalBalancer, LoadBalancing.albNetwork = Nothing}
            assertBool (problems global) ("an internal load balancer is regional here" `isInfixOf` problems global)
            let unnetworked = internalPlain{LoadBalancing.albNetwork = Nothing}
            assertBool (problems unnetworked) ("an internal load balancer needs albNetwork" `isInfixOf` problems unnetworked)
            let unsubnetted = internalPlain{LoadBalancing.albScheme = LoadBalancing.InternalManaged ""}
            assertBool (problems unsubnetted) ("an internal load balancer names no subnet" `isInfixOf` problems unsubnetted)
            let bucketed = internalPlain{LoadBalancing.albBuckets = [LoadBalancing.BackendBucket "site" "example-site"]}
            assertBool (problems bucketed) ("an internal load balancer takes no backend bucket" `isInfixOf` problems bucketed)
        , testCase "rendered internal scripts parse as bash" $
            mapM_
                ( \sc -> do
                    (code, _, err) <- readProcessWithExitCode "bash" ["-n", "-c", Text.unpack sc] ""
                    assertEqual err ExitSuccess code
                )
                [ render a part
                | a <- [internalFull, internalPlain]
                , part <- LoadBalancing.lbParts a
                , render <- [LoadBalancing.renderPartUpScript, LoadBalancing.renderPartCheckScript, LoadBalancing.renderPartDownScript]
                ]
        , testCase "against a stand-in gcloud: up, a second up that creates nothing, the check passes, down removes it" $
            withFakeGcloud $ \run mutations -> do
                first <- mutationsOf run mutations (createScript internalFull)
                mapM_
                    (\w -> assertBool (w <> "\n" <> unlines first) (w `elem` first))
                    ["backend-services create web-backend", "addresses create web-ip", "forwarding-rules create web-fw", "forwarding-rules create web-https-fw"]
                second <- mutationsOf run mutations (createScript internalFull)
                assertBool (unlines second) (not (any (" create " `isInfixOf`) second))
                (out, verdict) <- wholeVerdict run internalFull
                assertEqual out Success verdict
                gone <- mutationsOf run mutations (deleteScript internalFull)
                assertBool (unlines gone) ("forwarding-rules delete web-https-fw" `elem` gone)
                assertBool (unlines gone) ("backend-services delete web-backend" `elem` gone)
        , testCase "against a stand-in gcloud: an external balancer of the same name is a problem the internal up refuses" $
            withFakeGcloud $ \run mutations -> do
                _ <- mutationsOf run mutations (createScript full)
                (out, verdict) <- wholeVerdict run internalFull
                assertBool out (isFailure verdict)
                assertBool out ("PROBLEM backend-services web-backend has scheme EXTERNAL_MANAGED" `isInfixOf` out)
                assertBool out ("PROBLEM forwarding-rules web-fw has scheme EXTERNAL_MANAGED" `isInfixOf` out)
                (code, _, err) <- run (createScript internalFull)
                assertBool err (code /= ExitSuccess)
                assertBool err ("has scheme EXTERNAL_MANAGED, declared INTERNAL_MANAGED" `isInfixOf` err)
        ]
    -- a declaration as somebody who means to try a bucket route would write it
    allowing a = a{LoadBalancing.albBucketRoutes = LoadBalancing.AllowBucketRoutesKnownToHaveBrokenALiveBalancer}
    -- 'site' with the one rule that routes to the bucket dropped: bucket still declared, redirects kept
    unrouted = site{LoadBalancing.albHostRules = filter ((/= ["static.example.org"]) . LoadBalancing.hostRuleHosts) site.albHostRules}
    listening how = full{LoadBalancing.albHttp = how}
    -- the same balancer with one more service, on an instance group, under a health check of its own
    withExtra =
        full
            { LoadBalancing.albServices =
                full.albServices
                    <> [ LoadBalancing.BackendService
                            "extra"
                            [LoadBalancing.InstanceGroupBackend "ig-extra" (LoadBalancing.InstanceGroupZone "europe-west1-d") [9191]]
                            (Just (LoadBalancing.HealthCheck "hc-extra" 9191))
                            Nothing
                       ]
            , LoadBalancing.albHostRules = full.albHostRules <> [LoadBalancing.HostRule ["extra.example.org"] (LoadBalancing.NamedService "extra") []]
            }
    leftovers = LoadBalancing.LeftoversPart
    -- every resource's up but the leftovers part's, and that part's alone
    resourceLines a = unlines [Text.unpack l | p <- LoadBalancing.lbParts a, p.partId /= leftovers, l <- p.partUp]
    leftoverLines a = unlines [Text.unpack l | p <- LoadBalancing.lbParts a, p.partId == leftovers, l <- p.partUp <> p.partCheck]
    -- a balancer as a version before the leftovers part left it: nothing marked
    upBefore run mutations a =
        mutationsOf run mutations (unlines ["set -euo pipefail", "PROJECT='p'", "REGION='europe-west1'", "exists() { \"$@\" >/dev/null 2>&1; }", resourceLines a])
    deletes = filter (" delete " `isInfixOf`)
    listOf run what = do
        (_, out, _) <- run ("gcloud " <> what <> " list --format='value(name)' | sed 's|.*/||' | sort")
        pure (lines out)
    toHttps = listening (LoadBalancing.RedirectToHttps LoadBalancing.MovedPermanently)
    mutationsOf run mutations sc = do
        before <- length <$> mutations
        (code, _, err) <- run sc
        assertEqual err ExitSuccess code
        drop before <$> mutations
    wholeVerdict run a = do
        (code, out, err) <- run (Text.unpack (LoadBalancing.renderLbCheckScript a))
        pure (out <> err, LoadBalancing.interpretLbCheck code (Text.pack out))
    proxyMap run = do
        (_, out, _) <- run "gcloud compute target-http-proxies describe web-proxy --format='value(urlMap)' | sed 's|.*/||'"
        pure out
    -- the same balancer with its certificate named after its domain set, before and after one more host
    rotating = full{LoadBalancing.albCertificates = [LoadBalancing.DomainSetCertificate "web-cert" ["app.example.org", "api.example.org"]]}
    rotated = full{LoadBalancing.albCertificates = [LoadBalancing.DomainSetCertificate "web-cert" ["app.example.org", "api.example.org", "www.example.org"]]}
    certV1 = "web-cert-" <> LoadBalancing.domainSetTag ["app.example.org", "api.example.org"]
    certV2 = "web-cert-" <> LoadBalancing.domainSetTag ["app.example.org", "api.example.org", "www.example.org"]
    -- one part's up, and the mutating calls it made
    upPart run mutations a part =
        concat
            <$> mapM
                (mutationsOf run mutations . Text.unpack . LoadBalancing.renderPartUpScript a)
                [spec | spec <- LoadBalancing.lbParts a, spec.partId == part]
    partVerdict run a part =
        mapM
            ( \spec -> do
                (code, out, _) <- run (Text.unpack (LoadBalancing.renderPartCheckScript a spec))
                pure (LoadBalancing.interpretLbCheck code (Text.pack out))
            )
            [spec | spec <- LoadBalancing.lbParts a, spec.partId == part]
    isBash p = case cmdspec p of
        RawCommand "bash" ("-c" : _) -> True
        _ -> False
    createScript a = case processArgs (prepare LoadBalancing.loadBalancingCommand (LoadBalancing.LbCreate a)) of
        (_ : s : _) -> s
        other -> error (show other)
    script = createScript alb
    alb =
        LoadBalancing.ApplicationLoadBalancer
            { LoadBalancing.albName = "web"
            , LoadBalancing.albProject = Core.Project "p"
            , LoadBalancing.albRegion = Core.Region "europe-west1"
            , LoadBalancing.albNetwork = Just "default"
            , LoadBalancing.albBackends =
                [ LoadBalancing.InstanceGroupBackend "ig" (LoadBalancing.InstanceGroupZone "europe-west1-b") [8080, 8081]
                , LoadBalancing.CloudRunBackend "svc"
                ]
            , LoadBalancing.albHealthCheck = Just (LoadBalancing.HealthCheck "hc" 8080)
            , LoadBalancing.albTimeoutSec = Nothing
            , LoadBalancing.albServices = []
            , LoadBalancing.albHostRules = []
            , LoadBalancing.albCertificates = []
            , LoadBalancing.albBuckets = []
            , LoadBalancing.albBucketRoutes = LoadBalancing.RefuseBucketRoutes
            , LoadBalancing.albHttp = LoadBalancing.HttpCreatedOnce
            , LoadBalancing.albScope = LoadBalancing.RegionalBalancer
            , LoadBalancing.albScheme = LoadBalancing.ExternalManaged
            }

{- | A stand-in for @gcloud@: resources are files named
@\<collection\>.\<name\>@ under @$FAKE_GCLOUD_STATE@, and every call that
would change something is appended to @$FAKE_GCLOUD_LOG@. It answers only
the calls "Salmon.Builtin.Nodes.Gcp.LoadBalancing"'s scripts make, and its
@--format@ output is this module's guess at gcloud's, not a recording.
-}
fakeGcloud :: String
fakeGcloud =
    unlines
        [ "#!/usr/bin/env bash"
        , "set -euo pipefail"
        , "S=\"$FAKE_GCLOUD_STATE\""
        , "coll=\"$2\"; verb=\"$3\"; name=\"$4\""
        , "if [ \"$verb\" = create ] || [ \"$verb\" = update ]; then if [ \"$name\" = tcp ]; then name=\"$5\"; fi; fi"
        , -- a managed instance group, which only the leftovers part lists
          "if [ \"$coll\" = instance-groups ] && [ \"$verb\" = managed ]; then coll=instance-groups-managed; verb=\"$4\"; name=\"${5:-}\"; fi"
        , "format=''; group=''; timeout=''; portname=''; namedports=''; domains=''; certs=''; gcs=''; urlmap=''; desc=''; authz=''; hc=''; scheme=''"
        , "for a in \"$@\"; do case \"$a\" in"
        , "  --format=*) format=\"${a#--format=}\";;"
        , "  --instance-group=*) group=\"/instanceGroups/${a#--instance-group=}\";;"
        , "  --network-endpoint-group=*) group=\"/networkEndpointGroups/${a#--network-endpoint-group=}\";;"
        , "  --timeout=*) timeout=\"${a#--timeout=}\";;"
        , "  --port-name=*) portname=\"${a#--port-name=}\";;"
        , "  --named-ports=*) namedports=\"${a#--named-ports=}\";;"
        , "  --domains=*) domains=\"${a#--domains=}\";;"
        , "  --certificate-manager-certificates=*) certs=\"${a#--certificate-manager-certificates=}\";;"
        , "  --ssl-certificates=*) certs=\"${a#--ssl-certificates=}\";;"
        , "  --gcs-bucket-name=*) gcs=\"${a#--gcs-bucket-name=}\";;"
        , "  --url-map=*) urlmap=\"${a#--url-map=}\";;"
        , "  --description=*) desc=\"${a#--description=}\";;"
        , "  --dns-authorizations=*) authz=\"${a#--dns-authorizations=}\";;"
        , "  --health-checks=*) hc=\"${a#--health-checks=}\";;"
        , "  --load-balancing-scheme=*) scheme=\"${a#--load-balancing-scheme=}\";;"
        , "esac; done"
        , "f=\"$S/$coll.$name\""
        , "mutate() { echo \"$coll $verb $name\" >> \"$FAKE_GCLOUD_LOG\"; }"
        , -- a proxy lists its certificates by path, as (it is assumed) the real one does
          "served() { for p in \"$S\"/target-https-proxies.*.certs; do [ -e \"$p\" ] && tr ',' '\\n' < \"$p\"; done; true; }"
        , -- a test can have one call fail: FAKE_GCLOUD_FAIL='certificates list',
          -- or one resource's: FAKE_GCLOUD_FAIL='certificates describe cust-cert'
          "if [ \"${FAKE_GCLOUD_FAIL:-}\" = \"$coll $verb\" ] || [ \"${FAKE_GCLOUD_FAIL:-}\" = \"$coll $verb $name\" ]; then echo \"FAILED $coll $verb\" >&2; exit 1; fi"
        , "case \"$verb\" in"
        , "  describe)"
        , "    [ \"$coll\" = instance-groups ] && exit 0"
        , "    [ -e \"$f\" ] || { echo \"NOT_FOUND $coll $name\" >&2; exit 1; }"
        , "    case \"$format\" in"
        , "      'value(backends[].group)') paste -sd';' \"$f.backends\" 2>/dev/null || true;;"
        , "      'value(timeoutSec)') cat \"$f.timeout\" 2>/dev/null || echo 30;;"
        , "      'value(portName)') cat \"$f.portname\" 2>/dev/null || echo http;;"
        , "      'value(managed.state)') cat \"$f.state\" 2>/dev/null || echo ACTIVE;;"
        , "      'value(managed.domains)') tr ',' ';' < \"$f.domains\" 2>/dev/null || true;;"
        , "      'value(managed.authorizationAttemptInfo[].state)') cat \"$f.attempts\" 2>/dev/null || echo AUTHORIZED;;"
        , "      'value(expireTime)') cat \"$f.expire\" 2>/dev/null || true;;"
        , "      'value(sslCertificates)') tr ',' '\\n' < \"$f.certs\" 2>/dev/null | sed 's|^|//certificatemanager.googleapis.com/projects/p/locations/r/certificates/|' | paste -sd';' || true;;"
        , "      'value(hostRules[].hosts)') grep -o '\"hosts\":\\[[^]]*\\]' \"$f\" | sed -e 's/\"hosts\"://' -e 's/[]\\[\"]//g' | paste -sd';' || true;;"
        , "      'value(IPAddress)') echo 203.0.113.7;;"
        , "      'value(bucketName)') cat \"$f.gcs\" 2>/dev/null || true;;"
        , "      'value(type)') cat \"$f.type\" 2>/dev/null || echo TCP;;"
        , "      'value(loadBalancingScheme)') cat \"$f.scheme\" 2>/dev/null || true;;"
        , -- a proxy names its map by URL, as (it is assumed) the real one does
          "      'value(urlMap)') echo \"https://www.googleapis.com/compute/v1/projects/p/regions/r/urlMaps/$(cat \"$f.urlmap\" 2>/dev/null)\";;"
        , "      'value(description)') if [ -e \"$f.description\" ]; then cat \"$f.description\"; exit 0; fi; grep -o '\"description\":\"[^\"]*\"' \"$f\" | sed -e 's/\"description\"://' -e 's/\"//g' || true;;"
        , "    esac;;"
        , "  create) [ -e \"$f\" ] && { echo \"ALREADY_EXISTS $coll $name\" >&2; exit 1; }; mutate; : > \"$f\"; if [ -n \"$portname\" ]; then echo \"$portname\" > \"$f.portname\"; fi"
        , "    if [ -n \"$certs\" ]; then echo \"$certs\" > \"$f.certs\"; fi"
        , "    if [ -n \"$gcs\" ]; then echo \"$gcs\" > \"$f.gcs\"; fi"
        , "    if [ -n \"$urlmap\" ]; then echo \"$urlmap\" > \"$f.urlmap\"; fi"
        , "    if [ -n \"$desc\" ]; then echo \"$desc\" > \"$f.description\"; fi"
        , "    if [ -n \"$authz\" ]; then echo \"$authz\" > \"$f.authz\"; fi"
        , "    if [ -n \"$hc\" ]; then echo \"$hc\" > \"$f.hc\"; fi"
        , "    if [ -n \"$scheme\" ]; then echo \"$scheme\" > \"$f.scheme\"; fi"
        , -- a new certificate is not issued at once, when the test says so
          "    if [ -n \"$domains\" ]; then echo \"$domains\" > \"$f.domains\"; echo \"${FAKE_GCLOUD_NEW_CERT_STATE:-ACTIVE}\" > \"$f.state\"; fi;;"
        , -- the listings the leftovers part reads; like the rest, a guess at gcloud's output
          "  list) for c in \"$S\"/\"$coll\".*; do n=\"${c##*/}\"; n=\"${n#\"$coll\".}\"; case \"$n\" in *.*|'*') continue;; esac"
        , "    case \"$format\" in"
        , "      'value(name,description)') printf '%s\\t%s\\n' \"projects/p/locations/r/$coll/$n\" \"$(cat \"$c.description\" 2>/dev/null || true)\";;"
        , "      json) cat \"$c\"; echo;;"
        , "      'value(sslCertificates,certificateManagerCertificates)') tr ',' '\\n' < \"$c.certs\" 2>/dev/null | sed 's|^|//certificatemanager.googleapis.com/projects/p/locations/r/certificates/|' | paste -sd';' || true;;"
        , "      'value(urlMap)') echo \"https://www.googleapis.com/compute/v1/projects/p/regions/europe-west1/urlMaps/$(cat \"$c.urlmap\" 2>/dev/null)\";;"
        , "      'value(managed.dnsAuthorizations)') tr ',' '\\n' < \"$c.authz\" 2>/dev/null | sed 's|^|projects/p/locations/r/dnsAuthorizations/|' | paste -sd';' || true;;"
        , "      'value(healthChecks)'|'value(autoHealingPolicies[].healthCheck)') sed 's|^|https://www.googleapis.com/compute/v1/projects/p/regions/europe-west1/healthChecks/|' \"$c.hc\" 2>/dev/null | paste -sd';' || true;;"
        , "      *) echo \"projects/p/locations/r/$coll/$n\";;"
        , "    esac; done;;"
        , "  import) mutate; cat > \"$f\";;"
        , "  update) [ -e \"$f\" ] || exit 1; mutate; if [ -n \"$timeout\" ]; then echo \"$timeout\" > \"$f.timeout\"; fi; if [ -n \"$portname\" ]; then echo \"$portname\" > \"$f.portname\"; fi; if [ -n \"$certs\" ]; then echo \"$certs\" > \"$f.certs\"; fi; if [ -n \"$gcs\" ]; then echo \"$gcs\" > \"$f.gcs\"; fi; if [ -n \"$urlmap\" ]; then echo \"$urlmap\" > \"$f.urlmap\"; fi; if [ -n \"$desc\" ]; then echo \"$desc\" > \"$f.description\"; fi;;"
        , "  add-backend) [ -e \"$f\" ] || exit 1; grep -qxF \"$group\" \"$f.backends\" 2>/dev/null && { echo 'already a backend' >&2; exit 1; }; mutate; echo \"$group\" >> \"$f.backends\";;"
        , "  remove-backend) [ -e \"$f\" ] || exit 1; grep -qxF \"$group\" \"$f.backends\" || { echo 'not a backend' >&2; exit 1; }; mutate; { grep -vxF \"$group\" \"$f.backends\" || true; } > \"$f.backends.new\"; mv \"$f.backends.new\" \"$f.backends\";;"
        , -- like the real one, it replaces the group's whole set
          "  set-named-ports) mutate; printf '%s\\n' \"$namedports\" | tr ',' '\\n' | tr ':' '\\t' > \"$FAKE_GCLOUD_LOG.ports.$name\";;"
        , "  get-named-ports) cat \"$FAKE_GCLOUD_LOG.ports.$name\" 2>/dev/null || true;;"
        , "  get-health) echo 'HEALTHY;HEALTHY';;"
        , "  delete) [ -e \"$f\" ] || exit 1"
        , "    if [ \"$coll\" = certificates ] && served | grep -qxF \"$name\"; then echo \"IN_USE $coll $name\" >&2; exit 1; fi"
        , -- what GCP refuses too: a resource something else still names
          "    if [ \"$coll\" = backend-buckets ] && grep -qsF \"/backendBuckets/$name\\\"\" \"$S\"/url-maps.*; then echo \"IN_USE $coll $name\" >&2; exit 1; fi"
        , "    if [ \"$coll\" = backend-services ] && grep -qsF \"/backendServices/$name\\\"\" \"$S\"/url-maps.*; then echo \"IN_USE $coll $name\" >&2; exit 1; fi"
        , "    if [ \"$coll\" = health-checks ] && cat \"$S\"/backend-services.*.hc \"$S\"/instance-groups-managed.*.hc 2>/dev/null | grep -qxF \"$name\"; then echo \"IN_USE $coll $name\" >&2; exit 1; fi"
        , "    if [ \"$coll\" = dns-authorizations ] && cat \"$S\"/certificates.*.authz 2>/dev/null | tr ',' '\\n' | grep -qxF \"$name\"; then echo \"IN_USE $coll $name\" >&2; exit 1; fi"
        , "    if [ \"$coll\" = url-maps ] && cat \"$S\"/target-http-proxies.*.urlmap \"$S\"/target-https-proxies.*.urlmap 2>/dev/null | grep -qxF \"$name\"; then echo \"IN_USE $coll $name\" >&2; exit 1; fi"
        , "    mutate; rm -f \"$f.description\" \"$f.authz\" \"$f\" \"$f.backends\" \"$f.timeout\" \"$f.portname\" \"$f.certs\" \"$f.domains\" \"$f.state\" \"$f.attempts\" \"$f.expire\" \"$f.gcs\" \"$f.urlmap\" \"$f.hc\" \"$f.scheme\";;"
        , "  *) echo \"fake gcloud: unhandled $*\" >&2; exit 2;;"
        , "esac"
        ]

-------------------------------------------------------------------------------

billingTests :: [TestTree]
billingTests =
    [ testCase "a project linked and billing-enabled is satisfied" $
        assertEqual
            ""
            Success
            (Billing.interpretBillingDescribe account ExitSuccess "billingAccountName: billingAccounts/XXXXXX-XXXXXX-XXXXXX\nbillingEnabled: true\nname: projects/p\n")
    , testCase "a project linked to a different account is not satisfied" $
        assertBool
            ""
            (isFailure (Billing.interpretBillingDescribe account ExitSuccess "billingAccountName: billingAccounts/OTHER-ACCOUNT\nbillingEnabled: true\n"))
    , testCase "a project with billing disabled is not satisfied" $
        assertBool
            ""
            (isFailure (Billing.interpretBillingDescribe account ExitSuccess "billingAccountName: billingAccounts/XXXXXX-XXXXXX-XXXXXX\nbillingEnabled: false\n"))
    , testCase "describe failing outright is not satisfied" $
        assertBool "" (isFailure (Billing.interpretBillingDescribe account (ExitFailure 1) ""))
    ]
  where
    account = Billing.BillingAccount "XXXXXX-XXXXXX-XXXXXX"

-------------------------------------------------------------------------------

projectTests :: [TestTree]
projectTests =
    [ testCase "an ACTIVE project is satisfied" $
        assertEqual "" Success (ResourceManager.interpretProjectState "p" ExitSuccess "ACTIVE")
    , testCase "a project pending deletion is not satisfied, and says why" $
        case ResourceManager.interpretProjectState "p" ExitSuccess "DELETE_REQUESTED" of
            Failure msg -> assertBool "mentions the id cannot be reused" ("cannot be reused" `isInfixOf` show msg)
            other -> assertBool ("expected Failure, got " <> show other) False
    , testCase "describe failing means the project is absent" $
        assertBool "" (isFailure (ResourceManager.interpretProjectState "p" (ExitFailure 1) ""))
    , testCase "create passes the parent and labels" $ do
        let args =
                processArgs $
                    prepare
                        ResourceManager.resourceManagerCommand
                        ( ResourceManager.ProjectsCreate
                            (ResourceManager.ProjectSpec (Core.Project "p") (ResourceManager.Folder "123") (Map.fromList [("purpose", "salmon-toy")]))
                        )
        assertEqual "" ["projects", "create", "p", "--folder", "123", "--labels", "purpose=salmon-toy", "--quiet"] args
    ]

-------------------------------------------------------------------------------

vmTests :: [TestTree]
vmTests =
    [ testCase "an address is reserved regionally, and read back as a bare IP" $ do
        assertEqual
            "create"
            ["compute", "addresses", "create", "toy-ip", "--region", "europe-west1", "--project", "p", "--quiet"]
            (processArgs (prepare Compute.computeCommand (Compute.AddressesCreate addr)))
        assertEqual
            "describe asks for the address itself, which is what a driver needs"
            ["compute", "addresses", "describe", "toy-ip", "--region", "europe-west1", "--format=value(address)", "--project", "p", "--quiet"]
            (processArgs (prepare Compute.computeCommand (Compute.AddressesDescribe addr)))
    , testCase "a reserved address with no IP yet is not satisfied" $
        assertBool "" (isFailure (Compute.interpretAddressDescribe "toy-ip" ExitSuccess "" ""))
    , testCase "a reserved address with an IP is satisfied" $
        assertEqual "" Success (Compute.interpretAddressDescribe "toy-ip" ExitSuccess "" "34.1.2.3")
    , testCase "an address GCP does not find is absent; one that could not be described is Unknown" $ do
        assertBool "" (isFailure (Compute.interpretAddressDescribe "toy-ip" (ExitFailure 1) "ERROR: (gcloud.compute.addresses.describe) Could not fetch resource:\n - The resource 'projects/p/regions/europe-west1/addresses/toy-ip' was not found\n" ""))
        assertEqual "" Unknown (Compute.interpretAddressDescribe "toy-ip" (ExitFailure 1) "" "")
    , testCase "a firewall rule carries its allow, ranges and target tags" $
        assertEqual
            ""
            [ "compute", "firewall-rules", "create", "toy-ssh"
            , "--network", "default", "--allow", "tcp:22"
            , "--source-ranges", "0.0.0.0/0", "--project", "p"
            , "--target-tags", "toy-ssh"
            , "--quiet"
            ]
            (processArgs (prepare Compute.computeCommand (Compute.FirewallCreate fw)))
    , testCase "an instance boots from an image family, in its publisher's project" $
        assertBool
            "--image-family and --image-project are passed"
            (["--image-family", "ubuntu-2404-lts-amd64"] `isSubsequenceOf` args && ["--image-project", "ubuntu-os-cloud"] `isSubsequenceOf` args)
    , testCase "a multi-line startup script goes through --metadata-from-file" $
        assertBool
            "a newline-bearing value cannot ride in --metadata KEY=VALUE"
            (["--metadata-from-file", "startup-script=/tmp/w/startup-script.sh"] `isSubsequenceOf` args)
    , testCase "the instance claims the reserved address by name" $
        assertBool "" (["--address", "toy-ip"] `isSubsequenceOf` args)
    , testCase "an instance left to GCP names neither address" $ do
        let plain = createArgs inst{Compute.instanceExternalAddress = Compute.EphemeralExternal}
        assertBool (show plain) (not (any (`elem` ["--address", "--no-address", "--private-network-ip"]) plain))
    , testCase "a pinned internal address is passed as --private-network-ip" $
        assertBool
            ""
            (["--private-network-ip", "10.132.0.10"] `isSubsequenceOf` createArgs inst{Compute.instanceInternalAddress = Compute.PinnedInternal "10.132.0.10"})
    , testCase "an instance with no external address says so, and can still be pinned" $ do
        let private =
                createArgs
                    inst
                        { Compute.instanceExternalAddress = Compute.NoExternalAddress
                        , Compute.instanceInternalAddress = Compute.PinnedInternal "10.132.0.11"
                        }
        assertBool (show private) ("--no-address" `elem` private && "--address" `notElem` private)
        assertBool (show private) (["--private-network-ip", "10.132.0.11"] `isSubsequenceOf` private)
    , testCase "an internal address is reserved in its subnet, at the declared literal" $ do
        assertEqual
            "pinned"
            ["compute", "addresses", "create", "toy-int", "--region", "europe-west1", "--project", "p", "--subnet", "default", "--addresses", "10.132.0.10", "--quiet"]
            (processArgs (prepare Compute.computeCommand (Compute.AddressesCreate (internal (Just "10.132.0.10")))))
        assertEqual
            "left to GCP"
            ["compute", "addresses", "create", "toy-int", "--region", "europe-west1", "--project", "p", "--subnet", "default", "--quiet"]
            (processArgs (prepare Compute.computeCommand (Compute.AddressesCreate (internal Nothing))))
    , testCase "an internal address reserved at the declared literal is satisfied" $
        assertEqual "" Success (Compute.interpretAddress (internal (Just "10.132.0.10")) ExitSuccess "" "10.132.0.10")
    , testCase "an internal address reserved at another literal is not" $
        assertBool "" (isFailure (Compute.interpretAddress (internal (Just "10.132.0.10")) ExitSuccess "" "10.132.0.99"))
    , testCase "an address with no declared literal is satisfied by whatever was reserved" $ do
        assertEqual "internal" Success (Compute.interpretAddress (internal Nothing) ExitSuccess "" "10.132.0.99")
        assertEqual "external" Success (Compute.interpretAddress addr ExitSuccess "" "34.1.2.3")
        assertBool "absent" (isFailure (Compute.interpretAddress (internal (Just "10.132.0.10")) (ExitFailure 1) "The resource 'x' was not found" ""))
    ]
  where
    args = createArgs inst
    createArgs i = processArgs (prepare Compute.computeCommand (Compute.InstancesCreate i))
    addr = Compute.Address "toy-ip" (Core.Project "p") (Core.Region "europe-west1") Compute.ExternalAddress
    internal ip = Compute.Address "toy-int" (Core.Project "p") (Core.Region "europe-west1") (Compute.InternalAddress "default" ip)
    fw =
        Compute.FirewallRule
            { Compute.firewallName = "toy-ssh"
            , Compute.firewallProject = Core.Project "p"
            , Compute.firewallNetwork = "default"
            , Compute.firewallAllow = "tcp:22"
            , Compute.firewallSourceRanges = ["0.0.0.0/0"]
            , Compute.firewallTargetTags = ["toy-ssh"]
            , Compute.firewallOwner = Nothing
            }
    inst =
        Compute.Instance
            { Compute.instanceName = "toy-vm"
            , Compute.instanceProject = Core.Project "p"
            , Compute.instanceZone = Core.Zone "europe-west1-b"
            , Compute.instanceMachineType = Compute.Custom "e2-micro"
            , Compute.instanceBootDisk = Compute.BootDisk 10 Nothing (Just "ubuntu-2404-lts-amd64") (Just "ubuntu-os-cloud")
            , Compute.instanceNetwork = "default"
            , Compute.instanceSubnet = "default"
            , Compute.instanceServiceAccount = Nothing
            , Compute.instanceMetadata = Map.fromList [("enable-oslogin", "FALSE")]
            , Compute.instanceMetadataFiles = Map.fromList [("startup-script", "/tmp/w/startup-script.sh")]
            , Compute.instanceExternalAddress = Compute.ReservedExternal "toy-ip"
            , Compute.instanceInternalAddress = Compute.EphemeralInternal
            , Compute.instanceTags = ["toy-ssh"]
            , Compute.instancePower = Compute.PoweredOn
            , Compute.instanceScopes = Compute.DefaultScopes
            , Compute.instanceScopeChange = Compute.RefuseScopeChange
            , Compute.instanceMachineTypeChange = Compute.RefuseMachineTypeChange
            , Compute.instanceRunLimit = Compute.NoRunLimit
            , Compute.instanceOwner = Nothing
            , Compute.instanceGpu = Compute.NoGpu
            , Compute.instanceTermination = Compute.defaultTermination
            }

-------------------------------------------------------------------------------

clientOptsTests :: [TestTree]
clientOptsTests =
    [ testCase "no options means ssh authenticates as it always did" $
        assertEqual "" [] (Ssh.clientArgs Ssh.noClientOpts)
    , testCase "an identity is offered exclusively" $
        assertEqual
            "IdentitiesOnly, or an agent key can be tried first and the cert never reached"
            ["-i", "/w/ssh/toy-client", "-o", "IdentitiesOnly=yes"]
            (Ssh.clientArgs Ssh.noClientOpts{Ssh.optIdentity = Just "/w/ssh/toy-client"})
    , testCase "a known-hosts file comes with accept-new" $
        assertEqual
            ""
            ["-o", "UserKnownHostsFile=/w/ssh/known_hosts", "-o", "StrictHostKeyChecking=accept-new"]
            (Ssh.clientArgs Ssh.noClientOpts{Ssh.optKnownHosts = Just "/w/ssh/known_hosts"})
    , testCase "extra options come last, one -o each, in the order given" $
        assertEqual
            "ssh keeps the first value of an option, so the fields above still win"
            [ "-o"
            , "UserKnownHostsFile=/w/ssh/known_hosts"
            , "-o"
            , "StrictHostKeyChecking=accept-new"
            , "-o"
            , "ServerAliveInterval=15"
            , "-o"
            , "ServerAliveCountMax=3"
            ]
            ( Ssh.clientArgs
                Ssh.noClientOpts
                    { Ssh.optKnownHosts = Just "/w/ssh/known_hosts"
                    , Ssh.optExtra = [("ServerAliveInterval", "15"), ("ServerAliveCountMax", "3")]
                    }
            )
    , testCase "rsync carries extra options through --rsh too" $
        assertEqual
            ""
            ["--copy-links", "--times", "--rsh", "ssh -o BatchMode=yes", "/local/bin", "salmon@1.2.3.4:/home/salmon/bin"]
            (processArgs (prepare Rsync.rsyncRun (Rsync.SendFile "/local/bin" (Rsync.Remote "salmon" "1.2.3.4") "/home/salmon/bin" Ssh.noClientOpts{Ssh.optExtra = [("BatchMode", "yes")]})))
    , testCase "rsync carries the same options through --rsh" $
        assertEqual
            "rsync has no -i of its own"
            [ "--copy-links"
            , "--times"
            , "--rsh"
            , "ssh -i /w/ssh/toy-client -o IdentitiesOnly=yes -o UserKnownHostsFile=/w/ssh/known_hosts -o StrictHostKeyChecking=accept-new"
            , "/local/bin"
            , "salmon@1.2.3.4:/home/salmon/bin"
            ]
            (processArgs (prepare Rsync.rsyncRun (Rsync.SendFile "/local/bin" (Rsync.Remote "salmon" "1.2.3.4") "/home/salmon/bin" opts)))
    , testCase "a directory upload carries them too" $
        assertEqual
            "sendDirWith is sendFileWith's --rsh treatment, recursively"
            [ "--copy-links"
            , "--recursive"
            , "--rsh"
            , "ssh -i /w/ssh/toy-client -o IdentitiesOnly=yes -o UserKnownHostsFile=/w/ssh/known_hosts -o StrictHostKeyChecking=accept-new"
            , "/local/files"
            , "salmon@1.2.3.4:/home/salmon/files"
            ]
            (processArgs (prepare Rsync.rsyncRun (Rsync.SendDir "/local/files" (Rsync.Remote "salmon" "1.2.3.4") "/home/salmon/files" opts)))
    , testCase "a directory upload without options is the same command as before" $
        assertEqual
            ""
            ["--copy-links", "--recursive", "/local/files", "salmon@1.2.3.4:/home/salmon/files"]
            (processArgs (prepare Rsync.rsyncRun (Rsync.SendDir "/local/files" (Rsync.Remote "salmon" "1.2.3.4") "/home/salmon/files" Ssh.noClientOpts)))
    , testCase "a changed host key is recognised as such" $
        assertBool
            "the one ssh failure that never resolves by waiting"
            (Ssh.isHostKeyMismatch "@@@@\nWARNING: REMOTE HOST IDENTIFICATION HAS CHANGED!\n")
    , testCase "an ordinary refusal is not a host key mismatch" $
        assertBool
            "a VM still booting must be waited out, not have its host key forgotten"
            (not (Ssh.isHostKeyMismatch "salmon@1.2.3.4: Permission denied (publickey)."))
    ]
  where
    opts = Ssh.noClientOpts{Ssh.optIdentity = Just "/w/ssh/toy-client", Ssh.optKnownHosts = Just "/w/ssh/known_hosts"}

-------------------------------------------------------------------------------

monitoringTests :: [TestTree]
monitoringTests =
    [ testCase "an email channel is created with its type on argv and its address on standard input" $ do
        let args = processArgs (prepare Monitoring.monitoringCommand (Monitoring.ChannelsCreate channel))
        assertBool (show args) (["beta", "monitoring", "channels", "create"] `isSubsequenceOf` args)
        assertBool (show args) (["--type", "email"] `isSubsequenceOf` args)
        assertBool (show args) (["--channel-content-from-file", "-"] `isSubsequenceOf` args)
        assertBool (show args) (["--display-name", "ops mail"] `isSubsequenceOf` args)
        assertBool (show args) (["--project", "p"] `isSubsequenceOf` args)
        assertEqual
            "the content gcloud reads on stdin"
            (Just (object ["labels" .= object ["email_address" .= ("ops@example.org" :: Text.Text)]]))
            (decodeStrict (Monitoring.channelContent channel.ncKind) :: Maybe Value)
    , testCase "no channel command puts the address on argv" $ do
        let cmds =
                [ Monitoring.ChannelsList channel
                , Monitoring.ChannelsCreate channel
                , Monitoring.ChannelsUpdate "projects/p/notificationChannels/1" channel
                ]
        mapM_
            (\c -> let args = processArgs (prepare Monitoring.monitoringCommand c) in assertBool (show args) (not (any ("ops@example.org" `isInfixOf`) args)))
            cmds
        let up = processArgs (prepare Monitoring.monitoringCommand (Monitoring.ChannelsUpdate "projects/p/notificationChannels/1" channel))
        assertBool (show up) (["channels", "update", "projects/p/notificationChannels/1", "--channel-content-from-file", "-", "--fields", "labels"] `isSubsequenceOf` up)
    , testCase "a channel command's report, failure and Show carry no address" $ do
        let p = prepare Monitoring.monitoringCommand (Monitoring.ChannelsCreate channel)
            out = "created ops@example.org\n"
            err = "ERROR: invalid email_address ops@example.org (ops@example.org)\n"
            failure = Monitoring.redactChannelFailure channel.ncKind (Binary.CommandFailed p 1 out err)
            report = Monitoring.redactChannelReport channel.ncKind (Binary.Requested Nothing (Binary.CommandStopped p (ExitFailure 1) out err))
            shown =
                [ show failure
                , show (Monitoring.RunMonitoringCommand (Monitoring.ChannelsCreate channel) report)
                , show channel
                ]
        mapM_ (\t -> assertBool t (not ("ops@example.org" `isInfixOf` t))) shown
        assertBool (show failure) ("invalid email_address <redacted> (<redacted>)" `isInfixOf` show failure)
    , testCase "channels and policies are looked up by display name, as JSON" $ do
        let cargs = processArgs (prepare Monitoring.monitoringCommand (Monitoring.ChannelsList channel))
            pargs = processArgs (prepare Monitoring.monitoringCommand (Monitoring.PoliciesList (Monitoring.cloudRunPolicy policy)))
        assertBool (show cargs) (["--filter", "display_name=\"ops mail\"", "--format", "json"] `isSubsequenceOf` cargs)
        assertBool (show pargs) (["--filter", "display_name=\"svc: 5xx ratio\"", "--format", "json"] `isSubsequenceOf` pargs)
    , testCase "channel lookup: failed, absent, present matching, present with another address" $ do
        assertEqual "" (Monitoring.LookupFailed "exit 1: boom") (Monitoring.lookupChannel channel (ExitFailure 1) "" "boom\n")
        assertEqual "" Monitoring.Absent (Monitoring.lookupChannel channel ExitSuccess "[]" "")
        assertEqual
            ""
            (Monitoring.Present (Monitoring.FoundChannel "projects/p/notificationChannels/1" True))
            (Monitoring.lookupChannel channel ExitSuccess (channelJson "ops@example.org") "")
        assertEqual
            ""
            (Monitoring.Present (Monitoring.FoundChannel "projects/p/notificationChannels/1" False))
            (Monitoring.lookupChannel channel ExitSuccess (channelJson "other@example.org") "")
        -- and as a check: only the matching one is satisfied
        assertEqual "" Success (Monitoring.interpretChannelList channel (ExitSuccess, channelJson "ops@example.org", ""))
        assertBool "" (isFailure (Monitoring.interpretChannelList channel (ExitSuccess, channelJson "other@example.org", "")))
        assertBool "" (isFailure (Monitoring.interpretChannelList channel (ExitSuccess, "[]", "")))
        assertBool "" (isFailure (Monitoring.interpretChannelList channel (ExitFailure 1, "", "")))
    , testCase "the 5xx condition is a ratio: numerator on the 5xx class, denominator on every request, same service" $ do
        let v = Monitoring.renderCondition target (Monitoring.ServerErrorRatio 0.05 300)
            threshold = fieldAt ["conditionThreshold"] v
            filt = textAt ["conditionThreshold", "filter"] v
            denom = textAt ["conditionThreshold", "denominatorFilter"] v
        assertBool (show filt) (maybe False ("metric.labels.response_code_class=\"5xx\"" `Text.isInfixOf`) filt)
        assertBool (show filt) (maybe False ("resource.labels.service_name=\"svc\"" `Text.isInfixOf`) filt)
        assertBool (show filt) (maybe False ("resource.labels.location=\"europe-west1\"" `Text.isInfixOf`) filt)
        assertBool (show denom) (maybe False (\d -> "request_count" `Text.isInfixOf` d && not ("5xx" `Text.isInfixOf` d)) denom)
        assertEqual "" (Just "300s") (textAt ["conditionThreshold", "duration"] v)
        assertBool (show threshold) (threshold /= Nothing)
    , testCase "latency and memory read the 99th percentile; instance count sums active instances" $ do
        let lat = Monitoring.renderCondition target (Monitoring.RequestLatencyP99 2000 300)
            mem = Monitoring.renderCondition target (Monitoring.MemoryUtilization 0.9 300)
            cnt = Monitoring.renderCondition target (Monitoring.InstanceCount 3 300)
        assertEqual "" (Just "ALIGN_PERCENTILE_99") (textAt ["conditionThreshold", "aggregations", "0", "perSeriesAligner"] lat)
        assertBool "" (maybe False ("request_latencies" `Text.isInfixOf`) (textAt ["conditionThreshold", "filter"] lat))
        assertEqual "" (Just "ALIGN_PERCENTILE_99") (textAt ["conditionThreshold", "aggregations", "0", "perSeriesAligner"] mem)
        assertBool "" (maybe False ("memory/utilizations" `Text.isInfixOf`) (textAt ["conditionThreshold", "filter"] mem))
        assertEqual "" (Just "REDUCE_SUM") (textAt ["conditionThreshold", "aggregations", "0", "crossSeriesReducer"] cnt)
        assertBool "" (maybe False ("metric.labels.state=\"active\"" `Text.isInfixOf`) (textAt ["conditionThreshold", "filter"] cnt))
    , testCase "the rendered policy names its channels and carries the fingerprint as a user label" $ do
        let names = ["projects/p/notificationChannels/1"]
            v = Monitoring.renderPolicy policy names
        assertEqual "" (Just "svc: 5xx ratio") (textAt ["displayName"] v)
        assertEqual "" (Just "OR") (textAt ["combiner"] v)
        assertEqual "" (Just "projects/p/notificationChannels/1") (textAt ["notificationChannels", "0"] v)
        assertEqual "" (Just (Monitoring.policyFingerprint policy names)) (textAt ["userLabels", Monitoring.fingerprintLabel] v)
        -- and it is what --policy carries, inline
        let args = processArgs (prepare Monitoring.monitoringCommand (Monitoring.PoliciesCreate (Monitoring.cloudRunPolicy policy) names))
        assertBool (show args) (["alpha", "monitoring", "policies", "create", "--policy"] `isSubsequenceOf` args)
        assertBool (show args) (Text.unpack (Text.decodeUtf8 (LByteString.toStrict (encode v))) `elem` args)
    , testCase "the fingerprint is label-safe, and moves with a threshold or a channel id" $ do
        let names = ["projects/p/notificationChannels/1"]
            fp = Monitoring.policyFingerprint policy names
        assertEqual (show fp) 16 (Text.length fp)
        assertBool (show fp) (Text.all (\c -> isAsciiLower c || isDigit c) fp)
        assertBool "same declaration, same fingerprint" (fp == Monitoring.policyFingerprint policy names)
        assertBool "threshold" (fp /= Monitoring.policyFingerprint policy{Monitoring.apConditions = [Monitoring.ServerErrorRatio 0.1 300]} names)
        assertBool "channel id" (fp /= Monitoring.policyFingerprint policy ["projects/p/notificationChannels/2"])
        assertBool "documentation" (fp /= Monitoring.policyFingerprint policy{Monitoring.apDocumentation = "other"} names)
    , testCase "a Cloud Run policy's fingerprint is pinned: running policies are not rewritten" $
        assertEqual
            "the rendering of an existing declaration must not move"
            "fbe9027b7444b856"
            (Monitoring.policyFingerprint policy ["projects/p/notificationChannels/1"])
    , testCase "policy lookup: a matching fingerprint is satisfied, anything else is not" $ do
        let names = ["projects/p/notificationChannels/1"]
            fp = Monitoring.policyFingerprint policy names
        assertEqual "" Success (Monitoring.interpretPolicyList policy names (ExitSuccess, policyJson (Just fp), ""))
        assertBool "edited or older" (isFailure (Monitoring.interpretPolicyList policy names (ExitSuccess, policyJson (Just "0000000000000000"), "")))
        assertBool "no label" (isFailure (Monitoring.interpretPolicyList policy names (ExitSuccess, policyJson Nothing, "")))
        assertBool "absent" (isFailure (Monitoring.interpretPolicyList policy names (ExitSuccess, "[]", "")))
        assertBool "unreachable" (isFailure (Monitoring.interpretPolicyList policy names (ExitFailure 1, "", "")))
        assertEqual
            ""
            (Monitoring.Present (Monitoring.FoundPolicy "projects/p/alertPolicies/9" (Just fp)))
            (Monitoring.lookupPolicy policy ExitSuccess (policyJson (Just fp)) "")
    , testCase "an update names the policy found, a delete the resource, both under the project" $ do
        let up = processArgs (prepare Monitoring.monitoringCommand (Monitoring.PoliciesUpdate "projects/p/alertPolicies/9" (Monitoring.cloudRunPolicy policy) []))
            del = processArgs (prepare Monitoring.monitoringCommand (Monitoring.PoliciesDelete (Core.Project "p") "projects/p/alertPolicies/9"))
            cdel = processArgs (prepare Monitoring.monitoringCommand (Monitoring.ChannelsDelete (Core.Project "p") "projects/p/notificationChannels/1"))
        assertBool (show up) (["policies", "update", "projects/p/alertPolicies/9", "--policy"] `isSubsequenceOf` up)
        assertBool (show del) (["policies", "delete", "projects/p/alertPolicies/9", "--quiet", "--project", "p"] `isSubsequenceOf` del)
        assertBool (show cdel) (["channels", "delete", "projects/p/notificationChannels/1", "--quiet"] `isSubsequenceOf` cdel)
    , testCase "a Cloud Run policy's node keeps its ref, help and notes" $ do
        let ext = policyExt (Monitoring.alertPolicy silent ignoreTrack policy) "svc: 5xx ratio"
        assertEqual "help" (Just "alert policy svc: 5xx ratio on Cloud Run service svc") ((.help) <$> ext)
        assertEqual "notes" (Just ["conditions: 5xx ratio", "channels: ops mail"]) ((.notes) <$> ext)
    , testCase "an uptime check condition: check_passed on the check id, failing from more than N locations" $ do
        let v = Monitoring.renderMonitoringCondition (Monitoring.Threshold (Monitoring.uptimeCheckFailing "site down" "site-https" 1 300))
        assertEqual "" (Just "site down") (textAt ["displayName"] v)
        assertEqual
            ""
            (Just "metric.type=\"monitoring.googleapis.com/uptime_check/check_passed\" AND metric.labels.check_id=\"site-https\"")
            (textAt ["conditionThreshold", "filter"] v)
        assertEqual "" (Just "ALIGN_NEXT_OLDER") (textAt ["conditionThreshold", "aggregations", "0", "perSeriesAligner"] v)
        assertEqual "" (Just "REDUCE_COUNT_FALSE") (textAt ["conditionThreshold", "aggregations", "0", "crossSeriesReducer"] v)
        assertEqual "" (Just "1200s") (textAt ["conditionThreshold", "aggregations", "0", "alignmentPeriod"] v)
        assertEqual "" (Just "COMPARISON_GT") (textAt ["conditionThreshold", "comparison"] v)
        assertEqual "" (Just (Number 1)) (fieldAt ["conditionThreshold", "thresholdValue"] v)
        assertEqual "" (Just "300s") (textAt ["conditionThreshold", "duration"] v)
    , testCase "a threshold renders only the aggregation fields it was given" $ do
        let disk =
                Monitoring.MetricThreshold
                    { Monitoring.mtName = "disk"
                    , Monitoring.mtFilter = Monitoring.metricTypeFilter "agent.googleapis.com/disk/percent_used" [("resource.type", "gce_instance")]
                    , Monitoring.mtAggregations = [Monitoring.Aggregation 300 "ALIGN_MEAN" Nothing []]
                    , Monitoring.mtComparison = Monitoring.GreaterOrEqual
                    , Monitoring.mtThreshold = 90
                    , Monitoring.mtSeconds = 600
                    }
            v = Monitoring.renderMonitoringCondition (Monitoring.Threshold disk)
            raw = Monitoring.renderMonitoringCondition (Monitoring.Threshold disk{Monitoring.mtAggregations = []})
        assertEqual "" (Just "agent.googleapis.com/disk/percent_used") (Text.takeWhile (/= '"') . Text.drop 1 . Text.dropWhile (/= '"') <$> textAt ["conditionThreshold", "filter"] v)
        assertEqual "" (Just "COMPARISON_GE") (textAt ["conditionThreshold", "comparison"] v)
        assertEqual "" (Just "ALIGN_MEAN") (textAt ["conditionThreshold", "aggregations", "0", "perSeriesAligner"] v)
        assertEqual "no reducer" Nothing (fieldAt ["conditionThreshold", "aggregations", "0", "crossSeriesReducer"] v)
        assertEqual "no grouping" Nothing (fieldAt ["conditionThreshold", "aggregations", "0", "groupByFields"] v)
        assertEqual "no aggregations at all" Nothing (fieldAt ["conditionThreshold", "aggregations"] raw)
    , testCase "a log-based metric is a filter on its user metric type" $
        assertEqual
            ""
            "metric.type=\"logging.googleapis.com/user/oom-kills\" AND resource.type=\"gce_instance\""
            (Monitoring.logBasedMetricFilter "oom-kills" [("resource.type", "gce_instance")])
    , testCase "absence is conditionAbsent, with its duration and no threshold" $ do
        let v = Monitoring.renderMonitoringCondition (Monitoring.Absence (Monitoring.MetricAbsence "heartbeat gone" "metric.type=\"custom.googleapis.com/heartbeat\"" [] 600))
        assertEqual "" (Just "metric.type=\"custom.googleapis.com/heartbeat\"") (textAt ["conditionAbsent", "filter"] v)
        assertEqual "" (Just "600s") (textAt ["conditionAbsent", "duration"] v)
        assertEqual "" Nothing (fieldAt ["conditionAbsent", "thresholdValue"] v)
        assertEqual "" Nothing (fieldAt ["conditionThreshold"] v)
    , testCase "a log match is conditionMatchedLog, with label extractors when given" $ do
        let v = Monitoring.renderMonitoringCondition (Monitoring.MatchedLog logMatch)
            bare = Monitoring.renderMonitoringCondition (Monitoring.MatchedLog logMatch{Monitoring.lmLabelExtractors = []})
        assertEqual "" (Just "severity>=ERROR") (textAt ["conditionMatchedLog", "filter"] v)
        assertEqual "" (Just "EXTRACT(jsonPayload.who)") (textAt ["conditionMatchedLog", "labelExtractors", "who"] v)
        assertEqual "" Nothing (fieldAt ["conditionMatchedLog", "labelExtractors"] bare)
    , testCase "an alert strategy renders when it says something, and moves the fingerprint" $ do
        let names = ["projects/p/notificationChannels/1"]
            base = Monitoring.cloudRunPolicy policy
            limited = base{Monitoring.poAlertStrategy = Just (Monitoring.AlertStrategy (Just 300) (Just 1800))}
            empty = base{Monitoring.poAlertStrategy = Just Monitoring.noAlertStrategy}
            v = Monitoring.renderMonitoringPolicy limited names
        assertEqual "" (Just "300s") (textAt ["alertStrategy", "notificationRateLimit", "period"] v)
        assertEqual "" (Just "1800s") (textAt ["alertStrategy", "autoClose"] v)
        assertEqual "" Nothing (fieldAt ["alertStrategy"] (Monitoring.renderMonitoringPolicy base names))
        assertEqual "an empty strategy is no strategy" (Monitoring.monitoringPolicyFingerprint base names) (Monitoring.monitoringPolicyFingerprint empty names)
        assertBool "" (Monitoring.monitoringPolicyFingerprint base names /= Monitoring.monitoringPolicyFingerprint limited names)
    , testCase "an AlertPolicy and its cloudRunPolicy render, fingerprint and command the same" $ do
        let names = ["projects/p/notificationChannels/1"]
        assertEqual "" (Monitoring.renderPolicy policy names) (Monitoring.renderMonitoringPolicy (Monitoring.cloudRunPolicy policy) names)
        assertEqual "" (Monitoring.policyFingerprint policy names) (Monitoring.monitoringPolicyFingerprint (Monitoring.cloudRunPolicy policy) names)
    , testCase "policyProblems: a log match must be alone and rate limited; a policy needs a condition" $ do
        let lm = (Monitoring.cloudRunPolicy policy){Monitoring.poConditions = [Monitoring.MatchedLog logMatch]}
            limited = lm{Monitoring.poAlertStrategy = Just (Monitoring.AlertStrategy (Just 300) Nothing)}
        assertEqual "a Cloud Run policy is fine" [] (Monitoring.policyProblems (Monitoring.cloudRunPolicy policy))
        assertEqual "rate limited, alone" [] (Monitoring.policyProblems limited)
        assertEqual "no rate limit" 1 (length (Monitoring.policyProblems lm))
        assertEqual "auto-close is not a rate limit" 1 (length (Monitoring.policyProblems lm{Monitoring.poAlertStrategy = Just (Monitoring.AlertStrategy Nothing (Just 60))}))
        assertEqual "beside another" 1 (length (Monitoring.policyProblems limited{Monitoring.poConditions = Monitoring.MatchedLog logMatch : (Monitoring.cloudRunPolicy policy).poConditions}))
        assertEqual "no condition" 1 (length (Monitoring.policyProblems limited{Monitoring.poConditions = []}))
    , testCase "a general policy's node: same ref scheme, its own help, the strategy in its notes" $ do
        let p =
                Monitoring.Policy
                    { Monitoring.poProject = Core.Project "p"
                    , Monitoring.poDisplayName = "errors in logs"
                    , Monitoring.poConditions = [Monitoring.MatchedLog logMatch]
                    , Monitoring.poChannels = [channel]
                    , Monitoring.poDocumentation = "doc"
                    , Monitoring.poAlertStrategy = Just (Monitoring.AlertStrategy (Just 300) Nothing)
                    }
            ext = policyExt (Monitoring.monitoringPolicy silent ignoreTrack p) "errors in logs"
        assertEqual "help" (Just "alert policy errors in logs") ((.help) <$> ext)
        assertEqual
            "notes"
            (Just ["conditions: error logged", "channels: ops mail", "alert strategy: at most one notification per 300s"])
            ((.notes) <$> ext)
        let args = processArgs (prepare Monitoring.monitoringCommand (Monitoring.PoliciesCreate p ["projects/p/notificationChannels/1"]))
            v = Monitoring.renderMonitoringPolicy p ["projects/p/notificationChannels/1"]
        assertBool (show args) (Text.unpack (Text.decodeUtf8 (LByteString.toStrict (encode v))) `elem` args)
    ]
  where
    channel = Monitoring.NotificationChannel (Core.Project "p") "ops mail" (Monitoring.Email "ops@example.org")
    logMatch = Monitoring.LogMatch "error logged" "severity>=ERROR" [("who", "EXTRACT(jsonPayload.who)")]
    policyExt o name =
        (.extension)
            <$> Map.lookup
                (mkRef "gcp-monitoring-policy" ("p" :: Text.Text, name :: Text.Text))
                (Dag.dagNodes (Dag.foldDag Dag.sameRepresentative (evalDeps o)))
    target = Monitoring.CloudRunTarget (Core.Project "p") (Core.Region "europe-west1") "svc"
    policy =
        Monitoring.AlertPolicy
            { Monitoring.apProject = Core.Project "p"
            , Monitoring.apDisplayName = "svc: 5xx ratio"
            , Monitoring.apTarget = target
            , Monitoring.apConditions = [Monitoring.ServerErrorRatio 0.05 300]
            , Monitoring.apChannels = [channel]
            , Monitoring.apDocumentation = "doc"
            }
    channelJson address =
        "[{\"name\": \"projects/p/notificationChannels/1\", \"type\": \"email\", \"displayName\": \"ops mail\", \"labels\": {\"email_address\": \"" <> Text.encodeUtf8 address <> "\"}, \"enabled\": true}]"
    policyJson mfp =
        "[{\"name\": \"projects/p/alertPolicies/9\", \"displayName\": \"svc: 5xx ratio\", \"combiner\": \"OR\""
            <> maybe "" (\fp -> ", \"userLabels\": {\"salmon-fingerprint\": \"" <> Text.encodeUtf8 fp <> "\"}") mfp
            <> "}]"

-- | A field of a JSON value by path; an array index is spelled as a number.
fieldAt :: [Text.Text] -> Value -> Maybe Value
fieldAt [] v = Just v
fieldAt (k : ks) (Object o) = KeyMap.lookup (Key.fromText k) o >>= fieldAt ks
fieldAt (k : ks) (Array xs) = case reads (Text.unpack k) of
    [(i, "")] | i >= 0, i < length xs -> fieldAt ks (toList xs !! i)
    _ -> Nothing
fieldAt _ _ = Nothing

textAt :: [Text.Text] -> Value -> Maybe Text.Text
textAt ks v = case fieldAt ks v of
    Just (String t) -> Just t
    _ -> Nothing

cloudRunAlertsTests :: [TestTree]
cloudRunAlertsTests =
    [ testCase "three policies without a maximum, four with; one channel shared by all" $ do
        let without = CloudRunAlerts.standardPolicies cfg{CloudRunAlerts.cra_maxInstances = Nothing}
            with = CloudRunAlerts.standardPolicies cfg
        assertEqual "" 3 (length without)
        assertEqual "" 4 (length with)
        assertEqual "" 1 (length (nub (concatMap (.apChannels) with)))
        assertBool "" (any (\p -> p.apConditions == [Monitoring.InstanceCount 2 300]) with)
    , testCase "display names are distinct per service, so two services' alerts are distinct resources" $ do
        let a = map (.apDisplayName) (CloudRunAlerts.standardPolicies cfg)
            b = map (.apDisplayName) (CloudRunAlerts.standardPolicies cfg{CloudRunAlerts.cra_service = "other"})
        assertEqual "" 4 (length (nub a))
        assertBool (show (a, b)) (null (filter (`elem` b) a))
        assertBool "" (all ("svc: " `Text.isPrefixOf`) a)
    , testCase "the defaults are the documented ones" $ do
        let t = CloudRunAlerts.defaultAlertThresholds
        assertEqual "" 0.05 t.at_errorRatio
        assertEqual "" 2000 t.at_latencyP99Ms
        assertEqual "" 0.9 t.at_memoryUtilization
        assertEqual "" 300 t.at_duration
    ]
  where
    cfg =
        CloudRunAlerts.CloudRunAlertsConfig
            { CloudRunAlerts.cra_project = Core.Project "p"
            , CloudRunAlerts.cra_region = Core.Region "europe-west1"
            , CloudRunAlerts.cra_service = "svc"
            , CloudRunAlerts.cra_email = "ops@example.org"
            , CloudRunAlerts.cra_channelName = "ops mail"
            , CloudRunAlerts.cra_maxInstances = Just 2
            , CloudRunAlerts.cra_thresholds = CloudRunAlerts.defaultAlertThresholds
            }

-------------------------------------------------------------------------------

caTrustScriptTests :: [TestTree]
caTrustScriptTests =
    [ testCase "the fetch is inside a retry loop, never a bare command under set -e" $ do
        assertEqual "errexit is on, which is what makes a bare fetch fatal" (Just "set -eux") (lookup 2 numbered)
        assertBool "the curl is the condition of an `if`, so a 404 does not abort the script" $
            any (\l -> "if curl -fsS" `Text.isInfixOf` l && "Metadata-Flavor: Google" `Text.isInfixOf` l) loopLines
        assertBool "the loop retries with a pause" $
            any ("sleep 2" `Text.isInfixOf`) loopLines
        assertBool "it reads the attribute installMetadataCaKey publishes" $
            any ("/computeMetadata/v1/project/attributes/ssh-ca" `Text.isInfixOf`) loopLines
    , testCase "running out of attempts still fails, on an empty key file" $
        assertEqual
            "an empty TrustedUserCAKeys file locks everybody out, so sshd is not touched without a key"
            ["done", "test -s /etc/ssh/salmon_ca.pub"]
            (take 2 (dropWhile (/= "done") scriptLines))
    , testCase "sshd is told about the key only after it is there, and restarted last" $ do
        let at needle = [n | (n, l) <- numbered, needle `Text.isInfixOf` l]
        assertBool "" (at "test -s" < at "TrustedUserCAKeys /etc/ssh/salmon_ca.pub' >>")
        assertEqual "" (Just "systemctl restart ssh || systemctl restart sshd") (lookup (length scriptLines) numbered)
    , testCase "the sshd_config line is appended only if missing (a startup script runs every boot)" $
        assertBool "" (any ("grep -qxF 'TrustedUserCAKeys /etc/ssh/salmon_ca.pub' /etc/ssh/sshd_config" `Text.isPrefixOf`) scriptLines)
    , testCase "the login user is created, given passwordless sudo, and named nowhere else" $ do
        assertBool "" ("id -u deployer >/dev/null 2>&1 || useradd -m -s /bin/bash deployer" `elem` scriptLines)
        assertBool "" ("printf '%s ALL=(ALL) NOPASSWD:ALL\\n' deployer > /etc/sudoers.d/deployer" `elem` scriptLines)
        assertBool "" ("chmod 440 /etc/sudoers.d/deployer" `elem` scriptLines)
        assertEqual
            "a different user changes those three lines only"
            3
            (length (filter id (zipWith (/=) scriptLines (Text.lines (VmProvision.caTrustStartupScript "other")))))
    ]
  where
    scriptLines = Text.lines (VmProvision.caTrustStartupScript "deployer")
    numbered = zip [1 :: Int ..] scriptLines
    loopLines =
        takeWhile (/= "done") (dropWhile (not . ("for attempt in" `Text.isPrefixOf`)) scriptLines)

-------------------------------------------------------------------------------
-- Cloud DNS

{- | The shape of @gcloud dns managed-zones describe --format json@, written
from the Cloud DNS API's @ManagedZone@ resource rather than captured from a
live project.
-}
zoneDescribeJson :: Text.Text
zoneDescribeJson =
    Text.unlines
        [ "{"
        , "  \"cloudLoggingConfig\": {\"kind\": \"dns#managedZoneCloudLoggingConfig\"},"
        , "  \"creationTime\": \"2026-10-02T15:04:05.678Z\","
        , "  \"description\": \"a zone\","
        , "  \"dnsName\": \"example.org.\","
        , "  \"id\": \"1234567890123456789\","
        , "  \"kind\": \"dns#managedZone\","
        , "  \"name\": \"example-zone\","
        , "  \"nameServers\": ["
        , "    \"ns-cloud-c1.googledomains.com.\","
        , "    \"ns-cloud-c2.googledomains.com.\","
        , "    \"ns-cloud-c3.googledomains.com.\","
        , "    \"ns-cloud-c4.googledomains.com.\""
        , "  ],"
        , "  \"visibility\": \"public\""
        , "}"
        ]

cloudDnsTests :: [TestTree]
cloudDnsTests =
    [ testCase "create names the zone, its DNS name with the trailing dot, a description and public visibility" $
        assertEqual
            ""
            ["dns", "managed-zones", "create", "example-zone", "--dns-name", "example.org.", "--description", "a zone", "--visibility", "public", "--project", "my-project", "--quiet"]
            (processArgs (prepare CloudDns.cloudDnsCommand (CloudDns.ZonesCreate zone)))
    , testCase "describe asks for JSON" $
        assertEqual
            ""
            ["dns", "managed-zones", "describe", "example-zone", "--format", "json", "--project", "my-project", "--quiet"]
            (processArgs (prepare CloudDns.cloudDnsCommand (CloudDns.ZonesDescribe zone)))
    , testCase "delete is quiet" $
        assertEqual
            ""
            ["dns", "managed-zones", "delete", "example-zone", "--quiet", "--project", "my-project"]
            (processArgs (prepare CloudDns.cloudDnsCommand (CloudDns.ZonesDelete zone)))
    , testCase "fqdn lower-cases and ends in exactly one dot" $
        assertEqual "" ["example.org.", "example.org.", "example.org."] (map CloudDns.fqdn ["example.org", "Example.ORG.", " example.org..\n"])
    , testCase "the assigned name servers are read in order" $
        assertEqual
            ""
            (Right ["ns-cloud-c1.googledomains.com.", "ns-cloud-c2.googledomains.com.", "ns-cloud-c3.googledomains.com.", "ns-cloud-c4.googledomains.com."])
            (CloudDns.describedNameServers <$> CloudDns.parseZoneDescribe described)
    , testCase "a description with no nameServers parses to none" $
        assertEqual
            ""
            (Right (CloudDns.ZoneDescription "example.org." []))
            (CloudDns.parseZoneDescribe "{\"dnsName\": \"example.org.\"}")
    , testCase "a zone described for the declared DNS name is satisfied" $
        assertEqual "" Success (CloudDns.interpretZoneDescribe zone ExitSuccess described)
    , testCase "the declared name's dot and case do not matter" $
        assertEqual "" Success (CloudDns.interpretZoneDescribe (zone {CloudDns.zoneDnsName = "Example.org."}) ExitSuccess described)
    , testCase "describe failing means the zone is absent" $
        assertBool "" (isFailure (CloudDns.interpretZoneDescribe zone (ExitFailure 1) ""))
    , testCase "a zone of that name serving another domain is a failure naming both" $
        case CloudDns.interpretZoneDescribe (zone {CloudDns.zoneDnsName = "example.net"}) ExitSuccess described of
            Failure why -> do
                assertBool (Text.unpack why) ("example.org." `Text.isInfixOf` why)
                assertBool (Text.unpack why) ("example.net." `Text.isInfixOf` why)
            other -> assertBool ("expected a Failure, got " <> show other) False
    , testCase "output that is not a zone description cannot be judged" $
        assertEqual "" Unknown (CloudDns.interpretZoneDescribe zone ExitSuccess "not json")
    ]
  where
    zone = CloudDns.ManagedZone "example-zone" (Core.Project "my-project") "example.org" "a zone"
    described = Text.encodeUtf8 zoneDescribeJson

cloudDnsRecordTests :: [TestTree]
cloudDnsRecordTests =
    [ testCase "create names the record, its zone, type, TTL and data" $
        assertEqual
            ""
            ["dns", "record-sets", "create", "www.example.org.", "--zone", "example-zone", "--type", "A", "--project", "my-project", "--ttl", "300", "--rrdatas=192.0.2.1,192.0.2.2", "--quiet"]
            (args (CloudDns.RecordSetsCreate a))
    , testCase "update differs from create by its verb only" $
        assertEqual
            ""
            (map (\w -> if w == "create" then "update" else w) (args (CloudDns.RecordSetsCreate a)))
            (args (CloudDns.RecordSetsUpdate a))
    , testCase "describe asks for JSON, by name and type" $
        assertEqual
            ""
            ["dns", "record-sets", "describe", "www.example.org.", "--zone", "example-zone", "--type", "A", "--project", "my-project", "--format", "json", "--quiet"]
            (args (CloudDns.RecordSetsDescribe a))
    , testCase "delete names the record and its type" $
        assertEqual
            ""
            ["dns", "record-sets", "delete", "www.example.org.", "--zone", "example-zone", "--type", "A", "--project", "my-project", "--quiet"]
            (args (CloudDns.RecordSetsDelete a))
    , testCase "a CNAME's target gets its trailing dot" $
        assertEqual "" ["--rrdatas=target.example.net."] (rrdataFlag (args (CloudDns.RecordSetsCreate cname)))
    , testCase "a TXT is quoted, and a comma in it moves the list separator" $
        assertEqual "" ["--rrdatas=^;^\"v=spf1 ip4:192.0.2.0/24,-all\";\"second\""] (rrdataFlag (args (CloudDns.RecordSetsCreate txt)))
    , testCase "the separator is one no datum contains" $ do
        assertEqual "" "a,b" (CloudDns.renderRrdatas ["a", "b"])
        assertEqual "" "^|^a,;|b" (CloudDns.renderRrdatas ["a,;", "b"])
        assertEqual "" "^|||^,;|#~%@!|||x||" (CloudDns.renderRrdatas [",;|#~%@!", "x||"])
    , testCase "TXT data escapes quotes and backslashes" $
        assertEqual "" "\"say \\\"hi\\\" \\\\ bye\"" (CloudDns.txtRdata "say \"hi\" \\ bye")
    , testCase "a long TXT is split into strings of 255 and reads back whole" $ do
        let long = Text.replicate 60 "0123456789"
            rdata = CloudDns.txtRdata long
        assertEqual "" [257, 257, 92] (map Text.length (Text.splitOn " " rdata))
        assertEqual "" long (CloudDns.txtContent rdata)
    , testCase "txtContent undoes txtRdata, spaces and escapes included" $
        mapM_
            (\t -> assertEqual (Text.unpack t) t (CloudDns.txtContent (CloudDns.txtRdata t)))
            ["v=spf1 -all", "say \"hi\" \\ bye", "", "a  b", "trailing \\"]
    , testCase "txtContent takes unquoted data as it is" $
        assertEqual "" "plain" (CloudDns.txtContent "plain")
    , testCase "the description's TTL and data are read" $
        assertEqual "" (Right (CloudDns.RecordDescription 300 ["192.0.2.2", "192.0.2.1"])) (CloudDns.parseRecordDescribe (described 300 ["192.0.2.2", "192.0.2.1"]))
    , testCase "the declared data in any order is satisfied" $
        assertEqual "" Success (CloudDns.interpretRecordDescribe a ExitSuccess (described 300 ["192.0.2.2", "192.0.2.1"]))
    , testCase "describe failing means the record is absent" $
        assertBool "" (isFailure (CloudDns.interpretRecordDescribe a (ExitFailure 1) ""))
    , testCase "other data is a failure naming both" $
        case CloudDns.interpretRecordDescribe a ExitSuccess (described 300 ["192.0.2.9"]) of
            Failure why -> do
                assertBool (Text.unpack why) ("192.0.2.9" `Text.isInfixOf` why)
                assertBool (Text.unpack why) ("192.0.2.1, 192.0.2.2" `Text.isInfixOf` why)
            other -> assertBool ("expected a Failure, got " <> show other) False
    , testCase "a subset of the declared data is a failure" $
        assertBool "" (isFailure (CloudDns.interpretRecordDescribe a ExitSuccess (described 300 ["192.0.2.1"])))
    , testCase "another TTL is a failure naming both" $
        case CloudDns.interpretRecordDescribe a ExitSuccess (described 60 ["192.0.2.1", "192.0.2.2"]) of
            Failure why -> assertBool (Text.unpack why) ("60" `Text.isInfixOf` why && "300" `Text.isInfixOf` why)
            other -> assertBool ("expected a Failure, got " <> show other) False
    , testCase "output that is not a record description cannot be judged" $
        assertEqual "" Unknown (CloudDns.interpretRecordDescribe a ExitSuccess "not json")
    , testCase "a CNAME compares whatever the dot and case" $
        assertEqual "" Success (CloudDns.interpretRecordDescribe (cname {CloudDns.recordData = ["Target.Example.NET"]}) ExitSuccess (described 300 ["target.example.net."]))
    , testCase "a TXT compares by content, quoted as Cloud DNS reports it" $
        assertEqual "" Success (CloudDns.interpretRecordDescribe txt ExitSuccess (described 300 ["\"second\"", "\"v=spf1 ip4:192.0.2.0/24,\" \"-all\""]))
    , testCase "an AAAA compares whatever the case" $
        assertEqual "" Success (CloudDns.interpretRecordDescribe (a {CloudDns.recordType = CloudDns.AAAA, CloudDns.recordData = ["2001:DB8::1"]}) ExitSuccess (described 300 ["2001:db8::1"]))
    , testCase "up creates what describe did not find and updates what it did" $ do
        assertEqual "" ["create"] (verb (CloudDns.recordUpCommand a (ExitFailure 1)))
        assertEqual "" ["update"] (verb (CloudDns.recordUpCommand a ExitSuccess))
    , testCase "a writable record set has no problems, at the apex included" $ do
        assertEqual "" [] (CloudDns.recordSetProblems a)
        assertEqual "" [] (CloudDns.recordSetProblems (a {CloudDns.recordName = "Example.org"}))
        assertEqual "" [] (CloudDns.recordSetProblems cname)
    , testCase "no data, a name outside the zone, a CNAME at the apex or with two targets are refused" $ do
        assertEqual "" 1 (length (CloudDns.recordSetProblems (a {CloudDns.recordData = []})))
        assertEqual "" 1 (length (CloudDns.recordSetProblems (a {CloudDns.recordName = "www.example.net"})))
        assertEqual "" 1 (length (CloudDns.recordSetProblems (a {CloudDns.recordName = "wwwexample.org"})))
        assertEqual "" 1 (length (CloudDns.recordSetProblems (cname {CloudDns.recordName = "example.org"})))
        assertEqual "" 1 (length (CloudDns.recordSetProblems (cname {CloudDns.recordData = ["a.example.net", "b.example.net"]})))
    , testCase "a record set that cannot be written fails its check whatever is live" $
        assertBool "" (isFailure (CloudDns.interpretRecordDescribe (a {CloudDns.recordName = "www.example.net"}) ExitSuccess (described 300 ["192.0.2.1", "192.0.2.2"])))
    , testGroup "MX" mxTests
    , testCase "A, AAAA, CNAME and TXT nodes are described as before MX existed" $ do
        let node rs = only (CloudDns.recordSet silent ignoreTrack rs)
            key :: CloudDns.RecordSet -> Text.Text -> (Text.Text, Text.Text, Text.Text, Text.Text)
            key rs t = ("my-project", "example-zone", CloudDns.fqdn rs.recordName, t)
            aaaa = a{CloudDns.recordType = CloudDns.AAAA, CloudDns.recordData = ["2001:DB8::1"]}
        mapM_
            ( \(rs, t, wantHelp, wantNotes) -> do
                assertEqual "ref" (mkRef "gcp-dns-record" (key rs t)) (node rs).extension.ref
                assertEqual "help" wantHelp (node rs).extension.help
                assertEqual "notes" wantNotes (node rs).extension.notes
            )
            [ (a, "A", "sets DNS record A www.example.org. in zone example-zone", ["ttl 300", "192.0.2.1 192.0.2.2"])
            , (aaaa, "AAAA", "sets DNS record AAAA www.example.org. in zone example-zone", ["ttl 300", "2001:db8::1"])
            , (cname, "CNAME", "sets DNS record CNAME alias.example.org. in zone example-zone", ["ttl 300", "target.example.net."])
            , (txt, "TXT", "sets DNS record TXT example.org. in zone example-zone", ["ttl 300", "second v=spf1 ip4:192.0.2.0/24,-all"])
            ]
        assertEqual "" ["--rrdatas=2001:db8::1"] (rrdataFlag (args (CloudDns.RecordSetsCreate aaaa)))
    ]
  where
    only o = case Map.elems (Dag.dagNodes (Dag.foldDag Dag.sameRepresentative (evalDeps o))) of
        [act] -> act
        acts -> error ("expected one node, got " <> show (length acts))
    mx = CloudDns.mxRecordSet zone "example.org" 3600 [CloudDns.MailExchanger 10 "mx1.mail.example.net", CloudDns.MailExchanger 20 "MX2.mail.example.net."]
    mxTests =
        [ testCase "a record set of exchangers is one datum per exchanger, the name dotted" $
            assertEqual "" (CloudDns.RecordSet zone "example.org" CloudDns.MX 3600 ["10 mx1.mail.example.net.", "20 mx2.mail.example.net."]) mx
        , testCase "create hands gcloud preference and server, at the apex" $
            assertEqual
                ""
                ["dns", "record-sets", "create", "example.org.", "--zone", "example-zone", "--type", "MX", "--project", "my-project", "--ttl", "3600", "--rrdatas=10 mx1.mail.example.net.,20 mx2.mail.example.net.", "--quiet"]
                (args (CloudDns.RecordSetsCreate mx))
        , testCase "a datum written by hand is sent in the same form" $
            assertEqual
                ""
                (args (CloudDns.RecordSetsCreate mx))
                (args (CloudDns.RecordSetsCreate mx{CloudDns.recordData = [" 10   MX1.mail.example.net", "20\tmx2.mail.example.net."]}))
        , testCase "describe and delete name the type" $ do
            assertEqual "" ["--type", "MX"] (take 2 (drop 6 (args (CloudDns.RecordSetsDescribe mx))))
            assertEqual "" ["--type", "MX"] (take 2 (drop 6 (args (CloudDns.RecordSetsDelete mx))))
        , testCase "a subdomain takes one too" $ do
            let sub = CloudDns.mxRecordSet zone "bounce.example.org" 300 [CloudDns.MailExchanger 10 "feedback.mail.example.net"]
            assertEqual "" [] (CloudDns.recordSetProblems sub)
            assertEqual "" "bounce.example.org." (args (CloudDns.RecordSetsCreate sub) !! 3)
        , testCase "read-back compares whatever the order, the dot and the case" $ do
            assertEqual "" Success (CloudDns.interpretRecordDescribe mx ExitSuccess (described 3600 ["20 mx2.mail.example.net.", "10 mx1.mail.example.net."]))
            assertEqual "" Success (CloudDns.interpretRecordDescribe mx ExitSuccess (described 3600 ["20 MX2.mail.example.net", "10  mx1.mail.example.net"]))
        , testCase "another preference, a missing exchanger or an extra one is a failure naming both sets" $ do
            case CloudDns.interpretRecordDescribe mx ExitSuccess (described 3600 ["10 mx1.mail.example.net.", "30 mx2.mail.example.net."]) of
                Failure why -> do
                    assertBool (Text.unpack why) ("30 mx2.mail.example.net." `Text.isInfixOf` why)
                    assertBool (Text.unpack why) ("20 mx2.mail.example.net." `Text.isInfixOf` why)
                other -> assertBool (show other) False
            assertBool "" (isFailure (CloudDns.interpretRecordDescribe mx ExitSuccess (described 3600 ["10 mx1.mail.example.net."])))
            assertBool "" (isFailure (CloudDns.interpretRecordDescribe mx ExitSuccess (described 3600 ["10 mx1.mail.example.net.", "20 mx2.mail.example.net.", "30 mx3.mail.example.net."])))
            assertBool "" (isFailure (CloudDns.interpretRecordDescribe mx ExitSuccess (described 300 ["10 mx1.mail.example.net.", "20 mx2.mail.example.net."])))
        , testCase "parseMxDatum reads a preference and a name, and nothing else" $ do
            assertEqual "" (Just (CloudDns.MailExchanger 10 "mail.example.org.")) (CloudDns.parseMxDatum "10 Mail.example.org")
            assertEqual "" (Just (CloudDns.MailExchanger 0 ".")) (CloudDns.parseMxDatum "0 .")
            mapM_
                (\d -> assertEqual (Text.unpack d) Nothing (CloudDns.parseMxDatum d))
                ["mail.example.org", "10", "", "ten mail.example.org", "-1 mail.example.org", "10 mail.example.org extra", "1234567 mail.example.org"]
        , testCase "a datum that is not an exchanger, a preference too large, an address, a server twice are refused" $ do
            assertEqual "" [] (CloudDns.recordSetProblems mx)
            assertEqual "" [] (CloudDns.recordSetProblems (CloudDns.mxRecordSet zone "example.org" 300 [CloudDns.MailExchanger 0 "."]))
            let problems ds = length (CloudDns.recordSetProblems mx{CloudDns.recordData = ds})
            assertEqual "" 1 (problems [])
            assertEqual "" 1 (problems ["mail.example.net"])
            assertEqual "" 1 (problems ["70000 mail.example.net"])
            assertEqual "" 1 (problems ["10 192.0.2.1"])
            assertEqual "" 1 (problems ["10 2001:db8::1"])
            assertEqual "" 1 (problems ["10 mail.example.net", "20 MAIL.example.net."])
            assertEqual "" 1 (problems ["0 .", "10 mail.example.net"])
            assertEqual "" 1 (problems ["10 ."])
            assertBool "" (isFailure (CloudDns.interpretRecordDescribe mx{CloudDns.recordData = ["mail.example.net"]} ExitSuccess (described 3600 ["mail.example.net"])))
        , testCase "the node is keyed on name and type, exchangers in the notes" $ do
            let node rs = only (CloudDns.recordSet silent ignoreTrack rs)
            assertEqual "" (mkRef "gcp-dns-record" ("my-project" :: Text.Text, "example-zone" :: Text.Text, "example.org." :: Text.Text, "MX" :: Text.Text)) (node mx).extension.ref
            assertEqual "" "sets DNS record MX example.org. in zone example-zone" (node mx).extension.help
            assertEqual "" ["ttl 3600", "10 mx1.mail.example.net. 20 mx2.mail.example.net."] (node mx).extension.notes
            assertEqual "" (node mx).extension.notes (node mx{CloudDns.recordData = reverse mx.recordData}).extension.notes
            assertBool "" ((node mx).extension.ref /= (node txt).extension.ref)
        ]
    zone = CloudDns.ManagedZone "example-zone" (Core.Project "my-project") "example.org" "a zone"
    a = CloudDns.RecordSet zone "www.example.org" CloudDns.A 300 ["192.0.2.1", "192.0.2.2"]
    cname = CloudDns.RecordSet zone "alias.example.org." CloudDns.CNAME 300 ["target.example.net"]
    txt = CloudDns.RecordSet zone "example.org" CloudDns.TXT 300 ["v=spf1 ip4:192.0.2.0/24,-all", "second"]
    args = processArgs . prepare CloudDns.cloudDnsCommand
    verb = take 1 . drop 2 . args
    rrdataFlag = filter ("--rrdatas=" `isPrefixOf`)
    described :: Int -> [Text.Text] -> ByteString.ByteString
    described ttl rrdatas =
        LByteString.toStrict $
            encode $
                object
                    [ "kind" .= ("dns#resourceRecordSet" :: Text.Text)
                    , "name" .= ("www.example.org." :: Text.Text)
                    , "type" .= ("A" :: Text.Text)
                    , "ttl" .= ttl
                    , "rrdatas" .= rrdatas
                    ]
