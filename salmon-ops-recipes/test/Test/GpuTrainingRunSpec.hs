{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | Layer 0 for "SreBox.Gcp.TrainingRun" and the GPU attachment of
"Salmon.Builtin.Nodes.Gcp.Compute": rendered argv and start-up script,
refusals, the budget gate against stand-in programs, the wait against a fake
clock, and the whole graph through 'UpDown.upTree' against fake 'Effects'
(no gcloud runs, nothing is created anywhere).
-}
module Test.GpuTrainingRunSpec (tests) where

import Control.Exception (throwIO)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Foldable (toList)
import Data.Functor.Identity (runIdentity)
import Data.IORef
import Data.List (isInfixOf, isSubsequenceOf)
import qualified Data.Map as Map
import qualified Data.Text as Text
import qualified Data.ByteString as ByteString
import Data.Time.Clock (UTCTime (..), addUTCTime)
import Data.Time.Calendar (fromGregorian)
import GHC.IO.Exception (ExitCode (..))
import System.Directory (createDirectoryIfMissing, doesFileExist, getPermissions, setOwnerExecutable, setPermissions)
import System.FilePath (takeDirectory, (</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Process.ListLike (CmdSpec (..), cmdspec)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)

import qualified Salmon.Actions.UpDown as UpDown
import Salmon.Actions.UpDown (CheckResult (..))
import Salmon.Builtin.Extension
import Salmon.Builtin.Nodes.Binary (prepare)
import Salmon.Op.OpGraph (OpGraph (..))
import qualified Salmon.Builtin.Nodes.Gcp.Compute as Compute
import qualified Salmon.Builtin.Nodes.Gcp.Core as Core
import Salmon.Reporter (silent)
import SreBox.Gcp.TrainingRun

tests :: TestTree
tests =
    testGroup
        "GPU training run (Layer 0)"
        [ testGroup "Compute GPUs" gpuTests
        , testGroup "declaration" declarationTests
        , testGroup "bucket objects" objectTests
        , testGroup "Compute termination" terminationTests
        , testGroup "budget gate" gateTests
        , testGroup "wait" waitTests
        , testGroup "graph against fakes" graphTests
        ]

-------------------------------------------------------------------------------

argsOf :: Compute.ComputeCommand -> [String]
argsOf c = case cmdspec (prepare Compute.computeCommand c) of
    RawCommand _ args -> args
    ShellCommand s -> [s]

trainingArgs :: TrainingCommand -> [String]
trainingArgs c = case cmdspec (prepare trainingCommand c) of
    RawCommand "gcloud" args -> args
    other -> error (show other)

spec0 :: FilePath -> TrainingSpec
spec0 root =
    TrainingSpec
        { tsRunId = "r1"
        , tsProject = Core.Project "p"
        , tsZone = Core.Zone "europe-west4-a"
        , tsSize = SmallGpu
        , tsShape = Nothing
        , tsVmImageFamily = "some-gpu-family"
        , tsVmImageProject = "some-image-project"
        , tsVmMetadata = Map.singleton "install-nvidia-driver" "True"
        , tsDiskGb = 100
        , tsNetwork = "default"
        , tsSubnet = "default"
        , tsServiceAccount = Just "trainer@p.iam.gserviceaccount.com"
        , tsScopes = ["storage-rw"]
        , tsImage = "europe-docker.pkg.dev/p/repo/trainer:1"
        , tsArgs = ["--epochs", "3", "it's"]
        , tsBucket = "staging-bucket"
        , tsDatasetDir = root </> "export"
        , tsOutputDir = root </> "out"
        , tsStateDir = root </> "state"
        , tsMaxDurationSeconds = 3600
        , tsPollSeconds = 60
        , tsHourlyRateMinor = 60
        , tsCurrency = "USD"
        , tsBudgetCapMinor = 1000
        , tsBudgetGate = Nothing
        , tsSpot = False
        }

baseInstance :: Compute.Instance
baseInstance = trainingInstance (spec0 "/r") "/r/state/r1/startup-script.sh"

-------------------------------------------------------------------------------

gpuTests :: [TestTree]
gpuTests =
    [ testCase "NoGpu renders nothing: no accelerator, no maintenance policy, no note" $ do
        let args = argsOf (Compute.InstancesCreate baseInstance{Compute.instanceGpu = Compute.NoGpu})
        assertBool (show args) (not (any (`elem` ["--accelerator", "--maintenance-policy"]) args))
        assertEqual "" [] (Compute.gpuArgs Compute.NoGpu)
    , testCase "an attached GPU is --accelerator type=T,count=N with TERMINATE on maintenance" $
        assertEqual
            ""
            ["--accelerator", "type=nvidia-tesla-t4,count=2", "--maintenance-policy", "TERMINATE"]
            (Compute.gpuArgs (Compute.AttachedGpu "nvidia-tesla-t4" 2))
    , testCase "a bundled GPU only asks for TERMINATE on maintenance" $
        assertEqual "" ["--maintenance-policy", "TERMINATE"] (Compute.gpuArgs Compute.BundledGpu)
    , testCase "an attached GPU must have a plain type and a count of at least 1" $ do
        assertEqual "" [] (Compute.gpuProblems (Compute.AttachedGpu "nvidia-l4" 1))
        assertEqual "" 1 (length (Compute.gpuProblems (Compute.AttachedGpu "nvidia-l4" 0)))
        assertEqual "" 1 (length (Compute.gpuProblems (Compute.AttachedGpu "x,count=9" 1)))
    ]

-------------------------------------------------------------------------------

declarationTests :: [TestTree]
declarationTests =
    [ testCase "the instance: label, GCP-side run limit, GPUs, script by file, declared scopes" $ do
        let args = argsOf (Compute.InstancesCreate baseInstance)
        mapM_
            (\sub -> assertBool (show sub <> " in " <> show args) (sub `isSubsequenceOf` args))
            [ ["compute", "instances", "create", "salmon-train-r1"]
            , ["--machine-type", "n1-standard-8"]
            , ["--image-family", "some-gpu-family"]
            , ["--metadata-from-file", "startup-script=/r/state/r1/startup-script.sh"]
            , ["--scopes", "storage-rw"]
            , ["--max-run-duration", "5400s", "--instance-termination-action", "DELETE"]
            , ["--metadata-from-file", "shutdown-script=/r/state/r1/shutdown-script.sh"]
            , ["--labels", "salmon-training=r1"]
            , ["--accelerator", "type=nvidia-tesla-t4,count=1", "--maintenance-policy", "TERMINATE"]
            ]
        assertBool "the dataset's path is not in the instance's argv" (not (any ("export" `isInfixOf`) args))
        assertBool "standard provisioning unless spot is asked for" ("--provisioning-model" `notElem` args)
    , testCase "spot: --provisioning-model SPOT, still DELETE at the limit, noted" $ do
        let inst = trainingInstance (spec0 "/r"){tsSpot = True} "/r/state/r1/startup-script.sh"
            args = argsOf (Compute.InstancesCreate inst)
        assertBool (show args) (["--provisioning-model", "SPOT", "--max-run-duration", "5400s", "--instance-termination-action", "DELETE"] `isSubsequenceOf` args)
    , testCase "the large size is a bundled A100 machine type" $ do
        let args = argsOf (Compute.InstancesCreate (trainingInstance (spec0 "/r"){tsSize = LargeGpu} "/s"))
        assertBool (show args) (["--machine-type", "a2-highgpu-1g"] `isSubsequenceOf` args)
        assertBool (show args) ("--accelerator" `notElem` args)
    , testCase "gcloud commands: staging, done, copy-out and the teardown reads, all --quiet" $ do
        let s = spec0 "/r"
        assertEqual "" ["storage", "rsync", "--recursive", "--custom-metadata=salmon-training=r1", "/r/export", "gs://staging-bucket/salmon-training/r1/in", "--project", "p", "--quiet"] (trainingArgs (StageDataset s))
        assertEqual "" ["storage", "objects", "list", "gs://staging-bucket/salmon-training/r1/**", "--raw", "--format=json", "--project", "p", "--quiet"] (trainingArgs (ListObjects s))
        assertEqual "" ["storage", "rm", "--read-paths-from-stdin", "--project", "p", "--quiet"] (trainingArgs (DeleteObjects s))
        assertEqual "" ["storage", "cat", "gs://staging-bucket/salmon-training/r1/done", "--project", "p", "--quiet"] (trainingArgs (ReadDone s))
        assertEqual "" ["storage", "rsync", "--recursive", "gs://staging-bucket/salmon-training/r1/out", "/r/out/r1", "--project", "p", "--quiet"] (trainingArgs (CopyOut s))
        assertEqual "" ["compute", "disks", "describe", "salmon-train-r1", "--format=value(name)", "--zone", "europe-west4-a", "--project", "p", "--quiet"] (trainingArgs (DescribeDisk s))
        assertEqual "" ["compute", "instances", "list", "--filter=labels.salmon-training=r1", "--format=value(name)", "--project", "p", "--quiet"] (trainingArgs (ListLabelled s))
    , testCase "a sound declaration has no problem and is admitted" $ do
        assertEqual "" [] (trainingProblems (spec0 "/r"))
        assertEqual "" (Right ()) (admissionDecision (spec0 "/r"))
    , testCase "the estimate is the hourly rate times the run limit, rounded up" $ do
        -- 60 an hour for 3600 + 1800 seconds
        assertEqual "" 90 (estimateMinor (spec0 "/r"))
        assertEqual "" 2 (estimateMinor (spec0 "/r"){tsHourlyRateMinor = 1})
    , testCase "an estimate above the cap is refused, naming both" $
        case admissionDecision (spec0 "/r"){tsBudgetCapMinor = 89} of
            Left why -> assertBool (Text.unpack why) ("90" `Text.isInfixOf` why && "89" `Text.isInfixOf` why)
            Right () -> assertFailure "admitted above the cap"
    , testCase "bad declarations are refused" $ do
        let bad f = assertBool "" (not (null (trainingProblems (f (spec0 "/r")))))
        bad (\s -> s{tsRunId = "R1"})
        bad (\s -> s{tsRunId = "r1-"})
        bad (\s -> s{tsRunId = Text.replicate 41 "a"})
        bad (\s -> s{tsDatasetDir = "relative"})
        bad (\s -> s{tsScopes = ["logging-write"]})
        bad (\s -> s{tsImage = "img; rm -rf /"})
        bad (\s -> s{tsPollSeconds = 1})
        bad (\s -> s{tsVmImageFamily = ""})
        bad (\s -> s{tsBudgetGate = Just (BudgetGate "gate" [] 10)})
    , testCase "the start-up script: prefix, quoted image and args, done written last, nothing local" $ do
        let script = startupScript (spec0 "/r")
            ls = Text.lines script
        assertBool "" ("P='gs://staging-bucket/salmon-training/r1'" `elem` ls)
        assertBool "" (any ("docker run --rm --gpus all" `Text.isPrefixOf`) ls)
        assertBool "" ("'europe-docker.pkg.dev/p/repo/trainer:1' '--epochs' '3' 'it'\\''s'" `Text.isInfixOf` script)
        assertBool "" ("gcloud auth configure-docker 'europe-docker.pkg.dev'" `elem` ls)
        assertBool "the local export's path is not in the script" (not ("/r/export" `Text.isInfixOf` script))
        assertBool "a staging failure is recorded" (("finish " <> Text.pack (show stagingFailedCode)) `Text.isInfixOf` script)
        assertBool "the mark" ("M='--custom-metadata=salmon-training=r1'" `elem` ls)
        let uploads = filter (\l -> any (`Text.isInfixOf` l) ["gcloud storage cp", "gcloud storage rsync --recursive \"$M\" \"$W/out\""]) ls
            unmarked = filter (\l -> ("gcloud storage cp" `Text.isInfixOf` l || "\"$P/out\"" `Text.isInfixOf` l) && not ("\"$M\"" `Text.isInfixOf` l)) ls
        assertBool (show uploads) (length uploads >= 4)
        assertEqual "every upload carries the mark" [] unmarked
    , testCase "the shutdown script: one marked sync of /out, never done" $ do
        let script = shutdownScript (spec0 "/r")
        assertBool (Text.unpack script) ("gcloud storage rsync --recursive '--custom-metadata=salmon-training=r1' \"$W/out\" 'gs://staging-bucket/salmon-training/r1/out'" `Text.isInfixOf` script)
        assertBool "" (not ("done" `Text.isInfixOf` script))
    , testCase "an image outside Artifact Registry gets no docker credential helper" $
        assertBool "" (not ("configure-docker" `Text.isInfixOf` startupScript (spec0 "/r"){tsImage = "docker.io/library/trainer:1"}))
    , testCase "outcomes round-trip; done is an exit code, anything else is not done" $ do
        mapM_ (\o -> assertEqual "" (Just o) (parseOutcome (renderOutcome o))) [ExitedWith 0, ExitedWith 3, TimedOut, BudgetStopped, InstanceGone]
        assertEqual "" (DoneWith 0) (interpretDone ExitSuccess "0\n")
        assertEqual "" NotDone (interpretDone ExitSuccess "garbage")
        assertEqual "" NotDone (interpretDone (ExitFailure 1) "")
    , testCase "leftovers: nothing is Success; any present is a Failure; an unreadable one is Unknown" $ do
        let s = spec0 "/r"
            none = Leftovers Core.Absent Core.Absent (Right []) (Right [])
        assertEqual "" Success (judgeLeftovers s none)
        assertBool "" (isFailure (judgeLeftovers s none{leftDisk = Core.Present}))
        assertBool "" (isFailure (judgeLeftovers s none{leftLabelled = Right ["salmon-train-other"]}))
        assertEqual "" Unknown (judgeLeftovers s none{leftInstance = Core.Undetermined "exit 1"})
        assertBool "" (isFailure (judgeLeftovers s none{leftObjects = Right ["salmon-training/r1/out/model.bin"]}))
        assertEqual "" Unknown (judgeLeftovers s none{leftObjects = Left "listing exited 1"})
    , testCase "instance status: not found is absent, stopping or stopped is stopped, an error is unseen" $ do
        assertEqual "" InstanceUp (interpretInstanceSeen ExitSuccess "RUNNING\n" "")
        assertEqual "" InstanceUp (interpretInstanceSeen ExitSuccess "STAGING" "")
        assertEqual "" (InstanceStopped "TERMINATED") (interpretInstanceSeen ExitSuccess "TERMINATED\n" "")
        assertEqual "" InstanceAbsent (interpretInstanceSeen (ExitFailure 1) "" "ERROR: (gcloud.compute.instances.describe) Could not fetch resource:\n - The resource 'projects/p/zones/z/instances/salmon-train-r1' was not found\n")
        case interpretInstanceSeen (ExitFailure 1) "" "ERROR: permission denied" of
            InstanceUnseen _ -> pure ()
            other -> assertFailure (show other)
    ]

-------------------------------------------------------------------------------

objectTests :: [TestTree]
objectTests =
    [ testCase "a raw listing: names, generations, marks from metadata or custom_fields" $ do
        let out =
                "[{\"name\": \"salmon-training/r1/in/a.csv\", \"generation\": \"17\", \"metadata\": {\"salmon-training\": \"r1\"}},"
                    <> " {\"name\": \"salmon-training/r1/out/model.bin\", \"generation\": 18, \"custom_fields\": {\"salmon-training\": \"r1\"}},"
                    <> " {\"name\": \"salmon-training/r1/out/theirs\", \"generation\": \"19\"},"
                    <> " {\"name\": \"salmon-training/r1/out/other-run\", \"generation\": \"20\", \"metadata\": {\"salmon-training\": \"r2\"}}]"
        assertEqual
            ""
            ( Right
                [ StoredObject "salmon-training/r1/in/a.csv" "17" True
                , StoredObject "salmon-training/r1/out/model.bin" "18" True
                , StoredObject "salmon-training/r1/out/theirs" "19" False
                , StoredObject "salmon-training/r1/out/other-run" "20" False
                ]
            )
            (parseObjectList (spec0 "/r") ExitSuccess out "")
    , testCase "nothing under the prefix is an empty list; another failure or a half-read listing is not" $ do
        let s = spec0 "/r"
        assertEqual "" (Right []) (parseObjectList s (ExitFailure 1) "" "ERROR: (gcloud.storage.objects.list) One or more URLs matched no objects.\n")
        assertEqual "" (Right []) (parseObjectList s ExitSuccess "[]" "")
        assertBool "" (isLeft (parseObjectList s (ExitFailure 1) "" "ERROR: 403 forbidden"))
        assertBool "" (isLeft (parseObjectList s ExitSuccess "[{\"name\": \"x\"}]" ""))
        assertBool "" (isLeft (parseObjectList s ExitSuccess "not json" ""))
    , testCase "only marked objects under the run's own prefix are owned; deletion names each generation, on stdin" $ do
        let s = spec0 "/r"
            objs =
                [ StoredObject "salmon-training/r1/out/model.bin" "18" True
                , StoredObject "salmon-training/r1/out/theirs" "19" False
                , StoredObject "salmon-training/r10/out/x" "21" True
                , StoredObject "salmon-training/r1/out/bad\nname" "22" True
                ]
        assertEqual "" [StoredObject "salmon-training/r1/out/model.bin" "18" True, StoredObject "salmon-training/r1/out/bad\nname" "22" True] (ownedObjects s objs)
        assertEqual "" "gs://staging-bucket/salmon-training/r1/out/model.bin#18\n" (deletionInput s objs)
    ]

isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft _ = False

isFailure :: CheckResult -> Bool
isFailure (Failure _) = True
isFailure _ = False

-------------------------------------------------------------------------------

writeScript :: FilePath -> String -> IO FilePath
writeScript path body = do
    writeFile path ("#!/bin/sh\n" <> body)
    p <- getPermissions path
    setPermissions path (setOwnerExecutable True p)
    pure path

request0 :: GateRequest
request0 = GateRequest GateAdmit "r1" 90 0 "USD" 0 3600

gateTests :: [TestTree]
gateTests =
    [ testCase "a request round-trips through its JSON, finish included; another contract is refused" $ do
        mapM_
            (\r -> assertEqual "" (Right r) (parseGateRequest (gateRequestJson r)))
            [request0, request0{reqPhase = GateContinue, reqSpentMinor = 12, reqElapsedSeconds = 700}, request0{reqPhase = GateFinish}]
        let other = case gateRequestJson request0 of
                Aeson.Object o -> Aeson.Object (KeyMap.insert "contract" (Aeson.String "salmon-budget-gate/9") o)
                v -> v
        assertBool "" (isLeft (parseGateRequest other))
    , testCase "exit 0 is yes, 1 is no, others undetermined; the request arrives on stdin" $
        withSystemTempDirectory "gate" $ \d -> do
            yes <- writeScript (d </> "yes") ("cat > " <> (d </> "stdin") <> "\nexit 0\n")
            no <- writeScript (d </> "no") "exit 1\n"
            odd' <- writeScript (d </> "odd") "echo secret-looking-output; exit 3\n"
            assertEqual "" GateYes =<< askGate (BudgetGate yes [] 10) request0
            seen <- ByteString.readFile (d </> "stdin")
            case Aeson.decodeStrict seen of
                Just (Aeson.Object o) -> do
                    assertEqual "" (Just (Aeson.String "salmon-budget-gate/0")) (KeyMap.lookup "contract" o)
                    assertEqual "" (Just (Aeson.String "admit")) (KeyMap.lookup "phase" o)
                    assertEqual "" (Just (Aeson.Number 90)) (KeyMap.lookup "estimate_minor" o)
                _ -> assertFailure ("not a JSON object: " <> show seen)
            assertEqual "" GateNo =<< askGate (BudgetGate no [] 10) request0
            answer <- askGate (BudgetGate odd' [] 10) request0
            case answer of
                GateUndetermined why -> assertBool "the gate's output is not repeated" (not ("secret" `Text.isInfixOf` why))
                other -> assertFailure (show other)
    , testCase "a program that cannot run, or does not answer in time, is undetermined" $
        withSystemTempDirectory "gate" $ \d -> do
            slow <- writeScript (d </> "slow") "sleep 30\n"
            a <- askGate (BudgetGate (d </> "missing") [] 10) request0
            b <- askGate (BudgetGate slow [] 1) request0
            mapM_ (\x -> case x of GateUndetermined _ -> pure (); other -> assertFailure (show other)) [a, b]
    ]

-------------------------------------------------------------------------------

t0 :: UTCTime
t0 = UTCTime (fromGregorian 2026 12 20) 0

-- | A clock that only sleeping moves.
fakeClock :: IO (IO UTCTime, Int -> IO (), IORef Int)
fakeClock = do
    now <- newIORef t0
    sleeps <- newIORef 0
    pure (readIORef now, \s -> modifyIORef' sleeps (+ 1) >> modifyIORef' now (addUTCTime (fromIntegral s)), sleeps)

waitTests :: [TestTree]
waitTests =
    [ testCase "done on the third poll" $ do
        (now, sleep, _) <- fakeClock
        polls <- newIORef (0 :: Int)
        let readDone = do
                n <- atomicModifyIORef' polls (\k -> (k + 1, k + 1))
                pure (if n >= 3 then DoneWith 0 else NotDone)
        o <- waitForTraining (WaitEnv now sleep readDone (const (pure GateYes)) (pure InstanceUp) False t0 (addUTCTime 3600 t0) 60)
        assertEqual "" (ExitedWith 0) o
    , testCase "never done: timed out at the deadline, after deadline/poll sleeps" $ do
        (now, sleep, sleeps) <- fakeClock
        o <- waitForTraining (WaitEnv now sleep (pure NotDone) (const (pure GateYes)) (pure InstanceUp) False t0 (addUTCTime 600 t0) 60)
        assertEqual "" TimedOut o
        assertEqual "" 10 =<< readIORef sleeps
    , testCase "a gate that says no stops the run; an undetermined one does not" $ do
        (now, sleep, _) <- fakeClock
        o <- waitForTraining (WaitEnv now sleep (pure NotDone) (\e -> pure (if e >= 120 then GateNo else GateYes)) (pure InstanceUp) False t0 (addUTCTime 600 t0) 60)
        assertEqual "" BudgetStopped o
        (now', sleep', _) <- fakeClock
        o' <- waitForTraining (WaitEnv now' sleep' (pure NotDone) (const (pure (GateUndetermined "down"))) (pure InstanceUp) False t0 (addUTCTime 600 t0) 60)
        assertEqual "" TimedOut o'
    , testCase "an absent instance ends the wait; done is read once more first" $ do
        (now, sleep, _) <- fakeClock
        o <- waitForTraining (WaitEnv now sleep (pure NotDone) (const (pure GateYes)) (pure InstanceAbsent) False t0 (addUTCTime 600 t0) 60)
        assertEqual "" InstanceGone o
        reads' <- newIORef (0 :: Int)
        let readDone = do
                k <- atomicModifyIORef' reads' (\x -> (x + 1, x + 1))
                pure (if k >= 2 then DoneWith 0 else NotDone)
        (now', sleep', _) <- fakeClock
        o' <- waitForTraining (WaitEnv now' sleep' readDone (const (pure GateYes)) (pure InstanceAbsent) False t0 (addUTCTime 600 t0) 60)
        assertEqual "done written just before it went" (ExitedWith 0) o'
    , testCase "a stopped instance ends the wait only for spot; an unseen one is waited for" $ do
        (now, sleep, _) <- fakeClock
        o <- waitForTraining (WaitEnv now sleep (pure NotDone) (const (pure GateYes)) (pure (InstanceStopped "TERMINATED")) True t0 (addUTCTime 600 t0) 60)
        assertEqual "spot" InstanceGone o
        (now', sleep', _) <- fakeClock
        o' <- waitForTraining (WaitEnv now' sleep' (pure NotDone) (const (pure GateYes)) (pure (InstanceStopped "TERMINATED")) False t0 (addUTCTime 600 t0) 60)
        assertEqual "standard: GCP may restart it, the deadline decides" TimedOut o'
        (now'', sleep'', _) <- fakeClock
        o'' <- waitForTraining (WaitEnv now'' sleep'' (pure NotDone) (const (pure GateYes)) (pure (InstanceUnseen "exit 1")) True t0 (addUTCTime 600 t0) 60)
        assertEqual "" TimedOut o''
    ]

-------------------------------------------------------------------------------

terminationTests :: [TestTree]
terminationTests =
    [ testCase "the default termination renders exactly what a run limit rendered before" $ do
        let hour = Compute.MaxRunDuration 3600
            date = Compute.RunUntil t0
        assertEqual "" ["--max-run-duration", "3600s", "--instance-termination-action", "STOP"] (Compute.schedulingArgs hour Compute.defaultTermination)
        assertEqual "" (Compute.runLimitArgs date) (Compute.schedulingArgs date Compute.defaultTermination)
        assertEqual "" [] (Compute.schedulingArgs Compute.NoRunLimit Compute.defaultTermination)
        assertEqual "" [] (Compute.terminationProblems Compute.NoRunLimit Compute.defaultTermination)
    , testCase "DELETE and spot render their flags; DELETE alone needs a limit or spot" $ do
        let del = Compute.Termination Compute.StandardProvisioning Compute.DeleteOnTermination
            spot = Compute.Termination Compute.SpotProvisioning Compute.StopOnTermination
        assertEqual "" ["--max-run-duration", "60s", "--instance-termination-action", "DELETE"] (Compute.schedulingArgs (Compute.MaxRunDuration 60) del)
        assertEqual "" ["--provisioning-model", "SPOT", "--instance-termination-action", "STOP"] (Compute.schedulingArgs Compute.NoRunLimit spot)
        assertEqual "" 1 (length (Compute.terminationProblems Compute.NoRunLimit del))
        assertEqual "" [] (Compute.terminationProblems (Compute.MaxRunDuration 60) del)
        assertEqual "" [] (Compute.terminationProblems Compute.NoRunLimit spot{Compute.terminationAction = Compute.DeleteOnTermination})
    , testCase "a held DELETE limit is held only when DELETE is declared" $ do
        let live = "{\"lastStartTimestamp\": \"2026-12-20T00:00:00Z\", \"scheduling\": {\"maxRunDuration\": {\"seconds\": \"3600\"}, \"instanceTerminationAction\": \"DELETE\"}}"
            hour = Compute.MaxRunDuration 3600
        assertEqual "" (Compute.RunWithin (addUTCTime 3600 t0)) (Compute.judgeRunLimitWith Compute.DeleteOnTermination hour (addUTCTime 60 t0) ExitSuccess live)
        case Compute.judgeRunLimit hour (addUTCTime 60 t0) ExitSuccess live of
            Compute.RunLimitDiffers _ _ -> pure ()
            other -> assertFailure (show other)
    , testCase "the instance's notes say spot and DELETE only when declared" $ do
        let notesOf :: Compute.Instance -> [Text.Text]
            notesOf i = concatMap (\(e :: Extension) -> e.notes) (toList (Compute.gceInstance silent ignoreTrack i).node)
            plain = baseInstance{Compute.instanceTermination = Compute.defaultTermination}
        assertBool "" (not (any (\n -> "spot" `Text.isInfixOf` n || "DELETE" `Text.isInfixOf` n) (notesOf plain)))
        assertBool "" (any ("termination action: DELETE" `Text.isInfixOf`) (notesOf baseInstance))
        assertBool "" (any ("provisioning: spot" `Text.isInfixOf`) (notesOf baseInstance{Compute.instanceTermination = Compute.Termination Compute.SpotProvisioning Compute.DeleteOnTermination}))
    ]

-------------------------------------------------------------------------------

-- | Fakes recording what they were asked to do, in order.
data Fake = Fake
    { fkEvents :: IORef [String]
    , fkDone :: IORef DoneRead
    , fkCopyFails :: IORef Bool
    , fkLeft :: IORef Leftovers
    , fkGate :: IORef (GatePhase -> GateAnswer)
    , fkExists :: IORef Bool
    -- ^ the fake instance: made by its up, removed by the delete
    , fkSeen :: IORef InstanceSeen
    , fkObjects :: IORef [StoredObject]
    , fkDeleted :: IORef [Text.Text]
    , fkStuck :: IORef Bool
    -- ^ whether deleting objects silently leaves them there
    }

newFake :: IO Fake
newFake =
    Fake
        <$> newIORef []
        <*> newIORef (DoneWith 0)
        <*> newIORef False
        <*> newIORef (Leftovers Core.Absent Core.Absent (Right []) (Right []))
        <*> newIORef (const GateYes)
        <*> newIORef False
        <*> newIORef InstanceUp
        <*> newIORef []
        <*> newIORef []
        <*> newIORef False

events :: Fake -> IO [String]
events f = reverse <$> readIORef f.fkEvents

fakeEffects :: Fake -> IO Effects
fakeEffects f = do
    (now, sleep, _) <- fakeClock
    let ev e = modifyIORef' f.fkEvents (e :)
    pure
        Effects
            { effInstance = \inst ->
                op "fake-instance" nodeps $ \a ->
                    a
                        { ref = Compute.instanceRef inst
                        , up = ev "instance" >> writeIORef f.fkExists True
                        , check = pure (Failure "absent")
                        }
            , effStage = ev "stage"
            , effReadDone = readIORef f.fkDone
            , effCopyOut = do
                ev "copy-out"
                fails <- readIORef f.fkCopyFails
                if fails then throwIO (userError "copy failed") else pure ()
            , effDeleteInstance = ev "delete" >> writeIORef f.fkExists False
            , effLeftovers = do
                exists <- readIORef f.fkExists
                extra <- readIORef f.fkLeft
                objs <- readIORef f.fkObjects
                let withObjects = extra{leftObjects = Right [o.objName | o <- objs, o.objMarked]}
                pure (if exists then withObjects{leftInstance = Core.Present} else withObjects)
            , effInstanceSeen = readIORef f.fkSeen
            , effListObjects = Right <$> readIORef f.fkObjects
            , effDeleteObjects = \objs -> do
                ev "delete-objects"
                modifyIORef' f.fkDeleted (<> map (.objName) objs)
                stuck <- readIORef f.fkStuck
                if stuck then pure () else modifyIORef' f.fkObjects (filter (`notElem` objs))
            , effGate = \_ req -> do
                ev ("gate " <> show req.reqPhase)
                ($ req.reqPhase) <$> readIORef f.fkGate
            , effNow = now
            , effSleep = sleep
            }

runUp :: Op -> IO Bool
runUp = UpDown.upTree silent (pure . runIdentity)

withRun :: (FilePath -> TrainingSpec -> Fake -> IO ()) -> IO ()
withRun k = withSystemTempDirectory "training-run" $ \d -> do
    f <- newFake
    k d (spec0 d) f

graphTests :: [TestTree]
graphTests =
    [ testCase "a completed run: staged, booted, trained, copied, torn down, finished, in that order" $
        withRun $ \_ s f -> do
            eff <- fakeEffects f
            ok <- runUp (trainingRun eff s)
            assertBool "the pass succeeds" ok
            es <- events f
            assertBool (show es) (["stage", "instance", "copy-out", "delete"] `isSubsequenceOf` es)
            assertBool "the run is recorded finished" =<< doesFileExist (statePaths s).spFinished
    , testCase "a finished run is not run again" $
        withRun $ \_ s f -> do
            eff <- fakeEffects f
            _ <- runUp (trainingRun eff s)
            writeIORef f.fkEvents []
            ok <- runUp (trainingRun eff s)
            assertBool "the second pass succeeds" ok
            assertEqual "and does nothing" [] =<< events f
    , testCase "a timeout still copies out and tears down, then fails the pass" $
        withRun $ \_ s f -> do
            writeIORef f.fkDone NotDone
            eff <- fakeEffects f
            ok <- runUp (trainingRun eff s)
            assertBool "a timed-out run fails" (not ok)
            es <- events f
            assertBool (show es) (["instance", "copy-out", "delete"] `isSubsequenceOf` es)
            assertEqual "" (Just TimedOut) . parseOutcome . Text.pack =<< readFile (statePaths s).spOutcome
    , testCase "a gate saying stop while training: copied out, torn down, the pass fails" $
        withRun $ \_ s0 f -> do
            let s = s0{tsBudgetGate = Just (BudgetGate "/bin/true" [] 10)}
            writeIORef f.fkDone NotDone
            writeIORef f.fkGate (\p -> if p == GateContinue then GateNo else GateYes)
            eff <- fakeEffects f
            ok <- runUp (trainingRun eff s)
            assertBool "" (not ok)
            es <- events f
            assertBool (show es) (["gate GateAdmit", "instance", "gate GateContinue", "copy-out", "delete"] `isSubsequenceOf` es)
            assertEqual "" (Just BudgetStopped) . parseOutcome . Text.pack =<< readFile (statePaths s).spOutcome
    , testCase "a failed copy-out blocks teardown: nothing is deleted" $
        withRun $ \_ s f -> do
            writeIORef f.fkCopyFails True
            eff <- fakeEffects f
            ok <- runUp (trainingRun eff s)
            assertBool "" (not ok)
            es <- events f
            assertBool (show es) ("copy-out" `elem` es && "delete" `notElem` es)
            assertBool "not finished" . not =<< doesFileExist (statePaths s).spFinished
    , testCase "an estimate above the cap creates nothing" $
        withRun $ \_ s f -> do
            eff <- fakeEffects f
            ok <- runUp (trainingRun eff s{tsBudgetCapMinor = 10})
            assertBool "" (not ok)
            assertEqual "" [] =<< events f
    , testCase "a gate refusing admission creates nothing; an undetermined one too" $
        withRun $ \_ s0 f -> do
            let s = s0{tsBudgetGate = Just (BudgetGate "/bin/true" [] 10)}
            writeIORef f.fkGate (const GateNo)
            eff <- fakeEffects f
            ok <- runUp (trainingRun eff s)
            assertBool "" (not ok)
            assertEqual "" ["gate GateAdmit"] =<< events f
            writeIORef f.fkEvents []
            writeIORef f.fkGate (const (GateUndetermined "unreachable"))
            ok' <- runUp (trainingRun eff s)
            assertBool "" (not ok')
            assertEqual "" ["gate GateAdmit"] =<< events f
    , testCase "something left after the delete fails teardown and the run" $
        withRun $ \_ s f -> do
            writeIORef f.fkLeft (Leftovers Core.Absent Core.Present (Right []) (Right []))
            eff <- fakeEffects f
            ok <- runUp (trainingRun eff s)
            assertBool "" (not ok)
            assertBool "" . elem "delete" =<< events f
            assertBool "not finished" . not =<< doesFileExist (statePaths s).spFinished
    , testCase "a spot preemption: what was synced is copied out, everything torn down, the pass fails" $
        withRun $ \_ s0 f -> do
            let s = s0{tsSpot = True}
            writeIORef f.fkDone NotDone
            writeIORef f.fkSeen (InstanceStopped "STOPPING")
            eff <- fakeEffects f
            ok <- runUp (trainingRun eff s)
            assertBool "" (not ok)
            es <- events f
            assertBool (show es) (["instance", "copy-out", "delete"] `isSubsequenceOf` es)
            assertEqual "" (Just InstanceGone) . parseOutcome . Text.pack =<< readFile (statePaths s).spOutcome
            assertBool "finished (as a failure)" =<< doesFileExist (statePaths s).spFinished
    , testCase "an instance created once is never created again" $
        withRun $ \_ s f -> do
            let p = statePaths s
            createDirectoryIfMissing True (takeDirectory p.spCreated)
            writeFile p.spCreated "2026-12-20T00:00:00Z\n"
            writeIORef f.fkDone NotDone
            writeIORef f.fkSeen InstanceAbsent
            eff <- fakeEffects f
            ok <- runUp (trainingRun eff s)
            assertBool "" (not ok)
            es <- events f
            -- nothing is left, so teardown's check is satisfied without a delete
            assertBool (show es) ("instance" `notElem` es && "copy-out" `elem` es)
            assertEqual "" (Just InstanceGone) . parseOutcome . Text.pack =<< readFile p.spOutcome
    , testCase "the first creation is recorded" $
        withRun $ \_ s f -> do
            eff <- fakeEffects f
            _ <- runUp (trainingRun eff s)
            assertBool "" =<< doesFileExist (statePaths s).spCreated
    , testCase "teardown deletes the run's marked objects only, after the instance" $
        withRun $ \_ s f -> do
            writeIORef
                f.fkObjects
                [ StoredObject "salmon-training/r1/in/a.csv" "1" True
                , StoredObject "salmon-training/r1/out/model.bin" "2" True
                , StoredObject "salmon-training/r1/out/theirs" "3" False
                ]
            eff <- fakeEffects f
            ok <- runUp (trainingRun eff s)
            assertBool "the pass succeeds" ok
            es <- events f
            assertBool (show es) (["copy-out", "delete", "delete-objects"] `isSubsequenceOf` es)
            assertEqual "" ["salmon-training/r1/in/a.csv", "salmon-training/r1/out/model.bin"] =<< readIORef f.fkDeleted
            assertEqual "the unmarked object stays" [StoredObject "salmon-training/r1/out/theirs" "3" False] =<< readIORef f.fkObjects
    , testCase "a marked object left after the deletion fails teardown" $
        withRun $ \_ s f -> do
            writeIORef f.fkObjects [StoredObject "salmon-training/r1/out/model.bin" "2" True]
            writeIORef f.fkStuck True
            eff <- fakeEffects f
            ok <- runUp (trainingRun eff s)
            assertBool "" (not ok)
            assertBool "not finished" . not =<< doesFileExist (statePaths s).spFinished
    , testCase "a failed copy-out deletes no object" $
        withRun $ \_ s f -> do
            writeIORef f.fkObjects [StoredObject "salmon-training/r1/out/model.bin" "2" True]
            writeIORef f.fkCopyFails True
            eff <- fakeEffects f
            _ <- runUp (trainingRun eff s)
            assertEqual "" [] =<< readIORef f.fkDeleted
    , testCase "the gate hears finish once, after teardown; its answer changes nothing" $
        withRun $ \_ s0 f -> do
            let s = s0{tsBudgetGate = Just (BudgetGate "/bin/true" [] 10)}
            writeIORef f.fkGate (\p -> if p == GateFinish then GateNo else GateYes)
            eff <- fakeEffects f
            ok <- runUp (trainingRun eff s)
            assertBool "the pass succeeds" ok
            es <- events f
            assertBool (show es) (["gate GateAdmit", "delete", "gate GateFinish"] `isSubsequenceOf` es)
            writeIORef f.fkEvents []
            _ <- runUp (trainingRun eff s)
            assertEqual "not again" [] =<< events f
    ]
