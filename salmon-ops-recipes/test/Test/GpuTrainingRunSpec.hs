{-# LANGUAGE OverloadedStrings #-}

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
import Data.Functor.Identity (runIdentity)
import Data.IORef
import Data.List (isInfixOf, isSubsequenceOf)
import qualified Data.Map as Map
import qualified Data.Text as Text
import qualified Data.ByteString as ByteString
import Data.Time.Clock (UTCTime (..), addUTCTime)
import Data.Time.Calendar (fromGregorian)
import GHC.IO.Exception (ExitCode (..))
import System.Directory (doesFileExist, getPermissions, setOwnerExecutable, setPermissions)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Process.ListLike (CmdSpec (..), cmdspec)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)

import qualified Salmon.Actions.UpDown as UpDown
import Salmon.Actions.UpDown (CheckResult (..))
import Salmon.Builtin.Extension
import Salmon.Builtin.Nodes.Binary (prepare)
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
            , ["--max-run-duration", "5400s", "--instance-termination-action", "STOP"]
            , ["--labels", "salmon-training=r1"]
            , ["--accelerator", "type=nvidia-tesla-t4,count=1", "--maintenance-policy", "TERMINATE"]
            ]
        assertBool "the dataset's path is not in the instance's argv" (not (any ("export" `isInfixOf`) args))
    , testCase "the large size is a bundled A100 machine type" $ do
        let args = argsOf (Compute.InstancesCreate (trainingInstance (spec0 "/r"){tsSize = LargeGpu} "/s"))
        assertBool (show args) (["--machine-type", "a2-highgpu-1g"] `isSubsequenceOf` args)
        assertBool (show args) ("--accelerator" `notElem` args)
    , testCase "gcloud commands: staging, done, copy-out and the teardown reads, all --quiet" $ do
        let s = spec0 "/r"
        assertEqual "" ["storage", "rsync", "--recursive", "/r/export", "gs://staging-bucket/salmon-training/r1/in", "--project", "p", "--quiet"] (trainingArgs (StageDataset s))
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
    , testCase "an image outside Artifact Registry gets no docker credential helper" $
        assertBool "" (not ("configure-docker" `Text.isInfixOf` startupScript (spec0 "/r"){tsImage = "docker.io/library/trainer:1"}))
    , testCase "outcomes round-trip; done is an exit code, anything else is not done" $ do
        mapM_ (\o -> assertEqual "" (Just o) (parseOutcome (renderOutcome o))) [ExitedWith 0, ExitedWith 3, TimedOut, BudgetStopped]
        assertEqual "" (DoneWith 0) (interpretDone ExitSuccess "0\n")
        assertEqual "" NotDone (interpretDone ExitSuccess "garbage")
        assertEqual "" NotDone (interpretDone (ExitFailure 1) "")
    , testCase "leftovers: nothing is Success; any present is a Failure; an unreadable one is Unknown" $ do
        let s = spec0 "/r"
            none = Leftovers Core.Absent Core.Absent (Right [])
        assertEqual "" Success (judgeLeftovers s none)
        assertBool "" (isFailure (judgeLeftovers s none{leftDisk = Core.Present}))
        assertBool "" (isFailure (judgeLeftovers s none{leftLabelled = Right ["salmon-train-other"]}))
        assertEqual "" Unknown (judgeLeftovers s none{leftInstance = Core.Undetermined "exit 1"})
    ]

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
    [ testCase "exit 0 is yes, 1 is no, others undetermined; the request arrives on stdin" $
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
        o <- waitForTraining (WaitEnv now sleep readDone (const (pure GateYes)) t0 (addUTCTime 3600 t0) 60)
        assertEqual "" (ExitedWith 0) o
    , testCase "never done: timed out at the deadline, after deadline/poll sleeps" $ do
        (now, sleep, sleeps) <- fakeClock
        o <- waitForTraining (WaitEnv now sleep (pure NotDone) (const (pure GateYes)) t0 (addUTCTime 600 t0) 60)
        assertEqual "" TimedOut o
        assertEqual "" 10 =<< readIORef sleeps
    , testCase "a gate that says no stops the run; an undetermined one does not" $ do
        (now, sleep, _) <- fakeClock
        o <- waitForTraining (WaitEnv now sleep (pure NotDone) (\e -> pure (if e >= 120 then GateNo else GateYes)) t0 (addUTCTime 600 t0) 60)
        assertEqual "" BudgetStopped o
        (now', sleep', _) <- fakeClock
        o' <- waitForTraining (WaitEnv now' sleep' (pure NotDone) (const (pure (GateUndetermined "down"))) t0 (addUTCTime 600 t0) 60)
        assertEqual "" TimedOut o'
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
    }

newFake :: IO Fake
newFake =
    Fake
        <$> newIORef []
        <*> newIORef (DoneWith 0)
        <*> newIORef False
        <*> newIORef (Leftovers Core.Absent Core.Absent (Right []))
        <*> newIORef (const GateYes)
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
                pure (if exists then extra{leftInstance = Core.Present} else extra)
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
            writeIORef f.fkLeft (Leftovers Core.Absent Core.Present (Right []))
            eff <- fakeEffects f
            ok <- runUp (trainingRun eff s)
            assertBool "" (not ok)
            assertBool "" . elem "delete" =<< events f
            assertBool "not finished" . not =<< doesFileExist (statePaths s).spFinished
    ]
