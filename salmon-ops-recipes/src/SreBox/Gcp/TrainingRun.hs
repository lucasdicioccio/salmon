{-# LANGUAGE OverloadedStrings #-}

{- | A disposable GPU training run on Compute Engine: admit it against a
budget, stage the dataset export, boot one GPU instance that trains in a
container, wait for it, copy the artefact out, delete the instance and prove
it is gone.

__Layer 0 only.__ Nothing here has run against GCP: no instance was created,
no object was written, no GPU was billed. The argv, the start-up script, the
refusals and the order of the nodes are pinned by
@Test.GpuTrainingRunSpec@, which also runs the whole graph through
'Salmon.Actions.UpDown.upTree' against fake 'Effects'.

= The graph

@
admission ─┐
stage ─────┼─▶ instance ─▶ train ─▶ copy-out ─▶ teardown ─▶ finish
script ────┘                         (output dir)
@

* __admission__ refuses before anything is created: a declaration problem
  ('trainingProblems'), an estimate above the run's own cap
  ('tsBudgetCapMinor'), or a 'BudgetGate' that does not say yes.
* __stage__ is @gcloud storage rsync --recursive@ of the local export into
  the run's prefix (@gs:\/\/BUCKET\/salmon-training\/RUN\/in@).
* __instance__ is 'Compute.gceInstance' with the GPUs of the declared
  'GpuSize', the owner label @salmon-training=RUN@, a GCP-side run limit
  ('Compute.MaxRunDuration' of 'tsMaxDurationSeconds' plus 'runLimitSlack')
  and the rendered 'startupScript' as @startup-script@.
* __train__ waits for the instance to write @done@ (the container's exit
  code) next to the outputs, polling every 'tsPollSeconds', until the
  deadline; between polls it asks the 'BudgetGate' whether to continue. It
  /records/ an 'Outcome' and succeeds whether the training completed, timed
  out or was stopped for budget, so that copy-out and teardown still run.
* __copy-out__ is @gcloud storage rsync --recursive@ of the run's @out@
  prefix into @OUTPUT\/RUN@. The instance syncs @\/out@ there every five
  minutes and once more at the end, so a timed-out run copies its last
  checkpoint.
* __teardown__ deletes the instance only if it carries the owner label
  ('Compute.ownedDown'), then proves that no instance of the name, no disk of
  the name (the boot disk is deleted with the instance) and no instance
  carrying the label is left. It refuses to run before copy-out has
  recorded its success, so __a failed copy-out blocks teardown__ twice:
  by the edge, and by that refusal.
* __finish__ writes the run's final record and fails unless the training
  completed with exit code 0: a timed-out or budget-stopped run is torn
  down and then reported as a failure.

A finished run is not run again: every node's check answers 'Success' once
@STATE\/RUN\/finished@ exists (the instance's and the waits' as soon as an
outcome is recorded). A new run is a new 'tsRunId'. @run down@ deletes the
instance (still only if it carries the label) and keeps everything else: it
is the operator's escape hatch when copy-out keeps failing.

= What is left behind

The staged dataset and the outputs stay in the operator's bucket under the
run's prefix (nothing here can prove which objects it wrote; a lifecycle rule
on the bucket is the way to expire them), and the local state directory
stays. Nothing else the run made outlives teardown.

= Budget: what is assumed

The estimate is 'tsHourlyRateMinor' (declared by the operator, in minor
currency units per hour, for the machine type and its GPUs: there is no
price lookup here) times the run limit, rounded up. It covers the instance's
own billed time only; disk, egress and storage are not counted.

The 'BudgetGate' is __a proposal awaiting the owner__: the owner asked for
budget control through Buckette, and what Buckette exposes for this has not
been confirmed, so no Buckette API is called. The gate is any program the
operator declares; its contract is 'GateRequest' and 'GateAnswer'. A wrapper
around Buckette (or anything else) can implement it without salmon knowing.

= Secrets and data

No secret is read by this module: gcloud's own credentials are the
operator's, and a gate reads its own. The dataset is never in argv, notes,
help or report text: argv names the local export's /path/ and the bucket,
nothing more. The gate's standard output and error are discarded unread, so
whatever it prints cannot reach a report. The container's arguments
('tsArgs') are public: they are in the instance's metadata.
-}
module SreBox.Gcp.TrainingRun (
    -- * declaration
    TrainingSpec (..),
    GpuSize (..),
    sizeShape,
    trainingProblems,
    instanceNameOf,
    ownerLabelOf,
    runPrefix,
    runLimitOf,
    runLimitSlack,
    estimateMinor,
    admissionDecision,
    trainingInstance,
    startupScript,
    stagingFailedCode,

    -- * the budget gate (a proposal)
    BudgetGate (..),
    GatePhase (..),
    GateRequest (..),
    GateAnswer (..),
    gateRequestJson,
    askGate,

    -- * waiting for the run
    DoneRead (..),
    interpretDone,
    Outcome (..),
    renderOutcome,
    parseOutcome,
    WaitEnv (..),
    waitForTraining,

    -- * teardown verification
    Leftovers (..),
    judgeLeftovers,

    -- * the graph
    Effects (..),
    gcloudEffects,
    trainingRun,
    StatePaths (..),
    statePaths,

    -- * commands
    TrainingCommand (..),
    trainingCommand,
    Report (..),
) where

import Control.Concurrent (threadDelay)
import Control.Exception (IOException, SomeException, displayException, throwIO, try)
import Control.Monad (forM_, unless, when)
import qualified Data.Aeson as Aeson
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Lazy as LByteString
import Data.Char (isAsciiLower, isAsciiUpper, isDigit)
import qualified Data.Map as Map
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Text.IO as Text
import Data.Time.Clock (UTCTime, addUTCTime, diffUTCTime, getCurrentTime)
import Data.Time.Format.ISO8601 (iso8601ParseM, iso8601Show)
import GHC.IO.Exception (ExitCode (..))
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.FilePath (isAbsolute, takeDirectory, (</>))
import System.IO.Error (userError)
import System.IO (IOMode (WriteMode), hClose, withFile)
import System.Posix.Signals (signalProcessGroup, sigKILL)
import System.Process (CreateProcess (..), StdStream (..), getPid, proc, waitForProcess, withCreateProcess)
import System.Process.ByteString (readCreateProcessWithExitCode)
import System.Timeout (timeout)
import Text.Read (readMaybe)

import Salmon.Actions.UpDown (CheckResult (..))
import Salmon.Builtin.Extension
import Salmon.Builtin.Nodes.Binary (Binary, Command (..), untrackedExec)
import qualified Salmon.Builtin.Nodes.Binary as Binary
import qualified Salmon.Builtin.Nodes.Filesystem as Filesystem
import qualified Salmon.Builtin.Nodes.Gcp.Compute as Compute
import Salmon.Builtin.Nodes.Gcp.Core (OwnerLabel (..), Project (..), Zone (..), gcloudProc, withProject, withZone)
import qualified Salmon.Builtin.Nodes.Gcp.Core as Core
import Salmon.Op.OpGraph (inject)
import Salmon.Op.Ref (mkRef)
import Salmon.Op.Track
import Salmon.Reporter

-------------------------------------------------------------------------------
-- declaration

{- | The two sizes the planning side asks for. The shapes are starting
points, not checked against any zone's availability or the project's quota:
'tsShape' overrides them.
-}
data GpuSize
    = -- | one entry-level GPU: @n1-standard-8@ with one @nvidia-tesla-t4@
      SmallGpu
    | -- | one high-memory GPU: @a2-highgpu-1g@ (one A100 40GB, bundled)
      LargeGpu
    deriving (Eq, Show)

-- | The machine type and GPUs of a size.
sizeShape :: GpuSize -> (Text, Compute.GpuAttachment)
sizeShape size = case size of
    SmallGpu -> ("n1-standard-8", Compute.AttachedGpu "nvidia-tesla-t4" 1)
    LargeGpu -> ("a2-highgpu-1g", Compute.BundledGpu)

data TrainingSpec = TrainingSpec
    { tsRunId :: Text
    -- ^ lowercase letters, digits and hyphens, at most 40, starting with a
    -- letter: the instance is @salmon-train-RUN@ and the owner label's value
    -- is @RUN@
    , tsProject :: Project
    , tsZone :: Zone
    , tsSize :: GpuSize
    , tsShape :: Maybe (Text, Compute.GpuAttachment)
    -- ^ a machine type and its GPUs instead of the size's
    , tsVmImageFamily :: Text
    -- ^ the boot image's family: one with an NVIDIA driver, docker with GPU
    -- support and gcloud (the Deep Learning VM images are meant to be that;
    -- not verified here). No default on purpose.
    , tsVmImageProject :: Text
    , tsVmMetadata :: Map.Map Text Text
    -- ^ extra instance metadata, e.g. the image's own driver switch
    -- (@install-nvidia-driver=True@ on Deep Learning VM images). Public.
    , tsDiskGb :: Int
    , tsNetwork :: Text
    , tsSubnet :: Text
    , tsServiceAccount :: Maybe Text
    -- ^ the account the instance runs as; it must read and write the bucket
    , tsScopes :: [Text]
    -- ^ must grant storage writes (@storage-rw@, @storage-full@ or
    -- @cloud-platform@): the instance reads the dataset and writes outputs
    , tsImage :: Text
    -- ^ the training container, already in a registry. It reads @\/data@
    -- (read-only) and writes @\/out@; its exit code is the run's.
    , tsArgs :: [Text]
    -- ^ the container's arguments: public (instance metadata), never data
    , tsBucket :: Text
    -- ^ an existing bucket of the operator's, for staging and outputs
    , tsDatasetDir :: FilePath
    -- ^ the local export, absolute
    , tsOutputDir :: FilePath
    -- ^ where the artefact lands, under @RUN@; absolute
    , tsStateDir :: FilePath
    -- ^ the run's local records, under @RUN@; absolute
    , tsMaxDurationSeconds :: Integer
    -- ^ how long training may take, counted from the train node's start
    , tsPollSeconds :: Int
    , tsHourlyRateMinor :: Integer
    -- ^ the operator's price for the shape, minor units per hour
    , tsCurrency :: Text
    , tsBudgetCapMinor :: Integer
    -- ^ the most this run may be estimated to cost
    , tsBudgetGate :: Maybe BudgetGate
    }
    deriving (Eq, Show)

-- | @salmon-train-RUN@.
instanceNameOf :: TrainingSpec -> Text
instanceNameOf spec = "salmon-train-" <> spec.tsRunId

-- | @salmon-training=RUN@: what teardown reads before deleting anything.
ownerLabelOf :: TrainingSpec -> OwnerLabel
ownerLabelOf spec = OwnerLabel "salmon-training" spec.tsRunId

-- | @gs://BUCKET/salmon-training/RUN@.
runPrefix :: TrainingSpec -> Text
runPrefix spec = "gs://" <> spec.tsBucket <> "/salmon-training/" <> spec.tsRunId

{- | Added to the training's maximum for the GCP-side run limit: boot,
driver set-up, staging, the final upload, copy-out and teardown. If salmon
is not there to tear down, GCP stops the instance at that limit.
-}
runLimitSlack :: Integer
runLimitSlack = 1800

-- | The instance's GCP-side run limit.
runLimitOf :: TrainingSpec -> Compute.RunLimit
runLimitOf spec = Compute.MaxRunDuration (spec.tsMaxDurationSeconds + runLimitSlack)

{- | The estimate admission compares with the cap and gives the gate: the
hourly rate times the run limit, rounded up to a minor unit.
-}
estimateMinor :: TrainingSpec -> Integer
estimateMinor spec = costOf spec (spec.tsMaxDurationSeconds + runLimitSlack)

costOf :: TrainingSpec -> Integer -> Integer
costOf spec seconds = ceiling (fromIntegral (spec.tsHourlyRateMinor * seconds) / (3600 :: Rational))

shape :: TrainingSpec -> (Text, Compute.GpuAttachment)
shape spec = maybe (sizeShape spec.tsSize) id spec.tsShape

-- | Everything wrong with a declaration; admission refuses on any.
trainingProblems :: TrainingSpec -> [Text]
trainingProblems spec =
    [ "a run id is 1 to 40 lowercase letters, digits and hyphens, starting with a letter and not ending with a hyphen: " <> Text.pack (show spec.tsRunId)
    | not (validRunId spec.tsRunId)
    ]
        <> ["a bucket name is 3 to 63 lowercase letters, digits, dots, hyphens and underscores: " <> Text.pack (show spec.tsBucket) | not (validBucket spec.tsBucket)]
        <> ["an image reference has no spaces, quotes or shell characters: " <> Text.pack (show spec.tsImage) | not (validImage spec.tsImage)]
        <> ["the VM image family and project are required" | Text.null spec.tsVmImageFamily || Text.null spec.tsVmImageProject]
        <> [what <> " must be an absolute path" | (what, path) <- [("the dataset directory", spec.tsDatasetDir), ("the output directory", spec.tsOutputDir), ("the state directory", spec.tsStateDir)], not (isAbsolute path)]
        <> ["a maximum training time of " <> Text.pack (show spec.tsMaxDurationSeconds) <> "s (at least 60s)" | spec.tsMaxDurationSeconds < 60]
        <> Compute.runLimitProblems (runLimitOf spec)
        <> ["a poll interval of " <> Text.pack (show spec.tsPollSeconds) <> "s (at least 5s)" | spec.tsPollSeconds < 5]
        <> ["an hourly rate of " <> Text.pack (show spec.tsHourlyRateMinor) <> " (more than 0)" | spec.tsHourlyRateMinor <= 0]
        <> ["a budget cap of " <> Text.pack (show spec.tsBudgetCapMinor) <> " (0 or more)" | spec.tsBudgetCapMinor < 0]
        <> ["a disk of " <> Text.pack (show spec.tsDiskGb) <> "GB (at least 10)" | spec.tsDiskGb < 10]
        <> [ "the scopes must let the instance write the bucket (storage-rw, storage-full or cloud-platform)"
           | not (any (`elem` spec.tsScopes) storageScopes)
           ]
        <> Compute.gpuProblems (snd (shape spec))
        <> ["a gate's program must be an absolute path" | Just g <- [spec.tsBudgetGate], not (isAbsolute g.gateProgram)]
        <> ["a gate's timeout of " <> Text.pack (show g.gateTimeoutSeconds) <> "s (1 to 300)" | Just g <- [spec.tsBudgetGate], g.gateTimeoutSeconds < 1 || g.gateTimeoutSeconds > 300]
  where
    storageScopes =
        [ "storage-rw"
        , "storage-full"
        , "cloud-platform"
        , "https://www.googleapis.com/auth/devstorage.read_write"
        , "https://www.googleapis.com/auth/devstorage.full_control"
        , "https://www.googleapis.com/auth/cloud-platform"
        ]

validRunId :: Text -> Bool
validRunId t =
    case Text.uncons t of
        Just (c, _) ->
            isAsciiLower c
                && Text.length t <= 40
                && Text.all (\x -> isAsciiLower x || isDigit x || x == '-') t
                && Text.last t /= '-'
        Nothing -> False

validBucket :: Text -> Bool
validBucket t =
    Text.length t >= 3
        && Text.length t <= 63
        && Text.all (\x -> isAsciiLower x || isDigit x || x `elem` ("._-" :: String)) t

validImage :: Text -> Bool
validImage t =
    not (Text.null t) && Text.all (\x -> isAsciiLower x || isAsciiUpper x || isDigit x || x `elem` ("._/:@-" :: String)) t

{- | Whether admission may go on to the gate: no declaration problem and an
estimate within the cap.
-}
admissionDecision :: TrainingSpec -> Either Text ()
admissionDecision spec =
    case trainingProblems spec of
        problems@(_ : _) -> Left (Text.intercalate "; " problems)
        []
            | estimateMinor spec > spec.tsBudgetCapMinor ->
                Left
                    ( "estimated at "
                        <> renderMinor spec (estimateMinor spec)
                        <> " ("
                        <> Text.pack (show (spec.tsMaxDurationSeconds + runLimitSlack))
                        <> "s at "
                        <> renderMinor spec spec.tsHourlyRateMinor
                        <> " an hour), above the run's cap of "
                        <> renderMinor spec spec.tsBudgetCapMinor
                        <> "; nothing was created"
                    )
            | otherwise -> Right ()

renderMinor :: TrainingSpec -> Integer -> Text
renderMinor spec n = Text.pack (show n) <> " " <> spec.tsCurrency <> " minor units"

-- | The instance the run declares; @script@ is the start-up script's path.
trainingInstance :: TrainingSpec -> FilePath -> Compute.Instance
trainingInstance spec script =
    Compute.Instance
        { Compute.instanceName = instanceNameOf spec
        , Compute.instancePower = Compute.PoweredOn
        , Compute.instanceProject = spec.tsProject
        , Compute.instanceZone = spec.tsZone
        , Compute.instanceMachineType = Compute.Custom (fst (shape spec))
        , Compute.instanceBootDisk = Compute.BootDisk spec.tsDiskGb Nothing (Just spec.tsVmImageFamily) (Just spec.tsVmImageProject)
        , Compute.instanceNetwork = spec.tsNetwork
        , Compute.instanceSubnet = spec.tsSubnet
        , Compute.instanceServiceAccount = spec.tsServiceAccount
        , Compute.instanceMetadata = spec.tsVmMetadata
        , Compute.instanceMetadataFiles = Map.singleton "startup-script" script
        , -- to pull the container from its registry; no firewall rule is declared
          Compute.instanceExternalAddress = Compute.EphemeralExternal
        , Compute.instanceInternalAddress = Compute.EphemeralInternal
        , Compute.instanceTags = []
        , Compute.instanceScopes = Compute.DeclaredScopes spec.tsScopes
        , Compute.instanceScopeChange = Compute.RefuseScopeChange
        , Compute.instanceMachineTypeChange = Compute.RefuseMachineTypeChange
        , Compute.instanceRunLimit = runLimitOf spec
        , Compute.instanceOwner = Just (ownerLabelOf spec)
        , Compute.instanceGpu = snd (shape spec)
        }

-- | The exit code the start-up script records when staging the dataset onto the instance failed.
stagingFailedCode :: Int
stagingFailedCode = 199

{- | The instance's start-up script. It holds the run's prefix, the image and
its arguments, and nothing else of the operator's: no secret, no data.

It does nothing once @done@ is there (a reboot does not train again). It
uploads @out\/STARTED@ first, so that copy-out always has a source once the
instance ran; syncs @\/out@ every five minutes while the container runs;
and at the end syncs once more and writes @done@ (the exit code), last.
A registry host ending in @-docker.pkg.dev@ gets @gcloud auth
configure-docker@ first, so the instance's account pulls the image.
-}
startupScript :: TrainingSpec -> Text
startupScript spec =
    Text.unlines $
        [ "#!/bin/bash"
        , "# salmon training run " <> spec.tsRunId <> ", rendered by SreBox.Gcp.TrainingRun"
        , "set -u"
        , "export CLOUDSDK_CORE_DISABLE_PROMPTS=1"
        , "P=" <> shellQuote (runPrefix spec)
        , "W=/var/lib/salmon-training"
        , "if gcloud storage cat \"$P/done\" >/dev/null 2>&1; then exit 0; fi"
        , "mkdir -p \"$W/in\" \"$W/out\""
        , "date -u +%Y-%m-%dT%H:%M:%SZ > \"$W/out/STARTED\""
        , "gcloud storage cp \"$W/out/STARTED\" \"$P/out/STARTED\""
        , "finish() {"
        , "  echo \"$1\" > \"$W/done\""
        , "  gcloud storage rsync --recursive \"$W/out\" \"$P/out\""
        , "  gcloud storage cp \"$W/done\" \"$P/done\""
        , "}"
        , "if ! gcloud storage rsync --recursive \"$P/in\" \"$W/in\"; then finish " <> Text.pack (show stagingFailedCode) <> "; exit 1; fi"
        ]
            <> [ "gcloud auth configure-docker " <> shellQuote host
               | let host = Text.takeWhile (/= '/') spec.tsImage
               , "-docker.pkg.dev" `Text.isSuffixOf` host
               ]
            <> [ "( while sleep 300; do gcloud storage rsync --recursive \"$W/out\" \"$P/out\"; done ) &"
               , "SYNC=$!"
               , Text.unwords (["docker", "run", "--rm", "--gpus", "all", "-v", "\"$W/in:/data:ro\"", "-v", "\"$W/out:/out\"", shellQuote spec.tsImage] <> map shellQuote spec.tsArgs)
               , "CODE=$?"
               , "kill \"$SYNC\" 2>/dev/null"
               , "finish \"$CODE\""
               ]

shellQuote :: Text -> Text
shellQuote t = "'" <> Text.replace "'" "'\\''" t <> "'"

-------------------------------------------------------------------------------
-- the budget gate

{- | __A proposal awaiting the owner__: how a run asks an outside budget
authority (Buckette, as the owner asked, or anything else) whether it may
start and whether it may go on. No Buckette API is assumed; a small wrapper
the operator writes implements this contract.

* salmon runs @gateProgram gateArgs...@ with no inherited standard input,
  descriptors or credentials of salmon's, and writes one 'GateRequest' as a
  JSON object ('gateRequestJson') to its standard input.
* Exit code 0 is yes (start; continue), 1 is no (refuse; stop). Any other
  exit code, a program that cannot be started, or one still running after
  'gateTimeoutSeconds' (it is then killed) is 'GateUndetermined'.
* Its standard output and error are read and discarded: nothing it prints
  reaches a report, so it may print what it likes.
* It reads its own credentials from wherever it keeps them; salmon passes
  none and names none.

At admission an undetermined answer refuses (fail closed). While training it
lets the run continue, bounded by the deadline and the GCP-side run limit:
an outage of the budget service does not throw away a run that is within
its own cap.
-}
data BudgetGate = BudgetGate
    { gateProgram :: FilePath
    , gateArgs :: [Text]
    , gateTimeoutSeconds :: Int
    }
    deriving (Eq, Show)

data GatePhase
    = -- | before anything is created
      GateAdmit
    | -- | between two polls of a running training
      GateContinue
    deriving (Eq, Show)

{- | What the gate is told. Amounts are integers in minor units of
'reqCurrency'. @estimate_minor@ is the whole run's estimate; @spent_minor@ is
the rate times the time since training started (0 at admission).
-}
data GateRequest = GateRequest
    { reqPhase :: GatePhase
    , reqRun :: Text
    , reqEstimateMinor :: Integer
    , reqSpentMinor :: Integer
    , reqCurrency :: Text
    , reqElapsedSeconds :: Integer
    , reqMaxSeconds :: Integer
    }
    deriving (Eq, Show)

data GateAnswer
    = GateYes
    | GateNo
    | GateUndetermined Text
    deriving (Eq, Show)

-- | The object written to the gate's standard input; @contract@ names this version of it.
gateRequestJson :: GateRequest -> Aeson.Value
gateRequestJson req =
    Aeson.object
        [ "contract" Aeson..= ("salmon-budget-gate/0" :: Text)
        , "phase" Aeson..= (case req.reqPhase of GateAdmit -> "admit" :: Text; GateContinue -> "continue")
        , "run" Aeson..= req.reqRun
        , "estimate_minor" Aeson..= req.reqEstimateMinor
        , "spent_minor" Aeson..= req.reqSpentMinor
        , "currency" Aeson..= req.reqCurrency
        , "elapsed_seconds" Aeson..= req.reqElapsedSeconds
        , "max_duration_seconds" Aeson..= req.reqMaxSeconds
        ]

{- | Runs the gate once (see 'BudgetGate'). The gate runs in a process group
of its own, its output goes to @/dev/null@, and at the timeout the whole group
is killed (a shell's children would otherwise outlive it).
-}
askGate :: BudgetGate -> GateRequest -> IO GateAnswer
askGate gate req = do
    let input = LByteString.toStrict (Aeson.encode (gateRequestJson req))
    result <- try $ withFile "/dev/null" WriteMode $ \devNull ->
        withCreateProcess
            (proc gate.gateProgram (map Text.unpack gate.gateArgs))
                { std_in = CreatePipe
                , std_out = UseHandle devNull
                , std_err = UseHandle devNull
                , create_group = True
                }
            $ \stdin' _ _ ph -> do
                -- a gate that does not read its input may close it early
                forM_ stdin' $ \h -> do
                    _ <- try @IOException (ByteString.hPut h input)
                    _ <- try @IOException (hClose h)
                    pure ()
                answered <- timeout (gate.gateTimeoutSeconds * 1000000) (waitForProcess ph)
                case answered of
                    Just code -> pure (Just code)
                    Nothing -> do
                        mpid <- getPid ph
                        forM_ mpid $ \pid -> try @IOException (signalProcessGroup sigKILL pid)
                        _ <- waitForProcess ph
                        pure Nothing
    pure $ case result of
        Left (e :: SomeException) -> GateUndetermined ("could not run the gate: " <> Text.pack (displayException e))
        Right Nothing -> GateUndetermined ("the gate did not answer within " <> Text.pack (show gate.gateTimeoutSeconds) <> "s")
        Right (Just ExitSuccess) -> GateYes
        Right (Just (ExitFailure 1)) -> GateNo
        Right (Just (ExitFailure n)) -> GateUndetermined ("the gate exited " <> Text.pack (show n))

-------------------------------------------------------------------------------
-- waiting for the run

-- | What reading @done@ said.
data DoneRead
    = -- | the container's exit code
      DoneWith Int
    | -- | not there yet, or not readable: both mean keep waiting
      NotDone
    deriving (Eq, Show)

-- | @gcloud storage cat PREFIX/done@: an exit code on success, anything else is not done.
interpretDone :: ExitCode -> Text -> DoneRead
interpretDone ExitSuccess out = maybe NotDone DoneWith (readMaybe (Text.unpack (Text.strip out)))
interpretDone (ExitFailure _) _ = NotDone

-- | How the training ended, as the train node records it.
data Outcome
    = ExitedWith Int
    | TimedOut
    | BudgetStopped
    deriving (Eq, Show)

renderOutcome :: Outcome -> Text
renderOutcome o = case o of
    ExitedWith n -> "completed " <> Text.pack (show n)
    TimedOut -> "timed-out"
    BudgetStopped -> "budget-stopped"

parseOutcome :: Text -> Maybe Outcome
parseOutcome t = case Text.words t of
    ["completed", n] -> ExitedWith <$> readMaybe (Text.unpack n)
    ["timed-out"] -> Just TimedOut
    ["budget-stopped"] -> Just BudgetStopped
    _ -> Nothing

outcomeVerdict :: TrainingSpec -> Outcome -> Either Text ()
outcomeVerdict spec o = case o of
    ExitedWith 0 -> Right ()
    ExitedWith n
        | n == stagingFailedCode -> Left "the instance could not stage the dataset; torn down"
        | otherwise -> Left ("training exited " <> Text.pack (show n) <> "; outputs copied, torn down")
    TimedOut -> Left ("training did not finish within " <> Text.pack (show spec.tsMaxDurationSeconds) <> "s; outputs so far copied, torn down")
    BudgetStopped -> Left "the budget gate said stop; outputs so far copied, torn down"

-- | What 'waitForTraining' needs, so that a test can give it a fake clock.
data WaitEnv = WaitEnv
    { weNow :: IO UTCTime
    , weSleep :: Int -> IO ()
    -- ^ seconds
    , weReadDone :: IO DoneRead
    , weContinue :: Integer -> IO GateAnswer
    -- ^ asked with the seconds since 'weStarted'
    , weStarted :: UTCTime
    , weDeadline :: UTCTime
    , wePollSeconds :: Int
    }

{- | Polls until @done@, the deadline, or a gate that says stop, in that
order of precedence at each poll: a @done@ found after the deadline still
counts as completed.
-}
waitForTraining :: WaitEnv -> IO Outcome
waitForTraining env = loop
  where
    loop = do
        d <- env.weReadDone
        case d of
            DoneWith n -> pure (ExitedWith n)
            NotDone -> do
                t <- env.weNow
                if t >= env.weDeadline
                    then pure TimedOut
                    else do
                        answer <- env.weContinue (floor (diffUTCTime t env.weStarted))
                        case answer of
                            GateNo -> pure BudgetStopped
                            _ -> env.weSleep env.wePollSeconds >> loop

-------------------------------------------------------------------------------
-- teardown verification

-- | What is left after the delete.
data Leftovers = Leftovers
    { leftInstance :: Core.Presence
    , leftDisk :: Core.Presence
    , leftLabelled :: Either Text [Text]
    -- ^ names of instances carrying the owner label, or why they could not be listed
    }
    deriving (Eq, Show)

-- | 'Success' when nothing is left, 'Failure' naming what is, 'Unknown' when a read could not tell.
judgeLeftovers :: TrainingSpec -> Leftovers -> CheckResult
judgeLeftovers spec l =
    case (present, undetermined) of
        (p@(_ : _), _) -> Failure ("left after teardown: " <> Text.intercalate ", " p)
        ([], []) -> Success
        ([], _) -> Unknown
  where
    name = instanceNameOf spec
    present =
        ["instance " <> name | l.leftInstance == Core.Present]
            <> ["disk " <> name | l.leftDisk == Core.Present]
            <> ["instance " <> n <> " (labelled " <> Core.renderOwnerLabel (ownerLabelOf spec) <> ")" | Right ns <- [l.leftLabelled], n <- ns, n /= name || l.leftInstance /= Core.Present]
    undetermined =
        [() | Core.Undetermined _ <- [l.leftInstance]]
            <> [() | Core.Undetermined _ <- [l.leftDisk]]
            <> [() | Left _ <- [l.leftLabelled]]

-------------------------------------------------------------------------------
-- the graph

{- | Everything the graph does to the world, so that a test can run the whole
graph against fakes. 'gcloudEffects' is the real one.
-}
data Effects = Effects
    { effInstance :: Compute.Instance -> Op
    , effStage :: IO ()
    , effReadDone :: IO DoneRead
    , effCopyOut :: IO ()
    , effDeleteInstance :: IO ()
    -- ^ guarded by the owner label
    , effLeftovers :: IO Leftovers
    , effGate :: BudgetGate -> GateRequest -> IO GateAnswer
    , effNow :: IO UTCTime
    , effSleep :: Int -> IO ()
    }

-- | The run's local records, under @STATE/RUN@.
data StatePaths = StatePaths
    { spScript :: FilePath
    , spStarted :: FilePath
    , spOutcome :: FilePath
    , spCopied :: FilePath
    , spFinished :: FilePath
    , spArtefact :: FilePath
    -- ^ @OUTPUT/RUN@
    }
    deriving (Eq, Show)

statePaths :: TrainingSpec -> StatePaths
statePaths spec =
    StatePaths
        { spScript = base </> "startup-script.sh"
        , spStarted = base </> "started-at"
        , spOutcome = base </> "outcome"
        , spCopied = base </> "copied"
        , spFinished = base </> "finished"
        , spArtefact = spec.tsOutputDir </> Text.unpack spec.tsRunId
        }
  where
    base = spec.tsStateDir </> Text.unpack spec.tsRunId

data Report
    = ComputeReport !Compute.Report
    | RunTrainingCommand !TrainingCommand !Binary.Report
    deriving (Show)

-- | The effects through gcloud, the operator's credentials, and 'askGate'.
gcloudEffects :: Reporter Report -> Track' (Binary "gcloud") -> TrainingSpec -> Effects
gcloudEffects r gcloudTrack spec =
    Effects
        { effInstance = Compute.gceInstance (contramap ComputeReport r) gcloudTrack
        , effStage = run (StageDataset spec)
        , effReadDone = do
            (code, out, _) <- readCmd (ReadDone spec)
            pure (interpretDone code (Text.decodeUtf8Lenient out))
        , effCopyOut = do
            createDirectoryIfMissing True (statePaths spec).spArtefact
            run (CopyOut spec)
        , effDeleteInstance =
            Compute.ownedDown
                ("instance " <> instanceNameOf spec)
                ( do
                    (code, out, err) <- readCompute (Compute.InstancesDescribeLabels inst)
                    pure (Compute.interpretInstanceOwnership (ownerLabelOf spec) code out err)
                )
                (untrackedExec Compute.computeCommand (Compute.InstancesDelete inst) "" (contramap (ComputeReport . Compute.RunComputeCommand (Compute.InstancesDelete inst)) r))
        , effLeftovers = do
            (ic, _, ie) <- readCompute (Compute.InstancesDescribeStatus inst)
            (dc, _, de) <- readCmd (DescribeDisk spec)
            (lc, lo, _) <- readCmd (ListLabelled spec)
            pure
                Leftovers
                    { leftInstance = Core.describePresence ic ie
                    , leftDisk = Core.describePresence dc de
                    , leftLabelled = case lc of
                        ExitSuccess -> Right (filter (not . Text.null) (map Text.strip (Text.lines (Text.decodeUtf8Lenient lo))))
                        ExitFailure n -> Left ("listing exited " <> Text.pack (show n))
                    }
        , effGate = askGate
        , effNow = getCurrentTime
        , effSleep = \s -> threadDelay (s * 1000000)
        }
  where
    inst = trainingInstance spec (statePaths spec).spScript
    run cmd = untrackedExec trainingCommand cmd "" (contramap (RunTrainingCommand cmd) r)
    readCmd cmd = readCreateProcessWithExitCode (prepare trainingCommand cmd) ""
    readCompute cmd = readCreateProcessWithExitCode (prepare Compute.computeCommand cmd) ""

{- | The whole run; its root is the finish node. See the module's
documentation for the shape and what each node does.
-}
trainingRun :: Effects -> TrainingSpec -> Op
trainingRun eff spec = finishOp
  where
    paths = statePaths spec
    key = (spec.tsProject.projectId, spec.tsZone.zoneName, spec.tsRunId)
    finished = doesFileExist paths.spFinished
    recorded = doesFileExist paths.spOutcome

    -- Success once the run has finished, else the given check
    unlessFinished :: IO CheckResult -> IO CheckResult
    unlessFinished other = do
        f <- finished
        if f then pure Success else other

    request phase elapsed =
        GateRequest
            { reqPhase = phase
            , reqRun = spec.tsRunId
            , reqEstimateMinor = estimateMinor spec
            , reqSpentMinor = costOf spec elapsed
            , reqCurrency = spec.tsCurrency
            , reqElapsedSeconds = elapsed
            , reqMaxSeconds = spec.tsMaxDurationSeconds
            }

    refuse :: Text -> IO a
    refuse why = throwIO (userError (Text.unpack ("training run " <> spec.tsRunId <> ": " <> why)))

    admissionOp =
        op "gpu-training-admission" nodeps $ \actions ->
            actions
                { help = "admits training run " <> spec.tsRunId <> " against its budget"
                , notes =
                    [ "estimate: " <> renderMinor spec (estimateMinor spec) <> ", cap: " <> renderMinor spec spec.tsBudgetCapMinor
                    , case spec.tsBudgetGate of
                        Nothing -> "no budget gate declared: the cap alone decides"
                        Just g -> "budget gate: " <> Text.pack g.gateProgram <> " (salmon-budget-gate/0, a proposal)"
                    ]
                , ref = mkRef "gpu-training-admission" key
                , -- admitted once training started; the gate is then asked between polls
                  check = unlessFinished $ do
                    started <- doesFileExist paths.spStarted
                    pure (if started then Success else Failure "not admitted yet")
                , up = do
                    either refuse pure (admissionDecision spec)
                    case spec.tsBudgetGate of
                        Nothing -> pure ()
                        Just g -> do
                            answer <- eff.effGate g (request GateAdmit 0)
                            case answer of
                                GateYes -> pure ()
                                GateNo -> refuse "the budget gate refused admission; nothing was created"
                                GateUndetermined why -> refuse ("the budget gate did not answer (" <> why <> "); refusing to start, nothing was created")
                }

    -- in a shared directory: the run's records live next to it and stay
    scriptOp = Filesystem.filecontentsInSharedDir (Filesystem.FileContents paths.spScript (startupScript spec))

    stageOp =
        op "gpu-training-stage" (deps [admissionOp]) $ \actions ->
            actions
                { help = "stages the dataset export of training run " <> spec.tsRunId
                , notes = ["to " <> runPrefix spec <> "/in", "re-synced on every pass until the run is finished"]
                , ref = mkRef "gpu-training-stage" key
                , check = unlessFinished (pure Immaterial)
                , up = eff.effStage
                }

    -- the instance's own node, made to wait for admission, the staged data
    -- and the script, and left alone once the training's outcome is recorded
    instanceOp =
        amendNode
            ( \e ->
                e
                    { check = do
                        done <- recorded
                        if done then pure Success else e.check
                    , up = do
                        done <- recorded
                        unless done e.up
                    }
            )
            (foldl inject (eff.effInstance (trainingInstance spec paths.spScript)) [admissionOp, stageOp, scriptOp])

    trainOp =
        op "gpu-training-train" (deps [instanceOp]) $ \actions ->
            actions
                { help = "waits for training run " <> spec.tsRunId <> " to finish"
                , notes =
                    [ "image: " <> spec.tsImage
                    , "at most " <> Text.pack (show spec.tsMaxDurationSeconds) <> "s from the first wait, polled every " <> Text.pack (show spec.tsPollSeconds) <> "s"
                    ]
                , ref = mkRef "gpu-training-train" key
                , check = do
                    done <- recorded
                    pure (if done then Success else Failure "training not finished")
                , up = do
                    createDirectoryIfMissing True (takeDirectory paths.spOutcome)
                    started <- readStarted
                    outcome <-
                        waitForTraining
                            WaitEnv
                                { weNow = eff.effNow
                                , weSleep = eff.effSleep
                                , weReadDone = eff.effReadDone
                                , weContinue = \elapsed -> case spec.tsBudgetGate of
                                    Nothing -> pure GateYes
                                    Just g -> eff.effGate g (request GateContinue elapsed)
                                , weStarted = started
                                , weDeadline = addUTCTime (fromIntegral spec.tsMaxDurationSeconds) started
                                , wePollSeconds = spec.tsPollSeconds
                                }
                    Text.writeFile paths.spOutcome (renderOutcome outcome <> "\n")
                }

    -- the first wait's time, kept so that a second pass does not move the deadline
    readStarted = do
        present <- doesFileExist paths.spStarted
        existing <-
            if present
                then iso8601ParseM . Text.unpack . Text.strip <$> Text.readFile paths.spStarted
                else pure Nothing
        case existing of
            Just t -> pure t
            Nothing -> do
                when present (refuse ("cannot read " <> Text.pack paths.spStarted))
                t <- eff.effNow
                Text.writeFile paths.spStarted (Text.pack (iso8601Show t) <> "\n")
                pure t

    -- the operator's directory: created if missing, never removed
    outputDirOp = Filesystem.sharedDir (Filesystem.Directory spec.tsOutputDir)

    copyOutOp =
        op "gpu-training-copy-out" (deps [trainOp, outputDirOp]) $ \actions ->
            actions
                { help = "copies the outputs of training run " <> spec.tsRunId <> " out"
                , notes = ["from " <> runPrefix spec <> "/out to " <> Text.pack paths.spArtefact]
                , ref = mkRef "gpu-training-copy-out" key
                , check = unlessFinished $ do
                    c <- doesFileExist paths.spCopied
                    pure (if c then Success else Failure "outputs not copied out")
                , up = do
                    eff.effCopyOut
                    Text.writeFile paths.spCopied "copied\n"
                }

    teardownOp =
        op "gpu-training-teardown" (deps [copyOutOp]) $ \actions ->
            actions
                { help = "deletes the instance of training run " <> spec.tsRunId <> " and proves nothing is left"
                , notes =
                    [ "deletes only an instance carrying the label " <> Core.renderOwnerLabel (ownerLabelOf spec)
                    , "never before the outputs are copied out"
                    ]
                , ref = mkRef "gpu-training-teardown" key
                , check = unlessFinished $ do
                    c <- doesFileExist paths.spCopied
                    if c then judgeLeftovers spec <$> eff.effLeftovers else pure (Failure "outputs not copied out yet")
                , up = do
                    c <- doesFileExist paths.spCopied
                    unless c (refuse "the outputs are not copied out; refusing to tear down")
                    eff.effDeleteInstance
                    verdict <- judgeLeftovers spec <$> eff.effLeftovers
                    case verdict of
                        Success -> pure ()
                        Failure why -> refuse why
                        _ -> refuse "could not establish that nothing is left"
                }

    finishOp =
        op "gpu-training-run" (deps [teardownOp]) $ \actions ->
            actions
                { help = "training run " <> spec.tsRunId <> " on " <> fst (shape spec) <> " (" <> Compute.renderGpu (snd (shape spec)) <> " GPUs)"
                , notes = ["a finished run is not run again: a new run id is a new run"]
                , ref = mkRef "gpu-training-run" key
                , check = do
                    f <- finished
                    if not f
                        then pure (Failure "run not finished")
                        else either Failure (const Success) <$> verdictFrom paths.spFinished
                , up = do
                    outcome <- Text.readFile paths.spOutcome
                    Text.writeFile paths.spFinished outcome
                    verdict <- verdictFrom paths.spFinished
                    either refuse pure verdict
                }

    verdictFrom path = do
        t <- Text.readFile path
        pure $ case parseOutcome t of
            Nothing -> Left ("cannot read the outcome in " <> Text.pack path)
            Just o -> outcomeVerdict spec o

-------------------------------------------------------------------------------
-- commands

data TrainingCommand
    = StageDataset TrainingSpec
    | ReadDone TrainingSpec
    | CopyOut TrainingSpec
    | DescribeDisk TrainingSpec
    | ListLabelled TrainingSpec
    deriving (Show)

trainingCommand :: Command "gcloud" TrainingCommand
trainingCommand = Command $ \cmd -> case cmd of
    StageDataset spec ->
        gcloudProc (withProject spec.tsProject ["storage", "rsync", "--recursive", spec.tsDatasetDir, Text.unpack (runPrefix spec <> "/in")])
    ReadDone spec ->
        gcloudProc (withProject spec.tsProject ["storage", "cat", Text.unpack (runPrefix spec <> "/done")])
    CopyOut spec ->
        gcloudProc (withProject spec.tsProject ["storage", "rsync", "--recursive", Text.unpack (runPrefix spec <> "/out"), (statePaths spec).spArtefact])
    DescribeDisk spec ->
        gcloudProc (withProject spec.tsProject (withZone spec.tsZone ["compute", "disks", "describe", Text.unpack (instanceNameOf spec), "--format=value(name)"]))
    ListLabelled spec ->
        gcloudProc
            ( withProject
                spec.tsProject
                [ "compute"
                , "instances"
                , "list"
                , "--filter=labels." <> Text.unpack (ownerLabelOf spec).ownerKey <> "=" <> Text.unpack (ownerLabelOf spec).ownerValue
                , "--format=value(name)"
                ]
            )
