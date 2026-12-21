{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

{- | A disposable GPU training run ("SreBox.Gcp.TrainingRun") from one
declarative file.

> salmon-gpu-train config --file run.json | salmon-gpu-train run tree
> salmon-gpu-train config --file run.json | salmon-gpu-train run up
> salmon-gpu-train config --file run.json | salmon-gpu-train run down

The file is JSON:

> {
>   "run_id": "forms-baseline-1",
>   "project": "acme-ml",
>   "zone": "europe-west4-a",
>   "size": "small",
>   "vm_image": {"family": "common-cu124-debian-11", "project": "deeplearning-platform-release"},
>   "vm_metadata": {"install-nvidia-driver": "True"},
>   "service_account": "trainer@acme-ml.iam.gserviceaccount.com",
>   "image": "europe-west4-docker.pkg.dev/acme-ml/training/forms:1",
>   "args": ["--epochs", "3"],
>   "bucket": "acme-ml-training",
>   "dataset_dir": "export",
>   "output_dir": "models",
>   "state_dir": "state",
>   "max_duration_seconds": 3600,
>   "budget": {
>     "hourly_rate_minor": 60,
>     "currency": "USD",
>     "cap_minor": 200,
>     "gate": {"program": "/usr/local/bin/salmon-buckette-gate",
>              "args": ["--base-url", "https://buckette.example", "--bucket", "B", "--key-file", "/etc/salmon/buckette.key"]}
>   },
>   "spot": false
> }

@config@ prints that declaration back, checked, with every default written
out and the three directories made absolute (a relative one is taken from
the file's own directory), so what @run up@ reads is what the operator can
read. Defaults: @disk_gb@ 100, @network@ and @subnet@ @default@, @scopes@
@["storage-rw"]@, @args@ empty, @poll_seconds@ 60, @spot@ false, a gate's
@timeout_seconds@ 30. A @shape@ (@{"machine_type": T, "gpus": G}@ with @G@
@"none"@, @"bundled"@ or @{"type": A, "count": N}@) replaces the size's.
The VM image has no default on purpose. An unknown key is refused: a
misspelt setting would otherwise be silently not applied.

What each node does, what is deleted and what is kept, and what is assumed
about the budget, is "SreBox.Gcp.TrainingRun"'s documentation.

__Layer 0 only.__ Nothing here has been run against a real project.
-}
module GpuTrain (
    main,
    Seed (..),
    Declaration (..),
    configure,
    program,
    parseDeclaration,
    loadDeclaration,
) where

import Control.Exception (throwIO)
import Data.Aeson (FromJSON (..), ToJSON (..), Value (..), eitherDecode, object, withObject, withText, (.!=), (.:), (.:?), (.=))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Aeson.Types (Object, Parser)
import qualified Data.ByteString.Lazy as LByteString
import Data.List ((\\))
import Data.Maybe (catMaybes)
import Data.Text (Text)
import qualified Data.Text as Text
import Options.Applicative (fullDesc, header, help, helper, info, long, metavar, progDesc, strOption, (<**>))
import Options.Generic (ParseRecord (..))
import System.Directory (makeAbsolute)
import System.FilePath (isAbsolute, takeDirectory, (</>))

import qualified Salmon.Actions.Serve as Serve
import qualified Salmon.Builtin.CommandLine as CLI
import qualified Salmon.Builtin.Nodes.Gcp.Compute as Compute
import qualified Salmon.Builtin.Nodes.Gcp.Core as Core
import Salmon.Builtin.Extension (Track')
import Salmon.Op.Configure (Configure (..))
import Salmon.Op.Track (Track (..))
import Salmon.Reporter (reportPrint)
import SreBox.Gcp.TrainingRun (BudgetGate (..), GpuSize (..), TrainingSpec (..), gcloudEffects, trainingProblems, trainingRun)

-------------------------------------------------------------------------------

main :: IO ()
main = do
    let desc =
            fullDesc
                <> progDesc "A disposable GPU training run on Compute Engine, from one declarative file"
                <> header "salmon-gpu-train"
    cmd <- CLI.parseCommandLine (info parseRecord desc)
    CLI.execCommandOrSeedWith Serve.reportText reportPrint configure program cmd

-- | The directive is the declaration: nothing is resolved later.
program :: Track' Declaration
program = Track $ \(Declaration spec) -> trainingRun (gcloudEffects reportPrint Core.gcloud spec) spec

newtype Seed = Seed {seedFile :: FilePath}

instance ParseRecord Seed where
    parseRecord = (Seed <$> strOption (long "file" <> metavar "PATH" <> help "the run's declaration, as JSON")) <**> helper

-- | Reads the file and refuses a declaration with anything wrong in it, before printing anything a @run up@ could act on.
configure :: Configure IO Seed Declaration
configure = Configure $ \seed -> do
    result <- loadDeclaration seed.seedFile
    either (\why -> throwIO (userError ("salmon-gpu-train: " <> why))) pure result

-- | The declaration in a file, directories made absolute, or everything wrong with it.
loadDeclaration :: FilePath -> IO (Either String Declaration)
loadDeclaration path = do
    bytes <- LByteString.readFile path
    home <- takeDirectory <$> makeAbsolute path
    pure $ do
        Declaration spec <- parseDeclaration bytes
        let anchored = spec{tsDatasetDir = anchor home spec.tsDatasetDir, tsOutputDir = anchor home spec.tsOutputDir, tsStateDir = anchor home spec.tsStateDir}
        case trainingProblems anchored of
            [] -> Right (Declaration anchored)
            problems -> Left (Text.unpack (Text.intercalate "; " problems))
  where
    anchor home p = if isAbsolute p then p else home </> p

-- | The declaration in some JSON, with no opinion yet on whether it holds together.
parseDeclaration :: LByteString.ByteString -> Either String Declaration
parseDeclaration = eitherDecode

newtype Declaration = Declaration {declaredSpec :: TrainingSpec}
    deriving (Eq, Show)

-------------------------------------------------------------------------------
-- JSON

objectOf :: String -> [Text] -> (Object -> Parser a) -> Value -> Parser a
objectOf what allowed f = withObject what $ \o ->
    case map Key.toText (KeyMap.keys o) \\ allowed of
        [] -> f o
        unknown -> fail (what <> ": unknown key " <> Text.unpack (Text.intercalate ", " unknown))

instance FromJSON Declaration where
    parseJSON =
        objectOf
            "training run"
            [ "run_id"
            , "project"
            , "zone"
            , "size"
            , "shape"
            , "vm_image"
            , "vm_metadata"
            , "disk_gb"
            , "network"
            , "subnet"
            , "service_account"
            , "scopes"
            , "image"
            , "args"
            , "bucket"
            , "dataset_dir"
            , "output_dir"
            , "state_dir"
            , "max_duration_seconds"
            , "poll_seconds"
            , "budget"
            , "spot"
            ]
            $ \o -> do
                (family, imageProject) <- o .: "vm_image" >>= objectOf "vm_image" ["family", "project"] (\i -> (,) <$> i .: "family" <*> i .: "project")
                (rate, currency, cap, gate) <-
                    o .: "budget"
                        >>= objectOf
                            "budget"
                            ["hourly_rate_minor", "currency", "cap_minor", "gate"]
                            (\b -> (,,,) <$> b .: "hourly_rate_minor" <*> b .: "currency" <*> b .: "cap_minor" <*> (b .:? "gate" >>= traverse parseGate))
                spec <-
                    TrainingSpec
                        <$> o .: "run_id"
                        <*> (Core.Project <$> o .: "project")
                        <*> (Core.Zone <$> o .: "zone")
                        <*> (o .: "size" >>= parseSize)
                        <*> (o .:? "shape" >>= traverse parseShape)
                        <*> pure family
                        <*> pure imageProject
                        <*> o .:? "vm_metadata" .!= mempty
                        <*> o .:? "disk_gb" .!= 100
                        <*> o .:? "network" .!= "default"
                        <*> o .:? "subnet" .!= "default"
                        <*> o .:? "service_account"
                        <*> o .:? "scopes" .!= ["storage-rw"]
                        <*> o .: "image"
                        <*> o .:? "args" .!= []
                        <*> o .: "bucket"
                        <*> o .: "dataset_dir"
                        <*> o .: "output_dir"
                        <*> o .: "state_dir"
                        <*> o .: "max_duration_seconds"
                        <*> o .:? "poll_seconds" .!= 60
                        <*> pure rate
                        <*> pure currency
                        <*> pure cap
                        <*> pure gate
                        <*> o .:? "spot" .!= False
                pure (Declaration spec)

parseSize :: Value -> Parser GpuSize
parseSize = withText "size" $ \case
    "small" -> pure SmallGpu
    "large" -> pure LargeGpu
    other -> fail ("size: small or large, not " <> Text.unpack other)

parseShape :: Value -> Parser (Text, Compute.GpuAttachment)
parseShape = objectOf "shape" ["machine_type", "gpus"] $ \o -> (,) <$> o .: "machine_type" <*> (o .: "gpus" >>= parseGpus)

parseGpus :: Value -> Parser Compute.GpuAttachment
parseGpus v = case v of
    String "none" -> pure Compute.NoGpu
    String "bundled" -> pure Compute.BundledGpu
    Object _ -> objectOf "gpus" ["type", "count"] (\o -> Compute.AttachedGpu <$> o .: "type" <*> o .: "count") v
    _ -> fail "gpus: \"none\", \"bundled\" or {\"type\": ..., \"count\": ...}"

parseGate :: Value -> Parser BudgetGate
parseGate = objectOf "gate" ["program", "args", "timeout_seconds"] $ \o ->
    BudgetGate <$> o .: "program" <*> o .:? "args" .!= [] <*> o .:? "timeout_seconds" .!= 30

instance ToJSON Declaration where
    toJSON (Declaration s) =
        object . catMaybes $
            [ Just ("run_id" .= s.tsRunId)
            , Just ("project" .= s.tsProject.projectId)
            , Just ("zone" .= s.tsZone.zoneName)
            , Just ("size" .= (case s.tsSize of SmallGpu -> "small" :: Text; LargeGpu -> "large"))
            , fmap (\(t, g) -> "shape" .= object ["machine_type" .= t, "gpus" .= gpusJson g]) s.tsShape
            , Just ("vm_image" .= object ["family" .= s.tsVmImageFamily, "project" .= s.tsVmImageProject])
            , Just ("vm_metadata" .= s.tsVmMetadata)
            , Just ("disk_gb" .= s.tsDiskGb)
            , Just ("network" .= s.tsNetwork)
            , Just ("subnet" .= s.tsSubnet)
            , fmap ("service_account" .=) s.tsServiceAccount
            , Just ("scopes" .= s.tsScopes)
            , Just ("image" .= s.tsImage)
            , Just ("args" .= s.tsArgs)
            , Just ("bucket" .= s.tsBucket)
            , Just ("dataset_dir" .= s.tsDatasetDir)
            , Just ("output_dir" .= s.tsOutputDir)
            , Just ("state_dir" .= s.tsStateDir)
            , Just ("max_duration_seconds" .= s.tsMaxDurationSeconds)
            , Just ("poll_seconds" .= s.tsPollSeconds)
            , Just
                ( "budget"
                    .= object
                        ( [ "hourly_rate_minor" .= s.tsHourlyRateMinor
                          , "currency" .= s.tsCurrency
                          , "cap_minor" .= s.tsBudgetCapMinor
                          ]
                            <> [ "gate" .= object ["program" .= g.gateProgram, "args" .= g.gateArgs, "timeout_seconds" .= g.gateTimeoutSeconds]
                               | Just g <- [s.tsBudgetGate]
                               ]
                        )
                )
            , Just ("spot" .= s.tsSpot)
            ]
      where
        gpusJson g = case g of
            Compute.NoGpu -> String "none"
            Compute.BundledGpu -> String "bundled"
            Compute.AttachedGpu t n -> object ["type" .= t, "count" .= n]
