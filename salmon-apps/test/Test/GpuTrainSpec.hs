{- | Layer 0 for @salmon-gpu-train@ ("GpuTrain"): the declaration file, its
defaults and refusals, the directive's round trip, and the graph the
directive becomes (no gcloud runs). Also the @salmon-buckette-gate@ flags.
-}
module Test.GpuTrainSpec (tests) where

import Data.Aeson (decode, encode)
import qualified Data.ByteString.Lazy.Char8 as LChar8
import Data.Either (isLeft)
import qualified Data.Map.Strict as Map
import qualified Data.Text as Text
import Options.Applicative (defaultPrefs, execParserPure, getParseResult, info)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)

import Salmon.Builtin.Extension (Extension (..), evalDeps)
import Salmon.Op.Actions (Act (..))
import qualified Salmon.Op.Dag as Dag
import Salmon.Op.Track (Track (..))

import BucketteGateCli (configParser)
import qualified Salmon.Builtin.Nodes.Gcp.Compute as Compute
import qualified SreBox.Gcp.BucketteGate as Gate
import GpuTrain
import SreBox.Gcp.TrainingRun (BudgetGate (..), GpuSize (..), TrainingSpec (..))

tests :: TestTree
tests =
    testGroup
        "salmon-gpu-train (Layer 0)"
        [ testCase "a minimal file: the defaults are filled in" $
            case parseDeclaration minimal of
                Left e -> assertFailure e
                Right (Declaration s) -> do
                    assertEqual "" SmallGpu s.tsSize
                    assertEqual "" 100 s.tsDiskGb
                    assertEqual "" ["storage-rw"] s.tsScopes
                    assertEqual "" 60 s.tsPollSeconds
                    assertEqual "" False s.tsSpot
                    assertEqual "" Nothing s.tsBudgetGate
                    assertEqual "" Nothing s.tsShape
        , testCase "a full file: shape, gate (timeout defaulted), spot, metadata" $
            case parseDeclaration full of
                Left e -> assertFailure e
                Right (Declaration s) -> do
                    assertEqual "" (Just ("g2-standard-8", Compute.BundledGpu)) s.tsShape
                    assertEqual "" (Just (BudgetGate "/usr/local/bin/salmon-buckette-gate" ["--bucket", "b"] 30)) s.tsBudgetGate
                    assertEqual "" True s.tsSpot
                    assertEqual "" (Map.fromList [("install-nvidia-driver", "True")]) s.tsVmMetadata
        , testCase "an unknown key is refused, at the top and inside" $ do
            assertBool "" (isLeft (parseDeclaration (LChar8.pack (init (LChar8.unpack minimal) <> ", \"spto\": true}"))))
            assertBool "" (isLeft (parseDeclaration (replace "\"cap_minor\": 200" "\"cap_minor\": 200, \"cap\": 1" minimal)))
        , testCase "the directive round-trips" $
            mapM_
                ( \bytes -> case parseDeclaration bytes of
                    Left e -> assertFailure e
                    Right d -> assertEqual "" (Just d) (decode (encode d))
                )
                [minimal, full]
        , testCase "loading anchors relative directories at the file and refuses a bad declaration" $
            withSystemTempDirectory "gpu-train" $ \d -> do
                LChar8.writeFile (d </> "run.json") minimal
                r <- loadDeclaration (d </> "run.json")
                case r of
                    Left e -> assertFailure e
                    Right (Declaration s) -> do
                        assertEqual "" (d </> "export") s.tsDatasetDir
                        assertEqual "" (d </> "models") s.tsOutputDir
                        assertEqual "" "/abs/state" s.tsStateDir
                LChar8.writeFile (d </> "bad.json") (replace "\"r1\"" "\"R1\"" minimal)
                bad <- loadDeclaration (d </> "bad.json")
                assertBool "" (isLeft bad)
        , testCase "the directive becomes the training graph" $
            case parseDeclaration full of
                Left e -> assertFailure e
                Right d -> do
                    let Track f = program
                        dag = Dag.foldDag Dag.sameRepresentative (evalDeps (f d))
                        helps = [a.extension.help | a <- Map.elems (Dag.dagNodes dag)]
                    mapM_
                        (\w -> assertBool (show (w, helps)) (any (w `Text.isInfixOf`) helps))
                        ["admits training run r1", "stages the dataset export", "waits for training run r1", "copies the outputs", "deletes the instance of training run r1", "training run r1 on g2-standard-8"]
        , testCase "salmon-buckette-gate's flags: required ones, defaults, a trailing slash dropped" $ do
            let parse args = getParseResult (execParserPure defaultPrefs (info configParser mempty) args)
            assertEqual
                ""
                (Just (Gate.Config "https://b.example" "b1" "/k" "money" Nothing 3600))
                (parse ["--base-url", "https://b.example/", "--bucket", "b1", "--key-file", "/k"])
            assertEqual "" Nothing (parse ["--bucket", "b1", "--key-file", "/k"])
            assertEqual
                ""
                (Just (Gate.Config "https://b.example" "b1" "/k" "eur" (Just "batch") 600))
                (parse ["--base-url", "https://b.example", "--bucket", "b1", "--key-file", "/k", "--dimension", "eur", "--class", "batch", "--hold-margin-seconds", "600"])
        ]

replace :: String -> String -> LChar8.ByteString -> LChar8.ByteString
replace old new = LChar8.pack . Text.unpack . Text.replace (Text.pack old) (Text.pack new) . Text.pack . LChar8.unpack

minimal :: LChar8.ByteString
minimal =
    LChar8.pack $
        concat
            [ "{\"run_id\": \"r1\", \"project\": \"p\", \"zone\": \"europe-west4-a\", \"size\": \"small\","
            , " \"vm_image\": {\"family\": \"fam\", \"project\": \"img\"},"
            , " \"image\": \"europe-docker.pkg.dev/p/r/t:1\", \"bucket\": \"bkt\","
            , " \"dataset_dir\": \"export\", \"output_dir\": \"models\", \"state_dir\": \"/abs/state\","
            , " \"max_duration_seconds\": 3600,"
            , " \"budget\": {\"hourly_rate_minor\": 60, \"currency\": \"USD\", \"cap_minor\": 200}}"
            ]

full :: LChar8.ByteString
full =
    LChar8.pack $
        concat
            [ "{\"run_id\": \"r1\", \"project\": \"p\", \"zone\": \"europe-west4-a\", \"size\": \"large\","
            , " \"shape\": {\"machine_type\": \"g2-standard-8\", \"gpus\": \"bundled\"},"
            , " \"vm_image\": {\"family\": \"fam\", \"project\": \"img\"},"
            , " \"vm_metadata\": {\"install-nvidia-driver\": \"True\"}, \"disk_gb\": 200,"
            , " \"service_account\": \"t@p.iam.gserviceaccount.com\", \"scopes\": [\"cloud-platform\"],"
            , " \"image\": \"europe-docker.pkg.dev/p/r/t:1\", \"args\": [\"--epochs\", \"3\"], \"bucket\": \"bkt\","
            , " \"dataset_dir\": \"/d\", \"output_dir\": \"/o\", \"state_dir\": \"/s\","
            , " \"max_duration_seconds\": 3600, \"poll_seconds\": 30,"
            , " \"budget\": {\"hourly_rate_minor\": 60, \"currency\": \"USD\", \"cap_minor\": 200,"
            , "   \"gate\": {\"program\": \"/usr/local/bin/salmon-buckette-gate\", \"args\": [\"--bucket\", \"b\"]}},"
            , " \"spot\": true}"
            ]
