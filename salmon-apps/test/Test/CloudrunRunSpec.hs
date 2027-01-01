{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE OverloadedRecordDot #-}

{- | Layer 2, with no tool of its own to miss: the built @salmon-cloudrun@ going through @run up@ with a
stand-in for @gcloud@ on its @PATH@. The stand-in keeps the service it
"deployed" in a file and answers from it, so what is tested is the node: its
check after a deploy that failed, how often it deploys, and what it passes to
the next deploy. Nothing here says how Google answers.
-}
module Test.CloudrunRunSpec (tests) where

import Data.Aeson (Value, encode, object, (.=))
import qualified Data.ByteString.Lazy.Char8 as LChar8
import Data.List (isInfixOf, isPrefixOf)
import Data.Text (Text)
import System.Directory (createDirectory, doesFileExist, findExecutable)
import System.Environment (getEnvironment)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
import System.IO.Temp (withSystemTempDirectory)
import System.Process (CreateProcess (..), proc, readCreateProcessWithExitCode)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, testCase)

tests :: TestTree
tests =
    testGroup
        "salmon-cloudrun run up, with a stand-in for gcloud"
        [ testCase "a deploy that fails is made once, is not taken for done by the next pass, and a repaired one is" failedDeploy
        , testCase "an API that answers after a while: the deploy waits for it, and is made once" freshApi
        , testCase "a new deploy takes the secrets' mounts off, and nothing else" remounts
        ]

failedDeploy :: IO ()
failedDeploy = withRig $ \rig -> do
    rig.deployLeaves (describe "False" "svc-00001-aaa" Nothing []) 1
    (first, _) <- rig.up
    assertEqual "the pass fails" (ExitFailure 1) first
    assertEqual "one deploy" 1 . length =<< rig.deploys
    (second, _) <- rig.up
    assertEqual "so does the next" (ExitFailure 1) second
    assertEqual "it tried again, once" 2 . length =<< rig.deploys
    rig.deployLeaves (describe "True" "svc-00003-ccc" (Just "svc-00003-ccc") []) 0
    (third, saidThen) <- rig.up
    assertEqual saidThen ExitSuccess third
    (fourth, _) <- rig.up
    assertEqual "a pass with nothing to do" ExitSuccess fourth
    assertEqual "deploys in all" 3 . length =<< rig.deploys

freshApi :: IO ()
freshApi = withRig $ \rig -> do
    rig.deployLeaves (describe "True" "svc-00001-aaa" (Just "svc-00001-aaa") []) 0
    writeFile (rig.dir </> "fresh") ""
    (code, said) <- rig.up
    assertEqual said ExitSuccess code
    assertBool "the API was asked too early" . not =<< doesFileExist (rig.dir </> "fresh")
    assertEqual "one deploy" 1 . length =<< rig.deploys

remounts :: IO ()
remounts = withRig $ \rig -> do
    rig.deployLeaves (describe "True" "svc-00001-aaa" (Just "svc-00001-aaa") [("a-old", Nothing), ("a-new", Just "/secrets/a"), ("hand", Just "/data")]) 0
    (first, saidFirst) <- rig.up
    assertEqual saidFirst ExitSuccess first
    -- the check finds the volume nothing mounts, so the next pass deploys again
    rig.deployLeaves (describe "True" "svc-00002-bbb" (Just "svc-00002-bbb") [("a-newer", Just "/secrets/a"), ("hand", Just "/data")]) 0
    (code, said) <- rig.up
    assertEqual said ExitSuccess code
    _ <- rig.up
    ds <- rig.deploys
    assertEqual (unlines ds) [False, True] (map ("--remove-volume-mount /secrets/a " `isInfixOf`) (map (<> " ") ds))
    assertBool (unlines ds) (not (any ("/data" `isInfixOf`) ds))

-------------------------------------------------------------------------------

data Rig = Rig
    { dir :: FilePath
    , up :: IO (ExitCode, String)
    , deployLeaves :: Value -> Int -> IO ()
    -- ^ the service there is after the next deploys, and their exit code
    , deploys :: IO [String]
    -- ^ the command lines of the deploys so far
    }

withRig :: (Rig -> IO ()) -> IO ()
withRig body =
    findExecutable "salmon-cloudrun" >>= \found -> case found of
        Nothing -> hPutStrLn stderr "SKIPPED: `salmon-cloudrun` not on PATH (cabal test puts it there)"
        Just bin -> withSystemTempDirectory "salmon-cloudrun-run" $ \d -> do
            createDirectory (d </> "bin")
            writeFile (d </> "calls") ""
            -- Written by a child: a program this process still had open for
            -- writing when another test forks could not be started (ETXTBSY).
            (made, _, why) <- readCreateProcessWithExitCode (proc "sh" ["-c", "cat >\"$0\" && chmod 755 \"$0\"", d </> "bin" </> "gcloud"]) (standIn d)
            assertEqual why ExitSuccess made
            LChar8.writeFile (d </> "turnup.json") (encode turnup)
            inherited <- filter (not . ofGoogle . fst) <$> getEnvironment
            let path = d </> "bin" <> maybe "" (":" <>) (lookup "PATH" inherited)
                run args input = readCreateProcessWithExitCode (proc bin args){env = Just (("PATH", path) : filter ((/= "PATH") . fst) inherited), cwd = Just d} input
            (configured, directive, err) <- run ["config", "--file", d </> "turnup.json"] ""
            assertEqual err ExitSuccess configured
            body
                Rig
                    { dir = d
                    , up = (\(code, out, e) -> (code, out <> e)) <$> run ["run", "up"] directive
                    , deployLeaves = \v code -> do
                        LChar8.writeFile (d </> "next.json") (encode v)
                        writeFile (d </> "next.code") (show code)
                    , deploys = do
                        calls <- readFile (d </> "calls")
                        length calls `seq` pure (filter ("run deploy " `isPrefixOf`) (lines calls))
                    }
  where
    ofGoogle k = any (`isPrefixOf` k) ["CLOUDSDK_", "GOOGLE_", "BOTO_"]

{- | The four commands the turnup needs. While the file @fresh@ is there the
API is not usable, and every answer is gcloud's words for that. The first listing,
which is where a deploy starts, removes it.
-}
standIn :: FilePath -> String
standIn d =
    unlines
        [ "#!/bin/sh"
        , "cd '" <> d <> "' || exit 9"
        , "echo \"$*\" >>calls"
        , "if [ -e fresh ]; then [ \"$3\" != list ] || rm fresh"
        , "  echo 'ERROR: (gcloud.run) PERMISSION_DENIED: Cloud Run Admin API has not been used in project 1 before or it is disabled. Enable it by visiting https://console.developers.google.com/apis/api/run.googleapis.com/overview?project=1 then retry.' >&2; exit 1; fi"
        , "case \"$1 $2 $3\" in"
        , "  'run services list') if [ -e now.json ]; then echo \"[$(cat now.json)]\"; else echo '[]'; fi;;"
        , "  'run services describe') cat now.json 2>/dev/null || { echo 'ERROR: (gcloud.run.services.describe) Cannot find service [svc]' >&2; exit 1; };;"
        , "  'run deploy svc') cp next.json now.json; code=$(cat next.code)"
        , "    [ $code = 0 ] || echo \"ERROR: (gcloud.run.deploy) Revision 'svc-00001-aaa' is not ready and cannot serve traffic.\" >&2"
        , "    exit $code;;"
        , "  *) echo \"unexpected: $*\" >&2; exit 9;;"
        , "esac"
        ]

turnup :: Value
turnup =
    object
        [ "name" .= ("acme" :: Text)
        , "project" .= ("p" :: Text)
        , "region" .= ("europe-west1" :: Text)
        , "enable_apis" .= False
        , "services"
            .= [ object
                    [ "name" .= ("svc" :: Text)
                    , "image" .= ("img:1" :: Text)
                    , "service_account" .= object ["email" .= ("sa@p.iam.gserviceaccount.com" :: Text)]
                    , "grant_secret_access" .= False
                    , "bind_secrets" .= [object ["file" .= ("/secrets/a/value" :: Text), "secret" .= ("a" :: Text)]]
                    ]
               ]
        ]

-- | The service as declared, with this @Ready@, these revisions and these volumes, each where it is mounted.
describe :: Text -> Text -> Maybe Text -> [(Text, Maybe Text)] -> Value
describe ready created latest volumes =
    object
        [ "metadata" .= object ["name" .= ("svc" :: Text), "generation" .= (1 :: Int), "labels" .= object ["salmon-turnup" .= ("acme" :: Text)]]
        , "spec"
            .= object
                [ "template"
                    .= object
                        [ "spec"
                            .= object
                                [ "serviceAccountName" .= ("sa@p.iam.gserviceaccount.com" :: Text)
                                , "containers" .= [object ["image" .= ("img:1" :: Text), "volumeMounts" .= [object ["name" .= n, "mountPath" .= p] | (n, Just p) <- volumes]]]
                                , "volumes" .= [object ["name" .= n, (if n == "hand" then "emptyDir" else "secret") .= object []] | (n, _) <- volumes]
                                ]
                        ]
                ]
        , "status"
            .= object
                ( [ "observedGeneration" .= (1 :: Int)
                  , "latestCreatedRevisionName" .= created
                  , "conditions" .= [object ["type" .= ("Ready" :: Text), "status" .= ready, "reason" .= ("HealthCheckContainerError" :: Text)]]
                  ]
                    <> maybe [] (\l -> ["latestReadyRevisionName" .= l]) latest
                )
        ]
