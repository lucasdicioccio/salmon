{- | The opt-in real-GCP tier ("Test.GcpLive"), in two parts.

Layer 0, always run, no gcloud and no GCP: the opt-in and its skip, the
names a run uses, the children's environment (the key's path in exactly two
variables, nothing of the operator's gcloud), every argv the harness or the
binaries are given (@--quiet@ on each gcloud call, the key's path in none),
the redaction, the refusal of a key others may read or one inside the
checkout, the declarations handed to @salmon-gcp-toy@ and @salmon-cloudrun@
as their own parsers and graphs read them, the APIs the guide asks for
against what those graphs enable, how a pass's @--json@ output is read, how
a listing is read, and which resources the clean-up may delete.

Layer 4, opt-in with @SALMON_TEST_GCP_PROJECT@ and
@SALMON_TEST_GCP_KEY_FILE@ (both, or a loud skip): 'Test.GcpLive.liveRun'.
Its runs are recorded in @resources/gcp-toy-validation.md@.
-}
module Test.GcpLiveSpec (tests) where

import Control.Exception (toException, try)
import qualified Data.Aeson as Aeson
import qualified Data.ByteString.Lazy.Char8 as LChar8
import Data.Either (isLeft)
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.List (isInfixOf, nub, sort)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust, isNothing, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Options.Applicative as Opt
import Options.Generic (ParseRecord (..))
import System.Directory (getTemporaryDirectory, removeDirectoryRecursive)
import System.Environment (getEnvironment)
import System.FilePath ((</>))
import System.IO.Temp (createTempDirectory)
import System.Posix.Files (setFileMode)
import System.Exit (ExitCode (..))
import System.IO (hPutStrLn, stderr)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (HUnitFailure (..), assertBool, assertEqual, assertFailure, testCase)

-- GHC only solves a `HasField` constraint when the selector is in scope, and
-- `Dag.sameRepresentative` needs these whether or not this module says them.
import qualified Salmon.Actions.UpDown as UpDown
import Salmon.Builtin.Extension (Extension, Op, dynamics, evalDeps, help, notes, ref)
import Salmon.Op.Actions (Act (..))
import Salmon.Op.Configure (Configure (..))
import qualified Salmon.Op.Dag as Dag
import Salmon.Op.Track (Track (..))
import Salmon.Reporter.Tagged ()

import qualified Cloudrun
import qualified GcpToy
import Test.GcpLive

tests :: TestTree
tests =
    testGroup
        "real GCP tier (salmon-gcp-toy, salmon-cloudrun)"
        [ testGroup
            "Layer 0: opting in"
            [ testCase "nothing set is a skip that names both variables and the guide" nothingSet
            , testCase "one variable without the other is a skip saying which is missing" oneWithoutTheOther
            , testCase "a bad project id, a relative key path or a bad region is a skip" unusable
            , testCase "both set is a run, with the defaults" bothSet
            , testCase "no skip message holds the key's path" skipHoldsNoPath
            , testCase "without the variables the live case never starts" liveCaseSkips
            ]
        , testGroup
            "Layer 0: names and credentials"
            [ testCase "a run's names are names GCP and the binaries accept" namesAccepted
            , testCase "two runs a second apart have different names" namesDiffer
            , testCase "children get a gcloud of their own and none of the operator's settings" childEnv
            , testCase "the key's path is in two variables and in no argv" keyInNoArgv
            , testCase "every gcloud call is --quiet" everyCallQuiet
            , testCase "redaction replaces every mention of the key's path" redaction
            , testCase "a key group or others may read is refused, without its path" keyMode
            , testCase "a key inside the checkout is refused" keyInside
            , testCase "a requested run with an unusable key fails before any call, without the path" refusedBeforeAnyCall
            ]
        , testGroup
            "Layer 0: what the binaries are given"
            [ testCase "the toy's own parser and configure: the owner's project, tier 0, nothing to bill" toyConfigures
            , testCase "the toy's graph: no conflict, every node kind known, the names the sweep expects" toyGraph
            , testCase "the turnup reads with nothing wrong, and labels its service with the run's name" turnupReads
            , testCase "the turnup's graph: no conflict, every node kind known, account and secret kept" turnupGraph
            , testCase "the guide's APIs are what the two graphs enable, plus Service Usage" apisMatch
            , testCase "the pre-flight names the APIs that are missing" preflightMissing
            ]
        , testGroup
            "Layer 0: reading a run"
            [ testCase "a pass's --json lines are read by kind; other lines are ignored" passRead
            , testCase "an idle second pass may only re-apply nodes with no check" idleJudged
            , testCase "a listing of each kind is read; a shape not understood is an error" listingsRead
            , testCase "whose a resource is: this run's, an earlier run's, or nobody's to touch" whose
            , testCase "the clean-up deletes this run's resources only, each with --quiet" cleanupScope
            , testCase "expected, kept and the service's label, read off a listing" expectations
            ]
        , testCase "Layer 4: both turnups against a real project (SALMON_TEST_GCP_PROJECT, SALMON_TEST_GCP_KEY_FILE)" liveCase
        ]

-------------------------------------------------------------------------------

keyPath :: FilePath
keyPath = "/home/someone/keys/KEYPATHMARKER-sa.json"

settings :: Settings
settings =
    Settings
        { sProject = "salmon-sandbox-123"
        , sKeyFile = keyPath
        , sRegion = "europe-west1"
        , sLogDir = Nothing
        , sToyBin = Nothing
        , sCloudrunBin = Nothing
        }

names :: RunNames
names = runNamesAt 1766150000

both :: [(String, String)]
both = [(projectVar, "salmon-sandbox-123"), (keyFileVar, keyPath)]

-------------------------------------------------------------------------------
-- opting in

nothingSet :: IO ()
nothingSet = do
    assertEqual "no variable" NotRequested (optIn [("HOME", "/home/someone")])
    assertEqual "empty values are unset" NotRequested (optIn [(projectVar, ""), (keyFileVar, "")])
    case skipMessage NotRequested of
        Nothing -> assertFailure "a skip must say so"
        Just m -> do
            assertBool "loud" ("SKIPPED" `isInfixOf` m)
            mapM_ (\v -> assertBool v (v `isInfixOf` m)) [projectVar, keyFileVar, "resources/gcp-real-tests.md"]

oneWithoutTheOther :: IO ()
oneWithoutTheOther = do
    case optIn [(projectVar, "salmon-sandbox-123")] of
        Incomplete why -> assertBool why (keyFileVar `isInfixOf` why)
        other -> assertFailure (show other)
    case optIn [(keyFileVar, keyPath)] of
        Incomplete why -> assertBool why (projectVar `isInfixOf` why)
        other -> assertFailure (show other)

unusable :: IO ()
unusable = do
    let incomplete env = case optIn env of
            Incomplete _ -> True
            _ -> False
    assertBool "uppercase project" (incomplete [(projectVar, "Salmon-Sandbox"), (keyFileVar, keyPath)])
    assertBool "short project" (incomplete [(projectVar, "abc"), (keyFileVar, keyPath)])
    assertBool "relative key" (incomplete [(projectVar, "salmon-sandbox-123"), (keyFileVar, "keys/sa.json")])
    assertBool "region" (incomplete (both <> [(regionVar, "Europe West")]))

bothSet :: IO ()
bothSet = do
    assertEqual "defaults" (Requested settings) (optIn both)
    case optIn (both <> [(regionVar, "us-central1"), (logDirVar, "/var/tmp/logs"), (toyBinVar, "/opt/toy")]) of
        Requested s -> do
            assertEqual "region" "us-central1" s.sRegion
            assertEqual "logs" (Just "/var/tmp/logs") s.sLogDir
            assertEqual "toy" (Just "/opt/toy") s.sToyBin
        other -> assertFailure (show other)
    assertEqual "a run prints no skip" Nothing (skipMessage (optIn both))

skipHoldsNoPath :: IO ()
skipHoldsNoPath = do
    let envs =
            [ [(keyFileVar, keyPath)]
            , [(projectVar, "Bad"), (keyFileVar, keyPath)]
            , [(projectVar, "salmon-sandbox-123"), (keyFileVar, "KEYPATHMARKER.json")]
            , both <> [(regionVar, "X")]
            ]
    mapM_ (\e -> assertBool (show e) (maybe False (not . ("KEYPATHMARKER" `isInfixOf`)) (skipMessage (optIn e)))) envs

liveCaseSkips :: IO ()
liveCaseSkips = do
    started <- newIORef False
    liveOrSkip (\_ -> writeIORef started True) [("HOME", "/home/someone")]
    liveOrSkip (\_ -> writeIORef started True) [(projectVar, "salmon-sandbox-123")]
    ran <- readIORef started
    assertBool "never started" (not ran)
    liveOrSkip (\_ -> writeIORef started True) both
    ranNow <- readIORef started
    assertBool "started when both are set" ranNow

-------------------------------------------------------------------------------
-- names and credentials

namesAccepted :: IO ()
namesAccepted = do
    let labelLike n = maybe False (\(c, _) -> c >= 'a' && c <= 'z') (Text.uncons n) && Text.all (\c -> (c >= 'a' && c <= 'z') || (c >= '0' && c <= '9') || c == '-') n
    assertEqual "stamp" 6 (Text.length names.rnStamp)
    assertBool "toy prefix: at most 27, a letter first" (Text.length names.rnToyPrefix <= 27 && labelLike names.rnToyPrefix)
    assertBool "the toy's account id fits 6..30" (let n = Text.length (names.rnToyPrefix <> "-sa") in n >= 6 && n <= 30)
    assertBool "the turnup's account id fits 6..30" (let n = Text.length (turnupAccountId names) in n >= 6 && n <= 30)
    assertBool "a service name is at most 49" (Text.length (turnupService names) <= 49 && labelLike (turnupService names))
    assertBool "the bucket fits 63" (Text.length (toyBucket settings names) <= 63)
    assertBool "the label value" (labelLike names.rnTurnup)
    assertBool "the families" (toyFamily `Text.isPrefixOf` names.rnToyPrefix && cloudrunFamily `Text.isPrefixOf` names.rnTurnup)

namesDiffer :: IO ()
namesDiffer = assertBool "differ" (runNamesAt 1766150000 /= runNamesAt 1766150001)

childEnv :: IO ()
childEnv = do
    let inherited =
            [ ("PATH", "/usr/bin")
            , ("HOME", "/home/someone")
            , ("CLOUDSDK_CORE_ACCOUNT", "someone@example.com")
            , ("CLOUDSDK_CONFIG", "/home/someone/.config/gcloud")
            , ("GOOGLE_APPLICATION_CREDENTIALS", "/home/someone/adc.json")
            , ("BOTO_CONFIG", "/home/someone/.boto")
            , (keyFileVar, keyPath)
            , (projectVar, "salmon-sandbox-123")
            ]
        env = childEnvironment settings "/tmp/run/gcloud-config" inherited
        value k = [v | (k', v) <- env, k' == k]
    assertEqual "PATH kept" ["/usr/bin"] (value "PATH")
    assertEqual "HOME kept" ["/home/someone"] (value "HOME")
    assertEqual "a gcloud of its own" ["/tmp/run/gcloud-config"] (value "CLOUDSDK_CONFIG")
    assertEqual "the project" ["salmon-sandbox-123"] (value "CLOUDSDK_CORE_PROJECT")
    assertEqual "no prompt" ["1"] (value "CLOUDSDK_CORE_DISABLE_PROMPTS")
    assertEqual "not the operator's account" [] (value "CLOUDSDK_CORE_ACCOUNT")
    assertEqual "no boto" [] (value "BOTO_CONFIG")
    assertEqual "the harness's own variables are not passed on" [] (value keyFileVar <> value projectVar)
    mapM_ (\k -> assertEqual k [keyPath] (value k)) credentialVariable
    assertEqual "the key's path is in exactly those" (sort credentialVariable) (sort [k | (k, v) <- env, keyPath `isInfixOf` v])
    assertEqual "each name once" (length env) (length (nub (map fst env)))

-- | Every argv this tier produces, labelled.
allArgv :: [(String, [String])]
allArgv =
    [("preflight", preflightArgs settings), ("decoy", decoyDeployArgs settings names)]
        <> [("inventory " <> show k, inventoryArgs settings k) | k <- [minBound .. maxBound]]
        <> [("cleanup " <> show i.itemKind, a) | i <- ownItems, Just a <- [cleanupArgs settings names i]]

salmonArgv :: [(String, [String])]
salmonArgv =
    [ ("toy config", toyConfigArgs settings names "/tmp/run/toy-work")
    , ("cloudrun config", cloudrunConfigArgs "/tmp/run/turnup.json")
    , ("up", passArgs "up")
    , ("down", passArgs "down")
    ]

keyInNoArgv :: IO ()
keyInNoArgv = do
    mapM_ (\(what, argv) -> assertBool what (not (any ("KEYPATHMARKER" `isInfixOf`) argv))) (allArgv <> salmonArgv)
    let doc = LChar8.unpack (Aeson.encode (turnupDocument settings names "/tmp/run/greeting.txt"))
    assertBool "nor in the turnup" (not ("KEYPATHMARKER" `isInfixOf` doc))
    assertBool "the turnup names the value's file, not the value" (not (Text.unpack (Text.strip greetingText) `isInfixOf` doc))

everyCallQuiet :: IO ()
everyCallQuiet = do
    assertBool "there are calls" (length allArgv > 8)
    mapM_ (\(what, argv) -> assertBool what ("--quiet" `elem` argv)) allArgv
    assertBool "passes report as JSON" ("--json" `elem` passArgs "up")

redaction :: IO ()
redaction = do
    let text = "ERROR: could not read " <> keyPath <> "; tried " <> keyPath
        out = redact settings text
    assertBool "gone" (not ("KEYPATHMARKER" `isInfixOf` out))
    assertBool "named" (("<" <> keyFileVar <> ">") `isInfixOf` out)
    assertEqual "nothing else touched" "nothing to see" (redact settings "nothing to see")

keyMode :: IO ()
keyMode = do
    assertEqual "0600" Nothing (keyModeProblem 0o100600)
    assertEqual "0400" Nothing (keyModeProblem 0o100400)
    mapM_ (\m -> assertBool (show m) (isJust (keyModeProblem m))) [0o100640, 0o100604, 0o100666, 0o100660]
    assertBool "names the variable, not the path" (maybe False (keyFileVar `isInfixOf`) (keyModeProblem 0o100644))

keyInside :: IO ()
keyInside = do
    assertBool "inside" (insideTree "/home/someone/code/salmon" "/home/someone/code/salmon/secrets/sa.json")
    assertBool "the root itself" (insideTree "/home/someone/code/salmon" "/home/someone/code/salmon")
    assertBool "a sibling with the same prefix is outside" (not (insideTree "/home/someone/code/salmon" "/home/someone/code/salmon-keys/sa.json"))
    assertBool "outside" (not (insideTree "/home/someone/code/salmon" "/home/someone/.keys/sa.json"))

{- | 'liveRun' itself, asked for with a key it must refuse: an absent file,
and one others may read. It stops in its prerequisites, before the first
child process (no gcloud, no binary is started: nothing here can reach
GCP), and its failure does not hold the path.
-}
refusedBeforeAnyCall :: IO ()
refusedBeforeAnyCall = do
    tmp <- getTemporaryDirectory
    dir <- createTempDirectory tmp "salmon-gcp-live-spec"
    let absent = dir </> "KEYPATHMARKER-absent.json"
        open = dir </> "KEYPATHMARKER-open.json"
    writeFile open "{}"
    setFileMode open 0o644
    let refused key = do
            r <- try (liveRun settings{sKeyFile = key, sLogDir = Just (dir </> "logs")})
            case r of
                Left (HUnitFailure _ why) -> pure why
                Right () -> assertFailure "ran" >> pure ""
    whyAbsent <- refused absent
    whyOpen <- refused open
    removeDirectoryRecursive dir
    assertBool whyAbsent ("names no file" `isInfixOf` whyAbsent)
    assertBool whyOpen ("group or others" `isInfixOf` whyOpen)
    mapM_ (\w -> assertBool w (not ("KEYPATHMARKER" `isInfixOf` w))) [whyAbsent, whyOpen]

-------------------------------------------------------------------------------
-- what the binaries are given

-- | Node kinds whose builtin has a check, among those the two graphs use.
checked :: [Text]
checked =
    [ "gcp-adc"
    , "gcp-service-enable"
    , "gcp-bucket"
    , "gcp-bucket-iam-binding"
    , "gcp-service-account"
    , "gcp-iam-binding"
    , "gcp-artifact-registry"
    , "gcp-secret"
    , "gcp-secret-version"
    , "gcp-cloudrun-service"
    ]

dagOf :: Op -> Dag.Dag Extension
dagOf = Dag.foldDag Dag.sameRepresentative . evalDeps

acts :: Dag.Dag Extension -> [Act Extension]
acts = Map.elems . Dag.dagNodes

shorthands :: Dag.Dag Extension -> [Text]
shorthands = nub . sort . map (.shorthand) . acts

enabledApis :: Dag.Dag Extension -> [Text]
enabledApis dag = [api | a <- acts dag, a.shorthand == "gcp-service-enable", Just api <- [Text.stripSuffix " API" =<< Text.stripPrefix "enables the " a.extension.help]]

toySpec :: IO GcpToy.Spec
toySpec = case Opt.execParserPure Opt.defaultPrefs (Opt.info parseRecord mempty) (drop 1 (toyConfigArgs settings names "/tmp/run/toy-work")) of
    Opt.Success seed -> (GcpToy.configure).gen seed
    other -> assertFailure ("the toy's parser refused the harness's arguments: " <> show (fmap (const ()) other)) >> fail "unreachable"

toyConfigures :: IO ()
toyConfigures = do
    spec <- toySpec
    assertEqual "the owner's project" settings.sProject spec.project
    assertEqual "neither created nor deleted" Nothing spec.createProjectUnder
    assertEqual "no billing link" Nothing spec.billingAccount
    assertEqual "tier 0" 0 spec.tier
    assertEqual "the run's prefix" names.rnToyPrefix spec.prefix
    assertEqual "the region" settings.sRegion spec.region
    assertEqual "no VM" True (isNothing spec.vmConfig && isNothing spec.lbConfig && isNothing spec.dnsZone && isNothing spec.alertEmail)

toyGraph :: IO ()
toyGraph = do
    spec <- toySpec
    let dag = dagOf ((GcpToy.program).run spec)
        helps = map (.extension.help) (acts dag)
        mentions t = any (t `Text.isInfixOf`) helps
    assertEqual "no conflict" 0 (length (Dag.dagConflicts dag))
    assertEqual ("every node kind is known: " <> show (shorthands dag)) [] (filter (`notElem` (checked <> toyCheckless)) (shorthands dag))
    mapM_ (\c -> assertBool ("the allowlist names a node of the graph: " <> show c) (c `elem` shorthands dag)) toyCheckless
    mapM_ (\(k, n) -> assertBool (show k <> " " <> Text.unpack n) (mentions (localName k n))) (toyExpected settings names)
  where
    localName ServiceAccounts n = Text.takeWhile (/= '@') n
    localName _ n = n

turnupOf :: IO Cloudrun.Turnup
turnupOf = case Cloudrun.parseTurnup (Aeson.encode (turnupDocument settings names "/tmp/run/greeting.txt")) of
    Left why -> assertFailure ("salmon-cloudrun's parser refused the harness's turnup: " <> why) >> fail "unreachable"
    Right t -> pure t

turnupReads :: IO ()
turnupReads = do
    t <- turnupOf
    assertEqual "nothing wrong" [] (Cloudrun.turnupProblems t)
    assertEqual "the run's name" names.rnTurnup t.turnupName
    assertEqual "one service" [turnupService names] (map (.svcName) t.turnupServices)
    assertEqual "one secret, from the file" [(turnupSecret names, Just "/tmp/run/greeting.txt")] [(m.msName, m.msSourceFile) | m <- t.turnupSecrets]
    assertEqual "no balancer" True (isNothing t.turnupLoadBalancer)
    case t.turnupServices of
        [svc] -> do
            assertEqual "the account it makes" (Cloudrun.CreateAccount (turnupAccountId names)) svc.svcAccount
            assertEqual "one instance at most" (Just 1) svc.svcMaxInstances
            assertEqual "nobody invited" Cloudrun.InvokerIam svc.svcInvoker
            assertEqual "the account's address" (turnupAccountEmail settings names) (Cloudrun.accountEmail t svc.svcAccount)
        _ -> assertFailure "one service"

turnupGraph :: IO ()
turnupGraph = do
    t <- turnupOf
    let dag = dagOf (Cloudrun.turnupOp t)
        kept kind = [a | a <- acts dag, a.shorthand == kind, Cloudrun.keptNote `elem` a.extension.notes]
    assertEqual "no conflict" 0 (length (Dag.dagConflicts dag))
    assertEqual ("every node kind is known: " <> show (shorthands dag)) [] (filter (`notElem` (checked <> cloudrunCheckless)) (shorthands dag))
    mapM_ (\c -> assertBool ("the allowlist names a node of the graph: " <> show c) (c `elem` shorthands dag)) cloudrunCheckless
    assertBool "the account is kept" (not (null (kept "gcp-service-account")))
    assertBool "the secret is kept" (not (null (kept "gcp-secret")))
    assertBool "the service is not" (null (kept "gcp-cloudrun-service"))

apisMatch :: IO ()
apisMatch = do
    spec <- toySpec
    t <- turnupOf
    let enabled = nub (sort (enabledApis (dagOf ((GcpToy.program).run spec)) <> enabledApis (dagOf (Cloudrun.turnupOp t))))
    assertBool "some" (length enabled >= 4)
    assertEqual "the guide's list" (sort requiredApis) (sort ("serviceusage.googleapis.com" : enabled))

preflightMissing :: IO ()
preflightMissing = do
    assertEqual "all there" [] (missingApis (unlines (map Text.unpack requiredApis <> ["compute.googleapis.com"])))
    assertEqual "two missing" ["run.googleapis.com", "secretmanager.googleapis.com"] (missingApis (unlines (map Text.unpack (filter (`notElem` ["run.googleapis.com", "secretmanager.googleapis.com"]) requiredApis))))
    assertEqual "nothing listed" requiredApis (missingApis "")

-------------------------------------------------------------------------------
-- reading a run

passRead :: IO ()
passRead = do
    spec <- toySpec
    let dag = dagOf ((GcpToy.program).run spec)
        byKind k = case [a | a <- acts dag, a.shorthand == k] of
            a : _ -> a
            [] -> error ("no node " <> show k)
        line :: UpDown.Report Extension -> String
        line = LChar8.unpack . Aeson.encode
        out =
            unlines
                [ line (UpDown.Skip (byKind "gcp-bucket"))
                , "CommandStart gcloud storage buckets create ..."
                , line (UpDown.Eval (byKind "gcloud"))
                , line (UpDown.Done (byKind "gcloud"))
                , line (UpDown.Eval (byKind "gcp-service-account"))
                , line (UpDown.Failed (byKind "gcp-service-account") (toException (userError "boom")))
                , line (UpDown.Blocked (byKind "gcp-toy"))
                , "{\"not\": \"a report\"}"
                ]
        r = readPass out
    assertEqual "skipped" ["gcp-bucket"] (map fst r.prSkipped)
    assertEqual "evaluated" ["gcloud", "gcp-service-account"] (map fst r.prEvaluated)
    assertEqual "failed" ["gcp-service-account"] (map fst r.prFailed)
    assertEqual "blocked" ["gcp-toy"] (map fst r.prBlocked)
    assertBool "help comes along" (all (not . Text.null . snd) (r.prSkipped <> r.prFailed))
    assertEqual "problems" 3 (length (passProblems "toy-up-1" (ExitFailure 1) r))
    assertEqual "a clean pass has none" [] (passProblems "toy-up-2" ExitSuccess (PassReport [("gcp-bucket", "")] [("gcloud", "")] [] []))

idleJudged :: IO ()
idleJudged = do
    let r = PassReport [("gcp-bucket", "b")] [("gcloud", "g"), ("gcp-toy", "t")] [] []
    assertEqual "only check-less nodes" [] (unexpectedReapplies toyCheckless r)
    let r' = r{prEvaluated = ("gcp-iam-binding", "grants x") : r.prEvaluated}
    assertEqual "a checked node re-applied" [("gcp-iam-binding", "grants x")] (unexpectedReapplies toyCheckless r')
    assertEqual "the turnup's root is check-less too" [] (unexpectedReapplies cloudrunCheckless (PassReport [] [("cloudrun-turnup", "")] [] []))

listingsRead :: IO ()
listingsRead = do
    let p k = parseInventory k . LChar8.pack
    assertEqual "an empty listing" (Right []) (p Buckets "[]")
    assertEqual
        "buckets"
        (Right ["salmon-sandbox-123-slt-abc123", "other"])
        (map (.itemName) <$> p Buckets "[{\"name\":\"salmon-sandbox-123-slt-abc123\",\"storage_url\":\"gs://salmon-sandbox-123-slt-abc123/\"},{\"storage_url\":\"gs://other/\"}]")
    assertEqual
        "accounts"
        (Right ["slt-abc123-sa@salmon-sandbox-123.iam.gserviceaccount.com"])
        (map (.itemName) <$> p ServiceAccounts "[{\"email\":\"slt-abc123-sa@salmon-sandbox-123.iam.gserviceaccount.com\",\"name\":\"projects/salmon-sandbox-123/serviceAccounts/x\"}]")
    assertEqual
        "repositories"
        (Right ["slt-abc123-repo"])
        (map (.itemName) <$> p Repositories "[{\"name\":\"projects/salmon-sandbox-123/locations/europe-west1/repositories/slt-abc123-repo\",\"format\":\"DOCKER\"}]")
    assertEqual
        "services, with their labels"
        (Right [("slc-abc123-hello", Map.fromList [("salmon-turnup", "slc-abc123"), ("cloud.googleapis.com/location", "europe-west1")])])
        (map (\i -> (i.itemName, i.itemLabels)) <$> p RunServices "[{\"apiVersion\":\"serving.knative.dev/v1\",\"kind\":\"Service\",\"metadata\":{\"name\":\"slc-abc123-hello\",\"labels\":{\"salmon-turnup\":\"slc-abc123\",\"cloud.googleapis.com/location\":\"europe-west1\"}}}]")
    assertEqual
        "secrets"
        (Right ["slc-abc123-greeting"])
        (map (.itemName) <$> p Secrets "[{\"name\":\"projects/123456789/secrets/slc-abc123-greeting\",\"replication\":{\"automatic\":{}}}]")
    assertBool "not JSON" (isLeft (p Secrets "ERROR: (gcloud) something"))
    assertBool "an entry without the field" (isLeft (p ServiceAccounts "[{\"name\":\"x\"}]"))
    assertBool "a service without metadata.name" (isLeft (p RunServices "[{\"metadata\":{}}]"))

-- | One of each kind, of this run.
ownItems :: [Item]
ownItems =
    [ Item Buckets (toyBucket settings names) Map.empty
    , Item ServiceAccounts (toyAccount settings names) Map.empty
    , Item Repositories (toyRepository names) Map.empty
    , Item RunServices (turnupService names) (Map.fromList [("salmon-turnup", names.rnTurnup)])
    , Item Secrets (turnupSecret names) Map.empty
    , Item ServiceAccounts (turnupAccountEmail settings names) Map.empty
    ]

foreignItems :: [Item]
foreignItems =
    [ Item Buckets "salmon-sandbox-123-data" Map.empty
    , Item Buckets "salmon-sandbox-123_cloudbuild" Map.empty
    , Item ServiceAccounts "deployer@salmon-sandbox-123.iam.gserviceaccount.com" Map.empty
    , Item ServiceAccounts "123456789-compute@developer.gserviceaccount.com" Map.empty
    , Item RunServices "frontend" (Map.fromList [("team", "web")])
    , Item Secrets "db-password" Map.empty
    , -- carries this run's stamp, but not as a prefix: not ours
      Item Secrets ("x-" <> names.rnTurnup) Map.empty
    ]

earlierItems :: [Item]
earlierItems =
    [ Item Buckets "salmon-sandbox-123-slt-000001" Map.empty
    , Item ServiceAccounts "slc-000001-run@salmon-sandbox-123.iam.gserviceaccount.com" Map.empty
    , Item RunServices "renamed" (Map.fromList [("salmon-turnup", "slc-000001")])
    ]

whose :: IO ()
whose = do
    mapM_ (\i -> assertEqual (show i) ThisRun (belonging settings names i)) ownItems
    mapM_ (\i -> assertEqual (show i) NotOurs (belonging settings names i)) foreignItems
    mapM_ (\i -> assertEqual (show i) EarlierRun (belonging settings names i)) earlierItems
    assertEqual "a service of another name carrying this run's label" ThisRun (belonging settings names (Item RunServices "moved" (Map.fromList [("salmon-turnup", names.rnTurnup)])))
    assertEqual "the decoy (no label, this run's name)" ThisRun (belonging settings names (Item RunServices (turnupService names) Map.empty))

cleanupScope :: IO ()
cleanupScope = do
    mapM_ (\i -> assertEqual (show i) Nothing (cleanupArgs settings names i)) (foreignItems <> earlierItems)
    let own = mapMaybe (cleanupArgs settings names) ownItems
    assertEqual "each of this run's" (length ownItems) (length own)
    mapM_ (\a -> assertBool (unwords a) ("--quiet" `elem` a && "delete" `elem` a && ("--project=" <> Text.unpack settings.sProject) `elem` a)) own
    assertBool "never the project" (not (any (\a -> take 2 a == ["projects", "delete"]) own))
    assertEqual
        "the bucket"
        (Just ["storage", "buckets", "delete", "gs://" <> Text.unpack (toyBucket settings names), "--project=salmon-sandbox-123", "--quiet"])
        (cleanupArgs settings names (Item Buckets (toyBucket settings names) Map.empty))

expectations :: IO ()
expectations = do
    assertEqual "all there" [] (absentFrom ownItems (toyExpected settings names <> turnupExpected settings names))
    assertEqual "the service gone, the kept ones there" [] (absentFrom (filter ((/= RunServices) . (.itemKind)) ownItems) (turnupKept settings names))
    assertEqual "a missing one is named" [(RunServices, turnupService names)] (absentFrom [] [(RunServices, turnupService names)])
    assertEqual "labelled" (Just (Just names.rnTurnup)) (serviceLabel names ownItems)
    assertEqual "the decoy" (Just Nothing) (serviceLabel names [Item RunServices (turnupService names) Map.empty])
    assertEqual "absent" Nothing (serviceLabel names foreignItems)

-------------------------------------------------------------------------------
-- Layer 4

liveOrSkip :: (Settings -> IO ()) -> [(String, String)] -> IO ()
liveOrSkip runIt env = case optIn env of
    Requested s -> runIt s
    other -> mapM_ (hPutStrLn stderr) (skipMessage other)

liveCase :: IO ()
liveCase = getEnvironment >>= liveOrSkip liveRun
