{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Layer 0: what the Cloud Run node makes of a deploy that failed, of one
still going, and of the secret volumes a deploy leaves behind.

One describe here is a real one, from a service of a user of the node, with
its names replaced ('realLeftovers'). gcloud's error texts were printed by
gcloud 596.0.2 against a stand-in for the API answering with Google's
documented error shapes. The status of a failed deploy is written from the
API's reference: none was captured.
-}
module Test.CloudRunRolloutSpec (tests) where

import Control.Exception (SomeException, throwIO, toException, try)
import Control.Monad (when)
import Data.Aeson (Value (..), decodeStrict, encode, object, (.=))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.ByteString (ByteString)
import qualified Data.ByteString.Lazy as LByteString
import Data.Foldable (toList)
import Data.IORef (modifyIORef', newIORef, readIORef, writeIORef)
import Data.List (isInfixOf, nub, sort)
import qualified Data.Map as Map
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import GHC.IO.Exception (ExitCode (..))
import System.Process (CmdSpec (..), cmdspec)
import Test.QuickCheck (Gen, choose, counterexample, cover, elements, forAll, ioProperty, listOf, listOf1, oneof, shuffle, sublistOf, vectorOf, (.&&.), (===))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)
import Test.Tasty.QuickCheck (testProperty)

import Salmon.Actions.UpDown (CheckResult (..))
import Salmon.Builtin.Nodes.Binary (CommandFailed (..), prepare)
import Salmon.Builtin.Nodes.Gcp.CloudRun (Rollout (..))
import qualified Salmon.Builtin.Nodes.Gcp.CloudRun as CloudRun
import qualified Salmon.Builtin.Nodes.Gcp.Core as Core

tests :: TestTree
tests =
    testGroup
        "CloudRun rollout, retry and volumes"
        [ testGroup "the last deploy" rolloutTests
        , testGroup "what is retried" retryTests
        , testGroup "secret volumes" volumeTests
        ]

-------------------------------------------------------------------------------
-- The last deploy

rolloutTests :: [TestTree]
rolloutTests =
    [ testCase "a deploy whose revision did not become ready is a Failure, with the reason and both revisions" $
        case verdict plainSvc (described failed) of
            Failure why -> mapM_ (\w -> assertBool (Text.unpack why) (w `Text.isInfixOf` why)) ["HealthCheckContainerError", "svc-00003-abc", "svc-00002-aaa"]
            other -> assertFailure (show other)
    , testCase "the message of the failure is not repeated" $
        case verdict plainSvc (described failed) of
            Failure why -> assertBool (Text.unpack why) (not ("hunter2" `Text.isInfixOf` why))
            other -> assertFailure (show other)
    , testCase "a first deploy that fails has no ready revision to name" $
        assertBool "" (isFailure (verdict plainSvc (described (status (Just 3) (ready "False" "ContainerMissing") (Just "svc-00001-aaa") Nothing))))
    , testCase "in progress, by the condition or by the generation, is Unknown" $ do
        assertEqual "Ready is Unknown" Unknown (verdict plainSvc (described (status (Just 3) (ready "Unknown" "Deploying") (Just "svc-00003-abc") (Just "svc-00002-aaa"))))
        assertEqual "not seen yet, over a success" Unknown (verdict plainSvc (described (status (Just 2) (ready "True" "") (Just "svc-00002-aaa") (Just "svc-00002-aaa"))))
        assertEqual "not seen yet, over a failure" Unknown (verdict plainSvc (described (status (Just 2) (ready "False" "RevisionFailed") (Just "svc-00002-bbb") (Just "svc-00001-aaa"))))
    , testCase "the newest revision being the ready one is a Success" $
        assertEqual "" Success (verdict plainSvc (described healthy))
    , testCase "Ready over an older revision is not" $
        assertBool "" (isFailure (verdict plainSvc (described (status (Just 3) (ready "True" "") (Just "svc-00003-abc") (Just "svc-00002-aaa")))))
    , testCase "a service without a status, or with one that does not say, is judged as before" $ do
        assertEqual "absent" Success (verdict plainSvc (without "status" (described healthy)))
        assertEqual "empty" Success (verdict plainSvc (described (object [])))
        assertEqual "null" Success (verdict plainSvc (described Null))
        assertEqual "a ready revision only" Success (verdict plainSvc (described (object ["latestReadyRevisionName" .= ("svc-00001" :: Text)])))
        assertEqual "no conditions, and the newest is not ready" Unknown (verdict plainSvc (described (status (Just 3) [] (Just "svc-00003-abc") (Just "svc-00002-aaa"))))
    , testCase "a service pinned to an older revision is not a failure" $
        assertEqual "" Success (verdict plainSvc (described (insert "traffic" (toJSONList' [object ["revisionName" .= ("svc-00001-old" :: Text), "percent" .= (100 :: Int)]]) healthy)))
    , testCase "a difference from the declaration is a Failure even while a deploy is going" $
        assertBool "" (isFailure (verdict plainSvc{CloudRun.crsImage = "img:2"} (described (status (Just 3) (ready "Unknown" "") (Just "svc-00003-abc") (Just "svc-00002-aaa")))))
    , testCase "the ownership label comes first" $
        case verdict plainSvc{CloudRun.crsOptions = CloudRun.defaultCloudRunOptions{CloudRun.croOwner = Just (CloudRun.OwnerLabel "k" "v")}} (described failed) of
            Failure why -> assertBool (Text.unpack why) ("without the label" `Text.isInfixOf` why)
            other -> assertFailure (show other)
    , testProperty "Success only when nothing says otherwise: seen, Ready, and newest = ready" $
        forAll genStatus $ \st ->
            let v = verdict plainSvc (described st)
                seen = maybe True (== Number 3) (field "observedGeneration" st)
                cond = readyStatus st
                names = [n | k <- ["latestCreatedRevisionName", "latestReadyRevisionName"], Just (String n) <- [field k st]]
                same = length (nub names) <= 1
                expected
                    | not seen = "unknown"
                    | cond == Just "False" = "failure"
                    | cond == Just "Unknown" = "unknown"
                    | cond == Just "True" = if same then "success" else "failure"
                    | otherwise = if same then "success" else "unknown" :: String
             in cover 5 (expected == "success") "success" . cover 5 (expected == "unknown") "unknown" . cover 5 (expected == "failure") "failure" $
                    kind v === expected
    , testProperty "whatever is missing from a healthy service's status, it is no Failure" $
        forAll (sublistOf (fieldsOf healthy)) $ \kept ->
            verdict plainSvc (described (Object (KeyMap.fromList kept))) === Success
    , testProperty "the reason is shown when it is one word, and the message never is" $
        forAll ((,) <$> genText <*> genText) $ \(reason, message) ->
            let marked = "<" <> message <> ">"
                st = status (Just 3) [object ["type" .= ("Ready" :: Text), "status" .= ("False" :: Text), "reason" .= reason, "message" .= marked]] (Just "svc-00003-abc") (Just "svc-00002-aaa")
                word = not (Text.null reason) && Text.all (`elem` (['a' .. 'z'] <> ['A' .. 'Z'] <> ['0' .. '9'])) reason && Text.length reason <= 64
             in cover 20 word "one word" . cover 20 (not word) "not one word" $ case verdict plainSvc (described st) of
                    Failure why ->
                        counterexample (Text.unpack why) $
                            (marked `Text.isInfixOf` why, ("(" <> reason <> ")") `Text.isInfixOf` why, "(no reason given)" `Text.isInfixOf` why) === (False, word, not word)
                    other -> counterexample (show other) False
    , testProperty "where the traffic goes changes no verdict" $
        forAll ((,) <$> genStatus <*> listOf genTarget) $ \(st, targets) ->
            verdict plainSvc (described (insert "traffic" (toJSONList' targets) st)) === verdict plainSvc (described st)
    ]
  where
    genTarget = (\n p -> object ["revisionName" .= n, "percent" .= p]) <$> genRevision <*> choose (0, 100 :: Int)

kind :: CheckResult -> String
kind = \r -> case r of
    Success -> "success"
    Failure _ -> "failure"
    Unknown -> "unknown"
    other -> show other

isFailure :: CheckResult -> Bool
isFailure = (== "failure") . kind

-- | A status with any of its parts missing; the service's generation is 3.
genStatus :: Gen Value
genStatus = do
    observed <- elements [Nothing, Just 3, Just 3, Just 3, Just 2]
    cond <- oneof [pure [], (\s -> ready s "Some") <$> elements ["True", "False", "Unknown"]]
    status observed cond <$> maybeRevision <*> maybeRevision
  where
    maybeRevision = oneof [pure Nothing, Just <$> genRevision, Just <$> genRevision]

genRevision :: Gen Text
genRevision = elements ["svc-00002-aaa", "svc-00003-abc"]

-- | Words, and texts that are not one.
genText :: Gen Text
genText =
    oneof
        [ Text.pack <$> listOf1 (elements (['a' .. 'z'] <> ['A' .. 'Z'] <> ['0' .. '9']))
        , Text.pack <$> listOf (elements "ab Z0-_./=\"'\233\n")
        , Text.pack <$> vectorOf 65 (elements ['a' .. 'z'])
        ]

-------------------------------------------------------------------------------
-- What is retried

retryTests :: [TestTree]
retryTests =
    [ testCase "gcloud's words for an API not usable yet" $ do
        assertBool "disabled, by a deploy" (CloudRun.apiNotReady disabledText)
        assertBool "disabled, by a listing" (CloudRun.apiNotReady listingDisabledText)
        assertBool "denied" (CloudRun.apiNotReady deniedText)
        assertBool "wrapped" (CloudRun.apiNotReady "API [run.googleapis.com] not enabled on\n project [p]. Would you like to enable and retry?")
    , testCase "anything else is not" $
        mapM_
            (\t -> assertBool (show t) (not (CloudRun.apiNotReady t)))
            [ ""
            , failedText
            , imageText
            , "ERROR: (gcloud.run.deploy) Revision 'svc-00003-abc' is not ready and cannot serve traffic. Permission 'run.x' denied (or it may not exist)."
            , "ERROR: (gcloud.run.deploy) PERMISSION_DENIED: Permission 'artifactregistry.repositories.downloadArtifacts' denied on resource (or it may not exist)."
            , "ERROR: Permission 'run.services.get' denied. Permission 'secretmanager.versions.access' denied on resource (or it may not exist)."
            , "ERROR: Secret Manager API has not been used in project 1 before or it is disabled. Enable it by visiting https://console.developers.google.com/apis/api/secretmanager.googleapis.com/overview?project=1 then retry."
            ]
    , testCase "a revision that cannot start is deployed once" $ do
        (n, outcome) <- attempts 6 (repeat (Just failedText))
        assertEqual "deploys" 1 n
        assertBool "and the failure is the deploy's" (either (("cannot serve traffic" `isInfixOf`) . show) (const False) outcome)
    , testCase "an API enabled a moment ago is tried again, up to the limit" $ do
        (n, outcome) <- attempts 6 [Just disabledText, Just deniedText, Nothing]
        assertEqual "deploys" 3 n
        assertBool "done" (either (const False) (const True) outcome)
        (m, _) <- attempts 6 (repeat (Just disabledText))
        assertEqual "deploys" 6 m
    , testCase "so is the question whose the service is, which comes first" $ do
        asked <- newIORef (0 :: Int)
        deploys <- newIORef (0 :: Int)
        CloudRun.deployingWith 6 0 (modifyIORef' asked (+ 1) >> readIORef asked >>= \n -> when (n < 3) (throwIO (CloudRun.ApiNotReady "not yet"))) (pure []) plainSvc (const (modifyIORef' deploys (+ 1)))
        assertEqual "asked" 3 =<< readIORef asked
        assertEqual "deployed" 1 =<< readIORef deploys
    , testCase "somebody else's service is refused once, and not deployed over" $ do
        asked <- newIORef (0 :: Int)
        deploys <- newIORef (0 :: Int)
        r <- try (CloudRun.deployingWith 6 0 (modifyIORef' asked (+ 1) >> throwIO (userError "somebody else's")) (pure []) plainSvc (const (modifyIORef' deploys (+ 1)))) :: IO (Either SomeException ())
        assertBool "refused" (either (const True) (const False) r)
        assertEqual "asked" 1 =<< readIORef asked
        assertEqual "deployed" 0 =<< readIORef deploys
    , testCase "an exception that is not gcloud's is not retried" $
        assertBool "" (not (CloudRun.worthRetrying (toException (userError "x"))))
    , testProperty "the deploys stop at the first success, the first other failure, or the limit" $
        forAll ((,) <$> choose (1, 8) <*> listOf (elements [Just disabledText, Just disabledText, Just deniedText, Just failedText, Just imageText, Nothing])) $ \(limit, script) ->
            let answers = script <> [Nothing]
                retried = takeWhile (`elem` [Just disabledText, Just deniedText]) answers
             in ioProperty ((=== min limit (length retried + 1)) . fst <$> attempts limit answers)
    , testProperty "retryingWhen (const True) is retryingIO" $
        forAll ((,) <$> choose (1, 6) <*> choose (0, 8)) $ \(limit, failures) -> ioProperty $ do
            let count f = do
                    n <- newIORef (0 :: Int)
                    _ <- try (f (modifyIORef' n (+ 1) >> readIORef n >>= \k -> when (k <= failures) (throwIO (userError "no")))) :: IO (Either SomeException ())
                    readIORef n
            a <- count (Core.retryingIO limit 0)
            b <- count (Core.retryingWhen (const True) limit 0)
            pure ((a, b) === (min limit (failures + 1), a))
    ]

-- | How many deploys are made when gcloud answers these, and the outcome.
attempts :: Int -> [Maybe ByteString] -> IO (Int, Either SomeException ())
attempts limit script = do
    n <- newIORef 0
    left <- newIORef script
    outcome <- try $ CloudRun.deployingWith limit 0 (pure ()) (pure []) plainSvc $ \cmd -> do
        modifyIORef' n (+ 1)
        answers <- readIORef left
        writeIORef left (drop 1 answers)
        case answers of
            (Just err : _) -> throwIO (CommandFailed (prepare CloudRun.cloudRunCommand cmd) 1 "" err)
            _ -> pure ()
    (,) <$> readIORef n <*> pure outcome

disabledText, listingDisabledText, deniedText, failedText, imageText :: ByteString
disabledText = "ERROR: (gcloud.run.deploy) PERMISSION_DENIED: Cloud Run Admin API has not been used in project 123 before or it is disabled. Enable it by visiting https://console.developers.google.com/apis/api/run.googleapis.com/overview?project=123 then retry. If you enabled this API recently, wait a few minutes for the action to propagate to our systems and retry.\n- '@type': type.googleapis.com/google.rpc.ErrorInfo\n  domain: googleapis.com\n  metadata:\n    consumer: projects/123\n    service: run.googleapis.com\n  reason: SERVICE_DISABLED\n"
listingDisabledText = "ERROR: (gcloud.run.services.list) [None] does not have permission to access namespaces instance [p] (or it may not exist): Cloud Run Admin API has not been used in project 123 before or it is disabled. Enable it by visiting https://console.developers.google.com/apis/api/run.googleapis.com/overview?project=123 then retry. If you enabled this API recently, wait a few minutes for the action to propagate to our systems and retry.\n"
deniedText = "ERROR: (gcloud.run.deploy) PERMISSION_DENIED: Permission 'run.services.get' denied on resource 'namespaces/p/services/svc' (or it may not exist).\n"
failedText = "Deploying container to Cloud Run service [svc] in project [p] region [europe-west1]\nDeploying...\nCreating Revision.....failed\nDeployment failed\nERROR: (gcloud.run.deploy) Revision 'svc-00003-abc' is not ready and cannot serve traffic. The user-provided container failed to start and listen on the port defined provided by the PORT=8080 environment variable within the allocated timeout. Logs for this revision might contain more information.\n"
imageText = "Deploying container to Cloud Run service [svc] in project [p] region [europe-west1]\nDeploying...\nfailed\nDeployment failed\nERROR: (gcloud.run.deploy) PERMISSION_DENIED: Google Cloud Run Service Agent must have permission to read the image, r/i:1.\n"

-------------------------------------------------------------------------------
-- Secret volumes

volumeTests :: [TestTree]
volumeTests =
    [ testCase "a real answer: four volumes that nothing mounts, four that are mounted, and a deploy that went well" $ do
        assertEqual "leftovers" ["secret-a-voh-tiv", "secret-b-suf-vew", "secret-c-gub-fef", "secret-d-laf-wab"] (CloudRun.unmountedSecretVolumes realLeftovers)
        assertEqual "mounts" ["/secrets/a", "/secrets/b", "/secrets/c", "/secrets/d"] (CloudRun.secretMountPaths realLeftovers)
        assertEqual "" RolloutDone (CloudRun.interpretRollout realLeftovers)
    , testCase "the check names them, when the next deploy removes them" $ do
        let svcDescribed = service [hand, orphan, mounted] [container [] [("/secrets/a", "a-new"), ("/data", "hand")]]
        case verdict withSecrets svcDescribed of
            Failure why -> assertBool (Text.unpack why) ("a-old" `Text.isInfixOf` why && not ("a-new" `Text.isInfixOf` why) && not ("hand" `Text.isInfixOf` why))
            other -> assertFailure (show other)
        assertEqual "a declaration without secrets does not ask for a deploy that would change nothing" Success (verdict plainSvc svcDescribed)
    , testCase "while a deploy is going, they are not judged" $
        assertEqual "" Unknown (verdict withSecrets (insert "status" (status (Just 3) (ready "Unknown" "") Nothing Nothing) (service [orphan] [container [] []])))
    , testCase "of several containers, the mounts of the one with a port" $ do
        let side = container [] [("/s", "a-old")]
            web = container ["ports" .= [object ["containerPort" .= (8080 :: Int)]]] [("/secrets/a", "a-new")]
        assertEqual "" ["/secrets/a"] (CloudRun.secretMountPaths (service [orphan, mounted] [side, web]))
        assertEqual "none has one" [] (CloudRun.secretMountPaths (service [orphan, mounted] [side, side]))
        assertEqual "a sidecar's volume is mounted" [] (CloudRun.unmountedSecretVolumes (service [orphan, mounted] [side, web]))
    , testProperty "the argv is the same deploy, plus the mounts taken off when there are some" $
        forAll (listOf (elements ["/secrets/a", "/secrets/b", "/x"])) $ \paths -> ioProperty $ do
            seen <- newIORef []
            CloudRun.deployingWith 1 0 (pure ()) (pure paths) withSecrets (\c -> modifyIORef' seen (c :))
            cmds <- readIORef seen
            let plainArgs = argv (CloudRun.RunDeploy withSecrets)
                extra = if null paths then [] else ["--remove-volume-mount", Text.unpack (Text.intercalate "," paths)]
            pure (map (sort . argv) cmds === [sort (plainArgs <> extra)])
    , testProperty "after a deploy no secret volume is left unmounted, and nothing else is lost" $
        forAll genVolumes $ \before -> ioProperty $ do
            after <- newIORef before
            CloudRun.deployingWith 1 0 (pure ()) (pure (CloudRun.secretMountPaths before)) withSecrets (modifyIORef' after . gcloudDeploy)
            v <- readIORef after
            pure $
                cover 30 (not (null (CloudRun.unmountedSecretVolumes before))) "had leftovers" . counterexample (show v) $
                    CloudRun.unmountedSecretVolumes v === []
                        .&&. verdict withSecrets v === Success
                        .&&. byHand v === byHand before
    , testProperty "without the mounts taken off, gcloud leaves the volumes it replaced (the model has the bug)" $
        forAll genVolumes $ \before ->
            sort (CloudRun.unmountedSecretVolumes (gcloudDeploy (CloudRun.RunDeploy withSecrets) before)) === sort (nub (mountedSecrets before))
    ]
  where
    argv c = case cmdspec (prepare CloudRun.cloudRunCommand c) of
        RawCommand _ args -> args
        ShellCommand s -> [s]
    orphan = secretVolume "a-old"
    mounted = secretVolume "a-new"
    hand = object ["name" .= ("hand" :: Text), "emptyDir" .= object []]

secretVolume :: Text -> Value
secretVolume n = object ["name" .= n, "secret" .= object ["secretName" .= ("a" :: Text)]]

{- | gcloud 596.0.2's deploy of 'withSecrets' over a one-container service, as
far as volumes go: @RemoveVolumeMountChange@, then @SecretVolumeChanges.Adjust@,
where the container without a name counts as another container, so what it
mounted before is spared. Checked against that gcloud, by hand: see the notes.
-}
gcloudDeploy :: CloudRun.CloudRunCommand -> Value -> Value
gcloudDeploy cmd v = service (filter keep (volumesOf v) <> [secretVolume "a-fresh"]) [container [] (others <> [("/secrets/a", "a-fresh")])]
  where
    off = case cmd of
        CloudRun.RunDeployRemounting _ paths -> paths
        _ -> []
    mounts = filter ((`notElem` off) . fst) (mountsOf v)
    isSecret n = n `elem` [m | vol <- volumesOf v, Just (String m) <- [field "name" vol], Just _ <- [field "secret" vol]]
    others = [m | m@(_, n) <- mounts, not (isSecret n)]
    spared = map snd mounts
    keep vol = case (field "name" vol, field "secret" vol) of
        (Just (String n), Just _) -> n `elem` spared
        _ -> True

mountsOf :: Value -> [(Text, Text)]
mountsOf v = [(p, n) | c <- items "containers" (templateSpec v), m <- items "volumeMounts" c, Just (String p) <- [field "mountPath" m], Just (String n) <- [field "name" m]]

volumesOf :: Value -> [Value]
volumesOf = items "volumes" . templateSpec

mountedSecrets :: Value -> [Text]
mountedSecrets v = [n | (_, n) <- mountsOf v, vol <- volumesOf v, field "name" vol == Just (String n), Just _ <- [field "secret" vol]]

-- | The volumes that hold no secret, and where they are mounted.
byHand :: Value -> ([Value], [(Text, Text)])
byHand v = ([vol | vol <- volumesOf v, Nothing <- [field "secret" vol]], [m | m@(_, n) <- mountsOf v, n `notElem` mountedSecrets v])

-- | One container; some volumes hold a secret, some do not; some are mounted.
genVolumes :: Gen Value
genVolumes = do
    secrets <- sublistOf ["s1", "s2", "s3", "s4"]
    hands <- sublistOf ["h1", "h2"]
    order <- shuffle (map secretVolume secrets <> [object ["name" .= n, "emptyDir" .= object []] | n <- hands])
    used <- sublistOf (secrets <> hands)
    pure (service order [container [] [("/m/" <> n, n) | n <- used]])

-------------------------------------------------------------------------------
-- Describes

plainSvc, withSecrets :: CloudRun.CloudRunService
plainSvc =
    CloudRun.CloudRunService
        { CloudRun.crsName = "svc"
        , CloudRun.crsProject = Core.Project "p"
        , CloudRun.crsRegion = Core.Region "europe-west1"
        , CloudRun.crsImage = "img:1"
        , CloudRun.crsEnv = Map.empty
        , CloudRun.crsServiceAccount = "sa@example.com"
        , CloudRun.crsIngress = CloudRun.All
        , CloudRun.crsMaxInstances = Nothing
        , CloudRun.crsOptions = CloudRun.defaultCloudRunOptions
        }
withSecrets = plainSvc{CloudRun.crsOptions = CloudRun.defaultCloudRunOptions{CloudRun.croSecrets = [CloudRun.SecretFile "/secrets/a/value" "a" "2"]}}

verdict :: CloudRun.CloudRunService -> Value -> CheckResult
verdict svc = CloudRun.interpretServiceDescribe svc ExitSuccess . Text.decodeUtf8 . LByteString.toStrict . encode

container :: [(Key.Key, Value)] -> [(Text, Text)] -> Value
container more mounts = object (["image" .= ("img:1" :: Text), "volumeMounts" .= [object ["mountPath" .= p, "name" .= n] | (p, n) <- mounts]] <> more)

service :: [Value] -> [Value] -> Value
service volumes containers =
    object
        [ "metadata" .= object ["name" .= ("svc" :: Text), "generation" .= (3 :: Int)]
        , "spec" .= object ["template" .= object ["spec" .= object ["containers" .= containers, "volumes" .= volumes, "serviceAccountName" .= ("sa@example.com" :: Text)]]]
        , "status" .= healthy
        ]

-- | The declared service, with this status.
described :: Value -> Value
described st = insert "status" st (service [] [container [] []])

status :: Maybe Int -> [Value] -> Maybe Text -> Maybe Text -> Value
status observed conditions created latest =
    object $
        maybe [] (\n -> ["observedGeneration" .= n]) observed
            <> ["conditions" .= conditions | not (null conditions)]
            <> maybe [] (\n -> ["latestCreatedRevisionName" .= n]) created
            <> maybe [] (\n -> ["latestReadyRevisionName" .= n]) latest

ready :: Text -> Text -> [Value]
ready s reason =
    [ object ["type" .= ("ConfigurationsReady" :: Text), "status" .= s]
    , object ["type" .= ("Ready" :: Text), "status" .= s, "reason" .= reason, "message" .= ("Revision 'svc-00003-abc' is not ready: --password=hunter2" :: Text)]
    ]

healthy, failed :: Value
healthy = status (Just 3) (ready "True" "") (Just "svc-00003-abc") (Just "svc-00003-abc")
failed = status (Just 3) (ready "False" "HealthCheckContainerError") (Just "svc-00003-abc") (Just "svc-00002-aaa")

readyStatus :: Value -> Maybe Text
readyStatus st = case [s | c <- items "conditions" st, field "type" c == Just (String "Ready"), Just (String s) <- [field "status" c]] of
    (s : _) -> Just s
    [] -> Nothing

field :: Text -> Value -> Maybe Value
field k (Object o) = KeyMap.lookup (Key.fromText k) o
field _ _ = Nothing

items :: Text -> Value -> [Value]
items k v = case field k v of
    Just (Array xs) -> toList xs
    _ -> []

templateSpec :: Value -> Value
templateSpec v = maybe Null id (field "spec" v >>= field "template" >>= field "spec")

fieldsOf :: Value -> [(Key.Key, Value)]
fieldsOf (Object o) = KeyMap.toList o
fieldsOf _ = []

insert :: Text -> Value -> Value -> Value
insert k x (Object o) = Object (KeyMap.insert (Key.fromText k) x o)
insert _ _ v = v

without :: Text -> Value -> Value
without k (Object o) = Object (KeyMap.delete (Key.fromText k) o)
without _ v = v

toJSONList' :: [Value] -> Value
toJSONList' xs = maybe Null id (field "x" (object ["x" .= xs]))

-- | A real describe after a deploy that changed two of four secrets' versions; names replaced.
realLeftovers :: Value
realLeftovers = maybe (error "the fixture does not read") id (decodeStrict (Text.encodeUtf8 realText))

realText :: Text
realText =
    Text.concat
        [ "{\"metadata\":{\"name\":\"svc\",\"generation\":2},\"spec\":{\"template\":{\"spec\":{\"containers\":[{\"volumeMounts\":[{\"mountPath\":\"/secrets/a\",\"na"
        , "me\":\"secret-a-vuw-foc\"},{\"mountPath\":\"/secrets/b\",\"name\":\"secret-b-zap-sad\"},{\"mountPath\":\"/secrets/c\",\"name\":\"secret-c-yel-teh\"},"
        , "{\"mountPath\":\"/secrets/d\",\"name\":\"secret-d-doh-gex\"}]}],\"volumes\":[{\"name\":\"secret-a-voh-tiv\",\"secret\":{\"items\":[{\"key\":\"latest\",\""
        , "path\":\"value\"}],\"secretName\":\"secret-a\"}},{\"name\":\"secret-b-suf-vew\",\"secret\":{\"items\":[{\"key\":\"latest\",\"path\":\"value\"}],\"secretNa"
        , "me\":\"secret-b\"}},{\"name\":\"secret-c-gub-fef\",\"secret\":{\"items\":[{\"key\":\"latest\",\"path\":\"value\"}],\"secretName\":\"secret-c\"}},{\"name\":"
        , "\"secret-d-laf-wab\",\"secret\":{\"items\":[{\"key\":\"latest\",\"path\":\"value\"}],\"secretName\":\"secret-d\"}},{\"name\":\"secret-a-vuw-foc\",\"secre"
        , "t\":{\"items\":[{\"key\":\"latest\",\"path\":\"value\"}],\"secretName\":\"secret-a\"}},{\"name\":\"secret-b-zap-sad\",\"secret\":{\"items\":[{\"key\":\"late"
        , "st\",\"path\":\"value\"}],\"secretName\":\"secret-b\"}},{\"name\":\"secret-c-yel-teh\",\"secret\":{\"items\":[{\"key\":\"1\",\"path\":\"value\"}],\"secretNa"
        , "me\":\"secret-c\"}},{\"name\":\"secret-d-doh-gex\",\"secret\":{\"items\":[{\"key\":\"1\",\"path\":\"value\"}],\"secretName\":\"secret-d\"}}]}}},\"status\":"
        , "{\"observedGeneration\":2,\"latestCreatedRevisionName\":\"svc-00002-aaa\",\"latestReadyRevisionName\":\"svc-00002-aaa\",\"traffic\":[{\"latestR"
        , "evision\":true,\"percent\":100,\"revisionName\":\"svc-00002-aaa\"}],\"conditions\":[{\"lastTransitionTime\":\"2026-01-01T10:16:29.048209Z\",\"st"
        , "atus\":\"True\",\"type\":\"Ready\"},{\"lastTransitionTime\":\"2026-01-01T10:16:24.809479Z\",\"status\":\"True\",\"type\":\"ConfigurationsReady\"},{\"l"
        , "astTransitionTime\":\"2026-01-01T10:16:29.017626Z\",\"status\":\"True\",\"type\":\"RoutesReady\"}]}}"
        ]
