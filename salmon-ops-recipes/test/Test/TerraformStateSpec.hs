{- | Layer 0 coverage for "SreBox.TerraformState" (feature 58d0431b, step 1
of @specs/terraform-integration.md@): parsing a captured
@terraform output -json@ into typed values. No @terraform@ is run: the
documents are fixtures written here, in the shape @terraform output -json@
prints (an object of @{sensitive, type, value}@). The live variant
('LiveWorkdir', step 3) is run against a stub @terraform@ shell script
written by the test, not a real one.
-}
module Test.TerraformStateSpec (tests) where

import Data.Aeson (Value (..), (.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Lazy as LazyByteString
import Control.Concurrent (threadDelay)
import Data.Either (isLeft)
import qualified Data.List as List
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import System.Directory (getPermissions, setOwnerExecutable, setPermissions)
import System.Environment (lookupEnv)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.QuickCheck (Gen, Property, choose, counterexample, elements, forAll, ioProperty, listOf, oneof, sized, vectorOf, (.&&.), (===))
import qualified Test.QuickCheck as QC
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)
import Test.Tasty.QuickCheck (testProperty)

import SreBox.TerraformState

tests :: TestTree
tests =
    testGroup
        "SreBox.TerraformState"
        [ testGroup "a captured fixture" fixtureCases
        , testGroup "malformed documents" malformedCases
        , testGroup "properties" properties
        , testGroup "a live root (stub terraform)" liveCases
        , testGroup "a live root: properties" liveProperties
        ]

-- * The fixture

fixturePassword :: Text
fixturePassword = "FIXTURE-pw-9f2c1"

fixtureToken :: Text
fixtureToken = "FIXTURE-tok-77ab0"

fixture :: ByteString.ByteString
fixture =
    Text.encodeUtf8 $
        Text.unlines
            [ "{"
            , "  \"db_password\": {\"sensitive\": true, \"type\": \"string\", \"value\": \"" <> fixturePassword <> "\"},"
            , "  \"api\": {\"sensitive\": true, \"type\": [\"object\", {\"token\": \"string\"}], \"value\": {\"token\": \"" <> fixtureToken <> "\"}},"
            , "  \"dns_zone_id\": {\"sensitive\": false, \"type\": \"string\", \"value\": \"zone-1234\"},"
            , "  \"vm_a_address\": {\"sensitive\": false, \"type\": \"string\", \"value\": \"10.0.0.4\"},"
            , "  \"vm_b_address\": {\"sensitive\": false, \"type\": \"string\", \"value\": \"10.0.0.5\"},"
            , "  \"machine_ips\": {\"sensitive\": false, \"type\": [\"list\", \"string\"], \"value\": [\"10.0.0.4\", \"10.0.0.5\"]},"
            , "  \"replicas\": {\"sensitive\": false, \"type\": \"number\", \"value\": 2}"
            , "}"
            ]

fixtureHandle :: OutputsHandle
fixtureHandle = capturedOutputs "infra/prod/tf-outputs.json"

parsedFixture :: Outputs
parsedFixture = either (error . Text.unpack . renderReadError) id (parseOutputs fixtureHandle fixture)

publicTextOf :: Outputs -> Text
publicTextOf = Text.pack . show

fixtureCases :: [TestTree]
fixtureCases =
    [ testCase "plain outputs decode to their types" $ do
        assertEqual "a string" (Right ("zone-1234" :: Text)) (output "dns_zone_id" parsedFixture)
        assertEqual "a list" (Right ["10.0.0.4", "10.0.0.5" :: Text]) (output "machine_ips" parsedFixture)
        assertEqual "a number" (Right (2 :: Int)) (output "replicas" parsedFixture)
    , testCase "names and sensitive names are listed, Terraform's" $ do
        assertEqual "all" ["api", "db_password", "dns_zone_id", "machine_ips", "replicas", "vm_a_address", "vm_b_address"] (outputNames parsedFixture)
        assertEqual "sensitive" ["api", "db_password"] (sensitiveNames parsedFixture)
    , testCase "a missing output is an error naming it and the root" $
        assertEqual
            ""
            (Left "terraform outputs captured in infra/prod/tf-outputs.json: no output \"machine_ab_0_ip\"")
            (either (Left . renderReadError) (const (Right ())) (output @Text "machine_ab_0_ip" parsedFixture))
    , testCase "salmon's names map to Terraform's" $ do
        let renamed = parsedWith (renaming [("machine_ab_0_ip", "vm_a_address"), ("machine_ab_1_ip", "vm_b_address")] fixtureHandle)
        assertEqual "first" (Right ("10.0.0.4" :: Text)) (output "machine_ab_0_ip" renamed)
        assertEqual "second" (Right ("10.0.0.5" :: Text)) (output "machine_ab_1_ip" renamed)
        assertEqual "an unmapped name is asked as is" (Right ("zone-1234" :: Text)) (output "dns_zone_id" renamed)
    , testCase "a mapped name that is missing names both" $ do
        let renamed = parsedWith (renaming [("machine_ab_0_ip", "vm_c_address")] fixtureHandle)
        assertEqual
            ""
            (Left "terraform outputs captured in infra/prod/tf-outputs.json: no output \"vm_c_address\" (asked for as \"machine_ab_0_ip\")")
            (either (Left . renderReadError) (const (Right ())) (output @Text "machine_ab_0_ip" renamed))
    , testCase "renaming: the last pair for a name wins" $ do
        let h = renaming [("x", "vm_a_address"), ("x", "vm_b_address")] fixtureHandle
        assertEqual "" (Right ("10.0.0.5" :: Text)) (output "x" (parsedWith h))
    , testCase "a plain output of another type says so, with the decoder's reason" $
        case output @Int "dns_zone_id" parsedFixture of
            Left (WrongType _ "dns_zone_id" "dns_zone_id" (Just _)) -> pure ()
            other -> assertFailure ("unexpected: " <> show other)
    , testCase "output refuses a sensitive output, without its value" $
        case output @Text "db_password" parsedFixture of
            Left e@(SensitiveRefused _ "db_password" "db_password") ->
                assertBool "no value in the error" (not (fixturePassword `Text.isInfixOf` renderReadError e))
            other -> assertFailure ("unexpected: " <> show other)
    , testCase "the parsed document does not hold a sensitive value" $ do
        let t = publicTextOf parsedFixture
        assertBool "no password" (not (fixturePassword `Text.isInfixOf` t))
        assertBool "no token" (not (fixtureToken `Text.isInfixOf` t))
    , testCase "sensitiveOutput is a reference; readSensitive reads the file at up time" $
        withSystemTempDirectory "salmon-tf" $ \dir -> do
            let path = dir </> "tf-outputs.json"
            ByteString.writeFile path fixture
            Right outs <- readOutputs (renaming [("pg_password", "db_password")] (capturedOutputs path))
            ref <- either (assertFailure . show) pure (sensitiveOutput "pg_password" outs)
            assertEqual "the reference" (SensitiveOutput (CapturedOutputs path) "pg_password" "db_password") ref
            let refJson = Text.decodeUtf8 (LazyByteString.toStrict (Aeson.encode ref))
            assertBool "no value in the reference's JSON" (not (fixturePassword `Text.isInfixOf` refJson))
            secret <- readSensitive @Text ref
            case secret of
                Right s -> do
                    assertEqual "the value" fixturePassword (revealSecret s)
                    assertBool "Show hides it" (not (fixturePassword `Text.isInfixOf` Text.pack (show s)))
                Left e -> assertFailure (show e)
            apiRef <- either (assertFailure . show) pure (sensitiveOutput "api" outs)
            api <- readSensitive @(Map.Map Text Text) apiRef
            assertEqual "an object" (Right (Map.fromList [("token", fixtureToken)])) (revealSecret <$> api)
    , testCase "readSensitive of the wrong type says only that" $
        withSystemTempDirectory "salmon-tf" $ \dir -> do
            let path = dir </> "tf-outputs.json"
            ByteString.writeFile path fixture
            r <- readSensitive @Int (SensitiveOutput (CapturedOutputs path) "db_password" "db_password")
            case r of
                Left e@(WrongType _ _ _ Nothing) ->
                    assertBool "no value" (not (fixturePassword `Text.isInfixOf` renderReadError e))
                other -> assertFailure ("unexpected: " <> show other)
    , testCase "sensitiveOutput of a missing output is a gen-time error" $
        assertEqual
            ""
            (Left (MissingOutput (CapturedOutputs "infra/prod/tf-outputs.json") "nope" "nope"))
            (sensitiveOutput "nope" parsedFixture)
    , testCase "readSensitive after the output went away" $
        withSystemTempDirectory "salmon-tf" $ \dir -> do
            let path = dir </> "tf-outputs.json"
            ByteString.writeFile path "{}"
            r <- readSensitive @Text (SensitiveOutput (CapturedOutputs path) "pg_password" "db_password")
            assertEqual "" (Left (MissingOutput (CapturedOutputs path) "pg_password" "db_password")) (either Left (const (Right ())) r)
    , testCase "a file that is not there" $ do
        r <- readOutputs (capturedOutputs "/nonexistent/salmon-tf-outputs.json")
        case r of
            Left (CannotRead (CapturedOutputs "/nonexistent/salmon-tf-outputs.json") _) -> pure ()
            other -> assertFailure ("unexpected: " <> show other)
    , testCase "handles decode with names defaulting to identity" $ do
        assertEqual "" (Just (capturedOutputs "x.json")) (Aeson.decode "{\"source\": {\"captured_outputs\": \"x.json\"}}")
        assertEqual
            ""
            (Just (renaming [("a", "b")] (capturedOutputs "x.json")))
            (Aeson.decode "{\"source\": {\"captured_outputs\": \"x.json\"}, \"names\": {\"a\": \"b\"}}")
    ]
  where
    parsedWith h = either (error . show) id (parseOutputs h fixture)

malformedCases :: [TestTree]
malformedCases =
    [ testCase "not JSON, and the parser's message (which may quote the file) is dropped" $ do
        let doc = "{\"db_password\": {\"sensitive\": true, \"value\": \"" <> Text.encodeUtf8 fixturePassword <> "\" oops"
        assertEqual "" (Left (NotJson (CapturedOutputs "f"))) (parseOutputs (capturedOutputs "f") doc)
    , testCase "not an object" $
        assertEqual
            ""
            (Left "terraform outputs captured in f: not a `terraform output -json` document: the document is not an object of outputs")
            (either (Left . renderReadError) (const (Right ())) (parseOutputs (capturedOutputs "f") "[1, 2]"))
    , testCase "an output without \"sensitive\" is refused, not taken as plain" $
        assertEqual
            ""
            (Left (NotOutputs (CapturedOutputs "f") "output \"pw\": no \"sensitive\" field"))
            (() <$ parseOutputs (capturedOutputs "f") "{\"pw\": {\"value\": \"x\"}}")
    , testCase "a non-boolean \"sensitive\" is refused" $
        assertBool "" (isLeft (parseOutputs (capturedOutputs "f") "{\"pw\": {\"sensitive\": \"yes\", \"value\": \"x\"}}"))
    , testCase "an output without a value" $
        assertEqual
            ""
            (Left (NotOutputs (CapturedOutputs "f") "output \"pw\": no \"value\" field"))
            (() <$ parseOutputs (capturedOutputs "f") "{\"pw\": {\"sensitive\": false}}")
    , testCase "an output that is not an object" $
        assertEqual
            ""
            (Left (NotOutputs (CapturedOutputs "f") "output \"pw\": not an object"))
            (() <$ parseOutputs (capturedOutputs "f") "{\"pw\": 3}")
    , testCase "an empty document has no outputs" $
        assertEqual "" (Right []) (outputNames <$> parseOutputs (capturedOutputs "f") "{}")
    ]

-- * Properties

-- | An output as written: Terraform's name, sensitive or not, the value.
type Written = (Text, Bool, Value)

genName :: Gen Text
genName = do
    c <- elements ['a' .. 'z']
    cs <- listOf (elements (['a' .. 'z'] <> ['0' .. '9'] <> "_"))
    pure (Text.pack (c : take 12 cs))

-- | Values with no uppercase letter in them, so a 'secretMarker' cannot appear by accident.
genValue :: Gen Value
genValue = sized (go . min 3)
  where
    go :: Int -> Gen Value
    go 0 = scalar
    go n =
        oneof
            [ scalar
            , Aeson.toJSON <$> (choose (0, 3) >>= \k -> vectorOf k (go (n - 1)))
            , Aeson.object <$> (choose (0, 3) >>= \k -> vectorOf k ((\k' v -> Key.fromText k' .= v) <$> genName <*> go (n - 1)))
            ]
    scalar =
        oneof
            [ String <$> genName
            , Number . fromIntegral <$> choose (-1000 :: Int, 1000)
            , Bool <$> QC.arbitrary
            , pure Null
            ]

secretMarker :: Text
secretMarker = "SECRETMARKER"

-- | A sensitive value: a string, or an object with one, carrying the marker.
genSecret :: Gen Value
genSecret = do
    tag <- genName
    let s = String (secretMarker <> "-" <> tag)
    elements [s, Aeson.object ["password" .= s], Aeson.toJSON [s]]

genDocument :: Gen [Written]
genDocument = do
    names <- List.nub <$> listOf genName
    traverse
        ( \n -> do
            sensitive <- QC.arbitrary
            v <- if sensitive then genSecret else genValue
            pure (n, sensitive, v)
        )
        names

render :: [Written] -> ByteString.ByteString
render ws =
    LazyByteString.toStrict . Aeson.encode . Aeson.object $
        [ Key.fromText n .= Aeson.object ["sensitive" .= s, "type" .= ("dynamic" :: Text), "value" .= v]
        | (n, s, v) <- ws
        ]

handle0 :: OutputsHandle
handle0 = capturedOutputs "tf-outputs.json"

properties :: [TestTree]
properties =
    [ testProperty "a rendered document parses back: plain values, and which are sensitive" $
        forAll genDocument $ \ws ->
            case parseOutputs handle0 (render ws) of
                Left e -> counterexample (show e) False
                Right outs ->
                    List.sort (sensitiveNames outs) === List.sort [n | (n, True, _) <- ws]
                        .&&. List.sort (outputNames outs) === List.sort [n | (n, _, _) <- ws]
                        .&&. QC.conjoin
                            [ if s
                                then output @Value n outs === Left (SensitiveRefused (CapturedOutputs "tf-outputs.json") n n)
                                else output n outs === Right v
                            | (n, s, v) <- ws
                            ]
    , testProperty "no sensitive value reaches public text" $
        forAll genDocument $ \ws ->
            let doc = render ws
                prefixes = [ByteString.take k doc | k <- [0, 7 .. ByteString.length doc]]
                lookups outs =
                    concat
                        [ [ either renderReadError (const "") (output @Value n outs)
                          , either renderReadError (const "") (output @Int n outs)
                          , either renderReadError (Text.decodeUtf8 . LazyByteString.toStrict . Aeson.encode) (sensitiveOutput n outs)
                          , either renderReadError (Text.pack . show) (sensitiveOutput n outs)
                          ]
                        | n <- "missing" : [n' | (n', _, _) <- ws]
                        ]
                public =
                    Text.unlines $
                        [ either renderReadError publicTextOf r <> Text.pack (show r)
                        | r <- parseOutputs handle0 <$> prefixes
                        ]
                            <> either (pure . renderReadError) lookups (parseOutputs handle0 doc)
             in counterexample (Text.unpack public) (not (secretMarker `Text.isInfixOf` public))
    , testProperty "a renamed lookup is the lookup under Terraform's name" $
        forAll genDocument $ \ws ->
            forAll (listOf ((,) <$> genName <*> elements ("absent" : [n | (n, _, _) <- ws]))) $ \pairs ->
                let h = renaming pairs handle0
                    final = Map.fromList pairs
                 in case (parseOutputs h (render ws), parseOutputs handle0 (render ws)) of
                        (Right renamed, Right plain) ->
                            QC.conjoin
                                [ case (output @Value asked renamed, output @Value tf plain) of
                                    (Right a, Right b) -> a === b
                                    (Left (MissingOutput _ a1 t1), Left (MissingOutput _ _ t2)) -> (a1, t1) === (asked, t2)
                                    (Left (SensitiveRefused _ a1 t1), Left (SensitiveRefused _ _ t2)) -> (a1, t1) === (asked, t2)
                                    (x, y) -> counterexample (show (x, y)) False
                                | (asked, tf) <- Map.toList final
                                ]
                        other -> counterexample (show other) False
    , testProperty "handles and references round-trip through JSON" $
        forAll ((,,) <$> genPath <*> listOf ((,) <$> genName <*> genName) <*> ((,) <$> genName <*> genName)) $ \(p, pairs, (a, t)) ->
            let h = renaming pairs (capturedOutputs p)
                r = SensitiveOutput (CapturedOutputs p) a t
             in Aeson.decode (Aeson.encode h) === Just h .&&. Aeson.decode (Aeson.encode r) === Just r
    , testProperty "readSensitive returns what was written, for every output" $
        QC.withNumTests 30 $
            forAll (genDocument `QC.suchThat` (not . null)) $ \ws ->
                ioProperty $ withSystemTempDirectory "salmon-tf" $ \dir -> do
                    let path = dir </> "tf-outputs.json"
                    ByteString.writeFile path (render ws)
                    Right outs <- readOutputs (capturedOutputs path)
                    rs <- traverse (\(n, _, _) -> either (pure . Left) (fmap (fmap revealSecret) . readSensitive @Value) (sensitiveOutput n outs)) ws
                    pure (rs === [Right v | (_, _, v) <- ws])
    ]
  where
    genPath = (\d f -> Text.unpack d </> Text.unpack f <> ".json") <$> genName <*> genName

-- * A live root

{- | A stub @terraform@ in DIR: it records its arguments, @TF_WORKSPACE@ and
what it read on its standard input, then prints DIR/doc on its standard
output and DIR/err on its standard error and exits with DIR/code.
-}
writeStub :: FilePath -> ByteString.ByteString -> ByteString.ByteString -> Int -> IO FilePath
writeStub dir doc err code = do
    ByteString.writeFile (dir </> "doc") doc
    ByteString.writeFile (dir </> "err") err
    writeFile (dir </> "code") (show code)
    let stub = dir </> "terraform"
    writeFile stub . unlines $
        [ "#!/bin/sh"
        , "printf '%s\\n' \"$@\" > '" <> dir <> "/args'"
        , "printf '%s' \"${TF_WORKSPACE-<unset>}\" > '" <> dir <> "/workspace'"
        , "cat > '" <> dir <> "/stdin'"
        , "cat '" <> dir <> "/doc'"
        , "cat '" <> dir <> "/err' >&2"
        , "exit $(cat '" <> dir <> "/code')"
        ]
    perms <- getPermissions stub
    setPermissions stub (setOwnerExecutable True perms)
    pure stub

{- | Runs a read through the stub, again on "Text file busy": the suite runs
groups in parallel, so another thread's child may briefly hold the stub's
write descriptor.
-}
retryBusy :: IO (Either ReadError a) -> IO (Either ReadError a)
retryBusy act = go (5 :: Int)
  where
    go n = do
        r <- act
        case r of
            Left (CannotRead _ why) | n > 0, "busy" `Text.isInfixOf` why -> threadDelay 50000 >> go (n - 1)
            _ -> pure r

liveCases :: [TestTree]
liveCases =
    [ testCase "the command: terraform -chdir=DIR output -json" $
        assertEqual "" ["-chdir=infra/prod", "output", "-json"] (terraformOutputArgs "infra/prod")
    , testCase "a workspace is TF_WORKSPACE, replacing an ambient one; none leaves the environment alone" $ do
        assertEqual "none" Nothing (terraformOutputEnv Nothing [("PATH", "/bin"), ("TF_WORKSPACE", "x")])
        assertEqual "one" (Just [("TF_WORKSPACE", "prod"), ("PATH", "/bin")]) (terraformOutputEnv (Just "prod") [("PATH", "/bin"), ("TF_WORKSPACE", "x")])
    , testCase "JSON: live_workdir with an optional workspace; captured_outputs as before" $ do
        assertEqual "captured" "{\"captured_outputs\":\"f.json\"}" (Aeson.encode (CapturedOutputs "f.json"))
        assertEqual "live" "{\"live_workdir\":\"infra\"}" (Aeson.encode (LiveWorkdir "infra" Nothing))
        assertEqual "live, workspace" (Just (LiveWorkdir "infra" (Just "prod"))) (Aeson.decode "{\"live_workdir\":\"infra\",\"workspace\":\"prod\"}")
        assertEqual "a handle" (Just (liveWorkdir "infra" Nothing)) (Aeson.decode "{\"source\":{\"live_workdir\":\"infra\"}}")
    , testCase "JSON: both, neither, or a workspace with a captured file are refused" $ do
        assertEqual "both" Nothing (Aeson.decode @TerraformSource "{\"live_workdir\":\"d\",\"captured_outputs\":\"f\"}")
        assertEqual "neither" Nothing (Aeson.decode @TerraformSource "{}")
        assertEqual "captured, workspace" Nothing (Aeson.decode @TerraformSource "{\"captured_outputs\":\"f\",\"workspace\":\"w\"}")
    , testCase "errors name the root and the workspace" $
        assertEqual
            ""
            "terraform outputs of the root in infra/prod (workspace \"blue\"): no output \"vm\""
            (renderReadError (MissingOutput (LiveWorkdir "infra/prod" (Just "blue")) "vm" "vm"))
    , testCase "the stub's output is parsed; it was run with the root, the workspace and an empty stdin" $
        withSystemTempDirectory "salmon-tf-live" $ \dir -> do
            stub <- writeStub dir fixture "" 0
            let h = renaming [("pg_password", "db_password")] (liveWorkdir "infra/prod" (Just "blue"))
            r <- retryBusy (readOutputsWith stub h)
            case r of
                Left e -> assertFailure (Text.unpack (renderReadError e))
                Right outs -> do
                    assertEqual "a plain output" (Right ("zone-1234" :: Text)) (output "dns_zone_id" outs)
                    assertEqual "as parseOutputs" (parseOutputs h fixture) (Right outs)
                    assertBool "no secret in Show" (not (fixturePassword `Text.isInfixOf` publicTextOf outs))
                    args <- readFile (dir </> "args")
                    assertEqual "argv" ["-chdir=infra/prod", "output", "-json"] (lines args)
                    ws <- readFile (dir </> "workspace")
                    assertEqual "TF_WORKSPACE" "blue" ws
                    stdin <- ByteString.readFile (dir </> "stdin")
                    assertEqual "stdin" "" stdin
                    Right ref <- pure (sensitiveOutput "pg_password" outs)
                    secret <- retryBusy (readSensitiveWith @Text stub ref)
                    assertEqual "readSensitive runs it again" (Right fixturePassword) (revealSecret <$> secret)
    , testCase "without a workspace, TF_WORKSPACE is the ambient one" $
        withSystemTempDirectory "salmon-tf-live" $ \dir -> do
            stub <- writeStub dir fixture "" 0
            _ <- retryBusy (readOutputsWith stub (liveWorkdir "infra" Nothing))
            ambient <- lookupEnv "TF_WORKSPACE"
            ws <- readFile (dir </> "workspace")
            assertEqual "" (maybe "<unset>" id ambient) ws
    , testCase "a failed run: the exit code and stderr, never stdout" $
        withSystemTempDirectory "salmon-tf-live" $ \dir -> do
            stub <- writeStub dir fixture "Error: No outputs found" 3
            r <- retryBusy (readOutputsWith stub (liveWorkdir "infra" Nothing))
            case r of
                Left e@(CannotRead (LiveWorkdir "infra" Nothing) _) -> do
                    let t = renderReadError e
                    assertBool (Text.unpack t) ("exited with code 3: Error: No outputs found" `Text.isInfixOf` t)
                    assertBool (Text.unpack t) (not (fixturePassword `Text.isInfixOf` t || fixtureToken `Text.isInfixOf` t))
                other -> assertFailure (show other)
    , testCase "stdout that is not JSON is NotJson, without its text" $
        withSystemTempDirectory "salmon-tf-live" $ \dir -> do
            stub <- writeStub dir ("not json " <> Text.encodeUtf8 fixturePassword) "" 0
            r <- retryBusy (readOutputsWith stub (liveWorkdir "infra" Nothing))
            assertEqual "" (Left (NotJson (LiveWorkdir "infra" Nothing))) r
    , testCase "a missing program is CannotRead naming it" $ do
        r <- readOutputsWith "/nonexistent/salmon-terraform" (liveWorkdir "infra" Nothing)
        case r of
            Left (CannotRead (LiveWorkdir "infra" Nothing) why) -> assertBool (Text.unpack why) ("cannot run /nonexistent/salmon-terraform" `Text.isPrefixOf` why)
            other -> assertFailure (show other)
    ]

genWorkspace :: Gen (Maybe Text)
genWorkspace = oneof [pure Nothing, Just <$> genName]

genSource :: Gen TerraformSource
genSource =
    oneof
        [ CapturedOutputs <$> genDir
        , LiveWorkdir <$> genDir <*> genWorkspace
        ]
  where
    genDir = (\a b -> Text.unpack a </> Text.unpack b) <$> genName <*> genName

liveProperties :: [TestTree]
liveProperties =
    [ testProperty "sources round-trip through JSON; a captured one encodes as it always did" $
        forAll genSource $ \src ->
            Aeson.decode (Aeson.encode src) === Just src
                .&&. case src of
                    CapturedOutputs p -> Aeson.encode src === Aeson.encode (Aeson.object ["captured_outputs" .= p])
                    LiveWorkdir _ _ -> QC.property True
    , testProperty "a workspace sets TF_WORKSPACE once and keeps every other variable" $
        forAll ((,) <$> genWorkspace <*> listOf ((,) <$> elements ["PATH", "HOME", "TF_WORKSPACE", "TF_LOG"] <*> (Text.unpack <$> genName))) $ \(ws, env) ->
            case (ws, terraformOutputEnv ws env) of
                (Nothing, r) -> r === Nothing
                (Just w, Nothing) -> counterexample (show w) False
                (Just w, Just env') ->
                    [v | ("TF_WORKSPACE", v) <- env'] === [Text.unpack w]
                        .&&. filter ((/= "TF_WORKSPACE") . fst) env' === filter ((/= "TF_WORKSPACE") . fst) env
    , testProperty "a live read is parseOutputs of the stub's stdout; a failed one has no sensitive value in it" $
        QC.withNumTests 25 $
            forAll ((,,) <$> genDocument <*> elements [0, 1, 2, 127] <*> genWorkspace) $ \(ws, code, workspace) ->
                ioProperty $ withSystemTempDirectory "salmon-tf-live" $ \dir -> do
                    let doc = render ws
                        h = liveWorkdir "root" workspace
                    stub <- writeStub dir doc "Error: something about the backend" code
                    r <- retryBusy (readOutputsWith stub h)
                    let public = either renderReadError publicTextOf r <> Text.pack (show r)
                    pure $
                        counterexample (Text.unpack public) $
                            not (secretMarker `Text.isInfixOf` public)
                                .&&. if code == 0
                                    then r === parseOutputs h doc
                                    else QC.property (case r of Left (CannotRead _ why) -> ("exited with code " <> Text.pack (show code)) `Text.isInfixOf` why; _ -> False)
    ]
