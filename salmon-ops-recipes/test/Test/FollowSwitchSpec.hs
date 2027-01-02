{- | "Salmon.Actions.Follow.Switch": a published document that names the binary
applying it.

Layer 0: what a document may name, the state kept on disk and every decision
taken from it (with a machine of made-up binaries that work, crash or vanish),
the directory, the fetch (files, and a server on the loopback interface).

Layer 1: @salmon-ops-serve-fixture@ as a real process following a directory,
and copies of it with a byte appended as the other binaries (the same program
under another digest). The process that replaces itself has the same pid and
start time before and after. The same under PID 1, with services, is
"Test.FollowSwitchVmSpec"; under systemd, "Test.FollowServiceSpec".
-}
module Test.FollowSwitchSpec (tests) where

import Control.Concurrent (threadDelay)
import Control.Exception (SomeException, bracket, try)
import Control.Monad (forM_, unless)
import Data.Aeson (Value (..), eitherDecode, encode, object, toJSON, (.=))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Bits (xor)
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Char8 as Char8
import qualified Data.ByteString.Lazy as LByteString
import Data.Either (isLeft, isRight)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time.Clock (UTCTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import qualified Network.HTTP.Client as HTTP
import qualified Network.HTTP.Types as HTTP
import qualified Network.Wai as Wai
import qualified Network.Wai.Handler.Warp as Warp
import qualified Options.Applicative as Opt
import System.Directory (copyFile, createDirectory, createDirectoryIfMissing, findExecutable, listDirectory, removeFile)
import System.FilePath (takeFileName, (</>))
import System.IO (hPutStrLn, stderr)
import System.Posix.Files (createNamedPipe, createSymbolicLink, fileMode, getFileStatus, readSymbolicLink, setFileMode)
import System.Posix.Signals (sigHUP, signalProcess)
import System.Process (CreateProcess (..), ProcessHandle, StdStream (..), createProcess, getPid, getProcessExitCode, proc, terminateProcess, waitForProcess)
import Test.QuickCheck (Gen, Property, arbitrary, choose, chooseInt, counterexample, elements, forAll, listOf, oneof, property, vectorOf, (.&&.), (===), (==>))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertEqual, assertFailure, testCase)
import Test.Tasty.QuickCheck (ioProperty, testProperty)

import Salmon.Actions.Follow (Document (..), Entry (..), Label, mkLabel)
import Salmon.Actions.Follow.Signature (PrivateKey, generateKeyPair, publicKey, publicKeyText, signDocumentFor)
import Salmon.Actions.Follow.Switch
import Salmon.Actions.Query (digestBytes)
import Salmon.Actions.Serve (Line (AtRest), Origin (..), Rest (..))
import Salmon.Actions.Serve.StatusSink (writeAtomically)
import qualified Salmon.Builtin.CommandLine as CLI
import Salmon.Builtin.Platform

import Test.Harness (withTempDir)

tests :: TestTree
tests =
    testGroup
        "Salmon.Actions.Follow.Switch"
        [ testGroup
            "what a document names"
            [ testProperty "what binaryMember writes is read back, for the platform asked" propNamed
            , testCase "a document without the member names nothing, and one that is no JSON is left to the parser" $ do
                assertEqual "" (Right Nothing) (namedBinary linux (doc []))
                assertEqual "" (Right Nothing) (namedBinary linux "not json")
            , testCase "refused: no published, another platform only, a bad digest, size or url" namedRefused
            , testProperty "a url is shown without what may be a credential" $ forAll genWord $ \w ->
                publicUrl ("https://bucket.example/x?sig=" <> w <> "Z") === "https://bucket.example/x"
            , testCase "the platform is read from the program's own header" platforms
            ]
        , testGroup
            "decisions"
            [ testProperty "the state reads back" $ forAll genState $ \s -> eitherDecode (encode s) === Right s
            , testProperty "no loop: the binary a start names stays, whatever the state" propNoLoop
            , testProperty "a binary refused is never started" propRefusedNotStarted
            , testProperty "a new binary: kept if its first pass ends, else given up after maxStarts and the one before is back" propTrial
            , testProperty "the chosen binary's file lost: the one before, then the installed one; it is not refused" propLost
            , testProperty "an older document is refused for ever, and only once a binary was named" propFloor
            , testProperty "a refusal holds until a newer document names the binary" propRefusal
            , testProperty "every binary finds its own cache, and the installed one the one it was given" propCache
            , testCase "a request at rest shows no function, and equals nothing" $ do
                let r = AtRest (Origin "x") (Rest (const (pure ())))
                assertBool "" (r /= r)
                assertEqual "" "AtRest (Origin \"x\") Rest" (show r)
            ]
        , testGroup
            "the command line"
            [ testCase "refused without a registry, a key or a cache, with unlabelled documents, with --once, or a relative directory" flagsRefused
            , testCase "a run serve without the flag parses to no switch, and a serve-check of it" flagsOff
            , testProperty "the check is run with the arguments the loop was started with" $ forAll (listOf genArg) $ \rest ->
                CLI.checkArgs "n1" (["run", "serve"] <> rest) === Just (["run", "serve-check", "--nonce", "n1"] <> rest)
            ]
        , testGroup
            "on disk"
            [ testCase "the directory: made 0700; a link, one others may write to, and one under such a one are refused" directories
            , testCase "a state that does not read is a reason, not an empty state" $ withTempDir $ \dir -> do
                assertEqual "none yet" (Right emptyState) =<< readState dir
                writeFile (statePath dir) "{"
                assertBool "" . isLeft =<< readState dir
            , testCase "a file: the right one is stored 0500 under its digest; a longer, shorter or other one is not, nor a pipe" fetchFiles
            , testCase "over http: the same, a 404, more than announced, a server that is away; the query is never shown" fetchHttp
            , testProperty "any byte changed is found out" propTampered
            , testCase "a link planted where the download goes is not written through" plantedLink
            ]
        , testGroup
            "Layer 1, a real process"
            [ testCase "refused documents and binaries leave the process and what it applied alone; the right one takes its place with the same pid; an older document is refused; a new start is the new binary" lifeCycle
            , testCase "two labels: a binary named by one only is not taken, by both it is" twoLabels
            , testCase "a process the loop holds itself is not ended for a switch: refused, and said" heldProcess
            , testCase "a binary that never got through its first pass: the old one is back, says why, and applies its last document" rolledBack
            ]
        ]

-------------------------------------------------------------------------------

linux :: Platform
linux = mkPlatform "linux" "x86_64"

doc :: [(Text, Value)] -> LByteString.ByteString
doc more = encode (object ([Key.fromText k .= v | (k, v) <- more] <> ["salmon" .= (1 :: Int), "id" .= ("d" :: Text), "seeds" .= ([] :: [Value])]))

published :: (Text, Value)
published = ("published", "2026-01-01T00:00:00Z")

genWord :: Gen Text
genWord = Text.pack <$> (chooseInt (1, 12) >>= \n -> vectorOf n (elements ['a' .. 'z']))

genArg :: Gen String
genArg = elements ["--label", "web", "run", "serve", "--follow", "/r", "x y", ""]

genDigest :: Gen Text
genDigest = Text.pack <$> vectorOf 64 (elements "0123456789abcdef")

genNamed :: Gen Named
genNamed = Named <$> oneof [("https://h.example/" <>) <$> genWord, ("http://10.0.0.1:80/" <>) <$> genWord, ("file:///srv/" <>) <$> genWord] <*> genDigest <*> chooseInt (1, maxBinarySize)

genTime :: Gen UTCTime
genTime = posixSecondsToUTCTime . fromIntegral <$> chooseInt (1700000000, 1900000000)

propNamed :: Property
propNamed = forAll ((,) <$> genNamed <*> genNamed) $ \(a, b) ->
    let bytes = doc [published, ("binary", binaryMember (Map.fromList [("linux-x86_64", a), ("linux-aarch64", b)]))]
     in (namedBinary linux bytes, namedBinary (mkPlatform "Linux" "arm64") bytes) === (Right (Just a), Right (Just b))

namedRefused :: Assertion
namedRefused = do
    let good = Named "https://h.example/b" (Text.replicate 64 "a") 10
        entry f = case toJSON good of
            Object o -> object ["linux-x86_64" .= Object (f o)]
            v -> v
        set k v = entry (KeyMap.insert k v)
        refused what more = assertBool (what <> " was accepted") (isLeft (namedBinary linux (doc more)))
    assertBool "the good one" (isRight (namedBinary linux (doc [published, ("binary", entry id)])))
    refused "no published" [("binary", entry id)]
    refused "a published of null" [("published", Null), ("binary", entry id)]
    refused "another platform" [published, ("binary", object ["linux-riscv64" .= good])]
    refused "a member that is no object" [published, ("binary", "x")]
    forM_
        [ ("sha256", "abc")
        , ("sha256", String (Text.replicate 64 "A"))
        , ("sha256", String (Text.replicate 60 "a" <> "/../"))
        , ("size", Number 0)
        , ("size", toJSON (maxBinarySize + 1))
        , ("url", "ftp://h.example/b")
        , ("url", "https://")
        , ("url", "https://user:pass@h.example/b")
        , ("url", "file://host/b")
        , ("url", "file:///b?x")
        , ("url", "/b")
        ]
        $ \(k, v) -> refused (show (k, v)) [published, ("binary", set k v)]
    case namedBinary linux (doc [published, ("binary", set "url" "https://user:s3cret@h.example/b")]) of
        Left why -> assertBool (Text.unpack why) (not ("s3cret" `Text.isInfixOf` why))
        Right _ -> assertFailure "accepted"

elf :: Int -> ByteString.ByteString
elf machine = "\DELELF\2\1" <> ByteString.replicate 12 0 <> ByteString.pack [fromIntegral machine, 0]

platforms :: Assertion
platforms = do
    assertEqual "" (Just linux) (elfPlatform (elf 62))
    assertEqual "" (Just (mkPlatform "linux" "aarch64")) (elfPlatform (elf 183))
    assertEqual "" Nothing (elfPlatform (elf 40))
    assertEqual "" Nothing (elfPlatform "#!/bin/sh\necho hello world\n")
    assertEqual "" Nothing (elfPlatform "\DELELF")
    assertEqual "" Nothing (elfProblem linux (elf 62))
    assertBool "" (isJust (elfProblem linux (elf 183)))
    self <- ByteString.take 20 <$> ByteString.readFile "/proc/self/exe"
    assertEqual "this very program" Nothing (elfProblem localPlatform self)

-------------------------------------------------------------------------------
-- decisions

genChoice :: Gen Choice
genChoice = oneof [pure Installed, Stored <$> genShort]

-- | Few digests, so that they meet.
genShort :: Gen Text
genShort = Text.replicate 64 <$> elements ["a", "b", "c", "d"]

genState :: Gen State
genState =
    State
        <$> genChoice
        <*> genChoice
        <*> oneof [pure Nothing, Just <$> (Trial <$> genShort <*> chooseInt (0, maxStarts + 1) <*> genWord <*> genWord <*> genMaybe genTime)]
        <*> (Map.fromList <$> listOf ((,) <$> genShort <*> (Refusal <$> genWord <*> genMaybe genTime <*> genWord <*> genWord)))
        <*> (Map.fromList <$> listOf ((,) <$> genWord <*> genTime))
        <*> genMaybe genShort

genMaybe :: Gen a -> Gen (Maybe a)
genMaybe g = oneof [pure Nothing, Just <$> g]

installed :: Text
installed = Text.replicate 64 "0"

propNoLoop :: Property
propNoLoop = forAll ((,) <$> genState <*> oneof [pure installed, genShort]) $ \(s, self) ->
    case startWith self s of
        (_, Stay) -> property True
        (s', Become d) -> counterexample (show (s', d)) $ (d /= self) .&&. startWith d s' === (s', Stay)

propRefusedNotStarted :: Property
propRefusedNotStarted = forAll ((,) <$> genState <*> genShort) $ \(s, d) ->
    let s' = giveUp d "why" s{stateTrial = Just (Trial d 1 "web" "x" Nothing)}
     in counterexample (show s') $ stateCurrent s /= Stored d ==> snd (startWith installed s') =/ Become d
  where
    a =/ b = counterexample (show a) (a /= b)

aLabel :: Label
aLabel = either (error . Text.unpack) id (mkLabel "web")

{- | A machine that starts the installed binary again whenever what it runs
dies. The new one works from its @n@th start on.
-}
propTrial :: Property
propTrial = forAll ((,,,) <$> genState <*> genShort <*> genTime <*> chooseInt (1, 6)) $ \(s0, d, at, works) ->
    let before = s0{stateTrial = Nothing}
        -- what ran before is not what is tried
        fresh = stateCurrent before /= Stored d
        s1 = tryOut (Named "https://h.example/b" d 1) aLabel (Document "x" [] (Just at)) before
        go n s = case startWith installed s of
            (s', Become x) | x == d, fmap trialDigest (stateTrial s') == Just d -> if n >= works then (n, confirm d s') else go (n + 1) s'
            (s', _) -> (n - 1, s')
        (starts, end) = go (1 :: Int) s1
     in fresh ==>
            counterexample (show (starts, end)) $
                if works <= maxStarts
                    then (starts, stateCurrent end, statePrevious end, stateTrial end, stateFailed end) === (works, Stored d, stateCurrent before, Nothing, Nothing)
                    else
                        (starts, stateCurrent end, stateTrial end, stateFailed end) === (maxStarts, stateCurrent before, Nothing, Just d)
                            .&&. isJust (stillRefused d (Just at) end) === True

propLost :: Property
propLost = forAll ((,,) <$> genState <*> genShort <*> genChoice) $ \(s0, d, prev) ->
    let s = s0{stateTrial = Nothing, stateCurrent = Stored d, statePrevious = prev, stateRefused = Map.empty}
        s1 = giveUp d "gone" s
        s2 = case stateCurrent s1 of
            Stored d' -> giveUp d' "gone too" s1
            Installed -> s1
     in (stateCurrent s1, stateCurrent s2, stateRefused s2) === (if prev == Stored d then Installed else prev, Installed, Map.empty)

propFloor :: Property
propFloor = forAll ((,,) <$> genTime <*> genTime <*> listOf genTime) $ \(named, asked, later) ->
    let s = foldl (\acc t -> raiseFloor aLabel (Just t) False acc) (raiseFloor aLabel (Just named) True emptyState) later
        top = maximum (named : later)
        never = foldl (\acc t -> raiseFloor aLabel (Just t) False acc) emptyState later
     in (isJust (underFloor aLabel (Just asked) s), isJust (underFloor aLabel Nothing s), underFloor aLabel (Just asked) never, underFloor aLabel Nothing never)
            === (asked < top, True, Nothing, Nothing)

propRefusal :: Property
propRefusal = forAll ((,,) <$> genShort <*> genMaybe genTime <*> genMaybe genTime) $ \(d, was, now) ->
    let s = emptyState{stateRefused = Map.fromList [(d, Refusal "why" was "web" "x")]}
     in isJust (stillRefused d now s) === not (now > was)

propCache :: Property
propCache = forAll ((,) <$> genState <*> genShort) $ \(s, d) ->
    let chosen = s{stateCurrent = Stored d, stateTrial = Nothing}
     in (cacheFor "/b" "/cache" chosen d, cacheFor "/b" "/cache" chosen installed) === ("/b/" <> Text.unpack d <> ".cache", "/cache")

-------------------------------------------------------------------------------
-- the command line

parsed :: [String] -> Either String CLI.RunCommand
parsed args = case Opt.execParserPure Opt.defaultPrefs (Opt.info CLI.runCommandParser mempty) args of
    Opt.Success c -> Right c
    Opt.Failure f -> Left (fst (Opt.renderFailure f "x"))
    Opt.CompletionInvoked _ -> Left "completion"

fullFlags :: [(String, [String])]
fullFlags =
    [ ("registry", ["--follow", "/r", "--label", "web"])
    , ("key", ["--follow-key", "/k.pub"])
    , ("cache", ["--follow-cache", "/c"])
    , ("switch", ["--follow-switch", "/b"])
    ]

flagsRefused :: Assertion
flagsRefused = do
    let ask flags = fmap CLI.switchDirectory (parsed ("serve" : flags))
        without k = concat [v | (n, v) <- fullFlags, n /= k]
        whole = concatMap snd fullFlags
    assertEqual "all of them" (Right (Right (Just "/b"))) (ask whole)
    forM_
        [ ("no registry", without "registry")
        , ("no key", without "key")
        , ("no cache", without "cache")
        , ("unlabelled", whole <> ["--follow-accept-unlabelled"])
        , ("once", whole <> ["--once"])
        , ("relative", without "switch" <> ["--follow-switch", "b"])
        ]
        $ \(what, flags) -> case ask flags of
            Right (Left why) -> assertBool (Text.unpack why) ("--follow-switch needs" `Text.isPrefixOf` why)
            other -> assertFailure (what <> ": " <> show other)

flagsOff :: Assertion
flagsOff = do
    assertEqual "" (Right (Right Nothing)) (CLI.switchDirectory <$> parsed ["serve"])
    assertEqual "" (Right (Right Nothing)) (CLI.switchDirectory <$> parsed ["serve", "--follow", "/r", "--label", "web"])
    assertEqual "" (parsed ["serve", "--follow", "/r", "--label", "web"]) $
        case parsed ["serve-check", "--nonce", "n", "--follow", "/r", "--label", "web"] of
            Right (CLI.RunServeCheck "n" c) -> Right c
            other -> Left (show other)

-------------------------------------------------------------------------------
-- on disk

directories :: Assertion
directories = withTempDir $ \tmp -> do
    let refused what dir = do
            r <- try (prepareDirectory dir)
            assertBool (what <> " was taken") (either (const True :: SomeException -> Bool) (const False) r)
    prepareDirectory (tmp </> "a" </> "b")
    mode <- fileMode <$> getFileStatus (tmp </> "a" </> "b")
    assertEqual "0700" 0o700 (mode `mod` 0o1000)
    prepareDirectory (tmp </> "a" </> "b")
    createSymbolicLink (tmp </> "a" </> "b") (tmp </> "link")
    refused "a link" (tmp </> "link")
    writeFile (tmp </> "file") ""
    refused "a file" (tmp </> "file")
    refused "a relative path" "x"
    setFileMode (tmp </> "a" </> "b") 0o770
    refused "a group's directory" (tmp </> "a" </> "b")
    setFileMode (tmp </> "a" </> "b") 0o700
    setFileMode (tmp </> "a") 0o777
    refused "one in everybody's directory" (tmp </> "a" </> "b")
    setFileMode (tmp </> "a") 0o1777
    prepareDirectory (tmp </> "a" </> "b")

named :: Text -> LByteString.ByteString -> Named
named url bytes = Named url (digestBytes bytes) (fromIntegral (LByteString.length bytes))

plainManager :: IO HTTP.Manager
plainManager = HTTP.newManager HTTP.defaultManagerSettings

-- | It was not fetched, for this reason, and nothing is left of it.
notFetched :: FilePath -> Text -> Either Text () -> Assertion
notFetched dir why r = do
    case r of
        Left said -> assertBool (Text.unpack said) (why `Text.isInfixOf` said)
        Right () -> assertFailure ("fetched, and should not be: " <> Text.unpack why)
    assertEqual "left behind" [] =<< listDirectory dir

fetchFiles :: Assertion
fetchFiles = withTempDir $ \tmp -> do
    mgr <- plainManager
    let dir = tmp </> "bin"
        src = tmp </> "src"
        url = Text.pack ("file://" <> src)
        bytes = LByteString.fromStrict (ByteString.replicate 600000 7) <> "end"
        good = named url bytes
    prepareDirectory dir
    LByteString.writeFile src bytes
    notFetched dir "longer than" =<< fetchBinary mgr dir good{namedSize = namedSize good - 1}
    notFetched dir "is not what the document signs" =<< fetchBinary mgr dir good{namedSize = namedSize good + 1}
    notFetched dir "is not what the document signs" =<< fetchBinary mgr dir good{namedDigest = Text.replicate 64 "a"}
    notFetched dir "cannot read" =<< fetchBinary mgr dir good{namedUrl = url <> "x"}
    createNamedPipe (tmp </> "pipe") 0o600
    notFetched dir "is not a file" =<< fetchBinary mgr dir good{namedUrl = Text.pack ("file://" <> tmp </> "pipe")}
    assertEqual "" (Right ()) =<< fetchBinary mgr dir good
    let stored = storedPath dir (namedDigest good)
    assertEqual "its bytes" bytes =<< LByteString.readFile stored
    mode <- fileMode <$> getFileStatus stored
    assertEqual "0500" 0o500 (mode `mod` 0o1000)
    -- there already: the source is not asked again; damaged: it is
    removeFile src
    assertEqual "" (Right ()) =<< fetchBinary mgr dir good
    LByteString.writeFile src bytes
    setFileMode stored 0o700
    LByteString.writeFile stored "damaged"
    assertEqual "" (Right ()) =<< fetchBinary mgr dir good
    assertEqual "its bytes again" bytes =<< LByteString.readFile stored

fetchHttp :: Assertion
fetchHttp = withTempDir $ \tmp -> do
    mgr <- plainManager
    let dir = tmp </> "bin"
        bytes = LByteString.fromStrict (Char8.replicate 100000 'x')
        app req respond = respond $ case Wai.pathInfo req of
            ["good"] -> Wai.responseLBS HTTP.status200 [] bytes
            ["moved"] -> Wai.responseLBS HTTP.status302 [("Location", "/good")] ""
            -- no length announced, and no end in sight
            ["endless"] -> Wai.responseStream HTTP.status200 [] $ \write flush -> forM_ [1 :: Int .. 100000] $ \_ -> write (foldMap (const "0123456789") [1 :: Int .. 100]) >> flush
            _ -> Wai.responseLBS HTTP.status404 [] "no"
        ask port path = named ("http://127.0.0.1:" <> Text.pack (show port) <> path <> "?token=s3cret") bytes
        quiet r = do
            either (\why -> assertBool (Text.unpack why) (not ("s3cret" `Text.isInfixOf` why))) pure r
            pure r
    prepareDirectory dir
    port <- Warp.testWithApplication (pure app) $ \port -> do
        notFetched dir "answered 404" =<< quiet =<< fetchBinary mgr dir (ask port "/none")
        notFetched dir "longer than" =<< quiet =<< fetchBinary mgr dir (ask port "/endless")
        notFetched dir "is not what the document signs" =<< quiet =<< fetchBinary mgr dir (ask port "/good"){namedDigest = Text.replicate 64 "b"}
        assertEqual "" (Right ()) =<< fetchBinary mgr dir (ask port "/moved")
        removeFile (storedPath dir (digestBytes bytes))
        assertEqual "" (Right ()) =<< fetchBinary mgr dir (ask port "/good")
        removeFile (storedPath dir (digestBytes bytes))
        pure port
    notFetched dir "cannot connect" =<< quiet =<< fetchBinary mgr dir (ask port "/good")

propTampered :: Property
propTampered = forAll ((,,) <$> (ByteString.pack <$> (chooseInt (1, 200) >>= \n -> vectorOf n arbitrary)) <*> arbitrary <*> choose (1, 255)) $ \(bytes, at, flipped) ->
    let i = abs at `mod` ByteString.length bytes
        (a, b) = ByteString.splitAt i bytes
        other = a <> ByteString.cons (ByteString.head b `xor` flipped) (ByteString.tail b)
     in ioProperty $ withTempDir $ \tmp -> do
            mgr <- plainManager
            prepareDirectory (tmp </> "bin")
            ByteString.writeFile (tmp </> "src") other
            r <- fetchBinary mgr (tmp </> "bin") (named (Text.pack ("file://" <> tmp </> "src")) (LByteString.fromStrict bytes))
            left <- listDirectory (tmp </> "bin")
            pure (isLeft r && null left)

plantedLink :: Assertion
plantedLink = withTempDir $ \tmp -> do
    mgr <- plainManager
    let dir = tmp </> "bin"
        n = named (Text.pack ("file://" <> tmp </> "src")) "program"
    prepareDirectory dir
    writeFile (tmp </> "src") "program"
    writeFile (tmp </> "victim") "untouched"
    createSymbolicLink (tmp </> "victim") (storedPath dir (namedDigest n) <> ".part")
    createSymbolicLink (tmp </> "src") (storedPath dir (namedDigest n))
    assertEqual "" (Right ()) =<< fetchBinary mgr dir n
    assertEqual "" "untouched" =<< readFile (tmp </> "victim")
    assertBool "a file of its own" . (/= "src") . takeFileName =<< either (\(_ :: SomeException) -> "") id <$> try (readSymbolicLink (storedPath dir (namedDigest n)))

-------------------------------------------------------------------------------
-- Layer 1

data Rig = Rig
    { rigDir :: FilePath
    , rigKey :: PrivateKey
    , rigBoot :: FilePath
    }

withRig :: (Rig -> IO ()) -> Assertion
withRig act = do
    found <- findExecutable "salmon-ops-serve-fixture"
    case found of
        Nothing -> hPutStrLn stderr "SKIPPED: salmon-ops-serve-fixture is not on PATH (cabal test puts it there)"
        Just bin -> withTempDir $ \dir -> do
            key <- generateKeyPair
            writeFile (dir </> "key.pub") (Text.unpack (publicKeyText (publicKey key)))
            createDirectory (dir </> "registry")
            copyFile bin (dir </> "boot")
            act (Rig dir key (dir </> "boot"))

-- | The fixture with something appended: the same program, another digest.
variant :: Rig -> String -> IO Named
variant rig name = do
    bytes <- (<> LByteString.fromStrict (Char8.pack name)) <$> LByteString.readFile rig.rigBoot
    LByteString.writeFile (rig.rigDir </> name) bytes
    pure (named (Text.pack ("file://" <> rig.rigDir </> name)) bytes)

fileSeed :: Rig -> String -> [String]
fileSeed rig f = ["--dir", rig.rigDir, "--name", "applied", "--file", f]

-- | A document of this label, second @n@ of its history.
documentOf :: Text -> Int -> [[String]] -> Maybe Named -> LByteString.ByteString
documentOf name n seeds binary = case toJSON (Document name (map SeedWords seeds) (Just (posixSecondsToUTCTime (1800000000 + fromIntegral n)))) of
    Object o -> encode (Object (maybe o (\b -> KeyMap.insert "binary" (binaryMember (Map.fromList [(platformName localPlatform, b)])) o) binary))
    v -> encode v

publishAs :: PrivateKey -> Rig -> Text -> LByteString.ByteString -> IO ()
publishAs key rig lbl bytes = do
    let l = either (error . Text.unpack) id (mkLabel lbl)
    signed <- either (assertFailure . Text.unpack) pure =<< signDocumentFor key (Just l) bytes
    writeAtomically (rig.rigDir </> "registry" </> Text.unpack lbl <> ".json") signed

publish :: Rig -> Text -> LByteString.ByteString -> IO ()
publish rig = publishAs rig.rigKey rig

data Running = Running
    { rPid :: Int
    , rHandle :: ProcessHandle
    , rLog :: FilePath
    , rRig :: Rig
    }

-- | Follows once an hour, so that what happens happens at a hang-up.
withLoop :: Rig -> [Text] -> (Running -> IO a) -> IO a
withLoop rig labels act = do
    n <- length <$> listDirectory rig.rigDir
    let logFile = rig.rigDir </> ("log-" <> show n)
        args =
            ["run", "serve", "--follow", rig.rigDir </> "registry", "--follow-key", rig.rigDir </> "key.pub", "--follow-cache", rig.rigDir </> "cache"]
                <> concat [["--label", Text.unpack l] | l <- labels]
                <> ["--follow-switch", rig.rigDir </> "binaries", "--follow-base", "3600", "--follow-cap", "3600", "--follow-debounce", "1"]
                <> ["--listen", rig.rigDir </> "s", "--status-sink", rig.rigDir </> "status.json"]
        start = do
            (_, _, _, h) <- createProcess (proc "sh" (["-c", "exec \"$0\" \"$@\" </dev/null >\"$LOG\" 2>&1", rig.rigBoot] <> args)){env = Just [("LOG", logFile), ("PATH", "/usr/bin:/bin"), ("LANG", "C.UTF-8")], std_in = NoStream, close_fds = True}
            pid <- maybe (assertFailure "no pid") (pure . fromIntegral) =<< getPid h
            pure (Running pid h logFile rig)
    bracket start (\r -> terminateProcess (rHandle r) >> waitForProcess (rHandle r)) act

fetch :: Running -> IO ()
fetch r = signalProcess sigHUP (fromIntegral (rPid r))

eventually :: Running -> String -> IO Bool -> IO ()
eventually r what probe = go (240 :: Int)
  where
    go 0 = do
        said <- Char8.unpack <$> ByteString.readFile (rLog r)
        assertFailure ("never: " <> what <> "\n" <> said)
    go n = do
        ok <- either (\(_ :: SomeException) -> False) id <$> try probe
        gone <- getProcessExitCode (rHandle r)
        case gone of
            Just c | not ok -> ByteString.readFile (rLog r) >>= \said -> assertFailure (what <> ": the process ended, " <> show c <> "\n" <> Char8.unpack said)
            _ -> unless ok (threadDelay 250000 >> go (n - 1))

says :: Running -> Text -> IO ()
says r what = eventually r (Text.unpack what) ((Text.unpack what `isIn`) <$> ByteString.readFile (rLog r))
  where
    isIn w = Char8.isInfixOf (Char8.pack w)

-- | The kernel's start time of the process, and the digest of what it runs.
identity :: Running -> IO (String, Text)
identity r = do
    st <- Char8.unpack <$> ByteString.readFile ("/proc/" <> show (rPid r) <> "/stat")
    bytes <- LByteString.readFile ("/proc/" <> show (rPid r) <> "/exe")
    let d = digestBytes bytes
    -- the fields after the command's closing parenthesis start with the third
    d `seq` pure (words (reverse (takeWhile (/= ')') (reverse st))) !! 19, d)

applied :: Running -> IO [FilePath]
applied r = listDirectory (rigDir (rRig r) </> "applied")

-- | The member of the status document, or of its @binary@.
binaryStatus :: Running -> Text -> IO Value
binaryStatus r k = do
    bytes <- ByteString.readFile (rigDir (rRig r) </> "status.json")
    case eitherDecode (LByteString.fromStrict bytes) of
        Right (Object o) | Just (Object b) <- KeyMap.lookup "binary" o -> pure (maybe Null id (KeyMap.lookup (Key.fromText k) b))
        _ -> pure Null

kept :: Running -> Named -> Text -> IO ()
kept r n why = do
    eventually r ("kept: " <> Text.unpack why) $ do
        st <- binaryStatus r "state"
        w <- binaryStatus r "why"
        wanted <- binaryStatus r "wanted"
        pure $ st == "kept" && wanted == String (namedDigest n) && case w of
            String t -> why `Text.isInfixOf` t
            _ -> False

lifeCycle :: Assertion
lifeCycle = withRig $ \rig -> do
    v2 <- variant rig "v2"
    stranger <- generateKeyPair
    let a = [fileSeed rig "a"]
        b = [fileSeed rig "b"]
        otherArch = rig.rigDir </> "arm"
    publish rig "web" (documentOf "d1" 1 a Nothing)
    withLoop rig ["web"] $ \r -> do
        eventually r "a is applied" ((== ["a"]) <$> applied r)
        first@(_, boot) <- identity r
        let still what = do
                assertEqual (what <> ": the same process and program") first =<< identity r
                assertEqual (what <> ": the same files") ["a"] =<< applied r

        publishAs stranger rig "web" (documentOf "d2" 2 b (Just v2))
        fetch r
        says r "no signature verifies against any"
        still "signed by a stranger"

        publish rig "web" (documentOf "d3" 3 b (Just v2{namedDigest = Text.replicate 64 "a"}))
        fetch r
        kept r v2{namedDigest = Text.replicate 64 "a"} "is not what the document signs"
        still "another digest"

        publish rig "web" (documentOf "d4" 4 b (Just v2{namedUrl = namedUrl v2 <> "-away"}))
        fetch r
        kept r v2 "cannot read"
        still "nothing there"

        writeFile (rig.rigDir </> "script") "#!/bin/sh\nexit 0\n"
        script <- named (Text.pack ("file://" <> rig.rigDir </> "script")) <$> LByteString.readFile (rig.rigDir </> "script")
        publish rig "web" (documentOf "d5" 5 b (Just script))
        fetch r
        kept r script "it is not a program"
        still "a script"

        bytes <- LByteString.readFile rig.rigBoot
        LByteString.writeFile otherArch (LByteString.take 18 bytes <> LByteString.pack [if platformArch localPlatform == "x86_64" then 183 else 62, 0] <> LByteString.drop 20 bytes)
        arm <- named (Text.pack ("file://" <> otherArch)) <$> LByteString.readFile otherArch
        publish rig "web" (documentOf "d6" 6 b (Just arm))
        fetch r
        kept r arm "it is built for"
        still "another machine's"

        true <- LByteString.readFile "/usr/bin/true"
        LByteString.writeFile (rig.rigDir </> "true") true
        let mute = named (Text.pack ("file://" <> rig.rigDir </> "true")) true
        publish rig "web" (documentOf "d7" 7 b (Just mute))
        fetch r
        kept r mute "check itself"
        still "a program that knows nothing of this"

        -- a newer document that names none: nothing is wanted any more
        publish rig "web" (documentOf "d7b" 7 a Nothing)
        fetch r
        eventually r "the refusal is over" ((== "running") <$> binaryStatus r "state")
        assertEqual "nor is anything wanted" Null =<< binaryStatus r "wanted"
        still "without a binary"

        -- the binary is right and cannot read its own document
        publish rig "web" (documentOf "d8" 8 [["--no-such-flag"]] (Just v2))
        fetch r
        kept r v2 "is not for this binary"
        still "seeds the other one cannot read"

        -- a newer document names it again: tried again
        publish rig "web" (documentOf "d9" 9 b (Just v2))
        fetch r
        eventually r "the new program runs" ((== namedDigest v2) . snd <$> identity r)
        eventually r "and is confirmed" ((== "running") <$> binaryStatus r "state")
        assertEqual "the same process" (fst first) . fst =<< identity r
        eventually r "b is applied" (elem "b" <$> applied r)

        publish rig "web" (documentOf "d1" 1 a Nothing)
        fetch r
        says r "it was published before the one last applied"
        assertEqual "" (namedDigest v2) . snd =<< identity r

        -- a document that names none is applied by the one that runs
        publish rig "web" (documentOf "d10" 10 [fileSeed rig "c"] Nothing)
        fetch r
        eventually r "c is applied" (elem "c" <$> applied r)
        assertBool "" . (/= boot) . snd =<< identity r

    publish rig "web" (documentOf "d11" 11 b (Just v2))
    withLoop rig ["web"] $ \r -> do
        eventually r "started as the chosen one" ((== namedDigest v2) . snd <$> identity r)
        eventually r "and says so" ((== Bool True) <$> binaryStatus r "named")

twoLabels :: Assertion
twoLabels = withRig $ \rig -> do
    v2 <- variant rig "v2"
    v3 <- variant rig "v3"
    let a = [fileSeed rig "a"]
    publish rig "web" (documentOf "w1" 1 a (Just v2))
    publish rig "db" (documentOf "d1" 1 [fileSeed rig "b"] (Just v2))
    withLoop rig ["web", "db"] $ \r -> do
        eventually r "both are applied by v2" $ do
            (_, d) <- identity r
            files <- applied r
            pure (d == namedDigest v2 && all (`elem` files) ["a", "b"])
        eventually r "confirmed" ((== "running") <$> binaryStatus r "state")
        publish rig "web" (documentOf "w2" 2 a (Just v3))
        fetch r
        kept r v3 "the document of db names another binary"
        assertEqual "" (namedDigest v2) . snd =<< identity r
        publish rig "db" (documentOf "d2" 2 [fileSeed rig "b"] (Just v3))
        fetch r
        eventually r "both name v3" ((== namedDigest v3) . snd <$> identity r)
        eventually r "confirmed" ((== "running") <$> binaryStatus r "state")
        -- v2 is kept to go back to; the installed one is not in there
        names <- listDirectory (rig.rigDir </> "binaries")
        forM_ [v2, v3] $ \v -> assertBool (show names) (Text.unpack (namedDigest v) `elem` names)

heldProcess :: Assertion
heldProcess = withRig $ \rig -> do
    v2 <- variant rig "v2"
    let seeds = [["--dir", rig.rigDir, "--name", "applied", "--daemon"]]
        logged = length . Char8.lines <$> ByteString.readFile (rig.rigDir </> "applied.log")
    publish rig "web" (documentOf "d1" 1 seeds Nothing)
    withLoop rig ["web"] $ \r -> do
        eventually r "the daemon runs" ((> 1) <$> logged)
        first <- identity r
        publish rig "web" (documentOf "d2" 2 seeds (Just v2))
        fetch r
        kept r v2 "it would end what this process holds itself"
        assertEqual "" first =<< identity r
        n <- logged
        eventually r "the daemon goes on" ((> n + 1) <$> logged)

rolledBack :: Assertion
rolledBack = withRig $ \rig -> do
    v2 <- variant rig "v2"
    let dir = rig.rigDir </> "binaries"
    publish rig "web" (documentOf "d1" 1 [fileSeed rig "a"] Nothing)
    withLoop rig ["web"] $ \r -> eventually r "a is applied" ((== ["a"]) <$> applied r)
    -- what is on disk after its third start
    publish rig "web" (documentOf "d2" 2 [fileSeed rig "b"] (Just v2))
    createDirectoryIfMissing True dir
    mgr <- plainManager
    assertEqual "" (Right ()) =<< fetchBinary mgr dir v2
    let at = posixSecondsToUTCTime 1800000002
    writeState dir emptyState{stateTrial = Just (Trial (namedDigest v2) maxStarts "web" "d2" (Just at))}
    removeFile (rig.rigDir </> "applied" </> "a")
    withLoop rig ["web"] $ \r -> do
        kept r v2 "never got through its first pass"
        eventually r "a again, from the cache" ((== ["a"]) <$> applied r)
        fetch r
        threadDelay 1500000
        assertBool "tried again" . (/= namedDigest v2) . snd =<< identity r
        publish rig "web" (documentOf "d3" 3 [fileSeed rig "b"] (Just v2))
        fetch r
        eventually r "a newer document names it: tried again" ((== namedDigest v2) . snd <$> identity r)
        eventually r "b is applied" (elem "b" <$> applied r)
    -- its file damaged: the installed one goes on, and fetches it again
    setFileMode (storedPath dir (namedDigest v2)) 0o700
    writeFile (storedPath dir (namedDigest v2)) "damaged"
    withLoop rig ["web"] $ \r -> do
        says r "the stored binary is damaged"
        eventually r "fetched again" ((== namedDigest v2) . snd <$> identity r)
