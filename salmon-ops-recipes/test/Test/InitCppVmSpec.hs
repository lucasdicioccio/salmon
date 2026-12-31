{-# LANGUAGE FlexibleContexts #-}
{- | Layer 3: the example of @resources\/init-cpp-service.md@, booted in its three
ways. The guide's own commands build the machines and start them, and each
answers from outside.

To kill the service, or to take the machine's address away, somebody must be
root inside, and nobody can log in to any of these. So each image is made once
more with one program more, on the console (@test\/fixtures\/hand.cpp@), and a
configuration of PID 1 that lets the console have it. The service, salmon and
the limits are those of the image as it is served.

Asked for with @SALMON_TEST_VMS=1@; needs what "Test.SmallMachineVmSpec" needs,
and @g++@:

> scripts/remote-build.sh --vm --qemu-tests --init-tests machine -p '/C++ service/'
-}
module Test.InitCppVmSpec (tests) where

import Control.Concurrent (threadDelay)
import Control.Exception (finally)
import Control.Monad (forM, forM_, unless)
import qualified Data.Aeson as Aeson
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Char8 as C8
import Data.List (sort)
import Data.Maybe (isJust, isNothing)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Text.IO as Text
import GHC.Clock (getMonotonicTime)
import System.Directory (findExecutable, removePathForcibly)
import System.Environment (getEnvironment, lookupEnv)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (IOMode (WriteMode), withFile)
import System.Process (CreateProcess (..), StdStream (..), interruptProcessGroupOf, proc, readCreateProcessWithExitCode, terminateProcess, waitForProcess, withCreateProcess)
import Test.Tasty (DependencyType (..), TestTree, sequentialTestGroup, withResource)
import Test.Tasty.HUnit (Assertion, assertBool, assertEqual, assertFailure, testCase)

import qualified Salmon.Builtin.Nodes.InitImage as InitImage
import Salmon.Reporter (silent)
import qualified SreBox.GuestFixtures as GuestFixtures
import SreBox.MinimalImage
import Test.Harness (podmanTrack)
import Test.InitCppSpec (compiled)
import Test.MinimalImageVmSpec hiding (tests)

tests :: TestTree
tests =
    withResource buildAll (either (const (pure ())) (removePathForcibly . snd)) $ \got ->
        let case' name act = testCase name (with (fmap fst <$> got) act)
         in sequentialTestGroup
                "a C++ service under salmon-init (Layer 3, qemu)"
                AllFinish
                [ case' "the guide's commands start each machine, and each answers; how large, how long" guideStarts
                , case' "the graph is printed before the boot, the service on the network" graphPrinted
                , case' "alone: as root; killed or asked to end, it is started again" (byHand Alone (comesBack' "user 0, "))
                , case' "in its limits: as a user without rights; killed or asked to end, it is started again" (byHand Limited (comesBack' "user 10000, process 1, "))
                , case' "in salmon's graph: started after the network" (byHand InGraph inOrder')
                , case' "in salmon's graph: without a network card the service is not started" noCard
                , case' "in salmon's graph: killed or asked to end, it is started again" (byHand InGraph (comesBack' "user 10000, process 1, "))
                , case' "in salmon's graph: the address is deleted, and comes back" (byHand InGraph addressReturns')
                , case' "alone, a deleted address is back when the service starts again" (byHand Alone addressOfAlone)
                , case' "in its limits, a deleted address stays away" (byHand Limited addressStaysAway)
                ]

data Way = Alone | Limited | InGraph
    deriving (Eq, Show, Bounded, Enum)

-- | What the guide calls the image's directory.
imageOf :: Way -> FilePath
imageOf w = case w of
    Alone -> "images/hello-plain"
    Limited -> "images/hello"
    InGraph -> "images/hello-salmon"

-- | The directory of 'buildFor' is the guide's home, and this the reader's copy.
home :: Built -> FilePath
home b = b.b_build.build_out

mine :: Built -> Build
mine b = b.b_build{build_out = home b </> "hello"}

buildAll :: IO (Either String (Built, FilePath))
buildAll = do
    static <- lookupEnv "SALMON_MACHINE_STATIC"
    tool <- GuestFixtures.lookupGuestBinary "salmon-minimal-image"
    gxx <- findExecutable "g++"
    case (static, tool, gxx) of
        (Nothing, _, _) -> pure (Left "SALMON_MACHINE_STATIC is not set to a static salmon-machine")
        (_, Nothing, _) -> pure (Left "no built salmon-minimal-image to run the guide with")
        (_, _, Nothing) -> pure (Left "no g++")
        (Just m, Just _, Just _) -> buildFor (RunBySalmon m) $ \b -> do
            begun <- getMonotonicTime
            makes <- filter (not . starts) <$> commands
            _ <- shell b "cd ~" (Text.unlines makes)
            ended <- getMonotonicTime
            note ("the guide's three images built in " <> seconds (ended - begun))
            compiled "test/fixtures/hand.cpp" (home b </> "hand")
            forM_ [minBound .. maxBound] $ \w -> do
                disk <- withHand b w
                showing (Text.pack (show w) <> ", with a hand") (\said -> diskOf disk said podmanTrack Serving (mine b))

{- | The image as it is served, and the hand where PID 1 looks for the
console's login.
-}
withHand :: Built -> Way -> IO DiskParts
withHand b w = do
    d <- readDeclaration b
    conf <- Text.readFile (home b </> "hello/salmon-init.conf")
    let (files, mounts) = case w of
            Alone -> (plainFiles (mine b) (PlainImage "hello" conf [ImageFile "/sbin/hello" (home b </> "hello/hello") "ours" True]), plainMounts)
            Limited -> (guestFilesWith Small Serving (mine b) d, mountPoints)
            InGraph -> (guestFilesWith b.b_supervisor Serving (mine b) d, mountPoints)
        path g = g.g_placement.placementTarget
        open g
            | path g == "/etc/salmon-init.conf", InitImage.Literal t <- g.g_placement.placementSource = g{g_placement = g.g_placement{InitImage.placementSource = InitImage.Literal (withConsole t)}}
            | otherwise = g
        hand = GuestFile (InitImage.Placement (InitImage.FromHostFile (home b </> "hand")) "/sbin/agetty" 0o755) "test/fixtures/hand.cpp"
    pure
        DiskParts
            { disk_name = "hello"
            , disk_dir = handDir b w
            , disk_kernel = (kernelDir (mine b), kernelNode)
            , disk_files = map open files <> [hand]
            , disk_mounts = mounts
            , disk_notes = []
            , disk_problems = []
            }
  where
    withConsole = Text.unlines . filter (not . ("command = none" `Text.isPrefixOf`)) . Text.lines
    kernelNode = kernel silent podmanTrack (mine b)

handDir :: Built -> Way -> FilePath
handDir b w = home b </> "by-hand" </> show w

readDeclaration :: Built -> IO Declaration
readDeclaration b = do
    d <- either assertFailure pure =<< Aeson.eitherDecodeFileStrict (home b </> "hello/hello.json")
    pure d{decl_files = [f{file_from = home b </> "hello" </> f.file_from} | f <- d.decl_files]}

-------------------------------------------------------------------------------
-- The guide

-- | Its blocks of commands but the ones that need no test: the clone and cabal's, and curl's.
commands :: IO [Text]
commands = do
    text <- Text.readFile guidePath
    let blocks = [fst (Text.breakOn "```" x) | x <- drop 1 (Text.splitOn "```sh\n" text)]
        kept = [x | x <- blocks, not (any (`Text.isInfixOf` x) ["cabal build", "curl "])]
    assertEqual "three starts" 3 (length (filter starts kept))
    pure kept

guidePath :: FilePath
guidePath = "../resources/init-cpp-service.md"

starts :: Text -> Bool
starts = ("./start.sh" `Text.isPrefixOf`)

-- | With the names that the guide's first commands give, and the home of the tests.
shellOf :: Built -> Text -> Text -> IO CreateProcess
shellOf b first script = do
    env' <- filter ((`notElem` ["HOME", "t", "m", "salmon"]) . fst) <$> getEnvironment
    real <- maybe (assertFailure "no HOME") pure =<< lookupEnv "HOME"
    tool <- maybe (assertFailure "no salmon-minimal-image") pure =<< GuestFixtures.lookupGuestBinary "salmon-minimal-image"
    machine <- case b.b_supervisor of
        RunBySalmon m -> pure m
        Small -> assertFailure "no salmon-machine"
    pure
        (proc "bash" ["-euo", "pipefail", "-c", Text.unpack (first <> "\n" <> script)])
            { env =
                Just $
                    env'
                        <> [("HOME", home b), ("t", tool), ("m", machine), ("salmon", b.b_build.build_source)]
                        -- the containers' store is found by the real home
                        <> [("XDG_DATA_HOME", real </> ".local/share"), ("XDG_CONFIG_HOME", real </> ".config")]
            }

shell :: Built -> Text -> Text -> IO String
shell b first script = do
    p <- shellOf b first script
    (code, out, err) <- readCreateProcessWithExitCode p ""
    unless (code == ExitSuccess) $ assertFailure ("the guide's commands: " <> lastOf out <> lastOf err)
    pure out
  where
    lastOf = reverse . take 3000 . reverse

guideStarts :: Built -> Assertion
guideStarts b = do
    scripts <- filter starts <$> commands
    forM_ (zip [minBound .. maxBound] scripts) $ \(w, script) -> do
        assertBool (show w <> " is started from " <> imageOf w) (Text.pack (imageOf w) `Text.isInfixOf` script)
        manifest <- readManifest (home b </> "hello" </> imageOf w </> "manifest.json")
        note (Text.pack (show w) <> ": image " <> tshow manifest.manifest_image_bytes <> " bytes; " <> Text.unwords [e.entry_path <> "=" <> tshow n | e <- manifest.manifest_entries, Just n <- [e.entry_bytes]])
        times <- forM [1 :: Int .. 5] $ \_ -> do
            let console = home b </> "console"
            p <- shellOf b "cd ~/hello" script
            withFile console WriteMode $ \h -> withCreateProcess p{std_in = CreatePipe, std_out = UseHandle h, create_group = True} $ \_ _ _ ph ->
                flip finally (interruptProcessGroupOf ph >> terminateProcess ph >> waitForProcess ph) $ do
                    begun <- getMonotonicTime
                    until' (show w <> " answers") 90 (isJust <$> ask 150 8080 "/health")
                    now <- getMonotonicTime
                    page <- ask 2000 8080 "/"
                    let who = if w == Alone then "user 0, " else "user 10000, process 1, "
                    assertBool (show page) (maybe False (\t -> "Hello from C++.\n" `Text.isPrefixOf` t && who `Text.isInfixOf` t) page)
                    pure (now - begun)
        said <- ByteString.readFile (home b </> "console")
        assertEqual "salmon is there in the third alone" (w == InGraph) ("salmon-machine: " `ByteString.isInfixOf` said)
        note (Text.pack (show w) <> ": power-on to first answer: " <> Text.intercalate ", " (map seconds times))

-- | It is the one the guide shows ("Test.InitCppSpec" looks at the edges).
graphPrinted :: Built -> Assertion
graphPrinted b = do
    trees <- filter ("run tree" `Text.isInfixOf`) <$> commands
    guide <- Text.readFile guidePath
    case trees of
        [script] -> do
            out <- Text.pack <$> shell b "cd ~/hello" script
            assertBool "the service stands on the network" ("under salmon-init\n  <- network\n" `Text.isInfixOf` out)
            assertBool ("the guide shows another graph than:\n" <> Text.unpack out) (("```\n" <> out <> "```\n") `Text.isInfixOf` guide)
        _ -> assertFailure "one command of the guide prints the graph"

-------------------------------------------------------------------------------
-- By hand

byHand :: Way -> (Guest -> Assertion) -> Built -> Assertion
byHand w act b = withSetup b (handSetup b w) $ \g -> do
    up g
    says g "the hand" 20 "hand: ready"
    act g

handSetup :: Built -> Way -> Setup
handSetup b w = (setup "hello" (if w == Alone then NoDisk else DiskWith [])){s_boots = Just (handDir b w </> "image.raw", kernelDir (mine b) </> "OVMF.fd"), s_host = False}

-- | A command on the console, and the hand's line about it.
tell :: Guest -> Text -> IO Text
tell g command = do
    before <- length <$> said
    g.g_type (Text.encodeUtf8 command <> "\n")
    until' ("the hand did: " <> Text.unpack command) 20 ((> before) . length <$> said)
    last <$> said
  where
    said = do
        text <- g.g_console
        pure [Text.strip (fst (Text.breakOn " ." (Text.decodeUtf8Lenient x))) | x <- after text, " ." `ByteString.isInfixOf` C8.takeWhile (/= '\n') x]
    after text = case ByteString.breakSubstring needle text of
        (_, rest) | ByteString.null rest -> []
        (_, rest) -> let x = ByteString.drop (ByteString.length needle) rest in C8.takeWhile (/= '\n') x : after x
    needle = "hand: " <> Text.encodeUtf8 (Text.unwords (take 2 (Text.words command))) <> ":"

-- | The process the service is, as root sees it.
service :: Guest -> IO Text
service g = do
    found <- Text.words <$> tell g "find hello"
    case found of
        [pid] -> pure pid
        _ -> assertFailure ("not one service: " <> show found)

-- | Every wait until the hand and then the service answers, from a kill on.
comesBack' :: Text -> Guest -> Assertion
comesBack' who g = do
    pageIs "at first"
    forM_ ["9", "15"] $ \signal -> do
        old <- service g
        endings <- saidEnding
        begun <- getMonotonicTime
        killed <- tell g ("kill hello " <> signal)
        assertEqual "it was killed" old killed
        -- the hand's typing takes half a second of its own
        up g
        ended <- getMonotonicTime
        until' "another process" 10 ((`notElem` ["", old]) <$> tell g "find hello")
        pageIs "again"
        -- its line may be on its way to the console still
        if signal == "15"
            then until' "it said that it ends" 5 (or . zipWith (<) endings <$> saidEnding)
            else saidEnding >>= assertEqual "it could not say that it ends" endings
        note ("signal " <> signal <> ": it answers again within " <> seconds (ended - begun))
  where
    -- by either half of "hello: SIGTERM, ending": with several writers the serial console was seen to double a letter
    saidEnding = (\text -> map (`count` text) ["hello: SIGTERM", ", ending"]) <$> g.g_console
    -- page 1: a process that has answered nobody yet
    pageIs when' = do
        page <- ask 2000 g.g_port "/"
        assertBool (when' <> ": " <> show page) (maybe False (\t -> who `Text.isInfixOf` t && ", page 1\n" `Text.isSuffixOf` t) page)

inOrder' :: Guest -> Assertion
inOrder' g = do
    says g "it listens" 10 "hello: listening on 8080"
    text <- g.g_console
    let order = map (\needle -> ByteString.length (fst (ByteString.breakSubstring needle text))) ["bringing eth0 up", "adding 10.0.2.15/24 to eth0", "setting the default route through 10.0.2.2", "the job is started", "hello: listening on 8080"]
    assertBool ("each once there: " <> show order) (all (< ByteString.length text) order)
    assertEqual "in this order" (sort order) order

{- | The order on the console would be the same by luck, as the network takes no
time. Here it never comes: salmon waits ten seconds for the card, and gives up.
-}
noCard :: Built -> Assertion
noCard b = withSetup b (handSetup b InGraph){s_network = without} $ \g -> do
    says g "the hand" 90 "hand: ready"
    threadDelay 30000000
    tell g "find hello" >>= assertEqual "no service" ""
    text <- g.g_console
    assertBool "salmon tried" ("eth0" `ByteString.isInfixOf` text)
    assertBool "and started nothing" (not ("the job is started" `ByteString.isInfixOf` text))
  where
    without args = case args of
        option : value : rest
            | any (`Text.isPrefixOf` value) ["user,id=net", "virtio-net-pci,"] -> without rest
            | otherwise -> option : without (value : rest)
        _ -> args

-- | Just after power-on, and when salmon has had nothing to do for a while and looks less often.
addressReturns' :: Guest -> Assertion
addressReturns' g = do
    old <- service g
    first <- goneFor
    threadDelay 45000000
    later <- goneFor
    note ("the address was gone for " <> seconds first <> " just after power-on, and for " <> seconds later <> " after 45 s of calm")
    service g >>= assertEqual "the service was not started again" old
  where
    goneFor = do
        added <- count "adding 10.0.2.15/24" <$> g.g_console
        routed <- count "setting the default route" <$> g.g_console
        begun <- getMonotonicTime
        unaddress g
        until' "salmon put the address back" 90 ((> added) . count "adding 10.0.2.15/24" <$> g.g_console)
        until' "it answers" 10 (isJust <$> ask 1000 g.g_port "/health")
        ended <- getMonotonicTime
        until' "and the route" 90 ((> routed) . count "setting the default route" <$> g.g_console)
        pure (ended - begun)

unaddress :: Guest -> IO ()
unaddress g = tell g "unaddress eth0" >>= assertEqual "it is deleted" "ok"

addressOfAlone :: Guest -> Assertion
addressOfAlone g = do
    addressStaysAway g
    _ <- tell g "kill hello 9"
    up g

addressStaysAway :: Guest -> Assertion
addressStaysAway g = do
    unaddress g
    answers <- forM [1 :: Int .. 20] $ \_ -> threadDelay 500000 >> ask 500 g.g_port "/health"
    assertBool "nobody answers there" (all isNothing answers)

count :: ByteString.ByteString -> ByteString.ByteString -> Int
count needle t = case ByteString.breakSubstring needle t of
    (_, rest) | ByteString.null rest -> 0
    (_, rest) -> 1 + count needle (ByteString.drop 1 rest)

tshow :: (Show a) => a -> Text
tshow = Text.pack . show
