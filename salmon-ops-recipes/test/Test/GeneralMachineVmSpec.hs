{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | Layer 3: the general machine ("SreBox.SmallMachine.Keeper") under qemu,
with a registry and a status sink on the host. Its image names no program:
all of them come out of a signed declaration.

Asked for with @SALMON_TEST_VMS=1@; needs what "Test.SmallMachineVmSpec"
needs, the static @salmon-machine@ among it.
-}
module Test.GeneralMachineVmSpec (tests) where

import Control.Concurrent (threadDelay)
import Control.Exception (finally)
import Control.Monad (forM, forM_, unless, when)
import qualified Data.Aeson as Aeson
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Char8 as C8
import Data.IORef (writeIORef)
import Data.List (sort)
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Text.IO as Text
import Data.Time.Clock (getCurrentTime)
import GHC.Clock (getMonotonicTime)
import System.Directory (createDirectoryIfMissing, removePathForcibly)
import System.Environment (getEnvironment, lookupEnv)
import System.Exit (ExitCode (..))
import System.FilePath (takeFileName, (</>))
import System.IO (IOMode (WriteMode), withFile)
import System.Process (CreateProcess (..), StdStream (..), interruptProcessGroupOf, proc, readCreateProcessWithExitCode, terminateProcess, waitForProcess, withCreateProcess)
import Test.Tasty (DependencyType (..), TestTree, sequentialTestGroup, testGroup, withResource)
import Test.Tasty.HUnit (Assertion, assertBool, assertEqual, assertFailure, testCase)

import qualified Salmon.Actions.Follow.Signature as Signature
import qualified SreBox.GuestFixtures as GuestFixtures
import SreBox.MinimalImage
import SreBox.SmallMachine.Publish
import SreBox.SmallMachine.Store (formatStore)
import Test.GeneralMachine
import Test.Harness (podmanTrack, runUp, withTempDir)
import Test.MinimalImageVmSpec hiding (tests)

tests :: TestTree
tests =
    withResource buildAll (either (const (pure ())) (removePathForcibly . snd)) $ \got ->
        let case' name act = testCase name (with (fmap fst <$> got) act)
         in sequentialTestGroup
                "general machine (Layer 3, qemu)"
                AllFinish
                [ case' "blank, two programs, an update, refusals, a way back, a restart without the registry" story
                , case' "without a store a restart waits for the registry" noStore
                , case' "the image has no program: its files are the declared ones" onlyDeclared
                , case' "a folder with its libraries: a program that is not static" folder
                , testGroup
                    "each protection holds, and is missed where it is left out"
                    [case' (Text.unpack p.name) (holds p) | p <- [p | p <- protections, p.name /= networkName] <> [ports, neighbour]]
                , testGroup "the guide" [case' "its commands build a machine, publish a program and see it run" guide]
                ]

networkName :: Text
networkName = "packets come in to one port and go out to one address"

buildAll :: IO (Either String (Built, FilePath))
buildAll = do
    static <- lookupEnv "SALMON_MACHINE_STATIC"
    case static of
        Nothing -> pure (Left "SALMON_MACHINE_STATIC is not set to a static salmon-machine")
        Just s -> buildFor (RunBySalmon s) $ \b -> do
            -- the programs that are published
            showing "the programs" (\r -> programs r podmanTrack b.b_build)
            forM_ [Serving, ForTests] $ \f -> showing "the general image" (\r -> generalImage s r podmanTrack f b.b_build)

-------------------------------------------------------------------------------
-- A registry, and a machine that follows it

data Registry = Registry
    { r_dir :: FilePath
    , r_files :: Files
    , r_key :: Aeson.Value
    , r_private :: FilePath
    , r_home :: FilePath
    }

withRegistry :: (Registry -> IO a) -> IO a
withRegistry act = withTempDir $ \home -> do
    (key, public) <- aKey (home </> "key")
    let dir = home </> "registry"
    createDirectoryIfMissing True dir
    servingFiles dir $ \files -> act (Registry dir files public key home)

aKey :: FilePath -> IO (FilePath, Aeson.Value)
aKey path = do
    key <- Signature.generateKeyPair
    Signature.writeKeyPair path key
    pure (path, fromMaybe Aeson.Null (Aeson.decodeStrict (Text.encodeUtf8 (Signature.publicKeyText (Signature.publicKey key)))))

-- | A file of so many bytes at most, and how often it asks.
space, every :: Int
space = 16 * 1024 * 1024
every = 5

follow :: Built -> Registry -> Following
follow b r = Following ("http://10.0.2.2:" <> tshow r.r_files.files_port) "web" [r.r_key] (Just ("http://10.0.2.2:" <> tshow b.b_sink <> "/status")) "general" every space

machineOf :: Built -> Registry -> Maybe FilePath -> Flavour -> [Text] -> Setup
machineOf b r store flavour weaken =
    (setup "general" (DiskWith weaken))
        { s_boots = Just (generalImageDir flavour b.b_build </> "image.raw", generalKernelDir b.b_build </> "OVMF.fd")
        , s_follow = Just (follow b r)
        , s_store = store
        , s_guest_ports = (8081, 8082, 9090)
        , s_memory_mb = 512
        }

aStore :: Registry -> IO FilePath
aStore r = do
    let path = r.r_home </> "store.img"
    formatStore path (64 * 1024 * 1024)
    pure path

-- | The words' program answers with its version.
words' :: Built -> Text -> Source
words' b v =
    Source v [SourceFile "/job/probe" (programsDir b.b_build </> "for-tests" </> "salmon-probe-job") True] (aProgram "words" 1 ["/job/probe", "8081", v]) [] 8000

primes :: Built -> Source
primes b = Source "1.0" [SourceFile (f.file_path) f.file_from True | f <- take 1 d.decl_files] ((aProgram "primes" 2 [f' , "8082"]){image_job = job}) [] 8000
  where
    d = standIn b.b_build
    f' = head' d.decl_spec.image_job.job_argv
    head' = fromMaybe "" . listToMaybe
    job = (aProgram "primes" 2 [f', "8082"]).image_job

declare :: Registry -> [Source] -> IO ()
declare r = declareWith r r.r_private

declareWith :: Registry -> FilePath -> [Source] -> IO ()
declareWith r key sources = do
    now <- getCurrentTime
    p <- either (assertFailure . show) pure =<< publication r.r_dir "web" key ("web@" <> tshow now) now sources
    runUp (publish p) >>= assertBool "published"

saysWord :: Int -> Text -> IO Bool
saysWord port v = (== Just (v <> "\n")) <$> ask 1000 port "/word"

both :: Guest -> Text -> IO ()
both g v = do
    until' ("the words are " <> Text.unpack v) 90 (saysWord g.g_port v)
    until' "the primes answer" 90 (isJust <$> ask 1000 g.g_second "/health")

-- | A member of one program's status.
status :: Guest -> Text -> [Text] -> IO (Maybe Aeson.Value)
status g name path = do
    ps <- latest g ["machine", "programs"]
    pure $ case ps of
        Just (Aeson.Array vs) -> listToMaybe [x | v <- foldr (:) [] vs, field ["name"] v == Just (Aeson.String name), Just x <- [field path v]]
        _ -> Nothing

-- | The status gives this reason, there.
reason :: Guest -> String -> IO (Maybe Aeson.Value) -> Text -> IO ()
reason _ what look why = do
    until' (what <> ": " <> Text.unpack why) 60 (maybe False (\v -> case v of Aeson.String t -> why `Text.isInfixOf` t; _ -> False) <$> look)
    look >>= note . ((Text.pack what <> ": ") <>) . Text.pack . show

-- | The starts of a program that the console tells of, with their process ids.
starts :: Guest -> Text -> IO [ByteString.ByteString]
starts g name = filter (Text.encodeUtf8 (name <> ": the job is started") `ByteString.isInfixOf`) . C8.lines <$> g.g_console

since :: Double -> IO Double
since begun = subtract begun <$> getMonotonicTime

-------------------------------------------------------------------------------

story :: Built -> Assertion
story b = withRegistry $ \r -> do
    store <- aStore r
    declare r [words' b "one", primes b]
    let machine = machineOf b r (Just store) Serving []
        declared v = declare r [words' b v, primes b]
    withSetup b machine $ \g -> do
        both g "one"
        first <- since g.g_begun
        note ("power-on, empty store, to both programs answering: " <> seconds first)
        said <- g.g_console
        note ("what it said until then:\n" <> Text.unlines [Text.take 200 l | l <- Text.lines (Text.decodeUtf8Lenient said), any (`Text.isInfixOf` l) ["salmon-machine:", "serve:", "salmon-minimal:"]])
        assertBool "each at its first start, though they start at once" (not (any (`ByteString.isInfixOf` said) ["!!! not started", "is given up"]))
        ask 5000 g.g_second "/primes?upto=1000" >>= assertEqual "it computes" (Just "168\n")
        [untouched] <- starts g "primes"

        times <- forM ["two", "three", "four", "five", "six"] $ \v -> do
            begun <- getMonotonicTime
            declared v
            until' "the new version answers" 60 (saysWord g.g_port v)
            since begun
        note ("asking every " <> tshow every <> " s: publishing to the new version answering: " <> Text.intercalate ", " (map seconds times))
        starts g "primes" >>= assertEqual "the other goes on in the same process" [untouched]

        -- nobody whose key the machine has signed this
        (strange, _) <- aKey (r.r_home </> "strange")
        declareWith r strange [words' b "stranger"]
        reason g "a bad signature" (latest g ["machine", "refused_declaration", "why"]) "sign"
        saysWord g.g_port "six" >>= assertBool "as before"

        -- more than the machine has space for
        ByteString.writeFile (r.r_home </> "large") (ByteString.replicate (space + 1) 7)
        declare r [(words' b "large"){source_files = SourceFile "/job/large" (r.r_home </> "large") False : (words' b "large").source_files}, primes b]
        reason g "too large" (latest g ["machine", "refused_declaration", "why"]) "too large"
        saysWord g.g_port "six" >>= assertBool "as before"

        -- other bytes under the digest's name, as many
        probe' <- ByteString.readFile (programsDir b.b_build </> "for-tests" </> "salmon-probe-job")
        ByteString.writeFile (r.r_home </> "changed") (probe' <> "changed")
        now <- getCurrentTime
        evil <- either (assertFailure . show) pure =<< publication r.r_dir "web" r.r_private "web@evil" now [(words' b "evil"){source_files = [SourceFile "/job/probe" (r.r_home </> "changed") True]}, primes b]
        runUp (publish evil) >>= assertBool "published"
        forM_ (take 1 [d | (d, from) <- evil.pub_files, from == r.r_home </> "changed"]) $ \d ->
            ByteString.writeFile (r.r_dir </> "programs" </> Text.unpack d) (probe' <> "CHANGED")
        reason g "a wrong digest" (status g "words" ["problem"]) "its sha256 is"
        saysWord g.g_port "six" >>= assertBool "as before"

        -- starts, and is never well
        declared "sick"
        until' "it is tried" 60 ((> 0) . length . filter ("words: sick, on trial" `ByteString.isInfixOf`) . C8.lines <$> g.g_console)
        reason g "never healthy" (status g "words" ["refused", "why"]) "not healthy within 8000 ms"
        until' "the version before is back" 60 (saysWord g.g_port "six")
        starts g "primes" >>= assertEqual "the other goes on in the same process, through all of it" [untouched]

        -- the registry goes away, and the machine's power
        writeIORef r.r_files.files_there False
        begun <- getMonotonicTime
        g.g_reset
        until' "the machine is gone" 20 (isNothing <$> ask 300 g.g_second "/health")
        both g "six"
        note . ("reset without a registry to both programs answering: " <>) . seconds =<< since begun
        threadDelay 12000000
        saysWord g.g_port "six" >>= assertBool "the refused version is not tried again"
        status g "words" ["refused", "version"] >>= assertEqual "and is still known" (Just "sick")

        writeIORef r.r_files.files_there True
        back <- getMonotonicTime
        declare r [words' b "seven"]
        until' "it hears of a new version again" 120 (saysWord g.g_port "seven")
        note . ("the registry is back, to its new version answering: " <>) . seconds =<< since back
        until' "the one that is declared no more is stopped" 30 (isNothing <$> ask 300 g.g_second "/health")
        until' "and out of the status" 30 (isNothing <$> status g "primes" [])

    -- power off, and on again: only the store is the same
    writeIORef r.r_files.files_there False
    withSetup b machine $ \g -> do
        until' "from the store" 90 (saysWord g.g_port "seven")
        note . ("power-on without a registry to the program answering: " <>) . seconds =<< since g.g_begun
        ask 300 g.g_second "/health" >>= assertBool "the removed one stays away" . isNothing

noStore :: Built -> Assertion
noStore b = withRegistry $ \r -> do
    declare r [words' b "one", primes b]
    withSetup b (machineOf b r Nothing Serving []) $ \g -> do
        both g "one"
        until' "the status says so" 30 (maybe False (/= Aeson.Null) <$> latest g ["machine", "not_kept"])
        writeIORef r.r_files.files_there False
        g.g_reset
        until' "nothing runs" 60 (isNothing <$> ask 300 g.g_port "/word")
        threadDelay 20000000
        ask 300 g.g_port "/word" >>= assertBool "nor later" . isNothing
        writeIORef r.r_files.files_there True
        both g "one"

onlyDeclared :: Built -> Assertion
onlyDeclared b = do
    manifest <- readManifest (generalImageDir Serving b.b_build </> "manifest.json")
    note ("the general image: " <> tshow manifest.manifest_image_bytes <> " bytes; " <> Text.unwords [e.entry_path <> "=" <> tshow n | e <- manifest.manifest_entries, Just n <- [e.entry_bytes]])
    let image' = [e.entry_path | e <- manifest.manifest_entries, isJust e.entry_sha256, not ("boot:" `Text.isPrefixOf` e.entry_path)]
    assertBool ("no program: " <> show image') (not (any ("/job" `Text.isPrefixOf`) image'))
    withRegistry $ \r -> do
        declare r [words' b "one", primes b]
        withSetup b (machineOf b r Nothing Serving []) $ \g -> do
            both g "one"
            seen <- job' g "/files"
            assertEqual "a program sees the image's files and its own" (sort ("/job/probe" : image')) (sort [last (Text.words l) | l <- seen, "100" `Text.isPrefixOf` l])

-- | This machine's own @sleep@, with the loader and libc beside it.
folder :: Built -> Assertion
folder b = do
    (code, out, _) <- readCreateProcessWithExitCode (proc "ldd" ["/usr/bin/sleep"]) ""
    let libraries = [w | l <- lines out, w@('/' : _) <- take 1 (filter ((== "/") . take 1) (words l))]
    assertEqual "ldd" ExitSuccess code
    withRegistry $ \r -> do
        let place p = if "ld-linux" `Text.isInfixOf` Text.pack p then "/job/lib/loader" else "/job/lib/" <> takeFileName p
            s = aProgram "folder" 3 ["/job/lib/loader", "--library-path", "/job/lib", "/job/bin/sleep", "100000"]
            files = SourceFile "/job/bin/sleep" "/usr/bin/sleep" True : [SourceFile (place l) l True | l <- libraries]
        declare r [Source "1" files s{image_job = s.image_job{job_port = Nothing, job_health = Nothing}} [] 3000, primes b]
        withSetup b (machineOf b r Nothing Serving []) $ \g -> do
            until' "it is well after its time" 90 (("folder: 1 is well" `ByteString.isInfixOf`) <$> g.g_console)
            threadDelay 5000000
            length <$> starts g "folder" >>= assertEqual "started once" 1

-------------------------------------------------------------------------------
-- Protections

{- | The probe as the other images have it, as one of two programs: the checks
of "Test.MinimalImageVmSpec" are these machines' too.
-}
probes :: Built -> [Source]
probes b =
    [ Source "1" [SourceFile "/job/probe" f.file_from True | f <- take 1 d.decl_files] d.decl_spec{image_status = Status 5000 Nothing} ["token"] 8000
    , (words' b "neighbour"){source_secrets = ["token"]}
    ]
  where
    d = probe b

holds :: Protection -> Built -> Assertion
holds p b = withRegistry $ \r -> do
    declare r (probes b)
    let run flavour weaken = withSetup b (machineOf b r Nothing flavour weaken){s_guest_ports = (8080, 8081, 9090)} $ \g -> do
            until' "the neighbour answers" 90 (saysWord g.g_second "neighbour")
            up g
            p.wrong b g
    run Serving [] >>= assertEqual "as it is served" []
    forM_ p.leftOut $ \w -> do
        found <- run ForTests [w]
        note (p.name <> ", without " <> w <> ": " <> Text.intercalate "; " (take 6 found))
        when (null found) $ assertFailure ("nothing is found wrong without " <> Text.unpack w)

-- | Its own port, the declared address, and nothing else: not the neighbour's
-- port either, over the loopback or its own address.
ports :: Protection
ports = Protection "a program listens on its own port and talks to what is declared, not to its neighbour" ["rules", "ports"] $ \b g -> do
    let to a = job' g ("/connect?to=" <> a)
        here n = "10.0.2.2:" <> tshow (n :: Int)
    good <- to (here b.b_open)
    others <- forM [here b.b_closed, here b.b_sink, "10.0.2.3:53", "127.0.0.1:8081", "10.0.2.15:8081"] $ \a -> (,) a <$> to a
    opened <- job' g "/listen?port=9090"
    outside <- ask 2000 g.g_ssh "/"
    pure $
        ["the declared address does not answer: " <> Text.unwords good | "tcp ok" `notElem` good]
            <> ["went to " <> a <> ": " <> l | (a, ls) <- others, l <- ls, " ok" `Text.isSuffixOf` l]
            <> ["no answer about " <> a | (a, ls) <- others, null ls]
            <> ["another port was opened" | "listen ok" `elem` opened]
            <> ["and answers from outside" | isJust outside]

-- | Two programs at once, one of which does its worst.
neighbour :: Protection
neighbour = Protection "a program does not see its neighbour's files, processes or secrets, nor starve it" ["processes", "limits"] $ \_ g -> do
    before <- starts g "words"
    files <- job' g "/files"
    seen <- job' g "/processes"
    mine <- job' g "/status"
    theirs <- maybe [] Text.lines <$> ask 5000 g.g_second "/status"
    forked <- job' g "/fork?times=100"
    _ <- job' g "/allocate?mb=200"
    until' "it comes back" 60 (isJust <$> ask 300 g.g_port "/health")
    there <- saysWord g.g_second "neighbour"
    after <- starts g "words"
    let uid = listToMaybe . filter ("Uid:" `Text.isPrefixOf`)
    pure $
        ["sees " <> l | l <- files, any (`Text.isInfixOf` l) ["/run/salmon", "words", "/machine.json"]]
            <> ["sees more than itself: " <> l | l <- seen, l /= "end", not ("visible 1 " `Text.isPrefixOf` l)]
            <> ["the same user" | uid mine == uid theirs]
            <> ["forked on and on" | "fork EAGAIN" `notElem` forked]
            <> ["the neighbour is gone" | not there || before /= after || length before /= 1]

-------------------------------------------------------------------------------

{- | Runs the commands of the guide's section, as they are written there, from
the checkout; @t@, @m@ and @f@ are the three programs, which its first lines
build.
-}
guide :: Built -> Assertion
guide b = do
    text <- Text.readFile (b.b_build.build_source </> "resources" </> "minimal-image.md")
    let section = fst (Text.breakOn "\n## Look after it" (snd (Text.breakOn "## A machine that runs what it is told to" text)))
        blocks = [Text.unlines (drop 1 (Text.lines x)) | (i, x) <- zip [0 :: Int ..] (Text.splitOn "```" section), odd i]
    t <- GuestFixtures.lookupGuestBinary "salmon-minimal-image"
    f <- GuestFixtures.lookupGuestBinary "salmon-fleet"
    case (t, f, blocks, b.b_supervisor) of
        (Just tool, Just fleet, [_, make, serve, declaration, publishing, start, look], RunBySalmon m) -> withTempDir $ \home -> do
            env' <- filter ((`notElem` ["HOME", "t", "m", "f"]) . fst) <$> getEnvironment
            Just real <- lookupEnv "HOME"
            let sh script = (proc "bash" ["-euo", "pipefail", "-c", "cd " <> show b.b_build.build_source <> "; " <> Text.unpack script]){env = Just (env' <> [("HOME", home), ("t", tool), ("m", m), ("f", fleet), ("XDG_DATA_HOME", real </> ".local/share"), ("XDG_CONFIG_HOME", real </> ".config")])}
                done what script = do
                    (code, out, err) <- readCreateProcessWithExitCode (sh script) ""
                    unless (code == ExitSuccess) $ assertFailure ("the guide's " <> what <> ": " <> lastOf out <> lastOf err)
                    pure (Text.pack out)
                beside name script act = withFile (home </> name) WriteMode $ \h ->
                    withCreateProcess (sh script){std_in = CreatePipe, std_out = UseHandle h, std_err = UseHandle h, create_group = True} $ \_ _ _ ph ->
                        flip finally (interruptProcessGroupOf ph >> terminateProcess ph >> waitForProcess ph) $ act
            _ <- done "build" make
            Text.writeFile (home </> "general" </> "primes.json") declaration
            beside "registry" serve $ do
                _ <- done "publishing" publishing
                beside "console" start $ do
                    until' "the guide's program answers" 120 (isJust <$> ask 500 8081 "/health")
                    ask 5000 8081 "/primes?upto=1000" >>= assertEqual "it computes" (Just "168\n")
                    until' "the guide's look shows it" 60 (("primes" `Text.isInfixOf`) <$> done "look" look)
                    done "look" look >>= note
        (Nothing, _, _, _) -> note "SKIPPED: no built salmon-minimal-image to run the guide with"
        (_, Nothing, _, _) -> note "SKIPPED: no built salmon-fleet to run the guide with"
        (_, _, bs, _) -> assertFailure ("the guide has " <> show (length bs) <> " blocks of commands there")
  where
    lastOf = reverse . take 3000 . reverse

tshow :: (Show a) => a -> Text
tshow = Text.pack . show

