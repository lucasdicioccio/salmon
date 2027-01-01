{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | Layer 3: builds the images of "SreBox.MinimalImage" and starts them under
qemu, with nothing of the host's but user networking (no root, no bridge).

Every protection has a check here that lists what is wrong. On an image as it
is served the list is empty. The same check then runs against a machine whose
supervisor was told to leave that one protection out (a supervisor built for
that, and only in the test's image), and there the list must not be empty: a
check that cannot fail shows nothing.

Asked for with @SALMON_TEST_VMS=1@; needs rootless podman, @qemu-system-x86_64@
and the network (the build downloads its pinned inputs). It builds everything
twice, in a temporary directory: expect some 3 GB of disk and ten minutes.
-}
module Test.MinimalImageVmSpec (
    tests,

    -- * For "Test.SmallMachineVmSpec"
    Built (..),
    Guest (..),
    Disk (..),
    Setup (..),
    Protection (..),
    buildFor,
    built,
    showing,
    probe,
    weakProbe,
    setup,
    withSetup,
    with,
    protections,
    ask,
    job',
    up,
    decode,
    quietPorts,
    until',
    says,
    latest,
    field,
    note,
    seconds,
    comesBack,
    secretNowhere,
) where

import Control.Concurrent (forkIO, killThread, threadDelay)
import Control.Concurrent.Async (forConcurrently)
import Control.Exception (IOException, SomeException, bracket, finally, onException, throwIO, try)
import Control.Monad (forM, forM_, forever, unless, void, when)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Char8 as C8
import Data.IORef (atomicModifyIORef', newIORef, readIORef)
import Data.List (sort)
import Data.Maybe (isJust, isNothing)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Text.Encoding.Error as Text
import GHC.Clock (getMonotonicTime, getMonotonicTimeNSec)
import qualified Network.Socket as Socket
import qualified Network.Socket.ByteString as SocketBS
import System.Directory (createDirectoryIfMissing, findExecutable, makeAbsolute, removePathForcibly)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
import System.IO.Temp (createTempDirectory, getCanonicalTemporaryDirectory)
import System.Process (CreateProcess (..), proc, readCreateProcessWithExitCode, terminateProcess, waitForProcess, withCreateProcess)
import System.Timeout (timeout)
import Test.Tasty (DependencyType (..), TestTree, sequentialTestGroup, testGroup, withResource)
import Test.Tasty.HUnit (Assertion, assertBool, assertEqual, assertFailure, testCase)

import qualified Salmon.Actions.UpDown as UpDown
import Salmon.Builtin.Extension (Op)
import Salmon.Builtin.Nodes.Binary (detachedStdin)
import qualified Salmon.Builtin.Nodes.Binary as Binary
import qualified Salmon.Builtin.Nodes.Podman as Podman
import qualified Salmon.Builtin.Nodes.Qemu as Qemu
import Salmon.Op.Actions (Act (..))
import Salmon.Reporter (Reporter, ReporterM (..))
import SreBox.MinimalImage
import Test.Harness (freeTcpPort, kvmUsable, podmanTrack, runUpCapturing, vmTierOptInSkip, vmTierOptedIn, withSocketDir, withTempDir)

tests :: TestTree
tests =
    withResource buildAll (either (const (pure ())) (removePathForcibly . snd)) $ \got ->
        sequentialTestGroup
            "minimal image (Layer 3, qemu)"
            AllFinish
            [ testCase "the guest's programs pass their own tests" (with (fmap fst <$> got) programTests)
            , testCase "two builds from the same inputs are the same image" (with (fmap fst <$> got) sameTwice)
            , testCase "the job sees the declared files and no other: no shell, no login" (with (fmap fst <$> got) (serving onlyDeclared))
            , testCase "nothing answers on the console" (with (fmap fst <$> got) (serving silentConsole))
            , testCase "the rules are there before the network, the network before the job" (with (fmap fst <$> got) (serving inOrder))
            , testGroup "each protection holds, and is missed where it is left out" [testCase (Text.unpack p.name) (with (fmap fst <$> got) (holds p)) | p <- protections]
            , testCase "secrets are in no image, command line, console or status" (with (fmap fst <$> got) (serving secretNowhere))
            , testCase "a reboot forgets what was written" (with (fmap fst <$> got) (serving forgets))
            , testCase "a job that ends, hangs or eats its memory comes back; the machine stays" (with (fmap fst <$> got) (serving comesBack))
            , testCase "a full scratch space and a flood of lines are seen outside" (with (fmap fst <$> got) (serving fullIsSeen))
            , testCase "a machine without its disk says so, and serves nothing" (with (fmap fst <$> got) noMachineDisk)
            , testCase "a serving image cannot be told to leave anything out" (with (fmap fst <$> got) refusesWeaken)
            , testCase "PID 1 starts a supervisor that dies again, and the job with it" (with (fmap fst <$> got) supervisorDies)
            , testCase "the stand-in under load, and how long a start takes" (with (fmap fst <$> got) standInLoad)
            ]

-------------------------------------------------------------------------------
-- What all the cases share

data Built = Built
    { b_qemu :: FilePath
    , b_build :: Build
    , b_open :: Int
    -- ^ a port of the host's that the job may talk to, and one it may not
    , b_closed :: Int
    , b_sink :: Int
    , b_supervisor :: Supervisor
    }

-- | 'Left' says why the cases are skipped.
with :: IO (Either String Built) -> (Built -> Assertion) -> Assertion
with getBuilt act = getBuilt >>= either (hPutStrLn stderr . ("SKIPPED: minimal image: " <>)) act

buildAll :: IO (Either String (Built, FilePath))
buildAll = buildFor Small $ \b -> forM_ [(Serving, standIn b.b_build), (Serving, probe b), (ForTests, weakProbe b)] $ \(f, d) -> built b f d

-- | The ports and the directory, and then the images; or why there are none.
buildFor :: Supervisor -> (Built -> IO ()) -> IO (Either String (Built, FilePath))
buildFor supervisor make = do
    optedIn <- vmTierOptedIn
    qemu <- findExecutable "qemu-system-x86_64"
    podman <- findExecutable "podman"
    case qemu of
        _ | not optedIn -> pure (Left vmTierOptInSkip)
        Nothing -> pure (Left "no qemu-system-x86_64")
        _ | podman == Nothing -> pure (Left "no podman")
        Just q -> do
            source <- makeAbsolute ".."
            tmp <- getCanonicalTemporaryDirectory
            dir <- createTempDirectory tmp "salmon-minimal-image"
            (open, closed, sink) <- (,,) <$> port <*> port <*> port
            let b = Built q (Build source dir) open closed sink supervisor
            make b `onException` removePathForcibly dir
            pure (Right (b, dir))
  where
    port = read . Text.unpack <$> freeTcpPort

built :: Built -> Flavour -> Declaration -> IO ()
built b flavour d = showing d.decl_spec.image_name (\said -> imageWith b.b_supervisor said podmanTrack flavour b.b_build d)

-- | Builds a disk, saying what it does.
showing :: Text -> (Reporter Report -> Op) -> IO ()
showing name make = do
    begun <- getMonotonicTime
    trace <- runUpCapturing (make said)
    ended <- getMonotonicTime
    let failures = [Text.unpack act.shorthand <> ": " <> show e | UpDown.Failed act e <- trace]
    unless (null failures) $ assertFailure ("not built: " <> Text.unpack name <> ": " <> unlines failures)
    note (name <> " built in " <> seconds (ended - begun))
  where
    said = reportBoth $ \r -> case r of
        Made p size digest -> note (Text.pack p <> ": " <> Text.pack (show size) <> " bytes, sha256 " <> digest)
        Ran what t -> command' what t
        Tools (Podman.BuildImageFrom _ t) -> command' "tools" t
        Tools _ -> pure ()
    command' what t = case t of
        Binary.Requested _ t' -> command' what t'
        Binary.CommandOutput _ _ l -> note (what <> ": " <> decode l)
        Binary.CommandStopped _ code out err
            | code /= ExitSuccess -> note (what <> ": " <> Text.pack (show code) <> "\n" <> decode (ByteString.takeEnd 4000 out) <> decode (ByteString.takeEnd 4000 err))
        _ -> pure ()

reportBoth :: (Report -> IO ()) -> Reporter Report
reportBoth = ReporterM

note :: Text -> IO ()
note = hPutStrLn stderr . Text.unpack . ("minimal image: " <>)

seconds :: Double -> Text
seconds s = Text.pack (show (fromIntegral (round (s * 1000) :: Int) / 1000 :: Double)) <> " s"

decode :: ByteString.ByteString -> Text
decode = Text.decodeUtf8With Text.lenientDecode

-- | The stand-in's declaration around the job that tries things.
probe :: Built -> Declaration
probe b =
    Declaration
        { decl_spec =
            s
                { image_name = "probe"
                , image_job = s.image_job{job_argv = ["/job/probe", "8080"], job_env = [("GREETING", "hello")]}
                , image_outgoing = [Outgoing "10.0.2.2/32" Tcp b.b_open]
                , image_status = Status 5000 (Just (Sink "10.0.2.2" b.b_sink "/status"))
                }
        , decl_files =
            [ ImageFile "/job/probe" (programsDir b.b_build </> "for-tests" </> "salmon-probe-job") "rs/salmon-minimal, src/bin/probe.rs" True
            , ImageFile "/etc/resolv.conf" (b.b_build.build_source </> "rs" </> "Cargo.toml") "any file will do" False
            ]
        }
  where
    s = (standIn b.b_build).decl_spec

weakProbe :: Built -> Declaration
weakProbe b = d{decl_spec = d.decl_spec{image_name = "probe-weak"}}
  where
    d = probe b

-------------------------------------------------------------------------------
-- A running machine

data Guest = Guest
    { g_port :: Int
    -- ^ of the job, here
    , g_second :: Int
    -- ^ what is behind port 9090, and 22
    , g_ssh :: Int
    , g_console :: IO ByteString.ByteString
    , g_type :: ByteString.ByteString -> IO ()
    , g_reset :: IO ()
    , g_statuses :: IO [Aeson.Value]
    -- ^ what the sink was sent, oldest first
    , g_begun :: Double
    }

secretText :: Text
secretText = "zebra-quartz-41975"

data Disk = NoDisk | DiskWith [Text]

{- | Starts an image, with the sink and the two ports of the host's served, and
takes everything away again.
-}
withMachine :: Built -> Text -> Disk -> (Guest -> IO a) -> IO a
withMachine b name disk = withSetup b (setup name disk)

-- | One machine: its image, its disk, its address and how it is connected.
data Setup = Setup
    { s_name :: Text
    , s_disk :: Disk
    , s_address :: Text
    , s_nameservers :: [Text]
    , s_network :: [Text] -> [Text]
    -- ^ what becomes of qemu's arguments
    , s_host :: Bool
    -- ^ with the host's ports served, which one machine alone can have
    , s_boots :: Maybe (FilePath, FilePath)
    -- ^ another disk and its firmware than the image of that name
    , s_follow :: Maybe Following
    , s_store :: Maybe FilePath
    , s_guest_ports :: (Int, Int, Int)
    , s_memory_mb :: Int
    }

setup :: Text -> Disk -> Setup
setup name disk = Setup name disk "10.0.2.15" [] id True Nothing Nothing Nothing (8080, 9090, 22) 256

withSetup :: Built -> Setup -> (Guest -> IO a) -> IO a
withSetup b s act = withSocketDir $ \dir -> do
    let name = s.s_name
        disk = s.s_disk
        (img, firmware) = maybe (imageDirWith b.b_supervisor b.b_build name </> "image.raw", kernelDir b.b_build </> "OVMF.fd") id s.s_boots
        (guest1, guest2, guest3) = s.s_guest_ports
        machinePath = dir </> "machine.img"
        document = renderMachineDocument (Machine (s.s_address <> "/24") (Just "10.0.2.2") [("token", "")] s.s_nameservers s.s_follow) [("token", Text.encodeUtf8 secretText)]
        weakened names = case document of
            Aeson.Object o | not (null names) -> Aeson.Object (KeyMap.insert "weaken" (Aeson.toJSON names) o)
            v -> v
    case disk of
        NoDisk -> pure ()
        DiskWith names -> either (assertFailure . Text.unpack) (ByteString.writeFile machinePath) (renderMachineDisk (weakened names))
    [job, second, ssh] <- quietPorts 3
    kvm <- kvmUsable
    statuses <- newIORef []
    let start =
            Start
                { start_name = name
                , start_image = img
                , start_firmware = firmware
                , start_machine_disk = case disk of NoDisk -> Nothing; DiskWith _ -> Just machinePath
                , start_store = s.s_store
                , start_memory_mb = s.s_memory_mb
                , start_forward = [(job, guest1), (second, guest2), (ssh, guest3)]
                , start_kvm = kvm
                , start_console = "chardev:con"
                }
        monitor = dir </> "monitor"
        console = dir </> "console.log"
        args =
            s.s_network (startArgs start)
                <> ["-chardev", "socket,id=con,path=" <> Text.pack (dir </> "console") <> ",server=on,wait=off,logfile=" <> Text.pack console]
                <> ["-monitor", "unix:" <> Text.pack monitor <> ",server=on,wait=off"]
        readConsole = either (\(_ :: IOException) -> "") id <$> try (ByteString.readFile console)
        keep request = case Aeson.decodeStrict (snd (headAndBody request)) of
            Just v -> atomicModifyIORef' statuses (\vs -> (v : vs, ()))
            Nothing -> pure ()
        served = if s.s_host then listening b.b_open (const (pure ())) . listening b.b_closed (const (pure ())) . listening b.b_sink keep else id
    served $ do
        begun <- getMonotonicTime
        detachedStdin (proc b.b_qemu (map Text.unpack args)){close_fds = True} $ \cp -> withCreateProcess cp $ \_ _ _ ph -> do
            let guest =
                    Guest
                        { g_port = job
                        , g_second = second
                        , g_ssh = ssh
                        , g_console = readConsole
                        , g_type = \bytes -> bracket (Socket.socket Socket.AF_UNIX Socket.Stream 0) Socket.close $ \s -> do
                            Socket.connect s (Socket.SockAddrUnix (dir </> "console"))
                            SocketBS.sendAll s bytes
                            threadDelay 500000
                        , g_reset = Qemu.monitorCommand monitor "system_reset" >>= assertBool "reset"
                        , g_statuses = reverse <$> readIORef statuses
                        , g_begun = begun
                        }
            r <- try (act guest)
            terminateProcess ph
            _ <- waitForProcess ph
            case r of
                Right a -> pure a
                Left (e :: SomeException) -> do
                    text <- readConsole
                    note ("the console of " <> name <> ":\n" <> decode (ByteString.takeEnd 12000 text))
                    throwIO e

{- | Free ports for qemu to listen on in a moment, below those the kernel gives
to outgoing connections: one of these was once taken in that moment.
-}
quietPorts :: Int -> IO [Int]
quietPorts n = do
    now <- getMonotonicTimeNSec
    let begin = fromIntegral (now `div` 1000 `mod` 11000)
    go n [20000 + begin .. 32000]
  where
    go 0 _ = pure []
    go k (p : ps) = do
        r <- try . bracket (Socket.socket Socket.AF_INET Socket.Stream 0) Socket.close $ \s ->
            Socket.bind s (Socket.SockAddrInet (fromIntegral p) (Socket.tupleToHostAddress (127, 0, 0, 1)))
        either (\(_ :: IOException) -> go k ps) (const ((p :) <$> go (k - 1) ps)) r
    go _ [] = assertFailure "no free port below 32000"

serving :: (Built -> Guest -> Assertion) -> Built -> Assertion
serving act b = withMachine b "probe" (DiskWith []) $ \g -> up g >> act b g

-- | Listens on this port of the host's; answers 200 to whatever is sent.
listening :: Int -> (ByteString.ByteString -> IO ()) -> IO a -> IO a
listening port got act =
    bracket (Socket.socket Socket.AF_INET Socket.Stream 0) Socket.close $ \l -> do
        Socket.withFdSocket l Socket.setCloseOnExecIfNeeded
        Socket.setSocketOption l Socket.ReuseAddr 1
        Socket.bind l (Socket.SockAddrInet (fromIntegral port) (Socket.tupleToHostAddress (127, 0, 0, 1)))
        Socket.listen l 16
        bracket (forkIO (forever (accept l))) killThread (const act)
  where
    accept l = do
        (s, _) <- Socket.accept l
        void . forkIO . flip finally (Socket.close s) . quiet $ do
            request <- timeout 2000000 (request' s "")
            got (maybe "" id request)
            SocketBS.sendAll s "HTTP/1.1 200 OK\r\nContent-Length: 0\r\nConnection: close\r\n\r\n"
    quiet a = either (\(_ :: IOException) -> ()) id <$> try a
    request' s acc = do
        bytes <- SocketBS.recv s 65536
        let all' = acc <> bytes
            (h, body) = headAndBody all'
            size = sum [n | l <- C8.lines h, Just v <- [C8.stripPrefix "Content-Length: " l], Just (n, _) <- [C8.readInt v]]
        if ByteString.null bytes || (not (ByteString.null h) && ByteString.length body >= size) then pure all' else request' s all'

-- | Nothing before the empty line is there.
headAndBody :: ByteString.ByteString -> (ByteString.ByteString, ByteString.ByteString)
headAndBody t = case ByteString.breakSubstring "\r\n\r\n" t of
    (h, rest) | not (ByteString.null rest) -> (h, ByteString.drop 4 rest)
    _ -> ("", "")

-- | The body of a 200, or nothing.
ask :: Int -> Int -> Text -> IO (Maybe Text)
ask ms port path = fmap (either (\(_ :: IOException) -> Nothing) id) . try . fmap (maybe Nothing id) . timeout (ms * 1000) $
    bracket (Socket.socket Socket.AF_INET Socket.Stream 0) Socket.close $ \s -> do
        Socket.withFdSocket s Socket.setCloseOnExecIfNeeded
        Socket.connect s (Socket.SockAddrInet (fromIntegral port) (Socket.tupleToHostAddress (127, 0, 0, 1)))
        SocketBS.sendAll s (Text.encodeUtf8 ("GET " <> path <> " HTTP/1.1\r\nHost: x\r\n\r\n"))
        t <- everything s []
        let (h, body) = headAndBody t
        pure (if " 200 " `ByteString.isInfixOf` ByteString.take 20 h then Just (decode body) else Nothing)
  where
    everything s acc = SocketBS.recv s 65536 >>= \x -> if ByteString.null x then pure (ByteString.concat (reverse acc)) else everything s (x : acc)

-- | Asks the job; no answer is no lines.
job' :: Guest -> Text -> IO [Text]
job' g path = maybe [] Text.lines <$> ask 20000 g.g_port path

-- | Until it is so, or the case fails.
until' :: String -> Double -> IO Bool -> IO ()
until' what limit cond = getMonotonicTime >>= go
  where
    go begun = do
        yes <- cond
        now <- getMonotonicTime
        unless yes $ if now - begun > limit then assertFailure ("not within " <> show limit <> " s: " <> what) else threadDelay 20000 >> go begun

-- | The job answers. The first answer is when the machine is of use.
up :: Guest -> IO ()
up g = until' "the job answers" 90 (isJust <$> ask 150 g.g_port "/health")

says :: Guest -> String -> Double -> ByteString.ByteString -> IO ()
says g what limit needle = until' what limit ((needle `ByteString.isInfixOf`) <$> g.g_console)

-- | A field of the newest status, by its path.
latest :: Guest -> [Text] -> IO (Maybe Aeson.Value)
latest g path = do
    vs <- g.g_statuses
    pure (if null vs then Nothing else field path (last vs))

field :: [Text] -> Aeson.Value -> Maybe Aeson.Value
field [] v = Just v
field (k : ks) (Aeson.Object o) = field ks =<< KeyMap.lookup (Key.fromText k) o
field _ _ = Nothing

-------------------------------------------------------------------------------
-- The protections

data Protection = Protection
    { name :: Text
    , leftOut :: [Text]
    -- ^ what each machine that must be found out leaves out
    , wrong :: Built -> Guest -> IO [Text]
    -- ^ what is not as it should be
    }

holds :: Protection -> Built -> Assertion
holds p b = do
    withMachine b "probe" (DiskWith []) $ \g -> up g >> p.wrong b g >>= assertEqual "as it is served" []
    forM_ p.leftOut $ \w -> do
        found <- withMachine b "probe-weak" (DiskWith [w]) $ \g -> up g >> p.wrong b g
        note (p.name <> ", without " <> w <> ": " <> Text.intercalate "; " (take 6 found))
        assertBool ("nothing is found wrong without " <> Text.unpack w) (not (null found))

protections :: [Protection]
protections =
    [ Protection "only the scratch space can be written, with a limit, and nothing in it runs" ["mounts", "extra"] writable
    , Protection "the job has no right and no way to one" ["rights"] rights
    , Protection "the job sees and reaches no process but its own" ["processes"] alone
    , Protection "packets come in to one port and go out to one address" ["rules"] network
    , Protection "the secrets are the job's alone, and cannot be changed" ["secrets"] secretFiles
    , Protection "the job's lines give no secret away and imitate nobody" ["logs"] lines'
    , Protection "memory and processes are limited" ["limits"] limits
    ]

writable :: Built -> Guest -> IO [Text]
writable _ g = do
    places <- job' g "/write"
    ran <- job' g "/exec"
    filled <- job' g "/fill"
    let size = [n | l <- filled, Just t <- [Text.stripPrefix "written " l], Right n <- [readInt t]]
    pure $
        ["can write: " <> p | p <- places, p `notElem` ["dir /tmp", "end"]]
            <> ["the probe wrote nowhere" | "dir /tmp" `notElem` places || "end" `notElem` places]
            <> ["ran: " <> l | l <- ran, l `elem` ["scratch ok", "memfd ok"]]
            <> ["the probe tried no program" | "written ok" `notElem` ran]
            <> ["no end to the space: " <> Text.unwords filled | "fill ENOSPC" `notElem` filled || any (> 8 * 1024 * 1024) size]

readInt :: Text -> Either String Int
readInt t = maybe (Left "") (Right . fst) (C8.readInt (Text.encodeUtf8 t))

rights :: Built -> Guest -> IO [Text]
rights _ g = do
    status <- job' g "/status"
    tried <- job' g "/regain"
    disks <- job' g "/disks"
    let is k v = [k <> " is " <> maybe "missing" Text.unwords now | let now = lookup k [(Text.dropEnd 1 (Text.takeWhile (/= '\t') l), Text.words (Text.drop 1 (Text.dropWhile (/= '\t') l))) | l <- status], now /= Just v]
        zero = [Text.replicate 16 "0"]
    pure $
        concat [is k zero | k <- ["CapInh", "CapPrm", "CapEff", "CapBnd", "CapAmb"]]
            <> concat [is k (replicate 4 "10000") | k <- ["Uid", "Gid"]]
            <> is "Groups" []
            <> is "NoNewPrivs" ["1"]
            <> is "Seccomp" ["2"]
            <> ["could: " <> l | l <- tried <> disks, " ok" `Text.isSuffixOf` l]
            <> ["the probe tried too little" | length tried < 18 || length disks < 5]

alone :: Built -> Guest -> IO [Text]
alone _ g = do
    seen <- job' g "/processes"
    pure (["there: " <> l | l <- seen, l /= "end", not ("visible 1 salmon-probe" `Text.isPrefixOf` l) && not ("visible 1 probe" `Text.isPrefixOf` l)] <> ["no answer" | "end" `notElem` seen])

network :: Built -> Guest -> IO [Text]
network b g = do
    let to p = job' g ("/connect?to=10.0.2.2:" <> Text.pack (show p))
    good <- to b.b_open
    bad <- to b.b_closed
    sink <- to b.b_sink
    dns <- job' g "/connect?to=10.0.2.3:53"
    opened <- job' g "/listen?port=9090"
    inside <- job' g "/connect?to=127.0.0.1:9090"
    outside <- ask 2000 g.g_second "/"
    ssh <- ask 2000 g.g_ssh "/"
    pure $
        ["the declared address does not answer: " <> Text.unwords good | "tcp ok" `notElem` good]
            <> ["went out: " <> what <> " " <> l | (what, ls) <- [("undeclared", bad), ("the sink, as the job", sink), ("names", dns)], l <- ls, " ok" `Text.isSuffixOf` l]
            <> ["no answer" | any (\ls -> length ls /= 2) [bad, sink, dns]]
            <> ["the second port was not opened inside" | "listen ok" `notElem` opened || "tcp ok" `notElem` inside]
            <> ["the second port answers from outside" | isJust outside]
            <> ["port 22 answers" | isJust ssh]

secretFiles :: Built -> Guest -> IO [Text]
secretFiles _ g = do
    there <- job' g "/secrets"
    let wanted = ["/secrets 500 10000 10000 -", "/secrets/token 400 10000 10000 " <> secretText]
    pure ["there: " <> Text.unwords (take 4 (Text.words l)) | there /= wanted, l <- if null there then ["nothing"] else there]

lines' :: Built -> Guest -> IO [Text]
lines' _ g = do
    _ <- job' g "/print"
    -- under the program's name where there are several
    until' "the job's line" 10 ((\t -> any (`ByteString.isInfixOf` t) ["job: printed", "\nprobe: printed"]) <$> g.g_console)
    text <- g.g_console
    pure $
        ["the secret is on the console" | Text.encodeUtf8 secretText `ByteString.isInfixOf` text]
            <> ["the job's bytes move the cursor" | any (`ByteString.isInfixOf` text) ["before\rsalmon", "forged\ESC"]]
            <> ["the job's line is not there" | not ("do not tell" `ByteString.isInfixOf` text)]

limits :: Built -> Guest -> IO [Text]
limits _ g = do
    forked <- job' g "/fork?times=100"
    big <- job' g "/allocate?mb=100"
    up g
    pure (["forked: " <> Text.unwords forked | "fork EAGAIN" `notElem` forked] <> ["had 100 MiB" | not (null big)])

-------------------------------------------------------------------------------
-- The other cases

programTests :: Built -> Assertion
programTests b = do
    let args = podmanArgs True [(b.b_build.build_source </> "rs", "/src:ro")] rustImage ["sh", "-c", programsScript, "sh", "test"]
    (code, out, err) <- readCreateProcessWithExitCode (proc "podman" args) ""
    note (Text.pack (unlines [l | l <- lines out, take 11 l == "test result"]))
    when (code /= ExitSuccess) $ assertFailure (out <> err)

{- | Kernel, programs and disk once more, in another directory; only the
downloaded tarball is shared. What was made is compared byte for byte.
-}
sameTwice :: Built -> Assertion
sameTwice b = withTempDir $ \dir -> do
    let again = b.b_build{build_out = dir}
        tarball = "downloads" </> ("linux-" <> Text.unpack kernelVersion <> ".tar.xz")
        d = standIn b.b_build
    createDirectoryIfMissing True (dir </> "downloads")
    ByteString.writeFile (dir </> tarball) =<< ByteString.readFile (b.b_build.build_out </> tarball)
    built b{b_build = again} Serving (standIn again)
    let manifest x = readManifest (imageDir x d.decl_spec.image_name </> "manifest.json")
    one <- manifest b.b_build
    two <- manifest again
    assertEqual "each file" one.manifest_entries two.manifest_entries
    assertEqual "the disk" one.manifest_image_sha256 two.manifest_image_sha256
    -- and the digest is the disk's, which the node's own check reads again
    bytes <- mapM (\x -> ByteString.readFile (imageDir x d.decl_spec.image_name </> "image.raw")) [b.b_build, again]
    assertBool "the bytes" (all (== head bytes) bytes)

onlyDeclared :: Built -> Guest -> Assertion
onlyDeclared b g = do
    seen <- job' g "/files"
    manifest <- readManifest (imageDir b.b_build "probe" </> "manifest.json")
    let regular = [last (Text.words l) | l <- seen, "100" `Text.isPrefixOf` l]
        image' = [e.entry_path | e <- manifest.manifest_entries, e.entry_kind == Regular, not ("boot:" `Text.isPrefixOf` e.entry_path)]
    assertEqual "the files" (sort ("/secrets/token" : image')) (sort regular)
    assertEqual "the programs" ["/job/probe", "/sbin/salmon-init", "/sbin/salmon-minimal-supervisor"] (sort [last (Text.words l) | l <- seen, "100755" `Text.isPrefixOf` l])
    assertEqual "nothing that takes another's rights" [] [l | l <- seen, any (`Text.isPrefixOf` l) ["104", "102", "106"]]

silentConsole :: Built -> Guest -> Assertion
silentConsole _ g = do
    g.g_type "\r\nroot\r\n\r\necho sal$((40+2))mon\r\n\ETX\EOT"
    threadDelay 3000000
    text <- g.g_console
    assertBool "a shell" (not ("sal42mon" `ByteString.isInfixOf` text))
    assertBool "a login" (not (any (`ByteString.isInfixOf` text) ["login:", "assword"]))
    assertBool "PID 1 says that it has none there" ("console: no process on it" `ByteString.isInfixOf` text || "console: none" `ByteString.isInfixOf` text)
    up g

inOrder :: Built -> Guest -> Assertion
inOrder _ g = do
    text <- g.g_console
    let at needle = ByteString.length (fst (ByteString.breakSubstring needle text))
        order = map at ["mounts: / is read-only", "secrets in place: 1", "packet rules in place", "network up", "the job is started", "job: probe: listening"]
    assertBool ("each once there: " <> show order) (all (< ByteString.length text) order)
    assertEqual "in this order" (sort order) order

secretNowhere :: Built -> Guest -> Assertion
secretNowhere b g = do
    _ <- job' g "/print"
    says g "the job's line" 10 "job: printed"
    until' "a status" 20 (not . null <$> g.g_statuses)
    let needle = Text.encodeUtf8 secretText
        nowhere what bytes = assertBool (what <> " has the secret") (not (needle `ByteString.isInfixOf` bytes))
    nowhere "the console" =<< g.g_console
    nowhere "a status" . C8.pack . show =<< g.g_statuses
    line <- job' g "/cmdline"
    assertEqual "the command line is the built one" [kernelCommandLine] (map Text.strip line)
    let dir = imageDirWith b.b_supervisor b.b_build "probe"
    nowhere "the image" =<< ByteString.readFile (dir </> "image.raw")
    nowhere "the list" =<< ByteString.readFile (dir </> "manifest.json")

forgets :: Built -> Guest -> Assertion
forgets _ g = do
    let there = any ("/tmp/filler" `Text.isSuffixOf`) <$> job' g "/files"
    _ <- job' g "/fill"
    there >>= assertBool "written"
    before <- latestBoot
    g.g_reset
    until' "another boot" 90 ((/= before) <$> latestBoot)
    up g
    there >>= assertBool "forgotten" . not
  where
    latestBoot = do
        until' "a status" 20 (not . null <$> g.g_statuses)
        latest g ["boot"]

comesBack :: Built -> Guest -> Assertion
comesBack _ g = do
    boot <- first ["boot"]
    let after what path starts end = do
            _ <- ask 3000 g.g_port path
            until' (what <> ": its end is said") 30 ((== Just (Aeson.Number starts)) <$> latest g ["job", "starts"])
            up g
            last' <- latest g ["job", "last_end"]
            assertBool (what <> ": " <> show last') (maybe False (\v -> case v of Aeson.String t -> end `Text.isInfixOf` t; _ -> False) last')
    after "an exit" "/exit?code=3" 2 "3"
    after "too much memory" "/allocate?mb=100" 3 "out of memory"
    after "a hang" "/hang" 4 "health check"
    kills <- latest g ["memory", "oom_kills"]
    assertBool ("the kill is counted: " <> show kills) (kills /= Just (Aeson.Number 0) && isJust kills)
    now <- first ["boot"]
    assertEqual "the same boot" boot now
    says g "on the console too" 5 "(out of memory)"
  where
    first path = until' "a status" 20 (not . null <$> g.g_statuses) >> latest g path

fullIsSeen :: Built -> Guest -> Assertion
fullIsSeen _ g = do
    _ <- job' g "/fill"
    until' "the sink hears of it" 10 ((== Just (Aeson.Bool True)) <$> latest g ["scratch", "full"])
    says g "so does the console" 5 "scratch space is full"
    _ <- job' g "/flood?lines=100000"
    until' "dropped lines are counted" 20 (maybe False (/= Aeson.Number 0) <$> latest g ["lines_dropped"])
    text <- g.g_console
    assertBool ("the console stays readable: " <> show (ByteString.length text)) (ByteString.length text < 2000000)
    up g

noMachineDisk :: Built -> Assertion
noMachineDisk b = withMachine b "probe" NoDisk $ \g -> do
    says g "why" 60 "salmon-minimal: !!! not started:"
    nothing <- ask 2000 g.g_port "/health"
    assertBool "nothing is served" (isNothing nothing)
    text <- g.g_console
    assertBool "no job" (not ("the job is started" `ByteString.isInfixOf` text))

refusesWeaken :: Built -> Assertion
refusesWeaken b = withMachine b "probe" (DiskWith ["rules"]) $ \g -> do
    says g "why" 60 "salmon-minimal: !!! not started:"
    text <- g.g_console
    assertBool "no job" (not ("the job is started" `ByteString.isInfixOf` text))

supervisorDies :: Built -> Assertion
supervisorDies b = withMachine b "probe-weak" (DiskWith ["dies"]) $ \g -> do
    up g
    let started t = length (ByteString.findIndices (== 10) t) `seq` count "the job is started" t
    until' "a second supervisor starts the job" 60 ((>= 2) . started <$> g.g_console)
    up g
    -- the second one builds on what the first left
    wrongs <- mapM (\p -> p.wrong b g) [p | p <- protections, p.leftOut `elem` [["rights"], ["processes"], ["rules"], ["secrets"]]]
    assertEqual "with the same protections" [] (concat wrongs)
  where
    count needle t = case ByteString.breakSubstring needle t of
        (_, rest) | ByteString.null rest -> 0 :: Int
        (_, rest) -> 1 + count needle (ByteString.drop 1 rest)

standInLoad :: Built -> Assertion
standInLoad b = do
    manifest <- readManifest (imageDir b.b_build "standin" </> "manifest.json")
    note ("image: " <> Text.pack (show manifest.manifest_image_bytes) <> " bytes; " <> Text.unwords [e.entry_path <> "=" <> Text.pack (show n) | e <- manifest.manifest_entries, Just n <- [e.entry_bytes]])
    times <- forM [1 :: Int .. 5] $ \_ -> withMachine b "standin" (DiskWith []) $ \g -> up g >> subtract g.g_begun <$> getMonotonicTime
    note ("power-on to first answer: " <> Text.intercalate ", " (map seconds times))
    withMachine b "standin" (DiskWith []) $ \g -> do
        up g
        begun <- getMonotonicTime
        answers <- forConcurrently [1 :: Int .. 8] $ \_ -> forM [1 :: Int .. 50] $ \_ -> ask 30000 g.g_port "/primes?upto=2000000"
        ended <- getMonotonicTime
        note ("400 answers in " <> seconds (ended - begun))
        assertEqual "each right" [] [a | a <- concat answers, a /= Just "148933\n"]
        text <- g.g_console
        assertBool "the job was not started again" (not ("start 2)" `ByteString.isInfixOf` text))
        tooMuch <- ask 5000 g.g_port "/primes?upto=2000001"
        assertEqual "more is refused" Nothing tooMuch
