{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | Layer 3: the image whose supervisor is salmon ("SreBox.SmallMachine"),
booted under qemu. Salmon brings the network up with its own nodes and has
PID 1 start the program, which the runner holds as the other image does: the
checks of "Test.MinimalImageVmSpec" are run against this one too, and were
seen to fail there without each protection.

Asked for with @SALMON_TEST_VMS=1@; needs what "Test.MinimalImageVmSpec" needs,
and a static @salmon-machine@ named by @SALMON_MACHINE_STATIC@
(@scripts\/remote-build.sh --init-tests machine@ makes one).
-}
module Test.SmallMachineVmSpec (tests) where

import Control.Concurrent (forkIO, modifyMVar_, newMVar, threadDelay)
import Control.Concurrent.Async (forConcurrently, withAsync)
import Control.Exception (IOException, bracket, finally, try)
import Control.Monad (forM, forM_, unless)
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Char8 as C8
import Data.List (sort)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust, isNothing)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.IO as Text
import GHC.Clock (getMonotonicTime)
import qualified Network.Socket as Socket
import qualified Network.Socket.ByteString as SocketBS
import System.Directory (removePathForcibly)
import System.Environment (getEnvironment, lookupEnv)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (IOMode (WriteMode), withFile)
import System.Process (CreateProcess (..), StdStream (..), interruptProcessGroupOf, proc, readCreateProcessWithExitCode, terminateProcess, waitForProcess, withCreateProcess)
import Test.Tasty (DependencyType (..), TestTree, sequentialTestGroup, testGroup, withResource)
import Test.Tasty.HUnit (Assertion, assertBool, assertEqual, assertFailure, testCase)

import qualified SreBox.GuestFixtures as GuestFixtures
import SreBox.MinimalImage
import Test.Harness (freeTcpPort, withTempDir)
import Test.MinimalImageVmSpec hiding (tests)

tests :: TestTree
tests =
    withResource buildAll (either (const (pure ())) (removePathForcibly . snd)) $ \got ->
        let case' name act = testCase name (with (fmap fst <$> got) act)
         in sequentialTestGroup
                "small machine run by salmon (Layer 3, qemu)"
                AllFinish
                [ case' "power-on, the network by salmon's nodes, the service answers; how long, next to the small supervisor" standInTimes
                , case' "the files are the declared ones: no shell, no ip" onlyDeclared
                , case' "the network stands before the program" (serving inOrder)
                , case' "the program is held as in the other image" (serving heldTheSame)
                , case' "the program cannot change the network; as root it could" cannotChange
                , case' "secrets are in no image, command line, console or status" (serving secretNowhere)
                , case' "a program that ends, hangs or eats its memory is started again by salmon" (serving comesBack)
                , case' "the address is deleted, and comes back" addressReturns
                , case' "two machines of one image, with two addresses, reach each other" twoMachines
                , case' "the name servers of the machine disk are where the program looks" names
                , case' "a machine without its disk says so, and serves nothing" noMachineDisk
                , testGroup "the guide" [case' "its commands build and start one, salmon-minimal-image itself among them" guide]
                ]

buildAll :: IO (Either String (Built, FilePath))
buildAll = do
    static <- lookupEnv "SALMON_MACHINE_STATIC"
    case static of
        Nothing -> pure (Left "SALMON_MACHINE_STATIC is not set to a static salmon-machine")
        Just s -> buildFor (RunBySalmon s) $ \b -> do
            forM_ [(Serving, standIn b.b_build), (Serving, probe' b), (ForTests, (probe' b){decl_spec = (probe' b).decl_spec{image_name = "probe-weak"}})] $ uncurry (built b)
            built b{b_supervisor = Small} Serving (standIn b.b_build)

-- | The probe, that may also talk to its neighbours; and with no file at the
-- place of the name servers.
probe' :: Built -> Declaration
probe' b = d{decl_spec = d.decl_spec{image_outgoing = Outgoing "10.0.2.0/24" Tcp 8080 : d.decl_spec.image_outgoing}, decl_files = filter ((/= "/etc/resolv.conf") . file_path) d.decl_files}
  where
    d = probe b

serving :: (Built -> Guest -> Assertion) -> Built -> Assertion
serving act b = withSetup b (setup "probe" (DiskWith [])) $ \g -> up g >> act b g

standInTimes :: Built -> Assertion
standInTimes b = do
    forM_ [b, b{b_supervisor = Small}] $ \x -> do
        let what = case x.b_supervisor of Small -> "the small supervisor"; _ -> "salmon"
        manifest <- readManifest (imageDirWith x.b_supervisor x.b_build "standin" </> "manifest.json")
        note (what <> ": image " <> tshow manifest.manifest_image_bytes <> " bytes; " <> Text.unwords [e.entry_path <> "=" <> tshow n | e <- manifest.manifest_entries, Just n <- [e.entry_bytes]])
        times <- forM [1 :: Int .. 5] $ \_ -> withSetup x (setup "standin" (DiskWith [])) $ \g -> do
            up g
            now <- getMonotonicTime
            answer <- ask 20000 g.g_port "/primes?upto=1000"
            assertEqual "it computes" (Just "168\n") answer
            pure (now - g.g_begun)
        note (what <> ": power-on to first answer: " <> Text.intercalate ", " (map seconds times))
    withSetup b (setup "standin" (DiskWith [])) $ \g -> do
        up g
        answers <- forConcurrently [1 :: Int .. 8] $ \_ -> forM [1 :: Int .. 10] $ \_ -> ask 30000 g.g_port "/primes?upto=2000000"
        assertEqual "each right" [] [a | a <- concat answers, a /= Just "148933\n"]

onlyDeclared :: Built -> Assertion
onlyDeclared = serving $ \b g -> do
    seen <- job' g "/files"
    manifest <- readManifest (imageDirWith b.b_supervisor b.b_build "probe" </> "manifest.json")
    let there prefix = sort [last (Text.words l) | l <- seen, prefix `Text.isPrefixOf` l]
        image' = [e.entry_path | e <- manifest.manifest_entries, isJust e.entry_sha256, not ("boot:" `Text.isPrefixOf` e.entry_path)]
    assertEqual "the files" (sort ("/secrets/token" : image')) (there "100")
    assertEqual "the programs" ["/job/probe", "/sbin/salmon-init", "/sbin/salmon-machine", "/sbin/salmon-minimal-run"] (there "100755")

inOrder :: Built -> Guest -> Assertion
inOrder _ g = do
    -- it answers before its line has come through
    says g "it listens" 10 "job: probe: listening on 8080"
    text <- g.g_console
    let at needle = ByteString.length (fst (ByteString.breakSubstring needle text))
        order = map at ["booting from /etc/salmon-init.json", "bringing eth0 up", "adding 10.0.2.15/24 to eth0", "setting the default route through 10.0.2.2", "packet rules in place", "the job is started", "job: probe: listening"]
    assertBool ("each once there: " <> show order) (all (< ByteString.length text) order)
    assertEqual "in this order" (sort order) order

heldTheSame :: Built -> Guest -> Assertion
heldTheSame b g = forM_ protections $ \p -> do
    wrongs <- p.wrong b g
    assertEqual (Text.unpack p.name) [] wrongs

cannotChange :: Built -> Assertion
cannotChange b = do
    let asked = "/unaddress?address=10.0.2.99/24"
    held <- withSetup b (setup "probe" (DiskWith [])) $ \g -> up g >> job' g asked
    free <- withSetup b (setup "probe-weak" (DiskWith ["rights"])) $ \g -> up g >> job' g asked
    note ("deleting an address: held: " <> Text.unwords held <> "; with its rights: " <> Text.unwords free)
    assertBool "it is refused before the kernel looks for the address" (length held == 1 && not (any (`Text.isInfixOf` Text.unwords held) [" ok", "os error 99"]))
    assertBool "root gets as far as that there is none" ("os error 99" `Text.isInfixOf` Text.unwords free)

{- | No program of the image can delete an address, so the machine's own program
does it, in the image for tests, where it keeps root's rights.
-}
addressReturns :: Built -> Assertion
addressReturns b = withSetup b (setup "probe-weak" (DiskWith ["rights"])) $ \g -> do
    up g
    first <- goneFor g
    -- a node that is well is looked at less and less often
    threadDelay 45000000
    later <- goneFor g
    note ("the address was gone for " <> seconds first <> " just after power-on, and for " <> seconds later <> " on a machine left alone for 45 s")
    text <- g.g_console
    assertEqual "the program was not started again" 1 (count "the job is started" text)
  where
    times g = count "adding 10.0.2.15/24" <$> g.g_console
    goneFor g = do
        (added, deleted) <- (,) <$> times g <*> (count "unaddress: Ok" <$> g.g_console)
        _ <- job' g "/unaddress?address=10.0.2.15/24&later=300"
        until' "it is deleted" 10 ((> deleted) . count "unaddress: Ok" <$> g.g_console)
        begun <- getMonotonicTime
        until' "salmon put it back" 90 ((> added) <$> times g)
        ended <- getMonotonicTime
        until' "it answers again" 10 (isJust <$> ask 1000 g.g_port "/health")
        pure (ended - begun)

count :: ByteString.ByteString -> ByteString.ByteString -> Int
count needle t = case ByteString.breakSubstring needle t of
    (_, rest) | ByteString.null rest -> 0
    (_, rest) -> 1 + count needle (ByteString.drop 1 rest)

{- | Three plugs in one switch: each machine's card, and qemu's own network,
through which the host asks both. A hub would not do: qemu's network answers
for any address of the frames it is shown, the other machine's too.
-}
twoMachines :: Built -> Assertion
twoMachines b = withSwitch $ \switch -> do
    port <- freeTcpPort
    let plug name' = "socket,id=" <> name' <> ",connect=127.0.0.1:" <> switch
        first = (setup "probe" (DiskWith [])){s_network = concatMap one}
        one a
            | Just rest <- Text.stripPrefix "user,id=net," a =
                ["user,id=host," <> rest <> ",hostfwd=tcp:127.0.0.1:" <> port <> "-10.0.2.16:8080"]
                    <> concat [["-netdev", n] | n <- [plug "up", "hubport,id=h1,hubid=1,netdev=host", "hubport,id=h2,hubid=1,netdev=up", plug "net"]]
            | otherwise = [a]
        second = (setup "probe" (DiskWith [])){s_address = "10.0.2.16", s_host = False, s_network = map other}
        other a
            | "user,id=net," `Text.isPrefixOf` a = plug "net"
            | "virtio-net-pci," `Text.isPrefixOf` a = a <> ",mac=52:54:00:00:00:16"
            | otherwise = a
    withSetup b first $ \g1 -> do
        up g1
        withSetup b second $ \g2' -> do
            let g2 = g2'{g_port = read (Text.unpack port)}
            up g2
            there <- job' g1 "/connect?to=10.0.2.16:8080"
            back <- job' g2 "/connect?to=10.0.2.15:8080"
            assertBool ("the second from the first: " <> show there) ("tcp ok" `elem` there)
            assertBool ("the first from the second: " <> show back) ("tcp ok" `elem` back)
            nobody <- job' g1 "/connect?to=10.0.2.17:8080"
            assertBool ("nobody: " <> show nobody) (not (null nobody) && "tcp ok" `notElem` nobody)

{- | A switch on a port of the host's, for qemu's @socket,connect=@: frames
with their length before them. One goes to where its receiver was heard, or
everywhere else when it was not.
-}
withSwitch :: (Text -> IO a) -> IO a
withSwitch act = bracket (Socket.socket Socket.AF_INET Socket.Stream 0) Socket.close $ \l -> do
    Socket.withFdSocket l Socket.setCloseOnExecIfNeeded
    Socket.bind l (Socket.SockAddrInet 0 (Socket.tupleToHostAddress (127, 0, 0, 1)))
    Socket.listen l 8
    port <- Socket.socketPort l
    plugs <- newMVar (Map.empty :: Map.Map Int Socket.Socket, Map.empty :: Map.Map ByteString.ByteString Int)
    let accepting n = do
            (c, _) <- Socket.accept l
            Socket.withFdSocket c Socket.setCloseOnExecIfNeeded
            modifyMVar_ plugs $ \(cs, heard) -> pure (Map.insert n c cs, heard)
            _ <- forkIO (frames n c `finally` (modifyMVar_ plugs (\(cs, heard) -> pure (Map.delete n cs, Map.filter (/= n) heard)) >> Socket.close c))
            accepting (n + 1)
        frames n c = do
            size <- exactly c 4
            frame <- exactly c (ByteString.foldl' (\a x -> a * 256 + fromIntegral x) 0 size)
            unless (ByteString.null frame) $ do
                modifyMVar_ plugs $ \(cs, heard) -> do
                    let to = case Map.lookup (ByteString.take 6 frame) heard of
                            Just there -> [there]
                            Nothing -> Map.keys cs
                    forM_ [x | (m, x) <- Map.toList cs, m `elem` to, m /= n] $ \x ->
                        try (SocketBS.sendAll x (size <> frame)) >>= either (\(_ :: IOException) -> pure ()) pure
                    pure (cs, Map.insert (ByteString.take 6 (ByteString.drop 6 frame)) n heard)
                frames n c
    withAsync (accepting 0) (const (act (tshow port)))
  where
    exactly c n = go n []
      where
        go 0 got = pure (ByteString.concat (reverse got))
        go left got = do
            x <- SocketBS.recv c left
            if ByteString.null x then pure "" else go (left - ByteString.length x) (x : got)

names :: Built -> Assertion
names b = do
    with' <- withSetup b (setup "probe" (DiskWith [])){s_nameservers = ["10.0.2.3", "192.0.2.53"]} $ \g -> do
        up g
        places <- job' g "/write"
        assertEqual "it cannot be written" ["dir /tmp", "end"] places
        job' g "/names"
    assertEqual "the file" ["# written by salmon", "nameserver 10.0.2.3", "nameserver 192.0.2.53"] with'
    without <- withSetup b (setup "probe" (DiskWith [])) $ \g -> up g >> job' g "/names"
    assertEqual "none" [] without

noMachineDisk :: Built -> Assertion
noMachineDisk b = withSetup b (setup "probe" NoDisk) $ \g -> do
    says g "why" 60 "no machine disk: attach one"
    ask 2000 g.g_port "/health" >>= assertBool "nothing is served" . isNothing
    text <- g.g_console
    assertBool "no job" (not ("the job is started" `ByteString.isInfixOf` text))

{- | Runs the commands of the guide's section, as they are written there, from
the checkout; @t@ and @m@ are the two programs, which its first lines build.
-}
guide :: Built -> Assertion
guide b = do
    text <- Text.readFile (b.b_build.build_source </> "resources" </> "minimal-image.md")
    let section = snd (Text.breakOn "## A machine that salmon runs" text)
        blocks = [Text.unlines (drop 1 (Text.lines x)) | (i, x) <- zip [0 :: Int ..] (Text.splitOn "```" section), odd i]
    t <- GuestFixtures.lookupGuestBinary "salmon-minimal-image"
    case (t, blocks, b.b_supervisor) of
        (Nothing, _, _) -> note "SKIPPED: no built salmon-minimal-image to run the guide with"
        (Just tool, _ : make : start : _, RunBySalmon m) -> withTempDir $ \home -> do
            env' <- filter ((`notElem` ["HOME", "t", "m"]) . fst) <$> getEnvironment
            -- the containers' store is found by the real home
            Just real <- lookupEnv "HOME"
            let sh script = (proc "bash" ["-euo", "pipefail", "-c", "cd " <> show b.b_build.build_source <> "; " <> Text.unpack script]){env = Just (env' <> [("HOME", home), ("t", tool), ("m", m), ("XDG_DATA_HOME", real </> ".local/share"), ("XDG_CONFIG_HOME", real </> ".config")])}
            (code, out, err) <- readCreateProcessWithExitCode (sh make) ""
            unless (code == ExitSuccess) $ assertFailure ("the guide's build: " <> lastOf out <> lastOf err)
            let console = home </> "console"
            withFile console WriteMode $ \h -> withCreateProcess (sh start){std_in = CreatePipe, std_out = UseHandle h, create_group = True} $ \_ _ _ ph ->
                flip finally (interruptProcessGroupOf ph >> terminateProcess ph >> waitForProcess ph) $ do
                    until' "the guide's machine answers" 90 (isJust <$> ask 500 8080 "/health")
                    ask 5000 8080 "/primes?upto=1000" >>= assertEqual "it computes" (Just "168\n")
            said <- C8.readFile console
            assertBool "salmon is its supervisor" ("salmon-machine: booting from" `ByteString.isInfixOf` said)
        (_, bs, _) -> assertFailure ("the guide has " <> show (length bs) <> " blocks of commands there")
  where
    lastOf = reverse . take 3000 . reverse

tshow :: (Show a) => a -> Text
tshow = Text.pack . show
