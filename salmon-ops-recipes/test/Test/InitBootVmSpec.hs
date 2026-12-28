{-# LANGUAGE ScopedTypeVariables #-}

{- | Layer 3: boots a qemu guest with @init=\/sbin\/salmon-init@ and drives it
over its serial console (@specs/salmon-as-init.md@, Milestone 1; Testing
1-2): salmon-init's own console lines are there, its getty leads to Debian's
login and a root shell on @ttyS0@, that shell runs under PID 1 @salmon-init@,
leaving it leads to another getty and login, and a @SIGUSR2@ to PID 1 powers
the guest off, which is observed on qemu's monitor socket
('Qemu.poweredOff': @-no-shutdown@ keeps qemu there in the @shutdown@ state).
All of it twice: the second boot is of the tree the first one wrote to.

@SALMON_INIT_VM_TRANSCRIPT=1@ prints what was on the console. In a throwaway
machine, with everything it needs made there (@resources\/remote-build.md@):

> scripts/remote-build.sh --vm --qemu-tests --init-tests boot -p '/salmon-init boot/'

The guest is started with 'Qemu.consoleBootArgs', not 'Qemu.setup': no
systemd unit, no bridge, no network device at all, the serial port and the
monitor on unix sockets in a temp directory. The root is
'initRootfs', built by ops with the one step that needs root:

> (cd rs && cargo build -p salmon-init --release --target x86_64-unknown-linux-musl)
> sudo $(cabal list-bin salmon-qemu-init-rootfs-fixture) rs/target/x86_64-unknown-linux-musl/release/salmon-init

(see @salmon-ops\/fixtures\/QemuInitRootfsFixture.hs@: debootstrap with a
kernel, the 9p initrd fix, 'Salmon.Builtin.Nodes.InitImage.assemble', and
root's password emptied so the getty leads to a shell). Rerun the fixture
after rebuilding salmon-init: it replaces the binary in the tree.

Skipped loudly, not failed, when: @qemu-system-x86_64@ is not on @PATH@; the
process is not root and qemu has no @cap_dac_override@ (the tree is root's,
and the 9p export is @passthrough@, as in the rest of this tier, see
"Test.Harness".'Test.Harness.hasVmPrivileges'); the tree or its
@\/sbin\/salmon-init@ is missing. KVM is used when @\/dev\/kvm@ can be opened,
TCG otherwise (slower; the deadlines allow for it).
-}
module Test.InitBootVmSpec (
    tests,

    -- * Shared with "Test.InitReattachVmSpec"
    connectSerial,
    readInto,
    waitFor,
    waitPoweredOff,
    stopQemu,
) where

import Control.Concurrent (forkIO, killThread, threadDelay)
import Control.Exception (SomeException, bracket, finally, try)
import Control.Monad (forever, unless, void, when)
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Char8 as C8
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import qualified Data.Text as Text
import Network.Socket (Family (AF_UNIX), SockAddr (SockAddrUnix), Socket, SocketType (Stream), close, connect, defaultProtocol, setCloseOnExecIfNeeded, socket, withFdSocket)
import qualified Network.Socket.ByteString as SocketBS
import System.Directory (doesFileExist, findExecutable)
import System.Environment (lookupEnv)
import System.FilePath ((</>))
import System.IO (hClose, hPutStrLn, stderr)
import System.Posix.Files (fileAccess)
import qualified System.Posix.IO as PosixIO
import System.Posix.User (getEffectiveUserID)
import System.Process (CreateProcess (..), ProcessHandle, StdStream (..), createProcess, getProcessExitCode, proc, terminateProcess, waitForProcess)
import System.Timeout (timeout)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase)

import Salmon.Builtin.Nodes.Binary (detachedStdin)
import qualified Salmon.Builtin.Nodes.InitImage as InitImage
import qualified Salmon.Builtin.Nodes.Qemu as Qemu
import Test.Harness (vmRootfs, hasCapability, vmTierOptInSkip, vmTierOptedIn, withSocketDir, withVmTrees)

tests :: TestTree
tests =
    testGroup
        "salmon-init boot (Layer 3, qemu, serial console)"
        [testCase "boots init=/sbin/salmon-init to a login over serial, logs in, out and in again, powers off; twice" bootsToShell]

-- | Where "salmon-qemu-init-rootfs-fixture" builds it.
initRootfs :: FilePath
initRootfs = vmRootfs "init"

bootsToShell :: IO ()
bootsToShell = do
    optedIn <- vmTierOptedIn
    qemu <- findExecutable "qemu-system-x86_64"
    isRoot <- (== 0) <$> getEffectiveUserID
    capable <- hasCapability "cap_dac_override" "qemu-system-x86_64"
    hasTree <- doesFileExist (initRootfs </> "etc/issue")
    hasInit <- doesFileExist (initRootfs </> "sbin/salmon-init")
    case qemu of
        _ | not optedIn -> skip vmTierOptInSkip
        Nothing -> skip "qemu-system-x86_64 not found on PATH"
        Just bin
            | not (isRoot || capable) -> skip "needs root, or qemu-system-x86_64 setcap'd with cap_dac_override (see Test.Harness.hasVmPrivileges)"
            | not hasTree -> skip ("no init rootfs at " <> initRootfs <> " (build it with salmon-qemu-init-rootfs-fixture, see Test.InitBootVmSpec)")
            | not hasInit -> skip ("no " <> initRootfs <> "/sbin/salmon-init (rerun salmon-qemu-init-rootfs-fixture with a built salmon-init)")
            | otherwise -> boot bin >> boot bin
  where
    skip msg = hPutStrLn stderr ("SKIPPED: " <> msg)

boot :: FilePath -> IO ()
boot qemu = withVmTrees [initRootfs] $ withSocketDir $ \dir -> do
    (kernel, initrd) <- Qemu.resolveKernelInitrd initRootfs
    kvm <- (fileAccess "/dev/kvm" True True False) `orElse` False
    let serialPath = dir </> "serial.sock"
        monitorPath = dir </> "monitor.sock"
        cb =
            Qemu.ConsoleBoot
                { Qemu.cb_name = "salmon-init-boot"
                , Qemu.cb_memory_mb = 512
                , Qemu.cb_rootfs = initRootfs
                , Qemu.cb_kernel = kernel
                , Qemu.cb_initrd = initrd
                , Qemu.cb_extra_kernel_args = InitImage.initKernelArgs
                , Qemu.cb_serial_socket = serialPath
                , Qemu.cb_monitor_socket = monitorPath
                , Qemu.cb_enable_kvm = kvm
                }
        logPath = dir </> "qemu.log"
    -- qemu's own output goes to a file of ours, close-on-exec on our side
    logFd <- PosixIO.openFd logPath PosixIO.WriteOnly PosixIO.defaultFileFlags{PosixIO.creat = Just 0o600, PosixIO.trunc = True, PosixIO.cloexec = True}
    logH <- PosixIO.fdToHandle logFd
    let cp = (proc qemu (map Text.unpack (Qemu.consoleBootArgs cb))){std_out = UseHandle logH, std_err = UseHandle logH}
    bracket (detachedStdin cp createProcess `finally` hClose logH) (stopQemu monitorPath . (\(_, _, _, ph) -> ph)) $ \(_, _, _, ph) -> do
        let qemuLog = either (\(_ :: SomeException) -> "") id <$> try (readFile logPath)
        serial <- connectSerial ph qemuLog serialPath (600 :: Int)
        transcript <- newIORef ByteString.empty
        reader <- forkIO (readInto serial transcript)
        flip finally (killThread reader >> close serial) $ do
            let send line = SocketBS.sendAll serial (C8.pack (line <> "\r"))
                expect = waitFor ph qemuLog transcript
                -- from a login prompt to a shell that has answered; the offset past the answer
                logIn from = do
                    atLogin <- expect "login: " from 300
                    send "root"
                    atShell <- expect "# " atLogin 60
                    -- typed again until a shell has answered: input typed while
                    -- login hands over may be flushed
                    retrying 6 $ do
                        send "echo pid1=$(cat /proc/1/comm) sum=$((6*7))"
                        try (expect "pid1=salmon-init sum=42" atShell 10)
            flip finally (dumpTranscript transcript) $ do
                atShell <- logIn 0
                _ <- expect "salmon-init: console: started /sbin/agetty" 0 1
                send "echo os=$(. /etc/os-release; echo $ID) tty=$(tty) user=$(id -un) root=$(findmnt -no FSTYPE /)"
                atOut <- expect "os=debian tty=/dev/ttyS0 user=root root=9p" atShell 10
                -- PID 1 keeps the getty: leaving the shell leads to another login
                send "exit"
                atAgain <- expect "salmon-init: console: started /sbin/agetty" atOut 30
                again <- logIn atAgain
                send "kill -USR2 1"
                off <- waitPoweredOff ph qemuLog transcript monitorPath (120 :: Int)
                assertBool "the guest powered itself off" off
                _ <- expect "salmon-init: sync, then" again 1
                pure ()
  where
    orElse act dflt = either (\(_ :: SomeException) -> dflt) id <$> try act

    -- also when the case fails: that is when it is wanted
    dumpTranscript ref = do
        verbose <- lookupEnv "SALMON_INIT_VM_TRANSCRIPT"
        when (verbose == Just "1") $ readIORef ref >>= \acc -> hPutStrLn stderr ("--- serial ---\n" <> C8.unpack acc)

    retrying :: Int -> IO (Either SomeException a) -> IO a
    retrying n act = do
        r <- act
        case r of
            Right a -> pure a
            Left e
                | n <= 1 -> assertFailure ("no shell answered: " <> show e)
                | otherwise -> retrying (n - 1) act

-- | Connects to qemu's serial socket (qemu waits for this client before it starts the guest).
connectSerial :: ProcessHandle -> IO String -> FilePath -> Int -> IO Socket
connectSerial ph qemuLog path tenths = do
    s <- socket AF_UNIX Stream defaultProtocol
    withFdSocket s setCloseOnExecIfNeeded
    r <- try (connect s (SockAddrUnix path))
    case r of
        Right () -> pure s
        Left (_ :: SomeException) -> do
            close s
            exited <- getProcessExitCode ph
            case exited of
                Just code -> qemuLog >>= \l -> assertFailure ("qemu exited (" <> show code <> ") before its serial socket was there:\n" <> l)
                Nothing
                    | tenths <= 0 -> assertFailure "qemu never opened its serial socket"
                    | otherwise -> threadDelay 100000 >> connectSerial ph qemuLog path (tenths - 1)

readInto :: Socket -> IORef ByteString.ByteString -> IO ()
readInto s ref = forever $ do
    bs <- SocketBS.recv s 4096
    if ByteString.null bs
        then threadDelay 100000
        else atomicModifyIORef' ref (\acc -> (acc <> bs, ()))

{- | Waits for @needle@ to appear in the transcript after byte @from@; the
offset just past it. Fails, with the end of the transcript and qemu's own
output, after @seconds@ or as soon as qemu has exited.
-}
waitFor :: ProcessHandle -> IO String -> IORef ByteString.ByteString -> String -> Int -> Int -> IO Int
waitFor ph qemuLog ref needle from seconds = go (seconds * 10)
  where
    pat = C8.pack needle
    go n = do
        acc <- readIORef ref
        let (before, found) = ByteString.breakSubstring pat (ByteString.drop from acc)
        if not (ByteString.null found)
            then pure (from + ByteString.length before + ByteString.length pat)
            else do
                exited <- getProcessExitCode ph
                case exited of
                    Just code -> giveUp acc ("qemu exited (" <> show code <> ")")
                    Nothing
                        | n <= 0 -> giveUp acc ("no " <> show needle <> " within " <> show seconds <> "s")
                        | otherwise -> threadDelay 100000 >> go (n - 1)
    giveUp acc why = do
        l <- qemuLog
        assertFailure (why <> "\n--- serial (last 3000 bytes) ---\n" <> C8.unpack (lastBytes 3000 acc) <> "\n--- qemu ---\n" <> l)
    lastBytes k bs = ByteString.drop (ByteString.length bs - k) bs

-- | Asks the monitor until it says the guest is powered off, up to @seconds@.
waitPoweredOff :: ProcessHandle -> IO String -> IORef ByteString.ByteString -> FilePath -> Int -> IO Bool
waitPoweredOff ph qemuLog ref monitor seconds = go (seconds * 2)
  where
    go :: Int -> IO Bool
    go n = do
        st <- Qemu.poweredOff monitor
        case st of
            Just True -> pure True
            _ -> do
                exited <- getProcessExitCode ph
                case exited of
                    Just code -> do
                        acc <- readIORef ref
                        l <- qemuLog
                        assertFailure ("qemu exited (" <> show code <> ") instead of staying in shutdown\n" <> C8.unpack acc <> "\n" <> l)
                    Nothing
                        | n <= 0 -> pure False
                        | otherwise -> threadDelay 500000 >> go (n - 1)

-- | @quit@ on the monitor, then up to 10 s for qemu to go, then SIGTERM.
stopQemu :: FilePath -> ProcessHandle -> IO ()
stopQemu monitor ph = do
    running <- (== Nothing) <$> getProcessExitCode ph
    unless (not running) $ void (Qemu.monitorCommand monitor "quit")
    gone <- timeout 10000000 (waitForProcess ph)
    case gone of
        Just _ -> pure ()
        Nothing -> terminateProcess ph >> void (waitForProcess ph)
