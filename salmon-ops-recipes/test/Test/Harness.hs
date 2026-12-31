-- | Generic plumbing to run 'Op' graphs for real (no mocking) and observe
-- what happened, on top of the existing 'Salmon.Actions.UpDown' machinery.
--
-- The rest of the test suite is organized in tiers by IO cost/blast-radius:
--
--   * Layer 0 (structural): 'evalDeps' on an 'Op', no side effects at all.
--   * Layer 1 (sandboxed IO): real 'up'\/'down' against a throwaway temp dir
--     or ephemeral resource, via 'runUpCapturing'\/'runDown'.
--   * Layer 2 (system services): real IO against a service that only exists
--     inside a disposable podman container, dogfooding "Podman.pullImage"\/
--     "Podman.runContainer" as the sandbox provisioner (see "Test.PodmanSpec").
--   * Layer 3 (whole-machine): real IO against a qemu VM booted from a
--     caller-prepared "Salmon.Builtin.Nodes.Debian.Debootstrap" rootfs,
--     dogfooding "Salmon.Builtin.Nodes.LinuxBridge"\/"Salmon.Builtin.Nodes.Qemu"
--     as the sandbox provisioner, for recipes Layer 2's containers can't
--     exercise well (real systemd-as-PID-1, real network interfaces). See
--     @specs/qemu-test-vms.md@ for the design.
module Test.Harness (
    -- * capturing UpDown traversal reports
    capture,
    runUpCapturing,
    runUpGathered,
    runUp,
    runDown,
    runDownCapturing,
    hearing,

    -- * scratch filesystem
    withTempDir,
    withSocketDir,
    withUmask,
    replaceFile,
    writeExecutable,
    privatePipe,

    -- * skipping tests when a precondition isn't met
    requireExecutable,
    askUserManager,

    -- * podman-backed sandboxes (Layer 2)
    podmanTrack,
    withContainer,
    withContainerPorts,
    freeTcpPort,
    freshContainerName,
    podmanFailures,
    podmanExec_,
    podmanExecCapture,

    -- * redirecting a recipe's system binaries into a container via PATH shims
    withShimmedPath,
    withPrependedPath,

    -- * qemu-backed sandboxes (Layer 3)
    testBridge,
    testBridgeCidr,
    testVmAddr,
    testVmAddr2,
    testVmAddr3,
    testVmAddr4,
    testVmAddr5,
    testVmAddr6,
    testVmAddr7,
    testVmAddr8,
    testVmAddrAt,
    vmAddrIn,
    vmAddrBlocks,
    firstFreeBlock,
    addrAnswers,
    macForAddr,
    vmSshCaCredential,
    vmSshCaKernelArg,
    vmSshDropIn,
    ensureTestBridge,
    detachFromBridge,
    reattachToBridge,
    withVm,
    withVmAt,
    withVmsSharingRootAt,
    withVmTrees,
    vmRootfs,
    vmRootfsUnder,
    defaultVmRootfsBase,
    VmAccess (..),
    withVmAtSized,
    withVmOnDisk,
    DiskVm (..),
    defaultVmMemoryMb,
    sshToVm,
    sshArgv,
    quoteForRemoteShell,
    scpToVm,
    waitForSsh,
    guestBinary,
    testHarnessUser,
    hasVmPrivileges,
    vmTierOptedIn,
    vmTierOptInSkip,
    kvmUsable,
    hasCapability,
) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (mapConcurrently)
import Control.Concurrent.MVar (MVar, newMVar, withMVar)
import Control.Concurrent.STM (atomically, modifyTVar', newTVarIO, readTVar, readTVarIO, retry)
import Control.Exception (IOException, bracket, bracket_, evaluate, onException, try)
import Control.Monad (forM_, unless, void)
import Control.Monad.Identity (Identity, runIdentity)
import qualified Data.ByteString.Base64 as Base64
import qualified Data.ByteString.Char8 as ByteString
import Data.IORef
import qualified Data.ByteString.Lazy as LByteString
import Data.List (intercalate, isInfixOf)
import qualified Data.List as List
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Network.Socket as Socket
import Numeric (showHex)
import Foreign.C.Error (eCONNREFUSED, Errno (..))
import GHC.IO.Exception (IOException (ioe_errno))
import System.Timeout (timeout)
import qualified Salmon.Actions.UpDown as UpDown
import Salmon.Actions.UpDown (downTree, upTree)
import qualified Salmon.Op.Gather as Gather
import qualified Salmon.Op.Rewrite as Rewrite
import Salmon.Builtin.Extension (Extension (..), Op, Track', ignoreTrack)
import qualified Salmon.Builtin.NodeLog as NodeLog
import qualified Salmon.Builtin.Nodes.Binary as Binary
import qualified Salmon.Builtin.Nodes.Debian.TreeLock as TreeLock
import qualified Salmon.Builtin.Nodes.Keys as Keys
import qualified Salmon.Builtin.Nodes.LinuxBridge as LinuxBridge
import qualified Salmon.Builtin.Nodes.Podman as Podman
import qualified Salmon.Builtin.Nodes.Qemu as Qemu
import qualified Salmon.Builtin.Nodes.Ssh as Ssh
import qualified Salmon.Builtin.Nodes.Systemd as Systemd
import qualified SreBox.GuestFixtures as GuestFixtures
import Salmon.Reporter (Reporter, ReporterM (..))
import System.CPUTime (getCPUTime)
import System.Directory (XdgDirectory (XdgConfig), canonicalizePath, createDirectoryIfMissing, doesDirectoryExist, findExecutable, getTemporaryDirectory, getXdgDirectory, renameFile)
import System.Environment (lookupEnv, setEnv, unsetEnv)
import System.Exit (ExitCode (..))
import System.FilePath (takeDirectory, takeFileName, (</>))
import System.IO (Handle, IOMode (WriteMode), SeekMode (AbsoluteSeek), hPutStrLn, hSetFileSize, stderr, withFile)
import System.Posix.IO (FdOption (CloseOnExec), LockRequest (WriteLock), OpenFileFlags (cloexec, creat), OpenMode (ReadWrite), closeFd, createPipe, defaultFileFlags, fdToHandle, openFd, setFdOption, setLock, waitToSetLock)
import System.IO.Temp (withSystemTempDirectory, withTempDirectory)
import System.IO.Unsafe (unsafePerformIO)
import System.Posix.Files (fileAccess, setFileCreationMask, setFileMode)
import System.Posix.Types (FileMode)
import System.Posix.Process (getProcessID)
import System.Posix.User (getEffectiveUserID, getLoginName)
import System.Process (CmdSpec (..), CreateProcess (cmdspec), createProcess, proc, readProcessWithExitCode, terminateProcess, waitForProcess)

-- | Build a reporter that accumulates every emitted value, in order, plus a
-- way to read them back out. Good enough for single-threaded test runs.
capture :: IO (Reporter a, IO [a])
capture = do
    ref <- newIORef []
    let r = ReporterM $ \x -> atomicModifyIORef' ref (\xs -> (x : xs, ()))
    pure (r, reverse <$> readIORef ref)

{- | Hear what nodes say ("Salmon.Builtin.NodeLog") while the body runs. It is
handed a wait for a line starting with this text (said already, or not yet)
and the lines so far, oldest first: those of every node of the process.
-}
hearing :: ((Text.Text -> IO ()) -> IO [Text.Text] -> IO a) -> IO a
hearing body = do
    heard <- newTVarIO []
    let awaitLine t = atomically $ do
            ls <- readTVar heard
            unless (any (t `Text.isPrefixOf`) ls) retry
    NodeLog.withSink (ReporterM (\l -> atomically (modifyTVar' heard (NodeLog.lineText l :)))) $
        body awaitLine (reverse <$> readTVarIO heard)

-- | 'Op'-graph traversal is 'Identity'-effectful in this codebase; both
-- entry points below hardcode that natural transformation.
nat :: Identity a -> IO a
nat = pure . runIdentity

-- | Run 'upTree' and return the full traversal trace (Eval\/Skip\/Blocked
-- per node, one report per node), so idempotency\/dedup can be asserted on
-- directly instead of only inferring it from side effects.
runUpCapturing :: Op -> IO [UpDown.Report Extension]
runUpCapturing o = do
    (r, readBack) <- capture
    _ <- upTree r nat o
    readBack

{- | 'runUpCapturing' as the command line's @run up@ does it: with
"Salmon.Op.Gather" among the rewrites, so that like nodes go together.
-}
runUpGathered :: Op -> IO [UpDown.Report Extension]
runUpGathered o = do
    (r, readBack) <- capture
    dag <- UpDown.expandDag r nat o
    _ <- UpDown.upDag UpDown.alwaysRequired r (Rewrite.computedDag (Rewrite.rewrite [Gather.gather] (Rewrite.wholeGraph dag) dag))
    readBack

{- | Run 'upTree' when you only care about the side effects, not the trace.
Returns whether everything actually succeeded (see 'UpDown.upTree') — most
callers that don't check it explicitly still get a real postcondition
assertion elsewhere in the test, but the result is there for callers that
want to assert on it directly instead.
-}
runUp :: Op -> IO Bool
runUp o = do
    (r, _) <- capture
    upTree r nat o

runDown :: Op -> IO Bool
runDown o = do
    (r, _) <- capture
    downTree r nat o

-- | 'runDown', keeping the trace — the teardown counterpart of
-- 'runUpCapturing'. Note 'downTree' reports more than per-node outcomes:
-- 'Salmon.Actions.UpDown.Conflicting' comes from the 'Salmon.Op.Dag' fold,
-- before any node runs.
runDownCapturing :: Op -> IO [UpDown.Report Extension]
runDownCapturing o = do
    (r, readBack) <- capture
    _ <- downTree r nat o
    readBack

{- | A pipe neither end of which a child process may inherit.

The suite runs spec groups in parallel in one process, some of them spawn
processes, and nothing in the tree passes @close_fds@, so a child spawned
meanwhile inherits every descriptor not marked close-on-exec. A child holding
a copy of a loop's stdin write end keeps the loop from ever reading end of
input. @process@'s 'System.Process.createPipe' is plain; use this instead for
any pipe a test expects to see EOF on.
-}
privatePipe :: IO (Handle, Handle)
privatePipe = do
    (r, w) <- createPipe
    forM_ [r, w] $ \fd -> setFdOption fd CloseOnExec True
    (,) <$> fdToHandle r <*> fdToHandle w

-- | A fresh, auto-cleaned-up temp directory for filesystem-touching nodes.
withTempDir :: (FilePath -> IO a) -> IO a
withTempDir = withSystemTempDirectory "salmon-ops-recipes-test"

{- | A fresh, auto-cleaned-up temp directory for a test that binds a unix
socket under it (a serve loop's @--listen@/@--http@, a qemu monitor).

A unix socket's path is limited to about 100 bytes (@sun_path@), and
'withTempDir' lives under @$TMPDIR@, which can be a long path (a directory
deep in a worktree, set to spare a small @/tmp@): the socket's bind then fails
with @PathTooLong@ and the test fails for a reason that is not its own. This
one uses 'shortTempBase' instead. Keep large files out of it: when @$TMPDIR@
is long, it is on @/tmp@.
-}
withSocketDir :: (FilePath -> IO a) -> IO a
withSocketDir act = do
    base <- shortTempBase
    withTempDirectory base "salmon-sock" act

{- | @$TMPDIR@ (as 'getTemporaryDirectory' reads it) when it is at most 32
bytes, which leaves a socket under a fresh directory in it well inside the
limit; @/tmp@ otherwise. With neither, the test fails here, saying why.
-}
shortTempBase :: IO FilePath
shortTempBase = do
    tmp <- getTemporaryDirectory
    if length tmp <= shortTempBaseMax
        then pure tmp
        else do
            hasTmp <- doesDirectoryExist "/tmp"
            if hasTmp
                then pure "/tmp"
                else ioError (userError ("the temporary directory " <> show tmp <> " is longer than " <> show shortTempBaseMax <> " bytes, too long for a unix socket under it, and there is no /tmp: set TMPDIR to a shorter path"))

shortTempBaseMax :: Int
shortTempBaseMax = 32

{- | Run with the process umask set to this value, restored afterwards.
The umask is process-wide and the suite runs groups in parallel, so files
other tests create meanwhile get it too: use it only with the usual values
(@0o022@) and only around a short action. Callers are serialised by a lock,
so two of them never restore each other's value.
-}
withUmask :: FileMode -> IO a -> IO a
withUmask mask act =
    withMVar umaskLock $ \() ->
        bracket (setFileCreationMask mask) setFileCreationMask (const act)

umaskLock :: MVar ()
umaskLock = unsafePerformIO (newMVar ())
{-# NOINLINE umaskLock #-}

{- | Put these bytes at this path the way a publisher should: written to a
dot-file beside it and renamed over it. Use it for any file a reader in the
same process may have open at that moment (a @--follow@ registry document
under a running fetcher): GHC locks files per process, so writing in place
while another thread has the file open for reading throws "resource busy
(file is locked)". A rename opens nothing and cannot be refused, and the
reader sees the old bytes or the new ones, never half of each. The parent
directory is created if missing. -}
replaceFile :: FilePath -> LByteString.ByteString -> IO ()
replaceFile path bytes = do
    createDirectoryIfMissing True (takeDirectory path)
    let tmp = takeDirectory path </> ("." <> takeFileName path <> ".tmp")
    LByteString.writeFile tmp bytes
    renameFile tmp path

{- | Write an executable stand-in (a script some test will exec, or have the
code under test exec through @PATH@), mode 0755. Use it, never 'writeFile'
then a chmod, for any file that is executed afterwards.

The bytes are written by a child (@sh -c 'cat > ...'@), not by this process.
GHC opens files without @O_CLOEXEC@, the suite runs its groups in parallel in
one process, and nothing passes @close_fds@: a child another group spawns
while this process holds the script open for writing inherits that
descriptor and keeps it until it exits, and exec'ing a file anything holds
open for writing fails with ETXTBSY ("Text file busy"). Marking the handle
close-on-exec would only narrow that to the window between another child's
fork and its exec; writing in a child leaves no copy of the write end in
this process for anyone to inherit. A write-then-rename does not help: the
rename keeps the inode, and the inode is what is busy.
-}
writeExecutable :: FilePath -> String -> IO ()
writeExecutable path body = do
    (code, out, err) <- readProcessWithExitCode "sh" ["-c", "cat > \"$1\" && chmod 755 \"$1\"", "sh", path] body
    unless (code == ExitSuccess) $
        ioError (userError ("writing the executable " <> path <> " failed:\n" <> out <> err))

-- | Layer-2 tests need a real binary on PATH (podman, postgres, ...). Rather
-- than failing the suite on a machine that doesn't have it, skip loudly:
-- print a note and report the test as passing-vacuously.
requireExecutable :: String -> IO () -> IO ()
requireExecutable name act = do
    found <- findExecutable name
    case found of
        Just _ -> act
        Nothing ->
            hPutStrLn stderr $
                "SKIPPED: `" <> name <> "` not found on PATH; this Layer 2 test needs it installed to run for real"

{- | What the user's systemd manager says of itself: exit code, output, error.
A machine with no @systemctl@ at all answers a failure like one with no
manager running, so that a spec asking this skips there and does not fail.
-}
askUserManager :: IO (ExitCode, String, String)
askUserManager =
    findExecutable "systemctl" >>= \found -> case found of
        Just _ -> readProcessWithExitCode "systemctl" ["--user", "is-system-running"] ""
        Nothing -> pure (ExitFailure 127, "", "no systemctl on PATH")

-------------------------------------------------------------------------------
-- Podman-backed sandboxes.
--
-- Dogfoods "Podman.pullImage"\/"Podman.runContainer"\/"Podman.runContainer"'s
-- 'down' (i.e. runs them for real through 'runUp'\/'runDown', exactly like
-- production code would) as the sandbox provisioner and cleaner-upper —
-- there is no hand-rolled @podman rm -f@ shell-out here at all, since the
-- Podman nodes now carry a real teardown of their own. We pick the
-- container's name ourselves (so it's known up front and 'down' has a
-- stable target), rather than needing to recover an id from `podman run`'s
-- stdout.

-- | Assumes podman is already installed on the host\/CI image running the
-- test (checked by 'requireExecutable' at the call site).
podmanTrack :: Track' (Binary.Binary "podman")
podmanTrack = ignoreTrack

-- | Pull an image and run it under a fresh, unique name (dogfooding the
-- project's own Podman ops both ways), and guarantee cleanup via the
-- production 'down' action afterwards, however the action exits (including
-- on exception). The pulled image itself is left in the local cache — only
-- the container is torn down — since removing shared image cache on every
-- test run would be needlessly destructive and slow subsequent runs down.
withContainer :: Podman.Image -> Podman.PortMapping -> (String -> IO a) -> IO a
withContainer img pm = withContainerPorts img [pm]

-- | 'withContainer' publishing several ports.
withContainerPorts :: Podman.Image -> [Podman.PortMapping] -> (String -> IO a) -> IO a
withContainerPorts img pms act =
    bracket bringUp cleanup (act . fst)
  where
    cleanup :: (String, Op) -> IO ()
    cleanup (_, runOp) = void (runDown runOp)

    bringUp :: IO (String, Op)
    bringUp = do
        cname <- freshContainerName
        (reporter, readBack) <- capture
        let reg = Podman.dockerRegistry
            opts = Podman.noRunOptions{Podman.runPorts = pms}
            pullOp = Podman.pullImage reporter podmanTrack reg img
            runOp = Podman.runContainer reporter podmanTrack reg img cname opts
            failWith what = do
                failures <- podmanFailures <$> readBack
                fail $
                    "withContainer: "
                        <> what
                        <> " failed"
                        <> concatMap ("\n  " <>) failures
                        <> portHint failures
        pullOk <- runUp pullOp
        unless pullOk (failWith "pulling the sandbox image")
        -- A `podman run` that fails at start leaves the container behind,
        -- Created, under a name 'bracket' never hands to 'cleanup': remove it
        -- here, or every failed run leaks one.
        runOk <- runUp runOp `onException` runDown runOp
        unless runOk $ do
            _ <- runDown runOp
            failWith "starting the sandbox container"
        pure (Text.unpack (Podman.getContainerName cname), runOp)

    portHint :: [String] -> String
    portHint failures
        | any ("address already in use" `isInfixOf`) failures =
            "\n  host port "
                <> intercalate "/" (fmap (Text.unpack . Podman.portOnHost) pms)
                <> " is taken: another run of the suite on this host, or a container left over from a killed one"
                <> " (podman ps -a --filter name=salmon-ops-recipes-test-)"
        | otherwise = ""

{- | Every podman command in a captured trace that exited non-zero, as its
argv, exit code and stderr: what 'withContainer' says when it fails, instead
of a bare "failed".
-}
podmanFailures :: [Podman.Report] -> [String]
podmanFailures = mapMaybe (failed . binaryReport)
  where
    binaryReport :: Podman.Report -> Maybe Binary.Report
    binaryReport r = case r of
        Podman.PullImage _ _ b -> Just b
        Podman.BuildImage _ _ b -> Just b
        Podman.PushImage _ _ b -> Just b
        Podman.PushImageById _ _ _ b -> Just b
        Podman.PushedImageDigest{} -> Nothing
        Podman.LoginRegistry{} -> Nothing
        Podman.LogoutRegistry _ _ b -> Just b
        Podman.RunContainer _ _ _ _ b -> Just b
        Podman.CreateNetwork _ b -> Just b
        Podman.RemoveImage _ _ b -> Just b
        Podman.RemoveBuiltImage _ b -> Just b
        Podman.RemoveContainer _ b -> Just b
        Podman.RemoveNetwork _ b -> Just b

    failed :: Maybe Binary.Report -> Maybe String
    failed (Just (Binary.Requested _ b)) = failed (Just b)
    failed (Just (Binary.CommandStopped p (ExitFailure n) _ err)) =
        Just (unwords (argv p) <> " exited " <> show n <> ": " <> ByteString.unpack (trimEnd err))
    failed _ = Nothing

    argv p = case cmdspec p of
        RawCommand exe args -> exe : args
        ShellCommand cmd -> [cmd]

    trimEnd = ByteString.dropWhileEnd (`elem` (" \n\r\t" :: String))

{- | A TCP port nothing listens on right now, from the kernel: bind port 0 on
every address (as podman's rootlessport binds a published port), read it
back, close. Still a race with whatever binds next, but no longer one fixed
number shared by every concurrent run of the suite on the host.
-}
freeTcpPort :: IO Text.Text
freeTcpPort =
    bracket (Socket.socket Socket.AF_INET Socket.Stream Socket.defaultProtocol) Socket.close $ \sock -> do
        Socket.bind sock (Socket.SockAddrInet 0 0)
        port <- Socket.socketPort sock
        pure (Text.pack (show port))

-- | CPU time at picosecond resolution is more than enough entropy to keep
-- concurrent\/successive test containers from colliding on a name.
freshContainerName :: IO Podman.ContainerName
freshContainerName = do
    t <- getCPUTime
    pure (Podman.ContainerName (Text.pack ("salmon-ops-recipes-test-" <> show t)))

-- | Run a command inside an already-running container, discarding its output.
-- Used for sandbox setup steps (installing prerequisites) that are not
-- themselves the thing under test.
podmanExec_ :: String -> [String] -> IO ()
podmanExec_ containerId args = do
    (code, out, err) <- readProcessWithExitCode "podman" (["exec", "-i", containerId] <> args) ""
    case code of
        ExitSuccess -> pure ()
        ExitFailure n ->
            error $
                "podmanExec_ " <> show args <> " failed with exit " <> show n <> "\nstdout: " <> out <> "\nstderr: " <> err

-- | Like 'podmanExec_', but for postcondition checks: hands back the full
-- (exit code, stdout, stderr) instead of throwing on failure.
podmanExecCapture :: String -> [String] -> IO (ExitCode, String, String)
podmanExecCapture containerId args =
    readProcessWithExitCode "podman" (["exec", "-i", containerId] <> args) ""

-------------------------------------------------------------------------------
-- Redirecting a recipe's real system binaries (apt-get, sudo, pg_ctlcluster,
-- ...) into a podman container.
--
-- Recipes call these binaries directly by name via 'System.Process.proc',
-- with no indirection to hook into — so the only way to run their *real*
-- logic against a sandbox instead of the host is to put lookalike wrapper
-- scripts earlier on PATH that forward the invocation into the container via
-- @podman exec@. This tests the recipe's actual command construction and
-- graph wiring for real, unmodified, while keeping the destructive parts
-- (apt installs, service starts) confined to the disposable container.

-- | Create shims for the given command names that all forward into
-- @containerId@, prepend them to PATH for the duration of the action, and
-- restore the original PATH afterwards.
withShimmedPath :: String -> [String] -> IO a -> IO a
withShimmedPath containerId commands act =
    withSystemTempDirectory "salmon-ops-recipes-test-shims" $ \dir -> do
        mapM_ (writeShim dir) commands
        withPrependedPath dir act
  where
    writeShim :: FilePath -> String -> IO ()
    writeShim dir cmd = do
        writeExecutable (dir </> cmd) $
            unlines
                [ -- Absolute shebang on purpose: `#!/usr/bin/env bash` would
                  -- have `env` resolve "bash" via the (now shim-prepended)
                  -- PATH, which — if "bash" is itself one of the shimmed
                  -- commands — finds this very script and recurses into
                  -- itself forever instead of running real bash.
                  "#!/bin/bash"
                , "exec podman exec -i " <> containerId <> " " <> cmd <> " \"$@\""
                ]

withPrependedPath :: FilePath -> IO a -> IO a
withPrependedPath dir act = do
    original <- lookupEnv "PATH"
    bracket_
        (setEnv "PATH" (dir <> maybe "" (":" <>) original))
        (maybe (unsetEnv "PATH") (setEnv "PATH") original)
        act

-------------------------------------------------------------------------------
-- qemu-backed sandboxes (Layer 3).
--
-- Mirrors the podman section above in spirit: dogfoods
-- "Salmon.Builtin.Nodes.LinuxBridge"'s and "Salmon.Builtin.Nodes.Qemu"'s own
-- up\/down through 'runUp'\/'runDown' as the sandbox provisioner, real IO, no
-- mocking. Unlike podman, this needs real host privilege (@CAP_NET_ADMIN@
-- for the bridge\/tap devices, plus whatever qemu itself needs) that is
-- assumed already available to whoever runs this tier — a documented
-- prerequisite, same stance @specs/qemu-test-vms.md@'s privilege open
-- question leans towards, rather than this harness trying to sudo on its
-- own behalf. As of the tap-owner\/unprivileged-qemu change (see
-- 'testHarnessUser'\/'hasVmPrivileges'), that prerequisite no longer has to
-- mean root: a one-time @setcap@ on @ip@ and @qemu-system-x86_64@ plus
-- @kvm@ group membership is enough for routine test runs, with root (or
-- @sudo@) only still needed, once, for granting those capabilities. The
-- rootfses can be built either as root or without it
-- (@salmon-qemu-rootless-rootfs@, "Salmon.Builtin.Nodes.Debian.RootlessTree"),
-- and 'vmRootfs' says where the specs look for them.
--
-- The guest-networking scheme here (static IP via the kernel @ip=@ cmdline
-- parameter, assumed @eth0@ naming) has booted for real: "Test.QemuSmokeSpec"
-- passed on 2026-12-18 (Ubuntu 26.04 host, qemu 10.2.1 with KVM, a Debian
-- 13.8 guest), unprivileged, through the grants below.
--
-- The whole tier is opt-in: nothing boots without @SALMON_TEST_VMS=1@
-- ('vmTierOptedIn').

ipTrack :: Track' (Binary.Binary "ip")
ipTrack = ignoreTrack

qemuBinTrack :: Track' (Binary.Binary "qemu-system-x86_64")
qemuBinTrack = ignoreTrack

systemctlTrack :: Track' (Binary.Binary "systemctl")
systemctlTrack = ignoreTrack

{- | The unprivileged host user this tier's tap device and qemu process
itself now run as (see 'withVmAt'), instead of root — prefers @SUDO_USER@
(set when this suite is still invoked via a transitional @sudo@, e.g. for
the one-time steps in 'hasVmPrivileges''s haddock) and falls back to the
process's own login name, which is what a non-sudo invocation already is.
Both the tap's owner and the systemd unit's @User=@\/@Group=@ use this same
name — relies on the Debian\/Ubuntu convention of a private group sharing
the user's name (true for any normal, non-system account).
-}
testHarnessUser :: IO Text.Text
testHarnessUser = do
    viaSudo <- lookupEnv "SUDO_USER"
    case viaSudo of
        Just u | not (null u) -> pure (Text.pack u)
        _ -> Text.pack <$> getLoginName

{- | Whether the qemu (Layer 3) specs are asked for: @SALMON_TEST_VMS=1@.

Opt-in by an explicit switch, not only by having built the machine for it:
once a host has the grants and a rootfs ('hasVmPrivileges', the smoke tree
@salmon-dev-host@ builds), a plain @cabal test salmon-ops-recipes@ would
otherwise boot guests on every run. Every spec of the tier checks this
first and skips loudly ('vmTierOptInSkip') without it.
-}
vmTierOptedIn :: IO Bool
vmTierOptedIn = (== Just "1") <$> lookupEnv "SALMON_TEST_VMS"

{- | Where a Layer 3 spec finds the guest tree it boots: @BASE\/NAME\/root@,
@BASE@ being @$SALMON_TEST_VMS_ROOT@ when it is set and not empty, else
'defaultVmRootfsBase' (where the @sudo@-built trees have always been).
A tree built without root ("Salmon.Builtin.Nodes.Debian.RootlessTree",
@salmon-qemu-rootless-rootfs@) can live anywhere the user can write, and
this is how a run is pointed at it. Read once per process.
-}
vmRootfs :: String -> FilePath
vmRootfs = vmRootfsUnder vmRootfsBaseFromEnv

{-# NOINLINE vmRootfsBaseFromEnv #-}
vmRootfsBaseFromEnv :: Maybe FilePath
vmRootfsBaseFromEnv = unsafePerformIO (lookupEnv "SALMON_TEST_VMS_ROOT")

-- | 'vmRootfs' with the variable's value given.
vmRootfsUnder :: Maybe FilePath -> String -> FilePath
vmRootfsUnder base name = maybe defaultVmRootfsBase id (mfilterNonEmpty base) </> name </> "root"
  where
    mfilterNonEmpty (Just b) | not (null b) = Just b
    mfilterNonEmpty _ = Nothing

defaultVmRootfsBase :: FilePath
defaultVmRootfsBase = "/var/lib/salmon-test-vms"

-- | What a Layer 3 spec prints when 'vmTierOptedIn' is false.
vmTierOptInSkip :: String
vmTierOptInSkip = "SALMON_TEST_VMS is not 1; the qemu (Layer 3) specs are opt-in"

{- | Whether this process can open @\/dev\/kvm@ read-write, which is what
@-enable-kvm@ needs. Asked rather than assumed: a host whose user is not in
the @kvm@ group can still be granted it by an ACL (as on the dev host), and
a host with no KVM at all boots under TCG instead of failing to start qemu.
-}
kvmUsable :: IO Bool
kvmUsable = either (const False) id <$> (try (fileAccess "/dev/kvm" True True False) :: IO (Either IOException Bool))

{- | Whether the calling process can plausibly bring up this tier without
being root: either it already is root (the original, still-supported
mode), or the two binaries this tier shells out to for privileged
operations have been granted just enough Linux capability to do those
operations as an unprivileged user —

* @capsh@ (not @ip@ itself!) needs @cap_net_admin@, to raise it into its
  own ambient set before exec'ing the real, uncapped @ip@ —
  'Salmon.Builtin.Nodes.LinuxBridge.ipLinkCommand's haddock has the full
  story, but the short version: granting @cap_net_admin@ to @ip@ directly
  does not work, because iproute2 unconditionally drops its entire
  effective\/permitted\/inheritable capability set at startup and only
  trusts the *ambient* set afterwards — which a plain file-capability grant
  can never populate (the kernel zeroes ambient for any exec of a
  "privileged" file). Hand-validated 2026-09-08 via @strace@ on a real
  failing, then real passing, unprivileged @ip link add@.
* @qemu-system-x86_64@ needs @cap_dac_override@ (plus @cap_chown@\/
  @cap_fowner@ for guest-side @chown@\/@chmod@ over 9p) so its
  @security_model=passthrough@ export can still act on behalf of whichever
  uid\/gid a file inside the debootstrapped rootfs actually belongs to
  (e.g. the guest's own @postgres@ account) — without this, an
  unprivileged qemu could only ever access files it happens to already own
  on the host, which a real multi-user rootfs is not. Root granted this
  for free; a plain unprivileged process needs the capability instead of
  full root, not on top of it. Unlike @ip@, qemu does not appear to
  self-drop its capabilities this way — it's a plain file-capability grant.

Both are one-time host setup (@setcap cap_net_admin+eip $(command -v
capsh)@, @setcap cap_dac_override,cap_chown,cap_fowner+eip $(command -v
qemu-system-x86_64)@), same spirit as the KVM group membership already
assumed — see @specs/qemu-test-vms-progress.md@ for the exact commands run
to validate this. @\/dev\/kvm@ access itself is deliberately not re-checked
here: it's already gated by 'Salmon.Builtin.Nodes.Qemu.vm_enable_kvm' being
best-effort (see 'withVmAt') and by plain group membership, no capability
needed.
-}
hasVmPrivileges :: IO Bool
hasVmPrivileges = do
    isRoot <- (== 0) <$> getEffectiveUserID
    if isRoot
        then pure True
        else
            (&&)
                <$> hasCapability "cap_net_admin" "capsh"
                <*> hasCapability "cap_dac_override" "qemu-system-x86_64"

{- | Whether @exe@ (looked up on @PATH@) has been granted @capName@ via
@setcap@. Canonicalizes past any symlink first (e.g. Debian's usrmerge
makes @\/usr\/sbin\/ip@, which @PATH@ finds before the real @\/bin\/ip@, a
symlink) — @getcap@ reports nothing at all for a symlink path, only for the
real file the capability is actually stored on, same reason
'Salmon.Builtin.Nodes.Capabilities.grantCapabilities' itself needs the
canonical path to set it in the first place.
-}
hasCapability :: String -> String -> IO Bool
hasCapability capName exe = do
    mPath <- findExecutable exe
    case mPath of
        Nothing -> pure False
        Just linkedPath -> do
            path <- canonicalizePath linkedPath
            (code, out, _err) <- readProcessWithExitCode "getcap" [path] ""
            pure (code == ExitSuccess && capName `isInfixOf` out)

-- | One shared bridge, left standing across test runs rather than torn down
-- per test — matches @specs/qemu-test-vms.md@'s leaning on bridge lifecycle
-- scope. Only each VM's own tap is created\/destroyed per test.
testBridge :: LinuxBridge.Bridge
testBridge = LinuxBridge.Bridge "salmontest0"

testBridgeCidr :: LinuxBridge.Cidr
testBridgeCidr = LinuxBridge.Cidr "10.99.0.1" 24

{- | The guest addresses of this test process: a block of the bridge's @\/24@.

Every Layer 3 spec boots its guests at fixed offsets ('testVmAddr' is offset
2, the Patroni guests 11 to 13), and two runs on one host (two worktrees, two
sessions) used to boot two guests on one address. Each process now leases one
of 'vmAddrBlocks' blocks of 'vmAddrBlockSize' addresses the first time it asks
for one, and an offset is taken in that block: block 0 is the addresses every
run had before (@10.99.0.2@ ...), block 1 starts at @10.99.0.16@, and so on.

The lease is an @fcntl@ write lock on @\/tmp\/salmon-test-vm-addrs\/block-N@
('vmAddrLeaseDir'), held by this process until it exits however it exits
(a crash included), never by a child (@fcntl@ locks are not inherited, and the
descriptor is close-on-exec). Not under 'shortTempBase': that follows
@$TMPDIR@, and two runs with different @$TMPDIR@s would not see each other's
leases, while the bridge is one per host.

A guest a killed run left running (its user unit outlives the test process)
still holds its address after its lock is gone. So a block is only taken once
none of its addresses answers ('addrAnswers' on the guests' ssh port, all at
once, 'vmAddrProbeTimeout' each); a block that answers is released and the next
one is tried ('firstFreeBlock'). The probe runs only when the bridge exists:
without it no guest can be up, and @10.99.0.0\/24@ would go to the default route.

Without @SALMON_TEST_VMS=1@ nothing is leased and the block is 0: the Layer 0
cases that read these addresses take no lock and get the old values.
-}
testVmAddrAt :: Int -> Text.Text
testVmAddrAt offset
    | offset < 2 || offset > vmAddrBlockSize - 2 =
        error ("testVmAddrAt " <> show offset <> ": an offset is 2 to " <> show (vmAddrBlockSize - 2) <> " (0 and 1 are the block's first addresses, the bridge's own in block 0, and the last of the last block is the broadcast)")
    | otherwise = vmAddrIn vmAddrBlock offset

-- | The address at this offset of this block, without leasing anything.
vmAddrIn :: Int -> Int -> Text.Text
vmAddrIn block offset = Text.pack ("10.99.0." <> show (block * vmAddrBlockSize + offset))

vmAddrBlockSize, vmAddrBlocks :: Int
vmAddrBlockSize = 16
vmAddrBlocks = 256 `div` vmAddrBlockSize

vmAddrLeaseDir :: FilePath
vmAddrLeaseDir = "/tmp/salmon-test-vm-addrs"

-- | This process's block (see 'testVmAddrAt'), leased on first use.
vmAddrBlock :: Int
vmAddrBlock = unsafePerformIO leaseVmAddrBlock
{-# NOINLINE vmAddrBlock #-}

leaseVmAddrBlock :: IO Int
leaseVmAddrBlock = do
    optedIn <- vmTierOptedIn
    if not optedIn
        then pure 0
        else do
            createDirectoryIfMissing True vmAddrLeaseDir
            -- shared by every user who runs the tier (the bridge is), so as
            -- open as /tmp itself; best effort when someone else made it
            _ <- try (setFileMode vmAddrLeaseDir 0o1777) :: IO (Either IOException ())
            bridgeUp <- doesDirectoryExist ("/sys/class/net" </> Text.unpack (LinuxBridge.bridgeName testBridge))
            let answering k
                    | not bridgeUp = pure False
                    | otherwise = do
                        hits <- mapConcurrently (\o -> addrAnswers vmAddrProbeTimeout (vmAddrIn k o) 22) [2 .. vmAddrBlockSize - 2]
                        let squatted = [vmAddrIn k o | (o, True) <- zip [2 .. vmAddrBlockSize - 2] hits]
                        unless (null squatted) $
                            hPutStrLn stderr ("NOTE: Layer 3 address block " <> show k <> " is not leased but " <> intercalate ", " (map Text.unpack squatted) <> " answer (a guest a killed run left up?): skipping the block")
                        pure (not (null squatted))
            block <-
                firstFreeBlock lease answering [0 .. vmAddrBlocks - 1]
                    >>= maybe (ioError (userError ("every one of the " <> show vmAddrBlocks <> " Layer 3 address blocks is leased or has a guest answering (" <> vmAddrLeaseDir <> "): too many runs at once, or guests left running"))) pure
            hPutStrLn stderr ("NOTE: the Layer 3 guests of this run (lease " <> vmAddrLeaseDir </> ("block-" <> show block) <> ") are at " <> Text.unpack (vmAddrIn block 2) <> " to " <> Text.unpack (vmAddrIn block (vmAddrBlockSize - 2)))
            pure block
  where
    -- On success the descriptor is kept open, unreferenced, for the life of
    -- the process: closing it (or any other descriptor of this file) would
    -- drop the lock. The release action is only for a block skipped because
    -- its addresses answer.
    lease k = do
        r <- try $ do
            fd <- openFd (vmAddrLeaseDir </> ("block-" <> show k)) ReadWrite defaultFileFlags{creat = Just 0o666, cloexec = True}
            setLock fd (WriteLock, AbsoluteSeek, 0, 0) `onException` closeFd fd
            pure (closeFd fd)
        pure (either (const Nothing) Just (r :: Either IOException (IO ())))

{- | The first block that can be leased and none of whose addresses answers.
@lease k@ is 'Nothing' when another run holds block @k@, else the action that
gives it back; a leased block whose @answering@ probe is true is given back and
skipped. The probe runs under the lease, so two runs never probe one block at
once and then both take it.
-}
firstFreeBlock :: (Int -> IO (Maybe (IO ()))) -> (Int -> IO Bool) -> [Int] -> IO (Maybe Int)
firstFreeBlock _ _ [] = pure Nothing
firstFreeBlock lease answering (k : ks) = do
    leased <- lease k
    case leased of
        Nothing -> firstFreeBlock lease answering ks
        Just release -> do
            busy <- answering k `onException` release
            if busy
                then release >> firstFreeBlock lease answering ks
                else pure (Just k)

{- | Whether something is at this address: a TCP connect to the port is
accepted, or refused (a live kernel with nothing on the port sends a reset).
No reply within the timeout (microseconds), or an unreachable host, is
'False'. A guest still in its bootloader, or one whose firewall drops the
port, does not answer.
-}
addrAnswers :: Int -> Text.Text -> Int -> IO Bool
addrAnswers micros addr port = do
    let hints = Socket.defaultHints{Socket.addrSocketType = Socket.Stream, Socket.addrFlags = [Socket.AI_NUMERICHOST, Socket.AI_NUMERICSERV]}
    infos <- try (Socket.getAddrInfo (Just hints) (Just (Text.unpack addr)) (Just (show port))) :: IO (Either IOException [Socket.AddrInfo])
    case infos of
        Right (ai : _) -> do
            r <-
                timeout micros $
                    bracket (Socket.openSocket ai) Socket.close $ \sock ->
                        try (Socket.connect sock (Socket.addrAddress ai))
            pure $ case r of
                Nothing -> False
                Just (Right ()) -> True
                Just (Left e) -> fmap Errno (ioe_errno e) == Just eCONNREFUSED
        _ -> pure False

-- | How long 'addrAnswers' waits for each address of a block, in microseconds.
-- A guest on the bridge answers (or resets) in well under a millisecond.
vmAddrProbeTimeout :: Int
vmAddrProbeTimeout = 500000

{- | Fixed offset 2 of this run's block ('testVmAddrAt'), for single-VM tests.
-}
testVmAddr :: Text.Text
testVmAddr = testVmAddrAt 2

-- | A second guest address, for tests that need two VMs up at once
-- (e.g. a primary\/standby pair) via two nested 'withVmAt' calls.
testVmAddr2 :: Text.Text
testVmAddr2 = testVmAddrAt 3

{- | A third address, so a spec that is not part of the primary\/standby pair
can boot without waiting for one of theirs to be free.

Sharing an address between specs does not stop at "they must not run at the
same time": a VM that is still shutting down answers for the next spec's VM,
and ssh reports @Connection closed by 10.99.0.2@ from a host that is not the
one under test. Serializing the specs makes that window small, not absent, so
a spec with no reason to share should not.
-}
testVmAddr3 :: Text.Text
testVmAddr3 = testVmAddrAt 4

-- | A fourth, for "Test.MigratorTemplateSpec", on the same reasoning as 'testVmAddr3'.
testVmAddr4 :: Text.Text
testVmAddr4 = testVmAddrAt 5

{- | A fifth and sixth, for "Test.WireGuardMeshVmsSpec"'s two guests, on the
same reasoning as 'testVmAddr3'.
-}
testVmAddr5, testVmAddr6 :: Text.Text
testVmAddr5 = testVmAddrAt 6
testVmAddr6 = testVmAddrAt 7

{- | A seventh and eighth, for "Test.NetfilterVmsSpec"'s two guests on the
smoke tree ('withVmsSharingRootAt'), on the same reasoning as 'testVmAddr3'.
-}
testVmAddr7, testVmAddr8 :: Text.Text
testVmAddr7 = testVmAddrAt 8
testVmAddr8 = testVmAddrAt 9

{- | Takes a guest's tap off the shared bridge: a partition at the bridge,
below anything the guest runs. Nothing reaches the guest and nothing leaves
it, the harness's own ssh included, so whatever a spec does while it lasts
it does from the other machines; 'reattachToBridge' heals it. Needs the same
@cap_net_admin@ as the tap itself (see 'hasVmPrivileges').
-}
detachFromBridge :: VmAccess -> IO ()
detachFromBridge vm = do
    (r, _) <- capture
    Binary.untrackedExec LinuxBridge.ipLinkCommand (LinuxBridge.SetNoMaster vm.vmTap) "" r

-- | Puts a guest's tap back on the shared bridge, undoing 'detachFromBridge'.
reattachToBridge :: VmAccess -> IO ()
reattachToBridge vm = do
    (r, _) <- capture
    Binary.untrackedExec LinuxBridge.ipLinkCommand (LinuxBridge.SetMaster vm.vmTap testBridge) "" r

-- | Ensures the shared test bridge (and its address) exist. Idempotent via
-- the production 'LinuxBridge.bridgeAddr' op's own @check@ — safe to call
-- before every test.
--
-- Two runs starting at once would both find the bridge missing and both
-- add it, and the second @ip link add@ fails: the check and the add are
-- held under a lock on a file next to the address leases (an @fcntl@
-- lock, which serializes processes, plus a lock in this process, which
-- serializes its threads: @fcntl@ locks do not).
ensureTestBridge :: IO ()
ensureTestBridge =
    withMVar bridgeLock $ \() -> do
        createDirectoryIfMissing True vmAddrLeaseDir
        _ <- try (setFileMode vmAddrLeaseDir 0o1777) :: IO (Either IOException ())
        bracket
            (openFd (vmAddrLeaseDir </> "bridge") ReadWrite defaultFileFlags{creat = Just 0o666, cloexec = True})
            closeFd
            (\fd -> waitToSetLock fd (WriteLock, AbsoluteSeek, 0, 0) >> bringUpBridge)

bridgeLock :: MVar ()
bridgeLock = unsafePerformIO (newMVar ())
{-# NOINLINE bridgeLock #-}

bringUpBridge :: IO ()
bringUpBridge = do
    (nodeReporter, _) <- capture
    (traceReporter, readBack) <- capture
    ok <- upTree traceReporter nat (LinuxBridge.bridgeAddr nodeReporter ipTrack testBridge testBridgeCidr)
    unless ok $ do
        trace <- readBack
        fail ("ensureTestBridge: failed to bring up the shared test bridge:\n" <> unlines (map show trace))

{- | A tap name no other live guest on the host has: this run's address block
('vmAddrBlock', two digits), then the low five digits of the process id and a
counter in this process (three digits), within Linux's 15-character limit.

It was five or six digits of 'getCPUTime', whose clock ticks in nanoseconds
(so half of them were always zero): unique enough for one run, not across two
runs at once, where a clash fails the second @ip tuntap add@. Another live run
has another block; a stale tap of a dead run of this block would also need its
pid and counter.
-}
freshTapName :: IO LinuxBridge.DevName
freshTapName = do
    n <- atomicModifyIORef' tapCounter (\c -> (c + 1, c))
    pid <- getProcessID
    let pad k x = let d = show x in replicate (k - length d) '0' <> d
    pure (Text.pack ("vmtap" <> pad 2 vmAddrBlock <> pad 5 (fromIntegral pid `mod` (100000 :: Integer)) <> pad 3 (n `mod` 1000)))

tapCounter :: IORef Int
tapCounter = unsafePerformIO (newIORef 0)
{-# NOINLINE tapCounter #-}

{- | A locally-administered MAC in qemu's own default OUI (@52:54:00@), whose
last three bytes are the last three of the guest's address on the bridge
(@10.99.0.x@ gives @63:00:xx@).

Two guests with one MAC on the bridge are what to avoid: the host's ARP or
forwarding entry for the first is overwritten by the second, and the first
goes unreachable /after/ it has already answered SSH, which reads as a VM
that died for no reason. It used to be three bytes of 'getCPUTime', whose
clock ticks in nanoseconds; two runs at once could draw the same. Two live
guests never share an address ('testVmAddrAt' gives each run its own block),
so they never share this MAC either, and a guest booted later at the same
address gets the same MAC, so a neighbour entry left over is still right.
-}
macForAddr :: Text.Text -> Text.Text
macForAddr addr =
    let octets = map (read . Text.unpack) (Text.splitOn "." addr) :: [Int]
        hex2 n = let h = showHex n "" in if length h < 2 then '0' : h else h
     in Text.pack (List.intercalate ":" (["52", "54", "00"] <> map hex2 (drop 1 octets)))

-- | What 'withVm' hands its action: the guest's login plus the private key
-- to authenticate with (see 'sshToVm' — always pass this explicitly rather
-- than relying on an ssh-agent\/default identity file, see 'VmAccess's
-- construction site in 'withVm' for why that doesn't work here).
--
-- 'vmTap' is the guest's tap on the shared bridge, for a spec that
-- partitions it ('detachFromBridge'). 'vmMonitorSocket' is qemu's monitor,
-- for a spec that resets or pauses the guest ('Qemu.reset').
--
-- 'vmSshOptions' go to every @ssh@ and @scp@ (a guest that is not on port 22).
data VmAccess = VmAccess {vmRemote :: Ssh.Remote, vmIdentityFile :: FilePath, vmTap :: LinuxBridge.DevName, vmMonitorSocket :: FilePath, vmSshOptions :: [String]}

{- | Boots a VM from an already-prepared 'Salmon.Builtin.Nodes.Debian.Debootstrap.RootTree'
directory (built and populated by the caller — this harness does not run
debootstrap itself, see @specs/qemu-test-vms.md@) — waits for SSH to answer,
runs the action, and guarantees teardown afterwards via the production
'Qemu.setup' down action, however the action exits (including on
exception), same bracket-based shape as 'withContainer'.

Login access is entirely this harness's own doing, not the caller's: a
fresh SSH CA and a client key signed by it (via
"Salmon.Builtin.Nodes.Keys"'s production 'Keys.sshKey'\/'Keys.signKey', the
same primitives a real CA-backed recipe would use) are generated per boot
into the VM's own tmpdir. The CA's public half reaches the guest on its
kernel command line, as the systemd credential 'vmSshCaCredential'
(@systemd.set_credential_binary=@), which the guest's PID 1 places under
@\/run\/credentials\/\@system\/@ (a tmpfs of that guest); a constant sshd
drop-in in @rootfs@ points @TrustedUserCAKeys@ there ('ensureVmSshDropIn').
Nothing per boot is written into the tree, so two guests booted from one
tree at once, by one run or by two, each trust their own CA (until feature
@2ce1db2d@ each boot wrote its CA to the tree's @\/etc\/ssh\/ca.pub@, and
sshd reads that file at every login, so the later boot locked the harness
out of the earlier guest). This sidesteps two problems hand-validation on
2026-08-20 ran into with relying on a developer's own key instead (see
@specs/qemu-test-vms-progress.md@): running the whole privileged tier under
@sudo@ doesn't forward the invoking user's ssh-agent, so pubkey auth via a
personal key silently never succeeds and 'waitForSsh' just times out; and a
per-run generated identity means nothing here depends on a human having
pre-populated @root\/.ssh\/authorized_keys@ by hand at all.

@rootfs@ only needs 'Salmon.Builtin.Nodes.Debian.Debootstrap.vmEssentials'
and 'Salmon.Builtin.Nodes.Debian.Debootstrap.ensureVm9pBoot' already
applied; no key material needs pre-provisioning by the caller any more.

At 'testVmAddr' (this run's, see 'testVmAddrAt') — for more than one VM at
a time on the shared test bridge (e.g. a primary/standby pair), see 'withVmAt'.
-}
withVm :: FilePath -> (VmAccess -> IO a) -> IO a
withVm = withVmAt testVmAddr

{- | Like 'withVm', but at a caller-chosen guest address on the shared test
bridge instead of the hardcoded 'testVmAddr' — lets a test bring up more
than one VM at once (e.g. nesting two calls, one per address, for a
primary/standby pair) without them fighting over the same IP. Caller picks
addresses inside 'testBridgeCidr' that don't collide with each other or
with 'testVmAddr' (still used by single-VM tests like
"Test.QemuSmokeSpec" running concurrently in the same tasty run).

Teardown ('runDown vmOp') is guaranteed from the moment 'upTree' has
actually brought the qemu process up, whatever happens afterwards —
including 'waitForSsh' timing out. That's the point of the inner
'bracket' below: 'bringUp' used to run 'upTree' /then/ 'waitForSsh' as
one action, so a 'waitForSsh' timeout threw out of 'bringUp' itself
before it ever returned @(access, vmOp)@ — and the outer 'bracket''s
cleanup only ever runs on a value 'bringUp' actually returned, so the
qemu process it had just started was orphaned on the shared bridge
(squatting its fixed test address for whichever spec runs next). Here,
once 'upTree' succeeds, an inner @bracket _ (const (void (runDown
vmOp)))@ owns teardown outright, and 'waitForSsh' runs strictly inside
that scope.

The tree is this run's ('withVmTrees') from before the harness writes its
sshd drop-in into it until the guest is down: another run that boots it
waits.
-}
withVmAt :: Text.Text -> FilePath -> (VmAccess -> IO a) -> IO a
withVmAt = withVmAtSized defaultVmMemoryMb

-- | Every guest's memory unless a spec asks for more ('withVmAtSized').
defaultVmMemoryMb :: Int
defaultVmMemoryMb = 512

{- | 'withVmAt' with this much memory (MiB) instead of 'defaultVmMemoryMb':
for a guest that runs more than one service and a salmon binary at once
("Test.PatroniControlPlaneVmsSpec").
-}
withVmAtSized :: Int -> Text.Text -> FilePath -> (VmAccess -> IO a) -> IO a
withVmAtSized memoryMb addr rootfs act = withVmTreesAt [addr] [rootfs] $ do
    -- Under 'shortTempBase', not @$TMPDIR@: qemu's monitor socket lives in
    -- this directory, and under a long @$TMPDIR@ its path overflows
    -- @sun_path@, qemu exits at once ("UNIX socket path ... is too long") and
    -- all the test saw was 'waitForSsh' timing out (feature 068fdee7).
    base <- shortTempBase
    withTempDirectory base "salmon-ops-recipes-test-vm" $ \tmpdir -> do
        login <- ensureVmSshAccess tmpdir rootfs
        bootVmAt memoryMb tmpdir login addr rootfs act

-- | A guest of 'withVmOnDisk'.
data DiskVm = DiskVm
    { diskVmMemoryMb :: Int
    , diskVmCpus :: Int
    , diskVmDiskGb :: Int
    -- ^ a sparse file in the test's temporary directory, gone with it
    }
    deriving (Eq, Show)

{- | A guest whose root is a disk of its own and which can reach the
internet: for what installs packages or runs containers. It boots @rootfs@
as the others do, copies it to the disk, and moves there with @systemctl
soft-reboot@, so nothing the action does is written to the tree (and @apt@
is not slowed by 9p).

Its network is qemu's own user-mode one: no tap, no bridge and no address of
the tier's, only a free port of this machine's loopback for ssh. 'vmTap' is
therefore no device. qemu is a child of this process, killed with it.
-}
withVmOnDisk :: DiskVm -> FilePath -> (VmAccess -> IO a) -> IO a
withVmOnDisk vm rootfs act = withVmTreesAt [] [rootfs] $ do
    base <- shortTempBase
    withTempDirectory base "salmon-ops-recipes-test-vm" $ \sockets -> withTempDir $ \tmpdir -> do
        VmLogin identityFile caArg <- ensureVmSshAccess tmpdir rootfs
        port <- freeTcpPort
        (kernel, initrd) <- Qemu.resolveKernelInitrd rootfs
        kvm <- kvmUsable
        let disk = tmpdir </> "disk.img"
            console = tmpdir </> "console.log"
            monitorSocket = sockets </> "monitor.sock"
            args =
                [ "-name"
                , "salmon-test-disk-vm"
                , "-nodefaults"
                , "-display"
                , "none"
                , "-m"
                , show vm.diskVmMemoryMb
                , "-smp"
                , show vm.diskVmCpus
                , "-fsdev"
                , "local,id=root,path=" <> rootfs <> ",security_model=passthrough"
                , "-device"
                , "virtio-9p-pci,fsdev=root,mount_tag=vroot"
                , "-drive"
                , "file=" <> disk <> ",format=raw,if=virtio,cache=unsafe"
                , "-kernel"
                , kernel
                , "-initrd"
                , initrd
                , "-append"
                , Text.unpack (Qemu.kernelCmdlineWith ["ip=10.0.2.15::10.0.2.2:255.255.255.0::eth0:off", caArg])
                , "-netdev"
                , "user,id=net0,hostfwd=tcp:127.0.0.1:" <> Text.unpack port <> "-:22"
                , "-device"
                , "virtio-net-pci,netdev=net0"
                , "-monitor"
                , "unix:" <> monitorSocket <> ",server=on,wait=off"
                , "-serial"
                , "file:" <> console
                ]
                    <> (if kvm then ["-enable-kvm", "-cpu", "host"] else [])
            access = VmAccess (Ssh.Remote "root" "127.0.0.1") identityFile "none" monitorSocket ["-o", "Port=" <> Text.unpack port]
        withFile disk WriteMode $ \h -> hSetFileSize h (fromIntegral vm.diskVmDiskGb * 1024 * 1024 * 1024)
        bracket
            (Binary.detachedStdin (proc "qemu-system-x86_64" args) createProcess)
            (\(_, _, _, ph) -> terminateProcess ph >> waitForProcess ph)
            $ \_ ->
                (waitForSsh access >> ontoDisk access >> act access)
                    `onException` (readFile console >>= \c -> hPutStrLn stderr ("withVmOnDisk: the end of the guest's console:\n" <> unlines (reverse (take 40 (reverse (lines c))))))
  where
    ontoDisk access = do
        (code, _, err) <-
            sshToVm access . pure $
                "set -e; mkfs.ext4 -q /dev/vda; mkdir -p /run/nextroot; mount /dev/vda /run/nextroot; tar -C / --one-file-system -cf - . | tar -C /run/nextroot -xpf -;"
                    <> " rm -f /run/nextroot/etc/resolv.conf; echo nameserver 10.0.2.3 > /run/nextroot/etc/resolv.conf; sync"
        unless (code == ExitSuccess) $ fail ("withVmOnDisk: copying the tree to the disk: " <> err)
        -- it takes the connection down with it
        _ <- sshToVm access ["systemctl", "soft-reboot"]
        onExt4 access (60 :: Int)
    onExt4 _ 0 = fail "withVmOnDisk: the guest did not come back on its disk"
    onExt4 access n = do
        (code, out, _) <- sshToVm access ["-o", "ConnectTimeout=2", "stat", "-f", "-c", "%T", "/"]
        unless (code == ExitSuccess && "ext" `isInfixOf` out) $ threadDelay 1000000 >> onExt4 access (n - 1)

{- | Several guests booted from /one/ rootfs at once, one per address, all
up before the action runs and all taken down after it, however it exits.

One CA and one client key are made for all of them (each boot carries it on
its own kernel command line, see 'withVm'), and each guest gets its own
directory (monitor socket, unit name) as 'withVmAt' gives it. Two nested
'withVmAt's on one tree now work as well; this one is kept for its callers.

The guests share a writable 9p root: what one writes to it the other sees,
and it outlives both. A spec using this keeps its state in each guest's
kernel or under @\/run@ (a tmpfs per guest) and writes nothing to the tree.
-}
withVmsSharingRootAt :: [Text.Text] -> FilePath -> ([VmAccess] -> IO a) -> IO a
withVmsSharingRootAt addrs rootfs act = withVmTreesAt addrs [rootfs] $ do
    base <- shortTempBase
    withTempDirectory base "salmon-ops-recipes-test-vm-keys" $ \keydir -> do
        login <- ensureVmSshAccess keydir rootfs
        let boot [] acc = act (reverse acc)
            boot (addr : rest) acc =
                withTempDirectory base "salmon-ops-recipes-test-vm" $ \tmpdir ->
                    bootVmAt defaultVmMemoryMb tmpdir login addr rootfs (\access -> boot rest (access : acc))
        boot addrs []

{- | Holds these trees for the length of the action, so that no other run
(another test process, or another group of this one) boots or rebuilds them
meanwhile, and waits, saying so, for one another run holds
("Salmon.Builtin.Nodes.Debian.TreeLock"). 'withVmAt' and
'withVmsSharingRootAt' take their own tree; a spec that boots guests from
several trees, nested, takes them all here first, in one call, unless it
boots them in path order (a nested boot may only /wait/ for a tree that
sorts after every tree it holds; see there).

__Order of the locks a run takes__, so that two runs cannot deadlock: the
heavy-ops lease ("Test.HeavyLease", around the whole qemu tier), then this
run's address block ('testVmAddrAt', forced here first: it never waits, it
takes the first free block or fails), then the trees in path order, then,
for a moment and only to create it, the bridge lock ('ensureTestBridge').
Nothing waits for an earlier lock in this list while holding a later one.
-}
withVmTrees :: [FilePath] -> IO a -> IO a
withVmTrees = withVmTreesAt []

withVmTreesAt :: [Text.Text] -> [FilePath] -> IO a -> IO a
withVmTreesAt addrs trees act = do
    -- the address block first: it is leased on first use, and never waits
    _ <- evaluate vmAddrBlock
    mapM_ (evaluate . Text.length) addrs
    TreeLock.withTreeLocks (hPutStrLn stderr) trees act

{- | Boots one guest whose directory and login are already made, then runs the
action; see 'withVmAt'.

Teardown ('runDown vmOp') is guaranteed from the moment 'upTree' has
actually brought the qemu process up, whatever happens afterwards --
including 'waitForSsh' timing out: once 'upTree' succeeds, an inner
@bracket _ (const (void (runDown vmOp)))@ owns teardown outright, and
'waitForSsh' runs strictly inside that scope.
-}
bootVmAt :: Int -> FilePath -> VmLogin -> Text.Text -> FilePath -> (VmAccess -> IO a) -> IO a
bootVmAt memoryMb tmpdir (VmLogin identityFile caArg) addr rootfs act = do
    (vmOp, tapName) <- bringUpVm
    -- Once 'upTree' above has returned successfully, the qemu process
    -- exists — from here on, 'runDown vmOp' must run no matter what,
    -- including a 'waitForSsh' timeout. This inner 'bracket' owns that
    -- teardown outright; the caller's temporary directory can no longer be
    -- the only thing standing between a thrown exception and an orphaned
    -- qemu process.
    bracket
        (pure (VmAccess (Ssh.Remote "root" addr) identityFile tapName monitorSocket []))
        (const (void (runDown vmOp)))
        (\access -> (waitForSsh access `onException` reportVmUnit) >> act access)
  where
    monitorSocket :: FilePath
    monitorSocket = tmpdir </> "monitor.sock"
    vmName :: Text.Text
    vmName = Text.pack ("salmon-test-vm-" <> takeWhile (/= '/') (reverse tmpdir))
    -- qemu's stderr and the guest's serial console go to the unit's journal:
    -- without them a guest that never answers SSH looks the same as a qemu
    -- that never started.
    reportVmUnit :: IO ()
    reportVmUnit = do
        let unit = "salmon-vm-" <> Text.unpack vmName <> ".service"
        r <- try (readProcessWithExitCode "journalctl" ["--user", "--unit", unit, "--no-pager", "--output", "cat", "--lines", "40"] "") :: IO (Either IOException (ExitCode, String, String))
        hPutStrLn stderr $ case r of
            Right (_, out, _) -> "withVm: the last lines of " <> unit <> "'s journal (qemu's stderr, the guest console):\n" <> out
            Left e -> "withVm: could not read " <> unit <> "'s journal: " <> show e
    bringUpVm :: IO (Op, LinuxBridge.DevName)
    bringUpVm = do
        ensureTestBridge
        tapName <- freshTapName
        let mac = macForAddr addr
        user <- testHarnessUser
        unitDir <- getXdgDirectory XdgConfig "systemd/user"
        (kernel, initrd) <- Qemu.resolveKernelInitrd rootfs
        kvm <- kvmUsable
        (reporter, _) <- capture
        (reporterTap, _) <- capture
        let cfg =
                Qemu.VmConfig
                    { Qemu.vm_name = vmName
                    , Qemu.vm_memory_mb = memoryMb
                    , Qemu.vm_smp = 1
                    , Qemu.vm_rootfs = rootfs
                    , Qemu.vm_kernel = kernel
                    , Qemu.vm_initrd = initrd
                    , Qemu.vm_extra_kernel_args =
                        [ "ip=" <> addr <> "::" <> testBridgeCidr.cidrAddr <> ":255.255.255.0::eth0:off"
                        , caArg
                        ]
                    , Qemu.vm_tap = LinuxBridge.Tap tapName testBridge (Just user)
                    , Qemu.vm_mac = mac
                    , Qemu.vm_monitor_socket = monitorSocket
                    , Qemu.vm_enable_kvm = kvm
                    , Qemu.vm_user = user
                    , Qemu.vm_group = user
                    , Qemu.vm_working_dir = tmpdir
                    , Qemu.vm_systemd_scope = Systemd.User
                    , Qemu.vm_unit_dir = unitDir
                    }
            vmOp = Qemu.setup reporter reporterTap systemctlTrack qemuBinTrack ipTrack cfg
        (traceReporter, readBack) <- capture
        ok <- upTree traceReporter nat vmOp
        unless ok $ do
            trace <- readBack
            fail ("withVmAt: starting the sandbox VM failed:\n" <> unlines (map show trace))
        -- Note: no cleanup on this path's own failure — 'upTree' returning
        -- 'False' (or throwing) here means the VM never came up in the
        -- first place (or 'upTree' itself already unwound whatever partial
        -- state it made), so there is nothing yet for an inner 'bracket' to
        -- guarantee teardown of. It's only once we have a 'vmOp' that
        -- successfully started that this function returns, at which point
        -- the caller's 'bracket' above takes over.
        pure (vmOp, tapName)

-- | A boot's login: the signed client's private key (for 'sshToVm') and the
-- kernel argument that hands the guest the CA it was signed by.
data VmLogin = VmLogin FilePath Text.Text

{- | Generates a fresh SSH CA and a client key signed by it (both kept in
@keydir@, torn down with everything else there), makes sure @rootfs@'s sshd
trusts the CA a guest is booted with ('ensureVmSshDropIn'), and returns the
login: see 'withVm's haddock for why it is done this way.
-}
ensureVmSshAccess :: FilePath -> FilePath -> IO VmLogin
ensureVmSshAccess keydir rootfs = do
    (reporter, _) <- capture
    let keygenTrack = ignoreTrack :: Track' (Binary.Binary "ssh-keygen")
        ca = Keys.SSHKeyPair Keys.ED25519 keydir "test-ca"
        client = Keys.SSHKeyPair Keys.ED25519 keydir "test-client"
    okCa <- runUp (Keys.sshKey reporter keygenTrack ca)
    unless okCa (fail "ensureVmSshAccess: failed to generate the test CA key")
    okSign <- runUp (Keys.signKey reporter keygenTrack (Keys.SSHCertificateAuthority ca) (Keys.KeyIdentifier "salmon-test-vm") [Keys.Principal "root"] client)
    unless okSign (fail "ensureVmSshAccess: failed to sign the test client key")
    caPub <- ByteString.readFile (Keys.publicKeyPath ca)
    ensureVmSshDropIn rootfs
    pure (VmLogin (Keys.privateKeyPath client) (vmSshCaKernelArg caPub))

{- | The systemd credential a guest's CA public key travels as. PID 1 reads
@systemd.set_credential_binary=@ off the kernel command line and writes the
credential to @\/run\/credentials\/\@system\/NAME@ (systemd 254 or later;
Debian 13's is 257), root-only and on that guest's own tmpfs, before any
unit starts. A public key, so the command line (world-readable in the guest,
and in the host's process list) is no leak.
-}
vmSshCaCredential :: Text.Text
vmSshCaCredential = "salmon-test-ssh-ca"

-- | The kernel argument carrying this public key ('vmSshCaCredential').
-- Base64, so the key's space and newline survive the command line.
vmSshCaKernelArg :: ByteString.ByteString -> Text.Text
vmSshCaKernelArg caPub =
    "systemd.set_credential_binary=" <> vmSshCaCredential <> ":" <> Text.pack (ByteString.unpack (Base64.encode caPub))

{- | The tree's sshd drop-in, the same bytes for every boot: trust the CA of
'vmSshCaCredential', no passwords.

Written only when the file differs, then by a rename ('replaceFile'), so a
tree that has it is not written at all and two runs at once never see half a
file. A tree last booted by an older harness has a drop-in naming
@\/etc\/ssh\/ca.pub@: this replaces it, and the @ca.pub@ that harness left is
then read by nothing. The smoke tree's builder hands @etc\/ssh@ to the
unprivileged user who runs the tests, which is what lets this (and the
older per-boot write) happen without root.
-}
ensureVmSshDropIn :: FilePath -> IO ()
ensureVmSshDropIn rootfs = do
    let path = rootfs </> "etc/ssh/sshd_config.d/99-salmon-test.conf"
    current <- try (ByteString.readFile path) :: IO (Either IOException ByteString.ByteString)
    unless (current == Right vmSshDropIn) $
        replaceFile path (LByteString.fromStrict vmSshDropIn)

vmSshDropIn :: ByteString.ByteString
vmSshDropIn =
    ByteString.pack $
        unlines
            [ "# Test.Harness (salmon-ops-recipes): the CA each test boot passes as a systemd credential"
            , "TrustedUserCAKeys /run/credentials/@system/" <> Text.unpack vmSshCaCredential
            , "PasswordAuthentication no"
            , "KbdInteractiveAuthentication no"
            ]

-- | Every ssh call this harness makes against a booted VM goes through
-- this: explicit identity file (never an agent\/default identity, see
-- 'withVm's haddock), 'IdentitiesOnly' so ssh doesn't also try any other
-- key it happens to find first.
--
-- @ssh@ joins every element of 'args' with a single space and ships the
-- result as one string for the remote shell to tokenize — same as typing
-- the words after the hostname by hand at a terminal. That means an 'args'
-- element containing its own whitespace (a whole SQL statement, a
-- @cmd 2>&1@ redirection) does NOT arrive remotely as one token: the
-- remote shell re-splits it on spaces just like everything else, so e.g.
-- @["psql", "-tAc", "SELECT state FROM t;"]@ arrives as
-- @psql -tAc SELECT state FROM t;@ — @-tAc@ only captures @SELECT@, and
-- @state@\/@FROM@\/@t;@ become stray extra arguments. Callers that need an
-- element to survive as a single remote token (a full SQL statement, a
-- whole @bash -c@ script) must pre-quote it themselves with
-- 'quoteForRemoteShell' before it goes in 'args' — see that function's
-- haddock for why this isn't done unconditionally for every element here.
sshToVm :: VmAccess -> [String] -> IO (ExitCode, String, String)
sshToVm access args = readProcessWithExitCode "ssh" (sshArgv access args) ""

{- | The arguments 'sshToVm' hands @ssh@, for a caller that has to start the
process itself (e.g. to connect two guests' stdin and stdout through the host).
-}
sshArgv :: VmAccess -> [String] -> [String]
sshArgv access args =
        ( [ "-o"
          , "BatchMode=yes"
          , "-o"
          , "StrictHostKeyChecking=no"
          , "-o"
          , "UserKnownHostsFile=/dev/null"
          , "-o"
          , "IdentitiesOnly=yes"
          , "-i"
          , access.vmIdentityFile
          ]
            <> access.vmSshOptions
            <> [Text.unpack (Ssh.loginAtHost access.vmRemote)]
            <> args
        )

{- | Single-quotes a string so it survives 'sshToVm''s ssh-level space-join
as one remote token, e.g. a whole SQL statement or @bash -c@ script that
must not be re-split by the remote shell. Not applied to every 'sshToVm'
argument automatically: some existing callers (e.g. "Test.QemuSmokeSpec"'s
@sshToVm access ["echo smoke-ok"]@) rely on the remote shell's own
re-splitting to turn one Haskell-level string into several remote words,
same as typing @echo smoke-ok@ by hand — quoting unconditionally would
instead hand the remote shell one literal token @"echo smoke-ok"@ (a
program name with a space in it) and break that. Use this only for an
argument you specifically want to arrive remotely as a single word.
-}
quoteForRemoteShell :: String -> String
quoteForRemoteShell s = "'" <> concatMap (\c -> if c == '\'' then "'\\''" else [c]) s <> "'"

{- | The binary to copy into a guest: the one built in a container of the
guests' Debian release ("SreBox.GuestFixtures", @salmon-guest-fixtures@)
when there is one, else the musl static one (@salmon-guest-fixtures config
build --static@), else the host's build from the given action, said
loudly. A host build links against the host's glibc, and one newer than
the guest's (Ubuntu 26.04's 2.43 against Debian 13's 2.41) does not load
there (bug @4c42a9dc@). Every guest the specs boot is Debian. The
container build is as fresh as its last @run up@: the line printed names
it, and nothing checks it against the source.
-}
guestBinary :: String -> IO FilePath -> IO FilePath
guestBinary name hostBuild = do
    found <- GuestFixtures.lookupGuestBinary name
    case found of
        Just path -> do
            hPutStrLn stderr ("NOTE: guest binary " <> name <> ": the container build at " <> path <> " (rebuild: salmon-guest-fixtures run up)")
            pure path
        Nothing -> do
            hPutStrLn
                stderr
                ( "NOTE: guest binary "
                    <> name
                    <> ": no container build (salmon-guest-fixtures config build | salmon-guest-fixtures run up), using the host build;"
                    <> " it will not load on the guest if the host's glibc is newer than the guest's"
                )
            hostBuild

-- | Copies a local file onto the VM at the given remote path, using the
-- same identity\/options as 'sshToVm' (never an agent\/default identity).
-- Used to get a compiled fixture\/recipe binary onto the guest without
-- needing it preinstalled in the rootfs.
scpToVm :: VmAccess -> FilePath -> String -> IO ()
scpToVm access localPath remotePath = do
    (code, out, err) <-
        readProcessWithExitCode
            "scp"
            ( [ "-o"
              , "BatchMode=yes"
              , "-o"
              , "StrictHostKeyChecking=no"
              , "-o"
              , "UserKnownHostsFile=/dev/null"
              , "-o"
              , "IdentitiesOnly=yes"
              , "-i"
              , access.vmIdentityFile
              ]
                <> access.vmSshOptions
                <> [localPath, Text.unpack (Ssh.loginAtHost access.vmRemote) <> ":" <> remotePath]
            )
            ""
    case code of
        ExitSuccess -> pure ()
        ExitFailure n ->
            error $
                "scpToVm " <> localPath <> " -> " <> remotePath <> " failed with exit " <> show n <> "\nstdout: " <> out <> "\nstderr: " <> err

-- | Polls SSH every two seconds (a VM takes real seconds to boot, unlike a
-- podman container being "up") for up to two minutes, then fails loudly
-- rather than hanging the test suite indefinitely — same "skip\/fail loudly,
-- don't hang" spirit as 'requireExecutable'.
waitForSsh :: VmAccess -> IO ()
waitForSsh access = go (60 :: Int)
  where
    go 0 = fail ("withVm: " <> show (Ssh.loginAtHost access.vmRemote) <> " never answered SSH within the timeout")
    go n = do
        (code, _, _) <- sshToVm access ["-o", "ConnectTimeout=2", "true"]
        case code of
            ExitSuccess -> pure ()
            _ -> threadDelay 2000000 >> go (n - 1)
