{- | "Salmon.Builtin.Nodes.InitImage" and the console-boot half of
"Salmon.Builtin.Nodes.Qemu" (@specs/salmon-as-init.md@, Milestone 1;
Testing 1-2).

Layer 0: guest paths, refs, help\/notes, the graph shape of 'assemble', the
kernel command line (unchanged for 'Qemu.setup'), 'Qemu.consoleBootArgs',
and the monitor's power-off answer, with QuickCheck properties for the pure
parts.

Layer 1 (a temp directory, unprivileged): the placement's @up@\/@check@\/
@down@ against a tree laid out like a merged-usr Debian one, an escape
through an absolute symlink refused, and the real musl @salmon-init@ placed
and executed from the tree (it must refuse to run: not PID 1). That last case
needs the binary built (@SALMON_INIT_BINARY@, else
@..\/rs\/target\/x86_64-unknown-linux-musl\/release\/salmon-init@) and is
skipped loudly without it.

The boot itself is "Test.InitBootVmSpec".
-}
module Test.InitImageSpec (tests) where

import Control.Exception (SomeException, try)
import Control.Monad (forM_)
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Char8 as C8
import Data.Bits ((.&.), (.|.))
import Data.List (isInfixOf, isPrefixOf, sort)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import System.Directory (createDirectoryIfMissing, createFileLink, doesFileExist, listDirectory)
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
import qualified System.Posix.Files as Posix
import System.Posix.Types (FileMode)
import System.Process (readProcessWithExitCode)
import Test.QuickCheck hiding (Failure, Success, expectFailure, (.&.))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertEqual, assertFailure, testCase, (@?=))
import Test.Tasty.QuickCheck (testProperty)

import Salmon.Actions.UpDown (CheckResult (..))
import Salmon.Builtin.Extension (Extension (..), Op, evalDeps, noop, realNoop)
import qualified Salmon.Builtin.Nodes.InitImage as II
import qualified Salmon.Builtin.Nodes.LinuxBridge as LinuxBridge
import qualified Salmon.Builtin.Nodes.Qemu as Qemu
import qualified Salmon.Builtin.Nodes.Systemd as Systemd
import Salmon.Op.Actions (Act (..))
import qualified Salmon.Op.Dag as Dag
import Salmon.Op.Ref (mkRef)
import Salmon.Reporter (silent)
import Test.Harness (capture, runDown, runUp, withTempDir)

tests :: TestTree
tests =
    testGroup
        "InitImage (salmon-init image assembly) and Qemu console boot"
        [ testGroup
            "Layer 0"
            [ testCase "guest paths: accepted, normalised, refused" guestPaths
            , testProperty "guestPath: normal, absolute, idempotent, and lands under the root" propGuestPath
            , testProperty "guestPath: any .. component is refused" propDotDot
            , testProperty "the ref is the normalised host path, whatever the spelling" propRefSpelling
            , testCase "the salmon-init placement: ref, help, notes" initPlacementNode
            , testCase "assemble: one file node per placement, each on the tree, under init-image" assembleShape
            , testCase "a changed source, target or mode is a changed representative" changedRepresentative
            , testCase "the kernel args boot /sbin/salmon-init" kernelArgs
            , testProperty "kernelCmdline renders what it rendered before kernelCmdlineWith" propKernelCmdline
            , testCase "consoleBootArgs: the whole command line, with and without KVM" consoleArgs
            , testCase "the monitor's power-off answer" poweredOffAnswer
            , testProperty "half a status line is no answer" propPartialStatus
            ]
        , testGroup
            "Layer 1 (temp directory)"
            [ testCase "places, skips once placed, replaces a changed binary, fixes a mode" placesAndReplaces
            , testCase "a literal conf next to the binary" literalConf
            , testCase "an absolute symlink out of the tree is refused, nothing written outside" refusesEscape
            , testCase "a missing directory is refused, not created" missingParent
            , testCase "down removes what it placed and leaves an edited file" downOnlyWhatItPlaced
            , testProperty "any bytes and mode: placed, then checked Success, then removed" propRoundTrip
            , testCase "the real musl salmon-init, placed and run from the tree, refuses to be anything but PID 1" realBinary
            ]
        ]

-------------------------------------------------------------------------------
-- Layer 0

guestPaths :: Assertion
guestPaths = do
    II.guestPath "/sbin/salmon-init" @?= Right "/sbin/salmon-init"
    II.guestPath "//sbin/./salmon-init/" @?= Right "/sbin/salmon-init"
    II.guestPath "/etc/salmon-init.conf" @?= Right "/etc/salmon-init.conf"
    assertLeft (II.guestPath "sbin/salmon-init")
    assertLeft (II.guestPath "")
    assertLeft (II.guestPath "/")
    assertLeft (II.guestPath "/./")
    assertLeft (II.guestPath "/sbin/../../etc/passwd")
    assertLeft (II.guestPath "/sbin/salmon\NULinit")
    II.hostTarget "/var/lib/t/root" "/sbin/salmon-init" @?= Right "/var/lib/t/root/sbin/salmon-init"
  where
    assertLeft e = assertBool ("expected a refusal, got " <> show e) (either (const True) (const False) e)

-- | A guest path built from a few awkward pieces.
newtype RawPath = RawPath String deriving (Show)

instance Arbitrary RawPath where
    arbitrary = do
        absolute <- frequency [(5, pure True), (1, pure False)]
        comps <- listOf (elements ["", ".", "..", "sbin", "etc", "salmon-init", "a b", "usr", "x.conf"])
        pure (RawPath ((if absolute then "/" else "") <> joinWith comps))
      where
        joinWith [] = ""
        joinWith cs = foldr1 (\a b -> a <> "/" <> b) cs

propGuestPath :: RawPath -> Property
propGuestPath (RawPath raw) =
    case II.guestPath raw of
        Left _ -> property True
        Right g ->
            conjoin
                [ counterexample "absolute" ("/" `isPrefixOf` g)
                , counterexample "no empty component" (not ("//" `isInfixOf` g) && last g /= '/')
                , counterexample "no . or .." (all (`notElem` [".", ".."]) (splitSlash (drop 1 g)))
                , counterexample "idempotent" (II.guestPath g === Right g)
                , counterexample "under the root" (fmap ("/r/oot/" `isPrefixOf`) (II.hostTarget "/r/oot" raw) === Right True)
                ]

propDotDot :: RawPath -> Property
propDotDot (RawPath raw) =
    ".." `elem` splitSlash raw ==> either (const True) (const False) (II.guestPath raw)

-- | Spelling noise: extra slashes and @.@ components between the pieces of a path.
propRefSpelling :: Property
propRefSpelling =
    forAll (listOf1 (elements ["sbin", "etc", "salmon-init", "usr", "local"])) $ \comps ->
        forAll (vectorOf (length comps) (elements ["/", "//", "/./", "/././/"])) $ \seps ->
            let clean = concatMap ('/' :) comps
                noisy = concat (zipWith (<>) seps comps)
                p t = II.Placement (II.FromHostFile "/b") t 0o755
             in II.placementRef "/root" (p noisy) === II.placementRef "/root" (p clean)
                    .&&. II.placementRef "/root" (p clean) === mkRef "init-image-file" ("/root" <> clean)

initPlacementNode :: Assertion
initPlacementNode = do
    let ext = theNode "init-image-file" (II.place silent realNoop "/var/lib/t/root" (II.initPlacement "/build/salmon-init"))
    assertEqual "ref" (mkRef "init-image-file" ("/var/lib/t/root/sbin/salmon-init" :: FilePath)) ext.ref
    assertEqual "help" "places /sbin/salmon-init into /var/lib/t/root" ext.help
    assertEqual
        "notes"
        [ "target /sbin/salmon-init"
        , "mode 0755"
        , "copied from the host file /build/salmon-init"
        , "replaced atomically (written beside the target, renamed over it)"
        , "down removes it only while its bytes are still the source's"
        ]
        ext.notes

assembleShape :: Assertion
assembleShape = do
    let conf = II.Placement (II.Literal "a = 1\n") "/etc/salmon-init.conf" 0o644
        img = (II.initImage "/t/root" "/build/salmon-init"){II.imageExtras = [conf]}
        tree = noop "the-tree"
        dag = Dag.foldDag Dag.sameRepresentative (evalDeps (II.assemble silent tree img))
        top = mkRef "init-image" ("/t/root" :: FilePath)
        bin = mkRef "init-image-file" ("/t/root/sbin/salmon-init" :: FilePath)
        cnf = mkRef "init-image-file" ("/t/root/etc/salmon-init.conf" :: FilePath)
        treeRef = mkRef "noop" ("the-tree" :: Text)
    sort (Map.keys (Dag.dagNodes dag)) @?= sort [top, bin, cnf, treeRef]
    sort (Dag.dependenciesOf dag top) @?= sort [bin, cnf]
    Dag.dependenciesOf dag bin @?= [treeRef]
    Dag.dependenciesOf dag cnf @?= [treeRef]
    let ext = theNode "init-image" (II.assemble silent tree img)
    ext.help @?= "assembles salmon-init into /t/root"
    ext.notes @?= ["boot it with init=/sbin/salmon-init", "places /sbin/salmon-init, /etc/salmon-init.conf"]

changedRepresentative :: Assertion
changedRepresentative = do
    let base = II.Placement (II.Literal "a = 1\n") "/etc/salmon-init.conf" 0o644
        notesOf p = (theNode "init-image-file" (II.place silent realNoop "/r" p)).notes
    forM_
        [ base{II.placementSource = II.Literal "a = 2\n"}
        , base{II.placementSource = II.FromHostFile "/elsewhere"}
        , base{II.placementMode = 0o600}
        , base{II.placementTarget = "/etc/salmon-init.conf2"}
        ]
        $ \changed -> assertBool ("same notes for " <> show changed) (notesOf changed /= notesOf base)

kernelArgs :: Assertion
kernelArgs = do
    II.initKernelArgs @?= ["init=/sbin/salmon-init"]
    Qemu.kernelCmdlineWith II.initKernelArgs
        @?= "root=vroot rootfstype=9p rootflags=trans=virtio rw console=ttyS0 net.ifnames=0 biosdevname=0 init=/sbin/salmon-init"

-- | The literal list 'Qemu.kernelCmdline' rendered before it was written in terms of 'Qemu.kernelCmdlineWith'.
propKernelCmdline :: Property
propKernelCmdline =
    forAll (listOf (elements ["init=/sbin/salmon-init", "ip=10.0.0.2::10.0.0.1:255.255.255.0::eth0:off", "quiet", "salmon_init.backoff=off"])) $ \extra ->
        Qemu.kernelCmdline (vmConfig extra)
            === Text.unwords (["root=vroot", "rootfstype=9p", "rootflags=trans=virtio", "rw", "console=ttyS0", "net.ifnames=0", "biosdevname=0"] <> extra)

vmConfig :: [Text] -> Qemu.VmConfig
vmConfig extra =
    Qemu.VmConfig
        { Qemu.vm_name = "t"
        , Qemu.vm_memory_mb = 512
        , Qemu.vm_smp = 1
        , Qemu.vm_rootfs = "/r"
        , Qemu.vm_kernel = "/r/boot/vmlinuz"
        , Qemu.vm_initrd = "/r/boot/initrd.img"
        , Qemu.vm_extra_kernel_args = extra
        , Qemu.vm_tap = LinuxBridge.Tap "tap0" (LinuxBridge.Bridge "br0") Nothing
        , Qemu.vm_mac = "52:54:00:00:00:01"
        , Qemu.vm_monitor_socket = "/run/m.sock"
        , Qemu.vm_enable_kvm = False
        , Qemu.vm_user = "u"
        , Qemu.vm_group = "u"
        , Qemu.vm_working_dir = "/w"
        , Qemu.vm_systemd_scope = Systemd.User
        , Qemu.vm_unit_dir = "/u"
        }

consoleArgs :: Assertion
consoleArgs = do
    let cb =
            Qemu.ConsoleBoot
                { Qemu.cb_name = "init-boot"
                , Qemu.cb_memory_mb = 512
                , Qemu.cb_rootfs = "/var/lib/salmon-test-vms/init/root"
                , Qemu.cb_kernel = "/k"
                , Qemu.cb_initrd = "/i"
                , Qemu.cb_extra_kernel_args = II.initKernelArgs
                , Qemu.cb_serial_socket = "/s/serial.sock"
                , Qemu.cb_monitor_socket = "/s/monitor.sock"
                , Qemu.cb_enable_kvm = False
                }
        expected =
            [ "-name", "init-boot", "-m", "512", "-smp", "1", "-nodefaults", "-display", "none", "-no-shutdown"
            , "-fsdev", "local,id=root,path=/var/lib/salmon-test-vms/init/root,security_model=passthrough"
            , "-device", "virtio-9p-pci,fsdev=root,mount_tag=vroot"
            , "-kernel", "/k", "-initrd", "/i"
            , "-append", "root=vroot rootfstype=9p rootflags=trans=virtio rw console=ttyS0 net.ifnames=0 biosdevname=0 init=/sbin/salmon-init"
            , "-monitor", "unix:/s/monitor.sock,server=on,wait=off"
            , "-serial", "unix:/s/serial.sock,server=on,wait=on"
            ]
    Qemu.consoleBootArgs cb @?= expected
    Qemu.consoleBootArgs cb{Qemu.cb_enable_kvm = True} @?= expected <> ["-enable-kvm", "-cpu", "host"]

-- | What a qemu monitor writes back for @info status@ (the shape of QEMU 8.2.2's, as in "Test.QemuShutdownSpec").
captured :: String -> C8.ByteString
captured status =
    C8.pack $
        "QEMU 8.2.2 monitor - type 'help' for more information\r\n"
            <> "(qemu) info status\r\n"
            <> "VM status: "
            <> status
            <> "\r\n(qemu) "

poweredOffAnswer :: Assertion
poweredOffAnswer = do
    Qemu.interpretPoweredOff (captured "paused (shutdown)") @?= Just True
    Qemu.interpretPoweredOff (captured "running") @?= Just False
    Qemu.interpretPoweredOff (captured "paused") @?= Just False
    Qemu.interpretPoweredOff (captured "paused (prelaunch)") @?= Just False
    -- unchanged: runState still reads a powered-off guest as Paused
    Qemu.interpretStatus (captured "paused (shutdown)") @?= Just Qemu.Paused

propPartialStatus :: Property
propPartialStatus =
    forAll (elements ["running", "paused", "paused (shutdown)", "shutdown"]) $ \st ->
        let whole = captured st
            cut = ByteString.length (fst (ByteString.breakSubstring (C8.pack "\r\n(qemu) ") whole))
         in forAll (choose (0, cut)) $ \n ->
                let part = ByteString.take n whole
                 in Qemu.interpretPoweredOff part === Nothing .&&. Qemu.interpretStatus part === Nothing

-------------------------------------------------------------------------------
-- Layer 1

-- | A tree shaped like a merged-usr Debian root: @sbin -> usr/sbin@ (relative), @etc@.
withTree :: (FilePath -> IO a) -> IO a
withTree act = withTempDir $ \tmp -> do
    let root = tmp </> "root"
    createDirectoryIfMissing True (root </> "usr/sbin")
    createDirectoryIfMissing True (root </> "etc")
    createFileLink "usr/sbin" (root </> "sbin")
    act root

placesAndReplaces :: Assertion
placesAndReplaces = withTree $ \root -> do
    let bin = root </> "../salmon-init.build"
        p = II.initPlacement bin
    ByteString.writeFile bin "first build"
    (r, reports) <- capture
    let node = II.assemble r realNoop (II.initImage root bin)
    II.checkPlacement root p >>= expectFailure
    runUp node >>= assertBool "first up"
    ByteString.readFile (root </> "usr/sbin/salmon-init") >>= (@?= "first build")
    modeOf (root </> "usr/sbin/salmon-init") >>= (@?= 0o755)
    II.checkPlacement root p >>= (@?= Success)
    runUp node >>= assertBool "second up"
    placed <- length . filter isPlaced <$> reports
    assertEqual "the second up skipped the placed file" 1 placed
    -- a rebuilt binary is replaced, no temporary left beside it
    ByteString.writeFile bin "second build"
    II.checkPlacement root p >>= expectFailure
    runUp node >>= assertBool "third up"
    ByteString.readFile (root </> "sbin/salmon-init") >>= (@?= "second build")
    listDirectory (root </> "usr/sbin") >>= (@?= ["salmon-init"])
    -- a mode changed behind its back is put back
    Posix.setFileMode (root </> "sbin/salmon-init") 0o700
    II.checkPlacement root p >>= expectFailure
    runUp node >>= assertBool "fourth up"
    modeOf (root </> "sbin/salmon-init") >>= (@?= 0o755)
  where
    isPlaced (II.Placed _ _) = True
    isPlaced _ = False

literalConf :: Assertion
literalConf = withTree $ \root -> do
    let bin = root </> "../salmon-init.build"
        conf = II.Placement (II.Literal "[slot.supervisor]\ncommand = /usr/local/bin/role\n") "/etc/salmon-init.conf" 0o644
    ByteString.writeFile bin "init"
    runUp (II.assemble silent realNoop (II.initImage root bin){II.imageExtras = [conf]}) >>= assertBool "up"
    readFile (root </> "etc/salmon-init.conf") >>= (@?= "[slot.supervisor]\ncommand = /usr/local/bin/role\n")
    modeOf (root </> "etc/salmon-init.conf") >>= (@?= 0o644)
    II.checkPlacement root conf >>= (@?= Success)

refusesEscape :: Assertion
refusesEscape = withTempDir $ \tmp -> do
    let root = tmp </> "root"
        outside = tmp </> "host-sbin"
        bin = tmp </> "salmon-init.build"
    createDirectoryIfMissing True root
    createDirectoryIfMissing True outside
    createFileLink outside (root </> "sbin")
    ByteString.writeFile bin "init"
    let p = II.initPlacement bin
    II.checkPlacement root p >>= expectFailure
    r <- try (II.applyPlacement silent root p) :: IO (Either SomeException ())
    case r of
        Left e -> assertBool ("says why: " <> show e) ("resolves outside" `isInfixOf` show e)
        Right () -> assertFailure "placed through a symlink out of the tree"
    listDirectory outside >>= (@?= [])
    runUp (II.assemble silent realNoop (II.initImage root bin)) >>= assertBool "the op fails" . not

missingParent :: Assertion
missingParent = withTempDir $ \tmp -> do
    let root = tmp </> "root"
        bin = tmp </> "b"
    createDirectoryIfMissing True root
    ByteString.writeFile bin "init"
    let p = II.Placement (II.FromHostFile bin) "/usr/local/sbin/role" 0o755
    II.checkPlacement root p >>= expectFailure
    r <- try (II.applyPlacement silent root p) :: IO (Either SomeException ())
    assertBool "throws" (either (const True) (const False) r)
    listDirectory root >>= (@?= [])

downOnlyWhatItPlaced :: Assertion
downOnlyWhatItPlaced = withTree $ \root -> do
    let bin = root </> "../salmon-init.build"
        conf = II.Placement (II.Literal "a = 1\n") "/etc/salmon-init.conf" 0o644
        node = II.assemble silent realNoop (II.initImage root bin){II.imageExtras = [conf]}
    ByteString.writeFile bin "init"
    runUp node >>= assertBool "up"
    -- edit the conf in place: down must leave it
    writeFile (root </> "etc/salmon-init.conf") "a = 2\n"
    (r, reports) <- capture
    runDown (II.assemble r realNoop (II.initImage root bin){II.imageExtras = [conf]}) >>= assertBool "down"
    doesFileExist (root </> "usr/sbin/salmon-init") >>= assertBool "the binary is removed" . not
    readFile (root </> "etc/salmon-init.conf") >>= (@?= "a = 2\n")
    rs <- reports
    assertBool ("reported: " <> show rs) (any isLeft rs && any isRemoved rs)
  where
    isLeft (II.LeftInPlace _ _) = True
    isLeft _ = False
    isRemoved (II.Removed _) = True
    isRemoved _ = False

newtype Bytes = Bytes ByteString.ByteString deriving (Show)

instance Arbitrary Bytes where
    arbitrary = Bytes . ByteString.pack <$> listOf arbitrary

-- | Any permission bits the owner can still read back.
newtype Mode = Mode FileMode deriving (Show)

instance Arbitrary Mode where
    arbitrary = (\b -> Mode (0o600 .|. (fromIntegral (b :: Int) .&. 0o1177))) <$> choose (0, 0o7777)

propRoundTrip :: Property
propRoundTrip = withNumTests 40 $ \(Bytes bytes) (Mode mode) -> ioProperty $ withTree $ \root -> do
    let bin = root </> "../src"
        p = (II.initPlacement bin){II.placementMode = mode}
    ByteString.writeFile bin bytes
    before <- II.checkPlacement root p
    II.applyPlacement silent root p
    II.applyPlacement silent root p
    after <- II.checkPlacement root p
    there <- ByteString.readFile (root </> "sbin/salmon-init")
    m <- modeOf (root </> "sbin/salmon-init")
    II.removePlacement silent root p
    gone <- not <$> doesFileExist (root </> "sbin/salmon-init")
    pure $
        conjoin
            [ counterexample "check before" (isFailure before)
            , after === Success
            , there === bytes
            , m === mode
            , counterexample "removed" gone
            ]

realBinary :: Assertion
realBinary = do
    fromEnv <- lookupEnv "SALMON_INIT_BINARY"
    let bin = fromMaybe "../rs/target/x86_64-unknown-linux-musl/release/salmon-init" fromEnv
    present <- doesFileExist bin
    if not present
        then hPutStrLn stderr ("SKIPPED: no built salmon-init at " <> bin <> " (cd rs && cargo build -p salmon-init --release --target x86_64-unknown-linux-musl, or set SALMON_INIT_BINARY)")
        else withTree $ \root -> do
            runUp (II.assemble silent realNoop (II.initImage root bin)) >>= assertBool "up"
            original <- ByteString.readFile bin
            ByteString.readFile (root </> "sbin/salmon-init") >>= assertBool "same bytes" . (== original)
            assertBool "an ELF" (ByteString.take 4 original == "\DELELF")
            (code, _out, err) <- readProcessWithExitCode (root </> "sbin/salmon-init") [] ""
            code @?= ExitFailure 2
            assertBool ("refuses: " <> err) ("refusing to run: not PID 1" `isInfixOf` err)

-------------------------------------------------------------------------------

theNode :: Text -> Op -> Extension
theNode short o = case [a.extension | a <- Map.elems (Dag.dagNodes dag), a.shorthand == short] of
    [e] -> e
    es -> error ("expected one " <> Text.unpack short <> " node, found " <> show (length es))
  where
    dag = Dag.foldDag Dag.sameRepresentative (evalDeps o)

modeOf :: FilePath -> IO FileMode
modeOf path = (.&. 0o7777) . Posix.fileMode <$> Posix.getFileStatus path

isFailure :: CheckResult -> Bool
isFailure (Failure _) = True
isFailure _ = False

expectFailure :: CheckResult -> Assertion
expectFailure c = assertBool ("expected a Failure, got " <> show c) (isFailure c)

splitSlash :: String -> [String]
splitSlash s = case break (== '/') s of
    (c, []) -> [c]
    (c, _ : rest) -> c : splitSlash rest
