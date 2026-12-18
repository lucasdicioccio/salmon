{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | Layer 3: @specs\/salmon-as-init.md@, Milestone 2's VM tests, under a
real @salmon-init@ as PID 1 in a qemu guest, driven over its serial console:

* __Kill the supervisor, services survive, the new one re-attaches.__ The
  supervisor slot runs @salmon-init-supervisor-fixture@
  ("SreBox.InitSupervisorFixture": one 'SalmonInit.service' node, a long
  @sleep@, kept by Upkeep over the fd-3 channel). The test kills it with
  @SIGKILL@; PID 1 restarts it; the @sleep@ is still the same process, still
  a child of PID 1; the new supervisor reports @attached sleeper pid=S@ (the
  same pid, nothing started) and, when the service is then sent @SIGTERM@,
  reports its exit and starts it again: it holds a subscription, it is not
  polling. The same boot has one bad line in @\/etc\/salmon-init.conf@,
  which PID 1 must report and skip.
* __A corrupt conf boots.__ A conf with a NUL byte is ignored whole
  (@ignored (...); compiled-in defaults@), so its supervisor is never
  started, and the console still leads to a shell.
* __@salmon_init.backoff=off@ on the kernel command line__ makes an
  exit-immediately supervisor (@\/bin\/busybox false@) restart every 100 ms,
  though the file asks for an hour.

Each case ends with @kill -USR2 1@ and the power-off seen on the monitor.

= No root anywhere

"Test.InitBootVmSpec" boots a debootstrapped tree that only root can build.
This spec builds its own tree, as the invoking user, in a temp directory,
with 'InitImage.assemble' (the image-assembly op): @salmon-init@, a static
@busybox@, the supervisor fixture, a stand-in for the console's @agetty@ (a
script that gives a root shell: the guest has no login, no PAM, no libc),
and the conf. The kernel and its initrd (which must mount a 9p root) are
read from an existing Debian tree, the smoke one by default; they are passed
to qemu by path, not copied. The 9p export is @readonly=on@ and the guest
mounts it @ro@, so the guest cannot write into the tree (qemu here may hold
@cap_chown@: a file it made as the guest's root would be root's, and not
removable by the test).

Prerequisites, each skipped loudly when missing:

* @SALMON_TEST_VMS=1@ and @qemu-system-x86_64@ on @PATH@;
* a kernel tree: @$SALMON_INIT_VM_KERNEL_ROOT@, else
  @\/var\/lib\/salmon-test-vms\/smoke\/root@ (one @boot\/vmlinuz-*@ and one
  @boot\/initrd.img-*@ with 9p, as 'Debootstrap.ensureVm9pBoot' leaves them);
* a static @salmon-init@: @$SALMON_INIT_BIN@, else
  @..\/rs\/target\/x86_64-unknown-linux-musl\/release\/salmon-init@
  (@cd rs && cargo build -p salmon-init --release --target x86_64-unknown-linux-musl@);
* a static busybox: @$SALMON_INIT_VM_BUSYBOX@, else @\/usr\/bin\/busybox@
  (Debian and Ubuntu's @busybox-static@);
* a static supervisor fixture: @$SALMON_INIT_SUPERVISOR_FIXTURE@, else the
  musl build under the guest fixtures' directory:

> t=$(cabal list-bin salmon-guest-fixtures)
> $t config build --static --target salmon-init-supervisor-fixture > gf.json && $t run up < gf.json

Every binary is checked to be static ('elfIsStatic'): the guest has no
dynamic loader. KVM is used when @\/dev\/kvm@ opens, TCG otherwise.
-}
module Test.InitReattachVmSpec (
    tests,

    -- * Pure parts
    Boot (..),
    confFor,
    kernelArgsFor,
    consoleStandIn,
    placementsFor,
    treeDirs,
    readOnlyRoot,
    supervisorStartedPid,
    supervisorEndedPid,
    isFlatRestart,
    elfIsStatic,
) where

import Control.Concurrent (forkIO, killThread, threadDelay)
import Control.Exception (SomeException, bracket, finally, try)
import Control.Monad (forM_, unless, when)
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Char8 as C8
import Data.Char (isDigit)
import Data.IORef (IORef, newIORef, readIORef)
import Data.List (isPrefixOf, isSuffixOf, nub)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust, isNothing, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Text.Encoding.Error as Text
import Data.Word (Word16, Word32, Word64)
import Network.Socket (Socket, close)
import qualified Network.Socket.ByteString as SocketBS
import System.Directory (createDirectory, doesFileExist, findExecutable)
import System.Environment (lookupEnv)
import System.FilePath (takeDirectory, (</>))
import System.IO (IOMode (ReadMode), hClose, hPutStrLn, stderr, withBinaryFile)
import qualified System.Posix.Files as Posix
import qualified System.Posix.IO as PosixIO
import System.Process (CreateProcess (..), ProcessHandle, StdStream (..), createProcess, getProcessExitCode, proc)
import Test.QuickCheck (Gen, Property, chooseInt, counterexample, elements, forAll, listOf, listOf1, oneof, vectorOf, (.&&.), (===))
import Test.Tasty (DependencyType (AllFinish), TestTree, sequentialTestGroup, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertEqual, assertFailure, testCase)
import Test.Tasty.QuickCheck (testProperty)

import Salmon.Builtin.Extension (Extension (..), Op, evalDeps, realNoop)
import Salmon.Builtin.Nodes.Binary (detachedStdin)
import qualified Salmon.Builtin.Nodes.InitImage as InitImage
import qualified Salmon.Builtin.Nodes.Qemu as Qemu
import Salmon.Builtin.Nodes.SalmonInit (Report (..), newClient)
import qualified Salmon.Builtin.Nodes.SalmonInit.Protocol as P
import qualified Salmon.Op.Dag as Dag
import Salmon.Op.Reattach (reattaches)
import Salmon.Op.Actions (Act (..))
import Salmon.Op.Ref (mkRef)
import Salmon.Reporter (silent)
import qualified SreBox.GuestFixtures as GuestFixtures
import SreBox.InitSupervisorFixture (ReportKind (..), parseReportLine, renderReport)
import qualified SreBox.InitSupervisorFixture as Fixture
import Test.Harness (kvmUsable, runUp, vmTierOptInSkip, vmTierOptedIn, withSocketDir, withTempDir)
import Test.InitBootVmSpec (connectSerial, readInto, stopQemu, waitFor, waitPoweredOff)

tests :: TestTree
tests =
    testGroup
        "salmon-init: kill the supervisor, services survive (Layer 0 + Layer 3, qemu, no root)"
        [ testGroup
            "Layer 0"
            [ testCase "the fixture's service list: one Reattach-marked salmon-init-service on the sleeper slot" fixtureShape
            , testProperty "a process report renders to one line and parses back" propReportRoundTrip
            , testProperty "a report line is found after any console bytes" propReportAfterNoise
            , testProperty "other reports render to one line and parse as no process" propOtherReports
            , testCase "the three confs" confsPinned
            , testCase "kernel args: init=, then ro after the tier's rw, backoff=off only for its case" kernelArgs
            , testProperty "readOnlyRoot touches only the root fsdev, once" propReadOnlyRoot
            , testCase "readOnlyRoot on consoleBootArgs" readOnlyOnConsoleBoot
            , testProperty "every placement is a valid guest path, unique, in a directory the tree has" propPlacements
            , testProperty "salmon-init's supervisor lines parse to their pid" propSupervisorLines
            , testCase "the flat-restart line of backoff=off" flatRestartLine
            , testProperty "elfIsStatic reads a PT_INTERP, and never fails on bytes" propElf
            , testCase "elfIsStatic on this test binary (dynamic) and the host's busybox, if static" elfOnHost
            , testCase "the tree is assembled by the image op, as the invoking user" assemblesTree
            ]
        , sequentialTestGroup
            "Layer 3 (qemu, serial console)"
            AllFinish
            [ testCase "kill the supervisor: the service survives and the new supervisor re-attaches" (vmCase Reattach)
            , testCase "a conf with a NUL byte is ignored whole, and the boot reaches a shell" (vmCase CorruptConf)
            , testCase "salmon_init.backoff=off: an exit-immediately supervisor restarts every 100ms" (vmCase BackoffOff)
            ]
        ]

-------------------------------------------------------------------------------
-- The guest, as values

-- | The three boots.
data Boot = Reattach | CorruptConf | BackoffOff
    deriving (Eq, Show, Enum, Bounded)

supervisorTarget, busyboxTarget, consoleTarget, confTarget :: FilePath
supervisorTarget = "/sbin/salmon-init-supervisor-fixture"
busyboxTarget = "/bin/busybox"
-- | salmon-init's console command is @\/sbin\/agetty -L ttyS0 115200 vt100@.
consoleTarget = "/sbin/agetty"
confTarget = "/etc/salmon-init.conf"

-- | The directories made before the image op runs (it creates none): the
-- placements' and the mount points the initrd and salmon-init need.
treeDirs :: [FilePath]
treeDirs = ["bin", "sbin", "etc", "dev", "proc", "sys", "run", "tmp"]

{- | @\/etc\/salmon-init.conf@ for each boot. 'Reattach': the supervisor slot
and, on line 5, a line that is not @key = value@. 'CorruptConf': the same
supervisor and a NUL byte (the whole file is ignored, so that supervisor
never starts). 'BackoffOff': a supervisor that exits at once, with an hour's
initial delay the cmdline must override.
-}
confFor :: Boot -> Text
confFor = \case
    Reattach ->
        Text.unlines
            [ "# Test.InitReattachVmSpec: the supervisor slot, and one bad line"
            , "[slot.supervisor]"
            , "command = " <> Text.pack supervisorTarget
            , "max_delay = 1s"
            , "this line has no equals sign"
            ]
    CorruptConf ->
        Text.unlines
            [ "[slot.supervisor]"
            , "command = " <> Text.pack supervisorTarget
            , "\NUL"
            ]
    BackoffOff ->
        Text.unlines
            [ "[slot.supervisor]"
            , "command = /bin/busybox false"
            , "initial_delay = 1h"
            , "max_delay = 2h"
            ]

-- | After 'Qemu.kernelCmdlineWith''s own @rw@: @ro@ (last wins, for the kernel and for Debian's initrd).
kernelArgsFor :: Boot -> [Text]
kernelArgsFor b = InitImage.initKernelArgs <> ["ro"] <> ["salmon_init.backoff=off" | b == BackoffOff]

{- | Stands in for agetty: a root shell on the console (no login: the guest
has no PAM and no libc). busybox's applets are linked under @\/run@, the
root being read-only.
-}
consoleStandIn :: Text
consoleStandIn =
    Text.unlines
        [ "#!/bin/busybox sh"
        , "# Test.InitReattachVmSpec: in place of agetty, a root shell on the console"
        , "/bin/busybox mkdir -p /run/bin"
        , "/bin/busybox --install -s /run/bin 2>/dev/null"
        , "export PATH=/run/bin"
        , "echo stand-in console: shell up"
        , "exec /bin/busybox sh"
        ]

-- | Everything but salmon-init: busybox, the supervisor, the console, the conf.
placementsFor :: FilePath -> FilePath -> Boot -> [InitImage.Placement]
placementsFor busybox supervisor b =
    [ InitImage.Placement (InitImage.FromHostFile busybox) busyboxTarget 0o755
    , InitImage.Placement (InitImage.FromHostFile supervisor) supervisorTarget 0o755
    , InitImage.Placement (InitImage.Literal consoleStandIn) consoleTarget 0o755
    , InitImage.Placement (InitImage.Literal (confFor b)) confTarget 0o644
    ]

-- | The root 9p export made read-only (@readonly=on@); every other argument as it was.
readOnlyRoot :: [Text] -> [Text]
readOnlyRoot = map $ \a ->
    if "local,id=root," `Text.isPrefixOf` a && not (",readonly=on" `Text.isSuffixOf` a)
        then a <> ",readonly=on"
        else a

-------------------------------------------------------------------------------
-- salmon-init's console lines

-- | @salmon-init: supervisor: started PROGRAM (pid N)@: N.
supervisorStartedPid :: Text -> Maybe Int
supervisorStartedPid l
    | "salmon-init: supervisor: started " `Text.isInfixOf` l = pidIn l
    | otherwise = Nothing

-- | @salmon-init: supervisor: PROGRAM (pid N) STATUS...@ (an exit): N.
supervisorEndedPid :: Text -> Maybe Int
supervisorEndedPid l
    | "salmon-init: supervisor: " `Text.isInfixOf` l
    , not ("supervisor: started " `Text.isInfixOf` l)
    , any (`Text.isInfixOf` l) [") exited ", ") killed by signal "] =
        pidIn l
    | otherwise = Nothing

pidIn :: Text -> Maybe Int
pidIn l = case Text.breakOn "(pid " l of
    (_, rest) | Text.null rest -> Nothing
    (_, rest) ->
        let digits = Text.takeWhile isDigit (Text.drop 5 rest)
         in if Text.null digits || not (")" `Text.isPrefixOf` Text.drop (5 + Text.length digits) rest)
                then Nothing
                else Just (read (Text.unpack digits))

-- | The exit of @\/bin\/busybox false@ as the supervisor, restarted after the flat 100 ms.
isFlatRestart :: Text -> Bool
isFlatRestart l =
    "salmon-init: " `Text.isInfixOf` l
        && "supervisor: /bin/busybox (pid " `Text.isInfixOf` l
        && ") exited 1; restarting in 100ms" `Text.isInfixOf` l

-------------------------------------------------------------------------------
-- Static or not

{- | Whether a 64-bit little-endian ELF has no @PT_INTERP@ program header
(nothing for a dynamic loader to do). 'Nothing' for anything else, or a
header cut short.
-}
elfIsStatic :: ByteString.ByteString -> Maybe Bool
elfIsStatic bs
    | ByteString.take 4 bs /= "\DELELF" = Nothing
    | ByteString.indexMaybe bs 4 /= Just 2 || ByteString.indexMaybe bs 5 /= Just 1 = Nothing
    | otherwise = do
        phoff <- fromIntegral <$> le64 0x20
        phentsize <- fromIntegral <$> le16 0x36
        phnum <- fromIntegral <$> le16 0x38
        if phentsize < 4 || phnum <= 0
            then Nothing
            else do
                types <- mapM (\i -> le32 (phoff + i * phentsize)) [0 .. phnum - 1]
                pure (3 `notElem` types)
  where
    byteAt :: Int -> Maybe Integer
    byteAt i = fromIntegral <$> ByteString.indexMaybe bs i
    leN :: Int -> Int -> Maybe Integer
    leN n off
        | off < 0 = Nothing
        | otherwise = sum . zipWith (\k b -> b * 256 ^ k) [0 :: Int ..] <$> mapM byteAt [off .. off + n - 1]
    le16 off = (fromIntegral :: Integer -> Word16) <$> leN 2 off
    le32 off = (fromIntegral :: Integer -> Word32) <$> leN 4 off
    le64 off = (fromIntegral :: Integer -> Word64) <$> leN 8 off

-- | 'Nothing' when it cannot be read; else 'elfIsStatic' of its first 64 KiB.
fileIsStatic :: FilePath -> IO (Maybe Bool)
fileIsStatic path = do
    r <- try (withBinaryFile path ReadMode (`ByteString.hGet` 65536))
    pure $ case r of
        Left (_ :: SomeException) -> Nothing
        Right bs -> elfIsStatic bs

-------------------------------------------------------------------------------
-- Layer 0

fixtureShape :: Assertion
fixtureShape = do
    c <- newClient (ioError (userError "no PID 1 in a Layer 0 test"))
    let dag = Dag.foldDag Dag.sameRepresentative (evalDeps (Fixture.fixtureServices silent c))
        nodes = Map.elems (Dag.dagNodes dag)
    case nodes of
        [n] -> do
            let e = n.extension :: Extension
            assertEqual "the slot is the ref" (mkRef "salmon-init" Fixture.sleeperSlot) e.ref
            assertBool "marked Reattach, so Upkeep subscribes to a running slot" (reattaches e)
            assertBool "managed" (isJust e.managed)
            assertBool ("argv in the notes: " <> show e.notes) (any ("/bin/busybox" `Text.isInfixOf`) e.notes)
        ns -> assertFailure ("expected one node, got " <> show (length ns))
    assertEqual "a sleep through busybox" ["/bin/busybox", "sleep", "86400"] Fixture.sleeperArgv

genSlot :: Gen Text
genSlot = Text.pack <$> (chooseInt (1, 32) >>= \n -> vectorOf n (elements (['a' .. 'z'] <> ['0' .. '9'] <> "_-")))

genStatus :: Gen P.ExitStatus
genStatus = oneof [P.Exited <$> chooseInt (0, 255), P.Signaled <$> chooseInt (1, 64), P.WaitStatus <$> chooseInt (0, 65535)]

genProcessReport :: Gen (Report, (ReportKind, Text, Int))
genProcessReport = do
    s <- genSlot
    p <- chooseInt (1, 4194304)
    st <- genStatus
    elements
        [ (Spawned s p, (KSpawned, s, p))
        , (Attached s p, (KAttached, s, p))
        , (Started s p, (KStarted, s, p))
        , (Exited s p st, (KExited, s, p))
        ]

propReportRoundTrip :: Property
propReportRoundTrip = forAll genProcessReport $ \(r, expected) ->
    let l = renderReport r
     in counterexample (Text.unpack l) $
            (Text.any (`elem` ("\r\n" :: String)) l, parseReportLine l) === (False, Just expected)

propReportAfterNoise :: Property
propReportAfterNoise = forAll ((,) <$> genProcessReport <*> listOf (elements ("# \r\tabc12" :: String))) $ \((r, expected), noise) ->
    parseReportLine (Text.pack noise <> renderReport r) === Just expected

propOtherReports :: Property
propOtherReports = forAll gen $ \r ->
    let l = renderReport r
     in counterexample (Text.unpack l) $
            (Fixture.reportPrefix `Text.isPrefixOf` l, Text.any (`elem` ("\r\n" :: String)) l, parseReportLine l) === (True, False, Nothing)
  where
    gen = do
        s <- genSlot
        why <- Text.pack <$> listOf (elements ("ab \n\rc" :: String))
        n <- chooseInt (0, 100000)
        elements [Deferring s (fromIntegral n), Reconnecting s why, Signalling s n, Withdrawn s, Killing s, Reaped s, StopFailed s why]

confsPinned :: Assertion
confsPinned = do
    let reattach = Text.lines (confFor Reattach)
    assertEqual "the bad line is line 5" (Just "this line has no equals sign") (lookupLine 5 reattach)
    assertBool "the supervisor is the fixture" (("command = " <> Text.pack supervisorTarget) `elem` reattach)
    assertBool "the corrupt conf has a NUL byte" ("\NUL" `Text.isInfixOf` confFor CorruptConf)
    assertBool "the corrupt conf would start the fixture if it were read" (("command = " <> Text.pack supervisorTarget) `elem` Text.lines (confFor CorruptConf))
    assertBool "no NUL elsewhere" (not (any (Text.isInfixOf "\NUL" . confFor) [Reattach, BackoffOff]))
    assertEqual
        "backoff=off's conf"
        "[slot.supervisor]\ncommand = /bin/busybox false\ninitial_delay = 1h\nmax_delay = 2h\n"
        (confFor BackoffOff)
  where
    lookupLine n ls = case drop (n - 1) ls of
        (l : _) -> Just l
        [] -> Nothing

kernelArgs :: Assertion
kernelArgs = do
    forM_ [minBound .. maxBound] $ \b -> do
        let ws = Text.words (Qemu.kernelCmdlineWith (kernelArgsFor b))
        assertBool (show b <> ": init=/sbin/salmon-init") ("init=/sbin/salmon-init" `elem` ws)
        assertBool (show b <> ": ro after rw: " <> show ws) (lastIndex "ro" ws > lastIndex "rw" ws && lastIndex "rw" ws >= 0)
        assertEqual (show b <> ": backoff=off") (b == BackoffOff) ("salmon_init.backoff=off" `elem` ws)
  where
    lastIndex w ws = maximum ((-1) : [i | (i, x) <- zip [0 :: Int ..] ws, x == w])

genArg :: Gen Text
genArg =
    oneof
        [ Text.pack <$> listOf (elements ("-abc=,/ " :: String))
        , pure "local,id=root,path=/x,security_model=passthrough"
        , pure "local,id=root,path=/x,security_model=passthrough,readonly=on"
        , pure "local,id=other,path=/y"
        ]

propReadOnlyRoot :: Property
propReadOnlyRoot = forAll (listOf genArg) $ \args ->
    let once = readOnlyRoot args
        changed = [(a, b) | (a, b) <- zip args once, a /= b]
     in counterexample (show once) $
            ( length once
            , readOnlyRoot once
            , all (\(a, b) -> b == a <> ",readonly=on" && "local,id=root," `Text.isPrefixOf` a) changed
            , all (\a -> not ("local,id=root," `Text.isPrefixOf` a) || ",readonly=on" `Text.isSuffixOf` a) once
            )
                === (length args, once, True, True)

readOnlyOnConsoleBoot :: Assertion
readOnlyOnConsoleBoot = do
    let cb =
            Qemu.ConsoleBoot
                { Qemu.cb_name = "n"
                , Qemu.cb_memory_mb = 256
                , Qemu.cb_rootfs = "/t/root"
                , Qemu.cb_kernel = "/k"
                , Qemu.cb_initrd = "/i"
                , Qemu.cb_extra_kernel_args = kernelArgsFor Reattach
                , Qemu.cb_serial_socket = "/s"
                , Qemu.cb_monitor_socket = "/m"
                , Qemu.cb_enable_kvm = False
                }
        before = Qemu.consoleBootArgs cb
        after = readOnlyRoot before
    assertEqual
        "exactly the fsdev changed"
        [("local,id=root,path=/t/root,security_model=passthrough", "local,id=root,path=/t/root,security_model=passthrough,readonly=on")]
        [(a, b) | (a, b) <- zip before after, a /= b]

propPlacements :: Property
propPlacements = forAll (elements [minBound .. maxBound]) $ \b ->
    let ps = InitImage.placements (InitImage.InitImage "/t" "/h/salmon-init" (placementsFor "/h/busybox" "/h/sup" b))
        targets = map InitImage.placementTarget ps
        parents = map (drop 1 . takeDirectory) targets
     in counterexample (show targets) $
            ( all (\t -> InitImage.guestPath t == Right t) targets
            , length (nub targets) == length targets
            , all (`elem` treeDirs) parents
            , consoleTarget `elem` targets && confTarget `elem` targets
            )
                === (True, True, True, True)

propSupervisorLines :: Property
propSupervisorLines = forAll ((,,) <$> chooseInt (2, 4194304) <*> elements ["/sbin/salmon-init-supervisor-fixture", "/bin/busybox"] <*> elements ["exited 1", "killed by signal 9", "exited 0"]) $ \(p, prog, st) ->
    let started = "salmon-init: supervisor: started " <> prog <> " (pid " <> tshow p <> ")"
        ended = "salmon-init: supervisor: " <> prog <> " (pid " <> tshow p <> ") " <> st <> "; restarting in 100ms"
        console = "salmon-init: console: started /sbin/agetty (pid " <> tshow p <> ")"
     in (supervisorStartedPid started, supervisorEndedPid started, supervisorEndedPid ended, supervisorStartedPid ended, supervisorStartedPid console, supervisorEndedPid console)
            === (Just p, Nothing, Just p, Nothing, Nothing, Nothing)

flatRestartLine :: Assertion
flatRestartLine = do
    assertBool "flat" (isFlatRestart "salmon-init: supervisor: /bin/busybox (pid 77) exited 1; restarting in 100ms")
    assertBool "shouted, still flat" (isFlatRestart "salmon-init: !!! supervisor: /bin/busybox (pid 77) exited 1; restarting in 100ms (5 quick failures in a row)")
    assertBool "a longer delay is not" (not (isFlatRestart "salmon-init: supervisor: /bin/busybox (pid 77) exited 1; restarting in 200ms"))
    assertBool "the fixture is not" (not (isFlatRestart "salmon-init: supervisor: /sbin/salmon-init-supervisor-fixture (pid 77) exited 1; restarting in 100ms"))

-- | A 64-bit LE ELF header and @n@ program headers of the given types.
syntheticElf :: [Word32] -> ByteString.ByteString
syntheticElf types =
    ByteString.concat
        [ "\DELELF\2\1\1\0"
        , ByteString.replicate 24 0
        , le 8 64 -- e_phoff at 0x20
        , ByteString.replicate 14 0 -- e_shoff, e_flags, e_ehsize
        , le 2 56 -- e_phentsize at 0x36
        , le 2 (fromIntegral (length types)) -- e_phnum at 0x38
        , ByteString.replicate 6 0
        , ByteString.concat [le 4 (fromIntegral t) <> ByteString.replicate 52 0 | t <- types]
        ]
  where
    le :: Int -> Integer -> ByteString.ByteString
    le n v = ByteString.pack [fromIntegral ((v `div` (256 ^ k)) `mod` 256) | k <- [0 .. n - 1]]

propElf :: Property
propElf =
    forAll (listOf1 (elements [1, 2, 3, 4, 6, 0x6474e550])) (\types -> elfIsStatic (syntheticElf types) === Just (3 `notElem` types))
        .&&. forAll (listOf (chooseInt (0, 255))) (\ws -> let bs = ByteString.pack (map fromIntegral ws) in elfIsStatic bs === elfIsStatic bs)
        .&&. forAll (chooseInt (0, 120)) (\k -> let bs = ByteString.take k (syntheticElf [1, 3]) in counterexample (show k) (elfIsStatic bs `elem` [Nothing, Just False]))

elfOnHost :: Assertion
elfOnHost = do
    self <- fileIsStatic "/proc/self/exe"
    assertEqual "this test binary is dynamic" (Just False) self
    bb <- fileIsStatic "/usr/bin/busybox"
    case bb of
        Just True -> pure ()
        other -> hPutStrLn stderr ("NOTE: /usr/bin/busybox is not a static ELF here (" <> show other <> "): the VM cases need one")

assemblesTree :: Assertion
assemblesTree = withTempDir $ \tmp -> do
    let root = tmp </> "root"
        src name bytes = do
            let p = tmp </> name
            ByteString.writeFile p bytes
            pure p
    initBin <- src "salmon-init" "pid one"
    bb <- src "busybox" "box"
    sup <- src "sup" "supervisor"
    makeTree root
    ok <- runUp (InitImage.assemble silent realNoop (InitImage.InitImage root initBin (placementsFor bb sup CorruptConf)))
    assertBool "assembled" ok
    forM_ [("sbin/salmon-init", "pid one"), ("bin/busybox", "box"), ("sbin/salmon-init-supervisor-fixture", "sup" <> "ervisor")] $ \(p, bytes) ->
        ByteString.readFile (root </> p) >>= assertEqual p bytes
    conf <- ByteString.readFile (root </> "etc/salmon-init.conf")
    assertBool "the NUL byte made it" (ByteString.elem 0 conf)
    st <- Posix.getFileStatus (root </> "sbin/agetty")
    assertEqual "the console stand-in is executable" 0o755 (Posix.fileMode st `mod` 0o10000)
    forM_ treeDirs $ \d -> Posix.getFileStatus (root </> d) >>= assertBool d . Posix.isDirectory

makeTree :: FilePath -> IO ()
makeTree root = createDirectory root >> mapM_ (createDirectory . (root </>)) treeDirs

tshow :: (Show a) => a -> Text
tshow = Text.pack . show

-------------------------------------------------------------------------------
-- Layer 3

data Inputs = Inputs
    { inQemu :: FilePath
    , inKernel :: FilePath
    , inInitrd :: FilePath
    , inInit :: FilePath
    , inBusybox :: FilePath
    , inSupervisor :: FilePath
    }

defaultKernelRoot :: FilePath
defaultKernelRoot = "/var/lib/salmon-test-vms/smoke/root"

prerequisites :: IO (Either String Inputs)
prerequisites = do
    optedIn <- vmTierOptedIn
    qemu <- findExecutable "qemu-system-x86_64"
    case qemu of
        _ | not optedIn -> pure (Left vmTierOptInSkip)
        Nothing -> pure (Left "qemu-system-x86_64 not found on PATH")
        Just q -> do
            kroot <- maybe defaultKernelRoot id <$> lookupEnv "SALMON_INIT_VM_KERNEL_ROOT"
            kernel <- try (Qemu.resolveKernelInitrd kroot)
            initBin <- firstOf [lookupEnv "SALMON_INIT_BIN", pure (Just "../rs/target/x86_64-unknown-linux-musl/release/salmon-init")]
            busybox <- firstOf [lookupEnv "SALMON_INIT_VM_BUSYBOX", pure (Just "/usr/bin/busybox")]
            fixtures <- GuestFixtures.defaultOutputRoot
            sup <- firstOf [lookupEnv "SALMON_INIT_SUPERVISOR_FIXTURE", pure (Just (GuestFixtures.flavourOutputDirFor GuestFixtures.MuslStatic fixtures </> "salmon-init-supervisor-fixture"))]
            case kernel of
                Left (e :: SomeException) ->
                    pure (Left ("no 9p-capable kernel and initrd under " <> kroot <> "/boot (set SALMON_INIT_VM_KERNEL_ROOT): " <> show e))
                Right (k, i) -> do
                    checks <-
                        mapM
                            (uncurry staticOr)
                            [ (initBin, "a static salmon-init (SALMON_INIT_BIN; cd rs && cargo build -p salmon-init --release --target x86_64-unknown-linux-musl)")
                            , (busybox, "a static busybox (SALMON_INIT_VM_BUSYBOX; busybox-static)")
                            , (sup, "a static salmon-init-supervisor-fixture (SALMON_INIT_SUPERVISOR_FIXTURE; salmon-guest-fixtures config build --static --target salmon-init-supervisor-fixture | salmon-guest-fixtures run up)")
                            ]
                    pure $ case [m | Just m <- checks] of
                        (m : _) -> Left m
                        [] -> Right (Inputs q k i initBin busybox sup)
  where
    firstOf acts = go acts
      where
        go [] = pure ""
        go (a : as) = a >>= maybe (go as) pure
    staticOr path what = do
        exists <- doesFileExist path
        st <- if exists then fileIsStatic path else pure Nothing
        pure $ case st of
            Just True -> Nothing
            Just False -> Just ("not static: " <> path <> "; needs " <> what)
            Nothing -> Just ("missing or not an ELF: " <> path <> "; needs " <> what)

vmCase :: Boot -> Assertion
vmCase b = do
    pre <- prerequisites
    case pre of
        Left why -> hPutStrLn stderr ("SKIPPED: " <> why)
        Right inputs -> withTempDir $ \tmp -> do
            let root = tmp </> "root"
            makeTree root
            ok <- runUp (InitImage.assemble silent realNoop (InitImage.InitImage root inputs.inInit (placementsFor inputs.inBusybox inputs.inSupervisor b)))
            unless ok (assertFailure "the image op failed")
            withGuest inputs root b (scenario b)

-- | A booted guest, its console and its monitor.
data Guest = Guest
    { send :: String -> IO ()
    , expect :: String -> Int -> Int -> IO Int
    -- ^ a needle after a byte offset, within seconds: the offset past it
    , gPh :: ProcessHandle
    , gQemuLog :: IO String
    , gTranscript :: IORef ByteString.ByteString
    , linesAfter :: Int -> IO [Text]
    , powerOff :: Int -> IO ()
    -- ^ @kill -USR2 1@, the power-off on the monitor, @sync, then@ after the offset
    }

withGuest :: Inputs -> FilePath -> Boot -> (Guest -> IO a) -> IO a
withGuest inputs root b body = withSocketDir $ \dir -> do
    kvm <- kvmUsable
    let serialPath = dir </> "serial.sock"
        monitorPath = dir </> "monitor.sock"
        cb =
            Qemu.ConsoleBoot
                { Qemu.cb_name = "salmon-init-reattach"
                , Qemu.cb_memory_mb = 512
                , Qemu.cb_rootfs = root
                , Qemu.cb_kernel = inputs.inKernel
                , Qemu.cb_initrd = inputs.inInitrd
                , Qemu.cb_extra_kernel_args = kernelArgsFor b
                , Qemu.cb_serial_socket = serialPath
                , Qemu.cb_monitor_socket = monitorPath
                , Qemu.cb_enable_kvm = kvm
                }
        logPath = dir </> "qemu.log"
    logFd <- PosixIO.openFd logPath PosixIO.WriteOnly PosixIO.defaultFileFlags{PosixIO.creat = Just 0o600, PosixIO.trunc = True, PosixIO.cloexec = True}
    logH <- PosixIO.fdToHandle logFd
    let cp = (proc inputs.inQemu (map Text.unpack (readOnlyRoot (Qemu.consoleBootArgs cb)))){std_out = UseHandle logH, std_err = UseHandle logH}
    bracket (detachedStdin cp createProcess `finally` hClose logH) (stopQemu monitorPath . (\(_, _, _, ph) -> ph)) $ \(_, _, _, ph) -> do
        let qemuLog = either (\(_ :: SomeException) -> "") id <$> try (readFile logPath)
        serial <- connectSerial ph qemuLog serialPath (600 :: Int)
        transcript <- newIORef ByteString.empty
        reader <- forkIO (readInto serial transcript)
        flip finally (killThread reader >> close serial) $ do
            let g =
                    Guest
                        { send = \l -> SocketBS.sendAll serial (C8.pack (l <> "\r"))
                        , expect = waitFor ph qemuLog transcript
                        , gPh = ph
                        , gQemuLog = qemuLog
                        , gTranscript = transcript
                        , linesAfter = \from -> wholeLines from <$> readIORef transcript
                        , powerOff = \from -> do
                            SocketBS.sendAll serial (C8.pack "kill -USR2 1\r")
                            off <- waitPoweredOff ph qemuLog transcript monitorPath (120 :: Int)
                            assertBool "the guest powered itself off" off
                            _ <- waitFor ph qemuLog transcript "salmon-init: sync, then" from 1
                            pure ()
                        }
            r <- body g
            dumpTranscript transcript
            pure r
  where
    dumpTranscript ref = do
        verbose <- lookupEnv "SALMON_INIT_VM_TRANSCRIPT"
        when (verbose == Just "1") $ readIORef ref >>= \acc -> hPutStrLn stderr ("--- serial ---\n" <> C8.unpack acc)

-- | The whole lines (ended by @\\n@) after a byte offset, each with the offset just past it.
wholeLinesAt :: Int -> ByteString.ByteString -> [(Text, Int)]
wholeLinesAt from acc = go from (ByteString.drop from acc)
  where
    go off bs = case ByteString.elemIndex 10 bs of
        Nothing -> []
        Just i ->
            let l = Text.filter (/= '\r') (Text.decodeUtf8With Text.lenientDecode (ByteString.take i bs))
             in (l, off + i + 1) : go (off + i + 1) (ByteString.drop (i + 1) bs)

wholeLines :: Int -> ByteString.ByteString -> [Text]
wholeLines from = map fst . wholeLinesAt from

-- | The first whole line after an offset for which the function says something, within seconds; the offset past it.
awaitLine :: Guest -> String -> Int -> Int -> (Text -> Maybe a) -> IO (a, Int)
awaitLine g = awaitLineIn g.gPh g.gQemuLog g.gTranscript

awaitLineIn :: ProcessHandle -> IO String -> IORef ByteString.ByteString -> String -> Int -> Int -> (Text -> Maybe a) -> IO (a, Int)
awaitLineIn ph qemuLog ref what from seconds f = go (seconds * 10)
  where
    go n = do
        acc <- readIORef ref
        case mapMaybe (\(l, off) -> (\a -> (a, off)) <$> f l) (wholeLinesAt from acc) of
            (hit : _) -> pure hit
            [] -> do
                exited <- getProcessExitCode ph
                case exited of
                    Just code -> giveUp acc ("qemu exited (" <> show code <> ") waiting for " <> what)
                    Nothing
                        | n <= 0 -> giveUp acc ("no " <> what <> " within " <> show seconds <> "s")
                        | otherwise -> threadDelay 100000 >> go (n - 1)
    giveUp acc why = do
        l <- qemuLog
        assertFailure (why <> "\n--- serial (last 4000 bytes) ---\n" <> C8.unpack (ByteString.drop (ByteString.length acc - 4000) acc) <> "\n--- qemu ---\n" <> l)

-- | Until a shell answers (input typed while the console starts may be lost).
shellReady :: Guest -> Int -> IO Int
shellReady g from = do
    at <- g.expect "stand-in console: shell up" from 120
    go at (6 :: Int)
  where
    go at n = do
        g.send "echo ready-$((6*7))"
        r <- try (g.expect "ready-42" at 10)
        case r of
            Right off -> pure off
            Left (e :: SomeException)
                | n <= 1 -> assertFailure ("no shell answered: " <> show e)
                | otherwise -> go at (n - 1)

-- | Runs a shell command whose output is @TAG-VALUE@ (the tag written as
-- @TAG$(true)-@ in the command, so the echoed command line never matches);
-- the value.
askShell :: Guest -> Int -> String -> String -> IO (Text, Int)
askShell g from tag cmd = do
    g.send ("echo " <> tag <> "$(true)-$(" <> cmd <> ")")
    awaitLine g (tag <> "-...") from 20 $ \l ->
        Text.strip <$> Text.stripPrefix (Text.pack (tag <> "-")) (Text.strip l)

scenario :: Boot -> Guest -> IO ()
scenario b g = case b of
    Reattach -> do
        -- PID 1 reported the bad line and went on
        _ <- g.expect "salmon-init: /etc/salmon-init.conf:5: skipped:" 0 300
        (sup0, _) <- awaitLine g "the supervisor's start" 0 60 supervisorStartedPid
        (svc0, _) <- awaitLine g "the service's start" 0 60 $ \l -> case parseReportLine l of
            Just (k, "sleeper", p) | k `elem` [KSpawned, KStarted] -> Just p
            _ -> Nothing
        at0 <- shellReady g 0
        (cmd0, at1) <- askShell g at0 "cmdline" ("tr '\\0' _ < /proc/" <> show svc0 <> "/cmdline")
        assertEqual "the service is the fixture's sleep" "/bin/busybox_sleep_86400_" cmd0
        (ppid0, at2) <- askShell g at1 "ppid" ("cut -d' ' -f4 /proc/" <> show svc0 <> "/stat")
        assertEqual "the service is PID 1's child" "1" ppid0
        (supParent, at3) <- askShell g at2 "supppid" ("cut -d' ' -f4 /proc/" <> show sup0 <> "/stat")
        assertEqual "the supervisor is PID 1's child" "1" supParent

        -- kill the supervisor
        g.send ("kill -9 " <> show sup0)
        (_, at4) <- awaitLine g "the supervisor's death" at3 30 $ \l ->
            if supervisorEndedPid l == Just sup0 && "killed by signal 9" `Text.isInfixOf` l then Just () else Nothing
        (sup1, at5) <- awaitLine g "the supervisor's restart" at4 30 supervisorStartedPid
        assertBool "a new supervisor process" (sup1 /= sup0)
        (attached, at6) <- awaitLine g "the new supervisor's report on sleeper" at5 60 $ \l -> case parseReportLine l of
            Just (k, "sleeper", p) -> Just (k, p)
            _ -> Nothing
        assertEqual "the new supervisor attached to the running service, starting nothing" (KAttached, svc0) attached

        -- the service survived: same process, same parent, same command
        (cmd1, at7) <- askShell g at6 "cmdlineafter" ("tr '\\0' _ < /proc/" <> show svc0 <> "/cmdline")
        assertEqual "the same sleep still runs" "/bin/busybox_sleep_86400_" cmd1
        (ppid1, at8) <- askShell g at7 "ppidafter" ("cut -d' ' -f4 /proc/" <> show svc0 <> "/stat")
        assertEqual "still PID 1's child" "1" ppid1
        (count, at9) <- askShell g at8 "sleepers" "grep -l '^/bin/busybox.sleep.86400' /proc/[0-9]*/cmdline 2>/dev/null | wc -l"
        assertEqual "one sleep, not two" "1" count

        -- the new supervisor holds a subscription: it sees the exit and restarts it
        g.send ("kill " <> show svc0)
        (_, at10) <- awaitLine g "the exit, seen by the new supervisor" at9 30 $ \l -> case parseReportLine l of
            Just (KExited, "sleeper", p) | p == svc0 -> Just ()
            _ -> Nothing
        exitLine <- filter (\l -> parseReportLine l == Just (KExited, "sleeper", svc0)) <$> g.linesAfter at9
        assertBool ("killed by SIGTERM: " <> show exitLine) (any ("status=signaled:15" `Text.isInfixOf`) exitLine)
        (svc1, at11) <- awaitLine g "the service's restart" at10 60 $ \l -> case parseReportLine l of
            Just (k, "sleeper", p) | k `elem` [KSpawned, KStarted] -> Just p
            _ -> Nothing
        assertBool "a new service process" (svc1 /= svc0)
        g.powerOff at11
    CorruptConf -> do
        _ <- g.expect "salmon-init: /etc/salmon-init.conf: ignored (" 0 300
        at0 <- shellReady g 0
        ls <- g.linesAfter 0
        assertBool "no supervisor was started" (not (any (isJust . supervisorStartedPid) ls))
        assertBool "the compiled-in defaults were used" (any ("compiled-in defaults" `Text.isInfixOf`) ls)
        g.powerOff at0
    BackoffOff -> do
        _ <- g.expect "salmon-init: config: supervisor: initial_delay=100ms" 0 300
        at0 <- shellReady g 0
        -- an hour, the file said; ten restarts at 100ms take about a second
        waitFlatRestarts g 10 30
        g.powerOff at0

-- | Until the transcript holds @n@ flat restarts of the supervisor, up to @secs@.
waitFlatRestarts :: Guest -> Int -> Int -> IO ()
waitFlatRestarts g n secs = go (secs * 10)
  where
    go :: Int -> IO ()
    go k = do
        ls <- g.linesAfter 0
        let c = length (filter isFlatRestart ls)
        unless (c >= n) $
            if k <= 0
                then assertFailure ("only " <> show c <> " flat restarts in " <> show secs <> "s:\n" <> Text.unpack (Text.unlines (take 60 ls)))
                else threadDelay 100000 >> go (k - 1)
