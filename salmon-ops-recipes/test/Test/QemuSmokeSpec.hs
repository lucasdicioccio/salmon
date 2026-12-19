{- | Layer 3 smoke test: boots a real qemu VM via 'Test.Harness.withVm' and
proves SSH into it actually works end to end (bridge/tap up, kernel boots,
9p root mounts, network configures, sshd answers) — see
@specs/qemu-test-vms-progress.md@ for the design/validation history this
closes out (step 4 of its "exact next steps").

Needs either root or the one-time capability setup described in
'Test.Harness.hasVmPrivileges' (bridge/tap + a systemd unit running qemu,
matching this whole VM tier's documented privilege assumption — see
"Salmon.Builtin.Nodes.Qemu"'s haddock) and a pre-built VM rootfs at
'smokeRootfs' (this test does not run debootstrap itself, same stance as
'Test.Harness.withVm'). That rootfs is
built by ops, not by hand: @salmon-qemu-smoke-rootfs-fixture@
(@salmon-ops\/fixtures\/QemuSmokeRootfsFixture.hs@) is
'Salmon.Builtin.Nodes.Debian.Debootstrap.rootTree' with
'Salmon.Builtin.Nodes.Debian.Debootstrap.smokeGuestPackages', then
'Salmon.Builtin.Nodes.Debian.Debootstrap.ensureVm9pBoot', then @etc\/ssh@
handed to the user who runs the tests. It is the one step that needs root:

> sudo $(cabal list-bin salmon-qemu-smoke-rootfs-fixture) "$USER"

No SSH key pre-provisioning is needed, 'withVm' generates and trusts its
own per-boot CA-signed key.

Both preconditions are checked and skipped loudly (not failed) if unmet,
same "skip/fail loudly, don't hang" spirit as 'Test.Harness.requireExecutable',
and so is the tier's switch: nothing boots without @SALMON_TEST_VMS=1@
('Test.Harness.vmTierOptedIn').

The second case is the guest fixtures' check (bug @4c42a9dc@): every binary
@salmon-guest-fixtures@ built ("SreBox.GuestFixtures", either flavour, under
@$SALMON_GUEST_FIXTURES_DIR@ or the cache) is copied into the smoke guest, a
Debian stable tree like every guest of the tier, and must start there
(@--help@ prints its own usage; the fixtures' parsers exit 1 on it). A host
build is never tried: it is the one expected not to load. With no container build at all it skips loudly. It boots its own guest
at 'testVmAddr2', after the first case ('sequentialTestGroup'): one 9p tree,
never two guests on it at once.
-}
module Test.QemuSmokeSpec (tests, harnessTests) where

import Control.Exception (bracket)
import Control.Monad (filterM, forM_)
import Data.IORef (modifyIORef', newIORef, readIORef)
import qualified Network.Socket as Socket
import qualified Data.ByteString.Base64 as Base64
import qualified Data.ByteString.Char8 as ByteString
import Data.List (nub)
import Data.Char (toLower)
import Data.List (isInfixOf)
import qualified Data.Text as Text
import qualified SreBox.GuestFixtures as GuestFixtures
import System.Directory (doesFileExist, findExecutable)
import System.Exit (ExitCode (..))
import System.FilePath (takeFileName, (</>))
import System.IO (hPutStrLn, stderr)
import Test.Harness
import Test.Tasty (DependencyType (AllFinish), TestTree, sequentialTestGroup, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, testCase)

tests :: TestTree
tests =
    sequentialTestGroup
        "Qemu (Layer 3, real VM boot via withVm)"
        AllFinish
        [ testCase "boots the smoke rootfs and answers SSH" bootsAndAnswersSsh
        , testCase "every container-built guest fixture starts on the Debian guest" guestFixturesStart
        ]

{- | Layer 0: what lets two runs boot guests at once (feature @2ce1db2d@).
Each run's addresses are a block of the bridge's @\/24@, block 0 being the
addresses every run used before; a guest's MAC follows its address; the CA
travels on the kernel command line, and the tree's drop-in is constant.
-}
harnessTests :: TestTree
harnessTests =
    testGroup
        "Qemu harness (Layer 0: address blocks, MACs, the CA on the command line)"
        [ testCase "block 0 is the addresses every run used before" $ do
            assertEqual "testVmAddr..testVmAddr8" (map (("10.99.0." <>) . Text.pack . show) [2 .. 9 :: Int]) (map (vmAddrIn 0) [2 .. 9])
            assertEqual "the Patroni guests" ["10.99.0.11", "10.99.0.12", "10.99.0.13"] (map (vmAddrIn 0) [11, 12, 13])
        , testCase "blocks do not overlap and never reach the bridge, network or broadcast address" $ do
            let every = [vmAddrIn b o | b <- [0 .. vmAddrBlocks - 1], o <- [2 .. 14]]
            assertEqual "distinct" (length every) (length (nub every))
            forM_ every $ \a -> do
                assertBool (Text.unpack a) ("10.99.0." `Text.isPrefixOf` a)
                assertBool (Text.unpack a) (a `notElem` ["10.99.0.0", "10.99.0.1", "10.99.0.255"])
        , testCase "a guest's MAC is its address's, in qemu's OUI" $ do
            assertEqual "block 0" "52:54:00:63:00:02" (macForAddr "10.99.0.2")
            assertEqual "last block" "52:54:00:63:00:fe" (macForAddr "10.99.0.254")
            let every = [vmAddrIn b o | b <- [0 .. vmAddrBlocks - 1], o <- [2 .. 14]]
            assertEqual "one MAC per address" (length every) (length (nub (map macForAddr every)))
        , testCase "the CA is one kernel argument, a systemd credential the drop-in names" $ do
            let pub = ByteString.pack "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIExampleExampleExampleExampleExampleExample salmon@test\n"
                arg = vmSshCaKernelArg pub
                prefix = "systemd.set_credential_binary=" <> vmSshCaCredential <> ":"
            assertBool (Text.unpack arg) (prefix `Text.isPrefixOf` arg)
            assertEqual "one word" [arg] (Text.words arg)
            assertEqual "decodes to the key" (Right pub) (Base64.decode (ByteString.pack (Text.unpack (Text.drop (Text.length prefix) arg))))
            assertBool "drop-in" (("TrustedUserCAKeys /run/credentials/@system/" <> Text.unpack vmSshCaCredential) `elem` lines (ByteString.unpack vmSshDropIn))
            assertBool "no password" ("PasswordAuthentication no" `elem` lines (ByteString.unpack vmSshDropIn))
        , testCase "a lease skips a block another run holds and a block whose addresses answer" $ do
            log' <- newIORef []
            let note x = modifyIORef' log' (<> [x])
                lease k
                    | k == 0 = note ("held " <> show k) >> pure Nothing
                    | otherwise = note ("lease " <> show k) >> pure (Just (note ("release " <> show k)))
                answering k = note ("probe " <> show k) >> pure (k == 1)
            got <- firstFreeBlock lease answering [0 .. 3]
            assertEqual "block" (Just 2) got
            readIORef log' >>= assertEqual "steps" ["held 0", "lease 1", "probe 1", "release 1", "lease 2", "probe 2"]
        , testCase "a lease finds nothing when every block is held or answering, and gives back what it probed" $ do
            log' <- newIORef []
            let lease k
                    | even k = pure Nothing
                    | otherwise = pure (Just (modifyIORef' log' (<> [k])))
            got <- firstFreeBlock lease (const (pure True)) [0 .. 5]
            assertEqual "block" Nothing got
            readIORef log' >>= assertEqual "released" [1, 3, 5 :: Int]
        , testCase "an address answers when a port accepts or refuses, not when nothing replies" $ do
            let loopback = Socket.SockAddrInet 0 (Socket.tupleToHostAddress (127, 0, 0, 1))
                listening = bracket (Socket.socket Socket.AF_INET Socket.Stream Socket.defaultProtocol) Socket.close
            listening $ \s -> do
                Socket.bind s loopback
                Socket.listen s 1
                port <- Socket.socketPort s
                addrAnswers 2000000 "127.0.0.1" (fromIntegral port) >>= assertBool "accepted"
            -- a port just freed: the kernel refuses it
            closed <- listening $ \s -> Socket.bind s loopback >> Socket.socketPort s
            addrAnswers 2000000 "127.0.0.1" (fromIntegral closed) >>= assertBool "refused"
            -- TEST-NET-1 (RFC 5737): dropped, or unreachable without a route
            addrAnswers 300000 "192.0.2.1" 22 >>= assertBool "silent" . not
        ]

smokeRootfs :: FilePath
smokeRootfs = vmRootfs "smoke"

bootsAndAnswersSsh :: IO ()
bootsAndAnswersSsh = requireSmokeVm $
    withVm smokeRootfs $ \access -> do
        (code, out, _err) <- sshToVm access ["echo smoke-ok"]
        assertBool ("ssh into VM failed: " <> show code <> " / " <> out) (code == ExitSuccess)
        assertBool ("unexpected ssh output: " <> out) ("smoke-ok" `elem` lines out)

guestFixturesStart :: IO ()
guestFixturesStart = requireSmokeVm $ do
    root <- GuestFixtures.defaultOutputRoot
    let candidates =
            [ GuestFixtures.flavourOutputDirFor f root </> Text.unpack t
            | f <- [minBound .. maxBound]
            , t <- GuestFixtures.defaultTargets
            ]
    built <- filterM doesFileExist candidates
    if null built
        then skip ("no container-built guest fixture under " <> root <> " (salmon-guest-fixtures config build [--static] | salmon-guest-fixtures run up)")
        else withVmAt testVmAddr2 smokeRootfs $ \access ->
            -- one at a time into the guest's /tmp (a tmpfs on Debian 13, half
            -- of the guest's 512 MB), never into the shared 9p tree
            forM_ built $ \bin -> do
                hPutStrLn stderr ("NOTE: starting " <> bin <> " on the guest")
                let remote = "/tmp/" <> takeFileName bin
                scpToVm access bin remote
                (code, out, err) <- sshToVm access [remote, "--help"]
                _ <- sshToVm access ["rm", "-f", remote]
                -- not the exit code: the fixtures' own parsers exit 1 on
                -- --help. Its usage text is only there if the binary's own
                -- code ran; a loader that refuses it (a missing GLIBC_
                -- version, a wrong interpreter) says something else.
                assertBool
                    (bin <> " did not start on the guest: " <> show code <> "\nstdout: " <> out <> "\nstderr: " <> err)
                    (code `notElem` [ExitFailure 126, ExitFailure 127] && "usage:" `isInfixOf` map toLower (out <> err))

-- | Every reason the smoke guest cannot boot here, each skipped loudly.
requireSmokeVm :: IO () -> IO ()
requireSmokeVm act = do
    optedIn <- vmTierOptedIn
    privileged <- hasVmPrivileges
    hasQemu <- (/= Nothing) <$> findExecutable "qemu-system-x86_64"
    hasRootfs <- doesFileExist (smokeRootfs <> "/etc/issue")
    case () of
        _
            | not optedIn -> skip vmTierOptInSkip
            | not privileged -> skip "needs root, or ip/qemu-system-x86_64 setcap'd (see Test.Harness.hasVmPrivileges)"
            | not hasQemu -> skip "qemu-system-x86_64 not found on PATH"
            | not hasRootfs -> skip ("no VM rootfs at " <> smokeRootfs <> " (build it with salmon-qemu-smoke-rootfs-fixture, see this module's haddock)")
            | otherwise -> act

skip :: String -> IO ()
skip msg = hPutStrLn stderr ("SKIPPED: " <> msg)
