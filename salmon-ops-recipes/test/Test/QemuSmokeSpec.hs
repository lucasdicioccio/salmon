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
'Salmon.Builtin.Nodes.Debian.Debootstrap.vmEssentials', then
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
module Test.QemuSmokeSpec (tests) where

import Control.Monad (filterM, forM_)
import Data.Char (toLower)
import Data.List (isInfixOf)
import qualified Data.Text as Text
import qualified SreBox.GuestFixtures as GuestFixtures
import System.Directory (doesFileExist, findExecutable)
import System.Exit (ExitCode (..))
import System.FilePath (takeFileName, (</>))
import System.IO (hPutStrLn, stderr)
import Test.Harness
import Test.Tasty (DependencyType (AllFinish), TestTree, sequentialTestGroup)
import Test.Tasty.HUnit (assertBool, testCase)

tests :: TestTree
tests =
    sequentialTestGroup
        "Qemu (Layer 3, real VM boot via withVm)"
        AllFinish
        [ testCase "boots the smoke rootfs and answers SSH" bootsAndAnswersSsh
        , testCase "every container-built guest fixture starts on the Debian guest" guestFixturesStart
        ]

smokeRootfs :: FilePath
smokeRootfs = "/var/lib/salmon-test-vms/smoke/root"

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
