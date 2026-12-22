{-# LANGUAGE OverloadedStrings #-}

{- | "Salmon.Builtin.Nodes.Arm64Emulation" on a kernel of its own (Layer 3):
a guest with podman, where arm64 containers do not run, then do, then do not.

The node changes the whole host's kernel settings, so it is run nowhere but
in this guest. @salmon-arm64-build@'s @emulation@ directive is what runs:
the static x86_64 build of it, copied in.

Opt-in with @SALMON_TEST_VMS=1@. Needs the @arm64@ tree (the smoke tree's
recipe at its own path) and the fixture (the skips name the commands). The
guest installs packages and pulls an image, so it also needs the internet.
-}
module Test.Arm64EmulationVmSpec (vmTests) where

import Control.Monad (unless)
import Data.List (isInfixOf, isPrefixOf)
import qualified Data.Text as Text
import System.Directory (doesFileExist, findExecutable)
import System.Exit (ExitCode (..))
import System.IO (hPutStrLn, stderr)
import Test.Tasty (TestTree)
import Test.Tasty.HUnit (Assertion, assertBool, assertEqual, assertFailure, testCase, (@?=))

import qualified Salmon.Builtin.Nodes.Arm64Emulation as Emulation
import qualified SreBox.Arm64Build as Build
import qualified SreBox.GuestFixtures as GuestFixtures
import Test.Harness (DiskVm (..), VmAccess, hasCapability, quoteForRemoteShell, scpToVm, sshToVm, vmRootfs, vmTierOptInSkip, vmTierOptedIn, withVmOnDisk)

vmTests :: TestTree
vmTests = testCase "arm64 emulation (Layer 3): registered, proved, kept over a systemd-binfmt restart, taken back; another's left alone" emulation

fixtureName :: String
fixtureName = "salmon-arm64-build"

rootfs :: FilePath
rootfs = vmRootfs "arm64"

requireGuest :: (FilePath -> IO ()) -> IO ()
requireGuest act = do
    optedIn <- vmTierOptedIn
    capable <- hasCapability "cap_dac_override" "qemu-system-x86_64"
    hasQemu <- (/= Nothing) <$> findExecutable "qemu-system-x86_64"
    hasRootfs <- doesFileExist (rootfs <> "/etc/issue")
    fixture <- GuestFixtures.lookupGuestBinary fixtureName
    case fixture of
        _
            | not optedIn -> skip vmTierOptInSkip
            | not hasQemu -> skip "qemu-system-x86_64 not found on PATH"
            | not capable -> skip "qemu-system-x86_64 is not setcap'd (see Test.Harness.hasVmPrivileges)"
            | not hasRootfs -> skip ("no VM rootfs at " <> rootfs <> " (build it with salmon-qemu-smoke-rootfs-fixture \"$USER\" " <> rootfs <> ", as root or under salmon-qemu-rootless-rootfs build)")
        Nothing -> skip ("no " <> fixtureName <> " (salmon-guest-fixtures config build --static --target " <> fixtureName <> " | salmon-guest-fixtures run up)")
        Just path -> act path
  where
    skip msg = hPutStrLn stderr ("SKIPPED: " <> msg)

emulation :: Assertion
emulation = requireGuest $ \fixture -> withVmOnDisk (DiskVm 2048 2 8) rootfs $ \vm -> do
    scpToVm vm fixture "/usr/local/bin/salmon-arm64-build"
    _ <- ok vm "podman" "apt-get update -q && DEBIAN_FRONTEND=noninteractive apt-get install -y -q podman && systemctl start dbus.socket" -- crun asks systemd for cgroups over it
    _ <- ok vm "the directive" "salmon-arm64-build config emulation > /root/emulation.json"
    _ <- ok vm "the image" ("podman pull -q --platform linux/arm64 " <> image)
    entries vm >>= (@?= [])
    container vm >>= assertEqual "arm64 containers do not run yet" Nothing

    pass vm "up" >>= said "Registered"
    entries vm >>= (@?= [ours])
    kernels <- ok vm "the entry" ("cat " <> misc <> ours)
    assertEqual ("the kernel's entry:\n" <> kernels) (Emulation.wantedEntry Emulation.debianEmulator) (Emulation.parseEntry (Text.pack kernels))
    container vm >>= (@?= Just "aarch64")

    -- satisfied: nothing is registered again
    again <- pass vm "up"
    assertBool ("a second run up registered:\n" <> again) (not ("Registered" `isInfixOf` again))

    -- what boot does with the binfmt.d file
    _ <- ok vm "systemd-binfmt" "systemctl restart systemd-binfmt"
    entries vm >>= (@?= [ours])
    container vm >>= (@?= Just "aarch64")

    -- the registration goes away behind salmon's back
    _ <- ok vm "removing the entry" ("echo -1 > " <> misc <> ours)
    container vm >>= (@?= Nothing)
    pass vm "up" >>= said "Registered"
    container vm >>= (@?= Just "aarch64")

    pass vm "down" >>= said "Unregistered"
    entries vm >>= (@?= [])
    container vm >>= (@?= Nothing)
    _ <- ok vm "the file is gone, the emulator stays" ("test ! -e " <> Emulation.binfmtConf Emulation.hostBinfmt <> " && test -x /usr/bin/qemu-aarch64")

    -- someone else's registration: used, and left alone
    let line = Text.unpack (Text.replace (Text.pack ours) "someone-else" (Emulation.registrationLine Emulation.debianEmulator))
    _ <- ok vm "another's entry" ("printf %s " <> quoteForRemoteShell line <> " > " <> misc <> "register")
    up <- pass vm "up"
    assertBool ("run up registered beside another's:\n" <> up) (not ("Registered" `isInfixOf` up))
    entries vm >>= (@?= ["someone-else"])
    _ <- pass vm "down"
    entries vm >>= (@?= ["someone-else"])
    container vm >>= (@?= Just "aarch64")
  where
    misc = Emulation.binfmtDir Emulation.hostBinfmt <> "/"
    ours = Text.unpack Emulation.registrationName
    image = Text.unpack Build.arm64Base
    said what out = assertBool ("no " <> what <> " in:\n" <> out) (what `isInfixOf` out)
    pass vm verb = ok vm ("run " <> verb) ("salmon-arm64-build run " <> verb <> " < /root/emulation.json 2>&1")
    -- Debian's python registers its own, for .pyc files
    entries vm = filter (`notElem` ["register", "status"]) . filter (not . ("python" `isPrefixOf`)) . lines <$> ok vm "the entries" ("ls " <> misc)

    -- what `uname -m` says in an arm64 container, if one runs
    container :: VmAccess -> IO (Maybe String)
    container vm = do
        (code, out, err) <- sh vm ("podman run --rm --platform linux/arm64 " <> image <> " uname -m")
        case code of
            ExitSuccess -> pure (Just (concat (lines out)))
            _ -> do
                assertBool ("it failed for another reason: " <> err) ("format error" `isInfixOf` err)
                pure Nothing

ok :: VmAccess -> String -> String -> IO String
ok vm what s = do
    (code, out, err) <- sh vm s
    unless (code == ExitSuccess) $ assertFailure (what <> ": " <> show code <> "\n" <> out <> err)
    pure out

sh :: VmAccess -> String -> IO (ExitCode, String, String)
sh vm s = sshToVm vm ["timeout", "900", "sh", "-c", quoteForRemoteShell s]
