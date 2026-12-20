{-# LANGUAGE DataKinds #-}

{- | The rootfs "Test.InitBootVmSpec" boots with @init=\/sbin\/salmon-init@,
built by ops (@specs\/salmon-as-init.md@, Milestone 1; Testing 1-2).

Four nodes:

  * 'Debootstrap.rootTree' with a kernel and nothing else (no sshd: the
    guest's only way in is the serial console, and nothing would start
    sshd anyway, since there is no systemd);
  * 'Debootstrap.ensureVm9pBoot', so the stock initrd mounts the 9p root;
  * 'InitImage.assemble': the given @salmon-init@ binary at
    @\/sbin\/salmon-init@;
  * root's password emptied (@passwd -d root@ in the chroot), so the getty
    salmon-init keeps on @ttyS0@ leads to a shell for whoever types @root@.
    Acceptable for this tree only: the test boots it with no network device
    at all, and nothing but the test's serial socket can reach that getty.

It needs root (debootstrap, the bind mounts around @update-initramfs@,
@chroot@). Build @salmon-init@ first (static, so the guest needs no libc of
the host's):

> (cd rs && cargo build -p salmon-init --release --target x86_64-unknown-linux-musl)
> sudo $(cabal list-bin salmon-qemu-init-rootfs-fixture) rs/target/x86_64-unknown-linux-musl/release/salmon-init
> sudo $(cabal list-bin salmon-qemu-init-rootfs-fixture) BINARY /some/other/root

Idempotent: the debootstrap nodes skip a tree that is there; the placement
skips a binary that is already the same bytes and mode and replaces one that
is not, so rerunning after rebuilding @salmon-init@ updates just that file.
-}
module Main (main) where

import Control.Monad (unless, void)
import Control.Monad.Identity (runIdentity)
import qualified Data.Text as Text
import System.Directory (doesFileExist, makeAbsolute)
import System.Environment (getArgs)
import System.Exit (die, exitFailure)
import System.FilePath ((</>))
import System.Process (proc)

import Salmon.Actions.UpDown (CheckResult (..), upTree)
import Salmon.Builtin.Extension
import qualified Salmon.Builtin.Nodes.Binary as Binary
import qualified Salmon.Builtin.Nodes.Debian.Debootstrap as Debootstrap
import Salmon.Builtin.Nodes.Debian.Package (Package (..))
import qualified Salmon.Builtin.Nodes.InitImage as InitImage
import Salmon.Op.OpGraph (inject)
import Salmon.Op.Ref (mkRef)
import Salmon.Reporter (reportPrint)

-- | Where "Test.InitBootVmSpec" looks for it.
defaultInitRootfs :: FilePath
defaultInitRootfs = "/var/lib/salmon-test-vms/init/root"

initRootfs :: FilePath -> FilePath -> Op
initRootfs binary rootfs =
    noRootPassword rootfs `inject` InitImage.assemble reportPrint bootable (InitImage.initImage rootfs binary)
  where
    tree = Debootstrap.RootTree Debootstrap.Stable rootfs [Package "linux-image-amd64"]
    -- named after its directory, not after the build host (debootstrap copies its /etc/hostname)
    bootable =
        Debootstrap.hostname rootfs (Debootstrap.hostnameForTree "init" rootfs)
            `inject` ( Debootstrap.ensureVm9pBoot reportPrint bashTrack tree
                        `inject` Debootstrap.rootTree reportPrint debootstrapTrack tree
                     )

-- | @passwd -d root@ in the chroot; 'Success' once root's shadow entry has an empty password field.
noRootPassword :: FilePath -> Op
noRootPassword rootfs =
    op "test-image-root-without-password" nodeps $ \actions ->
        actions
            { help = Text.pack ("empties root's password in the test image " <> rootfs)
            , notes = ["test images only: the guest is booted with no network device"]
            , ref = mkRef "test-image-root-without-password" rootfs
            , check = do
                entries <- lines <$> readFile (rootfs </> "etc/shadow")
                pure $
                    if any (\l -> take 6 l == "root::") entries
                        then Success
                        else Failure "root has a password field"
            , up = void (Binary.execDetached (proc "chroot" [rootfs, "passwd", "-d", "root"]))
            }

bashTrack :: Track' (Binary.Binary "bash")
bashTrack = ignoreTrack

debootstrapTrack :: Track' (Binary.Binary "debootstrap")
debootstrapTrack = ignoreTrack

main :: IO ()
main = do
    args <- getArgs
    case args of
        [binary] -> build binary defaultInitRootfs
        [binary, rootfs] -> build binary rootfs
        _ -> die "usage: salmon-qemu-init-rootfs-fixture <salmon-init-binary> [rootfs-path]"
  where
    build binary0 rootfs = do
        binary <- makeAbsolute binary0
        present <- doesFileExist binary
        unless present $ die ("no salmon-init binary at " <> binary)
        ok <- upTree reportPrint (pure . runIdentity) (initRootfs binary rootfs)
        unless ok exitFailure
