{- | Builds a Layer 3 guest tree without root, with any of the rootfs
builders (see "Salmon.Builtin.Nodes.Debian.RootlessTree" for how):

> salmon-qemu-rootless-rootfs build TREE -- BUILDER ARGS...
> salmon-qemu-rootless-rootfs release TREE

@build@ runs @BUILDER ARGS...@ as root of a user namespace (it must build
@TREE@, e.g. @salmon-wireguard-mesh-fixture rootfs "$USER" TREE@), then
boots @TREE@ once to give its files the owners a @sudo@ build gives them.
@release@ undoes the second step, after which @podman unshare rm -rf TREE@
removes the tree, or @build@ can run again on it.

Needs @podman@ (rootless) and the qemu capabilities of the tier's one-time
host setup (@salmon-qemu-host-setup-fixture@); no root. With
@SALMON_TEST_VMS_ROOT=DIR@ the specs look for their trees under @DIR@
(@DIR\/wg-left\/root@, ...) instead of @\/var\/lib\/salmon-test-vms@:

> R=$HOME/salmon-test-vms
> mkdir -p $R/wg-left
> salmon-qemu-rootless-rootfs build $R/wg-left/root -- $(cabal list-bin salmon-wireguard-mesh-fixture) rootfs "$USER" $R/wg-left/root

Idempotent: a tree that is already reclaimed is left as it is.

Both hold the tree's lock ("Salmon.Builtin.Nodes.Debian.TreeLock") from start
to end, the one the Layer 3 harness holds while a guest booted from it is up:
a build waits for a test run on that tree to finish, and the reverse. A
@sudo@ build of a builder run directly takes no lock.
-}
module Main (main) where

import Control.Monad (unless)
import Control.Monad.Identity (runIdentity)
import System.Directory (makeAbsolute)
import System.Environment (getArgs)
import System.Exit (die, exitFailure)
import System.IO (hPutStrLn, stderr)

import Salmon.Actions.UpDown (upTree)
import Salmon.Builtin.Extension
import qualified Salmon.Builtin.Nodes.Binary as Binary
import qualified Salmon.Builtin.Nodes.Debian.RootlessTree as RootlessTree
import qualified Salmon.Builtin.Nodes.Debian.TreeLock as TreeLock
import Salmon.Op.OpGraph (inject)
import Salmon.Reporter (reportPrint)

podmanTrack :: Track' (Binary.Binary "podman")
podmanTrack = ignoreTrack

qemuTrack :: Track' (Binary.Binary "qemu-system-x86_64")
qemuTrack = ignoreTrack

main :: IO ()
main = do
    args <- getArgs
    case args of
        ("build" : tree : "--" : builder@(_ : _)) -> do
            t <- makeAbsolute tree
            run t $
                RootlessTree.reclaimOwnership reportPrint podmanTrack qemuTrack t
                    `inject` RootlessTree.buildInUserNamespace reportPrint podmanTrack t builder
        ["release", tree] -> do
            t <- makeAbsolute tree
            run t (RootlessTree.releaseOwnership reportPrint podmanTrack qemuTrack t)
        _ ->
            die . unlines $
                [ "usage: salmon-qemu-rootless-rootfs build TREE -- BUILDER ARGS..."
                , "       salmon-qemu-rootless-rootfs release TREE"
                ]
  where
    -- the tree's lock (the one the Layer 3 harness takes to boot it) for the
    -- whole build or release, so no test run boots a tree being rebuilt
    run :: FilePath -> Op -> IO ()
    run t o = do
        ok <- TreeLock.withTreeLock (hPutStrLn stderr) t (upTree reportPrint (pure . runIdentity) o)
        unless ok exitFailure
