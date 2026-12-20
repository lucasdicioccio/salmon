{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}

{- | The guest half of "Test.WireGuardMeshVmsSpec": "SreBox.WireGuardMesh" run
on a real machine, and the rootfs that machine boots from.

The Layer 3 guests have no salmon on them, so the spec copies this binary
over (as "Test.PostgresVms" does the replication fixture) and drives it over
ssh. Four modes:

> salmon-wireguard-mesh-fixture rootfs USER PATH   # on the host, as root
> salmon-wireguard-mesh-fixture pubkey KEYPATH     # on a guest
> salmon-wireguard-mesh-fixture up HOSTSPEC.json   # on a guest
> salmon-wireguard-mesh-fixture down HOSTSPEC.json # on a guest

@pubkey@ is @WG.privateKey@ then @WG.publicKey@ (the private key is made on
the guest and stays there, mode 0600), and prints the public half: the one
thing the spec carries back to the host, to put in the seed. @up@ and @down@
decode a 'HostSpec' (what 'genHost' made on the host) and run 'hostOp' on it
with @run up@'s and @run down@'s drivers; the exit code says whether the pass
succeeded.

@rootfs@ builds a guest tree the way @salmon-qemu-smoke-rootfs-fixture@
builds the smoke one: 'Debootstrap.rootTree' with
'Debootstrap.vmEssentials' plus the tools 'hostOp' calls (@wg@, @nft@, @ip@,
@sysctl@) and @ping@, then 'Debootstrap.ensureVm9pBoot', then @etc\/ssh@
handed to the unprivileged user who runs the tests. The tools are baked in
because the test bridge has no route out of a guest. It needs root:

> sudo $(cabal list-bin salmon-wireguard-mesh-fixture) rootfs "$USER" /var/lib/salmon-test-vms/wg-left/root
> sudo $(cabal list-bin salmon-wireguard-mesh-fixture) rootfs "$USER" /var/lib/salmon-test-vms/wg-right/root

Without root, under @podman unshare@ (see "Salmon.Builtin.Nodes.Debian.RootlessTree"),
with the specs pointed at the trees by @SALMON_TEST_VMS_ROOT@:

> R=$HOME/salmon-test-vms; mkdir -p $R/wg-left
> $(cabal list-bin salmon-qemu-rootless-rootfs) build $R/wg-left/root -- $(cabal list-bin salmon-wireguard-mesh-fixture) rootfs "$USER" $R/wg-left/root

Idempotent the same way as the smoke fixture: a tree already there is left
as it is, however it was made.
-}
module Main (main) where

import Control.Monad (unless, when)
import Control.Monad.Identity (runIdentity)
import qualified Data.Aeson as Aeson
import qualified Data.ByteString.Lazy as LByteString
import qualified Data.Text as Text
import System.Directory (doesFileExist)
import System.Environment (getArgs)
import System.Exit (die, exitFailure)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)

import Salmon.Actions.UpDown (downTree, upTree)
import Salmon.Builtin.Extension
import qualified Salmon.Builtin.Nodes.Binary as Binary
import qualified Salmon.Builtin.Nodes.Debian.Debootstrap as Debootstrap
import qualified Salmon.Builtin.Nodes.Debian.OS as Debian
import Salmon.Builtin.Nodes.Debian.Package (Package (..), packagesKept)
import qualified Salmon.Builtin.Nodes.User as User
import qualified Salmon.Builtin.Nodes.WireGuard as WG
import Salmon.Op.OpGraph (inject)
import Salmon.Op.Track (Track (..))
import Salmon.Reporter (reportPrint)

import SreBox.WireGuardMesh (Binaries (..), HostSpec, hostOp)

-- | What a guest needs besides a kernel and sshd.
guestPackages :: Debootstrap.Includes
guestPackages =
    Debootstrap.vmEssentials
        <> [ Package "wireguard-tools"
           , Package "nftables"
           , Package "iproute2"
           , Package "procps"
           , Package "iputils-ping"
           ]

guestRootfs :: User.Owner -> FilePath -> Op
guestRootfs owner rootfs = packagesKept $
    handOver `inject` (named `inject` bootable)
  where
    tree = Debootstrap.RootTree Debootstrap.Stable rootfs guestPackages
    bootable =
        Debootstrap.ensureVm9pBoot reportPrint (ignoreTrack :: Track' (Binary.Binary "bash")) tree
            `inject` Debootstrap.rootTree reportPrint (ignoreTrack :: Track' (Binary.Binary "debootstrap")) tree
    handOver = User.chown reportPrint Debian.chown True owner (rootfs </> "etc/ssh")
    -- wg-left, wg-right: named after its directory, not after the build host
    named = Debootstrap.hostname rootfs (Debootstrap.hostnameForTree "wg" rootfs)

-- | The binaries are in the rootfs: nothing installs them.
bins :: Binaries
bins = Binaries ignoreTrack ignoreTrack ignoreTrack ignoreTrack

publicKeyOp :: FilePath -> Op
publicKeyOp key = WG.publicKey ignoreTrack (Track (WG.privateKey ignoreTrack)) key (key <> ".pub")

main :: IO ()
main = do
    args <- getArgs
    case args of
        ["rootfs", user, rootfs] -> do
            existing <- doesFileExist (rootfs </> "etc/issue")
            when existing $
                hPutStrLn stderr ("note: a tree already exists at " <> rootfs <> " and is left as it is")
            let owner = User.Owner (User.User (Text.pack user)) (User.Group (Text.pack user))
            pass (upTree reportPrint (pure . runIdentity) (guestRootfs owner rootfs))
        ["pubkey", key] -> do
            pass (upTree reportPrint (pure . runIdentity) (publicKeyOp key))
            -- the public half only; the private one is never read here
            putStr =<< readFile (key <> ".pub")
        ["up", spec] -> withSpec spec (upTree reportPrint (pure . runIdentity) . hostOp reportPrint bins)
        ["down", spec] -> withSpec spec (downTree reportPrint (pure . runIdentity) . hostOp reportPrint bins)
        _ -> die "usage: salmon-wireguard-mesh-fixture (rootfs USER PATH | pubkey KEYPATH | up HOSTSPEC.json | down HOSTSPEC.json)"
  where
    pass act = act >>= \ok -> unless ok exitFailure
    withSpec :: FilePath -> (HostSpec -> IO Bool) -> IO ()
    withSpec path act = do
        decoded <- Aeson.eitherDecode <$> LByteString.readFile path
        case decoded of
            Left err -> die ("not a host spec: " <> path <> ": " <> err)
            Right h -> pass (act h)
