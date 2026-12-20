module Salmon.Builtin.Nodes.Debian.Debootstrap where

import Salmon.Actions.UpDown (CheckResult (..), skipIfFileExists)
import Salmon.Builtin.Extension
import Salmon.Builtin.Nodes.Binary (Binary, Command (..), withBinary)
import qualified Salmon.Builtin.Nodes.Binary as Binary
import Salmon.Builtin.Nodes.Filesystem
import Salmon.Op.Ref
import Salmon.Op.Track
import Salmon.Reporter

import Control.Monad (void)
import Data.Char (isAsciiLower, isDigit)
import Data.List (isInfixOf)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.IO as Text

import System.Directory (doesFileExist)
import System.FilePath (splitDirectories, (</>))
import System.Process.ByteString (readCreateProcessWithExitCode)
import System.Process.ListLike (CreateProcess (..), proc)

import Salmon.Builtin.Nodes.Debian.Package (Package (..))

-------------------------------------------------------------------------------
data Report
    = RunDebootstrap !DebootstrapCommand !Binary.Report
    | RunEnsureVm9pBoot !Vm9pBootCommand !Binary.Report
    deriving (Show)

-------------------------------------------------------------------------------
data Suite
    = Stable
    | OldStable
    | Unstable
    | Testing
    deriving (Show)

type Includes =
    [Package]

{- | Packages a 'RootTree' needs beyond a bare chroot for it to be bootable
as a qemu guest and reachable once up: a kernel (so there's a
@\/boot\/vmlinuz-*@\/@initrd.img-*@ pair to hand qemu's @-kernel@\/@-initrd@
directly, skipping a bootloader entirely) and an SSH server (so a test
harness can reach in the same way "Salmon.Builtin.Nodes.Podman"-backed
tests @podman exec@ into a container). Debian's default debootstrap variant
already pulls in @systemd-sysv@ (so PID 1 reaches multi-user target) unless
@--variant=minbase@ was requested elsewhere — this list only adds what's
never on by default.

Merge into a caller's own 'Includes' with @<>@, e.g.:

> rootTree r boot (RootTree Stable "/var/lib/salmon-test-vms/foo/root" (vmEssentials <> [Package "curl"]))

A 'RootTree' meant to actually boot as a "Salmon.Builtin.Nodes.Qemu" guest
also needs 'ensureVm9pBoot' injected after 'rootTree' — this package list
alone gets you a kernel and sshd, not an initramfs that can find its own
root filesystem (see that function's haddock for why).
-}
vmEssentials :: Includes
vmEssentials =
    [ Package "linux-image-amd64"
    , Package "openssh-server"
    ]

{- | The smoke guest's packages (@salmon-qemu-smoke-rootfs-fixture@ and
@salmon-dev-host@'s smoke rootfs, the tree most Layer 3 specs boot):
'vmEssentials' and @openssl@, the command and its @\/etc\/ssl\/openssl.cnf@
(@libssl3@ alone ships neither; @openssl req@ refuses to run without the
configuration). "Test.CertClockVmSpec" runs the guest's own @openssl@.

A tree debootstrapped before @openssl@ was on this list does not get it:
'rootTree' skips a tree that is already there. Move it aside and rebuild.
-}
smokeGuestPackages :: Includes
smokeGuestPackages = vmEssentials <> [Package "openssl"]

data RootTree
    = RootTree
    { suite :: Suite
    , path :: FilePath
    , includes :: Includes
    }
    deriving (Show)

rootTree ::
    Reporter Report ->
    Track' (Binary "debootstrap") ->
    RootTree ->
    Op
rootTree r boot root =
    withBinary boot debootstrapCommand cmd $ \up ->
        op "debootstrap" (deps [rootdir]) $ \actions ->
            actions
                { help = Text.unwords ["debootstraps", Text.pack (show root.suite), "at", Text.pack root.path]
                , ref = mkRef "debootstrap" root.path
                , check = skipIfFileExists etcIssues
                , up = up r'
                }
  where
    r' = contramap (RunDebootstrap cmd) r
    cmd = MakeRoot root.includes root.suite root.path
    rootdir :: Op
    rootdir = dir (Directory root.path)
    etcIssues :: FilePath
    etcIssues = root.path </> "etc/issue"

data DebootstrapCommand
    = MakeRoot Includes Suite FilePath
    deriving (Show)

debootstrapCommand :: Command "debootstrap" DebootstrapCommand
debootstrapCommand = Command $ \cmd -> case cmd of
    (MakeRoot [] suite rootdir) ->
        proc
            "debootstrap"
            [ suiteName suite
            , rootdir
            ]
    (MakeRoot packages suite rootdir) ->
        proc
            "debootstrap"
            [ includearg packages
            , suiteName suite
            , rootdir
            ]
  where
    includearg xs =
        Text.unpack $
            "--include=" <> Text.intercalate "," (fmap pkgName xs)
    suiteName n =
        case n of
            Stable -> "stable"
            OldStable -> "oldstable"
            Unstable -> "unstable"
            Testing -> "testing"

-------------------------------------------------------------------------------

{- | Makes a 'vmEssentials'-equipped 'RootTree' actually able to boot as a
"Salmon.Builtin.Nodes.Qemu" guest: appends the 9p kernel modules
(@9p@\/@9pnet@\/@9pnet_virtio@\/@virtio@\/@virtio_pci@\/@virtio_ring@) to
@\/etc\/initramfs-tools\/modules@ and regenerates the initrd via a chroot
(hand-validated 2026-08-20, see @specs/qemu-test-vms-progress.md@).

Without this, the stock debootstrap initrd never even attempts a 9p mount
of its own root — @NET_9P@\/@NET_9P_VIRTIO@\/@9P_FS@ are modules, not
built into Debian's stock kernel, and nothing loads them, so
@initramfs-tools@'s @local_device_setup@ waits forever for a block device
that a 9p mount tag will never produce, then panics with @\/dev\/root does
not exist@.

Needs root (bind-mounts @\/proc@,@\/sys@,@\/dev@ into the chroot and
unmounts them after), or the root of a user namespace with its own mount
and pid namespaces: "Salmon.Builtin.Nodes.Debian.RootlessTree" runs it so. Idempotent: 'check' skips once
@\/etc\/initramfs-tools\/modules@ already mentions @9pnet_virtio@, so
rerunning after modules are already merged in only exits early rather than
running @update-initramfs@ (and its bind-mount dance) again.

Caller is expected to 'Salmon.Op.OpGraph.inject' this after the same
'RootTree''s 'rootTree', e.g.:

> ensureVm9pBoot r bash root \`inject\` rootTree r boot root
-}
ensureVm9pBoot :: Reporter Report -> Track' (Binary "bash") -> RootTree -> Op
ensureVm9pBoot r bash root =
    withBinary bash vm9pBootCommand cmd $ \up ->
        op "debootstrap-9p-boot" nodeps $ \actions ->
            actions
                { help = Text.unwords ["ensures", Text.pack root.path, "can boot its root filesystem over 9p"]
                , ref = mkRef "debootstrap-9p-boot" root.path
                , check = skipIf9pModulesConfigured root.path
                , up = up r'
                }
  where
    r' = contramap (RunEnsureVm9pBoot cmd) r
    cmd = EnsureVm9pBoot root.path

skipIf9pModulesConfigured :: FilePath -> IO CheckResult
skipIf9pModulesConfigured rootdir = do
    let modulesFile = rootdir </> "etc/initramfs-tools/modules"
    exists <- doesFileExist modulesFile
    if not exists
        then pure (Failure $ "no modules file under " <> Text.pack rootdir)
        else do
            contents <- readFile modulesFile
            pure $
                if "9pnet_virtio" `isInfixOf` contents
                    then Success
                    else Failure "9pnet_virtio not in the modules file"

newtype Vm9pBootCommand = EnsureVm9pBoot FilePath
    deriving (Show)

vm9pBootCommand :: Command "bash" Vm9pBootCommand
vm9pBootCommand = Command $ \(EnsureVm9pBoot rootdir) -> proc "bash" ["-c", ensureVm9pBootScript rootdir]

ensureVm9pBootScript :: FilePath -> String
ensureVm9pBootScript rootdir =
    unlines
        [ "set -e"
        , "root=" <> shellQuote rootdir
        , "modules=\"$root/etc/initramfs-tools/modules\""
        , "for m in 9p 9pnet 9pnet_virtio virtio virtio_pci virtio_ring; do"
        , "  grep -qxF \"$m\" \"$modules\" || echo \"$m\" >> \"$modules\""
        , "done"
        , -- a plain bind first, as root has always done it; under a user
          -- namespace (a rootless build, "Salmon.Builtin.Nodes.Debian.RootlessTree")
          -- that is refused for @/sys@ and @/dev@, whose submounts are locked
          -- there, and a recursive bind made a slave (so nothing unmounted
          -- under it reaches the host) is what is allowed
          "for d in proc sys dev; do mount --bind \"/$d\" \"$root/$d\" 2>/dev/null || { mount --rbind \"/$d\" \"$root/$d\" && mount --make-rslave \"$root/$d\"; }; done"
        , "chroot " <> shellQuote rootdir <> " update-initramfs -u -k all"
        , -- a locked submount can only leave with its parent: detach lazily
          "for d in dev sys proc; do umount -R \"$root/$d\" 2>/dev/null || umount -l \"$root/$d\"; done"
        ]

shellQuote :: FilePath -> String
shellQuote p = "'" <> concatMap (\c -> if c == '\'' then "'\\''" else [c]) p <> "'"

-------------------------------------------------------------------------------

{- | The tree's own hostname: @etc\/hostname@ says @name@ and @etc\/hosts@
maps @127.0.1.1@ to it (Debian's convention for a machine without a fixed
address), every other line of @etc\/hosts@ kept.

debootstrap copies the /build host's/ @\/etc\/hostname@ into the tree
(@setup_etc@), so without this every guest booted from it, and its journal,
is named after the machine that built it, and @sudo@ in the guest cannot
resolve its own name. A builder injects this after 'rootTree'.

'Success' once both files say so.
-}
hostname :: FilePath -> Text -> Op
hostname rootdir name =
    op "debootstrap-hostname" nodeps $ \actions ->
        actions
            { help = "names the tree " <> Text.pack rootdir <> " " <> name
            , ref = mkRef "debootstrap-hostname" rootdir
            , check = do
                current <- readOr "" hostnameFile
                hosts <- readOr "" hostsFile
                pure $
                    if Text.strip current == name && hostsWithName name (Text.lines hosts) == Text.lines hosts
                        then Success
                        else Failure ("the tree is named " <> Text.strip current)
            , up = do
                Text.writeFile hostnameFile (name <> "\n")
                hosts <- readOr "" hostsFile
                Text.writeFile hostsFile (Text.unlines (hostsWithName name (Text.lines hosts)))
            }
  where
    hostnameFile = rootdir </> "etc/hostname"
    hostsFile = rootdir </> "etc/hosts"
    readOr dflt f = do
        there <- doesFileExist f
        if there then Text.readFile f else pure dflt

{- | @etc\/hosts@'s lines with every @127.0.1.1@ line replaced by one naming
@name@ (added after the first line if there was none).
-}
hostsWithName :: Text -> [Text] -> [Text]
hostsWithName name ls
    | any isLoopback1 ls = dedupe (map (\l -> if isLoopback1 l then entry else l) ls)
    | otherwise = take 1 ls <> [entry] <> drop 1 ls
  where
    entry = "127.0.1.1\t" <> name
    isLoopback1 l = take 1 (Text.words l) == ["127.0.1.1"]
    -- several 127.0.1.1 lines become one
    dedupe xs = let (before, after) = break (== entry) xs in before <> take 1 after <> filter (/= entry) (drop 1 after)

{- | The hostname a builder gives the tree at @BASE\/NAME\/root@ (the layout
"Test.Harness".@vmRootfs@ uses): @NAME@, if it is a valid host name label
(lower-case letters, digits and @-@, at most 63, not starting or ending with
@-@); else the builder's own default.
-}
hostnameForTree :: Text -> FilePath -> Text
hostnameForTree dflt rootdir =
    case reverse (filter (not . null) (splitDirectories rootdir)) of
        ("root" : name : _) | validLabel (Text.pack name) -> Text.pack name
        _ -> dflt
  where
    validLabel l =
        not (Text.null l)
            && Text.length l <= 63
            && Text.all (\c -> isAsciiLower c || isDigit c || c == '-') l
            && Text.head l /= '-'
            && Text.last l /= '-'
