{- | Building a Layer 3 guest tree (a "Salmon.Builtin.Nodes.Debian.Debootstrap"
'Salmon.Builtin.Nodes.Debian.Debootstrap.RootTree') without root.

Two steps, each a node:

1. 'buildInUserNamespace' runs an existing builder (any of the rootfs
   fixtures, which run 'Salmon.Builtin.Nodes.Debian.Debootstrap.rootTree',
   'Salmon.Builtin.Nodes.Debian.Debootstrap.ensureVm9pBoot' and @chroot@
   steps as if they were root) inside @podman unshare@, plus a private
   mount and pid namespace (@unshare --mount --pid --fork --mount-proc@):
   root of a user namespace is enough for @debootstrap@, @chroot@ and the
   bind mounts around @update-initramfs@. Not for @mknod@: so before the
   builder runs, 'deviceBindScript' bind-mounts the host's @null@, @zero@,
   @full@, @random@, @urandom@ and @tty@ onto files of those names in the
   tree's @\/dev@, as debootstrap's own @setup_devices_bind@ would (see
   there for why debootstrap does not do it itself here). @podman@ is the door because on hosts that restrict
   unprivileged user namespaces to profiled binaries (Ubuntu's
   @kernel.apparmor_restrict_unprivileged_userns=1@) a bare @unshare --user@
   is refused, and @podman@ is a binary the Layer 2 tier already needs.

2. What that leaves is right except for its owners: the namespace maps its
   uid @0@ to the invoking user and @1..65536@ to that user's subordinate
   ids (@\/etc\/subuid@), so a file the guest's @root@ should own is owned on
   the host by the user, and one of @postgres@'s by @100000+n@. The guest
   sees host ids (the tier's 9p export is @security_model=passthrough@), so
   that tree does not boot into anything usable. 'reclaimOwnership' boots
   the tree once, with no network, @init=@ a short Perl script that walks
   the root and maps every owner back through the namespace's own map
   (@\/proc\/self\/uid_map@, read through @podman unshare@), restores the
   set-id bits a @chown@ clears, deletes itself and powers off. The 9p
   server doing those @chown@s is qemu, with the capabilities the tier
   already grants it once (@cap_chown@, @cap_fowner@, @cap_dac_override@,
   see @salmon-qemu-host-setup-fixture@) — no new privilege. The result is
   the tree a @sudo@ build makes, numerically: the harness boots it as it
   boots any other.

'releaseOwnership' is the inverse (guest ids back to namespace ids), for
a tree that is to be removed without root: after it, @podman unshare rm -rf
TREE@ deletes it.

The script is written to the tree's own @\/tmp@ (mode 1777, so the
invoking user can write there whichever way the tree is owned) and its path
is the kernel's @init=@.

What is not carried over: file capabilities (@security.capability@) set
during the build are dropped by the @chown@ (a @setcap@ in a user namespace
writes a namespaced one anyway); none of the Layer 3 trees relies on one, as
the guests' commands run as @root@. Device nodes are not made (@debootstrap@
cannot @mknod@ there); the six files 'deviceBindScript' binds over stay
in the tree as empty regular files, which the guests never see: they mount
@devtmpfs@ on @\/dev@ at boot.
-}
module Salmon.Builtin.Nodes.Debian.RootlessTree (
    Report (..),
    IdRange (..),
    Direction (..),
    TreeOwnership (..),
    parseIdMap,
    translations,
    guestScriptPath,
    guestScript,
    reclaimQemuArgs,
    finishedLine,
    treeOwnership,
    userNamespaceCommand,
    boundDevices,
    deviceBindScript,
    withDevices,
    buildInUserNamespace,
    reclaimOwnership,
    releaseOwnership,
) where

import Control.Exception (IOException, throwIO, try)
import Control.Monad (unless, when)
import qualified Data.ByteString.Char8 as C8
import Data.List (find, intercalate, isPrefixOf)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import System.Directory (doesDirectoryExist, doesFileExist, removeFile)
import System.FilePath ((</>))
import System.Posix.Files (fileAccess, fileOwner, getSymbolicLinkStatus, setFileMode)
import System.Posix.User (getRealUserID)
import System.Process.ListLike (proc)
import Text.Read (readMaybe)

import Salmon.Actions.UpDown (CheckResult (..))
import Salmon.Builtin.Extension
import Salmon.Builtin.Nodes.Binary (Binary, Command (..), withBinaryWith)
import qualified Salmon.Builtin.Nodes.Binary as Binary
import qualified Salmon.Builtin.Nodes.Qemu as Qemu
import Salmon.Op.Ref
import Salmon.Op.Track
import Salmon.Reporter

-------------------------------------------------------------------------------
data Report
    = RunBuilder !Binary.Report
    | ReadIdMap !Binary.Report
    | RunOwnershipBoot !Binary.Report
    | OwnershipBootSaid !FilePath !Text
    deriving (Show)

{- | One line of @\/proc\/PID\/uid_map@ (or @gid_map@): ids
@inside .. inside+count-1@ of the namespace are ids
@outside .. outside+count-1@ of the host.
-}
data IdRange = IdRange {idInside :: !Int, idOutside :: !Int, idCount :: !Int}
    deriving (Eq, Show)

parseIdMap :: Text -> Either Text [IdRange]
parseIdMap txt =
    case traverse parseLine (filter (not . Text.null . Text.strip) (Text.lines txt)) of
        Right [] -> Left "empty id map"
        other -> other
  where
    parseLine l = case traverse (readMaybe . Text.unpack) (Text.words l) of
        Just [i, o, n] | i >= 0 && o >= 0 && n > 0 -> Right (IdRange i o n)
        _ -> Left ("not an id map line: " <> l)

-- | Which way 'guestScript' maps owners.
data Direction
    = -- | host ids of a namespace-built tree to the ids its guest should see
      Reclaim
    | -- | the inverse, so that the namespace owns the tree again
      Release
    deriving (Eq, Show)

{- | @(from, to, count)@: an id in @from .. from+count-1@ becomes
@to + (id - from)@; ids in no range are left as they are (and counted).
-}
translations :: Direction -> [IdRange] -> [(Int, Int, Int)]
translations Reclaim = map (\r -> (r.idOutside, r.idInside, r.idCount))
translations Release = map (\r -> (r.idInside, r.idOutside, r.idCount))

-- | Where the script lives, from the guest's root: see the module header.
guestScriptPath :: FilePath
guestScriptPath = "/tmp/salmon-rootless-ownership"

-- | The line the script prints once every file was visited.
finishedLine :: Text
finishedLine = "salmon-rootless-ownership: done"

{- | The guest's @init@: detaches every mount but the root (so the tree's
own @\/dev@, @\/proc@, @\/sys@ and @\/run@ are seen, not what the
initramfs moved onto them), walks @\/@ (one filesystem, each inode once, so
a hard link is not mapped twice), @lchown@s every entry through the
translations, puts back the set-id bits @chown@ clears on a regular file,
removes itself, syncs and powers off. On any error it says so and powers off
all the same; the host reads which from the console.

Only @perl-base@ (Essential in Debian, so in every tree) is used: @POSIX@
for @lchown@, raw @syscall@s (x86_64 numbers) for @umount2@, @sync@ and @reboot@.
-}
guestScript :: Direction -> [IdRange] -> [IdRange] -> String
guestScript direction uids gids =
    unlines
        [ "#!/usr/bin/perl"
        , "# written by salmon (Salmon.Builtin.Nodes.Debian.RootlessTree), " <> show direction <> "; removes itself"
        , "use strict;"
        , "use warnings;"
        , "use POSIX ();"
        , "use Fcntl qw(S_ISDIR S_ISREG S_ISLNK);"
        , "$| = 1;"
        , "my @uids = (" <> ranges (translations direction uids) <> ");"
        , "my @gids = (" <> ranges (translations direction gids) <> ");"
        , "sub tr_id { my ($id, $map) = @_; for my $r (@$map) { my ($from, $to, $n) = @$r; return $to + ($id - $from) if $id >= $from && $id < $from + $n; } return undef; }"
        , "# the initramfs moved /dev, /proc, /sys and /run onto the root; the"
        , "# directories under them are the tree's own and are mapped too"
        , "my @mounts;"
        , "if (open(my $mf, '<', '/proc/self/mounts')) { while (<$mf>) { my @f = split; push @mounts, $f[1] if $f[1] ne '/'; } close($mf); }"
        , "for my $m (sort { length($b) <=> length($a) } @mounts) { syscall(166, $m, 2); }"
        , "my ($rootdev) = lstat('/');"
        , "my (%seen, $files, $unmapped);"
        , "$files = 0; $unmapped = 0;"
        , "sub visit {"
        , "  my ($p) = @_;"
        , "  my @st = lstat($p) or die \"lstat $p: $!\\n\";"
        , "  return if $st[0] != $rootdev;"
        , "  my ($dev, $ino, $mode, $nlink, $uid, $gid) = @st[0, 1, 2, 3, 4, 5];"
        , "  my $first = !$seen{\"$dev:$ino\"}++;"
        , "  if ($first) {"
        , "    my $u = tr_id($uid, \\@uids); my $g = tr_id($gid, \\@gids);"
        , "    $unmapped++ unless defined $u && defined $g;"
        , "    $u = $uid unless defined $u; $g = $gid unless defined $g;"
        , "    if ($u != $uid || $g != $gid) {"
        , "      POSIX::lchown($u, $g, $p) or die \"lchown $p: $!\\n\";"
        , "      if (S_ISREG($mode) && ($mode & 06000)) { chmod($mode & 07777, $p) or die \"chmod $p: $!\\n\"; }"
        , "    }"
        , "    $files++;"
        , "  }"
        , "  if (S_ISDIR($mode) && !S_ISLNK($mode)) {"
        , "    opendir(my $dh, $p) or die \"opendir $p: $!\\n\";"
        , "    my @es = grep { $_ ne '.' && $_ ne '..' } readdir($dh);"
        , "    closedir($dh);"
        , "    for my $e (@es) { visit($p eq '/' ? \"/$e\" : \"$p/$e\"); }"
        , "  }"
        , "}"
        , "my $ok = eval { visit('/'); 1 };"
        , "unlink('" <> guestScriptPath <> "');"
        , "if ($ok) { print \"" <> Text.unpack finishedLine <> " files=$files unmapped=$unmapped\\n\"; }"
        , "else { print \"salmon-rootless-ownership: failed: $@\"; }"
        , "syscall(162);"
        , "syscall(169, 0xfee1dead, 672274793, 0x4321fedc, 0);"
        , "sleep 60;"
        ]
  where
    ranges = intercalate ", " . map (\(f, t, n) -> "[" <> show f <> ", " <> show t <> ", " <> show n <> "]")

{- | qemu's arguments for the ownership boot: the tier's 9p root and kernel
command line ('Qemu.kernelCmdlineWith'), @init=@ the script, no network and
no devices but the console on stdio. @-no-reboot@ and @panic=-1@: a guest
that dies instead of powering off ends qemu rather than looping.
-}
reclaimQemuArgs :: Bool -> FilePath -> FilePath -> FilePath -> [Text]
reclaimQemuArgs kvm tree kernel initrd =
    mconcat
        [ ["-name", "salmon-rootless-ownership", "-m", "512", "-smp", "1"]
        , ["-nodefaults", "-display", "none", "-no-reboot", "-serial", "stdio"]
        ,
            [ "-fsdev"
            , "local,id=root,path=" <> Text.pack tree <> ",security_model=passthrough"
            , "-device"
            , "virtio-9p-pci,fsdev=root,mount_tag=vroot"
            ]
        ,
            [ "-kernel"
            , Text.pack kernel
            , "-initrd"
            , Text.pack initrd
            , "-append"
            , Qemu.kernelCmdlineWith ["init=" <> Text.pack guestScriptPath, "panic=-1"]
            ]
        , if kvm then ["-enable-kvm", "-cpu", "host"] else []
        ]

-------------------------------------------------------------------------------

-- | Who owns a tree's root directory, as far as these nodes care.
data TreeOwnership
    = Absent
    | -- | owned by the invoking user: namespace-built, not reclaimed (or released)
      InNamespace
    | -- | owned by @root@: reclaimed, or built by @sudo@
      ByRoot
    | Foreign !Int
    deriving (Eq, Show)

treeOwnership :: FilePath -> IO TreeOwnership
treeOwnership tree = do
    exists <- doesDirectoryExist tree
    if not exists
        then pure Absent
        else do
            me <- getRealUserID
            owner <- fileOwner <$> getSymbolicLinkStatus tree
            pure $
                if owner == 0
                    then ByRoot
                    else
                        if owner == me
                            then InNamespace
                            else Foreign (fromIntegral owner)

-- | @podman unshare unshare --mount --pid --fork --mount-proc -- ARGV@.
userNamespaceCommand :: Command "podman" [String]
userNamespaceCommand = Command $ \argv ->
    proc "podman" (["unshare", "unshare", "--mount", "--pid", "--fork", "--mount-proc", "--"] <> argv)

{- | The device nodes every rootless build gets in its tree's @\/dev@: the ones
debootstrap's @setup_devices_bind@ binds that are character devices (its
@pts@, @shm@ and @ptmx@ it handles itself, as a directory and a symlink).
-}
boundDevices :: [String]
boundDevices = ["null", "zero", "full", "random", "urandom", "tty"]

{- | Run by @sh -c SCRIPT salmon-rootless-devices TREE BUILDER...@ inside the
namespace: makes @TREE\/dev@, an empty file for each of 'boundDevices'
that is missing, bind-mounts the host's device over each, then @exec@s the
builder. The binds are in the namespace's own mount namespace, so they end
with the builder.

Why: inside a user namespace @mknod@ is refused, and debootstrap does not
notice. Its @setup_devices_simple@ returns success (its last command is an
@ln@), then its check @: >\"$TARGET\/dev\/null\"@ /creates/ @dev\/null@ as a
regular file owned by root, mode 644, so its @setup_devices_bind@ fallback
never runs. Root's writes to that file succeed; a maintainer script that
writes @\/dev\/null@ as another user fails. Postgres's postinst, whose
@initdb@ runs as @postgres@, then configures the package with no cluster
(found by "SreBox.PostgresVmRootfs"). With the host's devices already in
place, @mknod_if_needed@ sees them and makes nothing, the check passes, and
every postinst of every rootless build writes a real @\/dev\/null@.
-}
deviceBindScript :: String
deviceBindScript =
    unlines
        [ "set -e"
        , "tree=$1; shift"
        , "mkdir -p \"$tree/dev\""
        , "for d in " <> unwords boundDevices <> "; do"
        , "  [ -e \"$tree/dev/$d\" ] || : > \"$tree/dev/$d\""
        , "  mount --bind \"/dev/$d\" \"$tree/dev/$d\""
        , "done"
        , "exec \"$@\""
        ]

-- | The builder's argv wrapped in 'deviceBindScript' for this tree.
withDevices :: FilePath -> [String] -> [String]
withDevices tree argv = ["sh", "-c", deviceBindScript, "salmon-rootless-devices", tree] <> argv

{- | Runs a builder as root of a user namespace (see the module header),
streaming its output, with the host's devices bound into the tree
('deviceBindScript'). Skipped once the tree is owned by root, since a
namespace root can no longer write a reclaimed tree: release it first
('releaseOwnership') to rebuild in place.
-}
buildInUserNamespace :: Reporter Report -> Track' (Binary "podman") -> FilePath -> [String] -> Op
buildInUserNamespace r podman tree argv =
    withBinaryWith Binary.streamed podman userNamespaceCommand (withDevices tree argv) $ \run ->
        op "rootless-tree-build" nodeps $ \actions ->
            actions
                { help = Text.pack ("builds " <> tree <> " as root of a user namespace")
                , notes = [Text.pack ("builder: " <> unwords argv)]
                , ref = mkRef "rootless-tree-build" tree
                , check = do
                    o <- treeOwnership tree
                    pure $ case o of
                        ByRoot -> Success
                        _ -> Failure "not built and reclaimed yet"
                , up = run (contramap RunBuilder r)
                }

{- | Maps a namespace-built tree's owners to the guest's (see the module
header). Refuses a tree it cannot have built: one owned by somebody else.
-}
reclaimOwnership :: Reporter Report -> Track' (Binary "podman") -> Track' (Binary "qemu-system-x86_64") -> FilePath -> Op
reclaimOwnership = ownershipBoot Reclaim

-- | The inverse of 'reclaimOwnership', for removing or rebuilding a tree without root.
releaseOwnership :: Reporter Report -> Track' (Binary "podman") -> Track' (Binary "qemu-system-x86_64") -> FilePath -> Op
releaseOwnership = ownershipBoot Release

ownershipBoot :: Direction -> Reporter Report -> Track' (Binary "podman") -> Track' (Binary "qemu-system-x86_64") -> FilePath -> Op
ownershipBoot direction r podman qemu tree =
    op (Text.pack name) (deps [justInstall' podman, justInstall' qemu]) $ \actions ->
        actions
            { help = Text.pack (verb <> " the owners of " <> tree <> " by booting it once")
            , notes = ["uses qemu's own cap_chown/cap_fowner/cap_dac_override over the 9p passthrough export"]
            , ref = mkRef (Text.pack name) tree
            , check = do
                o <- treeOwnership tree
                pure $
                    if o == done
                        then Success
                        else Failure (Text.pack ("owned " <> show o))
            , up = apply
            }
  where
    justInstall' :: Track' (Binary x) -> Op
    justInstall' = Binary.justInstall
    name = case direction of
        Reclaim -> "rootless-tree-reclaim"
        Release -> "rootless-tree-release"
    verb = case direction of
        Reclaim -> "reclaims"
        Release -> "releases"
    (before, done) = case direction of
        Reclaim -> (InNamespace, ByRoot)
        Release -> (ByRoot, InNamespace)
    apply = do
        o <- treeOwnership tree
        unless (o == before) $
            throwIO (userError (name <> ": " <> tree <> " is " <> show o <> ", expected " <> show before))
        uids <- readIdMap "/proc/self/uid_map"
        gids <- readIdMap "/proc/self/gid_map"
        let script = tree </> dropWhile (== '/') guestScriptPath
        writeFile script (guestScript direction uids gids)
        setFileMode script 0o755
        (kernel, initrd) <- Qemu.resolveKernelInitrd tree
        kvm <- kvmUsable
        out <-
            Binary.untrackedExecOutput qemuCommand (reclaimQemuArgs kvm tree kernel initrd) "" (contramap RunOwnershipBoot r)
        let said = filter ("salmon-rootless-ownership:" `isPrefixOf`) (lines (stripCR (C8.unpack out)))
        mapM_ (runReporter r . OwnershipBootSaid tree . Text.pack) said
        case find ((Text.unpack finishedLine `isPrefixOf`)) said of
            Nothing -> do
                leftover <- doesFileExist script
                when leftover (removeFile script)
                throwIO (userError (name <> ": the guest did not finish: " <> show said))
            Just _ -> pure ()
        after <- treeOwnership tree
        unless (after == done) $
            throwIO (userError (name <> ": the guest finished but " <> tree <> " is " <> show after))
    readIdMap :: FilePath -> IO [IdRange]
    readIdMap path = do
        out <- Binary.untrackedExecOutput catInNamespace path "" (contramap ReadIdMap r)
        either (throwIO . userError . Text.unpack) pure (parseIdMap (Text.decodeUtf8 out))
    stripCR = filter (/= '\r')

-- | Whether @\/dev\/kvm@ opens read-write here; TCG otherwise (slow, but it boots).
kvmUsable :: IO Bool
kvmUsable = either (const False) id <$> (try (fileAccess "/dev/kvm" True True False) :: IO (Either IOException Bool))

catInNamespace :: Command "podman" FilePath
catInNamespace = Command $ \path -> proc "podman" ["unshare", "cat", path]

qemuCommand :: Command "qemu-system-x86_64" [Text]
qemuCommand = Command $ \args -> proc "qemu-system-x86_64" (map Text.unpack args)
