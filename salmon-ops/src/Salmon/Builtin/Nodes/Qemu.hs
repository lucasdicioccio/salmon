{-# LANGUAGE ScopedTypeVariables #-}

{- | Runs a qemu VM as a systemd unit — see @specs/qemu-test-vms.md@ (§2) for
the design this implements.

A VM's disk is (v1) a plain "Salmon.Builtin.Nodes.Debian.Debootstrap" chroot
directory, exported to the guest via qemu's @virtfs@ 9p passthrough rather
than a loop-mounted disk image (no @mkfs@\/loop-device step, and the guest's
files stay plain files on the host, trivially inspectable — see §3 of the
same spec for the tradeoffs). Booting skips a bootloader entirely: the
kernel\/initrd already unpacked into the chroot's own @\/boot@ by
'Salmon.Builtin.Nodes.Debian.Debootstrap.vmEssentials' are handed to qemu
directly via @-kernel@\/@-initrd@.

Two details below only became certain after actually booting one of these
(hand-validated 2026-08-20, see @specs/qemu-test-vms-progress.md@):

* The 9p @fsdev@ uses @security_model=passthrough@, not the more obvious
  @mapped@: qemu (and this whole tier) already runs as root on the host
  (see 'Qemu.setup's haddock below), so there's no need for @mapped@'s
  host-uid remapping — and @mapped@ actively breaks booting here, because
  it doesn't round-trip Debian's @\/bin -> usr\/bin@-style symlinks
  faithfully, which @run-init@ then sees as a symlink loop
  (@\/sbin\/init: Too many symbolic links encountered@).
* The 9p mount tag (and the kernel's @root=@) is @vroot@, not
  @\/dev\/root@: Debian's stock @initramfs-tools@ @\/scripts\/local@ only
  skips its udev block-device wait for a @ROOT@ that neither starts with
  @\/dev@ nor contains @=@ (see @local_device_setup@) — anything else, 9p
  mount tags included, it waits on forever since a 9p mount never produces
  a udev block device. A tag with no @\/dev@ prefix takes that fast path
  and hands the tag straight to @mount -t 9p@, which resolves it fine.

The kernel command line also always carries @net.ifnames=0 biosdevname=0@
(see 'kernelCmdline'): Debian's default predictable-naming udev rules
rename the single virtio-net device to something like @ens4@, not @eth0@,
which breaks a caller-supplied @ip=...:eth0:off@ kernel arg silently (VM
boots, network never comes up). Forcing classic naming keeps the "single
NIC, always @eth0@" assumption this whole tier's networking (fixed
@ip=@\/'Salmon.Builtin.Nodes.Debian.Debootstrap.ensureVm9pBoot') already
makes actually true.

Lifecycle (start\/stop) is delegated entirely to
"Salmon.Builtin.Nodes.Systemd" — a VM is just another systemd unit from the
host's point of view, exactly like 'Salmon.Builtin.Nodes.Nginx.setup' or
'Salmon.Builtin.Nodes.PgBouncer.setup' delegate to it, so 'up'\/'down' reuse
that module's process-supervision instead of this module inventing its own.

Stopping is graceful first: 'setup''s @down@ asks the guest for an ACPI
shutdown through the monitor socket (@system_powerdown@, see 'shutdown'),
waits up to 'defaultShutdownGrace' seconds for qemu to exit (a guest that
ignores ACPI, or is not running, is the fallback's case), and only then runs
the unit's @systemctl stop@, whose SIGTERM makes qemu quit immediately. A
qemu that exits by itself with status 0 is not restarted by the unit's
@Restart=on-failure@, so the two stops do not fight. See
@specs/qemu-test-vms.md@ §2.
-}
module Salmon.Builtin.Nodes.Qemu where

import Salmon.Builtin.Extension
import Salmon.Builtin.Nodes.Binary (Binary, justInstall)
import qualified Salmon.Builtin.Nodes.LinuxBridge as LinuxBridge
import qualified Salmon.Builtin.Nodes.Systemd as Systemd
import Salmon.Op.OpGraph (OpGraph (..), inject)
import Salmon.Op.Track
import Salmon.Reporter

import Control.Concurrent (threadDelay)
import Control.Exception (SomeException, bracket, throwIO, try)
import Control.Monad (filterM, void)
import qualified Data.ByteString as BS
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.List (isPrefixOf)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Network.Socket as Socket
import qualified Network.Socket.ByteString as SocketBS

import System.Directory (doesFileExist, listDirectory)
import System.FilePath ((</>))
import System.Timeout (timeout)

-------------------------------------------------------------------------------

type VmName = Text

-- | Absolute path to a qemu monitor unix socket (for out-of-band control; see the module haddock).
type MonitorSocket = FilePath

data VmConfig
    = VmConfig
    { vm_name :: VmName
    , vm_memory_mb :: Int
    , vm_smp :: Int
    , vm_rootfs :: FilePath
    -- ^ a 'Salmon.Builtin.Nodes.Debian.Debootstrap.RootTree' path, exported via 9p
    , vm_kernel :: FilePath
    , vm_initrd :: FilePath
    -- ^ resolve both with 'resolveKernelInitrd' before constructing a 'VmConfig' —
    -- see its haddock for why this can't happen inside the 'Op' itself
    , vm_extra_kernel_args :: [Text]
    , vm_tap :: LinuxBridge.Tap
    , vm_mac :: Text
    , vm_monitor_socket :: MonitorSocket
    , vm_enable_kvm :: Bool
    , vm_user :: Systemd.User
    , vm_group :: Systemd.Group
    , vm_working_dir :: FilePath
    , vm_systemd_scope :: Systemd.Scope
    , vm_unit_dir :: FilePath
    -- ^ @\/etc\/systemd\/system@ for 'Systemd.System' scope, or a
    -- caller-resolved @~\/.config\/systemd\/user@ for 'Systemd.User' scope
    -- (needs no root at all — see "Test.Harness".'Test.Harness.withVmAt',
    -- the only 'Systemd.User'-scope caller so far) — same "resolve before
    -- constructing" rule as 'resolveKernelInitrd' above.
    }

{- | Finds the single @vmlinuz-*@\/@initrd.img-*@ pair a
'Salmon.Builtin.Nodes.Debian.Debootstrap.vmEssentials'-equipped chroot's
@\/boot@ was left with, so a caller building a 'VmConfig' doesn't have to
know the exact kernel version string. This has to be an ordinary 'IO'
function run at seed\/'Salmon.Op.Configure.Configure'-generation time, not
something resolved inside the 'Op' itself: 'Salmon.Op.OpGraph.OpGraph'
values in this codebase are always built from already-concrete data — an
'Op' has no mechanism to hand a discovered path to a sibling node's
arguments mid-traversal, so this resolution has to happen before a
'VmConfig' is constructed at all.

Throws if @\/boot@ doesn't contain exactly one of each, which is what a
fresh, single-kernel debootstrap chroot should always have; ambiguity (an
upgraded/held-over old kernel) is a caller-visible error rather than a
silent "pick one."
-}
resolveKernelInitrd :: FilePath -> IO (FilePath, FilePath)
resolveKernelInitrd rootfs = do
    (,) <$> theOne "vmlinuz-" <*> theOne "initrd.img-"
  where
    bootDir = rootfs </> "boot"
    theOne prefix = do
        entries <- listDirectory bootDir
        let matches = filter (prefix `isPrefixOf`) entries
        files <- filterM (doesFileExist . (bootDir </>)) matches
        case files of
            [f] -> pure (bootDir </> f)
            [] -> throwIO (userError ("resolveKernelInitrd: no " <> prefix <> "* under " <> bootDir))
            fs -> throwIO (userError ("resolveKernelInitrd: ambiguous " <> prefix <> "* under " <> bootDir <> ": " <> show fs))

-------------------------------------------------------------------------------

{- | Installs qemu, brings up the VM's tap device (see
"Salmon.Builtin.Nodes.LinuxBridge"), and runs the VM as a systemd unit.
Its @down@ is a graceful 'shutdown' first, with 'defaultShutdownGrace'.
-}
setup :: Reporter Systemd.Report -> Reporter LinuxBridge.Report -> Track' (Binary "systemctl") -> Track' (Binary "qemu-system-x86_64") -> Track' (Binary "ip") -> VmConfig -> Op
setup = setupWithGrace defaultShutdownGrace

-- | 'setup' with the number of seconds 'shutdown' waits for the guest before the unit is stopped hard.
setupWithGrace :: Int -> Reporter Systemd.Report -> Reporter LinuxBridge.Report -> Track' (Binary "systemctl") -> Track' (Binary "qemu-system-x86_64") -> Track' (Binary "ip") -> VmConfig -> Op
setupWithGrace grace r rTap systemctl qemuBin ip cfg =
    graceful (Systemd.systemdService r systemctl trackConfig systemdCfg)
        `inject` LinuxBridge.tap rTap ip cfg.vm_tap
  where
    -- the unit's own @down@ (systemctl stop) still runs, after the guest had its chance
    graceful = amendNode (\e -> e{down = void (shutdown grace cfg.vm_monitor_socket) >> e.down})

    trackConfig :: Track' Systemd.Config
    trackConfig = Track $ \_ -> op "qemu-setup" (deps [justInstall qemuBin]) id

    systemdCfg :: Systemd.Config
    systemdCfg = Systemd.Config cfg.vm_systemd_scope cfg.vm_unit_dir unitName unit svc install

    unitName :: Systemd.UnitTarget
    unitName = "salmon-vm-" <> cfg.vm_name <> ".service"

    -- | @network-online.target@/@multi-user.target@ only exist in the
    -- system manager — a 'Systemd.User'-scope unit orders against and is
    -- wanted by the user session's own @default.target@ instead.
    unit :: Systemd.Unit
    unit = Systemd.Unit ("Salmon-managed qemu VM: " <> cfg.vm_name) afterTarget

    afterTarget :: Systemd.UnitTarget
    afterTarget = case cfg.vm_systemd_scope of
        Systemd.System -> "network-online.target"
        Systemd.User -> "default.target"

    svc :: Systemd.Service
    svc = Systemd.Service Systemd.Simple cfg.vm_user cfg.vm_group "0022" start Systemd.OnFailure Systemd.Process cfg.vm_working_dir Systemd.noHardening

    start :: Systemd.Start
    start = Systemd.Start "/usr/bin/qemu-system-x86_64" (qemuArgs cfg)

    install :: Systemd.Install
    install = Systemd.Install wantedByTarget

    wantedByTarget :: Systemd.UnitTarget
    wantedByTarget = case cfg.vm_systemd_scope of
        Systemd.System -> "multi-user.target"
        Systemd.User -> "default.target"

-- | The command-line qemu is started with — see @specs/qemu-test-vms.md@ §2 for the design.
qemuArgs :: VmConfig -> [Text]
qemuArgs cfg =
    mconcat
        [
            [ "-name"
            , cfg.vm_name
            , "-m"
            , Text.pack (show cfg.vm_memory_mb)
            , "-smp"
            , Text.pack (show cfg.vm_smp)
            ]
        ,
            [ "-fsdev"
            , "local,id=root,path=" <> Text.pack cfg.vm_rootfs <> ",security_model=passthrough"
            , "-device"
            , "virtio-9p-pci,fsdev=root,mount_tag=vroot"
            ]
        ,
            [ "-kernel"
            , Text.pack cfg.vm_kernel
            , "-initrd"
            , Text.pack cfg.vm_initrd
            , "-append"
            , kernelCmdline cfg
            ]
        ,
            [ "-netdev"
            , "tap,id=net0,ifname=" <> cfg.vm_tap.tapName <> ",script=no,downscript=no"
            , "-device"
            , "virtio-net-pci,netdev=net0,mac=" <> cfg.vm_mac
            ]
        ,
            [ "-monitor"
            , "unix:" <> Text.pack cfg.vm_monitor_socket <> ",server,nowait"
            , "-nographic"
            , "-serial"
            , "mon:stdio"
            ]
        , if cfg.vm_enable_kvm then ["-enable-kvm", "-cpu", "host"] else []
        ]

kernelCmdline :: VmConfig -> Text
kernelCmdline cfg = kernelCmdlineWith cfg.vm_extra_kernel_args

-- | The kernel command line every guest of this tier boots with, then @extra@.
kernelCmdlineWith :: [Text] -> Text
kernelCmdlineWith extra =
    Text.unwords $
        mconcat
            [
                [ "root=vroot"
                , "rootfstype=9p"
                , "rootflags=trans=virtio"
                , "rw"
                , "console=ttyS0"
                , "net.ifnames=0"
                , "biosdevname=0"
                ]
            , extra
            ]

-------------------------------------------------------------------------------

{- | A guest booted for its serial console rather than as a service: no
network, no systemd unit, the serial port and the monitor each on a unix
socket. What a test of an init system needs ("Test.InitBootVmSpec" boots
@salmon-init@ with it, @specs/salmon-as-init.md@ Testing 1-2), and nothing
'setup' renders changes for it.

The root is the same 9p export, kernel and initrd as 'setup' ('qemuArgs'),
with 'kernelCmdlineWith' the extra args.
-}
data ConsoleBoot = ConsoleBoot
    { cb_name :: VmName
    , cb_memory_mb :: Int
    , cb_rootfs :: FilePath
    , cb_kernel :: FilePath
    , cb_initrd :: FilePath
    , cb_extra_kernel_args :: [Text]
    , cb_serial_socket :: FilePath
    -- ^ qemu listens here and waits for one client before it starts the guest
    , cb_monitor_socket :: MonitorSocket
    , cb_enable_kvm :: Bool
    }
    deriving (Eq, Show)

{- | The command line for a 'ConsoleBoot' (without the program name).

* @-nodefaults -display none@: no default serial, monitor, NIC or display;
  only the devices named here. The guest has no network at all.
* The monitor comes before the serial port, so its socket exists by the time
  qemu blocks waiting for a client on the serial one (@wait=on@: nothing the
  guest prints is lost to a late reader).
* @-no-shutdown@: a guest that powers itself off leaves qemu in the
  @shutdown@ state rather than exiting, so the power-off is something the
  monitor can be asked about ('poweredOff'). A guest /reboot/ still reboots
  (no @-no-reboot@), so a reboot is never mistaken for a power-off.
-}
consoleBootArgs :: ConsoleBoot -> [Text]
consoleBootArgs cb =
    mconcat
        [
            [ "-name"
            , cb.cb_name
            , "-m"
            , Text.pack (show cb.cb_memory_mb)
            , "-smp"
            , "1"
            , "-nodefaults"
            , "-display"
            , "none"
            , "-no-shutdown"
            ]
        ,
            [ "-fsdev"
            , "local,id=root,path=" <> Text.pack cb.cb_rootfs <> ",security_model=passthrough"
            , "-device"
            , "virtio-9p-pci,fsdev=root,mount_tag=vroot"
            ]
        ,
            [ "-kernel"
            , Text.pack cb.cb_kernel
            , "-initrd"
            , Text.pack cb.cb_initrd
            , "-append"
            , kernelCmdlineWith cb.cb_extra_kernel_args
            ]
        ,
            [ "-monitor"
            , "unix:" <> Text.pack cb.cb_monitor_socket <> ",server=on,wait=off"
            , "-serial"
            , "unix:" <> Text.pack cb.cb_serial_socket <> ",server=on,wait=on"
            ]
        , if cb.cb_enable_kvm then ["-enable-kvm", "-cpu", "host"] else []
        ]

-------------------------------------------------------------------------------

-- | Seconds 'setup' gives a guest to power itself off before the unit is stopped hard.
defaultShutdownGrace :: Int
defaultShutdownGrace = 30

{- | Asks the guest for an ACPI power-off through the monitor socket and waits
for qemu to go away, up to @grace@ seconds. 'True' when the VM is gone (also
when it was never running: nothing is sent to a socket nobody listens on),
'False' when it was still there at the deadline — the caller's cue to stop it
hard. Never throws: a monitor that cannot be talked to is a 'False', since the
answer the caller needs is "is it safe to skip the hard stop", and it is not.
-}
shutdown :: Int -> MonitorSocket -> IO Bool
shutdown grace sock = do
    up <- listening sock
    if not up
        then pure True
        else do
            _ <- monitorCommand sock "system_powerdown"
            waitGone (grace * 10)
  where
    waitGone :: Int -> IO Bool
    waitGone n = do
        up <- listening sock
        if not up
            then pure True
            else
                if n <= 0
                    then pure False
                    else threadDelay 100000 >> waitGone (n - 1)

-- | A hard guest reset through the monitor socket (@system_reset@), for tests of what survives one. 'False' if the monitor could not be talked to.
reset :: MonitorSocket -> IO Bool
reset sock = monitorCommand sock "system_reset"

{- | Sends one command line to a qemu monitor and waits for qemu to have read
it: the write side is closed and the connection drained until qemu hangs up
(or two seconds pass), because a client that disconnects at once can leave
the command unread. Never throws.
-}
monitorCommand :: MonitorSocket -> Text -> IO Bool
monitorCommand sock cmd = withMonitor sock $ \s -> do
    SocketBS.sendAll s (Text.encodeUtf8 (cmd <> "\n"))
    Socket.shutdown s Socket.ShutdownSend
    _ <- timeout 2000000 (drain s)
    pure ()
  where
    drain s = do
        bs <- SocketBS.recv s 4096
        if BS.null bs then pure () else drain s

{- | Whether the guest's CPUs are running, as qemu's monitor says it
(@info status@). 'Paused' is what 'pause' leaves behind: qemu is still there,
its unit is still active and its monitor still answers, and the guest does
nothing at all -- no packet answered, no clock advanced.
-}
data RunState = Running | Paused | OtherState Text
    deriving (Eq, Show)

-- | Stops the guest's CPUs (@stop@). The machine a peer sees is one that went silent mid-sentence. 'False' if the monitor could not be talked to.
pause :: MonitorSocket -> IO Bool
pause sock = monitorCommand sock "stop"

-- | Resumes a paused guest (@cont@): it carries on from the instruction it was stopped at. 'False' if the monitor could not be talked to.
resume :: MonitorSocket -> IO Bool
resume sock = monitorCommand sock "cont"

{- | Asks the monitor @info status@. 'Nothing' when the monitor could not be
talked to or said nothing 'interpretStatus' recognises within two seconds:
"cannot tell", which is not the same as "not running".
-}
runState :: MonitorSocket -> IO (Maybe RunState)
runState = askStatus interpretStatus

{- | Whether the guest has powered itself off, for a qemu started with
@-no-shutdown@ ('consoleBootArgs'): the monitor then says
@VM status: paused (shutdown)@. 'Nothing' as for 'runState'. ('runState'
reads that same line as 'Paused'.)
-}
poweredOff :: MonitorSocket -> IO (Maybe Bool)
poweredOff = askStatus interpretPoweredOff

-- | Sends @info status@ and reads the answer with @interpret@, up to two seconds.
askStatus :: (BS.ByteString -> Maybe a) -> MonitorSocket -> IO (Maybe a)
askStatus interpret sock = do
    answer <- newIORef Nothing
    _ <- withMonitor sock $ \s -> do
        SocketBS.sendAll s (Text.encodeUtf8 "info status\n")
        _ <- timeout 2000000 (collect answer s BS.empty)
        pure ()
    readIORef answer
  where
    -- the monitor is a terminal: a banner, a prompt and an echo of the
    -- command come before the answer, in as many reads as qemu likes.
    collect answer s acc = do
        bs <- SocketBS.recv s 4096
        let acc' = acc <> bs
        case interpret acc' of
            Just st -> writeIORef answer (Just st)
            Nothing -> if BS.null bs then pure () else collect answer s acc'

{- | 'True' for @VM status: paused (shutdown)@, 'False' for any other whole
status line, 'Nothing' until one has arrived.
-}
interpretPoweredOff :: BS.ByteString -> Maybe Bool
interpretPoweredOff bytes = isShutdown <$> statusLine bytes
  where
    isShutdown rest = Text.words rest == ["paused", "(shutdown)"]

{- | Reads @VM status: running@ \/ @VM status: paused (...)@ out of whatever
the monitor printed around it. 'Nothing' until a whole status line is there,
so a partial read is not mistaken for an answer.
-}
interpretStatus :: BS.ByteString -> Maybe RunState
interpretStatus bytes =
    case statusLine bytes of
        Nothing -> Nothing
        Just rest -> Just $ case Text.words rest of
            ("running" : _) -> Running
            ("paused" : _) -> Paused
            _ -> OtherState (Text.strip rest)

-- | What follows @VM status: @ on the first whole line that has it.
statusLine :: BS.ByteString -> Maybe Text
statusLine bytes =
    case [Text.drop (Text.length marker) found | l <- completeLines, let found = snd (Text.breakOn marker l), not (Text.null found)] of
        [] -> Nothing
        (rest : _) -> Just rest
  where
    marker = "VM status: "
    txt = Text.decodeUtf8With (\_ _ -> Just '?') bytes
    -- the last piece is only a line once its newline has arrived
    completeLines = case Text.splitOn "\n" txt of
        [] -> []
        pieces -> init pieces

-- | Is something accepting connections on the monitor socket?
listening :: MonitorSocket -> IO Bool
listening sock = withMonitor sock (\_ -> pure ())

-- | Connects, runs the action, closes; 'False' if any of it threw.
withMonitor :: MonitorSocket -> (Socket.Socket -> IO ()) -> IO Bool
withMonitor sock act = do
    r <-
        try $
            bracket (Socket.socket Socket.AF_UNIX Socket.Stream Socket.defaultProtocol) Socket.close $ \s -> do
                Socket.connect s (Socket.SockAddrUnix sock)
                act s
    pure (either (\(_ :: SomeException) -> False) (const True) r)
