{- | Bubblewrap (@bwrap@): running a command, or a systemd service's
@ExecStart=@, inside an explicit set of namespaces and bind mounts.

Tier B of @specs/service-sandboxing.md@. There is no node here: a sandbox has
no state of its own to converge, only an argv. 'bwrapArgs' renders a
'BwrapConfig' as bwrap's options; 'wrapStart' puts them in front of a
'Systemd.Start'; 'runSandboxed' does the same to a 'Command', and
'withSandboxedBinary' is 'withBinary' for such a command, with the @bwrap@
binary as a dependency next to the wrapped one.

Every flag is spelled out: nothing is bound, unshared or mounted that the
config does not name. The mount namespace (bwrap's whole model) and the user
namespace (how bwrap runs unprivileged) are not options. A kernel that refuses
unprivileged user namespaces makes @bwrap@ exit non-zero, which the command
runners already turn into a failure: nothing here detects it beforehand.

The argv is public (it is in reports and in the unit file): a 'BindMount'
names paths, never their content.
-}
module Salmon.Builtin.Nodes.Bwrap (
    -- * Configuration
    BwrapConfig (..),
    defaultBwrapConfig,
    Root (..),
    BindMount (..),
    Access (..),
    Uts (..),

    -- * Rendering
    bwrapArgs,
    sandboxedArgv,
    bwrapExecutable,

    -- * Wrapping
    wrapStart,
    runSandboxed,
    sandboxCreateProcess,
    withSandboxedBinary,
) where

import Data.Text (Text)
import qualified Data.Text as Text
import System.Process (CmdSpec (..), CreateProcess (..))

import Salmon.Builtin.Extension
import Salmon.Builtin.Nodes.Binary (Binary, Command (..), justInstall, withBinary)
import qualified Salmon.Builtin.Nodes.Binary as Binary
import qualified Salmon.Builtin.Nodes.Systemd as Systemd
import Salmon.Op.OpGraph (inject)
import Salmon.Reporter (Reporter)

-------------------------------------------------------------------------------

-- | What the sandbox sees at @/@ before any 'BindMount' is layered on.
data Root
    = -- | @--ro-bind / /@: the host's tree, read-only.
      RootReadOnly
    | -- | Nothing: an empty root, only what the config mounts. The command
      -- itself (and its libraries) must then be bound in explicitly.
      NoRoot
    deriving (Show, Eq)

data Access
    = -- | @--ro-bind@
      ReadOnly
    | -- | @--bind@
      ReadWrite
    deriving (Show, Eq)

-- | A host path made visible at a path in the sandbox.
data BindMount
    = BindMount
    { bind_host :: FilePath
    , bind_guest :: FilePath
    , bind_access :: Access
    }
    deriving (Show, Eq)

{- | The UTS namespace (hostname). A sum rather than a flag and a hostname,
because bwrap refuses @--hostname@ without @--unshare-uts@.
-}
data Uts
    = -- | the host's hostname
      SharedUts
    | -- | @--unshare-uts@, and @--hostname@ when given
      OwnUts (Maybe Text)
    deriving (Show, Eq)

data BwrapConfig
    = BwrapConfig
    { bwrap_root :: Root
    , bwrap_dev :: Bool
    -- ^ @--dev \/dev@: a fresh minimal @\/dev@
    , bwrap_proc :: Bool
    -- ^ @--proc \/proc@: a fresh procfs
    , bwrap_tmpfs :: [FilePath]
    -- ^ @--tmpfs@ each, before the binds (so a bind may land inside one)
    , bwrap_binds :: [BindMount]
    -- ^ in order: a later one is mounted over an earlier one
    , bwrap_unshare_net :: Bool
    -- ^ @--unshare-net@: loopback only, no route out
    , bwrap_unshare_pid :: Bool
    , bwrap_unshare_ipc :: Bool
    , bwrap_unshare_cgroup :: Bool
    , bwrap_uts :: Uts
    , bwrap_die_with_parent :: Bool
    -- ^ @--die-with-parent@: no orphaned sandboxed process
    , bwrap_new_session :: Bool
    -- ^ @--new-session@: no controlling terminal to push input into
    }
    deriving (Show, Eq)

{- | The host's tree read-only, a fresh @\/dev@ and @\/proc@, no namespace
unshared besides mount and user, @--die-with-parent@ and @--new-session@.
Renders as:

> --ro-bind / / --dev /dev --proc /proc --die-with-parent --new-session

The network is shared on purpose (the spec's network-namespace tradeoff):
@bwrap_unshare_net@ cuts a service off from everything, its bouncer included.
-}
defaultBwrapConfig :: BwrapConfig
defaultBwrapConfig =
    BwrapConfig
        { bwrap_root = RootReadOnly
        , bwrap_dev = True
        , bwrap_proc = True
        , bwrap_tmpfs = []
        , bwrap_binds = []
        , bwrap_unshare_net = False
        , bwrap_unshare_pid = False
        , bwrap_unshare_ipc = False
        , bwrap_unshare_cgroup = False
        , bwrap_uts = SharedUts
        , bwrap_die_with_parent = True
        , bwrap_new_session = True
        }

-------------------------------------------------------------------------------

{- | bwrap's options for a config, without the command: root, @\/dev@,
@\/proc@, tmpfs mounts, binds (mount order matters, and is this one), then the
namespace and process flags. A flag that is off renders nothing.
-}
bwrapArgs :: BwrapConfig -> [Text]
bwrapArgs cfg =
    mconcat
        [ case cfg.bwrap_root of
            RootReadOnly -> ["--ro-bind", "/", "/"]
            NoRoot -> []
        , flag cfg.bwrap_dev ["--dev", "/dev"]
        , flag cfg.bwrap_proc ["--proc", "/proc"]
        , concat [["--tmpfs", Text.pack p] | p <- cfg.bwrap_tmpfs]
        , concatMap bind cfg.bwrap_binds
        , flag cfg.bwrap_unshare_net ["--unshare-net"]
        , flag cfg.bwrap_unshare_pid ["--unshare-pid"]
        , flag cfg.bwrap_unshare_ipc ["--unshare-ipc"]
        , flag cfg.bwrap_unshare_cgroup ["--unshare-cgroup"]
        , case cfg.bwrap_uts of
            SharedUts -> []
            OwnUts Nothing -> ["--unshare-uts"]
            OwnUts (Just h) -> ["--unshare-uts", "--hostname", h]
        , flag cfg.bwrap_die_with_parent ["--die-with-parent"]
        , flag cfg.bwrap_new_session ["--new-session"]
        ]
  where
    flag b xs = if b then xs else []
    bind :: BindMount -> [Text]
    bind b =
        [ case b.bind_access of
            ReadOnly -> "--ro-bind"
            ReadWrite -> "--bind"
        , Text.pack b.bind_host
        , Text.pack b.bind_guest
        ]

{- | bwrap's arguments to run a command: 'bwrapArgs', @--@, the command and its
arguments. The @--@ keeps a command whose name starts with a dash from being
read as an option.
-}
sandboxedArgv :: BwrapConfig -> FilePath -> [Text] -> [Text]
sandboxedArgv cfg path args = bwrapArgs cfg <> ["--", Text.pack path] <> args

-- | Where Debian and Ubuntu's @bubblewrap@ package installs it.
bwrapExecutable :: FilePath
bwrapExecutable = "/usr/bin/bwrap"

-------------------------------------------------------------------------------

{- | A 'Systemd.Start' run inside the sandbox: @ExecStart=@ becomes the given
bwrap path with 'sandboxedArgv'. Systemd's own directives apply to bwrap,
which the service's process runs under. A unit file whose 'Systemd.Start' is
not wrapped renders as it did.
-}
wrapStart :: FilePath -> BwrapConfig -> Systemd.Start -> Systemd.Start
wrapStart bwrap cfg s =
    Systemd.Start bwrap (sandboxedArgv cfg s.start_path s.start_args)

{- | A 'Command' whose process runs inside the sandbox, through the @bwrap@
found on @PATH@. Everything else the command sets (working directory,
environment, streams) is kept: bwrap passes its environment on and enters the
same working directory when the sandbox has it. The type still names the
wrapped binary; 'withSandboxedBinary' adds the dependency on bwrap.
-}
runSandboxed :: BwrapConfig -> Command sym arg -> Command sym arg
runSandboxed cfg (Command f) = Command (sandboxCreateProcess "bwrap" cfg . f)

{- | The 'CreateProcess' under 'runSandboxed', with the bwrap path given. A
shell command is run as @\/bin\/sh -c@ inside the sandbox, which is what
'System.Process.shell' would have run outside it.
-}
sandboxCreateProcess :: FilePath -> BwrapConfig -> CreateProcess -> CreateProcess
sandboxCreateProcess bwrap cfg p =
    p{cmdspec = RawCommand bwrap (map Text.unpack argv)}
  where
    argv = case p.cmdspec of
        RawCommand path args -> sandboxedArgv cfg path (map Text.pack args)
        ShellCommand script -> sandboxedArgv cfg "/bin/sh" ["-c", Text.pack script]

{- | 'withBinary' for a sandboxed command: the node the continuation builds
depends on both the wrapped binary and on @bwrap@.
-}
withSandboxedBinary ::
    Track' (Binary "bwrap") ->
    BwrapConfig ->
    Track' (Binary x) ->
    Command x arg ->
    arg ->
    ((Reporter Binary.Report -> IO ()) -> Op) ->
    Op
withSandboxedBinary bwrap cfg t cmd arg consumeIO =
    withBinary t (runSandboxed cfg cmd) arg (\apply -> consumeIO apply `inject` justInstall bwrap)
