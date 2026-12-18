{- | Persistent, named network namespaces (@ip netns@), moving an existing
interface into one, and running any process inside one.

Step 1 of @specs/netns-traffic-pinning.md@: the namespace boundary is the
interface-selection mechanism. A process joined to a namespace only sees the
interfaces inside it (plus its own loopback), so pinning a service's egress is
"move the interface in, run the service in there", with no policy routing.

Neither @ip netns add@ nor @ip link set dev X netns N@ is idempotent (the
first fails with "File exists", the second with "Cannot find device" once
the device has moved), so, as in "Salmon.Builtin.Nodes.LinuxBridge", each
node has a 'check' that looks for the effect and 'up' only runs when it is
absent.

Privileges: every command that changes something goes through @capsh@
raising @cap_net_admin@ and @cap_sys_admin@ into its ambient set
('capshAmbientCaps'), for the reason 'LinuxBridge.ipLinkCommand' documents
(iproute2 drops every capability not in its ambient set). @ip netns add@
mounts and unshares, and entering a namespace is @setns@, so
@cap_sys_admin@ is needed on top of the bridge's @cap_net_admin@. Under root
this is a no-op; for an unprivileged user it means @capsh@ must carry both
file capabilities, which is close to root. Listing namespaces needs nothing.

Inside-the-namespace probes use @nsenter --net=\/run\/netns\/NAME@ rather
than @ip netns exec@ or @ip -n@: those two also remount @\/sys@ for the
namespace, which a rootless container refuses ("mount of \/sys failed"),
while a netlink query (@ip link show@) needs no @\/sys@ at all.
-}
module Salmon.Builtin.Nodes.NetNamespace (
    -- * Namespaces
    NetNs (..),
    netnsPath,
    netns,
    netnsVia,

    -- * Loopback
    loopbackUp,
    loopbackUpVia,

    -- * Moving an interface in
    DevName,
    moveInterface,
    moveInterfaceVia,

    -- * Running something inside
    inNetNamespace,
    wrapCommand,

    -- * Where a builtin acts: the host's network or a namespace's
    NetSite (..),
    enterNetNs,
    atSite,
    siteCommand,
    siteSuffix,

    -- * Checks
    checkNetNs,
    checkInterfaceIn,
    checkLoopbackUp,
    listedNamespaces,
    interpretLinkProbe,
    interpretLoopbackProbe,

    -- * Validation
    netnsNameProblems,
    devNameProblems,

    -- * Commands
    Report (..),
    NetNsCommand (..),
    netnsCommand,
    rawArgs,
    listCommand,
    linkProbeCommand,
    loopbackProbeCommand,
    capshAmbientCaps,
    netnsCaps,
) where

import Salmon.Actions.UpDown (CheckResult (..))
import Salmon.Builtin.Extension
import Salmon.Builtin.Nodes.Binary (Binary, Command (..), withBinary)
import qualified Salmon.Builtin.Nodes.Binary as Binary
import Salmon.Builtin.Nodes.LinuxBridge (DevName, shellQuote)
import Salmon.Op.Ref
import Salmon.Op.Track
import Salmon.Reporter

import Control.Exception (IOException, throwIO, try)
import Data.ByteString (ByteString)
import Data.Char (isSpace)
import Data.List (intercalate)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Text.Encoding.Error as Text
import GHC.IO.Exception (ExitCode (..))

import System.Process (CmdSpec (..), CreateProcess (..))
import System.Process.ByteString (readCreateProcessWithExitCode)
import System.Process.ListLike (proc)

-------------------------------------------------------------------------------
data Report
    = RunIpNetns !NetNsCommand !Binary.Report
    deriving (Show)

-------------------------------------------------------------------------------

-- | A persistent network namespace, by the name @ip netns@ knows it by.
newtype NetNs = NetNs {netnsName :: Text}
    deriving (Eq, Ord, Show)

{- | Where @ip netns add@ bind-mounts the namespace, and what systemd's
@NetworkNamespacePath=@ (or @nsenter --net=@) wants.
-}
netnsPath :: NetNs -> FilePath
netnsPath ns = "/run/netns/" <> Text.unpack ns.netnsName

{- | Why a namespace name would be refused: it becomes a file name under
@\/run\/netns@, so it must be one path component (non-empty, no @\/@, not
@.@ or @..@, at most 255 bytes) and, since it is also shell-quoted and shown
in reports, carries no whitespace or control characters. Empty when fine.
-}
netnsNameProblems :: Text -> [Text]
netnsNameProblems n =
    concat
        [ ["namespace name is empty" | Text.null n]
        , ["namespace name is . or .." | n `elem` [".", ".."]]
        , ["namespace name contains /" | Text.any (== '/') n]
        , ["namespace name contains whitespace or a control character" | Text.any badChar n]
        , ["namespace name is longer than 255 bytes" | utf8Length n > 255]
        ]

{- | Why an interface name would be refused, following the kernel's
@dev_valid_name@: non-empty, shorter than @IFNAMSIZ@ (16, so at most 15
bytes), not @.@ or @..@, and no @\/@, @:@ or whitespace. Empty when fine.
-}
devNameProblems :: Text -> [Text]
devNameProblems d =
    concat
        [ ["interface name is empty" | Text.null d]
        , ["interface name is . or .." | d `elem` [".", ".."]]
        , ["interface name contains / or :" | Text.any (`elem` ['/', ':']) d]
        , ["interface name contains whitespace or a control character" | Text.any badChar d]
        , ["interface name is longer than 15 bytes" | utf8Length d > 15]
        ]

badChar :: Char -> Bool
badChar c = isSpace c || c < ' ' || c == '\DEL'

utf8Length :: Text -> Int
utf8Length = sum . map (\c -> let o = fromEnum c in if o < 0x80 then 1 else if o < 0x800 then 2 else if o < 0x10000 then 3 else 4) . Text.unpack

refuse :: String -> [Text] -> IO ()
refuse _ [] = pure ()
refuse what ps = throwIO (userError (what <> ": " <> Text.unpack (Text.intercalate "; " ps)))

-------------------------------------------------------------------------------

{- | Creates a persistent, named network namespace (@ip netns add NAME@).

'check' lists the namespaces (@ip netns list@) and is 'Success' when the
name is there. 'down' deletes it (@ip netns delete NAME@) when it is listed
and does nothing otherwise. Deleting a namespace destroys the virtual
devices still inside it and sends physical ones back to the initial
namespace; 'moveInterface' declares the namespace as its predecessor so that
its own 'down' (moving the device back out) runs first.
-}
netns :: Reporter Report -> Track' (Binary "ip") -> NetNs -> Op
netns = netnsVia id

{- | 'netns', with every process the node starts passed through a wrapper
first. @netns = netnsVia id@. The tests use it to run each command inside a
disposable container (@podman exec@); 'ref', 'help' and 'notes' do not depend
on the wrapper.
-}
netnsVia :: (CreateProcess -> CreateProcess) -> Reporter Report -> Track' (Binary "ip") -> NetNs -> Op
netnsVia wrap r ip ns =
    withBinary ip cmd (AddNetNs ns) $ \add ->
        op "netns" nodeps $ \actions ->
            actions
                { help = "creates network namespace " <> ns.netnsName
                , ref = mkRef "netns" ns.netnsName
                , check = checkNetNs wrap ns
                , up = refuse "netns" (netnsNameProblems ns.netnsName) >> add r'
                , down = do
                    present <- checkNetNs wrap ns
                    case present of
                        Success -> Binary.untrackedExec cmd (DeleteNetNs ns) "" (contramap (RunIpNetns (DeleteNetNs ns)) r)
                        _ -> pure ()
                }
  where
    cmd = wrapped wrap netnsCommand
    r' = contramap (RunIpNetns (AddNetNs ns)) r

{- | Brings the namespace's loopback up (@ip link set dev lo up@, entered
with @nsenter --net=\/run\/netns\/NAME@ under @capsh@, which is what @ip -n
NAME link set lo up@ does but without remounting @\/sys@, refused in a
rootless container; see the module header). A new namespace's @lo@ exists
but is down, so a process inside cannot reach @127.0.0.1@ or @::1@ until
something sets it up.

Depends on the namespace ('netns'). 'check' asks @ip -o link show dev lo@
inside ('loopbackProbeCommand') and reads it with 'interpretLoopbackProbe':
'Success' when the @UP@ flag is set, 'Failure' when it is not or when the
namespace is not listed. No 'down': taking loopback down would break what
runs inside, and deleting the namespace (the 'netns' node's 'down') removes it.
-}
loopbackUp :: Reporter Report -> Track' (Binary "ip") -> NetNs -> Op
loopbackUp = loopbackUpVia id

-- | 'loopbackUp' with a wrapper on every process, as 'netnsVia'.
loopbackUpVia :: (CreateProcess -> CreateProcess) -> Reporter Report -> Track' (Binary "ip") -> NetNs -> Op
loopbackUpVia wrap r ip ns =
    withBinary ip cmd (LoopbackUp ns) $ \setUp ->
        op "netns-loopback" (deps [netnsVia wrap r ip ns]) $ \actions ->
            actions
                { help = "brings loopback up in network namespace " <> ns.netnsName
                , ref = mkRef "netns-loopback" ns.netnsName
                , check = checkLoopbackUp wrap ns
                , up = refuse "netns-loopback" (netnsNameProblems ns.netnsName) >> setUp r'
                }
  where
    cmd = wrapped wrap netnsCommand
    r' = contramap (RunIpNetns (LoopbackUp ns)) r

{- | Moves an already-existing interface into a namespace (@ip link set dev
DEV netns NAME@).

Depends on the namespace ('netns') and on the 'Op' that creates the
interface, which the caller passes in: this module cannot know whether the
device is a WireGuard interface, a veth end or a dummy.

'check' is 'Success' when the namespace is listed and @ip link show dev DEV@
answers inside it (see 'checkInterfaceIn'). 'down' moves the device back to
the namespace of PID 1 (@nsenter --net=\/run\/netns\/NAME ip link set dev DEV
netns 1@), when it is still inside, so that the creating 'Op''s own 'down'
finds it where it made it. PID 1's namespace is the host's on a host, and the
container's in a container.
-}
moveInterface :: Reporter Report -> Track' (Binary "ip") -> NetNs -> DevName -> Op -> Op
moveInterface = moveInterfaceVia id

-- | 'moveInterface' with a wrapper on every process, as 'netnsVia'.
moveInterfaceVia :: (CreateProcess -> CreateProcess) -> Reporter Report -> Track' (Binary "ip") -> NetNs -> DevName -> Op -> Op
moveInterfaceVia wrap r ip ns dev iface =
    withBinary ip cmd (MoveInto ns dev) $ \move ->
        op "netns-interface" (deps [netnsVia wrap r ip ns, iface]) $ \actions ->
            actions
                { help = "moves interface " <> dev <> " into network namespace " <> ns.netnsName
                , ref = mkRef "netns-interface" (ns.netnsName, dev)
                , check = checkInterfaceIn wrap ns dev
                , up = do
                    refuse "netns-interface" (netnsNameProblems ns.netnsName <> devNameProblems dev)
                    move r'
                , down = do
                    inside <- checkInterfaceIn wrap ns dev
                    case inside of
                        Success -> Binary.untrackedExec cmd (MoveOut ns dev) "" (contramap (RunIpNetns (MoveOut ns dev)) r)
                        _ -> pure ()
                }
  where
    cmd = wrapped wrap netnsCommand
    r' = contramap (RunIpNetns (MoveInto ns dev)) r

wrapped :: (CreateProcess -> CreateProcess) -> Command x a -> Command x a
wrapped wrap (Command f) = Command (wrap . f)

-------------------------------------------------------------------------------

{- | Rewrites a process to run inside a namespace via @ip netns exec NAME@.
A 'ShellCommand' becomes @ip netns exec NAME sh -c STRING@. Every other field
(environment, working directory, standard streams) is kept.

@ip netns exec@ needs @cap_sys_admin@ (it enters the namespace and remounts
@\/sys@, and bind-mounts @\/etc\/netns\/NAME\/*@ over @\/etc@ when present):
the rewritten process is not wrapped in @capsh@, since that would hand
@cap_sys_admin@ to whatever runs inside as an ambient capability. Run it as
root, or wrap it yourself.
-}
inNetNamespace :: NetNs -> CreateProcess -> CreateProcess
inNetNamespace ns cp = case cmdspec cp of
    RawCommand path args -> cp{cmdspec = RawCommand "ip" (["netns", "exec", name, path] <> args)}
    ShellCommand s -> cp{cmdspec = RawCommand "ip" ["netns", "exec", name, "sh", "-c", s]}
  where
    name = Text.unpack ns.netnsName

{- | 'inNetNamespace' at the 'Command' level: every process the wrapped
'Command' prepares runs inside the namespace. A builtin that closes over its
own 'Command' (e.g. @Routes.route@) has to expose it before it can be wrapped
(step 2 of the spec).
-}
wrapCommand :: NetNs -> Command sym arg -> Command sym arg
wrapCommand ns (Command f) = Command (inNetNamespace ns . f)

-------------------------------------------------------------------------------

{- | Which network stack a builtin acts on (step 2 of
@specs/netns-traffic-pinning.md@): the one salmon itself runs in, or a named
namespace's. @Routes.routeAt@ and @WireGuard.ifaceAt@ take one; their
'HostNetwork' variant renders exactly what @Routes.route@ and
@WireGuard.iface@ always did.
-}
data NetSite
    = HostNetwork
    | InNetNs NetNs
    deriving (Eq, Ord, Show)

{- | Rewrites a process to run inside a namespace the way this module's own
probes do: @capsh@ raising 'netnsCaps', then @nsenter --net=\/run\/netns\/NAME@,
then the original argv (a 'ShellCommand' runs under @sh -c@). Environment,
working directory and standard streams are kept.

Unlike 'inNetNamespace' (@ip netns exec@) it does not remount @\/sys@ or
bind-mount @\/etc\/netns\/NAME@, so it works in a rootless container, and
it is enough for netlink commands (@ip route@, @ip link@, @ip address@).
The command inside gets @cap_net_admin@ and @cap_sys_admin@ as ambient
capabilities, which is why it is meant for @ip@ and not for a service.
-}
enterNetNs :: NetNs -> CreateProcess -> CreateProcess
enterNetNs ns cp = cp{cmdspec = cmdspec (capshAmbientCaps netnsCaps (nsenter <> argv))}
  where
    nsenter = ["nsenter", "--net=" <> netnsPath ns]
    argv = case cmdspec cp of
        RawCommand p args -> p : args
        ShellCommand s -> ["sh", "-c", s]

-- | 'enterNetNs' for a namespace, the process unchanged for 'HostNetwork'.
atSite :: NetSite -> CreateProcess -> CreateProcess
atSite HostNetwork = id
atSite (InNetNs ns) = enterNetNs ns

-- | 'atSite' on every process a 'Command' prepares.
siteCommand :: NetSite -> Command sym arg -> Command sym arg
siteCommand site = wrapped (atSite site)

{- | What a node's @help@ gets appended for its site: nothing on the host
(so existing declarations render as before), @" in network namespace NAME"@
otherwise.
-}
siteSuffix :: NetSite -> Text
siteSuffix HostNetwork = ""
siteSuffix (InNetNs ns) = " in network namespace " <> ns.netnsName

-------------------------------------------------------------------------------

{- | The 'check' of 'netns': 'Success' when @ip netns list@ names the
namespace, 'Failure' when it does not, 'Unknown' when @ip@ cannot be started
or exits non-zero. An invalid name is a 'Failure' without running anything.
-}
checkNetNs :: (CreateProcess -> CreateProcess) -> NetNs -> IO CheckResult
checkNetNs wrap ns
    | (p : _) <- netnsNameProblems ns.netnsName = pure (Failure p)
    | otherwise = do
        res <- try (readCreateProcessWithExitCode (wrap listCommand) "")
        pure $ case res of
            Left (_ :: IOException) -> Unknown
            Right (ExitSuccess, out, _)
                | ns.netnsName `elem` listedNamespaces (decode out) -> Success
                | otherwise -> Failure ("no network namespace " <> ns.netnsName)
            Right (ExitFailure _, _, _) -> Unknown

{- | The 'check' of 'moveInterface': the namespace must be listed
('checkNetNs'), then @ip link show dev DEV@ is asked inside it
('linkProbeCommand') and its answer read by 'interpretLinkProbe'.
-}
checkInterfaceIn :: (CreateProcess -> CreateProcess) -> NetNs -> DevName -> IO CheckResult
checkInterfaceIn wrap ns dev
    | (p : _) <- devNameProblems dev = pure (Failure p)
    | otherwise = do
        present <- checkNetNs wrap ns
        case present of
            Success -> do
                res <- try (readCreateProcessWithExitCode (wrap (linkProbeCommand ns dev)) "")
                pure $ case res of
                    Left (_ :: IOException) -> Unknown
                    Right (code, _, err) -> interpretLinkProbe ns dev code (decode err)
            other -> pure other

{- | The 'check' of 'loopbackUp': the namespace must be listed
('checkNetNs'), then @ip -o link show dev lo@ is asked inside it and its
answer read by 'interpretLoopbackProbe'.
-}
checkLoopbackUp :: (CreateProcess -> CreateProcess) -> NetNs -> IO CheckResult
checkLoopbackUp wrap ns = do
    present <- checkNetNs wrap ns
    case present of
        Success -> do
            res <- try (readCreateProcessWithExitCode (wrap (loopbackProbeCommand ns)) "")
            pure $ case res of
                Left (_ :: IOException) -> Unknown
                Right (code, out, _) -> interpretLoopbackProbe ns code (decode out)
        other -> pure other

{- | Reads @ip -o link show dev lo@ (@"1: lo: <LOOPBACK,UP,LOWER_UP> mtu ..."@):
'Success' when the flags between @<@ and @>@ include @UP@, 'Failure' when
they do not, 'Unknown' when the probe exited non-zero (it could not enter the
namespace: missing privileges). A fresh namespace answers @<LOOPBACK>@.
-}
interpretLoopbackProbe :: NetNs -> ExitCode -> Text -> CheckResult
interpretLoopbackProbe ns code out = case code of
    ExitFailure _ -> Unknown
    ExitSuccess
        | "UP" `elem` flags -> Success
        | otherwise -> Failure ("loopback is down in network namespace " <> ns.netnsName)
  where
    flags = Text.splitOn "," (Text.takeWhile (/= '>') (Text.drop 1 (Text.dropWhile (/= '<') out)))

{- | Reads the probe's answer. Exit 0: 'Success'. A non-zero exit whose
standard error says the device does not exist: 'Failure' (the device is not
inside). Any other non-zero exit (the probe could not enter the namespace,
missing privileges): 'Unknown', it ran and could not tell; @run up@ then runs
'up', which fails loudly if the privilege is what is missing.
-}
interpretLinkProbe :: NetNs -> DevName -> ExitCode -> Text -> CheckResult
interpretLinkProbe ns dev code err = case code of
    ExitSuccess -> Success
    ExitFailure _
        | "does not exist" `Text.isInfixOf` err -> Failure ("interface " <> dev <> " is not in network namespace " <> ns.netnsName)
        | otherwise -> Unknown

{- | The names in @ip netns list@'s output: the first word of each non-empty
line (iproute2 prints @NAME@ or @NAME (id: N)@).
-}
listedNamespaces :: Text -> [Text]
listedNamespaces out = [w | l <- Text.lines out, (w : _) <- [Text.words l]]

decode :: ByteString -> Text
decode = Text.decodeUtf8With Text.lenientDecode

-------------------------------------------------------------------------------
data NetNsCommand
    = AddNetNs NetNs
    | DeleteNetNs NetNs
    | MoveInto NetNs DevName
    | MoveOut NetNs DevName
    | LoopbackUp NetNs
    deriving (Show)

-- | The capabilities raised for every changing command.
netnsCaps :: [String]
netnsCaps = ["cap_net_admin", "cap_sys_admin"]

-- | Every changing command, through 'capshAmbientCaps' (see the module header).
netnsCommand :: Command "ip" NetNsCommand
netnsCommand = Command $ \c -> capshAmbientCaps netnsCaps (rawArgs c)

-- | The argv each command runs under @capsh@, program first.
rawArgs :: NetNsCommand -> [String]
rawArgs c = case c of
    AddNetNs ns -> ["ip", "netns", "add", name ns]
    DeleteNetNs ns -> ["ip", "netns", "delete", name ns]
    MoveInto ns dev -> ["ip", "link", "set", "dev", Text.unpack dev, "netns", name ns]
    MoveOut ns dev -> ["nsenter", "--net=" <> netnsPath ns, "ip", "link", "set", "dev", Text.unpack dev, "netns", "1"]
    LoopbackUp ns -> ["nsenter", "--net=" <> netnsPath ns, "ip", "link", "set", "dev", "lo", "up"]
  where
    name :: NetNs -> String
    name n = Text.unpack n.netnsName

-- | @ip netns list@: reads @\/run\/netns@, needs no capability.
listCommand :: CreateProcess
listCommand = proc "ip" ["netns", "list"]

-- | @ip link show dev DEV@ inside the namespace, via @nsenter@ under @capsh@.
linkProbeCommand :: NetNs -> DevName -> CreateProcess
linkProbeCommand ns dev =
    capshAmbientCaps netnsCaps ["nsenter", "--net=" <> netnsPath ns, "ip", "link", "show", "dev", Text.unpack dev]

-- | @ip -o link show dev lo@ inside the namespace, via @nsenter@ under @capsh@.
loopbackProbeCommand :: NetNs -> CreateProcess
loopbackProbeCommand ns =
    capshAmbientCaps netnsCaps ["nsenter", "--net=" <> netnsPath ns, "ip", "-o", "link", "show", "dev", "lo"]

{- | @capsh --inh=CAPS --addamb=CAPS -- -c 'ARGV...'@, each word single-quoted
for the shell @capsh -c@ hands the string to. 'LinuxBridge.capshAmbient'
with a list of capabilities and the program named in the argv.
-}
capshAmbientCaps :: [String] -> [String] -> CreateProcess
capshAmbientCaps caps argv =
    proc
        "capsh"
        [ "--inh=" <> intercalate "," caps
        , "--addamb=" <> intercalate "," caps
        , "--"
        , "-c"
        , unwords (map shellQuote argv)
        ]
