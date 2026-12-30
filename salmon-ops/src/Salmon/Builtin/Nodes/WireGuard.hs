{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Salmon.Builtin.Nodes.WireGuard where

import Salmon.Actions.UpDown (CheckResult (..), skipIfFileExists)
import Salmon.Builtin.Extension
import Salmon.Builtin.Nodes.Binary (Binary, Command (..), CommandIO (..), checkExitCode, justInstall, untrackedExec, withBinary, withBinaryIO)
import qualified Salmon.Builtin.Nodes.Binary as Binary
import qualified Salmon.Builtin.Nodes.Filesystem as FS
import Salmon.Builtin.Nodes.NetNamespace (NetNs (..), NetSite (..))
import qualified Salmon.Builtin.Nodes.NetNamespace as NetNs
import Salmon.Op.Ref
import Salmon.Op.Track
import Salmon.Reporter

import System.IO (IOMode (ReadMode, WriteMode), hClose, withFile)
import qualified System.Posix.Files as Posix (setFdMode)
import qualified System.Posix.IO as Posix

import Control.Exception (IOException, bracket, onException, throwIO, try)
import Control.Monad (join, unless)
import qualified Data.ByteString as ByteString
import Data.List (nub)
import Data.Time.Clock.POSIX (getPOSIXTime)
import qualified Network.Socket as Net
import Text.Read (readMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text.Encoding as Text
import qualified Data.Text.Encoding.Error as Text
import qualified Data.Text as Text
import qualified Data.Text.IO as Text
import GHC.IO.Handle (Handle)

import System.FilePath (takeDirectory, (</>))
import GHC.IO.Exception (ExitCode (..))
import System.Process (ProcessHandle, StdStream (UseHandle), waitForProcess)
import System.Process.ByteString (readCreateProcessWithExitCode)
import System.Process.ListLike (CreateProcess (..), proc)

-------------------------------------------------------------------------------
data Report
    = RunWg !WgCommand !Binary.Report
    | RunIp !IpCommand !Binary.Report
    deriving (Show)

-------------------------------------------------------------------------------
newtype PrivateKeyForWriting = PrivateKeyForWriting {getWritePkHandle :: Handle}

newtype PublicKeyForWriting = PublicKeyForWriting {getWritePubPkHandle :: Handle}

newtype PrivateKeyForReading = PrivateKeyForReading {getReadPkHandle :: Handle}

privateKey ::
    Track' (Binary "wg") ->
    FilePath ->
    Op
privateKey wg path = privateKeyOn (FS.dir (FS.Directory $ takeDirectory path)) wg path

{- | 'privateKey' standing on a 'FS.sharedDir' of its directory instead of a
'FS.dir': created if missing, never removed. For a key that outlives a
@run down@, so that a later @up@ finds it (its @check@ is the file being
there) and the peers that already carry its public half still match.
'privateKey' has no @down@, so with a 'FS.dir' under it a @down@ fails on
the directory the key is still in.

The key node itself is 'privateKey''s exactly (@ref@ @wg-write-pk@, @help@,
@check@, @up@, no @down@); only its predecessor differs, @shared-directory@
instead of @directory@ for the same path. "SreBox.WireGuardMesh"'s host key
(feature @4c2a80a0@, the owner's answer: keep the key), and
"SreBox.WireGuardVpn"'s server key (the owner's answer, 2026-12-21).
-}
privateKeyKept ::
    Track' (Binary "wg") ->
    FilePath ->
    Op
privateKeyKept wg path = privateKeyOn (FS.sharedDir (FS.Directory $ takeDirectory path)) wg path

-- | 'privateKey' on the given node for its directory.
privateKeyOn ::
    Op ->
    Track' (Binary "wg") ->
    FilePath ->
    Op
privateKeyOn enclosingdir wg path =
    withBinaryIO wg genkeycommand GenKey $ \writePK ->
        op "wg-private-key" (deps [enclosingdir]) $ \actions ->
            actions
                { help = "privkey at " <> Text.pack path
                , ref = mkRef "wg-write-pk" path
                , check = skipIfFileExists path
                , up = writePrivateKey writePK path
                }

{- | 'privateKey''s @up@: runs the key writer with its standard output on
the key file, opened by 'withOwnerOnlyFile', so the key bytes only ever land
in a file mode 0600, whatever the umask.
-}
writePrivateKey :: (PrivateKeyForWriting -> IO (Maybe Handle, Maybe Handle, Maybe Handle, ProcessHandle)) -> FilePath -> IO ()
writePrivateKey writePK path =
    withOwnerOnlyFile path $ \h -> do
        (_, _, _, ph) <- writePK (PrivateKeyForWriting h)
        waitForProcess ph >>= checkExitCode "wg genkey"

{- | Opens a file for writing, truncated, owner-only: created 0600 (the
mode is given to @open@, so there is no moment where a new file is wider),
and an existing file is set to 0600 after truncation and before anything
is written. The descriptor is close-on-exec, so no unrelated child started
meanwhile keeps it; a child handed it as a standard stream gets its own copy.
-}
withOwnerOnlyFile :: FilePath -> (Handle -> IO a) -> IO a
withOwnerOnlyFile path = bracket open hClose
  where
    flags = Posix.defaultFileFlags{Posix.creat = Just 0o600, Posix.trunc = True, Posix.cloexec = True}
    open = do
        fd <- Posix.openFd path Posix.WriteOnly flags
        (Posix.setFdMode fd 0o600 >> Posix.fdToHandle fd) `onException` Posix.closeFd fd

publicKey ::
    Track' (Binary "wg") ->
    Track' FilePath ->
    FilePath ->
    FilePath ->
    Op
publicKey wg mkprivate private path =
    withBinaryIO wg pubkeycommand PubKey $ \writePK ->
        op "wg-public-key" (deps [run mkprivate private, enclosingdir]) $ \actions ->
            actions
                { help = "pubkey at " <> Text.pack path
                , ref = mkRef "wg-write-public-pk" path
                , check = skipIfFileExists path
                , up =
                    withFile private ReadMode $ \hIn ->
                        withFile path WriteMode $ \hOut -> do
                            (_, _, _, ph) <- writePK ((PrivateKeyForReading hIn), (PublicKeyForWriting hOut))
                            waitForProcess ph >>= checkExitCode "wg pubkey"
                }
  where
    enclosingdir :: Op
    enclosingdir = FS.dir (FS.Directory $ takeDirectory path)

data GenKeyCommand
    = GenKey

data PubKeyCommand
    = PubKey

genkeycommand :: CommandIO "wg" GenKeyCommand PrivateKeyForWriting
genkeycommand = CommandIO $ \cmd -> case cmd of
    GenKey -> \h -> do
        pure ((proc "wg" ["genkey"]){std_out = UseHandle (getWritePkHandle h)})

pubkeycommand :: CommandIO "wg" PubKeyCommand (PrivateKeyForReading, PublicKeyForWriting)
pubkeycommand = CommandIO $ \cmd -> case cmd of
    PubKey -> \(hin, hout) -> do
        pure ((proc "wg" ["pubkey"]){std_in = UseHandle (getReadPkHandle hin), std_out = UseHandle (getWritePubPkHandle hout)})

-------------------------------------------------------------------------------
type Ipv4 = Text
type Ipv4PrefixSize = Int

data IpNet
    = Ipv4Cidr Ipv4 Ipv4PrefixSize
    deriving (Show)

nettxt :: IpNet -> Text
nettxt (Ipv4Cidr ipv4 cidr) = ipv4 <> "/" <> Text.pack (show cidr)

iptxt :: IpNet -> Text
iptxt (Ipv4Cidr ipv4 _) = ipv4

data RFC1918
    = Ten8
    | OneSevenTwo12
    | OneNineTwoOneSixEight16

type NetworkNum = Int
type MachineNum = Int

rfc1918_slash24 :: RFC1918 -> NetworkNum -> MachineNum -> IpNet
rfc1918_slash24 rfc n m =
    let
        n', m' :: Text
        n' = Text.pack (show n)
        m' = Text.pack (show m)
     in
        case rfc of
            Ten8 ->
                Ipv4Cidr (mconcat ["10.0.", n', ".", m']) 24
            OneSevenTwo12 ->
                Ipv4Cidr (mconcat ["172.16.", n', ".", m']) 24
            OneNineTwoOneSixEight16 ->
                Ipv4Cidr (mconcat ["192.168.", n', ".", m']) 24

type WgName = Text

{- | A WireGuard interface with an address, up.

'up' tolerates an interface that is already there: @ip link add@ fails on a
second run, so the link is only added when @ip link show@ does not know it,
and the address is set with @ip address replace@ (a set, not an insert). The
'check' answers whether the link exists, is @UP@ and carries the address, so
a second @run up@ skips it and, under @run serve@, a link deleted behind
salmon's back is put back.

__The interface does not survive a reboot__ and nothing here makes it: under
@run serve@ the tending loop re-creates it from the 'check', and a host that
wants it before salmon is running is a @systemd-networkd@ netdev, which is a
different node.
-}
iface ::
    Reporter Report ->
    Track' (Binary "ip") ->
    WgName ->
    IpNet ->
    Op
iface = ifaceAt HostNetwork

{- | 'iface' created directly inside a named network namespace: every @ip@
command and both probes of its 'check' run through @nsenter
--net=\/run\/netns\/NAME@ under @capsh@ ('NetNs.enterNetNs').

A WireGuard interface keeps its UDP socket in the namespace it was created
in, so this one sends and receives its encrypted traffic through the
namespace's own interfaces. The other way round (created on the host, moved
in by @NetNamespace.moveInterface@, the socket staying on the host) is
'iface' plus @moveInterface@, but then the host-side 'iface''s 'check' no
longer finds the link once it is moved.

The 'Ref' is @("wg-iface", (namespace, name))@ and @help@ ends with @" in
network namespace NAME"@, so the same name on the host and in a namespace
are two nodes. No edge to the namespace: the caller orders it after
@NetNamespace.netns@. The @wg@ nodes take a site too ('serverAt',
'clientAt', 'peerWithAt'). To pin a service's egress, the socket must stay
on the host: use 'ifaceFromHostIn' instead.
-}
ifaceIn ::
    NetNs ->
    Reporter Report ->
    Track' (Binary "ip") ->
    WgName ->
    IpNet ->
    Op
ifaceIn ns = ifaceAt (InNetNs ns)

{- | A WireGuard interface that lives in a named network namespace while its
UDP socket stays in salmon's own (the host's): what pinning a service's
egress needs (@specs/netns-traffic-pinning.md@ §4). The service joined to the
namespace sees only this link (and loopback); the encrypted packets leave by
the host's uplink.

The link is created in one step, from the host, directly into the namespace
(@ip link add dev NAME netns NS type wireguard@): WireGuard binds its socket in
the namespace of the process that creates the link, not the one the link is
put in. There is no moment where the link sits on the host, so nothing has to
move it, and a link of the same name on the host is a different link, left
alone. The address and @UP@ are then set inside (as 'ifaceIn'), and 'check'
probes inside ('checkIfaceVia' at the site), so a second @run up@ skips it and
a link deleted behind salmon's back is re-created where it belongs. (The
other way, 'iface' then @NetNamespace.moveInterface@, leaves the host-side
'iface' failing its 'check' once the link is moved.)

The 'Ref' is 'ifaceRef' at the namespace, the same as 'ifaceIn''s for that
name: it is the same effect site (a link NAME in NS), so declaring both is a
'Conflicting' fold rather than two nodes fighting. @help@ says where the
socket is. No 'down', as 'iface': deleting the namespace destroys the link.
No edge to the namespace: the caller orders it after @NetNamespace.netns@.
-}
ifaceFromHostIn ::
    NetNs ->
    Reporter Report ->
    Track' (Binary "ip") ->
    WgName ->
    IpNet ->
    Op
ifaceFromHostIn = ifaceFromHostVia id

-- | 'ifaceFromHostIn' with every process (creation, the inside commands and probes) passed through a wrapper.
ifaceFromHostVia ::
    (CreateProcess -> CreateProcess) ->
    NetNs ->
    Reporter Report ->
    Track' (Binary "ip") ->
    WgName ->
    IpNet ->
    Op
ifaceFromHostVia wrap ns r ip wg net =
    withBinary ip (ifaceCommandVia wrap) (AddWgInto wg ns) $ \addwg ->
        withInside (SetWgAddr wg net) $ \setAddr ->
            withInside (UpWg wg) $ \activate ->
                op "wireguard-iface" nodeps $ \actions ->
                    actions
                        { help = "wireguard interface " <> wg <> " at " <> nettxt net <> NetNs.siteSuffix site <> ", its socket in the host's"
                        , ref = ifaceRef site wg
                        , check = checkIfaceVia probe wg net
                        , up = do
                            refuseSite site
                            exists <- linkExistsVia probe wg
                            unless exists (addwg (r' (AddWgInto wg ns)))
                            setAddr
                            activate
                        }
  where
    site = InNetNs ns
    probe = wrap . NetNs.atSite site
    r' cmd = contramap (RunIp cmd) r
    withInside :: IpCommand -> (IO () -> Op) -> Op
    withInside cmd f = withBinary ip (ifaceCommandVia probe) cmd (\callbin -> f (callbin (r' cmd)))

-- | 'iface' or 'ifaceIn', by site.
ifaceAt ::
    NetSite ->
    Reporter Report ->
    Track' (Binary "ip") ->
    WgName ->
    IpNet ->
    Op
ifaceAt = ifaceVia id

{- | 'ifaceAt' with every process (commands and probes) passed through a
wrapper after the site's own (the tests' @podman exec@). 'ref', 'help' and
'notes' do not depend on the wrapper.
-}
ifaceVia ::
    (CreateProcess -> CreateProcess) ->
    NetSite ->
    Reporter Report ->
    Track' (Binary "ip") ->
    WgName ->
    IpNet ->
    Op
ifaceVia wrap site r ip wg net =
    withCommand (AddWg wg) $ \addwg ->
        withCommand (SetWgAddr wg net) $ \setAddr ->
            withCommand (UpWg wg) $ \activate ->
                op "wireguard-iface" nodeps $ \actions ->
                    actions
                        { help = "wireguard interface " <> wg <> " at " <> nettxt net <> NetNs.siteSuffix site
                        , ref = ifaceRef site wg
                        , check = checkIfaceVia probe wg net
                        , up = do
                            refuseSite site
                            exists <- linkExistsVia probe wg
                            unless exists addwg
                            setAddr
                            activate
                        }
  where
    probe = wrap . NetNs.atSite site
    r' cmd = contramap (RunIp cmd) r
    withCommand :: IpCommand -> (IO () -> Op) -> Op
    withCommand cmd f =
        let
            g :: (Reporter Binary.Report -> IO ()) -> Op
            g callbin = f (callbin (r' cmd))
         in
            withBinary ip (ifaceCommandVia probe) cmd g

-- | 'ipcommand' run at a site: unchanged on the host, 'NetNs.enterNetNs' in a namespace.
ifaceCommand :: NetSite -> Command "ip" IpCommand
ifaceCommand site = ifaceCommandVia (NetNs.atSite site)

ifaceCommandVia :: (CreateProcess -> CreateProcess) -> Command "ip" IpCommand
ifaceCommandVia w = let Command f = ipcommand in Command (w . f)

{- | The 'Ref' of 'ifaceAt': @("wg-iface", name)@ on the host, as 'iface'
always had; @("wg-iface", (namespace, name))@ in a namespace.
-}
ifaceRef :: NetSite -> WgName -> Ref
ifaceRef HostNetwork wg = mkRef "wg-iface" wg
ifaceRef (InNetNs ns) wg = mkRef "wg-iface" (ns.netnsName, wg)

refuseSite :: NetSite -> IO ()
refuseSite HostNetwork = pure ()
refuseSite (InNetNs ns) = case NetNs.netnsNameProblems ns.netnsName of
    [] -> pure ()
    ps -> throwIO (userError ("wg-iface: " <> Text.unpack (Text.intercalate "; " ps)))

-- | Does @ip link show dev NAME@ know the link?
linkExists :: WgName -> IO Bool
linkExists = linkExistsVia id

-- | 'linkExists' with the probe passed through a wrapper (e.g. 'NetNs.atSite').
linkExistsVia :: (CreateProcess -> CreateProcess) -> WgName -> IO Bool
linkExistsVia wrap wg = do
    (code, _, _) <- readCreateProcessWithExitCode (wrap (proc "ip" ["link", "show", "dev", Text.unpack wg])) ""
    pure (code == ExitSuccess)

checkIface :: WgName -> IpNet -> IO CheckResult
checkIface = checkIfaceVia id

-- | 'checkIface' with both probes passed through a wrapper (e.g. 'NetNs.atSite').
checkIfaceVia :: (CreateProcess -> CreateProcess) -> WgName -> IpNet -> IO CheckResult
checkIfaceVia wrap wg net = do
    (lcode, lout, _) <- readCreateProcessWithExitCode (wrap (proc "ip" ["-o", "link", "show", "dev", Text.unpack wg])) ""
    (acode, aout, _) <- readCreateProcessWithExitCode (wrap (proc "ip" ["-o", "-4", "address", "show", "dev", Text.unpack wg])) ""
    pure $ case (lcode, acode) of
        (ExitSuccess, ExitSuccess) -> interpretIface wg net (Text.decodeUtf8 lout) (Text.decodeUtf8 aout)
        (ExitFailure _, _) -> Failure ("no such link: " <> wg)
        _ -> Unknown

{- | The verdict from @ip -o link show dev NAME@ and @ip -o -4 address show dev
NAME@ output (split out so it can be tested without a network namespace): the
link must carry the @UP@ flag and the address must be listed.
-}
interpretIface :: WgName -> IpNet -> Text -> Text -> CheckResult
interpretIface wg net link addrs
    | not ("UP" `elem` flags) = Failure ("link not up: " <> wg)
    | nettxt net `notElem` concatMap Text.words (Text.lines addrs) = Failure ("address missing on " <> wg <> ": " <> nettxt net)
    | otherwise = Success
  where
    -- "5: wg0: <POINTOPOINT,NOARP,UP,LOWER_UP> mtu 1420 ..."
    flags = Text.splitOn "," (Text.takeWhile (/= '>') (Text.drop 1 (Text.dropWhile (/= '<') link)))

data IpCommand
    = AddWg WgName
    | SetWgAddr WgName IpNet
    | UpWg WgName
    | -- | created from salmon's namespace straight into another (its socket stays in salmon's)
      AddWgInto WgName NetNs
    deriving (Show)

ipcommand :: Command "ip" IpCommand
ipcommand = Command $ \cmd -> case cmd of
    (AddWg name) ->
        proc
            "ip"
            [ "link"
            , "add"
            , "dev"
            , Text.unpack name
            , "type"
            , "wireguard"
            ]
    (SetWgAddr name ipnet) ->
        proc
            "ip"
            [ "address"
            , "replace"
            , "dev"
            , Text.unpack name
            , Text.unpack $ nettxt ipnet
            ]
    (UpWg name) ->
        proc
            "ip"
            [ "link"
            , "set"
            , "up"
            , Text.unpack name
            ]
    (AddWgInto name ns) ->
        proc
            "ip"
            [ "link"
            , "add"
            , "dev"
            , Text.unpack name
            , "netns"
            , Text.unpack ns.netnsName
            , "type"
            , "wireguard"
            ]

-------------------------------------------------------------------------------

type Endpoint = Text

type B64PubKey = Text

type AllowedIps = Text

type PortNum = Int

{- | The private key of an interface, from a file, and its listen port
(@wg set NAME listen-port PORT private-key FILE@).

'check' ('checkServerVia') asks the interface for both and compares the key
with the file's, so an interface re-created without its key, a changed port
and a changed key file are all seen, by @run up@ and under @run serve@, and a
satisfied node is not applied again. A port declared as 0 means any port.
Whether the link is up, its address and its peers are other nodes' effects.

'up' refuses a key file that is there and holds no private key ('holdsKey'):
@wg@ takes the key away from the interface when the file is empty, and may
quote a malformed file in its error message, which is report text.
-}
server ::
    Reporter Report ->
    Track' (Binary "wg") ->
    Track' FilePath ->
    Track' WgName ->
    WgName ->
    FilePath ->
    PortNum ->
    Op
server = serverAt HostNetwork

{- | 'server' at a site. In a namespace, @wg set@ runs through
'NetNs.enterNetNs' (the key file is still read from salmon's file system:
@nsenter --net@ changes only the network namespace), the 'Ref' is
@("wg-server", (namespace, name))@ and @help@ names the namespace. On the
host it is 'server' exactly.
-}
serverAt ::
    NetSite ->
    Reporter Report ->
    Track' (Binary "wg") ->
    Track' FilePath ->
    Track' WgName ->
    WgName ->
    FilePath ->
    PortNum ->
    Op
serverAt = serverVia id

-- | 'serverAt' with the process passed through a wrapper after the site's (the tests' @podman exec@).
serverVia ::
    (CreateProcess -> CreateProcess) ->
    NetSite ->
    Reporter Report ->
    Track' (Binary "wg") ->
    Track' FilePath ->
    Track' WgName ->
    WgName ->
    FilePath ->
    PortNum ->
    Op
serverVia wrap site r wg key iface wgname privateKeyPath port =
    withBinary wg (wgCommandVia (wrap . NetNs.atSite site)) cmd $ \config ->
        op "wireguard-server" (deps [run key privateKeyPath, run iface wgname]) $ \actions ->
            actions
                { ref = case site of
                    HostNetwork -> mkRef "wg-server" wgname
                    InNetNs ns -> mkRef "wg-server" (ns.netnsName, wgname)
                , help = case site of
                    HostNetwork -> actions.help
                    InNetNs _ -> "wireguard listen port and private key of " <> wgname <> NetNs.siteSuffix site
                , check = checkServerVia wrap site wgname privateKeyPath port
                , up = refuseSite site >> refuseKeyFile privateKeyPath >> config r'
                }
  where
    cmd = SetupServer wgname port privateKeyPath
    r' = contramap (RunWg cmd) r

{- | 'server''s @check@: what @wg@ says of the interface, and the public key
of the declared key file, handed to 'serverVerdict'.

The private key goes from the file to the standard input of @wg pubkey@ and
nowhere else: not in an argument, and what the commands print on their error
output is dropped. @wg show NAME dump@ and @private-key@ are not used, since
they print it. The file is read only when the interface has a key to compare.
-}
checkServerVia :: (CreateProcess -> CreateProcess) -> NetSite -> WgName -> FilePath -> PortNum -> IO CheckResult
checkServerVia wrap site wgname privateKeyPath port = do
    shownPort <- ask (ShowListenPort wgname) parseListenPort
    shownKey <- ask (ShowPublicKey wgname) parsePublicKey
    fileKey <- case shownKey of
        WgSays (Just _) -> publicKeyOfFile wrap privateKeyPath
        _ -> pure Nothing
    pure (serverVerdict port shownPort shownKey fileKey)
  where
    ask :: WgCommand -> (Text -> Maybe a) -> IO (WgAnswer a)
    ask cmd parse = do
        ran <- try (readCreateProcessWithExitCode (prepare (wgCommandVia (wrap . NetNs.atSite site)) cmd) "")
        pure $ case ran of
            Left (_ :: IOException) -> WgUnreadable
            Right (code, out, err) -> wgAnswer parse code (lenient out) (lenient err)

-- | The public key of a private key file, by @wg pubkey@; 'Nothing' when there is none to be had.
publicKeyOfFile :: (CreateProcess -> CreateProcess) -> FilePath -> IO (Maybe B64PubKey)
publicKeyOfFile wrap path = do
    ran <- try $ do
        key <- ByteString.readFile path
        readCreateProcessWithExitCode (wrap (proc "wg" ["pubkey"])) key
    pure $ case ran of
        Right (ExitSuccess, out, _) -> join (parsePublicKey (lenient out))
        Right (ExitFailure _, _, _) -> Nothing
        Left (_ :: IOException) -> Nothing

lenient :: ByteString.ByteString -> Text
lenient = Text.decodeUtf8With Text.lenientDecode

-- | What @wg show NAME FIELD@ came to.
data WgAnswer a
    = WgSays a
    | WgNoInterface
    | -- | not permitted, no @wg@, output that is not the field's
      WgUnreadable
    deriving (Eq, Show)

-- | From the exit code, output and error output of @wg show NAME FIELD@.
wgAnswer :: (Text -> Maybe a) -> ExitCode -> Text -> Text -> WgAnswer a
wgAnswer parse ExitSuccess out _ = maybe WgUnreadable WgSays (parse out)
wgAnswer _ (ExitFailure _) _ err
    | "No such device" `Text.isInfixOf` err = WgNoInterface
    | otherwise = WgUnreadable

parseListenPort :: Text -> Maybe PortNum
parseListenPort out
    | Text.null digits || Text.length digits > 5 || not (Text.all (`elem` ['0' .. '9']) digits) = Nothing
    | otherwise = case readMaybe (Text.unpack digits) of
        Just p | p <= 65535 -> Just p
        _ -> Nothing
  where
    digits = Text.strip out

-- | @Just Nothing@ for @(none)@, an interface without a private key.
parsePublicKey :: Text -> Maybe (Maybe B64PubKey)
parsePublicKey out
    | k == "(none)" = Just Nothing
    | looksLikeKey k = Just (Just k)
    | otherwise = Nothing
  where
    k = Text.strip out

{- | 32 bytes in base64, as @wg@ writes and reads any key: 43 characters and a
@=@, the last of the 43 without spare bits (@wg@ refuses those too).
-}
looksLikeKey :: Text -> Bool
looksLikeKey k =
    Text.length k == 44
        && Text.last k == '='
        && Text.all (`elem` alphabet) (Text.take 43 k)
        && Text.index k 42 `elem` ("AEIMQUYcgkosw048" :: String)
  where
    alphabet = ['A' .. 'Z'] <> ['a' .. 'z'] <> ['0' .. '9'] <> "+/" :: String

{- | The verdict on a declared port, the interface's port, its public key
('Nothing': it has no private key) and the public key of the declared file
('Nothing': the file is missing, unreadable or holds no key).

What is known to be wrong is a 'Failure' even when the rest could not be
read. A file with no key to compare is 'Unknown': the interface keeps the key
it has under @serve@, and @run up@ applies, and says what is wrong with the
file. No reason quotes a key, public or private.
-}
serverVerdict :: PortNum -> WgAnswer PortNum -> WgAnswer (Maybe B64PubKey) -> Maybe B64PubKey -> CheckResult
serverVerdict port shownPort shownKey fileKey
    | shownPort == WgNoInterface || shownKey == WgNoInterface = Failure "no such interface"
    | shownKey == WgSays Nothing = Failure "the interface has no private key"
    | WgSays p <- shownPort
    , port /= 0
    , p /= port =
        Failure ("listen-port is " <> Text.pack (show p) <> ", not " <> Text.pack (show port))
    | WgSays (Just k) <- shownKey
    , Just declared <- fileKey
    , k /= declared =
        Failure "the interface's key is not the key file's"
    | WgSays _ <- shownPort
    , WgSays (Just _) <- shownKey
    , Just _ <- fileKey =
        Success
    | otherwise = Unknown

{- | Throws when the file can be read and holds no private key, naming the
path only. A file that cannot be read is left to @wg set@ to refuse.
-}
refuseKeyFile :: FilePath -> IO ()
refuseKeyFile path = do
    content <- try (ByteString.readFile path)
    case content of
        Left (_ :: IOException) -> pure ()
        Right bytes -> unless (holdsKey bytes) (throwIO (userError ("no wireguard private key in " <> path)))

-- | Whether a file is one key, as @wg@ reads it: whitespace may follow, not precede.
holdsKey :: ByteString.ByteString -> Bool
holdsKey = looksLikeKey . Text.stripEnd . lenient

client ::
    Reporter Report ->
    Track' (Binary "wg") ->
    Track' FilePath ->
    Track' WgName ->
    WgName ->
    FilePath ->
    Op
client = clientAt HostNetwork

{- | 'client' at a site, as 'serverAt': in a namespace @wg set NAME
private-key PATH@ runs inside it (the path is still salmon's), the 'Ref' is
@("wg-client", (namespace, name, path))@ and @help@ names the namespace.
-}
clientAt ::
    NetSite ->
    Reporter Report ->
    Track' (Binary "wg") ->
    Track' FilePath ->
    Track' WgName ->
    WgName ->
    FilePath ->
    Op
clientAt = clientVia id

-- | 'clientAt' with the process passed through a wrapper after the site's.
clientVia ::
    (CreateProcess -> CreateProcess) ->
    NetSite ->
    Reporter Report ->
    Track' (Binary "wg") ->
    Track' FilePath ->
    Track' WgName ->
    WgName ->
    FilePath ->
    Op
clientVia wrap site r wg key iface wgname privatekeyPath =
    op "wireguard-client" (deps [justInstall wg, pk, netdev]) $ \actions ->
        actions
            { ref = case site of
                HostNetwork -> mkRef "wg-client" (wgname, privatekeyPath)
                InNetNs ns -> mkRef "wg-client" (ns.netnsName, wgname, privatekeyPath)
            , help = case site of
                HostNetwork -> actions.help
                InNetNs _ -> "wireguard private key of " <> wgname <> NetNs.siteSuffix site
            , up = do
                refuseSite site
                let cmd = SetupClient wgname privatekeyPath
                untrackedExec (wgCommandVia (wrap . NetNs.atSite site)) cmd "" (r' cmd)
            }
  where
    r' cmd = contramap (RunWg cmd) r
    pk = run key privatekeyPath
    netdev = run iface wgname

type KeepaliveSeconds = Int

-- | Where a peer's public key comes from.
data PeerKey
    = -- | A file some other node provides (the track provisions it); read when the node runs.
      PeerKeyFile (Track' FilePath) FilePath
    | -- | The base64 key itself, e.g. from a generated document that carries it inline.
      PeerKeyValue B64PubKey

peer ::
    Reporter Report ->
    Track' (Binary "wg") ->
    Track' FilePath ->
    Track' WgName ->
    Track' Endpoint ->
    WgName ->
    FilePath ->
    Maybe Endpoint ->
    AllowedIps ->
    Op
peer r wg key iface endpoint wgname publicKeyPath ep ips =
    peerKeepalive r wg key iface endpoint wgname publicKeyPath ep ips Nothing

{- | Like 'peer', but also sets a persistent-keepalive interval. Needed on the
side behind a NAT/dynamic-IP (typically the client) so the tunnel stays
punched through and the far (static-IP) side can keep sending it traffic.
-}
peerKeepalive ::
    Reporter Report ->
    Track' (Binary "wg") ->
    Track' FilePath ->
    Track' WgName ->
    Track' Endpoint ->
    WgName ->
    FilePath ->
    Maybe Endpoint ->
    AllowedIps ->
    Maybe KeepaliveSeconds ->
    Op
peerKeepalive r wg key iface endpoint wgname publicKeyPath =
    peerWith r wg iface endpoint wgname (PeerKeyFile key publicKeyPath)

{- | A peer, with its key given either way ('PeerKey').

* 'check' reads @wg show IF dump@ and compares the peer's public key,
  allowed-ips, endpoint and persistent-keepalive with what is declared (see
  'interpretWgDump'); a peer already as declared is skipped, and one whose
  allowed-ips changed is re-applied (@wg set@ replaces them).
* 'down' is @wg set IF peer KEY remove@, so a peer dropped from a declaration
  leaves the interface and only that peer does.
-}
peerWith ::
    Reporter Report ->
    Track' (Binary "wg") ->
    Track' WgName ->
    Track' Endpoint ->
    WgName ->
    PeerKey ->
    Maybe Endpoint ->
    AllowedIps ->
    Maybe KeepaliveSeconds ->
    Op
peerWith = peerWithAt HostNetwork

{- | 'peerWith' at a site. In a namespace every @wg@ process ('check''s
dump, @up@, @down@) runs inside it; a 'PeerKeyFile' is still read from
salmon's file system. The 'Ref' gains the namespace (@("wg-peer",
(namespace, name, path))@, @("wg-peer-value", (namespace, name, key))@) and
@help@ ends with @" in network namespace NAME"@. On the host it is
'peerWith' exactly.
-}
peerWithAt ::
    NetSite ->
    Reporter Report ->
    Track' (Binary "wg") ->
    Track' WgName ->
    Track' Endpoint ->
    WgName ->
    PeerKey ->
    Maybe Endpoint ->
    AllowedIps ->
    Maybe KeepaliveSeconds ->
    Op
peerWithAt = peerWithVia id

-- | 'peerWithAt' with every process passed through a wrapper after the site's.
peerWithVia ::
    (CreateProcess -> CreateProcess) ->
    NetSite ->
    Reporter Report ->
    Track' (Binary "wg") ->
    Track' WgName ->
    Track' Endpoint ->
    WgName ->
    PeerKey ->
    Maybe Endpoint ->
    AllowedIps ->
    Maybe KeepaliveSeconds ->
    Op
peerWithVia wrap site r wg iface endpoint wgname pkey ep ips keepalive =
    op "wireguard-peer" (deps [justInstall wg, pk, netdev, peersetup]) $ \actions ->
        actions
            { help = "wireguard peer on " <> wgname <> NetNs.siteSuffix site
            , notes = [keepaliveNote keepalive]
            , ref = peerRef site wgname pkey
            , check = do
                k <- resolve
                (code, out, _) <- readCreateProcessWithExitCode (prepare wgc (ShowDump wgname)) ""
                pure $ case code of
                    ExitSuccess -> interpretWgDump (PeerSpec k ep ips keepalive) (Text.decodeUtf8 out)
                    ExitFailure _ -> Unknown
            , up = do
                refuseSite site
                k <- resolve
                let cmd = AddPeer wgname k ep ips keepalive
                untrackedExec wgc cmd "" (r' cmd)
            , down = do
                refuseSite site
                k <- resolve
                let cmd = RemovePeer wgname k
                untrackedExec wgc cmd "" (r' cmd)
            }
  where
    wgc = wgCommandVia (wrap . NetNs.atSite site)
    r' cmd = contramap (RunWg cmd) r
    pk = case pkey of
        PeerKeyFile key path -> run key path
        PeerKeyValue _ -> realNoop
    resolve :: IO B64PubKey
    resolve = case pkey of
        PeerKeyFile _ path -> Text.strip <$> Text.readFile path
        PeerKeyValue v -> pure (Text.strip v)
    netdev = run iface wgname
    peersetup = maybe realNoop (run endpoint) ep

{- | The 'Ref' of 'peerWithAt': the host's as 'peerWith' always had, the
namespace's with its name first.
-}
peerRef :: NetSite -> WgName -> PeerKey -> Ref
peerRef HostNetwork wgname (PeerKeyFile _ path) = mkRef "wg-peer" (wgname, path)
peerRef HostNetwork wgname (PeerKeyValue v) = mkRef "wg-peer-value" (wgname, v)
peerRef (InNetNs ns) wgname (PeerKeyFile _ path) = mkRef "wg-peer" (ns.netnsName, wgname, path)
peerRef (InNetNs ns) wgname (PeerKeyValue v) = mkRef "wg-peer-value" (ns.netnsName, wgname, v)

{- | The peer node's one note: its persistent-keepalive, always rendered
(@persistent-keepalive none@ when unset, @persistent-keepalive 0@ when turned
off), so under @serve@ a changed keepalive is a changed representative rather
than something only 'check' notices.
-}
keepaliveNote :: Maybe KeepaliveSeconds -> Note
keepaliveNote = ("persistent-keepalive " <>) . maybe "none" (Text.pack . show)

-- | What a peer node declares, for comparison with @wg show ... dump@.
data PeerSpec = PeerSpec
    { specKey :: B64PubKey
    , specEndpoint :: Maybe Endpoint
    , specAllowedIps :: AllowedIps
    , specKeepalive :: Maybe KeepaliveSeconds
    }

{- | The verdict from @wg show IF dump@. The interface line has 4 tab-separated
fields; a peer line has 8: public key, preshared key, endpoint, allowed-ips,
latest handshake, rx, tx, persistent-keepalive (@off@ or seconds). A declared
keepalive of @0@ matches @off@.

Fields the declaration leaves out are not compared: @wg set@ without an
endpoint or a keepalive leaves what is there alone, so declaring none of it
is not a statement that it is unset. An endpoint given as a host name is not
compared either, since @wg@ shows the address it resolved to. Allowed-ips are
compared as sets, a bare address counting as its @/32@ (or @/128@).

The reasons name the field and never quote the dump, whose first line is the
interface's private key.
-}
interpretWgDump :: PeerSpec -> Text -> CheckResult
interpretWgDump spec dump =
    case [fields | fields@[k, _, _, _, _, _, _, _] <- Text.splitOn "\t" <$> Text.lines dump, k == spec.specKey] of
        [] -> Failure "peer not on the interface"
        [_, _, endpoint, allowed, _, _, _, keepalive] : _ ->
            case [reason | (False, reason) <- comparisons endpoint allowed keepalive] of
                [] -> Success
                reasons -> Failure (Text.intercalate "; " reasons)
        _ -> Unknown
  where
    comparisons endpoint allowed keepalive =
        [ (normalizeIps allowed == normalizeIps spec.specAllowedIps, "allowed-ips differ")
        , (maybe True (\e -> not (isIpLiteralEndpoint e) || e == endpoint) spec.specEndpoint, "endpoint differs")
        , (maybe True (sameKeepalive keepalive) spec.specKeepalive, "persistent-keepalive differs")
        ]
    -- the dump prints a keepalive of 0 (turned off) as @off@
    sameKeepalive shown k = shown == Text.pack (show k) || (k == 0 && shown == "off")

normalizeIps :: Text -> Set.Set Text
normalizeIps = Set.fromList . filter (/= "(none)") . fmap norm . Text.splitOn "," . Text.filter (/= ' ')
  where
    norm ip
        | Text.null ip = ip
        | Text.any (== '/') ip = ip
        | Text.any (== ':') ip = ip <> "/128"
        | otherwise = ip <> "/32"

-- | @1.2.3.4:51820@ or @[::1]:51820@, as opposed to @host.example:51820@.
isIpLiteralEndpoint :: Endpoint -> Bool
isIpLiteralEndpoint e
    | "[" `Text.isPrefixOf` e = True
    | otherwise = not (Text.null host) && Text.all (`elem` ("0123456789." :: String)) host
  where
    host = Text.takeWhile (/= ':') e

data WgCommand
    = SetupServer WgName PortNum FilePath
    | SetupClient WgName FilePath
    | AddPeer WgName B64PubKey (Maybe Endpoint) AllowedIps (Maybe KeepaliveSeconds)
    | RemovePeer WgName B64PubKey
    | ShowDump WgName
    | ShowListenPort WgName
    | ShowPublicKey WgName
    | SetEndpoint WgName B64PubKey Endpoint
    deriving (Show)

-- | 'wgcommand' with every process passed through a wrapper (e.g. 'NetNs.atSite').
wgCommandVia :: (CreateProcess -> CreateProcess) -> Command "wg" WgCommand
wgCommandVia w = let Command f = wgcommand in Command (w . f)

wgcommand :: Command "wg" WgCommand
wgcommand = Command $ \cmd -> case cmd of
    (SetupServer name port key) ->
        proc
            "wg"
            [ "set"
            , Text.unpack name
            , "listen-port"
            , show port
            , "private-key"
            , key
            ]
    (SetupClient name key) ->
        proc
            "wg"
            [ "set"
            , Text.unpack name
            , "private-key"
            , key
            ]
    (AddPeer name b64pk ep allowedIps keepalive) ->
        proc "wg" $
            mconcat
                [
                    [ "set"
                    , Text.unpack name
                    , "peer"
                    , Text.unpack b64pk
                    ]
                , maybe [] (\e -> ["endpoint", Text.unpack e]) ep
                , ["allowed-ips", Text.unpack allowedIps]
                , maybe [] (\k -> ["persistent-keepalive", show k]) keepalive
                ]
    (RemovePeer name b64pk) ->
        proc "wg" ["set", Text.unpack name, "peer", Text.unpack b64pk, "remove"]
    (ShowDump name) ->
        proc "wg" ["show", Text.unpack name, "dump"]
    (ShowListenPort name) ->
        proc "wg" ["show", Text.unpack name, "listen-port"]
    (ShowPublicKey name) ->
        proc "wg" ["show", Text.unpack name, "public-key"]
    (SetEndpoint name b64pk ep) ->
        proc "wg" ["set", Text.unpack name, "peer", Text.unpack b64pk, "endpoint", Text.unpack ep]

-------------------------------------------------------------------------------

{- | What makes an interface the one salmon made for a purpose, and so one
whose whole peer set 'peersExactly' may take over: its name, the listen port
it was given and the address it carries. A name alone is not enough (an
operator may have a @wg0@ of their own); the port and the address are what
salmon set on it.
-}
data DedicatedIface = DedicatedIface
    { dedicatedName :: WgName
    , dedicatedListenPort :: PortNum
    , dedicatedAddress :: IpNet
    }
    deriving (Show)

{- | The peers of a __dedicated__ interface, exactly: every peer listed by
@wg show IF dump@ whose public key is not declared here is removed with
@wg set IF peer KEY remove@. Adding and updating declared peers stays the
job of 'peerWith'; this node only removes.

It exists because a peer dropped from a declaration is only taken down by
@run serve@'s ledger or an explicit @run down@ of the old directive: under a
plain @run up@ of the new one, the peer would stay on the interface.

* __Identity guard.__ Before removing anything, 'check' and 'up' read the
  interface's listen port (the dump's first line) and its addresses
  (@ip -o -4 address show dev IF@); unless both are the declared ones, the
  node refuses ('check' answers 'Failure', 'up' throws) rather than empty a
  peer set salmon cannot prove it made.
* 'check': 'Success' when no undeclared peer is there; 'Failure' naming how
  many and their public keys (public) otherwise; 'Unknown' when the dump or
  the addresses cannot be read (no interface, no permission) or a declared
  key file cannot be read yet.
* 'up' is idempotent: it removes only undeclared peers, so a second run
  removes nothing. Each removal goes through 'untrackedExec' and throws on a
  non-zero exit; an unreadable interface or key file throws too.
* 'down' does nothing: a prune has no inverse, and the peers it removed are
  not salmon's to put back.
* @help@, @notes@ and failure text name the interface, port, address and
  declared public keys (or key file paths), never the dump: its first field
  is the interface's private key.

The node does not order itself after the interface or the peers; a caller
that wants the prune after the declared peers are in place adds the edges.
-}
peersExactly ::
    Reporter Report ->
    Track' (Binary "wg") ->
    Track' (Binary "ip") ->
    DedicatedIface ->
    [PeerKey] ->
    Op
peersExactly r wg ip dedicated pkeys =
    op "wireguard-peers-exactly" (deps (justInstall wg : justInstall ip : fmap keydep pkeys)) $ \actions ->
        actions
            { help = "peers of " <> wgname <> " exactly as declared (" <> Text.pack (show (length pkeys)) <> ")"
            , notes =
                ( "dedicated interface "
                    <> wgname
                    <> ", listen-port "
                    <> Text.pack (show dedicated.dedicatedListenPort)
                    <> ", address "
                    <> nettxt dedicated.dedicatedAddress
                )
                    : fmap peerKeyNote pkeys
            , ref = mkRef "wg-peers-exactly" wgname
            , check = do
                observed <- observe
                pure $ case observed of
                    Nothing -> Unknown
                    Just (declared, dump, addrs) -> pruneCheck (planPrune dedicated declared dump addrs)
            , up = do
                observed <- observe
                case observed of
                    Nothing -> throwIO (userError ("cannot read the peers or addresses of " <> Text.unpack wgname <> ", or a declared key file"))
                    Just (declared, dump, addrs) ->
                        case planPrune dedicated declared dump addrs of
                            PruneRefused why -> throwIO (userError (Text.unpack why))
                            PruneRemove ks -> mapM_ remove ks
            }
  where
    wgname = dedicated.dedicatedName
    r' cmd = contramap (RunWg cmd) r
    remove k = let cmd = RemovePeer wgname k in untrackedExec wgcommand cmd "" (r' cmd)
    keydep (PeerKeyFile key path) = run key path
    keydep (PeerKeyValue _) = realNoop
    peerKeyNote (PeerKeyFile _ path) = "declared peer key file " <> Text.pack path
    peerKeyNote (PeerKeyValue v) = "declared peer " <> Text.strip v
    resolveKey (PeerKeyFile _ path) = Text.strip <$> Text.readFile path
    resolveKey (PeerKeyValue v) = pure (Text.strip v)
    -- Nothing when anything could not be read. The dump stays in memory,
    -- never in a reason.
    observe :: IO (Maybe (Set.Set B64PubKey, Text, Text))
    observe = do
        keys <- try (traverse resolveKey pkeys) :: IO (Either IOException [B64PubKey])
        case keys of
            Left _ -> pure Nothing
            Right ks -> do
                (dcode, dout, _) <- readCreateProcessWithExitCode (prepare wgcommand (ShowDump wgname)) ""
                (acode, aout, _) <- readCreateProcessWithExitCode (proc "ip" ["-o", "-4", "address", "show", "dev", Text.unpack wgname]) ""
                pure $ case (dcode, acode) of
                    (ExitSuccess, ExitSuccess) -> Just (Set.fromList ks, Text.decodeUtf8 dout, Text.decodeUtf8 aout)
                    _ -> Nothing

-- | What 'peersExactly' would do, from what it read.
data PrunePlan
    = -- | The interface is not provably the dedicated one: touch nothing.
      PruneRefused Text
    | -- | The undeclared peers' public keys, in dump order (empty: nothing to do).
      PruneRemove [B64PubKey]
    deriving (Eq, Show)

{- | The plan from @wg show IF dump@ and @ip -o -4 address show dev IF@ output
(split out so it can be tested on fixtures). The interface line (4
tab-separated fields: private key, public key, listen port, fwmark) must
carry the declared listen port and the addresses must list the declared
address; peer lines (8 fields) whose public key is not declared are to be
removed. A reason never quotes the dump beyond the listen port and public
keys.
-}
planPrune :: DedicatedIface -> Set.Set B64PubKey -> Text -> Text -> PrunePlan
planPrune dedicated declared dump addrs =
    case [port | [_, _, port, _] <- rows] of
        [] -> PruneRefused ("no interface line in the dump of " <> wgname)
        port : _
            | port /= declaredPort ->
                PruneRefused (wgname <> " listens on " <> port <> ", not the declared " <> declaredPort <> ": not the dedicated interface")
            | nettxt dedicated.dedicatedAddress `notElem` concatMap Text.words (Text.lines addrs) ->
                PruneRefused (wgname <> " does not carry the declared address " <> nettxt dedicated.dedicatedAddress <> ": not the dedicated interface")
            | otherwise ->
                PruneRemove [k | [k, _, _, _, _, _, _, _] <- rows, k `Set.notMember` declared]
  where
    wgname = dedicated.dedicatedName
    declaredPort = Text.pack (show dedicated.dedicatedListenPort)
    rows = Text.splitOn "\t" <$> filter (not . Text.null) (Text.lines dump)

-- | The 'check' verdict for a 'PrunePlan'.
pruneCheck :: PrunePlan -> CheckResult
pruneCheck (PruneRefused why) = Failure why
pruneCheck (PruneRemove []) = Success
pruneCheck (PruneRemove ks) =
    Failure (Text.pack (show (length ks)) <> " undeclared peer(s): " <> Text.intercalate ", " ks)

-------------------------------------------------------------------------------

{- | How 'followEndpointWith' decides and looks up: the age past which a
session is stale, the resolver, and the clock. 'defaultFollowOptions' is
@wireguard-tools@' @reresolve-dns.sh@ rule (135 s) with the system resolver
and the wall clock; tests swap them.
-}
data FollowOptions = FollowOptions
    { followStaleAfter :: Int
    -- ^ seconds since the peer's latest handshake (a live session rekeys
    -- about every 120 s), past which its name is looked up again
    , followResolve :: Text -> Int -> IO (Either Text [Endpoint])
    -- ^ host name and port to endpoints, rendered as @wg show ... dump@
    -- prints them (@A.B.C.D:P@, @[V6]:P@), or why the lookup failed
    , followClock :: IO Int
    -- ^ now, in seconds since the epoch (the dump's handshake unit)
    }

defaultFollowOptions :: FollowOptions
defaultFollowOptions = FollowOptions 135 resolveEndpoint (floor <$> getPOSIXTime)

{- | The system resolver (@getaddrinfo@, so @\/etc\/hosts@ and the resolver
@wg@ itself uses), for UDP, each answer rendered numerically. A failure is
reported by the name alone.
-}
resolveEndpoint :: Text -> Int -> IO (Either Text [Endpoint])
resolveEndpoint host port = do
    answers <- try (Net.getAddrInfo (Just Net.defaultHints{Net.addrSocketType = Net.Datagram}) (Just (Text.unpack host)) (Just (show port)))
    case answers of
        Left (_ :: IOException) -> pure (Left ("cannot look up " <> host))
        Right (ais :: [Net.AddrInfo]) -> Right . nub . concat <$> mapM (render . Net.addrAddress) ais
  where
    render addr = do
        named <- try (Net.getNameInfo [Net.NI_NUMERICHOST, Net.NI_NUMERICSERV] True False addr)
        pure $ case (named, addr) of
            (Right (Just h, _), Net.SockAddrInet6{}) -> ["[" <> Text.pack h <> "]:" <> Text.pack (show port)]
            (Right (Just h, _), _) -> [Text.pack h <> ":" <> Text.pack (show port)]
            (Left (_ :: IOException), _) -> []
            _ -> []

{- | Re-resolves a peer's endpoint __name__ while its session is stale, the
rule of @wireguard-tools@' @reresolve-dns.sh@: kernel WireGuard looks an
endpoint name up once, when it is set, so a peer that moved to another
address is never followed by the interface alone.

* 'check': the peer's latest handshake (from @wg show IF dump@) younger
  than 135 s is 'Success' without asking DNS. Older (or none, or no endpoint
  yet), the name is looked up: 'Success' when an answer is the address in
  use (a name with several addresses does not flap), 'Failure' naming both
  when none is. A failed or empty lookup, an unreadable dump, a key file not
  there yet or the peer not on the interface are 'Unknown' (the peer node
  puts the peer there; this node only moves its endpoint).
* 'up' decides again from a fresh read and, only when the name now gives
  another address, runs @wg set IF peer KEY endpoint NAME:PORT@ (WireGuard
  resolves it, takes the first answer, and roams there; the next packet
  out, e.g. the keepalive, starts a handshake). Fresh or holding, it does
  nothing. It throws when the dump cannot be read, the peer is not there or
  the name cannot be looked up while the session is stale (the address in
  use is kept).
* 'down' does nothing: the endpoint goes with the peer (its node's @down@).

Nothing secret is read: the dump's first line (the interface's private
key) is never kept in a reason, which names the endpoint, the address in
use, the name's answers and the handshake's age only.

Add it after the peer node it follows (the caller injects the edge). Only
a host-name endpoint is followed; for a literal, 'check' is 'Success' and
'up' does nothing.
-}
followEndpoint ::
    Reporter Report ->
    Track' (Binary "wg") ->
    WgName ->
    PeerKey ->
    Endpoint ->
    Op
followEndpoint = followEndpointWith defaultFollowOptions

followEndpointWith ::
    FollowOptions ->
    Reporter Report ->
    Track' (Binary "wg") ->
    WgName ->
    PeerKey ->
    Endpoint ->
    Op
followEndpointWith opts r wg wgname pkey ep =
    op "wireguard-peer-endpoint-follow" (deps [justInstall wg, keydep]) $ \actions ->
        actions
            { help = "follow " <> ep <> " for a peer on " <> wgname
            , notes =
                [ "looked up again when the peer's latest handshake is older than "
                    <> Text.pack (show opts.followStaleAfter)
                    <> " s; the endpoint is set again when the name no longer gives the address in use"
                , case pkey of
                    PeerKeyFile _ path -> "peer key file " <> Text.pack path
                    PeerKeyValue v -> "peer " <> Text.strip v
                ]
            , ref = case pkey of
                PeerKeyFile _ path -> mkRef "wg-peer-endpoint-follow" (wgname, path)
                PeerKeyValue v -> mkRef "wg-peer-endpoint-follow-value" (wgname, Text.strip v)
            , check = followCheck <$> observe
            , up =
                observe >>= \case
                    FollowMove _ _ -> do
                        k <- resolveKey
                        let cmd = SetEndpoint wgname k ep
                        untrackedExec wgcommand cmd "" (r' cmd)
                    FollowLookupFailed why -> throwIO (userError (Text.unpack (why <> "; the endpoint in use on " <> wgname <> " is kept")))
                    FollowNoPeer -> throwIO (userError ("the peer followed at " <> Text.unpack ep <> " is not on " <> Text.unpack wgname))
                    FollowUnreadable -> throwIO (userError ("cannot read the peers of " <> Text.unpack wgname <> ", or the peer's key file"))
                    _ -> pure ()
            }
  where
    r' cmd = contramap (RunWg cmd) r
    keydep = case pkey of
        PeerKeyFile key path -> run key path
        PeerKeyValue _ -> realNoop
    resolveKey = case pkey of
        PeerKeyFile _ path -> Text.strip <$> Text.readFile path
        PeerKeyValue v -> pure (Text.strip v)
    observe :: IO FollowPlan
    observe = case splitEndpoint ep of
        Nothing -> pure FollowLiteral
        Just _ | isIpLiteralEndpoint ep -> pure FollowLiteral
        Just (host, port) -> do
            key <- try resolveKey
            case key of
                Left (_ :: IOException) -> pure FollowUnreadable
                Right k -> do
                    (code, out, _) <- readCreateProcessWithExitCode (prepare wgcommand (ShowDump wgname)) ""
                    case code of
                        ExitFailure _ -> pure FollowUnreadable
                        ExitSuccess -> do
                            now <- opts.followClock
                            case peerSession k (Text.decodeUtf8 out) of
                                Nothing -> pure FollowNoPeer
                                Just s
                                    | not (sessionStale opts.followStaleAfter now s) -> pure (FollowFresh (now - s.sessionHandshake))
                                    | otherwise -> followVerdict ep s <$> opts.followResolve host port

-- | A peer's endpoint in use (@Nothing@ for the dump's @(none)@) and its latest handshake (@0@: never).
data Session = Session
    { sessionEndpoint :: Maybe Endpoint
    , sessionHandshake :: Int
    }
    deriving (Eq, Show)

-- | What 'followEndpoint' read and decided.
data FollowPlan
    = -- | The endpoint is an address: nothing to follow.
      FollowLiteral
    | -- | The dump or the key file could not be read.
      FollowUnreadable
    | -- | The peer is not on the interface.
      FollowNoPeer
    | -- | The latest handshake is this many seconds old: not stale, DNS not asked.
      FollowFresh Int
    | -- | Stale, and the name still gives the address in use.
      FollowHolds Endpoint
    | -- | Stale, and the name gives other addresses than the one in use.
      FollowMove (Maybe Endpoint) [Endpoint]
    | -- | Stale, and the lookup failed or gave nothing.
      FollowLookupFailed Text
    deriving (Eq, Show)

-- | The 'check' verdict for a 'FollowPlan'.
followCheck :: FollowPlan -> CheckResult
followCheck p = case p of
    FollowLiteral -> Success
    FollowFresh _ -> Success
    FollowHolds _ -> Success
    FollowMove inUse answers ->
        Failure
            ( "the name now gives "
                <> Text.intercalate ", " answers
                <> ", not the address in use ("
                <> maybe "none" id inUse
                <> ")"
            )
    FollowLookupFailed _ -> Unknown
    FollowNoPeer -> Unknown
    FollowUnreadable -> Unknown

-- | The session of the peer with this public key, from @wg show IF dump@ (peer lines only).
peerSession :: B64PubKey -> Text -> Maybe Session
peerSession k dump =
    case [(endpoint, hs) | [pk, _, endpoint, _, hs, _, _, _] <- Text.splitOn "\t" <$> Text.lines dump, pk == k] of
        (endpoint, hs) : _ ->
            Just
                Session
                    { sessionEndpoint = if endpoint == "(none)" then Nothing else Just endpoint
                    , sessionHandshake = maybe 0 id (readMaybe (Text.unpack hs))
                    }
        [] -> Nothing

-- | No handshake yet, no endpoint yet, or the latest one at least @after@ seconds old.
sessionStale :: Int -> Int -> Session -> Bool
sessionStale after now s =
    s.sessionHandshake == 0 || s.sessionEndpoint == Nothing || now - s.sessionHandshake >= after

{- | A stale session's verdict from the name's answers: holds when one of
them is the address in use, moves otherwise; a failed or empty lookup keeps
the address in use.
-}
followVerdict :: Endpoint -> Session -> Either Text [Endpoint] -> FollowPlan
followVerdict ep s answers = case answers of
    Left why -> FollowLookupFailed why
    Right [] -> FollowLookupFailed ("no address for " <> ep)
    Right as
        | maybe False (`elem` as) s.sessionEndpoint -> FollowHolds (maybe "" id s.sessionEndpoint)
        | otherwise -> FollowMove s.sessionEndpoint as

-- | @host:port@ split at the last colon, the port in range; a bracketed IPv6 literal keeps its brackets.
splitEndpoint :: Endpoint -> Maybe (Text, Int)
splitEndpoint e =
    let (h, port) = Text.breakOnEnd ":" e
        host = Text.dropEnd 1 h
     in case readMaybe (Text.unpack port) of
            Just p | not (Text.null host), Text.all (`elem` ("0123456789" :: String)) port, p >= 1, p <= 65535 -> Just (host, p)
            _ -> Nothing
