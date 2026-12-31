{- | Knowing an ssh host before the first connection to it, instead of
accepting whatever key answers.

Three nodes, in this order, around "Salmon.Builtin.Nodes.Keys".@signHostKey@:

1. 'hostKeyFile' writes the host's /public/ key here, read over a channel
   that is not the network path to the host (a cloud's API, see
   "Salmon.Builtin.Nodes.Gcp.SshAccess".@readGuestHostKey@; a file somebody
   checked).
2. @Keys.signHostKey@ signs it; the CA's private key stays on this machine.
3. 'installedHostCertificate' puts the certificate on the host, over a
   connection that accepts exactly the key of step 1 ('pinnedClientOpts').

From then on a client needs one @\@cert-authority@ line ('caKnownHosts') and
connects with 'caClientOpts'.

__The name, not the address.__ Every connection made here checks the host
under a name the caller chose (@HostKeyAlias@), which is the certificate's
principal. An address is given to another machine sooner or later; that
machine has a certificate for its own name, so it is refused under this one.

__Nothing falls back.__ There is no path from "could not verify" to
@accept-new@: an unread key, a host with another key, a certificate that ran
out are all failures of a node, and what stands on it is not run.

__What it does not do.__ A certificate is good until it expires, even for a
machine that was deleted: who has kept the old machine's private host key (a
disk image, a snapshot) can pass for its name until then. That is what the
short validity of @Keys.defaultHostCertValidity@ is for; nothing is revoked.
-}
module Salmon.Builtin.Nodes.SshHostCertificate (
    -- * How a client connects
    caClientOpts,
    pinnedClientOpts,

    -- * The nodes
    HostKeyFile (..),
    hostKeyFile,
    CaKnownHosts (..),
    caKnownHosts,
    Installation (..),
    installedHostCertificate,

    -- * Errors
    HostIdentityError (..),

    -- * Pieces, for tests
    caLine,
    pinnedLine,
    installScript,
    remoteCertificatePath,
) where

import Control.Concurrent (threadDelay)
import Control.Exception (Exception, IOException, throwIO, try)
import Control.Monad (unless, when)
import qualified Data.ByteString as ByteString
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Text.Encoding.Error as Text
import System.Directory (createDirectoryIfMissing)
import System.Exit (ExitCode (..))
import System.FilePath (takeDirectory)

import Salmon.Actions.UpDown (CheckResult (..))
import Salmon.Builtin.Extension
import qualified Salmon.Builtin.Nodes.Bootstrap as Bootstrap
import qualified Salmon.Builtin.Nodes.Filesystem as FS
import Salmon.Builtin.Nodes.Gcp.SshAccess (ProbePolicy (..), SshEndpoint (..), SshUnreachable (..), waitSshReachable)
import qualified Salmon.Builtin.Nodes.Keys as Keys
import Salmon.Builtin.Nodes.Keys.Certificate (PublicKey (..), parsePublicKey, renderPublicKey)
import Salmon.Builtin.Nodes.SecretDelivery (Elevation (..), remoteCommand)
import qualified Salmon.Builtin.Nodes.Ssh as Ssh
import Salmon.Op.Ref

-- | Why a host's identity could not be settled. Never holds a key.
newtype HostIdentityError = HostIdentityError Text

instance Show HostIdentityError where
    show (HostIdentityError why) = Text.unpack why

instance Exception HostIdentityError

-------------------------------------------------------------------------------

{- | These options, but the host must present a certificate of the CA in this
known-hosts file ('caKnownHosts'), for this name.

The strictness goes through 'Ssh.optExtra', and 'Ssh.optKnownHosts' is
emptied: that field means @accept-new@, and ssh keeps the first value it is
given. Every other place ssh would take a host key, or a connection already
made, from is shut (the system's file, DNS, an operator's
@KnownHostsCommand@, @ControlPath@, or exception for localhost).
-}
caClientOpts :: FilePath -> Text -> Ssh.ClientOpts -> Ssh.ClientOpts
caClientOpts = strictOpts

-- | 'caClientOpts' for a file holding the one key ('pinnedLine').
pinnedClientOpts :: FilePath -> Text -> Ssh.ClientOpts -> Ssh.ClientOpts
pinnedClientOpts = strictOpts

strictOpts :: FilePath -> Text -> Ssh.ClientOpts -> Ssh.ClientOpts
strictOpts file name opts =
    opts
        { Ssh.optKnownHosts = Nothing
        , Ssh.optExtra =
            [ ("StrictHostKeyChecking", "yes")
            , ("UserKnownHostsFile", file)
            , ("GlobalKnownHostsFile", "/dev/null")
            , ("KnownHostsCommand", "none")
            , ("VerifyHostKeyDNS", "no")
            , ("UpdateHostKeys", "no")
            , ("NoHostAuthenticationForLocalhost", "no")
            , ("ControlPath", "none")
            , ("HostKeyAlias", Text.unpack name)
            ]
                <> opts.optExtra
        }

-- | The known-hosts line trusting a CA for one name.
caLine :: Text -> PublicKey -> Text
caLine name ca = "@cert-authority " <> name <> " " <> renderPublicKey ca

-- | The known-hosts line trusting one key for one name.
pinnedLine :: Text -> PublicKey -> Text
pinnedLine name key = name <> " " <> renderPublicKey key

-------------------------------------------------------------------------------

data HostKeyFile = HostKeyFile
    { hkfHost :: Text
    -- ^ whose key, for people
    , hkfSource :: Text
    -- ^ where it is read, for people
    , hkfRead :: IO (Either Text PublicKey)
    -- ^ the channel must be one the network between here and the host has no
    -- say in: everything after this node believes what it says
    , hkfPolicy :: ProbePolicy
    -- ^ a machine just created has not said its key yet
    , hkfPath :: FilePath
    }

{- | A host's public key, read and written here.

@check@ reads it again and compares: a machine made again under the name has
another key, and everything that rests on the old one has to be redone. A
read that fails is 'Unknown'; @up@ then asks until the policy runs out, and
throws. @down@ removes the file, and the known-hosts file
'installedHostCertificate' made of it.
-}
hostKeyFile :: HostKeyFile -> Op
hostKeyFile k =
    op "ssh-host-key-file" (deps [FS.dir (FS.Directory (takeDirectory k.hkfPath))]) $ \actions ->
        actions
            { help = "reads the ssh host key of " <> k.hkfHost
            , notes = ["from: " <> k.hkfSource]
            , ref = mkRef "ssh-host-key-file" k.hkfPath
            , check = do
                now <- k.hkfRead
                have <- readText k.hkfPath
                pure $ case now of
                    Left _ -> Unknown
                    Right key
                        | have == Just (line key) -> Success
                        | otherwise -> Failure (Text.pack k.hkfPath <> " is not the host key of " <> k.hkfHost)
            , up = do
                key <- go k.hkfPolicy.probeAttempts "it was never asked"
                writeIfDifferent k.hkfPath (line key)
            , down = FS.removeFileIfPresent k.hkfPath >> FS.removeFileIfPresent (pinnedPath k.hkfPath)
            }
  where
    line key = renderPublicKey key <> "\n"

    go :: Int -> Text -> IO PublicKey
    go left why
        | left <= 0 = throwIO (HostIdentityError ("the ssh host key of " <> k.hkfHost <> " could not be read from " <> k.hkfSource <> ": " <> why))
        | otherwise =
            k.hkfRead >>= \r -> case r of
                Right key -> pure key
                Left e -> do
                    when (left > 1) $ threadDelay k.hkfPolicy.probeDelayMicros
                    go (left - 1) e

data CaKnownHosts = CaKnownHosts
    { ckhName :: Text
    , ckhCaPublicKey :: FilePath
    , ckhPath :: FilePath
    }
    deriving (Eq, Show)

{- | A known-hosts file of one line, trusting the CA for one name. Another CA
key in 'ckhCaPublicKey' has it written again. The caller injects what makes
that key.
-}
caKnownHosts :: CaKnownHosts -> Op
caKnownHosts c =
    op "ssh-ca-known-hosts" (deps [FS.dir (FS.Directory (takeDirectory c.ckhPath))]) $ \actions ->
        actions
            { help = "trusts an SSH CA for the host " <> c.ckhName
            , notes = ["CA: " <> Text.pack c.ckhCaPublicKey]
            , ref = mkRef "ssh-ca-known-hosts" c.ckhPath
            , check = do
                want <- wanted
                have <- readText c.ckhPath
                pure $ case (want, have) of
                    (Right w, Just h) | w == h -> Success
                    (Left why, _) -> Failure why
                    _ -> Failure (Text.pack c.ckhPath <> " does not trust this CA for " <> c.ckhName)
            , up = wanted >>= either (throwIO . HostIdentityError) (writeIfDifferent c.ckhPath)
            , down = FS.removeFileIfPresent c.ckhPath
            }
  where
    wanted = fmap ((<> "\n") . caLine c.ckhName) <$> Keys.readKeyFile parsePublicKey c.ckhCaPublicKey

-------------------------------------------------------------------------------

data Installation = Installation
    { insRemote :: Ssh.Remote
    -- ^ a login that may run @sudo -n@
    , insPort :: Int
    , insClient :: Ssh.ClientOpts
    -- ^ how to authenticate; what it says of known hosts is replaced
    , insName :: Text
    -- ^ the certificate's principal
    , insCertificate :: Keys.HostCertificate
    , insKnownHosts :: FilePath
    -- ^ 'caKnownHosts'' file
    , insPolicy :: ProbePolicy
    -- ^ how long to wait for the host to let the login in
    }

{- | The host's certificate, on the host and served by its sshd.

@check@ connects as every later client will, trusting the CA alone, and reads
the installed file through that connection: it answers "yes" only when the
host proved itself with a certificate and holds the newest one. @up@ connects
to the one key 'hostKeyFile' wrote, places the certificate next to the host
key, names it in @sshd_config@ (first line, so not inside a @Match@), has
@sshd -t@ read the result before it replaces the old one, reloads sshd
(running sessions stay), then connects as @check@ does and throws if that
fails.

No @down@: the certificate is of no use without the host's key.
-}
installedHostCertificate :: Installation -> Op
installedHostCertificate i =
    op "ssh-host-certificate" nodeps $ \actions ->
        actions
            { help = "gives " <> i.insRemote.remoteHost <> " its ssh host certificate"
            , notes = ["known as " <> i.insName]
            , ref = mkRef "ssh-host-certificate" (i.insRemote.remoteHost, i.insPort, i.insName)
            , check = checkIt
            , up = upIt
            }
  where
    certFile = Keys.hostCertificatePath i.insCertificate
    byCa = withPort (caClientOpts i.insKnownHosts i.insName i.insClient)
    pinFile = pinnedPath i.insCertificate.hostCertPublicKey
    pinned = withPort (pinnedClientOpts pinFile i.insName i.insClient)
    withPort o = o{Ssh.optExtra = o.optExtra <> [("Port", show i.insPort), ("ConnectTimeout", "10")]}
    readHostKey = Keys.readKeyFile parsePublicKey i.insCertificate.hostCertPublicKey

    checkIt = do
        key <- readHostKey
        mine <- readText certFile
        case (key, mine) of
            (Left why, _) -> pure (Failure why)
            (_, Nothing) -> pure (Failure ("missing: " <> Text.pack certFile))
            (Right k, Just m) -> do
                (code, out, err) <- Bootstrap.onTarget byCa i.insRemote ("cat " <> remoteCertificatePath k) ""
                pure $ case code of
                    ExitSuccess
                        | Text.strip (lenient out) == Text.strip m -> Success
                        | otherwise -> Failure (i.insName <> " has another certificate than the one here")
                    ExitFailure _ -> Failure (i.insName <> " did not prove itself with a certificate: " <> said err)

    upIt = do
        key <- readHostKey >>= orThrow
        bytes <- ByteString.readFile certFile
        writeIfDifferent pinFile (pinnedLine i.insName key <> "\n")
        reachable pinned i.insPolicy >>= either (refuse . notThatKey) pure
        (code, _, err) <- Bootstrap.onTarget pinned i.insRemote (Text.pack (remoteCommand WithSudo (installScript (remoteCertificatePath key)))) bytes
        unless (code == ExitSuccess) $
            refuse ("installing the host certificate of " <> i.insName <> " failed: " <> said err)
        -- sshd is starting again: a few seconds
        reachable byCa (ProbePolicy 10 1000000) >>= either (refuse . notServed) pure

    reachable opts policy =
        either (Left . (.unreachableLastError)) Right
            <$> waitSshReachable policy (SshEndpoint (Just i.insRemote.remoteUser) i.insRemote.remoteHost i.insPort opts)

    notThatKey err
        | Ssh.isHostKeyMismatch err = "what answers at " <> i.insRemote.remoteHost <> " does not have the host key that " <> i.insName <> " was read to have; nothing was sent to it: " <> err
        | otherwise = i.insName <> " did not let the login in: " <> err
    notServed err = i.insName <> " has its certificate and does not prove itself with it: " <> err

    refuse = throwIO . HostIdentityError
    orThrow = either refuse pure
    said = Text.strip . Text.takeEnd 2000 . lenient

-- | The known-hosts file trusting the one key in this file.
pinnedPath :: FilePath -> FilePath
pinnedPath publicKey = publicKey <> ".known_hosts"

-- | Where sshd looks for the certificate of its key of this type.
remoteCertificatePath :: PublicKey -> Text
remoteCertificatePath k = "/etc/ssh/ssh_host_" <> short <> "_key-cert.pub"
  where
    short
        | k.publicKeyType == "ssh-ed25519" = "ed25519"
        | k.publicKeyType == "ssh-rsa" = "rsa"
        | otherwise = "ecdsa"

{- | Run as root on the host with the certificate on standard input. A
certificate cut short, or a configuration sshd would not start with, leaves
sshd as it was.
-}
installScript :: Text -> Text
installScript cert =
    Text.intercalate
        "\n"
        [ "set -eu"
        , "PATH=$PATH:/usr/sbin:/sbin"
        , "cert=" <> cert
        , "conf=$(readlink -f /etc/ssh/sshd_config)"
        , "t=$(mktemp \"$cert.XXXXXX\")"
        , "c="
        , "trap 'rm -f \"$t\" ${c:+\"$c\"}' EXIT"
        , "cat > \"$t\""
        , "ssh-keygen -L -f \"$t\" > /dev/null"
        , "chmod 644 \"$t\""
        , "mv -f \"$t\" \"$cert\""
        , "if ! grep -qxF \"HostCertificate $cert\" \"$conf\"; then"
        , "  c=$(mktemp \"$conf.XXXXXX\")"
        , "  cp -p \"$conf\" \"$c\""
        , "  { printf 'HostCertificate %s\\n' \"$cert\"; cat \"$conf\"; } > \"$c\""
        , "  sshd -t -f \"$c\""
        , "  mv -f \"$c\" \"$conf\""
        , "fi"
        , "sshd -t"
        , "if [ -d /run/systemd/system ]; then"
        , "  systemctl reload ssh 2> /dev/null || systemctl reload sshd"
        , "else"
        , "  kill -HUP \"$(cat /run/sshd.pid)\""
        , "fi"
        ]

-------------------------------------------------------------------------------

lenient :: ByteString.ByteString -> Text
lenient = Text.decodeUtf8With Text.lenientDecode

readText :: FilePath -> IO (Maybe Text)
readText path = do
    r <- try (ByteString.readFile path) :: IO (Either IOException ByteString.ByteString)
    pure (either (const Nothing) (Just . lenient) r)

writeIfDifferent :: FilePath -> Text -> IO ()
writeIfDifferent path t = do
    have <- readText path
    unless (have == Just t) $ do
        createDirectoryIfMissing True (takeDirectory path)
        FS.writeFileWith FS.noOwnership path (Text.encodeUtf8 t)
