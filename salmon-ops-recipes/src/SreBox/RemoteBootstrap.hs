{-# LANGUAGE DeriveGeneric #-}

{- | A salmon binary run on a machine that has nothing of salmon's yet: from
one @run up@ on the operator's machine, over the operator's own ssh access.

Three steps, each waiting for the one before:

1. __ready__: ssh gets in without asking anything, and the login may use
   @sudo@ without a password (nothing is asked of a login that is @root@).
   Otherwise the run ends here, with nothing sent;
2. __the binary__ for the target's architecture, sent and verified
   ("Salmon.Builtin.Nodes.Bootstrap"); not sent again when it is there;
3. __the call__: that binary's @run up@ under @sudo@, with the directive on
   its standard input. Its reports are told here as they happen, and its
   failure is this node's.

The target needs an sshd, a POSIX shell with the usual file tools, and
@sudo@. The binary should be static, or built against a libc no newer than
the target's.

Nothing is typed there and nothing is asked here (@BatchMode@): an unknown
host key or a key that needs a passphrase and has no agent is a failure that
says so.
-}
module SreBox.RemoteBootstrap (
    Destination (..),
    destination,
    parseLogin,
    parseSshOption,
    clientOpts,
    runThere,
    Options (..),
    defaultOptions,
    runThereWith,
    deliveredBeside,
    Report (..),
    describeReport,

    -- * Pieces, for tests
    readyScript,
    interpretReady,
) where

import Control.Exception (throwIO)
import Data.Aeson (FromJSON, ToJSON, encode)
import Data.ByteString (ByteString)
import qualified Data.ByteString.Lazy as LByteString
import Data.Char (isAlphaNum, isAscii)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Text.Encoding.Error as Text
import GHC.Generics (Generic)
import System.Exit (ExitCode (..))

import qualified Salmon.Builtin.CommandLine as CLI
import Salmon.Builtin.Extension
import qualified Salmon.Builtin.Nodes.Binary as Binary
import qualified Salmon.Builtin.Nodes.Bootstrap as Bootstrap
import qualified Salmon.Builtin.Nodes.Debian.OS as Debian
import Salmon.Builtin.Nodes.Debian.Package (packagesKept)
import Salmon.Builtin.Nodes.SecretDelivery (shellQuote)
import qualified Salmon.Builtin.Nodes.Self as Self
import qualified Salmon.Builtin.Nodes.Ssh as Ssh
import Salmon.Op.OpGraph (inject)
import Salmon.Op.Ref (mkRef)
import Salmon.Op.Track (Tracked (..), trackedGraph)
import Salmon.Reporter

-- | The machine to reach, how, and which binaries there are for it.
data Destination = Destination
    { dest_user :: Text
    , dest_host :: Text
    , dest_identity :: Maybe FilePath
    -- ^ a private key's path on this machine. ssh's own choice without.
    , dest_known_hosts :: Maybe FilePath
    -- ^ a known-hosts file to use instead of the operator's, which a host
    -- not in it yet is added to
    , dest_ssh_options :: [(Text, Text)]
    -- ^ @ssh_config@ options, @Port@ for instance
    , dest_binaries :: Bootstrap.Binaries
    }
    deriving (Eq, Show, Generic)

instance ToJSON Destination
instance FromJSON Destination

-- | Reached as the operator's ssh would.
destination :: (Text, Text) -> Bootstrap.Binaries -> Destination
destination (user, host) = Destination user host Nothing Nothing []

-- | @USER\@HOST@. Both end up in an ssh command line.
parseLogin :: Text -> Either Text (Text, Text)
parseLogin t = case Text.breakOn "@" t of
    (user, rest)
        | Just ('@', host) <- Text.uncons rest
        , word "._-" user
        , word "._-:%" host ->
            Right (user, host)
    _ -> Left ("expected USER@HOST, got " <> Text.pack (show t))
  where
    word extra w =
        not (Text.null w)
            && Text.take 1 w /= "-"
            && Text.all (\c -> isAscii c && (isAlphaNum c || c `elem` (extra :: String))) w

-- | @KEY=VALUE@.
parseSshOption :: Text -> Either Text (Text, Text)
parseSshOption t = case Text.breakOn "=" t of
    (key, rest)
        | not (Text.null key)
        , Text.all (\c -> isAscii c && isAlphaNum c) key
        , Just (_, value) <- Text.uncons rest
        , not (Text.null value) ->
            Right (key, value)
    _ -> Left ("expected KEY=VALUE, got " <> Text.pack (show t))

{- | ssh keeps the first value given for an option, so the operator's come
before the defaults here.
-}
clientOpts :: Destination -> Ssh.ClientOpts
clientOpts d =
    Ssh.ClientOpts
        { Ssh.optIdentity = d.dest_identity
        , Ssh.optKnownHosts = d.dest_known_hosts
        , Ssh.optExtra =
            [(Text.unpack k, Text.unpack v) | (k, v) <- d.dest_ssh_options]
                <> [("BatchMode", "yes"), ("ConnectTimeout", "15"), ("ServerAliveInterval", "15"), ("ServerAliveCountMax", "4")]
        }

data Report
    = -- | ssh and sudo both answer
      Ready !Text
    | -- | ssh answers, and sudo is not needed
      Answers !Text
    | RunBootstrap !Bootstrap.Report
    | RunSelf !Self.Report
    deriving (Show)

-- | One line for a person, for the reports that are about progress.
describeReport :: Report -> Maybe Text
describeReport rep = case rep of
    Ready login -> Just (login <> " answers and can use sudo")
    Answers login -> Just (login <> " answers")
    RunBootstrap (Bootstrap.Probed _ p) -> Just ("the target is " <> Bootstrap.platformName p)
    RunBootstrap (Bootstrap.Sending _ path size _) -> Just ("sending " <> Text.pack path <> " (" <> Text.pack (show (size `div` 1000000)) <> " MB)")
    RunBootstrap (Bootstrap.Placed _ name) -> Just ("in place and verified: " <> name)
    RunBootstrap (Bootstrap.Pruned _ _) -> Nothing
    RunSelf _ -> Nothing

{- | Runs a directive's graph on a destination, under root there, with the
binary of this name. The node returned is the call.
-}
runThere ::
    forall directive.
    (ToJSON directive, FromJSON directive) =>
    Reporter Report ->
    -- | the binary's name there
    Text ->
    Destination ->
    -- | what the directive stands for there: shown by @run dag@
    Track' directive ->
    directive ->
    Op
runThere = runThereWith defaultOptions

data Options directive = Options
    { there_as_root :: Bool
    -- ^ under @sudo@ for a login that is not @root@; else as the login
    , there_binaries :: [(Text, Bootstrap.Binaries)]
    -- ^ other binaries to deliver before the call, by the name 'deliveredBeside' is given
    , there_down :: Maybe directive
    -- ^ what @run down@ here runs @run down@ of there; nothing without
    , there_before :: [Op]
    -- ^ what the call waits for besides: files to send there, say. They wait
    -- for the probe, so that nothing is sent to a machine that is not ready.
    }

-- | As root, nothing else to deliver, and nothing taken back.
defaultOptions :: Options directive
defaultOptions = Options True [] Nothing []

{- | The file name of one of 'there_binaries' on the target, in the directory
of the binary called there.
-}
deliveredBeside :: Text -> Text
deliveredBeside = ("with-" <>)

runThereWith ::
    forall directive.
    (ToJSON directive, FromJSON directive) =>
    Options directive ->
    Reporter Report ->
    Text ->
    Destination ->
    Track' directive ->
    directive ->
    Op
runThereWith o r name d simulate directive =
    packagesKept $ foldl inject takenBack ([delivered delivery, ready] <> [delivered (deliver (deliveredBeside n) bins) | (n, bins) <- o.there_binaries] <> map (`inject` ready) o.there_before)
  where
    opts = clientOpts d
    login = Self.Remote d.dest_user d.dest_host
    rSelf = contramap RunSelf r
    sudo = o.there_as_root && needsSudo d
    ready = readyNode r sudo d

    deliver :: Text -> Bootstrap.Binaries -> Tracked' Self.RemoteSelf
    deliver n binaries =
        Bootstrap.deliverBinary opts (contramap RunBootstrap r) rSelf (Bootstrap.Bootstrap n remoteDir login binaries Nothing)

    delivery :: Tracked' Self.RemoteSelf
    delivery = deliver name d.dest_binaries

    -- the directory's node is the delivery's predecessor, hence declared
    -- again (the same node, by its ref) as waiting for the probe too
    delivered :: Tracked' Self.RemoteSelf -> Op
    delivered t =
        foldl
            inject
            (trackedGraph t `inject` ready)
            [dir `inject` ready | dir <- Self.uploadDirectory opts rSelf login remoteDir]

    call :: Tracked' (Self.RemoteCall directive)
    call =
        Self.callSelfOpts
            Self.CallOpts{Self.callClient = opts, Self.callAsSudo = sudo, Self.callOutput = Self.RemoteReports}
            rSelf
            Ssh.preExistingRemoteMachine
            delivery.obj
            simulate
            CLI.Up
            directive

    takenBack :: Op
    takenBack = case o.there_down of
        Nothing -> trackedGraph call
        Just back -> amendNode (\ext -> ext{down = downThere back}) (trackedGraph call)

    downThere :: directive -> IO ()
    downThere back = do
        let command = Text.unwords (["exec"] <> ["sudo -n" | sudo] <> [shellQuote (Text.pack (delivery.obj.selfRemotePath)), "run", "down"])
        (code, out, err) <- Bootstrap.onTarget opts (Ssh.Remote d.dest_user d.dest_host) command (LByteString.toStrict (encode back))
        case code of
            ExitSuccess -> pure ()
            ExitFailure n ->
                throwIO . Bootstrap.BootstrapError $
                    "run down on " <> d.dest_host <> " failed (exit " <> Text.pack (show n) <> "): " <> Text.strip (Text.takeEnd 2000 (lenient out <> lenient err))

lenient :: ByteString -> Text
lenient = Text.decodeUtf8With Text.lenientDecode

-- | In the login's home.
remoteDir :: FilePath
remoteDir = "tmp"

needsSudo :: Destination -> Bool
needsSudo d = d.dest_user /= "root"

{- | Asks, each time: it changes nothing, and what it guards (sending a
binary that could then not be run) is worth one round trip.
-}
readyNode :: Reporter Report -> Bool -> Destination -> Op
readyNode r sudo d =
    op "remote-ready" (deps [Binary.justInstall Debian.ssh]) $ \actions ->
        actions
            { help = "asks whether " <> login <> " answers over ssh" <> (if sudo then " and can use sudo without a password" else "")
            , ref = mkRef "remote-ready" (d.dest_user, d.dest_host)
            , up = do
                (code, _, err) <- Bootstrap.onTarget (clientOpts d) remote (if sudo then readyScript d else "true") ""
                case interpretReady d code err of
                    Left why -> throwIO (Bootstrap.BootstrapError why)
                    Right () -> runReporter r (if sudo then Ready login else Answers login)
            }
  where
    remote = Ssh.Remote d.dest_user d.dest_host
    login = Ssh.loginAtHost remote

-- | Exits 41 without @sudo@, 42 when it wants a password or refuses.
readyScript :: Destination -> Text
readyScript d
    | needsSudo d =
        Text.intercalate
            "\n"
            [ "command -v sudo >/dev/null 2>&1 || exit 41"
            , "sudo -n true || exit 42"
            ]
    | otherwise = "true"

interpretReady :: Destination -> ExitCode -> ByteString -> Either Text ()
interpretReady d code err = case code of
    ExitSuccess -> Right ()
    ExitFailure 41 -> Left ("there is no sudo on " <> d.dest_host <> ", and " <> d.dest_user <> " is not root. Nothing was sent.")
    ExitFailure 42 ->
        Left $
            d.dest_user
                <> " cannot use sudo on "
                <> d.dest_host
                <> " without a password, and none is asked for here. Nothing was sent. Give it passwordless sudo there (a file in /etc/sudoers.d saying `"
                <> d.dest_user
                <> " ALL=(ALL) NOPASSWD:ALL`) or use a login that has it."
                <> said
    ExitFailure n -> Left (login <> " did not answer over ssh (exit " <> Text.pack (show n) <> "). Nothing was sent." <> hint <> said)
  where
    login = d.dest_user <> "@" <> d.dest_host
    text = Text.strip (Text.takeEnd 2000 (lenient err))
    said = if Text.null text then "" else " It said: " <> text
    hint
        | Ssh.isHostKeyMismatch text = " Its host key is not the one known here, or none is known yet: check it by logging in once by hand."
        | "Permission denied" `Text.isInfixOf` text = " No key it accepts was offered: name one, or load it in the ssh agent."
        | otherwise = ""
