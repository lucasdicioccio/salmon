{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}

{- | A small ntfy server of one's own (<https://ntfy.sh>), in a rootless
container, for one reader (a phone) and one writer (a program). Run as root on
the machine; 'ntfyOp' is the node and @salmon-ntfy@ the binary. The guide is
@resources\/salmon-apps.md@.

Nobody reads or writes without a login. The reader has a user name and a
password, and only reads; the writer has an access token, and only writes; both
only topics that begin with 'ntfy_topics'. There is no sign-up and there are no
attachments. Other limits are ntfy's defaults.

Nor is there ntfy's web page: it puts the login in the address of its requests
(@?auth=@), which the proxy in front writes in its log. The apps send a header.

What is made, for the name @ntfy@ ('ntfy_name'):

* the account @ntfy@, without a login, whose home @\/var\/lib\/ntfy@ has the
  container's files and @server\/@, ntfy's databases. Nothing else is its;
* @\/etc\/ntfy\/reader-password@ and @writer-token@, made there, root's alone;
* @\/etc\/ntfy\/server.yml@, ntfy's configuration, which its account may read;
* the container, a quadlet of the account's own systemd, on a loopback port.

It is __for a proxy in front__, which has the name and the certificate
("SreBox.PublicSites" with an @at@ project, "Salmon.Builtin.Nodes.Nginx.Edge").
ntfy takes the visitor's address, which its limits go by, from the proxy's
@X-Forwarded-For@.

= The logins

They are in the configuration, so ntfy makes them again at every start,
whatever its database says. The password is there as a bcrypt hash; the token
as it is, since ntfy wants it so. The writer's own password is made, hashed and
forgotten. To change a password or a token: remove its file and apply again,
which restarts the server.

ntfy quotes a user or a token it cannot read in its log. So a file somebody
else wrote is looked at first ('passwordIn', 'tokenIn'), and refused without a
word of what is in it.

= What goes to ntfy.sh

With 'ntfy_upstream', needed to wake an iPhone at once, ntfy sends a request
for each message: to the SHA-256 of the topic's address, with the number of the
message, and an empty body. Neither the text nor the title. ntfy.sh learns
that, when, and from which address something was sent, and can recognise a topic
whose address it guesses. "Test.NtfyServerSpec" looks at the request itself.

= Two steps

A quadlet of an account is that account's to apply. So 'ntfyOp' runs its own
binary once more as the account, with 'containerOp''s declaration.
-}
module SreBox.NtfyServer (
    -- * Declaration
    Ntfy (..),
    Directive (..),
    ntfyProblems,

    -- * Pure parts
    Places (..),
    machinePlaces,
    passwordPath,
    tokenPath,
    configPath,
    binaryPath,
    Logins (..),
    settings,
    hashesIn,
    secretText,
    passwordIn,
    tokenIn,
    containerOf,

    -- * Nodes
    Report (..),
    directiveOp,
    ntfyOp,
    containerOp,
    keptDir,
    credentials,
    closedToStrangers,
) where

import Control.Exception (IOException, throwIO, try)
import Control.Monad (unless, when)
import Crypto.KDF.BCrypt (hashPassword, validatePassword)
import Crypto.Random (getRandomBytes)
import Data.Aeson (FromJSON (..), ToJSON (..))
import qualified Data.Aeson as Aeson
import Data.Bits ((.&.))
import Data.ByteString (ByteString)
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Char8 as C8
import qualified Data.ByteString.Lazy as LByteString
import qualified Data.Char as Char
import Data.Maybe (isNothing, maybeToList)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import GHC.Generics (Generic)
import qualified Network.HTTP.Client as HTTP
import qualified Network.HTTP.Types as HTTP
import System.Directory (doesFileExist)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.Process.ByteString (readCreateProcessWithExitCode)
import System.Process.ListLike (proc)

import Salmon.Actions.UpDown (CheckResult (..))
import Salmon.Builtin.Extension
import Salmon.Builtin.Nodes.Binary (Command (..), plainLines, streamed)
import qualified Salmon.Builtin.Nodes.Binary as Binary
import qualified Salmon.Builtin.Nodes.Debian.OS as Debian
import Salmon.Builtin.Nodes.Debian.Package (packagesKept)
import qualified Salmon.Builtin.Nodes.Filesystem as FS
import qualified Salmon.Builtin.Nodes.Podman as Podman
import qualified Salmon.Builtin.Nodes.Podman.Quadlet as Quadlet
import qualified Salmon.Builtin.Nodes.Readiness as Readiness
import Salmon.Builtin.Nodes.RunAs (Invoker (..), Mechanism (..), RunAs (..), absoluteCwd, cleanEnv, settingEnv, withCwdPolicy, withEnvPolicy, withInvokerStdinTapped)
import Salmon.Builtin.Nodes.SecretDelivery (Placement (..), checkInstalledSecret, installSecretBytes)
import qualified Salmon.Builtin.Nodes.Self as Self
import qualified Salmon.Builtin.Nodes.Systemd as Systemd
import qualified Salmon.Builtin.Nodes.User as User
import Salmon.Op.OpGraph (inject)
import Salmon.Op.Ref (mkRef)
import Salmon.Op.Track (Track (..))
import Salmon.Reporter

import SreBox.AgentsExe.Sessions (Account (..), accountReady)

-------------------------------------------------------------------------------

data Ntfy = Ntfy
    { ntfy_name :: Text
    -- ^ of the account, the container and the directories
    , ntfy_image :: Text
    -- ^ with its registry and its digest
    , ntfy_base_url :: Text
    -- ^ @https:\/\/NAME@, as the phone and the program know it
    , ntfy_loopback_port :: Int
    -- ^ where the proxy finds it, on 127.0.0.1
    , ntfy_topics :: Text
    -- ^ what every topic begins with, e.g. @alerts-@
    , ntfy_reader :: Text
    -- ^ a user that reads
    , ntfy_writer :: Text
    -- ^ a user that writes, known by its token
    , ntfy_upstream :: Maybe Text
    -- ^ @https:\/\/ntfy.sh@, for iPhones. Left out, nothing is sent anywhere.
    }
    deriving (Eq, Show, Generic)

instance FromJSON Ntfy where parseJSON = Aeson.genericParseJSON options
instance ToJSON Ntfy where toJSON = Aeson.genericToJSON options

options :: Aeson.Options
options = Aeson.defaultOptions{Aeson.fieldLabelModifier = drop 5, Aeson.rejectUnknownFields = True, Aeson.omitNothingFields = True}

-- | What the binary is given.
data Directive
    = -- | as root: everything
      OnMachine Ntfy
    | -- | as the account, by the other one: the container
      InAccount Ntfy
    deriving (Eq, Show, Generic)

instance FromJSON Directive
instance ToJSON Directive

-- | What is wrong with it; empty when it can be applied.
ntfyProblems :: Ntfy -> [Text]
ntfyProblems n =
    mconcat
        [ ["the name " <> quoted n.ntfy_name <> " is not lowercase letters, digits and dashes, starting with a letter, 31 at most" | not (nameOk 31 n.ntfy_name)]
        , ["the name " <> quoted n.ntfy_name <> " is an account of the system" | n.ntfy_name `elem` ["root", "daemon", "nobody", "www-data"]]
        , ["the image " <> quoted n.ntfy_image <> " is not REGISTRY/NAME@sha256:DIGEST" | not (imageOk n.ntfy_image)]
        , ["the address " <> quoted n.ntfy_base_url <> " is not https:// and a name, and nothing after it" | not (addressOk n.ntfy_base_url)]
        , ["the port " <> tshow n.ntfy_loopback_port <> " is not in 1024..65535" | n.ntfy_loopback_port < 1024 || n.ntfy_loopback_port > 65535]
        , ["the topics' beginning " <> quoted n.ntfy_topics <> " is not 1 to 40 letters, digits and dashes" | not (topicsOk n.ntfy_topics)]
        , ["the " <> what <> " " <> quoted u <> " is not lowercase letters, digits and dashes, starting with a letter, 31 at most" | (what, u) <- [("reader", n.ntfy_reader), ("writer", n.ntfy_writer)], not (nameOk 31 u)]
        , -- to ntfy it is anybody at all
          ["a user cannot be called everyone" | "everyone" `elem` [n.ntfy_reader, n.ntfy_writer]]
        , ["the reader and the writer are both " <> quoted n.ntfy_reader | n.ntfy_reader == n.ntfy_writer]
        , ["the upstream " <> quoted u <> " is not https:// and a name, and nothing after it" | Just u <- [n.ntfy_upstream], not (addressOk u)]
        , ["the upstream is the server itself" | n.ntfy_upstream == Just n.ntfy_base_url]
        ]
  where
    quoted t = "\"" <> t <> "\""
    small c = Char.isAsciiLower c || Char.isDigit c || c == '-'
    nameOk most t = Text.length t <= most && maybe False (Char.isAsciiLower . fst) (Text.uncons t) && Text.all small t
    topicsOk t = not (Text.null t) && Text.length t <= 40 && Text.all (\c -> small c || Char.isAsciiUpper c) t
    addressOk t = case Text.stripPrefix "https://" t of
        Just host -> not (Text.null host) && Text.all (\c -> small c || c == '.') host && all (not . Text.null) (Text.splitOn "." host)
        Nothing -> False
    imageOk t = case Text.splitOn "@sha256:" t of
        [name, digest] ->
            let (registry, rest) = Text.breakOn "/" name
             in Text.any (`elem` (".:" :: String)) registry
                    && Text.length rest > 1
                    && Text.all (\c -> Char.isAscii c && (Char.isAlphaNum c || c `elem` ("./:_-" :: String))) name
                    && Text.length digest == 64
                    && Text.all (\c -> Char.isDigit c || (c >= 'a' && c <= 'f')) digest
        _ -> False

tshow :: (Show a) => a -> Text
tshow = Text.pack . show

-------------------------------------------------------------------------------

-- | Where things are and whose: 'machinePlaces', or a directory of a test's.
data Places = Places
    { place_etc :: FilePath
    , place_home :: FilePath
    , place_units :: FilePath
    -- ^ the account's quadlets
    , place_owner :: Text
    -- ^ of the password and the token
    , place_group :: Text
    -- ^ which may read the configuration: the account's own
    }
    deriving (Eq, Show)

machinePlaces :: Ntfy -> Places
machinePlaces n = Places ("/etc" </> name) home (home </> ".config/containers/systemd") "root" n.ntfy_name
  where
    name = Text.unpack n.ntfy_name
    home = "/var/lib" </> name

passwordPath, tokenPath, configPath, databases :: Places -> FilePath
passwordPath p = p.place_etc </> "reader-password"
tokenPath p = p.place_etc </> "writer-token"
configPath p = p.place_etc </> "server.yml"
databases p = p.place_home </> "server"

-- | This program's copy, which the account runs.
binaryPath :: Ntfy -> FilePath
binaryPath n = "/usr/local/lib" </> Text.unpack n.ntfy_name </> "salmon-ntfy"

-- | What the configuration says of the two users.
data Logins = Logins
    { reader_hash :: Text
    , writer_hash :: Text
    , writer_token :: Text
    }
    deriving (Eq)

-- | Says nothing, so that no failing test or trace does.
instance Show Logins where show _ = "Logins"

{- | ntfy's @server.yml@. Nothing in it needs escaping ('ntfyProblems',
'tokenIn', 'hashesIn').
-}
settings :: Ntfy -> Logins -> Text
settings n l =
    Text.unlines $
        [ "# written by salmon (SreBox.NtfyServer); edits are overwritten"
        , "base-url: " <> quoted n.ntfy_base_url
        , "listen-http: \":8080\""
        , "behind-proxy: true"
        , "cache-file: \"/var/lib/ntfy/cache.db\""
        , "cache-duration: \"12h\""
        , "auth-file: \"/var/lib/ntfy/user.db\""
        , "auth-default-access: \"deny-all\""
        , "auth-users:"
        , userLine n.ntfy_reader l.reader_hash
        , userLine n.ntfy_writer l.writer_hash
        , "auth-access:"
        , item [n.ntfy_reader, n.ntfy_topics <> "*", "read-only"]
        , item [n.ntfy_writer, n.ntfy_topics <> "*", "write-only"]
        , "auth-tokens:"
        , item [n.ntfy_writer, l.writer_token, "salmon"]
        , "web-root: \"disable\""
        , "enable-signup: false"
        , "enable-login: false"
        , "enable-reservations: false"
        ]
            <> ["upstream-base-url: " <> quoted u | u <- maybeToList n.ntfy_upstream]
  where
    quoted t = "\"" <> t <> "\""

item :: [Text] -> Text
item xs = "  - \"" <> Text.intercalate ":" xs <> "\""

userLine :: Text -> Text -> Text
userLine name hash = item [name, hash, "user"]

-- | The reader's and the writer's hash in a configuration 'settings' made.
hashesIn :: Ntfy -> Text -> Maybe (Text, Text)
hashesIn n text = (,) <$> of_ n.ntfy_reader <*> of_ n.ntfy_writer
  where
    of_ name = case [h | l <- Text.lines text, Just rest <- [Text.stripPrefix ("  - \"" <> name <> ":") l], Just h <- [Text.stripSuffix ":user\"" rest], isHash h] of
        [h] -> Just h
        _ -> Nothing
    isHash h = "$2b$10$" `Text.isPrefixOf` h && Text.length h == 60 && Text.all (\c -> Char.isAscii c && (Char.isAlphaNum c || c `elem` ("$./" :: String))) h

{- | Random bytes as text, five bits of each: lowercase letters and digits
without those that look alike, because the password is typed on a phone.
-}
secretText :: ByteString -> ByteString
secretText = ByteString.map (\b -> ByteString.index alphabet (fromIntegral (b .&. 31)))
  where
    alphabet = "abcdefghijkmnpqrstuvwxyz23456789"

-- | The password in its file, one line. bcrypt looks at 72 bytes and no more.
passwordIn :: ByteString -> Either Text ByteString
passwordIn content
    | ByteString.any (\c -> c <= 0x20 || c >= 0x7f) line = Left "is not one line of plain characters without spaces"
    | ByteString.length line < 16 = Left "has a password of fewer than 16 characters"
    | ByteString.length line > 72 = Left "has a password of more than 72 characters"
    | otherwise = Right line
  where
    line = oneLine content

-- | The token in its file, as ntfy wants it.
tokenIn :: ByteString -> Either Text ByteString
tokenIn content = case ByteString.stripPrefix "tk_" line of
    Just rest | ByteString.length rest == 29, C8.all (\c -> Char.isAscii c && Char.isAlphaNum c) rest -> Right line
    _ -> Left "is not tk_ and 29 letters and digits"
  where
    line = oneLine content

oneLine :: ByteString -> ByteString
oneLine content = maybe content id (ByteString.stripSuffix "\n" content)

{- | The quadlet. No capability, no writable place but the databases, and the
account's own user inside, so that what it writes is the account's.
-}
containerOf :: Places -> Ntfy -> Quadlet.Container
containerOf p n =
    Quadlet.hardened
        (Quadlet.container (Podman.ContainerName n.ntfy_name) n.ntfy_image)
            { Quadlet.containerScope = Systemd.User
            , Quadlet.containerUnitDir = p.place_units
            , Quadlet.containerExec = ["serve"]
            , Quadlet.containerPorts = [Podman.PortMapping ("127.0.0.1:" <> tshow n.ntfy_loopback_port) "8080" Podman.TCPPort]
            , Quadlet.containerVolumes = [Podman.VolumeMount (configPath p) "/etc/ntfy/server.yml" Podman.ReadOnly]
            , Quadlet.containerBinds = [(Quadlet.bind (databases p) "/var/lib/ntfy"){Quadlet.bindCreate = Just Quadlet.hostDir{Quadlet.hostDirMode = Just "0700"}}]
            , Quadlet.containerKeepId = Just Quadlet.keepId
            , Quadlet.containerWatched = [configPath p]
            , Quadlet.containerRestart = Quadlet.RestartAlways
            , Quadlet.containerWantedBy = Just "default.target"
            , Quadlet.containerReady = Just (Quadlet.stillUp 3)
            }

-------------------------------------------------------------------------------

data Report
    = RunSystemd !Systemd.Report
    | RunAgain !Binary.Report
    deriving (Show)

directiveOp :: Reporter Report -> Directive -> Op
directiveOp r d = packagesKept $ case d of
    OnMachine n -> orRefused n (ntfyOp r n)
    InAccount n -> orRefused n (containerOp r (machinePlaces n) n)

orRefused :: Ntfy -> Op -> Op
orRefused n o = case ntfyProblems n of
    [] -> o
    ps ->
        op "ntfy-refused" nodeps $ \x ->
            x
                { help = "refuses an invalid declaration of an ntfy server"
                , notes = ps
                , ref = mkRef "ntfy-refused" n.ntfy_name
                , up = failing (Text.intercalate "; " ps)
                }

-- | The server on this machine, answering and closed.
ntfyOp :: Reporter Report -> Ntfy -> Op
ntfyOp r n = closedToStrangers n `inject` (inAccount r n `inject` ready `inject` (credentials p n `inject` etc) `inject` copy)
  where
    p = machinePlaces n
    account = accountNode p n
    home = keptDir (FS.Ownership (Just n.ntfy_name) (Just n.ntfy_name) (Just 0o700)) p.place_home `inject` account
    etc = keptDir (FS.Ownership (Just "root") (Just "root") (Just 0o755)) p.place_etc `inject` account
    ready = accountReady home (Account n.ntfy_name p.place_home)
    copy = FS.fileCopyWith FS.noOwnership{FS.ownershipMode = Just 0o755} "/proc/self/exe" (binaryPath n)

-- | A directory whose files outlive @run down@, so it does too.
keptDir :: FS.Ownership -> FilePath -> Op
keptDir o path = amendNode (\x -> x{notes = x.notes <> ["kept by run down"], down = pure ()}) (FS.dirWith o (FS.Directory path))

{- | The account. One that is there with another home is somebody else's, and
is left alone. Never removed: another account would get its files.
-}
accountNode :: Places -> Ntfy -> Op
accountNode p n =
    op "ntfy-account" nodeps $ \x ->
        x
            { help = "the account " <> n.ntfy_name <> ", without a login, for the ntfy server"
            , notes = ["home " <> Text.pack p.place_home, "an account of that name with another home is refused", "kept by run down"]
            , ref = mkRef "ntfy-account" n.ntfy_name
            , check = maybe (Failure "no such account") (const Success) <$> homeOf
            , up = do
                found <- homeOf
                case found of
                    Nothing -> must "useradd" ["--system", "--user-group", "--no-create-home", "--home-dir", Text.pack p.place_home, "--shell", "/usr/sbin/nologin", "--comment", "ntfy server (salmon)", n.ntfy_name]
                    Just _ -> pure ()
            }
  where
    homeOf = do
        (code, out, _) <- readCreateProcessWithExitCode (proc "getent" ["passwd", Text.unpack n.ntfy_name]) ""
        case (code, Text.splitOn ":" (Text.strip (Text.decodeUtf8Lenient out))) of
            (ExitSuccess, [_, _, _, _, _, home, _])
                | home == Text.pack p.place_home -> pure (Just home)
                | otherwise -> failing ("the account " <> n.ntfy_name <> " is there already, for something else: its home is " <> home)
            _ -> pure Nothing

{- | The password, the token, and the configuration made of them. What is there
is kept. @run down@ removes the configuration alone.
-}
credentials :: Places -> Ntfy -> Op
credentials p n =
    op "ntfy-credentials" nodeps $ \x ->
        x
            { help = "ntfy's configuration, with the logins of " <> n.ntfy_reader <> " and " <> n.ntfy_writer
            , notes =
                [ n.ntfy_reader <> " reads " <> topics <> " and cannot write; the password is in " <> Text.pack (passwordPath p)
                , n.ntfy_writer <> " writes " <> topics <> " and cannot read; the token is in " <> Text.pack (tokenPath p)
                , "both are made here if there are none, and never said"
                , "down removes the configuration and keeps the two files"
                , "address " <> n.ntfy_base_url
                , maybe "nothing is sent to another server" (\u -> "for each message, " <> u <> " gets its number and the topic's hash, without the text") n.ntfy_upstream
                ]
            , ref = mkRef "ntfy-credentials" p.place_etc
            , check = checking
            , up = applying
            , down = removeIfThere (configPath p)
            }
  where
    topics = n.ntfy_topics <> "*"
    private path = Placement path p.place_owner p.place_group "0600"
    config = Placement (configPath p) p.place_owner p.place_group "0440"

    checking = do
        password <- stored (passwordPath p) passwordIn
        token <- stored (tokenPath p) tokenIn
        hashes <- storedHashes
        case (password, token, hashes) of
            (Left why, _, _) -> pure (Failure why)
            (_, Left why, _) -> pure (Failure why)
            (Right (Just pass), Right (Just tok), Just (h1, h2))
                | validatePassword pass (Text.encodeUtf8 h1) ->
                    firstNot <$> sequence [checkInstalledSecret (private (passwordPath p)) =<< ByteString.readFile (passwordPath p), checkInstalledSecret (private (tokenPath p)) =<< ByteString.readFile (tokenPath p), checkInstalledSecret config (configBytes h1 h2 tok)]
            _ -> pure (Failure "the logins are not in the configuration yet")

    applying = do
        password <- keptOrMade (passwordPath p) passwordIn (secretText <$> getRandomBytes 20)
        token <- keptOrMade (tokenPath p) tokenIn (("tk_" <>) . secretText <$> getRandomBytes 29)
        hashes <- storedHashes
        h1 <- case hashes of
            Just (h, _) | validatePassword password (Text.encodeUtf8 h) -> pure h
            _ -> hashed password
        -- nobody is to know the writer's password: a hash of bytes forgotten here
        h2 <- maybe (hashed . secretText =<< getRandomBytes 40) (pure . snd) hashes
        installSecretBytes config (configBytes h1 h2 token)

    configBytes h1 h2 token = Text.encodeUtf8 (settings n (Logins h1 h2 (Text.decodeUtf8Lenient token)))
    hashed :: ByteString -> IO Text
    hashed password = Text.decodeUtf8Lenient <$> hashPassword 10 password

    storedHashes = do
        there <- doesFileExist (configPath p)
        if there then hashesIn n . Text.decodeUtf8Lenient <$> ByteString.readFile (configPath p) else pure Nothing

    keptOrMade path reading make = do
        found <- either failing pure =<< stored path reading
        secret <- maybe make pure found
        installSecretBytes (private path) =<< if isNothing found then pure (secret <> "\n") else ByteString.readFile path
        pure secret

    -- a reason names the file and quotes nothing of it
    stored :: FilePath -> (ByteString -> Either Text ByteString) -> IO (Either Text (Maybe ByteString))
    stored path reading = do
        there <- doesFileExist path
        if not there
            then pure (Right Nothing)
            else either (Left . ((Text.pack path <> " ") <>)) (Right . Just) . reading <$> ByteString.readFile path

    firstNot rs = case filter (/= Success) rs of
        [] -> Success
        x : _ -> x

{- | Runs this program once more, as the account, for the container. Asking
what is there would be the same run, so there is no check.
-}
inAccount :: Reporter Report -> Ntfy -> Op
inAccount r n =
    call "up" $ \goUp -> call "down" $ \goDown ->
        Self.remoteCallNode (Track (directiveOp r)) (InAccount n) $
            op "ntfy-container" nodeps $ \x ->
                x
                    { help = "the container of " <> n.ntfy_name <> ", applied as that account"
                    , notes = ["image: " <> n.ntfy_image, "on 127.0.0.1:" <> tshow n.ntfy_loopback_port, "down keeps " <> Text.pack (databases p)]
                    , ref = mkRef "ntfy-container" n.ntfy_name
                    , up = goUp r'
                    , -- without its own systemd the account has no container to stop
                      down = do
                        lingers <- doesFileExist ("/var/lib/systemd/linger" </> Text.unpack n.ntfy_name)
                        there <- doesFileExist (binaryPath n)
                        when (lingers && there) (goDown r')
                    }
  where
    p = machinePlaces n
    r' = contramap RunAgain r
    call verb = withInvokerStdinTapped streamed plainLines invoker again verb (LByteString.toStrict (Aeson.encode (InAccount n)))
    invoker :: Invoker "sh"
    invoker =
        withCwdPolicy (absoluteCwd p.place_home) . withEnvPolicy (settingEnv [("HOME", p.place_home)] (cleanEnv ["PATH", "LANG"])) $
            Invoker ignoreTrack (RunAsUser ViaRunuser (User.User n.ntfy_name)) ignoreTrack
    again :: Command "sh" Text
    again = Command $ \verb ->
        proc "/bin/sh" ["-c", "XDG_RUNTIME_DIR=/run/user/$(id -u); DBUS_SESSION_BUS_ADDRESS=unix:path=$XDG_RUNTIME_DIR/bus; export XDG_RUNTIME_DIR DBUS_SESSION_BUS_ADDRESS; exec \"$0\" run \"$1\"", binaryPath n, Text.unpack verb]

-- | The container, by the account itself.
containerOp :: Reporter Report -> Places -> Ntfy -> Op
containerOp r p n = Quadlet.quadletContainer (contramap RunSystemd r) Debian.systemctl ignoreTrack (containerOf p n)

{- | The server answers, and a reader without a login is turned away from a
topic. A server that lets one in fails @run up@.
-}
closedToStrangers :: Ntfy -> Op
closedToStrangers n = Readiness.waitUntil (Readiness.untilIO ("ntfy-" <> n.ntfy_name) ("ntfy on 127.0.0.1:" <> tshow n.ntfy_loopback_port <> " answers, and refuses who has no login") asking 60)
  where
    asking = do
        manager <- HTTP.newManager HTTP.defaultManagerSettings{HTTP.managerResponseTimeout = HTTP.responseTimeoutMicro 4000000}
        healthy <- status manager "/v1/health"
        stranger <- status manager ("/" <> Text.encodeUtf8 n.ntfy_topics <> "salmon/json?poll=1")
        pure (healthy == 200 && stranger == 403)
    status manager path = do
        base <- HTTP.parseRequest ("http://127.0.0.1:" <> show n.ntfy_loopback_port)
        let (at, query) = C8.break (== '?') path
        HTTP.statusCode . HTTP.responseStatus <$> HTTP.httpNoBody base{HTTP.path = at, HTTP.queryString = query, HTTP.redirectCount = 0} manager

-------------------------------------------------------------------------------

failing :: Text -> IO a
failing = throwIO . userError . Text.unpack

must :: FilePath -> [Text] -> IO ()
must program args = do
    (code, _, err) <- readCreateProcessWithExitCode (proc program (map Text.unpack args)) ""
    unless (code == ExitSuccess) $ failing (Text.pack program <> " failed: " <> Text.takeEnd 500 (Text.strip (Text.decodeUtf8Lenient err)))

removeIfThere :: FilePath -> IO ()
removeIfThere path = do
    got <- try (FS.removeFileIfPresent path) :: IO (Either IOException ())
    either throwIO pure got
