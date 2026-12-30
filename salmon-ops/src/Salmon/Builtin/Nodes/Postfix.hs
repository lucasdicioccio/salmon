{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Postfix from the distribution, whose settings one recipe owns: run on the
machine itself, as root.

A machine has one Postfix, and that has one @main.cf@. Whoever writes it puts a
name on its first line ('settings_owner'), and nothing here touches a
@main.cf@ with another name, or with none: two recipes are never mixed.

In the order they are declared in: 'installed' (a new Postfix starts with no
settings at all, so it does not listen), the files ('settings', 'loginTable'),
then 'running'. The queue is not a node: no @down@ removes mail that waits.
-}
module Salmon.Builtin.Nodes.Postfix (
    -- * Settings
    Settings (..),
    renderSettings,
    ownerOf,
    onlyFor,
    settings,
    mainCf,

    -- * Listening elsewhere than on port 25
    listeners,
    withListeners,
    masterCf,

    -- * The login at a relay
    loginTable,
    loginLine,

    -- * The package and the service
    installed,
    Standing (..),
    reservation,
    running,
    unit,
) where

import Control.Concurrent (threadDelay)
import Control.Exception (IOException, throwIO, try)
import Control.Monad (void)
import Data.ByteString (ByteString)
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Char8 as C8
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Text.Encoding.Error as Text
import System.Directory (doesFileExist, doesPathExist)
import System.Exit (ExitCode (..))
import System.Process.ByteString (readCreateProcessWithExitCode)
import System.Process.ListLike (proc)

import Salmon.Actions.UpDown (CheckResult (..))
import Salmon.Builtin.Extension
import qualified Salmon.Builtin.Nodes.Debian.OS as Debian
import Salmon.Builtin.Nodes.Debian.Package (Package (..), debs)
import qualified Salmon.Builtin.Nodes.Filesystem as FS
import Salmon.Builtin.Nodes.SecretDelivery (Placement (..), checkInstalledSecret, installSecretBytes, removeInstalledSecret)
import qualified Salmon.Builtin.Nodes.Systemd as Systemd
import Salmon.Op.OpGraph (inject)
import Salmon.Op.Ref (mkRef)
import Salmon.Op.Track (Track (..))
import Salmon.Reporter

-------------------------------------------------------------------------------

mainCf :: FilePath
mainCf = "/etc/postfix/main.cf"

data Settings = Settings
    { settings_owner :: Text
    -- ^ whose they are, in one line
    , settings_parameters :: [(Text, Text)]
    -- ^ public: no secret
    }
    deriving (Eq, Show)

renderSettings :: Settings -> Text
renderSettings s =
    Text.unlines $
        [ownerMark <> s.settings_owner, "# Edits are overwritten, and salmon's run down removes this file."]
            <> [k <> " =" <> (if Text.null v then "" else " " <> v) | (k, v) <- s.settings_parameters]

ownerMark :: Text
ownerMark = "# Written by salmon for: "

-- | Whose a @main.cf@ is, by its first line.
ownerOf :: Text -> Maybe Text
ownerOf content = Text.stripPrefix ownerMark (Text.takeWhile (/= '\n') content)

{- | A node about the machine's Postfix, for this owner only: with somebody
else's @main.cf@ there ('reservation'), @check@ and @up@ refuse and @down@
does nothing. The other files here have one path for every owner, and there is
one service, so all of them need it: a @run down@ of one declaration would
stop the Postfix of another.
-}
onlyFor :: Text -> Extension -> Extension
onlyFor owner ext =
    ext
        { notes = ext.notes <> ["for " <> owner <> "; leaves the Postfix of anybody else alone"]
        , check = standing owner >>= either (pure . Failure) (const ext.check)
        , up = standing owner >>= either refuse (const ext.up)
        , down = standing owner >>= either (const (pure ())) (const ext.down)
        }

-- | @main.cf@.
settings :: Settings -> Op
settings s = amendNode (onlyFor s.settings_owner) (FS.filecontentsInSharedDir (FS.FileContents mainCf (renderSettings s)))

{- | @master.cf@ with these services in place of the one on port 25, the rest
as the distribution has it ('withListeners'). A @master.cf@ that is neither the
distribution's nor this owner's is refused. @down@ puts the distribution's
back, so that a declaration without this node finds what it expects.
-}
listeners :: Text -> [Text] -> Op
listeners owner services =
    amendNode (onlyFor owner) $
        op "postfix-listeners" nodeps $ \actions ->
            actions
                { help = "the ports Postfix listens on, and no port 25"
                , notes = Text.pack masterCf : services
                , ref = mkRef "postfix-listeners" masterCf
                , check =
                    look >>= \(dist, now) -> pure $ case wanted dist now of
                        Left why -> Failure why
                        Right w
                            | now == Just w -> Success
                            | otherwise -> Failure (Text.pack masterCf <> " is not as declared")
                , up = look >>= \(dist, now) -> either refuse (ByteString.writeFile masterCf . Text.encodeUtf8) (wanted dist now)
                , down =
                    look >>= \(dist, now) -> case dist of
                        _ | (now >>= ownerOf) /= Just owner -> pure ()
                        Just d -> ByteString.writeFile masterCf (Text.encodeUtf8 d)
                        Nothing -> refuse (Text.pack masterDist <> " is not there: " <> Text.pack masterCf <> " cannot be put back")
                }
  where
    look = (,) <$> readText masterDist <*> readText masterCf
    readText path = either (\(_ :: IOException) -> Nothing) (Just . Text.decodeUtf8With Text.lenientDecode) <$> try (ByteString.readFile path)
    wanted dist now = case (dist, now) of
        (Nothing, _) -> Left (Text.pack masterDist <> " cannot be read: is this Debian's Postfix?")
        (Just d, Just n) | n /= d, ownerOf n /= Just owner -> Left (Text.pack masterCf <> " was changed by somebody else, and would be lost: if nothing uses it, copy " <> Text.pack masterDist <> " over it")
        (Just d, _) -> withListeners owner services d

masterCf, masterDist :: FilePath
masterCf = "/etc/postfix/master.cf"
masterDist = "/usr/share/postfix/master.cf.dist"

{- | The distribution's @master.cf@ with these lines where port 25 was. Refused
when it has another port, or none: what is not known here would stay open.
-}
withListeners :: Text -> [Text] -> Text -> Either Text Text
withListeners owner services dist = case break inet (Text.lines dist) of
    (before, l : after)
        | take 1 (Text.words l) == ["smtp"], not (any inet after) -> Right (Text.unlines ((ownerMark <> owner) : before <> services <> dropWhile (Text.isPrefixOf " ") after))
    _ -> Left "the distribution's master.cf does not listen on port 25 alone, as was expected"
  where
    inet l = not ("#" `Text.isPrefixOf` l) && take 1 (drop 1 (Text.words l)) == ["inet"]

-- | The 'reservation' for this machine as it is now.
standing :: Text -> IO (Either Text Standing)
standing owner = do
    postfix <- doesFileExist "/usr/sbin/postconf"
    sendmail <- doesPathExist "/usr/sbin/sendmail"
    main_ <- try (ByteString.readFile mainCf) :: IO (Either IOException ByteString)
    present <- doesPathExist mainCf
    pure $ case main_ of
        Left _ | present -> Left (Text.pack mainCf <> " cannot be read")
        _ -> reservation owner postfix sendmail (either (const Nothing) (Just . Text.decodeUtf8With Text.lenientDecode) main_)

data Standing
    = -- | no mail server here
      Vacant
    | -- | Postfix, with no settings or with ours
      Ours
    deriving (Eq, Show)

{- | Whether the machine's mail server may be this owner's: from whether Postfix
is installed, whether anything provides @sendmail@, and @main.cf@.
-}
reservation :: Text -> Bool -> Bool -> Maybe Text -> Either Text Standing
reservation owner postfix sendmail content = case content of
    Just c
        | ownerOf c == Just owner -> Right (if postfix then Ours else Vacant)
        | Just other <- ownerOf c -> Left ("this machine's Postfix is taken, for: " <> other <> ". A Postfix has one set of settings: run that declaration down first, or use another machine")
        | otherwise -> Left (Text.pack mainCf <> " was not written by salmon. A Postfix has one set of settings, and these would be lost: if nothing uses them, move the file away")
    Nothing
        | postfix -> Right Ours
        | sendmail -> Left "another mail server is installed (/usr/sbin/sendmail), and installing Postfix would remove it: remove it first if nothing uses it"
        | otherwise -> Right Vacant

refuse :: Text -> IO a
refuse = throwIO . userError . Text.unpack

-------------------------------------------------------------------------------

{- | Postfix and these packages. Debian's package asks what kind of server to
set up, and without an answer sets up one that listens on every address: the
answer given first is "No configuration".

Refuses, before anything is installed, a machine whose mail server is
somebody else's ('reservation').
-}
installed :: Text -> [Text] -> Op
installed owner more = debs (Package "postfix" :| map Package more) `inject` unconfigured
  where
    unconfigured =
        op "postfix-unconfigured" nodeps $ \actions ->
            actions
                { help = "a new Postfix is installed without settings, so that it does not listen"
                , notes = ["refuses a machine whose mail server is not for " <> owner, "down does nothing"]
                , ref = mkRef "postfix-unconfigured" ("/etc/postfix" :: Text)
                , check =
                    standing owner >>= \s -> pure $ case s of
                        Left why -> Failure why
                        Right Ours -> Success
                        Right Vacant -> Failure "Postfix is not installed yet"
                , up = standing owner >>= either refuse (const answer)
                }
    answer = do
        (code, _, err) <- readCreateProcessWithExitCode (proc "debconf-set-selections" []) "postfix postfix/main_mailer_type select No configuration\n"
        case code of
            ExitSuccess -> pure ()
            _ -> refuse ("debconf-set-selections failed: " <> Text.decodeUtf8With Text.lenientDecode err)

-------------------------------------------------------------------------------

{- | A @texthash:@ table with one login, for @smtp_sasl_password_maps@, made
from a file with @USER:PASSWORD@ on its one line. Root's alone: Postfix reads
it before it gives up root.

Nothing says what is in either file, nor a digest of it: a changed login is
noticed by the @check@, which compares the bytes.
-}
loginTable ::
    -- | the relay, as @relayhost@ has it
    Text ->
    -- | the login
    FilePath ->
    -- | the table
    FilePath ->
    Op
loginTable relay source table =
    op "postfix-login" nodeps $ \actions ->
        actions
            { help = "the login at " <> relay <> ", for Postfix"
            , notes = ["from " <> Text.pack source, "in " <> Text.pack table <> ", root's alone", "neither its content nor a digest of it is ever said"]
            , ref = mkRef "postfix-login" table
            , check = wanted >>= either (pure . Failure) (checkInstalledSecret place)
            , up = wanted >>= either refuse (installSecretBytes place)
            , down = removeInstalledSecret place
            }
  where
    place = Placement table "root" "root" "0600"
    wanted = do
        content <- try (ByteString.readFile source) :: IO (Either IOException ByteString)
        pure $ case content of
            Left _ -> Left (Text.pack source <> " (the login) cannot be read")
            Right c -> either (Left . ((Text.pack source <> " ") <>)) (\l -> Right (Text.encodeUtf8 relay <> " " <> l <> "\n")) (loginLine c)

-- | @USER:PASSWORD@ out of its file. What is wrong with it does not quote it.
loginLine :: ByteString -> Either Text ByteString
loginLine content
    | ByteString.any (\c -> c < 0x20 || c == 0x7f) line = Left "is not one line of USER:PASSWORD"
    | C8.strip line /= line = Left "has a space at the beginning or the end of its line, which Postfix would drop"
    | ByteString.null user || ByteString.length password < 2 = Left "is not USER:PASSWORD"
    | otherwise = Right line
  where
    unended c = maybe c id (ByteString.stripSuffix "\n" c)
    line = let l = unended content in if l == content then l else maybe l id (ByteString.stripSuffix "\r" l)
    (user, password) = C8.break (== ':') line

-------------------------------------------------------------------------------

unit :: Systemd.UnitTarget
unit = "postfix.service"

{- | Postfix runs, started after the last change of @main.cf@ and these files
('Systemd.restartServiceWatching'). @down@ stops it; the queue stays in
@\/var\/spool\/postfix@, and goes on when Postfix is started again.

Postfix is asked too whether it runs: before Debian 13 its unit is a wrapper
that is active even when Postfix refused its settings.
-}
running :: Reporter Systemd.Report -> Text -> [FilePath] -> Op
running r owner files = amendNode (onlyFor owner . stopping) (Systemd.restartServiceWatching r Debian.systemctl (Track (const realNoop)) (Systemd.WatchedUnit Systemd.System unit (mainCf : files)))
  where
    stopping ext =
        ext
            { notes = ext.notes <> ["down stops it and keeps the queue, /var/spool/postfix"]
            , check =
                ext.check >>= \c -> case c of
                    Success -> (\runs -> if runs then Success else Failure silent) <$> answers
                    _ -> pure c
            , up = ext.up >> awaited (10 :: Int)
            , down = void (Systemd.stopIfActive Systemd.System unit)
            }
    awaited n =
        answers >>= \runs -> case (runs, n) of
            (True, _) -> pure ()
            (_, 0) -> refuse silent
            _ -> threadDelay 1000000 >> awaited (n - 1)
    answers = (\(code, _, _) -> code == ExitSuccess) <$> readCreateProcessWithExitCode (proc "postfix" ["status"]) ""
    silent = "Postfix does not run, though its unit was started: the journal says why"
