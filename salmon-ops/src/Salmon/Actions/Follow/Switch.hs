{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE ForeignFunctionInterface #-}

{- | A published document may name the binary that applies it
(@run serve --follow REGISTRY --follow-switch DIR@, milestone 5 of
@specs\/salmon-as-init.md@). The follower fetches that binary, checks it, and
becomes it, with no service restarted; when it cannot, it stays what it is and
@status@ says why. The point is a small bootstrap binary, installed once, that
any recipe can be published to.

A document names it in a top-level member, one entry per platform
('Salmon.Builtin.Platform.platformName'):

> "published": "2026-01-01T00:00:00Z",
> "binary": {"linux-x86_64": {"url": "https://...", "sha256": "...", "size": 12345678}}

__Trust.__ The digest is inside the document, and the document must be signed:
the command line refuses @--follow-switch@ without a @--follow-key@. The bytes
hashed are the bytes run: the file is opened once, read through that
descriptor, and executed through that descriptor ('execStored'). Whoever may
sign documents for a host could already declare anything on it; this adds no
power to a key, only to a signature. @url@ needs no trust of its own.

__Which process applies what.__ 'elect' is asked about every verified document
before its seeds are read. A document that names no binary is applied by
whichever runs. One that names this process's own digest is applied. One that
names another is not: the other one is fetched, checked ('checkCandidate') and
started. A binary has a follow cache of its own (@DIR\/SHA256.cache@; the
installed one keeps @--follow-cache@), so each finds, when it starts, the last
documents that were for it.

__The switch__ happens in the loop's own thread between two commands
('Serve.AtRest'): 'launch' replaces this process's program in place, so a
systemd unit keeps its main pid. Under @salmon-init@ the process exits instead
(PID 1's channel is a descriptor it hands to a supervisor it starts), without
the stand-down an ordinary end of the loop does, and the slot's own command,
the installed binary, starts again and execs the chosen one. The installed
binary is what the unit or the slot names for ever; 'launch', the first thing
it does, is what makes the choice last over restarts and reboots.

__Trial and rollback.__ Before each start of a binary not yet confirmed, the
start is counted on disk. It is confirmed when its first pass is over (failed
nodes included: the binary runs). 'maxStarts' starts without that, and the one
before is back, and the digest is refused until a newer document names it.
A binary that starts and then hangs is not caught: nothing restarts it.

__Replays.__ For a label whose documents name binaries the highest @published@
applied is kept on disk ('stateFloor'), and an older document, or one without
@published@, is refused, over restarts and whatever @--follow-refuse-older@
says. Going back is a new document that names the old binary.
-}
module Salmon.Actions.Follow.Switch (
    -- * What a document names
    Named (..),
    namedBinary,
    binaryMember,
    publicUrl,
    maxBinarySize,

    -- * What is kept on disk
    State (..),
    Trial (..),
    Refusal (..),
    Choice (..),
    emptyState,
    readState,
    writeState,
    statePath,
    storedPath,
    storedCache,
    cacheFor,

    -- * Decisions
    Start (..),
    startWith,
    maxStarts,
    tryOut,
    giveUp,
    confirm,
    underFloor,
    raiseFloor,
    stillRefused,

    -- * Starting
    Launched (..),
    launch,
    selfDigest,
    prepareDirectory,
    because,

    -- * Running
    Switch,
    Setup (..),
    newSwitch,
    switchCache,
    switchStatus,
    switchReporter,
    switchProducer,
    elect,
    firstPassOver,

    -- * Fetching and checking
    fetchBinary,
    checkCandidate,
    CheckAnswer (..),
    answerCheck,
) where

import Control.Concurrent.MVar (MVar, modifyMVar, newEmptyMVar, newMVar, putMVar, readMVar, takeMVar)
import Control.Concurrent.STM (TChan, TVar, atomically, newTVarIO, readTVar, retry, writeTChan, writeTVar)
import Control.Exception (IOException, SomeException, bracket, finally, fromException, onException, throwIO, toException, try)
import Control.Monad (filterM, forM, forM_, unless, void, when)
import qualified Crypto.Hash.SHA256 as SHA256
import Data.Aeson (FromJSON (..), ToJSON (..), Value (..), eitherDecode, eitherDecodeStrict, encode, object, withObject, (.!=), (.:), (.:?), (.=))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Aeson.Types (parseEither)
import Data.Bits ((.&.))
import Data.ByteString (ByteString)
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Internal as ByteString (createAndTrim)
import qualified Data.ByteString.Char8 as Char8
import qualified Data.ByteString.Lazy as LByteString
import Data.Char (isDigit)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import Data.List (isPrefixOf, isSuffixOf)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, isJust, isNothing)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Data.Time.Clock (UTCTime)
import Foreign.C.Error (throwErrno)
import Foreign.C.String (CString)
import Foreign.C.Types (CInt (..))
import Foreign.Marshal.Array (withArray0)
import Foreign.Ptr (Ptr, nullPtr)
import qualified Network.HTTP.Client as HTTP
import Network.HTTP.Types (statusCode)
import Numeric (showHex)
import System.Directory (canonicalizePath, createDirectoryIfMissing, doesDirectoryExist, doesFileExist, listDirectory, removeDirectoryRecursive, removeFile, renameFile)
import System.Environment (getEnvironment)
import System.Exit (ExitCode (..))
import System.FilePath (takeDirectory, (</>))
import System.IO (hFlush, stderr, stdout)
import System.IO.Error (ioeGetErrorString, ioeGetErrorType, isUserError)
import qualified System.Posix.Env.ByteString as PosixEnv
import qualified System.Posix.Files as Posix
import qualified System.Posix.IO as Posix
import qualified System.Posix.IO.ByteString as PosixBytes
import System.Posix.Signals (Handler (Ignore), installHandler, sigHUP)
import System.Posix.Types (Fd (..), FileMode)
import System.Posix.Unistd (fileSynchronise)
import System.Posix.User (getEffectiveUserID)
import qualified System.Process as Process
import qualified System.Process.ByteString.Lazy as ProcessBytes
import System.Timeout (timeout)
import Text.Read (readMaybe)

import Salmon.Actions.Follow (Cached (..), Document (..), Election (..), Label, Occasion (..), Verifier, cachePath, labelText, readCacheEntry, writeCache)
import Salmon.Actions.Serve (BinaryState (..), BinaryStatus (..), Line (..), Origin (..), Producer (..), Rest (..))
import Salmon.Builtin.Nodes.Binary (detachedStdin)
import Salmon.Builtin.Platform (Platform, elfProblem, localPlatform, platformName)

-------------------------------------------------------------------------------
-- what a document names

data Named = Named
    { namedUrl :: !Text
    , namedDigest :: !Text
    -- ^ SHA-256, 64 lowercase hex digits (it becomes a file name)
    , namedSize :: !Int
    }
    deriving (Show, Eq)

instance ToJSON Named where
    toJSON n = object ["url" .= n.namedUrl, "sha256" .= n.namedDigest, "size" .= n.namedSize]

instance FromJSON Named where
    parseJSON = withObject "a binary" $ \o -> do
        url <- o .: "url"
        digest <- o .: "sha256"
        size <- o .: "size"
        unless (isDigest digest) $ fail "sha256 is not 64 lowercase hex digits"
        unless (size > 0 && size <= maxBinarySize) $ fail ("size is not between 1 and " <> show maxBinarySize)
        either (fail . Text.unpack) pure (urlProblem url)
        pure (Named url digest size)

-- | 512 MiB: no document can make a host fetch more.
maxBinarySize :: Int
maxBinarySize = 512 * 1024 * 1024

isDigest :: Text -> Bool
isDigest t = Text.length t == 64 && Text.all (`elem` ("0123456789abcdef" :: String)) t

urlProblem :: Text -> Either Text ()
urlProblem url
    | Just path <- Text.stripPrefix "file://" url =
        if "/" `Text.isPrefixOf` path && not (Text.any (`elem` ("?#" :: String)) path) then Right () else Left "a file:// url is file:// and an absolute path, without ? or #"
    | Just rest <- web, not (Text.null (host rest)) =
        if "@" `Text.isInfixOf` host rest then Left "the url holds a user or a password" else Right ()
    | otherwise = Left "the url is not https://, http:// or file:///"
  where
    web = case Text.stripPrefix "https://" url of
        Just rest -> Just rest
        Nothing -> Text.stripPrefix "http://" url
    host = Text.takeWhile (`notElem` ("/?#" :: String))

-- | A url as reports may show it: a query string may be a credential (a
-- pre-signed bucket address), so neither it nor a fragment is.
publicUrl :: Text -> Text
publicUrl = Text.takeWhile (`notElem` ("?#" :: String))

-- | The document member holding these.
binaryMember :: Map Text Named -> Value
binaryMember = toJSON

{- | The binary a verified document names for this platform: 'Nothing' when it
names none at all, a reason when what it says cannot be used (no entry for
this platform, or no @published@, without which a replay cannot be told).
-}
namedBinary :: Platform -> LByteString.ByteString -> Either Text (Maybe Named)
namedBinary platform bytes = case eitherDecode bytes of
    Right (Object o) | Just v <- KeyMap.lookup "binary" o -> do
        entries <- either (Left . ("the document's `binary`: " <>) . Text.pack) Right (parseEither parseJSON v)
        named <- case Map.lookup (platformName platform) (entries :: Map Text Named) of
            Nothing -> Left ("the document names no binary for " <> platformName platform <> " (it has " <> Text.intercalate ", " (Map.keys entries) <> ")")
            Just n -> Right n
        case KeyMap.lookup "published" o of
            Just (String _) -> Right (Just named)
            _ -> Left "the document names a binary and has no `published`, so an older one served again could not be told from it"
    _ -> Right Nothing

-------------------------------------------------------------------------------
-- the state

data Choice
    = -- | the program the service or the slot was installed with
      Installed
    | -- | the one kept under this digest
      Stored !Text
    deriving (Show, Eq)

instance ToJSON Choice where
    toJSON Installed = Null
    toJSON (Stored d) = String d

instance FromJSON Choice where
    parseJSON Null = pure Installed
    parseJSON v = do
        d <- parseJSON v
        unless (isDigest d) $ fail "not a digest"
        pure (Stored d)

data Trial = Trial
    { trialDigest :: !Text
    , trialStarts :: !Int
    , trialLabel :: !Text
    , trialDocument :: !Text
    , trialPublished :: !(Maybe UTCTime)
    }
    deriving (Show, Eq)

data Refusal = Refusal
    { refusalWhy :: !Text
    , refusalPublished :: !(Maybe UTCTime)
    -- ^ of the document that named it: a newer one may try again
    , refusalLabel :: !Text
    , refusalDocument :: !Text
    }
    deriving (Show, Eq)

data State = State
    { stateCurrent :: !Choice
    , statePrevious :: !Choice
    , stateTrial :: !(Maybe Trial)
    , stateRefused :: !(Map Text Refusal)
    , stateFloor :: !(Map Text UTCTime)
    -- ^ by label, only of labels whose documents have named a binary
    , stateFailed :: !(Maybe Text)
    -- ^ the last digest given up, until a binary is confirmed
    }
    deriving (Show, Eq)

emptyState :: State
emptyState = State Installed Installed Nothing Map.empty Map.empty Nothing

instance ToJSON State where
    toJSON s =
        object
            [ "salmon-switch" .= (1 :: Int)
            , "current" .= s.stateCurrent
            , "previous" .= s.statePrevious
            , "trial" .= s.stateTrial
            , "refused" .= s.stateRefused
            , "floor" .= s.stateFloor
            , "failed" .= s.stateFailed
            ]

instance FromJSON State where
    parseJSON = withObject "salmon switch state" $ \o -> do
        v <- o .: "salmon-switch"
        unless (v == (1 :: Int)) $ fail ("unsupported format: salmon-switch=" <> show v)
        State <$> o .: "current" <*> o .: "previous" <*> o .: "trial" <*> o .: "refused" <*> o .: "floor" <*> o .: "failed"

instance ToJSON Trial where
    toJSON t = object ["sha256" .= t.trialDigest, "starts" .= t.trialStarts, "label" .= t.trialLabel, "document" .= t.trialDocument, "published" .= t.trialPublished]

instance FromJSON Trial where
    parseJSON = withObject "trial" $ \o -> do
        t <- Trial <$> o .: "sha256" <*> o .: "starts" <*> o .: "label" <*> o .: "document" <*> o .:? "published"
        unless (isDigest t.trialDigest) $ fail "not a digest"
        pure t

instance ToJSON Refusal where
    toJSON x = object ["why" .= x.refusalWhy, "published" .= x.refusalPublished, "label" .= x.refusalLabel, "document" .= x.refusalDocument]

instance FromJSON Refusal where
    parseJSON = withObject "refusal" $ \o -> Refusal <$> o .: "why" <*> o .:? "published" <*> o .:? "label" .!= "" <*> o .:? "document" .!= ""

statePath :: FilePath -> FilePath
statePath dir = dir </> "state.json"

-- | Where a binary is kept, once its digest was found right.
storedPath :: FilePath -> Text -> FilePath
storedPath dir digest = dir </> Text.unpack digest

-- | Its own follow cache.
storedCache :: FilePath -> Text -> FilePath
storedCache dir digest = storedPath dir digest <> ".cache"

{- | The follow cache of the process with this digest: the one given
(@--follow-cache@) for the installed program. A binary on trial or chosen has
its own, also when its bytes are the installed program's.
-}
cacheFor :: FilePath -> FilePath -> State -> Text -> FilePath
cacheFor dir installed s self
    | self `elem` seats = storedCache dir self
    | otherwise = installed
  where
    seats = [d | Stored d <- [s.stateCurrent]] <> [t.trialDigest | Just t <- [s.stateTrial]]

-- | A missing file is 'emptyState'; one that does not read is a reason.
readState :: FilePath -> IO (Either Text State)
readState dir = do
    there <- doesFileExist (statePath dir)
    if not there
        then pure (Right emptyState)
        else do
            bytes <- try (ByteString.readFile (statePath dir))
            pure $ case bytes of
                Left e -> Left (because (toException (e :: IOException)))
                Right b -> either (Left . ((Text.pack (statePath dir) <> " does not read: ") <>) . Text.pack) Right (eitherDecodeStrict b)

-- | To a new file, synced, renamed over the old one. May throw.
writeState :: FilePath -> State -> IO ()
writeState dir s = do
    let tmp = statePath dir <> ".tmp"
    removeIfThere tmp
    writeNew tmp 0o600 (\put -> put (LByteString.toStrict (encode s)))
    renameFile tmp (statePath dir)
    syncDirectory dir

-------------------------------------------------------------------------------
-- decisions

data Start
    = -- | go on as this program
      Stay
    | -- | become the one under this digest
      Become !Text
    deriving (Show, Eq)

-- | How often a binary may be started before its first pass is over.
maxStarts :: Int
maxStarts = 3

{- | What the program with this digest does when it starts, and the state to
have on disk before it does. The one chosen, or on trial, stays: whatever the
state, a second 'startWith' as the program 'Become' names is a 'Stay', so
there is no loop.
-}
startWith :: Text -> State -> (State, Start)
startWith self s = case s.stateTrial of
    Just t
        | t.trialDigest == self -> (s, Stay)
        | t.trialStarts >= maxStarts ->
            startWith self (giveUp t.trialDigest ("it was started " <> Text.pack (show t.trialStarts) <> " times and never got through its first pass") s)
        | otherwise -> (s{stateTrial = Just t{trialStarts = t.trialStarts + 1}}, Become t.trialDigest)
    Nothing -> case s.stateCurrent of
        Stored d | d /= self -> (s, Become d)
        _ -> (s, Stay)

-- | A checked binary, to be started next.
tryOut :: Named -> Label -> Document -> State -> State
tryOut n lbl doc s =
    (raiseFloor lbl doc.docPublished True s)
        { stateTrial = Just (Trial n.namedDigest 0 (labelText lbl) doc.docId doc.docPublished)
        , stateRefused = Map.delete n.namedDigest s.stateRefused
        , stateFailed = Nothing
        }

{- | This digest will not do. On trial, the one before goes on; it, or one
that never got so far, is refused until a newer document names it. The chosen
one (its file is gone or damaged) gives way to the one before it, else to the
installed one, and is not refused: fetched again, it may be fine.
-}
giveUp :: Text -> Text -> State -> State
giveUp digest why s = case s.stateTrial of
    Just t
        | t.trialDigest == digest ->
            s
                { stateTrial = Nothing
                , stateRefused = Map.insert digest (Refusal why t.trialPublished t.trialLabel t.trialDocument) s.stateRefused
                , stateFailed = Just digest
                }
    _
        | s.stateCurrent == Stored digest ->
            s
                { stateCurrent = if s.statePrevious == s.stateCurrent then Installed else s.statePrevious
                , statePrevious = Installed
                }
        | otherwise -> s

-- | The first pass of the program with this digest is over.
confirm :: Text -> State -> State
confirm self s = case s.stateTrial of
    Just t
        | t.trialDigest == self ->
            s
                { stateCurrent = Stored self
                , statePrevious = if s.stateCurrent == Stored self then s.statePrevious else s.stateCurrent
                , stateTrial = Nothing
                , stateFailed = Nothing
                }
    _ -> s

-- | Why a document of this label and @published@ is too old to be listened to.
underFloor :: Label -> Maybe UTCTime -> State -> Maybe Text
underFloor lbl published s = case (Map.lookup (labelText lbl) s.stateFloor, published) of
    (Nothing, _) -> Nothing
    (Just _, Nothing) -> Just "it has no `published`, and an earlier document of this label named a binary: an older one could not be told from it"
    (Just newest, Just p)
        | p < newest -> Just ("it was published before the one last applied (" <> showTime p <> ", then " <> showTime newest <> "); to go back, publish a new document")
        | otherwise -> Nothing
  where
    showTime = Text.pack . show

-- | A label gets a floor with the first document naming a binary.
raiseFloor :: Label -> Maybe UTCTime -> Bool -> State -> State
raiseFloor lbl published naming s = case published of
    Just p | naming || Map.member (labelText lbl) s.stateFloor -> s{stateFloor = Map.insertWith max (labelText lbl) p s.stateFloor}
    _ -> s

-- | Whether a refusal still holds for a document published then.
stillRefused :: Text -> Maybe UTCTime -> State -> Maybe Refusal
stillRefused digest published s = case Map.lookup digest s.stateRefused of
    Just x | not (published > x.refusalPublished) -> Just x
    _ -> Nothing

-------------------------------------------------------------------------------
-- starting

data Launched = Launched
    { launchedSelf :: !Text
    , launchedState :: !(Either Text State)
    }
    deriving (Show, Eq)

{- | The first thing a follower with @--follow-switch@ does, before it holds
anything: become the chosen binary, or come back and go on as this one. Comes
back too when that one cannot be started, having said so and written it down.
Throws when the directory is no place to keep programs ('prepareDirectory').
-}
launch :: (Text -> IO ()) -> FilePath -> IO Launched
launch say dir = do
    prepareDirectory dir
    self <- selfDigest
    st <- readState dir
    case st of
        Left why -> do
            say ("the state of the binary switch cannot be read, going on as the installed one: " <> why)
            pure (Launched self (Left why))
        Right s -> Launched self . Right <$> go self s
  where
    go self s = do
        let (s', start) = startWith self s
        written <- try (when (s' /= s) (writeState dir s'))
        case (written, start) of
            (Left (e :: SomeException), _) -> do
                -- a start that cannot be counted could go on for ever
                say ("cannot write " <> Text.pack (statePath dir) <> ", going on as this binary: " <> because e)
                pure s
            (_, Stay) -> pure s'
            (_, Become d) -> do
                say ("becoming the binary " <> Text.take 12 d)
                failed <- try (execStored dir d)
                let why = case failed of
                        Left (e :: SomeException) -> because e
                        Right () -> "it did not start"
                say ("the binary " <> Text.take 12 d <> " cannot be started: " <> why)
                let s'' = giveUp d ("it cannot be started: " <> why) s'
                if s'' == s' then pure s' else writeState dir s'' >> go self s''

-- | SHA-256 of the program this process runs, from the kernel's own link to it.
selfDigest :: IO Text
selfDigest = bracket (Posix.openFd "/proc/self/exe" Posix.ReadOnly Posix.defaultFileFlags{Posix.cloexec = True}) Posix.closeFd (fmap fst . hashFd)

-- | Digest and length of what the descriptor holds.
hashFd :: Fd -> IO (Text, Int)
hashFd fd = go SHA256.init 0
  where
    go !ctx !n = do
        chunk <- readFd fd 262144
        if ByteString.null chunk
            then pure (hex (SHA256.finalize ctx), n)
            else go (SHA256.update ctx chunk) (n + ByteString.length chunk)

-- | Up to so many bytes; none at the end.
readFd :: Fd -> Int -> IO ByteString
readFd fd n = ByteString.createAndTrim n (\p -> fromIntegral <$> Posix.fdReadBuf fd p (fromIntegral n))

hex :: ByteString -> Text
hex = Text.concat . map byte . ByteString.unpack
  where
    byte w = Text.justifyRight 2 '0' (Text.pack (showHex w ""))

-- | The stored file, its digest found right through the descriptor handed on.
withStored :: FilePath -> Text -> (Fd -> IO a) -> IO a
withStored dir digest act =
    bracket (Posix.openFd (storedPath dir digest) Posix.ReadOnly Posix.defaultFileFlags{Posix.cloexec = True, Posix.nofollow = True, Posix.nonBlock = True}) Posix.closeFd $ \fd -> do
        st <- Posix.getFdStatus fd
        unless (Posix.isRegularFile st) $ failed "the stored binary is not a file"
        (found, _) <- hashFd fd
        when (found /= digest) $ failed "the stored binary is damaged: its digest is another one"
        act fd

{- | Replace this process's program with a stored one, same arguments, same
environment, same pid. Comes back only by throwing. Every other descriptor is
closed by the kernel at the exec except the three standard ones and PID 1's
channel, if this process has not taken it yet.
-}
execStored :: FilePath -> Text -> IO ()
execStored dir digest = withStored dir digest $ \(Fd fd) -> do
    argv <- filter (not . ByteString.null) . Char8.split '\0' <$> ByteString.readFile "/proc/self/cmdline"
    env <- PosixEnv.getEnvironment
    let channel = lookup "SALMON_INIT_FD" env >>= readMaybe . Char8.unpack :: Maybe Int
    fds <- listDirectory "/proc/self/fd"
    forM_ [n | Just n <- map readMaybe fds, n > 2, Just n /= channel] $ \n ->
        void (try @IOException (Posix.setFdOption (Fd (fromIntegral n)) Posix.CloseOnExec True))
    hFlush stdout
    hFlush stderr
    -- an ignored signal stays ignored over the exec, a handler does not:
    -- a hang-up now must not end what is starting
    old <- installHandler sigHUP Ignore Nothing
    let envp = [k <> "=" <> v | (k, v) <- env]
    withStrings argv $ \cargv -> withStrings envp $ \cenvp ->
        (c_fexecve fd cargv cenvp >> throwErrno "fexecve") `onException` installHandler sigHUP old Nothing

withStrings :: [ByteString] -> (Ptr CString -> IO a) -> IO a
withStrings strs act = go strs []
  where
    go [] acc = withArray0 nullPtr (reverse acc) act
    go (x : xs) acc = ByteString.useAsCString x (\c -> go xs (c : acc))

foreign import ccall unsafe "unistd.h fexecve"
    c_fexecve :: CInt -> Ptr CString -> Ptr CString -> IO CInt

{- | Make the directory (0700) if need be, and refuse one where somebody else
could put a program: a link, another user's, writable by others, or under a
directory where others may rename it.
-}
prepareDirectory :: FilePath -> IO ()
prepareDirectory dir = do
    unless ("/" `isPrefixOf` dir) $ failed (dir <> " is not an absolute path")
    there <- try @IOException (Posix.getSymbolicLinkStatus dir)
    case there of
        Right _ -> pure ()
        Left _ -> createDirectoryIfMissing True (takeDirectory dir) >> Posix.setFileCreationMask 0o077 >>= \old -> createDirectoryIfMissing False dir `finally` Posix.setFileCreationMask old
    st <- Posix.getSymbolicLinkStatus dir
    me <- getEffectiveUserID
    unless (Posix.isDirectory st) $ failed (dir <> " is not a directory")
    when (Posix.fileOwner st /= me) $ failed (dir <> " belongs to another user")
    when (othersWrite st) $ failed (dir <> " is writable by others (chmod 700 it)")
    above <- parents . takeDirectory <$> canonicalizePath dir
    forM_ above $ \p -> do
        pst <- Posix.getFileStatus p
        -- not the group's: a home directory made with umask 002 is its owner's
        -- own group's, and is as good as closed
        when (Posix.fileMode pst .&. 0o1002 == 0o002) $ failed (p <> ", above " <> dir <> ", is writable by others")
  where
    othersWrite st = Posix.fileMode st .&. 0o022 /= 0
    parents p = p : if takeDirectory p == p then [] else parents (takeDirectory p)

-- | An exception's text, without the @user error@ around this module's own.
because :: SomeException -> Text
because e = case fromException e of
    Just io | isUserError io -> Text.pack (ioeGetErrorString io)
    _ -> Text.pack (show e)

failed :: String -> IO a
failed = throwIO . userError

-------------------------------------------------------------------------------
-- running

data Setup = Setup
    { setupDir :: !FilePath
    , setupCache :: !FilePath
    -- ^ @--follow-cache@
    , setupLabels :: ![Label]
    , setupLaunched :: !Launched
    , setupWrong :: Document -> [Text]
    -- ^ what of a document this program cannot apply
    , setupManager :: HTTP.Manager
    , setupCheckArgs :: String -> Maybe [String]
    -- ^ the arguments that make a candidate check itself, given the nonce to
    -- answer: those it would be started with, but for the command
    , setupStartOver :: Maybe (IO ())
    -- ^ in place of 'launch': under PID 1, end this process at once
    , setupSay :: Text -> IO ()
    }

data Switch = Switch
    { swSetup :: Setup
    , swState :: MVar (Either Text State)
    , swStatus :: IORef BinaryStatus
    , swReport :: IORef (BinaryStatus -> IO ())
    , swSaid :: IORef (Maybe BinaryStatus)
    , swWants :: IORef (Map Label (Text, Cached))
    -- ^ by label, the digest its latest document names, and that document
    , swMine :: IORef Bool
    -- ^ a document naming this program has been elected
    , swInbox :: TVar (Maybe (TChan Line))
    , swCache :: FilePath
    }

newSwitch :: Setup -> IO Switch
newSwitch setup = do
    let l = setup.setupLaunched
    Switch setup
        <$> newMVar l.launchedState
        <*> newIORef (firstStatus l)
        <*> newIORef (const (pure ()))
        <*> newIORef Nothing
        <*> newIORef Map.empty
        <*> newIORef False
        <*> newTVarIO Nothing
        <*> pure (either (const setup.setupCache) (\s -> cacheFor setup.setupDir setup.setupCache s l.launchedSelf) l.launchedState)

-- | What 'launch' left behind, before any document is read.
firstStatus :: Launched -> BinaryStatus
firstStatus l = case l.launchedState of
    Left why -> base{binaryState = BinaryKept, binaryWhy = Just why}
    Right s
        | Just t <- s.stateTrial
        , t.trialDigest == self ->
            base{binaryState = BinaryTrial, binaryNamed = True, binaryLabel = Just t.trialLabel, binaryDocument = Just t.trialDocument}
        | Just d <- s.stateFailed
        , Just x <- Map.lookup d s.stateRefused ->
            (seat s){binaryState = BinaryKept, binaryWanted = Just d, binaryLabel = Just x.refusalLabel, binaryDocument = Just x.refusalDocument, binaryWhy = Just x.refusalWhy}
        | otherwise -> seat s
  where
    self = l.launchedSelf
    base = BinaryStatus BinaryRuns self False Nothing Nothing Nothing Nothing
    seat s = base{binaryNamed = s.stateCurrent == Stored self}

-- | The follow cache of the program that runs.
switchCache :: Switch -> FilePath
switchCache = swCache

switchStatus :: Switch -> IO BinaryStatus
switchStatus sw = readIORef sw.swStatus

-- | Where each change of 'switchStatus' is said, from now on; the present one
-- is said at once unless there is nothing to say of it.
switchReporter :: Switch -> (BinaryStatus -> IO ()) -> IO ()
switchReporter sw f = do
    writeIORef sw.swReport f
    st <- readIORef sw.swStatus
    when (st.binaryState /= BinaryRuns) (setStatus sw (const st))

setStatus :: Switch -> (BinaryStatus -> BinaryStatus) -> IO ()
setStatus sw f = do
    st <- f <$> readIORef sw.swStatus
    writeIORef sw.swStatus st
    said <- readIORef sw.swSaid
    unless (said == Just st) $ do
        writeIORef sw.swSaid (Just st)
        report <- readIORef sw.swReport
        report st

-- | Gives 'elect' the loop's inbox; types nothing.
switchProducer :: Switch -> Producer
switchProducer sw = Producer $ \inbox -> do
    atomically (writeTVar sw.swInbox (Just inbox))
    atomically retry `finally` atomically (writeTVar sw.swInbox Nothing)

{- | A pass is over (or, when nothing converges by itself, a declaration is
made). If a document that names this program was elected before it, the program
is the one chosen from now on, and binaries other than it and the one before
are deleted.
-}
firstPassOver :: Switch -> IO ()
firstPassOver sw = readIORef sw.swMine >>= \mine -> when mine $ do
    now <- modifyMVar sw.swState $ \est -> case est of
        Right s | s' <- confirm self s, s' /= s -> do
            written <- try (writeState sw.swSetup.setupDir s')
            case written of
                Left (e :: SomeException) -> do
                    sw.swSetup.setupSay ("cannot write down that this binary works: " <> because e)
                    pure (est, Nothing)
                Right () -> pure (Right s', Just s')
        _ -> pure (est, Nothing)
    forM_ now $ \s -> do
        setStatus sw (\b -> if b.binaryState == BinaryTrial then b{binaryState = BinaryRuns} else b)
        sweep sw.swSetup.setupDir s
  where
    self = sw.swSetup.setupLaunched.launchedSelf

-- | Delete what is neither chosen, nor the one before, nor on trial.
sweep :: FilePath -> State -> IO ()
sweep dir s = do
    names <- either (\(_ :: IOException) -> []) id <$> try (listDirectory dir)
    let kept = [Text.unpack d | Stored d <- [s.stateCurrent, s.statePrevious]] <> [Text.unpack t.trialDigest | Just t <- [s.stateTrial]]
        ours n = isDigest (Text.pack (takeWhile (/= '.') n))
    forM_ [n | n <- names, ours n, takeWhile (/= '.') n `notElem` kept] $ \n -> do
        let path = dir </> n
        isDir <- doesDirectoryExist path
        void (try @IOException (if isDir then removeDirectoryRecursive path else removeFile path))

{- | Whether a verified document is this program's to apply. See the module's
summary; the order of the questions is the order they are safe in: is it
readable, is it too old, whose is it.
-}
elect :: Switch -> Occasion -> Label -> Cached -> LByteString.ByteString -> IO Election
elect sw occasion lbl cached inner = case namedBinary localPlatform inner of
    Left why -> pure (Refuse why)
    Right mnamed -> case eitherDecode inner of
        -- the follower's own parser says what is wrong with it
        Left _ -> pure Apply
        Right doc -> case occasion of
            Replaying -> do
                wants mnamed
                if isOurs mnamed then judge doc (mine mnamed >> pure Apply) else pure Leave
            FromRegistry ->
                readMVar sw.swState >>= \est -> case est of
                    Left why -> pure (Refuse why)
                    Right s
                        | Just why <- underFloor lbl doc.docPublished s -> pure (Refuse why)
                        | isOurs mnamed -> do
                            wants mnamed
                            judge doc (ours doc (isJust mnamed))
                        | Just n <- mnamed -> do
                            wants mnamed
                            others <- readIORef sw.swWants
                            other n doc s [labelText l | (l, (d, _)) <- Map.toList others, d /= n.namedDigest]
                        | otherwise -> pure Apply
  where
    setup = sw.swSetup
    self = setup.setupLaunched.launchedSelf
    isOurs = maybe True ((== self) . namedDigest)
    wants mnamed = modifyIORef' sw.swWants (maybe (Map.delete lbl) (\n -> Map.insert lbl (n.namedDigest, cached)) mnamed)
    mine mnamed = when (isJust mnamed) (writeIORef sw.swMine True)
    judge doc k = case setup.setupWrong doc of
        [] -> k
        why -> pure (Refuse (Text.intercalate "\n" why))

    ours doc naming = do
        kept <- change (raiseFloor lbl doc.docPublished naming)
        case kept of
            Left why -> pure (Refuse why)
            Right s -> do
                when naming (writeIORef sw.swMine True)
                let trying = fmap trialDigest s.stateTrial == Just self
                when naming $
                    setStatus sw (\b -> b{binaryState = if trying then BinaryTrial else BinaryRuns, binaryWanted = Nothing, binaryLabel = Just (labelText lbl), binaryDocument = Just doc.docId, binaryWhy = Nothing})
                -- a newer document of this label that names none: what the one
                -- before it named is no longer wanted
                unless naming $
                    setStatus sw (\b -> if b.binaryState == BinaryKept && b.binaryLabel == Just (labelText lbl) then b{binaryState = BinaryRuns, binaryWanted = Nothing, binaryDocument = Just doc.docId, binaryWhy = Nothing} else b)
                pure Apply

    other n doc s conflicting
        | Just x <- stillRefused n.namedDigest doc.docPublished s = keep n doc x.refusalWhy
        | (l : _) <- conflicting = keep n doc ("the document of " <> l <> " names another binary: every label a host follows has to name the same one")
        | otherwise = do
            -- a try after a failure goes on saying why the last one failed
            shown <- readIORef sw.swStatus
            unless (shown.binaryState == BinaryKept && shown.binaryWanted == Just n.namedDigest && shown.binaryDocument == Just doc.docId) $
                say BinarySwitching n doc Nothing
            sweep setup.setupDir s
            got <- fetchBinary setup.setupManager setup.setupDir n
            case got of
                Left why -> keep n doc why
                Right () -> do
                    handOver n
                    checked <- checkCandidate setup.setupDir n.namedDigest (map labelText setup.setupLabels) setup.setupCheckArgs
                    case checked of
                        Left (True, why) -> do
                            _ <- change (\st -> giveUp n.namedDigest why (tryOut n lbl doc st){stateFloor = st.stateFloor})
                            keep n doc why
                        Left (False, why) -> keep n doc why
                        Right () -> replace n doc

    keep n doc why = say BinaryKept n doc (Just why) >> pure Leave
    say st n doc why =
        setStatus sw (\b -> b{binaryState = st, binaryWanted = Just n.namedDigest, binaryLabel = Just (labelText lbl), binaryDocument = Just doc.docId, binaryWhy = why})

    change f = modifyMVar sw.swState $ \est -> case est of
        Left why -> pure (est, Left why)
        Right s
            | f s == s -> pure (est, Right s)
            | otherwise -> do
                written <- try (writeState setup.setupDir (f s))
                pure $ case written of
                    Left (e :: SomeException) -> (est, Left ("cannot write " <> Text.pack (statePath setup.setupDir) <> ": " <> because e))
                    Right () -> (Right (f s), Right (f s))

    -- the documents the candidate is to start from, in its own cache: those
    -- that name it, and those in force that name nobody
    handOver n = do
        let dir = storedCache setup.setupDir n.namedDigest
        latest <- readIORef sw.swWants
        forM_ setup.setupLabels $ \l -> do
            entry <- case Map.lookup l latest of
                Just (d, c) -> pure (if d == n.namedDigest then Just c else Nothing)
                Nothing -> either (const Nothing) id <$> readCacheEntry sw.swCache l
            case entry of
                Just c -> writeCache dir l c
                Nothing -> removeIfThere (cachePath dir l)

    replace n doc = do
        answer <- newEmptyMVar
        let act held
                | not (null held) = putMVar answer (Left ("it would end what this process holds itself and cannot be taken up again: " <> Text.intercalate ", " held))
                | otherwise = do
                    begun <- change (tryOut n lbl doc)
                    case begun of
                        Left why -> putMVar answer (Left why)
                        Right _ -> do
                            setup.setupSay ("switching to the binary " <> Text.take 12 n.namedDigest <> " that " <> labelText lbl <> " names (id=" <> doc.docId <> ")")
                            gone <- try $ case setup.setupStartOver of
                                Just startOver -> startOver >> pure (Left "this process did not end")
                                Nothing -> launchedState <$> launch setup.setupSay setup.setupDir
                            -- still here: it could not be started, and
                            -- 'launch' has written down why
                            let left = case gone of
                                    Left (e :: SomeException) -> Left (because e)
                                    Right r -> r
                            putMVar answer left
        inbox <- atomically (readTVar sw.swInbox >>= maybe retry pure)
        atomically (writeTChan inbox (AtRest (Origin "switch") (Rest act)))
        left <- takeMVar answer
        case left of
            Left why -> keep n doc why
            Right s -> do
                modifyMVar sw.swState (const (pure (Right s, ())))
                keep n doc (maybe "it could not be started" refusalWhy (Map.lookup n.namedDigest s.stateRefused))

-------------------------------------------------------------------------------
-- fetching

{- | Have the named binary under its digest, fetching it unless it is there.
It is written to a new file no longer than the size announced, hashed as it
sits on disk, and only then given its name and the right to be run.
-}
fetchBinary :: HTTP.Manager -> FilePath -> Named -> IO (Either Text ())
fetchBinary mgr dir n = do
    there <- try (withStored dir n.namedDigest (const (pure ())))
    case there of
        Right () -> pure (Right ())
        Left (_ :: SomeException) -> do
            removeIfThere part
            removeIfThere final
            outcome <- try (timeout totalTime get)
            case outcome of
                Right (Just (Right ())) -> pure (Right ())
                Right (Just (Left why)) -> removeIfThere part >> pure (Left why)
                Right Nothing -> removeIfThere part >> pure (Left (from <> " took more than " <> Text.pack (show (totalTime `div` 60000000)) <> " minutes"))
                Left (e :: SomeException) -> removeIfThere part >> pure (Left (because e))
  where
    part = final <> ".part"
    final = storedPath dir n.namedDigest
    from = publicUrl n.namedUrl
    totalTime = 30 * 60 * 1000000 :: Int
    stall = 60 * 1000000 :: Int

    get = do
        got <- case Text.stripPrefix "file://" n.namedUrl of
            Just path -> local (Text.unpack path)
            Nothing -> remote
        case got of
            Left why -> pure (Left why)
            Right () -> do
                (found, size) <- bracket (Posix.openFd part Posix.ReadOnly Posix.defaultFileFlags{Posix.cloexec = True, Posix.nofollow = True}) Posix.closeFd hashFd
                if size /= n.namedSize || found /= n.namedDigest
                    then pure (Left (from <> " is not what the document signs: " <> Text.pack (show size) <> " bytes with sha256 " <> found <> ", not " <> Text.pack (show n.namedSize) <> " with " <> n.namedDigest))
                    else do
                        Posix.setFileMode part 0o500
                        renameFile part final
                        syncDirectory dir
                        pure (Right ())

    -- everything the reader gives, unless it is more than announced
    copy reader = do
        tooLong <- newIORef False
        writeNew part 0o600 $ \put -> do
            let go !had = do
                    chunk <- maybe (failed "nothing came for a minute") pure =<< timeout stall reader
                    let had' = had + ByteString.length chunk
                    if ByteString.null chunk
                        then pure ()
                        else if had' > n.namedSize then writeIORef tooLong True else put chunk >> go had'
            go 0
        long <- readIORef tooLong
        pure (if long then Left (from <> " is longer than the " <> Text.pack (show n.namedSize) <> " bytes the document signs") else Right ())

    local path = do
        opened <- try (Posix.openFd path Posix.ReadOnly Posix.defaultFileFlags{Posix.cloexec = True, Posix.nonBlock = True})
        case opened of
            Left (e :: IOException) -> pure (Left ("cannot read " <> from <> ": " <> Text.pack (show (ioeGetErrorType e))))
            Right fd -> (`finally` Posix.closeFd fd) $ do
                st <- Posix.getFdStatus fd
                if Posix.isRegularFile st then copy (readFd fd 262144) else pure (Left (from <> " is not a file"))

    remote = do
        req <- HTTP.parseRequest (Text.unpack n.namedUrl)
        answered <- try . HTTP.withResponse req{HTTP.decompress = const False} mgr $ \resp ->
            case statusCode (HTTP.responseStatus resp) of
                200 -> copy (HTTP.brRead (HTTP.responseBody resp))
                code -> pure (Left (from <> " answered " <> Text.pack (show code)))
        -- http-client's own text quotes the request, query string included
        pure $ case answered of
            Right r -> r
            Left (HTTP.InvalidUrlException _ why) -> Left (from <> ": " <> Text.pack why)
            Left (HTTP.HttpExceptionRequest _ content) -> Left $ case content of
                HTTP.ConnectionTimeout -> from <> ": the connection timed out"
                HTTP.ResponseTimeout -> from <> ": no answer in time"
                HTTP.ConnectionFailure _ -> from <> ": cannot connect"
                HTTP.TooManyRedirects _ -> from <> ": too many redirects"
                HTTP.ResponseBodyTooShort _ _ -> from <> ": the transfer was cut short"
                HTTP.IncompleteHeaders -> from <> ": the transfer was cut short"
                _ -> from <> ": the transfer failed"

-- | Write a file that must not be there yet, and sync it.
writeNew :: FilePath -> FileMode -> ((ByteString -> IO ()) -> IO a) -> IO a
writeNew path mode act =
    bracket (Posix.openFd path Posix.WriteOnly Posix.defaultFileFlags{Posix.creat = Just mode, Posix.exclusive = True, Posix.nofollow = True, Posix.cloexec = True}) Posix.closeFd $ \fd -> do
        let put bytes = unless (ByteString.null bytes) $ do
                n <- PosixBytes.fdWrite fd bytes
                put (ByteString.drop (fromIntegral n) bytes)
        act put <* fileSynchronise fd

syncDirectory :: FilePath -> IO ()
syncDirectory dir = void . try @IOException $ bracket (Posix.openFd dir Posix.ReadOnly Posix.defaultFileFlags{Posix.cloexec = True}) Posix.closeFd fileSynchronise

removeIfThere :: FilePath -> IO ()
removeIfThere path = void (try @IOException (removeFile path))

-------------------------------------------------------------------------------
-- the check

-- | What a candidate says of itself, one line of JSON.
data CheckAnswer = CheckAnswer
    { answerNonce :: !Text
    , answerSelf :: !Text
    , answerDir :: !Text
    , answerLabels :: ![Text]
    }
    deriving (Show, Eq)

instance ToJSON CheckAnswer where
    toJSON a = object ["salmon-serve-check" .= (1 :: Int), "nonce" .= a.answerNonce, "sha256" .= a.answerSelf, "switch" .= a.answerDir, "labels" .= a.answerLabels]

instance FromJSON CheckAnswer where
    parseJSON = withObject "serve-check answer" $ \o -> do
        v <- o .: "salmon-serve-check"
        unless (v == (1 :: Int)) $ fail "unsupported format"
        CheckAnswer <$> o .: "nonce" <*> o .: "sha256" <*> o .: "switch" <*> o .: "labels"

{- | Run a stored binary, its digest found right first, as @run serve-check@:
it must be a program for this machine, start, and answer for itself
('answerCheck') within a minute. A 'Left' says whether that is the binary's
fault (then it is refused until a newer document names it).
-}
checkCandidate :: FilePath -> Text -> [Text] -> (String -> Maybe [String]) -> IO (Either (Bool, Text) ())
checkCandidate dir digest labels argsFor = do
    looked <- try (withStored dir digest (const (ByteString.take 20 <$> readHead)))
    case looked of
        Left (e :: SomeException) -> pure (Left (False, because e))
        Right header | Just why <- elfProblem localPlatform header -> pure (Left (True, why))
        Right _ -> do
            nonce <- filter (/= '-') <$> readFile "/proc/sys/kernel/random/uuid"
            let word = takeWhile (/= '\n') nonce
            case argsFor word of
                Nothing -> pure (Left (False, "this process was not started as `run serve`, so what to start the other one with is not known"))
                Just args -> run (Text.pack word) args
  where
    readHead = bracket (Posix.openFd (storedPath dir digest) Posix.ReadOnly Posix.defaultFileFlags{Posix.cloexec = True, Posix.nofollow = True}) Posix.closeFd (`readFd` 20)
    run :: Text -> [String] -> IO (Either (Bool, Text) ())
    run nonce args = do
        env <- filter ((/= "SALMON_INIT_FD") . fst) <$> getEnvironment
        ran <- try . timeout (60 * 1000000) $
            detachedStdin (Process.proc (storedPath dir digest) args){Process.env = Just env} (`ProcessBytes.readCreateProcessWithExitCode` "")
        pure $ case ran of
            Left (e :: IOException) -> Left (True, "it does not run here: " <> because (toException e))
            Right Nothing -> Left (False, "it was run to check itself and gave no answer in a minute")
            Right (Just (ExitFailure c, _, err)) -> Left (True, "it was run to check itself and failed (exit " <> Text.pack (show c) <> ")" <> lastWords err)
            Right (Just (ExitSuccess, out, _)) -> case [a | l <- LByteString.split 10 out, Right a <- [eitherDecode l :: Either String CheckAnswer]] of
                (a : _)
                    | a.answerNonce /= nonce || a.answerSelf /= digest -> Left (True, "its answer to the check is not its own")
                    | a.answerDir /= Text.pack dir -> Left (True, "it keeps binaries in " <> a.answerDir <> ", not in " <> Text.pack dir <> ": it would not find itself chosen")
                    | any (`notElem` a.answerLabels) labels -> Left (True, "it does not follow " <> Text.intercalate ", " (filter (`notElem` a.answerLabels) labels))
                    | otherwise -> Right ()
                [] -> Left (True, "it was run to check itself and did not answer")
    lastWords err = case reverse (filter (not . Text.null) (map Text.strip (Text.lines (Text.decodeUtf8Lenient (LByteString.toStrict (LByteString.take 65536 err)))))) of
        [] -> ""
        ls -> ": " <> Text.take 600 (Text.intercalate " / " (reverse (take 4 ls)))

{- | The candidate's side: this program's digest, and what stands in the way
of its applying the documents handed over to it. They are verified again, by
the keys it was itself given.
-}
answerCheck :: FilePath -> Text -> [Label] -> Verifier -> (Document -> [Text]) -> IO (Either [Text] CheckAnswer)
answerCheck dir nonce labels verifier wrong = do
    self <- selfDigest
    found <- forM labels $ \lbl -> do
        entry <- readCacheEntry (storedCache dir self) lbl
        case entry of
            Left why -> pure (Left [about lbl why])
            Right Nothing -> pure (Right False)
            Right (Just c) -> do
                verdict <- verifier lbl c.cachedDigest c.cachedBytes
                pure $ case verdict of
                    Left why -> Left [about lbl why]
                    Right inner -> case (namedBinary localPlatform inner, eitherDecode inner) of
                        (Left why, _) -> Left [about lbl why]
                        (_, Left err) -> Left [about lbl (Text.pack err)]
                        (Right named, Right doc)
                            | why@(_ : _) <- wrong doc -> Left (map (about lbl) why)
                            | Just n <- named, n.namedDigest /= self -> Left [about lbl "names another binary"]
                            | otherwise -> Right (isJust named)
    let problems = concat [ps | Left ps <- found]
    pure $
        if not (null problems)
            then Left problems
            else
                if Right True `notElem` found
                    then Left ["no document handed over names this binary"]
                    else Right (CheckAnswer nonce self (Text.pack dir) (map labelText labels))
  where
    about lbl why = "document of " <> labelText lbl <> ": " <> why
