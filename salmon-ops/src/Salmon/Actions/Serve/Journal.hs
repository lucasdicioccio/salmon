{-# LANGUAGE OverloadedStrings #-}

{- | The file @run serve --journal FILE@ keeps its declarations in, so that a
restart finds them again. "Salmon.Actions.Serve" says what they mean; this
module only reads and writes them.

__What is in it.__ The declarations, and nothing derived from them: no node,
no 'Salmon.Op.Ref.Ref', no convergence state, no tally. A declaration is kept
as the /directive/ it evaluated to, which is what the ledger is keyed by, with
the words and the origin @history@ prints. The graph is expanded again by the
binary that reads the file. An entry is live, or /retiring/: retracted, with
nodes that may still be up. A retiring one leaves once its nodes are down, so
a teardown a crash cut short is finished after the restart.

__The file.__ A header line naming the format and the program, then one line
per change: a checksum, a space, a JSON object ('Record'). A change is one
line whatever it touches (an @only@, a whole document), so it is there
entirely or not at all. 'readState' is strict: a last line without its line
end was being written when the process died, and is dropped (it was not
acknowledged, and nothing was done on its account); anything else that is not
right is a reason to stop, with the number of the line. The file is never
repaired by guessing, and never taken for an empty one.

__Bounded.__ A change that would make what was appended since the last
snapshot larger than the snapshot itself (and than 'slackBytes') is not
appended: the file is replaced by a snapshot, through a temporary file and a
rename. So the file is at most twice what is declared, plus 'slackBytes', and
what a command costs does not grow with the number of commands before it.

__Durable before it is acted on.__ An append is followed by @fdatasync@; a
snapshot by @fsync@ of the file before the rename and of the directory after.

__Private.__ A directive may hold values that are nobody else's business: the
file is @0600@, one that others can read or write is refused, and no reason
given here quotes its contents. One process at a time: a lock on @FILE.lock@
(the file itself is replaced, so it cannot carry the lock), which no child
inherits and which ends with the process however that ends.
-}
module Salmon.Actions.Serve.Journal (
    -- * Declarations
    Source (..),
    Entry (..),
    State (..),
    emptyState,

    -- * The declarations by key
    Book (..),
    bookOf,
    Declared (..),
    declareIn,
    alignTo,
    noteLabel,
    reconcile,
    recordable,

    -- * The format
    Record (..),
    delta,
    applyRecord,
    renderRecord,
    renderSnapshot,
    readState,
    slackBytes,

    -- * The file
    Journal,
    Opened (..),
    openJournal,
    closeJournal,
    journalBook,
    journalHold,
    recordBook,
    JournalStatus (..),
    journalStatus,
    renderJournal,
) where

import Control.Exception (IOException, bracket, bracketOnError, try)
import Control.Monad (foldM, forM_, unless, void, when)
import Data.Aeson (FromJSON (..), ToJSON (..), Value, eitherDecodeStrict, encode, object, withObject, (.!=), (.:), (.:?), (.=))
import Data.Bits ((.&.))
import qualified Data.ByteString as ByteString
import Data.ByteString (ByteString)
import qualified Data.ByteString.Char8 as Char8
import qualified Data.ByteString.Lazy as LByteString
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import qualified Data.List as List
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust, isNothing)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import GHC.IO.Handle.Lock (LockMode (..), hTryLock)
import System.Directory (canonicalizePath, doesDirectoryExist, removeFile, renameFile)
import System.FilePath (takeDirectory, (<.>))
import System.IO (Handle, hClose)
import System.IO.Error (isAlreadyInUseError, isDoesNotExistError)
import qualified System.Posix.Files as Posix
import qualified System.Posix.IO as Posix
import qualified System.Posix.IO.ByteString as PosixBytes
import System.Posix.Types (Fd)
import System.Posix.Unistd (fileSynchronise, fileSynchroniseDataOnly)
import System.Posix.User (getEffectiveUserID)

import qualified Salmon.Actions.Query as Query

-------------------------------------------------------------------------------
-- declarations

-- | Who made a declaration, as 'Salmon.Actions.Serve.Origin' has it.
data Source
    = SourceStdin
    | SourceNamed !Text
    | SourceFile !Text
    | -- | registry, label, document id, digest
      SourceDocument !Text !Text !Text !Text
    deriving (Show, Eq)

data Entry = Entry
    { entryId :: !Int
    -- ^ grows with each declaration: the order they are replayed in, since
    -- the last one to describe a node wins
    , entryLive :: !Bool
    -- ^ 'False': retiring
    , entryByHand :: !Bool
    -- ^ somebody asked for it other than through a followed document
    , entryLabels :: !(Set Text)
    -- ^ the followed labels whose documents asked for it
    , entrySource :: !Source
    , entryWords :: ![Text]
    , entryDirective :: !Value
    }
    deriving (Show, Eq)

data State = State
    { stateNext :: !Int
    -- ^ larger than any id used
    , stateEntries :: !(Map Int Entry)
    , stateLabels :: !(Set Text)
    -- ^ the labels a document of which was declared whole: for these the
    -- journal, and not @--follow-cache@, says what they last declared
    }
    deriving (Show, Eq)

emptyState :: State
emptyState = State 1 Map.empty Set.empty

instance ToJSON Source where
    toJSON s = case s of
        SourceStdin -> object ["kind" .= ("stdin" :: Text)]
        SourceNamed t -> object ["kind" .= ("named" :: Text), "name" .= t]
        SourceFile p -> object ["kind" .= ("file" :: Text), "path" .= p]
        SourceDocument reg lbl doc dg -> object ["kind" .= ("document" :: Text), "registry" .= reg, "label" .= lbl, "id" .= doc, "sha256" .= dg]

instance FromJSON Source where
    parseJSON = withObject "origin" $ \o -> do
        k <- o .: "kind"
        case k :: Text of
            "stdin" -> pure SourceStdin
            "named" -> SourceNamed <$> o .: "name"
            "file" -> SourceFile <$> o .: "path"
            "document" -> SourceDocument <$> o .: "registry" <*> o .: "label" <*> o .: "id" <*> o .: "sha256"
            _ -> fail "unknown origin"

instance ToJSON Entry where
    toJSON e =
        object
            [ "id" .= e.entryId
            , "live" .= e.entryLive
            , "by_hand" .= e.entryByHand
            , "labels" .= e.entryLabels
            , "origin" .= e.entrySource
            , "words" .= e.entryWords
            , "directive" .= e.entryDirective
            ]

instance FromJSON Entry where
    parseJSON = withObject "declaration" $ \o ->
        Entry
            <$> o .: "id"
            <*> o .: "live"
            <*> o .: "by_hand"
            <*> o .: "labels"
            <*> o .: "origin"
            <*> o .: "words"
            <*> o .: "directive"

-------------------------------------------------------------------------------
-- by key

{- | The declarations as the loop has them, found by the ledger's key (the
encoded directive). The key is not in the file: another version of the binary
may encode the same directive differently.
-}
data Book = Book
    { bookState :: !State
    , bookKeys :: !(Map LByteString.ByteString Int)
    , bookUnfit :: !(Set Int)
    -- ^ entries whose directive does not read back as itself: they cannot be
    -- recorded ('recordable')
    }
    deriving (Show, Eq)

{- | The book of a state read from a file, given what each entry's key is for
this binary. Two entries that have become the same one are one: live if
either is, wanted by all who wanted either.
-}
bookOf :: State -> [(Entry, LByteString.ByteString)] -> Book
bookOf st = List.foldl' add (Book st Map.empty Set.empty) . List.sortOn ((.entryId) . fst)
  where
    add b (e, key) = case (`Map.lookup` b.bookState.stateEntries) =<< Map.lookup key b.bookKeys of
        Just old
            | old.entryLive && not e.entryLive -> dropEntry e.entryId b
            | old.entryLive -> insertEntry key (claimsOf old e) (dropEntry old.entryId b)
            | otherwise -> insertEntry key e (dropEntry old.entryId b)
        Nothing -> insertEntry key e b

claimsOf :: Entry -> Entry -> Entry
claimsOf old e = e{entryByHand = old.entryByHand || e.entryByHand, entryLabels = Set.union old.entryLabels e.entryLabels}

dropEntry :: Int -> Book -> Book
dropEntry i b = b{bookState = b.bookState{stateEntries = Map.delete i b.bookState.stateEntries}, bookUnfit = Set.delete i b.bookUnfit}

insertEntry :: LByteString.ByteString -> Entry -> Book -> Book
insertEntry key e b =
    b
        { bookState = b.bookState{stateEntries = Map.insert e.entryId e b.bookState.stateEntries, stateNext = max (e.entryId + 1) b.bookState.stateNext}
        , bookKeys = Map.insert key e.entryId b.bookKeys
        }

-- | One declaration, as the loop makes it.
data Declared = Declared
    { declaredKey :: !LByteString.ByteString
    , declaredUp :: !Bool
    -- ^ 'False' for a @down@
    , declaredFits :: !Bool
    -- ^ whether its directive reads back as itself
    , declaredSource :: !Source
    , declaredWords :: ![Text]
    , declaredDirective :: !Value
    }

{- | Take a declaration in. Declared up again, it moves to the end, since it
is now the last to have described its nodes; one that is at the end already,
and asked for by the same, is left as it is, so that repeating a declaration
writes nothing. A @down@ of something never declared is an entry too: its
nodes are to be taken down, and that may be cut short like any other.
What becomes of the others (an @only@) is 'alignTo''s.
-}
declareIn :: Declared -> Book -> Book
declareIn d b
    | not d.declaredUp = maybe (add False) (const b) known
    | Just old <- known
    , old.entryLive
    , old.entryId == b.bookState.stateNext - 1
    , claimsOf old mine == mine{entryByHand = old.entryByHand, entryLabels = old.entryLabels} =
        b
    | otherwise = add True
  where
    known = (`Map.lookup` b.bookState.stateEntries) =<< Map.lookup d.declaredKey b.bookKeys
    mine =
        Entry
            { entryId = b.bookState.stateNext
            , entryLive = d.declaredUp
            , entryByHand = isNothing lbl
            , entryLabels = maybe Set.empty Set.singleton lbl
            , entrySource = d.declaredSource
            , entryWords = d.declaredWords
            , entryDirective = d.declaredDirective
            }
    lbl = case d.declaredSource of
        SourceDocument _ l _ _ -> Just l
        _ -> Nothing
    add live =
        let e = case known of
                Just old | live, old.entryLive -> claimsOf old mine
                _ -> mine
            b' = insertEntry d.declaredKey e (maybe id (dropEntry . (.entryId)) known b)
         in if d.declaredFits then b' else b'{bookUnfit = Set.insert e.entryId b'.bookUnfit}

{- | Make every entry what the ledger says of its key: live, retiring, or
gone ('Nothing').
-}
alignTo :: (LByteString.ByteString -> Maybe Bool) -> Book -> Book
alignTo standing b = List.foldl' one b (Map.toList b.bookKeys)
  where
    one acc (key, i) = case standing key of
        Nothing -> (dropEntry i acc){bookKeys = Map.delete key acc.bookKeys}
        Just live -> acc{bookState = acc.bookState{stateEntries = Map.adjust (\e -> if e.entryLive == live then e else e{entryLive = live}) i acc.bookState.stateEntries}}

-- | A document of this label was declared whole.
noteLabel :: Text -> Book -> Book
noteLabel lbl b = b{bookState = b.bookState{stateLabels = Set.insert lbl b.bookState.stateLabels}}

{- | What is left of a label's older documents once a new one was declared
whole: given the keys it did declare, the live entries the label still claims
beside them lose that claim. Those nobody else wants (no other label, nobody
by hand) are returned, to be retired.
-}
reconcile :: Text -> Set LByteString.ByteString -> Book -> (Book, [LByteString.ByteString])
reconcile lbl declared b = List.foldl' one (b, []) (Map.toList b.bookKeys)
  where
    one (acc, retired) (key, i) = case Map.lookup i acc.bookState.stateEntries of
        Just e
            | e.entryLive
            , Set.member lbl e.entryLabels
            , Set.notMember key declared ->
                let others = Set.delete lbl e.entryLabels
                 in if Set.null others && not e.entryByHand
                        then (acc, key : retired)
                        else (acc{bookState = acc.bookState{stateEntries = Map.insert i e{entryLabels = others} acc.bookState.stateEntries}}, retired)
        _ -> (acc, retired)

-- | What of a book goes in the file.
recordable :: Book -> State
recordable b = b.bookState{stateEntries = Map.withoutKeys b.bookState.stateEntries b.bookUnfit}

-------------------------------------------------------------------------------
-- the format

-- | One line: what a change makes of the state before it.
data Record = Record
    { recordSet :: ![Entry]
    -- ^ new, or in place of the one with the same id
    , recordRetired :: ![Int]
    , recordGone :: ![Int]
    , recordLabels :: ![Text]
    }
    deriving (Show, Eq)

instance ToJSON Record where
    toJSON r =
        object $
            ["set" .= r.recordSet | not (null r.recordSet)]
                <> ["retired" .= r.recordRetired | not (null r.recordRetired)]
                <> ["gone" .= r.recordGone | not (null r.recordGone)]
                <> ["labels" .= r.recordLabels | not (null r.recordLabels)]

instance FromJSON Record where
    parseJSON = withObject "record" $ \o ->
        Record <$> o .:? "set" .!= [] <*> o .:? "retired" .!= [] <*> o .:? "gone" .!= [] <*> o .:? "labels" .!= []

-- | From the first state to the second; 'Nothing' when they say the same.
delta :: State -> State -> Maybe Record
delta old new
    | null r.recordSet && null r.recordRetired && null r.recordGone && null r.recordLabels = Nothing
    | otherwise = Just r
  where
    r = Record (concatMap fst changes) (concatMap snd changes) (Map.keys (Map.difference old.stateEntries new.stateEntries)) (Set.toList (Set.difference new.stateLabels old.stateLabels))
    changes = [change e (Map.lookup i old.stateEntries) | (i, e) <- Map.toList new.stateEntries]
    change e was = case was of
        Just o
            | o == e -> ([], [])
            | o{entryLive = False} == e -> ([], [e.entryId])
        _ -> ([e], [])

applyRecord :: Record -> State -> Either Text State
applyRecord r st = do
    forM_ (r.recordRetired <> r.recordGone) $ \i ->
        unless (Map.member i st.stateEntries) (Left "it is about a declaration that no line before it made")
    let without = foldr Map.delete st.stateEntries r.recordGone
        retired = foldr (Map.adjust (\e -> e{entryLive = False})) without r.recordRetired
        entries = foldr (\e -> Map.insert e.entryId e) retired r.recordSet
    pure
        State
            { stateNext = maximum (st.stateNext : [e.entryId + 1 | e <- r.recordSet])
            , stateEntries = entries
            , stateLabels = Set.union st.stateLabels (Set.fromList r.recordLabels)
            }

checksumOf :: ByteString -> ByteString
checksumOf = Text.encodeUtf8 . Text.take 16 . Query.digestBytes . LByteString.fromStrict

renderRecord :: Record -> ByteString
renderRecord r = checksumOf body <> " " <> body <> "\n"
  where
    body = LByteString.toStrict (encode r)

data Header = Header !Int !Text

instance ToJSON Header where
    toJSON (Header v p) = object ["salmon-journal" .= v, "program" .= p]

instance FromJSON Header where
    parseJSON = withObject "journal header" $ \o -> Header <$> o .: "salmon-journal" <*> o .: "program"

formatVersion :: Int
formatVersion = 1

-- | The header and the fewest lines that say this state, one per entry.
renderSnapshot :: Text -> State -> ByteString
renderSnapshot program st =
    LByteString.toStrict (encode (Header formatVersion program))
        <> "\n"
        <> ByteString.concat
            ( [renderRecord (Record [e] [] [] []) | e <- Map.elems st.stateEntries]
                <> [renderRecord (Record [] [] [] (Set.toList st.stateLabels)) | not (Set.null st.stateLabels)]
            )

{- | The state a file's bytes say, for this program; and whether its last line
was cut short, and dropped. A reason names a line and never quotes it.
-}
readState :: Text -> ByteString -> Either Text (State, Bool)
readState program bytes = do
    when (ByteString.null bytes) (Left "it is empty, which a journal never is")
    let (whole, cut) = Char8.breakEnd (== '\n') bytes
    (header, rest) <- maybe (Left notOne) Right (List.uncons (Char8.lines whole))
    Header v writer <- either (const (Left notOne)) Right (eitherDecodeStrict header)
    unless (v == formatVersion) $
        Left ("it is of format " <> Text.pack (show v) <> ", and this program reads " <> Text.pack (show formatVersion))
    unless (writer == program) $
        Left ("it is the journal of " <> writer <> ", and this is " <> program <> " (if that is the same program under another name, change the name in the first line)")
    st <- foldM line emptyState (zip [2 :: Int ..] rest)
    pure (st, not (ByteString.null cut))
  where
    notOne = "it does not start as a journal does"
    line st (n, l) = either (Left . (("line " <> Text.pack (show n) <> ": ") <>)) Right $ do
        let (sumOf, spaced) = Char8.break (== ' ') l
            body = ByteString.drop 1 spaced
        unless (sumOf == checksumOf body) (Left "it is damaged (its checksum does not match)")
        r <- either (const (Left "it cannot be read")) Right (eitherDecodeStrict body)
        applyRecord r st

-- | How much may be appended to a small journal before it is rewritten.
slackBytes :: Int
slackBytes = 64 * 1024

-------------------------------------------------------------------------------
-- the file

data Journal = Journal
    { journalPath :: FilePath
    , journalProgram :: Text
    , journalLock :: Handle
    , journalFd :: IORef (Maybe Fd)
    -- ^ open for appending; 'Nothing' when the next change has to rewrite
    , journalRecorded :: IORef State
    -- ^ what the file says
    , journalBook :: IORef Book
    -- ^ what the loop has: the same, unless a write failed
    , journalSize :: IORef Int
    , journalBase :: IORef Int
    -- ^ the size of the last snapshot
    , journalTrouble :: IORef (Maybe Text)
    -- ^ why the last write failed
    , journalHold :: IORef Bool
    -- ^ the loop's: nothing converges by itself yet
    }

data Opened = Opened
    { openedState :: !State
    , openedNew :: !Bool
    -- ^ there was no file
    , openedCut :: !Bool
    -- ^ the last line was cut short, and dropped
    }

{- | Lock and read the journal, or say why not; nothing in it has been changed
then. A file that is not there is made, its directory is not: one that is
missing is more likely a file system that is not mounted, and starting with
nothing declared would look like everything being fine.
-}
openJournal :: FilePath -> Text -> IO (Either Text (Journal, Opened))
openJournal given program = do
    path <- canonicalizePath given
    there <- doesDirectoryExist (takeDirectory path)
    if not there
        then pure (Left ("the directory " <> Text.pack (takeDirectory path) <> " does not exist"))
        else contained $ bracketOnError (lockOn (path <.> "lock")) (traverse hClose) $ \locked -> case locked of
            Nothing -> pure (Left "another process has it open")
            Just lock -> do
                found <- lookAt path
                case found of
                    Left why -> hClose lock >> pure (Left why)
                    Right st -> do
                        -- a cut line is still in the file: rewrite, never append after it
                        fd <- if st.openedNew || st.openedCut then pure Nothing else Just <$> openAppend path
                        size <- if st.openedNew then pure 0 else sizeOf path
                        j <-
                            Journal path program lock
                                <$> newIORef fd
                                <*> newIORef st.openedState
                                <*> newIORef (Book st.openedState Map.empty Set.empty)
                                <*> newIORef size
                                <*> newIORef (ByteString.length (renderSnapshot program st.openedState))
                                <*> newIORef Nothing
                                <*> newIORef True
                        when st.openedNew (snapshot j st.openedState)
                        pure (Right (j, st))
  where
    contained act = either (\e -> Left (Text.pack (show (e :: IOException)))) id <$> try act
    lookAt path = do
        status <- try (Posix.getSymbolicLinkStatus path)
        me <- getEffectiveUserID
        case status of
            Left e
                | isDoesNotExistError e -> pure (Right (Opened emptyState True False))
                | otherwise -> pure (Left (Text.pack (show e)))
            Right s
                | not (Posix.isRegularFile s) -> pure (Left "it is not a regular file")
                | Posix.fileOwner s /= me -> pure (Left "it belongs to another user")
                | Posix.fileMode s .&. 0o077 /= 0 -> pure (Left "others can read or write it, and it may hold private values (chmod 600 it, if nobody else has changed it)")
                | otherwise -> do
                    bytes <- ByteString.readFile path
                    pure $ (\(st, cut) -> Opened st False cut) <$> readState program bytes
    sizeOf path = fromIntegral . Posix.fileSize <$> Posix.getFileStatus path

{- | The lock, or 'Nothing' when somebody has it. Close-on-exec from the
start: a daemon that outlives this process must not keep its journal locked.
-}
lockOn :: FilePath -> IO (Maybe Handle)
lockOn path = do
    fd <- Posix.openFd path Posix.ReadWrite Posix.defaultFileFlags{Posix.creat = Just 0o600, Posix.cloexec = True, Posix.nofollow = True}
    opened <- try (Posix.fdToHandle fd)
    case opened of
        -- the runtime's own lock: this very process has it open
        Left e
            | isAlreadyInUseError e -> Posix.closeFd fd >> pure Nothing
            | otherwise -> Posix.closeFd fd >> ioError e
        Right h -> do
            got <- hTryLock h ExclusiveLock
            if got then pure (Just h) else hClose h >> pure Nothing

openAppend :: FilePath -> IO Fd
openAppend path = Posix.openFd path Posix.WriteOnly Posix.defaultFileFlags{Posix.append = True, Posix.cloexec = True, Posix.nofollow = True}

-- | Give up the lock and the file; what was recorded stays.
closeJournal :: Journal -> IO ()
closeJournal j = do
    readIORef j.journalFd >>= mapM_ Posix.closeFd
    writeIORef j.journalFd Nothing
    hClose j.journalLock

{- | Bring the file up to the book. Nothing is written when it says that
already. A reason when it could not be: the file still says what it said (or
has a line cut short after it), and the next call tries again, with all that
is missing, by rewriting it.
-}
recordBook :: Journal -> IO (Either Text ())
recordBook j = do
    new <- recordable <$> readIORef j.journalBook
    old <- readIORef j.journalRecorded
    case delta old new of
        Nothing -> pure (Right ())
        Just r -> do
            outcome <- try (write (renderRecord r) new)
            case outcome of
                Right () -> do
                    writeIORef j.journalRecorded new
                    writeIORef j.journalTrouble Nothing
                    pure (Right ())
                Left e -> do
                    let why = Text.pack (show (e :: IOException))
                    readIORef j.journalFd >>= mapM_ (\fd -> void (try @IOException (Posix.closeFd fd)))
                    writeIORef j.journalFd Nothing
                    writeIORef j.journalTrouble (Just why)
                    pure (Left why)
  where
    write bytes new = do
        opened <- readIORef j.journalFd
        size <- readIORef j.journalSize
        base <- readIORef j.journalBase
        let after = size + ByteString.length bytes
        case opened of
            Just fd | after - base <= max slackBytes base -> do
                putAll fd bytes
                fileSynchroniseDataOnly fd
                writeIORef j.journalSize after
            _ -> snapshot j new

-- | Replace the file by one that says this state and nothing else.
snapshot :: Journal -> State -> IO ()
snapshot j st = do
    let tmp = j.journalPath <.> "tmp"
        bytes = renderSnapshot j.journalProgram st
    void (try @IOException (removeFile tmp))
    bracket (Posix.openFd tmp Posix.WriteOnly Posix.defaultFileFlags{Posix.creat = Just 0o600, Posix.exclusive = True, Posix.nofollow = True, Posix.cloexec = True}) Posix.closeFd $ \fd -> do
        putAll fd bytes
        fileSynchronise fd
    renameFile tmp j.journalPath
    -- from here on the old descriptor is a file nobody will read again
    stale <- readIORef j.journalFd
    writeIORef j.journalFd Nothing
    mapM_ Posix.closeFd stale
    bracket (Posix.openFd (takeDirectory j.journalPath) Posix.ReadOnly Posix.defaultFileFlags{Posix.cloexec = True}) Posix.closeFd fileSynchronise
    fd <- openAppend j.journalPath
    writeIORef j.journalFd (Just fd)
    writeIORef j.journalSize (ByteString.length bytes)
    writeIORef j.journalBase (ByteString.length bytes)

putAll :: Fd -> ByteString -> IO ()
putAll fd bytes = unless (ByteString.null bytes) $ do
    n <- PosixBytes.fdWrite fd bytes
    putAll fd (ByteString.drop (fromIntegral n) bytes)

-------------------------------------------------------------------------------

-- | What @status@ says of the journal.
data JournalStatus = JournalStatus
    { statusPath :: !FilePath
    , statusLive :: !Int
    , statusRetiring :: !Int
    , statusUnrecorded :: !Int
    -- ^ changes the file does not have: a restart now would not know them
    , statusWhy :: !(Maybe Text)
    -- ^ why it does not
    , statusBytes :: !Int
    , statusWaiting :: !Bool
    -- ^ nothing converges by itself yet: the first round of @--follow@ is
    -- not over
    }
    deriving (Show, Eq)

journalStatus :: Journal -> IO JournalStatus
journalStatus j = do
    book <- readIORef j.journalBook
    recorded <- readIORef j.journalRecorded
    trouble <- readIORef j.journalTrouble
    size <- readIORef j.journalSize
    waiting <- readIORef j.journalHold
    let (live, retiring) = List.partition (.entryLive) (Map.elems book.bookState.stateEntries)
        missing = case delta recorded book.bookState of
            Nothing -> 0
            Just r -> length r.recordSet + length r.recordRetired + length r.recordGone + length r.recordLabels
        why
            | missing == 0 = Nothing
            | isJust trouble = trouble
            | otherwise = Just "a directive that does not read back as itself cannot be recorded"
    pure (JournalStatus j.journalPath (length live) (length retiring) missing why size waiting)

renderJournal :: JournalStatus -> [Text]
renderJournal s =
    [ "journal: "
        <> Text.pack s.statusPath
        <> ": "
        <> tshow s.statusLive
        <> " declaration(s)"
        <> (if s.statusRetiring > 0 then ", " <> tshow s.statusRetiring <> " being taken down" else "")
        <> (if s.statusUnrecorded > 0 then ", " <> tshow s.statusUnrecorded <> " change(s) NOT RECORDED:" else "")
    ]
        <> maybe [] Text.lines s.statusWhy
        <> ["waiting for the first round of --follow before anything converges" | s.statusWaiting]
  where
    tshow :: Int -> Text
    tshow = Text.pack . show
