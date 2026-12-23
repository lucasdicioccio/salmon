{-# LANGUAGE FlexibleContexts #-}

{- | Asking a person for what no program can do: click through a console, choose
a region, paste a client id and its secret. The design is
@specs\/prompting-a-person.md@; this is its first slice.

A node never prompts. 'questionOp' declares a 'Question' and its @check@ and
@up@ only read files; whatever runs the graph does the asking
("Salmon.Actions.Ask", @run up --ask@, @run answer@) and stores the answer with
'storeAnswer'. Until then @up@ throws 'AwaitingAnswer', which the drivers report
as 'Salmon.Actions.UpDown.Waiting': dependants are blocked, nothing failed.

= What is public and what is not

Everything in a 'Question', and every value of a field that is not a
'SecretField', is public: it is in @help@, @notes@, the answer file, its log
and the wire. A secret's bytes go from whoever asked to
'SecretDelivery.installSecretBytes' and nowhere else: not to a report, an argv,
the answer file, the log or an error, and neither does their length or a
digest. The 'Secret' that holds them on the way has a 'Show' that hides them
and no @ToJSON@. A refusal names the field and what its author said it looks
like, never what was typed.
-}
module Salmon.Builtin.Question (
    -- * Declaring
    Question (..),
    Step (..),
    step,
    Field (..),
    FieldKind (..),
    Shape (..),
    anyLine,
    token,
    SecretPlace (..),
    secretAt,
    questionOp,
    questionProblems,
    questionOf,
    InvalidQuestion (..),

    -- * Where a question stands
    Evidence (..),
    AnswerRead (..),
    State (..),
    Basis (..),
    decide,
    stateReason,
    questionState,
    QuestionView (..),
    questionView,
    uncheckedView,

    -- * Answering
    Secret,
    mkSecret,
    SecretGiven (..),
    Given (..),
    noneGiven,
    Asker (..),
    checkValue,
    checkSecret,
    checkGiven,
    keepableSecret,
    storeAnswer,
    withdrawAnswer,

    -- * The answer file
    Answer (..),
    StoredSecret (..),
    answerPath,
    answerLogPath,
    aboutDigest,
    readAnswer,
    previousValues,
    answeredValue,
    answerEnvFile,

    -- * Re-exported from "Salmon.Op.Question"
    AwaitingAnswer (..),
) where

import Control.Concurrent.MVar (MVar, newMVar, withMVar)
import Control.Exception (Exception, SomeException, bracket, bracket_, throwIO)
import Control.Monad (forM, forM_, unless, when)
import Data.Aeson (FromJSON (..), ToJSON (..), Value, object, withObject, (.:), (.:?), (.=))
import qualified Data.Aeson as Aeson
import Data.Bits ((.&.))
import Data.ByteString (ByteString)
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Lazy as LByteString
import Data.Char (isAlphaNum, isAscii, isControl, isSpace)
import Data.Dynamic (fromDynamic, toDyn)
import Data.Either (lefts)
import Data.List (nub)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, isJust, listToMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Data.Time (UTCTime, getCurrentTime)
import System.Directory (doesDirectoryExist, doesFileExist, removeFile, renameFile)
import System.FilePath (isAbsolute, takeDirectory, (</>))
import System.IO (SeekMode (AbsoluteSeek), hClose)
import System.IO.Unsafe (unsafePerformIO)
import qualified System.Posix.Files as Posix
import System.Posix.IO (LockRequest (WriteLock), OpenFileFlags (..), OpenMode (..), closeFd, defaultFileFlags, fdToHandle, openFd, waitToSetLock)
import System.Posix.Types (FileMode)
import System.Posix.User (getEffectiveGroupID, getEffectiveUserID, getGroupEntryForID, getGroupEntryForName, getUserEntryForID, getUserEntryForName, groupID, groupName, userID, userName)

import Salmon.Actions.Query (digestBytes)
import Salmon.Actions.UpDown (CheckResult (..), Requirement (..), requirement, trySync)
import Salmon.Builtin.Extension
import qualified Salmon.Builtin.NodeLog as NodeLog
import qualified Salmon.Builtin.Nodes.Filesystem as FS
import Salmon.Builtin.Nodes.SecretDelivery (Placement (..))
import qualified Salmon.Builtin.Nodes.SecretDelivery as SecretDelivery
import Salmon.Op.OpGraph (inject)
import Salmon.Op.Question (AwaitingAnswer (..))
import Salmon.Op.Ref (Ref, mkRef)

-------------------------------------------------------------------------------

-- | One question: steps to carry out, and zero or more fields to fill.
data Question = Question
    { questionName :: Text
    -- ^ the answer file's name, and what @run answer@ calls it: letters,
    -- digits, @-@, @_@ and @.@
    , questionTitle :: Text
    , questionSteps :: [Step]
    , questionAbout :: [(Text, Text)]
    -- ^ what the answer is valid for (a project, a redirect URI). When it
    -- changes the answer is stale and the question is asked again; a change
    -- to the title or the steps asks nothing.
    , questionFields :: [Field]
    , questionProbe :: Maybe (IO CheckResult)
    -- ^ looks for the effect itself. An answer never outranks it. A question
    -- with no fields needs one, or nothing could ever tell it was done.
    , questionUndo :: [Step]
    -- ^ what a person may want to undo, printed by @down@
    , questionDir :: FilePath
    -- ^ where the answer file goes; created, and never removed
    }

-- | One thing to do, with a link and the values to copy there.
data Step = Step
    { stepText :: Text
    , stepLink :: Maybe Text
    , stepCopy :: [(Text, Text)]
    }
    deriving (Show, Eq)

step :: Text -> Step
step t = Step t Nothing []

data Field = Field
    { fieldName :: Text
    -- ^ letters, digits and @_@
    , fieldLabel :: Text
    , fieldHint :: Text
    , fieldKind :: FieldKind
    }
    deriving (Show, Eq)

data FieldKind
    = -- | a box to tick: the person says it is done, and nothing checks
      Confirm
    | -- | a line of public text
      TextField Shape
    | Choice [Text]
    | -- | a line typed masked and stored in its own file
      SecretField SecretPlace Shape
    deriving (Show, Eq)

{- | What a value looks like. Data and not a function, so that an author cannot
quote the value in the refusal.
-}
data Shape = Shape
    { shapeSuffix :: Text
    -- ^ what it ends with, empty for anything
    , shapeNotSuffix :: [Text]
    -- ^ endings of something else that is easily pasted here by mistake
    , shapeSpaces :: Bool
    -- ^ whether it may hold a space
    , shapeMin :: Int
    , shapeMax :: Int
    }
    deriving (Show, Eq)

-- | Any one line.
anyLine :: Shape
anyLine = Shape "" [] True 1 maxSecret

-- | One word: an id, a key, a password without spaces.
token :: Shape
token = anyLine{shapeSpaces = False}

-- | The longest value taken, in bytes.
maxSecret :: Int
maxSecret = 4096

-- | Where a secret goes, on the machine that evaluates the graph.
data SecretPlace = SecretPlace
    { secretPath :: FilePath
    , secretOwner :: Maybe (Text, Text)
    -- ^ user and group; 'Nothing' for whoever runs the graph
    , secretMode :: Text
    }
    deriving (Show, Eq)

-- | @0600@, owned by whoever runs the graph.
secretAt :: FilePath -> SecretPlace
secretAt path = SecretPlace path Nothing "0600"

{- | The marker a question node carries on @dynamics@, for the drivers to ask it
and @serve@ to show it. Rendered by type name in "Salmon.Op.Dag"; what matters
of the question to a changed representative is in its @notes@.
-}
newtype Asks = Asks Question

questionOf :: Extension -> Maybe Question
questionOf ext = listToMaybe [q | Just (Asks q) <- map fromDynamic (dynamics ext)]

data InvalidQuestion = InvalidQuestion !Text ![Text]

instance Show InvalidQuestion where
    show (InvalidQuestion name why) = "question " <> Text.unpack name <> ": " <> Text.unpack (Text.intercalate "; " why)

instance Exception InvalidQuestion

-- | Why this question cannot be asked, if it cannot. Its @up@ then fails.
questionProblems :: Question -> [Text]
questionProblems q =
    concat
        [ ["the name is not made of letters, digits, '-', '_' and '.'" | not (nameOk "-_." q.questionName) || Text.isPrefixOf "." q.questionName]
        , ["the answer directory is not an absolute path" | not (isAbsolute q.questionDir)]
        , ["it has no field and no probe, so nothing could tell it is done" | null q.questionFields, not (isJust q.questionProbe)]
        , ["a field's name is not made of letters, digits and '_': " <> f.fieldName | f <- q.questionFields, not (nameOk "_" f.fieldName)]
        , ["two fields share a name" | twice (map fieldName q.questionFields)]
        , ["two secrets share a file" | twice (map secretPath places)]
        , ["a choice has no option" | Choice [] <- kinds]
        , lefts [SecretDelivery.validatePlacement (placementFor ("nobody", "nogroup") p) | p <- places]
        , ["a link is not https: " <> l | s <- q.questionSteps <> q.questionUndo, Just l <- [s.stepLink], not ("https://" `Text.isPrefixOf` l)]
        ]
  where
    kinds = map fieldKind q.questionFields
    places = [p | SecretField p _ <- kinds]
    nameOk extra t = not (Text.null t) && Text.all (\c -> (isAscii c && isAlphaNum c) || c `elem` (extra :: String)) t
    twice xs = length (nub xs) /= length xs

{- | The node. Its answer directory and its secrets' directories are its
dependencies, created and never removed.

* @check@ is 'questionState': in place iff there is a current answer, its
  secret files are there with their owner and mode, and the probe (if any)
  agrees.
* @up@ throws 'AwaitingAnswer' unless @check@ would be satisfied.
* @down@ removes the answer, and a secret's file if it is still the one that
  was installed ('withdrawAnswer'), and says what a person may want to undo.
-}
questionOp :: Question -> Op
questionOp q =
    op "question" (deps [FS.sharedDir (FS.Directory d) | d <- dirs, isAbsolute d]) $ \actions ->
        actions
            { help = "asks a person: " <> q.questionTitle
            , notes = questionNotes q
            , ref = questionRef q
            , check = toCheck q <$> questionState q
            , up = do
                valid
                state <- questionState q
                case state of
                    Settled _ -> pure ()
                    CouldNotTell -> throwIO (InvalidQuestion q.questionName ["answered, but its probe could not tell"])
                    _ -> throwIO (AwaitingAnswer q.questionName (stateReason q state))
            , down = when (null (questionProblems q)) (withdrawAnswer q)
            , dynamics = [toDyn (Asks q)]
            }
  where
    dirs = nub (q.questionDir : [takeDirectory p.secretPath | SecretField p _ <- map fieldKind q.questionFields])
    valid = case questionProblems q of
        [] -> pure ()
        why -> throwIO (InvalidQuestion q.questionName why)

-- | Location-addressed by the answer file.
questionRef :: Question -> Ref
questionRef q = mkRef "question" (answerPath q)

questionNotes :: Question -> [Text]
questionNotes q =
    concat
        [ ["about " <> k <> ": " <> v | (k, v) <- q.questionAbout]
        , concat (zipWith numbered [1 :: Int ..] q.questionSteps)
        , map fieldNote q.questionFields
        , ["the answer is kept in " <> Text.pack (answerPath q)]
        ]
  where
    numbered n s =
        (tshow n <> ". " <> s.stepText <> maybe "" (" " <>) s.stepLink)
            : ["   " <> k <> ": " <> v | (k, v) <- s.stepCopy]
    fieldNote f = case f.fieldKind of
        Confirm -> "asks to confirm: " <> f.fieldLabel
        TextField _ -> "asks for " <> f.fieldLabel <> " (public)"
        Choice os -> "asks for " <> f.fieldLabel <> ": " <> Text.intercalate ", " os
        SecretField p _ -> "asks for " <> f.fieldLabel <> ", a secret, stored in " <> Text.pack p.secretPath <> " (mode " <> p.secretMode <> ") and shown nowhere"

-------------------------------------------------------------------------------
-- Where a question stands

-- | What was found, before anything is concluded from it.
data Evidence = Evidence
    { evidenceHasFields :: !Bool
    , evidenceProbe :: !(Maybe CheckResult)
    , evidenceAnswer :: !AnswerRead
    , evidenceSecrets :: ![Text]
    -- ^ what is wrong with the secret files
    }
    deriving (Show, Eq)

data AnswerRead
    = NoAnswer
    | -- | about something else than the question is now
      StaleAnswer
    | CurrentAnswer
    deriving (Show, Eq)

data State
    = Unanswered
    | Stale
    | -- | answered, but this says otherwise
      Contradicted !Text
    | CouldNotTell
    | Settled !Basis
    deriving (Show, Eq)

{- | What a settled question rests on: something looked at the effect, or a
person said so.
-}
data Basis = ByProbe | ByAnswer
    deriving (Show, Eq)

decide :: Evidence -> State
decide e
    | not e.evidenceHasFields, Just True <- inPlace = Settled ByProbe
    | otherwise = case e.evidenceAnswer of
        NoAnswer -> Unanswered
        StaleAnswer -> Stale
        CurrentAnswer
            | why : _ <- e.evidenceSecrets -> Contradicted why
            | otherwise -> case e.evidenceProbe of
                Nothing -> Settled ByAnswer
                Just (Failure why) -> Contradicted why
                Just _
                    | inPlace == Just True -> Settled ByProbe
                    | otherwise -> CouldNotTell
  where
    inPlace = (== Skippable) . requirement <$> e.evidenceProbe

toCheck :: Question -> State -> CheckResult
toCheck q state = case state of
    Settled _ -> Success
    CouldNotTell -> Unknown
    _ -> Failure (stateReason q state)

stateReason :: Question -> State -> Text
stateReason q state = case state of
    Unanswered -> "waiting for an answer: " <> q.questionTitle
    Stale -> "waiting for a new answer, the last one was about something else: " <> q.questionTitle
    Contradicted why -> "answered, but: " <> why
    CouldNotTell -> "answered, but the probe could not tell"
    Settled ByProbe -> "in place"
    Settled ByAnswer -> "answered, not verified"

questionState :: Question -> IO State
questionState q = decide <$> gather q

gather :: Question -> IO Evidence
gather q = do
    probed <- forM q.questionProbe $ \probe ->
        either (Failure . ("the probe failed: " <>) . shown) id <$> trySync probe
    answer <- readAnswer q
    let current = maybe NoAnswer (\a -> if answerFits q a then CurrentAnswer else StaleAnswer) answer
    secrets <- catMaybes <$> forM (secretFields q) (\(_, place, _) -> secretProblem place)
    pure (Evidence (not (null q.questionFields)) probed current secrets)

secretFields :: Question -> [(Text, SecretPlace, Shape)]
secretFields q = [(f.fieldName, p, s) | f <- q.questionFields, SecretField p s <- [f.fieldKind]]

{- | What is wrong with a secret's file: absent, empty, not owned or moded as
declared. Its contents are not looked at, so a file edited by hand is not
noticed (saying so would take a digest).
-}
secretProblem :: SecretPlace -> IO (Maybe Text)
secretProblem place = do
    let path = Text.pack place.secretPath
    looked <- trySync $ do
        there <- doesFileExist place.secretPath
        if not there
            then pure (Just ("missing: " <> path))
            else do
                p <- resolvePlace place
                st <- Posix.getFileStatus place.secretPath
                user <- getUserEntryForName (Text.unpack p.placeOwner)
                grp <- getGroupEntryForName (Text.unpack p.placeGroup)
                pure $
                    if Posix.fileSize st == 0
                        then Just ("empty: " <> path)
                        else
                            if Posix.fileOwner st /= userID user || Posix.fileGroup st /= groupID grp || Posix.fileMode st .&. 0o7777 /= SecretDelivery.modeBits p
                                then Just (path <> " has the wrong owner or mode")
                                else Nothing
    pure (either (\e -> Just (path <> " could not be inspected: " <> shown e)) id looked)

placementFor :: (Text, Text) -> SecretPlace -> Placement
placementFor (user, grp) p = Placement p.secretPath user grp p.secretMode

resolvePlace :: SecretPlace -> IO Placement
resolvePlace p = do
    names <- case p.secretOwner of
        Just names -> pure names
        Nothing ->
            (\u g -> (Text.pack (userName u), Text.pack (groupName g)))
                <$> (getEffectiveUserID >>= getUserEntryForID)
                <*> (getEffectiveGroupID >>= getGroupEntryForID)
    either (throwIO . SecretDelivery.SecretDeliveryError) pure (SecretDelivery.validatePlacement (placementFor names p))

{- | A question and where it stands, as clients see it. Public: a secret field
says where its file is and whether it is usable, and nothing else about it.
-}
data QuestionView = QuestionView
    { viewName :: Text
    , viewTitle :: Text
    , viewSteps :: [Step]
    , viewFields :: [(Field, Maybe Bool)]
    -- ^ with whether a secret's file is in place
    , viewState :: Maybe State
    -- ^ 'Nothing' before anything looked
    , viewReason :: Maybe Text
    , viewBy :: Maybe Text
    , viewAt :: Maybe UTCTime
    }
    deriving (Show, Eq)

uncheckedView :: Question -> QuestionView
uncheckedView q = QuestionView q.questionName q.questionTitle q.questionSteps [(f, Nothing) | f <- q.questionFields] Nothing Nothing Nothing Nothing

questionView :: Question -> IO QuestionView
questionView q = do
    state <- questionState q
    answer <- readAnswer q
    fields <- forM q.questionFields $ \f -> case f.fieldKind of
        SecretField p _ -> (\why -> (f, Just (why == Nothing))) <$> secretProblem p
        _ -> pure (f, Nothing)
    let by = case state of
            Unanswered -> Nothing
            _ -> answer
    pure
        (uncheckedView q)
            { viewFields = fields
            , viewState = Just state
            , viewReason = case state of
                Settled _ -> Nothing
                _ -> Just (stateReason q state)
            , viewBy = answerBy <$> by
            , viewAt = answerAt <$> by
            }

instance ToJSON QuestionView where
    toJSON v =
        object
            [ "name" .= v.viewName
            , "title" .= v.viewTitle
            , "state" .= maybe "unchecked" stateWord v.viewState
            , "basis" .= (v.viewState >>= basisWord)
            , "reason" .= v.viewReason
            , "by" .= v.viewBy
            , "at" .= v.viewAt
            , "steps" .= map stepValue v.viewSteps
            , "fields" .= map fieldValue v.viewFields
            ]
      where
        stateWord :: State -> Text
        stateWord s = case s of
            Unanswered -> "unanswered"
            Stale -> "stale"
            Contradicted _ -> "contradicted"
            CouldNotTell -> "unknown"
            Settled _ -> "answered"
        basisWord :: State -> Maybe Text
        basisWord s = case s of
            Settled ByProbe -> Just "probe"
            Settled ByAnswer -> Just "answer"
            _ -> Nothing
        stepValue :: Step -> Value
        stepValue s =
            object
                [ "text" .= s.stepText
                , "link" .= s.stepLink
                , "copy" .= [object ["name" .= k, "value" .= c] | (k, c) <- s.stepCopy]
                ]
        fieldValue :: (Field, Maybe Bool) -> Value
        fieldValue (f, set) =
            object $
                ["name" .= f.fieldName, "label" .= f.fieldLabel, "hint" .= f.fieldHint] <> case f.fieldKind of
                    Confirm -> ["kind" .= ("confirm" :: Text)]
                    TextField _ -> ["kind" .= ("text" :: Text)]
                    Choice os -> ["kind" .= ("choice" :: Text), "options" .= os]
                    SecretField p _ -> ["kind" .= ("secret" :: Text), "path" .= p.secretPath, "set" .= set]

-------------------------------------------------------------------------------
-- The answer file

data Answer = Answer
    { answerQuestion :: Text
    , answerAbout :: Text
    -- ^ 'aboutDigest' of the question it answered
    , answerValues :: Map Text Text
    , answerSecrets :: Map Text StoredSecret
    , answerBy :: Text
    , answerVia :: Text
    , answerAt :: UTCTime
    }
    deriving (Show, Eq)

{- | Which file a secret went to, and what identifies that file, so that @down@
removes it only while it is the one salmon installed. 'Nothing' for a file
that was there before and only kept: it is not salmon's to remove.
-}
data StoredSecret = StoredSecret
    { storedPath :: FilePath
    , storedFile :: Maybe (Integer, Integer)
    -- ^ inode, modification time in nanoseconds
    }
    deriving (Show, Eq)

instance ToJSON StoredSecret where
    toJSON s = object ("path" .= s.storedPath : maybe ["kept" .= True] (\(i, m) -> ["inode" .= i, "mtime_ns" .= m]) s.storedFile)

instance FromJSON StoredSecret where
    parseJSON = withObject "stored secret" $ \o -> do
        inode <- o .:? "inode"
        mtime <- o .:? "mtime_ns"
        StoredSecret <$> o .: "path" <*> pure ((,) <$> inode <*> mtime)

instance ToJSON Answer where
    toJSON a =
        object
            [ "salmon-answer" .= (1 :: Int)
            , "question" .= a.answerQuestion
            , "about" .= a.answerAbout
            , "values" .= a.answerValues
            , "secrets" .= a.answerSecrets
            , "by" .= a.answerBy
            , "via" .= a.answerVia
            , "at" .= a.answerAt
            ]

instance FromJSON Answer where
    parseJSON = withObject "answer" $ \o -> do
        version <- o .: "salmon-answer"
        unless (version == (1 :: Int)) (fail "unknown version")
        Answer <$> o .: "question" <*> o .: "about" <*> o .: "values" <*> o .: "secrets" <*> o .: "by" <*> o .: "via" <*> o .: "at"

answerPath, answerLogPath, lockPath :: Question -> FilePath
answerPath q = q.questionDir </> Text.unpack q.questionName <> ".json"
answerLogPath q = q.questionDir </> "answers.log"
lockPath q = q.questionDir </> Text.unpack q.questionName <> ".lock"

{- | A digest of what an answer is valid for: 'questionAbout' and the fields'
names and shapes. Of the public question only, never of an answer.
-}
aboutDigest :: Question -> Text
aboutDigest q = digestBytes (Aeson.encode (q.questionAbout, map shapeOf q.questionFields))
  where
    shapeOf :: Field -> Value
    shapeOf f =
        toJSON $
            f.fieldName : case f.fieldKind of
                Confirm -> ["confirm"]
                TextField s -> "text" : ruleOf s
                Choice os -> "choice" : os
                SecretField _ s -> "secret" : ruleOf s
    ruleOf s = [s.shapeSuffix, tshow s.shapeNotSuffix, tshow s.shapeSpaces, tshow s.shapeMin, tshow s.shapeMax]

{- | The answer on disk, stale or not. A file that is not an answer reads as
none: the question is asked again.
-}
readAnswer :: Question -> IO (Maybe Answer)
readAnswer q = do
    bytes <- trySync (ByteString.readFile (answerPath q))
    pure (either (const Nothing) Aeson.decodeStrict' bytes)

-- | Current, and still holding a valid value for every field.
answerFits :: Question -> Answer -> Bool
answerFits q a =
    a.answerQuestion == q.questionName
        && a.answerAbout == aboutDigest q
        && all held q.questionFields
  where
    held f = case f.fieldKind of
        SecretField p _ -> (storedPath <$> Map.lookup f.fieldName a.answerSecrets) == Just p.secretPath
        _ -> maybe False (null . checkValue f) (Map.lookup f.fieldName a.answerValues)

-- | The last answer's public values, to offer again: only the still valid ones.
previousValues :: Question -> Maybe Answer -> Map Text Text
previousValues q answer =
    Map.fromList
        [ (f.fieldName, v)
        | Just a <- [answer]
        , f <- q.questionFields
        , f.fieldKind /= Confirm
        , Just v <- [Map.lookup f.fieldName a.answerValues]
        , null (checkValue f v)
        ]

{- | A public value of the current answer. For a consumer's @up@: read there and
never when the graph is built, since the answer may not exist yet.
-}
answeredValue :: Question -> Text -> IO (Either Text Text)
answeredValue q name = do
    answer <- readAnswer q
    pure $ case answer of
        Just a | answerFits q a, Just v <- Map.lookup name a.answerValues -> Right v
        _ -> Left ("no current answer to " <> q.questionName <> " gives " <> name)

{- | One public value of the answer as a @NAME=value@ environment file, for a
unit's or a container's @EnvironmentFile=@. Depends on the question.
-}
answerEnvFile :: Question -> Text -> Text -> FilePath -> Op
answerEnvFile q name var path =
    file `inject` questionOp q
  where
    line v = Text.encodeUtf8 (var <> "=" <> v <> "\n")
    file = op "question:env-file" (deps [FS.sharedDir (FS.Directory (takeDirectory path))]) $ \actions ->
        actions
            { help = "writes " <> Text.pack path <> " from an answer"
            , notes = [var <> " is " <> name <> " of the question " <> q.questionName]
            , ref = mkRef "question-env-file" path
            , check = do
                wanted <- answeredValue q name
                there <- trySync (ByteString.readFile path)
                pure $ case (wanted, there) of
                    (Left why, _) -> Failure why
                    (_, Left _) -> Failure ("missing: " <> Text.pack path)
                    (Right v, Right bytes)
                        | bytes == line v -> Success
                        | otherwise -> Failure (Text.pack path <> " holds something else")
            , up = answeredValue q name >>= either (ioError . userError . Text.unpack) (writeAtomically 0o644 path . line)
            , down = do
                there <- doesFileExist path
                when there (removeFile path)
            }

-------------------------------------------------------------------------------
-- Answering

-- | A secret on its way to its file.
newtype Secret = Secret ByteString

instance Show Secret where
    show _ = "<secret>"

mkSecret :: ByteString -> Secret
mkSecret = Secret

data SecretGiven
    = NewSecret !Secret
    | -- | the file already there is right
      KeepStored
    deriving (Show)

data Given = Given
    { givenValues :: Map Text Text
    , givenSecrets :: Map Text SecretGiven
    }
    deriving (Show)

noneGiven :: Given
noneGiven = Given Map.empty Map.empty

-- | Who answers, by what way, and whether over an answer that stands.
data Asker = Asker
    { askerBy :: Text
    , askerVia :: Text
    , askerReplace :: Bool
    }
    deriving (Show, Eq)

-- | What is wrong with a public value, without quoting it.
checkValue :: Field -> Text -> [Text]
checkValue f v = case f.fieldKind of
    Confirm -> [f.fieldLabel <> ": not confirmed" | v /= "yes"]
    Choice os -> [f.fieldLabel <> ": not one of " <> Text.intercalate ", " os | v `notElem` os]
    TextField s -> checkShape f s (Text.encodeUtf8 v) (Just v)
    SecretField _ _ -> [f.fieldLabel <> " is a secret: given as public text, it may have been seen or logged. Replace it at its source, then give the new one as a secret"]

-- | What is wrong with a secret, without quoting it or saying its length.
checkSecret :: Field -> Secret -> [Text]
checkSecret f (Secret bytes) = case f.fieldKind of
    SecretField _ s -> checkShape f s bytes (either (const Nothing) Just (Text.decodeUtf8' bytes))
    _ -> [f.fieldLabel <> " is not a secret"]

checkShape :: Field -> Shape -> ByteString -> Maybe Text -> [Text]
checkShape f s bytes decoded = case decoded of
    Nothing -> [f.fieldLabel <> ": not UTF-8 text"]
    Just t
        | Text.any isControl t -> [f.fieldLabel <> ": more than one line, or a control character in it"]
        | ByteString.length bytes > maxSecret -> [f.fieldLabel <> ": longer than " <> tshow maxSecret <> " bytes"]
        | fits t -> []
        | otherwise -> [f.fieldLabel <> " does not look right" <> (if Text.null f.fieldHint then "" else ": expected " <> f.fieldHint)]
  where
    fits t =
        and
            [ s.shapeSuffix `Text.isSuffixOf` t
            , not (any (`Text.isSuffixOf` t) s.shapeNotSuffix)
            , s.shapeSpaces || not (Text.any isSpace t)
            , not (Text.all isSpace t)
            , Text.length t >= s.shapeMin
            , Text.length t <= s.shapeMax
            ]

-- | Every field given, each as its kind, and nothing else.
checkGiven :: Question -> Given -> [Text]
checkGiven q g =
    concat
        [ ["no field named " <> safeName k | k <- nub (Map.keys g.givenValues <> Map.keys g.givenSecrets), k `notElem` map fieldName q.questionFields]
        , concatMap field q.questionFields
        ]
  where
    field f = case (Map.lookup f.fieldName g.givenValues, Map.lookup f.fieldName g.givenSecrets, f.fieldKind) of
        (Just v, _, _) -> checkValue f v
        (_, Just (NewSecret s), _) -> checkSecret f s
        (_, Just KeepStored, SecretField _ _) -> []
        (_, Just KeepStored, _) -> [f.fieldLabel <> " is not a secret: there is nothing to keep"]
        _ -> [f.fieldLabel <> ": missing"]
    -- a name nobody declared may be a value typed in the wrong place
    safeName k = if Text.length k <= 40 && Text.all (\c -> isAlphaNum c || c == '_') k then k else "(not a field name)"

{- | Whether the file already at a secret's place could be kept as the answer:
there, owned and moded as declared, and shaped like the field says.
-}
keepableSecret :: Field -> IO (Either Text ())
keepableSecret f = case f.fieldKind of
    SecretField place _ -> do
        problem <- secretProblem place
        case problem of
            Just why -> pure (Left why)
            Nothing -> do
                bytes <- trySync (ByteString.readFile place.secretPath)
                pure $ case bytes of
                    Left _ -> Left (Text.pack place.secretPath <> " could not be read")
                    Right b -> maybe (Right ()) (Left . ("the file kept: " <>)) (listToMaybe (checkSecret f (Secret b)))
    _ -> pure (Left (f.fieldLabel <> " is not a secret"))

{- | Validate an answer and store it, under the question's lock: the secrets
first, the answer file last, which is the commit. If anything is wrong nothing
is written; interrupted half-way, the question is still open. 'Left' says why,
in words that can be shown.
-}
storeAnswer :: Asker -> Question -> Given -> IO (Either [Text] Answer)
storeAnswer asker q given
    | why@(_ : _) <- questionProblems q <> checkGiven q given = pure (Left why)
    | otherwise = do
        unsafe <- catMaybes <$> mapM dirProblem (nub (q.questionDir : [takeDirectory p.secretPath | (_, p, _) <- secretFields q]))
        if null unsafe
            then either (\e -> Left ["not stored: " <> shown e]) id <$> trySync (locked q store)
            else pure (Left unsafe)
  where
    keeping = [f | f <- q.questionFields, Just KeepStored <- [Map.lookup f.fieldName given.givenSecrets]]
    store = do
        old <- readAnswer q
        state <- questionState q
        unkeepable <- lefts <$> mapM keepableSecret keeping
        if stands state && not asker.askerReplace
            then pure (Left [already old])
            else if not (null unkeepable)
                then pure (Left unkeepable)
                else Right <$> write old
    stands s = case s of
        Settled _ -> True
        CouldNotTell -> True
        _ -> False
    already old = case old of
        Just a -> "already answered by " <> a.answerBy <> " at " <> tshow a.answerAt <> " (`run answer --replace` replaces it)"
        Nothing -> "already done"
    write old = do
        -- resolved before anything changes, so that an unknown owner does
        -- not cost the answer that was there
        forM_ (secretFields q) $ \(_, place, _) -> resolvePlace place
        kept <- Map.fromList <$> forM keeping (\f -> (,) f.fieldName <$> keptAs old f)
        -- reopens the question: a new secret beside an old value must never
        -- read as answered
        removeIfThere (answerPath q)
        installed <-
            Map.fromList
                <$> sequence
                    [ do
                        p <- resolvePlace place
                        SecretDelivery.installSecretBytes p bytes
                        (,) name . StoredSecret place.secretPath . Just <$> identity place.secretPath
                    | (name, place, _) <- secretFields q
                    , Just (NewSecret (Secret bytes)) <- [Map.lookup name given.givenSecrets]
                    ]
        now <- getCurrentTime
        let answer =
                Answer
                    { answerQuestion = q.questionName
                    , answerAbout = aboutDigest q
                    , answerValues = given.givenValues
                    , answerSecrets = installed <> kept
                    , answerBy = asker.askerBy
                    , answerVia = asker.askerVia
                    , answerAt = now
                    }
        writeAtomically 0o600 (answerPath q) (LByteString.toStrict (Aeson.encode answer <> "\n"))
        appendLog q now "answered" $
            [ "by" .= asker.askerBy
            , "via" .= asker.askerVia
            , "values" .= given.givenValues
            , "secrets" .= (("stored" <$ installed) <> ("kept" <$ kept) :: Map Text Text)
            ]
        pure answer
    -- kept, and still the file salmon installed: still salmon's
    keptAs old f = do
        let path = case f.fieldKind of
                SecretField p _ -> p.secretPath
                _ -> ""
        now <- identity path
        let before = old >>= Map.lookup f.fieldName . answerSecrets
        pure $ case before of
            Just s | s.storedPath == path, s.storedFile == Just now -> s
            _ -> StoredSecret path Nothing

{- | What the question's @down@ does: remove each secret that is still the file
that was installed, then the answer, and say what a person may want to undo.
Asks nothing, and a question that was never answered has nothing to withdraw.
-}
withdrawAnswer :: Question -> IO ()
withdrawAnswer q = do
    there <- doesFileExist (answerPath q)
    when there $ locked q $ do
        answer <- readAnswer q
        forM_ (maybe [] (Map.toList . answerSecrets) answer) $ \(name, s) -> do
            present <- doesFileExist s.storedPath
            now <- if present then Just <$> identity s.storedPath else pure Nothing
            case (now, s.storedFile) of
                (Nothing, _) -> pure ()
                (Just found, Just installed) | found == installed -> removeFile s.storedPath
                _ -> say (name <> ": left in " <> Text.pack s.storedPath <> ", which is not the file salmon installed")
        removeIfThere (answerPath q)
        now <- getCurrentTime
        appendLog q now "withdrawn" []
    forM_ q.questionUndo $ \s -> say ("to undo by hand: " <> s.stepText <> maybe "" (" " <>) s.stepLink)
  where
    say = NodeLog.say (questionRef q)

appendLog :: Question -> UTCTime -> Text -> [(Aeson.Key, Value)] -> IO ()
appendLog q now event rest =
    bracket (openFd (answerLogPath q) WriteOnly defaultFileFlags{append = True, creat = Just 0o600, cloexec = True} >>= fdToHandle) hClose $ \h ->
        ByteString.hPut h (LByteString.toStrict (Aeson.encode (object (["at" .= now, "question" .= q.questionName, "event" .= event] <> rest)) <> "\n"))

-- | Inode and modification time: enough to tell salmon's file from another.
identity :: FilePath -> IO (Integer, Integer)
identity path = do
    st <- Posix.getFileStatus path
    pure (fromIntegral (Posix.fileID st), floor (Posix.modificationTimeHiRes st * 1000000000))

{- | Why a directory cannot take an answer or a secret: absent, or writable by
someone else, who could then put their own file there.
-}
dirProblem :: FilePath -> IO (Maybe Text)
dirProblem dir = do
    there <- doesDirectoryExist dir
    if not there
        then pure (Just ("no directory " <> Text.pack dir <> " (it is created by run up)"))
        else do
            st <- Posix.getFileStatus dir
            mine <- getEffectiveGroupID
            let others = Posix.fileMode st .&. 0o002 /= 0
                group = Posix.fileMode st .&. 0o020 /= 0 && Posix.fileGroup st /= mine
            pure (if others || group then Just (Text.pack dir <> " can be written by others") else Nothing)

{- | One answer at a time: other processes by a lock on a file beside the
answer, other threads of this one by an 'MVar' (a POSIX lock is the process's).
-}
locked :: Question -> IO a -> IO a
locked q act =
    withMVar storeLock $ \_ ->
        bracket (openFd (lockPath q) ReadWrite defaultFileFlags{creat = Just 0o600, cloexec = True}) closeFd $ \fd ->
            bracket_ (waitToSetLock fd (WriteLock, AbsoluteSeek, 0, 0)) (pure ()) act

{-# NOINLINE storeLock #-}
storeLock :: MVar ()
storeLock = unsafePerformIO (newMVar ())

writeAtomically :: FileMode -> FilePath -> ByteString -> IO ()
writeAtomically mode path bytes = do
    let tmp = path <> ".salmon-tmp"
    removeIfThere tmp
    bracket (openFd tmp WriteOnly defaultFileFlags{creat = Just mode, exclusive = True, cloexec = True} >>= fdToHandle) hClose (`ByteString.hPut` bytes)
    renameFile tmp path

removeIfThere :: FilePath -> IO ()
removeIfThere path = doesFileExist path >>= \there -> when there (removeFile path)

shown :: SomeException -> Text
shown = Text.pack . show

tshow :: (Show a) => a -> Text
tshow = Text.pack . show
