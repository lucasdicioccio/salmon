{- | What the two programs of the database service (@specs\/database-service.md@)
say to each other: a request, and the short answer to it. No node and no SQL
is here, so the program that talks to strangers can use it alone.

A request comes from the less trusted side. It is read here and nowhere else,
into types that cannot hold anything but what is allowed ('DatabaseId',
'EntryName', 'LoginNumber' have no other constructor). What is refused is
refused with a sentence of this module, which never repeats what was sent.
-}
module SreBox.DatabaseService.Request (
    -- * Names
    DatabaseId,
    mkDatabaseId,
    databaseIdText,
    EntryName,
    mkEntryName,
    entryNameText,
    LoginNumber,
    mkLoginNumber,
    loginNumberInt,

    -- * A request
    Wanted (..),
    Request (..),

    -- * Its answer
    Reason (..),
    reasonCode,
    reasonFromCode,
    reasonText,
    Answer (..),
    AnswerState (..),
) where

import Control.Monad (unless, when)
import Data.Aeson (FromJSON (..), ToJSON (..), Value (..), object, withObject, (.=))
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Aeson.Types (Key, Object, Parser, parseMaybe)
import Data.Text (Text)
import qualified Data.Text as Text

-- | The name the asking side made up for a database: 8 to 32 of @a-z0-9@.
newtype DatabaseId = DatabaseId Text
    deriving (Eq, Ord, Show)

mkDatabaseId :: Text -> Either Text DatabaseId
mkDatabaseId t
    | n >= 8 && n <= 32 && Text.all lowerOrDigit t = Right (DatabaseId t)
    | otherwise = Left "the id is not 8 to 32 lower-case letters (a to z) and digits (0 to 9)"
  where
    n = Text.length t

databaseIdText :: DatabaseId -> Text
databaseIdText (DatabaseId t) = t

-- | An entry of the operator's catalogue: 1 to 40 of @a-z0-9-@.
newtype EntryName = EntryName Text
    deriving (Eq, Ord, Show)

mkEntryName :: Text -> Either Text EntryName
mkEntryName t
    | not (Text.null t) && Text.length t <= 40 && Text.all (\c -> lowerOrDigit c || c == '-') t = Right (EntryName t)
    | otherwise = Left "the entry is not 1 to 40 lower-case letters (a to z), digits (0 to 9) and dashes"

entryNameText :: EntryName -> Text
entryNameText (EntryName t) = t

-- ASCII only: 'Data.Char.isLower' and 'Data.Char.isAlphaNum' take look-alikes.
lowerOrDigit :: Char -> Bool
lowerOrDigit c = (c >= 'a' && c <= 'z') || (c >= '0' && c <= '9')

{- | Which login of a database, counted by the asking side from 1. A higher
number is a new login; a number is never given twice.
-}
newtype LoginNumber = LoginNumber Int
    deriving (Eq, Ord, Show)

mkLoginNumber :: Int -> Either Text LoginNumber
mkLoginNumber n
    | n >= 1 && n <= 999999 = Right (LoginNumber n)
    | otherwise = Left "the login is not a whole number from 1 to 999999"

loginNumberInt :: LoginNumber -> Int
loginNumberInt (LoginNumber n) = n

data Wanted
    = -- | the database exists and this login opens it
      OpenWith LoginNumber
    | -- | no login opens it; its data is kept
      Closed
    deriving (Eq, Show)

{- | @{"entry": "small-postgres", "id": "k3v9x2m4", "want": "open", "login": 1}@,
or @"want": "closed"@ and no login. Nothing else can be said: a field too
many is refused, like one too few.
-}
data Request = Request
    { request_entry :: EntryName
    , request_id :: DatabaseId
    , request_want :: Wanted
    }
    deriving (Eq, Show)

instance ToJSON Request where
    toJSON q =
        object $
            ["entry" .= entryNameText q.request_entry, "id" .= databaseIdText q.request_id]
                <> case q.request_want of
                    OpenWith n -> ["want" .= ("open" :: Text), "login" .= loginNumberInt n]
                    Closed -> ["want" .= ("closed" :: Text)]

instance FromJSON Request where
    parseJSON = withObject "request" $ \o -> do
        unless (all (`elem` ["entry", "id", "want", "login"]) (KeyMap.keys o)) $
            fail "the request has a field that is not entry, id, want or login"
        entry <- text o "entry" mkEntryName
        ident <- text o "id" mkDatabaseId
        want <- text o "want" $ \w ->
            if w `elem` ["open", "closed"] then Right w else Left "want is neither open nor closed"
        Request entry ident
            <$> if want == "open"
                then OpenWith <$> login o
                else do
                    when (KeyMap.member "login" o) $ fail "a request to close has no login"
                    pure Closed
      where
        text :: Object -> Key -> (Text -> Either Text a) -> Parser a
        text o k f = case KeyMap.lookup k o of
            Just (String t) -> either (fail . Text.unpack) pure (f t)
            Just _ -> fail (show k <> " is not a text")
            Nothing -> fail (show k <> " is missing")
        login o = case KeyMap.lookup "login" o of
            Just v | Just n <- parseMaybe parseJSON v -> either (fail . Text.unpack) pure (mkLoginNumber n)
            Just _ -> fail "the login is not a whole number from 1 to 999999"
            Nothing -> fail "\"login\" is missing"

-------------------------------------------------------------------------------

-- | Why a request was refused. The server was left as it was.
data Reason
    = UnknownEntry
    | -- | something is there under that id, and it is not this entry's
      IdTaken
    | -- | the entry has as many databases as the operator allows
      Full
    | -- | the operator has to do something first
      NotReady
    | -- | there is no such database to close
      NotFound
    | -- | opening it was started and never finished
      Unfinished
    | -- | half of it was removed by somebody else
      Missing
    | -- | that login number, or a later one, was given already
      OldLogin
    | -- | it is closed: only a login that was never given opens it again
      IsClosed
    | NoVerifier
    | BadVerifier
    deriving (Eq, Show, Enum, Bounded)

reasonCode :: Reason -> Text
reasonCode x = case x of
    UnknownEntry -> "unknown-entry"
    IdTaken -> "id-taken"
    Full -> "full"
    NotReady -> "not-ready"
    NotFound -> "not-found"
    Unfinished -> "unfinished"
    Missing -> "missing"
    OldLogin -> "old-login"
    IsClosed -> "closed"
    NoVerifier -> "no-verifier"
    BadVerifier -> "bad-verifier"

reasonFromCode :: Text -> Maybe Reason
reasonFromCode c = lookup c [(reasonCode x, x) | x <- [minBound .. maxBound]]

-- | For the asking side: it tells nothing about the rest of the server.
reasonText :: Reason -> Text
reasonText x = case x of
    UnknownEntry -> "the catalogue has no such entry"
    IdTaken -> "this id cannot be used"
    Full -> "no more databases of this kind are given"
    NotReady -> "the service is not ready; its operator has to look"
    NotFound -> "there is no such database"
    Unfinished -> "opening this database was not finished; ask for it to be open first"
    Missing -> "part of this database is missing; the operator of the service has to look"
    OldLogin -> "this login was given before; ask with a higher number"
    IsClosed -> "this database is closed; a login with a higher number opens it again"
    NoVerifier -> "there is no verifier for this login"
    BadVerifier -> "the verifier for this login is not a SCRAM-SHA-256 one, or cannot be read"

{- | What the worker writes for the asking side, one file per id. It holds no
password, no verifier and nothing computed from one.
-}
data Answer = Answer
    { answer_entry :: EntryName
    , answer_id :: DatabaseId
    , answer_state :: AnswerState
    }
    deriving (Eq, Show)

data AnswerState
    = Ready
        { ready_login :: LoginNumber
        , ready_host :: Text
        , ready_port :: Int
        , ready_database :: Text
        , ready_user :: Text
        , ready_max_connections :: Int
        , ready_data_is_at :: Text
        -- ^ the operator's words, which nothing here checks
        }
    | IsNowClosed
    | -- | what was asked, and why not
      Refused Wanted Reason
    deriving (Eq, Show)

instance ToJSON Answer where
    toJSON a =
        object $
            ["entry" .= entryNameText a.answer_entry, "id" .= databaseIdText a.answer_id] <> case a.answer_state of
                Ready n host port db user limit at ->
                    [ "state" .= ("ready" :: Text)
                    , "login" .= loginNumberInt n
                    , "host" .= host
                    , "port" .= port
                    , "database" .= db
                    , "user" .= user
                    , "max_connections" .= limit
                    , "data_is_at" .= at
                    , "backups" .= ("none" :: Text)
                    ]
                IsNowClosed -> ["state" .= ("closed" :: Text), "data" .= ("kept" :: Text), "backups" .= ("none" :: Text)]
                Refused want why ->
                    ["state" .= ("refused" :: Text), "reason" .= reasonCode why, "why" .= reasonText why]
                        <> case want of
                            OpenWith n -> ["wanted" .= ("open" :: Text), "login" .= loginNumberInt n]
                            Closed -> ["wanted" .= ("closed" :: Text)]
