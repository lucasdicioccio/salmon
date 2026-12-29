{- | Asking Scaleway's API (<https://www.scaleway.com/en/developers/api/>), for
the nodes under "Salmon.Builtin.Nodes.Scaleway".

Written from Scaleway's public documentation, SDK and recorded test exchanges,
tested against a stand-in, and __run once against Scaleway__ (2026-12-29);
@resources\/scaleway.md@ has the sources, what was seen, and what stays open.

It speaks HTTP and does not run the @scw@ command, for three reasons: an
order must tell "refused" from "no idea", which an exit code does not say; a
cloud-init document would be in @scw@'s arguments; and there is nothing to
install.

__The credential__ is a file that holds an API key's secret key and nothing
else. It is read for every request, sent as the @X-Auth-Token@ header, and is
in no note, report or failure text. Neither is any answer of the API as such:
a server's description carries its rescue password.

__A request is sent once.__ @http-client@ sends one again by itself, orders
included, when a connection it had kept turns out to be closed; that is
switched off here ('sendOnce'), and nothing in this module retries.
-}
module Salmon.Builtin.Nodes.Scaleway.Core (
    -- * Where things are
    Project (..),
    Zone (..),
    idProblem,
    zoneProblem,

    -- * The API
    Api (..),
    scaleway,
    scalewayAt,
    Method (..),
    Call (..),
    call,

    -- * What it answers
    Answer (..),
    whyNot,
    interpret,
    parsed,
    listAll,

    -- * Waiting
    Pace (..),
    every,
    refuse,
) where

import Control.Concurrent (threadDelay)
import Control.Exception (IOException, fromException, throwIO, try)
import Data.Aeson (Value (..), (.:))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.Aeson.Types as Aeson
import Data.ByteString (ByteString)
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Builder as Builder
import qualified Data.ByteString.Char8 as C8
import qualified Data.ByteString.Lazy as LByteString
import Data.Char (isAsciiLower, isControl, isDigit, isHexDigit)
import Data.Foldable (toList)
import Data.List (nub)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Network.HTTP.Client as HTTP
import qualified Network.HTTP.Client.TLS as HTTPS
import qualified Network.HTTP.Types as HTTP

import Salmon.Actions.UpDown (trySync)

-------------------------------------------------------------------------------

-- | A Scaleway Project, by its id.
newtype Project = Project {projectId :: Text}
    deriving (Eq, Ord, Show)

-- | An Availability Zone, by the name the API has for it.
newtype Zone = Zone {zoneName :: Text}
    deriving (Eq, Ord, Show)

{- | What is wrong with an id, if anything. Ids end up in URLs, and an empty
one would turn "this server" into "the servers".
-}
idProblem :: Text -> Text -> Maybe Text
idProblem what i
    | map Text.length (Text.splitOn "-" i) == [8, 4, 4, 4, 12] && Text.all (\c -> c == '-' || isHexDigit c) i = Nothing
    | otherwise = Just (what <> " is not an id (8-4-4-4-12 hexadecimal digits)")

zoneProblem :: Zone -> Maybe Text
zoneProblem (Zone z)
    | not (Text.null z) && Text.all (\c -> isAsciiLower c || isDigit c || c == '-') z = Nothing
    | otherwise = Just "the zone is not lowercase letters, digits and '-'"

-------------------------------------------------------------------------------

data Method = GET | POST | PATCH | DELETE
    deriving (Eq, Show)

data Call = Call
    { callMethod :: Method
    , callPath :: [Text]
    , callQuery :: [(Text, Text)]
    , callBody :: Maybe Value
    , callWithheld :: [Text]
    -- ^ text that must not come back in a message, whatever Scaleway quotes
    }

-- | Without the body, which can have a cloud-init document in it.
instance Show Call where
    show c = show c.callMethod <> " /" <> Text.unpack (Text.intercalate "/" c.callPath)

call :: Method -> [Text] -> Call
call m path = Call m path [] Nothing []

{- | How requests get answered. A record, so that the nodes can be tested
against a stand-in that has a state.
-}
data Api = Api
    { apiCredential :: FilePath
    -- ^ for the nodes' notes
    , apiSend :: Call -> IO (Answer Value)
    -- ^ sends it once, at most
    }

-- | The API, with the secret key in that file.
scaleway :: FilePath -> Api
scaleway = scalewayAt "https://api.scaleway.com"

-- | Another address, for tests: @https@, or plain HTTP to this machine.
scalewayAt :: Text -> FilePath -> Api
scalewayAt base credential = Api credential (sendOnce base credential)

sendOnce :: Text -> FilePath -> Call -> IO (Answer Value)
sendOnce base credential c
    | not (any (`Text.isPrefixOf` base) ["https://", "http://127.0.0.1:"]) = pure (NotSent "the API's address is not https://")
    | otherwise = do
        secret <- readSecret credential
        case secret of
            Left why -> pure (NotSent why)
            Right key -> do
                answered <- trySync $ do
                    -- One manager per request, that keeps no connection: a
                    -- connection used again is what http-client resends on.
                    manager <-
                        HTTP.newManager
                            HTTPS.tlsManagerSettings
                                { HTTP.managerRetryableException = const False
                                , HTTP.managerIdleConnectionCount = 0
                                , HTTP.managerResponseTimeout = HTTP.responseTimeoutMicro 60000000
                                }
                    target <- HTTP.parseRequest (Text.unpack base)
                    HTTP.httpLbs (request key target) manager
                pure $ case answered of
                    -- Never shown as it is: it has the request in it.
                    Left e -> unanswered (fromException e)
                    Right r ->
                        interpret
                            (Text.decodeLatin1 key : c.callWithheld)
                            (HTTP.statusCode (HTTP.responseStatus r))
                            (LByteString.toStrict (HTTP.responseBody r))
  where
    request key target =
        target
            { HTTP.method = C8.pack (show c.callMethod)
            , HTTP.path = LByteString.toStrict (Builder.toLazyByteString (HTTP.encodePathSegments c.callPath))
            , HTTP.queryString = HTTP.renderSimpleQuery True [(Text.encodeUtf8 k, Text.encodeUtf8 v) | (k, v) <- c.callQuery]
            , HTTP.requestHeaders =
                [("X-Auth-Token", key), ("Accept", "application/json"), ("User-Agent", "salmon")]
                    <> [("Content-Type", "application/json") | Just _ <- [c.callBody]]
            , HTTP.requestBody = maybe mempty (HTTP.RequestBodyLBS . Aeson.encode) c.callBody
            , HTTP.redirectCount = 0
            }
    unanswered e = case e of
        Just (HTTP.HttpExceptionRequest _ content) -> case content of
            -- http-client says these two before it has written anything
            HTTP.ConnectionFailure _ -> NotSent "cannot connect to the API"
            HTTP.ConnectionTimeout -> NotSent "the connection to the API timed out"
            HTTP.ResponseTimeout -> Unclear "the API did not answer in time"
            _ -> Unclear "the exchange with the API broke off"
        _ -> Unclear "the exchange with the API broke off"

readSecret :: FilePath -> IO (Either Text ByteString)
readSecret path = do
    got <- try (ByteString.readFile path) :: IO (Either IOException ByteString)
    pure $ case got of
        Left _ -> Left (Text.pack path <> " (the API's secret key) cannot be read")
        Right bytes
            | ByteString.null key || C8.any (\ch -> ch <= ' ' || ch > '~') key -> Left (Text.pack path <> " does not hold a secret key and nothing else")
            | otherwise -> Right key
          where
            key = C8.strip bytes

-------------------------------------------------------------------------------

{- | What came back. The difference that matters is between a request that
surely did nothing ('Missing', 'Refused', 'NotSent') and one nobody can say
that of ('Unclear').
-}
data Answer a
    = Answered a
    | -- | Scaleway says there is no such thing
      Missing
    | -- | Scaleway understood, and will not do it
      Refused Text
    | -- | no request left this machine
      NotSent Text
    | -- | no answer, a server error, or one that cannot be read: the request
      -- may have been carried out
      Unclear Text
    deriving (Eq, Show)

instance Functor Answer where
    fmap f a = case a of
        Answered x -> Answered (f x)
        Missing -> Missing
        Refused why -> Refused why
        NotSent why -> NotSent why
        Unclear why -> Unclear why

-- | A sentence for anything but 'Answered'.
whyNot :: Answer a -> Text
whyNot a = case a of
    Answered _ -> "Scaleway answered"
    Missing -> "Scaleway says there is no such thing"
    Refused why -> "Scaleway refuses: " <> why
    NotSent why -> "nothing was sent: " <> why
    Unclear why -> "no clear answer from Scaleway: " <> why

{- | An answer from a status and a body, given what must not be quoted.

* @404@ is 'Missing' only as Scaleway writes it, a JSON object with a
  @message@ or a @type@: a proxy's page is no answer.
* A @4xx@ in that form is 'Refused', but for @408@ and @409@, which do not
  say that nothing happened (unless the @type@ is one of the refusals the SDK
  knows).
* Every @5xx@ is 'Unclear'. Scaleway does refuse with some of them (a @503@
  for "cloud-init is not supported on this offer" is on record), but they
  cannot be told from the others.
-}
interpret :: [Text] -> Int -> ByteString -> Answer Value
interpret withheld code body
    | code >= 200 && code < 300 =
        if ByteString.null body then Answered Null else maybe (Unclear "the answer is not JSON") Answered (Aeson.decodeStrict body)
    | Just o <- scaleways, code == 404 || refusal o == Just "not_found" && code < 500 = Missing
    | Just o <- scaleways
    , code >= 400 && code < 500
    , code `notElem` [408, 409] || refusal o `elem` map Just refusals =
        Refused (said o)
    | Just o <- scaleways = Unclear (said o)
    | otherwise = Unclear ("status " <> status)
  where
    status = Text.pack (show code)
    scaleways = case Aeson.decodeStrict body of
        Just (Object o) | any (`KeyMap.member` o) ["message", "type"] -> Just o
        _ -> Nothing
    text k o = case KeyMap.lookup k o of
        Just (String t) -> Just t
        _ -> Nothing
    refusal = text "type"
    refusals = ["invalid_arguments", "quotas_exceeded", "transient_state", "not_found", "locked", "permissions_denied", "out_of_stock", "denied_authentication", "precondition_failed"] :: [Text]
    said o = Text.intercalate ", " (("status " <> status) : [t | Just t <- [refusal o], t `elem` refusals] <> quoted o)
    -- An authentication error could quote what it was given, in part.
    quoted o = ["\"" <> t <> "\"" | code `notElem` [401, 403], Just m <- [text "message" o], let t = Text.take 200 (Text.map (\ch -> if isControl ch then ' ' else ch) m), not (leaks m)]
    leaks m = any (\w -> not (Text.null w) && w `Text.isInfixOf` m) withheld

-- | Reads an answer, whose own content never gets into the message.
parsed :: Text -> (Value -> Aeson.Parser a) -> Answer Value -> Answer a
parsed what p a = case fmap (Aeson.parseMaybe p) a of
    Answered (Just x) -> Answered x
    Answered Nothing -> Unclear ("the answer is not " <> what <> " as this salmon knows them")
    Missing -> Missing
    Refused why -> Refused why
    NotSent why -> NotSent why
    Unclear why -> Unclear why

{- | Every page of a list, or no list at all: the pages must add up to the
@total_count@ each of them states, with no id twice. "Not there" is concluded
from this, and an order follows.
-}
listAll :: Api -> Call -> Aeson.Key -> (Value -> Aeson.Parser a) -> (a -> Text) -> IO (Answer [a])
listAll api c key item idOf = go (1 :: Int) Nothing []
  where
    go page total got = do
        answer <- api.apiSend c{callQuery = c.callQuery <> [("page", Text.pack (show page))]}
        case parsed "a list" onePage answer of
            Answered (n, new)
                | maybe False (/= n) total -> pure (Unclear "the list changed while it was read")
                | length (nub (map idOf now)) /= length now || length now > n -> pure (Unclear "the list does not add up")
                | length now == n -> pure (Answered now)
                | null new -> pure (Unclear "the list is shorter than it says")
                | otherwise -> go (page + 1) (Just n) now
              where
                now = got <> new
            -- the list itself is not there, which is not an empty one
            Missing -> pure (Unclear "there is no such list")
            Refused why -> pure (Refused why)
            NotSent why -> pure (NotSent why)
            Unclear why -> pure (Unclear why)
    onePage = Aeson.withObject "page" $ \o -> do
        n <- o .: "total_count"
        items <- o .: key >>= Aeson.withArray "items" (mapM item . toList)
        pure (n :: Int, items)

-------------------------------------------------------------------------------

-- | How long to wait for something Scaleway is busy with.
data Pace = Pace
    { paceAttempts :: Int
    , paceDelay :: Int
    -- ^ microseconds between two looks
    , paceSleep :: Int -> IO ()
    }

instance Show Pace where
    show p = show p.paceAttempts <> " looks " <> show p.paceDelay <> " us apart"

-- | So many looks, so many seconds apart.
every :: Int -> Int -> Pace
every attempts seconds = Pace attempts (seconds * 1000000) threadDelay

-- | Fails the node, with that sentence.
refuse :: Text -> IO a
refuse = throwIO . userError . Text.unpack
