{-# LANGUAGE OverloadedStrings #-}

{- | The @salmon-budget-gate/0@ contract ("SreBox.Gcp.TrainingRun"'s
'TrainingRun.BudgetGate') answered by a Buckette bucket: the program behind
@salmon-buckette-gate@.

A run's money is one dimension of one bucket (minor currency units, e.g.
cents: whatever unit the operator's bucket counts). The gate keeps no state
of its own: the run's hold is found again by its metadata
(@salmon-training: RUN@) on every call.

* __admit__: a hold already active for the run is a yes (a second pass of
  the same admission). Otherwise it reserves the estimate (@Strict@: all or
  nothing, now), expiring after the run's maximum plus a margin, with the
  transaction id @salmon-training:RUN:admit@. Reserved is yes; a shortfall
  (or a depleted bucket) is no; a transaction id Buckette has already seen
  is no too (that run id was admitted before and its hold is gone: a new
  run is a new run id). Anything else is undetermined, which admission
  refuses.
* __continue__: no active hold is no: it expired, or somebody released or
  committed it in Buckette, which is how an operator stops a run from
  Buckette's side. Spending past the hold is no. Otherwise the hold's
  expiry is moved to the rest of the run plus the margin, and that is yes;
  a refresh answered 400 or 404 (the hold lapsed meanwhile) is no.
  Anything else is undetermined, which lets the run continue (bounded by
  its deadline and GCP's run limit).
* __finish__: the active hold, if any, is committed with what the run is
  estimated to have spent (no more than the hold: Buckette releases the
  rest). No hold is a yes: nothing to settle, or settled by an earlier
  pass. The answer is ignored by the run anyway.

Routes and bodies are those of the agents-exe Buckette client and
budgetz's own types (read in their sources on 2026-12-21): @GET
\/buckets\/B\/reservations?status=active&metadata=K:V@, @POST
\/buckets\/B\/reservations@ (@rrvAmounts@, @rrvMode@, @rrvExpiresAt@,
@rrvMetadata@, @rrvTransactionId@, @rrvClass@), @POST
...\/reservations\/R\/refresh@ (@rfrExpiresAt@), @POST
...\/reservations\/R\/commit@ (@crqAmounts@, @crqMetadata@). __Not run
against a Buckette instance__: Layer 0 against a fake transport only.

The key is read from its file on every call, sent only as the
@Authorization@ header, and never printed; nothing the gate prints names
it, and the run discards the gate's output unread anyway.
-}
module SreBox.Gcp.BucketteGate (
    Config (..),
    Verdict (..),
    verdictExitCode,
    renderVerdict,
    Transport,
    Response (..),
    decide,
    holdsPath,
    metadataKey,
    httpTransport,
    runGate,
) where

import Control.Exception (SomeException, try)
import Data.Aeson (Value (..), object, (.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Char8 as Char8
import qualified Data.ByteString.Lazy as LByteString
import Data.Char (isSpace)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Data.Time.Clock (UTCTime, addUTCTime, getCurrentTime)
import qualified Network.HTTP.Client as Http
import qualified Network.HTTP.Client.TLS as HttpTls
import qualified Network.HTTP.Types as HttpTypes
import System.Exit (ExitCode (..))
import System.IO (hPutStrLn, stderr)

import SreBox.Gcp.TrainingRun (GatePhase (..), GateRequest (..), parseGateRequest)

data Config = Config
    { cfgBaseUrl :: Text
    -- ^ Buckette's base URL, without a trailing slash
    , cfgBucket :: Text
    , cfgKeyFile :: FilePath
    -- ^ a key allowed to read, reserve, refresh and commit on the bucket
    , cfgDimension :: Text
    -- ^ the bucket's dimension counting the run's money, in the request's minor units
    , cfgClass :: Maybe Text
    -- ^ the consume class the hold is made as, if the bucket has classes
    , cfgHoldMarginSeconds :: Integer
    -- ^ how long past the run's maximum a hold lasts (boot, copy-out, teardown)
    }
    deriving (Eq, Show)

data Verdict
    = Allow Text
    | Deny Text
    | Undetermined Text
    deriving (Eq, Show)

-- | 0, 1 or 2: the contract's yes, no, and anything else.
verdictExitCode :: Verdict -> ExitCode
verdictExitCode v = case v of
    Allow _ -> ExitSuccess
    Deny _ -> ExitFailure 1
    Undetermined _ -> ExitFailure 2

renderVerdict :: Verdict -> Text
renderVerdict v = case v of
    Allow why -> "yes: " <> why
    Deny why -> "no: " <> why
    Undetermined why -> "undetermined: " <> why

-- | An HTTP status and body; a transport failure is a 'Left' saying what kind.
data Response = Response
    { respStatus :: Int
    , respBody :: LByteString.ByteString
    }
    deriving (Eq, Show)

{- | One call: method, path under the base URL (query included), JSON body.
The real one is 'httpTransport'; a test gives a fake.
-}
type Transport = ByteString.ByteString -> Text -> Maybe Value -> IO (Either Text Response)

-- | @salmon-training@: the hold's metadata key, the run id its value.
metadataKey :: Text
metadataKey = "salmon-training"

bucketPath :: Config -> Text
bucketPath cfg = "/buckets/" <> cfg.cfgBucket

-- | The active holds carrying the run's metadata.
holdsPath :: Config -> Text -> Text
holdsPath cfg run =
    bucketPath cfg
        <> "/reservations?status=active&metadata="
        <> Text.decodeUtf8 (HttpTypes.urlEncode True (Text.encodeUtf8 (metadataKey <> ":" <> run)))

data Hold = Hold
    { holdId :: Text
    , holdAmount :: Maybe Integer
    -- ^ what it holds of the configured dimension
    }

{- | The gate's answer to one request, at a given time. Every call goes
through the transport; nothing else is read.
-}
decide :: Config -> UTCTime -> Transport -> GateRequest -> IO Verdict
decide cfg now call req = do
    listed <- activeHolds
    case listed of
        Left why -> pure (Undetermined why)
        Right holds -> case req.reqPhase of
            GateAdmit -> case holds of
                (h : _) -> pure (Allow ("the run already holds " <> h.holdId))
                [] -> reserve
            GateContinue -> case holds of
                [] -> pure (Deny ("no active hold for run " <> req.reqRun <> ": it expired, or was released or committed in Buckette"))
                (h : _)
                    | Just held <- h.holdAmount
                    , req.reqSpentMinor > held ->
                        pure (Deny ("spent " <> showT req.reqSpentMinor <> ", above the hold of " <> showT held))
                    | otherwise -> refresh h
            GateFinish -> case holds of
                [] -> pure (Allow "no active hold: nothing to settle")
                (h : _) -> commit h
  where
    run = req.reqRun
    remaining = max 0 (req.reqMaxSeconds - req.reqElapsedSeconds)
    expiry seconds = addUTCTime (fromInteger (seconds + cfg.cfgHoldMarginSeconds)) now

    activeHolds :: IO (Either Text [Hold])
    activeHolds = do
        r <- call "GET" (holdsPath cfg run) Nothing
        pure $ case r of
            Left why -> Left ("listing the run's holds: " <> why)
            Right resp
                | ok resp -> maybe (Left "the list of holds could not be read") Right (parseHolds resp.respBody)
                | otherwise -> Left ("listing the run's holds answered " <> describe resp)

    parseHolds body = case Aeson.decode body of
        Just (Array items) -> traverse hold (foldr (:) [] items)
        _ -> Nothing
    hold v = case v of
        Object o | Just (String rid) <- KeyMap.lookup "rvId" o ->
            Just (Hold rid (amountIn o))
        _ -> Nothing
    amountIn o = case KeyMap.lookup "rvAmounts" o of
        Just (Object m) | Just (Number n) <- KeyMap.lookup (Key.fromText cfg.cfgDimension) m -> Just (floor n)
        _ -> Nothing

    reserve = do
        let body =
                object $
                    [ "rrvAmounts" .= object [Key.fromText cfg.cfgDimension .= req.reqEstimateMinor]
                    , "rrvMode" .= object ["tag" .= ("Strict" :: Text)]
                    , "rrvExpiresAt" .= expiry req.reqMaxSeconds
                    , "rrvMetadata" .= object [Key.fromText metadataKey .= run]
                    , "rrvTransactionId" .= ("salmon-training:" <> run <> ":admit")
                    ]
                        <> ["rrvClass" .= c | Just c <- [cfg.cfgClass]]
        r <- call "POST" (bucketPath cfg <> "/reservations") (Just body)
        pure $ case r of
            Left why -> Undetermined ("reserving: " <> why)
            Right resp
                | ok resp -> case Aeson.decode resp.respBody of
                    Just (Object o) -> case KeyMap.lookup "tag" o of
                        Just (String "ReserveSuccess") -> Allow ("held " <> showT req.reqEstimateMinor <> " " <> cfg.cfgDimension)
                        Just (String "ReserveShortfall") -> Deny ("the bucket cannot hold " <> showT req.reqEstimateMinor <> " " <> cfg.cfgDimension <> " now")
                        other -> Undetermined ("an unexpected reserve answer " <> showT other)
                    _ -> Undetermined "the reserve answer could not be read"
                | resp.respStatus == 422 && errCode resp == "depleted" -> Deny "the bucket is depleted"
                | errCode resp == "transaction_id_used" ->
                    Deny ("run " <> run <> " was admitted before and holds nothing now: a new run is a new run id")
                | otherwise -> Undetermined ("reserving answered " <> describe resp)

    refresh :: Hold -> IO Verdict
    refresh h = do
        r <- call "POST" (bucketPath cfg <> "/reservations/" <> h.holdId <> "/refresh") (Just (object ["rfrExpiresAt" .= expiry remaining]))
        pure $ case r of
            Left why -> Undetermined ("refreshing: " <> why)
            Right resp
                | ok resp -> Allow ("hold " <> h.holdId <> " refreshed")
                | resp.respStatus `elem` [400, 404] -> Deny ("hold " <> h.holdId <> " lapsed (" <> describe resp <> ")")
                | otherwise -> Undetermined ("refreshing answered " <> describe resp)

    commit :: Hold -> IO Verdict
    commit h = do
        let spent = maybe req.reqSpentMinor (min req.reqSpentMinor) h.holdAmount
            body =
                object
                    [ "crqAmounts" .= object [Key.fromText cfg.cfgDimension .= spent]
                    , "crqMetadata" .= object [Key.fromText metadataKey .= run, "phase" .= ("finish" :: Text)]
                    ]
        r <- call "POST" (bucketPath cfg <> "/reservations/" <> h.holdId <> "/commit") (Just body)
        pure $ case r of
            Left why -> Undetermined ("committing: " <> why)
            Right resp
                | ok resp -> Allow ("committed " <> showT spent <> " " <> cfg.cfgDimension <> " of hold " <> h.holdId)
                | otherwise -> Undetermined ("committing answered " <> describe resp)

    ok :: Response -> Bool
    ok resp = resp.respStatus >= 200 && resp.respStatus < 300
    errCode :: Response -> Text
    errCode resp = case Aeson.decode resp.respBody of
        Just (Object o) | Just (String c) <- KeyMap.lookup "errCode" o -> c
        _ -> ""
    -- the status and Buckette's error code, never the body
    describe :: Response -> Text
    describe resp = "HTTP " <> showT resp.respStatus <> (case errCode resp of "" -> ""; c -> " " <> c)

showT :: (Show a) => a -> Text
showT = Text.pack . show

{- | Calls through http-client with the key as a bearer token. A transport
failure says only what kind it was: an exception's text may quote the
request, which carries the key.
-}
httpTransport :: Text -> ByteString.ByteString -> IO Transport
httpTransport baseUrl key = do
    mgr <- HttpTls.newTlsManager
    pure $ \method path body -> do
        built <- try (Http.parseRequest (Text.unpack (Text.dropWhileEnd (== '/') baseUrl <> path)))
        case built of
            Left (_ :: SomeException) -> pure (Left "the base URL is not a URL")
            Right req0 -> do
                let req =
                        req0
                            { Http.method = method
                            , Http.requestHeaders =
                                [ ("Authorization", "Bearer " <> key)
                                , ("Content-Type", "application/json")
                                , ("Accept", "application/json")
                                ]
                            , Http.requestBody = maybe mempty (Http.RequestBodyLBS . Aeson.encode) body
                            , Http.checkResponse = \_ _ -> pure ()
                            , Http.responseTimeout = Http.responseTimeoutMicro (30 * 1000000)
                            }
                r <- try (Http.httpLbs req mgr)
                pure $ case r of
                    Right resp -> Right (Response (HttpTypes.statusCode (Http.responseStatus resp)) (Http.responseBody resp))
                    -- by kind only: the exception's text holds the request
                    Left (Http.HttpExceptionRequest _ content) -> Left $ case content of
                        Http.ResponseTimeout -> "timeout"
                        Http.ConnectionTimeout -> "connection timed out"
                        Http.ConnectionFailure _ -> "connection failed"
                        _ -> "transport error"
                    Left (Http.InvalidUrlException _ _) -> Left "the base URL is not a URL"

{- | The whole program: the request on standard input, the verdict on
standard error, the exit code the contract's. A request that cannot be read,
or a key file that cannot, is undetermined.
-}
runGate :: Config -> IO ExitCode
runGate cfg = do
    input <- LByteString.getContents
    verdict <- case Aeson.eitherDecode input of
        Left _ -> pure (Undetermined "the request on standard input is not JSON")
        Right v -> case parseGateRequest v of
            Left why -> pure (Undetermined ("the request cannot be read: " <> why))
            Right req -> do
                key <- try (Char8.filter (not . isSpace) <$> ByteString.readFile cfg.cfgKeyFile)
                case key of
                    Left (_ :: SomeException) -> pure (Undetermined "the key file cannot be read")
                    Right k
                        | ByteString.null k -> pure (Undetermined "the key file is empty")
                        | otherwise -> do
                            call <- httpTransport cfg.cfgBaseUrl k
                            now <- getCurrentTime
                            decide cfg now call req
    hPutStrLn stderr (Text.unpack ("salmon-buckette-gate: " <> renderVerdict verdict))
    pure (verdictExitCode verdict)
