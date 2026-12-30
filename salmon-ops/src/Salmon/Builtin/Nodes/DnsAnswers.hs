{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | TXT and CNAME records as data, and a node that holds back what stands on
it until DNS answers with them ('published'). It writes nothing: whoever
serves the zone does. Answers are asked for with @dig@ and read by
'parseDig'.
-}
module Salmon.Builtin.Nodes.DnsAnswers (
    -- * Records
    DnsRecord (..),
    RecordKind (..),
    recordProblems,
    validName,
    version,

    -- * Waiting for them
    Published (..),
    published,
    PublishedLater (..),
    publishedLater,
    digArguments,
    judge,
    Finding (..),
    describeFinding,

    -- * dig output
    DigRecord (..),
    DigAnswer (..),
    parseDig,
    normalizeName,
) where

import Control.Concurrent (threadDelay)
import Control.Exception (IOException, throwIO, try)
import Data.Aeson (FromJSON (..), ToJSON (..), object, withObject, withText, (.:), (.=))
import qualified Data.Char as Char
import Data.List (nub)
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Text.Encoding.Error as Text
import GHC.Clock (getMonotonicTime)
import System.Process.ByteString (readCreateProcessWithExitCode)
import System.Process.ListLike (proc)

import Salmon.Actions.UpDown (CheckResult (..))
import Salmon.Builtin.Extension
import Salmon.Builtin.Nodes.Binary (Binary, justInstall)
import Salmon.Builtin.Nodes.Gcp.CloudDns (txtContent)
import Salmon.Op.OpGraph (inject)
import Salmon.Op.Ref (mkRef)

-------------------------------------------------------------------------------

data RecordKind = TXT | CNAME
    deriving (Eq, Ord, Show, Enum, Bounded)

-- | One record. The value is a text as it is meant, not quoted nor split, or a name.
data DnsRecord = DnsRecord
    { record_name :: Text
    -- ^ in full; a trailing dot is fine
    , record_kind :: RecordKind
    , record_value :: Text
    }
    deriving (Eq, Ord, Show)

instance ToJSON RecordKind where toJSON = toJSON . show
instance FromJSON RecordKind where
    parseJSON = withText "a record's type" $ \t -> case t of
        "TXT" -> pure TXT
        "CNAME" -> pure CNAME
        _ -> fail "a record's type is TXT or CNAME"
instance ToJSON DnsRecord where
    toJSON r = object ["name" .= r.record_name, "type" .= r.record_kind, "value" .= r.record_value]
instance FromJSON DnsRecord where
    parseJSON = withObject "record" $ \o -> DnsRecord <$> o .: "name" <*> o .: "type" <*> o .: "value"

{- | Why a record cannot be written the same way everywhere. Texts are
printable ASCII, which is all that mail and ownership proofs use: other bytes
are shown differently by each tool, and could not be compared.
-}
recordProblems :: DnsRecord -> [Text]
recordProblems r =
    [quoted r.record_name <> " is not a DNS name" | not (validName r.record_name)]
        <> case r.record_kind of
            TXT ->
                ["the text at " <> r.record_name <> " is empty" | Text.null r.record_value]
                    <> ["the text at " <> r.record_name <> " is not one line of plain characters (ASCII)" | Text.any (\c -> c < ' ' || c > '~') r.record_value]
                    <> ["the text at " <> r.record_name <> " is longer than 4000 characters" | Text.length r.record_value > 4000]
            CNAME -> [quoted r.record_value <> " is not a name for " <> r.record_name <> " to lead to" | not (validName r.record_value)]
  where
    quoted t = "\"" <> t <> "\""

-- | Two labels or more of letters, digits, hyphens and underscores; a trailing dot is fine.
validName :: Text -> Bool
validName t = Text.length name <= 253 && length labels >= 2 && all label labels
  where
    name = maybe t id (Text.stripSuffix "." t)
    labels = Text.splitOn "." name
    label l =
        not (Text.null l)
            && Text.length l <= 63
            && Text.all (\c -> Char.isAsciiLower c || Char.isAsciiUpper c || Char.isDigit c || c == '-' || c == '_') l
            && not ("-" `Text.isPrefixOf` l)
            && not ("-" `Text.isSuffixOf` l)

{- | What a text says it is: @v=spf1@, @v=dkim1@, @v=dmarc1@, in lower case.
A name can have only one of each.
-}
version :: Text -> Maybe Text
version t
    | "v=" `Text.isPrefixOf` tag = Just tag
    | otherwise = Nothing
  where
    tag = Text.toLower (Text.takeWhile (\c -> c /= ';' && c /= ' ') (Text.stripStart t))

-------------------------------------------------------------------------------

data Published = Published
    { published_key :: Text
    -- ^ for the node's 'Salmon.Op.Ref.Ref'
    , published_server :: Maybe Text
    -- ^ the server to ask, by name or address; the machine's resolver otherwise
    , published_records :: [DnsRecord]
    , published_within :: Int
    -- ^ seconds @up@ goes on asking before it fails
    }
    deriving (Eq, Show)

{- | Satisfied when DNS answers with every record. @check@ asks once: a record
that is missing or differs is a 'Failure' naming it, and no answer at all is
'Unknown'. @up@ asks until it is so, then fails with what is still wrong, so
that what stands on this node is not started. @down@ does nothing.
-}
published :: Track' (Binary "dig") -> Published -> Op
published dig p = asking dig p.published_key p.published_server p.published_within ("the " <> tshow (length p.published_records) <> " declared records") [tshow r.record_kind <> " " <> r.record_name <> " " <> r.record_value | r <- p.published_records] (pure (Right p.published_records))

-- | Records that are known only on the machine, such as the public half of a key made there.
data PublishedLater = PublishedLater
    { later_key :: Text
    , later_server :: Maybe Text
    , later_what :: [Text]
    -- ^ in words, for the notes
    , later_records :: IO (Either Text [DnsRecord])
    -- ^ asked at @check@ and @up@; 'Left' says why they are not known
    , later_within :: Int
    }

-- | 'published' for such records.
publishedLater :: Track' (Binary "dig") -> PublishedLater -> Op
publishedLater dig l = asking dig l.later_key l.later_server l.later_within "the declared records" l.later_what l.later_records

asking :: Track' (Binary "dig") -> Text -> Maybe Text -> Int -> Text -> [Text] -> IO (Either Text [DnsRecord]) -> Op
asking dig key server within what said_ records =
    node `inject` justInstall dig
  where
    node =
        op "dns-published" nodeps $ \actions ->
            actions
                { help = "DNS answers with " <> what
                , notes = ("asks " <> maybe "this machine's resolver" id server <> ", for up to " <> tshow within <> " seconds") : said_
                , ref = mkRef "dns-published" key
                , check = records >>= either (pure . Failure) (fmap verdict . ask)
                , up = records >>= either (throwIO . userError . Text.unpack) (\rs -> getMonotonicTime >>= wait rs)
                }

    wait :: [DnsRecord] -> Double -> IO ()
    wait rs start = do
        found <- ask rs
        now <- getMonotonicTime
        case filter ((/= Present) . snd) found of
            [] -> pure ()
            wrong
                | now - start >= fromIntegral within -> throwIO (userError (Text.unpack (said wrong)))
                | otherwise -> threadDelay 2000000 >> wait rs start

    ask :: [DnsRecord] -> IO [(DnsRecord, Finding)]
    ask = mapM (\r -> (,) r . judge r <$> digged r)

    digged :: DnsRecord -> IO DigAnswer
    digged r = do
        res <- try (readCreateProcessWithExitCode (proc "dig" (map Text.unpack (digArguments server r))) "")
        pure $ case res of
            Left (_ :: IOException) -> parseDig ""
            Right (_, out, _) -> parseDig (Text.decodeUtf8With Text.lenientDecode out)

    verdict :: [(DnsRecord, Finding)] -> CheckResult
    verdict found = case filter ((/= Present) . snd) found of
        [] -> Success
        wrong
            | all (unanswered . snd) wrong -> Unknown
            | otherwise -> Failure (said wrong)

    unanswered (NoAnswer _) = True
    unanswered _ = False

    said wrong = "DNS: " <> Text.intercalate "; " (map (uncurry describeFinding) wrong)

digArguments :: Maybe Text -> DnsRecord -> [Text]
digArguments server r =
    ["+noall", "+comments", "+answer", "+time=3", "+tries=2"]
        <> ["@" <> s | Just s <- [server]]
        <> ["-t", tshow r.record_kind, "-q", normalizeName r.record_name <> "."]

data Finding
    = Present
    | Missing
    | -- | what is there in its place, or beside it where only one may be
      Differs [Text]
    | -- | why nobody could tell
      NoAnswer Text
    deriving (Eq, Show)

{- | Whether an answer has the record. Other texts at the name are no fault,
unless one says it is the same thing ('version'): a receiver takes two SPF
texts for an error.
-}
judge :: DnsRecord -> DigAnswer -> Finding
judge r a = case a.digStatus of
    Nothing -> NoAnswer "no server answered"
    Just s | s `notElem` ["NOERROR", "NXDOMAIN"] -> NoAnswer ("the server says " <> s)
    Just _ -> case r.record_kind of
        TXT
            | wanted `elem` found, null rivals -> Present
            | not (null rivals) -> Differs (filter (== wanted) found <> rivals)
            | otherwise -> Missing
          where
            wanted = r.record_value
            found = nub (map txtContent (ofType "TXT"))
            rivals = [t | t <- found, t /= wanted, Just v <- [version wanted], version t == Just v]
        CNAME -> case nub (map normalizeName [d.recData | d <- a.digRecords, d.recType == "CNAME", d.recOwner == normalizeName r.record_name]) of
            [] -> Missing
            [t] | t == normalizeName r.record_value -> Present
            ts -> Differs ts
  where
    ofType t = [d.recData | d <- a.digRecords, d.recType == t]

describeFinding :: DnsRecord -> Finding -> Text
describeFinding r f =
    tshow r.record_kind <> " " <> r.record_name <> " " <> case f of
        Present -> "is there"
        Missing -> "is missing: it should be " <> quoted r.record_value
        Differs ts -> "should be only " <> quoted r.record_value <> " and is " <> Text.intercalate " and " (map quoted ts)
        NoAnswer why -> "could not be asked for: " <> why
  where
    quoted t = "\"" <> t <> "\""

-------------------------------------------------------------------------------
-- dig output

-- | One resource record line; the owner is normalised, the data is as printed.
data DigRecord = DigRecord
    { recOwner :: Text
    , recType :: Text
    , recData :: Text
    }
    deriving (Eq, Show)

{- | What a @dig +noall +comments +answer [+authority]@ printed. 'digStatus'
is 'Nothing' when there was no header at all, i.e. nothing answered.
-}
data DigAnswer = DigAnswer
    { digStatus :: Maybe Text
    , digAuthoritative :: Bool
    -- ^ the @aa@ flag: the server answers for a zone it holds
    , digRecords :: [DigRecord]
    }
    deriving (Eq, Show)

-- | A DNS name for comparison: lower-case, no trailing dot.
normalizeName :: Text -> Text
normalizeName = Text.dropWhileEnd (== '.') . Text.toLower . Text.strip

parseDig :: Text -> DigAnswer
parseDig out =
    DigAnswer
        { digStatus = case mapMaybe status ls of
            (s : _) -> Just s
            [] -> Nothing
        , digAuthoritative = any hasAa ls
        , digRecords = mapMaybe record ls
        }
  where
    ls = fmap Text.strip (Text.lines out)
    status l
        | ";; ->>HEADER<<-" `Text.isPrefixOf` l
        , (_, rest) <- Text.breakOn "status: " l
        , not (Text.null rest) =
            Just (Text.takeWhile (/= ',') (Text.drop 8 rest))
        | otherwise = Nothing
    hasAa l = case Text.stripPrefix ";; flags:" l of
        Just rest -> "aa" `elem` Text.words (Text.takeWhile (/= ';') rest)
        Nothing -> False
    record l
        | ";" `Text.isPrefixOf` l = Nothing
        | (owner, l1) <- field l
        , (ttl, l2) <- field l1
        , ("IN", l3) <- field l2
        , (ty, rest) <- field l3
        , not (Text.null rest)
        , not (Text.null ttl)
        , Text.all Char.isDigit ttl =
            Just (DigRecord (normalizeName owner) (Text.toUpper ty) rest)
        | otherwise = Nothing
    -- not Text.words: a text's own spaces count
    field = fmap Text.stripStart . Text.break Char.isSpace

tshow :: (Show a) => a -> Text
tshow = Text.pack . show
