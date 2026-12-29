{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}

{- | The DNS records of a domain whose mail a provider sends: SPF, DKIM and
DMARC. Texts made and checked ('mailRecords', 'dnsProblems', 'dnsWarnings'),
written in Google's DNS ('googleOp'), or printed for any other host
('forPasting'). microdns takes them as 'SreBox.MicroDNSZone.zone_records'.

The provider signs, so it has the DKIM keys: its records are declared as it
gives them.
-}
module SreBox.MailSending.Dns (
    -- * Declaration
    MailDns (..),
    Dkim (..),
    Dmarc (..),
    GoogleZone (..),

    -- * The records
    mailRecords,
    dnsProblems,
    dnsWarnings,
    forPasting,

    -- * Parts
    spfText,
    spfLookups,
    spfTermOk,
    dmarcText,
    dkimKey,
    DkimKey (..),
    rsaBits,
    mailbox,

    -- * Google's DNS
    googleOp,
    googleSets,
) where

import Control.Exception (throwIO)
import Data.Aeson (FromJSON (..), ToJSON (..))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Bits (countLeadingZeros, shiftL, (.|.))
import Data.ByteString (ByteString)
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Base64 as Base64
import qualified Data.Char as Char
import Data.List (group, sort)
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import GHC.Generics (Generic)
import Text.Read (readMaybe)

import Salmon.Builtin.Extension
import Salmon.Builtin.Nodes.Binary (Binary)
import Salmon.Builtin.Nodes.DnsAnswers (DnsRecord (..), RecordKind (..), normalizeName, recordProblems, validName, version)
import Salmon.Builtin.Nodes.Gcp.CloudDns (ManagedZone (..), RecordSet (..), Shared (..), sharedRecordSet, txtRdata)
import qualified Salmon.Builtin.Nodes.Gcp.CloudDns as CloudDns
import Salmon.Builtin.Nodes.Gcp.Core (Project (..))
import Salmon.Op.Ref (mkRef)
import Salmon.Reporter

import SreBox.DnsFanout (parseIPv4)

-------------------------------------------------------------------------------

data MailDns = MailDns
    { dns_spf :: [Text]
    -- ^ who may send for the domain, in SPF's words: the provider's
    -- @include:NAME@, and any other sender (@ip4:ADDRESS@, @a:NAME@...)
    , dns_dkim :: [Dkim]
    -- ^ as the provider gives them. Two selectors at once are how a key is
    -- changed without a gap.
    , dns_dmarc :: Dmarc
    , dns_other_texts :: [Text]
    -- ^ texts of others at the domain's own name, which stay
    , dns_replaces :: [Text]
    -- ^ what a changed record held before, and may be written over
    , dns_server :: Maybe Text
    -- ^ whom to ask whether the records are there, by address or name: one of
    -- the domain's own servers knows first. The machine's resolver if not said.
    , dns_google :: Maybe GoogleZone
    }
    deriving (Eq, Show, Generic)

-- | One selector: a text with the public key, or a name of the provider's.
data Dkim = Dkim
    { dkim_selector :: Text
    , dkim_txt :: Maybe Text
    , dkim_cname :: Maybe Text
    }
    deriving (Eq, Show, Generic)

data Dmarc = Dmarc
    { dmarc_policy :: Text
    -- ^ @none@ (only report) when not said, then @quarantine@ or @reject@
    , dmarc_reports :: Text
    -- ^ the address that gets the receivers' reports
    }
    deriving (Eq, Show, Generic)

-- | An existing zone of Google's DNS.
data GoogleZone = GoogleZone
    { google_project :: Text
    , google_zone :: Text
    -- ^ its name in the project
    , google_domain :: Text
    -- ^ the domain it serves
    }
    deriving (Eq, Show, Generic)

instance FromJSON MailDns where
    parseJSON = Aeson.withObject "dns" $ \o -> Aeson.genericParseJSON (options 4) (Aeson.Object (o <> KeyMap.fromList [(k, toJSON ([] :: [Text])) | k <- ["dkim", "other_texts", "replaces"]]))
instance ToJSON MailDns where toJSON = Aeson.genericToJSON (options 4)
instance FromJSON Dkim where parseJSON = Aeson.genericParseJSON (options 5)
instance ToJSON Dkim where toJSON = Aeson.genericToJSON (options 5)
instance FromJSON Dmarc where
    parseJSON = Aeson.withObject "dmarc" $ \o -> Aeson.genericParseJSON (options 6) (Aeson.Object (o <> KeyMap.fromList [("policy", "none")]))
instance ToJSON Dmarc where toJSON = Aeson.genericToJSON (options 6)
instance FromJSON GoogleZone where parseJSON = Aeson.genericParseJSON (options 7)
instance ToJSON GoogleZone where toJSON = Aeson.genericToJSON (options 7)

options :: Int -> Aeson.Options
options n = Aeson.defaultOptions{Aeson.fieldLabelModifier = drop n, Aeson.rejectUnknownFields = True, Aeson.omitNothingFields = True}

-------------------------------------------------------------------------------

{- | The records of a domain. The texts of others ('dns_other_texts') are not
among them: they are not this declaration's.
-}
mailRecords :: Text -> MailDns -> [DnsRecord]
mailRecords domain d =
    [DnsRecord at TXT (spfText d.dns_spf)]
        <> concat
            [ [DnsRecord (selectorName domain k) TXT t | Just t <- [k.dkim_txt]] <> [DnsRecord (selectorName domain k) CNAME n | Just n <- [k.dkim_cname]]
            | k <- d.dns_dkim
            ]
        <> [DnsRecord ("_dmarc." <> at) TXT (dmarcText d.dns_dmarc)]
  where
    at = normalizeName domain

selectorName :: Text -> Dkim -> Text
selectorName domain k = k.dkim_selector <> "._domainkey." <> normalizeName domain

-- | @~all@: what nobody declared is doubtful, and DMARC says what becomes of it.
spfText :: [Text] -> Text
spfText terms = Text.unwords (["v=spf1"] <> terms <> ["~all"])

{- | How many of the ten DNS lookups a receiver allows an SPF text its own words
take. An include's text has lookups as well, which count and are not here.
-}
spfLookups :: Text -> Int
spfLookups = length . filter looks . Text.words
  where
    looks t = Text.takeWhile (`notElem` (":/=" :: String)) (Text.toLower (Text.dropWhile (`elem` ("+-~?" :: String)) t)) `elem` ["include", "a", "mx", "ptr", "exists", "redirect"]

-- | @include:NAME@, @a@, @mx@, @a:NAME@, @mx:NAME@, @ip4:@ and @ip6:@ with an address or a network.
spfTermOk :: Text -> Bool
spfTermOk t = not (Text.any Char.isSpace t) && case Text.breakOn ":" t of
    ("a", "") -> True
    ("mx", "") -> True
    (word, rest)
        | word `elem` ["include", "a", "mx"] -> validName (Text.drop 1 rest) && not ("." `Text.isSuffixOf` rest)
        | word == "ip4" -> network 32 (isJust . parseIPv4) (Text.drop 1 rest)
        | word == "ip6" -> network 128 sixes (Text.drop 1 rest)
    _ -> False
  where
    -- a network wider than /8 (/16 of IPv6) is a mistake: half the world could send
    network most ok a = case Text.breakOn "/" a of
        (address, "") -> ok address
        (address, size) -> ok address && maybe False (\n -> n >= most `div` 8 + (if most == 32 then 4 else 0) && n <= (most :: Int)) (number (Text.drop 1 size))
    number n = if not (Text.null n) && Text.all Char.isDigit n && Text.length n <= 3 then readMaybe (Text.unpack n) else Nothing
    sixes a = Text.count ":" a >= 2 && Text.count "::" a <= 1 && Text.all (\c -> Char.isHexDigit c || c == ':') a && all ((<= 4) . Text.length) (Text.splitOn ":" a) && Text.count ":" a <= 7

-- | No @pct@: RFC 9989 took it out.
dmarcText :: Dmarc -> Text
dmarcText m = "v=DMARC1; p=" <> m.dmarc_policy <> "; rua=mailto:" <> m.dmarc_reports

-------------------------------------------------------------------------------

data DkimKey
    = -- | and how many bits it has
      Rsa Int
    | Ed25519
    deriving (Eq, Show)

-- | The key in a DKIM text, or what is wrong with the text.
dkimKey :: Text -> Either Text DkimKey
dkimKey t
    | take 1 tags /= [("v", "DKIM1")] = Left "does not begin with v=DKIM1"
    | any (null . drop 1) (map (Text.splitOn "=") (filter (not . Text.null) (map Text.strip (Text.splitOn ";" t)))) = Left "has a part that is not NAME=VALUE"
    | (_ : _ : _) <- [() | ("p", _) <- tags] = Left "has two keys (p=)"
    | otherwise = case Text.filter (not . Char.isSpace) <$> lookup "p" tags of
        Nothing -> Left "has no key (p=)"
        Just "" -> Left "has an empty key (p=), which says that the key was withdrawn"
        Just p -> case (maybe "rsa" id (lookup "k" tags), Base64.decode (Text.encodeUtf8 p)) of
            (_, Left _) -> Left "has a key (p=) that is not base64: was it copied whole, without quotes?"
            ("rsa", Right der) -> case rsaBits der of
                Nothing -> Left "has a key (p=) that is not an RSA public key: was it copied whole?"
                Just n
                    | n < 1024 -> Left ("has a key of " <> tshow n <> " bits, which receivers do not accept")
                    | otherwise -> Right (Rsa n)
            ("ed25519", Right raw)
                | ByteString.length raw == 32 -> Right Ed25519
                | otherwise -> Left "has a key (p=) that is not an Ed25519 public key"
            (k, _) -> Left ("has a key of an unknown kind (k=" <> k <> ")")
  where
    tags = [(Text.strip n, Text.strip (Text.drop 1 v)) | part <- Text.splitOn ";" t, let (n, v) = Text.breakOn "=" part, not (Text.null (Text.strip part))]

{- | The size of the modulus of an RSA public key in DER: in the envelope that
names its kind (what @openssl rsa -pubout@ writes and providers give), or bare.
'Nothing' for anything else, a key cut short included.
-}
rsaBits :: ByteString -> Maybe Int
rsaBits der = do
    (0x30, body, "") <- element der
    (first, _, rest) <- element body
    case first of
        0x02 -> bare body
        0x30 -> do
            (0x03, bits, "") <- element rest
            (0, key) <- ByteString.uncons bits
            (0x30, inner, "") <- element key
            bare inner
        _ -> Nothing
  where
    bare body = do
        (0x02, modulus, rest) <- element body
        (0x02, _, "") <- element rest
        (top, others) <- ByteString.uncons (ByteString.dropWhile (== 0) modulus)
        pure (8 * ByteString.length others + 8 - countLeadingZeros top)
    -- a tag, a length, that many bytes; and what follows
    element b = do
        (tag, afterTag) <- ByteString.uncons b
        (short, afterShort) <- ByteString.uncons afterTag
        (size, content) <-
            if short < 0x80
                then pure (fromIntegral short, afterShort)
                else do
                    let n = fromIntegral short - 0x80
                    if n < 1 || n > (3 :: Int) || ByteString.length afterShort < n
                        then Nothing
                        else pure (ByteString.foldl' (\acc x -> acc `shiftL` 8 .|. fromIntegral x) (0 :: Int) (ByteString.take n afterShort), ByteString.drop n afterShort)
        if ByteString.length content < size then Nothing else pure (tag, ByteString.take size content, ByteString.drop size content)

-------------------------------------------------------------------------------

-- | What is wrong with the records of a domain; empty when they can be published.
dnsProblems :: Text -> MailDns -> [Text]
dnsProblems domain d =
    concat
        [ ["spf names nobody who may send: at least the provider's include:NAME" | null d.dns_spf]
        , ["the SPF word " <> quoted t <> " is not include:NAME, a:NAME, mx:NAME, ip4:ADDRESS or ip6:ADDRESS" | t <- d.dns_spf, not (spfTermOk t)]
        , ["the SPF word " <> quoted t <> " is there twice" | t <- twice d.dns_spf]
        , ["the SPF text makes " <> tshow lookups <> " DNS lookups by itself, and receivers stop at 10" | lookups > 10]
        , ["dkim has no record of the provider's" | null d.dns_dkim]
        , concatMap selector d.dns_dkim
        , ["the DKIM selector " <> quoted s <> " is there twice" | s <- twice [Text.toLower k.dkim_selector | k <- d.dns_dkim]]
        , ["the DMARC policy " <> quoted m.dmarc_policy <> " is not none, quarantine or reject" | m.dmarc_policy `notElem` ["none", "quarantine", "reject"]]
        , ["the address for DMARC reports " <> quoted m.dmarc_reports <> " is not a plain NAME@DOMAIN" | not (mailbox m.dmarc_reports)]
        , ["the other text " <> quoted t <> " is a second SPF text, and receivers take two for an error: put its senders in spf" | t <- d.dns_other_texts, version t == Just "v=spf1"]
        , ["the text " <> quoted t <> " is declared both to stay and to be replaced" | t <- d.dns_other_texts, t `elem` d.dns_replaces]
        , concatMap recordProblems (mailRecords domain d <> [DnsRecord domain TXT t | t <- d.dns_other_texts])
        , ["the DNS server " <> quoted s <> " is not a name or an address" | Just s <- [d.dns_server], Text.null s || Text.any (\c -> not (Char.isAscii c && (Char.isAlphaNum c || c `elem` (".:-" :: String)))) s || "-" `Text.isPrefixOf` s]
        , concat [["the domain " <> domain <> " is not in Google's zone for " <> g.google_domain | not (("." <> normalizeName g.google_domain) `Text.isSuffixOf` ("." <> normalizeName domain))] | Just g <- [d.dns_google]]
        ]
  where
    m = d.dns_dmarc
    lookups = spfLookups (spfText d.dns_spf)
    selector :: Dkim -> [Text]
    selector k = case (k.dkim_txt, k.dkim_cname) of
        (Just t, Nothing) -> either (\why -> ["the DKIM text of the selector " <> quoted k.dkim_selector <> " " <> why]) (const []) (dkimKey t)
        (Nothing, Just _) -> []
        _ -> ["the DKIM selector " <> quoted k.dkim_selector <> " has not one of txt and cname"]
    twice :: [Text] -> [Text]
    twice xs = [x | (x : _ : _) <- group (sort xs)]
    quoted :: Text -> Text
    quoted t = "\"" <> t <> "\""

-- | What the owner should know and no program can settle.
dnsWarnings :: Text -> MailDns -> [Text]
dnsWarnings domain d =
    ["the SPF text makes " <> tshow lookups <> " of the 10 DNS lookups that receivers allow; what the included names look up counts too, and is not counted here (it takes the network)"]
        <> ["the DKIM key of the selector " <> k.dkim_selector <> " has " <> tshow n <> " bits: ask the provider for 2048" | k <- d.dns_dkim, Just t <- [k.dkim_txt], Right (Rsa n) <- [dkimKey t], n < 2048]
        <> ["DMARC reports go to another domain: " <> there <> " must say that it takes them, with the text \"v=DMARC1\" at " <> normalizeName domain <> "._report._dmarc." <> there | not (related there (normalizeName domain))]
  where
    lookups = spfLookups (spfText d.dns_spf)
    there = normalizeName (Text.drop 1 (Text.dropWhile (/= '@') d.dns_dmarc.dmarc_reports))
    related a b = a == b || ("." <> a) `Text.isSuffixOf` b || ("." <> b) `Text.isSuffixOf` a

-- | An address without a display name, quotes or anything DMARC or Postfix would read as more.
mailbox :: Text -> Bool
mailbox t = case Text.splitOn "@" t of
    [name, domain] -> not (Text.null name) && Text.length name <= 64 && Text.all plain name && validName domain && not ("." `Text.isSuffixOf` domain) && not (Text.any (== '_') domain)
    _ -> False
  where
    plain c = Char.isAsciiLower c || Char.isAsciiUpper c || Char.isDigit c || c `elem` ("._+-" :: String)

{- | The records as a zone file has them, a text cut in pieces of 255 characters
as DNS wants. Read back, the pieces are one text.
-}
forPasting :: Text -> MailDns -> Text
forPasting domain d =
    Text.unlines $
        ["; " <> w | w <- dnsWarnings domain d]
            <> [r.record_name <> ". 300 IN " <> tshow r.record_kind <> " " <> value r | r <- mailRecords domain d]
  where
    value :: DnsRecord -> Text
    value r = case r.record_kind of
        TXT -> txtRdata r.record_value
        CNAME -> normalizeName r.record_value <> "."

-------------------------------------------------------------------------------

{- | The record sets in Google's DNS, with what else may be at each. The domain's
own name is where others have texts too.
-}
googleSets :: GoogleZone -> Text -> MailDns -> [(RecordSet, Shared)]
googleSets g domain d = map set (mailRecords domain d)
  where
    zone = ManagedZone g.google_zone (Project g.google_project) g.google_domain ""
    set :: DnsRecord -> (RecordSet, Shared)
    set r = (RecordSet zone r.record_name (kind r.record_kind) 300 [r.record_value], Shared (others r) d.dns_replaces)
    others :: DnsRecord -> [Text]
    others r = if r.record_name == normalizeName domain then d.dns_other_texts else []
    kind TXT = CloudDns.TXT
    kind CNAME = CloudDns.CNAME

{- | The records in a zone that exists already. Whatever is at one of the names
and is declared nowhere is refused, never dropped ('sharedRecordSet').
-}
googleOp :: Reporter CloudDns.Report -> Track' (Binary "gcloud") -> Text -> MailDns -> Op
googleOp r gcloud domain d = case (dnsProblems domain d, d.dns_google) of
    ([], Just g) ->
        op "mail-dns-google" (deps [sharedRecordSet r gcloud rs shared | (rs, shared) <- googleSets g domain d]) $ \actions ->
            actions
                { help = "the SPF, DKIM and DMARC records of " <> domain <> " in Google's DNS"
                , notes = dnsWarnings domain d
                , ref = mkRef "mail-dns-google" domain
                }
    (ps, _) ->
        op "mail-dns-google-refused" nodeps $ \actions ->
            actions
                { help = "refuses an invalid declaration of mail records"
                , notes = why ps
                , ref = mkRef "mail-dns-google" domain
                , up = throwIO (userError (Text.unpack (Text.intercalate "; " (why ps))))
                }
  where
    why ps = if null ps then ["dns.google is not declared: the zone's project, zone and domain"] else ps

tshow :: (Show a) => a -> Text
tshow = Text.pack . show
