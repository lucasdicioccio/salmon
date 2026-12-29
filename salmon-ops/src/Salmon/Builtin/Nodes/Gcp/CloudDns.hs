{-# LANGUAGE OverloadedStrings #-}

{- | Cloud DNS: a managed zone, a read of the name servers Cloud DNS assigned
to it, and the record sets that go in it ('recordSet').

The zone is split from the records that go in it because two things need it
before any record exists. The assigned name servers are what an operator
enters at the registrar to delegate the domain, and until that is done
nothing in the zone is visible to the world -- delegation takes time to
propagate, so it is worth starting early. And a check that compares the
delegation the parent servers hand out with what the zone was assigned needs
exactly this set.

Like an external "Salmon.Builtin.Nodes.Gcp.Compute".@Address@, the name
servers cannot be known when the graph is /declared/: Cloud DNS picks them
(one of several shards, @ns-cloud-a1@ … @ns-cloud-e4@) at creation. So they
are an out-of-graph read, 'readNameServers', for a driver to use after the
pass that created the zone.

Enabling the API ('dnsApi') is the caller's dependency to declare, as with
every other node under "Salmon.Builtin.Nodes.Gcp".
-}
module Salmon.Builtin.Nodes.Gcp.CloudDns (
    dnsApi,
    ManagedZone (..),
    managedZone,
    readNameServers,
    ZoneDescription (..),
    parseZoneDescribe,
    interpretZoneDescribe,
    fqdn,

    -- * record sets
    RecordType (..),
    renderRecordType,
    RecordSet (..),
    recordSet,
    resolvedRecordSet,
    sharedRecordSet,
    Shared (..),
    sharedData,
    leftOnDown,
    recordSetProblems,
    RecordDescription (..),
    parseRecordDescribe,
    interpretRecordDescribe,
    recordUpCommand,
    renderRrdatas,
    txtRdata,
    txtContent,

    -- * mail exchangers
    MailExchanger (..),
    mxDatum,
    mxRecordSet,
    parseMxDatum,
    Report (..),
    CloudDnsCommand (..),
    cloudDnsCommand,
) where

import Control.Exception (throwIO)
import Data.Aeson (FromJSON (..), eitherDecodeStrict', withObject, (.!=), (.:), (.:?))
import Data.ByteString (ByteString)
import Data.Char (isDigit, isSpace)
import Data.List (sort)
import Data.Text (Text)
import qualified Data.Text as Text
import GHC.IO.Exception (ExitCode (..))
import System.Process.ByteString (readCreateProcessWithExitCode)

import Salmon.Op.KeptAtShutdown (keptAtShutdown)
import Salmon.Actions.UpDown (CheckResult (..))
import Salmon.Builtin.Extension
import Salmon.Builtin.Nodes.Binary (Binary, Command (..), withBinary)
import qualified Salmon.Builtin.Nodes.Binary as Binary
import Salmon.Builtin.Nodes.Gcp.Core (Project (..), gcloudProc, withProject)
import qualified Salmon.Builtin.Nodes.Gcp.Core as Core
import Salmon.Op.Ref
import Salmon.Op.Track
import Salmon.Reporter

-------------------------------------------------------------------------------

data Report
    = RunCloudDnsCommand !CloudDnsCommand !Binary.Report
    deriving (Show)

-- | The API a project needs enabled before any zone can be created.
dnsApi :: Text
dnsApi = "dns.googleapis.com"

-------------------------------------------------------------------------------

{- | A public Cloud DNS managed zone.

'zoneName' is the resource's name within the project (what every later
@gcloud dns@ command addresses); 'zoneDnsName' is the domain it is
authoritative for, with or without the trailing dot.
-}
data ManagedZone = ManagedZone
    { zoneName :: Text
    , zoneProject :: Project
    , zoneDnsName :: Text
    , zoneDescription :: Text
    -- ^ @gcloud dns managed-zones create@ requires one
    }
    deriving (Eq, Show)

-- | A DNS name as Cloud DNS spells it: lower-case, with the trailing dot.
fqdn :: Text -> Text
fqdn name = Text.dropWhileEnd (== '.') (Text.toLower (Text.strip name)) <> "."

{- | Idempotently creates a public managed zone.

* 'check': describes the zone; 'Success' if it exists /for the declared DNS
  name/. A zone of that name serving another domain is a 'Failure' naming
  both, and @up@ then fails on gcloud's "already exists" rather than taking
  the zone over: a zone's DNS name cannot be changed, and deleting somebody
  else's zone to make room is not this node's call.
* 'up': creates the zone.
* 'down': deletes it, if it is there. Cloud DNS refuses to delete a zone
  that still holds records other than its own apex @NS@ and @SOA@, so record
  nodes declared on top of the zone have to go down first -- which is what
  depending on this node gets them.

The 'ref' is keyed on the project and the zone's name, not on the DNS name:
that pair is the effect site.
-}
managedZone :: Reporter Report -> Track' (Binary "gcloud") -> ManagedZone -> Op
managedZone r gcloudTrack zone =
    withBinary gcloudTrack cloudDnsCommand (ZonesCreate zone) $ \create ->
        withBinary gcloudTrack cloudDnsCommand (ZonesDelete zone) $ \delete ->
            op "gcp-dns-zone" nodeps $ \actions ->
                actions
                    { help = Text.unwords ["creates Cloud DNS zone", zone.zoneName, "for", fqdn zone.zoneDnsName]
                    , ref = mkRef "gcp-dns-zone" (zone.zoneProject.projectId, zone.zoneName)
                    , up = Core.retryingIO Core.afterEnableRetries Core.afterEnableDelay (create (rFor (ZonesCreate zone)))
                    , -- a zone of that name serving another domain reads
                      -- 'Failure' here too, so it is left alone
                      down = Core.downIfPresent checkZone (delete (rFor (ZonesDelete zone)))
                    , check = checkZone
                    , dynamics = [keptAtShutdown]
                    }
  where
    rFor cmd = contramap (RunCloudDnsCommand cmd) r

    checkZone :: IO CheckResult
    checkZone = do
        (code, out) <- describeZone zone
        pure $ interpretZoneDescribe zone code out

describeZone :: ManagedZone -> IO (ExitCode, ByteString)
describeZone zone = do
    (code, out, _err) <-
        readCreateProcessWithExitCode (prepare cloudDnsCommand (ZonesDescribe zone)) ""
    pure (code, out)

{- | The name servers Cloud DNS assigned to the zone, in the order it lists
them and with their trailing dots. 'Nothing' when the zone does not exist
(or its description could not be read).

Out of graph, like "Salmon.Builtin.Nodes.Gcp.Compute".@readAddress@: these
are what goes to the registrar, and what a delegation check compares against.
-}
readNameServers :: ManagedZone -> IO (Maybe [Text])
readNameServers zone = do
    (code, out) <- describeZone zone
    pure $ case (code, parseZoneDescribe out) of
        (ExitSuccess, Right desc) | not (null desc.describedNameServers) -> Just desc.describedNameServers
        _ -> Nothing

-------------------------------------------------------------------------------

-- | What this module reads of @gcloud dns managed-zones describe --format json@.
data ZoneDescription = ZoneDescription
    { describedDnsName :: Text
    , describedNameServers :: [Text]
    }
    deriving (Eq, Show)

instance FromJSON ZoneDescription where
    parseJSON = withObject "ManagedZone" $ \o ->
        ZoneDescription <$> o .: "dnsName" <*> o .:? "nameServers" .!= []

parseZoneDescribe :: ByteString -> Either String ZoneDescription
parseZoneDescribe = eitherDecodeStrict'

{- | The verdict drawn from @gcloud dns managed-zones describe@'s exit code
and JSON output, split out for testability.
-}
interpretZoneDescribe :: ManagedZone -> ExitCode -> ByteString -> CheckResult
interpretZoneDescribe zone (ExitFailure _) _ =
    Failure ("DNS zone not found: " <> zone.zoneName)
interpretZoneDescribe zone ExitSuccess out =
    case parseZoneDescribe out of
        -- it answered, and what it said could not be read: cannot tell
        Left _ -> Unknown
        Right desc
            | fqdn desc.describedDnsName == fqdn zone.zoneDnsName -> Success
            | otherwise ->
                Failure
                    ( Text.unwords
                        [ "DNS zone"
                        , zone.zoneName
                        , "exists for"
                        , fqdn desc.describedDnsName <> ","
                        , "not for"
                        , fqdn zone.zoneDnsName
                        ]
                    )

-------------------------------------------------------------------------------
-- Record sets

-- | The record types this module writes.
data RecordType = A | AAAA | CNAME | TXT | MX
    deriving (Eq, Ord, Show)

renderRecordType :: RecordType -> Text
renderRecordType = Text.pack . show

{- | A record set: every record of one type at one name.

'recordName' is the full name (@www.example.org@, with or without the
trailing dot), not a label relative to the zone. 'recordData' is one entry
per record, in the type's own terms:

* 'A', 'AAAA': an address literal;
* 'CNAME': the one target name (the trailing dot is added);
* 'TXT': the text itself, /unquoted/ -- quoting, escaping and the split into
  255-character strings that the wire format wants are 'txtRdata''s job;
* 'MX': a preference and a mail server's name, @"10 mail.example.org"@ (the
  trailing dot is added). 'mxDatum' writes one from a 'MailExchanger', and
  'mxRecordSet' a whole record set from a list of them.
-}
data RecordSet = RecordSet
    { recordZone :: ManagedZone
    , recordName :: Text
    , recordType :: RecordType
    , recordTtl :: Int
    -- ^ seconds
    , recordData :: [Text]
    }
    deriving (Eq, Show)

{- | Idempotently makes a record set hold exactly the declared data.

* 'check': describes the record set and compares its TTL and data with what
  is declared (as a set: Cloud DNS does not promise an order). Absent, or
  holding anything else, is a 'Failure' saying which; a declaration that
  cannot be written ('recordSetProblems') is a 'Failure' too.
* 'up': creates the record set, or updates it in place when one already
  exists at that name and type -- so a changed address is a rewrite of this
  node, and a record made by hand is taken over. That is deliberate, and the
  opposite of what 'managedZone' does with a zone it did not make: the name
  and type are the effect site and can hold only one set, so "declared" has
  to mean "this is what it holds".
* 'down': deletes the record set at that name and type if there is one,
  whatever it holds, for the same reason (and because the zone under it
  cannot be deleted while it is there).

The node has no dependencies of its own: the zone may be one this graph
declares ('managedZone', which the caller then puts underneath with
@inject@ -- and must, for @down@ to be ordered) or one that already exists.

The 'ref' is keyed on project, zone, name and type; TTL and data ride in
'notes', so a re-declaration with another address is a changed node under
@run serve@.
-}
recordSet :: Reporter Report -> Track' (Binary "gcloud") -> RecordSet -> Op
recordSet r gcloudTrack rs =
    recordSetNode r gcloudTrack rs (pure (Just rs.recordData)) $
        [ "ttl " <> Text.pack (show rs.recordTtl)
        , Text.unwords (sort (map (normalizeDatum rs.recordType) rs.recordData))
        ]

{- | 'recordSet' for data that cannot be known when the graph is declared --
the address GCP picked for a balancer or a reserved IP, which exists only
after the node that makes it has run. The data is read by the given action
each time the node is checked or brought up; 'recordData' of the argument is
not read.

'Nothing' means "not readable yet": the 'check' then answers 'Unknown' and
@up@ throws. Put the node that makes the value underneath this one.

What the 'notes' cannot say here is the data, so under @run serve@ a change
of the resolved value is noticed by this node's 'check', not by a
re-declaration.
-}
resolvedRecordSet :: Reporter Report -> Track' (Binary "gcloud") -> RecordSet -> IO (Maybe [Text]) -> Op
resolvedRecordSet r gcloudTrack rs resolve =
    recordSetNode r gcloudTrack rs resolve ["ttl " <> Text.pack (show rs.recordTtl), "data resolved when applied"]

recordSetNode :: Reporter Report -> Track' (Binary "gcloud") -> RecordSet -> IO (Maybe [Text]) -> [Text] -> Op
recordSetNode r gcloudTrack rs0 resolve noteLines =
    withBinary gcloudTrack cloudDnsCommand (RecordSetsDelete rs0) $ \delete ->
        op "gcp-dns-record" nodeps $ \actions ->
            actions
                { help = Text.unwords ["sets DNS record", renderRecordType rs0.recordType, fqdn rs0.recordName, "in zone", rs0.recordZone.zoneName]
                , notes = noteLines
                , ref =
                    mkRef
                        "gcp-dns-record"
                        ( rs0.recordZone.zoneProject.projectId
                        , rs0.recordZone.zoneName
                        , fqdn rs0.recordName
                        , renderRecordType rs0.recordType
                        )
                , up = bringUp
                , down = do
                    (code, _out) <- describeRecord rs0
                    case code of
                        ExitSuccess -> delete (rFor (RecordSetsDelete rs0))
                        ExitFailure _ -> pure ()
                , check = checkRecord
                }
  where
    rFor cmd = contramap (RunCloudDnsCommand cmd) r

    resolved :: IO (Maybe RecordSet)
    resolved = fmap (\ds -> rs0{recordData = ds}) <$> resolve

    checkRecord :: IO CheckResult
    checkRecord = do
        mrs <- resolved
        case mrs of
            Nothing -> pure Unknown
            Just rs -> do
                (code, out) <- describeRecord rs
                pure $ interpretRecordDescribe rs code out

    bringUp :: IO ()
    bringUp = do
        mrs <- resolved
        rs <- case mrs of
            Nothing -> throwIO (userError ("the data for DNS record " <> Text.unpack (fqdn rs0.recordName) <> " could not be read"))
            Just rs -> pure rs
        case recordSetProblems rs of
            [] -> pure ()
            problems -> throwIO (userError (Text.unpack (problemText rs problems)))
        Core.retryingIO Core.afterEnableRetries Core.afterEnableDelay $ do
            (code, _out) <- describeRecord rs
            let cmd = recordUpCommand rs code
            Binary.untrackedExec cloudDnsCommand cmd "" (rFor cmd)

-- | What else is known to be, or to have been, at a record set's name and type.
data Shared = Shared
    { sharedOthers :: [Text]
    -- ^ somebody else's data, which stays: a proof of ownership, for one
    , sharedReplaces :: [Text]
    -- ^ data that may go: what this declaration held before a change
    }
    deriving (Eq, Show)

{- | 'recordSet' for a name that others write to as well, such as a domain's own
TXT records. Cloud DNS can only replace the whole set, so data that is there
and declared nowhere is never dropped: @check@ and @up@ refuse and show it.
It is then declared as one of 'sharedOthers' or 'sharedReplaces'.

@down@ takes 'recordData' out and leaves the rest, declared or not.

gcloud has no "only if unchanged": data that somebody adds between the
reading and the writing, a second or two, is lost.
-}
sharedRecordSet :: Reporter Report -> Track' (Binary "gcloud") -> RecordSet -> Shared -> Op
sharedRecordSet r gcloudTrack ours shared = amendNode guarded (recordSet r gcloudTrack whole)
  where
    whole = ours{recordData = ours.recordData <> filter (`notElem` ours.recordData) shared.sharedOthers}
    label = Text.unwords [renderRecordType ours.recordType, fqdn ours.recordName]

    guarded :: Extension -> Extension
    guarded ext =
        ext
            { notes =
                ext.notes
                    <> ["stays: " <> t | t <- shared.sharedOthers]
                    <> ["may be replaced: " <> t | t <- shared.sharedReplaces]
                    <> ["refuses to drop anything else that is there"]
            , check = do
                live <- readLive
                case live of
                    There rd | Left why <- sharedData ours shared rd.describedRrdatas -> pure (Failure (label <> ": " <> why))
                    Unreadable -> pure Unknown
                    _ -> ext.check
            , up = do
                live <- readLive
                case live of
                    There rd -> either (refuse . ((label <> ": ") <>)) (const ext.up) (sharedData ours shared rd.describedRrdatas)
                    Unreadable -> refuse (label <> ": what is there could not be read, so it is not replaced")
                    -- should it be there after all, gcloud refuses to create it
                    NotThere -> write (RecordSetsCreate whole)
            , down = do
                live <- readLive
                case live of
                    NotThere -> pure ()
                    Unreadable -> refuse (label <> ": what is there could not be read, so it is left")
                    There rd
                        | rest == rd.describedRrdatas -> pure ()
                        | null rest -> write (RecordSetsDelete ours)
                        | any (not . survives) rest -> refuse (label <> ": holds a text that is not plain ASCII, which would not survive being written again. Nothing was changed: take this declaration's out by hand")
                        | otherwise -> write (RecordSetsUpdate ours{recordTtl = rd.describedTtl, recordData = map (normalizeRdata ours.recordType) rest})
                      where
                        rest = leftOnDown ours rd.describedRrdatas
            }

    write cmd = case recordSetProblems whole of
        [] -> Binary.untrackedExec cloudDnsCommand cmd "" (contramap (RunCloudDnsCommand cmd) r)
        problems -> refuse (problemText whole problems)
    refuse = throwIO . userError . Text.unpack

    readLive :: IO Live
    readLive = do
        (code, out) <- describeRecord ours
        pure $ case (code, parseRecordDescribe out) of
            (ExitFailure _, _) -> NotThere
            (ExitSuccess, Right rd) -> There rd
            (ExitSuccess, Left _) -> Unreadable

data Live = NotThere | Unreadable | There RecordDescription

{- | The data to write over the record data Cloud DNS reports, or why not: it
has some that no field of the declaration speaks of.
-}
sharedData :: RecordSet -> Shared -> [Text] -> Either Text [Text]
sharedData ours shared live = case [t | raw <- live, let t = normalizeRdata ours.recordType raw, t `notElem` known || not (survives raw)] of
    [] -> Right (map wanted ours.recordData <> [t | t <- map wanted shared.sharedOthers, t `notElem` map wanted ours.recordData])
    unknown ->
        Left . Text.unwords $
            [ "there is already"
            , quoted unknown <> ","
            , "which is not declared and would be lost for"
            , quoted (map wanted ours.recordData) <> "."
            , "Nothing was changed: declare it as another's text, to stay, or as one to replace"
            ]
  where
    wanted = normalizeDatum ours.recordType
    known = map wanted (ours.recordData <> shared.sharedOthers <> shared.sharedReplaces)
    quoted = Text.intercalate " and " . map (\t -> "\"" <> t <> "\"")

-- | Bytes outside ASCII are reported as @\\DDD@, which 'txtContent' does not read.
survives :: Text -> Bool
survives = go . Text.unpack
  where
    go ('\\' : c : rest) = not (isDigit c) && go rest
    go (_ : rest) = go rest
    go [] = True

-- | What 'sharedRecordSet' leaves of the record data Cloud DNS reports: all but its own.
leftOnDown :: RecordSet -> [Text] -> [Text]
leftOnDown ours = filter ((`notElem` map (normalizeDatum ours.recordType) ours.recordData) . normalizeRdata ours.recordType)

describeRecord :: RecordSet -> IO (ExitCode, ByteString)
describeRecord rs = do
    (code, out, _err) <-
        readCreateProcessWithExitCode (prepare cloudDnsCommand (RecordSetsDescribe rs)) ""
    pure (code, out)

{- | What @up@ runs, given whether @describe@ found a record set at that name
and type: there is no "set" verb, @create@ fails on one that exists and
@update@ on one that does not.
-}
recordUpCommand :: RecordSet -> ExitCode -> CloudDnsCommand
recordUpCommand rs ExitSuccess = RecordSetsUpdate rs
recordUpCommand rs (ExitFailure _) = RecordSetsCreate rs

{- | Why a declared record set cannot be written, if it cannot. Checked
before anything is sent, since Cloud DNS's own refusals come back after the
retries and say less.
-}
recordSetProblems :: RecordSet -> [Text]
recordSetProblems rs =
    ["it has no data" | null rs.recordData]
        <> ["a CNAME has exactly one target" | rs.recordType == CNAME, length rs.recordData /= 1]
        <> ["a CNAME cannot sit at the zone's apex" | rs.recordType == CNAME, name == apex]
        <> [name <> " is not in " <> apex | name /= apex, not (("." <> apex) `Text.isSuffixOf` name)]
        <> ["the TTL is negative" | rs.recordTtl < 0]
        <> (if rs.recordType == MX then mxProblems rs.recordData else [])
  where
    name = fqdn rs.recordName
    apex = fqdn rs.recordZone.zoneDnsName

{- | A mail exchanger: the preference (lower is tried first) and the name of
the server. An MX record set holds several, at the zone's apex or at a
subdomain alike.

The server is a name, never an address, and what it names must have an
address record of its own: neither is checked here, since the name is usually
in somebody else's zone. A lone @MailExchanger 0 "."@ is the "null MX" of RFC
7505, a domain declaring that it takes no mail.
-}
data MailExchanger = MailExchanger
    { mxPreference :: Int
    , mxHost :: Text
    }
    deriving (Eq, Ord, Show)

-- | A mail exchanger as one entry of 'recordData'.
mxDatum :: MailExchanger -> Text
mxDatum mx = Text.pack (show mx.mxPreference) <> " " <> fqdn mx.mxHost

-- | The MX record set of a name: its mail exchangers, in any order.
mxRecordSet :: ManagedZone -> Text -> Int -> [MailExchanger] -> RecordSet
mxRecordSet zone name ttl exchangers = RecordSet zone name MX ttl (map mxDatum exchangers)

{- | Reads one entry of an MX record set, declared or as Cloud DNS reports
it: a preference in decimal, whitespace, one name. The name comes back with
its trailing dot and in lower case, so two spellings of one exchanger are
equal. 'Nothing' for anything else.
-}
parseMxDatum :: Text -> Maybe MailExchanger
parseMxDatum datum = case Text.words datum of
    [preference, host]
        | not (Text.null preference)
        , Text.all isDigit preference
        , Text.length preference <= 5 ->
            Just (MailExchanger (read (Text.unpack preference)) (fqdn host))
    _ -> Nothing

mxProblems :: [Text] -> [Text]
mxProblems datums =
    concatMap problem datums
        <> [ "the same mail server is listed twice: " <> h
           | h <- duplicates [mx.mxHost | Just mx <- parsed]
           ]
        <> [ "a null MX (\".\") must be the only one, with preference 0"
           | any (\mx -> mx.mxHost == ".") exchangers
           , exchangers /= [MailExchanger 0 "."]
           ]
  where
    parsed = map parseMxDatum datums
    exchangers = [mx | Just mx <- parsed]
    duplicates xs = [x | (x, n) <- counted (sort xs), n > (1 :: Int)]
    counted [] = []
    counted (x : xs) = (x, 1 + length (takeWhile (== x) xs)) : counted (dropWhile (== x) xs)
    problem datum = case parseMxDatum datum of
        Nothing -> ["an MX is a preference and a server name (\"10 mail.example.org\"), not \"" <> Text.strip datum <> "\""]
        Just mx ->
            ["the MX preference " <> Text.pack (show mx.mxPreference) <> " is above 65535" | mx.mxPreference > 65535]
                <> [ "an MX names a server, not an address: " <> mx.mxHost
                   | looksLikeAddress mx.mxHost
                   ]
    -- an IPv4 literal, or anything with a colon: neither is a host name
    looksLikeAddress h =
        Text.any (== ':') h
            || (h /= "." && Text.all (\c -> isDigit c || c == '.') h)

problemText :: RecordSet -> [Text] -> Text
problemText rs problems =
    Text.unwords ["DNS record", renderRecordType rs.recordType, fqdn rs.recordName, "cannot be written:"]
        <> " "
        <> Text.intercalate "; " problems

-- | What this module reads of @gcloud dns record-sets describe --format json@.
data RecordDescription = RecordDescription
    { describedTtl :: Int
    , describedRrdatas :: [Text]
    }
    deriving (Eq, Show)

instance FromJSON RecordDescription where
    parseJSON = withObject "ResourceRecordSet" $ \o ->
        RecordDescription <$> o .: "ttl" <*> o .:? "rrdatas" .!= []

parseRecordDescribe :: ByteString -> Either String RecordDescription
parseRecordDescribe = eitherDecodeStrict'

{- | The verdict drawn from @gcloud dns record-sets describe@'s exit code and
JSON output, split out for testability.

The reasons quote the record's data: DNS records are public.
-}
interpretRecordDescribe :: RecordSet -> ExitCode -> ByteString -> CheckResult
interpretRecordDescribe rs code out
    | problems@(_ : _) <- recordSetProblems rs = Failure (problemText rs problems)
    | ExitFailure _ <- code = Failure (Text.unwords ["DNS record not found:", label])
    | otherwise = case parseRecordDescribe out of
        -- it answered, and what it said could not be read: cannot tell
        Left _ -> Unknown
        Right desc
            | live desc /= wanted ->
                Failure (Text.unwords ["DNS record", label, "holds", shown (live desc) <> ",", "not", shown wanted])
            | desc.describedTtl /= rs.recordTtl ->
                Failure
                    ( Text.unwords
                        ["DNS record", label, "has TTL", Text.pack (show desc.describedTtl) <> ",", "not", Text.pack (show rs.recordTtl)]
                    )
            | otherwise -> Success
  where
    label = Text.unwords [renderRecordType rs.recordType, fqdn rs.recordName]
    wanted = sort (map (normalizeDatum rs.recordType) rs.recordData)
    live :: RecordDescription -> [Text]
    live desc = sort (map (normalizeRdata rs.recordType) desc.describedRrdatas)
    shown = Text.intercalate ", "

-- | A declared datum, in the form two equal records compare equal in.
normalizeDatum :: RecordType -> Text -> Text
normalizeDatum A = Text.strip
normalizeDatum AAAA = Text.toLower . Text.strip
normalizeDatum CNAME = fqdn
normalizeDatum TXT = id
-- what does not read as an MX is kept (and refused by 'recordSetProblems')
normalizeDatum MX = \d -> maybe (Text.unwords (Text.split isSpace (Text.strip d))) mxDatum (parseMxDatum d)

-- | The same form, from what Cloud DNS reports (a TXT comes back quoted).
normalizeRdata :: RecordType -> Text -> Text
normalizeRdata TXT = txtContent
normalizeRdata t = normalizeDatum t

-- | A declared datum as it is handed to gcloud.
datumRdata :: RecordType -> Text -> Text
datumRdata TXT = txtRdata
datumRdata t = normalizeDatum t

{- | A TXT record's text as record data: double-quoted, with @\\@ and @"@
escaped, and split into strings of at most 255 characters (the limit is in
bytes on the wire, so this is exact for ASCII only). Unquoted, gcloud would
split the text into one string per space.
-}
txtRdata :: Text -> Text
txtRdata t = Text.unwords (map quote (chunks t))
  where
    chunks x
        | Text.length x <= 255 = [x]
        | otherwise = Text.take 255 x : chunks (Text.drop 255 x)
    quote x = "\"" <> Text.concatMap escape x <> "\""
    escape '"' = "\\\""
    escape '\\' = "\\\\"
    escape c = Text.singleton c

{- | The text a TXT record's data stands for: its quoted strings unescaped
and concatenated, which is what a resolver's client reads. Inverse of
'txtRdata'; data that is not quoted at all is taken as it is.
-}
txtContent :: Text -> Text
txtContent = Text.pack . outside . Text.unpack . Text.strip
  where
    outside [] = []
    outside ('"' : rest) = inside rest
    outside (c : rest)
        | c == ' ' && startsQuoted rest = outside rest
        | otherwise = c : outside rest
    inside [] = []
    inside ('\\' : c : rest) = c : inside rest
    inside ('"' : rest) = outside rest
    inside (c : rest) = c : inside rest
    startsQuoted rest = case dropWhile (== ' ') rest of
        ('"' : _) -> True
        _ -> False

{- | The value of @--rrdatas@, which gcloud reads as a list. Its separator is
a comma unless the value starts with @^DELIM^@ (see @gcloud topic escaping@),
so a datum holding a comma -- an SPF or DKIM TXT, typically -- moves the
whole list to the first separator none of the data contains.
-}
renderRrdatas :: [Text] -> Text
renderRrdatas rdatas
    | sep == "," = Text.intercalate sep rdatas
    | otherwise = "^" <> sep <> "^" <> Text.intercalate sep rdatas
  where
    free d = not (any (d `Text.isInfixOf`) rdatas)
    singles = [",", ";", "|", "#", "~", "%", "@", "!"]
    -- total: only finitely many runs of "|" can occur in the data
    sep = case filter free singles of
        d : _ -> d
        [] -> until free (<> "|") "||"

-------------------------------------------------------------------------------

data CloudDnsCommand
    = ZonesCreate ManagedZone
    | ZonesDescribe ManagedZone
    | ZonesDelete ManagedZone
    | RecordSetsCreate RecordSet
    | RecordSetsUpdate RecordSet
    | RecordSetsDescribe RecordSet
    | RecordSetsDelete RecordSet
    deriving (Show)

cloudDnsCommand :: Command "gcloud" CloudDnsCommand
cloudDnsCommand = Command $ \cmd -> case cmd of
    ZonesCreate z ->
        gcloudProc $
            withProject z.zoneProject
                [ "dns"
                , "managed-zones"
                , "create"
                , Text.unpack z.zoneName
                , "--dns-name"
                , Text.unpack (fqdn z.zoneDnsName)
                , "--description"
                , Text.unpack z.zoneDescription
                , "--visibility"
                , "public"
                ]
    ZonesDescribe z ->
        gcloudProc $
            withProject z.zoneProject
                [ "dns"
                , "managed-zones"
                , "describe"
                , Text.unpack z.zoneName
                , "--format"
                , "json"
                ]
    ZonesDelete z ->
        gcloudProc $
            withProject z.zoneProject
                [ "dns"
                , "managed-zones"
                , "delete"
                , Text.unpack z.zoneName
                , "--quiet"
                ]
    RecordSetsCreate rs -> gcloudProc (writeRecord "create" rs)
    RecordSetsUpdate rs -> gcloudProc (writeRecord "update" rs)
    RecordSetsDescribe rs -> gcloudProc (addressRecord "describe" rs <> ["--format", "json"])
    RecordSetsDelete rs -> gcloudProc (addressRecord "delete" rs)
  where
    writeRecord :: String -> RecordSet -> [String]
    writeRecord verb rs =
        addressRecord verb rs
            <> [ "--ttl"
               , show rs.recordTtl
               , -- one argument with "=": a TXT's data starts with a quote and
                 -- may hold anything, and must not be read as a flag
                 "--rrdatas=" <> Text.unpack (renderRrdatas (map (datumRdata rs.recordType) rs.recordData))
               ]
    addressRecord :: String -> RecordSet -> [String]
    addressRecord verb rs =
        withProject rs.recordZone.zoneProject
            [ "dns"
            , "record-sets"
            , verb
            , Text.unpack (fqdn rs.recordName)
            , "--zone"
            , Text.unpack rs.recordZone.zoneName
            , "--type"
            , Text.unpack (renderRecordType rs.recordType)
            ]
