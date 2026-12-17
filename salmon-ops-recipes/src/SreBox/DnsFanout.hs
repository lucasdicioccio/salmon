{-# LANGUAGE DeriveGeneric #-}

{- | One DNS name answering with several A records: the "DNS fan-out" in front
of several load-balancer instances (@specs/pg-ha-control-plane.md@, §6).
Clients pick among the addresses (round-robin, and a client that fails one
address usually tries the next); nothing here decides an instance is dead.

Pure: a 'Fanout' is validated and rendered two ways, and the nodes that
publish the result are the existing ones.

* For microdns, as lines of its zone file ('zoneWithFanouts'), which microdns
  answers together (one @A@ per line, every line of the name in the answer).
  microdns reads its zone once, at start: a caller whose fan-out can change
  sets 'SreBox.MicroDNS.unit_watch_zone' so a changed zone restarts it.
  The /dynamic/ registration ('SreBox.DNSRegistration', @POST
  /register/auto/NAME@) cannot fan out: microdns keeps one dynamic record per
  name and each registration replaces the previous one, so several boxes
  registering one name would take turns, not add up. A fan-out name is not
  registered dynamically.
* For Cloud DNS, as one record set holding every address
  ('cloudDnsRecordSet', for 'Salmon.Builtin.Nodes.Gcp.CloudDns.recordSet'),
  whose @check@ compares the data as a set.

Both renderings are canonical: the addresses are sorted (numerically) and
deduplicated, so the order the instances are listed in, or one listed twice,
changes nothing that is rendered, and nothing restarts for it.

'FrontLb' is the same thing seen from the load balancers: every instance
runs 'Salmon.Builtin.Nodes.Nginx.setup' with the one shared config
('frontInstances'), and the fan-out lists their addresses ('frontFanout').
-}
module SreBox.DnsFanout (
    -- * Fan-out
    Fanout (..),
    fanoutName,
    fanoutProblems,
    fanoutAddresses,
    fanoutsProblems,

    -- * microdns zone lines
    zoneLines,
    zoneWithFanouts,

    -- * Cloud DNS
    cloudDnsRecordSet,

    -- * IPv4 addresses
    IPv4 (..),
    parseIPv4,
    renderIPv4,

    -- * Load-balancer instances behind one name
    LbInstance (..),
    FrontLb (..),
    frontFanout,
    frontProblems,
    frontInstances,
) where

import Data.Aeson (FromJSON, ToJSON)
import Data.Char (isAsciiLower, isAsciiUpper, isDigit)
import Data.List (nub, sort)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Read as Text
import Data.Word (Word8)
import GHC.Generics (Generic)

import qualified Salmon.Builtin.Nodes.Gcp.CloudDns as CloudDns
import qualified Salmon.Builtin.Nodes.Nginx as Nginx
import SreBox.MicroDNS (DNSName)

-------------------------------------------------------------------------------

-- | One name, published with one A record per address.
data Fanout
    = Fanout
    { fanout_name :: DNSName
    -- ^ e.g. @app.example.com@ (a trailing dot is added when rendered); a
    -- leftmost @*@ label makes it a wildcard, as microdns and Cloud DNS read one
    , fanout_addresses :: [Text]
    -- ^ IPv4 addresses, dotted decimal; order and repeats do not matter
    }
    deriving (Eq, Show, Generic)

instance FromJSON Fanout
instance ToJSON Fanout

-- | The name as rendered: lower case, with a trailing dot.
fanoutName :: Fanout -> DNSName
fanoutName f = CloudDns.fqdn f.fanout_name

{- | What prevents rendering the fan-out; empty when it renders. The text is
public (DNS names and addresses are).
-}
fanoutProblems :: Fanout -> [Text]
fanoutProblems f =
    nameProblems f.fanout_name
        <> ["no address for " <> shownName | null f.fanout_addresses]
        <> [ "not an IPv4 address (for " <> shownName <> "): " <> a
           | a <- f.fanout_addresses
           , Nothing <- [parseIPv4 a]
           ]
  where
    shownName = fanoutName f

nameProblems :: DNSName -> [Text]
nameProblems raw
    | Text.null stripped = ["an empty name"]
    | otherwise =
        [ "an empty label in " <> raw | any Text.null labels ]
            <> [ "a label longer than 63 characters in " <> raw | any ((> 63) . Text.length) labels ]
            <> [ "a name longer than 253 characters: " <> raw | Text.length stripped > 253 ]
            <> [ "a character that is not a letter, digit, '-' or '_' in " <> raw
               | any (Text.any (not . labelChar)) (dropWildcard labels)
               ]
            <> [ "a '*' that is not the whole leftmost label in " <> raw
               | any (Text.isInfixOf "*") (dropWildcard labels)
               ]
  where
    stripped = Text.dropWhileEnd (== '.') (Text.strip raw)
    labels = Text.splitOn "." stripped
    dropWildcard ("*" : rest) = rest
    dropWildcard ls = ls
    labelChar c = isAsciiLower c || isAsciiUpper c || isDigit c || c == '-' || c == '_' || c == '*'

{- | The addresses, canonical: numerically sorted and deduplicated. The ones
that do not parse are left out ('fanoutProblems' names them).
-}
fanoutAddresses :: Fanout -> [IPv4]
fanoutAddresses f = Set.toAscList (Set.fromList [ip | Just ip <- map parseIPv4 f.fanout_addresses])

{- | 'fanoutProblems' of each, and any name declared by two fan-outs: one name
is one effect site, and which of two address lists it should hold is not
something to guess (list both instances' addresses in one 'Fanout').
-}
fanoutsProblems :: [Fanout] -> [Text]
fanoutsProblems fs =
    concatMap fanoutProblems fs
        <> ["two fan-outs for " <> n | n <- nub names, length (filter (== n) names) > 1]
  where
    names = map fanoutName fs

-------------------------------------------------------------------------------

{- | The fan-out as microdns zone lines: a comment naming it, then
@A name. address@ per address, canonical order.
-}
zoneLines :: Fanout -> Either [Text] [Text]
zoneLines f = case fanoutProblems f of
    [] ->
        Right $
            ("-- salmon fan-out: " <> fanoutName f)
                : ["A " <> fanoutName f <> " " <> renderIPv4 ip | ip <- fanoutAddresses f]
    ps -> Left ps

{- | A zone file with the fan-outs' lines appended. No fan-out is the zone
exactly as given, so a caller that adds none renders what it rendered.
-}
zoneWithFanouts :: [Fanout] -> Text -> Either [Text] Text
zoneWithFanouts [] base = Right base
zoneWithFanouts fs base = case fanoutsProblems fs of
    [] -> do
        ls <- concat <$> traverse zoneLines fs
        pure (separated <> Text.unlines ls)
    ps -> Left ps
  where
    separated
        | Text.null base = ""
        | "\n" `Text.isSuffixOf` base = base
        | otherwise = base <> "\n"

-------------------------------------------------------------------------------

{- | The fan-out as one Cloud DNS A record set in the zone, with the given TTL
(seconds). 'CloudDns.recordSetProblems' (a name outside the zone, a negative
TTL) are refused here too, so a 'Right' is one 'CloudDns.recordSet' accepts.
-}
cloudDnsRecordSet :: CloudDns.ManagedZone -> Int -> Fanout -> Either [Text] CloudDns.RecordSet
cloudDnsRecordSet zone ttl f = case fanoutProblems f of
    [] -> case CloudDns.recordSetProblems rs of
        [] -> Right rs
        ps -> Left ps
    ps -> Left ps
  where
    rs =
        CloudDns.RecordSet
            { CloudDns.recordZone = zone
            , CloudDns.recordName = fanoutName f
            , CloudDns.recordType = CloudDns.A
            , CloudDns.recordTtl = ttl
            , CloudDns.recordData = map renderIPv4 (fanoutAddresses f)
            }

-------------------------------------------------------------------------------

-- | An IPv4 address, ordered numerically.
data IPv4 = IPv4 !Word8 !Word8 !Word8 !Word8
    deriving (Eq, Ord, Show)

{- | Dotted decimal, strictly: four fields of one to three digits, at most 255,
no leading zero (@010@ reads as octal to some resolvers' libraries, so it is
refused rather than guessed). Surrounding spaces are ignored.
-}
parseIPv4 :: Text -> Maybe IPv4
parseIPv4 t = case Text.splitOn "." (Text.strip t) of
    [a, b, c, d] -> IPv4 <$> octet a <*> octet b <*> octet c <*> octet d
    _ -> Nothing
  where
    octet :: Text -> Maybe Word8
    octet s
        | Text.null s || Text.length s > 3 = Nothing
        | not (Text.all isDigit s) = Nothing
        | Text.length s > 1 && Text.head s == '0' = Nothing
        | otherwise = case Text.decimal s of
            Right (n :: Int, rest) | Text.null rest, n <= 255 -> Just (fromIntegral n)
            _ -> Nothing

renderIPv4 :: IPv4 -> Text
renderIPv4 (IPv4 a b c d) = Text.intercalate "." (map (Text.pack . show) [a, b, c, d])

-------------------------------------------------------------------------------

-- | One load-balancer box: a label for it and the address clients reach it at.
data LbInstance
    = LbInstance
    { lb_name :: Text
    , lb_address :: Text
    }
    deriving (Eq, Show, Generic)

instance FromJSON LbInstance
instance ToJSON LbInstance

{- | Several nginx boxes behind one name: each runs the same config, and the
name fans out to all of them.
-}
data FrontLb
    = FrontLb
    { front_name :: DNSName
    , front_instances :: [LbInstance]
    , front_nginx :: Nginx.NginxConfig
    }

-- | The name with every instance's address.
frontFanout :: FrontLb -> Fanout
frontFanout fl = Fanout fl.front_name (map (.lb_address) fl.front_instances)

{- | 'fanoutProblems' of 'frontFanout', plus what makes the boxes disagree
with the name: two instances with one label or one address (one of them is
a mistake), and no vhost serving the name (nginx would answer it with its
default server, not the upstreams).
-}
frontProblems :: FrontLb -> [Text]
frontProblems fl =
    fanoutProblems (frontFanout fl)
        <> ["two instances named " <> n | n <- repeated (map (.lb_name) fl.front_instances)]
        <> [ "two instances at " <> renderIPv4 a
           | a <- repeated [ip | Just ip <- map (parseIPv4 . (.lb_address)) fl.front_instances]
           ]
        <> [ "no vhost serves " <> CloudDns.fqdn fl.front_name
           | not (any servesName fl.front_nginx.nginx_vhosts)
           ]
  where
    servesName :: Nginx.VHost -> Bool
    servesName v = CloudDns.fqdn v.vhost_server_name == CloudDns.fqdn fl.front_name
    repeated :: (Ord a) => [a] -> [a]
    repeated xs = [x | (x, n) <- countOf (sort xs), n > (1 :: Int)]
    countOf [] = []
    countOf (x : xs) = let (same, rest) = span (== x) xs in (x, 1 + length same) : countOf rest

{- | Each instance with the config it runs: the same 'Nginx.NginxConfig' for
all, so @'Nginx.setup' cfg@ on each box renders the same files and nodes.
-}
frontInstances :: FrontLb -> [(LbInstance, Nginx.NginxConfig)]
frontInstances fl = [(i, fl.front_nginx) | i <- fl.front_instances]
