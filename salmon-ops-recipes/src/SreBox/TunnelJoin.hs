{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | @join.json@, the one file a tunnel's kit reads beside its private key
(@specs\/self-hosted-tunnel.md@ 5.3): where the hub is, the kit's address in
the tunnel, and the ports it forwards. It holds no secret.
-}
module SreBox.TunnelJoin (
    JoinDoc (..),
    renderJoin,
    renderForward,
    forwardNote,
    parseJoin,
    joinProblems,
    isWireGuardKey,
) where

import Data.Aeson (FromJSON (..), ToJSON (..), Value (..), object, (.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Base64 as Base64
import qualified Data.ByteString.Lazy as LByteString
import Data.Foldable (toList)
import Data.List (nub, (\\))
import Data.Maybe (isNothing)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text

import qualified Salmon.Builtin.Nodes.WireGuard as WG

import qualified SreBox.WireGuardMesh as Mesh

-- | The kit's @join.json@ (F8's @rs\/fixtures\/join.json@): no secret in it.
data JoinDoc = JoinDoc
    { join_endpoint :: Text
    , join_edge_public_key :: Text
    , join_address :: Text
    , join_subnet :: Text
    , join_keepalive :: Int
    , join_ports :: [(Int, Int)]
    -- ^ (tunnel port, loopback port), once per tunnel port in declared order
    }
    deriving (Eq, Show)

{- | One entry of @join.json@'s @ports@: the bare port when the kit forwards
it to the same port on loopback (what every @join.json@ held before
@local_port@), else @{"port": P, "local_port": L}@.
-}
renderForward :: (Int, Int) -> Text
renderForward (p, l)
    | p == l = tshow p
    | otherwise = "{\"port\": " <> tshow p <> ", \"local_port\": " <> tshow l <> "}"

-- | For notes: @8080@, or @9000->3000@ when remapped (the kit's own status line spells it the same).
forwardNote :: (Int, Int) -> Text
forwardNote (p, l)
    | p == l = tshow p
    | otherwise = tshow p <> "->" <> tshow l

-- | Byte for byte the layout of @rs\/fixtures\/join.json@.
renderJoin :: JoinDoc -> Text
renderJoin j =
    Text.unlines
        [ "{"
        , "  \"version\": 1,"
        , "  \"endpoint\": " <> str j.join_endpoint <> ","
        , "  \"edge_public_key\": " <> str j.join_edge_public_key <> ","
        , "  \"address\": " <> str j.join_address <> ","
        , "  \"subnet\": " <> str j.join_subnet <> ","
        , "  \"keepalive_seconds\": " <> tshow j.join_keepalive <> ","
        , "  \"ports\": [" <> Text.intercalate ", " (renderForward <$> j.join_ports) <> "]"
        , "}"
        ]
  where
    str = Text.decodeUtf8 . LByteString.toStrict . Aeson.encode

{- | The object of 'renderJoin' (key order aside), which is how the
directive carries it.
-}
instance ToJSON JoinDoc where
    toJSON j =
        object
            [ "version" .= (1 :: Int)
            , "endpoint" .= j.join_endpoint
            , "edge_public_key" .= j.join_edge_public_key
            , "address" .= j.join_address
            , "subnet" .= j.join_subnet
            , "keepalive_seconds" .= j.join_keepalive
            , "ports" .= (portValue <$> j.join_ports)
            ]
      where
        portValue (p, l)
            | p == l = toJSON p
            | otherwise = object ["port" .= p, "local_port" .= l]

instance FromJSON JoinDoc where
    parseJSON v = either (fail . Text.unpack . Text.intercalate "; ") pure (joinOfValue v)

{- | Reads a @join.json@ the way the Rust kit does (@rs\/salmon-tunnel-kit\/src\/join.rs@):
every key required, an unknown key refused, @version@ 1, a port a bare
number or @{"port": P, "local_port": L}@ with nothing else in it, a tunnel
port listed once, the address inside the subnet; every refusal collected.
-}
parseJoin :: LByteString.ByteString -> Either [Text] JoinDoc
parseJoin bytes = case Aeson.eitherDecode bytes of
    Left err -> Left ["join.json is not JSON: " <> Text.pack err]
    Right v -> joinOfValue v

joinOfValue :: Value -> Either [Text] JoinDoc
joinOfValue = \case
    Object o ->
        let unknown = ["unknown key " <> q k | k <- map Key.toText (KeyMap.keys o) \\ joinKeys]
            version = case KeyMap.lookup "version" o of
                Just (Number n) | n == 1 -> []
                Just (Number n) -> ["version " <> Text.pack (show n) <> " is not one this kit reads (1)"]
                _ -> ["version: missing or not a number"]
            text k = case KeyMap.lookup (Key.fromText k) o of
                Just (String s) -> Right s
                _ -> Left [k <> ": missing or not a string"]
            keepalive = case KeyMap.lookup "keepalive_seconds" o >>= wholeNumber of
                Just n -> Right n
                Nothing -> Left ["keepalive_seconds: missing or not a number (0 turns it off)"]
            ports = case KeyMap.lookup "ports" o of
                Just (Array xs) | not (null xs) -> forwards (toList xs)
                _ -> Left ["ports: missing, empty or not a list"]
            fields =
                JoinDoc
                    <$> collect (text "endpoint")
                    <*> collect (text "edge_public_key")
                    <*> collect (text "address")
                    <*> collect (text "subnet")
                    <*> collect keepalive
                    <*> collect ports
         in case (unknown <> version, fields) of
                (ps, Collect (Left more)) -> Left (ps <> more)
                (ps, Collect (Right j)) -> case ps <> joinProblems j of
                    [] -> Right j
                    xs -> Left xs
    _ -> Left ["join.json is not a JSON object"]
  where
    joinKeys = ["version", "endpoint", "edge_public_key", "address", "subnet", "keepalive_seconds", "ports"]

    forwards :: [Value] -> Either [Text] [(Int, Int)]
    forwards xs = case concat [ps | Left ps <- entries] of
        [] -> Right [f | Right f <- entries]
        ps -> Left ps
      where
        entries = entry <$> xs
    entry x = case x of
        Object e ->
            let extra = ["ports: unknown key " <> q k <> " in " <> rendered x | k <- map Key.toText (KeyMap.keys e) \\ ["port", "local_port"]]
                port k = case KeyMap.lookup k e >>= wholeNumber of
                    Just p | p >= 1, p <= 65535 -> Right p
                    _ -> Left ["ports: " <> rendered x <> ": " <> Key.toText k <> " is missing or not a TCP port"]
             in case (extra, collect (port "port"), collect (port "local_port")) of
                    ([], Collect (Right p), Collect (Right l)) -> Right (p, l)
                    (ps, a, b) -> Left (ps <> errs a <> errs b)
        _ -> case wholeNumber x of
            Just p | p >= 1, p <= 65535 -> Right (p, p)
            _ -> Left ["ports: " <> rendered x <> " is not a TCP port"]
    errs (Collect (Left ps)) = ps
    errs _ = []
    rendered = Text.decodeUtf8 . LByteString.toStrict . Aeson.encode

wholeNumber :: Value -> Maybe Int
wholeNumber v@(Number _) = case Aeson.fromJSON v of
    Aeson.Success n -> Just n
    Aeson.Error _ -> Nothing
wholeNumber _ = Nothing

-- | An 'Either' whose 'Applicative' collects every 'Left'.
newtype Collect a = Collect (Either [Text] a)

collect :: Either [Text] a -> Collect a
collect = Collect

instance Functor Collect where
    fmap f (Collect e) = Collect (fmap f e)

instance Applicative Collect where
    pure = Collect . Right
    Collect (Left a) <*> Collect (Left b) = Collect (Left (a <> b))
    Collect (Left a) <*> _ = Collect (Left a)
    Collect (Right f) <*> Collect x = Collect (fmap f x)

{- | What is wrong with a 'JoinDoc', past its shape: the checks of the Rust
kit's reader (an endpoint @host:port@, a 32-byte base64 edge key, an IPv4
address inside an IPv4 subnet, a keepalive of 0 to 65535, ports in range,
each tunnel port once). Empty when a kit can use it.
-}
joinProblems :: JoinDoc -> [Text]
joinProblems j =
    mconcat
        [ ["endpoint " <> q j.join_endpoint <> " is not host:port" | isNothing (WG.splitEndpoint j.join_endpoint)]
        , ["edge_public_key is not a base64 WireGuard key (32 bytes)" | not (isWireGuardKey j.join_edge_public_key)]
        , ["address " <> q j.join_address <> " is not an IPv4 address" | isNothing addr]
        , ["subnet " <> q j.join_subnet <> " is not an IPv4 CIDR" | isNothing net]
        , ["address " <> j.join_address <> " is outside subnet " <> j.join_subnet | Just a <- [addr], Just n <- [net], not (Mesh.inSubnet n a)]
        , ["keepalive_seconds " <> tshow j.join_keepalive <> " is out of range" | j.join_keepalive < 0 || j.join_keepalive > 65535]
        , ["ports: missing, empty or not a list" | null j.join_ports]
        , ["ports: " <> forwardNote f <> " is not a TCP port" | f@(p, l) <- j.join_ports, not (tcp p && tcp l)]
        , ["port " <> tshow p <> " is listed twice" | p <- nub (fst <$> j.join_ports), length (filter ((== p) . fst) j.join_ports) > 1]
        ]
  where
    addr = Mesh.parseIpv4 j.join_address
    net = Mesh.parseCidr j.join_subnet
    tcp p = p >= 1 && p <= 65535

-- | Base64 of 32 bytes: what @wg genkey@ and @wg pubkey@ print.
isWireGuardKey :: Text -> Bool
isWireGuardKey k = Text.length k == 44 && either (const False) ((== 32) . ByteString.length) (Base64.decode (Text.encodeUtf8 k))

q :: Text -> Text
q t = "\"" <> t <> "\""

tshow :: (Show a) => a -> Text
tshow = Text.pack . show
