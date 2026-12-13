{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | The tunnel's join kit as a __salmon binary__ (@specs\/self-hosted-tunnel.md@
7.2's other option, 7.11): the @kit_join@ directive of @salmon-tunnel@,
applied inside the service's network namespace, with __kernel__ WireGuard.
It reads the same @join.json@ and key file as the Rust kit
(@rs\/salmon-tunnel-kit@), so which kit a container runs is its own choice.

> salmon-tunnel config kit-join --join /run/tunnel/join.json \
>     --key-file /run/secrets/tunnel.key | salmon-tunnel run up

* __The directive__ ('KitJoin') carries the parsed @join.json@ ('JoinDoc':
  nothing in it is secret) and the key file's __path__; the key's bytes are
  read by @wg@ at @up@ and by this module's key node at @check@\/@up@ only
  (to say whether the file holds a key), never at @config@, and never
  printed.
* __WireGuard__: the mesh host of "SreBox.WireGuardMesh" ('kitHostSpec',
  through 'Mesh.hostOpWith'): the interface (@wg-tun@ unless told) with the
  kit's address and the subnet's prefix, one peer (the edge, on
  @join.json@'s endpoint, allowed-ips the subnet, @join.json@'s keepalive, 0
  set as 0), and when the endpoint is a name, @WG.followEndpoint@ after it.
* __The key is provided, never made__ ('providedKey'): @kit-issue@ made it
  and the edge already carries its public key, so a missing file, or one
  that does not hold a WireGuard key, fails @up@ instead of a new key being
  generated (what the mesh's @WG.privateKey@ would do). Its @down@ does
  nothing. __Put it under @\/etc\/wireguard\/@__ (e.g. mount the secret at
  @\/etc\/wireguard\/tunnel.key@, not the Rust kit's @\/run\/secrets\/@):
  Ubuntu's AppArmor profile for @\/usr\/bin\/wg@ is enforced inside
  containers too (an unconfined container's @wg@ still gets it) and lets
  @wg@ open keys there only; elsewhere @wg set ... private-key@ fails with
  @fopen: Permission denied@ (seen in the Layer 2 run).
* __Forwarding__ ('kitDnatRules', 'kitAcceptRules'): the Rust kit splices
  tunnel port P to @127.0.0.1:L@; here a DNAT rule per port in an nft table
  of the kit's own (@kit_IFACE@, prerouting), @route_localnet@ in effect
  on the interface ('routeLocalnet': its own or @all@) so that the kernel
  routes a packet from the tunnel to loopback and back, and in the mesh's
  input chain one accept per
  local port for DNATed traffic from the subnet (then the mesh's final
  drop). A tunnel port not listed, or a local port reached directly, is
  dropped.
* __Packages__ are kept on @run down@ ('Edge.packagesKept', as on the edge
  and a host spoke).
* __@run down@__ removes the link to the edge (the peer's @down@). The
  interface, the nft rules, the sysctl and the key stay (in a container they
  go with its network namespace).

Not here: IPv6 inside the tunnel (as for the Rust kit), an image of its own
(the Layer 2 test runs the host build bind-mounted in the tunnel's test
image), a wrapper mode (this kit configures the namespace and exits, or
tends it under @run serve@).
-}
module SreBox.TunnelKitJoin (
    -- * join.json
    JoinDoc (..),
    renderJoin,
    renderForward,
    forwardNote,
    parseJoin,
    joinProblems,
    isWireGuardKey,

    -- * The directive
    KitJoin (..),
    kitJoin,
    defaultKitName,
    defaultKitIface,
    defaultKitPort,
    kitJoinProblems,

    -- * Pure parts
    kitHostSpec,
    kitDnatRules,
    kitAcceptRules,
    kitNatChain,
    localnetVerdict,
    endpointIsLiteral,

    -- * Nodes
    kitJoinOp,
    providedKey,
    routeLocalnet,
    routeLocalnetAt,
) where

import Control.Exception (IOException, throwIO, try)
import Data.Aeson (FromJSON (..), ToJSON (..), Value (..), object, withObject, (.:), (.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Bits (complement, shiftL, shiftR, (.&.))
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Base64 as Base64
import qualified Data.ByteString.Lazy as LByteString
import qualified Data.Char as Char
import Data.List (nub, (\\))
import Data.Maybe (isJust, isNothing)
import qualified Data.Scientific as Scientific
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Text.Encoding.Error as Text
import qualified Data.Vector as Vector
import Data.Word (Word32)
import System.Directory (doesFileExist)
import System.FilePath (isAbsolute)

import Salmon.Actions.UpDown (CheckResult (..))
import Salmon.Builtin.Extension
import qualified Salmon.Builtin.Nodes.Netfilter as Nft
import qualified Salmon.Builtin.Nodes.WireGuard as WG
import Salmon.Op.OpGraph (inject)
import Salmon.Op.Ref (mkRef)
import Salmon.Op.Track (Track (..))
import Salmon.Reporter (reportPrint)

import qualified SreBox.TunnelEdge as Edge
import qualified SreBox.WireGuardMesh as Mesh
import qualified SreBox.WireGuardVpn as Vpn

-------------------------------------------------------------------------------
-- join.json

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
                Just (Array xs) | not (Vector.null xs) -> forwards (Vector.toList xs)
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
wholeNumber (Number n) = Scientific.toBoundedInteger n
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

-------------------------------------------------------------------------------
-- the directive

{- | What @config kit-join@ makes: the kit's @join.json@ as read, and where
its private key is. The key file is a path in the kit's own filesystem
(a container secret, e.g. @\/run\/secrets\/tunnel.key@).
-}
data KitJoin = KitJoin
    { kit_name :: Text
    -- ^ for help and notes only
    , kit_iface :: Text
    , kit_listen_port :: Int
    -- ^ the interface's own UDP port (the edge learns it from the handshake)
    , kit_key_file :: FilePath
    , kit_join :: JoinDoc
    }
    deriving (Eq, Show)

-- | @kit@.
defaultKitName :: Text
defaultKitName = "kit"

-- | @wg-tun@, the interface the Layer 2 tests use on both sides.
defaultKitIface :: Text
defaultKitIface = "wg-tun"

-- | 51820, a host spoke's port: in its own network namespace a kit has it to itself.
defaultKitPort :: Int
defaultKitPort = 51820

-- | A directive with the default name, interface and port.
kitJoin :: FilePath -> JoinDoc -> KitJoin
kitJoin key j = KitJoin defaultKitName defaultKitIface defaultKitPort key j

instance ToJSON KitJoin where
    toJSON k =
        object
            [ "name" .= k.kit_name
            , "iface" .= k.kit_iface
            , "listen_port" .= k.kit_listen_port
            , "key_file" .= k.kit_key_file
            , "join" .= k.kit_join
            ]

instance FromJSON KitJoin where
    parseJSON = withObject "kit_join" $ \o ->
        case map Key.toText (KeyMap.keys o) \\ ["name", "iface", "listen_port", "key_file", "join"] of
            [] ->
                KitJoin
                    <$> o .: "name"
                    <*> o .: "iface"
                    <*> o .: "listen_port"
                    <*> o .: "key_file"
                    <*> o .: "join"
            unknown -> fail ("kit_join: unknown key " <> Text.unpack (Text.intercalate ", " unknown))

{- | Everything wrong with a directive, as sentences; empty when it can be
applied. The interface name must be a Linux interface name usable as a
sysctl path component (no dot, no slash).
-}
kitJoinProblems :: KitJoin -> [Text]
kitJoinProblems k =
    mconcat
        [ ["name " <> q k.kit_name <> " is not 1 to 32 of [a-z0-9-] starting with a letter or digit" | not (kitName k.kit_name)]
        , ["iface " <> q k.kit_iface <> " is not 1 to 15 of [A-Za-z0-9_-] starting with a letter" | not (ifaceName k.kit_iface)]
        , ["listen_port " <> tshow k.kit_listen_port <> " is not 1 to 65535" | k.kit_listen_port < 1 || k.kit_listen_port > 65535]
        , ["key_file " <> q (Text.pack k.kit_key_file) <> " is not an absolute path" | not (isAbsolute k.kit_key_file)]
        , ["key_file " <> q (Text.pack k.kit_key_file) <> " has whitespace" | Text.any Char.isSpace (Text.pack k.kit_key_file)]
        , ("join: " <>) <$> joinProblems k.kit_join
        ]
  where
    kitName n =
        Text.length n >= 1
            && Text.length n <= 32
            && Text.all (\c -> Char.isAsciiLower c || Char.isDigit c || c == '-') n
            && not (Text.isPrefixOf "-" n)
    ifaceName n =
        Text.length n >= 1
            && Text.length n <= 15
            && Text.all (\c -> Char.isAscii c && (Char.isAlphaNum c || c == '_' || c == '-')) n
            && maybe False (\(c, _) -> Char.isAscii c && Char.isAlpha c) (Text.uncons n)

-------------------------------------------------------------------------------
-- pure parts

{- | Is the endpoint's host an address literal (IPv4, or a bracketed IPv6)?
A literal is never followed; a name is ('WG.followEndpoint').
-}
endpointIsLiteral :: Text -> Bool
endpointIsLiteral ep = case WG.splitEndpoint ep of
    Just (h, _) -> isJust (Mesh.parseIpv4 h) || ("[" `Text.isPrefixOf` h && "]" `Text.isSuffixOf` h)
    Nothing -> False

{- | The subnet as nft lists it: the network address (host bits cleared)
and the prefix. The rules' checks match nft's listing.
-}
subnetNetwork :: Text -> Text
subnetNetwork s = case Mesh.parseCidr s of
    Just (a, n) -> renderIpv4 (a .&. maskOf n) <> "/" <> tshow n
    Nothing -> s
  where
    maskOf :: Int -> Word32
    maskOf 0 = 0
    maskOf n = complement 0 `shiftL` (32 - n)
    renderIpv4 w = Text.intercalate "." [tshow ((w `shiftR` b) .&. 255) | b <- [24, 16, 8, 0]]

{- | The kit's view of the tunnel as a mesh host: its address with the
subnet's prefix, the key file, and one link, the edge (allowed-ips the
subnet, as the Rust kit accepts any source in it; the keepalive as
@join.json@ says, 0 kept as 0; followed when the endpoint is a name). The
input rules are 'kitAcceptRules'. No route (the interface's prefix is the
route) and no forwarding.
-}
kitHostSpec :: KitJoin -> Mesh.HostSpec
kitHostSpec k =
    Mesh.HostSpec
        { Mesh.host_name = k.kit_name
        , Mesh.host_iface = k.kit_iface
        , Mesh.host_addr = j.join_address <> "/" <> maybe "32" (tshow . snd) (Mesh.parseCidr j.join_subnet)
        , Mesh.host_port = k.kit_listen_port
        , Mesh.host_privkey_path = k.kit_key_file
        , Mesh.host_peers =
            [ Mesh.PeerLink
                { Mesh.link_name = "edge"
                , Mesh.link_pubkey = j.join_edge_public_key
                , Mesh.link_endpoint = Just j.join_endpoint
                , Mesh.link_allowed_ips = [subnetNetwork j.join_subnet]
                , Mesh.link_keepalive = Just j.join_keepalive
                , Mesh.link_follow_endpoint = not (endpointIsLiteral j.join_endpoint)
                }
            ]
        , Mesh.host_routes = []
        , Mesh.host_exit_pins = []
        , Mesh.host_forwards = Nothing
        , Mesh.host_input_rules = kitAcceptRules k
        }
  where
    j = k.kit_join

ifaceQuoted :: KitJoin -> Text
ifaceQuoted k = "\"" <> k.kit_iface <> "\""

{- | One accept per local port (in first-seen order), for traffic from the
subnet that a DNAT rule sent to loopback; spelt as @nft list chain@ prints
it, which is what the rule's check matches.
-}
kitAcceptRules :: KitJoin -> [Mesh.NftRuleSpec]
kitAcceptRules k =
    [ Mesh.NftRuleSpec ["iifname", ifaceQuoted k, "ip", "saddr", subnetNetwork k.kit_join.join_subnet, "ip", "daddr", "127.0.0.1", "tcp", "dport", tshow l, "ct", "status", "dnat", "accept"]
    | l <- nub (snd <$> k.kit_join.join_ports)
    ]

-- | The kit's own nat table and prerouting chain: @inet kit_IFACE@, chain @prerouting@ (priority -100, dstnat).
kitNatChain :: KitJoin -> Nft.Chain
kitNatChain k =
    Nft.baseChain
        "prerouting"
        (Nft.Table ("kit_" <> k.kit_iface) Nft.Inet)
        (Nft.BaseChainSpec Nft.NatChain Nft.PreRouting (-100) Nft.Accept)

-- | One DNAT per tunnel port: @iifname "IFACE" tcp dport P dnat ip to 127.0.0.1:L@.
kitDnatRules :: KitJoin -> [Nft.Rule]
kitDnatRules k =
    [ Nft.RawRule ["iifname", ifaceQuoted k, "tcp", "dport", tshow p, "dnat", "ip", "to", "127.0.0.1:" <> tshow l]
    | (p, l) <- k.kit_join.join_ports
    ]

{- | Is @route_localnet@ in effect on the interface, from the values of
@net.ipv4.conf.IFACE.route_localnet@ and @net.ipv4.conf.all.route_localnet@
('Nothing': not readable)? The kernel takes either (@IN_DEV_ORCONF@).
-}
localnetVerdict :: Text -> Maybe Text -> Maybe Text -> CheckResult
localnetVerdict iface dev allv
    | dev == Just "1" || allv == Just "1" = Success
    | otherwise = Failure ("route_localnet is " <> shown dev <> " on " <> iface <> " and " <> shown allv <> " on all")
  where
    shown = maybe "unreadable" id

-------------------------------------------------------------------------------
-- nodes

{- | The kit's private key, provided by whoever issued it: satisfied when
the file holds a WireGuard key; otherwise @up@ fails (a key made here would
not be the one the edge carries). Its @down@ does nothing. The bytes are
read to tell whether they are a key, and never kept in a reason.
-}
providedKey :: FilePath -> Op
providedKey path =
    op "tunnel-kit-key" nodeps $ \actions ->
        actions
            { help = "the kit's private key at " <> Text.pack path <> " (issued by kit-issue, never made here)"
            , notes = ["run down keeps it", "under Ubuntu's AppArmor profile for wg (containers included), wg reads keys under /etc/wireguard/ only"]
            , ref = mkRef "tunnel-kit-key" path
            , check = either Failure (const Success) <$> verdict
            , up =
                verdict >>= \case
                    Right () -> pure ()
                    Left why -> throwIO (userError (Text.unpack ("salmon-tunnel kit-join: " <> why <> "; kit-issue makes the kit's key, this kit never makes one (the edge would not know it)")))
            , down = pure ()
            }
  where
    verdict = do
        present <- doesFileExist path
        if not present
            then pure (Left (Text.pack path <> " does not exist"))
            else do
                bytes <- ByteString.readFile path
                let k = Text.strip (Text.decodeUtf8With Text.lenientDecode bytes)
                pure (if isWireGuardKey k then Right () else Left (Text.pack path <> " does not hold a WireGuard private key"))

{- | @route_localnet@ on the kit's interface ('routeLocalnetAt' on
@\/proc\/sys@): without it the kernel drops tunnel traffic DNATed to
loopback. Written to @\/proc@ directly rather than through @sysctl -w@,
which exits 0 when it ignores a key it cannot write: a container joining
another's network namespace (@--network container:@) has @\/proc\/sys@
read-only, and @sysctl -w@ there printed @ignoring: Read-only file system@
and succeeded (found by the Layer 2 run). @all@ set to 1 also satisfies it,
which is what such a container is given, at the namespace owner's creation,
by @--sysctl net.ipv4.conf.all.route_localnet=1@; @up@ fails saying so when
neither can be set. Its @down@ does nothing.
-}
routeLocalnet :: KitJoin -> Op
routeLocalnet = routeLocalnetAt "/proc/sys"

-- | 'routeLocalnet' under another root than @\/proc\/sys@ (tests).
routeLocalnetAt :: FilePath -> KitJoin -> Op
routeLocalnetAt root k =
    op "tunnel-kit-route-localnet" nodeps $ \actions ->
        actions
            { help = "route_localnet on " <> k.kit_iface <> ", so tunnel traffic DNATed to 127.0.0.1 is routed"
            , notes = ["satisfied by net.ipv4.conf.all.route_localnet = 1 too", "run down leaves it"]
            , ref = mkRef "tunnel-kit-route-localnet" k.kit_iface
            , check = verdict
            , up = do
                _ <- try (writeFile devPath "1\n") :: IO (Either IOException ())
                verdict >>= \case
                    Success -> pure ()
                    _ ->
                        throwIO
                            ( userError
                                ( "salmon-tunnel kit-join: cannot set " <> devPath <> " (is /proc/sys read-only? a container joining another's network namespace has it so):"
                                    <> " start the namespace's owner with --sysctl net.ipv4.conf.all.route_localnet=1"
                                )
                            )
            , down = pure ()
            }
  where
    conf name = root <> "/net/ipv4/conf/" <> name <> "/route_localnet"
    devPath = conf (Text.unpack k.kit_iface)
    readValue path = either (const Nothing) (Just . Text.strip . Text.pack) <$> (try (readFile' path) :: IO (Either IOException String))
    readFile' path = do
        c <- readFile path
        length c `seq` pure c
    verdict = localnetVerdict k.kit_iface <$> readValue devPath <*> readValue (conf "all")

{- | The @kit_join@ directive's graph (see the module's header). A directive
with problems is one node that fails at @up@ naming them.
-}
kitJoinOp :: KitJoin -> Op
kitJoinOp k
    | (x : xs) <- kitJoinProblems k =
        op "tunnel-kit-kernel-refused" nodeps $ \actions ->
            actions
                { help = "kit " <> k.kit_name <> " (kernel WireGuard): refused"
                , notes = x : xs
                , ref = mkRef "tunnel-kit-kernel-refused" k.kit_name
                , up = throwIO (userError (Text.unpack ("salmon-tunnel kit-join: " <> Text.intercalate "; " (x : xs))))
                }
    | otherwise =
        Edge.packagesKept $ op "tunnel-kit-kernel" (deps [mesh, localnet, dnat]) $ \actions ->
            actions
                { help = "kit " <> k.kit_name <> " joined to the tunnel as " <> j.join_address <> " on " <> k.kit_iface <> " (kernel WireGuard)"
                , notes =
                    [ "endpoint " <> j.join_endpoint <> (if endpointIsLiteral j.join_endpoint then "" else " (a name, followed while the session is stale)") <> ", subnet " <> j.join_subnet <> ", keepalive " <> tshow j.join_keepalive <> ", ports " <> Text.intercalate "," (forwardNote <$> j.join_ports)
                    , "edge public key " <> j.join_edge_public_key
                    , "tunnel ports are DNATed to 127.0.0.1 (route_localnet on " <> k.kit_iface <> ")"
                    , "run down removes the link to the edge; the interface, the nft rules and the key stay"
                    ]
                , ref = mkRef "tunnel-kit-kernel" (k.kit_iface, k.kit_key_file)
                }
  where
    j = k.kit_join
    bins = Edge.debianBinaries.bin_mesh

    mesh :: Op
    mesh = Mesh.hostOpWith reportPrint bins (Track providedKey) (kitHostSpec k)

    -- the interface exists once the mesh host is up
    localnet :: Op
    localnet = routeLocalnet k `inject` mesh

    dnat :: Op
    dnat = case Nft.rule reportPrint (Vpn.binNft bins) (kitNatChain k) <$> kitDnatRules k of
        [] -> noop "no port"
        rules -> op "tunnel-kit-dnat" (deps rules) $ \actions -> actions{help = "kit " <> k.kit_name <> "'s tunnel ports DNATed to loopback"}

q :: Text -> Text
q t = "\"" <> t <> "\""

tshow :: (Show a) => a -> Text
tshow = Text.pack . show
