{-# LANGUAGE FlexibleContexts #-}
{- | The few routing messages of Linux that "Salmon.Builtin.Nodes.NetInterface"
needs, as bytes, and a socket to exchange them with the kernel: no @ip@
command, no shell, no C. Linux only; the numbers in a message are in the
machine's own order, and this module writes them little-endian (x86-64, arm64).

Everything but the last section is pure.
-}
module Salmon.Builtin.Netlink (
    -- * What the kernel has
    Link (..),
    Address (..),
    Family (..),
    Route (..),
    salmonMark,

    -- * IPv4
    IPv4,
    parseIPv4,
    showIPv4,
    Cidr (..),
    parseCidr,
    showCidr,
    netmask,
    sameNetwork,

    -- * Requests
    Request (..),
    setLink,
    addAddress,
    removeAddress,
    setDefaultRoute,
    removeDefaultRoute,

    -- * Bytes
    Message (..),
    encodeMessage,
    decodeMessages,
    attribute,
    attributes,
    errorCode,
    decodeLink,
    decodeAddress,
    decodeRoute,
    encodeLink,
    encodeAddress,
    encodeRoute,

    -- * Asking the kernel
    KernelRefused (..),
    links,
    addresses,
    routes,
    perform,
) where

import Control.Exception (Exception (..), bracket, throwIO)
import Control.Monad (when)
import Data.Bits (complement, shiftL, shiftR, testBit, (.&.), (.|.))
import Data.ByteString (ByteString)
import qualified Data.ByteString as ByteString
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Text.Encoding.Error as Text
import qualified Data.Text.Read as Text
import Data.Word (Word16, Word32, Word8)
import Foreign.C.Error (Errno (..), errnoToIOError)
import qualified Network.Socket as Socket
import qualified Network.Socket.ByteString as SocketBS
import System.IO.Error (ioeGetErrorString)
import System.Timeout (timeout)

-------------------------------------------------------------------------------
-- What the kernel has

data Link = Link
    { link_index :: !Int
    , link_name :: !Text
    , link_up :: !Bool
    , link_loopback :: !Bool
    , link_mtu :: !Int
    , link_mac :: !ByteString
    -- ^ empty when it has none
    }
    deriving (Eq, Show)

data Family = V4 | V6
    deriving (Eq, Show, Bounded, Enum)

data Address = Address
    { address_link :: !Int
    , address_family :: !Family
    , address_bytes :: !ByteString
    -- ^ 4 or 16, as on the wire
    , address_prefix :: !Int
    , address_scope :: !Int
    -- ^ 0 everywhere, 253 this link, 254 this machine
    , address_secondary :: !Bool
    -- ^ goes when the first address of its network is removed, unless the
    -- interface has @promote_secondaries@
    , address_maker :: !Int
    -- ^ @IFA_PROTO@: 'salmonMark', the kernel's own 1 to 3, or 0: not said
    }
    deriving (Eq, Show)

-- | An IPv4 default route of the main table.
data Route = Route
    { route_link :: !(Maybe Int)
    -- ^ 'Nothing' for one with several next hops
    , route_gateway :: !(Maybe IPv4)
    , route_metric :: !Int
    , route_maker :: !Int
    -- ^ @rtm_protocol@: 'salmonMark', or who else
    }
    deriving (Eq, Show)

{- | Who made an address or a route, as the kernel keeps it: 83, a number
nobody has registered (@rt_protos@ of iproute2 ends at 192, with gaps).
-}
salmonMark :: Int
salmonMark = 83

-------------------------------------------------------------------------------
-- IPv4

type IPv4 = Word32

parseIPv4 :: Text -> Maybe IPv4
parseIPv4 t = case mapM octet (Text.splitOn "." t) of
    Just [a, b, c, d] -> Just (((a * 256 + b) * 256 + c) * 256 + d)
    _ -> Nothing
  where
    octet x = case Text.decimal x of
        Right (n, "") | Text.length x <= 3, n <= (255 :: Int), x == Text.pack (show n) -> Just (fromIntegral n)
        _ -> Nothing

showIPv4 :: IPv4 -> Text
showIPv4 a = Text.intercalate "." [Text.pack (show (a `shiftR` s .&. 255)) | s <- [24, 16, 8, 0]]

-- | An address and how much of it is its network's.
data Cidr = Cidr {cidr_address :: !IPv4, cidr_prefix :: !Int}
    deriving (Eq, Ord, Show)

parseCidr :: Text -> Maybe Cidr
parseCidr t = case Text.splitOn "/" t of
    [a, p]
        | Right (n, "") <- Text.decimal p
        , Text.length p <= 2
        , n <= (32 :: Int)
        , p == Text.pack (show n) ->
            (`Cidr` n) <$> parseIPv4 a
    _ -> Nothing

showCidr :: Cidr -> Text
showCidr (Cidr a p) = showIPv4 a <> "/" <> Text.pack (show p)

netmask :: Int -> IPv4
netmask p = if p <= 0 then 0 else complement (maxBound `shiftR` min 32 p)

-- | Whether an address is one of the network this one is in.
sameNetwork :: Cidr -> IPv4 -> Bool
sameNetwork (Cidr a p) b = a .&. netmask p == b .&. netmask p

-------------------------------------------------------------------------------
-- Requests

-- | A change: message type, flags, body.
data Request = Request
    { request_type :: !Word16
    , request_flags :: !Word16
    , request_body :: !ByteString
    }
    deriving (Eq, Show)

flagRequest, flagAck, flagReplace, flagExclusive, flagCreate, flagDump :: Word16
flagRequest = 1
flagAck = 4
flagReplace = 0x100
flagExclusive = 0x200
flagCreate = 0x400
flagDump = 0x300

-- | Up, and with this MTU if one is given. Nothing else of it changes.
setLink :: Int -> Maybe Int -> Request
setLink index mtu =
    Request 16 0 (ByteString.concat ([u8 0, u8 0, u16 0, i32 index, u32 iffUp, u32 iffUp] <> [attribute 4 (i32 m) | Just m <- [mtu]]))

-- | With 'salmonMark'. The kernel refuses one that is there (@EEXIST@).
addAddress :: Int -> Cidr -> Request
addAddress index c = Request 20 (flagCreate .|. flagExclusive) (addressBody index c <> attribute 11 (u8 salmonMark))

removeAddress :: Int -> Cidr -> Request
removeAddress index c = Request 21 0 (addressBody index c)

addressBody :: Int -> Cidr -> ByteString
addressBody index (Cidr a p) =
    ByteString.concat [u8 2, u8 p, u8 0, u8 0, i32 index, attribute 2 (be32 a), attribute 1 (be32 a)]

{- | The IPv4 default route, with 'salmonMark', in the main table and with no
metric. It takes the place of one that has none either.
-}
setDefaultRoute :: Int -> IPv4 -> Request
setDefaultRoute index gateway = Request 24 (flagCreate .|. flagReplace) (routeBody index gateway)

-- | Only one with 'salmonMark': the kernel compares it.
removeDefaultRoute :: Int -> IPv4 -> Request
removeDefaultRoute index gateway = Request 25 0 (routeBody index gateway)

routeBody :: Int -> IPv4 -> ByteString
routeBody index gateway = encodeRoute (Route (Just index) (Just gateway) 0 salmonMark)

-------------------------------------------------------------------------------
-- Bytes

data Message = Message
    { message_type :: !Word16
    , message_flags :: !Word16
    , message_sequence :: !Word32
    , message_body :: !ByteString
    }
    deriving (Eq, Show)

encodeMessage :: Message -> ByteString
encodeMessage m =
    padded (ByteString.concat [u32 (16 + ByteString.length m.message_body), le16 m.message_type, le16 m.message_flags, le32 m.message_sequence, u32 0, m.message_body])

-- | Those in a buffer, up to the first that does not fit.
decodeMessages :: ByteString -> [Message]
decodeMessages b
    | ByteString.length b < 16 || len < 16 || len > ByteString.length b = []
    | otherwise = Message (get16 4 b) (get16 6 b) (get32 8 b) (slice 16 (len - 16) b) : decodeMessages (ByteString.drop (align len) b)
  where
    len = fromIntegral (get32 0 b)

-- | Length, type, value, and zeros up to a multiple of four.
attribute :: Word16 -> ByteString -> ByteString
attribute kind value = padded (ByteString.concat [le16 (fromIntegral (ByteString.length value + 4)), le16 kind, value])

-- | Those in a buffer, up to the first that does not fit.
attributes :: ByteString -> [(Word16, ByteString)]
attributes b
    | ByteString.length b < 4 || len < 4 || len > ByteString.length b = []
    | otherwise = (get16 2 b .&. 0x3fff, slice 4 (len - 4) b) : attributes (ByteString.drop (align len) b)
  where
    len = fromIntegral (get16 0 b)

{- | The errno in the body of an error message; 0 is an acknowledgement.
'Nothing' when it is too short to have one.
-}
errorCode :: ByteString -> Maybe Int
errorCode b
    | ByteString.length b < 4 = Nothing
    | otherwise = Just (negate (signed (get32 0 b)))

decodeLink :: ByteString -> Maybe Link
decodeLink b
    | ByteString.length b < 16 = Nothing
    | otherwise = do
        let as = attributes (ByteString.drop 16 b)
            flags = get32 8 b
        name <- lookup 3 as
        Just
            Link
                { link_index = signed (get32 4 b)
                , link_name = Text.decodeUtf8With Text.lenientDecode (ByteString.takeWhile (/= 0) name)
                , link_up = testBit flags 0
                , link_loopback = testBit flags 3
                , link_mtu = maybe 0 number (lookup 4 as)
                , link_mac = fromMaybe "" (lookup 1 as)
                }

encodeLink :: Link -> ByteString
encodeLink l =
    ByteString.concat
        [ ByteString.pack [0, 0, 1, 0]
        , i32 l.link_index
        , u32 ((if l.link_up then 1 else 0) + (if l.link_loopback then 8 else 0))
        , u32 0
        , attribute 3 (Text.encodeUtf8 l.link_name <> "\0")
        , attribute 4 (i32 l.link_mtu)
        , if ByteString.null l.link_mac then "" else attribute 1 l.link_mac
        ]

-- | 'Nothing' for a family that is neither IPv4 nor IPv6.
decodeAddress :: ByteString -> Maybe Address
decodeAddress b
    | ByteString.length b < 8 = Nothing
    | otherwise = do
        family <- lookup (ByteString.index b 0) [(2, V4), (10, V6)]
        let as = attributes (ByteString.drop 8 b)
        -- on a point-to-point link IFA_ADDRESS is the other end's
        bytes <- maybe (lookup 1 as) Just (lookup 2 as)
        if ByteString.length bytes /= familyBytes family
            then Nothing
            else
                Just
                    Address
                        { address_link = fromIntegral (get32 4 b)
                        , address_family = family
                        , address_bytes = bytes
                        , address_prefix = fromIntegral (ByteString.index b 1)
                        , address_scope = fromIntegral (ByteString.index b 3)
                        , address_secondary = testBit (ByteString.index b 2) 0
                        , address_maker = maybe 0 number (lookup 11 as)
                        }

encodeAddress :: Address -> ByteString
encodeAddress a =
    ByteString.concat
        [ u8 (case a.address_family of V4 -> 2; V6 -> 10)
        , u8 a.address_prefix
        , u8 (if a.address_secondary then 1 else 0)
        , u8 a.address_scope
        , i32 a.address_link
        , attribute 1 a.address_bytes
        , attribute 2 a.address_bytes
        , attribute 11 (u8 a.address_maker)
        ]

familyBytes :: Family -> Int
familyBytes V4 = 4
familyBytes V6 = 16

-- | 'Nothing' for anything but an IPv4 default route of the main table.
decodeRoute :: ByteString -> Maybe Route
decodeRoute b
    | ByteString.length b < 12 = Nothing
    | otherwise = do
        let at = fromIntegral . ByteString.index b :: Int -> Int
            as = attributes (ByteString.drop 12 b)
            table = maybe (at 4) number (lookup 15 as)
        if at 0 /= 2 || at 1 /= 0 || table /= 254 || at 7 /= 1
            then Nothing
            else
                Just
                    Route
                        { route_link = number <$> lookup 4 as
                        , route_gateway = lookup 5 as >>= \g -> if ByteString.length g == 4 then Just (getBe32 g) else Nothing
                        , route_metric = maybe 0 number (lookup 6 as)
                        , route_maker = at 5
                        }

encodeRoute :: Route -> ByteString
encodeRoute r =
    ByteString.concat $
        [ByteString.pack [2, 0, 0, 0, 254, fromIntegral r.route_maker, 0, 1], u32 0]
            <> [attribute 5 (be32 g) | Just g <- [r.route_gateway]]
            <> [attribute 4 (i32 i) | Just i <- [r.route_link]]
            <> [attribute 6 (i32 r.route_metric) | r.route_metric /= 0]

iffUp :: Int
iffUp = 1

align :: Int -> Int
align n = (n + 3) .&. complement 3

padded :: ByteString -> ByteString
padded b = b <> ByteString.replicate (align (ByteString.length b) - ByteString.length b) 0

slice :: Int -> Int -> ByteString -> ByteString
slice from n = ByteString.take n . ByteString.drop from

u8 :: Int -> ByteString
u8 = ByteString.singleton . fromIntegral

le16 :: Word16 -> ByteString
le16 n = ByteString.pack [fromIntegral n, fromIntegral (n `shiftR` 8)]

le32 :: Word32 -> ByteString
le32 n = ByteString.pack [fromIntegral (n `shiftR` s) | s <- [0, 8, 16, 24]]

u16, u32, i32 :: Int -> ByteString
u16 = le16 . fromIntegral
u32 = le32 . fromIntegral
i32 = u32

be32 :: Word32 -> ByteString
be32 n = ByteString.pack [fromIntegral (n `shiftR` s) | s <- [24, 16, 8, 0]]

getBe32 :: ByteString -> Word32
getBe32 = ByteString.foldl' (\acc x -> acc `shiftL` 8 .|. fromIntegral x) 0

-- | A number of whatever width the attribute has.
number :: ByteString -> Int
number = ByteString.foldr (\x acc -> acc `shiftL` 8 .|. fromIntegral (x :: Word8)) 0 . ByteString.take 4

get16 :: Int -> ByteString -> Word16
get16 at = fromIntegral . number . slice at 2

get32 :: Int -> ByteString -> Word32
get32 at = fromIntegral . number . slice at 4

signed :: Word32 -> Int
signed n = if n >= 0x80000000 then fromIntegral n - 0x100000000 else fromIntegral n

-------------------------------------------------------------------------------
-- Asking the kernel

-- | What was asked, and the errno.
data KernelRefused = KernelRefused !Text !Int
    deriving (Eq, Show)

instance Exception KernelRefused where
    displayException (KernelRefused what code) =
        Text.unpack what <> ": " <> ioeGetErrorString (errnoToIOError "" (Errno (fromIntegral code)) Nothing Nothing) <> " (errno " <> show code <> ")"

links :: IO [Link]
links = mapMaybe decodeLink <$> dump "reading the interfaces" 18 16 (ByteString.replicate 16 0)

-- | Of both families.
addresses :: IO [Address]
addresses = mapMaybe decodeAddress <$> dump "reading the addresses" 22 20 (ByteString.replicate 8 0)

-- | The IPv4 default routes of the main table.
routes :: IO [Route]
routes = mapMaybe decodeRoute <$> dump "reading the routes" 26 24 (ByteString.cons 2 (ByteString.replicate 11 0))

-- | Sends a change and waits until the kernel says that it is done.
perform :: Text -> Request -> IO ()
perform what q = withNetlink what $ \s -> do
    send s (Message q.request_type (flagRequest .|. flagAck .|. q.request_flags) 1 q.request_body)
    let answer = do
            ms <- receive s
            case [code | m <- ms, m.message_type == typeError, m.message_sequence == 1, let code = errorCode m.message_body] of
                [] -> answer
                Just 0 : _ -> pure ()
                code : _ -> throwIO (KernelRefused what (fromMaybe 71 code))
    answer

{- | Everything of one kind. A list that changed while it was read is read
again, a few times.
-}
dump :: Text -> Word16 -> Word16 -> ByteString -> IO [ByteString]
dump what ask kind body = go (5 :: Int)
  where
    go tries = do
        (interrupted, bodies) <- withNetlink what $ \s -> do
            send s (Message ask (flagRequest .|. flagDump) 1 body)
            collect s False []
        if interrupted && tries > 1 then go (tries - 1) else pure bodies
    collect s interrupted acc = do
        ms <- receive s
        let bad = [code | m <- ms, m.message_type == typeError, let code = errorCode m.message_body, code /= Just 0]
            acc' = acc <> [m.message_body | m <- ms, m.message_type == kind]
            interrupted' = interrupted || any (\m -> testBit m.message_flags 4) ms
        case bad of
            code : _ -> throwIO (KernelRefused what (fromMaybe 71 code))
            [] | any ((== typeDone) . (.message_type)) ms -> pure (interrupted', acc')
            [] -> collect s interrupted' acc'

typeError, typeDone :: Word16
typeError = 2
typeDone = 3

{- | A socket of the @NETLINK_ROUTE@ family. It is not bound: the kernel gives
it an address at the first message, and a message without one goes to the
kernel.
-}
withNetlink :: Text -> (Socket.Socket -> IO a) -> IO a
withNetlink what act = do
    r <- timeout 5000000 (bracket open Socket.close act)
    maybe (throwIO (KernelRefused what 110)) pure r
  where
    open = do
        s <- Socket.socket (Socket.GeneralFamily 16) Socket.Raw 0
        Socket.withFdSocket s Socket.setCloseOnExecIfNeeded
        pure s

send :: Socket.Socket -> Message -> IO ()
send s = SocketBS.sendAll s . encodeMessage

receive :: Socket.Socket -> IO [Message]
receive s = do
    b <- SocketBS.recv s (256 * 1024)
    when (ByteString.null b) $ throwIO (KernelRefused "netlink: the kernel hung up" 104)
    pure (decodeMessages b)
