{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE DeriveGeneric #-}

{- | A network interface that is up, its addresses, the default route and name
resolution: IPv4, static, on any Linux machine.

The nodes ask the kernel themselves ("Salmon.Builtin.Netlink") and start no
program, so they work in a machine that has neither @ip@ nor a shell. Salmon
must be root there, or have @CAP_NET_ADMIN@. "Salmon.Builtin.Nodes.Routes" has
the routes set with @ip@, in namespaces too.

= What is whose

An address and a route made here carry 'Netlink.salmonMark', a field the kernel
keeps for this. 'down' removes only what has it; an address that was there
before does not get it, and stays. (A kernel before 5.18 does not keep it for
addresses: there @down@ leaves them.) A link's @down@ does nothing.

= One's own login

An 'Interface' is 'Careful' unless it is declared 'TakeOver'. Careful means: an
interface with an address that salmon did not put there is somebody's, so
nothing is added to it and its MTU stays; a default route of somebody's is not
replaced; an address with an SSH session on it is not removed ('sessionsIn' says
what is seen); a @resolv.conf@ of somebody's is not touched. The refusal is a
failed @up@ or @down@ that says so.

Every decision is a pure function of what the kernel says ('Kernel').
-}
module Salmon.Builtin.Nodes.NetInterface (
    -- * Declaring
    Interface (..),
    Selector (..),
    Care (..),
    interface,
    Network (..),
    Resolver (..),
    systemResolver,
    networkProblems,

    -- * Nodes
    Report (..),
    network,
    link,
    address,
    defaultRoute,
    resolver,

    -- * Decisions
    Kernel (..),
    findLink,
    foreignOn,
    checkLink,
    planLink,
    checkAddress,
    planAddress,
    planAddressDown,
    Removal (..),
    checkDefaultRoute,
    planDefaultRoute,
    planDefaultRouteDown,
    sessionsIn,
    renderResolver,
    isOurs,
) where

import Control.Concurrent (threadDelay)
import Control.Exception (IOException, bracket_, throwIO, try)
import Control.Monad (forM_, unless, when)
import Data.Aeson (FromJSON, ToJSON)
import Data.Bits (shiftL, (.|.))
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Char8 as C8
import Data.Char (isHexDigit, isSpace)
import Data.List (nub)
import Data.Maybe (isJust, isNothing, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import GHC.Clock (getMonotonicTimeNSec)
import GHC.Generics (Generic)
import Numeric (readHex, showHex)
import System.Directory (doesFileExist, doesPathExist, pathIsSymbolicLink, removeFile, renameFile)
import System.Environment (lookupEnv)

import Salmon.Actions.UpDown (CheckResult (..))
import Salmon.Builtin.Extension
import Salmon.Builtin.Netlink (Address (..), Cidr (..), Family (..), IPv4, KernelRefused (..), Link (..), Request, Route (..), parseCidr, parseIPv4, salmonMark, sameNetwork, showCidr, showIPv4)
import qualified Salmon.Builtin.Netlink as Netlink
import Salmon.Builtin.Nodes.NetNamespace (devNameProblems)
import Salmon.Op.Ref
import Salmon.Reporter

-------------------------------------------------------------------------------
-- Declaring

-- | What finds the interface. None or several is a failure.
data Selector
    = ByName Text
    | -- | @52:54:00:12:34:56@, for a machine whose names may change
      ByHardwareAddress Text
    deriving (Eq, Ord, Show, Generic)

instance FromJSON Selector
instance ToJSON Selector

data Care
    = -- | leave alone what somebody else set up (see the module header)
      Careful
    | -- | this interface, the default route and the name servers are salmon's
      -- to change, whoever set them and whoever is logged in
      TakeOver
    deriving (Eq, Ord, Show, Generic)

instance FromJSON Care
instance ToJSON Care

data Interface = Interface
    { interface_select :: Selector
    , interface_mtu :: Maybe Int
    -- ^ 'Nothing': whatever it has
    , interface_care :: Care
    , interface_wait_ms :: Int
    -- ^ how long @up@ waits for it to be there
    }
    deriving (Eq, Show, Generic)

instance FromJSON Interface
instance ToJSON Interface

-- | 'Careful', its own MTU, ten seconds to appear.
interface :: Selector -> Interface
interface s = Interface s Nothing Careful 10000

-- | The addresses are texts here, as in a directive: 'networkProblems'.
data Network = Network
    { network_interface :: Interface
    , network_addresses :: [Text]
    -- ^ @10.0.2.15\/24@
    , network_gateway :: Maybe Text
    , network_resolver :: Maybe Resolver
    }
    deriving (Eq, Show, Generic)

instance FromJSON Network
instance ToJSON Network

data Resolver = Resolver
    { resolver_path :: FilePath
    , resolver_servers :: [Text]
    -- ^ one to three
    , resolver_search :: [Text]
    }
    deriving (Eq, Show, Generic)

instance FromJSON Resolver
instance ToJSON Resolver

-- | @\/etc\/resolv.conf@ with these servers.
systemResolver :: [Text] -> Resolver
systemResolver servers = Resolver "/etc/resolv.conf" servers []

-- | Why it cannot be; empty when it can. The nodes refuse the same.
networkProblems :: Network -> [Text]
networkProblems n =
    concat
        [ interfaceProblems n.network_interface
        , ["address: " <> a <> " is not A.B.C.D/N" | a <- n.network_addresses, isNothing (parseCidr a)]
        , ["the same address twice" | length (nub n.network_addresses) /= length n.network_addresses]
        , case n.network_gateway of
            Nothing -> []
            Just g -> case parseIPv4 g of
                Nothing -> ["gateway: " <> g <> " is not A.B.C.D"]
                Just g'
                    | any (`sameNetwork` g') (mapMaybe parseCidr n.network_addresses) -> []
                    | otherwise -> ["gateway: " <> g <> " is in the network of no address"]
        , foldMap resolverProblems n.network_resolver
        ]

interfaceProblems :: Interface -> [Text]
interfaceProblems i =
    concat
        [ case i.interface_select of
            ByName t -> devNameProblems t
            ByHardwareAddress t -> ["hardware address: " <> t <> " is not aa:bb:cc:dd:ee:ff" | isNothing (parseMac t)]
        , ["mtu: " <> tshow m <> " is not from 68 to 65535" | Just m <- [i.interface_mtu], m < 68 || m > 65535]
        , ["the wait is not from 0 to 600000 ms" | i.interface_wait_ms < 0 || i.interface_wait_ms > 600000]
        ]

resolverProblems :: Resolver -> [Text]
resolverProblems r =
    concat
        [ ["resolver: " <> Text.pack r.resolver_path <> " is not an absolute path" | take 1 r.resolver_path /= "/"]
        , ["resolver: one to three name servers" | length r.resolver_servers `notElem` [1 .. 3]]
        , ["resolver: " <> s <> " is not A.B.C.D" | s <- r.resolver_servers, isNothing (parseIPv4 s)]
        , ["resolver: " <> s <> " is not a domain" | s <- r.resolver_search, Text.null s || Text.any (\c -> isSpace c || c < ' ') s]
        ]

parseMac :: Text -> Maybe ByteString.ByteString
parseMac t = case Text.splitOn ":" t of
    ps | length ps == 6, all byte ps -> Just (ByteString.pack [fromIntegral (hex (Text.unpack p)) | p <- ps])
    _ -> Nothing
  where
    byte p = Text.length p == 2 && Text.all isHexDigit p

hex :: String -> Int
hex s = case readHex s of
    [(n, "")] -> n
    _ -> 0

showMac :: ByteString.ByteString -> Text
showMac = Text.intercalate ":" . map (\b -> Text.justifyRight 2 '0' (Text.pack (showHex b ""))) . ByteString.unpack

showSelector :: Selector -> Text
showSelector (ByName t) = t
showSelector (ByHardwareAddress t) = Text.toLower t

-------------------------------------------------------------------------------
-- Decisions

-- | What the kernel says there is.
data Kernel = Kernel
    { kernel_links :: [Link]
    , kernel_addresses :: [Address]
    , kernel_routes :: [Route]
    -- ^ the default ones
    , kernel_sessions :: [IPv4]
    -- ^ addresses of this machine that somebody is logged in through
    }
    deriving (Eq, Show)

-- | The one interface, or why there is not one.
findLink :: Selector -> [Link] -> Either Text Link
findLink s ls = case filter wanted ls of
    [l] -> Right l
    [] -> Left ("no interface " <> showSelector s <> "; there are: " <> Text.intercalate ", " (map describe ls))
    several -> Left ("several interfaces are " <> showSelector s <> ": " <> Text.intercalate ", " (map (.link_name) several))
  where
    wanted l = case s of
        ByName t -> l.link_name == t
        ByHardwareAddress t -> Just l.link_mac == parseMac t
    describe l = l.link_name <> (if ByteString.null l.link_mac then "" else " (" <> showMac l.link_mac <> ")")

{- | The addresses of an interface that neither salmon nor the kernel put
there. The kernel's: those only this link or machine knows (scope 253 and
up), and what IPv6 routers announce.
-}
foreignOn :: Link -> Kernel -> [Address]
foreignOn l k =
    [ a
    | a <- k.kernel_addresses
    , a.address_link == l.link_index
    , a.address_maker /= salmonMark
    , a.address_family == V4 || (a.address_scope < 253 && a.address_maker `notElem` [1, 2, 3])
    ]

-- | Whether this may be done to the interface; the text says what "this" is.
mayTouch :: Interface -> Link -> Kernel -> Text -> Either Text ()
mayTouch i l k what
    | i.interface_care == TakeOver || null others = Right ()
    | otherwise = Left ("not " <> what <> ": " <> l.link_name <> " has an address that salmon did not put there (" <> Text.intercalate ", " (map showAddress others) <> "), so it is in use by somebody; declare TakeOver to do it all the same")
  where
    others = foreignOn l k

showAddress :: Address -> Text
showAddress a = case a.address_family of
    V4 -> showIPv4 (v4 a) <> "/" <> tshow a.address_prefix
    V6 -> "an IPv6 one"

v4 :: Address -> IPv4
v4 a = ByteString.foldl' (\n b -> n `shiftL` 8 .|. fromIntegral b) 0 a.address_bytes

checkLink :: Interface -> Kernel -> CheckResult
checkLink i k = case findLink i.interface_select k.kernel_links of
    Left why -> Failure why
    Right l
        | not l.link_up -> Failure (l.link_name <> " is down")
        | Just m <- i.interface_mtu, m /= l.link_mtu -> Failure (l.link_name <> " has MTU " <> tshow l.link_mtu <> ", not " <> tshow m)
        | otherwise -> Success

-- | What to ask of the kernel; nothing when it is so already.
planLink :: Interface -> Kernel -> Either Text [Request]
planLink i k = do
    l <- findLink i.interface_select k.kernel_links
    case checkLink i k of
        Success -> Right []
        _ -> do
            let mtu = if i.interface_mtu == Just l.link_mtu then Nothing else i.interface_mtu
            when (isJust mtu) $ mayTouch i l k "changing the MTU"
            Right [Netlink.setLink l.link_index mtu]

-- | The entries of this address, on any interface.
entries :: Cidr -> Kernel -> [Address]
entries c k = [a | a <- k.kernel_addresses, a.address_family == V4, Cidr (v4 a) a.address_prefix == c]

checkAddress :: Interface -> Cidr -> Kernel -> CheckResult
checkAddress i c k = case findLink i.interface_select k.kernel_links of
    Left why -> Failure why
    Right l
        | any ((== l.link_index) . (.address_link)) (entries c k) -> Success
        | otherwise -> Failure (l.link_name <> " does not have " <> showCidr c)

planAddress :: Interface -> Cidr -> Kernel -> Either Text [Request]
planAddress i c k = do
    l <- findLink i.interface_select k.kernel_links
    case checkAddress i c k of
        Success -> Right []
        _ | not (null (entries c k)) -> Left (showCidr c <> " is on another interface")
        _ -> do
            mayTouch i l k ("adding " <> showCidr c)
            Right [Netlink.addAddress l.link_index c]

-- | How an address goes.
data Removal
    = -- | not there, or not made by salmon
      LeaveIt
    | -- | the kernel would take the other addresses of its network with it,
      -- unless this interface is told to keep them
      RemoveAndKeepOthers Link Request
    | Remove Request
    deriving (Eq, Show)

planAddressDown :: Interface -> Cidr -> Kernel -> Either Text Removal
planAddressDown i c k = case findLink i.interface_select k.kernel_links of
    Left _ -> Right LeaveIt
    Right l -> case [a | a <- entries c k, a.address_link == l.link_index, a.address_maker == salmonMark] of
        [] -> Right LeaveIt
        a : _
            | i.interface_care == Careful && c.cidr_address `elem` k.kernel_sessions ->
                Left ("not removing " <> showCidr c <> ": somebody is logged in through it; declare TakeOver to do it all the same")
            | not a.address_secondary && any (dependsOn a) k.kernel_addresses -> Right (RemoveAndKeepOthers l gone)
            | otherwise -> Right (Remove gone)
      where
        gone = Netlink.removeAddress l.link_index c
        dependsOn a b = b.address_family == V4 && b.address_secondary && b.address_link == a.address_link && b.address_prefix == a.address_prefix && sameNetwork c (v4 b)

checkDefaultRoute :: Interface -> IPv4 -> Kernel -> CheckResult
checkDefaultRoute i g k = case findLink i.interface_select k.kernel_links of
    Left why -> Failure why
    Right l
        | any (isRoute l g) k.kernel_routes -> Success
        | otherwise -> Failure ("no default route through " <> showIPv4 g <> " on " <> l.link_name)

isRoute :: Link -> IPv4 -> Route -> Bool
isRoute l g r = r.route_link == Just l.link_index && r.route_gateway == Just g && r.route_metric == 0

planDefaultRoute :: Interface -> IPv4 -> Kernel -> Either Text [Request]
planDefaultRoute i g k = do
    l <- findLink i.interface_select k.kernel_links
    case checkDefaultRoute i g k of
        Success -> Right []
        _
            | i.interface_care == Careful, r : _ <- [r | r <- k.kernel_routes, r.route_maker /= salmonMark] ->
                Left ("not setting the default route: there is one that salmon did not set (" <> maybe "through several" (("through " <>) . showIPv4) r.route_gateway <> ", metric " <> tshow r.route_metric <> "); declare TakeOver to do it all the same")
            | otherwise -> Right [Netlink.setDefaultRoute l.link_index g]

planDefaultRouteDown :: Interface -> IPv4 -> Kernel -> Either Text [Request]
planDefaultRouteDown i g k = case findLink i.interface_select k.kernel_links of
    Left _ -> Right []
    Right l
        | null [r | r <- k.kernel_routes, isRoute l g r, r.route_maker == salmonMark] -> Right []
        | i.interface_care == Careful, any (`elem` k.kernel_sessions) [v4 a | a <- k.kernel_addresses, a.address_family == V4, a.address_link == l.link_index] ->
            Left ("not removing the default route: somebody is logged in through " <> l.link_name <> "; declare TakeOver to do it all the same")
        | otherwise -> Right [Netlink.removeDefaultRoute l.link_index g]

{- | The local addresses of the SSH sessions in @\/proc\/net\/tcp@ and
@\/proc\/net\/tcp6@: established, and port 22 on this side.
-}
sessionsIn :: ByteString.ByteString -> [IPv4]
sessionsIn t = nub (mapMaybe (one . C8.words) (C8.lines t))
  where
    one (_ : local : _ : "01" : _) = case C8.break (== ':') local of
        (a, ":0016") -> hostOrder a
        _ -> Nothing
    one _ = Nothing
    -- eight digits: the address as this machine's (little-endian) number
    hostOrder a
        | C8.length a == 8 = Just (backwards (C8.unpack a))
        | C8.length a == 32, Just rest <- ByteString.stripPrefix "0000000000000000FFFF0000" a = Just (backwards (C8.unpack rest))
        | otherwise = Nothing
    backwards s = foldr (\b n -> n `shiftL` 8 .|. fromIntegral (hex b)) 0 (pairs s)
    pairs (x : y : rest) = [x, y] : pairs rest
    pairs _ = []

-------------------------------------------------------------------------------
-- Nodes

data Report
    = -- | the kernel did this
      Changed !Text
    | -- | the interface is not there yet, and why
      WaitingFor !Text
    deriving (Show)

readKernel :: IO Kernel
readKernel = do
    tcp <- mapM contents ["/proc/net/tcp", "/proc/net/tcp6"]
    connection <- lookupEnv "SSH_CONNECTION"
    let mine = [a | Just c <- [connection], [_, _, here, _] <- [Text.words (Text.pack c)], Just a <- [parseIPv4 here]]
    Kernel <$> Netlink.links <*> Netlink.addresses <*> Netlink.routes <*> pure (mine <> concatMap sessionsIn tcp)
  where
    contents p = either (\(_ :: IOException) -> "") id <$> try (ByteString.readFile p)

-- | A check that cannot ask the kernel cannot tell.
checking :: [Text] -> (Kernel -> CheckResult) -> IO CheckResult
checking (p : _) _ = pure (Failure p)
checking [] f = do
    r <- try readKernel
    pure $ case r of
        Right k -> f k
        Left (_ :: KernelRefused) -> Unknown

-- | Waits for the interface, decides, and does it.
applying :: Reporter Report -> [Text] -> Interface -> Text -> (Kernel -> Either Text [Request]) -> IO ()
applying r ps i what plan = do
    refuse ps
    waitForLink r i
    requests <- either die pure . plan =<< readKernel
    forM_ requests $ \q -> Netlink.perform what q
    unless (null requests) $ runReporter r (Changed what)

waitForLink :: Reporter Report -> Interface -> IO ()
waitForLink r i = do
    begun <- getMonotonicTimeNSec
    let limit = begun + fromIntegral i.interface_wait_ms * 1000000
        go said = do
            found <- findLink i.interface_select <$> Netlink.links
            now <- getMonotonicTimeNSec
            case found of
                Right _ -> pure ()
                Left why
                    | now >= limit -> die (why <> " (waited " <> tshow i.interface_wait_ms <> " ms)")
                    | otherwise -> do
                        unless said $ runReporter r (WaitingFor why)
                        threadDelay 100000
                        go True
    go False

{- | The interface is up, with its MTU if one is declared. @down@ leaves it: up
is a setting and nothing that was added, and what it was before is not known.
-}
link :: Reporter Report -> Interface -> Op
link r i =
    op "net-link" nodeps $ \actions ->
        actions
            { help = "brings the interface " <> name <> " up"
            , notes = interfaceNotes i <> ["down leaves it up"]
            , ref = mkRef "net-link" name
            , check = checking ps (checkLink i)
            , up = applying r ps i ("bringing " <> name <> " up") (planLink i)
            }
  where
    name = showSelector i.interface_select
    ps = interfaceProblems i

interfaceNotes :: Interface -> [Text]
interfaceNotes i = ["mtu " <> tshow m | Just m <- [i.interface_mtu]] <> ["takes over what somebody else set up" | i.interface_care == TakeOver]

-- | The address, as @A.B.C.D\/N@, on the interface, which is brought up first.
address :: Reporter Report -> Interface -> Text -> Op
address r i t =
    op "net-address" (deps [link r i]) $ \actions ->
        actions
            { help = "gives " <> name <> " the address " <> t
            , notes = interfaceNotes i
            , ref = mkRef "net-address" (name, t)
            , check = checking ps (checkAddress i c)
            , up = applying r ps i ("adding " <> t <> " to " <> name) (planAddress i c)
            , down = do
                refuse ps
                removal <- either die pure . planAddressDown i c =<< readKernel
                let go = gone . Netlink.perform ("removing " <> t <> " from " <> name)
                case removal of
                    LeaveIt -> pure ()
                    Remove q -> go q >> runReporter r (Changed ("removing " <> t))
                    RemoveAndKeepOthers l q -> keepingOthers l (go q) >> runReporter r (Changed ("removing " <> t))
            }
  where
    name = showSelector i.interface_select
    (ps, c) = case parseCidr t of
        Just x -> (interfaceProblems i, x)
        Nothing -> ("address: " <> t <> " is not A.B.C.D/N" : interfaceProblems i, Cidr 0 0)

-- | Not there any more is as good as removed.
gone :: IO () -> IO ()
gone act = try act >>= either (\e@(KernelRefused _ code) -> unless (code `elem` [3, 19, 99]) (throwIO e)) pure

{- | With @promote_secondaries@ set on the interface for as long as it takes:
without it the kernel removes every other address of the network too, and the
routes with them. If it cannot be set, nothing is removed.
-}
keepingOthers :: Link -> IO a -> IO a
keepingOthers l act = do
    before <- ByteString.readFile path
    bracket_ (ByteString.writeFile path "1") (ByteString.writeFile path before) act
  where
    path = "/proc/sys/net/ipv4/conf/" <> Text.unpack l.link_name <> "/promote_secondaries"

{- | The machine's IPv4 default route, through this gateway. There is one: two
declarations of it are the same node. It stands on the addresses given.
-}
defaultRoute :: Reporter Report -> Interface -> [Op] -> Text -> Op
defaultRoute r i before t =
    op "net-default-route" (deps before) $ \actions ->
        actions
            { help = "sets the default route: through " <> t <> " on " <> name
            , notes = interfaceNotes i
            , ref = mkRef "net-default-route" ("ipv4" :: Text)
            , check = checking ps (checkDefaultRoute i g)
            , up = applying r ps i ("setting the default route through " <> t) (planDefaultRoute i g)
            , down = do
                refuse ps
                requests <- either die pure . planDefaultRouteDown i g =<< readKernel
                forM_ requests $ gone . Netlink.perform "removing the default route"
                unless (null requests) $ runReporter r (Changed "removing the default route")
            }
  where
    name = showSelector i.interface_select
    (ps, g) = case parseIPv4 t of
        Just x -> (interfaceProblems i, x)
        Nothing -> ("gateway: " <> t <> " is not A.B.C.D" : interfaceProblems i, 0)

{- | The file that says which name servers to ask. One that is not salmon's,
whether a file or a link, is somebody's: 'Careful' refuses, 'TakeOver' puts it
beside (@PATH.before-salmon@), and @down@ puts it back.
-}
resolver :: Reporter Report -> Care -> Resolver -> Op
resolver r care d =
    op "net-resolver" nodeps $ \actions ->
        actions
            { help = "writes the name servers to " <> Text.pack path
            , notes = ["servers " <> Text.unwords d.resolver_servers] <> ["search " <> Text.unwords d.resolver_search | not (null d.resolver_search)] <> ["takes over what somebody else set up" | care == TakeOver]
            , ref = mkRef "net-resolver" path
            , check = case ps of
                p : _ -> pure (Failure p)
                [] -> do
                    now <- current
                    pure $ case now of
                        Ours b | b == wanted -> Success
                        Ours _ -> Failure (Text.pack path <> " says something else")
                        Nobodys -> Failure (Text.pack path <> " is not there, or empty")
                        Somebodys -> Failure (Text.pack path <> " is not salmon's")
            , up = do
                refuse ps
                now <- current
                case now of
                    Somebodys
                        | care == Careful -> die (Text.pack path <> " is there and salmon did not write it; declare TakeOver to replace it")
                        | otherwise -> do
                            taken <- doesPathExist beside
                            when taken $ die (Text.pack beside <> " is there already: somebody wrote " <> Text.pack path <> " after salmon took it over")
                            renameFile path beside
                    _ -> pure ()
                ByteString.writeFile (path <> ".salmon-new") wanted
                renameFile (path <> ".salmon-new") path
                runReporter r (Changed ("writing " <> Text.pack path))
            , down = do
                now <- current
                case now of
                    Ours _ -> do
                        removeFile path
                        there <- doesPathExist beside
                        link' <- isLink beside
                        when (there || link') $ renameFile beside path
                    _ -> pure ()
            }
  where
    path = d.resolver_path
    beside = path <> ".before-salmon"
    ps = resolverProblems d
    wanted = renderResolver d
    isLink p = either (\(_ :: IOException) -> False) id <$> try (pathIsSymbolicLink p)
    current = do
        aLink <- isLink path
        there <- doesFileExist path
        if aLink
            then pure Somebodys
            else
                if not there
                    then pure Nobodys
                    else do
                        b <- ByteString.readFile path
                        pure (if ByteString.null b then Nobodys else if isOurs b then Ours b else Somebodys)

data Whose = Ours ByteString.ByteString | Nobodys | Somebodys

marker :: ByteString.ByteString
marker = "# written by salmon\n"

-- | Whether a @resolv.conf@ is one that 'renderResolver' wrote.
isOurs :: ByteString.ByteString -> Bool
isOurs = (marker `ByteString.isPrefixOf`)

renderResolver :: Resolver -> ByteString.ByteString
renderResolver d =
    marker <> Text.encodeUtf8 (Text.unlines (["search " <> Text.unwords d.resolver_search | not (null d.resolver_search)] <> ["nameserver " <> s | s <- d.resolver_servers]))

-- | All of a 'Network', as one node to stand on.
network :: Reporter Report -> Network -> Op
network r n =
    op "network" (deps (link r i : addressOps <> routeOps <> resolverOps)) $ \actions ->
        actions
            { help = "the network of " <> showSelector i.interface_select <> " is up"
            , ref = mkRef "network" (showSelector i.interface_select)
            , notes = ["addresses " <> Text.unwords n.network_addresses]
            , check = pure Success
            }
  where
    i = n.network_interface
    addressOps = map (address r i) n.network_addresses
    routeOps = [defaultRoute r i addressOps g | Just g <- [n.network_gateway]]
    resolverOps = [resolver r i.interface_care d | Just d <- [n.network_resolver]]

-------------------------------------------------------------------------------

refuse :: [Text] -> IO ()
refuse ps = unless (null ps) $ die (Text.intercalate "; " ps)

die :: Text -> IO a
die why = throwIO (userError (Text.unpack why))

tshow :: (Show a) => a -> Text
tshow = Text.pack . show
