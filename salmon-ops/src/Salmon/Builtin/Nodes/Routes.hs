module Salmon.Builtin.Nodes.Routes where

import Salmon.Builtin.Extension
import Salmon.Builtin.Nodes.Binary (Binary, Command (..), withBinary)
import qualified Salmon.Builtin.Nodes.Binary as Binary
import Salmon.Op.Ref
import Salmon.Op.Track
import Salmon.Reporter

import Salmon.Builtin.Nodes.NetNamespace (NetNs (..), NetSite (..))
import qualified Salmon.Builtin.Nodes.NetNamespace as NetNs

import Control.Exception (throwIO)
import Data.Text (Text)
import qualified Data.Text as Text

import qualified Data.Text.Encoding as Text
import qualified Data.Text.Encoding.Error as Text
import System.Exit (ExitCode (..))
import System.Process.ByteString (readProcessWithExitCode)
import System.Process.ListLike (CreateProcess, proc)

-------------------------------------------------------------------------------
data Report
    = RunIp !IpCommand !Binary.Report
    deriving (Show)

-------------------------------------------------------------------------------

type DevName = Text

type GatewayAddr = Text

data Route
    = Route
    { routeDestination :: DestinationNetwork
    , routeDevice :: DevName
    , routeVia :: Maybe GatewayAddr
    }
    deriving (Show)

data DestinationNetwork
    = Default
    | RawNetwork Text
    deriving (Show)

{- | Idempotently sets a route (uses @ip route replace@, which unlike @ip route add@
does not fail when the route already exists).

The 'Ref' is (destination, device, gateway): two routes over the same device
and gateway to different destinations (the @0.0.0.0\/1@ + @128.0.0.0\/1@ pair
of a full tunnel) are two effect sites. 'Default' and @RawNetwork "default"@
are the same site, as they are for the kernel.

@route = 'routeAt' 'HostNetwork'@: the routing table of the network stack
salmon runs in. For a namespace's table, see 'routeIn'.
-}
route ::
    Reporter Report ->
    Track' (Binary "ip") ->
    Route ->
    Op
route = routeAt HostNetwork

{- | 'route' inside a named network namespace (@ip route replace ...@ run
through @nsenter --net=\/run\/netns\/NAME@ under @capsh@, see
'NetNs.enterNetNs'): how a namespace gets its own default route once an
interface has been moved in (@specs/netns-traffic-pinning.md@ section 2).

The 'Ref' is (namespace, destination, device, gateway), so the same route on
the host and in a namespace, or in two namespaces, are distinct nodes; @help@
ends with @" in network namespace NAME"@.

The node has no edge to the namespace or to the device: as with 'route', the
caller orders it after whatever brings the device in and up (typically
@NetNamespace.moveInterface@, then the link set up), or @up@ fails (@ip@:
"Cannot find device", or "Device for nexthop is not up"). Needs root, or
@capsh@ with @cap_net_admin@ and @cap_sys_admin@ file capabilities.
-}
routeIn ::
    NetNs ->
    Reporter Report ->
    Track' (Binary "ip") ->
    Route ->
    Op
routeIn ns = routeAt (InNetNs ns)

-- | 'route' or 'routeIn', by site.
routeAt ::
    NetSite ->
    Reporter Report ->
    Track' (Binary "ip") ->
    Route ->
    Op
routeAt = routeThrough id

{- | 'routeAt' with every process the node starts passed through a wrapper
after the site's own (the tests' @podman exec@). @routeAt = routeThrough id@;
'ref', 'help' and 'notes' do not depend on the wrapper.
-}
routeThrough ::
    (CreateProcess -> CreateProcess) ->
    NetSite ->
    Reporter Report ->
    Track' (Binary "ip") ->
    Route ->
    Op
routeThrough wrap site r ip netroute =
    withBinary ip (wrapped (routeCommand site)) cmd $ \addroute ->
        op "ip-route" nodeps $ \actions ->
            actions
                { help = mconcat ["route ", dst, " dev ", netroute.routeDevice, via, NetNs.siteSuffix site]
                , ref = routeRef site netroute
                , up = refuseSite site >> addroute r'
                }
  where
    cmd = ReplaceRoute netroute
    r' = contramap (RunIp cmd) r
    dst = destinationText netroute.routeDestination
    via = maybe "" (\gw -> " via " <> gw) netroute.routeVia
    wrapped (Command f) = Command (wrap . f)

{- | The 'Ref' of a route at a site. On the host it is what 'route' has
always used, @("ip-route", (destination, device, gateway))@; in a namespace
the namespace's name comes first.
-}
routeRef :: NetSite -> Route -> Ref
routeRef site netroute = case site of
    HostNetwork -> mkRef "ip-route" (dst, netroute.routeDevice, netroute.routeVia)
    InNetNs ns -> mkRef "ip-route" (ns.netnsName, dst, netroute.routeDevice, netroute.routeVia)
  where
    dst = destinationText netroute.routeDestination

-- | The destination as @ip@ takes it, and as the 'Ref' and @help@ show it.
destinationText :: DestinationNetwork -> Text
destinationText Default = "default"
destinationText (RawNetwork d) = d

-- | 'ipcommand' run at a site: unchanged on the host, 'NetNs.enterNetNs' in a namespace.
routeCommand :: NetSite -> Command "ip" IpCommand
routeCommand site = NetNs.siteCommand site ipcommand

-- | A namespace whose name could not be one fails @up@ before anything runs.
refuseSite :: NetSite -> IO ()
refuseSite HostNetwork = pure ()
refuseSite (InNetNs ns) = case NetNs.netnsNameProblems ns.netnsName of
    [] -> pure ()
    ps -> throwIO (userError ("ip-route: " <> Text.unpack (Text.intercalate "; " ps)))

data IpCommand
    = ReplaceRoute Route
    deriving (Show)

ipcommand :: Command "ip" IpCommand
ipcommand = Command $ \cmd -> case cmd of
    (ReplaceRoute (Route dstnet name via)) ->
        proc "ip" $
            mconcat
                [ ["route", "replace", dst]
                , ["dev", Text.unpack name]
                , maybe [] (\gw -> ["via", Text.unpack gw]) via
                ]
      where
        dst = Text.unpack (destinationText dstnet)

{- | Discovers the (gateway, device) the kernel currently uses to reach a given
host, by shelling out to @ip route get@. Useful to pin a host route to its
current path before overriding the default route (e.g. so VPN client traffic
destined to the VPN server's own endpoint keeps using the physical uplink).
-}
discoverGatewayFor :: Text -> IO (Maybe GatewayAddr, DevName)
discoverGatewayFor host = do
    -- bytes decoded leniently, not in the locale's encoding (an interface
    -- name need not be ASCII); a failing @ip@ throws, as 'readProcess' did
    (code, out, err) <- readProcessWithExitCode "ip" ["route", "get", Text.unpack host] ""
    case code of
        ExitSuccess -> pure ()
        ExitFailure n -> ioError (userError ("ip route get " <> Text.unpack host <> " exited " <> show n <> ": " <> Text.unpack (lenient err)))
    let ws = Text.words (lenient out)
    pure (findAfter "via" ws, maybe (error $ "no `dev` in `ip route get " <> Text.unpack host <> "` output") id (findAfter "dev" ws))
  where
    findAfter tok (a : b : rest)
        | a == tok = Just b
        | otherwise = findAfter tok (b : rest)
    findAfter _ _ = Nothing
    lenient = Text.decodeUtf8With Text.lenientDecode
