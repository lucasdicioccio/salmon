{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Pinning one service's egress through a WireGuard tunnel, with a network
namespace as the boundary (@specs/netns-traffic-pinning.md@ §4).

The recipe builds, in order:

1. a persistent named namespace (@NetNamespace.netns@), its loopback up
   (@NetNamespace.loopbackUp@: a new namespace's @lo@ is down, so nothing
   inside could reach @127.0.0.1@);
2. a WireGuard link living in it, its UDP socket in salmon's own namespace
   (@WireGuard.ifaceFromHostIn@): the encrypted packets leave by the host's
   uplink, the service only ever sees the link;
3. the link's private key (@wg set NAME private-key PATH@) and its one peer,
   both configured from inside the namespace (@WireGuard.clientAt@,
   @WireGuard.peerWithAt@);
4. the namespace's default route on the link (@Routes.routeIn@);
5. optionally, @\/etc\/netns\/NS\/resolv.conf@.

A unit is joined to the namespace with 'joinNamespace' (systemd's
@NetworkNamespacePath=@, plus a @BindReadOnlyPaths=@ of the resolv.conf when
one is declared) and declared as a dependant of 'pinnedEgress'.

__Nothing leaks when the tunnel is down__, by construction rather than by a
rule: the namespace holds the link and loopback and nothing else, so with
the link down or the peer gone a connection fails (no route, or no answer);
there is no other device for it to fall back to. Nothing here adds a
firewall rule or a policy route.

Secrets: the private key is a pre-provisioned file whose path is given; salmon
never reads it (@wg@ does, at @up@). On Ubuntu the shipped AppArmor profile for
@\/usr\/bin\/wg@ only lets it read under @\/etc\/wireguard\/@, so put the key
there. The peer's public key is public and appears in the peer node's 'Ref'.
-}
module SreBox.PinnedEgress (
    -- * Spec
    PinnedEgress (..),
    Binaries (..),
    Report (..),

    -- * The recipe
    pinnedEgress,
    pinnedEgressVia,
    joinNamespace,
    pinnedNetNs,
    pinnedSite,
    resolvConfPath,
    pinnedProblems,
) where

import Control.Exception (throwIO)
import Data.Aeson (FromJSON (..), ToJSON (..), object, withObject, (.!=), (.:), (.:?), (.=))
import Data.Text (Text)
import qualified Data.Text as Text
import GHC.Generics (Generic)
import System.Process (CreateProcess)

import Salmon.Builtin.Extension
import Salmon.Builtin.Nodes.Binary (Binary)
import qualified Salmon.Builtin.Nodes.Filesystem as FS
import Salmon.Builtin.Nodes.NetNamespace (NetNs (..), NetSite (..))
import qualified Salmon.Builtin.Nodes.NetNamespace as NetNs
import qualified Salmon.Builtin.Nodes.Routes as IpRoute
import qualified Salmon.Builtin.Nodes.Systemd as Systemd
import qualified Salmon.Builtin.Nodes.WireGuard as WG
import Salmon.Op.OpGraph (inject)
import Salmon.Op.Ref (mkRef)
import Salmon.Op.Track
import Salmon.Reporter

-------------------------------------------------------------------------------

data Report
    = RunWireGuard !WG.Report
    | RunNetNs !NetNs.Report
    | RunIpRoute !IpRoute.Report
    deriving (Show)

data Binaries = Binaries
    { binWg :: Track' (Binary "wg")
    , binIp :: Track' (Binary "ip")
    }

{- | One pinned egress: a namespace, the WireGuard link in it and its one
peer (the far end every packet of the namespace goes to).
-}
data PinnedEgress = PinnedEgress
    { pinned_netns :: Text
    -- ^ the namespace's name (@\/run\/netns\/NAME@)
    , pinned_iface :: WG.WgName
    -- ^ the WireGuard link's name inside it (at most 15 bytes)
    , pinned_address :: WG.Ipv4
    -- ^ the link's tunnel address, e.g. @10.66.0.2@
    , pinned_prefix :: WG.Ipv4PrefixSize
    , pinned_private_key_path :: FilePath
    -- ^ pre-provisioned, read by @wg@ only
    , pinned_peer_public_key :: WG.B64PubKey
    , pinned_peer_endpoint :: WG.Endpoint
    -- ^ @HOST:PORT@, reached through salmon's (the host's) namespace
    , pinned_allowed_ips :: WG.AllowedIps
    -- ^ what the peer may send and is sent; @0.0.0.0/0@ by default
    , pinned_keepalive :: Maybe WG.KeepaliveSeconds
    , pinned_resolv_conf :: Maybe Text
    -- ^ contents of @\/etc\/netns\/NAME\/resolv.conf@, written when given
    }
    deriving (Eq, Show, Generic)

instance FromJSON PinnedEgress where
    parseJSON = withObject "PinnedEgress" $ \o ->
        PinnedEgress
            <$> o .: "netns"
            <*> o .: "iface"
            <*> o .: "address"
            <*> o .: "prefix"
            <*> o .: "private_key_path"
            <*> o .: "peer_public_key"
            <*> o .: "peer_endpoint"
            <*> o .:? "allowed_ips" .!= "0.0.0.0/0"
            <*> o .:? "keepalive"
            <*> o .:? "resolv_conf"

instance ToJSON PinnedEgress where
    toJSON p =
        object
            [ "netns" .= p.pinned_netns
            , "iface" .= p.pinned_iface
            , "address" .= p.pinned_address
            , "prefix" .= p.pinned_prefix
            , "private_key_path" .= p.pinned_private_key_path
            , "peer_public_key" .= p.pinned_peer_public_key
            , "peer_endpoint" .= p.pinned_peer_endpoint
            , "allowed_ips" .= p.pinned_allowed_ips
            , "keepalive" .= p.pinned_keepalive
            , "resolv_conf" .= p.pinned_resolv_conf
            ]

pinnedNetNs :: PinnedEgress -> NetNs
pinnedNetNs = NetNs . (.pinned_netns)

pinnedSite :: PinnedEgress -> NetSite
pinnedSite = InNetNs . pinnedNetNs

-- | @\/etc\/netns\/NAME\/resolv.conf@: read by @ip netns exec@, not by systemd (see 'joinNamespace').
resolvConfPath :: PinnedEgress -> FilePath
resolvConfPath p = "/etc/netns/" <> Text.unpack p.pinned_netns <> "/resolv.conf"

{- | What is wrong with a spec: a namespace or link name the kernel or @ip
netns@ refuses, a prefix out of range. Empty when fine. A @Configure@ step
should refuse a spec with problems; the recipe's top node also throws them
at @up@, but only after its predecessors ran (each of which refuses a bad
namespace name itself before running anything).
-}
pinnedProblems :: PinnedEgress -> [Text]
pinnedProblems p =
    NetNs.netnsNameProblems p.pinned_netns
        <> NetNs.devNameProblems p.pinned_iface
        <> ["prefix out of range: " <> Text.pack (show p.pinned_prefix) | p.pinned_prefix < 0 || p.pinned_prefix > 32]

{- | Joins a unit to the pinned namespace: sets @NetworkNamespacePath=@
(@harden_network_namespace_path@) to @\/run\/netns\/NAME@ and, when the spec
declares a resolv.conf, appends a read-only bind of
@\/etc\/netns\/NAME\/resolv.conf@ over @\/etc\/resolv.conf@
(@harden_bind_read_only_paths@): systemd does not do that bind the way @ip
netns exec@ does, so without it the unit would use the host's resolver,
which the namespace may not reach. Other binds already in the 'Hardening'
are kept, this one last.
-}
joinNamespace :: PinnedEgress -> Systemd.Hardening -> Systemd.Hardening
joinNamespace p h =
    h
        { Systemd.harden_network_namespace_path = Just (NetNs.netnsPath (pinnedNetNs p))
        , Systemd.harden_bind_read_only_paths = h.harden_bind_read_only_paths <> resolvBind
        }
  where
    resolvBind = [Systemd.BindPath (resolvConfPath p) (Just "/etc/resolv.conf") | Just _ <- [p.pinned_resolv_conf]]

-------------------------------------------------------------------------------

{- | The pinned egress, ready for a service to join: its dependants run after
the namespace (its loopback up), the link, the key, the peer and the default
route are in place.
-}
pinnedEgress :: Reporter Report -> Binaries -> PinnedEgress -> Op
pinnedEgress = pinnedEgressVia id

{- | 'pinnedEgress' with every process passed through a wrapper (the tests'
@podman exec@). The resolv.conf file, when declared, is written by salmon
itself and not through the wrapper. 'ref', 'help' and 'notes' do not depend
on the wrapper.
-}
pinnedEgressVia :: (CreateProcess -> CreateProcess) -> Reporter Report -> Binaries -> PinnedEgress -> Op
pinnedEgressVia wrap r bins p =
    op "pinned-egress" (deps ([route, peer, key, link, loopback, namespace] <> resolv)) $ \actions ->
        actions
            { help = "egress of network namespace " <> p.pinned_netns <> " pinned to wireguard " <> p.pinned_iface
            , notes =
                [ "peer endpoint " <> p.pinned_peer_endpoint
                , "allowed-ips " <> p.pinned_allowed_ips
                ]
            , ref = mkRef "pinned-egress" p.pinned_netns
            , up = case pinnedProblems p of
                [] -> pure ()
                ps -> throwIO (userError ("pinned-egress: " <> Text.unpack (Text.intercalate "; " ps)))
            }
  where
    ns = pinnedNetNs p
    site = pinnedSite p
    wg_r = contramap RunWireGuard r
    ns_r = contramap RunNetNs r
    route_r = contramap RunIpRoute r

    namespace = NetNs.netnsVia wrap ns_r bins.binIp ns

    loopback = NetNs.loopbackUpVia wrap ns_r bins.binIp ns

    link :: Op
    link =
        WG.ifaceFromHostVia wrap ns wg_r bins.binIp p.pinned_iface (WG.Ipv4Cidr p.pinned_address p.pinned_prefix)
            `inject` namespace

    linkTrack :: Track' WG.WgName
    linkTrack = Track (const link)

    key :: Op
    key = WG.clientVia wrap site wg_r bins.binWg ignoreTrack linkTrack p.pinned_iface p.pinned_private_key_path

    peer :: Op
    peer =
        WG.peerWithVia
            wrap
            site
            wg_r
            bins.binWg
            linkTrack
            ignoreTrack
            p.pinned_iface
            (WG.PeerKeyValue p.pinned_peer_public_key)
            (Just p.pinned_peer_endpoint)
            p.pinned_allowed_ips
            p.pinned_keepalive
            `inject` key

    route :: Op
    route =
        IpRoute.routeThrough wrap site route_r bins.binIp (IpRoute.Route IpRoute.Default p.pinned_iface Nothing)
            `inject` peer
            `inject` link

    resolv :: [Op]
    resolv = [FS.filecontents (FS.FileContents (resolvConfPath p) c) | Just c <- [p.pinned_resolv_conf]]
