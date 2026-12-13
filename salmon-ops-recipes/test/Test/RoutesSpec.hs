{-# LANGUAGE OverloadedStrings #-}

{- | Layer 0 for "Salmon.Builtin.Nodes.Routes": the 'Ref' of a route carries
its destination, so two routes over the same device and gateway stay two
nodes in the fold (they used to share a @(device, gateway)@ ref, and the
fold kept only the last: a mesh host reaching an exit router lost its
@0.0.0.0\/1@). Graph shape only: nothing here runs @ip@.
-}
module Test.RoutesSpec (tests) where

import Data.List (sort)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertEqual, testCase)

import Salmon.Builtin.Extension (Extension (..), Op, deps, evalDeps, ignoreTrack, op)
import qualified Salmon.Builtin.Nodes.Routes as IpRoute
import qualified Salmon.Builtin.Nodes.WireGuard as WG
import Salmon.Op.Actions (Act (..))
import qualified Salmon.Op.Dag as Dag
import Salmon.Reporter (silent)
import qualified SreBox.WireGuardMesh as Mesh
import qualified SreBox.WireGuardVpn as Vpn

tests :: TestTree
tests =
    testGroup
        "Salmon.Builtin.Nodes.Routes: one node per destination (Layer 0)"
        [ testCase "0.0.0.0/1 and 128.0.0.0/1 over one device and gateway are two nodes" $ do
            let dag = dagOf (both [route "0.0.0.0/1" (Just "10.0.0.1"), route "128.0.0.0/1" (Just "10.0.0.1")])
            assertEqual "" ["route 0.0.0.0/1 dev wg0 via 10.0.0.1", "route 128.0.0.0/1 dev wg0 via 10.0.0.1"] (routeHelps dag)
            assertEqual "no conflict" 0 (length (Dag.dagConflicts dag))
        , testCase "the same route declared twice is still one node" $ do
            let dag = dagOf (both [route "0.0.0.0/1" Nothing, route "0.0.0.0/1" Nothing])
            assertEqual "" ["route 0.0.0.0/1 dev wg0"] (routeHelps dag)
            assertEqual "no conflict" 0 (length (Dag.dagConflicts dag))
        , testCase "WireGuardMesh: a host reaching an exit router keeps both halves of the default route" $ do
            let seed =
                    Mesh.MeshSeed
                        { Mesh.mesh_subnet = "10.66.0.0/24"
                        , Mesh.mesh_iface = "wg0"
                        , Mesh.mesh_port = 51820
                        , Mesh.mesh_privkey_path = "/etc/wireguard/wg0.key"
                        , Mesh.mesh_peers =
                            [ Mesh.PeerDecl "a" "10.66.0.1" "a-key=" (Just "203.0.113.7:51820") [] Nothing Nothing
                            , Mesh.PeerDecl "b" "10.66.0.2" "b-key=" (Just "b.example:51820") [] Nothing Nothing
                            ]
                        , Mesh.mesh_policies = []
                        , Mesh.mesh_routers = [Mesh.RouterDecl "a" "0.0.0.0/0"]
                        }
                h = either (error . show) id (Mesh.genHost seed "b")
                dag = dagOf (Mesh.hostOp silent binaries h)
            assertEqual "" ["route 0.0.0.0/1 dev wg0", "route 128.0.0.0/1 dev wg0"] (routeHelps dag)
            assertEqual "no conflict" 0 (length (Dag.dagConflicts dag))
        , testCase "WireGuardVpn.clientVpn: the full tunnel keeps both halves of the default route" $ do
            let dag =
                    dagOf . Vpn.clientVpn silent binaries $
                        Vpn.ClientVpnSpec
                            { Vpn.client_wg_iface = "wg-client"
                            , Vpn.client_wg_privkey_path = "/etc/wireguard/client.key"
                            , Vpn.client_vpn_addr = WG.Ipv4Cidr "10.0.3.2" 24
                            , Vpn.client_server_endpoint = "203.0.113.7:51820"
                            , Vpn.client_server_ip = "203.0.113.7"
                            , Vpn.client_server_pubkey_path = "/etc/wireguard/server.pub"
                            , Vpn.client_keepalive_seconds = 25
                            }
            assertEqual "" ["route 0.0.0.0/1 dev wg-client", "route 128.0.0.0/1 dev wg-client"] (routeHelps dag)
            assertEqual "no conflict" 0 (length (Dag.dagConflicts dag))
        ]
  where
    route dst via = IpRoute.route silent ignoreTrack (IpRoute.Route (IpRoute.RawNetwork dst) "wg0" via)
    both xs = op "routes" (deps xs) id

binaries :: Vpn.Binaries
binaries = Vpn.Binaries ignoreTrack ignoreTrack ignoreTrack ignoreTrack

dagOf :: Op -> Dag.Dag Extension
dagOf = Dag.foldDag Dag.sameRepresentative . evalDeps

routeHelps :: Dag.Dag Extension -> [Text]
routeHelps dag = sort [help a.extension | a <- Map.elems (Dag.dagNodes dag), a.shorthand == "ip-route"]
