{-# LANGUAGE OverloadedStrings #-}

{- | Layer 0 for "SreBox.WireGuardMesh": a table of seeds to per-host views
(full mesh, a peer without an endpoint, a router, an exit node, policies) and
the refusals. No Op, no IO.
-}
module Test.WireGuardMeshSpec (tests) where

import Data.Aeson (decode, encode, toJSON)
import qualified Data.ByteString.Lazy as LBS
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.Either (isLeft)
import Data.Text (Text)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)

import SreBox.WireGuardMesh

peerD :: Text -> Text -> Maybe Text -> [Text] -> PeerDecl
peerD n a ep gs = PeerDecl n a (n <> "-key=") ep gs Nothing Nothing

seed :: MeshSeed
seed =
    MeshSeed
        { mesh_subnet = "10.66.0.0/24"
        , mesh_iface = "wg0"
        , mesh_port = 51820
        , mesh_privkey_path = "/etc/wireguard/wg0.key"
        , mesh_peers =
            [ peerD "a" "10.66.0.1" (Just "a.example:51820") ["web"]
            , peerD "b" "10.66.0.2" (Just "b.example:51820") ["db"]
            , peerD "c" "10.66.0.3" Nothing ["web"]
            ]
        , mesh_policies = []
        , mesh_routers = []
        }

host :: MeshSeed -> Text -> HostSpec
host s n = either (error . show) id (genHost s n)

linkNames :: HostSpec -> [Text]
linkNames h = link_name <$> host_peers h

link :: HostSpec -> Text -> PeerLink
link h n = case [l | l <- host_peers h, link_name l == n] of
    (l : _) -> l
    [] -> error ("no link " <> show n)

tests :: TestTree
tests =
    testGroup
        "SreBox.WireGuardMesh"
        [ testGroup
            "fan-out"
            [ testCase "hosts with endpoints peer with everyone, as /32s" $ do
                let a = host seed "a"
                assertEqual "" ["b", "c"] (linkNames a)
                assertEqual "" ["10.66.0.2/32"] (link_allowed_ips (link a "b"))
                assertEqual "" (Just "b.example:51820") (link_endpoint (link a "b"))
                assertEqual "" "10.66.0.1/24" (host_addr a)
            , testCase "a host with an endpoint does not keepalive, and does not dial a peer without one" $ do
                let a = host seed "a"
                assertEqual "" Nothing (link_endpoint (link a "c"))
                assertEqual "" Nothing (link_keepalive (link a "c"))
            , testCase "a peer with no endpoint dials out and keeps alive" $ do
                let c = host seed "c"
                assertEqual "" ["a", "b"] (linkNames c)
                assertEqual "" (Just 25) (link_keepalive (link c "a"))
            , testCase "two peers without endpoints have no link" $ do
                let s = seed{mesh_peers = mesh_peers seed <> [peerD "d" "10.66.0.4" Nothing []]}
                assertEqual "" ["a", "b"] (linkNames (host s "d"))
                assertEqual "" ["a", "b"] (linkNames (host s "c"))
            , testCase "genAll covers every peer, in order" $
                assertEqual "" (Right ["a", "b", "c"]) (fmap (fmap host_name) (genAll seed))
            , testCase "adding a peer changes nobody else's address" $ do
                let s = seed{mesh_peers = mesh_peers seed <> [peerD "d" "10.66.0.9" (Just "d.example:1") []]}
                assertEqual "" (host_addr (host seed "b")) (host_addr (host s "b"))
            ]
        , testGroup
            "keepalive"
            [ testCase "unset: every host's links are what they were (25 s when dialling out, none otherwise)" $
                assertEqual
                    ""
                    [ ("a", [("b", Nothing), ("c", Nothing)])
                    , ("b", [("a", Nothing), ("c", Nothing)])
                    , ("c", [("a", Just 25), ("b", Just 25)])
                    ]
                    (keepalives seed)
            , testCase "a host's own value is set on all its links, and only on its own" $ do
                let s = withKeepalive "c" (Just 40) seed
                assertEqual "" [("a", Just 40), ("b", Just 40)] (lookupKeepalives s "c")
                assertEqual "" (lookupKeepalives seed "a") (lookupKeepalives s "a")
                assertEqual "" (lookupKeepalives seed "b") (lookupKeepalives s "b")
            , testCase "0 is kept as 0, so wg turns a running keepalive off" $
                assertEqual "" [("a", Just 0), ("b", Just 0)] (lookupKeepalives (withKeepalive "c" (Just 0) seed) "c")
            , testCase "a host with an endpoint and its own value sets it too" $
                assertEqual "" [("b", Just 10), ("c", Just 10)] (lookupKeepalives (withKeepalive "a" (Just 10) seed) "a")
            , testCase "unset is absent from the JSON, which reads back as unset" $ do
                let old = "{\"peer_name\":\"c\",\"peer_addr\":\"10.66.0.3\",\"peer_pubkey\":\"c-key=\",\"peer_endpoint\":null,\"peer_groups\":[\"web\"]}"
                    c = peerD "c" "10.66.0.3" Nothing ["web"]
                assertEqual "" old (encode c)
                assertEqual "" (Just c) (decode old)
                assertEqual "" (Just c) (decode (encode (toJSON c)))
            , testCase "a set value survives JSON" $ do
                let c = (peerD "c" "10.66.0.3" Nothing ["web"]){peer_keepalive = Just 0}
                assertEqual "" (Just c) (decode (encode c))
                assertEqual "" (Just c) (decode (encode (toJSON c)))
            , refused "a keepalive out of range" (withKeepalive "c" (Just 65536) seed) $ \es ->
                BadKeepalive "c" 65536 `elem` es
            , refused "a negative keepalive" (withKeepalive "a" (Just (-1)) seed) $ \es ->
                BadKeepalive "a" (-1) `elem` es
            ]
        , testGroup
            "routers"
            [ testCase "a router's network rides its allowed-ips on the others, and they route it" $ do
                let s = seed{mesh_routers = [RouterDecl "a" "192.168.5.0/24"]}
                    b = host s "b"
                assertEqual "" ["10.66.0.1/32", "192.168.5.0/24"] (link_allowed_ips (link b "a"))
                assertEqual "" ["192.168.5.0/24"] (host_routes b)
                assertEqual "" (Just "10.66.0.0/24") (host_forwards (host s "a"))
                assertEqual "" Nothing (host_forwards b)
                assertEqual "" [] (host_routes (host s "a"))
            , testCase "an exit node: split default routes and the endpoint pinned" $ do
                let s =
                        seed
                            { mesh_peers = peerD "a" "10.66.0.1" (Just "203.0.113.7:51820") ["web"] : drop 1 (mesh_peers seed)
                            , mesh_routers = [RouterDecl "a" "0.0.0.0/0"]
                            }
                    b = host s "b"
                assertEqual "" ["0.0.0.0/1", "128.0.0.0/1"] (host_routes b)
                assertEqual "" ["203.0.113.7"] (host_exit_pins b)
                assertEqual "" ["10.66.0.1/32", "0.0.0.0/0"] (link_allowed_ips (link b "a"))
            ]
        , testGroup
            "policies"
            [ testCase "a rule per policy on the hosts in its destination groups" $ do
                let s = seed{mesh_policies = [Policy ["web"] ["db"] Tcp [PortRange 5432 5432]]}
                assertEqual "" [] (host_input_rules (host s "a"))
                assertEqual
                    ""
                    [NftRuleSpec ["iifname", "\"wg0\"", "ip", "saddr", "{ 10.66.0.1, 10.66.0.3 }", "tcp", "dport", "5432", "accept"]]
                    (host_input_rules (host s "b"))
            , testCase "ranges and several ports render as a set" $ do
                let s = seed{mesh_policies = [Policy ["db"] ["web"] Udp [PortRange 53 53, PortRange 8000 8100]]}
                assertEqual
                    ""
                    [NftRuleSpec ["iifname", "\"wg0\"", "ip", "saddr", "10.66.0.2", "udp", "dport", "{ 53, 8000-8100 }", "accept"]]
                    (host_input_rules (host s "a"))
            , testCase "icmp and any" $ do
                let s = seed{mesh_policies = [Policy ["db"] ["web"] Icmp [], Policy ["db"] ["web"] AnyProto []]}
                assertEqual
                    ""
                    [ NftRuleSpec ["iifname", "\"wg0\"", "ip", "saddr", "10.66.0.2", "ip", "protocol", "icmp", "accept"]
                    , NftRuleSpec ["iifname", "\"wg0\"", "ip", "saddr", "10.66.0.2", "accept"]
                    ]
                    (host_input_rules (host s "a"))
            ]
        , testGroup
            "refusals"
            [ refused "two peers with one address" (seed{mesh_peers = mesh_peers seed <> [peerD "d" "10.66.0.1" Nothing []]}) $ \es ->
                DuplicateAddress "10.66.0.1" ["a", "d"] `elem` es
            , refused "a peer outside the subnet" (seed{mesh_peers = mesh_peers seed <> [peerD "d" "10.67.0.1" Nothing []]}) $ \es ->
                AddressOutsideSubnet "d" "10.67.0.1" `elem` es
            , refused "an address that is not IPv4" (seed{mesh_peers = mesh_peers seed <> [peerD "d" "10.66.0.300" Nothing []]}) $ \es ->
                BadAddress "d" "10.66.0.300" `elem` es
            , refused "a policy naming an unknown group" (seed{mesh_policies = [Policy ["web"] ["nope"] Tcp []]}) $ \es ->
                UnknownGroup 1 "nope" `elem` es
            , refused "ports on icmp" (seed{mesh_policies = [Policy ["web"] ["db"] Icmp [PortRange 1 2]]}) $ \es ->
                any isBadPorts es
            , refused "a reversed port range" (seed{mesh_policies = [Policy ["web"] ["db"] Tcp [PortRange 9 1]]}) $ \es ->
                any isBadPorts es
            , refused "a router that is no peer" (seed{mesh_routers = [RouterDecl "zz" "10.9.0.0/16"]}) $ \es ->
                UnknownRouterPeer "zz" `elem` es
            , refused "two exit nodes" (seed{mesh_routers = [RouterDecl "a" "0.0.0.0/0", RouterDecl "b" "0.0.0.0/0"]}) $ \es ->
                any isSeveralExit es
            , refused "an exit node endpoint that is a name" (seed{mesh_routers = [RouterDecl "a" "0.0.0.0/0"]}) $ \es ->
                ExitEndpointNotLiteral "a" `elem` es
            , refused "a duplicate public key" (seed{mesh_peers = [p{peer_pubkey = "same="} | p <- mesh_peers seed]}) $ \es ->
                any isDupKey es
            , refused "a bad subnet" (seed{mesh_subnet = "10.66.0.0"}) $ \es ->
                BadSubnet "10.66.0.0" `elem` es
            , testCase "an unknown host" $
                assertEqual "" (Left [UnknownHost "zz"]) (genHost seed "zz")
            , testCase "refusals are reported together" $
                case genAll seed{mesh_subnet = "x", mesh_policies = [Policy ["web"] ["nope"] Tcp []]} of
                    Left es -> assertBool (show es) (length es >= 2)
                    Right _ -> assertFailure "accepted"
            ]
        , testGroup
            "follow endpoint"
            [ testCase "unset: no link follows, and neither a seed nor a host spec mentions it in JSON" $ do
                assertBool "" (not (any link_follow_endpoint (concatMap host_peers [host seed n | n <- ["a", "b", "c"]])))
                assertBool "seed" (not ("follow" `isInfixOfBytes` encode seed))
                assertBool "host" (not ("follow" `isInfixOfBytes` encode (host seed "c")))
            , testCase "a host spec's JSON keeps the generic keys and order (the document before the field)" $
                assertEqual
                    ""
                    "{\"link_name\":\"a\",\"link_pubkey\":\"a-key=\",\"link_endpoint\":\"a.example:51820\",\"link_allowed_ips\":[\"10.66.0.1/32\"],\"link_keepalive\":25}"
                    (encode (link (host seed "c") "a"))
            , testCase "set on a peer: every host linking to it follows it, and only it" $ do
                let s = withFollow "a" seed
                assertEqual "" [("a", True), ("b", False)] [(link_name l, link_follow_endpoint l) | l <- host_peers (host s "c")]
                assertEqual "" [("a", True), ("c", False)] [(link_name l, link_follow_endpoint l) | l <- host_peers (host s "b")]
                assertEqual "the rest of the link is unchanged" ((link (host seed "c") "a"){link_follow_endpoint = True}) (link (host s "c") "a")
            , testCase "set: the seed and the host spec survive JSON, the flag written" $ do
                let s = withFollow "a" seed
                assertEqual "" (Just s) (decode (encode s))
                assertEqual "" (Just (host s "c")) (decode (encode (host s "c")))
                assertBool "" ("\"link_follow_endpoint\":true" `isInfixOfBytes` encode (host s "c"))
            , refused "following a peer without an endpoint" (withFollow "c" seed) (FollowNeedsName "c" `elem`)
            , refused "following a literal endpoint" (withFollow "a" seed{mesh_peers = [if peer_name p == "a" then p{peer_endpoint = Just "203.0.113.7:51820"} else p | p <- mesh_peers seed]}) (FollowNeedsName "a" `elem`)
            , testCase "Just False is the same as unset" $
                assertEqual "" (host seed "c") (host seed{mesh_peers = [p{peer_follow_endpoint = Just False} | p <- mesh_peers seed]} "c")
            ]
        , testGroup
            "pure ipv4"
            [ testCase "parse" $ do
                assertEqual "" (Just 0x0A420001) (parseIpv4 "10.66.0.1")
                assertEqual "" Nothing (parseIpv4 "10.66.0")
                assertEqual "" Nothing (parseIpv4 "10.66.0.256")
            , testCase "membership" $ do
                assertBool "in" (maybe False (\n -> maybe False (inSubnet n) (parseIpv4 "10.66.0.200")) (parseCidr "10.66.0.0/24"))
                assertBool "out" (not (maybe True (\n -> maybe True (inSubnet n) (parseIpv4 "10.66.1.1")) (parseCidr "10.66.0.0/24")))
            ]
        , testGroup
            "delivery"
            [ testCase "a host spec survives JSON" $
                assertEqual "" (Just (host seed "a")) (decode (encode (host seed "a")))
            , testCase "a seed survives JSON" $
                assertEqual "" (Just seed) (decode (encode seed))
            , testCase "a refused seed produces no documents" $
                assertBool "" (isLeft (genAll seed{mesh_subnet = "x"}))
            ]
        ]
  where
    refused name s p = testCase ("refuses " <> name) $ case genAll s of
        Left es -> assertBool (show es) (p es)
        Right _ -> assertFailure "accepted"
    isBadPorts e = case e of BadPorts _ _ -> True; _ -> False
    isSeveralExit e = case e of SeveralExitRouters _ -> True; _ -> False
    isDupKey e = case e of DuplicatePubkey _ -> True; _ -> False
    withFollow n s = s{mesh_peers = [if peer_name p == n then p{peer_follow_endpoint = Just True} else p | p <- mesh_peers s]}
    isInfixOfBytes needle hay = BS8.pack needle `BS.isInfixOf` LBS.toStrict hay
    withKeepalive n k s = s{mesh_peers = [if peer_name p == n then p{peer_keepalive = k} else p | p <- mesh_peers s]}
    lookupKeepalives s n = [(link_name l, link_keepalive l) | l <- host_peers (host s n)]
    keepalives s = [(peer_name p, lookupKeepalives s (peer_name p)) | p <- mesh_peers s]
