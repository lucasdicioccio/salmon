{-# LANGUAGE OverloadedStrings #-}

{- | Step 4 of @specs/netns-traffic-pinning.md@: one service's egress pinned
through a WireGuard tunnel by a network namespace ("SreBox.PinnedEgress"),
and what it needed from "Salmon.Builtin.Nodes.WireGuard": the @wg@ nodes
('WG.serverAt', 'WG.clientAt', 'WG.peerWithAt') at a 'NetSite', and
'WG.ifaceFromHostIn' (a link created from the host straight into the
namespace, its UDP socket left in the host's).

Layer 0: the host variants render what they always did (ref, help, notes,
argv), the namespace variants' argv, ref and help, the recipe's graph and
edges, 'SreBox.PinnedEgress.joinNamespace''s unit line, the spec's JSON.
QuickCheck properties for the pure parts.

Layer 2: rootless podman, @alpine:3@ run @--privileged@ (the harness of
"Test.NetNamespaceSpec"), every process the recipe starts forwarded with
@podman exec@. The container's own namespace stands for the host; a second
namespace @far@, reached over a veth, is the far WireGuard end and runs a TCP
server that answers with the source address it sees. A process joined to
the pinned namespace with @nsenter --net@ (the @setns@ that systemd's
@NetworkNamespacePath=@ does) stands for the service. No systemd unit runs.
-}
module Test.PinnedEgressSpec (tests) where

import Control.Exception (SomeException, finally, try)
import Control.Monad (void)
import qualified Data.Aeson as Aeson
import Data.Char (isAlphaNum, isDigit)
import Data.List (isInfixOf, sort)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import System.CPUTime (getCPUTime)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.Process (CmdSpec (..), CreateProcess (..), readProcessWithExitCode)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)
import Test.Tasty.QuickCheck (Gen, choose, elements, forAll, oneof, testProperty, vectorOf, (=/=), (===))
import qualified Test.Tasty.QuickCheck as QC

import Salmon.Actions.UpDown (Report (..))
import Salmon.Builtin.Extension (Extension (..), Op, deps, evalDeps, ignoreTrack, op)
import Salmon.Builtin.Nodes.Binary (Command (..))
import Salmon.Builtin.Nodes.NetNamespace (NetNs (..), NetSite (..))
import qualified Salmon.Builtin.Nodes.NetNamespace as NetNs
import qualified Salmon.Builtin.Nodes.Systemd as Systemd
import qualified Salmon.Builtin.Nodes.WireGuard as WG
import Salmon.Op.Actions (Act (..))
import qualified Salmon.Op.Dag as Dag
import Salmon.Op.Ref (Ref, mkRef)
import Salmon.Reporter (silent)

import SreBox.PinnedEgress (Binaries (..), PinnedEgress (..))
import qualified SreBox.PinnedEgress as Pinned

import Test.Harness (requireExecutable, runDown, runUp, runUpCapturing, withTempDir)

tests :: TestTree
tests =
    testGroup
        "SreBox.PinnedEgress"
        [ testGroup "Layer 0" layer0
        , testGroup "Layer 0 (QuickCheck)" properties
        , testGroup "Layer 2 (rootless podman, a far WireGuard end in a second namespace)" layer2
        ]

appNs :: NetNs
appNs = NetNs "ns-app-0"

capsh :: String -> CmdSpec
capsh s = RawCommand "capsh" ["--inh=cap_net_admin,cap_sys_admin", "--addamb=cap_net_admin,cap_sys_admin", "--", "-c", s]

noBins :: Binaries
noBins = Binaries ignoreTrack ignoreTrack

spec0 :: PinnedEgress
spec0 =
    PinnedEgress
        { pinned_netns = "ns-app-0"
        , pinned_iface = "wgp0"
        , pinned_address = "10.66.0.2"
        , pinned_prefix = 24
        , pinned_private_key_path = "/etc/wireguard/app.key"
        , pinned_peer_public_key = "FARPUB="
        , pinned_peer_endpoint = "192.0.2.1:51820"
        , pinned_allowed_ips = "0.0.0.0/0"
        , pinned_keepalive = Just 25
        , pinned_resolv_conf = Nothing
        }

layer0 :: [TestTree]
layer0 =
    [ testCase "server, client, peerWith on the host: the ref, help and notes they always had" $ do
        let s = theNode "wireguard-server" (WG.server silent ignoreTrack ignoreTrack ignoreTrack "wg0" "/k" 51820)
            c = theNode "wireguard-client" (WG.client silent ignoreTrack ignoreTrack ignoreTrack "wg0" "/k")
            p = theNode "wireguard-peer" (WG.peerWith silent ignoreTrack ignoreTrack ignoreTrack "wg0" (WG.PeerKeyValue "K=") (Just "1.2.3.4:5") "10.0.0.2/32" Nothing)
            pf = theNode "wireguard-peer" (WG.peerWith silent ignoreTrack ignoreTrack ignoreTrack "wg0" (WG.PeerKeyFile ignoreTrack "/p") Nothing "10.0.0.2/32" (Just 0))
        assertEqual "server ref" (mkRef "wg-server" ("wg0" :: Text)) s.ref
        assertEqual "server help" "" s.help
        assertEqual "server notes" [] s.notes
        assertEqual "client ref" (mkRef "wg-client" ("wg0" :: Text, "/k" :: FilePath)) c.ref
        assertEqual "client help" "" c.help
        assertEqual "peer ref" (mkRef "wg-peer-value" ("wg0" :: Text, "K=" :: Text)) p.ref
        assertEqual "peer help" "wireguard peer on wg0" p.help
        assertEqual "peer notes" ["persistent-keepalive none"] p.notes
        assertEqual "peer (file) ref" (mkRef "wg-peer" ("wg0" :: Text, "/p" :: FilePath)) pf.ref
        assertEqual "peer (file) notes" ["persistent-keepalive 0"] pf.notes
        mapM_ (\cmd -> assertEqual (show cmd) (cmdspec (prepare WG.wgcommand cmd)) (cmdspec (prepare (WG.wgCommandVia id) cmd))) sampleWgCommands
    , testCase "serverAt, clientAt, peerWithAt in a namespace: the namespace in ref and help, wg entered" $ do
        let site = InNetNs appNs
            s = theNode "wireguard-server" (WG.serverAt site silent ignoreTrack ignoreTrack ignoreTrack "wg0" "/k" 51820)
            c = theNode "wireguard-client" (WG.clientAt site silent ignoreTrack ignoreTrack ignoreTrack "wg0" "/k")
            p = theNode "wireguard-peer" (WG.peerWithAt site silent ignoreTrack ignoreTrack ignoreTrack "wg0" (WG.PeerKeyValue "K=") Nothing "0.0.0.0/0" Nothing)
        assertEqual "server ref" (mkRef "wg-server" ("ns-app-0" :: Text, "wg0" :: Text)) s.ref
        assertEqual "server help" "wireguard listen port and private key of wg0 in network namespace ns-app-0" s.help
        assertEqual "client ref" (mkRef "wg-client" ("ns-app-0" :: Text, "wg0" :: Text, "/k" :: FilePath)) c.ref
        assertEqual "client help" "wireguard private key of wg0 in network namespace ns-app-0" c.help
        assertEqual "peer ref" (mkRef "wg-peer-value" ("ns-app-0" :: Text, "wg0" :: Text, "K=" :: Text)) p.ref
        assertEqual "peer help" "wireguard peer on wg0 in network namespace ns-app-0" p.help
        assertEqual
            "argv"
            (capsh "'nsenter' '--net=/run/netns/ns-app-0' 'wg' 'set' 'wg0' 'private-key' '/k'")
            (cmdspec (prepare (WG.wgCommandVia (NetNs.atSite site)) (WG.SetupClient "wg0" "/k")))
    , testCase "clientAt and peerWithAt run their wg inside the namespace (seen through the wrapper)" $
        withTempDir $ \dir -> do
            let out = dir </> "argv"
                site = InNetNs appNs
                c = theNode "wireguard-client" (WG.clientVia (recordTo out) site silent ignoreTrack ignoreTrack ignoreTrack "wg0" "/k")
                p = theNode "wireguard-peer" (WG.peerWithVia (recordTo out) site silent ignoreTrack ignoreTrack ignoreTrack "wg0" (WG.PeerKeyValue "K=") (Just "192.0.2.1:51820") "0.0.0.0/0" (Just 25))
            c.up
            p.up
            p.down
            got <- lines <$> readFile out
            assertEqual
                ""
                [ "capsh --inh=cap_net_admin,cap_sys_admin --addamb=cap_net_admin,cap_sys_admin -- -c 'nsenter' '--net=/run/netns/ns-app-0' 'wg' 'set' 'wg0' 'private-key' '/k'"
                , "capsh --inh=cap_net_admin,cap_sys_admin --addamb=cap_net_admin,cap_sys_admin -- -c 'nsenter' '--net=/run/netns/ns-app-0' 'wg' 'set' 'wg0' 'peer' 'K=' 'endpoint' '192.0.2.1:51820' 'allowed-ips' '0.0.0.0/0' 'persistent-keepalive' '25'"
                , "capsh --inh=cap_net_admin,cap_sys_admin --addamb=cap_net_admin,cap_sys_admin -- -c 'nsenter' '--net=/run/netns/ns-app-0' 'wg' 'set' 'wg0' 'peer' 'K=' 'remove'"
                ]
                got
    , testCase "ifaceFromHostIn: created from the host straight into the namespace, the rest inside" $
        withTempDir $ \dir -> do
            let out = dir </> "argv"
                e = theNode "wireguard-iface" (WG.ifaceFromHostVia (recordTo out) appNs silent ignoreTrack "wgp0" (WG.Ipv4Cidr "10.66.0.2" 24))
            assertEqual "ref: ifaceIn's" (WG.ifaceRef (InNetNs appNs) "wgp0") e.ref
            assertEqual "help" "wireguard interface wgp0 at 10.66.0.2/24 in network namespace ns-app-0, its socket in the host's" e.help
            assertEqual "notes" [] e.notes
            e.up
            got <- lines <$> readFile out
            let inside = "capsh --inh=cap_net_admin,cap_sys_admin --addamb=cap_net_admin,cap_sys_admin -- -c 'nsenter' '--net=/run/netns/ns-app-0' "
            assertEqual
                "probe inside (absent), add from the host, address and up inside"
                [ inside <> "'ip' 'link' 'show' 'dev' 'wgp0'"
                , "ip link add dev wgp0 netns ns-app-0 type wireguard"
                , inside <> "'ip' 'address' 'replace' 'dev' 'wgp0' '10.66.0.2/24'"
                , inside <> "'ip' 'link' 'set' 'up' 'wgp0'"
                ]
                got
            res <- e.check
            assertEqual "check probes inside" "Failure \"no such link: wgp0\"" (show res)
    , testCase "ifaceFromHostIn and ifaceIn for the same name in the same namespace: one effect site, a conflict" $ do
        let a = WG.ifaceFromHostIn appNs silent ignoreTrack "wgp0" (WG.Ipv4Cidr "10.66.0.2" 24)
            b = WG.ifaceIn appNs silent ignoreTrack "wgp0" (WG.Ipv4Cidr "10.66.0.2" 24)
            dag = dagOf (op "both" (deps [a, b]) id)
        assertEqual "one node" 1 (length [() | n <- Map.elems (Dag.dagNodes dag), n.shorthand == "wireguard-iface"])
        assertEqual "reported" 1 (length (Dag.dagConflicts dag))
    , testCase "ifaceFromHostIn with an impossible namespace name: up fails before running anything" $ do
        r <- try (theNode "wireguard-iface" (WG.ifaceFromHostVia (\_ -> error "nothing may run") (NetNs "a/b") silent ignoreTrack "wgp0" (WG.Ipv4Cidr "10.66.0.2" 24))).up
        case r of
            Left (e :: SomeException) -> assertBool (show e) ("contains /" `isInfixOf` show e)
            Right () -> assertFailure "up succeeded"
    , testCase "the recipe: its nodes and the order between them" $ do
        let dag = dagOf (Pinned.pinnedEgress silent noBins spec0)
            refOf s = case [r | (r, n) <- Map.toList (Dag.dagNodes dag), n.shorthand == s] of
                [r] -> r
                rs -> error (Text.unpack s <> ": " <> show (length rs))
            dependsOn a b = refOf b `elem` Map.findWithDefault [] (refOf a) (Dag.dagDependencies dag)
        assertEqual
            "nodes"
            (sort ["ip-route", "netns", "netns-loopback", "pinned-egress", "wireguard-client", "wireguard-iface", "wireguard-peer"])
            (sort [n.shorthand | n <- Map.elems (Dag.dagNodes dag)])
        assertEqual "no conflict" 0 (length (Dag.dagConflicts dag))
        assertBool "link after the namespace" ("wireguard-iface" `dependsOn` "netns")
        assertBool "loopback after the namespace" ("netns-loopback" `dependsOn` "netns")
        assertBool "key after the link" ("wireguard-client" `dependsOn` "wireguard-iface")
        assertBool "peer after the link" ("wireguard-peer" `dependsOn` "wireguard-iface")
        assertBool "peer after the key" ("wireguard-peer" `dependsOn` "wireguard-client")
        assertBool "route after the peer" ("ip-route" `dependsOn` "wireguard-peer")
        assertBool "route after the link" ("ip-route" `dependsOn` "wireguard-iface")
        mapM_ (\s -> assertBool ("top after " <> Text.unpack s) ("pinned-egress" `dependsOn` s)) ["ip-route", "wireguard-peer", "wireguard-client", "wireguard-iface", "netns-loopback", "netns"]
        assertEqual "route" (mkRef "ip-route" ("ns-app-0" :: Text, "default" :: Text, "wgp0" :: Text, Nothing :: Maybe Text)) (refOf "ip-route")
        assertEqual "peer" (mkRef "wg-peer-value" ("ns-app-0" :: Text, "wgp0" :: Text, "FARPUB=" :: Text)) (refOf "wireguard-peer")
        assertEqual "top" (mkRef "pinned-egress" ("ns-app-0" :: Text)) (refOf "pinned-egress")
        let top = (Dag.dagNodes dag Map.! refOf "pinned-egress").extension
        assertEqual "top help" "egress of network namespace ns-app-0 pinned to wireguard wgp0" top.help
        assertEqual "top notes" ["peer endpoint 192.0.2.1:51820", "allowed-ips 0.0.0.0/0"] top.notes
    , testCase "the recipe with a resolv.conf: one more file, under /etc/netns/NAME" $ do
        let dag = dagOf (Pinned.pinnedEgress silent noBins spec0{pinned_resolv_conf = Just "nameserver 10.66.0.1\n"})
        assertEqual "the file" ["writes /etc/netns/ns-app-0/resolv.conf with some contents"] [n.extension.help | n <- Map.elems (Dag.dagNodes dag), n.shorthand == "file-contents"]
    , testCase "joinNamespace: the unit gets NetworkNamespacePath=/run/netns/NAME and nothing else" $
        assertEqual "" ["NetworkNamespacePath=/run/netns/ns-app-0"] (Systemd.render_hardening (Pinned.joinNamespace spec0 Systemd.noHardening))
    , testCase "joinNamespace with a resolv.conf: it is bound read-only over /etc/resolv.conf" $
        assertEqual
            ""
            ["BindReadOnlyPaths=/etc/netns/ns-app-0/resolv.conf:/etc/resolv.conf", "NetworkNamespacePath=/run/netns/ns-app-0"]
            (Systemd.render_hardening (Pinned.joinNamespace spec0{pinned_resolv_conf = Just "nameserver 10.66.0.1\n"} Systemd.noHardening))
    , testCase "joinNamespace keeps binds already declared, its own last" $
        assertEqual
            ""
            [Systemd.BindPath "/srv/ro" Nothing, Systemd.BindPath "/etc/netns/ns-app-0/resolv.conf" (Just "/etc/resolv.conf")]
            ( Pinned.joinNamespace
                spec0{pinned_resolv_conf = Just "nameserver 10.66.0.1\n"}
                Systemd.noHardening{Systemd.harden_bind_read_only_paths = [Systemd.BindPath "/srv/ro" Nothing]}
            ).harden_bind_read_only_paths
    , testCase "JSON: allowed_ips defaults to 0.0.0.0/0; keepalive and resolv_conf are optional" $ do
        let doc = "{\"netns\":\"ns-app-0\",\"iface\":\"wgp0\",\"address\":\"10.66.0.2\",\"prefix\":24,\"private_key_path\":\"/etc/wireguard/app.key\",\"peer_public_key\":\"FARPUB=\",\"peer_endpoint\":\"192.0.2.1:51820\"}"
        assertEqual "" (Right spec0{pinned_keepalive = Nothing}) (Aeson.eitherDecode doc)
    , testCase "pinnedProblems: a bad namespace, a long link name, a prefix out of range" $ do
        assertEqual "fine" [] (Pinned.pinnedProblems spec0)
        assertBool "namespace" (not (null (Pinned.pinnedProblems spec0{pinned_netns = "a/b"})))
        assertBool "link" (not (null (Pinned.pinnedProblems spec0{pinned_iface = "a-very-long-iface-name"})))
        assertBool "prefix" (not (null (Pinned.pinnedProblems spec0{pinned_prefix = 33})))
    ]

sampleWgCommands :: [WG.WgCommand]
sampleWgCommands =
    [ WG.SetupServer "wg0" 51820 "/k"
    , WG.SetupClient "wg0" "/k"
    , WG.AddPeer "wg0" "K=" (Just "1.2.3.4:5") "0.0.0.0/0" (Just 25)
    , WG.RemovePeer "wg0" "K="
    , WG.ShowDump "wg0"
    , WG.SetEndpoint "wg0" "K=" "1.2.3.4:5"
    ]

{- | A wrapper that writes each process's argv down (one line, words joined
by spaces) and fails the @show@ probes, so a link always looks absent.
-}
recordTo :: FilePath -> CreateProcess -> CreateProcess
recordTo out p = case cmdspec p of
    RawCommand exe args ->
        p{cmdspec = RawCommand "sh" (["-c", "echo \"$*\" >> " <> out <> "; case \"$*\" in *\"'show'\"*) exit 1;; esac", "sh", exe] <> args)}
    ShellCommand _ -> error "a shell command"

-------------------------------------------------------------------------------

properties :: [TestTree]
properties =
    [ testProperty "wgCommandVia id renders what wgcommand always did" $
        forAll genWgCommand $ \c -> cmdspec (prepare (WG.wgCommandVia id) c) === cmdspec (prepare WG.wgcommand c)
    , testProperty "wg in a namespace: capsh, nsenter into it, then the host argv" $
        forAll ((,) <$> genName <*> genWgCommand) $ \(n, c) ->
            let RawCommand exe args = cmdspec (prepare WG.wgcommand c)
             in cmdspec (prepare (WG.wgCommandVia (NetNs.atSite (InNetNs (NetNs n)))) c)
                    === cmdspec (NetNs.capshAmbientCaps NetNs.netnsCaps (["nsenter", "--net=/run/netns/" <> Text.unpack n, exe] <> args))
    , testProperty "server, client, peer: refs differ between the host and a namespace, and between two namespaces" $
        forAll ((,,) <$> genName <*> genName <*> genName) $ \(n1, n2, wg) ->
            let refsAt s = wgRefs s wg
             in refsAt HostNetwork =/= refsAt (InNetNs (NetNs n1))
                    QC..&&. (n1 /= n2 QC.==> refsAt (InNetNs (NetNs n1)) =/= refsAt (InNetNs (NetNs n2)))
    , testProperty "server, client, peer at HostNetwork: the old refs and help" $
        forAll genName $ \wg ->
            wgRefs HostNetwork wg
                === [ mkRef "wg-server" wg
                    , mkRef "wg-client" (wg, "/k" :: FilePath)
                    , mkRef "wg-peer-value" (wg, "K=" :: Text)
                    , mkRef "wg-peer" (wg, "/p" :: FilePath)
                    ]
                QC..&&. (theNode "wireguard-peer" (WG.peerWithAt HostNetwork silent ignoreTrack ignoreTrack ignoreTrack wg (WG.PeerKeyValue "K=") Nothing "0.0.0.0/0" Nothing)).help
                === "wireguard peer on " <> wg
    , testProperty "the wrapper changes no ref, help or notes (wg nodes, ifaceFromHostIn, the recipe)" $
        forAll ((,) <$> genSite <*> genSpec) $ \(s, sp) ->
            let w p = p{cmdspec = RawCommand "podman" ["exec", "c"]}
                pub o = [(r, n.extension.help, n.extension.notes) | (r, n) <- Map.toList (Dag.dagNodes (dagOf o))]
             in pub (WG.peerWithAt s silent ignoreTrack ignoreTrack ignoreTrack "wg0" (WG.PeerKeyValue "K=") Nothing "0.0.0.0/0" Nothing)
                    === pub (WG.peerWithVia w s silent ignoreTrack ignoreTrack ignoreTrack "wg0" (WG.PeerKeyValue "K=") Nothing "0.0.0.0/0" Nothing)
                    QC..&&. pub (WG.clientAt s silent ignoreTrack ignoreTrack ignoreTrack "wg0" "/k") === pub (WG.clientVia w s silent ignoreTrack ignoreTrack ignoreTrack "wg0" "/k")
                    QC..&&. pub (WG.serverAt s silent ignoreTrack ignoreTrack ignoreTrack "wg0" "/k" 1) === pub (WG.serverVia w s silent ignoreTrack ignoreTrack ignoreTrack "wg0" "/k" 1)
                    QC..&&. pub (Pinned.pinnedEgress silent noBins sp) === pub (Pinned.pinnedEgressVia w silent noBins sp)
    , testProperty "ifaceFromHostIn's ref is ifaceIn's; its creation argv names the namespace and is not entered" $
        forAll ((,) <$> genName <*> genName) $ \(n, wg) ->
            (theNode "wireguard-iface" (WG.ifaceFromHostIn (NetNs n) silent ignoreTrack wg (WG.Ipv4Cidr "10.0.0.1" 24))).ref
                === (theNode "wireguard-iface" (WG.ifaceIn (NetNs n) silent ignoreTrack wg (WG.Ipv4Cidr "10.0.0.1" 24))).ref
                QC..&&. cmdspec (prepare WG.ipcommand (WG.AddWgInto wg (NetNs n)))
                === RawCommand "ip" ["link", "add", "dev", Text.unpack wg, "netns", Text.unpack n, "type", "wireguard"]
    , testProperty "the recipe for any valid spec: seven nodes (nine with resolv.conf and its directory), no conflict, no problem" $
        forAll genSpec $ \sp ->
            let dag = dagOf (Pinned.pinnedEgress silent noBins sp)
             in Pinned.pinnedProblems sp === []
                    QC..&&. Map.size (Dag.dagNodes dag) === maybe 7 (const 9) sp.pinned_resolv_conf
                    QC..&&. length (Dag.dagConflicts dag) === 0
    , testProperty "two pinned egresses in two namespaces share no node" $
        forAll ((,) <$> genSpec <*> genName) $ \(sp, n2) ->
            sp.pinned_netns /= n2 QC.==>
                let refsOf s = Map.keys (Dag.dagNodes (dagOf (Pinned.pinnedEgress silent noBins s)))
                 in filter (`elem` refsOf sp) (refsOf sp{pinned_netns = n2, pinned_resolv_conf = Nothing}) === []
    , testProperty "JSON round trip" $
        forAll genSpec $ \sp -> Aeson.eitherDecode (Aeson.encode sp) === Right sp
    , testProperty "joinNamespace sets NetworkNamespacePath to /run/netns/NAME, and binds the resolv.conf only when declared" $
        forAll genSpec $ \sp ->
            Systemd.render_hardening (Pinned.joinNamespace sp Systemd.noHardening)
                === ["BindReadOnlyPaths=/etc/netns/" <> sp.pinned_netns <> "/resolv.conf:/etc/resolv.conf" | Just _ <- [sp.pinned_resolv_conf]]
                    <> ["NetworkNamespacePath=/run/netns/" <> sp.pinned_netns]
    ]

wgRefs :: NetSite -> Text -> [Ref]
wgRefs s wg =
    [ (theNode "wireguard-server" (WG.serverAt s silent ignoreTrack ignoreTrack ignoreTrack wg "/k" 1)).ref
    , (theNode "wireguard-client" (WG.clientAt s silent ignoreTrack ignoreTrack ignoreTrack wg "/k")).ref
    , (theNode "wireguard-peer" (WG.peerWithAt s silent ignoreTrack ignoreTrack ignoreTrack wg (WG.PeerKeyValue "K=") Nothing "0.0.0.0/0" Nothing)).ref
    , (theNode "wireguard-peer" (WG.peerWithAt s silent ignoreTrack ignoreTrack ignoreTrack wg (WG.PeerKeyFile ignoreTrack "/p") Nothing "0.0.0.0/0" Nothing)).ref
    ]

genName :: Gen Text
genName = do
    n <- choose (1, 15)
    s <- vectorOf n (elements (['a' .. 'z'] <> ['0' .. '9'] <> "-_"))
    pure (Text.pack s)

genOctet :: Gen Text
genOctet = Text.pack . show <$> choose (0 :: Int, 255)

genAddr :: Gen Text
genAddr = Text.intercalate "." <$> vectorOf 4 genOctet

genKey :: Gen Text
genKey = (<> "=") . Text.pack <$> vectorOf 43 (elements (['A' .. 'Z'] <> ['a' .. 'z'] <> ['0' .. '9'] <> "+/"))

genSite :: Gen NetSite
genSite = oneof [pure HostNetwork, InNetNs . NetNs <$> genName]

genWgCommand :: Gen WG.WgCommand
genWgCommand =
    oneof
        [ WG.SetupServer <$> genName <*> choose (1, 65535) <*> path
        , WG.SetupClient <$> genName <*> path
        , WG.AddPeer <$> genName <*> genKey <*> oneof [pure Nothing, Just <$> endpoint] <*> genAddr <*> oneof [pure Nothing, Just <$> choose (0, 600)]
        , WG.RemovePeer <$> genName <*> genKey
        , WG.ShowDump <$> genName
        , WG.SetEndpoint <$> genName <*> genKey <*> endpoint
        ]
  where
    path = ("/etc/wireguard/" <>) . Text.unpack <$> genName
    endpoint = (\a p -> a <> ":" <> Text.pack (show (p :: Int))) <$> genAddr <*> choose (1, 65535)

genSpec :: Gen PinnedEgress
genSpec =
    PinnedEgress
        <$> genName
        <*> genName
        <*> genAddr
        <*> choose (0, 32)
        <*> (("/etc/wireguard/" <>) . Text.unpack <$> genName)
        <*> genKey
        <*> ((\a p -> a <> ":" <> Text.pack (show (p :: Int))) <$> genAddr <*> choose (1, 65535))
        <*> elements ["0.0.0.0/0", "10.0.0.0/8", "0.0.0.0/0,::/0"]
        <*> oneof [pure Nothing, Just <$> choose (0, 600)]
        <*> oneof [pure Nothing, Just . ("nameserver " <>) <$> genAddr]

-------------------------------------------------------------------------------

dagOf :: Op -> Dag.Dag Extension
dagOf = Dag.foldDag Dag.sameRepresentative . evalDeps

theNode :: Text -> Op -> Extension
theNode short o = case [a.extension | a <- Map.elems (Dag.dagNodes (dagOf o)), a.shorthand == short] of
    [e] -> e
    es -> error ("expected one " <> Text.unpack short <> " node, got " <> show (length es))

-------------------------------------------------------------------------------
-- Layer 2

image :: String
image = "docker.io/library/alpine:3"

podman :: [String] -> IO (ExitCode, String, String)
podman args = readProcessWithExitCode "podman" args ""

inContainer :: String -> CreateProcess -> CreateProcess
inContainer name p = case cmdspec p of
    RawCommand exe args -> p{cmdspec = RawCommand "podman" (["exec", "-i", name, exe] <> args)}
    ShellCommand _ -> error "inContainer: a shell command"

inside :: String -> [String] -> IO (ExitCode, String, String)
inside name argv = podman (["exec", "-i", name] <> argv)

must :: String -> [String] -> IO String
must name argv = do
    (code, out, err) <- inside name argv
    assertEqual (unwords argv <> ": " <> err) ExitSuccess code
    pure out

-- | A privileged container of this test's own, with the tools installed, removed by its exact name afterwards.
withContainer :: (String -> IO a) -> IO a
withContainer act = do
    t <- getCPUTime
    let name = "salmon-pin-l2-" <> filter isAlphaNum (show t)
    (code, _, err) <- podman ["run", "-d", "--rm", "--privileged", "--name", name, image, "sleep", "900"]
    let cleanup = void (podman ["rm", "-f", "-t", "0", name])
    case code of
        ExitSuccess ->
            ( do
                (ok, _, apkErr) <- inside name ["apk", "add", "-q", "iproute2", "util-linux-misc", "libcap-utils", "bash", "wireguard-tools-wg", "socat", "nftables"]
                assertEqual ("apk add (needs network): " <> apkErr) ExitSuccess ok
                act name
            )
                `finally` cleanup
        _ -> cleanup >> assertFailure ("podman run " <> name <> ": " <> err)

far :: [String] -> [String]
far argv = ["nsenter", "--net=/run/netns/far"] <> argv

pinned :: [String] -> [String]
pinned argv = ["nsenter", "--net=/run/netns/salmon-pin"] <> argv

{- | The far end, by hand: a namespace @far@ on a veth (@10.200.0.1@ in the
container's namespace, @10.200.0.2@ in @far@), a WireGuard link @wgf@
(@10.66.0.1/24@, port 51820) whose one peer is the app's key, a TCP server
on port 8080 that answers with the source address it sees, and an nft
counter per incoming interface for that port. Keys are generated under
@\/etc\/wireguard\/@ (the only place the host's AppArmor profile for
@\/usr\/bin\/wg@ lets it read, inside the container too). Returns the far
end's public key.
-}
setupFar :: String -> IO Text
setupFar name = do
    let sh s = must name ["sh", "-c", s]
    _ <- sh "mkdir -p /etc/wireguard && umask 077 && for k in app far; do wg genkey > /etc/wireguard/$k.key && wg pubkey < /etc/wireguard/$k.key > /etc/wireguard/$k.pub; done"
    _ <- must name ["ip", "netns", "add", "far"]
    _ <- must name ["ip", "link", "add", "vh", "type", "veth", "peer", "name", "vf"]
    _ <- must name ["ip", "link", "set", "dev", "vf", "netns", "far"]
    _ <- must name ["ip", "address", "add", "10.200.0.1/24", "dev", "vh"]
    _ <- must name ["ip", "link", "set", "dev", "vh", "up"]
    _ <- must name (far ["ip", "address", "add", "10.200.0.2/24", "dev", "vf"])
    mapM_ (\d -> must name (far ["ip", "link", "set", "dev", d, "up"])) ["vf", "lo"]
    appPub <- Text.unpack . Text.strip . Text.pack <$> must name ["cat", "/etc/wireguard/app.pub"]
    _ <- must name (far ["ip", "link", "add", "wgf", "type", "wireguard"])
    _ <- must name (far ["wg", "set", "wgf", "listen-port", "51820", "private-key", "/etc/wireguard/far.key", "peer", appPub, "allowed-ips", "10.66.0.2/32"])
    _ <- must name (far ["ip", "address", "add", "10.66.0.1/24", "dev", "wgf"])
    _ <- must name (far ["ip", "link", "set", "dev", "wgf", "up"])
    _ <- must name (far ["nft", "add table inet t; add chain inet t in { type filter hook input priority 0; }; add rule inet t in iifname \"vf\" tcp dport 8080 counter; add rule inet t in iifname \"wgf\" tcp dport 8080 counter"])
    (d, _, derr) <- podman ["exec", "-d", name, "nsenter", "--net=/run/netns/far", "socat", "TCP-LISTEN:8080,fork,reuseaddr", "SYSTEM:echo $SOCAT_PEERADDR"]
    assertEqual ("far server: " <> derr) ExitSuccess d
    _ <- must name ["sh", "-c", "for i in $(seq 50); do nsenter --net=/run/netns/far ss -ltn | grep -q ':8080 ' && exit 0; sleep 0.1; done; exit 1"]
    Text.strip . Text.pack <$> must name ["cat", "/etc/wireguard/far.pub"]

-- | The far end's counters of TCP packets to port 8080: (arrived on the veth in clear, arrived through the tunnel).
counters :: String -> IO (Int, Int)
counters name = do
    out <- must name (far ["nft", "list", "chain", "inet", "t", "in"])
    let packetsOn dev = case [l | l <- lines out, ("iifname \"" <> dev <> "\"") `isInfixOf` l] of
            [l] -> read (takeWhile isDigit (dropWhile (not . isDigit) (snd (breakOn "packets" l))))
            ls -> error ("counter " <> dev <> ": " <> show ls)
    pure (packetsOn "vf", packetsOn "wgf")
  where
    breakOn needle hay = case [(take i hay, drop i hay) | i <- [0 .. length hay], needle `isPrefixOf'` drop i hay] of
        (x : _) -> x
        [] -> (hay, "")
    isPrefixOf' a b = take (length a) b == a

-- | A connection to the far end's server from a namespace (@Nothing@ for the container's own), with a deadline.
ask :: String -> Maybe [String] -> IO (ExitCode, String)
ask name ns = do
    let argv = ["timeout", "10", "socat", "-T3", "-", "TCP:10.200.0.2:8080,connect-timeout=3"]
    (code, out, _) <- podman (["exec", name] <> maybe argv (<> argv) ns)
    pure (code, filter (/= '\n') out)

layer2 :: [TestTree]
layer2 =
    [ testCase "the pinned service's traffic leaves only through the tunnel, and nothing leaks when it is down" $
        requireExecutable "podman" $ withContainer $ \name -> do
            farPub <- setupFar name
            let spec =
                    PinnedEgress
                        { pinned_netns = "salmon-pin"
                        , pinned_iface = "wgp0"
                        , pinned_address = "10.66.0.2"
                        , pinned_prefix = 24
                        , pinned_private_key_path = "/etc/wireguard/app.key"
                        , pinned_peer_public_key = farPub
                        , pinned_peer_endpoint = "10.200.0.2:51820"
                        , pinned_allowed_ips = "0.0.0.0/0"
                        , pinned_keepalive = Nothing
                        , pinned_resolv_conf = Nothing
                        }
                node = Pinned.pinnedEgressVia (inContainer name) silent noBins spec
                service = Just (pinned [])
                site = InNetNs (NetNs "salmon-pin")
                net = WG.Ipv4Cidr "10.66.0.2" 24
            runUp node >>= assertBool "run up"

            links <- must name (pinned ["ip", "-o", "link", "show"])
            assertEqual ("the namespace holds loopback and the tunnel only: " <> links) ["lo", "wgp0"] (sort (map linkName (lines links)))
            (onHost, _, _) <- inside name ["ip", "link", "show", "dev", "wgp0"]
            assertBool "no wgp0 in the container's own namespace" (onHost /= ExitSuccess)
            routes <- must name (pinned ["ip", "route", "show"])
            assertBool ("default route on the tunnel: " <> routes) ("default dev wgp0" `isInfixOf` routes)
            WG.checkIfaceVia (inContainer name . NetNs.atSite site) "wgp0" net >>= assertEqual "iface check inside" "Success" . show
            NetNs.checkLoopbackUp (inContainer name) (NetNs "salmon-pin") >>= assertEqual "loopback up inside" "Success" . show
            (lo, _, loErr) <- inside name (pinned ["ping", "-c", "1", "-W", "2", "127.0.0.1"])
            assertEqual ("the service reaches 127.0.0.1 inside: " <> loErr) ExitSuccess lo

            (code, seen) <- ask name service
            assertEqual "the service reaches the far end" ExitSuccess code
            assertEqual "the far end sees the tunnel address" "10.66.0.2" seen
            (clear, tunnelled) <- counters name
            assertEqual "nothing arrived in clear" 0 clear
            assertBool "it arrived through the tunnel" (tunnelled > 0)

            reports <- runUpCapturing node
            assertEqual
                "a second run up skips what has a check"
                ["netns", "netns-loopback", "wireguard-iface", "wireguard-peer"]
                (sort [a.shorthand | Skip a <- reports, a.shorthand `elem` ["netns", "netns-loopback", "wireguard-iface", "wireguard-peer"]])

            -- tunnel down at the far end: the peer is gone, nothing answers
            appPub <- Text.unpack . Text.strip . Text.pack <$> must name ["cat", "/etc/wireguard/app.pub"]
            _ <- must name (far ["wg", "set", "wgf", "peer", appPub, "remove"])
            (codeA, seenA) <- ask name service
            assertBool ("the far end's peer removed: no answer (" <> show codeA <> ", " <> seenA <> ")") (codeA /= ExitSuccess || null seenA)
            (clearA, _) <- counters name
            assertEqual "still nothing in clear" 0 clearA
            _ <- must name (far ["wg", "set", "wgf", "peer", appPub, "allowed-ips", "10.66.0.2/32"])

            -- tunnel down on the app's side: the link is down, there is no route anywhere
            _ <- must name (pinned ["ip", "link", "set", "dev", "wgp0", "down"])
            (codeB, seenB) <- ask name service
            assertBool ("the link down: no connection (" <> show codeB <> ", " <> seenB <> ")") (codeB /= ExitSuccess || null seenB)
            (clearB, _) <- counters name
            assertEqual "still nothing in clear" 0 clearB
            WG.checkIfaceVia (inContainer name . NetNs.atSite site) "wgp0" net >>= assertEqual "check notices" "Failure \"link not up: wgp0\"" . show

            -- run up puts it back
            runUp node >>= assertBool "run up again"
            (codeC, seenC) <- ask name service
            assertEqual "back through the tunnel" (ExitSuccess, "10.66.0.2") (codeC, seenC)

            -- control: the container's own namespace goes in clear, and the counter sees it
            (codeD, seenD) <- ask name Nothing
            assertEqual "the host's own traffic is not pinned" (ExitSuccess, "10.200.0.1") (codeD, seenD)
            (clearD, _) <- counters name
            assertBool "the clear counter counts" (clearD > 0)

            runDown node >>= assertBool "run down"
            (_, listed, _) <- inside name ["ip", "netns", "list"]
            assertBool ("namespace deleted: " <> listed) (not ("salmon-pin" `isInfixOf` listed))
            (gone, _, _) <- inside name ["ip", "link", "show", "dev", "wgp0"]
            assertBool "no link left behind" (gone /= ExitSuccess)
    ]
  where
    -- "2: wgp0: <POINTOPOINT,...> ..." -> "wgp0"
    linkName l = takeWhile (\c -> c /= ':' && c /= '@') (drop 1 (dropWhile (/= ' ') l))
