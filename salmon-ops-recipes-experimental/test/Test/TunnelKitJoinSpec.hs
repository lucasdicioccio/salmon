{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Layer 0 coverage for "SreBox.TunnelKitJoin", the salmon-binary kit
(spec 7.11): the Haskell reader of @join.json@ against the Rust kit's
fixtures and refusals, the kit's mesh view, its nft rules as nft lists
them, the folded graph, the seed and directive, and the key node on a
temporary directory. Nothing here runs @wg@, @nft@ or @sysctl@.
-}
module Test.TunnelKitJoinSpec (tests) where

import Control.Exception (try)
import qualified Data.Aeson as Aeson
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Base64 as Base64
import qualified Data.ByteString.Lazy as LByteString
import Data.Foldable (toList)
import Data.List (isInfixOf)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Options.Applicative as Opt
import Options.Generic (ParseRecord (..))
import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)

import Salmon.Actions.UpDown (CheckResult (..))
import Salmon.Builtin.Extension
import qualified Salmon.Builtin.Nodes.Netfilter as Nft
import Salmon.Op.Actions (Act (..))
import Salmon.Op.Configure (Configure (..))
import qualified Salmon.Op.Dag as Dag
import Salmon.Op.Ref (Ref, mkRef)
import SreBox.TunnelKitJoin
import SreBox.TunnelTurnup (Directive (..), Seed (..), configure)
import qualified SreBox.WireGuardMesh as Mesh

fixture :: FilePath -> IO ByteString.ByteString
fixture name = ByteString.readFile (".." </> "rs" </> "fixtures" </> name)

remapDoc :: JoinDoc
remapDoc =
    JoinDoc
        { join_endpoint = "203.0.113.7:51820"
        , join_edge_public_key = "HIgo9xNzJMWLKASShiTqIybxZ0U3wGLiUeJ1PKf8ykw="
        , join_address = "10.77.0.20"
        , join_subnet = "10.77.0.0/24"
        , join_keepalive = 25
        , join_ports = [(8080, 8080), (9000, 3000)]
        }

tests :: TestTree
tests =
    testGroup
        "TunnelKitJoinSpec: the salmon-binary kit (kernel WireGuard), Layer 0"
        [ testGroup "join.json, read in Haskell" readerTests
        , testGroup "the kit's view and rules" viewTests
        , testGroup "the graph" graphTests
        , testGroup "the seed and the directive" directiveTests
        , testGroup "the provided key" keyTests
        ]

readerTests :: [TestTree]
readerTests =
    [ testCase "both Rust fixtures parse, and render back byte for byte" $ do
        forM2 ["join.json", "join-remap.json"] $ \name -> do
            bytes <- fixture name
            case parseJoin (LByteString.fromStrict bytes) of
                Left ps -> assertFailure (name <> ": " <> show ps)
                Right j -> assertEqual name bytes (Text.encodeUtf8 (renderJoin j))
        remap <- fixture "join-remap.json"
        assertEqual "the remapped fixture's value" (Right remapDoc) (parseJoin (LByteString.fromStrict remap))
    , testCase "every refusal at once, as the Rust kit spells them" $ do
        let doc =
                "{\"version\": 2, \"endpoint\": \"nope\", \"edge_public_key\": \"short\", \"address\": \"10.78.0.1\","
                    <> " \"subnet\": \"10.77.0.0/24\", \"ports\": [0, {\"port\": 9000, \"local_port\": 3000, \"x\": 1}], \"extra\": true}"
        case parseJoin doc of
            Right j -> assertFailure ("accepted: " <> show j)
            Left ps -> do
                let has s = assertBool ("a refusal mentions " <> show s <> ": " <> show ps) (any (Text.isInfixOf s) ps)
                has "unknown key \"extra\""
                has "version 2.0 is not one this kit reads"
                has "keepalive_seconds: missing"
                has "ports: 0 is not a TCP port"
                has "ports: unknown key \"x\""
    , testCase "past the shape: endpoint, key, address outside the subnet, a port twice" $ do
        let j = remapDoc{join_endpoint = "nope", join_edge_public_key = "short", join_address = "10.78.0.1", join_ports = [(8080, 8080), (8080, 80)]}
            ps = joinProblems j
        assertEqual "four problems" 4 (length ps)
        assertBool (show ps) (any (Text.isInfixOf "outside subnet") ps)
        assertBool (show ps) (any (Text.isInfixOf "port 8080 is listed twice") ps)
        assertEqual "the fixture has none" [] (joinProblems remapDoc)
    , testCase "not JSON, not an object" $ do
        assertBool "not JSON" (either (any (Text.isInfixOf "not JSON")) (const False) (parseJoin "{"))
        assertEqual "not an object" (Left ["join.json is not a JSON object"]) (parseJoin "[]")
    , testCase "the directive's JSON form of join.json reads back" $
        assertEqual "" (Right remapDoc) (Aeson.eitherDecode (Aeson.encode remapDoc))
    ]
  where
    forM2 xs f = mapM_ f xs

kit :: KitJoin
kit = kitJoin "/run/secrets/tunnel.key" remapDoc

viewTests :: [TestTree]
viewTests =
    [ testCase "the mesh view: address with the subnet's prefix, one link to the edge on the subnet" $ do
        let h = kitHostSpec kit
        assertEqual "iface" "wg-tun" h.host_iface
        assertEqual "address" "10.77.0.20/24" h.host_addr
        assertEqual "port" 51820 h.host_port
        assertEqual "key" "/run/secrets/tunnel.key" h.host_privkey_path
        assertEqual
            "the link"
            [("edge", "HIgo9xNzJMWLKASShiTqIybxZ0U3wGLiUeJ1PKf8ykw=", Just "203.0.113.7:51820", ["10.77.0.0/24"], Just 25, False)]
            [(l.link_name, l.link_pubkey, l.link_endpoint, l.link_allowed_ips, l.link_keepalive, l.link_follow_endpoint) | l <- h.host_peers]
        assertEqual "no route, no forwarding" ([], [], Nothing) (h.host_routes, h.host_exit_pins, h.host_forwards)
    , testCase "a name endpoint is followed; a literal (v4 or bracketed v6) is not; keepalive 0 is kept as 0" $ do
        let follows ep = [l.link_follow_endpoint | l <- (kitHostSpec (kitJoin "/k" remapDoc{join_endpoint = ep})).host_peers]
        assertEqual "name" [True] (follows "edge.example.com:51820")
        assertEqual "v4" [False] (follows "203.0.113.7:51820")
        assertEqual "v6" [False] (follows "[2001:db8::1]:51820")
        assertEqual "keepalive 0" [Just 0] [l.link_keepalive | l <- (kitHostSpec (kitJoin "/k" remapDoc{join_keepalive = 0})).host_peers]
    , testCase "the subnet is rendered as a network, as nft lists it" $
        assertEqual "" [["10.77.0.0/24"]] [l.link_allowed_ips | l <- (kitHostSpec (kitJoin "/k" remapDoc{join_subnet = "10.77.0.9/24", join_address = "10.77.0.20"})).host_peers]
    , testCase "DNAT per tunnel port, accept per local port, in the words nft lists" $ do
        assertEqual
            "dnat"
            [ ["iifname", "\"wg-tun\"", "tcp", "dport", "8080", "dnat", "ip", "to", "127.0.0.1:8080"]
            , ["iifname", "\"wg-tun\"", "tcp", "dport", "9000", "dnat", "ip", "to", "127.0.0.1:3000"]
            ]
            [w | Nft.RawRule w <- kitDnatRules kit]
        let k2 = kit{kit_join = remapDoc{join_ports = [(8080, 80), (8443, 80)]}}
        assertEqual
            "accept, once per local port"
            [["iifname", "\"wg-tun\"", "ip", "saddr", "10.77.0.0/24", "ip", "daddr", "127.0.0.1", "tcp", "dport", "80", "ct", "status", "dnat", "accept"]]
            [w | Mesh.NftRuleSpec w <- kitAcceptRules k2]
        assertEqual "the input rules are the accepts" (kitAcceptRules kit) (kitHostSpec kit).host_input_rules
        assertEqual "route_localnet on the interface" Success (localnetVerdict "wg-tun" (Just "1") (Just "0"))
        assertEqual "or on all" Success (localnetVerdict "wg-tun" (Just "0") (Just "1"))
        assertEqual "neither" (Failure "route_localnet is 0 on wg-tun and unreadable on all") (localnetVerdict "wg-tun" (Just "0") Nothing)
    ]

isFailure :: CheckResult -> Bool
isFailure = \case
    Failure _ -> True
    _ -> False

foldOp :: Op -> Dag.Dag Extension
foldOp o = Dag.foldDag Dag.sameRepresentative (evalDeps o)

reachable :: Dag.Dag Extension -> Ref -> Set.Set Ref
reachable dag = go Set.empty . pure
  where
    go seen [] = seen
    go seen (r : rest)
        | r `Set.member` seen = go seen rest
        | otherwise =
            let next = toList (Map.findWithDefault mempty r (Dag.dagDependencies dag))
             in go (Set.insert r seen) (next <> rest)

graphTests :: [TestTree]
graphTests =
    [ testCase "the key is provided, not made; the interface, the peer, the rules and the sysctl, in order" $ do
        let dag = foldOp (kitJoinOp kit)
            nodes = Dag.dagNodes dag
            root = mkRef "tunnel-kit-kernel" ("wg-tun" :: Text, "/run/secrets/tunnel.key" :: FilePath)
            key = mkRef "tunnel-kit-key" ("/run/secrets/tunnel.key" :: FilePath)
            made = mkRef "wg-write-pk" ("/run/secrets/tunnel.key" :: FilePath)
            iface = mkRef "wg-iface" ("wg-tun" :: Text)
            peer = mkRef "wg-peer-value" ("wg-tun" :: Text, "HIgo9xNzJMWLKASShiTqIybxZ0U3wGLiUeJ1PKf8ykw=" :: Text)
            sysctl = mkRef "tunnel-kit-route-localnet" ("wg-tun" :: Text)
            dnat9000 = mkRef "nft-rule" ("kit_wg-tun" :: Text, "prerouting" :: Text, "iifname \"wg-tun\" tcp dport 9000 dnat ip to 127.0.0.1:3000" :: Text)
            accept3000 = mkRef "nft-rule" ("mesh_wg-tun" :: Text, "mesh-wg-tun" :: Text, "iifname \"wg-tun\" ip saddr 10.77.0.0/24 ip daddr 127.0.0.1 tcp dport 3000 ct status dnat accept" :: Text)
        assertEqual "no conflict" 0 (length (Dag.dagConflicts dag))
        assertEqual "one root" [root] (Dag.roots dag)
        mapM_ (\r -> assertBool ("present: " <> show r) (Map.member r nodes)) [key, iface, peer, sysctl, dnat9000, accept3000]
        assertBool "no key is generated" (not (Map.member made nodes))
        assertBool "the sysctl stands on the interface" (iface `Set.member` reachable dag sysctl)
        assertBool "the peer stands on the key" (key `Set.member` reachable dag peer)
        assertBool "no follow node for a literal endpoint" (null [r | (r, a) <- Map.toList nodes, "follow" `Text.isInfixOf` a.extension.help])
        let followed = foldOp (kitJoinOp (kitJoin "/k" remapDoc{join_endpoint = "edge.example.com:51820"}))
        assertEqual "a follow node for a name" 1 (length [r | (r, a) <- Map.toList (Dag.dagNodes followed), "follow" `Text.isPrefixOf` a.extension.help])
    , testCase "the root's notes carry the endpoint, ports and the edge's key; never the key file's bytes (none is read)" $ do
        let dag = foldOp (kitJoinOp kit)
            root = mkRef "tunnel-kit-kernel" ("wg-tun" :: Text, "/run/secrets/tunnel.key" :: FilePath)
        case Map.lookup root (Dag.dagNodes dag) of
            Nothing -> assertFailure "no root"
            Just a -> do
                assertBool (show a.extension.notes) (any (Text.isInfixOf "ports 8080,9000->3000") a.extension.notes)
                assertBool (show a.extension.notes) (any (Text.isInfixOf "edge public key HIgo9") a.extension.notes)
    , testCase "a directive with problems is one refused node naming them all" $ do
        let bad = kit{kit_iface = "wg.tun", kit_key_file = "relative.key", kit_join = remapDoc{join_keepalive = -1}}
            dag = foldOp (kitJoinOp bad)
        case Map.elems (Dag.dagNodes dag) of
            [a] -> do
                assertEqual "three problems" 3 (length a.extension.notes)
                r <- try (a.extension.up) :: IO (Either IOError ())
                assertBool "up throws" (either (const True) (const False) r)
            ns -> assertFailure ("expected one node, got " <> show (length ns))
    ]

parseSeed :: [String] -> Maybe Seed
parseSeed = Opt.getParseResult . Opt.execParserPure Opt.defaultPrefs (Opt.info parseRecord mempty)

directiveTests :: [TestTree]
directiveTests =
    [ testCase "kit-join seed: --join, --key-file and the options" $ do
        case parseSeed ["kit-join", "--join", "/j.json", "--key-file", "/k"] of
            Just (SeedKitJoin "/j.json" "/k" Nothing Nothing Nothing) -> pure ()
            _ -> assertFailure "kit-join seed"
        case parseSeed ["kit-join", "--join", "/j.json", "--key-file", "/k", "--name", "blog", "--iface", "wg-blog", "--listen-port", "51821"] of
            Just (SeedKitJoin "/j.json" "/k" (Just "blog") (Just "wg-blog") (Just 51821)) -> pure ()
            _ -> assertFailure "kit-join seed with options"
    , testCase "config reads join.json, not the key (absent here), and the directive round-trips" $
        withSystemTempDirectory "kitjoin" $ \dir -> do
            remap <- fixture "join-remap.json"
            ByteString.writeFile (dir </> "join.json") remap
            d <- gen configure (SeedKitJoin (dir </> "join.json") "/nonexistent/tunnel.key" (Just "blog") Nothing Nothing)
            case d of
                DirKitJoin k -> do
                    assertEqual "join" remapDoc k.kit_join
                    assertEqual "name" "blog" k.kit_name
                    assertEqual "key path" "/nonexistent/tunnel.key" k.kit_key_file
                    assertEqual "round trip" (Right d) (Aeson.eitherDecode (Aeson.encode d))
                    let keys = case Aeson.toJSON d of
                            Aeson.Object o -> Aeson.encode o
                            _ -> ""
                    assertBool "under kit_join" ("{\"kit_join\":" `LByteString.isPrefixOf` keys)
                _ -> assertFailure "not a kit_join directive"
    , testCase "config refuses a bad join.json naming every problem" $
        withSystemTempDirectory "kitjoin" $ \dir -> do
            ByteString.writeFile (dir </> "join.json") "{\"version\": 1, \"ports\": []}"
            r <- try (gen configure (SeedKitJoin (dir </> "join.json") "/k" Nothing Nothing Nothing)) :: IO (Either IOError Directive)
            case r of
                Left e -> do
                    let msg = show e
                    mapM_ (\s -> assertBool (s <> " in " <> msg) (s `isInfixOf` msg)) ["endpoint: missing", "ports: missing, empty", "keepalive_seconds: missing"]
                Right _ -> assertFailure "accepted"
    , testCase "an unknown key in the directive is refused" $
        assertBool "" (either (const True) (const False) (Aeson.eitherDecode "{\"kit_join\": {\"name\": \"k\", \"iface\": \"wg-tun\", \"listen_port\": 51820, \"key_file\": \"/k\", \"join\": {}, \"private_key\": \"x\"}}" :: Either String Directive))
    ]

keyTests :: [TestTree]
keyTests =
    [ testCase "route_localnet: written under the root; all=1 satisfies; a read-only one fails up naming --sysctl" $
        withSystemTempDirectory "kitjoin" $ \dir -> do
            let conf name = dir </> "net/ipv4/conf" </> name
                node = case Map.elems (Dag.dagNodes (foldOp (routeLocalnetAt dir kit))) of
                    [a] -> a.extension
                    _ -> error "one node"
            mapM_ (createDirectoryIfMissing True . conf) ["all", "wg-tun"]
            writeFile (conf "all" </> "route_localnet") "0\n"
            writeFile (conf "wg-tun" </> "route_localnet") "0\n"
            node.check >>= \r -> assertBool (show r) (isFailure r)
            node.up
            readFile (conf "wg-tun" </> "route_localnet") >>= assertEqual "written" "1\n"
            node.check >>= assertEqual "satisfied" Success
            -- only all: satisfied without writing the interface's
            writeFile (conf "wg-tun" </> "route_localnet") "0\n"
            writeFile (conf "all" </> "route_localnet") "1\n"
            node.check >>= assertEqual "all" Success
            -- neither, and the interface's cannot be written (no such directory): up fails naming the remedy
            writeFile (conf "all" </> "route_localnet") "0\n"
            let other = case Map.elems (Dag.dagNodes (foldOp (routeLocalnetAt dir kit{kit_iface = "wg-other"}))) of
                    [a] -> a.extension
                    _ -> error "one node"
            r <- try other.up :: IO (Either IOError ())
            assertBool (show r) (either (\e -> "--sysctl net.ipv4.conf.all.route_localnet=1" `isInfixOf` show e) (const False) r)
    , testCase "missing, not a key, a key: Failure, Failure, Success; up throws without the bytes" $
        withSystemTempDirectory "kitjoin" $ \dir -> do
            let path = dir </> "tunnel.key"
                ext = case Map.elems (Dag.dagNodes (foldOp (providedKey path))) of
                    [a] -> a.extension
                    _ -> error "one node"
            ext.check >>= \case
                Failure why -> assertBool (show why) ("does not exist" `Text.isInfixOf` why)
                other -> assertFailure ("missing: " <> show other)
            r1 <- try ext.up :: IO (Either IOError ())
            assertBool "up throws on a missing key" (either (\e -> "never makes one" `isInfixOf` show e) (const False) r1)
            let notAKey = "this-is-not-a-wireguard-key-but-a-secret-ish-line"
            ByteString.writeFile path notAKey
            ext.check >>= \case
                Failure why -> do
                    assertBool (show why) ("does not hold a WireGuard private key" `Text.isInfixOf` why)
                    assertBool "the bytes are not in the reason" (not (Text.decodeUtf8 notAKey `Text.isInfixOf` why))
                other -> assertFailure ("garbage: " <> show other)
            r2 <- try ext.up :: IO (Either IOError ())
            assertBool "up throws without the bytes" (either (\e -> not (show notAKey `isInfixOf` show e) && not ("secret-ish" `isInfixOf` show e)) (const False) r2)
            let key = Base64.encode (ByteString.pack [1 .. 32])
            ByteString.writeFile path (key <> "\n")
            ext.check >>= \case
                Success -> pure ()
                other -> assertFailure ("a key: " <> show other)
            ext.up
            ext.down
            present <- ByteString.readFile path
            assertEqual "down keeps it" (key <> "\n") present
    ]
