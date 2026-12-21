{- | Layer 0 coverage for "SreBox.TunnelEdge" (F5 of
@specs\/self-hosted-tunnel.md@): the directive's refusals, the rendered zone,
the edge's view of the mesh, the proxy's route table, the firewall rule, the
port-53 verdict on @ss@ fixtures, and the shape of the folded graph. Nothing
here runs WireGuard, nft, microdns, nginx or an ACME order.
-}
module Test.TunnelEdgeSpec (tests) where

import Control.Exception (SomeException, try)
import System.Exit (ExitCode (..))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Lazy as LByteString
import Data.Foldable (toList)
import Data.List (isInfixOf)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, doesFileExist, removeDirectoryRecursive)
import Data.Bits ((.&.))
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Posix.Files (fileMode, getFileStatus)
import System.Process (readProcessWithExitCode)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)
import Test.ShortTemp (withShortTempDirectory, withShortTempDirectoryOnDisk)

import Salmon.Actions.UpDown (CheckResult (..))
import Salmon.Builtin.Extension
import qualified Salmon.Builtin.Nodes.Acme as Acme
import qualified Salmon.Builtin.Nodes.AppArmor as AA
import qualified Salmon.Builtin.Nodes.Certificates as Certs
import qualified Salmon.Builtin.Nodes.Debian.Package as DebPackage
import qualified Salmon.Builtin.Nodes.Netfilter as Nft
import qualified Salmon.Builtin.Nodes.Nginx.Edge as NginxEdge
import qualified Salmon.Builtin.Nodes.Systemd as Systemd
import qualified Salmon.Builtin.Nodes.WireGuard as WG
import Salmon.Op.Actions (Act (..))
import qualified Salmon.Op.Dag as Dag
import qualified Salmon.Op.Ledger as Ledger
import Salmon.Op.Ref (Ref, mkRef)
import Salmon.Op.Track (Track (..))
import Salmon.Reporter (silent)
import qualified SreBox.MicroDNS as MicroDNS
import SreBox.TunnelEdge
import qualified SreBox.WireGuardMesh as Mesh

nasKey, blogKey :: Text
nasKey = "bmFzLXB1YmxpYy1rZXktYnl0ZXMtMDEyMzQ1Njc4OTA="
blogKey = "YmxvZy1wdWJsaWMta2V5LWJ5dGVzLTAxMjM0NTY3ODk="

-- | The edge's public key, as the turnup would read it back from the edge.
edgeKey :: Text
edgeKey = "ZWRnZS1wdWJsaWMta2V5LWJ5dGVzLTAxMjM0NTY3ODk="

base :: EdgeSpec
base =
    (edgeSpec "tun" "tun.example.com" "203.0.113.7" "ops@example.com")
        { edge_spokes =
            [ Spoke "nas" "10.77.0.10" nasKey [SpokeRoute "photos" 2342]
            , Spoke "blog" "10.77.0.20" blogKey [SpokeRoute "blog" 8080, SpokeRoute "www" 8080]
            ]
        }

tests :: TestTree
tests =
    testGroup
        "SreBox.TunnelEdge"
        [ testGroup "directive" directiveTests
        , testGroup "rendering" renderingTests
        , testGroup "graph" graphTests
        , testGroup "SreBox.MicroDNS unit options" microdnsTests
        , testGroup "under run serve (F10)" serveTests
        , testGroup "run down keeps (escalation 5fed85bb)" downTests
        , testGroup "run down deletes the interface and the nft table (feature fbe643eb)" teardownTests
        , testGroup "the table and its chain are checked; a rename under serve (feature 133a1b15)" teardownCheckTests
        , testGroup "AppArmor's wg profile (card 3494b183)" apparmorTests
        , testGroup "an uploaded microdns (feature 4c244621)" microdnsUploadTests
        , testGroup "the ACME renewal window (feature 291943db)" renewalWindowTests
        ]

refusedWith :: Text -> EdgeSpec -> IO ()
refusedWith needle s =
    assertBool
        ("expected a refusal mentioning " <> show needle <> ", got " <> show (problems s))
        (any (needle `Text.isInfixOf`) (problems s))

directiveTests :: [TestTree]
directiveTests =
    [ testCase "the example has no problem" $ assertEqual "" [] (problems base)
    , testCase "defaults: a dedicated interface named for the tunnel, state under /var/lib" $ do
        assertEqual "" "wg-tun" base.edge_wg_iface
        assertEqual "" 51820 base.edge_wg_port
        assertEqual "" "/var/lib/salmon-tunnel/tun" base.edge_state_dir
    , testCase "every refusal is collected" $ do
        let bad =
                base
                    { edge_name = "Tun-1"
                    , edge_domain = "example"
                    , edge_public_address = "edge.example.com"
                    , edge_wg_iface = "wg-a-very-long-name"
                    , edge_microdns_web_port = 443
                    , edge_state_dir = "var/lib/x"
                    , edge_acme_directory = "http://acme.example.com/dir"
                    , edge_acme_email = "ops"
                    }
        assertBool ("several refusals: " <> show (problems bad)) (length (problems bad) >= 8)
    , testCase "a route that is not one lowercase label is refused" $ do
        refusedWith "not a single lowercase DNS label" (withRoutes [SpokeRoute "a.b" 80])
        refusedWith "not a single lowercase DNS label" (withRoutes [SpokeRoute "Blog" 80])
        refusedWith "not a single lowercase DNS label" (withRoutes [SpokeRoute "*" 80])
    , testCase "ns is the zone's name server, not a route" $ refusedWith "reserved" (withRoutes [SpokeRoute "ns" 80])
    , testCase "two routes with one name are refused, across spokes too" $ do
        let s = base{edge_spokes = base.edge_spokes <> [Spoke "other" "10.77.0.30" "b3RoZXI=" [SpokeRoute "blog" 80]]}
        refusedWith "more than once" s
    , testCase "a route port out of range is refused" $ refusedWith "not a port" (withRoutes [SpokeRoute "x" 70000])
    , testCase "the mesh's refusals are the edge's: outside the subnet, the hub's address, a spoke named edge, a shared key" $ do
        refusedWith "outside the mesh subnet" base{edge_spokes = [Spoke "far" "10.78.0.1" "ZmFy" []]}
        refusedWith "declared by several peers" base{edge_spokes = [Spoke "hub" "10.77.0.1" "aHVi" []]}
        refusedWith "two peers are named edge" base{edge_spokes = [Spoke "edge" "10.77.0.9" "ZWRnZQ==" []]}
        refusedWith "share one public key" base{edge_spokes = [Spoke "a" "10.77.0.2" "c2FtZQ==" [], Spoke "b" "10.77.0.3" "c2FtZQ==" []]}
    , testCase "the directive round-trips through JSON (what the turnup, F6, hands the edge)" $
        assertEqual "" (Just base) (Aeson.decode (Aeson.encode base))
    ]
  where
    withRoutes rs = base{edge_spokes = [Spoke "only" "10.77.0.40" "b25seQ==" rs]}

renderingTests :: [TestTree]
renderingTests =
    [ testCase "the zone: apex, ns, then one A per route, all to the edge" $
        assertEqual
            ""
            ( Text.unlines
                [ "A tun.example.com. 203.0.113.7"
                , "A ns.tun.example.com. 203.0.113.7"
                , "A photos.tun.example.com. 203.0.113.7"
                , "A blog.tun.example.com. 203.0.113.7"
                , "A www.tun.example.com. 203.0.113.7"
                ]
            )
            (renderZone base)
    , testCase "microdns serves the domain as an absolute apex, with that zone" $ do
        let setup = microdnsSetup base
        assertEqual "" "tun.example.com." setup.microdns_setup_apex
        assertEqual "" 8053 setup.microdns_setup_portnum
        assertEqual "" (renderZone base) setup.microdns_setup_zoneFileContents
        assertBool "state under the state dir" ("/var/lib/salmon-tunnel/tun/microdns/" `isInfixOf` setup.microdns_setup_localSecretPath)
    , testCase "the edge is a hub: every spoke a /32 with no endpoint and no keepalive, no route, no forwarding, no accept rule" $ do
        host <- either (assertFailure . show) pure (edgeHost base)
        assertEqual "" "10.77.0.1/24" host.host_addr
        assertEqual "" "wg-tun" host.host_iface
        assertEqual "" 51820 host.host_port
        assertEqual
            ""
            [ ("nas", nasKey, ["10.77.0.10/32"], Nothing, Nothing)
            , ("blog", blogKey, ["10.77.0.20/32"], Nothing, Nothing)
            ]
            [(l.link_name, l.link_pubkey, l.link_allowed_ips, l.link_endpoint, l.link_keepalive) | l <- host.host_peers]
        assertEqual "" [] host.host_routes
        assertEqual "" Nothing host.host_forwards
        assertEqual "" [] host.host_input_rules
    , testCase "a spoke's view: the edge with its endpoint and a keepalive, and only the edge reaching its route ports" $ do
        spoke <- either (assertFailure . show) pure (Mesh.genHost (meshSeedFor edgeKey base) "blog")
        assertEqual
            ""
            [("edge", edgeKey, Just "203.0.113.7:51820", Just 25, ["10.77.0.1/32"])]
            [(l.link_name, l.link_pubkey, l.link_endpoint, l.link_keepalive, l.link_allowed_ips) | l <- spoke.host_peers]
        assertEqual "" [Mesh.NftRuleSpec ["iifname", "\"wg-tun\"", "ip", "saddr", "10.77.0.1", "tcp", "dport", "8080", "accept"]] spoke.host_input_rules
    , testCase "the prune's identity: the interface, its port and the hub's address" $ do
        let d = dedicatedIface base
        assertEqual "" ("wg-tun", 51820, "10.77.0.1/24") (d.dedicatedName, d.dedicatedListenPort, WG.nettxt d.dedicatedAddress)
    , testCase "the proxy: one server per route to the spoke's address, the wildcard certificate for all" $ do
        let cfg = nginxConfig base
            table = NginxEdge.renderRouteTable cfg
        assertEqual "" [] (NginxEdge.validate cfg)
        assertEqual "" "/var/lib/salmon-tunnel/tun/acme/cert/wildcard.pem" cfg.edge_tls.tls_cert
        assertEqual "" "/var/lib/salmon-tunnel/tun/acme/key/wildcard.key" cfg.edge_tls.tls_key
        mapM_
            (\(n, up) -> assertBool (show n) (("server_name " <> n <> ";") `Text.isInfixOf` table && ("proxy_pass http://" <> up <> ";") `Text.isInfixOf` table))
            [("photos.tun.example.com", "10.77.0.10:2342"), ("blog.tun.example.com", "10.77.0.20:8080"), ("www.tun.example.com", "10.77.0.20:8080")]
        assertEqual "every route uses the edge's certificate" [Nothing, Nothing, Nothing] (fmap (.route_tls) cfg.edge_routes)
    , testCase "the certificate is the wildcard alone" $ assertEqual "" "*.tun.example.com" (wildcardName base)
    , testCase "microdns's web port is dropped on every interface but lo, in the tunnel's own table" $ do
        let Nft.RawRule ws = webPortDropRule base
        assertEqual "" "iifname != \"lo\" tcp dport 8053 drop" (Text.unwords ws)
        let c = webPortChain base
        assertEqual "" ("tunnel_tun", "microdns-web") (c.chainTable.tableName, c.chainName)
    , testCase "port 53: nothing, or microdns alone, is fine; resolved's stub is refused by name" $ do
        assertEqual "" Success (port53Verdict (port53Holders ""))
        assertEqual "" Success (port53Verdict (port53Holders microdnsOnly))
        assertEqual "" ["systemd-resolve", "microdns"] (port53Holders resolvedAndMicrodns)
        case port53Verdict (port53Holders resolvedAndMicrodns) of
            Failure why -> assertBool (show why) ("systemd-resolve" `Text.isInfixOf` why && not ("microdns," `Text.isInfixOf` why))
            other -> assertFailure (show other)
        case port53Verdict (port53Holders noOwner) of
            Failure why -> assertBool (show why) ("?" `Text.isInfixOf` why)
            other -> assertFailure (show other)
    ]
  where
    microdnsOnly = "UNCONN 0      0            0.0.0.0:53        0.0.0.0:*    users:((\"microdns\",pid=812,fd=11))\n"
    resolvedAndMicrodns =
        Text.unlines
            [ "UNCONN 0      0      127.0.0.53%lo:53        0.0.0.0:*    users:((\"systemd-resolve\",pid=401,fd=13))"
            , "UNCONN 0      0            0.0.0.0:53        0.0.0.0:*    users:((\"microdns\",pid=812,fd=11))"
            ]
    noOwner = "UNCONN 0      0      127.0.0.53%lo:53        0.0.0.0:*\n"

-------------------------------------------------------------------------------

foldEdge :: EdgeSpec -> Dag.Dag Extension
foldEdge s = Dag.foldDag Dag.sameRepresentative (evalDeps (edgeOp silent debianBinaries s))

-- | Every node this one waits for, transitively.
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
    [ testCase "folds without conflicts" $ assertEqual "" 0 (length (Dag.dagConflicts (foldEdge base)))
    , testCase "the order: hub, then prune; microdns after its secret, certificate, firewall rule and port check; ACME after microdns; nginx after ACME and the prune" $ do
        let dag = foldEdge base
            nginxUnit = mkRef "systemd-unit" ("nginx.service" :: Text)
            microdnsUnit = mkRef "systemd-unit" ("salmon-microdns.service" :: Text)
            prune = mkRef "wg-peers-exactly" ("wg-tun" :: Text)
            iface = mkRef "wg-iface" ("wg-tun" :: Text)
            acme = mkRef "acme-sign" ("*.tun.example.com" :: Text)
            webRule = mkRef "nft-rule" (("tunnel_tun" :: Text), ("microdns-web" :: Text), ("iifname != \"lo\" tcp dport 8053 drop" :: Text))
            port53 = mkRef "tunnel-edge-port53-free" ("udp/53" :: Text)
            secret = mkRef "file-copy" ("/var/lib/salmon-tunnel/tun/microdns/hmac.secret" :: FilePath, "/opt/rundir/microdns/microdns.secret" :: FilePath)
            present r = assertBool ("no node " <> show r) (Map.member r (Dag.dagNodes dag))
            before a b = assertBool (show b <> " does not wait for " <> show a) (a `Set.member` reachable dag b)
        mapM_ present [nginxUnit, microdnsUnit, prune, iface, acme, webRule, port53, secret]
        iface `before` prune
        prune `before` nginxUnit
        acme `before` nginxUnit
        microdnsUnit `before` acme
        webRule `before` microdnsUnit
        port53 `before` microdnsUnit
        -- the copy into microdns's run directory waits for what makes the file
        webRule `before` secret
    , testCase "each unit is followed by its staleness guard, watching its unit file and what it reads; ACME waits for microdns's guard" $ do
        let dag = foldEdge base
            nginxUnit = mkRef "systemd-unit" ("nginx.service" :: Text)
            microdnsUnit = mkRef "systemd-unit" ("salmon-microdns.service" :: Text)
            nginxGuard = mkRef "tunnel-edge-restart-if-stale" ("nginx.service" :: Text)
            microdnsGuard = mkRef "tunnel-edge-restart-if-stale" ("salmon-microdns.service" :: Text)
            acme = mkRef "acme-sign" ("*.tun.example.com" :: Text)
            before a b = assertBool (show b <> " does not wait for " <> show a) (a `Set.member` reachable dag b)
            notesOf r = maybe [] (\act -> act.extension.notes) (Map.lookup r (Dag.dagNodes dag))
        nginxUnit `before` nginxGuard
        microdnsUnit `before` microdnsGuard
        microdnsGuard `before` acme
        assertBool "nginx's guard watches its unit file and route table" $
            all (`elem` notesOf nginxGuard) ["watches /etc/systemd/system/nginx.service", "watches /etc/nginx/salmon-edge/routes.conf"]
        assertBool "microdns's guard watches its unit file and zone" $
            all (`elem` notesOf microdnsGuard) ["watches " <> Text.pack MicroDNS.unitFilePath, "watches " <> Text.pack MicroDNS.zoneFilePath]
    , testCase "staleVerdict: compared at microseconds, a file changed before the start is not stale" $ do
        let shown = ["ActiveState=active", "InactiveExitTimestamp=Sat 2026-12-12 02:53:41.720439 UTC"]
            started = 1797044021.720439
        assertEqual "written earlier in the same second" Success (staleVerdict shown [("/u", started - 0.5)])
        case staleVerdict shown [("/u", started - 0.5), ("/z", started + 0.000002)] of
            Failure why -> assertBool (Text.unpack why) ("/z" `Text.isInfixOf` why && not ("/u" `Text.isInfixOf` why))
            other -> assertFailure ("a later change is stale: " <> show other)
        assertEqual "nothing watched exists" Success (staleVerdict shown [])
        assertEqual "activating" Unknown (staleVerdict ["ActiveState=activating"] [])
        assertEqual "an unreadable start" Unknown (staleVerdict ["ActiveState=active", "InactiveExitTimestamp="] [])
        case staleVerdict ["ActiveState=failed"] [] of
            Failure _ -> pure ()
            other -> assertFailure ("a failed unit is restarted: " <> show other)
    , testCase "the prune names every spoke's key, its port and the hub address" $ do
        let dag = foldEdge base
        act <- maybe (assertFailure "no prune") pure (Map.lookup (mkRef "wg-peers-exactly" ("wg-tun" :: Text)) (Dag.dagNodes dag))
        let ns = Text.unlines act.extension.notes
        assertBool "nas" (nasKey `Text.isInfixOf` ns)
        assertBool "blog" (blogKey `Text.isInfixOf` ns)
        assertBool "port and address" ("listen-port 51820, address 10.77.0.1/24" `Text.isInfixOf` ns)
    , testCase "a dropped spoke leaves the graph: its peer node and its route are gone, the prune declares one key fewer" $ do
        let fewer = base{edge_spokes = take 1 base.edge_spokes}
            dag = foldEdge fewer
            peerRefs = [r | (r, a) <- Map.toList (Dag.dagNodes dag), a.extension.help == "wireguard peer on wg-tun"]
        assertEqual "" 1 (length peerRefs)
        assertEqual "" [] (problems fewer)
        assertBool "no blog route" (not ("blog.tun.example.com" `Text.isInfixOf` NginxEdge.renderRouteTable (nginxConfig fewer)))
    , testCase "no byte of a key file under the state directory is in any help or notes" $ withShortTempDirectory "tun-edge-keys" $ \dir -> do
        let s = base{edge_state_dir = dir}
            paths = edgePaths s
        createDirectoryIfMissing True (dir </> "wireguard")
        -- what wg genkey would have written; the graph is built after it exists
        let secretKey = "aGVsbG8tdGhpcy1pcy1hLXByaXZhdGUta2V5LWZpeHQ="
        ByteString.writeFile paths.path_wg_private_key (Text.encodeUtf8 secretKey)
        let texts = concat [a.extension.help : a.extension.notes | a <- Map.elems (Dag.dagNodes (foldEdge s))]
        removeDirectoryRecursive dir
        assertBool "graph has nodes" (length texts > 20)
        assertBool "key bytes in a help or note" (not (any (secretKey `Text.isInfixOf`) texts))
    , testCase "an invalid directive is one node that throws every refusal" $ do
        let bad = base{edge_name = "Bad Name", edge_public_address = "nope"}
            dag = foldEdge bad
        assertEqual "" 1 (Map.size (Dag.dagNodes dag))
        act <- maybe (assertFailure "no refusal node") pure (Map.lookup (mkRef "tunnel-edge-refused" ("Bad Name" :: Text)) (Dag.dagNodes dag))
        assertEqual "" (problems bad) act.extension.notes
        r <- try act.extension.up
        case r of
            Left (InvalidEdge ps) -> assertEqual "" (problems bad) ps
            Right () -> assertFailure "up did not throw"
    ]

serveTests :: [TestTree]
serveTests =
    [ testCase "with no role, and as the unit's tending copy, the edge is the same graph: same nodes, help, notes and edges" $ do
        let plain = foldEdge base
            tending = foldEdge base{edge_serve = Just ServeTending}
        assertEqual "" (describe plain) (describe tending)
        assertEqual "" (Dag.dagDependencies plain) (Dag.dagDependencies tending)
    , testCase "installing: every node of the edge as it is, then the binary, the directive and the unit, then its staleness guard" $ do
        let plain = foldEdge base
            dag = foldEdge installing
            unit = mkRef "systemd-unit" ("salmon-tunnel-tun.service" :: Text)
            guard = mkRef "tunnel-edge-restart-if-stale" ("salmon-tunnel-tun.service" :: Text)
            edgeRoot = mkRef "tunnel-edge" ("tun" :: Text)
            binary = mkRef "tunnel-edge-serve-binary" ("/var/lib/salmon-tunnel/tun/serve/salmon-tunnel" :: FilePath)
            directive = mkRef "file-contents" ("/var/lib/salmon-tunnel/tun/serve/edge.json" :: FilePath)
            root = mkRef "tunnel-edge-served" ("tun" :: Text)
            before a b = assertBool (show b <> " does not wait for " <> show a) (a `Set.member` reachable dag b)
            notesOf r = maybe [] (\act -> act.extension.notes) (Map.lookup r (Dag.dagNodes dag))
        assertEqual "no conflict" 0 (length (Dag.dagConflicts dag))
        assertBool "every node of the edge, described as with no role" (describe plain `Map.isSubmapOf` describe dag)
        mapM_ (\r -> assertBool ("no node " <> show r) (Map.member r (Dag.dagNodes dag))) [unit, guard, binary, directive, root]
        edgeRoot `before` unit
        binary `before` unit
        directive `before` unit
        unit `before` guard
        guard `before` root
        assertBool "the guard watches the unit file, the directive and the binary" $
            all
                (`elem` notesOf guard)
                [ "watches /etc/systemd/system/salmon-tunnel-tun.service"
                , "watches /var/lib/salmon-tunnel/tun/serve/edge.json"
                , "watches /var/lib/salmon-tunnel/tun/serve/salmon-tunnel"
                ]
    , testCase "installing: run down disables the serve unit (its note on its node only); microdns and nginx carry their own (feature 1760ba6f)" $ do
        let dag = foldEdge installing
            unit = mkRef "systemd-unit" ("salmon-tunnel-tun.service" :: Text)
            note = Systemd.disablingNote (serveUnitConfig installing)
            notesOf r = maybe [] (\act -> act.extension.notes) (Map.lookup r (Dag.dagNodes dag))
            carrying = [r | (r, act) <- Map.toList (Dag.dagNodes dag), note `elem` act.extension.notes]
        assertEqual "" [unit] carrying
        assertEqual "" "run down disables salmon-tunnel-tun.service (systemctl disable --now), so /etc/systemd/system/multi-user.target.wants/salmon-tunnel-tun.service does not dangle" note
        assertEqual "the note comes last, after the service's own" (Just note) (if null (notesOf unit) then Nothing else Just (last (notesOf unit)))
        let microdns = mkRef "systemd-unit" MicroDNS.unitTarget
            nginx = mkRef "systemd-unit" ("nginx.service" :: Text)
            disabling r = [n | n <- notesOf r, "run down disables " `Text.isPrefixOf` n]
        assertEqual "" ["run down disables salmon-microdns.service (systemctl disable --now), so /etc/systemd/system/multi-user.target.wants/salmon-microdns.service does not dangle"] (disabling microdns)
        assertEqual "" ["run down disables nginx.service (systemctl disable --now), so /etc/systemd/system/multi-user.target.wants/nginx.service does not dangle"] (disabling nginx)
        assertEqual "the serve unit carries its note once" [note] (disabling unit)
        assertEqual
            "the serve unit's down with its file there"
            [Just ["systemctl", "disable", "--now", "salmon-tunnel-tun.service"]]
            (map Systemd.disableStepArgv (Systemd.disableSteps (serveUnitConfig installing) True Nothing))
    , testCase "the unit runs the copy under run serve on the directive, with a listener, as root, enabled" $ do
        let rendered = Systemd.render_config (serveUnitConfig installing)
        assertEqual "" "salmon-tunnel-tun.service" (Systemd.config_target (serveUnitConfig installing))
        mapM_
            (\l -> assertBool ("missing " <> show l <> " in\n" <> Text.unpack rendered) (l `elem` Text.lines rendered))
            [ "ExecStart=/var/lib/salmon-tunnel/tun/serve/salmon-tunnel run serve --up-directive /var/lib/salmon-tunnel/tun/serve/edge.json --listen /var/lib/salmon-tunnel/tun/serve/serve.sock"
            , "User=root"
            , "Restart=on-failure"
            , "After=network-online.target"
            , "WantedBy=multi-user.target"
            ]
    , testCase "the unit's directive is this edge as the tending copy, under the binary's edge key" $ do
        case Aeson.decode (serveDirectiveJson installing) of
            Just (Aeson.Object o) -> case Aeson.fromJSON <$> KeyMap.lookup "edge" o of
                Just (Aeson.Success s) -> assertEqual "" installing{edge_serve = Just ServeTending} s
                other -> assertFailure ("not an edge directive: " <> show other)
            other -> assertFailure ("not an object: " <> show other)
    , testCase "edge_serve: absent decodes as no role, a value other than install or tending is refused" $ do
        let encoded = Aeson.encode base
            withoutField = case Aeson.decode encoded of
                Just (Aeson.Object o) -> Aeson.encode (Aeson.Object (KeyMap.delete "edge_serve" o))
                _ -> encoded
        assertEqual "" (Just base) (Aeson.decode withoutField)
        assertEqual "" (Just installing) (Aeson.decode (Aeson.encode installing))
        assertEqual "" (Nothing :: Maybe ServeRole) (Aeson.decode "\"forever\"")
    , testCase "applying is Failure or Unknown; Success, Completed and Immaterial stop nothing" $ do
        assertBool "failure" (needsApplying (Failure "x"))
        assertBool "unknown" (needsApplying Unknown)
        assertBool "success" (not (needsApplying Success))
        assertBool "completed" (not (needsApplying Completed))
        assertBool "immaterial" (not (needsApplying Immaterial))
    , testCase "standing down changes no help, note or ref, and does not touch a check" $ do
        let edge = edgeOp silent debianBinaries base
            plain = Dag.foldDag Dag.sameRepresentative (evalDeps edge)
            wrapped = Dag.foldDag Dag.sameRepresentative (evalDeps (standingDown "salmon-tunnel-tun.service" edge))
        assertEqual "" (describe plain) (describe wrapped)
        assertEqual "" (Dag.dagDependencies plain) (Dag.dagDependencies wrapped)
    , testCase "the hub's wg-server check: the declared port and the key file's public key, else Failure" $ do
        assertEqual "" Success (serverVerdict 51820 "51820" edgeKey edgeKey)
        let failing what v = case v of
                Failure _ -> pure ()
                other -> assertFailure (what <> ": " <> show other)
        failing "a re-created interface has no key" (serverVerdict 51820 "34205" "(none)" edgeKey)
        failing "another port" (serverVerdict 51820 "34205" edgeKey edgeKey)
        failing "another key" (serverVerdict 51820 "51820" blogKey edgeKey)
    , testCase "the wg-server node gets a check; its help, notes and every other node are unchanged" $ do
        let hostOp = edgeOp silent debianBinaries base
            plain = Dag.foldDag Dag.sameRepresentative (evalDeps hostOp)
            checked = Dag.foldDag Dag.sameRepresentative (evalDeps (serverChecked base hostOp))
        assertEqual "" (describe plain) (describe checked)
        assertBool "the edge has a wg-server node" (Map.member (mkRef "wg-server" ("wg-tun" :: Text)) (Dag.dagNodes plain))
    , testCase "a state directory too long for the unit's socket is refused when installing only" $ do
        let deep = "/" <> concat (replicate 30 "abc/") <> "state"
        refusedWith "unix socket path" installing{edge_state_dir = deep}
        assertBool "no role: no refusal" (not (any ("unix socket" `Text.isInfixOf`) (problems base{edge_state_dir = deep})))
    ]
  where
    installing = base{edge_serve = Just ServeInstall}
    describe :: Dag.Dag Extension -> Map.Map Ref (Text, [Text])
    describe dag = Map.map (\a -> (a.extension.help, a.extension.notes)) (Dag.dagNodes dag)

microdnsTests :: [TestTree]
microdnsTests =
    [ testCase "the default options add nothing: same nodes, same help and notes, same edges as systemdMicroDNS" $ do
        let setup = microdnsSetup base
            plain = Dag.foldDag Dag.sameRepresentative (evalDeps (MicroDNS.systemdMicroDNS silent setup))
            withDefaults = Dag.foldDag Dag.sameRepresentative (evalDeps (MicroDNS.systemdMicroDNSWith silent MicroDNS.defaultUnitOptions setup))
        assertEqual "" (describeAll plain) (describeAll withDefaults)
        assertEqual "" (Dag.dagDependencies plain) (Dag.dagDependencies withDefaults)
    , testCase "the edge's options: the copies into microdns's run directory wait for the prerequisites, the plain ones do not" $ do
        let setup = microdnsSetup base
            marker = Track (const (noop "marker"))
            markerRef = mkRef "noop" ("marker" :: Text)
            opts = MicroDNS.defaultUnitOptions{MicroDNS.unit_prerequisites = Just marker}
            withPrereqs = Dag.foldDag Dag.sameRepresentative (evalDeps (MicroDNS.systemdMicroDNSWith silent opts setup))
            plain = Dag.foldDag Dag.sameRepresentative (evalDeps (MicroDNS.systemdMicroDNS silent setup))
        assertEqual "four copies" 4 (length (copies withPrereqs))
        assertBool "every copy waits" (all (\r -> markerRef `Set.member` reachable withPrereqs r) (copies withPrereqs))
        assertBool "no plain copy waits" (not (any (\r -> markerRef `Set.member` reachable plain r) (copies plain)))
    ]
  where
    describeAll :: Dag.Dag Extension -> Map.Map Ref (Text, [Text])
    describeAll dag = Map.map (\a -> (a.extension.help, a.extension.notes)) (Dag.dagNodes dag)
    copies :: Dag.Dag Extension -> [Ref]
    copies dag = [r | (r, a) <- Map.toList (Dag.dagNodes dag), "copies " `Text.isPrefixOf` a.extension.help]

downTests :: [TestTree]
downTests =
    [ testCase "the WireGuard key, the ACME account key and their two directories carry the kept note, and nothing else does" $
        mapM_
            ( \s -> do
                let dag = foldEdge s
                    carrying = [r | (r, a) <- Map.toList (Dag.dagNodes dag), edgeKeptNote `elem` a.extension.notes]
                mapM_ (\r -> assertBool ("no node " <> show r) (Map.member r (Dag.dagNodes dag))) (keptRefs s)
                assertEqual "" (Set.fromList (keptRefs s)) (Set.fromList carrying)
                assertEqual "no conflict" 0 (length (Dag.dagConflicts dag))
            )
            [base, base{edge_serve = Just ServeTending}, base{edge_serve = Just ServeInstall}]
    , testCase "the kept refs are the default paths' key file, account key and directories" $ do
        let expected =
                [ mkRef "wg-write-pk" ("/var/lib/salmon-tunnel/tun/wireguard/private.key" :: FilePath)
                , mkRef "shared-directory" ("/var/lib/salmon-tunnel/tun/wireguard" :: FilePath)
                , mkRef "jwk" ("/var/lib/salmon-tunnel/tun/acme/account" :: FilePath, "account.jwk" :: Text)
                , mkRef "directory" ("/var/lib/salmon-tunnel/tun/acme/account" :: FilePath)
                ]
        assertEqual "" expected (keptRefs base)
    , testCase "their down leaves the key files and directories in place (a temporary state directory)" $ withShortTempDirectory "tun-edge-down" $ \dir -> do
        let s = base{edge_state_dir = dir}
            paths = edgePaths s
            accountKey = paths.path_acme_account_dir </> "account.jwk"
        createDirectoryIfMissing True (dir </> "wireguard")
        createDirectoryIfMissing True paths.path_acme_account_dir
        ByteString.writeFile paths.path_wg_private_key "not-a-real-key"
        ByteString.writeFile accountKey "{}"
        let dag = foldEdge s
        r <- try (mapM_ (\ref -> maybe (assertFailure ("no node " <> show ref)) (\a -> a.extension.down) (Map.lookup ref (Dag.dagNodes dag))) (keptRefs s))
        kept <- and <$> sequence [doesFileExist paths.path_wg_private_key, doesFileExist accountKey, doesDirectoryExist (dir </> "wireguard"), doesDirectoryExist paths.path_acme_account_dir]
        removeDirectoryRecursive dir
        case r of
            Left e -> assertFailure ("a kept node's down threw: " <> show (e :: IOError))
            Right () -> assertBool "a kept file or directory is gone" kept
    , testCase "the serve unit's copy of the binary is removed by down, and a second down finds nothing to do" $ withShortTempDirectory "tun-edge-down-bin" $ \dir -> do
        let s = base{edge_state_dir = dir, edge_serve = Just ServeInstall}
            p = servePaths s
            dag = foldEdge s
        createDirectoryIfMissing True p.serve_dir
        ByteString.writeFile p.serve_binary "binary"
        act <- maybe (assertFailure "no binary node") pure (Map.lookup (mkRef "tunnel-edge-serve-binary" p.serve_binary) (Dag.dagNodes dag))
        -- a stand-in for the socket the stopped loop leaves (doesFileExist holds for both)
        ByteString.writeFile p.serve_socket ""
        act.extension.down
        gone <- not <$> doesFileExist p.serve_binary
        sockGone <- not <$> doesFileExist p.serve_socket
        act.extension.down
        removeDirectoryRecursive dir
        assertBool "the copy is still there" gone
        assertBool "the loop's socket is still there (the serve directory's down would refuse it)" sockGone
        assertBool "its notes say so" (any ("removed by run down" `Text.isInfixOf`) act.extension.notes)
        assertBool "its notes name the socket" (any (Text.pack p.serve_socket `Text.isInfixOf`) act.extension.notes)
    , testCase "microdns's directory is kept by down, full (its secret and certificate stay), in every role" $ withShortTempDirectory "tun-edge-down-mdns" $ \dir -> do
        mapM_
            ( \role -> do
                let s = base{edge_state_dir = dir, edge_serve = role}
                    mdir = (edgePaths s).path_microdns_dir
                    dag = foldEdge s
                createDirectoryIfMissing True (mdir </> "key.20261212T000000Z")
                ByteString.writeFile (mdir </> "hmac.secret") "not-a-secret"
                act <- maybe (assertFailure "no microdns directory node") pure (Map.lookup (mkRef "directory" mdir) (Dag.dagNodes dag))
                r <- try act.extension.down
                still <- doesFileExist (mdir </> "hmac.secret")
                removeDirectoryRecursive dir
                case r of
                    Left e -> assertFailure ("its down threw: " <> show (e :: IOError))
                    Right () -> assertBool "the directory's contents are gone" still
                assertBool "its notes say it is kept" (microdnsDirNote `elem` act.extension.notes)
                assertEqual "no conflict" 0 (length (Dag.dagConflicts dag))
            )
            [Nothing, Just ServeTending, Just ServeInstall]
    , testCase "microdns's self-signed certificate is removed by down (its key is renamed aside then), in every role" $ withShortTempDirectory "tun-edge-down-mdns-cert" $ \dir -> do
        mapM_
            ( \role -> do
                let s = base{edge_state_dir = dir, edge_serve = role}
                    pem = (microdnsSetup s).microdns_setup_localPemPath
                    dag = foldEdge s
                createDirectoryIfMissing True (edgePaths s).path_microdns_dir
                ByteString.writeFile pem "not-a-certificate"
                act <- maybe (assertFailure "no self-signed certificate node") pure (Map.lookup (mkRef "openssl-selfsign" pem) (Dag.dagNodes dag))
                act.extension.down
                gone <- not <$> doesFileExist pem
                act.extension.down
                removeDirectoryRecursive dir
                assertBool "the certificate is still there" gone
                assertBool "its notes say so" (microdnsCertNote `elem` act.extension.notes)
                assertEqual "no conflict" 0 (length (Dag.dagConflicts dag))
            )
            [Nothing, Just ServeTending, Just ServeInstall]
    , testCase "package nodes: down removes nothing (a package that does not exist, so a regression fails here, not on the machine), and the root says so" $ do
        let wrapped = packagesKept (DebPackage.deb (DebPackage.Package "salmon-test-no-such-package"))
            dag = Dag.foldDag Dag.sameRepresentative (evalDeps wrapped)
        mapM_
            ( \a -> do
                r <- try a.extension.down
                either (\e -> assertFailure ("a package node's down ran something: " <> show (e :: SomeException))) pure r
            )
            (Map.elems (Dag.dagNodes dag))
        mapM_
            ( \role -> do
                let d = foldEdge base{edge_serve = role}
                assertBool "the root's notes say no package is removed" (any (\a -> edgePackagesNote `elem` a.extension.notes) (Map.elems (Dag.dagNodes d)))
            )
            [Nothing, Just ServeTending, Just ServeInstall]
    ]

-------------------------------------------------------------------------------

teardownTests :: [TestTree]
teardownTests =
    [ testCase "the argv: show, mark and delete the interface; show, create with the marker and delete the table" $ do
        assertEqual "marker" "salmon:tunnel:tun" (edgeMarker base)
        assertEqual "table" "tunnel_tun" (edgeTableName base)
        assertEqual "ip show" ["-j", "link", "show", "dev", "wg-tun"] (ifaceShowArgv base)
        assertEqual "ip mark" ["link", "set", "dev", "wg-tun", "alias", "salmon:tunnel:tun"] (ifaceMarkArgv base)
        assertEqual "ip del" ["link", "del", "dev", "wg-tun"] (ifaceDeleteArgv base)
        assertEqual "nft show" ["-j", "list", "table", "inet", "tunnel_tun"] (tableShowArgv base)
        assertEqual "nft create" ["add", "table", "inet", "tunnel_tun", "{", "comment", "\"salmon:tunnel:tun\"", ";", "}"] (tableCreateArgv base)
        assertEqual "nft delete" ["delete", "table", "inet", "tunnel_tun"] (tableDeleteArgv base)
        assertEqual "the web-port chain is in that table" "tunnel_tun" (Nft.tableName (Nft.chainTable (webPortChain base)))
    , testCase "the interface's owner, from ip -j link show (fixtures as ip 6.x prints them)" $ do
        let own = ifaceOwnership "salmon:tunnel:tun"
            link extra = "[{\"ifindex\":2,\"ifname\":\"wg-tun\",\"flags\":[\"POINTOPOINT\",\"NOARP\"],\"mtu\":1420" <> extra <> "}]"
        assertEqual "absent" Absent (own (ExitFailure 1) "" "Device \"wg-tun\" does not exist.\n")
        assertEqual "ours" Ours (own ExitSuccess (link ",\"ifalias\":\"salmon:tunnel:tun\"") "")
        assertEqual "another tunnel's" Foreign (own ExitSuccess (link ",\"ifalias\":\"salmon:tunnel:other\"") "")
        assertEqual "no alias: an operator's, or made before the marker" Foreign (own ExitSuccess (link "") "")
        case own (ExitFailure 255) "" "Cannot open netlink socket: Permission denied" of
            Undetermined _ -> pure ()
            other -> assertFailure ("another failure is undetermined: " <> show other)
        case own ExitSuccess "not json" "" of
            Undetermined _ -> pure ()
            other -> assertFailure ("unreadable output is undetermined: " <> show other)
    , testCase "the table's owner, from nft -j list table (fixtures as nftables 1.1.6 prints them)" $ do
        let own = tableOwnership "salmon:tunnel:tun"
            listing extra = "{\"nftables\": [{\"metainfo\": {\"version\": \"1.1.6\", \"json_schema_version\": 1}}, {\"table\": {\"family\": \"inet\", \"name\": \"tunnel_tun\", \"handle\": 1" <> extra <> "}}, {\"chain\": {\"family\": \"inet\", \"table\": \"tunnel_tun\", \"name\": \"microdns-web\", \"handle\": 1}}]}"
        assertEqual "absent" Absent (own (ExitFailure 1) "" "Error: No such file or directory\nlist table inet tunnel_tun\n")
        assertEqual "ours" Ours (own ExitSuccess (listing ", \"comment\": \"salmon:tunnel:tun\"") "")
        assertEqual "another comment" Foreign (own ExitSuccess (listing ", \"comment\": \"mine\"") "")
        assertEqual "no comment: an operator's, or made before the marker" Foreign (own ExitSuccess (listing "") "")
        case own (ExitFailure 1) "" "Error: Could not process rule: Operation not permitted" of
            Undetermined _ -> pure ()
            other -> assertFailure ("another failure is undetermined: " <> show other)
        case own ExitSuccess "{\"nftables\": []}" "" of
            Undetermined _ -> pure ()
            other -> assertFailure ("a listing without a table is undetermined: " <> show other)
    , testCase "the interface, the table and the root say so, in every role, without conflict; spokes are said to be cut" $
        mapM_
            ( \role -> do
                let s = base{edge_serve = role}
                    dag = foldEdge s
                assertEqual "no conflict" 0 (length (Dag.dagConflicts dag))
                assertBool "the interface's note" (ifaceTeardownNote s `elem` notesOf dag ifaceRef)
                assertBool "the table's note" (tableTeardownNote s `elem` notesOf dag tableRef)
                assertBool "the root's note" (edgeTeardownNote s `elem` notesOf dag rootRef)
                assertBool "the root's help" ("run down cuts every live spoke" `Text.isInfixOf` helpOf dag rootRef)
                assertBool "the interface's note says live spokes are cut" ("cuts every live spoke" `Text.isInfixOf` ifaceTeardownNote s)
                let carrying = [r | (r, a) <- Map.toList (Dag.dagNodes dag), any (edgeMarker s `Text.isInfixOf`) (a.extension.help : a.extension.notes)]
                assertEqual "only those three name the marker" (Set.fromList [ifaceRef, tableRef, rootRef]) (Set.fromList carrying)
            )
            [Nothing, Just ServeTending, Just ServeInstall]
    , testCase "both come last on the way down: everything that uses the interface or the table stands on them" $ do
        let dag = foldEdge base
            before a b = assertBool (show b <> " does not wait for " <> show a) (a `Set.member` reachable dag b)
            nginxUnit = mkRef "systemd-unit" ("nginx.service" :: Text)
            microdnsUnit = mkRef "systemd-unit" ("salmon-microdns.service" :: Text)
            acme = mkRef "acme-sign" ("*.tun.example.com" :: Text)
            server = mkRef "wg-server" ("wg-tun" :: Text)
            prune = mkRef "wg-peers-exactly" ("wg-tun" :: Text)
            webChain = mkRef "nft-chain" (("tunnel_tun" :: Text), ("microdns-web" :: Text))
            webRule = mkRef "nft-rule" (("tunnel_tun" :: Text), ("microdns-web" :: Text), ("iifname != \"lo\" tcp dport 8053 drop" :: Text))
        mapM_ (ifaceRef `before`) ([server, prune, nginxUnit, rootRef] <> edgePeerRefs base)
        mapM_ (tableRef `before`) [webChain, webRule, microdnsUnit, acme, nginxUnit, rootRef]
        let served = foldEdge base{edge_serve = Just ServeInstall}
            servedBefore a b = assertBool (show b <> " does not wait for " <> show a) (a `Set.member` reachable served b)
        ifaceRef `servedBefore` mkRef "tunnel-edge-served" ("tun" :: Text)
        tableRef `servedBefore` mkRef "tunnel-edge-served" ("tun" :: Text)
    , testCase "every peer node on the interface is one whose down is amended (it does nothing once the interface is gone)" $ do
        let dag = foldEdge base
            peerNodes = [r | (r, a) <- Map.toList (Dag.dagNodes dag), a.extension.help == "wireguard peer on wg-tun"]
        assertEqual "" (Set.fromList peerNodes) (Set.fromList (edgePeerRefs base))
        assertEqual "two spokes" 2 (length peerNodes)
    ]
  where
    ifaceRef = mkRef "wg-iface" ("wg-tun" :: Text)
    tableRef = mkRef "nft-table" ("tunnel_tun" :: Text)
    rootRef = mkRef "tunnel-edge" ("tun" :: Text)
    notesOf :: Dag.Dag Extension -> Ref -> [Text]
    notesOf dag r = maybe [] (\act -> act.extension.notes) (Map.lookup r (Dag.dagNodes dag))
    helpOf :: Dag.Dag Extension -> Ref -> Text
    helpOf dag r = maybe "" (\act -> act.extension.help) (Map.lookup r (Dag.dagNodes dag))

-------------------------------------------------------------------------------

teardownCheckTests :: [TestTree]
teardownCheckTests =
    [ testCase "the table's check, from the read its down makes: there (whoever made it) is Success, absent is Failure" $ do
        let present = tablePresence "salmon:tunnel:tun"
            listing extra = "{\"nftables\": [{\"table\": {\"family\": \"inet\", \"name\": \"tunnel_tun\", \"handle\": 1" <> extra <> "}}]}"
        assertEqual "ours" Success (present ExitSuccess (listing ", \"comment\": \"salmon:tunnel:tun\"") "")
        assertEqual "an operator's: the up would add nothing" Success (present ExitSuccess (listing "") "")
        case present (ExitFailure 1) "" "Error: No such file or directory\nlist table inet tunnel_tun\n" of
            Failure _ -> pure ()
            other -> assertFailure ("absent is a failure: " <> show other)
        assertEqual "a read that cannot tell" Unknown (present (ExitFailure 1) "" "Error: Could not process rule: Operation not permitted")
    , testCase "the web-port chain's check, from nft list chain" $ do
        assertEqual "argv" ["list", "chain", "inet", "tunnel_tun", "microdns-web"] (chainShowArgv base)
        assertEqual "listed" Success (chainPresence ExitSuccess "")
        case chainPresence (ExitFailure 1) "Error: No such file or directory\nlist chain inet tunnel_tun microdns-web\n" of
            Failure _ -> pure ()
            other -> assertFailure ("absent is a failure: " <> show other)
        assertEqual "a read that cannot tell" Unknown (chainPresence (ExitFailure 1) "Error: Could not process rule: Operation not permitted")
    , testCase "under serve, a rename that keeps the interface name: one wg-iface node, still wanted once the old declaration is retracted" $ do
        let renamed = base{edge_name = "tun2"}
            ledger =
                Ledger.retract ("old" :: String) $
                    Ledger.declare "new" (Ledger.contribution (foldEdge renamed)) $
                        Ledger.declare "old" (Ledger.contribution (foldEdge base)) Ledger.emptyLedger
            desired = Ledger.desired ledger
            oldTable = mkRef "nft-table" ("tunnel_tun" :: Text)
            newTable = mkRef "nft-table" ("tunnel_tun2" :: Text)
        assertEqual "the renamed directive is sound" [] (problems renamed)
        assertEqual "it keeps the interface" "wg-tun" renamed.edge_wg_iface
        assertBool "the interface stays wanted (serve keeps it TurnUp)" (ifaceRef `Set.member` desired)
        assertBool "so do the server and the peers on it" (all (`Set.member` desired) (mkRef "wg-server" ("wg-tun" :: Text) : edgePeerRefs renamed))
        assertBool "the old table is known and not wanted: it goes down" (oldTable `Set.member` Ledger.knownRefs ledger && not (oldTable `Set.member` desired))
        assertBool "the new table is wanted" (newTable `Set.member` desired)
        -- the caveat: the interface still carries the old name's alias (the new run up found it
        -- there and did not mark it), so a later run down of the new declaration leaves it
        assertEqual
            "the new declaration does not own the old name's interface"
            Foreign
            (ifaceOwnership (edgeMarker renamed) ExitSuccess "[{\"ifname\":\"wg-tun\",\"ifalias\":\"salmon:tunnel:tun\"}]" "")
    , testCase "under serve, a rename with the default interface name moves the interface: wg-tun goes down, wg-tun2 comes up" $ do
        let renamed = (edgeSpec "tun2" "tun.example.com" "203.0.113.7" "ops@example.com"){edge_spokes = base.edge_spokes}
            ledger =
                Ledger.retract ("old" :: String) $
                    Ledger.declare "new" (Ledger.contribution (foldEdge renamed)) $
                        Ledger.declare "old" (Ledger.contribution (foldEdge base)) Ledger.emptyLedger
            desired = Ledger.desired ledger
        assertEqual "the default interface follows the name" "wg-tun2" renamed.edge_wg_iface
        assertBool "wg-tun is not wanted" (not (ifaceRef `Set.member` desired))
        assertBool "wg-tun2 is wanted" (mkRef "wg-iface" ("wg-tun2" :: Text) `Set.member` desired)
    ]
  where
    ifaceRef = mkRef "wg-iface" ("wg-tun" :: Text)

-------------------------------------------------------------------------------

apparmorTests :: [TestTree]
apparmorTests =
    [ testCase "the default key path gets a local override of the wg profile: r on the key file, skipped where the profile is absent" $ do
        assertEqual
            ""
            (Just (AA.LocalOverride "wg" [AA.Allow "/var/lib/salmon-tunnel/tun/wireguard/private.key" "r"] AA.AbsentSkips))
            (wgAppArmorOverride base)
        assertEqual "absent means local-override" (wgAppArmorOverride base) (wgAppArmorOverride base{edge_wg_apparmor = Just WgAppArmorLocalOverride})
    , testCase "no override with none, or with the key already under /etc/wireguard/" $ do
        assertEqual "none" Nothing (wgAppArmorOverride base{edge_wg_apparmor = Just WgAppArmorNone})
        assertEqual "under /etc/wireguard" Nothing (wgAppArmorOverride underEtc)
        assertBool "a look-alike prefix is not under it" (wgAppArmorOverride base{edge_state_dir = "/etc/wireguard-x/tun"} /= Nothing)
        assertBool "nor is a .. escaping it" (wgAppArmorOverride base{edge_state_dir = "/etc/wireguard/../tun"} /= Nothing)
    , testCase "the override folds once, without conflicts, after the wg package and before every node that runs wg" $ do
        let dag = foldEdge base
            before a b = assertBool (show b <> " does not wait for " <> show a) (a `Set.member` reachable dag b)
            server = mkRef "wg-server" ("wg-tun" :: Text)
            prune = mkRef "wg-peers-exactly" ("wg-tun" :: Text)
            genkey = mkRef "wg-write-pk" ("/var/lib/salmon-tunnel/tun/wireguard/private.key" :: FilePath)
        assertEqual "no conflict" 0 (length (Dag.dagConflicts dag))
        assertBool "the override is a node" (Map.member overrideRef (Dag.dagNodes dag))
        overrideRef `before` server
        overrideRef `before` prune
        overrideRef `before` genkey
        assertBool "the wg package comes first" (wgPackageRef `Set.member` reachable dag overrideRef)
        assertBool "its notes carry the rule" ("rule: /var/lib/salmon-tunnel/tun/wireguard/private.key r," `elem` notesOf dag overrideRef)
    , testCase "nothing existing renders differently: every other node keeps its help and notes, the graph without the override is the old one" $ do
        let withOverride = foldEdge base
            without = foldEdge base{edge_wg_apparmor = Just WgAppArmorNone}
        assertBool "none: no override node" (not (Map.member overrideRef (Dag.dagNodes without)))
        assertEqual "" (describe without) (Map.delete overrideRef (describe withOverride))
        assertEqual "under /etc/wireguard: no override node" Nothing (Map.lookup overrideRef (describe (foldEdge underEtc)))
    , testCase "in every role: installing too has the override, once" $ do
        let dag = foldEdge base{edge_serve = Just ServeInstall}
        assertEqual "no conflict" 0 (length (Dag.dagConflicts dag))
        assertBool "the override is a node" (Map.member overrideRef (Dag.dagNodes dag))
    , testCase "edge_wg_apparmor: absent is not written, so the serve unit's directive keeps its bytes; values round-trip" $ do
        let keys v = case Aeson.decode v of
                Just (Aeson.Object o) -> KeyMap.keys o
                _ -> []
        assertBool "absent: not in the encoded directive" ("edge_wg_apparmor" `notElem` keys (Aeson.encode base))
        assertBool "absent: not in the serve unit's directive" (not ("edge_wg_apparmor" `ByteString.isInfixOf` LByteString.toStrict (serveDirectiveJson base{edge_serve = Just ServeInstall})))
        assertEqual "the fields an edge directive had before" oldKeys (keys (Aeson.encode base))
        let none = base{edge_wg_apparmor = Just WgAppArmorNone}
            override = base{edge_wg_apparmor = Just WgAppArmorLocalOverride}
        assertEqual "none" (Just none) (Aeson.decode (Aeson.encode none))
        assertEqual "local-override" (Just override) (Aeson.decode (Aeson.encode override))
        assertEqual "spelled" (Just (Aeson.String "none")) (KeyMap.lookup "edge_wg_apparmor" =<< objectOf (Aeson.encode none))
        assertEqual "anything else is refused" (Nothing :: Maybe WgAppArmor) (Aeson.decode "\"off\"")
    ]
  where
    underEtc = base{edge_state_dir = "/etc/wireguard/salmon-tunnel-tun"}
    overrideRef = mkRef "apparmor-local-override" ("/etc/apparmor.d/local/wg" :: FilePath)
    notesOf :: Dag.Dag Extension -> Ref -> [Text]
    notesOf dag r = maybe [] (\act -> act.extension.notes) (Map.lookup r (Dag.dagNodes dag))
    describe :: Dag.Dag Extension -> Map.Map Ref (Text, [Text])
    describe dag = Map.map (\a -> (a.extension.help, a.extension.notes)) (Dag.dagNodes dag)
    wgPackageRef = mkRef "debian-deb" ("wireguard" :: Text)
    objectOf v = case Aeson.decode v of
        Just (Aeson.Object o) -> Just o
        _ -> Nothing
    oldKeys =
        [ "edge_acme_directory"
        , "edge_acme_email"
        , "edge_address"
        , "edge_domain"
        , "edge_microdns_bin"
        , "edge_microdns_web_port"
        , "edge_name"
        , "edge_public_address"
        , "edge_serve"
        , "edge_spokes"
        , "edge_state_dir"
        , "edge_subnet"
        , "edge_wg_iface"
        , "edge_wg_port"
        ]

-------------------------------------------------------------------------------

renewalWindowTests :: [TestTree]
renewalWindowTests =
    [ testCase "the default is 14 days; edge_acme_renew_days sets it in days" $ do
        assertEqual "default" (Acme.RenewalWindow (14 * 86400)) Acme.defaultRenewalWindow
        assertEqual "absent" Acme.defaultRenewalWindow (acmeRenewal base)
        assertEqual "one day" (Acme.RenewalWindow 86400) (acmeRenewal base{edge_acme_renew_days = Just 1})
        assertEqual "30 days" (Acme.RenewalWindow (30 * 86400)) (acmeRenewal base{edge_acme_renew_days = Just 30})
        assertEqual "openssl's argv" ["x509", "-checkend", "1209600", "-noout", "-in", "/c.pem"] (Certs.checkendArgv (Acme.renewalWindowSeconds Acme.defaultRenewalWindow) "/c.pem")
        assertEqual "" ["a day", "14 days", "90 s"] (map Certs.describeWindow [86400, 14 * 86400, 90])
    , testCase "edge_acme_renew_days: absent is not written (the serve unit's directive keeps its bytes); set, it round-trips and reaches the loop" $ do
        let raw = LByteString.toStrict
            oneDay = base{edge_acme_renew_days = Just 1}
            tending = (Aeson.decode (serveDirectiveJson oneDay{edge_serve = Just ServeInstall}) :: Maybe (Map.Map Text EdgeSpec)) >>= Map.lookup "edge"
        assertBool "absent: not in the encoded directive" (not ("edge_acme_renew_days" `ByteString.isInfixOf` raw (Aeson.encode base)))
        assertBool "absent: not in the serve unit's directive" (not ("edge_acme_renew_days" `ByteString.isInfixOf` raw (serveDirectiveJson base{edge_serve = Just ServeInstall})))
        assertEqual "absent decodes as absent" (Just base) (Aeson.decode (Aeson.encode base))
        assertEqual "round-trips" (Just oneDay) (Aeson.decode (Aeson.encode oneDay))
        assertEqual "the loop's directive keeps it" (Just (Just 1)) (edge_acme_renew_days <$> tending)
    , testCase "refused: a window of less than a day" $ do
        refusedWith "edge_acme_renew_days 0 is not 1 or more" base{edge_acme_renew_days = Just 0}
        refusedWith "edge_acme_renew_days -3 is not 1 or more" base{edge_acme_renew_days = Just (-3)}
        assertEqual "" [] (problems base{edge_acme_renew_days = Just 1})
    , testCase "nothing renders differently by default: the same refs, help and notes, absent or 14; another window adds one note on the ACME node only" $ do
        -- the one-shot graph: installing, a value spelled out is in the serve unit's directive file too
        let absent = describe (foldEdge base)
            fourteen = describe (foldEdge base{edge_acme_renew_days = Just 14})
            oneDay = describe (foldEdge base{edge_acme_renew_days = Just 1})
        assertEqual "14 is the default, spelled out" absent fourteen
        assertEqual "the same refs" (Map.keys absent) (Map.keys oneDay)
        assertEqual "only the ACME node differs" (Map.delete challengeRef absent) (Map.delete challengeRef oneDay)
        assertEqual "its notes, by default" (Just []) (snd <$> Map.lookup challengeRef absent)
        assertEqual "its notes, one day" (Just ["renews when the certificate expires within a day"]) (snd <$> Map.lookup challengeRef oneDay)
        assertEqual "its help" (fst <$> Map.lookup challengeRef absent) (fst <$> Map.lookup challengeRef oneDay)
        -- installing: absent, the directive file is the one an existing edge has (not written, the case above)
        let installing = describe (foldEdge base{edge_serve = Just ServeInstall})
            installingOneDay = describe (foldEdge base{edge_serve = Just ServeInstall, edge_acme_renew_days = Just 1})
        assertEqual "installing: the same refs" (Map.keys installing) (Map.keys installingOneDay)
        assertEqual "installing: the ACME node and the serve unit's directive file differ, nothing else" 2 (Map.size (Map.differenceWith (\a b -> if a == b then Nothing else Just a) installing installingOneDay))
    , testCase "the ACME node's check against openssl: a certificate valid 7 days is due under the default, not under a one-day window" $ withShortTempDirectory "tun-edge-renewal" $ \dir -> do
        let spec = base{edge_state_dir = dir}
            pem = dir </> "acme" </> "cert" </> "wildcard.pem"
            checkOf s' = case Map.lookup challengeRefIn (Dag.dagNodes (foldEdge s')) of
                Just a -> a.extension.check
                Nothing -> assertFailure "no acme-challenge node" >> error "unreachable"
            challengeRefIn = mkRef "acme-challenge" pem
        exists <- doesDirectoryExist dir
        if exists then removeDirectoryRecursive dir else pure ()
        createDirectoryIfMissing True (dir </> "acme" </> "cert")
        missing <- checkOf spec
        (code, _, err) <- readProcessWithExitCode "openssl" ["req", "-x509", "-newkey", "rsa:2048", "-nodes", "-keyout", dir </> "k.pem", "-out", pem, "-days", "7", "-subj", "/CN=*.tun.example.com"] ""
        assertEqual ("openssl req: " <> err) ExitSuccess code
        byDefault <- checkOf spec
        oneDay <- checkOf spec{edge_acme_renew_days = Just 1}
        thirty <- checkOf spec{edge_acme_renew_days = Just 30}
        removeDirectoryRecursive dir
        assertBool ("missing: " <> show missing) (isFailure missing)
        assertBool ("due within 14 days: " <> show byDefault) (isFailure byDefault)
        assertBool ("the reason names the window: " <> show byDefault) (failureMentions "expiring within 14 days" byDefault)
        assertEqual "not due within a day" Success oneDay
        assertBool ("due within 30 days: " <> show thirty) (failureMentions "expiring within 30 days" thirty)
    ]
  where
    challengeRef = mkRef "acme-challenge" ("/var/lib/salmon-tunnel/tun/acme/cert/wildcard.pem" :: FilePath)
    describe :: Dag.Dag Extension -> Map.Map Ref (Text, [Text])
    describe dag = Map.map (\a -> (a.extension.help, a.extension.notes)) (Dag.dagNodes dag)
    isFailure (Failure _) = True
    isFailure _ = False
    failureMentions needle (Failure t) = needle `Text.isInfixOf` t
    failureMentions _ _ = False

-- | 'base' with an uploaded microdns, as the turnup sends it.
uploaded :: EdgeSpec
uploaded = base{edge_microdns_upload = Just "tmp/microdns", edge_microdns_bin = microdnsInstallPath base}

microdnsUploadTests :: [TestTree]
microdnsUploadTests =
    [ testCase "the install path is under the state directory; the directive with an upload has no problem and round-trips" $ do
        assertEqual "" "/var/lib/salmon-tunnel/tun/bin/microdns" (microdnsInstallPath base)
        assertEqual "" [] (problems uploaded)
        assertEqual "" (Just uploaded) (Aeson.decode (Aeson.encode uploaded))
        assertBool "absent: not written" (not ("edge_microdns_upload" `ByteString.isInfixOf` LByteString.toStrict (Aeson.encode base)))
    , testCase "refused: an upload installed anywhere but the install path, an empty upload" $ do
        refusedWith "with edge_microdns_upload the edge installs microdns there" uploaded{edge_microdns_bin = "/usr/local/bin/microdns"}
        refusedWith "edge_microdns_upload is empty" uploaded{edge_microdns_upload = Just ""}
        assertEqual "the install path without an upload is fine (the tending directive)" [] (problems base{edge_microdns_bin = microdnsInstallPath base})
    , testCase "the serve unit's directive drops the upload and keeps the installed binary" $ do
        let installing = uploaded{edge_serve = Just ServeInstall}
            tending = (Aeson.decode (serveDirectiveJson installing) :: Maybe (Map.Map Text EdgeSpec)) >>= Map.lookup "edge"
        assertEqual "" (Just uploaded{edge_serve = Just ServeTending, edge_microdns_upload = Nothing}) tending
        assertBool "no upload path in the unit's directive" (not ("tmp/microdns" `ByteString.isInfixOf` LByteString.toStrict (serveDirectiveJson installing)))
    , testCase "the graph: the install node before microdns's unit and its binary's copy; the guard watches the installed binary" $ do
        let dag = foldEdge uploaded
            install = mkRef "tunnel-edge-microdns-binary" (microdnsInstallPath base)
            unit = mkRef "systemd-unit" ("salmon-microdns.service" :: Text)
            copy = mkRef "file-copy" (microdnsInstallPath base, "/opt/rundir/microdns/bin/microdns" :: FilePath)
            guard = mkRef "tunnel-edge-restart-if-stale" ("salmon-microdns.service" :: Text)
            before a b = assertBool (show b <> " does not wait for " <> show a) (a `Set.member` reachable dag b)
            notesOf r = maybe [] (\act -> act.extension.notes) (Map.lookup r (Dag.dagNodes dag))
        assertEqual "no conflict" 0 (length (Dag.dagConflicts dag))
        assertBool "the install node" (Map.member install (Dag.dagNodes dag))
        install `before` copy
        install `before` unit
        assertBool "the guard watches the installed binary" ("watches /var/lib/salmon-tunnel/tun/bin/microdns" `elem` notesOf guard)
        let installing = foldEdge uploaded{edge_serve = Just ServeInstall}
        assertEqual "installing: no conflict" 0 (length (Dag.dagConflicts installing))
        assertBool "installing: the install node" (Map.member install (Dag.dagNodes installing))
    , testCase "the tending directive: no install node, the guard still watches the installed binary" $ do
        let tending = uploaded{edge_serve = Just ServeTending, edge_microdns_upload = Nothing}
            dag = foldEdge tending
            guard = mkRef "tunnel-edge-restart-if-stale" ("salmon-microdns.service" :: Text)
        assertBool "no install node" (not (any (\a -> "installed from the upload" `Text.isInfixOf` a.extension.help) (Map.elems (Dag.dagNodes dag))))
        assertBool "" ("watches /var/lib/salmon-tunnel/tun/bin/microdns" `elem` maybe [] (\act -> act.extension.notes) (Map.lookup guard (Dag.dagNodes dag)))
    , testCase "without an upload nothing renders differently: no install node, the guard's notes as before" $ do
        let dag = foldEdge base
            guard = mkRef "tunnel-edge-restart-if-stale" ("salmon-microdns.service" :: Text)
        assertBool "no install node" (not (any (\a -> "installed from the upload" `Text.isInfixOf` a.extension.help) (Map.elems (Dag.dagNodes dag))))
        assertEqual
            ""
            ["watches " <> Text.pack MicroDNS.unitFilePath, "watches " <> Text.pack MicroDNS.zoneFilePath]
            (maybe [] (\act -> act.extension.notes) (Map.lookup guard (Dag.dagNodes dag)))
    , testCase "the install node on a temporary directory: absent, installed 0755, unchanged, a new upload, removed by down" $ withShortTempDirectory "tun-edge-mdns-install" $ \dir -> do
        let upload = dir </> "tmp" </> "microdns"
            target = dir </> "state" </> "bin" </> "microdns"
            node = microdnsBinaryInstall upload target
            ext = head [a.extension | (r, a) <- Map.toList (Dag.dagNodes (Dag.foldDag Dag.sameRepresentative (evalDeps node))), r == mkRef "tunnel-edge-microdns-binary" target]
            dirNode = head [a.extension | (r, a) <- Map.toList (Dag.dagNodes (Dag.foldDag Dag.sameRepresentative (evalDeps node))), r == mkRef "directory" (dir </> "state" </> "bin")]
        exists <- doesDirectoryExist dir
        if exists then removeDirectoryRecursive dir else pure ()
        createDirectoryIfMissing True (dir </> "tmp")
        noUpload <- ext.check
        ByteString.writeFile upload "microdns v1"
        absent <- ext.check
        dirNode.up
        ext.up
        mode <- fileMode <$> getFileStatus target
        installed <- ByteString.readFile target
        same <- ext.check
        ByteString.writeFile upload "microdns v2"
        differs <- ext.check
        ext.up
        reinstalled <- ByteString.readFile target
        ext.down
        gone <- not <$> doesFileExist target
        ext.down
        uploadKept <- doesFileExist upload
        removeDirectoryRecursive dir
        assertBool (show noUpload) (case noUpload of Failure why -> "is absent" `Text.isInfixOf` why; _ -> False)
        assertEqual "absent" (Failure "absent") absent
        assertEqual "mode" 0o755 (mode .&. 0o777)
        assertEqual "bytes" "microdns v1" installed
        assertEqual "unchanged" Success same
        assertEqual "a new upload" (Failure "differs from the upload") differs
        assertEqual "reinstalled" "microdns v2" reinstalled
        assertBool "down removed the copy" gone
        assertBool "down left the upload" uploadKept
    , testCase "sameFileBytes: equal, a size apart, one byte apart at the start or past the first chunk, empty" $
        withSystemTempDirectory "salmon-tunnel-same-bytes" $ \dir -> do
            let f = (dir </>)
                big = ByteString.replicate 200000 0x61
            ByteString.writeFile (f "a") big
            ByteString.writeFile (f "b") big
            ByteString.writeFile (f "short") (ByteString.take 199999 big)
            ByteString.writeFile (f "first") (ByteString.cons 0x62 (ByteString.drop 1 big))
            ByteString.writeFile (f "late") (ByteString.take 150000 big <> ByteString.cons 0x62 (ByteString.drop 150001 big))
            ByteString.writeFile (f "e1") ""
            ByteString.writeFile (f "e2") ""
            mapM_
                (\(x, y, want) -> sameFileBytes (f x) (f y) >>= assertEqual (x <> " vs " <> y) want)
                [("a", "b", True), ("a", "short", False), ("a", "first", False), ("a", "late", False), ("e1", "e2", True), ("e1", "a", False)]
            -- both handles are closed on return: the files can be opened for writing at once
            ByteString.writeFile (f "first") "rewritten"
            ByteString.writeFile (f "a") "rewritten"
    , testCase "the serve binary's check: a copy that differs in its first bytes can be rewritten right after the check (no handle left open)" $
        withShortTempDirectoryOnDisk "tun-serve-bin" $ \dir -> do
            let s = base{edge_state_dir = dir, edge_serve = Just ServeInstall}
                p = servePaths s
                ext = head [a.extension | (r, a) <- Map.toList (Dag.dagNodes (foldEdge s)), r == mkRef "tunnel-edge-serve-binary" p.serve_binary]
            createDirectoryIfMissing True p.serve_dir
            absent <- ext.check
            self <- ByteString.readFile "/proc/self/exe"
            -- the same size, the first byte changed: a lazy comparison stopped there and kept both handles
            ByteString.writeFile p.serve_binary (ByteString.cons (ByteString.head self + 1) (ByteString.drop 1 self))
            differs <- ext.check
            r <- try (ByteString.writeFile p.serve_binary "not the binary")
            ext.up
            same <- ext.check
            mode <- fileMode <$> getFileStatus p.serve_binary
            assertEqual "absent" (Failure "absent") absent
            assertEqual "differs" (Failure "differs from the running binary") differs
            either (\e -> assertFailure ("the file was still open after check: " <> show (e :: IOError))) pure r
            assertEqual "copied" Success same
            assertEqual "mode" 0o755 (mode .&. 0o777)
    ]
