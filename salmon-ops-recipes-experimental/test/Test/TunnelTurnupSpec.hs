{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}
{- | Layer 0 coverage for "SreBox.TunnelTurnup" (F6 of
@specs\/self-hosted-tunnel.md@): the file parser and its refusals, the
seeds, the directive's JSON, the edge directive the turnup renders, the
host documents, @join.json@ against F8's fixture byte for byte, the folded
graph, and the two key-file nodes that touch only a temporary directory.
Nothing here runs @wg@, ssh, or reaches an edge.
-}
module Test.TunnelTurnupSpec (tests) where

import Control.Exception (try)
import Control.Monad (forM_)
import Data.IORef (modifyIORef, newIORef, readIORef)
import System.Exit (ExitCode (..))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Base64.URL as Base64Url
import qualified Data.ByteString.Lazy as LByteString
import Data.Foldable (toList)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Options.Applicative as Opt
import Options.Generic (ParseRecord (..))
import System.Directory (createDirectoryIfMissing, doesFileExist, getTemporaryDirectory, removeDirectoryRecursive, removeFile)
import System.FilePath ((</>))
import System.Posix.Files (setFileMode)
import System.Process (CmdSpec (..), cmdspec)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)

import Salmon.Actions.Follow (Document (..), Entry (..))
import qualified Salmon.Actions.Follow as Follow
import qualified Salmon.Actions.Follow.Signature as Signature
import System.IO.Temp (withSystemTempDirectory)
import Salmon.Actions.UpDown (CheckResult (..))
import Salmon.Builtin.Extension
import Salmon.Builtin.Nodes.Binary (prepare)
import qualified Salmon.Builtin.Nodes.Rsync as Rsync
import qualified Salmon.Builtin.Nodes.Gcp.Compute as Compute
import qualified Salmon.Builtin.Nodes.Gcp.Core as Core
import qualified Salmon.Builtin.CommandLine as CLI
import qualified Salmon.Builtin.Nodes.Self as Self
import qualified Salmon.Builtin.Nodes.Ssh as Ssh
import Salmon.Op.Configure (Configure (..))
import Salmon.Op.Actions (Act (..))
import qualified Salmon.Op.Dag as Dag
import Salmon.Op.Ref (Ref, mkRef)
import Salmon.Reporter (silent)
import qualified SreBox.TunnelEdge as Edge
import SreBox.TunnelTurnup
import qualified SreBox.WireGuardMesh as Mesh

nasKey, blogKey, edgeKey :: Text
nasKey = "bmFzLXB1YmxpYy1rZXktYnl0ZXMtMDEyMzQ1Njc4OTA="
blogKey = "YmxvZy1wdWJsaWMta2V5LWJ5dGVzLTAxMjM0NTY3ODk="
-- the edge key of rs/fixtures/join.json
edgeKey = "HIgo9xNzJMWLKASShiTqIybxZ0U3wGLiUeJ1PKf8ykw="

-- | The spec's sketch (section 5.1), with one route probed.
exampleFile :: LByteString.ByteString
exampleFile =
    LByteString.fromStrict . Text.encodeUtf8 . Text.unlines $
        [ "{"
        , "  \"name\": \"tun\","
        , "  \"domain\": \"tun.example.com\","
        , "  \"acme\": {\"directory\": \"https://acme-staging-v02.api.letsencrypt.org/directory\", \"email\": \"ops@example.com\"},"
        , "  \"edge\": {"
        , "    \"ssh\": {\"host\": \"203.0.113.7\", \"port\": 22, \"user\": \"admin\","
        , "            \"identity\": \"keys/edge\", \"known_hosts\": \"keys/edge.known_hosts\"},"
        , "    \"wg_port\": 51820,"
        , "    \"address\": \"10.77.0.1\""
        , "  },"
        , "  \"subnet\": \"10.77.0.0/24\","
        , "  \"kits_dir\": \"kits\","
        , "  \"peers\": ["
        , "    {\"name\": \"nas\",  \"kind\": \"host\", \"address\": \"10.77.0.10\", \"public_key\": \"" <> nasKey <> "\","
        , "     \"routes\": [{\"name\": \"photos\", \"port\": 2342}]},"
        , "    {\"name\": \"blog\", \"kind\": \"kit\",  \"address\": \"10.77.0.20\","
        , "     \"routes\": [{\"name\": \"blog\", \"port\": 8080, \"probe\": true}]}"
        , "  ]"
        , "}"
        ]

example :: Tunnel
example = either error withDefaults (parseTunnel exampleFile)

-- | 'example' with absolute local paths, as 'loadTunnel' leaves them.
anchoredAt :: FilePath -> Tunnel
anchoredAt dir = example{tunnelKitsDir = dir </> "kits", tunnelHostsDir = dir </> "hosts"}

peerNamed :: Text -> Tunnel -> Peer
peerNamed n t = head [p | p <- t.tunnelPeers, p.peerName == n]

edit :: (Aeson.Value -> Aeson.Value) -> Either String Tunnel
edit f = do
    v <- Aeson.eitherDecode exampleFile
    withDefaults <$> Aeson.eitherDecode (Aeson.encode (f v))

tests :: TestTree
tests =
    testGroup
        "SreBox.TunnelTurnup"
        [ testGroup "file" fileTests
        , testGroup "seeds and directive" directiveTests
        , testGroup "rendering" renderingTests
        , testGroup "graph" graphTests
        , testGroup "key files" keyFileTests
        , testGroup "gcp edge (F7)" gcpTests
        , testGroup "run down (F6, second slice)" downTests
        , testGroup "edge.endpoint_name (spec 7.6)" endpointNameTests
        , testGroup "edge.microdns_upload (feature 4c244621)" microdnsUploadTests
        , testGroup "a kit route's local_port (port remapping)" localPortTests
        , testGroup "signed host documents (part 4)" signedHostTests
        , testGroup "RSA and EC host-document signing keys (part 8)" otherKeyKindTests
        , testGroup "host delivery over ssh (part 5)" hostSshTests
        , testGroup "acme.renew_days (feature 291943db)" renewDaysTests
        ]

-- | 'example' with @acme.renew_days@ set, through the file's JSON.
withRenewDays :: Aeson.Value -> Either String Tunnel
withRenewDays v = edit (\case Aeson.Object o -> Aeson.Object (adjustKey (\case Aeson.Object a -> Aeson.Object (KeyMap.insert "renew_days" v a); x -> x) "acme" o); x -> x)

renewDaysTests :: [TestTree]
renewDaysTests =
    [ testCase "unset, nothing renders differently: not in the turnup directive nor in the edge directive" $ do
        assertEqual "" Nothing example.tunnelAcme.acmeRenewDays
        let v = Text.decodeUtf8 (LByteString.toStrict (Aeson.encode (DirTurnup example (Self.SelfPath "/x"))))
            e = edgeSpecOf example [("blog", blogKey)]
        assertBool "no renew_days" (not ("renew_days" `Text.isInfixOf` v))
        assertEqual "" Nothing e.edge_acme_renew_days
        assertBool "no edge_acme_renew_days" (not ("edge_acme_renew_days" `Text.isInfixOf` Text.decodeUtf8 (LByteString.toStrict (Aeson.encode e))))
    , testCase "set: parsed, round-tripped, carried to the edge directive" $ do
        t <- either assertFailure pure (withRenewDays (Aeson.Number 30))
        assertEqual "" (Just 30) t.tunnelAcme.acmeRenewDays
        assertEqual "" [] (turnupProblems t)
        let d = DirTurnup t (Self.SelfPath "/x")
        assertEqual "" (Right d) (Aeson.eitherDecode (Aeson.encode d))
        assertEqual "" (Just 30) (edgeSpecOf t [("blog", blogKey)]).edge_acme_renew_days
    , testCase "refused: zero, through the edge's problems" $ do
        t <- either assertFailure pure (withRenewDays (Aeson.Number 0))
        assertBool (show (turnupProblems t)) (any ("edge_acme_renew_days 0 is not 1 or more" `Text.isInfixOf`) (turnupProblems t))
        assertBool "not a number" (either (const True) (const False) (withRenewDays (Aeson.String "two weeks")))
    ]

localPortTests :: [TestTree]
localPortTests =
    [ testCase "join.json with a remapped route is rs/fixtures/join-remap.json byte for byte" $ do
        fixture <- ByteString.readFile (".." </> "rs" </> "fixtures" </> "join-remap.json")
        let blog = (peerNamed "blog" example){peerRoutes = [Route "blog" 8080 True Nothing, Route "api" 9000 False (Just 3000)]}
        assertEqual "" fixture (Text.encodeUtf8 (renderJoin (joinDocOf example blog edgeKey)))
    , testCase "local_port equal to port, or two routes on one forward, render the bare port once" $ do
        let blog = (peerNamed "blog" example){peerRoutes = [Route "blog" 8080 False (Just 8080), Route "www" 8080 False Nothing, Route "api" 9000 False (Just 3000), Route "api2" 9000 False (Just 3000)]}
            j = joinDocOf example blog edgeKey
        assertEqual "" [(8080, 8080), (9000, 3000)] j.join_ports
        assertBool (Text.unpack (renderJoin j)) ("\"ports\": [8080, {\"port\": 9000, \"local_port\": 3000}]" `Text.isInfixOf` renderJoin j)
        assertEqual "" [] (turnupProblems (withPeers [peerNamed "nas" example, blog]))
    , testCase "the file: local_port parses on a route; a route without it renders no local_port key" $ do
        let withLocal =
                LByteString.fromStrict . Text.encodeUtf8
                    . Text.replace "\"port\": 8080, \"probe\": true}" "\"port\": 8080, \"probe\": true, \"local_port\": 3000}"
                    . Text.decodeUtf8
                    $ LByteString.toStrict exampleFile
        t <- either assertFailure (pure . withDefaults) (parseTunnel withLocal)
        assertEqual "" [Just 3000] [r.routeLocalPort | r <- (peerNamed "blog" t).peerRoutes]
        assertEqual "" [] (turnupProblems t)
        assertEqual "" [Nothing] [r.routeLocalPort | r <- (peerNamed "blog" example).peerRoutes]
        case Aeson.toJSON (head (peerNamed "blog" example).peerRoutes) of
            Aeson.Object o -> do
                assertEqual (show o) 3 (KeyMap.size o)
                assertBool (show o) (not (KeyMap.member "local_port" o))
            other -> assertFailure (show other)
        assertEqual "the directive round-trips" (Aeson.Success t) (Aeson.fromJSON (Aeson.toJSON t))
        let joinNotes x = (Map.elems (Dag.dagNodes (foldOp (joinFile x (peerNamed "blog" x)))) !! 0).extension.notes
        assertBool (show (joinNotes t)) (any (", ports 8080->3000" `Text.isSuffixOf`) (joinNotes t))
        assertBool (show (joinNotes example)) (any (", ports 8080" `Text.isSuffixOf`) (joinNotes example))
    , testCase "refused: local_port on a host's route, out of range, one tunnel port to two local ports" $ do
        let nas = peerNamed "nas" example
            blog = peerNamed "blog" example
        refusedWith "host peer \"nas\"'s route \"photos\" has a local_port" (withPeers [nas{peerRoutes = [Route "photos" 2342 False (Just 2343)]}, blog])
        refusedWith "route \"api\"'s local_port 0 is not a port" (withPeers [nas, blog{peerRoutes = [Route "api" 9000 False (Just 0)]}])
        refusedWith "route \"api\"'s local_port 70000 is not a port" (withPeers [nas, blog{peerRoutes = [Route "api" 9000 False (Just 70000)]}])
        refusedWith "kit peer \"blog\" forwards tunnel port 9000 to 3000 and 9000" (withPeers [nas, blog{peerRoutes = [Route "api" 9000 False (Just 3000), Route "www" 9000 False Nothing]}])
        refusedWith "kit peer \"blog\" forwards tunnel port 9000 to 3000 and 3001" (withPeers [nas, blog{peerRoutes = [Route "api" 9000 False (Just 3000), Route "www" 9000 False (Just 3001)]}])
    , testCase "the edge directive does not see local_port: it dials the route's port" $ do
        let blog = (peerNamed "blog" example){peerRoutes = [Route "blog" 8080 True (Just 3000)]}
            t = withPeers [peerNamed "nas" example, blog]
        assertEqual "" (edgeSpecOf (withPeers [peerNamed "nas" example, blog{peerRoutes = [Route "blog" 8080 True Nothing]}]) [("blog", blogKey)]) (edgeSpecOf t [("blog", blogKey)])
    ]

refusedWith :: Text -> Tunnel -> IO ()
refusedWith needle t =
    assertBool
        ("expected a refusal mentioning " <> show needle <> ", got " <> show (turnupProblems t))
        (any (needle `Text.isInfixOf`) (turnupProblems t))

withPeers :: [Peer] -> Tunnel
withPeers ps = example{tunnelPeers = ps}

fileTests :: [TestTree]
fileTests =
    [ testCase "the spec's example parses and has no problem" $ assertEqual "" [] (turnupProblems example)
    , testCase "defaults are written out: public address from the ssh host, wg-NAME, the state directory, keepalive 25" $ do
        assertEqual "" (Just "203.0.113.7") example.tunnelEdge.edgePublicAddress
        assertEqual "" (Just "wg-tun") example.tunnelEdge.edgeWgIface
        assertEqual "" (Just "/var/lib/salmon-tunnel/tun") example.tunnelEdge.edgeStateDir
        assertEqual "" 25 example.tunnelKeepalive
        assertEqual "" "hosts" example.tunnelHostsDir
        assertEqual "" False (head (peerNamed "nas" example).peerRoutes).routeProbe
    , testCase "an unknown key is refused, at the top and inside a peer" $ do
        let top = parseTunnel "{\"name\":\"tun\",\"domain\":\"tun.example.com\",\"acme\":{\"email\":\"a@b.cd\"},\"edge\":{\"ssh\":{\"host\":\"h\",\"user\":\"u\"}},\"peer\":[]}"
        assertBool (show top) (either ("unknown key peer" `isIn`) (const False) top)
        let inner = edit (replacePeerKey "routes" "route")
        assertBool (show inner) (either ("unknown key route" `isIn`) (const False) inner)
    , testCase "edge: exactly one of ssh and gcp; gcp takes no public_address" $ do
        let both = parseTunnel "{\"name\":\"tun\",\"domain\":\"tun.example.com\",\"acme\":{\"email\":\"a@b.cd\"},\"edge\":{\"ssh\":{\"host\":\"h\",\"user\":\"u\"},\"gcp\":{}}}"
        assertBool (show both) (either ("exactly one of ssh" `isIn`) (const False) both)
        let gcp = either error withDefaults (parseTunnel "{\"name\":\"tun\",\"domain\":\"tun.example.com\",\"acme\":{\"email\":\"a@b.cd\"},\"edge\":{\"gcp\":{\"project\":\"p\",\"zone\":\"europe-west1-b\",\"image_family\":\"debian-12\",\"ssh_source_ranges\":[\"198.51.100.4/32\"]},\"public_address\":\"203.0.113.7\"}}")
        refusedWith "with edge.gcp it is the reserved address" gcp
    , testCase "every refusal is collected" $ do
        let nas = peerNamed "nas" example
            blog = peerNamed "blog" example
            bad =
                withPeers
                    [ nas{peerPublicKey = Nothing}
                    , blog{peerPublicKey = Just blogKey, peerKeepalive = Just 70000}
                    , nas{peerName = "Bad_Name", peerAddress = "10.99.0.5", peerPublicKey = Just "not-a-key", peerKeepalive = Just 10, peerRoutes = [Route "photos" 1 False Nothing, Route "x.y" 80 False Nothing]}
                    ]
        mapM_
            (`refusedWith` bad)
            [ "host peer \"nas\" has no public_key"
            , "kit peer \"blog\" declares a public_key"
            , "keepalive_seconds 70000"
            , "peer name \"Bad_Name\""
            , "public_key is not a WireGuard key"
            , "route \"photos\" is declared more than once"
            , "which is not a single lowercase DNS label"
            , "10.99.0.5"
            ]
    , testCase "keepalive_seconds: top level and per peer, a host's included, parse; out of range is refused" $ do
        let withKeepalives top nasK =
                LByteString.fromStrict . Text.encodeUtf8
                    . Text.replace "\"kits_dir\": \"kits\"," ("\"kits_dir\": \"kits\", \"keepalive_seconds\": " <> top <> ",")
                    . Text.replace "\"kind\": \"host\"," ("\"kind\": \"host\", \"keepalive_seconds\": " <> nasK <> ",")
                    . Text.decodeUtf8
                    $ LByteString.toStrict exampleFile
        t <- either assertFailure (pure . withDefaults) (parseTunnel (withKeepalives "40" "0"))
        assertEqual "" 40 t.tunnelKeepalive
        assertEqual "" (Just 0) (peerNamed "nas" t).peerKeepalive
        assertEqual "" Nothing (peerNamed "blog" t).peerKeepalive
        assertEqual "" [] (turnupProblems t)
        bad <- either assertFailure (pure . withDefaults) (parseTunnel (withKeepalives "25" "70000"))
        refusedWith "keepalive_seconds 70000" bad
        assertBool "a string is refused" (either (const True) (const False) (parseTunnel (withKeepalives "\"25\"" "0")))
    , testCase "a host name as the ssh host needs a public address" $ do
        let e = example.tunnelEdge
            t = withDefaults example{tunnelEdge = e{edgeReach = ReachSsh (SshDecl "edge.example.net" 22 "admin" Nothing Nothing), edgePublicAddress = Nothing}}
        refusedWith "edge.public_address is missing" t
        assertBool "no empty-address echo from the edge" (not (any ("public address \"\"" `Text.isInfixOf`) (turnupProblems t)))
    , testCase "ns is reserved and a route label is a single DNS label (the edge's refusals come through)" $ do
        let blog = peerNamed "blog" example
        refusedWith "reserved" (withPeers [blog{peerRoutes = [Route "ns" 80 False Nothing]}])
    , testCase "loadTunnel makes local paths absolute from the file's directory and keeps the edge's" $ do
        tmp <- getTemporaryDirectory
        let dir = tmp </> "salmon-tunnel-turnup-load"
        createDirectoryIfMissing True dir
        LByteString.writeFile (dir </> "tunnel.json") exampleFile
        loaded <- loadTunnel (dir </> "tunnel.json")
        removeDirectoryRecursive dir
        t <- either assertFailure pure loaded
        assertEqual "" (dir </> "kits") t.tunnelKitsDir
        assertEqual "" (dir </> "hosts") t.tunnelHostsDir
        case t.tunnelEdge.edgeReach of
            ReachSsh s -> do
                assertEqual "" (Just (dir </> "keys/edge")) s.sshIdentity
                assertEqual "" (Just (dir </> "keys/edge.known_hosts")) s.sshKnownHosts
            ReachGcp _ -> assertFailure "gcp"
        assertEqual "" "/usr/local/bin/microdns" t.tunnelEdge.edgeMicrodnsBin
    ]
  where
    isIn n s = n `Text.isInfixOf` Text.pack s
    replacePeerKey from to (Aeson.Object o) = Aeson.Object (fmap (renamePeers from to) o)
    replacePeerKey _ _ v = v
    renamePeers from to (Aeson.Array ps) = Aeson.Array (fmap (rename from to) ps)
    renamePeers _ _ v = v
    rename from to (Aeson.Object p) = Aeson.Object (rekey from to p)
    rename _ _ v = v
    rekey from to p = case Aeson.decode (Aeson.encode p) :: Maybe (Map.Map Text Aeson.Value) of
        Just m | Just v <- Map.lookup from m -> either error id (Aeson.eitherDecode (Aeson.encode (Map.insert to v (Map.delete from m))))
        _ -> p

parseSeed :: [String] -> Maybe Seed
parseSeed = Opt.getParseResult . Opt.execParserPure Opt.defaultPrefs (Opt.info parseRecord mempty)

directiveTests :: [TestTree]
directiveTests =
    [ testCase "seeds: --file, kit-issue, kit-rotate" $ do
        case parseSeed ["--file", "t.json"] of
            Just (SeedTurnup "t.json") -> pure ()
            _ -> assertFailure "turnup seed"
        case parseSeed ["kit-issue", "--file", "t.json", "--peer", "blog"] of
            Just (SeedKitIssue "t.json" "blog") -> pure ()
            _ -> assertFailure "kit-issue seed"
        case parseSeed ["kit-rotate", "--file", "t.json", "--peer", "blog"] of
            Just (SeedKitRotate "t.json" "blog") -> pure ()
            _ -> assertFailure "kit-rotate seed"
    , testCase "every directive round-trips through JSON" $ do
        let host = either (error . show) id (hostSpecOf example edgeKey [("blog", blogKey)] "nas")
            ds =
                [ DirTurnup example (Self.SelfPath "/usr/local/bin/salmon-tunnel")
                , DirKitIssue example "blog"
                , DirKitRotate example "blog" blogKey "20261212T000000Z"
                , DirEdge (edgeSpecOf example [("blog", blogKey)])
                , DirSpoke host
                ]
        mapM_ (\d -> assertEqual "" (Right d) (Aeson.eitherDecode (Aeson.encode d))) ds
    , testCase "the directive writes the defaults out" $ do
        let v = Text.decodeUtf8 (LByteString.toStrict (Aeson.encode (DirKitIssue example "blog")))
        mapM_ (\k -> assertBool (Text.unpack k) (k `Text.isInfixOf` v)) ["\"wg_iface\":\"wg-tun\"", "\"state_dir\":\"/var/lib/salmon-tunnel/tun\"", "\"public_address\":\"203.0.113.7\"", "\"keepalive_seconds\":25", "\"hosts_dir\":\"hosts\"", "\"microdns_web_port\":8053"]
    , testCase "an unknown directive key is refused" $
        assertBool "" (either (const True) (const False) (Aeson.eitherDecode "{\"turnup\":{\"tunnel\":{},\"self\":\"x\",\"extra\":1}}" :: Either String Directive))
    ]

renderingTests :: [TestTree]
renderingTests =
    [ testCase "the edge directive: every spoke with its key inline, the file's settings, no problem" $ do
        let s = edgeSpecOf example [("blog", blogKey)]
        assertEqual "" [] (Edge.problems s)
        assertEqual "" [("nas", nasKey), ("blog", blogKey)] [(sp.spoke_name, sp.spoke_public_key) | sp <- s.edge_spokes]
        assertEqual "" "https://acme-staging-v02.api.letsencrypt.org/directory" s.edge_acme_directory
        assertEqual "" "203.0.113.7" s.edge_public_address
        assertEqual "" "wg-tun" s.edge_wg_iface
    , testCase "the edge directive installs the serve unit (F10), whose directive this binary reads back as the tending edge" $ do
        let s = edgeSpecOf example [("blog", blogKey)]
        assertEqual "" (Just Edge.ServeInstall) s.edge_serve
        assertEqual "" (Right (DirEdge s{Edge.edge_serve = Just Edge.ServeTending})) (Aeson.eitherDecode (Edge.serveDirectiveJson s))
    , testCase "join.json is rs/fixtures/join.json byte for byte" $ do
        fixture <- ByteString.readFile (".." </> "rs" </> "fixtures" </> "join.json")
        let rendered = Text.encodeUtf8 (renderJoin (joinDocOf example (peerNamed "blog" example) edgeKey))
        assertEqual "" fixture rendered
    , testCase "join.json: a peer's keepalive override, 0, and ports once each in declared order" $ do
        let blog = (peerNamed "blog" example){peerKeepalive = Just 0, peerRoutes = [Route "blog" 8080 False Nothing, Route "www" 8080 False Nothing, Route "api" 9000 False Nothing]}
            j = joinDocOf example blog edgeKey
        assertEqual "" 0 j.join_keepalive
        assertEqual "" [(8080, 8080), (9000, 9000)] j.join_ports
        assertBool "" ("\"ports\": [8080, 9000]" `Text.isInfixOf` renderJoin j)
    , testCase "a host's document: one spoke directive, the edge as its only peer, with endpoint and keepalive" $ do
        h <- either (assertFailure . show) pure (hostSpecOf example edgeKey [("blog", blogKey)] "nas")
        assertEqual "" [("edge", edgeKey, Just "203.0.113.7:51820", Just 25)] [(l.link_name, l.link_pubkey, l.link_endpoint, l.link_keepalive) | l <- h.host_peers]
        assertEqual "" "wg-tun" h.host_iface
        assertBool "the edge may reach the route's port" (any (\r -> "2342" `elem` Mesh.rule_words r) h.host_input_rules)
        doc <- either assertFailure pure (Aeson.eitherDecode (renderHostDocument example h) :: Either String Document)
        case doc.docSeeds of
            [SeedDirective v] -> assertEqual "" (Aeson.Success (DirSpoke h)) (Aeson.fromJSON v)
            _ -> assertFailure "one inline directive"
    , testCase "a host's keepalive left unset is the mesh's own view, byte for byte (nothing new is rendered)" $ do
        let mesh = either (error . show) id (Mesh.genHost (Edge.meshSeedFor edgeKey (edgeSpecOf example [("blog", blogKey)])) "nas")
        h <- either (assertFailure . show) pure (hostSpecOf example edgeKey [("blog", blogKey)] "nas")
        assertEqual "" mesh h
        assertEqual "" (renderHostDocument example mesh) (renderHostDocument example h)
    , testCase "a host's keepalive: the peer's override, else the file's, 0 kept as off" $ do
        let nasKeepalive t = do
                h <- either (assertFailure . show) pure (hostSpecOf t edgeKey [("blog", blogKey)] "nas")
                pure [l.link_keepalive | l <- h.host_peers]
            nas = peerNamed "nas" example
            withNas p = example{tunnelPeers = [if x.peerName == "nas" then p else x | x <- example.tunnelPeers]}
        assertEqual "file 40" [Just 40] =<< nasKeepalive example{tunnelKeepalive = 40}
        assertEqual "peer 15" [Just 15] =<< nasKeepalive (withNas nas{peerKeepalive = Just 15})
        assertEqual "peer 0 over file 40" [Just 0] =<< nasKeepalive ((withNas nas{peerKeepalive = Just 0}){tunnelKeepalive = 40})
        assertEqual "file 0" [Just 0] =<< nasKeepalive example{tunnelKeepalive = 0}
    , testCase "a host's keepalive changes neither the edge directive nor the edge's view" $ do
        let t = example{tunnelKeepalive = 40}
        assertEqual "" (edgeSpecOf example [("blog", blogKey)]) (edgeSpecOf t [("blog", blogKey)])
        assertEqual "" (Edge.edgeHost (edgeSpecOf example [("blog", blogKey)])) (Edge.edgeHost (edgeSpecOf t [("blog", blogKey)]))
    , testCase "isWireGuardKey" $ do
        assertBool "" (isWireGuardKey edgeKey)
        assertBool "" (not (isWireGuardKey "not-a-key"))
        assertBool "" (not (isWireGuardKey (Text.take 43 edgeKey <> "!")))
    ]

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
    [ testCase "the turnup: kit keys -> edge call -> edge key read back -> join.json and host document -> the probed route" $ do
        let t = anchoredAt "/w"
            dag = foldOp (turnupOp (Self.SelfPath "/usr/local/bin/salmon-tunnel") t)
            privateKey = mkRef "tunnel-kit-private-key" ("/w/kits/blog/private.key" :: FilePath)
            publicKey = mkRef "tunnel-kit-public-key" ("/w/kits/blog/public.key" :: FilePath)
            call = mkRef "deferred" ("salmon-tunnel edge tun" :: Text)
            readback = mkRef "tunnel-edge-public-key" ("/w/kits/edge.pub" :: FilePath)
            joinRef = mkRef "tunnel-kit-join" ("/w/kits/blog/join.json" :: FilePath)
            hostDoc = mkRef "tunnel-host-document" ("/w/hosts/nas.json" :: FilePath)
            probes = [r | (r, a) <- Map.toList (Dag.dagNodes dag), "https://" `Text.isInfixOf` a.extension.help]
            present r = assertBool ("no node " <> show r) (Map.member r (Dag.dagNodes dag))
            before a b = assertBool (show b <> " does not wait for " <> show a) (a `Set.member` reachable dag b)
        assertEqual "conflicts" 0 (length (Dag.dagConflicts dag))
        mapM_ present [privateKey, publicKey, call, readback, joinRef, hostDoc]
        privateKey `before` publicKey
        publicKey `before` call
        call `before` readback
        readback `before` joinRef
        readback `before` hostDoc
        assertEqual "one probe, for blog only" 1 (length probes)
        mapM_ (\p -> mapM_ (`before` p) [call, joinRef, hostDoc]) probes
    , testCase "kit-issue: that kit's keys and join.json, the read-back, no edge call" $ do
        let dag = foldOp (kitIssueOp (anchoredAt "/w") "blog")
            refs = Map.keys (Dag.dagNodes dag)
        assertBool "no edge call" (mkRef "deferred" ("salmon-tunnel edge tun" :: Text) `notElem` refs)
        assertBool "join" (mkRef "tunnel-kit-join" ("/w/kits/blog/join.json" :: FilePath) `elem` refs)
        assertBool "key" (mkRef "tunnel-kit-private-key" ("/w/kits/blog/private.key" :: FilePath) `elem` refs)
    , testCase "kit-rotate: the move aside comes before the private key" $ do
        let dag = foldOp (kitRotateOp (anchoredAt "/w") "blog" blogKey "20261212T000000Z")
            aside = mkRef "tunnel-kit-key-aside" ("/w/kits/blog" :: FilePath, blogKey)
            privateKey = mkRef "tunnel-kit-private-key" ("/w/kits/blog/private.key" :: FilePath)
        assertBool "" (aside `Set.member` reachable dag privateKey)
    , testCase "an invalid declaration is one node that throws every refusal" $ do
        let blog = peerNamed "blog" example
            dag = foldOp (turnupOp (Self.SelfPath "/x") (withPeers [blog{peerPublicKey = Just blogKey}]))
        assertEqual "" [mkRef "salmon-tunnel-refused" ("tun" :: Text)] (Map.keys (Dag.dagNodes dag))
    , testCase "no byte of a kit's private key is in any help or notes" $ do
        tmp <- getTemporaryDirectory
        let dir = tmp </> "salmon-tunnel-turnup-secret"
            t = anchoredAt dir
            paths = kitPaths t "blog"
            secretKey = "aGVsbG8tdGhpcy1pcy1hLXByaXZhdGUta2V5LWZpeHQ="
        createDirectoryIfMissing True paths.kit_dir
        ByteString.writeFile paths.kit_private_key (Text.encodeUtf8 secretKey)
        let texts = concat [a.extension.help : a.extension.notes | o <- [turnupOp (Self.SelfPath "/x") t, kitIssueOp t "blog", kitRotateOp t "blog" blogKey "s"], a <- Map.elems (Dag.dagNodes (foldOp o))]
        assertBool "graph has nodes" (length texts > 10)
        assertBool "key bytes in a help or note" (not (any (secretKey `Text.isInfixOf`) texts))
        removeDirectoryRecursive dir
    ]

keyFileTests :: [TestTree]
keyFileTests =
    [ testCase "a kit's private key: absent is Failure, 0644 is refused naming the mode, 0600 is Success" $ do
        tmp <- getTemporaryDirectory
        let dir = tmp </> "salmon-tunnel-turnup-mode"
            t = anchoredAt dir
            paths = kitPaths t "blog"
            node = kitPrivateKey t "blog"
            checkIt = (extensionOf node).check
        createDirectoryIfMissing True paths.kit_dir
        absent <- checkIt
        ByteString.writeFile paths.kit_private_key "c2VjcmV0\n"
        setFileMode paths.kit_private_key 0o644
        loose <- checkIt
        setFileMode paths.kit_private_key 0o600
        tight <- checkIt
        removeDirectoryRecursive dir
        assertBool (show absent) (isFailure absent)
        case loose of
            Failure why -> assertBool (Text.unpack why) ("mode 644" `Text.isInfixOf` why && not ("c2VjcmV0" `Text.isInfixOf` why))
            other -> assertFailure (show other)
        assertEqual "" Success tight
    , testCase "kit-rotate's move aside: moves the pair once, then finds another key and moves nothing" $ do
        tmp <- getTemporaryDirectory
        let dir = tmp </> "salmon-tunnel-turnup-rotate"
            t = anchoredAt dir
            paths = kitPaths t "blog"
            dag = foldOp (kitRotateOp t "blog" blogKey "S")
        aside <- maybe (assertFailure "no aside node") pure (Map.lookup (mkRef "tunnel-kit-key-aside" (paths.kit_dir, blogKey)) (Dag.dagNodes dag))
        createDirectoryIfMissing True paths.kit_dir
        ByteString.writeFile paths.kit_private_key "c2VjcmV0\n"
        ByteString.writeFile paths.kit_public_key (Text.encodeUtf8 (blogKey <> "\n"))
        first <- aside.extension.check
        aside.extension.up
        moved <- (,,) <$> doesFileExist (paths.kit_private_key <> ".S") <*> doesFileExist (paths.kit_public_key <> ".S") <*> doesFileExist paths.kit_private_key
        ByteString.writeFile paths.kit_public_key (Text.encodeUtf8 (nasKey <> "\n"))
        second <- aside.extension.check
        aside.extension.up
        stillThere <- doesFileExist paths.kit_public_key
        removeDirectoryRecursive dir
        assertBool (show first) (isFailure first)
        assertEqual "" (True, True, False) moved
        assertEqual "" Success second
        assertBool "a second run moves nothing" stillThere
    ]
  where
    isFailure (Failure _) = True
    isFailure _ = False
    extensionOf o = (Map.elems (Dag.dagNodes (foldOp o)) !! 0).extension

-------------------------------------------------------------------------------
-- F7: the GCP edge. Layer 0 only: nothing here runs gcloud or reaches GCP.

-- | 'exampleFile' with @edge.gcp@ in place of @edge.ssh@.
gcpFile :: Aeson.Value
gcpFile = either error id $ do
    v <- Aeson.eitherDecode exampleFile
    pure (setEdge v)
  where
    setEdge (Aeson.Object o) = Aeson.Object (adjustKey gcpEdge "edge" o)
    setEdge v = v
    gcpEdge (Aeson.Object e) =
        Aeson.Object
            ( KeyMap.insert
                "gcp"
                ( Aeson.object
                    [ "project" Aeson..= ("tun-proj" :: Text)
                    , "zone" Aeson..= ("europe-west1-b" :: Text)
                    , "image_family" Aeson..= ("debian-12" :: Text)
                    , "image_project" Aeson..= ("debian-cloud" :: Text)
                    , "ssh_source_ranges" Aeson..= ["198.51.100.4/32" :: Text]
                    ]
                )
                (KeyMap.delete "ssh" e)
            )
    gcpEdge v = v

gcpExample :: Tunnel
gcpExample = either error withDefaults (Aeson.eitherDecode (Aeson.encode gcpFile))

gcpAnchoredAt :: FilePath -> Tunnel
gcpAnchoredAt dir =
    t
        { tunnelKitsDir = dir </> "kits"
        , tunnelHostsDir = dir </> "hosts"
        , tunnelEdge = case t.tunnelEdge.edgeReach of
            ReachGcp g -> t.tunnelEdge{edgeReach = ReachGcp g{gcpKeysDir = dir </> "gcp"}}
            ReachSsh _ -> t.tunnelEdge
        }
  where
    t = gcpExample

gcpOf :: Tunnel -> GcpDecl
gcpOf t = case t.tunnelEdge.edgeReach of
    ReachGcp g -> g
    ReachSsh _ -> error "not a gcp edge"

editGcp :: (GcpDecl -> GcpDecl) -> Tunnel
editGcp f = gcpExample{tunnelEdge = gcpExample.tunnelEdge{edgeReach = ReachGcp (f (gcpOf gcpExample))}}

argv :: Compute.ComputeCommand -> [String]
argv c = case cmdspec (prepare Compute.computeCommand c) of
    RawCommand _ args -> args
    ShellCommand x -> [x]

gcpTests :: [TestTree]
gcpTests =
    [ testCase "the gcp example has no problem; defaults written out; no public address" $ do
        assertEqual "" [] (turnupProblems gcpExample)
        let g = gcpOf gcpExample
        assertEqual "address" (Just "salmon-tunnel-tun") g.gcpAddressName
        assertEqual "subnet" (Just "default") g.gcpSubnet
        assertEqual "machine type" "e2-small" g.gcpMachineType
        assertEqual "user" "salmon" g.gcpUser
        assertEqual "public address" Nothing gcpExample.tunnelEdge.edgePublicAddress
    , testCase "the directive round-trips, and an unknown key under gcp is refused" $ do
        assertEqual "" (Right gcpExample) (Aeson.eitherDecode (Aeson.encode gcpExample))
        let bad = Aeson.eitherDecode (Aeson.encode (addGcpKey gcpFile)) :: Either String Tunnel
        assertBool (show bad) (either ("unknown key ports" `Text.isInfixOf`) (const False) (either (Left . Text.pack) Right bad))
    , testCase "keys_dir is made absolute from the file's directory" $ do
        tmp <- getTemporaryDirectory
        let dir = tmp </> "salmon-tunnel-turnup-gcp-load"
        createDirectoryIfMissing True dir
        LByteString.writeFile (dir </> "tunnel.json") (Aeson.encode gcpFile)
        loaded <- loadTunnel (dir </> "tunnel.json")
        removeDirectoryRecursive dir
        t <- either assertFailure pure loaded
        assertEqual "" (dir </> "gcp") (gcpOf t).gcpKeysDir
    , testCase "every gcp refusal is collected" $ do
        let t =
                editGcp
                    ( \g ->
                        g
                            { gcpZone = "europe"
                            , gcpImage = Just "img"
                            , gcpUser = "root; rm"
                            , gcpSshSourceRanges = []
                            , gcpNetwork = "Default"
                            , gcpDiskGb = 5
                            }
                    )
        mapM_
            (`refusedWith` t)
            ["is not a zone", "exactly one of image and image_family", "edge.gcp.user", "ssh_source_ranges is empty", "edge.gcp.network", "disk_gb"]
        refusedWith "not an IPv4 CIDR" (editGcp (\g -> g{gcpSshSourceRanges = ["10.0.0.0/33"]}))
        refusedWith "exactly one of image and image_family" (editGcp (\g -> g{gcpImageFamily = Nothing}))
    , testCase "the firewall rules: the spec's public ports from anywhere, ssh from the declared ranges, the edge's tag only" $ do
        let t = gcpExample
            rules = gcpFirewallsOf t (gcpOf t)
        assertEqual "names" ["salmon-tunnel-tun-public", "salmon-tunnel-tun-ssh"] (map (.firewallName) rules)
        assertEqual "public allow" "udp:51820,udp:53,tcp:53,tcp:80,tcp:443" (head rules).firewallAllow
        assertEqual "public ranges" ["0.0.0.0/0"] (head rules).firewallSourceRanges
        assertEqual "ssh allow" "tcp:22" (rules !! 1).firewallAllow
        assertEqual "ssh ranges" ["198.51.100.4/32"] (rules !! 1).firewallSourceRanges
        mapM_ (\r -> assertEqual "tags" ["salmon-tunnel-tun"] r.firewallTargetTags) rules
        assertBool "microdns's web port is not opened" (not ("8053" `Text.isInfixOf` (head rules).firewallAllow))
        assertEqual
            "the public rule's create argv, --quiet included"
            [ "compute", "firewall-rules", "create", "salmon-tunnel-tun-public", "--network", "default"
            , "--allow", "udp:51820,udp:53,tcp:53,tcp:80,tcp:443", "--source-ranges", "0.0.0.0/0", "--project", "tun-proj", "--target-tags", "salmon-tunnel-tun"
            , "--description", "salmon:tunnel:tun", "--quiet" ]
            (argv (Compute.FirewallCreate (head rules)))
    , testCase "a declared wg_port is the one opened" $ do
        let t = gcpExample{tunnelEdge = gcpExample.tunnelEdge{edgeWgPort = 41641}}
        assertEqual "" "udp:41641,udp:53,tcp:53,tcp:80,tcp:443" (head (gcpFirewallsOf t (gcpOf t))).firewallAllow
    , testCase "the address is regional, external, in the zone's region; the instance claims it and carries the tag" $ do
        let t = gcpAnchoredAt "/w"
            g = gcpOf t
            addr = gcpAddressOf t g
            create = argv (Compute.InstancesCreate (gcpInstanceOf t g))
        assertEqual "region" "europe-west1" (Core.regionName addr.addressRegion)
        assertEqual "address argv" ["compute", "addresses", "create", "salmon-tunnel-tun", "--region", "europe-west1", "--project", "tun-proj", "--quiet"] (argv (Compute.AddressesCreate addr))
        mapM_
            (\(flag, val) -> assertBool (flag <> " " <> val <> " in " <> show create) ([flag, val] `isInfixOfList` create))
            [ ("--address", "salmon-tunnel-tun")
            , ("--tags", "salmon-tunnel-tun")
            , ("--image-family", "debian-12")
            , ("--image-project", "debian-cloud")
            , ("--machine-type", "e2-small")
            , ("--zone", "europe-west1-b")
            , ("--metadata-from-file", "startup-script=/w/gcp/startup-script.sh")
            , ("--metadata", "enable-oslogin=FALSE")
            , ("--labels", "salmon-tunnel=tun")
            ]
        assertBool "no --scopes, --service-account or run limit" (not (any (`elem` create) ["--scopes", "--service-account", "--max-run-duration"]))
    , testCase "the gcp turnup: key pairs and gcp nodes before the instance, the instance before the edge address, then read-back and join" $ do
        let t = gcpAnchoredAt "/w"
            dag = foldOp (turnupOp (Self.SelfPath "/usr/local/bin/salmon-tunnel") t)
            nodes = Dag.dagNodes dag
            byHelp needle = [r | (r, a) <- Map.toList nodes, needle `Text.isInfixOf` a.extension.help]
            one needle = case byHelp needle of
                [r] -> pure r
                rs -> assertFailure ("expected one node with help " <> show needle <> ", got " <> show rs)
            before a b = assertBool (show b <> " does not wait for " <> show a) (a `Set.member` reachable dag b)
            publicKey = mkRef "tunnel-kit-public-key" ("/w/kits/blog/public.key" :: FilePath)
            edgeAddr = mkRef "tunnel-edge-address" ("/w/kits/edge.address" :: FilePath)
            readback = mkRef "tunnel-edge-public-key" ("/w/kits/edge.pub" :: FilePath)
            joinRef = mkRef "tunnel-kit-join" ("/w/kits/blog/join.json" :: FilePath)
            hostDoc = mkRef "tunnel-host-document" ("/w/hosts/nas.json" :: FilePath)
            provision = mkRef "gcp-vm-provision" ("salmon-tunnel-tun" :: Text)
        assertEqual "conflicts" 0 (length (Dag.dagConflicts dag))
        instanceRef <- one "GCE instance salmon-tunnel-tun"
        addressRef <- one "reserves external IP salmon-tunnel-tun"
        rules <- mapM one ["allows udp:51820,udp:53,tcp:53,tcp:80,tcp:443 to salmon-tunnel-tun", "allows tcp:22 to salmon-tunnel-tun"]
        mapM_ (`before` instanceRef) (publicKey : addressRef : rules)
        instanceRef `before` provision
        provision `before` edgeAddr
        edgeAddr `before` readback
        readback `before` joinRef
        readback `before` hostDoc
        assertBool "the edge call over ssh is not declared" (mkRef "deferred" ("salmon-tunnel edge tun" :: Text) `Map.notMember` nodes)
        case Map.lookup provision nodes of
            Nothing -> assertFailure "no provision node"
            Just a -> do
                assertBool (show a.extension.notes) (any ("kept by `run down`" `Text.isInfixOf`) a.extension.notes)
                assertBool (show a.extension.notes) (any ("deletes the instance if it carries the label salmon-tunnel=tun" `Text.isInfixOf`) a.extension.notes)
        -- the three nodes whose down is kept are the ones guarded by a mark, and they say so
        assertEqual "owned refs" (Set.fromList (instanceRef : rules)) (Set.fromList (gcpOwnedRefs t (gcpOf t)))
        mapM_
            ( \r -> case Map.lookup r nodes of
                Nothing -> assertFailure ("no node " <> show r)
                Just a -> assertBool (show a.extension.notes) (any ("owned through the " `Text.isPrefixOf`) a.extension.notes)
            )
            (instanceRef : rules)
        assertBool "the address is not one of them" (addressRef `notElem` gcpOwnedRefs t (gcpOf t))
    , testCase "the ownership marks: the instance's label and the rules' description, and the turnup refuses a name GCP would" $ do
        let t = gcpAnchoredAt "/w"
            g = gcpOf t
        assertEqual "label" (Core.OwnerLabel "salmon-tunnel" "tun") (gcpOwnerLabel t)
        assertEqual "marker" "salmon:tunnel:tun" (gcpOwnerMarker t)
        assertEqual "instance owner" (Just (gcpOwnerLabel t)) (gcpInstanceOf t g).instanceOwner
        mapM_ (\r -> assertEqual "rule owner" (Just "salmon:tunnel:tun") r.firewallOwner) (gcpFirewallsOf t g)
        refusedWith "is not a GCP name" gcpExample{tunnelName = "Tun"}
        refusedWith "is not a GCP name" gcpExample{tunnelName = Text.replicate 50 "a"}
    , testCase "run down of the edge: guarded deletes, from recorded describe output (no gcloud runs)" $ do
        let t = gcpAnchoredAt "/w"
            owner = gcpOwnerLabel t
            marker = gcpOwnerMarker t
            notFound = "ERROR: (gcloud.compute.instances.describe) Could not fetch resource:\n - The resource 'projects/tun-proj/zones/europe-west1-b/instances/salmon-tunnel-tun' was not found\n"
            ours = "{\n  \"labels\": {\n    \"salmon-tunnel\": \"tun\"\n  }\n}\n"
            other = "{\n  \"labels\": {\n    \"salmon-tunnel\": \"other\"\n  }\n}\n"
            rule d = Text.encodeUtf8 ("{\"name\": \"salmon-tunnel-tun-ssh\", \"network\": \"https://www.googleapis.com/compute/v1/projects/tun-proj/global/networks/default\", \"direction\": \"INGRESS\", \"allowed\": [{\"IPProtocol\": \"tcp\", \"ports\": [\"22\"]}], \"sourceRanges\": [\"198.51.100.4/32\"], \"targetTags\": [\"salmon-tunnel-tun\"]" <> d <> "}")
        assertEqual "labelled instance" Compute.OwnedOurs (Compute.interpretInstanceOwnership owner ExitSuccess ours "")
        assertEqual "another tunnel's" Compute.OwnedForeign (Compute.interpretInstanceOwnership owner ExitSuccess other "")
        assertEqual "no labels at all" Compute.OwnedForeign (Compute.interpretInstanceOwnership owner ExitSuccess "{}\n" "")
        assertEqual "not found" Compute.OwnedAbsent (Compute.interpretInstanceOwnership owner (ExitFailure 1) "" notFound)
        assertBool "a describe that could not tell" (case Compute.interpretInstanceOwnership owner (ExitFailure 1) "" "ERROR: permission denied\n" of Compute.OwnedUndetermined _ -> True; _ -> False)
        assertEqual "marked rule" Compute.OwnedOurs (Compute.interpretFirewallOwnership marker ExitSuccess (rule ", \"description\": \"salmon:tunnel:tun\"") "")
        assertEqual "hand-made rule" Compute.OwnedForeign (Compute.interpretFirewallOwnership marker ExitSuccess (rule "") "")
        assertEqual "someone's description" Compute.OwnedForeign (Compute.interpretFirewallOwnership marker ExitSuccess (rule ", \"description\": \"ssh for the edge\"") "")
        -- the guard itself, with the delete standing in as a counter
        deletes <- newIORef (0 :: Int)
        let del = modifyIORef deletes (+ 1)
        Compute.ownedDown "instance salmon-tunnel-tun" (pure Compute.OwnedOurs) del
        Compute.ownedDown "instance salmon-tunnel-tun" (pure Compute.OwnedForeign) del
        Compute.ownedDown "instance salmon-tunnel-tun" (pure Compute.OwnedAbsent) del
        r <- try (Compute.ownedDown "instance salmon-tunnel-tun" (pure (Compute.OwnedUndetermined "permission denied")) del)
        n <- readIORef deletes
        assertEqual "only ours is deleted" 1 n
        case r of
            Left e -> assertBool (show e) ("not deleting" `Text.isInfixOf` Text.pack (show (e :: IOError)))
            Right () -> assertFailure "an undetermined owner did not fail the down"
    , testCase "the ssh turnup declares no gcp node" $ do
        let refs = Map.elems (Dag.dagNodes (foldOp (turnupOp (Self.SelfPath "/x") (anchoredAt "/w"))))
        assertBool "" (not (any (\a -> any (`Text.isInfixOf` a.extension.help) ["GCE", "external IP", "allows "]) refs))
    , testCase "join.json and the host document wait for the edge address with gcp, and use it once there" $ do
        tmp <- getTemporaryDirectory
        let dir = tmp </> "salmon-tunnel-turnup-gcp-join"
            t = gcpAnchoredAt dir
            blog = peerNamed "blog" t
            node = joinFile t blog
            ext = (Map.elems (Dag.dagNodes (foldOp node)) !! 0).extension
        createDirectoryIfMissing True (dir </> "kits")
        ByteString.writeFile (edgePublicKeyPath t) (Text.encodeUtf8 (edgeKey <> "\n"))
        missing <- ext.check
        ByteString.writeFile (edgeAddressPath t) "203.0.113.9\n"
        ext.up
        written <- ByteString.readFile (kitPaths t "blog").kit_join
        removeDirectoryRecursive dir
        assertBool (show missing) (case missing of Failure why -> "reserved address" `Text.isInfixOf` why; _ -> False)
        assertBool "endpoint is the address read" ("\"endpoint\": \"203.0.113.9:51820\"" `Text.isInfixOf` Text.decodeUtf8 written)
        assertBool "notes name the file, not an empty endpoint" (any ("edge.address" `Text.isInfixOf`) ext.notes)
    ]
  where
    addGcpKey (Aeson.Object o) = Aeson.Object (adjustKey (\case Aeson.Object e -> Aeson.Object (adjustKey (\case Aeson.Object g -> Aeson.Object (KeyMap.insert "ports" (Aeson.toJSON [22 :: Int]) g); v -> v) "gcp" e); v -> v) "edge" o)
    addGcpKey v = v
    isInfixOfList needle hay = any (\i -> take (length needle) (drop i hay) == needle) [0 .. length hay]

adjustKey :: (Aeson.Value -> Aeson.Value) -> Aeson.Key -> KeyMap.KeyMap Aeson.Value -> KeyMap.KeyMap Aeson.Value
adjustKey f k m = maybe m (\v -> KeyMap.insert k (f v) m) (KeyMap.lookup k m)

downTests :: [TestTree]
downTests =
    [ testCase "the ssh edge call says that run down reaches the edge, and what the edge keeps" $ do
        let dag = foldOp (turnupOp (Self.SelfPath "/x") (anchoredAt "/w"))
            call = mkRef "deferred" ("salmon-tunnel edge tun" :: Text)
        act <- maybe (assertFailure "no edge call") pure (Map.lookup call (Dag.dagNodes dag))
        assertBool (show act.extension.notes) (edgeDownNote `elem` act.extension.notes)
        assertBool "the old note is gone" (not (any ("not built yet" `Text.isInfixOf`) act.extension.notes))
    , testCase "the teardown's walk: the upload, then sudo BINARY run down with the edge directive" $ do
        let t = anchoredAt "/w"
            dag = foldOp (sshEdgeCall (Self.SelfPath "/usr/local/bin/salmon-tunnel") t (sshOf t) CLI.Down [("blog", blogKey)])
            calls = [a.extension.notes | a <- Map.elems (Dag.dagNodes dag), "calls sudo " `Text.isPrefixOf` a.extension.help]
        assertEqual "one ssh call" 1 (length calls)
        assertEqual "" [["sudo", "tmp/salmon-tunnel", "run", "down"]] calls
        let upDag = foldOp (sshEdgeCall (Self.SelfPath "/usr/local/bin/salmon-tunnel") t (sshOf t) CLI.Up [("blog", blogKey)])
        assertEqual "the up walk is the same call with run up" [["sudo", "tmp/salmon-tunnel", "run", "up"]] [a.extension.notes | a <- Map.elems (Dag.dagNodes upDag), "calls sudo " `Text.isPrefixOf` a.extension.help]
    , testCase "the teardown refuses, naming the path, when a kit's public key is missing (nothing is reached)" $ do
        tmp <- getTemporaryDirectory
        let dir = tmp </> "salmon-tunnel-turnup-down-spec"
            t = anchoredAt dir
        createDirectoryIfMissing True dir
        r <- try (edgeTeardown (Self.SelfPath "/x") t (sshOf t))
        removeDirectoryRecursive dir
        case r of
            Left e -> assertBool (show e) (Text.pack (kitPaths t "blog").kit_public_key `Text.isInfixOf` Text.pack (show (e :: IOError)))
            Right () -> assertFailure "the teardown went on without the kit's key"
    ]
  where
    sshOf :: Tunnel -> SshDecl
    sshOf t = case t.tunnelEdge.edgeReach of
        ReachSsh s -> s
        ReachGcp _ -> error "the example reaches its edge over ssh"

-- | 'example' with @edge.endpoint_name@ set, through the file's JSON.
withEndpointName :: Text -> Either String Tunnel
withEndpointName n = edit (\case Aeson.Object o -> Aeson.Object (adjustKey (\case Aeson.Object e -> Aeson.Object (KeyMap.insert "endpoint_name" (Aeson.toJSON n) e); v -> v) "edge" o); v -> v)

endpointNameTests :: [TestTree]
endpointNameTests =
    [ testCase "unset, nothing changes: the directive has no endpoint_name and join.json carries the address" $ do
        let v = Text.decodeUtf8 (LByteString.toStrict (Aeson.encode (DirTurnup example (Self.SelfPath "/x"))))
        assertBool "no endpoint_name key" (not ("endpoint_name" `Text.isInfixOf` v))
        assertEqual "" Nothing example.tunnelEdge.edgeEndpointName
        assertEqual "" (Just "203.0.113.7:51820") (kitEndpoint example)
    , testCase "set: join.json carries the name with the WireGuard port, and nothing else moves" $ do
        t <- either assertFailure pure (withEndpointName "edge.tun.example.com")
        assertEqual "" [] (turnupProblems t)
        assertEqual "the directive round-trips" (Right (DirTurnup t (Self.SelfPath "/x"))) (Aeson.eitherDecode (Aeson.encode (DirTurnup t (Self.SelfPath "/x"))))
        let j = joinDocOf t (peerNamed "blog" t) edgeKey
        assertEqual "" "edge.tun.example.com:51820" j.join_endpoint
        assertBool "" ("\"endpoint\": \"edge.tun.example.com:51820\"," `Text.isInfixOf` renderJoin j)
        -- the edge directive keeps the address (a host's spoke follows the name, below)
        assertEqual "edge directive" (edgeSpecOf example [("blog", blogKey)]) (edgeSpecOf t [("blog", blogKey)])
        assertEqual "edge endpoint" (Just "203.0.113.7:51820") (edgeEndpoint t)
    , testCase "the join node's notes say the endpoint is a name; unset, they are as before" $ do
        t <- either assertFailure pure (withEndpointName "edge.tun.example.com")
        let notesOf x = (Map.elems (Dag.dagNodes (foldOp (joinFile x (peerNamed "blog" x)))) !! 0).extension.notes
        assertBool (show (notesOf t)) (any ("endpoint edge.tun.example.com:51820 (a name, looked up again by the kit)" `Text.isPrefixOf`) (notesOf t))
        assertBool (show (notesOf example)) (any ("endpoint 203.0.113.7:51820, address" `Text.isPrefixOf`) (notesOf example))
    , testCase "set: a host spoke dials the name and follows it; the edge's own view is unchanged" $ do
        t <- either assertFailure pure (withEndpointName "edge.tun.example.com")
        h <- either (assertFailure . show) pure (hostSpecOf t edgeKey [("blog", blogKey)] "nas")
        assertEqual "host spoke" [(Just "edge.tun.example.com:51820", True)] [(l.link_endpoint, l.link_follow_endpoint) | l <- h.host_peers]
        h0 <- either (assertFailure . show) pure (hostSpecOf example edgeKey [("blog", blogKey)] "nas")
        assertEqual "only the edge link moves" [l{Mesh.link_endpoint = Just "edge.tun.example.com:51820", Mesh.link_follow_endpoint = True} | l <- h0.host_peers] h.host_peers
        assertEqual "the edge's view" (Edge.edgeHost (edgeSpecOf example [("blog", blogKey)])) (Edge.edgeHost (edgeSpecOf t [("blog", blogKey)]))
        let doc = Text.decodeUtf8 (LByteString.toStrict (renderHostDocument t h))
        assertBool (Text.unpack doc) ("\"link_follow_endpoint\":true" `Text.isInfixOf` doc)
        assertEqual "the document's directive round-trips" (Right (DirSpoke h)) (Aeson.eitherDecode (Aeson.encode (DirSpoke h)))
    , testCase "unset: a host spoke dials the address, follows nothing, and its document has no follow key" $ do
        h <- either (assertFailure . show) pure (hostSpecOf example edgeKey [("blog", blogKey)] "nas")
        assertEqual "host spoke" [(Just "203.0.113.7:51820", False)] [(l.link_endpoint, l.link_follow_endpoint) | l <- h.host_peers]
        let doc = Text.decodeUtf8 (LByteString.toStrict (renderHostDocument example h))
        assertBool (Text.unpack doc) (not ("follow" `Text.isInfixOf` doc))
        let helps = [a.extension.help | a <- Map.elems (Dag.dagNodes (foldOp (Mesh.hostOp silent Edge.debianBinaries.bin_mesh h)))]
        assertBool (show helps) (not (any ("follow " `Text.isPrefixOf`) helps))
    , testCase "set: the spoke directive's graph has one follow node for the edge, after its peer" $ do
        t <- either assertFailure pure (withEndpointName "edge.tun.example.com")
        h <- either (assertFailure . show) pure (hostSpecOf t edgeKey [("blog", blogKey)] "nas")
        let dag = foldOp (Mesh.hostOp silent Edge.debianBinaries.bin_mesh h)
            follows = [a | a <- Map.elems (Dag.dagNodes dag), "follow " `Text.isPrefixOf` a.extension.help]
            peerRef = mkRef "wg-peer-value" ("wg-tun" :: Text, edgeKey)
        case follows of
            [a] -> do
                assertEqual "" "follow edge.tun.example.com:51820 for a peer on wg-tun" a.extension.help
                assertBool "after the edge's peer" (peerRef `Set.member` reachable dag a.extension.ref)
            _ -> assertFailure (show (fmap (.extension.help) follows))
    , testCase "the host document's notes say the host follows the name; unset, they are as before" $ do
        t <- either assertFailure pure (withEndpointName "edge.tun.example.com")
        assertBool (show (hostDocumentNotes t "nas")) (any ("the host dials the edge at edge.tun.example.com:51820" `Text.isPrefixOf`) (hostDocumentNotes t "nas"))
        assertEqual "" ["a pull-mode document with one spoke directive, for salmon-tunnel run serve --follow on the host; not signed here", keptNote] (hostDocumentNotes example "nas")
    , testCase "a trailing dot and mixed case are names" $
        mapM_ (\n -> either assertFailure (assertEqual (Text.unpack n) [] . turnupProblems) (withEndpointName n)) ["edge.tun.example.com.", "Edge.Example.NET", "edge", "a-1.example"]
    , testCase "an address, an empty name and bad labels are refused" $
        mapM_
            (\n -> either assertFailure (refusedWith "edge.endpoint_name") (withEndpointName n))
            ["203.0.113.7", "", "edge_x.example.com", "-edge.example.com", "edge-.example.com", "edge..example.com", "edge.example.com:51820", "2001:db8::1", Text.replicate 64 "a" <> ".example"]
    , testCase "with edge.gcp the name is accepted and join.json carries it once the address is read" $ do
        tmp <- getTemporaryDirectory
        let dir = tmp </> "salmon-tunnel-turnup-gcp-join-name"
            t0 = gcpAnchoredAt dir
            t = t0{tunnelEdge = t0.tunnelEdge{edgeEndpointName = Just "edge.tun.example.com"}}
            ext = (Map.elems (Dag.dagNodes (foldOp (joinFile t (peerNamed "blog" t)))) !! 0).extension
        assertEqual "" [] (turnupProblems t)
        createDirectoryIfMissing True (dir </> "kits")
        ByteString.writeFile (edgePublicKeyPath t) (Text.encodeUtf8 (edgeKey <> "\n"))
        ByteString.writeFile (edgeAddressPath t) "203.0.113.9\n"
        ext.up
        written <- ByteString.readFile (kitPaths t "blog").kit_join
        removeDirectoryRecursive dir
        assertBool (show written) ("\"endpoint\": \"edge.tun.example.com:51820\"" `Text.isInfixOf` Text.decodeUtf8 written)
    ]

-- | 'example' with @edge.microdns_upload@ set, through the file's JSON.
withMicrodnsUpload :: Aeson.Value -> Either String Tunnel
withMicrodnsUpload v = edit (\case Aeson.Object o -> Aeson.Object (adjustKey (\case Aeson.Object e -> Aeson.Object (KeyMap.insert "microdns_upload" v e); x -> x) "edge" o); x -> x)

microdnsUploadTests :: [TestTree]
microdnsUploadTests =
    [ testCase "unset, nothing changes: microdns_bin written out, the edge directive with no upload" $ do
        assertEqual "" Nothing example.tunnelEdge.edgeMicrodnsUpload
        let v = Text.decodeUtf8 (LByteString.toStrict (Aeson.encode (DirTurnup example (Self.SelfPath "/x"))))
        assertBool "microdns_bin" ("\"microdns_bin\":\"/usr/local/bin/microdns\"" `Text.isInfixOf` v)
        assertBool "no microdns_upload" (not ("microdns_upload" `Text.isInfixOf` v))
        let e = edgeSpecOf example [("blog", blogKey)]
        assertEqual "" "/usr/local/bin/microdns" e.edge_microdns_bin
        assertEqual "" Nothing e.edge_microdns_upload
    , testCase "set: the edge directive installs it under the state directory from tmp/microdns, and has no problem" $ do
        t <- either assertFailure pure (withMicrodnsUpload (Aeson.String "bin/microdns"))
        assertEqual "" (Just "bin/microdns") t.tunnelEdge.edgeMicrodnsUpload
        assertEqual "" [] (turnupProblems t)
        let e = edgeSpecOf t [("blog", blogKey)]
        assertEqual "" "/var/lib/salmon-tunnel/tun/bin/microdns" e.edge_microdns_bin
        assertEqual "" (Just "tmp/microdns") e.edge_microdns_upload
        assertEqual "" microdnsRemotePath "tmp/microdns"
        assertEqual "" [] (Edge.problems e)
        -- a state_dir of the file's own moves the install path with it
        let moved = t{tunnelEdge = t.tunnelEdge{edgeStateDir = Just "/srv/tun"}}
        assertEqual "" "/srv/tun/bin/microdns" (edgeSpecOf moved []).edge_microdns_bin
    , testCase "the directive round-trips, without microdns_bin; both keys, or an empty upload, are refused" $ do
        t <- either assertFailure pure (withMicrodnsUpload (Aeson.String "bin/microdns"))
        let d = DirTurnup t (Self.SelfPath "/x")
            v = Text.decodeUtf8 (LByteString.toStrict (Aeson.encode d))
        assertEqual "" (Right d) (Aeson.eitherDecode (Aeson.encode d))
        assertBool "no microdns_bin" (not ("microdns_bin" `Text.isInfixOf` v))
        let both = edit (\case Aeson.Object o -> Aeson.Object (adjustKey (\case Aeson.Object e -> Aeson.Object (KeyMap.insert "microdns_bin" "/opt/microdns" (KeyMap.insert "microdns_upload" "bin/microdns" e)); x -> x) "edge" o); x -> x)
        assertBool (show both) (either (("not both" `Text.isInfixOf`) . Text.pack) (const False) both)
        let empty = withMicrodnsUpload (Aeson.String "")
        assertBool (show empty) (either (("microdns_upload is empty" `Text.isInfixOf`) . Text.pack) (const False) empty)
    , testCase "microdns_tcp: unset, not written nor in the edge directive; set, both, and round-trips" $ do
        let edgeKey k v = edit (\case Aeson.Object o -> Aeson.Object (adjustKey (\case Aeson.Object e -> Aeson.Object (KeyMap.insert k v e); x -> x) "edge" o); x -> x)
            directive t = Aeson.encode (DirTurnup t (Self.SelfPath "/x"))
            names t = "microdns_tcp" `Text.isInfixOf` Text.decodeUtf8 (LByteString.toStrict (directive t))
        assertBool "unset" (not (names example))
        assertEqual "unset" Nothing (edgeSpecOf example []).edge_microdns_tcp
        t <- either assertFailure pure (edgeKey "microdns_tcp" (Aeson.Bool True))
        assertBool "set" (names t)
        assertEqual "set" (Just True) (edgeSpecOf t []).edge_microdns_tcp
        assertEqual "round trip" (Right (DirTurnup t (Self.SelfPath "/x"))) (Aeson.eitherDecode (directive t))
    , testCase "loadTunnel anchors the upload to the file's directory" $ do
        tmp <- getTemporaryDirectory
        let dir = tmp </> "salmon-tunnel-turnup-load-microdns"
        v <- either assertFailure pure (Aeson.eitherDecode exampleFile :: Either String Aeson.Value)
        let withUpload = case v of
                Aeson.Object o -> Aeson.Object (adjustKey (\case Aeson.Object e -> Aeson.Object (KeyMap.insert "microdns_upload" "bin/microdns" e); x -> x) "edge" o)
                x -> x
        createDirectoryIfMissing True dir
        LByteString.writeFile (dir </> "tunnel.json") (Aeson.encode withUpload)
        loaded <- loadTunnel (dir </> "tunnel.json")
        removeDirectoryRecursive dir
        t <- either assertFailure pure loaded
        assertEqual "" (Just (dir </> "bin/microdns")) t.tunnelEdge.edgeMicrodnsUpload
    , testCase "the ssh edge call's up walk: the upload over rsync, with the edge's ssh options, before the call; down uploads no microdns" $ do
        t0 <- either assertFailure pure (withMicrodnsUpload (Aeson.String "/w/bin/microdns"))
        let t = t0{tunnelKitsDir = "/w/kits", tunnelHostsDir = "/w/hosts"}
            s = sshOf t
            upDag = foldOp (sshEdgeCall (Self.SelfPath "/usr/local/bin/salmon-tunnel") t s CLI.Up [("blog", blogKey)])
            downDag = foldOp (sshEdgeCall (Self.SelfPath "/usr/local/bin/salmon-tunnel") t s CLI.Down [("blog", blogKey)])
            upload = mkRef "rsync-sendfile" ("/w/bin/microdns" :: FilePath, "tmp/microdns" :: FilePath, "admin" :: Text, "203.0.113.7" :: Text)
            callOf :: Dag.Dag Extension -> [Ref]
            callOf dag = [r | (r, a) <- Map.toList (Dag.dagNodes dag), "calls sudo " `Text.isPrefixOf` a.extension.help]
        assertEqual "no conflict" 0 (length (Dag.dagConflicts upDag))
        call <- case callOf upDag of
            [c] -> pure c
            cs -> assertFailure ("one call expected: " <> show cs)
        assertBool "the upload is a node" (Map.member upload (Dag.dagNodes upDag))
        assertBool "the call waits for the upload" (upload `Set.member` reachable upDag call)
        let mkdirs = [r | (r, a) <- Map.toList (Dag.dagNodes upDag), a.extension.notes == ["mkdir", "-p", "tmp"]]
        assertEqual "one mkdir of ~/tmp" 1 (length mkdirs)
        mapM_ (\m -> assertBool "the microdns upload waits for ~/tmp" (m `Set.member` reachable upDag upload)) mkdirs
        assertBool "down: no microdns upload" (Map.notMember upload (Dag.dagNodes downDag))
        let noUpload = foldOp (sshEdgeCall (Self.SelfPath "/usr/local/bin/salmon-tunnel") (anchoredAt "/w") s CLI.Up [("blog", blogKey)])
        assertEqual "unset: only this binary is uploaded" 1 (length [() | a <- Map.elems (Dag.dagNodes noUpload), "over rsync" `Text.isInfixOf` a.extension.help])
        assertEqual
            "the rsync argv: the edge's identity and known hosts through --rsh"
            ["--copy-links", "--times", "--rsh", "ssh -i keys/edge -o IdentitiesOnly=yes -o UserKnownHostsFile=keys/edge.known_hosts -o StrictHostKeyChecking=accept-new", "/w/bin/microdns", "admin@203.0.113.7:tmp/microdns"]
            (rsyncArgv (Rsync.SendFile "/w/bin/microdns" (Rsync.Remote "admin" "203.0.113.7") microdnsRemotePath (sshClientOpts s)))
    , testCase "the upload's node says what it copies where" $ do
        t <- either assertFailure pure (withMicrodnsUpload (Aeson.String "/w/bin/microdns"))
        let dag = foldOp (microdnsUpload (sshClientOpts (sshOf t)) "admin" "203.0.113.7" "/w/bin/microdns")
        assertEqual "" ["copies /w/bin/microdns to tmp/microdns over rsync"] [a.extension.help | a <- Map.elems (Dag.dagNodes dag), "over rsync" `Text.isInfixOf` a.extension.help]
    ]
  where
    sshOf :: Tunnel -> SshDecl
    sshOf t = case t.tunnelEdge.edgeReach of
        ReachSsh s -> s
        ReachGcp _ -> error "the example reaches its edge over ssh"
    rsyncArgv c = case cmdspec (prepare Rsync.rsyncRun c) of
        RawCommand _ args -> args
        ShellCommand x -> [x]

-------------------------------------------------------------------------------
-- part 4: signed host documents. Layer 0 and a directory registry read in
-- process; no host runs serve here, nothing applies a spoke.

withSigningKey :: Aeson.Value -> Either String Tunnel
withSigningKey v = edit (\case Aeson.Object o -> Aeson.Object (KeyMap.insert "hosts_signing_key" v o); x -> x)

-- | The node for host @nas@, its key file, and a tunnel that signs with it, on a temporary directory.
withSignedNas :: (FilePath -> Tunnel -> Signature.PrivateKey -> IO a) -> IO a
withSignedNas body =
    withSystemTempDirectory "salmon-tunnel-signed-hosts" $ \dir -> do
        let keyPath = dir </> "signing" </> "hosts.jwk"
            t = (anchoredAt dir){tunnelHostsSigningKey = Just keyPath}
        createDirectoryIfMissing True (dir </> "signing")
        createDirectoryIfMissing True (kitPaths t "blog").kit_dir
        ByteString.writeFile (edgePublicKeyPath t) (Text.encodeUtf8 (edgeKey <> "\n"))
        ByteString.writeFile (kitPaths t "blog").kit_public_key (Text.encodeUtf8 (blogKey <> "\n"))
        key <- Signature.generateKeyPair
        Signature.writeKeyPair keyPath key
        body keyPath t key

hostNode :: Tunnel -> Extension
hostNode t = (Map.elems (Dag.dagNodes (foldOp (hostDocumentFile t "nas"))) !! 0).extension

-- | The private half's @d@ member, to look for in texts.
privateMaterial :: FilePath -> IO Text
privateMaterial keyPath = do
    v <- either fail pure . Aeson.eitherDecode =<< LByteString.readFile keyPath
    case v of
        Aeson.Object o | Just (Aeson.String d) <- KeyMap.lookup "d" o -> pure d
        _ -> assertFailure "the JWK has no d member"

signedHostTests :: [TestTree]
signedHostTests =
    [ testCase "unset, nothing renders differently: no key in the directive, the node's notes as before" $ do
        assertEqual "" Nothing example.tunnelHostsSigningKey
        let v = Text.decodeUtf8 (LByteString.toStrict (Aeson.encode (DirTurnup example (Self.SelfPath "/x"))))
        assertBool "no hosts_signing_key" (not ("hosts_signing_key" `Text.isInfixOf` v))
        assertEqual
            ""
            ["a pull-mode document with one spoke directive, for salmon-tunnel run serve --follow on the host; not signed here", keptNote]
            (hostNode (anchoredAt "/w")).notes
        assertEqual "" "host nas's spoke document at /w/hosts/nas.json" (hostNode (anchoredAt "/w")).help
    , testCase "set: parsed, round-tripped, anchored by loadTunnel; the notes name the label and the paths, the help and ref unchanged" $ do
        t <- either assertFailure pure (withSigningKey (Aeson.String "keys/hosts.jwk"))
        assertEqual "" (Just "keys/hosts.jwk") t.tunnelHostsSigningKey
        assertEqual "" [] (turnupProblems t)
        let d = DirTurnup t (Self.SelfPath "/x")
        assertEqual "" (Right d) (Aeson.eitherDecode (Aeson.encode d))
        withSystemTempDirectory "salmon-tunnel-signed-load" $ \dir -> do
            v <- either assertFailure pure (Aeson.eitherDecode exampleFile :: Either String Aeson.Value)
            let withKey = case v of
                    Aeson.Object o -> Aeson.Object (KeyMap.insert "hosts_signing_key" "keys/hosts.jwk" o)
                    x -> x
            LByteString.writeFile (dir </> "tunnel.json") (Aeson.encode withKey)
            loaded <- either assertFailure pure =<< loadTunnel (dir </> "tunnel.json")
            assertEqual "" (Just (dir </> "keys/hosts.jwk")) loaded.tunnelHostsSigningKey
        let signedAt = (anchoredAt "/w"){tunnelHostsSigningKey = Just "/w/keys/hosts.jwk"}
            dag = foldOp (hostDocumentFile signedAt "nas")
        assertEqual "" [mkRef "tunnel-host-document" ("/w/hosts/nas.json" :: FilePath)] (Map.keys (Dag.dagNodes dag))
        assertEqual "" (hostNode (anchoredAt "/w")).help (hostNode signedAt).help
        assertEqual
            ""
            [ "a pull-mode document with one spoke directive, signed for label nas with the key at /w/keys/hosts.jwk"
            , "on the host: salmon-tunnel run serve --follow REGISTRY --label nas --follow-key nas=/w/keys/hosts.jwk.pub"
            , keptNote
            ]
            (hostNode signedAt).notes
    , testCase "refused: an empty path, a key under hosts_dir (what gets published)" $ do
        let empty = withSigningKey (Aeson.String "")
        assertBool (show empty) (either (const False) (any ("hosts_signing_key is empty" `Text.isInfixOf`) . turnupProblems) empty)
        let t = (anchoredAt "/w"){tunnelHostsSigningKey = Just "/w/hosts/keys/../hosts.jwk"}
        assertBool (show (turnupProblems t)) (any ("is under hosts_dir" `Text.isInfixOf`) (turnupProblems t))
        let viaDotDot = (anchoredAt "/w"){tunnelHostsSigningKey = Just "/w/kits/../hosts/hosts.jwk"}
        assertBool (show (turnupProblems viaDotDot)) (any ("is under hosts_dir" `Text.isInfixOf`) (turnupProblems viaDotDot))
        assertEqual "out of hosts_dir through .." [] (turnupProblems (anchoredAt "/w"){tunnelHostsSigningKey = Just "/w/hosts/../hosts.jwk"})
        assertEqual "beside hosts_dir is fine" [] (turnupProblems (anchoredAt "/w"){tunnelHostsSigningKey = Just "/w/hosts-keys/hosts.jwk"})
        assertEqual "kits_dir is fine" [] (turnupProblems (anchoredAt "/w"){tunnelHostsSigningKey = Just "/w/kits/hosts.jwk"})
    , testCase "sign then verify for the peer's label: the spoke directive comes back; another label, another key, a tampered or unsigned document are refused" $ do
        key <- Signature.generateKeyPair
        other <- Signature.generateKeyPair
        h <- either (assertFailure . show) pure (hostSpecOf example edgeKey [("blog", blogKey)] "nas")
        let doc = renderHostDocument example h
            pub = Signature.publicKey key
        signed <- either (assertFailure . Text.unpack) pure =<< signHostDocument key "nas" doc
        inner <- either (assertFailure . Text.unpack) pure (verifyHostDocument pub "nas" signed)
        d <- either assertFailure pure (Aeson.eitherDecode inner :: Either String Document)
        case d.docSeeds of
            [SeedDirective v] -> assertEqual "" (Aeson.Success (DirSpoke h)) (Aeson.fromJSON v)
            _ -> assertFailure "one inline directive"
        case Aeson.eitherDecode inner :: Either String Aeson.Value of
            Right (Aeson.Object o) -> assertEqual "the label is inside" (Just (Aeson.String "nas")) (KeyMap.lookup "label" o)
            other' -> assertFailure (show other')
        let refusedWith' what = either (\why -> assertBool (Text.unpack why) (what `Text.isInfixOf` why)) (const (assertFailure ("accepted, expected " <> Text.unpack what)))
        refusedWith' "signed for label nas but was fetched for label web" (verifyHostDocument pub "web" signed)
        refusedWith' "names no configured key" (verifyHostDocument (Signature.publicKey other) "nas" signed)
        refusedWith' "unsigned document" (verifyHostDocument pub "nas" doc)
        let tampered = LByteString.fromStrict (Text.encodeUtf8 (Text.replace "203.0.113.7" "198.51.100.9" (Text.decodeUtf8 (LByteString.toStrict signed))))
        assertBool "the tampering changed something" (tampered /= signed)
        refusedWith' "does not verify" (verifyHostDocument pub "nas" tampered)
    , testCase "the node on a temporary directory: absent, then up signs; the host's directory registry and verifier apply it, and refuse it at another label" $
        withSignedNas $ \_ t key -> do
            let node = hostNode t
                path = hostDocumentPath t "nas"
                nas = either (error . Text.unpack) id (Follow.mkLabel "nas")
                web = either (error . Text.unpack) id (Follow.mkLabel "web")
                verifier = Signature.signedVerifier Signature.RefuseUnlabelled [Signature.trustsOnly nas (Signature.publicKey key)]
                registry = Follow.directoryRegistry t.tunnelHostsDir
            absent <- node.check
            assertEqual "" (Failure "absent") absent
            node.up
            assertEqual "" Success =<< node.check
            assertBool "no temporary file left" . not =<< doesFileExist (path <> ".tmp")
            fetched <- Follow.registryFetch registry nas Nothing
            bytes <- case fetched of
                Follow.Found _ _ b -> pure b
                other -> assertFailure (show other)
            inner <- either (assertFailure . Text.unpack) pure =<< verifier nas (Follow.digestOf bytes) bytes
            h <- either (assertFailure . show) pure (hostSpecOf t edgeKey [("blog", blogKey)] "nas")
            d <- either assertFailure pure (Aeson.eitherDecode inner :: Either String Document)
            assertEqual "" [SeedDirective (Aeson.toJSON (DirSpoke h))] d.docSeeds
            -- planted at another label's address: refused there
            LByteString.writeFile (t.tunnelHostsDir </> "web.json") bytes
            planted <- Follow.registryFetch registry web Nothing
            case planted of
                Follow.Found _ dg b -> do
                    r <- verifier web dg b
                    either (\why -> assertBool (Text.unpack why) ("may not speak for label web" `Text.isInfixOf` why)) (const (assertFailure "accepted at web")) r
                other -> assertFailure (show other)
            -- a second run up rewrites nothing: the check holds
            assertEqual "" Success =<< node.check
    , testCase "the node: an unsigned document on disk differs; a new key makes the old one differ; up puts it right" $
        withSignedNas $ \keyPath t _ -> do
            let unsignedNode = hostNode t{tunnelHostsSigningKey = Nothing}
                node = hostNode t
            unsignedNode.up
            assertEqual "" Success =<< unsignedNode.check
            assertEqual "" (Failure "differs") =<< node.check
            node.up
            assertEqual "" Success =<< node.check
            assertEqual "the unsigned node sees an envelope" (Failure "differs") =<< unsignedNode.check
            Signature.writeKeyPair keyPath =<< Signature.generateKeyPair
            assertEqual "signed by the old key" (Failure "differs") =<< node.check
            node.up
            assertEqual "" Success =<< node.check
    , testCase "the node: a key group or others may read, a missing key, a file that is not a JWK, each refused at check and up, with no key byte in any reason" $
        withSignedNas $ \keyPath t _ -> do
            secret <- privateMaterial keyPath
            let node = hostNode t
                noSecret why = assertBool "a key byte in the reason" (not (secret `Text.isInfixOf` why))
                failsWith what = do
                    r <- node.check
                    case r of
                        Failure why -> assertBool (Text.unpack why) (what `Text.isInfixOf` why) >> noSecret why
                        other -> assertFailure (show other)
                    thrown <- try node.up
                    case thrown of
                        Left (e :: IOError) -> assertBool (show e) (what `Text.isInfixOf` Text.pack (show e)) >> noSecret (Text.pack (show e))
                        Right () -> assertFailure "up did not throw"
            setFileMode keyPath 0o640
            failsWith "has mode 640"
            -- a JWK with its private half cut short: not a key, and no byte of it in the reason
            setFileMode keyPath 0o600
            whole <- ByteString.readFile keyPath
            ByteString.writeFile keyPath (ByteString.take (ByteString.length whole - 5) whole)
            failsWith "is not a JWK private key"
            ByteString.writeFile keyPath (Text.encodeUtf8 ("{\"d\": \"" <> secret <> "\"}"))
            failsWith "is not a JWK private key"
            mapM_ noSecret (node.help : node.notes)
            removeFile keyPath
            failsWith "does not exist"
            assertBool "nothing written" . not =<< doesFileExist (hostDocumentPath t "nas")
    , testCase "the turnup's folded graph with a signing key: the same refs and order as without" $ do
        let t = anchoredAt "/w"
            refsOf x = Map.keys (Dag.dagNodes (foldOp (turnupOp (Self.SelfPath "/usr/local/bin/salmon-tunnel") x)))
            signedT = t{tunnelHostsSigningKey = Just "/w/keys/hosts.jwk"}
            dag = foldOp (turnupOp (Self.SelfPath "/usr/local/bin/salmon-tunnel") signedT)
        assertEqual "" (refsOf t) (refsOf signedT)
        assertEqual "conflicts" 0 (length (Dag.dagConflicts dag))
        let hostDoc = mkRef "tunnel-host-document" ("/w/hosts/nas.json" :: FilePath)
            readback = mkRef "tunnel-edge-public-key" ("/w/kits/edge.pub" :: FilePath)
        assertBool "" (readback `Set.member` reachable dag hostDoc)
    ]

-------------------------------------------------------------------------------
-- part 8: ECDSA and RSA signing keys. The node and the host's verifier with
-- each kind keygen --alg makes; the keys that cannot sign what a host
-- verifies refused at check and up. Layer 0, in process.

-- | The host document's bytes on disk.
documentBytes :: Tunnel -> IO ByteString.ByteString
documentBytes t = ByteString.readFile (hostDocumentPath t "nas")

otherKeyKindTests :: [TestTree]
otherKeyKindTests =
    [ testCase "ECDSA (P-256, P-384, P-521) and RSA (2048, 4096): up signs, the check holds though a new signature would differ, the host's registry and verifier apply it, another label refuses it" $
        forM_ [Signature.KeyP256, Signature.KeyP384, Signature.KeyP521, Signature.KeyRsa2048, Signature.KeyRsa4096] $ \kind ->
            withSignedNas $ \keyPath t _ -> do
                let name = Text.unpack (Signature.keyKindName kind)
                    node = hostNode t
                    nas = either (error . Text.unpack) id (Follow.mkLabel "nas")
                    web = either (error . Text.unpack) id (Follow.mkLabel "web")
                key <- Signature.generateKeyPairOf kind
                Signature.writeKeyPair keyPath key
                assertEqual name (Failure "absent") =<< node.check
                node.up
                assertEqual name Success =<< node.check
                written <- documentBytes t
                -- signing the same document again gives other bytes: the
                -- check must compare what the host would apply, not bytes
                h <- either (assertFailure . show) pure (hostSpecOf t edgeKey [("blog", blogKey)] "nas")
                again <- either (assertFailure . Text.unpack) pure =<< signHostDocument key "nas" (renderHostDocument t h)
                assertBool (name <> ": a second signature differs") (LByteString.toStrict again /= written)
                assertEqual name Success =<< node.check
                assertEqual (name <> ": the check rewrote nothing") written =<< documentBytes t
                -- the host's side: the public file keygen writes, the loop's registry and verifier
                pub <- either (assertFailure . Text.unpack) pure =<< Signature.readPublicKeyFile (keyPath <> ".pub")
                let verifier = Signature.signedVerifier Signature.RefuseUnlabelled [Signature.trustsOnly nas pub]
                    registry = Follow.directoryRegistry t.tunnelHostsDir
                fetched <- Follow.registryFetch registry nas Nothing
                bytes <- case fetched of
                    Follow.Found _ _ b -> pure b
                    other -> assertFailure (show other)
                inner <- either (assertFailure . Text.unpack) pure =<< verifier nas (Follow.digestOf bytes) bytes
                d <- either assertFailure pure (Aeson.eitherDecode inner :: Either String Document)
                assertEqual name [SeedDirective (Aeson.toJSON (DirSpoke h))] d.docSeeds
                r <- Signature.signedVerifier Signature.RefuseUnlabelled [Signature.trustsOnly nas pub] web (Follow.digestOf bytes) bytes
                either (\why -> assertBool (Text.unpack why) ("may not speak for label web" `Text.isInfixOf` why)) (const (assertFailure (name <> ": accepted at web"))) r
                assertEqual name (Right ()) (() <$ verifyHostDocument pub "nas" again)
    , testCase "a rotation from Ed25519 to ECDSA, then to RSA: each new key makes the document differ until up signs it again" $
        withSignedNas $ \keyPath t _ -> do
            let node = hostNode t
            node.up
            assertEqual "" Success =<< node.check
            forM_ [Signature.KeyP256, Signature.KeyRsa2048] $ \kind -> do
                let name = Text.unpack (Signature.keyKindName kind)
                Signature.writeKeyPair keyPath =<< Signature.generateKeyPairOf kind
                assertEqual (name <> ": signed by the old key") (Failure "differs") =<< node.check
                node.up
                assertEqual name Success =<< node.check
    , testCase "a symmetric key and an RSA key under 2048 bits: refused at check and thrown by up, naming the path and why, no key byte, nothing written" $
        withSignedNas $ \keyPath t _ -> do
            let node = hostNode t
                b64 n w = Text.decodeUtf8 (Base64Url.encodeUnpadded (ByteString.replicate n w))
                octSecret = b64 64 0x5a
                rsaD = b64 128 0x3b
                cases =
                    [ ("{\"kty\":\"oct\",\"k\":\"" <> octSecret <> "\"}", "symmetric (oct) key", octSecret)
                    , ("{\"kty\":\"RSA\",\"n\":\"" <> b64 128 0xc5 <> "\",\"e\":\"AQAB\",\"d\":\"" <> rsaD <> "\"}", "RSA key under 2048 bits", rsaD)
                    ]
            forM_ cases $ \(body, why, secret) -> do
                ByteString.writeFile keyPath (Text.encodeUtf8 body)
                setFileMode keyPath 0o600
                let noSecret txt = assertBool "a key byte in the reason" (not (secret `Text.isInfixOf` txt))
                    expected = Text.pack keyPath <> " cannot sign host documents: "
                r <- node.check
                case r of
                    Failure reason -> do
                        assertBool (Text.unpack reason) (expected `Text.isInfixOf` reason && why `Text.isInfixOf` reason)
                        assertBool (Text.unpack reason) ("salmon-fleet keygen --alg" `Text.isInfixOf` reason)
                        noSecret reason
                    other -> assertFailure (show other)
                thrown <- try node.up
                case thrown of
                    Left (e :: IOError) -> assertBool (show e) (why `Text.isInfixOf` Text.pack (show e)) >> noSecret (Text.pack (show e))
                    Right () -> assertFailure "up did not throw"
                mapM_ noSecret (node.help : node.notes)
                assertBool "nothing written" . not =<< doesFileExist (hostDocumentPath t "nas")
    , testCase "the directive, the node's help, ref and notes are the same whatever the key's kind (only its path is named)" $ do
        let signedAt = (anchoredAt "/w"){tunnelHostsSigningKey = Just "/w/keys/hosts.jwk"}
            d = DirTurnup signedAt (Self.SelfPath "/x")
            v = Text.decodeUtf8 (LByteString.toStrict (Aeson.encode d))
        assertBool "no algorithm in the directive" (not (any (`Text.isInfixOf` v) ["ES256", "PS512", "EdDSA", "\"alg\""]))
        assertEqual "" [mkRef "tunnel-host-document" ("/w/hosts/nas.json" :: FilePath)] (Map.keys (Dag.dagNodes (foldOp (hostDocumentFile signedAt "nas"))))
    ]

-------------------------------------------------------------------------------
-- part 5: a host peer's ssh. Layer 0 here (no ssh runs); the call itself
-- runs against a throwaway sshd in "Test.TunnelSshDeliverySpec".

hostSsh :: SshDecl
hostSsh = SshDecl "nas.lan" 2222 "salmon" (Just "/w/keys/nas") (Just "/w/keys/nas.known_hosts")

-- | 'anchoredAt' with host @nas@ reachable over 'hostSsh'.
withNasSsh :: FilePath -> Tunnel
withNasSsh dir = t{tunnelPeers = [if p.peerName == "nas" then p{peerSsh = Just hostSsh} else p | p <- t.tunnelPeers]}
  where
    t = anchoredAt dir

hostCallRef :: Ref
hostCallRef = mkRef "deferred" ("salmon-tunnel host tun nas" :: Text)

hostSshTests :: [TestTree]
hostSshTests =
    [ testCase "unset, nothing changes: no ssh key on a peer, no host call in the turnup" $ do
        assertEqual "" [Nothing, Nothing] [p.peerSsh | p <- example.tunnelPeers]
        let v = Text.decodeUtf8 (LByteString.toStrict (Aeson.encode (DirTurnup example (Self.SelfPath "/x"))))
        assertEqual "one ssh key: the edge's" 1 (length (Text.breakOnAll "\"ssh\"" v) )
        let dag = foldOp (turnupOp (Self.SelfPath "/x") (anchoredAt "/w"))
        assertBool "no host call" (Map.notMember hostCallRef (Dag.dagNodes dag))
    , testCase "a host's ssh parses, round-trips, and loadTunnel anchors its paths" $ do
        let withSsh = edit (\case
                Aeson.Object o -> Aeson.Object (adjustKey (\case
                    Aeson.Array ps -> Aeson.Array (fmap (\case
                        Aeson.Object po | KeyMap.lookup "name" po == Just "nas" ->
                            Aeson.Object (KeyMap.insert "ssh" (Aeson.object ["host" Aeson..= ("nas.lan" :: Text), "user" Aeson..= ("salmon" :: Text), "identity" Aeson..= ("keys/nas" :: Text), "known_hosts" Aeson..= ("keys/nas.known_hosts" :: Text)]) po)
                        x -> x) ps)
                    x -> x) "peers" o)
                x -> x)
        t <- either assertFailure pure withSsh
        assertEqual "" (Just (SshDecl "nas.lan" 22 "salmon" (Just "keys/nas") (Just "keys/nas.known_hosts"))) (peerNamed "nas" t).peerSsh
        assertEqual "" [] (turnupProblems t)
        let d = DirTurnup t (Self.SelfPath "/x")
        assertEqual "" (Right d) (Aeson.eitherDecode (Aeson.encode d))
        withSystemTempDirectory "salmon-tunnel-host-ssh-load" $ \dir -> do
            LByteString.writeFile (dir </> "tunnel.json") (Aeson.encode t)
            loaded <- either assertFailure pure =<< loadTunnel (dir </> "tunnel.json")
            assertEqual "" (Just (dir </> "keys/nas"), Just (dir </> "keys/nas.known_hosts")) (maybe (Nothing, Nothing) (\s -> (s.sshIdentity, s.sshKnownHosts)) (peerNamed "nas" loaded).peerSsh)
    , testCase "refusals: ssh on a kit, an empty host or user, a bad port, a path with whitespace; the edge's messages are as they were" $ do
        let nas = peerNamed "nas" example
            blog = peerNamed "blog" example
        refusedWith "kit peer \"blog\" has ssh" (withPeers [nas, blog{peerSsh = Just hostSsh}])
        let bad = withPeers [nas{peerSsh = Just (SshDecl " " 0 "" (Just "/w/my keys/nas") Nothing)}, blog]
        mapM_
            (`refusedWith` bad)
            [ "host peer \"nas\"'s ssh.host is empty"
            , "host peer \"nas\"'s ssh.user is empty"
            , "host peer \"nas\"'s ssh.port 0 is not a port"
            , "host peer \"nas\"'s ssh.identity \"/w/my keys/nas\" has a comma or whitespace"
            ]
        let badEdge = example{tunnelEdge = example.tunnelEdge{edgeReach = ReachSsh (SshDecl "" 70000 "" Nothing (Just "a,b")), edgePublicAddress = Just "203.0.113.7"}}
        mapM_ (`refusedWith` badEdge) ["edge.ssh.host is empty", "edge.ssh.user is empty", "edge.ssh.port 70000 is not a port", "edge.ssh.known_hosts \"a,b\" has a comma or whitespace"]
        assertEqual "" [] (turnupProblems (withNasSsh "/w"))
    , testCase "the turnup: the host call after the edge call and the read-back, before the probes, its notes" $ do
        let dag = foldOp (turnupOp (Self.SelfPath "/usr/local/bin/salmon-tunnel") (withNasSsh "/w"))
            call = mkRef "deferred" ("salmon-tunnel edge tun" :: Text)
            readback = mkRef "tunnel-edge-public-key" ("/w/kits/edge.pub" :: FilePath)
            probes = [r | (r, a) <- Map.toList (Dag.dagNodes dag), "https://" `Text.isInfixOf` a.extension.help]
        assertEqual "conflicts" 0 (length (Dag.dagConflicts dag))
        act <- maybe (assertFailure "no host call") pure (Map.lookup hostCallRef (Dag.dagNodes dag))
        assertBool "after the edge call" (call `Set.member` reachable dag hostCallRef)
        assertBool "after the read-back" (readback `Set.member` reachable dag hostCallRef)
        assertEqual "one probe" 1 (length probes)
        mapM_ (\p -> assertBool "the probe waits for the host" (hostCallRef `Set.member` reachable dag p)) probes
        assertEqual "" "host nas's spoke directive, over ssh to salmon@nas.lan" act.extension.help
        assertEqual "" (hostCallNotes (withNasSsh "/w") (peerNamed "nas" (withNasSsh "/w")) hostSsh) act.extension.notes
        assertBool (show act.extension.notes) (any ("sudo tmp/salmon-tunnel run up" `Text.isInfixOf`) act.extension.notes)
        -- the document is still written: a host may follow it as well
        assertBool "the host document" (Map.member (mkRef "tunnel-host-document" ("/w/hosts/nas.json" :: FilePath)) (Dag.dagNodes dag))
    , testCase "the call's walk: the upload with the host's ssh options, then sudo BINARY run up|down with the spoke directive" $ do
        let h = either (error . show) id (hostSpecOf example edgeKey [("blog", blogKey)] "nas")
            dagOf base = foldOp (sshHostCall (Self.SelfPath "/usr/local/bin/salmon-tunnel") hostSsh base h)
            callsOf :: Dag.Dag Extension -> [[Text]]
            callsOf dag = [a.extension.notes | a <- Map.elems (Dag.dagNodes dag), "calls sudo " `Text.isPrefixOf` a.extension.help]
            uploads :: Dag.Dag Extension -> [Text]
            uploads dag = [a.extension.help | a <- Map.elems (Dag.dagNodes dag), "over rsync" `Text.isInfixOf` a.extension.help]
        assertEqual "" [["sudo", "tmp/salmon-tunnel", "run", "up"]] (callsOf (dagOf CLI.Up))
        assertEqual "" [["sudo", "tmp/salmon-tunnel", "run", "down"]] (callsOf (dagOf CLI.Down))
        assertEqual "one upload" 1 (length (uploads (dagOf CLI.Up)))
        assertEqual "no conflict" 0 (length (Dag.dagConflicts (dagOf CLI.Up)))
        -- rsync does not make ~/tmp: mkdir -p tmp over ssh first (found against a fresh sshd)
        let upDag = dagOf CLI.Up
            refsWhere f = [r | (r, a) <- Map.toList (Dag.dagNodes upDag), f a.extension]
        mkdir <- case refsWhere (\e -> e.notes == ["mkdir", "-p", "tmp"]) of
            [m] -> pure m
            ms -> assertFailure ("one mkdir expected: " <> show ms)
        mapM_ (\u -> assertBool "the upload waits for mkdir" (mkdir `Set.member` reachable upDag u)) (refsWhere (\e -> "over rsync" `Text.isInfixOf` e.help))
        assertEqual
            "the host's ssh options: identity, known hosts, a Port only when not 22"
            ["-i", "/w/keys/nas", "-o", "IdentitiesOnly=yes", "-o", "UserKnownHostsFile=/w/keys/nas.known_hosts", "-o", "StrictHostKeyChecking=accept-new", "-o", "Port=2222"]
            (Ssh.clientArgs (sshClientOpts hostSsh))
    , testCase "host-push: the seed, the directive round trip, the graph is the host call alone" $ do
        case parseSeed ["host-push", "--file", "t.json", "--peer", "nas"] of
            Just (SeedHostPush "t.json" "nas") -> pure ()
            _ -> assertFailure "host-push seed"
        let t = withNasSsh "/w"
            d = DirHostPush t (Self.SelfPath "/usr/local/bin/salmon-tunnel") "nas"
        assertEqual "" (Right d) (Aeson.eitherDecode (Aeson.encode d))
        let dag = foldOp (hostPushOp (Self.SelfPath "/usr/local/bin/salmon-tunnel") t "nas")
            refs = Map.keys (Dag.dagNodes dag)
        assertEqual "" (Set.fromList [hostCallRef, mkRef "salmon-tunnel-host-push" ("tun" :: Text, "nas" :: Text)]) (Set.fromList refs)
        let refusedFor x = Map.keys (Dag.dagNodes (foldOp (hostPushOp (Self.SelfPath "/x") (withNasSsh "/w") x)))
        assertEqual "a kit" [mkRef "salmon-tunnel-refused" ("tun" :: Text)] (refusedFor "blog")
        assertEqual "a host without ssh" [mkRef "salmon-tunnel-refused" ("tun" :: Text)] (Map.keys (Dag.dagNodes (foldOp (hostPushOp (Self.SelfPath "/x") (anchoredAt "/w") "nas"))))
    , testCase "host-push's config refuses a kit, a host without ssh, an unknown peer" $
        withSystemTempDirectory "salmon-tunnel-host-push-config" $ \dir -> do
            LByteString.writeFile (dir </> "plain.json") exampleFile
            let configured path p = try (gen configure (SeedHostPush path p)) :: IO (Either IOError Directive)
            mapM_
                ( \(p, needle) ->
                    configured (dir </> "plain.json") p >>= \case
                        Left e -> assertBool (show e) (needle `Text.isInfixOf` Text.pack (show e))
                        Right _ -> assertFailure ("accepted " <> Text.unpack p)
                )
                [("blog", "is a kit"), ("nas", "has no ssh"), ("nope", "no peer nope")]
    , testCase "up fails naming what is missing, before any ssh; down with nothing to build from is a no-op" $
        withSystemTempDirectory "salmon-tunnel-host-call" $ \dir -> do
            let t = withNasSsh dir
            act <- maybe (assertFailure "no host call") pure (Map.lookup hostCallRef (Dag.dagNodes (foldOp (hostPushOp (Self.SelfPath "/nonexistent/salmon-tunnel") t "nas"))))
            r <- try act.extension.up
            case r of
                Left (e :: IOError) -> assertBool (show e) ("the edge's public key is not read back yet" `Text.isInfixOf` Text.pack (show e))
                Right () -> assertFailure "up went on without edge.pub"
            createDirectoryIfMissing True (kitPaths t "blog").kit_dir
            ByteString.writeFile (edgePublicKeyPath t) (Text.encodeUtf8 (edgeKey <> "\n"))
            r2 <- try act.extension.up
            case r2 of
                Left (e :: IOError) -> assertBool (show e) ("a kit's public key is missing" `Text.isInfixOf` Text.pack (show e))
                Right () -> assertFailure "up went on without the kit's key"
            -- the teardown cannot name the host's peers: nothing is reached, no failure
            act.extension.down
    , testCase "the spoke directive's graph: the mesh host's refs, help and notes; its key's directory kept by down" $
        withSystemTempDirectory "salmon-tunnel-spoke-down" $ \dir -> do
            let h0 = either (error . show) id (hostSpecOf example edgeKey [("blog", blogKey)] "nas")
                h = h0{Mesh.host_privkey_path = dir </> "wireguard" </> "private.key"}
                shown o = [(r, a.extension.help, a.extension.notes) | (r, a) <- Map.toList (Dag.dagNodes (foldOp o))]
            assertEqual "" (shown (Mesh.hostOp silent Edge.debianBinaries.bin_mesh h)) (shown (spokeOp h))
            act <- maybe (assertFailure "no key directory node") pure (Map.lookup (mkRef "shared-directory" (dir </> "wireguard")) (Dag.dagNodes (foldOp (spokeOp h))))
            createDirectoryIfMissing True (dir </> "wireguard")
            ByteString.writeFile (dir </> "wireguard" </> "private.key") "stand-in"
            act.extension.down
            assertBool "the key is kept" =<< doesFileExist (dir </> "wireguard" </> "private.key")
    , testCase "readHostSpec gives the host document's spoke directive" $
        withSystemTempDirectory "salmon-tunnel-host-spec" $ \dir -> do
            let t = withNasSsh dir
            createDirectoryIfMissing True (kitPaths t "blog").kit_dir
            ByteString.writeFile (edgePublicKeyPath t) (Text.encodeUtf8 (edgeKey <> "\n"))
            ByteString.writeFile (kitPaths t "blog").kit_public_key (Text.encodeUtf8 (blogKey <> "\n"))
            h <- either (assertFailure . Text.unpack) pure =<< readHostSpec t "nas"
            assertEqual "" (hostSpecOf t edgeKey [("blog", blogKey)] "nas") (Right h)
    ]
