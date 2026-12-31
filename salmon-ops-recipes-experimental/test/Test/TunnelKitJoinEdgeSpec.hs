{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | The __salmon-binary kit__ ("SreBox.TunnelKitJoin", spec 7.11) against
the __real edge directive__ ("SreBox.TunnelEdge", what the turnup's edge
call builds) with __@kit-issue@__ at the other end (part 8 of the join kit
follow-ups). "Test.TunnelKitJoinLayer2Spec" and "Test.TunnelKitJoinServeSpec"
ran the kit against edges made by hand with @ip@ and @wg@; "Test.TunnelLayer2Spec"
ran the real edge with the Rust kit. This puts the two together, and the
service listens on __loopback only__.

Layer 0: for a turnup file, the edge's view of the mesh ('Edge.edgeHost' of
'edgeSpecOf') and the kernel kit's ('kitHostSpec' of the @join.json@
'joinDocOf' renders, read back by 'parseJoin') agree: each side's peer is
the other's key, the kit dials the edge's listener, the edge's allowed-ips
for the kit is the kit's address, the kit's allowed-ips hold the edge's
address, both use the same prefix, and every port the edge's nginx dials is
a tunnel port the kit forwards. With @edge.endpoint_name@ the kit follows
the name and the edge's view does not change.

Layer 2, under rootless podman, on a podman network of the test's own
(nothing binds a host port; WireGuard only in the containers' own network
namespaces):

* __the edge__: the tunnel's Layer 2 image booted with systemd, the real
  @salmon-tunnel run up@ of the real edge directive ('edgeSpecOf' on the
  turnup file), with pebble and the directory shim of "Test.TunnelLayer2Spec"
  ('startAcme') and microdns bind-mounted where the turnup's upload puts it;
* __the control machine__: @salmon-tunnel config kit-issue ... | salmon-tunnel
  run up@ in a throwaway container (@--network none@), writing the kit's
  @join.json@ and @private.key@;
* __the service__: @nginx:alpine@, its only server listening on
  @127.0.0.1:80@, created with @--sysctl net.ipv4.conf.all.route_localnet=1@;
* __the kit__: the same image on @--network container:@ the service with
  @NET_ADMIN@, @kit-issue@'s @join.json@ and @private.key@ bound read-only
  (the key under @\/etc\/wireguard\/@, for the host's AppArmor @wg@ profile),
  the real @salmon-tunnel config kit-join@ then @run up@.

The run: the edge with no spoke; @kit-issue@; the edge with the kit as its
peer; the kit's @run up@; a handshake; a client resolving @blog.DOMAIN@
through microdns gets the page over TLS (pebble's root its only trust)
through the edge's nginx, the tunnel and the kit's DNAT to loopback; the
service's port 80 is refused from the network (loopback only) and dropped
through the tunnel; a second @run up@ of the kit leaves its nft rules; the
kit's @run down@ removes its link and the page stops; its @run up@ brings it
back. No output holds the kit's private key.

Needs, else skipped loudly (reported as passing): @podman@ and @openssl@
on the PATH; the images (it never pulls and builds nothing): the edge image
(@SALMON_TEST_TUNNEL_EDGE_IMAGE@), pebble (@SALMON_TEST_PEBBLE_IMAGE@) and
@nginx:alpine@; @salmon-tunnel@ (@SALMON_TEST_TUNNEL_BIN@, else the PATH)
and @microdns@ (@SALMON_TEST_MICRODNS@, else the PATH), both built on the
host.
-}
module Test.TunnelKitJoinEdgeSpec (
    tests,

    -- * For "Test.TunnelKitJoinEdgeServeSpec"
    Env (..),
    Resource,
    acquireWith,
    release,
    turnupFile,
    blogPeer,
    kitKeyPath,
    nginxImage,
    runEdge,
    control,
    client,
    probe,
    edgeCurl,
    addressOf,
    podman,
    podmanOut,
    succeeds,
    waitForSecs,
    uniqueSuffix,
) where

import Control.Concurrent (threadDelay)
import Control.Exception (SomeException, try)
import Control.Monad (forM_, unless, void, when)
import Data.Aeson (encode)
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Lazy as LByteString
import qualified Data.ByteString.Lazy.Char8 as LBS8
import Data.Bits (complement, shiftL, (.&.))
import Data.List (isInfixOf)
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Data.Time.Clock.POSIX (getPOSIXTime)
import Data.Word (Word32)
import System.Directory (createDirectoryIfMissing, doesFileExist, findExecutable)
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
import System.Posix.Files (setFileMode)
import System.Posix.Process (getProcessID)
import System.Process (readProcessWithExitCode)
import Test.Tasty (TestTree, testGroup, withResource)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)

import SreBox.TunnelEdge (EdgeSpec (..), Spoke (..), SpokeRoute (..))
import qualified SreBox.TunnelEdge as Edge
import SreBox.TunnelKitJoin (JoinDoc (..), KitJoin (..), kitHostSpec, kitJoin, kitJoinProblems, parseJoin, renderJoin)
import SreBox.TunnelTurnup (Directive (..), Peer (..), Tunnel (..), edgeEndpoint, edgeSpecOf, joinDocOf, loadTunnel, parseTunnel, withDefaults)
import qualified SreBox.WireGuardMesh as Mesh
import Test.TunnelLayer2Spec (domain, startAcme)

edgeImage :: String
edgeImage = "localhost/salmon-tunnel-l2-edge:1"

pebbleImage :: String
pebbleImage = "ghcr.io/letsencrypt/pebble:2.10.3"

nginxImage :: String
nginxImage = "docker.io/library/nginx:alpine"

-- | Under @\/etc\/wireguard@ for the host's AppArmor @wg@ profile (see "Test.TunnelLayer2Spec").
stateDir :: String
stateDir = "/etc/wireguard/salmon-tunnel-tun"

-- | Where the turnup's upload puts microdns (feature 4c244621), from @\/root@.
uploadedMicrodns :: FilePath
uploadedMicrodns = "/root/tmp/microdns"

-- | Under @\/etc\/wireguard@ for the same profile, in the kit's container ("SreBox.TunnelKitJoin").
kitKeyPath :: FilePath
kitKeyPath = "/etc/wireguard/tunnel.key"

tests :: TestTree
tests =
    testGroup
        "TunnelKitJoinEdgeSpec: the kernel kit against the real edge directive and kit-issue"
        [ testGroup "Layer 0: the edge's view and the kernel kit's agree" (agreement <$> [Nothing, Just "edge.l2.test"])
        , withResource (acquireWith "kje" Nothing) release $ \getEnv ->
            testCase "Layer 2: the edge directive, kit-issue, the kernel kit in a loopback-only service's namespace: the page through the tunnel; down and up" $ do
                r <- getEnv
                case r of
                    Left why -> hPutStrLn stderr ("SKIPPED: " <> why <> "; this Layer 2 test needs it to run for real")
                    Right (env, _) -> endToEnd env
        ]

-------------------------------------------------------------------------------
-- Layer 0

-- | Not real keys: 32 bytes each, distinct, valid base64.
edgeKey, kitKey :: Text
edgeKey = Text.replicate 43 "A" <> "="
kitKey = Text.replicate 42 "B" <> "A="

agreement :: Maybe Text -> TestTree
agreement endpointName =
    testCase ("a kit peer, the edge " <> maybe "on its address" (("named " <>) . Text.unpack) endpointName) $ do
        t <- case withDefaults <$> parseTunnel (LBS8.pack (turnupFile "203.0.113.7" extra blogPeer)) of
            Right t -> pure t
            Left e -> assertFailure ("the turnup file: " <> e)
        blog <- case [p | p <- t.tunnelPeers, p.peerName == "blog"] of
            [p] -> pure p
            _ -> assertFailure "the turnup file has no blog peer"
        let spec = edgeSpecOf t [("blog", kitKey)]
            rendered = renderJoin (joinDocOf t blog edgeKey)
        edge <- either (assertFailure . Text.unpack . Text.unlines) pure (Edge.edgeHost spec)
        -- kit-issue's bytes, read back with the Rust kit's rules
        doc <- either (assertFailure . Text.unpack . Text.unlines) pure (parseJoin (LByteString.fromStrict (Text.encodeUtf8 rendered)))
        assertEqual "join.json renders back byte for byte" rendered (renderJoin doc)
        let k = kitJoin kitKeyPath doc
            kit = kitHostSpec k
        assertEqual "the kit directive of kit-issue's join.json has no problem" [] (kitJoinProblems k)
        -- the kit's one link is the edge
        kitLink <- case kit.host_peers of
            [l] -> pure l
            ls -> assertFailure ("the kit has one link, not " <> show (length ls))
        assertEqual "the kit's peer is the edge's key" edgeKey kitLink.link_pubkey
        let listener = maybe "" id (edgeEndpoint t)
            dialled = maybe listener (\n -> n <> ":" <> Text.pack (show spec.edge_wg_port)) endpointName
        assertEqual "the kit dials the edge's listener (its name when the file names it)" (Just dialled) kitLink.link_endpoint
        assertEqual "the kit follows the edge's name, never an address" (isJust endpointName) kitLink.link_follow_endpoint
        assertBool ("the edge's address " <> Text.unpack spec.edge_address <> " is in the kit's allowed-ips " <> show kitLink.link_allowed_ips) (any (`contains` spec.edge_address) kitLink.link_allowed_ips)
        -- the edge's link to the kit
        edgeLink <- case [l | l <- edge.host_peers, l.link_pubkey == kitKey] of
            [l] -> pure l
            _ -> assertFailure "the edge has no link with the kit's key"
        let kitAddress = Text.takeWhile (/= '/') kit.host_addr
        assertEqual "the edge's allowed-ips for the kit is the kit's address alone" [kitAddress <> "/32"] edgeLink.link_allowed_ips
        assertEqual "the edge does not dial the kit" Nothing edgeLink.link_endpoint
        assertEqual "the kit's address is the edge's spoke address" ["10.77.0.20"] [sp.spoke_address | sp <- spec.edge_spokes, sp.spoke_public_key == kitKey]
        assertEqual "both sides take the subnet's prefix" (prefixOf edge.host_addr) (prefixOf kit.host_addr)
        assertEqual "the kit's interface port is its own" 51820 kit.host_port
        -- every port the edge's nginx dials is a tunnel port the kit forwards
        let dialledPorts = [r.route_port | sp <- spec.edge_spokes, sp.spoke_public_key == kitKey, r <- sp.spoke_routes]
        assertEqual "the edge dials 8080" [8080] dialledPorts
        assertEqual "the kit forwards 8080 to the service's 80" [(8080, 80)] doc.join_ports
        -- the edge's view is the same with or without the name
        plain <- case withDefaults <$> parseTunnel (LBS8.pack (turnupFile "203.0.113.7" "" blogPeer)) of
            Right p -> pure p
            Left e -> assertFailure e
        assertEqual "edge.endpoint_name leaves the edge directive as it was" (encode (edgeSpecOf plain [("blog", kitKey)])) (encode spec)
  where
    extra = maybe "" (\n -> ", \"endpoint_name\": \"" <> Text.unpack n <> "\"") endpointName
    prefixOf a = snd <$> Mesh.parseCidr a
    contains cidr addr = case (Mesh.parseCidr cidr, Mesh.parseIpv4 addr) of
        (Just (net, n), Just a) -> a .&. maskOf n == net .&. maskOf n
        _ -> False
    maskOf :: Int -> Word32
    maskOf 0 = 0
    maskOf n = complement 0 `shiftL` (32 - n)

{- | The turnup file of the Layer 2 run: the edge reached over ssh at
EDGEIP (never dialled here: the test runs the edge directive itself), its
state under @\/etc\/wireguard@, microdns uploaded, one kit peer.
-}
turnupFile :: String -> String -> String -> String
turnupFile edgeIp edgeExtra peers =
    unlines
        [ "{"
        , "  \"name\": \"tun\","
        , "  \"domain\": \"" <> domain <> "\","
        , "  \"acme\": {\"directory\": \"https://acmeshim/\", \"email\": \"ops@" <> domain <> "\", \"renew_days\": 1},"
        , "  \"edge\": {\"ssh\": {\"host\": \"" <> edgeIp <> "\", \"user\": \"root\"}, \"state_dir\": \"" <> stateDir <> "\", \"microdns_upload\": \"microdns\", \"microdns_tcp\": true" <> edgeExtra <> "},"
        , "  \"subnet\": \"10.77.0.0/24\","
        , "  \"kits_dir\": \"kits\","
        , "  \"peers\": [" <> peers <> "]"
        , "}"
        ]

-- | The kit: the edge dials its tunnel port 8080, which it forwards to the service's 127.0.0.1:80.
blogPeer :: String
blogPeer = "{\"name\": \"blog\", \"kind\": \"kit\", \"address\": \"10.77.0.20\", \"routes\": [{\"name\": \"blog\", \"port\": 8080, \"local_port\": 80}]}"

-------------------------------------------------------------------------------
-- Layer 2 set-up

data Env = Env
    { envTunnel :: FilePath
    , envMicrodns :: FilePath
    , envImage :: String
    , envPebbleImage :: String
    , envWork :: FilePath
    , envNet :: String
    , envEdge :: String
    , envPebble :: String
    , envShim :: String
    , envSvc :: String
    , envKit :: String
    , envProbe :: String
    , envEdgeIp :: String
    }

type Resource = Either String (Env, IO ())

{- | The network, the edge booted, pebble and the shim. PREFIX names the
containers (@salmon-PREFIX-...@) and the work directory; ALIAS, when given,
is a name the edge answers to on the test network (aardvark-dns), for a
turnup file with @edge.endpoint_name@.
-}
acquireWith :: String -> Maybe String -> IO Resource
acquireWith prefix alias = do
    hasPodman <- isJust <$> findExecutable "podman"
    hasOpenssl <- isJust <$> findExecutable "openssl"
    image <- maybe edgeImage id <$> lookupEnv "SALMON_TEST_TUNNEL_EDGE_IMAGE"
    pebble <- maybe pebbleImage id <$> lookupEnv "SALMON_TEST_PEBBLE_IMAGE"
    tunnel <- binary "SALMON_TEST_TUNNEL_BIN" "salmon-tunnel"
    microdns <- binary "SALMON_TEST_MICRODNS" "microdns"
    missing <- if hasPodman then filterM' (fmap not . imageExists) [image, pebble, nginxImage] else pure []
    case (tunnel, microdns) of
        _ | not hasPodman -> pure (Left "`podman` not found on PATH")
        _ | not hasOpenssl -> pure (Left "`openssl` not found on PATH")
        _ | (img : _) <- missing -> pure (Left ("the image " <> img <> " is not present locally (this test pulls and builds nothing)"))
        (Left why, _) -> pure (Left why)
        (_, Left why) -> pure (Left why)
        (Right bin, Right dns) -> do
            suffix <- uniqueSuffix
            (code, out, err) <- readProcessWithExitCode "mktemp" ["-d", "-t", "salmon-" <> prefix <> ".XXXXXX"] ""
            unless (code == ExitSuccess) $ ioError (userError ("mktemp: " <> err))
            let work = takeWhile (/= '\n') out
                name what = "salmon-" <> prefix <> "-" <> what <> "-" <> suffix
                env = Env bin dns image pebble work (name "net") (name "edge") (name "pebble") (name "shim") (name "svc") (name "kit") (name "probe") ""
                stop = do
                    -- newest first: podman refuses to remove a container another one's network depends on
                    forM_ [env.envProbe, env.envKit, env.envSvc, env.envShim, env.envPebble, env.envEdge] $ \c -> do
                        (rc, _, _) <- readProcessWithExitCode "podman" ["rm", "-f", "-t", "1", c] ""
                        when (rc /= ExitSuccess) $ void (readProcessWithExitCode "podman" ["rm", "-f", "-t", "1", c] "")
                    void (readProcessWithExitCode "podman" ["network", "rm", "-f", env.envNet] "")
                    void (readProcessWithExitCode "rm" ["-rf", work] "")
            started <- try (setUp alias env)
            case started of
                Left (e :: SomeException) -> do
                    logs <- concat <$> mapM (\c -> (\(_, o, er) -> "\n--- " <> c <> "\n" <> o <> er) <$> readProcessWithExitCode "podman" ["logs", "--tail", "40", c] "") [env.envPebble, env.envShim, env.envEdge]
                    stop
                    ioError (userError ("setting up the kit-against-the-edge test failed: " <> show e <> logs))
                Right edgeIp -> pure (Right (env{envEdgeIp = edgeIp}, stop))
  where
    binary :: String -> String -> IO (Either String FilePath)
    binary var name = do
        fromEnv <- lookupEnv var
        found <- maybe (findExecutable name) (pure . Just) fromEnv
        case found of
            Nothing -> pure (Left ("no " <> name <> " binary (" <> var <> " or `" <> name <> "` on PATH)"))
            Just path -> do
                ok <- doesFileExist path
                pure $ if ok then Right path else Left (var <> "=" <> path <> " does not exist")
    imageExists img = succeeds ["image", "exists", img]
    filterM' p = fmap concat . mapM (\x -> (\b -> [x | b]) <$> p x)

release :: Resource -> IO ()
release (Right (_, stop)) = stop
release (Left _) = pure ()

-- | The network, the edge booted, pebble and the shim; the edge's address.
setUp :: Maybe String -> Env -> IO String
setUp alias env = do
    createDirectoryIfMissing True (env.envWork </> "work" </> "kits")
    podman ["network", "create", env.envNet]
    podman
        ( [ "run", "-d", "--name", env.envEdge, "--network", env.envNet, "--cap-add", "NET_ADMIN"]
            <> maybe [] (\a -> ["--network-alias", a]) alias
            <> [ "-v", env.envTunnel <> ":/usr/local/bin/salmon-tunnel:ro,Z"
               , "-v", env.envMicrodns <> ":" <> uploadedMicrodns <> ":ro,Z"
               , env.envImage
               ]
        )
    waitForSecs 90 "the edge's systemd" $ do
        (_, out, _) <- readProcessWithExitCode "podman" ["exec", env.envEdge, "systemctl", "is-system-running"] ""
        pure (takeWhile (/= '\n') out `elem` ["running", "degraded"])
    edgeIp <- addressOf env.envEdge
    startAcme env.envPebbleImage env.envWork env.envNet env.envEdge edgeIp env.envPebble env.envShim
    pure edgeIp

-------------------------------------------------------------------------------
-- Layer 2 run

endToEnd :: Env -> IO ()
endToEnd env = do
    let edgeIp = env.envEdgeIp
        work = env.envWork </> "work"
        kits = work </> "kits"
        blogDir = kits </> "blog"
    writeFile (work </> "tunnel-empty.json") (turnupFile edgeIp "" "")
    writeFile (work </> "tunnel-blog.json") (turnupFile edgeIp "" blogPeer)
    emptyTunnel <- loaded (work </> "tunnel-empty.json")
    blogTunnel <- loaded (work </> "tunnel-blog.json")
    t0 <- getPOSIXTime

    -- 1. the edge with no spoke: WireGuard, microdns, the wildcard from pebble, nginx
    step "edge, no spoke"
    runEdge env "edge-0" (edgeSpecOf emptyTunnel [])

    -- 2. the edge's public key read back (the turnup does it over ssh), then kit-issue
    step "kit-issue"
    edgePub <- takeWhile (/= '\n') <$> podmanOut ["exec", env.envEdge, "wg", "show", "wg-tun", "public-key"]
    writeFile (kits </> "edge.pub") (edgePub <> "\n")
    issueLog <- control env "salmon-tunnel config kit-issue --file /work/tunnel-blog.json --peer blog > /tmp/directive.json; salmon-tunnel run up < /tmp/directive.json 2>&1"
    privateKey <- ByteString.take 44 <$> ByteString.readFile (blogDir </> "private.key")
    assertEqual "private.key holds a WireGuard key" 44 (ByteString.length privateKey)
    kitPub <- Text.strip . Text.decodeUtf8 <$> ByteString.readFile (blogDir </> "public.key")
    joinBytes <- LByteString.readFile (blogDir </> "join.json")
    -- the kernel kit reads kit-issue's join.json with the Rust kit's rules, and renders it back byte for byte
    doc <- either (assertFailure . ("kit-issue's join.json is refused: " <>) . Text.unpack . Text.unlines) pure (parseJoin joinBytes)
    assertEqual "kit-issue's join.json renders back byte for byte" (Text.decodeUtf8 (LByteString.toStrict joinBytes)) (renderJoin doc)
    assertEqual "join.json dials the edge's address" (Text.pack (edgeIp <> ":51820")) doc.join_endpoint
    assertEqual "join.json carries the edge's key" (Text.pack edgePub) doc.join_edge_public_key

    -- 3. the edge with the kit as its peer
    step "edge, with the blog kit"
    runEdge env "edge-1" (edgeSpecOf blogTunnel [("blog", kitPub)])
    peers <- podmanOut ["exec", env.envEdge, "wg", "show", "wg-tun", "peers"]
    assertEqual "the kit's key is the interface's one peer" [Text.unpack kitPub] (lines peers)

    -- 4. the service, loopback only, and the kernel kit in its namespace
    step "loopback-only service and kernel kit"
    token <- ("salmon-kje-page-" <>) <$> uniqueSuffix
    let page = env.envWork </> "page"
        conf = env.envWork </> "loopback.conf"
    createDirectoryIfMissing True page
    writeFile (page </> "index.html") (token <> "\n")
    writeFile conf "server {\n  listen 127.0.0.1:80;\n  root /usr/share/nginx/html;\n}\n"
    setFileMode (page </> "index.html") 0o644
    setFileMode conf 0o644
    podman
        [ "run", "-d", "--name", env.envSvc, "--network", env.envNet
        , "--sysctl", "net.ipv4.conf.all.route_localnet=1"
        , "-v", page <> ":/usr/share/nginx/html:ro,Z"
        , "-v", conf <> ":/etc/nginx/conf.d/default.conf:ro,Z"
        , nginxImage
        ]
    podman
        [ "run", "-d", "--name", env.envKit, "--network", "container:" <> env.envSvc, "--cap-add", "NET_ADMIN"
        , "-v", env.envTunnel <> ":/usr/local/bin/salmon-tunnel:ro,Z"
        , "-v", blogDir </> "join.json" <> ":/run/tunnel/join.json:ro,Z"
        , "-v", blogDir </> "private.key" <> ":" <> kitKeyPath <> ":ro,Z"
        , "--entrypoint", "sleep", env.envImage, "infinity"
        ]
    waitForSecs 30 "nginx on the service's loopback" (succeeds ["exec", env.envKit, "curl", "-sf", "-o", "/dev/null", "http://127.0.0.1:80/"])
    listening <- podmanOut ["exec", env.envSvc, "netstat", "-ltn"]
    assertBool ("nginx listens on 127.0.0.1:80 and on no other address: " <> listening) ("127.0.0.1:80" `isInfixOf` listening && not ("0.0.0.0:80" `isInfixOf` listening) && not (":::80" `isInfixOf` listening))
    svcIp <- addressOf env.envSvc
    (direct, _) <- probe env ("curl -s -m 5 -o /dev/null http://" <> svcIp <> ":80/")
    assertEqual "the service's port 80 is refused from the network (loopback only)" (ExitFailure 7) direct

    out1 <- mustPass "up" =<< runKit env "up"
    waitForSecs 30 "a handshake between the kit and the edge" $ do
        (_, o, _) <- readProcessWithExitCode "podman" ["exec", env.envEdge, "wg", "show", "wg-tun", "latest-handshakes"] ""
        pure (case words o of [k, h] -> k == Text.unpack kitPub && h /= "0"; _ -> False)
    kitPeers <- podmanOut ["exec", env.envKit, "wg", "show", "wg-tun", "peers"]
    assertEqual "the kit's one peer is the edge's key" [edgePub] (lines kitPeers)

    -- 5. a client: resolve through microdns, fetch over TLS trusting pebble's root alone
    step "client through the edge and the kernel kit"
    chain <- (<>) <$> podmanOut ["exec", env.envEdge, "curl", "-sSf", "https://pebble:15000/roots/0"] <*> podmanOut ["exec", env.envEdge, "curl", "-sSf", "https://pebble:15000/intermediates/0"]
    writeFile (env.envWork </> "pebble-chain.pem") chain
    waitForSecs 60 "the page through the tunnel" ((token `isInfixOf`) <$> client env edgeIp "blog")
    seen <- client env edgeIp "blog"
    hPutStrLn stderr ("KJE client, through the edge and the kernel kit: " <> seen)
    assertBool ("blog." <> domain <> " resolves to the edge and serves the loopback-only service's page") (("resolved=" <> edgeIp) `isInfixOf` seen && token `isInfixOf` seen && "code=200" `isInfixOf` seen)
    (through80, _) <- edgeCurl env "80" "3"
    assertEqual "the service's own port through the tunnel is dropped (curl times out)" (ExitFailure 28) through80

    -- 6. a second pass of the kit: nothing added
    rules1 <- nftRules env
    out2 <- mustPass "up (again)" =<< runKit env "up"
    rules2 <- nftRules env
    assertEqual "the second pass left the kit's nft rules as they were" rules1 rules2
    assertBool "the second pass skipped the rules" (any (\l -> "Skip" `isInfixOf` take 4 l && "nft-rule" `isInfixOf` l) (lines out2))

    -- 7. the kit's run down: its link goes and the page with it; run up brings it back
    step "kit down, then up"
    out3 <- mustPass "down" =<< runKit env "down"
    peersDown <- podmanOut ["exec", env.envKit, "wg", "show", "wg-tun", "peers"]
    assertEqual "no peer left on the kit" "" (takeWhile (/= '\n') peersDown)
    gone <- client env edgeIp "blog"
    assertBool ("the page is not served once the kit is down: " <> gone) (not (token `isInfixOf` gone))
    out4 <- mustPass "up (after down)" =<< runKit env "up"
    waitForSecs 60 "the page through the tunnel again" ((token `isInfixOf`) <$> client env edgeIp "blog")

    -- no output held the kit's private key
    kitDirective <- podmanOut ["exec", env.envKit, "cat", "/root/d.json"]
    forM_ (zip [1 :: Int ..] [issueLog, out1, out2, out3, out4, kitDirective]) $ \(i, o) ->
        assertBool ("output " <> show i <> " holds no byte of the kit's private key") (not (ByteString.isInfixOf privateKey (Text.encodeUtf8 (Text.pack o))))
    t1 <- getPOSIXTime
    hPutStrLn stderr ("KJE the run took " <> show (round (t1 - t0) :: Int) <> " s")
  where
    step s = hPutStrLn stderr ("KJE step: " <> s)
    loaded path = loadTunnel path >>= either (\e -> assertFailure ("the turnup file " <> path <> ": " <> e)) pure
    mustPass label (code, out) = do
        unless (code == ExitSuccess) $
            assertFailure ("the kit's run " <> label <> " failed: " <> unlines [take 600 l | l <- lines out, any (`isInfixOf` l) ["Failed", "Blocked", "stderr", "error"]])
        pure out

-- | The kit's @config kit-join@ of kit-issue's @join.json@, then @run VERB@, in the kit's container.
runKit :: Env -> String -> IO (ExitCode, String)
runKit env verb = do
    (code, out, err) <-
        readProcessWithExitCode
            "podman"
            [ "exec", "-w", "/root", env.envKit, "sh", "-c"
            , "salmon-tunnel config kit-join --join /run/tunnel/join.json --key-file " <> kitKeyPath <> " --name blog > d.json && salmon-tunnel run " <> verb <> " < d.json"
            ]
            ""
    hPutStrLn stderr ("KJE kit run " <> verb <> ": exit " <> show code)
    pure (code, out <> err)

-- | @salmon-tunnel run up@ of an edge directive on the edge, from @\/root@ (where the upload's relative path resolves).
runEdge :: Env -> String -> EdgeSpec -> IO ()
runEdge env label spec = do
    let directive = LBS8.unpack (encode (DirEdge spec))
    (code, out, err) <- readProcessWithExitCode "podman" ["exec", "-i", "-w", "/root", env.envEdge, "salmon-tunnel", "run", "up"] directive
    writeFile (env.envWork </> (label <> ".log")) (out <> err)
    unless (code == ExitSuccess) $
        assertFailure $
            "the edge's run up (" <> label <> ") failed: "
                <> unlines [take 600 l | l <- lines (out <> err), any (`isInfixOf` l) ["Failed", "Blocked", "stderr", "error"]]

{- | A shell script on the control machine: a throwaway container of the edge
image (it needs @wg@), no network, the work directory at @\/work@.
-}
control :: Env -> String -> IO String
control env script =
    podmanOut
        [ "run", "--rm", "--network", "none"
        , "-v", env.envWork </> "work" <> ":/work:Z"
        , "-v", env.envTunnel <> ":/usr/local/bin/salmon-tunnel:ro,Z"
        , env.envImage
        , "sh", "-c", "set -e; " <> script
        ]

-- | A command in a fresh container on the test network: its exit code and output.
probe :: Env -> String -> IO (ExitCode, String)
probe env script = do
    (code, out, err) <- readProcessWithExitCode "podman" ["run", "--rm", "--name", env.envProbe, "--network", env.envNet, env.envImage, "sh", "-c", script] ""
    pure (code, out <> err)

-- | @curl@ from the edge to the kit's tunnel address and PORT, straight over @wg-tun@.
edgeCurl :: Env -> String -> String -> IO (ExitCode, String)
edgeCurl env port secs = do
    (code, out, _) <- readProcessWithExitCode "podman" ["exec", env.envEdge, "curl", "-s", "-o", "/dev/null", "-m", secs, "http://10.77.0.20:" <> port <> "/"] ""
    pure (code, out)

{- | One client request from a fresh container: what microdns answers for
@LABEL.DOMAIN@, and the status and body of @https:\/\/LABEL.DOMAIN\/@ sent to
the edge, trusting pebble's chain alone.
-}
client :: Env -> String -> String -> IO String
client env edgeIp label = do
    let name = label <> "." <> domain
        script =
            "echo \"resolved=$(dig +short +time=2 +tries=1 @" <> edgeIp <> " " <> name <> ")\"; "
                <> "curl -sS --max-time 10 -w '\\ncode=%{http_code}\\n' --cacert /ca.pem --resolve "
                <> name <> ":443:" <> edgeIp <> " https://" <> name <> "/ 2>&1"
    (_, out, err) <-
        readProcessWithExitCode
            "podman"
            ["run", "--rm", "--network", env.envNet, "-v", env.envWork </> "pebble-chain.pem" <> ":/ca.pem:ro,Z", env.envImage, "sh", "-c", script]
            ""
    pure (out <> err)

nftRules :: Env -> IO [String]
nftRules env = filter (not . null) . lines <$> podmanOut ["exec", env.envKit, "nft", "list", "ruleset"]

addressOf :: String -> IO String
addressOf c = do
    ip <- takeWhile (/= '\n') <$> podmanOut ["inspect", "-f", "{{range .NetworkSettings.Networks}}{{.IPAddress}}{{end}}", c]
    when (null ip) $ ioError (userError (c <> " has no address on the test network"))
    pure ip

-------------------------------------------------------------------------------
-- helpers

podman :: [String] -> IO ()
podman args = void (podmanOut args)

podmanOut :: [String] -> IO String
podmanOut args = do
    (code, out, err) <- readProcessWithExitCode "podman" args ""
    unless (code == ExitSuccess) $
        ioError (userError ("podman " <> unwords (take 4 args) <> " ... exited " <> show code <> ": " <> err))
    pure out

succeeds :: [String] -> IO Bool
succeeds args = (\(code, _, _) -> code == ExitSuccess) <$> readProcessWithExitCode "podman" args ""

waitForSecs :: Int -> String -> IO Bool -> IO ()
waitForSecs secs what check = do
    t0 <- getPOSIXTime
    let go = do
            ok <- check
            unless ok $ do
                t <- getPOSIXTime
                when (t - t0 > fromIntegral secs) $ ioError (userError (what <> " did not happen within " <> show secs <> "s"))
                threadDelay 1000000 >> go
    go

uniqueSuffix :: IO String
uniqueSuffix = do
    pid <- getProcessID
    t <- getPOSIXTime
    pure (show pid <> "-" <> show (floor (t * 1000) `mod` (100000000 :: Integer)))
