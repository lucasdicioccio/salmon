{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | The @host_follow@ unit ("SreBox.TunnelHost") with the __real edge
directive__ ("SreBox.TunnelEdge", what the turnup's edge call builds) at the
other end (part 9 of the tunnel's Layer 2 follow-ups).
"Test.TunnelHostFollowEdgeSpec" and "Test.TunnelHostFollowRegistriesSpec"
ran the unit against edges made by hand with @ip@ and @wg@ (no microdns, no
nginx route, no ACME); "Test.TunnelTurnupSshSpec" ran the real edge with a
host under @host-push@, not the unit, and saw a handshake, not a page. This
puts the unit and the real edge together and serves a __page from a service
on the host__ through the edge.

Layer 0: for one turnup file with a host peer, the edge's view of the mesh
('Edge.edgeHost' of 'edgeSpecOf') and the host's document ('hostSpecOf')
agree: each side's peer is the other's key, the host dials the edge's
listener, the edge's allowed-ips for the host is the host's @\/32@, the
host's allowed-ips hold the edge's address, both take the subnet's prefix,
and the host's input rules admit the edge on every port its nginx dials. The
host's document does not carry the host's own key, so the document published
before the host has a key is the one after; the edge directive does carry it.

Layer 2, under rootless podman, on a podman network of the test's own
(aardvark-dns on, so container names resolve; nothing binds a host port;
WireGuard only in the containers' own network namespaces):

* __the edge__: the tunnel's Layer 2 image booted with systemd, the real
  @salmon-tunnel run up@ of the real edge directive ('edgeSpecOf' on the
  turnup file), with pebble and the directory shim of "Test.TunnelLayer2Spec"
  ('startAcme') and microdns bind-mounted where the turnup's upload puts it;
* __the registry__: nginx of the same image serving a directory holding
  @nas.json@, the turnup's own host document for @nas@ (the real edge's key),
  signed for @nas@ by a key made in the test process;
* __the host__: the image booted with systemd, @NET_ADMIN@ in its own
  namespaces, @salmon-tunnel@ bind-mounted read-only, its own nginx on 8080
  serving a page with a fresh token (the @photos@ route's port).

The run: the edge with no spoke; the host's document published and the unit
installed (@config host-follow --registry http:\/\/REGISTRY\/hosts ... | run
up@): the loop applies it and makes the host's key; the host's public key
read back (the operator's step) into the turnup file, and the edge directive
of that file run: the host is the edge's one peer; a handshake; a client
resolving @photos.DOMAIN@ through microdns gets the host's page over TLS
(pebble's root its only trust) through the edge's nginx and the tunnel; the
document republished (keepalive 20) is applied under the unit and the page
stays; __the edge's own @run serve@ tends the host's peer__ (part 13): the
peer taken out at the edge by hand (@wg set ... remove@), the edge's serve
unit (installed by the edge directive) puts it back without being restarted,
and the host handshakes again with nothing sent from its side but its
keepalive, and the page comes back; the edge directive without the host (a
revoke at the edge): no peer at the edge and no page, the unit untouched; the
edge directive with the host again: the host comes back __on its keepalive
alone__ (part 13; part 9 sent data from the host to hurry it) and so does the
page; the unit's @run down@: no unit, no peer on the host,
no page; a second @run down@ succeeds. No output, edge log, journal or nginx
log holds the host's private key or the signing key's @d@.

Needs, else skipped loudly (reported as passing): @podman@ and @openssl@
on the PATH; the images (it never pulls and builds nothing): the edge image
(@SALMON_TEST_TUNNEL_EDGE_IMAGE@), pebble (@SALMON_TEST_PEBBLE_IMAGE@) and
@nginx:alpine@ (the shim); @salmon-tunnel@ (@SALMON_TEST_TUNNEL_BIN@, else
the PATH) and @microdns@ (@SALMON_TEST_MICRODNS@, else the PATH), both built
on the host.
-}
module Test.TunnelHostFollowRealEdgeSpec (tests) where

import Control.Concurrent (threadDelay)
import Control.Exception (SomeException, try)
import Control.Monad (forM_, unless, void, when)
import Data.Aeson (encode)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Bits (complement, shiftL, (.&.))
import qualified Data.ByteString.Lazy as LByteString
import qualified Data.ByteString.Lazy.Char8 as LBS8
import Data.List (isInfixOf)
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Data.Time.Clock.POSIX (getPOSIXTime)
import Data.Word (Word32)
import System.Directory (createDirectoryIfMissing, doesFileExist, findExecutable, renameFile)
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
import System.Posix.Files (setFileMode)
import System.Posix.Process (getProcessID)
import System.Process (readProcessWithExitCode)
import Test.Tasty (TestTree, testGroup, withResource)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)
import Text.Read (readMaybe)

import qualified Salmon.Actions.Follow.Signature as Signature
import SreBox.TunnelEdge (EdgeSpec (..), Spoke (..), SpokeRoute (..))
import qualified SreBox.TunnelEdge as Edge
import SreBox.TunnelTurnup (Directive (..), Tunnel, edgeEndpoint, edgeSpecOf, hostSpecOf, parseTunnel, renderHostDocument, signHostDocument, turnupProblems, withDefaults)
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

iface :: String
iface = "wg-tun"

-- | Where the host's spoke keeps its key (the spoke's state directory is the file's @edge.state_dir@).
hostKeyPath :: String
hostKeyPath = stateDir </> "wireguard" </> "private.key"

unit :: String
unit = "salmon-tunnel-host-nas.service"

-- | The edge's own @run serve@ unit, which the edge directive installs (F10).
edgeUnit :: String
edgeUnit = "salmon-tunnel-tun.service"

tests :: TestTree
tests =
    testGroup
        "TunnelHostFollowRealEdgeSpec: the host-follow unit against the real edge directive"
        [ testGroup "Layer 0: the edge's view and the host's document agree" layer0
        , withResource acquire release $ \getEnv ->
            testCase "Layer 2: the edge directive, the host-follow unit over HTTP, the host's page through the edge; the peer removed by hand and tended back by the edge's run serve; a revoke at the edge and back on keepalive alone; run down" $ do
                r <- getEnv
                case r of
                    Left why -> hPutStrLn stderr ("SKIPPED: " <> why <> "; this Layer 2 test needs it to run for real")
                    Right (env, _) -> endToEnd env
        ]

-------------------------------------------------------------------------------
-- the turnup file

{- | The turnup file of the run: the edge reached over ssh at EDGEIP (never
dialled here: the test runs the edge directive itself), its state under
@\/etc\/wireguard@, microdns uploaded, and PEERS.
-}
turnupFile :: String -> String -> LByteString.ByteString
turnupFile edgeIp peers =
    LBS8.pack . unlines $
        [ "{"
        , "  \"name\": \"tun\","
        , "  \"domain\": \"" <> domain <> "\","
        , "  \"acme\": {\"directory\": \"https://acmeshim/\", \"email\": \"ops@" <> domain <> "\", \"renew_days\": 1},"
        , "  \"edge\": {\"ssh\": {\"host\": \"" <> edgeIp <> "\", \"user\": \"root\"}, \"state_dir\": \"" <> stateDir <> "\", \"microdns_upload\": \"microdns\", \"microdns_tcp\": true},"
        , "  \"subnet\": \"10.77.0.0/24\","
        , "  \"kits_dir\": \"kits\","
        , "  \"hosts_dir\": \"hosts\","
        , "  \"peers\": [" <> peers <> "]"
        , "}"
        ]

{- | The host peer @nas@ with this public key: the edge dials its port 8080
(the @photos@ route), and its keepalive when given.
-}
nasPeer :: Text -> Maybe Int -> String
nasPeer key keepalive =
    "{\"name\": \"nas\", \"kind\": \"host\", \"address\": \"10.77.0.10\", \"public_key\": \"" <> Text.unpack key <> "\","
        <> maybe "" (\k -> " \"keepalive_seconds\": " <> show k <> ",") keepalive
        <> " \"routes\": [{\"name\": \"photos\", \"port\": 8080}]}"

tunnelOf :: String -> String -> Either String Tunnel
tunnelOf edgeIp peers = do
    t <- withDefaults <$> parseTunnel (turnupFile edgeIp peers)
    case turnupProblems t of
        [] -> Right t
        ps -> Left (Text.unpack (Text.intercalate "; " ps))

-- | The host's pull-mode document for @nas@, under this edge key.
nasDocument :: Tunnel -> Text -> Either String LByteString.ByteString
nasDocument t edgeKey = either (Left . Text.unpack . Text.unlines) (Right . renderHostDocument t) (hostSpecOf t edgeKey [] "nas")

-------------------------------------------------------------------------------
-- Layer 0

-- | Not real keys: 32 bytes each, distinct, valid base64.
edgeKey0, hostKey0, hostKey1 :: Text
edgeKey0 = Text.replicate 43 "A" <> "="
hostKey0 = Text.replicate 42 "B" <> "A="
hostKey1 = Text.replicate 42 "C" <> "A="

layer0 :: [TestTree]
layer0 =
    [ testCase "the host's document dials the edge, and the edge's view of the host is its /32 on the route's port" $ do
        t <- either assertFailure pure (tunnelOf "203.0.113.7" (nasPeer hostKey0 Nothing))
        let spec = edgeSpecOf t []
        edge <- either (assertFailure . Text.unpack . Text.unlines) pure (Edge.edgeHost spec)
        host <- either (assertFailure . Text.unpack . Text.unlines) pure (hostSpecOf t edgeKey0 [] "nas")
        -- the host's one link is the edge
        hostLink <- case host.host_peers of
            [l] -> pure l
            ls -> assertFailure ("the host has one link, not " <> show (length ls))
        assertEqual "the host's peer is the edge's key" edgeKey0 hostLink.link_pubkey
        assertEqual "the host dials the edge's listener" (edgeEndpoint t) hostLink.link_endpoint
        assertEqual "the host dials an address, so follows nothing" False hostLink.link_follow_endpoint
        assertEqual "the host keeps the link alive (the file's default)" (Just 25) hostLink.link_keepalive
        assertBool ("the edge's address " <> Text.unpack spec.edge_address <> " is in the host's allowed-ips " <> show hostLink.link_allowed_ips) (any (`contains` spec.edge_address) hostLink.link_allowed_ips)
        assertEqual "the host's address" "10.77.0.10/24" host.host_addr
        -- the edge's link to the host
        edgeLink <- case [l | l <- edge.host_peers, l.link_pubkey == hostKey0] of
            [l] -> pure l
            _ -> assertFailure "the edge has no link with the host's key"
        assertEqual "the edge's allowed-ips for the host is the host's address alone" ["10.77.0.10/32"] edgeLink.link_allowed_ips
        assertEqual "the edge does not dial the host" Nothing edgeLink.link_endpoint
        assertEqual "both sides take the subnet's prefix" (prefixOf edge.host_addr) (prefixOf host.host_addr)
        -- every port the edge's nginx dials is admitted on the host, from the edge alone
        let dialled = [r.route_port | sp <- spec.edge_spokes, sp.spoke_public_key == hostKey0, r <- sp.spoke_routes]
        assertEqual "the edge dials 8080" [8080] dialled
        assertEqual
            "the host admits the edge's address on 8080 and nothing else"
            [["iifname", "\"wg-tun\"", "ip", "saddr", spec.edge_address, "tcp", "dport", "8080", "accept"]]
            (Mesh.rule_words <$> host.host_input_rules)
    , testCase "the host's document does not carry the host's own key; the edge directive does" $ do
        t0 <- either assertFailure pure (tunnelOf "203.0.113.7" (nasPeer hostKey0 Nothing))
        t1 <- either assertFailure pure (tunnelOf "203.0.113.7" (nasPeer hostKey1 Nothing))
        d0 <- either assertFailure pure (nasDocument t0 edgeKey0)
        d1 <- either assertFailure pure (nasDocument t1 edgeKey0)
        assertEqual "the document is the same whichever key the file declares for the host" d0 d1
        assertBool "and holds neither key" (not (any (`Text.isInfixOf` Text.decodeUtf8 (LByteString.toStrict d0)) [hostKey0, hostKey1]))
        assertEqual "the edge's spoke carries the file's key" [hostKey1] [sp.spoke_public_key | sp <- (edgeSpecOf t1 []).edge_spokes]
        assertBool "so the two edge directives differ" (encode (edgeSpecOf t0 []) /= encode (edgeSpecOf t1 []))
        k <- either assertFailure pure (tunnelOf "203.0.113.7" (nasPeer hostKey0 (Just 20)))
        dk <- either assertFailure pure (nasDocument k edgeKey0)
        assertBool "the keepalive the Layer 2 run changes changes the document" (dk /= d0)
    ]
  where
    prefixOf a = snd <$> Mesh.parseCidr a
    contains cidr addr = case (Mesh.parseCidr cidr, Mesh.parseIpv4 addr) of
        (Just (net, n), Just a) -> a .&. maskOf n == net .&. maskOf n
        _ -> False
    maskOf :: Int -> Word32
    maskOf 0 = 0
    maskOf n = complement 0 `shiftL` (32 - n)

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
    , envRegistry :: String
    , envHost :: String
    , envProbe :: String
    , envEdgeIp :: String
    }

type Resource = Either String (Env, IO ())

acquire :: IO Resource
acquire = do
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
            (code, out, err) <- readProcessWithExitCode "mktemp" ["-d", "-t", "salmon-hfr.XXXXXX"] ""
            unless (code == ExitSuccess) $ ioError (userError ("mktemp: " <> err))
            let work = takeWhile (/= '\n') out
                name what = "salmon-hfr-" <> what <> "-" <> suffix
                env = Env bin dns image pebble work (name "net") (name "edge") (name "pebble") (name "shim") (name "registry") (name "host") (name "probe") ""
                stop = do
                    forM_ [env.envProbe, env.envHost, env.envRegistry, env.envShim, env.envPebble, env.envEdge] $ \c -> do
                        (rc, _, _) <- readProcessWithExitCode "podman" ["rm", "-f", "-t", "1", c] ""
                        when (rc /= ExitSuccess) $ void (readProcessWithExitCode "podman" ["rm", "-f", "-t", "1", c] "")
                    void (readProcessWithExitCode "podman" ["network", "rm", "-f", env.envNet] "")
                    void (readProcessWithExitCode "rm" ["-rf", work] "")
            started <- try (setUp env)
            case started of
                Left (e :: SomeException) -> do
                    logs <- concat <$> mapM (\c -> (\(_, o, er) -> "\n--- " <> c <> "\n" <> o <> er) <$> readProcessWithExitCode "podman" ["logs", "--tail", "40", c] "") [env.envPebble, env.envShim, env.envEdge]
                    stop
                    ioError (userError ("setting up the host-follow-against-the-edge test failed: " <> show e <> logs))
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

{- | The network, the edge booted, pebble and the shim, the registry (an
empty directory until the run publishes), and the host booted with its
page on 8080; the edge's address.
-}
setUp :: Env -> IO String
setUp env = do
    let hosts = env.envWork </> "hosts"
        page = env.envWork </> "page"
    createDirectoryIfMissing True hosts
    createDirectoryIfMissing True page
    podman ["network", "create", env.envNet]
    podman
        [ "run", "-d", "--name", env.envEdge, "--network", env.envNet, "--cap-add", "NET_ADMIN"
        , "-v", env.envTunnel <> ":/usr/local/bin/salmon-tunnel:ro,Z"
        , "-v", env.envMicrodns <> ":" <> uploadedMicrodns <> ":ro,Z"
        , env.envImage
        ]
    waitSystemd env.envEdge
    edgeIp <- addressOf env.envEdge
    startAcme env.envPebbleImage env.envWork env.envNet env.envEdge edgeIp env.envPebble env.envShim
    -- the registry
    key <- Signature.generateKeyPair
    Signature.writeKeyPair (env.envWork </> "signing") key
    setFileMode hosts 0o755
    podman
        [ "run", "-d", "--name", env.envRegistry, "--network", env.envNet
        , "-v", hosts <> ":/var/www/html/hosts:ro,Z"
        , "--entrypoint", "nginx", env.envImage, "-g", "daemon off;"
        ]
    waitForSecs 30 "the registry answering" $ do
        (_, out, _) <- readProcessWithExitCode "podman" ["exec", env.envRegistry, "curl", "-s", "-o", "/dev/null", "-w", "%{http_code}", "http://127.0.0.1/hosts/nas.json"] ""
        pure (out == "404")
    -- the host, its page served on the route's port by its own nginx
    token <- ("salmon-hfr-page-" <>) <$> uniqueSuffix
    writeFile (page </> "index.html") (token <> "\n")
    writeFile (env.envWork </> "photos.conf") "server {\n  listen 8080;\n  root /srv/photos;\n}\n"
    setFileMode page 0o755
    setFileMode (page </> "index.html") 0o644
    setFileMode (env.envWork </> "photos.conf") 0o644
    podman
        [ "run", "-d", "--name", env.envHost, "--network", env.envNet, "--cap-add", "NET_ADMIN"
        , "-v", env.envTunnel <> ":/usr/local/bin/salmon-tunnel:ro,Z"
        , "-v", env.envWork </> "signing.pub" <> ":/srv/hosts.pub:ro,Z"
        , "-v", page <> ":/srv/photos:ro,Z"
        , "-v", env.envWork </> "photos.conf" <> ":/etc/nginx/conf.d/photos.conf:ro,Z"
        , env.envImage
        ]
    waitSystemd env.envHost
    podman ["exec", env.envHost, "systemctl", "restart", "nginx"]
    waitForSecs 30 "the host's page on 8080" (succeeds ["exec", env.envHost, "curl", "-sf", "-o", "/dev/null", "http://127.0.0.1:8080/"])
    pure edgeIp

waitSystemd :: String -> IO ()
waitSystemd c =
    waitForSecs 90 (c <> "'s systemd") $ do
        (_, out, _) <- readProcessWithExitCode "podman" ["exec", c, "systemctl", "is-system-running"] ""
        pure (trim out `elem` ["running", "degraded"])

-------------------------------------------------------------------------------
-- Layer 2 run

endToEnd :: Env -> IO ()
endToEnd env = do
    let edgeIp = env.envEdgeIp
        registry = "http://" <> env.envRegistry <> "/hosts"
        tunnel peers = either (assertFailure . ("the turnup file: " <>)) pure (tunnelOf edgeIp peers)
    token <- trim <$> readFile (env.envWork </> "page" </> "index.html")
    emptyTunnel <- tunnel ""
    t0 <- getPOSIXTime

    -- 1. the edge with no spoke: WireGuard, microdns, the wildcard from pebble, nginx
    step "edge, no spoke"
    edge0 <- runEdge env "edge-0" (edgeSpecOf emptyTunnel [])
    edgePub <- trim <$> podmanOut ["exec", env.envEdge, "wg", "show", iface, "public-key"]

    -- 2. the host's document, before anyone knows the host's key (the file declares a placeholder)
    step "publish nas.json, install the unit"
    placeholder <- tunnel (nasPeer hostKey0 Nothing)
    doc0 <- either assertFailure pure (nasDocument placeholder (Text.pack edgePub))
    publish env doc0
    let hostRun verb = do
            (code, out, err) <-
                readProcessWithExitCode
                    "podman"
                    [ "exec", env.envHost, "sh", "-c"
                    , "salmon-tunnel config host-follow --peer nas --registry " <> registry <> " --follow-key /srv/hosts.pub --follow-base 5 | salmon-tunnel run " <> verb
                    ]
                    ""
            hPutStrLn stderr ("HFR host run " <> verb <> ": exit " <> show code)
            pure (code, out <> err)
        onHost args = podmanOut (["exec", env.envHost] <> args)
        property p = trim <$> onHost ["systemctl", "show", "-P", p, unit]
        wgOn c what = do
            (code, out, _) <- readProcessWithExitCode "podman" ["exec", c, "wg", "show", iface, what] ""
            pure (if code == ExitSuccess then lines out else [])
        hostKeepalive = concat . concatMap (\l -> [k | [p, k] <- [words l], p == edgePub]) <$> wgOn env.envHost "persistent-keepalive"
        journal = onHost ["journalctl", "-u", unit, "--no-pager", "-o", "cat"]
        applied = length . filter ("1 seed(s) up" `isInfixOf`) . lines <$> journal
        -- what TCP the host and the edge hold over the tunnel (a diagnostic: what could make the host send data)
        tunnelSockets what = forM_ [("host", env.envHost), ("edge", env.envEdge)] $ \(who, c) -> do
            (_, out, _) <- readProcessWithExitCode "podman" ["exec", c, "ss", "-tanH"] ""
            hPutStrLn stderr ("HFR " <> who <> "'s TCP over the tunnel " <> what <> ": " <> show [unwords (words l) | l <- lines out, "10.77.0." `isInfixOf` l])
        edgeProperty p = trim <$> podmanOut ["exec", env.envEdge, "systemctl", "show", "-P", p, edgeUnit]
        edgeApplied = length . filter (iface `isInfixOf`) . lines <$> podmanOut ["exec", env.envEdge, "journalctl", "-u", edgeUnit, "--no-pager", "-o", "cat"]
    r1 <- hostRun "up"
    expectOk "the host's run up" r1
    assertEqual "the unit is active" "active" =<< property "ActiveState"
    waitForSecs 60 "the unit's loop applying the document fetched over HTTP" ((== [edgePub]) <$> wgOn env.envHost "peers")
    endpoints <- wgOn env.envHost "endpoints"
    assertEqual "the host dials the edge's listener" [edgePub <> "\t" <> edgeIp <> ":51820"] endpoints
    hostPub <- Text.pack . trim <$> onHost ["wg", "show", iface, "public-key"]

    -- 3. the operator writes the host's public key into the file; the edge directive of that file
    step "edge, with nas"
    withNas <- tunnel (nasPeer hostPub Nothing)
    doc1 <- either assertFailure pure (nasDocument withNas (Text.pack edgePub))
    assertEqual "the host's document of the file with its real key is the one already published" doc0 doc1
    edge1 <- runEdge env "edge-1" (edgeSpecOf withNas [])
    assertEqual "the host's key is the edge's one peer" [Text.unpack hostPub] =<< wgOn env.envEdge "peers"
    waitForSecs 60 "a handshake from the host with the edge" (handshook env (Text.unpack hostPub))

    -- 4. a client: resolve through microdns, fetch over TLS trusting pebble's root alone
    step "client through the edge to the host's page"
    chain <- (<>) <$> podmanOut ["exec", env.envEdge, "curl", "-sSf", "https://pebble:15000/roots/0"] <*> podmanOut ["exec", env.envEdge, "curl", "-sSf", "https://pebble:15000/intermediates/0"]
    writeFile (env.envWork </> "pebble-chain.pem") chain
    waitForSecs 60 "the host's page through the edge" ((token `isInfixOf`) <$> client env "photos")
    seen <- client env "photos"
    hPutStrLn stderr ("HFR client, through the edge and the tunnel to the host: " <> seen)
    assertBool ("photos." <> domain <> " resolves to the edge and serves the host's page: " <> seen) (("resolved=" <> edgeIp) `isInfixOf` seen && token `isInfixOf` seen && "code=200" `isInfixOf` seen)

    -- 5. the document republished: applied under the unit, the page stays
    step "republish (keepalive 20)"
    applied1 <- applied
    withNas20 <- tunnel (nasPeer hostPub (Just 20))
    doc2 <- either assertFailure pure (nasDocument withNas20 (Text.pack edgePub))
    publish env doc2
    waitForSecs 60 "the unit's loop applying the changed document" ((== "20") <$> hostKeepalive)
    applied2 <- applied
    assertBool ("a second application in the unit's journal: " <> show (applied1, applied2)) (applied2 > applied1)
    assertEqual "the edge directive is the same for the new keepalive" (encode (edgeSpecOf withNas [])) (encode (edgeSpecOf withNas20 []))
    stays <- client env "photos"
    assertBool ("the page is still served: " <> stays) (token `isInfixOf` stays)

    -- 5b. the edge's own loop tends the host's peer: taken out by hand, put back by run serve (part 13)
    step "the host's peer removed by hand at the edge (the edge's run serve tends it)"
    assertEqual "the edge's serve unit is active" "active" =<< edgeProperty "ActiveState"
    edgeInvocation <- edgeProperty "InvocationID"
    edgeApplied0 <- edgeApplied
    podman ["exec", env.envEdge, "wg", "set", iface, "peer", Text.unpack hostPub, "remove"]
    tRemoved <- getPOSIXTime
    gone <- wgOn env.envEdge "peers"
    hPutStrLn stderr ("HFR the edge's peers right after the removal: " <> show gone)
    waitForSecs 180 "the edge's run serve putting the host's peer back" ((== [Text.unpack hostPub]) <$> wgOn env.envEdge "peers")
    tRestored <- getPOSIXTime
    hPutStrLn stderr ("HFR the edge's loop put the host's peer back " <> show (round (tRestored - tRemoved) :: Int) <> " s after it was removed by hand")
    allowed <- wgOn env.envEdge "allowed-ips"
    assertEqual "the restored peer has the host's /32" [Text.unpack hostPub <> "\t10.77.0.10/32"] allowed
    assertEqual "the edge's serve unit was not restarted (the loop tended the peer)" edgeInvocation =<< edgeProperty "InvocationID"
    edgeApplied1 <- edgeApplied
    hPutStrLn stderr ("HFR the edge's serve journal: " <> show (edgeApplied1 - edgeApplied0) <> " new line(s) naming " <> iface)
    tunnelSockets "after the loop put the peer back"
    -- the test sends nothing from the host's side (no poke): the host's keepalive (20 s) and whatever its kernel sends
    waitForSecs 300 "the host handshaking with the restored peer, keepalive only" (handshook env (Text.unpack hostPub))
    tShook <- getPOSIXTime
    hPutStrLn stderr ("HFR the host handshook with the restored peer " <> show (round (tShook - tRestored) :: Int) <> " s after the loop put it back (keepalive only)")
    waitForSecs 60 "the host's page through the edge after the loop restored the peer" ((token `isInfixOf`) <$> client env "photos")

    -- 6. a revoke at the edge: the edge directive without the host
    step "edge, without nas (revoke)"
    edge2 <- runEdge env "edge-2" (edgeSpecOf emptyTunnel [])
    tRevoked <- getPOSIXTime
    assertEqual "no peer left at the edge" [] =<< wgOn env.envEdge "peers"
    revoked <- client env "photos"
    assertBool ("the page is not served once the edge drops the host: " <> revoked) (not (token `isInfixOf` revoked))
    assertEqual "the unit is untouched" "active" =<< property "ActiveState"
    assertEqual "the host still has the edge as its peer (its document is the host's)" [edgePub] =<< wgOn env.envHost "peers"

    -- 7. the host admitted again: with nothing sent from the host's side but its keepalive, it comes back, and the page with it (part 13)
    step "edge, with nas again"
    edge3 <- runEdge env "edge-3" (edgeSpecOf withNas20 [])
    assertEqual "the host's key is the edge's peer again" [Text.unpack hostPub] =<< wgOn env.envEdge "peers"
    tBack0 <- getPOSIXTime
    tunnelSockets "after the re-admission"
    waitForSecs 300 "the host handshaking with the edge again, keepalive only" (handshook env (Text.unpack hostPub))
    tBack1 <- getPOSIXTime
    hPutStrLn stderr ("HFR the host handshook again " <> show (round (tBack1 - tBack0) :: Int) <> " s after the edge re-admitted it (keepalive only, " <> show (round (tBack0 - tRevoked) :: Int) <> " s after the revoke)")
    waitForSecs 60 "the host's page through the edge again" ((token `isInfixOf`) <$> client env "photos")

    -- 8. the unit's run down: no unit, no peer on the host, no page; a second run down succeeds
    step "host run down"
    r2 <- hostRun "down"
    expectOk "the host's run down" r2
    assertEqual "the unit is gone" "not-found" =<< property "LoadState"
    assertEqual "no peer left on the host" [] =<< wgOn env.envHost "peers"
    down <- client env "photos"
    assertBool ("the page is not served once the host is down: " <> down) (not (token `isInfixOf` down))
    r3 <- hostRun "down"
    expectOk "the host's second run down" r3

    -- no secret anywhere it could have been printed
    hostKey <- trim <$> onHost ["cat", hostKeyPath]
    assertEqual "the host's key is a WireGuard key" 44 (length hostKey)
    hostJournal <- onHost ["journalctl", "--no-pager", "-o", "cat"]
    edgeJournal <- podmanOut ["exec", env.envEdge, "journalctl", "--no-pager", "-o", "cat"]
    access <- podmanOut ["exec", env.envRegistry, "cat", "/var/log/nginx/access.log"]
    let outputs = [snd r1, snd r2, snd r3, edge0, edge1, edge2, edge3, hostJournal, edgeJournal, access]
    forM_ (zip [1 :: Int ..] outputs) $ \(i, o) ->
        assertBool ("output " <> show i <> " holds the host's private key") (not (hostKey `isInfixOf` o))
    private <- LByteString.readFile (env.envWork </> "signing")
    case Aeson.decode private of
        Just (Aeson.Object o) | Just (Aeson.String d) <- KeyMap.lookup "d" o ->
            forM_ (zip [1 :: Int ..] outputs) $ \(i, out) ->
                assertBool ("output " <> show i <> " holds the signing key") (not (Text.unpack d `isInfixOf` out))
        _ -> assertFailure "the signing key has no d member"
    t1 <- getPOSIXTime
    hPutStrLn stderr ("HFR the run took " <> show (round (t1 - t0) :: Int) <> " s")
  where
    step s = hPutStrLn stderr ("HFR step: " <> s)
    expectOk label (code, o) =
        unless (code == ExitSuccess) $
            assertFailure (label <> " failed: " <> unlines [take 600 l | l <- lines o, any (`isInfixOf` l) ["Failed", "Blocked", "stderr", "rror", "denied", "refused"]])

{- | Sign the document for @nas@ and write it into the registry's directory,
through a rename so nginx never serves half of it.
-}
publish :: Env -> LByteString.ByteString -> IO ()
publish env doc = do
    key <- either (ioError . userError . Text.unpack) pure =<< Signature.readPrivateKeyFile (env.envWork </> "signing")
    signed <- either (ioError . userError . Text.unpack) pure =<< signHostDocument key "nas" doc
    let hosts = env.envWork </> "hosts"
    LByteString.writeFile (hosts </> ".nas.json.new") signed
    setFileMode (hosts </> ".nas.json.new") 0o644
    renameFile (hosts </> ".nas.json.new") (hosts </> "nas.json")

-- | @salmon-tunnel run up@ of an edge directive on the edge, from @\/root@ (where the upload's relative path resolves); its output.
runEdge :: Env -> String -> EdgeSpec -> IO String
runEdge env label spec = do
    let directive = LBS8.unpack (encode (DirEdge spec))
    (code, out, err) <- readProcessWithExitCode "podman" ["exec", "-i", "-w", "/root", env.envEdge, "salmon-tunnel", "run", "up"] directive
    writeFile (env.envWork </> (label <> ".log")) (out <> err)
    hPutStrLn stderr ("HFR edge run up (" <> label <> "): exit " <> show code)
    unless (code == ExitSuccess) $
        assertFailure $
            "the edge's run up (" <> label <> ") failed: "
                <> unlines [take 600 l | l <- lines (out <> err), any (`isInfixOf` l) ["Failed", "Blocked", "stderr", "error"]]
    pure (out <> err)

-- | Did the edge hear a handshake from this key?
handshook :: Env -> String -> IO Bool
handshook env key = do
    (_, out, _) <- readProcessWithExitCode "podman" ["exec", env.envEdge, "wg", "show", iface, "latest-handshakes"] ""
    pure (or [maybe False (> (0 :: Int)) (readMaybe h) | [k, h] <- words <$> lines out, k == key])

{- | One client request from a fresh container: what microdns answers for
@LABEL.DOMAIN@, and the status and body of @https:\/\/LABEL.DOMAIN\/@ sent to
the edge, trusting pebble's chain alone.
-}
client :: Env -> String -> IO String
client env label = do
    let edgeIp = env.envEdgeIp
        name = label <> "." <> domain
        script =
            "echo \"resolved=$(dig +short +time=2 +tries=1 @" <> edgeIp <> " " <> name <> ")\"; "
                <> "curl -sS --max-time 10 -w '\\ncode=%{http_code}\\n' --cacert /ca.pem --resolve "
                <> name <> ":443:" <> edgeIp <> " https://" <> name <> "/ 2>&1"
    (_, out, err) <-
        readProcessWithExitCode
            "podman"
            ["run", "--rm", "--name", env.envProbe, "--network", env.envNet, "-v", env.envWork </> "pebble-chain.pem" <> ":/ca.pem:ro,Z", env.envImage, "sh", "-c", script]
            ""
    pure (out <> err)

addressOf :: String -> IO String
addressOf c = do
    ip <- trim <$> podmanOut ["inspect", "-f", "{{range .NetworkSettings.Networks}}{{.IPAddress}}{{end}}", c]
    when (null ip) $ ioError (userError (c <> " has no address on the test network"))
    pure ip

-------------------------------------------------------------------------------
-- helpers

trim :: String -> String
trim = takeWhile (`notElem` ("\n\r" :: String))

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
