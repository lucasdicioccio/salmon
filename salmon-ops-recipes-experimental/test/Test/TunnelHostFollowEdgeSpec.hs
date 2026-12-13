{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | The @host_follow@ unit ("SreBox.TunnelHost") __with an edge at the
other end__, an __HTTP registry__ and __@edge.endpoint_name@__ (part 7 of
the tunnel's Layer 2 follow-ups). "Test.TunnelHostFollowSpec" ran the unit
alone (@--network none@, a directory registry, the edge a literal address
nothing answered on); this runs what a real host does once installed.

Layer 0: @config host-follow@ leaves a URL registry as given (only a
directory is made absolute) and the unit's @ExecStart=@ carries it
verbatim; the turnup's host document of a file with @endpoint_name@ dials
the name and follows it.

Layer 2, under rootless podman, on a podman network of the test's own
(aardvark-dns on, so container names and aliases resolve; no host port):

* __edges A and B__: containers of the tunnel's image started with
  @sleep@, one WireGuard key between them (the edge before and after a
  move), @wg-tun@ at @10.77.0.1\/24@ on 51820, set up by hand as in
  "Test.TunnelHostSpokeSpec". A carries the network alias
  @edge.l2.test@, the file's @edge.endpoint_name@.
* __the registry__: nginx of the same image serving a directory holding
  @nas.json@, the turnup's own host document for @nas@ (with the real
  edge key and @endpoint_name@), signed for @nas@ by a key made in the
  test process, at @http:\/\/REGISTRY\/hosts@.
* __the host__: the image booted with systemd as init, @NET_ADMIN@ in its
  own namespaces, @salmon-tunnel@ bind-mounted read-only.

The run, through @salmon-tunnel config host-follow --registry
http:\/\/REGISTRY\/hosts ... | salmon-tunnel run up|down@ in the host:

1. @run up@ starts the unit; the loop fetches the document over HTTP and
   applies it; WireGuard resolved @edge.l2.test@ to A; the edge is given
   the host's public key (read from @wg show@, never the private one) and
   the host's own keepalive brings a __handshake with A__, with traffic;
2. the document changes in the registry (the host's keepalive 25 to 20):
   the loop applies it, from nginx's @200@, after @304@s for the unchanged
   rounds (the HTTP registry's @If-None-Match@);
3. __A goes away__ (disconnected from the network) and the alias moves to
   B: with nothing typed, the unit's loop moves the endpoint to B once the
   session is stale ('WG.followEndpoint') and the host __handshakes with B__;
4. @run down@: the unit goes and the spoke is walked down from the cache: no
   peer left; a second @run down@ succeeds.

No output and no journal line holds the host's private key or the signing
key's @d@.

Needs, else skipped loudly (reported as passing): @podman@, the image
(@SALMON_TEST_TUNNEL_EDGE_IMAGE@), and @salmon-tunnel@
(@SALMON_TEST_TUNNEL_BIN@, else the PATH). It pulls nothing and builds
nothing.
-}
module Test.TunnelHostFollowEdgeSpec (tests) where

import Control.Concurrent (threadDelay)
import Control.Exception (SomeException, try)
import Control.Monad (forM_, unless, void, when)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString.Lazy as LByteString
import Data.List (isInfixOf)
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Data.Time.Clock.POSIX (getPOSIXTime)
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, doesFileExist, findExecutable, getTemporaryDirectory, removeDirectoryRecursive, renameFile)
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
import System.IO.Temp (createTempDirectory)
import System.Posix.Process (getProcessID)
import System.Process (readProcessWithExitCode)
import Test.Tasty (TestTree, testGroup, withResource)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)
import Text.Read (readMaybe)

import qualified Salmon.Actions.Follow.Signature as Signature
import qualified Salmon.Builtin.Nodes.Systemd as Systemd
import Salmon.Op.Configure (Configure (..))
import qualified SreBox.TunnelHost as Host
import SreBox.TunnelTurnup
import qualified SreBox.WireGuardMesh as Mesh

tests :: TestTree
tests =
    testGroup
        "TunnelHostFollowEdgeSpec: the host-follow unit with an edge, an HTTP registry and endpoint_name"
        [ testGroup "Layer 0" layer0
        , layer2
        ]

-------------------------------------------------------------------------------
-- the tunnel file

edgeName :: Text
edgeName = "edge.l2.test"

placeholderKey :: Text
placeholderKey = "bmFzLXB1YmxpYy1rZXktbm90LXJlYWQtaGVyZS0wMDA="

{- | A turnup file with one host peer, @nas@, and @edge.endpoint_name@; the
state directory under @\/etc\/wireguard@ (AppArmor's @wg@ profile). The
host's public key in the file is a placeholder: the host's own document
never carries it (the host makes its key; the edge is told by hand here).
-}
tunnelFile :: Maybe Int -> LByteString.ByteString
tunnelFile keepalive =
    LByteString.fromStrict . Text.encodeUtf8 . Text.unlines $
        [ "{"
        , "  \"name\": \"tun\","
        , "  \"domain\": \"tun.example.test\","
        , "  \"acme\": {\"email\": \"ops@example.test\"},"
        , "  \"edge\": {\"ssh\": {\"host\": \"192.0.2.1\", \"user\": \"root\"}, \"state_dir\": \"/etc/wireguard/salmon-tunnel-tun\", \"endpoint_name\": \"" <> edgeName <> "\"},"
        , "  \"kits_dir\": \"kits\","
        , "  \"hosts_dir\": \"hosts\","
        , "  \"peers\": ["
        , "    {\"name\": \"nas\", \"kind\": \"host\", \"address\": \"10.77.0.10\", \"public_key\": \"" <> placeholderKey <> "\","
        , maybe "" (\k -> "     \"keepalive_seconds\": " <> Text.pack (show k) <> ",") keepalive
        , "     \"routes\": [{\"name\": \"photos\", \"port\": 8080}]}"
        , "  ]"
        , "}"
        ]

tunnelOf :: Maybe Int -> Tunnel
tunnelOf k = either error withDefaults (parseTunnel (tunnelFile k))

nasSpecOf :: Maybe Int -> Text -> Mesh.HostSpec
nasSpecOf k edgeKey = either (error . show) id (hostSpecOf (tunnelOf k) edgeKey [] "nas")

-------------------------------------------------------------------------------
-- Layer 0

layer0 :: [TestTree]
layer0 =
    [ testCase "config host-follow keeps a URL registry as given, and the unit's ExecStart= carries it" $ do
        let url = "http://salmon-registry.example.test/hosts"
        d <- runConfigure configure (SeedHostFollow "nas" url Nothing (Just 5) Nothing)
        h <- case d of
            DirHostFollow h -> pure h
            _ -> assertFailure "not a host_follow directive"
        assertEqual "the registry, verbatim" url h.follow_registry
        assertEqual "no problem with it" [] (Host.hostFollowProblems h)
        let rendered = Systemd.render_config (Host.hostServeUnitConfig h)
            execs = [l | l <- Text.lines rendered, "ExecStart=" `Text.isPrefixOf` l]
        assertEqual
            "ExecStart="
            ["ExecStart=/var/lib/salmon-tunnel-host/nas/salmon-tunnel run serve --follow " <> url <> " --label nas --follow-base 5 --follow-cache /var/lib/salmon-tunnel-host/nas/cache --listen /var/lib/salmon-tunnel-host/nas/serve.sock"]
            execs
    , testCase "the host document of a file with endpoint_name dials the name and follows it" $ do
        let spec = nasSpecOf Nothing "HIgo9xNzJMWLKASShiTqIybxZ0U3wGLiUeJ1PKf8ykw="
        assertEqual
            "the link to the edge"
            [(Just (edgeName <> ":51820"), True, Just 25)]
            [(l.link_endpoint, l.link_follow_endpoint, l.link_keepalive) | l <- spec.host_peers]
        let changed = nasSpecOf (Just 20) "HIgo9xNzJMWLKASShiTqIybxZ0U3wGLiUeJ1PKf8ykw="
        assertEqual "the keepalive the Layer 2 run changes" [Just 20] [l.link_keepalive | l <- changed.host_peers]
        assertBool "the two documents differ" (renderHostDocument (tunnelOf Nothing) spec /= renderHostDocument (tunnelOf (Just 20)) changed)
    ]
  where
    runConfigure (Configure f) = f

-------------------------------------------------------------------------------
-- Layer 2

edgeImage :: String
edgeImage = "localhost/salmon-tunnel-l2-edge:1"

iface :: String
iface = "wg-tun"

hostKeyPath :: String
hostKeyPath = "/etc/wireguard/salmon-tunnel-tun/wireguard/private.key"

unit :: String
unit = "salmon-tunnel-host-nas.service"

data Env = Env
    { envTunnel :: FilePath
    , envImage :: String
    , envDir :: FilePath
    , envNet :: String
    , envEdgeA :: String
    , envEdgeB :: String
    , envRegistry :: String
    , envHost :: String
    }

type Resource = Either String (Env, IO ())

layer2 :: TestTree
layer2 =
    withResource acquire release $ \getEnv ->
        testGroup
            "Layer 2 (an edge, an HTTP registry, a systemd host)"
            [ testCase "host-follow over HTTP: a handshake with the edge, a document change, the edge's name moving, run down" $ do
                r <- getEnv
                case r of
                    Left why -> hPutStrLn stderr ("SKIPPED: " <> why <> "; this Layer 2 test needs it to run for real")
                    Right (env, _) -> following env
            ]

acquire :: IO Resource
acquire = do
    hasPodman <- isJust <$> findExecutable "podman"
    image <- maybe edgeImage id <$> lookupEnv "SALMON_TEST_TUNNEL_EDGE_IMAGE"
    fromEnv <- lookupEnv "SALMON_TEST_TUNNEL_BIN"
    bin <- maybe (findExecutable "salmon-tunnel") (pure . Just) fromEnv
    binOk <- maybe (pure False) doesFileExist bin
    imageOk <- if hasPodman then succeeds ["image", "exists", image] else pure False
    case bin of
        _ | not hasPodman -> pure (Left "`podman` not found on PATH")
        _ | not imageOk -> pure (Left ("the image " <> image <> " is not built (podman build -t " <> edgeImage <> " salmon-ops-recipes-experimental/test/tunnel-l2)"))
        Just b | binOk -> do
            suffix <- uniqueSuffix
            tmp <- getTemporaryDirectory
            dir <- createTempDirectory tmp "salmon-tunnel-host-follow-edge"
            let name what = "salmon-hfe-" <> what <> "-" <> suffix
                env = Env b image dir (name "net") (name "edge-a") (name "edge-b") (name "registry") (name "host")
                stop = do
                    forM_ [env.envHost, env.envRegistry, env.envEdgeB, env.envEdgeA] $ \c ->
                        void (readProcessWithExitCode "podman" ["rm", "-f", "-t", "1", c] "")
                    void (readProcessWithExitCode "podman" ["network", "rm", "-f", env.envNet] "")
                    present <- doesDirectoryExist env.envDir
                    when present (removeDirectoryRecursive env.envDir)
            started <- try (setUp env)
            case started of
                Left (e :: SomeException) -> do
                    stop
                    ioError (userError ("setting up the host-follow-with-an-edge Layer 2 test failed: " <> show e))
                Right () -> pure (Right (env, stop))
        _ -> pure (Left "no salmon-tunnel binary (SALMON_TEST_TUNNEL_BIN or `salmon-tunnel` on PATH)")

release :: Resource -> IO ()
release (Right (_, stop)) = stop
release (Left _) = pure ()

{- | The network, the two edges (A with the alias), the registry serving the
signed document, and the host booted with systemd.
-}
setUp :: Env -> IO ()
setUp env = do
    podman ["network", "create", env.envNet]
    podman ["run", "-d", "--name", env.envEdgeA, "--network", env.envNet, "--network-alias", Text.unpack edgeName, "--cap-add", "NET_ADMIN", "--entrypoint", "sleep", env.envImage, "infinity"]
    podman ["run", "-d", "--name", env.envEdgeB, "--network", env.envNet, "--cap-add", "NET_ADMIN", "--entrypoint", "sleep", env.envImage, "infinity"]
    edgePub <- edgesWithOneKey env
    writeFile (env.envDir </> "edge.pub") edgePub
    let hosts = env.envDir </> "hosts"
    createDirectoryIfMissing True hosts
    key <- Signature.generateKeyPair
    Signature.writeKeyPair (env.envDir </> "signing") key
    publish env Nothing
    podman
        [ "run", "-d", "--name", env.envRegistry, "--network", env.envNet
        , "-v", hosts <> ":/var/www/html/hosts:ro,Z"
        , "--entrypoint", "nginx", env.envImage, "-g", "daemon off;"
        ]
    waitForSecs 30 "the registry answering" $
        succeeds ["exec", env.envRegistry, "curl", "-fsS", "-o", "/dev/null", "http://127.0.0.1/hosts/nas.json"]
    podman
        [ "run", "-d", "--name", env.envHost, "--network", env.envNet, "--cap-add", "NET_ADMIN"
        , "-v", env.envTunnel <> ":/usr/local/bin/salmon-tunnel:ro,Z"
        , "-v", env.envDir </> "signing.pub" <> ":/srv/hosts.pub:ro,Z"
        , env.envImage
        ]
    waitSystemd env

{- | Write the host's signed document for this keepalive into the registry's
directory, through a rename so nginx never serves half of it.
-}
publish :: Env -> Maybe Int -> IO ()
publish env keepalive = do
    edgePub <- Text.pack . takeWhile (`notElem` ("\n\r" :: String)) <$> readFile (env.envDir </> "edge.pub")
    key <- either (ioError . userError . Text.unpack) pure =<< Signature.readPrivateKeyFile (env.envDir </> "signing")
    signed <- either (ioError . userError . Text.unpack) pure =<< signHostDocument key "nas" (renderHostDocument (tunnelOf keepalive) (nasSpecOf keepalive edgePub))
    let hosts = env.envDir </> "hosts"
    LByteString.writeFile (hosts </> ".nas.json.new") signed
    renameFile (hosts </> ".nas.json.new") (hosts </> "nas.json")

waitSystemd :: Env -> IO ()
waitSystemd env =
    waitForSecs 60 "the host's systemd" $ do
        (_, out, _) <- readProcessWithExitCode "podman" ["exec", env.envHost, "systemctl", "is-system-running"] ""
        pure (trim out `elem` ["running", "degraded"])

following :: Env -> IO ()
following env = do
    edgePub <- trim <$> readFile (env.envDir </> "edge.pub")
    let registry = "http://" <> env.envRegistry <> "/hosts"
        run base = do
            (code, out, err) <-
                readProcessWithExitCode
                    "podman"
                    [ "exec", env.envHost, "sh", "-c"
                    , "salmon-tunnel config host-follow --peer nas --registry " <> registry <> " --follow-key /srv/hosts.pub --follow-base 5 | salmon-tunnel run " <> base
                    ]
                    ""
            hPutStrLn stderr ("HOST FOLLOW EDGE run " <> base <> ": exit " <> show code)
            pure (code, out <> err)
        expectOk label (code, o) =
            unless (code == ExitSuccess) $
                assertFailure ("run " <> label <> " failed: " <> unlines [take 600 l | l <- lines o, any (`isInfixOf` l) ["Failed", "Blocked", "stderr", "rror", "denied", "refused"]])
        onHost args = podmanOut (["exec", env.envHost] <> args)
        property p = trim <$> onHost ["systemctl", "show", "-P", p, unit]
        peersNow = do
            (code, out, _) <- readProcessWithExitCode "podman" ["exec", env.envHost, "wg", "show", iface, "peers"] ""
            pure (if code == ExitSuccess then lines out else [])
        endpoint = do
            out <- onHost ["wg", "show", iface, "endpoints"]
            pure (concat [ep | [k, ep] <- words <$> lines out, k == edgePub])
        keepalive = do
            out <- onHost ["wg", "show", iface, "persistent-keepalive"]
            pure (concat [k | [p, k] <- words <$> lines out, p == edgePub])
        journal = onHost ["journalctl", "-u", unit, "--no-pager", "-o", "cat"]
        applied = length . filter ("1 seed(s) up" `isInfixOf`) . lines <$> journal
    ipA <- addressOf env.envEdgeA

    -- 1. up: the unit; the loop fetches over HTTP and applies; WireGuard resolved the name to A; a handshake with A
    r1 <- run "up"
    expectOk "up (1)" r1
    active1 <- property "ActiveState"
    assertEqual "the unit is active" "active" active1
    t0 <- getPOSIXTime
    waitForSecs 60 "the loop applying the document fetched over HTTP" ((== [edgePub]) <$> peersNow)
    t1 <- getPOSIXTime
    hPutStrLn stderr ("HOST FOLLOW EDGE: applied " <> show (round (t1 - t0) :: Int) <> " s after run up")
    ep1 <- endpoint
    assertEqual "WireGuard resolved edge.l2.test to A" (ipA <> ":51820") ep1
    keepalive1 <- keepalive
    assertEqual "the host keeps the link alive" "25" keepalive1
    hostPub <- trim <$> onHost ["wg", "show", iface, "public-key"]
    forM_ [env.envEdgeA, env.envEdgeB] $ \c ->
        podman ["exec", c, "wg", "set", iface, "peer", hostPub, "allowed-ips", "10.77.0.10/32"]
    waitForSecs 60 "a handshake from the host with A" (handshook env.envEdgeA)
    poke env
    waitForSecs 20 "A receiving data from the host" (received env.envEdgeA)
    journal1 <- journal
    assertBool ("the loop says it applied the document: " <> lastLines journal1) ("follow: nas id=salmon-tunnel tun nas" `isInfixOf` journal1)
    applied1 <- applied

    -- 2. the document changes in the registry: applied after 304s for the unchanged rounds
    threadDelay (12 * 1000000)
    publish env (Just 20)
    waitForSecs 60 "the loop applying the changed document" ((== "20") <$> keepalive)
    applied2 <- applied
    assertBool ("a second application in the journal: " <> show (applied1, applied2)) (applied2 > applied1)
    access <- podmanOut ["exec", env.envRegistry, "cat", "/var/log/nginx/access.log"]
    let statuses = [s | l <- lines access, "/hosts/nas.json" `isInfixOf` l, not ("curl/" `isInfixOf` l), (s : _) <- [drop 1 (dropWhile (/= "HTTP/1.1\"") (words l))]]
    hPutStrLn stderr ("HOST FOLLOW EDGE: the registry's answers to the loop, in order: " <> unwords statuses)
    assertBool ("the unchanged rounds were 304s: " <> unwords statuses) ("304" `elem` statuses)
    assertBool ("two documents were served in full: " <> unwords statuses) (length (filter (== "200") statuses) >= 2)
    assertEqual "still on A" (ipA <> ":51820") =<< endpoint

    -- 3. A goes away, the name moves to B: the unit's loop follows it once the session is stale
    podman ["network", "disconnect", "-f", env.envNet, env.envEdgeA]
    podman ["network", "disconnect", "-f", env.envNet, env.envEdgeB]
    podman ["network", "connect", "--alias", Text.unpack edgeName, env.envNet, env.envEdgeB]
    ipB <- addressOf env.envEdgeB
    hPutStrLn stderr ("HOST FOLLOW EDGE: edge.l2.test moved from " <> ipA <> " to " <> ipB)
    t2 <- getPOSIXTime
    waitForSecs 300 "the unit's loop moving the endpoint to B" ((== (ipB <> ":51820")) <$> endpoint)
    t3 <- getPOSIXTime
    hPutStrLn stderr ("HOST FOLLOW EDGE: moved to B " <> show (round (t3 - t2) :: Int) <> " s after the name moved")
    waitForSecs 60 "a handshake from the host with B" (handshook env.envEdgeB)
    poke env
    waitForSecs 20 "B receiving data from the host" (received env.envEdgeB)
    active3 <- property "ActiveState"
    assertEqual "the unit is still active" "active" active3

    -- 4. down: the unit goes, then the spoke walked down from the cache
    r4 <- run "down"
    expectOk "down" r4
    load4 <- property "LoadState"
    assertEqual "the unit is gone" "not-found" load4
    peers4 <- peersNow
    assertEqual "no peer left" [] peers4
    r5 <- run "down"
    expectOk "down (2)" r5

    -- no secret anywhere it could have been printed
    hostKey <- trim <$> onHost ["cat", hostKeyPath]
    assertEqual "the host's key is a WireGuard key" 44 (length hostKey)
    fullJournal <- onHost ["journalctl", "--no-pager", "-o", "cat"]
    let outputs = [snd r1, snd r4, snd r5, fullJournal, access]
    forM_ (zip [1 :: Int ..] outputs) $ \(i, o) ->
        assertBool ("output " <> show i <> " holds the host's private key") (not (hostKey `isInfixOf` o))
    private <- LByteString.readFile (env.envDir </> "signing")
    case Aeson.decode private of
        Just (Aeson.Object o) | Just (Aeson.String d) <- KeyMap.lookup "d" o ->
            forM_ (zip [1 :: Int ..] outputs) $ \(i, out) ->
                assertBool ("output " <> show i <> " holds the signing key") (not (Text.unpack d `isInfixOf` out))
        _ -> assertFailure "the signing key has no d member"

-------------------------------------------------------------------------------
-- the edges

{- | Edges A and B on one private key (made in A, copied to B through this
process's memory, never printed), each with @wg-tun@ at @10.77.0.1\/24@ on
51820. Returns the edge's public key.
-}
edgesWithOneKey :: Env -> IO String
edgesWithOneKey env = do
    edgePub <- trim <$> podmanOut ["exec", env.envEdgeA, "sh", "-c", "umask 077; wg genkey > /etc/wireguard/edge.key; wg pubkey < /etc/wireguard/edge.key"]
    edgeKey <- podmanOut ["exec", env.envEdgeA, "cat", "/etc/wireguard/edge.key"]
    (kcode, _, kerr) <- readProcessWithExitCode "podman" ["exec", "-i", env.envEdgeB, "sh", "-c", "umask 077; cat > /etc/wireguard/edge.key"] edgeKey
    unless (kcode == ExitSuccess) $ ioError (userError ("copying the edge key to B: " <> kerr))
    forM_ [env.envEdgeA, env.envEdgeB] $ \c ->
        podman
            [ "exec", c, "sh", "-c"
            , "set -e; ip link add " <> iface <> " type wireguard; wg set " <> iface <> " listen-port 51820 private-key /etc/wireguard/edge.key; ip address add 10.77.0.1/24 dev " <> iface <> "; ip link set " <> iface <> " up"
            ]
    pure edgePub

addressOf :: String -> IO String
addressOf c = do
    ip <- trim <$> podmanOut ["inspect", "-f", "{{range .NetworkSettings.Networks}}{{.IPAddress}}{{end}}", c]
    when (null ip) $ ioError (userError (c <> " has no address on the test network"))
    pure ip

-- | Did this edge hear a handshake from the host?
handshook :: String -> IO Bool
handshook c = do
    (_, out, _) <- readProcessWithExitCode "podman" ["exec", c, "wg", "show", iface, "latest-handshakes"] ""
    pure (case words out of [_, h] -> maybe False (> (0 :: Int)) (readMaybe h); _ -> False)

-- | Did this edge receive more than a handshake's worth from the host?
received :: String -> IO Bool
received c = do
    (_, out, _) <- readProcessWithExitCode "podman" ["exec", c, "wg", "show", iface, "transfer"] ""
    pure (case words out of [_, rx, _] -> maybe False (> (0 :: Int)) (readMaybe rx); _ -> False)

-- | Traffic from the host to the edge's tunnel address (a refused TCP connection is enough).
poke :: Env -> IO ()
poke env = void (readProcessWithExitCode "podman" ["exec", env.envHost, "timeout", "3", "bash", "-c", "echo > /dev/tcp/10.77.0.1/9"] "")

-------------------------------------------------------------------------------
-- helpers

lastLines :: String -> String
lastLines = unlines . reverse . take 8 . reverse . lines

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
waitForSecs secs what probe = do
    t0 <- getPOSIXTime
    let go = do
            ok <- probe
            unless ok $ do
                t <- getPOSIXTime
                when (t - t0 > fromIntegral secs) $ ioError (userError (what <> " did not happen within " <> show secs <> "s"))
                threadDelay 500000 >> go
    go

uniqueSuffix :: IO String
uniqueSuffix = do
    pid <- getProcessID
    t <- getPOSIXTime
    pure (show pid <> "-" <> show (floor (t * 1000) `mod` (100000000 :: Integer)))
