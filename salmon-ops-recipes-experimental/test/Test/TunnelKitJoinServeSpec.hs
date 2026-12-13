{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE OverloadedRecordDot #-}

{- | Layer 2: the __salmon-binary kit__ (spec 7.11, "SreBox.TunnelKitJoin")
__under @run serve@__, following the edge's __name__ when the edge moves
(spec 7.14, feature @fe1bc2f7@), under rootless podman with kernel WireGuard
in the containers' own network namespaces. Nothing binds a host port and
nothing touches the host's WireGuard, routes, nftables or sysctls.

"Test.TunnelKitJoinLayer2Spec" ran the kit under @run up@ against a literal
endpoint; "Test.TunnelHostSpokeSpec" ran 'WG.followEndpoint' under @run
serve@ for a host spoke. This is the two together, in the shape spec 7.11
documents for a kit container: the container's own command is

> salmon-tunnel config kit-join --join /run/tunnel/join.json \
>     --key-file /etc/wireguard/tunnel.key --name blog > /run/kit.json \
>   && exec salmon-tunnel run serve --up-directive /run/kit.json --listen /run/kit.sock

with @join.json@ and the key __bind-mounted read-only__ from files of the
test's own (a temporary directory, 0700; the key made in edge A's container
and carried through this process's memory, never printed), stdin
@\/dev\/null@ (podman's default without @-i@), so after the first
convergence only the tending loop acts. @--listen@ is what keeps the loop up
once standard input has ended (only a bare stdin's end ends it).

On a podman network of the test's own, __aardvark-dns on__ (so a network
alias is a DNS name, as in "Test.TunnelHostFollowEdgeSpec"):

* __edge A__ and __edge B__: the tunnel's Layer 2 image with @sleep@, one
  WireGuard private key between them, @wg-tun@ at @10.77.0.1\/24@ on 51820
  set up by hand, the kit's public key as a @\/32@ peer on both. A carries
  the alias @edge.l2.test@.
* __the service__: @nginx:alpine@, unchanged, with @--sysctl
  net.ipv4.conf.all.route_localnet=1@.
* __the kit__: the same image as the edges on @--network container:@ the
  service with @NET_ADMIN@, the host build of @salmon-tunnel@ bound
  read-only, @join.json@ from 'renderJoin' with the endpoint
  @edge.l2.test:51820@ (tunnel port 8080 to the service's 80).

The run: the loop applies the directive and the kit dials A by name and
handshakes; A gets nginx's page through the tunnel; a fresh session asks no
resolver for a minute; A's interface goes away and, once the kit's session
is stale (135 s since its latest handshake), the loop looks the name up and
keeps A while the name still gives A; then the alias moves to B (A and B
disconnected, B reconnected with the alias) and the loop moves the endpoint
to B by itself, the kit handshakes with B and __B gets nginx's page through
the tunnel__; a minute later it is still on B and the loop is still
running. The directive, the serve log and the container's output hold no
byte of the kit's private key.

Needs, else skipped loudly (reported as passing): @podman@, the image
('edgeImage', @SALMON_TEST_TUNNEL_EDGE_IMAGE@), @docker.io\/library\/nginx:alpine@
present locally, and @salmon-tunnel@ (@SALMON_TEST_TUNNEL_BIN@, else the
PATH, where cabal puts it). It pulls nothing and builds nothing.
-}
module Test.TunnelKitJoinServeSpec (tests) where

import Control.Concurrent (threadDelay)
import Control.Exception (SomeException, try)
import Control.Monad (forM_, unless, void, when)
import qualified Data.ByteString.Char8 as BS8
import Data.List (isInfixOf)
import Data.Maybe (isJust)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Data.Time.Clock.POSIX (getPOSIXTime)
import System.Directory (doesFileExist, findExecutable, getTemporaryDirectory, removeDirectoryRecursive)
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
import System.IO.Temp (createTempDirectory)
import System.Posix.Files (setFileMode)
import System.Posix.Process (getProcessID)
import System.Process (readProcessWithExitCode)
import Test.Tasty (TestTree, testGroup, withResource)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)
import Text.Read (readMaybe)

import SreBox.TunnelKitJoin (JoinDoc (..), renderJoin)

edgeImage :: String
edgeImage = "localhost/salmon-tunnel-l2-edge:1"

serviceImage :: String
serviceImage = "docker.io/library/nginx:alpine"

iface :: String
iface = "wg-tun"

edgeName :: String
edgeName = "edge.l2.test"

-- | Under @\/etc\/wireguard@ for the host's AppArmor @wg@ profile (see "SreBox.TunnelKitJoin").
kitKeyPath :: FilePath
kitKeyPath = "/etc/wireguard/tunnel.key"

kitAddress :: String
kitAddress = "10.77.0.20"

data Env = Env
    { envTunnel :: FilePath
    , envImage :: String
    , envNet :: String
    , envEdgeA :: String
    , envEdgeB :: String
    , envApp :: String
    , envKit :: String
    , envDir :: FilePath
    -- ^ the test's own temporary directory: join.json and the key, mounted read-only
    }

tests :: TestTree
tests =
    testGroup
        "TunnelKitJoinServeSpec: the salmon-binary kit under run serve follows the edge's name (Layer 2, kernel WireGuard)"
        [ withResource acquire release $ \getEnv ->
            testCase "a kit container running run serve --up-directive follows the edge's name to its new address; the service stays reachable" $ do
                r <- getEnv
                case r of
                    Left why -> hPutStrLn stderr ("SKIPPED: " <> why <> "; this Layer 2 test needs it to run for real")
                    Right (env, _) -> servingKit env
        ]

type Resource = Either String (Env, IO ())

acquire :: IO Resource
acquire = do
    hasPodman <- isJust <$> findExecutable "podman"
    image <- maybe edgeImage id <$> lookupEnv "SALMON_TEST_TUNNEL_EDGE_IMAGE"
    tunnel <- binary "SALMON_TEST_TUNNEL_BIN" "salmon-tunnel"
    imageOk <- if hasPodman then succeeds ["image", "exists", image] else pure False
    serviceOk <- if hasPodman then succeeds ["image", "exists", serviceImage] else pure False
    case tunnel of
        _ | not hasPodman -> pure (Left "`podman` not found on PATH")
        _ | not imageOk -> pure (Left ("the image " <> image <> " is not built (podman build -t " <> edgeImage <> " salmon-ops-recipes-experimental/test/tunnel-l2)"))
        _ | not serviceOk -> pure (Left ("the image " <> serviceImage <> " is not present locally (this test pulls nothing)"))
        Left why -> pure (Left why)
        Right bin -> do
            suffix <- uniqueSuffix
            tmp <- getTemporaryDirectory
            dir <- createTempDirectory tmp "salmon-kjs"
            let name what = "salmon-kjs-" <> what <> "-" <> suffix
                env = Env bin image (name "net") (name "edge-a") (name "edge-b") (name "app") (name "kit") dir
                stop = do
                    -- the kit first: podman refuses to remove a container another one's network depends on
                    forM_ [env.envKit, env.envApp, env.envEdgeB, env.envEdgeA] $ \c ->
                        void (readProcessWithExitCode "podman" ["rm", "-f", "-t", "1", c] "")
                    void (readProcessWithExitCode "podman" ["network", "rm", "-f", env.envNet] "")
                    void (try (removeDirectoryRecursive dir) :: IO (Either SomeException ()))
            started <- try (setUp env)
            case started of
                Left (e :: SomeException) -> do
                    stop
                    ioError (userError ("setting up the serving kit's Layer 2 test failed: " <> show e))
                Right () -> pure (Right (env, stop))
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

release :: Resource -> IO ()
release (Right (_, stop)) = stop
release (Left _) = pure ()

-- | The network, the two edges (A with the alias) and the service. The kit is started by the case.
setUp :: Env -> IO ()
setUp env = do
    podman ["network", "create", env.envNet]
    podman ["run", "-d", "--name", env.envEdgeA, "--network", env.envNet, "--network-alias", edgeName, "--cap-add", "NET_ADMIN", "--entrypoint", "sleep", env.envImage, "infinity"]
    podman ["run", "-d", "--name", env.envEdgeB, "--network", env.envNet, "--cap-add", "NET_ADMIN", "--entrypoint", "sleep", env.envImage, "infinity"]
    podman ["run", "-d", "--name", env.envApp, "--network", env.envNet, "--sysctl", "net.ipv4.conf.all.route_localnet=1", serviceImage]

addressOf :: String -> IO String
addressOf c = do
    ip <- takeWhile (/= '\n') <$> podmanOut ["inspect", "-f", "{{range .NetworkSettings.Networks}}{{.IPAddress}}{{end}}", c]
    when (null ip) $ ioError (userError (c <> " has no address on the test network"))
    pure ip

-------------------------------------------------------------------------------

servingKit :: Env -> IO ()
servingKit env = do
    ipA <- addressOf env.envEdgeA
    edgePub <- edgesWithOneKey env

    -- the kit's key: made in A's container (kit-issue's job), carried in memory to a 0600 file of the test's own
    kitKey <- trim <$> podmanOut ["exec", env.envEdgeA, "sh", "-c", "wg genkey"]
    assertBool "a kit key was made" (length kitKey == 44)
    (pcode, kitPubOut, perr) <- readProcessWithExitCode "podman" ["exec", "-i", env.envEdgeA, "wg", "pubkey"] (kitKey <> "\n")
    unless (pcode == ExitSuccess) $ assertFailure ("wg pubkey: " <> perr)
    let kitPub = trim kitPubOut
        keyFile = env.envDir </> "tunnel.key"
        joinFile = env.envDir </> "join.json"
        join =
            JoinDoc
                { join_endpoint = Text.pack (edgeName <> ":51820")
                , join_edge_public_key = Text.pack edgePub
                , join_address = Text.pack kitAddress
                , join_subnet = "10.77.0.0/24"
                , join_keepalive = 25
                , join_ports = [(8080, 80)]
                }
    writeFile keyFile ""
    setFileMode keyFile 0o600
    writeFile keyFile (kitKey <> "\n")
    BS8.writeFile joinFile (Text.encodeUtf8 (renderJoin join))
    forM_ [env.envEdgeA, env.envEdgeB] $ \c ->
        podman ["exec", c, "wg", "set", iface, "peer", kitPub, "allowed-ips", kitAddress <> "/32"]

    -- the kit container, its own command being config kit-join then run serve (spec 7.11's shape)
    podman
        [ "run", "-d", "--name", env.envKit, "--network", "container:" <> env.envApp, "--cap-add", "NET_ADMIN"
        , "-v", env.envTunnel <> ":/usr/local/bin/salmon-tunnel:ro,Z"
        , "-v", joinFile <> ":/run/tunnel/join.json:ro,Z"
        , "-v", keyFile <> ":" <> kitKeyPath <> ":ro,Z"
        , "-w", "/root"
        , "--entrypoint", "sh", env.envImage, "-c"
        , "salmon-tunnel config kit-join --join /run/tunnel/join.json --key-file " <> kitKeyPath <> " --name blog > /run/kit.json"
            <> " && exec salmon-tunnel run serve --up-directive /run/kit.json --listen /run/kit.sock > /root/serve.log 2>&1"
        ]
    t0 <- getPOSIXTime
    let elapsed = (\t -> round (t - t0) :: Int) <$> getPOSIXTime
        say what = elapsed >>= \t -> hPutStrLn stderr ("KIT (serve) +" <> show t <> " s: " <> what)
        endpointIs ep = (== ep) <$> endpointOnKit env edgePub
        diagnose what = do
            logs <- readProcessWithExitCode "podman" ["exec", env.envKit, "cat", "/root/serve.log"] ""
            hPutStrLn stderr ("KIT (serve), " <> what <> "; the serve log's tail:\n" <> unlines [take 300 l | let (_, o, _) = logs, l <- lastN 40 (lines o), not (kitKey `isInfixOf` l)])
    applied <- try $ waitForSecs 120 "the loop to apply the kit's directive (the edge as the peer of wg-tun, on A)" $ do
        (code, out, _) <- readProcessWithExitCode "podman" ["exec", env.envKit, "wg", "show", iface, "peers"] ""
        onA <- endpointIs (ipA <> ":51820")
        pure (code == ExitSuccess && lines out == [edgePub] && onA)
    case applied of
        Left (e :: SomeException) -> diagnose "not applied" >> assertFailure (show e)
        Right () -> pure ()
    waitForSecs 60 "a handshake with A" (handshook env.envEdgeA)
    say "applied, dialled A by name, handshake with A"
    (cA, pageA) <- curlFrom env.envEdgeA "10"
    assertEqual "A gets nginx through the tunnel on 8080 (the service's 80)" ExitSuccess cA
    assertBool ("nginx's page from A: " <> take 200 pageA) ("nginx" `isInfixOf` pageA)

    -- the kit's DNS queries, counted in the service's network namespace (the kit's)
    podman
        [ "exec", env.envKit, "sh", "-c"
        , "nft add table inet salmon_kjs_dns && nft add chain inet salmon_kjs_dns out '{ type filter hook output priority 0; }' && nft add rule inet salmon_kjs_dns out udp dport 53 counter"
        ]
    -- fresh: the loop's checks ask no resolver
    q0 <- dnsQueries env
    threadDelay 60000000
    q1 <- dnsQueries env
    say ("DNS queries in 60 s of a fresh session: " <> show (q1 - q0))
    assertEqual "a fresh session asks no resolver" 0 (q1 - q0)

    -- A goes away (its interface; the name still gives A); nothing is typed from here on
    podman ["exec", env.envEdgeA, "ip", "link", "del", iface]
    waitForSecs 240 "the kit's session going stale" (maybe False (>= 140) <$> handshakeAge env edgePub)
    say "stale"
    s0 <- dnsQueries env
    tS <- getPOSIXTime
    threadDelay 125000000
    s1 <- dnsQueries env
    tS' <- getPOSIXTime
    let staleQueries = s1 - s0
        staleWindow = round (tS' - tS) :: Int
    say ("DNS queries in " <> show staleWindow <> " s of a stale session, the name holding: " <> show staleQueries)
    assertEqual "the name still gives A: kept" (ipA <> ":51820") =<< endpointOnKit env edgePub
    assertBool ("the loop looked the name up while stale: " <> show staleQueries <> " queries") (staleQueries > 0)
    assertBool ("at most about one look a minute while stale: " <> show staleQueries <> " queries in " <> show staleWindow <> " s") (staleQueries <= 12)

    -- the name moves to B: A and B leave the network, B comes back with the alias
    podman ["network", "disconnect", "-f", env.envNet, env.envEdgeA]
    podman ["network", "disconnect", "-f", env.envNet, env.envEdgeB]
    podman ["network", "connect", "--alias", edgeName, env.envNet, env.envEdgeB]
    ipB <- addressOf env.envEdgeB
    say ("the name now gives B (" <> ipB <> ")")
    tMove <- getPOSIXTime
    moved <- try (waitForSecs 150 "the loop to move the endpoint to B" (endpointIs (ipB <> ":51820")))
    case moved of
        Left (e :: SomeException) -> diagnose "not moved" >> assertFailure (show e)
        Right () -> pure ()
    tMoved <- getPOSIXTime
    say ("moved to B " <> show (round (tMoved - tMove) :: Int) <> " s after the name changed")
    waitForSecs 60 "a handshake with B" (handshook env.envEdgeB)
    (cB, pageB) <- curlFrom env.envEdgeB "10"
    assertEqual "B gets nginx through the tunnel on 8080" ExitSuccess cB
    assertBool ("nginx's page from B: " <> take 200 pageB) ("nginx" `isInfixOf` pageB)
    say "B reaches the service through the tunnel"

    -- a minute later nothing has put it back, and the loop is still up
    threadDelay 65000000
    assertEqual "still on B a minute later" (ipB <> ":51820") =<< endpointOnKit env edgePub
    peers <- podmanOut ["exec", env.envKit, "wg", "show", iface, "peers"]
    assertEqual "one peer, the edge" [edgePub] (lines peers)
    serveAlive <- succeeds ["exec", env.envKit, "pgrep", "-f", "salmon-tunnel run serve"]
    assertBool "run serve is still running" serveAlive

    serveLog <- podmanOut ["exec", env.envKit, "cat", "/root/serve.log"]
    directive <- podmanOut ["exec", env.envKit, "cat", "/run/kit.json"]
    containerOut <- (\(_, o, e) -> o <> e) <$> readProcessWithExitCode "podman" ["logs", env.envKit] ""
    hPutStrLn stderr ("KIT (serve), the log's follow lines:\n" <> unlines [take 300 l | l <- lines serveLog, edgeName `isInfixOf` l, not (kitKey `isInfixOf` l)])
    assertBool "the directive names the key file" (kitKeyPath `isInfixOf` directive)
    forM_ [("the directive", directive), ("the serve log", serveLog), ("the container's output", containerOut)] $ \(what, o) ->
        assertBool (what <> " holds no byte of the kit's private key") (not (kitKey `isInfixOf` o))
    assertBool "the loop ran the follow node (a done line for it in the log)" (any (\l -> ("follow " <> edgeName) `isInfixOf` l && take 9 l == "Done (Act") (lines serveLog))
  where
    trim = takeWhile (`notElem` ("\n\r" :: String))
    lastN n xs = drop (length xs - n) xs

{- | Edges A and B on one private key (made in A, copied to B through this
process's memory, never printed), each with @wg-tun@ at @10.77.0.1\/24@ on
51820. Returns the edge's public key.
-}
edgesWithOneKey :: Env -> IO String
edgesWithOneKey env = do
    edgePub <- takeWhile (`notElem` ("\n\r" :: String)) <$> podmanOut ["exec", env.envEdgeA, "sh", "-c", "umask 077; wg genkey > /etc/wireguard/edge.key; wg pubkey < /etc/wireguard/edge.key"]
    edgeKey <- podmanOut ["exec", env.envEdgeA, "cat", "/etc/wireguard/edge.key"]
    (kcode, _, kerr) <- readProcessWithExitCode "podman" ["exec", "-i", env.envEdgeB, "sh", "-c", "umask 077; cat > /etc/wireguard/edge.key"] edgeKey
    unless (kcode == ExitSuccess) $ assertFailure ("copying the edge key to B: " <> kerr)
    forM_ [env.envEdgeA, env.envEdgeB] $ \c ->
        podman
            [ "exec", c, "sh", "-c"
            , "set -e; ip link add " <> iface <> " type wireguard; wg set " <> iface <> " listen-port 51820 private-key /etc/wireguard/edge.key; ip address add 10.77.0.1/24 dev " <> iface <> "; ip link set " <> iface <> " up"
            ]
    pure edgePub

-- | The kit's DNS queries so far (packets to port 53 out of the service's namespace).
dnsQueries :: Env -> IO Int
dnsQueries env = do
    out <- podmanOut ["exec", env.envKit, "nft", "list", "chain", "inet", "salmon_kjs_dns", "out"]
    case [n | l <- lines out, ("packets" : n : _) <- [dropWhile (/= "packets") (words l)]] of
        (n : _) | Just k <- readMaybe n -> pure k
        _ -> ioError (userError ("no DNS counter in the kit's namespace: " <> out))

-- | The kit's endpoint for the edge, as @wg show IF endpoints@ prints it.
endpointOnKit :: Env -> String -> IO String
endpointOnKit env edgePub = do
    (_, out, _) <- readProcessWithExitCode "podman" ["exec", env.envKit, "wg", "show", iface, "endpoints"] ""
    pure (concat [ep | [k, ep] <- words <$> lines out, k == edgePub])

-- | Seconds since the kit's latest handshake with the edge ('Nothing': never).
handshakeAge :: Env -> String -> IO (Maybe Int)
handshakeAge env edgePub = do
    out <- podmanOut ["exec", env.envKit, "sh", "-c", "date +%s; wg show " <> iface <> " latest-handshakes"]
    pure $ case lines out of
        now : rest -> do
            n <- readMaybe now
            hs <- case [h | [k, h] <- words <$> rest, k == edgePub] of (h : _) -> readMaybe h; [] -> Nothing
            if hs == (0 :: Int) then Nothing else Just (n - hs)
        [] -> Nothing

-- | Did this edge hear a handshake from the kit?
handshook :: String -> IO Bool
handshook c = do
    (_, out, _) <- readProcessWithExitCode "podman" ["exec", c, "wg", "show", iface, "latest-handshakes"] ""
    pure (case words out of [_, h] -> maybe False (> (0 :: Int)) (readMaybe h); _ -> False)

-- | @curl@ from an edge to the kit's tunnel address on 8080: exit code and body.
curlFrom :: String -> String -> IO (ExitCode, String)
curlFrom c secs = do
    (code, out, _) <- readProcessWithExitCode "podman" ["exec", c, "curl", "-s", "-m", secs, "http://" <> kitAddress <> ":8080/"] ""
    pure (code, out)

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
waitForSecs secs what probe = do
    t0 <- getPOSIXTime
    let go = do
            ok <- probe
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
