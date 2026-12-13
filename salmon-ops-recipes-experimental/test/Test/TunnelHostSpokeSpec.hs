{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Layer 2: a tunnel __host spoke__ following the edge's name when the edge
moves (spec 7.9), under rootless podman, with kernel WireGuard in each
container's own network namespace. Nothing binds a host port and nothing
touches the host's WireGuard, routes or nftables.

Three containers of the tunnel's Layer 2 image ("Test.TunnelLayer2Spec"),
started with @sleep@ rather than systemd, on a podman network of the test's
own, each with @NET_ADMIN@ in its own user namespace:

* __edge A__ and __edge B__: one WireGuard private key between them, the
  same interface (@wg-tun@, @10.77.0.1\/24@, port 51820), set up by hand
  with @ip@ and @wg@: they stand for one edge before and after it moved to
  another address.
* __the spoke__: the real @salmon-tunnel run up@ of a real @spoke@
  directive ('DirSpoke', a 'Mesh.HostSpec' from 'Mesh.genHost'), the edge's
  endpoint a name (@edge.l2.test:51820@) with 'Mesh.peer_follow_endpoint',
  the name in the container's @\/etc\/hosts@.

The run: the spoke comes up, dials A and handshakes; a second pass while the
session is fresh changes nothing; A's interface is deleted (A is gone) and
the test waits until the spoke's latest handshake is 135 s old; a pass with
the name still giving A keeps A (holds); the name is pointed at B and the
next pass moves the endpoint to B, where the spoke handshakes again and its
traffic arrives; a last pass changes nothing. No pass prints the spoke's
private key.

Needs, else skipped loudly (reported as passing): @podman@, the image
('edgeImage', @SALMON_TEST_TUNNEL_EDGE_IMAGE@), and @salmon-tunnel@
(@SALMON_TEST_TUNNEL_BIN@, else the PATH, where cabal puts it). It pulls
nothing and builds nothing.
-}
module Test.TunnelHostSpokeSpec (tests) where

import Control.Concurrent (threadDelay)
import Control.Exception (SomeException, try)
import Control.Monad (forM_, unless, void, when)
import Data.Aeson (encode)
import qualified Data.ByteString.Lazy.Char8 as LBS8
import Data.List (isInfixOf)
import Data.Maybe (isJust)
import qualified Data.Text as Text
import Data.Time.Clock.POSIX (getPOSIXTime)
import System.Directory (doesFileExist, findExecutable)
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..))
import System.IO (hPutStrLn, stderr)
import System.Posix.Process (getProcessID)
import System.Process (readProcessWithExitCode)
import Test.Tasty (TestTree, testGroup, withResource)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)
import Text.Read (readMaybe)

import qualified SreBox.WireGuardMesh as Mesh
import SreBox.TunnelTurnup (Directive (..))

edgeImage :: String
edgeImage = "localhost/salmon-tunnel-l2-edge:1"

iface :: String
iface = "wg-tun"

edgeName :: String
edgeName = "edge.l2.test"

-- | Under @\/etc\/wireguard@ for the host's AppArmor @wg@ profile (see "Test.TunnelLayer2Spec").
spokeKeyPath :: FilePath
spokeKeyPath = "/etc/wireguard/salmon-hs-spoke.key"

data Env = Env
    { envTunnel :: FilePath
    , envImage :: String
    , envNet :: String
    , envEdgeA :: String
    , envEdgeB :: String
    , envSpoke :: String
    }

tests :: TestTree
tests =
    withResource acquire release $ \getEnv ->
        testGroup
            "TunnelHostSpokeSpec: a host spoke follows the edge's name (Layer 2, kernel WireGuard)"
            [ testCase "a host spoke's run up follows the edge to its new address once the session is stale" $ do
                r <- getEnv
                case r of
                    Left why -> hPutStrLn stderr ("SKIPPED: " <> why <> "; this Layer 2 test needs it to run for real")
                    Right (env, _) -> following env
            ]

type Resource = Either String (Env, IO ())

acquire :: IO Resource
acquire = do
    hasPodman <- isJust <$> findExecutable "podman"
    image <- maybe edgeImage id <$> lookupEnv "SALMON_TEST_TUNNEL_EDGE_IMAGE"
    fromEnv <- lookupEnv "SALMON_TEST_TUNNEL_BIN"
    tunnel <- maybe (findExecutable "salmon-tunnel") (pure . Just) fromEnv
    tunnelOk <- maybe (pure False) doesFileExist tunnel
    imageOk <- if hasPodman then succeeds ["image", "exists", image] else pure False
    case tunnel of
        _ | not hasPodman -> pure (Left "`podman` not found on PATH")
        _ | not imageOk -> pure (Left ("the image " <> image <> " is not built (podman build -t " <> edgeImage <> " salmon-ops-recipes-experimental/test/tunnel-l2)"))
        Just bin | tunnelOk -> do
            suffix <- uniqueSuffix
            let name what = "salmon-hs-" <> what <> "-" <> suffix
                env = Env bin image (name "net") (name "edge-a") (name "edge-b") (name "spoke")
                stop = do
                    forM_ [env.envSpoke, env.envEdgeB, env.envEdgeA] $ \c ->
                        void (readProcessWithExitCode "podman" ["rm", "-f", "-t", "1", c] "")
                    void (readProcessWithExitCode "podman" ["network", "rm", "-f", env.envNet] "")
            started <- try (setUp env)
            case started of
                Left (e :: SomeException) -> do
                    stop
                    ioError (userError ("setting up the host spoke's Layer 2 test failed: " <> show e))
                Right () -> pure (Right (env, stop))
        _ -> pure (Left "no salmon-tunnel binary (SALMON_TEST_TUNNEL_BIN or `salmon-tunnel` on PATH)")

release :: Resource -> IO ()
release (Right (_, stop)) = stop
release (Left _) = pure ()

setUp :: Env -> IO ()
setUp env = do
    podman ["network", "create", env.envNet]
    forM_ [env.envEdgeA, env.envEdgeB] $ \c ->
        podman ["run", "-d", "--name", c, "--network", env.envNet, "--cap-add", "NET_ADMIN", "--entrypoint", "sleep", env.envImage, "infinity"]
    ipA <- addressOf env env.envEdgeA
    podman
        [ "run", "-d", "--name", env.envSpoke, "--network", env.envNet, "--cap-add", "NET_ADMIN"
        , "--add-host", edgeName <> ":" <> ipA
        , "-v", env.envTunnel <> ":/usr/local/bin/salmon-tunnel:ro,Z"
        , "--entrypoint", "sleep", env.envImage, "infinity"
        ]

addressOf :: Env -> String -> IO String
addressOf _ c = do
    ip <- takeWhile (/= '\n') <$> podmanOut ["inspect", "-f", "{{range .NetworkSettings.Networks}}{{.IPAddress}}{{end}}", c]
    when (null ip) $ ioError (userError (c <> " has no address on the test network"))
    pure ip

-------------------------------------------------------------------------------

following :: Env -> IO ()
following env = do
    ipA <- addressOf env env.envEdgeA
    ipB <- addressOf env env.envEdgeB
    -- one key for both edges: one edge, before and after a move. It goes
    -- from A to B through this process's memory only, never printed.
    edgePub <- trim <$> podmanOut ["exec", env.envEdgeA, "sh", "-c", "umask 077; wg genkey > /etc/wireguard/edge.key; wg pubkey < /etc/wireguard/edge.key"]
    edgeKey <- podmanOut ["exec", env.envEdgeA, "cat", "/etc/wireguard/edge.key"]
    (kcode, _, kerr) <- readProcessWithExitCode "podman" ["exec", "-i", env.envEdgeB, "sh", "-c", "umask 077; cat > /etc/wireguard/edge.key"] edgeKey
    unless (kcode == ExitSuccess) $ assertFailure ("copying the edge key to B: " <> kerr)
    forM_ [env.envEdgeA, env.envEdgeB] $ \c ->
        podman
            [ "exec", c, "sh", "-c"
            , "set -e; ip link add " <> iface <> " type wireguard; wg set " <> iface <> " listen-port 51820 private-key /etc/wireguard/edge.key; ip address add 10.77.0.1/24 dev " <> iface <> "; ip link set " <> iface <> " up"
            ]

    let spec = either (error . show) id (Mesh.genHost (seedOf edgePub) "nas")
        directive = LBS8.unpack (encode (DirSpoke spec))
        pass label = do
            (code, out, err) <- readProcessWithExitCode "podman" ["exec", "-i", "-w", "/root", env.envSpoke, "salmon-tunnel", "run", "up"] directive
            hPutStrLn stderr ("HOST SPOKE " <> label <> ": exit " <> show code <> "; follow lines: " <> show [take 300 l | l <- lines out, "follow " `isInfixOf` l])
            unless (code == ExitSuccess) $
                assertFailure ("the spoke's run up (" <> label <> ") failed: " <> unlines [take 600 l | l <- lines (out <> err), any (`isInfixOf` l) ["Failed", "Blocked", "stderr", "error"]])
            pure (out <> err)
    assertEqual "the spoke's link follows the edge's name" [(Just (Text.pack (edgeName <> ":51820")), True)] [(l.link_endpoint, l.link_follow_endpoint) | l <- spec.host_peers]

    -- 1. up: the interface, the key, the peer on the name, the follow node
    out1 <- pass "1 (first up)"
    spokePub <- trim <$> podmanOut ["exec", env.envSpoke, "wg", "show", iface, "public-key"]
    forM_ [env.envEdgeA, env.envEdgeB] $ \c ->
        podman ["exec", c, "wg", "set", iface, "peer", spokePub, "allowed-ips", "10.77.0.10/32"]
    assertEqual "WireGuard resolved the name to A" (ipA <> ":51820") =<< endpointOnSpoke env edgePub
    poke env
    waitForSecs 60 "a handshake with A" (handshook env env.envEdgeA)

    -- 2. fresh: nothing to follow
    out2 <- pass "2 (fresh)"
    assertEqual "still A" (ipA <> ":51820") =<< endpointOnSpoke env edgePub

    -- A goes away; wait until the spoke's session is stale (135 s since its latest handshake)
    podman ["exec", env.envEdgeA, "ip", "link", "del", iface]
    t0 <- getPOSIXTime
    waitForSecs 240 "the spoke's session going stale" $ do
        age <- handshakeAge env edgePub
        pure (maybe False (>= 140) age)
    t1 <- getPOSIXTime
    hPutStrLn stderr ("HOST SPOKE: stale after waiting " <> show (round (t1 - t0) :: Int) <> " s")

    -- 3. stale, the name still gives A: kept
    out3 <- pass "3 (stale, the name holds)"
    assertEqual "the name still gives A: kept" (ipA <> ":51820") =<< endpointOnSpoke env edgePub

    -- 4. the name now gives B: moved
    podman ["exec", env.envSpoke, "sh", "-c", "grep -v " <> edgeName <> " /etc/hosts > /tmp/hosts; echo '" <> ipB <> " " <> edgeName <> "' >> /tmp/hosts; cat /tmp/hosts > /etc/hosts"]
    out4 <- pass "4 (stale, the name moved)"
    assertEqual "moved to B" (ipB <> ":51820") =<< endpointOnSpoke env edgePub
    poke env
    waitForSecs 60 "a handshake with B" (handshook env env.envEdgeB)
    rxB <- podmanOut ["exec", env.envEdgeB, "wg", "show", iface, "transfer"]
    assertBool ("B received from the spoke: " <> rxB) (case words rxB of [_, rx, _] -> maybe False (> (0 :: Int)) (readMaybe rx); _ -> False)

    -- 5. fresh again: nothing to do, still B
    out5 <- pass "5 (fresh again)"
    assertEqual "still B" (ipB <> ":51820") =<< endpointOnSpoke env edgePub

    spokeKey <- trim <$> podmanOut ["exec", env.envSpoke, "cat", spokeKeyPath]
    assertBool "the spoke's key is there" (length spokeKey == 44)
    forM_ (zip [1 :: Int ..] [out1, out2, out3, out4, out5]) $ \(i, o) ->
        assertBool ("pass " <> show i <> " printed the spoke's private key") (not (spokeKey `isInfixOf` o))
  where
    trim = takeWhile (`notElem` ("\n\r" :: String))

{- | The tunnel's mesh as a host spoke sees it (what the turnup's
'SreBox.TunnelTurnup.hostSpecOf' gives with @edge.endpoint_name@): the edge
on a name, followed; the spoke without an endpoint, keeping alive, reached
by the edge on one port. The spoke's own public key is never read from its
own view, so a placeholder stands for it.
-}
seedOf :: String -> Mesh.MeshSeed
seedOf edgePub =
    Mesh.MeshSeed
        { Mesh.mesh_subnet = "10.77.0.0/24"
        , Mesh.mesh_iface = "wg-tun"
        , Mesh.mesh_port = 51820
        , Mesh.mesh_privkey_path = spokeKeyPath
        , Mesh.mesh_peers =
            [ Mesh.PeerDecl "edge" "10.77.0.1" (pack edgePub) (Just (pack (edgeName <> ":51820"))) ["edge"] Nothing (Just True)
            , Mesh.PeerDecl "nas" "10.77.0.10" "bmFzLXB1YmxpYy1rZXktbm90LXJlYWQtaGVyZS0wMDA=" Nothing ["spoke-nas"] (Just 25) Nothing
            ]
        , Mesh.mesh_policies = [Mesh.Policy ["edge"] ["spoke-nas"] Mesh.Tcp [Mesh.PortRange 8080 8080]]
        , Mesh.mesh_routers = []
        }
  where
    pack = Text.pack

-- | The spoke's endpoint for the edge, as @wg show IF endpoints@ prints it.
endpointOnSpoke :: Env -> String -> IO String
endpointOnSpoke env edgePub = do
    out <- podmanOut ["exec", env.envSpoke, "wg", "show", iface, "endpoints"]
    pure (concat [ep | [k, ep] <- words <$> lines out, k == edgePub])

-- | Seconds since the spoke's latest handshake with the edge ('Nothing': never).
handshakeAge :: Env -> String -> IO (Maybe Int)
handshakeAge env edgePub = do
    out <- podmanOut ["exec", env.envSpoke, "sh", "-c", "date +%s; wg show " <> iface <> " latest-handshakes"]
    pure $ case lines out of
        now : rest -> do
            n <- readMaybe now
            hs <- case [h | [k, h] <- words <$> rest, k == edgePub] of (h : _) -> readMaybe h; [] -> Nothing
            if hs == (0 :: Int) then Nothing else Just (n - hs)
        [] -> Nothing

-- | Did this edge hear a handshake from the spoke?
handshook :: Env -> String -> IO Bool
handshook _ c = do
    (_, out, _) <- readProcessWithExitCode "podman" ["exec", c, "wg", "show", iface, "latest-handshakes"] ""
    pure (case words out of [_, h] -> maybe False (> (0 :: Int)) (readMaybe h); _ -> False)

-- | Traffic from the spoke to the edge's tunnel address, which starts a handshake (a refused TCP connection is enough).
poke :: Env -> IO ()
poke env = void (readProcessWithExitCode "podman" ["exec", env.envSpoke, "timeout", "3", "bash", "-c", "echo > /dev/tcp/10.77.0.1/9"] "")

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
