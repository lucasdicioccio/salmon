{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE OverloadedRecordDot #-}

{- | Layer 2: the __salmon-binary kit__ (spec 7.11, "SreBox.TunnelKitJoin")
under rootless podman, with kernel WireGuard in the containers' own network
namespaces. Nothing binds a host port and nothing touches the host's
WireGuard, routes, nftables or sysctls.

On a podman network of the test's own:

* __the edge__: the tunnel's Layer 2 image ("Test.TunnelLayer2Spec") with
  @sleep@, @NET_ADMIN@ in its user namespace, @wg-tun@ at @10.77.0.1\/24@ on
  51820 set up by hand with @ip@ and @wg@, the kit's public key as a peer
  with a @\/32@ (what the edge directive does for a kit).
* __the service__: @nginx:alpine@, unchanged, listening on port 80, created
  with @--sysctl net.ipv4.conf.all.route_localnet=1@.
* __the kit__: the same image, on @--network container:@ the service, with
  @NET_ADMIN@: the real @salmon-tunnel config kit-join@ of a @join.json@
  rendered by the turnup's own 'renderJoin' (tunnel port 8080 to the
  service's 80, and 9000 with nothing behind it), then @run up@.

The run: the edge gets nginx's page through the tunnel on 8080; port 80
dialled directly through the tunnel gets nothing (dropped), 9000 is
refused; a second @run up@ leaves the nft rules as they were; @run down@
removes the edge peer and keeps the key. A second service and kit
__without__ the sysctl: @run up@ fails naming @--sysctl@ (the kit's
@\/proc\/sys@ is read-only, so it cannot set @route_localnet@ itself), and a
@kit-join@ naming a key that is not there fails without making one. No
output holds the kit's private key.

Needs, else skipped loudly (reported as passing): @podman@, the image
('edgeImage', @SALMON_TEST_TUNNEL_EDGE_IMAGE@), @docker.io\/library\/nginx:alpine@
present locally, and @salmon-tunnel@ (@SALMON_TEST_TUNNEL_BIN@, else the
PATH, where cabal puts it). It pulls nothing and builds nothing.
-}
module Test.TunnelKitJoinLayer2Spec (tests) where

import Control.Concurrent (threadDelay)
import Control.Exception (SomeException, try)
import Control.Monad (forM_, unless, void, when)
import qualified Data.ByteString.Char8 as BS8
import Data.List (isInfixOf)
import Data.Maybe (isJust)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Data.Time.Clock.POSIX (getPOSIXTime)
import System.Directory (doesFileExist, findExecutable)
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..))
import System.IO (hPutStrLn, stderr)
import System.Posix.Process (getProcessID)
import System.Process (readProcessWithExitCode)
import Test.Tasty (TestTree, testGroup, withResource)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)

import SreBox.TunnelKitJoin (JoinDoc (..), renderJoin)

edgeImage :: String
edgeImage = "localhost/salmon-tunnel-l2-edge:1"

serviceImage :: String
serviceImage = "docker.io/library/nginx:alpine"

iface :: String
iface = "wg-tun"

-- | Under @\/etc\/wireguard@ for the host's AppArmor @wg@ profile (see "SreBox.TunnelKitJoin").
kitKeyPath :: FilePath
kitKeyPath = "/etc/wireguard/tunnel.key"

data Env = Env
    { envTunnel :: FilePath
    , envImage :: String
    , envNet :: String
    , envEdge :: String
    , envApp :: String
    , envKit :: String
    , envApp2 :: String
    , envKit2 :: String
    }

tests :: TestTree
tests =
    testGroup
        "TunnelKitJoinLayer2Spec: the salmon-binary kit (Layer 2, kernel WireGuard)"
        [ withResource acquire release $ \getEnv ->
            testCase "a kit's run up in the service's namespace: the edge reaches the service through the tunnel; down removes the link" $ do
                r <- getEnv
                case r of
                    Left why -> hPutStrLn stderr ("SKIPPED: " <> why <> "; this Layer 2 test needs it to run for real")
                    Right (env, _) -> joining env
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
            let name what = "salmon-kj-" <> what <> "-" <> suffix
                env = Env bin image (name "net") (name "edge") (name "app") (name "kit") (name "app2") (name "kit2")
                stop = do
                    -- newest first: podman refuses to remove a container another one's network depends on
                    forM_ [env.envKit2, env.envApp2, env.envKit, env.envApp, env.envEdge] $ \c ->
                        void (readProcessWithExitCode "podman" ["rm", "-f", "-t", "1", c] "")
                    void (readProcessWithExitCode "podman" ["network", "rm", "-f", env.envNet] "")
            started <- try (setUp env)
            case started of
                Left (e :: SomeException) -> do
                    stop
                    ioError (userError ("setting up the kit's Layer 2 test failed: " <> show e))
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

setUp :: Env -> IO ()
setUp env = do
    podman ["network", "create", env.envNet]
    podman ["run", "-d", "--name", env.envEdge, "--network", env.envNet, "--cap-add", "NET_ADMIN", "--entrypoint", "sleep", env.envImage, "infinity"]
    podman ["run", "-d", "--name", env.envApp, "--network", env.envNet, "--sysctl", "net.ipv4.conf.all.route_localnet=1", serviceImage]
    podman ["run", "-d", "--name", env.envApp2, "--network", env.envNet, serviceImage]
    forM_ [(env.envKit, env.envApp), (env.envKit2, env.envApp2)] $ \(kit, app) ->
        podman
            [ "run", "-d", "--name", kit, "--network", "container:" <> app, "--cap-add", "NET_ADMIN"
            , "-v", env.envTunnel <> ":/usr/local/bin/salmon-tunnel:ro,Z"
            , "--entrypoint", "sleep", env.envImage, "infinity"
            ]

addressOf :: String -> IO String
addressOf c = do
    ip <- takeWhile (/= '\n') <$> podmanOut ["inspect", "-f", "{{range .NetworkSettings.Networks}}{{.IPAddress}}{{end}}", c]
    when (null ip) $ ioError (userError (c <> " has no address on the test network"))
    pure ip

-------------------------------------------------------------------------------

joining :: Env -> IO ()
joining env = do
    edgeIp <- addressOf env.envEdge
    edgePub <-
        trim
            <$> podmanOut
                [ "exec", env.envEdge, "sh", "-c"
                , "set -e; umask 077; wg genkey > /etc/wireguard/edge.key; ip link add " <> iface <> " type wireguard; wg set " <> iface
                    <> " listen-port 51820 private-key /etc/wireguard/edge.key; ip address add 10.77.0.1/24 dev " <> iface <> "; ip link set " <> iface <> " up; wg pubkey < /etc/wireguard/edge.key"
                ]
    -- the kit's key, made where it stays (kit-issue's job; never printed, never leaves the container)
    kitPub <- trim <$> podmanOut ["exec", env.envKit, "sh", "-c", "umask 077; wg genkey > " <> kitKeyPath <> "; wg pubkey < " <> kitKeyPath]
    podman ["exec", env.envEdge, "wg", "set", iface, "peer", kitPub, "allowed-ips", "10.77.0.20/32"]

    let join =
            JoinDoc
                { join_endpoint = Text.pack (edgeIp <> ":51820")
                , join_edge_public_key = Text.pack edgePub
                , join_address = "10.77.0.20"
                , join_subnet = "10.77.0.0/24"
                , join_keepalive = 25
                , join_ports = [(8080, 80), (9000, 9000)]
                }
    forM_ [env.envKit, env.envKit2] $ \kit -> do
        (jcode, _, jerr) <- readProcessWithExitCode "podman" ["exec", "-i", kit, "sh", "-c", "mkdir -p /run/tunnel && cat > /run/tunnel/join.json"] (BS8.unpack (Text.encodeUtf8 (renderJoin join)))
        unless (jcode == ExitSuccess) $ assertFailure ("writing join.json: " <> jerr)

    readOnly <- podmanOut ["exec", env.envKit, "sh", "-c", "grep ' /proc/sys ' /proc/mounts"]
    hPutStrLn stderr ("KIT: /proc/sys in the kit container: " <> trim readOnly)

    let runKit kit label args = do
            (code, out, err) <-
                readProcessWithExitCode
                    "podman"
                    ["exec", "-w", "/root", kit, "sh", "-c", "salmon-tunnel config kit-join --join /run/tunnel/join.json " <> args <> " > d.json && salmon-tunnel run " <> label <> " < d.json"]
                    ""
            hPutStrLn stderr ("KIT " <> kit <> " run " <> label <> ": exit " <> show code)
            pure (code, out <> err)
        mustPass label (code, out) = do
            unless (code == ExitSuccess) $
                assertFailure ("the kit's run " <> label <> " failed: " <> unlines [take 600 l | l <- lines out, any (`isInfixOf` l) ["Failed", "Blocked", "stderr", "error"]])
            pure out
        args = "--key-file " <> kitKeyPath <> " --name blog"

    -- 1. up: the interface, the peer, the rules, route_localnet
    out1 <- mustPass "up" =<< runKit env.envKit "up" args
    waitForSecs 30 "a handshake with the edge" $ do
        (_, o, _) <- readProcessWithExitCode "podman" ["exec", env.envEdge, "wg", "show", iface, "latest-handshakes"] ""
        pure (case words o of [_, h] -> h /= "0"; _ -> False)
    (c8080, page) <- curl env "8080" "10"
    assertEqual "the edge gets nginx through the tunnel on 8080 (the service's 80)" ExitSuccess c8080
    assertBool ("nginx's page: " <> take 200 page) ("nginx" `isInfixOf` page)
    (c80, _) <- curl env "80" "3"
    assertEqual "the service's own port through the tunnel is dropped (curl times out)" (ExitFailure 28) c80
    (c9000, _) <- curl env "9000" "5"
    assertEqual "a listed port with nothing behind it is refused" (ExitFailure 7) c9000

    -- 2. a second pass: nothing added
    rules1 <- nftRules env.envKit
    out2 <- mustPass "up (again)" =<< runKit env.envKit "up" args
    rules2 <- nftRules env.envKit
    assertEqual "the second pass left the nft rules as they were" rules1 rules2
    assertEqual "four port rules (two DNAT, two accept)" 4 (length (filter ("dport" `isInfixOf`) rules2))
    assertBool "the second pass skipped the rules" (any (\l -> "Skip" `isInfixOf` take 4 l && "nft-rule" `isInfixOf` l) (lines out2))

    -- 3. down: the link goes, the key stays
    out3 <- mustPass "down" =<< runKit env.envKit "down" args
    peers <- podmanOut ["exec", env.envKit, "wg", "show", iface, "peers"]
    assertEqual "no peer left on the kit" "" (trim peers)
    keyAfter <- succeeds ["exec", env.envKit, "test", "-s", kitKeyPath]
    assertBool "the key is kept" keyAfter
    (cDown, _) <- curl env "8080" "3"
    assertBool "nothing through the tunnel after down" (cDown /= ExitSuccess)

    -- 4. without route_localnet and with a read-only /proc/sys: up fails naming the remedy
    _ <- podmanOut ["exec", env.envKit2, "sh", "-c", "umask 077; wg genkey > " <> kitKeyPath]
    (codeNoSysctl, outNoSysctl) <- runKit env.envKit2 "up" args
    assertBool "run up fails without route_localnet" (codeNoSysctl /= ExitSuccess)
    assertBool "it names --sysctl" ("--sysctl net.ipv4.conf.all.route_localnet=1" `isInfixOf` outNoSysctl)

    -- 5. a key that is not there: up fails and makes none
    (codeNoKey, outNoKey) <- runKit env.envKit2 "up" "--key-file /etc/wireguard/absent.key --iface wg-absent"
    assertBool "run up fails without the key" (codeNoKey /= ExitSuccess)
    assertBool "it says the kit never makes one" ("never makes one" `isInfixOf` outNoKey)
    made <- succeeds ["exec", env.envKit2, "test", "-e", "/etc/wireguard/absent.key"]
    assertBool "no key was made" (not made)

    kitKey <- trim <$> podmanOut ["exec", env.envKit, "cat", kitKeyPath]
    kitKey2 <- trim <$> podmanOut ["exec", env.envKit2, "cat", kitKeyPath]
    assertBool "the kit's key is there" (length kitKey == 44)
    forM_ (zip [1 :: Int ..] [out1, out2, out3, outNoSysctl, outNoKey]) $ \(i, o) ->
        assertBool ("output " <> show i <> " holds a kit's private key") (not (kitKey `isInfixOf` o) && not (kitKey2 `isInfixOf` o))
  where
    trim = takeWhile (`notElem` ("\n\r" :: String))

-- | @curl@ from the edge to the kit's tunnel address: exit code and body.
curl :: Env -> String -> String -> IO (ExitCode, String)
curl env port secs = do
    (code, out, _) <- readProcessWithExitCode "podman" ["exec", env.envEdge, "curl", "-s", "-m", secs, "http://10.77.0.20:" <> port <> "/"] ""
    -- podman exec passes the command's own status through
    pure (code, out)

nftRules :: String -> IO [String]
nftRules c = filter (not . null) . lines <$> podmanOut ["exec", c, "nft", "list", "ruleset"]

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
