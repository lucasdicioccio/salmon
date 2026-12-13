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

The second case (feature @4feb5931@) is the same move __under @run serve@__,
with nothing typed: the spoke runs @salmon-tunnel run serve --follow@ on a
directory holding its document (one inline @spoke@ directive, unsigned),
stdin closed, so only the tending loop can move it. The name is a __real DNS
record__: a fourth container runs microdns (built from @97d6c41@, bind-mounted)
on port 53 of the test network, and the spoke resolves through it
(@--dns@); the record is changed by restarting microdns on a new zone file.
An nftables counter in the spoke's own network namespace counts its DNS
queries, so the case reports how often a stale spoke asks its resolver
under the loop (the question whether 'WG.followEndpoint' needs a lookup
floor like the Rust kit's 30 s). The run: the loop applies the document and
the spoke handshakes with A; A goes away; once stale, the name still gives A
and the loop keeps it; the record is pointed at B and the loop moves the
endpoint to B within one tending interval, the spoke handshakes with B, and
a minute later it is still on B. The serve log holds no byte of the spoke's
private key.

Needs, else skipped loudly (reported as passing): @podman@, the image
('edgeImage', @SALMON_TEST_TUNNEL_EDGE_IMAGE@), and @salmon-tunnel@
(@SALMON_TEST_TUNNEL_BIN@, else the PATH, where cabal puts it); the second
case also @microdns@ (@SALMON_TEST_MICRODNS@, else the PATH). It pulls
nothing and builds nothing.
-}
module Test.TunnelHostSpokeSpec (tests) where

import Control.Concurrent (threadDelay)
import Control.Exception (SomeException, try)
import Control.Monad (forM_, unless, void, when)
import Data.Aeson (encode, toJSON)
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

import qualified Salmon.Actions.Follow as Follow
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
    , envDns :: Maybe String
    -- ^ the container running microdns, in the serve case
    }

tests :: TestTree
tests =
    testGroup
        "TunnelHostSpokeSpec: a host spoke follows the edge's name (Layer 2, kernel WireGuard)"
        [ withResource (acquire UnderRunUp) release $ \getEnv ->
            testCase "a host spoke's run up follows the edge to its new address once the session is stale" $ do
                r <- getEnv
                case r of
                    Left why -> hPutStrLn stderr ("SKIPPED: " <> why <> "; this Layer 2 test needs it to run for real")
                    Right (env, _) -> following env
        , withResource (acquire UnderServe) release $ \getEnv ->
            testCase "under run serve, with nothing typed, the tending loop follows a DNS record to the edge's new address" $ do
                r <- getEnv
                case r of
                    Left why -> hPutStrLn stderr ("SKIPPED: " <> why <> "; this Layer 2 test needs it to run for real")
                    Right (env, _) -> followingUnderServe env
        ]

data Mode = UnderRunUp | UnderServe
    deriving (Eq)

type Resource = Either String (Env, IO ())

acquire :: Mode -> IO Resource
acquire mode = do
    hasPodman <- isJust <$> findExecutable "podman"
    image <- maybe edgeImage id <$> lookupEnv "SALMON_TEST_TUNNEL_EDGE_IMAGE"
    tunnel <- binary "SALMON_TEST_TUNNEL_BIN" "salmon-tunnel"
    microdns <- if mode == UnderServe then fmap Just <$> binary "SALMON_TEST_MICRODNS" "microdns" else pure (Right Nothing)
    imageOk <- if hasPodman then succeeds ["image", "exists", image] else pure False
    case (tunnel, microdns) of
        _ | not hasPodman -> pure (Left "`podman` not found on PATH")
        _ | not imageOk -> pure (Left ("the image " <> image <> " is not built (podman build -t " <> edgeImage <> " salmon-ops-recipes-experimental/test/tunnel-l2)"))
        (Left why, _) -> pure (Left why)
        (_, Left why) -> pure (Left why)
        (Right bin, Right dns) -> do
            suffix <- uniqueSuffix
            let prefix = if mode == UnderServe then "salmon-hss-" else "salmon-hs-"
                name what = prefix <> what <> "-" <> suffix
                env = Env bin image (name "net") (name "edge-a") (name "edge-b") (name "spoke") (name "dns" <$ dns)
                stop = do
                    forM_ ([env.envSpoke, env.envEdgeB, env.envEdgeA] <> maybe [] pure env.envDns) $ \c ->
                        void (readProcessWithExitCode "podman" ["rm", "-f", "-t", "1", c] "")
                    void (readProcessWithExitCode "podman" ["network", "rm", "-f", env.envNet] "")
            started <- try (setUp env dns)
            case started of
                Left (e :: SomeException) -> do
                    stop
                    ioError (userError ("setting up the host spoke's Layer 2 test failed: " <> show e))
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

{- | The network and the containers. Under 'UnderRunUp' the name is in the
spoke's @\/etc\/hosts@; under 'UnderServe' it is a record on microdns, in
its own container, and the spoke resolves through it.
-}
setUp :: Env -> Maybe FilePath -> IO ()
setUp env microdns = do
    -- under serve, no aardvark-dns on the network: the spoke's resolv.conf
    -- names microdns itself, so no forwarder caches the record (TTL 300)
    podman (["network", "create"] <> ["--disable-dns" | isJust env.envDns] <> [env.envNet])
    forM_ [env.envEdgeA, env.envEdgeB] $ \c ->
        podman ["run", "-d", "--name", c, "--network", env.envNet, "--cap-add", "NET_ADMIN", "--entrypoint", "sleep", env.envImage, "infinity"]
    ipA <- addressOf env env.envEdgeA
    resolving <- case (env.envDns, microdns) of
        (Just dns, Just bin) -> do
            podman
                [ "run", "-d", "--name", dns, "--network", env.envNet
                , "-v", bin <> ":/usr/local/bin/microdns:ro,Z"
                , "--entrypoint", "sleep", env.envImage, "infinity"
                ]
            -- a throwaway HMAC secret for microdns's web console, which nothing calls
            podman ["exec", dns, "sh", "-c", "umask 077; head -c 32 /dev/urandom | od -An -tx1 | tr -d ' \\n' > /root/hmac"]
            pointRecordAt env ipA
            ipDns <- addressOf env dns
            pure ["--dns", ipDns]
        _ -> pure ["--add-host", edgeName <> ":" <> ipA]
    podman $
        ["run", "-d", "--name", env.envSpoke, "--network", env.envNet, "--cap-add", "NET_ADMIN"]
            <> resolving
            <> [ "-v", env.envTunnel <> ":/usr/local/bin/salmon-tunnel:ro,Z"
               , "--entrypoint", "sleep", env.envImage, "infinity"
               ]

{- | (Re)start microdns with the edge's name on this address: the record
changing, as an operator's DNS would change it. The zone is the whole
@l2.test.@ apex; nothing calls the web console (no host port either).
-}
pointRecordAt :: Env -> String -> IO ()
pointRecordAt env ip = case env.envDns of
    Nothing -> ioError (userError "no DNS container in this case")
    Just dns -> do
        void (readProcessWithExitCode "podman" ["exec", dns, "pkill", "-x", "microdns"] "")
        waitForSecs 10 "the old microdns to exit" (not <$> succeeds ["exec", dns, "pgrep", "-x", "microdns"])
        podman ["exec", dns, "sh", "-c", "echo 'A " <> edgeName <> ". " <> ip <> "' > /root/zone"]
        podman
            [ "exec", "-d", dns, "sh", "-c"
            , "exec microdns plain --dnsPort 53 --dnsApex l2.test. --webHmacSecretFile /root/hmac --webPort 8053 --zoneFile /root/zone < /dev/null >> /root/microdns.log 2>&1"
            ]
        waitForSecs 20 ("microdns to answer " <> edgeName <> " with " <> ip) $ do
            (_, out, _) <- readProcessWithExitCode "podman" ["exec", dns, "dig", "+short", "+time=1", "+tries=1", "@127.0.0.1", edgeName, "A"] ""
            pure (lines out == [ip])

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
    -- one key for both edges: one edge, before and after a move
    edgePub <- edgesWithOneKey env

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

{- | The serve case: the spoke follows its document under @run serve@, stdin
closed, and only the tending loop acts after the first convergence.
-}
followingUnderServe :: Env -> IO ()
followingUnderServe env = do
    ipA <- addressOf env env.envEdgeA
    ipB <- addressOf env env.envEdgeB
    edgePub <- edgesWithOneKey env

    -- the spoke's DNS queries, counted in its own network namespace
    podman
        [ "exec", env.envSpoke, "sh", "-c"
        , "nft add table inet salmon_hs_dns && nft add chain inet salmon_hs_dns out '{ type filter hook output priority 0; }' && nft add rule inet salmon_hs_dns out udp dport 53 counter"
        ]
    let spec = either (error . show) id (Mesh.genHost (seedOf edgePub) "nas")
        document =
            encode
                Follow.Document
                    { Follow.docId = "salmon-hs serve nas"
                    , Follow.docSeeds = [Follow.SeedDirective (toJSON (DirSpoke spec))]
                    , Follow.docPublished = Nothing
                    }
    (dcode, _, derr) <- readProcessWithExitCode "podman" ["exec", "-i", env.envSpoke, "sh", "-c", "mkdir -p /srv/hosts && cat > /srv/hosts/nas.json"] (LBS8.unpack document)
    unless (dcode == ExitSuccess) $ assertFailure ("writing the spoke's document: " <> derr)
    podman
        [ "exec", "-d", "-w", "/root", env.envSpoke, "sh", "-c"
        , "exec salmon-tunnel run serve --follow /srv/hosts --label nas --follow-base 5 --listen /run/salmon-hs.sock < /dev/null > /root/serve.log 2>&1"
        ]
    t0 <- getPOSIXTime
    let elapsed = (\t -> round (t - t0) :: Int) <$> getPOSIXTime
        say what = elapsed >>= \t -> hPutStrLn stderr ("HOST SPOKE (serve) +" <> show t <> " s: " <> what)
        endpointIs ep = (== ep) <$> endpointOnSpoke env edgePub
    waitForSecs 120 "the loop to apply the spoke's document (the edge as the peer of wg-tun)" $ do
        (code, out, _) <- readProcessWithExitCode "podman" ["exec", env.envSpoke, "wg", "show", iface, "peers"] ""
        pure (code == ExitSuccess && lines out == [edgePub])
    spokePub <- trim <$> podmanOut ["exec", env.envSpoke, "wg", "show", iface, "public-key"]
    forM_ [env.envEdgeA, env.envEdgeB] $ \c ->
        podman ["exec", c, "wg", "set", iface, "peer", spokePub, "allowed-ips", "10.77.0.10/32"]
    assertEqual "WireGuard resolved the record to A" (ipA <> ":51820") =<< endpointOnSpoke env edgePub
    poke env
    waitForSecs 60 "a handshake with A" (handshook env env.envEdgeA)
    say "applied, handshake with A"

    -- fresh: the loop's checks ask no resolver
    q0 <- dnsQueries env
    threadDelay 60000000
    q1 <- dnsQueries env
    say ("DNS queries in 60 s of a fresh session: " <> show (q1 - q0))
    assertEqual "a fresh session asks no resolver" 0 (q1 - q0)

    -- A goes away; nothing is typed from here on
    podman ["exec", env.envEdgeA, "ip", "link", "del", iface]
    waitForSecs 240 "the spoke's session going stale" (maybe False (>= 140) <$> handshakeAge env edgePub)
    say "stale"
    -- stale, the record still on A: the loop looks it up and keeps A
    s0 <- dnsQueries env
    tS <- getPOSIXTime
    threadDelay 125000000
    s1 <- dnsQueries env
    tS' <- getPOSIXTime
    let staleQueries = s1 - s0
        staleWindow = round (tS' - tS) :: Int
    say ("DNS queries in " <> show staleWindow <> " s of a stale session, the record holding: " <> show staleQueries)
    assertEqual "the record still gives A: kept" (ipA <> ":51820") =<< endpointOnSpoke env edgePub
    assertBool ("the loop looked the name up while stale: " <> show staleQueries <> " queries") (staleQueries > 0)
    -- the loop's cap is 60 s between looks of a satisfied check; a lookup is
    -- one A and one AAAA query (two packets), so about 2 looks, 4 queries, in 125 s
    assertBool ("at most about one look a minute while stale: " <> show staleQueries <> " queries in " <> show staleWindow <> " s") (staleQueries <= 12)

    -- the record moves to B: the loop follows within one interval
    pointRecordAt env ipB
    tMove <- getPOSIXTime
    waitForSecs 90 "the loop to move the endpoint to B" (endpointIs (ipB <> ":51820"))
    tMoved <- getPOSIXTime
    say ("moved to B " <> show (round (tMoved - tMove) :: Int) <> " s after the record changed")
    poke env
    waitForSecs 60 "a handshake with B" (handshook env env.envEdgeB)
    rxB <- podmanOut ["exec", env.envEdgeB, "wg", "show", iface, "transfer"]
    assertBool ("B received from the spoke: " <> rxB) (case words rxB of [_, rx, _] -> maybe False (> (0 :: Int)) (readMaybe rx); _ -> False)

    -- a minute later nothing has put it back
    threadDelay 65000000
    assertEqual "still on B a minute later" (ipB <> ":51820") =<< endpointOnSpoke env edgePub
    serveAlive <- succeeds ["exec", env.envSpoke, "pgrep", "-f", "salmon-tunnel run serve"]
    assertBool "run serve is still running" serveAlive

    serveLog <- podmanOut ["exec", env.envSpoke, "cat", "/root/serve.log"]
    hPutStrLn stderr ("HOST SPOKE (serve), the log's follow lines:\n" <> unlines [take 300 l | l <- lines serveLog, edgeName `isInfixOf` l])
    spokeKey <- trim <$> podmanOut ["exec", env.envSpoke, "cat", spokeKeyPath]
    assertBool "the spoke's key is there" (length spokeKey == 44)
    assertBool "the serve log holds no byte of the spoke's private key" (not (spokeKey `isInfixOf` serveLog))
    assertBool "the loop ran the follow node (a done line for it in the log)" (any (\l -> ("follow " <> edgeName) `isInfixOf` l && take 9 l == "Done (Act") (lines serveLog))
  where
    trim = takeWhile (`notElem` ("\n\r" :: String))

-- | The spoke's DNS queries so far (packets to port 53 out of its namespace).
dnsQueries :: Env -> IO Int
dnsQueries env = do
    out <- podmanOut ["exec", env.envSpoke, "nft", "list", "chain", "inet", "salmon_hs_dns", "out"]
    case [n | l <- lines out, ("packets" : n : _) <- [dropWhile (/= "packets") (words l)]] of
        (n : _) | Just k <- readMaybe n -> pure k
        _ -> ioError (userError ("no DNS counter in the spoke: " <> out))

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
