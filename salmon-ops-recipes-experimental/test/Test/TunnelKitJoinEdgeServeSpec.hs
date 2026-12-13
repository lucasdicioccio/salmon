{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | The __salmon-binary kit__ ("SreBox.TunnelKitJoin", spec 7.11) __under
@run serve@__ against the __real edge directive__, with @kit-issue@ at the
other end, and a __revoke__ at the edge while the kit's loop runs (part 9 of
the join kit follow-ups). "Test.TunnelKitJoinServeSpec" ran the kit under
@run serve@ against edges made by hand; "Test.TunnelKitJoinEdgeSpec" ran it
under @run up@ against the real edge. This is the two together, with the
turnup file setting @edge.endpoint_name@, so the kit dials the edge by name
(a podman network alias) and its directive carries the follow node.

Set-up as in "Test.TunnelKitJoinEdgeSpec" (whose helpers it uses): the edge
image booted with systemd, the real edge directive with microdns, pebble's
wildcard and nginx; @kit-issue@ on a @--network none@ control container; the
service @nginx:alpine@ listening on @127.0.0.1:80@ only. The kit container's
__own command__ is spec 7.11's: @config kit-join ... > \/run\/kit.json &&
exec salmon-tunnel run serve --up-directive \/run\/kit.json --listen
\/run\/kit.sock@, stdin @\/dev\/null@, so nothing is typed into it.

The run: the loop applies the directive and the kit handshakes with the
edge by name; a client gets the loopback-only page over TLS through the
edge; __the revoke__: the edge directive without the peer (spec 5.3, what an
operator does by taking the peer out of the file and running @run up@): the
edge has no peer, the page is gone, the edge cannot reach the kit's address;
held until the kit's session is stale, with the loop still running, the
edge still the kit's one peer on the same endpoint (the kit cannot tell a
revoke from an outage); __the re-admission__: the edge directive with the
peer again, and, with nothing sent from the kit's side but its own
keepalive, the kit handshakes again and the page comes back. No output, the
directive or the serve log holds the kit's private key.

Needs what "Test.TunnelKitJoinEdgeSpec" needs, else skipped loudly.
-}
module Test.TunnelKitJoinEdgeServeSpec (tests) where

import Control.Concurrent (threadDelay)
import Control.Exception (SomeException, try)
import Control.Monad (forM_)
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Lazy as LByteString
import Data.List (isInfixOf)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Data.Time.Clock.POSIX (getPOSIXTime)
import System.Directory (createDirectoryIfMissing)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
import System.Posix.Files (setFileMode)
import System.Process (readProcessWithExitCode)
import Test.Tasty (TestTree, testGroup, withResource)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)
import Text.Read (readMaybe)

import SreBox.TunnelKitJoin (JoinDoc (..), parseJoin)
import SreBox.TunnelTurnup (edgeSpecOf, loadTunnel)
import Test.TunnelKitJoinEdgeSpec (
    Env (..),
    acquireWith,
    blogPeer,
    client,
    control,
    edgeCurl,
    kitKeyPath,
    nginxImage,
    podman,
    podmanOut,
    release,
    runEdge,
    succeeds,
    turnupFile,
    uniqueSuffix,
    waitForSecs,
 )
import Test.TunnelLayer2Spec (domain)

edgeName :: String
edgeName = "edge.l2.test"

tests :: TestTree
tests =
    testGroup
        "TunnelKitJoinEdgeServeSpec: the kernel kit under run serve against the real edge directive; a revoke and a re-admission"
        [ withResource (acquireWith "kjes" (Just edgeName)) release $ \getEnv ->
            testCase "Layer 2: the edge directive with endpoint_name, kit-issue, the kernel kit's run serve: the page; revoked at the edge until stale; re-admitted with nothing typed" $ do
                r <- getEnv
                case r of
                    Left why -> hPutStrLn stderr ("SKIPPED: " <> why <> "; this Layer 2 test needs it to run for real")
                    Right (env, _) -> serveAndRevoke env
        ]

serveAndRevoke :: Env -> IO ()
serveAndRevoke env = do
    let edgeIp = env.envEdgeIp
        work = env.envWork </> "work"
        blogDir = work </> "kits" </> "blog"
        named = ", \"endpoint_name\": \"" <> edgeName <> "\""
    writeFile (work </> "tunnel-empty.json") (turnupFile edgeIp named "")
    writeFile (work </> "tunnel-blog.json") (turnupFile edgeIp named blogPeer)
    emptyTunnel <- loaded (work </> "tunnel-empty.json")
    blogTunnel <- loaded (work </> "tunnel-blog.json")
    t0 <- getPOSIXTime
    let elapsed = (\t -> round (t - t0) :: Int) <$> getPOSIXTime
        say what = elapsed >>= \t -> hPutStrLn stderr ("KJES +" <> show t <> " s: " <> what)

    -- 1. the edge with no spoke, kit-issue, the edge with the kit
    say "edge, no spoke"
    runEdge env "edge-0" (edgeSpecOf emptyTunnel [])
    edgePub <- takeWhile (/= '\n') <$> podmanOut ["exec", env.envEdge, "wg", "show", "wg-tun", "public-key"]
    writeFile (work </> "kits" </> "edge.pub") (edgePub <> "\n")
    say "kit-issue"
    issueLog <- control env "salmon-tunnel config kit-issue --file /work/tunnel-blog.json --peer blog > /tmp/directive.json; salmon-tunnel run up < /tmp/directive.json 2>&1"
    privateKey <- ByteString.take 44 <$> ByteString.readFile (blogDir </> "private.key")
    assertEqual "private.key holds a WireGuard key" 44 (ByteString.length privateKey)
    kitPub <- Text.unpack . Text.strip . Text.decodeUtf8 <$> ByteString.readFile (blogDir </> "public.key")
    doc <- either (assertFailure . ("kit-issue's join.json is refused: " <>) . Text.unpack . Text.unlines) pure . parseJoin =<< LByteString.readFile (blogDir </> "join.json")
    assertEqual "join.json dials the edge's name" (Text.pack (edgeName <> ":51820")) doc.join_endpoint
    assertEqual "join.json's keepalive is the file's default" 25 doc.join_keepalive
    say "edge, with the blog kit"
    runEdge env "edge-1" (edgeSpecOf blogTunnel [("blog", Text.pack kitPub)])
    assertEqual "the kit's key is the edge's one peer" [kitPub] =<< wgOn env.envEdge "peers"

    -- 2. the loopback-only service, and the kit container whose own command is run serve
    say "loopback-only service, kit under run serve"
    token <- ("salmon-kjes-page-" <>) <$> uniqueSuffix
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
        , "-w", "/root"
        , "--entrypoint", "sh", env.envImage, "-c"
        , "salmon-tunnel config kit-join --join /run/tunnel/join.json --key-file " <> kitKeyPath <> " --name blog > /run/kit.json"
            <> " && exec salmon-tunnel run serve --up-directive /run/kit.json --listen /run/kit.sock > /root/serve.log 2>&1"
        ]
    let diagnose what = do
            (_, o, _) <- readProcessWithExitCode "podman" ["exec", env.envKit, "cat", "/root/serve.log"] ""
            hPutStrLn stderr ("KJES " <> what <> "; the serve log's tail:\n" <> unlines [take 300 l | l <- lastN 40 (lines o)])
        orDiagnose what act = try act >>= either (\(e :: SomeException) -> diagnose what >> assertFailure (show e)) pure
    orDiagnose "not applied" $
        waitForSecs 120 "the loop to apply the kit's directive (the edge as the kit's peer, on its address)" $ do
            ps <- wgOn' env.envKit "peers"
            ep <- endpointOnKit env edgePub
            pure (ps == Just [edgePub] && ep == edgeIp <> ":51820")
    orDiagnose "no handshake" $ waitForSecs 60 "a handshake between the kit and the edge" (handshookAtEdge env kitPub)
    say "applied by the loop, the edge dialled by name, handshake"
    chain <- (<>) <$> podmanOut ["exec", env.envEdge, "curl", "-sSf", "https://pebble:15000/roots/0"] <*> podmanOut ["exec", env.envEdge, "curl", "-sSf", "https://pebble:15000/intermediates/0"]
    writeFile (env.envWork </> "pebble-chain.pem") chain
    waitForSecs 60 "the page through the tunnel" ((token `isInfixOf`) <$> client env edgeIp "blog")
    seen <- client env edgeIp "blog"
    assertBool ("blog." <> domain <> " serves the loopback-only page through the edge and the kit under run serve: " <> seen) (("resolved=" <> edgeIp) `isInfixOf` seen && "code=200" `isInfixOf` seen)
    say "the page through the edge and the kit"

    -- 3. the revoke: the edge directive without the peer
    say "revoke: edge directive without blog"
    runEdge env "edge-2" (edgeSpecOf emptyTunnel [])
    assertEqual "no peer left at the edge" [] =<< wgOn env.envEdge "peers"
    revoked <- client env edgeIp "blog"
    assertBool ("the page is not served once the edge drops the kit: " <> revoked) (not (token `isInfixOf` revoked))
    (direct, _) <- edgeCurl env "8080" "3"
    assertBool ("the edge no longer reaches the kit's address: " <> show direct) (direct /= ExitSuccess)
    tRevoked <- getPOSIXTime
    orDiagnose "not stale" $ waitForSecs 300 "the kit's session going stale" (maybe False (>= 140) <$> handshakeAge env edgePub)
    tStale <- getPOSIXTime
    say ("the kit's session stale " <> show (round (tStale - tRevoked) :: Int) <> " s after the revoke")
    -- one more minute of the stale loop (the follow node looks the name up about once a minute)
    threadDelay 65000000
    alive <- succeeds ["exec", env.envKit, "pgrep", "-f", "salmon-tunnel run serve"]
    assertBool "run serve still runs while revoked" alive
    assertEqual "the kit keeps the edge as its one peer (its declaration is the kit's)" (Just [edgePub]) =<< wgOn' env.envKit "peers"
    assertEqual "the name still gives the edge: the endpoint is kept" (edgeIp <> ":51820") =<< endpointOnKit env edgePub
    stillGone <- client env edgeIp "blog"
    assertBool ("still no page while revoked: " <> stillGone) (not (token `isInfixOf` stillGone))

    -- 4. the re-admission: the edge directive with the peer again, nothing typed on the kit's side
    say "re-admission: edge directive with blog again"
    runEdge env "edge-3" (edgeSpecOf blogTunnel [("blog", Text.pack kitPub)])
    assertEqual "the kit's key is the edge's peer again" [kitPub] =<< wgOn env.envEdge "peers"
    tBack0 <- getPOSIXTime
    orDiagnose "not re-admitted" $ waitForSecs 120 "the kit handshaking with the edge again, on its own keepalive" (handshookAtEdge env kitPub)
    tBack1 <- getPOSIXTime
    say ("the kit handshook again " <> show (round (tBack1 - tBack0) :: Int) <> " s after the re-admission, nothing sent from its side but its keepalive")
    waitForSecs 60 "the page through the tunnel again" ((token `isInfixOf`) <$> client env edgeIp "blog")
    say "the page is back"

    -- 5. the loop is still the one that started; no output holds the key
    alive' <- succeeds ["exec", env.envKit, "pgrep", "-f", "salmon-tunnel run serve"]
    assertBool "run serve is still running" alive'
    serveLog <- podmanOut ["exec", env.envKit, "cat", "/root/serve.log"]
    directive <- podmanOut ["exec", env.envKit, "cat", "/run/kit.json"]
    containerOut <- (\(_, o, e) -> o <> e) <$> readProcessWithExitCode "podman" ["logs", env.envKit] ""
    let failed = [l | l <- lines serveLog, take 6 l == "Failed"]
    hPutStrLn stderr ("KJES the serve log: " <> show (length (lines serveLog)) <> " lines, " <> show (length failed) <> " Failed lines" <> concat ["\n  " <> take 200 l | l <- take 10 failed])
    assertBool "the directive names the key file" (kitKeyPath `isInfixOf` directive)
    assertBool "the directive follows the edge's name" (edgeName `isInfixOf` directive)
    forM_ [("kit-issue's output", issueLog), ("the directive", directive), ("the serve log", serveLog), ("the container's output", containerOut)] $ \(what, o) ->
        assertBool (what <> " holds no byte of the kit's private key") (not (ByteString.isInfixOf privateKey (Text.encodeUtf8 (Text.pack o))))
    t1 <- getPOSIXTime
    hPutStrLn stderr ("KJES the run took " <> show (round (t1 - t0) :: Int) <> " s")
  where
    loaded path = loadTunnel path >>= either (\e -> assertFailure ("the turnup file " <> path <> ": " <> e)) pure
    lastN n xs = drop (length xs - n) xs

-- | @wg show wg-tun WHAT@ in a container, one line per entry; fails the test when @wg@ does.
wgOn :: String -> String -> IO [String]
wgOn c what = lines <$> podmanOut ["exec", c, "wg", "show", "wg-tun", what]

-- | As 'wgOn', 'Nothing' when @wg@ fails (the interface not made yet).
wgOn' :: String -> String -> IO (Maybe [String])
wgOn' c what = do
    (code, out, _) <- readProcessWithExitCode "podman" ["exec", c, "wg", "show", "wg-tun", what] ""
    pure (if code == ExitSuccess then Just (lines out) else Nothing)

-- | The kit's endpoint for the edge's key, as @wg@ shows it ("" when none).
endpointOnKit :: Env -> String -> IO String
endpointOnKit env edgePub = do
    eps <- maybe [] id <$> wgOn' env.envKit "endpoints"
    pure (case [w | l <- eps, (k : w : _) <- [words l], k == edgePub] of (w : _) -> w; [] -> "")

-- | The edge saw a handshake from KITPUB (a non-zero latest handshake).
handshookAtEdge :: Env -> String -> IO Bool
handshookAtEdge env kitPub = do
    hs <- maybe [] id <$> wgOn' env.envEdge "latest-handshakes"
    pure (any (\l -> case words l of [k, h] -> k == kitPub && h /= "0"; _ -> False) hs)

-- | Seconds since the kit's last handshake with EDGEPUB, by the kit's clock.
handshakeAge :: Env -> String -> IO (Maybe Integer)
handshakeAge env edgePub = do
    (code, out, _) <- readProcessWithExitCode "podman" ["exec", env.envKit, "sh", "-c", "date +%s; wg show wg-tun latest-handshakes"] ""
    pure $ case (code, lines out) of
        (ExitSuccess, now : rest) -> do
            n <- readMaybe now
            h <- case [h | l <- rest, [k, h] <- [words l], k == edgePub] of (h : _) -> readMaybe h; [] -> Nothing
            if h == 0 then Nothing else Just (n - h)
        _ -> Nothing
