{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | A host spoke following its document __under systemd__, and its own
@run down@ ("SreBox.TunnelHost", the @host_follow@ directive; part 6 of the
tunnel's Layer 2 follow-ups).

Layer 0: the directive's JSON and seed, its refusals, the unit's argv, the
graph's order (the spoke's teardown under the unit), and the cache read the
teardown stands on ('Host.cachedSpoke'), signed and not, on a temporary
directory.

Layer 2: one container of the tunnel's Layer 2 image
(@localhost/salmon-tunnel-l2-edge:1@) __booted with systemd__ as its init,
in rootless podman, @--network none@ (so no network of its own and no host
port at all), @NET_ADMIN@ in its own user and network namespaces for kernel
WireGuard; the real @salmon-tunnel@ bind-mounted, and a directory registry
holding @nas.json@, the turnup's own host document for @nas@
('renderHostDocument' of 'readHostSpec'), signed for label @nas@ by an
Ed25519 key made in the test process. The run, all through
@salmon-tunnel config host-follow ... | salmon-tunnel run up|down@ inside the
container:

1. @run up@ installs and starts @salmon-tunnel-host-nas.service@ (enabled);
   the loop applies the document: @wg-tun@ with the edge as its one peer,
   the host's own 0600 key, the cache entry written;
2. a second @run up@ restarts nothing (the same @InvocationID@);
3. @podman restart@ (a reboot: same writable layer, new network namespace,
   so no interface): systemd starts the unit at boot and the loop puts the
   interface and the peer back;
4. the document removed from the registry (a revoke): the loop keeps what it
   applied;
5. @run down@: the unit is stopped, disabled and its file gone; the spoke the
   loop applied is walked down from the cache, though the registry no longer
   has it: no peer left, the interface, the key and the packages kept; the
   state directory gone;
6. a second @run down@ succeeds and changes nothing.

No output, unit file or journal line holds the host's private key.

Needs, else skipped loudly (reported as passing): @podman@, the image
(@SALMON_TEST_TUNNEL_EDGE_IMAGE@), and @salmon-tunnel@
(@SALMON_TEST_TUNNEL_BIN@, else the PATH, where cabal puts it). It pulls
nothing and builds nothing.
-}
module Test.TunnelHostFollowSpec (tests) where

import Control.Concurrent (threadDelay)
import Control.Exception (SomeException, try)
import Control.Monad (forM_, unless, void, when)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString.Lazy as LByteString
import Data.Foldable (toList)
import Data.List (isInfixOf)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Data.Time.Clock.POSIX (getPOSIXTime)
import qualified Options.Applicative as Opt
import Options.Generic (ParseRecord (..))
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, doesFileExist, findExecutable, getTemporaryDirectory, removeDirectoryRecursive, removeFile)
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
import System.IO.Temp (createTempDirectory, withSystemTempDirectory)
import System.Posix.Process (getProcessID)
import System.Process (readProcessWithExitCode)
import Test.Tasty (TestTree, testGroup, withResource)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)

import Salmon.Actions.Follow (Document (..), Entry (..))
import qualified Salmon.Actions.Follow as Follow
import qualified Salmon.Actions.Follow.Signature as Signature
import Salmon.Builtin.Extension
import qualified Salmon.Builtin.Nodes.Systemd as Systemd
import Salmon.Op.Actions (Act (..))
import Salmon.Op.Configure (Configure (..))
import qualified Salmon.Op.Dag as Dag
import Salmon.Op.Ref (Ref, mkRef)
import qualified SreBox.TunnelHost as Host
import SreBox.TunnelTurnup
import qualified SreBox.WireGuardMesh as Mesh

tests :: TestTree
tests =
    testGroup
        "TunnelHostFollowSpec: a host spoke under systemd, and its run down"
        [ testGroup "Layer 0" layer0
        , layer2
        ]

-------------------------------------------------------------------------------
-- Layer 0

edgeKey :: Text
edgeKey = "HIgo9xNzJMWLKASShiTqIybxZ0U3wGLiUeJ1PKf8ykw="

nasKey :: Text
nasKey = "bmFzLXB1YmxpYy1rZXktYnl0ZXMtMDEyMzQ1Njc4OTA="

-- | A turnup file with one host peer, @nas@; the state directory under @\/etc\/wireguard@ (AppArmor's @wg@ profile).
tunnelFile :: LByteString.ByteString
tunnelFile =
    LByteString.fromStrict . Text.encodeUtf8 . Text.unlines $
        [ "{"
        , "  \"name\": \"tun\","
        , "  \"domain\": \"tun.example.test\","
        , "  \"acme\": {\"email\": \"ops@example.test\"},"
        , "  \"edge\": {\"ssh\": {\"host\": \"192.0.2.1\", \"user\": \"root\"}, \"state_dir\": \"/etc/wireguard/salmon-tunnel-tun\"},"
        , "  \"kits_dir\": \"kits\","
        , "  \"hosts_dir\": \"hosts\","
        , "  \"peers\": ["
        , "    {\"name\": \"nas\", \"kind\": \"host\", \"address\": \"10.77.0.10\", \"public_key\": \"" <> nasKey <> "\","
        , "     \"routes\": [{\"name\": \"photos\", \"port\": 8080}]}"
        , "  ]"
        , "}"
        ]

tunnel :: Tunnel
tunnel = either error withDefaults (parseTunnel tunnelFile)

nasSpec :: Mesh.HostSpec
nasSpec = either (error . show) id (hostSpecOf tunnel edgeKey [] "nas")

-- | The host's directive as @config@ would make it.
directive :: Host.HostFollow
directive = (Host.hostFollow "nas" "/srv/hosts" (Just "/srv/hosts.pub")){Host.follow_base_seconds = Just 5}

parseSeed :: [String] -> Maybe Seed
parseSeed = Opt.getParseResult . Opt.execParserPure Opt.defaultPrefs (Opt.info parseRecord mempty)

foldOp :: Op -> Dag.Dag Extension
foldOp o = Dag.foldDag Dag.sameRepresentative (evalDeps o)

-- | Every ref a ref stands on, itself included.
below :: Dag.Dag Extension -> Ref -> Set.Set Ref
below dag = go Set.empty . pure
  where
    go seen [] = seen
    go seen (r : rest)
        | r `Set.member` seen = go seen rest
        | otherwise = go (Set.insert r seen) (toList (Map.findWithDefault mempty r (Dag.dagDependencies dag)) <> rest)

nodeOf :: Dag.Dag Extension -> Ref -> Extension
nodeOf dag r = maybe (error ("no node " <> show r)) (\a -> a.extension) (Map.lookup r (Dag.dagNodes dag))

layer0 :: [TestTree]
layer0 =
    [ testCase "the seed, the directive's JSON, an unknown key refused" $ do
        case parseSeed ["host-follow", "--peer", "nas", "--registry", "/srv/hosts", "--follow-key", "/srv/hosts.pub", "--follow-base", "5"] of
            Just (SeedHostFollow "nas" "/srv/hosts" (Just "/srv/hosts.pub") (Just 5) Nothing) -> pure ()
            _ -> assertFailure "host-follow seed"
        case parseSeed ["host-follow", "--peer", "nas", "--registry", "https://example.test/hosts"] of
            Just (SeedHostFollow "nas" "https://example.test/hosts" Nothing Nothing Nothing) -> pure ()
            _ -> assertFailure "host-follow seed without a key"
        let d = DirHostFollow directive
        assertEqual "round trip" (Right d) (Aeson.eitherDecode (Aeson.encode d))
        let bare = DirHostFollow (Host.hostFollow "nas" "/srv/hosts" Nothing)
        assertEqual "round trip, no key" (Right bare) (Aeson.eitherDecode (Aeson.encode bare))
        let txt = Text.decodeUtf8 (LByteString.toStrict (Aeson.encode bare))
        assertBool (Text.unpack txt) ("\"state_dir\":\"/var/lib/salmon-tunnel-host/nas\"" `Text.isInfixOf` txt)
        assertBool (Text.unpack txt) (not ("follow_key" `Text.isInfixOf` txt) && not ("follow_base_seconds" `Text.isInfixOf` txt))
        assertBool "unknown key" (either (const True) (const False) (Aeson.eitherDecode "{\"host_follow\":{\"peer\":\"nas\",\"registry\":\"/r\",\"state_dir\":\"/s\",\"extra\":1}}" :: Either String Directive))
    , testCase "the unit: the loop's argv, system scope, enabled, restarted on failure" $ do
        assertEqual "unit" "salmon-tunnel-host-nas.service" (Host.hostServeUnit directive)
        assertEqual
            "argv"
            ["run", "serve", "--follow", "/srv/hosts", "--label", "nas", "--follow-key", "nas=/srv/hosts.pub", "--follow-base", "5", "--follow-cache", "/var/lib/salmon-tunnel-host/nas/cache", "--listen", "/var/lib/salmon-tunnel-host/nas/serve.sock"]
            (Host.hostServeArgs directive)
        assertEqual
            "argv, no key, default schedule"
            ["run", "serve", "--follow", "/srv/hosts", "--label", "nas", "--follow-cache", "/var/lib/salmon-tunnel-host/nas/cache", "--listen", "/var/lib/salmon-tunnel-host/nas/serve.sock"]
            (Host.hostServeArgs (Host.hostFollow "nas" "/srv/hosts" Nothing))
        let rendered = Systemd.render_config (Host.hostServeUnitConfig directive)
        forM_
            [ "ExecStart=/var/lib/salmon-tunnel-host/nas/salmon-tunnel run serve --follow /srv/hosts --label nas --follow-key nas=/srv/hosts.pub --follow-base 5 --follow-cache /var/lib/salmon-tunnel-host/nas/cache --listen /var/lib/salmon-tunnel-host/nas/serve.sock"
            , "Restart=on-failure"
            , "WantedBy=multi-user.target"
            , "User=root"
            ]
            $ \l -> assertBool (Text.unpack l <> " in\n" <> Text.unpack rendered) (l `elem` Text.lines rendered)
    , testCase "refusals" $ do
        assertEqual "a good directive" [] (Host.hostFollowProblems directive)
        let refused why h = assertBool (why <> ": " <> show (Host.hostFollowProblems h)) (not (null (Host.hostFollowProblems h)))
        refused "a peer name with a capital" directive{Host.follow_peer = "Nas"}
        refused "a peer name starting with a hyphen" directive{Host.follow_peer = "-nas"}
        refused "a relative registry directory" directive{Host.follow_registry = "hosts"}
        refused "a registry with a space" directive{Host.follow_registry = "/srv/my hosts"}
        refused "a registry with a %" directive{Host.follow_registry = "https://example.test/%2Fhosts"}
        refused "an empty registry" directive{Host.follow_registry = ""}
        refused "a relative key" directive{Host.follow_key = Just "hosts.pub"}
        refused "a relative state directory" directive{Host.follow_state_dir = "state"}
        refused "a base of 0" directive{Host.follow_base_seconds = Just 0}
        refused "a socket too long" directive{Host.follow_state_dir = "/" <> replicate 100 'x'}
        assertEqual "a URL registry" [] (Host.hostFollowProblems directive{Host.follow_registry = "https://example.test/hosts"})
        -- a password in the registry's URL: refused, and never quoted (feature 0e61b420)
        forM_
            [ "https://user:s3cr3tpw@example.test/hosts"
            , "http://:s3cr3tpw@example.test/hosts"
            , "git+https://user:s3cr3tpw@example.test/hosts.git#main:hosts"
            , "git+ssh://git:s3cr3tpw@example.test/srv/hosts.git#main:hosts"
            , "s3://user:s3cr3tpw@bucket/hosts"
            , "https://user:s3cr3tpw@example.test/my hosts"
            ]
            $ \reg -> do
                let ps = Host.hostFollowProblems directive{Host.follow_registry = reg}
                assertBool (Text.unpack reg <> ": " <> show ps) (any ("carries a password" `Text.isInfixOf`) ps)
                assertBool (Text.unpack reg <> " quoted: " <> show ps) (not (any ("s3cr3tpw" `Text.isInfixOf`) ps))
                let refusedDag = foldOp (Host.hostFollowOp spokeOp directive{Host.follow_registry = reg})
                forM_ (Map.elems (Dag.dagNodes refusedDag)) $ \n -> do
                    assertBool "help" (not ("s3cr3tpw" `Text.isInfixOf` n.extension.help))
                    assertBool "notes" (not (any ("s3cr3tpw" `Text.isInfixOf`) n.extension.notes))
                    r <- try n.extension.up
                    case r of
                        Left (e :: SomeException) -> assertBool (show e) (not ("s3cr3tpw" `isInfixOf` show e))
                        Right () -> assertFailure "a registry with a password: up did not fail"
        assertEqual
            "the password redacted"
            (Just "git+https://user:REDACTED@example.test/hosts.git#main:hosts")
            (Host.registryWithoutPassword "git+https://user:s3cr3tpw@example.test/hosts.git#main:hosts")
        forM_
            [ "https://user@example.test/hosts"
            , "git+ssh://git@example.test/srv/hosts.git#main:hosts"
            , "git+git@example.test:/srv/hosts.git#main:hosts"
            , "https://example.test:8443/hosts"
            , "https://example.test/hosts?a=b:c@d"
            ]
            $ \reg -> do
                assertEqual (Text.unpack reg) Nothing (Host.registryWithoutPassword reg)
                assertEqual (Text.unpack reg) [] (Host.hostFollowProblems directive{Host.follow_registry = reg})
        -- refused in the graph too: a node that fails at up naming them
        let dag = foldOp (Host.hostFollowOp spokeOp directive{Host.follow_peer = "Nas"})
        assertEqual "one node" 1 (Map.size (Dag.dagNodes dag))
        r <- try (mapM_ (\n -> n.extension.up) (Map.elems (Dag.dagNodes dag)))
        case r of
            Left (e :: SomeException) -> assertBool (show e) ("peer name" `isInfixOf` show e)
            Right () -> assertFailure "a refused directive's up did not fail"
    , testCase "config host-follow: paths made absolute, a key that does not load refused" $
        withSystemTempDirectory "salmon-tunnel-host-follow" $ \dir -> do
            key <- Signature.generateKeyPair
            Signature.writeKeyPair (dir </> "hosts") key
            d <- runConfigure configure (SeedHostFollow "nas" (Text.pack (dir </> "hosts-dir")) (Just (dir </> "hosts.pub")) Nothing Nothing)
            case d of
                DirHostFollow h -> do
                    assertEqual "key" (Just (dir </> "hosts.pub")) h.follow_key
                    assertEqual "state" "/var/lib/salmon-tunnel-host/nas" h.follow_state_dir
                _ -> assertFailure "not a host_follow directive"
            missing <- try (runConfigure configure (SeedHostFollow "nas" "/srv/hosts" (Just (dir </> "absent.pub")) Nothing Nothing))
            case missing of
                Left (e :: SomeException) -> assertBool (show e) ("--follow-key" `isInfixOf` show e)
                Right _ -> assertFailure "a missing key was not refused"
            -- the private half is not a public key: refused, and nothing of it printed
            private <- try (runConfigure configure (SeedHostFollow "nas" "/srv/hosts" (Just (dir </> "hosts")) Nothing Nothing))
            jwk <- LByteString.readFile (dir </> "hosts")
            d <- case Aeson.decode jwk of
                Just (Aeson.Object o) | Just (Aeson.String x) <- KeyMap.lookup "d" o -> pure x
                _ -> assertFailure "the JWK has no d member"
            case private of
                Left (e :: SomeException) -> do
                    assertBool (show e) ("private key" `isInfixOf` show e)
                    assertBool "the refusal holds the private half" (not (Text.unpack d `isInfixOf` show e))
                Right _ -> assertFailure "a private key given as --follow-key was accepted"
            bad <- try (runConfigure configure (SeedHostFollow "Nas" "/srv/hosts" Nothing Nothing Nothing))
            case bad of
                Left (e :: SomeException) -> assertBool (show e) ("peer name" `isInfixOf` show e)
                Right _ -> assertFailure "a bad peer name was not refused"
            withPassword <- try (runConfigure configure (SeedHostFollow "nas" "https://user:s3cr3tpw@example.test/hosts" Nothing Nothing Nothing))
            case withPassword of
                Left (e :: SomeException) -> do
                    assertBool (show e) ("carries a password" `isInfixOf` show e)
                    assertBool (show e) (not ("s3cr3tpw" `isInfixOf` show e))
                Right _ -> assertFailure "a registry URL with a password was not refused"
    , testCase "the graph: the unit stands on the spoke's teardown, the binary's copy and the directories" $ do
        let dag = foldOp (Host.hostFollowOp spokeOp directive)
            top = mkRef "tunnel-host-follow" ("nas" :: Text)
            teardown = mkRef "tunnel-host-spoke-teardown" ("nas" :: Text)
            restart = mkRef "tunnel-edge-restart-if-stale" ("salmon-tunnel-host-nas.service" :: Text)
            binary = mkRef "tunnel-edge-serve-binary" ("/var/lib/salmon-tunnel-host/nas/salmon-tunnel" :: FilePath)
            cacheDir = mkRef "directory" ("/var/lib/salmon-tunnel-host/nas/cache" :: FilePath)
            stateDir = mkRef "directory" ("/var/lib/salmon-tunnel-host/nas" :: FilePath)
            refs = Map.keysSet (Dag.dagNodes dag)
        forM_ [top, teardown, restart, binary, cacheDir, stateDir] $ \r ->
            assertBool (show r <> " in " <> show [(k, (nodeOf dag k).help) | k <- Set.toList refs]) (r `Set.member` refs)
        let services = [r | r <- Set.toList refs, teardown `Set.member` below dag r, r /= teardown, r `notElem` [top, restart]]
        assertBool ("something stands on the teardown: " <> show services) (not (null services))
        assertBool "the teardown stands on the cache directory" (cacheDir `Set.member` below dag teardown)
        assertBool "the cache directory stands on the state directory" (stateDir `Set.member` below dag cacheDir)
        assertBool "the restart guard stands on the teardown" (teardown `Set.member` below dag restart)
        -- none of the spoke's own nodes: those are the loop's
        assertBool "no WireGuard node" (null [r | r <- Set.toList refs, "wg" `isInfixOf` show r])
        let watched = (nodeOf dag restart).notes
        forM_ ["/etc/systemd/system/salmon-tunnel-host-nas.service", "/var/lib/salmon-tunnel-host/nas/salmon-tunnel", "/srv/hosts.pub"] $ \f ->
            assertBool (Text.unpack f <> " watched: " <> show watched) (("watches " <> f) `elem` watched)
    , testCase "the cache the teardown reads: absent, signed, under another key, tampered, unsigned" $
        withSystemTempDirectory "salmon-tunnel-host-cache" $ \dir -> do
            key <- Signature.generateKeyPair
            other <- Signature.generateKeyPair
            Signature.writeKeyPair (dir </> "hosts") key
            Signature.writeKeyPair (dir </> "other") other
            let h = directive{Host.follow_state_dir = dir </> "state", Host.follow_key = Just (dir </> "hosts.pub")}
                cache = (Host.hostPaths h).host_cache
                lbl = either (error . Text.unpack) id (Follow.mkLabel "nas")
                doc = renderHostDocument tunnel nasSpec
                put bytes = Follow.writeCache cache lbl (Follow.Cached "x" (Follow.digestOf bytes) bytes)
            absent <- Host.cachedSpoke h
            assertEqual "no cache entry: nothing to name" (Right Nothing) absent
            signed <- either (error . Text.unpack) id <$> signHostDocument key "nas" doc
            put signed
            r1 <- Host.cachedSpoke h
            assertEqual "the signed document's spoke" (Right (Just nasSpec)) r1
            assertEqual "the same as the document's" (Right nasSpec) (Host.spokeOfDocument doc)
            byOther <- either (error . Text.unpack) id <$> signHostDocument other "nas" doc
            put byOther
            r2 <- Host.cachedSpoke h
            assertBool ("signed by another key: " <> show r2) (either (const True) (const False) r2)
            forLabel <- either (error . Text.unpack) id <$> signHostDocument key "web" doc
            put forLabel
            r3 <- Host.cachedSpoke h
            assertBool ("signed for another label: " <> show r3) (either (const True) (const False) r3)
            Follow.writeCache cache lbl (Follow.Cached "x" (Follow.digestOf doc) signed)
            r4 <- Host.cachedSpoke h
            assertBool ("a digest that does not match: " <> show r4) (either (const True) (const False) r4)
            put doc
            r5 <- Host.cachedSpoke h{Host.follow_key = Nothing}
            assertEqual "unsigned, no key" (Right (Just nasSpec)) r5
            r6 <- Host.cachedSpoke h
            assertBool ("unsigned under a key: " <> show r6) (either (const True) (const False) r6)
            let two = Aeson.encode (Document "x" [SeedDirective (Aeson.toJSON (DirSpoke nasSpec)), SeedWords ["x"]] Nothing)
            assertBool "two seeds" (either (const True) (const False) (Host.spokeOfDocument two))
            let notSpoke = Aeson.encode (Document "x" [SeedDirective (Aeson.object ["edge" Aeson..= ("x" :: Text)])] Nothing)
            assertBool "not a spoke" (either (const True) (const False) (Host.spokeOfDocument notSpoke))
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
    , envHost :: String
    }

type Resource = Either String (Env, IO ())

layer2 :: TestTree
layer2 =
    withResource acquire release $ \getEnv ->
        testGroup
            "Layer 2 (a systemd container)"
            [ testCase "host-follow: the unit at boot, a revoke, run down from the cache" $ do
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
            dir <- createTempDirectory tmp "salmon-tunnel-host-follow"
            let env = Env b image dir ("salmon-hf-host-" <> suffix)
                stop = do
                    void (readProcessWithExitCode "podman" ["rm", "-f", "-t", "1", env.envHost] "")
                    present <- doesDirectoryExist env.envDir
                    when present (removeDirectoryRecursive env.envDir)
            started <- try (setUp env)
            case started of
                Left (e :: SomeException) -> do
                    stop
                    ioError (userError ("setting up the host-follow Layer 2 test failed: " <> show e))
                Right () -> pure (Right (env, stop))
        _ -> pure (Left "no salmon-tunnel binary (SALMON_TEST_TUNNEL_BIN or `salmon-tunnel` on PATH)")

release :: Resource -> IO ()
release (Right (_, stop)) = stop
release (Left _) = pure ()

-- | The signing key and the signed document for @nas@ in the registry, then the host booted with systemd.
setUp :: Env -> IO ()
setUp env = do
    let hosts = env.envDir </> "hosts"
    createDirectoryIfMissing True hosts
    key <- Signature.generateKeyPair
    Signature.writeKeyPair (env.envDir </> "signing") key
    signed <- either (ioError . userError . Text.unpack) pure =<< signHostDocument key "nas" (renderHostDocument tunnel nasSpec)
    LByteString.writeFile (hosts </> "nas.json") signed
    podman
        [ "run", "-d", "--name", env.envHost, "--network", "none", "--cap-add", "NET_ADMIN"
        , "-v", env.envTunnel <> ":/usr/local/bin/salmon-tunnel:ro,Z"
        , "-v", hosts <> ":/srv/hosts:ro,Z"
        , "-v", env.envDir </> "signing.pub" <> ":/srv/hosts.pub:ro,Z"
        , env.envImage
        ]
    waitSystemd env

waitSystemd :: Env -> IO ()
waitSystemd env =
    waitForSecs 60 "the host's systemd" $ do
        (_, out, _) <- readProcessWithExitCode "podman" ["exec", env.envHost, "systemctl", "is-system-running"] ""
        pure (trim out `elem` ["running", "degraded"])

following :: Env -> IO ()
following env = do
    let run base = do
            (code, out, err) <-
                readProcessWithExitCode
                    "podman"
                    [ "exec", env.envHost, "sh", "-c"
                    , "salmon-tunnel config host-follow --peer nas --registry /srv/hosts --follow-key /srv/hosts.pub --follow-base 5 | salmon-tunnel run " <> base
                    ]
                    ""
            hPutStrLn stderr ("HOST FOLLOW run " <> base <> ": exit " <> show code)
            pure (code, out <> err)
        expectOk label (code, o) =
            unless (code == ExitSuccess) $
                assertFailure ("run " <> label <> " failed: " <> unlines [take 600 l | l <- lines o, any (`isInfixOf` l) ["Failed", "Blocked", "stderr", "rror", "denied", "refused"]])
        onHost args = podmanOut (["exec", env.envHost] <> args)
        property p = trim <$> onHost ["systemctl", "show", "-P", p, unit]
        peers = lines <$> onHost ["wg", "show", iface, "peers"]
        peersNow = do
            (code, out, _) <- readProcessWithExitCode "podman" ["exec", env.envHost, "wg", "show", iface, "peers"] ""
            pure (if code == ExitSuccess then lines out else [])
        edgePub = Text.unpack edgeKey
        cacheFile = "/var/lib/salmon-tunnel-host/nas/cache/nas.applied.json"

    -- 1. up: the unit installed, enabled and started; the loop applies the document
    r1 <- run "up"
    expectOk "up (1)" r1
    active1 <- property "ActiveState"
    assertEqual "the unit is active" "active" active1
    enabled <- trim <$> onHost ["systemctl", "is-enabled", unit]
    assertEqual "the unit is enabled" "enabled" enabled
    waitForSecs 60 "the loop applying the document" ((== [edgePub]) <$> peersNow)
    endpoints <- onHost ["wg", "show", iface, "endpoints"]
    assertBool ("the edge's address: " <> endpoints) ((edgePub <> "\t192.0.2.1:51820") `isInfixOf` endpoints)
    addr <- onHost ["ip", "-4", "-o", "address", "show", "dev", iface]
    assertBool ("the host's tunnel address: " <> addr) ("10.77.0.10/" `isInfixOf` addr)
    keyMode <- trim <$> onHost ["stat", "-c", "%a", hostKeyPath]
    assertEqual "the host made its own private key, 0600" "600" keyMode
    void (onHost ["test", "-f", cacheFile])
    invocation1 <- property "InvocationID"
    journal1 <- onHost ["journalctl", "-u", unit, "--no-pager", "-o", "cat"]
    assertBool ("the loop says it applied the document: " <> lastLines journal1) ("follow: nas id=salmon-tunnel tun nas" `isInfixOf` journal1 && "1 seed(s) up" `isInfixOf` journal1)

    -- 2. again: nothing restarted
    r2 <- run "up"
    expectOk "up (2)" r2
    invocation2 <- property "InvocationID"
    assertEqual "the unit was not restarted" invocation1 invocation2

    -- 3. a reboot: a new network namespace (no interface); systemd starts the unit, the loop puts it back
    pid1 <- property "MainPID"
    podman ["restart", "-t", "5", env.envHost]
    waitSystemd env
    pid3 <- property "MainPID"
    invocation3 <- property "InvocationID"
    assertBool "a new activation of the unit after the reboot" (invocation3 /= invocation1)
    hPutStrLn stderr ("HOST FOLLOW reboot: the loop's pid " <> pid1 <> " then " <> pid3)
    waitForSecs 90 "the loop re-applying after the reboot" ((== [edgePub]) <$> peersNow)
    active3 <- property "ActiveState"
    assertEqual "the unit is active after the reboot" "active" active3

    -- 4. the document revoked from the registry: the loop keeps what it applied
    removeFile (env.envDir </> "hosts" </> "nas.json")
    threadDelay (15 * 1000000)
    peers4 <- peers
    assertEqual "the loop kept the link" [edgePub] peers4
    journal4 <- onHost ["journalctl", "-u", unit, "--no-pager", "-o", "cat"]
    assertBool ("the loop saw the document go: " <> lastLines journal4) ("follow: document for nas is gone; its last declarations stay in force" `isInfixOf` journal4)

    -- 5. down: the unit goes, then the spoke walked down from the cache
    r5 <- run "down"
    expectOk "down" r5
    load5 <- property "LoadState"
    assertEqual "the unit is gone" "not-found" load5
    (unitFile, _, _) <- readProcessWithExitCode "podman" ["exec", env.envHost, "test", "-e", "/etc/systemd/system/" <> unit] ""
    assertEqual "its file is removed" (ExitFailure 1) unitFile
    (wants, _, _) <- readProcessWithExitCode "podman" ["exec", env.envHost, "test", "-L", "/etc/systemd/system/multi-user.target.wants/" <> unit] ""
    assertEqual "no wants link left" (ExitFailure 1) wants
    peers5 <- peers
    assertEqual "no peer left (from the cache: the registry has no document)" [] peers5
    void (onHost ["ip", "link", "show", iface])
    keyAfter <- trim <$> onHost ["stat", "-c", "%a", hostKeyPath]
    assertEqual "the private key is kept" "600" keyAfter
    forM_ ["wireguard-tools", "iproute2", "nftables"] $ \pkg -> do
        st <- onHost ["dpkg-query", "-W", "-f", "${Status}", pkg]
        assertEqual (pkg <> " is still installed") "install ok installed" (trim st)
    (stateDir, _, _) <- readProcessWithExitCode "podman" ["exec", env.envHost, "test", "-e", "/var/lib/salmon-tunnel-host/nas"] ""
    assertEqual "the state directory is removed" (ExitFailure 1) stateDir
    void (onHost ["test", "-d", "/var/lib/salmon-tunnel-host"])

    -- 6. down again: nothing to do, and no failure
    r6 <- run "down"
    expectOk "down (2)" r6

    -- no secret anywhere it could have been printed
    hostKey <- trim <$> onHost ["cat", hostKeyPath]
    assertEqual "the host's key is a WireGuard key" 44 (length hostKey)
    journal <- onHost ["journalctl", "--no-pager", "-o", "cat"]
    forM_ (zip [1 :: Int ..] [snd r1, snd r2, snd r5, snd r6, journal]) $ \(i, o) ->
        assertBool ("output " <> show i <> " holds the host's private key") (not (hostKey `isInfixOf` o))
    private <- LByteString.readFile (env.envDir </> "signing")
    case Aeson.decode private of
        Just (Aeson.Object o) | Just (Aeson.String d) <- KeyMap.lookup "d" o ->
            forM_ (zip [1 :: Int ..] [snd r1, snd r2, snd r5, snd r6, journal]) $ \(i, out) ->
                assertBool ("output " <> show i <> " holds the signing key") (not (Text.unpack d `isInfixOf` out))
        _ -> assertFailure "the signing key has no d member"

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
