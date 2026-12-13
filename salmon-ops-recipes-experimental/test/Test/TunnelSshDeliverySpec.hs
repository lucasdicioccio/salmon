{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Layer 2: the turnup reaching a __host spoke over ssh__ (part 5 of the
turnup follow-ups), against a throwaway sshd in a rootless podman
container. Nothing binds a host port, nothing touches the host's WireGuard,
routes or nftables, and no ssh runs from the machine running the test: the
control machine is a container too, so neither ssh nor rsync ever reads the
operator's @~\/.ssh@.

Two containers of the ssh image ('sshImage', built from
@test\/tunnel-l2\/Containerfile.ssh@ on the tunnel's Layer 2 image) on a
podman network of the test's own:

* __the host__: @sshd -D -e@ with a host key the test generated, the login
  @salmon@ (passwordless sudo) with the test's public key as its only
  authorized key, and @NET_ADMIN@ in its own user namespace, for kernel
  WireGuard.
* __the control machine__: the real @salmon-tunnel@ bind-mounted, the
  test's temporary directory at @\/work@ (the tunnel file, the client key,
  the known-hosts file pinning the host's key, @kits\/edge.pub@).

The run, all through @salmon-tunnel config host-push --file F --peer nas |
salmon-tunnel run up|down@ in the control container: the first @run up@
uploads the binary over rsync and applies the host's spoke directive under
sudo there (interface, address, the edge as its one peer, at the edge's
address); a second changes nothing; with a known-hosts file pinning another
key, ssh refuses before anything is uploaded; @run down@ removes the host's
link to the edge and keeps its interface, private key and packages, and a
last @run up@ puts the link back. No output holds
the host's private key or the client's.

The edge is not there: only its public key is (a key pair made by @wg@ in
the control container, as the read-back would have written it), so no
handshake happens. That the host then reaches an edge is
"Test.TunnelLayer2Spec"'s (step 14b, with the same spoke directive).

Needs, else skipped loudly (reported as passing): @podman@, the image
('sshImage', @SALMON_TEST_TUNNEL_SSH_IMAGE@), and @salmon-tunnel@
(@SALMON_TEST_TUNNEL_BIN@, else the PATH, where cabal puts it). It pulls
nothing and builds nothing.
-}
module Test.TunnelSshDeliverySpec (tests) where

import Control.Concurrent (threadDelay)
import Control.Exception (SomeException, try)
import Control.Monad (forM_, unless, void, when)
import Data.List (isInfixOf)
import Data.Maybe (isJust)
import Data.Time.Clock.POSIX (getPOSIXTime)
import System.Directory (doesDirectoryExist, doesFileExist, findExecutable, getTemporaryDirectory, removeDirectoryRecursive)
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
import System.IO.Temp (createTempDirectory)
import System.Posix.Process (getProcessID)
import System.Process (readProcessWithExitCode)
import Test.Tasty (TestTree, testGroup, withResource)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)

sshImage :: String
sshImage = "localhost/salmon-tunnel-l2-ssh:1"

iface :: String
iface = "wg-tun"

-- | Under @\/etc\/wireguard@ for the host's AppArmor @wg@ profile (see "Test.TunnelLayer2Spec").
stateDir :: String
stateDir = "/etc/wireguard/salmon-tunnel-tun"

-- | Where the spoke directive keeps the host's private key (the mesh's key path is the edge's state layout).
hostKeyPath :: String
hostKeyPath = stateDir <> "/wireguard/private.key"

-- | A WireGuard public key that stands for the host's in the file: the host's view never reads its own.
nasKeyInFile :: String
nasKeyInFile = "bmFzLXB1YmxpYy1rZXktYnl0ZXMtMDEyMzQ1Njc4OTA="

data Env = Env
    { envTunnel :: FilePath
    , envImage :: String
    , envDir :: FilePath
    , envNet :: String
    , envHost :: String
    , envCtl :: String
    }

tests :: TestTree
tests =
    withResource acquire release $ \getEnv ->
        testGroup
            "TunnelSshDeliverySpec: a host spoke over ssh (Layer 2, a throwaway sshd)"
            [ testCase "host-push: up over ssh, again unchanged, refused under another pinned key, down" $ do
                r <- getEnv
                case r of
                    Left why -> hPutStrLn stderr ("SKIPPED: " <> why <> "; this Layer 2 test needs it to run for real")
                    Right (env, _) -> delivering env
            ]

type Resource = Either String (Env, IO ())

acquire :: IO Resource
acquire = do
    hasPodman <- isJust <$> findExecutable "podman"
    image <- maybe sshImage id <$> lookupEnv "SALMON_TEST_TUNNEL_SSH_IMAGE"
    fromEnv <- lookupEnv "SALMON_TEST_TUNNEL_BIN"
    tunnel <- maybe (findExecutable "salmon-tunnel") (pure . Just) fromEnv
    tunnelOk <- maybe (pure False) doesFileExist tunnel
    imageOk <- if hasPodman then succeeds ["image", "exists", image] else pure False
    case tunnel of
        _ | not hasPodman -> pure (Left "`podman` not found on PATH")
        _
            | not imageOk ->
                pure (Left ("the image " <> image <> " is not built (podman build --pull=never -t " <> sshImage <> " -f salmon-ops-recipes-experimental/test/tunnel-l2/Containerfile.ssh salmon-ops-recipes-experimental/test/tunnel-l2, after the edge image)"))
        Just bin | tunnelOk -> do
            suffix <- uniqueSuffix
            tmp <- getTemporaryDirectory
            dir <- createTempDirectory tmp "salmon-tunnel-ssh-delivery"
            let name what = "salmon-sd-" <> what <> "-" <> suffix
                env = Env bin image dir (name "net") (name "host") (name "ctl")
                stop = do
                    forM_ [env.envCtl, env.envHost] $ \c ->
                        void (readProcessWithExitCode "podman" ["rm", "-f", "-t", "1", c] "")
                    void (readProcessWithExitCode "podman" ["network", "rm", "-f", env.envNet] "")
                    -- files the containers made in /work are owned by subordinate ids
                    void (readProcessWithExitCode "podman" ["unshare", "rm", "-rf", env.envDir] "")
                    present <- doesDirectoryExist env.envDir
                    when present (removeDirectoryRecursive env.envDir)
            started <- try (setUp env)
            case started of
                Left (e :: SomeException) -> do
                    stop
                    ioError (userError ("setting up the ssh delivery Layer 2 test failed: " <> show e))
                Right () -> pure (Right (env, stop))
        _ -> pure (Left "no salmon-tunnel binary (SALMON_TEST_TUNNEL_BIN or `salmon-tunnel` on PATH)")

release :: Resource -> IO ()
release (Right (_, stop)) = stop
release (Left _) = pure ()

{- | The keys (in a throwaway container: none on this machine's ssh
tools), the tunnel file, then the host's sshd and the control container,
and a wait until the control container logs in.
-}
setUp :: Env -> IO ()
setUp env = do
    podman ["network", "create", env.envNet]
    let work = env.envDir <> ":/work:Z"
    podman
        [ "run", "--rm", "--network", "none", "-v", work, "--entrypoint", "sh", env.envImage, "-c"
        , "set -e; cd /work; umask 077"
            <> "; ssh-keygen -q -t ed25519 -N '' -C salmon-tunnel-test-client -f id"
            <> "; ssh-keygen -q -t ed25519 -N '' -C salmon-tunnel-test-host -f hostkey"
            <> "; ssh-keygen -q -t ed25519 -N '' -C salmon-tunnel-test-other -f otherkey"
            <> "; cp id.pub authorized_keys; chmod 644 authorized_keys"
            <> "; echo \"" <> env.envHost <> " $(cut -d' ' -f1,2 hostkey.pub)\" > known_hosts"
            <> "; echo \"" <> env.envHost <> " $(cut -d' ' -f1,2 otherkey.pub)\" > other_known_hosts"
            <> "; mkdir -p kits; wg genkey | wg pubkey > kits/edge.pub"
        ]
    writeFile (env.envDir </> "tunnel.json") (tunnelFile env "known_hosts")
    writeFile (env.envDir </> "tunnel-other.json") (tunnelFile env "other_known_hosts")
    podman
        [ "run", "-d", "--name", env.envHost, "--network", env.envNet, "--cap-add", "NET_ADMIN"
        , "-v", env.envDir </> "hostkey" <> ":/etc/ssh/ssh_host_ed25519_key:ro,Z"
        , "-v", env.envDir </> "authorized_keys" <> ":/home/salmon/.ssh/authorized_keys:ro,Z"
        , env.envImage
        ]
    podman
        [ "run", "-d", "--name", env.envCtl, "--network", env.envNet
        , "-v", work
        , "-v", env.envTunnel <> ":/usr/local/bin/salmon-tunnel:ro,Z"
        , "--entrypoint", "sleep", env.envImage, "infinity"
        ]
    waitForSecs 30 "sshd answering the control container" $
        (\(code, _, _) -> code == ExitSuccess)
            <$> readProcessWithExitCode
                "podman"
                ["exec", env.envCtl, "ssh", "-F", "/dev/null", "-i", "/work/id", "-o", "IdentitiesOnly=yes", "-o", "UserKnownHostsFile=/work/known_hosts", "-o", "BatchMode=yes", "-o", "ConnectTimeout=3", "salmon@" <> env.envHost, "true"]
                ""

{- | The turnup file: an edge reached over ssh at TEST-NET-1 (never
reached here), and one host peer @nas@ reached over ssh at the host
container under the test's key and the given known-hosts file. Paths are
relative to the file, as an operator writes them.
-}
tunnelFile :: Env -> String -> String
tunnelFile env knownHosts =
    unlines
        [ "{"
        , "  \"name\": \"tun\","
        , "  \"domain\": \"tun.example.test\","
        , "  \"acme\": {\"email\": \"ops@example.test\"},"
        , "  \"edge\": {\"ssh\": {\"host\": \"192.0.2.1\", \"user\": \"root\"}, \"state_dir\": \"" <> stateDir <> "\"},"
        , "  \"kits_dir\": \"kits\","
        , "  \"hosts_dir\": \"hosts\","
        , "  \"peers\": ["
        , "    {\"name\": \"nas\", \"kind\": \"host\", \"address\": \"10.77.0.10\", \"public_key\": \"" <> nasKeyInFile <> "\","
        , "     \"routes\": [{\"name\": \"photos\", \"port\": 8080}],"
        , "     \"ssh\": {\"host\": \"" <> env.envHost <> "\", \"user\": \"salmon\", \"identity\": \"id\", \"known_hosts\": \"" <> knownHosts <> "\"}}"
        , "  ]"
        , "}"
        ]

-------------------------------------------------------------------------------

delivering :: Env -> IO ()
delivering env = do
    edgePub <- trim <$> readFile (env.envDir </> "kits" </> "edge.pub")
    let push file base = do
            (code, out, err) <-
                readProcessWithExitCode
                    "podman"
                    ["exec", "-w", "/work", env.envCtl, "sh", "-c", "salmon-tunnel config host-push --file /work/" <> file <> " --peer nas | salmon-tunnel run " <> base]
                    ""
            hPutStrLn stderr ("SSH DELIVERY " <> file <> " run " <> base <> ": exit " <> show code)
            pure (code, out <> err)
        expectOk label (code, o) =
            unless (code == ExitSuccess) $
                assertFailure ("run " <> label <> " failed: " <> unlines [take 600 l | l <- lines o, any (`isInfixOf` l) ["Failed", "Blocked", "stderr", "rror", "denied", "refused"]])
        onHost args = podmanOut (["exec", env.envHost] <> args)

    -- 1. up: the binary uploaded, the spoke applied under sudo
    r1 <- push "tunnel.json" "up"
    expectOk "up (1)" r1
    peers1 <- lines <$> onHost ["wg", "show", iface, "peers"]
    assertEqual "the edge is the host's one peer" [edgePub] peers1
    endpoints <- onHost ["wg", "show", iface, "endpoints"]
    assertBool ("the edge's address: " <> endpoints) ((edgePub <> "\t192.0.2.1:51820") `isInfixOf` endpoints)
    addr <- onHost ["ip", "-4", "-o", "address", "show", "dev", iface]
    assertBool ("the host's tunnel address: " <> addr) ("10.77.0.10/" `isInfixOf` addr)
    -- rsync keeps the source's mode under the remote umask (0775 from a cabal build here)
    uploaded <- onHost ["stat", "-c", "%U %s", "/home/salmon/tmp/salmon-tunnel"]
    localSize <- trim <$> podmanOut ["exec", env.envCtl, "stat", "-L", "-c", "%s", "/usr/local/bin/salmon-tunnel"]
    assertEqual "the upload: the login's, the same size" ("salmon " <> localSize) (trim uploaded)
    void (onHost ["su", "salmon", "-c", "test -x /home/salmon/tmp/salmon-tunnel"])
    tmpOwner <- trim <$> onHost ["stat", "-c", "%U", "/home/salmon/tmp"]
    assertEqual "~/tmp, made by the login over ssh" "salmon" tmpOwner
    keyMode <- trim <$> onHost ["stat", "-c", "%a", hostKeyPath]
    assertEqual "the host made its own private key, 0600" "600" keyMode

    -- 2. again: nothing to do, the same peer
    r2 <- push "tunnel.json" "up"
    expectOk "up (2)" r2
    peers2 <- lines <$> onHost ["wg", "show", iface, "peers"]
    assertEqual "unchanged" peers1 peers2

    -- 3. a known-hosts file pinning another key: ssh refuses, nothing is uploaded
    void (onHost ["rm", "/home/salmon/tmp/salmon-tunnel"])
    (code3, out3) <- push "tunnel-other.json" "up"
    assertBool "run up under another pinned key did not fail" (code3 /= ExitSuccess)
    assertBool
        ("ssh did not say the host key changed: " <> unlines (take 20 [l | l <- lines out3, "ssh" `isInfixOf` l || "HOST" `isInfixOf` l]))
        (any (`isInfixOf` out3) ["REMOTE HOST IDENTIFICATION HAS CHANGED", "Host key verification failed"])
    (gone, _, _) <- readProcessWithExitCode "podman" ["exec", env.envHost, "test", "-e", "/home/salmon/tmp/salmon-tunnel"] ""
    assertEqual "nothing was uploaded" (ExitFailure 1) gone

    -- 4. down: the host's link to the edge goes; its interface and key stay
    r4 <- push "tunnel.json" "down"
    expectOk "down" r4
    peers4 <- onHost ["wg", "show", iface, "peers"]
    assertEqual "no peer left" "" (trim peers4)
    keyAfter <- trim <$> onHost ["stat", "-c", "%a", hostKeyPath]
    assertEqual "the private key is kept" "600" keyAfter
    void (onHost ["ip", "link", "show", iface])
    -- no package is removed (the mesh's deb nodes ran apt-get remove before spokeOp)
    forM_ ["wireguard-tools", "iproute2", "nftables"] $ \pkg -> do
        st <- onHost ["dpkg-query", "-W", "-f", "${Status}", pkg]
        assertEqual (pkg <> " is still installed") "install ok installed" (trim st)

    -- 5. up again after down: the link comes back
    r5 <- push "tunnel.json" "up"
    expectOk "up (after down)" r5
    peers5 <- lines <$> onHost ["wg", "show", iface, "peers"]
    assertEqual "the edge is back" [edgePub] peers5

    -- no secret in what any run printed
    hostKey <- trim <$> onHost ["cat", hostKeyPath]
    clientKey <- readFile (env.envDir </> "id")
    let clientKeyBody = concat (filter (not . ("-----" `isInfixOf`)) (lines clientKey))
    assertEqual "the host's key is a WireGuard key" 44 (length hostKey)
    forM_ (zip [1 :: Int ..] [snd r1, snd r2, out3, snd r4, snd r5]) $ \(i, o) -> do
        assertBool ("run " <> show i <> " printed the host's private key") (not (hostKey `isInfixOf` o))
        assertBool ("run " <> show i <> " printed the client's private key") (null clientKeyBody || not (take 40 clientKeyBody `isInfixOf` o))
  where
    trim = takeWhile (`notElem` ("\n\r" :: String))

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
                threadDelay 500000 >> go
    go

uniqueSuffix :: IO String
uniqueSuffix = do
    pid <- getProcessID
    t <- getPOSIXTime
    pure (show pid <> "-" <> show (floor (t * 1000) `mod` (100000000 :: Integer)))
