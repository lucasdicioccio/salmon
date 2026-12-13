{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | Layer 2: the turnup's own @run up@ and @run down@ with @edge.ssh@
(part 6 of the turnup follow-ups, feature 2b268f83), every machine a
rootless podman container on a network of the test's own. Nothing binds a
host port, nothing touches the host's WireGuard, nginx, routes or nftables
(each container has its own network namespace), and no ssh runs from the
machine running the test: the control machine is a container too, so neither
ssh nor rsync reads the operator's @~\/.ssh@. Every key is generated per run
and both host keys are pinned in a known-hosts file of the test's own.

Four containers of the ssh image ('sshImage', @test\/tunnel-l2\/Containerfile.ssh@)
and pebble with its directory shim ("Test.TunnelLayer2Spec"'s 'startAcme'):

* __the edge__: booted with systemd (@\/sbin\/init@), @NET_ADMIN@ in its
  own user namespace, sshd from the image's socket unit on port 22 with
  a host key the test generated, the login @salmon@ (passwordless sudo).
  Nothing of salmon's is in it: the turnup uploads the binary and microdns.
* __the host__ @nas@: @sshd -D -e -p 2222@ (a non-22 port, pinned as
  @[nas]:2222@), @NET_ADMIN@; it makes its own WireGuard key before the
  run and only the public half goes in the turnup file.
* __the control machine__: the real @salmon-tunnel@ and microdns
  bind-mounted, the test's directory at @\/work@ (the turnup file, the
  client key, the known-hosts file).

The run, all through @salmon-tunnel config --file F | salmon-tunnel
run up|down@ in the control container:

1. __up__: @~\/tmp@ made over ssh, the binary and microdns uploaded over
   rsync, the edge directive run there under sudo (kernel WireGuard,
   microdns from the upload, the wildcard from pebble, nginx), the edge's
   public key read back over ssh into @kits\/edge.pub@, then the host's
   spoke delivered over ssh on port 2222. The host and the edge complete a
   WireGuard handshake; microdns answers for the host's route.
2. __again__: succeeds; microdns is not restarted.
3. __a new microdns upload__ (the same binary with one byte appended, from
   another path): installed, and the running microdns restarted once onto
   it, still answering.
4. __down__: the host's link to the edge goes (its interface, key and
   packages stay), then the edge's teardown over ssh: interface, nft table,
   microdns and its installed copy, serve unit gone; the edge's WireGuard
   key and ACME account and the upload stay; @kits\/edge.pub@ stays.

No output holds the edge's, the host's or the client's private key.

Needs, else skipped loudly (reported as passing): @podman@ and @openssl@,
the images ('sshImage', @SALMON_TEST_TUNNEL_SSH_IMAGE@; pebble, as
"Test.TunnelLayer2Spec"; @nginx:alpine@), @salmon-tunnel@
(@SALMON_TEST_TUNNEL_BIN@, else the PATH) and @microdns@
(@SALMON_TEST_MICRODNS@, else the PATH). It pulls nothing and builds nothing.
-}
module Test.TunnelTurnupSshSpec (tests) where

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

import Test.TunnelLayer2Spec (domain, startAcme)

sshImage :: String
sshImage = "localhost/salmon-tunnel-l2-ssh:1"

-- | Not 2.10: see "Test.AcmeMicrodnsSpec".
pebbleImage :: String
pebbleImage = "ghcr.io/letsencrypt/pebble:2.9.0"

nginxImage :: String
nginxImage = "docker.io/library/nginx:alpine"

iface :: String
iface = "wg-tun"

-- | Under @\/etc\/wireguard@ for the host's AppArmor @wg@ profile (see "Test.TunnelLayer2Spec").
stateDir :: String
stateDir = "/etc/wireguard/salmon-tunnel-tun"

-- | The WireGuard private key, on the edge and on the host alike (the mesh's key path is the edge's layout).
wgKeyPath :: String
wgKeyPath = stateDir <> "/wireguard/private.key"

-- | Where the edge installs an uploaded microdns ('Edge.microdnsInstallPath').
installedMicrodns :: String
installedMicrodns = stateDir <> "/bin/microdns"

-- | The login's home on the edge: the uploads land under its @tmp@.
home :: String
home = "/home/salmon"

hostSshPort :: Int
hostSshPort = 2222

data Env = Env
    { envTunnel :: FilePath
    , envMicrodns :: FilePath
    , envImage :: String
    , envDir :: FilePath
    , envNet :: String
    , envEdge :: String
    , envHost :: String
    , envCtl :: String
    , envEdgeIp :: String
    , envHostPub :: String
    }

tests :: TestTree
tests =
    withResource acquire release $ \getEnv ->
        testGroup
            "TunnelTurnupSshSpec: the turnup's run up and run down, the edge and a host over ssh (Layer 2)"
            [ testCase "up over ssh (uploads, edge, read-back, host on port 2222), again, a new microdns restarts it, down" $ do
                r <- getEnv
                case r of
                    Left why -> hPutStrLn stderr ("SKIPPED: " <> why <> "; this Layer 2 test needs it to run for real")
                    Right (env, _) -> turnup env
            ]

type Resource = Either String (Env, IO ())

acquire :: IO Resource
acquire = do
    hasPodman <- isJust <$> findExecutable "podman"
    hasOpenssl <- isJust <$> findExecutable "openssl"
    image <- maybe sshImage id <$> lookupEnv "SALMON_TEST_TUNNEL_SSH_IMAGE"
    pebble <- maybe pebbleImage id <$> lookupEnv "SALMON_TEST_PEBBLE_IMAGE"
    tunnel <- binary "SALMON_TEST_TUNNEL_BIN" "salmon-tunnel"
    microdns <- binary "SALMON_TEST_MICRODNS" "microdns"
    missing <-
        if hasPodman
            then fmap concat (mapM (\i -> (\ok -> [i | not ok]) <$> succeeds ["image", "exists", i]) [image, pebble, nginxImage])
            else pure []
    case (tunnel, microdns, missing) of
        _ | not hasPodman -> pure (Left "`podman` not found on PATH")
        _ | not hasOpenssl -> pure (Left "`openssl` not found on PATH")
        (_, _, i : _)
            | i == image -> pure (Left ("the image " <> image <> " is not built (podman build --pull=never -t " <> sshImage <> " -f salmon-ops-recipes-experimental/test/tunnel-l2/Containerfile.ssh salmon-ops-recipes-experimental/test/tunnel-l2, after the edge image)"))
            | otherwise -> pure (Left ("the image " <> i <> " is not pulled"))
        (Left why, _, _) -> pure (Left why)
        (_, Left why, _) -> pure (Left why)
        (Right bin, Right mdns, []) -> do
            suffix <- uniqueSuffix
            tmp <- getTemporaryDirectory
            dir <- createTempDirectory tmp "salmon-tunnel-turnup-ssh"
            let name what = "salmon-ts-" <> what <> "-" <> suffix
                env0 = Env bin mdns image dir (name "net") (name "edge") (name "host") (name "ctl") "" ""
                pebbleC = name "pebble"
                shimC = name "shim"
                stop = do
                    forM_ [env0.envCtl, env0.envHost, shimC, pebbleC, env0.envEdge] $ \c -> do
                        (code, _, _) <- readProcessWithExitCode "podman" ["rm", "-f", "-t", "1", c] ""
                        when (code /= ExitSuccess) $ void (readProcessWithExitCode "podman" ["rm", "-f", "-t", "1", c] "")
                    void (readProcessWithExitCode "podman" ["network", "rm", "-f", env0.envNet] "")
                    -- files the containers made in /work are owned by subordinate ids
                    void (readProcessWithExitCode "podman" ["unshare", "rm", "-rf", env0.envDir] "")
                    present <- doesDirectoryExist env0.envDir
                    when present (removeDirectoryRecursive env0.envDir)
            started <- try (setUp env0 pebble pebbleC shimC)
            case started of
                Left (e :: SomeException) -> do
                    logs <- concat <$> mapM (\c -> (\(_, o, er) -> "\n--- " <> c <> "\n" <> o <> er) <$> readProcessWithExitCode "podman" ["logs", "--tail", "30", c] "") [pebbleC, shimC, env0.envHost]
                    stop
                    ioError (userError ("setting up the turnup-over-ssh Layer 2 test failed: " <> show e <> logs))
                Right env -> pure (Right (env, stop))
  where
    binary var name = do
        fromEnv <- lookupEnv var
        found <- maybe (findExecutable name) (pure . Just) fromEnv
        case found of
            Nothing -> pure (Left ("no " <> name <> " binary (" <> var <> " or `" <> name <> "` on PATH)"))
            Just path -> do
                ok <- doesFileExist path
                pure (if ok then Right path else Left (var <> "=" <> path <> " does not exist"))

release :: Resource -> IO ()
release (Right (_, stop)) = stop
release (Left _) = pure ()

{- | The client and host keys (in a throwaway container: none on this
machine's ssh tools), the edge (booted) and the CA, the host and its own
WireGuard key, the control container, the known-hosts file pinning both
host keys, the turnup file, and a wait until the control container logs in
to both.
-}
setUp :: Env -> String -> String -> String -> IO Env
setUp env0 pebbleImg pebbleC shimC = do
    podman ["network", "create", env0.envNet]
    let work = env0.envDir <> ":/work:Z"
    podman
        [ "run", "--rm", "--network", "none", "-v", work, "--entrypoint", "sh", env0.envImage, "-c"
        , "set -e; cd /work; umask 077"
            <> "; ssh-keygen -q -t ed25519 -N '' -C salmon-tunnel-test-client -f id"
            <> "; ssh-keygen -q -t ed25519 -N '' -C salmon-tunnel-test-edge -f edgekey"
            <> "; ssh-keygen -q -t ed25519 -N '' -C salmon-tunnel-test-host -f hostkey"
            <> "; cp id.pub authorized_keys; chmod 644 authorized_keys"
        ]
    let keys which = ["-v", env0.envDir </> which <> ":/etc/ssh/ssh_host_ed25519_key:ro,Z", "-v", env0.envDir </> "authorized_keys" <> ":" <> home <> "/.ssh/authorized_keys:ro,Z"]
    -- the edge: systemd as pid 1, sshd from the image's socket unit
    podman (["run", "-d", "--name", env0.envEdge, "--network", env0.envNet, "--cap-add", "NET_ADMIN"] <> keys "edgekey" <> [env0.envImage, "/sbin/init"])
    waitForSecs 90 "the edge's systemd" $ do
        (_, out, _) <- readProcessWithExitCode "podman" ["exec", env0.envEdge, "systemctl", "is-system-running"] ""
        pure (takeWhile (/= '\n') out `elem` ["running", "degraded"])
    edgeIp <- trim <$> podmanOut ["inspect", "-f", "{{range .NetworkSettings.Networks}}{{.IPAddress}}{{end}}", env0.envEdge]
    when (null edgeIp) $ ioError (userError "the edge has no address on the test network")
    startAcme pebbleImg env0.envDir env0.envNet env0.envEdge edgeIp pebbleC shimC
    -- the host: sshd on a non-22 port only
    podman (["run", "-d", "--name", env0.envHost, "--network", env0.envNet, "--network-alias", "nas", "--cap-add", "NET_ADMIN"] <> keys "hostkey" <> [env0.envImage, "/usr/sbin/sshd", "-D", "-e", "-p", show hostSshPort])
    -- its own WireGuard key, where its spoke directive looks for it; only the public half leaves it
    hostPub <- trim <$> podmanOut ["exec", env0.envHost, "sh", "-c", "set -e; umask 077; mkdir -p " <> stateDir <> "/wireguard; wg genkey > " <> wgKeyPath <> "; wg pubkey < " <> wgKeyPath]
    podman
        [ "run", "-d", "--name", env0.envCtl, "--network", env0.envNet
        , "-v", work
        , "-v", env0.envTunnel <> ":/usr/local/bin/salmon-tunnel:ro,Z"
        , "-v", env0.envMicrodns <> ":/opt/microdns:ro,Z"
        , "--entrypoint", "sleep", env0.envImage, "infinity"
        ]
    -- pinned host keys: the edge at its address on 22, the host by name on its port
    podman
        [ "exec", "-w", "/work", env0.envCtl, "sh", "-c"
        , "set -e; echo \"" <> edgeIp <> " $(cut -d' ' -f1,2 edgekey.pub)\" > known_hosts"
            <> "; echo \"[nas]:" <> show hostSshPort <> " $(cut -d' ' -f1,2 hostkey.pub)\" >> known_hosts"
        ]
    let env = env0{envEdgeIp = edgeIp, envHostPub = hostPub}
    writeFile (env.envDir </> "tunnel.json") (tunnelFile env "/opt/microdns")
    writeFile (env.envDir </> "tunnel-2.json") (tunnelFile env "/root/microdns-2")
    forM_ [(edgeIp, "22"), ("nas", show hostSshPort)] $ \(target, port) ->
        waitForSecs 60 ("sshd on " <> target <> " answering the control container") $
            (\(code, _, _) -> code == ExitSuccess)
                <$> readProcessWithExitCode
                    "podman"
                    ["exec", env.envCtl, "ssh", "-F", "/dev/null", "-i", "/work/id", "-p", port, "-o", "IdentitiesOnly=yes", "-o", "UserKnownHostsFile=/work/known_hosts", "-o", "BatchMode=yes", "-o", "ConnectTimeout=3", "salmon@" <> target, "true"]
                    ""
    pure env

{- | The turnup file: the edge over ssh at its address (so its public
address defaults to it) on port 22, microdns uploaded from MICRODNS (a path
in the control container); one host peer @nas@ with its own key, reached
over ssh on port 2222. Paths for the keys are relative to the file. No route
is probed (the control container does not resolve through microdns).
-}
tunnelFile :: Env -> String -> String
tunnelFile env microdns =
    unlines
        [ "{"
        , "  \"name\": \"tun\","
        , "  \"domain\": \"" <> domain <> "\","
        , "  \"acme\": {\"directory\": \"https://acmeshim/\", \"email\": \"ops@" <> domain <> "\"},"
        , "  \"edge\": {\"ssh\": {\"host\": \"" <> env.envEdgeIp <> "\", \"user\": \"salmon\", \"identity\": \"id\", \"known_hosts\": \"known_hosts\"},"
        , "           \"state_dir\": \"" <> stateDir <> "\", \"microdns_upload\": \"" <> microdns <> "\"},"
        , "  \"subnet\": \"10.77.0.0/24\","
        , "  \"kits_dir\": \"kits\","
        , "  \"hosts_dir\": \"hosts\","
        , "  \"peers\": ["
        , "    {\"name\": \"nas\", \"kind\": \"host\", \"address\": \"10.77.0.10\", \"public_key\": \"" <> env.envHostPub <> "\","
        , "     \"routes\": [{\"name\": \"nas\", \"port\": 2342}],"
        , "     \"ssh\": {\"host\": \"nas\", \"port\": " <> show hostSshPort <> ", \"user\": \"salmon\", \"identity\": \"id\", \"known_hosts\": \"known_hosts\"}}"
        , "  ]"
        , "}"
        ]

-------------------------------------------------------------------------------

turnup :: Env -> IO ()
turnup env = do
    let run file base = do
            t0 <- getPOSIXTime
            (code, out, err) <-
                readProcessWithExitCode
                    "podman"
                    ["exec", "-w", "/work", env.envCtl, "sh", "-c", "set -e; salmon-tunnel config --file /work/" <> file <> " > /tmp/directive.json; salmon-tunnel run " <> base <> " < /tmp/directive.json"]
                    ""
            t1 <- getPOSIXTime
            hPutStrLn stderr ("TURNUP OVER SSH " <> file <> " run " <> base <> ": " <> show code <> " in " <> show (round (t1 - t0) :: Int) <> "s")
            pure (code, out <> err)
        expectOk label (code, o) =
            unless (code == ExitSuccess) $
                assertFailure ("run " <> label <> " failed: " <> unlines (case [take 600 l | l <- lines o, any (`isInfixOf` l) ["Failed", "Blocked", "stderr", "rror", "denied", "refused"]] of [] -> map (take 600) (lastN 20 (lines o)); ls -> ls))
        onEdge args = podmanOut (["exec", env.envEdge] <> args)
        onHost args = podmanOut (["exec", env.envHost] <> args)
        microdnsPid = trim <$> onEdge ["systemctl", "show", "-p", "MainPID", "--value", "salmon-microdns.service"]
        sha where_ path = takeWhile (/= ' ') <$> podmanOut ["exec", where_, "sha256sum", path]
        answersFor name = do
            (_, out, _) <- readProcessWithExitCode "podman" ["exec", env.envCtl, "dig", "+short", "+time=2", "+tries=1", "@" <> env.envEdgeIp, name <> "." <> domain, "A"] ""
            pure (trim out)

    -- 1. the turnup's run up: uploads, the edge directive, the read-back, the host's spoke on port 2222
    r1 <- run "tunnel.json" "up"
    expectOk "up (1)" r1
    edgePub <- trim <$> onEdge ["wg", "show", iface, "public-key"]
    readBack <- trim <$> readFile (env.envDir </> "kits" </> "edge.pub")
    assertEqual "kits/edge.pub is the edge's key, read back over ssh" edgePub readBack
    forM_ ["salmon-tunnel", "microdns"] $ \f -> do
        owner <- trim <$> onEdge ["stat", "-c", "%U", home </> "tmp" </> f]
        assertEqual ("tmp/" <> f <> " uploaded by the login") "salmon" owner
    uploadSha <- sha env.envCtl "/opt/microdns"
    installedSha <- sha env.envEdge installedMicrodns
    assertEqual "the installed microdns is the upload" uploadSha installedSha
    active <- trim <$> onEdge ["systemctl", "is-active", "salmon-microdns.service"]
    assertEqual "microdns runs" "active" active
    cert <- onEdge ["openssl", "x509", "-in", stateDir </> "acme/cert/wildcard.pem", "-noout", "-issuer", "-ext", "subjectAltName"]
    assertBool ("the edge holds a wildcard from pebble: " <> cert) (("DNS:*." <> domain) `isInfixOf` cert && "Pebble" `isInfixOf` cert)
    edgePeers <- lines <$> onEdge ["wg", "show", iface, "peers"]
    assertEqual "the host is the edge's one peer" [env.envHostPub] edgePeers
    hostPeers <- lines <$> onHost ["wg", "show", iface, "peers"]
    assertEqual "the edge is the host's one peer" [edgePub] hostPeers
    endpoints <- onHost ["wg", "show", iface, "endpoints"]
    assertBool ("the host dials the edge's address: " <> endpoints) ((edgePub <> "\t" <> env.envEdgeIp <> ":51820") `isInfixOf` endpoints)
    waitForSecs 40 "a WireGuard handshake between the host and the edge" $ do
        (_, out, _) <- readProcessWithExitCode "podman" ["exec", env.envHost, "wg", "show", iface, "latest-handshakes"] ""
        pure (case words out of [_, ts] -> ts /= "0"; _ -> False)
    waitForSecs 20 "microdns answering for the host's route" ((== env.envEdgeIp) <$> answersFor "nas")
    pid1 <- microdnsPid

    -- 2. again: succeeds, microdns is not restarted
    r2 <- run "tunnel.json" "up"
    expectOk "up (2)" r2
    pid2 <- microdnsPid
    assertEqual "a second run up leaves microdns running as it was" pid1 pid2

    -- 3. a new microdns upload: installed, and the running microdns restarted onto it
    void (podmanOut ["exec", env.envCtl, "sh", "-c", "cp /opt/microdns /root/microdns-2 && printf '\\n' >> /root/microdns-2"])
    newSha <- sha env.envCtl "/root/microdns-2"
    assertBool "the new upload differs" (newSha /= uploadSha)
    r3 <- run "tunnel-2.json" "up"
    expectOk "up (a new microdns)" r3
    installed3 <- sha env.envEdge installedMicrodns
    assertEqual "the new upload is installed" newSha installed3
    running3 <- sha env.envEdge "/opt/rundir/microdns/bin/microdns"
    assertEqual "microdns's unit runs a copy of the new upload" newSha running3
    pid3 <- microdnsPid
    assertBool ("microdns was restarted (MainPID " <> pid2 <> " then " <> pid3 <> ")") (pid3 /= pid2 && pid3 /= "0")
    waitForSecs 20 "the restarted microdns answering" ((== env.envEdgeIp) <$> answersFor "nas")
    r3b <- run "tunnel-2.json" "up"
    expectOk "up (the new microdns, again)" r3b
    pid3b <- microdnsPid
    assertEqual "restarted once: the next pass leaves it" pid3 pid3b

    -- what stays through run down, to compare
    edgeKey <- trim <$> onEdge ["cat", wgKeyPath]
    hostKey <- trim <$> onHost ["cat", wgKeyPath]
    account <- onEdge ["sha256sum", stateDir </> "acme/account/account.jwk"]

    -- 4. the turnup's run down: the host's link, then the edge's teardown over ssh
    r4 <- run "tunnel-2.json" "down"
    expectOk "down" r4
    hostPeers4 <- trim <$> onHost ["wg", "show", iface, "peers"]
    assertEqual "the host has no peer left" "" hostPeers4
    hostKey4 <- trim <$> onHost ["cat", wgKeyPath]
    assertEqual "the host keeps its key" hostKey hostKey4
    forM_ ["wireguard-tools", "iproute2", "nftables"] $ \pkg -> do
        st <- onHost ["dpkg-query", "-W", "-f", "${Status}", pkg]
        assertEqual (pkg <> " is still installed on the host") "install ok installed" (trim st)
    noLink <- not <$> succeeds ["exec", env.envEdge, "ip", "link", "show", iface]
    assertBool "the edge's interface is gone" noLink
    noTable <- not <$> succeeds ["exec", env.envEdge, "nft", "list", "table", "inet", "tunnel_tun"]
    assertBool "the edge's nft table is gone" noTable
    microdnsAfter <- trim <$> podmanOut' ["exec", env.envEdge, "systemctl", "is-active", "salmon-microdns.service"]
    assertBool ("microdns no longer runs: " <> microdnsAfter) (microdnsAfter /= "active")
    serveAfter <- trim <$> podmanOut' ["exec", env.envEdge, "systemctl", "is-active", "salmon-tunnel-tun.service"]
    assertBool ("the serve unit no longer runs: " <> serveAfter) (serveAfter /= "active")
    noCopy <- not <$> succeeds ["exec", env.envEdge, "test", "-e", installedMicrodns]
    assertBool "the installed microdns is removed" noCopy
    void (onEdge ["test", "-f", home </> "tmp/microdns"])
    edgeKey4 <- trim <$> onEdge ["cat", wgKeyPath]
    assertEqual "the edge keeps its WireGuard key" edgeKey edgeKey4
    account4 <- onEdge ["sha256sum", stateDir </> "acme/account/account.jwk"]
    assertEqual "the edge keeps its ACME account" account account4
    kept <- doesFileExist (env.envDir </> "kits" </> "edge.pub")
    assertBool "kits/edge.pub is kept" kept

    -- no secret in what any run printed
    clientKey <- readFile (env.envDir </> "id")
    let clientKeyBody = concat (filter (not . ("-----" `isInfixOf`)) (lines clientKey))
    forM_ [("edge", edgeKey), ("host", hostKey)] $ \(who, k) -> assertEqual ("the " <> who <> "'s key is a WireGuard key") 44 (length k)
    forM_ (zip [1 :: Int ..] (map snd [r1, r2, r3, r3b, r4])) $ \(i, o) -> do
        assertBool ("run " <> show i <> " printed the edge's private key") (not (edgeKey `isInfixOf` o))
        assertBool ("run " <> show i <> " printed the host's private key") (not (hostKey `isInfixOf` o))
        assertBool ("run " <> show i <> " printed the client's private key") (null clientKeyBody || not (take 40 clientKeyBody `isInfixOf` o))

-------------------------------------------------------------------------------
-- helpers

lastN :: Int -> [a] -> [a]
lastN n xs = drop (length xs - n) xs

trim :: String -> String
trim = takeWhile (`notElem` ("\n\r" :: String))

podman :: [String] -> IO ()
podman args = void (podmanOut args)

podmanOut :: [String] -> IO String
podmanOut args = do
    (code, out, err) <- readProcessWithExitCode "podman" args ""
    unless (code == ExitSuccess) $
        ioError (userError ("podman " <> unwords (take 5 args) <> " ... exited " <> show code <> ": " <> err))
    pure out

-- | 'podmanOut' without failing on a non-zero exit (@systemctl is-active@ exits 3 when inactive).
podmanOut' :: [String] -> IO String
podmanOut' args = (\(_, out, _) -> out) <$> readProcessWithExitCode "podman" args ""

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
