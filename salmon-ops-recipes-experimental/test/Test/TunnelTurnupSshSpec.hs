{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | Layer 2: the turnup's own @run up@ and @run down@ with @edge.ssh@
(part 6 of the turnup follow-ups, feature 2b268f83; a kit peer, signed host
documents, a refused edge host key and a @run up@ after the @run down@ since
part 7, feature c6d2b8b8; an ECDSA then an RSA signing key and an idle
kit's recovery after the edge's re-up since part 9, feature 2b8c7dfa; a
second kit with @keepalive_seconds: 0@ and a re-up when the idle kit's
session is already older than 120 s since part 10, feature 6a8949e6; the
Rust kit beside them, and a long outage it must come back from, since part
11, feature c855f17f; a second host following its signed document under
@run serve --follow@, and the edge re-applied without a @run down@, since
part 12, feature 920b72b9),
every machine a
rootless podman container on a network of the test's own. Nothing binds a
host port, nothing touches the host's WireGuard, nginx, routes or nftables
(each container has its own network namespace), and no ssh runs from the
machine running the test: the control machine is a container too, so neither
ssh nor rsync reads the operator's @~\/.ssh@. Every key is generated per run
and both host keys are pinned in a known-hosts file of the test's own.

Containers of the ssh image ('sshImage', @test\/tunnel-l2\/Containerfile.ssh@),
@nginx:alpine@ as a kit's service, and pebble with its directory shim
("Test.TunnelLayer2Spec"'s 'startAcme'):

* __the edge__: booted with systemd (@\/sbin\/init@), @NET_ADMIN@ in its
  own user namespace, sshd from the image's socket unit on port 22 with
  a host key the test generated, the login @salmon@ (passwordless sudo).
  Nothing of salmon's is in it: the turnup uploads the binary and microdns.
* __the host__ @nas@: @sshd -D -e -p 2222@ (a non-22 port, pinned as
  @[nas]:2222@), @NET_ADMIN@; it makes its own WireGuard key before the
  run and only the public half goes in the turnup file.
* __the kit__ @blog@: the salmon-binary kit ("SreBox.TunnelKitJoin") on
  @--network container:@ an @nginx:alpine@ service (created with
  @--sysctl net.ipv4.conf.all.route_localnet=1@), @NET_ADMIN@, the real
  @salmon-tunnel@ bound read-only. Its key and @join.json@ are the ones the
  turnup issued on the control machine (copied in, the key under
  @\/etc\/wireguard\/@ for the host's AppArmor @wg@ profile).
* __the quiet kit__ @quiet@: the same kit in a container of its own (no
  service behind it), from a peer with @keepalive_seconds: 0@, so nothing
  leaves it unless the test sends it (one TCP attempt into the tunnel).
* __the Rust kit__ @rusty@ ("rs\/salmon-tunnel-kit", user-space WireGuard,
  default keepalive): the host-built binary in the ssh image, as the
  sidecar of a second @nginx:alpine@ service (@--network container:@,
  @--cap-drop all@, @--read-only@), the turnup's @join.json@ and key bound
  read-only, as "Test.TunnelLayer2Spec" runs it. Only with its binary;
  without it, the Rust kit's steps are skipped, said loudly, and the rest runs.
* __the following host__ @media@: a host peer without @ssh@, so the turnup
  only publishes its signed document; @NET_ADMIN@, the real @salmon-tunnel@
  bound read-only, the turnup's @hosts_dir@ bound read-only as its registry,
  both signing keys' public halves (either suffices, so the rotation needs
  nothing on it), its own WireGuard key and a page on its route's port.
* __the control machine__: the real @salmon-tunnel@ and microdns
  bind-mounted, the test's directory at @\/work@ (the turnup file, the
  client key, the known-hosts files, the hosts' signing keys, which the test
  process generates: a P-256 key, @signing.jwk@, and an RSA 2048 key,
  @signing-rsa.jwk@; both sign non-deterministically, ES256 and PS512).

The run, all through @salmon-tunnel config --file F | salmon-tunnel
run up|down@ in the control container (the file has a kit peer @blog@ and
@hosts_signing_key@ throughout: @signing.jwk@ in steps 0 to 2, @signing-rsa.jwk@
from step 3 on, a rotation):

0. __a wrong pinned edge key__: a file whose known-hosts file pins another
   key for the edge's address. @run up@ fails with ssh's refusal; nothing
   reached the edge (no @~\/tmp@), no @kits\/edge.pub@, no host document, the
   host untouched (no interface). The kit's key pair is issued (it is the
   edge call's predecessor) and is the one every later pass uses.
1. __up__: @~\/tmp@ made over ssh, the binary and microdns uploaded over
   rsync, the edge directive run there under sudo (kernel WireGuard,
   microdns from the upload, the wildcard from pebble, nginx), the edge's
   public key read back over ssh into @kits\/edge.pub@, then the host's
   spoke delivered over ssh on port 2222. The host and the edge complete a
   WireGuard handshake; microdns answers for the host's route. The kit's
   @join.json@ names the edge's address and key; @hosts\/nas.json@ verifies
   under the signing key's public half for @nas@ (signed ES256) and not for
   another label.
   The kit's @run up@ with what the turnup issued: a handshake with the edge,
   and the edge's nginx serves @https:\/\/blog.DOMAIN\/@ from the service
   behind the kit. The quiet kit's @join.json@ says 0, the kit sets no
   keepalive, and it handshakes once a TCP attempt is sent from it. The
   Rust kit starts on its issued files (its start line names the issued
   public key), handshakes, and @https:\/\/rusty.DOMAIN\/@ is served
   from its service. The host @media@ starts @salmon-tunnel run serve
   --follow \/srv\/hosts --label media --follow-key media=P256
   --follow-key media=RSA@: it applies @hosts\/media.json@ (the edge its one
   peer, on the key it made), handshakes, and @https:\/\/media.DOMAIN\/@
   is its page. The edge's interface index and every peer's latest
   handshake are recorded.
2. __again__: succeeds; microdns is not restarted; the document's bytes,
   inode and mtime are unchanged although a fresh ECDSA signature differs.
3. __a new microdns upload__ (the same binary with one byte appended, from
   another path): installed, and the running microdns restarted once onto
   it, still answering. The file signs with the RSA key now: the document is
   re-signed PS512, verifies under the RSA key's public half and no longer
   under the P-256 one; the next pass leaves it as it is. After these four
   passes (the edge __re-applied without a @run down@__): the same
   interface, no peer's latest handshake went back (the quiet kit, which
   sends nothing, still has its session), and @blog@, @media@ and @rusty@
   are served at once. @media@ refused no document and kept its link;
   @hosts\/media.json@ verifies under the RSA key. Then 20 s with nothing sent,
   so that the kits are idle at the down (a kit whose last packet was data
   less than the edge's 10 s passive keepalive before an edge down retries
   its handshake through the outage, and is back within seconds of the up).
4. __down__: the host's link to the edge goes (its interface, key and
   packages stay), then the edge's teardown over ssh: interface, nft table,
   microdns and its installed copy, serve unit gone; the edge's WireGuard
   key and ACME account and the upload stay; @kits\/edge.pub@ stays; the
   kit's issued key and @join.json@ stay; nothing is served for @blog@.
   @media@ keeps its interface and peer (nothing reaches it).
5. __up after down__: the same file again. The edge comes back on the key
   it kept (so @kits\/edge.pub@, @join.json@ and the kit need nothing), both
   spokes are its peers, the host handshakes again (the turnup re-adds its
   peer) and the kit does too, untouched and __idle__: nothing is sent from
   it but its own keepalive (@join.json@'s 25 s), and the time it takes is
   measured and printed, with the kit's session age at the re-up; microdns
   answers, a wildcard is held, @blog@ is served again. The quiet kit has
   not come back by then (nothing is sent from it); one TCP attempt from it,
   on a session older than 120 s, and it handshakes (the time printed).
   @media@, untouched, comes back on its own keepalive (the time printed)
   and is served again. The Rust kit, idle too, comes back on its own (the time printed:
   boringtun drops a session 180 s after it was made and the next
   keepalive starts a handshake; it does not rekey at 120 s on a keepalive
   as the kernel does), and @rusty@ is served again.
6. __down again__: the edge's interface and table go once more.
7. __up with an old session__: the test waits until the idle kit's session
   is 125 s old (the edge still down: its first keepalive past 120 s starts
   a handshake, retried every 5 s), then @run up@; the time until the kit
   handshakes is measured and printed (bounded by 90 s; expected within one
   keepalive interval),
   @blog@ is served; the quiet kit has still not come back. The Rust kit
   comes back too (the time printed), @rusty@ is served.
8. __down__ a last time.
9. __a long outage__ (the Rust kit only): the edge stays down until the
   Rust kit's last handshake is 290 s old (its session gone at 180 s, then
   boringtun's 90 s of handshake retries given up), then @run up@: the
   kernel kit and the Rust kit, neither restarted, come back (the times
   printed), @rusty@ is served; then @run down@.

No output holds the edge's, the host's, the kit's or the client's private
key, or the signing key's private half.

Needs, else skipped loudly (reported as passing): @podman@ and @openssl@,
the images ('sshImage', @SALMON_TEST_TUNNEL_SSH_IMAGE@; pebble, as
"Test.TunnelLayer2Spec"; @nginx:alpine@), @salmon-tunnel@
(@SALMON_TEST_TUNNEL_BIN@, else the PATH) and @microdns@
(@SALMON_TEST_MICRODNS@, else the PATH). It pulls nothing and builds nothing.

The Rust kit's binary is @SALMON_TEST_TUNNEL_KIT@, else @salmon-tunnel-kit@
on the PATH (@cd rs && cargo build --release -p salmon-tunnel-kit@); it is
optional. With it the case lasts about 15 minutes (the idle waits).
-}
module Test.TunnelTurnupSshSpec (tests) where

import Control.Concurrent (threadDelay)
import Control.Exception (SomeException, try)
import Control.Monad (forM_, unless, void, when)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString.Lazy as LByteString
import Data.List (isInfixOf, sort)
import Data.Maybe (isJust)
import Data.Time.Clock.POSIX (getPOSIXTime)
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, doesFileExist, findExecutable, getTemporaryDirectory, removeDirectoryRecursive)
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
import System.IO.Temp (createTempDirectory)
import System.Posix.Process (getProcessID)
import System.Process (readProcessWithExitCode)
import Test.Tasty (TestTree, testGroup, withResource)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)

import qualified Data.Text as Text
import qualified Salmon.Actions.Follow.Signature as Signature
import SreBox.TunnelTurnup (verifyHostDocument)
import Test.TunnelLayer2Spec (domain, startAcme)

sshImage :: String
sshImage = "localhost/salmon-tunnel-l2-ssh:1"

-- | Needs a microdns that answers over TCP: see "Test.AcmeMicrodnsSpec".
pebbleImage :: String
pebbleImage = "ghcr.io/letsencrypt/pebble:2.10.3"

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
    , envApp :: String
    , envKit :: String
    , envQuiet :: String
    , envRustApp :: String
    , envRustKit :: String
    , envFollower :: String
    -- ^ the host @media@, following its signed document under @run serve --follow@ (no ssh)
    , envKitBin :: Maybe FilePath
    -- ^ the Rust kit's binary ("rs\/salmon-tunnel-kit"); without it the Rust kit's half is skipped, said loudly
    , envEdgeIp :: String
    , envHostPub :: String
    , envFollowerPub :: String
    }

tests :: TestTree
tests =
    withResource acquire release $ \getEnv ->
        testGroup
            "TunnelTurnupSshSpec: the turnup's run up and run down, the edge and a host over ssh (Layer 2)"
            [ testCase "a wrong edge key refused; up over ssh (uploads, edge, read-back, host on port 2222, a kernel kit and the Rust kit, documents signed P-256), again, a new microdns restarts it and an RSA key re-signs, down, up again (the idle kits back; a keepalive-0 kit back only when it sends), down, up with the kit's session older than 120 s, down, a long outage the Rust kit comes back from, down; a host under run serve --follow throughout, and the edge re-applied without a down keeps every session" $ do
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
    rustKit <- binary "SALMON_TEST_TUNNEL_KIT" "salmon-tunnel-kit"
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
                env0 = Env bin mdns image dir (name "net") (name "edge") (name "host") (name "ctl") (name "app") (name "kit") (name "quiet") (name "rapp") (name "rkit") (name "follower") (either (const Nothing) Just rustKit) "" "" ""
                pebbleC = name "pebble"
                shimC = name "shim"
                stop = do
                    -- the kit before its service: podman refuses to remove a container another one's network depends on
                    forM_ [env0.envFollower, env0.envRustKit, env0.envRustApp, env0.envQuiet, env0.envKit, env0.envApp, env0.envCtl, env0.envHost, shimC, pebbleC, env0.envEdge] $ \c -> do
                        (code, _, _) <- readProcessWithExitCode "podman" ["rm", "-f", "-t", "1", c] ""
                        when (code /= ExitSuccess) $ void (readProcessWithExitCode "podman" ["rm", "-f", "-t", "1", c] "")
                    void (readProcessWithExitCode "podman" ["network", "rm", "-f", env0.envNet] "")
                    -- files the containers made in /work are owned by subordinate ids
                    void (readProcessWithExitCode "podman" ["unshare", "rm", "-rf", env0.envDir] "")
                    present <- doesDirectoryExist env0.envDir
                    when present (removeDirectoryRecursive env0.envDir)
            case rustKit of
                Left why -> hPutStrLn stderr ("TURNUP OVER SSH: THE RUST KIT'S HALF IS SKIPPED: " <> why <> " (cd rs && cargo build --release -p salmon-tunnel-kit)")
                Right _ -> pure ()
            started <- try (setUp env0 pebble pebbleC shimC)
            case started of
                Left (e :: SomeException) -> do
                    logs <- concat <$> mapM (\c -> (\(_, o, er) -> "\n--- " <> c <> "\n" <> o <> er) <$> readProcessWithExitCode "podman" ["logs", "--tail", "30", c] "") [pebbleC, shimC, env0.envHost, env0.envApp, env0.envRustApp, env0.envFollower]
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
    -- pinned host keys: the edge at its address on 22, the host by name on its port;
    -- and a file pinning the host's key for the edge's address (a wrong key, for step 0)
    podman
        [ "exec", "-w", "/work", env0.envCtl, "sh", "-c"
        , "set -e; echo \"" <> edgeIp <> " $(cut -d' ' -f1,2 edgekey.pub)\" > known_hosts"
            <> "; echo \"[nas]:" <> show hostSshPort <> " $(cut -d' ' -f1,2 hostkey.pub)\" >> known_hosts"
            <> "; echo \"" <> edgeIp <> " $(cut -d' ' -f1,2 hostkey.pub)\" > known_hosts_wrong"
            <> "; echo \"[nas]:" <> show hostSshPort <> " $(cut -d' ' -f1,2 hostkey.pub)\" >> known_hosts_wrong"
        ]
    -- the hosts' signing key (salmon-fleet keygen's format), made here, 0600; its .pub beside it
    Signature.writeKeyPair (env0.envDir </> "signing.jwk") =<< Signature.generateKeyPairOf Signature.KeyP256
    Signature.writeKeyPair (env0.envDir </> "signing-rsa.jwk") =<< Signature.generateKeyPairOf Signature.KeyRsa2048
    -- the kit's service, and the kit in its network namespace (its key and join.json come after the turnup issues them)
    podman ["run", "-d", "--name", env0.envApp, "--network", env0.envNet, "--sysctl", "net.ipv4.conf.all.route_localnet=1", nginxImage]
    -- a page of its own: the edge's nginx answers with its default page for a name it has no site for
    podman ["exec", env0.envApp, "sh", "-c", "echo " <> blogPage <> " > /usr/share/nginx/html/index.html"]
    podman
        [ "run", "-d", "--name", env0.envKit, "--network", "container:" <> env0.envApp, "--cap-add", "NET_ADMIN"
        , "-v", env0.envTunnel <> ":/usr/local/bin/salmon-tunnel:ro,Z"
        , "--entrypoint", "sleep", env0.envImage, "infinity"
        ]
    -- the quiet kit (keepalive 0): no service behind it, its own network namespace; route_localnet set
    -- at creation as for the blog kit's service (the kit's sysctl node cannot write it in a container)
    podman
        [ "run", "-d", "--name", env0.envQuiet, "--network", env0.envNet, "--sysctl", "net.ipv4.conf.all.route_localnet=1", "--cap-add", "NET_ADMIN"
        , "-v", env0.envTunnel <> ":/usr/local/bin/salmon-tunnel:ro,Z"
        , "--entrypoint", "sleep", env0.envImage, "infinity"
        ]
    -- the Rust kit's service (the kit itself starts once the turnup has issued its files): a page of its own
    podman ["run", "-d", "--name", env0.envRustApp, "--network", env0.envNet, nginxImage]
    podman ["exec", env0.envRustApp, "sh", "-c", "echo " <> rustyPage <> " > /usr/share/nginx/html/index.html"]
    -- the host that follows its document (no ssh): its own WireGuard key, a page on its route's port, both
    -- signing keys' public halves (either one suffices, so the step 3 rotation needs nothing on the host), and
    -- the turnup's hosts_dir bound read-only as its registry (a directory registry, made here so it can be bound)
    createDirectoryIfMissing True (env0.envDir </> "hosts")
    podman
        [ "run", "-d", "--name", env0.envFollower, "--network", env0.envNet, "--cap-add", "NET_ADMIN"
        , "-v", env0.envTunnel <> ":/usr/local/bin/salmon-tunnel:ro,Z"
        , "-v", env0.envDir </> "hosts" <> ":/srv/hosts:ro,z"
        , "--entrypoint", "sleep", env0.envImage, "infinity"
        ]
    followerPub <- trim <$> podmanOut ["exec", env0.envFollower, "sh", "-c", "set -e; umask 077; mkdir -p " <> stateDir <> "/wireguard; wg genkey > " <> wgKeyPath <> "; wg pubkey < " <> wgKeyPath]
    podman ["cp", env0.envDir </> "signing.jwk.pub", env0.envFollower <> ":/root/hosts-p256.pub"]
    podman ["cp", env0.envDir </> "signing-rsa.jwk.pub", env0.envFollower <> ":/root/hosts-rsa.pub"]
    podman
        [ "exec", env0.envFollower, "sh", "-c"
        , "set -e; mkdir -p /srv/page; echo " <> followerPage <> " > /srv/page/index.html"
            <> "; printf 'pid /tmp/page.pid;\\nerror_log /tmp/page.err;\\nevents {}\\nhttp { access_log off; server { listen " <> show followerPort <> "; root /srv/page; location / { try_files /index.html =404; } } }\\n' > /root/page.conf"
            <> "; nginx -c /root/page.conf"
        ]
    let env = env0{envEdgeIp = edgeIp, envHostPub = hostPub, envFollowerPub = followerPub}
    writeFile (env.envDir </> "tunnel.json") (tunnelFile env "/opt/microdns" "known_hosts" "signing.jwk")
    writeFile (env.envDir </> "tunnel-2.json") (tunnelFile env "/root/microdns-2" "known_hosts" "signing-rsa.jwk")
    writeFile (env.envDir </> "tunnel-wrong-edge-key.json") (tunnelFile env "/opt/microdns" "known_hosts_wrong" "signing.jwk")
    forM_ [(edgeIp, "22"), ("nas", show hostSshPort)] $ \(target, port) ->
        waitForSecs 60 ("sshd on " <> target <> " answering the control container") $
            (\(code, _, _) -> code == ExitSuccess)
                <$> readProcessWithExitCode
                    "podman"
                    ["exec", env.envCtl, "ssh", "-F", "/dev/null", "-i", "/work/id", "-p", port, "-o", "IdentitiesOnly=yes", "-o", "UserKnownHostsFile=/work/known_hosts", "-o", "BatchMode=yes", "-o", "ConnectTimeout=3", "salmon@" <> target, "true"]
                    ""
    pure env

{- | The turnup file: the edge over ssh at its address (so its public
address defaults to it) on port 22 with the known-hosts file KNOWN (the
host's ssh always uses @known_hosts@), microdns uploaded from MICRODNS (a
path in the control container); one host peer @nas@ with its own key,
reached over ssh on port 2222; one kit peer @blog@ whose tunnel port 8080
is the service's 80; the host documents signed with SIGNING. Paths
for the keys are relative to the file. No route is probed (the control
container does not resolve through microdns).
-}
tunnelFile :: Env -> String -> String -> String -> String
tunnelFile env microdns known signing =
    unlines
        [ "{"
        , "  \"name\": \"tun\","
        , "  \"domain\": \"" <> domain <> "\","
        , "  \"acme\": {\"directory\": \"https://acmeshim/\", \"email\": \"ops@" <> domain <> "\"},"
        , "  \"edge\": {\"ssh\": {\"host\": \"" <> env.envEdgeIp <> "\", \"user\": \"salmon\", \"identity\": \"id\", \"known_hosts\": \"" <> known <> "\"},"
        , "           \"state_dir\": \"" <> stateDir <> "\", \"microdns_upload\": \"" <> microdns <> "\", \"microdns_tcp\": true},"
        , "  \"subnet\": \"10.77.0.0/24\","
        , "  \"kits_dir\": \"kits\","
        , "  \"hosts_dir\": \"hosts\","
        , "  \"hosts_signing_key\": \"" <> signing <> "\","
        , "  \"peers\": ["
        , "    {\"name\": \"nas\", \"kind\": \"host\", \"address\": \"10.77.0.10\", \"public_key\": \"" <> env.envHostPub <> "\","
        , "     \"routes\": [{\"name\": \"nas\", \"port\": 2342}],"
        , "     \"ssh\": {\"host\": \"nas\", \"port\": " <> show hostSshPort <> ", \"user\": \"salmon\", \"identity\": \"id\", \"known_hosts\": \"known_hosts\"}},"
        , "    {\"name\": \"blog\", \"kind\": \"kit\", \"address\": \"" <> kitAddress <> "\","
        , "     \"routes\": [{\"name\": \"blog\", \"port\": 8080, \"local_port\": 80}]},"
        , "    {\"name\": \"quiet\", \"kind\": \"kit\", \"address\": \"" <> quietAddress <> "\", \"keepalive_seconds\": 0,"
        , "     \"routes\": [{\"name\": \"quiet\", \"port\": 8081, \"local_port\": 80}]},"
        , "    {\"name\": \"rusty\", \"kind\": \"kit\", \"address\": \"" <> rustyAddress <> "\","
        , "     \"routes\": [{\"name\": \"rusty\", \"port\": 8082, \"local_port\": 80}]},"
        , "    {\"name\": \"media\", \"kind\": \"host\", \"address\": \"" <> followerAddress <> "\", \"public_key\": \"" <> env.envFollowerPub <> "\","
        , "     \"routes\": [{\"name\": \"media\", \"port\": " <> show followerPort <> "}]}"
        , "  ]"
        , "}"
        ]

-- | What the kit's service serves.
blogPage :: String
blogPage = "salmon-tunnel-turnup-ssh-blog"

kitAddress :: String
kitAddress = "10.77.0.20"

-- | The second kit, @quiet@: @keepalive_seconds: 0@, nothing sent from it unless the test sends it.
quietAddress :: String
quietAddress = "10.77.0.21"

-- | The third kit, @rusty@: the Rust kit ("rs\/salmon-tunnel-kit", user-space WireGuard), default keepalive.
rustyAddress :: String
rustyAddress = "10.77.0.22"

-- | The second host, @media@: no @ssh@, so the turnup only publishes its signed document, which the host
-- follows under @run serve --follow@.
followerAddress :: String
followerAddress = "10.77.0.11"

-- | The port of @media@'s route, where the following host serves 'followerPage'.
followerPort :: Int
followerPort = 2344

-- | What the following host serves.
followerPage :: String
followerPage = "salmon-tunnel-turnup-ssh-media"

-- | What the Rust kit's service serves.
rustyPage :: String
rustyPage = "salmon-tunnel-turnup-ssh-rusty"

-- | Under @\/etc\/wireguard@ for the host's AppArmor @wg@ profile (see "SreBox.TunnelKitJoin").
kitKeyPath :: String
kitKeyPath = "/etc/wireguard/tunnel.key"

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
        onFollower args = podmanOut (["exec", env.envFollower] <> args)
        followerLog = podmanOut' ["exec", env.envFollower, "cat", "/root/serve.log"]
        -- the edge's interface, by index: a new one (a down and an up, or a re-create) has another
        edgeIfindex = trim <$> onEdge ["cat", "/sys/class/net/" <> iface <> "/ifindex"]
        -- every peer's latest handshake as the edge sees it (0: none on this interface)
        edgeHandshakes = do
            out <- onEdge ["wg", "show", iface, "latest-handshakes"]
            pure (sort [(k, read ts :: Integer) | [k, ts] <- map words (lines out), all (`elem` ['0' .. '9']) ts])
        microdnsPid = trim <$> onEdge ["systemctl", "show", "-p", "MainPID", "--value", "salmon-microdns.service"]
        sha where_ path = takeWhile (/= ' ') <$> podmanOut ["exec", where_, "sha256sum", path]
        answersFor name = do
            (_, out, _) <- readProcessWithExitCode "podman" ["exec", env.envCtl, "dig", "+short", "+time=2", "+tries=1", "@" <> env.envEdgeIp, name <> "." <> domain, "A"] ""
            pure (trim out)
        -- the edge's own nginx, for a kit's route (-k: the issuer is checked on the certificate itself)
        throughEdge route secs = do
            (code, out, _) <- readProcessWithExitCode "podman" ["exec", env.envEdge, "curl", "-sk", "-m", secs, "--resolve", route <> "." <> domain <> ":443:127.0.0.1", "https://" <> route <> "." <> domain <> "/"] ""
            pure (code, out)
        blogThroughEdge = throughEdge "blog"
        -- a peer's latest handshake as the edge sees it (its interface is new after a down, so 0 until one happens)
        edgeHandshake pub = do
            (_, out, _) <- readProcessWithExitCode "podman" ["exec", env.envEdge, "wg", "show", iface, "latest-handshakes"] ""
            pure (or [ts /= "0" | [k, ts] <- map words (lines out), k == pub])
        -- a peer's latest handshake as the edge sees it, seconds since the epoch (the edge's clock is this machine's)
        edgeHandshakeAt pub = do
            (_, out, _) <- readProcessWithExitCode "podman" ["exec", env.envEdge, "wg", "show", iface, "latest-handshakes"] ""
            pure (case [read ts :: Integer | [k, ts] <- map words (lines out), k == pub, all (`elem` ['0' .. '9']) ts, ts /= "0"] of (t : _) -> Just t; [] -> Nothing)
        kitPaths = env.envDir </> "kits" </> "blog"
        quietPaths = env.envDir </> "kits" </> "quiet"
        rustyPaths = env.envDir </> "kits" </> "rusty"
        -- the Rust kit's steps, only with its binary (skipped loudly otherwise, once per step)
        forRust :: String -> (FilePath -> IO [String]) -> IO [String]
        forRust step act = case env.envKitBin of
            Nothing -> hPutStrLn stderr ("TURNUP OVER SSH (the Rust kit's half of step " <> step <> " skipped: no salmon-tunnel-kit binary)") >> pure []
            Just bin -> act bin
        -- the Rust kit as "Test.TunnelLayer2Spec" runs it: the service's sidecar, every capability dropped, a
        -- read-only root, the turnup's join.json and key bound read-only, the host-built binary in the ssh image
        startRustKit bin =
            podman
                [ "run", "-d", "--name", env.envRustKit, "--network", "container:" <> env.envRustApp
                , "--cap-drop", "all", "--read-only"
                , "-v", rustyPaths </> "join.json" <> ":/run/tunnel/join.json:ro,Z"
                , "-v", rustyPaths </> "private.key" <> ":/run/secrets/tunnel.key:ro,Z"
                , "-v", bin <> ":/usr/local/bin/salmon-tunnel-kit:ro,Z"
                , env.envImage, "/usr/local/bin/salmon-tunnel-kit", "--config", "/run/tunnel/join.json", "--key-file", "/run/secrets/tunnel.key"
                ]
        rustLogs = (\(_, o, e) -> o <> e) <$> readProcessWithExitCode "podman" ["logs", env.envRustKit] ""
        secondsSince at now = maybe "unknown" (\a -> show (round now - a :: Integer) <> "s") at
        hostDoc = env.envDir </> "hosts" </> "nas.json"
        runKitIn container kitName base = do
            (code, out, err) <-
                readProcessWithExitCode
                    "podman"
                    ["exec", "-w", "/root", container, "sh", "-c", "set -e; salmon-tunnel config kit-join --join /root/join.json --key-file " <> kitKeyPath <> " --name " <> kitName <> " > d.json; salmon-tunnel run " <> base <> " < d.json"]
                    ""
            hPutStrLn stderr ("TURNUP OVER SSH the kit " <> kitName <> "'s run " <> base <> ": " <> show code)
            pure (code, out <> err)
        runKit = runKitIn env.envKit "blog"
        -- a kit's latest handshake with the edge, seconds since the epoch, as the kit sees it
        handshakeAtIn container = do
            (_, out, _) <- readProcessWithExitCode "podman" ["exec", container, "wg", "show", iface, "latest-handshakes"] ""
            pure (case [read ts :: Integer | [_, ts] <- map words (lines out), all (`elem` ['0' .. '9']) ts, ts /= "0"] of (t : _) -> Just t; [] -> Nothing)
        kitHandshakeAt = handshakeAtIn env.envKit
        -- one TCP attempt from the quiet kit into the tunnel (curl's SYN and its one retransmit); nothing need answer
        pokeQuiet = void (readProcessWithExitCode "podman" ["exec", env.envQuiet, "curl", "-s", "-o", "/dev/null", "-m", "2", "http://10.77.0.1:9/"] "")
        sessionAge at now = maybe "unknown" (\a -> show (round now - a :: Integer) <> "s") at
        -- a kit's files, as the turnup issued them, into its container (the key under /etc/wireguard, 0600)
        installKit paths container = do
            podman ["cp", paths </> "join.json", container <> ":/root/join.json"]
            podman ["cp", paths </> "private.key", container <> ":" <> kitKeyPath]
            podman ["exec", container, "chmod", "0600", kitKeyPath]

    -- 0. the edge's pinned host key is not the edge's: ssh refuses, nothing reaches the edge
    r0 <- run "tunnel-wrong-edge-key.json" "up"
    assertBool "run up fails when the edge's pinned host key is wrong" (fst r0 /= ExitSuccess)
    assertBool
        ("ssh's refusal is in the report: " <> unlines (lastN 15 (lines (snd r0))))
        (any (`isInfixOf` snd r0) ["REMOTE HOST IDENTIFICATION HAS CHANGED", "Host key verification failed"])
    noTmp <- not <$> succeeds ["exec", env.envEdge, "test", "-e", home </> "tmp"]
    assertBool "nothing was uploaded to the edge (no ~/tmp)" noTmp
    noReadBack <- not <$> doesFileExist (env.envDir </> "kits" </> "edge.pub")
    assertBool "no kits/edge.pub" noReadBack
    noDoc <- not <$> doesFileExist hostDoc
    assertBool "no host document (it needs the edge's key)" noDoc
    noHostLink <- not <$> succeeds ["exec", env.envHost, "ip", "link", "show", iface]
    assertBool "the host was not touched (no interface)" noHostLink
    kitPub0 <- trim <$> readFile (kitPaths </> "public.key")
    noJoin <- not <$> doesFileExist (kitPaths </> "join.json")
    assertBool "the kit's key pair is issued before the edge call, its join.json is not (it needs the edge's key)" (length kitPub0 == 44 && noJoin)
    quietPub0 <- trim <$> readFile (quietPaths </> "public.key")
    assertEqual "the quiet kit's key pair is issued too" 44 (length quietPub0)
    rustyPub0 <- trim <$> readFile (rustyPaths </> "public.key")
    assertEqual "the Rust kit's key pair is issued too" 44 (length rustyPub0)

    -- 1. the turnup's run up: uploads, the edge directive, the read-back, the host's spoke on port 2222, the kit's join.json, the signed document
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
    kitPub <- trim <$> readFile (kitPaths </> "public.key")
    assertEqual "the kit's key is the one step 0 issued" kitPub0 kitPub
    edgePeers <- lines <$> onEdge ["wg", "show", iface, "peers"]
    quietPub <- trim <$> readFile (quietPaths </> "public.key")
    assertEqual "the quiet kit's key is the one step 0 issued" quietPub0 quietPub
    rustyPub <- trim <$> readFile (rustyPaths </> "public.key")
    assertEqual "the Rust kit's key is the one step 0 issued" rustyPub0 rustyPub
    assertEqual "the two hosts and the three kits are the edge's peers" (sort [env.envHostPub, env.envFollowerPub, kitPub, quietPub, rustyPub]) (sort edgePeers)
    allowed <- onEdge ["wg", "show", iface, "allowed-ips"]
    assertBool ("the kit's peer is its address alone: " <> allowed) ((kitPub <> "\t" <> kitAddress <> "/32") `isInfixOf` allowed)
    hostPeers <- lines <$> onHost ["wg", "show", iface, "peers"]
    assertEqual "the edge is the host's one peer (not the kit)" [edgePub] hostPeers
    endpoints <- onHost ["wg", "show", iface, "endpoints"]
    assertBool ("the host dials the edge's address: " <> endpoints) ((edgePub <> "\t" <> env.envEdgeIp <> ":51820") `isInfixOf` endpoints)
    waitForSecs 40 "a WireGuard handshake between the host and the edge" (edgeHandshake env.envHostPub)
    waitForSecs 20 "microdns answering for the host's route" ((== env.envEdgeIp) <$> answersFor "nas")
    waitForSecs 20 "microdns answering for the kit's route" ((== env.envEdgeIp) <$> answersFor "blog")
    pid1 <- microdnsPid
    -- the kit's join.json: what the kit is given
    join1 <- LByteString.readFile (kitPaths </> "join.json")
    case Aeson.decode join1 of
        Just (Aeson.Object o) -> do
            assertEqual "join.json's endpoint is the edge's address" (Just (Aeson.String (Text.pack (env.envEdgeIp <> ":51820")))) (KeyMap.lookup "endpoint" o)
            assertEqual "join.json's edge key is the one read back" (Just (Aeson.String (Text.pack edgePub))) (KeyMap.lookup "edge_public_key" o)
        other -> assertFailure ("join.json is not an object: " <> show other)
    -- the signed host document: verifies under the key's public half for nas, not for another label
    signingPub <- either (assertFailure . Text.unpack) pure =<< Signature.readPublicKeyFile (env.envDir </> "signing.jwk.pub")
    doc1 <- LByteString.readFile hostDoc
    case verifyHostDocument signingPub "nas" doc1 of
        Left why -> assertFailure ("hosts/nas.json does not verify for nas: " <> Text.unpack why)
        Right inner -> assertBool "the document is the host's spoke, with the edge's key" ("spoke" `isInfixOf` show inner && edgePub `isInfixOf` show inner)
    assertBool "hosts/nas.json is refused at another label" (either (const True) (const False) (verifyHostDocument signingPub "web" doc1))
    assertEqual "hosts/nas.json is signed with the P-256 key's algorithm" [Text.pack "ES256"] (signatureAlgs doc1)
    -- the kit, from what the turnup issued: its key (copied under /etc/wireguard, 0600) and join.json
    installKit kitPaths env.envKit
    k1 <- runKit "up"
    expectOk "the kit's up" k1
    waitForSecs 40 "a WireGuard handshake between the kit and the edge" (edgeHandshake kitPub)
    -- the quiet kit: join.json says 0, the kit sets no keepalive, so only what is sent from it makes a handshake
    joinQ <- LByteString.readFile (quietPaths </> "join.json")
    case Aeson.decode joinQ of
        Just (Aeson.Object o) -> assertEqual "the quiet kit's join.json carries its keepalive override, 0" (Just (Aeson.Number 0)) (KeyMap.lookup "keepalive_seconds" o)
        other -> assertFailure ("the quiet kit's join.json is not an object: " <> show other)
    installKit quietPaths env.envQuiet
    kq1 <- runKitIn env.envQuiet "quiet" "up"
    expectOk "the quiet kit's up" kq1
    quietKeepalive <- trim <$> podmanOut ["exec", env.envQuiet, "wg", "show", iface, "persistent-keepalive"]
    assertBool ("the quiet kit sets no keepalive: " <> quietKeepalive) ("off" `isInfixOf` quietKeepalive)
    waitForSecs 40 "a WireGuard handshake between the quiet kit and the edge, once something is sent from it" (pokeQuiet >> edgeHandshake quietPub)
    (blog1, page1) <- blogThroughEdge "10"
    assertEqual "the edge serves https://blog.DOMAIN/ through the kit" ExitSuccess blog1
    assertBool ("the service's page from behind the kit: " <> take 200 page1) (blogPage `isInfixOf` page1)
    -- the Rust kit, from what the turnup issued: join.json and the key, bound read-only as its sidecar
    joinR <- LByteString.readFile (rustyPaths </> "join.json")
    case Aeson.decode joinR of
        Just (Aeson.Object o) -> do
            assertEqual "the Rust kit's join.json names the edge's address" (Just (Aeson.String (Text.pack (env.envEdgeIp <> ":51820")))) (KeyMap.lookup "endpoint" o)
            assertEqual "the Rust kit's join.json carries the default keepalive" (Just (Aeson.Number 25)) (KeyMap.lookup "keepalive_seconds" o)
        other -> assertFailure ("the Rust kit's join.json is not an object: " <> show other)
    waitForSecs 20 "microdns answering for the Rust kit's route" ((== env.envEdgeIp) <$> answersFor "rusty")
    rk1 <- forRust "1" $ \bin -> do
        startRustKit bin
        waitForSecs 40 "a WireGuard handshake between the Rust kit and the edge" (edgeHandshake rustyPub)
        (rusty1, pageR1) <- throughEdge "rusty" "10"
        assertEqual "the edge serves https://rusty.DOMAIN/ through the Rust kit" ExitSuccess rusty1
        assertBool ("the service's page from behind the Rust kit: " <> take 200 pageR1) (rustyPage `isInfixOf` pageR1)
        logs <- rustLogs
        assertBool ("the Rust kit started on the key the turnup issued, the edge's address and keepalive 25: " <> logs) (("public key " <> rustyPub) `isInfixOf` logs && ("edge " <> env.envEdgeIp <> ":51820") `isInfixOf` logs && "keepalive 25s" `isInfixOf` logs)
        pure [logs]
    -- the host media follows its signed document under run serve: the turnup only published it (no ssh)
    let mediaDoc = env.envDir </> "hosts" </> "media.json"
    docM1 <- LByteString.readFile mediaDoc
    assertBool "hosts/media.json verifies for media, and not for nas" (either (const False) (const True) (verifyHostDocument signingPub "media" docM1) && either (const True) (const False) (verifyHostDocument signingPub "nas" docM1))
    podman
        [ "exec", "-d", "-w", "/root", env.envFollower, "sh", "-c"
        , "exec salmon-tunnel run serve --follow /srv/hosts --label media --follow-key media=/root/hosts-p256.pub --follow-key media=/root/hosts-rsa.pub --follow-base 5 --listen /run/salmon-host.sock < /dev/null > /root/serve.log 2>&1"
        ]
    tServe <- getPOSIXTime
    waitForSecs 120 "the following host to apply its document (wg-tun with the edge as its one peer)" $ do
        (code, out, _) <- readProcessWithExitCode "podman" ["exec", env.envFollower, "wg", "show", iface, "peers"] ""
        pure (code == ExitSuccess && lines out == [edgePub])
    followerOwn <- trim <$> onFollower ["wg", "show", iface, "public-key"]
    assertEqual "the following host's interface runs on the key it made" env.envFollowerPub followerOwn
    waitForSecs 40 "a WireGuard handshake between the following host and the edge" (edgeHandshake env.envFollowerPub)
    waitForSecs 20 "microdns answering for the following host's route" ((== env.envEdgeIp) <$> answersFor "media")
    waitForSecs 30 "the following host's page through the edge" ((\(c, o) -> c == ExitSuccess && followerPage `isInfixOf` o) <$> throughEdge "media" "5")
    tMedia <- getPOSIXTime
    hPutStrLn stderr ("TURNUP OVER SSH the host under run serve --follow: its page through the edge " <> show (round (tMedia - tServe) :: Int) <> "s after its serve started")

    -- the edge re-applied without a run down (steps 2 and 3, four passes): what it holds now, to compare after
    ifindex1 <- edgeIfindex
    shakes1 <- edgeHandshakes
    -- (the Rust kit's only with its binary: without it, its peer never handshakes)
    let withSession = [k | (k, ts) <- shakes1, ts /= 0]
    assertEqual
        ("every running peer has a session with the edge before the re-applies: " <> show shakes1)
        (sort ([env.envHostPub, env.envFollowerPub, kitPub, quietPub] <> [rustyPub | isJust env.envKitBin]))
        (sort withSession)

    -- 2. again: succeeds, microdns is not restarted, the document is not rewritten
    docMtime1 <- trim . snd <$> podmanOut2 ["exec", env.envCtl, "stat", "-c", "%i %Y", "/work/hosts/nas.json"]
    r2 <- run "tunnel.json" "up"
    expectOk "up (2)" r2
    pid2 <- microdnsPid
    assertEqual "a second run up leaves microdns running as it was" pid1 pid2
    doc2 <- LByteString.readFile hostDoc
    assertEqual "a second run up leaves the signed document as it was" doc1 doc2
    docMtime2 <- trim . snd <$> podmanOut2 ["exec", env.envCtl, "stat", "-c", "%i %Y", "/work/hosts/nas.json"]
    assertEqual "and does not rewrite it (same inode and mtime: up writes beside and renames)" docMtime1 docMtime2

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
    -- tunnel-2.json signs with the RSA key: the document was re-signed by r3, and r3b left it
    rsaPub <- either (assertFailure . Text.unpack) pure =<< Signature.readPublicKeyFile (env.envDir </> "signing-rsa.jwk.pub")
    doc3 <- LByteString.readFile hostDoc
    assertEqual "after the rotation, hosts/nas.json is signed with the RSA key's algorithm" [Text.pack "PS512"] (signatureAlgs doc3)
    case verifyHostDocument rsaPub "nas" doc3 of
        Left why -> assertFailure ("hosts/nas.json does not verify for nas under the RSA key: " <> Text.unpack why)
        Right inner -> assertBool "the re-signed document is the host's spoke, with the edge's key" ("spoke" `isInfixOf` show inner && edgePub `isInfixOf` show inner)
    assertBool "the re-signed document no longer verifies under the P-256 key" (either (const True) (const False) (verifyHostDocument signingPub "nas" doc3))
    assertBool "nor at another label" (either (const True) (const False) (verifyHostDocument rsaPub "web" doc3))
    docMtime3 <- trim . snd <$> podmanOut2 ["exec", env.envCtl, "stat", "-c", "%i %Y", "/work/hosts/nas.json"]
    r3c <- run "tunnel-2.json" "up"
    expectOk "up (the RSA key, again)" r3c
    doc3c <- LByteString.readFile hostDoc
    assertEqual "a pass with the same RSA key leaves the document as it was (a fresh PS512 signature would differ)" doc3 doc3c
    docMtime3c <- trim . snd <$> podmanOut2 ["exec", env.envCtl, "stat", "-c", "%i %Y", "/work/hosts/nas.json"]
    assertEqual "and does not rewrite it" docMtime3 docMtime3c

    -- the edge re-applied four times without a run down (step 2's pass, step 3's new microdns, and two more
    -- with the RSA key): the interface is the one it was, and no session was dropped. Each peer's last
    -- handshake is at least the one it had (a new interface, or a peer removed and added, would say 0 until a
    -- new one, which the quiet kit, sending nothing, would never make); and the edge reaches every kit and the
    -- following host at once, without waiting for any of them to handshake again
    ifindex3 <- edgeIfindex
    assertEqual "the edge's interface is the same after the re-applies (not re-created)" ifindex1 ifindex3
    shakes3 <- edgeHandshakes
    assertEqual "the same peers after the re-applies" (map fst shakes1) (map fst shakes3)
    forM_ (zip shakes1 shakes3) $ \((k, before), (_, after)) ->
        assertBool ("the session of peer " <> k <> " survived the re-applies (latest handshake " <> show before <> " then " <> show after <> ")") (before == 0 || after >= before)
    quietKept <- edgeHandshake quietPub
    assertBool "the quiet kit (keepalive 0, nothing sent from it since step 1) still has its session at the edge" quietKept
    (blogR, pageBR) <- blogThroughEdge "5"
    assertBool ("blog is served at once after the re-applies: " <> take 200 pageBR) (blogR == ExitSuccess && blogPage `isInfixOf` pageBR)
    (mediaR, pageMR) <- throughEdge "media" "5"
    assertBool ("media (the following host) is served at once after the re-applies: " <> take 200 pageMR) (mediaR == ExitSuccess && followerPage `isInfixOf` pageMR)
    rk3 <- forRust "3" $ \_ -> do
        (rustyR, pageRR) <- throughEdge "rusty" "5"
        assertBool ("rusty is served at once after the re-applies: " <> take 200 pageRR) (rustyR == ExitSuccess && rustyPage `isInfixOf` pageRR)
        pure []
    hPutStrLn stderr ("TURNUP OVER SSH the edge re-applied four times without a down: interface " <> ifindex1 <> " kept, the peers' latest handshakes " <> show (map snd shakes1) <> " then " <> show (map snd shakes3))
    -- the rotation needed nothing on the following host (it trusts both keys): it took the re-signed document
    -- without a refusal and kept its link
    logM3 <- followerLog
    assertBool ("the following host refused no document: " <> unlines (lastN 6 (lines logM3))) (not ("refusing" `isInfixOf` logM3))
    followerPeers3 <- lines <$> onFollower ["wg", "show", iface, "peers"]
    assertEqual "the following host keeps the edge as its one peer" [edgePub] followerPeers3
    docM3 <- LByteString.readFile mediaDoc
    assertBool "hosts/media.json was re-signed with the RSA key too" (either (const False) (const True) (verifyHostDocument rsaPub "media" docM3))
    -- let the kits go idle before the down, so that step 5 measures idle kits: a kit's last packet of the
    -- requests just above is data (its TCP's last ACK), which arms its "no answer in 15 s" handshake timer;
    -- the edge's passive keepalive (10 s after it received data) is what disarms it. An edge gone within those
    -- 10 s leaves the timer armed, and the kit retries a handshake every 5 s through the outage and is back
    -- within seconds of the up (measured: 2 s, against about 120 s idle). Not what step 5 is about
    threadDelay (20 * 1000000)

    -- what stays through run down, to compare
    edgeKey <- trim <$> onEdge ["cat", wgKeyPath]
    hostKey <- trim <$> onHost ["cat", wgKeyPath]
    kitKey <- trim <$> readFile (kitPaths </> "private.key")
    quietKey <- trim <$> readFile (quietPaths </> "private.key")
    account <- onEdge ["sha256sum", stateDir </> "acme/account/account.jwk"]

    rustyKey <- trim <$> readFile (rustyPaths </> "private.key")
    -- the Rust kit's last handshake before the edge goes (the edge's view: the kit has no wg to ask)
    rustyLast <- edgeHandshakeAt rustyPub

    -- 4. the turnup's run down: the host's link, then the edge's teardown over ssh (which reads the kit's key)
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
    kitKey4 <- trim <$> readFile (kitPaths </> "private.key")
    assertEqual "the kit's issued key is kept" kitKey kitKey4
    join4 <- LByteString.readFile (kitPaths </> "join.json")
    assertEqual "the kit's join.json is kept" join1 join4
    (_, page4) <- blogThroughEdge "5"
    assertBool ("the service's page is not served after down: " <> take 200 page4) (not (blogPage `isInfixOf` page4))
    (_, pageR4) <- throughEdge "rusty" "5"
    -- the following host is not reached by the turnup (no ssh): it keeps its link and its document
    followerPeers4 <- lines <$> onFollower ["wg", "show", iface, "peers"]
    assertEqual "the following host keeps its interface and the edge as its peer after down" [edgePub] followerPeers4
    followerLast <- handshakeAtIn env.envFollower
    assertBool ("the Rust kit's page is not served after down: " <> take 200 pageR4) (not (rustyPage `isInfixOf` pageR4))

    -- 5. run up after run down: the same file; the edge comes back on its kept key, both spokes handshake again
    -- the kit's last handshake, on its side, to give the measured recovery its session age
    kitLast <- kitHandshakeAt
    tUp5 <- getPOSIXTime
    r5 <- run "tunnel-2.json" "up"
    expectOk "up (after down)" r5
    edgePub5 <- trim <$> onEdge ["wg", "show", iface, "public-key"]
    assertEqual "the edge is back on the key it kept" edgePub edgePub5
    readBack5 <- trim <$> readFile (env.envDir </> "kits" </> "edge.pub")
    assertEqual "kits/edge.pub is unchanged" edgePub readBack5
    join5 <- LByteString.readFile (kitPaths </> "join.json")
    assertEqual "the kit's join.json is unchanged (the kit needs nothing)" join1 join5
    kitPub5 <- trim <$> readFile (kitPaths </> "public.key")
    assertEqual "the kit's key is not re-issued" kitPub kitPub5
    edgePeers5 <- lines <$> onEdge ["wg", "show", iface, "peers"]
    assertEqual "the two hosts and the three kits are the edge's peers again" (sort [env.envHostPub, env.envFollowerPub, kitPub, quietPub, rustyPub]) (sort edgePeers5)
    hostPeers5 <- lines <$> onHost ["wg", "show", iface, "peers"]
    assertEqual "the edge is the host's one peer again" [edgePub] hostPeers5
    waitForSecs 40 "the host's handshake with the edge after the re-up" (edgeHandshake env.envHostPub)
    -- the kit is untouched and idle: its session is with the edge's old interface, so the new one drops its
    -- keepalives; nothing else is sent from it. WireGuard's own timers bring it back: a keepalive sent on a
    -- session the kit initiated more than 120 s ago starts a new handshake (REKEY_AFTER_TIME), so the wait
    -- is about 120 s less the session's age, rounded up to the next keepalive (25 s). Measured, not assumed:
    -- the bound is generous (REJECT_AFTER_TIME, 180 s, plus a keepalive and the handshake's own retry).
    tReup <- getPOSIXTime
    waitForSecs 240 "the idle kit's handshake with the edge after the re-up (the kit untouched, nothing sent from it)" (edgeHandshake kitPub)
    tBack <- getPOSIXTime
    let age = sessionAge kitLast tUp5
    hPutStrLn stderr
        ( "TURNUP OVER SSH the idle kit handshook again "
            <> show (round (tBack - tReup) :: Int)
            <> "s after the re-up's end ("
            <> show (round (tBack - tUp5) :: Int)
            <> "s after its start; the kit's session was "
            <> age
            <> " old when the re-up started)"
        )
    -- the quiet kit (keepalive 0), idle as long: nothing is sent from it, so nothing brings it back, although
    -- its session is older than 120 s by now; one TCP attempt from it, on that old session, starts a handshake
    quietBack <- edgeHandshake quietPub
    assertBool "the quiet kit (keepalive 0, nothing sent from it) has not come back on its own" (not quietBack)
    quietLast <- handshakeAtIn env.envQuiet
    tPoke <- getPOSIXTime
    pokeQuiet
    waitForSecs 30 "the quiet kit's handshake with the edge after one TCP attempt from it" (edgeHandshake quietPub)
    tQuiet <- getPOSIXTime
    hPutStrLn stderr
        ( "TURNUP OVER SSH the quiet kit (keepalive 0) had not come back "
            <> show (round (tPoke - tUp5) :: Int)
            <> "s after the re-up's start; one TCP attempt from it, its session "
            <> sessionAge quietLast tPoke
            <> " old, and it handshook "
            <> show (round (tQuiet - tPoke) :: Int)
            <> "s later"
        )
    -- the following host, untouched by the re-up (no ssh) and with nothing sent from it: back like the kernel
    -- kit, on its own keepalive (25 s on its link: it has no endpoint of its own), measured
    waitForSecs 240 "the following host's handshake with the edge after the re-up" (edgeHandshake env.envFollowerPub)
    tFollower <- getPOSIXTime
    hPutStrLn stderr
        ( "TURNUP OVER SSH the following host handshook again "
            <> show (round (tFollower - tReup) :: Int)
            <> "s after the re-up's end (its session "
            <> sessionAge followerLast tUp5
            <> " old when the re-up started)"
        )
    (media5, pageM5) <- throughEdge "media" "10"
    assertBool ("media is served through the following host again: " <> take 200 pageM5) (media5 == ExitSuccess && followerPage `isInfixOf` pageM5)
    -- the Rust kit, untouched and idle too (its keepalive 25 s): boringtun drops a session REJECT_AFTER_TIME
    -- (180 s) after it was made and the next keepalive, finding none, starts a handshake; it does not rekey
    -- on a keepalive at 120 s as the kernel does. Measured: the bound is that plus a keepalive and a retry
    rk5 <- forRust "5" $ \_ -> do
        waitForSecs 300 "the idle Rust kit's handshake with the edge after the re-up (untouched, nothing sent from it)" (edgeHandshake rustyPub)
        tRust <- getPOSIXTime
        hPutStrLn stderr
            ( "TURNUP OVER SSH the idle Rust kit handshook again "
                <> show (round (tRust - tReup) :: Int)
                <> "s after the re-up's end ("
                <> show (round (tRust - tUp5) :: Int)
                <> "s after its start; its last handshake, as the edge saw it, "
                <> secondsSince rustyLast tUp5
                <> " before the re-up started)"
            )
        (rusty5, pageR5) <- throughEdge "rusty" "10"
        assertEqual "rusty is served through the Rust kit again" ExitSuccess rusty5
        assertBool ("the Rust kit's page again: " <> take 200 pageR5) (rustyPage `isInfixOf` pageR5)
        pure []
    active5 <- trim <$> onEdge ["systemctl", "is-active", "salmon-microdns.service"]
    assertEqual "microdns runs again" "active" active5
    waitForSecs 20 "microdns answering for the host's route again" ((== env.envEdgeIp) <$> answersFor "nas")
    waitForSecs 20 "microdns answering for the kit's route again" ((== env.envEdgeIp) <$> answersFor "blog")
    cert5 <- onEdge ["openssl", "x509", "-in", stateDir </> "acme/cert/wildcard.pem", "-noout", "-issuer", "-ext", "subjectAltName"]
    assertBool ("the edge holds a wildcard again: " <> cert5) (("DNS:*." <> domain) `isInfixOf` cert5 && "Pebble" `isInfixOf` cert5)
    account5 <- onEdge ["sha256sum", stateDir </> "acme/account/account.jwk"]
    assertEqual "on the same ACME account" account account5
    (blog5, page5) <- blogThroughEdge "10"
    assertEqual "blog is served through the kit again" ExitSuccess blog5
    assertBool ("the service's page again: " <> take 200 page5) (blogPage `isInfixOf` page5)
    doc5 <- LByteString.readFile hostDoc
    assertBool "the host document still verifies for nas, under the RSA key" (either (const False) (const True) (verifyHostDocument rsaPub "nas" doc5))

    rustyLast6 <- edgeHandshakeAt rustyPub

    -- 6. down again
    r6 <- run "tunnel-2.json" "down"
    expectOk "down (again)" r6
    noLink6 <- not <$> succeeds ["exec", env.envEdge, "ip", "link", "show", iface]
    assertBool "the edge's interface is gone again" noLink6
    hostPeers6 <- trim <$> onHost ["wg", "show", iface, "peers"]
    assertEqual "the host has no peer left again" "" hostPeers6

    -- 7. up again, the idle kit's session already older than 120 s: its first keepalive past 120 s starts a
    -- handshake (retried every 5 s, REKEY_TIMEOUT, while the edge is down), so it should be back within one
    -- keepalive interval (25 s) and a retry of the re-up, not 2 minutes later (measured: 17 s after the up's end)
    kitLast7 <- kitHandshakeAt
    lastAt <- maybe (assertFailure "the kit has no handshake to age") pure kitLast7
    let oldEnough = 125
    waitForSecs 200 ("the kit's session older than " <> show oldEnough <> " s") ((\now -> round now - lastAt >= oldEnough) <$> getPOSIXTime)
    tUp7 <- getPOSIXTime
    r7 <- run "tunnel-2.json" "up"
    expectOk "up (the kit's session older than 120 s)" r7
    tReup7 <- getPOSIXTime
    waitForSecs 40 "the host's handshake with the edge after the third up" (edgeHandshake env.envHostPub)
    waitForSecs 90 "the idle kit's handshake with the edge, its session older than 120 s at the re-up" (edgeHandshake kitPub)
    tBack7 <- getPOSIXTime
    hPutStrLn stderr
        ( "TURNUP OVER SSH the idle kit, its session "
            <> sessionAge kitLast7 tUp7
            <> " old when the re-up started, handshook again "
            <> show (round (tBack7 - tReup7) :: Int)
            <> "s after the re-up's end ("
            <> show (round (tBack7 - tUp7) :: Int)
            <> "s after its start)"
        )
    quietBack7 <- edgeHandshake quietPub
    assertBool "the quiet kit, sending nothing, has not come back on its own" (not quietBack7)
    (blog7, page7) <- blogThroughEdge "10"
    assertEqual "blog is served through the kit again (third up)" ExitSuccess blog7
    assertBool ("the service's page again (third up): " <> take 200 page7) (blogPage `isInfixOf` page7)
    rk7 <- forRust "7" $ \_ -> do
        waitForSecs 300 "the idle Rust kit's handshake with the edge after the third up" (edgeHandshake rustyPub)
        tRust7 <- getPOSIXTime
        hPutStrLn stderr
            ( "TURNUP OVER SSH the idle Rust kit, its last handshake "
                <> secondsSince rustyLast6 tUp7
                <> " before the third up started, handshook again "
                <> show (round (tRust7 - tReup7) :: Int)
                <> "s after the up's end"
            )
        (rusty7, pageR7) <- throughEdge "rusty" "10"
        assertEqual "rusty is served through the Rust kit again (third up)" ExitSuccess rusty7
        assertBool ("the Rust kit's page again (third up): " <> take 200 pageR7) (rustyPage `isInfixOf` pageR7)
        pure []
    rustyLast8 <- edgeHandshakeAt rustyPub

    -- 8. down a last time
    r8 <- run "tunnel-2.json" "down"
    expectOk "down (last)" r8
    noLink8 <- not <$> succeeds ["exec", env.envEdge, "ip", "link", "show", iface]
    assertBool "the edge's interface is gone at the end" noLink8

    -- 9. a long outage, for the Rust kit: the edge stays down until the kit's session is gone (180 s after its
    -- last handshake) and its handshake retries have given up (REKEY_ATTEMPT_TIME, 90 s, after that), then
    -- up; the kit must come back on its keepalive as the kernel kit does, without a restart
    rk9 <- forRust "9" $ \_ -> do
        lastR <- maybe (assertFailure "the Rust kit has no handshake to age") pure rustyLast8
        let longEnough = 180 + 90 + 20
        waitForSecs 400 ("the Rust kit's last handshake older than " <> show longEnough <> " s, the edge down") ((\now -> round now - lastR >= longEnough) <$> getPOSIXTime)
        tUp9 <- getPOSIXTime
        r9 <- run "tunnel-2.json" "up"
        expectOk "up (after a long outage)" r9
        tReup9 <- getPOSIXTime
        waitForSecs 40 "the host's handshake with the edge after the long outage" (edgeHandshake env.envHostPub)
        waitForSecs 90 "the kernel kit's handshake with the edge after the long outage" (edgeHandshake kitPub)
        tKernel9 <- getPOSIXTime
        waitForSecs 90 "the Rust kit's handshake with the edge after the long outage (untouched, not restarted)" (edgeHandshake rustyPub)
        tRust9 <- getPOSIXTime
        hPutStrLn stderr
            ( "TURNUP OVER SSH after a long outage (the Rust kit's last handshake "
                <> secondsSince rustyLast8 tUp9
                <> " before the up started), the kernel kit handshook "
                <> show (round (tKernel9 - tReup9) :: Int)
                <> "s and the Rust kit "
                <> show (round (tRust9 - tReup9) :: Int)
                <> "s after the up's end"
            )
        (rusty9, pageR9) <- throughEdge "rusty" "10"
        assertEqual "rusty is served through the Rust kit after the long outage" ExitSuccess rusty9
        assertBool ("the Rust kit's page after the long outage: " <> take 200 pageR9) (rustyPage `isInfixOf` pageR9)
        restarts <- trim <$> podmanOut ["inspect", "-f", "{{.RestartCount}}", env.envRustKit]
        assertEqual "the Rust kit was not restarted" "0" restarts
        -- boringtun had given up; the kit asked it for a handshake again (kit.rs, restart_due), and said so
        logs9 <- rustLogs
        assertBool ("the Rust kit says it started handshaking again: " <> unlines (lastN 6 (lines logs9))) ("handshaking again" `isInfixOf` logs9)
        r10 <- run "tunnel-2.json" "down"
        expectOk "down (after the long outage)" r10
        logs <- rustLogs
        pure [snd r9, snd r10, logs]

    -- no secret in what any run printed
    clientKey <- readFile (env.envDir </> "id")
    let privateHalf file = do
            signing <- LByteString.readFile (env.envDir </> file)
            case Aeson.decode signing of
                Just (Aeson.Object o) | Just (Aeson.String d) <- KeyMap.lookup "d" o -> pure (Text.unpack d)
                _ -> assertFailure ("the signing key " <> file <> " has no private half")
    signingD <- privateHalf "signing.jwk"
    -- an RSA JWK's private exponent; its p, q, dp, dq, qi are as secret, and as absent if d is
    rsaD <- privateHalf "signing-rsa.jwk"
    let clientKeyBody = concat (filter (not . ("-----" `isInfixOf`)) (lines clientKey))
    rustLogsEnd <- forRust "the secrets check" (\_ -> (: []) <$> rustLogs)
    followerKey <- trim <$> onFollower ["cat", wgKeyPath]
    logMEnd <- followerLog
    forM_ [("edge", edgeKey), ("host", hostKey), ("kit", kitKey), ("quiet kit", quietKey), ("Rust kit", rustyKey), ("following host", followerKey)] $ \(who, k) -> assertEqual ("the " <> who <> "'s key is a WireGuard key") 44 (length k)
    assertBool "the signing keys' private halves are there" (length signingD > 20 && length rsaD > 20)
    forM_ (zip [0 :: Int ..] (map snd [r0, r1, r2, r3, r3b, r3c, r4, r5, r6, r7, r8, k1, kq1] <> rk1 <> rk3 <> rk5 <> rk7 <> rk9 <> rustLogsEnd <> [logMEnd])) $ \(i, o) -> do
        assertBool ("output " <> show i <> " printed the edge's private key") (not (edgeKey `isInfixOf` o))
        assertBool ("output " <> show i <> " printed the host's private key") (not (hostKey `isInfixOf` o))
        assertBool ("output " <> show i <> " printed the kit's private key") (not (kitKey `isInfixOf` o))
        assertBool ("output " <> show i <> " printed the quiet kit's private key") (not (quietKey `isInfixOf` o))
        assertBool ("output " <> show i <> " printed the Rust kit's private key") (not (rustyKey `isInfixOf` o))
        assertBool ("output " <> show i <> " printed the following host's private key") (not (followerKey `isInfixOf` o))
        assertBool ("output " <> show i <> " printed the signing key's private half") (not (signingD `isInfixOf` o))
        assertBool ("output " <> show i <> " printed the RSA signing key's private exponent") (not (take 40 rsaD `isInfixOf` o))
        assertBool ("output " <> show i <> " printed the client's private key") (null clientKeyBody || not (take 40 clientKeyBody `isInfixOf` o))
    forM_ [doc1, doc3, docM1, docM3, join1, joinQ, joinR] $ \bytes ->
        assertBool "a published file holds no private key" (not (any (`isInfixOf` show bytes) [kitKey, quietKey, rustyKey, hostKey, followerKey, edgeKey, signingD, take 40 rsaD]))

-------------------------------------------------------------------------------
-- helpers

-- | The @alg@ of each signature in a signed envelope (@salmon-signed@).
signatureAlgs :: LByteString.ByteString -> [Text.Text]
signatureAlgs bytes = case Aeson.decode bytes of
    Just (Aeson.Object o) | Just (Aeson.Array sigs) <- KeyMap.lookup "signatures" o -> [a | Aeson.Object s <- foldr (:) [] sigs, Just (Aeson.String a) <- [KeyMap.lookup "alg" s]]
    _ -> []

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

-- | Exit code and output, without failing.
podmanOut2 :: [String] -> IO (ExitCode, String)
podmanOut2 args = (\(code, out, _) -> (code, out)) <$> readProcessWithExitCode "podman" args ""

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
