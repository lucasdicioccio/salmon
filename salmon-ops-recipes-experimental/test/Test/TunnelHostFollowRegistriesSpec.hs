{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | The @host_follow@ unit ("SreBox.TunnelHost") following its document
from a __git__ registry and from a __DNS index__ over __HTTPS__ (part 8 of
the tunnel's Layer 2 follow-ups). "Test.TunnelHostFollowSpec" ran the unit
with a directory registry, "Test.TunnelHostFollowEdgeSpec" with plain HTTP;
these are the other two kinds of @--follow@ address a host can be given
(@git+URL#BRANCH:SUBDIR@ and @dns:ZONE@), with the edge answering.

Layer 0: @config host-follow@ keeps both addresses (and a git registry over
@https:\/\/@) verbatim and the unit's @ExecStart=@ carries them; the teardown
names the git checkout it removes for a git registry only (either
transport), and renders as before for the other kinds.

Layer 2, under rootless podman, on a podman network of the test's own with
__no__ aardvark-dns (no host port), every container of
@localhost\/salmon-tunnel-l2-registries:1@ (the tunnel's image with git and
dnsmasq's binary, @test\/tunnel-l2\/Containerfile.registries@):

* __the edge__: started with @sleep@, @wg-tun@ at @10.77.0.1\/24@ on 51820
  set up by hand as in "Test.TunnelHostSpokeSpec";
* __the registry__: @git daemon@ serving a bare repository (the documents
  under @hosts\/@ on branch @main@, committed in the container) and nginx
  serving @https:\/\/registry.l2.test\/hosts\/nas.json@ with a certificate
  from a CA made for the run, and the same repository over smart HTTP at
  @https:\/\/registry.l2.test\/git\/hosts.git@ behind basic authentication
  (nginx proxying to @git http-backend@, run by a small Perl CGI server);
* __the DNS server__: dnsmasq answering @edge.l2.test@ (the file's
  @edge.endpoint_name@), @registry.l2.test@ and the index's @TXT@ at
  @nas.hosts.l2.test@, at an address fixed in the network, restarted on a
  new configuration to change the record;
* __the host__: booted with systemd, @NET_ADMIN@ in its own namespaces,
  dnsmasq as its only resolver, the run's CA in its trust store,
  @salmon-tunnel@ bind-mounted read-only.

The git case: @run up@ with @--registry
git+git:\/\/registry.l2.test\/hosts.git#main:hosts@, the loop clones and
applies, the host handshakes with the edge; a commit changing the
keepalive is applied; @run down@ leaves no unit, no peer and no state
directory (the checkout under the cache included).

The git-over-HTTPS case (part 10, feature @8ca3a6b1@): @run up@ with
@--registry git+https:\/\/registry.l2.test\/git\/hosts.git#main:hosts@ and no
credential on the host: every round fails (git's prompt is off) and nothing
is applied; the operator's credential helper in @\/etc\/gitconfig@: the loop
clones over smart HTTP and applies, the host handshakes; the branch
force-pushed to a commit that does not descend from the loop's: applied;
@run down@ removes the checkout. The password is in no output, journal,
access log or checkout configuration.

The DNS-index case: @run up@ with @--registry dns:hosts.l2.test@, the loop
looks the record up and fetches the URL it announces over HTTPS; while the
record does not move the store is not asked again; a record announcing a
digest the store does not serve is refused (@IndexMismatch@) and the
document in force stays; the record fixed, the new document is applied;
@run down@.

No output and no journal line holds the host's private key or the signing
key's @d@.

Needs, else skipped loudly (reported as passing): @podman@, the image
(@SALMON_TEST_TUNNEL_REGISTRIES_IMAGE@), and @salmon-tunnel@
(@SALMON_TEST_TUNNEL_BIN@, else the PATH). It pulls nothing and builds
nothing.
-}
module Test.TunnelHostFollowRegistriesSpec (
    tests,

    -- * For "Test.TunnelHostFollowGitSshSpec", which runs the same set-up from another image
    Env (..),
    Resource,
    acquireWith,
    release,
    Host (..),
    hostOf,
    upAndHandshake,
    noSecrets,
    stateDirGone,
    commitDocument,
    commitDocumentWith,
    expectOk,
    registryName,
    stateDir,
    unit,
    lastLines,
    trim,
    podman,
    podmanOut,
    succeeds,
    waitForSecs,
    randomHex,
) where

import Control.Concurrent (threadDelay)
import Control.Exception (SomeException, try)
import Control.Monad (forM_, unless, void, when)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString as ByteString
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
import System.IO (IOMode (ReadMode), hPutStrLn, stderr, withBinaryFile)
import System.IO.Temp (createTempDirectory)
import System.Posix.Process (getProcessID)
import System.Process (readProcessWithExitCode)
import Test.Tasty (TestTree, testGroup, withResource)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)
import Text.Printf (printf)
import Text.Read (readMaybe)

import Salmon.Actions.Follow (digestOf, unDigest)
import qualified Salmon.Actions.Follow.Registry as Registry
import qualified Salmon.Actions.Follow.Registry.Git as Git
import qualified Salmon.Actions.Follow.Signature as Signature
import qualified Salmon.Builtin.Nodes.Systemd as Systemd
import Salmon.Op.Configure (Configure (..))
import qualified SreBox.TunnelHost as Host
import SreBox.TunnelTurnup
import qualified SreBox.WireGuardMesh as Mesh

tests :: TestTree
tests =
    testGroup
        "TunnelHostFollowRegistriesSpec: the host-follow unit with a git registry and a DNS index over HTTPS"
        [ testGroup "Layer 0" layer0
        , layer2
        ]

-------------------------------------------------------------------------------
-- the tunnel file

edgeName :: Text
edgeName = "edge.l2.test"

registryName :: String
registryName = "registry.l2.test"

zone :: String
zone = "hosts.l2.test"

gitRegistry :: String
gitRegistry = "git+git://" <> registryName <> "/hosts.git#main:hosts"

-- | The same repository over smart HTTP, behind nginx's TLS and basic authentication.
gitHttpsRegistry :: String
gitHttpsRegistry = "git+https://" <> registryName <> "/git/hosts.git#main:hosts"

dnsRegistry :: String
dnsRegistry = "dns:" <> zone

placeholderKey :: Text
placeholderKey = "bmFzLXB1YmxpYy1rZXktbm90LXJlYWQtaGVyZS0wMDA="

-- | One host peer, @nas@, and @edge.endpoint_name@ (as "Test.TunnelHostFollowEdgeSpec").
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
    [ testCase "config host-follow keeps a git (git:// and https://) and a DNS-index registry as given, and the unit's ExecStart= carries them" $
        forM_ [Text.pack gitRegistry, Text.pack gitHttpsRegistry, Text.pack dnsRegistry] $ \reg -> do
            d <- runConfigure configure (SeedHostFollow "nas" reg Nothing (Just 5) Nothing)
            h <- case d of
                DirHostFollow h -> pure h
                _ -> assertFailure "not a host_follow directive"
            assertEqual "the registry, verbatim" reg h.follow_registry
            assertEqual "no problem with it" [] (Host.hostFollowProblems h)
            let rendered = Systemd.render_config (Host.hostServeUnitConfig h)
                execs = [l | l <- Text.lines rendered, "ExecStart=" `Text.isPrefixOf` l]
            assertEqual
                "ExecStart="
                ["ExecStart=/var/lib/salmon-tunnel-host/nas/salmon-tunnel run serve --follow " <> reg <> " --label nas --follow-base 5 --follow-cache /var/lib/salmon-tunnel-host/nas/cache --listen /var/lib/salmon-tunnel-host/nas/serve.sock"]
                execs
    , testCase "the git checkout the teardown removes: under the cache for a git registry, none for the other kinds" $ do
        let h reg = Host.hostFollow "nas" reg Nothing
        assertEqual "git" (Just "/var/lib/salmon-tunnel-host/nas/cache/checkout") (Host.hostGitCheckout (h (Text.pack gitRegistry)))
        source <- either (assertFailure . Text.unpack) pure (Git.parseSource (Text.drop 4 (Text.pack gitRegistry)))
        loops <- Registry.defaultWorkdir (Just "/var/lib/salmon-tunnel-host/nas/cache") source
        assertEqual "where the loop checks out (its --follow-cache, no --follow-workdir)" (Just loops) (Host.hostGitCheckout (h (Text.pack gitRegistry)))
        httpsSource <- either (assertFailure . Text.unpack) pure (Git.parseSource (Text.drop 4 (Text.pack gitHttpsRegistry)))
        httpsLoops <- Registry.defaultWorkdir (Just "/var/lib/salmon-tunnel-host/nas/cache") httpsSource
        assertEqual "git over https: the same checkout" (Just httpsLoops) (Host.hostGitCheckout (h (Text.pack gitHttpsRegistry)))
        assertEqual "git over https: the URL the loop clones" ("https://" <> Text.pack registryName <> "/git/hosts.git") httpsSource.sourceUrl
        forM_ ["/srv/hosts", "http://registry.example.test/hosts", "https://registry.example.test/hosts/{label}.json", Text.pack dnsRegistry, "s3://bucket/hosts", "gs://bucket/hosts"] $ \reg ->
            assertEqual (Text.unpack reg) Nothing (Host.hostGitCheckout (h reg))
    , testCase "the teardown's notes: unchanged for a directory, HTTP or DNS registry, the checkout named for git" $ do
        let notesOf reg = Host.spokeTeardownNotes (Host.hostFollow "nas" reg (Just "/srv/hosts.pub"))
            before = ["reads /var/lib/salmon-tunnel-host/nas/cache/nas.applied.json at down, verified for label nas under /srv/hosts.pub", "does nothing at up: the loop applies the document"]
        forM_ ["/srv/hosts", "http://registry.example.test/hosts", Text.pack dnsRegistry] $ \reg ->
            assertEqual (Text.unpack reg) before (notesOf reg)
        forM_ [gitRegistry, gitHttpsRegistry] $ \reg ->
            assertEqual
                reg
                (before <> ["removes the git registry's checkout /var/lib/salmon-tunnel-host/nas/cache/checkout at down, after the cache entry"])
                (notesOf (Text.pack reg))
    ]
  where
    runConfigure (Configure f) = f

-------------------------------------------------------------------------------
-- Layer 2

registriesImage :: String
registriesImage = "localhost/salmon-tunnel-l2-registries:1"

iface :: String
iface = "wg-tun"

hostKeyPath :: String
hostKeyPath = "/etc/wireguard/salmon-tunnel-tun/wireguard/private.key"

unit :: String
unit = "salmon-tunnel-host-nas.service"

stateDir :: String
stateDir = "/var/lib/salmon-tunnel-host/nas"

data Env = Env
    { envTunnel :: FilePath
    , envImage :: String
    , envDir :: FilePath
    , envNet :: String
    , envEdge :: String
    , envRegistry :: String
    , envDns :: String
    , envHost :: String
    }

type Resource = Either String (Env, IO ())

layer2 :: TestTree
layer2 =
    withResource acquire release $ \getEnv ->
        testGroup
            "Layer 2 (an edge, a git registry, a DNS index over HTTPS, a systemd host)"
            [ testCase "host-follow from git: clone, a handshake, a commit applied, run down removes the checkout" $
                withEnv getEnv gitCase
            , testCase "host-follow from git over HTTPS (smart HTTP, basic auth): refused without a credential, cloned with the host's, a force-push applied, run down" $
                withEnv getEnv gitHttpsCase
            , testCase "host-follow from a DNS index over HTTPS: the record's digest decides, a mismatch refused, run down" $
                withEnv getEnv dnsCase
            ]
  where
    withEnv getEnv k = do
        r <- getEnv
        case r of
            Left why -> hPutStrLn stderr ("SKIPPED: " <> why <> "; this Layer 2 test needs it to run for real")
            Right (env, _) -> k env

acquire :: IO Resource
acquire = acquireWith registriesImage "SALMON_TEST_TUNNEL_REGISTRIES_IMAGE" "Containerfile.registries" "salmon-hfr-"

{- | The set-up below from an image (its default, the variable naming
another, its Containerfile under @test\/tunnel-l2@, for the skip message)
and with containers named by a prefix of the caller's.
-}
acquireWith :: String -> String -> String -> String -> IO Resource
acquireWith defaultImage imageVar containerfile prefix = do
    hasPodman <- isJust <$> findExecutable "podman"
    image <- maybe defaultImage id <$> lookupEnv imageVar
    fromEnv <- lookupEnv "SALMON_TEST_TUNNEL_BIN"
    bin <- maybe (findExecutable "salmon-tunnel") (pure . Just) fromEnv
    binOk <- maybe (pure False) doesFileExist bin
    imageOk <- if hasPodman then succeeds ["image", "exists", image] else pure False
    case bin of
        _ | not hasPodman -> pure (Left "`podman` not found on PATH")
        _
            | not imageOk ->
                pure (Left ("the image " <> image <> " is not built (podman build --pull=never -t " <> defaultImage <> " -f salmon-ops-recipes-experimental/test/tunnel-l2/" <> containerfile <> " salmon-ops-recipes-experimental/test/tunnel-l2, after the images it is built from)"))
        Just b | binOk -> do
            suffix <- uniqueSuffix
            tmp <- getTemporaryDirectory
            dir <- createTempDirectory tmp "salmon-tunnel-host-follow-registries"
            let name what = prefix <> what <> "-" <> suffix
                env = Env b image dir (name "net") (name "edge") (name "registry") (name "dns") (name "host")
                stop = do
                    forM_ [env.envHost, env.envDns, env.envRegistry, env.envEdge] $ \c ->
                        void (readProcessWithExitCode "podman" ["rm", "-f", "-t", "1", c] "")
                    void (readProcessWithExitCode "podman" ["network", "rm", "-f", env.envNet] "")
                    present <- doesDirectoryExist env.envDir
                    -- the registry's repository was written by the container's root (this user, outside)
                    when present (removeDirectoryRecursive env.envDir)
            started <- try (setUp env)
            case started of
                Left (e :: SomeException) -> do
                    stop
                    ioError (userError ("setting up the host-follow-registries Layer 2 test failed: " <> show e))
                Right () -> pure (Right (env, stop))
        _ -> pure (Left "no salmon-tunnel binary (SALMON_TEST_TUNNEL_BIN or `salmon-tunnel` on PATH)")

release :: Resource -> IO ()
release (Right (_, stop)) = stop
release (Left _) = pure ()

{- | The network (no aardvark-dns), the edge, the run's CA and the
registry's certificate, the registry (git daemon and nginx over HTTPS), the
DNS server at a fixed address, and the host booted with systemd.
-}
setUp :: Env -> IO ()
setUp env = do
    podman ["network", "create", "--disable-dns", env.envNet]
    podman ["run", "-d", "--name", env.envEdge, "--network", env.envNet, "--cap-add", "NET_ADMIN", "--entrypoint", "sleep", env.envImage, "infinity"]
    edgePub <- edgeWithKey env
    writeFile (env.envDir </> "edge.pub") edgePub
    key <- Signature.generateKeyPair
    Signature.writeKeyPair (env.envDir </> "signing") key
    forM_ ["tls", "git", "work", "www" </> "hosts"] $ \d -> createDirectoryIfMissing True (env.envDir </> d)
    -- the git-over-HTTPS password: made here, kept in a file of the run, never on an argv
    password <- randomHex 16
    writeFile (env.envDir </> "git.password") password
    writeFile (env.envDir </> "git-http-backend.pl") gitHttpBackendScript
    -- a CA for the run and the registry's certificate, made in a throwaway container
    podman
        [ "run", "--rm", "--network", "none", "-v", env.envDir </> "tls" <> ":/tls:Z", "-v", env.envDir </> "git.password" <> ":/git.password:ro,Z", "--entrypoint", "sh", env.envImage, "-c"
        , unwords
            [ "set -e; cd /tls; umask 077;"
            , "openssl req -x509 -newkey ec -pkeyopt ec_paramgen_curve:P-256 -nodes -days 2 -subj /CN=salmon-l2-test-ca -keyout ca.key -out ca.crt 2>/dev/null;"
            , "openssl req -newkey ec -pkeyopt ec_paramgen_curve:P-256 -nodes -subj /CN=" <> registryName <> " -keyout registry.key -out registry.csr 2>/dev/null;"
            , "printf 'subjectAltName=DNS:" <> registryName <> "\\n' > ext;"
            , "openssl x509 -req -in registry.csr -CA ca.crt -CAkey ca.key -CAcreateserial -days 2 -extfile ext -out registry.crt 2>/dev/null;"
            , "printf 'salmon:%s\\n' \"$(openssl passwd -apr1 -in /git.password)\" > htpasswd;"
            , "chmod 0644 ca.crt registry.crt registry.key htpasswd"
            ]
        ]
    writeFile (env.envDir </> "registry.conf") $
        unlines
            [ "server {"
            , "  listen 443 ssl;"
            , "  server_name " <> registryName <> ";"
            , "  ssl_certificate /tls/registry.crt;"
            , "  ssl_certificate_key /tls/registry.key;"
            , "  root /srv/www;"
            , "  location /git/ {"
            , "    auth_basic salmon-l2-test;"
            , "    auth_basic_user_file /tls/htpasswd;"
            , "    client_max_body_size 0;"
            , "    proxy_set_header X-Remote-User $remote_user;"
            , "    proxy_pass http://127.0.0.1:8081;"
            , "  }"
            , "}"
            ]
    podman
        [ "run", "-d", "--name", env.envRegistry, "--network", env.envNet
        , "-v", env.envDir </> "tls" <> ":/tls:ro,Z"
        , "-v", env.envDir </> "registry.conf" <> ":/etc/nginx/conf.d/registry.conf:ro,Z"
        , "-v", env.envDir </> "www" <> ":/srv/www:ro,Z"
        , "-v", env.envDir </> "git" <> ":/srv/git:Z"
        , "-v", env.envDir </> "work" <> ":/srv/work:Z"
        , "-v", env.envDir </> "git-http-backend.pl" <> ":/srv/git-http-backend.pl:ro,Z"
        , "--entrypoint", "sh", env.envImage, "-c"
        , "git init -q --bare -b main /srv/git/hosts.git && git daemon --reuseaddr --export-all --base-path=/srv/git --detach /srv/git && { perl /srv/git-http-backend.pl & } && exec nginx -g 'daemon off;'"
        ]
    regIp <- addressOf env.envRegistry
    edgeIp <- addressOf env.envEdge
    writeFile (env.envDir </> "addresses") (unlines [edgeIp, regIp])
    subnet <- trim <$> podmanOut ["network", "inspect", "-f", "{{range .Subnets}}{{.Subnet}}{{end}}", env.envNet]
    let dnsIp = reverse (dropWhile (/= '.') (reverse (takeWhile (/= '/') subnet))) <> "250"
    writeFile (env.envDir </> "dns.ip") dnsIp
    writeDnsConf env Nothing
    podman
        [ "run", "-d", "--name", env.envDns, "--network", env.envNet, "--ip", dnsIp
        , "-v", env.envDir </> "dnsmasq.conf" <> ":/etc/salmon-dnsmasq.conf:ro,Z"
        , "--entrypoint", "dnsmasq", env.envImage
        , "-k", "--user=root", "--conf-file=/etc/salmon-dnsmasq.conf"
        ]
    waitForSecs 30 "the registry answering over HTTPS and git" $ do
        www <- succeeds ["exec", env.envRegistry, "curl", "-sS", "-o", "/dev/null", "--cacert", "/tls/ca.crt", "--resolve", registryName <> ":443:127.0.0.1", "https://" <> registryName <> "/"]
        git <- succeeds ["exec", env.envRegistry, "git", "ls-remote", "git://127.0.0.1/hosts.git"]
        -- the smart-HTTP backend behind nginx, asked directly (no authentication there)
        smart <- succeeds ["exec", env.envRegistry, "curl", "-sSf", "-o", "/dev/null", "http://127.0.0.1:8081/git/hosts.git/info/refs?service=git-upload-pack"]
        pure (www && git && smart)
    podman
        [ "run", "-d", "--name", env.envHost, "--network", env.envNet, "--dns", dnsIp, "--cap-add", "NET_ADMIN"
        , "-v", env.envTunnel <> ":/usr/local/bin/salmon-tunnel:ro,Z"
        , "-v", env.envDir </> "signing.pub" <> ":/srv/hosts.pub:ro,Z"
        , "-v", env.envDir </> "tls" </> "ca.crt" <> ":/usr/local/share/ca-certificates/salmon-l2-test-ca.crt:ro,Z"
        , env.envImage
        ]
    waitSystemd env
    podman ["exec", env.envHost, "update-ca-certificates"]
    waitForSecs 30 "the host resolving the test's names through dnsmasq" $ do
        (_, out, _) <- readProcessWithExitCode "podman" ["exec", env.envHost, "dig", "+short", Text.unpack edgeName] ""
        pure (trim out == edgeIp)

{- | dnsmasq's configuration: the edge's and the registry's names, and the
index record for @nas@ when given (the announced URL and digest).
-}
writeDnsConf :: Env -> Maybe (String, String) -> IO ()
writeDnsConf env record = do
    [edgeIp, regIp] <- lines <$> readFile (env.envDir </> "addresses")
    let path = env.envDir </> "dnsmasq.conf"
    writeFile (path <> ".new") $
        unlines $
            [ "no-resolv"
            , "no-hosts"
            , "log-queries"
            , "log-facility=-"
            , "host-record=" <> Text.unpack edgeName <> "," <> edgeIp
            , "host-record=" <> registryName <> "," <> regIp
            ]
                <> ["txt-record=nas." <> zone <> ",\"v=salmon1 url=" <> url <> " sha256=" <> hex <> "\"" | Just (url, hex) <- [record]]
    renameFile (path <> ".new") path

-- | Point the index at a URL and digest, and restart dnsmasq to serve it.
announce :: Env -> String -> String -> IO ()
announce env url hex = do
    writeDnsConf env (Just (url, hex))
    podman ["restart", "-t", "1", env.envDns]
    waitForSecs 30 "dnsmasq serving the new record" $ do
        (_, out, _) <- readProcessWithExitCode "podman" ["exec", env.envHost, "dig", "+short", "TXT", "nas." <> zone] ""
        pure (hex `isInfixOf` out)

-- | The host's signed document for this keepalive.
signedDocument :: Env -> Maybe Int -> IO LByteString.ByteString
signedDocument env keepalive = do
    edgePub <- Text.pack . trim <$> readFile (env.envDir </> "edge.pub")
    key <- either (ioError . userError . Text.unpack) pure =<< Signature.readPrivateKeyFile (env.envDir </> "signing")
    either (ioError . userError . Text.unpack) pure =<< signHostDocument key "nas" (renderHostDocument (tunnelOf keepalive) (nasSpecOf keepalive edgePub))

-- | Commit the document for this keepalive as @hosts/nas.json@ on @main@ and push it to the served repository.
commitDocument :: Env -> Maybe Int -> IO ()
commitDocument = commitDocumentWith False

{- | 'commitDocument', or with @True@ amend the branch's last commit and
force-push it: the served branch then points at a commit that does not
descend from the one the loop has.
-}
commitDocumentWith :: Bool -> Env -> Maybe Int -> IO ()
commitDocumentWith amend env keepalive = do
    doc <- signedDocument env keepalive
    createDirectoryIfMissing True (env.envDir </> "work" </> "hosts")
    LByteString.writeFile (env.envDir </> "work" </> "hosts" </> "nas.json") doc
    podman
        [ "exec", env.envRegistry, "sh", "-c"
        , unwords
            [ "set -e; cd /srv/work; [ -d .git ] || git init -q -b main;"
            , "git add hosts/nas.json;"
            , "git -c user.name=salmon-l2-test -c user.email=test@l2.test -c commit.gpgsign=false commit -q " <> (if amend then "--amend " else "") <> "-m 'nas keepalive " <> maybe "default" show keepalive <> "';"
            , "git push -q " <> (if amend then "--force " else "") <> "/srv/git/hosts.git main"
            ]
        ]

-- | Serve the document for this keepalive at @https://registry.l2.test/hosts/nas.json@; its digest.
serveDocument :: Env -> Maybe Int -> IO String
serveDocument env keepalive = do
    doc <- signedDocument env keepalive
    let hosts = env.envDir </> "www" </> "hosts"
    LByteString.writeFile (hosts </> ".nas.json.new") doc
    renameFile (hosts </> ".nas.json.new") (hosts </> "nas.json")
    pure (Text.unpack (digestOf doc).unDigest)

waitSystemd :: Env -> IO ()
waitSystemd env =
    waitForSecs 60 "the host's systemd" $ do
        (_, out, _) <- readProcessWithExitCode "podman" ["exec", env.envHost, "systemctl", "is-system-running"] ""
        pure (trim out `elem` ["running", "degraded"])

-------------------------------------------------------------------------------
-- the host, seen from the test

data Host = Host
    { runWith :: String -> String -> IO (ExitCode, String)
    , onHost :: [String] -> IO String
    , property :: String -> IO String
    , peersNow :: IO [String]
    , endpoint :: IO String
    , keepalive :: IO String
    , handshakeNow :: IO Bool
    , journal :: IO String
    , applied :: IO Int
    }

hostOf :: Env -> String -> Host
hostOf env edgePub =
    Host{runWith, onHost, property, peersNow, endpoint, keepalive, handshakeNow, journal, applied}
  where
    runWith registry base = do
        (code, out, err) <-
            readProcessWithExitCode
                "podman"
                [ "exec", env.envHost, "sh", "-c"
                , "salmon-tunnel config host-follow --peer nas --registry '" <> registry <> "' --follow-key /srv/hosts.pub --follow-base 5 | salmon-tunnel run " <> base
                ]
                ""
        hPutStrLn stderr ("HOST FOLLOW REGISTRIES " <> registry <> " run " <> base <> ": exit " <> show code)
        pure (code, out <> err)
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
    -- the host's own view: a handshake with the edge since the peer was (re)made
    handshakeNow = do
        (_, out, _) <- readProcessWithExitCode "podman" ["exec", env.envHost, "wg", "show", iface, "latest-handshakes"] ""
        pure (or [maybe False (> (0 :: Int)) (readMaybe h) | [p, h] <- words <$> lines out, p == edgePub])
    journal = onHost ["journalctl", "-u", unit, "--no-pager", "-o", "cat"]
    applied = length . filter ("1 seed(s) up" `isInfixOf`) . lines <$> journal

expectOk :: String -> (ExitCode, String) -> IO ()
expectOk label (code, o) =
    unless (code == ExitSuccess) $
        assertFailure ("run " <> label <> " failed: " <> unlines [take 600 l | l <- lines o, any (`isInfixOf` l) ["Failed", "Blocked", "stderr", "rror", "denied", "refused", "xception"]])

{- | Up, the document applied, the edge told the host's public key (from
@wg show@), a handshake seen from the host.
-}
upAndHandshake :: Env -> Host -> String -> IO (ExitCode, String)
upAndHandshake env h registry = do
    edgePub <- trim <$> readFile (env.envDir </> "edge.pub")
    [edgeIp, _] <- lines <$> readFile (env.envDir </> "addresses")
    r <- h.runWith registry "up"
    expectOk ("up from " <> registry) r
    assertEqual "the unit is active" "active" =<< h.property "ActiveState"
    t0 <- getPOSIXTime
    waitForSecs 90 ("the loop applying the document from " <> registry) ((== [edgePub]) <$> h.peersNow)
    t1 <- getPOSIXTime
    hPutStrLn stderr ("HOST FOLLOW REGISTRIES: " <> registry <> " applied " <> show (round (t1 - t0) :: Int) <> " s after run up")
    assertEqual "WireGuard resolved edge.l2.test (dnsmasq) to the edge" (edgeIp <> ":51820") =<< h.endpoint
    assertEqual "the host keeps the link alive" "25" =<< h.keepalive
    hostPub <- trim <$> h.onHost ["wg", "show", iface, "public-key"]
    podman ["exec", env.envEdge, "wg", "set", iface, "peer", hostPub, "allowed-ips", "10.77.0.10/32"]
    waitForSecs 60 "a handshake between the host and the edge" h.handshakeNow
    pure r

-- | Nothing printed holds the host's private key or the signing key's @d@.
noSecrets :: Env -> Host -> [String] -> IO ()
noSecrets env h outputs0 = do
    hostKey <- trim <$> h.onHost ["cat", hostKeyPath]
    assertEqual "the host's key is a WireGuard key" 44 (length hostKey)
    fullJournal <- h.onHost ["journalctl", "--no-pager", "-o", "cat"]
    let outputs = fullJournal : outputs0
    forM_ (zip [1 :: Int ..] outputs) $ \(i, o) ->
        assertBool ("output " <> show i <> " holds the host's private key") (not (hostKey `isInfixOf` o))
    private <- LByteString.readFile (env.envDir </> "signing")
    case Aeson.decode private of
        Just (Aeson.Object o) | Just (Aeson.String d) <- KeyMap.lookup "d" o ->
            forM_ (zip [1 :: Int ..] outputs) $ \(i, out) ->
                assertBool ("output " <> show i <> " holds the signing key") (not (Text.unpack d `isInfixOf` out))
        _ -> assertFailure "the signing key has no d member"

stateDirGone :: Env -> IO ()
stateDirGone env = do
    (code, out, _) <- readProcessWithExitCode "podman" ["exec", env.envHost, "ls", "-A", stateDir] ""
    assertBool ("the state directory is gone (checkout included): " <> out) (code /= ExitSuccess)

-------------------------------------------------------------------------------
-- the git case

gitCase :: Env -> IO ()
gitCase env = do
    edgePub <- trim <$> readFile (env.envDir </> "edge.pub")
    let h = hostOf env edgePub
    commitDocument env Nothing
    r1 <- upAndHandshake env h gitRegistry
    journal1 <- h.journal
    assertBool ("the loop says it applied the document: " <> lastLines journal1) ("follow: nas id=salmon-tunnel tun nas" `isInfixOf` journal1)
    served1 <- trim <$> podmanOut ["exec", env.envRegistry, "git", "-C", "/srv/git/hosts.git", "rev-parse", "main"]
    checkout1 <- trim <$> h.onHost ["git", "-C", stateDir </> "cache" </> "checkout", "rev-parse", "HEAD"]
    assertEqual "the checkout under the cache is at the served commit" served1 checkout1
    applied1 <- h.applied

    -- a commit changing the keepalive is applied
    threadDelay (12 * 1000000)
    applied1' <- h.applied
    assertEqual "rounds on the same commit applied nothing more" applied1 applied1'
    commitDocument env (Just 20)
    waitForSecs 90 "the loop applying the committed change" ((== "20") <$> h.keepalive)
    applied2 <- h.applied
    assertBool ("a second application in the journal: " <> show (applied1, applied2)) (applied2 > applied1)
    served2 <- trim <$> podmanOut ["exec", env.envRegistry, "git", "-C", "/srv/git/hosts.git", "rev-parse", "main"]
    checkout2 <- trim <$> h.onHost ["git", "-C", stateDir </> "cache" </> "checkout", "rev-parse", "HEAD"]
    assertEqual "the checkout followed the branch" served2 checkout2

    -- down: no unit, no peer, no state directory (the checkout included)
    downs <- downCleanGit h
    stateDirGone env
    noSecrets env h (snd r1 : map snd downs)
  where
    downCleanGit :: Host -> IO [(ExitCode, String)]
    downCleanGit h = do
        r1 <- h.runWith gitRegistry "down"
        expectOk "down from git" r1
        assertEqual "the unit is gone" "not-found" =<< h.property "LoadState"
        assertEqual "no peer left" [] =<< h.peersNow
        r2 <- h.runWith gitRegistry "down"
        expectOk "down (2) from git" r2
        pure [r1, r2]

-------------------------------------------------------------------------------
-- the git-over-HTTPS case

{- | Git over HTTPS, smart HTTP: nginx (TLS from the run's CA, basic
authentication) in front of @git http-backend@. Before the host has a
credential the loop's rounds fail (git's prompt is off: they fail rather
than hang) and nothing is applied; with the operator's credential helper in
@\/etc\/gitconfig@ (salmon's unit carries no credential) the loop clones and
applies; a force-pushed branch is followed; @run down@ removes the
checkout. The password is nowhere in what anything printed or logged.
-}
gitHttpsCase :: Env -> IO ()
gitHttpsCase env = do
    edgePub <- trim <$> readFile (env.envDir </> "edge.pub")
    password <- readFile (env.envDir </> "git.password")
    let h = hostOf env edgePub
        checkout = stateDir </> "cache" </> "checkout"
        -- the registry's access log, the lines of git's requests for the repository
        gitRequests = do
            access <- podmanOut ["exec", env.envRegistry, "cat", "/var/log/nginx/access.log"]
            pure [l | l <- lines access, "/git/hosts.git/" `isInfixOf` l, "\"git/" `isInfixOf` l]
        statusOf l = case drop 1 (dropWhile (/= "HTTP/1.1\"") (words l)) of
            (st : _) -> st
            [] -> ""
    commitDocument env Nothing

    -- no credential on the host: the unit runs, every round fails, nothing applied
    r0 <- h.runWith gitHttpsRegistry "up"
    expectOk "up from git over https, no credential" r0
    assertEqual "the unit is active" "active" =<< h.property "ActiveState"
    waitForSecs 60 "two failed rounds in a row" (("2 failed round(s) in a row" `isInfixOf`) <$> h.journal)
    journal0 <- h.journal
    assertBool ("git's prompt is off, so the round failed instead of waiting: " <> lastLines journal0) ("terminal prompts disabled" `isInfixOf` journal0)
    assertEqual "nothing applied" [] =<< h.peersNow
    assertEqual "the unit stays active" "active" =<< h.property "ActiveState"
    refused <- gitRequests
    assertBool ("nginx refused git without a credential: " <> unlines refused) (not (null refused) && all ((== "401") . statusOf) refused)

    -- the operator's credential helper, outside salmon: git asks it, the loop's argv and the unit hold nothing
    (credCode, _, credErr) <-
        readProcessWithExitCode
            "podman"
            ["exec", "-i", env.envHost, "sh", "-c", "umask 077; cat > /etc/salmon-l2-git-credentials"]
            ("https://salmon:" <> password <> "@" <> registryName <> "\n")
    unless (credCode == ExitSuccess) $ assertFailure ("writing the host's git credential failed: " <> credErr)
    podman ["exec", env.envHost, "git", "config", "--system", "credential.helper", "store --file=/etc/salmon-l2-git-credentials"]
    r1 <- upAndHandshake env h gitHttpsRegistry
    journal1 <- h.journal
    assertBool ("the loop says it applied the document: " <> lastLines journal1) ("follow: nas id=salmon-tunnel tun nas" `isInfixOf` journal1)
    served1 <- trim <$> podmanOut ["exec", env.envRegistry, "git", "-C", "/srv/git/hosts.git", "rev-parse", "main"]
    checkout1 <- trim <$> h.onHost ["git", "-C", checkout, "rev-parse", "HEAD"]
    assertEqual "the checkout under the cache is at the served commit" served1 checkout1
    origin <- trim <$> h.onHost ["git", "-C", checkout, "config", "remote.origin.url"]
    assertEqual "the checkout's remote is the URL as given, no credential in it" ("https://" <> registryName <> "/git/hosts.git") origin
    requests1 <- gitRequests
    hPutStrLn stderr ("HOST FOLLOW REGISTRIES: git over https, the registry's answers so far: " <> unwords (map statusOf requests1))
    assertBool
        ("smart HTTP: an authenticated upload-pack POST answered 200: " <> unlines requests1)
        (any (\l -> "POST /git/hosts.git/git-upload-pack" `isInfixOf` l && statusOf l == "200" && " salmon [" `isInfixOf` l) requests1)
    assertBool
        ("no dumb-protocol object fetches: " <> unlines requests1)
        (not (any (\l -> "/git/hosts.git/objects/" `isInfixOf` l) requests1))
    applied1 <- h.applied

    -- the branch force-pushed: the served commit does not descend from the loop's
    commitDocumentWith True env (Just 15)
    served2 <- trim <$> podmanOut ["exec", env.envRegistry, "git", "-C", "/srv/git/hosts.git", "rev-parse", "main"]
    (ancestor, _, _) <- readProcessWithExitCode "podman" ["exec", env.envRegistry, "git", "-C", "/srv/git/hosts.git", "merge-base", "--is-ancestor", served1, served2] ""
    assertBool "the push rewrote the branch" (served1 /= served2 && ancestor /= ExitSuccess)
    waitForSecs 90 "the loop applying the force-pushed branch" ((== "15") <$> h.keepalive)
    applied2 <- h.applied
    assertBool ("a second application in the journal: " <> show (applied1, applied2)) (applied2 > applied1)
    checkout2 <- trim <$> h.onHost ["git", "-C", checkout, "rev-parse", "HEAD"]
    assertEqual "the checkout followed the rewritten branch" served2 checkout2
    gitConfig <- h.onHost ["cat", checkout </> ".git" </> "config"]

    -- down: no unit, no peer, no state directory (the checkout included)
    d1 <- h.runWith gitHttpsRegistry "down"
    expectOk "down from git over https" d1
    assertEqual "the unit is gone" "not-found" =<< h.property "LoadState"
    assertEqual "no peer left" [] =<< h.peersNow
    d2 <- h.runWith gitHttpsRegistry "down"
    expectOk "down (2) from git over https" d2
    stateDirGone env
    access <- podmanOut ["exec", env.envRegistry, "cat", "/var/log/nginx/access.log"]
    let outputs = [snd r0, snd r1, snd d1, snd d2, access, gitConfig]
    noSecrets env h outputs
    fullJournal <- h.onHost ["journalctl", "--no-pager", "-o", "cat"]
    assertEqual "the password is a fresh one" 32 (length password)
    forM_ (zip [1 :: Int ..] (fullJournal : outputs)) $ \(i, o) ->
        assertBool ("output " <> show i <> " holds the git password") (not (password `isInfixOf` o))
    -- the credential was the operator's, so it is the test's to take away
    podman ["exec", env.envHost, "sh", "-c", "git config --system --unset credential.helper; rm -f /etc/salmon-l2-git-credentials"]

{- | A smart-HTTP CGI server for @git http-backend@, on @127.0.0.1:8081@
behind nginx: one forked child per request (HTTP\/1.0, nginx buffers the
body and sends its length), the request's headers handed over as @HTTP_*@
(@Git-Protocol@ among them), the CGI's @Status:@ made the status line.
Perl because the image has it and git, and nothing that runs a CGI.
-}
gitHttpBackendScript :: String
gitHttpBackendScript =
    unlines
        [ "use strict; use warnings; use IO::Socket::INET;"
        , "$SIG{CHLD} = 'IGNORE';"
        , "my $s = IO::Socket::INET->new(LocalAddr => '127.0.0.1', LocalPort => 8081, Listen => 16, ReuseAddr => 1) or die \"listen: $!\";"
        , "while (1) {"
        , "  my $c = $s->accept or next;"
        , "  my $pid = fork;"
        , "  if (!defined $pid || $pid) { close $c; next; }"
        , "  $SIG{CHLD} = 'DEFAULT';"
        , "  binmode $c;"
        , "  my $line = <$c>; exit 0 unless defined $line;"
        , "  $line =~ s/\\r?\\n\\z//;"
        , "  my ($method, $uri) = split / /, $line;"
        , "  my %h;"
        , "  while (my $l = <$c>) { $l =~ s/\\r?\\n\\z//; last if $l eq ''; my ($k, $v) = split /:\\s*/, $l, 2; $h{lc $k} = $v; }"
        , "  my ($path, $query) = split /\\?/, $uri, 2;"
        , "  $path =~ s{\\A/git}{};"
        , "  my $len = $h{'content-length'} // 0;"
        , "  my $body = '';"
        , "  while (length($body) < $len) { my $n = read($c, $body, $len - length($body), length($body)); last unless $n; }"
        , "  for my $k (keys %h) { (my $e = uc $k) =~ s/-/_/g; $ENV{\"HTTP_$e\"} = $h{$k} unless $e eq 'AUTHORIZATION'; }"
        , "  $ENV{GIT_PROJECT_ROOT} = '/srv/git'; $ENV{GIT_HTTP_EXPORT_ALL} = '1';"
        , "  $ENV{REQUEST_METHOD} = $method; $ENV{PATH_INFO} = $path; $ENV{QUERY_STRING} = $query // '';"
        , "  $ENV{CONTENT_TYPE} = $h{'content-type'} // ''; $ENV{CONTENT_LENGTH} = $len;"
        , "  $ENV{REMOTE_ADDR} = '127.0.0.1'; $ENV{REMOTE_USER} = $h{'x-remote-user'} // '';"
        , "  open(my $in, '+>', undef) or die; binmode $in; print $in $body; seek($in, 0, 0); open(STDIN, '<&', $in) or die;"
        , "  my $out = `git http-backend`;"
        , "  my ($head, $rest) = split /\\r?\\n\\r?\\n/, $out, 2;"
        , "  $rest = '' unless defined $rest;"
        , "  my $status = '200 OK'; my @hs;"
        , "  for (split /\\r?\\n/, ($head // '')) { if (/\\AStatus:\\s*(.*)\\z/i) { $status = $1 } else { push @hs, $_ } }"
        , "  print $c \"HTTP/1.0 $status\\r\\n\", (map { \"$_\\r\\n\" } @hs), 'Content-Length: ' . length($rest) . \"\\r\\n\\r\\n\", $rest;"
        , "  close $c; exit 0;"
        , "}"
        ]

-------------------------------------------------------------------------------
-- the DNS-index case

dnsCase :: Env -> IO ()
dnsCase env = do
    edgePub <- trim <$> readFile (env.envDir </> "edge.pub")
    let h = hostOf env edgePub
        url = "https://" <> registryName <> "/hosts/nas.json"
        loopRequests = do
            access <- podmanOut ["exec", env.envRegistry, "cat", "/var/log/nginx/access.log"]
            pure [s | l <- lines access, "/hosts/nas.json" `isInfixOf` l, not ("curl/" `isInfixOf` l), (s : _) <- [drop 1 (dropWhile (/= "HTTP/1.1\"") (words l))]]
    hex1 <- serveDocument env Nothing
    announce env url hex1
    r1 <- upAndHandshake env h dnsRegistry
    journal1 <- h.journal
    assertBool ("the loop says it applied the document: " <> lastLines journal1) ("follow: nas id=salmon-tunnel tun nas" `isInfixOf` journal1)

    -- the record does not move: lookups only, the store not asked again
    requests1 <- loopRequests
    threadDelay (15 * 1000000)
    requests1' <- loopRequests
    hPutStrLn stderr ("HOST FOLLOW REGISTRIES: the store's answers to the loop while the record stood: " <> unwords requests1')
    assertEqual "one fetch while the record did not move" ["200"] requests1'
    assertEqual "and none in the 15 s after it" requests1 requests1'
    -- dnsmasq logs to its stderr, which podman logs prints on its own stderr
    queries <- (\(_, o, e) -> o <> e) <$> readProcessWithExitCode "podman" ["logs", env.envDns] ""
    let txtQueries = length [l | l <- lines queries, ("query[TXT] nas." <> zone) `isInfixOf` l]
    hPutStrLn stderr ("HOST FOLLOW REGISTRIES: TXT queries for nas." <> zone <> " since dnsmasq's start: " <> show txtQueries)
    assertBool ("the loop kept looking the record up: " <> show txtQueries <> "\n" <> lastLines queries) (txtQueries >= 2)

    -- a record announcing what the store does not serve: refused, the document in force stays
    _ <- serveDocument env (Just 20)
    wrong <- Text.unpack . (.unDigest) . digestOf <$> signedDocument env (Just 15)
    announce env url wrong
    waitForSecs 60 "the loop refusing the mismatched document" $
        (("does not hash to what the index record nas." <> zone) `isInfixOf`) <$> h.journal
    assertEqual "the document in force stays" "25" =<< h.keepalive
    mismatchJournal <- h.journal
    assertBool "the refusal names neither digest in full" (not (wrong `isInfixOf` mismatchJournal))

    -- the record fixed: the served document is applied
    hex2 <- Text.unpack . (.unDigest) . digestOf <$> signedDocument env (Just 20)
    announce env url hex2
    waitForSecs 90 "the loop applying the announced document" ((== "20") <$> h.keepalive)
    requests2 <- loopRequests
    hPutStrLn stderr ("HOST FOLLOW REGISTRIES: the store's answers to the loop, in order: " <> unwords requests2)
    assertBool ("every fetch was unconditional, a 200: " <> unwords requests2) (all (== "200") requests2)

    -- down
    d1 <- h.runWith dnsRegistry "down"
    expectOk "down from dns" d1
    assertEqual "the unit is gone" "not-found" =<< h.property "LoadState"
    assertEqual "no peer left" [] =<< h.peersNow
    d2 <- h.runWith dnsRegistry "down"
    expectOk "down (2) from dns" d2
    stateDirGone env
    access <- podmanOut ["exec", env.envRegistry, "cat", "/var/log/nginx/access.log"]
    noSecrets env h [snd r1, snd d1, snd d2, access, queries]

-------------------------------------------------------------------------------
-- the edge

-- | The edge's key (made in the edge, never printed) and @wg-tun@ at @10.77.0.1\/24@ on 51820; its public key.
edgeWithKey :: Env -> IO String
edgeWithKey env = do
    edgePub <- trim <$> podmanOut ["exec", env.envEdge, "sh", "-c", "umask 077; wg genkey > /etc/wireguard/edge.key; wg pubkey < /etc/wireguard/edge.key"]
    podman
        [ "exec", env.envEdge, "sh", "-c"
        , "set -e; ip link add " <> iface <> " type wireguard; wg set " <> iface <> " listen-port 51820 private-key /etc/wireguard/edge.key; ip address add 10.77.0.1/24 dev " <> iface <> "; ip link set " <> iface <> " up"
        ]
    pure edgePub

addressOf :: String -> IO String
addressOf c = do
    ip <- trim <$> podmanOut ["inspect", "-f", "{{range .NetworkSettings.Networks}}{{.IPAddress}}{{end}}", c]
    when (null ip) $ ioError (userError (c <> " has no address on the test network"))
    pure ip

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

-- | @n@ random bytes, in hex.
randomHex :: Int -> IO String
randomHex n = concatMap (printf "%02x") . ByteString.unpack <$> withBinaryFile "/dev/urandom" ReadMode (`ByteString.hGet` n)

uniqueSuffix :: IO String
uniqueSuffix = do
    pid <- getProcessID
    t <- getPOSIXTime
    pure (show pid <> "-" <> show (floor (t * 1000) `mod` (100000000 :: Integer)))
