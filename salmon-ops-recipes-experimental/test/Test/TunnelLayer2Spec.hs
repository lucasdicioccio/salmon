{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | Layer 2: the self-hosted tunnel end to end, under rootless podman (F12
of specs/self-hosted-tunnel.md). Everything runs in containers on one podman
network of the test's own; nothing binds a host port, and nothing touches the
host's WireGuard, nginx, routes or nftables (each container has its own
network namespace).

* __The edge__: an Ubuntu 26.04 container booted with systemd and
  @NET_ADMIN@ (in its own user namespace), from the image built from
  @test\/tunnel-l2\/Containerfile@. The real @salmon-tunnel@ binary runs the
  real @edge@ directive there (@podman exec -i ... salmon-tunnel run up@):
  kernel WireGuard (@wg-tun@, in the container's namespace), the prune, nft,
  microdns under systemd, the ACME order, nginx under systemd.
* __The CA__: Let's Encrypt's pebble 2.10.3, its DNS-01 lookups sent to
  microdns on the edge, its directory served by an @nginx:alpine@ container
  over TLS from a throwaway CA the edge trusts, as @https:\/\/acmeshim\/@.
  That copy is pebble's directory as is (@acme-not-a-joke-0.3@ reads it;
  up to 0.2 it needed the @meta@ fields pebble omits added); it stays so
  that step 10 can point the edge's unchanged directory URL at a second
  pebble.
* __The control machine__: @salmon-tunnel config kit-issue ... | salmon-tunnel
  run up@ in a throwaway container of the same image (it needs @wg@), on a
  bind-mounted turnup file and kits directory. The edge directive is what the
  turnup's edge call builds ('edgeSpecOf' on the same file and the kit's
  public key); the ssh upload is not exercised. The file sets
  @edge.microdns_upload@, so microdns is bind-mounted where that upload
  would put it (@\/root\/tmp\/microdns@, each run on the edge has
  @\/root@ as its working directory, as the ssh login's home would be) and
  the edge installs it under its state directory (feature 4c244621).
* __The spoke__: an unchanged @nginx:alpine@ serving a page, and the Rust
  kit (@rs\/salmon-tunnel-kit@, user-space WireGuard) as its sidecar,
  given the @join.json@ and key @kit-issue@ wrote. The route is remapped
  (@"port": 8080, "local_port": 80@): the edge's nginx dials the kit's
  tunnel port 8080 and the kit forwards it to nginx's @127.0.0.1:80@. Where podman's user
  generator and a user manager are there, both are "SreBox.TunnelSidecar"'s
  quadlets under the user's systemd (@~\/.config\/containers\/systemd@,
  @systemctl --user@, rootless), run in-process through 'UpDown.upTree', the
  kit hardened by default ('TunnelSidecar.sidecarHardened', checked on the running
  process by 'assertConfined'); the kit's image is the real one, built from
  @rs\/salmon-tunnel-kit\/docker\/Dockerfile@, when it is there ('Kit'),
  else a local stand-in built here from the edge image and the host-built
  kit ('spokeUnits'), said loudly. Otherwise, said loudly, a plain @podman
  run@ pair on @--network container:@ with every capability dropped and a
  read-only root.
* __The client__: a container on the network resolving @blog.DOMAIN@
  through microdns (@dig \@EDGE@) and fetching @https:\/\/blog.DOMAIN\/@ with
  pebble's root as its only trust.

Then (F10) the edge under @run serve@: the directive installed an enabled
unit running it; the interface deleted by hand comes back from the loop's
tending, and so does the nft table @tunnel_tun@ deleted by hand, marked,
with its chain and microdns's web-port drop (feature @133a1b15@); after a
reboot (@podman restart@ of the systemd container) the unit
starts the loop, which brings the interface and the nft rule back and the
page is served again; a certificate replaced by one expiring within a day
is renewed by the loop and nginx serves the new one. That order goes to a
second pebble whose certificates are valid a day and three minutes, so that
the renewed certificate then comes due __by time alone__: nothing is
touched, and once it expires within a day the loop renews it from the first
pebble and nginx serves that one (10b).

Then __kit-rotate__ on the control machine: the pair moved aside under one
stamp, a new one issued, a second run of the same directive moving nothing;
the edge on the new key prunes the old peer, the kit still on the old key is
cut off, and restarted on the new key it serves the page again. With the
quadlet spoke that restart is the recipe's: the rotated key is a watched file,
so the next pass restarts the kit and not the service.

Then the edge's __@run down@__ (spec 5.2): the peers, the serve unit and
the route table go and the page stops, and last the interface @wg-tun@ and
the nft table @tunnel_tun@, both carrying salmon's marker (feature
@fbe643eb@); the WireGuard key and the ACME account stay byte for byte. A
second @run down@ succeeds, and a third, over a hand-made @wg-tun@ and
@tunnel_tun@ without the marker, leaves both and reports them. A @run up@ after it gives the edge its old
public key back, and the kit, untouched, reaches it again.

Then (14b) __a host spoke beside the kit__ (spec 6): a container of the edge
image with @NET_ADMIN@ and no systemd makes its own WireGuard key, whose
public half goes in the turnup file as the host peer @nas@ (route @nas@ on
port 2342) beside the kit; the file sets @hosts_signing_key@ (a pair made by
the test, as @salmon-fleet keygen@ would). The turnup's own
'hostDocumentFile' writes @hosts_dir\/nas.json@, signed for the label @nas@;
the edge takes both spokes; the host runs @salmon-tunnel run serve --follow
HOSTS_DIR --label nas --follow-key nas=PUB@ on that directory (bound
read-only) and applies the document with kernel WireGuard in its own
namespace. A client then gets the host's page and the kit's, both through
the edge; the edge reaches the host's port in the policy and not another
one. A document for @nas@ signed by another key is refused by the host,
which keeps what it applied; the turnup's pass writes the right one back.

Then __revoke__: the edge directive of the file without the peers, a plain
@run up@. The peers leave the interface, the names leave the zone, the
routes leave nginx (404), and the loop, restarted on the new directive, does
not put the peers back. Last, the quadlet spoke's @run down@: both units, files
and containers go, the kit's key stays.

The edge's state directory is under @\/etc\/wireguard@: on a host whose
AppArmor ships a @wg@ profile (Ubuntu 26.04 does, enforced, and it attaches to
@\/usr\/bin\/wg@ inside an unconfined container too), @wg set ... private-key
PATH@ may open nothing outside @\/etc\/wireguard@, and the edge's default
(@\/var\/lib\/salmon-tunnel\/NAME@) fails with @fopen: Permission denied@.
See the module notes.

Needs, else skipped loudly (reported as passing): @podman@ and @openssl@ on
the PATH; the images (it never pulls; it builds only the kit's stand-in
image, from the local edge image with @--pull=never@): the edge image
('edgeImage', @SALMON_TEST_TUNNEL_EDGE_IMAGE@), pebble ('pebbleImage',
@SALMON_TEST_PEBBLE_IMAGE@) and @nginx:alpine@; two binaries built on
the host and bind-mounted, so linked against a glibc the image has:
@salmon-tunnel@ (@SALMON_TEST_TUNNEL_BIN@, else the PATH, where cabal puts
it) and @microdns@ (@SALMON_TEST_MICRODNS@, else the PATH); and the kit:
the image @SALMON_TEST_TUNNEL_KIT_IMAGE@ names (which must be local), else
'kitImage' if it is local (@podman build -f
salmon-tunnel-kit\/docker\/Dockerfile -t localhost\/salmon-tunnel-kit rs\/@),
else a host-built @salmon-tunnel-kit@ (@SALMON_TEST_TUNNEL_KIT@, else the
PATH) in a stand-in image, said loudly. The real image is never removed by
the test.
-}
module Test.TunnelLayer2Spec (tests, startAcme, domain) where

import Control.Concurrent (threadDelay)
import Control.Exception (SomeException, onException, try)
import Control.Monad (forM_, unless, void, when)
import Data.Aeson (Value (..), decode, encode)
import Data.Functor.Identity (Identity, runIdentity)
import Data.IORef (atomicModifyIORef', newIORef, readIORef)
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Lazy as LBS
import qualified Data.ByteString.Lazy.Char8 as LBS8
import Data.Bits ((.&.))
import Data.List (isInfixOf, isPrefixOf, sort)
import Data.Maybe (isJust)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Data.Time.Clock.POSIX (getPOSIXTime)
import System.Directory (XdgDirectory (XdgConfig), copyFile, createDirectoryIfMissing, doesDirectoryExist, doesFileExist, findExecutable, getXdgDirectory, listDirectory, removeDirectory, removeFile, renameFile)
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..))
import System.FilePath (takeDirectory, (</>))
import System.IO (hPutStrLn, stderr)
import System.Posix.Files (fileMode, getFileStatus, setFileMode)
import System.Posix.Process (getProcessID)
import System.Process (readProcessWithExitCode)
import Test.Tasty (TestTree, testGroup, withResource)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)

import qualified Salmon.Actions.Follow.Signature as Signature
import qualified Salmon.Actions.UpDown as UpDown
import Salmon.Builtin.Extension
import qualified Salmon.Builtin.Nodes.Podman as Podman
import qualified Salmon.Builtin.Nodes.Podman.Quadlet as Quadlet
import qualified Salmon.Builtin.Nodes.Systemd as Systemd
import Salmon.Op.Actions (Act (..))
import Salmon.Reporter (ReporterM (..), silent)
import SreBox.TunnelEdge (EdgeSpec (..))
import qualified SreBox.TunnelSidecar as TunnelSidecar
import SreBox.TunnelTurnup (Directive (..), Tunnel, edgeSpecOf, hostDocumentFile, hostDocumentPath, loadTunnel, signHostDocument, verifyHostDocument)

-- | Built from @salmon-ops-recipes-experimental\/test\/tunnel-l2\/Containerfile@.
edgeImage :: String
edgeImage = "localhost/salmon-tunnel-l2-edge:1"

-- | 2.10.3 asks some TXT lookups over TCP: the bind-mounted microdns must answer over TCP (see "Test.AcmeMicrodnsSpec").
pebbleImage :: String
pebbleImage = "ghcr.io/letsencrypt/pebble:2.10.3"

nginxImage :: String
nginxImage = "docker.io/library/nginx:alpine"

domain :: String
domain = "tun.example.test"

-- | Under @\/etc\/wireguard@ for the host's AppArmor @wg@ profile (module header).
stateDir :: String
stateDir = "/etc/wireguard/salmon-tunnel-tun"

data Tools = Tools
    { toolEdgeImage :: String
    , toolPebbleImage :: String
    , toolTunnel :: FilePath
    , toolMicrodns :: FilePath
    , toolKit :: Kit
    }

{- | Where the spoke's kit comes from: the real image built from
@rs\/salmon-tunnel-kit\/docker\/Dockerfile@ (static musl on @scratch@, its
entrypoint the kit), or a host-built binary, which the quadlet spoke wraps in
a local stand-in image ('spokeUnits') and the plain pair bind-mounts.
-}
data Kit
    = KitImage String
    | KitBinary FilePath

-- | The tag @rs\/salmon-tunnel-kit\/docker\/Dockerfile@ documents, used when it is there.
kitImage :: String
kitImage = "localhost/salmon-tunnel-kit"

data Env = Env
    { envTools :: Tools
    , envWork :: FilePath
    , envNet :: String
    , envEdge :: String
    , envSvc :: String
    , envKit :: String
    , envEdgeIp :: String
    , envSpoke :: Maybe SpokeUnits
    -- ^ the spoke as quadlets under user systemd ("SreBox.TunnelSidecar"),
    -- or 'Nothing' for the plain @podman run@ pair (no generator or user manager)
    , envPebbleShort :: String
    -- ^ the second pebble, issuing short certificates for the renewal by time
    -- (step 10b); started at step 10, removed with the rest
    , envHost :: String
    -- ^ the host spoke (step 14b); started there, removed with the rest
    }

-- | What the spoke's quadlets need: the user's quadlet directory and the kit's image.
data SpokeUnits = SpokeUnits
    { spokeUnitDir :: FilePath
    , spokeKitImage :: String
    }

tests :: TestTree
tests =
    withResource acquire release $ \getEnv ->
        testGroup
            "salmon tunnel end to end (Layer 2: podman edge, pebble, microdns, kit sidecar, rotate, run down, revoke)"
            [ testCase "a page through the edge, kernel WireGuard and the kit; kit-rotate; the edge's run down and up; revoked by removing the peer" $ do
                r <- getEnv
                case r of
                    Left why -> hPutStrLn stderr $ "SKIPPED: " <> why <> "; this Layer 2 test needs it to run for real"
                    Right (env, _) -> endToEnd env
            ]

-------------------------------------------------------------------------------
-- set-up

type Resource = Either String (Env, IO ())

prerequisites :: IO (Either String Tools)
prerequisites = do
    hasPodman <- isJust <$> findExecutable "podman"
    hasOpenssl <- isJust <$> findExecutable "openssl"
    edge <- maybe edgeImage id <$> lookupEnv "SALMON_TEST_TUNNEL_EDGE_IMAGE"
    pebble <- maybe pebbleImage id <$> lookupEnv "SALMON_TEST_PEBBLE_IMAGE"
    tunnel <- binary "SALMON_TEST_TUNNEL_BIN" "salmon-tunnel"
    microdns <- binary "SALMON_TEST_MICRODNS" "microdns"
    kit <- kitSource
    if not hasPodman
        then pure (Left "`podman` not found on PATH")
        else
            if not hasOpenssl
                then pure (Left "`openssl` not found on PATH")
                else do
                    missingImages <- filterM' (fmap not . imageExists) [edge, pebble, nginxImage]
                    pure $ case (missingImages, tunnel, microdns, kit) of
                        (img : _, _, _, _)
                            | img == edge -> Left ("the edge image " <> edge <> " is not built (podman build -t " <> edgeImage <> " salmon-ops-recipes-experimental/test/tunnel-l2)")
                            | otherwise -> Left ("the image " <> img <> " is not pulled (podman pull " <> img <> ")")
                        (_, Left why, _, _) -> Left why
                        (_, _, Left why, _) -> Left why
                        (_, _, _, Left why) -> Left why
                        ([], Right t, Right m, Right k) -> Right (Tools edge pebble t m k)
  where
    -- SALMON_TEST_TUNNEL_KIT_IMAGE must name a local image; else the documented tag
    -- if it is there; else the host-built binary in a stand-in image, said loudly
    kitSource :: IO (Either String Kit)
    kitSource = do
        named <- lookupEnv "SALMON_TEST_TUNNEL_KIT_IMAGE"
        case named of
            Just img -> do
                there <- imageExists img
                pure $
                    if there
                        then Right (KitImage img)
                        else Left ("SALMON_TEST_TUNNEL_KIT_IMAGE=" <> img <> " is not a local image (podman build -f salmon-tunnel-kit/docker/Dockerfile -t " <> img <> " rs/)")
            Nothing -> do
                there <- imageExists kitImage
                if there
                    then do
                        hPutStrLn stderr ("F12 kit: the image " <> kitImage)
                        pure (Right (KitImage kitImage))
                    else do
                        hPutStrLn stderr ("F12 KIT IMAGE IS A STAND-IN: no " <> kitImage <> " (podman build -f salmon-tunnel-kit/docker/Dockerfile -t " <> kitImage <> " rs/); the host-built kit runs in a local image instead")
                        fmap KitBinary <$> binary "SALMON_TEST_TUNNEL_KIT" "salmon-tunnel-kit"
    binary :: String -> String -> IO (Either String FilePath)
    binary var name = do
        fromEnv <- lookupEnv var
        found <- maybe (findExecutable name) (pure . Just) fromEnv
        case found of
            Nothing -> pure (Left ("no " <> name <> " binary (" <> var <> " or `" <> name <> "` on PATH)"))
            Just path -> do
                ok <- doesFileExist path
                pure $ if ok then Right path else Left (var <> "=" <> path <> " does not exist")
    imageExists img = do
        (code, _, _) <- readProcessWithExitCode "podman" ["image", "exists", img] ""
        pure (code == ExitSuccess)
    filterM' p = fmap concat . mapM (\x -> (\b -> [x | b]) <$> p x)

acquire :: IO Resource
acquire = do
    found <- prerequisites
    case found of
        Left why -> pure (Left why)
        Right tools -> do
            (work, cleanTmp) <- tempDir
            suffix <- uniqueSuffix
            let name what = "salmon-f12-" <> what <> "-" <> suffix
                net = name "net"
                edge = name "edge"
                pebble = name "pebble"
                pebbleShort = name "pebble-short"
                shim = name "shim"
                host = name "host"
                svc = name "svc"
                -- the name 'TunnelSidecar.sidecar' gives the kit
                kit = svc <> "-tunnel"
                standIn = "localhost/" <> name "kit" <> ":1"
            (spoke, cleanSpoke) <- spokeUnits tools work standIn `onException` cleanTmp
            let stop = do
                    cleanSpoke [svc, kit]
                    forM_ [host, kit, svc, shim, pebbleShort, pebble, edge] $ \c -> do
                        -- a rootless netns teardown has been seen to fail once and pass on retry
                        (code, _, _) <- readProcessWithExitCode "podman" ["rm", "-f", "-t", "1", c] ""
                        when (code /= ExitSuccess) $ void (readProcessWithExitCode "podman" ["rm", "-f", "-t", "1", c] "")
                    void (readProcessWithExitCode "podman" ["network", "rm", "-f", net] "")
                    -- only the stand-in this test built; a real kit image is not the test's
                    case (spoke, tools.toolKit) of
                        (Just _, KitBinary _) -> void (readProcessWithExitCode "podman" ["rmi", "-f", standIn] "")
                        _ -> pure ()
                    cleanTmp
            started <- try (setUp tools work net edge pebble shim)
            case started of
                Left (e :: SomeException) -> do
                    logs <- concat <$> mapM (\c -> (\(_, o, er) -> "\n--- " <> c <> "\n" <> o <> er) <$> readProcessWithExitCode "podman" ["logs", "--tail", "40", c] "") [pebble, shim, edge]
                    stop
                    ioError (userError ("setting up the tunnel's Layer 2 test failed: " <> show e <> logs))
                Right edgeIp ->
                    pure (Right (Env tools work net edge svc kit edgeIp spoke pebbleShort host, stop))

{- | The spoke as quadlets under the user's systemd, if this machine has
podman's user generator and a user manager: the user's quadlet directory
(created if missing, and removed again if empty) and the kit's image. That is
the real one ('KitImage', from @rs\/salmon-tunnel-kit\/docker\/Dockerfile@)
when there is one; else STANDIN, built here with @--pull=never@: the edge
image, which has the glibc the host-built kit links against, with the kit as
its entrypoint. Without them, the plain @podman run@ pair, said loudly.

The cleanup takes the two containers' names: it stops their units, removes
their quadlet files, reloads and resets them, whatever the test did; it
removes the quadlet directory's watch key only if this test made it.
-}
spokeUnits :: Tools -> FilePath -> String -> IO (Maybe SpokeUnits, [String] -> IO ())
spokeUnits tools work standIn = do
    generator <- doesFileExist "/usr/lib/systemd/user-generators/podman-user-generator"
    (managerCode, managerOut, _) <- readProcessWithExitCode "systemctl" ["--user", "is-system-running"] ""
    let manager = managerCode == ExitSuccess || takeWhile (/= '\n') managerOut `elem` ["degraded", "starting"]
        fallback why = do
            hPutStrLn stderr ("F12 SIDECAR NOT AS A QUADLET: " <> why <> "; the kit runs as a plain `podman run` sidecar instead")
            pure (Nothing, \_ -> pure ())
    if not generator
        then fallback "no podman-user-generator"
        else
            if not manager
                then fallback "no `systemd --user` manager is answering"
                else do
                    dir <- getXdgDirectory XdgConfig ("containers" </> "systemd")
                    created <- missingAncestors dir
                    createDirectoryIfMissing True dir
                    let key = Quadlet.watchKeyPath (Quadlet.container (Podman.ContainerName "any") "any"){Quadlet.containerUnitDir = dir}
                    keyed <- doesFileExist key
                    image <- case tools.toolKit of
                        KitImage img -> pure img
                        KitBinary bin -> do
                            let ctx = work </> "kit-image"
                            createDirectoryIfMissing True ctx
                            copyFile bin (ctx </> "salmon-tunnel-kit")
                            setFileMode (ctx </> "salmon-tunnel-kit") 0o755
                            writeFile (ctx </> "Containerfile") $
                                unlines
                                    [ "FROM " <> tools.toolEdgeImage
                                    , "COPY salmon-tunnel-kit /salmon-tunnel-kit"
                                    , "STOPSIGNAL SIGTERM"
                                    , "ENTRYPOINT [\"/salmon-tunnel-kit\"]"
                                    ]
                            podman ["build", "--pull=never", "-q", "-t", standIn, "-f", ctx </> "Containerfile", ctx]
                                `onException` mapM_ removeIfEmpty created
                            pure standIn
                    let units = SpokeUnits dir image
                        clean names = do
                            forM_ names $ \n -> do
                                void (readProcessWithExitCode "systemctl" ["--user", "stop", n <> ".service"] "")
                                let file = dir </> n <> ".container"
                                there <- doesFileExist file
                                when there (removeFile file)
                            void (readProcessWithExitCode "systemctl" ["--user", "daemon-reload"] "")
                            forM_ names $ \n -> void (readProcessWithExitCode "systemctl" ["--user", "reset-failed", n <> ".service"] "")
                            unless keyed $ do
                                made <- doesFileExist key
                                when made (removeFile key)
                            mapM_ removeIfEmpty created
                    pure (Just units, clean)
  where
    -- the directories `createDirectoryIfMissing` is about to make, deepest first
    missingAncestors :: FilePath -> IO [FilePath]
    missingAncestors dir = do
        exists <- doesDirectoryExist dir
        if exists then pure [] else (dir :) <$> missingAncestors (takeDirectory dir)
    removeIfEmpty dir = do
        exists <- doesDirectoryExist dir
        when exists $ do
            entries <- listDirectory dir
            when (null entries) (removeDirectory dir)

release :: Resource -> IO ()
release (Left _) = pure ()
release (Right (_, stop)) = stop

{- | The network, the edge (booted), pebble pointed at the edge's microdns, the
edge trusting pebble and the shim, and the shim serving pebble's directory.
Returns the edge's address on the network.
-}
setUp :: Tools -> FilePath -> String -> String -> String -> String -> IO String
setUp tools work net edge pebble shim = do
    podman ["network", "create", net]
    -- a fixed address for the edge, so that it keeps it across the reboot (F10): podman
    -- hands a restarted container a new one otherwise, and the zone and join.json carry it
    subnet <- takeWhile (/= '\n') <$> podmanOut ["network", "inspect", "-f", "{{range .Subnets}}{{.Subnet}}{{end}}", net]
    staticIp <- case reverse subnet of
        '4' : '2' : '/' : '0' : '.' : prefix -> pure (reverse prefix <> ".200")
        _ -> ioError (userError ("the test network's subnet is not a /24: " <> subnet))
    podman
        [ "run", "-d", "--name", edge, "--network", net, "--ip", staticIp, "--cap-add", "NET_ADMIN"
        , "-v", tools.toolTunnel <> ":/usr/local/bin/salmon-tunnel:ro,Z"
        -- where the turnup's upload puts it (feature 4c244621): tmp/microdns under the
        -- login's home, which every run on the edge has as its working directory
        , "-v", tools.toolMicrodns <> ":" <> uploadedMicrodns <> ":ro,Z"
        , tools.toolEdgeImage
        ]
    waitFor "the edge's systemd" $ do
        (_, out, _) <- readProcessWithExitCode "podman" ["exec", edge, "systemctl", "is-system-running"] ""
        pure (takeWhile (/= '\n') out `elem` ["running", "degraded"])
    edgeIp <- takeWhile (/= '\n') <$> podmanOut ["inspect", "-f", "{{range .NetworkSettings.Networks}}{{.IPAddress}}{{end}}", edge]
    when (null edgeIp) $ ioError (userError "the edge has no address on the test network")
    startAcme tools.toolPebbleImage work net edge edgeIp pebble shim
    pure edgeIp

{- | Pebble (as PEBBLE, alias @pebble@) with its DNS-01 lookups sent to
microdns at EDGEIP, and the directory shim (as SHIM, alias @acmeshim@)
serving pebble's directory over TLS from a throwaway CA made under WORK; the
edge EDGE trusts both. Shared with "Test.TunnelTurnupSshSpec".
-}
startAcme :: String -> FilePath -> String -> String -> String -> String -> String -> IO ()
startAcme pebbleImg work net edge edgeIp pebble shim = do
    podman
        [ "run", "-d", "--name", pebble, "--network", net, "--network-alias", "pebble"
        , "-e", "PEBBLE_VA_NOSLEEP=1", "-e", "PEBBLE_WFE_NONCEREJECT=0", "-e", "PEBBLE_AUTHZREUSE=0"
        , pebbleImg
        , "-config", "/test/config/pebble-config.json", "-dnsserver", edgeIp <> ":53"
        ]
    -- the shim's throwaway CA and certificate, made on the host
    let ca = work </> "shim-ca.pem"
        caKey = work </> "shim-ca.key"
        shimDir = work </> "shim"
        minica = work </> "pebble-minica.pem"
    createDirectoryIfMissing True shimDir
    openssl ["req", "-x509", "-newkey", "rsa:2048", "-nodes", "-keyout", caKey, "-out", ca, "-days", "2", "-subj", "/CN=salmon-f12-test-ca"]
    openssl ["req", "-newkey", "rsa:2048", "-nodes", "-keyout", shimDir </> "shim.key", "-out", work </> "shim.csr", "-subj", "/CN=acmeshim"]
    writeFile (work </> "shim.ext") "subjectAltName=DNS:acmeshim\n"
    openssl ["x509", "-req", "-in", work </> "shim.csr", "-CA", ca, "-CAkey", caKey, "-CAcreateserial", "-out", shimDir </> "shim.pem", "-days", "2", "-extfile", work </> "shim.ext"]
    podman ["cp", pebble <> ":/test/certs/pebble.minica.pem", minica]
    podman ["cp", minica, edge <> ":/usr/local/share/ca-certificates/salmon-f12-pebble-minica.crt"]
    podman ["cp", ca, edge <> ":/usr/local/share/ca-certificates/salmon-f12-shim-ca.crt"]
    podman ["exec", edge, "update-ca-certificates"]
    waitFor "pebble's directory" (succeeds ["exec", edge, "curl", "-sSf", "https://pebble:14000/dir"])
    dir <- podmanOut ["exec", edge, "curl", "-sSf", "https://pebble:14000/dir"]
    LBS.writeFile (shimDir </> "directory") (LBS8.pack dir)
    writeFile (work </> "shim.conf") $
        unlines
            [ "server {"
            , "  listen 443 ssl;"
            , "  server_name acmeshim;"
            , "  ssl_certificate /etc/shim/shim.pem;"
            , "  ssl_certificate_key /etc/shim/shim.key;"
            , "  root /etc/shim;"
            , "  location / { default_type application/json; try_files /directory =404; }"
            , "}"
            ]
    forM_ ["shim.key", "shim.pem", "directory"] $ \f -> setFileMode (shimDir </> f) 0o644
    podman
        [ "run", "-d", "--name", shim, "--network", net, "--network-alias", "acmeshim"
        , "-v", shimDir <> ":/etc/shim:ro,Z"
        , "-v", work </> "shim.conf" <> ":/etc/nginx/conf.d/default.conf:ro,Z"
        , nginxImage
        ]
    waitFor "the directory shim" (succeeds ["exec", edge, "curl", "-sSf", "https://acmeshim/directory"])

-------------------------------------------------------------------------------
-- the run

endToEnd :: Env -> IO ()
endToEnd env = do
    let work = env.envWork </> "work"
        kits = work </> "kits"
        tunnelFile peers = turnupFile env.envEdgeIp "" peers
        -- the route is remapped: the edge dials the kit's tunnel port 8080, and the kit forwards it
        -- to nginx's 127.0.0.1:80 (a route's local_port); nothing listens on 8080 beside nginx
        blogPeer = "{\"name\": \"blog\", \"kind\": \"kit\", \"address\": \"10.77.0.20\", \"routes\": [{\"name\": \"blog\", \"port\": 8080, \"local_port\": 80}]}"
    createDirectoryIfMissing True kits
    writeFile (work </> "tunnel-empty.json") (tunnelFile "")
    writeFile (work </> "tunnel-blog.json") (tunnelFile blogPeer)
    emptyTunnel <- loaded (work </> "tunnel-empty.json")
    blogTunnel <- loaded (work </> "tunnel-blog.json")

    -- 1. the edge with no spoke: WireGuard, microdns, the wildcard from pebble, nginx
    step "edge, no spoke"
    runEdge env "edge-0" (edgeSpecOf emptyTunnel [])
    cert <- podmanOut ["exec", env.envEdge, "openssl", "x509", "-in", stateDir </> "acme/cert/wildcard.pem", "-noout", "-issuer", "-ext", "subjectAltName"]
    assertBool ("the edge holds a wildcard from pebble: " <> cert) (("DNS:*." <> domain) `isInfixOf` cert && "Pebble" `isInfixOf` cert)
    -- the first pebble's issuer, to tell its certificates from the second one's (steps 10 and 10b)
    pebbleIssuer <- podmanOut ["exec", env.envEdge, "openssl", "x509", "-in", stateDir </> "acme/cert/wildcard.pem", "-noout", "-issuer"]
    -- the uploaded microdns (feature 4c244621): installed under the state directory, 0755, and the one microdns runs
    installedMode <- podmanOut ["exec", env.envEdge, "stat", "-c", "%a", installedMicrodns]
    assertEqual "the uploaded microdns is installed 0755" "755" (takeWhile (/= '\n') installedMode)
    sameAsUpload <- succeeds ["exec", env.envEdge, "cmp", "-s", uploadedMicrodns, installedMicrodns]
    assertBool "the installed microdns is the upload, byte for byte" sameAsUpload
    runningFromCopy <- succeeds ["exec", env.envEdge, "cmp", "-s", installedMicrodns, "/opt/rundir/microdns/bin/microdns"]
    assertBool "microdns's unit runs a copy of the installed binary" runningFromCopy
    noUsrLocal <- not <$> succeeds ["exec", env.envEdge, "test", "-e", "/usr/local/bin/microdns"]
    assertBool "nothing is put at /usr/local/bin/microdns" noUsrLocal

    -- 2. the edge's public key read back (the turnup does it over ssh), then kit-issue on a control container
    step "kit-issue"
    edgePub <- takeWhile (/= '\n') <$> podmanOut ["exec", env.envEdge, "wg", "show", "wg-tun", "public-key"]
    writeFile (kits </> "edge.pub") (edgePub <> "\n")
    issueLog <- control env "salmon-tunnel config kit-issue --file /work/tunnel-blog.json --peer blog > /tmp/directive.json; salmon-tunnel run up < /tmp/directive.json 2>&1"
    privateKey <- ByteString.readFile (kits </> "blog" </> "private.key")
    mode <- fileMode <$> getFileStatus (kits </> "blog" </> "private.key")
    assertEqual "private.key is a WireGuard key (44 base64 characters and a newline)" 45 (ByteString.length privateKey)
    assertEqual "private.key is 0600" 0o600 (mode .&. 0o777)
    kitPub <- Text.strip . Text.decodeUtf8 <$> ByteString.readFile (kits </> "blog" </> "public.key")
    joinDoc <- readFile (kits </> "blog" </> "join.json")
    assertBool ("join.json names the edge's endpoint and key: " <> joinDoc) (("\"" <> env.envEdgeIp <> ":51820\"") `isInfixOf` joinDoc && edgePub `isInfixOf` joinDoc)
    assertBool ("join.json forwards tunnel port 8080 to 80: " <> joinDoc) ("\"ports\": [{\"port\": 8080, \"local_port\": 80}]" `isInfixOf` joinDoc)
    assertBool "the private key is in no line kit-issue printed" (not (ByteString.isInfixOf (ByteString.take 44 privateKey) (Text.encodeUtf8 (Text.pack issueLog))))

    -- 3. the edge with the kit as a spoke
    step "edge, with the blog spoke"
    runEdge env "edge-1" (edgeSpecOf blogTunnel [("blog", kitPub)])
    peers <- podmanOut ["exec", env.envEdge, "wg", "show", "wg-tun", "peers"]
    assertEqual "the kit's key is the interface's one peer" [Text.unpack kitPub] (lines peers)
    routeTable <- podmanOut ["exec", env.envEdge, "cat", "/etc/nginx/salmon-edge/routes.conf"]
    assertBool ("nginx dials the route's tunnel port, not the local one: " <> routeTable) ("10.77.0.20:8080" `isInfixOf` routeTable)

    -- 4. the service and the kit beside it
    step "service and kit sidecar"
    token <- ("salmon-f12-page-" <>) <$> uniqueSuffix
    let page = env.envWork </> "page"
    createDirectoryIfMissing True page
    writeFile (page </> "index.html") (token <> "\n")
    setFileMode (page </> "index.html") 0o644
    let blogDir = kits </> "blog"
    case env.envSpoke of
        Nothing -> do
            podman ["run", "-d", "--name", env.envSvc, "--network", env.envNet, "-v", page <> ":/usr/share/nginx/html:ro,Z", nginxImage]
            startKit env blogDir
        Just units -> do
            -- SreBox.TunnelSidecar under user systemd: the service's quadlet, then the kit's in its namespace
            let (service, kitQuadlet, graph) = spokeGraph env units page blogDir
            first <- upCapturing graph
            assertUp "the spoke's first pass" first
            forM_ [service, kitQuadlet] $ \c -> do
                st <- unitProperty c "ActiveState"
                assertEqual (Text.unpack (Quadlet.serviceTarget c) <> " is active") "active" st
            assertEqual "the kit's container is the one the test reads logs from" env.envKit (Text.unpack (Podman.getContainerName kitQuadlet.containerName))
            quadletText <- ByteString.readFile (Quadlet.quadletPath kitQuadlet)
            assertBool "the kit's quadlet holds no key byte" (not (ByteString.isInfixOf (ByteString.take 44 privateKey) quadletText))
            assertConfined "the kit" kitQuadlet
            ids <- mapM invocation [service, kitQuadlet]
            second <- upCapturing graph
            assertUp "the spoke's second pass" second
            assertEqual "the spoke's second pass applied nothing" [] (applied second)
            assertEqual "the spoke's second pass restarted nothing" ids =<< mapM invocation [service, kitQuadlet]

    -- 5. a client: resolve through microdns, fetch over TLS trusting pebble's root alone
    step "client through the tunnel"
    chain <- (<>) <$> podmanOut ["exec", env.envEdge, "curl", "-sSf", "https://pebble:15000/roots/0"] <*> podmanOut ["exec", env.envEdge, "curl", "-sSf", "https://pebble:15000/intermediates/0"]
    writeFile (env.envWork </> "pebble-chain.pem") chain
    waitFor "the page through the tunnel" $ (token `isInfixOf`) <$> client env "blog"
    seen <- client env "blog"
    hPutStrLn stderr ("F12 client, through the tunnel: " <> seen)
    assertBool ("blog." <> domain <> " resolves to the edge and serves the page") (("resolved=" <> env.envEdgeIp) `isInfixOf` seen && token `isInfixOf` seen)
    unknown <- client env "nope"
    assertBool ("an unknown name is 404: " <> unknown) ("code=404" `isInfixOf` unknown)
    kitLog <- podmanOut ["logs", env.envKit]
    assertBool "the kit logs no key" (not (ByteString.isInfixOf (ByteString.take 44 privateKey) (Text.encodeUtf8 (Text.pack kitLog))))

    -- 6. the same directive again changes nothing visible
    step "edge, the same directive again"
    runEdge env "edge-2" (edgeSpecOf blogTunnel [("blog", kitPub)])
    again <- client env "blog"
    assertBool ("still served after a second pass: " <> again) (token `isInfixOf` again)

    -- 7. F10: the directive left the edge under run serve, from an enabled unit
    step "serve unit"
    active <- podmanOut' ["exec", env.envEdge, "systemctl", "is-active", serveUnit]
    enabled <- podmanOut' ["exec", env.envEdge, "systemctl", "is-enabled", serveUnit]
    assertEqual "the serve unit is active" "active" (takeWhile (/= '\n') active)
    assertEqual "the serve unit is enabled" "enabled" (takeWhile (/= '\n') enabled)

    -- 8. F10: the interface deleted behind salmon's back comes back from the loop's tending
    step "interface deleted, tended back"
    podman ["exec", env.envEdge, "ip", "link", "del", "wg-tun"]
    tendedBack <- timed $ waitForSecs 180 "the loop to re-create wg-tun with its peer" (peersAre env [Text.unpack kitPub])
    waitForSecs 240 "the page through the re-created interface" ((token `isInfixOf`) <$> client env "blog")
    hPutStrLn stderr ("F10 interface re-created by the loop after " <> show tendedBack <> " s")

    -- 8b. feature 133a1b15: the nft table deleted behind salmon's back comes back, marked, with its
    -- chain and microdns's web-port drop (the table and the chain have a check; before, both were
    -- Immaterial under the loop and the drop rule failed for ever on the missing chain)
    step "nft table deleted, tended back"
    podman ["exec", env.envEdge, "nft", "delete", "table", "inet", "tunnel_tun"]
    tableBack <- timed $ waitForSecs 300 "the loop to re-create tunnel_tun with microdns's web-port drop" $ do
        (code, out, _) <- readProcessWithExitCode "podman" ["exec", env.envEdge, "nft", "list", "chain", "inet", "tunnel_tun", "microdns-web"] ""
        pure (code == ExitSuccess && "tcp dport 8053 drop" `isInfixOf` out)
    assertMarked env "after the loop re-created the table"
    hPutStrLn stderr ("133a1b15 nft table, chain and drop re-created by the loop after " <> show tableBack <> " s")

    -- 9. F10: a reboot; the unit starts the loop, which brings the interface and the nft rule back
    step "reboot"
    podman ["restart", "-t", "20", env.envEdge]
    waitFor "the edge's systemd after the reboot" $ do
        (_, out, _) <- readProcessWithExitCode "podman" ["exec", env.envEdge, "systemctl", "is-system-running"] ""
        pure (takeWhile (/= '\n') out `elem` ["running", "degraded"])
    ipAfter <- takeWhile (/= '\n') <$> podmanOut ["inspect", "-f", "{{range .NetworkSettings.Networks}}{{.IPAddress}}{{end}}", env.envEdge]
    assertEqual "the edge kept its address on the test network across the restart (the zone and join.json carry it)" env.envEdgeIp ipAfter
    rebootBack <- timed $ waitForSecs 180 "wg-tun with its peer after the reboot" (peersAre env [Text.unpack kitPub])
    waitForSecs 300 "the page through the tunnel after the reboot" ((token `isInfixOf`) <$> client env "blog")
    rules <- podmanOut ["exec", env.envEdge, "nft", "list", "chain", "inet", "tunnel_tun", "microdns-web"]
    assertBool ("microdns's web port is dropped again after the reboot: " <> rules) ("tcp dport 8053 drop" `isInfixOf` rules)
    -- the loop's directive names the installed microdns, not the upload (feature 4c244621)
    tendingDirective <- podmanOut ["exec", env.envEdge, "cat", stateDir </> "serve/edge.json"]
    assertBool ("the serve unit's directive names no upload: " <> tendingDirective) (not ("edge_microdns_upload" `isInfixOf` tendingDirective) && (installedMicrodns `isInfixOf` tendingDirective))
    -- the loop renews on the turnup file's one-day window (10b relies on it), not the 14-day default
    assertBool ("the serve unit's directive carries the one-day renewal window: " <> tendingDirective) ("\"edge_acme_renew_days\":1" `isInfixOf` tendingDirective)
    hPutStrLn stderr ("F10 after the reboot, wg-tun and its peer back in " <> show rebootBack <> " s")

    -- 10. F10: renewal; a certificate expiring within a day is renewed by the loop and nginx serves the new one.
    -- The order goes to a second pebble whose certificates are valid a day and 'shortMargin' seconds, so that
    -- the renewed certificate comes due by time alone (10b); the edge's account is registered there by a pass
    step "renewal"
    let certPath = stateDir </> "acme/cert/wildcard.pem"
        keyPath = stateDir </> "acme/key/wildcard.key"
    pebbleDirectory <- startShortPebble env
    runEdge env "edge-short-account" (edgeSpecOf blogTunnel [("blog", kitPub)])
    podman ["exec", env.envEdge, "openssl", "req", "-x509", "-key", keyPath, "-out", certPath, "-days", "1", "-subj", "/CN=*." <> domain]
    fakeSerial <- podmanOut ["exec", env.envEdge, "openssl", "x509", "-in", certPath, "-noout", "-serial"]
    renewed <- timed $ waitForSecs 240 "the loop to renew the certificate" $ do
        out <- podmanOut ["exec", env.envEdge, "openssl", "x509", "-in", certPath, "-noout", "-serial", "-issuer"]
        pure ("Pebble" `isInfixOf` out && not (takeWhile (/= '\n') fakeSerial `isInfixOf` out))
    -- the shim back on the first pebble at once: the next order (10b) goes there
    LBS.writeFile (env.envWork </> "shim" </> "directory") pebbleDirectory
    shortIssuer <- podmanOut ["exec", env.envEdge, "openssl", "x509", "-in", certPath, "-noout", "-issuer"]
    assertBool ("the renewed certificate is the second pebble's: " <> shortIssuer) (shortIssuer /= pebbleIssuer)
    newSerial <- takeWhile (/= '\n') <$> podmanOut ["exec", env.envEdge, "openssl", "x509", "-in", certPath, "-noout", "-serial"]
    served <- timed $ waitForSecs 180 "nginx to serve the renewed certificate" ((== newSerial) <$> servedSerial env "blog")
    afterRenewal <- clientTrusting (env.envWork </> "pebble-short-chain.pem") env "blog"
    assertBool ("the page over the renewed certificate: " <> afterRenewal) (token `isInfixOf` afterRenewal)
    hPutStrLn stderr ("F10 renewal: certificate renewed after " <> show renewed <> " s, served " <> show served <> " s later")

    -- 10b. renewal by time: nothing is touched; the short certificate comes due (expiring within a day) and the
    -- loop renews it from the first pebble, and nginx serves the new one
    step "renewal by time"
    (notBefore, notAfter, issuedCheckedAt) <- certTimes env certPath
    let validity = notAfter - notBefore
        due = notAfter - 86400
    assertBool ("the second pebble's certificate is valid a day and " <> show shortMargin <> " s: " <> show validity <> " s") (abs (validity - shortValidity) <= 10)
    assertBool ("the short certificate is not due when it is checked (" <> show (due - issuedCheckedAt) <> " s to go)") (issuedCheckedAt < due)
    lastOld <- newIORef issuedCheckedAt
    renewedAt <- newIORef 0
    waitForSecs (fromInteger shortMargin + 300) "the loop to renew the certificate when it came due" $ do
        out <- podmanOut' ["exec", env.envEdge, "sh", "-c", "openssl x509 -in " <> certPath <> " -noout -serial; date +%s"]
        case lines out of
            [serial, now] | serial == newSerial -> atomicModifyIORef' lastOld (const (read now, ())) >> pure False
            [_, now] -> atomicModifyIORef' renewedAt (const (read now, ())) >> pure True
            _ -> pure False
    stillOld <- readIORef lastOld
    seenRenewed <- readIORef renewedAt
    assertBool ("the short certificate stayed in place until it came due (last seen " <> show (due - stillOld) <> " s before)") (stillOld >= due - 15)
    assertBool ("the renewal was seen after the certificate came due (" <> show (seenRenewed - due) <> " s after)") (seenRenewed >= due)
    (timeNotBefore, _, _) <- certTimes env certPath
    timeIssuer <- podmanOut ["exec", env.envEdge, "openssl", "x509", "-in", certPath, "-noout", "-issuer"]
    assertEqual "the certificate renewed by time is the first pebble's" pebbleIssuer timeIssuer
    notDue <- succeeds ["exec", env.envEdge, "openssl", "x509", "-in", certPath, "-noout", "-checkend", "86400"]
    assertBool "the certificate renewed by time is not due" notDue
    timeSerial <- takeWhile (/= '\n') <$> podmanOut ["exec", env.envEdge, "openssl", "x509", "-in", certPath, "-noout", "-serial"]
    servedByTime <- timed $ waitForSecs 180 "nginx to serve the certificate renewed by time" ((== timeSerial) <$> servedSerial env "blog")
    afterTime <- client env "blog"
    assertBool ("the page over the certificate renewed by time, trusting the first pebble alone: " <> afterTime) (token `isInfixOf` afterTime)
    hPutStrLn stderr
        ( "F10 renewal by time: due " <> show (due - notBefore) <> " s after the short certificate's issue; the new one issued "
            <> show (timeNotBefore - due) <> " s after it came due, seen " <> show (seenRenewed - due) <> " s after; served "
            <> show servedByTime <> " s later"
        )

    -- 11. kit-rotate on the control machine: the pair moved aside under a stamp, a new one issued
    step "kit-rotate"
    rotateLog <- control env "salmon-tunnel config kit-rotate --file /work/tunnel-blog.json --peer blog > /work/rotate.json; salmon-tunnel run up < /work/rotate.json 2>&1"
    rotated <- sort <$> listDirectory blogDir
    let asideFiles = [f | f <- rotated, f `notElem` ["join.json", "private.key", "public.key"]]
        stampOf prefix = [drop (length prefix) f | f <- asideFiles, prefix `isPrefixOf` f]
    assertEqual ("the old pair is moved aside, private and public, under one stamp: " <> show rotated) 2 (length asideFiles)
    assertBool ("one stamp for both halves: " <> show asideFiles) (stampOf "private.key." == stampOf "public.key." && length (stampOf "private.key.") == 1)
    oldAside <- ByteString.readFile (blogDir </> ("private.key." <> concat (stampOf "private.key.")))
    assertBool "the moved-aside private key is the one kit-issue made" (oldAside == privateKey)
    newPrivate <- ByteString.readFile (blogDir </> "private.key")
    newMode <- fileMode <$> getFileStatus (blogDir </> "private.key")
    assertEqual "the new private.key is a WireGuard key" 45 (ByteString.length newPrivate)
    assertEqual "the new private.key is 0600" 0o600 (newMode .&. 0o777)
    assertBool "the new private key is not the old one" (newPrivate /= privateKey)
    newPub <- Text.strip . Text.decodeUtf8 <$> ByteString.readFile (blogDir </> "public.key")
    assertBool "the new public key is not the old one" (newPub /= kitPub)
    joinAfter <- readFile (blogDir </> "join.json")
    assertEqual "join.json does not change on a rotation (it holds no kit key)" joinDoc joinAfter
    forM_ [privateKey, newPrivate] $ \k ->
        assertBool "no private key, old or new, is in what kit-rotate printed" (not (ByteString.isInfixOf (ByteString.take 44 k) (Text.encodeUtf8 (Text.pack rotateLog))))
    -- the same directive again moves nothing: public.key is no longer the key config saw
    rotateAgain <- control env "salmon-tunnel run up < /work/rotate.json 2>&1"
    rotatedAgain <- sort <$> listDirectory blogDir
    pubAgain <- Text.strip . Text.decodeUtf8 <$> ByteString.readFile (blogDir </> "public.key")
    assertEqual "a second run of the rotation leaves the files as they were" rotated rotatedAgain
    assertEqual "a second run of the rotation keeps the new key" newPub pubAgain
    assertBool "no private key in the second run's output" (not (ByteString.isInfixOf (ByteString.take 44 newPrivate) (Text.encodeUtf8 (Text.pack rotateAgain))))

    -- 12. the edge on the rotated key: the peer is replaced; the running kit (old key) is cut off until restarted
    step "edge, rotated kit key"
    runEdge env "edge-rotate" (edgeSpecOf blogTunnel [("blog", newPub)])
    peersRotated <- podmanOut ["exec", env.envEdge, "wg", "show", "wg-tun", "peers"]
    assertEqual "the new key is the interface's one peer, the old one pruned" [Text.unpack newPub] (lines peersRotated)
    cutOff <- client env "blog"
    hPutStrLn stderr ("F12 client, old kit after the rotation: " <> cutOff)
    assertBool ("the kit still on the old key is cut off: " <> cutOff) (not (token `isInfixOf` cutOff))
    case env.envSpoke of
        Nothing -> do
            podman ["rm", "-f", "-t", "1", env.envKit]
            startKit env blogDir
        Just units -> do
            -- the recipe's keyed watch: the rotated key is a changed quadlet, so the next pass restarts the kit
            let (service, kitQuadlet, graph) = spokeGraph env units page blogDir
            serviceBefore <- invocation service
            kitBefore <- invocation kitQuadlet
            rotatedPass <- upCapturing graph
            assertUp "the spoke's pass after the rotation" rotatedPass
            assertEqual "the pass after the rotation applied the kit's quadlet only" [quadletHelp kitQuadlet] (appliedQuadlets rotatedPass)
            assertEqual "the service was not restarted by the rotation" serviceBefore =<< invocation service
            kitAfter <- invocation kitQuadlet
            assertBool "the kit was restarted on the rotated key" (kitAfter /= kitBefore)
            assertConfined "the restarted kit" kitQuadlet
            settled <- upCapturing graph
            assertUp "the spoke's pass after that" settled
            assertEqual "the pass after the kit's restart applied nothing" [] (applied settled)
    restartedIn <- timed $ waitForSecs 120 "the page through the kit restarted on the new key" ((token `isInfixOf`) <$> client env "blog")
    hPutStrLn stderr ("F12 rotation: page back " <> show restartedIn <> " s after the kit's restart")
    rotatedKitLog <- podmanOut ["logs", env.envKit]
    assertBool "the restarted kit logs no key" (not (ByteString.isInfixOf (ByteString.take 44 newPrivate) (Text.encodeUtf8 (Text.pack rotatedKitLog))))

    -- 13. the edge's run down (spec 5.2): routes, proxy, zone, peers, the serve unit, and last the
    -- interface and the nft table (feature fbe643eb: each only with salmon's marker) go;
    -- the WireGuard key and the ACME account stay
    step "edge run down"
    let wgKey = stateDir </> "wireguard/private.key"
        accountKey = stateDir </> "acme/account/account.jwk"
        blogRotated = edgeSpecOf blogTunnel [("blog", newPub)]
    -- the markers the run up set when it created them (the loop re-created the interface after
    -- step 8 and both after the reboot): the interface's alias, the table's comment
    assertMarked env "before run down"
    -- copies inside the edge, compared with cmp after the run: no key byte or digest leaves the container
    podman ["exec", env.envEdge, "sh", "-c", "mkdir -p -m 0700 /root/f12-kept && cp " <> wgKey <> " /root/f12-kept/wg && cp " <> accountKey <> " /root/f12-kept/account"]
    runEdgeVerb "down" env "edge-down" blogRotated
    linkLeft <- succeeds ["exec", env.envEdge, "ip", "link", "show", "wg-tun"]
    tableLeft <- succeeds ["exec", env.envEdge, "nft", "list", "table", "inet", "tunnel_tun"]
    microdnsActive <- podmanOut' ["exec", env.envEdge, "systemctl", "is-active", "salmon-microdns.service"]
    nginxActive <- podmanOut' ["exec", env.envEdge, "systemctl", "is-active", "nginx.service"]
    hPutStrLn stderr $
        "F12 after run down: wg-tun " <> (if linkLeft then "still present" else "gone")
            <> "; tunnel_tun " <> (if tableLeft then "still present" else "gone")
            <> "; microdns " <> takeWhile (/= '\n') microdnsActive
            <> "; nginx " <> takeWhile (/= '\n') nginxActive
    assertBool "run down deleted wg-tun (it carried the marker)" (not linkLeft)
    assertBool "run down deleted the nft table tunnel_tun (it carried the marker)" (not tableLeft)
    serveAfterDown <- podmanOut' ["exec", env.envEdge, "systemctl", "is-active", serveUnit]
    assertBool ("the serve unit is stopped: " <> serveAfterDown) (takeWhile (/= '\n') serveAfterDown /= "active")
    unitFileGone <- not <$> succeeds ["exec", env.envEdge, "test", "-e", "/etc/systemd/system/" <> serveUnit]
    assertBool "the serve unit's file is gone" unitFileGone
    routesGone <- not <$> succeeds ["exec", env.envEdge, "test", "-e", "/etc/nginx/salmon-edge/routes.conf"]
    assertBool "nginx's route table is gone" routesGone
    keptWg <- succeeds ["exec", env.envEdge, "cmp", "-s", wgKey, "/root/f12-kept/wg"]
    keptAccount <- succeeds ["exec", env.envEdge, "cmp", "-s", accountKey, "/root/f12-kept/account"]
    assertBool "the edge's WireGuard private key is kept, unchanged" keptWg
    assertBool "the ACME account key is kept, unchanged" keptAccount
    leftInState <- podmanOut' ["exec", env.envEdge, "find", stateDir, "-maxdepth", "3"]
    hPutStrLn stderr ("F12 after run down, the state directory holds:\n" <> leftInState)
    installedGone <- not <$> succeeds ["exec", env.envEdge, "test", "-e", installedMicrodns]
    assertBool "run down removed the installed microdns" installedGone
    uploadLeft <- succeeds ["exec", env.envEdge, "test", "-e", uploadedMicrodns]
    assertBool "run down left the upload where it was" uploadLeft
    downClient <- client env "blog"
    hPutStrLn stderr ("F12 client, after run down: " <> downClient)
    assertBool ("the page is not served after run down: " <> downClient) (not (token `isInfixOf` downClient))
    -- a second run down, with both already gone: nothing to delete, exit 0
    step "edge run down again"
    runEdgeVerb "down" env "edge-down-again" blogRotated
    -- an interface and a table of the same names that salmon did not make (no marker): run down
    -- leaves both and says so in its report
    step "edge run down, a hand-made wg-tun and tunnel_tun"
    podman ["exec", env.envEdge, "ip", "link", "add", "wg-tun", "type", "wireguard"]
    podman ["exec", env.envEdge, "nft", "add", "table", "inet", "tunnel_tun"]
    runEdgeVerb "down" env "edge-down-foreign" blogRotated
    foreignLink <- succeeds ["exec", env.envEdge, "ip", "link", "show", "wg-tun"]
    foreignTable <- succeeds ["exec", env.envEdge, "nft", "list", "table", "inet", "tunnel_tun"]
    assertBool "run down left the hand-made wg-tun" foreignLink
    assertBool "run down left the hand-made tunnel_tun" foreignTable
    foreignLog <- readFile (env.envWork </> "edge-down-foreign.log")
    let leftLines = [l | l <- lines foreignLog, "TeardownLeft" `isInfixOf` l]
    hPutStrLn stderr ("F12 run down over hand-made ones reported:\n" <> unlines leftLines)
    assertBool ("the report says the interface was left: " <> unlines leftLines) (any ("wg-tun" `isInfixOf`) leftLines)
    assertBool ("the report says the table was left: " <> unlines leftLines) (any ("tunnel_tun" `isInfixOf`) leftLines)
    -- the test's own, by exact name
    podman ["exec", env.envEdge, "ip", "link", "del", "wg-tun"]
    podman ["exec", env.envEdge, "nft", "delete", "table", "inet", "tunnel_tun"]

    -- 14. run up again: the kept key, so the edge's public key is the one join.json holds and the
    -- kit, left running untouched, reaches it again
    step "edge, up again after run down"
    runEdge env "edge-4" blogRotated
    edgePubAgain <- takeWhile (/= '\n') <$> podmanOut ["exec", env.envEdge, "wg", "show", "wg-tun", "public-key"]
    assertEqual "the edge's public key survived run down" edgePub edgePubAgain
    assertMarked env "after the run up after run down"
    accountStill <- succeeds ["exec", env.envEdge, "cmp", "-s", accountKey, "/root/f12-kept/account"]
    assertBool "the ACME account key is the same after the next run up" accountStill
    backIn <- timed $ waitForSecs 300 "the page through the untouched kit after run down and up" ((token `isInfixOf`) <$> client env "blog")
    hPutStrLn stderr ("F12 after run down and up: page back in " <> show backIn <> " s, the kit not restarted")
    activeAgain <- podmanOut' ["exec", env.envEdge, "systemctl", "is-active", serveUnit]
    assertEqual "the serve unit is active again" "active" (takeWhile (/= '\n') activeAgain)
    reinstalled <- succeeds ["exec", env.envEdge, "cmp", "-s", uploadedMicrodns, installedMicrodns]
    assertBool "the uploaded microdns is installed again by the run up after run down" reinstalled
    podman ["exec", env.envEdge, "rm", "-rf", "/root/f12-kept"]

    -- 14b. a host spoke beside the kit, following its signed document under run serve --follow
    step "host spoke, a signed document followed"
    hostToken <- hostSpoke env blogPeer edgePub newPub token

    -- 15. revoke: the peers removed from the file, a plain run up
    step "revoke"
    runEdge env "edge-3" (edgeSpecOf emptyTunnel [])
    peersAfter <- podmanOut ["exec", env.envEdge, "wg", "show", "wg-tun", "peers"]
    assertEqual "no peer left on the interface" [] (lines peersAfter)
    -- the loop restarted on the new directive, so it does not put the peer back
    threadDelay 20000000
    peersLater <- podmanOut ["exec", env.envEdge, "wg", "show", "wg-tun", "peers"]
    assertEqual "still no peer 20 s later, under the restarted loop" [] (lines peersLater)
    activeAfter <- podmanOut' ["exec", env.envEdge, "systemctl", "is-active", serveUnit]
    assertEqual "the serve unit is active after the revoke" "active" (takeWhile (/= '\n') activeAfter)
    revoked <- client env "blog"
    hPutStrLn stderr ("F12 client, after the revoke: " <> revoked)
    assertBool ("the name is gone from the zone: " <> revoked) (not (("resolved=" <> env.envEdgeIp) `isInfixOf` revoked))
    assertBool ("the route is gone from nginx (404) and the page is not served: " <> revoked) ("code=404" `isInfixOf` revoked && not (token `isInfixOf` revoked))
    hostRevoked <- client env "nas"
    hPutStrLn stderr ("F12 client, the host's name after the revoke: " <> hostRevoked)
    assertBool ("the host's name is gone from the zone: " <> hostRevoked) (not (("resolved=" <> env.envEdgeIp) `isInfixOf` hostRevoked))
    assertBool ("the host's route is gone from nginx (404): " <> hostRevoked) ("code=404" `isInfixOf` hostRevoked && not (hostToken `isInfixOf` hostRevoked))

    -- 16. the spoke's run down: both units, files and containers go; the kit's files stay (not the recipe's)
    forM_ env.envSpoke $ \units -> do
        step "spoke run down"
        let (service, kitQuadlet, graph) = spokeGraph env units page blogDir
        downReports <- downCapturing graph
        assertEqual "the spoke's run down failed nowhere" [] (failures downReports)
        forM_ [service, kitQuadlet] $ \c -> do
            fileLeft <- doesFileExist (Quadlet.quadletPath c)
            assertBool (Quadlet.quadletPath c <> " is gone") (not fileLeft)
            containerLeft <- succeeds ["container", "exists", Text.unpack (Podman.getContainerName c.containerName)]
            assertBool (Text.unpack (Podman.getContainerName c.containerName) <> "'s container is gone") (not containerLeft)
            load <- unitProperty c "LoadState"
            assertEqual (Text.unpack (Quadlet.serviceTarget c) <> " is unloaded") "not-found" load
        keyLeft <- doesFileExist (blogDir </> "private.key")
        assertBool "the kit's key is not the recipe's to remove" keyLeft
  where
    step what = hPutStrLn stderr ("F12 step: " <> what)
    loaded :: FilePath -> IO Tunnel
    loaded path = loadTunnel path >>= either (\e -> assertFailure ("the turnup file is refused: " <> e) >> error "unreachable") pure

{- | The turnup file (spec 5.1): the edge reached over "ssh" at its address
on the test network (the address the zone and @join.json@ carry; no ssh is
made), the ACME directory the shim's, the state under @\/etc\/wireguard@.
EXTRA, unless empty, is one more top-level line (with its comma).
The renewal window is one day (@renew_days@), not the 14-day default: step
10b's short certificate (valid a day and 'shortMargin' seconds) must not be
due when it is issued, and must come due by time a few minutes later.
-}
turnupFile :: String -> String -> String -> String
turnupFile edgeIp extra peers =
    unlines $
        [ "{"
        , "  \"name\": \"tun\","
        , "  \"domain\": \"" <> domain <> "\","
        , "  \"acme\": {\"directory\": \"https://acmeshim/\", \"email\": \"ops@" <> domain <> "\", \"renew_days\": 1},"
        , "  \"edge\": {\"ssh\": {\"host\": \"" <> edgeIp <> "\", \"user\": \"root\"}, \"state_dir\": \"" <> stateDir <> "\", \"microdns_upload\": \"microdns\", \"microdns_tcp\": true},"
        , "  \"subnet\": \"10.77.0.0/24\","
        , "  \"kits_dir\": \"kits\","
        ]
        <> [extra | not (null extra)]
        <> [ "  \"peers\": [" <> peers <> "]"
        , "}"
        ]

{- | Step 14b: a host spoke beside the kit (spec 6), its document signed and
followed. Takes the kit's peer declaration, the edge's public key, the kit's
current public key and the kit's page token; returns the host's page token.

The host is a container of the edge image, on the test network, with
@NET_ADMIN@ in its own user and network namespaces and no systemd (@sleep@
as its entrypoint, as in "Test.TunnelHostSpokeSpec"). It makes its own key
where its document will look for it (the mesh's key path is the edge's
state directory, under @\/etc\/wireguard@ for AppArmor), and only the public
half leaves it, into the turnup file. The publisher's signing pair is made in
this process ('Signature.writeKeyPair', what @salmon-fleet keygen@ calls); the
host gets the public half alone. The document is written by the turnup's own
node, 'hostDocumentFile', run in this process on the file: the same node the
turnup's @run up@ holds, without its edge call (the edge directive is run on
the edge as in the other steps).
-}
hostSpoke :: Env -> String -> String -> Text.Text -> String -> IO String
hostSpoke env blogPeer edgePub kitPub blogToken = do
    let work = env.envWork </> "work"
        hostsDir = work </> "hosts"
        signingKey = work </> "signing" </> "hosts.jwk"
        hostKey = stateDir </> "wireguard/private.key"
        hostAddress = "10.77.0.30"
    createDirectoryIfMissing True hostsDir
    createDirectoryIfMissing True (takeDirectory signingKey)
    Signature.writeKeyPair signingKey =<< Signature.generateKeyPair
    podman
        [ "run", "-d", "--name", env.envHost, "--network", env.envNet, "--cap-add", "NET_ADMIN"
        , "-v", env.envTools.toolTunnel <> ":/usr/local/bin/salmon-tunnel:ro,Z"
        , "-v", hostsDir <> ":/srv/hosts:ro,Z"
        , "--entrypoint", "sleep", env.envTools.toolEdgeImage, "infinity"
        ]
    podman ["cp", signingKey <> ".pub", env.envHost <> ":/root/hosts.pub"]
    hostPub <- takeWhile (/= '\n') <$> podmanOut ["exec", env.envHost, "sh", "-c", "set -e; umask 077; mkdir -p " <> takeDirectory hostKey <> "; wg genkey > " <> hostKey <> "; wg pubkey < " <> hostKey]
    -- kept in this process only, to look for it in what was printed and published
    hostPrivate <- takeWhile (/= '\n') <$> podmanOut ["exec", env.envHost, "cat", hostKey]
    assertEqual "the host's key is a WireGuard key" 44 (length hostPrivate)
    signingPrivate <- jwkPrivatePart signingKey

    -- the turnup file: the kit and the host, the documents signed
    let nasPeer = "{\"name\": \"nas\", \"kind\": \"host\", \"address\": \"" <> hostAddress <> "\", \"public_key\": \"" <> hostPub <> "\", \"routes\": [{\"name\": \"nas\", \"port\": 2342}]}"
    writeFile (work </> "tunnel-host.json") (turnupFile env.envEdgeIp "  \"hosts_signing_key\": \"signing/hosts.jwk\"," (blogPeer <> ", " <> nasPeer))
    hostTunnel <- loadTunnel (work </> "tunnel-host.json") >>= either (\e -> assertFailure ("the turnup file with a host is refused: " <> e)) pure

    -- the host's document, by the turnup's own node, signed for the label nas
    docPass <- upCapturing (hostDocumentFile hostTunnel "nas")
    assertUp "the host document's pass" docPass
    let docPath = hostDocumentPath hostTunnel "nas"
    assertEqual "the document is hosts_dir/nas.json" (hostsDir </> "nas.json") docPath
    doc <- LBS.readFile docPath
    signingPub <- Signature.readPublicKeyFile (signingKey <> ".pub") >>= either (\e -> assertFailure ("the signing key's public half: " <> Text.unpack e)) pure
    inner <- either (\e -> assertFailure ("the host document does not verify for nas: " <> Text.unpack e)) pure (verifyHostDocument signingPub "nas" doc)
    assertBool "the document signed for nas does not verify for another label" (either (const True) (const False) (verifyHostDocument signingPub "other" doc))
    assertBool "the document names the edge's key" (lbsInfix edgePub inner)
    assertBool "the document dials the edge's address" (lbsInfix (env.envEdgeIp <> ":51820") inner)
    assertBool "no byte of the host's private key is in the document" (not (lbsInfix hostPrivate doc))
    assertBool "no byte of the signing key's private part is in the document" (not (lbsInfix signingPrivate doc))
    docAgain <- upCapturing (hostDocumentFile hostTunnel "nas")
    assertUp "the host document's second pass" docAgain
    assertEqual "the host document's second pass applied nothing" [] (applied docAgain)

    -- the edge with both spokes
    runEdge env "edge-host" (edgeSpecOf hostTunnel [("blog", kitPub)])
    peersBoth <- sort . lines <$> podmanOut ["exec", env.envEdge, "wg", "show", "wg-tun", "peers"]
    assertEqual "the kit's and the host's keys are the interface's peers" (sort [Text.unpack kitPub, hostPub]) peersBoth

    -- the host's service: nginx on the port the route names, and on one the policy does not open
    hostToken <- ("salmon-f12-host-page-" <>) <$> uniqueSuffix
    podmanIn env.envHost "mkdir -p /srv/page && cat > /srv/page/index.html" (hostToken <> "\n")
    podmanIn env.envHost "cat > /root/page.conf" $
        unlines
            [ "pid /tmp/host-page.pid;"
            , "error_log /tmp/host-page.err;"
            , "events {}"
            , "http {"
            , "  access_log off;"
            , "  server { listen 2342; root /srv/page; location / { try_files /index.html =404; } }"
            , "  server { listen 2343; root /srv/page; location / { try_files /index.html =404; } }"
            , "}"
            ]
    podman ["exec", env.envHost, "nginx", "-c", "/root/page.conf"]

    -- the host follows its document: run serve on the directory, the signature required for nas
    podman
        [ "exec", "-d", "-w", "/root", env.envHost, "sh", "-c"
        , "exec salmon-tunnel run serve --follow /srv/hosts --label nas --follow-key nas=/root/hosts.pub --follow-base 5 --listen /run/salmon-host.sock < /dev/null > /root/serve.log 2>&1"
        ]
    appliedIn <- timed $ waitForSecs 120 "the host to apply its document (wg-tun with the edge as its peer)" $ do
        (code, out, _) <- readProcessWithExitCode "podman" ["exec", env.envHost, "wg", "show", "wg-tun", "peers"] ""
        pure (code == ExitSuccess && lines out == [edgePub])
    onHost <- takeWhile (/= '\n') <$> podmanOut ["exec", env.envHost, "wg", "show", "wg-tun", "public-key"]
    assertEqual "the host's interface runs on the key it made" hostPub onHost
    meshTable <- podmanOut' ["exec", env.envHost, "nft", "list", "table", "inet", "mesh_wg-tun"]
    assertBool ("the host's mesh input chain admits the edge on 2342: " <> meshTable) ("2342" `isInfixOf` meshTable)
    throughIn <- timed $ waitForSecs 120 "the host's page through the edge" ((hostToken `isInfixOf`) <$> client env "nas")
    seenHost <- client env "nas"
    hPutStrLn stderr ("F12 client, the host through the tunnel: " <> seenHost)
    hPutStrLn stderr ("F12 host spoke: document applied " <> show appliedIn <> " s after run serve started; page through the edge " <> show throughIn <> " s later")
    assertBool ("nas." <> domain <> " resolves to the edge and serves the host's page") (("resolved=" <> env.envEdgeIp) `isInfixOf` seenHost && hostToken `isInfixOf` seenHost)
    seenKit <- client env "blog"
    assertBool ("the kit's page, beside the host's: " <> seenKit) (blogToken `isInfixOf` seenKit)
    -- the edge reaches the host's routed port over the tunnel, and not another port it listens on
    (okCode, okOut, _) <- readProcessWithExitCode "podman" ["exec", env.envEdge, "curl", "-sS", "--max-time", "5", "http://" <> hostAddress <> ":2342/"] ""
    assertBool ("the edge reaches the host's 2342 over the tunnel: " <> okOut) (okCode == ExitSuccess && hostToken `isInfixOf` okOut)
    (shutCode, shutOut, _) <- readProcessWithExitCode "podman" ["exec", env.envEdge, "curl", "-sS", "--max-time", "5", "http://" <> hostAddress <> ":2343/"] ""
    assertBool ("the host's mesh chain drops the edge on 2343: " <> shutOut) (shutCode /= ExitSuccess && not (hostToken `isInfixOf` shutOut))

    -- a document for nas signed by another key: refused, what was applied stays
    impostor <- Signature.generateKeyPair
    forged <- signHostDocument impostor "nas" inner >>= either (\e -> assertFailure ("signing the forged document: " <> Text.unpack e)) pure
    LBS.writeFile (docPath <> ".tmp") forged
    renameFile (docPath <> ".tmp") docPath
    refusedIn <- timed $ waitForSecs 120 "the host to refuse the document signed by another key" $
        ("follow: refusing the document for nas" `isInfixOf`) <$> podmanOut' ["exec", env.envHost, "cat", "/root/serve.log"]
    hPutStrLn stderr ("F12 host spoke: the forged document refused after " <> show refusedIn <> " s")
    stillPeer <- podmanOut ["exec", env.envHost, "wg", "show", "wg-tun", "peers"]
    assertEqual "the host keeps its interface and peer after the refusal" [edgePub] (lines stillPeer)
    afterRefusal <- client env "nas"
    assertBool ("the host's page is still served after the refusal: " <> afterRefusal) (hostToken `isInfixOf` afterRefusal)
    -- the turnup's pass sees the document does not verify and writes the right one back
    restored <- upCapturing (hostDocumentFile hostTunnel "nas")
    assertUp "the host document's pass after the forgery" restored
    assertEqual "the pass after the forgery rewrote the document" 1 (length (applied restored))
    docBack <- LBS.readFile docPath
    assertEqual "the rewritten document verifies, the same declarations" (Right inner) (verifyHostDocument signingPub "nas" docBack)

    -- nothing secret in what the host printed
    serveLog <- podmanOut' ["exec", env.envHost, "cat", "/root/serve.log"]
    assertBool "the host's serve printed no byte of its private key" (not (hostPrivate `isInfixOf` serveLog))
    assertBool "the host's serve printed what it applied" ("follow: nas" `isInfixOf` serveLog)
    hPutStrLn stderr ("F12 host spoke, the serve log's follow lines:\n" <> unlines [take 200 l | l <- lines serveLog, "follow:" `isPrefixOf` l])
    pure hostToken
  where
    -- a string inside lazy bytes (the documents are small)
    lbsInfix :: String -> LBS.ByteString -> Bool
    lbsInfix needle hay = ByteString.isInfixOf (Text.encodeUtf8 (Text.pack needle)) (LBS.toStrict hay)
    podmanIn c script input = do
        (code, _, err) <- readProcessWithExitCode "podman" ["exec", "-i", c, "sh", "-c", script] input
        unless (code == ExitSuccess) $ assertFailure ("podman exec " <> c <> " " <> script <> ": " <> err)
    -- the JWK's private member, kept in this process to look for it elsewhere
    jwkPrivatePart path = do
        bytes <- LBS.readFile path
        case decode bytes of
            Just (Object o) | Just (String d) <- KeyMap.lookup "d" o -> pure (Text.unpack d)
            _ -> assertFailure "the signing key is not a JWK with a private part"

-- | Where the edge finds the turnup's upload: @tmp\/microdns@ in root's home ('runEdgeVerb' runs there).
uploadedMicrodns :: FilePath
uploadedMicrodns = "/root/tmp/microdns"

-- | Where the edge installs it ('Edge.microdnsInstallPath').
installedMicrodns :: FilePath
installedMicrodns = stateDir </> "bin/microdns"

-- | The unit of a @systemctl restart UNIT@ in a reporter line.
restartOf :: String -> Maybe String
restartOf l = case breakOn "[\"restart\",\"" l of
    Just rest -> Just (takeWhile (/= '"') rest)
    Nothing -> Nothing
  where
    breakOn pat str
        | null str = Nothing
        | pat `isPrefixOfS` str = Just (drop (length pat) str)
        | otherwise = breakOn pat (drop 1 str)
    isPrefixOfS a b = take (length a) b == a

-- | The interface's alias and the nft table's comment are salmon's marker ('Edge.edgeMarker').
assertMarked :: Env -> String -> IO ()
assertMarked env when_ = do
    link <- podmanOut ["exec", env.envEdge, "ip", "-j", "link", "show", "dev", "wg-tun"]
    table <- podmanOut ["exec", env.envEdge, "nft", "-j", "list", "table", "inet", "tunnel_tun"]
    assertBool ("wg-tun carries the marker " <> when_ <> ": " <> link) ("\"ifalias\":\"salmon:tunnel:tun\"" `isInfixOf` link)
    assertBool ("tunnel_tun carries the marker " <> when_ <> ": " <> take 300 table) ("\"comment\": \"salmon:tunnel:tun\"" `isInfixOf` table)

-- | @salmon-tunnel run up@ of an edge directive on the edge; the output is kept under the work directory.
runEdge :: Env -> String -> EdgeSpec -> IO ()
runEdge = runEdgeVerb "up"

-- | @salmon-tunnel run VERB@ of an edge directive on the edge.
runEdgeVerb :: String -> Env -> String -> EdgeSpec -> IO ()
runEdgeVerb verb env label spec = do
    let directive = LBS8.unpack (encode (DirEdge spec))
    -- in root's home, as the turnup's ssh call runs it, so that the upload's relative path resolves
    (code, out, err) <- readProcessWithExitCode "podman" ["exec", "-i", "-w", "/root", env.envEdge, "salmon-tunnel", "run", verb] directive
    writeFile (env.envWork </> (label <> ".log")) (out <> err)
    -- what the pass restarted, for the record (the module notes quote it)
    hPutStrLn stderr ("F12 " <> label <> " restarted: " <> show [unit | l <- lines out, "CommandStart" `isInfixOf` l, Just unit <- [restartOf l]])
    unless (code == ExitSuccess) $ do
        leftInState <- podmanOut' ["exec", env.envEdge, "find", stateDir, "-maxdepth", "3"]
        hPutStrLn stderr ("F12 " <> label <> " failed; the state directory holds:\n" <> leftInState)
        assertFailure $
            "the edge's run " <> verb <> " (" <> label <> ") failed: "
                <> unlines [take 600 l | l <- lines (out <> err), any (`isInfixOf` l) ["Failed", "Blocked", "stderr", "error"]]

{- | A shell script on the control machine: a throwaway container of the edge
image (it needs @wg@), no network, the work directory at @\/work@ and
@salmon-tunnel@ bind-mounted. Returns what it printed.
-}
control :: Env -> String -> IO String
control env script =
    podmanOut
        [ "run", "--rm", "--network", "none"
        , "-v", env.envWork </> "work" <> ":/work:Z"
        , "-v", env.envTools.toolTunnel <> ":/usr/local/bin/salmon-tunnel:ro,Z"
        , env.envTools.toolEdgeImage
        , "sh", "-c", "set -e; " <> script
        ]

{- | The kit as the service's sidecar, on the @join.json@ and @private.key@
of KITDIR (bound read-only: the bind holds the file the container starts
with, so a rotated key needs a new container).
-}
startKit :: Env -> FilePath -> IO ()
startKit env kitDir =
    podman $
        [ "run", "-d", "--name", env.envKit, "--network", "container:" <> env.envSvc
        , "--cap-drop", "all", "--read-only"
        , "-v", kitDir </> "join.json" <> ":/run/tunnel/join.json:ro,Z"
        , "-v", kitDir </> "private.key" <> ":/run/secrets/tunnel.key:ro,Z"
        ]
            <> image
            <> ["--config", "/run/tunnel/join.json", "--key-file", "/run/secrets/tunnel.key"]
  where
    image = case env.envTools.toolKit of
        KitImage img -> [img]
        KitBinary bin -> ["-v", bin <> ":/usr/local/bin/salmon-tunnel-kit:ro,Z", env.envTools.toolEdgeImage, "/usr/local/bin/salmon-tunnel-kit"]

{- | The spoke as "SreBox.TunnelSidecar" declares it, in user scope: the
service an unchanged @nginx:alpine@ on the test network serving PAGE (not
started at boot), the kit 'TunnelSidecar.sidecar' of it on KITDIR's
@join.json@ and @private.key@, its image the real kit image or the local
stand-in ('spokeUnits').
The kit's quadlet is the recipe's own, unamended: hardened by default
('TunnelSidecar.sidecarHardened': every capability dropped, the root
read-only, no new privileges; 'assertConfined' checks the running kit). Returns the two quadlets and the
graph.
-}
spokeGraph :: Env -> SpokeUnits -> FilePath -> FilePath -> (Quadlet.Container, Quadlet.Container, Op)
spokeGraph env units page kitDir =
    (service, TunnelSidecar.kitContainer service kit, TunnelSidecar.tunnelSidecar silent ignoreTrack ignoreTrack ignoreTrack service kit)
  where
    service =
        (Quadlet.container (Podman.ContainerName (Text.pack env.envSvc)) (Text.pack nginxImage))
            { Quadlet.containerScope = Systemd.User
            , Quadlet.containerUnitDir = units.spokeUnitDir
            , Quadlet.containerNetwork = Just (Text.pack env.envNet)
            , Quadlet.containerVolumes = [Podman.VolumeMount page "/usr/share/nginx/html" Podman.ReadOnly]
            , Quadlet.containerWantedBy = Nothing
            }
    kit = TunnelSidecar.sidecar service (Text.pack units.spokeKitImage) (kitDir </> "join.json") (kitDir </> "private.key")

{- | The quadlet's container, running, is confined as 'Quadlet.hardened'
says, read where the kernel says it: its process's capability sets (all
empty) and @NoNewPrivs@ in @\/proc\/PID\/status@, and its root mounted
@ro@ in @\/proc\/PID\/mountinfo@ (a rootless container's process is the
test user's, so the host reads both). Also what podman recorded, for the
message.
-}
assertConfined :: String -> Quadlet.Container -> IO ()
assertConfined what c = do
    let name = Text.unpack (Podman.getContainerName c.containerName)
    pid <- takeWhile (/= '\n') <$> podmanOut ["inspect", "-f", "{{.State.Pid}}", name]
    recorded <- takeWhile (/= '\n') <$> podmanOut ["inspect", "-f", "caps={{.EffectiveCaps}} ro={{.HostConfig.ReadonlyRootfs}} opts={{.HostConfig.SecurityOpt}}", name]
    hPutStrLn stderr ("F12 " <> what <> " confinement, as podman recorded it: " <> recorded)
    status <- lines <$> readFile ("/proc" </> pid </> "status")
    let field k = [drop 1 (dropWhile (/= ':') l) | l <- status, (k <> ":") `isPrefixOf` l]
        trimmed = filter (`notElem` (" \t" :: String))
    forM_ ["CapInh", "CapPrm", "CapEff", "CapBnd", "CapAmb"] $ \k ->
        assertEqual (what <> "'s " <> k <> " is empty") ["0000000000000000"] (map trimmed (field k))
    assertEqual (what <> " gains no new privileges") ["1"] (map trimmed (field "NoNewPrivs"))
    mounts <- lines <$> readFile ("/proc" </> pid </> "mountinfo")
    let rootOptions = [opts | l <- mounts, (_ : _ : _ : _ : "/" : opts : _) <- [words l]]
    assertBool (what <> "'s root is mounted read-only: " <> show rootOptions) (not (null rootOptions) && all (elem "ro" . splitOn ',') rootOptions)
  where
    splitOn :: Char -> String -> [String]
    splitOn sep str = case break (== sep) str of
        (a, []) -> [a]
        (a, _ : rest) -> a : splitOn sep rest

-- | 'UpDown.upTree' with every report kept, a failure's text printed.
upCapturing :: Op -> IO [UpDown.Report Extension]
upCapturing = capturing UpDown.upTree

downCapturing :: Op -> IO [UpDown.Report Extension]
downCapturing = capturing UpDown.downTree

capturing :: (ReporterM IO (UpDown.Report Extension) -> (forall a. Identity a -> IO a) -> Op -> IO Bool) -> Op -> IO [UpDown.Report Extension]
capturing walk graph = do
    ref <- newIORef []
    let r = ReporterM $ \x -> do
            case x of
                UpDown.Failed act e -> hPutStrLn stderr ("F12 spoke node failed: " <> Text.unpack act.shorthand <> ": " <> take 1500 (show e))
                _ -> pure ()
            atomicModifyIORef' ref (\xs -> (x : xs, ()))
    _ <- walk r (pure . runIdentity) graph
    reverse <$> readIORef ref

assertUp :: String -> [UpDown.Report Extension] -> IO ()
assertUp what reports = do
    assertEqual (what <> " failed nowhere") [] (failures reports)
    assertEqual (what <> " blocked nothing") [] [act.shorthand | UpDown.Blocked act <- reports]

failures :: [UpDown.Report Extension] -> [String]
failures reports = [Text.unpack act.shorthand <> ": " <> show e | UpDown.Failed act e <- reports]

-- | What a pass applied, the quadlet directory aside (no check: created each pass, never removed).
applied :: [UpDown.Report Extension] -> [(Text.Text, Text.Text)]
applied reports = [(act.shorthand, act.extension.help) | UpDown.Eval act <- reports, act.shorthand /= "podman-quadlet-dir"]

-- | The quadlet nodes a pass applied (a start or a restart of the unit), by their help.
appliedQuadlets :: [UpDown.Report Extension] -> [Text.Text]
appliedQuadlets reports = [act.extension.help | UpDown.Eval act <- reports, act.shorthand == "podman-quadlet"]

quadletHelp :: Quadlet.Container -> Text.Text
quadletHelp c = "runs " <> c.containerImage <> " as " <> Quadlet.serviceTarget c

-- | A property of the quadlet's generated unit, from the user manager.
unitProperty :: Quadlet.Container -> String -> IO String
unitProperty c property = do
    (_, out, _) <- readProcessWithExitCode "systemctl" ["--user", "show", Text.unpack (Quadlet.serviceTarget c), "--property=" <> property, "--value"] ""
    pure (takeWhile (/= '\n') out)

-- | The unit's @InvocationID@ and its container's id: both change on a restart.
invocation :: Quadlet.Container -> IO (String, String)
invocation c = (,) <$> unitProperty c "InvocationID" <*> podmanOut' ["inspect", "-f", "{{.Id}}", Text.unpack (Podman.getContainerName c.containerName)]

{- | One client request from a fresh container on the network: what microdns
answers for @LABEL.DOMAIN@ and the status and body of @https:\/\/LABEL.DOMAIN\/@
sent to the edge, trusting pebble's chain alone.
-}
client :: Env -> String -> IO String
client env = clientTrusting (env.envWork </> "pebble-chain.pem") env

-- | 'client' trusting the certificates of CHAIN instead.
clientTrusting :: FilePath -> Env -> String -> IO String
clientTrusting chain env label = do
    let name = label <> "." <> domain
        script =
            "echo \"resolved=$(dig +short +time=2 +tries=1 @" <> env.envEdgeIp <> " " <> name <> ")\"; "
                <> "curl -sS --max-time 10 -w '\\ncode=%{http_code}\\n' --cacert /ca.pem --resolve "
                <> name <> ":443:" <> env.envEdgeIp <> " https://" <> name <> "/ 2>&1"
    (_, out, err) <-
        readProcessWithExitCode
            "podman"
            ["run", "--rm", "--network", env.envNet, "-v", chain <> ":/ca.pem:ro,Z", env.envTools.toolEdgeImage, "sh", "-c", script]
            ""
    pure (out <> err)

-- | How long past a day the second pebble's certificates are valid: they come due (expiring within a day) that long after their issue.
shortMargin :: Integer
shortMargin = 180

shortValidity :: Integer
shortValidity = 86400 + shortMargin

{- | The second pebble (10b), @pebble-short@ on the network: its listener's
certificate from the shim's throwaway CA (the edge trusts it), its default
profile valid 'shortValidity'. Points the shim's directory at it and writes
@pebble-short-chain.pem@ (the first pebble's chain and its own). Returns the
shim's directory as it was, to restore.
-}
startShortPebble :: Env -> IO LBS.ByteString
startShortPebble env = do
    let dir = env.envWork </> "pebble-short"
        csr = env.envWork </> "pebble-short.csr"
        ext = env.envWork </> "pebble-short.ext"
        shimDirectory = env.envWork </> "shim" </> "directory"
    createDirectoryIfMissing True dir
    openssl ["req", "-newkey", "rsa:2048", "-nodes", "-keyout", dir </> "key.pem", "-out", csr, "-subj", "/CN=pebble-short"]
    writeFile ext "subjectAltName=DNS:pebble-short\n"
    openssl ["x509", "-req", "-in", csr, "-CA", env.envWork </> "shim-ca.pem", "-CAkey", env.envWork </> "shim-ca.key", "-CAcreateserial", "-out", dir </> "cert.pem", "-days", "2", "-extfile", ext]
    writeFile (dir </> "pebble-config.json") $
        unlines
            [ "{\"pebble\": {"
            , "  \"listenAddress\": \"0.0.0.0:14000\", \"managementListenAddress\": \"0.0.0.0:15000\","
            , "  \"certificate\": \"/test/short/cert.pem\", \"privateKey\": \"/test/short/key.pem\","
            , "  \"httpPort\": 5002, \"tlsPort\": 5001, \"ocspResponderURL\": \"\", \"externalAccountBindingRequired\": false,"
            , "  \"retryAfter\": {\"authz\": 3, \"order\": 5}, \"keyAlgorithm\": \"ecdsa\","
            , "  \"profiles\": {\"default\": {\"description\": \"a day and a margin\", \"validityPeriod\": " <> show shortValidity <> "}}"
            , "}}"
            ]
    forM_ ["key.pem", "cert.pem", "pebble-config.json"] $ \f -> setFileMode (dir </> f) 0o644
    podman
        [ "run", "-d", "--name", env.envPebbleShort, "--network", env.envNet, "--network-alias", "pebble-short"
        , "-e", "PEBBLE_VA_NOSLEEP=1", "-e", "PEBBLE_WFE_NONCEREJECT=0", "-e", "PEBBLE_AUTHZREUSE=0"
        , "-v", dir <> ":/test/short:ro,Z"
        , env.envTools.toolPebbleImage
        , "-config", "/test/short/pebble-config.json", "-dnsserver", env.envEdgeIp <> ":53"
        ]
    waitFor "the second pebble's directory" (succeeds ["exec", env.envEdge, "curl", "-sSf", "https://pebble-short:14000/dir"])
    shortDir <- podmanOut ["exec", env.envEdge, "curl", "-sSf", "https://pebble-short:14000/dir"]
    shortChain <- (<>) <$> podmanOut ["exec", env.envEdge, "curl", "-sSf", "https://pebble-short:15000/roots/0"] <*> podmanOut ["exec", env.envEdge, "curl", "-sSf", "https://pebble-short:15000/intermediates/0"]
    firstChain <- readFile (env.envWork </> "pebble-chain.pem")
    writeFile (env.envWork </> "pebble-short-chain.pem") (firstChain <> shortChain)
    original <- LBS.readFile shimDirectory
    LBS.length original `seq` LBS.writeFile shimDirectory (LBS8.pack shortDir)
    pure original

-- | The certificate's notBefore and notAfter and the edge's clock, in seconds since the epoch, read on the edge.
certTimes :: Env -> FilePath -> IO (Integer, Integer, Integer)
certTimes env path = do
    out <-
        podmanOut
            [ "exec", env.envEdge, "sh", "-c"
            , "date -d \"$(openssl x509 -in " <> path <> " -noout -startdate | cut -d= -f2)\" +%s; "
                <> "date -d \"$(openssl x509 -in " <> path <> " -noout -enddate | cut -d= -f2)\" +%s; date +%s"
            ]
    case map read (lines out) of
        [a, b, c] -> pure (a, b, c)
        _ -> ioError (userError ("cannot read the certificate's dates: " <> out))

-- | The edge's serve unit (F10).
serveUnit :: String
serveUnit = "salmon-tunnel-tun.service"

-- | The interface's peers are exactly these.
peersAre :: Env -> [String] -> IO Bool
peersAre env expected = do
    (code, out, _) <- readProcessWithExitCode "podman" ["exec", env.envEdge, "wg", "show", "wg-tun", "peers"] ""
    pure (code == ExitSuccess && lines out == expected)

-- | The serial of the certificate the edge serves for @LABEL.DOMAIN@ (@openssl s_client@ from a fresh container).
servedSerial :: Env -> String -> IO String
servedSerial env label = do
    let name = label <> "." <> domain
        script = "openssl s_client -connect " <> env.envEdgeIp <> ":443 -servername " <> name <> " </dev/null 2>/dev/null | openssl x509 -noout -serial"
    (_, out, _) <- readProcessWithExitCode "podman" ["run", "--rm", "--network", env.envNet, env.envTools.toolEdgeImage, "sh", "-c", script] ""
    pure (takeWhile (/= '\n') out)

-- | Seconds an action took.
timed :: IO () -> IO Int
timed act = do
    t0 <- getPOSIXTime
    act
    t1 <- getPOSIXTime
    pure (round (t1 - t0))

-------------------------------------------------------------------------------
-- helpers

-- | 'podmanOut' without failing on a non-zero exit (@systemctl is-active@ exits 3 when inactive).
podmanOut' :: [String] -> IO String
podmanOut' args = (\(_, out, _) -> out) <$> readProcessWithExitCode "podman" args ""

podman :: [String] -> IO ()
podman args = void (podmanOut args)

podmanOut :: [String] -> IO String
podmanOut args = do
    (code, out, err) <- readProcessWithExitCode "podman" args ""
    unless (code == ExitSuccess) $
        ioError (userError ("podman " <> unwords args <> " exited " <> show code <> ": " <> out <> err))
    pure out

succeeds :: [String] -> IO Bool
succeeds args = do
    (code, _, _) <- readProcessWithExitCode "podman" args ""
    pure (code == ExitSuccess)

openssl :: [String] -> IO ()
openssl args = do
    (code, out, err) <- readProcessWithExitCode "openssl" args ""
    unless (code == ExitSuccess) $ ioError (userError ("openssl " <> unwords args <> ": " <> out <> err))

waitFor :: String -> IO Bool -> IO ()
waitFor = waitForSecs 90

-- | Probes once a second until it holds or SECS of wall-clock time passed (a probe may itself take seconds).
waitForSecs :: Int -> String -> IO Bool -> IO ()
waitForSecs secs what probe = do
    t0 <- getPOSIXTime
    let go = do
            ok <- probe
            unless ok $ do
                t <- getPOSIXTime
                when (t - t0 > fromIntegral secs) $ ioError (userError (what <> " was not ready within " <> show secs <> "s"))
                threadDelay 1000000 >> go
    go

tempDir :: IO (FilePath, IO ())
tempDir = do
    (code, out, err) <- readProcessWithExitCode "mktemp" ["-d", "-t", "salmon-tunnel-f12.XXXXXX"] ""
    unless (code == ExitSuccess) $ ioError (userError ("mktemp: " <> err))
    let dir = takeWhile (/= '\n') out
    createDirectoryIfMissing True (dir </> "work")
    pure (dir, void (readProcessWithExitCode "rm" ["-rf", dir] ""))

uniqueSuffix :: IO String
uniqueSuffix = do
    pid <- getProcessID
    t <- getPOSIXTime
    pure (show pid <> "-" <> show (floor (t * 1000) `mod` (100000000 :: Integer)))
