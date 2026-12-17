{-# LANGUAGE DataKinds #-}
{-# LANGUAGE LambdaCase #-}

{- | Layer 3 guest fixtures, built where the guest's glibc is (feature
@07b258be@, bug @4c42a9dc@).

A binary the qemu specs copy into a guest (@salmon-postgres-replication-fixture@,
@salmon-wireguard-mesh-fixture@, @salmon-pg-backup@, @salmon-migrator@) links
against the glibc of the machine that built it. Built on a newer host than the
guest (Ubuntu 26.04, glibc 2.43, against a Debian 13 guest, glibc 2.41) it does
not load there. These nodes build those binaries instead in a rootless podman
container of the guests' Debian release, with GHC from ghcup, and copy them
out to a directory the test harness looks in first ('lookupGuestBinary').

Three nodes, in order:

1. the Containerfile, written to 'containerfileFor' the output root;
2. the builder image ('builderTag'), from 'builderBase' pinned by digest,
   with ghcup, GHC and cabal at the pinned versions below;
3. the build: @podman run --rm@ of that image with the repository bind-mounted
   read-only at @\/src@, the named volume 'cabalVolume' at @\/cabal@
   (@CABAL_DIR@: the package index, the store, and the build directory, so a
   second build is incremental), and the output directory at @\/out@. It runs
   @cabal update@, @cabal build@ of the targets, and copies each
   @cabal list-bin@ result to @\/out\/NAME@ (through a temporary name and a
   rename, so a half-copied binary is never seen under its name).

The build has no @check@: it is incremental, and asking whether the outputs
are current would cost what building costs. @down@ removes the builder image
(the 'Podman.buildImage' builtin's own @down@) and the Containerfile, and
leaves the outputs and the volume: @podman volume rm@ by hand discards the
store.

Pins (change them together, and the 'builderTag' with them):

* 'builderBase': @debian:trixie@ by digest, i.e. Debian 13, glibc 2.41. Not
  @debian:stable@: the guests are debootstrapped from the @stable@ suite at
  the time their rootfs was made, and a rootfs made today stays trixie after
  @stable@ moves on, while a floating builder would not. A builder older than
  the guest is fine; only a newer one breaks.
* 'ghcupVersion' and its sha256, 'ghcVersion', 'cabalVersion': what the
  repository builds with on the host.
-}
module SreBox.GuestFixtures (
    -- * Pins
    builderBase,
    ghcupVersion,
    ghcupSha256,
    ghcVersion,
    cabalVersion,
    builderTag,
    cabalVolume,
    guestRelease,
    buildContainerName,

    -- * The build
    GuestBuild (..),
    defaultTargets,
    guestBuild,
    renderContainerfile,
    buildScript,
    runArgs,
    buildGuestFixtures,
    Report (..),

    -- * Where the harness looks
    guestFixturesDirEnv,
    defaultOutputRoot,
    outputDirFor,
    containerfileFor,
    lookupGuestBinary,
) where

import Data.Text (Text)
import qualified Data.Text as Text
import System.Directory (XdgDirectory (XdgCache), doesFileExist, getXdgDirectory)
import System.Environment (lookupEnv)
import System.FilePath ((</>))
import System.Process (proc)

import Salmon.Builtin.Extension
import Salmon.Builtin.Nodes.Binary (Binary, Command (..))
import qualified Salmon.Builtin.Nodes.Binary as Binary
import qualified Salmon.Builtin.Nodes.Filesystem as FS
import qualified Salmon.Builtin.Nodes.Podman as Podman
import Salmon.Op.Ref (mkRef)
import Salmon.Reporter

-------------------------------------------------------------------------------
-- Pins

-- | Debian 13 (trixie), glibc 2.41, as @podman image inspect@ gave its digest on 2026-12-17.
builderBase :: Text
builderBase = "docker.io/library/debian:trixie@sha256:1c2fd3096624441883bc13fd646c376664b3ee8a990fde0f6246e567349512e9"

ghcupVersion :: Text
ghcupVersion = "0.2.6.2"

-- | Of @x86_64-linux-ghcup-0.2.6.2@, from downloads.haskell.org's @SHA256SUMS@.
ghcupSha256 :: Text
ghcupSha256 = "9ed5da5449b48043a0d17e767c05d2ef585e25a639bb934329496c6d2fad9cf8"

ghcVersion :: Text
ghcVersion = "9.10.3"

cabalVersion :: Text
cabalVersion = "3.16.1.0"

-- | The guests' release, as a directory name under the output root.
guestRelease :: Text
guestRelease = "debian-trixie"

-- | Names the pins, so an image built from other pins is another tag.
builderTag :: Text
builderTag = "localhost/salmon-guest-builder:trixie-ghc" <> ghcVersion <> "-cabal" <> cabalVersion

-- | The cabal store, index and build directory, kept between builds.
cabalVolume :: Text
cabalVolume = "salmon-guest-fixtures-cabal-trixie-ghc" <> ghcVersion

{- | A fixed name: a second build while one runs fails on the name instead of
sharing the build directory. A container left behind by a killed run must be
removed by hand (@podman rm -f@).
-}
buildContainerName :: Text
buildContainerName = "salmon-guest-fixtures-build"

-------------------------------------------------------------------------------
-- The build

data GuestBuild = GuestBuild
    { gbSource :: FilePath
    -- ^ the repository checkout (absolute), mounted read-only
    , gbOutputRoot :: FilePath
    -- ^ binaries land in @'outputDirFor' root@ (absolute)
    , gbTargets :: [Text]
    -- ^ cabal executable names; each is copied out under that name
    }
    deriving (Eq, Show)

-- | Every binary a Layer 3 spec copies into a guest.
defaultTargets :: [Text]
defaultTargets =
    [ "salmon-postgres-replication-fixture"
    , "salmon-wireguard-mesh-fixture"
    , "salmon-pg-backup"
    , "salmon-migrator"
    ]

guestBuild :: FilePath -> FilePath -> GuestBuild
guestBuild src out = GuestBuild src out defaultTargets

renderContainerfile :: Text
renderContainerfile =
    Text.unlines
        [ "FROM " <> builderBase
        , "RUN apt-get update \\"
        , " && DEBIAN_FRONTEND=noninteractive apt-get install -y --no-install-recommends binutils build-essential ca-certificates curl git libffi-dev libgmp-dev libncurses-dev libnuma-dev pkg-config xz-utils zlib1g-dev \\"
        , " && rm -rf /var/lib/apt/lists/*"
        , "ENV GHCUP_INSTALL_BASE_PREFIX=/opt"
        , "ENV PATH=/opt/.ghcup/bin:/usr/local/sbin:/usr/local/bin:/usr/sbin:/usr/bin:/sbin:/bin"
        , "RUN curl -fsSL -o /usr/local/bin/ghcup https://downloads.haskell.org/~ghcup/" <> ghcupVersion <> "/x86_64-linux-ghcup-" <> ghcupVersion <> " \\"
        , " && echo '" <> ghcupSha256 <> "  /usr/local/bin/ghcup' | sha256sum -c - \\"
        , " && chmod +x /usr/local/bin/ghcup"
        , "RUN ghcup install ghc " <> ghcVersion <> " --set \\"
        , " && ghcup install cabal " <> cabalVersion <> " --set \\"
        , " && ghcup gc --cache --tmpdirs"
        , "ENV CABAL_DIR=/cabal"
        ]

{- | What runs in the container. The targets are cabal component names, which
carry no shell metacharacters; they are single-quoted anyway.
-}
buildScript :: [Text] -> Text
buildScript targets =
    Text.unlines
        [ "set -eu"
        , -- outside the project: in it, cabal update wants to write /src/dist-newstyle
          "cd /"
        , "cabal update"
        , "cd /src"
        , "cabal build --builddir=/cabal/builddir " <> ts
        , "for t in " <> ts <> "; do"
        , "  bin=$(cabal list-bin --builddir=/cabal/builddir \"$t\" | tail -n 1)"
        , "  cp \"$bin\" \"/out/.$t.tmp\""
        , "  mv \"/out/.$t.tmp\" \"/out/$t\""
        , "done"
        ]
  where
    ts = Text.unwords [quote t | t <- targets]
    quote t = "'" <> t <> "'"

runArgs :: GuestBuild -> [String]
runArgs gb =
    [ "run"
    , "--rm"
    , "--name"
    , Text.unpack buildContainerName
    , "-v"
    , gb.gbSource <> ":/src:ro"
    , "-v"
    , Text.unpack cabalVolume <> ":/cabal"
    , "-v"
    , outputDirFor gb.gbOutputRoot <> ":/out"
    , Text.unpack builderTag
    , "bash"
    , "-c"
    , Text.unpack (buildScript gb.gbTargets)
    ]

data Report
    = BuildImage !Podman.Report
    | BuildFixtures ![Text] !Binary.Report
    deriving (Show)

newtype RunBuild = RunBuild GuestBuild

runBuildCommand :: Command "podman" RunBuild
runBuildCommand = Command $ \(RunBuild gb) -> proc "podman" (runArgs gb)

buildGuestFixtures :: Reporter Report -> Track' (Binary "podman") -> GuestBuild -> Op
buildGuestFixtures r podman gb =
    Binary.withBinaryWith Binary.streamed podman runBuildCommand (RunBuild gb) $ \build ->
        op "guest-fixtures-build" (deps [image, outDir]) $ \actions ->
            actions
                { help = "builds the Layer 3 guest fixtures in a " <> guestRelease <> " container: " <> Text.intercalate ", " gb.gbTargets
                , notes =
                    [ "source (read-only): " <> Text.pack gb.gbSource
                    , "output: " <> Text.pack (outputDirFor gb.gbOutputRoot)
                    , "cabal store, index and build directory: podman volume " <> cabalVolume <> " (kept by down)"
                    , "no check: the build is incremental, so up always runs it"
                    ]
                , ref = mkRef "guest-fixtures-build" (outputDirFor gb.gbOutputRoot)
                , up = build (contramap (BuildFixtures gb.gbTargets) r)
                }
  where
    image =
        Podman.buildImage
            (contramap BuildImage r)
            podman
            (FS.generateFileContents renderContainerfile (containerfileFor gb.gbOutputRoot))
            builderTag
    -- shared: it holds the outputs, which down leaves
    outDir = FS.sharedDir (FS.Directory (outputDirFor gb.gbOutputRoot))

-------------------------------------------------------------------------------
-- Where the harness looks

-- | Overrides 'defaultOutputRoot', e.g. under sudo, where the cache is root's.
guestFixturesDirEnv :: String
guestFixturesDirEnv = "SALMON_GUEST_FIXTURES_DIR"

-- | @$SALMON_GUEST_FIXTURES_DIR@, else @$XDG_CACHE_HOME\/salmon\/guest-fixtures@.
defaultOutputRoot :: IO FilePath
defaultOutputRoot =
    lookupEnv guestFixturesDirEnv >>= \case
        Just d | not (null d) -> pure d
        _ -> getXdgDirectory XdgCache ("salmon" </> "guest-fixtures")

{- | In a directory of its own: it is the build context, and the outputs'
directory would otherwise be sent to podman with it.
-}
containerfileFor :: FilePath -> FilePath
containerfileFor root = root </> "builder" </> "Containerfile"

outputDirFor :: FilePath -> FilePath
outputDirFor root = root </> Text.unpack guestRelease

-- | The container-built binary of that name, if one was built.
lookupGuestBinary :: String -> IO (Maybe FilePath)
lookupGuestBinary name = do
    root <- defaultOutputRoot
    let path = outputDirFor root </> name
    present <- doesFileExist path
    pure (if present then Just path else Nothing)
