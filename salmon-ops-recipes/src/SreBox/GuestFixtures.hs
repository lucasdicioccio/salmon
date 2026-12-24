{-# LANGUAGE DataKinds #-}
{-# LANGUAGE LambdaCase #-}

{- | Layer 3 guest fixtures, built where the guest's glibc is (feature
@07b258be@, bug @4c42a9dc@).

A binary the qemu specs copy into a guest (@salmon-wireguard-mesh-fixture@,
@salmon-pg-backup@, @salmon-migrator@) links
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

== The musl static flavour (feature @66e9e0e1@)

'MuslStatic' builds the same targets fully statically linked against musl,
in an Alpine container ('muslBase', pinned by digest; GHC from ghcup's
Alpine bindist at the same pins), so a binary loads on any x86_64 Linux
guest whatever its libc. Not static glibc: glibc's NSS @dlopen@s modules
for user and host lookups at run time and needs a matching glibc for them.
musl has no NSS: it reads @\/etc\/passwd@, @\/etc\/group@, @\/etc\/hosts@
and @\/etc\/resolv.conf@ itself, which is what a debootstrapped guest has
(no LDAP or @systemd-resolved@ @nss@ module is consulted, so a user or host
only such a module knows is not found).

It has its own Containerfile directory ('builderDirFor'), image tag, cabal
volume, container name and output directory ('releaseDir'), so the two
flavours never share a store or an output, and 'DebianTrixie' renders what
it rendered before this flavour existed. The build passes
@--enable-executable-static@ and refuses (before copying) a binary that
still has a program interpreter (@readelf -l@ shows @INTERP@), and copies
out a stripped binary (@strip -o@); the Debian flavour's copies are not
stripped, as before.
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

    -- * Flavours
    Flavour (..),
    muslBase,
    muslRelease,
    muslBuilderTag,
    muslCabalVolume,
    muslBuildContainerName,
    flavourBase,
    flavourTag,
    flavourVolume,
    flavourContainerName,
    releaseDir,
    renderContainerfileFor,
    muslContainerfileOn,
    staticBuildScript,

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
    flavourOutputDirFor,
    builderDirFor,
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
-- Flavours

-- | Which libc the guest fixtures are built against.
data Flavour
    = -- | dynamically linked against Debian 13's glibc (the default)
      DebianTrixie
    | -- | statically linked against musl, in an Alpine container
      MuslStatic
    deriving (Eq, Show, Bounded, Enum)

-- | Alpine 3.22.8, as @podman image inspect@ gave its digest on 2026-12-17.
muslBase :: Text
muslBase = "docker.io/library/alpine:3.22@sha256:9db2934886712d877c932e07249c75a59e6ca27adfbccc05261987a17bef2d63"

-- | The static outputs' directory name under the output root: no release, they load on any.
muslRelease :: Text
muslRelease = "musl-static"

muslBuilderTag :: Text
muslBuilderTag = "localhost/salmon-guest-builder:alpine3.22-musl-ghc" <> ghcVersion <> "-cabal" <> cabalVersion

muslCabalVolume :: Text
muslCabalVolume = "salmon-guest-fixtures-cabal-alpine3.22-musl-ghc" <> ghcVersion

muslBuildContainerName :: Text
muslBuildContainerName = "salmon-guest-fixtures-build-musl"

flavourBase :: Flavour -> Text
flavourBase DebianTrixie = builderBase
flavourBase MuslStatic = muslBase

flavourTag :: Flavour -> Text
flavourTag DebianTrixie = builderTag
flavourTag MuslStatic = muslBuilderTag

flavourVolume :: Flavour -> Text
flavourVolume DebianTrixie = cabalVolume
flavourVolume MuslStatic = muslCabalVolume

flavourContainerName :: Flavour -> Text
flavourContainerName DebianTrixie = buildContainerName
flavourContainerName MuslStatic = muslBuildContainerName

-- | The outputs' directory name under the output root.
releaseDir :: Flavour -> Text
releaseDir DebianTrixie = guestRelease
releaseDir MuslStatic = muslRelease

renderContainerfileFor :: Flavour -> Text
renderContainerfileFor DebianTrixie = renderContainerfile
renderContainerfileFor MuslStatic = renderMuslContainerfile

{- | The static libraries are what a static link needs (@gmp-static@,
@zlib-static@, @ncurses-static@ for @terminfo@); the ghcup binary is the
same static one the Debian builder checks, and on Alpine it installs GHC's
Alpine bindist.
-}
renderMuslContainerfile :: Text
renderMuslContainerfile = muslContainerfileOn muslBase "x86_64" ghcupSha256 []

{- | That file on another Alpine base image, with the ghcup of another
architecture and its SHA-256, and options for @ghcup install ghc@:
"SreBox.Arm64Build" has the arm64 one.
-}
muslContainerfileOn :: Text -> Text -> Text -> [Text] -> Text
muslContainerfileOn base ghcupArch sha256 ghcOptions =
    Text.unlines
        [ "FROM " <> base
        , "RUN apk add --no-cache bash binutils build-base ca-certificates curl git gmp-dev gmp-static libffi-dev ncurses-dev ncurses-static numactl-dev perl pkgconf tar xz zlib-dev zlib-static"
        , "ENV GHCUP_INSTALL_BASE_PREFIX=/opt"
        , "ENV PATH=/opt/.ghcup/bin:/usr/local/sbin:/usr/local/bin:/usr/sbin:/usr/bin:/sbin:/bin"
        , "RUN curl -fsSL -o /usr/local/bin/ghcup https://downloads.haskell.org/~ghcup/" <> ghcupVersion <> "/" <> ghcupArch <> "-linux-ghcup-" <> ghcupVersion <> " \\"
        , " && echo '" <> sha256 <> "  /usr/local/bin/ghcup' | sha256sum -c - \\"
        , " && chmod +x /usr/local/bin/ghcup"
        , "RUN ghcup install ghc " <> ghcVersion <> " --set" <> foldMap (" " <>) ghcOptions <> " \\"
        , " && ghcup install cabal " <> cabalVersion <> " --set \\"
        , " && ghcup gc --cache --tmpdirs"
        , "ENV CABAL_DIR=/cabal"
        ]

-------------------------------------------------------------------------------
-- The build

data GuestBuild = GuestBuild
    { gbSource :: FilePath
    -- ^ the repository checkout (absolute), mounted read-only
    , gbOutputRoot :: FilePath
    -- ^ binaries land in @'flavourOutputDirFor' flavour root@ (absolute)
    , gbTargets :: [Text]
    -- ^ cabal executable names; each is copied out under that name
    , gbFlavour :: Flavour
    }
    deriving (Eq, Show)

-- | Every binary a Layer 3 spec copies into a guest, and
-- @salmon-postgres-replication-fixture@, which none copies since feature
-- @d356b623@ (left here so that the default directive stays what it was).
defaultTargets :: [Text]
defaultTargets =
    [ "salmon-postgres-replication-fixture"
    , "salmon-wireguard-mesh-fixture"
    , "salmon-pg-backup"
    , "salmon-migrator"
    , "salmon-init-supervisor-fixture"
    , "salmon-interrupted-up-fixture"
    , "salmon-debian-packages-fixture"
    ]

-- | The Debian flavour.
guestBuild :: FilePath -> FilePath -> GuestBuild
guestBuild src out = GuestBuild src out defaultTargets DebianTrixie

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
    ts = quoteTargets targets

quoteTargets :: [Text] -> Text
quoteTargets targets = Text.unwords ["'" <> t <> "'" | t <- targets]

{- | 'buildScript' for 'MuslStatic': the executables linked static, and a
binary that still names a program interpreter (a dynamic link that slipped
through) stops the build before it is copied out. The copy is stripped
(@strip -o@, binutils', on the copy only: the build directory keeps its
symbols, and the cabal configuration, hence the volume's build, is the same
as without it): 86 MB becomes 55 MB for @salmon-migrator@. Not UPX-packed:
see the module notes for the measurements.
-}
staticBuildScript :: [Text] -> Text
staticBuildScript targets =
    Text.unlines
        [ "set -eu"
        , "cd /"
        , "cabal update"
        , "cd /src"
        , "cabal build --builddir=/cabal/builddir --enable-executable-static " <> ts
        , "for t in " <> ts <> "; do"
        , "  bin=$(cabal list-bin --builddir=/cabal/builddir --enable-executable-static \"$t\" | tail -n 1)"
        , "  if readelf -l \"$bin\" | grep -q INTERP; then echo \"$t: not statically linked\" >&2; exit 1; fi"
        , "  strip -o \"/out/.$t.tmp\" \"$bin\""
        , "  mv \"/out/.$t.tmp\" \"/out/$t\""
        , "done"
        ]
  where
    ts = quoteTargets targets

scriptFor :: Flavour -> [Text] -> Text
scriptFor DebianTrixie = buildScript
scriptFor MuslStatic = staticBuildScript

runArgs :: GuestBuild -> [String]
runArgs gb =
    [ "run"
    , "--rm"
    , "--name"
    , Text.unpack (flavourContainerName gb.gbFlavour)
    , "-v"
    , gb.gbSource <> ":/src:ro"
    , "-v"
    , Text.unpack (flavourVolume gb.gbFlavour) <> ":/cabal"
    , "-v"
    , flavourOutputDirFor gb.gbFlavour gb.gbOutputRoot <> ":/out"
    , Text.unpack (flavourTag gb.gbFlavour)
    , "bash"
    , "-c"
    , Text.unpack (scriptFor gb.gbFlavour gb.gbTargets)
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
                { help = helpFor gb.gbFlavour <> Text.intercalate ", " gb.gbTargets
                , notes =
                    [ "source (read-only): " <> Text.pack gb.gbSource
                    , "output: " <> Text.pack out
                    , "cabal store, index and build directory: podman volume " <> flavourVolume gb.gbFlavour <> " (kept by down)"
                    , "no check: the build is incremental, so up always runs it"
                    ]
                , ref = mkRef "guest-fixtures-build" out
                , up = build (contramap (BuildFixtures gb.gbTargets) r)
                }
  where
    out = flavourOutputDirFor gb.gbFlavour gb.gbOutputRoot
    helpFor DebianTrixie = "builds the Layer 3 guest fixtures in a " <> guestRelease <> " container: "
    helpFor MuslStatic = "builds the Layer 3 guest fixtures statically linked against musl and stripped, in an Alpine container: "
    image =
        Podman.buildImage
            (contramap BuildImage r)
            podman
            (FS.generateFileContents (renderContainerfileFor gb.gbFlavour) (builderDirFor gb.gbFlavour gb.gbOutputRoot </> "Containerfile"))
            (flavourTag gb.gbFlavour)
    -- shared: it holds the outputs, which down leaves
    outDir = FS.sharedDir (FS.Directory out)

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
containerfileFor root = builderDirFor DebianTrixie root </> "Containerfile"

-- | The Debian flavour's 'flavourOutputDirFor'.
outputDirFor :: FilePath -> FilePath
outputDirFor = flavourOutputDirFor DebianTrixie

flavourOutputDirFor :: Flavour -> FilePath -> FilePath
flavourOutputDirFor f root = root </> Text.unpack (releaseDir f)

-- | The build context: @builder@ for Debian (as before the musl flavour), @builder-musl@ for musl.
builderDirFor :: Flavour -> FilePath -> FilePath
builderDirFor DebianTrixie root = root </> "builder"
builderDirFor MuslStatic root = root </> "builder-musl"

{- | The container-built binary of that name, if one was built: the Debian
build first (exactly the guests' glibc), else the musl static one.
-}
lookupGuestBinary :: String -> IO (Maybe FilePath)
lookupGuestBinary name = do
    root <- defaultOutputRoot
    firstPresent [flavourOutputDirFor f root </> name | f <- [DebianTrixie, MuslStatic]]
  where
    firstPresent [] = pure Nothing
    firstPresent (p : ps) = do
        present <- doesFileExist p
        if present then pure (Just p) else firstPresent ps
