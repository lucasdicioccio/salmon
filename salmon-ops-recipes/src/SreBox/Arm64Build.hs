{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}

{- | One of this repository's executables, built for arm64 (aarch64) Linux on
a machine of another architecture and linked static, at a path the
declaration names.

GHC does not cross-compile here: an arm64 Alpine container runs an arm64 GHC,
through the emulator "Salmon.Builtin.Nodes.Arm64Emulation" registers with the
kernel. Every instruction of the compiler is emulated, so it is slow; the
module notes have the time of the first build. The recipe is otherwise
"SreBox.GuestFixtures"' static flavour: same Alpine packages, GHC and cabal.

The nodes, in order:

1. the emulation, when 'abEmulator' declares it (it needs root). Without it
   the machine has to run arm64 programs already, and the rest needs no root;
2. the Containerfile, in the work directory;
3. the builder image ('builderTag');
4. the build: the repository mounted read-only, the cabal store, index and
   build directory in the podman volume 'cabalVolume', so that a second build
   only does what changed. The executable is copied out, and __takes its
   declared name only once this machine has read in its header__ that it is
   an aarch64 ELF executable with no program interpreter ('elfProblem').

The build has no @check@, like the guest fixtures': asking whether the output
is current would cost what building costs. Nothing refreshes the package
index while it can still satisfy the project, since a newer one can choose
other versions and so rebuild everything. @down@ removes the image and the
Containerfile, and leaves the output and the volume (@podman volume rm@).

What 'Built' reports, a path and its SHA-256, is an entry of the
@linux-aarch64@ kind in a "Salmon.Builtin.Nodes.Bootstrap" manifest.
-}
module SreBox.Arm64Build (
    Arm64Build (..),
    arm64Build,
    Report (..),
    Arm64BuildError (..),

    -- * Pins and names
    arm64Base,
    ghcupArm64Sha256,
    builderTag,
    cabalVolume,
    containerName,

    -- * Pieces, for tests
    renderContainerfile,
    buildScript,
    runArgs,
    elfProblem,
    placeBuilt,
) where

import Control.Exception (Exception, throwIO)
import Control.Monad (forM_)
import Data.Bits (shiftL, (.|.))
import Data.ByteString (ByteString)
import qualified Data.ByteString as ByteString
import Data.Text (Text)
import qualified Data.Text as Text
import System.Directory (copyFile, removeFile, renameFile)
import System.FilePath (takeDirectory, takeFileName, (</>))
import System.Process (proc)

import Salmon.Builtin.Extension
import qualified Salmon.Builtin.Nodes.Arm64Emulation as Emulation
import Salmon.Builtin.Nodes.Binary (Binary, Command (..))
import qualified Salmon.Builtin.Nodes.Binary as Binary
import Salmon.Builtin.Nodes.Debian.Package (packagesKept)
import qualified Salmon.Builtin.Nodes.Filesystem as FS
import qualified Salmon.Builtin.Nodes.Podman as Podman
import Salmon.Builtin.Nodes.RemoteFile (contentDigest)
import Salmon.Op.OpGraph (inject)
import Salmon.Op.Ref (mkRef)
import Salmon.Reporter
import qualified SreBox.GuestFixtures as GuestFixtures

data Arm64Build = Arm64Build
    { abSource :: FilePath
    -- ^ the repository checkout (absolute), mounted read-only
    , abTarget :: Text
    -- ^ a cabal executable's name
    , abOutput :: FilePath
    -- ^ where the binary goes (absolute)
    , abWorkDir :: FilePath
    -- ^ this declaration's own (absolute): the build context, and the binary before it is verified
    , abEmulator :: Maybe Emulation.Emulator
    -- ^ declare the emulation too
    }
    deriving (Eq, Show)

data Report
    = Emulate !Emulation.Report
    | BuildImage !Podman.Report
    | Build !Binary.Report
    | -- | verified and in place: its path, size and SHA-256
      Built !FilePath !Int !Text
    deriving (Show)

newtype Arm64BuildError = Arm64BuildError Text

instance Show Arm64BuildError where
    show (Arm64BuildError t) = "arm64 build: " <> Text.unpack t

instance Exception Arm64BuildError

-------------------------------------------------------------------------------

-- | 'GuestFixtures.muslBase''s tag, for arm64: from its manifest list on 2026-12-22.
arm64Base :: Text
arm64Base = "docker.io/library/alpine:3.22@sha256:e233f2058b0628266762f745a2c17e623b418e0090f47d223909d1f9a7d4367e"

-- | Of @aarch64-linux-ghcup-@'GuestFixtures.ghcupVersion', from downloads.haskell.org's @SHA256SUMS@.
ghcupArm64Sha256 :: Text
ghcupArm64Sha256 = "65a5f05120288ee4f1a81d28825374b6af317456a351a586adfce90c6dc29e3b"

builderTag :: Text
builderTag = "localhost/salmon-arm64-builder:alpine3.22-musl-ghc" <> GuestFixtures.ghcVersion <> "-cabal" <> GuestFixtures.cabalVersion

cabalVolume :: Text
cabalVolume = "salmon-arm64-build-cabal-alpine3.22-musl-ghc" <> GuestFixtures.ghcVersion

{- | Fixed, so that a second build while one runs fails on the name rather
than share the build directory. @podman rm -f@ what a killed run left.
-}
containerName :: Text
containerName = "salmon-arm64-build"

{- | GHC goes in without its HTML documentation: about 6,000 files, which its
Makefile copies with a few emulated processes each.
-}
renderContainerfile :: Text
renderContainerfile = GuestFixtures.muslContainerfileOn arm64Base "aarch64" ghcupArm64Sha256 ["--install-targets '" <> Text.unwords ghcInstallTargets <> "'"]

-- | What @install@ depends on in GHC 9.10.3's binary distribution, less @install_docs@.
ghcInstallTargets :: [Text]
ghcInstallTargets = ["install_bin", "install_lib", "install_extra", "install_man", "install_data", "update_package_db"]

{- | What runs in the container; the binary is left stripped at
@\/out\/TARGET@. @--semaphore@: the modules of one package are compiled in
parallel too, by as many jobs in all as the machine has processors. Salmon's
own packages are long chains of one package each, and it is them that take
the time.
-}
buildScript :: Text -> Text
buildScript target =
    Text.unlines
        [ "set -eu"
        , "cd /src"
        , "b='--builddir=/cabal/builddir --enable-executable-static'"
        , "planned() { cabal build $b --dry-run " <> t <> "; }"
        , "planned || (cd / && cabal update)"
        , -- an update that was killed leaves an index cabal calls up to date and cannot read
          "planned || (cd / && rm -rf /cabal/packages/hackage.haskell.org && cabal update)"
        , "cabal build $b -j --semaphore " <> t
        , "strip -o /out/" <> t <> " \"$(cabal list-bin $b " <> t <> " | tail -n 1)\""
        ]
  where
    t = "'" <> target <> "'"

stagingDir :: Arm64Build -> FilePath
stagingDir b = b.abWorkDir </> "unverified"

runArgs :: Arm64Build -> [String]
runArgs b =
    [ "run"
    , "--rm"
    , "--platform"
    , "linux/arm64"
    , "--name"
    , Text.unpack containerName
    , "-v"
    , b.abSource <> ":/src:ro"
    , "-v"
    , Text.unpack cabalVolume <> ":/cabal"
    , "-v"
    , stagingDir b <> ":/out"
    , Text.unpack builderTag
    , "bash"
    , "-c"
    , Text.unpack (buildScript b.abTarget)
    ]

runBuildCommand :: Command "podman" Arm64Build
runBuildCommand = Command (proc "podman" . runArgs)

arm64Build :: Reporter Report -> Track' (Binary "podman") -> Arm64Build -> Op
arm64Build r podman b =
    packagesKept $ Binary.withBinaryWith Binary.streamed podman runBuildCommand b $ \build ->
        op "arm64-build" (deps [image, FS.sharedDir (FS.Directory (stagingDir b)), FS.sharedDir (FS.Directory (takeDirectory b.abOutput))]) $ \actions ->
            actions
                { help = "builds " <> b.abTarget <> " for arm64, static, in an emulated container, at " <> Text.pack b.abOutput
                , notes =
                    [ "source (read-only): " <> Text.pack b.abSource
                    , "cabal store, index and build directory: podman volume " <> cabalVolume <> " (kept by down)"
                    , "no check: the build is incremental, so up always runs it"
                    ]
                , ref = mkRef "arm64-build" b.abOutput
                , up = do
                    build (contramap Build r)
                    (size, sha) <- placeBuilt (stagingDir b </> Text.unpack b.abTarget) b.abOutput
                    runReporter r (Built b.abOutput size sha)
                }
  where
    image =
        maybe id (\e -> (`inject` Emulation.arm64Emulation (contramap Emulate r) e)) b.abEmulator $
            Podman.buildImageWith
                (contramap BuildImage r)
                podman
                Podman.defaultBuildOptions{Podman.buildOutput = Binary.streamed}
                (FS.generateFileContents renderContainerfile (b.abWorkDir </> "builder" </> "Containerfile"))
                builderTag

{- | Moves a built binary to its declared path if it is what it should be,
and says its size and SHA-256. What was at the path stays when it is not.
-}
placeBuilt :: FilePath -> FilePath -> IO (Int, Text)
placeBuilt built output = do
    bytes <- ByteString.readFile built
    forM_ (elfProblem bytes) $ \why -> throwIO (Arm64BuildError (Text.pack built <> " " <> why <> "; " <> Text.pack output <> " is left as it was"))
    -- the work directory may be on another file system: a copy, then a rename
    let tmp = takeDirectory output </> ("." <> takeFileName output <> ".tmp")
    copyFile built tmp
    renameFile tmp output
    removeFile built
    pure (ByteString.length bytes, contentDigest bytes)

{- | Why these bytes are not a static aarch64 Linux executable, if they are
not. @Exec@ and @Dyn@ (static-pie) both pass; a program interpreter, which is
what makes an executable need the target's libc, does not.
-}
elfProblem :: ByteString -> Maybe Text
elfProblem bytes
    | ByteString.take 6 bytes /= ByteString.pack [0x7f, 0x45, 0x4c, 0x46, 2, 1] = Just "is not a 64-bit little-endian ELF file"
    | ByteString.length bytes < 64 = Just "has a truncated ELF header"
    | machine /= 0xb7 = Just ("is not for aarch64 (ELF machine " <> Text.pack (show machine) <> ")")
    | le 2 16 `notElem` [2, 3] = Just "is not an executable"
    | phnum == 0 || phentsize < 4 || phoff < 64 || phoff > ByteString.length bytes - phnum * phentsize = Just "has no readable program headers"
    | 3 `elem` [le 4 (phoff + i * phentsize) | i <- [0 .. phnum - 1]] = Just "is not static: it names a program interpreter"
    | otherwise = Nothing
  where
    machine = le 2 18
    phoff = le 8 32
    phentsize = le 2 54
    phnum = le 2 56
    le :: Int -> Int -> Int
    le n at = foldr (\i acc -> acc `shiftL` 8 .|. fromIntegral (ByteString.index bytes (at + i))) 0 [0 .. n - 1]
