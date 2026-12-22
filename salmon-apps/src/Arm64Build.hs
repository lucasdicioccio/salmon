{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Builds one of this repository's executables for arm64, static, in an
emulated container ("SreBox.Arm64Build"), and sets the emulation up
("Salmon.Builtin.Nodes.Arm64Emulation").

> t=$(cabal list-bin salmon-arm64-build)
> $t config emulation | sudo $t run up        # the emulator alone; run down takes the registration back
> $t config build --target salmon-migrator --output DIR/salmon-migrator-aarch64 | $t run up
> $t config build --emulation ... | sudo $t run up     # both, as root

__The emulation is a setting of the whole host's kernel.__ @build@ without
@--emulation@ never changes it: it needs a machine where arm64 programs run
already, and then no root.
-}
module Arm64Build (
    main,
    Seed (..),
    Spec (..),
    BuildSpec (..),
    configure,
    program,
) where

import Control.Monad (unless)
import Data.Aeson (FromJSON, ToJSON)
import Data.Text (Text)
import GHC.Generics (Generic)
import Options.Applicative (command, fullDesc, header, helper, info, long, metavar, optional, progDesc, strOption, subparser, switch, (<**>))
import qualified Options.Applicative as Opt
import Options.Generic (ParseRecord (..))
import System.Directory (XdgDirectory (XdgCache), doesFileExist, getXdgDirectory, makeAbsolute)
import System.FilePath ((</>))

import qualified Salmon.Builtin.CommandLine as CLI
import Salmon.Builtin.Extension
import qualified Salmon.Builtin.Nodes.Arm64Emulation as Emulation
import qualified Salmon.Builtin.Nodes.Debian.OS as Debian
import Salmon.Builtin.Nodes.Debian.Package (packagesKeptTrack)
import Salmon.Op.Configure (Configure (..))
import Salmon.Op.Track (Track (..))
import Salmon.Reporter (reportPrint)
import qualified SreBox.Arm64Build as Build

main :: IO ()
main = do
    let desc =
            fullDesc
                <> progDesc "Builds a static arm64 binary of this repository on a machine of another architecture"
                <> header "salmon-arm64-build"
    cmd <- CLI.parseCommandLine (info parseRecord desc)
    CLI.execCommandOrSeed reportPrint configure program cmd

data Seed
    = SeedEmulation
    | SeedBuild
        { seedSource :: Maybe FilePath
        , seedTarget :: Text
        , seedOutput :: FilePath
        , seedWorkDir :: Maybe FilePath
        , seedEmulation :: Bool
        }

instance ParseRecord Seed where
    parseRecord = combo <**> helper
      where
        combo =
            subparser $
                command "emulation" (info (pure SeedEmulation) (progDesc "arm64 programs and containers run on this machine (changes the host's kernel settings; root)"))
                    <> command "build" (info build (progDesc "one executable, static, for arm64"))
        build =
            SeedBuild
                <$> optional (strOption (long "source" <> metavar "DIR" <> Opt.help "the repository checkout (default: the current directory)"))
                <*> strOption (long "target" <> metavar "NAME" <> Opt.help "a cabal executable")
                <*> strOption (long "output" <> metavar "FILE" <> Opt.help "where the binary goes")
                <*> optional (strOption (long "work-dir" <> metavar "DIR" <> Opt.help "build context and unverified output (default: $XDG_CACHE_HOME/salmon/arm64-build)"))
                <*> switch (long "emulation" <> Opt.help "declare the emulation too (see the emulation command)")

data Spec
    = Emulation
    | Build BuildSpec
    deriving (Eq, Show, Generic)

data BuildSpec = BuildSpec
    { buildSource :: FilePath
    , buildTarget :: Text
    , buildOutput :: FilePath
    , buildWorkDir :: FilePath
    , buildEmulation :: Bool
    }
    deriving (Eq, Show, Generic)

instance FromJSON Spec
instance ToJSON Spec
instance FromJSON BuildSpec
instance ToJSON BuildSpec

configure :: Configure IO Seed Spec
configure = Configure $ \seed -> case seed of
    SeedEmulation -> pure Emulation
    SeedBuild{} -> do
        src <- makeAbsolute (maybe "." id seed.seedSource)
        isCheckout <- doesFileExist (src </> "cabal.project")
        unless isCheckout $ fail (src <> " has no cabal.project: pass --source, the repository checkout")
        out <- makeAbsolute seed.seedOutput
        work <- makeAbsolute =<< maybe (getXdgDirectory XdgCache ("salmon" </> "arm64-build")) pure seed.seedWorkDir
        pure (Build (BuildSpec src seed.seedTarget out work seed.seedEmulation))

program :: Track' Spec
program = packagesKeptTrack $ Track $ \spec -> case spec of
    Emulation -> Emulation.arm64Emulation reportPrint Emulation.debianEmulator
    Build b ->
        Build.arm64Build reportPrint Debian.podman $
            Build.Arm64Build
                { Build.abSource = b.buildSource
                , Build.abTarget = b.buildTarget
                , Build.abOutput = b.buildOutput
                , Build.abWorkDir = b.buildWorkDir
                , Build.abEmulator = if b.buildEmulation then Just Emulation.debianEmulator else Nothing
                }
