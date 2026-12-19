{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Builds the Layer 3 guest fixtures in a rootless podman container of the
guests' Debian release, so they load on the guest's glibc (feature
@07b258be@). The nodes are "SreBox.GuestFixtures"'s; this is the usual
seed -> directive -> ops shape around them. Unprivileged: no sudo.

> t=$(cabal list-bin salmon-guest-fixtures)
> $t config build > guest-fixtures.json   # from the checkout; --source DIR, --out DIR, --target NAME...
> $t run tree < guest-fixtures.json
> $t run up < guest-fixtures.json         # first run: a GHC download and a full dependency build
> $t config build --static > gf-musl.json  # the musl static flavour, in an Alpine container (feature @66e9e0e1@)

The specs then pick the binaries up from @$XDG_CACHE_HOME\/salmon\/guest-fixtures\/debian-trixie@
(or @$SALMON_GUEST_FIXTURES_DIR@, e.g. under sudo), else from its
@musl-static@ sibling, see "SreBox.GuestFixtures".
-}
module GuestFixtures (
    main,
    Seed (..),
    Spec (..),
    configure,
    program,
    specBuild,
) where

import Data.Aeson (FromJSON, ToJSON (..), defaultOptions, genericToEncoding, genericToJSON, omitNothingFields)
import Data.Text (Text)
import GHC.Generics (Generic)
import Options.Applicative (command, execParser, fullDesc, header, helper, info, long, many, metavar, optional, progDesc, strOption, subparser, switch, (<**>))
import qualified Options.Applicative as Opt
import Options.Generic (ParseRecord (..))
import System.Directory (doesFileExist, makeAbsolute)
import System.FilePath ((</>))

import qualified Salmon.Builtin.CommandLine as CLI
import Salmon.Builtin.Extension
import Salmon.Builtin.Nodes.Debian.Package (packagesKeptTrack)
import qualified Salmon.Builtin.Nodes.Debian.OS as Debian
import Salmon.Op.Configure (Configure (..))
import Salmon.Op.Track (Track (..))
import Salmon.Reporter (reportPrint)
import qualified SreBox.GuestFixtures as GF

main :: IO ()
main = do
    let desc =
            fullDesc
                <> progDesc "Builds the Layer 3 guest fixtures in a container of the guests' Debian release (rootless podman)"
                <> header "salmon-guest-fixtures"
    cmd <- execParser (info parseRecord desc)
    CLI.execCommandOrSeed reportPrint configure program cmd

data Seed = SeedBuild
    { seedSource :: Maybe FilePath
    , seedOut :: Maybe FilePath
    , seedTargets :: [Text]
    , seedStatic :: Bool
    }

instance ParseRecord Seed where
    parseRecord = combo <**> helper
      where
        combo =
            subparser $
                command "build" (info build (progDesc "the guest fixture binaries, built in a debian:trixie container (or, with --static, linked statically against musl)"))
        build =
            SeedBuild
                <$> optional (strOption (long "source" <> metavar "DIR" <> Opt.help "the repository checkout (default: the current directory)"))
                <*> optional (strOption (long "out" <> metavar "DIR" <> Opt.help "output root (default: $SALMON_GUEST_FIXTURES_DIR, else $XDG_CACHE_HOME/salmon/guest-fixtures)"))
                <*> many (strOption (long "target" <> metavar "NAME" <> Opt.help "a cabal executable to build (repeatable; default: every guest fixture)"))
                <*> switch (long "static" <> Opt.help "link statically against musl, in an Alpine container, instead of against the guests' glibc")

data Spec = Build
    { specSource :: FilePath
    , specOut :: FilePath
    , specTargets :: [Text]
    , specStatic :: Maybe Bool
    -- ^ absent (and so a directive from before the flavour existed) is the Debian build
    }
    deriving (Eq, Show, Generic)

instance FromJSON Spec

-- | An absent 'specStatic' is left out, so a Debian directive is what it was.
instance ToJSON Spec where
    toJSON = genericToJSON defaultOptions{omitNothingFields = True}
    toEncoding = genericToEncoding defaultOptions{omitNothingFields = True}

configure :: Configure IO Seed Spec
configure = Configure $ \seed -> do
    src <- makeAbsolute (maybe "." id seed.seedSource)
    isCheckout <- doesFileExist (src </> "cabal.project")
    if isCheckout then pure () else fail (src <> " has no cabal.project: pass --source, the repository checkout")
    out <- makeAbsolute =<< maybe GF.defaultOutputRoot pure seed.seedOut
    let targets = if null seed.seedTargets then GF.defaultTargets else seed.seedTargets
    pure Build{specSource = src, specOut = out, specTargets = targets, specStatic = if seed.seedStatic then Just True else Nothing}

specBuild :: Spec -> GF.GuestBuild
specBuild spec =
    GF.GuestBuild
        { GF.gbSource = spec.specSource
        , GF.gbOutputRoot = spec.specOut
        , GF.gbTargets = spec.specTargets
        , GF.gbFlavour = if spec.specStatic == Just True then GF.MuslStatic else GF.DebianTrixie
        }

program :: Track' Spec
program = packagesKeptTrack $ Track $ \spec -> GF.buildGuestFixtures reportPrint Debian.podman (specBuild spec)
