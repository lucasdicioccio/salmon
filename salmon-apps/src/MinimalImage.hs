{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Builds a machine image that holds a kernel, @salmon-init@, a supervisor
and one stateless job ("SreBox.MinimalImage"), and the small disk that gives a
machine its address and secrets. Unprivileged: rootless podman, no sudo.

> t=$(cabal list-bin salmon-minimal-image)
> $t config image --out DIR | $t run up                       # the stand-in job; from the checkout, or --source DIR
> $t config image --out DIR --declaration job.json | $t run up
> $t config machine --disk one.img --address 10.0.2.15/24 --gateway 10.0.2.2 --secret token=./token | $t run up

The guide is @resources\/minimal-image.md@.
-}
module MinimalImage (
    main,
    Seed (..),
    Spec (..),
    configure,
    program,
) where

import Control.Monad (unless)
import Data.Aeson (FromJSON, ToJSON, eitherDecodeFileStrict)
import Data.Text (Text)
import qualified Data.Text as Text
import GHC.Generics (Generic)
import Options.Applicative (command, fullDesc, header, helper, info, long, many, metavar, optional, progDesc, strOption, subparser, (<**>))
import qualified Options.Applicative as Opt
import Options.Generic (ParseRecord (..))
import System.Directory (doesFileExist, makeAbsolute)
import System.FilePath ((</>))

import qualified Salmon.Builtin.CommandLine as CLI
import Salmon.Builtin.Extension
import qualified Salmon.Builtin.Nodes.Debian.OS as Debian
import Salmon.Builtin.Nodes.Debian.Package (packagesKeptTrack)
import Salmon.Op.Configure (Configure (..))
import Salmon.Op.Track (Track (..))
import Salmon.Reporter (reportPrint)
import SreBox.MinimalImage (Build (..), Declaration, Flavour (Serving), ImageFile (..), Machine (..), decl_files, image, machineDisk, machineProblems, problems, standIn)

main :: IO ()
main = do
    let desc =
            fullDesc
                <> progDesc "Builds machine images that hold a kernel, salmon-init, a supervisor and one stateless job (rootless podman)"
                <> header "salmon-minimal-image"
    cmd <- CLI.parseCommandLine (info parseRecord desc)
    CLI.execCommandOrSeed reportPrint configure program cmd

data Seed
    = SeedImage
        { seedSource :: Maybe FilePath
        , seedOut :: FilePath
        , seedDeclaration :: Maybe FilePath
        }
    | SeedMachine
        { seedDisk :: FilePath
        , seedAddress :: Text
        , seedGateway :: Maybe Text
        , seedSecrets :: [Text]
        }

instance ParseRecord Seed where
    parseRecord = combo <**> helper
      where
        combo =
            subparser $
                command "image" (info (img <**> helper) (progDesc "the image of a job: image.raw and manifest.json under OUT/images/NAME"))
                    <> command "machine" (info (machine <**> helper) (progDesc "the disk that gives one machine its address and its secrets"))
        img =
            SeedImage
                <$> optional (strOption (long "source" <> metavar "DIR" <> Opt.help "the repository checkout (default: the current directory)"))
                <*> strOption (long "out" <> metavar "DIR" <> Opt.help "where everything is built")
                <*> optional (strOption (long "declaration" <> metavar "FILE" <> Opt.help "the image's declaration, as JSON (default: the stand-in job)"))
        machine =
            SeedMachine
                <$> strOption (long "disk" <> metavar "FILE" <> Opt.help "the disk to write; it holds the secrets")
                <*> strOption (long "address" <> metavar "A.B.C.D/N" <> Opt.help "the machine's address")
                <*> optional (strOption (long "gateway" <> metavar "A.B.C.D" <> Opt.help "where other networks are reached"))
                <*> many (strOption (long "secret" <> metavar "NAME=FILE" <> Opt.help "a file the job finds at /secrets/NAME (repeatable); read at run up, and in no directive"))

data Spec
    = Image Build Declaration
    | MachineDisk FilePath Machine
    deriving (Eq, Show, Generic)

instance FromJSON Spec
instance ToJSON Spec

configure :: Configure IO Seed Spec
configure = Configure $ \seed -> case seed of
    SeedImage source out declaration -> do
        src <- makeAbsolute (maybe "." id source)
        isCheckout <- doesFileExist (src </> "rs" </> "salmon-minimal" </> "Cargo.toml")
        unless isCheckout $ fail (src <> " has no rs/salmon-minimal: pass --source, the repository checkout")
        b <- Build src <$> makeAbsolute out
        d <- maybe (pure (standIn b)) (\f -> either (fail . ((f <> ": ") <>)) pure =<< eitherDecodeFileStrict f) declaration
        files <- mapM (\f -> (\p -> f{file_from = p}) <$> makeAbsolute (file_from f)) (decl_files d)
        let d' = d{decl_files = files}
        refuse (problems d')
        pure (Image b d')
    SeedMachine disk address gateway secrets -> do
        named <- mapM secret secrets
        let m = Machine address gateway named
        refuse (machineProblems m)
        path <- makeAbsolute disk
        pure (MachineDisk path m)
  where
    refuse ps = unless (null ps) $ fail (Text.unpack (Text.intercalate "; " ps))
    secret t = case Text.breakOn "=" t of
        (n, p) | Text.length p > 1 -> (,) n <$> makeAbsolute (Text.unpack (Text.drop 1 p))
        _ -> fail "--secret takes NAME=FILE"

program :: Track' Spec
program = packagesKeptTrack $ Track $ \spec -> case spec of
    Image b d -> image reportPrint Debian.podman Serving b d
    MachineDisk path m -> machineDisk path m
