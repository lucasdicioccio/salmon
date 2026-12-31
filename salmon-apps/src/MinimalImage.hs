{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Builds a machine image that holds a kernel, @salmon-init@, a supervisor
and one stateless job ("SreBox.MinimalImage"), and the small disk that gives a
machine its address and secrets. Unprivileged: rootless podman, no sudo.

> t=$(cabal list-bin salmon-minimal-image)
> $t config image --out DIR | $t run up                       # the stand-in job; from the checkout, or --source DIR
> $t config image --out DIR --declaration job.json | $t run up
> $t config image --out DIR --supervisor salmon-machine | $t run up      # the same, with salmon as the supervisor
> $t config machine --disk one.img --address 10.0.2.15/24 --gateway 10.0.2.2 --secret token=./token | $t run up
> $t config general --out DIR --supervisor salmon-machine | $t run up     # no program in it: what it runs is declared
> $t config publish --registry DIR --label web --key FILE --program p.json | $t run up
> $t config plain --out DIR --name hello --conf init.conf --program /sbin/hello=./hello | $t run up   # PID 1 and a program, no limits
> $t config programs --out DIR | $t run up                    # only the static programs, salmon-init among them

The guide is @resources\/minimal-image.md@.
-}
module MinimalImage (
    main,
    Seed (..),
    FollowSeed (..),
    Spec (..),
    configure,
    program,
) where

import Control.Monad (forM, unless)
import Data.Aeson (FromJSON, ToJSON, eitherDecodeFileStrict, eitherDecodeStrict)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Text.IO as Text
import Data.Time (defaultTimeLocale, formatTime, getCurrentTime)
import GHC.Generics (Generic)
import Options.Applicative (command, fullDesc, header, helper, info, long, many, metavar, optional, progDesc, some, strOption, subparser, (<**>))
import qualified Options.Applicative as Opt
import Options.Generic (ParseRecord (..))
import System.Directory (doesFileExist, makeAbsolute)
import System.FilePath ((</>))

import qualified Salmon.Actions.Follow.Signature as Signature
import Salmon.Actions.UpDown (CheckResult (..))
import qualified Salmon.Builtin.CommandLine as CLI
import Salmon.Builtin.Extension
import qualified Salmon.Builtin.Nodes.Debian.OS as Debian
import Salmon.Builtin.Nodes.Debian.Package (packagesKeptTrack)
import Salmon.Op.Configure (Configure (..))
import Salmon.Op.Ref (mkRef)
import Salmon.Op.Track (Track (..))
import Salmon.Reporter (reportPrint)
import SreBox.MinimalImage (Build (..), Declaration, Flavour (Serving), Following (..), ImageFile (..), Machine (..), PlainImage (..), Supervisor (RunBySalmon), decl_files, generalImage, image, imageWith, machineDisk, machineProblems, plainImage, plainProblems, problems, programs, standIn)
import SreBox.SmallMachine.Publish (Publication, Source (..), SourceFile (..), publication, publish)
import SreBox.SmallMachine.Store (formatStore, openStore)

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
        , seedSupervisor :: Maybe FilePath
        }
    | -- | PID 1, its configuration and programs, with no supervisor of ours
      SeedPlain
        { seedSource :: Maybe FilePath
        , seedOut :: FilePath
        , seedName :: Text
        , seedConf :: FilePath
        , seedProgramFiles :: [Text]
        , seedDataFiles :: [Text]
        }
    | SeedPrograms
        { seedSource :: Maybe FilePath
        , seedOut :: FilePath
        }
    | SeedMachine
        { seedDisk :: FilePath
        , seedAddress :: Text
        , seedGateway :: Maybe Text
        , seedSecrets :: [Text]
        , seedNameservers :: [Text]
        , seedFollow :: Maybe FollowSeed
        }
    | -- | the image of a machine that is told what to run
      SeedGeneral
        { seedSource :: Maybe FilePath
        , seedOut :: FilePath
        , seedMachineProgram :: FilePath
        }
    | -- | an empty store, and its size
      SeedStore FilePath Int
    | SeedPublish
        { seedRegistry :: FilePath
        , seedLabel :: Text
        , seedKey :: FilePath
        , seedId :: Maybe Text
        , seedPublished :: [FilePath]
        }

data FollowSeed = FollowSeed
    { fseedRegistry :: Text
    , fseedLabel :: Text
    , fseedKeys :: [FilePath]
    , fseedSink :: Maybe Text
    , fseedName :: Text
    , fseedEvery :: Int
    , fseedSpaceMb :: Int
    }

instance ParseRecord Seed where
    parseRecord = combo <**> helper
      where
        combo =
            subparser $
                command "image" (info (img <**> helper) (progDesc "the image of a job: image.raw and manifest.json under OUT/images/NAME"))
                    <> command "plain" (info (plain <**> helper) (progDesc "an image of salmon-init, a configuration for it and programs, and nothing else: they run as root, without limits; under OUT/images/NAME-plain"))
                    <> command "machine" (info (machine <**> helper) (progDesc "the disk that gives one machine its address and its secrets"))
                    <> command "programs" (info (progs <**> helper) (progDesc "only the static programs of an image: OUT/programs/salmon-init and the others"))
                    <> command "general" (info (general <**> helper) (progDesc "the image of a machine that runs what a signed declaration names: OUT/general/image.raw"))
                    <> command "store" (info (store <**> helper) (progDesc "an empty disk on which such a machine keeps its programs over a restart"))
                    <> command "publish" (info (publishing <**> helper) (progDesc "puts programs and their signed declaration into a directory to be served as the registry"))
        img =
            SeedImage
                <$> source
                <*> out
                <*> optional (strOption (long "declaration" <> metavar "FILE" <> Opt.help "the image's declaration, as JSON (default: the stand-in job)"))
                <*> optional (strOption (long "supervisor" <> metavar "FILE" <> Opt.help "a machine that salmon runs: a static salmon-machine (default: the small supervisor)"))
        plain =
            SeedPlain
                <$> source
                <*> out
                <*> strOption (long "name" <> metavar "NAME" <> Opt.help "what the image is called")
                <*> strOption (long "conf" <> metavar "FILE" <> Opt.help "its /etc/salmon-init.conf; [slot.supervisor] names what is started")
                <*> some (strOption (long "program" <> metavar "PATH=FILE" <> Opt.help "a static program, and where it is in the image (repeatable)"))
                <*> many (strOption (long "file" <> metavar "PATH=FILE" <> Opt.help "another file, and where it is in the image (repeatable); no secret"))
        progs = SeedPrograms <$> source <*> out
        source = optional (strOption (long "source" <> metavar "DIR" <> Opt.help "the repository checkout (default: the current directory)"))
        out = strOption (long "out" <> metavar "DIR" <> Opt.help "where everything is built")
        machine =
            SeedMachine
                <$> strOption (long "disk" <> metavar "FILE" <> Opt.help "the disk to write; it holds the secrets")
                <*> strOption (long "address" <> metavar "A.B.C.D/N" <> Opt.help "the machine's address")
                <*> optional (strOption (long "gateway" <> metavar "A.B.C.D" <> Opt.help "where other networks are reached"))
                <*> many (strOption (long "secret" <> metavar "NAME=FILE" <> Opt.help "a file the job finds at /secrets/NAME (repeatable); read at run up, and in no directive"))
                <*> many (strOption (long "nameserver" <> metavar "A.B.C.D" <> Opt.help "whom to ask for names (up to three); only for a machine that salmon runs"))
                <*> optional follow
        follow =
            FollowSeed
                <$> strOption (long "follow" <> metavar "URL" <> Opt.help "for a general machine: the registry of its declaration, http://A.B.C.D[:PORT][/PATH]")
                <*> strOption (long "label" <> metavar "L" <> Opt.help "which declaration it follows")
                <*> some (strOption (long "follow-key" <> metavar "FILE" <> Opt.help "a public key (salmon-fleet keygen writes FILE.pub) that may sign it (repeatable)"))
                <*> optional (strOption (long "status-sink" <> metavar "URL" <> Opt.help "where it posts its status, http://A.B.C.D[:PORT][/PATH]"))
                <*> strOption (long "name" <> metavar "NAME" <> Opt.value "machine" <> Opt.help "what it calls itself there (default: machine)")
                <*> Opt.option Opt.auto (long "every" <> metavar "SECONDS" <> Opt.value 10 <> Opt.help "how often it asks the registry, and posts (default: 10)")
                <*> Opt.option Opt.auto (long "space-mb" <> metavar "N" <> Opt.value 64 <> Opt.help "how large the programs may be together (default: 64)")
        general = SeedGeneral <$> source <*> out <*> strOption (long "supervisor" <> metavar "FILE" <> Opt.help "a static salmon-machine")
        store =
            SeedStore
                <$> strOption (long "disk" <> metavar "FILE" <> Opt.help "the disk to make; one that is there is left as it is")
                <*> Opt.option Opt.auto (long "size-mb" <> metavar "N" <> Opt.value 256 <> Opt.help "its size (default: 256)")
        publishing =
            SeedPublish
                <$> strOption (long "registry" <> metavar "DIR" <> Opt.help "the directory an HTTP server serves")
                <*> strOption (long "label" <> metavar "L")
                <*> strOption (long "key" <> metavar "FILE" <> Opt.help "the private key to sign with (salmon-fleet keygen); read at run up")
                <*> optional (strOption (long "id" <> metavar "ID" <> Opt.help "what this declaration is called in the status (default: LABEL@TIME)"))
                <*> many (strOption (long "program" <> metavar "FILE" <> Opt.help "a program and how it runs, as JSON (repeatable: all that the machines are to run)"))

data Spec
    = Image Build Declaration
    | -- | the same, run by salmon ('RunBySalmon'), from this program
      ImageRunBySalmon Build Declaration FilePath
    | Plain Build PlainImage
    | MachineDisk FilePath Machine
    | Programs Build
    | General Build FilePath
    | StoreDisk FilePath Int
    | Publish Publication
    deriving (Eq, Show, Generic)

instance FromJSON Spec
instance ToJSON Spec

configure :: Configure IO Seed Spec
configure = Configure $ \seed -> case seed of
    SeedImage source out declaration supervisor -> do
        b <- checkout source out
        d <- maybe (pure (standIn b)) (\f -> either (fail . ((f <> ": ") <>)) pure =<< eitherDecodeFileStrict f) declaration
        files <- mapM (\f -> (\p -> f{file_from = p}) <$> makeAbsolute (file_from f)) (decl_files d)
        let d' = d{decl_files = files}
        refuse (problems d')
        maybe (pure (Image b d')) (fmap (ImageRunBySalmon b d') . makeAbsolute) supervisor
    SeedPlain source out name conf programFiles dataFiles -> do
        b <- checkout source out
        text <- Text.readFile conf
        files <- (<>) <$> mapM (placed True) programFiles <*> mapM (placed False) dataFiles
        let x = PlainImage name text files
        refuse (plainProblems x)
        pure (Plain b x)
    SeedPrograms source out -> Programs <$> checkout source out
    SeedMachine disk address gateway secrets nameservers following -> do
        named <- mapM secret secrets
        followed <- traverse follow following
        let m = Machine address gateway named nameservers followed
        refuse (machineProblems m)
        path <- makeAbsolute disk
        pure (MachineDisk path m)
    SeedGeneral source out machine -> General <$> checkout source out <*> makeAbsolute machine
    SeedStore disk size -> (\p -> StoreDisk p (size * 1024 * 1024)) <$> makeAbsolute disk
    SeedPublish registry label key ident files -> do
        now <- getCurrentTime
        sources <- forM files $ \f -> do
            s <- either (fail . ((f <> ": ") <>)) pure =<< eitherDecodeFileStrict f
            here <- forM (source_files s) (\x -> (\p -> x{source_from = p}) <$> makeAbsolute (source_from x))
            pure s{source_files = here}
        dir <- makeAbsolute registry
        keyFile <- makeAbsolute key
        made <- publication dir label keyFile (maybe (label <> "@" <> Text.pack (formatTime defaultTimeLocale "%Y%m%dT%H%M%SZ" now)) id ident) now sources
        either (\ps -> refuse ps >> fail "refused") (pure . Publish) made
  where
    checkout source out = do
        src <- makeAbsolute (maybe "." id source)
        isCheckout <- doesFileExist (src </> "rs" </> "salmon-minimal" </> "Cargo.toml")
        unless isCheckout $ fail (src <> " has no rs/salmon-minimal: pass --source, the repository checkout")
        Build src <$> makeAbsolute out
    follow f = do
        keys <- forM (fseedKeys f) $ \k -> do
            -- never a private one: it would be on every machine
            public <- either (fail . ((k <> ": ") <>) . Text.unpack) pure . Signature.parsePublicOnly =<< Text.readFile k
            either fail pure (eitherDecodeStrict (Text.encodeUtf8 (Signature.publicKeyText public)))
        pure (Following (fseedRegistry f) (fseedLabel f) keys (fseedSink f) (fseedName f) (fseedEvery f) (fseedSpaceMb f * 1024 * 1024))
    refuse ps = unless (null ps) $ fail (Text.unpack (Text.intercalate "; " ps))
    placed executable t = case Text.breakOn "=" t of
        (p, f) | Text.length f > 1 -> (\from -> ImageFile (Text.unpack p) from (Text.pack from) executable) <$> makeAbsolute (Text.unpack (Text.drop 1 f))
        _ -> fail "--program and --file take PATH=FILE"
    secret t = case Text.breakOn "=" t of
        (n, p) | Text.length p > 1 -> (,) n <$> makeAbsolute (Text.unpack (Text.drop 1 p))
        _ -> fail "--secret takes NAME=FILE"

program :: Track' Spec
program = packagesKeptTrack $ Track $ \spec -> case spec of
    Image b d -> image reportPrint Debian.podman Serving b d
    ImageRunBySalmon b d f -> imageWith (RunBySalmon f) reportPrint Debian.podman Serving b d
    Plain b x -> plainImage reportPrint Debian.podman b x
    MachineDisk path m -> machineDisk path m
    Programs b -> programs reportPrint Debian.podman b
    General b f -> generalImage f reportPrint Debian.podman Serving b
    StoreDisk path size -> storeDisk path size
    Publish p -> publish p

-- | Never made again once it is there, and never taken away: it has a
-- machine's memory in it.
storeDisk :: FilePath -> Int -> Op
storeDisk path size =
    op "machine-store" nodeps $ \actions ->
        actions
            { help = "an empty store for a general machine: " <> Text.pack path
            , notes = [Text.pack (show size) <> " bytes"]
            , ref = mkRef "machine-store" path
            , check = do
                there <- doesFileExist path
                if not there then pure (Failure "not there") else maybe (Failure "there is a file that is no store") (const Success) <$> openStore path
            , up = formatStore path size
            }
