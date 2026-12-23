{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}

{- | @salmon-init-locally@: the salmon setup of a machine
("SreBox.Initialize"), this one or, with @--remote USER\@HOST@, another
reached over ssh ("SreBox.RemoteBootstrap").

Either way the directive is computed here, so the files it needs are read
here; a remote machine is handed the directive a local run would have.

@bootstrap@ is @config@ and @run up@ in one command, with reports for a person.
-}
module Initializer (
    main,
    Command (..),
    Seed (..),
    RemoteSeed (..),
    Spec (..),
    configure,
    program,
    binaryName,
) where

import Data.Aeson (FromJSON (..), ToJSON (..), object, withObject, (.:?), (.=))
import Data.Functor.Identity (runIdentity)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.IO as Text
import GHC.Generics (Generic)
import Options.Applicative (Parser, ReadM, command, eitherReader, fullDesc, header, helper, info, long, many, metavar, option, optional, progDesc, strOption, subparser, (<**>), (<|>))
import qualified Options.Applicative
import Options.Generic (ParseRecord (..))
import System.Directory (makeAbsolute)
import System.Exit (exitFailure)
import System.IO (BufferMode (..), hSetBuffering, stdout)

import qualified Salmon.Actions.UpDown as UpDown
import qualified Salmon.Builtin.CommandLine as CLI
import Salmon.Builtin.Extension (Extension (..), Track')
import qualified Salmon.Builtin.NodeLog as NodeLog
import qualified Salmon.Builtin.Nodes.Bootstrap as Bootstrap
import Salmon.Builtin.Nodes.Debian.Package (packagesKeptTrack)
import qualified Salmon.Builtin.Nodes.Self as Self
import Salmon.Op.Configure (Configure (..))
import Salmon.Op.Track (Track (..), run)
import Salmon.Reporter (Reporter, ReporterM (..), reportPrint, silent)
import Salmon.Reporter.Tagged (reportNodeLogText)
import Salmon.Reporter.UpDownText (renderReport)

import qualified SreBox.Initialize as Initialize
import qualified SreBox.RemoteBootstrap as Remote

main :: IO ()
main = do
    let desc = fullDesc <> progDesc "Runs the salmon setup (sudoers, salmon user/group, an authorized key) on this machine or, over ssh, on another" <> header "for Salmon"
    let opts = info parseRecord desc
    cmd <- CLI.parseCommandLine opts
    case cmd of
        Usual usual -> CLI.execCommandOrSeed reportPrint configure (if asksJson usual then programWith silent silent else program) usual
        BootstrapNow seed -> bootstrapNow seed

data Command
    = -- | what every salmon binary has
      Usual (CLI.Command Seed)
    | BootstrapNow Seed

instance ParseRecord Command where
    parseRecord = (usual <|> now) <**> helper
      where
        usual = Usual <$> parseRecord
        now =
            subparser $
                command "bootstrap" (info (BootstrapNow <$> parseRecord) (progDesc "Does it: config and run up in one command. Exits 0 when all of it worked."))

{- | Under @--json@ standard output is the reports and nothing else: a
command that fails is quoted in its node's report anyway. It is also what a
remote run is read through.
-}
asksJson :: CLI.Command Seed -> Bool
asksJson cmd = case cmd of
    CLI.Run (CLI.RunUp _ _ CLI.ReportJson _ _ _ _) -> True
    CLI.Run (CLI.RunDown CLI.ReportJson) -> True
    _ -> False

bootstrapNow :: Seed -> IO ()
bootstrapNow seed = do
    hSetBuffering stdout LineBuffering
    spec <- gen configure seed
    ok <-
        NodeLog.withSink (reportNodeLogText stdout) $
            UpDown.upTree lines' (pure . runIdentity) (run (programWith silent progress) spec)
    Text.putStrLn (if ok then "bootstrap: done" else "bootstrap: FAILED, see the lines marked failed above")
    if ok then pure () else exitFailure
  where
    -- a failed remote call quotes all the target said, which was told already
    lines' = ReporterM $ Text.putStrLn . shortened . renderReport
    shortened t = if Text.length t > 600 then Text.take 600 t <> " ..." else t
    progress = ReporterM $ maybe (pure ()) Text.putStrLn . Remote.describeReport

-------------------------------------------------------------------------------

data Seed = Seed
    { authorizedKeyFile :: Maybe FilePath
    , remoteSeed :: Maybe RemoteSeed
    }
    deriving (Eq, Show, Generic)

data RemoteSeed = RemoteSeed
    { remoteLogin :: (Text, Text)
    , remoteIdentity :: Maybe FilePath
    , remoteKnownHosts :: Maybe FilePath
    , remoteSshOptions :: [(Text, Text)]
    , remoteBinaries :: Maybe FilePath
    }
    deriving (Eq, Show, Generic)

instance FromJSON Seed
instance ToJSON Seed
instance FromJSON RemoteSeed
instance ToJSON RemoteSeed

instance ParseRecord Seed where
    parseRecord =
        build <**> helper
      where
        build =
            Seed
                <$> optional
                    ( strOption
                        ( long "authorized-key-file"
                            <> Options.Applicative.help "path to an SSH public key to authorize for the salmon user"
                        )
                    )
                <*> optional remoteP

remoteP :: Parser RemoteSeed
remoteP =
    RemoteSeed
        <$> option (reading Remote.parseLogin) (long "remote" <> metavar "USER@HOST" <> Options.Applicative.help "set up this machine instead, over ssh, as a login with passwordless sudo")
        <*> optional (strOption (long "identity" <> metavar "FILE" <> Options.Applicative.help "with --remote: the private key to log in with (default: what ssh would use)"))
        <*> optional (strOption (long "known-hosts" <> metavar "FILE" <> Options.Applicative.help "with --remote: a known-hosts file of its own; a host not in it yet is accepted and added"))
        <*> many (option (reading Remote.parseSshOption) (long "ssh-option" <> metavar "KEY=VALUE" <> Options.Applicative.help "with --remote: an ssh_config option, e.g. Port=2222 (repeatable)"))
        <*> optional (strOption (long "binaries" <> metavar "MANIFEST" <> Options.Applicative.help "with --remote: a JSON file naming this binary's builds per architecture (default: send this very binary, to a machine of this one's architecture)"))

reading :: (Text -> Either Text a) -> ReadM a
reading parse = eitherReader (either (Left . Text.unpack) Right . parse . Text.pack)

-------------------------------------------------------------------------------

data Spec = Spec
    { authorizedKey :: Maybe Text
    , remote :: Maybe Remote.Destination
    -- ^ 'Nothing' is this machine
    }
    deriving (Eq, Show, Generic)

instance FromJSON Spec where
    parseJSON = withObject "Spec" $ \o -> Spec <$> o .:? "authorizedKey" <*> o .:? "remote"

-- | A local directive is what it was before there were remote ones.
instance ToJSON Spec where
    toJSON spec = object (["authorizedKey" .= spec.authorizedKey] <> ["remote" .= d | Just d <- [spec.remote]])

-- | What the binary is called on a remote machine.
binaryName :: Text
binaryName = "salmon-init-locally"

program :: Track' Spec
program = programWith reportPrint reportPrint

-- | With what the local setup's commands, and the remote steps, report to.
programWith :: (forall a. (Show a) => Reporter a) -> Reporter Remote.Report -> Track' Spec
programWith r rRemote = packagesKeptTrack self
  where
    self = Track $ \spec -> case spec.remote of
        Nothing -> Initialize.initialize r spec.authorizedKey
        Just d -> Remote.runThere rRemote binaryName d self spec{remote = Nothing}

configure :: Configure IO Seed Spec
configure = Configure $ \seed -> do
    mbKey <- traverse readKeyFile seed.authorizedKeyFile
    Spec mbKey <$> traverse place seed.remoteSeed
  where
    readKeyFile :: FilePath -> IO Text
    readKeyFile path =
        either (\why -> fail (path <> ": " <> Text.unpack why)) pure . Initialize.publicKeyLine =<< Text.readFile path

    place :: RemoteSeed -> IO Remote.Destination
    place seed = do
        identity <- traverse makeAbsolute seed.remoteIdentity
        knownHosts <- traverse makeAbsolute seed.remoteKnownHosts
        binaries <- case seed.remoteBinaries of
            Just manifest -> (`Bootstrap.FromManifest` Nothing) <$> makeAbsolute manifest
            Nothing -> Bootstrap.ThisPlatformOnly <$> Self.readSelfPath_linux
        pure
            (Remote.destination seed.remoteLogin binaries)
                { Remote.dest_identity = identity
                , Remote.dest_known_hosts = knownHosts
                , Remote.dest_ssh_options = seed.remoteSshOptions
                }
