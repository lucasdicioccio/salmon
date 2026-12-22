{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

{- | A salmon binary whose only job is "Salmon.Builtin.Nodes.Self"'s
upload-and-call: it copies itself over rsync into a directory of an ssh
login, then runs itself there under @sudo@ with a directive that writes one
file. "Test.SelfUploadSpec" (salmon-ops-recipes, Layer 2) drives it against
a throwaway sshd, from a control container, so that the upload path every
recipe shares (@Self.uploadAndCallSelfAsSudoWith@) runs against a real
fresh login.

> salmon-ops-self-upload-fixture config push --host H --user U --identity KEY --known-hosts FILE \
>     --remote-dir tmp --marker /var/tmp/salmon-self-upload | salmon-ops-self-upload-fixture run up

@config bootstrap@ takes the same options and goes through
"Salmon.Builtin.Nodes.Bootstrap" instead (@Test.BootstrapSpec@), as the
login: the binary for the target's platform, out of @--manifest FILE@ (of
@--commit C@) or this very one; @--prune@ then removes the superseded ones.

The directive's other half, @mark@, is what the remote side runs: one
'FS.filecontents' node writing the marker.
-}
module Main (main) where

import Data.Aeson (FromJSON, ToJSON)
import Data.Text (Text)
import GHC.Generics (Generic)
import Options.Applicative (fullDesc, header, hsubparser, info, long, metavar, progDesc, strOption, value, command, (<**>), helper)
import qualified Options.Applicative as Opt
import Options.Applicative (optional, switch)
import Options.Generic (ParseRecord (..))

import qualified Salmon.Builtin.CommandLine as CLI
import Salmon.Builtin.Extension (Track')
import qualified Salmon.Builtin.Nodes.Bootstrap as Bootstrap
import qualified Salmon.Builtin.Nodes.Filesystem as FS
import qualified Salmon.Builtin.Nodes.Self as Self
import qualified Salmon.Builtin.Nodes.Ssh as Ssh
import Salmon.Op.Configure (Configure (..))
import Salmon.Op.OpGraph (inject)
import Salmon.Op.Track (Track (..), trackedGraph)
import Salmon.Reporter (reportPrint)

data Seed = SeedPush
    { seedHost :: Text
    , seedUser :: Text
    , seedIdentity :: FilePath
    , seedKnownHosts :: FilePath
    , seedRemoteDir :: FilePath
    , seedMarker :: FilePath
    , seedBootstrap :: Maybe (Maybe FilePath, Maybe Text, Bool)
    -- ^ through the bootstrap node: manifest, its commit, prune
    }
    deriving (Show)

instance ParseRecord Seed where
    parseRecord =
        hsubparser
        ( command "push" (info (push (pure Nothing)) (progDesc "upload this binary and run it under sudo, writing the marker"))
            <> command "bootstrap" (info (push bootstrap) (progDesc "the same through the bootstrap node, as the login"))
        )
        <**> helper
      where
        bootstrap =
            fmap Just $
                (,,)
                    <$> optional (strOption (long "manifest" <> metavar "FILE" <> Opt.help "one binary per platform; without it, this one for targets like this machine"))
                    <*> optional (strOption (long "commit" <> metavar "C" <> Opt.help "refuse a manifest of another commit"))
                    <*> switch (long "prune" <> Opt.help "then remove the superseded binaries")
        push more =
            SeedPush
                <$> strOption (long "host" <> metavar "HOST")
                <*> strOption (long "user" <> metavar "USER")
                <*> strOption (long "identity" <> metavar "KEY" <> Opt.help "the private key ssh offers")
                <*> strOption (long "known-hosts" <> metavar "FILE" <> Opt.help "the known-hosts file pinning the host's key")
                <*> strOption (long "remote-dir" <> metavar "DIR" <> value "tmp" <> Opt.help "where the binary goes, relative to the login's home")
                <*> strOption (long "marker" <> metavar "PATH" <> Opt.help "the file the remote run writes, as root")
                <*> more

data Push = Push
    { push_host :: Text
    , push_user :: Text
    , push_identity :: FilePath
    , push_known_hosts :: FilePath
    , push_remote_dir :: FilePath
    , push_marker :: FilePath
    , push_self :: Self.SelfPath
    }
    deriving (Eq, Show, Generic)
instance ToJSON Push
instance FromJSON Push

data Directive
    = DirPush Push
    | DirBootstrap Push Bootstrap.Binaries Bool
    | DirMark FilePath
    deriving (Eq, Show, Generic)
instance ToJSON Directive
instance FromJSON Directive

configure :: Configure IO Seed Directive
configure = Configure $ \s -> do
    self <- Self.readSelfPath_linux
    let p = Push s.seedHost s.seedUser s.seedIdentity s.seedKnownHosts s.seedRemoteDir s.seedMarker self
    pure $ case s.seedBootstrap of
        Nothing -> DirPush p
        Just (Nothing, _, prune) -> DirBootstrap p (Bootstrap.ThisPlatformOnly self) prune
        Just (Just manifest, commit, prune) -> DirBootstrap p (Bootstrap.FromManifest manifest commit) prune

program :: Track' Directive
program = Track $ \case
    DirPush p ->
        trackedGraph $
            Self.uploadAndCallSelfAsSudoWith
                (opts p)
                reportPrint
                reportPrint
                p.push_remote_dir
                (Self.Remote p.push_user p.push_host)
                p.push_self
                Ssh.preExistingRemoteMachine
                program
                CLI.Up
                (DirMark p.push_marker)
    DirBootstrap p binaries prune ->
        let b = Bootstrap.Bootstrap "salmon-boot" p.push_remote_dir (Self.Remote p.push_user p.push_host) binaries Nothing
            called =
                trackedGraph $
                    Bootstrap.bootstrapAndCallSelfOpts
                        Self.defaultCallOpts{Self.callClient = opts p}
                        reportPrint
                        reportPrint
                        b
                        Ssh.preExistingRemoteMachine
                        program
                        CLI.Up
                        (DirMark p.push_marker)
         in if prune then Bootstrap.removeOldBinaries (opts p) reportPrint b `inject` called else called
    DirMark path -> FS.filecontents (FS.FileContents path ("salmon-self-upload-fixture\n" :: Text))
  where
    opts :: Push -> Ssh.ClientOpts
    opts p = Ssh.noClientOpts{Ssh.optIdentity = Just p.push_identity, Ssh.optKnownHosts = Just p.push_known_hosts, Ssh.optExtra = [("BatchMode", "yes")]}

main :: IO ()
main = do
    cmd <- CLI.parseCommandLine (info parseRecord (fullDesc <> header "salmon-ops-self-upload-fixture"))
    CLI.execCommandOrSeed reportPrint configure program cmd
