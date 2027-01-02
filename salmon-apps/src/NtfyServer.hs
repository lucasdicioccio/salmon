{-# LANGUAGE OverloadedStrings #-}

{- | "SreBox.NtfyServer" as a binary: an ntfy server on the machine this runs on.

> t=salmon-ntfy
> $t config --file ntfy.json > ntfy.directive    # anywhere
> $t run tree < ntfy.directive                   # unprivileged: what it will do
> sudo $t run up < ntfy.directive                # on the server
-}
module NtfyServer (
    main,
    Seed (..),
    configure,
    program,
) where

import qualified Data.Aeson as Aeson
import qualified Data.Text as Text
import Options.Applicative
import Options.Generic (ParseRecord (..))

import qualified Salmon.Builtin.CommandLine as CLI
import Salmon.Builtin.Extension (Track')
import Salmon.Op.Configure (Configure (..))
import Salmon.Op.Track (Track (..))
import Salmon.Reporter (reportPrint)
import SreBox.NtfyServer

main :: IO ()
main = do
    cmd <- CLI.parseCommandLine (info parseRecord (fullDesc <> header "salmon-ntfy" <> progDesc "An ntfy server on this machine, in a rootless container, for one reader and one writer (run up as root)"))
    CLI.execCommandOrSeed reportPrint configure program cmd

newtype Seed = Seed FilePath
    deriving (Eq, Show)

instance ParseRecord Seed where
    parseRecord = (Seed <$> strOption (long "file" <> metavar "PATH" <> help "the declaration (JSON)")) <**> helper

configure :: Configure IO Seed Directive
configure = Configure $ \(Seed path) -> do
    n <- either (\why -> fail (path <> ": " <> why)) pure =<< Aeson.eitherDecodeFileStrict path
    case ntfyProblems n of
        [] -> pure (OnMachine n)
        ps -> fail (Text.unpack (Text.intercalate "; " ps))

program :: Track' Directive
program = Track (directiveOp reportPrint)
