{-# LANGUAGE OverloadedStrings #-}

{- | "SreBox.LlmServer" as a binary: a language model on the machine this runs on.

> t=salmon-llm
> $t config --file llm.json > llm.directive     # anywhere: the key is a path
> $t run tree < llm.directive                   # unprivileged: what it will do
> sudo $t run up < llm.directive                # on the server

"resources\/salmon-apps.md" goes through it, and through agents-exe on top.
-}
module LlmServer (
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
import SreBox.LlmServer

main :: IO ()
main = do
    cmd <- CLI.parseCommandLine (info parseRecord (fullDesc <> header "salmon-llm" <> progDesc "A language model for chat and tool calls on this machine, llama.cpp behind an OpenAI-style endpoint (run up as root)"))
    CLI.execCommandOrSeed reportPrint configure program cmd

newtype Seed = Seed FilePath
    deriving (Eq, Show)

instance ParseRecord Seed where
    parseRecord = (Seed <$> strOption (long "file" <> metavar "PATH" <> help "the declaration (JSON): the model and its digest, memory, threads, context, the key's file")) <**> helper

configure :: Configure IO Seed Llm
configure = Configure $ \(Seed path) -> do
    l <- either (\why -> fail (path <> ": " <> why)) pure =<< Aeson.eitherDecodeFileStrict path
    case llmProblems l of
        [] -> pure l
        ps -> fail (Text.unpack (Text.intercalate "; " ps))

program :: Track' Llm
program = Track (llmOp reportPrint)
