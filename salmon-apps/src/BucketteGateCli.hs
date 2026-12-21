{-# LANGUAGE OverloadedStrings #-}

{- | @salmon-buckette-gate@: the @salmon-budget-gate/0@ program of
"SreBox.Gcp.TrainingRun", answered by a Buckette bucket
("SreBox.Gcp.BucketteGate" says how). A training run declares it as its
gate:

> "gate": {"program": "/usr/local/bin/salmon-buckette-gate",
>          "args": ["--base-url", "https://buckette.example", "--bucket", "BUCKET",
>                   "--key-file", "/etc/salmon/buckette.key", "--dimension", "money"]}

The key file's path is in the run's declaration and argv; its bytes are not:
they are read when the gate runs.

__Layer 0 only__: not run against a Buckette instance.
-}
module BucketteGateCli (main, configParser) where

import qualified Data.Text as Text
import Options.Applicative
import System.Exit (exitWith)

import SreBox.Gcp.BucketteGate (Config (..), runGate)

main :: IO ()
main = do
    cfg <-
        execParser
            ( info
                (configParser <**> helper)
                ( fullDesc
                    <> progDesc "Answers a salmon training run's budget gate (salmon-budget-gate/0, a JSON request on stdin) from a Buckette bucket: exit 0 yes, 1 no, 2 undetermined"
                    <> header "salmon-buckette-gate"
                )
            )
    runGate cfg >>= exitWith

configParser :: Parser Config
configParser =
    Config
        <$> (Text.dropWhileEnd (== '/') . Text.pack <$> strOption (long "base-url" <> metavar "URL" <> help "Buckette's base URL"))
        <*> (Text.pack <$> strOption (long "bucket" <> metavar "ID" <> help "the bucket holding the run's money"))
        <*> strOption (long "key-file" <> metavar "PATH" <> help "a file holding a key that may read, reserve, refresh and commit on the bucket (read when the gate runs, never printed)")
        <*> (Text.pack <$> strOption (long "dimension" <> metavar "NAME" <> value "money" <> showDefault <> help "the bucket's dimension counting the run's minor currency units"))
        <*> optional (Text.pack <$> strOption (long "class" <> metavar "NAME" <> help "the consume class the hold is made as"))
        <*> option auto (long "hold-margin-seconds" <> metavar "N" <> value 3600 <> showDefault <> help "how long past the run's maximum a hold lasts")
