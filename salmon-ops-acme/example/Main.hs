{-# LANGUAGE DeriveGeneric #-}

{- | The smallest salmon binary whose @run serve@ gets its own certificate. A
seed is one text file to keep:

> salmon-acme-example run serve --http-tcp 0.0.0.0:443 --token-file token \
>   --acme-domain salmon.example.org --acme-directory letsencrypt-staging \
>   --acme-state-dir /var/lib/salmon-acme --acme-http 0.0.0.0:80
> up --file /tmp/play.txt --text hello
-}
module Main (main) where

import Data.Aeson (FromJSON, ToJSON)
import Data.Text (Text)
import GHC.Generics (Generic)
import Options.Applicative (fullDesc, info, long, metavar, strOption)
import Options.Generic (ParseRecord (..))

import Salmon.Actions.Serve (reportText)
import Salmon.Actions.Serve.Acme (withAcme)
import qualified Salmon.Builtin.CommandLine as CLI
import qualified Salmon.Builtin.Nodes.Filesystem as FS
import Salmon.Op.Configure (Configure (..))
import Salmon.Op.Track (Track (..))
import qualified Salmon.Reporter.UpDownText as UpDownText

data Kept = Kept {keptFile :: FilePath, keptText :: Text}
    deriving (Eq, Show, Generic)

instance FromJSON Kept
instance ToJSON Kept

instance ParseRecord Kept where
    parseRecord = Kept <$> strOption (long "file" <> metavar "FILE") <*> strOption (long "text" <> metavar "TEXT")

main :: IO ()
main = do
    cmd <- CLI.parseCommandLine (info parseRecord fullDesc)
    CLI.execCommandOrSeedHooked
        (withAcme CLI.defaultServeHooks)
        reportText
        UpDownText.reportText
        []
        (Configure pure :: Configure IO Kept Kept)
        (Track (\k -> FS.filecontents (FS.FileContents k.keptFile k.keptText)))
        cmd
