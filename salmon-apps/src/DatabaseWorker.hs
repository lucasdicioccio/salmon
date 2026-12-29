{- | "SreBox.DatabaseService" as a binary: the program that opens and closes
the databases of @specs\/database-service.md@. It listens to nobody.

> w="salmon-database-worker --catalogue /etc/salmon-database/catalogue.json"
> $w config --entry small-postgres --id k3v9x2m4 --login 1 | $w run up
> $w config --entry small-postgres --id k3v9x2m4 --closed  | $w run up
> $w run serve --follow /var/lib/salmon-database/requests --label databases

The directive is one request and nothing else. What the program can do is in the
catalogue, whose path is an option of the program itself: neither a directive
nor the words of a seed can name a file. "resources\/database-service.md" is
the operator's guide.
-}
module DatabaseWorker (
    main,
    Invocation (..),
    Seed (..),
    configure,
    defaultCatalogue,
) where

import qualified Data.Aeson as Aeson
import qualified Data.Text as Text
import Options.Applicative
import Options.Generic (ParseRecord (..))

import qualified Salmon.Builtin.CommandLine as CLI
import Salmon.Builtin.Extension (Track', ignoreTrack)
import Salmon.Op.Configure (Configure (..))
import Salmon.Op.Track (Track (..))
import Salmon.Reporter (reportPrint)
import SreBox.DatabaseService

main :: IO ()
main = do
    Invocation path cmd <- CLI.parseCommandLine (info parseRecord (fullDesc <> header "salmon-database-worker" <> progDesc "Opens and closes the databases that a catalogue allows, one request at a time (not as root)"))
    -- a request is made without the catalogue, on any machine
    program <- case cmd of
        CLI.Config _ -> pure ignoreTrack
        _ -> requests <$> readCatalogue path
    CLI.execCommandOrSeed reportPrint configure program cmd

requests :: Catalogue -> Track' Request
requests c = Track (requestOp reportPrint ignoreTrack c)

readCatalogue :: FilePath -> IO Catalogue
readCatalogue path = either (\why -> fail (path <> ": " <> why)) pure =<< Aeson.eitherDecodeFileStrict path

defaultCatalogue :: FilePath
defaultCatalogue = "/etc/salmon-database/catalogue.json"

-- | @[--catalogue FILE]@, then what every salmon binary has.
data Invocation = Invocation FilePath (CLI.Command Seed)
    deriving (Eq, Show)

instance ParseRecord Invocation where
    parseRecord =
        Invocation
            <$> strOption (long "catalogue" <> metavar "FILE" <> value defaultCatalogue <> showDefault <> help "what the operator allows, and where the server is (JSON)")
            <*> parseRecord

newtype Seed = Seed Request
    deriving (Eq, Show)

instance ParseRecord Seed where
    parseRecord = (Seed <$> request) <**> helper
      where
        request =
            Request
                <$> option (checked mkEntryName) (long "entry" <> metavar "NAME" <> help "an entry of the catalogue")
                <*> option (checked mkDatabaseId) (long "id" <> metavar "ID" <> help "8 to 32 of a-z and 0-9")
                <*> (OpenWith <$> option (checked number) (long "login" <> metavar "N" <> help "open, with this login; its verifier is the file ID.N") <|> flag' Closed (long "closed" <> help "no login opens it; its data is kept"))
        checked f = eitherReader (either (Left . Text.unpack) Right . f . Text.pack)
        number t = case reads (Text.unpack t) of
            [(n, "")] | Text.all (\c -> c >= '0' && c <= '9') t, Text.length t <= 6 -> mkLoginNumber n
            _ -> Left "the login is not a whole number from 1 to 999999"

configure :: Configure IO Seed Request
configure = Configure (\(Seed q) -> pure q)
