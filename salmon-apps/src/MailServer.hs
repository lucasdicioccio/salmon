{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}

{- | "SreBox.MailServer" as a binary: a mail server of one's own, for sending,
with an account for each program. One declaration, its parts applied where
they belong:

> t=salmon-mail-server
> $t config keys --file server.json | sudo $t run up          # on the server: its DKIM keys
> $t records --file server.json                               # there too: the DNS records, to paste
> $t config google-dns --file server.json > dns.json          # there too; run up where gcloud is
> $t config server --file server.json | sudo $t run up        # on the server
> $t config stack --file stack.json | sudo $t run up          # there: the server, a database and a program

Where a @server.json@ is asked for, a @stack.json@ ("SreBox.MailStack") will do.

@records --json@ is what @salmon-microdns-zone config zone --records@ takes.
The guides are "resources\/mail-server.md" and "resources\/mail-stack.md".
-}
module MailServer (
    main,
    Seed (..),
    Directive (..),
    configure,
    program,
) where

import Data.Aeson (FromJSON (..), ToJSON (..))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString.Lazy as LByteString
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Text.IO as Text
import GHC.Generics (Generic)
import Options.Applicative
import Options.Generic (ParseRecord (..))
import System.Environment (getArgs)

import qualified Salmon.Builtin.CommandLine as CLI
import Salmon.Builtin.Extension (Track')
import qualified Salmon.Builtin.Nodes.Gcp.Core as Core
import Salmon.Op.Configure (Configure (..))
import Salmon.Op.Track (Track (..))
import Salmon.Reporter (reportPrint)
import SreBox.MailSending.Dns (MailDns (..), dnsProblems, forPasting, googleOp, mailRecords)
import SreBox.MailServer
import SreBox.MailStack (Stack, mailStackOp, serverOf, stackProblems)

main :: IO ()
main = do
    args <- getArgs
    case args of
        "records" : _ -> do
            (path, asJson) <- CLI.parseCommandLine (info (hsubparser (command "records" (info recordsArgs (progDesc "prints the DNS records, to paste at any DNS host; on the server, which has the keys"))) <**> helper) (fullDesc <> header "salmon-mail-server"))
            m <- declaration path
            d <- withKeys m
            Text.putStr $
                if asJson
                    then Text.decodeUtf8 (LByteString.toStrict (Aeson.encode (mailRecords m.server_domain d))) <> "\n"
                    else forPasting m.server_domain d
        _ -> do
            cmd <- CLI.parseCommandLine (info parseRecord (fullDesc <> header "salmon-mail-server" <> progDesc "A mail server for sending, with an account for each program. The DNS records it takes are printed by: records --file PATH"))
            CLI.execCommandOrSeed reportPrint configure program cmd
  where
    recordsArgs = (,) <$> file <*> switch (long "json" <> help "as salmon-microdns-zone takes them")

-- | The declaration's file; the part to apply says where.
data Seed
    = SeedServer FilePath
    | SeedStack FilePath
    | SeedKeys FilePath
    | SeedGoogleDns FilePath
    deriving (Eq, Show)

instance ParseRecord Seed where
    parseRecord = combo <**> helper
      where
        combo =
            hsubparser $
                command "server" (info (SeedServer <$> file) (progDesc "the whole server, run up there as root"))
                    <> command "stack" (info (SeedStack <$> file) (progDesc "the whole server, and a program with its database and its account, run up there as root"))
                    <> command "keys" (info (SeedKeys <$> file) (progDesc "only its DKIM keys, run up there as root: the DNS records need them first"))
                    <> command "google-dns" (info (SeedGoogleDns <$> file) (progDesc "the records in a zone of Google's DNS: made on the server, run up where gcloud is"))

file :: Parser FilePath
file = strOption (long "file" <> metavar "PATH" <> help "the declaration (JSON)")

data Directive
    = Server MailServer
    | Stack_ Stack
    | Keys MailServer
    | -- | the domain, and its records with the public keys
      GoogleDns Text MailDns
    deriving (Eq, Show, Generic)

instance FromJSON Directive
instance ToJSON Directive

configure :: Configure IO Seed Directive
configure = Configure $ \seed -> case seed of
    SeedServer path -> Server <$> declaration path
    SeedStack path -> do
        s <- decoded path
        refusing (stackProblems s)
        pure (Stack_ s)
    SeedKeys path -> Keys <$> declaration path
    SeedGoogleDns path -> do
        m <- declaration path
        case m.server_dns.dns_google of
            Nothing -> fail "the declaration has no dns.google: the zone's project, zone and domain"
            Just _ -> GoogleDns m.server_domain <$> withKeys m

declaration :: FilePath -> IO MailServer
declaration path = do
    v <- decoded path
    m <- case v of
        Aeson.Object o | KeyMap.member "mail_server" o -> serverOf <$> decoded path
        _ -> decoded path
    refusing (serverProblems m)
    pure m

decoded :: (FromJSON a) => FilePath -> IO a
decoded path = either (\why -> fail (path <> ": " <> why)) pure =<< Aeson.eitherDecodeFileStrict path

-- | The records, with the public keys that are on this machine.
withKeys :: MailServer -> IO MailDns
withKeys m = do
    texts <- readKeyTexts m >>= either (fail . Text.unpack) pure
    let d = serverDns (\s -> maybe "" id (lookup s texts)) m
    refusing (dnsProblems m.server_domain d)
    pure d

refusing :: [Text] -> IO ()
refusing ps = if null ps then pure () else fail (Text.unpack (Text.intercalate "; " ps))

program :: Track' Directive
program = Track $ \d -> case d of
    Server m -> mailServerOp reportPrint m
    Stack_ s -> mailStackOp reportPrint Core.gcloud s
    Keys m -> signingKeysOp reportPrint m
    GoogleDns domain dns -> googleOp reportPrint Core.gcloud domain dns
