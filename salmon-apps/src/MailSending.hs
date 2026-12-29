{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}

{- | "SreBox.MailSending" as a binary: programs of one machine send mail through
a provider. One declaration, its parts applied where they belong:

> t=salmon-mail-sending
> $t records --file mail.json                                # the DNS records, to paste
> $t config google-dns --file mail.json | $t run up           # or: written in Google's DNS, where gcloud is
> $t config server --file mail.json > server.json             # anywhere
> sudo $t run up < server.json                                # on the machine that sends

@records --json@ is what @salmon-microdns-zone config zone --records@ takes.
The guide is "resources\/mail-sending.md".
-}
module MailSending (
    main,
    Seed (..),
    Directive (..),
    configure,
    program,
    recordsOf,
) where

import Data.Aeson (FromJSON (..), ToJSON (..))
import qualified Data.Aeson as Aeson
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
import SreBox.MailSending
import SreBox.MailSending.Dns (MailDns (..), dnsProblems, forPasting, googleOp, mailRecords)

main :: IO ()
main = do
    args <- getArgs
    case args of
        "records" : _ -> do
            (path, asJson) <- CLI.parseCommandLine (info (hsubparser (command "records" (info recordsArgs (progDesc "prints the DNS records, to paste at any DNS host"))) <**> helper) (fullDesc <> header "salmon-mail-sending"))
            Text.putStr . recordsOf asJson =<< declaration dnsOnly path
        _ -> do
            cmd <- CLI.parseCommandLine (info parseRecord (fullDesc <> header "salmon-mail-sending" <> progDesc "Programs of this machine send mail through a provider. The DNS records it takes are printed by: records --file PATH"))
            CLI.execCommandOrSeed reportPrint configure program cmd
  where
    recordsArgs = (,) <$> file <*> switch (long "json" <> help "as salmon-microdns-zone takes them")

-- | The declaration's file; the part to apply says where.
data Seed
    = SeedServer FilePath
    | SeedGoogleDns FilePath
    deriving (Eq, Show)

instance ParseRecord Seed where
    parseRecord = combo <**> helper
      where
        combo =
            hsubparser $
                command "server" (info (SeedServer <$> file) (progDesc "the machine that sends: Postfix, run up there as root"))
                    <> command "google-dns" (info (SeedGoogleDns <$> file) (progDesc "the records in a zone of Google's DNS, run up where gcloud is"))

file :: Parser FilePath
file = strOption (long "file" <> metavar "PATH" <> help "the declaration (JSON)")

data Directive
    = Server MailSending
    | GoogleDns MailSending
    deriving (Eq, Show, Generic)

instance FromJSON Directive
instance ToJSON Directive

configure :: Configure IO Seed Directive
configure = Configure $ \seed -> case seed of
    SeedServer path -> Server <$> declaration mailProblems path
    SeedGoogleDns path -> GoogleDns <$> declaration (\m -> dnsOnly m <> ["the declaration has no dns.google: the zone's project, zone and domain" | Nothing <- [m.mail_dns.dns_google]]) path

dnsOnly :: MailSending -> [Text]
dnsOnly m = dnsProblems m.mail_domain m.mail_dns

declaration :: (MailSending -> [Text]) -> FilePath -> IO MailSending
declaration problems path = do
    m <- either (\why -> fail (path <> ": " <> why)) pure =<< Aeson.eitherDecodeFileStrict path
    case problems m of
        [] -> pure m
        ps -> fail (Text.unpack (Text.intercalate "; " ps))

recordsOf :: Bool -> MailSending -> Text
recordsOf asJson m
    | asJson = Text.decodeUtf8 (LByteString.toStrict (Aeson.encode (mailRecords m.mail_domain m.mail_dns))) <> "\n"
    | otherwise = forPasting m.mail_domain m.mail_dns

program :: Track' Directive
program = Track $ \d -> case d of
    Server m -> sendingOp reportPrint m
    GoogleDns m -> googleOp reportPrint Core.gcloud m.mail_domain m.mail_dns
