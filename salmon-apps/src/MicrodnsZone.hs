{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}

{- | "SreBox.MicroDNSZone" as a binary: microdns serving one delegated zone
from the machine this runs on.

> t=salmon-microdns-zone
> $t config zone --domain lab.example.org --nameserver ns-lab.example.org \
>     --address 192.0.2.10 --microdns-bin /home/me/microdns > zone.json   # anywhere
> $t run tree < zone.json          # unprivileged: what it will do
> sudo $t run up < zone.json       # on the machine
-}
module MicrodnsZone (
    main,
    Seed (..),
    configure,
    program,
) where

import Data.Text (Text)
import qualified Data.Text as Text
import Options.Applicative (auto, command, fullDesc, header, help, helper, info, long, many, metavar, option, progDesc, showDefault, strOption, subparser, switch, value, (<**>))
import Options.Generic (ParseRecord (..))

import qualified Salmon.Builtin.CommandLine as CLI
import Salmon.Builtin.Extension (Track')
import Salmon.Op.Configure (Configure (..))
import Salmon.Op.Track (Track (..))
import Salmon.Reporter (reportPrint)
import SreBox.MicroDNSZone (ZoneSpec (..), problems, zoneOp)

main :: IO ()
main = do
    let desc =
            fullDesc
                <> progDesc "Serves one delegated DNS zone with microdns on this machine (run up as root)"
                <> header "salmon-microdns-zone"
    cmd <- CLI.parseCommandLine (info parseRecord desc)
    CLI.execCommandOrSeed reportPrint configure program cmd

newtype Seed = SeedZone ZoneSpec
    deriving (Eq, Show)

instance ParseRecord Seed where
    parseRecord = combo <**> helper
      where
        combo = subparser $ command "zone" (info zone (progDesc "one zone, answered on one address"))
        zone =
            fmap SeedZone $
                ZoneSpec
                    <$> strOption (long "domain" <> metavar "NAME" <> help "the delegated zone")
                    <*> strOption (long "nameserver" <> metavar "NAME" <> help "the name the parent zone delegates it to")
                    <*> strOption (long "address" <> metavar "IPV4" <> help "the machine's public address: served on, and what every name of the zone resolves to")
                    <*> strOption (long "microdns-bin" <> metavar "PATH" <> help "a microdns binary on the machine")
                    <*> option auto (long "api-port" <> metavar "PORT" <> help "the registration API's port, on 127.0.0.1" <> value 65432 <> showDefault)
                    <*> strOption (long "state-dir" <> metavar "DIR" <> help "where the API's secret and certificate are made" <> value "/var/lib/salmon-microdns" <> showDefault)
                    <*> switch (long "ufw" <> help "allow port 53 on the address in ufw (never enables ufw)")
                    <*> fmap named (many (strOption (long "name" <> metavar "NAME" <> help "another name under the zone with the same address, *.NAME allowed (repeatable)")))
        named [] = Nothing
        named ns = Just ns

configure :: Configure IO Seed ZoneSpec
configure = Configure $ \(SeedZone s) -> case problems s of
    [] -> pure s
    ps -> fail (Text.unpack (Text.intercalate "; " (ps :: [Text])))

program :: Track' ZoneSpec
program = Track (zoneOp reportPrint)
