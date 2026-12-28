{-# LANGUAGE OverloadedStrings #-}

{- | "SreBox.ThrowawayVms" as a binary: the machine this runs on gives out
throwaway virtual machines for builds and tests.

> t=salmon-throwaway-vms
> $t config host --caller builder > vms.json   # from the checkout, whose scripts/throwaway-vm it reads
> $t run tree < vms.json                       # unprivileged: what it will do
> sudo $t run up < vms.json                    # on the machine
-}
module ThrowawayVms (
    main,
    Seed (..),
    configure,
    program,
) where

import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.IO as Text
import Options.Applicative (auto, command, fullDesc, header, help, helper, info, long, metavar, option, progDesc, showDefault, some, strOption, subparser, value, (<**>), (<|>))
import Options.Generic (ParseRecord (..))
import System.FilePath ((</>))

import qualified Salmon.Builtin.CommandLine as CLI
import Salmon.Builtin.Extension (Track')
import Salmon.Op.Configure (Configure (..))
import Salmon.Op.Track (Track (..))
import Salmon.Reporter (reportPrint)
import SreBox.ThrowawayVms (Scripts (..), VmHost (..), defaultVmHost, problems, throwawayVms)

main :: IO ()
main = do
    let desc =
            fullDesc
                <> progDesc "Makes this machine give out throwaway virtual machines for builds and tests (run up as root)"
                <> header "salmon-throwaway-vms"
    cmd <- CLI.parseCommandLine (info parseRecord desc)
    CLI.execCommandOrSeed reportPrint configure program cmd

-- | The checkout, and the declaration without its scripts.
data Seed = SeedHost FilePath VmHost
    deriving (Eq, Show)

instance ParseRecord Seed where
    parseRecord = combo <**> helper
      where
        combo = subparser $ command "host" (info host (progDesc "what the machine gives out, and to whom"))
        host =
            SeedHost
                <$> strOption (long "source" <> metavar "DIR" <> help "a checkout of this repository" <> value "." <> showDefault)
                <*> declaration
        declaration =
            VmHost
                <$> strOption (long "user" <> metavar "USER" <> help "the system account the machines run as" <> value d.vmh_user <> showDefault)
                <*> strOption (long "caller" <> metavar "USER" <> help "the account that may ask for a machine")
                <*> number "machines" "N" "how many at once, 4 at most" d.vmh_machines
                <*> number "cpus" "N" "virtual processors of one machine" d.vmh_cpus
                <*> number "all-cpus" "N" "processors all the machines may use together" d.vmh_all_cpus
                <*> number "memory" "MB" "a machine's memory" d.vmh_memory_mb
                <*> number "disk" "MB" "what a machine may write to its disk; it is kept in memory" d.vmh_disk_mb
                <*> number "image-disk" "MB" "the same while an image is made" d.vmh_image_disk_mb
                <*> number "reserve" "MB" "memory a start must leave to the rest of the host" d.vmh_reserve_mb
                <*> number "minutes" "N" "a machine's longest life" d.vmh_minutes
                <*> number "idle" "SECONDS" "how long a caller may be silent" d.vmh_idle_seconds
                <*> (some (strOption (long "resolver" <> metavar "IPV4" <> help "a public DNS server the guests may ask (repeatable; default: two public ones)")) <|> pure d.vmh_resolvers)
                <*> pure d.vmh_scripts
        number name meta what def = option auto (long name <> metavar meta <> help what <> value def <> showDefault)
        d = defaultVmHost "" (Scripts "" "")

configure :: Configure IO Seed VmHost
configure = Configure $ \(SeedHost source h) -> do
    scripts <- Scripts <$> script source "run-machine.sh" <*> script source "guest-agent.sh"
    let declared = h{vmh_scripts = scripts}
    case problems declared of
        [] -> pure declared
        ps -> fail (Text.unpack (Text.intercalate "; " (ps :: [Text])))
  where
    script source name = Text.readFile (source </> "scripts" </> "throwaway-vm" </> name)

program :: Track' VmHost
program = Track (throwawayVms reportPrint)
