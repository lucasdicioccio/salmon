{-# LANGUAGE DeriveGeneric #-}

{- | A role ("Salmon.Builtin.RoleSupervisor") that follows a registry and lets
its documents name another binary ("Salmon.Actions.Follow.Switch"), for
"Test.FollowSwitchVmSpec".

One build is several binaries: the program reads the end of its own file, and
a word put there after 'variantMark' ('variantTail') makes it another
'Variant'. An ELF file with bytes after its end runs as before, and has
another digest, so the spec makes each binary it publishes by appending to
the one it was given.

* 'Bootstrap', with no word: takes seeds @--slot NAME --seconds N@.
* 'Next': another recipe, whose seeds (@--sleepers a,b --lasting N@) the
  bootstrap does not read. Same slots, same argv.
* 'Crashes': answers its check as 'Next' does, and exits 7 as the supervisor.
* 'Refuses': exits 1 when asked to check itself.
-}
module SreBox.SwitchRoleFixture (
    switchRole,
    Variant (..),
    variantMark,
    variantTail,
    variantOf,
    registryDir,
    switchDir,
    keyPath,
    label,
    reportPrefix,
    main',
) where

import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Char8 as Char8
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.IO as Text
import GHC.Generics (Generic)
import Options.Generic (ParseRecord)
import System.Environment (getArgs, lookupEnv)
import System.Exit (ExitCode (..), exitWith)
import System.IO (IOMode (ReadMode), SeekMode (AbsoluteSeek), hFileSize, hSeek, withBinaryFile)

import qualified Salmon.Builtin.Nodes.SalmonInit.Protocol as P
import Salmon.Builtin.Extension (Extension (..), Track', deps, op)
import Salmon.Builtin.Nodes.SalmonInit (Client, Report, defaultService, service)
import Salmon.Builtin.RoleSupervisor (Role (..), defaultRole, roleMain)
import Salmon.Op.Configure (Configure (..))
import Salmon.Op.Ref (mkRef)
import Salmon.Op.Track (Track (..))
import Salmon.Reporter (Reporter, ReporterM (..))
import qualified Salmon.Reporter.UpDownText as UpDownText

registryDir, switchDir, keyPath, label :: String
registryDir = "/tmp/registry"
switchDir = "/tmp/binaries"
keyPath = "/etc/salmon-switch.pub"
label = "box"

{- | The follow flags every variant has. An hour between two rounds, and
between two tries: within a test only a hang-up fetches.
-}
switchRole :: Role
switchRole =
    (defaultRole "salmon-switch-role-fixture")
        { roleServeArgs =
            ["--follow", registryDir, "--label", label]
                <> ["--follow-key", keyPath, "--follow-cache", "/tmp/cache", "--follow-switch", switchDir]
                <> ["--follow-base", "3600", "--follow-cap", "3600", "--follow-debounce", "1"]
        }

data Variant = Bootstrap | Next | Crashes | Refuses
    deriving (Show, Eq, Enum, Bounded)

variantMark :: ByteString.ByteString
variantMark = "\nsalmon-switch-variant:"

-- | What to append to the build.
variantTail :: Variant -> ByteString.ByteString
variantTail Bootstrap = ""
variantTail v = variantMark <> Char8.pack (show v)

-- | From the last bytes of the file (64 are enough).
variantOf :: ByteString.ByteString -> Variant
variantOf end = case [v | v <- [minBound ..], v /= Bootstrap, variantTail v `ByteString.isSuffixOf` end] of
    (v : _) -> v
    [] -> Bootstrap

ownVariant :: IO Variant
ownVariant = withBinaryFile "/proc/self/exe" ReadMode $ \h -> do
    size <- hFileSize h
    hSeek h AbsoluteSeek (max 0 (size - 64))
    variantOf <$> ByteString.hGet h 64

data Seed = Seed
    { slot :: Text
    , seconds :: Int
    }
    deriving (Show, Eq, Generic)

instance ParseRecord Seed

data NextSeed = NextSeed
    { sleepers :: Text
    , lasting :: Int
    }
    deriving (Show, Eq, Generic)

instance ParseRecord NextSeed

type Spec = [(Text, Int)]

program :: Reporter Report -> Client -> Track' Spec
program r c = Track $ \slots ->
    op "sleepers" (deps [service r c (defaultService (P.spawn s ["/bin/busybox", "sleep", Text.pack (show n)])) | (s, n) <- slots]) $ \actions ->
        actions{ref = mkRef "switch-role-sleepers" (map fst slots)}

reportPrefix :: Text
reportPrefix = "salmon-switch-role-fixture: node: "

main' :: IO ()
main' = do
    variant <- ownVariant
    args <- getArgs
    underInit <- lookupEnv P.channelEnv
    case variant of
        Refuses | ("serve-check" : _) <- args -> exitWith (ExitFailure 1)
        Crashes | null args, Just _ <- underInit -> exitWith (ExitFailure 7)
        Bootstrap -> role (Configure (\(Seed name n) -> pure [(name, n)]))
        _ -> role (Configure (\(NextSeed names n) -> pure [(name, n) | name <- Text.splitOn "," names]))
  where
    role :: (ParseRecord seed) => Configure IO seed Spec -> IO ()
    role configure =
        roleMain switchRole UpDownText.reportText configure (program (ReporterM (Text.putStrLn . (reportPrefix <>) . Text.replace "\n" " " . Text.pack . show)))
