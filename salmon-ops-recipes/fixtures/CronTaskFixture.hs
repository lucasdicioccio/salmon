{- | The guest half of "Test.CronTaskVmSpec": "SreBox.CronFires" run on a
real machine with @run up@'s and @run down@'s drivers, for that machine's
cron daemon to fire.

The Layer 3 guests have no salmon on them, so the spec copies this binary
over (built static, see below) and drives it over ssh:

> salmon-crontask-fixture up SPEC.json     # on a guest, as root
> salmon-crontask-fixture down SPEC.json   # on a guest, as root

The exit code says whether the pass succeeded. Build it for a guest with

> salmon-guest-fixtures config build --static --target salmon-crontask-fixture | salmon-guest-fixtures run up

(it is not one of 'SreBox.GuestFixtures.defaultTargets'). Given anything
else it prints its usage and exits 1 without touching the machine.
-}
module Main (main) where

import Control.Monad (unless)
import Control.Monad.Identity (runIdentity)
import qualified Data.Aeson as Aeson
import qualified Data.ByteString.Lazy as LByteString
import System.Environment (getArgs)
import System.Exit (die, exitFailure)

import Salmon.Actions.UpDown (downTree, upTree)
import Salmon.Builtin.Extension (Extension (..))
import Salmon.Reporter (reportPrint)

import SreBox.CronFires (Spec, cronFires)

main :: IO ()
main = do
    args <- getArgs
    case args of
        ["up", spec] -> withSpec spec (upTree reportPrint (pure . runIdentity) . cronFires)
        ["down", spec] -> withSpec spec (downTree reportPrint (pure . runIdentity) . cronFires)
        _ -> die "usage: salmon-crontask-fixture (up SPEC.json | down SPEC.json)"
  where
    withSpec :: FilePath -> (Spec -> IO Bool) -> IO ()
    withSpec path act = do
        decoded <- Aeson.eitherDecode <$> LByteString.readFile path
        case decoded of
            Left err -> die ("not a cron-fires spec: " <> path <> ": " <> err)
            Right s -> act s >>= \ok -> unless ok exitFailure
