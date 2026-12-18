{- | The guest half of "Test.InterruptedUpVmSpec": "SreBox.InterruptedUp" run
on a real machine with @run up@'s and @run down@'s drivers.

The Layer 3 guests have no salmon on them, so the spec copies this binary
over (built static, see below) and drives it over ssh:

> salmon-interrupted-up-fixture up SPEC.json     # on a guest, as root
> salmon-interrupted-up-fixture down SPEC.json   # on a guest, as root

The exit code says whether the pass succeeded. Build it for a guest with

> salmon-guest-fixtures config build --static | salmon-guest-fixtures run up

(it is one of 'SreBox.GuestFixtures.defaultTargets'). Given anything else
(e.g. @--help@, as "Test.QemuSmokeSpec" runs every built fixture) it prints
its usage and exits 1 without touching the machine.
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

import SreBox.InterruptedUp (Spec, interruptedUp)

main :: IO ()
main = do
    args <- getArgs
    case args of
        ["up", spec] -> withSpec spec (upTree reportPrint (pure . runIdentity) . interruptedUp reportPrint)
        ["down", spec] -> withSpec spec (downTree reportPrint (pure . runIdentity) . interruptedUp reportPrint)
        _ -> die "usage: salmon-interrupted-up-fixture (up SPEC.json | down SPEC.json)"
  where
    withSpec :: FilePath -> (Spec -> IO Bool) -> IO ()
    withSpec path act = do
        decoded <- Aeson.eitherDecode <$> LByteString.readFile path
        case decoded of
            Left err -> die ("not an interrupted-up spec: " <> path <> ": " <> err)
            Right s -> act s >>= \ok -> unless ok exitFailure
