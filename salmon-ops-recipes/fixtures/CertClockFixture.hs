{- | The guest half of "Test.CertClockVmSpec": "SreBox.CertClock" run on a
real machine, by that machine's clock, with @run up@'s driver.

The Layer 3 guests have no salmon on them, so the spec copies this binary
over (built static, see below) and drives it over ssh:

> salmon-cert-clock-fixture up DIR     # on a guest, openssl on PATH

The exit code says whether the pass succeeded. Build it for a guest with

> salmon-guest-fixtures config build --static --target salmon-cert-clock-fixture | salmon-guest-fixtures run up

(it is not one of 'SreBox.GuestFixtures.defaultTargets').
-}
module Main (main) where

import Control.Monad (unless)
import Control.Monad.Identity (runIdentity)
import System.Environment (getArgs)
import System.Exit (die, exitFailure)

import Salmon.Actions.UpDown (upTree)
import Salmon.Builtin.Extension (Extension (..))
import Salmon.Reporter (reportPrint)

import SreBox.CertClock (certClock)

main :: IO ()
main = do
    args <- getArgs
    case args of
        ["up", root] -> do
            ok <- upTree reportPrint (pure . runIdentity) (certClock reportPrint root)
            unless ok exitFailure
        _ -> die "usage: salmon-cert-clock-fixture up DIR"
