{- | The supervisor slot of "Test.InitReattachVmSpec"'s guest: see
"SreBox.InitSupervisorFixture". Run by @salmon-init@ as
@[slot.supervisor] command = \/sbin\/salmon-init-supervisor-fixture@, with
its channel on fd 3; it takes no arguments. Given any (e.g. @--help@, which
"Test.QemuSmokeSpec" passes to every built guest fixture), it prints its
usage and exits 1 instead of tending anything.
-}
module Main (main) where

import System.Environment (getArgs)
import System.Exit (exitWith, ExitCode (ExitFailure))
import System.IO (hPutStrLn, stderr)

import SreBox.InitSupervisorFixture (runFixture)

main :: IO ()
main = do
    args <- getArgs
    if null args
        then runFixture
        else do
            hPutStrLn stderr "usage: salmon-init-supervisor-fixture (no arguments; run by salmon-init as its supervisor slot, channel on fd 3)"
            exitWith (ExitFailure 1)
