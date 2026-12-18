{- | The supervisor slot of "Test.InitReattachVmSpec"'s guest: see
"SreBox.InitSupervisorFixture". Run by @salmon-init@ as
@[slot.supervisor] command = \/sbin\/salmon-init-supervisor-fixture@, with
its channel on fd 3; it takes no arguments.
-}
module Main (main) where

import SreBox.InitSupervisorFixture (runFixture)

main :: IO ()
main = runFixture
