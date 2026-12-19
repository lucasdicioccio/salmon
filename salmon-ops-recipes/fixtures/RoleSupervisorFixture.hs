{- | A role binary ("SreBox.RoleSupervisorFixture"): with no argument under
@salmon-init@ the role supervisor, with @ctl ...@ its client, otherwise the
ordinary @config@\/@query@\/@run@ command line.
-}
module Main (main) where

import SreBox.RoleSupervisorFixture (main')

main :: IO ()
main = main'
