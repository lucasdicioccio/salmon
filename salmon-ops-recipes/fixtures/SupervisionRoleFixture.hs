{- | A role binary ("SreBox.SupervisionRoleFixture"): with no argument under
@salmon-init@ the role supervisor, with @ctl ...@ its client, otherwise the
ordinary @config@\/@query@\/@run@ command line.
-}
module Main (main) where

import SreBox.SupervisionRoleFixture (main')

main :: IO ()
main = main'
