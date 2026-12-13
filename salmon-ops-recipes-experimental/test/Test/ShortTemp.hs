{- | A temporary directory short enough for a unix socket under it.

A unix socket's path is limited to about 100 bytes (@sun_path@), and the
tunnel's recipes refuse a state directory whose serve socket would pass that
("SreBox.TunnelEdge"'s @problems@). A temporary directory under @$TMPDIR@ can
be a long path (a directory deep in a worktree, set to spare a small @/tmp@),
and a test putting a state directory there then sees its graph refused, for a
reason that is not its own. The same helper is @Test.Harness.withSocketDir@ in
@salmon-ops-recipes@'s suite.
-}
module Test.ShortTemp (withShortTempDirectory) where

import System.Directory (doesDirectoryExist, getTemporaryDirectory)
import System.IO.Temp (withTempDirectory)

{- | A fresh directory named after the template, removed afterwards (also when
the action throws), under @$TMPDIR@ when that is at most 32 bytes and under
@/tmp@ otherwise. Keep large files out of it: when @$TMPDIR@ is long, it is
on @/tmp@.
-}
withShortTempDirectory :: String -> (FilePath -> IO a) -> IO a
withShortTempDirectory template act = do
    base <- shortTempBase
    withTempDirectory base template act

shortTempBase :: IO FilePath
shortTempBase = do
    tmp <- getTemporaryDirectory
    if length tmp <= shortTempBaseMax
        then pure tmp
        else do
            hasTmp <- doesDirectoryExist "/tmp"
            if hasTmp
                then pure "/tmp"
                else ioError (userError ("the temporary directory " <> show tmp <> " is longer than " <> show shortTempBaseMax <> " bytes, too long for a unix socket under it, and there is no /tmp: set TMPDIR to a shorter path"))

shortTempBaseMax :: Int
shortTempBaseMax = 32
