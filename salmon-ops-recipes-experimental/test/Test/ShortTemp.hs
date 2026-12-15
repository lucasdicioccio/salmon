{- | A temporary directory short enough for a unix socket under it.

A unix socket's path is limited to about 100 bytes (@sun_path@), and the
tunnel's recipes refuse a state directory whose serve socket would pass that
("SreBox.TunnelEdge"'s @problems@). A temporary directory under @$TMPDIR@ can
be a long path (a directory deep in a worktree, set to spare a small @/tmp@),
and a test putting a state directory there then sees its graph refused, for a
reason that is not its own. The same helper is @Test.Harness.withSocketDir@ in
@salmon-ops-recipes@'s suite.
-}
module Test.ShortTemp (withShortTempDirectory, withShortTempDirectoryOnDisk) where

import Control.Exception (bracket)
import System.Directory (createDirectoryLink, doesDirectoryExist, getTemporaryDirectory, removeDirectoryLink)
import System.FilePath ((</>))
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

{- | The same, for a test that writes large files (a copy of the test binary)
under a path that must stay short: when @$TMPDIR@ is long, the directory is
made under @$TMPDIR@ and the path handed to the action is a symbolic link to
it under @/tmp@, so the path is short and the bytes are not on @/tmp@ (a
small tmpfs, or one out of quota, refused that copy). The link is removed
afterwards, then the directory. The action must not remove the path itself.
-}
withShortTempDirectoryOnDisk :: String -> (FilePath -> IO a) -> IO a
withShortTempDirectoryOnDisk template act = do
    tmp <- getTemporaryDirectory
    if length tmp <= shortTempBaseMax
        then withTempDirectory tmp template act
        else do
            base <- shortTempBase
            withTempDirectory tmp template $ \real ->
                -- an empty directory of /tmp's own, holding only the link: its name is fresh
                withTempDirectory base template $ \holder ->
                    bracket
                        (let link = holder </> "d" in createDirectoryLink real link >> pure link)
                        removeDirectoryLink
                        act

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
