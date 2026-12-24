{-# LANGUAGE OverloadedStrings #-}

{- | Layer 1 coverage for "Salmon.Builtin.Nodes.Filesystem"'s @check@.

'FS.checkFileContents' is the second real check in the tree (after
'Salmon.Builtin.Nodes.Systemd.checkService') and the one that reaches the
most graphs, since nearly every recipe writes a config file. These run
against a throwaway temp directory rather than a fake filesystem, because
what the check actually asserts — "the bytes on disk are these bytes" — is
not a thing a fake can be wrong about in the interesting way.

Two of the cases below are about consequences rather than the check itself.
'skippedFileKeepsItsMtime' is the one 'Salmon.Builtin.Nodes.Systemd' depends
on: systemd decides a unit needs reloading from its file's mtime, so a node
that rewrote identical bytes on every pass made every pass look like a
changed unit. And 'redeclaredContentsAreRewritten' is the shape of (I6) —
the same path declared with different contents — which is the case a check
is the only thing that can notice.
-}
module Test.FilesystemSpec (tests, sandboxTests, unlessScratchChild) where

import qualified Data.ByteString.Char8 as C8
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Bits ((.&.))
import System.Directory (
    copyFile,
    createDirectory,
    createDirectoryLink,
    getHomeDirectory,
    renameDirectory,
    createDirectoryIfMissing,
    createFileLink,
    doesDirectoryExist,
    doesFileExist,
    getModificationTime,
    pathIsSymbolicLink,
    removeFile,
    renameFile,
 )
import System.Environment (getExecutablePath, lookupEnv)
import System.Exit (ExitCode (..), exitWith)
import System.FilePath (takeDirectory, takeFileName, (</>))
import System.IO (hPutStrLn, stderr)
import qualified System.Posix.Files as Posix
import System.Posix.Types (FileMode)
import qualified System.Posix.User as PosixUser
import System.Process (readProcessWithExitCode)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)
import Test.QuickCheck (Gen, elements, forAll, listOf, listOf1, oneof, (.&&.), (===), (=/=), (==>))
import Test.Tasty.QuickCheck (testProperty)
import Data.Foldable (toList)
import Data.Functor.Identity (runIdentity)
import Data.List (isInfixOf, isSuffixOf)
import Salmon.Op.OpGraph (OpGraph (..))
import Salmon.Op.Ref (Ref)

import Salmon.Actions.UpDown (CheckResult (..), Report (..))
import Salmon.Builtin.Extension (Extension, Op, opAct)
import Salmon.Builtin.Extension (check, down, help, notes, ref, up)
import Control.Exception (bracket, try)
import Salmon.Op.Actions (extension, shorthand)
import Salmon.Op.Ref (mkRef)
import qualified Salmon.Builtin.Nodes.Filesystem as FS

import Test.AccountOrderingSpec (ownImage)
import Test.Harness (requireExecutable, runDown, runUp, runUpCapturing, withTempDir)

tests :: TestTree
tests =
    testGroup
        "Salmon.Builtin.Nodes.Filesystem"
        [ testCase "a file that is not there yet needs writing" missingIsFailure
        , testCase "a file with the right bytes is satisfied" matchingIsSuccess
        , testCase "a file of the right length but the wrong bytes is not" sameSizeIsNotEnough
        , testCase "the reason never quotes the contents" reasonKeepsSecrets
        , testCase "a second pass skips the file instead of rewriting it" secondPassSkips
        , testCase "and so leaves its mtime alone, which systemd reads" skippedFileKeepsItsMtime
        , testCase "a clobbered file is written again" clobberedIsRewritten
        , testCase "a deleted file is written again" deletedIsRewritten
        , testCase "the same path redeclared with new contents is rewritten" redeclaredContentsAreRewritten
        , testGroup
            "down tolerates an effect that was never created"
            [ testCase "a file already gone is not a teardown failure" downOfAbsentFileSucceeds
            , testCase "a directory already gone is not a teardown failure" downOfAbsentDirSucceeds
            , testCase "a copy already gone is not a teardown failure, and a present one is removed" downOfFileCopy
            , testCase "a file's down still takes the enclosing directory with it" downRemovesBoth
            , testCase "but a directory holding something undeclared still fails" downOfNonEmptyDirFails
            ]
        , testGroup
            "ownedFile: recursive tree ownership"
            [ testCase "a missing directory is a Failure, same as a missing file" ownedMissingDirIsFailure
            , testCase "a directory is checkable at all (not doesFileExist's permanent 'missing')" ownedDirectoryIsCheckable
            , testCase "up recurses into nested files and subdirectories" ownedUpChownsDescendants
            , testCase "ownedMode is applied to the top entry only, never descendants" ownedModeNotAppliedToDescendants
            , testCase "a dangling symlink inside the tree is chowned itself, never followed" ownedTreeDoesNotFollowSymlinks
            ]
        , testGroup
            "scratchDir: down removes the tree, guarded by identity"
            [ testCase "up, a file inside, down: gone, and a second down also succeeds" scratchAcceptance
            , testCase "check: missing before up, Success after, and a second up is a no-op" scratchCheckAndIdempotentUp
            , testCase "a directory salmon did not create is never taken over nor removed" scratchRefusesPreExisting
            , testCase "a claim copied into a recreated directory does not match" scratchRefusesCopiedClaim
            , testCase "a claim from before the device number left it still counts, for the same device only" scratchOldClaim
            , testCase "a claim rewritten as another file does not match" scratchRefusesReplacedClaim
            , testCase "the node's rendering is pinned" scratchRenderingUnchanged
            , testCase "a symlink at the path is refused, its target untouched" scratchRefusesSymlinkPath
            , testCase "a symlink inside the tree is removed, never followed" scratchDoesNotFollowInnerSymlinks
            , testCase "a deleted claim makes down refuse" scratchRefusesMissingClaim
            , testCase "root, top-level, relative and dotted paths are refused" scratchPathRefusals
            , testCase "the home directory and its ancestors are refused" scratchRefusesHome
            , testCase "dir's rendering is unchanged by the new variant" dirRenderingUnchanged
            ]
        , testGroup
            "Ownership at creation: dirWith and filecontentsWith"
            [ testCase "filecontents' rendering is pinned" filecontentsRenderingUnchanged
            , testProperty "dirWith noOwnership is dir" $
                forAll genPath $ \p ->
                    describe (FS.dirWith FS.noOwnership (FS.Directory p)) === describe (FS.dir (FS.Directory p))
            , testProperty "filecontentsWith noOwnership is filecontents" $
                forAll genPath $ \p -> forAll genBody $ \b ->
                    let fc = FS.FileContents p b
                     in describe (FS.filecontentsWith FS.noOwnership fc) === describe (FS.filecontents fc)
                            .&&. predecessorRefs (FS.filecontentsWith FS.noOwnership fc) === predecessorRefs (FS.filecontents fc)
            , testProperty "an ownership keeps the ref, help and kind, and shows in the notes" $
                forAll genPath $ \p -> forAll genOwnership $ \o ->
                    let plain = describe (FS.dir (FS.Directory p))
                        owned = describe (FS.dirWith o (FS.Directory p))
                     in (o /= FS.noOwnership) ==>
                            (fmap keyOf owned === fmap keyOf plain)
                                .&&. (fmap notesOf owned =/= fmap notesOf plain)
                                .&&. fmap (endsWith (FS.ownershipNotes o) . notesOf) owned === Just True
            , testProperty "the same for a file, which still stands on a plain dir of its directory" $
                forAll genPath $ \p -> forAll genBody $ \b -> forAll genOwnership $ \o ->
                    let fc = FS.FileContents p b
                        owned = FS.filecontentsWith o fc
                     in (o /= FS.noOwnership) ==>
                            (fmap keyOf (describe owned) === fmap keyOf (describe (FS.filecontents fc)))
                                .&&. (fmap notesOf (describe owned) =/= fmap notesOf (describe (FS.filecontents fc)))
                                .&&. predecessorRefs owned === [mkRef "directory" (takeDirectory p)]
            , testProperty "different ownerships render different notes" $
                forAll genOwnership $ \o1 -> forAll genOwnership $ \o2 ->
                    (o1 /= o2) ==> FS.ownershipNotes o1 =/= FS.ownershipNotes o2
            , testProperty "the temporary file is a hidden sibling, never the path itself" $
                forAll genPath $ \p ->
                    let t = FS.ownedTempPath p
                     in (takeDirectory t === takeDirectory p) .&&. (t =/= p) .&&. (take 1 (takeFileName t) === ".")
            , testCase "dirWith creates the leaf with the exact mode, past the umask, and owner" dirWithCreates
            , testCase "dirWith sets the mode of a directory that already exists" dirWithFixesExisting
            , testCase "dirWith refuses a symlink at the path and leaves its target alone" dirWithRefusesSymlink
            , testCase "filecontentsWith writes a 0400 file whole, and a second pass skips it" fileWithReadOnly
            , testCase "filecontentsWith sets a mode the umask would narrow" fileWithPastUmask
            , testCase "an owner given by number needs no name on the machine" $ withTempDir $ \tmp -> do
                uid <- PosixUser.getEffectiveUserID
                gid <- PosixUser.getEffectiveGroupID
                let path = tmp </> "f"
                    o u g = FS.Ownership (Just (Text.pack (show u))) (Just (Text.pack (show g))) (Just 0o400)
                    file ow = FS.filecontentsWith ow (FS.FileContents path ("x" :: Text))
                assertBool "up" =<< runUp (file (o uid gid))
                assertEqual "" Success =<< FS.checkFileContentsWith (o uid gid) (FS.FileContents path ("x" :: Text))
                other <- FS.checkFileContentsWith (o (uid + 1) gid) (FS.FileContents path ("x" :: Text))
                assertBool "another number is another owner" (other /= Success)
            , testProperty "a name with anything but digits in it is not a number, nor is chown's -1" $
                forAll (listOf (elements "0123456789a -")) $ \t ->
                    (FS.numericId (Text.pack t) :: Maybe Integer)
                        === (if not (null t) && length t <= 10 && all (`elem` ['0' .. '9']) t && read t < (4294967295 :: Integer) then Just (read t) else Nothing)
            , testCase "a mode changed behind salmon's back is noticed and put back" fileWithModeDrift
            , testCase "with no mode, an existing file's mode is kept, not widened" fileWithKeepsMode
            , testCase "a symlink at the path is replaced, its target untouched" fileWithReplacesSymlink
            , testCase "a stale temporary file is cleared; none is left behind" fileWithClearsTemp
            , testCase "a failed up leaves the old file and no temporary file" fileWithFailureLeavesOld
            , testProperty "fileCopyWith noOwnership is fileCopy" $
                forAll genPath $ \src -> forAll genPath $ \tgt ->
                    describe (FS.fileCopyWith FS.noOwnership src tgt) === describe (FS.fileCopy src tgt)
                        .&&. predecessorRefs (FS.fileCopyWith FS.noOwnership src tgt) === predecessorRefs (FS.fileCopy src tgt)
            , testProperty "fileCopyWith keeps fileCopy's ref, help, kind and predecessor, and shows the ownership" $
                forAll genPath $ \src -> forAll genPath $ \tgt -> forAll genOwnership $ \o ->
                    let owned = FS.fileCopyWith o src tgt
                        plain = FS.fileCopy src tgt
                     in (o /= FS.noOwnership) ==>
                            (fmap keyOf (describe owned) === fmap keyOf (describe plain))
                                .&&. (fmap keyOf (describe owned) === Just ("file-copy", mkRef "file-copy" (src, tgt), Text.pack ("copies " <> src <> " " <> tgt)))
                                .&&. fmap (endsWith (FS.ownershipNotes o) . notesOf) (describe owned) === Just True
                                .&&. predecessorRefs owned === predecessorRefs plain
            , testCase "fileCopy's rendering is pinned" fileCopyRenderingUnchanged
            , testCase "fileCopyWith copies with the mode, checks, notices drift and tears down" fileCopyWithLifecycle
            , testCase "fileCopyWith's check is Unknown when the source cannot be read" fileCopyWithMissingSource
            , testCase "a copy onto its own source never removes it on down" fileCopyOntoSourceKeepsSource
            , testCase "up refuses a copy onto its own source and leaves it untouched" fileCopyOntoSourceRefusedOnUp
            , testCase "a hard-linked target is the same file: up refuses, down keeps it" fileCopyOntoHardLinkRefused
            , testCase "a copy between distinct files still goes up" fileCopyDistinctStillCopies
            ]
        ]

-- | The node under test, and the check it carries, for one path/contents pair.
contentsAt :: FilePath -> Text -> FS.FileContents Text
contentsAt path body = FS.FileContents path body

checkOf :: FS.FileContents Text -> IO CheckResult
checkOf = FS.checkFileContents

nodeOf :: FS.FileContents Text -> IO Bool
nodeOf = runUp . FS.filecontents

-------------------------------------------------------------------------------

missingIsFailure :: IO ()
missingIsFailure = withTempDir $ \d -> do
    verdict <- checkOf (contentsAt (d </> "absent.conf") "hello\n")
    assertBool "missing is a Failure" (isFailure verdict)

matchingIsSuccess :: IO ()
matchingIsSuccess = withTempDir $ \d -> do
    let want = contentsAt (d </> "a.conf") "hello\n"
    assertBool "up succeeded" =<< nodeOf want
    assertEqual "the bytes match" Success =<< checkOf want

{- | The whole reason this is a byte comparison and not
'Salmon.Actions.UpDown.skipIfFileExists': a file of exactly the right length
holding the wrong thing is the failure mode a config node most needs to
catch, and it is the one an existence check calls satisfied. It also pins
that the size comparison is a fast path in front of the answer rather than
the answer.
-}
sameSizeIsNotEnough :: IO ()
sameSizeIsNotEnough = withTempDir $ \d -> do
    let path = d </> "same-size.conf"
    let want = contentsAt path "aaaaa\n"
    assertBool "up succeeded" =<< nodeOf want
    writeFile path "bbbbb\n"
    verdict <- checkOf want
    assertBool "same length, different bytes, still a Failure" (isFailure verdict)

{- | Failure text goes into reports. The files this node writes include
pgbouncer userlists and postgrest configurations with signing keys in them,
so the reason says which file and never what is in it.
-}
reasonKeepsSecrets :: IO ()
reasonKeepsSecrets = withTempDir $ \d -> do
    let path = d </> "secret.conf"
    let want = contentsAt path "password = hunter2\n"
    assertBool "up succeeded" =<< nodeOf want
    writeFile path "password = swordfish\n"
    verdict <- checkOf want
    case verdict of
        Failure why -> do
            assertBool "names the file" (C8.pack path `C8.isInfixOf` C8.pack (show why))
            assertBool "not what we would write" (not ("hunter2" `substr` why))
            assertBool "nor what is there" (not ("swordfish" `substr` why))
        other -> fail ("expected a Failure, got " <> show other)

{- | The behaviour change this check lands on every existing caller: a
'filecontents' node whose bytes already match stops being re-applied.
-}
secondPassSkips :: IO ()
secondPassSkips = withTempDir $ \d -> do
    let want = contentsAt (d </> "twice.conf") "hello\n"
    first <- runUpCapturing (FS.filecontents want)
    assertEqual "written the first time" ["file-contents"] (evals first)
    second <- runUpCapturing (FS.filecontents want)
    assertEqual "skipped the second time" [] (evals second)
    assertEqual "and reported as a skip" ["file-contents"] (skips second)

{- | The consequence 'Salmon.Builtin.Nodes.Systemd.checkService' was waiting
for. systemd answers @NeedDaemonReload@ from the unit file's mtime, so a node
that rewrote byte-identical contents on every pass reported a changed unit on
every pass — and the unit check would then reload and restart a service with
nothing wrong with it. Verified against a real @systemctl --user@ unit while
writing this: rewriting identical bytes flips @NeedDaemonReload@ to @yes@.
-}
skippedFileKeepsItsMtime :: IO ()
skippedFileKeepsItsMtime = withTempDir $ \d -> do
    let path = d </> "unit.service"
    let want = contentsAt path "[Service]\nExecStart=/bin/true\n"
    assertBool "up succeeded" =<< nodeOf want
    before <- getModificationTime path
    assertBool "second up succeeded" =<< nodeOf want
    after <- getModificationTime path
    assertEqual "the file was not touched at all" before after

clobberedIsRewritten :: IO ()
clobberedIsRewritten = withTempDir $ \d -> do
    let path = d </> "clobbered.conf"
    let want = contentsAt path "hello\n"
    assertBool "up succeeded" =<< nodeOf want
    writeFile path "something else entirely\n"
    reports <- runUpCapturing (FS.filecontents want)
    assertEqual "written again" ["file-contents"] (evals reports)
    assertEqual "and back to what it should say" "hello\n" =<< readFile path

deletedIsRewritten :: IO ()
deletedIsRewritten = withTempDir $ \d -> do
    let path = d </> "deleted.conf"
    let want = contentsAt path "hello\n"
    assertBool "up succeeded" =<< nodeOf want
    removeFile path
    reports <- runUpCapturing (FS.filecontents want)
    assertEqual "written again" ["file-contents"] (evals reports)

{- | (I6)'s shape, from the node's end. Two declarations of one path with
different contents are one 'Salmon.Op.Ref.Ref' — @filecontents@ keys on the
path alone — so nothing above the node can tell they differ. Only the check
can, and now it does.
-}
redeclaredContentsAreRewritten :: IO ()
redeclaredContentsAreRewritten = withTempDir $ \d -> do
    let path = d </> "redeclared.conf"
    assertBool "the first declaration went up" =<< nodeOf (contentsAt path "first\n")
    reports <- runUpCapturing (FS.filecontents (contentsAt path "second\n"))
    assertEqual "the second was evaluated, not skipped" ["file-contents"] (evals reports)
    assertEqual "and the file says the new thing" "second\n" =<< readFile path

{- | A @down@ that throws is contained by marking every /predecessor/
'Salmon.Actions.UpDown.Blocked', so a node whose effect was never created
blocks the teardown of everything it was declared on top of. Absence is this
node's effect being absent, and teardown never consults a node's check (that
answers "does my effect need creating"), so tolerating it is the node's own
business. Found by a GCP sandbox that could not remove its working directory
because an earlier teardown had already removed the file inside it.
-}
downOfAbsentFileSucceeds :: IO ()
downOfAbsentFileSucceeds = withTempDir $ \d -> do
    let path = d </> "never-written.conf"
    assertBool "tearing down a file that was never written succeeds" =<< runDown (FS.filecontents (contentsAt path "unused\n"))

downOfAbsentDirSucceeds :: IO ()
downOfAbsentDirSucceeds = withTempDir $ \d -> do
    let path = d </> "never-created"
    assertBool "tearing down a directory that was never created succeeds" =<< runDown (FS.dir (FS.Directory path))

-- | 'FS.fileCopy' (feature fbe643eb): a second run down of the tunnel edge failed on it.
downOfFileCopy :: IO ()
downOfFileCopy = withTempDir $ \d -> do
    let src = d </> "source"
        tgt = d </> "copies" </> "target"
    C8.writeFile src "body\n"
    assertBool "tearing down a copy that was never made succeeds" =<< runDown (FS.fileCopy src tgt)
    assertBool "the copy went up" =<< runUp (FS.fileCopy src tgt)
    assertBool "the copy is there" =<< doesFileExist tgt
    assertBool "teardown succeeded" =<< runDown (FS.fileCopy src tgt)
    assertEqual "the copy is gone" False =<< doesFileExist tgt
    assertBool "the source is left" =<< doesFileExist src
    assertBool "a second teardown succeeds" =<< runDown (FS.fileCopy src tgt)

-- | Tolerating absence must not turn `down` into a no-op.
downRemovesBoth :: IO ()
downRemovesBoth = withTempDir $ \d -> do
    let dir = d </> "workdir"
    let path = dir </> "written.conf"
    assertBool "the node went up" =<< nodeOf (contentsAt path "body\n")
    assertBool "the file is there" =<< doesFileExist path
    assertBool "teardown succeeded" =<< runDown (FS.filecontents (contentsAt path "body\n"))
    assertEqual "the file is gone" False =<< doesFileExist path
    assertEqual "and so is the directory it brought with it" False =<< doesDirectoryExist dir

{- | The signal worth keeping: something in the directory was never declared
(or did not go down), which is exactly the case that caught 'Podman.login'
leaving its authfile behind.
-}
downOfNonEmptyDirFails :: IO ()
downOfNonEmptyDirFails = withTempDir $ \d -> do
    let dir = d </> "occupied"
    assertBool "the directory went up" =<< runUp (FS.dir (FS.Directory dir))
    writeFile (dir </> "undeclared.txt") "left behind\n"
    assertEqual "teardown of a non-empty directory fails" False =<< runDown (FS.dir (FS.Directory dir))
    assertBool "and leaves it standing" =<< doesDirectoryExist dir

-------------------------------------------------------------------------------

{- | The current process's own username\/group, so tests can declare "this
tree is owned by me" -- a chown any unprivileged test process is always
allowed to perform on files it already owns -- without needing root.
-}
selfOwnership :: IO (Text, Text)
selfOwnership = do
    user <- Text.pack <$> PosixUser.getEffectiveUserName
    gid <- PosixUser.getEffectiveGroupID
    group <- Text.pack . PosixUser.groupName <$> PosixUser.getGroupEntryForID gid
    pure (user, group)

ownedMissingDirIsFailure :: IO ()
ownedMissingDirIsFailure = withTempDir $ \d -> do
    (user, group) <- selfOwnership
    let owner = FS.FileOwnership (d </> "never-made") (Just user) (Just group) 0o755
    verdict <- FS.checkOwnership owner
    assertBool "missing directory is a Failure" (isFailure verdict)

{- | Before (I5)'s fix this used 'doesFileExist', which is 'False' for a
directory -- so a directory-shaped 'ownedFile' reported permanently
"missing", however many times 'up' ran.
-}
ownedDirectoryIsCheckable :: IO ()
ownedDirectoryIsCheckable = withTempDir $ \d -> do
    (user, group) <- selfOwnership
    let path = d </> "handed-over"
    createDirectory path
    let owner = FS.FileOwnership path (Just user) (Just group) 0o755
    assertBool "up succeeded" =<< runUp (FS.ownedFile owner)
    assertEqual "the directory now checks as Success" Success =<< FS.checkOwnership owner

{- | A rootfs handed to an unprivileged user has package-installed
subdirectories (etc\/ssh\/sshd_config.d, say) that only the top-level chown
used to reach. 'up' must walk the whole tree.
-}
ownedUpChownsDescendants :: IO ()
ownedUpChownsDescendants = withTempDir $ \d -> do
    (user, group) <- selfOwnership
    let top = d </> "rootfs-etc-ssh"
    let sub = top </> "sshd_config.d"
    createDirectoryIfMissing True sub
    writeFile (sub </> "99-salmon-test.conf") "# nothing\n"
    let owner = FS.FileOwnership top (Just user) (Just group) 0o755
    assertBool "up succeeded" =<< runUp (FS.ownedFile owner)
    assertEqual "the whole tree now checks as Success" Success =<< FS.checkOwnership owner

-- | 'ownedMode' is a statement about the directory entry itself, not a
-- recursive chmod -- a config file wanting 0644 and a host key wanting
-- 0600 underneath the same handed-over directory must not both end up at
-- whatever single mode the caller gave the top of the tree.
ownedModeNotAppliedToDescendants :: IO ()
ownedModeNotAppliedToDescendants = withTempDir $ \d -> do
    (user, group) <- selfOwnership
    let top = d </> "mode-scoped"
    let nested = top </> "keep-this-mode.conf"
    createDirectory top
    writeFile nested "unchanged\n"
    Posix.setFileMode nested 0o600
    let owner = FS.FileOwnership top (Just user) (Just group) 0o755
    assertBool "up succeeded" =<< runUp (FS.ownedFile owner)
    nestedMode <- (.&. 0o7777) . Posix.fileMode <$> Posix.getFileStatus nested
    assertEqual "the nested file's own mode survived untouched" 0o600 nestedMode

{- | A symlink under a handed-over tree is chowned itself
('setSymbolicLinkOwnerAndGroup'); its target is somebody else's business,
and a dangling one must not make the walk throw trying to stat through it.
-}
ownedTreeDoesNotFollowSymlinks :: IO ()
ownedTreeDoesNotFollowSymlinks = withTempDir $ \d -> do
    (user, group) <- selfOwnership
    let top = d </> "with-a-symlink"
    createDirectory top
    let link = top </> "dangling"
    createFileLink "/nonexistent-salmon-test-target" link
    let owner = FS.FileOwnership top (Just user) (Just group) 0o755
    assertBool "up succeeded despite the dangling symlink" =<< runUp (FS.ownedFile owner)
    assertBool "the symlink is still a symlink, not resolved/replaced" =<< pathIsSymbolicLink link
    assertEqual "and the tree checks as Success" Success =<< FS.checkOwnership owner

-------------------------------------------------------------------------------

isFailure :: CheckResult -> Bool
isFailure (Failure _) = True
isFailure _ = False

substr :: Text -> Text -> Bool
substr needle hay = C8.pack (show needle) `C8.isInfixOf` C8.pack (show hay)

-- | Only the file node: 'FS.filecontents' brings its enclosing directory
-- with it, and that one has no check of its own.
evals :: [Report Extension] -> [Text]
evals rs = [shorthand act | Eval act <- rs, shorthand act == "file-contents"]

skips :: [Report Extension] -> [Text]
skips rs = [shorthand act | Skip act <- rs, shorthand act == "file-contents"]

-------------------------------------------------------------------------------

scratchAt :: FilePath -> Op
scratchAt = FS.scratchDir . FS.Directory

-- | The customer's acceptance criterion, verbatim.
scratchAcceptance :: IO ()
scratchAcceptance = withTempDir $ \d -> do
    let dir = d </> "rig" </> "logs"
    assertBool "up succeeded" =<< runUp (scratchAt dir)
    createDirectoryIfMissing True (dir </> "nested")
    writeFile (dir </> "child.log") "written by a child process\n"
    writeFile (dir </> "nested" </> "app.pid") "4242\n"
    assertBool "down succeeded" =<< runDown (scratchAt dir)
    assertEqual "the directory is gone" False =<< doesDirectoryExist dir
    assertBool "its parent stays" =<< doesDirectoryExist (d </> "rig")
    assertBool "a second down also succeeds" =<< runDown (scratchAt dir)

scratchCheckAndIdempotentUp :: IO ()
scratchCheckAndIdempotentUp = withTempDir $ \d -> do
    let dir = d </> "scratch"
    before <- FS.checkScratchDir dir
    assertBool ("missing before up: " <> show before) (isFailure before)
    assertBool "up" =<< runUp (scratchAt dir)
    writeFile (dir </> "kept.log") "x\n"
    assertEqual "Success after up" Success =<< FS.checkScratchDir dir
    assertBool "a second up succeeds" =<< runUp (scratchAt dir)
    assertBool "and leaves the contents alone" =<< doesFileExist (dir </> "kept.log")

scratchRefusesPreExisting :: IO ()
scratchRefusesPreExisting = withTempDir $ \d -> do
    let dir = d </> "theirs"
    createDirectory dir
    writeFile (dir </> "precious") "not salmon's\n"
    assertEqual "up refuses to adopt it" False =<< runUp (scratchAt dir)
    assertEqual "down refuses to remove it" False =<< runDown (scratchAt dir)
    assertBool "the contents survive" =<< doesFileExist (dir </> "precious")
    assertEqual "and no claim was written" False =<< doesFileExist (dir </> FS.scratchClaimFile)

scratchRefusesCopiedClaim :: IO ()
scratchRefusesCopiedClaim = withTempDir $ \d -> do
    let dir = d </> "scratch"
    assertBool "up" =<< runUp (scratchAt dir)
    renameDirectory dir (d </> "moved-away")
    createDirectory dir
    copyFile (d </> "moved-away" </> FS.scratchClaimFile) (dir </> FS.scratchClaimFile)
    writeFile (dir </> "precious") "someone else's\n"
    assertEqual "down refuses: same path, same claim text, another inode" False =<< runDown (scratchAt dir)
    assertBool "the contents survive" =<< doesFileExist (dir </> "precious")

-- | What salmon wrote before: the device number, and not the claim's inode.
scratchOldClaim :: IO ()
scratchOldClaim = withTempDir $ \d -> do
    let dir = d </> "scratch"
        claimWith st dev = writeFile (dir </> FS.scratchClaimFile) $ unlines ["salmon-scratch-dir v1", "path " <> dir, "device " <> show dev, "inode " <> show (Posix.fileID st)]
    createDirectory dir
    st <- Posix.getSymbolicLinkStatus dir
    claimWith st (toInteger (Posix.deviceID st) + 1)
    assertEqual "down refuses another device's" False =<< runDown (scratchAt dir)
    claimWith st (toInteger (Posix.deviceID st))
    assertEqual "" Success =<< FS.checkScratchDir dir
    assertBool "down" =<< runDown (scratchAt dir)
    assertEqual "the directory is gone" False =<< doesDirectoryExist dir

scratchRefusesReplacedClaim :: IO ()
scratchRefusesReplacedClaim = withTempDir $ \d -> do
    let dir = d </> "scratch"
        claim = dir </> FS.scratchClaimFile
    assertBool "up" =<< runUp (scratchAt dir)
    copyFile claim (dir </> "copy")
    renameFile (dir </> "copy") claim
    assertEqual "down refuses" False =<< runDown (scratchAt dir)
    assertBool "and deletes nothing" =<< doesFileExist claim

scratchRenderingUnchanged :: IO ()
scratchRenderingUnchanged =
    assertEqual
        ""
        ( Just
            ( "scratch-directory"
            , mkRef "scratch-directory" ("/srv/x" :: FilePath)
            , "ensures /srv/x exists as a salmon-owned scratch directory"
            ,
                [ "create the directory and an ownership claim inside it"
                , "down removes the whole tree, only if the claim matches the directory's device and inode"
                , "never adopts a directory it did not create"
                ]
            )
        )
        (describe (scratchAt "/srv/x"))

{- | This test executable again, in a container of the machine's own
distribution: up, a restart after which the root filesystem has another device
number, then check and down.
-}
sandboxTests :: TestTree
sandboxTests =
    testCase "Filesystem.scratchDir is still salmon's own after a restart that changed the device number (Layer 2, podman)" $
        requireExecutable "podman" $
            ownImage >>= \image -> case image of
                Nothing -> skipped "this machine is neither Debian nor Ubuntu: no image shares its C library"
                Just img -> do
                    exe <- getExecutablePath
                    (probe, _, _) <- podman ["run", "--rm", "-v", exe <> ":/salmon-test:ro", img, "/salmon-test", "--help"]
                    if probe /= ExitSuccess
                        then skipped ("this executable does not start in " <> img)
                        else bracket (started (["-v", exe <> ":/salmon-test:ro"] <> [img])) discard (scenario img)
  where
    skipped why = hPutStrLn stderr ("SKIPPED: " <> why)
    podman args = readProcessWithExitCode "podman" args ""
    podmanOrDie args = do
        (code, out, err) <- podman args
        assertEqual ("podman " <> unwords args <> "\n" <> out <> err) ExitSuccess code
        pure (Text.unpack (Text.strip (Text.pack out)))
    started args = podmanOrDie (["run", "-d", "--init"] <> init args <> [last args, "sleep", "infinity"])
    discard c = podman ["rm", "-f", "-t", "0", c]

    scenario img c = do
        let device = podmanOrDie ["exec", c, "stat", "-c", "%d", "/srv"]
            inside script = podmanOrDie ["exec", c, "sh", "-c", script]
            claim = scratchChildDir </> FS.scratchClaimFile
            child what = podmanOrDie ["exec", "-e", "LANG=C.UTF-8", "-e", scratchChildEnv <> "=" <> what, c, "/salmon-test"]
        _ <- child "up"
        before <- device
        _ <- podmanOrDie ["stop", "-t", "0", c]
        -- a filesystem gets the first number that is free: others take it
        let restarted n = bracket (started [img]) discard $ \_ -> do
                _ <- podmanOrDie ["start", c]
                after <- device
                case () of
                    _
                        | after /= before -> do
                            assertEqual "check" "Success" =<< child "check"
                            -- the claim as it was before, which named the device: refused, and the reason for the change
                            _ <- inside ("cat " <> claim <> " > /srv/new; printf 'salmon-scratch-dir v1\\npath " <> scratchChildDir <> "\\ndevice " <> before <> "\\ninode %s\\n' $(stat -c %i " <> scratchChildDir <> ") > " <> claim)
                            old <- child "check"
                            assertBool old ("claim does not match" `isInfixOf` old)
                            _ <- inside ("cat /srv/new > " <> claim)
                            _ <- child "down"
                            assertEqual "what is left of it" "new" =<< podmanOrDie ["exec", c, "ls", "-A", "/srv"]
                        | n <= (0 :: Int) -> assertFailure ("the device number stayed " <> before)
                        | otherwise -> podmanOrDie ["stop", "-t", "0", c] >> restarted (n - 1)
        restarted 10

scratchChildEnv :: String
scratchChildEnv = "SALMON_TEST_SCRATCH_CHILD"

-- | Run the suite, unless this process is the child in 'sandboxTests'' container.
unlessScratchChild :: IO () -> IO ()
unlessScratchChild suite = do
    child <- lookupEnv scratchChildEnv
    case child of
        Nothing -> suite
        Just "check" -> print =<< FS.checkScratchDir scratchChildDir
        Just what -> do
            ok <- (if what == "up" then runUp else runDown) (scratchAt scratchChildDir)
            exitWith (if ok then ExitSuccess else ExitFailure 3)

scratchChildDir :: FilePath
scratchChildDir = "/srv/scratch"

scratchRefusesSymlinkPath :: IO ()
scratchRefusesSymlinkPath = withTempDir $ \d -> do
    let target = d </> "target"
    let link = d </> "link"
    createDirectory target
    writeFile (target </> "precious") "x\n"
    createDirectoryLink target link
    assertEqual "up refuses a symlink" False =<< runUp (scratchAt link)
    assertEqual "down refuses a symlink" False =<< runDown (scratchAt link)
    assertBool "the target survives" =<< doesFileExist (target </> "precious")
    -- a dangling symlink is not absence either
    let dangling = d </> "dangling"
    createDirectoryLink (d </> "nowhere") dangling
    assertEqual "up refuses a dangling symlink" False =<< runUp (scratchAt dangling)
    assertBool "which stays a symlink" =<< pathIsSymbolicLink dangling

scratchDoesNotFollowInnerSymlinks :: IO ()
scratchDoesNotFollowInnerSymlinks = withTempDir $ \d -> do
    let outside = d </> "outside"
    let dir = d </> "scratch"
    createDirectory outside
    writeFile (outside </> "precious") "x\n"
    assertBool "up" =<< runUp (scratchAt dir)
    createDirectoryLink outside (dir </> "points-out")
    assertBool "down" =<< runDown (scratchAt dir)
    assertEqual "the tree is gone" False =<< doesDirectoryExist dir
    assertBool "the symlink's target survives" =<< doesFileExist (outside </> "precious")

scratchRefusesMissingClaim :: IO ()
scratchRefusesMissingClaim = withTempDir $ \d -> do
    let dir = d </> "scratch"
    assertBool "up" =<< runUp (scratchAt dir)
    removeFile (dir </> FS.scratchClaimFile)
    writeFile (dir </> "something") "x\n"
    assertEqual "down refuses" False =<< runDown (scratchAt dir)
    assertBool "and deletes nothing" =<< doesFileExist (dir </> "something")

scratchPathRefusals :: IO ()
scratchPathRefusals = do
    let refused p = assertBool ("refused: " <> p) (FS.scratchPathRefusal p /= Nothing)
    mapM_ refused ["/", "/tmp", "/tmp/", "tmp/x", "", "/tmp/../etc/x", "/tmp/./x"]
    assertEqual "a nested absolute path is fine" Nothing (FS.scratchPathRefusal "/tmp/x")
    assertEqual "a deeper one too" Nothing (FS.scratchPathRefusal "/var/lib/rig/logs")

scratchRefusesHome :: IO ()
scratchRefusesHome = do
    home <- getHomeDirectory
    r <- FS.scratchPathRefusalIO home
    assertBool ("home refused: " <> home) (r /= Nothing)
    case FS.scratchPathRefusal home of
        Just _ -> pure () -- e.g. /root: already refused as top-level
        Nothing -> assertBool "home's parent refused" . (/= Nothing) =<< FS.scratchPathRefusalIO (takeDirectory home)

-- | Pins what 'FS.dir' renders, so adding a variant never changes it (a
-- changed representative restarts what stands on it).
dirRenderingUnchanged :: IO ()
dirRenderingUnchanged =
    case opAct (FS.dir (FS.Directory "/srv/x")) of
        Nothing -> assertBool "dir has an action" False
        Just act -> do
            assertEqual "shorthand" "directory" (shorthand act)
            assertEqual "help" "ensures /srv/x exists, including subdirs" (help (extension act))
            assertEqual "ref" (mkRef "directory" ("/srv/x" :: FilePath)) (ref (extension act))
            assertEqual
                "notes"
                [ "create dir recursively"
                , "does not delete contents of the directory"
                , "reapplies rather than parking under supervision; see supReapply"
                ]
                (notes (extension act))

-------------------------------------------------------------------------------
-- Ownership at creation (L2 of specs/multi-user-privilege-separation.md)

describe :: Op -> Maybe (Text, Ref, Text, [Text])
describe o = fmap (\act -> (shorthand act, ref (extension act), help (extension act), notes (extension act))) (opAct o)

keyOf :: (Text, Ref, Text, [Text]) -> (Text, Ref, Text)
keyOf (a, b, c, _) = (a, b, c)

notesOf :: (Text, Ref, Text, [Text]) -> [Text]
notesOf (_, _, _, n) = n

-- | The node's notes end with the ownership's (the dir) or carry them just
-- before the content hash (the file).
endsWith :: [Text] -> [Text] -> Bool
endsWith suffix xs = suffix `isSuffixOf` filter (not . Text.isPrefixOf "content-hash: ") xs

predecessorRefs :: Op -> [Ref]
predecessorRefs o = [ref (extension act) | p <- toList (runIdentity o.predecessors), Just act <- [opAct p]]

genPath :: Gen FilePath
genPath = do
    segs <- listOf1 (listOf1 (elements "abcxyz-_."))
    pure ("/" <> foldr1 (\a b -> a <> "/" <> b) segs)

genBody :: Gen Text
genBody = Text.pack <$> listOf (elements "ab\n=#")

genOwnership :: Gen FS.Ownership
genOwnership =
    FS.Ownership
        <$> oneof [pure Nothing, Just . Text.pack <$> listOf1 (elements "abpostgres-_")]
        <*> oneof [pure Nothing, Just . Text.pack <$> listOf1 (elements "abpostgres-_")]
        <*> oneof [pure Nothing, Just <$> elements [0o400, 0o600, 0o640, 0o644, 0o700, 0o750, 0o755, 0o2770]]

-- | 'filecontents' as it rendered before 'FS.filecontentsWith' existed.
filecontentsRenderingUnchanged :: IO ()
filecontentsRenderingUnchanged =
    assertEqual
        ""
        ( Just
            ( "file-contents"
            , mkRef "file-contents" ("/srv/x/a.conf" :: FilePath)
            , "writes /srv/x/a.conf with some contents"
            , ["depends on the enclosing directory", "content-hash: " <> FS.hashBytes "hello\n"]
            )
        )
        (describe (FS.filecontents (contentsAt "/srv/x/a.conf" "hello\n")))

modeOf :: FilePath -> IO FileMode
modeOf p = (.&. 0o7777) . Posix.fileMode <$> Posix.getSymbolicLinkStatus p

selfOwned :: Maybe FileMode -> IO FS.Ownership
selfOwned m = do
    (user, group) <- selfOwnership
    pure (FS.Ownership (Just user) (Just group) m)

assertSelfOwned :: FilePath -> IO ()
assertSelfOwned p = do
    st <- Posix.getSymbolicLinkStatus p
    uid <- PosixUser.getEffectiveUserID
    gid <- PosixUser.getEffectiveGroupID
    assertEqual "owner" uid (Posix.fileOwner st)
    assertEqual "group" gid (Posix.fileGroup st)

dirWithCreates :: IO ()
dirWithCreates = withTempDir $ \d -> do
    -- 0777: any usual umask (022, 002) narrows a plain mkdir. The umask is
    -- not set here: it is process-wide and the suite runs groups in parallel.
    o <- selfOwned (Just 0o777)
    let path = d </> "a" </> "leaf"
    assertBool "missing before up" . isFailure =<< FS.checkDirOwnership o path
    assertBool "up succeeded" =<< runUp (FS.dirWith o (FS.Directory path))
    assertEqual "exact mode, past the umask" 0o777 =<< modeOf path
    assertSelfOwned path
    assertEqual "check" Success =<< FS.checkDirOwnership o path

dirWithFixesExisting :: IO ()
dirWithFixesExisting = withTempDir $ \d -> do
    o <- selfOwned (Just 0o710)
    let path = d </> "there"
    createDirectory path
    Posix.setFileMode path 0o755
    assertBool "wrong mode is a Failure" . isFailure =<< FS.checkDirOwnership o path
    assertBool "up succeeded" =<< runUp (FS.dirWith o (FS.Directory path))
    assertEqual "mode set" 0o710 =<< modeOf path
    assertEqual "check" Success =<< FS.checkDirOwnership o path

dirWithRefusesSymlink :: IO ()
dirWithRefusesSymlink = withTempDir $ \d -> do
    o <- selfOwned (Just 0o700)
    let target = d </> "target"
        link = d </> "link"
    createDirectory target
    Posix.setFileMode target 0o755
    createDirectoryLink target link
    assertBool "a symlink is not a directory for the check" . isFailure =<< FS.checkDirOwnership o link
    ok <- runUp (FS.dirWith o (FS.Directory link))
    assertBool "up refused" (not ok)
    assertEqual "target untouched" 0o755 =<< modeOf target

fileWithReadOnly :: IO ()
fileWithReadOnly = withTempDir $ \d -> do
    o <- selfOwned (Just 0o400)
    let fc = contentsAt (d </> "secret") "s3cr3t\n"
    first <- runUpCapturing (FS.filecontentsWith o fc)
    assertEqual "written" ["file-contents"] (evals first)
    assertEqual "mode" 0o400 =<< modeOf (d </> "secret")
    assertSelfOwned (d </> "secret")
    assertEqual "bytes" "s3cr3t\n" =<< C8.readFile (d </> "secret")
    assertEqual "check" Success =<< FS.checkFileContentsWith o fc
    second <- runUpCapturing (FS.filecontentsWith o fc)
    assertEqual "skipped" ["file-contents"] (skips second)
    -- and new contents replace a file nobody may write to
    assertBool "rewrite" =<< runUp (FS.filecontentsWith o (contentsAt (d </> "secret") "other\n"))
    assertEqual "new bytes" "other\n" =<< C8.readFile (d </> "secret")
    assertEqual "mode kept" 0o400 =<< modeOf (d </> "secret")

fileWithPastUmask :: IO ()
fileWithPastUmask = withTempDir $ \d -> do
    -- as in dirWithCreates: 0666 is what any usual umask narrows.
    o <- selfOwned (Just 0o666)
    assertBool "up succeeded" =<< runUp (FS.filecontentsWith o (contentsAt (d </> "shared.conf") "x\n"))
    assertEqual "exact mode, past the umask" 0o666 =<< modeOf (d </> "shared.conf")

fileWithModeDrift :: IO ()
fileWithModeDrift = withTempDir $ \d -> do
    o <- selfOwned (Just 0o640)
    let path = d </> "script.sql"
        fc = contentsAt path "select 1;\n"
    assertBool "up" =<< runUp (FS.filecontentsWith o fc)
    Posix.setFileMode path 0o644
    verdict <- FS.checkFileContentsWith o fc
    assertBool "drift is a Failure" (isFailure verdict)
    assertBool "and does not quote the contents" (not (substr "select" (Text.pack (show verdict))))
    reports <- runUpCapturing (FS.filecontentsWith o fc)
    assertEqual "rewritten" ["file-contents"] (evals reports)
    assertEqual "mode restored" 0o640 =<< modeOf path

fileWithKeepsMode :: IO ()
fileWithKeepsMode = withTempDir $ \d -> do
    o <- selfOwned Nothing
    let path = d </> "key"
    writeFile path "old\n"
    Posix.setFileMode path 0o600
    assertBool "up" =<< runUp (FS.filecontentsWith o (contentsAt path "new\n"))
    assertEqual "bytes" "new\n" =<< C8.readFile path
    assertEqual "mode kept" 0o600 =<< modeOf path

fileWithReplacesSymlink :: IO ()
fileWithReplacesSymlink = withTempDir $ \d -> do
    o <- selfOwned (Just 0o600)
    let target = d </> "elsewhere"
        path = d </> "conf"
    writeFile target "theirs\n"
    Posix.setFileMode target 0o644
    createFileLink target path
    assertBool "up" =<< runUp (FS.filecontentsWith o (contentsAt path "ours\n"))
    assertBool "no longer a symlink" . not =<< pathIsSymbolicLink path
    assertEqual "ours" "ours\n" =<< C8.readFile path
    assertEqual "target bytes untouched" "theirs\n" =<< C8.readFile target
    assertEqual "target mode untouched" 0o644 =<< modeOf target

fileWithClearsTemp :: IO ()
fileWithClearsTemp = withTempDir $ \d -> do
    o <- selfOwned (Just 0o600)
    let path = d </> "f"
    writeFile (FS.ownedTempPath path) "stale, from an interrupted up\n"
    assertBool "up" =<< runUp (FS.filecontentsWith o (contentsAt path "fresh\n"))
    assertEqual "fresh" "fresh\n" =<< C8.readFile path
    assertBool "no temporary file left" . not =<< doesFileExist (FS.ownedTempPath path)

fileWithFailureLeavesOld :: IO ()
fileWithFailureLeavesOld = withTempDir $ \d -> do
    let path = d </> "f"
        o = FS.Ownership (Just "salmon-no-such-user-for-tests") Nothing (Just 0o600)
    writeFile path "old\n"
    ok <- runUp (FS.filecontentsWith o (contentsAt path "new\n"))
    assertBool "up failed" (not ok)
    assertEqual "old bytes" "old\n" =<< C8.readFile path
    assertBool "no temporary file left" . not =<< doesFileExist (FS.ownedTempPath path)

-- | 'FS.fileCopy' as it rendered before 'FS.fileCopyWith' existed.
fileCopyRenderingUnchanged :: IO ()
fileCopyRenderingUnchanged = do
    assertEqual
        ""
        (Just ("file-copy", mkRef "file-copy" ("/srv/a.sql" :: FilePath, "/opt/x/a.sql" :: FilePath), "copies /srv/a.sql /opt/x/a.sql", []))
        (describe (FS.fileCopy "/srv/a.sql" "/opt/x/a.sql"))
    assertEqual "stands on its directory" [mkRef "directory" ("/opt/x" :: FilePath)] (predecessorRefs (FS.fileCopy "/srv/a.sql" "/opt/x/a.sql"))

fileCopyWithLifecycle :: IO ()
fileCopyWithLifecycle = withTempDir $ \d -> do
    (_, group) <- selfOwnership
    let o = FS.Ownership Nothing (Just group) (Just 0o640)
        src = d </> "001.sql"
        tgt = d </> "admin" </> "001.sql"
        node = FS.fileCopyWith o src tgt
        checkNow = maybe (pure Unknown) (check . extension) (opAct node)
    C8.writeFile src "select 1;\n"
    Posix.setFileMode src 0o644
    assertBool "missing before up" . isFailure =<< checkNow
    assertBool "up" =<< runUp node
    assertEqual "bytes" "select 1;\n" =<< C8.readFile tgt
    assertEqual "mode" 0o640 =<< modeOf tgt
    assertSelfOwned tgt
    assertEqual "check after up" Success =<< checkNow
    reports <- runUpCapturing node
    assertEqual "a second pass skips it" [] [shorthand act | Eval act <- reports, shorthand act == "file-copy"]
    assertEqual "and says so" ["file-copy"] [shorthand act | Skip act <- reports, shorthand act == "file-copy"]
    Posix.setFileMode tgt 0o644
    assertBool "a widened mode is a Failure" . isFailure =<< checkNow
    assertBool "up again" =<< runUp node
    assertEqual "mode restored" 0o640 =<< modeOf tgt
    C8.writeFile src "select 2;\n"
    assertBool "a changed source is a Failure" . isFailure =<< checkNow
    assertBool "up copies it" =<< runUp node
    assertEqual "new bytes" "select 2;\n" =<< C8.readFile tgt
    assertBool "down" =<< runDown node
    assertEqual "the copy is gone" False =<< doesFileExist tgt
    assertBool "the source is left" =<< doesFileExist src
    assertBool "a second down succeeds" =<< runDown node

fileCopyWithMissingSource :: IO ()
fileCopyWithMissingSource = withTempDir $ \d -> do
    (_, group) <- selfOwnership
    let o = FS.Ownership Nothing (Just group) (Just 0o640)
        tgt = d </> "target"
    C8.writeFile tgt "left over\n"
    verdict <- maybe (pure Success) (check . extension) (opAct (FS.fileCopyWith o (d </> "absent") tgt))
    assertEqual "" Unknown verdict

{- | Feature 7d6a4d9b: a 'FS.fileCopy' or 'FS.fileCopyWith' whose target is
its source (the same path, a differently spelled one, or a symlink to it)
leaves the file on @down@; @Postgres.adminScript@ declared such a copy for
an absolute script path, and its @down@ deleted the source.
-}
fileCopyOntoSourceKeepsSource :: IO ()
fileCopyOntoSourceKeepsSource = withTempDir $ \d -> do
    let src = d </> "script.sql"
        link = d </> "link.sql"
        other = d </> "other.sql"
    C8.writeFile src "select 1;\n"
    Posix.createSymbolicLink src link
    downOf (FS.fileCopy src src)
    assertBool "the source is left" =<< doesFileExist src
    downOf (FS.fileCopyWith (FS.Ownership Nothing Nothing (Just 0o640)) src src)
    assertBool "the source is left" =<< doesFileExist src
    downOf (FS.fileCopy src (d </> "." </> "script.sql"))
    assertBool "the source is left" =<< doesFileExist src
    downOf (FS.fileCopy link src)
    assertBool "the file behind the link is left" =<< doesFileExist src
    C8.writeFile other "select 2;\n"
    downOf (FS.fileCopy src other)
    assertEqual "the copy is gone" False =<< doesFileExist other
    assertBool "its source is left" =<< doesFileExist src
  where
    -- the copy node's own down: a run down of the whole graph also takes
    -- down the enclosing directory, which fails here as it is not empty
    downOf o = maybe (assertBool "a copy node" False) (down . extension) (opAct o)

{- | Feature 9661fa9d: the @up@ of 'FS.fileCopy' and 'FS.fileCopyWith'
throws 'FS.CopyOntoSource' when the target is the source (the same path, a
differently spelled one, a symlink either way), before touching it: the
bytes and the mode stay what they were, and the error names both paths.
-}
fileCopyOntoSourceRefusedOnUp :: IO ()
fileCopyOntoSourceRefusedOnUp = withTempDir $ \d -> do
    let src = d </> "script.sql"
        link = d </> "link.sql"
        owned = FS.Ownership Nothing Nothing (Just 0o640)
    C8.writeFile src "select 1;\n"
    Posix.setFileMode src 0o644
    Posix.createSymbolicLink src link
    let cases =
            [ ("same path", src, src)
            , ("differently spelled", src, d </> "." </> "script.sql")
            , ("target is a symlink to the source", src, link)
            , ("source is a symlink to the target", link, src)
            ]
    let refused what a b o = do
            r <- try (upOf o)
            case r of
                Left e@(FS.CopyOntoSource ea eb) -> do
                    assertEqual (what <> ": the error carries both paths") (a, b) (ea, eb)
                    assertBool (what <> ": the message names the source") (a `isInfixOf` show e)
                    assertBool (what <> ": the message names the target") (b `isInfixOf` show e)
                Right () -> assertBool (what <> ": up refused") False
            assertEqual (what <> ": bytes untouched") "select 1;\n" =<< C8.readFile src
            assertEqual (what <> ": mode untouched") 0o644 =<< modeOf src
    mapM_
        ( \(what, a, b) -> do
            refused (what <> ", fileCopy") a b (FS.fileCopy a b)
            refused (what <> ", fileCopyWith") a b (FS.fileCopyWith owned a b)
        )
        cases
    assertBool "the symlink is still a symlink" =<< pathIsSymbolicLink link

{- | A target hard-linked to the source shares its device and inode: @up@
refuses it, and @down@ leaves it (before, @down@ unlinked the target, which
kept the source's other name; on a bind mount it deleted the source).
-}
fileCopyOntoHardLinkRefused :: IO ()
fileCopyOntoHardLinkRefused = withTempDir $ \d -> do
    let src = d </> "script.sql"
        hard = d </> "hard.sql"
    C8.writeFile src "select 1;\n"
    Posix.createLink src hard
    r <- try (upOf (FS.fileCopy src hard))
    case r of
        Left (FS.CopyOntoSource _ _) -> pure ()
        Right () -> assertBool "up refused the hard link" False
    r' <- try (upOf (FS.fileCopyWith (FS.Ownership Nothing Nothing (Just 0o600)) src hard))
    case r' of
        Left (FS.CopyOntoSource _ _) -> pure ()
        Right () -> assertBool "fileCopyWith's up refused the hard link" False
    st <- Posix.getFileStatus src
    assertEqual "still two names for one inode" 2 (Posix.linkCount st)
    downOfNode (FS.fileCopy src hard)
    assertBool "down left the hard link" =<< doesFileExist hard
    assertBool "and the source" =<< doesFileExist src

-- | The refusal is only for the same file: a copy between distinct files, or
-- onto an absent target, goes up as before.
fileCopyDistinctStillCopies :: IO ()
fileCopyDistinctStillCopies = withTempDir $ \d -> do
    let src = d </> "script.sql"
        other = d </> "other.sql"
    C8.writeFile src "select 1;\n"
    upOf (FS.fileCopy src other)
    assertEqual "copied onto an absent target" "select 1;\n" =<< C8.readFile other
    C8.writeFile src "select 2;\n"
    upOf (FS.fileCopy src other)
    assertEqual "copied onto an existing distinct file" "select 2;\n" =<< C8.readFile other

-- | A copy node's own @up@ / @down@, without its enclosing directory.
upOf :: Op -> IO ()
upOf o = maybe (assertBool "a copy node" False) (up . extension) (opAct o)

downOfNode :: Op -> IO ()
downOfNode o = maybe (assertBool "a copy node" False) (down . extension) (opAct o)
