{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE TypeSynonymInstances #-}

module Salmon.Builtin.Nodes.Filesystem where

import Salmon.Op.KeptAtShutdown (keptAtShutdown)
import Salmon.Builtin.Extension
import Salmon.Op.Ref

import qualified Data.Aeson as Aeson
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Base64.URL as Base64.URL
import qualified Data.ByteString.Char8 as C8
import qualified Data.ByteString.Lazy as LBytestring
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Crypto.Hash.SHA256 as SHA256
import Data.Bits ((.&.))
import Control.Exception (Exception, IOException, bracket, finally, onException, throwIO, try)
import Foreign.Ptr (castPtr)
import Control.Monad (forM_, unless, when)
import Data.Maybe (catMaybes, fromMaybe, isNothing)
import System.IO.Error (isAlreadyExistsError)
import Data.List (isPrefixOf)
import System.IO.Error (isDoesNotExistError)
import Data.Time (defaultTimeLocale, formatTime, getCurrentTime)
import Numeric (showOct)
import qualified System.Posix.Files as Posix
import qualified System.Posix.Directory as PosixDir
import qualified System.Posix.IO as PosixIO
import qualified System.Posix.Types as Posix
import qualified System.Posix.User as PosixUser
import GHC.TypeLits (Symbol)
import Salmon.Actions.UpDown (CheckResult (..), skipIfDirectoryIsMissing)
import Salmon.Op.OpGraph (OpGraph (..), inject)
import Salmon.Op.Supervision (defaultSupervision, supReapply, supervised)
import Salmon.Op.Track
import System.Directory
import System.FilePath

newtype Directory = Directory {directoryPath :: FilePath}
    deriving (Eq, Ord, Show)

{- | (R9). No 'check', by design rather than by omission: there is nothing
about a directory's existence worth a separate question, since
'createDirectoryIfMissing' already costs about what 'doesDirectoryExist'
would. So this declares 'Salmon.Op.Supervision.supReapply' instead — under
@run serve@ a tending machine for this node re-runs @up@ on the adaptive
delay rather than parking, which is what makes a directory removed behind
salmon's back come back on its own. Under a one-shot @run up@\/@run down@
this changes nothing at all: the field is read only by
"Salmon.Actions.Upkeep", and the check still answers
'Salmon.Actions.UpDown.Immaterial' either way.

This is the node 'Salmon.Op.Supervision.supReapply' was written for — see
its haddock for why almost nothing else in this tree should set it.
-}
dir :: Directory -> Op
dir directory =
    op "directory" nodeps $ \actions ->
        actions
            { help = Text.pack $ "ensures " <> path <> " exists, including subdirs"
            , notes =
                [ "create dir recursively"
                , "does not delete contents of the directory"
                , "reapplies rather than parking under supervision; see supReapply"
                ]
            , ref = mkRef "directory" path
            , up = createDirectoryIfMissing True path
            , -- same reasoning as 'filecontents': an absent directory is
              -- this node's effect being absent. A *non-empty* one still
              -- throws, which is a real signal (something in it was not
              -- declared, or did not go down).
              down = removeDirectoryIfPresent path
            , dynamics = [supervised defaultSupervision{supReapply = True}]
            }
  where
    path :: FilePath
    path = directory.directoryPath

{- | Who a path created by 'dirWith' or 'filecontentsWith' belongs to, and
its permission bits, set /at creation/ rather than by a later node.

Every field is optional and 'Nothing' means "this node does not set it".
'noOwnership' (all three 'Nothing') is exactly 'dir' and 'filecontents':
same @ref@, @help@, @notes@, @check@, @up@ and @down@.

User and group are names, resolved on the target at @up@\/@check@ time,
the same as 'FileOwnership'; they are not "Salmon.Builtin.Nodes.User"'s
@Owner@ because that module imports this one. Setting an owner other than
the process's own needs root (or @CAP_CHOWN@), as any @chown@ does; @up@
throws otherwise.
-}
data Ownership = Ownership
    { ownershipUser :: Maybe Text.Text
    , ownershipGroup :: Maybe Text.Text
    , ownershipMode :: Maybe Posix.FileMode
    -- ^ the permission bits, e.g. @0o640@; compared against
    -- 'permissionBits' of what is on disk.
    }
    deriving (Eq, Ord, Show)

-- | Sets nothing: 'dirWith' and 'filecontentsWith' of this are 'dir' and
-- 'filecontents'.
noOwnership :: Ownership
noOwnership = Ownership Nothing Nothing Nothing

-- | The notes an 'Ownership' adds to its node, so a re-declaration that
-- changes only the owner or the mode is a changed representative
-- ('Salmon.Op.Dag.sameRepresentative' reads notes). Empty for 'noOwnership'.
ownershipNotes :: Ownership -> [Text.Text]
ownershipNotes o =
    catMaybes
        [ ("owner " <>) <$> o.ownershipUser
        , ("group " <>) <$> o.ownershipGroup
        , (\m -> Text.pack ("mode " <> showOctalMode m)) <$> o.ownershipMode
        ]

{- | 'dir' whose leaf directory is created with an owner and mode
('Ownership'), never with the process's defaults first and fixed up later.

The leaf is made with @mkdir(path, mode)@ (the umask can only narrow it),
then opened with @O_DIRECTORY|O_NOFOLLOW@ and given its owner and then its
exact mode through that descriptor (@fchown@, then @fchmod@, since a
@chown@ may clear set-id bits). Until then the directory is the process's
own and no wider than wanted, and nothing salmon declares inside it exists
yet (it stands on this node). An existing directory gets the same
@fchown@\/@fchmod@, so @up@ is a set, not a create-only. A symlink at the
path is refused ('O_NOFOLLOW'), where 'dir' follows it: chowning through a
link is how a path someone else controls gets salmon's privileges. Missing
parents are created as 'dir' creates them, with the process's defaults;
only the leaf is set.

Same 'ref' as 'dir' (the effect site is the path), so turning a 'dir' into
a 'dirWith' is a changed representative of the same node, not a teardown of
the old one; the 'ownershipNotes' are what make it a change. Unlike 'dir'
it has a real @check@ (a directory, with the wanted owner and mode), so it
does not declare 'supReapply'. @down@ is 'dir''s: remove it if empty.
'noOwnership' gives 'dir' itself.
-}
dirWith :: Ownership -> Directory -> Op
dirWith ownership directory
    | ownership == noOwnership = dir directory
    | otherwise =
        op "directory" nodeps $ \actions ->
            actions
                { help = Text.pack $ "ensures " <> path <> " exists, including subdirs"
                , notes =
                    [ "create dir recursively"
                    , "does not delete contents of the directory"
                    , "the leaf is created with its owner and mode"
                    ]
                        <> ownershipNotes ownership
                , ref = mkRef "directory" path
                , check = checkDirOwnership ownership path
                , up = createDirWith ownership path
                , down = removeDirectoryIfPresent path
                }
  where
    path :: FilePath
    path = directory.directoryPath

{- | 'dirWith' for a directory a node hands to another identity to write
into (a build's output directory, a clone directory), which __re-owns the
tree already under it__: what is there becomes the account's too, so a
build or a pull run as that account can replace it.

Everything 'dirWith' does to the leaf (created with its owner and mode, set
through a descriptor opened @O_NOFOLLOW@, so a symlink at the path is
refused), then, through that same descriptor, every entry under it whose
owner (or group, when one is set) differs is given the wanted owner and
group. Only owner and group: each entry keeps its own mode (a @chown@ does
clear set-id bits, as @chown -R@ does). The walk stays inside the declared
directory:

* every entry is named relative to its parent's descriptor; a symlink is
  re-owned itself (@lchown@), never followed, and never descended into; a
  directory is opened @O_DIRECTORY|O_NOFOLLOW@ before it is descended into,
  so one swapped for a link while walking is not entered;
* a directory on another filesystem than the leaf (a mount point under it)
  is not entered, and @up@ throws 'ForeignTree' naming it;
* a non-directory with more than one hard link that needs re-owning is
  left alone and @up@ throws 'ForeignTree' naming it: its other names may
  be outside the directory, and changing the inode changes them too.

A path that is @.@ or @/@ once normalised is refused outright (a bundle
target with no directory part would otherwise hand over salmon's working
directory), by @check@ as a 'Failure' and by @up@ with 'ForeignTree'.
@check@ is the leaf's ('checkDirOwnership'), then the first entry under it
of another owner or group, by @lstat@ ('checkTreeOwnership'); it walks the
whole tree (it stops at the first mismatch), a stat per entry. Linux only:
the walk lists a directory through @\/proc\/self\/fd@.

Opt-in, and what it hands over is everything under the path: declare it on
a directory only that account's outputs go to, not one shared with other
nodes or holding what root runs and the account should not replace.

Same 'ref' as 'dir' and 'dirWith'; one more note than 'dirWith', so a
'dirWith' and this on one path are a 'Conflicting' pair, not a merge.
'noOwnership' gives 'dir' itself.
-}
ownedOutputDir :: Ownership -> Directory -> Op
ownedOutputDir ownership directory
    | ownership == noOwnership = dir directory
    | otherwise =
        op "directory" nodeps $ \actions ->
            actions
                { help = Text.pack $ "ensures " <> path <> " exists, including subdirs"
                , notes =
                    [ "create dir recursively"
                    , "does not delete contents of the directory"
                    , "the leaf is created with its owner and mode"
                    , ownedOutputDirNote
                    ]
                        <> ownershipNotes ownership
                , ref = mkRef "directory" path
                , check = checkOwnedOutputDir ownership path
                , up = createOwnedOutputDir ownership path
                , down = removeDirectoryIfPresent path
                }
  where
    path :: FilePath
    path = directory.directoryPath

-- | The note that tells an 'ownedOutputDir' from a 'dirWith'.
ownedOutputDirNote :: Text.Text
ownedOutputDirNote = "re-owns the existing tree under it, never following a symlink"

-- | Why 'ownedOutputDir' would not hand over a directory, or an entry under
-- it: the declared path, and the reason.
data ForeignTree = ForeignTree FilePath Text.Text
    deriving (Show)

instance Exception ForeignTree

-- | 'ownedOutputDir''s refusal of the path itself, if any.
forbiddenOutputDir :: FilePath -> Maybe Text.Text
forbiddenOutputDir path
    | normalise path `elem` ["", ".", "./", "/"] = Just ("will not hand over " <> Text.pack path)
    | otherwise = Nothing

-- | 'ownedOutputDir''s @check@: the refusal, the leaf ('checkDirOwnership'),
-- then the first entry under it of another owner or group.
checkOwnedOutputDir :: Ownership -> FilePath -> IO CheckResult
checkOwnedOutputDir ownership path =
    case forbiddenOutputDir path of
        Just reason -> pure (Failure reason)
        Nothing -> do
            leaf <- checkDirOwnership ownership path
            case leaf of
                Success -> do
                    wantedUid <- traverse lookupUid ownership.ownershipUser
                    wantedGid <- traverse lookupGid ownership.ownershipGroup
                    maybe Success (Failure . ("to re-own: " <>)) <$> checkTreeOwnership wantedUid wantedGid path
                other -> pure other

-- | 'ownedOutputDir''s @up@: 'dirWith''s, then 'reownTree' through the
-- leaf's descriptor.
createOwnedOutputDir :: Ownership -> FilePath -> IO ()
createOwnedOutputDir ownership path = do
    forM_ (forbiddenOutputDir path) (throwIO . ForeignTree path)
    wantedUid <- traverse lookupUid ownership.ownershipUser
    wantedGid <- traverse lookupGid ownership.ownershipGroup
    withOwnedLeaf ownership path (reownTree wantedUid wantedGid path)

{- | Re-owns every entry under an open directory whose owner or group
differs from the wanted one, as 'ownedOutputDir' describes: names are
resolved against their parent's descriptor (listed and @lstat@ed through
@\/proc\/self\/fd\/N@, re-owned with @lchown@, directories opened
@O_DIRECTORY|O_NOFOLLOW@ and re-owned with @fchown@), never across a
filesystem, never a hard-linked non-directory. An entry gone meanwhile is
skipped.
-}
reownTree :: Maybe Posix.UserID -> Maybe Posix.GroupID -> FilePath -> Posix.Fd -> IO ()
reownTree wantedUid wantedGid declared rootFd = do
    rootDev <- Posix.deviceID <$> Posix.getFdStatus rootFd
    walk rootDev declared rootFd
  where
    uid = fromMaybe (-1) wantedUid
    gid = fromMaybe (-1) wantedGid
    differs st =
        maybe False (/= Posix.fileOwner st) wantedUid
            || maybe False (/= Posix.fileGroup st) wantedGid
    refuse = throwIO . ForeignTree declared . Text.pack
    dirFlags = PosixIO.defaultFileFlags{PosixIO.directory = True, PosixIO.nofollow = True, PosixIO.cloexec = True}
    walk rootDev shown fd = do
        let here = "/proc/self/fd" </> show fd
        names <- listDirectory here
        forM_ names $ \name -> do
            found <- try (Posix.getSymbolicLinkStatus (here </> name))
            case found of
                Left e
                    | isDoesNotExistError e -> pure ()
                    | otherwise -> ioError e
                Right st
                    | Posix.isDirectory st -> do
                        opened <- try (PosixIO.openFdAt (Just fd) name PosixIO.ReadOnly dirFlags)
                        case opened of
                            -- gone, or no longer a directory (a link now): not entered
                            Left (_ :: IOException) -> pure ()
                            Right child -> flip finally (PosixIO.closeFd child) $ do
                                cst <- Posix.getFdStatus child
                                when (Posix.deviceID cst /= rootDev) $
                                    refuse ((shown </> name) <> " is on another filesystem: not entered")
                                when (differs cst) $ Posix.setFdOwnerAndGroup child uid gid
                                walk rootDev (shown </> name) child
                    | differs st -> do
                        when (not (Posix.isSymbolicLink st) && Posix.linkCount st > 1) $
                            refuse ((shown </> name) <> " has " <> show (Posix.linkCount st) <> " hard links: not re-owned")
                        Posix.setSymbolicLinkOwnerAndGroup (here </> name) uid gid
                    | otherwise -> pure ()

-- | 'dirWith''s @up@.
createDirWith :: Ownership -> FilePath -> IO ()
createDirWith ownership path = withOwnedLeaf ownership path (const (pure ()))

-- | Creates the leaf (missing parents with the process's defaults), opens
-- it @O_DIRECTORY|O_NOFOLLOW@, sets its 'Ownership' through that
-- descriptor, then hands the descriptor on.
withOwnedLeaf :: Ownership -> FilePath -> (Posix.Fd -> IO a) -> IO a
withOwnedLeaf ownership path k = do
    createDirectoryIfMissing True (takeDirectory path)
    made <- try (PosixDir.createDirectory path (fromMaybe 0o777 ownership.ownershipMode))
    case made of
        Left e | not (isAlreadyExistsError e) -> ioError e
        _ -> pure ()
    let flags = PosixIO.defaultFileFlags{PosixIO.directory = True, PosixIO.nofollow = True, PosixIO.cloexec = True}
    bracket (PosixIO.openFd path PosixIO.ReadOnly flags) PosixIO.closeFd $ \fd ->
        applyOwnershipFd ownership fd >> k fd

-- | @fchown@ then @fchmod@, each only when asked for.
applyOwnershipFd :: Ownership -> Posix.Fd -> IO ()
applyOwnershipFd ownership fd = do
    unless (isNothing ownership.ownershipUser && isNothing ownership.ownershipGroup) $ do
        uid <- maybe (pure (-1)) lookupUid ownership.ownershipUser
        gid <- maybe (pure (-1)) lookupGid ownership.ownershipGroup
        Posix.setFdOwnerAndGroup fd uid gid
    forM_ ownership.ownershipMode (Posix.setFdMode fd)

-- | 'dirWith''s @check@: the path is a directory (by @lstat@, so not a
-- symlink to one) with the wanted owner, group and mode.
checkDirOwnership :: Ownership -> FilePath -> IO CheckResult
checkDirOwnership ownership path = do
    st <- try (Posix.getSymbolicLinkStatus path) :: IO (Either IOException Posix.FileStatus)
    case st of
        Left _ -> pure (Failure ("missing: " <> Text.pack path))
        Right s
            | not (Posix.isDirectory s) -> pure (Failure ("not a directory: " <> Text.pack path))
            | otherwise -> maybe Success Failure <$> ownershipMismatch ownership path s

-- | The first way @st@ differs from what 'Ownership' asks for, if any.
ownershipMismatch :: Ownership -> FilePath -> Posix.FileStatus -> IO (Maybe Text.Text)
ownershipMismatch ownership path st = do
    wantedUid <- traverse lookupUid ownership.ownershipUser
    wantedGid <- traverse lookupGid ownership.ownershipGroup
    let actualMode = Posix.fileMode st .&. permissionBits
    pure $ case () of
        _
            | Just m <- ownership.ownershipMode
            , m /= actualMode ->
                Just (Text.pack $ path <> " is " <> showOctalMode actualMode <> ", wanted " <> showOctalMode m)
            | maybe False (/= Posix.fileOwner st) wantedUid -> Just ("wrong owner: " <> Text.pack path)
            | maybe False (/= Posix.fileGroup st) wantedGid -> Just ("wrong group: " <> Text.pack path)
            | otherwise -> Nothing

{- | Like 'dir', except 'down' renames the directory to a timestamped suffix
instead of deleting it, for a directory whose contents are worth keeping
around after teardown rather than losing (e.g. retired certificate material —
see "Salmon.Builtin.Nodes.Certificates"). Idempotent the same way every other
@down@ is: a directory already gone is left alone rather than erroring.
-}
retainedDir :: Directory -> Op
retainedDir directory =
    op "retained-directory" nodeps $ \actions ->
        actions
            { help = Text.pack $ "ensures " <> path <> " exists, including subdirs"
            , notes =
                [ "create dir recursively"
                , "does not delete contents of the directory"
                , "down renames the directory to a timestamped suffix instead of deleting it"
                , "reapplies rather than parking under supervision; see supReapply"
                ]
            , ref = mkRef "retained-directory" path
            , up = createDirectoryIfMissing True path
            , down = retireDirectory path
            , dynamics = [supervised defaultSupervision{supReapply = True}]
            }
  where
    path :: FilePath
    path = directory.directoryPath

{- | A directory that is not salmon's alone: a system directory a package
ships and fills (@\/etc\/haproxy@, @\/etc\/sudoers.d@, @\/etc\/pgbouncer@,
an nginx @conf.d@), or one something else also writes into (a
pre-provisioned credentials file next to a rendered config). Created if
missing, like 'dir'; left alone by @down@.

'dir''s @down@ refuses a non-empty directory on purpose, so a file declared
in such a directory through 'filecontents' was removed cleanly and then its
directory reported @Failed@, which also blocks the teardown of whatever was
declared under it. Removing the directory would be wrong anyway: salmon
cannot prove it made it.

Its own kind (@"shared-directory"@, keyed on the path), so it never collides
with a 'dir' of the same path; reapplies under supervision, as 'dir' does.
The systemd and quadlet unit directories have nodes of the same shape
('Salmon.Builtin.Nodes.Systemd.unitDirectory' and the quadlet's
@unitDirNode@), which predate this one and keep their own refs.
-}
sharedDir :: Directory -> Op
sharedDir directory =
    op "shared-directory" nodeps $ \actions ->
        actions
            { help = Text.pack $ "ensures " <> path <> " exists, including subdirs"
            , notes =
                [ "create dir recursively"
                , "shared with what salmon does not declare: down leaves it"
                , "reapplies rather than parking under supervision; see supReapply"
                ]
            , ref = mkRef "shared-directory" path
            , up = createDirectoryIfMissing True path
            , dynamics = [supervised defaultSupervision{supReapply = True}]
            }
  where
    path :: FilePath
    path = directory.directoryPath

{- | 'filecontents' standing on a 'sharedDir' of its enclosing directory
instead of a 'dir'. The file node itself is exactly what 'filecontents'
renders (same 'ref', @help@, @notes@, @check@, @up@ and @down@); only its
predecessor differs. For a file in a directory holding things salmon does
not declare, where 'dir''s @down@ would fail on what is left.
-}
filecontentsInSharedDir :: (EncodeFileContents a) => FileContents a -> Op
filecontentsInSharedDir fcontents =
    file{predecessors = deps [sharedDir (Directory (takeDirectory fcontents.filePath))]}
  where
    file :: Op
    file = filecontents fcontents

{- | A scratch directory salmon owns outright: 'down' removes it /and
everything in it/. Opt-in, for a directory whose contents cannot be declared
(logs written by child processes, pid files, a transient dump) and whose
teardown must leave nothing behind. 'dir' would refuse to remove it (non-empty)
and 'retainedDir' would leave a timestamped copy behind on every @down@.

A recursive delete destroys data, so it is guarded by the directory's
__identity__, not by its path:

* @up@ creates the leaf itself (never adopts one that is already there) and
  then writes, inside it, an ownership claim ('scratchClaimFile') naming the
  declared path, the directory's inode number and the claim file's own.
* @down@ removes the tree only when the path is still /that/ directory: a
  real directory (not a symlink), whose inode, and whose claim file's inode,
  match the claim inside it. A claim copied into another directory, a
  directory recreated by someone else at the same path, or one mounted over
  it does not match, and @down@ throws without deleting anything.
* The device number is not in the claim: a filesystem can have another one
  after a reboot or a container's restart, with nothing else changed. A claim
  an older salmon wrote has it, and still counts while it matches.
* @down@ also refuses a tree that crosses into another filesystem (a mount
  point or bind mount somewhere underneath): it walks the tree first, never
  following a symlink, and compares every directory's device. Symlinks inside
  the tree are removed themselves, never their targets.
* Some paths are refused outright, at @up@ as at @down@: a relative path, one
  with @.@ or @..@ components, @/@ and any top-level directory (@/tmp@,
  @/var@), and the user's home or any of its ancestors ('scratchPathRefusal').

@up@ also throws when the path exists without a matching claim: salmon never
takes over a directory it cannot prove it made. A crash between the
@mkdir@ and the claim write leaves exactly that state; recovering it is a
manual @rmdir@, deliberately.

A @down@ of an absent directory succeeds, as for 'dir', so a second @down@ is
a no-op. The @check@ answers 'Success' when the directory is there with a
matching claim, so a directory removed behind salmon's back is noticed (and
put back) under @run serve@.

Two things a caller should know. The claim file lives inside the directory,
so whatever writes there must not delete it (if it does, @down@ refuses and
says why). And nodes declared /inside/ a scratch directory should not stand
on 'dir' of the same path (as 'filecontents' does through its enclosing
directory): that is a second, differently-keyed node for the same path whose
own @down@ fails on a non-empty directory.
-}
scratchDir :: Directory -> Op
scratchDir directory =
    op "scratch-directory" nodeps $ \actions ->
        actions
            { help = Text.pack $ "ensures " <> path <> " exists as a salmon-owned scratch directory"
            , notes =
                [ "create the directory and an ownership claim inside it"
                , "down removes the whole tree, only if the claim matches the directory's device and inode"
                , "never adopts a directory it did not create"
                ]
            , ref = mkRef "scratch-directory" path
            , check = checkScratchDir path
            , up = createScratchDir path
            , down = removeScratchDir path
            , dynamics = [keptAtShutdown]
            }
  where
    path :: FilePath
    path = directory.directoryPath

-- | The ownership claim 'scratchDir' writes inside the directory it creates.
scratchClaimFile :: FilePath
scratchClaimFile = ".salmon-scratch-dir"

{- | Why a path may never be a 'scratchDir', if it may not. Pure part of the
guard; 'scratchPathRefusalIO' adds the home directory.
-}
scratchPathRefusal :: FilePath -> Maybe String
scratchPathRefusal path
    | not (isAbsolute path) = Just "not an absolute path"
    | any (`elem` [".", ".."]) components = Just "has . or .. components"
    | length components < 3 = Just "is / or a top-level directory"
    | otherwise = Nothing
  where
    -- splitDirectories "/a/b" == ["/", "a", "b"]
    components = splitDirectories path

scratchPathRefusalIO :: FilePath -> IO (Maybe String)
scratchPathRefusalIO path = case scratchPathRefusal path of
    Just r -> pure (Just r)
    Nothing -> do
        home <- either (const Nothing) Just <$> (try getHomeDirectory :: IO (Either IOException FilePath))
        pure $ case home of
            Just h
                | isAbsolute h
                , splitDirectories path `isPrefixOf` splitDirectories h ->
                    Just "is the home directory or one of its ancestors"
            _ -> Nothing

{- | The claim's text: a fixed header, the declared path, the directory's
inode and the claim file's own, which no copy of the file has.
-}
renderScratchClaim :: FilePath -> Posix.FileID -> Posix.FileID -> String
renderScratchClaim path ino claimIno =
    unlines
        [ "salmon-scratch-dir v2"
        , "path " <> path
        , "inode " <> show (toInteger ino)
        , "claim-inode " <> show (toInteger claimIno)
        ]

-- | The claim's text before the claim file's inode took the device's place.
renderScratchClaimV1 :: FilePath -> Posix.DeviceID -> Posix.FileID -> String
renderScratchClaimV1 path dev ino =
    unlines
        [ "salmon-scratch-dir v1"
        , "path " <> path
        , "device " <> show (toInteger dev)
        , "inode " <> show (toInteger ino)
        ]

-- | What the path holds, as far as 'scratchDir' is concerned.
data ScratchState
    = ScratchAbsent
    | ScratchOwned
    | ScratchForeign String
    deriving (Eq, Show)

scratchState :: FilePath -> IO ScratchState
scratchState path = do
    refusal <- scratchPathRefusalIO path
    case refusal of
        Just r -> pure (ScratchForeign r)
        Nothing -> do
            -- lstat, so a dangling symlink is not mistaken for absence
            lstat <- try (Posix.getSymbolicLinkStatus path) :: IO (Either IOException Posix.FileStatus)
            case lstat of
                Left e
                    | isDoesNotExistError e -> pure ScratchAbsent
                    | otherwise -> pure (ScratchForeign "cannot be inspected")
                Right st
                    | Posix.isSymbolicLink st -> pure (ScratchForeign "is a symbolic link")
                    | not (Posix.isDirectory st) -> pure (ScratchForeign "is not a directory")
                    | otherwise -> do
                        let claim = path </> scratchClaimFile
                        claimStat <- try (Posix.getSymbolicLinkStatus claim) :: IO (Either IOException Posix.FileStatus)
                        case claimStat of
                            Right cst | Posix.isRegularFile cst -> do
                                there <- C8.unpack <$> ByteString.readFile claim
                                pure $
                                    if there == renderScratchClaim path (Posix.fileID st) (Posix.fileID cst)
                                        || there == renderScratchClaimV1 path (Posix.deviceID st) (Posix.fileID st)
                                        then ScratchOwned
                                        else ScratchForeign "its ownership claim does not match this directory"
                            _ -> pure (ScratchForeign "has no salmon ownership claim")

checkScratchDir :: FilePath -> IO CheckResult
checkScratchDir path = do
    s <- scratchState path
    pure $ case s of
        ScratchOwned -> Success
        ScratchAbsent -> Failure ("missing: " <> Text.pack path)
        ScratchForeign why -> Failure (Text.pack $ path <> " " <> why)

createScratchDir :: FilePath -> IO ()
createScratchDir path = do
    s <- scratchState path
    case s of
        ScratchOwned -> pure ()
        ScratchForeign why -> ioError (userError $ "refusing scratch directory " <> path <> ": " <> why)
        ScratchAbsent -> do
            createDirectoryIfMissing True (takeDirectory path)
            -- not createDirectoryIfMissing: the leaf must be ours.
            createDirectory path
            st <- Posix.getSymbolicLinkStatus path
            -- made empty first, for its inode; writing to it keeps that
            let claim = path </> scratchClaimFile
            writeFile claim ""
            cst <- Posix.getSymbolicLinkStatus claim
            writeFile claim (renderScratchClaim path (Posix.fileID st) (Posix.fileID cst))

removeScratchDir :: FilePath -> IO ()
removeScratchDir path = do
    s <- scratchState path
    case s of
        ScratchAbsent -> pure ()
        ScratchForeign why -> ioError (userError $ "refusing to remove " <> path <> ": " <> why)
        ScratchOwned -> do
            st <- Posix.getSymbolicLinkStatus path
            crossing <- firstOtherDevice (Posix.deviceID st) path
            case crossing of
                Just p -> ioError (userError $ "refusing to remove " <> path <> ": " <> p <> " is on another filesystem")
                Nothing -> removeDirectoryRecursive path

-- | The first directory under @root@ whose device differs, never following
-- a symlink.
firstOtherDevice :: Posix.DeviceID -> FilePath -> IO (Maybe FilePath)
firstOtherDevice dev root = listDirectory root >>= go . map (root </>)
  where
    go [] = pure Nothing
    go (p : ps) = do
        st <- Posix.getSymbolicLinkStatus p
        if Posix.isDirectory st
            then
                if Posix.deviceID st /= dev
                    then pure (Just p)
                    else do
                        below <- firstOtherDevice dev p
                        maybe (go ps) (pure . Just) below
            else go ps

-- | Renames @path@ to @path@ suffixed with the current UTC timestamp. A
-- no-op if @path@ is already gone.
retireDirectory :: FilePath -> IO ()
retireDirectory path = do
    exists <- doesDirectoryExist path
    when exists $ do
        now <- getCurrentTime
        let suffix = formatTime defaultTimeLocale "%Y%m%dT%H%M%SZ" now
        renameDirectory path (path <> "." <> suffix)

-------------------------------------------------------------------------------

{- | Some file contents that get set once.

Default behaviour is to delete the file on down action
-}
data FileContents a = FileContents {filePath :: FilePath, contents :: a}
    deriving (Eq, Ord, Show, Functor)

filecontents :: (EncodeFileContents a) => FileContents a -> Op
filecontents fcontents =
    op "file-contents" (deps [enclosingdir]) $ \actions ->
        actions
            { help = Text.pack $ "writes " <> path <> " with some contents"
            , notes =
                [ "depends on the enclosing directory"
                ]
                    -- (I6): a content-derived note, when the instance can
                    -- give one, is what makes a content-only re-declaration
                    -- a genuine 'Salmon.Op.Dag.Representative' change —
                    -- see 'EncodeFileContents.contentFingerprint'.
                    <> maybe [] (\h -> ["content-hash: " <> h]) (contentFingerprint fcontents.contents)
            , ref = mkRef "file-contents" path
            , check = checkFileContents fcontents
            , up = ByteString.writeFile path =<< encodeFileContents fcontents.contents
            , -- a `down` that throws blocks the teardown of everything the
              -- node was declared on top of (here: the enclosing directory),
              -- and a file that is already gone is this node's effect being
              -- gone. Found by a teardown that could not remove its own
              -- working directory because an earlier pass had already removed
              -- the file inside it.
              down = removeFileIfPresent path
            }
  where
    enclosingdir :: Op
    enclosingdir = dir (Directory $ takeDirectory path)

    path :: FilePath
    path = fcontents.filePath

{- | 'filecontents' whose file has its owner and mode ('Ownership') from the
moment it exists, so its bytes are never readable under the process's
defaults (a secret, a script another identity must read).

@up@ never writes into the existing file. It creates a fresh temporary file
next to it (@.NAME.salmon-new@, @O_CREAT|O_EXCL|O_CLOEXEC@, with the wanted
mode, which the umask can only narrow), gives it its owner and then its exact
mode through the descriptor (@fchown@, @fchmod@), writes the bytes, closes
it, and renames it over the path. So the path holds either the old file or
the new one, complete and already owned; a mode without the owner's write
bit (@0o400@) works, since the descriptor was opened at creation. A stale
temporary file from an interrupted @up@ is removed first. On a failure the
temporary file is removed and the path is left as it was.

What that changes against 'filecontents', for a path that already exists:
the inode is replaced, so a symlink at the path becomes a regular file
(its target is left alone) and hard links stop sharing the contents. A
field left 'Nothing' is not set: a new file is the process's (as with
'filecontents'), except that with no 'ownershipMode' the old file's
permission bits are kept, so writing an owner onto a @0600@ file does not
widen it to the umask's default.

@check@ is 'checkFileContents' and then the wanted owner, group and mode, so
a file whose mode was changed behind salmon's back is rewritten. Same
'ref', @help@, predecessor (a plain 'dir' of the enclosing directory; use
'dirWith' as an explicit dependency to own that too) and @down@ as
'filecontents'; the notes gain 'ownershipNotes'. 'noOwnership' gives
'filecontents' itself.
-}
filecontentsWith :: (EncodeFileContents a) => Ownership -> FileContents a -> Op
filecontentsWith ownership fcontents
    | ownership == noOwnership = filecontents fcontents
    | otherwise =
        op "file-contents" (deps [enclosingdir]) $ \actions ->
            actions
                { help = Text.pack $ "writes " <> path <> " with some contents"
                , notes =
                    [ "depends on the enclosing directory"
                    , "replaced whole, created with its owner and mode"
                    ]
                        <> ownershipNotes ownership
                        <> maybe [] (\h -> ["content-hash: " <> h]) (contentFingerprint fcontents.contents)
                , ref = mkRef "file-contents" path
                , check = checkFileContentsWith ownership fcontents
                , up = writeFileWith ownership path =<< encodeFileContents fcontents.contents
                , down = removeFileIfPresent path
                }
  where
    enclosingdir :: Op
    enclosingdir = dir (Directory $ takeDirectory path)

    path :: FilePath
    path = fcontents.filePath

-- | 'checkFileContents', then the owner and mode (of the path, following
-- a symlink, as the bytes comparison does).
checkFileContentsWith :: (EncodeFileContents a) => Ownership -> FileContents a -> IO CheckResult
checkFileContentsWith ownership fcontents = do
    bytes <- checkFileContents fcontents
    case bytes of
        Success -> do
            st <- Posix.getFileStatus fcontents.filePath
            maybe Success Failure <$> ownershipMismatch ownership fcontents.filePath st
        other -> pure other

-- | The temporary file 'writeFileWith' creates next to @path@.
ownedTempPath :: FilePath -> FilePath
ownedTempPath path = takeDirectory path </> ("." <> takeFileName path <> ".salmon-new")

-- | 'filecontentsWith''s @up@: temporary file, owner, mode, bytes, rename.
writeFileWith :: Ownership -> FilePath -> ByteString.ByteString -> IO ()
writeFileWith ownership path bytes = do
    previous <- try (Posix.getSymbolicLinkStatus path) :: IO (Either IOException Posix.FileStatus)
    let keptMode = case previous of
            Right st | Posix.isRegularFile st -> Just (Posix.fileMode st .&. permissionBits)
            _ -> Nothing
        effective = ownership{ownershipMode = maybe keptMode Just ownership.ownershipMode}
        tmp = ownedTempPath path
        flags =
            PosixIO.defaultFileFlags
                { PosixIO.creat = Just (fromMaybe 0o666 effective.ownershipMode)
                , PosixIO.exclusive = True
                , PosixIO.cloexec = True
                }
    removeFileIfPresent tmp
    -- one 'bracket' so the descriptor is closed exactly once; a failure
    -- anywhere (owner, mode, write, rename) leaves no temporary file behind.
    ( do
            bracket (PosixIO.openFd tmp PosixIO.WriteOnly flags) PosixIO.closeFd $ \fd -> do
                applyOwnershipFd effective fd
                writeAllFd fd bytes
            renameFile tmp path
        )
        `onException` removeFileIfPresent tmp

-- | @write(2)@ until every byte is out.
writeAllFd :: Posix.Fd -> ByteString.ByteString -> IO ()
writeAllFd fd bs = unless (ByteString.null bs) $ do
    n <- ByteString.useAsCStringLen bs $ \(p, len) -> PosixIO.fdWriteBuf fd (castPtr p) (fromIntegral len)
    writeAllFd fd (ByteString.drop (fromIntegral n) bs)

{- | Are the bytes on disk already the bytes this node would write?

The second builtin to get a real @check@, after
'Salmon.Builtin.Nodes.Systemd.checkService', and the one that reaches the
most graphs: nearly every recipe here writes a config file. Two things it
buys that are worth separating.

Under a one-shot @run up@ it is an /optimisation with a visible consequence/:
a file whose contents already match is 'Salmon.Actions.UpDown.Skipped', so
its mtime stops moving. That is not cosmetic downstream —
'Salmon.Builtin.Nodes.Systemd.systemdService' writes its unit file through
this node and then asks systemd whether the unit needs reloading, and
systemd answers that from the file's mtime. Rewriting identical bytes every
pass therefore made @NeedDaemonReload@ true every pass, which made
@checkService@ say 'Salmon.Actions.UpDown.Failure' every pass, which
reloaded and restarted a perfectly healthy service. The unit check could not
deliver what it promised until this one existed.

Under @run serve@ it is what makes a config file /supervised/: a
'Salmon.Actions.UpDown.Immaterial' node is parked and never looks again,
where this one notices the file being edited, truncated or deleted behind
salmon's back and puts it back. It also backstops a re-declaration that
changes a node's contents without changing its 'Salmon.Op.Ref.Ref': for an
instance without a 'EncodeFileContents.contentFingerprint' (the @IO a@
one), the convergence pass still records that node as converged and skips
it, and this check — on the tending machine's own next look — is the only
thing that then notices the new content (see (I6) in
@specs/per-node-state-machines-remaining.md@). For every other instance,
'filecontents' puts the fingerprint into 'notes', so the pass itself
notices the change and re-runs this check right away instead of waiting on
the tending loop.

Comparing bytes rather than mere existence is deliberate:
'Salmon.Actions.UpDown.skipIfFileExists' would call a file with the wrong
contents satisfied, which is the failure mode this node most needs to avoid.
The comparison is cheap in the sense that matters — the node's contents are
already in hand, since 'up' is about to encode them anyway.

Three details:

* __The size is compared first__, and a mismatch answers without reading the
  file. It is one @stat@, and it bounds what a node holding a few hundred
  bytes will read if something else has clobbered its path with something
  enormous.
* __The reason never quotes the contents.__ Failure text goes into reports,
  and the files this node writes include @pgbouncer@ userlists and
  @postgrest@ configurations with signing keys in them.
* __Contents are all it answers about__, because contents are all 'up' sets.
  A file whose mode somebody changed still matches; nothing here ever set
  the mode, so there is nothing to restore.

One hazard, for the @'EncodeFileContents' (IO a)@ instance only: the check
runs the encoder, so a generator with side effects runs once more per look,
and one that is not deterministic (a timestamp) makes this always answer
'Salmon.Actions.UpDown.Failure' and rewrite the file on every pass. That is
the safe direction rather than a correctness problem, but a node built that
way should either be given a stable encoder or set its own 'check'.
-}
checkFileContents :: (EncodeFileContents a) => FileContents a -> IO CheckResult
checkFileContents fcontents = do
    exists <- doesFileExist path
    if not exists
        then pure (Failure ("missing: " <> Text.pack path))
        else do
            wanted <- encodeFileContents fcontents.contents
            size <- getFileSize path
            if size /= fromIntegral (ByteString.length wanted)
                then pure (Failure ("wrong size: " <> Text.pack path))
                else do
                    there <- ByteString.readFile path
                    pure $
                        if there == wanted
                            then Success
                            else Failure ("contents differ: " <> Text.pack path)
  where
    path :: FilePath
    path = fcontents.filePath

{- | Utility class to write various file contents.
The Text instance encodes contents in UTF8.
-}
class EncodeFileContents a where
    encodeFileContents :: a -> IO ByteString.ByteString

    {- | A pure, stable fingerprint of the content this would write — (I6):
    what lets 'filecontents' put something content-derived into 'notes', so
    a re-declaration that only changes this node's content is a genuine
    'Salmon.Op.Dag.Representative' change (@Serve.record@'s 'changed' set)
    rather than one indistinguishable from "nothing changed". 'Nothing' —
    the default, and what the @IO a@ instance below must keep — opts a type
    out: its whole point is that the content isn't known until
    'encodeFileContents' actually runs, so nothing pure is available to put
    here, and (per 'checkFileContents'\'s haddock) that generator already
    has its own hazards to manage.
    -}
    contentFingerprint :: a -> Maybe Text.Text
    contentFingerprint _ = Nothing

instance EncodeFileContents Text.Text where
    encodeFileContents = pure . Text.encodeUtf8
    contentFingerprint = Just . hashBytes . Text.encodeUtf8

instance EncodeFileContents ByteString.ByteString where
    encodeFileContents = pure . id
    contentFingerprint = Just . hashBytes

instance EncodeFileContents String where
    encodeFileContents = pure . C8.pack
    contentFingerprint = Just . hashBytes . C8.pack

instance EncodeFileContents Aeson.Value where
    encodeFileContents = pure . LBytestring.toStrict . Aeson.encode
    contentFingerprint = Just . hashBytes . LBytestring.toStrict . Aeson.encode

instance (EncodeFileContents a) => EncodeFileContents (IO a) where
    encodeFileContents ioX = ioX >>= encodeFileContents
    -- default (Nothing) is correct here: deliberately not overridden.

-- | The same short, stable, content-derived tag 'Salmon.Actions.Query.shortRef'
-- uses for a 'Salmon.Op.Ref.Ref', applied to a file's content instead.
hashBytes :: ByteString.ByteString -> Text.Text
hashBytes = Text.take 12 . Text.decodeUtf8 . Base64.URL.encode . SHA256.hash

-------------------------------------------------------------------------------

{- | Copies @src@ to @tgt@ on every @up@. Its @down@ removes @tgt@, and
succeeds when it is already gone (as 'filecontents' and 'dir' do), so a
second @run down@ does not fail here; a plain 'removeFile' did (seen on the
tunnel edge, feature @fbe643eb@). It never removes @tgt@ when that is
@src@ itself ('removeCopyUnlessSource'), and its @up@ refuses such a copy
before touching the file ('refuseCopyOntoSource', feature @9661fa9d@).
-}
fileCopy :: FilePath -> FilePath -> Op
fileCopy src tgt =
    op "file-copy" (deps [enclosingdir]) $ \actions ->
        actions
            { help = Text.pack $ "copies " <> src <> " " <> tgt
            , ref = mkRef "file-copy" (src, tgt)
            , up = refuseCopyOntoSource src tgt >> copyFile src tgt
            , down = removeCopyUnlessSource src tgt
            }
  where
    enclosingdir :: Op
    enclosingdir = dir (Directory $ takeDirectory tgt)

{- | 'fileCopy' whose target has its owner and mode ('Ownership') from the
moment it exists: the source's bytes are written as 'filecontentsWith'
writes (a fresh temporary file created with the mode, given its owner, then
renamed over the target), so the copy is never readable under the
process's defaults. For a file another identity must read and nobody else
should (a script run as @postgres@, see
"Salmon.Builtin.Nodes.Postgres".@adminScript@).

Same 'ref', @help@, predecessor and @down@ as 'fileCopy', so turning a
'fileCopy' into a 'fileCopyWith' is a changed representative of the same
node (its notes gain 'ownershipNotes'), not a teardown of the old copy.
Unlike 'fileCopy' it has a @check@: the target holds the source's bytes
with the wanted owner and mode ('checkFileContentsWith'); 'Unknown' when
the source cannot be read. 'noOwnership' gives 'fileCopy' itself.
-}
fileCopyWith :: Ownership -> FilePath -> FilePath -> Op
fileCopyWith ownership src tgt
    | ownership == noOwnership = fileCopy src tgt
    | otherwise =
        op "file-copy" (deps [enclosingdir]) $ \actions ->
            actions
                { help = Text.pack $ "copies " <> src <> " " <> tgt
                , notes = "replaced whole, created with its owner and mode" : ownershipNotes ownership
                , ref = mkRef "file-copy" (src, tgt)
                , check = do
                    r <- try (checkFileContentsWith ownership (FileContents tgt (ByteString.readFile src))) :: IO (Either IOException CheckResult)
                    pure (either (const Unknown) id r)
                , up = do
                    refuseCopyOntoSource src tgt
                    writeFileWith ownership tgt =<< ByteString.readFile src
                , down = removeCopyUnlessSource src tgt
                }
  where
    enclosingdir :: Op
    enclosingdir = dir (Directory $ takeDirectory tgt)

-------------------------------------------------------------------------------
moveDirectory :: FilePath -> FilePath -> (Extension -> Extension) -> Op
moveDirectory src tgt modActions =
    op "move-dir" (deps [enclosingdir]) $ \actions ->
        modActions $
            actions
                { help = Text.pack $ "moves " <> src <> " " <> tgt
                , ref = mkRef "move-dir" (src, tgt)
                , up = renameDirectory src tgt
                }
  where
    enclosingdir :: Op
    enclosingdir = dir (Directory $ takeDirectory tgt)

-------------------------------------------------------------------------------
replaceDirectory :: FilePath -> FilePath -> FilePath -> Op
replaceDirectory src tgt trash =
    -- A chain, not siblings: @inject@ is infixl 9, so without the parentheses
    -- both moves were predecessors of the delete and unordered between
    -- themselves. Moving @src@ onto @tgt@ before @tgt@ is out of the way
    -- either fails or (onto an empty @tgt@) lands @src@ where the next move
    -- sends it to the trash that the delete then removes.
    op "replace-dir" (deps [delete3 `inject` (move2 `inject` move1)]) $ \actions ->
        actions
            { help = Text.pack $ "replace " <> src <> " " <> tgt
            , ref = mkRef "replace-dir" (src, tgt)
            }
  where
    move1 :: Op
    move1 = moveDirectory tgt trash $ \actions ->
        actions{check = skipIfDirectoryIsMissing tgt}
    move2 :: Op
    move2 = moveDirectory src tgt id
    delete3 :: Op
    delete3 = destroyDirectory trash

-------------------------------------------------------------------------------
destroyDirectory :: FilePath -> Op
destroyDirectory trash =
    op "delete-dir" nodeps $ \actions ->
        actions
            { help = Text.pack $ "recursively trashes " <> trash
            , ref = mkRef "delete-dir" trash
            , up = removeDirectoryRecursive trash
            , check = skipIfDirectoryIsMissing trash
            }

-------------------------------------------------------------------------------

data File (sym :: Symbol)
    = PreExisting FilePath
    | Generated (Track' FilePath) FilePath

getFilePath :: File a -> FilePath
getFilePath (PreExisting path) = path
getFilePath (Generated _ path) = path

fileOp :: File a -> Op
fileOp (PreExisting path) = placeholder "pre-existing-file" (Text.pack path)
fileOp (Generated t path) = run t path

withFile :: File a -> (FilePath -> Op) -> Op
withFile file@(PreExisting path) f = f path `inject` fileOp file
withFile (Generated mkp path) f = tracking mkp (\x -> (x, x)) path f

generateFileContents :: (EncodeFileContents a) => a -> FilePath -> File b
generateFileContents c path =
    Generated (Track $ \_ -> filecontents $ FileContents path c) path

-- | 'removeFile', tolerating a file that is already gone.
removeFileIfPresent :: FilePath -> IO ()
removeFileIfPresent path = do
    exists <- doesFileExist path
    when exists (removeFile path)

{- | The @down@ of 'fileCopy' and 'fileCopyWith': removes the copy @tgt@,
unless it is the source @src@ itself ('isSameFile'), in which case there
is no copy to undo and the file is left alone (no error: it removes
nothing). A copy onto its own source was what @Postgres.adminScript@
declared for an absolute script path before feature @7d6a4d9b@; its
@down@ deleted the source.
-}
removeCopyUnlessSource :: FilePath -> FilePath -> IO ()
removeCopyUnlessSource src tgt = do
    same <- isSameFile src tgt
    unless same (removeFileIfPresent tgt)

{- | The first step of the @up@ of 'fileCopy' and 'fileCopyWith': throws
'CopyOntoSource' when @tgt@ is @src@ itself ('isSameFile'), before
anything is read or written. Such a "copy" rewrote the source in place
('fileCopyWith' with the target's owner and mode, e.g. group @postgres@ and
@0640@ for @Postgres.adminScript@), feature @9661fa9d@.
-}
refuseCopyOntoSource :: FilePath -> FilePath -> IO ()
refuseCopyOntoSource src tgt = do
    same <- isSameFile src tgt
    when same (throwIO (CopyOntoSource src tgt))

{- | Whether @a@ and @b@ are the same file, decided on disk when asked, not
from the strings at graph build: the same path once normalised
('equalFilePath'); or both exist and 'Posix.getFileStatus' (which follows
symlinks) gives the same device and inode, which covers a differently
spelled path, a symlink on either side, a hard link and a bind mount; or
both canonicalise to the same path. When neither test can be made (a path
absent or under an unreadable directory) they are not the same.
-}
isSameFile :: FilePath -> FilePath -> IO Bool
isSameFile a b
    | equalFilePath a b = pure True
    | otherwise = do
        st <- try ((,) <$> Posix.getFileStatus a <*> Posix.getFileStatus b) :: IO (Either IOException (Posix.FileStatus, Posix.FileStatus))
        case st of
            Right (sa, sb)
                | Posix.deviceID sa == Posix.deviceID sb && Posix.fileID sa == Posix.fileID sb -> pure True
            _ -> do
                r <- try ((,) <$> canonicalizePath a <*> canonicalizePath b) :: IO (Either IOException (FilePath, FilePath))
                pure (either (const False) (uncurry equalFilePath) r)

{- | 'refuseCopyOntoSource''s refusal: the declared source and target, which
are already public (in the node's @help@). Never any file contents.
-}
data CopyOntoSource = CopyOntoSource FilePath FilePath

instance Show CopyOntoSource where
    show (CopyOntoSource src tgt) =
        "refusing to copy "
            <> src
            <> " onto "
            <> tgt
            <> ": they are the same file (same path, symlink, hard link or bind mount); nothing was written"

instance Exception CopyOntoSource

-- | 'removeDirectory', tolerating a directory that is already gone.
removeDirectoryIfPresent :: FilePath -> IO ()
removeDirectoryIfPresent path = do
    exists <- doesDirectoryExist path
    when exists (removeDirectory path)

-------------------------------------------------------------------------------

-- | A line to ensure is present in a file, appending it if missing.
data AppendLineIfMissing = AppendLineIfMissing {appendLineFilePath :: FilePath, appendLineText :: Text.Text}

{- | Idempotent append: ensures a line is present in a file, appending it if
not already there verbatim (@grep -qxF ... || echo ... >>@, done in-process
rather than via a shell) — the same "append-if-missing" shape used for
@pg_hba.conf@ lines (see @Salmon.Builtin.Nodes.Postgres.ensureHbaLineScript@),
generalized to any file. Does not truncate or otherwise touch the file if the
line is already present. Creates the enclosing directory but not the file
itself (an absent file is treated as empty, and the append creates it).

A file whose last line has no line end is given one first: appended straight
after it, the new line would join the last one, and in an @authorized_keys@
that loses both keys.
-}
appendLineIfMissing :: AppendLineIfMissing -> Op
appendLineIfMissing item =
    op "append-line-if-missing" (deps [enclosingdir]) $ \actions ->
        actions
            { help = Text.pack $ "ensures a line is present in " <> path
            , notes = ["append-if-missing", "does not truncate or delete existing lines"]
            , ref = mkRef "append-line-if-missing" (path, item.appendLineText)
            , up = ensureLine
            }
  where
    path :: FilePath
    path = item.appendLineFilePath

    enclosingdir :: Op
    enclosingdir = dir (Directory $ takeDirectory path)

    ensureLine :: IO ()
    ensureLine = do
        exists <- doesFileExist path
        contents <- if exists then Text.decodeUtf8 <$> ByteString.readFile path else pure ""
        if item.appendLineText `elem` Text.lines contents
            then pure ()
            else ByteString.appendFile path (Text.encodeUtf8 $ lineEnd contents <> item.appendLineText <> "\n")

    lineEnd :: Text.Text -> Text.Text
    lineEnd contents
        | Text.null contents || Text.isSuffixOf "\n" contents = ""
        | otherwise = "\n"

-------------------------------------------------------------------------------

{- | The owner and mode a file must end up with, as a node of its own.

Declared separately from whatever /creates/ the file because the two are
usually authored by different parties: 'filecontents' or 'fileCopy' knows the
bytes, and only the service that will read them knows it must be
@postgres:postgres@ and @0600@. Keeping them apart also keeps the enforcement
idempotent — this node's whole effect is a @chown@ and a @chmod@, so a
re-run is a stat and nothing else.

The motivating case, and the one worth knowing about: Postgres __refuses to
start__ if @ssl_key_file@ is group- or world-readable, and @libpq@ applies
the same rule to a client key. Both fail with a message about permissions
rather than about TLS, some way from the node that wrote the file.
-}
data FileOwnership = FileOwnership
    { ownedPath :: FilePath
    , ownedUser :: Maybe Text.Text
    -- ^ 'Nothing' leaves the owning user alone.
    , ownedGroup :: Maybe Text.Text
    , ownedMode :: Posix.FileMode
    -- ^ the permission bits, e.g. @0o600@.
    }

{- | Ensures a file is owned by 'ownedUser'\/'ownedGroup' and has exactly
'ownedMode'.

The @check@ compares what is on disk, so a file already in the right state is
skipped; a file that is *missing* is a 'Failure' rather than something this
node creates, because the node that owns the bytes is the one that should
have made it and reporting otherwise would hide that failure behind this one.

When 'ownedPath' is a directory, the ownership (but not 'ownedMode') is
applied __recursively__ to everything already underneath it: a rootfs handed
over to an unprivileged user has packages installed into it (openssh-server's
@sshd_config.d@, say) that own only their own top-level entry, and a caller
declaring "this whole subtree is now theirs" means exactly that, not "the
directory entry is theirs but whatever some package dropped inside it stays
root's". Only the directory entry itself gets 'ownedMode' applied (as
before); every descendant keeps its own permission bits — chown, not chmod,
since a config file wanting @0644@ and a host key wanting @0600@ underneath
the same handed-over directory must not both end up at whatever single mode
the caller gave the top of the tree. A missing directory is still a
'Failure', same as a missing file, since walking a tree that is not there
would have nothing to walk.
-}
ownedFile :: FileOwnership -> Op
ownedFile owner =
    op "file-ownership" nodeps $ \actions ->
        actions
            { help = Text.pack $ "owns " <> owner.ownedPath
            , notes = [Text.pack $ "mode " <> showOctalMode owner.ownedMode]
            , ref = mkRef "file-ownership" owner.ownedPath
            , check = checkOwnership owner
            , up = applyOwnership owner
            , -- Ownership is not an effect that can be removed on its own:
              -- there is no "unowned" state to return the file to, and the
              -- node holding the bytes deletes it outright.
              down = pure ()
            }

showOctalMode :: Posix.FileMode -> String
showOctalMode m = "0o" <> showOct (toInteger m) ""

{- | Resolves the wanted ids and compares them, plus the permission bits,
against the file's current status -- and, for a directory, against every
entry underneath it too (see 'ownedFile').

Note this uses 'doesPathExist' rather than 'doesFileExist': the latter is
'False' for a directory, which used to make this check report every
directory-shaped 'ownedFile' as permanently missing, no matter what @up@ had
already done to it.
-}
checkOwnership :: FileOwnership -> IO CheckResult
checkOwnership owner = do
    exists <- doesPathExist owner.ownedPath
    if not exists
        then pure (Failure $ "missing: " <> Text.pack owner.ownedPath)
        else do
            status <- Posix.getFileStatus owner.ownedPath
            wantedUid <- traverse lookupUid owner.ownedUser
            wantedGid <- traverse lookupGid owner.ownedGroup
            let actualMode = Posix.fileMode status .&. permissionBits
            treeIssue <- checkTreeOwnership wantedUid wantedGid owner.ownedPath
            pure $ case () of
                _
                    | actualMode /= owner.ownedMode ->
                        Failure $
                            Text.pack $
                                owner.ownedPath <> " is " <> showOctalMode actualMode <> ", wanted " <> showOctalMode owner.ownedMode
                    | maybe False (/= Posix.fileOwner status) wantedUid ->
                        Failure $ "wrong owner: " <> Text.pack owner.ownedPath
                    | maybe False (/= Posix.fileGroup status) wantedGid ->
                        Failure $ "wrong group: " <> Text.pack owner.ownedPath
                    | Just reason <- treeIssue -> Failure reason
                    | otherwise -> Success

applyOwnership :: FileOwnership -> IO ()
applyOwnership owner = do
    uid <- maybe (pure (-1)) lookupUid owner.ownedUser
    gid <- maybe (pure (-1)) lookupGid owner.ownedGroup
    -- chown before chmod: chown clears setuid/setgid bits, so doing it the
    -- other way round silently drops them.
    Posix.setOwnerAndGroup owner.ownedPath uid gid
    Posix.setFileMode owner.ownedPath owner.ownedMode
    isDir <- doesDirectoryExist owner.ownedPath
    when isDir $ do
        entries <- treeEntries owner.ownedPath
        mapM_ (chownEntry uid gid) entries

-- | The bits 'ownedMode' speaks about: permissions and the set-id/sticky
-- trio, never the file-type bits 'Posix.fileMode' also carries.
permissionBits :: Posix.FileMode
permissionBits = 0o7777

-- | Every descendant of a directory -- files, directories and symlinks
-- alike -- depth-first, without ever following a symlink into whatever it
-- points at (so a symlink under a handed-over tree is chowned itself, its
-- target is somebody else's business, and a symlink cycle can't loop this).
treeEntries :: FilePath -> IO [FilePath]
treeEntries path = do
    names <- listDirectory path
    let children = map (path </>) names
    descendants <- concat <$> traverse recurse children
    pure (children <> descendants)
  where
    recurse child = do
        isSymlink <- pathIsSymbolicLink child
        if isSymlink
            then pure []
            else do
                isDir <- doesDirectoryExist child
                if isDir then treeEntries child else pure []

-- | 'Nothing' means "checked only what 'checkOwnership' also checks at the
-- top" (not a directory, or nothing underneath owned wrong); reports the
-- first mismatch found, same shape as the top-level checks above.
checkTreeOwnership :: Maybe Posix.UserID -> Maybe Posix.GroupID -> FilePath -> IO (Maybe Text.Text)
checkTreeOwnership wantedUid wantedGid path = do
    isDir <- doesDirectoryExist path
    if not isDir
        then pure Nothing
        else do
            entries <- treeEntries path
            go entries
  where
    go [] = pure Nothing
    go (p : ps) = do
        st <- Posix.getSymbolicLinkStatus p
        if maybe False (/= Posix.fileOwner st) wantedUid
            then pure (Just $ "wrong owner: " <> Text.pack p)
            else
                if maybe False (/= Posix.fileGroup st) wantedGid
                    then pure (Just $ "wrong group: " <> Text.pack p)
                    else go ps

-- | Never follows a symlink to chown whatever it points at.
chownEntry :: Posix.UserID -> Posix.GroupID -> FilePath -> IO ()
chownEntry uid gid path = do
    isSymlink <- pathIsSymbolicLink path
    if isSymlink
        then Posix.setSymbolicLinkOwnerAndGroup path uid gid
        else Posix.setOwnerAndGroup path uid gid

{- | A user by name, or by number: a name of digits only is the id itself, for
an identity the host has no name for (the user a container runs as).
-}
lookupUid :: Text.Text -> IO Posix.UserID
lookupUid name = maybe (PosixUser.userID <$> PosixUser.getUserEntryForName (Text.unpack name)) pure (numericId name)

-- | A group, as 'lookupUid'.
lookupGid :: Text.Text -> IO Posix.GroupID
lookupGid name = maybe (PosixUser.groupID <$> PosixUser.getGroupEntryForName (Text.unpack name)) pure (numericId name)

{- | The id a name of digits only spells. 'Nothing' for anything else, and for
@4294967295@ and above: that one is @chown@'s \"leave it as it is\".
-}
numericId :: (Num a) => Text.Text -> Maybe a
numericId t
    | Text.null t || Text.length t > 10 || Text.any (`notElem` ['0' .. '9']) t = Nothing
    | n >= 4294967295 = Nothing
    | otherwise = Just (fromInteger n)
  where
    n = read (Text.unpack t) :: Integer
