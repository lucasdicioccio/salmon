{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE InterruptibleFFI #-}

{- | One user of a Layer 3 guest tree at a time.

A tree (a "Salmon.Builtin.Nodes.Debian.Debootstrap" 'Salmon.Builtin.Nodes.Debian.Debootstrap.RootTree')
is a host directory that the guests mount read-write over 9p, with no
locking of their own. Two guests booted from one tree by two runs (two test
processes, two worktrees, or two groups of one test process) write the same
files: three Patroni runs once overwrote each other's @\/etc\/patroni@, and
two WireGuard runs saw each other's peer file. A rebuild under a booted
guest is worse. So whoever boots or rebuilds a tree first takes its lock
here, and holds it for as long as anything booted from it is up.

The lock is a @flock(2)@ exclusive lock on one file per tree, in
'treeLockDir' (named after the tree's canonical path, 'treeLockName'). A
@flock@ belongs to an open file description, not to a process: two threads
of one process that each open the file exclude each other just as two
processes do (an @fcntl@ lock would not), and the kernel drops it when the
holder dies however it dies. The descriptor is close-on-exec, so a child
(qemu, ssh, a builder) never holds it past its parent.

__Order__, so that two holders never wait on each other: a thread takes the
trees it needs in one call ('withTreeLocks') and they are taken in
'acquisitionOrder' (sorted canonical paths). A nested call is allowed (a
spec booting a second guest inside the first): a tree this thread already
holds is not taken again, and a new tree is waited for only if it sorts
after every tree the thread holds. Otherwise it is only tried, and if
another run holds it the call fails, naming the trees to take together,
rather than risk a cycle. Every wait is therefore in one global order.

Waiting prints a note (the caller's), naming the tree and the lock file, so
a run that seems stuck says on what.
-}
module Salmon.Builtin.Nodes.Debian.TreeLock (
    treeLockDir,
    treeLockName,
    acquisitionOrder,
    canonicalTree,
    withTreeLock,
    withTreeLocks,
    withTreeLocksIn,
    heldByThisThread,
) where

import Control.Concurrent (ThreadId, myThreadId)
import Control.Exception (IOException, bracket, mask, onException, throwIO, try)
import Control.Monad (void, when)
import Data.Bits (xor, (.|.))
import Data.Char (ord)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import qualified Data.List as List
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Word (Word64)
import Foreign.C.Error (eINTR, eWOULDBLOCK, getErrno, throwErrno)
import Foreign.C.Types (CInt (..))
import Numeric (showHex)
import System.Directory (canonicalizePath, createDirectoryIfMissing, makeAbsolute)
import System.FilePath ((</>))
import System.IO.Unsafe (unsafePerformIO)
import System.Posix.Files (setFileMode)
import System.Posix.IO (OpenFileFlags (..), OpenMode (ReadOnly), closeFd, defaultFileFlags, openFd)
import System.Posix.Types (Fd (..))

foreign import ccall interruptible "sys/file.h flock"
    c_flock :: CInt -> CInt -> IO CInt

lockEx, lockNb :: CInt
lockEx = 2
lockNb = 4

{- | Where the lock files live: under @\/tmp@ and shared by every user who
boots trees on this host, as the address leases are (the trees and the
bridge are per host). Not under @$TMPDIR@: two runs with different ones
would not see each other's locks. Not next to the tree: a tree built by
@sudo@ under @\/var\/lib\/salmon-test-vms@ sits in a directory the runs
cannot write.
-}
treeLockDir :: FilePath
treeLockDir = "/tmp/salmon-vm-trees"

{- | The lock file's name for a canonical tree path: the path with @%@ and
@\/@ escaped (so two trees never share a file), plus @.lock@. A path too long
for one file name keeps its last 150 characters after a 64-bit FNV-1a hash
of the whole path.
-}
treeLockName :: FilePath -> FilePath
treeLockName tree
    | length escaped <= 200 = escaped <> ".lock"
    | otherwise = fnv1a tree <> "-" <> reverse (take 150 (reverse escaped)) <> ".lock"
  where
    escaped = concatMap esc tree
    esc '%' = "%25"
    esc '/' = "%2F"
    esc c = [c]

fnv1a :: String -> String
fnv1a = pad . flip showHex "" . List.foldl' step (14695981039346656037 :: Word64)
  where
    step h c = (h `xor` fromIntegral (ord c)) * 1099511628211
    pad s = replicate (16 - length s) '0' <> s

-- | The order trees are taken in: sorted, each once.
acquisitionOrder :: [FilePath] -> [FilePath]
acquisitionOrder = Set.toAscList . Set.fromList

-- | Absolute and canonical, as far as the path exists (a tree about to be built may not).
canonicalTree :: FilePath -> IO FilePath
canonicalTree p = makeAbsolute p >>= canonicalizePath

-- | 'withTreeLocks' for one tree.
withTreeLock :: (String -> IO ()) -> FilePath -> IO a -> IO a
withTreeLock note tree = withTreeLocks note [tree]

-- | Holds every one of these trees' locks for the length of the action ('treeLockDir').
withTreeLocks :: (String -> IO ()) -> [FilePath] -> IO a -> IO a
withTreeLocks = withTreeLocksIn treeLockDir

-- | 'withTreeLocks' with the lock files in another directory (the Layer 0 tests use their own).
withTreeLocksIn :: FilePath -> (String -> IO ()) -> [FilePath] -> IO a -> IO a
withTreeLocksIn dir note trees act = do
    canon <- acquisitionOrder <$> mapM canonicalTree trees
    me <- myThreadId
    mine <- heldBy me
    foldr (lockOne dir note me) act (filter (`Set.notMember` mine) canon)

-- | The trees this thread holds now, canonical.
heldByThisThread :: IO [FilePath]
heldByThisThread = myThreadId >>= fmap Set.toAscList . heldBy

lockOne :: FilePath -> (String -> IO ()) -> ThreadId -> FilePath -> IO a -> IO a
lockOne dir note me tree body =
    bracket acquire release (const body)
  where
    path = dir </> treeLockName tree
    acquire = do
        createDirectoryIfMissing True dir
        -- shared by every user of the host, like /tmp; best effort when somebody else made it
        void (try (setFileMode dir 0o1777) :: IO (Either IOException ()))
        -- read-only is enough for flock, and works on a file another user created
        fd <- openFd path ReadOnly defaultFileFlags{creat = Just 0o666, cloexec = True}
        (`onException` closeFd fd) $ do
            got <- tryFlock fd
            when (not got) $ do
                mine <- heldBy me
                case filter (> tree) (Set.toList mine) of
                    later@(_ : _) ->
                        throwIO . userError $
                            "the VM tree "
                                <> tree
                                <> " is held by another run, and this one already holds "
                                <> List.intercalate ", " later
                                <> ", which sort after it: waiting could deadlock. Take them together, in one withTreeLocks: "
                                <> show (acquisitionOrder (tree : Set.toList mine))
                    [] -> do
                        note ("NOTE: the VM tree " <> tree <> " is in use by another run (lock " <> path <> "); waiting for it")
                        waitFlock fd
                        note ("NOTE: the VM tree " <> tree <> " is ours now")
            atomicModifyIORef' registry (\m -> (Map.insertWith Set.union me (Set.singleton tree) m, ()))
            pure fd
    release fd = mask $ \_ -> do
        atomicModifyIORef' registry (\m -> (Map.update (nonEmpty . Set.delete tree) me m, ()))
        closeFd fd
    nonEmpty s = if Set.null s then Nothing else Just s

-- | Whether the lock was free (and is now held).
tryFlock :: Fd -> IO Bool
tryFlock (Fd fd) = do
    r <- c_flock fd (lockEx .|. lockNb)
    if r == 0
        then pure True
        else do
            errno <- getErrno
            if errno == eWOULDBLOCK
                then pure False
                else
                    if errno == eINTR
                        then tryFlock (Fd fd)
                        else throwErrno "flock"

-- | Blocks until the lock is held; interruptible (a timeout or a kill reaches it).
waitFlock :: Fd -> IO ()
waitFlock (Fd fd) = do
    r <- c_flock fd lockEx
    when (r /= 0) $ do
        errno <- getErrno
        if errno == eINTR then waitFlock (Fd fd) else throwErrno "flock"

registry :: IORef (Map ThreadId (Set FilePath))
registry = unsafePerformIO (newIORef Map.empty)
{-# NOINLINE registry #-}

heldBy :: ThreadId -> IO (Set FilePath)
heldBy me = Map.findWithDefault Set.empty me <$> readIORef registry
