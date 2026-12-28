{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | Files that nobody can change once they were looked at: a file system in
memory of their own, written while nothing in it can be run, made read-only,
read back and hashed, and only then opened for running
(@specs\/minimal-image.md@, "From the registry to a running program").
-}
module SreBox.SmallMachine.Sealed (
    -- * Mounts
    Mounts (..),
    How (..),
    realMounts,
    mountedHow,
    memoryAt,

    -- * Sealing
    Wanted (..),
    sealed,
    sealProblem,
) where

import Control.Exception (IOException, onException, throwIO, try)
import Control.Monad (forM, forM_, unless, void, when)
import qualified Crypto.Hash.SHA256 as SHA256
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Base16 as Base16
import Data.List (sort)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Text.IO as Text
import Foreign.C.Error (throwErrnoIfMinus1_)
import Foreign.C.String (CString, withCString)
import Foreign.C.Types (CInt (..), CULong (..))
import System.Directory (createDirectoryIfMissing, listDirectory, removePathForcibly)
import System.FilePath (takeDirectory, (</>))
import System.IO (IOMode (ReadMode), withBinaryFile)
import qualified System.Posix.Files as Posix

foreign import ccall safe "sys/mount.h mount"
    c_mount :: CString -> CString -> CString -> CULong -> CString -> IO CInt

foreign import ccall safe "sys/mount.h umount2"
    c_umount2 :: CString -> CInt -> IO CInt

data How
    = NotMounted
    | -- | it can be written, and nothing in it runs
      Open
    | -- | it cannot be written; whether programs in it run
      ReadOnly Bool
    deriving (Eq, Show)

-- | The steps, so that a test can take their place.
data Mounts = Mounts
    { mountOpen :: FilePath -> Int -> Int -> IO ()
    -- ^ a new file system in memory, of so many bytes and so many files
    , mountReadOnly :: FilePath -> IO ()
    , mountRunnable :: FilePath -> IO ()
    -- ^ still read-only
    , mountGone :: FilePath -> IO ()
    , mountHow :: FilePath -> IO How
    }

realMounts :: Mounts
realMounts =
    Mounts
        { mountOpen = \at bytes files -> memoryAt at bytes files 0o755
        , mountReadOnly = \at -> call at "remounting it read-only" (remount + readOnly + quiet + noExec) ""
        , mountRunnable = \at -> call at "letting it run" (remount + readOnly + quiet) ""
        , mountGone = \at -> withCString at $ \c -> void (c_umount2 c 2) -- MNT_DETACH
        , mountHow = \at -> mountedHow at <$> Text.readFile "/proc/self/mountinfo"
        }

readOnly, quiet, noExec, remount :: CULong
readOnly = 1
quiet = 2 + 4 -- nosuid, nodev
noExec = 8
remount = 32

-- | Memory to write to and run nothing from: bytes, files, mode.
memoryAt :: FilePath -> Int -> Int -> Int -> IO ()
memoryAt at bytes files mode =
    call at "mounting memory" (quiet + noExec) ("size=" <> show bytes <> ",nr_inodes=" <> show files <> ",mode=" <> octal mode)
  where
    octal n = concatMap (show . (`mod` 8) . (n `div`)) [512, 64, 8, 1]

call :: FilePath -> String -> CULong -> String -> IO ()
call at what flags options =
    withCString "tmpfs" $ \kind -> withCString at $ \to -> withCString options $ \o ->
        throwErrnoIfMinus1_ (what <> " at " <> at) (c_mount kind to kind flags o)

-- | From a @\/proc\/self\/mountinfo@: the mount on top at this path.
mountedHow :: FilePath -> Text -> How
mountedHow at text = case [(options, all') | l <- Text.lines text, let (left, right) = Text.breakOn " - " l, _ : _ : _ : _ : p : options : _ <- [Text.words left], p == Text.pack at, let all' = last ("" : Text.words right)] of
    [] -> NotMounted
    ms
        | has "ro" options && has "ro" all' -> ReadOnly (not (has "noexec" options))
        | otherwise -> Open
      where
        (options, all') = last ms
  where
    has o = elem o . Text.splitOn ","

-- | A file as it must be, below the directory.
data Wanted = Wanted
    { wanted_path :: FilePath
    , wanted_sha256 :: Text
    , wanted_size :: Int
    , wanted_executable :: Bool
    }
    deriving (Eq, Show)

{- | Have these files at this directory, sealed. Each is written by the action
given, to the path it is given. Whatever goes wrong, nothing of it stays.
-}
sealed :: Mounts -> FilePath -> [Wanted] -> (Wanted -> FilePath -> IO ()) -> IO ()
sealed m at files write = do
    there <- m.mountHow at
    ready <- if there == ReadOnly True then sealProblem at files else pure (Just "")
    when (ready /= Nothing) . flip onException undo $ do
        undo
        createDirectoryIfMissing True at
        m.mountOpen at (sum [pages f.wanted_size | f <- files] + 65536) (2 * length files + length dirs + 16)
        forM_ dirs $ \d -> createDirectoryIfMissing True (at </> d) >> Posix.setFileMode (at </> d) 0o755
        forM_ files $ \f -> do
            write f (at </> f.wanted_path)
            -- the mode below would be the target's
            link <- Posix.isSymbolicLink <$> Posix.getSymbolicLinkStatus (at </> f.wanted_path)
            when link . throwIO . userError $ f.wanted_path <> " is not a file"
            Posix.setFileMode (at </> f.wanted_path) (if f.wanted_executable then 0o555 else 0o444)
        m.mountReadOnly at
        -- what is there now is there for good: this is the look that counts
        sealProblem at files >>= maybe (pure ()) (throwIO . userError . Text.unpack)
        m.mountRunnable at
  where
    pages n = (n + 4095) `div` 4096 * 4096
    dirs = sort (foldMap (filter (`notElem` [".", "/"]) . takeWhile (`notElem` [".", "/"]) . drop 1 . iterate takeDirectory . (.wanted_path)) files)
    undo = do
        there <- m.mountHow at
        unless (there == NotMounted) $ m.mountGone at
        removePathForcibly at

-- | Why the files at this directory are not these, all of them and no other.
sealProblem :: FilePath -> [Wanted] -> IO (Maybe Text)
sealProblem at files = do
    r <- try $ do
        found <- walk ""
        if sort found /= sort (map (.wanted_path) files)
            then pure ["there are other files"]
            else concat <$> forM files one
    pure $ case r of
        Left (e :: IOException) -> Just (Text.pack (show e))
        Right [] -> Nothing
        Right (why : _) -> Just why
  where
    walk below = do
        names <- listDirectory (at </> below)
        concat <$> forM names (\n -> do
            let p = if null below then n else below </> n
            s <- Posix.getSymbolicLinkStatus (at </> p)
            if Posix.isDirectory s then walk p else pure [p])
    one :: Wanted -> IO [Text]
    one f = do
        s <- Posix.getSymbolicLinkStatus (at </> f.wanted_path)
        let size = fromIntegral (Posix.fileSize s)
        if not (Posix.isRegularFile s)
            then pure [Text.pack f.wanted_path <> " is not a file"]
            else
                if size /= f.wanted_size
                    then pure [Text.pack f.wanted_path <> ": " <> tshow size <> " bytes, and " <> tshow f.wanted_size <> " are declared"]
                    else do
                        digest <- digestFile (at </> f.wanted_path)
                        pure [Text.pack f.wanted_path <> ": its sha256 is " <> digest <> ", and " <> f.wanted_sha256 <> " is declared" | digest /= f.wanted_sha256]

digestFile :: FilePath -> IO Text
digestFile path = withBinaryFile path ReadMode (go SHA256.init)
  where
    go ctx h = do
        bytes <- ByteString.hGet h 65536
        if ByteString.null bytes then pure (Text.decodeUtf8 (Base16.encode (SHA256.finalize ctx))) else go (SHA256.update ctx bytes) h

tshow :: (Show a) => a -> Text
tshow = Text.pack . show
