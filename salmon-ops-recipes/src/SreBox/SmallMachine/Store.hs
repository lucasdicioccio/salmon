{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | The disk that a machine which follows a declaration keeps over a restart
(@specs\/minimal-image.md@). It has no file system, as the machine's kernel has
none that can be written: a header, two copies of an index, then files one
after the other. An index is written once the files it names are, over the
older copy, and no file is ever written where the newer copy has one: a power
cut at any moment leaves that copy and all of its files.

Nothing read from it is believed: whoever reads it checks the signature of the
document and the digest of each file, as if they had come from the network.
-}
module SreBox.SmallMachine.Store (
    -- * What is kept
    Memory (..),
    noMemory,
    Extent (..),
    Index (..),

    -- * The layout
    storeMagic,
    storeHeader,
    storeSize,
    slotOffset,
    slotBytes,
    dataOffset,
    encodeSlot,
    decodeSlot,
    newest,
    freePlace,

    -- * The disk
    Store,
    openStore,
    formatStore,
    findStore,
    readIndex,
    readExtent,
    save,
) where

import Control.Concurrent.MVar (MVar, newMVar, withMVar)
import Control.Exception (IOException, bracket, throwIO, try)
import Control.Monad (foldM, forM, forM_, unless, when)
import qualified Crypto.Hash.SHA256 as SHA256
import Data.Aeson (FromJSON (..), ToJSON (..), object, (.:), (.=))
import qualified Data.Aeson as Aeson
import Data.Bits (shiftR, (.&.))
import Data.ByteString (ByteString)
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Lazy as LByteString
import Data.List (sort, sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (listToMaybe, mapMaybe)
import Data.Ord (Down (..))
import Data.Text (Text)
import System.Directory (doesFileExist, listDirectory)
import System.FilePath ((</>))
import System.IO (Handle, IOMode (..), SeekMode (AbsoluteSeek), hSeek, hSetFileSize, withBinaryFile)
import qualified System.Posix.IO as Posix
import System.Posix.Unistd (fileSynchronise)

import SreBox.MinimalImage (strict)
import SreBox.SmallMachine.Programs (Kept)

-- | What a machine remembers. The documents are as they were fetched, in
-- their signed envelopes.
data Memory = Memory
    { memory_current :: Maybe Text
    -- ^ the last declaration that was taken
    , memory_older :: [Text]
    -- ^ those before it that declared a version which is still the good one
    , memory_programs :: Map Text Kept
    }
    deriving (Eq, Show)

noMemory :: Memory
noMemory = Memory Nothing [] Map.empty

instance ToJSON Memory where
    toJSON m = object ["current" .= m.memory_current, "older" .= m.memory_older, "programs" .= m.memory_programs]

instance FromJSON Memory where
    parseJSON = strict "the memory" ["current", "older", "programs"] $ \o -> Memory <$> o .: "current" <*> o .: "older" <*> o .: "programs"

-- | A file on the disk.
data Extent = Extent
    { extent_sha256 :: Text
    , extent_offset :: Int
    , extent_size :: Int
    }
    deriving (Eq, Ord, Show)

instance ToJSON Extent where
    toJSON e = object ["sha256" .= e.extent_sha256, "offset" .= e.extent_offset, "size" .= e.extent_size]

instance FromJSON Extent where
    parseJSON = strict "an extent" ["sha256", "offset", "size"] $ \o -> Extent <$> o .: "sha256" <*> o .: "offset" <*> o .: "size"

data Index = Index
    { index_memory :: Memory
    , index_files :: [Extent]
    }
    deriving (Eq, Show)

instance ToJSON Index where
    toJSON i = object ["memory" .= i.index_memory, "files" .= i.index_files]

instance FromJSON Index where
    parseJSON = strict "the index" ["memory", "files"] $ \o -> Index <$> o .: "memory" <*> o .: "files"

-------------------------------------------------------------------------------
-- The layout

storeMagic :: ByteString
storeMagic = "SALMON-STORE1\n\0\0"

-- | The first 24 bytes: the mark, and the size of the disk.
storeHeader :: Int -> ByteString
storeHeader size = storeMagic <> number size

-- | 'Nothing': not a store, so never to be written.
storeSize :: ByteString -> Maybe Int
storeSize bytes = do
    rest <- ByteString.stripPrefix storeMagic bytes
    let n = fromNumber (ByteString.take 8 rest)
    if ByteString.length rest >= 8 && n > dataOffset then Just n else Nothing

number :: Int -> ByteString
number n = ByteString.pack [fromIntegral (n `shiftR` s .&. 255) | s <- [56, 48 .. 0]]

fromNumber :: ByteString -> Int
fromNumber = ByteString.foldl' (\a b -> a * 256 + fromIntegral b) 0

block, slotBytes, dataOffset :: Int
block = 4096
slotBytes = 1024 * 1024
dataOffset = slotOffset 2

slotOffset :: Int -> Int
slotOffset n = block + n * slotBytes

{- | Generation, length, SHA-256 of both and of the bytes, then the bytes: half
of a slot, or one overwritten by something else, is not taken for one.
-}
encodeSlot :: Int -> ByteString -> Maybe ByteString
encodeSlot generation bytes
    | ByteString.length slot > slotBytes = Nothing
    | otherwise = Just slot
  where
    begin = number generation <> number (ByteString.length bytes)
    slot = begin <> SHA256.hash (begin <> bytes) <> bytes

decodeSlot :: ByteString -> Maybe (Int, ByteString)
decodeSlot slot
    | ByteString.length begin == 16
    , size >= 0
    , size <= ByteString.length rest
    , SHA256.hash (begin <> bytes) == digest =
        Just (fromNumber (ByteString.take 8 begin), bytes)
    | otherwise = Nothing
  where
    (begin, afterBegin) = ByteString.splitAt 16 slot
    (digest, rest) = ByteString.splitAt 32 afterBegin
    size = fromNumber (ByteString.drop 8 begin)
    bytes = ByteString.take size rest

-- | Of the two slots, the one that counts: where it is, its generation, its
-- index.
newest :: [ByteString] -> Maybe (Int, Int, Index)
newest slots = listToMaybe (sortOn (\(_, g, _) -> Down g) [(n, g, i) | (n, s) <- zip [0 ..] slots, Just (g, bytes) <- [decodeSlot s], Just i <- [Aeson.decodeStrict bytes]])

-- | The first place on a disk of this size that is as large and free.
freePlace :: Int -> [Extent] -> Int -> Maybe Int
freePlace total taken size = go dataOffset (sort [(e.extent_offset, e.extent_offset + up e.extent_size) | e <- taken])
  where
    go at ((from, to) : rest)
        | at + up size <= from = fits at
        | otherwise = go (max at to) rest
    go at [] = fits at
    fits at = if at + up size <= total then Just at else Nothing
    up n = (n + block - 1) `div` block * block

-------------------------------------------------------------------------------
-- The disk

data Store = Store
    { store_path :: FilePath
    , store_size :: Int
    , store_lock :: MVar ()
    }

-- | 'Nothing' when it does not begin as a store does.
openStore :: FilePath -> IO (Maybe Store)
openStore path = do
    begin <- withBinaryFile path ReadMode (`ByteString.hGet` 24)
    traverse (\n -> Store path n <$> newMVar ()) (storeSize begin)

-- | An empty store in a new file. A file that is there is left as it is.
formatStore :: FilePath -> Int -> IO ()
formatStore path size = do
    there <- doesFileExist path
    when there $ throwIO (userError (path <> " is there already"))
    when (size <= dataOffset) $ throwIO (userError "a store of this size has no room for a file")
    withBinaryFile path WriteMode $ \h -> do
        hSetFileSize h (fromIntegral size)
        ByteString.hPut h (storeHeader size)

-- | The first disk of the machine that is one.
findStore :: IO (Maybe Store)
findStore = do
    disks <- either (\(_ :: IOException) -> []) sort <$> try (listDirectory "/sys/block")
    listToMaybe . mapMaybe id <$> mapM (fmap (either (\(_ :: IOException) -> Nothing) id) . try . openStore . ("/dev" </>)) disks

readIndex :: Store -> IO (Maybe Index)
readIndex s = withMVar s.store_lock (const (fmap (\(_, _, i) -> i) <$> current s))

current :: Store -> IO (Maybe (Int, Int, Index))
current s = withBinaryFile s.store_path ReadMode $ \h ->
    fmap newest . forM [0, 1] $ \n -> do
        hSeek h AbsoluteSeek (fromIntegral (slotOffset n))
        ByteString.hGet h slotBytes

-- | Its bytes, piece by piece. Not checked here.
readExtent :: Store -> Extent -> (ByteString -> IO ()) -> IO ()
readExtent s e give
    | e.extent_offset < dataOffset || e.extent_size < 0 || e.extent_offset + e.extent_size > s.store_size = throwIO (userError "the store: a file outside of it")
    | otherwise = withMVar s.store_lock $ \_ -> withBinaryFile s.store_path ReadMode $ \h -> do
        hSeek h AbsoluteSeek (fromIntegral e.extent_offset)
        pieces h e.extent_size give

pieces :: Handle -> Int -> (ByteString -> IO ()) -> IO ()
pieces h left give = unless (left <= 0) $ do
    bytes <- ByteString.hGet h (min 65536 left)
    when (ByteString.null bytes) $ throwIO (userError "it ends too early")
    give bytes
    pieces h (left - ByteString.length bytes) give

{- | Keep this memory, the files among these digests that are on the disk, and
these new ones (digest, size, where to read it). 'Left': there is no room, and
what was kept before still is.
-}
save :: Store -> Memory -> [Text] -> [(Text, Int, FilePath)] -> IO (Either Text ())
save s memory keep new = withMVar s.store_lock $ \_ -> do
    before <- current s
    let (slot, generation, old) = case before of
            Just (n, g, i) -> (1 - n, g + 1, i.index_files)
            Nothing -> (0, 1, [])
        kept = [e | e <- old, e.extent_sha256 `elem` keep]
        missing = Map.toList (Map.fromList [(d, (n, p)) | (d, n, p) <- new, d `notElem` map (.extent_sha256) kept])
        -- beside everything the index on the disk names, wanted or not
        placed = foldM (\es (d, (n, p)) -> (\at -> (Extent d at n, p) : es) <$> freePlace s.store_size (old <> map fst es) n) [] missing
    case placed of
        Nothing -> pure (Left "the store has no room for the programs")
        Just files -> case encodeSlot generation (LByteString.toStrict (Aeson.encode (Index memory (kept <> map fst files)))) of
            Nothing -> pure (Left "the store has no room for the documents")
            Just bytes -> do
                withBinaryFile s.store_path ReadWriteMode $ \h -> forM_ files $ \(e, path) -> do
                    hSeek h AbsoluteSeek (fromIntegral e.extent_offset)
                    withBinaryFile path ReadMode $ \from -> pieces from e.extent_size (ByteString.hPut h)
                synced
                withBinaryFile s.store_path ReadWriteMode $ \h -> do
                    hSeek h AbsoluteSeek (fromIntegral (slotOffset slot))
                    ByteString.hPut h bytes
                synced
                pure (Right ())
  where
    synced = bracket (Posix.openFd s.store_path Posix.ReadWrite Posix.defaultFileFlags{Posix.cloexec = True}) Posix.closeFd fileSynchronise
