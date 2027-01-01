{- | Image assembly for @salmon-init@ (@specs/salmon-as-init.md@, Milestone 1
and Testing 1-2): the place where the Rust and the cabal build meet, as an
'Op' rather than a shell script beside the tests.

'assemble' places a built @rs\/salmon-init@ at @\/sbin\/salmon-init@ inside a
root tree (a "Salmon.Builtin.Nodes.Debian.Debootstrap" 'RootTree', or any
directory meant to be a guest's root), plus any further files a role needs
(a supervisor binary, a non-secret @\/etc\/salmon-init.conf@). The guest is
then booted with 'initKernelArgs' in
'Salmon.Builtin.Nodes.Qemu.vm_extra_kernel_args'.

One node per placed file (@init-image-file@, keyed by its path on the host),
all standing on the node that makes the tree, under one @init-image@ node
keyed by the tree's path.

* __Inputs are already built.__ The binary is a host path (e.g. the output of
  @cargo build -p salmon-init --release --target x86_64-unknown-linux-musl@);
  this module does not run cargo. Its bytes are read at @up@\/@check@ time,
  never at graph build.
* __Not for secrets.__ A 'Literal' source is shown in the node's @notes@ (so
  a changed conf is a changed representative), and nothing here is careful
  about modes beyond what it is told. Key material goes through
  "Salmon.Builtin.Nodes.SecretDelivery".
* __@up@ is a set.__ The bytes go to a temporary file beside the target, get
  their mode, and are renamed over it, so a reader (or a guest booting from a
  9p export of the tree) never sees half a binary. Rerunning with the same
  bytes and mode is skipped by @check@; different bytes are replaced.
* __Contained.__ The target is a guest path ('guestPath': absolute, no @..@).
  On the host it is resolved under the tree, and the directory it lands in
  must still be inside the tree once symlinks are followed: Debian's
  @\/sbin -> usr\/sbin@ is fine, an absolute symlink that points out of the
  tree is refused rather than followed onto the host. The parent directory
  must exist (a debootstrapped tree has @\/sbin@, @\/etc@,
  @\/usr\/local\/bin@); this module creates no directory.
* __@down@ removes only what it can prove it placed__: a regular file whose
  bytes are still exactly the source's. Anything else (edited in place, a
  source that has gone away) is left and reported.
-}
module Salmon.Builtin.Nodes.InitImage (
    -- * Declaring
    InitImage (..),
    Placement (..),
    Source (..),
    initImage,
    initPlacement,
    initTarget,
    initKernelArgs,
    placements,

    -- * Nodes
    assemble,
    place,

    -- * Reports
    Report (..),

    -- * Pure parts
    guestPath,
    hostTarget,
    placementRef,
    placementNotes,
    showMode,
    elfIsStatic,
    fileIsStatic,

    -- * Effects (what the nodes run)
    checkPlacement,
    applyPlacement,
    removePlacement,
) where

import Control.Exception (IOException, onException, throwIO, try)
import Control.Monad (unless, when)
import Data.Bits ((.&.))
import qualified Data.ByteString as ByteString
import Data.List (isPrefixOf)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Data.Word (Word16, Word32, Word64)
import Numeric (showOct)
import System.Directory (canonicalizePath, doesDirectoryExist, removeFile, renameFile)
import System.FilePath (addTrailingPathSeparator, takeDirectory, takeFileName, (</>))
import System.IO (IOMode (ReadMode), withBinaryFile)
import qualified System.Posix.Files as Posix
import System.Posix.Types (FileMode)

import Salmon.Actions.UpDown (CheckResult (..))
import Salmon.Builtin.Extension
import Salmon.Op.Ref (Ref, mkRef)
import Salmon.Reporter

-------------------------------------------------------------------------------

-- | Where a placed file's bytes come from.
data Source
    = -- | a file on the host running the op, read at @up@\/@check@ time
      FromHostFile FilePath
    | -- | literal, non-secret text (a conf), written as UTF-8 and shown in @notes@
      Literal Text
    deriving (Eq, Ord, Show)

-- | One file put into the tree.
data Placement = Placement
    { placementSource :: Source
    , placementTarget :: FilePath
    -- ^ a guest path, e.g. @\/sbin\/salmon-init@ (see 'guestPath')
    , placementMode :: FileMode
    -- ^ the permission bits, e.g. @0o755@
    }
    deriving (Eq, Ord, Show)

-- | A tree to assemble.
data InitImage = InitImage
    { imageRoot :: FilePath
    -- ^ the tree on the host, e.g. a 'Salmon.Builtin.Nodes.Debian.Debootstrap.RootTree''s @path@
    , imageInit :: FilePath
    -- ^ the built @salmon-init@ on the host
    , imageExtras :: [Placement]
    -- ^ anything else the role needs (a supervisor, @\/etc\/salmon-init.conf@)
    }
    deriving (Eq, Show)

-- | Just @salmon-init@, nothing else.
initImage :: FilePath -> FilePath -> InitImage
initImage root bin = InitImage root bin []

-- | Where PID 1 lives in the guest.
initTarget :: FilePath
initTarget = "/sbin/salmon-init"

-- | What to add to 'Salmon.Builtin.Nodes.Qemu.vm_extra_kernel_args' to boot it.
initKernelArgs :: [Text]
initKernelArgs = ["init=" <> Text.pack initTarget]

-- | @salmon-init@ itself, executable by everyone, writable by its owner.
initPlacement :: FilePath -> Placement
initPlacement bin = Placement (FromHostFile bin) initTarget 0o755

-- | Every file an 'InitImage' places, @salmon-init@ first.
placements :: InitImage -> [Placement]
placements img = initPlacement img.imageInit : img.imageExtras

-------------------------------------------------------------------------------

data Report
    = -- | host path, and where its bytes came from
      Placed FilePath Source
    | Removed FilePath
    | -- | @down@ left this host path alone, and why
      LeftInPlace FilePath Text
    deriving (Eq, Show)

-------------------------------------------------------------------------------

{- | The assembled tree. @tree@ is the node that makes 'imageRoot' (e.g.
'Salmon.Builtin.Nodes.Debian.Debootstrap.ensureVm9pBoot' injected after
'Salmon.Builtin.Nodes.Debian.Debootstrap.rootTree'); every placement stands
on it, so none is written into a tree that is not there yet. Pass
'realNoop' for a tree made some other way.
-}
assemble :: Reporter Report -> Op -> InitImage -> Op
assemble r tree img =
    op "init-image" (deps (fmap (place r tree img.imageRoot) (placements img))) $ \actions ->
        actions
            { help = Text.unwords ["assembles salmon-init into", Text.pack img.imageRoot]
            , notes =
                [ "boot it with " <> Text.unwords initKernelArgs
                , "places " <> Text.intercalate ", " [Text.pack p.placementTarget | p <- placements img]
                ]
            , ref = mkRef "init-image" img.imageRoot
            }

-- | One file into the tree at @root@, standing on @tree@.
place :: Reporter Report -> Op -> FilePath -> Placement -> Op
place r tree root p =
    op "init-image-file" (deps [tree]) $ \actions ->
        actions
            { help = Text.unwords ["places", Text.pack p.placementTarget, "into", Text.pack root]
            , notes = placementNotes p
            , ref = placementRef root p
            , check = checkPlacement root p
            , up = applyPlacement r root p
            , down = removePlacement r root p
            }

{- | The effect site: the file's path on the host, once the guest path is
normalised (so @\/sbin\/\/salmon-init@ and @\/sbin\/salmon-init@ are one
node). A target 'guestPath' refuses keeps its raw spelling, and that node's
@up@ throws.
-}
placementRef :: FilePath -> Placement -> Ref
placementRef root p =
    mkRef "init-image-file" $ either (const (root <> " " <> p.placementTarget)) id (hostTarget root p.placementTarget)

-- | Target, mode and source: all of what makes two placements different.
placementNotes :: Placement -> [Text]
placementNotes p =
    [ "target " <> Text.pack p.placementTarget
    , "mode " <> Text.pack (showMode p.placementMode)
    , sourceNote p.placementSource
    , "replaced atomically (written beside the target, renamed over it)"
    , "down removes it only while its bytes are still the source's"
    ]
  where
    sourceNote (FromHostFile path) = "copied from the host file " <> Text.pack path
    sourceNote (Literal txt) = "literal content: " <> txt

-- | @0o755@ as @0755@.
showMode :: FileMode -> String
showMode m = '0' : showOct (fromIntegral (m .&. 0o7777) :: Int) ""

-------------------------------------------------------------------------------

{- | A guest path, normalised: absolute, no empty, @.@ or @..@ component, no
NUL, not the root itself. @Left@ says why not.
-}
guestPath :: FilePath -> Either Text FilePath
guestPath raw
    | '\NUL' `elem` raw = Left "a path with a NUL byte"
    | not ("/" `isPrefixOf` raw) = Left ("not an absolute guest path: " <> Text.pack raw)
    | ".." `elem` components = Left ("a guest path with ..: " <> Text.pack raw)
    | null components = Left "the guest root itself is not a file"
    | otherwise = Right ('/' : joinSlash components)
  where
    components = filter (\c -> c /= "" && c /= ".") (splitSlash raw)
    splitSlash s = case break (== '/') s of
        (c, []) -> [c]
        (c, _ : rest) -> c : splitSlash rest
    joinSlash = foldr1 (\a b -> a <> "/" <> b)

-- | Where a guest path lands in the tree at @root@ on the host.
hostTarget :: FilePath -> FilePath -> Either Text FilePath
hostTarget root raw = (\g -> root </> drop 1 g) <$> guestPath raw

{- | The host path, once the directory it lands in is known to exist and to
still be inside the tree after symlinks are followed.
-}
containedTarget :: FilePath -> Placement -> IO (Either Text FilePath)
containedTarget root p = case hostTarget root p.placementTarget of
    Left err -> pure (Left err)
    Right host -> do
        let parent = takeDirectory host
        exists <- doesDirectoryExist parent
        if not exists
            then pure (Left ("no directory " <> Text.pack (takeDirectory p.placementTarget) <> " in " <> Text.pack root))
            else do
                realRoot <- canonicalizePath root
                realParent <- canonicalizePath parent
                pure $
                    if addTrailingPathSeparator realRoot `isPrefixOf` addTrailingPathSeparator realParent
                        then Right (realParent </> takeFileName host)
                        else Left (Text.pack (takeDirectory p.placementTarget) <> " resolves outside " <> Text.pack root <> " (to " <> Text.pack realParent <> ")")

sourceBytes :: Source -> IO ByteString.ByteString
sourceBytes (FromHostFile path) = ByteString.readFile path
sourceBytes (Literal txt) = pure (Text.encodeUtf8 txt)

tryIO :: IO a -> IO (Either IOException a)
tryIO = try

-- | 'Success' when the target is a regular file with the source's bytes and the wanted mode.
checkPlacement :: FilePath -> Placement -> IO CheckResult
checkPlacement root p = do
    target <- containedTarget root p
    case target of
        Left err -> pure (Failure err)
        Right host -> do
            st <- tryIO (Posix.getSymbolicLinkStatus host)
            case st of
                Left _ -> pure (Failure ("missing: " <> Text.pack p.placementTarget))
                Right s
                    | not (Posix.isRegularFile s) -> pure (Failure ("not a regular file: " <> Text.pack p.placementTarget))
                    | otherwise -> do
                        wanted <- tryIO (sourceBytes p.placementSource)
                        case wanted of
                            Left _ -> pure (Failure ("cannot read the source of " <> Text.pack p.placementTarget))
                            Right bytes -> do
                                there <- ByteString.readFile host
                                let mode = Posix.fileMode s .&. 0o7777
                                pure $
                                    if there /= bytes
                                        then Failure ("content differs: " <> Text.pack p.placementTarget)
                                        else
                                            if mode /= p.placementMode .&. 0o7777
                                                then Failure (Text.pack ("mode " <> showMode mode <> ", wanted " <> showMode p.placementMode <> ": ") <> Text.pack p.placementTarget)
                                                else Success

-- | Writes the source's bytes beside the target, sets the mode, renames over it.
applyPlacement :: Reporter Report -> FilePath -> Placement -> IO ()
applyPlacement r root p = do
    target <- containedTarget root p
    host <- either (throwIO . userError . Text.unpack . ("init-image: " <>)) pure target
    bytes <- sourceBytes p.placementSource
    let tmp = takeDirectory host </> ("." <> takeFileName host <> ".salmon-tmp")
        cleanup = tryIO (removeFile tmp)
    ( do
            ByteString.writeFile tmp bytes
            Posix.setFileMode tmp (p.placementMode .&. 0o7777)
            renameFile tmp host
        )
        `onException` cleanup
    runReporter r (Placed host p.placementSource)

-- | Removes the target only while it is a regular file holding exactly the source's bytes.
removePlacement :: Reporter Report -> FilePath -> Placement -> IO ()
removePlacement r root p = do
    target <- containedTarget root p
    case target of
        Left err -> runReporter r (LeftInPlace (root <> " " <> p.placementTarget) err)
        Right host -> do
            st <- tryIO (Posix.getSymbolicLinkStatus host)
            case st of
                Left _ -> pure ()
                Right s
                    | not (Posix.isRegularFile s) -> runReporter r (LeftInPlace host "not a regular file")
                    | otherwise -> do
                        wanted <- tryIO (sourceBytes p.placementSource)
                        case wanted of
                            Left _ -> runReporter r (LeftInPlace host "the source cannot be read, so the file cannot be shown to be ours")
                            Right bytes -> do
                                there <- ByteString.readFile host
                                when (there /= bytes) $ runReporter r (LeftInPlace host "its bytes are not the source's")
                                unless (there /= bytes) $ do
                                    removeFile host
                                    runReporter r (Removed host)

-------------------------------------------------------------------------------
-- Static or not

{- | Whether a 64-bit little-endian ELF has no @PT_INTERP@ program header
(nothing for a dynamic loader to do). 'Nothing' for anything else, or a
header cut short.
-}
elfIsStatic :: ByteString.ByteString -> Maybe Bool
elfIsStatic bs
    | ByteString.take 4 bs /= "\DELELF" = Nothing
    | ByteString.indexMaybe bs 4 /= Just 2 || ByteString.indexMaybe bs 5 /= Just 1 = Nothing
    | otherwise = do
        phoff <- fromIntegral <$> le64 0x20
        phentsize <- fromIntegral <$> le16 0x36
        phnum <- fromIntegral <$> le16 0x38
        if phentsize < 4 || phnum <= 0
            then Nothing
            else do
                types <- mapM (\i -> le32 (phoff + i * phentsize)) [0 .. phnum - 1]
                pure (3 `notElem` types)
  where
    byteAt :: Int -> Maybe Integer
    byteAt i = fromIntegral <$> ByteString.indexMaybe bs i
    leN :: Int -> Int -> Maybe Integer
    leN n off
        | off < 0 = Nothing
        | otherwise = sum . zipWith (\k b -> b * 256 ^ k) [0 :: Int ..] <$> mapM byteAt [off .. off + n - 1]
    le16 off = (fromIntegral :: Integer -> Word16) <$> leN 2 off
    le32 off = (fromIntegral :: Integer -> Word32) <$> leN 4 off
    le64 off = (fromIntegral :: Integer -> Word64) <$> leN 8 off

-- | 'Nothing' when it cannot be read; else 'elfIsStatic' of its first 64 KiB.
fileIsStatic :: FilePath -> IO (Maybe Bool)
fileIsStatic path = do
    r <- tryIO (withBinaryFile path ReadMode (`ByteString.hGet` 65536))
    pure (either (const Nothing) elfIsStatic r)
