{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Running arm64 (aarch64) programs, and so arm64 containers, on a machine
of another architecture: qemu's user-mode emulator, registered with the
kernel's @binfmt_misc@.

__This changes the kernel's settings for the whole host__ (every process of
the machine, and every container on it, can then execute aarch64 programs)
and needs root.

Two nodes ('arm64Emulation' is the second, on top of the first):

1. 'emulatorPackage': the emulator, installed /without/ its recommended
   packages. Debian 13's @qemu-user@ recommends @qemu-user-binfmt@, which
   registers an emulator for every architecture qemu knows; this declares one.
2. the registration: a line written to @binfmt_misc@'s @register@ file, and
   the same line in @\/etc\/binfmt.d@, from which @systemd-binfmt@ makes it
   again at boot.

__The check runs an arm64 program__ ('probeElf', 171 bytes made here, not a
file to ship) rather than reading the registration. As root it runs in an
empty @chroot@, which is what a container of another architecture is to the
kernel: it passes only when the emulator is static and was opened when it was
registered (the @F@ flag), so that it needs no file of the container's.

__Whose registration.__ Salmon's has a name of its own, 'registrationName'.
When arm64 programs already run (the distribution's @qemu-user-binfmt@,
someone's container image, an arm64 machine), @up@ is skipped and nothing is
registered; @down@ removes the entry of that name and its file, and never
another entry. The package stays, as every Debian package node's does.
-}
module Salmon.Builtin.Nodes.Arm64Emulation (
    -- * The nodes
    arm64Emulation,
    emulatorPackage,
    Emulator (..),
    debianEmulator,
    Report (..),
    EmulationError (..),

    -- * The proof
    Proof (..),
    proveArm64,
    probeElf,
    probeSays,

    -- * Pieces, for tests
    Binfmt (..),
    hostBinfmt,
    registrationName,
    registrationLine,
    confText,
    Entry (..),
    parseEntry,
    wantedEntry,
    verdict,
    register,
    unregister,
) where

import Control.Exception (Exception, IOException, bracket, onException, throwIO, try)
import Control.Monad (unless, void, when)
import Data.Bits (shiftL, (.|.))
import Data.ByteString (ByteString)
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Builder as Builder
import qualified Data.ByteString.Char8 as Char8
import qualified Data.ByteString.Lazy as LByteString
import qualified Data.List.NonEmpty as NEList
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Text.Encoding.Error as Text
import Data.Word (Word32, Word8)
import Numeric (showHex)
import System.Directory (createDirectoryIfMissing, doesFileExist, getTemporaryDirectory, removeDirectoryRecursive, removeFile)
import System.Environment (getEnvironment)
import System.Exit (ExitCode (..))
import System.FilePath (takeDirectory, (</>))
import System.Posix.Files (ownerModes)
import qualified System.Posix.IO as Posix
import qualified System.Posix.IO.ByteString as PosixBytes
import System.Posix.Temp (mkdtemp)
import System.Posix.User (getEffectiveUserID)
import System.Process (CreateProcess (..), proc)

import Salmon.Actions.UpDown (CheckResult (..))
import Salmon.Builtin.Extension
import qualified Salmon.Builtin.Nodes.Binary as Binary
import qualified Salmon.Builtin.Nodes.Debian.Package as Debian
import Salmon.Op.Ref
import Salmon.Reporter

-------------------------------------------------------------------------------

-- | Which emulator, from which package.
data Emulator = Emulator
    { emulatorDebianPackage :: Debian.Package
    , emulatorPath :: FilePath
    -- ^ absolute, and a static executable: see the module's description
    }
    deriving (Eq, Show)

{- | Debian 13's, whose @qemu-user@ is static. Debian 12's static one is
@qemu-user-static@'s @\/usr\/bin\/qemu-aarch64-static@.
-}
debianEmulator :: Emulator
debianEmulator = Emulator (Debian.Package "qemu-user") "/usr/bin/qemu-aarch64"

data Report
    = InstallEmulator !Binary.Report
    | MountBinfmt !Binary.Report
    | -- | registered under this name; an arm64 program ran
      Registered !Text
    | -- | an arm64 program runs already, through a registration that is not salmon's
      AlreadyEmulated
    | Unregistered !Text
    deriving (Show)

newtype EmulationError = EmulationError Text

instance Show EmulationError where
    show (EmulationError t) = "arm64 emulation: " <> Text.unpack t

instance Exception EmulationError

-------------------------------------------------------------------------------

{- | The emulator's package without its recommended ones (see the module's
description). It is not a 'Debian.deb' for that reason, so
'Debian.batchPackages' leaves it alone; it waits for apt's lock instead.
-}
emulatorPackage :: Reporter Report -> Emulator -> Op
emulatorPackage r e =
    op "arm64-emulator" (deps [Debian.aptIndexWith silent pkgs]) $ \actions ->
        actions
            { help = "installs " <> e.emulatorDebianPackage.pkgName <> ", without the packages it recommends"
            , ref = mkRef "arm64-emulator" e.emulatorDebianPackage.pkgName
            , check = Debian.checkPackagesInstalled pkgs
            , up = do
                baseEnv <- getEnvironment
                Binary.untrackedExec (install baseEnv) pkgs "" (contramap InstallEmulator r)
            }
  where
    pkgs = NEList.singleton e.emulatorDebianPackage
    install :: [(String, String)] -> Binary.Command "apt-get" (NEList.NonEmpty Debian.Package)
    install baseEnv = Binary.Command $ \ps ->
        (proc "apt-get" (["-o", "DPkg::Lock::Timeout=300", "install", "-y", "-q", "--no-install-recommends"] <> [Text.unpack p.pkgName | p <- NEList.toList ps]))
            { env = Just (("DEBIAN_FRONTEND", "noninteractive") : filter ((/= "DEBIAN_FRONTEND") . fst) baseEnv)
            }

{- | arm64 programs run on this machine; see the module's description.

@check@: 'Success' when 'probeElf' ran and, if salmon's own entry is there,
that entry and its @binfmt.d@ file are as declared; 'Unknown' when the probe
could not be tried (a temporary directory mounted @noexec@, say).
@up@ registers, then runs the probe, and takes the registration back when it
does not pass.
-}
arm64Emulation :: Reporter Report -> Emulator -> Op
arm64Emulation r e =
    op "arm64-emulation" (deps [emulatorPackage r e]) $ \actions ->
        actions
            { help = "lets this machine's kernel run arm64 programs, through " <> Text.pack e.emulatorPath
            , notes =
                [ "a setting of the whole host's kernel: binfmt_misc entry " <> registrationName
                , "nothing is registered when arm64 programs run already"
                ]
            , ref = mkRef "arm64-emulation" registrationName
            , check = verdict e <$> proveArm64 <*> readEntry hostBinfmt <*> readConf hostBinfmt
            , up = do
                proof <- proveArm64
                entry <- readEntry hostBinfmt
                case (proof, entry) of
                    (Proved, Nothing) -> runReporter r AlreadyEmulated
                    _ -> do
                        ensureMounted r hostBinfmt
                        register hostBinfmt e proveArm64
                        runReporter r (Registered registrationName)
            , down = do
                removed <- unregister hostBinfmt
                when removed (runReporter r (Unregistered registrationName))
            }

-- | The 'check''s answer, from the proof, salmon's entry and its file.
verdict :: Emulator -> Proof -> Maybe Entry -> Maybe ByteString -> CheckResult
verdict e proof entry conf = case (proof, entry) of
    (CannotTry _, _) -> Unknown
    (Disproved why, _) -> Failure ("an arm64 program does not run: " <> why)
    (Proved, Nothing) -> Success
    (Proved, Just found)
        | found /= wantedEntry e -> Failure ("the entry " <> registrationName <> " is not the declared one")
        | conf /= Just (confText e) -> Failure ("the entry " <> registrationName <> " would not come back at boot")
        | otherwise -> Success

-------------------------------------------------------------------------------
-- The registration

-- | Where the kernel's entries and systemd's files are.
data Binfmt = Binfmt
    { binfmtDir :: FilePath
    , binfmtConf :: FilePath
    }
    deriving (Eq, Show)

hostBinfmt :: Binfmt
hostBinfmt = Binfmt "/proc/sys/fs/binfmt_misc" ("/etc/binfmt.d" </> Text.unpack registrationName <> ".conf")

{- | The entry's name, and what makes it salmon's. It sorts after Debian's
@qemu-aarch64@: the kernel asks the entry registered last first.
-}
registrationName :: Text
registrationName = "salmon-qemu-aarch64"

{- | An aarch64 ELF executable or shared object, with any OS ABI byte. Qemu's
own @qemu-binfmt-conf.sh@ has the same.
-}
elfMagic, elfMask :: ByteString
elfMagic = ByteString.pack ([0x7f, 0x45, 0x4c, 0x46, 2, 1, 1] <> replicate 9 0 <> [2, 0, 0xb7, 0])
elfMask = ByteString.pack (replicate 7 0xff <> [0] <> replicate 8 0xff <> [0xfe, 0xff, 0xff, 0xff])

{- | @F@: the kernel opens the emulator now, not in the container that needs
it. @P@: the program keeps its @argv[0]@, which busybox reads. As Debian's.
-}
registrationFlags :: Text
registrationFlags = "PF"

-- | What is written to @register@.
registrationLine :: Emulator -> Text
registrationLine e =
    Text.intercalate
        ":"
        ["", registrationName, "M", "", escaped elfMagic, escaped elfMask, Text.pack e.emulatorPath, registrationFlags]
  where
    escaped = Text.concat . fmap (("\\x" <>) . hexByte) . ByteString.unpack

hexByte :: Word8 -> Text
hexByte w = Text.justifyRight 2 '0' (Text.pack (showHex w ""))

confText :: Emulator -> ByteString
confText e = Text.encodeUtf8 ("# written by salmon (arm64-emulation)\n" <> registrationLine e <> "\n")

-- | An entry as the kernel prints it.
data Entry = Entry
    { entryEnabled :: Bool
    , entryInterpreter :: Text
    , entryFlags :: Text
    , entryMagic :: Text
    , entryMask :: Text
    }
    deriving (Eq, Show)

parseEntry :: Text -> Entry
parseEntry t =
    Entry
        { entryEnabled = "enabled" `elem` ls
        , entryInterpreter = field "interpreter "
        , entryFlags = field "flags: "
        , entryMagic = field "magic "
        , entryMask = field "mask "
        }
  where
    ls = Text.lines t
    field k = mconcat (take 1 [Text.strip v | Just v <- Text.stripPrefix k <$> ls])

wantedEntry :: Emulator -> Entry
wantedEntry e = Entry True (Text.pack e.emulatorPath) registrationFlags (hex elfMagic) (hex elfMask)
  where
    hex = Text.concat . fmap hexByte . ByteString.unpack

readIfThere :: FilePath -> IO (Maybe ByteString)
readIfThere path = either (\(_ :: IOException) -> Nothing) Just <$> try (ByteString.readFile path)

readEntry :: Binfmt -> IO (Maybe Entry)
readEntry b = fmap (parseEntry . lenient) <$> readIfThere (entryPath b)

readConf :: Binfmt -> IO (Maybe ByteString)
readConf b = readIfThere b.binfmtConf

entryPath :: Binfmt -> FilePath
entryPath b = b.binfmtDir </> Text.unpack registrationName

lenient :: ByteString -> Text
lenient = Text.decodeUtf8With Text.lenientDecode

{- | systemd mounts @binfmt_misc@ on first access. Without it (another init)
the module is loaded and the file system mounted here, and stays.
-}
ensureMounted :: Reporter Report -> Binfmt -> IO ()
ensureMounted r b = do
    there <- registerThere
    unless there $ do
        -- built into the kernel, there is no module to load: the mount says
        void (try (Binary.untrackedExec modprobe () "" (contramap MountBinfmt r)) :: IO (Either IOException ()))
        after <- registerThere
        unless after $ Binary.untrackedExec mountIt () "" (contramap MountBinfmt r)
  where
    registerThere = doesFileExist (b.binfmtDir </> "register")
    modprobe :: Binary.Command "modprobe" ()
    modprobe = Binary.Command $ \() -> proc "modprobe" ["-q", "binfmt_misc"]
    mountIt :: Binary.Command "mount" ()
    mountIt = Binary.Command $ \() -> proc "mount" ["-t", "binfmt_misc", "binfmt_misc", b.binfmtDir]

{- | Salmon's entry made anew, and proved: an entry that is there under its
name is replaced, since the kernel cannot change one. When the proof fails,
the entry and its file are taken back.
-}
register :: Binfmt -> Emulator -> IO Proof -> IO ()
register b e prove = do
    void (unregister b)
    installed <- doesFileExist e.emulatorPath
    unless installed $ throwIO (EmulationError ("no emulator at " <> Text.pack e.emulatorPath))
    flip onException (unregister b) $ do
        createDirectoryIfMissing True (takeDirectory b.binfmtConf)
        ByteString.writeFile b.binfmtConf (confText e)
        writeOnce (b.binfmtDir </> "register") (Text.encodeUtf8 (registrationLine e))
        proof <- prove
        case proof of
            Proved -> pure ()
            Disproved why -> throwIO (EmulationError ("registered, but an arm64 program still does not run: " <> why))
            CannotTry why -> throwIO (EmulationError ("registered, but no arm64 program could be tried: " <> why))

-- | Whether there was an entry. No other name is ever touched.
unregister :: Binfmt -> IO Bool
unregister b = do
    entry <- doesFileExist (entryPath b)
    when entry $ writeOnce (entryPath b) "-1"
    conf <- doesFileExist b.binfmtConf
    when conf $ removeFile b.binfmtConf
    pure entry

-- | In one @write(2)@, which is what these files read, and never creating one.
writeOnce :: FilePath -> ByteString -> IO ()
writeOnce = writeTo Posix.defaultFileFlags{Posix.cloexec = True}

writeTo :: Posix.OpenFileFlags -> FilePath -> ByteString -> IO ()
writeTo flags path bytes =
    bracket (Posix.openFd path Posix.WriteOnly flags) Posix.closeFd $ \fd ->
        void (PosixBytes.fdWrite fd bytes)

-------------------------------------------------------------------------------
-- The proof

data Proof
    = Proved
    | -- | it was run, and did not answer as it does
      Disproved !Text
    | CannotTry !Text
    deriving (Eq, Show)

{- | Runs 'probeElf': as root in an empty directory it is the root of (see
the module's description), else where it is, which does not tell whether a
container could.
-}
proveArm64 :: IO Proof
proveArm64 = do
    uid <- getEffectiveUserID
    r <- try $ bracket (mkdtemp . (</> "salmon-arm64-") =<< getTemporaryDirectory) removeDirectoryRecursive $ \dir -> do
        let path = dir </> "probe"
        -- close-on-exec: a child another node starts now must not hold it
        -- open for writing, which would make running it fail (ETXTBSY)
        writeTo Posix.defaultFileFlags{Posix.cloexec = True, Posix.creat = Just ownerModes, Posix.exclusive = True} path probeElf
        Binary.runRouted Binary.captured (\_ _ -> pure ()) (if uid == 0 then proc "chroot" [dir, "/probe"] else proc path []) ""
    pure $ case r of
        Left (err :: IOException) -> CannotTry (Text.pack (show err))
        Right (ExitSuccess, out, _) | out == probeSays -> Proved
        Right (code, _, err) -> Disproved (Text.strip (Text.pack (show code) <> " " <> Text.takeEnd 500 (lenient err)))

probeSays :: ByteString
probeSays = "salmon: arm64 runs\n"

{- | A static aarch64 Linux executable that writes 'probeSays' and exits 0:
an ELF header, one segment, eight instructions, the text.
-}
probeElf :: ByteString
probeElf = LByteString.toStrict (Builder.toLazyByteString (header <> segment <> foldMap Builder.word32LE code <> Builder.byteString probeSays))
  where
    base = 0x400000
    headers = 64 + 56
    size = fromIntegral (headers + 4 * length code + ByteString.length probeSays)
    header =
        mconcat
            [ Builder.byteString (ByteString.pack [0x7f, 0x45, 0x4c, 0x46, 2, 1, 1] <> Char8.replicate 9 '\0')
            , Builder.word16LE 2 -- an executable
            , Builder.word16LE 0xb7 -- aarch64
            , Builder.word32LE 1
            , Builder.word64LE (base + fromIntegral headers) -- entry
            , Builder.word64LE 64 -- the program header follows
            , Builder.word64LE 0
            , Builder.word32LE 0
            , foldMap Builder.word16LE [64, 56, 1, 0, 0, 0]
            ]
    segment =
        mconcat
            [ Builder.word32LE 1 -- to load
            , Builder.word32LE 5 -- readable, executable
            , Builder.word64LE 0
            , Builder.word64LE base
            , Builder.word64LE base
            , Builder.word64LE size
            , Builder.word64LE size
            , Builder.word64LE 0x10000 -- the largest page of an arm64 kernel
            ]
    code :: [Word32]
    code =
        [ movz 0 1 -- stdout
        , 0x10000001 .|. (7 `shiftL` 5) -- adr x1: 7 instructions on, the text
        , movz 2 (fromIntegral (ByteString.length probeSays))
        , movz 8 64 -- write
        , svc
        , movz 0 0
        , movz 8 93 -- exit
        , svc
        ]
    svc = 0xd4000001
    movz :: Word32 -> Word32 -> Word32
    movz reg imm = 0xd2800000 .|. (imm `shiftL` 5) .|. reg
