{-# LANGUAGE FlexibleContexts #-}

{- | What the Debian machines under @salmon-init@ share
("SreBox.DatabaseMachine", "SreBox.FleetMachine"): a disk made of a Debian
tree, @salmon-init@ and one static program, and a service declared as a
systemd unit that PID 1 then holds.
-}
module SreBox.DebianMachine (
    -- * In the machine
    unit,
    started,
    withPath,

    -- * Its disk
    Disk (..),
    diskPath,
    diskInputs,
    diskOps,
    disk,
    initConfig,

    -- * In qemu
    acceleration,
    quoted,
) where

import Control.Exception (IOException, evaluate, throwIO, try)
import Control.Monad (forM_, when)
import qualified Data.ByteString as ByteString
import Data.List (isSuffixOf)
import qualified Data.List.NonEmpty as NonEmpty
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Text.IO as Text
import System.Directory (copyFile, doesFileExist, listDirectory, removeFile, renameFile)
import System.Environment (setEnv)
import System.FilePath ((</>))
import qualified System.Posix.Files as Posix
import System.Process (proc)

import Salmon.Actions.UpDown (CheckResult (..))
import Salmon.Builtin.Extension
import Salmon.Builtin.Nodes.Binary (execDetached)
import qualified Salmon.Builtin.Nodes.Daemon as Daemon
import qualified Salmon.Builtin.Nodes.Debian.Debootstrap as Debootstrap
import qualified Salmon.Builtin.Nodes.Debian.OS as Debian
import Salmon.Builtin.Nodes.Debian.Package (Package (..))
import qualified Salmon.Builtin.Nodes.Filesystem as FS
import Salmon.Builtin.Nodes.InitImage (InitImage (..), Placement (..), Source (..))
import qualified Salmon.Builtin.Nodes.InitImage as InitImage
import Salmon.Builtin.Nodes.Qemu (resolveKernelInitrd)
import Salmon.Builtin.Nodes.SalmonInit (Client, Service (..), service)
import qualified Salmon.Builtin.Nodes.SalmonInit as SalmonInit
import Salmon.Builtin.Nodes.SalmonInit.FromSystemd (Converted (..), describeRefusal, fromConfig)
import qualified Salmon.Builtin.Nodes.SalmonInit.Protocol as P
import qualified Salmon.Builtin.Nodes.Systemd as Systemd
import Salmon.Op.OpGraph (inject)
import Salmon.Op.Ref (mkRef)
import Salmon.Op.Supervision (Restart (Always), Supervision (..), defaultSupervision, supervised)
import Salmon.Reporter (Reporter)
import SreBox.MinimalImage (sha256File, sha256Text)

-- | The services are declared as they would be for systemd, and converted.
unit :: Text -> Text -> Text -> Text -> FilePath -> FilePath -> [Text] -> Systemd.Config
unit name what user umask cwd path args =
    Systemd.Config
        { Systemd.config_scope = Systemd.System
        , Systemd.config_unit_dir = "/etc/systemd/system"
        , Systemd.config_target = name <> ".service"
        , Systemd.config_unit = Systemd.Unit what "network.target"
        , Systemd.config_service =
            Systemd.Service
                { Systemd.service_type = Systemd.Simple
                , Systemd.service_user = user
                , Systemd.service_group = user
                , Systemd.service_umask = umask
                , Systemd.service_execStart = Systemd.Start path args
                , Systemd.service_restart = Systemd.OnFailure
                , Systemd.service_killmode = Systemd.Process
                , Systemd.service_working_dir = cwd
                , Systemd.service_hardening = Systemd.noHardening
                }
        , Systemd.config_install = Systemd.Install "multi-user.target"
        }

{- | The unit as a service of PID 1, kept running whatever its exit says.
What its files say is in its notes, so that a change restarts it.
-}
started :: Reporter SalmonInit.Report -> Client -> Systemd.Config -> Daemon.Stop -> [Text] -> Op
started r c config stop files = case fromConfig config of
    -- 'configure' let nothing through that these could be refused for
    Left why -> op "service-refused" nodeps $ \actions ->
        actions
            { ref = mkRef "service-refused" config.config_target
            , help = "a service that salmon-init cannot run: " <> Text.intercalate "; " (map describeRefusal (NonEmpty.toList why))
            , up = throwIO (userError "refused")
            }
    Right conv ->
        amendNode (\e -> e{dynamics = supervised defaultSupervision{supRestart = Always} : e.dynamics}) $
            service r c $
                let s = conv.converted_service
                 in s
                        { service_stop = stop
                        , service_shorthand = Just ("svc-" <> P.spawn_slot s.service_spawn)
                        , service_notes = s.service_notes <> ["files: " <> FS.hashBytes (Text.encodeUtf8 (Text.concat files))]
                        }

-- | PID 1 gives no environment to speak of, and every tool a node runs is found by PATH.
withPath :: IO ()
withPath = setEnv "PATH" "/usr/local/sbin:/usr/local/bin:/usr/sbin:/usr/bin:/sbin:/bin"

-------------------------------------------------------------------------------

data Disk = Disk
    { disk_out :: FilePath
    -- ^ the disk, its kernel and initrd, and the tree it is made from
    , disk_init :: FilePath
    , disk_program :: FilePath
    , disk_program_at :: FilePath
    -- ^ in the machine, where it is the supervisor
    , disk_files :: [(FilePath, Text)]
    -- ^ in the machine; where they are is not in 'diskInputs'
    , disk_packages :: [Package]
    , disk_hostname :: Text
    , disk_size_gb :: Int
    , disk_kind :: Text
    -- ^ the name of its node
    }
    deriving (Eq, Show)

diskPath :: Disk -> FilePath
diskPath i = i.disk_out </> "disk.img"

diskTree :: Disk -> FilePath
diskTree i = i.disk_out </> "tree"

-- | Nobody has a password, so there is no login on the console to offer.
initConfig :: FilePath -> Text
initConfig program =
    Text.unlines
        [ "[slot.console]"
        , "command = none"
        , "[slot.supervisor]"
        , "command = " <> Text.pack program
        ]

-- | The tree, all that is put into it, and the disk of it.
diskOps :: Reporter Debootstrap.Report -> Reporter InitImage.Report -> Disk -> Op
diskOps treeR imageR i = disk i assembled
  where
    tree =
        Debootstrap.hostname (diskTree i) i.disk_hostname
            `inject` (Debootstrap.rootTree treeR Debian.debootstrap (Debootstrap.RootTree Debootstrap.Stable (diskTree i) i.disk_packages) `inject` FS.sharedDir (FS.Directory i.disk_out))
    assembled =
        InitImage.assemble imageR tree $
            InitImage
                { imageRoot = diskTree i
                , imageInit = i.disk_init
                , imageExtras =
                    [ Placement (FromHostFile i.disk_program) i.disk_program_at 0o755
                    , Placement (Literal (initConfig i.disk_program_at)) "/etc/salmon-init.conf" 0o644
                    ]
                        <> [Placement (Literal text) path 0o644 | (path, text) <- i.disk_files]
                        <> [ -- the builder's own, copied by debootstrap: the machine writes its own
                             Placement (Literal "") "/etc/resolv.conf" 0o644
                           ]
                }

-- | What a disk is made from, one line each: the digests of the programs and the texts.
diskInputs :: Disk -> IO [Text]
diskInputs i = do
    programs <- mapM (\f -> sha256File f >>= evaluate) [i.disk_init, i.disk_program]
    pure $
        programs
            <> map sha256Text (initConfig i.disk_program_at : map snd i.disk_files)
            <> [ Text.unwords [p.pkgName | p <- i.disk_packages]
               , tshow i.disk_size_gb <> " GB"
               ]

{- | The disk of the machine, its kernel and its initrd, from the tree.

A disk that is there is not written again, whatever was declared since: a
machine that ran on it has its data there. Made from something else, it is a
failure that says so. @down@ leaves it.
-}
disk :: Disk -> Op -> Op
disk i assembled =
    op i.disk_kind (deps [assembled]) $ \actions ->
        actions
            { ref = mkRef i.disk_kind path
            , help = "makes " <> Text.pack path <> ", the disk of a machine, from " <> Text.pack (diskTree i)
            , notes =
                [ "ext4, at most " <> tshow i.disk_size_gb <> " GB, belongs to the owner of " <> Text.pack i.disk_out
                , "never written again once it is there, and left by down: it holds the machine's data"
                ]
            , check = do
                there <- doesFileExist path
                if there then same else pure (Failure "there is no disk yet")
            , up = do
                there <- doesFileExist path
                when there $
                    throwIO (userError (path <> " is there, made from something else, and may hold a machine's data: move it away, or give another --out"))
                wanted <- diskInputs i
                (kernel, initrd) <- resolveKernelInitrd (diskTree i)
                debs <- listDirectory archives
                forM_ [archives </> d | d <- debs, ".deb" `isSuffixOf` d] removeFile
                owner <- Posix.getFileStatus i.disk_out
                let give mode f = Posix.setFileMode f mode >> Posix.setOwnerAndGroup f (Posix.fileOwner owner) (Posix.fileGroup owner)
                copyFile kernel (i.disk_out </> "vmlinuz") >> give 0o644 (i.disk_out </> "vmlinuz")
                copyFile initrd (i.disk_out </> "initrd.img") >> give 0o644 (i.disk_out </> "initrd.img")
                ByteString.writeFile partial ""
                give 0o600 partial
                _ <- execDetached (proc "truncate" ["--size", show i.disk_size_gb <> "G", partial])
                _ <- execDetached (proc "mkfs.ext4" ["-q", "-F", "-L", "machine", "-d", diskTree i, partial])
                -- first the record, then the disk: a disk without one cannot be
                Text.writeFile record (Text.unlines wanted)
                renameFile partial path
            }
  where
    path = diskPath i
    partial = path <> ".partial"
    record = path <> ".made-from"
    archives = diskTree i </> "var/cache/apt/archives"
    same = do
        wanted <- try (diskInputs i)
        made <- try (Text.readFile record)
        pure $ case (wanted, made) of
            (Right w, Right got) | Text.unlines w == got -> Success
            (Left (_ :: IOException), _) -> Unknown
            (_, Left (_ :: IOException)) -> Failure "the disk does not say what it was made from"
            _ -> Failure "the disk was made from something else"

-- | With @\/dev\/kvm@, or without.
acceleration :: Bool -> [Text]
acceleration kvm = if kvm then ["-enable-kvm", "-cpu", "host"] else ["-cpu", "max"]

-- | A word for a shell.
quoted :: Text -> Text
quoted a
    | Text.all (`elem` (['a' .. 'z'] <> ['A' .. 'Z'] <> ['0' .. '9'] <> "-_=.,:/")) a && not (Text.null a) = a
    | otherwise = "'" <> Text.replace "'" "'\\''" a <> "'"

tshow :: (Show a) => a -> Text
tshow = Text.pack . show
