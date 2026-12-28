{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | Makes a machine give out throwaway virtual machines: run __on that
machine__, as root. A caller connects to a unix socket ('socketPath'), sends a
command and its files, reads the output, and the virtual machine is gone when
the connection is, however it ended. @scripts\/remote-build.sh --vm@ is the
caller; @resources\/remote-build.md@ is the guide.

* __One connection is one systemd unit.__ The socket is @Accept=yes@: systemd
  starts 'machineUnit' per connection, and everything of a machine (its
  process, its network process, its disk) lives in that unit and ends with it.
  The disk is a @tmpfs@ private to the unit, so there is no file to clean, also
  after a crash or a @kill -9@.
* __The limits are here__, not in the caller: a fixed number of slots, a lock
  each, a slice around all of them ('sliceUnit'), and memory, processors,
  disk and time for each. A start is refused when the rest of the host would
  be left with less memory than 'vmh_reserve_mb'.
* __The network needs no change to the host's forwarding or address.__ A
  guest's packets become connections of an ordinary process (@passt@) of the
  account 'vmh_user', and 'firewall' refuses that account everything but DNS at
  the named resolvers and HTTP(S) to public addresses. The rules are loaded
  before every start, so a machine does not start without them; every rule is
  behind a match on that account, so no other traffic is touched.
* __A machine's image is made by a second socket__ ('imageSocketPath'), the only
  unit that can write where images are.

It installs no package: @qemu-system-x86@, @qemu-utils@, @passt@ and @nftables@
must be there ('neededTools').

@run down@ stops the machines, removes the units, the rules, the files and the
images. The system account stays ('User.serviceUser').
-}
module SreBox.ThrowawayVms (
    VmHost (..),
    Scripts (..),
    defaultVmHost,
    problems,
    Report (..),
    throwawayVms,

    -- * what a machine may take
    machineMemoryMb,
    imageMemoryMb,
    imageSlots,

    -- * parts
    publicAddress,
    socketPath,
    imageSocketPath,
    imagesDir,
    neededTools,
    firewall,
    refusedRanges,
    settings,
    sliceUnit,
    socketUnit,
    Role (..),
    machineUnit,
    keepFromRestarts,
    files,
) where

import Control.Exception (throwIO)
import Control.Monad (filterM, unless, void)
import Data.Aeson (FromJSON, ToJSON)
import qualified Data.Char as Char
import Data.Maybe (isNothing)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import GHC.Generics (Generic)
import System.Directory (doesDirectoryExist, doesFileExist, findExecutable, listDirectory, removeFile)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.Process (readCreateProcessWithExitCode)
import System.Process.ListLike (proc)

import Salmon.Actions.UpDown (CheckResult (..))
import Salmon.Builtin.Extension
import qualified Salmon.Builtin.Nodes.Binary as Binary
import qualified Salmon.Builtin.Nodes.Filesystem as FS
import qualified Salmon.Builtin.Nodes.User as User
import Salmon.Op.OpGraph (inject)
import Salmon.Op.Ref (mkRef)
import Salmon.Reporter

import SreBox.DnsFanout (parseIPv4, renderIPv4)

-------------------------------------------------------------------------------
data Report
    = RunUser !User.Report
    deriving (Show)

-------------------------------------------------------------------------------

data VmHost = VmHost
    { vmh_user :: Text
    -- ^ the system account the machines run as; made if it is not there
    , vmh_caller :: Text
    -- ^ the account that may ask for a machine
    , vmh_machines :: Int
    -- ^ how many at once
    , vmh_cpus :: Int
    -- ^ virtual processors of one machine
    , vmh_all_cpus :: Int
    -- ^ processors all of them together may use; the rest of the host keeps the others
    , vmh_memory_mb :: Int
    -- ^ a machine's memory
    , vmh_disk_mb :: Int
    -- ^ what a machine may write to its disk, which is in memory too
    , vmh_image_disk_mb :: Int
    -- ^ the same while an image is made
    , vmh_reserve_mb :: Int
    -- ^ memory a start must leave available to the rest of the host
    , vmh_minutes :: Int
    -- ^ a machine's longest life
    , vmh_idle_seconds :: Int
    -- ^ how long a caller may say nothing before its machine ends
    , vmh_resolvers :: [Text]
    -- ^ the public DNS servers a guest may ask
    , vmh_scripts :: Scripts
    }
    deriving (Eq, Show, Generic)

instance FromJSON VmHost
instance ToJSON VmHost

-- | The text of @scripts\/throwaway-vm\/@, read when the declaration is made.
data Scripts = Scripts
    { script_run :: Text
    -- ^ @run-machine.sh@: a machine's unit runs it
    , script_agent :: Text
    -- ^ @guest-agent.sh@: put in the guest when an image is made
    }
    deriving (Eq, Show, Generic)

instance FromJSON Scripts
instance ToJSON Scripts

-- | Four machines on a host of 8 processors and 94 GB.
defaultVmHost :: Text -> Scripts -> VmHost
defaultVmHost caller scripts =
    VmHost
        { vmh_user = "salmon-vm"
        , vmh_caller = caller
        , vmh_machines = 4
        , vmh_cpus = 4
        , vmh_all_cpus = 6
        , vmh_memory_mb = 10240
        , vmh_disk_mb = 9216
        , vmh_image_disk_mb = 28672
        , vmh_reserve_mb = 8192
        , vmh_minutes = 240
        , vmh_idle_seconds = 120
        , vmh_resolvers = ["1.1.1.1", "9.9.9.9"]
        , vmh_scripts = scripts
        }

-- | What is wrong with a declaration; empty when it can be applied.
problems :: VmHost -> [Text]
problems h =
    ["\"" <> u <> "\" is not an account's name" | u <- [h.vmh_user, h.vmh_caller], not (accountName u)]
        <> ["the machines' account cannot be the caller's nor root" | h.vmh_user `elem` [h.vmh_caller, "root"]]
        <> ["1 to 4 machines at once, not " <> tshow h.vmh_machines | h.vmh_machines < 1 || h.vmh_machines > 4]
        <> [what <> " must be at least " <> tshow least | (what, n, least) <- sizes, n < least]
        <> ["one machine cannot have more processors than all of them together" | h.vmh_cpus > h.vmh_all_cpus]
        <> ["an image needs " <> tshow (imageSlots h) <> " slots of memory and there are " <> tshow h.vmh_machines | imageSlots h > h.vmh_machines]
        <> ["at least one resolver is needed" | null h.vmh_resolvers]
        <> ["\"" <> r <> "\" is not a public IPv4 address" | r <- h.vmh_resolvers, not (publicAddress r)]
        <> ["a script is empty" | any Text.null [h.vmh_scripts.script_run, h.vmh_scripts.script_agent]]
  where
    sizes :: [(Text, Int, Int)]
    sizes =
        [ ("a machine's processors", h.vmh_cpus, 1)
        , ("a machine's memory", h.vmh_memory_mb, 1024)
        , ("a machine's disk", h.vmh_disk_mb, 1024)
        , ("an image's disk", h.vmh_image_disk_mb, h.vmh_disk_mb)
        , ("the memory kept for the host", h.vmh_reserve_mb, 1024)
        , ("a machine's life in minutes", h.vmh_minutes, 1)
        , ("the silence allowed in seconds", h.vmh_idle_seconds, 20)
        ]

accountName :: Text -> Bool
accountName t =
    not (Text.null t)
        && Text.length t <= 31
        && Text.all (\c -> Char.isAsciiLower c || Char.isDigit c || c `elem` ("-_" :: String)) t
        && Char.isAsciiLower (Text.head t)

-- | An IPv4 address outside 'refusedRanges'.
publicAddress :: Text -> Bool
publicAddress t = case parseIPv4 t of
    Just a -> renderIPv4 a == t && not (any (inRange (octets t)) refusedRanges)
    Nothing -> False
  where
    octets :: Text -> Integer
    octets = foldl (\acc o -> acc * 256 + read (Text.unpack o)) 0 . Text.splitOn "."
    inRange :: Integer -> Text -> Bool
    inRange a range =
        let (net, bits) = Text.breakOn "/" range
            size = 2 ^ (32 - read (Text.unpack (Text.drop 1 bits)) :: Int) :: Integer
         in a `div` size == octets net `div` size

tshow :: (Show a) => a -> Text
tshow = Text.pack . show

-------------------------------------------------------------------------------

{- | The most memory a machine's unit may take: the guest's, its disk's, and
a gigabyte for qemu itself.
-}
machineMemoryMb :: VmHost -> Int
machineMemoryMb h = h.vmh_memory_mb + h.vmh_disk_mb + 1024

imageMemoryMb :: VmHost -> Int
imageMemoryMb h = h.vmh_memory_mb + h.vmh_image_disk_mb + 1024

-- | An image being made holds as many slots as cover its memory, so that all the units together never pass 'sliceUnit''s limit.
imageSlots :: VmHost -> Int
imageSlots h = (imageMemoryMb h + each - 1) `div` each
  where
    each = machineMemoryMb h

-------------------------------------------------------------------------------

stateDir, imagesDir, workDir, libDir, etcDir, systemdDir :: FilePath
stateDir = "/var/lib/salmon-vms"
imagesDir = stateDir </> "images"
-- | An empty directory on the host; each unit sees its own @tmpfs@ there.
workDir = stateDir </> "work"
libDir = "/usr/local/lib/salmon-vms"
etcDir = "/etc/salmon-vms"
systemdDir = "/etc/systemd/system"

socketPath, imageSocketPath :: FilePath
socketPath = "/run/salmon-vm.sock"
imageSocketPath = "/run/salmon-vm-image.sock"

neededTools :: [String]
neededTools = ["qemu-system-x86_64", "qemu-img", "passt", "nft", "curl"]

{- | Addresses a guest has no business with: this network, private networks,
the carriers' shared range, link-local (a cloud's metadata service), tests and
benchmarks, multicast and the reserved rest.
-}
refusedRanges :: [Text]
refusedRanges =
    [ "0.0.0.0/8"
    , "10.0.0.0/8"
    , "100.64.0.0/10"
    , "127.0.0.0/8"
    , "169.254.0.0/16"
    , "172.16.0.0/12"
    , "192.0.0.0/24"
    , "192.0.2.0/24"
    , "192.168.0.0/16"
    , "198.18.0.0/15"
    , "198.51.100.0/24"
    , "203.0.113.0/24"
    , "224.0.0.0/3"
    ]

-- | RFC 5737: nobody is there.
documentationRanges :: [Text]
documentationRanges = ["192.0.2.0/24", "198.51.100.0/24", "203.0.113.0/24"]

{- | An nftables table of its own, replaced whole in one transaction. The hooked
chain has one rule, a positive match on the account: a packet of anybody
else, or of no process at all (the kernel's own answers), matches nothing and
is accepted as if the table were not there. (@meta skuid != X accept@ would
not do: without a socket the match fails and the packet would go on to the
refusals.) @fib daddr type@ is any address this host has, whichever they are.
The documentation's addresses are dropped, not refused: they stand for a
machine that does not answer, and a test asks one of them to be silent.
-}
firewall :: VmHost -> Text
firewall h =
    Text.unlines
        [ "# written by salmon (SreBox.ThrowawayVms), loaded before every machine's start"
        , "# undo: nft delete table inet salmon_vms"
        , "table inet salmon_vms"
        , "delete table inet salmon_vms"
        , "table inet salmon_vms {"
        , "\tchain output {"
        , "\t\ttype filter hook output priority filter - 5; policy accept;"
        , "\t\tmeta skuid \"" <> h.vmh_user <> "\" goto guests"
        , "\t}"
        , "\tchain guests {"
        , "\t\tmeta nfproto != ipv4 counter reject"
        , "\t\tfib daddr type != unicast counter reject"
        , "\t\tip daddr { " <> Text.intercalate ", " documentationRanges <> " } counter drop"
        , "\t\tip daddr { " <> Text.intercalate ", " refusedRanges <> " } counter reject"
        , "\t\tip daddr { " <> Text.intercalate ", " h.vmh_resolvers <> " } meta l4proto { tcp, udp } th dport 53 counter accept"
        , "\t\ttcp dport { 80, 443 } counter accept"
        , "\t\tcounter reject"
        , "\t}"
        , "}"
        ]

-- | What @run-machine.sh@ reads, as an @EnvironmentFile@.
settings :: VmHost -> Text
settings h =
    Text.unlines
        [ "# written by salmon (SreBox.ThrowawayVms)"
        , "VM_SLOTS=" <> tshow h.vmh_machines
        , "VM_IMAGE_SLOTS=" <> tshow (imageSlots h)
        , "VM_CPUS=" <> tshow h.vmh_cpus
        , "VM_MEMORY_MB=" <> tshow h.vmh_memory_mb
        , "VM_UNIT_MB=" <> tshow (machineMemoryMb h)
        , "VM_IMAGE_UNIT_MB=" <> tshow (imageMemoryMb h)
        , "VM_RESERVE_MB=" <> tshow h.vmh_reserve_mb
        , "VM_IDLE=" <> tshow h.vmh_idle_seconds
        , "VM_RESOLVERS=\"" <> Text.unwords h.vmh_resolvers <> "\""
        , "VM_IMAGES=" <> Text.pack imagesDir
        , "VM_WORK=" <> Text.pack workDir
        , "VM_AGENT=" <> Text.pack (libDir </> "guest-agent.sh")
        ]

-- | Around every machine: the host's other services keep what is left, and come first for what is shared.
sliceUnit :: VmHost -> Text
sliceUnit h =
    Text.unlines
        [ "[Unit]"
        , "Description=throwaway virtual machines, all together (salmon)"
        , ""
        , "[Slice]"
        , "MemoryMax=" <> tshow (h.vmh_machines * machineMemoryMb h) <> "M"
        , "MemorySwapMax=0"
        , "CPUQuota=" <> tshow (100 * h.vmh_all_cpus) <> "%"
        , "CPUWeight=20"
        , "IOWeight=20"
        ]

-- | A machine that runs a command, or the making of an image.
data Role = RunCommand | MakeImage
    deriving (Eq, Show, Enum, Bounded)

unitBase :: Role -> Text
unitBase RunCommand = "salmon-vm"
unitBase MakeImage = "salmon-vm-image"

{- | One connection, one instance of 'machineUnit'. The slots are what limits
the machines; @MaxConnections@ leaves room for the callers that are being told
there is none free.
-}
socketUnit :: VmHost -> Role -> Text
socketUnit h role =
    Text.unlines
        [ "[Unit]"
        , "Description=asks for " <> what <> " (salmon)"
        , ""
        , "[Socket]"
        , "ListenStream=" <> Text.pack path
        , "Accept=yes"
        , "SocketUser=" <> h.vmh_caller
        , "SocketGroup=root"
        , "SocketMode=0600"
        , "MaxConnections=" <> tshow connections
        , "TriggerLimitIntervalSec=0"
        , ""
        , "[Install]"
        , "WantedBy=sockets.target"
        ]
  where
    (what, path, connections) = case role of
        RunCommand -> ("a throwaway virtual machine" :: Text, socketPath, h.vmh_machines + 4)
        MakeImage -> ("a new image for the throwaway virtual machines", imageSocketPath, 2)

{- | The unit of one connection. @RuntimeMaxSec@ ends a machine nobody ended;
@OOMPolicy=kill@ ends the whole of it when it reaches its memory, rather than
leaving a guest without its network. Its tmpfs is counted in @MemoryMax@.
-}
machineUnit :: VmHost -> Role -> Text
machineUnit h role =
    Text.unlines $
        [ "[Unit]"
        , "Description=" <> what <> " (salmon)"
        , "CollectMode=inactive-or-failed"
        , ""
        , "[Service]"
        , "Slice=salmon-vms.slice"
        , "User=" <> h.vmh_user
        , "Group=" <> h.vmh_user
        , "SupplementaryGroups=kvm"
        , "EnvironmentFile=" <> Text.pack (etcDir </> "machine.env")
        , "StandardInput=socket"
        , "StandardOutput=socket"
        , "StandardError=socket"
        , "ExecStartPre=+/usr/sbin/nft -f " <> Text.pack (etcDir </> "firewall.nft")
        , "ExecStart=/usr/bin/bash " <> Text.pack (libDir </> "run-machine.sh") <> " " <> mode
        , "RuntimeMaxSec=" <> tshow (60 * h.vmh_minutes)
        , "TimeoutStopSec=5"
        , "OOMPolicy=kill"
        , "MemoryMax=" <> tshow memory <> "M"
        , "MemorySwapMax=0"
        , "CPUQuota=" <> tshow (100 * h.vmh_cpus) <> "%"
        , "TasksMax=256"
        , "Nice=10"
        , "RuntimeDirectory=salmon-vms"
        , "RuntimeDirectoryPreserve=yes"
        , "TemporaryFileSystem=" <> Text.pack workDir <> ":size=" <> tshow disk <> "M,mode=1777"
        , "ProtectSystem=strict"
        , "ProtectHome=yes"
        , "PrivateTmp=yes"
        , "PrivateMounts=yes"
        , "ProtectKernelTunables=yes"
        , "ProtectKernelModules=yes"
        , "ProtectControlGroups=yes"
        , "NoNewPrivileges=yes"
        , "CapabilityBoundingSet="
        , "RestrictAddressFamilies=AF_UNIX AF_INET AF_NETLINK"
        , "DevicePolicy=closed"
        , "DeviceAllow=/dev/kvm rw"
        , -- not "any": passt binds the socket of each DNS question before it connects it
          "SocketBindDeny=tcp"
        , "IPAddressDeny=" <> Text.unwords (refusedRanges <> ["::/0"])
        ]
            <> concat
                [ [ "ReadWritePaths=" <> Text.pack imagesDir
                  , -- it fetches the system image itself, and the host's own resolver is refused to it
                    "BindReadOnlyPaths=" <> Text.pack (etcDir </> "resolv.conf") <> ":/etc/resolv.conf"
                  ]
                | role == MakeImage
                ]
  where
    (what, mode, memory, disk) = case role of
        RunCommand -> ("a throwaway virtual machine" :: Text, "run" :: Text, machineMemoryMb h, h.vmh_disk_mb)
        MakeImage -> ("a new image for the throwaway virtual machines", "image", imageMemoryMb h, h.vmh_image_disk_mb)

{- | @needrestart@ restarts the services that use a library an update replaced,
in the middle of whatever they do. A machine runs for one command: leave it.
-}
keepFromRestarts :: Text
keepFromRestarts =
    Text.unlines
        [ "# written by salmon (SreBox.ThrowawayVms): a throwaway machine is never restarted"
        , "$nrconf{override_rc}->{qr(^salmon-vm)} = 0;"
        ]

-- | Every file written, but the images.
files :: VmHost -> [(FilePath, Text)]
files h =
    [ (etcDir </> "firewall.nft", firewall h)
    , (etcDir </> "machine.env", settings h)
    , (etcDir </> "resolv.conf", Text.unlines ["nameserver " <> r | r <- h.vmh_resolvers])
    , (libDir </> "run-machine.sh", h.vmh_scripts.script_run)
    , (libDir </> "guest-agent.sh", h.vmh_scripts.script_agent)
    , ("/etc/needrestart/conf.d/salmon-vms.conf", keepFromRestarts)
    , (systemdDir </> "salmon-vms.slice", sliceUnit h)
    ]
        <> concat
            [ [ (systemdDir </> Text.unpack (unitBase role) <> "@.service", machineUnit h role)
              , (systemdDir </> Text.unpack (unitBase role) <> ".socket", socketUnit h role)
              ]
            | role <- [minBound .. maxBound]
            ]

-------------------------------------------------------------------------------

-- | The host, giving out machines. A declaration 'problems' objects to is one node that throws them.
throwawayVms :: Reporter Report -> VmHost -> Op
throwawayVms r h = case problems h of
    [] -> listening h `inject` everythingElse
    ps ->
        op "throwaway-vms-refused" nodeps $ \actions ->
            actions
                { help = "refuses an invalid declaration of throwaway machines"
                , notes = ps
                , ref = mkRef "throwaway-vms" ()
                , up = throwIO (userError (Text.unpack (Text.intercalate "; " ps)))
                }
  where
    everythingElse :: Op
    everythingElse =
        op "throwaway-vms-files" (deps (tools : images : work : map written (files h))) $ \actions ->
            actions
                { help = "the units, the rules, the scripts and the images' directory"
                , ref = mkRef "throwaway-vms-files" ()
                }

    written :: (FilePath, Text) -> Op
    written (path, text) = FS.filecontentsInSharedDir (FS.FileContents path text)

    account :: Op
    account = User.serviceUser (contramap RunUser r) ignoreTrack (User.User h.vmh_user)

    state :: Op
    state = FS.dir (FS.Directory stateDir)

    work :: Op
    work = FS.dir (FS.Directory workDir) `inject` state

    images :: Op
    images = emptiedOnDown (FS.dirWith (FS.Ownership (Just h.vmh_user) (Just h.vmh_user) (Just 0o755)) (FS.Directory imagesDir) `inject` account `inject` state)

{- | The images are made again by one command, so @down@ removes them: the
files a machine's image unit names (@base-@ and @main-@), and nothing else that
may be there, in which case the directory stays and its node says so.
-}
emptiedOnDown :: Op -> Op
emptiedOnDown = amendNode $ \e ->
    e
        { notes = e.notes <> ["down removes the images in it"]
        , down = do
            there <- doesDirectoryExist imagesDir
            names <- if there then listDirectory imagesDir else pure []
            mapM_ (removeFile . (imagesDir </>)) (filter ours names)
            e.down
        }
  where
    ours n = any (`Text.isPrefixOf` Text.pack n) ["base-", "main-", "current"]

tools :: Op
tools =
    op "throwaway-vms-tools" nodeps $ \actions ->
        actions
            { help = "the programs the machines need are installed"
            , notes = ["installs nothing: refuses when one is missing", Text.unwords (map Text.pack neededTools)]
            , ref = mkRef "throwaway-vms-tools" ()
            , check = verdict <$> missing
            , up = missing >>= \ms -> unless (null ms) (throwIO (userError (Text.unpack (saying ms))))
            }
  where
    missing :: IO [String]
    missing = filterM (fmap isNothing . findExecutable) neededTools
    verdict ms = if null ms then Success else Failure (saying ms)
    saying ms = "not installed: " <> Text.unwords (map Text.pack ms)

{- | The two sockets. The units of machines already running keep what they were
started with. @down@ also ends the machines, and takes the table away.
-}
listening :: VmHost -> Op
listening h =
    op "throwaway-vms" nodeps $ \actions ->
        actions
            { help = "gives out up to " <> tshow h.vmh_machines <> " throwaway virtual machines to " <> h.vmh_caller
            , notes =
                [ tshow h.vmh_cpus <> " processors, " <> tshow h.vmh_memory_mb <> " MB of memory and " <> tshow h.vmh_disk_mb <> " MB of disk each, for at most " <> tshow h.vmh_minutes <> " minutes"
                , "the image is made afterwards: scripts/remote-build.sh vm-image"
                , "content-hash: " <> FS.hashBytes (Text.encodeUtf8 (Text.concat (map snd (files h))))
                ]
            , ref = mkRef "throwaway-vms" ()
            , check = do
                same <- and <$> mapM (uncurry holds) (files h)
                up' <- and <$> mapM listens sockets
                pure (if same && up' then Success else Failure "a socket is not listening, or a file changed")
            , up = do
                systemctl ["daemon-reload"]
                systemctl ("enable" : sockets)
                systemctl ("restart" : sockets)
            , down = do
                there <- filterM (doesFileExist . (systemdDir </>)) sockets
                unless (null there) (systemctl ("disable" : "--now" : there))
                systemctl ["stop", "salmon-vm@*.service", "salmon-vm-image@*.service", "salmon-vms.slice"]
                -- the table is only there once a machine has started
                void (readCreateProcessWithExitCode (proc "nft" ["delete", "table", "inet", "salmon_vms"]) "")
            }
  where
    sockets = [Text.unpack (unitBase role) <> ".socket" | role <- [minBound .. maxBound]]
    systemctl args = void (Binary.execDetached (proc "systemctl" args))
    listens unit = do
        (code, _, _) <- readCreateProcessWithExitCode (proc "systemctl" ["is-active", "--quiet", unit]) ""
        pure (code == ExitSuccess)
    holds path text = (== Success) <$> FS.checkFileContents (FS.FileContents path text)
