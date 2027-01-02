{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE FlexibleContexts #-}

{- | A small fleet of Debian machines without systemd, all from one disk, that
read what they are to run from one registry (@resources\/machine-fleet.md@ is
the guide, @specs\/pull-mode.md@ and @specs\/salmon-as-init.md@ the design).
@salmon-init@ is PID 1, and @salmon-fleet-machine@ its supervisor.

* @image@ makes the disk, on the machine where it is built, as root, with the
  scripts that start a machine and the registry. The public key of whoever
  signs the documents is on the disk.
* @base@ is a machine's name and network. Nobody publishes it: each machine
  declares it itself ('Who'), for it needs them to reach the registry.
* @web@ and @front@ are what a document declares: a web server that says its
  version, and one that hands requests on to such servers.

Two things differ from one machine to the next, and both are qemu's to give: the label to
follow, on the kernel's command line, and the card's hardware address, whose
last four bytes are the machine's own address.
-}
module SreBox.FleetMachine (
    main',
    role,

    -- * Seeds and directives
    Seed (..),
    ImageSeed (..),
    Spec (..),
    Image (..),
    versionProblem,
    backendProblem,
    configure,
    program,
    documentProblems,

    -- * In the machine
    Fleet (..),
    Who (..),
    whoAmI,
    whoName,
    whoWords,
    hardwareOf,
    serveArguments,
    networks,
    webConfig,
    frontConfig,
    webUnit,
    frontUnit,
    servicePort,

    -- * The image
    imageFiles,
    startScript,
    registryScript,
) where

import Control.Monad (forM, unless)
import Data.Aeson (FromJSON, ToJSON)
import qualified Data.Aeson as Aeson
import Data.Bits (shiftR, (.&.))
import qualified Data.ByteString.Lazy as LByteString
import Data.Char (isAscii, isAsciiLower, isDigit, isHexDigit)
import Data.Functor.Contravariant (contramap)
import Data.Functor.Identity (runIdentity)
import Data.List (nub, sort)
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Text.IO as Text
import GHC.Generics (Generic)
import Numeric (readHex, showHex)
import Options.Applicative (Parser, auto, command, eitherReader, helper, info, long, metavar, option, optional, progDesc, some, strOption, subparser, value, (<**>))
import qualified Options.Applicative as Opt
import Options.Generic (ParseRecord (..))
import System.Directory (doesFileExist, listDirectory, makeAbsolute)
import System.Environment (getArgs, getExecutablePath, lookupEnv)
import System.Exit (exitFailure)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
import System.Posix.Signals (sigQUIT)

import qualified Salmon.Actions.Follow as Follow
import qualified Salmon.Actions.Follow.Signature as Signature
import qualified Salmon.Actions.Serve as Serve
import Salmon.Actions.UpDown (upTree)
import qualified Salmon.Builtin.CommandLine as CLI
import Salmon.Builtin.Extension
import qualified Salmon.Builtin.Nodes.Daemon as Daemon
import qualified Salmon.Builtin.Nodes.Debian.Debootstrap as Debootstrap
import Salmon.Builtin.Nodes.Debian.Package (Package (..), packagesKept)
import qualified Salmon.Builtin.Nodes.Filesystem as FS
import qualified Salmon.Builtin.Nodes.InitImage as InitImage
import Salmon.Builtin.Nodes.NetInterface (Network (..), Selector (..))
import qualified Salmon.Builtin.Nodes.NetInterface as Net
import Salmon.Builtin.Nodes.SalmonInit (Client)
import qualified Salmon.Builtin.Nodes.SalmonInit as SalmonInit
import qualified Salmon.Builtin.Nodes.SalmonInit.Protocol as P
import qualified Salmon.Builtin.Nodes.Sysctl as Sysctl
import qualified Salmon.Builtin.Nodes.Systemd as Systemd
import Salmon.Builtin.Netlink (IPv4, parseIPv4, showIPv4)
import Salmon.Builtin.RoleSupervisor (Role (..), defaultRole, roleMain, roleMainHooked)
import Salmon.Op.Actions (Actions (..))
import Salmon.Op.Configure (Configure (..))
import Salmon.Op.OpGraph (OpGraph (..), inject)
import Salmon.Op.Supervision (seconds)
import Salmon.Op.Track (Track (..))
import Salmon.Reporter (Reporter, ReporterM (..))
import qualified Salmon.Reporter.UpDownText as UpDownText
import SreBox.DebianMachine (Disk (..), acceleration, diskOps, started, unit, withPath)

role :: Role
role = defaultRole "salmon-fleet-machine"

-------------------------------------------------------------------------------
-- Seeds and directives

data ImageSeed = ImageSeed
    { seed_out :: FilePath
    , seed_init :: FilePath
    , seed_program :: Maybe FilePath
    , seed_key :: FilePath
    , seed_port :: Int
    , seed_every :: Int
    , seed_size_gb :: Int
    }
    deriving (Eq, Show)

data Seed
    = -- | the machine's name and its address in the fleet
      SeedBase Text Text
    | SeedWeb Text
    | SeedFront [Text]
    | SeedImage ImageSeed
    deriving (Eq, Show)

-- | What a document's words may not say is refused here, so that a machine refuses the document whole.
instance ParseRecord Seed where
    parseRecord = seeds <**> helper
      where
        seeds =
            subparser $
                command "web" (info ((SeedWeb <$> version) <**> helper) (progDesc "a web server that says this version, its machine and its process"))
                    <> command "front" (info ((SeedFront <$> some backend) <**> helper) (progDesc "a web server that hands each request on to one of these machines"))
                    <> command "base" (info (base <**> helper) (progDesc "the machine's name and network; a machine declares this itself"))
                    <> command "image" (info ((SeedImage <$> image) <**> helper) (progDesc "the disk of all machines, and the scripts that start one and the registry; run up needs root"))
        version = option (checked versionProblem) (long "version" <> metavar "WORD" <> Opt.help "up to 40 letters, digits, dots, _ and -")
        backend = option (checked backendProblem) (long "backend" <> metavar "A.B.C.D" <> Opt.help ("a machine that is a web server, at port " <> show servicePort <> " (repeatable)"))
        base = SeedBase <$> strOption (long "name" <> metavar "NAME") <*> option (checked addressProblem) (long "address" <> metavar "A.B.C.D")
        checked problem = eitherReader (\s -> maybe (Right (Text.pack s)) (Left . Text.unpack) (problem (Text.pack s)))

image :: Parser ImageSeed
image =
    ImageSeed
        <$> strOption (long "out" <> metavar "DIR" <> Opt.help "where everything is made; the disk will belong to DIR's owner")
        <*> strOption (long "salmon-init" <> metavar "FILE" <> Opt.help "the static salmon-init")
        <*> optional (strOption (long "program" <> metavar "FILE" <> Opt.help "a static salmon-fleet-machine (default: this program)"))
        <*> strOption (long "follow-key" <> metavar "FILE" <> Opt.help "the public key whose documents the machines take (salmon-fleet keygen's .pub)")
        <*> option auto (long "registry-port" <> metavar "PORT" <> value 8090 <> Opt.help "where the registry listens, on the computer that runs the machines (default: 8090)")
        <*> option auto (long "every" <> metavar "SECONDS" <> value 5 <> Opt.help "how often a machine asks the registry (default: 5)")
        <*> option auto (long "size-gb" <> metavar "N" <> value 4 <> Opt.help "how large a machine's disk may grow (default: 4)")

-- | It is written into nginx's configuration and read off a web page.
versionProblem :: Text -> Maybe Text
versionProblem v
    | Text.null v || Text.length v > 40 || not (Text.all ok v) = Just "a version is 1 to 40 letters, digits, dots, _ and -"
    | otherwise = Nothing
  where
    ok c = isAscii c && (isAsciiLower c || c `elem` ['A' .. 'Z'] || isDigit c || c `elem` ("._-" :: String))

addressProblem, backendProblem :: Text -> Maybe Text
addressProblem a = if (showIPv4 <$> parseIPv4 a) == Just a then Nothing else Just (Text.take 40 a <> " is not an address A.B.C.D")
backendProblem = addressProblem

data Spec
    = BaseSpec Text Text
    | WebSpec Text
    | FrontSpec [Text]
    | ImageSpec Image
    deriving (Eq, Show, Generic)

instance FromJSON Spec
instance ToJSON Spec

data Image = Image
    { image_out :: FilePath
    , image_init :: FilePath
    , image_program :: FilePath
    , image_key :: Text
    , image_fleet :: Fleet
    , image_size_gb :: Int
    }
    deriving (Eq, Show, Generic)

instance FromJSON Image
instance ToJSON Image

configure :: Configure IO Seed Spec
configure = Configure $ \s -> case s of
    SeedBase n a -> pure (BaseSpec n a)
    SeedWeb v -> pure (WebSpec v)
    -- nginx refuses a server that is named twice only by weight, not at all
    SeedFront bs -> pure (FrontSpec (nub bs))
    SeedImage i -> do
        key <- either (refuse . pure . ((Text.pack i.seed_key <> ": ") <>)) pure . Signature.parsePublicOnly =<< Text.readFile i.seed_key
        out <- makeAbsolute i.seed_out
        ini <- makeAbsolute i.seed_init
        prog <- maybe getExecutablePath makeAbsolute i.seed_program
        found <- forM [ini, prog] $ \f -> do
            static <- InitImage.fileIsStatic f
            pure [Text.pack f <> " is not a static program, and the machine starts only these" | static /= Just True]
        let wrong =
                concat found
                    <> ["--size-gb must be 2 or more" | i.seed_size_gb < 2]
                    <> ["--every must be 1 or more" | i.seed_every < 1]
                    <> ["--registry-port must be 1 to 65535" | i.seed_port < 1 || i.seed_port > 65535]
        unless (null wrong) (refuse wrong)
        pure (ImageSpec (Image out ini prog (Signature.publicKeyText key) (Fleet i.seed_port i.seed_every) i.seed_size_gb))
  where
    refuse :: [Text] -> IO a
    refuse = fail . Text.unpack . Text.intercalate "; "

{- | Why a machine does not take a document that its words alone would let
through: one service a machine, and nothing that is not a document's to say.
-}
documentProblems :: Follow.Document -> [Text]
documentProblems doc =
    concat [["seeds[" <> tshow n <> "]: a document declares web or front, nothing else" | not (service e)] | (n, e) <- zip [0 :: Int ..] doc.docSeeds]
        <> ["web and front listen on one port: a machine runs one of them, once" | length doc.docSeeds > 1]
  where
    service e = case e of
        Follow.SeedWords (w : _) -> w `elem` ["web", "front"]
        Follow.SeedWords [] -> False
        -- a directive goes past the checks of the words
        Follow.SeedDirective _ -> False

-------------------------------------------------------------------------------
-- In the machine

-- | What is the same for all machines, on their disk.
data Fleet = Fleet
    { fleet_registry_port :: Int
    , fleet_every_s :: Int
    }
    deriving (Eq, Show, Generic)

instance FromJSON Fleet
instance ToJSON Fleet

-- | What is a machine's own.
data Who = Who
    { who_label :: Text
    , who_address :: Text
    , who_hardware :: Text
    }
    deriving (Eq, Show)

-- | From the kernel's command line and the hardware addresses of the machine's cards.
whoAmI :: Text -> [Text] -> Either Text Who
whoAmI commandLine cards = do
    label <- case [l | w <- Text.words commandLine, Just l <- [Text.stripPrefix labelArg w]] of
        [l] -> Right l
        [] -> Left ("the kernel's command line has no " <> labelArg <> "LABEL")
        _ -> Left ("the kernel's command line has more than one " <> labelArg <> "LABEL")
    unless (goodLabel label) (Left ("the label " <> Text.take 60 label <> " is not one of small letters, digits and -, up to 50"))
    case [(a, Text.strip c) | c <- cards, Just a <- [addressIn c]] of
        [(a, c)] -> Right (Who label a c)
        [] -> Left "no network card has an address of the fleet in its hardware address (52:54:0a:...)"
        _ -> Left "more than one network card has an address of the fleet"
  where
    goodLabel l = not (Text.null l) && Text.length l <= 50 && Text.all (\c -> isAsciiLower c || isDigit c || c == '-') l && not ("-" `Text.isPrefixOf` l)

labelArg :: Text
labelArg = "salmon_fleet.label="

-- | The fleet's network is in 10.0.0.0\/8, which the other card's hardware address is not.
addressIn :: Text -> Maybe Text
addressIn card = case mapM byte (Text.splitOn ":" (Text.strip card)) of
    Just [0x52, 0x54, 10, b, c, d] -> Just (Text.intercalate "." (map tshow [10, b, c, d]))
    _ -> Nothing
  where
    byte t = case readHex (Text.unpack t) of
        [(n, "")] | Text.length t == 2, Text.all isHexDigit t -> Just (n :: Int)
        _ -> Nothing

-- | The hardware address for a card with this address.
hardwareOf :: IPv4 -> Text
hardwareOf a = Text.intercalate ":" ("52" : "54" : [two (a `shiftR` s .&. 255) | s <- [24, 16, 8, 0]])
  where
    two n = Text.justifyRight 2 '0' (Text.pack (showHex n ""))

-- | @web-21@ is the machine of the label @web@ whose address ends in 21.
whoName :: Who -> Text
whoName w = w.who_label <> "-" <> Text.takeWhileEnd (/= '.') w.who_address

whoWords :: Who -> [Text]
whoWords w = ["base", "--name", whoName w, "--address", w.who_address]

stateDir, fleetFile, keyFile :: FilePath
stateDir = "/var/lib/salmon-fleet-machine"
fleetFile = "/etc/salmon-fleet-machine.json"
keyFile = "/etc/salmon-fleet-machine.pub"

{- | The pull mode's options. An older document is refused, and while the
registry does not answer, or has a bad document, a machine asks less often,
half as often at the least.
-}
serveArguments :: Fleet -> Who -> [String]
serveArguments f w =
    ["--follow", registry, "--label", Text.unpack w.who_label, "--follow-key", keyFile]
        <> ["--follow-cache", stateDir </> "cache", "--follow-switch", stateDir </> "binaries", "--follow-refuse-older"]
        <> ["--follow-base", show f.fleet_every_s, "--follow-cap", show (2 * f.fleet_every_s), "--follow-debounce", "0", "--follow-timeout", "10"]
        <> ["--status-sink", registry <> "/status", "--status-sink-interval", show (max 5 f.fleet_every_s), "--status-sink-host", Text.unpack (whoName w)]
  where
    registry = "http://10.0.2.2:" <> show f.fleet_registry_port

data Report
    = ReportNetwork Net.Report
    | ReportService SalmonInit.Report
    | ReportSysctl Sysctl.Report
    | ReportTree Debootstrap.Report
    | ReportImage InitImage.Report
    deriving (Show)

{- | The fleet's own network, and qemu's, where the registry is. There is no
default route and no name server: a machine talks to nobody else.
-}
networks :: Text -> [Network]
networks address =
    [ Network (Net.interface (ByHardwareAddress (maybe "" hardwareOf (parseIPv4 address)))) [address <> "/24"] Nothing Nothing
    , Network (Net.interface (ByHardwareAddress hostCard)) ["10.0.2.15/24"] Nothing Nothing
    ]

-- | Of the card that leads to the computer the machine runs on.
hostCard :: Text
hostCard = "52:54:00:00:02:0f"

servicePort :: Int
servicePort = 8080

nginxConfig :: Text -> [Text] -> Text
nginxConfig name inHttp =
    Text.unlines $
        [ "# written by salmon-fleet-machine"
        , "daemon off;"
        , "user www-data;"
        , "worker_processes 1;"
        , "pid /run/nginx-" <> name <> ".pid;"
        , "events {}"
        , "http {"
        , -- PID 1's log is in memory and has no end
          "  access_log off;"
        , "  error_log stderr crit;"
        , "  default_type text/plain;"
        ]
            <> map ("  " <>) inHttp
            <> ["}"]

-- | Says who answers, down to the process.
webConfig :: Text -> Text
webConfig version =
    nginxConfig
        "web"
        ["server {", "  listen " <> tshow servicePort <> ";", "  location / { return 200 \"web " <> version <> " $hostname $pid\\n\"; }", "}"]

{- | A request goes to the next machine when one does not take it or does not
answer; one that failed is left alone for two seconds. @\/front@ is the front itself.
-}
frontConfig :: [Text] -> Text
frontConfig backends =
    nginxConfig "front" $
        ["upstream web {"]
            <> ["  server " <> b <> ":" <> tshow servicePort <> " max_fails=1 fail_timeout=2s;" | b <- backends]
            <> [ "}"
               , "server {"
               , "  listen " <> tshow servicePort <> ";"
               , "  location = /front { return 200 \"front " <> tshow (length backends) <> " $hostname $pid\\n\"; }"
               , "  location / {"
               , "    proxy_pass http://web;"
               , "    proxy_connect_timeout 1s;"
               , "    proxy_read_timeout 5s;"
               , "    proxy_next_upstream error timeout;"
               , "  }"
               , "}"
               ]

configOf :: Text -> FilePath
configOf name = "/etc/salmon-fleet-" <> Text.unpack name <> ".conf"

nginxUnit :: Text -> Text -> Systemd.Config
nginxUnit name what = unit name what "root" "0022" "/" "/usr/sbin/nginx" ["-e", "stderr", "-c", Text.pack (configOf name)]

webUnit, frontUnit :: Systemd.Config
webUnit = nginxUnit "web" "the web server"
frontUnit = nginxUnit "front" "the web server before the others"

nginx :: Reporter Report -> Client -> Text -> Systemd.Config -> Text -> Op
nginx r c name config text =
    -- SIGQUIT: it ends once the requests it has are answered
    started (contramap ReportService r) c config (Daemon.Stop sigQUIT (seconds 10)) [text]
        `inject` (FS.filecontents (FS.FileContents (configOf name) text)){predecessors = nodeps}

-------------------------------------------------------------------------------
-- The image

programPath :: FilePath
programPath = "/usr/sbin/salmon-fleet-machine"

-- | In the machine, beside the programs.
imageFiles :: Image -> [(FilePath, Text)]
imageFiles i =
    [ (fleetFile, Text.decodeUtf8 (LByteString.toStrict (Aeson.encode i.image_fleet)) <> "\n")
    , (keyFile, i.image_key <> "\n")
    ]

imageOps :: Reporter Report -> Image -> [Op]
imageOps r i = map packagesKept [diskOps (contramap ReportTree r) (contramap ReportImage r) disk', script "start.sh" startScript, script "registry.py" (registryScript i.image_fleet)]
  where
    disk' =
        Disk
            { disk_out = i.image_out
            , disk_init = i.image_init
            , disk_program = i.image_program
            , disk_program_at = programPath
            , disk_files = imageFiles i
            , disk_packages = Debootstrap.vmEssentials <> [Package "nginx"]
            , disk_hostname = "fleet"
            , disk_size_gb = i.image_size_gb
            , disk_kind = "fleet-machine-disk"
            }
    script name text =
        (FS.filecontentsWith (FS.Ownership Nothing Nothing (Just 0o755)) (FS.FileContents (i.image_out </> name) text)){predecessors = deps [FS.sharedDir (FS.Directory i.image_out)]}

{- | One machine. Its own disk holds only what differs from the one all machines
share. The machines' network is a multicast group on the loopback: frames of
one are seen by the others, and leave this computer never.
-}
startScript :: Text
startScript =
    Text.unlines
        [ "#!/bin/sh"
        , "# start.sh LABEL N [PORT [QEMU OPTION...]]"
        , "# Starts the machine LABEL-N, whose address is 10.77.0.N, its console here. With a PORT its web"
        , "# server is also at 127.0.0.1:PORT. Its disk, in machines/, is made when it first starts."
        , "set -eu"
        , "cd \"$(dirname \"$0\")\""
        , "label=${1:-} n=${2:-} port=${3:-}"
        , "case $label in '' | -* | *[!a-z0-9-]*) echo 'usage: start.sh LABEL N [PORT [QEMU OPTION...]]' >&2; exit 64 ;; esac"
        , "case $n in '' | 0* | *[!0-9]* | ????*) n=0 ;; esac"
        , "if [ \"$n\" -lt 2 ] || [ \"$n\" -gt 254 ]; then echo 'N is 2 to 254' >&2; exit 64; fi"
        , "case $port in '') forward= ;; *[!0-9]*) echo 'PORT is a number' >&2; exit 64 ;; *) forward=,hostfwd=tcp:127.0.0.1:$port-:" <> tshow servicePort <> " ;; esac"
        , "if [ $# -gt 3 ]; then shift 3; else set --; fi"
        , "mkdir -p machines"
        , "disk=machines/$label-$n.qcow2"
        , "if [ ! -e \"$disk\" ]; then"
        , "  qemu-img create -q -f qcow2 -b ../disk.img -F raw \"$disk.new\""
        , "  mv \"$disk.new\" \"$disk\""
        , "fi"
        , "if [ -w /dev/kvm ]; then set -- " <> Text.unwords (acceleration True) <> " \"$@\"; else set -- " <> Text.unwords (acceleration False) <> " \"$@\"; fi"
        , "exec qemu-system-x86_64 -name \"$label-$n\" -machine q35 -m 384 -smp 1 -nodefaults -display none \\"
        , "  -sandbox on,obsolete=deny,elevateprivileges=deny,spawn=deny,resourcecontrol=deny \\"
        , "  -kernel vmlinuz -initrd initrd.img \\"
        , "  -append \"" <> Text.unwords (["root=/dev/vda", "rw", "console=ttyS0", "net.ifnames=0", "biosdevname=0"] <> InitImage.initKernelArgs) <> " " <> labelArg <> "$label\" \\"
        , "  -drive \"if=none,id=disk,format=qcow2,file=$disk\" -device virtio-blk-pci,drive=disk \\"
        , "  -netdev socket,id=fleet,mcast=230.77.0.1:17700,localaddr=127.0.0.1 \\"
        , "  -device \"virtio-net-pci,netdev=fleet,romfile=,mac=" <> Text.intercalate ":" (take 5 (Text.splitOn ":" (maybe "" hardwareOf (parseIPv4 "10.77.0.0")))) <> ":$(printf %02x \"$n\")\" \\"
        , "  -netdev \"user,id=host$forward\" -device virtio-net-pci,netdev=host,romfile=,mac=" <> hostCard <> " \\"
        , "  -pidfile \"machines/$label-$n.pid\" -device virtio-rng-pci -serial \"${CONSOLE:-mon:stdio}\" \"$@\""
        ]

{- | The registry and the status sink in one: a directory served over HTTP, and
the newest status of each machine as a file. Only this computer, and so the
machines on it, can reach it.
-}
registryScript :: Fleet -> Text
registryScript f =
    Text.unlines
        [ "#!/usr/bin/env python3"
        , "# Serves registry/ beside this file to the machines, and keeps what they say of themselves in statuses/."
        , "import http.server, json, os, threading"
        , "here = os.path.dirname(os.path.abspath(__file__))"
        , "for d in ('registry', 'statuses'): os.makedirs(os.path.join(here, d), exist_ok=True)"
        , "class H(http.server.SimpleHTTPRequestHandler):"
        , "    timeout = 30"
        , "    def __init__(self, *a): super().__init__(*a, directory=os.path.join(here, 'registry'))"
        , "    def log_message(self, *a): pass"
        , "    def do_POST(self):"
        , "        body = self.rfile.read(int(self.headers['Content-Length']))"
        , "        name = ''.join(c for c in str(json.loads(body)['host']) if c.isalnum() or c == '-')"
        , "        new = os.path.join(here, 'statuses', 'new-%d' % threading.get_ident())"
        , "        with open(new, 'wb') as out: out.write(body)"
        , "        os.replace(new, os.path.join(here, 'statuses', name + '.json'))"
        , "        self.send_response(204)"
        , "        self.end_headers()"
        , "http.server.ThreadingHTTPServer(('127.0.0.1', " <> tshow f.fleet_registry_port <> "), H).serve_forever()"
        ]

-------------------------------------------------------------------------------

program :: Reporter Report -> Client -> Track' Spec
program r c = Track $ \s -> case s of
    BaseSpec name address -> group' (Sysctl.set (contramap ReportSysctl r) ignoreTrack (Sysctl.Setting "kernel.hostname" name) : map (Net.network (contramap ReportNetwork r)) (networks address))
    WebSpec version -> group' [nginx r c "web" webUnit (webConfig version)]
    FrontSpec backends -> group' [nginx r c "front" frontUnit (frontConfig backends)]
    ImageSpec i -> group' (imageOps r i)
  where
    group' ops = OpGraph (deps ops) Actionless

say :: Reporter Report
say = ReporterM $ \rep -> Text.putStrLn ("salmon-fleet-machine: node: " <> Text.map (\ch -> if ch `elem` ['\n', '\r'] then ' ' else ch) (tshow rep))

{- | On a machine of the fleet the program follows the registry, whoever starts
it; elsewhere it is a command line. The network is set up before the loop, which
asks the registry first of all, and is also what the loop declares first, so that it is tended.
-}
main' :: IO ()
main' = do
    args <- getArgs
    under <- isJust <$> lookupEnv P.channelEnv
    here <- doesFileExist fleetFile
    if not here
        then roleMain role UpDownText.reportText configure (program say)
        else do
            withPath
            fleet <- either die' pure =<< Aeson.eitherDecodeFileStrict fleetFile
            who <- either (die' . Text.unpack) pure =<< (whoAmI <$> Text.readFile "/proc/cmdline" <*> cards)
            let words' = map Text.unpack (whoWords who)
                track = program say
            unless (not under || not (null args)) $ do
                client <- SalmonInit.newClient (fail "not for a service")
                _ <- upTree UpDownText.reportText (pure . runIdentity) (run (track client) (BaseSpec (whoName who) who.who_address))
                pure ()
            roleMainHooked
                ( \h ->
                    h
                        { CLI.hookFirstLines = [Serve.Batch [(Serve.Origin "machine", Serve.Declare Serve.Add words')]] <> h.hookFirstLines
                        , CLI.hookDocument = Just documentProblems
                        }
                )
                role{roleServeArgs = serveArguments fleet who}
                Serve.reportText
                UpDownText.reportText
                []
                configure
                track
  where
    die' why = hPutStrLn stderr ("salmon-fleet-machine: " <> why) >> exitFailure
    cards = do
        names <- sort <$> listDirectory "/sys/class/net"
        forM names $ \n -> Text.readFile ("/sys/class/net" </> n </> "address")

tshow :: (Show a) => a -> Text
tshow = Text.pack . show
