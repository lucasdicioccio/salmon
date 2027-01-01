{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE FlexibleContexts #-}

{- | A Debian machine without systemd: @salmon-init@ is PID 1, one static
program is its supervisor, and it runs a network, sshd and Postgres
(@resources\/database-machine.md@ is the guide, @specs\/salmon-as-init.md@ the
design). The program is @salmon-database-machine@, with two seeds:

* @machine@ is what the machine is. Its words are in the boot document
  (@\/etc\/salmon-init.json@) and read at every power-on. It is for a machine
  under @salmon-init@: a service is a node that only PID 1 can start.
* @image@ makes the disk of such a machine, on the machine where it is
  built, as root: a Debian tree, @salmon-init@, this program, the boot
  document, and one ext4 file system of it all. The kernel and its initrd are
  put beside it, with the script that starts qemu.

What is made where:

* The owner's public key is in the boot document. Their private key is never
  asked for, and 'authorizedKeyProblem' refuses a file that holds one.
* The host key of sshd, the password of the database and the key of its TLS
  certificate are made by the machine when it first starts, so no image holds
  them. Neither is shown: the
  password is read over ssh, from 'passwordPath'.
* The cluster is made then too, beside the one that Debian's package makes and
  that nothing here starts.

A disk that is there is never written again ('disk'): it holds a machine's
data.
-}
module SreBox.DatabaseMachine (
    main',
    role,

    -- * Seeds and directives
    Seed (..),
    ImageSeed (..),
    Machine (..),
    Spec (..),
    Image (..),
    defaultMachine,
    machineWords,
    machineProblems,
    authorizedKeyProblem,
    databaseNameProblem,
    chooseVersion,
    configure,
    program,

    -- * In the machine
    machineNetwork,
    sshdConfig,
    postgresConfig,
    hbaFile,
    sshdUnit,
    postgresUnit,
    passwordPath,
    hostKeyPath,
    notEmpty,

    -- * The image
    programPath,
    initConfig,
    bootDocument,
    packages,
    disk,
    imageInputs,
    Start (..),
    defaultStart,
    startArgs,
    acceleration,
    startScript,
) where

import Control.Exception (IOException, evaluate, throwIO, try)
import Control.Monad (filterM, forM_, unless, when)
import Data.Aeson (FromJSON, ToJSON, object, (.=))
import qualified Data.Aeson as Aeson
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Base64 as Base64
import qualified Data.ByteString.Lazy as LByteString
import Data.Char (isAscii, isAsciiLower, isControl, isDigit)
import Data.Functor.Contravariant (contramap)
import Data.List (isSuffixOf, sortOn)
import qualified Data.List.NonEmpty as NonEmpty
import Data.Maybe (isJust, maybeToList)
import Data.Ord (Down (..))
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Text.IO as Text
import GHC.Generics (Generic)
import Options.Applicative (Parser, auto, command, helper, info, long, many, metavar, option, optional, progDesc, some, strOption, subparser, value, (<**>))
import qualified Options.Applicative as Opt
import Options.Generic (ParseRecord (..))
import System.Directory (copyFile, doesDirectoryExist, doesFileExist, getFileSize, listDirectory, makeAbsolute, removeFile, renameFile)
import System.Environment (getExecutablePath, lookupEnv, setEnv)
import System.FilePath ((</>))
import qualified System.Posix.Files as Posix
import System.Posix.Signals (sigINT, sigTERM)
import System.Process (proc)
import Text.Read (readMaybe)

import Salmon.Actions.UpDown (CheckResult (..))
import Salmon.Builtin.Extension
import Salmon.Builtin.Nodes.Binary (execDetached)
import qualified Salmon.Builtin.Nodes.Certificates as Certificates
import qualified Salmon.Builtin.Nodes.Daemon as Daemon
import qualified Salmon.Builtin.Nodes.Debian.Debootstrap as Debootstrap
import qualified Salmon.Builtin.Nodes.Debian.OS as Debian
import Salmon.Builtin.Nodes.Debian.Package (Package (..), packagesKept)
import qualified Salmon.Builtin.Nodes.Filesystem as FS
import Salmon.Builtin.Nodes.InitImage (InitImage (..), Placement (..), Source (..))
import qualified Salmon.Builtin.Nodes.InitImage as InitImage
import qualified Salmon.Builtin.Nodes.Keys as Keys
import Salmon.Builtin.Nodes.NetInterface (Network (..), Selector (..))
import qualified Salmon.Builtin.Nodes.NetInterface as Net
import qualified Salmon.Builtin.Nodes.Postgres as Postgres
import Salmon.Builtin.Nodes.Qemu (resolveKernelInitrd)
import Salmon.Builtin.Nodes.Readiness (pgIsReady, untilProbe, waitUntil)
import qualified Salmon.Builtin.Nodes.Secrets as Secrets
import Salmon.Builtin.Nodes.SalmonInit (Client, Service (..), service)
import qualified Salmon.Builtin.Nodes.SalmonInit as SalmonInit
import Salmon.Builtin.Nodes.SalmonInit.FromSystemd (Converted (..), describeRefusal, fromConfig)
import qualified Salmon.Builtin.Nodes.SalmonInit.Protocol as P
import qualified Salmon.Builtin.Nodes.Sysctl as Sysctl
import qualified Salmon.Builtin.Nodes.Systemd as Systemd
import Salmon.Builtin.Netlink (parseCidr)
import Salmon.Builtin.RoleSupervisor (Role (..), defaultRole, roleMain)
import Salmon.Op.Actions (Actions (..))
import Salmon.Op.Configure (Configure (..))
import Salmon.Op.OpGraph (OpGraph (..), inject)
import Salmon.Op.Ref (mkRef)
import Salmon.Op.Supervision (Restart (Always), Supervision (..), defaultSupervision, seconds, supervised)
import Salmon.Op.Track (Track (..))
import Salmon.Reporter (Reporter, ReporterM (..))
import qualified Salmon.Reporter.UpDownText as UpDownText
import SreBox.MinimalImage (sha256File, sha256Text)

role :: Role
role = defaultRole "salmon-database-machine"

-------------------------------------------------------------------------------
-- Seeds and directives

-- | What the machine is. All of it is public.
data Machine = Machine
    { machine_hostname :: Text
    , machine_address :: Text
    -- ^ @A.B.C.D\/N@, of @eth0@
    , machine_gateway :: Maybe Text
    , machine_nameservers :: [Text]
    , machine_authorized_keys :: [Text]
    -- ^ public keys, one line each, that may log in as root
    , machine_database :: Text
    -- ^ the database, and the role that owns it
    , machine_postgres_from :: [Text]
    -- ^ the networks that may reach it, @A.B.C.D\/N@; none is the machine alone
    }
    deriving (Eq, Show, Generic)

instance FromJSON Machine
instance ToJSON Machine

-- | In qemu's own network, with nobody allowed in yet.
defaultMachine :: Machine
defaultMachine =
    Machine
        { machine_hostname = "database-machine"
        , machine_address = "10.0.2.15/24"
        , machine_gateway = Just "10.0.2.2"
        , machine_nameservers = ["10.0.2.3"]
        , machine_authorized_keys = []
        , machine_database = "app"
        , machine_postgres_from = ["10.0.2.0/24"]
        }

data ImageSeed = ImageSeed
    { seed_out :: FilePath
    , seed_init :: FilePath
    , seed_program :: Maybe FilePath
    , seed_key_files :: [FilePath]
    , seed_size_gb :: Int
    , seed_machine :: Machine
    }
    deriving (Eq, Show)

data Seed
    = SeedMachine Machine
    | SeedImage ImageSeed
    deriving (Eq, Show)

instance ParseRecord Seed where
    parseRecord = seeds <**> helper
      where
        seeds =
            subparser $
                command "machine" (info ((SeedMachine <$> (machine <*> keys)) <**> helper) (progDesc "the network, sshd and Postgres of this machine; for a machine under salmon-init"))
                    <> command "image" (info ((SeedImage <$> image) <**> helper) (progDesc "the disk of such a machine, and the script that starts it in qemu; run up needs root"))
        keys = many (strOption (long "authorized-key" <> metavar "LINE" <> Opt.help "a public key that may log in as root (repeatable)"))
        image =
            ImageSeed
                <$> strOption (long "out" <> metavar "DIR" <> Opt.help "where everything is made; the disk will belong to DIR's owner")
                <*> strOption (long "salmon-init" <> metavar "FILE" <> Opt.help "the static salmon-init")
                <*> optional (strOption (long "program" <> metavar "FILE" <> Opt.help "a static salmon-database-machine (default: this program)"))
                <*> some (strOption (long "authorized-key-file" <> metavar "FILE" <> Opt.help "a public key file (id_ed25519.pub): who may log in as root (repeatable)"))
                <*> option auto (long "size-gb" <> metavar "N" <> value 8 <> Opt.help "how large the disk may grow (default: 8)")
                <*> (machine <*> pure [])

-- | All but the keys.
machine :: Parser ([Text] -> Machine)
machine =
    (\h a g n d f k -> Machine h a g n k d f)
        <$> strOption (long "hostname" <> metavar "NAME" <> value d.machine_hostname <> Opt.help "the machine's name (default: database-machine)")
        <*> strOption (long "address" <> metavar "A.B.C.D/N" <> value d.machine_address <> Opt.help "the address of eth0 (default: 10.0.2.15/24, in qemu's own network)")
        <*> (fromDash <$> strOption (long "gateway" <> metavar "A.B.C.D" <> value "10.0.2.2" <> Opt.help "where the default route goes, - for none (default: 10.0.2.2)"))
        <*> (or' d.machine_nameservers <$> many (strOption (long "nameserver" <> metavar "A.B.C.D" <> Opt.help "whom to ask for names, up to three, - for nobody (default: 10.0.2.3)")))
        <*> strOption (long "database" <> metavar "NAME" <> value d.machine_database <> Opt.help "the database, and the role that owns it (default: app)")
        <*> (or' d.machine_postgres_from <$> many (strOption (long "postgres-from" <> metavar "A.B.C.D/N" <> Opt.help "a network that may reach the database, with a password and TLS, - for none (repeatable; default: 10.0.2.0/24)")))
  where
    d = defaultMachine
    fromDash x = if x == "-" then Nothing else Just x
    or' dflt xs = case xs of [] -> dflt; ["-"] -> []; _ -> xs

-- | The seed's words for this machine: what the parser reads back as it.
machineWords :: Machine -> [Text]
machineWords m =
    concat
        [ ["machine", "--hostname", m.machine_hostname, "--address", m.machine_address]
        , ["--gateway", maybe "-" id m.machine_gateway]
        , repeated "--nameserver" m.machine_nameservers
        , ["--database", m.machine_database]
        , repeated "--postgres-from" m.machine_postgres_from
        , concat [["--authorized-key", k] | k <- m.machine_authorized_keys]
        ]
  where
    repeated o xs = concat [[o, x] | x <- if null xs then ["-"] else xs]

data Spec
    = -- | the machine, and the major version of Postgres found on it
      MachineSpec Machine Text
    | ImageSpec Image
    deriving (Eq, Show, Generic)

instance FromJSON Spec
instance ToJSON Spec

data Image = Image
    { image_out :: FilePath
    , image_init :: FilePath
    , image_program :: FilePath
    , image_size_gb :: Int
    , image_machine :: Machine
    }
    deriving (Eq, Show, Generic)

instance FromJSON Image
instance ToJSON Image

configure :: Configure IO Seed Spec
configure = Configure $ \s -> case s of
    SeedMachine m -> do
        refuse (machineProblems m)
        MachineSpec m <$> installedVersion
    SeedImage i -> do
        found <- mapM keyIn i.seed_key_files
        out <- makeAbsolute i.seed_out
        ini <- makeAbsolute i.seed_init
        prog <- maybe getExecutablePath makeAbsolute i.seed_program
        let m = i.seed_machine{machine_authorized_keys = [k | Right k <- found]}
        refuse ([e | Left e <- found] <> machineProblems m <> [n <> " must be 2 or more" | n <- ["--size-gb"], i.seed_size_gb < 2])
        forM_ [ini, prog] $ \f -> do
            static <- InitImage.fileIsStatic f
            unless (static == Just True) $ refuse [Text.pack f <> " is not a static program, and the machine starts only these"]
        pure (ImageSpec (Image out ini prog i.seed_size_gb m))
  where
    refuse ps = unless (null ps) $ fail (Text.unpack (Text.intercalate "; " ps))
    -- never shows what the file holds: it may be the private key
    keyIn f = do
        bytes <- ByteString.readFile f
        let t = either (const "") Text.strip (Text.decodeUtf8' bytes)
        pure (maybe (Right t) (Left . ((Text.pack f <> ": ") <>)) (authorizedKeyProblem t))

-- | The installed major version whose cluster this machine has, or the newest.
installedVersion :: IO Text
installedVersion = do
    installed <- either (\e -> const [] (e :: IOException)) id <$> try (listDirectory "/usr/lib/postgresql")
    mine <- filterM (\v -> doesDirectoryExist ("/etc/postgresql" </> v </> Text.unpack clusterName)) installed
    maybe (fail "no Postgres in /usr/lib/postgresql") pure (chooseVersion (map Text.pack installed) (map Text.pack mine))

{- | Of the installed versions, the one that has the machine's cluster: a
newer one that an upgrade brings must not start beside the data. Without a
cluster, the newest.
-}
chooseVersion :: [Text] -> [Text] -> Maybe Text
chooseVersion installed mine = case newest (filter (`elem` mine) installed) of
    Just v -> Just v
    Nothing -> newest installed
  where
    newest vs = case sortOn (Down . fst) [(n, v) | v <- vs, Just n <- [readMaybe (Text.unpack v) :: Maybe Int], Text.all isDigit v] of
        (_, v) : _ -> Just v
        [] -> Nothing

machineProblems :: Machine -> [Text]
machineProblems m =
    concat
        [ Net.networkProblems (machineNetwork m)
        , ["hostname: " <> m.machine_hostname <> " is not a name of small letters, digits and -" | not (goodHost m.machine_hostname)]
        , maybeToList (databaseNameProblem m.machine_database)
        , ["postgres-from: " <> c <> " is not A.B.C.D/N" | c <- m.machine_postgres_from, not (isJust (parseCidr c))]
        , ["nobody could log in: no public key" | null m.machine_authorized_keys]
        , ["authorized key " <> tshow n <> ": " <> p | (n, k) <- zip [1 :: Int ..] m.machine_authorized_keys, Just p <- [authorizedKeyProblem k]]
        ]
  where
    goodHost h =
        not (Text.null h)
            && Text.length h <= 63
            && Text.all (\c -> isAsciiLower c || isDigit c || c == '-') h
            && not ("-" `Text.isPrefixOf` h || "-" `Text.isSuffixOf` h)

{- | Why this line cannot be a user's line of an @authorized_keys@, or
nothing. Plainly @TYPE BASE64 [COMMENT]@: no options before it, and the type
inside the key is the one before it. The key itself is never said.
-}
authorizedKeyProblem :: Text -> Maybe Text
authorizedKeyProblem line
    | "PRIVATE KEY" `Text.isInfixOf` line = Just "this is a private key; give the .pub file"
    | Text.any isControl line = Just "more than one line, or a control character"
    | otherwise = case Text.words line of
        kind : blob : _
            | kind `notElem` keyTypes -> Just "it does not begin with a type of key that sshd knows"
            | Right bytes <- Base64.decode (Text.encodeUtf8 blob)
            , Just (first : rest) <- fields bytes
            , first == Text.encodeUtf8 kind
            , not (null rest) ->
                Nothing
            | otherwise -> Just "the key after its type is cut off or spoilt"
        _ -> Just "not a public key (TYPE KEY COMMENT)"
  where
    -- a public key is fields, each with its length before it
    fields b
        | ByteString.null b = Just []
        | ByteString.length b < 4 = Nothing
        | n > ByteString.length b - 4 = Nothing
        | otherwise = (ByteString.take n (ByteString.drop 4 b) :) <$> fields (ByteString.drop (4 + n) b)
      where
        n = ByteString.foldl' (\a x -> a * 256 + fromIntegral x) 0 (ByteString.take 4 b) :: Int

keyTypes :: [Text]
keyTypes =
    [ "ssh-ed25519"
    , "ssh-rsa"
    , "ecdsa-sha2-nistp256"
    , "ecdsa-sha2-nistp384"
    , "ecdsa-sha2-nistp521"
    , "sk-ssh-ed25519@openssh.com"
    , "sk-ecdsa-sha2-nistp256@openssh.com"
    ]

-- | A name that needs no quotes in SQL or in @pg_hba.conf@, and is nobody else's.
databaseNameProblem :: Text -> Maybe Text
databaseNameProblem n
    | not good = Just ("database: " <> n <> " is not a name of small letters, digits and _, up to 63, that begins with a letter")
    | n `elem` reserved || "pg_" `Text.isPrefixOf` n = Just ("database: " <> n <> " is a name that Postgres uses itself")
    | otherwise = Nothing
  where
    good = Text.length n <= 63 && maybe False (isAsciiLower . fst) (Text.uncons n) && Text.all (\c -> isAscii c && (isAsciiLower c || isDigit c || c == '_')) n
    reserved = ["postgres", "template0", "template1", "all", "sameuser", "samerole", "samegroup", "replication", "public", "none"]

-------------------------------------------------------------------------------
-- In the machine

data Report
    = ReportNetwork Net.Report
    | ReportService SalmonInit.Report
    | ReportPostgres Postgres.Report
    | ReportKeys Keys.Report
    | ReportSecrets Secrets.Report
    | ReportCertificates Certificates.Report
    | ReportSysctl Sysctl.Report
    | ReportTree Debootstrap.Report
    | ReportImage InitImage.Report
    deriving (Show)

clusterName :: Text
clusterName = "machine"

configDir :: FilePath
configDir = "/etc/salmon-database-machine"

hostKeyPath :: FilePath
hostKeyPath = configDir </> "ssh_host_ed25519_key"

tlsDir :: FilePath
tlsDir = configDir </> "tls"

tlsCertificatePath :: FilePath
tlsCertificatePath = tlsDir </> "certificate.pem"

-- | Of the database's owner; in root's home, which nobody else can enter.
passwordPath :: FilePath
passwordPath = "/root/database/password"

-- | @eth0@ with the machine's address, route and name servers.
machineNetwork :: Machine -> Network
machineNetwork m =
    Network
        { network_interface = Net.interface (ByName "eth0")
        , network_addresses = [m.machine_address]
        , network_gateway = m.machine_gateway
        , network_resolver = if null m.machine_nameservers then Nothing else Just (Net.systemResolver m.machine_nameservers)
        }

-- | Keys only, and root only: there is no other account to log in to.
sshdConfig :: Text
sshdConfig =
    Text.unlines
        [ "# written by salmon-database-machine"
        , "AddressFamily inet"
        , "Port 22"
        , "HostKey " <> Text.pack hostKeyPath
        , "AuthorizedKeysFile " <> Text.pack (configDir </> "authorized_keys")
        , "AuthenticationMethods publickey"
        , "PasswordAuthentication no"
        , "KbdInteractiveAuthentication no"
        , "PermitRootLogin prohibit-password"
        , "AllowUsers root"
        , "UsePAM no"
        , "X11Forwarding no"
        , "PidFile none"
        , "Subsystem sftp internal-sftp"
        ]

{- | The cluster's own configuration, and after it what the machine decides.
Its log is a week of files that are written over, not PID 1's log in memory.
-}
postgresConfig :: Text -> Text
postgresConfig version =
    Text.unlines
        [ "# written by salmon-database-machine"
        , "include '" <> clusterConfigDir version <> "/postgresql.conf'"
        , "listen_addresses = '*'"
        , "port = 5432"
        , "ssl = on"
        , "ssl_cert_file = '" <> Text.pack tlsCertificatePath <> "'"
        , "ssl_key_file = '" <> Text.pack (tlsDir </> "key.pem") <> "'"
        , -- 'Postgres.createCluster' has initdb choose md5, which pg_hba.conf here does not take
          "password_encryption = scram-sha-256"
        , "hba_file = '" <> Text.pack (configDir </> "pg_hba.conf") <> "'"
        , "logging_collector = on"
        , "log_directory = '/var/log/postgresql'"
        , "log_filename = 'machine-%a.log'"
        , "log_rotation_age = 1d"
        , "log_rotation_size = 0"
        , "log_truncate_on_rotation = on"
        ]

clusterConfigDir :: Text -> Text
clusterConfigDir version = "/etc/postgresql/" <> version <> "/" <> clusterName

-- | The accounts of the machine as themselves; the owner from its networks.
hbaFile :: Machine -> Text
hbaFile m =
    Text.unlines $
        ["# written by salmon-database-machine", "local all all peer"]
            <> [Text.unwords ["hostssl", m.machine_database, m.machine_database, c, "scram-sha-256"] | c <- m.machine_postgres_from]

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

sshdUnit :: Systemd.Config
sshdUnit = unit "sshd" "OpenSSH" "root" "0022" "/" "/usr/sbin/sshd" ["-D", "-e", "-f", Text.pack (configDir </> "sshd_config")]

postgresUnit :: Text -> Systemd.Config
postgresUnit version =
    unit "postgres" "PostgreSQL" "postgres" "0077" "/var/lib/postgresql" ("/usr/lib/postgresql" </> Text.unpack version </> "bin/postgres") $
        ["-D", "/var/lib/postgresql/" <> version <> "/" <> clusterName, "-c", "config_file=" <> Text.pack (configDir </> "postgresql.conf")]

{- | The unit as a service of PID 1, kept running whatever its exit says.
What its files say is in its notes, so that a change restarts it.
-}
started :: Reporter Report -> Client -> Systemd.Config -> Daemon.Stop -> [Text] -> Op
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
            service (contramap ReportService r) c $
                let s = conv.converted_service
                 in s
                        { service_stop = stop
                        , service_shorthand = Just ("svc-" <> s.service_spawn.spawn_slot)
                        , service_notes = s.service_notes <> ["files: " <> FS.hashBytes (Text.encodeUtf8 (Text.concat files))]
                        }

machineOps :: Reporter Report -> Client -> Machine -> Text -> [Op]
machineOps r c m version =
    [ Sysctl.set (contramap ReportSysctl r) ignoreTrack (Sysctl.Setting "kernel.hostname" m.machine_hostname)
    , Net.network (contramap ReportNetwork r) (machineNetwork m)
    , sshd
    , owned
    ]
  where
    write name contents' = FS.filecontents (FS.FileContents (configDir </> name) (contents' :: Text))

    -- sshd needs no address to listen, and does not go down with one
    sshd = started r c sshdUnit (Daemon.Stop sigTERM (seconds 5)) [sshdConfig] `inject` kept "ssh" [hostKey, write "sshd_config" sshdConfig, write "authorized_keys" (Text.unlines m.machine_authorized_keys), FS.dir (FS.Directory "/run/sshd")]
    hostKey = Keys.sshKey (contramap ReportKeys r) ignoreTrack (Keys.SSHKeyPair Keys.ED25519 configDir "ssh_host_ed25519_key") `inject` notEmpty hostKeyPath

    password = Secrets.sharedSecretFile (contramap ReportSecrets r) ignoreTrack (Secrets.Secret Secrets.Hex 24 passwordPath) `inject` notEmpty passwordPath
    cluster = Postgres.createCluster pg ignoreTrack ignoreTrack clusterName 5432
    postgres =
        -- SIGINT: clients are cut off, and the cluster is closed properly
        started r c (postgresUnit version) (Daemon.Stop sigINT (seconds 20)) [postgresConfig version, hbaFile m]
            `inject` kept
                "postgres"
                [ password
                , cluster
                , Certificates.tlsKey (contramap ReportCertificates r) ignoreTrack tlsKey `inject` notEmpty (Certificates.keyPath tlsKey)
                , tlsKeyOwned `inject` certificate
                , write "postgresql.conf" (postgresConfig version)
                , write "pg_hba.conf" (hbaFile m)
                , FS.dirWith (FS.Ownership (Just "postgres") (Just "postgres") (Just 0o2775)) (FS.Directory "/run/postgresql")
                ]
    -- its own, signed by itself: it hides the traffic, and says nothing of who answers
    certificate =
        Certificates.selfSignForDays 3650 (contramap ReportCertificates r) ignoreTrack $
            Certificates.SelfSigned tlsCertificatePath (Certificates.SigningRequest (Certificates.Domain m.machine_hostname) tlsKey tlsDir "request.csr")
    tlsKey = Certificates.Key Certificates.RSA2048 tlsDir "key.pem"
    tlsKeyOwned = FS.ownedFile (FS.FileOwnership (Certificates.keyPath tlsKey) (Just "postgres") (Just "postgres") 0o600)
    -- asks once: the nodes on it are tried again until it answers
    ready = waitUntil (untilProbe "database-machine-postgres" (pgIsReady "/run/postgresql" 5432) 0) `inject` postgres

    pg = contramap ReportPostgres r
    server = Track (const ready)
    db = Postgres.Database m.machine_database
    owner = Postgres.User m.machine_database
    database = Postgres.database pg server ignoreTrack 5432 db
    user = Postgres.userPassFile pg server ignoreTrack 5432 (FS.PreExisting passwordPath) owner
    owned = Postgres.databaseOnwership pg server ignoreTrack 5432 ignoreTrack db (Track (const user)) (Postgres.UserRole owner) `inject` database

{- | A file that is made once must not be an empty one: that is what a power
cut soon after it was written can leave, and a maker that only asks whether
the file is there would leave it so.
-}
notEmpty :: FilePath -> Op
notEmpty path =
    op "not-an-empty-file" nodeps $ \actions ->
        actions
            { ref = mkRef "not-an-empty-file" path
            , help = "removes " <> Text.pack path <> " if a power cut left it empty"
            , check = (\e -> if e then Failure "it is empty" else Success) <$> empty
            , up = empty >>= \e -> when e (removeFile path)
            }
  where
    empty = doesFileExist path >>= \there -> if there then (== 0) <$> getFileSize path else pure False

-- | These, and on the disk itself: what a first start makes outlives a power cut after it.
kept :: Text -> [Op] -> Op
kept what before =
    op "kept-on-disk" (deps before) $ \actions ->
        actions
            { ref = mkRef "kept-on-disk" what
            , help = "has the kernel write to the disk what " <> what <> " stands on"
            , up = () <$ execDetached (proc "sync" [])
            }

-------------------------------------------------------------------------------
-- The image

programPath :: FilePath
programPath = "/usr/sbin/salmon-database-machine"

-- | Nobody has a password, so there is no login on the console to offer.
initConfig :: Text
initConfig =
    Text.unlines
        [ "[slot.console]"
        , "command = none"
        , "[slot.supervisor]"
        , "command = " <> Text.pack programPath
        ]

bootDocument :: Machine -> Text
bootDocument m =
    Text.decodeUtf8 . LByteString.toStrict . Aeson.encode $
        object
            [ "salmon" .= (1 :: Int)
            , "id" .= m.machine_hostname
            , "seeds" .= [object ["seed" .= machineWords m]]
            ]

-- | A kernel and sshd; Postgres; @openssl@ makes the password.
packages :: [Package]
packages = Debootstrap.vmEssentials <> [Package "postgresql", Package "openssl", Package "procps"]

treeOf :: Image -> FilePath
treeOf i = i.image_out </> "tree"

imageOps :: Reporter Report -> Image -> [Op]
imageOps r i = packagesKept <$> [disk i assembled, script]
  where
    out = FS.sharedDir (FS.Directory i.image_out)
    tree =
        Debootstrap.hostname (treeOf i) i.image_machine.machine_hostname
            `inject` (Debootstrap.rootTree (contramap ReportTree r) Debian.debootstrap (Debootstrap.RootTree Debootstrap.Stable (treeOf i) packages) `inject` out)
    assembled =
        InitImage.assemble (contramap ReportImage r) tree $
            InitImage
                { imageRoot = treeOf i
                , imageInit = i.image_init
                , imageExtras =
                    [ Placement (FromHostFile i.image_program) programPath 0o755
                    , Placement (Literal initConfig) "/etc/salmon-init.conf" 0o644
                    , Placement (Literal (bootDocument i.image_machine)) "/etc/salmon-init.json" 0o644
                    , -- the builder's own, copied by debootstrap: the machine writes its own
                      Placement (Literal "") "/etc/resolv.conf" 0o644
                    ]
                }
    script =
        (FS.filecontentsWith (FS.Ownership Nothing Nothing (Just 0o755)) (FS.FileContents (i.image_out </> "start.sh") (startScript defaultStart))){predecessors = deps [out]}

-- | What a disk is made from, one line each: the digests of the programs and the texts.
imageInputs :: Image -> IO [Text]
imageInputs i = do
    programs <- mapM (\f -> sha256File f >>= evaluate) [i.image_init, i.image_program]
    pure $
        programs
            <> [ sha256Text initConfig
               , sha256Text (bootDocument i.image_machine)
               , Text.unwords [p.pkgName | p <- packages]
               , tshow i.image_size_gb <> " GB"
               ]

{- | The disk of the machine, its kernel and its initrd, from the tree.

A disk that is there is not written again, whatever was declared since: a
machine that ran on it has its data there. Made from something else, it is a
failure that says so. @down@ leaves it.
-}
disk :: Image -> Op -> Op
disk i assembled =
    op "database-machine-disk" (deps [assembled]) $ \actions ->
        actions
            { ref = mkRef "database-machine-disk" path
            , help = "makes " <> Text.pack path <> ", the disk of a machine, from " <> Text.pack (treeOf i)
            , notes =
                [ "ext4, at most " <> tshow i.image_size_gb <> " GB, belongs to the owner of " <> Text.pack i.image_out
                , "never written again once it is there, and left by down: it holds the machine's data"
                ]
            , check = do
                there <- doesFileExist path
                if there then same else pure (Failure "there is no disk yet")
            , up = do
                there <- doesFileExist path
                when there $
                    throwIO (userError (path <> " is there, made from something else, and may hold a machine's data: move it away, or give another --out"))
                wanted <- imageInputs i
                (kernel, initrd) <- resolveKernelInitrd (treeOf i)
                debs <- listDirectory archives
                forM_ [archives </> d | d <- debs, ".deb" `isSuffixOf` d] removeFile
                owner <- Posix.getFileStatus i.image_out
                let give mode f = Posix.setFileMode f mode >> Posix.setOwnerAndGroup f (Posix.fileOwner owner) (Posix.fileGroup owner)
                copyFile kernel (i.image_out </> "vmlinuz") >> give 0o644 (i.image_out </> "vmlinuz")
                copyFile initrd (i.image_out </> "initrd.img") >> give 0o644 (i.image_out </> "initrd.img")
                ByteString.writeFile partial ""
                give 0o600 partial
                _ <- execDetached (proc "truncate" ["--size", show i.image_size_gb <> "G", partial])
                _ <- execDetached (proc "mkfs.ext4" ["-q", "-F", "-L", "machine", "-d", treeOf i, partial])
                -- first the record, then the disk: a disk without one cannot be
                Text.writeFile record (Text.unlines wanted)
                renameFile partial path
            }
  where
    path = i.image_out </> "disk.img"
    partial = path <> ".partial"
    record = path <> ".made-from"
    archives = treeOf i </> "var/cache/apt/archives"
    same = do
        wanted <- try (imageInputs i)
        made <- try (Text.readFile record)
        pure $ case (wanted, made) of
            (Right w, Right got) | Text.unlines w == got -> Success
            (Left (_ :: IOException), _) -> Unknown
            (_, Left (_ :: IOException)) -> Failure "the disk does not say what it was made from"
            _ -> Failure "the disk was made from something else"

-- | How the machine is started in qemu: what the script and the tests share.
data Start = Start
    { start_dir :: FilePath
    , start_memory_mb :: Int
    , start_ssh_port :: Int
    -- ^ of the machine that runs qemu, on @127.0.0.1@ only
    , start_postgres_port :: Int
    , start_console :: Text
    , start_kernel_args :: [Text]
    }
    deriving (Eq, Show)

defaultStart :: Start
defaultStart = Start "." 1024 2222 15432 "mon:stdio" []

-- | All but the processor ('acceleration').
startArgs :: Start -> [Text]
startArgs s =
    concat
        [ ["-name", "database-machine", "-machine", "q35", "-m", tshow s.start_memory_mb, "-smp", "1"]
        , ["-nodefaults", "-display", "none", "-sandbox", "on,obsolete=deny,elevateprivileges=deny,spawn=deny,resourcecontrol=deny"]
        , ["-kernel", file "vmlinuz", "-initrd", file "initrd.img"]
        , ["-append", Text.unwords (["root=/dev/vda", "rw", "console=ttyS0", "net.ifnames=0", "biosdevname=0"] <> InitImage.initKernelArgs <> s.start_kernel_args)]
        , ["-drive", "if=none,id=disk,format=raw,file=" <> file "disk.img", "-device", "virtio-blk-pci,drive=disk"]
        ,
            [ "-netdev"
            , "user,id=net,hostfwd=tcp:127.0.0.1:" <> tshow s.start_ssh_port <> "-:22,hostfwd=tcp:127.0.0.1:" <> tshow s.start_postgres_port <> "-:5432"
            , "-device"
            , "virtio-net-pci,netdev=net,romfile="
            , "-device"
            , "virtio-rng-pci"
            , "-serial"
            , s.start_console
            ]
        ]
  where
    file f = Text.pack (s.start_dir </> f)

-- | With @\/dev\/kvm@, or without.
acceleration :: Bool -> [Text]
acceleration kvm = if kvm then ["-enable-kvm", "-cpu", "host"] else ["-cpu", "max"]

startScript :: Start -> Text
startScript s =
    Text.unlines
        [ "#!/bin/sh"
        , "# Starts the machine of this directory, its console here. ssh is at 127.0.0.1:" <> tshow s.start_ssh_port <> ","
        , "# Postgres at 127.0.0.1:" <> tshow s.start_postgres_port <> ". Ctrl-a x cuts its power."
        , "set -eu"
        , "cd \"$(dirname \"$0\")\""
        , "if [ -w /dev/kvm ]; then set -- " <> Text.unwords (acceleration True) <> "; else set -- " <> Text.unwords (acceleration False) <> "; fi"
        , "exec qemu-system-x86_64 \"$@\" " <> Text.unwords (map quote (startArgs s))
        ]
  where
    quote a
        | Text.all (`elem` (['a' .. 'z'] <> ['A' .. 'Z'] <> ['0' .. '9'] <> "-_=.,:/")) a && not (Text.null a) = a
        | otherwise = "'" <> Text.replace "'" "'\\''" a <> "'"

-------------------------------------------------------------------------------

program :: Reporter Report -> Client -> Track' Spec
program r c = Track $ \s -> case s of
    MachineSpec m version -> OpGraph (deps (machineOps r c m version)) Actionless
    ImageSpec i -> OpGraph (deps (imageOps r i)) Actionless

-- | One line for each report; none of them holds the password or a key.
say :: Reporter Report
say = ReporterM $ \rep -> Text.putStrLn ("salmon-database-machine: node: " <> Text.map (\ch -> if ch `elem` ['\n', '\r'] then ' ' else ch) (tshow rep))

main' :: IO ()
main' = do
    under <- lookupEnv P.channelEnv
    -- PID 1 gives no environment to speak of, and every tool a node runs is found by PATH
    when (isJust under) $ do
        setEnv "PATH" "/usr/local/sbin:/usr/local/bin:/usr/sbin:/usr/bin:/sbin:/bin"
        -- the encoding of the cluster is the one of the locale it is made in
        setEnv "LC_ALL" "C.UTF-8"
    roleMain role UpDownText.reportText configure (program say)

tshow :: (Show a) => a -> Text
tshow = Text.pack . show
