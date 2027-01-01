{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE TupleSections #-}

{- | A machine image for one stateless job, with next to nothing in it: a
kernel of our own configuration, @salmon-init@ as PID 1, one static supervisor
and one static program (@specs\/minimal-image.md@).

A 'Declaration' says what the image holds and what the job may do; 'image' is
the node that makes the disk, reads every file back out of it, and fails unless
what is there is what was declared. The result is @image.raw@ and
@manifest.json@, under the output directory. What differs between two machines
of one image, the address and the secrets, is on a second small disk,
'machineDisk'.

Everything is built in containers by rootless podman, from pinned inputs. The
guide is @resources\/minimal-image.md@.
-}
module SreBox.MinimalImage (
    -- * What an image is
    Declaration (..),
    ImageSpec (..),
    Job (..),
    Health (..),
    Outgoing (..),
    Protocol (..),
    Status (..),
    Sink (..),
    ImageFile (..),
    problems,
    specProblems,
    placeProblems,
    ipv4,
    within,
    validName,
    strict,
    standIn,

    -- * A machine
    Machine (..),
    machineProblems,
    renderMachineDocument,
    renderMachineDisk,
    machineDisk,
    MachineDocument (..),
    machineDocumentLength,
    parseMachineDocument,
    Following (..),
    followingProblems,
    plainHttp,

    -- * Starting it
    Start (..),
    startArgs,

    -- * Building
    Build (..),
    Report (..),
    Flavour (..),
    Supervisor (..),
    image,
    imageWith,
    imageDir,
    imageDirWith,
    generalImage,
    generalImageDir,
    generalFiles,
    generalMounts,
    PlainImage (..),
    plainImage,
    plainImageDir,
    plainFiles,
    plainMounts,
    plainProblems,
    supervisorCommand,
    DiskParts (..),
    diskOf,
    mountPoints,
    programsDir,
    kernelDir,
    generalKernelDir,
    programs,
    kernel,
    generalKernel,
    toolsImage,

    -- * The files of an image
    Entry (..),
    Kind (..),
    Difference (..),
    declaredEntries,
    compareEntries,
    parseListing,
    parseDigests,
    Manifest (..),
    readManifest,
    GuestFile (..),
    guestFiles,
    guestFilesWith,
    programFile,
    salmonBootDocument,

    -- * Pins and scripts
    rustImage,
    kernelVersion,
    kernelSha256,
    kernelOptions,
    generalKernelOptions,
    kernelCommandLine,
    toolsContainerfile,
    toolsTag,
    programsScript,
    kernelScript,
    kernelScriptWith,
    diskScript,
    podmanArgs,
    supervisorConf,
    salmonConf,
    runnerPath,

    -- * Digests, as hexadecimal
    sha256Text,
    sha256File,
) where

import Control.Exception (IOException, throwIO, try)
import Control.Monad (forM, forM_, unless)
import Crypto.Hash.SHA256 (hash, hashlazy)
import Data.Aeson (FromJSON (..), ToJSON (..), object, withObject, withText, (.!=), (.:), (.:?), (.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Aeson.Types (Parser, parseMaybe)
import Data.Bits (shiftR, (.&.))
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Base16 as Base16
import qualified Data.ByteString.Base64 as Base64
import qualified Data.ByteString.Lazy as LByteString
import Data.Char (isAsciiLower, isAsciiUpper, isDigit, isSpace)
import Data.List (sort, sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Text.Read as Text
import Data.Word (Word32)
import GHC.Generics (Generic)
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, doesFileExist, listDirectory, removePathForcibly, renameFile)
import System.FilePath (takeDirectory, (</>))
import qualified System.Posix.Files as Posix
import System.Posix.Types (FileMode)
import System.Process (proc)

import Salmon.Actions.UpDown (CheckResult (..))
import qualified Salmon.Actions.Follow as Follow
import Salmon.Builtin.Extension
import Salmon.Builtin.Netlink (netmask, parseIPv4)
import Salmon.Builtin.Nodes.Binary (Binary, Command (..))
import qualified Salmon.Builtin.Nodes.Binary as Binary
import qualified Salmon.Builtin.Nodes.Filesystem as FS
import qualified Salmon.Builtin.Nodes.InitImage as InitImage
import qualified Salmon.Builtin.Nodes.Podman as Podman
import qualified Salmon.Builtin.Nodes.SalmonInit.Protocol as Protocol
import Salmon.Op.Ref (mkRef)
import Salmon.Reporter
import SreBox.GuestFixtures (builderBase)

-------------------------------------------------------------------------------
-- What an image is

{- | An image: what goes into @\/etc\/salmon-minimal.json@, which the
supervisor in the guest obeys, and the files of the job.
-}
data Declaration = Declaration
    { decl_spec :: ImageSpec
    , decl_files :: [ImageFile]
    -- ^ the job's program, and whatever it needs beside it
    }
    deriving (Eq, Show, Generic)

instance FromJSON Declaration
instance ToJSON Declaration

-- | A file of the job. It is in the image, so it is no place for a secret.
data ImageFile = ImageFile
    { file_path :: FilePath
    -- ^ in the guest, below @\/job@, or one of the few under @\/etc@ that
    -- programs look for ('problems' says which)
    , file_from :: FilePath
    -- ^ on the machine that builds
    , file_origin :: Text
    -- ^ where it comes from, for the manifest
    , file_executable :: Bool
    }
    deriving (Eq, Show, Generic)

instance FromJSON ImageFile
instance ToJSON ImageFile

data ImageSpec = ImageSpec
    { image_name :: Text
    , image_job :: Job
    , image_outgoing :: [Outgoing]
    -- ^ the only addresses the job can send to
    , image_status :: Status
    }
    deriving (Eq, Show)

data Job = Job
    { job_argv :: [Text]
    , job_env :: [(Text, Text)]
    -- ^ its whole environment. In the image: no secret
    , job_uid :: Int
    , job_gid :: Int
    , job_port :: Maybe Int
    -- ^ the only port packets can come in to
    , job_memory_bytes :: Int
    , job_scratch_bytes :: Int
    -- ^ of @\/tmp@, which is in memory and part of 'job_memory_bytes'
    , job_processes :: Int
    , job_cpu_percent :: Maybe Int
    , job_health :: Maybe Health
    }
    deriving (Eq, Show)

-- | A path of the job's own server that answers 200 while it is well.
data Health = Health
    { health_path :: Text
    , health_every_ms :: Int
    , health_failures :: Int
    -- ^ this many in a row and the job is killed and started again
    }
    deriving (Eq, Show)

data Outgoing = Outgoing
    { out_to :: Text
    -- ^ an IPv4 network, @10.1.2.3\/32@
    , out_protocol :: Protocol
    , out_port :: Int
    }
    deriving (Eq, Show)

data Protocol = Tcp | Udp
    deriving (Eq, Show, Bounded, Enum)

data Status = Status
    { status_every_ms :: Int
    -- ^ it is also said at every change
    , status_sink :: Maybe Sink
    }
    deriving (Eq, Show)

-- | Where the supervisor posts the status. Plain HTTP: a private network's.
data Sink = Sink
    { sink_address :: Text
    , sink_port :: Int
    , sink_path :: Text
    }
    deriving (Eq, Show)

instance ToJSON ImageSpec where
    toJSON s =
        object
            [ "salmon-minimal" .= (1 :: Int)
            , "name" .= s.image_name
            , "job" .= s.image_job
            , "outgoing" .= s.image_outgoing
            , "status" .= s.image_status
            ]

instance ToJSON Job where
    toJSON j =
        object
            [ "argv" .= j.job_argv
            , "env" .= KeyMap.fromList [(Key.fromText k, v) | (k, v) <- j.job_env]
            , "uid" .= j.job_uid
            , "gid" .= j.job_gid
            , "port" .= j.job_port
            , "memory_bytes" .= j.job_memory_bytes
            , "scratch_bytes" .= j.job_scratch_bytes
            , "processes" .= j.job_processes
            , "cpu_percent" .= j.job_cpu_percent
            , "health" .= j.job_health
            ]

instance ToJSON Health where
    toJSON h = object ["path" .= h.health_path, "every_ms" .= h.health_every_ms, "failures" .= h.health_failures]

instance ToJSON Outgoing where
    toJSON o = object ["to" .= o.out_to, "protocol" .= o.out_protocol, "port" .= o.out_port]

instance ToJSON Protocol where
    toJSON Tcp = "tcp"
    toJSON Udp = "udp"

instance ToJSON Status where
    toJSON s = object ["every_ms" .= s.status_every_ms, "sink" .= s.status_sink]

instance ToJSON Sink where
    toJSON s = object ["address" .= s.sink_address, "port" .= s.sink_port, "path" .= s.sink_path]

-- | An object with these fields and no other: as strict as the guest.
strict :: String -> [Text] -> (Aeson.Object -> Parser a) -> Aeson.Value -> Parser a
strict what known f = withObject what $ \o -> do
    let names = map Key.toText (KeyMap.keys o)
    case ([k | k <- names, k `notElem` known], [k | k <- known, k `notElem` names]) of
        ([], []) -> f o
        (k : _, _) -> fail (what <> ": unknown field " <> Text.unpack k)
        (_, k : _) -> fail (what <> ": no field " <> Text.unpack k)

instance FromJSON ImageSpec where
    parseJSON = strict "the image" ["salmon-minimal", "name", "job", "outgoing", "status"] $ \o -> do
        version <- o .: "salmon-minimal"
        unless (version == (1 :: Int)) $ fail "salmon-minimal: only version 1 is known"
        ImageSpec <$> o .: "name" <*> o .: "job" <*> o .: "outgoing" <*> o .: "status"

instance FromJSON Job where
    parseJSON = strict "job" ["argv", "env", "uid", "gid", "port", "memory_bytes", "scratch_bytes", "processes", "cpu_percent", "health"] $ \o ->
        Job
            <$> o .: "argv"
            <*> (map (\(k, v) -> (Key.toText k, v)) . KeyMap.toAscList <$> o .: "env")
            <*> o .: "uid"
            <*> o .: "gid"
            <*> o .: "port"
            <*> o .: "memory_bytes"
            <*> o .: "scratch_bytes"
            <*> o .: "processes"
            <*> o .: "cpu_percent"
            <*> o .: "health"

instance FromJSON Health where
    parseJSON = strict "health" ["path", "every_ms", "failures"] $ \o ->
        Health <$> o .: "path" <*> o .: "every_ms" <*> o .: "failures"

instance FromJSON Outgoing where
    parseJSON = strict "outgoing" ["to", "protocol", "port"] $ \o ->
        Outgoing <$> o .: "to" <*> o .: "protocol" <*> o .: "port"

instance FromJSON Protocol where
    parseJSON = withText "protocol" $ \t -> case t of
        "tcp" -> pure Tcp
        "udp" -> pure Udp
        _ -> fail "protocol is tcp or udp"

instance FromJSON Status where
    parseJSON = strict "status" ["every_ms", "sink"] $ \o -> Status <$> o .: "every_ms" <*> o .: "sink"

instance FromJSON Sink where
    parseJSON = strict "sink" ["address", "port", "path"] $ \o ->
        Sink <$> o .: "address" <*> o .: "port" <*> o .: "path"

{- | Why this cannot be an image; empty when it can. The part about
'decl_spec' is what the supervisor would refuse at boot.
-}
problems :: Declaration -> [Text]
problems d = specProblems d.decl_spec <> fileProblems d

specProblems :: ImageSpec -> [Text]
specProblems s =
    concat
        [ ["the image's name: a-z, 0-9 and -, at most 40" | not (validName s.image_name)]
        , ["argv: the program is not an absolute path" | not (any ("/" `Text.isPrefixOf`) (take 1 j.job_argv))]
        , ["argv: a NUL byte" | any hasNul j.job_argv]
        , ["env: " <> k <> " cannot be a variable" | (k, v) <- j.job_env, Text.null k || Text.any (`elem` ("=\NUL" :: String)) k || hasNul v]
        , ["env: the same variable twice" | distinct (map fst j.job_env)]
        , within "uid" 1000 65533 j.job_uid
        , within "gid" 1000 65533 j.job_gid
        , foldMap (within "port" 1024 65535) j.job_port
        , within "memory_bytes" 4194304 (2 ^ (40 :: Int)) j.job_memory_bytes
        , within "scratch_bytes" 4096 (j.job_memory_bytes `div` 2) j.job_scratch_bytes
        , within "processes" 1 32768 j.job_processes
        , foldMap (within "cpu_percent" 1 102400) j.job_cpu_percent
        , ["health: a job without a port cannot be asked" | isJust j.job_health && isNothing j.job_port]
        , foldMap healthProblems j.job_health
        , foldMap outgoingProblems s.image_outgoing
        , within "status every_ms" 1000 86400000 s.image_status.status_every_ms
        , foldMap sinkProblems s.image_status.status_sink
        ]
  where
    j = s.image_job
    hasNul = Text.any (== '\NUL')
    distinct xs = Map.size (Map.fromList [(x, ()) | x <- xs]) /= length xs
    healthProblems h =
        ["health: not a path" | not (urlPath h.health_path)]
            <> within "health every_ms" 100 3600000 h.health_every_ms
            <> within "health failures" 1 1000 h.health_failures
    outgoingProblems o =
        ["outgoing: " <> o.out_to <> " is not an IPv4 network (A.B.C.D/N, no bit set after the prefix)" | not (isNetwork o.out_to)]
            <> within "outgoing port" 1 65535 o.out_port
    sinkProblems k =
        ["sink: " <> k.sink_address <> " is not an IPv4 address" | isNothing (ipv4 k.sink_address)]
            <> within "sink port" 1 65535 k.sink_port
            <> ["sink: not a path" | not (urlPath k.sink_path)]
    isNetwork t = case addressAndPrefix t of
        Just (a, p) -> a .&. mask p == a
        Nothing -> False

within :: Text -> Int -> Int -> Int -> [Text]
within what low high n =
    [what <> ": " <> tshow n <> " is not from " <> tshow low <> " to " <> tshow high | n < low || n > high]

validName :: Text -> Bool
validName t = not (Text.null t) && Text.length t <= 40 && Text.all (\c -> isAsciiLower c || isDigit c || c == '-') t

urlPath :: Text -> Bool
urlPath t = "/" `Text.isPrefixOf` t && Text.length t <= 200 && Text.all (\c -> c > ' ' && c < '\DEL') t

{- | Files are for the job, below @\/job@. Three places outside it are looked
at by programs that ask no question: the certificates of the authorities, the
time zone, and who resolves names.
-}
fileProblems :: Declaration -> [Text]
fileProblems d =
    concat
        [ ["the job's program " <> p <> " is not among the files" | p <- take 1 d.decl_spec.image_job.job_argv, p `notElem` [Text.pack f.file_path | f <- d.decl_files, f.file_executable]]
        , foldMap one d.decl_files
        , overlaps (map (.file_path) d.decl_files)
        ]
  where
    one f =
        ["file " <> Text.pack f.file_path <> ": " <> why | why <- placeProblems ["/etc/ssl/certs/ca-certificates.crt", "/etc/localtime", "/etc/resolv.conf"] f.file_path]
            <> ["file " <> Text.pack f.file_path <> ": no origin" | Text.all isSpace f.file_origin]

-- | Each place once, and none both a file and a directory.
overlaps :: [FilePath] -> [Text]
overlaps ps =
    ["two files at " <> Text.pack p | (p, n) <- Map.toList (Map.fromListWith (+) [(p, 1 :: Int) | p <- ps]), n > 1]
        <> ["a file and a directory at " <> Text.pack p | p <- ps, p `elem` concatMap parents ps]

-- | Below @\/job@, or one of these.
placeProblems :: [FilePath] -> FilePath -> [Text]
placeProblems outside p
    | plainPath p = ["only below /job" <> foldMap (", or one of " <>) [Text.intercalate ", " (map Text.pack outside) | not (null outside)] | not (take 5 p == "/job/" || p `elem` outside)]
    | otherwise = ["not a plain absolute path"]

plainPath :: FilePath -> Bool
plainPath p = InitImage.guestPath p == Right p && all fine p
  where
    fine c = isAsciiLower c || isAsciiUpper c || isDigit c || c `elem` ("/._+-" :: String)

-- | Every directory above a path but the root, the outermost first.
parents :: FilePath -> [FilePath]
parents p = reverse (takeWhile (/= "/") (drop 1 (iterate takeDirectory p)))

-- | The stand-in job of the card, from the programs a 'Build' makes.
standIn :: Build -> Declaration
standIn b =
    Declaration
        { decl_spec =
            ImageSpec
                { image_name = "standin"
                , image_job =
                    Job
                        { job_argv = ["/job/standin", "8080"]
                        , job_env = []
                        , job_uid = 10000
                        , job_gid = 10000
                        , job_port = Just 8080
                        , job_memory_bytes = 64 * mib
                        , job_scratch_bytes = 8 * mib
                        , job_processes = 32
                        , job_cpu_percent = Nothing
                        , job_health = Just (Health "/health" 1000 3)
                        }
                , image_outgoing = []
                , image_status = Status 60000 Nothing
                }
        , decl_files = [ImageFile "/job/standin" (programsDir b </> "salmon-standin-job") "rs/salmon-minimal, src/bin/standin.rs" True]
        }
  where
    mib = 1024 * 1024

-------------------------------------------------------------------------------
-- Addresses

ipv4 :: Text -> Maybe Word32
ipv4 = parseIPv4

addressAndPrefix :: Text -> Maybe (Word32, Int)
addressAndPrefix t = case Text.splitOn "/" t of
    [a, p] | Right (n, "") <- Text.decimal p, Text.length p <= 2, n <= (32 :: Int) -> (,n) <$> ipv4 a
    _ -> Nothing

mask :: Int -> Word32
mask = netmask

-------------------------------------------------------------------------------
-- A machine

{- | What one machine has and another has not. The secrets are named with the
files to read them from, on the machine that runs the op.
-}
data Machine = Machine
    { machine_address :: Text
    -- ^ @10.0.2.15\/24@
    , machine_gateway :: Maybe Text
    , machine_secrets :: [(Text, FilePath)]
    -- ^ the job finds each at @\/secrets\/NAME@
    , machine_nameservers :: [Text]
    -- ^ whom to ask for names; only for an image that salmon runs ('RunBySalmon')
    , machine_follow :: Maybe Following
    -- ^ for a 'generalImage': whose declaration says what it runs
    }
    deriving (Eq, Show)

{- | Whom a machine follows, and whom it believes. It is with the machine and
not in the declaration, which cannot change it.
-}
data Following = Following
    { follow_registry :: Text
    -- ^ @http:\/\/A.B.C.D[:PORT][\/PATH]@: an address, as nothing here
    -- resolves names. What comes from it is believed for its signature alone
    , follow_label :: Text
    , follow_keys :: [Aeson.Value]
    -- ^ public keys, as JWK
    , follow_sink :: Maybe Text
    -- ^ where the status goes, an address too
    , follow_name :: Text
    -- ^ what the machine calls itself there
    , follow_every_s :: Int
    , follow_space_bytes :: Int
    -- ^ how large the programs of a declaration may be together
    }
    deriving (Eq, Show, Generic)

instance ToJSON Following where
    toJSON f =
        object
            [ "registry" .= f.follow_registry
            , "label" .= f.follow_label
            , "keys" .= f.follow_keys
            , "sink" .= f.follow_sink
            , "name" .= f.follow_name
            , "every_s" .= f.follow_every_s
            , "space_bytes" .= f.follow_space_bytes
            ]

instance FromJSON Following where
    parseJSON = strict "follow" ["registry", "label", "keys", "sink", "name", "every_s", "space_bytes"] $ \o ->
        Following <$> o .: "registry" <*> o .: "label" <*> o .: "keys" <*> o .: "sink" <*> o .: "name" <*> o .: "every_s" <*> o .: "space_bytes"

followingProblems :: Following -> [Text]
followingProblems f =
    concat
        [ [what <> ": " <> url <> " is not http://A.B.C.D[:PORT][/PATH]" | (what, Just url) <- [("registry", Just f.follow_registry), ("sink", f.follow_sink)], isNothing (plainHttp url)]
        , either (\why -> ["label: " <> why]) (const []) (Follow.mkLabel f.follow_label)
        , ["keys: without one, nothing could be believed" | null f.follow_keys]
        , ["the machine's name: a-z, 0-9 and -, at most 40" | not (validName f.follow_name)]
        , within "every_s" 1 86400 f.follow_every_s
        , within "space_bytes" 4096 (2 ^ (40 :: Int)) f.follow_space_bytes
        ]

-- | The address and port behind a URL that names no host, and its path
-- without a slash at its end.
plainHttp :: Text -> Maybe (Text, Int, Text)
plainHttp url = do
    rest <- Text.stripPrefix "http://" url
    let (authority, path) = Text.breakOn "/" rest
        (address, port) = Text.breakOn ":" authority
    _ <- ipv4 address
    n <- case Text.stripPrefix ":" port of
        Nothing -> Just 80
        Just p | Right (n, "") <- Text.decimal p, n >= 1, n <= (65535 :: Int), Text.length p <= 5 -> Just n
        _ -> Nothing
    if Text.all (\c -> isAsciiLower c || isAsciiUpper c || isDigit c || c `elem` ("/._~-" :: String)) path then Just (address, n, Text.dropWhileEnd (== '/') path) else Nothing

-- | Without the name servers when there are none, as before there were any.
instance ToJSON Machine where
    toJSON m =
        object $
            ["machine_address" .= m.machine_address, "machine_gateway" .= m.machine_gateway, "machine_secrets" .= m.machine_secrets]
                <> ["machine_nameservers" .= m.machine_nameservers | not (null m.machine_nameservers)]
                <> ["machine_follow" .= f | Just f <- [m.machine_follow]]

instance FromJSON Machine where
    parseJSON = withObject "Machine" $ \o ->
        Machine <$> o .: "machine_address" <*> o .:? "machine_gateway" <*> o .: "machine_secrets" <*> o .:? "machine_nameservers" .!= [] <*> o .:? "machine_follow"

machineProblems :: Machine -> [Text]
machineProblems m =
    concat
        [ ["address: " <> m.machine_address <> " is not A.B.C.D/N" | isNothing at]
        , [ "gateway: " <> g <> " is not an address of the same network"
          | Just g <- [m.machine_gateway]
          , not (maybe False (\((a, p), i) -> a .&. mask p == i .&. mask p) ((,) <$> at <*> ipv4 g))
          ]
        , ["secret " <> n <> ": not a file name of a-z, 0-9, ., _ and -" | (n, _) <- m.machine_secrets, not (secretName n)]
        , ["name server: " <> n <> " is not A.B.C.D" | n <- m.machine_nameservers, isNothing (ipv4 n)]
        , ["at most three name servers" | length m.machine_nameservers > 3]
        , ["two secrets of one name" | Map.size (Map.fromList m.machine_secrets) /= length m.machine_secrets]
        , foldMap followingProblems m.machine_follow
        ]
  where
    at = addressAndPrefix m.machine_address
    secretName n =
        not (Text.null n) && Text.length n <= 64 && not ("." `Text.isPrefixOf` n) && Text.all (\c -> isAsciiLower c || isDigit c || c `elem` ("._-" :: String)) n

-- | The JSON on a machine disk, given the secrets' bytes.
renderMachineDocument :: Machine -> [(Text, ByteString.ByteString)] -> Aeson.Value
renderMachineDocument m secrets =
    object $
        [ "address" .= m.machine_address
        , "gateway" .= m.machine_gateway
        , "secrets" .= KeyMap.fromList [(Key.fromText n, Text.decodeUtf8 (Base64.encode b)) | (n, b) <- secrets]
        ]
            <> ["nameservers" .= m.machine_nameservers | not (null m.machine_nameservers)]
            <> ["follow" .= f | Just f <- [m.machine_follow]]

{- | What salmon reads off a machine disk when it is the supervisor
("SreBox.SmallMachine"). That there are secrets is the runner's business: here
they are not even kept.
-}
data MachineDocument = MachineDocument
    { document_address :: Text
    , document_gateway :: Maybe Text
    , document_nameservers :: [Text]
    , document_follow :: Maybe Following
    }
    deriving (Eq, Show)

machineMagic :: ByteString.ByteString
machineMagic = "SALMON-MACHINE1\n"

{- | How long the JSON of a disk that begins with these 20 bytes is.
'Nothing': it is not a machine disk.
-}
machineDocumentLength :: ByteString.ByteString -> Maybe (Either Text Int)
machineDocumentLength headBytes = case ByteString.stripPrefix machineMagic headBytes of
    Nothing -> Nothing
    Just rest
        | ByteString.length rest >= 4, n <= 1024 * 1024 -> Just (Right n)
        | otherwise -> Just (Left "the machine disk says it is larger than it may be")
      where
        n = ByteString.foldl' (\acc b -> acc * 256 + fromIntegral b) 0 (ByteString.take 4 rest)

{- | As strict as the runner, but for @weaken@, which is the runner's to refuse.
No error quotes what it read: there are secrets in it.
-}
parseMachineDocument :: ByteString.ByteString -> Either Text MachineDocument
parseMachineDocument bytes = case Aeson.decodeStrict bytes of
    Just (Aeson.Object o)
        | any (`notElem` ["address", "gateway", "secrets", "nameservers", "follow", "weaken"]) (map Key.toText (KeyMap.keys o)) || not (KeyMap.member "secrets" o) ->
            Left "the machine disk: its fields are not address, gateway, secrets and maybe nameservers"
        | Just d <- parseMaybe fields o
        , ps@(_ : _) <- machineProblems (Machine d.document_address d.document_gateway [] d.document_nameservers d.document_follow) ->
            Left ("the machine disk: " <> Text.intercalate "; " (map (Text.takeWhile (/= ':')) ps) <> " is not as it should be")
        | Just d <- parseMaybe fields o
        , not (KeyMap.member "nameservers" o && null d.document_nameservers) ->
            Right d
        | otherwise -> Left "the machine disk: a field is not of its kind"
    _ -> Left "the machine disk: not JSON as expected"
  where
    fields o = MachineDocument <$> o .: "address" <*> o .: "gateway" <*> o .:? "nameservers" .!= [] <*> o .:? "follow"

{- | The disk: 16 bytes that name it, the length, the JSON, zeros up to a
sector. @Left@ when the supervisor would find it too large.
-}
renderMachineDisk :: Aeson.Value -> Either Text ByteString.ByteString
renderMachineDisk document
    | n > 1024 * 1024 = Left "a machine disk holds at most 1 MiB of JSON"
    | otherwise = Right (ByteString.concat [bytes, ByteString.replicate ((-ByteString.length bytes) `mod` 512) 0])
  where
    json = LByteString.toStrict (Aeson.encode document)
    n = ByteString.length json
    bytes = ByteString.concat [machineMagic, ByteString.pack [fromIntegral (n `shiftR` s .&. 255) | s <- [24, 16, 8, 0]], json]

{- | A machine disk at this path, for its owner alone. It holds the secrets as
they are: keep it as one keeps them. They are read when the node runs, and are
in none of its text.
-}
machineDisk :: FilePath -> Machine -> Op
machineDisk path m =
    op "minimal-image-machine-disk" (deps [FS.sharedDir (FS.Directory (takeDirectory path))]) $ \actions ->
        actions
            { help = "writes the disk that gives a machine its address and its secrets: " <> Text.pack path
            , notes =
                [ "address " <> m.machine_address
                , "gateway " <> fromMaybe "none" m.machine_gateway
                , "mode 0600: it holds the secrets"
                ]
                    <> ["secret " <> n <> " from " <> Text.pack p | (n, p) <- m.machine_secrets]
                    <> ["name servers " <> Text.unwords m.machine_nameservers | not (null m.machine_nameservers)]
                    <> ["follows " <> Text.decodeUtf8 (LByteString.toStrict (Aeson.encode f)) | Just f <- [m.machine_follow]]
            , ref = mkRef "minimal-image-machine-disk" path
            , check = do
                r <- try (sameAsThere =<< wanted)
                pure (either (\e -> Failure ("cannot compare it: " <> ioReason e)) id r)
            , up = do
                bytes <- wanted
                let tmp = path <> ".tmp"
                removePathForcibly tmp
                ByteString.writeFile tmp ""
                Posix.setFileMode tmp 0o600
                ByteString.writeFile tmp bytes
                renameFile tmp path
            , down = removePathForcibly path
            }
  where
    wanted = do
        failWith (machineProblems m)
        secrets <- forM m.machine_secrets $ \(n, p) -> (,) n <$> ByteString.readFile p
        either die pure (renderMachineDisk (renderMachineDocument m secrets))
    sameAsThere bytes = do
        there <- doesFileExist path
        if not there
            then pure (Failure "not there")
            else do
                now <- ByteString.readFile path
                mode <- (.&. 0o777) . Posix.fileMode <$> Posix.getFileStatus path
                pure $ if now == bytes && mode == 0o600 then Success else Failure "it is not what it should be"

-- | An 'IOException' without what it may quote.
ioReason :: IOException -> Text
ioReason e = Text.takeWhile (/= '\n') (tshow e)

-------------------------------------------------------------------------------
-- Starting it

-- | One machine under qemu, with user networking: no root, no bridge.
data Start = Start
    { start_name :: Text
    , start_image :: FilePath
    , start_firmware :: FilePath
    -- ^ UEFI, e.g. the @OVMF.fd@ in 'kernelDir'
    , start_machine_disk :: Maybe FilePath
    , start_store :: Maybe FilePath
    -- ^ the one disk the guest can write ("SreBox.SmallMachine.Store")
    , start_memory_mb :: Int
    , start_forward :: [(Int, Int)]
    -- ^ ports of @127.0.0.1@ here, and the guest's behind them
    , start_kvm :: Bool
    , start_console :: Text
    -- ^ a character device of qemu's, e.g. @stdio@
    }
    deriving (Eq, Show)

{- | qemu's arguments. The image and the machine disk are read-only for the
guest: not even its root can change them.
-}
startArgs :: Start -> [Text]
startArgs s =
    concat
        [ ["-name", s.start_name, "-machine", "q35", "-m", tshow s.start_memory_mb, "-smp", "1"]
        , if s.start_kvm then ["-enable-kvm", "-cpu", "host"] else ["-cpu", "max"]
        , ["-nodefaults", "-display", "none", "-sandbox", "on,obsolete=deny,elevateprivileges=deny,spawn=deny,resourcecontrol=deny"]
        , ["-bios", Text.pack s.start_firmware]
        , disk "image" ",readonly=on" (Just 0) s.start_image
        , foldMap (disk "machine" ",readonly=on" Nothing) s.start_machine_disk
        , foldMap (disk "store" "" Nothing) s.start_store
        ,
            [ "-netdev"
            , Text.intercalate "," ("user,id=net" : ["hostfwd=tcp:127.0.0.1:" <> tshow here <> "-:" <> tshow there | (here, there) <- s.start_forward])
            , "-device"
            , "virtio-net-pci,netdev=net,romfile="
            , "-device"
            , "virtio-rng-pci"
            , "-serial"
            , s.start_console
            ]
        ]
  where
    disk name how boot path =
        [ "-drive"
        , "if=none,id=" <> name <> ",format=raw" <> how <> ",file=" <> Text.pack path
        , "-device"
        , "virtio-blk-pci,drive=" <> name <> foldMap ((",bootindex=" <>) . tshow) (boot :: Maybe Int)
        ]

-------------------------------------------------------------------------------
-- Pins

-- | Rust 1.99.1 on Alpine 3.24, whose own target is static musl; 2026-12-28.
rustImage :: Text
rustImage = "docker.io/library/rust:1.99.1-alpine3.24@sha256:44819b27be4c97b0e4d7203bd2e02c4820f97700211b6a37fb4c246a2de59383"

{- | The newest of the long-term series at the time. A security update of the
kernel is another version and digest here, and another image.
-}
kernelVersion :: Text
kernelVersion = "6.18.71"

-- | From kernel.org's signed list of digests.
kernelSha256 :: Text
kernelSha256 = "d11c81147c62c5e79497a5b21c53e157cc76ffca768b677f52d8433664896536"

-- | Debian's packages as they were at this moment.
debianSnapshot :: Text
debianSnapshot = "20261227T143254Z"

{- | What builds the kernel and the disk. OVMF is for whoever starts the image
with qemu; nothing of this container goes into the image but what it compiles.
-}
toolsContainerfile :: Text
toolsContainerfile =
    Text.unlines
        [ "FROM " <> builderBase
        , "RUN rm -f /etc/apt/sources.list /etc/apt/sources.list.d/* \\"
        , " && for s in 'debian trixie' 'debian trixie-updates' 'debian-security trixie-security'; do set -- $s; \\"
        , "      echo \"deb [check-valid-until=no] http://snapshot.debian.org/archive/$1/" <> debianSnapshot <> " $2 main\"; done > /etc/apt/sources.list \\"
        , " && apt-get -o Acquire::Retries=5 update \\"
        , " && DEBIAN_FRONTEND=noninteractive apt-get -o Acquire::Retries=5 install -y --no-install-recommends \\"
        , "      bc bison build-essential ca-certificates curl dosfstools fdisk flex libelf-dev mtools ovmf python3-minimal squashfs-tools xz-utils zstd \\"
        , " && rm -rf /var/lib/apt/lists/*"
        ]

-- | Another text is another tag, so an image never comes from older tools.
toolsTag :: Text
toolsTag = "localhost/salmon-minimal-tools:" <> Text.take 12 (sha256Text toolsContainerfile)

rootPartition, espPartition, diskId :: Text
rootPartition = "5a1a0000-0000-4000-8000-000000000002"
espPartition = "5a1a0000-0000-4000-8000-000000000001"
diskId = "5a1a0000-0000-4000-8000-000000000000"

{- | Built into the kernel, which takes no other: whoever starts the machine
cannot name another init.
-}
kernelCommandLine :: Text
kernelCommandLine =
    Text.unwords
        [ "console=ttyS0,115200"
        , "root=PARTUUID=" <> rootPartition
        , "rootfstype=squashfs"
        , "ro"
        , "init=" <> Text.pack InitImage.initTarget
        , "panic=10"
        , "loglevel=5"
        ]

{- | What is set on top of @tinyconfig@, which has everything off. The build
fails if the finished configuration differs from this in any line.

There are no modules, so there is nothing to load; no IPv6, no raw sockets, no
@bpf(2)@, no @io_uring@, no user namespaces, no keyrings, no debugging
interfaces, no other file system than the one of the root and those in memory.
-}
kernelOptions :: [(Text, Text)]
kernelOptions =
    concat
        [ yes "64BIT SMP PRINTK PRINTK_TIME BUG MULTIUSER FUTEX EPOLL SIGNALFD TIMERFD EVENTFD SHMEM POSIX_TIMERS ADVISE_SYSCALLS MEMBARRIER RSEQ"
        , yes "HIGH_RES_TIMERS NO_HZ_IDLE KERNEL_ZSTD CC_OPTIMIZE_FOR_PERFORMANCE BINFMT_ELF VM_EVENT_COUNTERS"
        , -- the job's limits and its own view of the processes
          yes "CGROUPS MEMCG CGROUP_PIDS CGROUP_SCHED FAIR_GROUP_SCHED CFS_BANDWIDTH NAMESPACES PID_NS SECCOMP SECCOMP_FILTER"
        , -- the machine: a virtual one, KVM or alike
          yes "HYPERVISOR_GUEST PARAVIRT KVM_GUEST ACPI PCI PCI_MSI EFI EFI_STUB RTC_CLASS RTC_HCTOSYS RTC_DRV_CMOS"
        , yes "VIRTIO_MENU VIRTIO_PCI BLOCK BLK_DEV VIRTIO_BLK EFI_PARTITION NETDEVICES VIRTIO_NET HW_RANDOM HW_RANDOM_VIRTIO"
        , yes "TTY UNIX98_PTYS SERIAL_8250 SERIAL_8250_CONSOLE"
        , -- the files: a compressed read-only root, and memory
          yes "MISC_FILESYSTEMS SQUASHFS SQUASHFS_ZSTD PROC_FS PROC_SYSCTL SYSFS TMPFS DEVTMPFS FILE_LOCKING INOTIFY_USER"
        , -- the network: IPv4 with packet rules
          yes "NET UNIX INET SYN_COOKIES NETFILTER NETFILTER_ADVANCED NF_CONNTRACK NF_TABLES NF_TABLES_IPV4 NFT_CT"
        , -- what makes a kernel harder to take over
          yes "CPU_MITIGATIONS RELOCATABLE RANDOMIZE_BASE RANDOMIZE_MEMORY STACKPROTECTOR STACKPROTECTOR_STRONG VMAP_STACK RANDOMIZE_KSTACK_OFFSET RANDOMIZE_KSTACK_OFFSET_DEFAULT"
        , yes "STRICT_KERNEL_RWX SLAB_FREELIST_RANDOM SLAB_FREELIST_HARDENED SHUFFLE_PAGE_ALLOCATOR HARDENED_USERCOPY FORTIFY_SOURCE INIT_ON_ALLOC_DEFAULT_ON INIT_STACK_ALL_ZERO"
        , yes "LIST_HARDENED BUG_ON_DATA_CORRUPTION SECURITY_DMESG_RESTRICT PANIC_ON_OOPS LEGACY_VSYSCALL_NONE PROC_MEM_NO_FORCE X86_UMIP"
        , no "MODULES IPV6 PACKET BPF_SYSCALL IO_URING AIO USER_NS NET_NS UTS_NS TIME_NS KEYS SYSVIPC POSIX_MQUEUE USERFAULTFD FHANDLE CROSS_MEMORY_ATTACH KEXEC KEXEC_FILE"
        , no "DEVMEM DEVPORT PROC_KCORE PROC_PAGE_MONITOR DEBUG_FS MAGIC_SYSRQ KALLSYMS COREDUMP SWAP BLK_DEV_INITRD BINFMT_SCRIPT COMPAT_BRK SLUB_TINY"
        , no "IA32_EMULATION X86_X32_ABI MODIFY_LDT_SYSCALL X86_IOPL_IOPERM LDISC_AUTOLOAD LEGACY_PTYS VT INPUT USB_SUPPORT LOCALVERSION_AUTO"
        , [("PANIC_TIMEOUT", "10"), ("DEFAULT_MMAP_MIN_ADDR", "65536")]
        , [("CMDLINE_BOOL", "y"), ("CMDLINE_OVERRIDE", "y"), ("CMDLINE", "\"" <> kernelCommandLine <> "\""), ("DEFAULT_HOSTNAME", "\"minimal\"")]
        ]
  where
    yes = map (,"y") . Text.words
    no = map (,"n") . Text.words

{- | For a machine with several programs: Landlock on top, which keeps one from
listening on another's port. A kernel of its own, so that the others' stays as
it is.
-}
generalKernelOptions :: [(Text, Text)]
generalKernelOptions = kernelOptions <> map (,"y") ["SECURITY", "SECURITY_NETWORK", "SECURITY_PATH", "SECURITY_LANDLOCK"] <> [("LSM", "\"landlock\"")]

-------------------------------------------------------------------------------
-- Scripts

{- | Builds the static programs, from the two crates alone: the others of the
workspace want libraries that are not here. No version may come in that the
repository's lock file does not name.
-}
programsScript :: Text
programsScript =
    Text.unlines
        [ "set -eu"
        , "export CARGO_PROFILE_RELEASE_STRIP=symbols CARGO_PROFILE_RELEASE_LTO=true CARGO_PROFILE_RELEASE_CODEGEN_UNITS=1"
        , "mkdir -p /build && cd /build"
        , "cp -r /src/salmon-init /src/salmon-minimal /src/fixtures /src/Cargo.lock ."
        , "sed -e 's/^members = .*/members = [\"salmon-init\", \"salmon-minimal\"]/' -e '/^default-members = /d' /src/Cargo.toml > Cargo.toml"
        , "if [ \"${1:-build}\" = test ]; then"
        , "  cargo test -p salmon-init -p salmon-minimal"
        , "  cargo test -p salmon-minimal --features weaken"
        , "  exit"
        , "fi"
        , "cargo build --release -p salmon-init -p salmon-minimal"
        , "cargo build --release -p salmon-minimal --bin salmon-minimal-supervisor --features weaken --target-dir weaken"
        , "versions() { awk '/^name = /{n = $3} /^version = /{print n, $3}' \"$1\" | sort -u; }"
        , "versions Cargo.lock > new && versions /src/Cargo.lock > known"
        , "if [ -n \"$(comm -23 new known)\" ]; then echo 'versions the lock file does not have:'; comm -23 new known; exit 1; fi"
        , "mkdir -p /out/for-tests"
        , "put() {"
        , "  if readelf -l \"$1\" | grep -q INTERP; then echo \"$1: not static\"; exit 1; fi"
        , "  cp \"$1\" \"$2.tmp\" && mv \"$2.tmp\" \"$2\""
        , "}"
        , "for p in salmon-init salmon-minimal-supervisor salmon-standin-job; do put target/release/$p /out/$p; done"
        , "put target/release/salmon-probe-job /out/for-tests/salmon-probe-job"
        , "put weaken/release/salmon-minimal-supervisor /out/for-tests/salmon-minimal-supervisor"
        ]

-- | Builds the kernel, and lays the firmware for qemu beside it.
kernelScript :: Text
kernelScript = kernelScriptWith kernelOptions

kernelScriptWith :: [(Text, Text)] -> Text
kernelScriptWith options =
    Text.unlines $
        [ "set -eu"
        , "export LC_ALL=C TZ=UTC KBUILD_BUILD_TIMESTAMP=1970-01-01 KBUILD_BUILD_USER=salmon KBUILD_BUILD_HOST=minimal KBUILD_BUILD_VERSION=1"
        , "tarball=/downloads/linux-" <> kernelVersion <> ".tar.xz"
        , "good() { echo '" <> kernelSha256 <> "  '\"$1\" | sha256sum -c --quiet; }"
        , "if ! good $tarball 2>/dev/null; then"
        , "  curl -fsSL --retry 5 -o $tarball.tmp https://cdn.kernel.org/pub/linux/kernel/v" <> Text.takeWhile (/= '.') kernelVersion <> ".x/linux-" <> kernelVersion <> ".tar.xz"
        , "  good $tarball.tmp && mv $tarball.tmp $tarball"
        , "fi"
        , "mkdir -p /build && cd /build && tar xJf $tarball --strip-components=1"
        , "cat > wanted <<'WANTED'"
        ]
            <> [line o | o <- options]
            <> [ "WANTED"
               , "make -s ARCH=x86_64 tinyconfig"
               , "scripts/kconfig/merge_config.sh -m .config wanted > /dev/null"
               , "make -s ARCH=x86_64 olddefconfig"
               , -- an option that is off and cannot be seen has no line at all
                 "bad=0"
               , "while IFS= read -r l; do"
               , "  case $l in"
               , "    '# CONFIG_'*) o=${l#\\# }; o=${o%% *}; if grep \"^$o=\" .config; then echo \"wanted off: $o\"; bad=1; fi ;;"
               , "    *) if ! grep -qxF \"$l\" .config; then echo \"not taken: $l\"; bad=1; fi ;;"
               , "  esac"
               , "done < wanted"
               , "[ $bad = 0 ]"
               , "make -s ARCH=x86_64 -j\"$(nproc)\" bzImage"
               , "cp .config /out/config && cp -L /usr/share/ovmf/OVMF.fd /out/OVMF.fd"
               , "cp arch/x86/boot/bzImage /out/bzImage.tmp && mv /out/bzImage.tmp /out/bzImage"
               ]
  where
    line (o, "n") = "# CONFIG_" <> o <> " is not set"
    line (o, v) = "CONFIG_" <> o <> "=" <> v

{- | Makes the disk from @\/work\/tree@ and @\/work\/bzImage@: a partition for
the firmware with the kernel in it, and the root. Then takes both out of the
finished disk again and lists what is in them, for 'compareEntries'.

Every time stamp, identifier and order is fixed, so that the same files give
the same bytes.
-}
diskScript :: Text
diskScript =
    Text.unlines
        [ "set -eu"
        , "export LC_ALL=C TZ=UTC"
        , "cd /work && rm -rf made found && mkdir made found && cd made"
        , "mksquashfs /work/tree root.sqfs -noappend -quiet -no-progress -no-xattrs -all-root -mkfs-time 0 -all-time 0 -comp zstd -Xcompression-level 19 -b 131072"
        , "mib=$((1024 * 1024))"
        , "up() { echo $((($1 + mib - 1) / mib)); }"
        , "esp=$(($(up \"$(stat -c %s /work/bzImage)\") + 2)); if [ $esp -lt 9 ]; then esp=9; fi"
        , "root=$(up \"$(stat -c %s root.sqfs)\")"
        , -- mtools stamps with this; FAT begins in 1980
          "export SOURCE_DATE_EPOCH=315532800"
        , "truncate -s ${esp}M esp.img"
        , "mkfs.vfat --invariant -F 16 -s 2 -i 5a1a0001 -n SALMON esp.img > /dev/null"
        , "mmd -i esp.img ::/EFI ::/EFI/BOOT"
        , "mcopy -i esp.img /work/bzImage ::/EFI/BOOT/BOOTX64.EFI"
        , "truncate -s $((esp + root + 2))M image.raw"
        , "sfdisk -q image.raw <<X"
        , "label: gpt"
        , "label-id: " <> diskId
        , "start=$((mib / 512)), size=$((esp * mib / 512)), type=C12A7328-F81F-11D2-BA4B-00A0C93EC93B, uuid=" <> espPartition <> ", name=boot"
        , "start=$(((1 + esp) * mib / 512)), size=$((root * mib / 512)), type=4F68BCE3-E8CD-4DB1-96E7-FBCAF984B709, uuid=" <> rootPartition <> ", name=root"
        , "X"
        , "dd if=esp.img of=image.raw bs=1M seek=1 conv=notrunc status=none"
        , "dd if=root.sqfs of=image.raw bs=1M seek=$((1 + esp)) conv=notrunc status=none"
        , "mv image.raw /work/image.raw && cd /work/found && rm -rf /work/made"
        , -- from the disk alone, where its own partition table says they are
          "part() { partx -g -o START,SECTORS -n \"$1\" /work/image.raw | { read -r start sectors; dd if=/work/image.raw of=\"$2\" bs=512 skip=\"$start\" count=\"$sectors\" status=none; }; }"
        , "part 1 esp.img && part 2 root.sqfs"
        , "partx -g -o NR /work/image.raw | wc -l > partitions"
        , "unsquashfs -lln -d root root.sqfs | grep '^[-a-z]........[-a-zST] ' > root.list"
        , "unsquashfs -q -n -d back root.sqfs > /dev/null"
        , "(cd back && find . -type f -exec sha256sum {} +) > root.digests"
        , "mdir -/ -b -i esp.img ::/ > esp.list"
        , "mkdir esp && mcopy -s -i esp.img ::/EFI esp/"
        , "(cd esp && find . -type f -exec sha256sum {} +) > esp.digests"
        , "(cd esp && find . -type f -printf '%s  %p\\n') > esp.sizes"
        , "chmod -R u+rwX back && rm -rf back esp esp.img root.sqfs"
        ]

{- | @podman run@ for one of the scripts: these directories, network or not,
nothing else of the machine.
-}
podmanArgs :: Bool -> [(FilePath, FilePath)] -> Text -> [Text] -> [String]
podmanArgs network mounts img command =
    ["run", "--rm", "--pull=missing", "--security-opt=label=disable"]
        <> ["--network=none" | not network]
        <> concat [["-v", from <> ":" <> to] | (from, to) <- mounts]
        <> map Text.unpack (img : command)

-------------------------------------------------------------------------------
-- The build

data Build = Build
    { build_source :: FilePath
    -- ^ the repository's checkout (absolute): its @rs\/@ is what is compiled
    , build_out :: FilePath
    -- ^ where everything goes (absolute)
    }
    deriving (Eq, Show, Generic)

instance FromJSON Build
instance ToJSON Build

-- | Whose supervisor an image has.
data Flavour
    = Serving
    | -- | one that a machine disk can tell to leave protections out; the
      -- tests use it to see that they fail then
      ForTests
    deriving (Eq, Show, Bounded, Enum)

{- | What PID 1 keeps running beside the job.

'Small' is the Rust supervisor: half a megabyte that does this one job.
'RunBySalmon' is salmon ("SreBox.SmallMachine"), from this static program: it sets
up the network and has PID 1 start the job, which the Rust program still holds
in its limits.
-}
data Supervisor
    = Small
    | RunBySalmon FilePath
    deriving (Eq, Show, Generic)

instance FromJSON Supervisor
instance ToJSON Supervisor

programsDir, kernelDir, generalKernelDir :: Build -> FilePath
programsDir b = b.build_out </> "programs"
kernelDir b = b.build_out </> "kernel"
generalKernelDir b = b.build_out </> "kernel-general"

imageDir :: Build -> Text -> FilePath
imageDir = imageDirWith Small

-- | Beside the other of the same name, so that both can be there.
imageDirWith :: Supervisor -> Build -> Text -> FilePath
imageDirWith Small b name = b.build_out </> "images" </> Text.unpack name
imageDirWith (RunBySalmon _) b name = b.build_out </> "images" </> Text.unpack name <> "-salmon"

data Report
    = Tools !Podman.Report
    | Ran !Text !Binary.Report
    | -- | an image, its size and its digest
      Made !FilePath !Integer !Text
    deriving (Show)

newtype Run = Run [String]

podmanRun :: Command "podman" Run
podmanRun = Command $ \(Run args) -> proc "podman" args

toolsImage :: Reporter Report -> Track' (Binary "podman") -> Op
toolsImage r podman = Podman.buildImageFrom (contramap Tools r) (Binary.asSelf podman) toolsContainerfile toolsTag

{- | A directory of files one script makes. A file beside them keeps the hash
of everything they were made from, so that the same inputs are not built
again; it is written last.
-}
madeBy :: Reporter Report -> Track' (Binary "podman") -> Text -> [Op] -> FilePath -> [FilePath] -> IO [Text] -> [String] -> Op
madeBy r podman what predecessors dir files inputs args =
    Binary.withBinaryWith Binary.streamed podman podmanRun (Run args) $ \build ->
        op ("minimal-image-" <> what) (deps (FS.sharedDir (FS.Directory dir) : predecessors)) $ \actions ->
            actions
                { help = "builds the " <> what <> " of minimal images in " <> Text.pack dir
                , notes = ["command: podman " <> Text.unwords (map Text.pack (takeWhile (/= "-c") args)), "script content-hash: " <> sha256Text (Text.pack (last args))]
                , ref = mkRef ("minimal-image-" <> what) dir
                , check = do
                    wanted <- try stamp :: IO (Either IOException Text)
                    there <- and <$> mapM (doesFileExist . (dir </>)) (".made-from" : files)
                    made <- if there then Text.decodeUtf8 <$> ByteString.readFile (dir </> ".made-from") else pure ""
                    pure $ case wanted of
                        Right w | w == made -> Success
                        Right _ -> Failure "not made, or made from something else"
                        Left e -> Failure ("cannot read what it is made from: " <> ioReason e)
                , up = do
                    now <- stamp
                    removePathForcibly (dir </> ".made-from")
                    build (contramap (Ran what) r)
                    ByteString.writeFile (dir </> ".made-from") (Text.encodeUtf8 now)
                , down = mapM_ (removePathForcibly . (dir </>)) (".made-from" : files)
                }
  where
    stamp = sha256Text . Text.unlines . (map Text.pack args <>) <$> inputs

-- | The programs that are built here, static, from the checkout's @rs\/@.
programs :: Reporter Report -> Track' (Binary "podman") -> Build -> Op
programs r podman b =
    madeBy r podman "programs" [] dir files inputs $
        podmanArgs True [(rs, "/src:ro"), (dir, "/out")] rustImage ["sh", "-c", programsScript]
  where
    dir = programsDir b
    rs = b.build_source </> "rs"
    files = ["salmon-init", "salmon-minimal-supervisor", "salmon-standin-job", "for-tests/salmon-probe-job", "for-tests/salmon-minimal-supervisor"]
    inputs = concat <$> mapM (digestTree rs) ["Cargo.toml", "Cargo.lock", "fixtures", "salmon-init", "salmon-minimal"]

-- | @DIGEST PATH@ of a file, or of every file below a directory.
digestTree :: FilePath -> FilePath -> IO [Text]
digestTree base path = do
    isDir <- doesDirectoryExist (base </> path)
    if isDir
        then concat <$> (mapM (digestTree base . (path </>)) . sort =<< listDirectory (base </> path))
        else (\d -> [d <> " " <> Text.pack path]) <$> sha256File (base </> path)

-- | The kernel of 'kernelOptions', and qemu's firmware.
kernel, generalKernel :: Reporter Report -> Track' (Binary "podman") -> Build -> Op
kernel r podman b = kernelIn (kernelDir b) kernelScript r podman b
generalKernel r podman b = kernelIn (generalKernelDir b) (kernelScriptWith generalKernelOptions) r podman b

kernelIn :: FilePath -> Text -> Reporter Report -> Track' (Binary "podman") -> Build -> Op
kernelIn dir script r podman b =
    madeBy r podman "kernel" [toolsImage r podman, FS.sharedDir (FS.Directory downloads)] dir ["bzImage", "config", "OVMF.fd"] (pure []) $
        podmanArgs True [(downloads, "/downloads"), (dir, "/out")] toolsTag ["sh", "-c", script]
  where
    downloads = b.build_out </> "downloads"

{- | The image of a declaration: @image.raw@, a disk that boots by itself on a
machine with UEFI, and @manifest.json@, every file in it.

The files are put into an empty tree each time, so nothing of a build before
stays. The tree becomes the disk, the files are read back out of the disk, and
unless they are exactly the declared ones, with the bytes of their sources,
there is no new image.
-}
image :: Reporter Report -> Track' (Binary "podman") -> Flavour -> Build -> Declaration -> Op
image = imageWith Small

-- | 'image' with the supervisor of one's choice.
imageWith :: Supervisor -> Reporter Report -> Track' (Binary "podman") -> Flavour -> Build -> Declaration -> Op
imageWith supervisor r podman flavour b d =
    diskOf
        DiskParts
            { disk_name = d.decl_spec.image_name
            , disk_dir = imageDirWith supervisor b d.decl_spec.image_name
            , disk_kernel = (kernelDir b, kernel r podman b)
            , disk_files = guestFilesWith supervisor flavour b d
            , disk_mounts = mountPoints
            , disk_notes = ["declaration: " <> Text.decodeUtf8 (LByteString.toStrict (Aeson.encode d.decl_spec))]
            , disk_problems = problems d <> supervisorProblems supervisor d
            }
        r
        podman
        flavour
        b

{- | The image of a machine that is told what to run ("SreBox.SmallMachine"):
the kernel, PID 1, the static @salmon-machine@ of this path, and the runner. No
program, and no word of whom it follows: that is the machine disk's.
-}
generalImage :: FilePath -> Reporter Report -> Track' (Binary "podman") -> Flavour -> Build -> Op
generalImage program r podman flavour b =
    diskOf
        DiskParts
            { disk_name = "general"
            , disk_dir = generalImageDir flavour b
            , disk_kernel = (generalKernelDir b, generalKernel r podman b)
            , disk_files = generalFiles program flavour b
            , disk_mounts = generalMounts
            , disk_notes = []
            , disk_problems = []
            }
        r
        podman
        flavour
        b

generalImageDir :: Flavour -> Build -> FilePath
generalImageDir flavour b = b.build_out </> (if flavour == ForTests then "general-for-tests" else "general")

generalFiles :: FilePath -> Flavour -> Build -> [GuestFile]
generalFiles program flavour b =
    salmonsFiles program flavour b <> [written "/etc/resolv.conf" "" "empty: a place to mount on"]

-- | A place more than the others have: each program finds its files there.
generalMounts :: [FilePath]
generalMounts = "/job" : mountPoints

{- | PID 1, a configuration for it, and programs: nothing else is in the image,
and nothing holds the programs in limits. What the configuration names as the
supervisor runs as root. The guide is @resources\/init-cpp-service.md@.
-}
data PlainImage = PlainImage
    { plain_name :: Text
    , plain_conf :: Text
    -- ^ the text of @\/etc\/salmon-init.conf@
    , plain_files :: [ImageFile]
    }
    deriving (Eq, Show, Generic)

instance FromJSON PlainImage
instance ToJSON PlainImage

plainImage :: Reporter Report -> Track' (Binary "podman") -> Build -> PlainImage -> Op
plainImage r podman b x =
    diskOf
        DiskParts
            { disk_name = x.plain_name
            , disk_dir = plainImageDir b x.plain_name
            , disk_kernel = (kernelDir b, kernel r podman b)
            , disk_files = plainFiles b x
            , disk_mounts = plainMounts
            , disk_notes = ["PID 1 is told: " <> l | l <- Text.lines x.plain_conf]
            , disk_problems = plainProblems x
            }
        r
        podman
        Serving
        b

-- | Beside the others of the same name.
plainImageDir :: Build -> Text -> FilePath
plainImageDir b name = b.build_out </> "images" </> Text.unpack name <> "-plain"

plainFiles :: Build -> PlainImage -> [GuestFile]
plainFiles b x =
    [ GuestFile (InitImage.initPlacement (programsDir b </> "salmon-init")) ("rs/salmon-init, " <> with)
    , written initConfPath x.plain_conf "the declaration"
    ]
        <> map jobFile x.plain_files

-- | What PID 1 mounts; nobody mounts a @\/tmp@ or secrets here.
plainMounts :: [FilePath]
plainMounts = ["/dev", "/proc", "/run", "/sys"]

{- | Why this cannot be an image that starts something; empty when it can. PID 1
itself refuses nothing: it would boot, and run nothing.
-}
plainProblems :: PlainImage -> [Text]
plainProblems x =
    concat
        [ ["the image's name: a-z, 0-9 and -, at most 40" | not (validName x.plain_name)]
        , case supervisorCommand x.plain_conf of
            Nothing -> ["the configuration has no command with an absolute path under [slot.supervisor]: PID 1 would start nothing"]
            Just argv -> ["the configuration starts " <> p <> ", which is not among the programs" | p <- take 1 argv, p `notElem` [Text.pack f.file_path | f <- x.plain_files, f.file_executable]]
        , ["file " <> Text.pack f.file_path <> ": " <> why | f <- x.plain_files, why <- place f.file_path]
        , ["file " <> Text.pack f.file_path <> ": no origin" | f <- x.plain_files, Text.all isSpace f.file_origin]
        , overlaps (map (.file_path) x.plain_files)
        ]
  where
    place p
        | not (plainPath p) = ["not a plain absolute path"]
        | p `elem` own || any (`elem` own) (parents p) = ["PID 1's own"]
        | any (`elem` plainMounts) (p : parents p) = ["something is mounted over it"]
        | otherwise = []
    own = [InitImage.initTarget, initConfPath]

{- | The supervisor's words, as PID 1 reads them from its configuration
(@rs\/salmon-init@, @config.rs@): the last good line counts, @#@ begins a
comment, and there is no quoting.
-}
supervisorCommand :: Text -> Maybe [Text]
supervisorCommand = go False Nothing . map line . Text.lines
  where
    line = Text.strip . Text.takeWhile (/= '#')
    go _ found [] = found
    go inside found (l : ls)
        | "[" `Text.isPrefixOf` l = go (header l == Just "supervisor") found ls
        | inside
        , (k, v) <- Text.breakOn "=" l
        , Text.strip k == "command"
        , argv@(p : _) <- Text.words (Text.drop 1 v)
        , "/" `Text.isPrefixOf` p =
            go inside (Just argv) ls
        | otherwise = go inside found ls
    header l = Text.stripPrefix "slot." . Text.strip =<< Text.stripSuffix "]" (Text.drop 1 l)

-- | What differs between the disks 'diskOf' makes.
data DiskParts = DiskParts
    { disk_name :: Text
    , disk_dir :: FilePath
    , disk_kernel :: (FilePath, Op)
    , disk_files :: [GuestFile]
    , disk_mounts :: [FilePath]
    , disk_notes :: [Text]
    , disk_problems :: [Text]
    }

diskOf :: DiskParts -> Reporter Report -> Track' (Binary "podman") -> Flavour -> Build -> Op
diskOf x r podman flavour b =
    Binary.withBinaryWith Binary.streamed podman podmanRun (Run args) $ \build ->
        op "minimal-image" (deps [programs r podman b, snd x.disk_kernel, FS.sharedDir (FS.Directory dir)]) $ \actions ->
            actions
                { help = "makes the disk image " <> Text.pack (dir </> "image.raw") <> " and the list of all it holds"
                , notes =
                    ["kernel " <> kernelVersion, "script content-hash: " <> sha256Text diskScript]
                        <> ["file " <> Text.pack (g_path g) <> " from " <> g_origin g | g <- files]
                        <> x.disk_notes
                        <> ["FOR TESTS: its supervisor can be told to leave protections out" | flavour == ForTests]
                , ref = mkRef "minimal-image" dir
                , check = checkImage
                , up = do
                    failWith x.disk_problems
                    removePathForcibly work
                    createDirectoryIfMissing True tree
                    let dirs = treeDirs x.disk_mounts files
                    forM_ dirs $ \p -> do
                        createDirectoryIfMissing True (tree <> p)
                        Posix.setFileMode (tree <> p) 0o755
                    Posix.setFileMode tree 0o755
                    forM_ files $ InitImage.applyPlacement silent tree . g_placement
                    ByteString.writeFile (work </> "bzImage") =<< ByteString.readFile bzImage
                    wanted <- declaredEntries x.disk_mounts files bzImage
                    build (contramap (Ran "image") r)
                    found <- readFound (work </> "found")
                    let bad = compareEntries wanted found
                    failWith ["the disk is not what was declared: " <> describeDifference y | y <- bad]
                    digest <- sha256File (work </> "image.raw")
                    size <- fromIntegral . Posix.fileSize <$> Posix.getFileStatus (work </> "image.raw")
                    let manifest = Manifest{manifest_name = x.disk_name, manifest_image_sha256 = digest, manifest_image_bytes = size, manifest_made_with = madeWith, manifest_entries = wanted}
                    removePathForcibly (dir </> "manifest.json")
                    renameFile (work </> "image.raw") (dir </> "image.raw")
                    LByteString.writeFile (work </> "manifest.json") (Aeson.encode manifest)
                    renameFile (work </> "manifest.json") (dir </> "manifest.json")
                    removePathForcibly work
                    runReporter r (Made (dir </> "image.raw") size digest)
                , down = mapM_ removePathForcibly [work, dir </> "image.raw", dir </> "manifest.json"]
                }
  where
    dir = x.disk_dir
    bzImage = fst x.disk_kernel </> "bzImage"
    work = dir </> "work"
    tree = work </> "tree"
    files = x.disk_files
    args = podmanArgs False [(work, "/work")] toolsTag ["sh", "-c", diskScript]
    madeWith = sha256Text (toolsTag <> diskScript)
    checkImage = do
        r' <- try $ do
            m <- readManifest (dir </> "manifest.json")
            wanted <- declaredEntries x.disk_mounts files bzImage
            digest <- sha256File (dir </> "image.raw")
            pure $
                if m.manifest_entries /= wanted || m.manifest_made_with /= madeWith
                    then Failure "made from something else"
                    else if m.manifest_image_sha256 /= digest then Failure "the image is not the one of its manifest" else Success
        pure (either (\e -> Failure ("not there: " <> ioReason e)) id r')

-------------------------------------------------------------------------------
-- The files of an image

-- | A file of the root, where its bytes come from and who says so.
data GuestFile = GuestFile
    { g_placement :: InitImage.Placement
    , g_origin :: Text
    }

g_path :: GuestFile -> FilePath
g_path g = g.g_placement.placementTarget

-- | Every file of the root: ours, then the job's.
guestFiles :: Flavour -> Build -> Declaration -> [GuestFile]
guestFiles = guestFilesWith Small

guestFilesWith :: Supervisor -> Flavour -> Build -> Declaration -> [GuestFile]
guestFilesWith supervisor flavour b d =
    ours
        <> map jobFile d.decl_files
  where
    ours = case supervisor of
        Small ->
            [ GuestFile (InitImage.initPlacement (programsDir b </> "salmon-init")) ("rs/salmon-init, " <> with)
            , GuestFile (host supervisorPath (runnerFrom flavour b) 0o755) ("rs/salmon-minimal, " <> with)
            , written "/etc/salmon-init.conf" supervisorConf "written by SreBox.MinimalImage"
            , written "/etc/salmon-minimal.json" spec "the declaration"
            ]
        RunBySalmon program ->
            salmonsFiles program flavour b
                <> [ written "/etc/salmon-init.json" (asText (salmonBootDocument d.decl_spec.image_name)) "written by SreBox.MinimalImage"
                   , written (programFile d.decl_spec.image_name) spec "the declaration"
                   ]
                -- where the runner mounts the name servers of the machine
                <> [written resolvConf "" "empty: a place to mount on" | resolvConf `notElem` map (.file_path) d.decl_files]
    resolvConf = "/etc/resolv.conf"
    spec = asText d.decl_spec
    asText :: (ToJSON a) => a -> Text
    asText = Text.decodeUtf8 . LByteString.toStrict . Aeson.encode

-- | Of every image that salmon runs.
salmonsFiles :: FilePath -> Flavour -> Build -> [GuestFile]
salmonsFiles program flavour b =
    [ GuestFile (InitImage.initPlacement (programsDir b </> "salmon-init")) ("rs/salmon-init, " <> with)
    , GuestFile (host salmonPath program 0o755) "salmon-machine, from this repository, static"
    , GuestFile (host runnerPath (runnerFrom flavour b) 0o755) ("rs/salmon-minimal, " <> with)
    , written "/etc/salmon-init.conf" salmonConf "written by SreBox.MinimalImage"
    ]

jobFile :: ImageFile -> GuestFile
jobFile f = GuestFile (host f.file_path f.file_from (if f.file_executable then 0o755 else 0o644)) f.file_origin

initConfPath :: FilePath
initConfPath = "/etc/salmon-init.conf"

written :: FilePath -> Text -> Text -> GuestFile
written path text = GuestFile (InitImage.Placement (InitImage.Literal text) path 0o644)

host :: FilePath -> FilePath -> FileMode -> InitImage.Placement
host path from = InitImage.Placement (InitImage.FromHostFile from) path

with :: Text
with = "static, built with " <> rustImage

runnerFrom :: Flavour -> Build -> FilePath
runnerFrom flavour b = programsDir b </> (if flavour == ForTests then "for-tests/salmon-minimal-supervisor" else "salmon-minimal-supervisor")

-- | PID 1 takes the job's name as a slot's.
supervisorProblems :: Supervisor -> Declaration -> [Text]
supervisorProblems Small _ = []
supervisorProblems (RunBySalmon _) d =
    ["the image's name: at most 32, and not one of PID 1's own, as it is a slot of PID 1's" | Text.length n > 32 || n `elem` Protocol.reservedSlots]
  where
    n = d.decl_spec.image_name

-- | Where a machine that salmon runs has the declaration of its program.
programFile :: Text -> FilePath
programFile name = "/etc/salmon-programs/" <> Text.unpack name <> ".json"

{- | What salmon is told at boot, in two seeds: what the machine is, and what
it runs. Neither has an address in it: that is the machine disk's.
-}
salmonBootDocument :: Text -> Follow.Document
salmonBootDocument name =
    Follow.Document
        { Follow.docId = name
        , Follow.docSeeds = [Follow.SeedWords ["network"], Follow.SeedWords ["program", "--file", programFile name]]
        , Follow.docPublished = Nothing
        }

salmonPath, runnerPath :: FilePath
salmonPath = "/sbin/salmon-machine"
runnerPath = "/sbin/salmon-minimal-run"

supervisorPath :: FilePath
supervisorPath = "/sbin/salmon-minimal-supervisor"

-- | What PID 1 is told: the supervisor, and nothing on the console.
supervisorConf, salmonConf :: Text
supervisorConf = confOf supervisorPath
salmonConf = confOf salmonPath

confOf :: FilePath -> Text
confOf path =
    Text.unlines
        [ "[slot.console]"
        , "command = none"
        , "[slot.supervisor]"
        , "command = " <> Text.pack path
        ]

-- | Where the kernel, PID 1 and the supervisor mount: empty in the image.
mountPoints :: [FilePath]
mountPoints = ["/dev", "/proc", "/run", "/secrets", "/sys", "/tmp"]

treeDirs :: [FilePath] -> [GuestFile] -> [FilePath]
treeDirs mounts files = Map.keys (Map.fromList [(p, ()) | p <- mounts <> concatMap (parents . g_path) files])

data Kind = Directory | Regular
    deriving (Eq, Ord, Show)

-- | Something in the image. The boot partition's names begin with @boot:@.
data Entry = Entry
    { entry_path :: Text
    , entry_kind :: Kind
    , entry_mode :: Text
    -- ^ as @ls@ writes it; empty on the boot partition, which has none
    , entry_owner :: Text
    , entry_sha256 :: Maybe Text
    , entry_bytes :: Maybe Integer
    , entry_origin :: Text
    -- ^ not something that can be read back: 'compareEntries' ignores it
    }
    deriving (Eq, Show)

instance ToJSON Entry where
    toJSON e =
        object
            [ "path" .= e.entry_path
            , "kind" .= (if e.entry_kind == Directory then "directory" else "file" :: Text)
            , "mode" .= e.entry_mode
            , "owner" .= e.entry_owner
            , "sha256" .= e.entry_sha256
            , "bytes" .= e.entry_bytes
            , "origin" .= e.entry_origin
            ]

instance FromJSON Entry where
    parseJSON = withObject "entry" $ \o -> do
        k <- o .: "kind"
        Entry
            <$> o .: "path"
            <*> (if k == ("directory" :: Text) then pure Directory else if k == "file" then pure Regular else fail "kind")
            <*> o .: "mode"
            <*> o .: "owner"
            <*> o .: "sha256"
            <*> o .: "bytes"
            <*> o .: "origin"

data Manifest = Manifest
    { manifest_name :: Text
    , manifest_image_sha256 :: Text
    , manifest_image_bytes :: Integer
    , manifest_made_with :: Text
    , manifest_entries :: [Entry]
    }
    deriving (Eq, Show)

instance ToJSON Manifest where
    toJSON m =
        object
            [ "salmon-minimal-manifest" .= (1 :: Int)
            , "name" .= m.manifest_name
            , "image" .= object ["sha256" .= m.manifest_image_sha256, "bytes" .= m.manifest_image_bytes]
            , "kernel" .= object ["version" .= kernelVersion, "command_line" .= kernelCommandLine]
            , "made_with" .= m.manifest_made_with
            , "entries" .= m.manifest_entries
            ]

instance FromJSON Manifest where
    parseJSON = withObject "manifest" $ \o -> do
        img <- o .: "image"
        Manifest <$> o .: "name" <*> img .: "sha256" <*> img .: "bytes" <*> o .: "made_with" <*> o .: "entries"

readManifest :: FilePath -> IO Manifest
readManifest path = either (ioError . userError . ((path <> ": ") <>)) pure . Aeson.eitherDecodeStrict =<< ByteString.readFile path

-- | What must be in the disk, with the digests of the sources.
declaredEntries :: [FilePath] -> [GuestFile] -> FilePath -> IO [Entry]
declaredEntries mounts files bzImage = do
    regular <- forM files $ \g -> do
        bytes <- case g.g_placement.placementSource of
            InitImage.FromHostFile p -> ByteString.readFile p
            InitImage.Literal t -> pure (Text.encodeUtf8 t)
        pure (file (Text.pack (g_path g)) (modeText g.g_placement.placementMode) "0/0" bytes g.g_origin)
    kernelBytes <- ByteString.readFile bzImage
    pure . sortOn (.entry_path) $
        [Entry (Text.pack p) Directory "drwxr-xr-x" "0/0" Nothing Nothing "SreBox.MinimalImage" | p <- "/" : treeDirs mounts files]
            <> regular
            <> [Entry p Directory "" "" Nothing Nothing "SreBox.MinimalImage" | p <- ["boot:/EFI", "boot:/EFI/BOOT"]]
            <> [file "boot:/EFI/BOOT/BOOTX64.EFI" "" "" kernelBytes ("Linux " <> kernelVersion <> " from kernel.org, built with " <> toolsTag)]
  where
    file path mode owner bytes origin = Entry path Regular mode owner (Just (sha256Bytes bytes)) (Just (fromIntegral (ByteString.length bytes))) origin
    modeText :: FileMode -> Text
    modeText m = Text.pack ('-' : concat [bits (m `shiftR` s .&. 7) | s <- [6, 3, 0]])
    bits n = [if n .&. 4 /= 0 then 'r' else '-', if n .&. 2 /= 0 then 'w' else '-', if n .&. 1 /= 0 then 'x' else '-']

data Difference
    = Missing Text
    | Unexpected Text
    | -- | the path, and what of it
      Differs Text Text
    deriving (Eq, Show)

describeDifference :: Difference -> Text
describeDifference x = case x of
    Missing p -> p <> " is missing"
    Unexpected p -> p <> " is there and was not declared"
    Differs p what -> p <> " has another " <> what

{- | Declared against found, origins aside. Empty only when they are the same
files, kinds, modes, owners and bytes.
-}
compareEntries :: [Entry] -> [Entry] -> [Difference]
compareEntries wanted found =
    concat
        [ [Missing p | p <- Map.keys (w `Map.difference` f)]
        , [Unexpected p | p <- Map.keys (f `Map.difference` w)]
        , concat (Map.elems (Map.intersectionWithKey differ w f))
        , [Differs p "place: it is there twice" | es <- [wanted, found], (p, n) <- Map.toList (Map.fromListWith (+) [(e.entry_path, 1 :: Int) | e <- es]), n > 1]
        ]
  where
    w = byPath wanted
    f = byPath found
    byPath :: [Entry] -> Map.Map Text Entry
    byPath es = Map.fromList [(e.entry_path, e) | e <- es]
    differ :: Text -> Entry -> Entry -> [Difference]
    differ p a b =
        [ Differs p what
        | (what, same) <-
            [ ("kind", a.entry_kind == b.entry_kind)
            , ("mode", a.entry_mode == b.entry_mode)
            , ("owner", a.entry_owner == b.entry_owner)
            , ("content", a.entry_sha256 == b.entry_sha256 && a.entry_bytes == b.entry_bytes)
            ]
        , not same
        ]

{- | The lines of @unsquashfs -lln -d root@: mode, owner, size, date, time,
path. Anything that is neither a file nor a directory is refused.
-}
parseListing :: Text -> Either Text [(Text, Kind, Text, Text, Integer)]
parseListing = mapM one . filter (not . Text.null) . Text.lines
  where
    one l = case Text.words l of
        [mode, owner, size, _, _, path]
            | Just rest <- Text.stripPrefix "root" path
            , Right (n, "") <- Text.decimal size
            , Just kind <- kindOf mode ->
                Right (if Text.null rest then "/" else rest, kind, mode, owner, n)
        _ -> Left ("in the image, and neither a file nor a directory: " <> l)
    kindOf mode = case Text.take 1 mode of
        "-" -> Just Regular
        "d" -> Just Directory
        _ -> Nothing

-- | The lines of @sha256sum@ over @.\/...@: path to digest.
parseDigests :: Text -> Map.Map Text Text
parseDigests t = Map.fromList [(Text.drop 1 p, d) | l <- Text.lines t, (d, rest) <- [Text.breakOn "  " l], p <- [Text.drop 2 rest], "./" `Text.isPrefixOf` p]

-- | What 'diskScript' found when it opened the finished disk.
readFound :: FilePath -> IO [Entry]
readFound dir = do
    partitions <- Text.strip <$> text "partitions"
    unless (partitions == "2") $ die ("the disk has " <> partitions <> " partitions")
    digests <- parseDigests <$> text "root.digests"
    rootEntries <- either die (pure . map (entry digests)) . parseListing =<< text "root.list"
    espDigests <- parseDigests <$> text "esp.digests"
    espSizes <- parseDigests <$> text "esp.sizes"
    esp <- filter (not . Text.null) . Text.lines <$> text "esp.list"
    pure (rootEntries <> map (espEntry espDigests espSizes . Text.drop 2) esp)
  where
    text n = Text.decodeUtf8 <$> ByteString.readFile (dir </> n)
    entry digests (path, kind, mode, owner, size)
        | kind == Regular = Entry path kind mode owner (Map.lookup path digests) (Just size) ""
        | otherwise = Entry path kind mode owner Nothing Nothing ""
    -- mdir ends a directory with a slash
    espEntry digests sizes p = case Text.stripSuffix "/" p of
        Just q -> Entry ("boot:" <> q) Directory "" "" Nothing Nothing ""
        Nothing -> Entry ("boot:" <> p) Regular "" "" (Map.lookup p digests) (number =<< Map.lookup p sizes) ""
    number t = either (const Nothing) (Just . fst) (Text.decimal t)

-------------------------------------------------------------------------------

failWith :: [Text] -> IO ()
failWith [] = pure ()
failWith ps = die (Text.intercalate "; " ps)

die :: Text -> IO a
die why = throwIO (userError (Text.unpack ("minimal image: " <> why)))

tshow :: (Show a) => a -> Text
tshow = Text.pack . show

sha256Bytes :: ByteString.ByteString -> Text
sha256Bytes = Text.decodeUtf8 . Base16.encode . hash

sha256Text :: Text -> Text
sha256Text = sha256Bytes . Text.encodeUtf8

sha256File :: FilePath -> IO Text
sha256File path = Text.decodeUtf8 . Base16.encode . hashlazy <$> LByteString.readFile path
