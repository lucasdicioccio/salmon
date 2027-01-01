{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Many experiments of one laptop behind one tunnel and one sign-in: run
__on the laptop__, as its user, without root. The server's half is
"SreBox.PublicSites"' @experiments@; the binary is @salmon-publish@.

> visitor -> server: TLS, sign-in, tunnel -> laptop: gateway -> experiment

* __Once per laptop__ ('laptopOp'): a gateway (nginx) and, in its network
  namespace, the tunnel's kit. The gateway answers on its own loopback, which
  the kit alone shares.
* __Per experiment__ ('experimentOp'): a container, or a port something on the
  laptop already listens on. Nothing is restarted for it: the gateway joins
  one more network and reloads its configuration. __The server is told
  nothing__: a name ends in the laptop's ("SreBox.Experiments.Names"), and
  the server already sends all of those here.

= What keeps experiments apart

Each container is alone, with the gateway, on a podman network of its own
that is @--internal@: no route leads out of it. So it reaches neither another
experiment, nor the laptop, nor the home network, nor the internet, and the
gateway listens to none of them. It runs hardened ('image_hardened'), with a
memory limit, no file of the laptop, and not the laptop's @\/etc\/hosts@,
which podman copies otherwise.

'image_internet' gives it a second network with a way out, on which every
private range is routed to an address nobody has: the internet answers, the
home network, the laptop and the other experiments do not. (An address of the
laptop that is itself public would.)

A 'LocalPort' is a program running as you, on the laptop: nothing here
confines it. The gateway gets a unix socket that leads to that port and to
no other (systemd's @systemd-socket-proxyd@).

A 'FromSession' is a port in the container of an agents-exe session, for
"SreBox.TunnelDesk": a second, locked-down nginx (the /helper/) in that
container's network leads from a unix socket to the port. It never has a page
without the sign-in.

= What stays on the laptop

@run down@ of an experiment removes its container, networks and files, and of
the laptop the gateway and the kit; the tunnel's key stays, so the server
goes on knowing the laptop. Everything starts again with the user's systemd
(at boot with lingering on).
-}
module SreBox.Experiments (
    -- * Declaration
    Laptop (..),
    laptopFromFile,
    laptopProblems,
    Experiment (..),
    Source (..),
    Image (..),
    image,
    SessionPort (..),
    experimentProblems,
    url,

    -- * Pure parts
    Addresses (..),
    addresses,
    freeSlot,
    slots,
    unitName,
    gatewayName,
    gatewayContainer,
    experimentContainer,
    renderHelper,
    helperArgs,
    renderGateway,
    renderRoute,
    renderAttachment,
    internalNetworkArgs,
    outwardNetworkArgs,
    keyPath,
    joinPath,

    -- * What is published
    recordPath,
    published,

    -- * On the laptop
    gatewayAnswersFor,
    readLaptop,
    lockLaptop,
    tryLockFile,
    writePrivately,

    -- * Nodes
    Report (..),
    laptopOp,
    experimentOp,
    experimentOpWith,
    tunnelKey,
) where

import Control.Concurrent (threadDelay)
import Control.Exception (IOException, bracket, finally, throwIO, try)
import Control.Monad (unless, void, when)
import Data.Aeson (FromJSON (..), ToJSON (..), (.:), (.:?), (.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Bits (shiftR, (.&.))
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Base64 as Base64
import qualified Data.ByteString.Char8 as C8
import qualified Data.ByteString.Lazy as LByteString
import qualified Data.Char as Char
import Data.Either (rights)
import Data.List (find, sort)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust, isNothing)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Data.Time (UTCTime, diffUTCTime, getCurrentTime)
import Data.Word (Word32)
import GHC.Generics (Generic)
import GHC.IO.Handle.Lock (LockMode (ExclusiveLock), hTryLock)
import qualified Network.Socket as Socket
import qualified Network.Socket.ByteString as Socket
import System.Directory (createDirectoryIfMissing, doesFileExist, listDirectory, removeDirectory, renameFile)
import System.Exit (ExitCode (..))
import System.FilePath (isAbsolute, takeDirectory, takeExtension, (</>))
import System.IO (Handle, IOMode (ReadMode), hClose, withBinaryFile)
import System.Posix.Files (removeLink, setFileMode)
import System.Posix.IO (OpenFileFlags (..), OpenMode (ReadOnly, ReadWrite), closeFd, defaultFileFlags, fdToHandle, openFd)
import System.Process (proc)
import System.Process.ByteString (readCreateProcessWithExitCode)
import System.Timeout (timeout)
import Text.Printf (printf)

import Salmon.Actions.UpDown (CheckResult (..))
import Salmon.Builtin.Extension
import qualified Salmon.Builtin.Nodes.Binary as Binary
import qualified Salmon.Builtin.Nodes.Podman as Podman
import qualified Salmon.Builtin.Nodes.Podman.Quadlet as Quadlet
import qualified Salmon.Builtin.Nodes.Systemd as Systemd
import Salmon.Op.OpGraph (inject)
import Salmon.Op.Ref (mkRef)
import Salmon.Op.Track (Track (..))
import Salmon.Reporter

import SreBox.Experiments.Names
import SreBox.TunnelJoin (JoinDoc (..), joinProblems, renderJoin)
import qualified SreBox.TunnelSidecar as Sidecar
import SreBox.WireGuardMesh (parseCidr)

-------------------------------------------------------------------------------

data Report
    = RunSystemd !Systemd.Report
    | RunPodman !Binary.Report
    | RunSystemctl !Binary.Report
    deriving (Show)

-------------------------------------------------------------------------------

data Laptop
    = Laptop
    { laptop_name :: Text
    -- ^ what its experiments' names end in: letters and digits, no dash
    , laptop_domain :: Text
    -- ^ the domain the server answers for
    , laptop_join :: JoinDoc
    -- ^ the tunnel: exactly one port, from the server's to the gateway's
    , laptop_gateway_image :: Text
    -- ^ nginx (the official image)
    , laptop_kit_image :: Text
    -- ^ @rs\/salmon-tunnel-kit@, on this machine or where podman can pull it
    , laptop_state_dir :: FilePath
    -- ^ the key, the gateway's configuration and the list of experiments;
    -- the user's alone
    , laptop_quadlet_dir :: FilePath
    , laptop_systemd_dir :: FilePath
    , laptop_prefix :: Text
    -- ^ what every container, network and unit made here starts with
    , laptop_networks :: Text
    -- ^ a \/16 or smaller, cut into the experiments' networks. They exist
    -- only inside rootless podman: this clashes with another podman network,
    -- not with the laptop's.
    }
    deriving (Eq, Show, Generic)

instance FromJSON Laptop where parseJSON = Aeson.genericParseJSON (options 7)
instance ToJSON Laptop where toJSON = Aeson.genericToJSON (options 7)

options :: Int -> Aeson.Options
options n = Aeson.defaultOptions{Aeson.fieldLabelModifier = drop n, Aeson.rejectUnknownFields = True, Aeson.omitNothingFields = True}

{- | A laptop from its file, given the user's home. Only what the server says
(@name@, @domain@, @join@) has to be there; the images and places have
defaults.
-}
laptopFromFile :: FilePath -> LByteString.ByteString -> Either String Laptop
laptopFromFile home bytes = do
    o <- Aeson.eitherDecode bytes
    case Aeson.fromJSON (Aeson.Object (o <> defaults)) of
        Aeson.Success l -> Right l
        Aeson.Error e -> Left e
  where
    defaults =
        KeyMap.fromList
            [ "gateway_image" .= ("docker.io/library/nginx:1.31.9-alpine" :: Text)
            , "kit_image" .= ("localhost/salmon-tunnel-kit:1" :: Text)
            , "state_dir" .= (home </> ".local/state/salmon-publish")
            , "quadlet_dir" .= (home </> ".config/containers/systemd")
            , "systemd_dir" .= (home </> ".config/systemd/user")
            , "prefix" .= ("exp" :: Text)
            , "networks" .= ("10.231.0.0/16" :: Text)
            ]

-- | One published thing.
data Experiment
    = Experiment
    { exp_name :: Text
    , exp_access :: Access
    , exp_source :: Source
    , exp_slot :: Int
    -- ^ which part of 'laptop_networks' is its own: 'freeSlot'
    }
    deriving (Eq, Show)

data Source
    = FromImage Image
    | -- | a TCP port of the laptop's loopback
      LocalPort Int
    | FromSession SessionPort
    deriving (Eq, Show)

{- | A port in the container of an agents-exe session, until a moment. What is
in it was asked when the page was opened ("SreBox.TunnelDesk"): a container
that was stopped and started has another network.
-}
data SessionPort
    = SessionPort
    { session_id :: Text
    , session_container :: Text
    -- ^ podman's whole id of it, not the name, which its successor gets
    , session_network :: FilePath
    -- ^ podman's path of its network namespace
    , session_port :: Int
    -- ^ HTTP, on the container's loopback
    , session_until :: UTCTime
    }
    deriving (Eq, Show, Generic)

instance FromJSON SessionPort where parseJSON = Aeson.genericParseJSON (options 8)
instance ToJSON SessionPort where toJSON = Aeson.genericToJSON (options 8)

data Image
    = Image
    { image_ref :: Text
    -- ^ best by digest: a tag that moves is not noticed
    , image_port :: Int
    -- ^ what it listens on, HTTP
    , image_args :: [Text]
    , image_hardened :: Bool
    -- ^ no capability, a read-only image, no new privileges; an image that
    -- changes user at its start needs 'False'
    , image_internet :: Bool
    , image_memory :: Text
    -- ^ podman's @--memory@
    , image_env_file :: Maybe FilePath
    -- ^ its secrets, from a file of the laptop: only the path is ever told
    }
    deriving (Eq, Show, Generic)

instance FromJSON Image where parseJSON = Aeson.genericParseJSON (options 6)
instance ToJSON Image where toJSON = Aeson.genericToJSON (options 6)

-- | An image and its port: hardened, without the internet, 1 GB at most.
image :: Text -> Int -> Image
image ref port = Image ref port [] True False "1g" Nothing

instance ToJSON Experiment where
    toJSON e =
        Aeson.object
            [ "name" .= e.exp_name
            , "public" .= (e.exp_access == Public)
            , "slot" .= e.exp_slot
            , case e.exp_source of
                FromImage i -> "image" .= i
                LocalPort p -> "local_port" .= p
                FromSession s -> "session" .= s
            ]

instance FromJSON Experiment where
    parseJSON = Aeson.withObject "experiment" $ \o -> do
        fromImage <- o .:? "image"
        fromPort <- o .:? "local_port"
        fromSession <- o .:? "session"
        source <- case (fromImage, fromPort, fromSession) of
            (Just i, Nothing, Nothing) -> pure (FromImage i)
            (Nothing, Just p, Nothing) -> pure (LocalPort p)
            (Nothing, Nothing, Just s) -> pure (FromSession s)
            _ -> fail "an experiment is either an \"image\", a \"local_port\" or a \"session\""
        Experiment <$> o .: "name" <*> (access <$> o .: "public") <*> pure source <*> o .: "slot"
      where
        access isPublic = if isPublic then Public else SignedIn

-- | Where visitors find it.
url :: Laptop -> Experiment -> Text
url l e = "https://" <> host l e

host :: Laptop -> Experiment -> Text
host l e = hostName l.laptop_domain l.laptop_name e.exp_access e.exp_name

-------------------------------------------------------------------------------

laptopProblems :: Laptop -> [Text]
laptopProblems l =
    mconcat
        [ laptopNameProblems l.laptop_name
        , ["the domain \"" <> l.laptop_domain <> "\" is not a lowercase DNS name" | not (domainOk l.laptop_domain)]
        , joinProblems l.laptop_join
        , ["the tunnel of a laptop forwards one port, to its gateway" | length l.laptop_join.join_ports /= 1]
        , ["the " <> what <> "'s path must be absolute, without a colon, a quote or a space" | (what, p) <- paths, not (pathOk p)]
        , ["the prefix \"" <> l.laptop_prefix <> "\" is not a few lowercase letters and digits" | Text.null l.laptop_prefix || Text.length l.laptop_prefix > 20 || not (Text.all (\c -> Char.isAsciiLower c || Char.isDigit c && Char.isAscii c) l.laptop_prefix)]
        , ["the networks \"" <> l.laptop_networks <> "\" are not an IPv4 range of /8 to /28" | isNothing (networkBase l)]
        , Quadlet.containerProblems (gatewayContainer l)
        ]
  where
    paths = [("state directory" :: Text, l.laptop_state_dir), ("quadlet directory", l.laptop_quadlet_dir), ("systemd directory", l.laptop_systemd_dir)]
    pathOk p = isAbsolute p && not (any (\c -> Char.isSpace c || c `elem` (":\"\\%$" :: String)) p)
    domainOk d = not (Text.null d) && Text.length d <= 189 && all labelOk (Text.splitOn "." d)
    labelOk p = not (Text.null p) && Text.length p <= 63 && Text.all (\c -> Char.isAsciiLower c || Char.isDigit c && Char.isAscii c || c == '-') p && Text.head p /= '-' && Text.last p /= '-'

-- | What is wrong with an experiment of a laptop that is itself right.
experimentProblems :: Laptop -> Experiment -> [Text]
experimentProblems l e =
    mconcat
        [ experimentNameProblems l.laptop_name e.exp_name
        , ["the laptop's networks have no room for a slot " <> tshow e.exp_slot | e.exp_slot < 0 || e.exp_slot >= slots l]
        , case e.exp_source of
            LocalPort p -> [tshow p <> " is not a port" | not (portOk p)]
            FromImage i ->
                [tshow i.image_port <> " is not a port" | not (portOk i.image_port)]
                    <> ["the image starts with a dash or has a space in it" | "-" `Text.isPrefixOf` i.image_ref || Text.any Char.isSpace i.image_ref]
                    <> ["the memory limit \"" <> i.image_memory <> "\" is not like 512m or 2g" | not (memoryOk i.image_memory)]
                    <> ["the environment file's path is not absolute, or has a space in it" | Just p <- [i.image_env_file], not (isAbsolute p) || any Char.isSpace p]
                    <> Quadlet.containerProblems (experimentContainer l e i)
            FromSession s ->
                [tshow s.session_port <> " is not a port" | not (portOk s.session_port)]
                    <> ["the page of a session is never without the sign-in" | e.exp_access /= SignedIn]
                    <> ["the session \"" <> s.session_id <> "\" is not letters, digits and dashes" | not (plain 64 (\c -> Char.isAsciiUpper c || Char.isAsciiLower c || isDigit c || c == '-') s.session_id)]
                    <> ["\"" <> s.session_container <> "\" is not podman's id of a container" | Text.length s.session_container /= 64 || not (plain 64 (\c -> isDigit c || c `elem` ['a' .. 'f']) s.session_container)]
                    <> ["the container has no network of its own to join" | not (isAbsolute s.session_network) || any (\c -> Char.isSpace c || Char.isControl c || c `elem` (",:" :: String)) s.session_network]
        ]
  where
    portOk p = p >= 1 && p <= 65535
    isDigit c = Char.isDigit c && Char.isAscii c
    plain most ok t = not (Text.null t) && Text.length t <= most && Text.all ok t
    memoryOk m = case Text.unsnoc m of
        Just (n, u) -> u `elem` ("mg" :: String) && not (Text.null n) && Text.length n <= 6 && Text.all Char.isDigit n && Text.any (/= '0') n
        Nothing -> False

-------------------------------------------------------------------------------
-- addresses

{- | An experiment's networks: 16 addresses, the first half for the network it
shares with the gateway, the second for its way out.
-}
data Addresses
    = Addresses
    { net_inside :: Text
    , net_gateway :: Text
    -- ^ the gateway's address in it
    , net_experiment :: Text
    , net_outside :: Text
    , net_experiment_outside :: Text
    , net_nobody :: Text
    -- ^ an address of the way out that no one has, where private ranges end
    }
    deriving (Eq, Show)

networkBase :: Laptop -> Maybe (Word32, Int)
networkBase l = case parseCidr l.laptop_networks of
    Just (base, len) | len >= 8, len <= 28, base .&. (2 ^ (32 - len) - 1) == 0 -> Just (base, len)
    _ -> Nothing

-- | How many experiments the laptop's networks have room for.
slots :: Laptop -> Int
slots l = maybe 0 (\(_, len) -> 2 ^ (28 - len)) (networkBase l)

addresses :: Laptop -> Int -> Addresses
addresses l slot =
    Addresses
        { net_inside = at 0 <> "/29"
        , net_gateway = at 2
        , net_experiment = at 3
        , net_outside = at 8 <> "/29"
        , net_experiment_outside = at 11
        , net_nobody = at 13
        }
  where
    base = maybe 0 fst (networkBase l) + 16 * fromIntegral slot
    at :: Word32 -> Text
    at n = Text.intercalate "." [tshow (((base + n) `shiftR` s) .&. 255) | s <- [24, 16, 8, 0]]

{- | One network of a container, with an address that says the hardware one
too: a container started again keeps it, or the other side would go on sending
to the one before for some seconds.
-}
fixedAddress :: Text -> Text -> Text
fixedAddress network ip = network <> ":ip=" <> ip <> ",mac=" <> hardwareAddress ip

-- | @02@ marks an address nobody sold.
hardwareAddress :: Text -> Text
hardwareAddress ip = Text.intercalate ":" ("02:5a" : map (hex . read . Text.unpack) (Text.splitOn "." ip))
  where
    hex :: Int -> Text
    hex n = Text.pack (printf "%02x" n)

-- | The slot an experiment has, or the first one nobody has.
freeSlot :: Text -> [Experiment] -> Int
freeSlot name known = case find ((== name) . (.exp_name)) known of
    Just e -> e.exp_slot
    Nothing -> firstNot 0 (sort (map (.exp_slot) known))
  where
    firstNot n (s : rest)
        | s < n = firstNot n rest
        | s == n = firstNot (n + 1) rest
    firstNot n _ = n

-------------------------------------------------------------------------------
-- names and places

-- | An experiment's container, unit and network. No name has an underscore,
-- so the others never meet it.
unitName :: Laptop -> Text -> Text
unitName l name = l.laptop_prefix <> "-" <> name

outwardNetwork :: Laptop -> Text -> Text
outwardNetwork l name = unitName l name <> "_out"

gatewayName :: Laptop -> Text
gatewayName l = l.laptop_prefix <> "_gateway"

gatewayDir, portsDir, namesDir, keyPath, joinPath, recordsDir :: Laptop -> FilePath
gatewayDir l = l.laptop_state_dir </> "gateway"
portsDir l = l.laptop_state_dir </> "ports"
namesDir l = gatewayDir l </> "names"
keyPath l = l.laptop_state_dir </> "tunnel.key"
joinPath l = l.laptop_state_dir </> "join.json"
recordsDir l = l.laptop_state_dir </> "published"

recordPath, routePath, namePath, attachmentPath, socketPath :: Laptop -> Experiment -> FilePath
recordPath l e = recordsDir l </> Text.unpack e.exp_name <> ".json"
routePath l e = gatewayDir l </> "routes" </> Text.unpack e.exp_name <> ".conf"
namePath l e = namesDir l </> Text.unpack (host l e)
attachmentPath l e = l.laptop_quadlet_dir </> Text.unpack (gatewayName l) <> ".container.d" </> Text.unpack e.exp_name <> ".conf"
socketPath l e = portsDir l </> Text.unpack e.exp_name <> ".sock"

-- | What only a 'FromSession' has: the directory its socket is alone in, the
-- socket, and the helper's configuration.
pageDir, pageSocket, helperPath :: Laptop -> Experiment -> FilePath
pageDir l e = portsDir l </> Text.unpack e.exp_name
pageSocket l e = pageDir l e </> "page.sock"
helperPath l e = l.laptop_state_dir </> "helpers" </> Text.unpack e.exp_name <> ".conf"

-- | Every experiment of this laptop, in the order of names.
published :: Laptop -> IO [Experiment]
published l = do
    files <- either (const [] :: IOException -> [FilePath]) id <$> try (listDirectory (recordsDir l))
    rights <$> mapM (Aeson.eitherDecodeFileStrict . (recordsDir l </>)) (sort (filter ((== ".json") . takeExtension) files))

-------------------------------------------------------------------------------
-- on the laptop

{- | Does the gateway have this name by now? It takes a new configuration a
moment after it was told to, and goes on with the one before when it cannot.
Asked on its own loopback, as the kit does; what the experiment itself says
does not matter, nor that it is slow. An image without curl is taken at its word.
-}
gatewayAnswersFor :: Laptop -> Experiment -> IO Bool
gatewayAnswersFor l e = do
    (_, out, _) <- quietly "podman" ["exec", gatewayName l, "sh", "-c", "curl -s -m 5 -H \"Host: $1\" \"http://$2/\" | head -c 600", "sh", host l e, gatewayListen l]
    pure (not (nothingHere l `Text.isInfixOf` out))

-- | What the gateway says of a name it does not have.
nothingHere :: Laptop -> Text
nothingHere l = "The laptop " <> l.laptop_name <> " publishes nothing under this name."

{- | The laptop's file, and the user's home for what it leaves out. 'Left' is a
sentence.
-}
readLaptop :: FilePath -> FilePath -> IO (Either String Laptop)
readLaptop home path = do
    there <- doesFileExist path
    if not there
        then pure (Left (path <> " is not there: it is what `salmon-sites laptop-file` prints on the server"))
        else do
            read' <- laptopFromFile home <$> LByteString.readFile path
            pure $ case read' of
                Left e -> Left (path <> ": " <> e)
                Right l -> case laptopProblems l of
                    [] -> Right l
                    ps -> Left (path <> ": " <> Text.unpack (Text.intercalate "; " ps))

{- | One command at a time: two would give one part of the networks twice. With
a number of seconds, 'Nothing' is that somebody else had it all that time.
-}
lockLaptop :: Laptop -> Maybe Int -> IO a -> IO (Maybe a)
lockLaptop l patience act = do
    createDirectoryIfMissing True l.laptop_state_dir
    setFileMode l.laptop_state_dir 0o700
    go (fmap (* 10) patience)
  where
    go left =
        tryLockFile (l.laptop_state_dir </> "lock") >>= \got -> case got of
            Just h -> Just <$> act `finally` hClose h
            Nothing
                | left == Just 0 -> pure Nothing
                | otherwise -> threadDelay 100000 >> go (fmap (subtract 1) left)

{- | The file, made if missing, locked until the handle is closed or the
process ends, however it ends. 'Nothing' when another process has it. It is
closed on exec: podman leaves helpers running, which would inherit the lock
and hold it for as long as they live.
-}
tryLockFile :: FilePath -> IO (Maybe Handle)
tryLockFile path = do
    h <- fdToHandle =<< openFd path ReadWrite defaultFileFlags{creat = Just 0o600, cloexec = True}
    got <- hTryLock h ExclusiveLock
    if got then pure (Just h) else Nothing <$ hClose h

-------------------------------------------------------------------------------
-- the gateway

guestDir, guestPorts :: FilePath
guestDir = "/etc/salmon"
guestPorts = "/run/ports"

{- | nginx as the operator, who is its image's own user inside: it reads the
operator's private files and has no capability. Podman's default network is
the kit's way to the server; nothing listens on it.
-}
gatewayContainer :: Laptop -> Quadlet.Container
gatewayContainer l =
    Quadlet.hardened $
        (Quadlet.container (Podman.ContainerName (gatewayName l)) l.laptop_gateway_image)
            { Quadlet.containerScope = Systemd.User
            , Quadlet.containerUnitDir = l.laptop_quadlet_dir
            , Quadlet.containerDescription = "gateway of the experiments of " <> l.laptop_name <> " (salmon)"
            , Quadlet.containerExec = ["nginx", "-c", Text.pack (guestDir </> "nginx.conf")]
            , Quadlet.containerNetwork = Just "bridge"
            , Quadlet.containerKeepId = Just (Quadlet.keepIdAs 101 101)
            , Quadlet.containerVolumes =
                [ Podman.VolumeMount (gatewayDir l) guestDir Podman.ReadOnly
                , Podman.VolumeMount (portsDir l) guestPorts Podman.ReadOnly
                ]
            , Quadlet.containerWantedBy = Just "default.target"
            , Quadlet.containerWatched = [gatewayDir l </> "nginx.conf"]
            }

gatewayPort :: Laptop -> Int
gatewayPort l = case l.laptop_join.join_ports of
    ((_, local) : _) -> local
    [] -> 8080

{- | The gateway's own part. A name it does not have is a 404, a program that
does not answer within two seconds a 503, both in a sentence. The laptop's
own name lists the experiments: one empty file each, which nginx lists.
-}
renderGateway :: Laptop -> Text
renderGateway l =
    Text.unlines
        [ "# written by salmon (SreBox.Experiments); edits are overwritten"
        , "daemon off;"
        , "worker_processes 1;"
        , "pid /tmp/nginx.pid;"
        , "error_log stderr error;"
        , ""
        , "events {"
        , "    worker_connections 1024;"
        , "}"
        , ""
        , "http {"
        , "    access_log off;"
        , "    server_tokens off;"
        , "    server_names_hash_bucket_size 256;"
        , "    server_names_hash_max_size 8192;"
        , "    client_max_body_size 0;"
        , "    client_body_temp_path /tmp/body;"
        , "    proxy_temp_path /tmp/proxy;"
        , "    fastcgi_temp_path /tmp/fastcgi;"
        , "    uwsgi_temp_path /tmp/uwsgi;"
        , "    scgi_temp_path /tmp/scgi;"
        , ""
        , "    map $http_upgrade $connection_upgrade {"
        , "        default upgrade;"
        , "        '' close;"
        , "    }"
        , ""
        , "    proxy_http_version 1.1;"
        , "    proxy_connect_timeout 2s;"
        , "    proxy_read_timeout 3600s;"
        , "    proxy_buffering off;"
        , "    proxy_ignore_headers X-Accel-Redirect X-Accel-Expires X-Accel-Limit-Rate X-Accel-Charset;"
        , "    proxy_set_header Host $host;"
        , "    proxy_set_header Upgrade $http_upgrade;"
        , "    proxy_set_header Connection $connection_upgrade;"
        , ""
        , "    server {"
        , "        listen " <> gatewayListen l <> " default_server;"
        , "        server_name _;"
        , "        default_type text/html;"
        , "        return 404 \"<!DOCTYPE html><title>No such experiment</title><h1>No such experiment</h1><p>" <> nothingHere l <> "</p>\";"
        , "    }"
        , ""
        , "    server {"
        , "        listen " <> gatewayListen l <> ";"
        , "        server_name " <> laptopHost l.laptop_domain l.laptop_name <> ";"
        , "        root " <> Text.pack (guestDir </> "names") <> ";"
        , "        location = / {"
        , "            autoindex on;"
        , "        }"
        , "        location = /index.json {"
        , "            rewrite ^ /json/ last;"
        , "        }"
        , "        location = /json/ {"
        , "            internal;"
        , "            alias " <> Text.pack (guestDir </> "names") <> "/;"
        , "            autoindex on;"
        , "            autoindex_format json;"
        , "        }"
        , "        location ~ \"^/([a-z0-9.-]+)$\" {"
        , "            return 302 https://$1/;"
        , "        }"
        , "    }"
        , ""
        , "    include " <> Text.pack (guestDir </> "routes") <> "/*.conf;"
        , "}"
        ]

gatewayListen :: Laptop -> Text
gatewayListen l = "127.0.0.1:" <> tshow (gatewayPort l)

-- | One experiment in the gateway's configuration.
renderRoute :: Laptop -> Experiment -> Text
renderRoute l e =
    Text.unlines
        [ "server {"
        , "    listen " <> gatewayListen l <> ";"
        , "    server_name " <> host l e <> ";"
        , "    location / {"
        , "        proxy_pass http://" <> upstream <> ";"
        , "        error_page 502 504 = @stopped;"
        , "    }"
        , "    location @stopped {"
        , "        default_type text/html;"
        , "        return 503 \"<!DOCTYPE html><title>Not running</title><h1>Not running</h1><p>The experiment " <> e.exp_name <> " of " <> l.laptop_name <> " is stopped, or still starting.</p>\";"
        , "    }"
        , "}"
        ]
  where
    upstream = case e.exp_source of
        FromImage i -> (addresses l e.exp_slot).net_experiment <> ":" <> tshow i.image_port
        LocalPort _ -> "unix:" <> Text.pack (guestPorts </> Text.unpack e.exp_name <> ".sock")
        FromSession _ -> "unix:" <> Text.pack (guestPorts </> Text.unpack e.exp_name </> "page.sock")

{- | The gateway's quadlet has one more network when it next starts. The
network is made there if something (@podman network prune@) took it away: the
gateway of all the others would not start without it.
-}
renderAttachment :: Laptop -> Experiment -> Text
renderAttachment l e =
    Text.unlines
        [ "[Container]"
        , "Network=" <> fixedAddress (unitName l e.exp_name) (addresses l e.exp_slot).net_gateway
        , ""
        , "[Service]"
        , "ExecStartPre=/usr/bin/podman " <> Text.unwords (internalNetworkArgs l e)
        ]

internalNetworkArgs :: Laptop -> Experiment -> [Text]
internalNetworkArgs l e =
    ["network", "create", "--ignore", "--internal", "--label=" <> ownerLabel l e, "--subnet=" <> (addresses l e.exp_slot).net_inside, unitName l e.exp_name]

outwardNetworkArgs :: Laptop -> Experiment -> [Text]
outwardNetworkArgs l e =
    ["network", "create", "--ignore", "--opt=isolate=strict", "--label=" <> ownerLabel l e, "--subnet=" <> a.net_outside]
        <> ["--route=" <> range <> "," <> a.net_nobody | range <- privateRanges]
        <> [outwardNetwork l e.exp_name]
  where
    a = addresses l e.exp_slot

-- | What is not the internet. Podman gives a container the laptop's own
-- services at an address of 169.254.0.0/16.
privateRanges :: [Text]
privateRanges = ["10.0.0.0/8", "100.64.0.0/10", "169.254.0.0/16", "172.16.0.0/12", "192.168.0.0/16"]

ownerLabel :: Laptop -> Experiment -> Text
ownerLabel l e = "salmon.experiment=" <> unitName l e.exp_name

-------------------------------------------------------------------------------
-- an experiment

experimentContainer :: Laptop -> Experiment -> Image -> Quadlet.Container
experimentContainer l e i =
    (if i.image_hardened then Quadlet.hardened else id) $
        (Quadlet.container (Podman.ContainerName (unitName l e.exp_name)) i.image_ref)
            { Quadlet.containerScope = Systemd.User
            , Quadlet.containerUnitDir = l.laptop_quadlet_dir
            , Quadlet.containerDescription = "experiment " <> e.exp_name <> " (salmon)"
            , Quadlet.containerExec = i.image_args
            , Quadlet.containerEnvFile = i.image_env_file
            , Quadlet.containerNetwork = Just (fixedAddress (unitName l e.exp_name) a.net_experiment)
            , Quadlet.containerPodmanArgs =
                ["--memory=" <> i.image_memory, "--hosts-file=none"]
                    <> (if i.image_internet then ["--network=" <> fixedAddress (outwardNetwork l e.exp_name) a.net_experiment_outside] else [])
            , Quadlet.containerWantedBy = Just "default.target"
            }
  where
    a = addresses l e.exp_slot

-------------------------------------------------------------------------------
-- a session's port

{- | The helper's whole configuration: bytes from a socket to one port of the
session's loopback. @user root@ is the container's, which outside is the
account that runs podman: nginx must not try to become another.
-}
renderHelper :: Int -> Text
renderHelper port =
    Text.unlines
        [ "# written by salmon (SreBox.Experiments); edits are overwritten"
        , "daemon off;"
        , "user root;"
        , "worker_processes 1;"
        , "pid /tmp/nginx.pid;"
        , "error_log stderr error;"
        , "events {"
        , "    worker_connections 1024;"
        , "}"
        , "stream {"
        , "    server {"
        , "        listen unix:/run/page/page.sock;"
        , "        proxy_connect_timeout 2s;"
        , "        proxy_timeout 1h;"
        , "        proxy_pass 127.0.0.1:" <> tshow port <> ";"
        , "    }"
        , "}"
        ]

{- | @podman run@ of the helper, which podman ends by itself after that many
seconds. The network is joined by its path: shared by the container's name,
podman would refuse to remove that container while the helper is there. Not
with the gateway's @--userns keep-id@: podman writes a setting of the network
it joins, and may not from another user namespace.
-}
helperArgs :: Laptop -> Experiment -> SessionPort -> Int -> [Text]
helperArgs l e s seconds =
    ["run", "--detach", "--name=" <> unitName l e.exp_name]
        <> ["--label=" <> k <> "=" <> v | (k, v) <- helperLabels l e s]
        <> [ "--network=ns:" <> Text.pack s.session_network
           , "--user=0:0"
           , "--cap-drop=all"
           , "--security-opt=no-new-privileges"
           , "--read-only"
           , "--pull=never"
           , "--memory=64m"
           , "--pids-limit=16"
           , "--timeout=" <> tshow seconds
           , "--volume=" <> Text.pack (helperPath l e) <> ":/etc/salmon/nginx.conf:ro"
           , "--volume=" <> Text.pack (pageDir l e) <> ":/run/page"
           , l.laptop_gateway_image
           , "nginx"
           , "-c"
           , "/etc/salmon/nginx.conf"
           ]

-- | Whose the helper is, and for which container and port.
helperLabels :: Laptop -> Experiment -> SessionPort -> [(Text, Text)]
helperLabels l e s = [("salmon.experiment", unitName l e.exp_name), ("salmon.session-port", s.session_container <> ":" <> tshow s.session_port)]

data Answer = Answers | NotHttp | NoAnswer
    deriving (Eq, Show)

{- | Ask the page through its socket, as the gateway will. The helper always
takes the connection, and ends it when nobody listens behind it: a connection
that stays open without a word is a slow app. By the directory's descriptor:
the path itself may be longer than a socket's may be.
-}
askPage :: FilePath -> Text -> IO Answer
askPage dir name =
    either (const NoAnswer :: IOException -> Answer) id <$> try (bracket (openFd dir ReadOnly defaultFileFlags{directory = True, cloexec = True}) closeFd ask)
  where
    ask fd = bracket (Socket.socket Socket.AF_UNIX Socket.Stream Socket.defaultProtocol) Socket.close $ \s -> do
        Socket.withFdSocket s Socket.setCloseOnExecIfNeeded
        Socket.connect s (Socket.SockAddrUnix ("/proc/self/fd/" <> show fd <> "/page.sock"))
        Socket.sendAll s ("GET / HTTP/1.1\r\nHost: " <> Text.encodeUtf8 name <> "\r\nUser-Agent: salmon-desk\r\nConnection: close\r\n\r\n")
        said <- timeout 3000000 (Socket.recv s 5)
        pure $ case said of
            Nothing -> Answers
            Just b
                | ByteString.null b -> NoAnswer
                | b `C8.isPrefixOf` "HTTP/" -> Answers
                | otherwise -> NotHttp

-------------------------------------------------------------------------------
-- nodes

{- | The gateway and the tunnel. Its @run down@ leaves the experiments where
they are, unanswered, and the key.
-}
laptopOp :: Reporter Report -> Laptop -> Op
laptopOp r l = case laptopProblems l of
    ps@(_ : _) -> refusedOp "laptop" l.laptop_name ps
    [] ->
        op "experiments-laptop" (deps [containers]) $ \actions ->
            actions
                { help = "the gateway and the tunnel of the experiments of " <> l.laptop_name
                , notes = ["names end in " <> suffix l.laptop_domain l.laptop_name SignedIn, "run down keeps the tunnel's key and the list of experiments"]
                , ref = mkRef "experiments-laptop" (gatewayName l)
                }
  where
    gateway = gatewayContainer l
    kit = Sidecar.sidecar gateway l.laptop_kit_image (joinPath l) (keyPath l)
    containers = Sidecar.tunnelSidecar (contramap RunSystemd r) ignoreTrack (Track (const configuration)) (Track (const kitFiles)) gateway kit
    configuration =
        op "experiments-gateway-files" (deps [fileOp (gatewayDir l </> "nginx.conf") (renderGateway l) `inject` directories]) $ \a ->
            a{ref = mkRef "experiments-gateway-files" (gatewayDir l)}
    kitFiles =
        op "experiments-tunnel-files" (deps [tunnelKey l, fileOp (joinPath l) (renderJoin l.laptop_join) `inject` directories]) $ \a ->
            a{ref = mkRef "experiments-tunnel-files" l.laptop_state_dir}
    directories = privateDirectories l

privateDirectories :: Laptop -> Op
privateDirectories l =
    op "experiments-directories" nodeps $ \a ->
        a
            { help = "the directories under " <> Text.pack l.laptop_state_dir <> ", the user's alone"
            , notes = ["kept by run down"]
            , ref = mkRef "experiments-directories" l.laptop_state_dir
            , up = do
                mapM_ (createDirectoryIfMissing True) [l.laptop_state_dir, gatewayDir l </> "routes", namesDir l, portsDir l, recordsDir l]
                setFileMode l.laptop_state_dir 0o700
            }

{- | 32 random bytes in base64 are a WireGuard private key. Made once, never
replaced, and never told: its public half is what the kit prints.
-}
tunnelKey :: Laptop -> Op
tunnelKey l =
    op "experiments-tunnel-key" (deps [privateDirectories l]) $ \a ->
        a
            { help = "the tunnel's private key at " <> Text.pack path
            , notes = ["made here once", "kept by run down"]
            , ref = mkRef "experiments-tunnel-key" path
            , check = there <$> doesFileExist path
            , up = do
                already <- doesFileExist path
                unless already $ do
                    bytes <- withBinaryFile "/dev/urandom" ReadMode (`ByteString.hGet` 32)
                    writePrivately path (Base64.encode bytes <> "\n")
            }
  where
    path = keyPath l
    there yes = if yes then Success else Failure "there is no key"

-- | One experiment on a laptop where 'laptopOp' is up.
experimentOp :: Reporter Report -> Laptop -> Experiment -> Op
experimentOp r = experimentOpWith r id ignoreTrack

{- | 'experimentOp' for a recipe that builds on it: a change to the container
(volumes, say) and what must be there before it starts. A change to the
container's networks undoes what keeps experiments apart.
-}
experimentOpWith ::
    Reporter Report ->
    (Quadlet.Container -> Quadlet.Container) ->
    Track' Quadlet.Container ->
    Laptop ->
    Experiment ->
    Op
experimentOpWith r change before l e = case laptopProblems l <> experimentProblems l e of
    ps@(_ : _) -> refusedOp "experiment" e.exp_name ps
    [] ->
        op "experiment" (deps [routed]) $ \a ->
            a
                { help = e.exp_name <> " at " <> url l e <> (if e.exp_access == Public then ", open to anybody" else ", behind the sign-in")
                , ref = mkRef "experiment" (unitName l e.exp_name)
                }
  where
    -- down goes the other way: first the name, the record last, so that an
    -- experiment half removed is still listed and can be removed again
    routed = route `inject` program
    record = fileOp (recordPath l e) (Text.decodeUtf8 (LByteString.toStrict (Aeson.encode e)) <> "\n") `inject` privateDirectories l

    program = case e.exp_source of
        LocalPort p -> localPort p `inject` record
        FromSession s -> helper s `inject` record
        FromImage i ->
            let c = change (experimentContainer l e i)
                ours = networkOp e.exp_name (unitName l e.exp_name) (internalNetworkArgs l e) (addresses l e.exp_slot).net_inside
                out = [networkOp e.exp_name (outwardNetwork l e.exp_name) (outwardNetworkArgs l e) (addresses l e.exp_slot).net_outside | i.image_internet]
                networks = op "experiment-networks" (deps (ours : out)) $ \a -> a{ref = mkRef "experiment-networks" (unitName l e.exp_name)}
                standing = Track $ \c' -> op "experiment-prerequisites" (deps [networks, run before c']) $ \a -> a{ref = mkRef "experiment-prerequisites" (unitName l e.exp_name)}
             in op "experiment-inside" (deps [attachment `inject` ours, fmap (fmap (onlyInstalled c)) (Quadlet.quadletContainer (contramap RunSystemd r) ignoreTrack standing c)]) $ \a ->
                    a{ref = mkRef "experiment-inside" (unitName l e.exp_name)}

    -- an experiment whose image could not be had has no unit to stop, and has
    -- to be removable all the same
    onlyInstalled :: Quadlet.Container -> Extension -> Extension
    onlyInstalled c ext
        | ext.ref `elem` [mkRef "systemd-unit" (Quadlet.serviceTarget c), mkRef "file-contents" (Quadlet.quadletPath c)] =
            ext{down = doesFileExist (Quadlet.quadletPath c) >>= \there -> when there (ext.down >> forget c)}
        | otherwise = ext

    -- a program that ends with an error when it is told to stop would stay
    -- listed as failed, under a name that is gone
    forget :: Quadlet.Container -> IO ()
    forget c = void (readCreateProcessWithExitCode (proc "systemctl" ["--user", "reset-failed", Text.unpack (Quadlet.serviceTarget c)]) "")

    networkOp :: Text -> Text -> [Text] -> Text -> Op
    networkOp name network args subnet =
        op "experiment-network" (deps [record]) $ \a ->
            a
                { help = "the network " <> network <> ", " <> subnet <> ", of " <> name <> " alone"
                , notes = [Text.unwords args]
                , ref = mkRef "experiment-network" network
                , check = maybe (Failure "there is no such network") (\found -> if found == (owner, subnet) then Success else Failure "the network is not as declared") <$> networkIs network
                , up = do
                    found <- networkIs network
                    case found of
                        Just (o, _) | o /= owner -> throwIO (userError ("the network " <> Text.unpack network <> " is there and was not made for this experiment"))
                        Just (_, s) | s /= subnet -> podman ["network", "rm", network]
                        _ -> pure ()
                    podman args
                , down = do
                    found <- networkIs network
                    when (fmap fst found == Just owner) $ podman ["network", "rm", network]
                }
      where
        owner = unitName l name

    -- the running gateway joins now, and its next start finds it written
    attachment :: Op
    attachment =
        op "experiment-attachment" nodeps $ \a ->
            a
                { help = "the gateway is on the network of " <> e.exp_name
                , notes = [renderAttachment l e]
                , ref = mkRef "experiment-attachment" (unitName l e.exp_name)
                , check = do
                    written <- sameContents path (renderAttachment l e)
                    joined <- gatewayNetworks
                    pure $ if written && maybe True (network `elem`) joined then Success else Failure "the gateway is not on it"
                , up = do
                    installed <- doesFileExist (Quadlet.quadletPath (gatewayContainer l))
                    unless installed $ throwIO (userError "this laptop has no gateway yet: salmon-publish laptop up")
                    writePrivately path (Text.encodeUtf8 (renderAttachment l e))
                    systemctl ["daemon-reload"]
                    joined <- gatewayNetworks
                    when (maybe False (network `notElem`) joined) $
                        podman ["network", "connect", "--ip=" <> gatewayIp, "--mac-address=" <> hardwareAddress gatewayIp, network, gatewayName l]
                , down = do
                    removeIfThere path
                    -- the last one takes the directory with it
                    void (try (removeDirectory (takeDirectory path)) :: IO (Either IOException ()))
                    systemctl ["daemon-reload"]
                    joined <- gatewayNetworks
                    when (maybe False (network `elem`) joined) $
                        podman ["network", "disconnect", network, gatewayName l]
                }
      where
        path = attachmentPath l e
        gatewayIp = (addresses l e.exp_slot).net_gateway
        network = unitName l e.exp_name

    route :: Op
    route =
        op "experiment-route" nodeps $ \a ->
            a
                { help = "the gateway sends " <> host l e <> " to " <> e.exp_name
                , notes = [renderRoute l e]
                , ref = mkRef "experiment-route" (unitName l e.exp_name)
                , check = do
                    written <- (&&) <$> sameContents (routePath l e) (renderRoute l e) <*> doesFileExist (namePath l e)
                    pure (if written then Success else Failure "the gateway's configuration does not have it")
                , up = do
                    writePrivately (routePath l e) (Text.encodeUtf8 (renderRoute l e))
                    writePrivately (namePath l e) ""
                    reloadGateway
                , down = do
                    mapM_ removeIfThere [routePath l e, namePath l e]
                    reloadGateway
                }

    localPort :: Int -> Op
    localPort p =
        op "experiment-port" nodeps $ \a ->
            a
                { help = "a socket for the gateway that leads to 127.0.0.1:" <> tshow p
                , notes = ["nothing here confines the program on that port"]
                , ref = mkRef "experiment-port" (unitName l e.exp_name)
                , check = do
                    written <- and <$> mapM (uncurry sameContents) files
                    (code, _, _) <- quietly "systemctl" ["--user", "is-active", socketUnit]
                    pure (if written && code == ExitSuccess then Success else Failure "the socket is not there")
                , up = do
                    mapM_ (\(path, text) -> writePrivately path (Text.encodeUtf8 text)) files
                    systemctl ["daemon-reload"]
                    systemctl ["enable", socketUnit]
                    void (quietly "systemctl" ["--user", "stop", serviceUnit])
                    systemctl ["restart", socketUnit]
                , down = do
                    there <- doesFileExist socketFile
                    when there $ systemctl ["disable", "--now", socketUnit]
                    void (quietly "systemctl" ["--user", "stop", serviceUnit])
                    mapM_ (removeIfThere . fst) files
                    removeIfThere (socketPath l e)
                    systemctl ["daemon-reload"]
                }
      where
        socketUnit = unitName l e.exp_name <> ".socket"
        serviceUnit = unitName l e.exp_name <> ".service"
        socketFile = l.laptop_systemd_dir </> Text.unpack socketUnit
        files =
            [
                ( socketFile
                , Text.unlines ["[Unit]", "Description=experiment " <> e.exp_name <> " (salmon)", "", "[Socket]", "ListenStream=" <> Text.pack (socketPath l e), "SocketMode=0600", "", "[Install]", "WantedBy=sockets.target"]
                )
            ,
                ( l.laptop_systemd_dir </> Text.unpack serviceUnit
                , Text.unlines ["[Unit]", "Description=experiment " <> e.exp_name <> " to port " <> tshow p <> " (salmon)", "", "[Service]", "ExecStart=/usr/lib/systemd/systemd-socket-proxyd --exit-idle-time=60s 127.0.0.1:" <> tshow p]
                )
            ]

    -- a page is for a while and in a hurry: what must be there is asked for,
    -- and an app that does not answer is a failure
    helper :: SessionPort -> Op
    helper s =
        op "experiment-helper" nodeps $ \a ->
            a
                { help = "a helper leads from the gateway to port " <> tshow s.session_port <> " of the session " <> s.session_id
                , notes = [Text.unwords (filter (not . ("--timeout=" `Text.isPrefixOf`)) (helperArgs l e s 0)), "until " <> tshow s.session_until, renderHelper s.session_port]
                , ref = mkRef "experiment-helper" name
                , check = do
                    found <- helperIs
                    written <- sameContents (helperPath l e) (renderHelper s.session_port)
                    pure (if written && found == Just (True, Map.fromList (helperLabels l e s)) then Success else Failure "the helper is not running")
                , up = do
                    joined <- gatewayNetworks
                    unless (isJust joined) $ refuse "the gateway of this laptop does not run: salmon-publish laptop up"
                    removeHelper True
                    now <- getCurrentTime
                    let seconds = ceiling (diffUTCTime s.session_until now) :: Int
                    when (seconds <= 0) $ refuse "its time is over"
                    createDirectoryIfMissing True (pageDir l e)
                    setFileMode (pageDir l e) 0o700
                    removeIfThere (pageSocket l e)
                    writePrivately (helperPath l e) (Text.encodeUtf8 (renderHelper s.session_port))
                    -- who opened the page ends it first
                    podman (helperArgs l e s (seconds + 60))
                    wait (40 :: Int)
                , down = do
                    removeHelper False
                    mapM_ removeIfThere [pageSocket l e, helperPath l e]
                    void (try (removeDirectory (pageDir l e)) :: IO (Either IOException ()))
                }
      where
        name = unitName l e.exp_name
        refuse why = throwIO (userError (Text.unpack why))
        nothing = "nothing answers on port " <> tshow s.session_port <> " of the container: start the app first, in the background, listening on 127.0.0.1:" <> tshow s.session_port
        wait n =
            askPage (pageDir l e) (host l e) >>= \answer -> case answer of
                Answers -> pure ()
                NotHttp -> refuse ("what listens on port " <> tshow s.session_port <> " of the container does not speak HTTP")
                NoAnswer
                    | n <= 0 -> refuse nothing
                    | otherwise -> threadDelay 250000 >> wait (n - 1)

        -- does it run, and its labels of ours
        helperIs :: IO (Maybe (Bool, Map.Map Text Text))
        helperIs = do
            (code, out, err) <- quietly "podman" ["container", "inspect", "--format={{.State.Running}} {{json .Config.Labels}}", name]
            case (code, Text.breakOn " " (Text.strip out)) of
                (ExitSuccess, (running, labels)) ->
                    pure (Just (running == "true", maybe Map.empty (Map.filterWithKey (\k _ -> "salmon." `Text.isPrefixOf` k)) (Aeson.decodeStrict (Text.encodeUtf8 labels))))
                _
                    | "no such container" `Text.isInfixOf` Text.toLower err -> pure Nothing
                    | otherwise -> throwIO (userError ("podman did not say whether " <> Text.unpack name <> " is there: " <> Text.unpack (Text.strip err)))

        -- by label: a container of that name may be somebody else's
        removeHelper strict = do
            found <- helperIs
            case found of
                Nothing -> pure ()
                Just (_, labels)
                    | Map.lookup "salmon.experiment" labels == Just name -> podman ["rm", "--force", "--time=2", name]
                    | strict -> refuse ("the container " <> name <> " is there and was not made for this page")
                    | otherwise -> pure ()

    -- a gateway that is not running reads its files when it starts
    reloadGateway = do
        joined <- gatewayNetworks
        when (isJust joined) $ podman ["kill", "--signal=HUP", gatewayName l]

    -- the networks of the gateway, if it runs
    gatewayNetworks :: IO (Maybe [Text])
    gatewayNetworks = do
        (code, out, _) <- quietly "podman" ["container", "inspect", "--format={{.State.Running}}{{range $k, $v := .NetworkSettings.Networks}} {{$k}}{{end}}", gatewayName l]
        pure $ case (code, Text.words out) of
            (ExitSuccess, "true" : networks) -> Just networks
            _ -> Nothing

    -- whose it is, and its range
    networkIs :: Text -> IO (Maybe (Text, Text))
    networkIs network = do
        (code, out, _) <- quietly "podman" ["network", "inspect", "--format={{index .Labels \"salmon.experiment\"}} {{range .Subnets}}{{.Subnet}}{{end}}", network]
        pure $ case (code, Text.words out) of
            (ExitSuccess, [owner, subnet]) -> Just (owner, subnet)
            (ExitSuccess, _) -> Just ("", "")
            _ -> Nothing

    podman, systemctl :: [Text] -> IO ()
    podman args = Binary.untrackedExec command args "" (contramap RunPodman r)
      where
        command :: Binary.Command "podman" [Text]
        command = Binary.Command (proc "podman" . map Text.unpack)
    systemctl args = Binary.untrackedExec command args "" (contramap RunSystemctl r)
      where
        command :: Binary.Command "systemctl" [Text]
        command = Binary.Command (proc "systemctl" . ("--user" :) . map Text.unpack)

-- | A declaration that cannot be applied is one node that says why.
refusedOp :: Text -> Text -> [Text] -> Op
refusedOp what name ps =
    op "experiments-refused" nodeps $ \a ->
        a
            { help = "refuses the " <> what <> " " <> name
            , notes = ps
            , ref = mkRef "experiments-refused" (what, name)
            , up = throwIO (userError (Text.unpack (Text.intercalate "; " ps)))
            }

-------------------------------------------------------------------------------

{- | A small file of the user's alone. Unlike 'FS.filecontents' it has no node
for its directory, whose @down@ would fail on the other experiments' files.
-}
fileOp :: FilePath -> Text -> Op
fileOp path contents =
    op "experiments-file" nodeps $ \a ->
        a
            { help = "writes " <> Text.pack path
            , notes = [contents]
            , ref = mkRef "experiments-file" path
            , check = (\same -> if same then Success else Failure "missing or different") <$> sameContents path contents
            , up = writePrivately path (Text.encodeUtf8 contents)
            , down = removeIfThere path
            }

sameContents :: FilePath -> Text -> IO Bool
sameContents path contents =
    either (const False :: IOException -> Bool) (== Text.encodeUtf8 contents) <$> try (ByteString.readFile path)

-- | In place at once, and never readable by others.
writePrivately :: FilePath -> ByteString.ByteString -> IO ()
writePrivately path bytes = do
    createDirectoryIfMissing True (takeDirectory path)
    removeIfThere new
    ByteString.writeFile new ""
    setFileMode new 0o600
    ByteString.writeFile new bytes
    renameFile new path
  where
    new = path <> ".new"

removeIfThere :: FilePath -> IO ()
removeIfThere path = void (try (removeLink path) :: IO (Either IOException ()))

quietly :: FilePath -> [Text] -> IO (ExitCode, Text, Text)
quietly program args = do
    (code, out, err) <- readCreateProcessWithExitCode (proc program (map Text.unpack args)) ""
    pure (code, Text.decodeUtf8Lenient out, Text.decodeUtf8Lenient err)

tshow :: (Show a) => a -> Text
tshow = Text.pack . show
