{-# LANGUAGE DeriveGeneric #-}

{- | An OpenBao server (<https://openbao.org>) as a container of the machine
this runs on, set up so that __nobody but the people named holds what opens
it__, salmon included. 'baoOp' is the node; the binary is @salmon-openbao@.

= Who holds what

OpenBao makes its keys once, at the initialisation: shares of the key that
opens the store ("unseals" it), and a root token that may do anything. Both
are handed out in the answer of one request. So salmon makes that request with
the OpenPGP __public__ keys of the holders, and OpenBao answers each share, and
the token, encrypted to its holder ('initialised'). What salmon receives,
writes into 'handoverDir' and forgets is of use to nobody else, and there is no
way to ask for it in the clear: a holder without a key is refused.

A server that starts is sealed, after a reboot too. A person opens it: enough
holders each decrypt their share on a machine of their own and send it
('giveShare'). salmon asks for that ("Salmon.Builtin.Question": @run up@ exits
75 and says what to do, @run up --ask@ waits), and stores no share. The other
way, a key on the machine that opens the store by itself (OpenBao's @static@
seal), protects a stolen backup and nothing more; it is not offered.

The root token is asked for the same way, once: 'configured' sets the store up
with it, __revokes it__, and removes the file it was in. Another change of the
clients needs another token, which the holders make together
('startRootToken', 'giveRootShare').

= Clients

A 'Client' is a name, what it reads and what it writes. It gets a policy of its
own and a credential, a file in 'clientsDir' that whoever is to use it reads
("SreBox.OpenBao.Client": its tokens live two minutes and are given back). The
policy also lets it read itself, which is how a later run finds out without any
other right that nothing changed. A client that is no longer declared loses
its access and its file.

One more, 'keeper', always exists. It may copy the store, which is encrypted,
and begin the making of a root token, which the holders have to finish. It
reads no secret.

= Never again, never over

* A store is initialised if OpenBao says it is not, and only if this machine
  has no record of an earlier one. A record without its store means that the
  data went away: that is refused, and a person decides.
* @run down@ removes the container and its unit. It keeps the store, the audit
  log, the certificate, the credentials and the record.
* 'restoreBackup' refuses a store that has anything in it.
-}
module SreBox.OpenBao (
    -- * Declaration
    Bao (..),
    Holder (..),
    Client (..),
    defaultImage,
    baoProblems,
    publicKeyText,

    -- * Where things are
    Place (..),
    systemPlace,
    clientsDir,
    credentialPath,
    handoverDir,
    recordPath,
    setupTokenPath,
    auditPath,

    -- * Pure parts
    serverConfig,
    policyOf,
    roleOf,
    containerOf,
    allClients,
    keeper,

    -- * The node
    Report (..),
    baoOp,
    baoOpAt,

    -- * What a person does
    giveShare,
    giveSetupToken,
    startRootToken,
    giveRootShare,
    putValue,
    takeBackup,
    restoreBackup,
) where

import Control.Concurrent (threadDelay)
import Control.Exception (bracket, onException, throwIO)
import Control.Monad (filterM, forM, forM_, unless, void, when)
import Data.Aeson (FromJSON (..), ToJSON (..), Value (..), (.:), (.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Bits (shiftR, (.&.))
import Data.ByteString (ByteString)
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Base64 as Base64
import qualified Data.ByteString.Char8 as C8
import qualified Data.ByteString.Lazy as LByteString
import qualified Data.Char as Char
import Data.List (group, isSuffixOf, sort)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import GHC.Generics (Generic)
import System.Directory (createDirectory, createDirectoryIfMissing, doesDirectoryExist, doesFileExist, doesPathExist, listDirectory, removeFile, removePathForcibly, renameDirectory, renameFile)
import System.Exit (ExitCode (..))
import System.FilePath (dropExtension, takeDirectory, (</>))
import System.IO (hClose, hFlush, hSetBinaryMode)
import System.Posix.Files (ownerModes, setFileMode, setOwnerAndGroup)
import System.Posix.IO (OpenFileFlags (..), OpenMode (..), closeFd, defaultFileFlags, dup, fdToHandle, openFd)
import System.Posix.Unistd (fileSynchronise)
import System.Process (proc)
import System.Process.ByteString (readCreateProcessWithExitCode)
import Text.Read (readMaybe)

import Salmon.Actions.UpDown (CheckResult (..))
import Salmon.Builtin.Extension
import Salmon.Builtin.Nodes.Binary (justInstall)
import qualified Salmon.Builtin.Nodes.Debian.OS as Debian
import Salmon.Builtin.Nodes.Debian.Package (packagesKept)
import qualified Salmon.Builtin.Nodes.Filesystem as FS
import qualified Salmon.Builtin.Nodes.Podman as Podman
import qualified Salmon.Builtin.Nodes.Podman.Quadlet as Quadlet
import qualified Salmon.Builtin.Nodes.Readiness as Readiness
import qualified Salmon.Builtin.Nodes.Systemd as Systemd
import Salmon.Builtin.Question (Question (..), questionOp, step)
import Salmon.Op.OpGraph (OpGraph (..), inject)
import Salmon.Op.Ref (mkRef)
import Salmon.Op.Track (Track (..))
import Salmon.Reporter
import SreBox.OpenBao.Client

-------------------------------------------------------------------------------

data Bao = Bao
    { bao_name :: Text
    -- ^ the container, the unit and the directories. It starts with @openbao@.
    , bao_image :: Text
    -- ^ with a tag. Another one restarts the server, which is then sealed.
    , bao_listen :: Text
    -- ^ the IPv4 address it answers on, always over TLS
    , bao_port :: Int
    , bao_holders :: [Holder]
    -- ^ one share each
    , bao_threshold :: Int
    -- ^ how many of them open the store together
    , bao_root_holder :: Text
    -- ^ the 'holder_name' root tokens are encrypted to
    , bao_clients :: [Client]
    }
    deriving (Eq, Show, Generic)

data Holder = Holder
    { holder_name :: Text
    , holder_key_file :: Maybe FilePath
    -- ^ the file 'holder_key' is read from where the declaration is made
    , holder_key :: Maybe Text
    -- ^ an OpenPGP public key, in base 64 ('publicKeyText')
    }
    deriving (Eq, Show, Generic)

data Client = Client
    { client_name :: Text
    , client_reads :: [Text]
    -- ^ paths of secrets; the last word can be @*@, for all below
    , client_writes :: [Text]
    -- ^ writing is not reading
    }
    deriving (Eq, Show, Generic)

defaultImage :: Text
defaultImage = "ghcr.io/openbao/openbao:2.7.4"

instance FromJSON Bao where
    parseJSON = Aeson.withObject "openbao" $ \o -> Aeson.genericParseJSON (options 4) (Object (o <> defaults))
      where
        defaults = KeyMap.fromList ["name" .= ("openbao" :: Text), "image" .= defaultImage, "listen" .= ("127.0.0.1" :: Text), "port" .= (8200 :: Int), "clients" .= ([] :: [Client])]
instance ToJSON Bao where toJSON = Aeson.genericToJSON (options 4)
instance FromJSON Holder where parseJSON = Aeson.genericParseJSON (options 7)
instance ToJSON Holder where toJSON = Aeson.genericToJSON (options 7)
instance FromJSON Client where
    parseJSON = Aeson.withObject "client" $ \o -> Aeson.genericParseJSON (options 7) (Object (o <> KeyMap.fromList ["reads" .= ([] :: [Text]), "writes" .= ([] :: [Text])]))
instance ToJSON Client where toJSON = Aeson.genericToJSON (options 7)

options :: Int -> Aeson.Options
options n = Aeson.defaultOptions{Aeson.fieldLabelModifier = drop n, Aeson.rejectUnknownFields = True, Aeson.omitNothingFields = True}

-- | What is wrong with a declaration; empty when it can be applied.
baoProblems :: Bao -> [Text]
baoProblems b =
    concat
        [ ["the name " <> quoted b.bao_name <> " is not \"openbao\" and lowercase letters, digits or dashes, 24 at most" | not ("openbao" `Text.isPrefixOf` b.bao_name && word 24 b.bao_name)]
        , ["the image " <> quoted b.bao_image <> " is not REGISTRY/NAME:TAG" | not (imageOk b.bao_image)]
        , ["the address " <> quoted b.bao_listen <> " is not an IPv4 address of the machine" | not (ipv4 b.bao_listen)]
        , ["the port " <> tshow b.bao_port <> " is not in 1..65535" | b.bao_port < 1 || b.bao_port > 65535]
        , ["there is no holder" | null b.bao_holders]
        , duplicates "holder" (map (.holder_name) b.bao_holders)
        , ["the holder's name " <> quoted h.holder_name <> " is not lowercase letters, digits or dashes" | h <- b.bao_holders, not (word 40 h.holder_name)]
        , concat [holderProblems h | h <- b.bao_holders]
        , ["the threshold " <> tshow b.bao_threshold <> " is not in " <> (if n == 1 then "1..1" else "2.." <> tshow n) <> ": how many of the holders open the store together" | n > 0, b.bao_threshold < min 2 n || b.bao_threshold > n]
        , ["the root holder " <> quoted b.bao_root_holder <> " is not one of the holders" | b.bao_root_holder `notElem` map (.holder_name) b.bao_holders]
        , duplicates "client" (map (.client_name) b.bao_clients)
        , ["the client's name " <> quoted c.client_name <> " is not lowercase letters, digits or dashes" | c <- b.bao_clients, not (word 40 c.client_name)]
        , ["the client name \"keeper\" is taken" | c <- b.bao_clients, c.client_name == keeper]
        , ["the client " <> quoted c.client_name <> " reads and writes nothing" | c <- b.bao_clients, null (c.client_reads <> c.client_writes)]
        , concat [pathProblems (fromMaybe p (Text.stripSuffix "/*" p)) | c <- b.bao_clients, p <- c.client_reads <> c.client_writes]
        ]
  where
    n = length b.bao_holders
    holderProblems :: Holder -> [Text]
    holderProblems h = case h.holder_key of
        Nothing -> ["the holder " <> quoted h.holder_name <> " has no public key" <> maybe "" (\f -> ", " <> Text.pack f <> " was not read") h.holder_key_file]
        Just k -> either (\why -> ["the key of the holder " <> quoted h.holder_name <> " " <> why]) (const []) (publicKeyText (Text.encodeUtf8 k))
    duplicates what xs = ["the " <> what <> " " <> quoted x <> " is declared twice" | (x : _ : _) <- group (sort xs)]
    quoted t = "\"" <> t <> "\""
    word most t = Text.length t <= most && maybe False (Char.isAsciiLower . fst) (Text.uncons t) && Text.all (\c -> Char.isAsciiLower c || Char.isDigit c || c == '-') t
    imageOk t = Text.all (\c -> Char.isAscii c && (Char.isAlphaNum c || c `elem` ("-_./:@" :: String))) t && Text.any (== '/') t && Text.any (== ':') (Text.takeWhileEnd (/= '/') t)
    ipv4 t = case map (readMaybe . Text.unpack) (Text.splitOn "." t) of
        parts@[_, _, _, _] -> all (maybe False (\x -> x >= 0 && x <= (255 :: Int))) parts && t /= "0.0.0.0" && Text.all (\c -> Char.isDigit c || c == '.') t
        _ -> False

{- | An OpenPGP public key as @gpg --export@ writes it, with @--armor@ or
without, or already in base 64: in base 64, as OpenBao takes it. The refusal
does not quote it, and a private key is one.
-}
publicKeyText :: ByteString -> Either Text Text
publicKeyText given
    | "PRIVATE KEY BLOCK" `ByteString.isInfixOf` given = Left private
    | "-----BEGIN PGP PUBLIC KEY BLOCK-----" `ByteString.isInfixOf` given = packets (Base64.decode (dearmored given))
    | Right raw <- Base64.decode (C8.filter (not . Char.isSpace) given) = packets (Right raw)
    | otherwise = packets (Right given)
  where
    private = "is a private key: export the public one (gpg --export)"
    packets decoded = case decoded of
        Right raw | Just (first, _) <- ByteString.uncons raw, first >= 0x80, ByteString.length raw > 40 -> case tagOf first of
            6 -> Right (Text.decodeUtf8 (Base64.encode raw))
            5 -> Left private
            _ -> Left "is not an OpenPGP public key (gpg --export)"
        _ -> Left "is not an OpenPGP public key (gpg --export)"
    -- the packet's kind, in the new format of its first byte or in the old
    tagOf first = if first .&. 0x40 /= 0 then first .&. 0x3f else (first `shiftR` 2) .&. 0x0f
    dearmored =
        ByteString.concat
            . takeWhile (\l -> not ("=" `ByteString.isPrefixOf` l) && not ("-----" `ByteString.isPrefixOf` l))
            . drop 1
            . dropWhile (not . ByteString.null)
            . map C8.strip
            . dropWhile (not . ("-----BEGIN" `ByteString.isPrefixOf`))
            . C8.lines

tshow :: (Show a) => a -> Text
tshow = Text.pack . show

-------------------------------------------------------------------------------

{- | Where the files are, and whose systemd runs the container. Not part of a
declaration: 'systemPlace', unless this is a trial in somebody's own account
(rootless Podman, a user's systemd).
-}
data Place = Place
    { place_scope :: Systemd.Scope
    , place_units :: FilePath
    -- ^ the quadlets' directory
    , place_config :: FilePath
    , place_state :: FilePath
    , place_run :: FilePath
    -- ^ in memory
    }
    deriving (Eq, Show)

-- | By the 'bao_name': @\/etc@, @\/var\/lib@ and @\/run@.
systemPlace :: Text -> Place
systemPlace name = Place Systemd.System Quadlet.systemQuadletDir ("/etc" </> n) ("/var/lib" </> n) ("/run" </> n)
  where
    n = Text.unpack name

clientsDir, handoverDir, recordPath, setupTokenPath, auditPath, configPath, serverPath, tlsDir, noncePath :: Place -> FilePath
clientsDir p = p.place_config </> "clients"

-- | What the initialisation gave each holder, encrypted to them.
handoverDir p = p.place_config </> "handover"

-- | That this machine initialised a store. Has nothing secret in it.
recordPath p = p.place_config </> "initialised.json"
setupTokenPath p = p.place_run </> "setup-token"
auditPath p = p.place_state </> "audit" </> "audit.log"
configPath p = p.place_config </> "openbao.json"
serverPath p = p.place_config </> "server.json"
tlsDir p = p.place_state </> "tls"
noncePath p = p.place_run </> "root-attempt"

credentialPath :: Place -> Text -> FilePath
credentialPath p client = clientsDir p </> Text.unpack client <> ".json"

shareFile :: Text -> FilePath
shareFile holder = Text.unpack holder <> ".share.gpg"

rootTokenFile :: FilePath
rootTokenFile = "root-token.gpg"

-------------------------------------------------------------------------------

{- | OpenBao's own configuration. No secret is in it. The audit log is
declared here, so that there is no request that comes before it.
-}
serverConfig :: Bao -> Value
serverConfig b =
    Aeson.object
        [ "ui" .= False
        , "api_addr" .= addressOf b
        , "cluster_addr" .= ("https://127.0.0.1:8201" :: Text)
        , "listener" .= [Aeson.object ["tcp" .= Aeson.object ["address" .= ("0.0.0.0:8200" :: Text), "tls_cert_file" .= ("/openbao/tls/cert.pem" :: Text), "tls_key_file" .= ("/openbao/tls/key.pem" :: Text)]]]
        , "storage" .= Aeson.object ["raft" .= Aeson.object ["path" .= ("/openbao/file" :: Text), "node_id" .= ("openbao" :: Text)]]
        , "audit" .= [Aeson.object ["file" .= Aeson.object ["salmon" .= Aeson.object ["description" .= ("every request, its secrets as keyed digests" :: Text), "options" .= Aeson.object ["file_path" .= ("/openbao/logs/audit.log" :: Text)]]]]]
        ]

addressOf :: Bao -> Text
addressOf b = "https://" <> b.bao_listen <> ":" <> tshow b.bao_port

-- | The client that is always there.
keeper :: Text
keeper = "keeper"

-- | The policies by client, 'keeper' first.
allClients :: Bao -> [(Text, Text)]
allClients b = (keeper, policyText keeper keeping) : [(c.client_name, policyOf c) | c <- b.bao_clients]
  where
    keeping = [("sys/storage/raft/snapshot", ["read"]), ("sys/generate-root-token/*", ["create", "delete", "read", "update"])]

policyOf :: Client -> Text
policyOf c = policyText c.client_name ([(at p, ["read"]) | p <- c.client_reads] <> [(at p, ["create", "patch", "update"]) | p <- c.client_writes])
  where
    at p = secretsMount <> "/data/" <> p

-- | One rule per path: of two for the same one, OpenBao would keep one.
policyText :: Text -> [(Text, [Text])] -> Text
policyText name rules =
    Text.unlines $
        policyMark
            : [ "path \"" <> path <> "\" { capabilities = [" <> Text.intercalate ", " ["\"" <> c <> "\"" | (c : _) <- group (sort allowed)] <> "] }"
              | (path, allowed) <- Map.toList (Map.fromListWith (<>) (rules <> itself))
              ]
  where
    itself = [("sys/policies/acl/" <> roleName name, ["read"]), ("auth/approle/role/" <> roleName name, ["read"]), ("auth/token/revoke-self", ["update"])]

-- | By which a policy is known as one of salmon's.
policyMark :: Text
policyMark = "# written by salmon (SreBox.OpenBao); edits are overwritten"

roleName :: Text -> Text
roleName client = "salmon-" <> client

-- | The AppRole of a client.
roleOf :: Text -> Value
roleOf client =
    Aeson.object
        [ "token_policies" .= [roleName client]
        , "token_no_default_policy" .= True
        , "token_ttl" .= tokenSeconds
        , "token_max_ttl" .= tokenSeconds
        , "bind_secret_id" .= True
        ]

{- | The container: no capability, a read-only root, its memory never swapped
(a limit equal to the limit with swap), and OpenBao's own port on
'bao_listen' only.
-}
containerOf :: Place -> Bao -> Quadlet.Container
containerOf p b =
    (Quadlet.hardened (Quadlet.container (Podman.ContainerName b.bao_name) b.bao_image))
        { Quadlet.containerScope = p.place_scope
        , Quadlet.containerUnitDir = p.place_units
        , Quadlet.containerDescription = "OpenBao, a secret store (salmon)"
        , Quadlet.containerExec = ["server"]
        , Quadlet.containerPorts = [Podman.PortMapping (b.bao_listen <> ":" <> tshow b.bao_port) "8200" Podman.TCPPort]
        , Quadlet.containerVolumes =
            [ Podman.VolumeMount (configPath p) "/openbao/config/salmon.json" Podman.ReadOnly
            , Podman.VolumeMount (tlsDir p) "/openbao/tls" Podman.ReadOnly
            ]
        , Quadlet.containerBinds = [kept (p.place_state </> "store") "/openbao/file", kept (takeDirectory (auditPath p)) "/openbao/logs"]
        , Quadlet.containerKeepId = if system then Nothing else Just (Quadlet.keepIdAs baoUid baoGid)
        , Quadlet.containerStartTimeout = Just 300
        , Quadlet.containerWantedBy = Just (if system then "multi-user.target" else "default.target")
        , Quadlet.containerWatched = [configPath p, tlsDir p </> "cert.pem"]
        , Quadlet.containerPodmanArgs = ["--memory=1g", "--memory-swap=1g"]
        }
  where
    system = p.place_scope == Systemd.System
    kept host guest = (Quadlet.bind host guest){Quadlet.bindCreate = Just (Quadlet.HostDir (if system then Just (tshow baoUid <> ":" <> tshow baoGid) else Nothing) (Just "0700"))}

-- | The account the image runs OpenBao as.
baoUid, baoGid :: Int
baoUid = 100
baoGid = 1000

-------------------------------------------------------------------------------

newtype Report = RunSystemd Systemd.Report
    deriving (Show)

-- | The server, open and set up, on this machine, as root.
baoOp :: Reporter Report -> Bao -> Op
baoOp r b = baoOpAt r (systemPlace b.bao_name) b

-- | A declaration 'baoProblems' objects to is one node that says why.
baoOpAt :: Reporter Report -> Place -> Bao -> Op
baoOpAt r p b = case baoProblems b of
    [] ->
        packagesKept $ foldr1
            inject
            [ configured p b
            , setupTokenGiven p b
            , Readiness.waitUntil (Readiness.untilIO (b.bao_name <> " open") "OpenBao does its work" active 60)
            , unsealed p b
            , initialised p b
            , described p b
            , Readiness.waitUntil (Readiness.untilIO (b.bao_name <> " answers") ("OpenBao answers at " <> addressOf b) answers 60)
            , Quadlet.quadletContainer (contramap RunSystemd r) ignoreTrack (Track (const before)) (containerOf p b)
            ]
    ps ->
        op "openbao-refused" nodeps $ \x ->
            x
                { help = "refuses an invalid declaration of OpenBao"
                , notes = ps
                , ref = mkRef "openbao-refused" b.bao_name
                , up = failing (Text.intercalate "; " ps)
                }
  where
    answers = either (const False) (const True) <$> (onServer p b sealOf)
    active = either (const False) (const True) <$> onServer p b (\s -> ask s Nothing GET "sys/health" Nothing)
    before = op "openbao-files" (deps ([configFile, certificate p b, keptDir 0o700 (clientsDir p)] <> packages)) $ \x -> x{help = "all that OpenBao starts from", ref = mkRef "openbao-files" b.bao_name}
    packages = if p.place_scope == Systemd.System then [justInstall Debian.podman, justInstall Debian.openssl] else []
    configFile = amendNode (\x -> x{notes = x.notes <> ["another one restarts OpenBao, which is then sealed"]}) (FS.filecontentsWith (FS.Ownership Nothing Nothing (Just 0o644)) (FS.FileContents (configPath p) (serverConfig b))){predecessors = deps [keptDir 0o755 p.place_config]}

-- | One that stays after @run down@, with what is in it.
keptDir :: Int -> FilePath -> Op
keptDir mode path =
    amendNode (\x -> x{down = pure (), notes = x.notes <> ["kept by run down"]}) $
        FS.dirWith (FS.Ownership Nothing Nothing (Just (fromIntegral mode))) (FS.Directory path)

failing :: Text -> IO a
failing = throwIO . userError . Text.unpack

needed :: Text -> Either Trouble a -> IO a
needed what = either (\why -> failing (what <> ": " <> explain why)) pure

-- | With the certificate this machine made for it, not one a file says.
onServer :: Place -> Bao -> (Session -> IO (Either Trouble a)) -> IO (Either Trouble a)
onServer p b act = do
    here <- serverHere p b
    either (pure . Left) act =<< connect here

serverHere :: Place -> Bao -> IO Server
serverHere p b = Server (addressOf b) . Text.decodeUtf8Lenient <$> ByteString.readFile (tlsDir p </> "cert.pem")

{- | A certificate of the server's own, for its address, which its clients
trust and no other. The key stays in a directory only root enters.
-}
certificate :: Place -> Bao -> Op
certificate p b =
    op "openbao-certificate" (deps [keptDir 0o700 p.place_state]) $ \x ->
        x
            { help = "a certificate for OpenBao at " <> b.bao_listen
            , notes = ["self-made, for ten years; another one restarts OpenBao, which is then sealed", "kept by run down"]
            , ref = mkRef "openbao-certificate" (tlsDir p)
            , check = do
                there <- and <$> mapM doesFileExist [key, cert]
                if not there
                    then pure (Failure "there is none")
                    else do
                        -- one question each: asked both, openssl answers one
                        (_, address, _) <- asked ["-checkip", Text.unpack b.bao_listen]
                        (lasting, _, _) <- asked ["-checkend", show (30 * 86400 :: Int)]
                        pure (if lasting == ExitSuccess && " does match" `ByteString.isInfixOf` address then Success else Failure "the one there is for another address, or ends soon")
            , up = do
                createDirectoryIfMissing True (tlsDir p)
                setFileMode (tlsDir p) 0o700
                (code, _, _) <-
                    readCreateProcessWithExitCode
                        (proc "openssl" ["req", "-x509", "-newkey", "ec", "-pkeyopt", "ec_paramgen_curve:prime256v1", "-nodes", "-days", "3650", "-subj", "/CN=" <> Text.unpack b.bao_name, "-addext", "subjectAltName=IP:" <> Text.unpack b.bao_listen, "-keyout", new key, "-out", new cert])
                        ""
                unless (code == ExitSuccess) $ failing "openssl made no certificate"
                setFileMode (new key) 0o400
                when (p.place_scope == Systemd.System) $
                    forM_ [tlsDir p, new key, new cert] $ \f -> setOwnerAndGroup f (fromIntegral baoUid) (fromIntegral baoGid)
                renameFile (new key) key
                renameFile (new cert) cert
            }
  where
    asked what = readCreateProcessWithExitCode (proc "openssl" (["x509", "-in", cert, "-noout"] <> what)) ""
    key = tlsDir p </> "key.pem"
    cert = tlsDir p </> "cert.pem"
    new = (<> ".new")

{- | Where the server is and who root tokens are for, for the commands of a
person and for the clients. Their credentials say it too, and follow.
-}
described :: Place -> Bao -> Op
described p b =
    op "openbao-described" nodeps $ \x ->
        x
            { help = "writes where OpenBao is to " <> Text.pack (serverPath p)
            , notes = ["root tokens are for " <> b.bao_root_holder, "the credentials say where it is, and are made to say the same"]
            , ref = mkRef "openbao-described" (serverPath p)
            , check = do
                here <- wanted
                same <- (== Right here) <$> readDescription p
                stale <- behind here.described_server
                pure (if same && null stale then Success else Failure "not said, or said otherwise")
            , up = do
                here <- wanted
                stale <- behind here.described_server
                forM_ stale $ \(path, c) -> writeOwn 0o600 path (credentialBytes c{credential_server = here.described_server})
                writeOwn 0o644 (serverPath p) (encoded here)
            , down = removeIfThere (serverPath p)
            }
  where
    wanted = do
        here <- serverHere p b
        pure (Description here (head' [k | h <- b.bao_holders, h.holder_name == b.bao_root_holder, Just k <- [h.holder_key]]))
    head' = Text.concat . take 1
    behind here = do
        files <- credentialFiles p
        got <- forM files $ \f -> fmap ((,) f) <$> readCredential f
        pure [(f, c) | Right (f, c) <- got, c.credential_server /= here]

data Description = Description
    { described_server :: Server
    , described_root_key :: Text
    }
    deriving (Eq, Show)

instance ToJSON Description where toJSON d = Aeson.object ["server" .= d.described_server, "root_key" .= d.described_root_key]
instance FromJSON Description where parseJSON = Aeson.withObject "description" $ \o -> Description <$> o .: "server" <*> o .: "root_key"

readDescription :: Place -> IO (Either Text Description)
readDescription p = do
    there <- doesFileExist (serverPath p)
    if there then maybe (Left (path <> " cannot be used")) Right . Aeson.decodeStrict <$> ByteString.readFile (serverPath p) else pure (Left ("there is no " <> path <> ": run up first"))
  where
    path = Text.pack (serverPath p)

credentialFiles :: Place -> IO [FilePath]
credentialFiles p = do
    there <- doesDirectoryExist (clientsDir p)
    if there then map (clientsDir p </>) . sort . filter (".json" `isSuffixOf`) <$> listDirectory (clientsDir p) else pure []

-------------------------------------------------------------------------------

{- | The store's keys are made, once. The files are tried before the request:
its answer is given a single time.
-}
initialised :: Place -> Bao -> Op
initialised p b =
    op "openbao-initialised" nodeps $ \x ->
        x
            { help = "initialises OpenBao, unless it has been"
            , notes =
                [ tshow b.bao_threshold <> " of these open the store: " <> Text.intercalate ", " (map (.holder_name) b.bao_holders)
                , "each share, and the root token for " <> b.bao_root_holder <> ", is encrypted by OpenBao to its holder's public key"
                , "never twice: a machine with " <> Text.pack (recordPath p) <> " and an empty store is refused"
                , "holders declared later get no share: the shares are those of the first time"
                ]
            , ref = mkRef "openbao-initialised" p.place_state
            , check = do
                seal <- onServer p b sealOf
                pure $ case seal of
                    Right s | s.seal_initialised -> Success
                    Right _ -> Failure "it is not initialised"
                    Left why -> Failure (explain why)
            , up = do
                seal <- needed "asking whether OpenBao is initialised" =<< onServer p b sealOf
                unless seal.seal_initialised $ do
                    before <- filterM doesPathExist [recordPath p, handoverDir p, credentialPath p keeper]
                    unless (null before) $
                        failing
                            ( "OpenBao's store is empty, and this machine initialised one before ("
                                <> Text.intercalate ", " (map Text.pack before)
                                <> "). Nothing is initialised again: put the data back at "
                                <> Text.pack (p.place_state </> "store")
                                <> ", or move those files away to begin with an empty store and restore a backup into it"
                            )
                    initialise
            }
  where
    fresh = handoverDir p <> ".new"
    names = [shareFile h.holder_name | h <- b.bao_holders]
    keyOf name = Text.concat [k | h <- b.bao_holders, h.holder_name == name, Just k <- [h.holder_key]]
    initialise = do
        removePathForcibly fresh
        createDirectory fresh
        setFileMode fresh ownerModes
        -- room for the answer, on this disk, before there is one
        forM_ (rootTokenFile : names) $ \f -> writeOwn 0o600 (fresh </> f) (ByteString.replicate 8192 0)
        got <-
            onServer p b $ \s ->
                ask s Nothing POST "sys/init" . Just $
                    Aeson.object
                        [ "secret_shares" .= length b.bao_holders
                        , "secret_threshold" .= b.bao_threshold
                        , "pgp_keys" .= [keyOf h.holder_name | h <- b.bao_holders]
                        , "root_token_pgp_key" .= keyOf b.bao_root_holder
                        ]
        answer <- needed "initialising OpenBao" got
        case (at ["keys_base64"] answer, at ["root_token"] answer) of
            (Just (Array shares), Just root) | Just sealedShares <- mapM encryptedPart (foldr (:) [] shares), Just sealedRoot <- encryptedPart root, length sealedShares == length names -> do
                forM_ (zip (rootTokenFile : names) (sealedRoot : sealedShares)) $ \(f, bytes) -> writeOwn 0o600 (fresh </> f) bytes
                renameDirectory fresh (handoverDir p)
                writeOwn 0o644 (recordPath p) (encoded (Aeson.object ["holders" .= map (.holder_name) b.bao_holders, "threshold" .= b.bao_threshold, "root_holder" .= b.bao_root_holder]))
            _ -> failing ("OpenBao initialised itself and did not answer with encrypted shares. They are not kept: the store is empty and cannot be opened, so remove " <> Text.pack (p.place_state </> "store") <> " and run this again")

-- | An OpenPGP message, as OpenBao writes one: anything else is not kept.
encryptedPart :: Value -> Maybe ByteString
encryptedPart v = case v of
    String t | Right raw <- Base64.decode (Text.encodeUtf8 t), ByteString.length raw > 100, ByteString.head raw >= 0x80 -> Just raw
    _ -> Nothing

at :: [Text] -> Value -> Maybe Value
at path v = foldl (\x k -> case x of Just (Object o) -> KeyMap.lookup (Key.fromText k) o; _ -> Nothing) (Just v) path

{- | A person's part, asked for as a question that has nothing to fill in: the
shares go to OpenBao and to no file.
-}
unsealed :: Place -> Bao -> Op
unsealed p b =
    questionOp
        Question
            { questionName = b.bao_name <> "-unseal"
            , questionTitle = "open OpenBao's store: " <> tshow b.bao_threshold <> " of its holders give their shares"
            , questionSteps =
                [ step ("once: each holder takes their file from " <> Text.pack (handoverDir p) <> " on the server (" <> Text.intercalate ", " [Text.pack (shareFile h.holder_name) | h <- b.bao_holders] <> "); it is encrypted to them")
                , step ("each of " <> tshow b.bao_threshold <> " holders, on a machine of their own: gpg --decrypt NAME.share.gpg | ssh SERVER sudo salmon-openbao unseal --name " <> b.bao_name)
                ]
            , questionAbout = []
            , questionFields = []
            , questionProbe = Just $ do
                seal <- onServer p b sealOf
                pure $ case seal of
                    Right s | s.seal_initialised && not s.seal_sealed -> Success
                    Right s -> Failure ("OpenBao is sealed, " <> tshow s.seal_given <> " of " <> tshow s.seal_needed <> " shares given")
                    Left why -> Failure (explain why)
            , questionUndo = []
            , questionDir = p.place_config </> "questions"
            }

setupTokenGiven :: Place -> Bao -> Op
setupTokenGiven p b =
    questionOp
        Question
            { questionName = b.bao_name <> "-setup-token"
            , questionTitle = "OpenBao's clients changed: a root token to set them up with, used once and revoked"
            , questionSteps =
                [ step ("if there is no " <> Text.pack (handoverDir p </> rootTokenFile) <> " on the server, the holders make one: sudo salmon-openbao new-root-token --name " <> b.bao_name <> ", then each of " <> tshow b.bao_threshold <> " holders gpg --decrypt NAME.share.gpg | ssh SERVER sudo salmon-openbao root-share --name " <> b.bao_name)
                , step (b.bao_root_holder <> ", with a copy of that file: gpg --decrypt " <> Text.pack rootTokenFile <> " | ssh SERVER sudo salmon-openbao setup-token --name " <> b.bao_name)
                ]
            , questionAbout = []
            , questionFields = []
            , questionProbe = Just $ do
                given <- doesFileExist (setupTokenPath p)
                if given then pure Success else standing p b
            , questionUndo = []
            , questionDir = p.place_config </> "questions"
            }

-------------------------------------------------------------------------------

{- | The secrets' engine, the clients with their policies, and their
credentials. The check asks as each client, which can read its own policy and
role, so it needs no other right; nothing but a change needs the token.
-}
configured :: Place -> Bao -> Op
configured p b =
    op "openbao-clients" nodeps $ \x ->
        x
            { help = "sets up OpenBao's clients: " <> Text.intercalate ", " (map fst (allClients b))
            , notes =
                [c.client_name <> " reads " <> listed c.client_reads <> ", writes " <> listed c.client_writes | c <- b.bao_clients]
                    <> [ "keeper copies the encrypted store and begins the making of a root token"
                       , "credentials in " <> Text.pack (clientsDir p) <> ", kept by run down"
                       , "a client no longer declared loses its access"
                       ]
            , ref = mkRef "openbao-clients" (clientsDir p)
            , -- a root token given for nothing is used up all the same
              check = do
                given <- doesFileExist (setupTokenPath p)
                if given then pure (Failure "a root token was given, and has to be used and revoked") else standing p b
            , up = do
                stands <- standing p b
                there <- doesFileExist (setupTokenPath p)
                unless (stands == Success && not there) $ do
                    given <- token <$> (ByteString.readFile (setupTokenPath p) `onException` failing "there is no setup token")
                    case given of
                        Nothing -> removeFile (setupTokenPath p) >> failing "the setup token is not one"
                        Just t -> do
                            server <- serverHere p b
                            s <- needed "connecting to OpenBao" =<< connect server
                            setUp p b server s t
            }
  where
    listed [] = "nothing"
    listed ps = Text.intercalate ", " ps

standing :: Place -> Bao -> IO CheckResult
standing p b = do
    files <- credentialFiles p
    let extra = [Text.pack (dropExtension f) | path <- files, let f = drop (length (clientsDir p) + 1) path, Text.pack (dropExtension f) `notElem` map fst (allClients b)]
    if not (null extra)
        then pure (Failure ("no longer declared: " <> Text.intercalate ", " extra))
        else firstFailure [standingClient name policy | (name, policy) <- allClients b]
  where
    firstFailure [] = pure Success
    firstFailure (x : xs) = x >>= \got -> if got == Success then firstFailure xs else pure got
    standingClient name policy = do
        got <- readCredential (credentialPath p name)
        case got of
            Left _ -> pure (Failure (name <> " has no credential"))
            Right c -> do
                found <- withLogin c $ \s t -> do
                    itsPolicy <- ask s (Just t) GET ("sys/policies/acl/" <> roleName name) Nothing
                    itsRole <- ask s (Just t) GET ("auth/approle/role/" <> roleName name) Nothing
                    pure ((,) <$> itsPolicy <*> itsRole)
                pure $ case found of
                    Left why -> Failure (name <> ": " <> explain why)
                    Right (itsPolicy, itsRole)
                        | at ["data", "policy"] itsPolicy /= Just (String policy) -> Failure (name <> " may do something else than declared")
                        | not (covers (roleOf name) (at ["data"] itsRole)) -> Failure (name <> " has another role than declared")
                        | otherwise -> Success

-- | The answer says all of this, whatever else it says.
covers :: Value -> Maybe Value -> Bool
covers (Object want) (Just (Object got)) = and [KeyMap.lookup k got == Just v | (k, v) <- KeyMap.toList want]
covers _ _ = False

setUp :: Place -> Bao -> Server -> Session -> Token -> IO ()
setUp p b server s t = do
    known <- whenUnsealed s (ask s (Just t) GET "auth/token/lookup-self" Nothing)
    case known of
        Left (Refused 403) -> do
            removeFile (setupTokenPath p)
            -- revoked by a run that ended before it removed the file
            stands <- standing p b
            unless (stands == Success) $ failing "OpenBao does not know the setup token: it is removed, give another"
        _ -> needed "looking the setup token up" known >> setUpWith p b server s t

setUpWith :: Place -> Bao -> Server -> Session -> Token -> IO ()
setUpWith p b server s t = do
    mounts <- needed "listing the engines" =<< asked GET "sys/mounts" Nothing
    case at ["data", secretsMount <> "/"] mounts of
        Nothing -> must "enabling the secrets' engine" POST ("sys/mounts/" <> secretsMount) (Just (Aeson.object ["type" .= ("kv" :: Text), "options" .= Aeson.object ["version" .= ("2" :: Text)]]))
        Just m | at ["type"] m == Just "kv" && at ["options", "version"] m == Just "2" -> pure ()
        Just _ -> failing (secretsMount <> "/ is there and is not a key-value engine of version 2: it is left alone")
    logins <- needed "listing the ways to log in" =<< asked GET "sys/auth" Nothing
    case at ["data", "approle/"] logins of
        Nothing -> must "enabling AppRole" POST "sys/auth/approle" (Just (Aeson.object ["type" .= ("approle" :: Text)]))
        Just m | at ["type"] m == Just "approle" -> pure ()
        Just _ -> failing "auth/approle/ is there and is something else: it is left alone"

    forM_ (allClients b) $ \(name, policy) -> do
        must ("writing the policy of " <> name) POST ("sys/policies/acl/" <> roleName name) (Just (Aeson.object ["policy" .= policy]))
        must ("writing the role of " <> name) POST (roleAt name) (Just (roleOf name))
        works <- readCredential (credentialPath p name) >>= either (const (pure False)) (\c -> either (const False) (const True) <$> withLogin c (\_ _ -> pure (Right ())))
        unless works (issue name)

    roles <- keysOf =<< asked LIST "auth/approle/role" Nothing
    files <- credentialFiles p
    forM_ [r | role <- roles, Just r <- [Text.stripPrefix "salmon-" role], r `notElem` map fst (allClients b)] $ \name -> do
        policy <- asked GET ("sys/policies/acl/" <> roleName name) Nothing
        -- somebody else's role can have such a name
        when (either (const False) ours policy) $ do
            must ("removing the role of " <> name) DELETE (roleAt name) Nothing
            must ("removing the policy of " <> name) DELETE ("sys/policies/acl/" <> roleName name) Nothing
    forM_ files $ \f -> unless (f `elem` map (credentialPath p . fst) (allClients b)) (removeFile f)

    stands <- standing p b
    unless (stands == Success) $ failing ("OpenBao took everything and it is not as declared: " <> tshow stands)
    must "revoking the setup token" POST "auth/token/revoke-self" Nothing
    removeIfThere (handoverDir p </> rootTokenFile)
    removeIfThere (setupTokenPath p)
  where
    asked = ask s (Just t)
    must what method path body = void (needed what =<< asked method path body)
    roleAt name = "auth/approle/role/" <> roleName name
    ours v = case at ["data", "policy"] v of
        Just (String text) -> policyMark `Text.isPrefixOf` text
        _ -> False
    keysOf got = case got of
        Left (Refused 404) -> pure []
        _ -> do
            v <- needed "listing" got
            pure $ case at ["data", "keys"] v of
                Just (Array ks) -> [k | String k <- foldr (:) [] ks]
                _ -> []
    -- one credential per client: those before stop working
    issue name = do
        before <- keysOf =<< asked LIST (roleAt name <> "/secret-id") Nothing
        forM_ before $ \accessor -> must ("retiring a credential of " <> name) POST (roleAt name <> "/secret-id-accessor/destroy") (Just (Aeson.object ["secret_id_accessor" .= accessor]))
        role <- needed "reading a role's id" =<< asked GET (roleAt name <> "/role-id") Nothing
        secret <- needed "making a credential" =<< asked POST (roleAt name <> "/secret-id") (Just (Aeson.object []))
        case (at ["data", "role_id"] role, at ["data", "secret_id"] secret) of
            (Just (String r), Just (String x)) -> writeOwn 0o600 (credentialPath p name) (credentialBytes (Credential server r x))
            _ -> failing ("OpenBao made no credential for " <> name)

-------------------------------------------------------------------------------
-- What a person does. Each gives a line to show, without a secret in it.

person :: Place -> (Description -> Session -> IO (Either Trouble a)) -> IO (Either Text a)
person p act = do
    got <- readDescription p
    case got of
        Left why -> pure (Left why)
        Right d -> either (Left . explain) Right <$> (either (pure . Left) (act d) =<< connect d.described_server)

oneWord :: Text -> ByteString -> (Text -> IO (Either Text a)) -> IO (Either Text a)
oneWord what given act = maybe (pure (Left ("this is not " <> what))) (act . Text.decodeUtf8Lenient . tokenBytes) (token given)

-- | One holder's share, decrypted.
giveShare :: Place -> ByteString -> IO (Either Text Text)
giveShare p given = oneWord "a share" given $ \share -> person p $ \_ s -> do
    before <- sealOf s
    case before of
        Right x | x.seal_initialised && not x.seal_sealed -> pure (Right "OpenBao is open already")
        Right x | not x.seal_initialised -> pure (Left (Invalid "OpenBao is not initialised"))
        Left why -> pure (Left why)
        Right _ -> do
            got <- ask s Nothing POST "sys/unseal" (Just (Aeson.object ["key" .= share]))
            pure $ case Aeson.fromJSON <$> got of
                Right (Aeson.Success (x :: Seal))
                    | x.seal_sealed -> Right (tshow x.seal_given <> " of " <> tshow x.seal_needed <> " shares given")
                    | otherwise -> Right "OpenBao is open"
                Right _ -> Left Unreadable
                Left (Refused code) | code `elem` [400, 500] -> Left (Invalid "the shares given do not open this store: all of them have to be given again")
                Left why -> Left why

-- | The root token, decrypted, for the next @run up@. It waits in memory.
giveSetupToken :: Place -> ByteString -> IO (Either Text Text)
giveSetupToken p given = oneWord "a token" given $ \word -> do
    known <- person p $ \_ s -> whenUnsealed s (ask s (token (Text.encodeUtf8 word)) GET "auth/token/lookup-self" Nothing)
    case known of
        Left why -> pure (Left why)
        Right _ -> do
            runDirectory p
            writeOwn 0o600 (setupTokenPath p) (Text.encodeUtf8 word)
            pure (Right "taken: run up sets the clients up with it, revokes it and removes it")

runDirectory :: Place -> IO ()
runDirectory p = do
    createDirectoryIfMissing True p.place_run
    setFileMode p.place_run 0o700

asKeeper :: Place -> (Session -> Token -> IO (Either Trouble a)) -> IO (Either Text a)
asKeeper p act = either (pure . Left) (fmap (either (Left . explain) Right) . flip withLogin act) =<< readCredential (credentialPath p keeper)

{- | Begins the making of a root token, for the holder the declaration names.
One that was begun and not finished is dropped.
-}
startRootToken :: Place -> IO (Either Text Text)
startRootToken p = do
    described_ <- readDescription p
    case described_ of
        Left why -> pure (Left why)
        Right d -> do
            got <- asKeeper p $ \s t -> do
                _ <- ask s (Just t) DELETE "sys/generate-root-token/attempt" Nothing
                ask s (Just t) POST "sys/generate-root-token/attempt" (Just (Aeson.object ["pgp_key" .= d.described_root_key]))
            case got of
                Left why -> pure (Left why)
                Right v | Just (String nonce) <- at ["data", "nonce"] v, Just (Number n) <- at ["data", "required"] v -> do
                    runDirectory p
                    writeOwn 0o600 (noncePath p) (Text.encodeUtf8 nonce)
                    pure (Right ("begun: " <> tshow (round n :: Int) <> " holders give their share to root-share"))
                Right _ -> pure (Left (explain Unreadable))

{- | One holder's share for it. The last one gives the token, encrypted, in
'handoverDir'. It counts for the attempt begun on this machine and for no other.
-}
giveRootShare :: Place -> ByteString -> IO (Either Text Text)
giveRootShare p given = oneWord "a share" given $ \share -> do
    begun <- doesFileExist (noncePath p)
    if not begun
        then pure (Left "no root token is being made: new-root-token begins")
        else do
            nonce <- Text.decodeUtf8Lenient <$> ByteString.readFile (noncePath p)
            got <- asKeeper p $ \s t -> ask s (Just t) POST "sys/generate-root-token/update" (Just (Aeson.object ["key" .= share, "nonce" .= nonce]))
            case got of
                Left why -> pure (Left (why <> "; if a share was wrong, new-root-token begins again"))
                Right v -> case (at ["data", "complete"] v, at ["data", "encoded_token"] v >>= encryptedPart) of
                    (Just (Bool True), Just bytes) -> do
                        createDirectoryIfMissing True (handoverDir p)
                        setFileMode (handoverDir p) 0o700
                        writeOwn 0o600 (handoverDir p </> rootTokenFile) bytes
                        removeFile (noncePath p)
                        pure (Right ("made, encrypted to its holder: " <> Text.pack (handoverDir p </> rootTokenFile)))
                    (Just (Bool False), _) | Just (Number n) <- at ["data", "progress"] v -> pure (Right (tshow (round n :: Int) <> " shares given, not enough yet"))
                    _ -> pure (Left (explain Unreadable))

-- | Writes one field of a secret as a client. A line end after the value is not part of it.
putValue :: FilePath -> Text -> Text -> ByteString -> IO (Either Text Text)
putValue credential path name given = case Text.decodeUtf8' (fst (C8.spanEnd (`elem` ("\r\n" :: String)) given)) of
    Left _ -> pure (Left "the value is not text")
    Right "" -> pure (Left "the value is empty")
    Right value -> either (pure . Left) (\c -> either (Left . explain) (const (Right ("written: " <> path))) <$> writeValue c path name value) =<< readCredential credential

{- | A copy of the store in a new directory: the snapshot, which only the
holders' shares open, and the keeper's credential, without which there would
be no root token to be had after a restore.
-}
takeBackup :: Place -> FilePath -> IO (Either Text Text)
takeBackup p dir = do
    there <- doesPathExist dir
    if there
        then pure (Left (Text.pack dir <> " is there already"))
        else do
            got <- asKeeper p $ \s t -> askBytes s (Just t) GET "sys/storage/raft/snapshot" Nothing
            case got of
                Left why -> pure (Left why)
                Right bytes | "\x1f\x8b" `LByteString.isPrefixOf` bytes -> do
                    createDirectory dir
                    setFileMode dir 0o700
                    flip onException (removePathForcibly dir) $ do
                        writeOwn 0o600 (dir </> "store.snap") (LByteString.toStrict bytes)
                        writeOwn 0o600 (dir </> "keeper.json") =<< ByteString.readFile (credentialPath p keeper)
                    pure (Right ("copied to " <> Text.pack dir))
                Right _ -> pure (Left (explain Unreadable))

{- | Puts a backup into a server that was just initialised and opened, with its
setup token given and nothing set up. Refused when anything is in the store.
Afterwards the shares of the store that was backed up open it, not those of
this initialisation.
-}
restoreBackup :: Place -> FilePath -> IO (Either Text Text)
restoreBackup p dir = do
    missing <- filterM (fmap not . doesFileExist) [dir </> "store.snap", dir </> "keeper.json", setupTokenPath p]
    clients <- credentialFiles p
    kept <- if null missing then readCredential (dir </> "keeper.json") else pure (Left ("there is no " <> Text.intercalate ", " (map Text.pack missing)))
    case kept of
        Left why -> pure (Left why)
        Right _ | not (null clients) -> pure (Left "this server has clients: nothing is restored over it")
        Right c -> do
            t <- token <$> ByteString.readFile (setupTokenPath p)
            snapshot <- ByteString.readFile (dir </> "store.snap")
            got <- person p $ \d s -> whenUnsealed s $ do
                mounts <- ask s t GET "sys/mounts" Nothing
                logins <- ask s t GET "sys/auth" Nothing
                case (,) <$> mounts <*> logins of
                    Left why -> pure (Left why)
                    Right (m, l)
                        | only ["cubbyhole/", "identity/", "sys/"] m && only ["token/"] l -> fmap (const d) <$> askBytes s t POST "sys/storage/raft/snapshot-force" (Just snapshot)
                        | otherwise -> pure (Left (Invalid "the store has something in it: nothing is restored over it"))
            case got of
                Left why -> pure (Left why)
                Right d -> do
                    createDirectoryIfMissing True (clientsDir p)
                    writeOwn 0o600 (credentialPath p keeper) (credentialBytes c{credential_server = d.described_server})
                    unused <- doesDirectoryExist (handoverDir p)
                    when unused $ do
                        removePathForcibly (handoverDir p <> ".unused")
                        renameDirectory (handoverDir p) (handoverDir p <> ".unused")
                    removeIfThere (setupTokenPath p)
                    -- some seconds after its answer: a share given before would be lost
                    sealed <- waitSealed p (120 :: Int)
                    pure $
                        if sealed
                            then Right "restored: OpenBao is sealed, and the shares of the store that was backed up open it"
                            else Left "OpenBao took the backup and is not sealed after a minute: restart its service, then the shares of the store that was backed up open it"
  where
    waitSealed _ 0 = pure False
    waitSealed place n = do
        seal <- person place (const sealOf)
        case seal of
            Right x | x.seal_sealed -> pure True
            _ -> threadDelay 500000 >> waitSealed place (n - 1)
    only names v = case at ["data"] v of
        Just (Object o) -> all (`elem` (names :: [Text])) (map Key.toText (KeyMap.keys o))
        _ -> False

-------------------------------------------------------------------------------

encoded :: (ToJSON a) => a -> ByteString
encoded = LByteString.toStrict . Aeson.encode

{- | Replaces a file whole, created with its mode, and on the disk when this
returns: some of what goes through here cannot be asked for again.
-}
writeOwn :: Int -> FilePath -> ByteString -> IO ()
writeOwn mode path bytes = do
    removeIfThere new
    flip onException (removeIfThere new) $ do
        bracket (openFd new WriteOnly defaultFileFlags{creat = Just (fromIntegral mode), exclusive = True, cloexec = True}) closeFd $ \fd -> do
            h <- fdToHandle =<< dup fd
            hSetBinaryMode h True
            ByteString.hPut h bytes
            hFlush h
            hClose h
            fileSynchronise fd
        setFileMode new (fromIntegral mode)
        renameFile new path
    bracket (openFd (takeDirectory path) ReadOnly defaultFileFlags{cloexec = True}) closeFd fileSynchronise
  where
    new = path <> ".new"

removeIfThere :: FilePath -> IO ()
removeIfThere path = do
    there <- doesFileExist path
    when there (removeFile path)
