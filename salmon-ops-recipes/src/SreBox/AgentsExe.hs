{-# LANGUAGE DeriveGeneric #-}

{- | @agents-exe serve@ (<https://github.com/lucasdicioccio/agents-exe>) as a
service of the machine this runs on, for a proxy in front of it that signs
visitors in. Run as root there; 'agentsOp' is the node. "SreBox.PublicSites"
puts it behind the shared sign-in, and its @salmon-sites config agents@ does
both from another machine.

What is made, for the name @agents-exe@ ('agents_name'):

* a system account of that name, whose only directory is
  @\/var\/lib\/agents-exe@ (the sessions, kept by @run down@);
* @\/etc\/agents-exe@: one tramaj template per agent, the values they read
  ('paramsValue'), and the key file, which that account alone reads;
* the unit @agents-exe.service@, which runs a copy of the binary that was
  tried first;
* @agents-exe-front.socket@: the only way in ('frontSocket').

= Agents, endpoints, keys

An agent is a prompt, a model and the __name__ of an endpoint; an endpoint is
a URL and the __name__ of a key. They stay agents-exe templates: salmon writes
'templateOf' (or takes the declaration's own, 'agent_template') and passes the
values as one parameter per agent, @$ctx.SLUG@, in a file. Everybody who can
use the service can read those values (agents-exe shows them, and keeps them
with a session), so they never hold a key: 'agentsProblems' cannot see one in
a prompt, but nothing here puts one there.

'agent_compaction' names a second endpoint: agents-exe asks a helper agent for
the summary of a long conversation, and that helper has its own model, URL and
key. (The model's own @compact@ tool, which a template can turn on, writes
the summary itself, so on the agent's own endpoint.)

= Keys

'KeySource' is where a key comes from, and the one part to extend for another
place: 'sendKey' is what the machine that declares does about it, 'readKey'
how the machine that runs gets the bytes. 'FromFile' is a file sent over ssh;
'FromOpenBao' a secret of an OpenBao store ("SreBox.OpenBao"), which the
machine that runs asks for with the credential of its own; 'FromGoogle' a
secret of Google Secret Manager, which that machine asks for with @gcloud@, as
itself or with a credential file. They are read when a node runs, put
together into agents-exe's key file, and are in no note, argument, unit,
report or digest. agents-exe reads that file when it starts, so a key that
changes restarts the service (runs under way are stored as stopped, sessions
stay).

= The only way in

agents-exe is run without its own tokens, which would be a second sign-in.
Whoever reaches it can use it, so:

* it always listens on a loopback TCP port besides its unix socket. The unit
  loads a netfilter table that refuses every connection to that port
  ('guardTable') __before__ it starts agents-exe, and does not start without
  it;
* its unix socket is open to its own account only. systemd's
  @systemd-socket-proxyd@, run as that account, leads there from
  'frontSocket', which @root@ and the proxy's group can open;
* 'agentsOp' ends by asking: the front answers, the port refuses.

A program running as root, as the account itself or in the proxy's group gets
in without signing in.

= Hardening

The whole file system is read-only but for the state directory, other homes
are hidden and @\/tmp@ is private. What rootless podman needs is left alone on
purpose, because agents-exe can run a session's tools in containers: new
privileges (@newuidmap@ is setuid), namespaces, devices, @\/proc@,
@\/run\/user@ and the control groups, which are delegated to the unit.

= Sessions in containers

With 'agents_sessions', an agent that names an image ('agent_image') gets a
tool that runs scripts, each conversation in a container of its own. What the
account needs for it, and what a container can reach, is in
"SreBox.AgentsExe.Sessions". Without it nothing is rendered differently.
-}
module SreBox.AgentsExe (
    -- * Declaration
    Agents (..),
    Endpoint (..),
    Agent (..),
    Compaction (..),
    Key (..),
    Sessions (..),
    Image (..),
    agentsProblems,
    agentsHost,

    -- * Where keys come from
    KeySource (..),
    BaoSecret (..),
    GoogleSecret (..),
    sendKey,
    readerBindings,
    readersGranted,
    readKey,
    readKeyWith,
    keyFileBytes,
    keyFile,

    -- * Pure parts
    templateOf,
    summarizerOf,
    summarizerTemplate,
    paramsValue,
    guardTable,
    serveArguments,
    unitConfig,
    dropIn,
    frontSocketUnit,
    frontServiceUnit,

    -- * Paths
    configDir,
    stateDir,
    keysPath,
    binaryPath,
    dropInPath,
    serviceSocket,
    frontSocket,

    -- * The node
    Report (..),
    agentsOp,
    agentsOpFrom,
) where

import Control.Exception (IOException, finally, throwIO, try)
import Control.Monad (filterM, unless, void, when)
import Data.Aeson (FromJSON (..), ToJSON (..), (.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Aeson.Key
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.Aeson.Types as Aeson (Pair)
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Char8 as C8
import qualified Data.ByteString.Lazy as LByteString
import qualified Data.Char as Char
import Data.List (group, nub, sort)
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import GHC.Generics (Generic)
import System.Directory (createDirectoryIfMissing, doesFileExist, removePathForcibly, renameFile)
import System.Exit (ExitCode (..))
import System.FilePath (isAbsolute, takeDirectory, (</>))
import System.Posix.Files (removeLink, setFileMode)
import System.Process (proc)
import System.Process.ByteString (readCreateProcessWithExitCode)

import Salmon.Actions.UpDown (CheckResult (..))
import Salmon.Builtin.Extension
import qualified Salmon.Builtin.Nodes.Debian.OS as Debian
import Salmon.Builtin.Nodes.Binary (Binary, justInstall)
import Salmon.Builtin.Nodes.Debian.Package (Package (..), deb)
import qualified Salmon.Builtin.Nodes.Filesystem as FS
import Salmon.Builtin.Nodes.Gcp.Core (Project (..))
import qualified Salmon.Builtin.Nodes.Gcp.Iam as Iam
import qualified Salmon.Builtin.Nodes.Gcp.SecretManager as SecretManager
import qualified Salmon.Builtin.Nodes.Readiness as Readiness
import qualified Salmon.Builtin.Nodes.SecretDelivery as SecretDelivery
import qualified Salmon.Builtin.Nodes.Ssh as Ssh
import qualified Salmon.Builtin.Nodes.Systemd as Systemd
import qualified Salmon.Builtin.Nodes.User as User
import Salmon.Op.OpGraph (OpGraph (..), inject)
import Salmon.Op.Ref (mkRef)
import Salmon.Op.Track (Track (..))
import Salmon.Reporter
import SreBox.AgentsExe.Sessions (Account (..), Image (..), Sessions (..))
import qualified SreBox.AgentsExe.Sessions as Sessions
import qualified SreBox.OpenBao.Client as OpenBao

-------------------------------------------------------------------------------

data Agents
    = Agents
    { agents_name :: Text
    -- ^ the account, the units and the directories. It starts with @agents@,
    -- so that it is no account the machine has for something else.
    , agents_url :: Text
    -- ^ how visitors reach it, @https:\/\/NAME@: agents-exe answers a page of
    -- no other origin
    , agents_binary :: FilePath
    -- ^ an @agents-exe@ to install: a file on the machine that runs it
    , agents_port :: Int
    -- ^ the loopback port agents-exe insists on, which is then closed
    , agents_proxy_group :: Text
    -- ^ the group of the proxy that signs visitors in (nginx: @www-data@)
    , agents_endpoints :: [Endpoint]
    , agents_keys :: [Key]
    , agents_agents :: [Agent]
    , agents_sessions :: Maybe Sessions
    -- ^ containers for the agents with an 'agent_image'
    }
    deriving (Eq, Show, Generic)

-- | An LLM service.
data Endpoint
    = Endpoint
    { endpoint_name :: Text
    , endpoint_url :: Text
    -- ^ e.g. @https:\/\/llm.example.org\/v1@
    , endpoint_key :: Maybe Text
    -- ^ a 'key_id'; without one the service is asked without authentication
    , endpoint_flavor :: Maybe Text
    -- ^ agents-exe's name for the protocol; @OpenAIv1@ when not said
    }
    deriving (Eq, Show, Generic)

data Agent
    = Agent
    { agent_slug :: Text
    , agent_announce :: Text
    -- ^ one line for who picks an agent
    , agent_prompt :: [Text]
    , agent_endpoint :: Text
    -- ^ an 'endpoint_name'
    , agent_model :: Text
    , agent_compaction :: Maybe Compaction
    , agent_template :: Maybe Text
    -- ^ a tramaj template of your own instead of 'templateOf': its text. It
    -- reads the same values, and its agent has the same slug.
    , agent_template_file :: Maybe FilePath
    -- ^ the file 'agent_template' is read from where the declaration is made
    , agent_image :: Maybe Text
    -- ^ an 'image_name': each conversation runs its tool in a container of it.
    -- A template of your own finds it in @$ctx.SLUG.sandbox@, the tool in
    -- @$ctx.SLUG.tool@.
    }
    deriving (Eq, Show, Generic)

-- | Who summarizes a conversation that has grown long.
data Compaction
    = Compaction
    { compaction_endpoint :: Text
    -- ^ an 'endpoint_name': it may be another one than the agent's
    , compaction_model :: Text
    , compaction_at_bytes :: Int
    , compaction_instructions :: Maybe Text
    }
    deriving (Eq, Show, Generic)

data Key
    = Key
    { key_id :: Text
    , key_from :: KeySource
    }
    deriving (Eq, Show, Generic)

{- | Where a key comes from. A constructor says where, never what: a
declaration is not secret. Another place is one more constructor here and one
more case in 'sendKey', 'readKey' and 'sourceProblems'.
-}
data KeySource
    = -- | a file with the key and nothing else (a line break at the end is
      -- ignored). On the machine that declares; 'sendKey' puts it on the one
      -- that runs.
      FromFile FilePath
    | -- | a secret of an OpenBao store ("SreBox.OpenBao"), asked for by the
      -- machine that runs
      FromOpenBao BaoSecret
    | -- | a secret of Google Secret Manager, asked for by the machine that runs
      FromGoogle GoogleSecret
    deriving (Eq, Show)

{- | A field of a secret, and the client that reads it: a credential file __on
the machine that runs__, where "SreBox.OpenBao" made it or somebody put it.
-}
data BaoSecret
    = BaoSecret
    { secret_credential :: FilePath
    -- ^ e.g. @\/etc\/openbao\/clients\/agents-exe.json@
    , secret_path :: Text
    -- ^ e.g. @agents-exe\/main@
    , secret_field :: Text
    -- ^ @value@ when not said
    }
    deriving (Eq, Show, Generic)

-- | A secret whose whole content is the key, and who reads it. None of it is secret.
data GoogleSecret
    = GoogleSecret
    { google_project :: Text
    , google_secret :: Text
    , google_version :: Text
    -- ^ a number, or @latest@ (when not said): the version made last
    , google_credential :: Maybe FilePath
    -- ^ a credential file __on the machine that runs__, for one that is not
    -- Google's; without it the machine is asked for its own service account
    , google_reader :: Maybe Text
    -- ^ who that machine is for Google, @serviceAccount:EMAIL@ or
    -- @principal:\/\/iam.googleapis.com\/...@: the machine that declares lets it
    -- read this secret ('readersGranted'). Without it, somebody else has.
    }
    deriving (Eq, Show, Generic)

{- | @{"file": PATH}@, @{"openbao": {"credential": PATH, "path": PATH, "field": NAME}}@
or @{"google": {"project": ID, "secret": NAME, "version": VERSION, "credential": PATH, "reader": MEMBER}}@
-}
instance FromJSON KeySource where
    parseJSON = Aeson.withObject "key source" $ \o -> do
        file <- o Aeson..:? "file"
        secret <- o Aeson..:? "openbao"
        google <- o Aeson..:? "google"
        case (file, secret, google) of
            (Just path, Nothing, Nothing) | length o == 1 -> pure (FromFile path)
            (Nothing, Just at, Nothing) | length o == 1 -> pure (FromOpenBao at)
            (Nothing, Nothing, Just at) | length o == 1 -> pure (FromGoogle at)
            _ -> fail "a key comes from a \"file\", from \"openbao\" or from \"google\""

instance ToJSON KeySource where
    toJSON source = case source of
        FromFile path -> Aeson.object ["file" .= path]
        FromOpenBao at -> Aeson.object ["openbao" .= at]
        FromGoogle at -> Aeson.object ["google" .= at]

instance FromJSON BaoSecret where
    parseJSON = Aeson.withObject "openbao" $ \o -> Aeson.genericParseJSON (options 7) (Aeson.Object (o <> KeyMap.singleton "field" "value"))
instance ToJSON BaoSecret where toJSON = Aeson.genericToJSON (options 7)
instance FromJSON GoogleSecret where
    parseJSON = Aeson.withObject "google" $ \o -> Aeson.genericParseJSON (options 7) (Aeson.Object (o <> KeyMap.singleton "version" "latest"))
instance ToJSON GoogleSecret where toJSON = Aeson.genericToJSON (options 7)

instance FromJSON Agents where
    parseJSON = Aeson.withObject "agents" $ \o -> do
        a <- Aeson.genericParseJSON (options 7) (Aeson.Object (defaults <> o))
        pure (a :: Agents)
      where
        defaults =
            case Aeson.object ["name" .= ("agents-exe" :: Text), "port" .= (8377 :: Int), "proxy_group" .= ("www-data" :: Text)] of
                Aeson.Object d -> flip (<>) d mempty
                _ -> mempty
instance ToJSON Agents where toJSON = Aeson.genericToJSON (options 7)
instance FromJSON Endpoint where parseJSON = Aeson.genericParseJSON (options 9)
instance ToJSON Endpoint where toJSON = Aeson.genericToJSON (options 9)
instance FromJSON Agent where parseJSON = Aeson.genericParseJSON (options 6)
instance ToJSON Agent where toJSON = Aeson.genericToJSON (options 6)
instance FromJSON Compaction where parseJSON = Aeson.genericParseJSON (options 11)
instance ToJSON Compaction where toJSON = Aeson.genericToJSON (options 11)
instance FromJSON Key where parseJSON = Aeson.genericParseJSON (options 4)
instance ToJSON Key where toJSON = Aeson.genericToJSON (options 4)

options :: Int -> Aeson.Options
options n = Aeson.defaultOptions{Aeson.fieldLabelModifier = drop n, Aeson.rejectUnknownFields = True, Aeson.omitNothingFields = True}

-------------------------------------------------------------------------------

-- | What is wrong with a declaration; empty when it can be applied.
agentsProblems :: Agents -> [Text]
agentsProblems a =
    mconcat
        [ ["the name " <> quoted a.agents_name <> " is not \"agents\" and lowercase letters, digits or dashes, 24 at most" | not ("agents" `Text.isPrefixOf` a.agents_name && word 24 a.agents_name)]
        , ["the address " <> quoted a.agents_url <> " is not https:// and a lowercase name" | not (originOk a.agents_url)]
        , ["the binary's path " <> quoted (Text.pack a.agents_binary) <> " is not absolute" | not (isAbsolute a.agents_binary)]
        , -- above it, the kernel gives ports to outgoing connections, whose
          -- answers the guard would refuse
          ["the port " <> tshow a.agents_port <> " is not in 1024..32767" | a.agents_port < 1024 || a.agents_port > 32767]
        , ["the proxy's group " <> quoted a.agents_proxy_group <> " is not a group name" | not (account a.agents_proxy_group)]
        , ["there is no agent" | null a.agents_agents]
        , duplicates "endpoint" (map (.endpoint_name) a.agents_endpoints)
        , duplicates "key" (map (.key_id) a.agents_keys)
        , duplicates "agent" (concatMap slugs a.agents_agents)
        , concatMap endpointProblems a.agents_endpoints
        , concatMap agentProblems a.agents_agents
        , ["the key's name " <> quoted k.key_id <> " is not lowercase letters, digits or dashes" | k <- a.agents_keys, not (word 60 k.key_id)]
        , concat [sourceProblems k.key_id k.key_from | k <- a.agents_keys]
        , maybe [] Sessions.sessionsProblems a.agents_sessions
        ]
  where
    slugs :: Agent -> [Text]
    slugs g = g.agent_slug : [summarizerOf g | isJust g.agent_compaction]
    endpointProblems :: Endpoint -> [Text]
    endpointProblems e =
        ["the endpoint's name " <> quoted e.endpoint_name <> " is not lowercase letters, digits or dashes" | not (word 60 e.endpoint_name)]
            <> ["the endpoint " <> quoted e.endpoint_name <> " has no http:// or https:// address without a space" | not (urlOk e.endpoint_url)]
            -- agents-exe shows the address to everybody who uses it
            <> ["the endpoint " <> quoted e.endpoint_name <> " has a login or a query in its address, where a key would be shown: name a key instead" | Text.any (`elem` ("@?" :: String)) e.endpoint_url]
            <> ["the endpoint " <> quoted e.endpoint_name <> " needs the key " <> quoted k <> ", which is not declared" | Just k <- [e.endpoint_key], k `notElem` map (.key_id) a.agents_keys]
            <> ["the endpoint " <> quoted e.endpoint_name <> " sends its key " <> quoted k <> " over plain http" | Just k <- [e.endpoint_key], "http://" `Text.isPrefixOf` e.endpoint_url, not (loopback e.endpoint_url)]
            <> ["the endpoint " <> quoted e.endpoint_name <> " has the flavor " <> quoted f <> ", which is not one of " <> Text.intercalate ", " flavors | Just f <- [e.endpoint_flavor], f `notElem` flavors]
    agentProblems :: Agent -> [Text]
    agentProblems g =
        ["the agent's name " <> quoted g.agent_slug <> " is not lowercase letters, digits or dashes, starting with a letter" | not (word 40 g.agent_slug)]
            <> ["the agent " <> quoted g.agent_slug <> " is on the endpoint " <> quoted e <> ", which is not declared" | e <- g.agent_endpoint : [c.compaction_endpoint | Just c <- [g.agent_compaction]], e `notElem` map (.endpoint_name) a.agents_endpoints]
            <> ["the agent " <> quoted g.agent_slug <> " has no model" | any Text.null (g.agent_model : [c.compaction_model | Just c <- [g.agent_compaction]])]
            <> ["the agent " <> quoted g.agent_slug <> " would be summarized at " <> tshow n <> " bytes, which is not a size" | Just n <- [(.compaction_at_bytes) <$> g.agent_compaction], n < 1]
            <> ["the template file of " <> quoted g.agent_slug <> " was not read" | isJust g.agent_template_file, isNothing g.agent_template]
            <> ["the agent " <> quoted g.agent_slug <> " runs in the image " <> quoted i <> ", which is not declared in \"sessions\"" | Just i <- [g.agent_image], i `notElem` maybe [] (map (.image_name) . (.sessions_images)) a.agents_sessions]
    flavors = ["OpenAIv1", "MistralV1", "KimiV1", "ClaudeV1"]
    duplicates what xs = ["the " <> what <> " " <> quoted x <> " is declared twice" | (x : _ : _) <- group (sort xs)]
    quoted t = "\"" <> t <> "\""
    word n t = Text.length t <= n && (Char.isAsciiLower <$> firstOf t) == Just True && Text.all (\c -> Char.isAsciiLower c || Char.isDigit c || c == '-') t
    firstOf = fmap fst . Text.uncons
    account t = (Char.isAsciiLower <$> firstOf t) == Just True && Text.all (\c -> Char.isAsciiLower c || Char.isDigit c || c `elem` ("-_" :: String)) t
    originOk t = case Text.stripPrefix "https://" t of
        Just host -> not (Text.null host) && Text.all (\c -> Char.isAsciiLower c || Char.isDigit c || c `elem` (".-" :: String)) host
        Nothing -> False
    urlOk t = any (`Text.isPrefixOf` t) ["http://", "https://"] && not (Text.any (\c -> Char.isSpace c || Char.isControl c) t)
    loopback t = Text.takeWhile (`notElem` ("/:" :: String)) (Text.drop 7 t) `elem` ["127.0.0.1", "localhost"]

sourceProblems :: Text -> KeySource -> [Text]
sourceProblems name source = case source of
    FromFile path -> ["the file of the key \"" <> name <> "\" has no absolute path without a line break" | not (isAbsolute path) || any Char.isControl path]
    FromOpenBao at ->
        ["the credential of the key \"" <> name <> "\" has no absolute path without a line break" | not (isAbsolute at.secret_credential) || any Char.isControl at.secret_credential]
            <> ["the key \"" <> name <> "\": " <> why | why <- OpenBao.pathProblems at.secret_path]
            <> ["the key \"" <> name <> "\" names no field of its secret" | Text.null at.secret_field || Text.any Char.isControl at.secret_field]
    -- the names are words of a command line and of a resource's address
    FromGoogle at ->
        ["the key \"" <> name <> "\" has the project \"" <> at.google_project <> "\", which is not a project id" | not (named 30 Char.isAsciiLower (\c -> Char.isAsciiLower c || Char.isDigit c || c == '-') at.google_project)]
            <> ["the key \"" <> name <> "\" has the secret \"" <> at.google_secret <> "\", which is not the name of one: letters, digits, '-' and '_'" | not (named 255 (/= '-') wordly at.google_secret)]
            <> ["the key \"" <> name <> "\" has the version \"" <> at.google_version <> "\", which is neither a number nor a name like \"latest\"" | not (named 63 (/= '-') wordly at.google_version)]
            <> ["the credential of the key \"" <> name <> "\" has no absolute path without a line break" | Just path <- [at.google_credential], not (isAbsolute path) || any Char.isControl path]
            <> ["the reader of the key \"" <> name <> "\" is neither serviceAccount:EMAIL nor principal://iam.googleapis.com/..., one machine and nobody else" | Just who <- [at.google_reader], isNothing (principalOf who)]
  where
    named n begins inside t = Text.length t <= n && (begins . fst <$> Text.uncons t) == Just True && Text.all inside t
    wordly c = Char.isAscii c && (Char.isAlphaNum c || c `elem` ("-_" :: String))

-- | One identity. A group, a whole pool or everybody is refused: the access is the machine's.
principalOf :: Text -> Maybe Iam.Principal
principalOf who
    | Text.any (\c -> Char.isSpace c || Char.isControl c || c `elem` ("*\"'" :: String)) who = Nothing
    | Just email <- Text.stripPrefix "serviceAccount:" who, [user, domain] <- Text.splitOn "@" email, not (Text.null user || Text.null domain) = Just (Iam.ServiceAccount email)
    | Just subject <- Text.stripPrefix "principal://iam.googleapis.com/" who, not (Text.null subject) = Just (Iam.Federated who)
    | otherwise = Nothing

tshow :: (Show a) => a -> Text
tshow = Text.pack . show

-- | 'agents_url' without its scheme.
agentsHost :: Agents -> Text
agentsHost a = fromMaybe a.agents_url (Text.stripPrefix "https://" a.agents_url)

-------------------------------------------------------------------------------

{- | What to do about a key where the declaration is made, before anything
runs on the other machine: nodes, and the source as that machine has to read
it. A source the machine can ask by itself needs neither.
-}
sendKey :: Reporter SecretDelivery.Report -> Ssh.ClientOpts -> Ssh.Remote -> SecretDelivery.Elevation -> Agents -> Key -> ([Op], Key)
sendKey r opts remote elevation a k = case k.key_from of
    FromFile path ->
        let there = "/var/lib/salmon-agents" </> Text.unpack a.agents_name </> "keys" </> Text.unpack k.key_id
            placed = SecretDelivery.Placement there "root" "root" "0600"
         in ([SecretDelivery.uploadSecretFile opts r Debian.ssh (SecretDelivery.SecretUpload path remote placed elevation)], k{key_from = FromFile there})
    -- the machine that runs asks by itself
    FromOpenBao _ -> ([], k)
    FromGoogle _ -> ([], k)

{- | What the keys' readers ('google_reader') have to be allowed: to read each
one's own secret, that secret and nothing of the project.
-}
readerBindings :: Agents -> [Iam.IamBinding]
readerBindings a =
    nub
        [ Iam.IamBinding who "roles/secretmanager.secretAccessor" ("projects/" <> at.google_project <> "/secrets/" <> at.google_secret)
        | Key _ (FromGoogle at) <- a.agents_keys
        , Just who <- [principalOf =<< at.google_reader]
        ]

{- | 'readerBindings' as nodes, for the machine that declares and whoever is
signed in to @gcloud@ there; @run down@ takes them back. Never for the machine
that runs, which would have to be able to give itself access.
-}
readersGranted :: Reporter Iam.Report -> Track' (Binary "gcloud") -> Agents -> [Op]
readersGranted r gcloud a = map (Iam.iamBinding r gcloud) (readerBindings a)

{- | The key's bytes, on the machine that runs agents-exe. What is wrong is
said without what is in it.
-}
readKey :: KeySource -> IO (Either Text ByteString.ByteString)
readKey = readKeyWith "gcloud"

-- | 'readKey' with another program for @gcloud@.
readKeyWith :: FilePath -> KeySource -> IO (Either Text ByteString.ByteString)
readKeyWith gcloud source = case source of
    FromFile path -> do
        got <- try (ByteString.readFile path) :: IO (Either IOException ByteString.ByteString)
        pure $ case got of
            Left _ -> Left (Text.pack path <> " cannot be read")
            Right bytes -> either (Left . ((Text.pack path <> " ") <>)) Right (oneLine bytes)
    FromOpenBao s -> do
        credential <- OpenBao.readCredential s.secret_credential
        got <- either (pure . Left) (\c -> either (Left . ((s.secret_path <> ": ") <>) . OpenBao.explain) Right <$> OpenBao.readValue c s.secret_path s.secret_field) credential
        pure (got >>= either (Left . ((s.secret_path <> " ") <>)) Right . oneLine . Text.encodeUtf8)
    FromGoogle s -> do
        got <- SecretManager.accessSecretVersion gcloud (SecretManager.SecretAccess (Project s.google_project) s.google_secret s.google_version s.google_credential)
        let called = "the version " <> s.google_version <> " of the secret " <> s.google_secret
        pure (either (Left . ((called <> ": ") <>)) (either (Left . ((called <> " ") <>)) Right . oneLine) got)
  where
    oneLine bytes
        | ByteString.null trimmed = Left "is empty"
        | C8.any (\c -> Char.isSpace c || Char.isControl c || c > '~') trimmed = Left "is not one word of plain characters"
        | otherwise = Right trimmed
      where
        trimmed = fst (C8.spanEnd (`elem` ("\n\r" :: String)) bytes)

-- | agents-exe's key file.
keyFileBytes :: [(Text, ByteString.ByteString)] -> ByteString.ByteString
keyFileBytes keys =
    LByteString.toStrict . Aeson.encode $
        Aeson.object ["keys" .= [Aeson.object ["id" .= name, "value" .= Text.decodeUtf8Lenient value] | (name, value) <- keys]]

{- | The key file, written again when a key is another one. One key that cannot
be read, or is empty, fails the node before anything is written: the file stays
as it was, with every key. An 'IO' content leaves no digest in the notes.
-}
keyFile :: (KeySource -> IO (Either Text ByteString.ByteString)) -> FS.Ownership -> FilePath -> [Key] -> Op
keyFile reading ownership path keys =
    amended (\x -> x{notes = x.notes <> ["the keys " <> Text.intercalate ", " (map (.key_id) keys) | not (null keys)]}) $
        FS.filecontentsWith ownership (FS.FileContents path assembled)
  where
    assembled :: IO ByteString.ByteString
    assembled = keyFileBytes <$> mapM (\k -> either failing (pure . (,) k.key_id) =<< reading k.key_from) keys

-------------------------------------------------------------------------------

-- | The helper that summarizes for an agent.
summarizerOf :: Agent -> Text
summarizerOf g = g.agent_slug <> "-summarizer"

{- | An agent as a tramaj program. The values are all in @$ctx.SLUG@
('paramsValue'); the text here depends on the slug and on whether there is a
compaction and an image, on nothing else.
-}
templateOf :: Agent -> Text
templateOf g =
    Text.unlines $
        [ "-- written by salmon (SreBox.AgentsExe); edits are overwritten"
        , "@a=import(\"agents\", {}).vals"
        , "@v=$ctx." <> g.agent_slug
        , ""
        , "$a.agent({"
        , "  slug: \"" <> g.agent_slug <> "\","
        , "  announce: $v.announce,"
        , "  flavor: $v.flavor,"
        , "  modelUrl: $v.url,"
        , "  apiKeyId: $v.key,"
        , "  modelName: $v.model,"
        , "  systemPrompt: $v.prompt,"
        , "  builtinToolboxes: [],"
        , "  mcpServers: [],"
        ]
            <> [ line
               | isJust g.agent_compaction
               , line <-
                    [ "  extraAgents: [$a.helper({slug: \"" <> summarizerOf g <> "\", path: $v.summarizer})],"
                    , "  compaction: $v.compaction,"
                    ]
               ]
            <> [ line
               | isJust g.agent_image
               , line <-
                    [ "  bashToolboxes: [$a.tool({path: $v.tool})],"
                    , "  sessionSandbox: $v.sandbox,"
                    ]
               ]
            <> [ "  parameters: [{name: \"" <> g.agent_slug <> "\", description: \"what the declaration says of this agent\"}]"
               , "})"
               ]

-- | The agent that writes summaries for another: no tool, its own endpoint.
summarizerTemplate :: Agent -> Text
summarizerTemplate g =
    Text.unlines
        [ "-- written by salmon (SreBox.AgentsExe); edits are overwritten"
        , "@a=import(\"agents\", {}).vals"
        , "@v=$ctx." <> summarizerOf g
        , ""
        , "$a.agent({"
        , "  slug: \"" <> summarizerOf g <> "\","
        , "  announce: \"summarizes the conversations of " <> g.agent_slug <> "\","
        , "  flavor: $v.flavor,"
        , "  modelUrl: $v.url,"
        , "  apiKeyId: $v.key,"
        , "  modelName: $v.model,"
        , "  systemPrompt: [\"You summarize conversations so that they can go on from the summary alone.\"],"
        , "  builtinToolboxes: [],"
        , "  mcpServers: [],"
        , "  parameters: [{name: \"" <> summarizerOf g <> "\", description: \"what the declaration says of this agent\"}]"
        , "})"
        ]

{- | The file of @--params-file@: one object per agent. Shown by agents-exe to
whoever uses it.
-}
paramsValue :: Agents -> Aeson.Value
paramsValue a = paramsIn (configDir a) a

-- | With the helpers' templates under this directory.
paramsIn :: FilePath -> Agents -> Aeson.Value
paramsIn dir a = Aeson.object (concatMap ofAgent a.agents_agents)
  where
    ofAgent, own, summarized, contained :: Agent -> [Aeson.Pair]
    ofAgent g =
        (Aeson.Key.fromText g.agent_slug .= Aeson.object (own g <> summarized g <> contained g))
            : [Aeson.Key.fromText (summarizerOf g) .= Aeson.object (endpoint c.compaction_endpoint <> ["model" .= c.compaction_model]) | Just c <- [g.agent_compaction]]
    own g = endpoint g.agent_endpoint <> ["model" .= g.agent_model, "announce" .= g.agent_announce, "prompt" .= g.agent_prompt]
    summarized g =
        concat
            [ [ "summarizer" .= helperPath dir g
              , "compaction"
                    .= Aeson.object
                        ( ["trigger" .= Aeson.object ["contextBytes" .= c.compaction_at_bytes], "summarizer" .= summarizerOf g]
                            <> ["instructions" .= i | Just i <- [c.compaction_instructions]]
                        )
              ]
            | Just c <- [g.agent_compaction]
            ]
    contained g = concat [["sandbox" .= Sessions.sandboxValue s i, "tool" .= Sessions.toolPath a.agents_name] | Just s <- [a.agents_sessions], Just i <- [g.agent_image]]
    endpoint :: Text -> [Aeson.Pair]
    endpoint name =
        concat
            [ [ "url" .= e.endpoint_url
              , "flavor" .= fromMaybe "OpenAIv1" e.endpoint_flavor
              , -- agents-exe's way to say that there is none on purpose: it
                -- sends no authentication
                "key" .= fromMaybe "" e.endpoint_key
              ]
            | e <- take 1 [e | e <- a.agents_endpoints, e.endpoint_name == name]
            ]

-------------------------------------------------------------------------------

configDir, stateDir, keysPath, binaryPath, guardPath, dropInPath, sessionsDropInPath, runtimeDir, serviceSocket, frontSocket :: Agents -> FilePath
configDir a = "/etc" </> Text.unpack a.agents_name
stateDir a = "/var/lib" </> Text.unpack a.agents_name
keysPath a = configDir a </> "keys.json"
guardPath a = configDir a </> "guard.nft"
binaryPath a = "/usr/local/lib" </> Text.unpack a.agents_name </> "agents-exe"
dropInPath a = unitDir </> Text.unpack a.agents_name <> ".service.d" </> "salmon.conf"
-- read after the one above
sessionsDropInPath a = takeDirectory (dropInPath a) </> "sessions.conf"
runtimeDir a = "/run" </> Text.unpack a.agents_name
serviceSocket a = runtimeDir a </> "http.sock"
-- | Where the proxy connects.
frontSocket a = "/run" </> Text.unpack a.agents_name <> "-front.sock"

unitDir :: FilePath
unitDir = "/etc/systemd/system"

-- | Under 'configDir', or under where they are tried.
paramsPath :: FilePath -> FilePath
paramsPath dir = dir </> "params.json"

agentPath, helperPath :: FilePath -> Agent -> FilePath
agentPath dir g = dir </> "agents" </> Text.unpack g.agent_slug <> ".tramaj"
helperPath dir g = dir </> "helpers" </> Text.unpack (summarizerOf g) <> ".tramaj"

guardName :: Agents -> Text
guardName a = Text.replace "-" "_" a.agents_name <> "_guard"

{- | A netfilter table of its own that refuses every connection to the port,
from the machine itself too. It replaces itself, whatever was there. With
sessions it also has the rules on what the account may connect to.
-}
guardTable :: Agents -> Text
guardTable a =
    Text.unlines $
        [ "# written by salmon (SreBox.AgentsExe): agents-exe asks nobody who they are on this port"
        , "table inet " <> guardName a <> " {}"
        , "delete table inet " <> guardName a
        , "table inet " <> guardName a <> " {"
        , "    chain input {"
        , "        type filter hook input priority -10; policy accept;"
        , "        " <> guardRule a
        , "    }"
        ]
        <> maybe [] (Sessions.guardRules a.agents_name) a.agents_sessions
        <> ["}"]

guardRule :: Agents -> Text
guardRule a = "tcp dport " <> tshow a.agents_port <> " reject with tcp reset"

-- | What comes before the command: the files, by path only.
fileArguments :: FilePath -> Agents -> [Text]
fileArguments dir a =
    concat [["--agent-file", Text.pack (agentPath dir g)] | g <- a.agents_agents]
        <> ["--params-file", Text.pack (paramsPath dir)]

serveArguments :: Agents -> [Text]
serveArguments a =
    ["--api-keys", Text.pack (keysPath a)]
        <> fileArguments (configDir a) a
        <> ["serve", "--db", Text.pack (stateDir a </> "sessions.db"), "--socket", Text.pack (serviceSocket a)]
        <> ["--bind", "127.0.0.1", "--port", tshow a.agents_port, "--cors-origin", a.agents_url]
        <> maybe [] (Sessions.sessionArguments a.agents_name) a.agents_sessions

unitConfig :: Agents -> Systemd.Config
unitConfig a = Systemd.Config Systemd.System unitDir (a.agents_name <> ".service") unit service (Systemd.Install "multi-user.target")
  where
    (program, arguments) = maybe id (const Sessions.amongItsContainers) a.agents_sessions (binaryPath a, serveArguments a)
    unit = Systemd.Unit ("agents-exe behind " <> a.agents_url <> " (from Salmon)") "network-online.target"
    service = Systemd.Service Systemd.Simple a.agents_name a.agents_name "0077" (Systemd.Start program arguments) Systemd.OnFailure Systemd.Process (stateDir a) hardening
    hardening =
        Systemd.noHardening
            { Systemd.harden_protect_system = Just Systemd.ProtectStrict
            , Systemd.harden_private_tmp = True
            , Systemd.harden_read_write_paths = [stateDir a]
            }

{- | What the unit has beyond 'Systemd.Config': the guard before the program
(as root, whatever the unit's user), a private runtime directory, the home,
no home of anybody else (not @ProtectHome=@, which takes @\/run\/user@ away
too: rootless podman keeps its state of a run there), and time to store the
runs under way.
-}
dropIn :: Agents -> Text
dropIn a =
    Text.unlines
        [ "# written by salmon (SreBox.AgentsExe); edits are overwritten"
        , "[Service]"
        , "ExecStartPre=+/usr/sbin/nft -f " <> Text.pack (guardPath a)
        , "RuntimeDirectory=" <> a.agents_name
        , "RuntimeDirectoryMode=0700"
        , "Environment=HOME=" <> Text.pack (stateDir a)
        , "InaccessiblePaths=-/home -/root"
        , -- what agents-exe started ends with it
          "KillMode=mixed"
        , "TimeoutStopSec=30"
        , "Delegate=yes"
        ]

frontSocketUnit, frontServiceUnit :: Agents -> Text
frontSocketUnit a =
    Text.unlines
        [ "[Unit]"
        , "Description=the proxy's way to " <> a.agents_name <> " (salmon)"
        , ""
        , "[Socket]"
        , "ListenStream=" <> Text.pack (frontSocket a)
        , "SocketUser=root"
        , "SocketGroup=" <> a.agents_proxy_group
        , "SocketMode=0660"
        , ""
        , "[Install]"
        , "WantedBy=sockets.target"
        ]
frontServiceUnit a =
    Text.unlines
        [ "[Unit]"
        , "Description=the proxy's way to " <> a.agents_name <> " (salmon)"
        , ""
        , "[Service]"
        , "User=" <> a.agents_name
        , "ExecStart=/usr/lib/systemd/systemd-socket-proxyd --connections-max=1024 " <> Text.pack (serviceSocket a)
        , "NoNewPrivileges=yes"
        , "CapabilityBoundingSet="
        , "ProtectSystem=strict"
        , "ProtectHome=yes"
        , "PrivateTmp=yes"
        , "PrivateNetwork=yes"
        , "RestrictAddressFamilies=AF_UNIX"
        ]

-------------------------------------------------------------------------------

data Report
    = RunSystemd !Systemd.Report
    | RunUser !User.Report
    | RunDelivery !SecretDelivery.Report
    | RunSessions !Sessions.Report
    deriving (Show)

{- | Everything on this machine, as root. A declaration 'agentsProblems'
objects to is one node that says why.
-}
agentsOp :: Reporter Report -> Agents -> Op
agentsOp r a = agentsOpFrom (pure a.agents_binary) r a

-- | 'agentsOp' for a binary whose place is known when it runs only, instead of 'agents_binary'.
agentsOpFrom :: IO FilePath -> Reporter Report -> Agents -> Op
agentsOpFrom source r a = case agentsProblems a of
    [] -> case a.agents_sessions of
        Nothing -> online
        Just s -> online `inject` (endpointsAllowed a `inject` answering source r a) `inject` Sessions.trimmed (contramap RunSessions r) (accountReady r a) (accountOf a) s
    ps ->
        op "agents-refused" nodeps $ \x ->
            x
                { help = "refuses an invalid declaration of agents"
                , notes = ps
                , ref = mkRef "agents-refused" a.agents_name
                , up = failing (Text.intercalate "; " ps)
                }
  where
    online = onlyThere a `inject` answering source r a

{- | The guard refuses the account the private networks, so an LLM service on
one has to be named. Asked without its key, and only whether it can be
connected to: a service that is down is not this node's to say.
-}
endpointsAllowed :: Agents -> Op
endpointsAllowed a =
    op "agents-endpoints" nodeps $ \x ->
        x
            { help = "the guard lets " <> a.agents_name <> " connect to its endpoints"
            , ref = mkRef "agents-endpoints" a.agents_name
            , up = do
                refused <- filterM (\e -> (&&) <$> isRefused (asAccount a) e <*> (not <$> isRefused directly e)) a.agents_endpoints
                unless (null refused) $
                    failing
                        ( "agents-exe cannot connect to "
                            <> Text.intercalate ", " [e.endpoint_url | e <- refused]
                            <> ", which is on this machine or a private network: add its ADDRESS:PORT to \"reach\" in \"sessions\" (the sessions reach it too)"
                        )
            }
  where
    isRefused :: ([Text] -> IO (ExitCode, Text, Text)) -> Endpoint -> IO Bool
    isRefused run_ e = do
        (code, _, _) <- run_ ["/usr/bin/curl", "--silent", "--insecure", "--connect-timeout", "5", "--max-time", "8", "--output", "/dev/null", e.endpoint_url]
        pure (code == ExitFailure 7)
    directly (program : args) = quietly (Text.unpack program) args
    directly [] = pure (ExitSuccess, "", "")

failing :: Text -> IO a
failing = throwIO . userError . Text.unpack

-- | agents-exe answers the proxy.
answering :: IO FilePath -> Reporter Report -> Agents -> Op
answering source r a =
    Readiness.waitUntil (Readiness.untilIO ("agents " <> a.agents_name) ("agents-exe answers at " <> Text.pack (frontSocket a)) healthy 60)
        `inject` front a
        `inject` service source r a
  where
    healthy = do
        (code, _, _) <- quietly "/usr/bin/curl" ["--silent", "--fail", "--max-time", "4", "--output", "/dev/null", "--unix-socket", Text.pack (frontSocket a), "http://localhost/healthz"]
        pure (code == ExitSuccess)

{- | And nobody else: the port refuses, now that agents-exe listens on it. A
netfilter table that somebody flushed is put back here; the unit's own start
does it otherwise.
-}
onlyThere :: Agents -> Op
onlyThere a =
    op "agents-only-there" nodeps $ \x ->
        x
            { help = a.agents_name <> " answers at " <> Text.pack (frontSocket a) <> " and nowhere else"
            , ref = mkRef "agents-only-there" a.agents_name
            , check = (\open -> if open then Failure "the port takes connections" else Success) <$> reachable
            , up = do
                must "/usr/sbin/nft" ["-f", Text.pack (guardPath a)]
                open <- reachable
                when open $ failing ("port " <> tshow a.agents_port <> " takes connections without the sign-in")
            }
  where
    reachable = Readiness.runProbe (Readiness.ProbeTcp "127.0.0.1" a.agents_port)

-- | The socket the proxy opens, and who takes its connections to agents-exe.
front :: Agents -> Op
front a =
    op "agents-front" (deps [justInstall Debian.curl]) $ \x ->
        x
            { help = "the proxy's way to " <> a.agents_name <> ": " <> Text.pack (frontSocket a)
            , notes = ["open to root and the group " <> a.agents_proxy_group]
            , ref = mkRef "agents-front" a.agents_name
            , check = do
                written <- and <$> mapM (uncurry sameContents) files
                (code, _, _) <- quietly "systemctl" ["is-active", socketUnit]
                pure (if written && code == ExitSuccess then Success else Failure "the socket is not there")
            , up = do
                mapM_ (uncurry writeWhole) files
                must "systemctl" ["daemon-reload"]
                must "systemctl" ["enable", socketUnit]
                void (quietly "systemctl" ["stop", serviceUnit])
                must "systemctl" ["restart", socketUnit]
            , down = do
                there <- doesFileExist (unitDir </> Text.unpack socketUnit)
                when there $ must "systemctl" ["disable", "--now", socketUnit]
                void (quietly "systemctl" ["stop", serviceUnit])
                mapM_ (removeIfThere . fst) files
                removeIfThere (frontSocket a)
                must "systemctl" ["daemon-reload"]
            }
  where
    socketUnit = a.agents_name <> "-front.socket"
    serviceUnit = a.agents_name <> "-front.service"
    files = [(unitDir </> Text.unpack socketUnit, frontSocketUnit a), (unitDir </> Text.unpack serviceUnit, frontServiceUnit a)]

{- | The unit, restarted when anything it reads changed. The files are
compared by time, so no digest of the keys is written anywhere.
-}
service :: IO FilePath -> Reporter Report -> Agents -> Op
service source r a =
    Systemd.systemdServiceReading
        ([binaryPath a, paramsPath (configDir a), keysPath a, guardPath a, dropInPath a] <> contained [sessionsDropInPath a, Sessions.toolPath a.agents_name] <> map fst (agentFiles (configDir a) a))
        (contramap RunSystemd r)
        ignoreTrack
        (Track (const files))
        (unitConfig a)
  where
    -- under another directory first: templates agents-exe refuses change
    -- neither the running service nor what it starts from
    tried =
        op "agents-tried" (deps ([program, state, settings] <> contained [Sessions.tool a.agents_name])) $ \x ->
            x
                { help = "agents-exe reads the agents of " <> a.agents_name
                , notes = ["in " <> Text.pack trial <> ", which is removed again"]
                , ref = mkRef "agents-tried" a.agents_name
                , up = (`finally` removePathForcibly trial) $ do
                    removePathForcibly trial
                    mapM_ (\(path, text) -> groupFile path text) ((paramsPath trial, paramsText trial) : agentFiles trial a)
                    (code, out, err) <- asAccount a (Text.pack (binaryPath a) : fileArguments trial a <> ["check"])
                    -- it says what it could not load, and exits 0
                    let missing = [g.agent_slug | g <- a.agents_agents, not (any ((g.agent_slug <> ":") `Text.isPrefixOf`) (Text.lines out))]
                    unless (code == ExitSuccess && null missing && not ("AgentLoadingError" `Text.isInfixOf` out)) $
                        failing ("agents-exe does not take these agents" <> (if null missing then "" else ", it has no " <> Text.intercalate ", " missing) <> ": " <> Text.takeEnd 2000 (Text.strip (out <> err)))
                }
    trial = configDir a </> "trial"
    groupFile path text = do
        createDirectoryIfMissing True (takeDirectory path)
        must "chown" ["root:" <> a.agents_name, Text.pack trial, Text.pack (takeDirectory path)]
        setFileMode trial 0o750 >> setFileMode (takeDirectory path) 0o750
        ByteString.writeFile path (Text.encodeUtf8 text)
        must "chown" ["root:" <> a.agents_name, Text.pack path]
        setFileMode path 0o640
    paramsText dir = Text.decodeUtf8 (LByteString.toStrict (Aeson.encode (paramsIn dir a))) <> "\n"
    files =
        op "agents-files" (deps ([program, state, keys, guard, dropped, values] <> templates <> maybe [] forSessions a.agents_sessions)) $ \x ->
            x{ref = mkRef "agents-files" a.agents_name}

    contained xs = if isJust a.agents_sessions then xs else []
    -- the unit does not read the images: one built again restarts nothing
    forSessions s =
        [Sessions.tool a.agents_name, Sessions.accountUnitFile (accountReady r a) (accountOf a) (sessionsDropInPath a)]
            <> Sessions.images (contramap RunSessions r) (accountReady r a) (accountOf a) s

    user = accountNode r a
    group_ = FS.Ownership (Just "root") (Just a.agents_name)
    settings = (FS.dirWith (group_ (Just 0o750)) (FS.Directory (configDir a))) `inject` user
    below name = FS.dirWith (group_ (Just 0o750)) (FS.Directory (configDir a </> name)) `inject` settings

    state = stateNode r a

    settingsFile dir path text = (FS.filecontentsWith (group_ (Just 0o640)) (FS.FileContents path (text :: Text))){predecessors = deps [dir, tried]}
    values = settingsFile settings (paramsPath (configDir a)) (paramsText (configDir a))
    guard = amended unguarded (settingsFile settings (guardPath a) (guardTable a)) `inject` justInstall Debian.nft
    unguarded x = x{down = quietly "/usr/sbin/nft" ["delete", "table", "inet", guardName a] >> x.down}
    templates = [settingsFile (below (if helps then "helpers" else "agents")) path text | (path, text) <- agentFiles (configDir a) a, let helps = "/helpers/" `Text.isInfixOf` Text.pack path]

    dropped = FS.filecontents (FS.FileContents (dropInPath a) (dropIn a))

    keys =
        amended (\x -> x{help = "the key file of " <> a.agents_name}) $
            (keyFile readKey (FS.Ownership (Just a.agents_name) (Just a.agents_name) (Just 0o400)) (keysPath a) a.agents_keys){predecessors = deps [settings]}

    program = (installed source a `inject` state) `inject` runtime
    -- what a build of agents-exe is linked to, beyond a bare Ubuntu
    runtime = op "agents-libraries" (deps [deb (Package "libgmp10"), deb (Package "libpq5"), user]) $ \x -> x{ref = mkRef "agents-libraries" a.agents_name}

accountOf :: Agents -> Account
accountOf a = Account a.agents_name (stateDir a)

accountNode, stateNode :: Reporter Report -> Agents -> Op
accountNode r a = User.serviceUser (contramap RunUser r) Debian.useradd (User.User a.agents_name)
-- the sessions: not salmon's to remove
stateNode r a =
    amended (\x -> x{down = pure (), notes = x.notes <> ["kept by run down, with the sessions"]}) $
        FS.dirWith (FS.Ownership (Just a.agents_name) (Just a.agents_name) (Just 0o700)) (FS.Directory (stateDir a)) `inject` accountNode r a

accountReady :: Reporter Report -> Agents -> Op
accountReady r a = Sessions.accountReady (stateNode r a) (accountOf a)

amended :: (Extension -> Extension) -> Op -> Op
amended = amendNode

-- | The templates, by path.
agentFiles :: FilePath -> Agents -> [(FilePath, Text)]
agentFiles dir a =
    concat
        [ (agentPath dir g, fromMaybe (templateOf g) g.agent_template) : [(helperPath dir g, summarizerTemplate g) | isJust g.agent_compaction]
        | g <- a.agents_agents
        ]

{- | The binary's copy. It is asked for its help before it takes the place of
the one before: one built for another machine changes nothing.
-}
installed :: IO FilePath -> Agents -> Op
installed source a =
    op "agents-binary" nodeps $ \x ->
        x
            { help = "installs agents-exe at " <> Text.pack path
            , ref = mkRef "agents-binary" path
            , check = do
                same <- try (source >>= \from -> (==) <$> ByteString.readFile from <*> ByteString.readFile path) :: IO (Either IOException Bool)
                pure (if same == Right True then Success else Failure "not the binary to install")
            , up = do
                createDirectoryIfMissing True (takeDirectory path)
                removeIfThere new
                ByteString.writeFile new =<< ByteString.readFile =<< source
                setFileMode new 0o755
                -- as the account: whoever starts it gets a directory of its settings
                (code, _, err) <- asAccount a [Text.pack new, "--help"]
                unless (code == ExitSuccess) $ do
                    removeIfThere new
                    failing ("this agents-exe does not run here: " <> Text.takeEnd 500 err)
                renameFile new path
            , down = removeIfThere path
            }
  where
    path = binaryPath a
    new = path <> ".new"

-------------------------------------------------------------------------------

-- | Runs a command as the service's account, with its home.
asAccount :: Agents -> [Text] -> IO (ExitCode, Text, Text)
asAccount a command =
    quietly "runuser" (["-u", a.agents_name, "--", "env", "--chdir=" <> Text.pack (stateDir a), "HOME=" <> Text.pack (stateDir a)] <> command)

must :: FilePath -> [Text] -> IO ()
must program args = do
    (code, _, err) <- quietly program args
    unless (code == ExitSuccess) $ failing (Text.pack program <> " " <> Text.unwords args <> " failed: " <> Text.takeEnd 500 (Text.strip err))

quietly :: FilePath -> [Text] -> IO (ExitCode, Text, Text)
quietly program args = do
    (code, out, err) <- readCreateProcessWithExitCode (proc program (map Text.unpack args)) ""
    pure (code, Text.decodeUtf8Lenient out, Text.decodeUtf8Lenient err)

sameContents :: FilePath -> Text -> IO Bool
sameContents path contents =
    either (const False :: IOException -> Bool) (== Text.encodeUtf8 contents) <$> try (ByteString.readFile path)

writeWhole :: FilePath -> Text -> IO ()
writeWhole path contents = do
    ByteString.writeFile new (Text.encodeUtf8 contents)
    setFileMode new 0o644
    renameFile new path
  where
    new = path <> ".new"

removeIfThere :: FilePath -> IO ()
removeIfThere path = void (try (removeLink path) :: IO (Either IOException ()))
