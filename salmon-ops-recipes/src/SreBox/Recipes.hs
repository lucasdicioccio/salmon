{-# LANGUAGE LambdaCase #-}

{- | What a machine can be told to run __as data__: files, systemd services,
containers, and web names behind a sign-in. It is what a document of a
registry holds for a machine that follows it with @salmon-init-locally@ (card
@c96051bd@), so that somebody who writes no Haskell has something to publish.

> {"files":      [{"path": "/etc/hello.conf", "contents": "hi\n"}],
>  "services":   [{"name": "clock", "command": ["/usr/bin/python3", "-m", "http.server", "8081"]}],
>  "containers": [{"name": "wiki", "image": "docker.io/library/nginx:1.29", "ports": [{"host": 8080, "container": 80}]}],
>  "web":        {"certificate": "/etc/tls/c.pem", "certificate_key": "/etc/tls/k.pem",
>                 "sites": [{"name": "wiki.example.org", "port": 8080, "open": true}]}}

The person's guide is in @resources\/salmon-apps.md@. What holds it together:

* __One reading.__ 'FromJSON' does every check: a field nobody knows, a value
  that is wrong, two things of one name. The error has the path of the field.
  'problems' is the same reading, for a value built in Haskell. A machine
  that reads a document from a newer salmon says which field it does not
  know, rather than doing half of it.
* __A field that is left out renders nothing__, and 'ToJSON' leaves out what
  is at its default, so a field added later changes no running machine.
* __Secrets are paths__ to files somebody put on the machine ('given'). What
  is in the document is public: a value under a name like @DB_PASSWORD@ and a
  private key in a file are refused, without being quoted.
* __A name cannot reach what salmon did not make.__ Units and containers are
  called @salmon-app-NAME@. A file that was there before is neither
  overwritten nor removed ('claimedFile'). An nginx that serves something else
  is not taken over ('nginxFree').
* __Taken back__, a service's own directory, a container's volumes, accounts
  and packages stay; the rest goes.

Files come before the services and containers of the same declaration, all of
them: a program may read a file the declaration does not tie it to.
-}
module SreBox.Recipes (
    -- * The declaration
    Recipes (..),
    noRecipes,
    File (..),
    Service (..),
    Container (..),
    Port (..),
    Volume (..),
    Web (..),
    SignIn (..),
    Site (..),
    problems,
    clashes,

    -- * The nodes
    recipes,
    recipesUnder,
    recipesAfter,
    stateRoot,
    claimedFile,
    Report (..),

    -- * Pieces, for tests
    appName,
    serviceConfig,
    serviceDropIn,
    dropInPath,
    serviceReads,
    containerQuadlet,
    webEdge,
    webFront,
    signInImage,
    looksSecret,
) where

import Control.Concurrent (threadDelay)
import Control.Exception (IOException, throwIO, try)
import Control.Monad (unless, void, when)
import Data.Aeson (FromJSON (..), Object, ToJSON (..), Value, object, withObject, (.:), (.:?), (.=))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Aeson.Types (JSONPathElement (..), Pair, Parser, parseEither, (<?>))
import Data.Bits ((.&.))
import Data.Char (isAlphaNum, isAscii, isAsciiLower, isAsciiUpper, isControl, isDigit, isOctDigit, isSpace)
import Data.List (group, isPrefixOf, nub, sort)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, isNothing, maybeToList)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Text.IO as Text
import Numeric (readOct)
import System.Directory (createDirectoryIfMissing, doesFileExist, listDirectory, removeFile)
import System.FilePath (isAbsolute, splitDirectories, takeDirectory, (</>))
import System.IO.Error (isDoesNotExistError)
import System.Posix.Files (fileMode, fileOwner, getFileStatus, getSymbolicLinkStatus)
import System.Process (readProcessWithExitCode)
import System.Posix.User (getEffectiveUserID)

import Salmon.Actions.UpDown (CheckResult (..))
import Salmon.Builtin.Extension
import Salmon.Builtin.Nodes.Binary (justInstall)
import Salmon.Builtin.Nodes.Debian.Package (packagesKept)
import qualified Salmon.Builtin.Nodes.Debian.OS as Debian
import qualified Salmon.Builtin.Nodes.Filesystem as FS
import Salmon.Builtin.Nodes.Nginx (Upstream (..))
import qualified Salmon.Builtin.Nodes.Nginx.Edge as Edge
import qualified Salmon.Builtin.Nodes.Podman as Podman
import qualified Salmon.Builtin.Nodes.Podman.Quadlet as Quadlet
import qualified Salmon.Builtin.Nodes.Systemd as Systemd
import Salmon.Op.OpGraph (OpGraph (..), inject)
import Salmon.Op.Ref (mkRef)
import Salmon.Op.Track (Track (..))
import Salmon.Reporter

import qualified SreBox.SsoFront as Sso

-------------------------------------------------------------------------------

data Recipes = Recipes
    { recipe_files :: [File]
    , recipe_services :: [Service]
    , recipe_containers :: [Container]
    , recipe_web :: Maybe Web
    }
    deriving (Eq, Show)

noRecipes :: Recipes
noRecipes = Recipes [] [] [] Nothing

data File = File
    { file_path :: FilePath
    , file_contents :: Text
    , file_mode :: Text
    -- ^ octal; @0644@ when left out
    , file_owner :: Maybe Text
    , file_group :: Maybe Text
    }
    deriving (Eq, Show)

-- | A command that systemd keeps running.
data Service = Service
    { service_name :: Text
    , service_command :: [Text]
    -- ^ an absolute path and its arguments, given to the program as they are
    , service_user :: Maybe Text
    -- ^ an account of the machine. Without one the service gets an account
    -- that systemd makes for it, which can write to its own directory only
    -- (@\/var\/lib\/salmon-app-NAME@, where it starts).
    , service_directory :: Maybe FilePath
    , service_env :: Map Text Text
    , service_env_file :: Maybe FilePath
    , service_restart_on :: [FilePath]
    }
    deriving (Eq, Show)

data Container = Container
    { container_name :: Text
    , container_image :: Text
    , container_command :: [Text]
    , container_ports :: [Port]
    , container_env :: Map Text Text
    , container_env_file :: Maybe FilePath
    , container_volumes :: [Volume]
    , container_auth_file :: Maybe FilePath
    -- ^ the registry's login, as @podman login --authfile@ writes it
    , container_restart_on :: [FilePath]
    }
    deriving (Eq, Show)

-- | A TCP port, on the machine's loopback unless it is public.
data Port = Port
    { port_host :: Int
    , port_container :: Int
    , port_public :: Bool
    }
    deriving (Eq, Show)

data Volume = Volume
    { volume_host :: FilePath
    , volume_container :: FilePath
    , volume_read_only :: Bool
    }
    deriving (Eq, Show)

-- | nginx on 80 and 443, with one certificate for all the names.
data Web = Web
    { web_certificate :: FilePath
    , web_certificate_key :: FilePath
    , web_sign_in :: Maybe SignIn
    , web_sites :: [Site]
    }
    deriving (Eq, Show)

-- | One sign-in for the names under a domain ("SreBox.SsoFront").
data SignIn = SignIn
    { signin_name :: Text
    -- ^ its own full name, whose callback is registered with the provider
    , signin_domain :: Text
    , signin_provider :: Text
    -- ^ @github@ or @google@
    , signin_allow :: [Text]
    -- ^ GitHub logins, or Google addresses
    , signin_allow_file :: Maybe FilePath
    -- ^ instead, a file of the machine with one address per line
    , signin_client_id :: Text
    , signin_client_secret_file :: FilePath
    , signin_cookie_secret_file :: FilePath
    , signin_image :: Text
    , signin_port :: Int
    }
    deriving (Eq, Show)

-- | A full name, and the port of this machine that answers for it.
data Site = Site
    { site_name :: Text
    , site_port :: Int
    , site_open :: Bool
    -- ^ without the sign-in; said on purpose, always
    }
    deriving (Eq, Show)

-- | The oauth2-proxy that is run when none is named. Another one here is a
-- restart of the sign-in of every machine that names none.
signInImage :: Text
signInImage = "quay.io/oauth2-proxy/oauth2-proxy:v7.15.0"

defaultMode :: Text
defaultMode = "0644"

defaultSignInPort :: Int
defaultSignInPort = 4180

-------------------------------------------------------------------------------
-- reading

instance FromJSON Recipes where
    parseJSON v = do
        r <- strict "the recipes" ["files", "services", "containers", "web"] parts v
        case clashes [r] of
            [] -> pure r
            why -> fail (Text.unpack (Text.intercalate "; " why))
      where
        parts o = Recipes <$> many_ o "files" <*> many_ o "services" <*> many_ o "containers" <*> o .:? "web"

instance FromJSON File where
    parseJSON = strict "a file" ["path", "contents", "mode", "owner", "group"] $ \o ->
        File
            <$> field o "path" ourPath
            <*> field o "contents" contentsProblem
            <*> optional_ o "mode" defaultMode modeProblem
            <*> maybe_ o "owner" accountProblem
            <*> maybe_ o "group" accountProblem

instance FromJSON Service where
    parseJSON = strict "a service" ["name", "command", "user", "directory", "env", "env_file", "restart_on"] $ \o ->
        Service
            <$> field o "name" nameProblem
            <*> field o "command" commandProblem
            <*> maybe_ o "user" accountProblem
            <*> maybe_ o "directory" pathProblem
            <*> environment o
            <*> maybe_ o "env_file" pathProblem
            <*> paths o "restart_on"

instance FromJSON Container where
    parseJSON = strict "a container" ["name", "image", "command", "ports", "env", "env_file", "volumes", "auth_file", "restart_on"] $ \o ->
        Container
            <$> field o "name" nameProblem
            <*> field o "image" imageProblem
            <*> optional_ o "command" [] wordsProblem
            <*> many_ o "ports"
            <*> environment o
            <*> maybe_ o "env_file" pathProblem
            <*> many_ o "volumes"
            <*> maybe_ o "auth_file" pathProblem
            <*> paths o "restart_on"

instance FromJSON Port where
    parseJSON = strict "a port" ["host", "container", "public"] $ \o ->
        Port <$> field o "host" portProblem <*> field o "container" portProblem <*> optional_ o "public" False fine

instance FromJSON Volume where
    parseJSON = strict "a volume" ["host", "container", "read_only"] $ \o ->
        Volume <$> field o "host" pathProblem <*> field o "container" pathProblem <*> optional_ o "read_only" False fine

instance FromJSON Web where
    parseJSON v = do
        w <- strict "the web part" ["certificate", "certificate_key", "sign_in", "sites"] parts v
        case webProblems w of
            [] -> pure w
            why -> fail (Text.unpack (Text.intercalate "; " why))
      where
        parts o =
            Web
                <$> field o "certificate" pathProblem
                <*> field o "certificate_key" pathProblem
                <*> o .:? "sign_in"
                <*> many_ o "sites"

instance FromJSON SignIn where
    parseJSON = strict "the sign-in" ["name", "domain", "provider", "allow", "allow_file", "client_id", "client_secret_file", "cookie_secret_file", "image", "port"] $ \o ->
        SignIn
            <$> field o "name" hostProblem
            <*> field o "domain" hostProblem
            <*> field o "provider" (\p -> ["is github or google" | p `notElem` ["github", "google" :: Text]])
            <*> optional_ o "allow" [] wordsProblem
            <*> maybe_ o "allow_file" pathProblem
            <*> field o "client_id" (\t -> ["is empty, or has a space in it" | Text.null t || Text.any (\c -> isSpace c || isControl c) t])
            <*> field o "client_secret_file" pathProblem
            <*> field o "cookie_secret_file" pathProblem
            <*> optional_ o "image" signInImage imageProblem
            <*> optional_ o "port" defaultSignInPort portProblem

instance FromJSON Site where
    parseJSON = strict "a site" ["name", "port", "open"] $ \o ->
        Site <$> field o "name" hostProblem <*> field o "port" portProblem <*> optional_ o "open" False fine

instance ToJSON Recipes where
    toJSON r =
        object $
            some_ "files" r.recipe_files <> some_ "services" r.recipe_services <> some_ "containers" r.recipe_containers <> given_ "web" r.recipe_web

instance ToJSON File where
    toJSON f =
        object $
            ["path" .= f.file_path, "contents" .= f.file_contents]
                <> ["mode" .= f.file_mode | f.file_mode /= defaultMode]
                <> given_ "owner" f.file_owner
                <> given_ "group" f.file_group

instance ToJSON Service where
    toJSON s =
        object $
            ["name" .= s.service_name, "command" .= s.service_command]
                <> given_ "user" s.service_user
                <> given_ "directory" s.service_directory
                <> ["env" .= s.service_env | not (Map.null s.service_env)]
                <> given_ "env_file" s.service_env_file
                <> some_ "restart_on" s.service_restart_on

instance ToJSON Container where
    toJSON c =
        object $
            ["name" .= c.container_name, "image" .= c.container_image]
                <> some_ "command" c.container_command
                <> some_ "ports" c.container_ports
                <> ["env" .= c.container_env | not (Map.null c.container_env)]
                <> given_ "env_file" c.container_env_file
                <> some_ "volumes" c.container_volumes
                <> given_ "auth_file" c.container_auth_file
                <> some_ "restart_on" c.container_restart_on

instance ToJSON Port where
    toJSON p = object (["host" .= p.port_host, "container" .= p.port_container] <> ["public" .= True | p.port_public])

instance ToJSON Volume where
    toJSON v = object (["host" .= v.volume_host, "container" .= v.volume_container] <> ["read_only" .= True | v.volume_read_only])

instance ToJSON Web where
    toJSON w =
        object $
            ["certificate" .= w.web_certificate, "certificate_key" .= w.web_certificate_key]
                <> given_ "sign_in" w.web_sign_in
                <> some_ "sites" w.web_sites

instance ToJSON SignIn where
    toJSON s =
        object $
            [ "name" .= s.signin_name
            , "domain" .= s.signin_domain
            , "provider" .= s.signin_provider
            , "client_id" .= s.signin_client_id
            , "client_secret_file" .= s.signin_client_secret_file
            , "cookie_secret_file" .= s.signin_cookie_secret_file
            ]
                <> some_ "allow" s.signin_allow
                <> given_ "allow_file" s.signin_allow_file
                <> ["image" .= s.signin_image | s.signin_image /= signInImage]
                <> ["port" .= s.signin_port | s.signin_port /= defaultSignInPort]

instance ToJSON Site where
    toJSON s = object (["name" .= s.site_name, "port" .= s.site_port] <> ["open" .= True | s.site_open])

some_ :: (ToJSON a) => Key.Key -> [a] -> [Pair]
some_ k xs = [k .= xs | not (null xs)]

given_ :: (ToJSON a) => Key.Key -> Maybe a -> [Pair]
given_ k x = [k .= v | v <- maybeToList x]

-- | An object with these fields and no other.
strict :: String -> [Key.Key] -> (Object -> Parser a) -> Value -> Parser a
strict what known parts = withObject what $ \o -> case filter (`notElem` known) (KeyMap.keys o) of
    [] -> parts o
    (k : _) ->
        fail
            ( "there is no such field in "
                <> what
                <> ", which has "
                <> Text.unpack (Text.intercalate ", " (map Key.toText known))
                <> ". It is a mistake, or the document is for a newer salmon than this one"
            )
            <?> Key k

-- | What is wrong with a value, to be read after its name.
type Check a = a -> [Text]

fine :: Check a
fine = const []

checked :: Key.Key -> Check a -> a -> Parser a
checked k check_ a = case check_ a of
    [] -> pure a
    why -> fail (Text.unpack (Key.toText k <> " " <> Text.intercalate ", and " why)) <?> Key k

field :: (FromJSON a) => Object -> Key.Key -> Check a -> Parser a
field o k check_ = o .: k >>= checked k check_

maybe_ :: (FromJSON a) => Object -> Key.Key -> Check a -> Parser (Maybe a)
maybe_ o k check_ = o .:? k >>= traverse (checked k check_)

optional_ :: (FromJSON a) => Object -> Key.Key -> a -> Check a -> Parser a
optional_ o k def check_ = fromMaybe def <$> maybe_ o k check_

many_ :: (FromJSON a) => Object -> Key.Key -> Parser [a]
many_ o k = fromMaybe [] <$> o .:? k

paths :: Object -> Key.Key -> Parser [FilePath]
paths o k = optional_ o k [] (concatMap pathProblem)

environment :: Object -> Parser (Map Text Text)
environment o = do
    env <- fromMaybe Map.empty <$> o .:? "env"
    mapM_ one (Map.toList env)
    pure env
  where
    one (k, v) = case varProblem k <> valueProblem v of
        [] -> pure ()
        (why : _) -> fail (Text.unpack ("this variable " <> why)) <?> Key (Key.fromText k) <?> Key "env"
    varProblem k =
        ["is not called by letters, digits and _" | Text.null k || isDigit (Text.head k) || not (Text.all (\c -> isAscii c && (isAlphaNum c || c == '_')) k)]
            <> ["looks like a secret, and a document is public: put it in a file on the machine and name that file in env_file" | looksSecret k]
    valueProblem v = ["has a line break or a control character in its value" | Text.any isControl v]

-- | By its name: @DB_PASSWORD@, but not @DB_PASSWORD_FILE@.
looksSecret :: Text -> Bool
looksSecret name = case reverse (Text.splitOn "_" (Text.toUpper name)) of
    ("KEY" : before : _) -> before `elem` ["API", "SECRET", "PRIVATE", "ACCESS", "ENCRYPTION", "SIGNING"]
    (end : _) -> any (`Text.isSuffixOf` end) ["PASSWORD", "PASSWD", "SECRET", "TOKEN", "APIKEY", "PASSPHRASE", "CREDENTIALS"]
    [] -> False

nameProblem :: Check Text
nameProblem n =
    [ "is not 1 to 20 of a-z, 0-9 and -, starting with a letter and not ending with -"
    | Text.null n
        || Text.length n > 20
        || not (Text.all (\c -> isAsciiLower c || isDigit c || c == '-') n)
        || not (isAsciiLower (Text.head n))
        || Text.last n == '-'
    ]

pathProblem :: Check FilePath
pathProblem p =
    [ "is not an absolute path of letters, digits and /._@+-, without . or .. in it"
    | not (isAbsolute p)
        || not (all (\c -> isAscii c && (isAlphaNum c || c `elem` ("/._@+-" :: String))) p)
        || any (`elem` [".", ".."]) (splitDirectories p)
        || last p == '/'
    ]

-- | Where a document writes: not in what the follower itself stands on.
ourPath :: Check FilePath
ourPath p = case pathProblem p of
    [] -> ["is in " <> Text.pack d <> ", which is not a document's to write in" | d <- ["/proc", "/sys", "/dev", "/run/systemd", "/var/lib/salmon-follow", stateRoot], (d <> "/") `isPrefixOf` p]
    why -> why

modeProblem :: Check Text
modeProblem m = ["is not three or four octal digits, as in \"0644\"" | Text.length m `notElem` [3, 4] || not (Text.all isOctDigit m)]

accountProblem :: Check Text
accountProblem a =
    ["is not the name of an account" | Text.null a || Text.length a > 31 || not (Text.all (\c -> isAsciiLower c || isAsciiUpper c || isDigit c || c `elem` ("_-" :: String)) a) || isDigit (Text.head a) || Text.head a == '-']

contentsProblem :: Check Text
contentsProblem t = ["has a private key in it, and a document is public: put the file on the machine by other means" | "PRIVATE KEY-----" `Text.isInfixOf` t]

commandProblem :: Check [Text]
commandProblem = \case
    [] -> ["is empty"]
    ws@(program : _) -> ["starts with a program that " <> why | why <- pathProblem (Text.unpack program)] <> wordsProblem ws

-- | A lone @;@ would end the command in a unit file.
wordsProblem :: Check [Text]
wordsProblem ws =
    ["has an empty word in it" | any Text.null ws]
        <> ["has a line break or a control character in it" | any (Text.any isControl) ws]
        <> ["has a word that is only ;" | ";" `elem` ws]

imageProblem :: Check Text
imageProblem i =
    ["is not a whole image name, as in docker.io/library/nginx:1.29" | not (Text.all ok i) || not (registry (Text.breakOn "/" i))]
  where
    ok c = isAscii c && (isAlphaNum c || c `elem` ("/._-:@" :: String))
    registry (host, rest) = Text.length rest > 1 && (Text.any (`elem` (".:" :: String)) host || host == "localhost") && isAlphaNum (Text.head host)

portProblem :: Check Int
portProblem p = ["is not a port, 1 to 65535" | p < 1 || p > 65535]

hostProblem :: Check Text
hostProblem h =
    ["is not a full lowercase DNS name" | Text.length h > 253 || length labels < 2 || not (all label labels)]
  where
    labels = Text.splitOn "." h
    label l = not (Text.null l) && Text.length l <= 63 && Text.all (\c -> isAsciiLower c || isDigit c || c == '-') l && Text.head l /= '-' && Text.last l /= '-'

-- | What cannot be seen in one field of the web part.
webProblems :: Web -> [Text]
webProblems w = if null ours then Edge.validate (webEdge w) <> maybe [] Sso.frontProblems (webFront w) else ours
  where
    ours =
        concat
            [ ["the site " <> s.site_name <> " would be open to everybody: add a sign_in, or say \"open\": true for it" | isNothing w.web_sign_in, s <- closed]
            , concat [signInProblems s | s <- maybeToList w.web_sign_in]
            ]
    closed = [s | s <- w.web_sites, not s.site_open]
    signInProblems :: SignIn -> [Text]
    signInProblems s =
        concat
            [ ["the site " <> x.site_name <> " is behind the sign_in and not under its domain " <> s.signin_domain | x <- closed, not (("." <> s.signin_domain) `Text.isSuffixOf` x.site_name)]
            , ["the site " <> x.site_name <> " has the port of the sign_in, " <> tshow s.signin_port | x <- w.web_sites, x.site_port == s.signin_port]
            , ["the sign_in lets nobody in: name who may in allow, or a file of addresses in allow_file" | null s.signin_allow, isNothing s.signin_allow_file]
            , ["the sign_in has both allow and allow_file" | not (null s.signin_allow), isJust s.signin_allow_file]
            ]

{- | What two or more declarations for one machine cannot both have, or one
twice. A field's own mistakes are not seen here ('problems').
-}
clashes :: [Recipes] -> [Text]
clashes rs =
    concat
        [ ["there is more than one web part" | length webs > 1]
        , ["the file " <> Text.pack p <> " is there twice" | p <- twice [f.file_path | f <- files]]
        , ["the name " <> n <> " is there twice, among services and containers" | n <- twice names]
        , ["the port " <> tshow p <> " of the machine is there twice" | p <- twice (map port_host ports <> concat [80 : 443 : map signin_port (maybeToList w.web_sign_in) | w <- webs])]
        , [ "the port " <> tshow s.site_port <> " is public, so " <> s.site_name <> " could be reached around its sign_in"
          | w <- webs
          , s <- w.web_sites
          , not s.site_open
          , any (\p -> p.port_public && p.port_host == s.site_port) ports
          ]
        ]
  where
    files = concatMap recipe_files rs
    webs = concatMap (maybeToList . recipe_web) rs
    names = concat [map service_name r.recipe_services <> map container_name r.recipe_containers | r <- rs]
    ports = concat [c.container_ports | r <- rs, c <- r.recipe_containers]
    twice :: (Ord a) => [a] -> [a]
    twice xs = [x | (x : _ : _) <- group (sort xs)]

-- | Why this cannot be declared; empty when it can.
problems :: Recipes -> [Text]
problems r = case parseEither parseJSON (toJSON r) of
    Left why -> [Text.pack why]
    Right (_ :: Recipes) -> []

-------------------------------------------------------------------------------
-- the nodes

newtype Report = RunSystemd Systemd.Report
    deriving (Show)

-- | What salmon remembers of the files it wrote.
stateRoot :: FilePath
stateRoot = "/var/lib/salmon-recipes"

{- | The machine this runs on, as declared. It has to be root's.

A declaration with 'problems' is one node that says so and fails.
-}
recipes :: Reporter Report -> Recipes -> Op
recipes = recipesUnder stateRoot

-- | 'recipes', with another directory than 'stateRoot'.
recipesUnder :: FilePath -> Reporter Report -> Recipes -> Op
recipesUnder = recipesAfter []

{- | 'recipesUnder', for a recipe that brings a service or a container with what
it stands on: each starts after these nodes, which may write its 'service_env_file'.
-}
recipesAfter :: [Op] -> FilePath -> Reporter Report -> Recipes -> Op
recipesAfter first root r rs
    | why@(_ : _) <- problems rs =
        op "recipes-refused" nodeps $ \actions ->
            actions
                { help = "refuses recipes with a mistake in them"
                , notes = why
                , ref = mkRef "recipes-refused" why
                , up = throwIO (userError (Text.unpack (Text.intercalate "; " why)))
                }
    | otherwise =
        packagesKept $
            op "recipes" (deps (files <> map service rs.recipe_services <> map container rs.recipe_containers <> map (web rSystemd) (maybeToList rs.recipe_web))) $ \actions ->
                actions
                    { help = "runs what a document says"
                    , notes = labels
                    , ref = mkRef "recipes" labels
                    }
  where
    rSystemd = contramap RunSystemd r
    labels =
        ["file " <> Text.pack f.file_path | f <- rs.recipe_files]
            <> ["service " <> s.service_name | s <- rs.recipe_services]
            <> ["container " <> c.container_name | c <- rs.recipe_containers]
            <> ["site " <> s.site_name | w <- maybeToList rs.recipe_web, s <- w.web_sites]

    files = map (claimedFile root) rs.recipe_files

    service s =
        amendNode (\ext -> ext{notes = ext.notes <> ["restarted when " <> Text.pack p <> " changes" | p <- serviceReads rs s], up = ext.up >> staysUp s}) $
            Systemd.systemdServiceReading
                (dropInPath s : serviceReads rs s)
                rSystemd
                ignoreTrack
                (Track (const (before "service" s.service_name (dropIn : secrets s.service_env_file <> present s.service_restart_on))))
                (serviceConfig s)
      where
        dropIn = FS.filecontents (FS.FileContents (dropInPath s) (serviceDropIn s))

    container c =
        Quadlet.quadletContainer
            rSystemd
            ignoreTrack
            (Track (const (before "container" c.container_name (justInstall Debian.podman : secrets c.container_env_file <> secrets c.container_auth_file <> present c.container_restart_on))))
            (containerQuadlet rs c)

    before kind name more =
        op "recipe-ready" (deps (asRoot : forgotten name : files <> first <> more)) $ \actions ->
            actions{help = "all that the " <> kind <> " " <> name <> " starts from", ref = mkRef "recipe-ready" (kind :: Text, name)}

    secrets p = [foldl inject (given Secret x) first | x <- maybeToList p]
    -- one the declaration writes is there by then
    present ps = [given Plain p | p <- nub ps, p `notElem` map file_path rs.recipe_files]

{- | Going down after the unit of a name: a program that ends with an error when
it is stopped leaves its unit "failed" in systemd's list, with no file any more,
until the machine reboots.
-}
forgotten :: Text -> Op
forgotten name =
    op "recipe-unit-forgotten" nodeps $ \actions ->
        actions
            { help = "once " <> unit <> " is taken off, systemd forgets how it ended"
            , ref = mkRef "recipe-unit-forgotten" unit
            , -- systemd says no when it knows nothing of the unit
              down = void (readProcessWithExitCode "systemctl" ["reset-failed", Text.unpack unit] "")
            }
  where
    unit = appName name <> ".service"

{- | systemd calls a service started when its program was asked to run, so one
that is not there, or ends at once, would pass for started.
-}
staysUp :: Service -> IO ()
staysUp s = do
    threadDelay 3000000
    Systemd.checkService (serviceConfig s) >>= \case
        Success -> pure ()
        _ -> throwIO (userError (Text.unpack ("the service " <> s.service_name <> " does not stay up: see journalctl -u " <> unit)))
  where
    unit = appName s.service_name <> ".service"

-- | The unit and the container of a declared name.
appName :: Text -> Text
appName = ("salmon-app-" <>)

{- | The files a service is restarted for: those it was told to, its
environment, and those of the declaration that its command names.
-}
serviceReads :: Recipes -> Service -> [FilePath]
serviceReads rs s =
    nub (maybeToList s.service_env_file <> s.service_restart_on <> [f.file_path | f <- rs.recipe_files, Text.pack f.file_path `elem` s.service_command])

serviceConfig :: Service -> Systemd.Config
serviceConfig s =
    Systemd.Config Systemd.System "/etc/systemd/system" (appName s.service_name <> ".service") unit service (Systemd.Install "multi-user.target")
  where
    unit = Systemd.Unit ("the service " <> s.service_name <> " (from Salmon)") "network-online.target"
    account = fromMaybe (appName s.service_name) s.service_user
    service = Systemd.Service Systemd.Simple account account "0022" start Systemd.OnFailure Systemd.Process directory Systemd.noHardening
    directory = fromMaybe (if isJust s.service_user then "/" else "/var/lib" </> Text.unpack (appName s.service_name)) s.service_directory
    start = case s.service_command of
        [] -> Systemd.Start "/bin/false" []
        (program : args) -> Systemd.Start (Text.unpack program) (map literal args)
    -- what systemd substitutes inside quotes too; it is quoted when rendered
    literal = Text.replace "%" "%%" . Text.replace "$" "$$"

dropInPath :: Service -> FilePath
dropInPath s = "/etc/systemd/system" </> Text.unpack (appName s.service_name) <> ".service.d" </> "salmon.conf"

{- | What "Salmon.Builtin.Nodes.Systemd" has no field for. A stop ends every
process of the service, and not the first one only; @Group=@ is emptied, so
that an account has its own primary group.
-}
serviceDropIn :: Service -> Text
serviceDropIn s =
    Text.unlines $
        ["# written by salmon (SreBox.Recipes); edits are overwritten", "[Service]", "KillMode=control-group"]
            <> ( if isJust s.service_user
                    then ["Group="]
                    else ["DynamicUser=yes", "StateDirectory=" <> appName s.service_name]
               )
            <> ["Environment=" <> quoted (k <> "=" <> v) | (k, v) <- Map.toList s.service_env]
            <> ["EnvironmentFile=" <> Text.pack p | p <- maybeToList s.service_env_file]
  where
    quoted t = "\"" <> Text.replace "%" "%%" (Text.replace "\"" "\\\"" (Text.replace "\\" "\\\\" t)) <> "\""

{- | The volumes are directories of the machine, made when they are missing and
never removed, or files of the same declaration.
-}
containerQuadlet :: Recipes -> Container -> Quadlet.Container
containerQuadlet rs c =
    (Quadlet.container (Podman.ContainerName (appName c.container_name)) c.container_image)
        { Quadlet.containerExec = c.container_command
        , Quadlet.containerEnvFile = c.container_env_file
        , Quadlet.containerPorts = [Podman.PortMapping ((if p.port_public then "" else "127.0.0.1:") <> tshow p.port_host) (tshow p.port_container) Podman.TCPPort | p <- c.container_ports]
        , Quadlet.containerBinds =
            [ (Quadlet.bind v.volume_host v.volume_container)
                { Quadlet.bindMode = if v.volume_read_only then Podman.ReadOnly else Podman.ReadWrite
                , Quadlet.bindCreate = if v.volume_host `elem` written then Nothing else Just Quadlet.hostDir
                }
            | v <- c.container_volumes
            ]
        , Quadlet.containerNoNewPrivileges = True
        , Quadlet.containerAuthFile = Podman.AuthFile <$> c.container_auth_file
        , Quadlet.containerWatched = nub (c.container_restart_on <> [v.volume_host | v <- c.container_volumes, v.volume_host `elem` written])
        , Quadlet.containerStartTimeout = Just 300
        , -- one that dies at once is a failure, and not a success
          Quadlet.containerReady = Just (Quadlet.stillUp 3)
        , Quadlet.containerPodmanArgs = ["--env=" <> k <> "=" <> v | (k, v) <- Map.toList c.container_env]
        }
  where
    written = map file_path rs.recipe_files

webEdge :: Web -> Edge.EdgeConfig
webEdge w =
    (Edge.edgeConfig (Edge.EdgeTls w.web_certificate w.web_certificate_key) [Edge.Route s.site_name (Upstream "127.0.0.1" s.site_port) Nothing | s <- w.web_sites])
        { Edge.edge_gate = gate <$> w.web_sign_in
        }
  where
    gate :: SignIn -> Edge.Gate
    gate s =
        Edge.Gate
            { Edge.gate_name = s.signin_name
            , Edge.gate_front = Upstream "127.0.0.1" s.signin_port
            , Edge.gate_domain = s.signin_domain
            , Edge.gate_cookie = cookieName
            , Edge.gate_routes = [x.site_name | x <- w.web_sites, not x.site_open]
            , Edge.gate_families = []
            , Edge.gate_home =
                "<!DOCTYPE html><title>Signed in</title><h1>Signed in</h1><ul>"
                    <> Text.concat ["<li><a href='https://" <> x.site_name <> "/'>" <> x.site_name <> "</a></li>" | x <- w.web_sites, not x.site_open]
                    <> "</ul><p><a href='/oauth2/sign_out'>Sign out</a></p>"
            }

cookieName :: Text
cookieName = "__Secure-salmon_sign_in"

{- | In the host's network, as a firewall such as ufw forwards nothing for a
container, and the front must reach the provider.
-}
webFront :: Web -> Maybe Sso.SsoFront
webFront w = front <$> w.web_sign_in
  where
    front :: SignIn -> Sso.SsoFront
    front s =
        ( Sso.ssoTo
            (Podman.ContainerName "salmon-sign-in")
            s.signin_image
            (if s.signin_provider == "google" then Sso.Google else Sso.GitHub)
            (allowed s)
            s.signin_client_id
            s.signin_client_secret_file
            s.signin_cookie_secret_file
            ("https://" <> s.signin_name)
            Sso.NoUpstream
            (Sso.ListenHostLoopback s.signin_port)
        )
            { Sso.ssoMinimalSession = True
            , Sso.ssoShared = Just (Sso.SharedSession s.signin_domain cookieName)
            }
    allowed :: SignIn -> Sso.AllowList
    allowed s = case s.signin_allow_file of
        Just path -> Sso.AllowEmailsFile path
        Nothing
            | s.signin_provider == "google" -> Sso.AllowEmails s.signin_allow
            | otherwise -> Sso.AllowGitHubLogins s.signin_allow

web :: Reporter Systemd.Report -> Web -> Op
web r w =
    op "recipe-web" (deps (edge : [Sso.ssoFront r ignoreTrack (Track (const (frontReady s))) f | s <- maybeToList w.web_sign_in, f <- maybeToList (webFront w)])) $ \actions ->
        actions{help = "answers on 443 for the names of a document", ref = mkRef "recipe-web" ()}
  where
    edge = Edge.setupFresh r ignoreTrack Debian.nginx (Track (const edgeReady)) (webEdge w)
    edgeReady =
        op "recipe-ready" (deps [asRoot, nginxFree, given Plain w.web_certificate, given Secret w.web_certificate_key]) $ \actions ->
            actions{help = "all that nginx starts from", ref = mkRef "recipe-ready" ("web" :: Text, "nginx" :: Text)}
    frontReady :: SignIn -> Op
    frontReady s =
        op "recipe-ready" (deps (asRoot : justInstall Debian.podman : map (given Front) ([s.signin_client_secret_file, s.signin_cookie_secret_file] <> maybeToList s.signin_allow_file))) $ \actions ->
            actions{help = "all that the sign-in starts from", ref = mkRef "recipe-ready" ("web" :: Text, "sign-in" :: Text)}

-------------------------------------------------------------------------------

-- | A node that looks and changes nothing: the reason, when it is not so.
looking :: Text -> Text -> (Extension -> Extension) -> IO (Maybe Text) -> Op
looking what short more wrong =
    op short nodeps $ \actions ->
        more
            actions
                { help = what
                , check = maybe Success Failure <$> wrong
                , up = wrong >>= maybe (pure ()) (throwIO . userError . Text.unpack)
                }

asRoot :: Op
asRoot =
    looking "salmon runs as root here" "recipe-root" (\ext -> ext{ref = mkRef "recipe-root" ()}) $ do
        uid <- getEffectiveUserID
        pure (if uid == 0 then Nothing else Just "services, containers and web names need salmon to run as root: follow the registry without --follow-as-user")

-- | Who has to read a file that is given.
data Given
    = Plain
    | -- | root, and not everybody
      Secret
    | -- | the sign-in's own user, and not everybody
      Front
    deriving (Eq, Show)

{- | A file somebody else puts on the machine. Its contents are not read here,
and what is said of it is its path and who can read it.
-}
given :: Given -> FilePath -> Op
given who path =
    looking ("the file " <> Text.pack path <> " is on the machine") "recipe-given" more $
        try (getFileStatus path) >>= \case
            Left e
                | isDoesNotExistError e -> pure (Just ("there is no " <> Text.pack path <> " on this machine: a document names it and does not bring it. Put it there"))
                | otherwise -> pure (Just ("cannot look at " <> Text.pack path))
            Right st
                | who /= Plain, fileMode st .&. 0o007 /= 0 -> pure (Just (Text.pack path <> " is a secret that everybody can read: chmod o= it"))
                | who == Front, fileOwner st /= 65532 || fileMode st .&. 0o400 == 0 -> pure (Just (Text.pack path <> " cannot be read by the sign-in, which is user 65532: chown 65532 it, and chmod 400"))
                | otherwise -> pure Nothing
  where
    more ext = ext{ref = mkRef "recipe-given" (show who, path), notes = ["put there by somebody, never by salmon; its contents are not read here" | who /= Plain]}

{- | nginx serves nothing of somebody else's: 'Edge.setupFresh' runs in place of
the package's service.
-}
nginxFree :: Op
nginxFree =
    looking "nginx serves nothing else on this machine" "recipe-nginx-free" (\ext -> ext{ref = mkRef "recipe-nginx-free" ()}) $ do
        unit <- try (Text.readFile "/etc/systemd/system/nginx.service")
        case unit of
            Right t | "(from Salmon)" `Text.isInfixOf` t -> pure Nothing
            Right _ -> pure (Just "nginx.service of this machine is somebody's own (/etc/systemd/system/nginx.service): not taken over")
            Left (_ :: IOException) -> do
                sites <- concat <$> mapM entries ["/etc/nginx/sites-enabled", "/etc/nginx/conf.d"]
                pure $ case filter (/= "default") sites of
                    [] -> Nothing
                    (s : _) -> Just ("nginx of this machine serves something already (" <> Text.pack s <> "): not taken over")
  where
    entries d = either (\(_ :: IOException) -> []) id <$> try (listDirectory d)

{- | 'FS.filecontentsWith', for a path that is a document's word: a file that
was there before is not touched. What salmon wrote is remembered by a claim,
one small file per path under the given directory.

A file that is there already with the very same bytes, owner and mode is left
unclaimed: the declaration holds, and taking it back removes nothing.
-}
claimedFile :: FilePath -> File -> Op
claimedFile root f = file{node = fmap ours file.node, predecessors = deps [FS.sharedDir (FS.Directory (takeDirectory f.file_path)), FS.sharedDir (FS.Directory (takeDirectory claim))]}
  where
    file :: Op
    file = FS.filecontentsWith (FS.Ownership f.file_owner f.file_group (Just mode)) (FS.FileContents f.file_path f.file_contents)
    mode = case readOct (Text.unpack f.file_mode) of
        [(m, "")] -> m
        _ -> 0o644
    claim = root </> "files" </> Text.unpack (FS.hashBytes (Text.encodeUtf8 (Text.pack f.file_path)))
    said = Text.pack f.file_path <> "\n"
    claimed = either (\(_ :: IOException) -> False) (== said) <$> try (Text.readFile claim)
    exists =
        try (getSymbolicLinkStatus f.file_path) >>= \case
            Right _ -> pure True
            Left e
                | isDoesNotExistError e -> pure False
                | otherwise -> throwIO e

    ours :: Extension -> Extension
    ours ext =
        ext
            { notes = ext.notes <> ["a file that was there before is neither overwritten nor removed"]
            , up = do
                mine <- claimed
                unless mine $ do
                    there <- exists
                    when there $
                        throwIO (userError (f.file_path <> " was there before, and salmon did not write it: not overwritten. Move it away, or take the file out of the document"))
                    -- before the file: stopped in between, there is a claim
                    -- on nothing, and never a file without one
                    createDirectoryIfMissing True (takeDirectory claim)
                    Text.writeFile claim said
                ext.up
            , down = do
                mine <- claimed
                when mine $ do
                    ext.down
                    there <- doesFileExist claim
                    when there (removeFile claim)
            }

tshow :: (Show a) => a -> Text
tshow = Text.pack . show
