{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}

{- | A program with its database and its account on a mail server, in one
declaration and one @run up@: "SreBox.MailServer", a Postgres database, and the
program as a service of "SreBox.Recipes". projectz's server is the first
example; any program that takes these settings from environment variables will
do. The guide is @resources\/mail-stack.md@.

The passwords are made here and nobody types or copies one. They reach the
program in a file of variables that root alone can read: systemd reads it, and
gives it to the one service. When a password changes the file is newer than the
service's start, which is what restarts it: nothing about its contents is said
anywhere.
-}
module SreBox.MailStack (
    Stack (..),
    Report (..),
    mailStackOp,
    stackProblems,
    serverOf,

    -- * Parts
    serviceOf,
    usualVariables,
    placeholders,
    variablesFile,
    fill,
    quoted,
    databaseName,
    environmentPath,
    mailPasswordPath,
    databasePasswordPath,
) where

import Control.Exception (IOException, throwIO, try)
import Crypto.Random (getRandomBytes)
import Data.Aeson (FromJSON (..), ToJSON (..))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import Data.ByteString (ByteString)
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Base64.URL as Base64Url
import qualified Data.Char as Char
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust, maybeToList)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import GHC.Generics (Generic)
import System.Directory (doesFileExist)

import Salmon.Actions.UpDown (CheckResult (..))
import Salmon.Builtin.Extension
import Salmon.Builtin.Nodes.Binary (Binary)
import qualified Salmon.Builtin.Nodes.Debian.OS as Debian
import Salmon.Builtin.Nodes.Debian.Package (packagesKept)
import qualified Salmon.Builtin.Nodes.Deferred as Deferred
import qualified Salmon.Builtin.Nodes.Filesystem as FS
import qualified Salmon.Builtin.Nodes.Gcp.CloudDns as CloudDns
import qualified Salmon.Builtin.Nodes.Postgres as Postgres
import Salmon.Builtin.Nodes.SecretDelivery (Placement (..), checkInstalledSecret, installSecretBytes, removeInstalledSecret)
import Salmon.Op.OpGraph (inject)
import Salmon.Op.Ref (mkRef)
import Salmon.Op.Track (Track (..))
import Salmon.Reporter

import SreBox.AppInstance (percentEncode, renderConnstring)
import SreBox.MailSending.Dns (MailDns (..), googleOp)
import SreBox.MailServer hiding (Report)
import qualified SreBox.MailServer as MailServer
import SreBox.MailServer.Accounts (passwordIn)
import qualified SreBox.Recipes as Recipes

-------------------------------------------------------------------------------

data Stack = Stack
    { stack_name :: Text
    -- ^ of the service, of its account on the mail server, and of its database
    , stack_command :: [Text]
    -- ^ an absolute path on this machine, and its arguments
    , stack_env :: Map Text Text
    -- ^ settings that anybody may read
    , stack_env_file :: Maybe FilePath
    -- ^ a file of the machine with the program's other secrets, @NAME=VALUE@ lines
    , stack_variables :: Map Text Text
    -- ^ what tells the program of its mail and its database, with
    -- 'placeholders'; 'usualVariables' when not said
    , stack_senders :: [Text]
    -- ^ the addresses it may write from; the first is @{from}@
    , stack_per_hour :: Int
    , stack_passwords :: [Int]
    -- ^ as 'account_passwords'
    , stack_port :: Int
    -- ^ 587, or 465: TLS on both
    , stack_mail_server :: MailServer
    -- ^ without the program's own account, which is added
    }
    deriving (Eq, Show, Generic)

instance FromJSON Stack where
    parseJSON = Aeson.withObject "stack" $ \o ->
        Aeson.genericParseJSON options . Aeson.Object $
            o
                <> KeyMap.fromList
                    [ ("env", Aeson.object [])
                    , ("variables", toJSON usualVariables)
                    , ("per_hour", toJSON (100 :: Int))
                    , ("passwords", toJSON [1 :: Int])
                    , ("port", toJSON (587 :: Int))
                    ]
instance ToJSON Stack where toJSON = Aeson.genericToJSON options

options :: Aeson.Options
options = Aeson.defaultOptions{Aeson.fieldLabelModifier = drop 6, Aeson.rejectUnknownFields = True, Aeson.omitNothingFields = True}

-- | As projectz's server reads them, once, when it starts.
usualVariables :: Map Text Text
usualVariables =
    Map.fromList
        [ ("SMTP_HOST", "{host}")
        , ("SMTP_PORT", "{port}")
        , ("SMTP_USER", "{user}")
        , ("SMTP_PASSWORD", "{password}")
        , ("SMTP_TLS", "{tls}")
        , ("MAIL_FROM", "{from}")
        , ("DATABASE_URL", "{database_url}")
        ]

{- | What may be in the value of a variable, given the password of the account
and that of the database. The host is the name on the certificate.
-}
placeholders :: Stack -> Text -> Text -> [(Text, Text)]
placeholders s mail database =
    [ ("host", s.stack_mail_server.server_host)
    , ("port", tshow s.stack_port)
    , ("tls", if s.stack_port == 465 then "tls" else "starttls")
    , ("user", s.stack_name)
    , ("password", mail)
    , ("password_in_url", percentEncode mail)
    , ("from", Text.concat (take 1 s.stack_senders))
    , ("database_url", renderConnstring (Postgres.ConnString Postgres.localServer (Postgres.User (databaseName s)) () (Postgres.Database (databaseName s))) database)
    ]

-- | What is put in is not looked at again: a password may have braces.
fill :: [(Text, Text)] -> Text -> Either Text Text
fill known t = case Text.breakOn "{" t of
    (plain, "") -> Right plain
    (plain, rest)
        | not (Text.null end), Just v <- lookup name known -> ((plain <> v) <>) <$> fill known (Text.drop 1 end)
        | otherwise -> Left ("has a { that does not begin one of " <> Text.unwords ["{" <> k <> "}" | (k, _) <- known])
      where
        (name, end) = Text.breakOn "}" (Text.drop 1 rest)

-- | The file, as systemd reads it.
variablesFile :: Stack -> Text -> Text -> Either Text Text
variablesFile s mail database = Text.unlines . ("# written by salmon (SreBox.MailStack); edits are overwritten" :) <$> mapM line (Map.toList s.stack_variables)
  where
    line (k, v) = either (\why -> Left (k <> " " <> why)) (Right . ((k <> "=") <>) . quoted) (fill (placeholders s mail database) v)

quoted :: Text -> Text
quoted v = "\"" <> Text.concatMap (\c -> if c `elem` ("\"\\`$" :: String) then Text.pack ['\\', c] else Text.singleton c) v <> "\""

-------------------------------------------------------------------------------

directory, environmentPath, mailPasswordPath, databasePasswordPath :: Stack -> FilePath
directory s = "/etc/salmon-stack/" <> Text.unpack s.stack_name
environmentPath s = directory s <> "/environment"
mailPasswordPath s = directory s <> "/mail-password"
databasePasswordPath s = directory s <> "/database-password"

-- | Of the database and of its login: a dash would have to be quoted in SQL.
databaseName :: Stack -> Text
databaseName s = Text.replace "-" "_" s.stack_name

-- | The mail server, with the program's account.
serverOf :: Stack -> MailServer
serverOf s = m{server_accounts = m.server_accounts <> [Account s.stack_name s.stack_senders s.stack_per_hour s.stack_passwords (mailPasswordPath s) "root"]}
  where
    m = s.stack_mail_server

serviceOf :: Stack -> Recipes.Service
serviceOf s = Recipes.Service s.stack_name s.stack_command Nothing Nothing s.stack_env (Just (environmentPath s)) []

-- | What is wrong with a declaration; empty when it can be applied.
stackProblems :: Stack -> [Text]
stackProblems s =
    concat
        [ Recipes.problems (declared s)
        , serverProblems (serverOf s)
        , ["the port is " <> tshow s.stack_port <> ", and the mail server has 587 and 465" | s.stack_port `notElem` [587, 465]]
        , ["the name " <> s.stack_name <> " is one that Postgres has already" | databaseName s `elem` ["postgres", "template0", "template1"] || "pg_" `Text.isPrefixOf` databaseName s]
        , ["the variable \"" <> k <> "\" is not called by letters, digits and _" | k <- names, Text.null k || Char.isDigit (Text.head k) || not (Text.all (\c -> Char.isAscii c && (Char.isAlphaNum c || c == '_')) k)]
        , ["the variable " <> k <> " is in both env and variables" | k <- names, k `Map.member` s.stack_env]
        , ["the variable " <> k <> " has a line break or a control character in its value" | (k, v) <- Map.toList s.stack_variables, Text.any Char.isControl v]
        , ["the variable " <> k <> " " <> why | (k, v) <- Map.toList s.stack_variables, Left why <- [fill (placeholders s "" "") v]]
        , ["the env_file is one that salmon writes" | s.stack_env_file == Just (environmentPath s)]
        ]
  where
    names = Map.keys s.stack_variables

declared :: Stack -> Recipes.Recipes
declared s = Recipes.noRecipes{Recipes.recipe_services = [(serviceOf s){Recipes.service_restart_on = maybeToList s.stack_env_file}]}

-------------------------------------------------------------------------------

data Report
    = RunMailServer MailServer.Report
    | RunDns Deferred.Report
    | RunGoogle CloudDns.Report
    | RunPostgres Postgres.Report
    | RunService Recipes.Report
    deriving (Show)

{- | All of it. The service stands on the file of variables, that on the mail
server and the database. With @dns.google@ the records are written in the same
run, by the gcloud of this machine, once the keys are made.
-}
mailStackOp :: Reporter Report -> Track' (Binary "gcloud") -> Stack -> Op
mailStackOp r gcloud s = case stackProblems s of
    [] ->
        op "mail-stack" (deps [service]) $ \actions ->
            actions
                { help = s.stack_name <> ", its database and its account on the mail server " <> server.server_host
                , notes = ["it writes as " <> Text.unwords s.stack_senders, "down keeps the database, the passwords and the packages"]
                , ref = mkRef "mail-stack" s.stack_name
                }
    ps ->
        op "mail-stack-refused" nodeps $ \actions ->
            actions
                { help = "refuses an invalid declaration of a program with its mail server"
                , notes = ps
                , ref = mkRef "mail-stack" s.stack_name
                , up = refuse (Text.intercalate "; " ps)
                }
  where
    server = serverOf s
    service = Recipes.recipesAfter [variables] Recipes.stateRoot (contramap RunService r) (declared s){Recipes.recipe_services = [serviceOf s]}
    variables = environment s `inject` mailServerWith [records | isJust server.server_dns.dns_google] (contramap RunMailServer r) server `inject` database (contramap RunPostgres r) s

    records =
        Deferred.deferred (contramap RunDns r) $
            Deferred.Deferred
                { Deferred.deferredName = "the mail records of " <> server.server_domain
                , Deferred.deferredHelp = "writes the SPF, DKIM and DMARC records of " <> server.server_domain <> " in Google's DNS"
                , Deferred.deferredRead = either (const Nothing) Just <$> readKeyTexts server
                , Deferred.deferredGraph = \texts -> googleOp (contramap RunGoogle r) gcloud server.server_domain (serverDns (\x -> maybe "" id (lookup x texts)) server)
                }

{- | The one file with both passwords. It is compared with what it should be, so
a changed password is a changed file; a failure names files only.
-}
environment :: Stack -> Op
environment s =
    op "mail-stack-environment" (deps [folder s]) $ \actions ->
        actions
            { help = "tells " <> s.stack_name <> " of its mail server and its database"
            , notes =
                [ Text.unwords (Map.keys s.stack_variables) <> ", in " <> Text.pack (environmentPath s)
                , "for root alone: systemd gives them to the service"
                ]
                    <> ["after what is in " <> Text.pack f | f <- maybeToList s.stack_env_file]
            , ref = mkRef "mail-stack-environment" (environmentPath s)
            , check = wanted >>= either (pure . Failure) (checkInstalledSecret place)
            , up = wanted >>= either refuse (installSecretBytes place)
            , down = removeInstalledSecret place
            }
  where
    place = private (environmentPath s)
    wanted = do
        mail <- contentOf (mailPasswordPath s)
        database_ <- contentOf (databasePasswordPath s)
        others <- maybe (pure (Right "")) contentOf s.stack_env_file
        pure $ do
            m <- mail >>= either (Left . named (mailPasswordPath s)) Right . passwordIn
            d <- database_ >>= either (Left . named (databasePasswordPath s)) Right . passwordIn
            o <- others
            ours <- variablesFile s (Text.decodeLatin1 m) (Text.decodeLatin1 d)
            pure ((if ByteString.null o then "" else o <> "\n") <> Text.encodeUtf8 ours)
    named f why = Text.pack f <> " " <> why

{- | Postgres of the distribution, on this machine, with a database that the
login of the same name owns. Nothing of it has a @down@: it is the program's data.
-}
database :: Reporter Postgres.Report -> Stack -> Op
database r s = packagesKept $ Postgres.databaseOnwership r ready Debian.psql port (Track (const db)) (Postgres.Database name) (Track (const role)) (Postgres.UserRole user) `inject` db `inject` role
  where
    name = databaseName s
    user = Postgres.User name
    port = Postgres.localServer.serverPort
    -- the login and the database come after the question whether they are ours
    ready = Track (const (databasePassword s `inject` Postgres.pgLocalCluster r Debian.postgres Debian.pg_ctlcluster Postgres.localServer))
    db = Postgres.database r ready Debian.psql port (Postgres.Database name)
    role = Postgres.userPassFile r ready Debian.psql port (FS.PreExisting (databasePasswordPath s)) user

{- | Made once, before there is a login or a database. So one of either that is
there without this file is somebody else's, and is refused.
-}
databasePassword :: Stack -> Op
databasePassword s =
    op "mail-stack-database-password" (deps [folder s]) $ \actions ->
        actions
            { help = "the password of the database of " <> s.stack_name
            , notes = ["made here if there is none, in " <> Text.pack path <> ", for root alone; down leaves it, with the database", "a database or a login " <> databaseName s <> " of somebody else is refused"]
            , ref = mkRef "mail-stack-database-password" path
            , check = contentOf path >>= either (pure . Failure) (checkInstalledSecret (private path))
            , up = do
                there <- doesFileExist path
                if there
                    then contentOf path >>= either refuse (installSecretBytes (private path))
                    else do
                        found <- Postgres.psqlQueryAs Postgres.postgresQueries Postgres.localServer.serverPort (takenSql (databaseName s))
                        case Text.lines . Text.strip <$> found of
                            Left _ -> refuse "Postgres does not say which databases it has"
                            Right [] -> getRandomBytes 32 >>= installSecretBytes (private path) . Base64Url.encodeUnpadded
                            Right what -> refuse ("Postgres has " <> Text.intercalate " and " what <> " " <> databaseName s <> " already, and " <> Text.pack path <> " is not there: it is not this stack's. Give the stack another name, or put the login's password in that file")
            }
  where
    path = databasePasswordPath s
    takenSql n = "SELECT 'the login' FROM pg_roles WHERE rolname = '" <> n <> "' UNION ALL SELECT 'the database' FROM pg_database WHERE datname = '" <> n <> "'"

-- | Of the password files too, so it stays.
folder :: Stack -> Op
folder s = FS.sharedDir (FS.Directory (directory s))

private :: FilePath -> Placement
private path = Placement path "root" "root" "0600"

contentOf :: FilePath -> IO (Either Text ByteString)
contentOf path = either (\(_ :: IOException) -> Left (Text.pack path <> " is not there, or cannot be read")) Right <$> try (ByteString.readFile path)

refuse :: Text -> IO a
refuse = throwIO . userError . Text.unpack

tshow :: (Show a) => a -> Text
tshow = Text.pack . show
