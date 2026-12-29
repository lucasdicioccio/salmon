{- | The worker of the database service (@specs\/database-service.md@): it
opens a small Postgres database for a program that asked, gives it a login,
gives it another one, and closes it. On one server, set up once by hand, as a
role that is not a superuser. @salmon-database-worker@ is the binary, and
@resources\/database-service.md@ the operator's guide.

= Who is trusted

The 'Catalogue' is the operator's. A 'Request' is not: it is written by the
program that talks to strangers. It can hold three things only, each checked
where it is read ("SreBox.DatabaseService.Request"), and names no path, size,
address or SQL.

= Passwords

None reaches this program. The asking side leaves the /verifier/ of a
password (what Postgres keeps of it) in a file named after the id and the
login's number ('verifierPath'). It is read at @up@, goes to @psql@ on standard
input, and is in no @help@, note, argument or answer. It is also cut out of
what the server says ('redact'), should it ever repeat it.

= What is whose

A database and its login have the same name, 'databaseName', and each a
comment, the /label/ ('labelPrefix'): the service, the entry, the id, and where
it stands ('Stage'). Nothing here touches a database or a login whose label is
not the one of that very id. Neither can be rewritten by the login: the
database belongs to the worker's role, and commenting on a role takes
@CREATEROLE@.

Two labels are needed because @CREATE DATABASE@ cannot be in a transaction. The
login is made first, with its label, in one transaction that also sees that the
name is free. So a database without a label is ours if that label says
@making@, it belongs to the worker's role, and it takes no connection yet,
which is how it is created.

= A run that is cut

Every script is a list of statements, each a transaction, and may stop after
any of them: the next run ends where the whole one would have. A login that is
being changed refuses everybody until it is done ('Changing').
-}
module SreBox.DatabaseService (
    module SreBox.DatabaseService.Request,

    -- * The operator's side
    Catalogue (..),
    Entry (..),
    Address (..),

    -- * The node
    Report (..),
    requestOp,

    -- * Names and labels
    databaseName,
    serviceLabel,
    labelPrefix,
    Stage (..),
    renderStage,
    parseStage,

    -- * The verifier
    Verifier,
    mkVerifier,
    verifierSecrets,
    verifierPath,
    readVerifier,
    redact,

    -- * The scripts
    Site (..),
    Script (..),
    scriptText,
    makingScript,
    schemaScript,
    madeScript,
    loginScript,
    closeScript,
    runScript,
    openDatabase,

    -- * What is there
    Label (..),
    Seen (..),
    seenSql,
    parseSeen,
    checkDatabase,
    checkLogin,
    checkClosed,

    -- * Failures
    RefusedRequest (..),
    ServiceFailed (..),
    explain,

    -- * Answers
    answerPath,
    renderAnswer,
    readyAnswer,
) where

import Control.Exception (Exception, IOException, bracket, catch, throwIO, try)
import Control.Monad (unless, void, when)
import Data.Aeson (FromJSON (..), encode, withObject, (.!=), (.:), (.:?))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Aeson.Types (Object, Parser)
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Base64 as Base64
import qualified Data.ByteString.Lazy as LByteString
import Data.Char (isControl, isDigit)
import Data.List (sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Ord (Down (..))
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import System.FilePath (isAbsolute, normalise, (</>))
import System.IO (hClose)
import System.IO.Error (isDoesNotExistError)
import qualified System.Posix.Files as Posix
import qualified System.Posix.IO as Posix
import Text.Read (readMaybe)

import Salmon.Actions.UpDown (CheckResult (..))
import Salmon.Builtin.Extension
import Salmon.Builtin.Nodes.Binary (Binary, justInstall)
import qualified Salmon.Builtin.Nodes.Filesystem as FS
import Salmon.Builtin.Nodes.Postgres (ConnString (..), Database (..), Server (..), dollarQuote, maxScramIterations, quoteIdent, quoteLiteral)
import qualified Salmon.Builtin.Nodes.Postgres.Remote as Remote
import Salmon.Op.Ref (mkRef)
import Salmon.Reporter

import SreBox.DatabaseService.Request

-------------------------------------------------------------------------------

{- | The operator's file. Read once, when the program starts.

> { "server": "host=127.0.0.1 port=5432 user=salmon_database_worker dbname=postgres",
>   "password_file": "/etc/salmon-database/worker.pass",
>   "verifiers": "/var/lib/salmon-database/verifiers",
>   "answers": "/var/lib/salmon-database/answers",
>   "address": { "host": "db.internal", "port": 5432 },
>   "entries": { "small-postgres": { "max_connections": 10, "max_databases": 20, "data_is_at": "home, machine A" } } }

A field it does not know is refused, and so is one that a later part of the
design will enforce and this one does not (@size_limit_mb@,
@keep_days_after_end@, @backups_are_at@): written here it would promise
something nobody does.
-}
data Catalogue = Catalogue
    { catalogue_admin :: Remote.Admin
    -- ^ the worker's own role, connected to a maintenance database
    , catalogue_verifiers :: FilePath
    , catalogue_answers :: FilePath
    , catalogue_address :: Address
    -- ^ where the asking programs reach the server; the worker's address if not said
    , catalogue_closed_another_way :: [Text]
    -- ^ databases that every login may connect to by their rights, and that the
    -- operator keeps these logins out of by other means (@pg_hba.conf@). The
    -- worker cannot check it.
    , catalogue_entries :: Map EntryName Entry
    }

data Address = Address {address_host :: Text, address_port :: Int}
    deriving (Eq, Show)

data Entry = Entry
    { entry_max_connections :: Int
    -- ^ of one login, at the same time
    , entry_max_databases :: Int
    -- ^ of this entry, the closed ones included, since their data is kept
    , entry_data_is_at :: Text
    -- ^ said in the answers, word for word; nothing checks it
    }
    deriving (Eq, Show)

instance FromJSON Catalogue where
    parseJSON = withObject "catalogue" $ \o -> do
        only "the catalogue" ["server", "password_file", "verifiers", "answers", "address", "closed_another_way", "entries"] o
        passfile <- absolute "password_file" =<< o .: "password_file"
        adm <- either (fail . Text.unpack) pure . (`Remote.adminFromConninfo` passfile) =<< o .: "server"
        verifiers <- absolute "verifiers" =<< o .: "verifiers"
        answers <- absolute "answers" =<< o .: "answers"
        when (normalise (verifiers </> ".") == normalise (answers </> ".")) $
            fail "verifiers and answers are the same folder: one is written by the asking side, the other never"
        address <- o .:? "address" .!= Address adm.admin_conn.connstring_server.serverHost adm.admin_conn.connstring_server.serverPort
        others <- o .:? "closed_another_way" .!= []
        named <- KeyMap.toList <$> o .: "entries"
        entries <- mapM (\(k, e) -> either (fail . Text.unpack) (\n -> (,) n <$> parseJSON e) (mkEntryName (Key.toText k))) named
        when (null entries) $ fail "the catalogue has no entry"
        pure (Catalogue adm verifiers answers address others (Map.fromList entries))
      where
        absolute what p
            | isAbsolute p = pure p
            | otherwise = fail (what <> " is not an absolute path")

instance FromJSON Address where
    parseJSON = withObject "address" $ \o -> do
        only "the address" ["host", "port"] o
        host <- o .: "host" >>= plainText "host"
        port <- o .: "port" >>= between "port" 1 65535
        pure (Address host port)

instance FromJSON Entry where
    parseJSON = withObject "entry" $ \o -> do
        case filter (`KeyMap.member` o) ["size_limit_mb", "keep_days_after_end", "backups_are_at"] of
            [] -> pure ()
            (k : _) -> fail (show k <> " belongs to a later part of the service: nothing would do it yet, so leave it out")
        only "an entry" ["max_connections", "max_databases", "data_is_at"] o
        Entry
            <$> (o .: "max_connections" >>= between "max_connections" 1 10000)
            <*> (o .: "max_databases" >>= between "max_databases" 1 10000)
            <*> (o .: "data_is_at" >>= plainText "data_is_at")

only :: String -> [Key.Key] -> Object -> Parser ()
only what allowed o = case filter (`notElem` allowed) (KeyMap.keys o) of
    [] -> pure ()
    (k : _) -> fail (what <> " has a field nobody reads: " <> show k)

between :: String -> Int -> Int -> Int -> Parser Int
between what lo hi n
    | n >= lo && n <= hi = pure n
    | otherwise = fail (what <> " is not from " <> show lo <> " to " <> show hi)

plainText :: String -> Text -> Parser Text
plainText what t
    | not (Text.null (Text.strip t)) && Text.length t <= 200 && not (Text.any isControl t) = pure t
    | otherwise = fail (what <> " is empty, longer than 200 characters, or has control characters")

-------------------------------------------------------------------------------
-- names and labels

{- | The database, and its login, which has the same name (so that one line of
@pg_hba.conf@, @sameuser@, can speak of all of them).
-}
databaseName :: DatabaseId -> Text
databaseName i = "db_" <> databaseIdText i

-- | What every label of the service starts with.
serviceLabel :: Text
serviceLabel = "salmon-database-service:1:"

-- | What the label of this very id starts with. Neither part can hold a colon.
labelPrefix :: EntryName -> DatabaseId -> Text
labelPrefix e i = serviceLabel <> entryNameText e <> ":" <> databaseIdText i <> ":"

{- | The rest of the label. The number is always that of the last login that
was given, 0 before the first one.
-}
data Stage
    = -- | the database is being created: nobody can log in
      Making
    | -- | it is there, and no login was given
      Made
    | -- | this login opens it
      Open Int
    | -- | its login is being replaced or refused: nobody can log in
      Changing Int
    | -- | nobody can log in, since that time (UTC, @20261229T101112Z@)
      Shut Int Text
    deriving (Eq, Show)

renderStage :: Stage -> Text
renderStage s = case s of
    Making -> at "making" 0 ""
    Made -> at "made" 0 ""
    Open n -> at "open" n ""
    Changing n -> at "changing" n ""
    Shut n since -> at "closed" n since
  where
    at w n since = Text.intercalate ":" [w, Text.pack (show (n :: Int)), since]

parseStage :: Text -> Maybe Stage
parseStage t = case Text.splitOn ":" t of
    [w, digits, since]
        | Text.all isAsciiDigit digits
        , Text.length digits <= 9
        , Just n <- readMaybe (Text.unpack digits) -> case (w, n, since) of
            ("making", 0, "") -> Just Making
            ("made", 0, "") -> Just Made
            ("open", _, "") -> Just (Open n)
            ("changing", _, "") -> Just (Changing n)
            ("closed", _, _) | not (Text.null since) -> Just (Shut n since)
            _ -> Nothing
    _ -> Nothing
  where
    isAsciiDigit c = c <= '9' && isDigit c

-------------------------------------------------------------------------------
-- verifiers

{- | What Postgres keeps of a password (RFC 5803). No 'Show' on purpose: it is
a secret.
-}
newtype Verifier = Verifier Text

{- | Exactly what Postgres itself takes for a verifier. That matters: any other
text given as a password is taken for the password, and works as one.
-}
mkVerifier :: Text -> Maybe Verifier
mkVerifier raw
    | Just rest <- Text.stripPrefix "SCRAM-SHA-256$" t
    , [iterSalt, keys] <- Text.splitOn "$" rest
    , [iters, salt] <- Text.splitOn ":" iterSalt
    , [stored, server] <- Text.splitOn ":" keys
    , Text.length iters <= 7
    , Text.all (\c -> c >= '0' && c <= '9') iters
    , Just n <- readMaybe (Text.unpack iters)
    , Text.pack (show (n :: Int)) == iters
    , n >= 4096
    , n <= maxScramIterations
    , maybe False (\l -> l >= 16 && l <= 64) (decoded salt)
    , decoded stored == Just 32
    , decoded server == Just 32 =
        Just (Verifier t)
    | otherwise = Nothing
  where
    t = maybe raw id (Text.stripSuffix "\n" raw)
    decoded b = case Base64.decode (Text.encodeUtf8 b) of
        Right bytes | Base64.encode bytes == Text.encodeUtf8 b -> Just (ByteString.length bytes)
        _ -> Nothing

-- | It, and each part of it that must not be said either.
verifierSecrets :: Verifier -> [Text]
verifierSecrets (Verifier t) = t : filter ((>= 16) . Text.length) (Text.split (`elem` (":$" :: String)) t)

-- | @FOLDER\/ID.NUMBER@: the request names neither the folder nor the file.
verifierPath :: Catalogue -> DatabaseId -> LoginNumber -> FilePath
verifierPath c i n = c.catalogue_verifiers </> (Text.unpack (databaseIdText i) <> "." <> show (loginNumberInt n))

{- | The folder is written by the asking side. So: no symbolic link, a plain
file, nothing longer than a verifier, no waiting on a pipe. Neither the
failure nor its detail repeats what is in the file.
-}
readVerifier :: FilePath -> IO (Either (Reason, Text) Verifier)
readVerifier path = do
    got <- try (bracket (Posix.openFd path Posix.ReadOnly flags) Posix.closeFd content) :: IO (Either IOException (Maybe ByteString.ByteString))
    pure $ case got of
        Left e
            | isDoesNotExistError e -> Left (NoVerifier, Text.pack path <> " is not there")
            | otherwise -> bad "cannot be read"
        Right Nothing -> bad "is not a plain file of at most 1024 bytes"
        Right (Just bytes) -> maybe (bad "does not hold a SCRAM-SHA-256 verifier") Right (either (const Nothing) mkVerifier (Text.decodeUtf8' bytes))
  where
    bad why = Left (BadVerifier, Text.pack path <> " " <> why)
    flags = Posix.defaultFileFlags{Posix.nofollow = True, Posix.nonBlock = True, Posix.noctty = True, Posix.cloexec = True}
    content fd = do
        st <- Posix.getFdStatus fd
        if Posix.isRegularFile st && Posix.fileSize st <= 1024
            then do
                h <- Posix.fdToHandle =<< Posix.dup fd
                bytes <- ByteString.hGet h 1025
                hClose h
                pure (if ByteString.length bytes <= 1024 then Just bytes else Nothing)
            else pure Nothing

{- | The text without any of the secrets, the longest first; then without
anything that starts like a verifier, which @psql@ may have cut short.
-}
redact :: [Text] -> Text -> Text
redact secrets t = noVerifier (foldl (\acc s -> Text.replace s "[hidden]" acc) t (sortOn (Down . Text.length) (filter (not . Text.null) secrets)))
  where
    noVerifier x = case Text.breakOn "SCRAM-SHA-256$" x of
        (_, "") -> x
        (before, found) -> before <> "[hidden]" <> noVerifier (Text.dropWhile (`notElem` (" \t\r\n'\"" :: String)) found)

-------------------------------------------------------------------------------
-- scripts

-- | One request, as the scripts see it.
data Site = Site
    { site_entry :: EntryName
    , site_id :: DatabaseId
    , site_limits :: Entry
    , site_closed_another_way :: [Text]
    }

{- | Statements for one @psql@, each a transaction of its own (or one that
cannot be in any), and the database they run in: the maintenance one, or the
new one.
-}
data Script = Script
    { script_in :: Maybe Text
    , script_statements :: [Text]
    }

scriptText :: Script -> Text
scriptText = Text.concat . (.script_statements)

{- | Said first in every script. Terse errors do not quote the statement they
are about; a search path without @public@ leaves nothing for others to
shadow. One worker at a time: the lock is the session's, so it goes with it.
-}
opening :: [Text]
opening =
    [ "\\set VERBOSITY terse\n\\set SHOW_CONTEXT never\n\\set QUIET on\n"
        <> "SET search_path = pg_catalog, pg_temp;\nSET standard_conforming_strings = on;\nSET client_min_messages = warning;\nSET lock_timeout = '60s';\n"
        <> "DO $$ BEGIN PERFORM pg_advisory_lock(7305809174920071); END $$;\n"
        <> "SET lock_timeout = '30s';\n"
    ]

{- | A @DO@ block that first looks at the login, the database and their labels.
@v_stage@ and @v_num@ are the login's label's.
-}
block :: Site -> [Text] -> Text
block s body =
    "DO " <> dollarQuote (Text.unlines (["", "DECLARE"] <> declared <> ["BEGIN"] <> looked <> body <> ["END"])) <> ";\n"
  where
    name = quoteLiteral (siteName s)
    declared =
        [ " v_prefix text := " <> quoteLiteral (sitePrefix s) <> ";"
        , " v_role oid; v_role_label text; v_stage text := ''; v_num int := 0;"
        , " v_db oid; v_db_label text; v_db_mine boolean; v_db_open boolean;"
        , " v_count int; v_quiet int := 0; v_done boolean := false; v_text text;"
        ]
    looked =
        [ " SELECT oid, coalesce(shobj_description(oid, 'pg_authid'), '') INTO v_role, v_role_label FROM pg_roles WHERE rolname = " <> name <> ";"
        , " SELECT oid, coalesce(shobj_description(oid, 'pg_database'), ''), pg_get_userbyid(datdba) = current_user, datallowconn"
        , "  INTO v_db, v_db_label, v_db_mine, v_db_open FROM pg_database WHERE datname = " <> name <> ";"
        , " IF starts_with(v_role_label, v_prefix) THEN"
        , "  v_stage := split_part(substr(v_role_label, length(v_prefix) + 1), ':', 1);"
        , "  v_num := split_part(substr(v_role_label, length(v_prefix) + 1), ':', 2)::int;"
        , " END IF;"
        ]

siteName :: Site -> Text
siteName s = databaseName s.site_id

sitePrefix :: Site -> Text
sitePrefix s = labelPrefix s.site_entry s.site_id

-- | The login or the database is somebody else's, or another entry's.
notOurs :: [Text]
notOurs =
    [ " IF (v_role IS NOT NULL AND NOT starts_with(v_role_label, v_prefix))"
    , "  OR (v_db IS NOT NULL AND NOT (v_db_mine AND (starts_with(v_db_label, v_prefix)"
    , "   OR (v_stage = 'making' AND v_db_label = '' AND NOT v_db_open))))"
    , " THEN " <> refuse IdTaken <> " END IF;"
    , " IF v_role IS NULL AND v_db IS NOT NULL THEN " <> refuse Missing <> " END IF;"
    ]

-- | It is this service's, for this id, and was opened once.
identified :: [Text]
identified =
    [" IF v_role IS NULL AND v_db IS NULL THEN " <> refuse NotFound <> " END IF;"]
        <> notOurs
        <> [ " IF v_stage = 'making' THEN " <> refuse Unfinished <> " END IF;"
           , " IF v_db IS NULL THEN " <> refuse Missing <> " END IF;"
           ]

refusalMark :: Text
refusalMark = "salmon-refused:"

refuse :: Reason -> Text
refuse why = "RAISE EXCEPTION " <> quoteLiteral (refusalMark <> reasonCode why) <> ";"

-- | Both labels at once; the argument is an SQL expression for the 'Stage'.
labelled :: Site -> Text -> [Text]
labelled s stage =
    [ " EXECUTE format('COMMENT ON ROLE %I IS %L', " <> quoteLiteral (siteName s) <> ", v_prefix || " <> stage <> ");"
    , " EXECUTE format('COMMENT ON DATABASE %I IS %L', " <> quoteLiteral (siteName s) <> ", v_prefix || " <> stage <> ");"
    ]

{- | Claims the name with a labelled login, creates the database closed to
everybody, takes away what every login may do with a new database, and only
then lets connections in. Ends by printing the stage.
-}
makingScript :: Site -> Script
makingScript s =
    Script Nothing $
        opening
            <> [ block s $
                    notOurs
                        <> [" IF v_role IS NULL OR v_stage = 'making' THEN"]
                        <> prerequisites
                        <> [" END IF;"]
                        <> [ " IF v_role IS NOT NULL AND v_db IS NULL AND v_stage <> 'making' THEN " <> refuse Missing <> " END IF;"
                           , " IF v_role IS NULL THEN"
                           , "  SELECT count(*) INTO v_count FROM pg_roles WHERE starts_with(coalesce(shobj_description(oid, 'pg_authid'), ''), " <> quoteLiteral (serviceLabel <> entryNameText s.site_entry <> ":") <> ");"
                           , "  IF v_count >= " <> number s.site_limits.entry_max_databases <> " THEN " <> refuse Full <> " END IF;"
                           , "  CREATE ROLE " <> name <> " NOLOGIN;"
                           , "  EXECUTE format('COMMENT ON ROLE %I IS %L', " <> quoteLiteral (siteName s) <> ", v_prefix || " <> quoteLiteral (renderStage Making) <> ");"
                           , -- to end its sessions; not to act as it (SET)
                             "  GRANT " <> name <> " TO CURRENT_USER WITH INHERIT TRUE, SET FALSE;"
                           , " END IF;"
                           ]
               , "SELECT "
                    <> quoteLiteral ("CREATE DATABASE " <> name <> " TEMPLATE template0 ALLOW_CONNECTIONS false")
                    <> " WHERE NOT EXISTS (SELECT FROM pg_database WHERE datname = "
                    <> quoteLiteral (siteName s)
                    <> ") \\gexec\n"
               , block s $
                    notOurs
                        <> [ " IF v_role IS NULL OR v_db IS NULL THEN " <> refuse Missing <> " END IF;"
                           , " REVOKE ALL ON DATABASE " <> name <> " FROM PUBLIC;"
                           , " GRANT CONNECT, TEMPORARY, CREATE ON DATABASE " <> name <> " TO " <> name <> ";"
                           , " IF v_stage = 'making' THEN"
                           ]
                        <> labelled s (quoteLiteral (renderStage Making))
                        <> [ " END IF;"
                           , " IF NOT v_db_open THEN ALTER DATABASE " <> name <> " ALLOW_CONNECTIONS true; END IF;"
                           ]
               , "SELECT 'stage=' || split_part(substr(shobj_description(oid, 'pg_authid'), " <> number (Text.length (sitePrefix s) + 1) <> "), ':', 1) FROM pg_roles WHERE rolname = " <> quoteLiteral (siteName s) <> ";\n"
               ]
  where
    name = quoteIdent (siteName s)
    prerequisites =
        [ "  IF current_setting('server_version_num')::int < 160000 THEN " <> notReady "'PostgreSQL 16 or later is needed: before it, a role that makes logins can become a superuser'" <> " END IF;"
        , "  IF (SELECT rolsuper FROM pg_roles WHERE rolname = current_user) THEN " <> notReady "'the role of the worker is a superuser'" <> " END IF;"
        , "  IF NOT (SELECT rolcreatedb AND rolcreaterole FROM pg_roles WHERE rolname = current_user) THEN " <> notReady "'the role of the worker needs CREATEDB and CREATEROLE'" <> " END IF;"
        , "  SELECT string_agg(quote_ident(datname), ', ' ORDER BY datname) INTO v_text FROM pg_database"
        , "   WHERE datallowconn AND NOT datname = ANY (ARRAY[" <> Text.intercalate ", " (quoteLiteral <$> s.site_closed_another_way) <> "]::name[])"
        , "   AND NOT (pg_get_userbyid(datdba) = current_user AND starts_with(coalesce(shobj_description(oid, 'pg_database'), ''), " <> quoteLiteral serviceLabel <> "))"
        , "   AND EXISTS (SELECT FROM aclexplode(coalesce(datacl, acldefault('d', datdba))) a WHERE a.grantee = 0 AND a.privilege_type = 'CONNECT');"
        , "  IF v_text IS NOT NULL THEN " <> notReady "'every login may connect to ' || v_text || ': take that right away (REVOKE CONNECT ON DATABASE ... FROM PUBLIC), or name it in closed_another_way'" <> " END IF;"
        ]
    notReady why = "RAISE EXCEPTION " <> quoteLiteral (refusalMark <> reasonCode NotReady <> " %") <> ", " <> why <> ";"

{- | In the new database, before any login exists for it: the schema @public@
is the worker's, and its login has to make tables there. The worker never
connects to a database once somebody can write in it.
-}
schemaScript :: Site -> Script
schemaScript s =
    Script (Just (siteName s)) $
        opening
            <> [ block s $
                    [" IF v_stage = 'making' AND starts_with(v_db_label, v_prefix) THEN"]
                        <> ["  GRANT USAGE, CREATE ON SCHEMA public TO " <> quoteIdent (siteName s) <> ";", " END IF;"]
               ]

madeScript :: Site -> Script
madeScript s =
    Script Nothing $
        opening
            <> [ block s $
                    [" IF v_stage = 'making' AND v_db IS NOT NULL AND starts_with(v_db_label, v_prefix) AND v_db_mine THEN"]
                        <> labelled s (quoteLiteral (renderStage Made))
                        <> [" END IF;"]
               ]

{- | The login gets this number and this verifier. The one before is refused
first, and its sessions ended, before the new one exists: whoever holds an open
session could otherwise set the old password again, since a login may change
its own.

Without a verifier ('Left') it does what needs none, or refuses.
-}
loginScript :: Site -> LoginNumber -> Either Reason Verifier -> Script
loginScript s n verifier =
    Script Nothing $
        opening
            <> [ block s $
                    identified
                        <> [ " IF v_stage = 'open' AND v_num = " <> wanted <> " THEN"
                           , "  ALTER ROLE " <> name <> " LOGIN CONNECTION LIMIT " <> limit <> ";"
                           , "  RETURN;"
                           , " END IF;"
                           , " IF v_num >= " <> wanted <> " AND v_stage = 'closed' THEN " <> refuse IsClosed <> " END IF;"
                           , " IF v_num >= " <> wanted <> " THEN " <> refuse OldLogin <> " END IF;"
                           ]
                        <> either (\why -> [" " <> refuse why]) (const []) verifier
                        <> shutOut s
                        <> labelled s "'changing:' || v_num || ':'"
               , evict s
               ]
            <> [ block s $
                    [" IF v_stage = 'changing' AND v_num < " <> wanted <> " THEN"]
                        <> ["  ALTER ROLE " <> name <> " LOGIN PASSWORD " <> quoteLiteral v <> " CONNECTION LIMIT " <> limit <> ";"]
                        <> labelled s (quoteLiteral (renderStage (Open (loginNumberInt n))))
                        <> [" END IF;"]
               | Right (Verifier v) <- [verifier]
               ]
  where
    name = quoteIdent (siteName s)
    wanted = number (loginNumberInt n)
    limit = number s.site_limits.entry_max_connections

-- | Nobody can log in, the sessions are ended, the password is forgotten. The data stays.
closeScript :: Site -> Script
closeScript s =
    Script Nothing $
        opening
            <> [ block s $
                    identified
                        <> shutOut s
                        <> [" IF v_stage <> 'closed' THEN"]
                        <> labelled s "'changing:' || v_num || ':'"
                        <> [" END IF;"]
               , evict s
               , block s $
                    [" IF v_stage = 'changing' THEN"]
                        <> labelled s "'closed:' || v_num || ':' || to_char(now() AT TIME ZONE 'UTC', 'YYYYMMDD\"T\"HH24MISS\"Z\"')"
                        <> [" END IF;"]
               ]

{- | A session of the login can hold the lock on its own row (an @ALTER ROLE@
of itself, never committed), so its sessions are ended before each try.
-}
shutOut :: Site -> [Text]
shutOut s =
    [ " PERFORM set_config('lock_timeout', '1s', true);"
    , " FOR i IN 1..20 LOOP"
    , "  PERFORM pg_stat_clear_snapshot();"
    , "  PERFORM pg_terminate_backend(pid) FROM pg_stat_activity WHERE usesysid = v_role;"
    , "  BEGIN"
    , "   ALTER ROLE " <> quoteIdent (siteName s) <> " NOLOGIN PASSWORD NULL;"
    , "   v_done := true;"
    , -- internal_error: "tuple concurrently updated"
      "  EXCEPTION WHEN lock_not_available OR internal_error THEN NULL;"
    , "  END;"
    , "  EXIT WHEN v_done;"
    , " END LOOP;"
    , " IF NOT v_done THEN RAISE EXCEPTION 'the login could not be changed: its sessions hold it'; END IF;"
    ]

{- | Ends the login's sessions, until none was seen three times in a row (one
that was being opened when the login was refused shows up late).
-}
evict :: Site -> Text
evict s =
    block s $
        [ " IF v_stage IN ('changing', 'closed') THEN"
        , "  FOR i IN 1..100 LOOP"
        , "   PERFORM pg_stat_clear_snapshot();"
        , "   PERFORM pg_terminate_backend(pid) FROM pg_stat_activity WHERE usesysid = v_role;"
        , "   GET DIAGNOSTICS v_count = ROW_COUNT;"
        , "   v_quiet := CASE WHEN v_count = 0 THEN v_quiet + 1 ELSE 0 END;"
        , "   EXIT WHEN v_quiet >= 3;"
        , "   PERFORM pg_sleep(0.1);"
        , "  END LOOP;"
        , "  IF v_quiet < 3 THEN RAISE EXCEPTION 'the sessions of this login do not end'; END IF;"
        , " END IF;"
        ]

number :: Int -> Text
number = Text.pack . show

-------------------------------------------------------------------------------
-- running them

-- | The request is refused; the server is as it was. The text is the operator's.
data RefusedRequest = RefusedRequest Reason Text

instance Show RefusedRequest where
    show (RefusedRequest why detail) = "refused (" <> Text.unpack (reasonCode why) <> "): " <> Text.unpack (if Text.null detail then reasonText why else detail)

instance Exception RefusedRequest

-- | It did not work, and may be half done: the next run goes on from there.
newtype ServiceFailed = ServiceFailed Text

instance Show ServiceFailed where
    show (ServiceFailed t) = "the database server: " <> Text.unpack t

instance Exception ServiceFailed

-- | What @psql@ said, read: a refusal of the scripts, or a failure without any of the secrets.
explain :: [Text] -> Text -> Either RefusedRequest ServiceFailed
explain secrets err = case Text.breakOn refusalMark said of
    (_, found)
        | not (Text.null found)
        , (code, detail) <- Text.break (== ' ') (Text.drop (Text.length refusalMark) found)
        , Just why <- reasonFromCode code ->
            Left (RefusedRequest why (Text.strip detail))
    _ -> Right (ServiceFailed (if Text.null said then "psql failed and said nothing" else said))
  where
    said = Text.take 600 (Text.strip (Text.map (\c -> if isControl c then ' ' else c) (redact secrets err)))

{- | Runs one script as the worker's role and gives what it printed. Throws
'RefusedRequest' or 'ServiceFailed'.
-}
runScript :: Remote.Admin -> [Text] -> Script -> IO Text
runScript a secrets script = Remote.remoteQuery there (scriptText script) >>= either (either throwIO throwIO . explain secrets) pure
  where
    there = maybe a (\db -> a{Remote.admin_conn = a.admin_conn{connstring_db = Database db}}) script.script_in

-- | The database of this request, ready for a login.
openDatabase :: Remote.Admin -> Site -> IO ()
openDatabase a s = do
    said <- runScript a [] (makingScript s)
    when ("stage=making" `elem` Text.lines said) $ do
        void (runScript a [] (schemaScript s))
        void (runScript a [] (madeScript s))

-------------------------------------------------------------------------------
-- what is there

data Label
    = NotThere
    | -- | without this service's label for this entry and id
      Foreign
    | Ours Stage
    deriving (Eq, Show)

data Seen = Seen
    { seen_login :: Label
    , seen_database :: Label
    , seen_can_login :: Bool
    , seen_connection_limit :: Int
    , seen_takes_connections :: Bool
    , seen_open_to_all :: Bool
    -- ^ every login of the server may connect to it, or do anything else with it
    }
    deriving (Eq, Show)

seenSql :: Site -> Text
seenSql s =
    Text.concat
        [ "\\set VERBOSITY terse\n\\set QUIET on\nSET search_path = pg_catalog, pg_temp;\nSET standard_conforming_strings = on;\n"
        , "SELECT "
        , label "pg_authid" "pg_roles WHERE rolname" "true"
        , ", "
        , label "pg_database" "pg_database WHERE datname" "pg_get_userbyid(datdba) = current_user"
        , ", coalesce((SELECT rolcanlogin FROM pg_roles WHERE rolname = " <> name <> "), false)"
        , ", coalesce((SELECT rolconnlimit FROM pg_roles WHERE rolname = " <> name <> "), 0)"
        , ", coalesce((SELECT datallowconn FROM pg_database WHERE datname = " <> name <> "), false)"
        , ", EXISTS (SELECT FROM pg_database, aclexplode(coalesce(datacl, acldefault('d', datdba))) a WHERE datname = " <> name <> " AND a.grantee = 0);\n"
        ]
  where
    name = quoteLiteral (siteName s)
    prefix = quoteLiteral (sitePrefix s)
    label catalog from mine =
        "coalesce((SELECT CASE WHEN "
            <> mine
            <> " AND starts_with(coalesce(shobj_description(oid, '"
            <> catalog
            <> "'), ''), "
            <> prefix
            <> ") THEN 'ours:' || substr(shobj_description(oid, '"
            <> catalog
            <> "'), length("
            <> prefix
            <> ") + 1) ELSE 'foreign' END FROM "
            <> from
            <> " = "
            <> name
            <> "), 'none')"

parseSeen :: Text -> Maybe Seen
parseSeen out = case Text.splitOn "|" (Text.strip out) of
    [login, db, canLogin, limit, takes, toAll] ->
        Seen <$> label login <*> label db <*> bool canLogin <*> readMaybe (Text.unpack limit) <*> bool takes <*> bool toAll
    _ -> Nothing
  where
    bool "t" = Just True
    bool "f" = Just False
    bool _ = Nothing
    label "none" = Just NotThere
    label "foreign" = Just Foreign
    label t = Text.stripPrefix "ours:" t >>= fmap Ours . parseStage

-- | The database is there, labelled, whatever its login, and closed to the other logins.
checkDatabase :: Seen -> CheckResult
checkDatabase seen = case (seen.seen_login, seen.seen_database) of
    (Ours l, Ours d)
        | l == Making || d == Making -> Failure "opening it was not finished"
        | l /= d -> Failure "its two labels differ"
        | seen.seen_open_to_all -> Failure "every login of the server has rights on it"
        | not seen.seen_takes_connections -> Failure "it takes no connection"
        | otherwise -> Success
    (NotThere, NotThere) -> Failure "it does not exist"
    _ -> Failure "it is not whole, or not this service's"

checkLogin :: Site -> LoginNumber -> Seen -> CheckResult
checkLogin s n seen = case seen.seen_login of
    Ours (Open m)
        | m /= loginNumberInt n -> Failure ("its login is number " <> number m)
        | not seen.seen_can_login -> Failure "its login is refused"
        | seen.seen_connection_limit /= s.site_limits.entry_max_connections -> Failure "its login has another limit of connections"
        | otherwise -> Success
    _ -> Failure "it has no such login"

checkClosed :: Seen -> CheckResult
checkClosed seen = case seen.seen_login of
    Ours (Shut _ _) | not seen.seen_can_login -> Success
    _ -> Failure "it is not closed"

checking :: Catalogue -> Site -> (Seen -> CheckResult) -> IO CheckResult
checking c s judge = either (const Unknown) (maybe Unknown judge . parseSeen) <$> Remote.remoteQuery c.catalogue_admin (seenSql s)

-------------------------------------------------------------------------------
-- answers

answerPath :: Catalogue -> DatabaseId -> FilePath
answerPath c i = c.catalogue_answers </> (Text.unpack (databaseIdText i) <> ".json")

renderAnswer :: Answer -> ByteString.ByteString
renderAnswer a = LByteString.toStrict (encode a) <> "\n"

readyAnswer :: Catalogue -> Entry -> Request -> LoginNumber -> Answer
readyAnswer c e q n =
    Answer q.request_entry q.request_id $
        Ready
            { ready_login = n
            , ready_host = c.catalogue_address.address_host
            , ready_port = c.catalogue_address.address_port
            , ready_database = databaseName q.request_id
            , ready_user = databaseName q.request_id
            , ready_max_connections = e.entry_max_connections
            , ready_data_is_at = e.entry_data_is_at
            }

-- | Whole or not at all ('FS.writeFileWith'), and only when it says something new.
writeAnswer :: Catalogue -> Answer -> IO ()
writeAnswer c a = do
    there <- hasAnswer c a
    unless there $ FS.writeFileWith FS.noOwnership{FS.ownershipMode = Just 0o640} (answerPath c a.answer_id) (renderAnswer a)

hasAnswer :: Catalogue -> Answer -> IO Bool
hasAnswer c a = do
    got <- try (ByteString.readFile (answerPath c a.answer_id)) :: IO (Either IOException ByteString.ByteString)
    pure (either (const False) (== renderAnswer a) got)

-- | A refusal is answered, then thrown. Any other failure leaves the answer that was there.
answeringRefusals :: Catalogue -> Request -> IO a -> IO a
answeringRefusals c q act = act `catch` \e@(RefusedRequest why _) -> do
    _ <- try (writeAnswer c (Answer q.request_entry q.request_id (Refused q.request_want why))) :: IO (Either IOException ())
    throwIO e

-------------------------------------------------------------------------------
-- the nodes

data Report
    = Opening !Text
    | GivingLogin !Text !Int
    | Closing !Text
    | Answering !FilePath
    deriving (Show)

{- | One request. The answer stands on the login (or on its closing), which
stands on the database. Giving a login and closing are one effect site, so of
two requests for one id in one graph a single one is carried out.

Every @down@ is nothing: a request that is no longer listed, or a list that is
empty, changes nothing. Only a request to close closes.
-}
requestOp :: Reporter Report -> Track' (Binary "psql") -> Catalogue -> Request -> Op
requestOp r psql c q = case Map.lookup q.request_entry c.catalogue_entries of
    Nothing ->
        op "database-service-answer" nodeps $ \actions ->
            actions
                { ref = answerRef
                , help = "refuse " <> name <> ": " <> reasonText UnknownEntry
                , check = pure (Failure (reasonText UnknownEntry))
                , up = answering (throwIO (RefusedRequest UnknownEntry ""))
                }
    Just e -> served e
  where
    name = databaseName q.request_id
    answerRef = mkRef "database-service-answer" (answerPath c q.request_id)
    answering = answeringRefusals c q
    key = (Remote.adminSite c.catalogue_admin, name)
    at = " at " <> Remote.adminSite c.catalogue_admin

    served e = case q.request_want of
        OpenWith n -> answered (readyAnswer c e q n) (login e n)
        Closed -> answered (Answer q.request_entry q.request_id IsNowClosed) (closed e)

    site e = Site q.request_entry q.request_id e c.catalogue_closed_another_way

    answered a before =
        op "database-service-answer" (deps [before]) $ \actions ->
            actions
                { ref = answerRef
                , help = "write the answer for " <> name
                , notes = ["says: " <> Text.decodeUtf8 (LByteString.toStrict (encode a)), "replaced whole; kept by down"]
                , check = (\there -> if there then Success else Failure "it does not say this") <$> hasAnswer c a
                , up = runReporter r (Answering (answerPath c q.request_id)) >> writeAnswer c a
                }

    database e =
        op "database-service-database" (deps [justInstall psql]) $ \actions ->
            actions
                { ref = mkRef "database-service-database" key
                , help = "open database " <> name <> at
                , notes = ["entry " <> entryNameText q.request_entry, "no login may connect to it but its own", "down does nothing"]
                , check = checking c (site e) checkDatabase
                , up = answering (runReporter r (Opening name) >> openDatabase c.catalogue_admin (site e))
                }

    login e n =
        op "database-service-login" (deps [database e]) $ \actions ->
            actions
                { ref = mkRef "database-service-login" key
                , help = "give login number " <> number (loginNumberInt n) <> " to " <> name <> at
                , notes = ["at most " <> number e.entry_max_connections <> " connections", "from the verifier at " <> Text.pack (verifierPath c q.request_id n), "down does nothing"]
                , check = checking c (site e) (checkLogin (site e) n)
                , up = answering $ do
                    runReporter r (GivingLogin name (loginNumberInt n))
                    verifier <- readVerifier (verifierPath c q.request_id n)
                    let secrets = either (const []) verifierSecrets verifier
                    void (runScript c.catalogue_admin secrets (loginScript (site e) n (either (Left . fst) Right verifier)))
                        `catch` \err@(RefusedRequest why _) -> throwIO $ case verifier of
                            Left (why', detail) | why == why' -> RefusedRequest why detail
                            _ -> err
                }

    closed e =
        op "database-service-login" (deps [justInstall psql]) $ \actions ->
            actions
                { ref = mkRef "database-service-login" key
                , help = "close database " <> name <> at
                , notes = ["its data is kept", "down does nothing"]
                , check = checking c (site e) checkClosed
                , up = answering (runReporter r (Closing name) >> void (runScript c.catalogue_admin [] (closeScript (site e))))
                }
