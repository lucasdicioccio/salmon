{-# LANGUAGE DeriveGeneric #-}

{- | Connection-string variants of the admin builtins of
"Salmon.Builtin.Nodes.Postgres": a database, a login role, a group, a group
membership and a database grant, reached through libpq as a named admin role
rather than as the @postgres@ OS user on the cluster's machine.

This is what reaching "whichever member is the leader right now" needs
(@specs/pg-patroni.md@, "Reaching the leader": address the routed endpoint,
the HAProxy primary port or a VIP), and what a managed PostgreSQL with no
local superuser (Cloud SQL) needs. The local nodes are unchanged; these are
new nodes with their own @Ref@ kinds.

What they share:

* __One argv for every statement.__ psql reads the SQL on stdin (@-f -@),
  so no statement, role name or password is in argv. The admin's password is
  read from a pre-provisioned file at @up@/@check@ time (never at graph
  build) and goes on the same stdin, ahead of the SQL and a NUL byte: a
  @bash@ reads it into @PGPASSWORD@ (byte by byte, so it reads nothing past
  the NUL) and @exec@s psql, which reads the rest. The password is then in
  psql's environment only, as for "Salmon.Builtin.Nodes.Postgres".@psqlUserRun@.
* __A keyword/value conninfo__ ('conninfo'), every value single-quoted, so a
  host, role or database name with a space or a quote is passed as it is.
  Extra libpq keywords (@sslmode@, @sslrootcert@, @connect_timeout@...) come
  from 'admin_options'; a @password@ among them is dropped, since argv is
  public.
* __Quoted identifiers.__ Unlike the local nodes, names are 'quoteIdent'ed,
  so a name with upper case is created as written (the local nodes leave it
  unquoted and PostgreSQL folds it). Lower-case names behave the same.
* __A real check__ on every node, so a rerun of a converged graph runs
  nothing. A check that cannot reach the server is 'Unknown'.
* __Nothing is dropped__ by the database, role, group, membership and grant
  nodes: their @down@ is nothing, as for the local nodes. A clone taken down
  with 'Discard' (and "SreBox.PostgresTemplate".@remoteTemplate@) drops, behind
  the same marker guards as the local ones (see /Templates and clones/ below).

__Routing to the leader__ is opt-in ('admin_routing', 'routedAdmin'): a
'MultiHost' replaces the connection string's one server with every member
and @target_session_attrs@, so the statements reach whichever member accepts
writes when they run, and no directive names it. Such a node is keyed by the
member list (another effect site than any one member's), and refuses to run
when the list cannot be rendered ('adminProblems'). An 'Admin' without it
renders, and is keyed, exactly as before.
-}
module Salmon.Builtin.Nodes.Postgres.Remote where

import Control.Exception (IOException, try)
import qualified Crypto.Random as Random
import Data.Aeson (FromJSON (..), ToJSON (..), defaultOptions, genericParseJSON, genericToEncoding, genericToJSON, omitNothingFields)
import qualified Data.ByteString as ByteString
import Data.Char (isAscii)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Text.Encoding.Error as TextError
import GHC.Generics (Generic)
import System.Exit (ExitCode (..))
import System.Process.ByteString (readCreateProcessWithExitCode)
import System.Process.ListLike (CreateProcess, proc)

import Salmon.Op.KeptAtShutdown (keptAtShutdown)
import Salmon.Actions.UpDown (CheckResult (..))
import Salmon.Builtin.Extension
import Salmon.Builtin.Nodes.Binary (Binary, Command (..), withBinaryStdinAtUp)
import qualified Salmon.Builtin.Nodes.Binary as Binary
import Salmon.Builtin.Nodes.Filesystem (File, withFile)
import Salmon.Builtin.Nodes.Postgres (
    AccessRight (..),
    Clone (..),
    ConnString (..),
    Database (..),
    DatabaseName,
    Group (..),
    PGRight (..),
    Password (..),
    Port,
    Retention (..),
    Role,
    RoleName,
    Server (..),
    User (..),
    cloneDatabaseSql,
    cloneNotes,
    dollarQuote,
    dropCloneSql,
    inspectCloneSql,
    inspectTemplateSql,
    interpretCloneRow,
    interpretTemplateRow,
    interpretRoleAuthRow,
    md5Verifier,
    quoteIdent,
    quoteLiteral,
    readPassword,
    roleAuthSql,
    roleName,
    scramIterations,
    scramSaltBytes,
    scramVerifier,
 )
import Salmon.Builtin.Nodes.Postgres.MultiHost (MultiHost, conninfoPairs, multiHostProblems, siteText)
import Salmon.Op.Ref
import Salmon.Op.Track
import Salmon.Reporter

-------------------------------------------------------------------------------

data Report
    = RemoteCreateDatabase !DatabaseName !Binary.Report
    | RemoteCreateUser !RoleName !Binary.Report
    | RemoteCreateGroup !RoleName !Binary.Report
    | RemoteGroupMembership !RoleName !RoleName !Binary.Report
    | RemoteGrant !AccessRight !Binary.Report
    | RemoteTemplateBatch !DatabaseName !Binary.Report
    | RemoteCloneDatabase !Clone !Binary.Report
    | RemoteDropClone !DatabaseName !Binary.Report
    deriving (Show)

-------------------------------------------------------------------------------

{- | Where admin statements go and as whom: the server (a routed endpoint, a
VIP, a managed instance), the admin role, the path of a pre-provisioned file
holding its password (read verbatim, a trailing newline included, as
@userScript@ reads it), and the database to connect to (@postgres@ usually;
every statement here is cluster-wide or names its database).
-}
data Admin = Admin
    { admin_conn :: ConnString FilePath
    , admin_options :: [(Text, Text)]
    -- ^ extra libpq keywords, e.g. @("sslmode", "verify-full")@. Public: they are in argv.
    , admin_routing :: Maybe MultiHost
    -- ^ opt-in: every member of the cluster and what libpq must find among
    -- them, in place of 'admin_conn''s server (which is then not used). Absent
    -- from the JSON when 'Nothing', so an existing directive reads and
    -- writes the same.
    }
    deriving (Generic)

instance ToJSON Admin where
    toJSON = genericToJSON defaultOptions{omitNothingFields = True}
    toEncoding = genericToEncoding defaultOptions{omitNothingFields = True}
instance FromJSON Admin where
    parseJSON = genericParseJSON defaultOptions{omitNothingFields = True}

-- | An 'Admin' with no extra libpq keyword, reaching the connection string's one server.
admin :: ConnString FilePath -> Admin
admin c = Admin c [] Nothing

{- | An 'Admin' reaching whichever member the 'MultiHost' selects (for
Patroni, @MultiHost.leader members@: the one accepting writes), as the
connection string's user, with its password file and database. The
connection string's server is not used.
-}
routedAdmin :: MultiHost -> ConnString FilePath -> Admin
routedAdmin m c = Admin c [] (Just m)

{- | An unrouted 'Admin' from a libpq connection string, keyword/value
(@host=db.internal port=5432 user=admin dbname=postgres sslmode=verify-full@)
or URI (@postgresql://admin\@db.internal:5432/postgres?sslmode=verify-full@),
and the path of the pre-provisioned file holding the admin's password.

@host@ and @user@ are required (libpq would otherwise fall back to the local
socket and the local OS user, which depend on the machine the string is read
on), @port@ defaults to 5432 and @dbname@ to the user, as for libpq. Every
other keyword goes to 'admin_options' as given (libpq rejects an unknown one
when psql runs). A repeated keyword keeps its last value, as for libpq.

__Refused, so no secret ends up in a directive, argv or a report__: a
@password@, @sslpassword@ or @passfile@ keyword (or query parameter), a
password in a URI's user part, and a list of several hosts or ports (use
'routedAdmin'). The password goes in the file instead, read at @up@/@check@
as for every node here. The error text names the problem only, never any part
of the string, which may hold the very password it refuses.
-}
adminFromConninfo :: Text -> FilePath -> Either Text Admin
adminFromConninfo s passfile = do
    kvs <- parseConninfoText s
    let lastValue k = case [v | (k', v) <- kvs, k' == k] of
            [] -> Nothing
            vs -> Just (last vs)
        required k = case lastValue k of
            Just v | not (Text.null v) -> Right v
            _ -> Left ("the connection string has no " <> k)
    case [k | (k, _) <- kvs, Text.toLower k `elem` refusedConninfoKeywords] of
        [] -> pure ()
        (k : _) -> Left (refusedSecret (Text.toLower k))
    host <- required "host"
    user <- required "user"
    port <- maybe (Right 5432) portNumber (lastValue "port")
    if Text.any (== ',') host then Left severalHosts else pure ()
    let opts = [(k, v) | (k, v) <- kvs, k `notElem` ["host", "port", "user", "dbname"]]
    pure (Admin (ConnString (Server host port) (User user) passfile (Database (maybe user id (lastValue "dbname")))) opts Nothing)
  where
    portNumber p
        | not (Text.null p) && Text.length p <= 5 && Text.all (\c -> c >= '0' && c <= '9') p && n >= 1 && n <= 65535 = Right n
        | Text.any (== ',') p = Left severalHosts
        | otherwise = Left "the connection string's port is not a port number"
      where
        n = read (Text.unpack p) :: Int
    severalHosts = "the connection string names several hosts or ports; give one server"

-- | The refusal of a secret-bearing keyword: names the keyword, never its value.
refusedSecret :: Text -> Text
refusedSecret k = "the connection string may not carry " <> k <> "; give the admin's password in a file instead"

-- | Keywords 'adminFromConninfo' refuses, compared in lower case.
refusedConninfoKeywords :: [Text]
refusedConninfoKeywords = ["password", "sslpassword", "passfile"]

{- | The keyword/value pairs of a libpq connection string, in order, a URI's
parts first (@user@, @host@, @port@, @dbname@) then its query parameters. A
URI's user part with a password is refused (as the keyword @password@). The
error text never quotes the input.
-}
parseConninfoText :: Text -> Either Text [(Text, Text)]
parseConninfoText s
    | Just rest <- Text.stripPrefix "postgresql://" s = parseConninfoUri rest
    | Just rest <- Text.stripPrefix "postgres://" s = parseConninfoUri rest
    | otherwise = keywordValues (Text.unpack s)
  where
    keywordValues :: String -> Either Text [(Text, Text)]
    keywordValues str = case dropWhile isSpaceC str of
        [] -> Right []
        cs -> do
            let (k, afterK) = break (\c -> isSpaceC c || c == '=') cs
            if null k then Left "the connection string has a value with no keyword" else pure ()
            afterEq <- case dropWhile isSpaceC afterK of
                ('=' : r) -> Right (dropWhile isSpaceC r)
                _ -> Left "the connection string has a keyword with no '='"
            (v, rest) <- value afterEq
            ((Text.pack k, Text.pack v) :) <$> keywordValues rest
    value :: String -> Either Text (String, String)
    value ('\'' : r) = quoted r
    value r = Right (unquoted r)
    quoted :: String -> Either Text (String, String)
    quoted ('\\' : c : r) = (\(v, rest) -> (c : v, rest)) <$> quoted r
    quoted ('\'' : r) = Right ("", r)
    quoted (c : r) = (\(v, rest) -> (c : v, rest)) <$> quoted r
    quoted [] = Left "the connection string has an unterminated quoted value"
    unquoted :: String -> (String, String)
    unquoted ('\\' : c : r) = let (v, rest) = unquoted r in (c : v, rest)
    unquoted (c : r) | not (isSpaceC c) = let (v, rest) = unquoted r in (c : v, rest)
    unquoted r = ("", r)
    isSpaceC c = c == ' ' || c == '\t' || c == '\n' || c == '\r' || c == '\f' || c == '\v'

parseConninfoUri :: Text -> Either Text [(Text, Text)]
parseConninfoUri rest = do
    let (main, query) = Text.breakOn "?" rest
        (authority, path) = Text.breakOn "/" main
        (userinfo, hostport) = case Text.breakOnEnd "@" authority of
            ("", hp) -> ("", hp)
            (ui, hp) -> (Text.dropEnd 1 ui, hp)
    if Text.any (== ':') userinfo then Left (refusedSecret "password") else pure ()
    user <- pct userinfo
    (hostRaw, portRaw) <- case Text.uncons hostport of
        Just ('[', r) -> case Text.breakOn "]" r of
            (_, "") -> Left "the connection string has an unterminated [host]"
            (h, afterB) -> case Text.drop 1 afterB of
                "" -> Right (h, "")
                t | Just p <- Text.stripPrefix ":" t -> Right (h, p)
                _ -> Left "the connection string has text after its [host]"
        _ -> let (h, p) = Text.breakOn ":" hostport in Right (h, Text.drop 1 p)
    host <- pct hostRaw
    port <- pct portRaw
    db <- pct (Text.drop 1 path)
    params <- traverse param (filter (not . Text.null) (Text.splitOn "&" (Text.drop 1 query)))
    pure $
        [("user", user) | not (Text.null user)]
            <> [("host", host) | not (Text.null host)]
            <> [("port", port) | not (Text.null port)]
            <> [("dbname", db) | not (Text.null db)]
            <> params
  where
    param kv = case Text.breakOn "=" kv of
        (_, "") -> Left "the connection string has a query parameter with no '='"
        (k, v) -> (,) <$> pct k <*> pct (Text.drop 1 v)
    pct :: Text -> Either Text Text
    pct t = do
        bytes <- go (ByteString.unpack (Text.encodeUtf8 t))
        either (const (Left "the connection string's percent-encoding is not UTF-8")) Right (Text.decodeUtf8' (ByteString.pack bytes))
      where
        go (37 : a : b : r) | Just x <- hex a, Just y <- hex b = ((x * 16 + y) :) <$> go r
        go (37 : _) = Left "the connection string has a bad percent-encoding"
        go (c : r) = (c :) <$> go r
        go [] = Right []
        hex c
            | c >= 48 && c <= 57 = Just (c - 48)
            | c >= 97 && c <= 102 = Just (c - 87)
            | c >= 65 && c <= 70 = Just (c - 55)
            | otherwise = Nothing

-- | Why this admin's connection string cannot be rendered; empty for an unrouted one.
adminProblems :: Admin -> [Text]
adminProblems a = maybe [] multiHostProblems a.admin_routing

{- | The effect site a node is keyed on: the @(host, port)@ of an unrouted
admin (the key every existing declaration has), or the routed endpoint's
'siteText'.
-}
atSite :: Admin -> ((Text, Port) -> r) -> (Text -> r) -> r
atSite a direct routed = maybe (direct (adminHost a, adminPort a)) (routed . siteText) a.admin_routing

adminHost :: Admin -> Text
adminHost a = a.admin_conn.connstring_server.serverHost

adminPort :: Admin -> Port
adminPort a = a.admin_conn.connstring_server.serverPort

-- | @host:port@, or the members and target of a routed admin, for @help@.
adminSite :: Admin -> Text
adminSite a = atSite a (\(h, p) -> h <> ":" <> Text.pack (show p)) id

{- | The libpq keyword/value connection string: the extra options first (but
never a @password@), then host, port, user and dbname, so the declared ones
win (libpq keeps the last of a repeated keyword). A routed admin's host and
port are the members' lists, followed by its @target_session_attrs@.
-}
conninfo :: Admin -> Text
conninfo a =
    Text.unwords
        [ k <> "=" <> quoteConnValue v
        | (k, v) <-
            filter ((/= "password") . Text.toLower . fst) a.admin_options
                <> maybe
                    [ ("host", adminHost a)
                    , ("port", Text.pack (show (adminPort a)))
                    ]
                    conninfoPairs
                    a.admin_routing
                <> [ ("user", a.admin_conn.connstring_user.userRole)
                   , ("dbname", a.admin_conn.connstring_db.getDatabase)
                   ]
        ]

-- | A conninfo value: single-quoted, with @\\@ and @'@ backslash-escaped.
quoteConnValue :: Text -> Text
quoteConnValue v = "'" <> Text.replace "'" "\\'" (Text.replace "\\" "\\\\" v) <> "'"

-------------------------------------------------------------------------------

-- | What one admin statement is; the argv is the same for all of them.
data RemoteStatement
    = RemoteCreateDB DatabaseName
    | RemoteCreateRole RoleName
    | RemoteCreateGroupRole RoleName
    | RemoteAddMember RoleName RoleName
    | RemoteGrantOn AccessRight
    | RemoteTemplateStep DatabaseName
    | RemoteCloneFrom Clone
    | RemoteDropCloneOf DatabaseName

{- | The bash wrapper: reads the password up to a NUL into @PGPASSWORD@,
then @exec@s psql on the rest of stdin. @-X@ so no @.psqlrc@ turns on
@ECHO@; @-w@ so it never prompts; @VERBOSITY=terse@ so an error does not
quote the statement; @ON_ERROR_STOP@ because a script read from stdin
otherwise exits 0 after an error.
-}
psqlRemoteRun :: Admin -> Command "psql" RemoteStatement
psqlRemoteRun a = Command (const (psqlRemoteProcess a ["-q", "-v", "ON_ERROR_STOP=1", "-v", "VERBOSITY=terse"]))

{- | 'psqlRemoteRun' without @ON_ERROR_STOP@, for a caller's migration file:
psql carries on past a failing statement and exits 0, as the local
'Salmon.Builtin.Nodes.Postgres.adminScript' and @userScript@ (@psql -f FILE@)
do, so a file behaves the same whichever way it is applied. A connection or
authentication failure still exits non-zero. Every statement salmon writes
itself keeps 'psqlRemoteRun'.
-}
psqlRemoteScriptRun :: Admin -> Command "psql" RemoteStatement
psqlRemoteScriptRun a = Command (const (psqlRemoteProcess a ["-q", "-v", "VERBOSITY=terse"]))

psqlRemoteProcess :: Admin -> [String] -> CreateProcess
psqlRemoteProcess a extra =
    proc
        "bash"
        ( [ "-c"
          , "IFS= read -r -d '' PGPASSWORD || true; export PGPASSWORD; exec psql \"$@\""
          , "psql"
          , "-X"
          , "-w"
          ]
            <> extra
            <> ["-d", Text.unpack (conninfo a), "-f", "-"]
        )

-- | The admin's password, a NUL, then the script.
adminStdin :: Password -> Text -> ByteString.ByteString
adminStdin pass sql = Text.encodeUtf8 pass.revealPassword <> "\0" <> Text.encodeUtf8 sql

readAdminPassword :: Admin -> IO Password
readAdminPassword a = readPassword a.admin_conn.connstring_user_pass

{- | One query, unaligned and tuples-only, fields separated by @|@. 'Left'
when the password file cannot be read or psql fails (server unreachable,
authentication refused, a permission missing), which the checks read as
'Unknown'.
-}
remoteQuery :: Admin -> Text -> IO (Either Text Text)
remoteQuery a sql
    | not (null (adminProblems a)) = pure (Left (Text.intercalate "; " (adminProblems a)))
    | otherwise = do
        pass <- try (readAdminPassword a) :: IO (Either IOException Password)
        case pass of
            Left _ -> pure (Left "the admin password file cannot be read")
            Right p -> do
                (code, out, err) <- readCreateProcessWithExitCode (psqlRemoteProcess a ["-tA", "-F", "|", "-v", "ON_ERROR_STOP=1"]) (adminStdin p sql)
                pure $ case code of
                    ExitSuccess -> Right (Text.decodeUtf8With TextError.lenientDecode out)
                    ExitFailure _ -> Left (Text.decodeUtf8With TextError.lenientDecode err)

-- | Runs a statement at @up@: reads the admin password then, and sends it with the script.
upWith :: Admin -> IO Text -> (ByteString.ByteString -> Reporter Binary.Report -> IO ()) -> Reporter Binary.Report -> IO ()
upWith a mkSql run r = do
    case adminProblems a of
        [] -> pure ()
        ps -> ioError (userError (Text.unpack (Text.intercalate "; " ps)))
    pass <- readAdminPassword a
    sql <- mkSql
    run (adminStdin pass sql) r

-- | @Success@ when the query returns a row, else this 'Failure'.
existsCheck :: Admin -> Text -> Text -> IO CheckResult
existsCheck a sql missing = either (const Unknown) (interpretExists missing) <$> remoteQuery a sql

interpretExists :: Text -> Text -> CheckResult
interpretExists missing out
    | Text.null (Text.strip out) = Failure missing
    | otherwise = Success

-------------------------------------------------------------------------------
-- database

{- | A database, created if missing. @CREATE DATABASE@ cannot run in a
transaction or a @DO@ block, so the check-then-act is psql's own: a
@SELECT@ yields the statement only when the database is absent, and
@\\gexec@ runs what it yields. The check asks @pg_database@.
-}
remoteDatabase :: Reporter Report -> Track' (Binary "psql") -> Admin -> Database -> Op
remoteDatabase r psql a db =
    withBinaryStdinAtUp psql (psqlRemoteRun a) (RemoteCreateDB name) $ \up ->
        op "pg-remote-database" nodeps $ \actions ->
            actions
                { ref = databaseRef a name
                , help = Text.unwords ["create db", name, "at", adminSite a]
                , check = existsCheck a (databaseExistsSql name) ("database " <> name <> " does not exist")
                , up = upWith a (pure (createDatabaseSql name)) up r'
                }
  where
    name = db.getDatabase
    r' = contramap (RemoteCreateDatabase name) r

{- | The effect site of a database reached through this admin:
'remoteDatabase', 'remoteCloneDatabase' and
"SreBox.PostgresTemplate".@remoteTemplate@ share it, as their local
counterparts 'Salmon.Builtin.Nodes.Postgres.database' (through the default
invoker), 'Salmon.Builtin.Nodes.Postgres.cloneDatabase' and @template@ share
'Salmon.Builtin.Nodes.Postgres.cloneSiteRef', so declaring two of them under
one name is a collision the fold reports.
-}
databaseRef :: Admin -> DatabaseName -> Ref
databaseRef a name = atSite a (\(h, p) -> mkRef "pg-remote-db" (h, p, name)) (\site -> mkRef "pg-remote-db" (site, name))

databaseExistsSql :: DatabaseName -> Text
databaseExistsSql name = "SELECT 1 FROM pg_database WHERE datname = " <> quoteLiteral name <> ";\n"

createDatabaseSql :: DatabaseName -> Text
createDatabaseSql name =
    mconcat
        [ "SELECT "
        , quoteLiteral ("CREATE DATABASE " <> quoteIdent name)
        , " WHERE NOT EXISTS (SELECT FROM pg_database WHERE datname = "
        , quoteLiteral name
        , ") \\gexec\n"
        ]

-------------------------------------------------------------------------------
-- login roles

{- | A login role whose password is the content of a file, read at @check@
and @up@ time. As for the local @pg-user@, the @ALTER ROLE@ carries a
verifier computed here (SCRAM-SHA-256 or MD5, following the server's
@password_encryption@), not the password, unless the password is not pure
ASCII; the check reads @pg_authid@ through 'interpretRoleAuthRow'.

@pg_authid@ needs a superuser: on a managed server whose admin is not one
(Cloud SQL's @cloudsqlsuperuser@), the check is 'Unknown' and @up@ sets the
password again every pass, which leaves the same password in place.
-}
remoteUserPassFile :: Reporter Report -> Track' (Binary "psql") -> Admin -> File "passfile" -> User -> Op
remoteUserPassFile r psql a genpass u =
    withFile genpass $ \passfile ->
        remoteUserWith r psql a (readPassword passfile) u $ \actions ->
            actions{help = Text.unwords ["set user password for", u.userRole, "at", adminSite a, "from file at", Text.pack passfile]}

-- | 'remoteUserPassFile' with the password in the declaration.
remoteUser :: Reporter Report -> Track' (Binary "psql") -> Admin -> User -> Password -> Op
remoteUser r psql a u pwd =
    remoteUserWith r psql a (pure pwd) u $ \actions ->
        actions{help = Text.unwords ["create user", u.userRole, "at", adminSite a]}

remoteUserWith :: Reporter Report -> Track' (Binary "psql") -> Admin -> IO Password -> User -> (Extension -> Extension) -> Op
remoteUserWith r psql a readPass u amend =
    withBinaryStdinAtUp psql (psqlRemoteRun a) (RemoteCreateRole name) $ \up ->
        op "pg-remote-user" nodeps $ \actions ->
            amend
                actions
                    { ref = atSite a (\(h, p) -> mkRef "pg-remote-user" (h, p, name)) (\site -> mkRef "pg-remote-user" (site, name))
                    , check = remoteCheckUserPassword a name readPass
                    , up = upWith a (loginRoleSqlAtUp name =<< readPass) up r'
                    }
  where
    name = u.userRole
    r' = contramap (RemoteCreateUser name) r

-- | 'remoteLoginRoleSql' with a fresh salt.
loginRoleSqlAtUp :: RoleName -> Password -> IO Text
loginRoleSqlAtUp name pass = do
    salt <- Random.getRandomBytes scramSaltBytes
    pure (remoteLoginRoleSql salt name pass)

-- | The local @pg-user@ check, through the admin connection.
remoteCheckUserPassword :: Admin -> RoleName -> IO Password -> IO CheckResult
remoteCheckUserPassword a name readPass = do
    pass <- try readPass :: IO (Either IOException Password)
    case pass of
        Left _ -> pure Unknown
        Right pwd -> either (const Unknown) (interpretRoleAuthRow name pwd) <$> remoteQuery a (roleAuthSql name <> ";\n")

{- | Create the role if missing, then set its password either way (a role
that exists with another password has drifted). The local nodes' script
with quoted identifiers and a 'dollarQuote'd @DO@ body.
-}
remoteLoginRoleSql :: ByteString.ByteString -> RoleName -> Password -> Text
remoteLoginRoleSql salt name pass =
    createRoleIfMissingSql name "LOGIN" <> setPassword
  where
    alterWith secret = "ALTER ROLE " <> quoteIdent name <> " WITH LOGIN PASSWORD " <> quoteLiteral secret <> ";\n"
    setPassword
        | Text.all isAscii pass.revealPassword =
            mconcat
                [ "SELECT current_setting('password_encryption') IN ('md5', 'on') AS salmon_md5 \\gset\n"
                , "\\if :salmon_md5\n"
                , alterWith (md5Verifier name pass)
                , "\\else\n"
                , alterWith (scramVerifier scramIterations salt pass)
                , "\\endif\n"
                ]
        | otherwise = alterWith pass.revealPassword

createRoleIfMissingSql :: RoleName -> Text -> Text
createRoleIfMissingSql name attrs =
    "DO "
        <> dollarQuote
            ( mconcat
                [ " BEGIN IF NOT EXISTS (SELECT FROM pg_roles WHERE rolname = "
                , quoteLiteral name
                , ") THEN CREATE ROLE "
                , quoteIdent name
                , attrs'
                , "; END IF; END "
                ]
            )
        <> ";\n"
  where
    attrs' = if Text.null attrs then "" else " WITH " <> attrs

-------------------------------------------------------------------------------
-- groups

-- | A role without login, created if missing; the check asks @pg_roles@.
remoteGroup :: Reporter Report -> Track' (Binary "psql") -> Admin -> Group -> Op
remoteGroup r psql a g =
    withBinaryStdinAtUp psql (psqlRemoteRun a) (RemoteCreateGroupRole name) $ \up ->
        op "pg-remote-group" nodeps $ \actions ->
            actions
                { ref = atSite a (\(h, p) -> mkRef "pg-remote-group" (h, p, name)) (\site -> mkRef "pg-remote-group" (site, name))
                , help = Text.unwords ["creates group", name, "at", adminSite a]
                , check = existsCheck a (roleExistsSql name) ("role " <> name <> " does not exist")
                , up = upWith a (pure (createRoleIfMissingSql name "")) up r'
                }
  where
    name = g.groupRole
    r' = contramap (RemoteCreateGroup name) r

roleExistsSql :: RoleName -> Text
roleExistsSql name = "SELECT 1 FROM pg_roles WHERE rolname = " <> quoteLiteral name <> ";\n"

-- | @GRANT group TO member@ (idempotent); the check asks @pg_auth_members@.
remoteGroupMember :: Reporter Report -> Track' (Binary "psql") -> Admin -> Group -> Track' Role -> Role -> Op
remoteGroupMember r psql a g role u =
    withBinaryStdinAtUp psql (psqlRemoteRun a) (RemoteAddMember g.groupRole member) $ \up ->
        op "pg-remote-member" (deps [remoteGroup r psql a g, run role u]) $ \actions ->
            actions
                { ref = atSite a (\(h, p) -> mkRef "pg-remote-member" (h, p, g.groupRole, member)) (\site -> mkRef "pg-remote-member" (site, g.groupRole, member))
                , help = Text.unwords ["add", member, "to", g.groupRole, "at", adminSite a]
                , check = existsCheck a (membershipSql g.groupRole member) (member <> " is not a member of " <> g.groupRole)
                , up = upWith a (pure (addMemberSql g.groupRole member)) up r'
                }
  where
    member = roleName u
    r' = contramap (RemoteGroupMembership g.groupRole member) r

addMemberSql :: RoleName -> RoleName -> Text
addMemberSql g u = "GRANT " <> quoteIdent g <> " TO " <> quoteIdent u <> ";\n"

membershipSql :: RoleName -> RoleName -> Text
membershipSql g u =
    mconcat
        [ "SELECT 1 FROM pg_auth_members m JOIN pg_roles g ON g.oid = m.roleid JOIN pg_roles u ON u.oid = m.member WHERE g.rolname = "
        , quoteLiteral g
        , " AND u.rolname = "
        , quoteLiteral u
        , ";\n"
        ]

-------------------------------------------------------------------------------
-- grants

{- | @GRANT rights ON DATABASE d TO role@ (idempotent). The check reads the
database's ACL for privileges granted to the role by name, not
@has_database_privilege@, which also answers yes for what @PUBLIC@ holds
(@CONNECT@, by default): the declared effect is an explicit grant.

No rights: nothing to do, @Success@.
-}
remoteGrant :: Reporter Report -> Track' (Binary "psql") -> Admin -> Track' Database -> Track' Role -> AccessRight -> Op
remoteGrant r psql a mkdb role acl =
    withBinaryStdinAtUp psql (psqlRemoteRun a) (RemoteGrantOn acl) $ \up ->
        op "pg-remote-grant" (deps [run mkdb acl.access_database, run role acl.access_role]) $ \actions ->
            actions
                { ref = atSite a (\(h, p) -> mkRef "pg-remote-grant" (h, p, dbname, grantee)) (\site -> mkRef "pg-remote-grant" (site, dbname, grantee))
                , help = Text.unwords ["grant", rightsText acl.access_rights, "on", dbname, "to", grantee, "at", adminSite a]
                , check =
                    if null acl.access_rights
                        then pure Success
                        else either (const Unknown) (interpretGrantRows acl) <$> remoteQuery a (grantedSql dbname grantee)
                , up = if null acl.access_rights then pure () else upWith a (pure (grantSql acl)) up r'
                }
  where
    dbname = acl.access_database.getDatabase
    grantee = roleName acl.access_role
    r' = contramap (RemoteGrant acl) r

renderRight :: PGRight -> Text
renderRight CREATE = "CREATE"
renderRight CONNECT = "CONNECT"

rightsText :: [PGRight] -> Text
rightsText = Text.intercalate "," . fmap renderRight

grantSql :: AccessRight -> Text
grantSql acl =
    mconcat
        [ "GRANT "
        , Text.intercalate ", " (fmap renderRight acl.access_rights)
        , " ON DATABASE "
        , quoteIdent acl.access_database.getDatabase
        , " TO "
        , quoteIdent (roleName acl.access_role)
        , ";\n"
        ]

-- | The privileges granted on the database to the role itself, one per row.
grantedSql :: DatabaseName -> RoleName -> Text
grantedSql d u =
    mconcat
        [ "SELECT a.privilege_type FROM pg_database d CROSS JOIN LATERAL aclexplode(d.datacl) a WHERE d.datname = "
        , quoteLiteral d
        , " AND a.grantee = (SELECT oid FROM pg_roles WHERE rolname = "
        , quoteLiteral u
        , ");\n"
        ]

-- | Every declared right among the rows: 'Success'; else a 'Failure' naming the first missing.
interpretGrantRows :: AccessRight -> Text -> CheckResult
interpretGrantRows acl out =
    case filter ((`notElem` held) . renderRight) acl.access_rights of
        [] -> Success
        (missing : _) ->
            Failure
                ( roleName acl.access_role
                    <> " lacks "
                    <> renderRight missing
                    <> " on database "
                    <> acl.access_database.getDatabase
                )
  where
    held = fmap Text.strip (Text.lines out)

-------------------------------------------------------------------------------
-- templates and clones

{- $remoteTemplates
The local template builtins ("Salmon.Builtin.Nodes.Postgres", /Template
databases/), through the admin connection: the same SQL, so the same
'Salmon.Builtin.Nodes.Postgres.templateMarker' and
'Salmon.Builtin.Nodes.Postgres.cloneMarker' guards in front of every drop and
adopt, and the same readings of the catalog. Only the way psql is reached
changes (the admin password on stdin, never in argv).

What the admin needs: a superuser does everything. A role with @CREATEDB@
only can build, lock and drop templates and clones it owns (PostgreSQL lets
a database's owner set @IS_TEMPLATE@, comment on it and drop it), but the
lock's @pg_terminate_backend@ refuses to evict another role's session unless
the admin holds @pg_signal_backend@, which then fails the lock. The admin
must not be connected to the database it drops ('admin_conn''s database is
normally @postgres@).
-}

-- | 'Salmon.Builtin.Nodes.Postgres.checkTemplate' through the admin connection.
remoteCheckTemplate :: Admin -> DatabaseName -> Text -> IO CheckResult
remoteCheckTemplate a name fp =
    either (const Unknown) (interpretTemplateRow name fp) <$> remoteQuery a (inspectTemplateSql name <> ";\n")

-- | 'Salmon.Builtin.Nodes.Postgres.checkClone' through the admin connection.
remoteCheckClone :: Admin -> DatabaseName -> IO CheckResult
remoteCheckClone a name =
    either (const Unknown) (interpretCloneRow name) <$> remoteQuery a (inspectCloneSql name <> ";\n")

{- | 'Salmon.Builtin.Nodes.Postgres.cloneDatabase' through the admin
connection: a database copied once from a template, marked
@salmon-clone:@; @up@ refuses to adopt, and a 'Discard' @down@ refuses to
drop, a database without that mark. Keyed by 'databaseRef'.
-}
remoteCloneDatabase :: Reporter Report -> Track' (Binary "psql") -> Admin -> Track' DatabaseName -> Retention -> Clone -> Op
remoteCloneDatabase r psql a mktemplate retention c =
    withBinaryStdinAtUp psql (psqlRemoteRun a) (RemoteCloneFrom c) $ \create ->
        withBinaryStdinAtUp psql (psqlRemoteRun a) (RemoteDropCloneOf name) $ \dropIt ->
            op "pg-remote-clone" (deps [run mktemplate c.clone_template]) $ \actions ->
                actions
                    { ref = databaseRef a name
                    , help = Text.unwords ["clone", name, "from template", c.clone_template, "at", adminSite a]
                    , notes = cloneNotes retention
                    , check = remoteCheckClone a name
                    , up = upWith a (pure (cloneDatabaseSql c)) create (contramap (RemoteCloneDatabase c) r)
                    , down = case retention of
                        Retain -> pure ()
                        Discard -> upWith a (pure (dropCloneSql name)) dropIt (contramap (RemoteDropClone name) r)
                    , -- a discarded clone's down drops it: not at shutdown
                      dynamics = case retention of
                        Retain -> []
                        Discard -> [keptAtShutdown]
                    }
  where
    name = c.clone_database

-- | 'remoteCloneDatabase' whose data outlives a teardown: an open PR's environment.
remoteRetainedClone :: Reporter Report -> Track' (Binary "psql") -> Admin -> Track' DatabaseName -> Clone -> Op
remoteRetainedClone r psql a mktemplate = remoteCloneDatabase r psql a mktemplate Retain

-- | 'remoteCloneDatabase' that goes with its teardown: a test fixture, or a PR's environment once merged.
remoteDisposableClone :: Reporter Report -> Track' (Binary "psql") -> Admin -> Track' DatabaseName -> Clone -> Op
remoteDisposableClone r psql a mktemplate = remoteCloneDatabase r psql a mktemplate Discard
