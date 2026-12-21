{- | The Postgres side of PgBouncer's @auth_query@ mode
("Salmon.Builtin.Nodes.PgBouncer".'PgBouncer.AuthQueryAuth'): the lookup
role pgbouncer logs in as, and the @SECURITY DEFINER@ function it calls to
read a user's SCRAM verifier.

Kept out of "Salmon.Builtin.Nodes.PgBouncer", which stays decoupled from
"Salmon.Builtin.Nodes.Postgres" (its upstreams may be somebody else's).
Both nodes talk to the cluster as the @postgres@ OS user, as the rest of
"Salmon.Builtin.Nodes.Postgres" does.

The function is the one thing here that reads @pg_authid@, so it is guarded
like the other Postgres objects salmon replaces: it carries a marker in its
comment ('lookupMarker'), and an existing function or schema without the
marker is refused, never adopted or replaced. It hands out as little as
pgbouncer needs:

* only SCRAM verifiers (@SCRAM-SHA-256$...@): an md5 hash is
  password-equivalent against an md5 hba line, a verifier is not (it cannot
  be replayed as a password);
* only for login roles that are not superusers and whose @VALID UNTIL@ has
  not passed: a superuser never logs in through the bouncer;
* @SET search_path = pg_catalog, pg_temp@ and every name qualified, as a
  @SECURITY DEFINER@ function must;
* @EXECUTE@ revoked from @PUBLIC@ and granted to the lookup role alone; the
  schema's @USAGE@ likewise.

It is owned by whoever creates it, the @postgres@ OS user's role (a
superuser, which reading @pg_authid@ needs).
-}
module Salmon.Builtin.Nodes.PgBouncer.AuthQuery where

import Control.Exception (Exception, throwIO)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text

import Salmon.Actions.UpDown (CheckResult (..))
import Salmon.Builtin.Extension
import Salmon.Builtin.Nodes.Binary (Binary, Invoker, withInvokerStdin)
import qualified Salmon.Builtin.Nodes.Binary as Binary
import Salmon.Builtin.Nodes.Filesystem (File (PreExisting))
import Salmon.Builtin.Nodes.PgBouncer (AuthQuery (..), plainIdentifier)
import Salmon.Builtin.Nodes.Postgres (
    DatabaseName,
    Port,
    PsqlBatch (..),
    Server,
    User (..),
    dollarQuote,
    keepDefaultNotes,
    postgresAdmin,
    postgresAdminRef,
    postgresQueries,
    psqlBatchIn,
    psqlQueryInAs,
    quoteIdent,
    quoteLiteral,
 )
import qualified Salmon.Builtin.Nodes.Postgres as Postgres
import Salmon.Op.KeptAtShutdown (keptAtShutdown)
import Salmon.Op.Ref
import Salmon.Op.Track
import Salmon.Reporter

-------------------------------------------------------------------------------

data Report
    = AQLookupFunction !DatabaseName !Binary.Report
    | AQDropLookupFunction !DatabaseName !Binary.Report
    deriving (Show)

newtype AuthQueryRefused = AuthQueryRefused Text
    deriving (Show)

instance Exception AuthQueryRefused

-- | The comment prefix on the function (and the schema) salmon made for pgbouncer's lookups.
lookupMarker :: Text
lookupMarker = "salmon-pgbouncer-auth-query:"

-------------------------------------------------------------------------------

{- | The lookup role: 'Postgres.userPassFile' for 'auth_query_user' with
'auth_query_password_file', the file the bouncer's auth file reads too. A
login role, not a superuser; its password is read at @up@\/@check@ time.
-}
lookupRole :: Reporter Postgres.Report -> Track' Server -> Track' (Binary "psql") -> Port -> AuthQuery -> Op
lookupRole r server psql port aq =
    Postgres.userPassFile r server psql port (PreExisting aq.auth_query_password_file) (User aq.auth_query_user)

{- | The lookup function in one database (each database pgbouncer runs the
query in: the one 'auth_query_dbname' names, or every database a client may
ask for), after the database and the lookup role.

The check: absent, unmarked, or different from what 'lookupFunctionSql'
makes (body, @SECURITY DEFINER@, @search_path@, @PUBLIC@'s @EXECUTE@, the
lookup role's) is a 'Failure' naming what differs; @up@ then replaces a
marked one and refuses an unmarked one. @down@ drops the function if it is
marked and refuses otherwise; the schema stays (it may hold other things,
and is created, never removed).
-}
lookupFunction :: Reporter Report -> Track' (Binary "psql") -> Port -> Track' DatabaseName -> Track' User -> DatabaseName -> AuthQuery -> Op
lookupFunction r psql = lookupFunctionAs r (postgresAdmin psql)

{- | 'lookupFunction' with its @psql@ (the batches and the check) run by
this 'Invoker' (see 'Postgres.postgresAdmin'). Its 'Ref' carries the
identity ('Postgres.postgresAdminRef', owner's decision of 2026-12-19); the
runs-as note only for another identity.
-}
lookupFunctionAs :: Reporter Report -> Invoker "psql" -> Port -> Track' DatabaseName -> Track' User -> DatabaseName -> AuthQuery -> Op
lookupFunctionAs r psql port mkdb mkrole db aq =
    keepDefaultNotes psql $
    withInvokerStdin psql (psqlBatchIn port db) PsqlBatch (Text.encodeUtf8 (lookupFunctionSql aq)) $ \apply ->
        withInvokerStdin psql (psqlBatchIn port db) PsqlBatch (Text.encodeUtf8 (dropLookupFunctionSql aq)) $ \dropIt ->
            op "pgbouncer-auth-query-function" (deps [run mkdb db, run mkrole (User aq.auth_query_user)]) $ \actions ->
                actions
                    { ref = postgresAdminRef psql "pgbouncer-auth-query-function" (port, db, aq.auth_query_schema, aq.auth_query_function)
                    , help = "pgbouncer auth_query function " <> qualifiedName aq <> " in " <> db
                    , notes =
                        [ "port " <> Text.pack (show port)
                        , "executable by " <> aq.auth_query_user <> " alone"
                        , "gives SCRAM verifiers of non-superuser login roles only"
                        ]
                    , check = checkLookupFunctionAs psql port db aq
                    , up = refuseNames >> apply (contramap (AQLookupFunction db) r)
                    , down = refuseNames >> dropIt (contramap (AQDropLookupFunction db) r)
                    , -- borderline, kept at shutdown too (owner's answer on #442)
                      dynamics = [keptAtShutdown]
                    }
  where
    refuseNames =
        case [n | n <- [aq.auth_query_user, aq.auth_query_schema, aq.auth_query_function], not (plainIdentifier n)] of
            [] -> pure ()
            bad -> throwIO (AuthQueryRefused ("pgbouncer auth_query: not plain lower-case identifiers: " <> Text.intercalate ", " bad))

qualifiedName :: AuthQuery -> Text
qualifiedName aq = aq.auth_query_schema <> "." <> aq.auth_query_function

-- | The function's signature, quoted, as @GRANT@\/@COMMENT@\/@DROP@ name it.
signature :: AuthQuery -> Text
signature aq = quoteIdent aq.auth_query_schema <> "." <> quoteIdent aq.auth_query_function <> "(text)"

{- | The function's body, as Postgres keeps it in @pg_proc.prosrc@ (the
check compares the two). Every name is qualified.
-}
lookupBody :: Text
lookupBody =
    Text.unwords
        [ "SELECT a.rolname::pg_catalog.text, a.rolpassword"
        , "FROM pg_catalog.pg_authid a"
        , "WHERE a.rolname = p_usename"
        , "AND a.rolcanlogin"
        , "AND NOT a.rolsuper"
        , "AND a.rolpassword LIKE 'SCRAM-SHA-256$%'"
        , "AND (a.rolvaliduntil IS NULL OR a.rolvaliduntil > pg_catalog.now())"
        ]

-- | The comment the function carries: the marker and the role it is for.
functionComment :: AuthQuery -> Text
functionComment aq = lookupMarker <> " pgbouncer lookups by " <> aq.auth_query_user

{- | The batch 'lookupFunction' sends, in one transaction: refuses an
unmarked schema or function of that name, creates the schema if missing,
then creates or replaces the function, marks both, and sets the grants.
-}
lookupFunctionSql :: AuthQuery -> Text
lookupFunctionSql aq =
    Text.unlines
        [ "BEGIN;"
        , refuseUnmarkedSql aq "replace"
        , "CREATE SCHEMA IF NOT EXISTS " <> schema <> ";"
        , "COMMENT ON SCHEMA " <> schema <> " IS " <> quoteLiteral (lookupMarker <> " pgbouncer auth_query") <> ";"
        , "REVOKE ALL ON SCHEMA " <> schema <> " FROM PUBLIC;"
        , "GRANT USAGE ON SCHEMA " <> schema <> " TO " <> role <> ";"
        , "CREATE OR REPLACE FUNCTION "
            <> quoteIdent aq.auth_query_schema
            <> "."
            <> quoteIdent aq.auth_query_function
            <> "(p_usename pg_catalog.text, OUT usename pg_catalog.text, OUT passwd pg_catalog.text)"
            <> " RETURNS SETOF record LANGUAGE sql STABLE SECURITY DEFINER SET search_path = pg_catalog, pg_temp AS "
            <> dollarQuote lookupBody
            <> ";"
        , "COMMENT ON FUNCTION " <> signature aq <> " IS " <> quoteLiteral (functionComment aq) <> ";"
        , "REVOKE ALL ON FUNCTION " <> signature aq <> " FROM PUBLIC;"
        , "GRANT EXECUTE ON FUNCTION " <> signature aq <> " TO " <> role <> ";"
        , "COMMIT;"
        ]
  where
    schema = quoteIdent aq.auth_query_schema
    role = quoteIdent aq.auth_query_user

-- | Drops the function if it is salmon's; refuses an unmarked one. The schema stays.
dropLookupFunctionSql :: AuthQuery -> Text
dropLookupFunctionSql aq =
    Text.unlines
        [ "BEGIN;"
        , refuseUnmarkedFunctionSql aq "drop"
        , "DROP FUNCTION IF EXISTS " <> signature aq <> ";"
        , "COMMIT;"
        ]

-- | Aborts the batch when a schema or a function of these names exists without 'lookupMarker'.
refuseUnmarkedSql :: AuthQuery -> Text -> Text
refuseUnmarkedSql aq verb =
    "DO "
        <> dollarQuote
            ( "BEGIN IF EXISTS (SELECT 1 FROM pg_catalog.pg_namespace n WHERE n.nspname = "
                <> quoteLiteral aq.auth_query_schema
                <> " AND coalesce(pg_catalog.obj_description(n.oid, 'pg_namespace'), '') NOT LIKE "
                <> quoteLiteral (lookupMarker <> "%")
                <> ") THEN RAISE EXCEPTION '%', "
                <> quoteLiteral ("refusing to use schema " <> aq.auth_query_schema <> ": salmon did not make it (no " <> lookupMarker <> " comment)")
                <> "; END IF; END"
            )
        <> ";\n"
        <> refuseUnmarkedFunctionSql aq verb

refuseUnmarkedFunctionSql :: AuthQuery -> Text -> Text
refuseUnmarkedFunctionSql aq verb =
    "DO "
        <> dollarQuote
            ( "BEGIN IF EXISTS (SELECT 1 FROM pg_catalog.pg_proc p JOIN pg_catalog.pg_namespace n ON n.oid = p.pronamespace WHERE n.nspname = "
                <> quoteLiteral aq.auth_query_schema
                <> " AND p.proname = "
                <> quoteLiteral aq.auth_query_function
                <> " AND coalesce(pg_catalog.obj_description(p.oid, 'pg_proc'), '') NOT LIKE "
                <> quoteLiteral (lookupMarker <> "%")
                <> ") THEN RAISE EXCEPTION '%', "
                <> quoteLiteral ("refusing to " <> verb <> " function " <> qualifiedName aq <> ": salmon did not make it (no " <> lookupMarker <> " comment)")
                <> "; END IF; END"
            )
        <> ";"

{- | One row per function of that name (normally one):
@COMMENT|BODY|SECDEF|PATH|PUBLIC|GRANTED@, the last five @t@ or @f@:
the body is 'lookupBody', it is @SECURITY DEFINER@, its @search_path@ is
pinned, @PUBLIC@ may execute it (a @NULL@ ACL means it may), the lookup
role may.
-}
inspectLookupFunctionSql :: AuthQuery -> Text
inspectLookupFunctionSql aq =
    Text.unwords
        [ "SELECT coalesce(pg_catalog.obj_description(p.oid, 'pg_proc'), '')"
        , "|| '|' || (p.prosrc = " <> quoteLiteral lookupBody <> ")::text"
        , "|| '|' || p.prosecdef::text"
        , "|| '|' || (coalesce(p.proconfig, '{}') = ARRAY['search_path=pg_catalog, pg_temp'])::text"
        , "|| '|' || (p.proacl IS NULL OR EXISTS (SELECT 1 FROM pg_catalog.aclexplode(p.proacl) x WHERE x.grantee = 0 AND x.privilege_type = 'EXECUTE'))::text"
        , "|| '|' || EXISTS (SELECT 1 FROM pg_catalog.aclexplode(p.proacl) x JOIN pg_catalog.pg_roles r ON r.oid = x.grantee WHERE r.rolname = " <> quoteLiteral aq.auth_query_user <> " AND x.privilege_type = 'EXECUTE')::text"
        , "FROM pg_catalog.pg_proc p JOIN pg_catalog.pg_namespace n ON n.oid = p.pronamespace"
        , "WHERE n.nspname = " <> quoteLiteral aq.auth_query_schema
        , "AND p.proname = " <> quoteLiteral aq.auth_query_function
        ]

checkLookupFunction :: Port -> DatabaseName -> AuthQuery -> IO CheckResult
checkLookupFunction = checkLookupFunctionAs postgresQueries

-- | 'checkLookupFunction' asking through this 'Invoker'.
checkLookupFunctionAs :: Invoker "psql" -> Port -> DatabaseName -> AuthQuery -> IO CheckResult
checkLookupFunctionAs inv port db aq =
    either (const Unknown) (interpretLookupFunction db aq) <$> psqlQueryInAs inv port db (inspectLookupFunctionSql aq)

-- | The verdict from 'inspectLookupFunctionSql''s output.
interpretLookupFunction :: DatabaseName -> AuthQuery -> Text -> CheckResult
interpretLookupFunction db aq out =
    case filter (not . Text.null) (fmap Text.strip (Text.lines out)) of
        [] -> Failure (name <> " does not exist in " <> db)
        [row] -> case Text.splitOn "|" row of
            [comment, body, secdef, path, public, granted]
                | not (lookupMarker `Text.isPrefixOf` comment) -> Failure (name <> " exists in " <> db <> " but salmon did not make it")
                | comment /= functionComment aq -> Failure (name <> " in " <> db <> " is for another lookup role")
                | body /= "true" -> Failure (name <> " in " <> db <> " has another body")
                | secdef /= "true" -> Failure (name <> " in " <> db <> " is not SECURITY DEFINER")
                | path /= "true" -> Failure (name <> " in " <> db <> " has another search_path")
                | public /= "false" -> Failure (name <> " in " <> db <> " is executable by PUBLIC")
                | granted /= "true" -> Failure (name <> " in " <> db <> " is not executable by " <> aq.auth_query_user)
                | otherwise -> Success
            _ -> Unknown
        _ -> Failure ("more than one function " <> name <> " in " <> db)
  where
    name = "function " <> qualifiedName aq
