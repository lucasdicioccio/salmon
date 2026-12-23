-- | Port of the `Salmon.Builtin.Nodes.Postgres` nodes the migrator uses:
-- | the Debian cluster, a database, a role with its password, ownership, a
-- | script as the admin or as a user, templates and clones. The SQL and the
-- | command lines are the Haskell module's, character for character.
module Salmon.Builtin.Nodes.Postgres
  ( Conn
  , Clone
  , Retention(..)
  , localCluster
  , database
  , userPassFile
  , databaseOwnership
  , grantNothing
  , adminScript
  , userScript
  , template
  , cloneDatabase
  ) where

import Prelude

import Data.Array as Array
import Data.Either (Either(..))
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.String as String
import Effect (Effect)
import Effect.Exception (throw, try)
import Salmon.Actions.UpDown (CheckResult(..))
import Salmon.Builtin.Drive (upTree)
import Salmon.Builtin.Extension (File, Op, deps, op, withFile)
import Salmon.Builtin.Nodes.Binary (Command, asPostgres, bash, exec, execTelling, output, proc, withStdin)
import Salmon.Builtin.Nodes.Debian.Package (deb)
import Salmon.Builtin.Nodes.Filesystem (dir, fileCopyFor, takeFileName, (</>))
import Salmon.Host as Host
import Salmon.Op.OpGraph (inject)
import Salmon.Op.Ref (Ref, mkRef)

port :: String
port = "5432"

-- | A user's connection to a database on the local server.
type Conn = { user :: String, passFile :: String, database :: String }

unwords :: Array String -> String
unwords = String.joinWith " "

unlines :: Array String -> String
unlines = String.joinWith "" <<< map (_ <> "\n")

psql :: Array String -> Command
psql arguments = asPostgres (proc "psql" ([ "-p", port ] <> arguments))

-- | A node that runs `psql` stands on the package that ships it.
withPsql :: Op -> Op
withPsql o = o `inject` deb "postgresql-client"

localCluster :: Op
localCluster =
  op "pg-server" (deps \_ -> [ deb "postgresql" ])
    _
      { help = "start pg cluster"
      , notes = [ "default server" ]
      , up = exec (bash "set -e; version=$(pg_lsclusters --no-header | awk '{print $1}' | sort -n | tail -n1); pg_ctlcluster \"$version\" main status >/dev/null || pg_ctlcluster \"$version\" main start")
      }
    `inject` deb "postgresql-common"

-- | A database, a template of it and a clone under its name are one site.
databaseSite :: String -> Ref
databaseSite name = mkRef "pg-db" (port <> "\n" <> name)

database :: String -> Op
database name = withPsql $ op "pg-database" (deps \_ -> [ localCluster ]) _
  { help = "create db " <> name
  , ref = databaseSite name
  , up = exec (asPostgres (bash ("psql -p " <> port <> " -tAc \"SELECT 1 FROM pg_database WHERE datname = '" <> name <> "'\" | grep -q 1 || psql -p " <> port <> " -c 'CREATE DATABASE " <> name <> "'")))
  }

-------------------------------------------------------------------------------
-- Roles

userPassFile :: File -> String -> Op
userPassFile passfile role = withFile passfile \path ->
  op "pg-user" (deps \_ -> [ localCluster, deb "postgresql-client" ]) _
    { help = unwords [ "set user password for", role, "from file at", path ]
    , ref = mkRef "pg-user" role
    , check = checkPassword role path
    , up = do
        password <- Host.readText path
        salt <- Host.randomSalt
        exec (withStdin (roleSql salt role password) (psql [ "-X", "-q", "-v", "ON_ERROR_STOP=1", "-v", "VERBOSITY=terse", "-f", "-" ]))
    }

-- | Create the role if missing and set its password, sending a verifier
-- | computed here rather than the password when it is ASCII.
roleSql :: String -> String -> String -> String
roleSql salt name password =
  "DO $$ BEGIN IF NOT EXISTS (SELECT FROM pg_roles WHERE rolname = '" <> name <> "') THEN CREATE ROLE " <> name <> " WITH LOGIN; END IF; END $$;\n"
    <> if Host.isAscii password then
        unlines
          [ "SELECT current_setting('password_encryption') IN ('md5', 'on') AS salmon_md5 \\gset"
          , "\\if :salmon_md5"
          , alterWith (md5Verifier name password)
          , "\\else"
          , alterWith (Host.scramVerifier 4096 salt password)
          , "\\endif"
          ]
      else unlines [ alterWith password ]
  where
  alterWith secret = "ALTER ROLE " <> name <> " WITH LOGIN PASSWORD " <> quoteLiteral secret <> ";"

md5Verifier :: String -> String -> String
md5Verifier name password = "md5" <> Host.md5Hex (password <> name)

checkPassword :: String -> String -> Effect CheckResult
checkPassword name path = do
  password <- try (Host.readText path)
  case password of
    Left _ -> pure Unknown
    Right p -> asked
      ("SELECT CASE WHEN rolcanlogin THEN 't' ELSE 'f' END, coalesce(rolpassword, '') FROM pg_authid WHERE rolname = " <> quoteLiteral name)
      (verdict p)
  where
  verdict password = case _ of
    Nothing -> Failure ("role " <> name <> " does not exist")
    Just row -> case Array.uncons (String.split (String.Pattern "|") row) of
      Just { head: "t", tail } -> case String.joinWith "|" tail of
        "" -> Failure ("role " <> name <> " has no password")
        verifier
          | String.take 3 verifier == "md5" -> known (if md5Verifier name password == verifier then 1 else 0)
          | otherwise -> known (Host.scramMatches verifier password)
      _ -> Failure ("role " <> name <> " cannot log in")
  known = case _ of
    1 -> Success
    0 -> Failure ("the password of role " <> name <> " is not the declared one")
    _ -> Unknown

-- | Ask one question as the admin: the first row, if any. `Unknown` when it
-- | could not be asked.
asked :: String -> (Maybe String -> CheckResult) -> Effect CheckResult
asked sql verdict = do
  done <- output (psql [ "-X", "-tA", "-F", "|", "-d", "postgres", "-c", sql ])
  pure
    if done.code /= 0 then Unknown
    else verdict (Array.head (Array.filter (_ /= "") (String.split (String.Pattern "\n") (String.trim done.out))))

databaseOwnership :: Op -> String -> String -> Op
databaseOwnership role db user = withPsql $ op "pg-member" (deps \_ -> [ role ]) _
  { help = unwords [ "grant", db, "ownership to", user ]
  , ref = mkRef "pg-ownership" (db <> "\n" <> user)
  , up = exec (psql [ "-c", unwords [ "ALTER DATABASE", db, "OWNER TO", user ] ])
  }

-- | The migrator grants its users no right on the database: `grant` with an
-- | empty list, a node with no effect.
grantNothing :: Op -> String -> Op
grantNothing roles user = withPsql $ op "pg-grant" (deps \_ -> [ roles ]) _
  { help = "grant " <> user
  , ref = mkRef "pg-grant" user
  }

-------------------------------------------------------------------------------
-- Scripts. As in Haskell, `psql -f` without ON_ERROR_STOP: a statement that
-- fails is not a failure of the node, only a line on standard error.

adminScriptDir :: String
adminScriptDir = "/opt/salmon/postgres/migrations/admin"

adminScriptCopyPath :: String -> String
adminScriptCopyPath path
  | String.take 1 path == "/" = adminScriptDir </> "absolute" </> Host.sha256Short (Host.utf8 path) </> takeFileName path
  | otherwise = adminScriptDir </> path

adminScript :: Op -> String -> File -> Op
adminScript setup db file = withFile file \path ->
  let
    copy = adminScriptCopyPath path
  in
    withPsql $ op "pg-admin-script"
      ( deps \_ ->
          [ setup
          , fileCopyFor { group: "postgres", mode: 416, modeText: "640" } path copy `inject` dir adminScriptDir
          ]
      )
      _
        { help = "runs pg script " <> path
        , ref = mkRef "pg-admin-script" path
        , up = execTelling (psql [ "-f", copy, db ])
        }

userScript :: Op -> Conn -> File -> Op
userScript setup conn file = withFile file \path ->
  op "pg-script" (deps \_ -> [ setup, deb "postgresql-client" ]) _
    { help = "runs pg script " <> path
    , ref = mkRef "pg-script" path
    , up = do
        password <- Host.readText conn.passFile
        execTelling $ withStdin password $ proc "bash"
          [ "-c"
          , "IFS= read -r -d '' PGPASSWORD || true; export PGPASSWORD; exec psql \"$@\" </dev/null"
          , "psql"
          , "postgresql://" <> conn.user <> "@127.0.0.1:" <> port <> "/" <> conn.database
          , "-f"
          , path
          ]
    }

-------------------------------------------------------------------------------
-- Templates and clones

quoteIdent :: String -> String
quoteIdent t = "\"" <> String.replaceAll (String.Pattern "\"") (String.Replacement "\"\"") t <> "\""

quoteLiteral :: String -> String
quoteLiteral t = "'" <> String.replaceAll (String.Pattern "'") (String.Replacement "''") t <> "'"

dollarQuote :: String -> String
dollarQuote body = go 0
  where
  go n =
    let
      tag = "$salmon" <> show n <> "$"
    in
      if String.contains (String.Pattern tag) body then go (n + 1) else tag <> body <> tag

templateMarker :: String
templateMarker = "salmon-template:"

cloneMarker :: String
cloneMarker = "salmon-clone:"

batch :: String -> Effect Unit
batch sql = exec (withStdin sql (psql [ "-X", "-q", "-v", "ON_ERROR_STOP=1", "-d", "postgres" ]))

refuseUnmarked :: String -> String -> String -> String
refuseUnmarked marker verb name = "DO " <> dollarQuote body <> ";\n"
  where
  body = unwords
    [ "BEGIN IF EXISTS (SELECT FROM pg_database WHERE datname =" <> quoteLiteral name
    , "AND coalesce(left(shobj_description(oid, 'pg_database'), " <> show (String.length marker) <> "), '') <>" <> quoteLiteral marker <> ")"
    , "THEN RAISE EXCEPTION '%'," <> quoteLiteral ("refusing to " <> verb <> " database " <> name <> ": salmon did not create it") <> ";"
    , "END IF; END"
    ]

unlockAndDrop :: String -> Array String
unlockAndDrop name =
  [ "SELECT format('ALTER DATABASE %I IS_TEMPLATE false', datname) FROM pg_database WHERE datname = " <> quoteLiteral name <> " \\gexec"
  , "DROP DATABASE IF EXISTS " <> quoteIdent name <> " WITH (FORCE);"
  ]

-- | A database built by `build` from inside this node's `up`, then locked.
template :: String -> String -> Op -> Op
template name fingerprint build = withPsql $ op "pg-template" (deps \_ -> [ localCluster ]) _
  { help = "builds template database " <> name
  , notes = [ "built from inputs " <> fingerprint, "rebuilt from nothing whenever the inputs change" ]
  , ref = databaseSite name
  , check = asked
      ("SELECT datistemplate, datallowconn, coalesce(shobj_description(oid, 'pg_database'), '') FROM pg_database WHERE datname = " <> quoteLiteral name)
      verdict
  , up = do
      batch $ refuseUnmarked templateMarker "replace" name <> unlines
        ( unlockAndDrop name <>
            [ "CREATE DATABASE " <> quoteIdent name <> ";"
            , "COMMENT ON DATABASE " <> quoteIdent name <> " IS " <> quoteLiteral (templateMarker <> "building") <> ";"
            ]
        )
      ok <- upTree build
      unless ok (throw ("building template " <> name <> " failed"))
      batch $ unlines
        [ "COMMENT ON DATABASE " <> quoteIdent name <> " IS " <> quoteLiteral (templateMarker <> fingerprint) <> ";"
        , "ALTER DATABASE " <> quoteIdent name <> " WITH IS_TEMPLATE true ALLOW_CONNECTIONS false;"
        , "SELECT pg_terminate_backend(pid) FROM pg_stat_activity WHERE datname = " <> quoteLiteral name <> " AND pid <> pg_backend_pid();"
        ]
  , down = batch (refuseUnmarked templateMarker "drop" name <> unlines (unlockAndDrop name))
  }
  where
  verdict = case _ of
    Nothing -> Failure ("template " <> name <> " does not exist")
    Just row -> case Array.uncons (String.split (String.Pattern "|") row) of
      Just { head: isTemplate, tail } ->
        judge isTemplate (fromMaybe "" (Array.head tail)) (String.joinWith "|" (Array.drop 1 tail))
      Nothing -> Unknown
  judge isTemplate allowed comment
    | String.take (String.length templateMarker) comment /= templateMarker = Failure (name <> " exists and salmon did not build it as a template")
    | comment == templateMarker <> "building" = Failure ("template " <> name <> " is half-built: a previous build did not finish")
    | comment /= templateMarker <> fingerprint = Failure ("template " <> name <> " was built from different inputs")
    | isTemplate /= "t" || allowed /= "f" = Failure ("template " <> name <> " is not locked")
    | otherwise = Success

data Retention = Retain | Discard

type Clone = { database :: String, template :: String, owner :: Maybe String }

cloneDatabase :: Retention -> Clone -> Op
cloneDatabase retention c = withPsql $ op "pg-clone" (deps \_ -> []) _
  { help = unwords [ "clone", c.database, "from template", c.template ]
  , notes =
      [ "copied once: rebuilding the template does not refresh it"
      , case retention of
          Retain -> "down keeps the database"
          Discard -> "down drops the database"
      ]
  , ref = databaseSite c.database
  , check = asked ("SELECT 'row:' || coalesce(shobj_description(oid, 'pg_database'), '') FROM pg_database WHERE datname = " <> quoteLiteral c.database) case _ of
      Nothing -> Failure ("database " <> c.database <> " does not exist")
      Just row
        | String.take (String.length cloneMarker + 4) row == "row:" <> cloneMarker -> Success
        | otherwise -> Failure (c.database <> " exists and salmon did not clone it")
  , up = batch $ refuseUnmarked cloneMarker "adopt" c.database <> unlines
      [ "SELECT " <> quoteLiteral create <> " WHERE NOT EXISTS (SELECT FROM pg_database WHERE datname = " <> quoteLiteral c.database <> ") \\gexec"
      , "COMMENT ON DATABASE " <> quoteIdent c.database <> " IS " <> quoteLiteral (cloneMarker <> c.template) <> ";"
      ]
  , down = case retention of
      Retain -> pure unit
      Discard -> batch (refuseUnmarked cloneMarker "drop" c.database <> unlines [ "DROP DATABASE IF EXISTS " <> quoteIdent c.database <> " WITH (FORCE);" ])
  }
  where
  create = unwords ([ "CREATE DATABASE", quoteIdent c.database, "TEMPLATE", quoteIdent c.template ] <> maybe [] (\o -> [ "OWNER", quoteIdent o ]) c.owner)
