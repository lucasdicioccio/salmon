{-# LANGUAGE OverloadedRecordDot #-}

module Migrator.Ops where

import qualified Data.ByteString as ByteString
import Data.Foldable (toList)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text

import Salmon.Builtin.Extension (Op, Track', deps, help, ignoreTrack, op, ref, up)
import Salmon.Builtin.Nodes.Binary (Binary, withBinaryStdinAtUp)
import qualified Salmon.Builtin.Migrations as Migrations
import qualified Salmon.Builtin.Nodes.Debian.OS as Debian
import Salmon.Builtin.Nodes.Filesystem as FS
import qualified Salmon.Builtin.Nodes.Postgres as Postgres
import qualified Salmon.Builtin.Nodes.Postgres.Remote as Remote
import qualified Salmon.Builtin.Nodes.Secrets as Secrets
import qualified SreBox.PostgresInit as PGInit
import qualified SreBox.PostgresMigrations as PGMigrate
import qualified SreBox.PostgresTemplate as PGTemplate
import System.FilePath (takeDirectory, (</>))

import Salmon.Op.G (G (..))
import Salmon.Op.OpGraph (inject, node)
import Salmon.Op.Ref (mkRef)
import Salmon.Op.Track (Track (..))
import Salmon.Reporter

loadMigrations :: FilePath -> FilePath -> IO (G PGMigrate.MigrationFile)
loadMigrations root tip =
    let reader =
            Migrations.addFilePrefix root $
                PGMigrate.defaultMigrationReader
     in G . fmap node <$> Migrations.loadMigrations reader tip

prepare ::
    FilePath ->
    FilePath ->
    Text ->
    Text ->
    [Text] ->
    FilePath ->
    IO PGMigrate.MigrationSetup
prepare root tip dbname migrateusername extrausernames passfile =
    PGMigrate.MigrationSetup
        <$> loadMigrations root tip
        <*> pure (Postgres.User migrateusername)
        <*> pure (Postgres.Database dbname)
        <*> pure passfile
        <*> pure [(Postgres.User u, passfileForUser u) | u <- extrausernames]
  where
    passfileForUser :: Text -> FilePath
    passfileForUser u = takeDirectory passfile </> (Text.unpack $ u <> ".pass")

migrateSuperUser :: PGMigrate.MigrationSetup -> Op
migrateSuperUser arg =
    runMigration
  where
    runMigration :: Op
    runMigration =
        PGMigrate.applyAdminScriptMigration
            reportPrint
            Debian.psql
            (Track $ PGInit.setupNakedPG reportPrint)
            arg

migrate :: PGMigrate.MigrationSetup -> Op
migrate arg =
    runMigration
  where
    initPg = Track (\connstring -> initdb connstring `inject` passfile connstring)

    -- The owner's password file is 'FS.Generated' by the same node as
    -- 'passfile', so the owner's role (created inside 'PGInit.setupPG', and
    -- reading that file) waits for it. Injected onto the 'initdb' node alone,
    -- it was a sibling of that role and nothing ordered the two: 'initdb'
    -- only groups the nodes doing the work. The injection is kept, it
    -- leaves that node's edges as they were.
    initdb :: Postgres.ConnString FilePath -> Op
    initdb ownerConnstring =
        PGInit.setupPG
            reportPrint
            ( PGInit.InitSetup
                ownerConnstring.connstring_db
                (ownerConnstring.connstring_user, FS.Generated extrapassfile ownerConnstring.connstring_user_pass)
                [(u, p, [], []) | (u, p) <- users]
                []
            )

    users :: [(Postgres.User, FS.File "passfile")]
    users = [(u, FS.Generated extrapassfile p) | (u, p) <- arg.setup_extra_users]

    passfile :: Postgres.ConnString FilePath -> Op
    passfile conn =
        Secrets.sharedSecretFile
            reportPrint
            Debian.openssl
            (Secrets.Secret Secrets.Hex 48 conn.connstring_user_pass)

    extrapassfile :: Track' FilePath
    extrapassfile = Track $ \path ->
        Secrets.sharedSecretFile
            reportPrint
            Debian.openssl
            (Secrets.Secret Secrets.Hex 48 path)

    runMigration :: Op
    runMigration =
        PGMigrate.applyUserScriptMigration
            reportPrint
            Debian.psql
            initPg
            arg

{- | The migrations of both sets, built into a template database.

Same two migration graphs, same order, same users as 'migrate' and
'migrateSuperUser' -- only walked from inside the template node, behind its
check, so that a template already built from these files is not touched at
all (see "SreBox.PostgresTemplate" for why it cannot be an ordinary
dependency).
-}
buildTemplate :: Text -> PGMigrate.MigrationSetup -> PGMigrate.MigrationSetup -> Op
buildTemplate fp superuser owner =
    PGTemplate.template
        reportPrint
        (Track $ Postgres.pgLocalCluster reportPrint Debian.postgres Debian.pg_ctlcluster)
        Debian.psql
        Postgres.localServer
        (PGTemplate.Template owner.setup_database.getDatabase fp)
        (migrate owner `inject` migrateSuperUser superuser)

{- | 'buildTemplate' at a server reached through the admin's connection
string ("SreBox.PostgresTemplate".@remoteTemplate@), for @config template
--conninfo@.

The nested build mirrors the local one, every statement over libpq:

1. the superuser migrations, as the admin, connected to the template
   database (the local build runs them as the @postgres@ OS user);
2. the owner role and each extra user, their passwords generated where the
   graph runs into the same files as the local build ('passfileForUser'),
   set through the admin;
3. the template database given to the owner, as the local @pg-db-ownership@
   (an admin that is not a superuser grants itself the owner first, see
   'ownershipSql');
4. the owner migrations, as the owner, connected to the template database,
   every one of them after steps 2 and 3.

Every connection takes the admin's server and extra libpq keywords
(@sslmode@...). Each migration file is read at @up@ and sent on psql's stdin
without @ON_ERROR_STOP@ ('Remote.psqlRemoteScriptRun'), as the local build
runs it (@psql -f FILE@): a failing statement is reported on stderr and the
rest of the file still runs. The statements salmon writes itself (roles,
ownership, the template's own steps) still stop at their first error. The
tools are parameters so a test can run the graph without @apt@.
-}
remoteBuildTemplate :: Track' (Binary "psql") -> Track' (Binary "openssl") -> Remote.Admin -> Text -> PGMigrate.MigrationSetup -> PGMigrate.MigrationSetup -> Op
remoteBuildTemplate psql openssl a fp superuser owner =
    PGTemplate.remoteTemplate reportPrint psql a (PGTemplate.Template db fp) build
  where
    db = owner.setup_database.getDatabase
    atTemplate = a{Remote.admin_conn = (Remote.admin_conn a){Postgres.connstring_db = owner.setup_database}}
    asOwner = atTemplate{Remote.admin_conn = (Remote.admin_conn atTemplate){Postgres.connstring_user = owner.setup_user, Postgres.connstring_user_pass = owner.setup_tmp_secret_path}}

    build = ownerMigrations
    superuserMigrations = remoteMigrations psql atTemplate Nothing superuser
    ownerMigrations = remoteMigrations psql asOwner (Just prerequisites) owner

    prerequisites =
        op "migrator-remote-prerequisites" (deps ((ownership `inject` (ownerRole `inject` superuserMigrations)) : [r `inject` superuserMigrations | r <- extraRoles])) $ \actions ->
            actions{ref = mkRef "migrator-remote-prerequisites" (Remote.adminSite a, db)}

    role (u, path) = Remote.remoteUserPassFile reportPrint psql a (FS.Generated generated path) u
    ownerRole = role (owner.setup_user, owner.setup_tmp_secret_path)
    extraRoles = fmap role owner.setup_extra_users
    generated = Track $ \path -> Secrets.sharedSecretFile reportPrint openssl (Secrets.Secret Secrets.Hex 48 path)

    ownership =
        withBinaryStdinAtUp psql (Remote.psqlRemoteRun a) (Remote.RemoteTemplateStep db) $ \batch ->
            op "pg-remote-db-owner" (deps [ownerRole]) $ \actions ->
                actions
                    { ref = mkRef "pg-remote-db-owner" (Remote.adminSite a, db)
                    , help = Text.unwords ["gives database", db, "to", owner.setup_user.userRole, "at", Remote.adminSite a]
                    , up = Remote.upWith a (pure (ownershipSql db owner.setup_user.userRole)) batch (contramap (Remote.RemoteTemplateBatch db) reportPrint)
                    }

{- | Gives the template database to its owner, through an admin that may not
be a superuser (a managed server's @CREATEDB CREATEROLE@ admin).

On PostgreSQL 16, @OWNER TO@ needs the admin to be able to @SET ROLE@ to the
owner, and everything salmon does to the template afterwards (stamp and
lock it, drop it to rebuild or on @down@, a clone @OWNER@ it) needs the
owner's privileges, i.e. a membership that inherits. A @CREATEROLE@ admin
that created the owner holds only the @ADMIN@ option on it (unless the
server's @createrole_self_grant@ says otherwise), so when the admin is not a
superuser and lacks either, it grants the owner to itself first: a plain
@GRANT owner TO CURRENT_USER@, with @SET@ and @INHERIT@ (the admin's own
@INHERIT@ attribute) by default, the syntax every supported version takes.
The grant is left in place: the template stays the owner's, and the next
rebuild or teardown needs it again. Nothing is granted to a superuser, or to
an admin that already has both, so their statements are the same as before
but for the one query that asks. @SET@ is only asked from 16 on, where it
exists (@CASE@ keeps older servers from evaluating it).

An admin without @ADMIN@ on the owner (a role it did not create) cannot
grant it; it never gets here, its @ALTER ROLE@ for the owner's password is
refused first (@permission denied to alter role@).
-}
ownershipSql :: Postgres.DatabaseName -> Postgres.RoleName -> Text
ownershipSql db role =
    mconcat
        [ "SELECT NOT r.rolsuper AND NOT (pg_has_role(current_user, "
        , Postgres.quoteLiteral role
        , ", 'USAGE') AND CASE WHEN current_setting('server_version_num')::int < 160000 THEN true ELSE pg_has_role(current_user, "
        , Postgres.quoteLiteral role
        , ", 'SET') END) AS salmon_grant_owner FROM pg_roles r WHERE r.rolname = current_user \\gset\n"
        , "\\if :salmon_grant_owner\n"
        , "GRANT " <> Postgres.quoteIdent role <> " TO CURRENT_USER;\n"
        , "\\endif\n"
        , "ALTER DATABASE " <> Postgres.quoteIdent db <> " OWNER TO " <> Postgres.quoteIdent role <> ";\n"
        ]

{- | A migration graph applied through an admin's connection: each file read
at @up@ and sent on psql's stdin, after @prereq@ when there is one. Not
stopped at a file's first error, as the local migrations are not.
-}
remoteMigrations :: Track' (Binary "psql") -> Remote.Admin -> Maybe Op -> PGMigrate.MigrationSetup -> Op
remoteMigrations psql a prereq setup =
    PGMigrate.migrateG reportPrint psql (PGMigrate.MigrateWith script) setup.setup_migration
  where
    db = (Remote.admin_conn a).connstring_db.getDatabase
    role = (Remote.admin_conn a).connstring_user.userRole
    script :: PGMigrate.MigrationFile -> Op
    script m =
        withBinaryStdinAtUp psql (Remote.psqlRemoteScriptRun a) (Remote.RemoteTemplateStep db) $ \batch ->
            op "pg-remote-script" (deps (toList prereq)) $ \actions ->
                actions
                    { ref = mkRef "pg-remote-script" (Remote.adminSite a, role, db, m.path)
                    , help = Text.unwords ["runs pg script", Text.pack m.path, "as", role, "in", db, "at", Remote.adminSite a]
                    , up = Remote.upWith a (Text.decodeUtf8 <$> ByteString.readFile m.path) batch (contramap (Remote.RemoteTemplateBatch db) reportPrint)
                    }

{- | 'cloneOp' at a server reached through the admin's connection string,
for @config clone --conninfo@. The same guards: it refuses to adopt, and a
'Postgres.Discard' @down@ refuses to drop, a database it did not clone.
-}
remoteCloneOp :: Track' (Binary "psql") -> Remote.Admin -> Postgres.Retention -> Postgres.Clone -> Op
remoteCloneOp psql a =
    Remote.remoteCloneDatabase reportPrint psql a ignoreTrack

{- | What a template is built from: every migration file's path and contents,
each set tagged so moving a file from one to the other counts as a change,
plus the database and roles, which end up baked into the template's
ownership and grants.
-}
{- | Copies a preview environment's database from a template already built
by 'buildTemplate' / @salmon-migrator template@ on this same cluster.

The template is named, not tracked: this binary has no graph position for
"the template got built", only a name it trusts is already there (an
already-run @template@ invocation, out of band -- see 'Salmon.Builtin.Extension.ignoreTrack').
'Postgres.cloneDatabase' refuses to run against a database it did not
itself create as a clone, so this is safe to re-run.
-}
cloneOp :: Postgres.Retention -> Postgres.Clone -> Op
cloneOp retention c =
    Postgres.cloneDatabase
        reportPrint
        Debian.psql
        Postgres.localServer.serverPort
        ignoreTrack
        retention
        c

fingerprintInputs :: PGMigrate.MigrationSetup -> PGMigrate.MigrationSetup -> IO Text
fingerprintInputs superuser owner = do
    superuserFiles <- PGTemplate.fileFingerprintParts (paths superuser)
    ownerFiles <- PGTemplate.fileFingerprintParts (paths owner)
    pure $
        PGTemplate.fingerprint $
            ["superuser"]
                <> superuserFiles
                <> ["owner"]
                <> ownerFiles
                <> ["database", Text.encodeUtf8 owner.setup_database.getDatabase, "owner", Text.encodeUtf8 owner.setup_user.userRole]
                <> ["user:" <> Text.encodeUtf8 u.userRole | (u, _) <- owner.setup_extra_users]
  where
    paths :: PGMigrate.MigrationSetup -> [FilePath]
    paths setup = [m.path | m <- toList setup.setup_migration]
