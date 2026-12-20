{-# LANGUAGE DeriveGeneric #-}

{- | Template databases: build a database once, lock it, and hand out copies.

The builtins ("Salmon.Builtin.Nodes.Postgres", under /Template databases/)
know how to lock, stamp, clone and drop. This module adds the one thing they
cannot express: that the template's contents are /behind/ its check.

= Why the build is opaque

The obvious shape is a lock node depending on the migrations that fill the
database. It breaks on the second @run up@: a walk applies dependencies
before it asks a dependant's check, so the migrations run first -- against a
database that now refuses connections, since that is what locking it means.
Nothing in a node's check can stop its dependencies being applied.

So 'template' carries the build as an 'Op' of its own and walks it from
inside @up@, the same move as
"SreBox.PostgresMigrations".@remoteMigrateOpaqueSetup@. The check then
guards the whole build: a template stamped with the current inputs is
skipped outright, and anything else is rebuilt __from nothing__ -- dropped,
recreated, filled, locked. Never migrated in place, which is what makes the
fingerprint worth trusting: it describes everything that went into the
database, not the last few steps.

= The fingerprint

'template_fingerprint' is whatever identifies the inputs -- normally a hash
of the migration files, see 'fingerprint'. It is stamped on the database
when a build finishes and compared by the check, and it goes into the node's
@notes@ so that under @run serve@ a re-declaration with new inputs is seen
as a change to the node (see "Salmon.Actions.Serve"'s @Stale@) rather than
as the same node declared again.

= Over a connection string

'remoteTemplate' is the same node reaching the server through libpq as a
named admin role ("Salmon.Builtin.Nodes.Postgres.Remote".@Admin@: a routed
endpoint, a VIP, a managed server) rather than as the @postgres@ OS user:
the same SQL and marker guards, the same fingerprint check, the same opaque
build. Clones of it are
"Salmon.Builtin.Nodes.Postgres.Remote".@remoteCloneDatabase@.
-}
module SreBox.PostgresTemplate (
    Report (..),
    Template (..),
    template,
    templateAs,
    remoteTemplate,
    templateNotes,
    fingerprint,
    fileFingerprintParts,
) where

import Control.Exception (throwIO)
import Control.Monad (unless)
import Control.Monad.Identity (runIdentity)
import Crypto.Hash.SHA256 as SHA256
import Data.Aeson (FromJSON, ToJSON)
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Base16 as Base16
import qualified Data.ByteString.Char8 as C8
import Data.Dynamic (toDyn)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import GHC.Generics (Generic)

import qualified Salmon.Actions.Dot as Dot
import qualified Salmon.Actions.UpDown as UpDown
import Salmon.Op.KeptAtShutdown (keptAtShutdown)
import Salmon.Builtin.Extension
import Salmon.Builtin.Nodes.Binary (Binary, Invoker, withBinaryStdinAtUp, withInvokerStdin)
import qualified Salmon.Builtin.Nodes.Postgres as Postgres
import qualified Salmon.Builtin.Nodes.Postgres.Remote as Remote
import Salmon.Op.Track
import Salmon.Reporter

-------------------------------------------------------------------------------

data Report
    = TemplateSql !Postgres.Report
    | Build !Postgres.DatabaseName !(UpDown.Report Extension)
    | RemoteTemplateSql !Remote.Report
    deriving (Show)

-------------------------------------------------------------------------------

data Template
    = Template
    { template_database :: Postgres.DatabaseName
    , template_fingerprint :: Text
    -- ^ identifies the build's inputs; any change rebuilds the template.
    }
    deriving (Eq, Show, Generic)

instance FromJSON Template
instance ToJSON Template

{- | A database built by @build@, then locked as a template.

@build@ fills the database named 'template_database' -- a migration graph,
normally -- and may assume it exists and is empty: 'template' creates it
first. It runs as a nested walk (see the module header), so it does not
appear in @run tree@ and its nodes are not shared with the surrounding graph.
The cluster is an ordinary dependency instead, since the database has to be
created before @build@ starts.

@down@ drops the template. Clones already taken from it are independent
copies and are unaffected.
-}
template ::
    Reporter Report ->
    Track' Postgres.Server ->
    Track' (Binary "psql") ->
    Postgres.Server ->
    Template ->
    Op ->
    Op
template r cluster psql = templateAs r cluster (Postgres.postgresAdmin psql)

{- | 'template' with its @psql@ (the batches and the check) run by this
'Invoker' (see "Salmon.Builtin.Nodes.Postgres".@postgresAdmin@). Renders as
'template' for the default one; under another identity its 'Ref' is that
invoker's @pg-db@ site ('Postgres.cloneSiteRefAs') and it carries the
runs-as note.
-}
templateAs ::
    Reporter Report ->
    Track' Postgres.Server ->
    Invoker "psql" ->
    Postgres.Server ->
    Template ->
    Op ->
    Op
templateAs r cluster psql server tpl build =
    Postgres.keepDefaultNotes psql $
    batch (Postgres.prepareTemplateSql name) $ \prepare ->
        batch (Postgres.lockTemplateSql name tpl.template_fingerprint) $ \lock ->
            batch (Postgres.dropTemplateSql name) $ \dropIt ->
                op "pg-template" (deps [run cluster server]) $ \actions ->
                    actions
                        { -- the same site as 'Postgres.cloneDatabase' and
                          -- 'Postgres.database' (through the default invoker): a
                          -- template is a database at that site, and declaring a
                          -- template and a clone or database under one name is a
                          -- collision worth reporting. 'Postgres.cloneSiteRef'
                          -- depends on the port and name only, so the 'Ref' never
                          -- changes within a serve process (its down drops the
                          -- template; see the haddock there).
                          ref = Postgres.cloneSiteRefAs psql port name
                        , help = Text.unwords ["builds template database", name]
                        , notes = templateNotes tpl
                        , check = Postgres.checkTemplateAs psql port name tpl.template_fingerprint
                        , up = do
                            prepare r'
                            ok <- UpDown.upTree (contramap (Build name) r) (pure . runIdentity) build
                            -- a nested walk's failure is invisible to the outer
                            -- one unless this throws; the database is left
                            -- marked half-built, so the next pass starts over.
                            unless ok (throwIO (userError ("building template " <> Text.unpack name <> " failed")))
                            lock r'
                        , down = dropIt r'
                        , dynamics = [toDyn (Dot.OpaqueNode "template build"), keptAtShutdown]
                        }
  where
    name = tpl.template_database
    port = server.serverPort
    r' = contramap (TemplateSql . Postgres.PGTemplate name) r
    batch sql = withInvokerStdin psql (Postgres.psqlBatchRun port) Postgres.PsqlBatch (Text.encodeUtf8 sql)

-- | A template's @notes@: the inputs it is built from (not a secret), and how a change is handled.
templateNotes :: Template -> [Text]
templateNotes tpl = ["built from inputs " <> tpl.template_fingerprint, "rebuilt from nothing whenever the inputs change"]

{- | 'template' over a connection string: the database is built, stamped and
locked at the admin's server, the build again a nested walk from inside
@up@. @build@ reaches the database by its own means (a remote migration
graph, normally, connecting to 'template_database').

There is no cluster dependency: the server is not salmon's to set up here.
Add one with @inject@ if it is. The admin's password file is read at @up@
and @check@, never at graph build, and goes to psql on stdin.

Keyed by "Salmon.Builtin.Nodes.Postgres.Remote".@databaseRef@, like a
@remoteDatabase@ or a @remoteCloneDatabase@ of the same name at the same
site. Through a routed admin, the prepare and the lock each go to whichever
member accepts writes when they run; a failover between them makes the lock
fail (the database is not on the new leader, or is half-built there), and
the next pass starts over.
-}
remoteTemplate ::
    Reporter Report ->
    Track' (Binary "psql") ->
    Remote.Admin ->
    Template ->
    Op ->
    Op
remoteTemplate r psql a tpl build =
    withBinaryStdinAtUp psql (Remote.psqlRemoteRun a) (Remote.RemoteTemplateStep name) $ \batch ->
        op "pg-remote-template" nodeps $ \actions ->
            actions
                { ref = Remote.databaseRef a name
                , help = Text.unwords ["builds template database", name, "at", Remote.adminSite a]
                , notes = templateNotes tpl
                , check = Remote.remoteCheckTemplate a name tpl.template_fingerprint
                , up = do
                    Remote.upWith a (pure (Postgres.prepareTemplateSql name)) batch r'
                    ok <- UpDown.upTree (contramap (Build name) r) (pure . runIdentity) build
                    unless ok (throwIO (userError ("building template " <> Text.unpack name <> " failed")))
                    Remote.upWith a (pure (Postgres.lockTemplateSql name tpl.template_fingerprint)) batch r'
                , down = Remote.upWith a (pure (Postgres.dropTemplateSql name)) batch r'
                , dynamics = [toDyn (Dot.OpaqueNode "template build"), keptAtShutdown]
                }
  where
    name = tpl.template_database
    r' = contramap (RemoteTemplateSql . Remote.RemoteTemplateBatch name) r

-------------------------------------------------------------------------------

{- | A stable hash over a list of parts.

Each part is length-prefixed, so @["ab", "c"]@ and @["a", "bc"]@ differ --
which matters when the parts are paths and contents laid end to end.
-}
fingerprint :: [ByteString.ByteString] -> Text
fingerprint parts =
    Text.decodeUtf8 $ Base16.encode $ SHA256.finalize $ SHA256.updates SHA256.init (concatMap framed parts)
  where
    framed p = [C8.pack (show (ByteString.length p)) <> ":", p]

-- | Each file's path and contents, in the order given; feed to 'fingerprint'.
fileFingerprintParts :: [FilePath] -> IO [ByteString.ByteString]
fileFingerprintParts paths =
    concat <$> traverse (\p -> (\c -> [C8.pack p, c]) <$> ByteString.readFile p) paths
