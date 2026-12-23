-- | Port of `Migrator.Ops`, with `SreBox.PostgresInit.setupPG` for the one
-- | shape the migrator gives it: no groups, and no rights.
module Migrator.Ops
  ( program
  , prepare
  , fingerprintInputs
  ) where

import Prelude

import Data.Foldable (foldl)
import Data.Traversable (for)
import Effect (Effect)
import Migrator.Spec (ExtraUser, Setup, Spec(..))
import Salmon.Builtin.Extension (File(..), Op, deps, nodeps, op)
import Salmon.Builtin.Migrations as Migrations
import Salmon.Builtin.Nodes.Filesystem (takeDirectory, (</>))
import Salmon.Builtin.Nodes.Postgres as Postgres
import Salmon.Builtin.Nodes.Secrets (hexSecretFile)
import Salmon.Host as Host
import Salmon.Op.OpGraph (inject)
import Salmon.Op.Ref (mkRef)
import Salmon.Op.Track (Track(..))

program :: Spec -> Op
program spec = op "program" (deps \_ -> [ body ]) _ { notes = [ "at depth 0" ], ref = mkRef "program" "0" }
  where
  body = case spec of
    Migrate superuser owner -> migrate owner `inject` migrateSuperUser superuser
    BuildTemplate superuser owner fingerprint ->
      Postgres.template owner.database fingerprint (migrate owner `inject` migrateSuperUser superuser)
    CloneTemplate retention c -> Postgres.cloneDatabase retention c

passfile :: String -> File
passfile = Generated (Track (hexSecretFile 48))

migrateSuperUser :: Setup -> Op
migrateSuperUser s =
  Migrations.migrate (Postgres.adminScript (Postgres.database s.database) s.database <<< PreExisting) s.migration

migrate :: Setup -> Op
migrate s = Migrations.migrate (Postgres.userScript initdb conn <<< PreExisting) s.migration
  where
  conn = { user: s.user, passFile: s.passFile, database: s.database }
  initdb = setupPG s `inject` hexSecretFile 48 s.passFile

setupPG :: Setup -> Op
setupPG s = grouping "pg-setup" \_ -> [ memberships, groupAcls, userAcls `inject` basics ]
  where
  grouping name xs = op name (deps xs) identity
  basics = grouping "pg-basics" \_ -> [ users `inject` groups `inject` db, dbOwner `inject` db ]
  db = Postgres.database s.database
  afterDb o = o `inject` db
  groups = op "pg-groups" nodeps identity
  memberships = op "pg-user-memberships" nodeps identity
  groupAcls = op "pg-group-grants" nodeps identity
  users = grouping "pg-users" \_ -> map (\u -> afterDb (user u) `inject` groups) s.extraUsers
  user u = Postgres.userPassFile (passfile u.passFile) u.user
  owner = user { user: s.user, passFile: s.passFile }
  dbOwner = grouping "pg-db-ownership" \_ -> [ afterDb (Postgres.databaseOwnership owner s.database s.user) ]
  userAcls = grouping "pg-user-grants" \_ -> map (\u -> afterDb (Postgres.grantNothing users u.user)) s.extraUsers

-------------------------------------------------------------------------------
-- What `config` does on the commanding machine

prepare
  :: { root :: String, tip :: String, database :: String, user :: String, passFile :: String, extraUsers :: Array String }
  -> Effect Setup
prepare o = Migrations.load o.root o.tip <#> \migration ->
  { migration
  , user: o.user
  , database: o.database
  , passFile: o.passFile
  , extraUsers: map extra o.extraUsers
  }
  where
  extra :: String -> ExtraUser
  extra u = { user: u, passFile: takeDirectory' o.passFile </> (u <> ".pass") }
  -- System.FilePath's: a bare file name is in "", not "."
  takeDirectory' p = case takeDirectory p of
    "." -> ""
    d -> d

-- | What a template is built from: each file's path and contents, by set,
-- | then the database and the roles.
fingerprintInputs :: Setup -> Setup -> Effect String
fingerprintInputs superuser owner = do
  a <- files superuser
  b <- files owner
  pure $ Host.sha256Hex $ foldl (\acc p -> acc `Host.concatBytes` framed p) (Host.utf8 "") $
    [ Host.utf8 "superuser" ] <> a <> [ Host.utf8 "owner" ] <> b
      <> map Host.utf8 ([ "database", owner.database, "owner", owner.user ] <> map (\u -> "user:" <> u.user) owner.extraUsers)
  where
  framed p = Host.utf8 (show (Host.byteLength p) <> ":") `Host.concatBytes` p
  files s = join <$> for (Migrations.paths s.migration) \path -> do
    contents <- Host.readBytes path
    pure [ Host.utf8 path, contents ]
