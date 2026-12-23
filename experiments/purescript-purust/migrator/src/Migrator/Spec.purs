-- | Port of `Migrator.Spec`: the directive, in the JSON of the Haskell
-- | binary, so that either program can run what the other configured.
module Migrator.Spec
  ( Spec(..)
  , Setup
  , ExtraUser
  , encodeSpec
  , decodeSpec
  ) where

import Prelude

import Data.Argonaut.Core (Json, fromArray, fromObject, fromString, jsonNull)
import Data.Either (Either(..))
import Data.Maybe (maybe)
import Data.Tuple (Tuple(..))
import Foreign.Object as Object
import Salmon.Builtin.Json (Decode, arrayOf, field, nullable, string, stringField)
import Salmon.Builtin.Migrations (Tree, decodeTree, encodeTree)
import Salmon.Builtin.Nodes.Postgres (Clone, Retention(..))

type ExtraUser = { user :: String, passFile :: String }

-- | `SreBox.PostgresMigrations.MigrationSetup`
type Setup =
  { migration :: Tree String
  , user :: String
  , database :: String
  , passFile :: String
  , extraUsers :: Array ExtraUser
  }

data Spec
  = Migrate Setup Setup
  | BuildTemplate Setup Setup String
  | CloneTemplate Retention Clone

encodeSpec :: Spec -> Json
encodeSpec = case _ of
  Migrate superuser owner -> tagged "Migrate"
    [ Tuple "migrateAsSuperUser" (setup superuser), Tuple "migrateAsOwner" (setup owner) ]
  BuildTemplate superuser owner fingerprint -> tagged "BuildTemplate"
    [ Tuple "templateAsSuperUser" (setup superuser)
    , Tuple "templateAsOwner" (setup owner)
    , Tuple "templateFingerprint" (fromString fingerprint)
    ]
  CloneTemplate retention c -> tagged "Clone"
    [ Tuple "cloneRetention" $ fromString case retention of
        Retain -> "Retain"
        Discard -> "Discard"
    , Tuple "cloneSpec" $ object
        [ Tuple "clone_database" (fromString c.database)
        , Tuple "clone_template" (fromString c.template)
        , Tuple "clone_owner" (maybe jsonNull fromString c.owner)
        ]
    ]
  where
  object = fromObject <<< Object.fromFoldable
  tagged tag fields = object ([ Tuple "tag" (fromString tag) ] <> fields)
  setup s = object
    [ Tuple "setup_migration" (encodeTree s.migration)
    , Tuple "setup_user" (fromString s.user)
    , Tuple "setup_database" (fromString s.database)
    , Tuple "setup_tmp_secret_path" (fromString s.passFile)
    , Tuple "setup_extra_users" (fromArray (map (\u -> fromArray [ fromString u.user, fromString u.passFile ]) s.extraUsers))
    ]

decodeSpec :: Decode Spec
decodeSpec json = stringField "tag" json >>= case _ of
  "Migrate" -> Migrate <$> field "migrateAsSuperUser" setup json <*> field "migrateAsOwner" setup json
  "BuildTemplate" -> BuildTemplate <$> field "templateAsSuperUser" setup json <*> field "templateAsOwner" setup json <*> stringField "templateFingerprint" json
  "Clone" -> CloneTemplate <$> field "cloneRetention" retention json <*> field "cloneSpec" clone json
  other -> Left ("this port cannot run a " <> other <> " directive")
  where
  setup :: Decode Setup
  setup s = do
    migration <- field "setup_migration" decodeTree s
    user <- stringField "setup_user" s
    database <- stringField "setup_database" s
    passFile <- stringField "setup_tmp_secret_path" s
    extraUsers <- field "setup_extra_users" (arrayOf extra) s
    pure { migration, user, database, passFile, extraUsers }
  extra :: Decode ExtraUser
  extra x = arrayOf string x >>= case _ of
    [ user, passFile ] -> Right { user, passFile }
    _ -> Left "expected a user and a path"
  retention :: Decode Retention
  retention x = string x >>= case _ of
    "Retain" -> Right Retain
    "Discard" -> Right Discard
    other -> Left ("not a retention: " <> other)
  clone :: Decode Clone
  clone c = do
    database <- stringField "clone_database" c
    template <- stringField "clone_template" c
    owner <- field "clone_owner" (nullable string) c
    pure { database, template, owner }
