module Migrator.Seed where

import Data.Text (Text)
import qualified Data.Text as Text
import Options.Applicative (Parser, command, commandGroup, eitherReader, flag, fullDesc, header, help, helper, info, long, many, metavar, option, optional, progDesc, strOption, subparser, value, (<**>))

import Options.Generic (ParseRecord (..))

import qualified Salmon.Builtin.Nodes.Postgres.Remote as Remote

-- | What the migrations are applied to.
data Mode
    = -- | a live database, moved forward in place
      InPlace
    | -- | a template database, rebuilt from nothing whenever they change
      AsTemplate

data Seed
    = Seed
    { migrateMode :: Mode
    , migrateRoot_superuser :: FilePath
    , migrateTip_superuser :: FilePath
    , migrateRoot :: FilePath
    , migrateTip :: FilePath
    , migrateDatabase :: Text
    , migrateUser :: Text
    , migratePassFile :: FilePath
    , migrateExtraUsers :: [Text]
    , migrateAdmin :: Maybe Remote.Admin
    -- ^ @template --conninfo@: the server is reached through this admin's
    -- connection rather than as the local @postgres@ OS user. Always
    -- 'Nothing' for @migrate@.
    }
    | -- | Copies a preview environment's database from an already-built
      -- template. See @salmon-migrator clone --help@.
      CloneSeed
    { cloneSeedDatabase :: Text
    -- ^ the new database's name -- typically derived from a branch, e.g.
    -- @preview_\<branch\>@
    , cloneSeedTemplate :: Text
    -- ^ the template database's name, as built by @salmon-migrator template --db=...@
    , cloneSeedOwner :: Maybe Text
    -- ^ role to own the new database; must already exist on this cluster
    , cloneSeedRetain :: Bool
    -- ^ @True@: @down@/teardown leaves the database in place (a still-open
    -- PR). @False@: @down@ drops it (a merged/closed PR).
    , cloneSeedAdmin :: Maybe Remote.Admin
    -- ^ @clone --conninfo@, as 'migrateAdmin'.
    }

instance ParseRecord Seed where
    parseRecord =
        combo <**> helper
      where
        combo =
            subparser $
                mconcat
                    [ commandGroup "pg"
                    , command
                        "migrate"
                        (info (build InPlace) (header "Migrate" <> fullDesc <> progDesc description))
                    , command
                        "template"
                        (info (build AsTemplate) (header "Template" <> fullDesc <> progDesc templateDescription))
                    , command
                        "clone"
                        (info buildClone (header "Clone" <> fullDesc <> progDesc cloneDescription))
                    ]
        templateDescription :: String
        templateDescription =
            unlines
                [ "Builds a template database from the same migrations `migrate` applies."
                , ""
                , "The database named by --db is created from nothing, migrated, then locked"
                , "(IS_TEMPLATE, no connections), so `CREATE DATABASE x TEMPLATE <db>` copies it."
                , "It is skipped while the migration files are unchanged, and dropped and"
                , "rebuilt when any of them change -- never migrated in place."
                , ""
                , "Roles are cluster-wide: the owner and extra users are those of this cluster,"
                , "and objects inside a clone keep the owners they have here."
                , "Refuses to replace a database salmon did not build as a template."
                , ""
                , conninfoDescription
                ]
        conninfoDescription :: String
        conninfoDescription =
            unlines
                [ "With --conninfo the server is reached over libpq, as the connection string's"
                , "user, instead of as the local `postgres` OS user; its password is read from"
                , "--admin-password-file when the graph runs. The string may not carry a"
                , "password, passfile or sslpassword. For `template`, the superuser migrations run"
                , "as that admin and the owner migrations as --db-owner, both over the same"
                , "connection options; the owner's and extra users' password files are"
                , "generated where the graph runs, as without --conninfo."
                ]
        description :: String
        description =
            unlines
                [ "Migrates PostgreSQL files on a Debian-like."
                , ""
                , "Assumes two sets of migrations: admin and user."
                , "Admin migrations run first as the `postgres` system user."
                , "User migrations run with a user-name and a password (in a password file)."
                ]
        cloneDescription :: String
        cloneDescription =
            unlines
                [ "Copies a database from a template already built by `template`."
                , ""
                , "Does not migrate anything: the template must already be locked on this"
                , "cluster (run `template` first, or point at a template some other run of"
                , "this cluster already built). Meant for preview environments: one clone per"
                , "branch, named from the branch."
                , ""
                , "--retain keeps the clone on `down` (an open PR's environment); without it,"
                , "`down` drops the database (a merged/closed PR). Refuses to touch a database"
                , "salmon did not itself clone."
                , ""
                , conninfoDescription
                ]
        build mode =
            Seed mode
                <$> strOption
                    (long "superuser-root" <> Options.Applicative.help "root of migration files [database superuser]" <> value "migrations/superuser")
                <*> strOption
                    (long "superuser-tip" <> Options.Applicative.help "tip of migration files [database superuser]" <> value "tip.sql")
                <*> strOption
                    (long "owner-root" <> Options.Applicative.help "root of migration files [database owner]" <> value "migrations/owner")
                <*> strOption
                    (long "owner-tip" <> Options.Applicative.help "tip of migration files [database owner]" <> value "tip.sql")
                <*> strOption
                    (long "db" <> Options.Applicative.help "dbname")
                <*> strOption
                    (long "db-owner" <> Options.Applicative.help "username [database owner]")
                <*> strOption
                    (long "db-passfile" <> Options.Applicative.help "passfile")
                <*> ( many $
                        strOption
                            (long "db-extra-user" <> Options.Applicative.help "username [database user]")
                    )
                <*> ( case mode of
                        InPlace -> pure Nothing
                        AsTemplate -> optional remoteAdmin
                    )
        buildClone =
            CloneSeed
                <$> (Text.pack <$> strOption (long "db" <> Options.Applicative.help "name of the database to create (the clone)"))
                <*> (Text.pack <$> strOption (long "template" <> Options.Applicative.help "name of the template database to copy from"))
                <*> optional (Text.pack <$> strOption (long "db-owner" <> Options.Applicative.help "role to own the clone [default: postgres, or the --conninfo user]"))
                <*> flag False True (long "retain" <> Options.Applicative.help "keep the clone on teardown (`down`) instead of dropping it")
                <*> optional remoteAdmin

{- | @--conninfo STR --admin-password-file PATH@, both or neither. The string
is checked here ("Salmon.Builtin.Nodes.Postgres.Remote".@adminFromConninfo@):
one carrying a password is refused before any directive is printed, and the
error does not quote it.
-}
remoteAdmin :: Parser Remote.Admin
remoteAdmin =
    withPassFile
        <$> option
            (eitherReader (\s -> either (Left . Text.unpack) Right (Remote.adminFromConninfo (Text.pack s) "")))
            ( long "conninfo"
                <> metavar "CONNINFO"
                <> Options.Applicative.help "admin's libpq connection string, keyword/value or postgresql:// URI, with no password (needs --admin-password-file)"
            )
        <*> strOption
            ( long "admin-password-file"
                <> metavar "PATH"
                <> Options.Applicative.help "file holding the --conninfo user's password, read when the graph runs"
            )
  where
    withPassFile a path = a{Remote.admin_conn = path <$ Remote.admin_conn a}
