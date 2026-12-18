{-# LANGUAGE DeriveGeneric #-}

{- | What an operator writes for @salmon-control-plane@: one JSON file that
enumerates a deployment explicitly (@specs\/pg-ha-control-plane.md@, §4:
"start with explicit enumeration").

The file names the database pair and its secrets' locations as the pair's
own recipes take them, the applications with their instances, the
load-balancer boxes and, optionally, a Cloud DNS zone. Everything that can
be /derived/ from that -- roles, databases, passfile paths, which bouncer an
instance uses, what each bouncer routes, the load balancers' upstreams, the
DNS fan-out -- is not written here: "ControlPlane.Gen" derives it.
-}
module ControlPlane.Seed (
    Seed (..),
    ControlPlaneSeed (..),
    BouncerAddress (..),
    AppSeed (..),
    InstanceSeed (..),
    LbSeed (..),
    LbBox (..),
    DnsSeed (..),
    Tier (..),
    HardwareProfile (..),
) where

import Data.Aeson (FromJSON (..), Options (..), ToJSON (..), defaultOptions, genericParseJSON, genericToJSON)
import Data.Char (toLower)
import Data.Map.Strict (Map)
import Data.Text (Text)
import GHC.Generics (Generic)
import Options.Applicative (help, helper, long, metavar, optional, strOption, (<**>))
import Options.Generic (ParseRecord (..))

import ControlPlane.Terraform (TerraformAddresses)
import qualified SreBox.PostgresPair as Pair
import qualified SreBox.PostgresPairPrereqs as Prereqs

-- | The command line of @config@: where the declaration is.
data Seed
    = Seed
    { seedFile :: FilePath
    , seedTerraformOutputs :: Maybe FilePath
    -- ^ a captured @terraform output -json@ read in place of the one the
    -- declaration's @cp_terraform@ names (which must be there).
    }

instance ParseRecord Seed where
    parseRecord =
        ( Seed
            <$> strOption (long "file" <> metavar "PATH" <> help "the deployment's declaration, as JSON")
            <*> optional
                ( strOption
                    ( long "terraform-outputs"
                        <> metavar "PATH"
                        <> help "a captured `terraform output -json`, in place of the source (captured file or live root) named by the declaration's cp_terraform"
                    )
                )
        )
            <**> helper

-- | One deployment: a pair, its applications, the load balancers in front.
data ControlPlaneSeed
    = ControlPlaneSeed
    { cp_name :: Text
    -- ^ names the deployment's grouping node; nothing else.
    , cp_pair :: Pair.Pair
    -- ^ the database tier, exactly as @salmon-pgpair@ takes it (an
    -- operator-declared primary, see @specs\/pg-switchover.md@). The
    -- bouncers' routes for the applications' databases are added by the
    -- derivation; the ones declared here are kept.
    , cp_prereqs :: Prereqs.Prereqs
    -- ^ what the pair assumes (packages, where its secrets were left). Its
    -- 'Prereqs.prereq_applications' must be empty: the applications are
    -- derived from 'cp_apps'.
    , cp_bouncer_addresses :: [BouncerAddress]
    -- ^ how the members and the application machines reach a bouncer, when
    -- that is not its 'Pair.bouncer_ssh_host'. May be empty.
    , cp_hba_method :: Text
    -- ^ @md5@ or @scram-sha-256@: how the members authenticate the
    -- applications' roles (coming through the bouncers).
    , cp_member_passfile_dir :: FilePath
    -- ^ where, on /each member/, the application roles' @.pgpass@ files were
    -- left: @DIR\/ROLE.pgpass@. Pre-provisioned; read by the pair's
    -- applications node to set the role's password.
    , cp_app_passfile_dir :: FilePath
    -- ^ where, on /each application machine/, the same files were left:
    -- @DIR\/ROLE.pgpass@. Pre-provisioned; read when the connection string
    -- is written there.
    , cp_apps :: [AppSeed]
    , cp_lb :: LbSeed
    , cp_dns :: Maybe DnsSeed
    , cp_terraform :: Maybe TerraformAddresses
    -- ^ machine addresses the declaration leaves out, read from a captured
    -- @terraform output -json@ when the declaration is loaded (see
    -- "ControlPlane.Terraform"). The derivation does not look at it.
    , cp_profile :: Maybe HardwareProfile
    -- ^ the deployment's sizing tier and what it sizes (see
    -- 'HardwareProfile'). Absent: nothing is sized beyond what the pair
    -- declares, nothing is checked about where instances run, and the
    -- directive is the one written before this field existed.
    }
    deriving (Eq, Show, Generic)

instance FromJSON ControlPlaneSeed
instance ToJSON ControlPlaneSeed

-- | A bouncer as other machines see it.
data BouncerAddress
    = BouncerAddress
    { ba_bouncer :: Text
    -- ^ a 'Pair.bouncer_name' of the pair.
    , ba_for_members :: Maybe Text
    -- ^ the address the members see its connections come from (their
    -- @pg_hba.conf@ lines). Absent: its 'Pair.bouncer_ssh_host'.
    , ba_for_apps :: Maybe Text
    -- ^ the address application machines connect to. Absent: its
    -- 'Pair.bouncer_ssh_host'.
    }
    deriving (Eq, Show, Generic)

instance FromJSON BouncerAddress
instance ToJSON BouncerAddress

{- | One application (an "internaltool"), run as several instances. The
instances share one role and one database: see "ControlPlane.Gen".
-}
data AppSeed
    = AppSeed
    { app_name :: Text
    -- ^ lower-case letters, digits, @-@ and @_@, starting with a letter. The
    -- role is derived from it (@-@ becomes @_@).
    , app_database :: Maybe Text
    -- ^ the database it owns. Absent: the role's name.
    , app_binary :: FilePath
    -- ^ the program, on the commanding machine. A relative path is read
    -- from the declaration's directory.
    , app_args :: [Text]
    , app_connstring_flag :: Text
    -- ^ see 'SreBox.AppInstance.app_connstring_flag'.
    , app_http_port :: Int
    -- ^ the port every instance serves on, which the load balancers proxy to.
    , app_server_name :: Text
    -- ^ the DNS name clients use; one nginx vhost and one DNS fan-out.
    , app_instances :: [InstanceSeed]
    }
    deriving (Eq, Show, Generic)

instance FromJSON AppSeed
instance ToJSON AppSeed

-- | One instance of an application, on a machine of its own.
data InstanceSeed
    = InstanceSeed
    { inst_label :: Text
    -- ^ the instance is named @APP.LABEL@ (its unit, its run directory, its
    -- nodes): keep it when other instances come and go.
    , inst_ssh_user :: Text
    , inst_ssh_host :: Text
    , inst_bouncer :: Maybe Text
    -- ^ a 'Pair.bouncer_name'. Absent: assigned (see "ControlPlane.Gen").
    , inst_lb_host :: Maybe Text
    -- ^ the address the load balancers reach it at. Absent: 'inst_ssh_host'.
    }
    deriving (Eq, Show, Generic)

instance FromJSON InstanceSeed
instance ToJSON InstanceSeed

-- | The nginx boxes, all running one configuration.
data LbSeed
    = LbSeed
    { lb_boxes :: [LbBox]
    , lb_listen_port :: Int
    , lb_sites_dir :: FilePath
    -- ^ e.g. @\/etc\/nginx\/conf.d@: one file per application's vhost.
    }
    deriving (Eq, Show, Generic)

instance FromJSON LbSeed
instance ToJSON LbSeed

data LbBox
    = LbBox
    { box_label :: Text
    , box_address :: Text
    -- ^ the IPv4 address clients reach it at: what the DNS fan-out publishes.
    , box_ssh_user :: Text
    -- ^ a login with passwordless sudo (the self-call runs under @sudo@).
    , box_ssh_host :: Text
    }
    deriving (Eq, Show, Generic)

instance FromJSON LbBox
instance ToJSON LbBox

{- | A Cloud DNS zone that already exists, where each application's name is
published with one A record per load-balancer box.
-}
data DnsSeed
    = DnsSeed
    { dns_project :: Text
    , dns_zone :: Text
    -- ^ the managed zone's name (not its DNS name).
    , dns_zone_dns_name :: Text
    -- ^ e.g. @example.com.@
    , dns_ttl :: Int
    }
    deriving (Eq, Show, Generic)

instance FromJSON DnsSeed
instance ToJSON DnsSeed

{- | How the deployment uses its machines (@specs\/pg-ha-control-plane.md@,
§3). Data, not a code fork: both go through the same recipes, and what the
tier decides is checked by "ControlPlane.Gen".
-}
data Tier
    = -- | machines may be shared: several application instances, of this
      -- deployment or of others, on one machine, and instances beside the
      -- database's members or bouncers.
      Shared
    | -- | each application instance owns its machine: no two instances of
      -- the deployment on one machine, and none on a machine of the
      -- database's (a member or a bouncer).
      Dedicated
    deriving (Eq, Ord, Show, Bounded, Enum, Generic)

-- | @"shared"@ or @"dedicated"@.
instance FromJSON Tier where
    parseJSON = genericParseJSON tierOptions

instance ToJSON Tier where
    toJSON = genericToJSON tierOptions

tierOptions :: Options
tierOptions = defaultOptions{constructorTagModifier = map toLower}

{- | A deployment's size, as values the existing recipes already take. Each
field but the tier is optional, absent meaning what the recipe does by
default; nothing here models resource limits (no recipe does any).

A value declared on the pair itself (a bouncer's own
@bouncer_max_client_conn@, a key of @pair_server_settings@) wins over the
profile's.
-}
data HardwareProfile
    = HardwareProfile
    { profile_tier :: Tier
    , profile_pg_settings :: Maybe (Map Text Text)
    -- ^ server settings for both members, e.g. @shared_buffers@,
    -- @max_connections@, or the replication tuning's sizes
    -- (@max_wal_senders@, @max_replication_slots@,
    -- @max_slot_wal_keep_size@): fed to the pair's @pair_server_settings@.
    , profile_bouncer_max_client_conn :: Maybe Int
    -- ^ every bouncer's @max_client_conn@ that the pair leaves unset.
    , profile_bouncer_default_pool_size :: Maybe Int
    -- ^ every bouncer's @default_pool_size@ that the pair leaves unset.
    , profile_app_instance_count :: Maybe Int
    -- ^ how many instances each application runs: an application that
    -- enumerates another number is refused (the instances stay enumerated,
    -- each with its machine).
    }
    deriving (Eq, Show, Generic)

instance FromJSON HardwareProfile
instance ToJSON HardwareProfile
