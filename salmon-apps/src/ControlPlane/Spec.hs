{-# LANGUAGE DeriveGeneric #-}

{- | The directive of @salmon-control-plane@: what @config@ prints and @run@
reads.

Three shapes, because the binary is also what runs on the machines it
pushes to (as 'SreBox.AppInstance' and every self-calling recipe do):

* 'ControlPlane': the whole deployment, evaluated on the commanding machine.
* 'AppTarget': one application instance, evaluated on its machine.
* 'LbTarget': one load-balancer box, evaluated on it.

Everything in here is public: names, hosts, ports and /paths/ of
pre-provisioned secrets, never a secret.
-}
module ControlPlane.Spec (
    Spec (..),
    Plan (..),
    PlannedInstance (..),
    PlannedLb (..),
    LbSetup (..),
    VHostSpec (..),
    UpstreamSpec (..),
    PlannedDns (..),
    toNginx,
    vhostPaths,
) where

import Data.Aeson (FromJSON, ToJSON)
import Data.Text (Text)
import GHC.Generics (Generic)
import System.FilePath ((</>))

import qualified Salmon.Builtin.Nodes.Nginx as Nginx
import qualified Salmon.Builtin.Nodes.Self as Self
import qualified SreBox.AppInstance as App
import qualified SreBox.DnsFanout as Fanout
import qualified SreBox.PostgresPair as Pair
import qualified SreBox.PostgresPairPrereqs as Prereqs

data Spec
    = ControlPlane Plan
    | AppTarget App.AppInstanceSetup
    | LbTarget LbSetup
    deriving (Generic)

instance FromJSON Spec
instance ToJSON Spec

-- | The deployment, every derivation done ("ControlPlane.Gen.gen").
data Plan
    = Plan
    { plan_name :: Text
    , plan_pair :: Pair.Pair
    -- ^ the declared pair, its bouncers routing every application's database.
    , plan_prereqs :: Prereqs.Prereqs
    -- ^ the declared prerequisites, with one application per declared one.
    , plan_instances :: [PlannedInstance]
    , plan_lbs :: [PlannedLb]
    , plan_dns :: Maybe PlannedDns
    , plan_self :: Self.SelfPath
    -- ^ this program, on the commanding machine: what the self-calls upload.
    }
    deriving (Eq, Show, Generic)

instance FromJSON Plan
instance ToJSON Plan

-- | One instance, its bouncer chosen, and the program it runs.
data PlannedInstance
    = PlannedInstance
    { pi_instance :: App.AppInstance
    , pi_binary :: FilePath
    }
    deriving (Eq, Show, Generic)

instance FromJSON PlannedInstance
instance ToJSON PlannedInstance

-- | One load-balancer box and what it runs (the same for every box).
data PlannedLb
    = PlannedLb
    { plb_label :: Text
    , plb_ssh_user :: Text
    , plb_ssh_host :: Text
    , plb_setup :: LbSetup
    }
    deriving (Eq, Show, Generic)

instance FromJSON PlannedLb
instance ToJSON PlannedLb

-- | What one box evaluates: nginx, a file per vhost.
data LbSetup
    = LbSetup
    { lbs_sites_dir :: FilePath
    , lbs_vhosts :: [VHostSpec]
    }
    deriving (Eq, Show, Generic)

instance FromJSON LbSetup
instance ToJSON LbSetup

-- | 'Nginx.VHost', as JSON (the builtin's type has no instances).
data VHostSpec
    = VHostSpec
    { vh_server_name :: Text
    , vh_listen_port :: Int
    , vh_upstreams :: [UpstreamSpec]
    }
    deriving (Eq, Show, Generic)

instance FromJSON VHostSpec
instance ToJSON VHostSpec

data UpstreamSpec
    = UpstreamSpec
    { up_host :: Text
    , up_port :: Int
    }
    deriving (Eq, Ord, Show, Generic)

instance FromJSON UpstreamSpec
instance ToJSON UpstreamSpec

-- | The fan-outs to publish, and the existing zone they go into.
data PlannedDns
    = PlannedDns
    { pd_project :: Text
    , pd_zone :: Text
    , pd_zone_dns_name :: Text
    , pd_ttl :: Int
    , pd_fanouts :: [Fanout.Fanout]
    }
    deriving (Eq, Show, Generic)

instance FromJSON PlannedDns
instance ToJSON PlannedDns

-- | The builtin's configuration for a box: plain HTTP to the instances.
toNginx :: LbSetup -> Nginx.NginxConfig
toNginx s =
    Nginx.NginxConfig
        { Nginx.nginx_sites_dir = s.lbs_sites_dir
        , Nginx.nginx_vhosts =
            [ Nginx.VHost
                { Nginx.vhost_server_name = v.vh_server_name
                , Nginx.vhost_listen_port = v.vh_listen_port
                , Nginx.vhost_upstream_scheme = Nginx.Http
                , Nginx.vhost_upstreams = [Nginx.Upstream u.up_host u.up_port | u <- v.vh_upstreams]
                }
            | v <- s.lbs_vhosts
            ]
        }

-- | The files nginx reads that this setup writes.
vhostPaths :: LbSetup -> [FilePath]
vhostPaths s = [s.lbs_sites_dir </> Nginx.vhostFileName v | v <- (toNginx s).nginx_vhosts]
