{-# LANGUAGE DeriveGeneric #-}

{- | The directive of @salmon-control-plane@: what @config@ prints and @run@
reads.

Three shapes, because the binary is also what runs on the machines it
pushes to (as 'SreBox.AppInstance' and every self-calling recipe do):

* 'ControlPlane': the whole deployment, evaluated on the commanding machine.
* 'AppTarget': one application instance, evaluated on its machine.
* 'LbTarget': one load-balancer box, evaluated on it.

The Patroni variant ("ControlPlane.Patroni.Gen") adds four, leaving the
encoding of the others as it was:

* 'PatroniControlPlane': the deployment, its database a Patroni cluster.
* 'PatroniMemberTarget': one Patroni member, evaluated on its machine.
* 'PatroniBouncerTarget': one bouncer machine (PgBouncer).
* 'PatroniHaproxyTarget': one HAProxy box, routing to whichever member leads.
* 'PatroniEtcdTarget': one etcd member of the cluster's DCS (@cp_etcd@ only).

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

    -- * The Patroni variant
    PatroniPlan (..),
    PlannedClusterConfig (..),
    ClusterSpec (..),
    MemberSpec (..),
    ClusterApplication (..),
    PlannedMember (..),
    MemberSetup (..),
    PlannedHaproxy (..),
    HaproxySetup (..),
    HaproxyReplicas (..),
    PlannedBouncer (..),
    BouncerSetup (..),
    BouncerReplicas (..),
    replicaAlias,
    defaultReplicaAliasSuffix,
    BouncerUser (..),
    PatroniInstance (..),
    AgentSpec (..),
    BouncerStats (..),
    CollectorSetup (..),
    ScrapeConfigSetup (..),
    ScrapeBasicAuth (..),
    ScrapeGroup (..),
    ScrapeTarget (..),
    AlertRulesSetup (..),
    PlannedEtcd (..),
    EtcdSetup (..),
    EtcdMemberSpec (..),
    TlsPaths (..),
) where

import Data.Aeson (FromJSON (..), Options (..), ToJSON (..), Value (..), defaultOptions, genericParseJSON, genericToEncoding, genericToJSON)
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Map.Strict (Map)
import Data.Maybe (fromMaybe)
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
    | PatroniControlPlane PatroniPlan
    | PatroniMemberTarget MemberSetup
    | PatroniBouncerTarget BouncerSetup
    | PatroniHaproxyTarget HaproxySetup
    | PatroniEtcdTarget EtcdSetup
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

-------------------------------------------------------------------------------
-- The Patroni variant

{- | A deployment whose database is a Patroni cluster ("ControlPlane.Patroni.Gen").
Nothing in it names a leader.
-}
data PatroniPlan
    = PatroniPlan
    { ppl_name :: Text
    , ppl_cluster :: ClusterSpec
    , ppl_members :: [PlannedMember]
    , ppl_haproxies :: [PlannedHaproxy]
    , ppl_bouncers :: [PlannedBouncer]
    , ppl_instances :: [PatroniInstance]
    , ppl_lbs :: [PlannedLb]
    , ppl_dns :: Maybe PlannedDns
    , ppl_self :: Self.SelfPath
    , ppl_cluster_config :: Maybe PlannedClusterConfig
    -- ^ the declared settings applied to the running cluster. Absent from
    -- the JSON when 'Nothing' (and only this field: 'ppl_dns' still shows
    -- as @null@), so a plan without it is the same directive as before.
    , ppl_scrape_targets :: Maybe CollectorSetup
    -- ^ the scrape-target file, written on the commanding machine, with
    -- monitoring only. Absent from the JSON when 'Nothing' (unlike
    -- 'ppl_dns', which says @null@), so a plan without monitoring is the
    -- same directive as before.
    , ppl_alert_rules :: Maybe AlertRulesSetup
    -- ^ the alert rule file, written on the commanding machine, with
    -- monitoring's alerts only. Absent from the JSON when 'Nothing'.
    , ppl_etcd :: Maybe [PlannedEtcd]
    -- ^ the etcd members the deployment deploys (@cp_etcd@ only), in the
    -- order their calls are chained. Absent from the JSON when 'Nothing',
    -- so a plan without it is the same directive as before.
    }
    deriving (Eq, Show, Generic)

instance FromJSON PatroniPlan

{- | The generic encoding, less a 'Nothing' 'ppl_cluster_config',
'ppl_scrape_targets' or 'ppl_alert_rules'. The default 'toEncoding' goes through this 'toJSON' (keys in
order), as before the fields existed.
-}
instance ToJSON PatroniPlan where
    toJSON p = case genericToJSON defaultOptions p of
        Object o ->
            Object
                ( maybe (KeyMap.delete "ppl_alert_rules") (const id) p.ppl_alert_rules
                    . maybe (KeyMap.delete "ppl_scrape_targets") (const id) p.ppl_scrape_targets
                    . maybe (KeyMap.delete "ppl_cluster_config") (const id) p.ppl_cluster_config
                    . maybe (KeyMap.delete "ppl_etcd") (const id) p.ppl_etcd
                    $ o
                )
        v -> v

{- | The cluster-config node of a deployment
("Salmon.Builtin.Nodes.Patroni.ClusterConfig"), run from the commanding
machine against every member's REST API ('ppl_cluster''s members and REST
port), after every member's call.
-}
data PlannedClusterConfig
    = PlannedClusterConfig
    { pcc_parameters :: Map Text Text
    -- ^ @postgresql.parameters@ keys owned, each with the value the cluster
    -- bootstraps with.
    , pcc_rest_credentials_file :: Maybe FilePath
    -- ^ on the commanding machine; absent from the JSON when 'Nothing'.
    , pcc_settle_seconds :: Int
    }
    deriving (Eq, Show, Generic)

instance FromJSON PlannedClusterConfig where
    parseJSON = genericParseJSON omitNothing
instance ToJSON PlannedClusterConfig where
    toJSON = genericToJSON omitNothing
    toEncoding = genericToEncoding omitNothing

-- | The cluster, as every member renders it (the member's own name aside).
data ClusterSpec
    = ClusterSpec
    { cs_scope :: Text
    , cs_namespace :: Text
    , cs_etcd_hosts :: [Text]
    , cs_pg_version :: Text
    , cs_pg_cluster :: Text
    , cs_pg_port :: Int
    , cs_rest_port :: Int
    , cs_config_dir :: FilePath
    , cs_secrets_file :: FilePath
    , cs_pg_hba :: [Text]
    -- ^ the declared lines, then one per application role and bouncer.
    , cs_bootstrap_parameters :: Map Text Text
    , cs_packages :: [Text]
    , cs_members :: [MemberSpec]
    , cs_failsafe_at_bootstrap :: Maybe Bool
    -- ^ @failsafe_mode@ at a new cluster's bootstrap (the Patroni builtin's
    -- @pat_failsafe_at_bootstrap@); 'Nothing': on. Absent from the JSON when
    -- 'Nothing', so a cluster that does not set it is the same directive as
    -- before.
    , cs_etcd_tls :: Maybe TlsPaths
    -- ^ the member's client certificate for etcd, over TLS (@cp_etcd@
    -- only). Absent from the JSON when 'Nothing': plain HTTP, as before.
    }
    deriving (Eq, Show, Generic)

instance FromJSON ClusterSpec where
    parseJSON = genericParseJSON omitNothing
instance ToJSON ClusterSpec where
    toJSON = genericToJSON omitNothing
    toEncoding = genericToEncoding omitNothing

data MemberSpec
    = MemberSpec
    { ms_name :: Text
    , ms_ssh_user :: Text
    , ms_ssh_host :: Text
    , ms_address :: Text
    }
    deriving (Eq, Show, Generic)

instance FromJSON MemberSpec
instance ToJSON MemberSpec

-- | An application's role and database, as a member makes them.
data ClusterApplication
    = ClusterApplication
    { ca_role :: Text
    , ca_database :: Text
    , ca_passfile :: FilePath
    -- ^ @.pgpass@, on the member.
    }
    deriving (Eq, Show, Generic)

instance FromJSON ClusterApplication
instance ToJSON ClusterApplication

data PlannedMember
    = PlannedMember
    { pm_member :: MemberSpec
    , pm_setup :: MemberSetup
    }
    deriving (Eq, Show, Generic)

instance FromJSON PlannedMember
instance ToJSON PlannedMember

-- | What one member evaluates: Patroni, then the applications' roles and databases.
data MemberSetup
    = MemberSetup
    { mset_cluster :: ClusterSpec
    , mset_member :: Text
    -- ^ which of 'cs_members' this machine is.
    , mset_applications :: [ClusterApplication]
    , mset_agent :: Maybe AgentSpec
    -- ^ node_exporter on this machine (monitoring only). Absent from the
    -- JSON when 'Nothing'.
    }
    deriving (Eq, Show, Generic)

instance FromJSON MemberSetup where
    parseJSON = genericParseJSON omitNothing
instance ToJSON MemberSetup where
    toJSON = genericToJSON omitNothing
    toEncoding = genericToEncoding omitNothing

data PlannedHaproxy
    = PlannedHaproxy
    { pha_name :: Text
    , pha_ssh_user :: Text
    , pha_ssh_host :: Text
    , pha_for_bouncers :: Text
    -- ^ the address bouncers connect to.
    , pha_setup :: HaproxySetup
    }
    deriving (Eq, Show, Generic)

instance FromJSON PlannedHaproxy
instance ToJSON PlannedHaproxy

{- | What one HAProxy box evaluates: one listener, on every address, sending
to whichever member answers @GET \/primary@. Every box of a deployment
renders the same file.
-}
data HaproxySetup
    = HaproxySetup
    { hset_name :: Text
    , hset_scope :: Text
    , hset_members :: [MemberSpec]
    , hset_pg_port :: Int
    , hset_rest_port :: Int
    , hset_listen_port :: Int
    , hset_maxconn :: Int
    -- ^ global and per member: at least what every bouncer may open.
    , hset_replicas :: Maybe HaproxyReplicas
    -- ^ a second listener, to the replicas. Absent from the JSON when
    -- 'Nothing', so a box without one is the same directive as before.
    , hset_metrics_port :: Maybe Int
    -- ^ HAProxy's own Prometheus exporter, on every address (monitoring
    -- only). Absent from the JSON when 'Nothing'.
    , hset_metrics_crt :: Maybe FilePath
    -- ^ the exporter over TLS, with this pre-provisioned PEM on the box
    -- ('Haproxy.haproxy_prometheus_crt'). Absent from the JSON when 'Nothing'.
    , hset_metrics_userlist :: Maybe FilePath
    -- ^ the exporter behind basic auth, with this pre-provisioned userlist
    -- fragment on the box ('Haproxy.haproxy_prometheus_userlist'). Absent
    -- from the JSON when 'Nothing'.
    , hset_agent :: Maybe AgentSpec
    -- ^ node_exporter on this machine (monitoring only). Absent from the
    -- JSON when 'Nothing'.
    }
    deriving (Eq, Show, Generic)

instance FromJSON HaproxySetup where
    parseJSON = genericParseJSON omitNothing
instance ToJSON HaproxySetup where
    toJSON = genericToJSON omitNothing
    toEncoding = genericToEncoding omitNothing

{- | A record's JSON without its 'Nothing' fields, for fields added after
directives were written: the directive (and so the self-call carrying it)
stays the same bytes while the field is unused.
-}
omitNothing :: Options
omitNothing = defaultOptions{omitNothingFields = True, allowOmittedFields = True}

-- | A HAProxy box's replica listener (@replicas@, on every address).
data HaproxyReplicas
    = HaproxyReplicas
    { hrep_port :: Int
    , hrep_max_lag_bytes :: Maybe Int
    -- ^ @\/replica?lag=N@; absent: @\/replica@.
    , hrep_leader_fallback :: Maybe Bool
    -- ^ @Just True@: @\/read-only@ (@\/read-only?lag=N@) instead, the
    -- leader included. Absent from the JSON when 'Nothing' (unlike
    -- 'hrep_max_lag_bytes', which says @null@), so a box without it is the
    -- same directive as before the field existed.
    }
    deriving (Eq, Show, Generic)

instance FromJSON HaproxyReplicas

{- | The generic encoding, less a 'Nothing' 'hrep_leader_fallback'. The
default 'toEncoding' goes through this 'toJSON', as before the field existed.
-}
instance ToJSON HaproxyReplicas where
    toJSON r = case genericToJSON defaultOptions r of
        Object o -> Object (maybe (KeyMap.delete "hrep_leader_fallback") (const id) r.hrep_leader_fallback o)
        v -> v

data PlannedBouncer
    = PlannedBouncer
    { pbo_name :: Text
    , pbo_ssh_user :: Text
    , pbo_ssh_host :: Text
    , pbo_for_apps :: Text
    -- ^ the address application machines connect to.
    , pbo_setup :: BouncerSetup
    }
    deriving (Eq, Show, Generic)

instance FromJSON PlannedBouncer
instance ToJSON PlannedBouncer

{- | What one bouncer machine evaluates: PgBouncer routing every
application's database through every HAProxy box's leader listener, tried in
order (@host=a,b load_balance_hosts=disable@).
-}
data BouncerSetup
    = BouncerSetup
    { bset_name :: Text
    , bset_scope :: Text
    , bset_haproxies :: [Text]
    -- ^ every HAProxy box's name, in the order PgBouncer tries them.
    , bset_haproxy_hosts :: [Text]
    -- ^ the addresses they are reached at from here, in the same order.
    , bset_haproxy_port :: Int
    -- ^ their leader listener's port (one for every box: PgBouncer's host
    -- list takes one port).
    , bset_listen_port :: Int
    -- ^ PgBouncer's, on every address.
    , bset_databases :: [Text]
    , bset_users :: [BouncerUser]
    , bset_max_client_conn :: Int
    , bset_default_pool_size :: Int
    , bset_server_login_retry :: Maybe Int
    -- ^ PgBouncer's @server_login_retry@, in seconds. Absent from the JSON
    -- (and from the ini) when 'Nothing'.
    , bset_replicas :: Maybe BouncerReplicas
    , bset_agent :: Maybe AgentSpec
    -- ^ node_exporter on this machine (monitoring only). Absent from the
    -- JSON when 'Nothing'.
    , bset_stats :: Maybe BouncerStats
    -- ^ PgBouncer's own metrics (monitoring with @mon_pgbouncer@ only).
    -- Absent from the JSON when 'Nothing'.
    -- ^ read-only aliases through the boxes' replica listener. Absent from
    -- the JSON when 'Nothing'.
    , bset_pgbouncer_from_pgdg :: Maybe Bool
    -- ^ 'Just True': PgBouncer from PGDG's apt repository
    -- ("Salmon.Builtin.Nodes.PgBouncer.Pgdg"), not the distribution's.
    -- Absent from the JSON when 'Nothing', which is the only other value
    -- 'ControlPlane.Patroni.Gen' writes.
    }
    deriving (Eq, Show, Generic)

instance FromJSON BouncerSetup where
    parseJSON = genericParseJSON omitNothing
instance ToJSON BouncerSetup where
    toJSON = genericToJSON omitNothing
    toEncoding = genericToEncoding omitNothing

{- | What a bouncer routes to the replicas: each database here, as
'replicaAlias', through the same boxes in the same order, on their replica
listener's port.
-}
data BouncerReplicas
    = BouncerReplicas
    { brep_port :: Int
    , brep_databases :: [Text]
    , brep_alias_suffix :: Maybe Text
    -- ^ as 'replicaAlias' takes it. Absent from the JSON when 'Nothing'.
    }
    deriving (Eq, Show, Generic)

instance FromJSON BouncerReplicas where
    parseJSON = genericParseJSON omitNothing
instance ToJSON BouncerReplicas where
    toJSON = genericToJSON omitNothing
    toEncoding = genericToEncoding omitNothing

{- | The bouncer alias a database's reads go through: the database followed
by the declared suffix, else 'defaultReplicaAliasSuffix' (@DATABASE_replica@).
-}
replicaAlias :: Maybe Text -> Text -> Text
replicaAlias suffix d = d <> fromMaybe defaultReplicaAliasSuffix suffix

-- | @_replica@.
defaultReplicaAliasSuffix :: Text
defaultReplicaAliasSuffix = "_replica"

data BouncerUser
    = BouncerUser
    { bu_role :: Text
    , bu_password_file :: FilePath
    }
    deriving (Eq, Show, Generic)

instance FromJSON BouncerUser
instance ToJSON BouncerUser

-- | One application instance, its bouncer chosen and resolved.
data PatroniInstance
    = PatroniInstance
    { pin_name :: Text
    , pin_ssh_user :: Text
    , pin_ssh_host :: Text
    , pin_bouncer :: Text
    , pin_bouncer_host :: Text
    , pin_bouncer_port :: Int
    , pin_database :: Text
    , pin_role :: Text
    , pin_passfile :: FilePath
    , pin_args :: [Text]
    , pin_connstring_flag :: Text
    , pin_binary :: FilePath
    , pin_replica_connstring_flag :: Maybe Text
    -- ^ the flag of a second, read-only connection string, to
    -- 'replicaAlias' of the database on the same bouncer. Absent from the
    -- JSON when 'Nothing'.
    , pin_replica_alias_suffix :: Maybe Text
    -- ^ as 'replicaAlias' takes it. Absent from the JSON when 'Nothing'.
    , pin_replica_connstring_file :: Maybe FilePath
    -- ^ the read-only connection string's file name
    -- ('App.replica_connstring_file'). Absent from the JSON when 'Nothing'.
    }
    deriving (Eq, Show, Generic)

instance FromJSON PatroniInstance where
    parseJSON = genericParseJSON omitNothing
instance ToJSON PatroniInstance where
    toJSON = genericToJSON omitNothing
    toEncoding = genericToEncoding omitNothing

-------------------------------------------------------------------------------
-- Monitoring (cp_monitoring), "ControlPlane.Patroni.Monitoring"

{- | Prometheus' node_exporter on one machine of the database tier. Every
machine gets the same one (machines may be shared between a box and a
bouncer, whose two self-calls then declare the same unit).
-}
data AgentSpec
    = AgentSpec
    { ag_listen_addr :: Text
    , ag_port :: Int
    , ag_units :: [Text]
    -- ^ the systemd units its systemd collector reports, by name.
    , ag_web_config :: Maybe FilePath
    -- ^ its pre-provisioned web configuration (TLS, basic auth;
    -- 'Monitoring.agent_web_config'), a path on the machine. Absent from the
    -- JSON when 'Nothing', so an agent without it is the same directive.
    , ag_hardened :: Maybe Bool
    -- ^ @Just True@: the unit is sandboxed ('Monitoring.hardening').
    -- Otherwise 'Nothing' (never @Just False@), left out of the JSON, so a
    -- directive without it has the bytes it had before the field.
    }
    deriving (Eq, Show, Generic)

instance FromJSON AgentSpec where
    parseJSON = genericParseJSON omitNothing
instance ToJSON AgentSpec where
    toJSON = genericToJSON omitNothing
    toEncoding = genericToEncoding omitNothing

{- | What a collector reads: one scrape-target file
("Salmon.Builtin.Nodes.Monitoring".'Monitoring.scrapeTargets'), written by
the deployment's node on the commanding machine. Getting it to the collector
(pointing Prometheus at it, or copying it) is the operator's.
-}
data CollectorSetup
    = CollectorSetup
    { cset_name :: Text
    -- ^ the deployment's name.
    , cset_scope :: Text
    , cset_file :: FilePath
    , cset_groups :: [ScrapeGroup]
    , cset_scrape_config :: Maybe ScrapeConfigSetup
    -- ^ the collector's scrape configuration, when the exporters serve TLS.
    -- Absent from the JSON when 'Nothing'.
    }
    deriving (Eq, Show, Generic)

instance FromJSON CollectorSetup where
    parseJSON = genericParseJSON omitNothing
instance ToJSON CollectorSetup where
    toJSON = genericToJSON omitNothing
    toEncoding = genericToEncoding omitNothing

{- | A Prometheus @scrape_config_files@ file, written beside the targets file
on the commanding machine: one job per kind of target over that file, the
node_exporter and HAProxy jobs over TLS with the credentials below, Patroni's
over plain HTTP with none. Every path but 'scs_file' is on the collector
and none is read here.
-}
data ScrapeConfigSetup
    = ScrapeConfigSetup
    { scs_file :: FilePath
    , scs_ca_file :: FilePath
    , scs_basic_auth :: Maybe ScrapeBasicAuth
    }
    deriving (Eq, Show, Generic)

instance FromJSON ScrapeConfigSetup
instance ToJSON ScrapeConfigSetup

-- | The username a collector sends and the file its password is in, on the collector.
data ScrapeBasicAuth
    = ScrapeBasicAuth
    { sba_username :: Text
    , sba_password_file :: FilePath
    }
    deriving (Eq, Show, Generic)

instance FromJSON ScrapeBasicAuth
instance ToJSON ScrapeBasicAuth

{- | PgBouncer's exporter on one bouncer
("Salmon.Builtin.Nodes.PgBouncer.Exporter"), and the stats user it logs in
as: in PgBouncer's @stats_users@ and auth file, its password from
'bst_password_file' on the bouncer (read at @up@\/@check@ only).
-}
data BouncerStats
    = BouncerStats
    { bst_user :: Text
    , bst_password_file :: FilePath
    , bst_listen_addr :: Text
    , bst_port :: Int
    , bst_web_config :: Maybe FilePath
    -- ^ the exporter's web configuration (TLS, basic auth), with
    -- @mon_security@ only: its 'msec_agent_web_config'. Omitted when absent,
    -- so a directive without it is the bytes it was.
    }
    deriving (Eq, Show, Generic)

-- omitNothing: no other field is a Maybe, so only the new key's absence differs
instance FromJSON BouncerStats where
    parseJSON = genericParseJSON omitNothing
instance ToJSON BouncerStats where
    toJSON = genericToJSON omitNothing
    toEncoding = genericToEncoding omitNothing

-- | Targets sharing their labels.
data ScrapeGroup
    = ScrapeGroup
    { sg_labels :: Map Text Text
    , sg_targets :: [ScrapeTarget]
    }
    deriving (Eq, Show, Generic)

instance FromJSON ScrapeGroup
instance ToJSON ScrapeGroup

data ScrapeTarget
    = ScrapeTarget
    { st_host :: Text
    , st_port :: Int
    }
    deriving (Eq, Show, Generic)

instance FromJSON ScrapeTarget
instance ToJSON ScrapeTarget

{- | The alert rule file ("ControlPlane.Patroni.Alerts"), written by the
deployment's node on the commanding machine beside the targets file.
Loading it into Prometheus (@rule_files@) is the operator's.
-}
data AlertRulesSetup
    = AlertRulesSetup
    { ars_name :: Text
    -- ^ the deployment's name, the @cp_deployment@ label every rule selects.
    , ars_scope :: Text
    , ars_file :: FilePath
    , ars_lag_bytes :: Integer
    , ars_lag_seconds :: Maybe Int
    -- ^ 'Nothing': no seconds rule.
    , ars_lag_for :: Text
    , ars_for :: Text
    , ars_kept_labels :: [Text]
    -- ^ the declaration's own target labels ('mon_labels''s names), kept by
    -- the rules that sum over the cluster, so an alert can still be routed
    -- on them.
    , ars_replica_listener :: Bool
    -- ^ whether the boxes have a replica listener (and a rule about it).
    }
    deriving (Eq, Show, Generic)

instance FromJSON AlertRulesSetup
instance ToJSON AlertRulesSetup

-------------------------------------------------------------------------------
-- etcd (@cp_etcd@)

-- | Paths of pre-provisioned TLS files, on the machine that reads them.
data TlsPaths
    = TlsPaths
    { tp_ca :: FilePath
    , tp_cert :: FilePath
    , tp_key :: FilePath
    }
    deriving (Eq, Show, Generic)

instance FromJSON TlsPaths
instance ToJSON TlsPaths

data PlannedEtcd
    = PlannedEtcd
    { pet_name :: Text
    , pet_ssh_user :: Text
    , pet_ssh_host :: Text
    , pet_setup :: EtcdSetup
    }
    deriving (Eq, Show, Generic)

instance FromJSON PlannedEtcd
instance ToJSON PlannedEtcd

-- | An etcd member as every member's configuration lists it.
data EtcdMemberSpec
    = EtcdMemberSpec
    { ems_name :: Text
    , ems_address :: Text
    , ems_join :: Bool
    -- ^ added to the running cluster rather than founding it.
    }
    deriving (Eq, Show, Generic)

instance FromJSON EtcdMemberSpec
instance ToJSON EtcdMemberSpec

{- | What one etcd machine evaluates ("Salmon.Builtin.Nodes.Etcd"): its
member, founding the cluster or joining it. Every member of a cluster
renders the same configuration but for its own name and addresses, and
@initial-cluster-state@.
-}
data EtcdSetup
    = EtcdSetup
    { eset_scope :: Text
    -- ^ the Patroni cluster this etcd serves (names nodes only).
    , eset_member :: Text
    -- ^ which of 'eset_members' this machine is.
    , eset_members :: [EtcdMemberSpec]
    , eset_client_port :: Int
    , eset_peer_port :: Int
    , eset_cluster_token :: Text
    , eset_data_dir :: FilePath
    , eset_config_file :: FilePath
    , eset_user :: Text
    , eset_peer_tls :: TlsPaths
    , eset_server_tls :: TlsPaths
    , eset_ready_timeout_seconds :: Int
    }
    deriving (Eq, Show, Generic)

instance FromJSON EtcdSetup
instance ToJSON EtcdSetup
