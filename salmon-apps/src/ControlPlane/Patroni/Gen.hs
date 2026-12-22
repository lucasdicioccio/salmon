{- | The Patroni variant's fan-out: one 'PatroniControlPlaneSeed' unfolded into
a Patroni cluster's members, HAProxy boxes, bouncer machines (PgBouncer),
application instances, load balancers and DNS fan-out. Pure, like
"ControlPlane.Gen", whose application, load-balancer, DNS and profile
derivations it reuses unchanged.

What differs from the pair's derivation, and why:

* __Nothing names a leader.__ Every member renders the same @patroni.yml@ but
  for its own name and address; which one leads is Patroni's to decide.
  HAProxy runs on its own boxes ('cp_haproxy_boxes', the owner's answer on PR
  388), each with one listener on every address sending to whichever member
  answers @GET \/primary@ ('Haproxy.Primary'); every box renders the same
  file. Each bouncer machine runs PgBouncer, routing every application's
  database to every box's listener, tried in order
  ('PgBouncer.leaderUpstreamInOrder': @host=a,b load_balance_hosts=disable@,
  so PgBouncer 1.24 or later). A failover changes no file anywhere.
* __Every bouncer lists every HAProxy box__ (the owner's answer on PR 388),
  so a box that is down stops no bouncer's traffic: PgBouncer's next server
  connection goes to the next box. The order is the bouncer's own
  ('haproxiesOfBouncer'): its pin ('pb_haproxy') first, else the box with the
  highest hash of its name and the box's ('labelHashBouncer'), then the
  others by that hash, so bouncers spread over the boxes while all answer,
  and removing a box keeps the others' order. Every box listens on one port
  (PgBouncer's host list takes one port for all; refused otherwise).
* __Roles and databases are made on a member, where it is not in recovery__
  (the same rule as the pair's applications node: catalog rows travel through
  the WAL). Every member runs the node; only the one leading at that moment
  acts. Each application's @pg_hba.conf@ lines (one per HAProxy box, as the
  members see it: HAProxy forwards TCP, so the connection comes from the box) are appended to the declared ones, which Patroni writes on every
  member; the declared ones must hold Patroni's own local replication line
  ('coversLocalReplication', refused otherwise).
* __One role and one database per application__, as in the pair variant
  ('roleOf', 'databaseOf'), the owner's decision on PR 373.
* __An instance's bouncer is chosen by its label__ ('labelHashBouncer'): the
  bouncer with the highest hash of @APP.LABEL@ and the bouncer's name
  (rendezvous hashing), unless the instance pins one. Adding or removing an
  instance moves no other instance; removing a bouncer moves only the
  instances that were on it, and adding one moves about one in N. The pair
  variant chooses the same way (both from "ControlPlane.Gen").
* __Sizes__: the profile's pool sizes go to every bouncer that leaves them
  unset (then the pair's defaults); its server settings to the cluster's
  /bootstrap/ parameters, under the ones the cluster declares. After the
  cluster exists, Patroni reads its parameters from etcd, not from this file:
  changing them is the cluster-config node's job
  ("Salmon.Builtin.Nodes.Patroni.ClusterConfig"), planned only when the
  cluster asks for it ('cluster_live_settings', 'plannedClusterConfig'):
  each declared parameter (the profile's and the cluster's own) at the value
  the cluster bootstraps with.
-}
module ControlPlane.Patroni.Gen (
    genPatroni,
    patroniProblems,
    clusterSpecOf,
    clusterHbaLines,
    coversLocalReplication,
    plannedHaproxies,
    plannedBouncers,
    plannedInstances,
    plannedClusterConfig,
    defaultSettleSeconds,
    labelHashBouncer,
    rendezvousScore,
    databaseMachines,
    patroniConfigOf,
    hostPort,
    haproxyConfigOf,
    bouncerConfigOf,
    leaderListener,
    replicaListener,
    replicaRole,
    replicaApps,
    memberPoolConnections,
    memberConnectionLimit,
    memberConnectionWarnings,
    haproxyOfBouncer,
    haproxiesOfBouncer,
    defaultLeaderPort,
    defaultBouncerPort,
    defaultReplicaPort,
    replicaConnectionOf,
    instanceSetup,
) where

import Data.Char (isAsciiLower, isDigit)
import Data.List (nub, sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Ord (Down (..))
import Data.Text (Text)
import qualified Data.Text as Text
import System.FilePath (takeDirectory, takeFileName, (</>))
import Text.Read (readMaybe)

import qualified Salmon.Builtin.Nodes.Haproxy as Haproxy
import qualified Salmon.Builtin.Nodes.Patroni as Patroni
import qualified Salmon.Builtin.Nodes.PgBouncer as PgBouncer
import qualified Salmon.Builtin.Nodes.PgBouncer.Exporter as Exporter
import qualified Salmon.Builtin.Nodes.Postgres as Postgres
import qualified Salmon.Builtin.Nodes.Self as Self
import qualified SreBox.AppInstance as App
import qualified SreBox.PostgresPair as Pair
import qualified SreBox.PostgresPairPrereqs as Prereqs

import ControlPlane.Gen (
    accountName,
    appListProblems,
    databaseOf,
    hostName,
    instanceNameOf,
    labelHashBouncer,
    labelWord,
    lbProblems,
    nameWord,
    passfileName,
    planDns,
    planLbs,
    plainPath,
    port,
    profileProblems,
    quoted,
    rendezvousScore,
    repeated,
    roleOf,
    showT,
    tierProblemsOn,
 )
import ControlPlane.Patroni.Alerts (alertRulesOf, alertsProblems)
import ControlPlane.Patroni.Monitoring (agentSpecOf, bouncerStatsOf, collectorOf, exporterConfigOf, haproxyMetricsCrtOf, haproxyMetricsPortOf, haproxyMetricsUserlistOf, monitoringProblems)
import ControlPlane.Patroni.Etcd (builtinTls, etcdPatroniHosts, etcdPatroniTls, etcdProblems, plannedEtcds)
import ControlPlane.Patroni.Seed
import ControlPlane.Seed (AppSeed (..), HardwareProfile (..), InstanceSeed (..))
import ControlPlane.Spec

-- | The plan, or everything wrong with the seed.
genPatroni :: Self.SelfPath -> PatroniControlPlaneSeed -> Either [Text] PatroniPlan
genPatroni self cp = case patroniProblems cp of
    [] ->
        Right
            PatroniPlan
                { ppl_name = cp.cp_name
                , ppl_cluster = cluster
                , ppl_members =
                    [ PlannedMember m (MemberSetup cluster m.ms_name (clusterApplications cp) (agentSpecOf <$> cp.cp_monitoring))
                    | m <- cluster.cs_members
                    ]
                , ppl_haproxies = plannedHaproxies cp
                , ppl_bouncers = plannedBouncers cp
                , ppl_instances = plannedInstances cp
                , ppl_lbs = planLbs cp.cp_lb cp.cp_apps
                , ppl_dns = planDns cp.cp_lb cp.cp_apps cp.cp_dns
                , ppl_self = self
                , ppl_cluster_config = plannedClusterConfig cp
                , ppl_scrape_targets = collectorOf cp.cp_name cluster (plannedHaproxies cp) (plannedBouncers cp) <$> cp.cp_monitoring
                , ppl_alert_rules = cp.cp_monitoring >>= alertRulesOf cp.cp_name cluster (plannedHaproxies cp) ((.rep_max_lag_bytes) =<< cp.cp_replicas)
                , ppl_etcd = plannedEtcds cluster.cs_scope <$> cp.cp_etcd
                }
    ps -> Left ps
  where
    cluster = clusterSpecOf cp

-------------------------------------------------------------------------------
-- Defaults

-- | HAProxy's leader listener on a box, when it declares none.
defaultLeaderPort :: Int
defaultLeaderPort = 5000

-- | HAProxy's replica listener on every box, when 'cp_replicas' declares none.
defaultReplicaPort :: Int
defaultReplicaPort = 5001

-- | PgBouncer's, when a bouncer declares none.
defaultBouncerPort :: Int
defaultBouncerPort = 6432

-- | How long the cluster is given to settle after a restart, when 'cluster_live_settings' says nothing.
defaultSettleSeconds :: Int
defaultSettleSeconds = 120

-------------------------------------------------------------------------------
-- Derivations

-- | The cluster as every member renders it.
clusterSpecOf :: PatroniControlPlaneSeed -> ClusterSpec
clusterSpecOf cp =
    ClusterSpec
        { cs_scope = c.cluster_scope
        , cs_namespace = fromMaybe "/service/" c.cluster_namespace
        , cs_etcd_hosts = maybe c.cluster_etcd_hosts etcdPatroniHosts cp.cp_etcd
        , cs_pg_version = c.cluster_pg_version
        , cs_pg_cluster = fromMaybe "main" c.cluster_pg_cluster
        , cs_pg_port = fromMaybe 5432 c.cluster_pg_port
        , cs_rest_port = fromMaybe 8008 c.cluster_rest_port
        , cs_config_dir = fromMaybe "/etc/patroni" c.cluster_config_dir
        , cs_secrets_file = c.cluster_secrets_file
        , cs_pg_hba = c.cluster_pg_hba <> [l | l <- clusterHbaLines cp, l `notElem` c.cluster_pg_hba]
        , cs_bootstrap_parameters =
            Map.unions
                [ fromMaybe Map.empty c.cluster_bootstrap_parameters
                , fromMaybe Map.empty (cp.cp_profile >>= (.profile_pg_settings))
                , Map.fromList Patroni.defaultBootstrapParameters
                ]
        , cs_packages = fromMaybe ["postgresql-" <> c.cluster_pg_version, "python3-etcd"] c.cluster_packages
        , cs_failsafe_at_bootstrap = c.cluster_failsafe_at_bootstrap
        , cs_etcd_tls = etcdPatroniTls <$> cp.cp_etcd
        , cs_members =
            [ MemberSpec
                { ms_name = m.cm_name
                , ms_ssh_user = m.cm_ssh_user
                , ms_ssh_host = m.cm_ssh_host
                , ms_address = fromMaybe m.cm_ssh_host m.cm_address
                }
            | m <- c.cluster_members
            ]
        }
  where
    c = cp.cp_patroni

{- | The cluster-config node's keys, when the cluster asks for its settings
after bootstrap: every key the declaration names, the profile's
'profile_pg_settings' and the cluster's own 'cluster_bootstrap_parameters',
each with the value the cluster bootstraps with ('cs_bootstrap_parameters',
so a declared bootstrap parameter wins over the profile's, as it does
there). Salmon's own defaults ('Patroni.defaultBootstrapParameters') are
not declared and are not owned. Nothing when the cluster does not ask;
nothing either when neither names a key ('patroniProblems' refuses that).

No key is classified by when Postgres can change it: every one is patched
into the DCS, and one that needs a restart is reported @pending_restart@ by
the members and restarted by the rolling nodes. The keys Patroni holds
itself ('patroniOwned') are refused at graph build, here as at bootstrap.
-}
plannedClusterConfig :: PatroniControlPlaneSeed -> Maybe PlannedClusterConfig
plannedClusterConfig cp = do
    live <- cp.cp_patroni.cluster_live_settings
    let declared = liveDeclared cp
    if Map.null declared
        then Nothing
        else
            Just
                PlannedClusterConfig
                    { pcc_parameters = Map.restrictKeys (clusterSpecOf cp).cs_bootstrap_parameters (Map.keysSet declared)
                    , pcc_rest_credentials_file = live.live_rest_credentials_file
                    , pcc_settle_seconds = fromMaybe defaultSettleSeconds live.live_settle_seconds
                    }

-- | The parameters the declaration names: the cluster's bootstrap parameters over the profile's settings.
liveDeclared :: PatroniControlPlaneSeed -> Map.Map Text Text
liveDeclared cp =
    Map.union
        (fromMaybe Map.empty cp.cp_patroni.cluster_bootstrap_parameters)
        (fromMaybe Map.empty (cp.cp_profile >>= (.profile_pg_settings)))

{- | One @pg_hba.conf@ line per application role and HAProxy box (as the
members see it: the connection the member accepts is the box's): the pair's
own rendering ('Prereqs.hbaLines').
-}
clusterHbaLines :: PatroniControlPlaneSeed -> [Text]
clusterHbaLines cp =
    Prereqs.hbaLines
        Prereqs.defaultPrereqs
            { Prereqs.prereq_applications =
                [ Prereqs.Application
                    { Prereqs.app_role = roleOf app
                    , Prereqs.app_database = databaseOf app
                    , Prereqs.app_passfile = cp.cp_member_passfile_dir </> passfileName app
                    , Prereqs.app_clients = nub [fromMaybe h.hb_ssh_host h.hb_for_members | h <- cp.cp_haproxy_boxes]
                    , Prereqs.app_hba_method = cp.cp_hba_method
                    }
                | app <- cp.cp_apps
                ]
            }

{- | Whether a declared @pg_hba.conf@ line lets Patroni's own replication
connection to its own Postgres in: a @host@ or @hostnossl@ line whose
databases include @replication@ and whose address is @127.0.0.1\/32@,
@127.0.0.0\/8@ or @samehost@ (whatever its method). A declaration without
one is refused ('patroniProblems').

Patroni (4.0, with @postgresql.listen@ on @0.0.0.0@ and
@use_unix_socket_repl@ unset, as 'Patroni.renderPatroni' has it) asks a
replica's own Postgres for its timeline and position over a replication
connection to @127.0.0.1@, with the replication credentials of the secrets
fragment. Without a line for it, it logs "Can not fetch local timeline and lsn
from replication connection" at every REST call (each HAProxy check) and
reports no timeline for the replica (seen on qemu guests, feature
@27f85646@). PR 449 added the line when the declaration lacked it; the
owner's follow-up (projectz feature @3ab5b375@, PR 453) is that the
declaration must carry it, so a declaration without it is refused with the
line to add, and nothing is added behind its back.
-}
coversLocalReplication :: Text -> Bool
coversLocalReplication l = case Text.words l of
    (kind : dbs : _user : addr : _)
        | kind `elem` ["host", "hostnossl"]
        , "replication" `elem` Text.splitOn "," dbs ->
            addr `elem` ["127.0.0.1/32", "127.0.0.0/8", "samehost"]
    _ -> False

clusterApplications :: PatroniControlPlaneSeed -> [ClusterApplication]
clusterApplications cp =
    [ ClusterApplication (roleOf app) (databaseOf app) (cp.cp_member_passfile_dir </> passfileName app)
    | app <- cp.cp_apps
    ]

{- | Every HAProxy box, each routing to whichever member leads. Every box
renders the same file but for its name: its limit is what /every/ bouncer may
open (a pool per role), so that one box left alone still never queues what
PgBouncer was told it could have, and moving a bouncer to another box changes
no box's file.
-}
plannedHaproxies :: PatroniControlPlaneSeed -> [PlannedHaproxy]
plannedHaproxies cp =
    [ PlannedHaproxy
        { pha_name = h.hb_name
        , pha_ssh_user = h.hb_ssh_user
        , pha_ssh_host = h.hb_ssh_host
        , pha_for_bouncers = fromMaybe h.hb_ssh_host h.hb_for_bouncers
        , pha_setup =
            HaproxySetup
                { hset_name = h.hb_name
                , hset_scope = cluster.cs_scope
                , hset_members = cluster.cs_members
                , hset_pg_port = cluster.cs_pg_port
                , hset_rest_port = cluster.cs_rest_port
                , hset_listen_port = fromMaybe defaultLeaderPort h.hb_listen_port
                , hset_maxconn = max 100 (uncurry (+) (memberPoolConnections cp))
                , hset_replicas = haproxyReplicas <$> cp.cp_replicas
                , hset_metrics_port = haproxyMetricsPortOf <$> cp.cp_monitoring
                , hset_metrics_crt = haproxyMetricsCrtOf =<< cp.cp_monitoring
                , hset_metrics_userlist = haproxyMetricsUserlistOf =<< cp.cp_monitoring
                , hset_agent = agentSpecOf <$> cp.cp_monitoring
                }
        }
    | h <- cp.cp_haproxy_boxes
    ]
  where
    cluster = clusterSpecOf cp
    haproxyReplicas :: ReplicasSeed -> HaproxyReplicas
    haproxyReplicas r = HaproxyReplicas (fromMaybe defaultReplicaPort r.rep_port) r.rep_max_lag_bytes (if r.rep_leader_fallback == Just True then Just True else Nothing)

{- | The applications that asked for a read-only connection string
('rep_apps'), in declaration order; none without 'cp_replicas'. Each adds
one pool per bouncer (its role on 'replicaAlias'), which is counted in every
box's connection limit.
-}
replicaApps :: PatroniControlPlaneSeed -> [AppSeed]
replicaApps cp = case cp.cp_replicas of
    Nothing -> []
    Just r -> [app | app <- cp.cp_apps, app.app_name `elem` map (.ra_app) r.rep_apps]

{- | The server connections the bouncers' pools may open on one member, as
(through the leader listener, through the replica listener): every bouncer's
'poolSizeOf' times the applications it routes through each ('cp_apps', and
'replicaApps', none without 'cp_replicas'). Their sum is also every box's
'hset_maxconn', before its floor of 100. The number of boxes does not
multiply it: a pool is PgBouncer's, whichever box each of its connections
goes through.

Both land on one member in the worst case: any member may lead, a single
replica left gets every replica pool, and with 'rep_leader_fallback' the
leader passes the replica listener's check too. Without the fallback the two
only overlap around a promotion, until HAProxy's checks have marked the new
leader down on the replica listener; they are summed all the same.
-}
memberPoolConnections :: PatroniControlPlaneSeed -> (Int, Int)
memberPoolConnections cp = (pools * length cp.cp_apps, pools * length (replicaApps cp))
  where
    pools = sum [poolSizeOf cp b | b <- cp.cp_bouncers]

{- | What a member is declared to accept, as (@max_connections@, the slots of
it the applications' roles cannot use): the cluster's bootstrap parameters
(its own, then the profile's), else PostgreSQL's and Patroni's defaults, 100
and @superuser_reserved_connections@ 3, plus @reserved_connections@
(PostgreSQL 16) when declared. The roles are never superusers
('patroniProblems' refuses @postgres@). 'Nothing' when a declared value is
not a plain integer: there is nothing to compare.
-}
memberConnectionLimit :: PatroniControlPlaneSeed -> Maybe (Int, Int)
memberConnectionLimit cp = do
    maxConn <- setting "max_connections" 100
    superuser <- setting "superuser_reserved_connections" 3
    reserved <- setting "reserved_connections" 0
    pure (maxConn, superuser + reserved)
  where
    params = (clusterSpecOf cp).cs_bootstrap_parameters
    setting :: Text -> Int -> Maybe Int
    setting k def = maybe (Just def) (readMaybe . Text.unpack . Text.strip) (Map.lookup k params)

{- | Says so when the bouncers' pools, all full ('memberPoolConnections'),
exceed what a member's @max_connections@ leaves the applications' roles
('memberConnectionLimit'): PostgreSQL then refuses connections under load
("too many clients already"), which no PgBouncer or HAProxy limit prevents.

A warning (@config@ prints it on stderr), deliberately not one of
'patroniProblems': pools larger than the server's limit are a legitimate
choice when they are not expected to fill together, declarations that do so
were accepted before this check, and the running value may differ from the
declared one, since a bootstrap parameter is read once and @patronictl
edit-config@ changes it afterwards.
-}
memberConnectionWarnings :: PatroniControlPlaneSeed -> [Text]
memberConnectionWarnings cp =
    [ "the bouncers' pools may open "
        <> showT demand
        <> " connections on one member ("
        <> showT leader
        <> " through the leader listener, "
        <> showT replica
        <> " through the replica listener), but its max_connections "
        <> showT maxConn
        <> " leaves the applications' roles "
        <> showT (maxConn - kept)
        <> " ("
        <> showT kept
        <> " are reserved): raise max_connections to at least "
        <> showT (demand + kept)
        <> " (a running cluster takes it through cluster_live_settings or patronictl edit-config), or lower the bouncers' default pool size"
    | Just (maxConn, kept) <- [memberConnectionLimit cp]
    , demand > maxConn - kept
    ]
  where
    (leader, replica) = memberPoolConnections cp
    demand = leader + replica

{- | The HAProxy box a bouncer tries first: its pin, else the one with the
highest 'rendezvousScore' of the bouncer's name and the box's. Removing a box
moves only the bouncers that were on it.
-}
haproxyOfBouncer :: PatroniControlPlaneSeed -> BouncerSeed -> Maybe Text
haproxyOfBouncer cp b = case haproxiesOfBouncer cp b of
    (h : _) -> Just h
    [] -> Nothing

{- | Every HAProxy box, in the order a bouncer's PgBouncer tries them: its
pin ('pb_haproxy') first, then the boxes by decreasing 'rendezvousScore' of
the bouncer's name and the box's (ties to the smaller name), so the first is
'labelHashBouncer''s choice when nothing is pinned. Removing a box keeps the
others' order; a pin only moves its box to the front. A pin to no box is
listed as is (and refused by 'patroniProblems').
-}
haproxiesOfBouncer :: PatroniControlPlaneSeed -> BouncerSeed -> [Text]
haproxiesOfBouncer cp b = maybe ranked (\p -> p : filter (/= p) ranked) b.pb_haproxy
  where
    ranked = sortOn (\h -> (Down (rendezvousScore b.pb_name h), h)) (nub (map (.hb_name) cp.cp_haproxy_boxes))

-- | Every bouncer machine, routing every application's database through every HAProxy box, in its order.
plannedBouncers :: PatroniControlPlaneSeed -> [PlannedBouncer]
plannedBouncers cp =
    [ PlannedBouncer
        { pbo_name = b.pb_name
        , pbo_ssh_user = b.pb_ssh_user
        , pbo_ssh_host = b.pb_ssh_host
        , pbo_for_apps = fromMaybe b.pb_ssh_host b.pb_for_apps
        , pbo_setup =
            BouncerSetup
                { bset_name = b.pb_name
                , bset_scope = cp.cp_patroni.cluster_scope
                , bset_haproxies = map (.pha_name) resolved
                , bset_haproxy_hosts = map (.pha_for_bouncers) resolved
                , bset_haproxy_port = case resolved of
                    (h : _) -> h.pha_setup.hset_listen_port
                    [] -> 0
                , bset_listen_port = fromMaybe defaultBouncerPort b.pb_listen_port
                , bset_databases = nub (map databaseOf cp.cp_apps)
                , bset_users = [BouncerUser (roleOf app) (cp.cp_bouncer_password_dir </> Text.unpack (roleOf app)) | app <- cp.cp_apps]
                , bset_max_client_conn = sized cp b.pb_max_client_conn (.profile_bouncer_max_client_conn) Pair.defaultMaxClientConn
                , bset_default_pool_size = poolSizeOf cp b
                , bset_server_login_retry = b.pb_server_login_retry
                , bset_replicas =
                    (\r -> BouncerReplicas (fromMaybe defaultReplicaPort r.rep_port) (nub (map databaseOf (replicaApps cp))) r.rep_alias_suffix)
                        <$> cp.cp_replicas
                , bset_agent = agentSpecOf <$> cp.cp_monitoring
                , bset_stats = bouncerStatsOf =<< cp.cp_monitoring
                , bset_pgbouncer_from_pgdg = if b.pb_pgbouncer_from_pgdg == Just True then Just True else Nothing
                }
        }
    | b <- cp.cp_bouncers
    , let resolved = [h | n <- haproxiesOfBouncer cp b, h <- take 1 [h | h <- haproxies, h.pha_name == n]]
    ]
  where
    haproxies = plannedHaproxies cp

poolSizeOf :: PatroniControlPlaneSeed -> BouncerSeed -> Int
poolSizeOf cp b = sized cp b.pb_default_pool_size (.profile_bouncer_default_pool_size) Pair.defaultPoolSize

-- | The declared size, else the profile's, else the default.
sized :: PatroniControlPlaneSeed -> Maybe Int -> (HardwareProfile -> Maybe Int) -> Int -> Int
sized cp declared fromProfile def = fromMaybe def (maybe declared (\p -> orElse declared (fromProfile p)) cp.cp_profile)
  where
    orElse (Just x) _ = Just x
    orElse Nothing y = y

-- | Every instance, named @APP.LABEL@, its bouncer pinned or chosen by 'labelHashBouncer'.
plannedInstances :: PatroniControlPlaneSeed -> [PatroniInstance]
plannedInstances cp =
    [ PatroniInstance
        { pin_name = name
        , pin_ssh_user = i.inst_ssh_user
        , pin_ssh_host = i.inst_ssh_host
        , pin_bouncer = bouncer
        , pin_bouncer_host = maybe "" (.pbo_for_apps) resolved
        , pin_bouncer_port = maybe 0 (.pbo_setup.bset_listen_port) resolved
        , pin_database = databaseOf app
        , pin_role = roleOf app
        , pin_passfile = cp.cp_app_passfile_dir </> passfileName app
        , pin_args = app.app_args
        , pin_connstring_flag = app.app_connstring_flag
        , pin_binary = app.app_binary
        , pin_replica_connstring_flag = (\(_, ra) -> ra.ra_connstring_flag) <$> asking
        , -- only an asking application's instance carries the names, and
          -- only declared ones: an undeclared name is the default, rendered
          -- as before the fields existed
          pin_replica_alias_suffix = (\(r, _) -> r.rep_alias_suffix) =<< asking
        , pin_replica_connstring_file = (\(r, _) -> r.rep_connstring_file) =<< asking
        }
    | app <- cp.cp_apps
    , i <- app.app_instances
    , let name = instanceNameOf app i
          bouncer = fromMaybe "" (maybe (labelHashBouncer bouncerNames name) Just i.inst_bouncer)
          resolved = case [b | b <- bouncers, b.pbo_name == bouncer] of
            (b : _) -> Just b
            [] -> Nothing
          asking = case [(r, ra) | Just r <- [cp.cp_replicas], ra <- r.rep_apps, ra.ra_app == app.app_name] of
            (x : _) -> Just x
            [] -> Nothing
    ]
  where
    bouncers = plannedBouncers cp
    bouncerNames = map (.pbo_name) bouncers

{- | Every port the declaration puts on a machine, by ssh host, other than
etcd's own: what an etcd member sharing the machine must not take.
-}
occupiedPorts :: PatroniControlPlaneSeed -> [(Text, Int, Text)]
occupiedPorts cp =
    concat
        [ [(m.cm_ssh_host, cluster.cs_pg_port, "Postgres (member " <> m.cm_name <> ")"), (m.cm_ssh_host, cluster.cs_rest_port, "Patroni's REST API (member " <> m.cm_name <> ")")]
        | m <- cp.cp_patroni.cluster_members
        ]
        <> [(h.hb_ssh_host, fromMaybe defaultLeaderPort h.hb_listen_port, "the HAProxy box " <> h.hb_name) | h <- cp.cp_haproxy_boxes]
        <> [(h.hb_ssh_host, fromMaybe defaultReplicaPort r.rep_port, "the HAProxy box " <> h.hb_name <> "'s replica listener") | Just r <- [cp.cp_replicas], h <- cp.cp_haproxy_boxes]
        <> [(h.hb_ssh_host, haproxyMetricsPortOf mon, "the HAProxy box " <> h.hb_name <> "'s exporter") | Just mon <- [cp.cp_monitoring], h <- cp.cp_haproxy_boxes]
        <> [(b.pb_ssh_host, fromMaybe defaultBouncerPort b.pb_listen_port, "the bouncer " <> b.pb_name) | b <- cp.cp_bouncers]
        <> [(b.pb_ssh_host, st.bst_port, "the bouncer " <> b.pb_name <> "'s pgbouncer_exporter") | Just mon <- [cp.cp_monitoring], Just st <- [bouncerStatsOf mon], b <- cp.cp_bouncers]
        <> [(machine, (agentSpecOf mon).ag_port, "node_exporter") | Just mon <- [cp.cp_monitoring], machine <- nub (map (.cm_ssh_host) cp.cp_patroni.cluster_members <> map (.hb_ssh_host) cp.cp_haproxy_boxes <> map (.pb_ssh_host) cp.cp_bouncers)]
  where
    cluster = clusterSpecOf cp

-- | The machines of the database tier, by every name the declaration reaches them at.
databaseMachines :: PatroniControlPlaneSeed -> [Text]
databaseMachines cp =
    nub $
        concat [m.cm_ssh_host : maybe [] pure m.cm_address | m <- cp.cp_patroni.cluster_members]
            <> concat [h.hb_ssh_host : maybe [] pure h.hb_for_members <> maybe [] pure h.hb_for_bouncers | h <- cp.cp_haproxy_boxes]
            <> map (.pb_ssh_host) cp.cp_bouncers

-------------------------------------------------------------------------------
-- What the targets run, as the builtins take it

-- | The builtin's configuration for one member.
patroniConfigOf :: ClusterSpec -> MemberSpec -> Patroni.PatroniConfig
patroniConfigOf c m =
    Patroni.PatroniConfig
        { Patroni.pat_scope = c.cs_scope
        , Patroni.pat_namespace = c.cs_namespace
        , Patroni.pat_name = m.ms_name
        , Patroni.pat_etcd_hosts = c.cs_etcd_hosts
        , Patroni.pat_etcd_tls = builtinTls <$> c.cs_etcd_tls
        , Patroni.pat_rest_listen = "0.0.0.0:" <> showT c.cs_rest_port
        , Patroni.pat_rest_connect_address = hostPort m.ms_address c.cs_rest_port
        , Patroni.pat_pg_version = c.cs_pg_version
        , Patroni.pat_pg_cluster = c.cs_pg_cluster
        , Patroni.pat_pg_listen = "0.0.0.0:" <> showT c.cs_pg_port
        , Patroni.pat_pg_connect_address = hostPort m.ms_address c.cs_pg_port
        , Patroni.pat_pg_hba = c.cs_pg_hba
        , Patroni.pat_bootstrap_parameters = Map.toList c.cs_bootstrap_parameters
        , Patroni.pat_config_dir = c.cs_config_dir
        , Patroni.pat_secrets_file = c.cs_secrets_file
        , Patroni.pat_user = "postgres"
        , Patroni.pat_binary = "/usr/bin/patroni"
        , Patroni.pat_ready_timeout_seconds = 120
        , Patroni.pat_archive = Nothing
        , Patroni.pat_tags = Patroni.noTags
        , Patroni.pat_failsafe_at_bootstrap = fromMaybe True c.cs_failsafe_at_bootstrap
        }

hostPort :: Text -> Int -> Text
hostPort h p
    | ":" `Text.isInfixOf` h = "[" <> h <> "]:" <> showT p
    | otherwise = h <> ":" <> showT p

-- | A HAProxy box's leader listener, on every address, on the given port.
leaderListener :: Int -> Haproxy.Listener
leaderListener p = Haproxy.Listener "leader" "*" p Haproxy.Primary

{- | A HAProxy box's replica listener, on every address: whichever members
answer @\/replica@ (@\/replica?lag=N@ with a bound), by least connections;
with 'hrep_leader_fallback', @\/read-only@ (@\/read-only?lag=N@), which the
leader answers too.
-}
replicaListener :: HaproxyReplicas -> Haproxy.Listener
replicaListener r = Haproxy.Listener "replicas" "*" r.hrep_port (replicaRole r)

-- | What a box's replica listener asks each member.
replicaRole :: HaproxyReplicas -> Haproxy.Role
replicaRole r
    | r.hrep_leader_fallback == Just True = maybe Haproxy.ReadOnly Haproxy.ReadOnlyWithin r.hrep_max_lag_bytes
    | otherwise = maybe Haproxy.Replica Haproxy.ReplicaWithin r.hrep_max_lag_bytes

{- | HAProxy on a box: one listener, to whichever member leads, then the
replica listener if the box has one. Its connection limit (also each
member's, per listener) is 'hset_maxconn'.
-}
haproxyConfigOf :: HaproxySetup -> Haproxy.HaproxyConfig
haproxyConfigOf s =
    (Haproxy.patroniRouter members)
        { Haproxy.haproxy_listeners = leaderListener s.hset_listen_port : maybe [] (pure . replicaListener) s.hset_replicas
        , Haproxy.haproxy_maxconn = s.hset_maxconn
        , Haproxy.haproxy_prometheus = (,) "*" <$> s.hset_metrics_port
        , Haproxy.haproxy_prometheus_crt = s.hset_metrics_crt
        , Haproxy.haproxy_prometheus_userlist = s.hset_metrics_userlist
        }
  where
    members = [Haproxy.Member m.ms_name m.ms_address s.hset_pg_port s.hset_rest_port | m <- s.hset_members]

{- | PgBouncer on a bouncer machine: every database through every HAProxy
box's leader listener, in the bouncer's order
('PgBouncer.leaderUpstreamInOrder'), every role's password from its file
('PgBouncer.ScramAuth', so it answers an @md5@ or a @scram-sha-256@
upstream), transaction pooling as the pair's bouncers. With 'bset_stats',
the exporter's stats user too (auth file, @stats_users@) and
@ignore_startup_parameters = extra_float_digits@, which its driver needs;
without, nothing of it is rendered.
-}
bouncerConfigOf :: BouncerSetup -> Either Text PgBouncer.BouncerConfig
bouncerConfigOf s = do
    leaderDbs <- traverse (\d -> PgBouncer.BouncerDatabase d <$> PgBouncer.leaderUpstreamInOrder s.bset_haproxy_hosts (leaderListener s.bset_haproxy_port) d) s.bset_databases
    readDbs <- case s.bset_replicas of
        Nothing -> pure []
        Just r ->
            -- the lag bound is the box's business; any replica role renders the same alias
            traverse
                (\d -> PgBouncer.BouncerDatabase (replicaAlias r.brep_alias_suffix d) <$> PgBouncer.replicaUpstreamInOrder s.bset_haproxy_hosts (replicaListener (HaproxyReplicas r.brep_port Nothing Nothing)) d)
                r.brep_databases
    let dbs = leaderDbs <> readDbs
    pure
        PgBouncer.BouncerConfig
            { PgBouncer.bouncer_config_dir = "/etc/pgbouncer"
            , PgBouncer.bouncer_listen_addr = "*"
            , PgBouncer.bouncer_listen_port = s.bset_listen_port
            , PgBouncer.bouncer_databases = dbs
            , PgBouncer.bouncer_users = [PgBouncer.AuthUserPasswordFile u.bu_role u.bu_password_file | u <- s.bset_users] <> [Exporter.statsAuthUser e | Just e <- [exporter]]
            , PgBouncer.bouncer_pool_mode = PgBouncer.TransactionPooling
            , PgBouncer.bouncer_max_client_conn = s.bset_max_client_conn
            , PgBouncer.bouncer_default_pool_size = s.bset_default_pool_size
            , PgBouncer.bouncer_server_login_retry = s.bset_server_login_retry
            , PgBouncer.bouncer_admin_users = []
            , PgBouncer.bouncer_routing_file = Nothing
            , PgBouncer.bouncer_auth = PgBouncer.ScramAuth
            , PgBouncer.bouncer_stats_users = [e.exporter_stats_user | Just e <- [exporter]]
            , PgBouncer.bouncer_ignore_startup_parameters = concat [PgBouncer.exporterStartupParameters | Just _ <- [exporter]]
            }
  where
    exporter = exporterConfigOf s.bset_listen_port <$> s.bset_stats

-------------------------------------------------------------------------------
-- Refusals

-- | Everything wrong with a seed; empty exactly when 'genPatroni' succeeds.
patroniProblems :: PatroniControlPlaneSeed -> [Text]
patroniProblems cp =
    concat
        [ ["the deployment's name " <> quoted cp.cp_name <> " is not made of letters, digits, '.', '_' and '-'" | not (nameWord cp.cp_name)]
        , clusterProblems
        , [ "the cluster " <> quoted c.cluster_scope <> " has no bouncer for the applications to connect through"
          | not (null cp.cp_apps)
          , null cp.cp_bouncers
          ]
        , [ "the cluster " <> quoted c.cluster_scope <> " has no HAProxy box for the bouncers to route through"
          | not (null cp.cp_bouncers)
          , null cp.cp_haproxy_boxes
          ]
        , concatMap haproxyProblems cp.cp_haproxy_boxes
        , ["two HAProxy boxes named " <> quoted n | n <- repeated (map (.hb_name) cp.cp_haproxy_boxes)]
        , [ "the HAProxy boxes listen on different ports ("
            <> Text.intercalate ", " [quoted h.pha_name <> " on " <> showT h.pha_setup.hset_listen_port | h <- plannedHaproxies cp]
            <> "): every bouncer lists every box in one PgBouncer host list, which takes one port for all"
          | length (nub [h.pha_setup.hset_listen_port | h <- plannedHaproxies cp]) > 1
          ]
        , [ "two HAProxy boxes are reached by the bouncers at " <> quoted a
          | a <- repeated [h.pha_for_bouncers | h <- plannedHaproxies cp]
          ]
        , concatMap bouncerProblems cp.cp_bouncers
        , ["two bouncers named " <> quoted n | n <- repeated (map (.pb_name) cp.cp_bouncers)]
        , [ "the HAProxy box " <> quoted h.hb_name <> " and the bouncer " <> quoted b.pb_name <> " both listen on port " <> showT p <> " of " <> quoted b.pb_ssh_host
          | b <- cp.cp_bouncers
          , h <- cp.cp_haproxy_boxes
          , h.hb_ssh_host == b.pb_ssh_host
          , let p = fromMaybe defaultBouncerPort b.pb_listen_port
          , p == fromMaybe defaultLeaderPort h.hb_listen_port
          ]
        , [ "the HAProxy box " <> quoted h.hb_name <> "'s replica listener and the bouncer " <> quoted b.pb_name <> " both listen on port " <> showT p <> " of " <> quoted b.pb_ssh_host
          | Just r <- [cp.cp_replicas]
          , b <- cp.cp_bouncers
          , h <- cp.cp_haproxy_boxes
          , h.hb_ssh_host == b.pb_ssh_host
          , let p = fromMaybe defaultBouncerPort b.pb_listen_port
          , p == fromMaybe defaultReplicaPort r.rep_port
          ]
        , foldMap replicasProblems cp.cp_replicas
        , foldMap (etcdProblems (occupiedPorts cp) c) cp.cp_etcd
        , foldMap (monitoringProblems cp.cp_name cluster (plannedHaproxies cp) (plannedBouncers cp) (fromMaybe defaultReplicaPort . (.rep_port) <$> cp.cp_replicas)) cp.cp_monitoring
        , foldMap alertsProblems cp.cp_monitoring
        , ["cp_hba_method " <> quoted cp.cp_hba_method <> " is neither md5 nor scram-sha-256" | cp.cp_hba_method `notElem` ["md5", "scram-sha-256"]]
        , [ field <> " " <> quoted (Text.pack d) <> " is not an absolute path"
          | (field, d) <- [("cp_member_passfile_dir", cp.cp_member_passfile_dir), ("cp_app_passfile_dir", cp.cp_app_passfile_dir), ("cp_bouncer_password_dir", cp.cp_bouncer_password_dir)]
          , not (plainPath d)
          ]
        , appListProblems cp.cp_apps
        , [ "application " <> quoted app.app_name <> ": the database " <> quoted (databaseOf app) <> " is not a plain identifier"
          | app <- cp.cp_apps
          , not (identifier (databaseOf app))
          ]
        , [ "application " <> quoted app.app_name <> ": the role " <> quoted (roleOf app) <> " is the cluster's superuser"
          | app <- cp.cp_apps
          , roleOf app == "postgres"
          ]
        , [ "application " <> quoted app.app_name <> ": the instance " <> quoted i.inst_label <> " pins " <> quoted b <> ", which is not a bouncer"
          | app <- cp.cp_apps
          , i <- app.app_instances
          , Just b <- [i.inst_bouncer]
          , b `notElem` map (.pb_name) cp.cp_bouncers
          ]
        , concatMap instanceProblems (plannedInstances cp)
        , lbProblems cp.cp_lb cp.cp_apps cp.cp_dns
        , foldMap (profileProblems cp.cp_apps) cp.cp_profile
        , tierProblemsOn (databaseMachines cp) cp.cp_profile cp.cp_apps
        , -- what the builtins refuse, on what was derived
          concat [Haproxy.validate (haproxyConfigOf h.pha_setup) | h <- plannedHaproxies cp, not (null h.pha_setup.hset_members)]
        , ["bouncer " <> b.pbo_name <> ": " <> e | b <- plannedBouncers cp, not (null b.pbo_setup.bset_haproxy_hosts), Left e <- [bouncerConfigOf b.pbo_setup]]
        ]
  where
    c = cp.cp_patroni
    cluster = clusterSpecOf cp

    clusterProblems =
        concat
            [ ["the cluster's scope " <> quoted c.cluster_scope <> " is not made of letters, digits, '.', '_' and '-'" | not (nameWord c.cluster_scope)]
            , [ "the cluster's namespace " <> quoted cluster.cs_namespace <> " is not a /path/ of letters, digits, '.', '_' and '-'"
              | not (namespaceWord cluster.cs_namespace)
              ]
            , ["the cluster has no etcd host" | null c.cluster_etcd_hosts, Nothing <- [cp.cp_etcd]]
            , ["the etcd host " <> quoted h <> " is not host:port" | h <- c.cluster_etcd_hosts, not (hostPortWord h)]
            , ["the cluster's Postgres version " <> quoted c.cluster_pg_version <> " is not a major version" | Text.null c.cluster_pg_version || not (Text.all isDigit c.cluster_pg_version)]
            , ["the cluster's Postgres cluster name " <> quoted cluster.cs_pg_cluster <> " is not lower-case letters, digits, '-' and '_'" | not (labelWord cluster.cs_pg_cluster)]
            , [field <> " " <> showT p <> " is not a port" | (field, p) <- [("cluster_pg_port", cluster.cs_pg_port), ("cluster_rest_port", cluster.cs_rest_port)], not (port p)]
            , ["cluster_pg_port and cluster_rest_port are both " <> showT cluster.cs_pg_port | cluster.cs_pg_port == cluster.cs_rest_port]
            , ["the cluster's config directory " <> quoted (Text.pack cluster.cs_config_dir) <> " is not an absolute path" | not (plainPath cluster.cs_config_dir)]
            , [ "the cluster's secrets file " <> quoted (Text.pack c.cluster_secrets_file) <> " is not a file of its config directory " <> quoted (Text.pack cluster.cs_config_dir)
              | not (plainPath c.cluster_secrets_file) || takeDirectory c.cluster_secrets_file /= stripSlash cluster.cs_config_dir || takeFileName c.cluster_secrets_file == "patroni.yml"
              ]
            , ["a pg_hba line has a line break or is empty: " <> quoted l | l <- c.cluster_pg_hba, Text.null (Text.strip l) || Text.any (`elem` ("\n\r" :: String)) l]
            , [ "cluster_pg_hba has no \"local all postgres peer\" line (or \"local all all peer\"): the applications' roles are made through it"
              | not (any localPeer c.cluster_pg_hba)
              ]
            , [ "cluster_pg_hba has no local replication line for Patroni's own replication connection to its Postgres (add \"host replication all 127.0.0.1/32 "
                    <> cp.cp_hba_method
                    <> "\"; a host or hostnossl replication line from 127.0.0.1/32, 127.0.0.0/8 or samehost will do): without it Patroni cannot read a replica's timeline and logs an error at every REST call"
              | not (any coversLocalReplication c.cluster_pg_hba)
              ]
            , ["the bootstrap parameter " <> quoted k <> " is not a setting name" | k <- Map.keys cluster.cs_bootstrap_parameters, not (settingName k)]
            , ["the bootstrap parameter " <> quoted k <> " is Patroni's own" | k <- Map.keys cluster.cs_bootstrap_parameters, k `elem` patroniOwned]
            , ["the bootstrap parameter " <> quoted k <> "'s value has a line break" | (k, v) <- Map.toList cluster.cs_bootstrap_parameters, Text.any (`elem` ("\n\r" :: String)) v]
            , ["a package name " <> quoted p <> " is not a Debian package name" | p <- cluster.cs_packages, not (packageName p)]
            , foldMap liveProblems c.cluster_live_settings
            , ["the cluster has no member" | null c.cluster_members]
            , concatMap memberProblems c.cluster_members
            , ["two members named " <> quoted n | n <- repeated (map (.cm_name) c.cluster_members)]
            , ["two members at " <> quoted a | a <- repeated (map (.ms_address) cluster.cs_members)]
            ]

    liveProblems :: LiveSettingsSeed -> [Text]
    liveProblems live =
        concat
            [ [ "cluster_live_settings is declared, but neither the profile's profile_pg_settings nor cluster_bootstrap_parameters names a parameter to apply"
              | Map.null (liveDeclared cp)
              ]
            , [ "live_rest_credentials_file " <> quoted (Text.pack f) <> " is not an absolute path"
              | Just f <- [live.live_rest_credentials_file]
              , not (plainPath f)
              ]
            , ["live_settle_seconds " <> showT n <> " is not positive" | Just n <- [live.live_settle_seconds], n <= 0]
            ]

    memberProblems :: ClusterMemberSeed -> [Text]
    memberProblems m =
        concat
            [ [who <> "the name is not lower-case letters, digits, '-' and '_'" | not (labelWord m.cm_name)]
            , [who <> "the ssh user " <> quoted m.cm_ssh_user <> " is not a user name" | not (accountName m.cm_ssh_user)]
            , [who <> "the ssh host " <> quoted m.cm_ssh_host <> " is not a host" | not (hostName m.cm_ssh_host)]
            , [who <> "the address " <> quoted a <> " is not a host" | Just a <- [m.cm_address], not (hostName a)]
            ]
      where
        who = "member " <> quoted m.cm_name <> ": "

    haproxyProblems :: HaproxyBoxSeed -> [Text]
    haproxyProblems h =
        concat
            [ [who <> "the name is not lower-case letters, digits, '-' and '_'" | not (labelWord h.hb_name)]
            , [who <> "the ssh user " <> quoted h.hb_ssh_user <> " is not a user name" | not (accountName h.hb_ssh_user)]
            , [who <> "the ssh host " <> quoted h.hb_ssh_host <> " is not a host" | not (hostName h.hb_ssh_host)]
            , [who <> "the address " <> quoted a <> " is not a host" | Just a <- [h.hb_for_members, h.hb_for_bouncers], not (hostName a)]
            , [who <> "the port " <> showT p <> " is not a port" | Just p <- [h.hb_listen_port], not (port p)]
            ]
      where
        who = "HAProxy box " <> quoted h.hb_name <> ": "

    replicasProblems :: ReplicasSeed -> [Text]
    replicasProblems r =
        concat
            [ ["cp_replicas: the port " <> showT p <> " is not a port" | Just p <- [r.rep_port], not (port p)]
            , ["cp_replicas: the lag bound " <> showT l <> " is negative" | Just l <- [r.rep_max_lag_bytes], l < 0]
            , ["cp_replicas: the application " <> quoted n <> " is listed twice" | n <- repeated (map (.ra_app) r.rep_apps)]
            , ["cp_replicas: the alias suffix is empty (the alias would be the database itself)" | Just "" <- [r.rep_alias_suffix]]
            , ["cp_replicas: rep_connstring_file: " <> p | Just f <- [r.rep_connstring_file], p <- App.replicaConnstringFileProblems f]
            , concatMap (replicaAppProblems r) r.rep_apps
            ]

    replicaAppProblems :: ReplicasSeed -> ReplicaAppSeed -> [Text]
    replicaAppProblems r ra =
        concat
            [ [who <> "the flag is empty" | Text.null ra.ra_connstring_flag]
            , [who <> "the flag has a line break" | Text.any (`elem` ("\n\r" :: String)) ra.ra_connstring_flag]
            , case [app | app <- cp.cp_apps, app.app_name == ra.ra_app] of
                [] -> [who <> "is not an application"]
                (app : _) ->
                    let alias = replicaAlias r.rep_alias_suffix (databaseOf app)
                     in concat
                            [ [who <> "the flag " <> quoted ra.ra_connstring_flag <> " is the application's own connection string's" | ra.ra_connstring_flag == app.app_connstring_flag]
                            , [who <> "the read-only alias " <> quoted alias <> " is another application's database" | alias /= databaseOf app, alias `elem` map databaseOf cp.cp_apps]
                            , [who <> "the read-only alias " <> quoted alias <> " is longer than 63 characters" | Text.length alias > 63]
                            , [ who <> "the read-only alias " <> quoted alias <> " is not a plain identifier (lower-case letters, digits and '_')"
                              | not (Text.all (\ch -> isAsciiLower ch || isDigit ch || ch == '_') alias)
                              ]
                            ]
            ]
      where
        who = "cp_replicas: the application " <> quoted ra.ra_app <> ": "

    bouncerProblems :: BouncerSeed -> [Text]
    bouncerProblems b =
        concat
            [ [who <> "the name is not lower-case letters, digits, '-' and '_'" | not (labelWord b.pb_name)]
            , [who <> "the ssh user " <> quoted b.pb_ssh_user <> " is not a user name" | not (accountName b.pb_ssh_user)]
            , [who <> "the ssh host " <> quoted b.pb_ssh_host <> " is not a host" | not (hostName b.pb_ssh_host)]
            , [who <> "the address " <> quoted a <> " is not a host" | Just a <- [b.pb_for_apps], not (hostName a)]
            , [who <> "the port " <> showT p <> " is not a port" | Just p <- [b.pb_listen_port], not (port p)]
            , [who <> "pins the HAProxy box " <> quoted h <> ", which is not one" | Just h <- [b.pb_haproxy], h `notElem` map (.hb_name) cp.cp_haproxy_boxes]
            , [who <> field <> " " <> showT n <> " is not positive" | (field, Just n) <- [("max_client_conn", b.pb_max_client_conn), ("default_pool_size", b.pb_default_pool_size), ("server_login_retry", b.pb_server_login_retry)], n <= 0]
            ]
                <> [ who <> "default_pool_size " <> showT s.bset_default_pool_size <> " is above max_client_conn " <> showT s.bset_max_client_conn
                   | pb <- plannedBouncers cp
                   , pb.pbo_name == b.pb_name
                   , let s = pb.pbo_setup
                   , s.bset_default_pool_size > 0
                   , s.bset_max_client_conn > 0
                   , s.bset_default_pool_size > s.bset_max_client_conn
                   ]
      where
        who = "bouncer " <> quoted b.pb_name <> ": "

    -- what the instance's own target refuses, said here before anything moves
    instanceProblems :: PatroniInstance -> [Text]
    instanceProblems i =
        concat
            [ ["app instance " <> quoted i.pin_name <> ": the ssh user " <> quoted i.pin_ssh_user <> " is not a user name" | not (accountName i.pin_ssh_user)]
            , ["app instance " <> quoted i.pin_name <> ": the ssh host " <> quoted i.pin_ssh_host <> " is not a host" | not (hostName i.pin_ssh_host)]
            , if Text.null i.pin_bouncer_host then [] else App.setupProblems (instanceSetup i)
            ]

-- | The directive an instance's machine gets ('App.systemdAppInstance'), its binary where the push leaves it.
instanceSetup :: PatroniInstance -> App.AppInstanceSetup
instanceSetup i =
    App.AppInstanceSetup
        { App.app_setup_name = i.pin_name
        , App.app_setup_localBinPath = "tmp" </> takeFileName i.pin_binary
        , App.app_setup_connection =
            Postgres.ConnString
                { Postgres.connstring_server = Postgres.Server i.pin_bouncer_host i.pin_bouncer_port
                , Postgres.connstring_user = Postgres.User i.pin_role
                , Postgres.connstring_user_pass = i.pin_passfile
                , Postgres.connstring_db = Postgres.Database i.pin_database
                }
        , App.app_setup_args = i.pin_args
        , App.app_setup_connstringFlag = i.pin_connstring_flag
        , App.app_setup_replica = replicaConnectionOf i
        }

-- | Settings Patroni sets itself from the member's configuration.
patroniOwned :: [Text]
patroniOwned = ["listen_addresses", "port", "data_directory", "config_file", "hba_file", "ident_file", "unix_socket_directories"]

localPeer :: Text -> Bool
localPeer l = case Text.words l of
    ["local", "all", who, "peer"] -> who `elem` ["postgres", "all"]
    _ -> False

identifier :: Text -> Bool
identifier t =
    not (Text.null t)
        && Text.length t <= 63
        && Text.all (\ch -> isAsciiLower ch || isDigit ch || ch == '_') t
        && not (isDigit (Text.head t))

settingName :: Text -> Bool
settingName t = not (Text.null t) && Text.all (\ch -> isAsciiLower ch || isDigit ch || ch `elem` ("_." :: String)) t

packageName :: Text -> Bool
packageName t = Text.length t >= 2 && Text.all (\ch -> isAsciiLower ch || isDigit ch || ch `elem` ("+-." :: String)) t && Text.head t /= '-'

namespaceWord :: Text -> Bool
namespaceWord t =
    Text.isPrefixOf "/" t
        && Text.isSuffixOf "/" t
        && Text.length t >= 3
        && all nameWord (filter (not . Text.null) (Text.splitOn "/" t))

hostPortWord :: Text -> Bool
hostPortWord t = case Text.breakOnEnd ":" t of
    (hostColon, p) ->
        not (Text.null p)
            && Text.all isDigit p
            && Text.length p <= 5
            && port (read (Text.unpack p))
            && Text.length hostColon >= 2
            && hostName (Text.dropEnd 1 hostColon)

stripSlash :: FilePath -> FilePath
stripSlash p
    | length p > 1 && last p == '/' = init p
    | otherwise = p

{- | An instance's read-only connection, if its application asked for one:
the same bouncer, role and passfile, to 'replicaAlias' of its database.
-}
replicaConnectionOf :: PatroniInstance -> Maybe App.ReplicaConnection
replicaConnectionOf i = case i.pin_replica_connstring_flag of
    Nothing -> Nothing
    Just flag ->
        Just
            App.ReplicaConnection
                { App.replica_connection =
                    Postgres.ConnString
                        { Postgres.connstring_server = Postgres.Server i.pin_bouncer_host i.pin_bouncer_port
                        , Postgres.connstring_user = Postgres.User i.pin_role
                        , Postgres.connstring_user_pass = i.pin_passfile
                        , Postgres.connstring_db = Postgres.Database (replicaAlias i.pin_replica_alias_suffix i.pin_database)
                        }
                , App.replica_connstring_flag = flag
                , App.replica_connstring_file = i.pin_replica_connstring_file
                }
