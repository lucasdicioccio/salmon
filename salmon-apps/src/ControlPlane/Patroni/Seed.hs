{-# LANGUAGE DeriveGeneric #-}

{- | The Patroni variant of a @salmon-control-plane@ declaration: the same
applications, load balancers, DNS zone and profile as "ControlPlane.Seed",
in front of a Patroni cluster instead of an operator-driven pair.

A declaration is this shape when it has a @cp_patroni@ key (and no
@cp_pair@). Its other keys are named as in the pair's declaration where
they mean the same thing (@cp_name@, @cp_apps@, @cp_lb@, @cp_dns@,
@cp_profile@, @cp_hba_method@, the passfile directories).

What the cluster needs that this does /not/ make: etcd, unless
'cp_etcd' declares it (otherwise the cluster's 'cluster_etcd_hosts' are
already there, over plain HTTP), Patroni's credentials fragment
('cluster_secrets_file', on each member, carrying @postgresql.authentication@
and @restapi.authentication@), the applications' role passfiles on the
members and the application machines, and each role's password as a plain
file on each bouncer ('cp_bouncer_password_dir').

The path of a connection: application → its bouncer ('cp_bouncers', chosen
by label hash) → a HAProxy box ('cp_haproxy_boxes': every bouncer lists every
box, tried in an order chosen by hash of the bouncer's name, so a box that is
down is skipped) → whichever member answers @GET \/primary@.
HAProxy runs on its own boxes, not on the bouncers (the owner's answer on PR
388).

Reads may take a second path ('cp_replicas', absent by default): every box
also listens for whichever members answer @GET \/replica@, every bouncer
routes a second alias of each asking application's database there, and each
instance of such an application gets a second, read-only connection string.

Monitoring is opt-in too ('cp_monitoring', absent by default): Prometheus'
node_exporter on every machine of the database tier, HAProxy's own exporter
on every box, and one file of scrape targets (Patroni's @\/metrics@ on every
member, the boxes' exporters, the machines' node_exporters) written on the
commanding machine, for a collector the operator points at it.
-}
module ControlPlane.Patroni.Seed (
    PatroniControlPlaneSeed (..),
    ClusterSeed (..),
    ClusterMemberSeed (..),
    LiveSettingsSeed (..),
    BouncerSeed (..),
    HaproxyBoxSeed (..),
    ReplicasSeed (..),
    ReplicaAppSeed (..),
    MonitoringSeed (..),
    PgBouncerMetricsSeed (..),
    AlertsSeed (..),
    MonitoringSecurity (..),
    EtcdSeed (..),
    EtcdMemberSeed (..),
    TlsSeed (..),
) where

import Data.Aeson (FromJSON, ToJSON)
import Data.Map.Strict (Map)
import Data.Text (Text)
import GHC.Generics (Generic)

import ControlPlane.Seed (AppSeed, DnsSeed, HardwareProfile, LbSeed)
import ControlPlane.Spec (ScrapeBasicAuth)
import ControlPlane.Terraform (TerraformAddresses)

-- | One deployment: a Patroni cluster, its bouncers, the applications, the load balancers.
data PatroniControlPlaneSeed
    = PatroniControlPlaneSeed
    { cp_name :: Text
    -- ^ names the deployment's grouping node; nothing else.
    , cp_patroni :: ClusterSeed
    , cp_haproxy_boxes :: [HaproxyBoxSeed]
    -- ^ each a machine running HAProxy, routing to whichever member answers
    -- @\/primary@. The bouncers connect through these; the members see the
    -- applications' connections coming from them.
    , cp_bouncers :: [BouncerSeed]
    -- ^ each a machine running PgBouncer, routing through one HAProxy box.
    -- The applications connect to these.
    , cp_hba_method :: Text
    -- ^ @md5@ or @scram-sha-256@: how the members authenticate the
    -- applications' roles (coming through the bouncers).
    , cp_member_passfile_dir :: FilePath
    -- ^ where, on /each member/, the application roles' @.pgpass@ files were
    -- left: @DIR\/ROLE.pgpass@. Pre-provisioned; read where a member that is
    -- not in recovery sets the role's password.
    , cp_app_passfile_dir :: FilePath
    -- ^ where, on /each application machine/, the same files were left.
    , cp_bouncer_password_dir :: FilePath
    -- ^ where, on /each bouncer/, each role's password was left as a file
    -- holding the password alone (@DIR\/ROLE@, read verbatim: a trailing
    -- newline is part of the password). PgBouncer's 'AuthUserPasswordFile'.
    , cp_apps :: [AppSeed]
    , cp_lb :: LbSeed
    , cp_dns :: Maybe DnsSeed
    , cp_profile :: Maybe HardwareProfile
    , cp_terraform :: Maybe TerraformAddresses
    -- ^ machine addresses the declaration leaves out, read from Terraform's
    -- outputs when the declaration is loaded, as for the pair's (see
    -- "ControlPlane.Terraform", its @PatroniShape@). The derivation
    -- does not look at it.
    , cp_replicas :: Maybe ReplicasSeed
    -- ^ a replica listener for read traffic. Absent: nothing of it is
    -- rendered anywhere (every file, @ref@, @help@ and @note@ as before).
    , cp_monitoring :: Maybe MonitoringSeed
    -- ^ metrics agents and a scrape-target list. Absent: nothing of it is
    -- rendered anywhere (every file, @ref@, @help@, @note@ and directive as
    -- before).
    , cp_etcd :: Maybe EtcdSeed
    -- ^ the cluster's etcd, deployed with it, over TLS. Absent: etcd is
    -- taken as running at 'cluster_etcd_hosts', over plain HTTP, and nothing
    -- of this is rendered anywhere (every file, @ref@, @help@, @note@ and
    -- directive as before). Present: 'cluster_etcd_hosts' must be empty.
    }
    deriving (Eq, Show, Generic)

instance FromJSON PatroniControlPlaneSeed
instance ToJSON PatroniControlPlaneSeed

{- | The cluster. Nothing in it says which member leads: Patroni decides, and
everything routed to the leader asks Patroni's REST API at connect time.
-}
data ClusterSeed
    = ClusterSeed
    { cluster_scope :: Text
    -- ^ Patroni's scope: the cluster's name in etcd.
    , cluster_namespace :: Maybe Text
    -- ^ the etcd key prefix. Absent: @\/service\/@.
    , cluster_etcd_hosts :: [Text]
    -- ^ @host:port@ of an etcd (v3 API) that already runs; plain HTTP.
    , cluster_pg_version :: Text
    -- ^ the Debian major version, e.g. @16@.
    , cluster_pg_cluster :: Maybe Text
    -- ^ postgresql-common's cluster name. Absent: @main@.
    , cluster_pg_port :: Maybe Int
    -- ^ absent: 5432.
    , cluster_rest_port :: Maybe Int
    -- ^ Patroni's REST API. Absent: 8008.
    , cluster_config_dir :: Maybe FilePath
    -- ^ the directory Patroni is started on. Absent: @\/etc\/patroni@.
    , cluster_secrets_file :: FilePath
    -- ^ Patroni's pre-provisioned credentials fragment, inside the config
    -- directory, on every member.
    , cluster_pg_hba :: [Text]
    -- ^ @pg_hba.conf@ lines for the cluster itself (replication between
    -- members, the local superuser); then a line per application role and
    -- HAProxy box are appended. Must hold @local all postgres peer@ (or @local
    -- all all peer@): the applications' roles are made through it. Must hold
    -- a line for Patroni's own replication connection to its Postgres, e.g.
    -- @host replication all 127.0.0.1/32 scram-sha-256@ (refused otherwise,
    -- 'ControlPlane.Patroni.Gen.coversLocalReplication').
    , cluster_bootstrap_parameters :: Maybe (Map Text Text)
    -- ^ @postgresql.parameters@ at bootstrap, over the profile's settings.
    , cluster_packages :: Maybe [Text]
    -- ^ Debian packages each member needs besides @patroni@. Absent:
    -- @postgresql-VERSION@ and @python3-etcd@.
    , cluster_members :: [ClusterMemberSeed]
    , cluster_failsafe_at_bootstrap :: Maybe Bool
    -- ^ whether a /new/ cluster bootstraps with Patroni's @failsafe_mode@
    -- on. Absent: on. @false@ leaves the bootstrap fragment out, so a new
    -- cluster starts on Patroni's default (off). Either way nothing changes
    -- on a member that already holds data: afterwards the setting is the
    -- cluster config's (@failsafeMode@).
    , cluster_live_settings :: Maybe LiveSettingsSeed
    -- ^ apply the declared server settings (the profile's
    -- 'ControlPlane.Seed.profile_pg_settings' and 'cluster_bootstrap_parameters')
    -- to the running cluster as well, not only at bootstrap. Absent:
    -- nothing of it is rendered (the settings reach the bootstrap
    -- parameters only, as before).
    }
    deriving (Eq, Show, Generic)

instance FromJSON ClusterSeed
instance ToJSON ClusterSeed

data ClusterMemberSeed
    = ClusterMemberSeed
    { cm_name :: Text
    -- ^ Patroni's member name, unique in the scope.
    , cm_ssh_user :: Text
    -- ^ a login with passwordless sudo (the self-call runs under @sudo@).
    , cm_ssh_host :: Text
    , cm_address :: Maybe Text
    -- ^ the address other members, the HAProxy boxes and the member's own
    -- check reach it at. Absent: 'cm_ssh_host'.
    }
    deriving (Eq, Show, Generic)

instance FromJSON ClusterMemberSeed
instance ToJSON ClusterMemberSeed

{- | The declared server settings, applied after bootstrap. Patroni reads
@bootstrap.dcs@ once, when the cluster is first made; afterwards its
parameters live in the DCS and only a @PATCH \/config@ changes them. With
this, the deployment holds a cluster-config node
("Salmon.Builtin.Nodes.Patroni.ClusterConfig"), run from the commanding
machine against the members' REST APIs, after every member's call: each key
of the profile's 'ControlPlane.Seed.profile_pg_settings' and of
'cluster_bootstrap_parameters' is patched to the value the cluster would
bootstrap with (a 'cluster_bootstrap_parameters' value wins over the
profile's, as at bootstrap), then the members left with @pending_restart@
are restarted, replicas first, the leader by a switchover behind the
maintenance window.

Only the declared keys are owned: a key neither names (salmon's own
@wal_log_hints@ default included) is left to whoever set it. No key is
refused for needing a restart: a parameter Postgres reads only at start
(@shared_buffers@, @wal_level@, ...) is patched like any other, the members
report @pending_restart@ and the rolling restarts apply it. The keys Patroni
holds itself (@port@, @listen_addresses@, ...) are refused at graph build, as
they are at bootstrap. A decrease of @max_connections@ (and the other
settings a standby must not run below) is refused with nothing sent; the
operator restarts the leader in place by hand.
-}
data LiveSettingsSeed
    = LiveSettingsSeed
    { live_rest_credentials_file :: Maybe FilePath
    -- ^ on the /commanding/ machine, a pre-provisioned @user:password@ file
    -- for the members' @restapi.authentication@ (the same credentials as
    -- the 'cluster_secrets_file' fragment carries). Read when the node runs,
    -- never shown. Absent: no credential is sent.
    , live_settle_seconds :: Maybe Int
    -- ^ how long, after each restart or switchover, the cluster is given to
    -- settle. Absent: 120.
    }
    deriving (Eq, Show, Generic)

instance FromJSON LiveSettingsSeed
instance ToJSON LiveSettingsSeed

{- | A HAProxy box: one listener sending to whichever member answers
@GET \/primary@ (every member is checked; none is named).
-}
data HaproxyBoxSeed
    = HaproxyBoxSeed
    { hb_name :: Text
    , hb_ssh_user :: Text
    -- ^ a login with passwordless sudo.
    , hb_ssh_host :: Text
    , hb_for_members :: Maybe Text
    -- ^ the address the members see its connections come from (each
    -- application role's @pg_hba.conf@ line names it). Absent: 'hb_ssh_host'.
    , hb_for_bouncers :: Maybe Text
    -- ^ the address bouncers connect to. Absent: 'hb_ssh_host'.
    , hb_listen_port :: Maybe Int
    -- ^ the leader listener's, on every address. Absent: 5000. The same on
    -- every box (PgBouncer's host list takes one port for all its hosts).
    }
    deriving (Eq, Show, Generic)

instance FromJSON HaproxyBoxSeed
instance ToJSON HaproxyBoxSeed

-- | A bouncer machine: PgBouncer, routing every database through every HAProxy box, in order.
data BouncerSeed
    = BouncerSeed
    { pb_name :: Text
    , pb_ssh_user :: Text
    -- ^ a login with passwordless sudo.
    , pb_ssh_host :: Text
    , pb_haproxy :: Maybe Text
    -- ^ the HAProxy box (by 'hb_name') this bouncer tries first; the others
    -- follow, by hash. Absent: every box by decreasing hash of this
    -- bouncer's name and the box's (the same rendezvous hashing as instances
    -- to bouncers). A preference, not a pin: the bouncer lists every box.
    , pb_for_apps :: Maybe Text
    -- ^ the address application machines connect to. Absent: 'pb_ssh_host'.
    , pb_listen_port :: Maybe Int
    -- ^ PgBouncer's. Absent: 6432.
    , pb_max_client_conn :: Maybe Int
    -- ^ absent: the profile's, else the pair's default.
    , pb_default_pool_size :: Maybe Int
    -- ^ absent: the profile's, else the pair's default.
    , pb_server_login_retry :: Maybe Int
    -- ^ PgBouncer's @server_login_retry@, in seconds: how long this bouncer
    -- waits after a failed connection to a box before trying the next one.
    -- Absent: no line in the ini, so PgBouncer's default (15 s), and the
    -- ini every bouncer rendered before this field existed.
    , pb_pgbouncer_from_pgdg :: Maybe Bool
    -- ^ @true@: install PgBouncer from PGDG's apt repository
    -- (@apt.postgresql.org@, its key in the binary and pinned by
    -- fingerprint, only @pgbouncer@ taken from it), for Debian bookworm or
    -- Ubuntu 24.04, whose own PgBouncer (1.18, 1.22) is older than the 1.24.0
    -- the bouncer's @load_balance_hosts@ needs. Refused on a machine that
    -- has another source for @apt.postgresql.org@. Absent or @false@: the
    -- distribution's package, as before.
    }
    deriving (Eq, Show, Generic)

instance FromJSON BouncerSeed
instance ToJSON BouncerSeed

{- | Read traffic to the replicas. Every HAProxy box gets a second listener,
named @replicas@, on 'rep_port', sending to whichever members answer
@GET \/replica@ (or @\/replica?lag=N@), spread by least connections; none is
named, as for the leader's. Every bouncer routes, for each application in
'rep_apps', a second alias of its database, @DATABASE_replica@ ('rep_alias_suffix'), through every
box's replica listener in the bouncer's own order; each instance of those
applications gets a second connection string, to that alias on its own
bouncer.

No fallback to the leader by default: with no replica passing the check (a
cluster of one member, every replica down or too far behind), the alias's
server connections fail. With 'rep_leader_fallback', members are asked
@GET \/read-only@ instead (@\/read-only?lag=N@ with a bound), which the
leader also answers, so the leader is one of the listener's servers all
along and serves reads alone when no replica passes.
-}
data ReplicasSeed
    = ReplicasSeed
    { rep_port :: Maybe Int
    -- ^ the replica listener's, on every box. Absent: 5001. One for every
    -- box (PgBouncer's host list takes one port).
    , rep_max_lag_bytes :: Maybe Int
    -- ^ a replica further behind the leader than this (in bytes of WAL) is
    -- taken out (@\/replica?lag=N@). Absent: any running replica not tagged
    -- @noloadbalance@ (@\/replica@).
    , rep_apps :: [ReplicaAppSeed]
    -- ^ the applications that get a read-only connection string.
    , rep_alias_suffix :: Maybe Text
    -- ^ what the bouncer alias of an asking application's database ends
    -- with. Absent: @_replica@ (@DATABASE_replica@). The alias must be a
    -- plain identifier of at most 63 characters and no application's
    -- database.
    , rep_connstring_file :: Maybe FilePath
    -- ^ the name of the read-only connection string's file, in the
    -- instance's run directory next to the first. Absent:
    -- @replica-connstring@. A plain file name (letters, digits, @.@, @_@,
    -- @-@), not the first connection string's file nor anything else the
    -- instance keeps there.
    , rep_leader_fallback :: Maybe Bool
    -- ^ @true@: the listener asks @\/read-only@ (@\/read-only?lag=N@ with
    -- 'rep_max_lag_bytes'), so the leader is among its servers and serves
    -- the alias's reads when no replica passes. Absent or @false@:
    -- @\/replica@, replicas only. The leader is always in the set, not only
    -- when the replicas are gone: HAProxy spreads connections over it too,
    -- by least connections.
    }
    deriving (Eq, Show, Generic)

instance FromJSON ReplicasSeed
instance ToJSON ReplicasSeed

-- | An application asking for a read-only connection string.
data ReplicaAppSeed
    = ReplicaAppSeed
    { ra_app :: Text
    -- ^ an 'ControlPlane.Seed.app_name'.
    , ra_connstring_flag :: Text
    -- ^ how its program is told where the read-only connection string is,
    -- as 'ControlPlane.Seed.app_connstring_flag' but never empty and never
    -- the same flag.
    }
    deriving (Eq, Show, Generic)

instance FromJSON ReplicaAppSeed
instance ToJSON ReplicaAppSeed

{- | Health and lag metrics for the database tier, for a collector that
already runs (Prometheus, or anything reading @file_sd_configs@). Nothing
here installs the collector, nor writes dashboards; alert rules are a file
of their own, only when 'mon_alerts' asks for them.

* __Every member__: Patroni's own @GET \/metrics@ on its REST API (the
  'ClusterSeed.cluster_rest_port' the HAProxy boxes already ask), which says
  for each member whether Postgres runs, whether it holds the leader lock
  (@patroni_primary@) or replicates (@patroni_replica@,
  @patroni_postgres_streaming@), and its WAL positions
  (@patroni_xlog_location@ on the leader, @patroni_xlog_received_location@
  and @patroni_xlog_replayed_location@ on a replica), from which lag is a
  difference. No member is named as anything: every member is a target.
* __Every HAProxy box__: HAProxy's own exporter, on 'mon_haproxy_port',
  which says how many members pass each listener's check.
* __Every machine__ (members, boxes, bouncers): Prometheus' node_exporter,
  with its systemd collector reporting @patroni.service@,
  @haproxy.service@ and @pgbouncer.service@.
* __Every bouncer__, with 'mon_pgbouncer' only: PgBouncer's own metrics
  (pools, clients waiting, server connections, per-database stats), from
  @pgbouncer_exporter@ logged in to its admin console as a stats user.
  Without it a bouncer is watched through its unit and its machine only.

Plain HTTP, no authentication, at the addresses the declaration already
uses (a member's 'cm_address', a box's 'hb_for_bouncers', a bouncer's
'pb_for_apps', each else its ssh host): the collector must reach them, and
whatever else reaches them can read them, unless 'mon_security' puts
node_exporter and HAProxy's exporter behind TLS (and basic auth). Patroni's
@\/metrics@ stays plain HTTP either way: it is its REST API's, which the
boxes' checks use too.
-}
data MonitoringSeed
    = MonitoringSeed
    { mon_targets_file :: FilePath
    -- ^ the scrape-target file, written on the commanding machine (the one
    -- running @run up@), as the user running it. Absolute. A collector reads
    -- it through @file_sd_configs@: run where Prometheus runs, or have the
    -- file copied to it; nothing here ships it.
    , mon_agent_listen :: Maybe Text
    -- ^ the address every node_exporter binds. Absent: @0.0.0.0@ (every
    -- IPv4 address, as Debian's package does).
    , mon_agent_port :: Maybe Int
    -- ^ absent: 9100.
    , mon_haproxy_port :: Maybe Int
    -- ^ HAProxy's exporter, on every address of every box. Absent: 8404.
    , mon_labels :: Maybe (Map Text Text)
    -- ^ added to every target (e.g. @env@). The labels this sets itself
    -- (@job@, @cp_*@) cannot be overridden.
    , mon_pgbouncer :: Maybe PgBouncerMetricsSeed
    -- ^ PgBouncer's own metrics on every bouncer. Absent: no bouncer's
    -- file, unit, @ref@, @help@, @note@ or directive changes, and the
    -- targets file lists what it listed.
    , mon_alerts :: Maybe AlertsSeed
    -- ^ Prometheus alert rules over these targets, in a file of their own
    -- ("ControlPlane.Patroni.Alerts"). Absent: no rules, nothing written.
    , mon_security :: Maybe MonitoringSecurity
    -- ^ TLS, and basic auth if wanted, on node_exporter, HAProxy's
    -- exporter and (with 'mon_pgbouncer') pgbouncer_exporter, and the
    -- collector's matching scrape configuration. Absent: plain HTTP, as
    -- before.
    , mon_agent_hardened :: Maybe Bool
    -- ^ @true@: every node_exporter's unit carries systemd's sandboxing
    -- directives ("Salmon.Builtin.Nodes.Monitoring".'Monitoring.hardening':
    -- a read-only tree, no capability, no new privileges, its own @\/tmp@
    -- and IPC, four socket families). Absent or @false@: none, the unit as
    -- before this key existed. Turning it on or off rewrites the unit, so
    -- every machine's exporter restarts once.
    }
    deriving (Eq, Show, Generic)

instance FromJSON MonitoringSeed
instance ToJSON MonitoringSeed

{- | PgBouncer's own metrics, on every bouncer: Prometheus'
@pgbouncer_exporter@ (Debian's @prometheus-pgbouncer-exporter@) beside
PgBouncer, logged in to PgBouncer's admin console as 'pgm_stats_user', a
user PgBouncer lets run its read-only @SHOW@s (@stats_users@) and nothing
else. Turning it on rewrites each bouncer's @pgbouncer.ini@ and auth file,
so each PgBouncer restarts once.

The password is a pre-provisioned file on each bouncer ('pgm_password_file'),
read at @up@\/@check@ time only, never when the graph is built, and never in
argv, a note or a report: PgBouncer's auth file gets it as it gets the
applications' roles', and the exporter gets a @.pgpass@ derived from it
(@\/etc\/pgbouncer\/exporter.pgpass@, @0600@ @postgres@). No Postgres role
is made: the stats user exists in PgBouncer only.
-}
data PgBouncerMetricsSeed
    = PgBouncerMetricsSeed
    { pgm_stats_user :: Text
    -- ^ a plain lower-case identifier, not an application's role and not
    -- @pgbouncer@.
    , pgm_password_file :: FilePath
    -- ^ on /each bouncer/, a file holding the password alone, read verbatim
    -- (no trailing newline: neither file it goes into can hold one).
    -- Absolute.
    , pgm_port :: Maybe Int
    -- ^ the exporter's, on 'mon_agent_listen' of every bouncer. Absent: 9127.
    }
    deriving (Eq, Show, Generic)

instance FromJSON PgBouncerMetricsSeed
instance ToJSON PgBouncerMetricsSeed
{- | Alert rules for the monitored tier: one Prometheus rule file, written on
the commanding machine beside the targets file, loaded by Prometheus'
@rule_files@ (the operator's, like the targets file). The rules report;
nothing acts on them, and none names a member as leader or replica.
-}
data AlertsSeed
    = AlertsSeed
    { alerts_rules_file :: FilePath
    -- ^ absolute, @.yml@ or @.yaml@, not the targets file.
    , alerts_lag_bytes :: Maybe Integer
    -- ^ replay lag, in bytes, beyond which a member is reported. Absent:
    -- @cp_replicas@' 'rep_max_lag_bytes' when declared (past it, the
    -- replica listener sends the member no reads); else 1048576, the
    -- @maximum_lag_on_failover@ salmon's Patroni configuration renders
    -- (past it, Patroni does not fail over to the member).
    , alerts_lag_seconds :: Maybe Int
    -- ^ also report a member with WAL left to replay whose last replayed
    -- transaction is older than this. Absent: no such rule (Patroni exports
    -- no clock of the leader's, so this is an upper bound, not a lag).
    , alerts_lag_for :: Maybe Text
    -- ^ how long lag lasts before it is reported, a Prometheus duration.
    -- Absent: @5m@.
    , alerts_for :: Maybe Text
    -- ^ how long every other condition lasts before it is reported.
    -- Absent: @1m@, longer than a leader change takes with the @ttl@ and
    -- @loop_wait@ salmon renders.
    }
    deriving (Eq, Show, Generic)

instance FromJSON AlertsSeed
instance ToJSON AlertsSeed

{- | TLS and authentication on the exporters, from pre-provisioned files
only: salmon writes their paths into units, @haproxy.cfg@ and the scrape
configuration, and never reads them. Three places hold them:

* __every machine__: 'msec_agent_web_config', node_exporter's web
  configuration (@tls_server_config@ with the machine's certificate and key,
  and @basic_auth_users@ with a bcrypt hash if 'msec_basic_auth' is set).
  With 'mon_pgbouncer', every bouncer's pgbouncer_exporter reads the same
  file, so there it and the key it names must be readable by both
  exporters' accounts (@prometheus@ and @pgbouncer-exporter@). Salmon
  creates neither the group nor the files. One way: a group of the
  operator's choosing with both accounts in it (@usermod -aG GROUP
  prometheus@, the same for @pgbouncer-exporter@), the web configuration and
  the key @root:GROUP@ with mode @0640@, and every directory above them
  searchable by both (@0750 root:GROUP@, or @0755@). systemd reads a
  service's supplementary groups when the service starts, so restart both
  exporters after the @usermod@ (@pgbouncer-exporter@ is a system account
  salmon creates at the first @run up@; @prometheus@ is the package's).
  The certificate itself may be world-readable. Not exercised under systemd;
* __every HAProxy box__: 'msec_haproxy_crt' (certificate, chain and key in
  one PEM) and, with 'msec_basic_auth', 'msec_haproxy_userlist' (a fragment
  declaring @userlist salmon_metrics@ with a crypt hash);
* __the collector__: 'msec_ca_file' and 'msec_basic_auth''s password file,
  named in the scrape configuration written at 'msec_scrape_config_file' on
  the commanding machine, beside the targets file.

The certificates must name the address each target is scraped at (the
targets file's hosts). Nothing here checks that the files agree with one
another: that the web configuration demands the password the collector
sends is the operator's.
-}
data MonitoringSecurity
    = MonitoringSecurity
    { msec_scrape_config_file :: FilePath
    -- ^ the collector's scrape configuration (Prometheus
    -- @scrape_config_files@), written on the commanding machine. Absolute,
    -- @.yml@ or @.yaml@.
    , msec_ca_file :: FilePath
    -- ^ on the collector: the CA that verifies the exporters' certificates.
    , msec_basic_auth :: Maybe ScrapeBasicAuth
    -- ^ on the collector: the username it sends and the file its password
    -- is in. Absent: TLS only.
    , msec_agent_web_config :: FilePath
    -- ^ on every machine: node_exporter's web configuration (and, on a
    -- bouncer with 'mon_pgbouncer', pgbouncer_exporter's).
    , msec_haproxy_crt :: Maybe FilePath
    -- ^ on every box: the exporter's PEM. Required when there are boxes.
    , msec_haproxy_userlist :: Maybe FilePath
    -- ^ on every box: the userlist fragment. Required with
    -- 'msec_basic_auth' when there are boxes, refused without it.
    }
    deriving (Eq, Show, Generic)

instance FromJSON MonitoringSecurity
instance ToJSON MonitoringSecurity

{- | The cluster's etcd (v3 API), deployed by the control plane on its own
machines (or on the members', on other ports), over TLS with client
certificates on both the client and the peer side
("Salmon.Builtin.Nodes.Etcd"). Every Patroni member is pointed at it over
TLS, with its own client certificate.

Every TLS file is a /path/ to a pre-provisioned file on the machine that
reads it; nothing here makes, moves or shows a certificate or key. The key
files are given to the reading user (@etcd@ on an etcd machine, @postgres@
on a member) with mode @0600@.

__Membership.__ The members without 'em_join' found the cluster: they are
started with @initial-cluster-state: new@ and the same initial cluster, and
the builtin's seed guard refuses to start one with @new@ against a running
cluster that does not list it. A member with 'em_join' is added to the
running cluster (@etcdctl member add@ through a founder that answers) and
started with @existing@. One newcomer per declaration, and never to a
cluster of one founder (the added member counts in the quorum before it has
started): both are refused. Nothing removes a member: a member dropped from
the declaration stays in the cluster (every remaining member's @check@ says
so) until an operator removes it with @etcdctl member remove@.

Patroni's @etcd3.hosts@ lists the founders only: Patroni learns the rest of
the cluster from etcd's member list, so a newcomer changes no member's
@patroni.yml@ (and restarts no Postgres).
-}
data EtcdSeed
    = EtcdSeed
    { etcd_members :: [EtcdMemberSeed]
    , etcd_client_port :: Maybe Int
    -- ^ absent: 2379.
    , etcd_peer_port :: Maybe Int
    -- ^ absent: 2380.
    , etcd_cluster_token :: Maybe Text
    -- ^ @initial-cluster-token@. Absent: the cluster's scope. Read once, when
    -- the cluster is founded.
    , etcd_data_dir :: Maybe FilePath
    -- ^ on every etcd machine. Absent: @\/var\/lib\/etcd\/salmon@ (not
    -- @\/var\/lib\/etcd@ itself, where a packaged default instance may
    -- already have bootstrapped a cluster of its own).
    , etcd_config_file :: Maybe FilePath
    -- ^ absent: @\/etc\/etcd\/salmon-etcd.yml@.
    , etcd_user :: Maybe Text
    -- ^ the system user etcd runs as (Debian's package makes @etcd@). Absent: @etcd@.
    , etcd_peer_tls :: TlsSeed
    -- ^ on every etcd machine: the CA signing the members, this member's
    -- peer certificate and key.
    , etcd_server_tls :: TlsSeed
    -- ^ on every etcd machine: the CA signing the clients (Patroni's
    -- certificates), this member's client-facing certificate and key. The
    -- certificate is also what the member's own checks present to it, so it
    -- must be good for client authentication as well as for the server.
    , etcd_patroni_tls :: TlsSeed
    -- ^ on every Patroni member: the CA signing the etcd members, the
    -- member's client certificate and key.
    , etcd_ready_timeout_seconds :: Maybe Int
    -- ^ how long a member's call waits for its endpoint to be healthy. Absent: 120.
    }
    deriving (Eq, Show, Generic)

instance FromJSON EtcdSeed
instance ToJSON EtcdSeed

data EtcdMemberSeed
    = EtcdMemberSeed
    { em_name :: Text
    -- ^ etcd's member name, unique in the cluster.
    , em_ssh_user :: Text
    -- ^ a login with passwordless sudo.
    , em_ssh_host :: Text
    , em_address :: Maybe Text
    -- ^ the address the other members, the Patroni members and its own
    -- checks reach it at (its certificates must name it). Absent: 'em_ssh_host'.
    , em_join :: Maybe Bool
    -- ^ added to a running cluster rather than founding it. Absent: a founder.
    }
    deriving (Eq, Show, Generic)

instance FromJSON EtcdMemberSeed
instance ToJSON EtcdMemberSeed

-- | Paths of pre-provisioned TLS files.
data TlsSeed
    = TlsSeed
    { tls_ca_file :: FilePath
    , tls_cert_file :: FilePath
    , tls_key_file :: FilePath
    }
    deriving (Eq, Show, Generic)

instance FromJSON TlsSeed
instance ToJSON TlsSeed
