{- | The Patroni variant's nodes: a 'PatroniPlan' as a graph, composing the
existing builtins and recipes.

On the commanding machine ('patroniPlanOp'):

* each member: this program called on it with a 'PatroniMemberTarget';
* each HAProxy box: this program called on it with a 'PatroniHaproxyTarget';
* each bouncer machine: this program called on it with a
  'PatroniBouncerTarget', after the call of the HAProxy box it tries first
  (it lists every box, but waits for that one only, so a box that is down
  holds back only the bouncers that prefer it);
* each application instance ("SreBox.AppInstance".'App.setupAppInstanceAfter':
  the binary pushed, then this program called with an 'AppTarget'), after
  every member's call (so that the member leading at the time made the role
  and database) and after its bouncer's;
* the load-balancer boxes and the DNS fan-out, exactly as in the pair
  variant ("ControlPlane.Front".'lbNode', 'dnsNodes').
* when the plan has one ('ppl_cluster_config'), the declared settings in
  the running cluster's DCS configuration
  ("Salmon.Builtin.Nodes.Patroni.ClusterConfig".'ClusterConfig.clusterConfigAfter',
  'clusterConfigOf'), after every member's call: a @PATCH \/config@ to
  whichever member answers, then the members left with @pending_restart@
  restarted, replicas first, the leader by a switchover behind the
  maintenance window;
* with monitoring only, the scrape-target file, written on the commanding
  machine ("ControlPlane.Patroni.Monitoring".'targetsFileOp'), waiting for
  nothing; with its alerts, the rule file beside it
  ("ControlPlane.Patroni.Alerts".'rulesFileOp'), waiting for nothing either.
* with @cp_etcd@ only ('ppl_etcd'), each etcd machine: this program called
  on it with a 'PatroniEtcdTarget', each call after the previous one
  (founders first), and every member's call after them
  ("ControlPlane.Patroni.Etcd").

On a member ('memberTargetOp'): the packages, Patroni
("Salmon.Builtin.Nodes.Patroni".'Patroni.patroniMember'), then the
applications' roles and databases ('applicationsScript'), made only if this
member is not in recovery when the node runs.

On a HAProxy box ('haproxyTargetOp'): HAProxy ('Haproxy.setup'), one
listener on every address, to whichever member answers @GET \/primary@.

On a bouncer machine ('bouncerTargetOp'): PgBouncer ('PgBouncer.setupUnit',
the unit 'PgBouncer.setup' writes) routing every application's database
through every HAProxy box in order, started only once the installed
PgBouncer is 'PgBouncer.loadBalanceHostsMinVersion' or later
('PgBouncer.versionAtLeast').

With monitoring, each member, box and bouncer target also runs node_exporter
beside its own graph ("ControlPlane.Patroni.Monitoring".'withAgent'). With
@mon_pgbouncer@ too, a bouncer target runs PgBouncer's exporter after
PgBouncer ("Salmon.Builtin.Nodes.PgBouncer.Exporter".'Exporter.setup').

Nothing here names a leader, in a @ref@, a @help@, a @note@ or a file.
-}
module ControlPlane.Patroni.Ops (
    patroniPlanOp,
    memberTargetOp,
    bouncerTargetOp,
    haproxyTargetOp,
    applicationsScript,
    instanceConfig,
    clusterConfigOf,
) where

import Control.Exception (throwIO)
import Data.List (sort)
import qualified Data.Map.Strict as Map
import qualified Data.Text as Text
import System.Exit (ExitCode (..))
import qualified Data.Text.Encoding as TextEncoding
import System.Process (proc)
import System.Process.ByteString (readCreateProcessWithExitCode)

import qualified Salmon.Builtin.CommandLine as CLI
import Salmon.Builtin.Extension
import Salmon.Builtin.Nodes.Binary (Binary)
import qualified Salmon.Builtin.Nodes.Debian.OS as Debian
import Salmon.Builtin.Nodes.Debian.Package (Package (..), deb)
import qualified Salmon.Builtin.Nodes.Filesystem as FS
import qualified Salmon.Builtin.Nodes.Haproxy as Haproxy
import qualified Salmon.Builtin.Nodes.Patroni as Patroni
import qualified Salmon.Builtin.Nodes.Patroni.ClusterConfig as ClusterConfig
import qualified Salmon.Builtin.Nodes.Patroni.RollingMaintenance as Rolling
import qualified Salmon.Builtin.Nodes.PgBouncer as PgBouncer
import qualified Salmon.Builtin.Nodes.PgBouncer.Exporter as Exporter
import qualified Salmon.Builtin.Nodes.PgBouncer.Pgdg as PgBouncerPgdg
import qualified Salmon.Builtin.Nodes.Postgres as Postgres
import qualified Salmon.Builtin.Nodes.Self as Self
import qualified Salmon.Builtin.Nodes.Ssh as Ssh
import qualified Salmon.Builtin.Nodes.Systemd as Systemd
import Salmon.Op.OpGraph (inject)
import Salmon.Op.Ref (mkRef)
import Salmon.Op.Track (Track (..), trackedGraph)
import Salmon.Reporter (reportPrint)

import qualified SreBox.AppInstance as App
import qualified SreBox.PostgresPairPrereqs as Prereqs

import ControlPlane.Front (dnsNodes, lbNode)
import ControlPlane.Patroni.Alerts (rulesFileOp, rulesNote)
import ControlPlane.Patroni.Gen (bouncerConfigOf, haproxyConfigOf, hostPort, patroniConfigOf, replicaConnectionOf, replicaRole)
import ControlPlane.Patroni.Monitoring (agentNote, collectorNote, exporterConfigOf, exporterNote, targetsFileOp, withAgent)
import ControlPlane.Spec

{- | The deployment. The first argument is the program the machines run
(this binary's 'ControlPlane.Ops.program'), given so that a test can fold
the graph.
-}
patroniPlanOp :: Track' Spec -> PatroniPlan -> Op
patroniPlanOp self plan =
    op "control-plane-patroni" (deps (etcds <> members <> haproxies <> bouncers <> apps <> lbs <> dns <> settings <> collector)) $ \actions ->
        actions
            { ref = mkRef "control-plane-patroni" plan.ppl_name
            , help = "the deployment " <> plan.ppl_name <> ", on the Patroni cluster " <> plan.ppl_cluster.cs_scope
            , notes =
                [ Text.pack (show (length plan.ppl_members)) <> " Patroni members, leader decided by Patroni"
                , Text.pack (show (length plan.ppl_haproxies)) <> " HAProxy boxes, each to whichever member answers /primary"
                , Text.pack (show (length plan.ppl_bouncers)) <> " bouncers, each through one HAProxy box"
                , Text.pack (show (length plan.ppl_instances)) <> " application instances"
                , Text.pack (show (length plan.ppl_lbs)) <> " load balancers"
                , maybe "no DNS zone" (\d -> "DNS zone " <> d.pd_zone <> " in " <> d.pd_project) plan.ppl_dns
                ]
                    <> [ Text.pack (show n) <> " application instances with a read-only connection string, through each box's replica listener"
                       | let n = length [() | i <- plan.ppl_instances, Just _ <- [i.pin_replica_connstring_flag]]
                       , n > 0
                       ]
                    <> [ "the settings " <> Text.intercalate ", " (Map.keys pcc.pcc_parameters) <> " kept in the running cluster's configuration"
                       | Just pcc <- [plan.ppl_cluster_config]
                       ]
                    <> ["monitoring: " <> collectorNote c <> ", listed in " <> Text.pack c.cset_file <> " on the commanding machine" | Just c <- [plan.ppl_scrape_targets]]
                    <> ["alerts: " <> rulesNote r <> ", in " <> Text.pack r.ars_file <> " on the commanding machine" | Just r <- [plan.ppl_alert_rules]]
                    <> [ Text.pack (show (length es)) <> " etcd members deployed here, over TLS, their calls one after the other"
                       | Just es <- [plan.ppl_etcd]
                       ]
            }
  where
    settings = [ClusterConfig.clusterConfigAfter members (clusterConfigOf plan.ppl_cluster pcc) | Just pcc <- [plan.ppl_cluster_config]]

    members = map memberNode plan.ppl_members

    -- each etcd call after the previous one, so that a change restarting every member restarts them in turn
    etcds = foldl (\done e -> done <> [etcdNode (lastList done) e]) [] (concat plan.ppl_etcd)
    lastList xs = [last xs | not (null xs)]

    etcdNode :: [Op] -> PlannedEtcd -> Op
    etcdNode previous e =
        op "control-plane-patroni-etcd" (deps (trackedGraph call : previous)) $ \actions ->
            actions
                { ref = mkRef "control-plane-patroni-etcd" (plan.ppl_name, e.pet_name)
                , help = Text.unwords ["etcd member", e.pet_name, "of", plan.ppl_cluster.cs_scope, "on", e.pet_ssh_user <> "@" <> e.pet_ssh_host]
                , notes =
                    [ "reached at " <> address <> ", client port " <> Text.pack (show e.pet_setup.eset_client_port) <> ", peer port " <> Text.pack (show e.pet_setup.eset_peer_port) <> ", over TLS"
                    , if joining then "joins the running cluster (member add), then starts with existing" else "founds the cluster (initial-cluster-state new, behind the seed guard)"
                    ]
                }
      where
        call = selfCall e.pet_ssh_user e.pet_ssh_host (PatroniEtcdTarget e.pet_setup)
        mine = [m | m <- e.pet_setup.eset_members, m.ems_name == e.pet_name]
        address = case mine of
            (m : _) -> m.ems_address
            [] -> e.pet_ssh_host
        joining = any (.ems_join) mine

    haproxyNodes = [(h.pha_name, haproxyNode h) | h <- plan.ppl_haproxies]
    haproxies = map snd haproxyNodes
    bouncerNodes = [(b.pbo_name, bouncerNode b) | b <- plan.ppl_bouncers]
    bouncers = map snd bouncerNodes

    memberNode :: PlannedMember -> Op
    memberNode pm =
        op "control-plane-patroni-member" (deps (trackedGraph call : etcds)) $ \actions ->
            actions
                { ref = mkRef "control-plane-patroni-member" (plan.ppl_name, m.ms_name)
                , help = Text.unwords ["Patroni member", m.ms_name, "of", plan.ppl_cluster.cs_scope, "on", m.ms_ssh_user <> "@" <> m.ms_ssh_host]
                , notes =
                    [ "reached at " <> m.ms_address
                    , Text.pack (show (length pm.pm_setup.mset_applications)) <> " application roles, made here only while this member is not in recovery"
                    ]
                        <> [agentNote a | Just a <- [pm.pm_setup.mset_agent]]
                }
      where
        m = pm.pm_member
        call = selfCall m.ms_ssh_user m.ms_ssh_host (PatroniMemberTarget pm.pm_setup)

    haproxyNode :: PlannedHaproxy -> Op
    haproxyNode h =
        op "control-plane-patroni-haproxy" (deps [trackedGraph call]) $ \actions ->
            actions
                { ref = mkRef "control-plane-patroni-haproxy" (plan.ppl_name, h.pha_name)
                , help = Text.unwords ["HAProxy box", h.pha_name, "of", plan.ppl_cluster.cs_scope, "on", h.pha_ssh_user <> "@" <> h.pha_ssh_host]
                , notes =
                    [ "listens on port " <> Text.pack (show h.pha_setup.hset_listen_port) <> ", reached by the bouncers at " <> h.pha_for_bouncers
                    , "to whichever member answers /primary"
                    ]
                        <> [replicaNote r | Just r <- [h.pha_setup.hset_replicas]]
                        <> [metricsNote p | Just p <- [h.pha_setup.hset_metrics_port]]
                        <> [agentNote a | Just a <- [h.pha_setup.hset_agent]]
                }
      where
        call = selfCall h.pha_ssh_user h.pha_ssh_host (PatroniHaproxyTarget h.pha_setup)

    bouncerNode :: PlannedBouncer -> Op
    bouncerNode b =
        op "control-plane-patroni-bouncer" (deps (trackedGraph call : [n | (name, n) <- haproxyNodes, name `elem` take 1 b.pbo_setup.bset_haproxies])) $ \actions ->
            actions
                { ref = mkRef "control-plane-patroni-bouncer" (plan.ppl_name, b.pbo_name)
                , help = Text.unwords ["bouncer", b.pbo_name, "of", plan.ppl_cluster.cs_scope, "on", b.pbo_ssh_user <> "@" <> b.pbo_ssh_host]
                , notes =
                    [ "PgBouncer on port " <> Text.pack (show b.pbo_setup.bset_listen_port) <> ", reached by the applications at " <> b.pbo_for_apps
                    , "through the HAProxy boxes " <> Text.intercalate ", " b.pbo_setup.bset_haproxies <> ", tried in that order, at " <> Text.intercalate "," b.pbo_setup.bset_haproxy_hosts <> " port " <> Text.pack (show b.pbo_setup.bset_haproxy_port)
                    , "routes " <> Text.intercalate ", " b.pbo_setup.bset_databases
                    ]
                        <> [ "routes " <> Text.intercalate ", " (map (replicaAlias r.brep_alias_suffix) r.brep_databases) <> " through the same boxes' replica listener, port " <> Text.pack (show r.brep_port)
                           | Just r <- [b.pbo_setup.bset_replicas]
                           , not (null r.brep_databases)
                           ]
                        <> [agentNote a | Just a <- [b.pbo_setup.bset_agent]]
                        <> [exporterNote st | Just st <- [b.pbo_setup.bset_stats]]
                }
      where
        call = selfCall b.pbo_ssh_user b.pbo_ssh_host (PatroniBouncerTarget b.pbo_setup)

    apps = map instanceNode plan.ppl_instances

    instanceNode :: PatroniInstance -> Op
    instanceNode i = case instanceConfig i of
        Right cfg ->
            App.setupAppInstanceAfter
                (members <> [n | (name, n) <- bouncerNodes, name == i.pin_bouncer])
                reportPrint
                Ssh.preExistingRemoteMachine
                self
                plan.ppl_self
                AppTarget
                (App.uploadBinary reportPrint i.pin_binary)
                cfg
        Left problems ->
            -- 'ControlPlane.Patroni.Gen.genPatroni' refuses these; a directive written by hand may not
            op "app-instance" nodeps $ \actions ->
                actions
                    { ref = mkRef "app-instance" i.pin_name
                    , help = Text.unwords ["app instance", i.pin_name, "(refused)"]
                    , notes = problems
                    , up = throwIO (userError (Text.unpack (Text.intercalate "; " problems)))
                    }

    lbs = map (lbNode self plan.ppl_name plan.ppl_self) plan.ppl_lbs

    dns = dnsNodes plan.ppl_dns lbs

    collector = [targetsFileOp c | Just c <- [plan.ppl_scrape_targets]] <> [rulesFileOp r | Just r <- [plan.ppl_alert_rules]]

    selfCall user host directive =
        Self.uploadAndCallSelfAsSudo
            reportPrint
            reportPrint
            "tmp"
            (Self.Remote user host)
            plan.ppl_self
            Ssh.preExistingRemoteMachine
            self
            CLI.Up
            directive

{- | What the commanding machine pushes for one instance, or why not: an
instance whose bouncer is not in the plan has no connection string.
-}
instanceConfig :: PatroniInstance -> Either [Text.Text] App.AppInstanceConfig
instanceConfig i
    | Text.null i.pin_bouncer_host = Left ["app instance \"" <> i.pin_name <> "\": no bouncer named \"" <> i.pin_bouncer <> "\""]
    | otherwise =
        Right
            App.AppInstanceConfig
                { App.app_cfg_name = i.pin_name
                , App.app_cfg_remote = Self.Remote i.pin_ssh_user i.pin_ssh_host
                , App.app_cfg_connection =
                    Postgres.ConnString
                        { Postgres.connstring_server = Postgres.Server i.pin_bouncer_host i.pin_bouncer_port
                        , Postgres.connstring_user = Postgres.User i.pin_role
                        , Postgres.connstring_user_pass = i.pin_passfile
                        , Postgres.connstring_db = Postgres.Database i.pin_database
                        }
                , App.app_cfg_args = i.pin_args
                , App.app_cfg_connstringFlag = i.pin_connstring_flag
                , App.app_cfg_replica = replicaConnectionOf i
                }

{- | The builtin's declaration for a plan's cluster-config node: the
parameters it owns, every member by its name at its REST address (as the
HAProxy boxes ask them), and the restarts' settings. No member is named
leader: the patch goes to whichever answers first, and the restarts read who
leads on every turn.
-}
clusterConfigOf :: ClusterSpec -> PlannedClusterConfig -> ClusterConfig.ClusterConfig
clusterConfigOf c pcc =
    ClusterConfig.ClusterConfig
        { ClusterConfig.cc_settings = [ClusterConfig.parameter k v | (k, v) <- Map.toList pcc.pcc_parameters]
        , ClusterConfig.cc_restarts =
            Rolling.RollingMaintenance
                { Rolling.rm_scope = c.cs_scope
                , Rolling.rm_members = [(m.ms_name, hostPort m.ms_address c.cs_rest_port) | m <- c.cs_members]
                , Rolling.rm_server_version = Nothing
                , Rolling.rm_credentials_file = pcc.pcc_rest_credentials_file
                , Rolling.rm_settle_seconds = pcc.pcc_settle_seconds
                }
        }

-------------------------------------------------------------------------------
-- On a member

{- | One member: Debian's packages, Patroni, then the applications' roles and
databases. A directive naming a member the cluster does not have refuses.
-}
memberTargetOp :: MemberSetup -> Op
memberTargetOp setup = case [m | m <- c.cs_members, m.ms_name == setup.mset_member] of
    [m] ->
        let member = Patroni.patroniMember reportPrint Debian.systemctl (patroniBinary c) (patroniConfigOf c m)
         in withAgent c.cs_scope ("member " <> m.ms_name) setup.mset_agent (applicationsNode setup `inject` member)
    _ ->
        op "patroni-control-plane-member" nodeps $ \actions ->
            actions
                { ref = mkRef "patroni-control-plane-member" (c.cs_scope, setup.mset_member)
                , help = "member " <> setup.mset_member <> " of " <> c.cs_scope <> " (refused)"
                , notes = [refusal]
                , up = throwIO (userError (Text.unpack refusal))
                }
  where
    c = setup.mset_cluster
    refusal = "the cluster " <> c.cs_scope <> " has no single member named " <> setup.mset_member

{- | Patroni's package and the ones it needs (Postgres itself, etcd's client),
as the binary 'Patroni.patroniMember' installs.

Each package is installed after 'noMainCluster': Debian's @postgresql-V@
otherwise creates (and starts) a cluster @V\/main@ on installation, whose
data directory Patroni would then adopt instead of bootstrapping or cloning
one. A machine where that already happened keeps its cluster: nothing here
removes a data directory.
-}
patroniPackages :: ClusterSpec -> Track' (Binary "patroni")
patroniPackages c = Track $ \_ ->
    op "patroni-packages" (deps [deb (Package p) `inject` noMainCluster | p <- pkgs]) $ \actions ->
        actions
            { ref = mkRef "patroni-packages" pkgs
            , help = "Debian packages for a Patroni member: " <> Text.unwords pkgs
            }
  where
    pkgs = sort ("patroni" : c.cs_packages)

{- | 'patroniPackages', then, with an etcd over TLS ('cs_etcd_tls'), the
client key given to @postgres@ (Patroni's user, made by the packages) with
mode @0600@: Patroni reads it when it starts, so this comes before the
unit. Without TLS it is 'patroniPackages', the same node.
-}
patroniBinary :: ClusterSpec -> Track' (Binary "patroni")
patroniBinary c = case c.cs_etcd_tls of
    Nothing -> patroniPackages c
    Just t -> Track $ \x ->
        FS.ownedFile (FS.FileOwnership t.tp_key (Just "postgres") Nothing 0o600) `inject` run (patroniPackages c) x

{- | postgresql-common's drop-in saying that installing a server package
creates no cluster (@createcluster.conf@'s own @create_main_cluster@, read
from @createcluster.d@ as well).
-}
noMainCluster :: Op
noMainCluster =
    FS.filecontentsInSharedDir
        (FS.FileContents "/etc/postgresql-common/createcluster.d/salmon-patroni.conf" ("# salmon: Patroni makes the cluster\ncreate_main_cluster = false\n" :: Text.Text))

{- | The applications' roles, passwords and databases, made on this member if
it is not in recovery when the node runs; on a replica it does nothing, as
the pair's applications node does: the rows arrive through the WAL from
whichever member made them. There is no @check@: every statement is
compare-then-set, and asking costs what doing costs.
-}
applicationsNode :: MemberSetup -> Op
applicationsNode setup =
    op "patroni-cluster-applications" nodeps $ \actions ->
        actions
            { ref = mkRef "patroni-cluster-applications" (c.cs_scope, setup.mset_member)
            , help = Text.unwords ["applications of", c.cs_scope, "on member", setup.mset_member, "(made only where not in recovery)"]
            , notes =
                [ Text.unwords ["role", a.ca_role, "owns database", a.ca_database <> ",", "password from", Text.pack a.ca_passfile]
                | a <- setup.mset_applications
                ]
            , up = runScript (applicationsScript setup)
            }
  where
    c = setup.mset_cluster

{- | The script 'applicationsNode' runs, as root, on the member: whether the
local server is in recovery, then the pair's statements
('Prereqs.applicationStatements') if it is not. A server that does not
answer fails the script; it is not read as a replica.
-}
applicationsScript :: MemberSetup -> String
applicationsScript setup =
    unlines $
        [ "set -e"
        , "export LANG=C LC_ALL=C"
        , "salmon_recovery=$(" <> psqlBase <> " -c 'SELECT pg_is_in_recovery()')"
        , "if [ \"$salmon_recovery\" = f ]; then"
        ]
            <> concatMap (map ("  " <>) . Prereqs.applicationStatements psqlBase . asApplication) setup.mset_applications
            <> [ "  :"
               , "elif [ \"$salmon_recovery\" = t ]; then"
               , "  echo 'in recovery: the roles and databases are made where the server is not'"
               , "else"
               , "  echo \"unexpected answer from pg_is_in_recovery(): $salmon_recovery\" >&2"
               , "  exit 1"
               , "fi"
               ]
  where
    c = setup.mset_cluster
    psqlBase = "runuser -u postgres -- psql -p " <> show c.cs_pg_port <> " -tAX -v ON_ERROR_STOP=1 -d postgres"
    asApplication :: ClusterApplication -> Prereqs.Application
    asApplication a =
        Prereqs.Application
            { Prereqs.app_role = a.ca_role
            , Prereqs.app_database = a.ca_database
            , Prereqs.app_passfile = a.ca_passfile
            , Prereqs.app_clients = []
            , Prereqs.app_hba_method = ""
            }

-- | @sh -s@ with the script on standard input (never this process's own).
runScript :: String -> IO ()
runScript script = do
    -- bytes both ways, UTF-8, never the locale's encoding (which under
    -- LANG=C throws on a non-ASCII byte of the script or of its output)
    (code, out, err) <- readCreateProcessWithExitCode (proc "sh" ["-s"]) (TextEncoding.encodeUtf8 (Text.pack script))
    case code of
        ExitSuccess -> pure ()
        ExitFailure n ->
            throwIO (userError ("the applications' script exited " <> show n <> ": " <> Text.unpack (TextEncoding.decodeUtf8Lenient (err <> out))))

-------------------------------------------------------------------------------
-- On a bouncer machine

{- | PgBouncer, with the unit 'PgBouncer.setup' writes, after a check that the
installed PgBouncer knows @load_balance_hosts@ (1.24.0: Debian trixie's
1.24.1 does, bookworm's 1.18 does not). A directive whose databases cannot be
routed to the leader refuses.
-}
bouncerTargetOp :: BouncerSetup -> Op
bouncerTargetOp s = case bouncerConfigOf s of
    Right cfg ->
        withAgent s.bset_scope ("bouncer " <> s.bset_name) s.bset_agent $ op "patroni-control-plane-bouncer" (deps (bouncer cfg : [exporter cfg st | Just st <- [s.bset_stats]])) $ \actions ->
            actions
                { ref = mkRef "patroni-control-plane-bouncer" (s.bset_scope, s.bset_name)
                , help = "bouncer " <> s.bset_name <> " of " <> s.bset_scope <> ": PgBouncer, through the HAProxy boxes " <> Text.intercalate ", " s.bset_haproxies <> " in that order, to whichever member leads"
                , notes = [exporterNote st | Just st <- [s.bset_stats]] <> ["PgBouncer from PGDG's apt repository (apt.postgresql.org)" | fromPgdg]
                }
    Left refusal ->
        op "patroni-control-plane-bouncer" nodeps $ \actions ->
            actions
                { ref = mkRef "patroni-control-plane-bouncer" (s.bset_scope, s.bset_name)
                , help = "bouncer " <> s.bset_name <> " of " <> s.bset_scope <> " (refused)"
                , notes = [refusal]
                , up = throwIO (userError (Text.unpack refusal))
                }

  where
    fromPgdg = s.bset_pgbouncer_from_pgdg == Just True
    -- The distribution's package unless the declaration opts in to PGDG's.
    pgbouncerBin
        | fromPgdg = PgBouncerPgdg.pgbouncerFromPgdg
        | otherwise = Debian.pgbouncer
    bouncer cfg =
        PgBouncer.setupUnit
            [PgBouncer.versionAtLeast pgbouncerBin PgBouncer.loadBalanceHostsMinVersion]
            (PgBouncer.systemdConfigWith Systemd.noHardening cfg)
            reportPrint
            Debian.systemctl
            pgbouncerBin
            cfg
    -- after PgBouncer: the exporter exits if PgBouncer does not answer when it starts
    exporter cfg st =
        Exporter.setup
            [bouncer cfg]
            reportPrint
            reportPrint
            Debian.systemctl
            Debian.useradd
            (Debian.installWith "prometheus-pgbouncer-exporter")
            (exporterConfigOf s.bset_listen_port st)

-------------------------------------------------------------------------------
-- On a HAProxy box

-- | HAProxy, one listener to whichever member answers @\/primary@.
haproxyTargetOp :: HaproxySetup -> Op
haproxyTargetOp s =
    withAgent s.hset_scope ("HAProxy box " <> s.hset_name) s.hset_agent $ op "patroni-control-plane-haproxy" (deps [Haproxy.setup reportPrint Debian.systemctl (Debian.installWith "haproxy") (haproxyConfigOf s)]) $ \actions ->
        actions
            { ref = mkRef "patroni-control-plane-haproxy" (s.hset_scope, s.hset_name)
            , help = "HAProxy box " <> s.hset_name <> " of " <> s.hset_scope <> ": to whichever member answers /primary"
            , notes = actions.notes <> [replicaNote r | Just r <- [s.hset_replicas]] <> [metricsNote p | Just p <- [s.hset_metrics_port]] <> metricsSecurityNotes s
            }

-- | Where a box's HAProxy exporter listens, for @notes@ (only when it has one).
metricsNote :: Int -> Text.Text
metricsNote p = "HAProxy's Prometheus exporter on port " <> Text.pack (show p) <> ", GET /metrics"

-- | How a box's exporter is protected, for @notes@ (only when it is: paths, never contents).
metricsSecurityNotes :: HaproxySetup -> [Text.Text]
metricsSecurityNotes s =
    ["the exporter over TLS, certificate from " <> Text.pack f | Just f <- [s.hset_metrics_crt]]
        <> ["the exporter behind basic auth, userlist from " <> Text.pack f | Just f <- [s.hset_metrics_userlist]]

{- | What a box's replica listener asks, for @notes@ (only when the box has
one: a box without it says what it said before).
-}
replicaNote :: HaproxyReplicas -> Text.Text
replicaNote r =
    "replica listener on port "
        <> Text.pack (show r.hrep_port)
        <> ", to whichever members answer "
        <> Haproxy.checkPath (replicaRole r)
        <> (if r.hrep_leader_fallback == Just True then " (the leader included)" else "")
