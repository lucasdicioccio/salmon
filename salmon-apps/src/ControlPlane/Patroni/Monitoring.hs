{- | Monitoring for the Patroni variant (@cp_monitoring@), at the stub scope
of @specs\/pg-ha-control-plane.md@ §5: what the existing builtin
("Salmon.Builtin.Nodes.Monitoring") offers, placed on every machine of the
database tier, plus HAProxy's own exporter and Patroni's own @\/metrics@.

* __Members__: Patroni's REST API already serves @GET \/metrics@ (no change
  on the member: the address and port are the ones the HAProxy boxes ask
  @\/primary@ on). It is the health and lag source: whether Postgres runs,
  whether the member holds the leader lock or streams, and its WAL
  positions. Every member is a target; none is named as leader or replica,
  in a label or anywhere else.
* __HAProxy boxes__: HAProxy's exporter on 'hset_metrics_port', every
  address ('Haproxy.haproxy_prometheus'): how many members pass each
  listener's check, per box.
* __Every machine__ (members, boxes, bouncers): node_exporter
  ('Monitoring.setup'), with its systemd collector reporting the three units
  salmon writes ('watchedUnits'). PgBouncer exports nothing without a stats
  login (a credential), so a bouncer is watched through its unit and its
  machine only.
* __The collector__: one @file_sd_configs@ file on a machine that already
  runs a collector ('collectorTargetOp', a self-call like every other
  machine's), listing all of the above with labels saying which deployment,
  cluster, member, box or machine a target is. Nothing waits for it, and it
  waits for nothing: the file is worth having while a member is down.

No alert rules, no dashboards, no collector: those wait on the choice of a
monitoring stack (the spec's open question).

Without @cp_monitoring@ none of this exists: every new directive field is
absent from the JSON, and every file, @ref@, @help@ and @note@ is what it
was.
-}
module ControlPlane.Patroni.Monitoring (
    defaultAgentListen,
    defaultAgentPort,
    defaultHaproxyMetricsPort,
    watchedUnits,
    agentSpecOf,
    haproxyMetricsPortOf,
    collectorOf,
    monitoringProblems,
    reservedLabels,
    agentConfigOf,
    scrapeTargetsOf,
    withAgent,
    agentNote,
    collectorTargetOp,
    collectorNote,
) where

import Data.List (nub)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import System.FilePath (takeExtension)

import Salmon.Builtin.Extension
import qualified Salmon.Builtin.Nodes.Debian.OS as Debian
import qualified Salmon.Builtin.Nodes.Monitoring as Monitoring
import Salmon.Op.Ref (mkRef)
import Salmon.Reporter (reportPrint)

import ControlPlane.Gen (accountName, hostName, plainPath, port, quoted, showT)
import ControlPlane.Patroni.Seed
import ControlPlane.Spec

-- | Where every node_exporter binds when the declaration says nothing: every IPv4 address, as Debian's package does.
defaultAgentListen :: Text
defaultAgentListen = "0.0.0.0"

-- | node_exporter's registered port.
defaultAgentPort :: Int
defaultAgentPort = 9100

-- | HAProxy's exporter on a box, the port HAProxy's own documentation uses for it.
defaultHaproxyMetricsPort :: Int
defaultHaproxyMetricsPort = 8404

{- | The units node_exporter's systemd collector reports: the ones salmon
writes for Patroni, HAProxy and PgBouncer. The same three on every machine,
so that a machine holding a box and a bouncer gets one exporter
configuration from both self-calls (a unit absent from a machine is simply
not reported).
-}
watchedUnits :: [Text]
watchedUnits = ["patroni.service", "haproxy.service", "pgbouncer.service"]

-- | The exporter every machine of the deployment runs.
agentSpecOf :: MonitoringSeed -> AgentSpec
agentSpecOf mon =
    AgentSpec
        { ag_listen_addr = fromMaybe defaultAgentListen mon.mon_agent_listen
        , ag_port = fromMaybe defaultAgentPort mon.mon_agent_port
        , ag_units = watchedUnits
        }

haproxyMetricsPortOf :: MonitoringSeed -> Int
haproxyMetricsPortOf mon = fromMaybe defaultHaproxyMetricsPort mon.mon_haproxy_port

{- | The scrape-target file: one group per member (Patroni), per box
(HAProxy) and per machine (node_exporter; a machine is an ssh host, reached
at the first address the declaration gives it), in declaration order.
-}
collectorOf :: Text -> ClusterSpec -> [PlannedHaproxy] -> [PlannedBouncer] -> MonitoringSeed -> PlannedCollector
collectorOf name cluster haproxies bouncers mon =
    PlannedCollector
        { pco_ssh_user = mon.mon_collector_ssh_user
        , pco_ssh_host = mon.mon_collector_ssh_host
        , pco_setup =
            CollectorSetup
                { cset_name = name
                , cset_scope = cluster.cs_scope
                , cset_file = mon.mon_targets_file
                , cset_groups = patroni <> haproxy <> nodes
                }
        }
  where
    labelled job extra = Map.union (Map.fromList ([("job", job), ("cp_deployment", name), ("cp_cluster", cluster.cs_scope)] <> extra)) (fromMaybe Map.empty mon.mon_labels)
    patroni =
        [ ScrapeGroup (labelled "patroni" [("cp_member", m.ms_name)]) [ScrapeTarget m.ms_address cluster.cs_rest_port]
        | m <- cluster.cs_members
        ]
    haproxy =
        [ ScrapeGroup (labelled "haproxy" [("cp_haproxy_box", h.pha_name)]) [ScrapeTarget h.pha_for_bouncers (haproxyMetricsPortOf mon)]
        | h <- haproxies
        ]
    agent = agentSpecOf mon
    parts =
        [(m.ms_ssh_host, m.ms_address, "member:" <> m.ms_name) | m <- cluster.cs_members]
            <> [(h.pha_ssh_host, h.pha_for_bouncers, "haproxy:" <> h.pha_name) | h <- haproxies]
            <> [(b.pbo_ssh_host, b.pbo_for_apps, "bouncer:" <> b.pbo_name) | b <- bouncers]
    nodes =
        [ ScrapeGroup
            (labelled "node" [("cp_machine", host), ("cp_parts", Text.intercalate "," [p | (h, _, p) <- parts, h == host])])
            [ScrapeTarget address agent.ag_port]
        | host <- nub [h | (h, _, _) <- parts]
        , (address : _) <- [[a | (h, a, _) <- parts, h == host]]
        ]

-- | The labels 'collectorOf' sets itself; 'mon_labels' may not name them.
reservedLabels :: [Text]
reservedLabels = ["job", "cp_deployment", "cp_cluster", "cp_member", "cp_haproxy_box", "cp_machine", "cp_parts"]

{- | Everything wrong with a declaration's monitoring, given what the rest of
it derives (the ports already taken on the tier's machines).
-}
monitoringProblems :: Text -> ClusterSpec -> [PlannedHaproxy] -> [PlannedBouncer] -> Maybe Int -> MonitoringSeed -> [Text]
monitoringProblems name cluster haproxies bouncers replicaPort mon =
    concat
        [ [who <> "the collector's ssh user " <> quoted mon.mon_collector_ssh_user <> " is not a user name" | not (accountName mon.mon_collector_ssh_user)]
        , [who <> "the collector's ssh host " <> quoted mon.mon_collector_ssh_host <> " is not a host" | not (hostName mon.mon_collector_ssh_host)]
        , [ who <> "the targets file " <> quoted (Text.pack mon.mon_targets_file) <> " is not an absolute path"
          | not (plainPath mon.mon_targets_file)
          ]
        , [ who <> "the targets file " <> quoted (Text.pack mon.mon_targets_file) <> " does not end in .json, .yml or .yaml, the files file_sd_configs reads"
          | takeExtension mon.mon_targets_file `notElem` [".json", ".yml", ".yaml"]
          ]
        , [who <> field <> " " <> showT p <> " is not a port" | (field, Just p) <- [("mon_agent_port", mon.mon_agent_port), ("mon_haproxy_port", mon.mon_haproxy_port)], not (port p)]
        , [ who <> "node_exporter and HAProxy's exporter are both on port " <> showT agentPort <> " (a box runs both)"
          | agentPort == metricsPort
          , not (null haproxies)
          ]
        , [ who <> what <> " is on port " <> showT p <> ", which the deployment already uses for " <> taken
          | (what, p) <- [("node_exporter", agentPort)] <> [("HAProxy's exporter", metricsPort) | not (null haproxies)]
          , (taken, q) <- tierPorts
          , p == q
          ]
        , [who <> "the label " <> quoted l <> " is set by the deployment itself" | l <- userLabels, l `elem` reservedLabels]
        , [who <> "the label " <> quoted l <> " starts with __, which Prometheus keeps for itself" | l <- userLabels, "__" `Text.isPrefixOf` l]
        , map (who <>) (Monitoring.validateAgent (agentConfigOf (agentSpecOf mon)))
        , map (who <>) (Monitoring.validateTargets (scrapeTargetsOf (collectorOf name cluster haproxies bouncers mon).pco_setup))
        ]
  where
    who = "cp_monitoring: "
    agentPort = (agentSpecOf mon).ag_port
    metricsPort = haproxyMetricsPortOf mon
    userLabels = maybe [] Map.keys mon.mon_labels
    tierPorts =
        [("Postgres", cluster.cs_pg_port), ("Patroni's REST API", cluster.cs_rest_port)]
            <> [("the HAProxy box " <> quoted h.pha_name <> "'s leader listener", h.pha_setup.hset_listen_port) | h <- haproxies]
            <> [("the HAProxy boxes' replica listener", p) | Just p <- [replicaPort]]
            <> [("the bouncer " <> quoted b.pbo_name, b.pbo_setup.bset_listen_port) | b <- bouncers]

-------------------------------------------------------------------------------
-- What the machines run

-- | The builtin's agent: Debian's exporter, its systemd collector on, limited to 'ag_units'.
agentConfigOf :: AgentSpec -> Monitoring.AgentConfig
agentConfigOf a =
    (Monitoring.nodeExporter a.ag_listen_addr)
        { Monitoring.agent_listen_port = a.ag_port
        , Monitoring.agent_collectors_enabled = ["systemd" | not (null a.ag_units)]
        , Monitoring.agent_extra_flags =
            -- a unit's dot as [.]: the flag is a regular expression, and a
            -- backslash is refused in a unit's command line by the builtin
            ["--collector.systemd.unit-include=(" <> Text.intercalate "|" (map (Text.replace "." "[.]") a.ag_units) <> ")" | not (null a.ag_units)]
        }

-- | The builtin's scrape-target file.
scrapeTargetsOf :: CollectorSetup -> Monitoring.ScrapeTargets
scrapeTargetsOf s =
    Monitoring.ScrapeTargets
        { Monitoring.scrape_file = s.cset_file
        , Monitoring.scrape_groups =
            [ Monitoring.TargetGroup g.sg_labels [Monitoring.Target t.st_host t.st_port | t <- g.sg_targets]
            | g <- s.cset_groups
            ]
        }

{- | A target's graph, with node_exporter beside it when it has one, under a
node of its own: the exporter waits for nothing of the target's and holds
nothing of it back. Without an agent, the target's graph as it was.
-}
withAgent :: Text -> Text -> Maybe AgentSpec -> Op -> Op
withAgent _ _ Nothing target = target
withAgent scope machine (Just a) target =
    op "patroni-control-plane-monitored" (deps [target, agent]) $ \actions ->
        actions
            { ref = mkRef "patroni-control-plane-monitored" (scope, machine)
            , help = machine <> " of " <> scope <> ", with node_exporter beside it"
            , notes = [agentNote a]
            }
  where
    agent = Monitoring.setup reportPrint Debian.systemctl (Debian.installWith "prometheus-node-exporter") (agentConfigOf a)

agentNote :: AgentSpec -> Text
agentNote a =
    "node_exporter on " <> Monitoring.hostPort a.ag_listen_addr a.ag_port <> ", reporting the units " <> Text.intercalate ", " a.ag_units

-- | The collector's machine: the scrape-target file, nothing else.
collectorTargetOp :: CollectorSetup -> Op
collectorTargetOp s =
    op "patroni-control-plane-collector" (deps [Monitoring.scrapeTargets (scrapeTargetsOf s)]) $ \actions ->
        actions
            { ref = mkRef "patroni-control-plane-collector" (s.cset_scope, s.cset_file)
            , help = "scrape targets of " <> s.cset_scope <> " for a collector reading " <> Text.pack s.cset_file
            , notes = [collectorNote s]
            }

collectorNote :: CollectorSetup -> Text
collectorNote s =
    Text.intercalate
        ", "
        [ count "patroni" "members' Patroni /metrics"
        , count "haproxy" "HAProxy boxes' exporters"
        , count "node" "machines' node_exporters"
        ]
  where
    count job what = showT (length [() | g <- s.cset_groups, Map.lookup "job" g.sg_labels == Just job]) <> " " <> what
