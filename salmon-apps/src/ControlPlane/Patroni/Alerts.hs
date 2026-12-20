{- | Alert rules for the Patroni variant's monitoring (@cp_monitoring@'s
@mon_alerts@, "ControlPlane.Patroni.Monitoring"): one Prometheus rule file,
written on the commanding machine beside the scrape-target file, over the
series those targets serve. Getting it to Prometheus (@rule_files@) is the
operator's, as for the targets file.

The alerts __report__; nothing acts on them. None names a member as leader
or replica: the ones about the leader are counts over the whole cluster
(how many members Patroni says hold the leader lock, how many members pass
@\/primary@ behind one box), and the per-member ones carry the member's
@cp_member@ label, which is its name, never its role.

* __Targets__: any target of the deployment that does not answer a scrape
  (@up == 0@, every job, so a job added later is covered); a watched unit
  node_exporter reports as not active.
* __The leader__, from Patroni's own @\/metrics@: no member holding the
  leader lock (or Patroni saying the cluster is unlocked), more than one
  member saying it holds it, no member's Patroni answering at all,
  failsafe mode active (the DCS is unreachable and the leader keeps its
  role on the members' word).
* __Members__: Postgres not running under a member's Patroni; a member that
  says it is a replica and does not stream; replay lag in bytes (the
  highest leader position Patroni reports in the cluster, less the member's
  replayed position) over 'alerts_lag_bytes', else @cp_replicas@'
  @rep_max_lag_bytes@ when declared, else 'defaultLagBytes'; and, when
  asked for, in seconds.
* __HAProxy boxes__: no member passing a box's leader listener's
  @\/primary@ check, or more than one; with a replica listener, no member
  passing its check.

Without @mon_alerts@ none of this exists: the plan's field is absent from
the JSON, and nothing is written.
-}
module ControlPlane.Patroni.Alerts (
    defaultLagBytes,
    defaultLagFor,
    defaultFor,
    alertRulesOf,
    alertsProblems,
    Alert (..),
    alertsOf,
    renderRules,
    rulesFileOp,
    rulesNote,
) where

import qualified Data.Char as Char
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import qualified Data.Text as Text
import System.FilePath (takeExtension)

import Salmon.Builtin.Extension
import qualified Salmon.Builtin.Nodes.Filesystem as FS
import qualified Salmon.Builtin.Nodes.Monitoring as Monitoring
import Salmon.Op.Ref (mkRef)

import ControlPlane.Gen (plainPath, quoted, showT)
import ControlPlane.Patroni.Seed
import ControlPlane.Spec

{- | Replay lag, in bytes, beyond which a member is reported when neither
@alerts_lag_bytes@ nor @cp_replicas@' @rep_max_lag_bytes@ is declared:
Patroni's @maximum_lag_on_failover@ as salmon's Patroni configuration
renders it (1 MiB). Past it, Patroni no longer considers the member for a
failover, so the alert says the cluster has one candidate fewer.
-}
defaultLagBytes :: Integer
defaultLagBytes = 1048576

{- | How long lag must last before it is reported: long enough that a burst
of writes, or a member catching up after a restart, does not page.
-}
defaultLagFor :: Text
defaultLagFor = "5m"

{- | How long every other condition must last: longer than one leader
change should take with the configuration salmon renders (Patroni's @ttl@
of 30s plus a @loop_wait@ of 10s; HAProxy's checks every 3s, 3 to fall),
so a switchover in progress is not reported.
-}
defaultFor :: Text
defaultFor = "1m"

{- | The rules of a monitored deployment, when it asks for them. The
@Maybe Int@ is @cp_replicas@' @rep_max_lag_bytes@: when declared, and
@alerts_lag_bytes@ is not, it is the lag threshold, so a member is reported
from the point the replica listener stops sending it reads.
-}
alertRulesOf :: Text -> ClusterSpec -> [PlannedHaproxy] -> Maybe Int -> MonitoringSeed -> Maybe AlertRulesSetup
alertRulesOf name cluster haproxies replicaMaxLag mon = rulesOf <$> mon.mon_alerts
  where
    rulesOf :: AlertsSeed -> AlertRulesSetup
    rulesOf a =
        AlertRulesSetup
            { ars_name = name
            , ars_scope = cluster.cs_scope
            , ars_file = a.alerts_rules_file
            , ars_lag_bytes = fromMaybe (maybe defaultLagBytes fromIntegral replicaMaxLag) a.alerts_lag_bytes
            , ars_lag_seconds = a.alerts_lag_seconds
            , ars_lag_for = fromMaybe defaultLagFor a.alerts_lag_for
            , ars_for = fromMaybe defaultFor a.alerts_for
            , ars_kept_labels = maybe [] Map.keys mon.mon_labels
            , ars_replica_listener = any (\h -> isJust h.pha_setup.hset_replicas) haproxies
            }

-- | Everything wrong with a declaration's alerts.
alertsProblems :: MonitoringSeed -> [Text]
alertsProblems mon = case mon.mon_alerts of
    Nothing -> []
    Just a ->
        concat
            [ [ who <> "the rules file " <> quoted (Text.pack a.alerts_rules_file) <> " is not an absolute path"
              | not (plainPath a.alerts_rules_file)
              ]
            , [ who <> "the rules file " <> quoted (Text.pack a.alerts_rules_file) <> " does not end in .yml or .yaml, the files rule_files reads"
              | takeExtension a.alerts_rules_file `notElem` [".yml", ".yaml"]
              ]
            , [ who <> "the rules file is the targets file"
              | a.alerts_rules_file == mon.mon_targets_file
              ]
            , [who <> "alerts_lag_bytes " <> Text.pack (show b) <> " is not positive" | Just b <- [a.alerts_lag_bytes], b <= 0]
            , [who <> "alerts_lag_seconds " <> showT s <> " is not positive" | Just s <- [a.alerts_lag_seconds], s <= 0]
            , [ who <> field <> " " <> quoted d <> " is not a Prometheus duration (e.g. 90s, 5m, 1h30m)"
              | (field, Just d) <- [("alerts_lag_for", a.alerts_lag_for), ("alerts_for", a.alerts_for)]
              , not (duration d)
              ]
            ]
  where
    who = "cp_monitoring.mon_alerts: "

{- | A Prometheus duration: one or more number-unit pairs (@90s@, @1h30m@).
That the units decrease is not checked: Prometheus refuses @30s1m@ when it
loads the file.
-}
duration :: Text -> Bool
duration t = not (Text.null t) && go t
  where
    go s
        | Text.null s = True
        | otherwise =
            let (digits, rest) = Text.span Char.isDigit s
             in not (Text.null digits) && case [r | u <- ["ms", "s", "m", "h", "d", "w", "y"], Just r <- [Text.stripPrefix u rest]] of
                    (r : _) -> go r
                    [] -> False

-------------------------------------------------------------------------------
-- The rules

-- | One alerting rule.
data Alert
    = Alert
    { alert_name :: Text
    , alert_expr :: Text
    , alert_for :: Text
    , alert_severity :: Text
    , alert_summary :: Text
    , alert_description :: Text
    }
    deriving (Eq, Show)

-- | The rules, in the order they are written.
alertsOf :: AlertRulesSetup -> [Alert]
alertsOf s =
    concat
        [
            [ Alert
                "ControlPlaneTargetDown"
                ("up" <> sel [] <> " == 0")
                s.ars_for
                "warning"
                "a target of the deployment {{ $labels.cp_deployment }} does not answer"
                "{{ $labels.job }} at {{ $labels.instance }} has not answered a scrape for a while. Salmon acts on nothing."
            , Alert
                "ControlPlaneUnitNotActive"
                ("node_systemd_unit_state" <> sel [("job", "node"), ("state", "active")] <> " == 0")
                s.ars_for
                "warning"
                "{{ $labels.name }} is not active on {{ $labels.cp_machine }}"
                "node_exporter on {{ $labels.cp_machine }} ({{ $labels.cp_parts }}) reports the unit {{ $labels.name }} not active. Salmon acts on nothing."
            , Alert
                "PatroniNoLeader"
                ( "(sum by (" <> by <> ") (patroni_primary" <> patroni <> ") == 0)"
                    <> " or (max by ("
                    <> by
                    <> ") (patroni_cluster_unlocked"
                    <> patroni
                    <> ") == 1)"
                )
                s.ars_for
                "critical"
                "no member of {{ $labels.cp_cluster }} holds the leader lock"
                "No member whose Patroni answers says it holds the leader lock, or Patroni says the cluster is unlocked. Writes through the leader listeners fail. Salmon names no leader and acts on nothing."
            , Alert
                "PatroniSeveralLeaders"
                ("sum by (" <> by <> ") (patroni_primary" <> patroni <> ") > 1")
                s.ars_for
                "critical"
                "{{ $value }} members of {{ $labels.cp_cluster }} say they hold the leader lock"
                "More than one member's Patroni reports itself as the leader. Salmon names no leader and acts on nothing."
            , Alert
                "PatroniNoMemberAnswers"
                ("sum by (" <> by <> ") (up" <> patroni <> ") == 0")
                s.ars_for
                "critical"
                "no member's Patroni of {{ $labels.cp_cluster }} answers"
                "No member's Patroni REST API answers a scrape: the other leader alerts cannot see anything. Salmon decides no machine is dead and acts on nothing."
            , Alert
                "PatroniFailsafeActive"
                ("max by (" <> by <> ") (patroni_failsafe_mode_is_active" <> patroni <> ") == 1")
                s.ars_for
                "warning"
                "{{ $labels.cp_cluster }} runs in failsafe mode"
                "Patroni cannot reach its DCS and the leader keeps its role because every member answers it. Salmon acts on nothing."
            , Alert
                "PatroniPostgresNotRunning"
                ("patroni_postgres_running" <> patroni <> " == 0")
                s.ars_for
                "warning"
                "Postgres is not running on the member {{ $labels.cp_member }}"
                "The Patroni of {{ $labels.cp_member }} answers and reports its Postgres not running. Salmon acts on nothing."
            , Alert
                "PatroniReplicaNotStreaming"
                ("(patroni_postgres_streaming" <> patroni <> " == 0) and (patroni_replica" <> patroni <> " == 1)")
                s.ars_for
                "warning"
                "the member {{ $labels.cp_member }} replicates without streaming"
                "The Patroni of {{ $labels.cp_member }} reports a replica that does not stream from the leader (it may be replaying from the archive). Salmon acts on nothing."
            , Alert
                "PatroniReplicaLagBytes"
                (lagBytes <> " > " <> Text.pack (show s.ars_lag_bytes))
                s.ars_lag_for
                "warning"
                "the member {{ $labels.cp_member }} is {{ $value | humanize1024 }}B behind"
                ( "The member {{ $labels.cp_member }} has replayed "
                    <> "more than "
                    <> Text.pack (show s.ars_lag_bytes)
                    <> " bytes less than the highest leader position Patroni reports in {{ $labels.cp_cluster }}. Salmon acts on nothing."
                )
            ]
        , [ Alert
                "PatroniReplicaLagSeconds"
                ( "((time() - patroni_xlog_replayed_timestamp"
                    <> patroni
                    <> ") > "
                    <> showT secs
                    <> ") and ("
                    <> lagBytes
                    <> " > 0)"
                )
                s.ars_lag_for
                "warning"
                "the member {{ $labels.cp_member }} last replayed a transaction {{ $value | humanizeDuration }} ago and is behind"
                ( "The member {{ $labels.cp_member }} has WAL left to replay and the last transaction it replayed committed more than "
                    <> showT secs
                    <> " seconds ago (an upper bound of its lag: Patroni exports no clock of the leader's). Salmon acts on nothing."
                )
          | Just secs <- [s.ars_lag_seconds]
          ]
        ,
            [ Alert
                "HaproxyLeaderListenerNoMember"
                ("haproxy_backend_active_servers" <> haproxy "leader" <> " == 0")
                s.ars_for
                "critical"
                "no member passes /primary behind the box {{ $labels.cp_haproxy_box }}"
                "HAProxy on {{ $labels.cp_haproxy_box }} has no member passing its leader listener's /primary check: writes through it fail. Salmon names no leader and acts on nothing."
            , Alert
                "HaproxyLeaderListenerSeveralMembers"
                ("haproxy_backend_active_servers" <> haproxy "leader" <> " > 1")
                s.ars_for
                "critical"
                "{{ $value }} members pass /primary behind the box {{ $labels.cp_haproxy_box }}"
                "HAProxy on {{ $labels.cp_haproxy_box }} has more than one member passing its leader listener's /primary check. Salmon names no leader and acts on nothing."
            ]
        , [ Alert
                "HaproxyReplicaListenerNoMember"
                ("haproxy_backend_active_servers" <> haproxy "replicas" <> " == 0")
                s.ars_for
                "warning"
                "no member passes the replica check behind the box {{ $labels.cp_haproxy_box }}"
                "HAProxy on {{ $labels.cp_haproxy_box }} has no member passing its replica listener's check: reads through it fail. Salmon acts on nothing."
          | s.ars_replica_listener
          ]
        ]
  where
    sel extra = "{" <> Text.intercalate "," [k <> "=" <> promString v | (k, v) <- ("cp_deployment", s.ars_name) : extra] <> "}"
    patroni = sel [("job", "patroni")]
    haproxy proxy = sel [("job", "haproxy"), ("proxy", proxy)]
    by = Text.intercalate ", " (["cp_deployment", "cp_cluster"] <> s.ars_kept_labels)
    -- per member: the highest leader position in the cluster less the
    -- member's replayed one, for members saying they are replicas
    lagBytes =
        "((max by ("
            <> by
            <> ") (patroni_xlog_location"
            <> patroni
            <> ") > 0) - on ("
            <> by
            <> ") group_right () (patroni_xlog_replayed_location"
            <> patroni
            <> " and (patroni_replica"
            <> patroni
            <> " == 1)))"

-- | A PromQL string literal: a JSON string is one (same escapes).
promString :: Text -> Text
promString = Monitoring.jsonString

{- | The rule file, in YAML: every scalar that is not a plain word is a
double-quoted (JSON) string, which YAML reads as written.
-}
renderRules :: AlertRulesSetup -> Text
renderRules s =
    Text.unlines $
        [ "# Alert rules of the deployment " <> s.ars_name <> " (Patroni cluster " <> s.ars_scope <> "), written by salmon."
        , "# They report; nothing acts on them. Load with Prometheus' rule_files."
        , "groups:"
        , "  - name: " <> str ("salmon-control-plane-" <> s.ars_name)
        , "    rules:"
        ]
            <> concatMap rule (alertsOf s)
  where
    str = Monitoring.jsonString
    rule :: Alert -> [Text]
    rule a =
        [ "      - alert: " <> a.alert_name
        , "        expr: " <> str a.alert_expr
        , "        for: " <> a.alert_for
        , "        labels:"
        , "          severity: " <> a.alert_severity
        , "        annotations:"
        , "          summary: " <> str a.alert_summary
        , "          description: " <> str a.alert_description
        ]

{- | The rule file, on the machine evaluating the deployment (the commanding
one), as the user running it, like the targets file. @down@ removes the
file, never its directory.
-}
rulesFileOp :: AlertRulesSetup -> Op
rulesFileOp s =
    op "control-plane-patroni-alert-rules" (deps [FS.filecontentsInSharedDir (FS.FileContents s.ars_file (renderRules s))]) $ \actions ->
        actions
            { ref = mkRef "control-plane-patroni-alert-rules" (s.ars_name, s.ars_file)
            , help = "alert rules of " <> s.ars_scope <> ", in " <> Text.pack s.ars_file <> " on the commanding machine"
            , notes = [rulesNote s]
            }

rulesNote :: AlertRulesSetup -> Text
rulesNote s =
    showT (length (alertsOf s))
        <> " alert rules (replay lag over "
        <> Text.pack (show s.ars_lag_bytes)
        <> " bytes"
        <> maybe "" (\secs -> " or " <> showT secs <> " seconds") s.ars_lag_seconds
        <> " for "
        <> s.ars_lag_for
        <> ", the rest for "
        <> s.ars_for
        <> ")"
