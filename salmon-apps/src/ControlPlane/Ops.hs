{- | The control plane's nodes: the 'Spec' as a graph, composing the existing
recipes and nothing new.

On the commanding machine ('planOp'):

* the pair with its prerequisites and the applications' roles and
  databases ("SreBox.PostgresPairPrereqs".'Prereqs.pairWithPrereqs');
* each application instance after it ("SreBox.AppInstance".'App.appInstanceOnPair':
  the binary pushed, then this program called on the instance's machine
  with an 'AppTarget');
* each load-balancer box (this program called on it with an 'LbTarget');
* with a DNS zone, each application's fan-out record set
  ("SreBox.DnsFanout", 'CloudDns.recordSet') after every box, so that a
  name is not published before what it points at was configured.

The boxes do not wait for the instances: nginx answers 502 for an upstream
not there yet, and nothing the boxes do touches the instances.

On a load-balancer box ('lbTargetOp'): nginx installed, one file per vhost
('Nginx.configFiles'), and the package's @nginx.service@ restarted only when
one of those files changed after it started
('Systemd.restartServiceWatching', rather than 'Nginx.setup', which restarts
on every pass). A vhost dropped from the declaration leaves its file behind,
as 'Nginx.configFiles' always has.
-}
module ControlPlane.Ops (
    program,
    planOp,
    lbTargetOp,
) where

import qualified Data.Text as Text

import Salmon.Builtin.Extension
import Salmon.Builtin.Nodes.Debian.Package (packagesKeptTrack)
import Salmon.Builtin.Nodes.Binary (justInstall)
import qualified Salmon.Builtin.Nodes.Debian.OS as Debian
import qualified Salmon.Builtin.Nodes.Nginx as Nginx
import qualified Salmon.Builtin.Nodes.Ssh as Ssh
import qualified Salmon.Builtin.Nodes.Systemd as Systemd
import Salmon.Op.OpGraph (inject)
import Salmon.Op.Ref (mkRef)
import Salmon.Op.Track (Track (..))
import Salmon.Reporter (reportPrint)

import qualified SreBox.AppInstance as App
import qualified SreBox.PostgresPair as Pair
import qualified SreBox.PostgresPairPrereqs as Prereqs

import ControlPlane.Front (dnsNodes, lbNode)
import qualified ControlPlane.Patroni.Etcd as Etcd
import qualified ControlPlane.Patroni.Ops as Patroni
import ControlPlane.Spec

-- | Each shape of the directive, on the machine that evaluates it.
program :: Track' Spec
program = packagesKeptTrack $ Track $ \spec -> case spec of
    ControlPlane plan -> planOp program plan
    AppTarget setup -> App.systemdAppInstance reportPrint App.defaultFilePaths setup
    LbTarget setup -> lbTargetOp setup
    PatroniControlPlane plan -> Patroni.patroniPlanOp program plan
    PatroniMemberTarget setup -> Patroni.memberTargetOp setup
    PatroniBouncerTarget setup -> Patroni.bouncerTargetOp setup
    PatroniHaproxyTarget setup -> Patroni.haproxyTargetOp setup
    PatroniEtcdTarget setup -> Etcd.etcdTargetOp setup

{- | The deployment. The first argument is the program the machines run
(this binary's 'program'), given so that a test can fold the graph.
-}
planOp :: Track' Spec -> Plan -> Op
planOp self plan =
    op "control-plane" (deps ([pairNode] <> apps <> lbs <> dns)) $ \actions ->
        actions
            { ref = mkRef "control-plane" plan.plan_name
            , help = "the deployment " <> plan.plan_name
            , notes =
                [ "pair " <> plan.plan_pair.pair_name
                , Text.pack (show (length plan.plan_instances)) <> " application instances"
                , Text.pack (show (length plan.plan_lbs)) <> " load balancers"
                , maybe "no DNS zone" (\d -> "DNS zone " <> d.pd_zone <> " in " <> d.pd_project) plan.plan_dns
                ]
            }
  where
    pairNode = Prereqs.pairWithPrereqs reportPrint plan.plan_pair plan.plan_prereqs

    apps =
        [ App.appInstanceOnPair
            reportPrint
            Ssh.preExistingRemoteMachine
            self
            plan.plan_self
            AppTarget
            (App.uploadBinary reportPrint planned.pi_binary)
            [pairNode]
            plan.plan_pair
            planned.pi_instance
        | planned <- plan.plan_instances
        ]

    lbs = map (lbNode self plan.plan_name plan.plan_self) plan.plan_lbs

    dns = dnsNodes plan.plan_dns lbs

-- | One load-balancer box: nginx, its vhost files, a restart when they change.
lbTargetOp :: LbSetup -> Op
lbTargetOp setup =
    Systemd.restartServiceWatching
        reportPrint
        Debian.systemctl
        (Track (const files))
        (Systemd.WatchedUnit Systemd.System "nginx.service" (vhostPaths setup))
  where
    files = Nginx.configFiles (toNginx setup) `inject` justInstall Debian.nginx
