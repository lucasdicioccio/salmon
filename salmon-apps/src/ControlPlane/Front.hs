{- | The front of a deployment, the same whatever its database tier: the
load-balancer boxes and the DNS fan-out ("ControlPlane.Ops",
"ControlPlane.Patroni.Ops").
-}
module ControlPlane.Front (
    lbNode,
    dnsNodes,
) where

import Control.Exception (throwIO)
import Data.Text (Text)
import qualified Data.Text as Text

import qualified Salmon.Builtin.CommandLine as CLI
import Salmon.Builtin.Extension
import qualified Salmon.Builtin.Nodes.Gcp.CloudDns as CloudDns
import qualified Salmon.Builtin.Nodes.Gcp.Core as Core
import qualified Salmon.Builtin.Nodes.Self as Self
import qualified Salmon.Builtin.Nodes.Ssh as Ssh
import Salmon.Op.OpGraph (inject)
import Salmon.Op.Ref (mkRef)
import Salmon.Op.Track (trackedGraph)
import Salmon.Reporter (reportPrint)

import qualified SreBox.DnsFanout as Fanout

import ControlPlane.Spec

{- | One load-balancer box, configured by this program called on it with an
'LbTarget'. Shared by both database tiers.
-}
lbNode :: Track' Spec -> Text -> Self.SelfPath -> PlannedLb -> Op
lbNode self planName selfPath lb =
    op "control-plane-lb" (deps [trackedGraph call]) $ \actions ->
        actions
            { ref = mkRef "control-plane-lb" (planName, lb.plb_label)
            , help = Text.unwords ["load balancer", lb.plb_label, "on", lb.plb_ssh_user <> "@" <> lb.plb_ssh_host]
            , notes = ["serves " <> v.vh_server_name <> " to " <> Text.pack (show (length v.vh_upstreams)) <> " upstreams" | v <- lb.plb_setup.lbs_vhosts]
            }
  where
    call =
        Self.uploadAndCallSelfAsSudo
            reportPrint
            reportPrint
            "tmp"
            (Self.Remote lb.plb_ssh_user lb.plb_ssh_host)
            selfPath
            Ssh.preExistingRemoteMachine
            self
            CLI.Up
            (LbTarget lb.plb_setup)

{- | With a zone, each application's fan-out record set, after every box (the
given nodes), so that a name is not published before what it points at was
configured. Shared by both database tiers.
-}
dnsNodes :: Maybe PlannedDns -> [Op] -> [Op]
dnsNodes plannedDns lbs = case plannedDns of
    Nothing -> []
    Just d ->
        [ foldl inject (recordSetOf d f) lbs
        | f <- d.pd_fanouts
        ]
  where
    recordSetOf :: PlannedDns -> Fanout.Fanout -> Op
    recordSetOf d f =
        case Fanout.cloudDnsRecordSet (CloudDns.ManagedZone d.pd_zone (Core.Project d.pd_project) d.pd_zone_dns_name "") d.pd_ttl f of
            Right rs -> CloudDns.recordSet reportPrint Core.gcloud rs
            Left problems ->
                -- 'ControlPlane.Gen.gen' refuses these; a directive written by hand may not
                op "control-plane-dns" nodeps $ \actions ->
                    actions
                        { ref = mkRef "control-plane-dns" (Fanout.fanoutName f)
                        , help = "the fan-out of " <> Fanout.fanoutName f <> " (refused)"
                        , notes = problems
                        , up = throwIO (userError (Text.unpack (Text.intercalate "; " problems)))
                        }

