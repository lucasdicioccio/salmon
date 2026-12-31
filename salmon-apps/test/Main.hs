module Main (main) where

import Test.Tasty (defaultMain, testGroup)

import qualified Test.ClickHouseToySpec as ClickHouseToySpec
import qualified Test.CloudrunRunSpec as CloudrunRunSpec
import qualified Test.CloudrunSpec as CloudrunSpec
import qualified Test.GpuTrainSpec as GpuTrainSpec
import qualified Test.ControlPlanePatroniAlertsSpec as ControlPlanePatroniAlertsSpec
import qualified Test.ControlPlanePatroniMonitoringSpec as ControlPlanePatroniMonitoringSpec
import qualified Test.ControlPlanePatroniEtcdSpec as ControlPlanePatroniEtcdSpec
import qualified Test.ControlPlanePatroniSpec as ControlPlanePatroniSpec
import qualified Test.ControlPlaneSpec as ControlPlaneSpec
import qualified Test.ControlPlaneTerraformSpec as ControlPlaneTerraformSpec
import qualified Test.DatabaseWorkerSpec as DatabaseWorkerSpec
import qualified Test.DevHostSpec as DevHostSpec
import qualified Test.SmallMachineNetworkSpec as SmallMachineNetworkSpec
import qualified Test.ThrowawayVmsAppSpec as ThrowawayVmsAppSpec
import qualified Test.Arm64BuildSpec as Arm64BuildSpec
import qualified Test.GuestFixturesSpec as GuestFixturesSpec
import qualified Test.MinimalImageAppSpec as MinimalImageAppSpec
import qualified Test.InitializerSpec as InitializerSpec
import qualified Test.FollowRemoteSpec as FollowRemoteSpec
import qualified Test.RecipesRemoteSpec as RecipesRemoteSpec
import qualified Test.FleetSpec as FleetSpec
import qualified Test.GcpLiveSpec as GcpLiveSpec
import qualified Test.GcpToySpec as GcpToySpec
import qualified Test.MailSendingLabSpec as MailSendingLabSpec
import qualified Test.MailServerLabSpec as MailServerLabSpec
import qualified Test.MailStackLabSpec as MailStackLabSpec
import qualified Test.MigratorSpec as MigratorSpec
import Test.NamedRuns (withNamedRuns)
import qualified Test.PgBackupSpec as PgBackupSpec
import qualified Test.QemuPgHaToySpec as QemuPgHaToySpec
import qualified Test.ReportHairpinSpec as ReportHairpinSpec
import qualified Test.ReportInboundSpec as ReportInboundSpec
import qualified Test.ReportSpec as ReportSpec

main :: IO ()
main =
    (defaultMain =<<) . withNamedRuns $
        testGroup
            "salmon-apps"
            [ ClickHouseToySpec.tests
            , CloudrunRunSpec.tests
            , CloudrunSpec.tests
            , GpuTrainSpec.tests
            , ControlPlaneSpec.tests
            , ControlPlanePatroniSpec.tests
            , ControlPlanePatroniMonitoringSpec.tests
            , ControlPlanePatroniAlertsSpec.tests
            , ControlPlanePatroniEtcdSpec.tests
            , ControlPlaneTerraformSpec.tests
            , DatabaseWorkerSpec.tests
            , DevHostSpec.tests
            , ThrowawayVmsAppSpec.tests
            , Arm64BuildSpec.tests
            , GuestFixturesSpec.tests
            , MinimalImageAppSpec.tests
            , InitializerSpec.tests
            , SmallMachineNetworkSpec.tests
            , FollowRemoteSpec.tests
            , RecipesRemoteSpec.tests
            , FleetSpec.tests
            , GcpLiveSpec.tests
            , GcpToySpec.tests
            , MailSendingLabSpec.tests
            , MailServerLabSpec.tests
            , MailStackLabSpec.tests
            , MigratorSpec.tests
            , PgBackupSpec.tests
            , QemuPgHaToySpec.tests
            , ReportHairpinSpec.tests
            , ReportInboundSpec.tests
            , ReportSpec.tests
            ]
