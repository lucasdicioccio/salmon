module Main (main) where

import qualified Test.AccountOrderingSpec as AccountOrderingSpec
import qualified Test.AptRepositorySpec as AptRepositorySpec
import qualified Test.AgentsExeSpec as AgentsExeSpec
import qualified Test.AmendNodeSpec as AmendNodeSpec
import qualified Test.BuiltinCardsSpec as BuiltinCardsSpec
import qualified Test.CardTemplateSpec as CardTemplateSpec
import qualified Test.CheckSpec as CheckSpec
import qualified Test.HttpServerFlagSpec as HttpServerFlagSpec
import qualified Test.ClientModelSpec as ClientModelSpec
import qualified Test.ClientModelStepSpec as ClientModelStepSpec
import qualified Test.ConcurrentSpec as ConcurrentSpec
import qualified Test.ContainedSpec as ContainedSpec
import qualified Test.AsyncInterruptSpec as AsyncInterruptSpec
import qualified Test.BinaryOutputSpec as BinaryOutputSpec
import qualified Test.ConsoleEncodingSpec as ConsoleEncodingSpec
import qualified Test.BinarySpec as BinarySpec
import qualified Test.InvokerSpec as InvokerSpec
import qualified Test.InvokerBuildToolsSpec as InvokerBuildToolsSpec
import qualified Test.LlmServerSpec as LlmServerSpec
import qualified Test.DatabaseServiceSpec as DatabaseServiceSpec
import qualified Test.OpenBaoSpec as OpenBaoSpec
import qualified Test.OwnedOutputSpec as OwnedOutputSpec
import qualified Test.InvokerEnvSpec as InvokerEnvSpec
import qualified Test.InvokerCwdSpec as InvokerCwdSpec
import qualified Test.RunAsSpec as RunAsSpec
import qualified Test.SalmonInitProtocolSpec as SalmonInitProtocolSpec
import qualified Test.SalmonInitServiceSpec as SalmonInitServiceSpec
import qualified Test.SalmonInitFromSystemdSpec as SalmonInitFromSystemdSpec
import qualified Test.DaemonSpec as DaemonSpec
import qualified Test.DetachedSpec as DetachedSpec
import qualified Test.DirectiveStdinSpec as DirectiveStdinSpec
import qualified Test.DagPerNodeSpec as DagPerNodeSpec
import qualified Test.DagStuckSpec as DagStuckSpec
import qualified Test.EdgeListSpec as EdgeListSpec
import qualified Test.DagSpec as DagSpec
import qualified Test.GraphFixtureSpec as GraphFixtureSpec
import qualified Test.GraphScaleSpec as GraphScaleSpec
import qualified Test.ListedPathsSpec as ListedPathsSpec
import qualified Test.DebianPackageSpec as DebianPackageSpec
import qualified Test.PackagesKeptLintSpec as PackagesKeptLintSpec
import qualified Test.ClipCppSpec as ClipCppSpec
import qualified Test.LlamaServerSpec as LlamaServerSpec
import qualified Test.KitchenSinkRefreshSpec as KitchenSinkRefreshSpec
import qualified Test.ServeApiSpec as ServeApiSpec
import qualified Test.TerraformStateSpec as TerraformStateSpec
import qualified Test.PgTextSearchSpec as PgTextSearchSpec
import qualified Test.PgVectorSpec as PgVectorSpec
import qualified Test.PgVectorDemoSpec as PgVectorDemoSpec
import qualified Test.PlakarSpec as PlakarSpec
import qualified Test.WireGuardMeshSpec as WireGuardMeshSpec
import qualified Test.DnsFanoutSpec as DnsFanoutSpec
import qualified Test.MailSendingSpec as MailSendingSpec
import qualified Test.MailServerSpec as MailServerSpec
import qualified Test.MailStackSpec as MailStackSpec
import qualified Test.MicroDNSZoneSpec as MicroDNSZoneSpec
import qualified Test.ThrowawayVmsSpec as ThrowawayVmsSpec
import qualified Test.WireGuardMeshVmsSpec as WireGuardMeshVmsSpec
import qualified Test.NetfilterVmsSpec as NetfilterVmsSpec
import qualified Test.WireGuardServerSpec as WireGuardServerSpec
import qualified Test.WireGuardSpec as WireGuardSpec
import qualified Test.NetbirdSpec as NetbirdSpec
import qualified Test.PortMappingSpec as PortMappingSpec
import qualified Test.RsyncSpec as RsyncSpec
import qualified Test.DebootstrapSpec as DebootstrapSpec
import qualified Test.DeferredSpec as DeferredSpec
import qualified Test.Arm64BuildSpec as Arm64BuildSpec
import qualified Test.Arm64EmulationVmSpec as Arm64EmulationVmSpec
import qualified Test.BootstrapSpec as BootstrapSpec
import qualified Test.FollowServiceSpec as FollowServiceSpec
import qualified Test.RecipesSpec as RecipesSpec
import qualified Test.SelfUploadSpec as SelfUploadSpec
import qualified Test.DownTreeSpec as DownTreeSpec
import qualified Test.FilesystemSpec as FilesystemSpec
import qualified Test.FollowCacheSpec as FollowCacheSpec
import qualified Test.FollowRegistrySpec as FollowRegistrySpec
import qualified Test.FollowSchedulerSpec as FollowSchedulerSpec
import qualified Test.FollowSignatureSpec as FollowSignatureSpec
import qualified Test.FollowSwitchSpec as FollowSwitchSpec
import qualified Test.FollowSwitchVmSpec as FollowSwitchVmSpec
import qualified Test.FollowSpec as FollowSpec
import qualified Test.GcpObservabilitySpec as GcpObservabilitySpec
import qualified Test.GcpQuietSpec as GcpQuietSpec
import qualified Test.GpuTrainingRunSpec as GpuTrainingRunSpec
import qualified Test.BucketteGateSpec as BucketteGateSpec
import qualified Test.GcpSpec as GcpSpec
import qualified Test.SshAccessProbeSpec as SshAccessProbeSpec
import qualified Test.RemoteFileSpec as RemoteFileSpec
import qualified Test.ScalewaySpec as ScalewaySpec
import qualified Test.SecretDeliverySpec as SecretDeliverySpec
import qualified Test.JWTSigningSpec as JWTSigningSpec
import qualified Test.LedgerSpec as LedgerSpec
import qualified Test.PodmanCommandSpec as PodmanCommandSpec
import qualified Test.MigratorTemplateSpec as MigratorTemplateSpec
import qualified Test.PgBackRestSpec as PgBackRestSpec
import qualified Test.PgBackupSpec as PgBackupSpec
import qualified Test.PodmanSpec as PodmanSpec
import qualified Test.PostgresBackupRunSpec as PostgresBackupRunSpec
import qualified Test.PostgresBackupSpec as PostgresBackupSpec
import qualified Test.PostgresInitSpec as PostgresInitSpec
import qualified Test.PostgresReplicationSpec as PostgresReplicationSpec
import qualified Test.PostgresClusterSpec as PostgresClusterSpec
import qualified Test.ClickHouseSpec as ClickHouseSpec
import qualified Test.ClickHouseClusterSpec as ClickHouseClusterSpec
import qualified Test.ClickHouseBackupSpec as ClickHouseBackupSpec
import qualified Test.PeerDBSpec as PeerDBSpec
import qualified Test.PgBouncerSpec as PgBouncerSpec
import qualified Test.PgBouncerExporterSpec as PgBouncerExporterSpec
import qualified Test.PgBouncerSandboxSpec as PgBouncerSandboxSpec
import qualified Test.PgBouncerScramSpec as PgBouncerScramSpec
import qualified Test.ClickHouseMigrationsSpec as ClickHouseMigrationsSpec
import qualified Test.HaproxySpec as HaproxySpec
import qualified Test.MonitoringSpec as MonitoringSpec
import qualified Test.MonitoringTlsSpec as MonitoringTlsSpec
import qualified Test.MonitoringSystemdSpec as MonitoringSystemdSpec
import qualified Test.NginxEdgeSpec as NginxEdgeSpec
import qualified Test.NtfyServerSpec as NtfyServerSpec
import qualified Test.EtcdSpec as EtcdSpec
import qualified Test.PatroniSpec as PatroniSpec
import qualified Test.PatroniClusterConfigSpec as PatroniClusterConfigSpec
import qualified Test.SingleMemberJobsSpec as SingleMemberJobsSpec
import qualified Test.PatroniPreferredLeaderSpec as PatroniPreferredLeaderSpec
import qualified Test.PatroniRollingMaintenanceSpec as PatroniRollingMaintenanceSpec
import qualified Test.PatroniArchiveVmsSpec as PatroniArchiveVmsSpec
import qualified Test.PatroniFailoverSpec as PatroniFailoverSpec
import qualified Test.PatroniQuorumSpec as PatroniQuorumSpec
import qualified Test.PatroniHaproxyPartitionSpec as PatroniHaproxyPartitionSpec
import qualified Test.PatroniPartitionSpec as PatroniPartitionSpec
import qualified Test.PatroniJoinSpec as PatroniJoinSpec
import qualified Test.PatroniHarnessSpec as PatroniHarnessSpec
import qualified Test.PatroniControlPlaneVmsSpec as PatroniControlPlaneVmsSpec
import qualified Test.PgPairDemoSpec as PgPairDemoSpec
import qualified Test.PgPairUnplannedFailoverSpec as PgPairUnplannedFailoverSpec
import qualified Test.PostgresPairSpec as PostgresPairSpec
import qualified Test.AppInstanceSpec as AppInstanceSpec
import qualified Test.PostgresPairPrereqsSpec as PostgresPairPrereqsSpec
import qualified Test.PostgresSwitchoverSpec as PostgresSwitchoverSpec
import qualified Test.PostgresTemplateSpec as PostgresTemplateSpec
import qualified Test.PostgresMultiHostSpec as PostgresMultiHostSpec
import qualified Test.PostgresRemoteSpec as PostgresRemoteSpec
import qualified Test.PostgresTemplateRemoteSpec as PostgresTemplateRemoteSpec
import qualified Test.PostgresUserSpec as PostgresUserSpec
import qualified Test.PostgresAdminInvokerSpec as PostgresAdminInvokerSpec
import qualified Test.PostgresQueryInvokerSpec as PostgresQueryInvokerSpec
import qualified Test.PostgresTlsSpec as PostgresTlsSpec
import qualified Test.PostgrestCloudRunSpec as PostgrestCloudRunSpec
import qualified Test.InitBootVmSpec as InitBootVmSpec
import qualified Test.InitReattachVmSpec as InitReattachVmSpec
import qualified Test.MinimalImageSpec as MinimalImageSpec
import qualified Test.MinimalImageVmSpec as MinimalImageVmSpec
import qualified Test.GeneralMachineSpec as GeneralMachineSpec
import qualified Test.GeneralMachineVmSpec as GeneralMachineVmSpec
import qualified Test.SmallMachineSpec as SmallMachineSpec
import qualified Test.SmallMachineVmSpec as SmallMachineVmSpec
import qualified Test.RoleSupervisorSpec as RoleSupervisorSpec
import qualified Test.OrderedShutdownSpec as OrderedShutdownSpec
import qualified Test.ServeLatchSpec as ServeLatchSpec
import qualified Test.FullDownShutdownSpec as FullDownShutdownSpec
import qualified Test.InterruptedUpVmSpec as InterruptedUpVmSpec
import qualified Test.DebianPackageVmSpec as DebianPackageVmSpec
import qualified Test.CronTaskVmSpec as CronTaskVmSpec
import qualified Test.CronTaskNameSpec as CronTaskNameSpec
import qualified Test.CronTaskPercentSpec as CronTaskPercentSpec
import qualified Test.HardResetVmSpec as HardResetVmSpec
import qualified Test.InitCppSpec as InitCppSpec
import qualified Test.InitCppVmSpec as InitCppVmSpec
import qualified Test.DatabaseMachineSpec as DatabaseMachineSpec
import qualified Test.DatabaseMachineVmSpec as DatabaseMachineVmSpec
import qualified Test.FleetMachineSpec as FleetMachineSpec
import qualified Test.FleetMachineVmSpec as FleetMachineVmSpec
import qualified Test.InitImageSpec as InitImageSpec
import qualified Test.QemuResolveKernelSpec as QemuResolveKernelSpec
import qualified Test.RootlessTreeSpec as RootlessTreeSpec
import qualified Test.PostgresVmRootfsSpec as PostgresVmRootfsSpec
import qualified Test.TreeLockSpec as TreeLockSpec
import qualified Test.QemuShutdownSpec as QemuShutdownSpec
import qualified Test.QemuSmokeSpec as QemuSmokeSpec
import qualified Test.CertClockVmSpec as CertClockVmSpec
import qualified Test.PlanDownSpec as PlanDownSpec
import qualified Test.PlanOnlySpec as PlanOnlySpec
import qualified Test.QuerySpec as QuerySpec
import qualified Test.ReadinessSpec as ReadinessSpec
import qualified Test.RemoteOutputSpec as RemoteOutputSpec
import qualified Test.ReportJsonSpec as ReportJsonSpec
import qualified Test.RewriteSpec as RewriteSpec
import qualified Test.PassPhaseSpec as PassPhaseSpec
import qualified Test.GatherSpec as GatherSpec
import qualified Test.ServeEventsSpec as ServeEventsSpec
import qualified Test.ServeHttpSpec as ServeHttpSpec
import qualified Test.ServeJsonLogSpec as ServeJsonLogSpec
import qualified Test.ServeJournalSpec as ServeJournalSpec
import qualified Test.ServeModelSpec as ServeModelSpec
import qualified Test.ServeSocketSpec as ServeSocketSpec
import qualified Test.ServeSpec as ServeSpec
import qualified Test.ServeTlsSpec as ServeTlsSpec
import qualified Test.ServeCertificateSpec as ServeCertificateSpec
import qualified Test.StatusSinkSpec as StatusSinkSpec
import qualified Test.QuadletSpec as QuadletSpec
import qualified Test.QuadletUserSpec as QuadletUserSpec
import qualified Test.TunnelSidecarSpec as TunnelSidecarSpec
import qualified Test.QuestionSpec as QuestionSpec
import qualified Test.ExperimentsEdgeSpec as ExperimentsEdgeSpec
import qualified Test.ExperimentsSpec as ExperimentsSpec
import qualified Test.SsoFrontSpec as SsoFrontSpec
import qualified Test.BucketteNotifierSpec as BucketteNotifierSpec
import qualified Test.SharedDirSpec as SharedDirSpec
import qualified Test.SystemdJobSpec as SystemdJobSpec
import qualified Test.SystemdSpec as SystemdSpec
import qualified Test.SystemdHardeningSpec as SystemdHardeningSpec
import qualified Test.UiTailTemplateSpec as UiTailTemplateSpec
import qualified Test.UpDownTextSpec as UpDownTextSpec
import qualified Test.UpTreeSpec as UpTreeSpec
import qualified Test.UpkeepRetentionSpec as UpkeepRetentionSpec
import qualified Test.ExclusiveSpec as ExclusiveSpec
import qualified Test.UpkeepSpec as UpkeepSpec
import qualified Test.WindowSpec as WindowSpec
import qualified Test.InjectChainSpec as InjectChainSpec
import qualified Test.WrapperOrderingSpec as WrapperOrderingSpec
import qualified Test.AppArmorSpec as AppArmorSpec
import qualified Test.BwrapSpec as BwrapSpec
import qualified Test.SysctlSpec as SysctlSpec
import qualified Test.NetInterfaceSpec as NetInterfaceSpec
import qualified Test.NetNamespaceSpec as NetNamespaceSpec
import qualified Test.RoutesSpec as RoutesSpec
import qualified Test.NetSiteSpec as NetSiteSpec
import qualified Test.PinnedEgressSpec as PinnedEgressSpec

import Test.HeavyLease (LeaseConfig, leaseConfigFromEnv, withHeavyLease)
import qualified Test.HeavyLeaseSpec as HeavyLeaseSpec
import Test.NamedRuns (withNamedRuns)
import Test.Tasty (DependencyType (..), TestTree, Timeout (..), adjustOption, defaultMain, inOrderTestGroup, mkTimeout, sequentialTestGroup, testGroup)

{- | The cheap tiers run concurrently, as tasty does by default; the tiers
that reach for a machine-wide resource do not.

Layer 2 and Layer 3 contend in ways that have nothing to do with what they
assert. Every VM-based spec asks the harness for the same bridge address, so
two of them at once fight over one tap and one IP; the podman specs mutate
@PATH@ process-globally to shim binaries, which is not a thing two threads
can do at once. Before this, three qemu specs in one suite failed together
and individually passed — which reads exactly like a real bug and is not
one.

An ordered group rather than @localOption (NumThreads 1)@: tasty reads
'NumThreads' once, for the whole run, so setting it on a subtree left these
running alongside one another all the same.

'inOrderTestGroup' (one after the other, filtered like any group), not
'sequentialTestGroup' (each a dependency of the next): under the latter a
@-p@ on a late spec ran every spec before it, every Layer 2 case and every
earlier VM spec, which put a late VM spec out of reach of a run's time
budget (owner's answer on PR #440). Each spec therefore starts from
whatever the trees hold, never from what an earlier spec left: the
Postgres and Patroni specs normalize their guests on the way in
("Test.PostgresVms", "Test.PatroniVms"), the own-tree specs clear what an
earlier run left, and none reads a file another spec wrote. The Layer 2 and
user-scope subgroups keep 'sequentialTestGroup' among themselves, as before.
-}
heavy :: [TestTree] -> TestTree
heavy = inOrderTestGroup "containers and VMs (serialized)"

{- | The qemu (Layer 3) specs, one ordered subgroup of 'heavy' (see there for
why ordered, not dependent). With a lease configured (@BUCKETTE_HEAVY_BUCKET@,
see "Test.HeavyLease") the subgroup is guarded by a slot on that bucket, so
a heavy run of another project on the same machine waits for this one, and
this one for it. Two runs of this suite that boot one tree take turns on it
("Test.Harness".'withVmTrees').
-}
qemuTier :: Maybe LeaseConfig -> [TestTree] -> TestTree
qemuTier Nothing ts = inOrderTestGroup "qemu VMs" ts
qemuTier lease ts =
    withHeavyLease lease "qemu" (inOrderTestGroup "qemu VMs (heavy-ops lease)" ts)

{- | Every test outside 'heavy' fails, by name, if it has not finished
within twenty minutes, unless @--timeout@ (or @TASTY_TIMEOUT@) was given, which
then wins. The slowest of these takes under a minute on a loaded machine
(the podman ClickHouse cases), and the whole non-heavy run about five.

This is a mitigation, not a fix: one run in three of the non-heavy suite
once hung for more than two hours after "Test.ServeEventsSpec", and with
@--hide-successes@ nothing said which test it was. Bounded, the next such
hang is a failure that names its test (tasty's timeout is an asynchronous
exception, so a test stuck where those are masked would still hang). The
heavy tiers are left alone: an image build or a VM boot has no bound that
is both safe and useful.
-}
bounded :: TestTree -> TestTree
bounded = adjustOption $ \t -> case t of
    NoTimeout -> mkTimeout (20 * 60 * 1000000)
    given -> given

main :: IO ()
main = JWTSigningSpec.unlessSigningChild . AccountOrderingSpec.unlessAccountChild . FilesystemSpec.unlessScratchChild $ do
    lease <- leaseConfigFromEnv
    (defaultMain =<<) . withNamedRuns $
        testGroup
            "salmon-ops-recipes"
            $ [ heavy
                [ -- the user's own systemd manager and podman. First in 'heavy', and
                  -- the plain systemd specs first in it, so a -p on
                  -- SystemdSpec.userTests pulls in nothing (no podman, no
                  -- container), and a full run reaches them before any container spec
                  sequentialTestGroup
                    "user scope"
                    AllFinish
                    [ SystemdSpec.userTests
                    , -- feature 1bec4981: the other restart paths past the start limit
                      SystemdSpec.startLimitPathTests
                    , QuadletUserSpec.tests
                    , SystemdJobSpec.userTests
                    , QuadletUserSpec.startLimitTests
                    , BucketteNotifierSpec.userTests
                    , BwrapSpec.userTests
                    , FollowServiceSpec.userTests
                    , OpenBaoSpec.serverTests
                    , NtfyServerSpec.serverTests
                    ]
                , sequentialTestGroup "containers (Layer 2)" AllFinish
                  [ -- first, so a -p on it pulls in nothing before it: one
                    -- cached postgres:16-alpine, a few seconds; shims sudo on PATH
                    PeerDBSpec.logicalSandboxTests
                  , -- second, so a -p on it pulls in only the light one above; a
                    -- container of its own, no PATH shim
                    PgBouncerSandboxSpec.tests
                  , -- a container of its own, no PATH shim: exporters over TLS, Prometheus scraping them
                    MonitoringTlsSpec.tests
                  , -- a container of its own, no PATH shim: pg_dump failing halfway, under a minute
                    PostgresBackupRunSpec.sandboxTests
                  , -- a container of its own, systemd as PID 1, no PATH shim: under a minute once the image is cached
                    MonitoringSystemdSpec.tests
                  , -- a container of its own, restarted, and a second beside it; no PATH shim: a few seconds
                    FilesystemSpec.sandboxTests
                  , -- an Alpine container and an nft shim on PATH: about ten seconds
                    NetfilterVmsSpec.sandboxTests
                  , -- two containers of its own, no PATH shim, real packages: about two minutes
                    AccountOrderingSpec.sandboxTests
                  , PgBouncerScramSpec.tests
                  , DebootstrapSpec.tests
                  , -- these two shim PATH, which is process-global
                    PostgresInitSpec.tests
                  , PostgresTemplateSpec.sandboxTests
                  , PostgresUserSpec.sandboxTests
                  , PostgresRemoteSpec.sandboxTests
                  , -- one postgres:16-alpine, no PATH shim: about three minutes
                    DatabaseServiceSpec.sandboxTests
                  , PostgresTemplateRemoteSpec.sandboxTests
                  , PostgresMultiHostSpec.sandboxTests
                  , MigratorTemplateSpec.tests
                  , PgBackRestSpec.sandboxTests
                  , PatroniClusterConfigSpec.sandboxTests
                  , PatroniFailoverSpec.sandboxTests
                  , -- shims ssh on PATH (unknown logins go to the real one)
                    PgPairUnplannedFailoverSpec.sandboxTests
                  , -- the same lab, and the same shim
                    PostgresReplicationSpec.sandboxTests
                  , PatroniQuorumSpec.sandboxTests
                  , PatroniPartitionSpec.sandboxTests
                  , PatroniHaproxyPartitionSpec.sandboxTests
                  , PatroniJoinSpec.sandboxTests
                  , PgTextSearchSpec.sandboxTests
                  , PgVectorDemoSpec.sandboxTests
                  , PeerDBSpec.sandboxTests
                  ]
                , -- the rest of the VM specs: they share one bridge and a
                  -- handful of fixed addresses, so two at once is two guests
                  -- claiming one address.
                  qemuTier
                        lease
                        [ QemuSmokeSpec.tests
                        , CertClockVmSpec.vmTests
                        , InterruptedUpVmSpec.vmTests
                        , DebianPackageVmSpec.vmTests
                        , CronTaskVmSpec.vmTests
                        , Arm64EmulationVmSpec.vmTests
                        , HardResetVmSpec.vmTests
                        , PostgresReplicationSpec.vmTests
                        , PostgresSwitchoverSpec.tests
                        , PgBackupSpec.tests
                        , PgPairDemoSpec.tests
                        , PatroniHarnessSpec.tests
                        , PatroniArchiveVmsSpec.vmTests
                        , PatroniFailoverSpec.vmTests
                        , PatroniQuorumSpec.vmTests
                        , PatroniPartitionSpec.vmTests
                        , PatroniJoinSpec.vmTests
                        , PatroniControlPlaneVmsSpec.vmTests
                        , WireGuardMeshVmsSpec.vmTests
                        , NetfilterVmsSpec.vmTests
                        , MinimalImageVmSpec.tests
                        , SmallMachineVmSpec.tests
                        , InitCppVmSpec.tests
                        , GeneralMachineVmSpec.tests
                        , DatabaseMachineVmSpec.tests
                        , FleetMachineVmSpec.tests
                        ]
                ]
              ]
                <> fmap bounded
            [ HeavyLeaseSpec.tests
            , CheckSpec.tests
            , AmendNodeSpec.tests
            , CardTemplateSpec.tests
            , TerraformStateSpec.tests
            , BuiltinCardsSpec.tests
            , HttpServerFlagSpec.tests
            , ClientModelSpec.tests
            , ClientModelStepSpec.tests
            , ConcurrentSpec.tests
            , ContainedSpec.tests
            , AsyncInterruptSpec.tests
            , BinarySpec.tests
            , RunAsSpec.tests
            , SalmonInitProtocolSpec.tests
            , SalmonInitServiceSpec.tests
            , SalmonInitFromSystemdSpec.tests
            , InvokerSpec.tests
            , InvokerBuildToolsSpec.tests
            , OwnedOutputSpec.tests
            , InvokerEnvSpec.tests
            , InvokerCwdSpec.tests
            , DaemonSpec.tests
            , DetachedSpec.tests
            , DirectiveStdinSpec.tests
            , AgentsExeSpec.tests
            , LlmServerSpec.tests
            , NtfyServerSpec.tests
            , DatabaseServiceSpec.tests
            , OpenBaoSpec.tests
            , BinaryOutputSpec.tests
            , ConsoleEncodingSpec.tests
            , RemoteOutputSpec.tests
            , DagSpec.tests
            , DagPerNodeSpec.tests
            , DagStuckSpec.tests
            , EdgeListSpec.tests
            , GraphFixtureSpec.tests
            , GraphScaleSpec.tests
            , ListedPathsSpec.tests
            , AptRepositorySpec.tests
            , DebianPackageSpec.tests
            , PackagesKeptLintSpec.tests
            , ClipCppSpec.tests
            , LlamaServerSpec.tests
            , KitchenSinkRefreshSpec.tests
            , ServeApiSpec.tests
            , UiTailTemplateSpec.tests
            , PgVectorSpec.tests
            , PgVectorDemoSpec.tests
            , PgTextSearchSpec.tests
            , PlakarSpec.tests
            , WireGuardSpec.tests
            , WireGuardServerSpec.tests
            , WireGuardMeshSpec.tests
            , DnsFanoutSpec.tests
            , MicroDNSZoneSpec.tests
            , MailSendingSpec.tests
            , MailServerSpec.tests
            , MailStackSpec.tests
            , ThrowawayVmsSpec.tests
            , WireGuardMeshVmsSpec.tests
            , NetfilterVmsSpec.tests
            , NetbirdSpec.tests
            , PortMappingSpec.tests
            , RsyncSpec.tests
            , DeferredSpec.tests
            , SelfUploadSpec.tests
            , BootstrapSpec.tests
            , FollowServiceSpec.tests
            , RecipesSpec.tests
            , Arm64BuildSpec.tests
            , DownTreeSpec.tests
            , FilesystemSpec.tests
            , FollowCacheSpec.tests
            , FollowRegistrySpec.tests
            , FollowSchedulerSpec.tests
            , FollowSignatureSpec.tests
            , FollowSwitchSpec.tests
            , FollowSpec.tests
            , GcpObservabilitySpec.tests
            , GcpQuietSpec.tests
            , GpuTrainingRunSpec.tests
            , BucketteGateSpec.tests
            , GcpSpec.tests
            , SshAccessProbeSpec.tests
            , RemoteFileSpec.tests
            , ScalewaySpec.tests
            , SecretDeliverySpec.tests
            , JWTSigningSpec.tests
            , LedgerSpec.tests
            , PodmanCommandSpec.tests
            , PodmanSpec.tests
            , PostgresBackupSpec.tests
            , PostgresBackupRunSpec.tests
            , PostgresClusterSpec.tests
            , ClickHouseSpec.tests
            , ClickHouseClusterSpec.tests
            , ClickHouseBackupSpec.tests
            , PeerDBSpec.tests
            , PgBouncerSpec.tests
            , PgBouncerExporterSpec.tests
            , ClickHouseMigrationsSpec.tests
            , HaproxySpec.tests
            , MonitoringSpec.tests
            , NginxEdgeSpec.tests
            , EtcdSpec.tests
            , PatroniSpec.tests
            , PatroniClusterConfigSpec.tests
            , SingleMemberJobsSpec.tests
            , PatroniPreferredLeaderSpec.tests
            , PatroniRollingMaintenanceSpec.tests
            , PatroniArchiveVmsSpec.tests
            , PatroniControlPlaneVmsSpec.tests
            , PatroniFailoverSpec.tests
            , PgPairUnplannedFailoverSpec.tests
            , PatroniQuorumSpec.tests
            , PatroniPartitionSpec.tests
            , PatroniHaproxyPartitionSpec.tests
            , PatroniJoinSpec.tests
            , PgBackRestSpec.tests
            , PostgresPairSpec.tests
            , PostgresReplicationSpec.tests
            , PostgresPairPrereqsSpec.tests
            , AppInstanceSpec.tests
            , PostgresTemplateSpec.tests
            , PostgresUserSpec.tests
            , PostgresAdminInvokerSpec.tests
            , AccountOrderingSpec.tests
            , PostgresQueryInvokerSpec.tests
            , PostgresRemoteSpec.tests
            , PostgresTemplateRemoteSpec.tests
            , PostgresMultiHostSpec.tests
            , PostgresTlsSpec.tests
            , PostgrestCloudRunSpec.tests
            , InitImageSpec.tests
            , CertClockVmSpec.tests
            , InterruptedUpVmSpec.tests
            , DebianPackageVmSpec.tests
            , CronTaskVmSpec.tests
            , CronTaskNameSpec.tests
            , CronTaskPercentSpec.tests
            , HardResetVmSpec.tests
            , -- a qemu guest, but no bridge, no address and no unit: outside
              -- 'heavy', so a -p on it does not pull in every container spec
              -- before it (and it skips loudly without qemu)
              InitBootVmSpec.tests
            , -- the same, with a tree it builds itself (no root, no bridge)
              InitReattachVmSpec.tests
            , MinimalImageSpec.tests
            , SmallMachineSpec.tests
            , InitCppSpec.tests
            , GeneralMachineSpec.tests
            , DatabaseMachineSpec.tests
            , FleetMachineSpec.tests
            , FollowSwitchVmSpec.tests
            , RoleSupervisorSpec.tests
            , OrderedShutdownSpec.tests
            , ServeLatchSpec.tests
            , FullDownShutdownSpec.tests
            , QemuResolveKernelSpec.tests
            , RootlessTreeSpec.tests
            , PostgresVmRootfsSpec.tests
            , TreeLockSpec.tests
            , QemuSmokeSpec.harnessTests
            , QemuShutdownSpec.tests
            , PlanOnlySpec.tests
            , PlanDownSpec.tests
            , QuerySpec.tests
            , ReadinessSpec.tests
            , ReportJsonSpec.tests
            , RewriteSpec.tests
            , PassPhaseSpec.tests
            , GatherSpec.tests
            , ServeEventsSpec.tests
            , ServeHttpSpec.tests
            , ServeJsonLogSpec.tests
            , ServeJournalSpec.tests
            , ServeModelSpec.tests
            , ServeSocketSpec.tests
            , ServeSpec.tests
            , ServeTlsSpec.tests
            , ServeCertificateSpec.tests
            , StatusSinkSpec.tests
            , QuadletSpec.tests
            , TunnelSidecarSpec.tests
            , QuestionSpec.tests
            , ExperimentsSpec.tests
            , ExperimentsEdgeSpec.tests
            , SsoFrontSpec.tests
            , BucketteNotifierSpec.tests
            , SharedDirSpec.tests
            , SystemdJobSpec.tests
            , SystemdSpec.tests
            , SystemdHardeningSpec.tests
            , UpDownTextSpec.tests
            , UpTreeSpec.tests
            , UpkeepSpec.tests
            , ExclusiveSpec.tests
            , UpkeepRetentionSpec.tests
            , WindowSpec.tests
            , WrapperOrderingSpec.tests
            , InjectChainSpec.tests
            , AppArmorSpec.tests
            , SysctlSpec.tests
            , BwrapSpec.tests
            , NetInterfaceSpec.tests
            , NetNamespaceSpec.tests
            , RoutesSpec.tests
            , NetSiteSpec.tests
            , PinnedEgressSpec.tests
            ]
