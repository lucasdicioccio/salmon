# Revision history for salmon-ops

## Unreleased

* **A status document says why the newest document of a label was refused** (`refused`, a list of label, `sha256`, `why` and when; left out
  when there is none), and the sink writes at once when one is. Before, only `last.follow` had it, for a moment, until the same round's
  `backoff` took its place. `salmon-fleet status` shows `refused` beside `stale`, and `--json` has the reasons; a binary that was not taken
  counts as well. For who builds on the library: `StatusSink.Document` has `docRefused`, `Serve.Followed` has `followedRefused`,
  `Fleet.Row` has `rowRefused`, and `Follow.newApplied` gives a `Heard`, which `follower`, `followed` and `appliedDocuments` take.
* **`--follow-cache`: a power cut no longer brings back an older document.** The file was renamed into place without being synced, so a
  machine that lost its power seconds after a document, and whose registry was away, started from the one before.
* **A status document names a followed document only once the loop has declared it.** It was named as soon as it was fetched, for a moment
  beside the nodes of the one before, all converged: who published to a canary and read its status could go on before the canary had
  changed. For who builds on the library: `Serve.Followed` has `followedTaken`, and `DocumentTaken` is sent without a journal too.
* `--follow-switch`: once a newer document of the label names no binary and is applied, the status no longer says that the binary of the
  one before was `kept`.
* `RoleSupervisor.roleMainHooked`: a new binary's self-check (`serve-check`) runs with the role's own hooks, as `run serve` does.
* `Nodes.InitImage.elfIsStatic`, `fileIsStatic` (moved here from the tests): whether a program needs a dynamic loader, which a machine
  under `salmon-init` may not have.
* Two texts that were out of date: the card of a systemd service (`daemon-reload` and `enable` are done only when needed), and the help of
  `--follow-timeout` (it ends when the answer begins; the whole answer has two minutes and 16 MiB).
* **`Salmon.Op.Exclusive` (new): two nodes that need one thing to themselves say so by name**, `dynamics = [exclusive ["dpkg"]]`, and
  never act at the same time, in a pass of `run serve` (up and down) and while tended. Nodes that share no name still run side by side. A
  waiting node takes no place of `--max-concurrency`, and says once what it waits for and who has it. Nothing changes for a node that
  declares no name, and no builtin declares one. For who builds on the library: `Rewrite.introduce` is now for `Extension` only (it gives
  a batch the names of its members), and `Concurrent.downDagConcurrent` also asks for `dynamics`.
* **`run serve --journal FILE`: what is declared survives a restart** (`Salmon.Actions.Serve.Journal`, new). Off without the option,
  and then nothing changes. Every declaration, typed or fetched, is in the file before anything acts on it; the next start declares
  them again, finishes a teardown that was cut short, and, with `--follow`, takes down what a document lost while the loop was not
  running. A file that cannot be read stops the start, with nothing touched. `status` and `GET /status` have a `journal`. New reports:
  `journal`, `journal-replayed`, `journal-failed`, `journal-reconciled`. Refused with `--follow-switch`. For who builds on the library:
  `StartupOptions` has a third field, `startupJournal`; `Serve.Line` has `Settle`, `Serve.Report` and `Serve.ServeCommand` have new
  constructors.
* `--follow` over HTTP (`http(s)://`, `dns:` and bucket registries) reads at most 16 MiB and for at most two minutes; more is a failed
  round. `--follow-timeout` is now the time until the answer begins.
* `StatusSink.sinkMachine`, `StatusSink.MachineStatus`, `Fleet.renderPrograms` (new): a status document can say what a small machine
  runs. For who builds on the library: `StatusSink.Document` has a new field, `docMachine`, and `ServeHooks` has `hookVerifier` and
  `hookMachine`.
* **`WireGuard.server` has a `check`: `run up` no longer applies it again when the interface has the declared port and the key of the
  declared file**, for every existing declaration (it ran `wg set` at each pass). An interface re-created without its key, a changed
  port and a changed key file are noticed, and under `run serve` repaired; before, such an interface stayed without a key until the
  next `run up`. Declarations render what they did. `up` now refuses a key file that is there and holds no key: `wg` quoted a malformed
  one in its error message, and took the key away from the interface for an empty one. New: `checkServerVia`, `serverVerdict`.
* `Nodes.Readiness.ProbeUnix` (new): a connection to a Unix socket is accepted.
* `Nodes.Postfix.listeners` (new): the ports Postfix listens on, in place of port 25; a `master.cf` changed by somebody else is
  refused, and `down` puts the distribution's back.
* `Nodes.DirectMail` (new): whether a machine can give mail to receivers itself: its reverse name, its address, port 25 outwards.
* `Nodes.DnsAnswers.publishedLater` (new): `published` for records that are known only on the machine.
* `Nodes.Postfix` (new): Postfix from the distribution with settings that name their owner; a `main.cf` of anybody else, or another
  mail server, is refused. A login at a relay, from a file, in no report. `down` keeps the queue.
* `Nodes.DnsAnswers` (new): asks DNS for declared TXT and CNAME records, waits for them, and names those that are missing or differ.
* `Gcp.CloudDns.sharedRecordSet` (new): a record set where others may have data too. What nobody declared is refused and shown, never
  dropped, and `down` takes out only its own. `recordSet` is unchanged.
* **`LlamaServer`: a key file with no key in it no longer opens the server to everybody.** `llama-server` given an empty key file (or
  blank lines, or comments only) asks nobody for a key and says nothing. With `lsApiKeyFile` the server is now started through a look
  at the file, at every start: without a key it does not start, and the journal says why and names the file, not what is in it. `run
  up` refuses such a file before it touches the service, so one written by the same `run up` must be a dependency of the server. **The
  unit `salmon-llama-server-NAME.service` of a declaration with `lsApiKeyFile` changes, so the next `run up` restarts that server
  once.** Without a key file nothing changes. A server that is already running open stays so until its file has a key and `run up` has
  run. New: `serverCommand`, `keyGuard`, `firstKey`, `keyInFile`.
* **`Etcd` (without `mo_fresh_unit`) and `Nginx.Edge.setup`: a second identical `run up` no longer restarts the service.** The unit file was
  written before the files whose digest it has. Every declaration renders the same files and the upgrade restarts nothing by itself; a
  machine whose unit still has the early digest is restarted once by its next `run up`, as it would have been without the upgrade.
  `Systemd.systemdServiceWatchingAfter` (new) is the variant they use: that order, and nothing else.
* `Haproxy.setup`: `haproxy.cfg` waits for the haproxy package. Written before it, the file made the install stop at dpkg's question
  about it, on a machine without HAProxy. `Haproxy.configFilesAfter` (new).
* **`Haproxy.setup`: a second identical `run up` no longer restarts HAProxy.** The digest of `haproxy.cfg` in `haproxy.service` was
  taken before `haproxy.cfg` was written, so the next `run up` wrote the unit again and restarted HAProxy, which cuts its clients;
  and a changed member list was served one `run up` late. It is now served by the `run up` that brings it. Every declaration
  renders the same files, and the upgrade by itself restarts nothing. The next `run up` restarts HAProxy **once** on a box whose
  unit still has the early digest: one applied only once since it was set up or last changed. It would have without the upgrade.
  Needs systemd 248 or later (as `PgBouncer` does). `Haproxy.setupUnit` (new): `setup` for a given unit.
* `LlamaServer`: `curlRequest`, `splitStatus`, `serverUnit` are exported (used by `SreBox.LlmServer`, `salmon-ops-recipes`). Declarations render
  what they did. The release archive is unpacked as root's own files, not its builder's; a second `run down` succeeds.
* `Salmon.Builtin.Nodes.NetInterface` (new): an interface up, its IPv4 addresses, the default route and `resolv.conf`, set by asking
  the kernel over netlink (`Salmon.Builtin.Netlink`, new) and not with `ip`. An interface, a route or a file that somebody else
  set up is refused unless the declaration says to take it over; `down` removes only what the nodes added.
* `Patroni.patroniMember` says in its report when `pat_pg_hba` surely refuses Patroni's own replication connection (from
  `127.0.0.1`): with such a declaration a leader that was cut off **does not rejoin the cluster**, because Patroni cannot see
  that it must run `pg_rewind`. Declare `host replication all 127.0.0.1/32 scram-sha-256` to have it rejoin; `pg_rewind` drops
  the writes that only the cut-off member had. salmon adds nothing by itself: every existing declaration renders the same files
  and restarts nothing. Adding the line rewrites `patroni.yml` and has Patroni reload Postgres, without a restart.
  `Patroni.localReplicationAdmitted` and `localReplicationWarning` (new) give the verdict without a machine.
* `RoleSupervisor`: a role supervisor's console messages are written a line at a time (`consoleByLine`), not a character at a
  time, so `salmon-init`'s own lines no longer land in the middle of them.
* **`run up` and `run serve` write every unit file of a pass before they start a service, and reload systemd once for all of them**
  (`Salmon.Op.Gather`), not once or twice a service; not at all when systemd holds the unit as written. Nothing renders
  differently and no running service is restarted by the upgrade. What to expect: nothing starts until every quadlet's image
  is pulled; a file that can't be written still blocks its own service only.
* Quadlet: containers with a `containerReady` are watched at the same time (`Salmon.Op.Aside`), also in the sequential
  `run up`, so another node's `Eval` can be reported between a container's `Eval` and its `Done`.
* `Systemd.systemdService` and `Job.timerUnit`: a unit whose file changed is restarted by the next pass even when something else
  has reloaded systemd in between; it was skipped. salmon keeps a small note per such unit under `/run/salmon/outdated-units`.
* Units are enabled without having systemd reload (`Systemd.enablingUnit`), and not again when their link is there.
* `Salmon.Op.PassHint`, `Salmon.Builtin.Together` (new). Breaking for code that builds or matches these: `Dag` gained
  `dagGatherings`, `SystemCtlCall` gained `EnableOffline`, and `Job.reloadAndRequireLoaded` takes the question to ask first.
* `Rsync.receiveFileAsRootWith` (new): `receiveFileWith`, read under `sudo` at the other end. Breaking for code that matches
  `RsyncCommand`, which gained `ReceiveFileAsRoot`.
* `run serve --follow-switch DIR` (new, off by default): a signed document may name the binary that applies it, and the
  follower replaces itself with it (`Salmon.Actions.Follow.Switch`, `run serve-check`). Without the flag nothing changes.
* `RoleSupervisor`: `SIGHUP` to a supervisor that follows a registry is a `fetch`; it ended the supervisor.
* `Salmon.Builtin.Platform` (new): `Platform` and its functions, which `Nodes.Bootstrap` still exports.
* Breaking for code that matches or builds these: `Serve.Line` gained `AtRest`, `Serve.Followed` a `followedBinary`,
  `Serve.Report` a `BinaryReport`, `Follow.Report` a `Binary`, `StatusSink.Document` a `docBinary`, `Follow.Follow` a
  `followElect`, `CommandLine.RunCommand` a `RunServeCheck`, and `FollowOptions` and `ServeHooks` new fields.
* `Follow.checkingDocuments` (new) and `CommandLine.ServeHooks.hookDocument`: a binary can look at a whole document of the
  registry before any of it is declared, and refuse it. `Nothing`, the default, does what it did.
* `Postgres.primaryReplicationSetup` and `Postgres.standbyReplicationSetup` are deprecated in favour of `SreBox.PostgresPair`
  (`salmon-ops-recipes`), or Patroni for more than two machines. They render what they did, and the nodes they are made of
  are not deprecated.
* `Podman.buildImageFrom` (new): an image from the text of a Containerfile, for the account an `Invoker` names, built again only
  when the text changes.
* **`run` and `query` verbs that are handed no readable directive on standard input now exit 1** (`run answer` did already)
  and say why on standard error. They printed a line on standard output and exited 0, so `config ... | run up` looked like a
  success when `config` had failed and written nothing.
* `Nginx.Edge.EdgeConfig` gained `edge_sockets`: routes that go to a unix socket of the machine, unbuffered. `[]` renders what
  it did.
* `Nginx.Edge.EdgeConfig` gained `edge_gate`: one sign-in for many names, families of names by suffix, and the session's
  cookie kept from every service. `Nothing` renders what it did.
* `Podman.Quadlet.Container` gained `containerPodmanArgs` (`PodmanArgs=`). `[]` renders what it did.
* `Filesystem.appendLineIfMissing`: a file whose last line had no line end got the new line joined to it.
* `Bootstrap.onTarget` is exported.
* `Systemd.Job`: a job that ends (or starts) while its state is read is no longer taken for one that failed.
  `settledReading` (new).
* `Filesystem.scratchDir`: the ownership claim has the claim file's inode in place of the device number, which can change
  at a reboot or a container's restart. Older claims still count while the device is the same. `renderScratchClaim`'s
  arguments changed; `renderScratchClaimV1` (new) is the old text. An older salmon refuses the new claim.
* `Systemd.systemdServiceReading` (new): an authored service restarted, once, when a file it reads changes, with no
  digest of the file in the unit. `Follow.Signature`: `publicKeyText`, `parsePublicOnly` (new).
* `Nginx.Edge.EdgeConfig` gained `edge_private_names`: routes whose access log leaves the query out. `[]` renders what it did.
* `Salmon.Builtin.Nodes.Ufw` (new): `allow`, one ufw rule for a port on a local address. Never enables ufw.
* `Salmon.Builtin.Question` (new): a node that asks a person something, secrets included, and reads the stored answer.
  `run up --ask` (in the terminal, or `--ask=markdown-eye`), `run questions` and `run answer` put it to them. Without
  `--ask` nothing is asked: open questions are listed, and `run up` and `run serve --once` exit 75 if they are all that is left.
* `Salmon.Builtin.Nodes.Gcp.ConsentScreen` (new): Google's consent screen and web client, asked of a person, because no public
  API for them was found.
* `Salmon.Builtin.Nodes.Scaleway.{Core,Guard,CloudInit,ElasticMetal}` (new, run once against Scaleway): an Elastic Metal
  server that is there, an operating system on it (erases it; only as the declaration permits, once), and a server that the
  declaration orders, billed, and deletes. See `resources/scaleway.md`.
* `run serve --acme-domain NAME` (with `--acme-directory`, `--acme-state-dir`, `--acme-contact`, `--acme-challenge` and
  `--acme-http`): the server orders and renews the certificate of its `--http-tcp` listener, in a binary whose
  `ServeHooks.hookCertificates` (new) is filled, by the new package `salmon-ops-acme`. Other binaries refuse the options.
  `Salmon.Actions.Serve.Certificate` (new). Nothing changes without them.
* Breaking for code that matches or builds these: `CommandLine.RunServe` gained a field, `ServeHooks` gained
  `hookCertificates`, `Serve.Report` gained `CertificateReport`, `StatusSink.Document` gained `docCertificates`,
  `HttpBind.Bind` gained `BindLiveTls` and `BindChallenges`.
* Breaking for code that matches or builds these: `UpDown.Report` gained `Waiting`; `Serve.Report` gained `AwaitingAnswers`,
  `Convergence` gained `Waiting` and `NodeState` gained `nodeQuestion` and `nodeWaitsFor`; `CommandLine.RunUp` gained a field.
* `Nodes.RunAs` (new) and `Binary.Invoker`: the identity a node's commands run as, by `runuser` unless told otherwise.
  Breaking: the functions of `Cabal`, `Git`, `Npm` and `Spago` take an `Invoker` where they took a `Track' (Binary ...)`
  (`Binary.asSelf` lifts the old value); `Cabal.Instructions` lost `instructions_binary` and gained `instructions_invoker` and
  `instructions_installdir_ownership`.
* **`Postgres`' admin nodes run through `runuser`, not `sudo`**, or as an `Invoker` given to their `...As` variants. Every
  admin node's `Ref` now carries that identity, so a running `serve` sees them as new once; `help` and `notes` are the same.
  Breaking: the `psql*_Sudo` functions, `ChmodAdminScript` and `PGChmod` are gone. The copy `adminScript` runs is no longer
  readable by everybody (`0640`, group `postgres`).
* `Filesystem`: `Ownership`, `dirWith`, `filecontentsWith`, `fileCopyWith` (new). `fileCopy` refuses to copy a file onto itself.
* **`Debian.Package.deb` and `debs`: `down` removes nothing** unless the graph opts in with `packagesRemovedOnDown`, a removal
  that is simulated first and refused if apt would take anything undeclared.
* **`PgBouncer`: the auth file is always `0600`, owned by `postgres`, and a changed one restarts the service**; a bouncer with
  `Md5Auth` restarts once at the next `run up`.
* `CronTask.crontask` refuses a name that Debian's cron ignores, and escapes every `\` and `%` of a command: a `%` escaped by
  hand is now escaped twice.
* `Systemd`: an authored service that hit its start limit is started again. `Certificates`: a certificate that is not valid
  yet is issued again. `Rsync`: a file sent alone keeps its times, so the same bytes are not sent twice.
* `Netfilter.rule`: the check also compares with nft's own printing of the rule, and `down` matches the whole rule.
* `Patroni`: `failsafe_mode` is on for clusters that do not exist yet; a changed `patroni.yml` reloads Patroni, a changed `etcd3`
  section restarts the members one at a time. `Etcd`: a rolling restart that waits for the quorum.
* `run serve`: a node that gave up, or a `Never` one that stopped, stays so across commands; `force`, `recheck` and
  `converge --select` try it again. `down`, `clear` and `only` stop held services dependants first.
* New nodes: `Bwrap`, `NetNamespace`, `Monitoring`, `Arm64Emulation`, `Bootstrap`, `InitImage`,
  `SalmonInit`, `Debian.Pgdg`, `Debian.RootlessTree`, `Patroni.ClusterConfig`, `PgBouncer.AuthQuery`, `PgBouncer.Exporter`,
  `PgBouncer.Pgdg`, `Postgres.MultiHost`, `Postgres.Remote`. Also `Salmon.Builtin.RoleSupervisor` (salmon as PID 2).
* `Salmon.Builtin.Console` and `CommandLine.parseCommandLine` (new): UTF-8 on the console, in file names and in arguments,
  whatever the locale.
* The package builds again with the `http-server` flag off.
* Breaking for code that matches or builds these: `Systemd.Service` gained `service_hardening`, `Systemd.Job.Job`
  `jobLowPriority`, `SystemCtlCall` `ResetFailed` and `SignalMain`; `PatroniConfig` `pat_failsafe_at_bootstrap` and `pat_tags`, and
  `Patroni.waitReady` takes `MemberOptions`; `EtcdctlCall` `RestartLock`; `HaproxyConfig` `haproxy_prometheus`,
  `haproxy_prometheus_crt` and `haproxy_prometheus_userlist`, its `Role` `ReadOnlyWithin`; `BouncerConfig` `bouncer_auth`,
  `bouncer_ignore_startup_parameters`, `bouncer_server_login_retry` and `bouncer_stats_users`, `UpstreamDb` `UpstreamDbInOrder`,
  `AuthUser` `AuthUserPasswordFile` (the inline password is deprecated); `Gcp.Compute.Instance` `instanceGpu` and
  `instanceTermination`; `Nginx.Edge.EdgeConfig` `edge_connect_timeout`, `edge_loopback_ports`, `edge_passthrough` and
  `edge_unknown_name`; `AptCommand` `AptRemoveSimulated`, and `aptUninstallCommand` and `aptUninstallProcess` take an environment;
  `UserAddCommand` `AddServiceUser`; `NftCommand` `DeleteRule`; `IpLinkCommand` `SetNoMaster`; `IpCommand` `AddWgInto`;
  `Serve.Line` `Shutdown` and `ShutdownFullDown`, `Ending` `QuitRefused`. `UpDown.walk` and `UpDown.reportContained` changed type.
* **`query plan --only PATTERN` (new): a plan that `run up --plan` follows by running the matching nodes and no other**, not even
  what they stand on (`/a/b/**` is `b` and what it stands on). An outside node that a selected one stands on is asked its own check,
  and standard error says when it is not in place. A pattern that matches nothing is an error, and a node of the plan that is no
  longer in the graph stops the run. An older binary refuses such a plan. Plans without `--only` are the same, byte for byte.
* `run up --plan` warns about an excluded node that is not in the graph. `query plan --select`, which was never read, says so.
* **`run down --plan FILE [--force-stale-plan]` (new): a teardown that follows a plan.** Excluded nodes, or all but the ones `--only`
  names, stay, and so does every selected node that one of them stands on: it is reported `blocked`, and the exit code is 1. The last
  lines on standard error say what stayed and why. Refused with nothing taken down: a stale plan, a named or excluded node that is
  gone, an `--exclude` that matches nothing, a plan that leaves nothing out. `run down` without a plan is unchanged.
  `CommandLine.RunDown` has two more fields (breaking for code that matches it); `PlanRun.chooseDown`, `PlanRun.tearDown`,
  `PlanRun.leftStanding` and `Query.idlePatterns` are new.
* **`run down --plan` refuses an outdated plan made with `--exclude`, also with `--force-stale-plan`**: it says what to leave alone, so
  nodes it has never heard of would be taken down. Nothing is touched, and the message names both digests; make the plan again. An outdated
  plan made with `--only` alone can still be forced, and `run up` is unchanged. `PlanRun.followable` is new.
* `Salmon.Actions.PlanRun`, `Query.resolveOnly` (new). Breaking for code that builds or matches these: `Query.Plan` gained `planOnly`
  (and lost its `Generic` instance), `CommandLine.QueryCommand` a `QueryPlanOnly`.
* Builds with GHC 9.12.5 and 9.14.2 too (`base <4.23`). 9.10.3 stays the compiler it is made with.

## 0.5.0.0 -- 2026-12-13

Breaking (each a new field, constructor or argument on an export; a declaration that does not use
the new option renders what it did unless said otherwise below):

* `Gcp.Compute`: `Instance` gained `instanceOwner` and `FirewallRule` gained `firewallOwner`
  (opt-in ownership marks, `Nothing` renders nothing). `OwnerLabel` moved from `Gcp.CloudRun` to
  `Gcp.Core` (re-exported by `Gcp.CloudRun`).
* `Gcp.*`: the `interpret*Describe`/`interpretAddress`/`interpretInstancePresence` functions take
  the describe's stderr (see "Fixes").
* `Secrets.SecretType` gained `HexDecoded`.
* `Podman.Quadlet.Container` gained `containerNetworkOf`, `containerDropCapabilities`,
  `containerAddCapabilities`, `containerReadOnly` and `containerNoNewPrivileges` (see "New").

Changes to what existing declarations render (each re-applies or restarts the node once):

* `Routes.route`: the ref is now (destination, device, via). Two routes over one device and
  gateway were one effect site and the fold kept only one (`WireGuardVpn.clientVpn` lost
  `128.0.0.0/1`, a mesh host lost `0.0.0.0/1`). Every `ip-route` node gets a new ref and re-runs
  `ip route replace` once.
* `WireGuard.peerWith` (and every peer built on it): one more note, `persistent-keepalive N` or
  `persistent-keepalive none`, so a changed keepalive is a changed representative.
* `Systemd`: every authored service (`systemdService` and its `Watching`/`Keyed`/`Fresh`
  variants) now downs with `systemctl disable --now` while its unit file is there, and once it is
  gone stops the unit only if active and removes its own `WantedBy=` link only. Each service node
  gains one note; `Systemd.stoppingOnDown` is the opt-out (plain `systemctl stop`).
  `Systemd.disablingOnDown`, `Systemd.stopIfActive` are exported.
* `Quadlet`: the image pull is one node per container (ref `podman-quadlet-image` keyed on image,
  auth file and the container's quadlet path; help names the unit). Two containers of one image,
  one tracking the other, were a cycle and five nodes `Blocked`.

`run up` behaviour of existing declarations:

* `Sysctl.set` has a check (`sysctl -n KEY`, word by word). `sysctl -w` exits 0 when `/proc/sys` is
  read-only, so the node reported `Done` with the value unchanged. A satisfied node is now
  skipped instead of re-applied. `Sysctl.setVia` runs it through a process wrapper.

New:

* `Salmon.Builtin.Nodes.AppArmor.localOverride`: a profile's `local/` override (Allow/Deny/Raw
  rules), reloaded with `apparmor_parser -r`; refuses a local file salmon did not write and puts
  the previous file back when the reload fails. Layer 0 only.
* `Salmon.Builtin.Nodes.Nginx.Edge`: a route table of TLS virtual hosts (port-80 redirect, a
  404 default server, websocket headers, optional per-route certificate) and a salmon-authored
  `nginx.service` watching its config, certificates and keys (keyed, no digest of a key in the
  unit file). `Nginx.renderVHost` is untouched.
* `WireGuard.peersExactly`: removes undeclared peers from a dedicated interface, behind an
  identity guard (the interface's listen port and address). `WireGuard.followEndpoint`:
  re-resolves a peer's endpoint name once its last handshake is 135 s old.
  `WG.interpretWgDump` matches a declared keepalive of 0 with the dump's "off".
* `Quadlet.Container`'s new fields render `Network=container:NAME` (with `Requires=`/`After=`/
  `PartOf=` on that service; refused beside `containerNetwork` or `containerPorts`),
  `DropCapability=`, `AddCapability=`, `ReadOnly=true` and `NoNewPrivileges=true`, each nothing when
  unset; `Quadlet.hardened` sets the drop of ALL, the read-only root and no new privileges.
* `Systemd.systemdServiceWatchingFresh`: an opt-in variant whose check also compares the unit
  file's ctime with `InactiveExitTimestamp`, so a reload by another unit in the same pass and a
  watch line one pass late no longer hide a change. It renders what `systemdServiceWatchingWith`
  renders; no caller is moved.
* `Debian.Package.packagesKept`: a wrapper keeping a graph's packages installed on run down.
* `Certificates.checkCertNotExpiringWithin` and `Certificates.signingRequestWithSAN`
  (`GenCSRWithSAN`); `signingRequest` keeps its argv.
* `Self.remoteDirectory`, `Self.uploadDirectory`, `Self.uploadAndCallSelfAsSudoWith`.
* `Follow.Signature`: `KeyKind` and `generateKeyPairOf` (Ed25519, P-256/384/521, RSA
  2048/3072/4096). `signDocumentFor` refuses a symmetric key, RSA under 2048 bits and X25519/X448.
* A new executable, `salmon-ops-self-upload-fixture`, used only by `salmon-ops-recipes`'s tests.

Fixes:

* `Gcp`: `ArtifactRegistry.artifactRepository`, `Compute.address`, `Compute.gceInstance`'s down,
  `SecretManager.secret`, `Iam.serviceAccount` and `Iam.customRole` read only `NOT_FOUND` as absent.
  Any non-zero exit of a describe used to mean absent, so a transient failure made `up` create a
  resource that existed and made `down` skip the delete. ref, help, notes and argv are unchanged.
* `WireGuard.privateKey` creates its key file 0600 whatever the umask (it was 0644 under umask
  022). `Follow.Signature.writeKeyPair` likewise. Existing files are left as they are.
* `Self.uploadSelf*`/`uploadAndCallSelf*` make the remote directory first (`mkdir -p` over ssh).
* `Systemd.Job`: a timer's run down with its file gone stops it only if active and removes its
  own enable link.
* `Filesystem.replaceDirectory` moves the source only after the target is in the trash (a chained
  infix `inject` had made them siblings). `Filesystem.fileCopy`'s down tolerates an absent copy.
* `Debian.OS.nft` installs `nftables` (it asked for `netfilter`, which does not exist).
* `CommandLine`: `run up` puts `/dev/null` on fd 0 after reading the directive, so children no
  longer see a closed stdin.

## 0.4.0.1 -- 2026-12-05

`Gcp.LoadBalancing`: a failed read of an `AttachedManagedCertificate` no longer takes it off the HTTPS
proxy. A read that exits non-zero (an API error, a lost permission, or absent, which gcloud also
answers with an error) keeps the certificate exactly as the proxy has it, listed or off, with a line
on stderr, and the check is `Unknown`; only a successful read showing it is not `ACTIVE` takes it
off. With attached certificates, `up` reads the proxy's own list first and under `set -e`, so a
failed read of the proxy fails the node. Only the HTTPS proxy part's scripts change, and only for
declarations with attached certificates; `help`, `notes` and `ref` are unchanged. No export changed.

## 0.4.0.0 -- 2026-12-01

`Gcp.LoadBalancing`: `AttachedManagedCertificate name`, a Certificate Manager certificate somebody else made
and keeps, attached to the HTTPS proxy but never created, marked or deleted. The proxy lists it while it is
`ACTIVE` and leaves it off (said on stderr) while it is not, without failing the pass or holding up the other
certificates. It mixes with `ManagedCertificate` and `DomainSetCertificate`; `albProblems` refuses more than 100
certificates on one proxy and an attached certificate named like a superseded one of a domain set's base. A
declaration without one renders what it did. Breaking: `Certificate` gained a constructor (a total match on it
needs the new case).

`Gcp.Compute`: an opt-in to change an existing instance's access scopes. `instanceScopeChange =
MayStopToChangeScopes` lets `up` stop a running instance, set the declared scopes (and declared
service account) with `gcloud compute instances set-service-account`, and start it again unless the
declaration is `PoweredOff`; one stop serves a permitted resize too (`planExistingInstanceScoped`,
`compareScopes`, `ScopeVerdict`, `InstancesSetScopes`, `SetScopesStep`). `RefuseScopeChange` is
today's behaviour and renders exactly what it did. Breaking: `Instance` gained the
`instanceScopeChange` field (a full-record construction must name it), and `interpretInstanceScopes`
takes the `ScopeChange` first.

`Gcp.LoadBalancing`: internal managed load balancers. `albScheme = InternalManaged subnet`
(`LoadBalancingScheme`, `internalHttpLoadBalancer`) makes the balancer a regional internal one
(`INTERNAL_MANAGED`): its forwarding rules, and with a certificate their shared address
(`SHARED_LOADBALANCER_VIP`), are in that subnet of `albNetwork`, and its backend services and rules
are checked for the scheme they were created with. `ExternalManaged` is the default and renders
what it did. Breaking: `ApplicationLoadBalancer` gained the `albScheme` field (a full-record
construction must name it; `httpLoadBalancer` plus a record update is unaffected).

`Gcp.Monitoring`: alert policies on any condition. `Policy` and `monitoringPolicy` take
`Condition`s: the Cloud Run ones, a threshold on any metric filter (`MetricThreshold`, with
`uptimeCheckFailing`, `metricTypeFilter`, `logBasedMetricFilter`), a metric going absent
(`MetricAbsence`) or a log match (`LogMatch`), and an optional `AlertStrategy` (notification rate
limit, auto-close). An `AlertPolicy` renders and fingerprints as before (`cloudRunPolicy`).
Breaking: `MonitoringCommand`'s `PoliciesList`/`PoliciesCreate`/`PoliciesUpdate` carry a `Policy`.

## 0.3.0.0 -- 2026-10-31

Breaking: `Salmon.Builtin.CommandLine`'s `RunServe` constructor gained fields (start-up
options, `--once`, `--linger`) and `ReportFormat` gained a constructor (`ReportTextJsonLog`).
Requires `salmon-core ^>=0.1.0.0` (unchanged).

Packaging: every external dependency now carries a PVP upper bound (`^>=` the version built on
GHC 9.10.3; `base` keeps its range).

`run serve`:

* `--once` ends the loop after the first convergence pass and exits with its verdict (0 only
  when the pass converged with nothing left); it starts with supervision off. `--linger SECONDS`
  keeps `--listen`/`--http`/`--http-tcp` answering reads from the final world that long after.
  In the library: `Serve.Ending` (`UntilQuit` | `AfterFirstPass`) and `serveSayingEnding`;
  existing entry points keep `UntilQuit`.
* `--json-log FILE`: the text reports on the terminal as before, plus the objects `--json`
  would print appended to FILE, one per line. Excludes `--json`.
* `--no-supervise` and `--up-directive FILE` run `supervise off` and `up-directive FILE` as
  the loop's first commands, ahead of any other input, so a loop started by a unit file needs
  nothing typed. `Serve.linesProducer` and `Serve.quoteArg` are exported for the same purpose.

New builtins:

* `ClickHouse`: the official image as a system-scope quadlet with watched `config.d`/`users.d`
  drop-ins; `CREATE DATABASE IF NOT EXISTS`, users whose password is a pre-provisioned file,
  database-level grants checked on `system.grants`, and `sourceReadGrant` (`GRANT READ ON S3`)
  for PeerDB. Nothing drops or revokes.
* `Postgres.Logical`: the prerequisites of logical replication (`wal_level = logical`, the
  `REPLICATION` attribute, a publication of exactly the declared tables, a `pgoutput` slot),
  each with a check and no down.
* `PeerDB`: Postgres and ClickHouse peers and CDC mirrors through PeerDB's flow API. A mirror
  that exists with other peers or tables, or has failed, is refused, never changed or recreated;
  nothing is dropped.

## 0.2.0.0 -- 2026-10-23

Breaking: several exported records gained or changed fields (e.g. `Gcp.Compute`'s instance,
`Client.Model`'s model) and some exported functions changed signature. Requires
`salmon-core ^>=0.1.0.0` (unchanged).

Packaging: a manual `http-server` flag (default on). `constraints: salmon-ops -http-server`
builds the library without `Salmon.Actions.Serve.Http` and without warp, warp-tls and wai, for a
binary that never serves HTTP; `run serve` then refuses `--http`/`--http-tcp`. The listener
configuration (`Bind`, `TlsBind`, `SessionPolicy`, `readTokenFile`) is now defined in
`Salmon.Actions.Serve.HttpBind` and still re-exported by `Salmon.Actions.Serve.Http`.

New builtins:

* `Podman.Quadlet`: containers as systemd services (bind volumes, `UserNS=keep-id`, readiness
  wait, registry login from a GCE instance, container jobs); `Systemd.Job`: oneshot units, timers
  and a node reading how the last run went.
* Postgres high availability: `Patroni`, `PgBackRest` (archive, PITR, replica method),
  `Haproxy` routing to the leader by health check, `Etcd` join phase.
* `PgTextSearch`, `ClipCpp` (embeddings for pgvector), `Plakar` integrations and GCS store.
* `LlamaServer.llamaEmbed`: one text's vector from a running llama-server, for a loader.
* `SecretDelivery` (a pre-provisioned secret onto a machine), `Deferred` (a sub-graph built at
  `up` from a value read then), `Netbird` peer enrolment, `PortMapping` (UPnP-IGD via `upnpc`),
  `Rsync.receiveDir`.
* GCP: `Gcp.CloudDns` (managed zones; A, AAAA, CNAME, TXT, MX record sets); the load balancer
  as one node per resource (HTTPS proxy, managed and replaceable certificates, host/path rules,
  backend buckets, redirects, path rewrites, removal of what is no longer declared);
  `Gcp.Storage` bucket IAM, lifecycle, website settings and published directories;
  `Gcp.Compute` pinned internal address, access scopes, machine-type resize, run limit;
  `Gcp.Core` declared gcloud account; Cloud Run min instances and always-allocated CPU.
* `Salmon.Builtin.Guarded` / `Salmon.Op.Guard`: guarded risky operations (preconditions in
  `check`, park on failure, hold siblings).

Behaviour:

* Processes started for a node no longer inherit the pass's standard input.
* `Binary`: choose where a command's stdout/stderr go, with per-node log lines
  (`Salmon.Builtin.NodeLog`); `Ssh`/`Self` follow a remote call's output and reports.
* `Dag.foldDag` visits each node once instead of each occurrence.
* `Query`/`serve`: paths are matched, never listed; a retraction redescribes nothing.
* Web UI: compact DAG layout, `/history` timeline, `Conflicting` pairs side by side.
* Web UI: an optional Tramaj card template per node (`withCardTemplate`), served on `/dag` as
  `template` and drawn in place of the default card; presentation only, not part of the
  representative.
* `Builtin.Cards`: opt-in card templates for `filecontents`, `dir`, `systemdService` and
  Postgres `database` (`withCard (Cards.fileContents path) op`); no builtin attaches one itself.

## 0.1.0.0 -- 2026-10-01

* First release.
