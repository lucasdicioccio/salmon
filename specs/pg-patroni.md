# Postgres with automatic failover: salmon provisions, Patroni decides

Status: implemented, all six phases of the phased plan, and turned up end to end
on three qemu guests by `salmon-control-plane` (`cp_patroni`). The scenarios that
have not run on virtual machines are T2, T4, T5, T6 and T7's join; they run in
containers. The guide is `resources/patroni.md`, whose last section says what ran
at which layer. Kept as the design record.

Companion: `pg-switchover.md` is the two-node, operator-driven design for
test harnesses and low SLAs. This one is for when nobody should have to be
awake for a failover.

## Position

**Salmon does not decide when to fail over, and does not know who the
primary is.** Safe automatic failover needs consensus, so that a split
network cannot elect two primaries, and a leader that demotes itself when it
loses the quorum, which is Patroni's form of fencing. `run serve` is one
process per machine with no coordination between them. Building consensus
into salmon would mean writing a worse etcd.

So the split of work is:

| Salmon | Patroni |
|---|---|
| installs and configures etcd, Patroni, routing | runs Postgres: initdb, start, stop, restart, promote, demote |
| supervises the Patroni and etcd systemd units | supervises Postgres |
| states the cluster-wide config it wants | applies it, restarting members when a setting needs it |
| creates databases, roles, templates, clones, runs migrations, **through the leader** | holds the leader key in etcd, i.e. the only answer to "who is primary" |
| backups and archiving | uses the archive to rebuild replicas |

The chain of ownership is salmon → systemd → Patroni → Postgres. Salmon's
supervision (`Actions/Upkeep.hs`) must stop at the Patroni unit: a salmon
node that restarts Postgres is fighting its owner.

## The consequence for everything that exists

**The primary's location never appears in a directive, a `ref`, `help` or
`notes`.** This is the opposite of `pg-switchover.md`, where the operator's
declaration *is* the truth. Here, a declared primary would be stale after the
first automatic failover, and the next `run up` would try to "correct" it.

Existing builtins that must **not** run on a Patroni member:

| Builtin | Replaced by |
|---|---|
| `createCluster`, `pgLocalCluster` (initdb, start) | Patroni's bootstrap on the first member, and its replica creation on the others. Debian's `postgresql@` units must be disabled or masked, or two supervisors race for the data directory. |
| `startCluster` / `stopCluster` / `restartCluster` / `promoteCluster` | nothing; `patronictl` if an operator must |
| `alterSystemSet`, `reloadConf` | the DCS config node (below). `ALTER SYSTEM` still "works", but Patroni can overwrite what it sets and it does not reach the other members |
| `hbaLine`, `allowReplicationFrom`, `allowClientCertFrom` | `postgresql.pg_hba` in `patroni.yml`, or the DCS config |
| `primaryReplicationSetup`, `standbyReplicationSetup`, `replicationSlot` | Patroni: it creates replicas and manages physical slots for members |

Builtins that still apply, **as long as they reach the leader:** `database`,
`user`, `group`, `grant`, `adminScript`, templates and clones,
`SreBox.PostgresMigrations`. Every one of them runs
`sudo -u postgres psql -p <port>` on the local machine today. On a replica,
`CREATE DATABASE` fails with "cannot execute ... in a read-only transaction".
See "Reaching the leader".

## New builtins

### `Etcd`

- Renders the config and a systemd unit; the `check` is
  `etcdctl endpoint health` against the member itself.
- **The trap is bootstrap.** `initial-cluster-state` is `new` exactly once in
  a cluster's life. After that, a new member is added by a runtime call
  (`etcdctl member add`) followed by starting it with `existing`, and it
  cannot be expressed as config alone. A node for "etcd cluster of these
  three" therefore has a seed phase (all start with `new` when no member
  answers) and a join phase (member add, then start). Its `check` compares
  the member list, and does not look at a config file.
- TLS: peer and client certificates come in pre-provisioned, per the recipes'
  secret-transport rule. `Certificates` can mint them in a recipe that owns
  that choice; the builtin only takes paths.
- Where the members are called one at a time (`run up`, one self-call per
  machine), the first seed member cannot wait for a quorum the next call
  brings: `etcdMemberWith` takes `MemberOptions`, whose
  `WaitForHealthIfOthersAnswer` waits for the member's own health only when it
  is alone or another member answers. Its `mo_fresh_unit` is for Debian's and
  Ubuntu's `etcd-server`, which start a packaged `etcd.service` at installation
  that the plain service check takes for the member. The Patroni control plane
  (`cp_etcd`, `pg-ha-control-plane.md`) uses both; see the module notes.
- **A change to every member's config is a rolling restart** (feature
  `3ab5b375`, the owner's decision: one rolling restart per membership change,
  `initial-cluster` kept watched). A newcomer rewrites every member's
  `initial-cluster`; the builtin restarts a healthy member only when the other
  healthy members keep a quorum without it (else it holds, then fails with
  nothing restarted) and returns only once it is healthy again. Each such
  restart holds an etcd lock scoped to the cluster (`etcdctl lock`, 30 s
  lease), so two drivers never restart two members at once; a lock not taken
  in time fails the call with nothing restarted (the owner's answer on PR
  453). A cluster of one or two members restarts a member only when the
  others are healthy, and has no quorum for those seconds (same answer).
  Patroni needs no change for a join: it follows etcd's member list.
- **A changed `etcd3` section is a rolling Patroni restart** (the owner's
  answer on PR 453). Patroni reads `etcd3` hosts and TLS paths only at its
  start (Patroni 4.0.7's source), so when they changed under a running
  Patroni (proven by a record of what it started with, never guessed) each
  member's node restarts it: replicas first, one at a time, then the leader
  after Patroni switches it over (RollingMaintenance's step,
  PreferredLeader's switchover). Everything else in `patroni.yml` stays a
  reload.
- Several Patroni clusters can share one etcd (each has its own `scope`
  and `namespace`). This is how `pg-ha-control-plane.md`'s cross-replicated
  pair becomes safe: two Postgres machines plus a small third one running
  only etcd, with three votes between them.

### `Patroni`

- Renders `patroni.yml` (an `EncodeFileContents` value, so its content
  fingerprint reaches `notes` and a re-declaration is `Stale` under
  `run serve`), plus a systemd unit.
- The `check` reads the local REST API on port 8008:
  - `GET /health`: is Postgres running under Patroni;
  - `GET /patroni`: state, role, `pending_restart`, and whether the member is
    in the cluster at all.
  - Role is reported, never judged: a replica is as healthy as a leader.
- Debian's `patroni` package ships its own integration with the
  `postgresql-common` layout (`pg_createconfig_patroni` and a per-cluster
  `patroni@` unit). Whether to build on it or render our own is an open
  question below.

### The cluster-wide config node

This is `ALTER SYSTEM`'s replacement. Patroni keeps
`postgresql.parameters` and friends in etcd, applied on every member.
- `check`: `GET /config`, comparing only the keys this node declares, so that
  other declarations or operators can own other keys.
- `up`: `PATCH /config` with those keys.
- A second `check` condition, the same move as `checkService` reading
  `NeedDaemonReload`: after a restart-only setting changes, `/patroni` on each
  member says `pending_restart`. The node is not `Success` until nothing is
  pending, and its `up` can trigger `patronictl restart --pending`, which
  restarts replicas before the leader. Whether salmon should restart members
  at all, or only report, is an open question.
- **Leaning, from the Zalando operator** (`pkg/cluster/sync.go`,
  `syncPatroniConfig`, `restartInstances`): it patches `/config` **once**, since
  the DCS is shared and any member will do, waits `loop_wait` plus two seconds
  for members to apply it, and restarts **only members whose `pending_restart`
  is set**. Replicas go first, except when a parameter was *decreased* that a
  standby needs to be at least the primary's value (its
  `requirePrimaryRestartWhenDecreased` list, e.g. `max_connections`): then the
  primary restarts first, because a standby refuses to start below it. A member
  that answers an empty config is not initialised yet, so the patch is skipped
  for it, which for us is `Unknown`, not `Failure`.

*In as `Salmon.Builtin.Nodes.Patroni.ClusterConfig` (`clusterConfig`): a
patch node (`GET`/`PATCH /config` on the declared keys, then `loop_wait` + 2s),
`RollingMaintenance` after it for the restarts (replicas first, the leader by a
switchover behind the window), and a top node whose check also wants no
member `pending_restart`. A decrease of one of the parameters above is refused
with nothing sent: restarting a leader in place is not done here. T4 ran on
two real Patroni members under podman (Layer 2); not on the three VMs. See
`resources/module-notes.md`. `salmon-control-plane`'s Patroni declarations use
it, opt-in, for the declared server settings after bootstrap (the
profile's and `cluster_bootstrap_parameters`; `cluster_live_settings`, from
the commanding machine, after every member).*

### Routing to the leader

Three options, from least to most machinery. The recipe should offer the
first and one of the others:

1. **libpq multi-host connection strings:**
   `host=a,b,c target_session_attrs=read-write`. No new process; works only
   for libpq clients and only at connect time.
   **Done** as `Salmon.Builtin.Nodes.Postgres.MultiHost` (`leader members`)
   and the opt-in `Remote.routedAdmin`: the connection-string admin nodes
   reach whichever member accepts writes. Not for PgBouncer, which refuses
   `target_session_attrs` and round-robins a host list: a bouncer's upstream
   is the HAProxy primary listener (`PgBouncer.leaderUpstream`). Shown on two
   containers swapping read-only roles (Layer 2), not across a real failover.
2. **`vip-manager`:** a floating IP that follows the leader key in etcd.
   Needs one L2 segment.
3. **HAProxy** with `option httpchk` on `GET /primary` (port 8008): the
   standard Patroni setup. One port for the leader, one for replicas
   (`GET /replica`). It sits in front of, or replaces the upstream of, the
   existing `PgBouncer`.

A `Haproxy` builtin would have the same shape as `Nginx`: a config value, a
renderer, and a systemd unit. Unlike pgbouncer, HAProxy needs no reload on
failover: its health checks move the traffic.

**Done** as `Salmon.Builtin.Nodes.Haproxy` (`setup`, `renderConfig`,
`patroniRouter`): every member is listed under every listener and only the
check path differs (`/primary`, `/replica`, `/replica?lag=N`, `/read-only`),
so the file is the same text before and after a failover, which is T3 for the
router. `on-marked-down shutdown-sessions` closes a demoted leader's sessions
so its clients reconnect to the new one. A member's traffic port is its own
field, so the upstream can be Postgres or a PgBouncer on the member. Changing
the member *set* rewrites the file and restarts HAProxy, dropping connections;
a graceful reload (`-sf`) is not done. `salmon-control-plane`'s `cp_patroni`
places it in front of the members, and a switchover and the loss of the leader's
guest ran through it on three qemu guests (`Test.PatroniControlPlaneVmsSpec`).
Not done: TLS on the traffic it routes, and T2/T6 through it on guests.

## Reaching the leader

Admin nodes need a way to reach whichever member is the leader right now,
which is not known when the directive is written.

The recommendation is to **address the leader by its routed endpoint** (the
HAProxy primary port, or the VIP) with a connection string, not by
`sudo -u postgres` on a machine. That means connection-string variants of the
admin builtins. `SreBox.PostgresMigrations.remoteMigrateOpaqueSetup` already
works this way; `database`, `user`, templates and clones do not. This is the
largest single piece of work in this spec, and it is independently useful:
anything managed (Cloud SQL, see `Gcp/PostgrestCloudRun`) has the same "no
local superuser" shape.

The alternative, running the admin nodes on every member with a `check` that
answers `Skipped` when this member is not the leader, is smaller but racy:
- the leader can change between the check and the `up`;
- templates would be built by whichever member was the leader at the time.

Refused.

## Nodes that must run on exactly one member

Backups (from a replica, by preference) and scheduled jobs (`CronTask`)
would otherwise run on every member.
- **Backups:** a Patroni tag such as `nofailover` or a custom one marks the
  member dedicated to them. The scheduled command gates itself with
  `curl -sf localhost:8008/replica`, skipping when the member is not a
  replica.

  **Implemented** (`Patroni.pat_tags`, `dedicatedMember`, `memberGateUrl`,
  `CronTask.gatedCrontask`): the member is `nofailover` plus a custom tag
  named after the job, and the cron line asks
  `/replica?tag_JOB=true` (Patroni's query syntax is `tag_` prefixed) or,
  for a job that must write, `/primary`. A closed gate skips with exit 0;
  a gate that cannot be asked fails the run. Shown against a fake REST API
  and on two real Patroni members in a container (each gate opens on
  exactly one); not under a real cron daemon nor across a failover. See
  the module notes.
- **PITR:** `SreBox.PostgresBackup` is `pg_dump`, which has no point-in-time
  recovery and no use to Patroni. A continuous archive (pgBackRest or WAL-G,
  both packaged by Debian) earns its place twice: as the disaster recovery
  story, and as Patroni's `create_replica_methods`, which rebuilds a replica
  from the archive instead of loading the leader with a base backup.

  **Implemented, pgBackRest first** (`Salmon.Builtin.Nodes.PgBackRest`,
  `Patroni.pat_archive`). What writing it settled, and what it did not:
  - The repository has to be one every member reads (a shared mount, or S3):
    a replica is built from an archive it can reach.
  - `stanza-create` and `backup` are "exactly one member" operations too: with
    one `pg1-path` configured, pgBackRest refuses both on a standby. The nodes
    check the *repository* (which any member can read) and their `up` succeeds
    only on whichever member leads at that moment; no directive names it.
  - The scheduled backup gates on `/primary`, not `/replica` as written above.
    A backup taken from a standby needs `backup-standby` and a second `pg`
    host reached over ssh or TLS. Not done.
  - `archive_mode`/`archive_command` are local `postgresql.parameters` in
    `patroni.yml`, not DCS keys, so that declaring an archive on an existing
    cluster takes effect; `archive_mode` is restart-only and shows up as
    `pending_restart` for the config node.
  - Point-in-time recovery of a whole Patroni cluster is a custom bootstrap of
    a *new* scope (`patroniArchiveRecovering`). Rendered; never run.
  - Shown in a container (`Test.PgBackRestSpec`, Layer 2): recovery to a
    timestamp on a plain cluster, and a second Patroni member made by
    pgBackRest rather than by a base backup.
  - Shown on the three VMs (`Test.PatroniArchiveVmsSpec`, Layer 3): the same
    second member, on its own guest, with etcd on a third. The repository is
    copied to that guest after the backup, standing in for a shared mount;
    etcd's join phase (T7's other half) is not part of it.
  - Two defects in the Patroni builtin surfaced on the way, both from keeping
    the configuration outside the data directory: `bootstrap.pg_hba` never
    reaches a replica (now `postgresql.pg_hba`), and Patroni does not create
    the `postgresql.conf` it renames (now seeded, empty, once). And Debian's
    `patroni` does not pull in `python3-etcd`.

## Switchover, under Patroni

`pg-switchover.md`'s role node has a counterpart here, and it is opt-in: a
**preferred leader**.
- `check`: `GET /leader` names the preferred member.
- `up`: `POST /switchover`.

**Choosing the target** (also from the operator, `pod.go`,
`getSwitchoverCandidate`): with `synchronous_mode` on, the candidate is the sync
standby, and salmon **waits for one to exist rather than falling back** to an
asynchronous member, since that member may lack acknowledged writes. Otherwise
it is the lowest-lag member whose state is `running`, `streaming` or `in archive
recovery`. If there is no candidate the switchover is skipped and retried on the
next pass, with the leader left alone. The state that pass needs is re-derived
from `/cluster` each time, which is the property `PostgresPair` protects.

The default is *no preference*. With a preference declared and supervision
on, salmon would move the leader back after every automatic failover, as
soon as the preferred member is healthy. That is sometimes what is wanted
(a preferred site or a bigger machine) and sometimes a flap. It must be a
choice, never the default.

## Rolling maintenance of members

Restarting or upgrading every member (a Postgres minor update, a Patroni
package) is one operation in three steps, and the order is the safety:

1. replicas, one at a time, waiting for each to report `streaming` again;
2. a switchover of the leader to the candidate chosen as above;
3. the old leader, now a replica.

The operator's `recreatePods` does exactly this, and does not touch the leader
when it has no safe candidate. Salmon's version is a node whose `check` is "no
member is on an old version or pending a restart" and whose `up` walks that
order from the controller. It must tolerate being killed halfway: the next pass
re-observes and continues.

*In as `Salmon.Builtin.Nodes.Patroni.RollingMaintenance`: two nodes (replicas;
then the leader, `disruptive`, so the switchover waits for a maintenance
window), driven over the REST API (`POST /restart {"role":"replica"}`,
`POST /switchover`), with "old version" read as the running `server_version`
in each member's `/patroni`. Its restarts and its switchover ran against a real
Patroni in T4 (Layer 2); not run on the three VMs. See `resources/module-notes.md`.*

## Gating risky operations

Two guards the operator applies to operations that cannot be undone, both
expressible with what already exists:

- **A maintenance window** (`isInMaintenanceWindow` in `sync.go`). Outside the
  window the operator freezes the desired version, so the change is never seen.
  Our `Gate` on `upTreeWith` ("does this traversal want to touch this node at
  all") is the place: a time-window gate for nodes that restart or upgrade. The
  gate reports a `Skip`, and `status` shows why.
- **Preconditions and a failure latch** (`majorversionupgrade.go`). It runs only
  when every pod is running, every replica is `streaming` and lag is under
  16 MB, and it labels the pods `critical-operation` so a node drain cannot
  interfere. After a failure it records an annotation and does not retry
  automatically until an operator clears it. The equivalents are the same
  preconditions in the node's `check` (`Unknown` when unmet, so nothing
  starts), `supGiveUpAfter` with the node parked, and a way to tell sibling
  nodes on the same cluster to hold still while it runs (a `Pause`, see
  `Op/Mailbox.hs`). *All three are assembled by `Salmon.Builtin.Guarded`
  (`guarded`), with an explicit hold set rather than one read off the
  graph; the park does not yet survive a command under `run serve`, and no
  Patroni node uses it yet. See `resources/module-notes.md`.*

## Disaster scenarios

These reuse `pg-switchover.md`'s scenario catalogue where the cause is the
same, with different expected outcomes, plus the ones only consensus makes
meaningful.

**Machines:** three VMs, each with `postgresql`, `patroni`, `etcd-server` and
`haproxy` in the rootfs (the guests cannot reach the network past boot,
see `Test.PostgresReplicationSpec`). The addresses are
`testVmAddr`/`testVmAddr2`/`testVmAddr3`. HAProxy and the client loop run on
one of them, or on a fourth VM.

| # | Scenario | Assert |
|---|---|---|
| T1 | Kill the leader's machine | a new leader within the TTL (about 30s by default); writes through HAProxy resume; the old leader rejoins as a replica when it comes back |
| T2 | Partition the leader from the other two | the old leader **demotes itself** once its lease expires; at no moment do two members accept writes (the client loop writes through each member's own port and records which accepted) |
| T3 | **After T1, rerun `run up` on every member and on the controller** | **nothing changes**: no restart, no config write, no role change. This is the salmon-specific assertion: salmon does not fight Patroni |
| T4 | Change a restart-only parameter through the config node | members restart replicas first; `pending_restart` clears; the node's check reaches `Success` |
| T5 | Lose etcd quorum (stop two of three) | with `failsafe_mode` off, the leader goes read-only; with it on, the leader keeps writing while it can reach all members. Pins down which mode the recipe defaults to |
| T6 | Create a database and a clone through the routed endpoint, fail over, repeat | both work on each leader; no admin node ever ran against a replica |
| T7 | Add a fourth member | etcd's join phase runs, not a bootstrap; Patroni builds the replica from the archive if one is configured |

*T1 and T3 run at Layer 2 (two members and an etcd in one podman container,
the leader's processes killed) and ran once on the three VMs (2026-12-19: a new
leader 34.3 s after the machine was cut off; `Test/PatroniFailoverSpec.hs`); the
members' own graph is not run there, only what its `up` would find is checked.
HAProxy is not in it; `Test.PatroniControlPlaneVmsSpec` has both. See
`resources/module-notes.md`.*

*T2 and T6 on the three guests failed until 2026-12-28 (the cut leader did not
rejoin): the test's `pg_hba` admitted the bridge's network but not `127.0.0.1`,
from which Patroni asks its own Postgres for its timeline. Without that answer it
never runs `pg_rewind`. `patroniMember` now says so when a declaration lacks it.*

*T2 and T6 run at Layer 2 too (`Test/PatroniPartitionSpec.hs`): etcd and two
members in three rootless podman containers on their own network. The
partition is `nft` inside the leader's container, so the host can still reach
it. A client loop writes through each member's own port, and the routed
admin (`MultiHost.leader`) creates a database, a template and a clone before
and after the failover; each member's statement log is read per round. The
old leader refused writes 18-20s after the cut, and the new one accepted
its first write 33-43s after the cut (two runs). The old leader's `/patroni` kept saying
`primary` for about 70s: Patroni demotes `offline` (a fast shutdown) when the
DCS is unreachable, and that shutdown waits on the walsender to the
unreachable replica. The VM version is written and has not been run. HAProxy
is not in it.*

*With HAProxy in front (`Test/PatroniHaproxyPartitionSpec.hs`, Layer 2,
opt-in with `SALMON_TEST_PATRONI_HAPROXY_PARTITION=1`, the router reaching both
members): the `Primary` listener never had two servers
UP. `/primary` follows the member's own lease, not `/patroni`'s role, so the
cut leader fails it within the ttl; HAProxy dropped it 26-32s after the cut and
added the new leader 37-42s after, leaving 10-16s with no server. That gap is
left to client retries and bouncers; no check or ttl is tuned for it.*

*T7 runs at Layer 2 (four machines' etcd and Patroni members in one podman
container; the newcomer's etcd joins by `member add` and `existing`, one cluster
id; its Patroni, reaching only its own etcd, is built by pgBackRest) and is
written, not run, for the three VMs, where the newcomer is a third member
(`Test/PatroniJoinSpec.hs`).*

T3 is the test the whole design rests on, and the reason "the primary never
appears in a directive" is a rule rather than a guideline.

## Phased plan

1. **Connection-string admin builtins** (`database`, `user`, grants,
   templates, clones). Useful today for managed Postgres, and required here.
2. **`Etcd`,** with the seed and join phases; Layer 3, three VMs, including
   a restart of one member.
3. **`Patroni`** plus the cluster-wide config node; T1, T3, T4.
4. **Routing:** multi-host connection strings first, then HAProxy; T2, T6.
5. **Archive and PITR** (pgBackRest or WAL-G), and backups on one member; T7.
   *pgBackRest builtin and the Patroni wiring are in; T7 (etcd's join phase and
   the replica from the archive, together) runs at Layer 2 with four members in
   one container (`Test/PatroniJoinSpec.hs`) and is written, not run, for the
   VMs; see `resources/module-notes.md`.*
6. **The opt-in preferred leader.**

## Open questions

- **Debian's `pg_createconfig_patroni` and `patroni@` units, or our own?**
  Theirs fits `postgresql-common`'s layout, which the rest of `Postgres.hs`
  assumes (`pg_lsclusters`, `/var/lib/postgresql/$version/$cluster`). Ours is
  simpler to reason about, and portable to non-Debian hosts.
- **Should the config node restart members** (`patronictl restart
  --pending`), or report `pending_restart` and leave the restart to an
  operator? Restarting is what `run up` means everywhere else. A restart of
  the leader under load is also a small outage.
  **Decided (owner, 2026-09-26):** restart the members that have
  `pending_restart` set, replicas first, and the leader behind a
  maintenance-window gate (what the Zalando operator does; see the leaning
  under the config node above).
- ~~**`failsafe_mode` default** (see T5).~~ *First off, Patroni's own (PR 401). Then the
  owner's decision: **on for new clusters only**. `patroni.yml` still renders no
  `failsafe_mode`; a separate fragment, `bootstrap-failsafe.yml` in the configuration
  directory, carries `bootstrap.dcs.failsafe_mode: true`. Patroni reads `bootstrap.dcs` only
  when it initialises a cluster, and the builtin writes the fragment only on a member whose
  data directory is absent or empty (`Patroni.newClusterDefaults`), so an existing member's
  files, unit and DCS are untouched. A cluster wiped entirely (every data directory and the
  DCS) counts as new, and gets it again. A declaration opts a new cluster out with
  `PatroniConfig.pat_failsafe_at_bootstrap = False` (the control plane's optional
  `cluster_failsafe_at_bootstrap: false`): the fragment's node is then left out of the graph.
  Either way a cluster changes it afterwards with
  `ClusterConfig.failsafeMode`. Both modes were observed at Layer 2 in
  `Test/PatroniQuorumSpec.hs`.*
- **REST API authentication:** Patroni's unsafe endpoints (`/switchover`,
  `PATCH /config`, `/restart`) need `restapi.authentication`. The
  credentials come in as a pre-provisioned file.
- **Which etcd API:** Patroni's `etcd3:` section, the v3 API, is the only
  sensible one with current etcd. Say so in the builtin and do not offer v2.
