# A Patroni cluster: salmon provisions, Patroni decides

Three or more machines, one Postgres cluster, and nobody who has to be awake
for a failover. Patroni holds the leader key in etcd and decides who leads;
salmon installs and configures etcd, Patroni, HAProxy and the archive, makes
databases and roles through whichever member leads, and otherwise keeps out of
the way. This is `Salmon.Builtin.Nodes.Patroni` and the nodes beside it, and
the `cp_patroni` shape of `salmon-control-plane`, which puts them together.

If you want the design argument rather than the instructions, read
[`specs/pg-patroni.md`](../specs/pg-patroni.md). This file is about using what
it describes. Each section ends with what was actually run, from
[`module-notes.md`](module-notes.md), which has the details.

## What it is for, and what it is not

**It is for** a Postgres that must keep accepting writes when a machine dies,
without an operator choosing the survivor. Deciding that a machine is dead
needs consensus, consensus needs three voters, and etcd is the voter.

**It is not** [the Postgres pair](postgres-pair.md). The pair is two machines
whose primary is a sentence an operator edits; it never fails over by itself.
That is the tier for test harnesses, disaster drills and low-SLA services. A
Patroni cluster is the tier for real traffic. `salmon-control-plane` takes
either as its database tier (`cp_pair` or `cp_patroni`, never both).

## Who owns what

The chain of ownership is **salmon → systemd → Patroni → Postgres**.

| Salmon | Patroni |
|---|---|
| installs Patroni, renders `patroni.yml`, writes and supervises the `patroni.service` unit | runs Postgres: `initdb`, start, stop, restart, promote, demote |
| masks Debian's `postgresql@V-CLUSTER` unit, so nothing else starts the data directory | creates replicas (base backup, or from the archive), manages their slots |
| states the cluster-wide settings it wants (`PATCH /config`) | applies them, reporting `pending_restart` where a restart is needed |
| restarts members with a pending restart, replicas first, through Patroni's REST API | does the restart, and refuses to restart a leader asked as a replica |
| makes databases and roles, **through the leader** | holds the leader key: the only answer to "who is primary" |
| configures the archive and the backups | uses the archive to rebuild replicas |

What follows from it, in the code:

- Salmon's supervision stops at the Patroni unit. A member's graph has no node
  that starts, stops or promotes Postgres, so under `run serve` nothing salmon
  tends is the postmaster. The unit has `KillMode=process`: restarting Patroni
  does not take Postgres down with it.
- Debian's `postgresql-V` package creates and starts a `V/main` cluster on
  install, whose data directory Patroni would then adopt.
  `salmon-control-plane` installs the packages after a postgresql-common
  drop-in (`create_main_cluster = false`). A machine where that already
  happened keeps its `V/main`: salmon removes no data directory, so drop it by
  hand. (The drop-in's effect was read from postgresql-common's documentation,
  not observed.)

## The rules

These are what every Patroni node in salmon is written to, and what to keep
if you write another.

**Nothing names a primary.** Which member leads appears in no directive,
`ref`, `help`, `notes` or rendered file. Every member renders the same
`patroni.yml` apart from its name and addresses. HAProxy lists every member
under every listener, and only the health-check path differs. A routed admin
lists every member and lets libpq find the writable one. A declared primary
would be stale after the first automatic failover, and the next `run up` would
try to correct it. The one exception is opt-in and separate: a
[preferred leader](#preferred-leader).

**Nothing decides a machine is dead.** A member's `check` reports its role and
never judges it: a replica is as healthy as a leader, and a member in a
transitional state (`starting`, `restarting`, ...) is `Unknown`, which under
`run serve` restarts nothing.

**Builtins that must not run on a member.** They are the ones that would make
salmon a second owner of Postgres:

| Builtin | Instead |
|---|---|
| `createCluster`, `pgLocalCluster` | Patroni's bootstrap on the first member, replica creation on the others |
| anything that runs `pg_ctlcluster` (`PgCtl`'s `StartCluster`, `StopCluster`, `RestartCluster`, `PromoteCluster`) | nothing; `patronictl` if an operator must |
| `alterSystemSet`, `reloadConf` | the cluster config node (`ClusterConfig`); `ALTER SYSTEM` reaches one member and Patroni may overwrite it |
| `hbaLine`, `allowReplicationFrom`, `allowClientCertFrom` | `pat_pg_hba`, which Patroni writes on every member |
| `primaryReplicationSetup`, `standbyReplicationSetup`, `replicationSlot` | Patroni |

`database`, `user`, `group`, `grant`, templates, clones and migrations still
apply, **as long as they reach the leader**. Run with `sudo -u postgres psql`
on a replica, `CREATE DATABASE` fails as a read-only transaction. Either route
them (a routed admin, see [Routing](#routing)) or gate them on recovery, as
`salmon-control-plane` does for its roles.

**A `run up` after a failover changes nothing.** This is scenario T3 in the
spec, and the rule the others serve. After Patroni moves the leader, rerunning
every declaration must restart nothing, write no configuration and move no
role. It runs at Layer 2 and Layer 3 (see
[What is tested](#what-is-tested-and-what-that-is-worth)).

## The pieces

| Module | Node(s) | Does |
|---|---|---|
| `Nodes/Etcd.hs` | `etcdMember`, `etcdJoinMember` | an etcd member: config, unit, a health and membership check; a seed guard (`initial-cluster-state: new` only when no member answers) and a join phase (`etcdctl member add`, then start with `existing`) |
| `Nodes/Patroni.hs` | `patroniMember` | one member: `patroni.yml`, the credentials fragment's ownership, Debian's cluster unit masked, the unit, a check on the REST API |
| `Nodes/Patroni/ClusterConfig.hs` | `clusterConfig` | the declared DCS keys (`GET`/`PATCH /config`), then the restarts they leave pending |
| `Nodes/Patroni/RollingMaintenance.hs` | `rollingMaintenance` | restart members that need it: replicas one at a time, then a switchover, then the old leader |
| `Nodes/Patroni/PreferredLeader.hs` | `preferredLeader` | opt-in: move the leader to a named member |
| `Nodes/PgBackRest.hs` | `configuration`, `stanza`, `firstBackup`, `scheduledBackup`, `restoredCluster`, `patroniArchive` | the continuous archive: PITR, and Patroni's replica method |
| `Nodes/Haproxy.hs` | `setup` (`patroniRouter`) | HAProxy routing to whichever member passes `/primary` (or `/replica`) |
| `Nodes/Postgres/MultiHost.hs`, `Nodes/Postgres/Remote.hs` | `leader`, `routedAdmin` | libpq multi-host connection strings, for admin nodes that must reach the leader |
| `Nodes/PgBouncer.hs` | `leaderUpstream`, `leaderUpstreamInOrder` | a bouncer whose upstream is a HAProxy `/primary` listener |
| `Nodes/CronTask.hs` | `gatedCrontask` | a cron job that runs on exactly one member |
| `salmon-apps/src/ControlPlane/Patroni/` | the `cp_patroni` declaration | all of the above but etcd, from one JSON file |

Each builtin with a web UI card has a page under
[`resources/builtins/`](builtins/README.md) (`patroni-member`,
`patroni-preferred-leader`, `haproxy-service`, the `pgbackrest-*` pages).

## Turning up a cluster with `salmon-control-plane`

One JSON declaration with a `cp_patroni` key gives the cluster, HAProxy boxes,
PgBouncer machines, the application instances, nginx load balancers and an
optional Cloud DNS fan-out. The path of a connection is: application → its
bouncer → a HAProxy box → whichever member answers `GET /primary`.

```
salmon-control-plane config --file deployment.json | salmon-control-plane run tree
salmon-control-plane config --file deployment.json | salmon-control-plane run up
```

`config` reads the declaration, derives the directive and refuses with every
problem it finds before printing anything a `run up` could act on. `run up`
runs on the commanding machine and calls the same binary on each machine over
ssh (a "self-call") with that machine's part of the directive. `run tree` of
the fixture below starts:

```
control-plane-patroni (n955520845524311823) the deployment prod, on the Patroni cluster prod-db
  <- control-plane-patroni-member
  <- control-plane-patroni-member
  <- control-plane-patroni-member
  <- control-plane-patroni-haproxy
  <- control-plane-patroni-haproxy
  <- control-plane-patroni-bouncer
  <- control-plane-patroni-bouncer
  <- app-instance
  <- app-instance
  <- control-plane-lb
control-plane-patroni-member (1884011211118028445) Patroni member pg1 of prod-db on admin@10.0.0.1
  <- ssh:call
```

and one member's own part, the directive `pg1` is called with, declares
(abridged: edges, node ids and the apt nodes left out):

```
patroni-cluster-applications  applications of prod-db on member pg1 (made only where not in recovery)
patroni-member                a Patroni cluster member, answering on its REST API
patroni-packages              Debian packages for a Patroni member: patroni postgresql-16 python3-etcd
file-contents                 writes /etc/postgresql-common/createcluster.d/salmon-patroni.conf with some contents
file-contents                 writes /etc/patroni/patroni.yml with some contents
file-ownership                owns /etc/patroni/secrets.yml
systemd-masked-unit           masks postgresql@16-main.service so that nothing can start it
patroni-pg-conf-seed          a postgresql.conf for Patroni to build on, in /etc/postgresql/16/main
patroni-new-cluster-defaults  failsafe_mode on at bootstrap, for a cluster that does not exist yet: /etc/patroni/bootstrap-failsafe.yml
file-contents                 writes /etc/systemd/system/patroni.service with some contents
```

Nothing in either names a leader.

The cluster part of a declaration (from
`salmon-apps/test/fixtures/control-plane-patroni-declaration.json`, which also
declares `cp_bouncers`, `cp_apps`, `cp_lb` and the passfile directories):

```json
"cp_patroni": {
  "cluster_scope": "prod-db",
  "cluster_etcd_hosts": ["10.0.0.9:2379"],
  "cluster_pg_version": "16",
  "cluster_secrets_file": "/etc/patroni/secrets.yml",
  "cluster_pg_hba": [
    "local all postgres peer",
    "host replication replicator 10.0.0.0/24 scram-sha-256",
    "host all postgres 10.0.0.0/24 scram-sha-256"
  ],
  "cluster_members": [
    {"cm_name": "pg1", "cm_ssh_user": "admin", "cm_ssh_host": "10.0.0.1"},
    {"cm_name": "pg2", "cm_ssh_user": "admin", "cm_ssh_host": "10.0.0.2"},
    {"cm_name": "pg3", "cm_ssh_user": "admin", "cm_ssh_host": "10.0.0.3"}
  ]
},
"cp_haproxy_boxes": [
  {"hb_name": "haproxy-a", "hb_ssh_user": "admin", "hb_ssh_host": "10.0.0.6"},
  {"hb_name": "haproxy-b", "hb_ssh_user": "admin", "hb_ssh_host": "10.0.0.7"}
]
```

The optional keys and their defaults are documented field by field in
`ControlPlane.Patroni.Seed`. The ones an operator usually reaches for:
`cluster_namespace` (`/service/`), `cluster_pg_port` (5432),
`cluster_rest_port` (8008), `cluster_config_dir` (`/etc/patroni`),
`cluster_bootstrap_parameters`, `cluster_packages` (`postgresql-V` and
`python3-etcd`, besides `patroni`), `cm_address` (when the members reach each
other at another address than the ssh one), `hb_listen_port` (5000, the same
on every box), `pb_haproxy` (the box a bouncer tries first).

What each machine runs:

- **A member**: the packages, `patroniMember`, then the applications' roles
  and databases. That last node runs its statements only if this member
  answers `pg_is_in_recovery() = f` when the node runs, and does nothing (and
  succeeds) on a replica, so whichever member leads at the time makes them.
  Each role gets a `pg_hba.conf` line per HAProxy box, appended to
  `cluster_pg_hba`, which must hold `local all postgres peer`.
- **A HAProxy box**: `Haproxy.setup`, one listener on every address asking
  every member's `/primary`. Every box renders the same file apart from its
  name and port. A failover changes no file.
- **A bouncer machine**: PgBouncer, every application's database routed
  through every box (`host=A,B ... load_balance_hosts=disable`), in an order
  of the bouncer's own (its `pb_haproxy` first, then by hash), so a box that is
  down is skipped. Needs PgBouncer 1.24.0 or later, checked on the machine
  before the unit starts (Debian trixie's passes; bookworm's does not).

Order: each instance after every member's call and its own bouncer's; each
bouncer after the box it tries first. Members and boxes wait for nothing.

### What it needs first

Like every salmon recipe, it moves no secret and starts nothing it does not
declare:

- **etcd, already running**, v3 API, plain HTTP, at `cluster_etcd_hosts`.
  `salmon-control-plane` does not deploy etcd. The `Etcd` builtin exists (with
  TLS); a binary of your own can declare it.
- On every member, **Patroni's credentials fragment** at
  `cluster_secrets_file`, inside the configuration directory: a YAML fragment
  with `postgresql.authentication` and `restapi.authentication`. Patroni loads every `*.yml` in the directory; the
  builtin only sets its owner and mode (`postgres`, `0600`) and restarts the
  unit when it changes.
- Each application role's `.pgpass` at `cp_member_passfile_dir/ROLE.pgpass` on
  every member and at `cp_app_passfile_dir/ROLE.pgpass` on the application
  machines, and each role's password as a plain file at
  `cp_bouncer_password_dir/ROLE` on every bouncer (read verbatim: a trailing
  newline is part of the password).
- On every machine, a login with passwordless sudo.

Machine addresses may be left to Terraform's outputs (`cp_terraform`, see
"`cp_terraform` for a Patroni declaration" in the module notes).

### Opt-ins on the declaration

Each is absent by default, and absent renders exactly what it did before it
existed, so turning one on is a decision and leaving it off restarts nothing.

| Key | Adds |
|---|---|
| `cluster_live_settings` | the declared settings applied to the running cluster too, not only at bootstrap (see [Settings after bootstrap](#settings-after-bootstrap)) |
| `cluster_failsafe_at_bootstrap: false` | a new cluster bootstraps with `failsafe_mode` off (see [`failsafe_mode`](#failsafe_mode)) |
| `cp_replicas` | a second listener on every box for `/replica` (or `/replica?lag=N`), a `DATABASE_replica` alias on every bouncer, and a read-only connection string for the applications listed in `rep_apps`. No fallback to the leader: with no replica passing the check, the alias's connections fail |
| `cp_monitoring` | node_exporter on every machine of the tier, HAProxy's exporter on every box, and a `file_sd_configs` file of scrape targets (see [Monitoring](#monitoring)) |

**Run:** Layer 0 only for this binary on the Patroni shape (`Test.ControlPlanePatroniSpec`,
`Test.ControlPlanePatroniMonitoringSpec`, `Test.ControlPlaneTerraformSpec`): the derivation, the rendered
`patroni.yml`, `haproxy.cfg` and `pgbouncer.ini`, every refusal, the folded deployment. By hand: `config` and
`run tree` of the fixture; the rendered `haproxy.cfg` passed `haproxy -c`; the rendered `pgbouncer.ini` loaded
under PgBouncer with no upstream; the replica listener and the monitoring files against stand-ins under podman.
**Not run: anything on a machine.** No member, box or bouncer target has run, no etcd or Patroni was started
from these files, no application reached a leader through a bouncer and a box, and nothing was failed over
through this binary. The builtins it composes were run elsewhere; see the table at the end.

## Building your own

A binary of your own composes the same builtins. What to keep in mind:

- **`patroniMember`** needs the data directory **absent** so that Patroni can
  `initdb` or clone it. It uses postgresql-common's layout
  (`/var/lib/postgresql/V/CLUSTER`, configuration in `/etc/postgresql/V/CLUSTER`)
  but does not run `pg_createcluster`. Its `down` stops the unit and leaves the
  data directory.
- **`etcdMember`** seeds a new etcd cluster only when no declared member
  answers; a member added later is `etcdJoinMember`. Two things to know before
  adding a member to a running cluster, both pinned in `Test/PatroniJoinSpec.hs`
  and not fixed: declaring the newcomer changes every running member's
  `etcd.yml` (`initial-cluster`, which etcd ignores once bootstrapped), and the
  unit watches that file, so redeclaring the running members restarts their
  etcd; and the same goes for Patroni's `pat_etcd_hosts`. Leaving their
  declarations alone instead makes their checks fail on the newcomer.
- **Admin nodes** (`database`, `user`, templates, clones) go through
  a routed admin, `Remote.routedAdmin (MultiHost.leader members) connstring`,
  not `sudo -u postgres` on a machine.
- **Several clusters can share one etcd**, each under its own `scope` and
  `namespace`.

## Settings after bootstrap

`patroni.yml`'s `bootstrap.dcs` (where `pat_bootstrap_parameters` go) is read
once, when the cluster is first made. After that the parameters live in etcd,
and a changed `patroni.yml` changes nothing on a running cluster. The
replacement for `ALTER SYSTEM` is `ClusterConfig.clusterConfig`, three nodes:

1. `patroni-cluster-config-patch`: compares **only the declared keys** in
   `GET /config` (so other keys are left to `patronictl edit-config` or other
   declarations), and on a difference sends one `PATCH /config` to the first
   member that answers, waits `loop_wait` + 2 s, and reads it back.
2. `RollingMaintenance`, for the members that now report `pending_restart`
   (see below).
3. `patroni-cluster-config`: the keys in place **and** no member pending a
   restart.

Settings are `parameter "work_mem" "64MB"`, `dcsKey "synchronous_mode" (Bool True)`,
`failsafeMode True`, `absent [...]`. Values are in `notes`: do not declare a
secret here. A **decrease** of `max_connections`, `max_prepared_transactions`,
`max_locks_per_transaction`, `max_worker_processes` or `max_wal_senders` is
refused with nothing sent: a standby refuses to start below the primary's
value, so the leader would have to restart first, in place, and nothing here
does that. The operator restarts the leader by hand.

In `salmon-control-plane`, `cluster_live_settings` puts this node in the
deployment, run **on the commanding machine** against each member's REST API,
after every member's call, owning each key of the profile's settings and of
`cluster_bootstrap_parameters` at the value the cluster bootstraps with.
`live_rest_credentials_file` is a `user:password` file on the commanding
machine for `restapi.authentication`, read at `up` time.

**Run:** Layer 0 (`Test/PatroniClusterConfigSpec.hs`), and **Layer 2, T4 on a real Patroni** (two members and
one etcd in a podman container): a restart-only `shared_buffers` and an increase of `max_connections` patched,
the replica restarted before the leader, the leader moved by a switchover, a second `run up` restarting
nothing, a decrease refused. **Not run:** T4 on the three VMs, `restapi.authentication`, `run serve`, a real
`--maintenance-window`, and the control plane's node against a cluster its member targets made.

## Rolling maintenance

`RollingMaintenance.rollingMaintenance` restarts every member that needs it:
one reporting `pending_restart`, or one whose running `server_version` is
below `rm_server_version` (a Postgres minor update that was installed but not
yet restarted into). The order is the safety:

1. `patroni-rolling-replicas`: replicas, one at a time
   (`POST /restart {"role":"replica"}`, so Patroni itself refuses if the member
   leads by then);
2. `patroni-rolling-leader`: a switchover away from the leader to an
   up-to-date candidate (the policy of the [preferred leader](#preferred-leader)),
   then the old leader, now a replica.

Each pass re-observes the whole cluster and takes one step; there is no
progress file, so a run killed halfway is continued by the next. Any doubt (a
member unreadable, unhealthy, undeclared or under another scope, no leader, a
`standby_leader`) holds with nothing sent, and with no safe candidate the
leader is left alone.

The leader node is marked **disruptive**: run with
`--maintenance-window [DAY:]HH:MM-HH:MM[@UTC|@+HH:MM]` (repeatable, on
`run up` and on `run serve`), and outside every window the switchover and the old leader's
restart are held (a `Skip`, reported on stderr, not a failure). **With no
`--maintenance-window` on the command line, nothing is held**: the leader is
switched over on the same pass. `--override-window` ignores the windows.

A Patroni package upgrade is not seen: restarting Postgres does not restart
Patroni.

**Run:** Layer 0 (the step function, a simulated run, a run killed after every step) and against in-process
fakes of the REST API (`Test/PatroniRollingMaintenanceSpec.hs`); its `/restart` and `/switchover` calls first
ran against a real Patroni through T4 (above). **Not run:** the `rm_server_version` path against a real
Patroni, the three-VM harness, a rolling maintenance under `run serve`.

## Preferred leader

`PreferredLeader.preferredLeader` is the one node that names a member, and it
is opt-in on purpose. Its check asks `GET /leader` on the preferred member;
otherwise its `up` sends `POST /switchover` and waits for it to lead.

The target must be eligible: with `synchronous_mode` on, only a synchronous
standby (salmon waits for one rather than falling back to an asynchronous
member, which may lack acknowledged writes); otherwise a member that is
`running`, `streaming` or `in archive recovery`; never a `nofailover` member.
An ineligible target is `Unknown` and nothing is sent. Its `ref` is the scope
alone, so two preferences for one cluster collide as `Conflicting`.

**Think before declaring it under `run serve` with supervision on:** after
every automatic failover it moves the leader back as soon as the preferred
member is healthy. That is sometimes what is wanted (a bigger machine, a
preferred site) and sometimes a flap. The default is no preference.

**Run:** Layer 0 and against an in-process fake of the REST API (`Test/PatroniPreferredLeaderSpec.hs`).
**Never run against a real Patroni**: Patroni 4's exact `/cluster` fields, `/leader` codes and `/switchover`
authentication are from its documentation.

## Backups and the archive

`SreBox.PostgresBackup` is `pg_dump`: no point-in-time recovery, and of no use
to Patroni. The archive is pgBackRest (`Nodes/PgBackRest.hs`):

- **The repository must be one every member reads** (a shared mount, or S3):
  a replica is built from an archive it can reach.
- `PgBackRest.patroniArchive` is what `pat_archive` takes:
  `create_replica_methods: [pgbackrest, basebackup]`, a `restore_command`,
  and `archive_mode`/`archive_command` as *local* parameters in
  `patroni.yml`. `archive_mode` is restart-only: declared on an existing
  cluster it shows as `pending_restart`, for the cluster config node's
  restarts.
- `stanza` and `firstBackup` check the *repository*, which any member can
  read, but their `up` succeeds only on whichever member leads at that moment;
  on the others it fails until the leader has done it. No directive names it.
- `scheduledBackup`'s script gates itself on Patroni's `/primary` (a backup
  from a standby needs `backup-standby` and a second pg host, not rendered).
- `restoredCluster` never passes `--delta` or `--force`, so pgBackRest itself
  refuses a data directory that holds anything.
- Point-in-time recovery of a whole Patroni cluster is a custom bootstrap of a
  *new* scope (`patroniArchiveRecovering`). Rendered; **never run**.

Bucket keys and the cipher passphrase are a pre-provisioned `*.conf` fragment
that the builtin only owns.

**Jobs on exactly one member.** A cron job declared on every member would run
on every member. `Patroni.dedicatedMember "JOB"` tags one member `nofailover`
plus a custom tag, and `CronTask.gatedCrontask ... (Gate (memberGateUrl cfg (dedicatedGate "JOB")))`
prefixes the cron line with a `curl` to that member's own
`/replica?tag_JOB=true`; `OnLeader` asks `/primary` instead, for a job that
must write. A closed gate exits 0; a gate that cannot be asked fails the run,
so cron reports it. A `nofailover` member is never elected, so it stays a
replica across failovers of the others. Do not also tag it `noloadbalance`:
`/replica` answers 503 on such a member.

**Run:** pgBackRest at Layer 2 (`Test/PgBackRestSpec.hs`: PITR to a timestamp on a plain cluster; a second
Patroni member made by pgBackRest) and Layer 3 (`Test/PatroniArchiveVmsSpec.hs`, T7's replica-from-archive
half on the three VMs, the repository *copied* between guests in place of a shared mount); T7 with etcd's join
phase at Layer 2 (`Test/PatroniJoinSpec.hs`). The gates against a real Patroni 4.0.7 in a container, each
opening on exactly one member. **Not run:** S3, the filesystem nodes themselves, the gated line under a real
cron daemon or across a failover, a whole-cluster PITR.

## Routing

Two ways to reach the leader, both naming every member and none as primary:

- **HAProxy** (`Haproxy.setup`, `patroniRouter`: 5000 for `/primary`, 5001
  for `/replica`). Every member is under every listener, so the file is the
  same text before and after a failover, and HAProxy's checks move the traffic
  with no reload. `on-marked-down shutdown-sessions` closes a demoted leader's
  sessions so its clients reconnect. Changing the member *set* rewrites the
  file and restarts HAProxy (connections dropped; no graceful reload). No TLS.
- **libpq multi-host strings** (`MultiHost.leader`,
  `target_session_attrs=read-write`), for admin nodes and libpq clients. Only
  at connect time: a session open on a demoted leader stays there.

**PgBouncer cannot do the second.** It refuses `target_session_attrs` and
round-robins a host list with no role check, which would send writes to
replicas. A bouncer's upstream is a HAProxy `/primary` listener
(`PgBouncer.leaderUpstream`, which refuses any other), or several boxes in
order (`leaderUpstreamInOrder`, what `salmon-control-plane` renders).

**A partitioned old leader passes `/primary` for about a minute.** Measured in
T2 (no HAProxy in it): a leader cut off from etcd stopped accepting writes
18-20 s after the cut, but its REST API said `primary` until about 71 s after
it, because Patroni's demotion on DCS loss is a fast shutdown that waits on the
walsender to the replica it can no longer reach (`wal_sender_timeout`, 60 s).
During that window a `/primary` listener can still send connections to it,
where they fail. There was no dual write. Nothing is rendered differently for
it.

**Run:** HAProxy's rendering at Layer 0 (`Test/HaproxySpec.hs`); multi-host strings at Layer 0 and on two
containers swapping read-only roles (Layer 2); the routed admin across a real failover in T6 (Layer 2);
`leaderUpstreamInOrder` with two TCP forwarders standing in for boxes (Layer 2). **Not run: HAProxy in front
of a real Patroni across a failover.** None of T1, T2 or T6 has HAProxy in it.

## `failsafe_mode`

With `failsafe_mode` on, a leader that loses etcd keeps writing while it can
reach every member; with it off (Patroni's default) it demotes itself and the
cluster is read-only until etcd is back. **Salmon turns it on for new clusters
only**: a fragment `bootstrap-failsafe.yml` beside `patroni.yml` carries
`bootstrap.dcs.failsafe_mode: true`, written only on a member whose data
directory is absent or empty. An existing member gets nothing written and
nothing restarted. A cluster wiped entirely (every data directory and the DCS)
counts as new and gets it again.

To start a new cluster with it off: `pat_failsafe_at_bootstrap = False`
(`cluster_failsafe_at_bootstrap: false` in the declaration). To change it on a
running cluster: `ClusterConfig.failsafeMode`, a DCS key Patroni applies with
no restart.

**Run:** both modes at Layer 2 (`Test/PatroniQuorumSpec.hs`, T5: two of three etcd members stopped; with it off
no member took a write after 60 s; with it on the leader kept taking writes for the 90 s observed, and stopped
once the replica's Patroni stopped answering). **Not run:** etcd over TLS, `restapi.authentication`, three or more Patroni members, a
network partition rather than a stopped process, Layer 3.

## Monitoring

There is no collector, alert rule or dashboard in salmon. What there is, with
`cp_monitoring` in a declaration:

- Patroni's own `GET /metrics` on every member's REST API (whether Postgres
  runs, `patroni_primary`/`patroni_replica`, WAL positions from which lag is a
  difference, `patroni_pending_restart`, `patroni_failsafe_mode_is_active`).
  No label names a leader.
- HAProxy's exporter on every box (`mon_haproxy_port`, 8404): how many members
  pass each listener's check.
- node_exporter on every member, box and bouncer, with the `patroni`,
  `haproxy` and `pgbouncer` units in its systemd collector. PgBouncer itself
  exports nothing (that would need a stats login).
- A `file_sd_configs` file at `mon_targets_file`, written **on the commanding
  machine** by `run up`. Getting it to Prometheus is yours: run `run up` where
  Prometheus runs, or copy the file.

Without the control plane, `Nodes/Monitoring.hs` gives the agent and the
targets file, and `haproxy_prometheus` the box's exporter.

Without monitoring, what tells you a member is wrong is its node's `check`
under `run serve` (`/health` and `/patroni`), and the cluster config node's
check for pending restarts.

**Run:** Layer 0; once by hand under podman (one Patroni member, etcd, HAProxy, node_exporter and Prometheus
reading the written file: all five targets up). **Not run:** any target on a machine, a replica's lag, Layer 3.

## What is tested, and what that is worth

The spec's scenarios, each a cause rather than a feature:

| # | Scenario | Layer 2 (podman) | Layer 3 (three qemu VMs) |
|---|---|---|---|
| T1 | kill the leader's machine: a new leader, writes resume on it, the old one rejoins as a replica | run (`Test/PatroniFailoverSpec.hs`; about 28 s to a new leader) | **run once** (2026-12-19; 34.3 s) |
| T2 | partition the leader: it demotes itself, never two members accepting writes | run twice (`Test/PatroniPartitionSpec.hs`) | written, never run |
| T3 | after T1, `run up` again: nothing changes | run | **run once**, with T1 |
| T4 | a restart-only parameter: replicas restart first, `pending_restart` clears | run (`Test/PatroniClusterConfigSpec.hs`) | not run |
| T5 | lose etcd quorum, with `failsafe_mode` off and on | run (`Test/PatroniQuorumSpec.hs`) | written, never run |
| T6 | databases, templates and clones through the routed endpoint, across a failover | run, with T2 | written, never run |
| T7 | add a member: etcd's join phase, a replica from the archive | run (`Test/PatroniJoinSpec.hs`) | the archive half run (`Test/PatroniArchiveVmsSpec.hs`); with the join, written, never run |

What those runs are and are not worth:

- **No binary has run `patroniMember`'s graph on a machine.** The Layer 2
  labs start Patroni by hand in containers without systemd, from
  `renderPatroni`'s output; T3 asserts what the member graph's `up` would
  find (each `patroni.yml` byte for byte, every check `Success`), not that it
  ran. At Layer 3 the members are a `patroni.service` rendered from the
  builtin's `unitConfig`.
- **HAProxy is in none of them.** "Writes through HAProxy resume" is checked
  on the new leader directly.
- `restapi.authentication` is exercised only against in-process fakes.
- The preferred leader and the rolling maintenance's version path have never
  met a real Patroni.
- `salmon-control-plane`'s Patroni shape is Layer 0 only.

Every builtin above is also covered at Layer 0 (rendered files, parsers, the
pure decisions, QuickCheck properties). The per-scenario details, timings and
findings are under "`Nodes/Patroni.hs`" and the `cp_patroni` sections of
[`module-notes.md`](module-notes.md).
