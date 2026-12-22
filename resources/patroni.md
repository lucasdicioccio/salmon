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
| installs Patroni, renders `patroni.yml`, writes and supervises the `patroni.service` unit, reloads Patroni when `patroni.yml` changes | runs Postgres: `initdb`, start, stop, restart, promote, demote |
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
- **A changed `patroni.yml` is a reload, never a restart.** Patroni does not
  re-read its file by itself, and the unit watches only the credentials
  fragment. The node `patroni-config-reload`, between the unit and
  `patroni-member`, sends `SIGHUP` to Patroni's main process (not to Postgres)
  when the file changed after Patroni's current start, and records the file's
  hash in `.patroni.yml.reloaded` beside it once Patroni has applied the
  reload. Patroni then rewrites `pg_hba.conf`/`postgresql.conf` and reloads
  Postgres; a parameter Postgres takes only at start is left as
  `pending_restart`, for the [cluster config node](#settings-after-bootstrap)
  or the operator. Nothing switches over. The node waits (at most a minute)
  until Patroni has rewritten `postgresql.conf`, which it does on every reload,
  then says in one report line how long that took and which parameters, by
  name, are `pending_restart`; a reload not applied in time fails the node and
  the next pass signals again. A reload does **not** apply `etcd3` hosts or TLS
  paths: Patroni 4.0.7 builds its etcd client once, at start, and its reload
  takes only the etcd user name and password (`dcs/etcd.py`). Such a change is
  applied by **a rolling restart of Patroni** (`patroni-start-settings-restart`,
  the owner's answer on PR 453), and only when the `etcd3` section actually
  changed under the running Patroni: the file node records the section Patroni
  started with before it rewrites `patroni.yml`, and a member with no such
  record is left alone. A replica restarts itself (`systemctl restart
  patroni.service`) once every member is healthy; the leader waits until every
  replica's Postgres has started since the leader's own `patroni.yml` changed
  (or, after it held once for that change, since its Patroni started: a
  replica whose call came first), asks Patroni for a
  switchover (the preferred-leader node's request), then restarts as a
  replica. One member at a time, nothing named leader, nothing decided dead;
  a hold of five minutes (one minute when the leader waits for replicas whose
  calls have not run yet, as under a sequential `run up`) fails the member's
  call with nothing restarted, and the next pass goes on. With
  `restapi.authentication`, the leader's switchover needs a member-side
  credentials file (`patroniMemberWith`'s `mo_rest_credentials_file`), which
  the control plane does not pass yet: there it is refused and says so. While
  it runs, Patroni follows etcd's own member list, so a member added to etcd
  needs no Patroni change.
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
| `Nodes/Patroni.hs` | `patroniMember` | one member: `patroni.yml`, the credentials fragment's ownership, Debian's cluster unit masked, the unit, a reload when `patroni.yml` changes, a check on the REST API |
| `Nodes/Patroni/ClusterConfig.hs` | `clusterConfig` | the declared DCS keys (`GET`/`PATCH /config`), then the restarts they leave pending |
| `Nodes/Patroni/RollingMaintenance.hs` | `rollingMaintenance` | restart members that need it: replicas one at a time, then a switchover, then the old leader |
| `Nodes/Patroni/PreferredLeader.hs` | `preferredLeader` | opt-in: move the leader to a named member |
| `Nodes/PgBackRest.hs` | `configuration`, `stanza`, `firstBackup`, `scheduledBackup`, `restoredCluster`, `patroniArchive` | the continuous archive: PITR, and Patroni's replica method |
| `Nodes/Haproxy.hs` | `setup` (`patroniRouter`) | HAProxy routing to whichever member passes `/primary` (or `/replica`) |
| `Nodes/Postgres/MultiHost.hs`, `Nodes/Postgres/Remote.hs` | `leader`, `routedAdmin` | libpq multi-host connection strings, for admin nodes that must reach the leader |
| `Nodes/PgBouncer.hs` | `leaderUpstream`, `leaderUpstreamInOrder` | a bouncer whose upstream is a HAProxy `/primary` listener |
| `Nodes/Monitoring.hs`, `Nodes/PgBouncer/Exporter.hs` | `nodeExporter`, `pgbouncerExporter`, scrape targets | metrics agents and Prometheus `file_sd_configs` targets (see [Monitoring](#monitoring)) |
| `Nodes/CronTask.hs` | `gatedCrontask` | a cron job that runs on exactly one member |
| `salmon-apps/src/ControlPlane/Patroni/` | the `cp_patroni` declaration | all of the above from one JSON file; etcd only with `cp_etcd` |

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
the fixture below starts (node ids left out):

```
control-plane-patroni (…) the deployment prod, on the Patroni cluster prod-db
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
control-plane-patroni-member (…) Patroni member pg1 of prod-db on admin@10.0.0.1
  <- ssh:call
```

and one member's own part, the directive `pg1` is called with, declares
(abridged: edges, node ids and the apt nodes left out):

```
patroni-cluster-applications  applications of prod-db on member pg1 (made only where not in recovery)
patroni-member                a Patroni cluster member, answering on its REST API
patroni-config-reload         reloads Patroni (never restarts it) when /etc/patroni/patroni.yml changed after Patroni read it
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
    "host all postgres 10.0.0.0/24 scram-sha-256",
    "host replication all 127.0.0.1/32 scram-sha-256"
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
  `cluster_pg_hba`, which must hold `local all postgres peer` **and a local
  replication line for Patroni**, e.g. `host replication all 127.0.0.1/32
  scram-sha-256` (any `host`/`hostnossl` replication line from `127.0.0.1/32`,
  `127.0.0.0/8` or `samehost`): without it Patroni on a replica cannot read
  its own timeline over its local replication connection, and `/cluster`
  shows none for it. `config` refuses a declaration without one and names the
  line to add (PR 449 added it silently; since PR 453 the declaration carries
  it). Declare it last to keep the directive PR 449 produced.
- **A HAProxy box**: `Haproxy.setup`, one listener on every address asking
  every member's `/primary`. Every box renders the same file apart from its
  name and port. A failover changes no file.
- **A bouncer machine**: PgBouncer, every application's database routed
  through every box (`host=A,B ... load_balance_hosts=disable`), in an order
  of the bouncer's own (its `pb_haproxy` first, then by hash), so a box that is
  down is skipped. Needs PgBouncer 1.24.0 or later, checked on the machine
  before the unit starts. Debian trixie's passes; bookworm's and Ubuntu
  24.04's do not, and there `pb_pgbouncer_from_pgdg: true` on the bouncer
  installs PgBouncer from PGDG's apt repository instead (the signing key is
  embedded in salmon and checked by fingerprint; a machine that already has
  another source for `apt.postgresql.org` is refused). After a failed server
  connection PgBouncer waits 15 s before trying the next box;
  `pb_server_login_retry` lowers that.

Order: each instance after every member's call and its own bouncer's; each
bouncer after the box it tries first. Members and boxes wait for nothing.

`config` warns on stderr when the bouncers' pools, all full, would exceed the
members' `max_connections` less the reserved slots: the pool sizes added up,
times the applications, plus the same again for those in `rep_apps`. The
directive is printed all the same.

### What it needs first

Like every salmon recipe, it moves no secret and starts nothing it does not
declare:

- **etcd**: either already running, v3 API, plain HTTP, at
  `cluster_etcd_hosts`, or deployed with the cluster by `cp_etcd` (see
  [below](#etcd-with-the-cluster-cp_etcd)), over TLS. With `cp_etcd`, every
  certificate and key is pre-provisioned too.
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
| `cp_etcd` | etcd deployed on machines of its own declaration, over TLS (see [below](#etcd-with-the-cluster-cp_etcd)) |
| `cp_replicas` | a second listener on every box for `/replica` (or `/replica?lag=N`), a `DATABASE_replica` alias on every bouncer, and a read-only connection string for the applications listed in `rep_apps`. No fallback to the leader by default: with no replica passing the check, the alias's connections fail. `rep_leader_fallback: true` asks `/read-only` instead, which the leader passes too, so the leader takes a share of the reads all along, not only as a last resort |
| `pb_pgbouncer_from_pgdg`, `pb_server_login_retry` | per bouncer: PgBouncer from PGDG, and a shorter wait before the next box (see above) |
| `cp_monitoring` | node_exporter on every machine of the tier, HAProxy's exporter on every box, and a `file_sd_configs` file of scrape targets; inside it, more opt-ins (see [Monitoring](#monitoring)) |

### etcd with the cluster: `cp_etcd`

With `cp_etcd`, `cluster_etcd_hosts` must be empty, and each entry of
`etcd_members` (`em_name`, `em_ssh_user`, `em_ssh_host`, optional `em_address`)
is a machine the binary calls to run the `Etcd` builtin with Debian's
`etcd-server`. TLS is not optional: `etcd_peer_tls` and `etcd_server_tls` name
the CA, certificate and key on every etcd machine, `etcd_patroni_tls` the
client certificate on every Patroni member. Salmon owns the key files and never
reads them. The CA must carry `keyUsage`: Patroni's Python client (3.13 and
later) refuses one without it.

- The etcd calls run one after another, founders first; every member's call
  waits for all of them. The data directory defaults to `/var/lib/etcd/salmon`,
  away from the instance Debian's package starts at installation.
- Patroni lists the founders only and learns the rest from etcd's member list,
  so adding an etcd member (one `em_join: true` newcomer per declaration)
  changes no `patroni.yml`. It does rewrite every running etcd member's
  `etcd.yml` (`initial-cluster`), so each restarts once, **rolling**: a member
  that is healthy restarts only when the other healthy members are a quorum
  without it, and its call returns only once it is healthy again, so the chain
  never has two members down. Each founder's call says so in its output
  ("restarting this running member: 2 other member(s) healthy, a quorum of 2
  of 3 kept without it", then "healthy again after its restart"); the
  newcomer is then added and started; Patroni sees nothing. With another
  member already down, the call holds for `etcd_ready_timeout_seconds` (120 s)
  and fails with "restart of a running member held", restarting nothing and
  blocking the rest of the chain: bring the member back and run again.
- Each restart of a healthy member holds an **etcd lock** for the cluster
  (`etcdctl lock salmon/etcd-rolling-restart/<token>`, a 30 s lease), so two
  drivers (two operators, two `serve`s) never restart two members at once: the
  second waits. If it cannot take the lock within `etcd_ready_timeout_seconds`,
  or `etcdctl lock` fails, the call fails with "restart of a running member
  held: the lock ... is held by another driver" (or etcdctl's error) and
  restarts nothing; a driver that crashed holding the lock frees it when its
  lease lapses, 30 s later.
- A cluster of **one or two** etcd members cannot keep a quorum through a
  restart: the restart goes ahead only when every other member is healthy,
  and the cluster has no quorum for the few seconds it takes (the owner's
  answer on PR 453).
- Nothing removes an etcd member, and nothing restarts etcd or Patroni when a
  certificate changes in place (same path).

**Run:** Layer 0, and once by hand at Layer 2 (Ubuntu 26.04 containers under systemd standing in for Debian,
the binary fed each machine's directive): three founders seeded, a Patroni member on TLS came up, a fourth
member joined under a writer with no failed write and Patroni's pid unchanged, a fifth "founder" beside the
running cluster refused by the seed guard. **Not run:** the ssh self-calls, `run down`, certificate rotation.
That Patroni takes changed etcd hosts or TLS paths only at its next start is read from its source.
**Layer 3 (2026-12-21)**: the builtin, through the control plane's etcd target fed
on each of the three VMs (not through the ssh self-calls): three members seeded; a change to every `etcd.yml`
restarted them one at a time, each healthy when its call returned, under a writer that saw 0 failed writes of
485; with one member stopped, the next restart was held and nothing restarted.

**Run (the control plane):** Layer 0 for the derivation, every refusal and the rendered files
(`Test.ControlPlanePatroni*Spec`, `Test.ControlPlaneTerraformSpec`). **Layer 3, end to end on three qemu
guests** (`Test.PatroniControlPlaneVmsSpec`, Debian 13: PostgreSQL 17, Patroni 4.0.7, PgBouncer 1.24.1,
HAProxy 3.0.11), several runs on 2026-12-20: the real `salmon-control-plane run up` from the host turned up
three members, two HAProxy boxes, a bouncer and an application whose client wrote through bouncer, box and
`/primary` about six times a second. A switchover with the preferred leader left about 8 s between
acknowledged writes; killing the leader's guest about 35-37 s; a second `run up` restarted and rewrote nothing
and failed no write; a `cluster_pg_hba` line added afterwards reached every member's `pg_hba.conf` through the
reload, with Postgres and Patroni not restarted. No acknowledged write was lost, doubled or served by a
non-leader. **Not run there:** etcd deployed by salmon (the test starts it), `restapi.authentication`, TLS
anywhere, `cp_monitoring`, `run serve`, a switchover by rolling maintenance, a killed HAProxy box.

## Building your own

A binary of your own composes the same builtins. What to keep in mind:

- **`patroniMember`** needs the data directory **absent** so that Patroni can
  `initdb` or clone it. It uses postgresql-common's layout
  (`/var/lib/postgresql/V/CLUSTER`, configuration in `/etc/postgresql/V/CLUSTER`)
  but does not run `pg_createcluster`. Its `down` stops the unit and leaves the
  data directory.
- **`etcdMember`** seeds a new etcd cluster only when no declared member
  answers; a member added later is `etcdJoinMember`. Two things to know before
  adding a member to a running cluster, both pinned in `Test/PatroniJoinSpec.hs`:
  declaring the newcomer changes every running member's `etcd.yml`
  (`initial-cluster`, which etcd ignores once bootstrapped), and the unit
  watches that file, so redeclaring the running members restarts their etcd
  once (the owner's decision); the builtin's quorum gate makes that restart
  rolling, and its etcd lock keeps two drivers from restarting two members
  at once; still call the members one after the other, as `cp_etcd`'s chain
  does. And a changed `pat_etcd_hosts` rewrites `patroni.yml`, which Patroni
  applies only at its next start: the member's start-settings node restarts
  Patroni for it, rolling (`cp_etcd` lists only the founders, which a join does
  not change, so a join restarts no Patroni). Leaving their declarations alone instead makes their checks fail on
  the newcomer. A binary that calls members one at a time can use
  `etcdMemberWith` and its `MemberOptions`, as `cp_etcd` does.
- **Admin nodes** (`database`, `user`, templates, clones) go through
  a routed admin, `Remote.routedAdmin (MultiHost.leader members) connstring`,
  not `sudo -u postgres` on a machine.
- **Several clusters can share one etcd**, each under its own `scope` and
  `namespace`.
- **A full down at shutdown** (a `salmon-init` role's opt-in
  `roleDownAtShutdown`) skips the `down` of nodes marked `KeptAtShutdown` and
  of everything they stand on. None of the Patroni, etcd or pgBackRest nodes is
  marked: none of their `down`s removes a data directory (`patroniMember`'s
  stops the unit). Templates and discarded clones made through the leader are
  marked.

## Settings after bootstrap

`patroni.yml`'s `bootstrap.dcs` (where `pat_bootstrap_parameters` go) is read
once, when the cluster is first made. After that the parameters live in etcd,
and a changed `bootstrap.dcs` changes nothing on a running cluster. (The local
part of `patroni.yml`, such as `postgresql.pg_hba`, reaches the running member
through the reload above.) The replacement for `ALTER SYSTEM` is
`ClusterConfig.clusterConfig`, three nodes:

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
otherwise its `up` sends `POST /switchover` (waiting up to 30 s for Patroni's
answer, which comes only once the switchover is over) and waits for it to lead.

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

**Run:** Layer 0 and against an in-process fake of the REST API (`Test/PatroniPreferredLeaderSpec.hs`); against
a real Patroni 4.0.7 in the control plane's end-to-end run on three qemu guests, without
`restapi.authentication`: `up` moved the leader under client load. **Not run:** `/switchover` with
authentication (from Patroni's documentation), `run serve` with supervision.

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

**After a partition, the `/primary` listener has no server for 10-16 s, and
never two.** Patroni answers `/primary` 200 only while the member's own leader
lease holds, whatever its Postgres is doing, so a leader cut off from etcd
fails the check once its lease runs out, no later than the key expires and the
other member can take it. (`/patroni`'s `role` lags: it said `primary` up to
about 71 s after the cut in T2, while the demoted Postgres waited on its
walsender; HAProxy does not ask it.) Measured with HAProxy in front of T2: the
old leader marked down 26-32 s after the cut, the new one up 37-42 s after it.
Before the gap, clients routed to the old leader are refused (shutting down,
or read-only); during it, connections through the listener fail. No dual
write. This is left to clients' retries and to the bouncers on purpose: no
check interval or `ttl` is tuned for it. In a switchover, for about 2 s after
the old leader restarts as a replica, a pooled connection can still reach it
and writes fail read-only, until `on-marked-down shutdown-sessions` cuts it.

**Run:** HAProxy's rendering at Layer 0 (`Test/HaproxySpec.hs`); multi-host strings at Layer 0 and on two
containers swapping read-only roles (Layer 2); the routed admin across a real failover in T6 (Layer 2);
`leaderUpstreamInOrder` with two TCP forwarders standing in for boxes (Layer 2). HAProxy in front of T2's
partition at Layer 2 (`Test/PatroniHaproxyPartitionSpec.hs`, cut from etcd and the other member, and from etcd
only), **opt-in**: it runs only with `SALMON_TEST_PATRONI_HAPROXY_PARTITION=1` (about four minutes) and
otherwise prints `SKIPPED:`. HAProxy through a switchover and a killed leader's guest in the control plane's
end-to-end run (Layer 3, above). **Not run:** HAProxy under its unit in the partition test (no systemd in
the container), a router on the minority side, `failsafe_mode` on behind HAProxy, a killed HAProxy box.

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

There is no collector or dashboard in salmon, and nothing acts on an alert.
What there is, with `cp_monitoring` in a declaration:

- Patroni's own `GET /metrics` on every member's REST API (whether Postgres
  runs, `patroni_primary`/`patroni_replica`, WAL positions from which lag is a
  difference, `patroni_pending_restart`, `patroni_failsafe_mode_is_active`).
  No label names a leader.
- HAProxy's exporter on every box (`mon_haproxy_port`, 8404): how many members
  pass each listener's check.
- node_exporter on every member, box and bouncer, with the `patroni`,
  `haproxy` and `pgbouncer` units in its systemd collector.
- A `file_sd_configs` file at `mon_targets_file`, written **on the commanding
  machine** by `run up`. Getting it to Prometheus is yours: run `run up` where
  Prometheus runs, or copy the file.

Inside `cp_monitoring`, each absent by default:

| Key | Adds |
|---|---|
| `mon_pgbouncer` | `pgbouncer_exporter` beside every bouncer, logged in to PgBouncer's console as a `stats_users` user (its password a pre-provisioned file), running as its own system account |
| `mon_alerts` | a Prometheus rule file (`alerts_rules_file`) written beside the targets file: no leader, several leaders, no member answering, a replica not streaming or lagging (`alerts_lag_bytes`, by default `cp_replicas`' lag bound or 1 MiB; `alerts_lag_seconds` only if asked), failsafe active, a box's leader listener with zero or two members, a target down, a unit not active. Loading it (`rule_files`) is yours; nothing acts on it |
| `mon_security` | TLS, and optionally basic auth, on node_exporter, HAProxy's exporter and `pgbouncer_exporter`, from pre-provisioned files salmon never reads, plus a `scrape_config_files` file for Prometheus (`msec_scrape_config_file`). Patroni's `/metrics` stays plain HTTP: its TLS would be the whole REST API's, and the boxes' `/primary` checks with it |
| `mon_agent_hardened` | a systemd sandbox on node_exporter's unit (`ProtectSystem=strict`, no capabilities, ...); turning it on restarts every exporter once |

Without the control plane, `Nodes/Monitoring.hs` gives the agent and the
targets file, and `haproxy_prometheus` the box's exporter.

Without monitoring, what tells you a member is wrong is its node's `check`
under `run serve` (`/health` and `/patroni`), and the cluster config node's
check for pending restarts.

**Run:** Layer 0; once by hand under podman (one Patroni member, etcd, HAProxy, node_exporter and Prometheus
reading the written file: all five targets up). The alert rules through `promtool check rules` and
`promtool test rules` on synthetic series. TLS and auth by hand against node_exporter and HAProxy in
containers, Prometheus scraping them. The sandbox at Layer 2 (`Test/MonitoringSystemdSpec.hs`, systemd in a
container: the same collectors and metrics with and without it). **Not run:** any target on a machine (the
end-to-end run had no `cp_monitoring`), the rules in a running Prometheus against real series, a replica's
lag, Layer 3.

## What is tested, and what that is worth

The spec's scenarios, each a cause rather than a feature:

| # | Scenario | Layer 2 (podman) | Layer 3 (three qemu VMs) |
|---|---|---|---|
| T1 | kill the leader's machine: a new leader, writes resume on it, the old one rejoins as a replica | run (`Test/PatroniFailoverSpec.hs`; about 28 s to a new leader) | **run once** (2026-12-19; 34.3 s) |
| T2 | partition the leader: it demotes itself, never two members accepting writes | run twice (`Test/PatroniPartitionSpec.hs`); with HAProxy in front, opt-in (`Test/PatroniHaproxyPartitionSpec.hs`) | written, never run |
| T3 | after T1, `run up` again: nothing changes | run | **run once**, with T1 |
| T4 | a restart-only parameter: replicas restart first, `pending_restart` clears | run (`Test/PatroniClusterConfigSpec.hs`) | not run |
| T5 | lose etcd quorum, with `failsafe_mode` off and on | run (`Test/PatroniQuorumSpec.hs`) | written, never run |
| T6 | databases, templates and clones through the routed endpoint, across a failover | run, with T2 | written, never run |
| T7 | add a member: etcd's join phase, a replica from the archive | run (`Test/PatroniJoinSpec.hs`) | the archive half run (`Test/PatroniArchiveVmsSpec.hs`); with the join, written, never run |

Beside the table, `Test.PatroniControlPlaneVmsSpec` runs `salmon-control-plane`
end to end on the three VMs: a switchover, a killed leader's guest, T3's
second `run up`, and a `patroni.yml` change reloaded (see
[Turning up a cluster](#turning-up-a-cluster-with-salmon-control-plane)).

What those runs are and are not worth:

- **Only the control plane's end-to-end run has run `patroniMember`'s graph
  on machines.** The Layer 2 labs start Patroni by hand in containers without
  systemd, from `renderPatroni`'s output; their T3 asserts what the member
  graph's `up` would find (each `patroni.yml` byte for byte, every check
  `Success`), not that it ran. In the T1-T7 VM specs the members are a
  `patroni.service` rendered from the builtin's `unitConfig`.
- **HAProxy is in none of T1-T7.** "Writes through HAProxy resume" is checked
  on the new leader directly. HAProxy is in the opt-in partition test and in
  the end-to-end run.
- `restapi.authentication` is exercised only against in-process fakes.
- The rolling maintenance's version path has never met a real Patroni; the
  preferred leader met one only without authentication.
- etcd deployed by `cp_etcd` has run by hand in containers, and its builtin
  through the control plane's etcd target on the three VMs (step (f) of `Test.PatroniControlPlaneVmsSpec`, the rolling restart and the held one);
  never through the ssh self-calls.

Every builtin above is also covered at Layer 0 (rendered files, parsers, the
pure decisions, QuickCheck properties). The per-scenario details, timings and
findings are under "`Nodes/Patroni.hs`" and the `cp_patroni` sections of
[`module-notes.md`](module-notes.md).
