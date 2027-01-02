<p align="center">
  <img src="resources/logo001.png" alt="Salmon" width="220" />
</p>

<h1 align="center">Salmon</h1>

<p align="center">
  Yet another approach to xyz-dependencies: express provisioning, CI/CD, and
  general infrastructure operations as DAGs of idempotent operations
  ("ops"), with uniform up/down/check semantics whether a node is as small as
  "create a file" or as large as "turn a server up." Run a graph once, or
  keep it converged and supervised with a long-running `run serve`.
</p>

## Why

Provisioning/CI-CD tooling tends to force a choice between one-off scripts
(highly tunable, don't compose) and do-everything tools (powerful, but their
behavior and their configuration become inseparable). Salmon's bet: both are
the same problem at different scales if operations are represented as an
inspectable dependency graph rather than a flat ordered script — with the
graph itself given real up/down/check semantics, so it converges to a
target state (and back) instead of just running once. See
[`resources/salmon-core.md`](resources/salmon-core.md) for the full model and where
else it could be pointed.

## Demo: move a Postgres primary while a client is writing

[`salmon-toy-qemu-pg-ha`](resources/postgres-pair.md#watching-it-happen)
builds three qemu guests for itself, runs a Postgres primary/standby pair
(`salmon-pgpair`) on two of them and pgbouncer on the third, and keeps a
client inserting through the bouncer. The primary is not discovered. It is
one word in a declaration, and changing that word is the switchover:

```sh
t=$(cabal list-bin salmon-toy-qemu-pg-ha)

sudo $t config prereqs             | sudo $t run up   # once, as root: three root filesystems
$t config up --primary A --seed B  | $t run up        # once: the pair, A primary, B cloned from it
$t config client --seconds 120     | $t run up &      # a client, writing through the bouncer
$t config up --primary B           | $t run up        # the demo: declare B the primary
```

That last pass pauses the bouncer, stops A cleanly, checks that B has A's last
record, promotes B, repoints and resumes the bouncer, and rejoins A as a
standby with `pg_rewind`. When the client stops it prints three numbers. On
the machine where the guide was written:

```
  inserts acknowledged through the bouncer: 460
  inserts that came back an error:          0
  acknowledged rows missing afterwards:     0
```

Then pause B's guest and declare `--primary A`: salmon **refuses**, because it
cannot prove that nothing would be lost. Add `--may-discard B` and the refusal
becomes a failover. Salmon never fails over on its own. The same pair is run
against real VMs by the test suite, with crashed primaries, partitions and
killed controllers (scenarios S1 to S8 in
[`resources/postgres-pair.md`](resources/postgres-pair.md)). That guide also
shows how to drive it live under `run serve --http` and lists what has not
been run with the guests booted.

How this compares with Ansible, Terraform, Patroni and repmgr, and when to
choose one of them instead, is in
[`resources/comparison.md`](resources/comparison.md).

## Packages

This is a cabal multi-package project, layered strictly bottom-to-top:

```
salmon-core  <-  salmon-ops  <-  salmon-ops-recipes  <-  salmon-apps
                                        ^
                                        |
                          salmon-ops-recipes-experimental
```

- **`salmon-core`** — the core library: the algebraic `Graph`, the
  `OpGraph`/`Track`/`Eval` abstractions that let "create a file" and "turn a
  server up" be the same type. No IO-heavy deps; kept minimal on purpose.
- **`salmon-ops`** — IO-heavy primitives for provisioning/CI-CD (files,
  systemd, Debian packages, podman, postgres, wireguard, certificates, ssh,
  netfilter, cron, rsync, qemu, GCP, ...), the drivers that execute a graph
  (one-shot `up`/`down`, and the long-running `serve` loop with its
  supervision, HTTP API, web UI and pull mode), and the CLI plumbing
  (`Salmon.Builtin.CommandLine`) every salmon-based binary shares.
- **`salmon-ops-recipes`** — higher-level, opinionated compositions of
  `salmon-ops` builtins, where project conventions get enforced (e.g. whether
  migrations ship and run locally vs. via a remote connstring). Has a real
  test suite (see [Testing](#testing) below).
- **`salmon-ops-recipes-experimental`** — recipes and builtins needing
  heavier/less-stable dependencies (`kitchen-sink`-based site generation, and
  ACME certificate issuance through `acme-not-a-joke`), with the self-hosted
  tunnel (`salmon-tunnel`) and the public sites (`salmon-sites`) built on them; kept out of
  `salmon-ops-recipes` so that package stays fast to build. Not part of the
  default `cabal.project` package set.
- **`salmon-ops-acme`** — the ACME client behind `run serve --acme-domain`,
  for a binary whose server orders and renews its own certificate. Not part
  of the default package set either.
- **`salmon-apps`** — blessed, project-useful binaries built from the above
  (see [Binaries](#binaries)).

## Build

```sh
cabal build all
cabal build salmon-core salmon-ops salmon-ops-recipes salmon-apps   # individual packages
cabal build salmon-migrator                                          # a single executable

# the experimental package isn't in cabal.project's package set. cabal.perso.project is
# gitignored: create it with the two lines
#   packages: salmon-core salmon-ops salmon-ops-recipes salmon-ops-recipes-experimental
#   semaphore: True
cabal build --project-file=cabal.perso.project salmon-ops-recipes-experimental

# nor is the ACME client of `run serve --acme-domain`; its project file is in the tree
cabal build --project-file=cabal.acme.project salmon-ops-acme
```

## Testing

```sh
cabal test salmon-ops-recipes
```

Tests are tiered by IO cost/blast-radius — cheap in-process graph-shape
assertions up through tests that dogfood the project's own `Podman` builtins
to run real recipes against disposable containers. See
[`resources/howto-ops.md`](resources/howto-ops.md#10-testing-ops) for the full
breakdown and how to write new ones.

## Using it

Every salmon binary speaks the same two-step protocol: `config` turns
human-facing command-line arguments (a *seed*) into a JSON *directive*, and
`run` reads that directive on stdin and acts on the graph it expands to.

```sh
my-salmon config <seed-args...>                        # seed -> JSON directive on stdout
my-salmon config <seed-args...> | my-salmon run up     # converge the graph
my-salmon config <seed-args...> | my-salmon run down   # tear it down
my-salmon config <seed-args...> | my-salmon run tree   # print the dependency tree (run dag: Graphviz)
my-salmon config <seed-args...> | my-salmon query show --select '/some/path/**'
my-salmon run serve                                    # read seed declarations as commands, keep converging
```

The split keeps the possibly-impure "decide what I want" step separate from
the hermetic "make it so" step, which is meant to run unattended, often on
another machine. `run up`/`run down`/`run serve` take `--json` for one JSON
object per report. `query` targets a subset of the graph: `query plan
--exclude PATTERN` (everything else) or `query plan --only PATTERN` (these nodes
and no other) writes a plan that `run up --plan FILE` honours, and `run down
--plan FILE`, which keeps what the other nodes stand on. When a
graph asks a person something, `run up --ask` puts the questions in the
terminal; without it they are listed (`run questions`, `run answer`) and the
exit code is 75 if they are all that is left.

`run serve` is the long-running mode. It reads `up`/`down`/`only`/`clear`/
`converge`/`status`/... lines, keeps a world of every declared seed, converges
after each one, and between commands *tends* the nodes, re-applying what goes
missing under a per-node supervision policy. The same loop can also be driven
over a unix socket (`--listen`), over HTTP with an event stream and a web UI
(`--http`, or `--http-tcp` with TLS and a token; `--acme-domain` orders the
certificate, in a binary built with `salmon-ops-acme`), from a terminal client
(`salmon-tui`), or pull its declarations from a registry — a directory, git,
HTTPS, DNS or a bucket, optionally signed (`--follow`, pull mode) — and report
back through a status file (`--status-sink`, read by `salmon-fleet status`).
To let people or pages watch without commanding, add `--http-read-only`: both
HTTP listeners still serve the page, the reads and `/events`, but answer every
`POST /command` with 403, so no HTTP request can change what the loop
converges towards, its supervision, or end it (the page hides its buttons);
stdin and `--listen` keep full control. With `--journal FILE`, what is declared
survives a restart of the loop.
See [`resources/serve-supervision.md`](resources/serve-supervision.md).

## The model, in one paragraph

An `Op` (`OpGraph Identity Actions'`) is a graph node centered on itself, with
an *effectful* recipe for finding its own predecessors — this is what lets a
one-line filesystem op and a whole clustered-database-with-replication setup
type-check identically. Every op carries `up`/`down` (bring the effect into
being / undo it), `check` (a `CheckResult` answering "is my effect already in
place", which is what makes a node idempotent to re-run), and a `Ref` that
gives it a stable identity so the traversal can
dedupe a resource reached via multiple graph paths. The drivers
(`Salmon.Actions.UpDown`, and `Salmon.Actions.Concurrent` under `serve`)
collapse the materialized graph into a DAG with one node per `Ref`, walk it in
dependency order (or the reverse, for teardown), catch and propagate real
failures (a thrown exception marks a node `Failed` and blocks everything that
depends on it, rather than being silently swallowed), and report exactly what
happened, node by node. Full details: [`resources/salmon-core.md`](resources/salmon-core.md)
(the general model) and [`resources/howto-ops.md`](resources/howto-ops.md) (concrete
patterns for writing and testing ops).

## Builtin nodes

`salmon-ops/src/Salmon/Builtin/Nodes/` — mostly atomic, small-diameter ops,
one module per concern:

| Module | Covers |
|---|---|
| `AppArmor`, `Bwrap`, `NetNamespace` | confining a service: AppArmor local overrides, bubblewrap, persistent network namespaces |
| `Arm64Emulation` | running arm64 programs and containers on a machine of another architecture |
| `Bash` | ad-hoc shell script ops |
| `Binary` | the shared subprocess-running plumbing (`untrackedExec`, exit-code-checked exec) every other builtin is built on |
| `Bootstrap`, `RemoteFile`, `SecretDelivery` | putting a verified salmon binary, a plain file or a secret on a remote machine |
| `Cabal` | building Haskell projects with cabal |
| `Capabilities` | Linux file capabilities (`setcap`/`getcap`), so a binary can do one privileged thing unprivileged |
| `Certificates` | TLS certificate generation/signing |
| `ClickHouse`, `PeerDB` | a ClickHouse server with its databases, users and grants; PeerDB peers and mirrors from Postgres |
| `Continuation` | chaining/sequencing op continuations |
| `CronTask` | cron job management |
| `Daemon` | a process salmon owns and keeps running — the one builtin with a `managed` action, for where there is no systemd (see `resources/serve-supervision.md`) |
| `Demo` | a toy graph (`collatz`) for trying the drivers on |
| `Debian.Debootstrap`, `Debian.Package`, `Debian.OS`, `Debian.AptRepository`, `Debian.RootlessTree` | Debian package installs, third-party repositories, base-system setup, guest trees built without root |
| `Deferred`, `Detached`, `Readiness` | a sub-graph built once a value is known, a process that outlives its `run up`, waiting for a service to answer |
| `DirectMail`, `DnsAnswers`, `Postfix` | whether a machine can give mail to receivers itself, waiting until DNS answers with declared records, Postfix with settings that name their owner — see [`resources/mail-server.md`](resources/mail-server.md) |
| `Filesystem` | directories, file contents, copy/move/replace-directory (the canonical small example — see `resources/howto-ops.md`) |
| `Gcp.*` | Google Cloud: projects and billing (`ResourceManager`, `Billing`, `ServiceUsage`), `Iam`, `Storage`, `ArtifactRegistry`, `CloudRun`, `Compute`, `LoadBalancing`, `SecretManager`, `SshAccess`, `CloudDns`, `Logging`, `Uptime`, `Dashboard`, `Monitoring` (notification channels and Cloud Run alert policies), `ConsentScreen` — driven through `gcloud`; see `resources/gcp-toy-validation.md` |
| `Git` | git repository operations |
| `Keys` | key material management |
| `LinuxBridge` | Linux bridge and tap devices, a real L2 network for qemu VMs to sit on |
| `Monitoring` | a metrics agent per machine and the list of scrape targets |
| `Netbird`, `PortMapping`, `Ufw` | a NetBird peer, a UPnP port mapping on the gateway, one ufw rule |
| `NetInterface` | an interface with its addresses, default route and name resolution, over netlink, without `ip` |
| `Netfilter` | `nft` firewall rules (with `check`-based idempotency, since `nft add rule` itself isn't idempotent) |
| `Nginx`, `Nginx.Edge` | nginx site/config management; an edge proxy for many names |
| `Npm` | npm package operations |
| `Patroni.*`, `Etcd`, `Haproxy`, `PgBackRest` | a Patroni member, its cluster-wide settings, rolling maintenance and preferred leader; etcd, routing to the leader, the archive — see [`resources/patroni.md`](resources/patroni.md) |
| `PgBouncer.*` | PgBouncer connection-pooler configuration, its `auth_query`, its metrics exporter |
| `PgVector`, `PgTextSearch`, `LlamaServer`, `ClipCpp` | vector and full-text search extensions for Postgres, and the servers that make embeddings |
| `Plakar` | encrypted, deduplicated snapshots and their schedule |
| `Podman`, `Podman.Quadlet` | container image/volume/network/env lifecycle; containers as systemd units |
| `Postgres` | cluster creation, users/groups/grants, WAL streaming replication, `pg_hba.conf` management |
| `Postgres.Remote`, `Postgres.MultiHost`, `Postgres.Logical` | the same administration over a connection string, or on whichever host leads; logical decoding |
| `Qemu` | a qemu VM as a systemd unit, booted from a debootstrap chroot over 9p (`specs/qemu-test-vms.md`) |
| `Routes` | IP routing table entries |
| `RunAs` | running a node's commands as another user (`runuser` by default) |
| `Rsync` | file/secret transport over rsync |
| `SalmonInit`, `InitImage` | services under `rs/salmon-init`, salmon's own PID 1, and its placement in an image |
| `Scaleway.*` | Scaleway Elastic Metal servers over the API: one that is there, an operating system on it, one ordered and deleted by its declaration (run once for real; see [`resources/scaleway.md`](resources/scaleway.md)) |
| `Secrets` | secret material placement |
| `Self` | uploading and re-invoking this binary on a remote machine |
| `Spago` | PureScript/Spago builds |
| `Ssh` | SSH remote-machine plumbing |
| `Sysctl` | kernel parameter tuning |
| `Systemd`, `Systemd.Job` | systemd unit management, service hardening; one-shot jobs and timers |
| `Tar` | archive creation/extraction |
| `Upx` | binary compression |
| `User` | OS user/group accounts |
| `Web` | HTTP-facing ops |
| `WireGuard` | WireGuard VPN interfaces, keys, and routing |

## Recipes

`salmon-ops-recipes/src/SreBox/` — opinionated compositions of the builtins
above, where this project's own conventions get enforced:

| Module | Covers |
|---|---|
| `AgentsExe` | `agents-exe serve` as a hardened service, its conversations in containers |
| `AppInstance`, `DnsFanout`, `TerraformState` | pieces of `salmon-control-plane`: an application behind one bouncer, one name over several load balancers, addresses read from Terraform outputs |
| `Arm64Build` | a static arm64 build of this repository's binaries, compiled under emulation |
| `BucketteNotifier` | a self-hosted buckette notifier |
| `CabalBuilding` | building and publishing cabal-based binaries |
| `DNSRegistration` | DNS record registration |
| `Environment` | environment/machine bootstrapping |
| `Experiments` | a laptop's experiments in rootless containers behind one tunnel (`salmon-publish`) |
| `Initialize`, `RemoteBootstrap`, `FollowService` | a machine's first setup, here or over ssh, then its follower service |
| `JWTSigning` | JWT signing key management |
| `MicroDNS`, `MicroDNSZone` | a minimal DNS server setup; one delegated public zone |
| `DatabaseService` | small databases on one Postgres, each with one login that reaches nothing else, asked for by a less trusted program |
| `LlmServer` | a llama.cpp server for chat and tool calls, held to declared memory, behind a key |
| `MailSending`, `MailServer`, `MailStack` | programs send mail through a provider; a mail server of one's own for sending; a program with its database and its mail account |
| `MinimalImage`, `SmallMachine` | machine images for one stateless job, without a distribution; the same with salmon as supervisor, and one that runs the programs a signed declaration names |
| `OpenBao` | an OpenBao secret store and its clients' credentials |
| `PgVectorDemo` | files embedded and searched in pgvector |
| `PinnedEgress` | a service whose traffic can only leave through a WireGuard tunnel |
| `PostgresInit` | database/user/group/grant setup for a Postgres cluster (locally or driven onto a remote machine via `Self`) |
| `PostgresMigrations` | shipping and running migrations, local or remote-connstring |
| `PostgresBackup` | periodic `pg_dump` backups: the script, the schedule, and a node that notices when no recent dump exists |
| `PostgresPairPrereqs` | the packages, clusters and secrets a pair assumes |
| `PostgresPair` | two machines, one Postgres cluster, and a *declared* primary: switchover, operator-decided failover, `pg_rewind` rejoins, and pgbouncer routing that follows — see [`resources/postgres-pair.md`](resources/postgres-pair.md) |
| `PostgresTemplate` | template databases: build once, lock, hand out clones (`salmon-migrator config template`/`clone`) |
| `PostgresTls` | Postgres authenticating clients by certificate, and the material that makes it possible |
| `Postgrest` | PostgREST service configuration |
| `Recipes` | files, services, containers and web sites a document alone can declare |
| `SsoFront` | a single sign-on front (Google, GitHub, OpenID Connect) for a service |
| `ThrowawayVms` | a machine that gives out throwaway virtual machines, each gone with its caller's connection |
| `WireGuardMesh` | a WireGuard mesh declared once, unfolded into one directive per host |
| `WireGuardVpn` | a full static-server/dynamic-client WireGuard VPN, transport-agnostic on key exchange |
| `Gcp.CloudRunDeploy` | build a podman image, push it to Artifact Registry, deploy it to Cloud Run |
| `Gcp.CloudRunAlerts` | the standard Cloud Monitoring alerts for a Cloud Run service (5xx ratio, p99 latency, memory, instances at max) to one email |
| `Gcp.PostgrestCloudRun` | PostgREST on Cloud Run talking to a Postgres elsewhere over a client certificate |
| `Gcp.PreviewEnvironment` | several Cloud Run deploys composed into one named node: a preview environment |
| `Gcp.PlakarGcsBackup` | a Plakar backup job whose store is a Cloud Storage bucket |
| `Gcp.TrainingRun`, `Gcp.BucketteGate` | a disposable GPU training run with a budget gate (Layer 0 only) |
| `Gcp.VmProvision` | turn up a GCE instance, then run a salmon binary on it over SSH via `Self`; exports the startup script that makes the instance trust the SSH CA |

`salmon-ops-recipes-experimental` (not part of the default package set — see
[Build](#build)) holds `SreBox.CertSigning` (certificate signing workflows),
`SreBox.KitchenSinkBlog`, `SreBox.KitchenSinkMultiSites`,
`SreBox.GeneratedSite`, `SreBox.SiteRebuild`, `SreBox.PublicSites` and
`SreBox.TunnelledApp` (`salmon-sites`), the self-hosted tunnel's
`SreBox.TunnelEdge`, `SreBox.TunnelTurnup`, `SreBox.TunnelHost`,
`SreBox.TunnelKitJoin` and `SreBox.KitchenSinkEdge` (`salmon-tunnel`),
`SreBox.NetbirdControlPlane`, and the `Salmon.Builtin.Nodes.Acme`
(ACME/Let's Encrypt certificate issuance) and `Salmon.Builtin.Nodes.PgTurret`
builtins.

## Binaries

`salmon-apps/` — each one is a small `Main` over a recipe; see
[`resources/salmon-apps.md`](resources/salmon-apps.md) for one entry per binary, with a
command line and what of it has been run:

| Binary | Does |
|---|---|
| `salmon-migrator` | Postgres migrations, template databases and clones (`config template`/`clone`) |
| `salmon-pgpair` | a Postgres primary/standby pair whose primary is a declaration — see [`resources/postgres-pair.md`](resources/postgres-pair.md) |
| `salmon-pg-backup` | take a Postgres dump now, or install the cron job that keeps taking one, here or on another machine |
| `salmon-database-worker` | opens small Postgres databases for programs that ask, gives each a login, closes them; the first part of a [database service](specs/database-service.md) — see [`resources/database-service.md`](resources/database-service.md) |
| `salmon-pgvector-demo` | index a directory into pgvector with a local or stand-in embedder, then search it by similarity |
| `salmon-openbao` | an OpenBao secret store on a machine, initialised so that only its holders can open it, with a credential per client — see [`resources/salmon-apps.md`](resources/salmon-apps.md#salmon-openbao) |
| `salmon-llm` | a language model for chat and tool calls on a machine's processor, llama.cpp behind an OpenAI-style endpoint with a key, for agents-exe among others — see [`resources/salmon-apps.md`](resources/salmon-apps.md#salmon-llm) |
| `salmon-init-locally` | the salmon setup of a machine (sudoers, the salmon user and group), this one or another over ssh; then, with `--follow`, a service that follows a registry, whose documents can declare files, services, containers and web sites — see [`resources/salmon-apps.md`](resources/salmon-apps.md#what-a-machine-runs-from-a-document-alone) |
| `salmon-control-plane` | a Postgres pair or a Patroni cluster with its bouncers, application instances, load balancers and DNS, from one JSON file — see [`resources/patroni.md`](resources/patroni.md) for the Patroni one |
| `salmon-mail-sending` | programs of a machine send mail through a mail provider, with the SPF, DKIM and DMARC records of the domain (never tried with a real provider or mailbox) — see [`resources/mail-sending.md`](resources/mail-sending.md) |
| `salmon-ntfy` | an ntfy server of one's own in a rootless container: one program sends, one phone receives, nobody else does either — see [`resources/salmon-apps.md`](resources/salmon-apps.md#salmon-ntfy) |
| `salmon-mail-server` | a mail server of one's own for sending, with an account, a password and a limit for each program, its own DKIM keys, by direct delivery or through a mail company (never tried with a real receiver or mailbox) — see [`resources/mail-server.md`](resources/mail-server.md); with a program and its database in one file: [`resources/mail-stack.md`](resources/mail-stack.md) |
| `salmon-microdns-zone` | microdns serving one delegated DNS zone on a machine's public address |
| `salmon-throwaway-vms` | makes a machine give out throwaway virtual machines for builds and tests — see [`resources/remote-build.md`](resources/remote-build.md) |
| `salmon-gcp-toy` | a tiered, throwaway exercise of the GCP builtins against a real project — see [`resources/gcp-toy-validation.md`](resources/gcp-toy-validation.md) |
| `salmon-cloudrun` | Cloud Run services, their environment and secret bindings, and a load balancer in front, from one declarative JSON file (run once against a real project, without the load balancer; the rest is Layer 0 only) |
| `salmon-gpu-train`, `salmon-buckette-gate` | a disposable GPU training run on a GCE instance, and the budget gate it can ask (Layer 0 only: never run against GCP) |
| `salmon-publish` | publish experiments (containers or local ports) from a laptop behind one GitHub sign-in, one command each — see [`resources/salmon-apps.md`](resources/salmon-apps.md#salmon-publish) |
| `salmon-toy-qemu-pg-ha` | the `salmon-pgpair` demo on three qemu guests, with a client that keeps writing while the primary moves |
| `salmon-fleet` | the controller's side of pull mode: `status DIR` folds the hosts' status documents into one line per host; `keygen`/`sign` make signed documents |
| `salmon-tui` | a terminal client for `run serve --http` (or `--http-tcp`) |
| `salmon-report` | a read-only report of what a network can do: DNS delegation, CAA, ports, STUN/NAT mapping, inbound and hairpin reachability |
| `salmon-toy-clickhouse` | a ClickHouse cluster under rootless podman: Keeper, replicas, migrations `ON CLUSTER`, scheduled backups and a restore drill |
| `salmon-patroni-rootfs` | the root filesystems of the three-VM Patroni test harness |
| `salmon-dev-host`, `salmon-guest-fixtures` | the packages and grants the container and VM tests need on a development machine; the binaries they copy into guests, built in a container |
| `salmon-minimal-image` | a virtual machine's disk that holds a kernel, `salmon-init`, a supervisor and one stateless job, and nothing else — see [`resources/minimal-image.md`](resources/minimal-image.md), and [`resources/init-cpp-service.md`](resources/init-cpp-service.md) for an example in C++ |
| `salmon-machine` | the same machine with salmon as its supervisor; also sets up an interface of any Linux machine, over netlink — see [`resources/minimal-image.md`](resources/minimal-image.md) |
| `salmon-database-machine` | a whole Debian without systemd in qemu, started by `salmon-init`: network, ssh with a key, and Postgres — see [`resources/database-machine.md`](resources/database-machine.md) |
| `salmon-fleet-machine` | a small fleet of such machines in qemu, each running what a signed document for its label says — see [`resources/machine-fleet.md`](resources/machine-fleet.md) |
| `salmon-arm64-build` | a static arm64 build of one of these binaries, compiled under emulation |
| `salmon-docs-sync` | rebuild, commit and push the website (`docs/`) when its sources change |

The experimental package has two more: `salmon-sites` (small projects and sites
on one public machine) and `salmon-tunnel` (the self-hosted tunnel, see
[`resources/tunnel-first-try.md`](resources/tunnel-first-try.md)).

### Installing a released binary

`salmon-migrator`, `salmon-pgpair`, `salmon-fleet` and `salmon-tui` are published as prebuilt,
stripped binaries on [GitHub Releases](https://github.com/lucasdicioccio/salmon/releases) —
`salmon-toy-qemu-pg-ha` and the other binaries above stay build-from-source only, being
demo/internal rather than blessed. Currently **linux-x86_64 only**. Grab the latest one — from a
terminal or a CI step alike — with:

```sh
curl -fsSL https://github.com/lucasdicioccio/salmon/releases/latest/download/salmon-pgpair-linux-x86_64 -o salmon-pgpair && chmod +x salmon-pgpair
```

(swap `salmon-pgpair` for any of the other three binary names). See
[`.github/workflows/release.yml`](.github/workflows/release.yml) for how a release is built —
triggered by pushing a `vX.Y.Z` tag.

## Docs

- [`resources/salmon-core.md`](resources/salmon-core.md) — the general, domain-independent
  model (`Graph`/`OpGraph`/`Track`/`Eval`), why it's shaped this way, and
  putative use cases beyond infrastructure provisioning.
- [`resources/howto-ops.md`](resources/howto-ops.md) — a concrete, example-heavy
  cookbook for declaring and testing `salmon-ops` nodes, written to be usable
  as a reference even by less-context-heavy tooling.
- [`resources/serve-supervision.md`](resources/serve-supervision.md) — what `run serve`
  gives you for free (convergence, `status`/`force`/`pause`, self-healing on
  re-declaration), how to try it, and what to decorate a node with (`check`,
  `Supervision`, `managed`) to get more out of it.
- [`resources/postgres-pair.md`](resources/postgres-pair.md) — a Postgres primary and
  standby whose primary is a declaration rather than a discovery: what a
  switchover does step by step, when the recipe refuses and why, and how to
  watch a client keep writing across one with the `salmon-toy-qemu-pg-ha`
  demo.
- [`resources/patroni.md`](resources/patroni.md) — a Patroni cluster where
  salmon provisions and Patroni decides: who owns what, the builtins that must
  not run on a member, turning one up with `salmon-control-plane`, settings
  after bootstrap, rolling maintenance, backups, routing, and what has been
  run at which layer.
- [`resources/comparison.md`](resources/comparison.md) — salmon next to
  Ansible/Terraform (general provisioners) and Patroni/repmgr (Postgres HA):
  what each one does that the others do not, and when to choose one of them
  instead.
- [`resources/gcp-toy-validation.md`](resources/gcp-toy-validation.md) — how to exercise
  the GCP builtins against a real, throwaway project with the `salmon-gcp-toy`
  binary: what it declares, how to read an `up`/`up`/`down` run, and what the
  automated (Layer 0) tests cannot tell you.
- [`resources/scaleway.md`](resources/scaleway.md) — Scaleway Elastic Metal servers:
  declaring one, what keeps salmon from ordering twice, erasing or deleting, what it
  costs, what one real run showed, and what stays open.
- [`resources/mail-sending.md`](resources/mail-sending.md),
  [`mail-server.md`](resources/mail-server.md) and
  [`mail-stack.md`](resources/mail-stack.md) — sending mail through a provider,
  from a mail server of one's own, and a program with its database and mail account.
- [`resources/minimal-image.md`](resources/minimal-image.md) and
  [`init-cpp-service.md`](resources/init-cpp-service.md) — machine images that hold
  one job and no distribution, and one that holds a C++ service.
- [`resources/database-service.md`](resources/database-service.md) — small databases
  that other programs ask for (not for real data yet).
- [`resources/remote-build.md`](resources/remote-build.md) — building and testing this
  repository on another machine, in containers or throwaway virtual machines.
- [`resources/service-scale.md`](resources/service-scale.md) — what a thousand services
  cost on one machine.
- [`resources/salmon-apps.md`](resources/salmon-apps.md) — one entry per `salmon-apps`
  binary: what it is for, its seed, a minimal command line, and what of it has
  actually been run (and what is Layer 0 only).
- [`resources/salmon-ops-patterns.md`](resources/salmon-ops-patterns.md) — recurring
  shapes worth reusing across recipes (e.g. a one-time privileged bootstrap).
- [`specs/`](specs/) — design sketches, each headed by a `Status:` line saying
  what of it has shipped. The guides above live in [`resources/`](resources/);
  `docs/` is the generated website (below).
- [`CLAUDE.md`](CLAUDE.md) — the architecture module by module, and
  repository-level conventions (package layering,
  idempotency conventions, failure-propagation rules) for anyone (human or
  AI) working in this codebase.

## Website

The site in [`website/`](website) is a [Kitchen-Sink](https://kitchensink-tech.github.io/)
project, the same shape as tramaj's: `website/src/` is the source, `docs/`
is what GitHub Pages serves (the guides themselves live in `resources/`),
and the guides and specs are mirrored into the site by a script rather than
copied by hand. The site's reference pages (every builtin, recipe and binary)
and its maturity matrix (which test layers reach each module) are generated
from the source tree and the test suites by `website/scripts/reference.py`,
so the tables above may lag them, not the other way round. To regenerate
it, or preview it while editing:

```sh
./website/scripts/build-site.sh          # resources/, specs/, the source tree -> website/src, then -> docs/
kitchen-sink serve --srcDir website/src --outDir website/www --servMode DEV --httpPort 7655
```
