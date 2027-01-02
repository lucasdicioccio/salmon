# CLAUDE.md

Guidance for Claude Code in this repository. This file is the short version. The per-module
design notes (what is load-bearing, what was a defect first, what has never been run) are in
`resources/module-notes.md`: **grep it for the module's name before changing that module**, and
update it there, not here.

## What this is

Salmon is a Haskell toolkit for expressing provisioning/CI-CD operations as DAGs of idempotent
operations ("ops") with uniform up/down/check semantics, whether a node is "create a file" or
"turn a server up".

## Packages

Dependency direction is strictly `salmon-core` ← `salmon-ops` ← `salmon-ops-recipes` ← `salmon-apps`.

- `salmon-core`: the `Graph`/`OpGraph` DAG representation and evaluation. Minimal deps on purpose.
- `salmon-ops`: IO-heavy builtins (`Salmon/Builtin/Nodes/`), the drivers (`Salmon/Actions/`), the
  shared CLI (`Salmon.Builtin.CommandLine`), the `serve` loop and its HTTP/UI/client. Its manual
  `http-server` flag (default on) leaves warp/wai and `Serve.Http` out of an up/down-only binary.
- `salmon-ops-recipes`: opinionated recipes built from builtins (`SreBox.*`). No heavy deps.
- `salmon-ops-recipes-experimental`: recipes needing heavy/unstable deps (`kitchen-sink`,
  `acme-not-a-joke`). **Not** in `cabal.project`; built only via a local `cabal.perso.project` (below).
- `salmon-ops-acme`: fills `ServeHooks.hookCertificates` so that `run serve` orders and renews its own
  certificate (`--acme-*`). **Not** in `cabal.project`; built through the tracked `cabal.acme.project`.
- `salmon-apps`: binaries. `salmon-migrator`, `salmon-pgpair`, `salmon-report` (read-only
  capability/DNS probes), `salmon-fleet` (status fold, `keygen`, `sign`), `salmon-tui` (brick
  client of `serve --http`), `salmon-docs-sync`, `salmon-gcp-toy`, `salmon-cloudrun` (a Cloud Run turnup from one JSON file),
  `salmon-openbao` (an OpenBao store whose holders alone can open it), `salmon-llm` (a llama.cpp chat server with a key),
  `salmon-minimal-image` (a machine image for one stateless job), `salmon-machine` (its supervisor when salmon runs it), `salmon-database-machine` (a Debian without systemd: network, ssh, Postgres), `salmon-fleet-machine` (several that follow one registry), `salmon-publish` (a laptop's experiments behind one shared sign-in),
  `salmon-control-plane` (a Postgres pair or a Patroni cluster, bouncers, app instances, nginx LBs and DNS from one JSON file),
  `salmon-toy-qemu-pg-ha`, `salmon-toy-clickhouse` (Keeper, a replicated cluster, migrations, backups and a
  restore drill, under rootless podman), `salmon-mail-sending` (programs send mail through a provider), `salmon-mail-server` (a mail server for sending, with accounts), `salmon-ntfy` (an ntfy server for one reader and one writer), `salmon-microdns-zone` (one delegated DNS zone
  on this machine's public address), `salmon-throwaway-vms` (a machine that gives out throwaway virtual machines), `salmon-dev-host` (run up as root: the packages, capability grants and smoke rootfs the
  test layers need on a dev host), `salmon-arm64-build` (a static arm64 binary of this repository, compiled under emulation),
  `salmon-init-locally` (a machine's first setup, here or over ssh, then its follower service), `salmon-pg-backup`,
  `salmon-database-worker` (opens and closes small databases that a less trusted program asks for),
  `salmon-pgvector-demo`, `salmon-gpu-train` and its budget gate `salmon-buckette-gate` (Layer 0 only), and for the
  tests `salmon-guest-fixtures` and `salmon-patroni-rootfs`.
- `rs/`: **not a cabal package.** An experimental Rust workspace, outside `cabal.project` and
  every default build: `salmon-serve-client` (a read-only port of `Client.Model` and the read
  half of `Client.Http`), `salmon-gpui` (a gpui-kit window on it), and `salmon-tunnel-kit` (the
  self-hosted tunnel's join kit: user-space WireGuard, inbound TCP spliced to loopback), and
  `salmon-init` (the PID 1 of `specs/salmon-as-init.md`; run as PID 1 in qemu guests), and `salmon-minimal` (the
  supervisor and stand-in job of the minimal image).
  See "`rs/`", "`rs/salmon-tunnel-kit`" and "`rs/salmon-init`" in the notes.
- `experiments/purescript-purust/`: **not a package of anything.** The experiment behind
  `specs/purescript-purust-study.md`, `specs/purescript-purust-round-two.md`, `-round-three.md`, `-round-four.md` and `-round-five.md` (a PureScript port of
  `salmon-core`, `foldDag` and `salmon-migrator`, compiled with purust), kept to repeat their
  measurements. Outside every build; see its README.
- `experiments/ghc-runtime-faults/`: two small programs that show two faults of GHC's runtime (`specs/ghc-upgrade.md`). Outside every build.
- `experiments/acme-http01/`: one small program that gets a Let's Encrypt certificate by HTTP-01 with the
  published `acme-not-a-joke-*` packages. Its own `cabal.project`, outside every build; see its README.

## Build and test

```sh
cabal build all
cabal build salmon-migrator
cabal test salmon-ops-recipes
scripts/remote-build.sh                    # the same two on another machine, some tests left out: resources/remote-build.md
scripts/remote-build.sh --vm               # the same in a throwaway virtual machine there, podman and systemd tests included; qemu ones with --qemu-tests
cabal build --project-file=cabal.perso.project salmon-ops-recipes-experimental   # local file, see below
cabal test --project-file=cabal.acme.project salmon-ops-acme   # not in `cabal build all`; pebble cases need podman
(cd rs && cargo test)                      # the protocol crate and the join kit; no windowing libraries needed
(cd rs && cargo test -p salmon-gpui)       # the window, headless; needs a recent Rust and GPUI's system libraries
```

- GHC 9.10.3 (the bounds also admit 9.12.5 and 9.14.2, `specs/ghc-upgrade.md`), no `source-repository-package` pins and no `allow-newer`. `cabal.project.local`
  (tracked) holds only `ignore-project: False`; nothing here depends on `dhall-json` any more.
  The experimental package needs `acme-not-a-joke ^>=0.3` (no `allow-newer` since 0.2), and
  several external bounds are wide ranges so it resolves with `kitchen-sink` (`RELEASING.md`).
- `cabal.project` sets `semaphore: True`: cabal and GHC share the `--jobs` slots, so a package's
  modules compile in parallel (cabal >= 3.12, GHC >= 9.8; measurements in the notes, "semaphore").
  On a machine short of memory pass `-j<n>`, or `--no-semaphore`. A cabal config with no `jobs:` gives one slot.
- `cabal.perso.project` is gitignored and not in the tree: create it at the repository root with
  the line `packages: salmon-core salmon-ops salmon-ops-recipes salmon-ops-recipes-experimental`,
  and `semaphore: True` (it does not read `cabal.project`).
  `salmon-personal-apps` (also gitignored) is the author's own package; add it to `packages:`
  only where it exists. Why nothing else is needed: "without the author's" in `resources/module-notes.md`.
- Test layers: Layer 0 is pure/in-process (graph shape, rendered scripts, parsers); Layer 2 runs
  real recipes in disposable podman containers or user-scope systemd (skipped loudly when the
  tool is missing); Layer 3 is qemu VMs, opt-in with `SALMON_TEST_VMS=1`. See `salmon-ops-recipes/test/Test/Harness.hs`.
  Layer 4 is a real GCP project the owner provides (`salmon-apps`' `Test.GcpLive`, opt-in with
  `SALMON_TEST_GCP_PROJECT` and `SALMON_TEST_GCP_KEY_FILE`; setup in `resources/gcp-real-tests.md`; runs
  are recorded in `resources/gcp-toy-validation.md`).
- `Test/GraphFixture.hs` generates synthetic `Op` graphs (chain, fan, tree, diamonds, layered,
  seeded random) of any size with closed-form counts, for scale tests. The million-node case
  is opt-in (`SALMON_TEST_GRAPH_FIXTURE_SIZE`); keep large sizes out of the default run.
- The suite runs groups in parallel in one process and nothing passes `close_fds`: mark your own
  fds close-on-exec in tests that spawn children.
- Much of the GCP, quadlet system-scope, and pair-over-TLS code is **Layer 0 only**. When adding
  code, say in the notes what was actually run and what was not; do not claim more.

## Core architecture

In `salmon-core/src/Salmon/Op/`:

- `Graph`: algebraic graph with `Vertices [a]`, `Connect g1 g2`, `Overlay g1 g2`.
- `OpGraph m node`: a node plus an *effectful* `predecessors` recipe. `inject` adds a predecessor
  via `Connect` (must happen before); `overlaid` via `Overlay` (co-occurring, unordered).
- `Track m n a = a -> OpGraph m n`: contravariant builder composition; `Tracked` pairs one with a value.
- `Eval.expand`: materializes the dependency graph as a `Cofree Graph`.

The rest of `Salmon.Op.*` lives in `salmon-ops/src/Salmon/Op/`:

- `Dag.foldDag`: collapses that to one representative per `Ref`, with dependencies *and*
  dependants. A `Ref` is **location-addressed** (kind tag + author-chosen key: "the same effect
  site"), so two declarations can collide; last writer wins and the loser is reported
  `Conflicting`. The fold is per node, not per path: an occurrence with the same `Ref`,
  description and predecessor `Ref`s as one already walked is trusted to be the same below and
  is skipped, so a difference hidden under two look-alike declarations is not seen (notes). `sameRepresentative` compares only `shorthand`/`help`/`notes`/rendered `dynamics`
  (functions are not comparable), so content must show in `notes` to be seen as a change.
- `Ledger`: who still wants which nodes. A set, not a refcount; a retraction retires, not deletes.
- `Rewrite`: the only place cross-declaration knowledge can live (e.g. batching packages); runs
  after the fold, reads `dynamics`.
- `Supervision`: per-node restart policy, carried on `dynamics`. `Window`: maintenance-window gate.
- `Configure m seed a`: seed → directive, kept possibly pure.

## salmon-ops layer

- `Extension` (`Builtin/Extension.hs`) is every op's payload: `help`, `notes`, `ref`, `up`,
  `check :: IO CheckResult`, `down`, `dynamics`, and `managed` (a long-running action only
  `run serve` honours). `Op = OpGraph Identity Actions'`. Build nodes with `op`, from
  `noop`/`nodeps`/`deps`. `Nodes/Filesystem.hs` is the canonical small example.
- Drivers: `Actions/UpDown.hs` (sequential, `run up`/`run down`), `Actions/Concurrent.hs` (one
  thread per node, STM scheduling, no concurrency cap: only an edge, or a name both nodes declare with
  `Op/Exclusive.hs`, protects a shared resource),
  `Actions/Upkeep.hs` (continuous tending), `Actions/Serve.hs` (the long-running loop: a `World`
  of ledger + magma + per-node state).
- Failure containment: a failed `up` blocks its dependants; a failed `down` blocks its
  predecessors. A node appears once however many paths reach it. Cycles are reported `Blocked`.
- `serve`: every command runs `stopTending` first; machines tend only while the loop is idle.
  HTTP reads (`/dag`, `/status`, `/history`) bypass the inbox and never stand a machine down.
  A `managed` node is invisible to both passes and its machine is kept across commands. Moving a
  declaration is `up` new then `down` old, not `only`.
- Paths are matched, never listed (`Query.Outline`): the declared graph is a tree and paths
  double with every diamond.
- `/openapi.json` is hand-written with drift tests (`Test/ServeApiSpec.hs`): a new report
  constructor, renamed field or new route must be added to the document and the goldens
  (`Test/ReportJsonSpec.hs`).

## Conventions for node authors

None enforced by types; every builtin follows them.

- **Idempotent `up`.** Prefer `replace`/set verbs; else `IF NOT EXISTS` guards; else shell
  check-then-act; else append-if-missing. When the tool has no set verb (`nft add rule`), detect
  the effect in `check` instead (`Netfilter.rule`).
- **`up` must throw to fail.** `withBinary`/`untrackedExec` do this on non-zero exit. With
  `withBinaryIO` use `Binary.checkExitCode`; a nested `upTree` must have its `Bool` checked and thrown.
- **`check` semantics.** `Success`/`Completed`: effect in place, skip. `Failure`: apply. `Unknown`:
  ran and could not tell (use for transitional states; under `serve` it restarts nothing).
  `Immaterial`: the default with no `check`, meaning asking costs what applying costs; `up` runs
  each pass and under `serve` the node parks and is watched by nothing. Only a node's `check` can
  notice its effect going away. Adding a check changes `run up` for existing callers (a satisfied
  node stops being re-applied), so it is a deliberate decision.
- **Secrets.** Report text, `help`, `notes`, argv and failure text are public. Secret bytes are
  read at `up`/`check` time, never at graph build, and never appear in any of those, **nor does
  any digest of them** (a keyed HMAC where a fingerprint is needed, see Quadlet). Recipes take
  pre-provisioned paths and never choose a transport. A command whose output may hold a secret
  stays `captured` (`Binary.Routing` has no global streaming switch).
- **No child inherits stdin.** Under `serve` stdin is the command channel. Use
  `Binary.execDetached`/`detachedStdin`, never `callProcess` or a bare `createProcess`; gcloud
  runs with `--quiet`.
- **Nodes that destroy data are guarded by identity, not by a marker file**: Postgres system
  identifier before any `rm -rf`/rewind; `salmon-template:`/`salmon-clone:` comments before a
  drop; ownership markers before a GCP delete; never take over or delete what salmon cannot
  prove it made (exception: a DNS record set's name+type is the effect site and is taken over).
- **Nothing names a primary or decides a machine is dead.** Patroni/HAProxy nodes render
  members; `PostgresPair` needs the operator's `pair_may_discard`/`pair_reseed` to discard data.
  Under Patroni the chain is salmon → systemd → Patroni → Postgres: nothing on a member starts,
  promotes or reconfigures Postgres, and a `run up` after a failover changes nothing (T3;
  `resources/patroni.md`).
- **Do not change what existing declarations render.** New options default to rendering nothing
  (same file, `ref`, `help`, `notes`), usually pinned by hash in the specs, because a changed
  representative or unit file restarts running services.
- **A node that takes an `Invoker` puts `invoker_runAs` in its `mkRef` key** (`RunAs` is `Hashable`):
  `withInvoker` leaves `ref` alone, and one key for two identities is one effect site, so the fold keeps
  one and reports the other `Conflicting`. The `runs as` note only makes a change of identity visible.
  Converting an existing `withBinary` node, keep its old key for `RunAsSelf`. If it sets `cwd`, the
  target identity must be able to enter that directory (notes, `Nodes/RunAs.hs`).
- Directories shared by many nodes are their own node, created and never removed.
- A `deb`/`debs` node's `down` removes nothing: a package graph's `run down` is a no-op unless the graph opts in
  with `Debian.Package.packagesRemovedOnDown` (a guarded removal, refused if apt would take anything undeclared).
  `packagesKept` wrappers stay and change nothing (notes).
- An `fmap` over an `Op` reaches its dependencies too; apply extras to the one node with `amendNode`.
- Prefer amending `defaultSupervision` over spelling out every field.

## The seed → directive → ops CLI

Every binary reads its command with `CommandLine.parseCommandLine` (not `execParser`: it sets UTF-8 on the
console, file names and argv first, `Salmon.Builtin.Console`) and runs it with `CommandLine.execCommandOrSeed`
(`salmon-apps/src/Migrator.hs` is the worked example):

```sh
my-salmon config <seed-args...>     # seed -> JSON directive on stdout
my-salmon run up|down|tree|dag      # JSON directive on stdin
my-salmon run up --ask              # ask a person the open questions; without it they are listed, exit 75
my-salmon run questions | answer NAME ...
my-salmon query plan [--only P] [--exclude P] > FILE; my-salmon run up|down --plan FILE   # both with the same directive on stdin
my-salmon run serve [--listen PATH] [--http PATH] [--http-tcp HOST:PORT --tls-cert F --tls-key F --token-file F]
                    [--acme-domain NAME --acme-directory URL --acme-state-dir DIR ...]   # instead of --tls-cert/--tls-key
                    [--follow REGISTRY --label L ... [--follow-key K.pub --follow-cache D --follow-switch D]] [--journal FILE] [--status-sink PATH|URL] [--json]
```

`serve` reads seeds as lines: `up|only|down <seed args>`, `clear`, `converge`, `supervise on|off`,
`status`, `history`, `fetch`, `force|recheck|pause|resume [--select P]`, `quit`. `--json` swaps the
text reporters for one JSON object per line (`Salmon.Reporter.Tagged`). To build a binary: a
`seed` type, a JSON `Spec`, a `Configure IO seed Spec`, and a `Track' Spec`.

## Where things are

Details for each are in `resources/module-notes.md` under the same names.

| Area | Code | Spec / guide |
|---|---|---|
| Per-node state machines, upkeep, supervision | `Actions/{Concurrent,Upkeep,Serve}.hs`, `Op/{Status,Mailbox,Supervision}.hs` | `specs/per-node-state-machines*.md`, `resources/serve-supervision.md` |
| serve socket, HTTP, events, web UI, TLS, its own certificate | `Actions/Serve/{Socket,Http,Events,StatusSink,Certificate}.hs`, `salmon-ops-acme/`, `salmon-ops/ui/`, `Client/` | `specs/generic-server.md` |
| Declarations kept across a restart of `serve` (`--journal`) | `Actions/Serve/Journal.hs` | `specs/pull-mode.md`, `resources/serve-supervision.md` |
| Pull mode (registries, scheduler, cache, signatures, a document naming its binary) | `Actions/Follow.hs`, `Actions/Follow/` | `specs/pull-mode.md` |
| Guarded risky operations (preconditions, park, hold siblings) | `Builtin/Guarded.hs`, `Op/Guard.hs` | `specs/pg-patroni.md` |
| Asking a person (questions, answers, `--ask`); Google's consent screen | `Builtin/Question.hs`, `Actions/Ask.hs`, `Op/Question.hs`, `Nodes/Gcp/ConsentScreen.hs` | `specs/prompting-a-person.md` |
| Query, selectors, rewrites, one systemd reload a pass | `Actions/{Query,PlanRun}.hs`, `Op/{Rewrite,Gather}.hs` | `specs/advance-querying.md` |
| Graph fixture and scaling profiles | `Test.GraphFixture`, `salmon-ops-recipes/bench/GraphProfiles.hs` | `resources/graph-profiles.md` |
| What 1000 services cost on one machine: apply times, memory, what breaks first | `experiments/service-scale/` | `resources/service-scale.md` |
| Processes, output routing, node logs, daemons | `Builtin/Nodes/{Binary,Daemon,Detached}.hs`, `Builtin/NodeLog.hs` | `specs/salmon-as-init.md` |
| Postgres, replication, templates | `Nodes/Postgres.hs`, `SreBox.PostgresTemplate` | |
| CDC: logical decoding prerequisites, PeerDB peers and mirrors into ClickHouse | `Nodes/Postgres/Logical.hs`, `Nodes/PeerDB.hs`, `Nodes/ClickHouse.hs` | |
| Databases on request: the worker of the database service | `SreBox.DatabaseService`, `SreBox.DatabaseService.Request`, `salmon-apps/src/DatabaseWorker.hs` | `specs/database-service.md`, `resources/database-service.md` |
| Postgres pair / switchover | `SreBox.PostgresPair`, `SreBox.PostgresPairPrereqs` | `specs/pg-switchover.md`, `resources/postgres-pair.md` |
| Patroni, etcd, cluster config, preferred leader, rolling maintenance, pgBackRest, HAProxy; `salmon-control-plane`'s `cp_patroni` | `Nodes/{Etcd,Patroni,Patroni/*,PgBackRest,Haproxy}.hs`, `salmon-apps/src/ControlPlane/Patroni/` | `specs/pg-patroni.md`, `resources/patroni.md` |
| systemd services, jobs, timers | `Nodes/Systemd.hs`, `Nodes/Systemd/Job.hs` | |
| Podman, quadlets, registry logins | `Nodes/Podman.hs`, `Nodes/Podman/Quadlet.hs` | |
| Waiting for a service to answer (probe, deadline) | `Nodes/Readiness.hs` | |
| AppArmor local overrides (relax/tighten a shipped profile; Layer 0 only) | `Nodes/AppArmor.hs` | |
| GCP (compute, DNS, load balancer, storage, secrets) | `Nodes/Gcp/` | `specs/gcloud-support.md`, `resources/gcp-toy-validation.md` |
| Scaleway Elastic Metal: a server that is there, an OS on it, ordering and deleting one; the guards to share with Instances (run once for real, its failures Layer 0 only) | `Nodes/Scaleway/{Core,Guard,CloudInit,ElasticMetal}.hs` | `resources/scaleway.md` |
| What a document alone can declare for a machine that follows with `salmon-init-locally` (files, services, containers, web sites behind a sign-in) | `SreBox.Recipes`, `salmon-apps/src/Initializer.hs` (`Directive`) | `resources/salmon-apps.md` |
| Running this salmon on a remote machine: self upload, bootstrap (binary per architecture, verified), the first setup of a machine here or over ssh, then its follower service (`salmon-init-locally`) | `Nodes/{Self,Bootstrap}.hs`, `SreBox.{Initialize,RemoteBootstrap,FollowService}` | `specs/pull-mode.md` |
| arm64: the emulator registered with the kernel, a static arm64 build through it (`salmon-arm64-build`) | `Nodes/Arm64Emulation.hs`, `SreBox.Arm64Build` | |
| Secrets delivery, non-secret remote files, deferred sub-graphs | `Nodes/{SecretDelivery,RemoteFile,Deferred}.hs` | |
| OpenBao secret store (`salmon-openbao`), a policy and credential per client, agents-exe's keys from it | `SreBox.OpenBao`, `SreBox.OpenBao.Client`, `SreBox.AgentsExe` (`KeySource`) | `resources/salmon-apps.md` |
| A language model for chat and tool calls (`salmon-llm`, llama.cpp), usable by agents-exe; the embedding server | `SreBox.LlmServer`, `Nodes/LlamaServer.hs` | `resources/salmon-apps.md` |
| pg_turret log shipping (experimental package, Layer 0 only) | `Nodes/PgTurret.hs` in `salmon-ops-recipes-experimental` | |
| kitchen-sink as the tunnel edge proxy, per-route ACME (experimental package, Layer 0 only) | `SreBox.KitchenSinkEdge` in `salmon-ops-recipes-experimental` | `specs/self-hosted-tunnel.md` |
| NetBird self-hosted control plane (experimental package, Layer 0 only) | `SreBox.NetbirdControlPlane` in `salmon-ops-recipes-experimental` | |
| Self-hosted tunnel: the edge (WireGuard hub, prune, microdns, ACME, nginx), the `salmon-tunnel` turnup, host spokes, the salmon-binary join kit (experimental package; Layer 2 against containers; of these only the Rust kit has run on a real machine, with `salmon-sites`' hub) | `SreBox.{TunnelEdge,TunnelTurnup,TunnelHost,TunnelKitJoin}` in `salmon-ops-recipes-experimental` | `specs/self-hosted-tunnel.md` |
| Persistent network namespaces, moving an interface in, running inside one; a service's egress pinned to a tunnel | `Nodes/NetNamespace.hs`, `SreBox.PinnedEgress` | `specs/netns-traffic-pinning.md` |
| Commands under another identity (`RunAs`, `Invoker`), file ownership | `Nodes/{RunAs,Binary,Filesystem}.hs` | `specs/multi-user-privilege-separation.md` |
| Sandboxing a service: systemd hardening, bubblewrap | `Nodes/{Systemd,Bwrap}.hs` | `specs/service-sandboxing.md` |
| Terraform outputs read into a seed (`cp_terraform`) | `SreBox.TerraformState`, `salmon-apps/src/ControlPlane/Terraform.hs` | `specs/terraform-integration.md` |
| Metrics agents and scrape targets (`cp_monitoring`) | `Nodes/Monitoring.hs` | `specs/pg-ha-control-plane.md` |
| Debian packages / apt index | `Nodes/Debian/Package.hs` | |
| Self-hosted buckette notifier (image from a pinned commit, migration job, quadlet) | `SreBox.BucketteNotifier` | |
| ClickHouse server (quadlet, drop-ins), databases, users, grants | `Nodes/ClickHouse.hs` | |
| Small projects (containers, apps behind a tunnel, sign-in fronts) and kitchen-sink sites behind one nginx, `salmon-sites` (experimental package; run on a public machine) | `SreBox.PublicSites`, `SreBox.TunnelledApp` in `salmon-ops-recipes-experimental` | |
| Many experiments from a laptop behind one sign-in, `salmon-publish` | `SreBox.Experiments`, `Nginx.Edge` (`edge_gate`), `SsoFront` (`ssoShared`), `SreBox.PublicSites` (`experiments`) | `resources/salmon-apps.md` |
| An agents-exe session shows its app with two tool calls (a design, nothing built; tries in `experiments/tunnel-desk/`) | | `specs/tunnel-desk.md` |
| Programs send mail through a provider (`salmon-mail-sending`): Postfix, SPF, DKIM, DMARC, asking DNS for them | `SreBox.MailSending`, `SreBox.MailSending.Dns`, `Nodes/{Postfix,DnsAnswers}.hs`, `Gcp.CloudDns.sharedRecordSet`, `Test.MailSending{,Lab}Spec` | `resources/mail-sending.md` |
| A mail server for sending, with accounts (`salmon-mail-server`): Postfix, Dovecot for passwords, rspamd for senders and DKIM, limits, reverse name and port 25 | `SreBox.MailServer{,.Types,.Files,.Accounts}`, `Nodes/{DirectMail,Postfix}.hs`, `Test.MailServer{,Lab}Spec` | `resources/mail-server.md` |
| A program with its database and its account on that mail server, from one file (`salmon-mail-server config stack`) | `SreBox.MailStack`, `Test.MailStack{,Lab}Spec` | `resources/mail-stack.md` |
| An ntfy server in a rootless container, for one reader and one writer (`salmon-ntfy`) | `SreBox.NtfyServer` | `resources/salmon-apps.md` |
| microdns, a delegated public zone, ufw | `SreBox.{MicroDNS,MicroDNSZone}`, `Nodes/Ufw.hs` | |
| Throwaway virtual machines for builds and tests | `SreBox.ThrowawayVms`, `scripts/throwaway-vm/` | `resources/remote-build.md`, `specs/dev-on-server.md` |
| WireGuard mesh, UPnP port mapping, NetBird peer | `SreBox.WireGuardMesh`, `Nodes/{PortMapping,Netbird}.hs` | `specs/wireguard-mesh.md` |
| qemu harness and live demo, guest trees built without root | `salmon-apps/src/QemuPgHaToy.hs`, `Test.PostgresVms`, `Nodes/Debian/RootlessTree.hs` | `specs/qemu-test-vms.md` |
| A small C++ service that boots, in three ways (example) | `examples/salmon-init-cpp/`, `MinimalImage.plainImage`, `Test.InitCpp{,Vm}Spec` | `resources/init-cpp-service.md` |
| Minimal machine image for one stateless job | `SreBox.MinimalImage`, `rs/salmon-minimal/`, `Test.MinimalImage{,Vm}Spec` | `specs/minimal-image.md`, `resources/minimal-image.md` |
| Network interface nodes over netlink (no `ip`), a small machine that salmon runs | `Nodes/NetInterface.hs`, `Builtin/Netlink.hs`, `SreBox.SmallMachine`, `Test.SmallMachine{,Vm,Network}Spec` | `specs/minimal-image.md` |
| A small machine that runs the programs a signed declaration names | `SreBox.SmallMachine.*`, `Test.GeneralMachine{,Vm}Spec` | `resources/minimal-image.md` |
| Rust clients of `serve --http` (experimental) | `rs/salmon-serve-client/`, `rs/salmon-gpui/`, `rs/fixtures/` | |
| agents-exe as a service behind the shared sign-in, its sessions in containers, `salmon-sites config agents` | `SreBox.AgentsExe`, `SreBox.AgentsExe.Sessions`, `Nginx.Edge` (`edge_sockets`), `SreBox.PublicSites` (`AgentsHere`) | `resources/salmon-apps.md` |
| Tunnel join kit (Rust, user-space WireGuard) | `rs/salmon-tunnel-kit/`, `rs/fixtures/join.json` | `specs/self-hosted-tunnel.md` |
| PID 1 (Rust): stage 0, reaper, signals, getty, reboot, `/etc/salmon-init.conf`, cmdline overrides, slot backoff; its image assembly; the node over it and the role supervisor (PID 2) | `rs/salmon-init/`, `Nodes/{InitImage,SalmonInit}.hs`, `Builtin/RoleSupervisor.hs`, `Test.{InitBootVmSpec,InitReattachVmSpec,FollowSwitchVmSpec}` (run) | `specs/salmon-as-init.md` |
| A Debian machine on `salmon-init`: network, sshd, Postgres; its disk | `SreBox.DatabaseMachine`, `Test.DatabaseMachineVmSpec` | `resources/database-machine.md` |
| Several such machines that follow one registry by label | `SreBox.FleetMachine`, `SreBox.DebianMachine` (shared), `Test.FleetMachineVmSpec` | `resources/machine-fleet.md` |

Vocabulary: **builtins** (near-atomic nodes), **recipes/apps** (combinations), **configs**
(evaluated on the commanding machine), **setup** (evaluated on the target), **prefs** (conventions).

## Working tree

Many *untracked* directories here (`git-repos/`, `images/`, `secrets/`, `certs/`, `tls/`,
`jwk-keys/`, `ssh-keys/`, `tokens/`, `wg-tmp/`, `acme/`, ...) are scratch space or credential
material for the author's personal infra. `git ls-files` is the source of truth. Do not read
from or write into them unless a task explicitly concerns them.
