# Revision history for salmon-apps

## Unreleased

* `salmon-ntfy` (new): an ntfy server of one's own, for notifications to one phone from one program (`SreBox.NtfyServer`).
* `salmon-fleet-machine` (new): the disk of a small fleet, the scripts that start its machines and its registry, and the program that runs
  each of them under `salmon-init` (`SreBox.FleetMachine`).
* `salmon-fleet status` shows `refused` for a host that did not take its newest document or binary, and says why on standard error.
* `salmon-database-machine` (new): the disk of a Debian machine without systemd, with ssh and Postgres, and the program that runs it
  under `salmon-init` (`SreBox.DatabaseMachine`).
* `salmon-minimal-image config plain` (new): an image of `salmon-init`, a configuration for it and programs, and nothing else.
  `salmon-machine config program --file` also takes an image's whole declaration, not only its `decl_spec`.
* `salmon-mail-server config stack --file FILE` (new): the mail server, a database and a program that uses both (`SreBox.MailStack`).
* `salmon-mail-server` (new): a mail server of one's own for sending, with an account for each program (`SreBox.MailServer`).
* `salmon-mail-sending` (new): programs of a machine send mail through a mail provider, with the SPF, DKIM and DMARC records of the
  domain (`SreBox.MailSending`).
* `salmon-microdns-zone config zone --records FILE` (new): TXT and CNAME records in the zone.
* `salmon-llm` (new): a language model for chat and tool calls on a machine, usable by agents-exe (`SreBox.LlmServer`).
* `salmon-minimal-image config general`, `store`, `publish` and `config machine --follow` (new): a machine that runs the programs a
  signed declaration names, the disk it keeps them on, and the declaration itself. `salmon-fleet programs DIR` (new): what such
  machines run.
* `salmon-machine` (new): the supervisor of a small machine, or an interface of any Linux machine.
* `salmon-minimal-image config image --supervisor FILE` (new): the image run by such a supervisor. `config machine --nameserver` (new).
* `salmon-minimal-image` (new): the disk of a virtual machine that holds a kernel, `salmon-init`, a supervisor and one
  stateless job, and the small disk that gives a machine its address and secrets (`SreBox.MinimalImage`).
  `config programs` builds only its static programs, a static `salmon-init` among them.
* `salmon-throwaway-vms` (new): a machine that gives out throwaway virtual machines for builds and tests
  (`SreBox.ThrowawayVms`).
* `salmon-pg-backup`: a dump is readable by its owner alone, and a failed one no longer counts (`SreBox.PostgresBackup`).
  `--over USER@HOST --fetch-into` with a login that is not root now runs `rsync` there under `sudo`, without a password.
* `salmon-fleet sign --binary FILE --binary-url TEMPLATE` (new): the document names the binary that applies it.
* `salmon-init-locally --follow-switch` (new): the machine that follows replaces its own binary with the one a signed
  document names.
* `salmon-openbao` (new): an OpenBao secret store on a machine, and what its holders and operators do there (`unseal`,
  `setup-token`, `new-root-token`, `root-share`, `put`, `backup`, `restore`) (`SreBox.OpenBao`).
* `salmon-init-locally`: a document (or `run up`) can declare `{"recipes": {...}}`: files, services, containers and web sites
  (`SreBox.Recipes`). A machine that follows with this binary refuses a document whole when any entry of it is wrong;
  before, the good entries were applied. `check FILE` (new) reads a document before it is published. A setup directive
  is read and rendered as it was, but one with a field that is not a setup's is now refused.
* `salmon-publish` (new): publishes experiments from a laptop behind one shared sign-in, one command each
  (`SreBox.Experiments`; the server's half is `salmon-sites`, in the experimental package).
* `salmon-init-locally --remote USER@HOST`: the same setup on another machine over ssh; the binary and the
  directive are sent from here. `bootstrap` (new) is `config` and `run up` in one command. A local directive is
  the one it was. `--authorized-key-file` now refuses a file that is not one public key.
* `salmon-init-locally --follow REGISTRY --label L --follow-key KEY.pub`: the machine, this one or a remote one, then
  follows the registry by itself, as a systemd service running this binary or another salmon one (`--follow-binary`).
* `salmon-arm64-build` (new): one of this repository's executables built for arm64, static, in an emulated
  container (`config build`), and the emulation itself (`config emulation`, root: a setting of the host's kernel).
* `salmon-microdns-zone` (new): microdns serving one delegated DNS zone on the machine's public address
  (`SreBox.MicroDNSZone`).
* `salmon-control-plane` (new): a Postgres pair with its prerequisites, or a Patroni cluster (`cp_patroni`), application
  instances spread over its bouncers, nginx load balancers and an optional Cloud DNS fan-out, unfolded from one JSON
  declaration (`config --file F`; `ControlPlane.*`), its addresses read from Terraform's outputs if asked. The Patroni
  variant ran end to end on three qemu guests; the pair is Layer 0 only.
* `salmon-dev-host`, `salmon-guest-fixtures` (new): what the container and VM tests need on a development machine.
* `salmon-gpu-train`, `salmon-buckette-gate` (new): a disposable GPU training run and its budget gate. Layer 0 only.
* `salmon-patroni-rootfs --guest N`, `--owner USER`: one tree at a time, built without root.
* `salmon-migrator config template|clone --conninfo STR --admin-password-file PATH`: the server is reached through an
  admin's connection string. Without the options the directive is the one it was.
* `salmon-pgpair --start-at-boot`: `SreBox.PostgresPair`'s `pair_start_at_boot`. Without the flag the
  directive is the one it was.
* `salmon-database-worker` (new): opens small Postgres databases for programs that ask, gives each a login, and closes them
  (`SreBox.DatabaseService`). The first part of `specs/database-service.md`; not for real data yet.
* Builds with GHC 9.12.5 and 9.14.2 too (`base <4.23`). 9.10.3 stays the compiler it is made with.

## 0.5.0.0 -- 2026-12-13

Requires `salmon-ops ^>=0.5.0.0` and `salmon-ops-recipes ^>=0.5.0.0`; every binary gets their
changes (see their changelogs). Breaking for code using the library's `Report` and `PgPair`
records (new fields).

* `salmon-report`: `--domain D --caa ISSUER` (repeatable) adds a read-only CAA finding per CA:
  may ISSUER issue for D and `*.D`, by the RFC 8659 walk (`Report.Caa`). A directive from before
  `domCaa` still reads.
* `salmon-fleet keygen --alg KIND`: ECDSA (P-256/384/521) or RSA (2048/3072/4096) signing keys;
  Ed25519 stays the default.
* `salmon-pgpair --keep-lost-member-slot`: `SreBox.PostgresPair`'s `pair_keep_lost_member_slot`.
  Without the flag the directive is the one it always was.
* `salmon-gcp-toy`, `salmon-toy-qemu-pg-ha`: follow the new `Gcp.Compute` fields (no mark).

## 0.4.0.2 -- 2026-12-06

No change to the code. Requires `salmon-ops-recipes ^>=0.4.0.2`, so `salmon-pgpair` gets the
`PostgresPairPrereqs` apt-get update fix.

## 0.4.0.1 -- 2026-12-05

No change to the code. Requires `salmon-ops ^>=0.4.0.1` and `salmon-ops-recipes ^>=0.4.0.1`, so
its binaries get the attached-certificate read fix of `salmon-ops`.

## 0.4.0.0 -- 2026-12-01

Requires `salmon-ops ^>=0.4.0.0` and `salmon-ops-recipes ^>=0.4.0.0`.

* `salmon-toy-clickhouse`: Keeper, a replicated cluster, migrations `ON CLUSTER`, backups and a
  restore drill, under rootless podman.
* `salmon-gcp-toy`, `salmon-pgpair`, `salmon-pg-backup`, `salmon-toy-qemu-pg-ha`: follow the new
  fields of `salmon-ops` (`Gcp.Compute.Instance`, `Gcp.LoadBalancing.ApplicationLoadBalancer`) and
  `salmon-ops-recipes` (`SreBox.PostgresPair.Bouncer`).

## 0.3.0.0 -- 2026-10-31

No change to the code. Requires `salmon-ops ^>=0.3.0.0` and `salmon-ops-recipes ^>=0.3.0.0`;
every binary's `run serve` gains `--once`, `--linger`, `--json-log`, `--no-supervise` and
`--up-directive` from `salmon-ops`.

* Every external dependency now carries a PVP upper bound.

## 0.2.0.0 -- 2026-10-23

Breaking: exported functions of `GcpToy`, `PgPair` and `QemuPgHaToy` changed. Requires
`salmon-ops ^>=0.2.0.0` and `salmon-ops-recipes ^>=0.2.0.0`.

* New `salmon-cloudrun`: a Cloud Run turnup from one declarative file.
* New `salmon-pgvector-demo`: `SreBox.PgVectorDemo` as a binary, with a read-only `search`.
* New `salmon-report`: read-only capability probes (DNS setup, STUN mapping type, hairpin NAT,
  inbound reachability from a second vantage point, nmap on declared targets).
* New `salmon-docs-sync`: detect `docs/` drift, regenerate, commit and push.
* `salmon-tui`: a live tail of what a node writes.
* `salmon-gcp-toy`: load balancer, Cloud DNS and a quadlet-served tier; instance run limit.
* `salmon-toy-qemu-pg-ha`: a VM harness driven live through `run serve --http`.

## 0.1.0.0 -- 2026-10-01

* First release.
