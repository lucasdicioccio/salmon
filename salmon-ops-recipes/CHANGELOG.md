# Revision history for salmon-ops-recipes

## Unreleased

* `SreBox.NtfyServer` (new): an ntfy server in a rootless container of an account of its own, for one reader and one writer, each
  held to topics with one beginning. Password and token are made on the machine. No sign-up, no attachments.
* `SreBox.FleetMachine` (new): Debian machines without systemd, all from one disk, that read what they run from one registry by their
  label: web servers, and a front before them. Run in qemu only, seven at a time, for minutes.
* `SreBox.DebianMachine` (new): what it shares with `SreBox.DatabaseMachine`, which renders what it did. `DatabaseMachine.initConfig`
  is now there, and takes the program's path.
* `SreBox.DatabaseMachine` (new): a whole Debian without systemd that `salmon-init` starts: its network, sshd for one's key, and Postgres
  as its own user with its database, reached from outside with a password and TLS. Host key and password are made by the machine when it
  first starts. The disk is made once and never written again. Run in qemu only, for minutes. `SreBox.MinimalImage` exports `sha256Text`
  and `sha256File`.
* `SreBox.MinimalImage.plainImage` (new): an image of `salmon-init`, a configuration for it and programs, which nothing limits.
  The other images are made of the same files as before. `DiskParts` and `diskOf`, what all of them are made with, are exported.
* `SreBox.WireGuardMesh`, `SreBox.WireGuardVpn.serverVpn`: under `run serve` an interface that was re-created gets its private key and
  port back. **`run up` no longer runs `wg set` for them when both are in place** (`WireGuard.server`'s new `check`, `salmon-ops`).
* `SreBox.MailStack` (new): a program with its database and its account on a mail server, from one declaration. The passwords are made
  there and reach the program in a file of variables that root alone can read; a changed one restarts it.
  `SreBox.MailServer.mailServerWith` and `SreBox.Recipes.recipesAfter` (new) are what it needed; nothing else renders differently.
  Tried in a closed test network only, with a stand-in for the program: no message was ever delivered to a real mailbox.
* `SreBox.MailServer` (new): a mail server of one's own for sending. Programs log in over TLS, each with an account: a password made on
  the machine, the addresses it may write from, a limit an hour. Own DKIM keys. Direct delivery, or through a mail company.
  Tried in a closed test network only: no message was ever delivered to a real mailbox.
* `SreBox.MailSending` (new): programs of a machine send mail through a provider: Postfix on the loopback address, its queue, a login
  over TLS with the name checked, a limit an hour. `SreBox.MailSending.Dns` (new): the domain's SPF, DKIM and DMARC records, made,
  checked, written in Google's DNS or printed. Tried in a closed test network only: no message was ever delivered to a real mailbox.
* `SreBox.MicroDNSZone`: `zone_records` (new field), TXT and CNAME records in the zone. Without them the same files are rendered.
* **`SreBox.LlmServer`: a key file emptied after `run up` no longer opens the server at its next start.** The service looks at the file
  before each start and does not start without a key; the journal says why. **The drop-in `salmon-llm-NAME.service.d/salmon.conf` changes,
  so the next `run up` restarts the language model once.**
* `SreBox.MicroDNS` without `unit_fresh`: a second identical `run up` no longer restarts microdns. The same files are rendered.
* `SreBox.LlmServer` (new): a language model for chat and tool calls, llama.cpp's server with an OpenAI-style endpoint: the model
  by its digest, held to a declared memory and refused beforehand when it does not fit, with a key, on this machine or a
  private network.
* `SreBox.SmallMachine.{Programs,Store,Sealed,Keeper,Publish}` (new): a small machine that runs the programs a signed declaration names.
* `SreBox.SmallMachine` (new), `SreBox.MinimalImage.imageWith`: a small machine whose supervisor is salmon, which brings the
  network up and then runs one program. A machine disk can name servers to resolve with (`machine_nameservers`).
* `SreBox.MinimalImage` (new): machine images for one stateless job without a distribution, a shell or a login, from pinned
  inputs, with the list of every file read back from the finished disk.
* `SreBox.ThrowawayVms` (new): a machine that gives out virtual machines over a unix socket, each gone with its caller's
  connection, a fixed number at once, with limits and a network that reaches public addresses only.
* `SreBox.PostgresBackup`: **with the defaults the scheduled dump never worked**: the job runs as `postgres` and its script
  called `sudo -u postgres`, which `postgres` may not use. The script now uses sudo only when it runs as somebody else
  (no sudo rights are given to anybody). A folder of dumps that root made, and that holds nothing else, is given to the
  job's account (new node, only when `pgb_osUser` is not `root`). A scheduled run that fails now shows: it leaves a mark
  in the folder that the freshness check reports, and a `salmon-pg-backup` line in the system log. **The next `run up`
  rewrites `backup-DATABASE.sh` of every scheduled declaration** (root's jobs too, for the mark); the cron entry is the
  same, and the script of a one-off dump of a fixed timestamp renders what it did.
* `SreBox.PostgresBackup`: a dump that failed halfway kept a dump's name and counted as a recent backup. The script now
  writes under another name and renames the file once it is whole. **Dumps are for their owner alone** (`0600`, in a folder
  created `0700`), those already there included: a reader under another account needs `sudo`. The script of existing
  declarations changes at the next `run up`; it now needs `flock`, `mktemp`, `sync` and `mv -T` (Debian's base system).
* `SreBox.FollowService.Follower` gained `follow_switch`: the service may replace its own binary with the one a signed
  document names. `False` renders what it did.
* `SreBox.OpenBao`, `SreBox.OpenBao.Client` (new): an OpenBao server in a container, initialised with its holders' OpenPGP keys
  so that salmon never has a share nor the root token in the clear, with a policy and a credential per client.
* `SreBox.AgentsExe.KeySource` gained `FromOpenBao` (breaking for code that matches it): a key read from such a store.
* `SreBox.AgentsExe`: **an endpoint declared without a key renders `"key": ""`** and not `"none"`, which is how agents-exe is told
  that there is none on purpose. The next `run up` of such a declaration restarts agents-exe once. Others render what they did.
* `SreBox.Recipes` (new): files, systemd services, containers and web sites behind a sign-in, as data with a strict reading
  that names the wrong field.
* `SreBox.FollowService`: when no document is applied in time, the reason one was refused is among the words it fails with.
* `SreBox.AgentsExe` (new): `agents-exe serve` as a hardened systemd service from a description of its agents, endpoints and
  keys, with a second endpoint and key for compactions, reachable by the proxy that signs visitors in and by nobody else.
* `SreBox.AgentsExe.Sessions` (new), `Agents.agents_sessions`, `Agent.agent_image`: each conversation of an agent in a rootless
  Podman container of its own, from an image built or pulled for the service's account, with limits on what it reaches and on
  disk. `Nothing` renders what it did.
* `SreBox.RemoteBootstrap.Options` gained `there_before` (nodes the remote run waits for, e.g. files to send). `[]` renders
  what it did.
* `SreBox.Experiments`, `SreBox.Experiments.Names` (new): a laptop's experiments in rootless containers, each on a network of
  its own, behind one gateway and one tunnel.
* `SreBox.TunnelJoin` (new): the tunnel's `join.json`, moved here from the experimental package's `SreBox.TunnelKitJoin`,
  which exports it as before.
* `SreBox.SsoFront`: `ssoShared` (one session for a domain and the names below it) and the upstream `NoUpstream` (the front
  only answers whether somebody is signed in). `Nothing` renders what it did.
* `SreBox.RemoteBootstrap` (new): runs a directive on a machine that has no salmon yet, over the operator's ssh.
* `SreBox.FollowService` (new): `run serve --follow REGISTRY` as a systemd service, of the system or of a user.
* `SreBox.Initialize`: the password lock and the ownership of `/home/salmon` are checked, and skipped when they
  hold; they were re-applied on every run. `publicKeyLine` (new).
* `SreBox.SsoFront`: `ssoClientIdEnvFile` takes the client id from an environment file, and `googleConsent` makes the
  question that asks for it ("Salmon.Builtin.Nodes.Gcp.ConsentScreen"). `Nothing` renders what it did.
* `SreBox.SsoFront`: `AllowEmailsFile` (the allowed e-mails in a file of the caller's, for private addresses), `ssoMessage` (a
  sentence on the sign-in page and on the page of a refusal) and `ssoPrivateAccounts` (who signs in is not in the front's log
  and not told to the upstream). Off, they render what they did.
* `SreBox.PostgresPair`: a member rewound while the new primary was finishing the checkpoint of its promotion could be
  left asking for ever for WAL that checkpoint had recycled. The rejoin now waits for that checkpoint (some seconds;
  minutes on a busy primary) before `pg_rewind`. No declaration renders differently.
* `SreBox.PostgresPair`: a member rewound onto an idle primary could refuse connections until somebody wrote there. The
  rejoin now has the primary write one small record. No declaration renders differently.
* `SreBox.MicroDNSZone` (new): microdns as the authoritative server of one delegated zone.
* `SreBox.MicroDNS`: `UnitOptions` gained `unit_dns_bind_address`, `unit_web_bind_address`, `unit_hardening` and
  `unit_fresh` (breaking for code building the record without `defaultUnitOptions`); the defaults render what they did.
* **`SreBox.PostgresPair`: a member that comes back is not started at boot**, so a former primary cannot return as a second one.
  `pair_start_at_boot` restores it. A `pair_seed` left declared no longer holds up a failover, and two running primaries are
  looked for before any client is moved.
* Breaking for code that matches or builds these: `PostgresPair.Pair` gained `pair_server_settings` and `pair_start_at_boot`,
  `Bouncer` `bouncer_server_login_retry`, `Observed` `o_standby_signal`, `Report` `LeftToRole` and `SeedLeftToRole`;
  `MigrateStyle` gained `MigrateWith`.
* `SreBox.PostgresTemplate`: `remoteTemplate` (over a connection string) and `templateAs` (new).
* `SreBox.WireGuardMesh.hostOp` and `SreBox.WireGuardVpn.serverVpn` keep the private key on `run down`; it used to fail on the
  key's directory. The recipes keep their Debian packages on `run down`.
* New: `SreBox.AppInstance`, `SreBox.DnsFanout`, `SreBox.TerraformState`, `SreBox.PinnedEgress`, `SreBox.SsoFront`,
  `SreBox.BucketteNotifier`, `SreBox.Arm64Build`, `SreBox.GuestFixtures`, `SreBox.PostgresVmRootfs`, and
  `SreBox.Gcp.TrainingRun` with `SreBox.Gcp.BucketteGate` (Layer 0 only: never run against GCP).
* `SreBox.DatabaseService`, `SreBox.DatabaseService.Request` (new): databases on one Postgres 16, opened and closed as a role that is
  not a superuser, from requests of a less trusted program; each has one login, made from a verifier, that reaches nothing else.
* Builds with GHC 9.12.5 and 9.14.2 too (`base <4.23`). 9.10.3 stays the compiler it is made with.

## 0.5.0.0 -- 2026-12-13

Requires `salmon-ops ^>=0.5.0.0`, whose exports changed and some of whose nodes render
differently (see its changelog: `Routes.route` refs, WireGuard peer notes, the authored services'
down, the Quadlet image node). Recipes built on them re-apply those nodes once.

Breaking for code building these records with record syntax (new fields); a JSON directive
without them reads as before and renders what it did:

* `SreBox.PostgresPair`: `pair_keep_lost_member_slot` (opt-in): the Promote step first gives the
  standby a physical slot for the member it replaces, so that member can be rewound and rejoin.
  The probe's `o_slots` is now `[Slot]` (name, WAL status, activity, retained bytes), and
  `Degraded` names the primary's slot for an absent peer. Layer 0 only.
* `SreBox.WireGuardMesh`: `peer_keepalive` and `peer_follow_endpoint` on a peer,
  `link_follow_endpoint` on a link; `Mesh.hostOpWith` (the key node is the caller's).
* `SreBox.MicroDNS`: `systemdMicroDNSWith` and `UnitOptions` (`unit_watch_zone`,
  `unit_prerequisites`); `systemdMicroDNS` is `systemdMicroDNSWith defaultUnitOptions` and renders
  what it did. `unitTarget`, `unitFilePath`, `zoneFilePath` are exported.

New:

* `SreBox.TunnelSidecar`: a join kit as a podman sidecar sharing a service's network namespace,
  its key watched with the quadlet's keyed HMAC. Hardened by default (`DropCapability=ALL`,
  read-only root, no new privileges); `sidecarHardened = False` is the opt-out.
* `SreBox.KitchenSinkRefresh`: POSTs to a kitchen-sink site's refresh hook with a bearer token
  read from a file at call time and passed to curl on stdin (never in argv or reports).
* `SreBox.Gcp.VmProvision`: `provisionedVmReading` (generalises `provisionedVmReadingHost`, which
  is its identity case); the `mkdir` of an upload directory stands on the ssh probe.

Fixes:

* `SreBox.JWTSigning`: `signHmac` no longer prints the HMAC signing key to stdout. A signing
  failure now fails `up` (it was dropped and `up` succeeded with no token). `Secrets.HexDecoded`
  is accepted; `Secrets.Hex` keeps using the hex text itself as the key, so tokens are unchanged.
* `SreBox.WireGuardVpn.clientVpn`: the `0.0.0.0/1` route is ordered after the host route pinning
  the VPN server.
* `SreBox.PostgresMigrations`: the uploads into the directories the preparation creates wait for
  it.

Tests: Layer 0 and Layer 2 cases for the above; Unix sockets of the tests are bound in a short
temporary directory. `Test.SelfUploadSpec` needs `salmon-ops:salmon-ops-self-upload-fixture`
(`build-tool-depends`).

## 0.4.0.2 -- 2026-12-06

Requires `salmon-ops ^>=0.4.0.1` (unchanged).

* `SreBox.PostgresPairPrereqs`: when a package is missing, refresh the apt lists once
  (`apt-get update`) before installing it. A fresh image with stale lists (e.g. GCE Ubuntu 24.04,
  no universe index) failed "Unable to locate package pgbouncer" on every run. A machine that
  already has every package still does no apt work. Covers the members' and the bouncer's
  packages; the rendered prerequisite script changes accordingly.

## 0.4.0.1 -- 2026-12-05

No change to the library's own code. Requires `salmon-ops ^>=0.4.0.1`.

* Tests (Layer 0, fake gcloud) for a failed read of an attached certificate, which need the fix in
  `salmon-ops` 0.4.0.1.

## 0.4.0.0 -- 2026-12-01

Requires `salmon-ops ^>=0.4.0.0`.

Breaking for code that builds a `SreBox.PostgresPair.Bouncer` with record syntax (two new fields);
a JSON directive without them reads as before.

* `SreBox.PostgresPair.Bouncer`: `bouncer_default_pool_size` and `bouncer_max_client_conn`
  (optional, defaulting to the 20 and 200 the ini always had), written to the bouncer's
  `pgbouncer.ini` and checked by `bouncerProblems` (positive, pool not above the client limit).

## 0.3.0.0 -- 2026-10-31

No change to the library's own code. Requires `salmon-ops ^>=0.3.0.0`, whose exports changed.

* Every external dependency now carries a PVP upper bound.
* Tests for the ClickHouse, PeerDB and `run serve` start-up/`--once`/`--json-log` additions of
  `salmon-ops` (Layer 0; Layer 2 under podman, PeerDB opt-in with `SALMON_TEST_PEERDB=1`).

## 0.2.0.0 -- 2026-10-23

Breaking: `SreBox.PostgresPair`'s records and some exported functions changed. Requires
`salmon-ops ^>=0.2.0.0`.

* `SreBox.PostgresPair`: one bouncer routing several databases, `hostssl` and SCRAM for
  replication and rewind, a member's SSH address separate from its replication address, every
  script under one `sudo` when the SSH login is not root.
* New `SreBox.PostgresPairPrereqs`: what a pair assumed was done first, as nodes.
* New `SreBox.PgVectorDemo`: index a directory of text and images into pgvector with a
  llama-server, clip.cpp or a model-free stand-in embedder, and search it by cosine distance.
* New `SreBox.WireGuardMesh`: declared peers, groups and policies unfolded per host.
* New `SreBox.Gcp.PlakarGcsBackup`; `SreBox.Gcp.VmProvision` exports the startup script that makes
  an instance trust the SSH CA.

## 0.1.0.0 -- 2026-10-01

* First release.
