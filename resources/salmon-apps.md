# The salmon-apps binaries

`salmon-apps` is the package of shipped binaries: each one is a small `Main`
over a recipe or a reader, and this page has one entry per binary, saying what
it is for, what its seed looks like, the shortest command line that does
something, and what of it has actually been run.

Most of them speak the protocol every salmon binary shares
(`Salmon.Builtin.CommandLine`): `config <seed args>` prints a JSON directive,
and `run up|down|tree|dag|serve` reads one on stdin.

```sh
salmon-X config <seed args> | salmon-X run tree   # what would be declared
salmon-X config <seed args> | salmon-X run up     # converge it
salmon-X config <seed args> | salmon-X run down   # tear it down
salmon-X run serve --http PATH                    # keep converging; seeds arrive as lines
```

Four do not, because they converge nothing: `salmon-fleet` and `salmon-tui`
read what other binaries report, `salmon-report` has a driver of its own that
only ever runs `check`s, and `salmon-buckette-gate` answers one question asked
by a training run.

## Getting them

`salmon-migrator`, `salmon-pgpair`, `salmon-fleet` and `salmon-tui` are
published as prebuilt, stripped binaries on
[GitHub Releases](https://github.com/lucasdicioccio/salmon/releases),
linux-x86_64 only:

```sh
curl -fsSL https://github.com/lucasdicioccio/salmon/releases/latest/download/salmon-pgpair-linux-x86_64 -o salmon-pgpair && chmod +x salmon-pgpair
```

Every other binary here is build-from-source only, being a demo, a test
harness or an internal tool rather than something to depend on:

```sh
cabal build salmon-apps            # all of them
cabal list-bin salmon-gcp-toy      # where one of them landed
```

## How "what has been run" is meant

The repository's tests come in layers (see `salmon-ops-recipes/test/Test/Harness.hs`):
**Layer 0** is pure or in-process (the graph a seed declares, rendered scripts
and argument lists, parsers); **Layer 2** runs real recipes in disposable
podman containers or user-scope systemd; **Layer 3** boots qemu VMs. A binary
said to be "Layer 0 only" has had its declarations checked and nothing it
declares actually applied by a test. Where something was run by hand, the
entry says so, and says against what.

## At a glance

| Binary | For | Released | Exercised |
|---|---|---|---|
| `salmon-migrator` | Postgres migrations, template databases, clones | yes | `template` in a VM (Layer 3); template/clone nodes in a container (Layer 2) |
| `salmon-pgpair` | a Postgres primary/standby pair whose primary is declared | yes | switchovers under a writing client in VMs (Layer 3); TLS modes by hand in containers |
| `salmon-pg-backup` | a `pg_dump` now, or the cron job that keeps taking one, here or over ssh | no | `dump --over` and `schedule` in a VM (Layer 3) |
| `salmon-database-worker` | small Postgres databases for programs that ask: open, a new login, close | no | against PostgreSQL 16 in a rootless container, as a role that is not a superuser (Layer 2) |
| `salmon-control-plane` | a Postgres pair or a Patroni cluster, bouncers, application instances, load balancers and DNS from one JSON file | no | the Patroni variant end to end in VMs (Layer 3); the pair variant Layer 0 only |
| `salmon-pgvector-demo` | index a directory into pgvector, then search it by similarity | no | Layer 0; the recipe's nodes once in a container (Layer 2), not through the binary |
| `salmon-init-locally` | the salmon user, its sudoers entry, an authorized key, on this machine or on another over ssh; then a service that follows a registry, whose documents can declare files, services, containers and web sites | no | the remote runs, and each kind of a document, against throwaway Ubuntu containers (Layer 2) |
| `salmon-openbao` | an OpenBao secret store whose keys only its holders have, with one credential per client; agents-exe's keys can come from it | no | a real server in a rootless container (Layer 2), and the binary by hand as root in a container |
| `salmon-llm` | a language model for chat and tool calls on a machine, llama.cpp with an OpenAI-style endpoint and a key; agents-exe can use it | no | by hand as root in a container with systemd: a 3B model, chat and tool calls from agents-exe |
| `salmon-mail-sending` | programs of a machine send mail through a mail provider, with SPF, DKIM and DMARC in DNS | no | the real Postfix and microdns with a stand-in provider, in containers (Layer 2) |
| `salmon-mail-server` | a mail server of one's own for sending, with an account for each program | no | the real Postfix, Dovecot, rspamd and microdns with stand-ins for a receiver and a mail company, in containers (Layer 2) |
| `salmon-microdns-zone` | one delegated DNS zone served on this machine's public address | no | by hand on a rented machine, for a zone really delegated to it |
| `salmon-throwaway-vms` | throwaway virtual machines for builds and tests, given out by this machine | no | by hand on a rented machine, with real builds and test runs |
| `salmon-fleet` | the controller's side of pull mode: fold status documents, make and use signing keys | yes | Layer 0 |
| `salmon-tui` | a terminal client of `run serve --http` / `--http-tcp` | yes | its client library against a real in-process server; the screen has no test |
| `salmon-report` | a read-only report of what a network can do (DNS, CAA, ports, NAT, reachability) | no | end to end on loopback; no real NAT or gateway |
| `salmon-gcp-toy` | a tiered, throwaway exercise of the GCP builtins | no | tiers 0 and 1 against a real project; several later options not yet |
| `salmon-cloudrun` | Cloud Run services, secrets and a load balancer from one JSON file | no | once against a real project, without the load balancer (Layer 4) |
| `salmon-gpu-train`, `salmon-buckette-gate` | a disposable GPU training run on a GCE instance, and the budget gate it can ask | no | Layer 0 only |
| `salmon-publish` | experiments from a laptop, each under its own name behind one GitHub sign-in | no | in containers (Layer 2); 24 at once against a virtual machine as the server, with a stand-in for GitHub |
| `salmon-desk` | the app of an agents-exe session, shown from a laptop behind that same sign-in with two tool calls | no | the program, podman and the laptop's gateway in containers, with stand-ins for agents-exe and the tunnel (Layer 2) |
| `salmon-sites config agents` | agents-exe behind the sign-in of `salmon-sites`, with its agents, endpoints and keys, and a container per conversation (experimental package) | no | end to end in a virtual machine, with stand-ins for GitHub and the LLM services |
| `salmon-toy-qemu-pg-ha` | the `salmon-pgpair` demo on three qemu guests it makes itself | no | the one-shot demo; the `run serve` session not with guests booted |
| `salmon-toy-clickhouse` | a ClickHouse cluster under rootless podman: Keeper, replicas, migrations, backups, a restore drill | no | Layer 0; the same graphs against podman (Layer 2, opt-in) and by hand through the binary |
| `salmon-patroni-rootfs` | the root filesystems of the three-VM Patroni test harness | no | builds what that harness boots; no test of its own |
| `salmon-dev-host` | the packages, capability grants and smoke root filesystem the container and VM tests need | no | Layer 0, and applied on one development machine |
| `salmon-guest-fixtures` | the binaries the VM tests copy into guests, built in a container so that they load there | no | builds what those tests run |
| `salmon-minimal-image` | a virtual machine's disk with a kernel, `salmon-init`, a supervisor and one stateless job, and the small disk with a machine's address and secrets | no | images built and booted in qemu, with a stand-in job (Layer 3, opt-in) |
| `salmon-machine` | the supervisor of such a machine when salmon runs it: the network, then one program; or an interface of any Linux machine | no | booted in qemu, its network nodes also in a network namespace of a Debian (Layers 2 and 3, opt-in) |
| `salmon-database-machine` | the disk of a Debian without systemd, and what runs in it under `salmon-init`: network, sshd with a key, Postgres | no | booted in qemu, restarted, stopped and cut off with a client writing (Layer 3, opt-in) |
| `salmon-arm64-build` | a static arm64 build of one of this repository's binaries, compiled under emulation | no | two binaries built in a VM and run under emulation; no real arm64 machine |
| `salmon-docs-sync` | rebuild, commit and push this website when its sources change | no | runs on this repository |

## Postgres

### salmon-migrator

Applies SQL migrations to a Postgres database on a Debian-like machine, in two
sets: *superuser* migrations, run first as the `postgres` system user, and
*owner* migrations, run as the database's owner role with a password read
from a file. Three subcommands share that shape:

- `migrate` moves a live database forward in place;
- `template` builds a template database from the same migrations: created
  from nothing, migrated, then locked (`IS_TEMPLATE`, no connections), skipped
  while the migration files are unchanged and dropped and rebuilt when any of
  them changes; it refuses to replace a database salmon did not build as a
  template;
- `clone` copies a database from such a template (one per preview branch,
  say); `--retain` keeps it on `down`, without it `down` drops it; it refuses
  to touch a database salmon did not itself clone.

The `apt-get` installs are batched by a registered rewrite, so under
`run serve` they are collected across every declaration the server holds.

```sh
salmon-migrator config migrate --db app --db-owner app --db-passfile /etc/app/db.pass \
  --superuser-root migrations/superuser --owner-root migrations/owner \
  | salmon-migrator run up
salmon-migrator config template --db app_template --db-owner app --db-passfile /etc/app/db.pass | salmon-migrator run up
salmon-migrator config clone --db preview_my_branch --template app_template --retain | salmon-migrator run up
```

**Run:** `config template` is driven through the real binary on a real
Postgres in a qemu VM (`Test/MigratorTemplateSpec.hs`, Layer 3): build, skip
when unchanged, rebuild on a changed migration, and plain-SQL clones of the
result. The template and clone nodes underneath are run against a container
(`Test/PostgresTemplateSpec.hs`, Layer 2). No test drives `config migrate` or
`config clone` through the binary itself. Code:
[`Migrator.hs`](../salmon-apps/src/Migrator.hs).

### salmon-pgpair

A two-machine Postgres pair with a *declared* primary, and a pgbouncer that
follows it. Moving the primary is an edit to one word of the seed, not a
procedure: a pass makes the machines agree with it (pause the bouncer, stop the
old primary cleanly, promote the other, repoint the bouncer, rejoin the old one
through `pg_rewind`). A failover with a lost member is refused unless
`--may-discard` names the side whose writes may be lost; `--seed` builds one
side from the other the first time; `--reseed` allows re-cloning a standby that
has fallen too far behind. A member's cluster is not started at boot (the
next pass starts it); `--start-at-boot` restores that per pair, at the cost of a
returning former primary booting as a second primary. Run it from a machine
that is neither member.

It assumes what it does not provision, because a recipe that ships secrets
picks a transport for everybody: a cluster on both machines, pgbouncer and its
`userlist.txt` on the bouncer, and the `.pgpass` files it names on all three
(`SreBox.PostgresPairPrereqs` declares that layer for a binary composing the
pair as a library; this one does not).

```sh
salmon-pgpair config --primary A --a HOST_A --b HOST_B --bouncer HOST_C | salmon-pgpair run up
salmon-pgpair config --primary B --a HOST_A --b HOST_B --bouncer HOST_C | salmon-pgpair run up   # the switchover
```

`--conn-security plain|tls-scram|tls-cert` (with `--tls-ca`,
`--tls-verify-full`, `--tls-server-cert`/`--tls-server-key`) sets what the
replication and rewind connections between the two machines must be.
`--keep-lost-member-slot` makes a promotion first give the new primary a
replication slot for the member it replaces, so that member can be rewound
and rejoin rather than be re-seeded (bounded by `max_slot_wal_keep_size`).
Without it the directive is the one it always was.

**Run:** the binary is driven in qemu VMs with a client writing through the
bouncer while the primary moves twice (`Test/PgPairDemoSpec.hs`, Layer 3).
The `--conn-security` modes were exercised by hand on two Debian trixie
containers (Postgres 17), not in the qemu tier. The full story, including what
it refuses and why, is the [Postgres pair guide](postgres-pair.md). Code:
[`PgPair.hs`](../salmon-apps/src/PgPair.hs).

### salmon-pg-backup

Takes a Postgres dump, or installs the `cron.d` job that keeps taking one
(and takes one immediately, so a broken credential shows now rather than at
03:17 tomorrow). With `--over USER@HOST` it uploads *itself* to that machine,
runs there with the same directive, and with `--fetch-into DIR` pulls the dump
back; the target needs nothing beyond `rsync`, `bash` and a Postgres client.
The dump's timestamp is frozen in the directive on the controlling machine, so
both ends name the same file and re-running the same directive is a no-op.

A dump gets its name only once it is whole, so a failed run leaves nothing
that counts as a backup. It is readable by its owner alone (`0600`, in a folder
created `0700`); dumps already there are closed too, at the next `run up`. A
login other than root in `--over` therefore needs `sudo` without a password on
that machine, for the uploaded binary and for `rsync`.

Credentials never go on a command line: `--pgpass`, `--pg-service-file` with
`--pg-service`, or `--client-cert`/`--client-key`/`--client-ca` become libpq
environment variables, and the default is peer authentication over the local
socket. The binary creates none of those files.

```sh
salmon-pg-backup config --database app | salmon-pg-backup run up                         # dump here, now
salmon-pg-backup config --database app --action schedule | salmon-pg-backup run up       # daily, at 03:17
salmon-pg-backup config --database app --over root@db1 --fetch-into ./dumps | salmon-pg-backup run up
```

**Run:** `--action dump --over` (upload, dump, fetch, the row found in the
fetched file) and `--action schedule` (the `cron.d` entry) against a real
Postgres in a qemu VM (`Test/PgBackupSpec.hs`, Layer 3); the generated script
and the freshness verdict are Layer 0 (`Test/PostgresBackupSpec.hs`), and the
script is also run against a real Postgres in a container, with a dump that
fails halfway (`Test/PostgresBackupRunSpec.hs`, Layer 2). The
`--gcs-bucket` copy and the non-peer credential modes are not in those tests.
Code: [`PgBackup.hs`](../salmon-apps/src/PgBackup.hs).

### salmon-control-plane

A whole Postgres deployment from one JSON file: the database tier, PgBouncer
machines, application instances spread over them, nginx load balancers and an
optional Cloud DNS name over those. The database tier is the pair of
`salmon-pgpair`, or a Patroni cluster when the declaration has a `cp_patroni`
key. `config` refuses with every problem it finds. `run up` runs on the
commanding machine, copies this binary to each machine over ssh and calls it
there. Secrets are never moved: each is a file already on the machine that
reads it.

```sh
salmon-control-plane config --file deployment.json | salmon-control-plane run tree
salmon-control-plane config --file deployment.json | salmon-control-plane run up
```

Addresses can come from Terraform's outputs (`cp_terraform` in the file, or
`--terraform-outputs PATH` for a captured `terraform output -json`). The
Patroni declaration, its opt-ins and what they need first are in the
[Patroni guide](patroni.md#turning-up-a-cluster-with-salmon-control-plane).

**Run:** the Patroni variant end to end on three qemu guests, with a client
writing through a switchover and the loss of the leader's guest
(`Test.PatroniControlPlaneVmsSpec`, Layer 3). **Not run:** the pair variant on
any machine (Layer 0, and `config` and `run tree` by hand), a Cloud DNS call,
a live Terraform root. Code:
[`ControlPlane.hs`](../salmon-apps/src/ControlPlane.hs).

### salmon-database-worker

Opens small databases on one Postgres for programs that ask, gives each a login that reaches nothing else, gives it another one, and closes it
keeping the data. It is the first part of the [database service](../specs/database-service.md): the program that listens to others, backups and removal are not
written, so it is not for real data yet. Requests come one at a time or from a folder it follows; the
[operator's guide](database-service.md) has the setup, the catalogue and the answers.

```sh
w="salmon-database-worker --catalogue /etc/salmon-database/catalogue.json"
$w config --entry small-postgres --id k3v9x2m4 --login 1 | $w run up
$w config --entry small-postgres --id k3v9x2m4 --closed  | $w run up
```

**Run:** the binary and its nodes against PostgreSQL 16 in a rootless container, as a role with `CREATEDB CREATEROLE` only (Layer 2,
`Test/DatabaseWorkerSpec.hs`, `Test/DatabaseServiceSpec.hs`). **Not run:** another version of Postgres, a real server. Code:
[`DatabaseWorker.hs`](../salmon-apps/src/DatabaseWorker.hs).

### salmon-pgvector-demo

`SreBox.PgVectorDemo` as a binary: walk a directory, embed each file, upsert
the vectors into a pgvector table of a local cluster, and search them by cosine
distance. The embedder is one of three: `--hash-dimension N` (a sha256
stand-in with no meaning, so the whole path runs with no model), a llama.cpp
server (`--llama-*`), or clip.cpp (`--clip-*`). Rows record their embedder, a
second pass embeds only what changed, and nothing is ever deleted (rows of
removed files are counted as stale). `search` reads the same directive on stdin
and never writes.

```sh
t=salmon-pgvector-demo
$t config --dir ./notes --hash-dimension 64 | $t run up
$t config --dir ./notes --hash-dimension 64 | $t search --text "wal archiving" --limit 5
```

**Run:** Layer 0 (`Test/PgVectorDemoSpec.hs`), and the recipe's nodes once in
a `debian:trixie` container with PostgreSQL 17 and the stand-in embedder
(Layer 2, on 2026-10-17). **Not run:** the binary beyond `config` and
`run tree`, `search` from the binary, any real model, the PGDG source, `serve`.
The details are in the [module notes](module-notes.md). Code:
[`PgVectorDemo.hs`](../salmon-apps/src/PgVectorDemo.hs).

## Machines and fleets

### salmon-init-locally

The salmon setup of a machine: a `salmon` user in the `sudo` group with no
password, `/etc/sudoers.d/salmon` granting it passwordless sudo, its home
directory, and, with `--authorized-key-file`, one public key appended to its
`authorized_keys`.

This machine:

```sh
sudo salmon-init-locally bootstrap --authorized-key-file ~/.ssh/id_ed25519.pub
```

Another one, over ssh, from here and with nothing to type there:

```sh
salmon-init-locally bootstrap --remote ubuntu@HOST --authorized-key-file ~/.ssh/id_ed25519.pub
```

`bootstrap` is `config` and `run up` in one command; both still work, and take
the same flags (`salmon-init-locally config ... | salmon-init-locally run up`).
It exits 0 only when everything worked.

With `--remote`, the key file is read here, then: ssh and passwordless sudo
are tried, and without them the run ends with nothing sent; the binary is sent
and its SHA-256 compared there, unless it is there already; it runs there under
sudo with the directive on its standard input. Its reports show here as they
happen, as `remote: ...` lines.

- **The login** needs passwordless sudo (or to be `root`). Its own
  `authorized_keys` is not touched.
- **ssh** never asks anything. Log in once by hand first, to check the host
  key, or give `--known-hosts FILE` to have a new one accepted into that file.
  A key with a passphrase must be in the agent. `--identity FILE` and
  `--ssh-option KEY=VALUE` (`Port=2222`) are there for the rest.
- **The binary** must run on the target: use a static one, which runs on any
  Linux of its architecture. It is built in a container, and sends itself:

  ```sh
  salmon-guest-fixtures config build --static --target salmon-init-locally --out DIR | salmon-guest-fixtures run up
  DIR/musl-static/salmon-init-locally bootstrap --remote ...
  ```

  For a target of another architecture, `--binaries MANIFEST` names a build
  per architecture (`salmon-arm64-build` makes the arm64 one):

  ```json
  { "commit": "<commit>",
    "binaries": { "linux-x86_64":  {"path": "init-x86_64",  "sha256": "<64 hex digits>"},
                  "linux-aarch64": {"path": "init-aarch64", "sha256": "<64 hex digits>"} } }
  ```

A second run changes nothing. `run down` removes nothing of the setup on a
remote machine.

#### Then have it follow a registry

`--follow` adds a second step: the machine applies what its
[registry](serve-supervision.md#12-pull-mode---follow) says from then on, by
itself, and nobody connects to it again to change it.

```sh
salmon-fleet keygen --out fleet.jwk          # once; fleet.jwk stays here
salmon-init-locally bootstrap --remote ubuntu@HOST --authorized-key-file ~/.ssh/id_ed25519.pub \
  --follow git+https://git.example/fleet.git#main:hosts --label web --follow-key fleet.jwk.pub \
  --follow-binary ./my-salmon
```

Here `my-salmon` is any salmon binary; the registry's documents are in its
words. It is sent, verified, and run as `salmon-follow-my-salmon.service`
(`run serve --follow ...`, as root, enabled at boot). The command ends once
the service has fetched a document for each label, and says which:

```
remote: [5e0c1f2a] salmon-follow-my-salmon.service runs and follows web (document web@42)
```

If there is none after `--follow-wait` seconds (60), it exits non-zero with the
service's last words. The service stays and keeps trying. Give
`--follow-wait 0` for a machine whose document comes later.

- **Again, with a newer binary, key or label**: the service restarts once. Again
  with nothing changed: it does not. A binary that does not run there is refused
  before it replaces the one in use.
- **Newer binaries without connecting again**: with `--follow-switch`, a document
  may [name the binary that applies it](serve-supervision.md#a-document-that-brings-its-own-binary---follow-switch).
  It needs a `--follow-key`: whoever holds that key can then run any program on the
  machine, with the service's rights.
- **A machine set up already**: `--follow-only` leaves the salmon setup out.
- **Without root**: `--follow-as-user` makes it a service of the login, with that
  login's rights and no sudo. It survives a logout and a reboot only if
  `loginctl enable-linger` is on for the login; the command says so when it is not.
- **Without `--follow-binary`** the machine follows with `salmon-init-locally`
  itself, which [runs files, services, containers and sites from a
  document](#what-a-machine-runs-from-a-document-alone). `--follow-binaries MANIFEST --follow-name NAME` is for a machine of
  another architecture.
- **Keys**: `--follow-key [LABEL=]FILE` is read here and only a public key is
  accepted. Documents that nobody signed are applied only with
  `--follow-unsigned`.
- **A registry that needs a login** is a git one, with `--follow-credential PATH`: a
  file you have put on that machine before, `chmod 600`. For `git+ssh://` it is
  an ssh private key (the server's host key must be known there too); for
  `git+https://`, a line `https://USER:TOKEN@HOST`. salmon tells git the path and
  never reads the file. The other registries are asked without a login. An
  address with a user, a password or a `?query` in it is refused.
- **When the registry does not answer** the service applies the last documents it
  had, and keeps asking. On a new machine it has none and waits.
- **While it runs**, everything is in `/var/lib/salmon-follow/NAME` (or
  `~/.local/state/salmon-follow/NAME`): `status.json`, which `salmon-fleet status`
  reads, and `serve.sock`, which takes the commands of `run serve`. The document
  wins over changes made by hand: say `pause` there, or stop the service, first.
- **To take it back**: the same options to `config`, then `run down`. That
  removes the service and its directory. With `--remote`, the setup stays; on this
  machine, `run down` takes the setup down as well unless `--follow-only` is given. What the documents
  made stays: publish a document with no seeds first to have it undone.

A seed taken out of a document while the service is stopped is not undone when it
starts again: `run serve` does not remember what it had declared before.

**Run:** `Test.InitializerSpec`: Layer 0, and Layer 2 against an Ubuntu 24.04
container with only an sshd and sudo. `Test.FollowServiceSpec`: Layer 0, and
Layer 2 under a user's systemd. `Test.FollowRemoteSpec`: Layer 2, over ssh to an
Ubuntu 24.04 container that boots with systemd, including its restart. Not run:
a real machine or VM, an arm64 target, a registry over `git+ssh://`, and an
`https`, `dns` or bucket registry under this service. Code:
[`Initializer.hs`](../salmon-apps/src/Initializer.hs), over
`SreBox.Initialize`, `SreBox.RemoteBootstrap` and `SreBox.FollowService`.

#### What a machine runs from a document alone

A machine that follows with `salmon-init-locally` itself (no `--follow-binary`)
runs files, services, containers and web sites that a document describes.
Nobody writes Haskell for it. A whole example:

```sh
salmon-fleet keygen --out fleet.jwk
salmon-init-locally bootstrap --remote ubuntu@HOST \
  --follow git+https://git.example/fleet.git#main:hosts --label web --follow-key fleet.jwk.pub --follow-wait 0
```

Then write `web.json`:

```json
{"salmon": 1, "id": "web@1", "seeds": [{"directive": {"recipes": {
  "files": [
    {"path": "/etc/hello/index.html", "contents": "<h1>Hello</h1>\n"},
    {"path": "/opt/clock.sh", "mode": "0755", "contents": "#!/bin/sh\nwhile date > now; do sleep 1; done\n"}
  ],
  "services": [
    {"name": "clock", "command": ["/opt/clock.sh"]}
  ],
  "containers": [
    {"name": "hello", "image": "docker.io/library/nginx:1.29-alpine",
     "ports": [{"host": 8080, "container": 80}],
     "volumes": [{"host": "/etc/hello", "container": "/usr/share/nginx/html", "read_only": true}]}
  ],
  "web": {
    "certificate": "/etc/tls/example.pem", "certificate_key": "/etc/tls/example.key",
    "sign_in": {
      "name": "auth.example.org", "domain": "example.org",
      "provider": "github", "allow": ["alice", "bob"], "client_id": "Iv1.0123456789",
      "client_secret_file": "/etc/sso/client-secret", "cookie_secret_file": "/etc/sso/cookie-secret"},
    "sites": [
      {"name": "hello.example.org", "port": 8080}]}
}}}]}
```

and publish it:

```sh
salmon-init-locally check web.json                                  # says what is wrong, and where
salmon-fleet sign --key fleet.jwk --label web < web.json > hosts/web.json
git add hosts/web.json && git commit -m 'web@1' && git push
```

To change the machine, change the document and its `id`, and publish it again.
What is taken out of it is taken off the machine. Its status document
(`salmon-fleet status`) names the last document it applied.

| In `recipes` | Fields (those in *italics* can be left out) |
|---|---|
| `files` | `path`, `contents`, *`mode`* (`"0644"`), *`owner`*, *`group`* |
| `services` | `name`, `command` (an absolute path, then its arguments), *`user`*, *`directory`*, *`env`*, *`env_file`*, *`restart_on`* |
| `containers` | `name`, `image` (whole, with its registry), *`command`*, *`ports`* (`host`, `container`, *`public`*), *`env`*, *`env_file`*, *`volumes`* (`host`, `container`, *`read_only`*), *`auth_file`*, *`restart_on`* |
| `web` | `certificate`, `certificate_key`, *`sign_in`*, *`sites`* (`name`, `port`, *`open`*) |
| `web.sign_in` | `name`, `domain`, `provider` (`github` or `google`), `allow` (logins or addresses) or `allow_file`, `client_id`, `client_secret_file`, `cookie_secret_file`, *`image`*, *`port`* (4180) |

- **A document with a mistake changes nothing.** All of it is read first. The
  service's journal has the path of the wrong field
  (`$.seeds[0].directive.recipes.containers[0].image`), and the machine keeps
  the document it had. A mistake that only the machine can see (an image that is
  not there, a port in use) stops that entry and what needs it, not the others.
- **Secrets are never in a document.** Put them in files on the machine first
  and give their paths. `env` is public; `env_file` is a file of `NAME=value`
  lines. A variable called like a secret (`DB_PASSWORD`) and a private key in
  `contents` are refused. A secret that everybody on the machine can read is refused too.
- **A service** runs under an account that systemd makes for it. It starts in
  `/var/lib/salmon-app-NAME`, the only place it can write to. With `user` it runs as that
  account of the machine, which must exist. It is `salmon-app-NAME.service`
  for `systemctl` and `journalctl`. Its command has to stay in the foreground.
- **A container** is `salmon-app-NAME` for `podman` and `systemctl`. Its ports are open to
  the machine only, unless `"public": true`. A directory of `volumes` is made when it
  is missing.
- **What restarts them**: a change of their own entry; of `env_file`; of a file in
  `restart_on`; and of a file of the document that the command names, or that is
  itself a volume. All the files of an entry are written before its services
  and containers start.
- **Sites** are behind the sign-in unless one says `"open": true`. nginx answers on 80
  and 443 for all of them with the one certificate, so it is a wildcard or names
  them all. Getting and renewing it is not done here; a renewed file is seen
  and nginx restarts. A machine whose nginx serves something already is left alone.
- **The sign-in** needs an OAuth application of the provider, with the callback
  `https://NAME/oauth2/callback`, `NAME` being the sign-in's. Its two secret files belong to user 65532, the sign-in's:

  ```sh
  printf %s 'the client secret' > /etc/sso/client-secret
  openssl rand -hex 16 | tr -d '\n' > /etc/sso/cookie-secret
  chown 65532 /etc/sso/*-secret && chmod 400 /etc/sso/*-secret
  ```

- **What stays** when an entry is taken out: directories of `volumes`, a service's
  `/var/lib/salmon-app-NAME`, images, and packages (`podman` and `nginx` are installed
  when needed). A file that was there before salmon is neither overwritten nor
  removed: the entry fails and says so.
- **It needs root**: not with `--follow-as-user`.
- **A newer field and an older machine**: a machine refuses a document with a
  field it does not know, whole, and keeps running what it had. So bring a
  newer `salmon-init-locally` to a machine (`bootstrap` again, or a document that names it, with
  `--follow-switch`) before a document uses a newer field, or give the machines that have it a label of their own.

It works without a registry too: `{"recipes": {...}}` on the standard input of
`salmon-init-locally run up`, and `run down` to take it back.

**Run:** `Test.RecipesSpec` and `Test.InitializerSpec` (Layer 0);
`Test.RecipesRemoteSpec` (Layer 2): an Ubuntu 24.04 container that boots with
systemd is bootstrapped, then each kind is published, changed and taken out, with
a wrong document, a file of somebody else's and missing secrets in between. **Not
run:** a real machine or VM, arm64, a sign-in that succeeds through a document (the
same front and nginx are tested against a stand-in for GitHub), Google, a
registry's login (`auth_file`), the installation of the packages. Code:
[`Recipes.hs`](../salmon-ops-recipes/src/SreBox/Recipes.hs).

### salmon-openbao

Runs [OpenBao](https://openbao.org), a store for secrets, in a container on the
machine it is run on, and gives each program that needs some a credential for
those and no others. It is made so that salmon never holds what opens the store.

You need an Ubuntu or Debian server, the binary there, and an OpenPGP key pair
for each **holder**, a person who keeps a share of the key that opens the store.
A holder's private key stays on a machine of theirs; the declaration has the
public one (`gpg --export --armor alice@example.org > alice.pub`).
`openbao.json`:

```json
{ "holders":
    [ {"name": "alice", "key_file": "alice.pub"}
    , {"name": "bob",   "key_file": "bob.pub"}
    , {"name": "carol", "key_file": "carol.pub"} ]
, "threshold": 2
, "root_holder": "alice"
, "clients":
    [ {"name": "operator",   "writes": ["agents-exe/*"]}
    , {"name": "agents-exe", "reads":  ["agents-exe/*"]} ] }
```

Alone? One holder and `"threshold": 1`. Who loses the shares loses the store:
nobody can open it without them, and salmon has no copy.

**The first time.** From a laptop, with the binary copied to the server:

```sh
salmon-openbao config --file openbao.json > openbao.directive   # public: no secret in it
ssh server sudo salmon-openbao run up < openbao.directive
```

It starts the server and initialises it, then stops with exit code 75, because a
person comes next:

1. Each holder fetches their file, `NAME.share.gpg` of `/etc/openbao/handover`,
   and keeps it. It is encrypted to them:
   `ssh server sudo cat /etc/openbao/handover/alice.share.gpg > alice.share.gpg`
2. Two of them open the store, each from their own machine:
   `gpg --decrypt alice.share.gpg | ssh server sudo salmon-openbao unseal`
3. `alice` gives the root token, for one use:
   `ssh server sudo cat /etc/openbao/handover/root-token.gpg | gpg --decrypt | ssh server sudo salmon-openbao setup-token`
4. `run up` once more. It sets the clients up, revokes the token and removes it.

`sudo salmon-openbao run up --ask < openbao.directive`, in a terminal on the
server, waits at each of these steps instead of stopping.

**A secret.** `/etc/openbao/clients/NAME.json` is a client's credential, root's
alone. Write with one that may, the value on standard input:

```sh
ssh server sudo salmon-openbao put --as /etc/openbao/clients/operator.json agents-exe/main < main.key
```

**agents-exe's keys from it**: in `agents.json` of
[`salmon-sites config agents`](#salmon-sites-config-agents), for an agents-exe on
the same server,

```json
, "keys":
    [ {"id": "main", "from": {"openbao":
        {"credential": "/etc/openbao/clients/agents-exe.json", "path": "agents-exe/main"}}} ]
```

(`"field"` says which field, `value` when not said). The key is read when
`run up` runs, so after writing another one, `run up` of agents-exe again. On
another machine than OpenBao's, copy the credential there; it has the address and
the certificate in it, and `"listen"` in `openbao.json` has to be an address
that machine reaches.

- **After a reboot the store is closed**, and after any other restart of the
  container: a new image, another address. Two holders do step 2 again. What
  runs already goes on: agents-exe starts from its own key file and does not
  ask OpenBao.
- **Other clients** (added, changed, removed) take a root token again, and there
  is none left. `ssh server sudo salmon-openbao new-root-token`, then two holders
  `gpg --decrypt bob.share.gpg | ssh server sudo salmon-openbao root-share`, then
  steps 3 and 4. A client taken out of the file loses its access and its
  credential.
- **A credential does not end by itself.** To replace one, remove its file, make a
  root token as above and `run up`: the old one stops working.
- **Backup**: `sudo salmon-openbao backup /somewhere/new`. It has the store,
  encrypted, and one credential, which reads no secret. Keep it like a key all
  the same.
- **Restore**, on a machine that has no store: the same declaration, the first
  time's steps 1 to 3 with that machine's new shares, then instead of step 4
  `sudo salmon-openbao restore /somewhere/new`. From there on the **old** shares
  count: open the store with them, make a root token as for other clients, and
  `run up`.
- **The store's data is gone** but the machine knows it had one: `run up` refuses
  to begin again and says which files to move away if that is what you want.
- **`run down`** stops the container and removes its unit. The store, the audit
  log (`/var/lib/openbao/audit/audit.log`, every request, never a secret in the
  clear), the certificate and the credentials stay.
- The audit log is not rotated. When its disk is full, OpenBao answers nothing.
- Holders declared later get no share: the shares are those of the first time.

**Run**: all of the above against a real OpenBao 2.7.4 with real `gpg` keys: by the
test suite as a user, and by hand with these commands as root inside a container
with systemd. agents-exe asked a stand-in for an LLM service with a key from the
store. **Not run**: a real server, ssh, a real reboot, an upgrade of the image.

### salmon-llm

A language model of your own for chat, with tool calls, on a server's processor:
[llama.cpp](https://github.com/ggml-org/llama.cpp) behind an OpenAI-style
endpoint. Nobody else sees the conversations, and there is no bill. Expect a
small model and slow answers (figures below).

You need: a server with systemd and `apt`, root on it, and memory for the model.
`llm.json`:

```json
{ "model":
    { "name": "granite-4.2-3b"
    , "url": "https://huggingface.co/ibm-granite/granite-4.2-3b-GGUF/resolve/c40945d71cd90f249a56985e8155551a9188dc30/granite-4.2-3b-Q4_K_M.gguf"
    , "sha256": "e0406663965846ae22a403456eb826ccce5f450840491f71952f18a7cb78e7d5"
    , "licence": "Apache-2.0" }
, "key_file": "/etc/salmon-llm/main.key"
, "memory_mb": 4096, "threads": 4, "context": 16384, "thinking": false }
```

On the server, as root, a key and then the model:

```sh
mkdir -p /etc/salmon-llm && (umask 077; openssl rand -hex 32 > /etc/salmon-llm/main.key)
salmon-llm config --file llm.json > llm.directive     # no secret in it
salmon-llm run up < llm.directive
```

`run up` ends when the model answers at `http://127.0.0.1:8080/v1`, to who has
the key and to nobody else. It starts again with the machine.

**agents-exe on it**: in `agents.json` of
[`salmon-sites config agents`](#salmon-sites-config-agents), for an agents-exe on
the same server, an endpoint and its key. Nothing else is needed:

```json
, "endpoints": [ {"name": "local", "url": "http://127.0.0.1:8080/v1", "key": "local"} ]
, "keys":      [ {"id": "local", "from": {"file": "/home/me/keys/llm"}} ]
```

and `"endpoint": "local", "model": "granite-4.2-3b"` in an agent, in its
`compaction`, or in both. The key's file is on the machine where you run
`salmon-sites config`: a copy of `main.key`, or that file itself without `--at`.

- **The model** is any GGUF file, for a model whose chat template has tool calls
  (`"tools": false` takes one without). It is downloaded once to
  `/var/lib/salmon-llm/models/DIGEST.gguf`, refused when its digest is another, and
  kept by `run down`. A machine without internet: put the file there first. Whether
  its licence suits you is yours to say; `licence` is only shown.
- **`memory_mb`** is all the service may use. Before anything is touched,
  llama.cpp says what the model takes with this context, and `run up` refuses,
  with the figure to give, when it is more than declared or than the machine has.
- **`context`** is the length of one conversation in tokens: system prompt, tools,
  tool results and answers. A longer one is refused by the server, so let the
  agent compact before: for 16384, an `at_bytes` of 30000. `"parallel": 2` answers
  two conversations at a time, each with a context, and its memory, of its own.
- **`threads`**: the number of real cores, or fewer to leave some to others.
- **`thinking`**: a model that reasons first does so for hundreds of tokens, which
  is slow here, and more often right. `false` turns it off, `true` on.
- **`prompt_cache_mb`** (0 when not said) keeps conversations that are not being
  answered, so that going back to one does not read it all again. It counts in
  `memory_mb`.
- **From another machine**, on a private network only, and with a certificate you
  provide, so that the key is not sent in the clear:
  `"listen": {"address": "10.0.0.5", "port": 8443, "tls": {"name": "llm.internal.example", "certificate": "/etc/tls/llm.crt", "key": "/etc/tls/llm.key"}}`.
  The endpoint is then `https://llm.internal.example:8443/v1`, and the other machine
  has to resolve that name and trust the certificate. An agents-exe with `sessions`
  needs `"reach": ["10.0.0.5:8443"]` too. Public addresses are refused, and `0.0.0.0`.
- **Another key**: write the file, `run up`. The server restarts, the old key stops
  working.
- **Another llama.cpp**: `"release": {"build": "bNNNN", "url": ..., "sha256": ...}`,
  the archive for the processor from its releases page. The one not named is 1.2.0
  (b13368) for x86-64. The one before stays in `/usr/local/lib/salmon-llm/main`.
- **Two models**: another file with another `"name"` and `port`.
- **It does not start**: `journalctl -u salmon-llm-main`. After three failed starts
  systemd stops trying, until the next `run up`. `no key can be read in ...`: the key
  file is empty, and without a key the server would answer everybody.
- **`run down`** removes the service and llama.cpp. The model, the account, the key
  and the Debian packages stay.

**How well it does.** The model above (3B, 4 bits, 2.2 GB, by IBM, Apache-2.0), on 4
threads of a Xeon E5-1410 v2 (no AVX2): it reads 20 tokens a second and writes 8.5, in
3.5 GiB. The first answer of a conversation with three tools takes half a minute,
a question with one tool call about ten seconds. Of 156 questions asked through
agents-exe, 142 were answered right: 116 of the 130 that needed tools. What failed:
two tools to use one after the other, two questions in one, the largest of a list
of numbers found by looking at it instead of with a command, twice a call
written as text, which nothing runs, and one run that ended with an error. With `"thinking": true` it was right on 29 of
30, against 25 of the same 30 without, but took a minute instead of twenty
seconds, and once thought for so long that agents-exe gave up (it waits ten
minutes). Do not take its answers on trust.
As the one that writes summaries it did poorly in the one try: the summary was
written, and the agent stopped short of the answer after it.

**Run** by hand, as root in a container with systemd, with a real agents-exe: chat,
tool calls, a wrong key, no key, a new key, a model that does not fit, a second
model with a certificate on a private address. **Not run**: a GPU (it is not used),
arm64, a real server's reboot, agents-exe set up by `salmon-sites config agents`
itself on this endpoint, `run serve`, `parallel` above 1.

### salmon-mail-sending

Programs of one machine send mail through a mail provider: a Postfix on the
loopback address with a queue, a login over TLS whose certificate is checked,
a limit an hour, and the domain's SPF, DKIM and DMARC records, printed or
written in Google's DNS or in microdns. It never receives. The guide is
[mail-sending.md](mail-sending.md).

```sh
salmon-mail-sending records --file mail.json
salmon-mail-sending config server --file mail.json | sudo salmon-mail-sending run up
```

**Run:** the real Postfix and microdns in containers, with a stand-in for the
provider and a receiver that judges the three. **Never tried:** delivery
to a real mailbox, so no real provider, domain, receiver or public DNS. Code:
[`MailSending.hs`](../salmon-apps/src/MailSending.hs).

### salmon-mail-server

A mail server for sending only: programs log in over TLS, each with its own
account, password, sender addresses and limit an hour. It signs with its own
DKIM keys and delivers to the receivers, or through a mail company. Nobody
sends without a login. The guide is [mail-server.md](mail-server.md).
`config stack` sets up a program and its database with it, from one file:
[mail-stack.md](mail-stack.md).

```sh
salmon-mail-server config keys --file server.json | sudo salmon-mail-server run up
salmon-mail-server records --file server.json
salmon-mail-server config server --file server.json | sudo salmon-mail-server run up
```

**Run:** the real Postfix, Dovecot, rspamd, policyd-rate-limit and microdns in
containers, with a receiver that judges SPF, DKIM and DMARC and a stand-in for
a mail company. **Never tried:** delivery to a real mailbox, so no real
receiver, domain, public DNS, reverse name, open port 25 or mail company. Code:
[`MailServer.hs`](../salmon-apps/src/MailServer.hs).

### salmon-microdns-zone

[microdns](https://github.com/lucasdicioccio/microdns) as the authoritative
server of one DNS zone delegated to this machine. It binds the public address
only, so the system's own resolver keeps loopback, and its API stays on
loopback. The microdns binary is an input, built from its `main`.

```sh
salmon-microdns-zone config zone --domain apps.example.org --nameserver ns.apps.example.org \
  --address 203.0.113.7 --microdns-bin ./microdns --ufw | sudo salmon-microdns-zone run up
```

`--ufw` adds the firewall rules for port 53 (it never enables ufw); `--name`
(repeatable) gives a name an address record of its own. `--records FILE` adds TXT and CNAME records (a JSON list, as
`salmon-mail-sending records --json` prints it). A restart loses the
records added through the API. `run down` keeps the state directory with its
secret.

**Run:** by hand on a rented machine, for a zone really delegated to it: `up`
twice, `down`, answers over UDP and TCP from outside, two certificates from
Let's Encrypt's staging service. **Not run:** a reboot, IPv6, `run serve`. The
details are in the [module notes](module-notes.md). Code:
[`MicrodnsZone.hs`](../salmon-apps/src/MicrodnsZone.hs).

### salmon-throwaway-vms

A machine that gives out throwaway virtual machines, for builds and tests:
`scripts/remote-build.sh --vm` asks for them. Each lives as long as its caller's
connection and leaves nothing behind; how many there are at once, their size and what
their network reaches are declared here, on the machine that runs them. It needs KVM, and
installs nothing: qemu, `passt` and nftables must be there.

```sh
t=$(cabal list-bin salmon-throwaway-vms)
$t config host --caller "$USER" > vms.json   # from the checkout, whose scripts/throwaway-vm it reads
sudo $t run up < vms.json
```

`run down` stops the machines and removes the units, the firewall table, the files and the images; the
system account it made stays. The guide is
[`remote-build.md`](remote-build.md#a-throwaway-virtual-machine). Code:
[`ThrowawayVms.hs`](../salmon-apps/src/ThrowawayVms.hs).

### salmon-fleet

The controller's side of pull mode (see the
[`run serve` guide](serve-supervision.md)). It writes nothing a host reads.

- `status DIR [--label L] [--stale SECONDS] [--json]` folds the status
  documents that each host's `run serve --status-sink` writes into `DIR`, one
  line per host. Tab-separated when piped; a bordered table on a terminal
  (`--pretty`/`--no-pretty` force either).
- `programs DIR` prints one tab-separated line per program that the machines
  among them run or were told to run (`salmon-minimal-image general`), and why
  one is not what was declared.
- `keygen --out FILE [--alg KIND]` writes a key pair as JWK files: `FILE`
  (mode 0600) and `FILE.pub`, which hosts are given as `--follow-key`. It
  refuses to overwrite an existing key. `KIND` is `ed25519` (the default),
  `p256`, `p384`, `p521`, `rsa2048`, `rsa3072` or `rsa4096`; ECDSA and RSA
  signatures differ at each signing, and hosts verify them all the same.
- `sign --key FILE [--label L] [--out FILE]` wraps the document on stdin in a
  signed envelope; a host following another label refuses it.
- `describe` and `run DIR` expose `status` alone as a one-shot JSON tool for
  other programs.

```sh
salmon-fleet status /srv/salmon-status
salmon-fleet keygen --out fleet.jwk
salmon-fleet sign --key fleet.jwk --label web < directive.json > signed.json
```

**Run:** Layer 0: the table and the tab-separated output are pinned by goldens
(`salmon-apps/test/Test/FleetSpec.hs`), and the fold and the signature format
are tested in-process with the status sink and pull mode
(`Test/StatusSinkSpec.hs`, `Test/FollowSignatureSpec.hs`). Code:
[`Fleet.hs`](../salmon-apps/src/Fleet.hs).

### salmon-tui

A terminal client of a running `run serve`: over the unix socket given to
`--http PATH`, or over `--http-tcp`'s TLS listener with a bearer token read
from a file (refused if others can read it) and, optionally, a pinned
certificate. It reads `/dag` once, follows `/events`, and draws the node table;
`enter` expands a node (help, notes, edges, last check, a live tail of its
output), `r` re-reads, `q` quits. Only a line typed after `:` touches the loop,
sent as a serve command; every other read bypasses it.

```sh
salmon-tui $XDG_RUNTIME_DIR/my.http
salmon-tui https://host:8443 --token-file token --cacert server.crt
```

**Run:** the client underneath (`Salmon.Client.Model`, `Salmon.Client.Http`)
is tested: QuickCheck properties of the model against a reference, and the HTTP
client against a real in-process server over TLS (`Test/ServeTlsSpec.hs`). The
`brick` screen itself has no automated test. Code:
[`Tui.hs`](../salmon-apps/src/Tui.hs).

### salmon-report

A read-only report of what a network can do, built from probes: each probe is
an ordinary node whose `check` gathers one fact, and the binary's own driver
runs every `check` concurrently with a per-probe timeout and never calls `up`.
Nothing is converged, and no third-party service is contacted unless declared:
there is no default target, server or port list.

- `--name`, `--tcp HOST:PORT`, `--echo URL`, and UPnP/NAT-PMP discovery of the
  gateway (`--no-upnp`, `--no-natpmp` to skip);
- `--domain D` with `--ns`, `--zone PROJECT/ZONE` (read with `gcloud`),
  `--record` and `--resolver`: is the domain delegated to the servers meant to
  serve it, do they agree, do declared names resolve as the zone says;
- `--domain D --caa ISSUER` (repeatable): may that certificate authority issue
  for `D` and `*.D`, by the CAA records from `D` up to its TLD (RFC 8659);
- `--nmap HOST:PORTS`: one unprivileged connect scan of one declared host;
- `--stun HOST:PORT`: the mapped address each declared STUN server sees, and
  whether the NAT's mapping depends on the destination;
- `--inbound HOST:PORT[@LISTEN]` with `--vantage-ssh [USER@]HOST`: does a
  connection from a second, declared machine arrive;
- `--hairpin [ADDR:]PORT[@LISTEN]`: does a connection to the gateway's
  external address on an already-mapped port come back in.

```sh
salmon-report config --name example.org --tcp example.org:443 | salmon-report run report
salmon-report config --nmap example.org:22,443 | salmon-report run report --json
```

**Run:** end to end on loopback (nmap scans, a stand-in STUN responder, a
stand-in `ssh` for the inbound probes, hairpin with discovery turned off), with
parsers on captured or standard fixtures. **Not run:** a real STUN server,
NAT or gateway, a real second machine over `ssh`, `upnpc` itself, and the
`--zone` read through `gcloud`. The filtering half of the NAT type is not done.
The per-probe detail is in the [module notes](module-notes.md). Code:
[`Report.hs`](../salmon-apps/src/Report.hs).

## Google Cloud

### salmon-gcp-toy

A throwaway, tiered exercise of the `Gcp.*` builtins against a real project,
in a sandbox meant to be deleted. Tiers are cumulative and ordered by cost:
**0** a project (created by default), billing, APIs, a bucket, a service
account, IAM, an Artifact Registry repository; **1** an image built with
podman, pushed, and deployed to Cloud Run; **2** a VM trusting a
salmon-generated SSH CA, onto which the binary uploads and runs itself;
**3** a regional external Application Load Balancer in front of that VM.
When the toy created the project, `run down` removes every resource one by one
and then deletes the project, which sweeps whatever a buggy `down` left.

```sh
salmon-apps/scripts/gcp-toy-validate.sh -- \
  --project salmon-toy-$(date +%s) --organization ORG_ID --billing-account BILLING_ID --tier 0
```

The script drives `up` → `up` → `down` and reports what each pass did;
`salmon-apps/scripts/gcp-toy-serve.sh` keeps the same binary under `run serve`.

**Run:** tiers 0 and 1 against a real project; those runs found the
eventual-consistency retries and the authfile fix the
[playbook](gcp-toy-validation.md) records. **Not run against a real project
yet:** the one-pass tier 2, the peer, the secret delivery, tier 3's container,
the DNS zone and the HTTPS balancer; the playbook lists each gap and what was
run instead. Code: [`GcpToy.hs`](../salmon-apps/src/GcpToy.hs).

### salmon-cloudrun

A Cloud Run turnup from one JSON file: the services (deployed from images
already in a registry), the account each runs as (`{"create": ID}` or
`{"email": ADDRESS}`), its plain environment, the Secret Manager secrets bound
to it as variables or files, the secrets the turnup itself makes (optionally
uploaded from a `source_file` path), and optionally a regional external
Application Load Balancer in front. An unknown key in the file is refused, and
`config` collects every problem it finds before printing anything. No secret
byte is in the file, the directive, a node's text or a command line.

`run down` removes only what is provably this turnup's and holds no data: the
services, which carry a `salmon-turnup=NAME` label, and the balancer's
resources. Secrets, service accounts, grants, the proxy-only subnet and the
APIs are kept, and their nodes say so.

```sh
salmon-cloudrun config --file turnup.json | salmon-cloudrun run tree
salmon-cloudrun config --file turnup.json | salmon-cloudrun run up
```

**Run:** once against a real project, without the load balancer
(`Test.GcpLive`, opt-in, 2026-12-22; the steps are in the
[playbook](gcp-toy-validation.md)). The parser, the refusals, the folded graph
and the deploy's argument list are Layer 0
(`salmon-apps/test/Test/CloudrunSpec.hs`). **Not run:** the load balancer. The
example file is in the module header of
[`Cloudrun.hs`](../salmon-apps/src/Cloudrun.hs).

### salmon-gpu-train

One training run on a GCE instance with a GPU, from one JSON file: the dataset
is copied to a bucket, the instance is made and runs a container, the outputs
are copied back, then the instance and the run's objects are deleted. Three
limits hold the cost: a maximum duration (GCP deletes the instance past it), a
cap on the estimate, and an optional budget gate asked before and during the
run. Outputs that could not be copied back block the deletion.

```sh
salmon-gpu-train config --file run.json | salmon-gpu-train run tree
salmon-gpu-train config --file run.json | salmon-gpu-train run up
```

**Layer 0 only.** The whole graph runs against fakes
(`Test.GpuTrainingRunSpec`); no gcloud command of it has been run, and nothing
was created or billed. Code: [`GpuTrain.hs`](../salmon-apps/src/GpuTrain.hs).

### salmon-buckette-gate

The budget gate of `salmon-gpu-train` against one Buckette bucket. It reads a
JSON question on standard input and answers with its exit code: 0 yes, 1 no, 2
undetermined. It holds the estimate when a run is admitted, renews the hold
while it trains, and commits what was spent at the end.

```sh
salmon-buckette-gate --base-url https://buckette.example --bucket BUCKET_ID --key-file /path/to/key < question.json
```

**Layer 0 only**, against a fake transport; never against a running Buckette.
Code: [`BucketteGateCli.hs`](../salmon-apps/src/BucketteGateCli.hs).

## Publishing from a laptop

### salmon-publish

Publishes experiments from a laptop, each under its own name, behind **one**
GitHub sign-in. An experiment is a container image or a port something already
listens on. The laptop needs rootless podman and a user systemd; nothing runs
as root, and no port is opened on it.

**Once, on the server** (it already runs `salmon-sites`, in the experimental
package, with a `tunnel`). Add to its `sites.json`:

```json
"experiments":
  { "sign_in":
      { "name": "signin", "provider": "github"
      , "image": "quay.io/oauth2-proxy/oauth2-proxy:v7.15.0"
      , "client_id_file": "/etc/example/github.client-id"
      , "client_secret_file": "/etc/example/github.client-secret"
      , "allow": ["alice"], "loopback_port": 9012 }
  , "laptops": [ {"spoke": "anna", "port": 8080} ] }
```

and the laptop to the tunnel's `spokes`, with the key `salmon-publish key`
prints on it. In the GitHub OAuth app, add **one** callback address,
`https://signin.proj.example.org/oauth2/callback`, with wildcard matching
**off**. Then:

```sh
salmon-sites config sites --file sites.json | sudo salmon-sites run up
sudo salmon-sites laptop-file --file sites.json --laptop anna   # no secret in it
```

**Once, on the laptop.** Put that output in `~/.config/salmon-publish/laptop.json`,
build the tunnel's image, start the gateway and the tunnel:

```sh
podman build -f rs/salmon-tunnel-kit/docker/Dockerfile -t localhost/salmon-tunnel-kit:1 rs/
salmon-publish laptop up
```

**Then, for each experiment**, one command and nothing on the server or at GitHub:

```sh
salmon-publish add demo --image docker.io/traefik/whoami --port 80 --relaxed
# https://demo-anna.proj.example.org
salmon-publish add notes --local-port 3000
salmon-publish list
salmon-publish remove demo
```

- **Names** are `EXPERIMENT-LAPTOP.DOMAIN`. The server sends every name that
  ends in `-anna` to anna's tunnel and to no other, so no laptop can take
  another's name, and a laptop tells the server nothing at all.
- **Everybody signs in, unless you say otherwise.** `--public` publishes
  without the sign-in, under another name, `demo-anna-public.DOMAIN`, and only
  if the server's file has `"public": true` for this laptop. Otherwise that
  name is a 404.
- **What an experiment can reach**: nothing but the visitor's requests. Not the
  internet (`--internet` opens it), not the laptop, the home network or another
  experiment. It never sees the sign-in's cookie, nor who is signed in. A
  container that needs capabilities or a writable image wants `--relaxed`.
- **`--local-port` confines nothing**: the program runs as you, as before.
- **Stopped** (`systemctl --user stop exp-demo`) or crashed, the name says so in about
  two seconds; when the laptop is away, in about three.
- **What is published**: `salmon-publish list`, `https://anna.DOMAIN/` (behind
  the sign-in), and on the server `salmon-sites published --file sites.json`
  for every laptop.
- After the server's reboot the names can stay away for about three minutes, until
  the tunnel gives its old session up.
- After the laptop's reboot the containers start with your session, or at boot
  with `loginctl enable-linger`.

What the shared sign-in cannot prevent: a page of an experiment runs in the
visitor's browser on a sibling name. It can sign the visitor out, and it can
send them to another experiment's page by a link; it cannot read that page,
post to it, frame it or call it. An account taken off the list keeps a session
it already has for up to 24 hours. Do not publish a page you would not open.

**Run** in containers (Layer 2: `Test.ExperimentsSpec`, `Test.ExperimentsEdgeSpec`)
and end to end, with 24 experiments, against a virtual machine as the server and
a stand-in for GitHub. An experiment that is a
small Go server takes 2.6 MiB in all. Not
run: a real GitHub account on the shared sign-in, and a laptop's real sleep.

### salmon-desk

An agent that runs in an agents-exe container shows the web app it wrote, at an
address behind the sign-in of [salmon-publish](#salmon-publish). Design:
[`specs/tunnel-desk.md`](../specs/tunnel-desk.md).

> **An app shown from a laptop can reach your home network.** It runs in the
> session's container, and on a laptop nothing keeps that container from your
> router, your printer or your other machines. An agent that was tricked by a page
> it read can write an app that shows them to whoever is signed in. Show only to
> people you would let on that network, and look at what the agent wrote.

**You need** `salmon-publish laptop up` working on this laptop, and agents-exe run
by the same user, as a server with a socket, with its sessions in containers:

```sh
agents-exe --agent-file agent.json serve --socket "$XDG_RUNTIME_DIR/agents.sock" --session-sandbox podman ...
```

**Once**, say where that socket is, in `~/.config/salmon-desk/desk.json`:

```json
{ "agents_socket": "/run/user/1000/agents.sock" }
```

`laptop_file` (when it is not `~/.config/salmon-publish/laptop.json`), `pages`, `hours`
and `most_hours` can be added. They lower the limits below and cannot raise them.

**The tool** is one entry in the agent's file, in `bashToolboxes`. The `"runs": "host"`
is what keeps it on the laptop and out of the container:

```json
{ "tag": "SingleTool", "contents": { "Path": "/home/anna/.local/bin/salmon-desk", "runs": "host" } }
```

Leave `idle.ignoreServices` out of the agent's `sessionSandbox` (or `false`): with it
agents-exe removes the container five minutes after the last answer, page and all. And
`"net": "host"` is refused: such a container's ports are the laptop's.

**Then the agent** starts its app in the background and makes two calls:

1. `show` (in agents-exe `bash_show`) with `{"port": "8000", "name": "sales"}`, and
   `"hours": "2"` if it likes. The answer is a handle, without the address;
2. `processes` with `{"command": "tail", "process": "p-4f95227e"}`, which has
   `https://sales-k7m2q9xw-anna.proj.example.org` and until when it is open.

The tool's description says so to the model. Each page holds one of the containers
that may run at once: raise `--session-sandbox-max-running` by two if memory allows.

- **Limits**: 4 hours unless the agent asks for more, 24 at most; one page per session,
  two per laptop. Always behind the sign-in: there is no option for less.
  To give the public something, use `salmon-publish add --public`.
- **The same session and name have the same address**, also after the page ended or the
  container was restored. No other session ever gets it.
- **It ends** when its time is over, the agent stops it (`processes`, `stop`), the session
  is deleted or saved, or you remove it. While the app is down the address says "Not running".
- **You**: `salmon-desk list`, `salmon-desk remove sales-k7m2q9xw`, and
  `~/.local/state/salmon-publish/desk/log`, with one line for each start and end.
- **Helper agents** that share their caller's container share its page too.

**A process killed** (`kill -9`, out of memory) leaves its page. The next `show` removes it, and so does
`salmon-desk sweep`; podman ends its helper a minute after its time in any case.
To have that within a minute, give the sweep a timer, in `~/.config/systemd/user/`:

```ini
# salmon-desk-sweep.service
[Service]
Type=oneshot
ExecStart=%h/.local/bin/salmon-desk sweep
```

```ini
# salmon-desk-sweep.timer
[Timer]
OnBootSec=1min
OnUnitInactiveSec=1min
[Install]
WantedBy=timers.target
```

```sh
systemctl --user daemon-reload && systemctl --user enable --now salmon-desk-sweep.timer
```

**What is where.** The container gets nothing: no key, no token, no file, no socket. The
tool runs as you, outside it, and agents-exe tells it which session called. The tunnel's key
stays in the tunnel's container. What visitors' browsers are exposed to is what
salmon-publish's section says of any experiment, and here the page was written by an agent:
treat it as a stranger's, and keep the domain for these pages alone.

**Run** in containers (Layer 2: `Test.DeskSpec`), with a stand-in for agents-exe's socket, the
laptop's real gateway and no tunnel. Not run: with a real agents-exe, a real model, a real
tunnel or the sign-in, on SELinux, or for hours; and an agents-exe with `--auth-tokens`, whose socket
then asks for a token, is refused with a sentence.

### salmon-sites config app

One app in a rootless container on a machine nobody can reach, and the tunnel
that makes it reachable from a server running `salmon-sites` with a `tunnel`.
With `site`, the app is a folder of generated pages (a kitchen-sink site, or any
static site), so that it can be read behind the server's sign-in and be stored
nowhere else. In the experimental package.

```json
{ "name": "notes"
, "image": "docker.io/library/nginx:alpine", "args": [], "hardened": true
, "site": "/home/anna/notes/site"
, "kit_image": "localhost/salmon-tunnel-kit:1"
, "unit_dir": "/home/anna/.config/containers/systemd"
, "state_dir": "/home/anna/.local/state/notes"
, "join": { "version": 1, "endpoint": "lab.example.org:51820", "edge_public_key": "..."
          , "address": "10.99.0.3", "subnet": "10.99.0.0/24", "keepalive_seconds": 25, "ports": [8080] } }
```

```sh
salmon-sites config app --file app.json | salmon-sites run up
journalctl --user -u notes-tunnel     # its first line has the public key
```

On the server, add that key and address to the tunnel's `spokes`, and make the
address the `host` of a project with a `sign_in`.

- **Give it an address of its own.** A project without a sign-in that points at the
  same address and port shows the same pages to everybody.
- The folder is mounted read-only. Its files that start with a dot are not served,
  and a folder with `.git` or `kitchen-sink.json` in it is refused: serve what
  `kitchen-sink produce` writes, not its sources.
- The pages carry headers that keep them out of search engines and caches, send no
  referrer, and **let a page load nothing from another site**: an embedded
  video or a font from elsewhere will not show.
- Rebuild into the same folder (`rsync --delete`, not `mv`); nothing to restart. For
  another folder, change `site` and apply again.

#### Rebuild the site when its source changes

Add `rebuild` next to `site`, and apply again:

```json
, "rebuild":
    { "command": ["/home/anna/notes/build"]
    , "watch": ["/home/anna/notes/src", "/home/anna/notes/build"]
    , "every_minutes": 15
    , "unit_dir": "/home/anna/.config/systemd/user" }
```

Every `every_minutes` (15 when left out; it must divide an hour, or be whole
hours that divide a day), a timer of yours looks at the files in `watch` and runs
`command` if a name or a content changed since the last build that worked. At
most one runs at a time, at the lowest priority, and a look missed while the
machine slept is made up for.

`command` builds the site **and** puts it in the `site` folder. Two rules: build
somewhere else first, and exit non-zero, with `site` untouched, when the build
failed. It starts in `/` with `HOME`, `USER`, a system `PATH`, `LANG` and
`SALMON_REBUILD=1`, and no other variable: use absolute paths, and read a key from
a file if it needs one.

```sh
systemctl --user status notes-rebuild            # did the last build work?
journalctl --user -u notes-rebuild               # when it built, and why not
less ~/.local/state/notes/rebuild.log            # what the last build printed
bash ~/.local/state/notes/rebuild --force        # build now
systemctl --user disable --now notes-rebuild.timer   # stop, until the next `run up`
```

- **A source that comes from elsewhere**: add `"update": ["/home/anna/notes/pull"]`, a
  command run before each look, five minutes at most, with the same rules and
  variables as `command`. Let it fetch into a copy that nothing else uses, not
  into a checkout you work in. When it fails (offline), nothing is built, the pages
  stay, the unit fails, and the next look tries again. Its output is in
  `~/.local/state/notes/rebuild-update.log`.
- **A build that fails** leaves the unit failed until one works. The next change
  is built at the next look; the same source is tried again after one period, then
  two, four, up to six hours.
- An edit made during a build is built at the look after it.
- `.git` and editors' leftovers (`*~`, `.#*`, `.*.swp`) are not watched. A symbolic
  link is watched as a link: what it points to is not.
- The first look builds once, whatever is served. The site must have been built
  once by hand before the first `run up`.
- After you take `rebuild` out of the file, disable the timer as above:
  `run up` removes nothing. `run down` with `rebuild` in it removes the timer.
- Your timers run while you have a session, or always with `loginctl enable-linger`.

### salmon-sites config agents

Puts [agents-exe](https://github.com/lucasdicioccio/agents-exe) online on the
server of `salmon-sites`, behind the same sign-in as the experiments above: its
agents, its LLM endpoints and its keys, from one file on your laptop.

You need: a server that already runs `salmon-sites` with an `experiments`
section (the sign-in), its `sites.json` in a place that stays, an ssh login
there with passwordless sudo, and an `agents-exe` binary built for a system no
newer than the server's. `agents.json`:

```json
{ "url": "https://agents.proj.example.org"
, "binary": "/home/me/bin/agents-exe"
, "endpoints":
    [ {"name": "big",   "url": "https://llm.example.org/v1",   "key": "big"}
    , {"name": "cheap", "url": "https://small.example.net/v1", "key": "cheap"} ]
, "keys":
    [ {"id": "big",   "from": {"file": "/home/me/keys/big"}}
    , {"id": "cheap", "from": {"file": "/home/me/keys/cheap"}} ]
, "agents":
    [ { "slug": "chat", "announce": "answers questions"
      , "prompt": ["You answer questions briefly."]
      , "endpoint": "big", "model": "a-big-model"
      , "compaction":
          {"endpoint": "cheap", "model": "a-small-model", "at_bytes": 400000} } ] }
```

A key's file has the key and nothing else. Then, from the laptop:

```sh
salmon-sites config agents --file agents.json --sites /etc/salmon/sites.json \
  --at me@server.example.org > agents.directive
salmon-sites run up < agents.directive
```

and `https://agents.proj.example.org` asks for the sign-in and shows
agents-exe. Without `--at` it does the same on the machine it runs on, as root.

- **Change anything** (a prompt, a model, a key's file, the binary) and run both
  lines again. agents-exe restarts once if something it reads changed, and not
  otherwise. Sessions stay; a run under way at that moment is stopped.
- **Keys** go over ssh into a file only the service's account reads. They are in
  no argument, unit, log or report. A new key is used from the restart on. They
  can come from an OpenBao store instead ([salmon-openbao](#salmon-openbao)).
- **An endpoint without a `key`** is asked without authentication.
- **A model of your own** on that server or a private network:
  [salmon-llm](#salmon-llm).
- **Compaction**: when a conversation passes `at_bytes`, or somebody asks for it,
  the summary is written by `cheap`, with its key. The size counts answers and
  tool results; what people type is not counted by agents-exe. A template that
  lets the model compact by itself (the `compact` tool) uses the agent's own
  endpoint for that.
- **Your own template**: `"template_file": "chat.tramaj"` in an agent. It finds
  the same values in `$ctx.chat`, and must keep the slug. A template agents-exe
  cannot load is refused, and the running service is left alone.
- **Everybody the sign-in lets in shares one agents-exe**: all sessions, and the
  prompts, models and addresses above. Put no secret in a prompt.
- **An endpoint** takes `"flavor"` when it does not speak OpenAI's protocol:
  `MistralV1`, `KimiV1` or `ClaudeV1`. A key is sent over `https` only, except to
  the machine itself.
- **`salmon-sites run down`** with the same directive takes the name away and
  removes the service, the keys and the settings. The sessions stay in
  `/var/lib/agents-exe`. A key you renamed or dropped from the file earlier
  stays in `/var/lib/salmon-agents/agents-exe/keys` until you delete it.

**Run** end to end in a virtual machine, with stand-ins for GitHub and for the
two LLM services. Not run: a real LLM service, a browser, the public internet.

#### Conversations in containers

An agent can have a machine of its own in every conversation: a Podman container
in which it runs scripts. Write an image next to `agents.json`, `Containerfile`:

```dockerfile
FROM docker.io/library/ubuntu:24.04
RUN apt-get update && apt-get install -y curl git python3
```

and add to `agents.json` a `sessions` part, and an `image` to the agent:

```json
, "sessions":
    { "images":
        [ {"name": "workbench", "containerfile": "/home/me/agents/Containerfile"}
        , {"name": "small",     "pull": "docker.io/library/alpine:3.20"} ]
    , "disk_mb": 10000 }
, "agents":
    [ { "slug": "shell", "announce": "has its own Ubuntu machine"
      , "prompt": ["Your bash tool runs scripts in your own container, in /work."]
      , "endpoint": "big", "model": "a-big-model", "image": "workbench" } ]
```

Then the same two lines as above. salmon installs Podman, sets up the service's
account for it (nobody has to log in), and builds or pulls the images there.
Ask the agent to run something: it answers from inside its container.

- **Files stay with the conversation**, also after the machine's reboot. Five minutes after the last
  answer agents-exe saves the container as a snapshot and removes it; the next
  message brings it back. Processes do not come back.
- **To change an image**, edit its Containerfile and run both lines again.
  Nothing restarts. New conversations get the new image; the others keep theirs.
  The same text is not built again, so for newer packages change the text (a
  comment is enough). There is no build directory: `COPY` cannot take a file of
  your laptop. A pulled image needs its registry and a tag or digest, and is
  pulled again only when that changes.
- **The limits**, with their defaults: `running` 4 containers at once (the next
  conversation is refused until one is idle), `memory_mb` 2048 and `cpus` 2 for
  each, `disk_mb` 10000 for all of them.
- **The disk limit** counts stopped containers and snapshots, not the images. Every ten minutes, when
  they are over it, the oldest go. The conversation stays, but its next message
  is refused until you choose "discard" in the page's recovery panel, which
  starts it again from the image. Only what carries agents-exe's label and name
  is removed. A container that runs is never touched, so **one that fills the disk is not
  stopped by this**. What was removed: `journalctl -u agents-exe-trim`.
- **What a conversation can reach**: the internet, and any DNS resolver. Not the
  machine it runs on (agents-exe, its keys, its files, other services, other
  users' files), not a private network, not the cloud's metadata service. It is `root`
  in its container and nobody outside.
- **An exception** is `"reach": ["10.0.0.5:8000"]` in `sessions`. The same rule
  holds for agents-exe itself, so an LLM service on a private network, or on
  another address of this machine than `127.0.0.1`, must be there. Then the
  conversations can connect to it too. `run up` says so when one is missing.
  From inside, this machine is `host.containers.internal`.
- **To stop using containers**, `run down` with the old `agents.json` first.
- **Your own template** finds the container in `$ctx.shell.sandbox` and the tool
  in `$ctx.shell.tool`. A template can also ask for a directory of the machine or
  for its network: salmon does not look for that.
- **`salmon-sites run down`** also removes the images. Conversations and their
  snapshots stay, and go on after a `run up`.

## Test harnesses and demos

### salmon-toy-qemu-pg-ha

The `salmon-pgpair` demo, on three qemu guests the binary makes for itself (two
Postgres members and a bouncer), with a client that keeps writing while the
primary moves and says at the end how many inserts were acknowledged, failed,
or went missing. `prereqs` is the only part that needs root (debootstrapped
root filesystems); everything after it runs as an unprivileged user with two
capabilities granted once and membership of the `kvm` group.

```sh
t=$(cabal list-bin salmon-toy-qemu-pg-ha)
sudo $t config prereqs | sudo $t run up               # once: three root filesystems
$t config up --primary A --seed B | $t run up         # once: the pair, B built from A
$t config client --seconds 120 | $t run up &          # a client, writing
$t config up --primary B | $t run up                  # the switchover, under the client
```

Under `run serve` the guests stay booted and the demo is driven one line at a
time, with extra seeds for that: `guests`, `writer` (a client the server
holds), and faults as declarations, `frozen --machine M` and
`partition --machine M --from N` (`up` injects, `down` heals);
`salmon-apps/scripts/qemu-pg-ha-serve.sh` is those lines with names.

**Run:** the one-shot demo above (the module header quotes a run: 460 inserts
acknowledged, none failed, none missing); the seeds' graphs are Layer 0
(`salmon-apps/test/Test/QemuPgHaToySpec.hs`), and pausing and resuming a real
qemu process is tested without a guest. **Not run with guests booted:** the
`run serve` session, the partition route inside a guest, and the held writer
against a live pair. Its secrets are constants in the source, on purpose: it is
a demo to read, not a deployment. See the [Postgres pair guide](postgres-pair.md)
("Driving it live"). Code: [`QemuPgHaToy.hs`](../salmon-apps/src/QemuPgHaToy.hs).

### salmon-toy-clickhouse

The ClickHouse modules wired end to end, under rootless podman rather than
qemu. `up` declares a network, three servers that each embed a member of one
Keeper ensemble, cluster `main` (one shard, three replicas), database `toy`
`ON CLUSTER`, the migrations of a directory, and a scheduled backup on member 1
(hourly by default; GCS shipping only with `--gcs-bucket`/`--gcs-project`).
`drill` is a fourth server on no network and in no cluster of the three, which
restores `toy` from one backup file (by default the newest), so a drill reads a
backup without touching what it is a backup of. Every container is a
user-scope quadlet; the secrets are written once under `ROOT/secrets/`.

```sh
t=$(cabal list-bin salmon-toy-clickhouse)
$t config up --root $HOME/chtoy --migrations salmon-apps/clickhouse-toy/migrations | $t run up
$t config drill --root $HOME/chtoy | $t run up      # the newest backup, restored on chtoy-drill
$t config drill --root $HOME/chtoy | $t run down
$t config up --root $HOME/chtoy --migrations salmon-apps/clickhouse-toy/migrations | $t run down
```

**Run:** Layer 0 (`salmon-apps/test/Test/ClickHouseToySpec.hs`), and the same
graphs in process against podman and this user's systemd, opt-in with
`SALMON_TEST_CLICKHOUSE_TOY=1` (Layer 2); the same steps were also run by hand
through the binary. **Not run:** GCS shipping or a drill from GCS, the timer
firing on its own, a member stopped mid-way. The full demo and its rootless
caveats are in the [module notes](module-notes.md). Code:
[`ClickHouseToy.hs`](../salmon-apps/src/ClickHouseToy.hs).

### salmon-patroni-rootfs

The root filesystems of the three-VM Patroni test harness: one Debian rootfs
per guest under `/var/lib/salmon-test-vms/patroni-{1,2,3}/root`, each with
`postgresql`, `patroni`, `python3-etcd`, `etcd-server`, `haproxy` and
`pgbackrest` baked in (the guests have no network past boot), bootable over
9p, and with `/etc/ssh` handed to the user who typed `sudo` so the tests can
write each guest's SSH trust into it.

```sh
t=$(cabal list-bin salmon-patroni-rootfs)
sudo $t config prereqs | sudo $t run up
```

Without root, one tree at a time as root of a user namespace
(`salmon-qemu-rootless-rootfs`, see the module notes' "Rootless rootfses"):
`--guest N` builds only `patroni-N`, and `--owner` names who owns `/etc/ssh`
(a namespace's root has no `SUDO_USER`).

```sh
R=$HOME/salmon-test-vms; r=$(cabal list-bin salmon-qemu-rootless-rootfs)
for n in 1 2 3; do mkdir -p $R/patroni-$n
  $r build $R/patroni-$n/root -- sh -c "$t config prereqs --root $R --guest $n --owner $USER | $t run up"; done
SALMON_TEST_VMS=1 SALMON_TEST_VMS_ROOT=$R cabal test salmon-ops-recipes ...
```

**Run:** it has no test of its own; what it builds is what the Layer 3
Patroni harness (`Test/PatroniVms.hs`) boots. Code:
[`PatroniRootfs.hs`](../salmon-apps/src/PatroniRootfs.hs).

### salmon-dev-host

What a development machine needs for the container and VM tests: the packages
(podman, qemu, debootstrap and the rest), the two capability grants that let
qemu tests run without root, and the smoke guest's root filesystem.

```sh
t=$(cabal list-bin salmon-dev-host)
$t config prereqs --user "$USER" | sudo $t run up      # --without-rootfs skips the root filesystem
```

`run down` takes the two grants back and keeps the packages.

**Run:** Layer 0 (`Test.DevHostSpec`), and applied on one Ubuntu machine, whose
smoke guest then booted. Code: [`DevHost.hs`](../salmon-apps/src/DevHost.hs).

### salmon-guest-fixtures

Builds the binaries the VM tests copy into their guests, in a container whose C
library is the guests', because one linked on a newer host does not load
there. Unprivileged, with rootless podman; the first run downloads GHC and
builds every dependency.

```sh
t=$(cabal list-bin salmon-guest-fixtures)
$t config build | $t run up        # from the checkout; --target NAME for some only, --static for musl
```

**Run:** it built the binaries the Layer 3 specs run on their guests. Code:
[`GuestFixtures.hs`](../salmon-apps/src/GuestFixtures.hs).

### salmon-minimal-image

Builds the disk of a virtual machine that runs one static program and nothing
else: no distribution, no shell, no login. Unprivileged, with rootless podman.

```sh
t=$(cabal list-bin salmon-minimal-image)
$t config image --out DIR | $t run up        # the stand-in job; --declaration FILE for another
$t config machine --disk one.img --address 10.0.2.15/24 --gateway 10.0.2.2 --secret token=./token | $t run up
$t config plain --out DIR --name N --conf FILE --program /sbin/x=./x | $t run up   # salmon-init and a program: root, no limits
$t config programs --out DIR | $t run up     # only DIR/programs: a static salmon-init and the others
$t config general --out DIR --supervisor salmon-machine | $t run up   # no program in it: a signed declaration names them
$t config publish --registry DIR --label L --key KEY --program p.json | $t run up   # and this publishes one
```

The guide is [`minimal-image.md`](minimal-image.md); [`init-cpp-service.md`](init-cpp-service.md) starts from a small C++ program. Code:
[`MinimalImage.hs`](../salmon-apps/src/MinimalImage.hs).

### salmon-machine

The supervisor of a small machine that salmon runs: brings an interface up and has PID 1 start one program, or those that a
signed declaration names. On another Linux
machine its `network` sets up an interface, without `ip`:

```sh
salmon-machine config network --interface eth1 --address 10.0.0.2/24 | sudo salmon-machine run up
```

The guide is [`minimal-image.md`](minimal-image.md#a-machine-that-salmon-runs). Code:
[`SmallMachine.hs`](../salmon-ops-recipes/src/SreBox/SmallMachine.hs).

### salmon-database-machine

A Debian machine without systemd: `salmon-init` starts this one static program, and it keeps the network, sshd and Postgres
running. Its seed `image` makes the disk, as root; `machine` is what the disk's boot document says.

```sh
salmon-database-machine config image --out DIR --salmon-init FILE --authorized-key-file KEY.pub | sudo salmon-database-machine run up
DIR/start.sh
```

The guide is [`database-machine.md`](database-machine.md). Code:
[`DatabaseMachine.hs`](../salmon-ops-recipes/src/SreBox/DatabaseMachine.hs).

## Repository tooling

### salmon-arm64-build

A static arm64 build of one of this repository's binaries, compiled in an arm64
container under qemu's user-mode emulation. `config emulation` declares only
the emulation; it is a setting of the whole host's kernel and needs root.

```sh
salmon-arm64-build config emulation | sudo salmon-arm64-build run up
salmon-arm64-build config build --target salmon-migrator --output ./salmon-migrator-arm64 | salmon-arm64-build run up
```

**Run:** `salmon-migrator` (3 h 32 min from scratch) and `salmon-docs-sync` in a
KVM guest, as root with `--emulation`, then both run there under emulation.
**Not run:** the rootless build above, and any real arm64 machine. Code:
[`Arm64Build.hs`](../salmon-apps/src/Arm64Build.hs).


### salmon-docs-sync

Salmon on its own repository: keeps this website (`docs/`, what GitHub Pages
serves) in step with what it is generated from. Its `check` fingerprints every
tracked file under `resources/`, `specs/`, `website/src/` and
`website/scripts/`, plus `README.md`, and compares the result with the stamp
committed as `docs/.docs-sync-stamp`; its `up` runs
`website/scripts/build-site.sh`, writes the stamp, commits `docs/` as
`docs: regenerate site`, and pushes with the repository's own authentication.
It touches nothing outside `docs/`. Run it once, from cron or a post-merge
hook, or keep it under `run serve` so a change is noticed without anybody
asking.

```sh
salmon-docs-sync config --repo . --no-push | salmon-docs-sync run up
```

**Run:** on this repository; its commits are in the history of `docs/`. It
has no test in the suite. Code: [`DocsSync.hs`](../salmon-apps/src/DocsSync.hs).
