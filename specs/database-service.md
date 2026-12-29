# A small database service

Status: **the first slice is built** (2026-12-29): the worker, `salmon-database-worker`, which opens, gives a new login
and closes. Its guide is `resources/database-service.md`, and [below](#8-which-program-and-the-first-slice) is what it
does otherwise than planned here. The rest is design; each later part waits for its own go. The owner settled the three
[choices](#choices-made) on 2026-12-27. Claims about salmon were read in the code of 2026-12-26; nothing was run for them. What only
an earlier test ran, or nothing did, is said where it matters and again under [Limits](#limits).

## In short

Another program needs a database. It asks this service for "a small Postgres" and gets an address and a login. The
operator (whoever runs the machine) wrote beforehand what may be asked for. Salmon does the work.

The service is **two programs**, because one of them talks to strangers and the other has power:

```
 asking program ──HTTP, private network──▶ the front        no power: checks the key, writes a request
                                              │ a folder: requests in, short answers out
                                              ▼
                                           the worker       a salmon that knows only the catalogue; not root
                                              │ SQL
                                              ▼
 asking program ──Postgres, private network──▶ Postgres      set up once, by hand, by the operator
```

The main idea: **the front never holds salmon's token**, the password of `run serve` (salmon's long-running mode) over
the network. It writes a request in a folder, and the worker decides. `run serve` itself does not change.

## 1. The catalogue

The catalogue is a file the operator writes and neither program can change. It has named entries; the first has one:

```json
{ "small-postgres": { "size_limit_mb": 1024, "max_connections": 10, "max_databases": 20, "keep_days_after_end": 30,
                      "data_is_at": "home, machine A", "backups_are_at": "home, machine A only" } }
```

A request may set three things only: the entry's name, an **id**, and what is wanted (open, closed, login number 2).
The id is made by the front at random, short, in lower-case letters and digits. It is never the project's name, since
everybody on a shared server can see the names of the databases there. Sizes, paths, addresses and SQL are never in a
request.

**One server for all, or one each?** Estimates, nothing was measured. They come from PostgreSQL 17's documentation
([memory](https://www.postgresql.org/docs/17/runtime-config-resource.html),
[empty server](https://www.postgresql.org/docs/17/install-requirements.html),
[change log](https://www.postgresql.org/docs/17/runtime-config-wal.html)):

| | One shared server | One server per project |
|---|---|---|
| Memory | 128 MB of shared memory for everybody, plus some for each open connection | up to 128 MB **each**: ten projects, about 1.3 GB (can be set lower) |
| Disk, empty | about 40 MB once, then under 15 MB per database (the 40 MB already hold three) | about 40 MB each |
| Disk, change log | 80 MB to about 1 GB, shared | the same, each |
| The wall between projects | logins and rights inside one Postgres | separate processes and files |
| One project fills the disk or takes the processor | all of them suffer | can be limited per container |
| Work for each new database | a few SQL statements: **no root needed** | starting a container and choosing a port |

Chosen: shared. A server each can be a second entry later, for a project that needs a thicker wall.

*Exists:* creating a database, a login, a group and its rights over a connection (`Nodes/Postgres/Remote.hs`), run
against a real Postgres 16. *Missing:* the catalogue; taking away the right every login has by default to connect to
every database (`Remote.hs` only gives rights, `PGRight` is `CREATE` or `CONNECT`); limits on connections.

## 2. Safety

Salmon usually runs as root, and whoever commands it can do whatever it can do. So: what does somebody reach who
breaks into the front, the only part that listens to others?

| Protection | Without it, they reach | With it, they reach |
|---|---|---|
| **1. The front has its own user** | whatever salmon's user can: normally the whole machine | the front's own files. But if one of those is salmon's token, nothing is gained |
| **2. A request folder, not the token** | every command of `run serve`, and all its reports | they can only file requests the worker checks |
| **3. A salmon with only the catalogue** | any recipe in that salmon, so root | catalogue entries, with checked values |
| **4. A worker that is not root**, nor Postgres's superuser | one mistake in checking a value is root | one mistake is all the databases handed out, and nothing else on the machine |
| **5. A machine or VM that does nothing else** | through a hole in Linux or Postgres: every other service there and its secrets | this machine only |

**Number 3 is not enough by itself**, although it looks so. What `up` accepts depends on the salmon program. But the
token also opens `clear`, `quit`, `supervise off`, `up-directive FILE` and `load FILE` (`Actions/Serve.hs`,
`parseServeCommand`). `up-directive` skips the check of the words after `up`. `load` runs a file the caller names, and
the error for a line it does not know repeats that line's first word: a way to see into files only salmon can read
(read in the code, not tried). `specs/generic-server.md` says the token is "root on the box"; a small catalogue does
not change that.

**Number 2 uses what exists.** Salmon can follow a folder (`--follow`, "pull mode", `Actions/Follow.hs`). A document
there is a list of things wanted; it cannot say `load` or `quit`. No token exists, because nothing listens. Signing
the documents would add nothing here: the front would hold the signing key. File rights do the job. Three rules:

- **Values are checked where the document is read** (the `Spec`'s decoder), since a document can skip the command-line
  parser.
- **`--follow-switch` stays off.** With it, a document may name another program to run in the worker's place.
- **An entry that is missing from the document changes nothing.** By default salmon takes down what a document no
  longer lists, so an empty document would end every database at once.

**Number 4 is the strongest, and cheap with a shared server.** The operator runs the setup once, as root: Postgres,
its network rules, the backup job, the two users. After that, making a database is SQL. The worker logs in as a role
that may create databases and logins but is not a superuser. (A Postgres superuser can run commands on the machine.)
Salmon's nodes have been run with such a role on Postgres 16. `SreBox.FollowService` can install the worker as a
service under its own user.

**What a break-in still reaches with all five.** The front can always ask for a new login, close databases, and lie to
the next program that asks. Three things limit the harm:

- **It should not be able to use the login it made.** Postgres accepts these logins only from the asking programs'
  addresses on the private network, never from this machine (one rule in `pg_hba.conf`, its list of who may connect
  from where, written at setup). `Postgres.hbaLine` can only add a line at the end, and the first match wins, so a
  refusal placed first is new work.
- **It cannot delete data quickly.** Ending a database only closes it. The worker keeps the date and waits (section
  5).
- **It cannot reach the backups**, which belong to another user.

And the worker: it can read and destroy every live database. That is why it has no network door of its own.

## 3. The login

1. The front makes a long random password and works out its **verifier**: a salted fingerprint that lets Postgres
   check a password without knowing it.
2. It writes only the verifier, in a file that it and the worker can read. The worker finds the file by the id; a
   request never names a path.
3. It answers the password **once** and forgets it. If the answer is lost, the program asks for a new one.
4. To change it, the program asks again. The old password stops working for new connections; the worker then ends the
   open ones.

So a later break-in finds no password that works. A verifier is still treated as a secret: never in a request, a
report or `notes`.

*Exists:* salmon already sends Postgres a verifier, not the password. *Missing:* a node that starts from a verifier
(today's `userPassFile` and `remoteUserPassFile` read the password itself, and keep needing the file); and noticing a
change. A worker that is not superuser cannot read back what Postgres holds, so its check says "unknown". Hence the
login *number* in the request.

Salmon's reports are public by convention and carry no secret. The front never shows them: the worker writes a short
answer of its own (ready, refused and why, size, last good backup), and the front shows that.

The worker's own password is a file the operator puts there. Salmon's secret store recipe (`SreBox.OpenBao`) is not
used here: it stays locked after each restart until people open it.

## 4. Backups

- **What:** one dump per database, every night, kept 7 days: what `SreBox.PostgresBackup` does by default. Up to a day
  of work can be lost. `Nodes/PgBackRest.hs` can go back to any minute, but for the whole server: later.
- **Where:** a folder of another user on the same machine, then **a second place**. A bucket copy exists in the recipe
  (Google's only) and was never tested. Until a second place is set, a dead disk takes the backups too, and the
  service says so.
- **How a restore is tried:** once a week, and at the end of a database, the last dump is restored into a temporary
  database and its tables and rows are counted against numbers taken with the dump. "Last good backup" means a dump
  that passed this. Salmon has such a drill for ClickHouse (`ClickHouseToy.hs`), none for Postgres.

Four things must change first; all four come from reading the code:

- **Who can read a dump.** The script sets no file rights, so on a usual machine any user could read it.
- **A failed dump looks recent.** It is written under its final name, and the freshness check looks at names and dates
  only.
- **Who takes and restores it.** Today `pg_dump` runs as superuser, which has been a way in for whoever owns the data
  ([CVE-2024-7348](https://www.postgresql.org/support/security/CVE-2024-7348/), since fixed). Both should run with
  that database's rights only.
- **One job for all.** The recipe writes one file in `/etc/cron.d` per database, which needs root each time. One job,
  installed at setup, should go through all databases carrying the service's label.

## 5. The end

Salmon's plain database node never deletes anything: its `down` (undo) does nothing. A clone made from a template can
be deleted (`Retention`, `Discard`), but at once. The service needs something in between:

1. **Export.** The asking program takes its own copy with its own login (`pg_dump`). The service never sends data to
   an address it was given.
2. **Close.** Login refused, open connections ended, a last dump taken by the backup job and tried. The worker writes
   the end date in the database's label. If the dump fails, it stops here and says so.
3. **Wait**, for the days the operator wrote. It can be reopened; nothing is lost.
4. **Remove.** The worker drops the database and its login, and says it did; the dumps expire a week later. It refuses
   unless the label is its own, the date is old enough by its own clock, and the last dump passed. If anything is
   unclear it keeps the data and tells the operator.

The label is a comment on the database, as salmon does for templates and clones (`refuseUnmarked`): it never deletes
what it cannot prove it made. So the database must belong to the worker's role, not to the project's login: an owner
could rewrite the label. Salmon does not remove copies in a bucket; the bucket needs its own expiry rule.

## 6. Reaching it from another machine

Never on the public internet, neither the front nor Postgres. Both listen on a **WireGuard** network: an encrypted
private network between machines that know each other's keys. `SreBox.WireGuardMesh` sets one up and can allow one
port from one group of machines.

| Where the asking program is | How |
|---|---|
| the same machine | avoid it: the rule of section 2 ("never from this machine") is then lost |
| another server | both on the WireGuard network |
| a laptop at home | it dials out, so nothing is opened at home. The database's machine needs one reachable UDP port |
| the database is at home, the program elsewhere | the same the other way round, and the database is gone while the home machine sleeps |
| both behind home routers | not possible today: it needs a public machine in the middle, and salmon's recipes do not forward between two such machines |

The existing tunnel (`specs/self-hosted-tunnel.md`) publishes websites; a database must not be published. Postgres
also uses a certificate (`Postgres.serverTls` exists), so the program can tell it reached the right server.

**A small client beside the front.** Requests can also be fetched instead of received: a small client on the front's own
machine collects them from a place outside that the asking programs can reach, and hands them to the front locally. The
front then listens on that machine only, and needs no port on the network. Three limits:

- **It covers requests, not the database.** The program still needs private access to Postgres, by the table above.
- **A program on the same machine as Postgres weakens the rule "never from this machine"** (section 2). It needs an
  exception to that rule, or an address of its own, in a container or a VM.
- **The client carries the password outward, once.** It must not store it or write it in a log. Its key can do whatever
  any program that asks through it can do.

*What was run:* the mesh recipe between two test VMs, and as the public end of a tunnel for web pages, on a rented
machine with a laptop behind a home router dialling in. Never with a database. Its network interface is gone after a
reboot until salmon runs again (`WireGuard.iface`).

## 7. What it says, and limits

For each database the service answers: its state, its size, its limit, the last good backup, where the data is, where
the backups are, and when it will be removed if closed. **The places are the words the operator wrote.** The service
cannot check them and says so. If the backups' place is not written, it answers "unknown", never a guess.

| Limit | When it is reached |
|---|---|
| connections per login | Postgres refuses the next one |
| size | Postgres has **no** limit per database. The worker measures every few minutes. At 80 % the answer carries a warning. At 100 % the database becomes read-only, and says why |
| number of databases | the request is refused. The worker counts, not the front |
| free disk space on the machine | under a floor the operator wrote, new databases are refused |

The size limit is soft. A fast writer can pass it between two measures, and a login can switch its own read-only
setting off. If it keeps growing, the worker closes the login; no data is removed. All these limits are new work.

## 8. Which program, and the first slice

Two new programs in this repository, beside the others in `salmon-apps`: the worker (seed → directive → ops, like
every binary here) and the front (a small web server that contains no salmon recipe). The front has five routes: what
is offered, ask, state, new login, close or reopen. Each asking program has its own key, made by the operator; the
front keeps only its fingerprint.

**First slice: the worker alone.** One entry, one shared server; open, new login, close. No front, backup, removal or
network. A test writes the request documents, playing the front.

- **Size (estimate):** about 500 lines and 400 of tests: the catalogue and its checks, four small Postgres nodes (the
  label, removing the default right to connect, a login from a verifier, closing), the short answer file, one binary.
- **How it is tried:** Postgres in a throwaway container without root, reachable from the test machine only, a
  temporary folder, and a role that is not superuser. `Test.PostgresRemoteSpec` already works this way. Nothing real
  is touched, nothing stays.
- **It passes when:** a document gives a login that works; the second database's login cannot open the first; no
  password or verifier is in any report; a new login replaces the old one; closing refuses the login and keeps the
  data; an **empty document**, an unknown entry, an id with a quote and an id with a path each change nothing.

**Built 2026-12-29**, as above, with these decisions:

- PostgreSQL 16 or later is required. Before it, a role with `CREATEROLE` can make itself able to run programs on the machine, and
  "not a superuser" would mean little.
- The worker refuses to open a database while another one on the server, which is not the service's, takes every login. It never takes that right
  away itself: the operator does, or keeps the logins out in `pg_hba.conf` and says so.
- The verifier's file is named after the id **and the login's number**, so a file can never go with the wrong request.
- A login's number only goes up. A closed database is opened again by a higher number, never by one given before.
- To replace a login, the old one is refused and its sessions ended before the new password is set: a login may change its own
  password, so an open session could otherwise put the old one back.
- The catalogue refuses `size_limit_mb`, `keep_days_after_end` and `backups_are_at` until something enforces them, and
  the answers say `backups: none`.
- One wrong request in a document does not stop the others.

Then, one at a time: 2. backups, the restore trial and removal; 3. the front; 4. the private network, on a real
machine. Real data only after 4.

## Choices made

Settled by the owner on 2026-12-27. They fix the design; they are not a go for building.

**A. One Postgres for all projects: shared.** Light, and no root for each request. Accepted with it: one project can
slow the others, and a hole in Postgres opens all of them. Not chosen: one each, a thicker wall with hard limits, at up
to about 128 MB each (an estimate) and a worker that may start containers.

**B. Once it holds real data, it runs on a machine or VM of its own.** The worst break-in stops there. Accepted with
it: one more machine to look after. Not chosen: a machine shared with other services, where a hole in Linux or Postgres
reaches the neighbours.

**C. Both programs live in this repository.** The request format has one definition, and one test covers both sides.
Not chosen: the front in a repository of its own, in any language, with the format kept in step by hand.

## Limits

- Only the first slice was built and run, against a throwaway server. The rest was not.
- One machine: if it is down, the databases are down. No replica.
- The operator and the worker can read all the data. The service does not hide it from them.
- Never run, by the repository's own notes: the bucket copy of dumps, the nodes of `Remote.hs` on another Postgres
  than 16 or on a managed one, a database over the mesh.
- Salmon's VM recipe (`Nodes/Qemu.hs`) is made for tests: the machine of choice B is one the operator provides.
- Reaction time: a followed folder is read every 30 seconds by default, so an answer takes up to about a minute.
  `--follow-base` shortens it.
