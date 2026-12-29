# The database service: the worker

`salmon-database-worker` opens small Postgres databases for programs that ask, gives each a login, and closes them. It is the first part of
the [database service](../specs/database-service.md): the program with the power, which listens to nobody. The part that programs will talk
to is not written; until then somebody, or a script, writes the requests.

**Not for real data yet.** There are no backups, no limit on size, and nothing is ever removed.

## Set it up once

One PostgreSQL **16 or later**, and a role for the worker that is not a superuser. As the superuser:

```sql
CREATE ROLE salmon_database_worker LOGIN CREATEDB CREATEROLE PASSWORD '...';
REVOKE CONNECT ON DATABASE postgres, template1 FROM PUBLIC;
GRANT CONNECT ON DATABASE postgres TO salmon_database_worker;
```

The second line is needed because Postgres lets every login connect to every database unless told otherwise. It touches those two databases
only: any login that is not a superuser and used one of them needs a `GRANT CONNECT` of its own from then on. The worker never changes the rights on a
database that is not its own.

**If the server has other databases**, the worker refuses to open one as long as every login may connect to them, and names them. Two ways out,
yours to choose:

- take the right away there too, after giving it to the logins that need it (`GRANT CONNECT ... TO`, then `REVOKE CONNECT ... FROM PUBLIC`);
- leave their rights alone, keep the service's logins out in `pg_hba.conf`, and name these databases in `closed_another_way`. The worker cannot
  check that you did. The first line that matches wins, so these come first:

```
host  sameuser  "/^db_[a-z0-9]+$"  10.0.0.0/24  scram-sha-256
host  all       "/^db_[a-z0-9]+$"  all          reject
```

A database added to the server later is only looked at when the worker next opens a database.

Then the catalogue, `/etc/salmon-database/catalogue.json` (`--catalogue FILE` for another place):

```json
{ "server": "host=127.0.0.1 port=5432 user=salmon_database_worker dbname=postgres",
  "password_file": "/etc/salmon-database/worker.pass",
  "verifiers": "/var/lib/salmon-database/verifiers",
  "answers": "/var/lib/salmon-database/answers",
  "address": { "host": "db.internal", "port": 5432 },
  "entries": { "small-postgres": { "max_connections": 10, "max_databases": 20, "data_is_at": "home, machine A" } } }
```

- `server` is a libpq connection string without a password; `password_file` holds the password, every byte of it (no line end).
- `address` is what the answers say; without it, the host and port of `server`.
- `max_connections` is for one login; `max_databases` counts the closed ones, whose data is still there.
- `data_is_at` is repeated in the answers as you wrote it.
- `size_limit_mb`, `keep_days_after_end` and `backups_are_at`, which the design has, are **refused**: nothing enforces them yet.

It is read when the program starts. Changing it means restarting `run serve`.

**Who may write what.** The worker runs as a user of its own, not root. The asking side writes `verifiers` (and the requests); it must not be able to write
the catalogue, the password file or `answers`. The files of `answers` are readable by their group (`0640`).

## A request

```json
{ "entry": "small-postgres", "id": "k3v9x2m4", "want": "open", "login": 1 }
{ "entry": "small-postgres", "id": "k3v9x2m4", "want": "closed" }
```

The id is 8 to 32 lower-case letters and digits, best made at random. The database and its login are both named `db_` and the id. A
request with anything else in it is refused.

For a login, the asking side makes a password, and leaves only its **verifier** (`SCRAM-SHA-256$4096:...`, what Postgres itself would keep) in the file
`verifiers/ID.NUMBER`, here `verifiers/k3v9x2m4.1`. The file can go once the answer says that number is ready.

By hand:

```sh
w="salmon-database-worker --catalogue /etc/salmon-database/catalogue.json"
$w config --entry small-postgres --id k3v9x2m4 --login 1 | $w run up
$w config --entry small-postgres --id k3v9x2m4 --closed  | $w run up
```

Or from a folder, read again and again; `databases.json` there lists what is wanted, one entry per database:

```sh
$w run serve --follow /var/lib/salmon-database/requests --label databases --follow-base 5
```

```json
{ "salmon": 1, "id": "any name for this version",
  "seeds": [ { "directive": { "entry": "small-postgres", "id": "k3v9x2m4", "want": "open", "login": 2 } } ] }
```

Replace that file whole (write another one beside it, then rename). One wrong request in it does not stop the others. **A database that is no longer listed stays
as it is**, and so does everything when the list is empty: only `"want": "closed"` closes. Do not use `--follow-switch` here: it lets a document name another
program to run in the worker's place.

## What it does

- **Open.** Creates the database from `template0`, closed to all; takes away what every login may do with it; then gives its login the right to connect, to make tables
  in `public`, schemas, temporary tables, and the extensions Postgres trusts. The database belongs to the worker's role, not to the login.
- **A new login** is a higher number. The login is refused first and its sessions are ended, then it gets the new password. So programs are cut off for
  about half a second. A number is never given twice, nor a lower one after a higher.
- **Close.** The login is refused, its password forgotten, its sessions ended. The data stays, and the label of the database says when it was closed. A login
  with a higher number opens it again, with its data; one that was given before never does.

A login may change its own password (Postgres allows it to everybody); the next number replaces that one too.

## The answer

`answers/ID.json`, replaced whole: `ready` (with `login`, `host`, `port`, `database`, `user`, `max_connections`, `data_is_at`, `backups`), `closed`, or `refused`
with a `reason`. Compare `login` with the number asked: until the new one is ready, the file still says the one before. When the server
cannot be reached nothing is written, and the worker's own output says why.

| `reason` | What it means | What to do |
|---|---|---|
| `unknown-entry` | not in the catalogue | |
| `id-taken` | a database or a login of that name is there without this entry's label for this id | another id; the worker never takes it over |
| `full` | `max_databases` is reached | |
| `not-ready` | the server is not as described above; the worker's output says what is missing | the operator's |
| `not-found` | nothing to close | |
| `unfinished` | opening it was cut | ask for it to be open; the next run finishes it |
| `missing` | the database or its login was removed by somebody | the operator's: no empty database is made in its place |
| `old-login`, `closed` | that number was given already | a higher one |
| `no-verifier`, `bad-verifier` | the file is not there; or is not a SCRAM-SHA-256 verifier of at least 4096 rounds, a link, unreadable | |

A run that is cut, at any moment, is finished by the next one. Until then nobody gets in who should not; a login that was being changed is refused.

## Whose is it

Each database, and each login, has a comment: `salmon-database-service:1:ENTRY:ID:STATE:LOGIN:SINCE`. The worker does nothing to one that has not that comment for that very id.
Do not edit these comments, and do not rename the databases.

```sql
SELECT datname, shobj_description(oid, 'pg_database') FROM pg_database WHERE datname LIKE 'db\_%';
```

## Know its limits

- Whoever breaks into the worker can read and destroy every database it opened.
- The verifiers are never in salmon's reports. The **server's** own log holds them if it is told to log such statements (`log_statement = ddl`, or a failed statement).
- The size of a database, the disk and the processor are not limited: one project can slow or fill the server for the others.
- Tested with PostgreSQL 16 only. The details, and what was never run, are in the [module notes](module-notes.md).
