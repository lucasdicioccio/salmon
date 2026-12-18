# Postgres database

Creates a database on a local Postgres server.

```haskell
Postgres.database reporter server psql port (Database name)
```

Defined in [`Salmon.Builtin.Nodes.Postgres`](../../salmon-ops/src/Salmon/Builtin/Nodes/Postgres.hs).

## Effect site

The node's `ref` is `pg-db`, keyed by the port and the database name and the identity its `psql` runs as (`postgres` via `runuser` by default, see `postgresAdminRef`), so the same declaration under another invoker is another effect site. Two declarations with the same `ref` are the same effect site. If they differ, the last one wins and the other is reported `Conflicting`.

`Postgres.cloneDatabase` and `SreBox.PostgresTemplate.template` are on the same site (`Postgres.cloneSiteRef`: `pg-db` at the port and name through the default identity, whatever they run as), so a database, a clone and a template of one name on one port are reported `Conflicting`. Their `ref` depends on the port and the name only.

Migration (feature `063ed470`): the clone and template `ref` moved from the bare `(port, name)` to `((port, name), postgres via runuser)`. Their `down` drops the database, but the old `ref` is never retired: a `serve` process builds every `ref` with its own code, starts with no nodes, and keeps none when it exits. A `serve` on the new binary only sees the new `ref`. Its `check` finds the marked clone or the stamped template, so it does nothing. `run up` and `run down` do what they did before.

## check

No check: `run up` applies it every time (a no-op when the database exists). Under `serve` it parks and nothing watches it.

## up

`CREATE DATABASE` as the postgres user, on the local server at this port, unless `pg_database` already has it.

## down

Nothing: this node never drops a database.

## What it never shows

Nothing secret is involved. The card shows the database and the port.

## Its web UI card

The card is opt-in, attached per node. It is presentation only: it is left out of the node's representative, so adding it or dropping it restarts nothing.

```haskell
withCard (Cards.pgDatabase port db) (Postgres.database reporter server psql port db)
```

The card is in [`Salmon.Builtin.Cards`](../../salmon-ops/src/Salmon/Builtin/Cards.hs). It shows the facts listed above, the last check in the node's own words, and what `up` and `down` do. It also links back to this page.
