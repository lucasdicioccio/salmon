# Postgres replication slot

Creates a physical replication slot.

```haskell
Postgres.replicationSlot reporter psql port slot
```

Defined in [`Salmon.Builtin.Nodes.Postgres`](../../salmon-ops/src/Salmon/Builtin/Nodes/Postgres.hs).

## Effect site

The node's `ref` is `pg-replication-slot`, keyed by the slot name and the identity its `psql` runs as (`postgres` via `runuser` by default, see `postgresAdminRef`), so the same declaration under another invoker is another effect site. Two declarations with the same `ref` are the same effect site. If they differ, the last one wins and the other is reported `Conflicting`.

`Logical.logicalSlot` (`Salmon.Builtin.Nodes.Postgres.Logical`) makes a logical slot on this same site, on purpose: one cluster has one slot of a name, so a physical and a logical slot of one name are `Conflicting`. Its `logicalSlotAs` takes an `Invoker`, as `replicationSlotAs` does, and keys through it, so the two collide only when they run as the same identity.

## check

No check: `run up` applies it every time (it is idempotent). Under `serve` it parks and nothing watches it.

## up

Creates the physical replication slot unless `pg_replication_slots` has it.

## down

Nothing: the slot is left. A slot nobody reads from holds WAL back, so drop it by hand once its standby is gone.

## What it never shows

Nothing secret is involved. The card shows the slot, its kind and the port.

## Its web UI card

The card is opt-in, attached per node. It is presentation only: it is left out of the node's representative, so adding it or dropping it restarts nothing.

```haskell
withCard (PgCards.replicationSlot port slot) (Postgres.replicationSlot reporter psql port slot)
```

The card is in [`Salmon.Builtin.Cards.Postgres`](../../salmon-ops/src/Salmon/Builtin/Cards/Postgres.hs). It shows the facts listed above, the last check in the node's own words, and what `up` and `down` do. It also links back to this page.
