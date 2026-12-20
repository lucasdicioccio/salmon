# HA Postgres + bouncer + app-instance + LB control plane

Status: draft / not implemented as a whole. Of the phased plan, only the
first half of phase 1 exists: the operator-driven pair of
`specs/pg-switchover.md` (`SreBox.PostgresPair`, `salmon-pgpair`); the
Patroni half is still a sketch. Phase 3 has its recipe (`SreBox.AppInstance`:
one instance against one bouncer of a pair), phase 4 its pure fan-out
(`SreBox.DnsFanout`), and phase 5 a first slice, `salmon-control-plane`
(`ControlPlane.*`, on the pair only; see "`salmon-control-plane`" in
`resources/module-notes.md`), all Layer 0 only. Phases 6–7 (hardware
profiles, monitoring) have no code.
This is a design sketch to react to, not a committed plan.

The database tier (§1–2) has moved to `pg-switchover.md` (operator-driven,
two nodes) and `pg-patroni.md` (automatic failover). This spec keeps the
bouncer/app/LB/DNS/monitoring picture around them.

## Problem

We want to host a service (multiple services, eventually) on top of:

- a replicated Postgres pair per logical cluster, WAL-streamed both ways
  across two machines so each machine holds one primary and one standby
  ("diagonal" replication — machine.ab.0 is primary for `pg.a`/standby for
  `pg.b`, machine.ab.1 is the mirror image),
- pgbouncer in front of each cluster, pointed at whichever side currently
  holds the primary role,
- app instances (PostgREST-style, plus the user's own "internaltool" service) that
  need their own pg users/roles/secrets/CORS/rate-limit settings, sat behind
  the bouncers,
- a front load balancer (or a small HA pair of them) fronting the bouncers
  and app instances, with DNS pointed at it,
- monitoring/alerting across all of the above,
- multiple *sizing tiers* of this whole shape — shared multi-tenant
  deployments and dedicated ones on different hardware profiles.

Sketch (as given):

```
 ┌────────────────────┐        ┌────────────────────┐
 │ pg.a   pg.b         │  wal   │ pg.a   pg.b         │
 │ (primary) (standby) │◄──────►│ (standby) (primary) │
 │ machine.ab.0         │        │ machine.ab.1         │
 └──────────┬──────────┘        └──────────┬──────────┘
      bouncer.a                       bouncer.b
            │  (crossed: every app instance can reach either bouncer)
   internaltool.a.0  internaltool.b.0  internaltool.a.1  internaltool.b.1  postgrest.b  control-plane
            └──────────────────────┬──────────────────────┘
                                   LB ── DNS
```

Sticky note requirement: **control-plane seeds must be unfoldable to**
machines, pg clusters (certs, users), bouncers, app-instances (pg-users,
secrets, roles, cors-settings, rate-limit-settings), load-balancers (DNS
configs), PostgREST configs (secrets, pg-users), and monitoring/alerting
configs.

## What already exists (inventory)

Salmon already has most of the *leaf* building blocks this needs; nothing
below is new work:

| Diagram box | Existing code |
|---|---|
| pg primary/standby, WAL streaming | `Salmon.Builtin.Nodes.Postgres` (`primaryReplicationSetup`/`standbyReplicationSetup`/`replicationUser`/`EnsurePhysicalReplicationSlot`) — exercised today only by the hand-run `salmon-postgres-replication-fixture`, not wired into a real recipe |
| bouncer.a / bouncer.b | `Salmon.Builtin.Nodes.PgBouncer` — takes plain host/port/dbname/user/password, deliberately decoupled from how the upstream cluster was provisioned |
| LB | `Salmon.Builtin.Nodes.Nginx` — vhost list → upstream group, reverse proxy. Nothing HA (keepalived/VRRP) for "load-balancer(s)" plural yet |
| DNS | `SreBox.MicroDNS`, `SreBox.DNSRegistration` |
| app instance (internaltool/postgrest shape: pg-user, secret, connstring, systemd unit, pushed to a remote box) | `SreBox.Postgrest` is the exact template — build the "internaltool" recipe by mirroring its `PostgrestSetup`/`setupPostgrest` shape, not by generalizing it prematurely (see `[[recipe_key_exchange_agnostic]]`-style convention: pass in pre-provisioned secrets, don't invent a transport) |
| seed → directive → ops, long-running convergence | `Salmon.Builtin.CommandLine.execCommandOrSeed`, `Salmon.Actions.Serve` (`World`/`Epoch`/`NodeState`) |
| declaring "which pg cluster/user/db" | `SreBox.PostgresInit`, `Postgres.CreateDB`/`CreateUser`/etc. |

What's genuinely missing:

1. A recipe for **a replicated pair and moving its primary**, which is now
   `pg-switchover.md`, and for **automatic failover**, now `pg-patroni.md`.
2. (Was: a seed carrying forward "which side is primary" from one `config` to
   the next. Neither design needs it; see §1–2.)
3. **Sizing tiers / hardware profiles** (shared vs. dedicated) as a
   first-class concept threaded through machine/cluster seeds.
4. A **control-plane seed** that unfolds into the sub-seeds for
   machines/clusters/bouncers/app-instances/LB/DNS/monitoring, per the
   sticky note.
5. **Monitoring/alerting nodes** — zero Prometheus/alerting builtins exist
   in the repo today.
6. An **HA front LB** story — today's `Nginx.hs` is a single reverse proxy
   config renderer; "load balancer(s)" plural in the diagram implies either
   DNS-level multi-A-record fanout (already partially available via
   MicroDNS) or a keepalived/VRRP-style active/standby pair, neither of
   which has a builtin yet.

## Design goals / non-goals

Goals:
- Reuse every existing builtin/recipe listed above unchanged; new code
  should be composition, not rewrites.
- Keep the "recipes are key-exchange/secret-transport agnostic" convention:
  new recipes take pre-provisioned secrets/certs/files, never invent a way
  to move them (matches the existing constraint on `salmon-ops-recipes`
  modules).
- Salmon never decides *when* to fail over. Either an operator declares
  where the primary is (`pg-switchover.md`), or Patroni decides and salmon
  never mentions the primary at all (`pg-patroni.md`). There is no third
  mode where salmon guesses.
- Sizing tiers should be data (a profile value in the seed), not a code
  fork — a shared-tier deployment and a dedicated-tier deployment should go
  through the same recipes with different profile values.

Non-goals (v1):
- Automatic failover built into salmon. Salmon has no consensus, so it
  delegates that to Patroni; see `pg-patroni.md`.
- A generic multi-service control plane. Build this for the pg/bouncer/app/
  LB shape in the diagram; generalize later only if a second, differently-
  shaped service shows the abstraction is right.
- Monitoring dashboards/alert rules content — v1 is just "the nodes exist to
  install and configure an agent," not a curated set of alerts.

## Proposed architecture

### 1–2. The database tier: superseded by two specs

This section used to sketch a `PgClusterPair` recipe whose seed carried
`pair_primary_side`, and a state-file convention to carry that side forward
from one `config` to the next. Both are replaced. Which one applies depends
on who decides where the primary is:

- **`pg-switchover.md`**: the operator decides. Two machines, the primary's
  location is a per-pair field in the directive, and salmon moves it with a
  resumable switchover (or a failover the operator vouches for). No state file
  is needed: without automatic failover, the declaration *is* the truth. This
  is the tier for test harnesses, disaster scenarios and low-SLA services.
- **`pg-patroni.md`**: Patroni decides, with etcd for consensus. The primary's
  location must **never** appear in a directive, or the first automatic
  failover makes every `run up` fight it. Admin nodes and bouncers reach the
  leader through a routed endpoint (HAProxy, a VIP, or libpq multi-host)
  instead.

The cross-replicated two-machine layout (`pg.a` primary on machine.ab.0,
`pg.b` primary on machine.ab.1) works for the first, as a data choice rather
than a code fork. For the second it needs a third, small machine running only
etcd, since two machines cannot form a quorum.

`bouncerUpstream` survives only in the first: under Patroni the bouncers'
upstream is the routed endpoint, which never changes.

The general idea of a seed that reads back what it last converged to (stable
secrets, stable port allocations) is still worth having, but nothing here
needs it any more. Build it when the first real case appears.

### 3. Sizing tiers / hardware profiles

A `Tier` value threaded through the control-plane seed, data not code:

```haskell
data Tier
    = Shared     -- multiple logical clusters/instances per machine
    | Dedicated  -- one logical deployment owns the machine
    deriving (Eq, Show, Generic)

data HardwareProfile
    = HardwareProfile
    { profile_tier :: Tier
    , profile_pg_shared_buffers :: Text   -- e.g. postgresql.conf tuning knobs
    , profile_bouncer_max_client_conn :: Int
    , profile_app_instance_count :: Int
    -- extend as real constraints show up; resist modeling resource limits
    -- (cgroups/systemd slices) until a concrete need forces it — nothing in
    -- salmon-ops does resource-limiting today
    }
```

`Postgres.defaultReplicationTuning` and `PgBouncer.BouncerConfig`'s
size-shaped fields (`bouncer_max_client_conn`, `bouncer_default_pool_size`)
already exist as plain values a `HardwareProfile` can feed — no changes
needed to those modules, just don't hardcode the numbers in the new
control-plane recipe.

### 4. Control-plane seed unfolding

Mirror the existing `Migrator.Seed` → `Migrator.Spec` → `Migrator.Ops`
three-file split (`salmon-apps/src/Migrator/`), one level deeper, so the
control-plane binary follows the same seed→spec→ops shape every other
salmon binary already uses (per CLAUDE.md's "seed → spec → ops CLI
protocol" section) instead of inventing a new pattern:

```haskell
-- ControlPlane/Seed.hs — human/CLI-facing, ParseRecord
data ControlPlaneSeed
    = ControlPlaneSeed
    { cp_tier :: Tier
    , cp_pair :: ClusterSeed              -- see pg-switchover.md / pg-patroni.md
    , cp_app_instances :: [AppInstanceSeed]  -- internaltool.a.0, internaltool.b.0, ...
    , cp_postgrest :: [PostgrestSeed]
    , cp_lb :: LbSeed
    , cp_dns :: DnsSeed
    , cp_monitoring :: MonitoringSeed
    }

-- ControlPlane/Spec.hs — FromJSON/ToJSON directive, output of `config`
data ControlPlaneSpec
    = ControlPlaneSpec
    { cps_pair :: Pair               -- a Patroni cluster for anything serving real traffic;
                                     -- SreBox.PostgresPair only for test/disaster/low-SLA use
    , cps_bouncers :: [PgBouncer.BouncerConfig]
    , cps_app_instances :: [AppInstanceSetup]     -- mirrors PostgrestSetup
    , cps_postgrest :: [PostgrestSetup]
    , cps_lb :: Nginx.NginxConfig
    , cps_dns :: ...
    , cps_monitoring :: ...
    }

-- ControlPlane/Ops.hs — Track' ControlPlaneSpec -> Op, composing the above
-- recipes exactly as SreBox.Postgrest/SreBox.Initialize already do
```

`gen :: ControlPlaneSeed -> IO ControlPlaneSpec` is where all the "unfold
one seed into machines/clusters/bouncers/..." fan-out happens — e.g.
deriving each `internaltool.X.N` instance's pg-user name from `X`/`N`
deterministically, deriving bouncer upstream lists from `cps_pair` +
`bouncerUpstream` above, deriving the LB's vhost upstream list from the
concrete app-instance ports. This step is pure fan-out/derivation logic,
independently testable without touching any `Op`/IO machinery (same
argument `advance-querying.md` makes for why directive-shape is worth
pinning down separately from execution).

Whether one `ControlPlaneSeed` should directly enumerate every app instance
(as sketched above) or itself be built from a smaller "how many of each
tier" description is an open question below — start with explicit
enumeration (simplest, matches how `Migrator.Seed` already just lists
fields) and only introduce a generator if the enumeration gets unwieldy.

### 5. Monitoring/alerting — new builtin, deliberately thin in v1

New `Salmon.Builtin.Nodes.Monitoring` (naming TBD) module, following the
`PgBouncer.hs`/`Nginx.hs` shape exactly (a config value type, a render
function, `justInstall` + `Systemd.systemdService`/`restartService`). v1
scope: install and configure a metrics agent (node_exporter-style) per
machine and a scrape-target list on whatever central collector exists —
*not* alert rule content, dashboards, or the collector itself, all of which
need a stack decision first (see open questions).

### 6. HA front LB

Two independently-shippable pieces, not one:
- **Multiple LB instances**: `Nginx.setup` already renders a full config
  from a value — running it on two boxes is just calling it twice with the
  same `NginxConfig`. No new code.
- **Active/standby or DNS-fanout in front of them**: either extend
  `SreBox.DNSRegistration`/`MicroDNS` to publish multiple A records
  (client-side failover/round-robin, simplest, no new node), or add a new
  `Keepalived`/VRRP builtin for a floating VIP (real HA, meaningfully more
  work: needs its own idempotency story per CLAUDE.md's conventions section
  since `keepalived.conf` has no natural "replace" verb, would likely follow
  the `Netfilter.rule`-style `prelim`-based skip). Recommend starting with
  DNS fanout and only building VRRP support if it's a hard requirement.

## Open questions

- **Which database tier per deployment tier (decided, owner, 2026-09-26):**
  everything that serves real traffic runs on `pg-patroni.md`, whatever its
  sizing tier: an operator should not have to notice an outage, so Patroni decides
  where the primary is, and the primary's location never appears in a directive.
  `pg-switchover.md`'s pair stays what its own spec says it is: the tier for test
  harnesses, disaster scenarios and low-SLA services, where a declared primary is
  the point. Consequences: `cps_pair` holds a Patroni cluster (plus its routed
  endpoint) for a real deployment and a `Pair` only for those other uses, so the
  seed needs both variants; every real deployment needs the third, small etcd
  machine (two machines cannot form a quorum); and the control plane's real path
  waits on the Patroni work (`pg-patroni.md`) rather than on the pair.
  (The etcd machines are now declarable with the deployment, opt-in: `cp_etcd`, its
  members founding or joining, over TLS from pre-provisioned files, Patroni pointed at
  the founders; Layer 0 plus a podman hand-run, see "`cp_etcd`" in
  `resources/module-notes.md`. Without it, etcd is still taken as running at
  `cluster_etcd_hosts`, plain HTTP.)
- **Monitoring stack**: Prometheus + node_exporter + something for alerts
  (Alertmanager? a hosted service?) — needs a decision before §5 can be
  more than a stub.
- (Decided for phase 3, see "`SreBox.AppInstance`" in `resources/module-notes.md`:
  a generic app instance of which internaltool is one, and one connection
  string to one named bouncer, since every bouncer of a `PostgresPair` routes
  to the declared primary. The two questions below are kept as they were asked.)
- **"Internaltool" vs. generic app-instance**: is `SreBox.Postgrest` close enough
  to fork/mirror directly, or does internaltool need meaningfully different
  shape (its own migrations, non-PostgREST HTTP surface, different secret
  set)? Affects whether §4's `AppInstanceSeed` is its own new module or a
  thin renaming of `PostgrestSeed`.
- **Cross-wiring in the diagram** (every `internaltool.X.N` reaching *both*
  bouncers, not just its "own" one): intentional (read replicas via the
  standby-side bouncer, or just redundancy), or a simplification in the
  sketch? Determines whether `AppInstanceSetup` takes one connstring or a
  primary/replica pair.
- **Enumeration vs. generator for `ControlPlaneSeed`** (§4): revisit once
  a first real deployment shows how many app instances/tiers actually need
  representing.

## Phased plan

1. The database tier: `pg-switchover.md`'s phased plan, then
   `pg-patroni.md`'s. Each has its own Layer 3 disaster scenarios.
2. (Was: the previous-seed state convention; dropped, see §1–2.)
3. `AppInstanceSeed`/internaltool recipe (§4, mirroring `SreBox.Postgrest`),
   wired to a single pair — no LB/DNS/monitoring yet.
4. LB + DNS wiring (§6, DNS-fanout option first).
5. `ControlPlaneSeed` (§4) tying 1–4 together end to end for one tier.
6. `HardwareProfile`/`Tier` (§3) threaded through, second tier added.
   (Done, Layer 0: `cp_profile`, see "`cp_profile`" in `resources/module-notes.md`;
   the tier decides placement, the profile's sizes feed the pair's settings and the
   bouncers' pool fields; no tier carries default numbers.)
7. Monitoring (§5), stub scope.
   (Done for the Patroni variant, Layer 0 plus a podman hand-run: `cp_monitoring`, see "`cp_monitoring`" in
   `resources/module-notes.md`: node_exporter on every machine of the database tier, HAProxy's own exporter on
   every box, Patroni's `/metrics` on every member, one `file_sd_configs` file written on the commanding machine
   (owner's answer on PR 429: not shipped to the collector; the operator points Prometheus at it, or a later card
   ships it). No dashboards or collector: the stack question below is still open; node_exporter's systemd
   sandboxing is opt-in, `mon_agent_hardened` (feature 8b42712b). PgBouncer's own metrics are opt-in `mon_pgbouncer`, see "`mon_pgbouncer`" in
   `resources/module-notes.md`. Alert rules: opt-in `mon_alerts` (feature `4a3595b2`, see "`mon_alerts`" in the
   module notes), one Prometheus rule file written on the commanding machine beside the targets file, loaded by
   the operator; they report, nothing acts on them. A later card shipping the targets file to the collector ships
   the rule file too. TLS and basic auth on node_exporter, HAProxy's exporter and pgbouncer_exporter, with the
   collector's matching scrape configuration, are opt-in `mon_security`, from pre-provisioned files (feature
   `e1f55a4b`, see "TLS and basic auth" under "`cp_monitoring`"); Patroni's `/metrics` stays plain HTTP.)

## Future work

- VRRP/keepalived-based LB HA (§6), if DNS fanout turns out insufficient.
- Generalizing the control-plane seed pattern beyond this one service shape,
  if/when a second differently-shaped service needs the same treatment.
