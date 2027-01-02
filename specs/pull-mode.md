# Pull mode: a `serve` that fetches its own declarations

Status: milestones 1 to 7 below are implemented (`Salmon.Actions.Follow`,
`Salmon.Actions.Follow.Scheduler`, `Salmon.Actions.Follow.Registry` and its
git/HTTP/DNS backends, `run serve --follow`, `--follow-cache`, `mode` in
`status`, `--status-sink`, `salmon-fleet status`, the verify-before-inject
hook, and signed documents behind `--follow-key`), and so is a document that
names its own binary (`--follow-switch`, "A document names its binary"); the rest is a
design sketch to react to, not a committed plan. It grew out of a fleet-management assessment; the companion
idea (a generic salmon server with web/terminal clients that render the live
`Dag`) is a separate sketch and is only referenced here where the two meet.

## Problem

Today's `run serve` only ever waits to be *pushed at*. Its whole input surface
is one `Handle`: `serveWith` forks a reader thread that `hGetLine`s into a
`TChan` and the loop reads commands off that channel
(`salmon-ops/src/Salmon/Actions/Serve.hs`, `serveWith`/`readInto`/`loop`).
The only way a declaration reaches a remote machine is a controller that
ssh-es in — and what it runs there is a one-shot `run up` with the directive
on stdin (`Salmon.Builtin.Nodes.Self.callSelf`), never a `serve`.

So the shape we have is hub-and-spoke push: a controller holds every
declaration, opens a connection per host per change, and learns an exit code
back. That has three limits that get worse with every host added:

- **Every host needs an inbound path from the controller** (ssh, a key, a
  firewall rule), and the controller must be up at the moment a change is
  wanted.
- **A `serve` on a remote host is unreachable once started.** `ssh host bin
  run serve` works, but nothing can then talk to it except that one ssh
  session's stdin.
- **There is no fleet-level state.** Each `serve` is an island; nothing
  answers "which hosts have converged to which declaration".

The missing mode is the inverse: a host that periodically *fetches* its
desired state from somewhere and converges on it — the kubelet / Puppet-agent
shape. It is the cheapest route to a fleet because it needs **no control
plane and no inbound port on any host**. Nothing in it requires consensus;
it requires a place to put documents.

```
controller ──writes──▶ dumb store (file / git / bucket / HTTP)
                            │ fetch                 ▲
              ┌─────────────┼─────────────┐         │ status
        host A: serve   host B: serve   host C: serve
          --follow        --follow        --follow
```

## What the loop already has

Most of a puller's semantics exist; what's missing is the transport and one
ordering rule.

- **`load <file>`** runs a file's lines through the command language, nested
  loads included, depth-capped (`loadFile`, `maxLoadDepth`). A puller is
  "`load` from somewhere else, on a trigger".
- **`only <seed>`** retires every other seed, **`up`/`down`** add/retire one,
  and **`clear`** retires all. Re-declaring an unchanged seed is a no-op
  because the ledger unifies by directive (`Salmon.Op.Ledger`, and
  `Serve.record`'s `Stale`-vs-unchanged comparison).
- **`autoconverge off` + `converge`** separates *recording* declarations
  from *acting* on them (`Serve.hs`, `AutoConverge`), so a fetched document
  can be applied as one atomic batch of declarations followed by a single
  pass, rather than N passes.
- **`up-directive <file>`** declares from a directive JSON rather than seed
  args, so a document can carry either spelling.
- **The reader is the only thing that assumes stdin.** `serveWith` already
  takes any `Handle`; the loop reads `Maybe String` off a `TChan`. Generalizing
  the reader to a *merged* source of lines is a small change.

## Design

### The fetched thing is a declarative document, not a command log

The document is the **desired set**: the seeds this host should have live.
It is *not* a sequence of `up`/`down` commands, and it is **JSON**, not seed
lines — JSON is what `up-directive` already speaks, what every tool that
might produce or inspect a document (CI, a web UI, `jq`, a controller written
in anything) speaks, and what a signature can be computed over
unambiguously. Seed-line spelling stays available *inside* it, as an array of
words, so a document can carry either a seed or a fully-configured directive:

```json
{
  "salmon": 1,
  "id": "web-api@2026-09-23T10:41:07Z",
  "seeds": [
    { "seed": ["base-packages"] },
    { "seed": ["app", "--version", "42"] },
    { "directive": { "...": "a directive JSON, as `up-directive` takes" } }
  ]
}
```

`salmon` is a format version; `id` is opaque, chosen by the publisher, and is
what `history` records (below). Anything else at the top level is ignored by
v1 so publishers can annotate — except `published`, an optional RFC 3339
timestamp that milestone 4 gave a meaning (see the open questions).

Reason for a document rather than a log: a log needs a cursor, exactly-once
delivery, and a story for a host that missed the middle of it. A document is
idempotent — safe to re-fetch, safe to fetch twice, safe to fetch after a
month offline. The puller diffs the document against the live ledger and
emits, on the loop's inbox:

```
autoconverge off
up   <seed A>        # in document, not live
up   <seed B>        # in document, already live -> no-op by the ledger
down <seed C>        # live, not in document
autoconverge on      # (restore whatever it was)
converge
```

`only` is the tempting one-liner but it is the wrong primitive: it retires
everything not named, which conflicts with a host following several labels
(each document covers only its own label's seeds) and with an operator who
typed something interactively that the document shouldn't know about. The diff is explicit about what it
retires; `only` is not.

`force`/`recheck`/`pause`/`resume` are *not* state and do not belong in the
document. They stay on a push channel (stdin today; a socket later) or in a
separate, consumed-once side file if there's a real need.

### Labels are addresses into a registry

A **label** is not a selector inside one big fleet file; it is *syntax for
addressing the latest document* in a larger registry. A host started with
labels `web-api` and `canary` fetches two documents — "latest for `web-api`",
"latest for `canary`" — and its desired set is their union. A registry is
anything that can answer "latest document for `<label>`", and the label is
spliced into an address by a small template the registry backend owns:

| registry backend | how `<label>` becomes an address | latest / change detection |
|---|---|---|
| directory | `<dir>/<label>.json` | mtime + content hash, or inotify |
| git repo | `<repo>/<label>/latest.json` (a subdirectory per label; history is git's) | commit id |
| HTTP | `https://controller.example/seed/latest/<label>` | ETag / `If-None-Match`, else hash |
| bucket | `gs://<bucket>/<label>/latest.json` (`Gcp/Storage`) | object generation |
| DNS | `<label>.<zone>`, e.g. `web-api.controller.salmon.example` | see below |

The DNS backend is the "hack" worth spelling out because it is cheap to poll
and salmon already runs DNS (`SreBox.MicroDNS`, `SreBox.DNSRegistration`), so
a controller can *publish* records with nodes that exist today. Two shapes:

- **Index only.** A `TXT` record at `<label>.<zone>` carrying
  `v=salmon1 url=<where the JSON is> sha256=<digest>`. The host polls DNS
  (one UDP round-trip, cached by TTL, no connection to the controller) and
  fetches the payload only when the digest changes. DNS is the registry's
  *index*; HTTP/git/bucket is its *storage*. This is the recommended shape.
- **Inline.** For a document small enough, the `TXT` record *is* the
  document (base64, chunked at 255 bytes as TXT allows). Fine for a
  one-seed label; not the general case.

Either way the record's TTL is a natural, controller-chosen lower bound on
how fast a change propagates, and the zone's serial is a fleet-wide "did
anything change" bit for free.

Every backend above is already something salmon can *do* as an op. That is
the point of the second observation: **the agent's inbox can be a node in its
own graph** — "the latest document for `<label>` from `<registry>` is at this
local path" is a `Filesystem`/`Git`/`Storage`/`Web` node with the usual
`check`/`up`/failure reporting, and the puller reads a local file that this
node keeps fresh. That gets fetch failures into the same `Report` stream as
everything else instead of a separate log.

Labels are given at start (`--follow <registry> --label web-api --label
canary`); a label file the host re-reads on each round is a cheap extension
so that re-labelling doesn't need a restart, and is not v1.

Two labels whose documents disagree about one effect site are not a
registry-level error: both seeds are declared, and the `Dag` reports the
collision as `Conflicting` exactly as it would for two interactive `up`s. The
registry is not where that is resolved.

A directory registry ships first (it's also the test harness: write a file,
watch the world change), git second (the natural "desired state is a repo"
workflow), HTTP and DNS-index after, bucket last.

### Change detection happens *before* injection — the one rule that's easy to get wrong

Every line that arrives on the inbox stops tending: `loop` calls
`stopTending` before handling any command, by design (a command is about to
act on the nodes). A naive poller that injected on every tick — even "nothing
changed" — would therefore **starve the supervisor**: at a 30s poll the
machines would never reach their 60s check ceiling, and a `managed` node's
watch would be interrupted every tick.

So the fetcher hashes / ETags what it got and injects **only on change**. An
unchanged poll must be invisible to the loop. Corollary: the poll interval
and the tending loop are independent; polling can be aggressive without
costing supervision anything.

### A scheduler owns the rounds: backoff toward the registry, debounce toward the loop

Polling rounds must be decoupled from inbound events, because there will be
both: a round is not triggered by a line arriving on stdin or a socket, and a
line arriving does not reset the round clock. The scheduler is one thread per
followed registry producing "fetch now" ticks, and it has two jobs that point
in opposite directions.

**Toward the registry: exponential backoff on failure.** A round that fails
(unreachable, 5xx, unparseable, signature bad) schedules the next one at
`min(cap, base · factor^n)` with jitter; a round that succeeds resets `n`.
Configuration is the usual four numbers (`base`, `factor`, `cap`, `jitter`)
with defaults in the tens-of-seconds to minutes range. This protects the
registry from a fleet hammering it during its own outage, and the jitter
spreads a fleet that all rebooted at once. A successful round that observed
*no change* keeps the base interval; there is no reason to slow down while
quiet, and the base interval (plus DNS TTL, for that backend) is already the
propagation bound the operator chose.

**Toward the loop: debounce on change.** A change observed in a round does
not inject immediately. The scheduler opens a quiet window (`debounce`,
default a few seconds, configurable up to minutes) and injects the *latest*
document seen once no further change has been observed for that long, with
a `max_wait` after which it injects regardless. This coalesces a publisher
that writes three times in a row (a CI job pushing per-label documents one
after another, an operator saving a file twice), so the controlled system
sees one diff-batch and one convergence pass, not three — and so a
half-published state is never applied. It also bounds how often the
supervisor is stood down by document traffic, which is the starvation rule
above restated as a rate.

Both knobs live on the follow, not on the seed: `--follow <registry>
--poll 30s --backoff 5s..10m --debounce 5s`. A `fetch` command on the loop's
input language triggers a round out of schedule (an operator who just
published and doesn't want to wait), and is the one place inbound events
touch the scheduler.

`Upkeep` has a ladder of the same shape (double to a cap, halve to a floor),
but it is a per-node question about *checks*; this one is per-registry about
*fetches*. They should not share code beyond a small `Backoff` value type.

### Merged input, one inbox

Rather than a second loop, the reader becomes a *set* of producers into the
existing `TChan`:

- stdin (today's behaviour, unchanged, and still what a piped script uses);
- the fetcher, injecting a diff-batch on change;
- later, a socket (the generic-server sketch).

The loop does not care which producer a line came from. This preserves the
property the loop's own comment defends: a piped script has every line queued
before the first pass ends and is never supervised. A fetcher whose first
fetch happens *before* the loop starts (i.e. on startup, synchronously)
behaves the same way — deterministic first convergence — and only later
changes arrive "live", handled by the tending loop as any interactive command
would be. `status` should say which it is (see "what this doesn't solve").

### Groups, canaries and rollouts are registry writes

Because a label addresses a document, host groups, canaries and staged
rollouts are **writes to the registry**, with no service tracking
membership: publish `app --version 42` under `canary`, watch the status sink,
then publish it under `web-api`. A host in both groups gets the union, which
for two versions of one app is a `Conflicting` in its `Dag` — visible, and
the publisher's mistake to fix, not the registry's. This is also the first
meaningful use of a unified `Remote` type (today `Self`, `Ssh` and `Rsync`
each define their own `{user, host}` record): a host is a name plus its
labels.

#### How long a change takes

Measured by `Test.FleetMachineVmSpec` (2027-01-02): seven small virtual machines on one computer, asking every 5 s, a service whose change
is a new configuration file and a restart, and a client that sends about 150 requests a second through the front.

| | to the last machine | requests that failed |
|---|---|---|
| all six web servers at once, 20 times | 3.1 to 6.2 s | none in 19 rounds of about 1500; **93 of 1113 in one** |
| the canary first, then the other five, 9 times | the canary's status after 5.3 to 9.4 s, the last machine after 8.9 to 13.5 s | none in about 2500 each time |
| a new supervisor (46 MB) on all seven, no service restarted, 4 times | 9.3 to 11.2 s | none |
| the front itself changed (there is one, and it is restarted) | 1 to 3 s | 3 to 29, within 0.1 s |

Few requests fail while web servers restart because the front asks the next one. A few were late by a second, the time after which it gives up
on a machine that is gone. In the round that lost 93, five of the six machines took the change within 0.4 s of each other. The front leaves a machine that failed
alone for two seconds, and for one second it had none left. That is the risk of changing one label at once, and it grows with a slower restart. A canary stays
up while the others change, which helps the front as well.

Nothing rolls a change out one machine at a time: within one label every machine takes it at its next round, which the jitter of
the rounds spreads over about 5 s. Two things were needed for the canary's status to be worth waiting for. It names a document only once the
loop has declared it (before, the new name stood for a moment beside the old nodes, all converged), and it says why a document was refused.

### The fetcher is an actor in `history`

Every declaration the fetcher makes is recorded in `history` with its
provenance — registry, label, document `id`, digest — as a distinct actor
from an operator's typed line or a `load`ed file. `LogEntry` grows an origin
(`Typed | Loaded path | Fetched registry label id digest`), and `history`
prints it. Cheap, and it is the only way an operator can tell "I typed this"
from "the document said so" when a host does something surprising.

### Status flows back the same way

After every pass the host pushes its `status` snapshot — the same JSON the
generic-server sketch wants for its `Dag` endpoint — to a sink: a file, an
HTTP `POST`, or a bucket object keyed by host. Fleet status is then a **fold
over those objects**, computed by whoever reads the store (a script, the
web UI, a `salmon-fleet status` subcommand), not by a running service. The
store is the only shared dependency and it's a dumb one.

*Since feature `d75b731f`:* a label whose newest document was not taken has a `refused` entry in the host's status, with why, until a
document is taken or the registry has the one in force again. `salmon-fleet status` shows `refused`, and the reasons on standard error.

Same rule as fetching: pushing status is itself an op (a `filecontents`, a
`Storage` upload), so a sink that's down shows up as a `Failed` node, not a
silently stale dashboard.

### Signed documents

Pulling inverts trust: today a host trusts whoever holds an ssh key to it;
in pull mode it trusts *the source*. TLS to the store covers transport. For
the document itself, the tree already has JWT signing (`SreBox.JWTSigning`),
`Keys`, and `Certificates` — a document can carry a detached signature the
puller verifies against a key it was started with, before any line is
injected. A document that fails verification is reported and ignored; the
last good one stays in force. Not in v1, but the hook (verify-before-inject)
should be there from the start so it's a function to fill in, not a
restructuring.

*Shipped* (milestone 7 below: `Salmon.Actions.Follow.Signature`,
`--follow-key`, `salmon-fleet keygen`/`sign`, `Test.FollowSignatureSpec`),
with deviations listed there. The one worth reading here: the key is a
**JWK**, not something `Certificates` produces — the tree's JWT signing
(`SreBox.JWTSigning`) is HMAC over a shared secret, which a host cannot be
handed without also handing it the power to sign, and `Keys.jwkKey` is the
one public-key format already written by the tree; the signature is EdDSA
over Ed25519 through `jose`, not a JWS (ECDSA and RSA keys since, milestone 7).

*Closed* (feature `66dbf803`; the gap was found reading the code against
Dominator's trust zones): a signature is bound to a label, and a key may be
bound to labels. The signed document carries a top-level `label`, the verifier
is told the label it is looking at and refuses a mismatch naming both, and
`--follow-key LABEL=FILE` makes a key speak for that label only. See
"Considered: ideas from Dominator", item 1, and CLAUDE.md's "Signature.hs"
paragraph.

### Bootstrap is the existing push pattern, once

`Self.uploadSelf`, then `ssh host bin run serve --follow <registry> --label …`
under a `Systemd.systemdService` unit (which gives restart-on-crash and
survives reboots). After that the controller **only writes documents** and
never ssh-es again. The push pattern isn't replaced; it's demoted to "day
zero".

*Shipped* (feature `6b0e20b9`; `SreBox.FollowService`, `salmon-init-locally
bootstrap --remote ... --follow ...`): the binary goes through `Nodes.Bootstrap`
rather than `uploadSelf`, for any architecture there is a build for, and may be
another salmon binary than the one that sends it. The unit gives a restart after a
crash; the cache gives what to apply when the registry does not answer at start.

### A document names its binary

*Shipped* (feature `7692d923`; `Salmon.Actions.Follow.Switch`, `run serve
--follow-switch DIR`, `salmon-fleet sign --binary FILE --binary-url TEMPLATE`).
A new graph shape needs a new binary; without this, somebody has to bring it to
each machine before the document that needs it. So the document names it:

```json
{"salmon": 1, "id": "web@43", "label": "web", "published": "2026-01-02T00:00:00Z",
 "binary": {"linux-x86_64": {"url": "https://bin.example/my-salmon", "sha256": "<64 hex>", "size": 57123456}},
 "seeds": [{"seed": ["--port", "8443"]}]}
```

The signature is the document's own: it covers the digest, and the digest covers
the bytes. Where they come from is not trusted. Rules:

- **Off without the flag**, and refused at start without a key and a cache, with
  unlabelled documents accepted, or with a directory others may write to. A
  follower without the flag ignores `binary`, as any member it does not know.
- **Nothing runs before its digest is right.** The download goes to a new file,
  has a size (the one signed, at most 512 MiB) and time limits, and is hashed
  from the file that will be executed. At each start the chosen file is hashed
  again, and it is that open file which is executed, not its path.
- **It is run before it is trusted with the machine**: `run serve-check` with the
  loop's own arguments, the documents already in its own cache. It must understand
  its command line, verify the documents and read every seed. It declares and applies nothing.
- **The switch** is an exec in place (same pid, for systemd nothing happened), or,
  under salmon-init, an exit. The new process attaches to the services there.
  A binary is not switched to while the loop itself holds a process that would
  end with it (a `Daemon`): it says which.
- **A trial**: until its first pass is over the new binary is on trial. Started
  three times without getting there, it is refused and the one before is back,
  with its own last document. It is tried again when a *newer* document names it.
- **No going back by replay**: once a label's document has named a binary, a
  document of that label published before the last one applied is refused, across
  restarts. A document that names a binary must have a `published`.
- **`status` says it** (`binary`: what runs, what was wanted, by which document,
  and why it was not taken), on the socket, over HTTP and in the status sink.

Not covered: what the old document declared and the new one does not is left
behind by the switch, as by a restart without `--journal` (which `--follow-switch`
is refused with, see *Persistence* below); retire it with a document for the old
binary first. A binary that starts and hangs in its first
pass is not found out. With several labels, one binary applies them all, so
their documents have to name the same one before it is taken.

## Interaction with the rest of the loop

- **`stopTending` before every command** — honoured unchanged; that's why
  change detection is load-bearing (above).
- **Persistence.** A host that can't reach the store keeps converging on its
  last fetched document — the right behaviour — *but only if that document
  survives a restart*. `World` is an `IORef` today; a puller that forgets on
  restart is worse than no puller (it comes up empty, tears nothing down,
  and looks converged). The fetcher should at minimum cache the last verified
  document on disk and replay it on start; the journal for `World` proper is
  its own item and should land first or alongside.
  *The cache shipped in milestone 4* (`--follow-cache`), and the journal after
  it: `run serve --journal FILE`, off without the option.
  **Decided (owner, 2026-09-26):** the `World` journal records the *declarations*
  only (which seeds are live), appended before each pass. Convergence states and
  `Upkeep` tallies are not journaled: each node's `check` re-derives them on the
  first pass after a restart. `--follow-cache` stays for fetched documents.
  **As shipped:**
  - *A declaration* is the directive a seed evaluated to, with its words and
    origin. No node and no `Ref` is in the file; the binary that reads it
    expands the directives again.
  - *A seed retired while the loop was down.* The first document a label
    answers with is compared with what the journal says its documents declared.
    What it does not have, and nobody else asked for (another label, somebody
    typing), is retired. Nothing converges and no machine tends before that
    first round is over, so it is not brought up first.
  - *A teardown cut short.* A `down`, `only` or `clear` is recorded as
    *retiring* before its pass, and leaves the file once its nodes are down. The
    next start finishes it.
  - *The registry away at the start.* Nothing is retired, and for a label the
    journal knows the journal is used, not the cached document: a crash between
    the two writes leaves the cache with the document before.
  - *A file that cannot be read* ends the start, with the line and the reason,
    and nothing touched: an empty start looks converged, and half a file could
    take down what the other half wants. The one exception is a last line
    without its line end, which was being written when the process died, before
    anything was done about it: it is dropped, and said.
  - *Not remembered*: `supervise`, `autoconverge`, `pause`. They belong to the
    person at the prompt.
  - *Not with `--follow-switch`*: a binary put back after a failed trial could
    find directives of the newer one, which it cannot read, and not start.
- **`supervise off`/`autoconverge off` typed interactively** should be
  respected by the fetcher — it must not silently re-enable either. The diff
  batch reads the current setting and restores it.
- **Rewrites** (`Salmon.Op.Rewrite`) already run once per convergence pass
  over the whole ledger; a document-driven batch is exactly one pass, so
  batching works as it does today with no change.
- **Two operators.** An interactive `up` for a seed the document doesn't
  mention is left alone by the diff (it only retires seeds it previously
  declared — the fetcher owns a *contribution* in the ledger's sense, and
  retires only its own). This is the ledger's set-not-refcount semantics
  doing its job.

## What this does not solve

- **Liveness / consensus.** Nothing decides a host is dead, same as today
  and deliberately (see `SreBox.PostgresPair`'s reasoning). A host that has
  stopped pushing status is *stale in the sink*, which is a visible fact, not
  a decision.
- **The store's availability** is one shared dependency. That is a storage
  problem (pick a durable store), not a control-plane problem.
- **Mid-pass arrivals.** A document change that arrives while the loop is
  idle is handled by the tending loop like any interactive command, not
  replayed deterministically. Correct, but `status` should report `mode:
  following` vs `mode: replay` so a test or an operator knows which
  guarantees apply. *It does, as of milestone 4*, with one shift in what
  `replay` means: not "the startup round was applied synchronously" (that is
  always true, and `following` covers it) but "the registry could not be
  reached at startup and the world is the cached document" — the case an
  operator actually needs to be told about. `interactive` is the third
  value, for a loop with no `--follow` at all.
- **Secrets in documents.** The document names seeds; seeds that need secret
  material should keep using pre-provisioned files (see the recipe
  key-exchange-agnostic convention), not inline them.

## Considered: ideas from Dominator

Not decided, and not scheduled unless a feature says so. Source: Dominator's
design document (`design-docs/Dominator/README.md`, Cloud-Foundations). Its
shape is different: a controller *polls* every agent (`subd`), diffs the agent's
filesystem against a required image and orders it to fetch and update, with
immutable images and near-atomic transitions as goals. So none of its transport
carries over. What does is its operational thinking about rollout and trust,
which pull mode has so far left to "registry writes".

### 1. A signature should be bound to a label, and keys to zones

Dominator keeps different trusted keys per trust zone (its `CA.pem` is a
"computed file", so a controller in a public cloud cannot push into the internal
zone). The equivalent here has a gap, from reading the code:

- `Follow.Verifier` is `Digest -> ByteString -> IO (Either Text ByteString)`:
  it is never told which label the bytes were fetched for, though both call
  sites (`Follow.hs`, the round and the cache replay) have it.
- `Signature.verifyEnvelope` verifies the `document` member and nothing else. A
  document's `id` is opaque and may be `web-api@...` by convention, but nothing
  checks that it names the label.
- `--follow-key` is one set for every label, and any one key accepts.

So someone who can write to the registry but cannot sign can copy a valid signed
`canary` document to the `prod` label's address, and every host following `prod`
applies it. The same swap works against the cache, whose entries are read back
through the same verifier. An older signed document can also be replayed unless
`--follow-refuse-older` is on and both documents carry `published`.

The swap, as a sequence:

```
writer (can write, cannot sign)   registry            host following `prod`
        |  copy signed canary doc     |                        |
        |  to prod's address -------->|                        |
        |                             |<--- fetch prod --------|
        |                             |---- canary doc ------->|
        |                             |      verify: signature valid (same key set),
        |                             |      nothing compares the document to `prod`
        |                             |                        |-- applies canary's seeds
```

The fix has two parts:

- **Bind the label.** A signed `label` in the document, checked by the verifier
  (which then needs the label as an argument), and a refusal that names both
  labels on a mismatch. Documents signed before this have no `label`: accept them
  behind an explicit flag for a migration window, and refuse by default after.
- **Keys per label.** `--follow-key LABEL=FILE`, so a key speaks only for the
  labels it is bound to. A bare `--follow-key FILE` keeps meaning "any label".

### 2. A rollout brake that needs no controller

Dominator's controller enforces global limits (the share of machines rebooting at
once, and health-failure rates correlated with updates). Pull has jitter and a
debounce, but a new document reaches every host within one poll interval, so a
bad one is fleet-wide within about a minute.

- **A deterministic stagger.** An optional `rollout: {"window": "1h"}` in the
  document: each host applies after `hash(host, digest) mod window`. No
  coordination, and the same host always lands in the same slot for one document.
- **A hold marker.** `{"hold": true}` under a label: hosts keep what they have
  applied and report `held` in the status document. It is the emergency brake,
  and it does not depend on publishing an older document, which
  `--follow-refuse-older` would reject.

### 3. Policy at the write path, and a gate on the sink

Dominator restricts who may write the MDB and rate-limits changes to the
required image (a minimum time to upgrade a cluster), and splits "planned" from
"required" so preloading is a safe permission and activating is not. Here the
registry is that write path:

- Owners per directory in a git registry (`canary/` by CI, `prod/` by people) need
  no code, only a paragraph in the guide.
- Minimum interval between publishes and a deprecated flag belong in a
  `salmon-fleet publish` command, not on hosts.
- The step "publish to `canary`, watch the sink, publish to `prod`" is a script
  today. `salmon-fleet gate --label canary --converged 100% --for 10m`, with an
  exit code, makes it something CI can wait on. It reads the sink documents
  `Actions.Fleet` already folds.

### 4. Reverting after a failed pass (opt-in, with a warning)

Dominator's update is near-atomic and ends in a health check. A pass here goes
node by node, so a failure leaves a half-applied world until the next document.
An opt-in `--follow-revert` per label could re-inject the previously applied
document if a health node fails within a window. It needs the cache to keep the
previous document. **Warning:** re-declaring the old document retires the new
seeds, which runs `down` on them: destructive for anything stateful (Postgres),
so never a default.

### 5. Lower priority, speculative

- **Preload.** A `planned` list that stages downloads and builds without
  activating. Nodes have no "stage only" notion; it needs a marker in `dynamics`
  first.
- **Document expiry.** An `expires` timestamp so a host reports
  `document-expired` (a visible fact, not a decision) if the registry has been
  unreachable past it. It fits "nothing decides a host is dead".

### Review notes (owner, on PR #41)

Directions, not decisions; each answers one paragraph above.

- **Atomic transitions without a diff primitive.** Dominator diffs a filesystem
  against an image. Here that is not needed. What can be added is an operation
  whose file contents arrive through an atomic link or atomic move, so a file is
  never half-written. A *staged* operation is also possible: a first op computes
  a decision, the next dependent op reads it and skips its turn-up work when the
  decision says nothing changed.
- **Known labels at compile time.** Add types so the set of labels is fixed when
  the binary is built (item 1), rather than an arbitrary string checked at run
  time.
- **Time gates by graph rewriting.** For the stagger and hold (item 2), a node
  that checks a point in time has passed and otherwise waits. To keep delay logic
  out of every operation's author, introduce these gates by graph rewriting (the
  `Op/Rewrite.hs` mechanism), not in each recipe.
- **Atomic flips.** For a revert (item 4) the best available is to atomically
  flip the wanted and unwanted seeds in one go, not to undo a half-applied pass.
- **Staged depth is a seed parameter.** How deep a rollout is staged (item 5,
  preload) is a different, parameterized seed, not a new mechanism.

### Not for us

Image-based immutability, whole-filesystem scanning, and a central controller
that holds global fleet state. Ours is host-reported and eventually consistent,
which is what "What this does not solve" already says.

## Non-goals (v1)

- A server that *pushes* to hosts (that's the generic-server sketch, and a
  socket per host).
- Rollout orchestration (wait for A before B) beyond what labels + registry
  writes give.
- Any selector or query language: a label is an address, nothing more.
- ~~Signing (hook only).~~ Shipped in milestone 7; still out: rotation and
  revocation beyond "several `--follow-key` flags", signing inside a
  registry.
- A label file re-read at runtime (labels are start-time flags in v1).

## Decisions taken

- **JSON documents**, not seed lines, for tool support and for something a
  signature and a digest can be computed over; seed-line spelling survives
  as a word array inside them.
- **The fetcher is a first-class actor in `history`**, with registry, label,
  document id and digest.
- **A scheduler decouples rounds from inbound events**, with exponential
  backoff (base, factor, cap, jitter) toward the registry and a debounce
  window (plus `max_wait`) toward the loop — the first protects the
  registry, the second the controlled system.
- **Labels address documents in a registry**; the registry backend owns the
  template that turns a label into an address (a directory, a git
  subdirectory, an HTTP path, a bucket prefix, or a DNS name under a zone).

## Open questions

- DNS-index record format: one `TXT` with `url=` and `sha256=` as sketched,
  or a `URI` record plus a `TXT` digest? And whether the inline-document
  variant is worth having at all.
  *Settled as sketched* (milestone 6): one `TXT` at `<label>.<zone>` reading
  `v=salmon1 url=<https url> sha256=<hex>`, fields in any order after the
  version, a record longer than one string joined the way `TXT` readers do.
  Two things decided it. A single record is one lookup and one atomic
  write for the publisher — a `URI` plus a `TXT` can be observed with one
  updated and the other not, which is exactly the "index announces what the
  store does not serve" state the digest check refuses, only now
  manufactured by the index itself. And the `sha256=` field *is* the change
  detection: the record's digest is the stamp, so a round that finds it
  unchanged makes no HTTP request at all, which a `URI` record would not
  carry. The `URI` variant was not done; nothing stops a later reader from
  also accepting it. The inline-document variant was not done either and
  is not planned: base64 chunked over 255-byte strings for a document that
  is JSON anyway buys nothing a small HTTP store does not, and the record
  size would bound the document.
- Does the document `id` need to be ordered (so a host can refuse to move
  *backwards* if a registry serves a stale copy from a lagging replica), or
  is "latest is whatever the registry says" enough? Leaning: an optional
  `published` timestamp, refuse-older as a flag, off by default.
  *Settled as the leaning says* (milestone 4): `id` stays opaque; a document
  may carry `published` (RFC 3339) at its top level, and under
  `--follow-refuse-older` a fetched document published before the one
  already applied *or pending* for its label is reported `Stale` and not
  injected. Off by default; without `published` on both sides the latest is
  whatever the registry says. Two details worth knowing: the comparison is
  against the pending document when there is one, not only the applied one,
  since "do not move backwards" has to hold inside a quiet window too; and a
  `published` that does not parse is a malformed document rather than an
  ignored annotation, because a flag that silently skipped a mistyped
  timestamp would not be doing its one job.
- Whether `debounce` should also apply to the *first* fetch at startup
  (probably not: startup wants the deterministic synchronous fetch, and
  there is nothing to coalesce yet).
  *Settled as the leaning says*: the startup round is synchronous and what
  it finds is injected at once, before standard input is released; the
  window applies from the first scheduled round on. A restart therefore
  applies the registry's current document immediately, even if the
  publisher is mid-write — which is the same exposure milestone 2 had, and
  the price of a deterministic first convergence.

## Suggested milestones

1. **Reader generalization.** `serveWith` takes a list of line producers
   instead of one `Handle`; stdin is one producer. No behaviour change;
   `Test.ServeSpec` still passes untouched.
2. **Document format + directory registry.** The JSON shape, `--follow
   <dir> --label <l>`, one document per label, union across labels,
   mtime+hash change detection, diff-batch injection, fetcher-owned
   contribution, fetcher origin in `history`. Layer 1 test: write the file,
   assert the world; rewrite identical content, assert *no* command was
   injected (the starvation rule, as a test).
   *Shipped* (`Salmon.Actions.Follow`, `Test.FollowSpec`), with two
   deviations: the batch is one structured `Serve.Batch` inbox entry rather
   than text lines (so the loop, which alone knows the `autoconverge`
   setting, restores it, and no other producer's line can land mid-batch),
   and the "fetcher-owned contribution" is computed in the fetcher as the
   union across its labels — the ledger keys a declaration by its directive,
   so it cannot retire "only its own" copy of a seed an operator also typed.
   Rounds ran on a fixed `--follow-interval` until milestone 3.
3. **Scheduler.** Backoff with jitter toward the registry, debounce with
   `max_wait` toward the loop, the `fetch` command. Test: three writes
   inside the window yield one pass; a failing registry is polled on the
   ladder, not the base.
   *Shipped* (`Salmon.Actions.Follow.Scheduler`, `Test.FollowSchedulerSpec`),
   with three deviations: the knobs are six flat flags
   (`--follow-base/-factor/-cap/-jitter/-debounce/-max-wait`, with
   `--follow-interval` kept as the base's older name) rather than the
   `--poll 30s --backoff 5s..10m` spelling above; a label with no document
   is not a failed round (the registry answered), so only a throwing
   registry or unparseable bytes climb the ladder; and the ladder's first
   rung is the base itself (`min(cap, base · factor^(n-1))`), so a single
   failure is retried no later than a success would have been. One
   consequence for the loop: `Batch` carries an origin per command, since
   a window can close over several labels at once and `history` must still
   say which document each declaration came from.
4. **Cached last document + `mode` in `status`.**
   *Shipped* (`--follow-cache DIR`, `--follow-refuse-older`, `Serve.Mode`,
   `Test.FollowCacheSpec`), with four deviations. The cache is written
   after every *injection* (bytes, sha256 and id per label, a temp file
   renamed into place), not after a verified convergence — the fetcher
   does not learn whether the loop's pass succeeded, and "the last document
   the loop was told about" is the right thing to come back to anyway. A
   label is replayed when its startup fetch *fails*, which covers the
   registry throwing and its bytes not parsing (a half-written file at the
   moment of a restart is the realistic case), but not the registry
   answering "no document" — the registry answered, and the cache is not
   deleted either, so it will be replayed the next time the registry is
   unreachable. `replay` is entered only at startup and turns to
   `following` at the first later round in which every label answers; a
   failure after that is `Backoff`, not a mode, since the world is still
   the registry's last word. And the directory registry now throws when
   its directory is missing instead of answering "no document", because
   the cache hinges on telling those apart. The `Followed` record
   (`Serve.hs`) is the loop's only view of the fetcher — the fetch hook
   and an `IO Mode` — and `mode` lives on `StatusReport` itself, so the
   HTTP `/status` gets it from the same encoder.
5. **Status sink** (file first), and a `salmon-fleet status` that folds a
   directory of them.
   *Shipped* (`Salmon.Actions.Serve.StatusSink`, `Salmon.Actions.Fleet`,
   `salmon-fleet` in `salmon-apps`, `Test.StatusSinkSpec`), with four
   deviations from the sketch above. **The sink is not an op in the host's
   graph.** "Status flows back" wanted a `filecontents`/`Storage` node so a
   sink that is down shows as a `Failed` node; but a node is applied *by* a
   pass, and the document must be written *after* the pass it describes,
   which a node inside that pass cannot do. It is a reporter beside the
   loop's (watching for `ConvergeStop` and `Follow.Injected`) plus a
   read-only accessor to the world and a timer, and a failed write is a
   `Serve.SinkFailed` report — the same information, on the same stream,
   once per run of failures. **It writes more often than "after every
   pass":** also after every follow injection and every
   `--status-sink-interval` seconds (10) with nothing happening, so that a
   host that has gone quiet is visibly one whose `written` is old. **The
   fetcher's reports had to become a `--json` stream first** (`stream:
   "follow"`, the fourth constructor of `Salmon.Reporter.Tagged`); until
   then `Injected`/`Backoff`/`Replayed` printed as text under `--json` and
   no sink could carry them — which the sketch did not anticipate because
   it predates `--json`. And **the host is `uname -n`**, so two loops on one
   machine write two documents naming one host, and the fold shows two rows
   rather than picking; `--status-sink-host NAME` is that override, added
   once (2026-09-25) rather than speculatively. `salmon-fleet status DIR [--label
   L] [--stale S] [--json]` is the fold: one line per document, host order,
   converged/errored/total off `status.nodes`, stale past `--stale` (60s) as
   a flag and never a decision. Only the file sink exists; a bucket object
   or an HTTP `POST` is the same document handed to a different writer.
6. **Git registry**, then HTTP, then the DNS index over HTTP, then bucket.
   Verify-before-inject hook with a no-op verifier.
   *Shipped* (`Salmon.Actions.Follow.Registry` and `Registry.Git`/`.Http`/
   `.Dns`, `Follow.followVerify`, `Test.FollowRegistrySpec`), with five
   deviations from the table under "Labels are addresses into a registry".
   The git template is `<subdir>/<label>.json` at a branch
   (`git+URL[#BRANCH[:SUBDIR]]`), not `<repo>/<label>/latest.json` — one
   file per label beside the others is what a publisher edits, and a
   subdirectory per label would have made history git's *twice*. The
   registries are **not nodes in the agent's own graph**: the "inbox as a
   node" idea above would have put a fetch under `stopTending` (a pass is
   what runs a node's `up`) and so under the very starvation rule the
   fetcher exists to respect; a fetch failure reaches the same `Report`
   stream as `FetchFailed`/`Backoff` instead. The bucket backends are the
   HTTP one under a URL template (virtual-hosted S3, GCS, or path-style
   under `--follow-bucket-endpoint`) — public or presigned objects only,
   no SDK, no object generation as the stamp (the `ETag` serves), and
   **no authenticated access**, which is its own item if wanted. The DNS
   resolver is `dig +short` through `Binary` behind a `Resolver` record
   (nothing in the tree resolved DNS, and one TXT lookup did not justify a
   resolver library's footprint); the record format is settled under the
   open questions. And the hook is `followVerify :: Digest -> ByteString ->
   IO (Either Text ())` on the *raw bytes*, after the digest comparison and
   before the parser, run on a cache replay as well as on a fetch — a
   refusal is `Rejected`, a failed round, neither injected nor cached, the
   last good document staying in force as the "Signed documents" section
   asks. Three flags joined the `--follow-*` family for the backends'
   sake: `--follow-timeout`, `--follow-workdir`, `--follow-bucket-endpoint`.
7. **Signed documents.** *Shipped* (`Salmon.Actions.Follow.Signature`,
   `--follow-key FILE` repeatable, `salmon-fleet keygen --out FILE` and
   `salmon-fleet sign --key FILE`, `Test.FollowSignatureSpec`), with five
   deviations from the sketch and the work item's brief. **The envelope
   wraps the document rather than signing its bytes**: `{"salmon-signed": 1,
   "document": <the document as fetched>, "signatures": [{"key", "alg",
   "sig"}]}`, the signature over the canonical bytes of the `document`
   member — `Data.Aeson.encode` of the parsed value, whose sorted keys and
   single spelling per scalar are what let a registry re-serialise an
   envelope without breaking it; both sides parse-then-encode with the same
   function, and no canonical-JSON library is involved. **The verifier
   hands the loop the inner document**, so `Verifier` became `Digest ->
   ByteString -> IO (Either Text ByteString)` (the bytes to parse) rather
   than `Either Text ()`; `noVerifier` returns its input. **The digest is
   the envelope's, not the document's**, everywhere the fetcher keeps one
   (change detection, `Rejected`, `history`, the cache): the cache keeps the
   bytes as fetched so a replay is verified exactly as a fetch, its
   integrity check is over those bytes, and `Rejected` for an envelope that
   does not even parse has no other digest to name; the brief asked for the
   document's, and that would have meant a second digest per node for the
   sake of one report field. **The key is a JWK, not PEM**: the brief said
   "PEM public key" and also "the tree's existing key format", and those
   disagree — `Keys.jwkKey` writes JWK through `jose`, and nothing in the
   tree parses PEM, so JWK it is; `--follow-key` reads either the public
   file or the private one (taking its public half). **Ed25519 via `jose`**,
   which already sat on `crypton` in the plan; `bestJWSAlg` means an RSA or
   EC JWK signs too (`salmon-fleet keygen --alg p256|p384|p521|rsa2048|rsa3072|rsa4096`
   makes one since feature `f10537ae`, and the signer refuses a symmetric key,
   an RSA key under 2048 bits and a key-agreement key before signing), while
   `none` and the HMACs are refused before `jose`
   sees them (its `verify` of `none` against an empty signature answers
   true). Refusals say which: unsigned under a key, an envelope that does
   not parse, no signatures, every signature failing (naming the key and
   whether it was unknown, tampered, or an algorithm a public key cannot
   verify). A `--follow-key` that does not load exits 1 with the path; the
   flag without `--follow` is refused as `--label` is. Unsigned mode is the
   default and the docs say so.
