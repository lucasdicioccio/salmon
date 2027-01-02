# `run serve`: convergence and supervision

This is a companion to [`howto-ops.md`](howto-ops.md): where that doc covers
how to write one `Op`, this one covers what happens to a whole graph of them
once you run them through `run serve` instead of a one-shot `run up`. Read
`howto-ops.md` first if `Op`, `check`, `Track`, or the seed → spec → ops CLI
protocol are unfamiliar — this doc assumes all of them.

It's organized around the question a new user actually has: *what do I get
for nothing, how do I see it happening, and what do I have to write myself to
get more?*

## 1. The mental model in three sentences

`run up`/`run down` are one-shot: they walk a graph once and stop.
`run serve` is long-running: it reads seed declarations from stdin (one per
line — `up <seed args>`, `down <seed args>`, `only <seed args>`, and a
handful of operator commands), keeps a `World` of everything it's been told
to want, and **converges** that `World` after every command. Between
commands, while nothing is waiting on stdin, it also **tends** every node
it's converged — a second, independent mechanism that notices drift and
fixes it (or doesn't, depending on what the node tells it) without anybody
typing anything.

Those are the two halves of "supervision": a **convergence pass** (driven by
you, typing or piping commands) and a **tending loop** (driven by idle time).
Almost everything below is about what each one does for a node that says
nothing about itself, and what a node can say to get more out of either.

## 2. What you get for free

Take any existing salmon binary — built the ordinary way, via
`Salmon.Builtin.CommandLine.execCommandOrSeed`, with plain `Op`s that have no
`check`, no `Supervision` dynamic, no `managed` action — and point it at
`run serve` instead of `run up`. You get, with zero changes to your nodes:

- **Convergence bookkeeping across re-declarations.** Nodes unify by `Ref`
  across every seed that mentions them. Re-declaring an unchanged seed is a
  no-op (nothing pending, nothing re-run). Retiring a seed tears down exactly
  the nodes no other live seed still wants — a directory two files share
  survives until the last file using it is gone, never torn down out from
  under the other.
- **`status`/`history`/`query` introspection.** `status` lists every node
  this world still cares about, its wanted direction (up/down), and its
  convergence (`Pending`/`Stale`/`Converged`/`Errored`/`Blocked`) — plus, if
  the node has ever been tended, its own last `check` verdict and (for a
  failing node) the tail of its output, and (underneath) every path a
  currently-active seed's graph reaches it at — the exact text a
  `--select`/`--exclude` pattern matches, pasteable straight back in.
  Without this a pattern could only be *guessed*; `status` is where it comes
  from. `history` lists what was declared, when, and by whom — a typed line,
  a `load`ed file, or (§12) a fetched document. `query` annotates nodes
  `[selected]`/`[excluded]` against a `--select`/`--exclude` pattern without
  acting on anything — useful for checking a pattern before you `force`/
  `pause` with it for real.
- **Re-declaring with *different* content is noticed by the pass itself**,
  not just eventually by a background loop — as long as something about the
  declaration that changed is visible to `Salmon.Op.Dag.sameRepresentative`
  (shorthand, `help`, `notes`, most `dynamics`). A node goes `Stale` rather
  than staying silently `Converged`, and the very next convergence pass
  re-checks it. (§8 below is about making your own content-bearing nodes
  participate in this — the stock `Filesystem.filecontents` already does.)
- **`force`/`recheck`/`pause`/`resume`**, addressable by `--select`/`--exclude`
  path globs, reach any node regardless of whether it has a `check`:
  - `force` re-applies a node even if its own `check` currently calls it
    satisfied — the only way to tell a healthy-looking node "do it anyway".
  - `recheck` makes a tended node look *now* instead of waiting out its
    current delay.
  - `pause`/`resume` stop/restart tending a node without touching whatever
    effect it currently holds.
- **A managed node (one that owns a running process, see §7) is supervised
  with a sane default the moment it exists** — restarted `OnFailure`,
  `OneForOne` (demotes nobody else), kept running across every other `serve`
  command, even with a completely default `Supervision`. You don't have to
  opt in to get *some* policy; you only have to opt in to get a *different*
  one.
- **Idle cost is proportional to what a node claims.** A node with no
  `check` answers `Immaterial` ("asking would cost what applying costs") and
  is *parked* — looked at once, then left alone on its mailbox until
  something (a dependency moving, an operator's `force`/`recheck`) wakes it.
  It is not polled every minute doing nothing useful. This means an
  undecorated graph costs almost nothing to tend, but it also means it is
  not self-healing — see the gap this leaves in §4.
- **A piped script stays deterministic.** `run serve < script.txt` queues
  every line before the first pass can even finish, so there is never an
  idle moment for the tending loop to run in — what you get is exactly the
  sequence of convergence passes the script describes, nothing more. This is
  what makes `run serve` usable for CI/scripted setups, not only interactive
  sessions. Reach for `supervise off` if you want the same determinism in an
  interactive session, and `supervise on` (the default) to get it back.
- **Declaring and converging can be split apart.** By default every `up`/
  `only`/`down`/`clear` converges immediately, as if `converge` had been
  typed right after it. `autoconverge off` turns that off: declarations
  still record and are visible to `status`/`query` right away, but nothing
  is applied until you type an explicit `converge` (optionally restricted
  with `--select`/`--exclude`). Useful for stacking up several declarations
  — `up a`, `down b`, `up c` — and reviewing the combined result with
  `query`/`status` before anything actually runs. `run serve
  --no-autoconverge` starts a session already in that state, for a script
  or session that always wants to review before acting.

None of this requires writing a single `check` or `Supervision` dynamic.
What it does *not* give you for free: a node whose effect can be perturbed
from outside salmon (a config file hand-edited, a directory `rmdir`'d, a
service that crashes) is not put back unless that node has a `check` that
says so, or is a `managed` process. That's the next section.

## 3. Try it yourself, five minutes

The quickest way to see all of this without writing any code is the
fixture shipped with the repo, `salmon-ops-serve-fixture`
(`salmon-ops/fixtures/ServeFixture.hs` — read its own module haddock for the
full tour). But the same shape works on any salmon binary you already have;
substitute your own seed args for `<seed>` below.

```sh
$ my-salmon run serve
up <seed>
status
```

You should see `serve: mode: interactive`, then your nodes listed,
`up`/`Converged`. Now perturb something
underneath it from another terminal — if any of your nodes is a
`Filesystem.filecontents` or a `Filesystem.dir`, edit or delete the file/
directory by hand. Then:

```sh
status
```

If the perturbed node has a `check` (every `filecontents` does, and every
`dir` re-applies on a timer instead — see §5 and §6), it's back, without you
typing anything else in between — the tending loop already noticed and fixed
it while you were looking the other way. If it's a plain node with no
`check`, it stays broken until you `force` it:

```sh
force --select '/**'
```

Now try a re-declaration with different content (if your seed's args feed
into something content-bearing):

```sh
only <same seed, different content argument>
status
```

Watch for a line showing a node `Stale` rather than jumping straight back to
`Converged` with nothing having happened — that's the pass itself noticing
the change (§8), not the tending loop catching it later.

Finally:

```sh
pause --select '/**'
# perturb something again — it should stay broken
resume --select '/**'
# and now it's fixed again
quit
```

`help` at any point prints the full command reference; `help TOPIC` (e.g.
`help select`, `help force`) prints more about one command. Two commands
this doc does not otherwise use: `load FILE` runs a file of these lines, in
order, as if typed, and `up-directive`/`only-directive`/`down-directive FILE`
declare straight from a directive JSON file instead of seed args.

## 4. What's free vs. what needs decoration

| capability | free, zero decoration | needs |
|---|---|---|
| convergence bookkeeping, re-declare/retire semantics | ✅ | — |
| `status`/`history`/`query` | ✅ | — |
| `force`/`recheck`/`pause`/`resume` reachability | ✅ | — |
| discovering a node's `--select`/`--exclude` path | ✅ (`status`/`query` print it) | — |
| disambiguating two nodes that share one path (identical shorthand) | ✅ | a `#ref` selector (§9) |
| `Stale` on a re-declaration that changes `help`/`notes`/most `dynamics` | ✅ | — |
| `Stale` on a re-declaration that only changes content baked into `up` | ❌ | a `check`, or a content-derived `notes`/`dynamics` field (§8) |
| self-healing when an effect is perturbed from outside | ❌ | a `check` (§5) |
| a process salmon owns, restarted when it exits | ❌ (node must declare it) | `managed` (§7) |
| choosing *how* a managed node is restarted, or whether its going away bounces dependants | uses a sane default | a `Supervision` dynamic (§6) |
| a non-`managed` node re-applying itself on a timer instead of parking | ❌ | `supReapply` (§6), narrowly |
| addressing a batch/rewrite-introduced node that has no declared path | ❌ | a `#ref` selector (§9) |
| bounding how many nodes converge at once | ❌ (unbounded by default) | `--max-concurrency N` (§10) |
| two nodes never acting at the same time | ❌ | the same `exclusive` name on both (§10) |
| reports a script can parse | ❌ (text by default) | `--json` (§11) |
| fetching declarations from a registry instead of typing them | ❌ (stdin only) | `--follow DIR --label L` (§12) |
| a second operator or a tool attached to a running `serve` | ❌ (stdin only by default) | `--listen PATH` (§13) |
| reads, commands and a live event stream over HTTP, a terminal client, a web page | ❌ | `--http PATH` (§14), `--http-tcp HOST:PORT` with TLS and a token for a network |
| a status document a fleet reader can fold | ❌ | `--status-sink PATH` (§12) |

## 5. Decorating nodes: `check`

This is the single highest-leverage thing you can add to a node, and it's
covered in full in `howto-ops.md` §4 for the one-shot angle (idempotency).
Here's what each `CheckResult` means specifically to the tending loop, which
is a second, independent reader of the same function:

- **`Immaterial` (the default, for a node with no `check` at all) parks the
  node.** It is looked at once on the way up, then left alone — not polled.
  This is right for a node whose `up` is already idempotent and cheap to ask
  about (`mkdir -p`, `ip route replace`) — there is nothing cheaper to put on
  a timer than what applying costs. It is *not* right for a node whose
  effect can drift without your say-so, because nothing will ever notice.
- **`Success`/`Failure text` are what let a node be supervised at all.** A
  check that can tell the effect is gone (`Failure`) is the only thing that
  can trigger a restart under `Supervision`'s `Restart` policy, or notice a
  re-declared node's new content (§8), or fire a `RestForOne` demotion (§6).
  Without a real check, a node is brought up once and then genuinely nobody
  is watching.
- **`Unknown`** (a check that ran and genuinely couldn't tell — e.g. a
  systemd unit mid-restart) never triggers anything under the tending loop;
  treating "I couldn't look" as evidence of anything would spin a node at
  its delay floor forever. It's different from `Immaterial`: `Unknown` means
  a check exists and sometimes can't say; `Immaterial` means there's no
  check worth having.
- **`Completed`** means the effect ran to completion and stopped on
  purpose — a job, not a service. Converged, not running. Only a `Restart =
  Always` policy (§6) re-applies on this.
- **`Skipped`** is not something your `check` should ever return itself —
  it's what `Query.forceSkip`/a `run up --plan` exclusion rewrites a check
  into, a statement that someone decided this node is satisfied, not a
  statement about the effect.

Worked template, following `Filesystem.checkFileContents`'s shape (compare
what's there against what you'd write, cheaply and without quoting secrets
into the failure text):

```haskell
myCheck :: MyConfig -> IO CheckResult
myCheck cfg = do
    there <- probeTheEffect cfg
    pure $ case there of
        Nothing -> Failure "missing: <identifying text, no secrets>"
        Just actual
            | actual == expected cfg -> Success
            | otherwise -> Failure "drifted: <identifying text>"
```

## 6. Decorating nodes: `Supervision`

`Salmon.Op.Supervision.Supervision` is a handful of optional fields, carried
on a node's `dynamics` (the same channel `Package` uses — see
`howto-ops.md` §7 on `dynamics` if this is unfamiliar):

```haskell
import Salmon.Op.Supervision (defaultSupervision, supervised, Strategy (..), Restart (..), seconds)

op "my-node" nodeps $ \actions -> actions
    { dynamics = [supervised defaultSupervision
        { supRestart = OnFailure       -- Always | OnFailure | Never (default OnFailure)
        , supStrategy = OneForOne      -- OneForOne | RestForOne      (default OneForOne)
        , supReapply = False           -- re-run `up` on a timer instead of parking (default False)
        , supWatchdog = Nothing        -- Maybe Micros: report if silent this long (default Nothing)
        , supStableAfter = seconds 10  -- how long up resets the failure tally (default 10s)
        , supDemoteEvery = seconds 10  -- RestForOne rate limit, see below     (default 10s)
        , supGiveUpAfter = Nothing     -- Maybe Int: stop retrying after N consecutive failures
        }]
    , ...
    }
```

Prefer amending `defaultSupervision` field-by-field, as above, rather than
writing out the constructor positionally — the record has grown several
times already.

A node that says nothing here behaves exactly as if none of this existed —
every field's default is chosen so an undecorated graph is unaffected.
What each buys you, beyond the default:

- **`supRestart = Never`** — for a node whose `up` is destructive to repeat,
  or whose failure means something worse happened upstream that an operator
  should look at rather than salmon silently retrying.
- **`supRestart = Always`** — the "restart a service that exits cleanly on
  reload" case. Don't set this on a job that's meant to run once.
- **`supStrategy = RestForOne`** — *this node's going away should bounce
  whatever depends on it.* The case this exists for is a config file: a
  service reading it should be re-verified (not necessarily restarted — see
  below) whenever the file changes underneath it. Authored on the node that
  goes away, not on its dependants, because only the config file's author
  knows its content is load-bearing.
  - **The safety condition**: this reframes a `RestForOne` bounce as "go
    re-verify yourself," which is cheap *only if the dependant's `up`/
    `check` are genuinely idempotent* — the same baseline convention every
    node in this tree is already supposed to follow. A dependant whose
    reapplication is genuinely expensive (a slow warmup, an unsafe-to-repeat
    migration) has no way today to resist a `RestForOne` demotion sent from
    upstream — don't put `RestForOne` on a node whose dependants might not
    be able to afford being asked to re-verify on every change.
  - **What the dependant's `check` must notice**: outdated content, not only a
    missing effect. A one-shot dependant (one whose `up` returns, a systemd
    unit for example) is sent back, waits for the dependency to be up again,
    and is then asked its own `check`. If that says the effect is in place
    (`Success`, `Completed`), the node is **not** applied again; on `Failure`,
    `Unknown`, or with no `check` at all, it is. So a check that only asks "is
    it running?" leaves the service on the old config, and nothing fails: the
    node is reported sent back, then skipped. Have the check compare what the
    service started from with what is there now.
    `Systemd.systemdServiceReading` does that for the files you name (changed
    after the unit started?), and `Systemd.restartServiceWatching` for a unit
    salmon did not write; plain `systemdService` only notices a changed
    *unit* file. A process salmon itself is holding (§7) is the exception: it
    is stopped and started again whatever its `check` says.
  - `supDemoteEvery` is the rate limit: a node is demoted by a dependency at
    most once per this interval, so a flapping dependency can't rebuild the
    whole cone behind it on every flap. An isolated departure is always
    honoured whenever it comes, however soon.
- **`supGiveUpAfter = Just n`**: stop restarting after `n` *consecutive*
  failures (a service that crashes once a week never latches off, because
  `supStableAfter` forgets the streak once it's run that long between
  crashes). A node that's given up says so in `status`. Three commands
  restart it, each with a fresh count: `force`; `recheck`, which asks its check
  first and restarts it only if the effect is missing; and a
  `converge --select` whose selection names it. Nothing else touches it until
  you do. That holds across commands: `status`, `history`, a bare `converge`
  (no `--select`), or an `up`/`only`/`down`/`clear` that leaves the node wanted
  up as it was, neither restart it nor reset its count (a convergence pass
  reports a parked one-shot node failed, with how to retry, and leaves its
  dependants blocked). A changed declaration of the node is new work and starts
  with a clean count, as does a node taken down and wanted up again. The same
  goes for a `managed` node whose process exited and whose `supRestart` said to
  leave it (`Never`): `force`, a `recheck` that finds the effect missing, or a
  `converge --select` naming it starts it again. None of this survives a
  restart of `serve` itself.
- **`supWatchdog = Just (seconds n)`**: report a node as possibly-wedged if
  it's gone this long without doing anything observable. Reports only —
  nothing kills a wedged `up`, since not every node has a bracket to kill it
  through.
- **`supReapply = True`**: for a node with no `check` at all (answers
  `Immaterial`), re-run `up` on the tending loop's delay ladder instead of
  parking. This is narrow — sound only for an `up` that is genuinely cheap
  *and* idempotent (`Filesystem.dir` is the one builtin that sets it:
  `createDirectoryIfMissing` costs about what asking first would). Don't
  reach for this as a substitute for writing a real `check` on anything
  whose `up` is a build, a clone, or otherwise not free to repeat.

## 7. Decorating nodes: owning a process (`managed`)

A node whose effect *is* a running process — not "create a file," but "keep
this running" — fills in `managed` instead of relying on `up` alone.
`Salmon.Builtin.Nodes.Daemon.daemon` is the builtin for this:

```haskell
import qualified Salmon.Builtin.Nodes.Daemon as Daemon
import System.Process (proc)

myService :: Op
myService = Daemon.daemon reporter $
    Daemon.defaultDaemon "my-service" (proc "/usr/bin/my-service" ["--config", path])
```

Three things that follow from `managed` existing at all, distinct from
everything above:

- **A one-shot `run up` cannot bring this node up at all** — its `up`
  deliberately throws (`NeedsSupervisor`) rather than silently no-op'ing.
  Only `run serve` can hold a running action.
- **`run serve` treats it specially.** It's invisible to the convergence
  pass in both directions (there's nothing for a one-shot up/down to do with
  it); instead its machine races the action itself, reads its `ExitCode`
  against `supRestart`, and is kept running across every other `serve`
  command rather than stood down and restarted on every `status`.
- **Decorate it with `Supervision` exactly as any other node** (§6) — the
  defaults already give you `OnFailure` restart and `OneForOne` (no
  bouncing of dependants). `RestForOne` on the *config file this process
  reads*, not on the process itself, is the combination the fixture's own
  `--daemon` walkthrough demonstrates end to end (`ServeFixture.hs`'s module
  haddock).

## 8. Making your own content-bearing nodes `Stale`-aware

§2 mentioned that a re-declaration with different content is noticed by the
pass, *if* something about it is visible to `Dag.sameRepresentative`
(shorthand/`help`/`notes`/most `dynamics` — deliberately not `up`/`check`,
which are functions and not comparable). `Filesystem.filecontents` already
does this for you: its `EncodeFileContents` instances carry a pure
`contentFingerprint`, and `filecontents` puts it into `notes` when one is
available. If you're writing your own content-bearing node — a hand-rolled
one, or a new `EncodeFileContents` instance — the same trick is available to
you:

```haskell
myConfigNode :: MyConfig -> Op
myConfigNode cfg =
    op "my-config" (deps [enclosingDir]) $ \actions -> actions
        { help = "writes " <> path
        , notes = ["content-hash: " <> hashOf cfg]   -- <-- this line is the whole trick
        , ref = mkRef "my-config" path
        , check = myCheck cfg                         -- still worth having regardless, per §5
        , up = writeTheFile path cfg
        , down = removeFile path
        }
  where
    hashOf = Text.take 12 . Text.decodeUtf8 . Base64.URL.encode . SHA256.hash . encode
```

Without this, a re-declaration that only changes `cfg` is indistinguishable
from one that changes nothing at all — the node stays `Converged`, and
you're relying entirely on `check` (if you wrote one) running on its own
timer to notice, which won't happen at all under a piped script (§2's last
bullet) and may take a while even interactively.

## 9. Addressing nodes precisely: `--select`/`--exclude`

Every command that takes `--select PATTERN`/`--exclude PATTERN` (`status`,
`history`, `query`, `converge`, `force`/`recheck`/`pause`/`resume`) resolves
it as a `/`-separated glob against each node's *declared tree position* —
`*` matches exactly one segment, `**` matches any depth including zero.
Patterns may repeat (union within each of `--select`/`--exclude`); omitting
`--select` entirely means everything. A few examples:

```
--select '/root/web/**'      everything under the web subtree
--select '/**' --exclude '/root/db/**'   everything except the db subtree
```

A path is built from op *kinds* (`shorthand`, e.g. `directory`,
`file-contents`), not from any identifying value a recipe passed in — two
nodes at the same tree position with the same shorthand (say, two files a
recipe declares in a loop) get the exact same path, and a path pattern
necessarily selects both together. `status`'s path line is where you'd
notice this: two nodes printing the identical path is the tell. When that
happens, address one of them directly instead with a `#`-prefixed pattern,
matching by `Ref` rather than by path — the same (short or full) hash text
`status`/`run tree`/`run dag`/`query show` already print next to it:

```
--select '#AbCd1234'    matches by a Ref fragment (short or full)
```

If your binary registers a `Rewrite` (e.g. `Debian.Package.batchPackages`,
which collapses every declared `deb` node into one `apt-get` batch — see
`howto-ops.md`/`CLAUDE.md`'s `Op/Rewrite.hs` section if this is new to you),
the rewrite-introduced node (the batch itself) was never declared and so has
no tree position — and no `status` line — of its own either; a `#`-match
against it expands to every declared node it stands in for, but only for
`run up`/`run down`/`query show`/`query plan`, which see the *computed*,
post-rewrite graph. `serve`'s own `status`/`query`/`converge --select` (this
section, otherwise) resolve against the *declared* graph and so cannot name
a batch this way at all — restrict by the declared nodes that feed it
instead.

## 10. Bounding concurrency

`run serve --max-concurrency N` caps how many nodes are inside their own
`check`/`up`/`down` at once, across one convergence pass. Useful on a
machine where unbounded *width* itself is the problem (CPU/IO contention, an
outbound connection limit) rather than two specific nodes fighting over one
resource — that is not this flag's job. Omit it for the old, unbounded
behavior (the default).

Two nodes that fight over one thing (a lock, a build directory) each declare
its name, `dynamics = [exclusive ["dpkg"]]` (`Salmon.Op.Exclusive`). They never
act at the same time then, in a pass or while tended; nodes that share no name
are not held up. One that waits says so once: `waiting for dpkg (debs has it)`.
Where one has to go before the other, that is an edge (a dependency), and
hundreds of like nodes are better made one (§9).

### Other options at the start

- `--up-directive FILE` (repeatable) declares the directive in `FILE` before
  any input is read; with `--once` that pass is the only one.
- `--linger SECONDS`, with `--once`, keeps the sockets answering reads that long
  after the pass.
- `--no-supervise` starts with `supervise off`.
- `--maintenance-window [DAY:]HH:MM-HH:MM[@UTC|@+HH:MM]` (repeatable) holds the
  nodes marked disruptive outside the window; `--override-window` runs them
  anyway. `run up` takes both too.

## 11. Machine-readable reports: `--json`

Everything above prints text: `serve:`-prefixed lines for the loop itself,
`Show`n `UpDown.Report`s for what each node did. `run serve --json` (and
`run up --json`/`run down --json`, the same flag) replaces all of that with
**one JSON object per line on stdout**, flushed as each report happens, so
`my-salmon run up --json | jq` streams and a script can watch a `serve` for
`converge-stop` without parsing prose. The text output is unchanged when the
flag is absent.

Every object has a `kind` (the report's constructor, kebab-cased:
`declared`, `converge-start`, `done`, `failed`, `wedged`, ...), a `stream`
(`serve` for the loop's own reports, `updown` for what a node did, `follow`
for the fetcher's under `--follow` (§12); the tending loop's reports arrive
nested inside `serve`'s `tended`), a `ref`
whenever the report is about one node (`{"short": ..., "full": ...}`, the
same short tag `status`/`query show` print after `#`, so it pastes back in as
a selector), and the node's `shorthand`/`help`/`notes` under `node`. Report
text is public: `notes`, failure messages and a `status`'s output ring go
out verbatim, so keep secrets out of them (see the `filecontents` failure
text for the convention). `Salmon.Reporter.Tagged` is the encoding, and
`Test/ReportJsonSpec.hs` holds a golden object per constructor. Sequence
numbers exist only on `--http`'s `/events` (§14), where the same objects go
out with a `seq` added.

`run serve --json-log FILE` keeps the text on the terminal and also appends the
same JSON objects to `FILE`.

Two things the flag does not cover. A node's *own* subprocess output — the
`Binary.Report`s a node's builder was handed a `reportPrint` for — is not one
of the four streams and still prints as text, so a binary whose nodes were
built with `reportPrint` (all of `salmon-apps` today) interleaves those lines
with the JSON ones; a consumer should skip lines that are not JSON. And
`run tree`/`run dag`/`query` are renderings of their own, not reports, and
are untouched.

## 12. Pull mode: `--follow`

`run serve --follow REGISTRY --label L [--label L]... [--follow-base S] ...`
makes the loop fetch its own declarations instead of only waiting to be
typed at. A *registry* is anything that answers "the latest document for
this label"; the simplest is a directory with one JSON document per label at
`DIR/<label>.json` (the others are below), each the **desired set** of seeds
for that label — not a log of commands:

```json
{
  "salmon": 1,
  "id": "web-api@2026-09-23T10:41:07Z",
  "seeds": [
    { "seed": ["--dir", "/tmp/play", "--name", "web", "--file", "index.html"] },
    { "directive": { "...": "a directive JSON, as `up-directive` takes" } }
  ]
}
```

`salmon` is the format version (only `1`), `id` is whatever the publisher
calls this revision, and anything else at the top level is ignored. A host
following several labels wants the union of their documents.

What happens on a change: the fetcher diffs the document against the one it
last applied *for that label* and injects one batch — `up` for each seed
newly present, `down` for each seed no longer present and not carried by any
other followed label either — which the loop runs with `autoconverge` held
off, restores, and converges once. Seeds you typed interactively are never in
that diff (unless you typed the exact seed a document then drops: the ledger
identifies a seed by its directive, not by who declared it).

What happens when nothing changed: **nothing**. The registry's mtime and size
say whether to read the file at all, the sha256 of the bytes says whether
anything changed, and an unchanged round is invisible to the loop. That rule
is load-bearing: every line reaching the loop stands the tending machines
down (§1), so a fetcher that injected on every poll would keep the supervisor
from ever reaching a steady state. Poll as often as you like.

`history` tells the fetcher's declarations from yours:

```
serve: seeds:
  #0 up       [active] --dir /tmp/play --name web --file index.html [fetched /srv/reg label=web-api id=web-api@2026-09-23T10:41:07Z sha256=32ea59311d97]
  #1 up       [active] --dir /tmp/play --name api --file openapi.json [fetched /srv/reg label=web-api id=web-api@2026-09-23T10:41:07Z sha256=32ea59311d97]
  #2 up       [active] --dir /tmp/play --name scratch --file notes
```

(`#2` was typed; a line run from `load <file>` says `[loaded <file>]`.)

The first fetch runs before standard input is read, so the first convergence
is deterministic — what the registry said at startup — and later changes
arrive live, handled like any typed command. A document that fails to parse,
a seed the binary cannot parse, or a seed whose `config` step throws, is
reported and skipped; the loop keeps serving and the last good document stays
in force.

### When rounds run, and when a change is applied

Two schedules, pointing in opposite directions, both on the `--follow-*`
flags (seconds unless said otherwise):

| flag | default | what it is |
|---|---|---|
| `--follow-base` | 30 | seconds between rounds while they succeed (`--follow-interval` is the older name for the same thing) |
| `--follow-factor` | 2 | how much slower each consecutive *failed* round makes the next one |
| `--follow-cap` | 600 | the longest a failing registry is left alone |
| `--follow-jitter` | 0.2 | every delay is scaled by a draw from `[1-j, 1+j]`, so a fleet does not poll in step |
| `--follow-debounce` | 5 | how long the registry must be quiet after a change before the change is applied; `0` applies at the round that saw it |
| `--follow-max-wait` | 60 | the longest a change waits while the registry keeps changing |
| `--follow-cache` | none | a directory to keep each label's last applied document in, replayed at startup if the registry cannot be reached (below) |
| `--follow-refuse-older` | off | refuse a document whose `published` is older than the one already applied for its label (below) |
| `--follow-switch` | none | a directory for the binaries documents name: with it, a signed document may replace this very binary (below) |
| `--follow-timeout` | 30 | the longest an HTTP server may take to begin its answer (the `http(s)://`, `dns:` and bucket registries); the whole answer has two minutes, whatever this says, and 16 MiB |
| `--follow-workdir` | see below | where a `git+` registry is checked out |
| `--follow-bucket-endpoint` | none | an S3-compatible endpoint for an `s3://` registry, path-style |

**Toward the registry**: a round that succeeds — changed or not — schedules
the next one one base away; a round that fails (the registry threw, or the
bytes do not parse; a label with no document is *not* a failure, the
registry answered) climbs a ladder, `min(cap, base · factor^(n-1))` after
`n` failures in a row, and the first success steps off it. `follow: 3 failed
round(s) in a row; next in 120s` is what that looks like.

**Toward the loop**: a changed document is not applied at once. It is set
aside (`follow: web id=web@2 ...: changed, waiting for the registry to go
quiet`) and applied once no round has seen a further change for `debounce`,
or `max_wait` after the first pending one, whichever comes first — and what
is applied is the diff from the document the loop *last heard about* to the
*latest* one, so a publisher writing three times in a row is one batch and
one pass, and a half-published state is never applied. Several labels
changing inside one window are one batch too. The startup round is the
exception and applies at once: nothing to coalesce yet.

**`fetch`** cuts both short: a round now, the ladder forgotten, and whatever
is pending afterwards applied without waiting out the window — for the
operator who just published and does not want to wait. Without `--follow`
it only says nothing is being followed.

`salmon-init-locally bootstrap --follow REGISTRY ...` installs such a loop as a
systemd service, here or on another machine over ssh: see
[its guide](salmon-apps.md#salmon-init-locally).

### Across a restart: `--follow-cache`

The world is in memory. Without more, a host restarted while its registry is
unreachable comes up empty, tears nothing down, and looks converged — worse
than no puller at all. `--follow-cache DIR` closes that: after every batch
the fetcher writes each label's just-applied document to
`DIR/<label>.applied.json` (bytes, sha256 and id; written to a temp file and
renamed, so a crash mid-write leaves the previous entry), and at startup a
label whose fetch *fails* — the registry directory is missing, or the file
does not parse — is replayed from there:

```
follow: fetching web failed: user error (registry directory does not exist: /srv/reg)
follow: web: registry unreachable; replaying the cached document id=web@1 sha256=8a8e1c180390
follow: web id=web@1 sha256=8a8e1c180390: 1 seed(s) up, 0 down
serve: epoch #0 up (4 nodes, 1 active seed(s))
```

A replayed document is treated exactly as a fetched one from then on — same
diff, same batch, same `[fetched ...]` in `history` — and its digest is what
the registry's answer is later compared against, so a registry that comes
back with the same bytes injects **nothing** (the starvation rule holds
across restarts) and one that comes back with a different document is
diffed against the replayed one, not applied from scratch. A label the
registry answers "no document" for is *not* replayed: the registry answered.
A cache entry that cannot be read is reported once and ignored, one that
cannot be written is reported and the batch goes in regardless; the cache
never takes the loop down. Without the flag nothing is cached, and a restart
against an unreachable registry declares nothing, as before.

### Across a restart: `--journal`

`--journal FILE` keeps what is declared, however it was: typed, sent over a
socket or HTTP, or fetched. It is off without the option.

```
$ my-salmon run serve --journal /var/lib/my-salmon/journal
serve: journal: 2 declaration(s) from before
```

- **Only declarations are kept.** How far each node is, is found out again by the
  first pass, from its `check`. `supervise`, `autoconverge` and `pause` are not
  remembered either: a restarted loop has them as its flags say.
- **It is written before anything acts on it.** A `down`, `only` or `clear` that
  was cut short, or whose teardown failed, is taken up again by the next start.
- **With `--follow`**, what a label's documents declared before the restart and
  its first document after it does not have is taken down, unless another label
  or somebody typing asked for it too. Nothing converges before that first round
  is over. If the registry is away, nothing is retired, and the journal is used
  rather than the cached document. If a seed of the document cannot be declared,
  nothing is retired until a document that can. A label you no longer follow
  keeps its declarations, and the start says so.
- **`--up-directive`** is declared at each start as before. One that you take off
  the command line stays declared: `history` has its words, `clear` or `only`
  retires it.
- **`status`** has a line for it (also in `GET /status`, not in the status sink).
  If the file could not be written the loop goes on and says `NOT RECORDED`, and
  the next change writes everything that is missing.
- **It does not start** when the file is damaged, is another program's, has a
  directive this binary cannot read, can be read by others, or is open in
  another process. Nothing is touched then. The message has the line and the
  reason, and quotes nothing of the file. Repair it, or move it away and declare
  again. A last line that was cut short by a crash is dropped, and said. If you
  renamed the program, change the name in the file's first line.
- **The file** is `0600` and may hold what your seeds hold. Its directory must
  exist. Beside it is `FILE.lock`, and `FILE.tmp` for a moment while it is rewritten,
  which keeps it at about twice what is declared.
- With `--once`, what is declared from before converges in the one pass: if there
  is any, standard input is not read.
- It does not go with `--follow-switch`.

### A document that brings its own binary: `--follow-switch`

A document can only say what its follower's binary knows. With `--follow-switch
DIR` it can also name the binary that applies it, and the follower replaces
itself with it:

```sh
salmon-fleet sign --key fleet.jwk --label web \
  --binary ./my-salmon --binary-url 'https://bin.example/{sha256}/{platform}' < web.json > signed/web.json
```

`--binary` can be repeated, one file per platform; `{platform}` (`linux-x86_64`)
and `{sha256}` are filled in, and the files have to be put there by you, before
the document is published. The follower then downloads it, checks its size and
sha256 (which the signature covers), asks it whether it can apply the document,
and becomes it: the same process, so systemd sees nothing, and services are not
restarted.

- It needs `--follow-key` and `--follow-cache`, and is refused with
  `--follow-accept-unlabelled` and `--once`. DIR has to belong to the follower
  alone; it is made if missing. Two followers cannot share one.
- **When it does not work** (away, other bytes, another machine's, does not
  start, does not know a seed) the running binary stays, the document that asked
  for it is not applied, and `status` says why:

  ```
  serve: binary: 5f0c1e9d7a21 (the one installed here) was kept, not replaced by 9b7d3c55e0f2 for web (id=web@43):
  serve: https://bin.example/... answered 404
  ```

  A fetch is tried again with the follower's backoff. A binary that is at fault
  is tried again only when a newer document names it.
- **When it dies later**, before its first pass is over, it is started three
  times in all; then the previous one is back and says so. The previous one
  stays in DIR.
- `--follow-switch` also refuses documents older than the last one applied, once
  one has named a binary. Add `--follow-refuse-older` to have that from the first
  document on.
- `kill -HUP` of the follower is then a `fetch`.
- **Take away first, switch second**: what the old document declared and the new
  one does not is left on the machine by a switch, as by a restart without
  `--journal` (which `--follow-switch` is refused with).

`salmon-init-locally bootstrap --follow ... --follow-switch` installs a service
that does this, so the binary sent first can be a small one.

### Which mode is this?

`status` now starts with which guarantees apply to the world:

```
serve: mode: replay
serve: nodes:
  ...
```

- `interactive` — nothing is followed; every declaration was typed, loaded
  or sent by a client.
- `following` — a fetcher is running and the world is what the registry
  last said.
- `replay` — the registry could not be reached at startup and at least one
  label's world is its cached document: the last thing this host knew, not
  necessarily what the registry says now.

`replay` turns into `following` at the first round in which every label
answers, changed or not. It is only ever *entered* at startup: after a
successful round the world already is the registry's last word, a round
failing later changes nothing about it (the last good document stays in
force), and `follow: N failed round(s) in a row` is what says the registry
is gone. Under `--json` the status object carries `"mode"`; the HTTP
surface's `/status` is the same object, and `/dag`'s envelope carries the
same field.

### Refusing to move backwards: `--follow-refuse-older`

A document may carry a `published` timestamp (RFC 3339) at its top level.
Nothing reads it unless `--follow-refuse-older` is given, under which a
fetched document published *before* the one already applied (or pending)
for its label is reported and left alone:

```
follow: web id=web@0: published before the document already applied; refused (--follow-refuse-older)
```

That is what a registry serving from a lagging replica would otherwise do to
a host. Off by default; a document without `published`, on either side, is
never refused. A `published` that does not parse is a malformed document,
not an ignored annotation.

### The registries: what `--follow` can name

The backend is chosen by the shape of the address, and each one owns the
rule that turns a label into an address and the cheap "has it moved?" test
that keeps an unchanged round from reading anything:

| `--follow` | the document for `<label>` | unchanged when | notes |
|---|---|---|---|
| `/srv/reg` | `/srv/reg/<label>.json` | mtime and size match | the directory missing is a failed round, not "no document" |
| `git+URL[#BRANCH[:SUBDIR]]` | `SUBDIR/<label>.json` at `origin/BRANCH` (the remote's default branch without `BRANCH`) | the branch points at the same commit | cloned once into `--follow-workdir` (default `checkout` under `--follow-cache`, else a temp directory named by the repository), then `git fetch` + `git reset --hard` every round; the subdirectory comes *after* the branch because URLs have colons of their own (`git+ssh://h:22/r#main:hosts`, `git+https://h/r#:hosts`); credential prompts are off, so a private repository fails rather than hangs |
| `http://…` / `https://…` | `<base>/<label>.json`, or the URL with `{label}` replaced (`https://h/seed/latest/{label}`) | `304` to `If-None-Match` (`ETag`) or `If-Modified-Since` (`Last-Modified`) | `404` is "no document"; `5xx`, `403`, a refused connection, `--follow-timeout` running out, a body not whole after two minutes or over 16 MiB is a failed round |
| `dns:ZONE` | a `TXT` record at `<label>.ZONE` reading `v=salmon1 url=<https url> sha256=<hex>`, then that URL | the record's `sha256` is the one last seen — one lookup, no HTTP at all | a body that does not hash to what the record announces is refused with that reason (a failed round, never applied); no record is "no document"; the lookup is `dig +short`, so `dig` must be installed |
| `s3://BUCKET/PREFIX` / `gs://BUCKET/PREFIX` | `https://BUCKET.s3.amazonaws.com/PREFIX/<label>.json`, `https://storage.googleapis.com/BUCKET/PREFIX/<label>.json`, or `ENDPOINT/BUCKET/PREFIX/<label>.json` under `--follow-bucket-endpoint` | as HTTP | the HTTP backend under a template: **public or presigned objects only** — no SDK, no credentials, and a private bucket's `403` is a failed round that says so |

Three things hold for every backend. The stamp above decides whether to
*read*, the sha256 of the bytes decides whether anything *changed*, and only
a changed document reaches the loop — so a `git commit --allow-empty`, a
re-uploaded identical object or a rewritten identical file injects nothing.
`history` names the registry as you gave it (`[fetched
git+https://h/r#main:hosts label=web ...]`). And a fetch that throws leaves
the last good document in force and climbs the ladder, whatever threw.

The DNS shape is the cheap one for a fleet: a host's round is one UDP
lookup answered from the resolver's cache until the record's TTL runs out,
and the controller *publishes* by writing a record — which salmon can
already do as a node (`SreBox.MicroDNS`, `SreBox.DNSRegistration`). Publish
the document first and the record second, since a record announcing a
digest the store does not yet serve is refused until it does.

### Before anything is applied: the verifier

Every document — from any registry, and a cached one on replay, since a
cache file is as writable as a registry file — goes through
`Follow.followVerify` on its raw bytes *before* it is parsed. A refusal is
reported and is a failed round:

```
follow: refusing the document for web (sha256=1f0d2c9a7b3e):
unsigned document: a signing key is configured (--follow-key) and this document carries no signed envelope
```

The bytes are neither injected nor cached; the last good document stays in
force. **Without `--follow-key` the verifier accepts everything**
(`Follow.noVerifier`): unsigned mode is the default, and a document is taken
as the registry serves it.

### Signed documents: `--follow-key`

With `--follow-key FILE` (repeatable) the host requires every document —
fetched from any registry, and a cached one on replay — to be a *signed
envelope* carrying a signature by one of those keys; any one suffices. The
round trip needs no tool but `salmon-fleet`:

```
$ salmon-fleet keygen --out fleet.key
salmon-fleet: wrote fleet.key (private, 0600) and fleet.key.pub (public); key id 51d3c2152fb2…
$ cat fleet.key.pub
{"crv":"Ed25519","kty":"OKP","x":"Esc7UxOvyQCXne0_TqOseUq2e5CHmdFhjsr4wglADHk"}
$ salmon-fleet sign --key fleet.key < web.json > /srv/reg/web.json
$ cat /srv/reg/web.json
{"document":{"id":"web@1","salmon":1,"seeds":[{"seed":["--dir","/tmp/play","--name","web","--file","index.html"]}]},
 "salmon-signed":1,
 "signatures":[{"alg":"EdDSA","key":"51d3c2152fb2…","sig":"+rS1PN29nf1o…"}]}
$ my-salmon run serve --follow /srv/reg --label web --follow-key fleet.key.pub
follow: /srv/reg for web every 30s (...)
follow: web id=web@1 sha256=b2014a4513e7: 1 seed(s) up, 0 down
```

The document rides inside the envelope as you wrote it (annotations and
all); the signature is over its *canonical* bytes — aeson's own encoding of
the parsed value, keys sorted — so a registry or a proxy that re-serialises
the envelope (other key order, other whitespace) leaves the signature valid,
and only a change of content breaks it. What the loop parses is the document
inside; the `sha256` in reports, `history` and the cache is that of the bytes
as fetched, the envelope's. Keys are JWK files (the format `Keys.jwkKey`
already writes), Ed25519 by default (`salmon-fleet keygen --alg` also makes
ECDSA P-256/384/521 and RSA 2048/3072/4096 keys, which hosts verify the same
way), and a key's id is its RFC 7638 thumbprint.

Hand-edit the file inside its envelope, and the host says why:

```
follow: refusing the document for web (sha256=6fd186d7f55f):
no signature verifies against any of the 1 configured key(s): signature by 51d3c2152fb2 does not verify: the document was altered after signing, or signed by another key
```

Serve a plain document to a host started with a key:

```
follow: refusing the document for web (sha256=4ed68ba04fd8):
unsigned document: a signing key is configured (--follow-key) and this document carries no signed envelope
```

An envelope that does not parse, one with no signatures, or one signed by a
key the host does not hold are refused the same way, each naming its cause;
and a `--follow-key` file that does not load is an exit 1 with the path
before any loop starts — a host that then refused everything, or accepted
everything, would be worse than none. To rotate a key, run hosts with both
the old and the new `--follow-key` while documents are re-signed, then drop
the old one; nothing more than that exists (no revocation, no key in the
document).

Not there yet (`specs/pull-mode.md`): a bucket-object sink, and authenticated
bucket access or an authenticated `POST`.

### Status flows back: `--status-sink`

A host in pull mode converges with nobody watching. `--status-sink PATH`
makes it write down what came of it — a JSON document, to a temp file
renamed over `PATH` so a reader never sees half of one — or, when the
address is an `http://` or `https://` URL, `POST`ed there as
`application/json` (any non-2xx answer, a refused connection or a 10s
timeout is a failed write; no credentials beyond what the URL carries) —
after every
convergence pass, after every follow injection, and every
`--status-sink-interval` seconds (default 10) otherwise:

```json
{
  "salmon-status": 1,
  "host": "web-3",
  "written": "2026-09-24T10:41:07.12Z",
  "mode": "following",
  "labels": [{"label": "web", "id": "web@42", "sha256": "…", "applied": "2026-09-24T10:40:58.51Z"}],
  "status": { "kind": "status", "mode": "following", "nodes": [ ... ] },
  "last": {
    "converge": { "stream": "serve", "kind": "converge-stop", "ok": true, "remaining": 0 },
    "follow":   { "stream": "follow", "kind": "injected", "label": "web", "document": "web@42", ... }
  }
}
```

`host` is the machine's node name (`uname -n`) unless `--status-sink-host
NAME` says otherwise. Give one when two loops on one machine each write a
document (the fold shows two rows naming one host otherwise, and does not
pick), or when the node name means nothing to whoever reads the directory
(a container's generated hostname).

`status` is the very object `status --json` prints (and `/status` answers);
`labels` is the document each followed label last applied; `last` holds
the most recent converge-stop and the most recent follow report, as
`--json` prints them. The fetcher's own reports (`injected`, `backoff`,
`replayed`, ...) are a `--json` stream in their own right now — `"stream":
"follow"` — which is what lets the sink carry them.

A label whose newest document was not taken adds `"refused": [{"label": "web", "sha256": "…", "why": "no signature verifies …",
"refused": "…"}]`, until the registry has one that is taken, or the one in force again. `last.follow` does not do for this: the round that
refuses a document ends with a `backoff`. `salmon-fleet status` shows `refused`, and the reasons on standard error.

The sink never touches the loop: it is a reporter watching the loop's
stream for its triggers and a reader of the world through the same accessor
`/status` uses, so a write stands no tending machine down. A path or URL that
cannot be written is reported once (`serve: status sink PATH could not be
written:`), and again only after a write has succeeded in between; the loop
keeps serving. A host gone quiet therefore shows as a document whose
`written` is old — not as one that says all is well.

Fleet status is a fold over a directory of these, computed by whoever reads
it. `salmon-fleet status DIR` is that reader, one line per host:

```
$ salmon-fleet status /srv/status
host      mode       labels                      converged  errored  age   flags
web-1     following  web=web@42@32ea59311d97     4/4        0        3s
web-2     following  web=web@42@32ea59311d97     3/4        1        5s
db-1      replay     db=db@7@d00ef24caea4        3/3        0        94s   stale
```

`--label L` keeps only hosts whose applied documents include `L`,
`--stale SECONDS` (default 60) sets when a host is flagged, `--json` emits
the rows as one array. It only reads; a stale host is a visible fact, not a
decision, and nothing here decides a host is dead. Two documents naming one
host (two loops on one machine, as in the tests) are two rows.


## 13. A second way in: `--listen`

`run serve --listen PATH` binds a unix socket at `PATH` and accepts the
*same line protocol* on it — `up`, `status`, `force --select ...`, `quit`,
every command §3 typed on stdin — from any number of clients at once, while
stdin keeps working alongside. Milestone 2 of `specs/generic-server.md`;
`Salmon.Actions.Serve.Socket` is the implementation.

```sh
my-salmon run serve --listen /run/my-salmon.sock < /dev/null &
printf 'status\n' | socat - UNIX-CONNECT:/run/my-salmon.sock
ssh -L /tmp/remote.sock:/run/my-salmon.sock host   # then the same, locally
```

Four things to know:

- **Each client reads exactly the reports for its own lines**, as JSON
  lines in the §11 encoding, whatever the loop's own stdout is set to
  (text by default, JSON under `--json`; it sees everything either way).
  What another client typed, and what the tending loop says between
  commands, never reaches a client — the loop stamps every report with who
  typed the command it belongs to, and the socket only echoes the ones
  stamped for it. There is no per-client text mode.
- **A client hanging up is not `quit`.** It is reported on the loop's stdout
  (`serve: PATH#N hung up`) once every line that client typed has been
  handled, and the connection is closed then — so `printf 'status\n' |
  socat ...` gets its answer even though it half-closes immediately. `quit`
  from a client ends the loop exactly as it does from stdin.
- **Under `--listen`, stdin's end of input does not end the loop either.**
  With a socket to talk to, the process is expected to outlive whatever
  started it (`< /dev/null &`, a unit file), so stdin is one more source
  whose hang-up is reported and read past; only `quit` — typed anywhere —
  or a signal ends it. The same holds under `--http`/`--http-tcp` (§14).
  Without any of them, stdin closing ends the loop as it always has.
- **The socket is owner-only (mode 0600) and the path is checked before it
  is taken.** A stale socket file (its `serve` died without removing it) is
  replaced; one something still answers on is refused (`AlreadyListening`),
  as is a path holding something that is not a socket. Permissions are the
  whole access story: there is no authentication, and no TCP — see the
  spec's security section for why a salmon server must never listen on a
  network without both (`--http-tcp`, §14, is the one listener that does,
  and it has both).

The commands are still one inbox: a line from a client stands the tending
machines down before it runs, same as a line from stdin, and two clients'
lines interleave at line granularity in arrival order.

## 14. HTTP on a socket: `--http`

`run serve --http PATH` binds a *second* unix socket and serves HTTP on it
— reads of the live world as JSON, and the same command language as
`POST`. Milestone 3 of `specs/generic-server.md`;
`Salmon.Actions.Serve.Http` is the implementation. It is its own path
rather than HTTP detected on `--listen`'s socket, so use both flags if you
want both; the socket file has the same owner-only mode and the same
live/stale checks as §13's.

```sh
my-salmon run serve --http /run/my-salmon.http < /dev/null &
C='curl -s --unix-socket /run/my-salmon.http'

$C http://x/dag | jq '.nodes[] | {shorthand, ref: .ref.short, direction, convergence,
                                  deps: [.dependencies[].short]}'
$C http://x/status | jq .        # the object `status` prints under --json
$C http://x/history | jq .       # likewise `history`, plus an `elided` count
$C http://x/help/seed | jq -r .seed   # this binary's own `config --help`

$C -X POST -d 'up --name web --file index.html' http://x/command      # sync
$C -X POST -d 'up --name api' 'http://x/command?async'                # {"seq": n}
$C -X POST -H 'content-type: application/json' -d '{"line": "status"}' http://x/command
$C -X POST -H 'content-type: application/json' -d '{"verb": "up", "seed": ["--name", "api"]}' http://x/command   # the same line, as words

curl -sN --unix-socket /run/my-salmon.http http://x/events            # live, forever
curl -sN --unix-socket /run/my-salmon.http 'http://x/events?since=42' # replay after 42, then live
curl -sN --unix-socket /run/my-salmon.http 'http://x/events?stream=upkeep,updown&origin=stdin'
```

What the `-N` client sees while another posts an `up` (the fixture binary,
`salmon-ops-serve-fixture run serve --json --http /tmp/x.http --events-ring 64`,
abridged):

```
id: 3
data: {"kind":"enqueued","line":"up --dir /tmp/play --name web --file index.html","origin":{"kind":"other","name":"/tmp/x.http#0"},"seq":3,"stream":"server"}

id: 4
data: {"active_seeds":1,"direction":"up","epoch":0,"kind":"declared","nodes":3,"origin":{...},"seq":4,"stream":"serve"}

id: 6
data: {"kind":"eval","node":{"shorthand":"directory",...},"origin":{...},"ref":{...},"seq":6,"stream":"updown"}
...
id: 12
data: {"kind":"converge-stop","ok":true,"origin":{...},"remaining":0,"seq":12,"stream":"serve"}

id: 13
data: {"from":"/tmp/x.http#0","kind":"hung-up","seq":13,"stream":"serve"}

id: 14
data: {"down":0,"kind":"supervising","seq":14,"stream":"upkeep","up":3}

id: 16
data: {"delay_us":2000000,"kind":"reapplying","node":{"shorthand":"directory",...},"ref":{...},"seq":16,"stream":"upkeep"}
```

The `?async` answer was `{"seq":3}`: everything numbered above 3 with that
origin is that command; from 14 on, with no origin, it is the machines
tending between commands — which a sync `POST` never shows, since tending
happens exactly when no command is being handled.

What to know:

- **Reads never touch the inbox.** `/dag`, `/status`, `/history` and
  `/help/seed` read the loop's own `World` directly — they do not stand the
  tending machines down, do not wait behind a command, and answer while a
  node's `up` is still running. The price is that a read is at most one
  command old: each node's `status` is the snapshot the last command took
  (§11's `status` field, `null` for a node never tended). Motion between
  commands is on `/events`, below, and `/status` and `/dag` carry a `seq`
  — the last event number at the moment of the read — so that
  `/events?since=<that seq>` starts exactly where the snapshot left off.
- **`/dag` is the graph a pass walks**, not the declared tree: one object
  per `Ref`, with `dependencies` and `dependants` as ref lists both ways,
  the node's `shorthand`/`help`/`notes`/`dynamics` (the fields §8's
  `Stale` detection compares), and its `direction`/`convergence`/`status`/
  `paths` as `status` lists them (at most 8 per node, the shortest first:
  a node under shared dependencies has more paths than can be listed, and a
  pattern built from any of them selects it, listed or not). It is populated the moment something is
  declared — under `autoconverge off` every node reads `pending` with its
  edges already in place — and a retired seed's nodes stay in it with
  `direction: "down"` until their teardown is done. A node whose current
  representative won a collision — two seeds describing one `Ref`
  differently, or one graph reaching it from two differently-described
  nodes — carries a `conflict` with the `kept` and `replaced`
  representatives (the same four fields) for as long as some live
  declaration still wants the losing version, so a client that did not
  catch the pass's `conflicting` event can still show the pair. A batch a
  `Rewrite` would introduce is not shown; the nodes it would stand in for
  are. The
  envelope's top-level `mode` is §12's (`interactive`, `following`,
  `replay`), read at the moment of the request — the same value `/status`
  opens with, so a client showing nodes as tended knows whether they are.
- **`POST /command` is one line of §3's language**, `text/plain`,
  `{"line": "..."}` or `{"verb": "up", "seed": ["--name", "api"]}` (the words
  rendered back into that same line, quoted where the line's tokenizer would
  otherwise split them; `seed` is optional, and giving both forms, neither,
  or a newline in a word is a `400`), and it is handled like any other line: it stands the
  machines down first and takes its turn in the inbox. Synchronous by
  default, the response is a JSON array of exactly the reports that line
  produced (§11's objects), returned when the loop has finished with it —
  what a script or a CI step wants. `?async` returns `202 {"seq": n}` the
  moment the line is queued; `n` is the number of the `enqueued` event on
  `/events`, and that command's reports are the events above `n` carrying
  its `origin`. `quit` works from here too and answers `[]`.
- **`/events` is one stream, numbered, replayable.** `text/event-stream`:
  each event is `id: <seq>` and one `data:` line holding the §11 object with
  `seq` added, plus `origin` (the object `history` entries use) when the
  report was produced for a command. Four streams and the server's own:
  `serve`, `updown`, `upkeep` (the tending machines' reports, which reach a
  client here and nowhere else), `follow` (with `--follow`: the fetcher's
  rounds, injections and failures; nobody typed them, so no `origin`, and a
  synchronous `POST /command` never collects them) and `server` (`enqueued`,
  and `gap`). One
  counter numbers everything — enqueues and reports, from the loop and from
  machine threads — so one cursor is enough. `?since=N` replays what the
  ring still holds after `N`, then continues live; the ring keeps the last
  `--events-ring N` events (default 2048), and a client further behind than
  that is sent `{"kind":"gap","from":<oldest>,"stream":"server"}` first
  (no `id`), never a silent skip. `?stream=a,b` and `?origin=NAME` filter on
  the server. An idle stream carries a comment line every 15 seconds so
  proxies and read timeouts keep it open; hanging up is all a client has to
  do to unsubscribe. `curl -N` or any `EventSource` reads it.
- **`salmon-tui PATH` is a terminal over all of the above** (milestone 6;
  `salmon-tui https://HOST:PORT --token-file FILE [--cacert FILE]` for a
  `--http-tcp` listener, see "Reaching it over the network";
  `salmon-apps`, over `Salmon.Client.Http` and the pure `Salmon.Client.Model`).
  It reads `/dag` once, follows `/events` from that snapshot's `seq`, and
  draws a header (socket, mode, seq, converged/errored/total, the current
  pass, `supervising`/`not supervising`, `stream=live|reconnecting`), the node table in `/dag`'s order —
  ref, shorthand, direction, state, last check, last event — and a footer.
  `j`/`k` (or the arrows) move, `g`/`G` jump to the first/last row, `enter` expands the selected node (help, notes, paths, edges,
  check reason, error, the output ring of the last snapshot), `r` re-reads
  `/dag`, `q` quits leaving the server as it was, and `:` opens a command
  line: the line is sent as `POST /command?async` and the footer echoes the
  seq it was queued at. **That line is the only thing on the screen that
  stands the tending machines down** — every read bypasses the loop, so
  the TUI can stay open on a box without perturbing it, and the footer
  says so. It holds no state the server does not: a `declared` or a `gap`
  makes it re-read `/dag` (rebased onto what it was showing), and a lost
  stream is retried with `?since=` the last number it saw. Works unchanged
  over `ssh -L /tmp/remote.http:/run/my-salmon.http host` — it is a client
  of the socket, not a mode of `serve`. What the fixture looks like right
  after `:up --dir /tmp/play --name web --file index.html --file style.css`:

  ```
  /tmp/x.http mode=interactive seq=17 converged=4 errored=0 total=4 converged  stream=live
    ref        shorthand              dir  state     check        last event
  > MTE5MDg2   file-contents          up   converged -            done #8
    ODQwMTE0   directory              up   converged -            reapplying #16
    bjU3MjUz   serve-fixture-bundle   up   converged -            parked #17
    bjczNjY4   file-contents          up   converged -            done #10
  #17 upkeep parked bjU3MjUz serve-fixture-bundle
  j/k move  enter expand  : command (async; stands the machines down)  r re-read /dag  q quit
  ```
- **Permissions are the whole access story on the socket.** No token is
  asked for on it; `notes`, `help` and report text are as public as the
  logs they already go to. Do not put this socket where an untrusted user
  can open it. Reaching the same server over a network is the next
  paragraph, and it is TLS with a token or nothing.

### Reaching it over the network: `--http-tcp`

Milestone 8 of `specs/generic-server.md`. The same HTTP — every route
above, `/events` included — can also listen on a TCP address, and the only
way to spell that is with all three of a certificate, its key and a token
file:

```sh
my-salmon run serve --http /run/my-salmon.http \
    --http-tcp 0.0.0.0:8443 --tls-cert /etc/my-salmon/server.pem \
    --tls-key /etc/my-salmon/server.key --token-file /etc/my-salmon/token < /dev/null &
# stderr, once: serve: exposing HTTP on 0.0.0.0:8443 with TLS, token from /etc/my-salmon/token

T="Authorization: Bearer $(cat /etc/my-salmon/token)"
curl -s --cacert ca.pem -H "$T" https://host:8443/status | jq .
curl -s --cacert ca.pem -H "$T" -X POST -d 'up --name web --file index.html' https://host:8443/command
curl -sN --cacert ca.pem -H "$T" 'https://host:8443/events?since=0'
```

What the fixture binary does with each way of getting it wrong (the
refusals are `exit 1` before anything is bound or read; the option check
itself is a pure function, `CommandLine.validateTcpOptions`):

```
$ salmon-ops-serve-fixture run serve --http-tcp 127.0.0.1:8443
--http-tcp needs --tls-cert, --tls-key, --token-file: a salmon server never listens on a network without TLS and a token
$ salmon-ops-serve-fixture run serve --http-tcp 127.0.0.1:8443 --tls-cert tls/server.pem
--http-tcp needs --tls-key, --token-file: a salmon server never listens on a network without TLS and a token
$ salmon-ops-serve-fixture run serve --token-file token
--token-file need --http-tcp HOST:PORT to apply to; there is no network listener without it
$ ls -l token
-rw-r--r-- token
$ salmon-ops-serve-fixture run serve --http-tcp 127.0.0.1:8443 --tls-cert tls/server.pem --tls-key tls/server.key --token-file token
--token-file token is readable by others; a token anyone on the box can read is not one (chmod 600 it)
$ salmon-ops-serve-fixture run serve --http-tcp :8443 --tls-cert tls/server.pem --tls-key tls/server.key --token-file token
--http-tcp: no host in ":8443"; spell the address, 0.0.0.0 included
```

and, once it is up (`chmod 600 token` first), what a client sees:

```
$ curl -s --cacert tls/server.pem https://localhost:8443/status
{"error":"a bearer token is required"}                       # 401, WWW-Authenticate: Bearer
$ curl -s --cacert tls/server.pem -H "Authorization: Bearer $(cat token)" https://localhost:8443/status
{"kind":"status","mode":"interactive","nodes":[],"seq":2,"stream":"serve"}
$ curl -s --cacert tls/server.pem -H "Authorization: Bearer wrong" https://localhost:8443/dag
{"error":"a bearer token is required"}
$ curl -si http://localhost:8443/status                      # plain HTTP on the TLS port
HTTP/1.1 426 Upgrade Required
$ curl -s --unix-socket /run/my-salmon.http http://x/history | jq -c '.seeds[] | .origin'
{"kind":"other","name":"127.0.0.1:51510#0"}                  # the unix socket: no token, and who typed the line
```

Eight things to know:

- **There is no plaintext option, behind any flag.** `Http.Bind` has a
  unix constructor and a TLS constructor and nothing else; `--http-tcp`
  without all three files is refused with every missing one named, and the
  three files without `--http-tcp` are refused too, since silently unused
  is how a listener ends up open by accident. `HOST` is spelled, always:
  `:8443` is refused, `0.0.0.0:8443` is how listening on every address is
  written, `[::1]:8443` for IPv6. A salmon server is root on the box, one
  `up` away — the spec's security section is binding on this.
- **The token is on every route of the TCP listener**, `Authorization:
  Bearer <token>`, compared in constant time against the file's content
  with surrounding whitespace removed (so `echo secret > token` is fine).
  Reads and `/events` are not exempt: a node's output ring is as sensitive
  as a command. `401` with `{"error": ...}` otherwise, and a refused
  command is never queued. The token file must not be readable by others
  (`chmod 600`), and must not be empty. Checking it queues nothing — a read
  is still a read.
- **A browser signs in at `/auth`**, because nothing lets a page put a
  header on a navigation or an `EventSource`. `GET /` with no credential
  is a `303` to `/auth`, a form asking for the token; posting the right one
  answers `303` back to `/` with a `__Host-salmon-session` cookie
  (`HttpOnly`, `Secure`, `SameSite=Strict`), which the TCP listener then
  accepts wherever it accepts the bearer header. The cookie is not the
  token — 32 random bytes minted per sign-in and known only to the running
  process — so the token is never stored in a browser, and restarting the
  server signs every browser out. A wrong token is a `401` and the form
  again. On the unix socket `/auth` has nothing to do and redirects to `/`.
- **Signing out is the page's *sign out* button**, a plain form posting
  to `/auth/logout`: the session is revoked, the cookie expired, and the
  browser sent back to `/auth`. Every tab of that browser shared the
  session, so each is signed out with it — an `/events` stream the session
  opened is cut at once, and a page that then gets a `401` goes to `/auth`
  on its own. A `GET` of `/auth/logout` is refused, so a link or a
  prefetch cannot sign anybody out. The button shows only when
  `GET /auth/session` says the page holds a session, so never on the unix
  socket.
- **A session also ends on its own.** `--session-lifetime S` (default
  43200, 12h) counts from sign-in and ends a session however busy it is,
  cutting its open event stream on time; `--session-idle S` (default 3600,
  1h) ends one nothing has used, where an open event stream *is* use, so a
  page left open to watch does not idle out. `0` turns either off. The
  cookie carries the lifetime as `Max-Age`, a page whose session ended
  lands on `/auth?ended` ("Your session ended; sign in again"), and ended
  sessions are dropped at every sign-in — so the server holds at most the
  sign-ins of one lifetime, however long it runs.
- **The unix socket is unchanged**, token-free, and the *same server*: one
  event ring, one `seq` counter, one inbox, whichever listener a request
  came in on. What differs is the origin a command is typed under:
  `PATH#n` on the socket, the client's own `ADDR:PORT#n` over TCP, so
  `history` says who typed a line from the network.
- **Plain HTTP on the TLS port is refused by warp-tls** with `426 Upgrade
  Required` before any route is reached; a client with a wrong CA sees a
  failed handshake. Both are the listener working, and neither is traced on
  stderr — the startup line is deliberately the only thing written there.
- **Mint the certificate however you like; the tree can do it.**
  `Certificates.certificateAuthority` writes a v3 self-signed certificate
  a client can pin with `--cacert`; a CA-issued one works the same. Note
  that `Certificates.selfSign` and `caSign` write X.509 *v1* certificates
  (`openssl x509 -req` without extensions), which OpenSSL-based clients
  accept and crypton-based Haskell clients reject (`LeafNotV3`).

`salmon-tui` reaches it too, given the URL, the token file and — for a
self-signed certificate — the certificate to pin:

```sh
salmon-tui https://host:8443 --token-file token --cacert server.pem
```

Without `--cacert` the system's trust store decides, and a self-signed
certificate fails the handshake before the token is sent; there is no flag
that turns verification off. An `http://` address is refused outright, and
so is a token file others can read, as the server refuses its own. The web
UI reaches it through `/auth` above. Mutual TLS and a read-only token are
the spec's own v2.

### A certificate it orders itself: `--acme-domain`

In place of `--tls-cert` and `--tls-key`, a server that has a public name
can order its certificate from an ACME authority (Let's Encrypt, or one of
your own) and renew it while it runs:

```sh
my-salmon run serve \
    --http-tcp 0.0.0.0:443 --token-file /etc/my-salmon/token \
    --acme-domain salmon.example.org --acme-contact ops@example.org \
    --acme-directory letsencrypt-staging --acme-state-dir /var/lib/my-salmon/acme \
    --acme-challenge http-01 --acme-http 0.0.0.0:80 < /dev/null &
```

**The binary has to be made for it.** The ACME client is the package
`salmon-ops-acme`, no dependency of `salmon-ops`; a binary takes it with one
line, `withAcme` over its `ServeHooks` (`salmon-ops-acme/example/Main.hs`).
Every binary knows the options; one without the client refuses to start with
them and says why.

- `--acme-domain` is a name on the certificate request, and may be repeated:
  each name gets a certificate of its own, and a client asking for another
  name is shown the first one's. No wildcard, no IP address.
- `--acme-directory` has **no default**. `letsencrypt` and
  `letsencrypt-staging` are short for the two real ones; anything else is an
  `https://` URL. Using it is agreeing to that authority's terms.
- `--acme-challenge` is `http-01` (the default) or `tls-alpn-01`. With
  `http-01` the authority connects to port 80 of the name, and `--acme-http`
  is the address that has to be reached that way. With `tls-alpn-01` it
  connects to port 443, which has to reach `--http-tcp`, and `--acme-http` is
  refused. The ports themselves are free, for a forward in front.
- **The `--acme-http` listener is not the server.** A `GET` for the token of
  an order under way answers its proof; every other request, `/status` and
  `/auth` included, gets one same `404`.
- `--acme-state-dir` keeps, for each authority, the account's key and each
  name's key and certificate. The directories are `0700` and the keys `0600`
  from their creation; a key that others can read, or a directory others can
  write to, stops the start. A restart finds the certificate and orders
  nothing. **Keep the directory**: authorities limit how many orders a name
  gets.
- Until the first certificate is there, TLS handshakes fail; the loop, its
  machines and the unix sockets are up all along. A renewal is due after two
  thirds of the certificate's life. The new one is shown to new connections;
  the open ones, `/events` included, go on.
- **A failed order stops nothing.** The certificate in use stays, the next
  attempt is after 2 minutes, then twice as long each time up to 6 hours, and
  the failure is a line in the log, a `certificate` event, and an entry of
  `certificates` in `GET /status`, in the status document (`--status-sink`)
  and after a `status` command. An expired certificate is still shown, for
  want of a better one.
- An authority whose own certificate the system does not trust (a test
  server, a private one) needs `SYSTEM_CERTIFICATE_PATH`.
- Not with `--once`, nor with `--tls-cert`/`--tls-key`.

It has run against pebble, Let's Encrypt's test server, for both challenges:
a first certificate, a renewal, a restart. It has run against Let's Encrypt
itself once, by HTTP-01, behind an nginx on a public server: a first order
and a renewal on staging, then one trusted certificate. **TLS-ALPN-01 has not
yet run against Let's Encrypt.**

### The web UI: `GET /`

The same socket serves a page at `/` (its script and stylesheet under
`/ui/`, compiled into the binary, so there is nothing to install beside it)
that draws the world as the graph it is and drives it. Milestone 7 of
`specs/generic-server.md`: the static picture, the live one, the actions
and the seed form. It is a client of the routes above and nothing more — it fetches
`/dag`, lays the nodes out in layers with dependencies above dependants and
an edge per `dependencies` entry, one box per node (short ref, shorthand,
`direction · convergence`, the last event and check verdict), coloured by
convergence and dashed for a node wanted `down`; then it subscribes to
`/events?since=<the snapshot's seq>` and applies what arrives: `eval`/
`done`/`failed` pulse the box and move its colour, `next-look` updates the
check verdict, `converge-start`/`converge-stop` and the counts go in the
header. It keeps no state the server does not: a `declared`, a `cleared`, a
`converge-stop`, a `gap` or a dropped stream all mean "fetch `/dag` again and
resubscribe from its `seq`", and the reload button is that by hand. Clicking
a node opens a panel with its help, notes, dynamics, paths, dependencies and
dependants (each a link), the last check and its reason, and the output
ring. Below 700px wide the graph gives way to a list.

Everything the page *does* is one `POST /command?async` and then the event
stream: the answer is the `seq` the line was queued at and the origin it was
queued under (a toast shows both), and the events above that `seq` carrying
that origin are what the command did — they outline the nodes it touched
(the amber "touched" outline in the legend, until the loop's `hung-up` for
that origin says the line has been handled), and they go into the log under
the command line. The page never uses the synchronous form: a sync `up`
holds the request for the whole pass, and the page is the thing that would
be waiting. Four places send a line:

- **The node panel** has `force`, `recheck`, `pause` and `resume` for the
  selected node, sent as `<verb> --select #<short ref>` — the `#` selector
  from §9, so what the box prints is what the command names. A node does
  not know which seed declared it and `/history` does not say which nodes
  an epoch declared, so retiring "the seed behind this node" is the
  operator's choice: the panel lists every live declaration under *retire a
  seed*, each with its `down`.
- **The header** has the world's commands: `converge`, `supervise on|off`,
  `autoconverge on|off`, `fetch` (which the loop answers "nothing is being
  followed" without `--follow`) and `clear`, which asks first since it
  retires every seed. `quit` is deliberately not there: the page is served
  by the process it would be stopping, and leaving the loop is the one
  thing that should take a terminal.
- **The seed form** (the `seeds` button) shows `/help/seed` — this binary's
  own `config --help`, and the loop's command reference under it — a text
  field for the seed words, and `up`/`only`/`down`, sending `<verb> <words>`
  as typed. `/history` is listed under it, one row per declaration with its
  epoch, verb, words, origin and whether it is still active, a `down` on
  each active row, and the words clickable to put them back in the field.
  The list is fetched again on every `declared` and `cleared`.
- **The command line** at the bottom (`:` focuses it, as in `vi` and `less`;
  Esc leaves it) sends any line of §3's language as typed — `status`
  and `help` included, whose reports land in the log rather than on the
  page.

The page itself never handles a token. A browser cannot open a unix
socket, so open the page on the TCP listener and sign in once at `/auth`
(see "Reaching it over the network"); the session cookie the browser keeps
then carries every `fetch` and the `EventSource` until *sign out*:

```sh
my-salmon run serve --http /run/my-salmon.http \
    --http-tcp 127.0.0.1:8443 --tls-cert server.pem --tls-key server.key \
    --token-file token < /dev/null &
xdg-open https://localhost:8443/        # redirected to /auth; paste the token
```

A self-signed certificate is a browser warning to click through (or add
it to the browser's trust store). Without a TCP listener, a forward of the
unix socket still works — `ssh -L 8080:/run/my-salmon.http host` from
another machine, or `socat TCP-LISTEN:8080,bind=127.0.0.1,reuseaddr,fork
UNIX-CONNECT:/run/my-salmon.http` locally — but bind it to `127.0.0.1`:
the port inherits none of the socket's file permissions, and whoever
reaches it has the socket — any local process, and any web page open in the
same browser (a blind cross-origin `POST`).

To show the page without handing out the controls, start the loop with
`--http-read-only`: every HTTP listener (`--http` and `--http-tcp` alike)
still serves the page, `/dag`, `/status`, `/history`, `/help/seed` and
`/events`, but answers every `POST /command` with `403` whatever the line —
before reading the body, so nothing is queued or numbered — and the page,
reading `GET /access` (`{"access": "read-only"}`), hides its buttons, seed
form and command line. Stdin and `--listen` are not HTTP and are not
restricted: the operator who started the loop keeps control. The flag
alone, with neither HTTP listener, is refused. It does not check `Host` or
`Origin`, and there is no per-command grain (a harmless `status` is refused
as well as `clear`). The layout is a
small longest-path layering with barycentre ordering written in
`salmon-ops/ui/ui.js` itself — no bundler, no framework, no vendored
library — so the three files are readable as they are served.

## 15. Gotchas

- **A piped script is never supervised.** If you're testing self-healing and
  piping a script in, you won't see it — there's no idle moment for the
  tending loop to occupy. Type interactively, or drive the loop from a fifo,
  to actually observe §3's perturb-and-watch-it-heal behaviour.
- **`Immaterial` means parked, not polled.** A node with no `check` looks
  exactly as "up" in `status` whether or not anything is actually watching
  it — the absence of supervision is deliberate and silent by design (the
  alternative, polling to ask a question with no useful answer, would cost
  something for nothing). If you want self-healing, write a `check`.
- **`sameRepresentative`'s blind spot is `up`/`check`/`down`.** Two
  declarations that differ only inside those functions compare *equal* for
  `Stale`-detection purposes (§8) — put something comparable in `notes` if
  you need a content-only change to register through the pass itself rather
  than the tending loop.
- **There are two different `query`s.** `my-salmon query show|plan|...` is a
  *top-level, one-shot* CLI command that inspects a directive on stdin
  before any `run up`/`run serve` even starts. `serve`'s own in-loop `query
  [--select]...` command inspects the live, already-converging `World`.
  They share selector syntax but operate on different things.
- **A node's `check` is the only thing that can notice it going away, and
  therefore the only thing that can fire a `RestForOne` demotion.** A config
  node with no `check` never notices its own file changing, and nothing
  standing on it is ever bounced, however that node is decorated otherwise.
- **Replacing a seed without `only` is `up` the new one, then `down` the old
  one.** A seed is identified by its directive, so a changed seed is a second
  declaration, not an edit: for a moment both are live, any node they
  describe differently is reported `conflicting` and the newer description
  wins. Retiring the older one then only says who no longer wants those
  nodes — it does not put its description back. (Retiring the *newer* one
  leaves the node described as the newer one described it, still wanted by
  the older: declare the survivor again if that matters.) `only` does the
  same in one line, and retires every other seed with it.

## 16. Where to read more

- `resources/howto-ops.md` — writing and testing the `Op`s this doc assumes.
- `CLAUDE.md`'s "`salmon-ops` layer" section — the implementation-level
  summary of every module named above (`Actions/Upkeep.hs`,
  `Actions/Serve.hs`, `Op/Supervision.hs`, `Op/Dag.hs`, `Op/Rewrite.hs`),
  written for whoever is modifying salmon itself rather than using it.
- `specs/per-node-state-machines.md` and
  `specs/per-node-state-machines-remaining.md` — the original design and its
  running status; read these for the *why* behind a given tradeoff, or to
  see what's still explicitly left as "taste, not yet decided" (`supStrategy`
  living on the dependency rather than the dependant; the `RestForOne`
  cascade requiring opt-in at every hop).
- `salmon-ops/fixtures/ServeFixture.hs` — a runnable, hands-on tour of
  everything in §3, §6 and §7, including the `--daemon`/`--stale-check`
  flags that demonstrate `RestForOne` and what a health check is and isn't
  allowed to say about a process salmon just tore down.
