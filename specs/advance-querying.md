# Advanced querying: targeting `run` at a subset of nodes

Status: implemented. `query show`/`query plan`/`query extract-directive`,
`--select`/`--exclude` path globs (plus `#ref` selectors for rewrite-introduced
nodes), the `Plan` artifact with its directive digest, `run up --plan`
(`--force-stale-plan` as the dumb escape hatch), and `forceSkip` all shipped in
`Salmon.Actions.Query` and `Salmon.Builtin.CommandLine`; `serve`'s
`status`/`query`/`converge --select` reuse the same resolver. Selection-only
plans (`query plan --only`) and the check of a plan's refs at `run` time came
later (`Salmon.Actions.PlanRun`), and so did `run down --plan` ("Going down").
Tag-based addressing is decided against. Where the code differs
from the design, "Deviations from this design" at the end says how and why.
Open question 2 is settled (see there). Kept as the design record.

## Problem

Today `execCommandOrSeed` (`Salmon.Builtin.CommandLine`) only offers whole-graph
operations: `run Up` executes every node, `run Tree`/`run DAG` describe every
node. There is no way to say "run everything except this node" or "show me
just this subtree" without hand-editing the recipe. As graphs grow (a single
`initialize` already nests user/group/chown/ssh-key subtrees), operators want
to:

- inspect a subtree or subgraph in isolation (debugging, code review of a
  recipe change, onboarding),
- run `Up` while skipping a known-bad or intentionally-deferred node, without
  losing the rest of the DAG's ordering/dedup/failure-propagation behavior.

## Design goals / non-goals

Goals:
- A query surface to talk about "this subtree", "this subgraph", "all of X
  except Y" against an already-expanded graph.
- A `run`-compatible execution mode that skips excluded nodes but otherwise
  preserves exact DAG semantics (ordering, `Ref` dedup, `Failed`/`Blocked`
  propagation).
- Safe by construction against the seed/config/query/run split already being
  four independent process invocations: nothing should let an exclusion list
  computed against one graph get silently applied to a different one.

Non-goals (v1):
- Running *only* a subtree in isolation (as opposed to "everything, minus
  some exclusions") — interesting, but a distinct feature; see "Future work"
  (built since, as `query plan --only`).
- A general boolean query language (intersection, negation of a whole
  expression, etc.) — v1 covers union-of-selections minus union-of-exclusions,
  which is what the motivating use case needs.
- Down/teardown-with-plan — `downTree` has no `prelim`-equivalent today (see
  CLAUDE.md), so "skip on down" needs its own design; out of scope here
  (built since, see "Going down").

## Why the addressing/digest scheme has to start from the directive, not the seed

Recall the existing two-phase protocol (`Salmon.Builtin.CommandLine`):

```
my-salmon config <seed-args...>   # seed -> directive JSON  (Configure IO seed directive: impure)
my-salmon run Up|Tree|DAG         # directive JSON -> Op -> execute            (Track' directive: pure)
```

`Configure`'s own haddock is explicit that this split exists so the "turn a
seed into a directive" step can be impure (reads files, env vars, whatever)
while "turn a directive into ops and run them" is meant to be hermetic. In
every existing recipe, `Track' directive` builds an `Op = OpGraph Identity
Actions'` — the `Identity` means `expand` is pure. **Given the same directive
JSON, the DAG shape (nodes, `Ref`s, edges) is fully deterministic.** All the
non-determinism in the whole pipeline lives in the seed → directive step.

That has one immediate consequence for this design: a `query` command must
consume the **directive** (the same JSON `run` already reads from stdin), not
the seed. If `query` instead re-ran `Configure` from a seed, two separate
invocations of an impure `Configure` (one for `query`, one later for `run`)
could silently produce two different directives — and therefore two
different graphs — while looking like "the same seed" to a human. Consuming
the directive sidesteps that: it's already the hermetic boundary the project
chose on purpose.

This also gives us the digest mechanism for free: hashing the directive's
canonical JSON bytes pins the exact DAG shape a plan was computed against, and
`run` can cheaply re-check that hash against whatever directive it's handed
before trusting a plan.

## Node addressing

Reuse the path format `run tree` (`Salmon.Actions.Help`) already prints —
`/initialize/chown/deb` etc. — as the human-facing selector syntax, since
operators already read that format when debugging today.

```
/initialize/chown/deb            -- exact path
/initialize/chown/*               -- one segment wildcard (direct children)
/initialize/chown/**               -- subtree wildcard (any depth)
```

Important subtlety: a path is a *position* in the expanded tree, not a node
identity — the same `Ref` can appear at multiple paths (that's exactly the
repeated-subtree phenomenon from the `passwordless`/`chown` example earlier
in this project). So resolving a selector is a two-step process:

1. Match the pattern against every path in the expanded `Cofree Graph` (same
   traversal `Help.printHelpCograph` and `Dot.printCograph` already do),
   collecting the `Ref` at each matching path.
2. Selections and exclusions are ultimately **sets of `Ref`s** — this is also
   what `upTree`'s dedup-by-`Ref` already keys on, so "exclude this `Ref`"
   composes cleanly with "the second occurrence of this node is `Redundant`
   anyway": whichever occurrence is walked first is the one whose `prelim`
   gets forced.

## Query language (v1)

Repeated flags, applied as one union-then-difference, no operator precedence
to think about:

```
--select PATTERN     -- may repeat; union. Omitted entirely = "everything".
--exclude PATTERN     -- may repeat; union, then subtracted from the selection.
```

`resolvedRefs = union(matches(select_i)) \ union(matches(exclude_j))`

This is enough to express both motivating cases:
- "show me this subtree": `--select '/initialize/chown/**'`
- "run everything except this node": `--exclude '/initialize/passwordless'`

## New CLI surface

Add a `query` subcommand alongside `config`/`run`, and let `run up` accept an
optional plan.

```haskell
data Command seed
    = Config seed
    | Query QueryCommand
    | Run BaseCommand

data QueryCommand
    = QueryCommand
    { queryMode :: QueryMode
    , querySelect :: [Text]   -- PATTERN, repeatable
    , queryExclude :: [Text]  -- PATTERN, repeatable
    }

data QueryMode
    = ShowMatches   -- human-readable, like `run tree` but annotated
    | EmitPlan       -- JSON `Plan` to stdout

data BaseCommand
    = Up
    | UpWithPlan FilePath   -- new: run Up, but honor an emitted Plan
    | Tree
    | DAG
```

Both `Query` and `UpWithPlan` read the directive from stdin exactly like
`Run` does today — no new input channel, same hermetic boundary.

```sh
# inspect a subtree
my-salmon config <seed-args> | my-salmon query show --select '/initialize/chown/**'

# build an exclusion plan
my-salmon config <seed-args> | my-salmon query plan --exclude '/initialize/passwordless' > plan.json

# or a plan that names what alone to run
my-salmon config <seed-args> | my-salmon query plan --only '/initialize/chown/**' > plan.json

# apply either
my-salmon config <seed-args> | my-salmon run up --plan plan.json
```

## The `Plan` artifact

```haskell
data Plan = Plan
    { planDirectiveDigest :: Text        -- sha256 of the canonical directive JSON
    , planExcludedRefs :: [Ref]          -- resolved at `query plan` time
    , planExcludedPatterns :: [Text]     -- kept for humans re-reading the file
    }
```

`query plan` emits this after resolving patterns against the directive it was
handed. `run up --plan plan.json`:

1. Reads the directive from stdin (unchanged).
2. Recomputes `sha256` of the same canonical encoding and compares it to
   `planDirectiveDigest`. Mismatch → refuse to run (non-zero exit, loud
   error naming both digests), unless `--force-stale-plan` is passed. (`run
   down` refuses some plans even then: see "Going down".)
   This is the guard against the two-invocation race: if anything upstream
   (a re-run of `config` with different seed args, a change to the recipe
   binary between builds, ...) produced a different directive than the one
   `query plan` saw, the plan is refused rather than silently mis-applied.
3. Expands the directive into the `Op` graph as usual.
4. Applies `forceSkip planExcludedRefs` (see below).
5. Runs `upTree` unchanged.

### `forceSkip`

```haskell
forceSkip :: Set Ref -> Op -> Op
```

Walks the graph and, for every node whose `ref` is in the given set, replaces
`prelim` with `pure Skippable`, leaving `up`, `down`, `ref`, `dynamics`, and
the graph topology completely untouched. `OpGraph`'s derived
`Functor`/`Traversable` (`salmon-core/src/Salmon/Op/OpGraph.hs`) already maps
a function over every `node` in the structure including through the effectful
`predecessors`, which is the natural place to hang this rewrite.

Net effect on `upTree` (see `Salmon.Actions.UpDown`): a forced-skip node is
walked exactly like today, dedup-by-`Ref` still applies, but it reports `Skip`
unconditionally instead of running its own `prelim`/`up`. Everything that
depends on it runs exactly as if it had genuinely been up-to-date — this is
the "keep the original DAG ordering" property asked for: nothing is cut out
of the graph, so a dependent that (incorrectly) assumed the excluded node's
effect doesn't silently get reordered or vanish, it just sees a no-op
predecessor.

Caveat worth documenting prominently: this can absolutely produce a broken
system if a dependent's correctness genuinely required the excluded node's
`up` to have run (e.g. excluding user creation but not the things that log in
as that user). The tool enforces graph-shape consistency (the digest check);
it cannot and should not try to enforce semantic safety of an operator's
chosen exclusion set.

## Why `--only` is allowed to skip a real dependency

`query plan --only PATTERN` runs the nodes the patterns name and leaves every
other node alone, also those the named ones stand on. That breaks an invariant
of the drivers. This section says which one, what depends on it, what still
holds without it, and what does not. It was written before the code.

### The invariant

When a node's `up` starts in a `run up`, each of its predecessors was, in this
same pass, either applied, or looked at and found in place by its own `check`.
Call it (I). An edge "A needs B" is a real dependency because of (I): A may
assume that B's effect is there.

With `--only`, (I) holds between two selected nodes and not between a selected
node and an outside one. For an outside predecessor it becomes (I'): *the
operator says it is in place*.

### What a selection is

The nodes the patterns match, and nothing else. In particular a selected node's
dependencies are not added to it. Three reasons:

1. **Both can be said.** In a declared path a node's dependencies are below it,
   so `--only '/app/service/**'` is "the service and all it stands on" and
   `--only '/app/service'` is "the service alone". If the dependencies were
   always added, the second could not be said, and it is the one asked for (a
   pass over one machine's services, not over the machine).
2. **It errs towards doing less.** A node that nobody named is never applied.
3. With the dependencies added there would be no outside predecessor, (I) would
   hold, and there would be nothing to argue.

### What does not depend on (I), and still holds

- **Order.** No node and no edge is removed from the graph: outside nodes are
  walked and skipped. If A needs B and B needs C, and only A and C are selected,
  A still waits for C, through B. A smaller graph made of the selected nodes
  would lose that.
- **Containment.** For the same reason, if C fails, B is blocked and so is A. A
  failure of a selected node never lets a selected node above it run.
- **Only what was named is applied.** The decision is taken per node, before
  anything of it runs, on the set of roots written in the plan.
- **A second pass repairs.** salmon keeps no record of what a pass did. Every
  node's `check` is asked again by the next pass, so a full `run up` after a
  partial one applies what is missing, exactly as after a pass that failed half
  way. A partial pass is no new state for the machine to be in: a pass that is
  interrupted, or a plan that excludes the complement, leaves the same.
- **Data is not less protected.** The nodes that destroy something ask for the
  identity of what they destroy in their own `check` and `up`, not through a
  predecessor. A guarded node asks its preconditions at the top of `up`, and
  refuses there.

### What does depend on (I), and what stands in for it

A selected node may be applied while something it needs is missing. What happens
then is what its `up` does. By convention it throws, so the node is `Failed`, its
dependants are blocked and the pass exits with a failure. But an `up` that does
not notice may leave a wrong effect: a file in a directory with the wrong owner,
a service on last week's configuration. salmon cannot tell the two apart, which
is why (I) exists.

Nothing can replace (I) here except applying the predecessor, and that is what
the operator asked not to do. So the pass does the next best thing, and it is
cheap: **an outside node that a selected node stands on, directly or not, is
asked its own `check` at its turn**, and standard error says when the answer is
"not in place", with the reason, or "could not tell". Nodes without a `check`
say nothing of themselves, and their number is given at the end. A full
`run up` asks the same questions, so this costs no more than one.

This is a message and not a condition. It does not stop the pass or change its
exit code: a `check` may say "not in place" for something that does not matter
to the selected node, and the operator has said to go on. An outside node's
`up` never runs, whatever its `check` says.

A node matched by `--exclude` is not even asked: "do not touch" is stronger than
"not selected". That is also the way to silence a check that is slow, or that
this user may not run.

Two more things to know:

- **What stands on the selection is not brought up to date.** A service outside
  the selection does not see a configuration file changed inside it until a pass
  that includes the service.
- **A barrier is an edge too.** The two-phase barrier makes every deploy node
  need every build node. Naming a deploy node without the builds runs it without
  them; the builds are then outside predecessors like any other, asked and
  reported.

Compared to `--exclude` this adds no power: excluding everything else does the
same to the machine. What it adds is ease, and with it the chance of a mistake,
hence the reports above and the refusals below.

### What the plan says

The plan names its **roots**: the refs of the selected nodes, and the patterns
they came from. It does not hold the complement. If the graph has a node the plan
has never heard of (another binary, or `--force-stale-plan`), a complement would
apply it, and roots leave it alone.

| Case | What happens |
|---|---|
| a pattern that matches nothing, or a bare `#` | `query plan` fails and writes no plan. One bad pattern among good ones is enough: a part of what was asked is missing |
| `--only` with `--exclude` | the roots are what `--only` matches minus what `--exclude` matches. An `--exclude` that matches nothing is refused too: a typing error there would apply a node that was to be left out |
| nothing left after `--exclude` | `query plan` fails |
| `--only` with `--select` | refused: `query plan` has never read `--select` |
| a root that is not in the graph any more | `run up` applies nothing and fails, naming it, also with `--force-stale-plan`, which skips the digest check and nothing else. The other roots could run, but the pass would then report success for something it did not do |
| the digest does not match | as for any plan: refused without `--force-stale-plan` |
| a rewrite that batches | the rewrites are told to leave everything outside the selection alone, so a batch of packages has the selected ones only. If a rewrite does not listen and puts selected and other nodes into one, `run up` refuses: running it applies too much, and not running it too little |
| a maintenance window | it holds selected nodes as in any pass, and says so; outside nodes are not mentioned |
| `--phase build` | the nodes that are selected and in the build phase. None: refused |
| an older binary reads such a plan | it must not miss the roots and apply everything. So the plan leaves out `planExcludedRefs`, which every older binary requires: it says the plan cannot be parsed, and fails |
| this binary reads an older plan | nothing changes, and a plan made without `--only` has the same bytes as before |

### Going down

One plan file serves both directions, and says the same in both: some nodes are
selected, and the others are not to be touched. With `--exclude` the selected
nodes are all but the excluded ones, with `--only` they are the roots.

```sh
my-salmon config <seed-args> | my-salmon query plan --exclude '/app/data' > plan.json
my-salmon config <seed-args> | my-salmon run down --plan plan.json
```

What changes with the direction is what an unselected node does to the nodes
under it. Going up it is skipped and the pass goes on. Going down it **stays
standing**, so what it stands on must stay too: pulling that away is what a
teardown must never do. Each node is therefore one of three:

| | Which | Reported | Counts against the pass |
|---|---|---|---|
| left alone | not selected | `skip` | no |
| held | selected, but a node left alone stands on it, directly or not | `blocked`, as under a failed `down` | yes |
| going | selected, and all that stands on it is going too | `eval`, then `done` or `failed` | if it fails |

- **Order and containment are those of `run down`.** A going node waits for all
  that stands on it. If one fails, what it stands on is `blocked`.
- **The exit code is 0 if every selected node went down, and 1 otherwise.** With
  `--exclude` that is often 1: a directory shared by the excluded node and
  another is selected and held. The last lines on standard error name each
  selected node that is still up and why.
- **With `--only`, a root goes only if all that stands on it is a root too.** A
  path names what is *under* a node, so `--only '/app/conf/**'` holds everything
  it names as long as `app` is not named: `--only /app --only /app/conf`.
- **No `check` is asked.** A `check` says whether the effect needs creating, and
  an unselected node counts as standing whether it is in place or not. This can
  hold a node for something that was never brought up. It never does the reverse.
- **A maintenance window** has no say in `run down`, with or without a plan.
- **Who stands on whom is read off the graph.** Another program that uses the
  effect of a node is not in it, and neither is a node of a graph that another
  node brings up by itself (`Nodes/Deferred.hs`): that inner graph goes with the
  node, and a plan cannot name its nodes.

It is decided before anything is taken down, and in two places. The declared
graph says what stays, and the rewrites get those nodes as still wanted and not
to be collected, so a batch of removals has the going nodes only. The rewritten
graph is then looked at again, with the edges the rewrites added. An edge that a
rewrite drops still protects.

A plan that cannot be followed is refused as a whole: nothing is taken down, exit 1.

| Case | What happens |
|---|---|
| the digest does not match, and the plan was made with `--only` alone | refused without `--force-stale-plan`, which skips this check and nothing else |
| the digest does not match, and the plan was made with `--exclude` | refused, **also with `--force-stale-plan`**: such a plan says what to leave alone, so a node it has never heard of would be taken down. Make the plan again. The same for a plan made without `--only` (or by a binary that did not have it), whatever it excludes, and for `--only` with `--exclude`: that one would leave unknown nodes alone, but going down the doubt counts for keeping |
| `--force-stale-plan` without `--plan` | refused. `run up` ignores it; here whoever forgot `--plan` would lose everything |
| a root that is not in the graph any more | refused, as going up |
| an excluded node that is not in the graph any more | refused with `--exclude`, where `run up` warns: the node to keep may be there under another ref, and would go. With `--only`, a warning: exclusions have no effect of their own there |
| an `--exclude` that matches nothing | refused. `query plan` writes such a plan, and a typing error would destroy what was to be kept |
| a plan that leaves nothing out | refused. It is what `query plan --select` writes, which does not read `--select`; a teardown of everything takes no plan |
| a rewrite that made one node of selected and other nodes | refused for both kinds of plan |
| a node the plan has never heard of | with `--only` it is left alone, and holds what it stands on. With `--exclude` it would go, as everything that is not excluded does, which is why such a plan is not followed for another directive. **The digest is of the directive, not of the graph**: another binary can make another graph of the same directive, and then such a node goes. For a teardown, `--only` is the safer one |

## `query show` output sketch

Mirrors `run tree`'s indentation, annotating matched lines:

```
/initialize
/initialize/file-contents writes /etc/sudoers.d/salmon with some contents
/initialize/file-contents/directory ensures /etc/sudoers.d exists, including subdirs
/initialize/passwordless removes a system user's password          [excluded]
/initialize/passwordless/user creates a system user
...
/initialize/chown sets ownership of /home/salmon to salmon:salmon   [selected]
```

## Open questions

- Should `query plan`'s resolved `Ref`s be re-validated at `run` time against
  the freshly-expanded graph (i.e. warn/fail if an excluded `Ref` from the
  plan no longer appears anywhere), separately from the digest check? Given
  the digest already pins the whole directive, this may be redundant, but a
  friendlier error message ("this plan excludes a node that doesn't exist in
  this graph") might be worth the extra check.
  **Built:** a warning on standard error for each excluded `Ref` that is neither
  in the declared graph nor in the rewritten one, and the pass goes on. A plan's
  missing *root* is a refusal instead (see "What the plan says").
- `--force-stale-plan`: allow proceeding on a digest mismatch by re-resolving
  `planExcludedPatterns` (not `planExcludedRefs`) against the new directive?
  That would make the plan resilient to some classes of directive drift
  (e.g. an unrelated field changed) at the cost of re-introducing the exact
  risk the digest was meant to close. Leaning towards: no, keep the escape
  hatch dumb (skip the check entirely, operator's responsibility) rather than
  clever (silently re-resolve and hope the patterns still mean the same
  thing).
  **Settled:** the escape hatch stayed dumb. `--force-stale-plan` prints a
  warning naming both digests and applies `planExcludedRefs` as they are,
  without re-resolving the patterns.
  **Decided (owner, 2026-12-31):** not for `run down` with a plan made with
  `--exclude`, which is refused when outdated, forced or not.
- Tag/dynamics-based addressing (nodes opting into stable labels via the
  existing `dynamics` field, independent of tree position) would be more
  refactor-resistant than path globs, but requires node authors to annotate
  their ops. Worth a v2 if path-glob addressing turns out too fragile once
  recipes change shape.
  **Decided (owner, 2026-09-26):** not built. There is no evidence yet that path
  globs are too fragile; globs and `#ref` stay the two addressing schemes.

## Future work

- Selection-only execution ("run just this subtree, treating its own
  external dependencies as already-satisfied") rather than
  everything-minus-exclusions. Same `forceSkip` machinery, inverted:
  force-skip everything *not* reachable from the selection's roots, then run
  the selection's own roots normally. Deferred because it changes the
  "predecessor's a real dependency" invariant in a way that needs its own
  correctness argument (a truly-required predecessor outside the selection
  would need to be forced skippable, which is a much easier way to shoot
  yourself in the foot than the exclusion case).
  **Decided (owner, 2026-09-26):** the CLI is `query plan --only`, represented in
  the plan as explicit roots rather than an inverted exclusion set. The
  correctness argument for breaking the "predecessor is a real dependency"
  invariant is written in this spec, as its own section, before any code.
  **Built:** "Why `--only` is allowed to skip a real dependency" is that section.
  The selection is the named nodes and not what they stand on, which `/**` asks for.
- The same `Plan`/digest idea applied to `downTree`, once teardown gets a
  `prelim`-equivalent.
  **Decided (owner, 2026-09-26):** `downTreeWith` already takes a `Gate`, so the
  blocker is gone. A node excluded going down stays standing, so its
  predecessors are **Blocked** (as with a failed `down`), since pulling out what
  an excluded node still stands on is unsafe. One plan file serves both
  directions, "excluded" meaning "do not touch".
  **Built:** see "Going down".

## Deviations from this design

- **The digest is of the raw stdin bytes, not of canonical JSON.**
  `Query.digestBytes` hashes exactly the bytes `run`/`query` read off stdin.
  aeson gives no guarantee that decoding and re-encoding reproduces the same
  bytes across invocations, and a digest that could change between `query
  plan` and `run up` would refuse good plans. As a result, a directive that
  was reformatted, even with the same meaning, no longer matches its plan.
  That errs on the safe side, and `--force-stale-plan` is the way past it,
  except going down with a plan made with `--exclude`: make that one again.
- **`Plan` gained `planDirective`**, empty unless `query plan
  --embed-directive` fills it with the directive's bytes. That makes the plan
  a self-contained, replayable artifact, for example for an audit trail.
  `query extract-directive PLAN` prints the embedded directive, so callers
  never read the field directly.
- **`Plan` gained `planOnly`** (`query plan --only`): the roots and the patterns
  they came from. In the file, such a plan holds its exclusions inside `planOnly`
  and has no top-level `planExcludedRefs`, so that a binary from before it refuses
  the file. A plan without it is written byte for byte as before.
- **There is no `prelim` any more.** `Extension`'s `prelim` merged into `check
  :: IO CheckResult` (see `CLAUDE.md`'s "`check`, not `prelim`"). `forceSkip`
  replaces `check` with `pure Skipped`, and `Skipped` exists for this purpose
  alone: it records a decision about the node, not a fact about its effect.
  `run up --plan` does not go through `forceSkip` either. It passes the
  excluded refs to `upDag` as an `UpDown.Gate`, so the exclusion composes with
  collection rewrites: a batch runs if any of its members is wanted. The
  report is the same `Skip` either way.
- **`#ref` selectors were added** beside the path globs. A rewrite can
  introduce a node, such as a batch, that has no declared tree position for a
  path to match. A pattern starting with `#` matches by `Ref` instead: a
  prefix of `shortRef` or of the full ref text. It expands through
  `Rewrite.membersOf` to the declared nodes it stands for
  (`Query.resolveRewrittenSelectors`). A plan's exclusion set still holds
  declared refs only.
