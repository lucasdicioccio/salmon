# Study, round two: purust with less memory, and a port of salmon-migrator

Status: an experiment, done on 2026-12-23. Nothing here changes salmon. The code and the exact
steps are in `experiments/purescript-purust/`, outside `cabal.project` and every default build.
Round one is `specs/purescript-purust-study.md`: it ported the pure core and recommended not to
rewrite salmon, which the owner agreed with. This round answers two narrower questions: can the
memory be brought down with other data structures, and can real operations be written in it, without
STM, up to a working `salmon-migrator`?

**Later:** `specs/purescript-purust-round-three.md` measures purust 1.1.0 and 1.2.0, where `Array.nub` is
linear and the short `Ref` costs much less. The
figures and defects below are those of 1.0.0.

**Corrected on 2026-12-24.** The first version timed the ports in a container on a busy laptop and
Haskell directly on it, one program after the other while the load fell. The fold times and memory
below were measured again in one container image, under the same limits, in turns, on an idle machine. The
memory figures came out the same. **The times did not: against the new fold they had made Haskell look up
to 3.5 times slower than it is.** The conclusions rest on the memory and stand.

Statements are **measured** (run here), **read** (in source or documentation) or **inferred** (a
conclusion, not checked).

## Short answers

1. **Memory: yes** (measured). A fold over numbered nodes and flat integer arrays peaks at 41 to
   85 MB on graphs of 100 000 nodes, where round one's took 290 to 939 and salmon's Haskell fold
   takes 208 to 925, with the same results: 3 to 22 times less than either. On the dense shape it is
   140 times less (15 MB against 2.1 GB). A chain of 5 000 000 nodes folds, where round one
   overflowed its stack at 850 000. The new fold is also faster than Haskell's: 1.7 to 4.9
   times at 100 000 nodes.
2. **Nearly all of that cost was the port's, not purust's**, and so the gain is the data
   structure's, not the language's. The Haskell column is salmon's code as it is, never optimised for
   memory: the same design should shrink it too (inferred here; tried since, see "A compact fold, tried
   and not kept" in `resources/graph-profiles.md`: less than this suggests, and nothing on real recipes).
3. **A sequential driver, the nodes and the migrator work** (measured). Against PostgreSQL 18 in
   containers, the port and the real binary left the same schema, data, roles, files and exit codes
   in 16 steps, and each ran the directives the other wrote.
4. **On a real migration the memory won is about 8 MB** (13 against 21 MB) and no time: a run is
   `psql` and `bash`. The binary is a tenth of the size (6.6 against 65 MB).
5. **Recommendation: stop here as far as salmon is concerned; go on only for a tool that stands
   alone and must be small.** Reasons at the end.

## 1. Memory

### What was changed

| | round one | now |
|---|---|---|
| a node's name | its `Ref`, a string of kind and key | a number, given at first sight |
| the graph | `Map Ref (Act)`, `Map Ref (List Ref)` twice, a `Set` | flat arrays of integers: offsets and targets, in both directions |
| "seen before" | maps keyed by strings | an open-addressing table in an `Array Int` |
| `Ref` | the whole key | 11 characters of a 64-bit hash, stored inline by the runtime (15 bytes fit) |
| the walk | recursion | an explicit stack on the heap |
| the pure evaluation monad | `Lazy`, which remembers | `Later`, a plain function, which does not |

`Salmon.Op.DagCompact` is the result, beside the first fold, which is kept to compare. It keeps the
rules of the Haskell `foldDag`: one representative per `Ref`, the last writer wins, conflicts are
listed. `Later` recomputes a node's predecessors when they are asked for again. The fold asks once
per occurrence anyway, so this costs no extra step, and the expansion is never resident.

### Before and after

Peak resident set of a process that builds the graph and folds it, and nothing else, in MB: the
median of five runs, which agreed to 1 MB in most rows and to 4 MB in the worst (the new fold on
`diamonds2`). "Haskell" is salmon's `foldDag` on the same graphs, built as salmon's binaries are and with GHC's default options, then
with its compacting collector (`+RTS -c`), which trades time for memory, then with a 64 MB nursery
(`+RTS -A64m`), which trades the other way.

Every program ran in the same image with 4 CPUs, 8 GB and no swap, one process at a time, taking turns on
each graph (Intel Xeon E5-1410 v2, 2.8 GHz, otherwise idle: a load average of about 1, which is
the measurement itself). The command is `experiments/purescript-purust/bench/compare.sh`.

| shape | nodes | Haskell | Haskell `-c` | Haskell `-A64m` | round one | round one, new `Ref` | new fold, `Lazy` | **new fold, `Later`** |
|---|---|---|---|---|---|---|---|---|
| chain | 100 000 | 208 | 146 | 264 | 452 | 436 | 94 | **41** |
| fan | 100 000 | 233 | 175 | 204 | 290 | 278 | 91 | **85** |
| tree2 | 100 000 | 225 | 149 | 254 | 295 | 271 | 71 | **41** |
| tree2 | 1 000 000 | 2 127 | 1 589 | 2 146 | 2 849 | 2 633 | 575 | **267** |
| diamonds2 | 100 000 | 301 | 220 | 290 | 480 | 457 | 133 | **51** |
| layered8x2 | 100 000 | 417 | 316 | 501 | 565 | 518 | 217 | **45** |
| random8x3 | 100 000 | 925 | 615 | 962 | 939 | 857 | 433 | **43** |
| random8x3, 10% declared twice | 30 001 | 595 | 314 | 508 | 480 | 440 | 163 | **41** |
| dense32 | 3 201 | 2 158 | 1 680 | 2 176 | 2 159 | 1 984 | 1 441 | **15** |
| chain | 1 000 000 | 2 128 | 1 445 | 2 318 | stack overflow |  | 794 | **267** |
| chain | 5 000 000 | killed at 8 GB | | | | | | **1 323** |

(The last row is one run of each; Haskell's was not finished after 172 s.) An empty process
is 5 MB for GHC and 7 MB for purust, included above.

Fold time in seconds, the same runs: the median, and the lowest and highest of the five.

| shape | nodes | Haskell | Haskell `-c` | Haskell `-A64m` | round one | round one, new `Ref` | new fold, `Lazy` | **new fold, `Later`** |
|---|---|---|---|---|---|---|---|---|
| chain | 100 000 | 2.40 (2.11–2.41) | 2.93 (2.91–3.45) | 2.10 (1.88–2.38) | 1.86 (1.84–2.17) | 3.09 (2.79–3.32) | 0.72 (0.70–1.02) | 0.75 (0.68–1.00) |
| fan | 100 000 | 2.78 (2.51–2.83) | 3.51 (3.49–3.81) | 2.30 (2.03–2.31) | 1.58 (1.53–1.85) | 2.18 (2.17–2.49) | 0.56 (0.55–0.87) | 0.57 (0.56–0.94) |
| tree2 | 100 000 | 2.24 (2.21–2.53) | 2.94 (2.93–3.18) | 2.15 (1.88–2.17) | 2.02 (1.70–2.05) | 2.82 (2.52–2.96) | 0.71 (0.68–1.01) | 0.99 (0.68–1.01) |
| tree2 | 1 000 000 | 35.3 (34.7–35.6) | 55.0 (54.9–55.4) | 30.4 (30.1–30.6) | 19.1 (18.5–19.3) | 36.5 (36.2–36.7) | 7.12 (6.96–7.41) | 6.81 (6.72–7.13) |
| diamonds2 | 100 000 | 3.13 (3.06–3.37) | 4.33 (4.03–4.62) | 2.92 (2.89–2.94) | 2.73 (2.41–2.76) | 3.65 (3.64–3.96) | 1.07 (1.07–1.40) | 1.08 (1.03–1.36) |
| layered8x2 | 100 000 | 4.33 (4.05–4.62) | 6.96 (6.62–7.50) | 4.09 (4.07–4.35) | 3.93 (3.84–4.17) | 5.24 (4.97–5.56) | 2.04 (2.03–2.38) | 2.30 (1.98–2.33) |
| random8x3 | 100 000 | 7.03 (6.75–7.15) | 9.60 (9.50–9.80) | 7.41 (7.11–7.77) | 7.08 (6.79–7.45) | 9.23 (8.94–9.37) | 4.26 (4.25–4.58) | 4.23 (4.14–4.72) |
| random8x3, 10% declared twice | 30 001 | 3.88 (3.87–3.89) | 5.56 (5.53–5.84) | 3.68 (3.66–3.96) | 3.76 (3.70–4.08) | 4.24 (4.19–4.53) | 2.81 (2.77–3.05) | 3.01 (2.72–3.04) |
| dense32 | 3 201 | 11.3 (10.9–11.5) | 18.2 (17.9–18.5) | 13.2 (13.1–13.6) | 11.1 (10.8–11.7) | 11.3 (11.0–11.5) | 8.57 (8.25–8.58) | 8.31 (8.24–8.54) |
| chain | 1 000 000 | 34.3 (33.9–35.1) | 51.0 (50.6–51.4) | 29.1 (28.8–29.7) |  |  | 7.26 (6.94–7.41) | 6.81 (6.73–7.13) |

How to read the times:

- **The new fold is the fastest everywhere**: Haskell's takes 1.7 to 4.9 times as long at 100 000 nodes, 5 times at
  1 000 000, and 1.3 to 1.4 times on the two smaller, dense or conflicting graphs. Runs under a second vary by up to
  1.7 times, I think with the processor's clock (its governor lowers it when idle; not checked); those above 4 s by 15% at most.
- **Round one's fold is no faster than Haskell's on graphs with many shared nodes** (1.0 to 1.15 times on
  `diamonds2`, `layered8x2`, `random8x3` and `dense32`), and 1.1 to 1.9 times as fast without sharing.
- **Options change little for Haskell.** A 64 MB nursery is worth up to 17% of the time and costs memory on most shapes; on
  `random8x3` and `dense32` it is slower. The compacting collector takes 1.2 to 1.6 times as long for 22 to 47% less memory.
  None of it moves Haskell to another order of magnitude, so the comparison with default options is a fair one. purust has no
  collector to tune; its allocator (mimalloc) and its counting without atomics are its defaults too.
- **What was wrong before.** This table said that Haskell took 2.7 to 7.1 times as long as the new fold, 6.5 on
  `diamonds2` and 4.9 on `layered8x2`, where it takes 2.9 and 1.9. It also showed the compacting
  collector *faster* than the default one on the graphs with sharing, which was the load falling while the columns were filled. It had a
  warning not to read ratios in it; it should not have been published.

Every row's result has the same digest in all the columns (counts, order, every dependency and
dependant list, conflicts).

### Whose cost was it?

**The port's** (it went away without touching purust):

- *The graph as maps of lists, and the recursion.* The largest part on graphs without sharing: 452
  to 94 MB on the chain. The recursion is also what overflowed the stack.
- *Remembering the expansion.* The largest part on graphs with sharing: `Lazy` against `Later` is
  the only difference between the last two columns, 433 to 43 MB and 1 441 to 15 MB. Haskell pays
  this as well.
- *String `Ref`s*: little. Round one's fold with the new `Ref`s alone saves 3 to 9%, and is up to 1.9
  times **slower** (last table). Its graph also became generic in the evaluation
  monad. Which of the two costs the time was not looked into.

**purust's** (still there, or worked around):

- *A value is 24 bytes*, so a list cell is 48 and a map node about 112 (read). This is why anything
  boxed is heavy and an `Array Int`, a flat vector of 4-byte integers, is worth the trouble.
- *About 1.3 kB of stack per level of recursion*, on a stack that does not grow (round one). Any
  recursion as deep as the data is still a bug waiting. The new fold runs the 1 000 000 chain on an
  8 MB stack.
- *Cycles leak.* Folding a 10 000-node graph 100 times and dropping it stays flat (15 to 21 MB with
  the new fold, 95 MB with round one's). The same with one mutable cell whose closure refers to the
  cell and to the graph grows by about 2.8 MB per round, to 297 MB; without the cycle, flat again.
  The port has no such cycle. Nothing warns about one: a `serve` loop, all cells and callbacks,
  is the kind of program that makes them (inferred).
- *`Array.nub` on records is quadratic*: 7 µs per element at 1 000, 52 µs at 8 000. Through a `Set`
  it is 0.6 µs throughout. It made one rewrite of a 6 000-node graph take 1.5 s, and is the second such trap in two
  rounds (the first was `List`'s `bind`). On plain integers it is linear, so a small test does not show it.

## 2. Real operations, without STM

`experiments/purescript-purust/migrator/`: about 1 500 lines of PureScript and 266 of Rust, on top of the core.

- **The driver** (`Salmon.Actions.UpDown`) is Haskell's `UpDown`, which has no STM either: one pass,
  `check` then `up`, a failure blocks what depends on it, a cycle is reported blocked, `down` mirrored.
- **The nodes**: directory, file copy with group and mode, generated secret, Debian packages with
  their index and the batching rewrite, the PostgreSQL cluster, database, role and password (with the
  verifier computed on our side and compared by `check`), ownership, admin and user scripts,
  templates and clones. `dynamics`, which has no counterpart, became two plain fields.
- **The program**: `config migrate|template|clone`, `run up|down|tree`, with the JSON of the
  Haskell binary.

### Compared with the Haskell binary

Each binary in a fresh container with its own PostgreSQL 18 and no network, on seven small migration
files (two as superuser, five as owner, one of them reached by three paths). Then crossed: the port
running directives written by the Haskell binary, and the reverse.

| step | both binaries |
|---|---|
| first `run up` | exit 0; same `pg_dump` schema and data, roles, owners, files, groups and modes |
| second `run up` | exit 0; every file is run again (see below), same data |
| a role's password changed by hand | put back; the user can log in with the declared one |
| **a statement that fails in a file** | **exit 0**, the rest of the file and the next ones run |
| a file `psql` cannot open | exit 1, what depends on it is blocked, the rest is applied |
| the server refuses the owner | exit 1, every owner migration blocked |
| `run down` | exit 1: the directories are not empty. The database stays, in both |
| template: build, again, files changed | built and locked; skipped (same oid); rebuilt (new oid) |
| clone: make, again, drop | made with its owner; skipped; dropped |
| clone over a database salmon did not make, up and down | refused, exit 1 |
| template dropped | gone |

All 45 compared files are equal for the port, for the port on Haskell's directives, and for Haskell on the
port's. The five directives are equal as JSON. The reports name the same nodes with the same outcomes
in all 16 steps: in the same order in 10, and in another valid order in the 6 where packages are
batched, because Haskell then orders independent nodes by their hash. The two graphs have the same
43 nodes and 76 edges, by kind.

On a bare Ubuntu image with a network, both installed PostgreSQL and ended with the same schema.

**What this says about `salmon-migrator` itself**, since a comparison shows both sides:

- **It keeps no migration records.** Every `up` runs every file again; files must be idempotent. There was
  therefore no table to compare: the test's own `applied` table shows the re-run.
- **A failing SQL statement is not a failure**: `psql -f` runs without `ON_ERROR_STOP`, the node is
  `Done` and the exit code 0. The port does the same on purpose and prints `psql`'s complaint on
  standard error; the Haskell binary has it inside a report line.
- **A missing edge.** The copy of an admin script is given to the group `postgres` but does not depend
  on the package that creates the group. The one-shot Haskell run installs first only because of how the
  hashes sort. The port's first version, with another order, failed on a bare machine for this reason;
  it now puts the batched packages first, which hides the hole as Haskell does. Under `run serve`,
  which runs independent nodes at once, a bare machine could hit it (inferred). Not fixed here: this
  study changes no Haskell.

### What the port lacks

- `run serve` with all that goes with it (socket, HTTP, supervision, upkeep, following registries), and
  `run dag`. `run tree` prints a flat list of nodes and edges.
- `--conninfo` and `--admin-password-file`: a server reached over a connection string. Such a
  directive is refused.
- Plans, maintenance windows, phases, containment, JSON reports, and the report of each command that was run.
- Generated option help, and the hint a failure gives when `postgres` cannot enter the
  working directory.
- Any test suite. The comparison scripts are the only check.

Written but **not run**: md5 verifiers, passwords that are not ASCII, `Connect` and `Overlay` in a
directive (neither binary's loader makes any). Neither binary was tried on another PostgreSQL or Debian version, or
with real data.

## 3. What the foreign-function layer costs

**In code**: 27 functions, 266 lines of Rust (214 without comments and blanks), for processes, files,
hashes, SCRAM and the clock, and four pinned crates (`base64`, `hmac`, `sha2`, `md-5`). PostgreSQL is reached
as salmon does, through `psql`: no driver was needed or tried. It is ordinary Rust; the binding is a
type signature, and an `Err` becomes an exception PureScript can catch. This was the easy part.

**In time** (measured on 2026-12-23, five loops each, both programs in turns in the same container, load about 10):

| | Haskell | port |
|---|---|---|
| start a process, feed it, collect its output | 0.9 to 1.9 ms | 0.8 to 2.1 ms |
| read a 10-byte file as text | 26 to 35 µs | 7 to 10 µs |
| read a 10 MB file as text | 104 to 131 ms | 3.6 to 4.3 ms |
| call a trivial function | | 3.5 to 3.9 ns, the loop included |

A bash loop starting `true` takes 1.7 to 1.9 ms per process on the same machine: the process is the
cost, the layer is not. The Haskell file figures are for `Data.Text.IO.readFile`, which decodes by the
locale; a `ByteString` read was not measured.

**Whole runs** (measured on 2026-12-23, five each, both in the same container with the same limits, but the five of one and
then the five of the other). "Own peak" is the process without its children.

| | Haskell | port |
|---|---|---|
| binary, stripped, stripped and gzipped | 65.1, 41.1, 9.9 MB | 6.6, 5.6, 2.0 MB |
| shared libraries besides libc | libgmp, libz, libtinfo, libm | libgcc_s |
| second `run up`, 7 files | 1.24 to 1.36 s | 1.20 to 1.32 s |
| own peak of that | 21 MB | 13 MB |
| `run up`, chain of 200 files | 17 to 24 s | 17 to 25 s |
| own peak of that | 27 MB | 17 MB |
| `run tree`, chain of 4 000 files | 0.76 to 0.93 s, 71 MB | 0.33 to 0.47 s, 51 MB |

The Haskell binary contains the whole of `salmon-ops`, `serve` and its web server included, so the size is
not like for like.

**Surprises:**

- **purust accepts programs `purs` rejects.** `DagCompact` compiled and ran under purust with an ST
  region escaping an inferred local type, and an unexported type in an exported one; `purs` refused both.
  Its frontend is a compiler of its own, and here it is the laxer one. Both are fixed, the core runs
  on Node with the same results, and the migrator typechecks with `purs` (it cannot run there: its foreign
  functions exist in Rust only). Without `purs` beside it, code drifts into something only purust compiles.
- **`std::thread` anywhere in a foreign module makes the whole program use atomic reference counts**,
  unless `--single-threaded` is given. It is announced in one line of the build output.
- Every argument is evaluated before the call. Two of the timing loops here measured nothing at
  first, because the work was done before the clock was read.

## Should it go on?

**Not towards salmon.** What this round adds to round one's reasons:

- The memory was the promising part, and it turned out to be the data structure. If graphs of 100 000
  nodes matter, the same fold in Haskell should bring most of it without a second language; that is the
  experiment to run next, in Haskell. The migrator's graph here is 43 nodes, and the
  difference is a few megabytes.
- The migrator is the friendly case. It is sequential, starts processes and renders text. It went quickly because its
  design, its SQL and its edge cases were there to copy, and the Haskell binary was there to compare
  with. What it leaves out is where salmon's difficulty is.
- Two library functions that are quadratic without saying so, a frontend that accepts what it should
  not, leaks through cycles: each was cheap to work around once found, and each was found by measuring, not by
  the compiler.

**Possibly for a small tool that stands alone**: something copied to a machine and run once, where 6 MB against 65
matters and nothing needs `serve`. The migrator is such a tool, and the port would be a fair start. It
would need `--conninfo`, tests, and an owner for its Rust. Two implementations of the same SQL and
guards would then have to be kept equal, which I would not take on for the size alone; a Haskell
build of the migrator without `serve` (the `http-server` flag exists, and round one found it does
not compile) should be measured first.

## What was run, and what was not

**Run:** purust 1.0.0, the same pinned release as round one, in a rootless container without credentials or home; its
output built with cargo for x86_64 glibc; the memory and fold tables and their digests (again on 2026-12-24, with
Haskell in the same image); the migrator comparison
in disposable containers with throwaway data; `purs` 0.15.17 on both, and the core on Node. The rest ran on a
shared machine, with a load average between 8 and 24.

**Not run:** aarch64 and static builds of the migrator (round one did both for the core); purust
from source or at a newer commit; a memory-optimised Haskell fold; `leak` and the migrator again on the idle machine; `run serve` in any form; anything
outside containers. The experiment's `haskell-ref/` program gained `mem` and `ffi` commands; no salmon
package was changed.
