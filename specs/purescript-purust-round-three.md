# Study, round three: purust 1.1.0 and 1.2.0, and the code as first written

Status: an experiment, done on 2026-12-26 and 27. Nothing here changes salmon, and no rewrite of salmon in
PureScript is planned (the owner's decision after round one). The code and the steps are in
`experiments/purescript-purust/`, outside `cabal.project` and every default build. The raw rows are in its
`bench/results/round-three/`.

Rounds one and two (`specs/purescript-purust-study.md`, `specs/purescript-purust-round-two.md`) measured purust 1.0.0
and reported some defects: two library functions that became quadratic, a string `Ref` that made the fold slower, a
stack that overflowed on long chains, a type checker that accepted what `purs` rejects. purust's author released
1.1.0 and 1.2.0 since, and suggested this re-run. The release notes of 1.2.0 are treated as claims to check.

Everything below was **measured** here unless it says **read** or **inferred**.

## Short answers

1. **The two quadratic functions are linear in 1.2.0, and our two workarounds are no longer needed.** The code as first
   written now takes the same time as the code with the workarounds. In 1.1.0 it was still quadratic.
2. **1.2.0 is faster than 1.1.0 on the code written as in Haskell** (round one's fold: up to 1.17 times, or level; with
   short `Ref`s: 1.02 to 1.60 times), **and slightly slower on the code written for purust** (round two's fold: 1 to 6%
   slower, 2 to 10% with `Lazy`). Memory is within 5%, mostly the same.
3. **Against Haskell, one core each**: the transcription of salmon's fold is 1.0 to 1.9 times as fast as salmon's at
   up to 100 000 nodes, on graphs where that takes over a second, and 2.3 times at a million. On short chains, and with 10% declared twice, the two are
   within 11% of each other either way.
4. **A chain of 1 000 000 nodes now folds on the default stack**, in 1.1.0 already.
5. **The type checker now finds the errors it missed, but 1.2.0 also rejects a correct program**: ours. Round two's
   fold did not compile until a type variable was renamed. This is a regression, with a ten-line example below.
6. **Compiling after an edit is quicker**: 24.6 s for a release build (30.3 in 1.1.0), 3.1 s with `--dev` (5.5). The new
   daemon makes a build with nothing to do instant and changes little else.
7. **A server in one static binary now works**: HTTP/1.1 on a Unix socket, over TCP and over TLS without OpenSSL, and
   signals, in 2.8 MB. **But piping a large request body to the response sometimes sends its beginning twice**, a silent
   corruption.

## How it was measured

One container image holds salmon's Haskell fold and the ports compiled by purust 1.1.0 and by 1.2.0, each with the library
ports its release records. 1.1.0 had never been measured properly, so it was run in the same series and not copied from
somewhere. Every program ran with the same limits (4 CPUs, 8 GB, no swap, no network, nothing
mounted) and, new in this round, **pinned to one and the same CPU core**. One process ran at a time; the programs took turns on
each graph, five rounds, each starting with another program. Intel Xeon E5-1410 v2 at 2.8 GHz, 94 GB, Linux 7.0, otherwise
nearly idle (it also serves a few small web pages): the load average before a run was 0.95 to 1.3, which is the measurement itself. No
run was dropped, none failed in the tables, none was throttled, and all programs gave equal results on every graph (digests).

Haskell: GHC 9.10.3, `-O1`, as in the earlier rounds and from the same source. purust: its release profile, rustc 1.100.1.
The purust binaries were checked against the published SHA-256 sums, and `gh attestation verify` confirmed that 1.2.0 was built
by its repository's workflow from commit `8a84f0e` (1.1.0: `086b0d4`).

**On several cores there is nothing to compare.** 1.1.0 brought automatic parallel loops, but none started here: the programs
had two threads, the initial one and the one that does the work, also when they were not pinned. So there is no second table.

**1.0.0 figures come from the series of 2026-12-24**, on the same machine and with the same limits, but not pinned. Haskell's own times in
that series are up to 14% above today's, and 48% at one size, so read differences of that size between 1.0.0 and 1.1.0 as nothing.

## The main table: one core, fold time in seconds

The median of five; the full ranges are in the raw rows and are within 3% of the median but for 13 of the 185 cells, mostly the shortest runs. "Haskell / 1.2.0" is above 1
where purust is faster.

**Round one's fold**, a transcription of salmon's:

| shape | nodes | 1.0.0 (24 December) | 1.1.0 | **1.2.0** | Haskell | 1.1.0 / 1.2.0 | Haskell / 1.2.0 |
|---|---|---|---|---|---|---|---|
| chain | 100 000 | 1.86 | 1.59 | **1.39** | 2.11 | 1.14 | 1.51 |
| fan | 100 000 | 1.58 | 1.49 | **1.36** | 2.52 | 1.10 | 1.86 |
| tree2 | 100 000 | 2.02 | 1.61 | **1.40** | 2.22 | 1.15 | 1.59 |
| tree2 | 1 000 000 | 19.1 | 17.8 | **15.3** | 34.9 | 1.17 | 2.29 |
| diamonds2 | 100 000 | 2.73 | 2.14 | **1.91** | 3.06 | 1.12 | 1.61 |
| layered8x2 | 100 000 | 3.93 | 3.19 | **2.95** | 4.06 | 1.08 | 1.38 |
| random8x3 | 100 000 | 7.08 | 5.94 | **5.78** | 6.75 | 1.03 | 1.17 |
| random8x3, 10% declared twice | 30 001 | 3.76 | 3.43 | **3.46** | 3.58 | 0.99 | 1.03 |
| dense32 | 3 201 | 11.1 | 10.5 | **10.5** | 10.8 | 1.00 | 1.03 |
| chain | 1 000 000 | overflows its stack | 17.0 | **14.7** | 33.8 | 1.16 | 2.31 |

**Round one's fold with short `Ref`s** (11 characters in place of the whole key). In 1.0.0 this was up to 1.9 times slower than the
row above it, for no reason we had found:

| shape | nodes | 1.0.0 (24 December) | 1.1.0 | **1.2.0** | Haskell | 1.1.0 / 1.2.0 | Haskell / 1.2.0 |
|---|---|---|---|---|---|---|---|
| chain | 100 000 | 3.09 | 2.29 | **1.62** | 2.11 | 1.42 | 1.30 |
| fan | 100 000 | 2.18 | 2.04 | **1.68** | 2.52 | 1.22 | 1.51 |
| tree2 | 100 000 | 2.82 | 2.17 | **1.53** | 2.22 | 1.42 | 1.45 |
| tree2 | 1 000 000 | 36.5 | 29.2 | **18.2** | 34.9 | 1.60 | 1.92 |
| diamonds2 | 100 000 | 3.65 | 3.02 | **2.19** | 3.06 | 1.38 | 1.40 |
| layered8x2 | 100 000 | 5.24 | 4.23 | **3.23** | 4.06 | 1.31 | 1.25 |
| random8x3 | 100 000 | 9.23 | 7.61 | **6.20** | 6.75 | 1.23 | 1.09 |
| random8x3, 10% declared twice | 30 001 | 4.24 | 3.79 | **3.56** | 3.58 | 1.07 | 1.01 |
| dense32 | 3 201 | 11.3 | 10.7 | **10.6** | 10.8 | 1.02 | 1.03 |
| chain | 1 000 000 | overflows its stack | 30.4 | **19.1** | 33.8 | 1.59 | 1.78 |

It is faster in every row than in 1.1.0, by up to 1.6 times; the release says "up to 2.1x faster on real DAG folds with
compact `Ref`", which we did not reach, though the author may have measured another program. It is
still slower than the same fold with the long `Ref`s, by 1 to 30%. Why was not looked into.

**Round two's fold** (numbered nodes in flat arrays, `Later`). The Haskell column is still salmon's ordinary fold: this compares
two designs, not two compilers.

| shape | nodes | 1.0.0 (24 December) | 1.1.0 | **1.2.0** | Haskell | 1.1.0 / 1.2.0 | Haskell / 1.2.0 |
|---|---|---|---|---|---|---|---|
| chain | 100 000 | 0.75 | 0.54 | **0.56** | 2.11 | 0.96 | 3.73 |
| fan | 100 000 | 0.57 | 0.43 | **0.45** | 2.52 | 0.96 | 5.66 |
| tree2 | 100 000 | 0.99 | 0.54 | **0.57** | 2.22 | 0.95 | 3.89 |
| tree2 | 1 000 000 | 6.81 | 5.46 | **5.68** | 34.9 | 0.96 | 6.15 |
| diamonds2 | 100 000 | 1.08 | 0.86 | **0.89** | 3.06 | 0.96 | 3.43 |
| layered8x2 | 100 000 | 2.30 | 1.68 | **1.73** | 4.06 | 0.97 | 2.34 |
| random8x3 | 100 000 | 4.23 | 3.67 | **3.72** | 6.75 | 0.99 | 1.82 |
| random8x3, 10% declared twice | 30 001 | 3.01 | 2.38 | **2.43** | 3.58 | 0.98 | 1.47 |
| dense32 | 3 201 | 8.31 | 7.22 | **7.35** | 10.8 | 0.98 | 1.47 |
| chain | 1 000 000 | 6.81 | 5.37 | **5.67** | 33.8 | 0.95 | 5.96 |

**This one got slower from 1.1.0 to 1.2.0**: by 1 to 6%, in both the `mem` and the `fold` series, in every row. With the `Lazy` evaluation monad
it is 2 to 10% slower. The differences are small, but larger than the spread of the runs.

Haskell's other settings, as in round two: a 64 MB nursery (`-A64m`) takes 13 to 19% off the time on the four with little sharing (28.8 s for the chain
of 1 000 000, 29.9 s for `tree2`) and adds 1 to 19% on the three with most sharing; the compacting collector takes 1.3 to 1.65 times as long.

### Small graphs, and the whole program

The `fold` command also checks its result. Its fold times agree with the above; the sizes the tables above leave out:

Round one's fold:

| shape | nodes | 1.0.0 (24 December) | 1.1.0 | **1.2.0** | Haskell | 1.1.0 / 1.2.0 | Haskell / 1.2.0 |
|---|---|---|---|---|---|---|---|
| chain | 1 000 | 0.017 | 0.011 | **0.010** | 0.009 | 1.11 | 0.89 |
| chain | 10 000 | 0.17 | 0.14 | **0.12** | 0.12 | 1.14 | 0.95 |
| dense32 | 161 | 0.29 | 0.26 | **0.26** | 0.32 | 1.00 | 1.27 |
| random8x3, 10% declared twice | 4 001 | 0.40 | 0.36 | **0.36** | 0.37 | 0.99 | 1.04 |
| random8x3, 10% declared twice | 8 001 | 0.89 | 0.82 | **0.82** | 0.79 | 1.00 | 0.95 |
| random8x3, 10% declared twice | 16 001 | 2.12 | 1.70 | **1.72** | 1.59 | 0.99 | 0.93 |

Round two's:

| shape | nodes | 1.0.0 (24 December) | 1.1.0 | **1.2.0** | Haskell | 1.1.0 / 1.2.0 | Haskell / 1.2.0 |
|---|---|---|---|---|---|---|---|
| chain | 1 000 | 0.008 | 0.005 | **0.006** | 0.009 | 0.94 | 1.65 |
| chain | 10 000 | 0.070 | 0.051 | **0.053** | 0.12 | 0.95 | 2.20 |
| dense32 | 161 | 0.20 | 0.17 | **0.17** | 0.32 | 0.98 | 1.90 |
| random8x3, 10% declared twice | 4 001 | 0.29 | 0.25 | **0.25** | 0.37 | 0.97 | 1.48 |
| random8x3, 10% declared twice | 8 001 | 0.70 | 0.57 | **0.59** | 0.79 | 0.98 | 1.34 |
| random8x3, 10% declared twice | 16 001 | 1.36 | 1.20 | **1.23** | 1.59 | 0.98 | 1.30 |

### Memory

Peak resident set of a process that folds and does nothing else, in MB:

| shape | nodes | Haskell | round one, 1.1.0 | round one, 1.2.0 | new `Ref`, 1.1.0 | new `Ref`, 1.2.0 | round two, `Lazy`, 1.1.0 | round two, `Lazy`, 1.2.0 | round two, 1.1.0 | round two, 1.2.0 |
|---|---|---|---|---|---|---|---|---|---|---|
| chain | 100 000 | 208 | 368 | 370 | 360 | 360 | 92 | 91 | 43 | 42 |
| fan | 100 000 | 233 | 264 | 263 | 258 | 258 | 93 | 93 | 85 | 84 |
| tree2 | 100 000 | 225 | 263 | 268 | 251 | 257 | 69 | 68 | 41 | 40 |
| tree2 | 1 000 000 | 2127 | 2551 | 2609 | 2429 | 2487 | 549 | 548 | 267 | 266 |
| diamonds2 | 100 000 | 301 | 409 | 416 | 392 | 397 | 132 | 132 | 53 | 52 |
| layered8x2 | 100 000 | 417 | 513 | 525 | 481 | 494 | 213 | 213 | 45 | 44 |
| random8x3 | 100 000 | 925 | 885 | 891 | 820 | 826 | 429 | 429 | 55 | 52 |
| random8x3, 10% declared twice | 30 001 | 595 | 469 | 469 | 424 | 425 | 164 | 161 | 39 | 39 |
| dense32 | 3 201 | 2158 | 2151 | 2153 | 1977 | 1989 | 1441 | 1441 | 17 | 16 |
| chain | 1 000 000 | 2128 | 3600 | 3626 | 3511 | 3536 | 787 | 786 | 267 | 266 |

1.1.0 brought round one's fold down by 0 to 19% from 1.0.0; 1.2.0 is the same or up to 3% above it.

### Start and size

Starting takes 4.7 ms with either purust and 5.1 ms with Haskell, `/bin/true` in the same loop 2.6 ms (`taskset`, which pins them, is in all of these).
Stripped binaries shrank: round one's port 3.44 to 2.80 MB from 1.1.0 to 1.2.0, round two's 5.19 to 3.97, the migrator
9.55 to 8.68. In 1.0.0 the first two were 3.60 and 5.58. Haskell's is 18.7 MB and contains all of `salmon-ops`.

## The code as first written

Two workarounds are in the port. Both were taken out by patches (`bench/*as-first-written.patch`), and both forms were measured in the
same series, kept apart.

**`List`'s `bind`.** The conflict list was first a `do` block in `List`, as the Haskell comprehension is, and became a fold because it
was quadratic. That first version was never committed: this is a reconstruction from the Haskell. Fold time on graphs with 10% of the nodes declared twice:

| nodes | Haskell | workaround, 1.1.0 | **as first written, 1.1.0** | workaround, 1.2.0 | **as first written, 1.2.0** |
|---|---|---|---|---|---|
| 4 001 | 0.38 s | 0.36 s | 0.63 s | 0.36 s | 0.36 s |
| 8 001 | 0.79 s | 0.82 s | 1.89 s | 0.82 s | 0.82 s |
| 16 001 | 1.61 s | 1.71 s | 6.12 s | 1.72 s | 1.71 s |
| 30 001 | 3.58 s | 3.35 s | 21.7 s | 3.38 s | 3.37 s |

**`Array.nub` on records** (`nubBy` underneath). On its own, milliseconds to drop the duplicates of N two-field records, all different. Haskell's
counterpart is `nubOrd` on a list:

| N | Haskell `nubOrd` | Haskell `Set` | `Array.nub`, 1.1.0 | **`Array.nub`, 1.2.0** | `Set`, 1.1.0 | `Set`, 1.2.0 |
|---|---|---|---|---|---|---|
| 1 000 | 0.65 | 0.22 | 7.04 | 0.25 | 0.19 | 0.18 |
| 2 000 | 1.36 | 0.50 | 37.69 | 0.66 | 0.62 | 0.61 |
| 4 000 | 2.25 | 1.33 | 195 | 0.88 | 0.72 | 0.70 |
| 8 000 | 3.51 | 1.16 | 440 | 1.71 | 1.39 | 1.36 |
| 16 000 | 8.05 | 2.19 | 1773 | 3.45 | 2.67 | 2.62 |

And in the program where it was found, the migrator's `run tree` on a chain of N files, whole process (purust against itself: the Haskell
migrator was not built for this):

| files | workaround, 1.1.0 | **as first written, 1.1.0** | workaround, 1.2.0 | **as first written, 1.2.0** |
|---|---|---|---|---|
| 1 000 | 0.075 s | 0.42 s | 0.077 s | 0.077 s |
| 2 000 | 0.14 s | 1.63 s | 0.14 s | 0.15 s |
| 4 000 | 0.28 s | 5.88 s | 0.29 s | 0.29 s |

So **both workarounds can go with 1.2.0**. They also cost nothing, so the sources keep them, which keeps the port usable with an older purust.
The release claims 330 times for 8 000 records on the author's machine; it is 257 times here (440 to 1.7 ms).

**What still has to be written for purust**: the lazy tail in place of the library's `Cofree`, 64-bit arithmetic
as foreign functions, and round two's flat arrays and own stack for memory. None of these is a defect that a release was to fix.

## Deep chains

| | 1.0.0 (24 December) | 1.1.0 | 1.2.0 | Haskell |
|---|---|---|---|---|
| deepest chain that round one's fold finished, default settings | 700 000 (850 000 overflows) | 1 000 000 (2 000 000 overflows) | 1 000 000 (2 000 000 overflows) | 2 000 000 (5 000 000: out of memory at 8 GB) |
| time and peak of the fold alone at 1 000 000 | | 17.0 s, 3 600 MB | 14.7 s, 3 626 MB | 33.8 s, 2 128 MB |
| the same on an 8 MB stack, what an ordinary thread gets | 4 000 (6 000 overflows) | 8 000 (12 000 overflows) | 8 000 (12 000 overflows) | |
| round two's fold, 5 000 000 nodes | 38.5 s, 1 323 MB | 31.4 s, 1 445 MB | 32.4 s, 1 445 MB | |

The rows at 1 000 000 are five runs, the others one run of each size. The gain is a smaller stack frame, from 1.1.0 on; the stack is still 1 GiB and still does not
grow, so recursion as deep as the data remains a limit, only further away. The documentation now says so, and how to change it (read).

## What the type checker accepts

Sixteen small programs (`probes/typecheck/`) and altered copies of round two's fold, through `purs` 0.15.17, which is the reference, and both purusts:

| case | `purs` | 1.1.0 | 1.2.0 |
|---|---|---|---|
| `dagcompact-Adjacency-not-exported` | TransitiveExportError | accepted | TransitiveExportError |
| `dagcompact-Conflict-not-exported` | TransitiveExportError | accepted | TransitiveExportError |
| `dagcompact-among-inferred` | accepted | accepted | accepted |
| `dagcompact-as-in-round-two` | accepted | accepted | TypesDoNotUnify |
| `dagcompact-eachEdge-inferred` | accepted | accepted | accepted |
| `dagcompact-growTo-inferred` | EscapedSkolem | accepted | EscapedSkolem |
| `dagcompact-pack-inferred` | accepted | accepted | accepted |
| `dagcompact-unchanged` | accepted | accepted | accepted |
| `export-class` | TransitiveExportError | accepted | TransitiveExportError |
| `export-constructor` | TransitiveExportError | accepted | TransitiveExportError |
| `export-dctor` | TransitiveDctorExportError | accepted | accepted |
| `export-superclass` | TransitiveExportError | accepted | TransitiveExportError |
| `export-synonym` | TransitiveExportError | accepted | TransitiveExportError |
| `export-value` | TransitiveExportError | accepted | TransitiveExportError |
| `skolem-let` | TypesDoNotUnify | accepted | EscapedSkolem |
| `skolem-local` | EscapedSkolem | accepted | EscapedSkolem |
| `skolem-strun` | EscapedSkolem MissingTypeDeclaration | accepted | EscapedSkolem |
| `valid-opaque` | accepted | accepted | accepted |
| `valid-other-name` | accepted | accepted | accepted |
| `valid-rank2` | accepted | accepted | accepted |
| `valid-rankn` | accepted | accepted | accepted |
| `valid-same-name` | accepted | accepted | TypesDoNotUnify |
| `valid-same-name-let` | accepted | TypesDoNotUnify | TypesDoNotUnify |
| `valid-same-name-small` | accepted | TypesDoNotUnify | TypesDoNotUnify |

- **The two missing checks are there.** 1.1.0 accepted every wrong program in the table; 1.2.0 rejects those with an escaped type
  variable and those that export something of a hidden type.
- **Still missing: `TransitiveDctorExportError`**, exporting only some constructors of a type. The release does not claim it.
- **New: 1.2.0 rejects correct code.** When a function's signature names a type variable `r`, and its body uses that `r` in an annotation inside
  `ST.run`, whose own type also calls its variable `r`, purust takes the two for one:

  ```purescript
  module Main (main, pick) where

  import Prelude

  import Control.Monad.ST as ST
  import Control.Monad.ST.Ref as STRef
  import Data.Array as Array
  import Effect (Effect)

  pick :: forall r. Array r -> Int
  pick xs = ST.run do
    cell <- STRef.new (xs :: Array r)
    Array.length <$> STRef.read cell

  main :: Effect Unit
  main = pure unit
  ```

  `purs` and purust 1.1.0 accept it; 1.2.0 says `TypesDoNotUnify`. With `a` in place of `r` in `pick`, all three accept it. `r` is the
  usual name for a row, and `ST` code is common, so this is easy to meet: it stopped `DagCompact.purs`, which 1.0.0 and 1.1.0 compiled. The row there is now called
  `e`. The same confusion without `ST` (`valid-same-name-small`) already existed in 1.1.0.

## Compiling after an edit

Round two's port, seconds from one changed line to a binary, the median of five, the modes in turns, 4 CPUs. "Main" changes a string in the
last module, "Dag" rewrites one function in a module that others use, and "cold" starts without any output but with the crates downloaded.

| | cold | Main | Dag | nothing changed |
|---|---|---|---|---|
| 1.1.0, release | 73.2 | 30.3 | 32.0 | 1.6 |
| **1.2.0, release** | 65.0 | 24.6 | 27.1 | 0.45 |
| 1.1.0, `--dev` | 30.4 | 5.5 | 2.9 | 1.2 |
| **1.2.0, `--dev`** | 27.2 | 3.1 | 1.9 | 0.50 |
| 1.2.0, `--dev --daemon` | 27.8 | 3.2 | 2.3 | 0.02 |
| 1.2.0, release, `--daemon` | 66.0 | 24.8 | 27.7 | 0.02 |
| Haskell, `-O1` | | 4.3 | | 0.41 |
| Haskell, `-O0` | | 3.0 | | 0.28 |

- `--dev` is what an edit loop needs, and there it is now about where GHC is. The Haskell rows rebuild the reference program's one
  module and link it, its libraries being built, so compare them with "Main" only, and loosely.
- **The daemon helps only when nothing changed**: after an edit cargo and rustc take the time, and they run as before. It may
  do more on a project with many modules; this one is small.
- `--dev` binaries were not timed. They are 11.6 MB against 4.9 (neither stripped) and gave the same result on one fold.

**`--locked` works**: without a `Cargo.lock`, or with one that does not fit, 1.2.0 stops and says why; with the right one it builds and leaves
it alone. 1.1.0 ignored the flag without a word.

## A server in one static binary

Round one found that `salmon run serve` could not be ported: HTTP without framing, no Unix sockets, no signals, TLS through the system's
OpenSSL. `probes/serve/` is a small HTTP server in PureScript, linked statically with musl and run with no network. Functional checks only,
nothing was timed (`serve.txt`):

- One static binary, 2.8 MB, with `rustls` and `ring` and no OpenSSL.
- `curl` is served over a Unix socket, TCP, and TLS 1.2 and 1.3; it refuses the certificate when it does not know the authority.
- An answer without a length goes out chunked; five requests use one connection; 100 requests, 20 at a time, all succeed.
- SIGHUP reaches the program and it goes on; SIGTERM closes it with exit code 0, and the socket file is gone.
- **Piping the request into the response sometimes sends the beginning of the body twice.** The handler is
  `Stream.pipe (IM.toReadable req) (OM.toWriteable (ServerResponse.toOutgoingMessage res))`, the usual echo. Over TCP, 0 of 50
  bodies came back altered at 1, 60 and 200 kB each, 2 of 50 at 1 MB and 5 of 50 at 5 MB; at 20 MB, 10 of the 12 single posts without
  `Expect: 100-continue` in two runs of the checks (the raw output is of the second) came back longer than they were sent, over all three transports. In the
  two that were taken apart, the first 16.0 and 10.1 million bytes came first, and then the whole body.
  Reading `purust-node-streams` suggests why (inferred): `push` both stores the bytes and hands them to the listeners, and `pipe` later
  replays what is stored. Bytes that arrive between the two go out twice. Not checked with 1.1.0.

## The release's claims

| claim of 1.2.0 | here |
|---|---|
| recursive list `bind` is linear | **holds** |
| `Array.nubBy` is linear, 330 times faster on 8 000 records | **holds**; 257 times here |
| up to 2.1 times faster on DAG folds with a compact `Ref` | **partly**: 1.02 to 1.60 times on ours; the fold that uses little memory is 1 to 6% slower |
| `EscapedSkolem` as in `purs` | **partly**: found where `purs` rejects, but correct programs are now rejected too |
| `TransitiveExportError` as in `purs` | **holds** |
| `--locked` | **holds** |
| a build daemon | **works**; no gain here after an edit |
| `rustls`, static musl builds | **holds** |
| HTTP/1.1 framing and keep-alive | **holds** as far as tried, but for the piped body above |
| Unix sockets, signals | **holds** for what the probe does |
| documentation of cycles and stacks | **there**, and it is what we see: a graph with reference cycles still leaks (21 to 308 MB over 100 folds), one without does not |

The compiler itself went from 517 to 369 MB.

## What was not tested

- `run up` and `run down` of the migrator against PostgreSQL with 1.1.0 or 1.2.0: only `run tree`, whose output was the same with both.
- The Haskell migrator beside `run tree`.
- Several cores: nothing ran in parallel (above). `Aff` fibers were not tried again.
- arm64 and macOS binaries, and building purust from its source.
- The speed of the server, its behaviour under hostile input, or for longer than a few seconds.
- Whether another allocator or other build settings would change the figures.
- Which change made round two's fold slower, and why the short `Ref` still costs more than the long one.

## What this changes

Nothing for salmon. Of the reasons in round one against a rewrite, the stack at a million nodes, the missing server parts and the slow list
functions are gone or nearly so. The others were about the work and the libraries, and stay. The findings for purust's author are the
wrongly rejected programs, the doubled bytes and the small slowdown of the flat-array fold.
