# Study, round four: purust 1.3.1, and what round three reported

Status: an experiment, done on 2026-12-27. Nothing here changes salmon, and no rewrite of salmon in PureScript is planned
(the owner's decision after round one). The code and the steps are in `experiments/purescript-purust/`, outside
`cabal.project` and every default build. The raw rows are in its `bench/results/round-four/`.

Round three (`specs/purescript-purust-round-three.md`) reported four things to purust's author: a server that sometimes sends the
beginning of a request body twice, a correct program rejected with `TypesDoNotUnify`, a fold on flat arrays that got a
little slower, and a missing `TransitiveDctorExportError`. The author released 1.3.0 and then 1.3.1 and asked for another run. This one has 1.2.0 and 1.3.1 beside
Haskell. 1.3.0 was not run. The release notes are treated as claims to check.

Everything below was **measured** here unless it says **read** or **inferred**.

## Short answers

| round three's report | in 1.3.1 | |
|---|---|---|
| a piped request body comes back with its beginning twice | **fixed** | 0 of 951 bodies altered over TCP, TLS and a Unix socket; 1.2.0, same checks: 97 of 951 |
| a correct program rejected, `TypesDoNotUnify` | **fixed** | all three small programs and round two's `DagCompact` with its first variable name compile |
| the flat-array fold 1 to 6% slower than in 1.1.0 | **mostly fixed** | 2 to 8% faster than 1.1.0 on seven graphs of ten; still 6% slower on `tree2` of a million, 2% on `fan` and `dense32` |
| `TransitiveDctorExportError` | **fixed** | |

1. **Speed otherwise hardly changed.** The code written as in Haskell runs as in 1.2.0, or up to 5% faster with short `Ref`s; the flat-array fold is up
   to 14% faster than in 1.2.0. Memory is the same.
2. **Against Haskell, one core each**, the picture is round three's: the transcription of salmon's fold is 1.0 to 1.9 times as fast as salmon's at up to 100 000
   nodes, and 2.3 times at a million.
3. **A release build after an edit takes 11% less time** (22.0 s, from 24.6). `--dev` did not change.
4. **Two small regressions**: checking the result of the flat-array fold on `tree2` of a million nodes, so that the whole run takes 6% longer (24.8 s, from 23.4), and a program that
   overflows its stack holds 14% more memory when it dies.
5. **One small difference with `purs` left, not new**: a value that leaves its `ST.run` is rejected even when nothing uses it.

## How it was measured

As in round three, with the same scripts. One container image holds salmon's Haskell fold and the ports compiled by each purust, each with the library ports its
release records (`bench/pins.mjs` moves them, also for the server probe, whose manifest now has 1.3.1's). Every program ran with the same limits (4 CPUs, 8 GB, no swap, no network,
nothing mounted), **pinned to one and the same CPU core**. One process ran at a time; the programs took turns on each graph, five rounds, each starting with another program. A rented
8-core server, Intel Xeon E5-1410 v2 at 2.8 GHz, 94 GB, Linux 7.0, otherwise nearly idle (it also serves a few small web pages): the load average before a run was 1.0 to 1.23, which is the measurement itself.
No run was dropped, none failed in the tables, none was throttled, and all programs gave equal results on every graph (digests).

Haskell: GHC 9.10.3, `-O1`. salmon's fold is the same source as in round three. purust: its release profile, rustc 1.100.1. The three purust binaries (1.1.0 is here for two questions
only) were checked against the published SHA-256 sums, and `gh attestation verify` confirmed for each that its repository's workflow built it from its tag (1.3.1: commit `05164f3`), before
any of them was started.

The `tree` step failed at first, on a mistake in our script, and was run again after the others, on the same image. `dedup` was noisy and was repeated
with 15 runs; both sets of rows are kept.

## 1. The request body sent twice

`probes/serve/` answers a `POST` with `Stream.pipe (request) (response)`. The number of bodies that did not come back as sent:

| | 1.2.0, TCP | 1.2.0, TLS | 1.2.0, Unix | **1.3.1, all three** |
|---|---|---|---|---|
| 1, 60 and 200 kB, 50 posts each | 0 | 0 | 0 | **0** |
| 1 MB, 50 posts | 0 | 0 | 3 | **0** |
| 5 MB, 50 posts | 2 | 29 | 1 | **0** |
| 20 MB with `Content-Length`, 12 posts | 5 | 12 | 4 | **0** |
| 20 MB, chunked, 12 posts | 9 | 12 | 10 | **0** |
| 2 MB at 1 MB/s, 3 posts | 3 | 3 | 3 | **0** |
| 2 MB, 40 posts, 8 at a time | 0 | 1 | 0 | **0** |

- **Fixed**: 0 of 951, where 1.2.0 altered 97 of the same 951. The bug is a race, so this is strong evidence and not a proof.
- The two last rows are new. **A slow sender is the reliable way to see the bug in 1.2.0**, nine times out of nine
  (`curl --limit-rate 1M`). Round three saw 2 and 5 of 50 at 1 and 5 MB over TCP; the exact numbers move from run to run.
- **1.1.0, never checked before, does not have this bug but a plainer one**: over TCP every body above one read of the socket came back
  cut, 65 382 bytes of 20 MB, and over TLS 16 230. It decodes no chunked request, closes the connection after each answer, refuses TLS 1.3, and says "listening" on a Unix socket that it does not open. It
  needs the system's OpenSSL. All of that was gone in 1.2.0, so the doubling came with the server that reads whole bodies.
- Everything else the probe checks still works in 1.3.1: one static binary of 2.8 MB, chunked answers, five requests on one connection, 100 requests, 20 at a time, TLS 1.2 and 1.3, signals.

## 2 and 4. What the type checker accepts

The programs of `probes/typecheck/`, six more than in round three, and altered copies of round two's fold: 30 cases. In 21, `purs` 0.15.17, 1.2.0 and 1.3.1 say the
same. The others:

| case | `purs` | 1.1.0 | 1.2.0 | **1.3.1** |
|---|---|---|---|---|
| `dagcompact-as-in-round-two` | accepted | accepted | TypesDoNotUnify | accepted |
| `export-dctor` | TransitiveDctorExportError | accepted | accepted | TransitiveDctorExportError |
| `skolem-let` | TypesDoNotUnify | accepted | EscapedSkolem | EscapedSkolem |
| `skolem-same-name` | TypesDoNotUnify | accepted | TypesDoNotUnify | EscapedSkolem |
| `skolem-strun` | EscapedSkolem MissingTypeDeclaration | accepted | EscapedSkolem | EscapedSkolem |
| `valid-region-unused` | accepted | accepted | EscapedSkolem | EscapedSkolem |
| `valid-same-name` | accepted | accepted | TypesDoNotUnify | accepted |
| `valid-same-name-let` | accepted | TypesDoNotUnify | TypesDoNotUnify | accepted |
| `valid-same-name-small` | accepted | TypesDoNotUnify | TypesDoNotUnify | accepted |

- **The correct programs compile again**, with 1.3.1, and `dagcompact-as-in-round-two` is our own fold with its row variable called `r`, as it was first written.
  The two smaller ones never compiled with 1.1.0 or 1.2.0. The port keeps the other name, so that 1.2.0 can still compile it.
- **`TransitiveDctorExportError` is there.** Exporting all the constructors, or none, is still accepted.
- **The fix did not go too far**, as far as we tried: with the outer variable also called `r`, a region that escapes is still rejected (`skolem-same-name`), and so is the outer `r`
  where the inner one is wanted (`mixed-same-name`). An annotation with its own `forall r` is accepted (`valid-annotated-forall`).
- **Where 1.3.1 and `purs` still differ**: `valid-region-unused`, where `ST.run (STRef.new n)` is given a name that nothing uses. `purs` complains only at a use, purust at the
  definition. 1.2.0 did the same. No sensible program needs this. In `skolem-let`, `skolem-same-name` and `skolem-strun`
  both reject, with other error codes.

## 3. The fold on flat arrays

A series of its own with 1.1.0 in it, since "slower" was against that. Seconds, the median of five:

| shape | nodes | 1.1.0 | 1.2.0 | **1.3.1** | 1.2.0 / 1.1.0 | 1.3.1 / 1.1.0 | 1.2.0 / 1.3.1 |
|---|---|---|---|---|---|---|---|
| chain | 100 000 | 0.55 | 0.57 | **0.50** | 1.04 | 0.92 | 1.12 |
| fan | 100 000 | 0.43 | 0.45 | **0.44** | 1.03 | 1.02 | 1.01 |
| tree2 | 100 000 | 0.55 | 0.57 | **0.53** | 1.05 | 0.97 | 1.09 |
| tree2 | 1 000 000 | 5.43 | 5.75 | **5.77** | 1.06 | 1.06 | 1.00 |
| diamonds2 | 100 000 | 0.85 | 0.89 | **0.81** | 1.04 | 0.95 | 1.10 |
| layered8x2 | 100 000 | 1.68 | 1.75 | **1.63** | 1.04 | 0.97 | 1.07 |
| random8x3 | 100 000 | 3.69 | 3.74 | **3.56** | 1.01 | 0.97 | 1.05 |
| random8x3, 10% declared twice | 30 001 | 2.38 | 2.45 | **2.33** | 1.03 | 0.98 | 1.05 |
| dense32 | 3 201 | 7.21 | 7.38 | **7.32** | 1.02 | 1.02 | 1.01 |
| chain | 1 000 000 | 5.37 | 5.67 | **5.00** | 1.05 | 0.93 | 1.13 |

- **The slowdown is undone on seven graphs of ten, and more**: 2 to 8% faster than 1.1.0. The largest gains are on chains.
- **Not on `tree2` of a million nodes**, which is as slow as with 1.2.0: 5.73 to 5.82 s, where 1.1.0 takes 5.39 to 5.47. The same program at 100 000 nodes is faster. In the `fold`
  series it takes 5.46 s (5.39 to 5.53) in place of 5.76, so this graph may depend on how the memory happens to be laid out (inferred).
- `fan` and `dense32` are 2% slower than with 1.1.0. For `fan` that is about the spread of the runs.
- With the `Lazy` monad, 1.3.1 is 1 to 4% faster than 1.1.0 on eight of ten, and 2 to 3% slower on `fan` and `dense32`.

## The main table: one core, fold time in seconds

The median of five. The full ranges are in the raw rows; 157 of the 185 cells stay within 3% of the median, and 15 of the others are runs under a second (the widest: 0.60 s, once 1.02). "Haskell / 1.3.1" is
above 1 where purust is faster.

**Round one's fold**, a transcription of salmon's:

| shape | nodes | 1.2.0 | **1.3.1** | Haskell | 1.2.0 / 1.3.1 | Haskell / 1.3.1 |
|---|---|---|---|---|---|---|
| chain | 100 000 | 1.39 | **1.38** | 2.11 | 1.01 | 1.53 |
| fan | 100 000 | 1.36 | **1.36** | 2.53 | 1.00 | 1.86 |
| tree2 | 100 000 | 1.39 | **1.40** | 2.22 | 1.00 | 1.58 |
| tree2 | 1 000 000 | 15.1 | **15.2** | 34.9 | 0.99 | 2.29 |
| diamonds2 | 100 000 | 1.89 | **1.89** | 3.07 | 1.00 | 1.62 |
| layered8x2 | 100 000 | 2.94 | **2.92** | 4.05 | 1.01 | 1.39 |
| random8x3 | 100 000 | 5.76 | **5.71** | 6.75 | 1.01 | 1.18 |
| random8x3, 10% declared twice | 30 001 | 3.45 | **3.33** | 3.59 | 1.04 | 1.08 |
| dense32 | 3 201 | 10.5 | **10.6** | 10.8 | 0.99 | 1.02 |
| chain | 1 000 000 | 14.6 | **14.4** | 33.8 | 1.01 | 2.34 |

**Round one's fold with short `Ref`s** (11 characters in place of the whole key):

| shape | nodes | 1.2.0 | **1.3.1** | Haskell | 1.2.0 / 1.3.1 | Haskell / 1.3.1 |
|---|---|---|---|---|---|---|
| chain | 100 000 | 1.63 | **1.59** | 2.11 | 1.02 | 1.33 |
| fan | 100 000 | 1.68 | **1.64** | 2.53 | 1.02 | 1.54 |
| tree2 | 100 000 | 1.54 | **1.51** | 2.22 | 1.02 | 1.47 |
| tree2 | 1 000 000 | 18.3 | **17.8** | 34.9 | 1.03 | 1.95 |
| diamonds2 | 100 000 | 2.20 | **2.14** | 3.07 | 1.03 | 1.44 |
| layered8x2 | 100 000 | 3.24 | **3.12** | 4.05 | 1.04 | 1.30 |
| random8x3 | 100 000 | 6.27 | **6.00** | 6.75 | 1.05 | 1.13 |
| random8x3, 10% declared twice | 30 001 | 3.55 | **3.43** | 3.59 | 1.04 | 1.05 |
| dense32 | 3 201 | 10.6 | **10.6** | 10.8 | 1.00 | 1.02 |
| chain | 1 000 000 | 19.1 | **18.6** | 33.8 | 1.03 | 1.82 |

It is still slower than the same fold with the long `Ref`s, by 0 to 29%.

**Round two's fold** (numbered nodes in flat arrays, `Later`). The Haskell column is still salmon's ordinary fold: this compares two designs, not two compilers.

| shape | nodes | 1.2.0 | **1.3.1** | Haskell | 1.2.0 / 1.3.1 | Haskell / 1.3.1 |
|---|---|---|---|---|---|---|
| chain | 100 000 | 0.56 | **0.51** | 2.11 | 1.12 | 4.17 |
| fan | 100 000 | 0.45 | **0.44** | 2.53 | 1.01 | 5.69 |
| tree2 | 100 000 | 0.57 | **0.52** | 2.22 | 1.10 | 4.24 |
| tree2 | 1 000 000 | 5.74 | **5.69** | 34.9 | 1.01 | 6.13 |
| diamonds2 | 100 000 | 0.90 | **0.82** | 3.07 | 1.10 | 3.75 |
| layered8x2 | 100 000 | 1.74 | **1.64** | 4.05 | 1.06 | 2.48 |
| random8x3 | 100 000 | 3.76 | **3.54** | 6.75 | 1.06 | 1.91 |
| random8x3, 10% declared twice | 30 001 | 2.45 | **2.34** | 3.59 | 1.05 | 1.54 |
| dense32 | 3 201 | 7.37 | **7.34** | 10.8 | 1.00 | 1.47 |
| chain | 1 000 000 | 5.72 | **5.01** | 33.8 | 1.14 | 6.75 |

Haskell's other settings: a 64 MB nursery (`-A64m`) takes 13 to 20% off the time on `chain`, `fan`, `tree2` and `diamonds2` (28.8 s for the chain of 1 000 000, 29.8 s for `tree2`)
and adds 1 to 19% on the others; the compacting collector takes 1.3 to 1.6 times as long.

### Small graphs, and the whole program

The `fold` command also checks its result. The sizes the tables above leave out, round one's fold:

| shape | nodes | 1.2.0 | **1.3.1** | Haskell | 1.2.0 / 1.3.1 | Haskell / 1.3.1 |
|---|---|---|---|---|---|---|
| chain | 1 000 | 0.010 | **0.010** | 0.009 | 1.03 | 0.93 |
| chain | 10 000 | 0.12 | **0.12** | 0.12 | 1.02 | 0.98 |
| dense32 | 161 | 0.26 | **0.26** | 0.33 | 0.99 | 1.26 |
| random8x3, 10% declared twice | 4 001 | 0.36 | **0.34** | 0.38 | 1.05 | 1.09 |
| random8x3, 10% declared twice | 8 001 | 0.82 | **0.79** | 0.79 | 1.04 | 1.00 |
| random8x3, 10% declared twice | 16 001 | 1.72 | **1.64** | 1.59 | 1.04 | 0.97 |

Round two's:

| shape | nodes | 1.2.0 | **1.3.1** | Haskell | 1.2.0 / 1.3.1 | Haskell / 1.3.1 |
|---|---|---|---|---|---|---|
| chain | 1 000 | 0.006 | **0.005** | 0.009 | 1.14 | 1.89 |
| chain | 10 000 | 0.053 | **0.046** | 0.12 | 1.15 | 2.59 |
| dense32 | 161 | 0.17 | **0.17** | 0.33 | 1.00 | 1.89 |
| random8x3, 10% declared twice | 4 001 | 0.26 | **0.24** | 0.38 | 1.07 | 1.56 |
| random8x3, 10% declared twice | 8 001 | 0.60 | **0.57** | 0.79 | 1.05 | 1.39 |
| random8x3, 10% declared twice | 16 001 | 1.24 | **1.18** | 1.59 | 1.05 | 1.35 |

**The whole run, with the checks, got slower in one place**: on `tree2` of a million nodes round two's program takes 24.8 s (24.7 to 24.9) in place of 23.4 (23.3 to 23.6), though its fold
is a little faster. So the checks, which are ordinary code over maps and lists, take about 10% longer there. Elsewhere the whole run is between 3% slower (`fan`, round one) and 6% faster. Not looked into.

### Memory

Peak resident set of a process that folds and does nothing else, in MB:

| shape | nodes | Haskell | round one, 1.2.0 | round one, 1.3.1 | new `Ref`, 1.2.0 | new `Ref`, 1.3.1 | round two, `Lazy`, 1.2.0 | round two, `Lazy`, 1.3.1 | round two, 1.2.0 | round two, 1.3.1 |
|---|---|---|---|---|---|---|---|---|---|---|
| chain | 100 000 | 208 | 370 | 361 | 360 | 355 | 91 | 94 | 42 | 42 |
| fan | 100 000 | 233 | 263 | 265 | 258 | 259 | 92 | 92 | 84 | 82 |
| tree2 | 100 000 | 225 | 268 | 268 | 257 | 256 | 68 | 68 | 40 | 40 |
| tree2 | 1 000 000 | 2127 | 2609 | 2610 | 2487 | 2489 | 548 | 548 | 266 | 266 |
| diamonds2 | 100 000 | 301 | 416 | 409 | 396 | 392 | 132 | 134 | 52 | 52 |
| layered8x2 | 100 000 | 417 | 525 | 526 | 494 | 494 | 213 | 213 | 44 | 44 |
| random8x3 | 100 000 | 925 | 891 | 890 | 826 | 824 | 429 | 429 | 52 | 52 |
| random8x3, 10% declared twice | 30 001 | 595 | 469 | 469 | 425 | 425 | 161 | 161 | 38 | 38 |
| dense32 | 3 201 | 2158 | 2152 | 2150 | 1989 | 1977 | 1441 | 1440 | 16 | 16 |
| chain | 1 000 000 | 2128 | 3626 | 3539 | 3536 | 3464 | 786 | 817 | 266 | 266 |

1.3.1 is within 3% of 1.2.0, but for 4% more on the chain of a million with `Lazy`.

### Start and size

Starting takes 4.8 ms (4.3 to 5.1) with 1.3.1, 4.7 (3.5 to 5.2) with 1.2.0, 5.5 (5.2 to 6.3) with Haskell, and `/bin/true` in the same loop 2.7.

| | 1.1.0 | 1.2.0 | **1.3.1** | machine code alone, 1.2.0 | **1.3.1** | |
|---|---|---|---|---|---|---|
| round one's port | 3.44 MB | 2.80 | **2.66** | 2.20 | **2.05** | -7% |
| round two's | 5.19 | 3.97 | **3.54** | 3.19 | **2.75** | -14% |
| the migrator | 9.55 | 8.68 | **8.13** | 6.60 | **6.06** | -8% |
| purust itself | 517 | 369 | **256** | | | |

Haskell's binary is 18.7 MB and contains all of `salmon-ops`.

## The code as first written

Both workarounds stay unnecessary. Fold time on graphs with 10% of the nodes declared twice, `List`'s `bind`:

| nodes | Haskell | workaround, 1.2.0 | as first written, 1.2.0 | workaround, 1.3.1 | **as first written, 1.3.1** |
|---|---|---|---|---|---|
| 4 001 | 0.38 s | 0.36 s | 0.36 s | 0.34 s | 0.35 s |
| 8 001 | 0.79 s | 0.83 s | 0.83 s | 0.79 s | 0.80 s |
| 16 001 | 1.60 s | 1.71 s | 1.73 s | 1.65 s | 1.67 s |
| 30 001 | 3.58 s | 3.37 s | 3.40 s | 3.23 s | 3.27 s |

`Array.nub` on records, 16 000 of them: 5.5 ms (3.7 to 9.0) with 1.3.1, 5.1 (3.5 to 8.9) with 1.2.0, 14.9 (8.1 to 20.5) for Haskell's `nubOrd`, 15 runs each. The runs vary by a factor
of two, more than in round three, so read no difference between the two purusts. The migrator's `run tree` on 4 000 files takes 0.27 s with 1.3.1 and 0.29 with
1.2.0; 0.28 and 0.30 as first written.

## Deep chains

Three runs of each, where round three had one. All three agreed every time.

| | 1.2.0 | **1.3.1** | Haskell |
|---|---|---|---|
| deepest chain that round one's fold finished, default settings | 1 000 000 (2 000 000 overflows) | 1 000 000 (2 000 000 overflows) | 2 000 000 (5 000 000: out of memory at 8 GB) |
| the same on an 8 MB stack | 8 000 (12 000 overflows) | 8 000 (12 000 overflows) | |
| memory held when 2 000 000 overflows | 4 677 MB | **5 312 MB** | |
| round two's fold, 5 000 000 nodes | 32.9 s (32.8 to 33.1), 1 445 MB | **29.3 s** (29.2 to 29.4), 1 444 MB | |

The limit did not move. Sizes between the ones named were not tried.

## Compiling after an edit

Round two's port, seconds from one changed line to a binary, the median of five and the range, the modes in turns, 4 CPUs. "Main" changes a string in the last module, "Dag" rewrites one function in a
module that others use, and "cold" starts without any output but with the crates downloaded.

| | cold | Main | Dag | nothing changed |
|---|---|---|---|---|
| 1.2.0, release | 65.2 (64.8 to 65.8) | 24.6 (24.3 to 24.9) | 27.0 (26.7 to 27.6) | 0.46 |
| **1.3.1, release** | 64.9 (64.0 to 66.0) | **22.0** (21.8 to 22.8) | **24.2** (23.8 to 24.5) | 0.39 |
| 1.2.0, `--dev` | 27.2 (26.5 to 27.5) | 3.3 (2.9 to 3.6) | 2.2 (1.8 to 2.3) | 0.41 |
| **1.3.1, `--dev`** | 26.6 (26.4 to 26.9) | 3.2 (2.9 to 4.1) | 2.1 (1.9 to 2.2) | 0.52 |
| 1.2.0, `--dev --daemon` | 27.8 | 3.5 | 2.1 | 0.02 |
| 1.3.1, `--dev --daemon` | 27.2 | 3.2 | 2.0 | 0.02 |
| 1.2.0, release, `--daemon` | 65.7 | 24.6 | 27.7 | 0.02 |
| 1.3.1, release, `--daemon` | 65.2 | 21.9 | 24.7 | 0.02 |
| Haskell, `-O1` | | 4.2 (4.0 to 4.5) | | 0.39 |
| Haskell, `-O0` | | 3.1 (2.9 to 3.5) | | 0.31 |

The Haskell rows rebuild the reference program's one module and link it, so compare them with "Main" only, and loosely. The daemon still helps only when nothing
changed. `--locked` does what it did in 1.2.0.

## The releases' claims

| claim | here |
|---|---|
| 1.3.1: no doubled beginning in `Stream.pipe`, the end never ahead of the bytes | **holds** (point 1) |
| 1.3.1: no false `TypesDoNotUnify` when an outer `r` meets `ST.run`'s | **holds** |
| 1.3.1: `TransitiveDctorExportError` as in `purs` | **holds** for the one case tried |
| 1.3.0: machine code 30 to 39% smaller "with zero runtime regression" | **not on our programs**: 3 to 14% smaller. purust's own binary is 31% smaller. Two small slowdowns, above |
| 1.3.0: `ST` arrays without the cost of `make_mut` on each write | **plausible**: the fold that lives on them is up to 14% faster than in 1.2.0. That this is why is inferred |
| 1.3.0: closures of 16 bytes, no global lock, 1.6 to 2.1 times less CPU on large programs with many threads | **not tested**: ours run on one thread, and are at most 5% faster where they are full of closures |
| 1.3.0: monomorphic private types inside `Maybe` and `Either` | **not told apart** from the rest |

As before, a graph with reference cycles leaks (21 to 309 MB over 100 folds), and one without does not.

## What was not tested

- 1.3.0 itself, its library output (`--lib`), the phase arena, the `Aff` fix and Windows.
- `run up` and `run down` of the migrator against PostgreSQL with 1.2.0 or 1.3.1: only `run tree`, whose output was the same with both.
- Several cores: the programs had two threads, the first one and the one that works, so nothing ran in parallel.
- arm64 and macOS binaries, and building purust from its source.
- The speed of the server, a client that reads slowly, hostile input, or more than a few minutes of it.
- Why `tree2` of a million stayed slow, and what made its checks slower.

## What this changes

Nothing for salmon. The four reports are answered, three of them wholly. What is left for purust's author is small: the flat-array fold on `tree2` of a million, the checks after it, and the
unused region.
