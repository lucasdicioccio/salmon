# Study, round five: purust 1.6.1 against its author's ten expectations

Status: an experiment, done on 2026-12-30 and 31. Nothing here changes salmon, and no rewrite of salmon in PureScript is planned
(the owner's decision after round one). The code and the steps are in `experiments/purescript-purust/`, outside
`cabal.project` and every default build. The raw rows are in its `bench/results/round-five/`.

purust's author wrote down ten expectations for 1.6.1, against 1.3.1 (`specs/purescript-purust-round-four.md`), before anybody
measured it here. We wrote our own prediction for each before the first run and did not change it afterwards. This document
compares both with the measurements. The author measured on arm64 and we on x86_64: a different ratio alone is not a mistake of theirs.

Everything below was **measured** here unless it says **read** or **inferred**.

## Short answers

1. **1.6.1 is much faster.** The flat-array fold takes 31 to 75% less time than with 1.3.1. The transcription of salmon's fold takes 25 to 46% less
   on graphs with many shared nodes, and about the same on chains and trees.
2. **One of our programs no longer compiles, and a smaller one compiles and then crashes.** Both come from what 1.6.1 does to a foreign Rust file that uses a thread
   (see "The fault"). The migrator is the program affected. Without `--single-threaded` it compiles and works.
3. **It uses more memory** on most graphs: up to 21% more in round one's fold, and 2 to 22 MB more in most cases of the flat-array fold.
4. **Deep recursion ends earlier.** Round one's program with its checks finished a chain of 1 000 000 with 1.3.1. With 1.6.1 it overflows from 800 000 on.
5. **All results are equal** wherever a program compiled and finished.

| | the author expected | we predicted | measured | met? |
|---|---|---|---|---|
| 1. flat-array fold | 30 to 70% less time on every shape, `dense32` most, `tree2` of a million well below 1.1.0 | 15 to 40% less, `tree2` of a million 25% | `Later` 31 to 74% less, `Lazy` 51 to 74%; `dense32` most; `tree2` of a million 40% less, 37% below 1.1.0 | **yes**. We were too careful |
| 2. whole run with checks | 35 to 70% less, `tree2` of a million well below 1.2.0 | 30%, just short of 35% | 28 to 73% less; `tree2` of a million 32% less, 28% below 1.2.0 | **partly**: four of 14 graphs fall short, `tree2` of a million among them. Our prediction held there |
| 3. round one's fold, `round1-refs`, `conflicts` | 20 to 45% less on every shape | 5 to 25%, about 15% | `round1` 0 to 46%; `round1-refs` 19 to 52%; `conflicts` 29 to 40% | **partly**: `round1` misses on six graphs of ten. Its middle, 8%, is below our 15% too |
| 4. compile time | release: cold 30 to 50% less, edits 10 to 20% less; `--dev` the same | cold 23% less, edits 11% less | cold 24% less; edits 5% more and no difference; `--dev` the same or better | **release no, `--dev` yes**. We were right on cold, wrong on edits |
| 5. `run tree`, `dedup` | a little faster, or no slower | `run tree` 5% less, `dedup` no difference | `run tree` 9 to 14% less; `dedup` no difference | **yes**, but only for a build without `--single-threaded` |
| 6. peak memory | `Later` within 3%; `Lazy` 8 to 15% less on two shapes; round one 5 to 12% more on some and 6 to 10% less on others | much the same, a little smaller | `Later` -1 to +43%; `Lazy` as expected on the two; `round1` up to 21% more and never 6% less; `round1-refs` close | **partly**: `Lazy` yes, `Later` and `round1` no. We were wrong on the same two |
| 7. sizes | binaries 5 to 15% larger; purust 287 MB | 8 to 10% larger | 5 to 14% larger; 287 MB | **yes** |
| 8. results | equal everywhere | equal, and everything compiles | equal in all 2 030 timed runs. The migrator does not compile as it was built until now | **yes for the results**. We were wrong that everything compiles |
| 9. type checker, server | as 1.3.1 | the same | the same 30 answers; 0 of 951 bodies altered | **yes** |
| 10. start, leaks, stack | start and leaks the same; the stack limit the same or a little higher | the same; 8 000 passes on 8 MB | start and leaks the same; the stack limit is **lower**: 6 000 on 8 MB | **start and leaks yes, stack no**. We were wrong too |

How "met" was decided, fixed before the first run: a range is met when every shape the point names is in it, or better in the direction the author hoped for. If only some are, it is
"partly". A difference smaller than the spread of the runs is "no difference".

## How it was measured

As in round four, with the same scripts. One container image holds salmon's Haskell fold and the ports compiled by each purust, each with the library ports its
release records. Every program ran with the same limits (4 CPUs, 8 GB, no swap, no network, nothing mounted), **pinned to one and the same CPU core**. One process
ran at a time. The programs took turns on each graph, five rounds, each starting with another program. A rented 8-core x86_64 server, Intel Xeon E5-1410 v2 at 2.8 GHz,
94 GB, Linux 7.0, otherwise nearly idle: the load average before a run of the main series was 0.94 to 1.23, which is the measurement itself. No run was dropped or throttled.

Haskell: GHC 9.10.3, `-O1`, the same source as before. purust: its release profile, rustc 1.100.1. 1.1.0 was measured again for point 1 and 1.2.0 for point 2, because those points
compare with them. The four purust binaries were checked against the expected SHA-256 sums, and `gh attestation verify` confirmed for each that its repository's workflow built it
from its tag (1.6.1: commit `451a206`), before any of them was started.

Tables show the median of five. "Widest spread" is the furthest that any single run in that line was from its median. Of 185 cells in the two main series, 168 stay within 3%. The large
percentages come from single runs of less than half a second.

## The fault: a foreign file that uses a thread

`purust --single-threaded` built the migrator with every version until 1.3.1. With 1.6.1 `purust` itself succeeds, but Rust then rejects the code it wrote, with 14 errors
like `no method named read_to_string found`. **Read** in its source: when a program is compiled single-threaded, 1.6.1 rewrites each foreign Rust file that has a function touching
a thread (`pruneFfiForSingleThreaded`, new in 1.5.0 according to the release notes). It does two harmful things. `probes/threads/` has a small program for each.

**First: a function that uses a thread loses its body, even if the program calls it.** This program should print 42:

```purescript
foreign import doubled :: Int -> Int
main = log (show (doubled 21))
```
```rust
pub fn doubled(n: i64) -> i64 {
    std::thread::spawn(move || n * 2).join().unwrap()
}
```

With 1.6.1 and `--single-threaded` it compiles without a warning, then stops at run time with `not implemented` (exit 101). The body became `unimplemented!()`. Without the flag, purust sees that the
function is called, compiles for several threads, and prints 42.

**Second: a trait that is imported only for its methods loses its `use` line.** This program calls only `greeting`, and should print "hello world":

```purescript
foreign import doubled :: Int -> Int
foreign import greeting :: String -> String
main = log (greeting "world")
```
```rust
use std::fmt::Write;
pub fn doubled(n: i64) -> i64 { std::thread::spawn(move || n * 2).join().unwrap() }
pub fn greeting(name: &str) -> String {
    let mut s = String::new();
    s.write_str("hello ").unwrap();
    s.write_str(name).unwrap();
    s
}
```

| | 1.3.1 | 1.6.1 |
|---|---|---|
| `doubled` called, no flag | 42 | 42 |
| `doubled` called, `--single-threaded` | 42 | compiles, **panics: not implemented** |
| only `greeting` called, no flag | hello world | **does not compile** (E0599, `write_str` not found) |
| only `greeting` called, `--single-threaded` | hello world | **does not compile** (the same) |

- **The second one needs no flag.** purust chooses the single-threaded form itself when nothing reachable uses a thread. The name `Write` appears nowhere in the code but in
  its `use` line, so the line is taken for unused (inferred from the source).
- **The first one is the worse of the two**, since nothing says so until the function runs.
- In the migrator the two meet. The function that runs a command feeds the child's input from a thread. Had the imports been kept, the program would have compiled and stopped at its first command (inferred).
- **Ways around it**: leave out `--single-threaded` (the migrator then compiles unchanged), or keep functions that use threads in a foreign file of their own, if the program does not call them
  (the second way was not tried). The documentation of 1.6.1 calls the flag an internal override (read), so dropping it is reasonable. It costs time: with 1.3.1, `run tree` is about 11% slower without it.

## 1. The fold on flat arrays

Expected: 30 to 70% less time on every shape. Predicted by us: 15 to 40%. **Met.** Seconds, in a series of its own with 1.1.0:

| shape | nodes | `Later` 1.1.0 | 1.3.1 | **1.6.1** | `Lazy` 1.3.1 | **1.6.1** | `Later`, against 1.3.1 | against 1.1.0 | `Lazy`, against 1.3.1 | widest spread |
|---|---|---|---|---|---|---|---|---|---|---|
| chain | 100 000 | 0.54 | 0.50 | 0.25 | 0.54 | 0.23 | -50% | -53% | -57% | 58.4% |
| fan | 100 000 | 0.43 | 0.44 | 0.20 | 0.44 | 0.19 | -54% | -54% | -57% | 8.0% |
| tree2 | 100 000 | 0.55 | 0.52 | 0.27 | 0.53 | 0.25 | -48% | -51% | -53% | 5.6% |
| tree2 | 1 000 000 | 5.43 | 5.66 | 3.43 | 5.33 | 2.57 | -39% | -37% | -52% | 2.4% |
| diamonds2 | 100 000 | 0.85 | 0.82 | 0.40 | 0.85 | 0.39 | -51% | -53% | -55% | 1.9% |
| layered8x2 | 100 000 | 1.69 | 1.64 | 0.70 | 1.69 | 0.65 | -57% | -58% | -62% | 2.1% |
| random8x3 | 100 000 | 3.64 | 3.56 | 1.58 | 3.66 | 1.38 | -56% | -57% | -62% | 2.4% |
| random8x3, 10% declared twice | 30 001 | 2.38 | 2.33 | 0.94 | 2.41 | 0.89 | -60% | -61% | -63% | 1.5% |
| dense32 | 3 201 | 7.22 | 7.37 | 1.85 | 7.64 | 1.98 | -75% | -74% | -74% | 4.6% |
| chain | 1 000 000 | 5.33 | 5.01 | 3.48 | 5.37 | 2.39 | -30% | -35% | -55% | 2.2% |

- **Every shape is in the range or better**, in this series and in the main one. The chain of a million is the closest to the edge (30% here, 31% in the main series). `dense32` gains the most, as expected.
- **Round four's open point is closed.** `tree2` of a million was 6% slower than with 1.1.0. It is now 37% faster than with 1.1.0.
- With 1.6.1 the `Lazy` monad is faster than `Later` on all graphs but `dense32`. With 1.3.1 it was the other way round on most, by a little. On the two graphs of a million it now takes 25 and 30% less time.
- The spread of 58% is one run of 1.1.0 (0.86 s, the others 0.53 to 0.55).

Against Haskell, from the main series, `Later`. This compares two designs, not two compilers: the Haskell column is salmon's ordinary fold.

| shape | nodes | 1.3.1 | **1.6.1** | Haskell | 1.3.1 to 1.6.1 | Haskell / 1.6.1 | widest spread |
|---|---|---|---|---|---|---|---|
| chain | 100 000 | 0.50 | 0.25 | 2.11 | -50% | 8.45 | 18.6% |
| fan | 100 000 | 0.44 | 0.20 | 2.51 | -55% | 12.48 | 3.2% |
| tree2 | 100 000 | 0.53 | 0.27 | 2.21 | -49% | 8.17 | 1.7% |
| tree2 | 1 000 000 | 5.72 | 3.42 | 34.7 | -40% | 10.14 | 1.4% |
| diamonds2 | 100 000 | 0.81 | 0.40 | 3.08 | -51% | 7.68 | 1.6% |
| layered8x2 | 100 000 | 1.65 | 0.72 | 4.04 | -56% | 5.64 | 2.5% |
| random8x3 | 100 000 | 3.56 | 1.56 | 6.75 | -56% | 4.32 | 1.9% |
| random8x3, 10% declared twice | 30 001 | 2.35 | 0.93 | 3.59 | -60% | 3.84 | 3.5% |
| dense32 | 3 201 | 7.33 | 1.87 | 10.8 | -74% | 5.80 | 0.9% |
| chain | 1 000 000 | 5.02 | 3.48 | 33.9 | -31% | 9.75 | 4.0% |

## 2. The whole run, with its checks

Expected: 35 to 70% less wall time, and `tree2` of a million well below 1.2.0. Predicted by us: about 30%, 17.5 s for `tree2` of a million. **Partly met.** Seconds of the whole process, `foldc`:

| shape | nodes | 1.3.1 | **1.6.1** | change | widest spread |
|---|---|---|---|---|---|
| chain | 10 000 | 0.14 | 0.09 | -36% | 14.3% |
| chain | 100 000 | 1.93 | 1.39 | -28% | 0.7% |
| fan | 100 000 | 1.99 | 1.32 | -34% | 0.5% |
| tree2 | 100 000 | 1.99 | 1.21 | -39% | 1.0% |
| tree2 | 1 000 000 | 24.80 | 16.90 | -32% | 0.7% |
| diamonds2 | 100 000 | 2.49 | 1.68 | -33% | 1.2% |
| layered8x2 | 100 000 | 3.63 | 1.97 | -46% | 1.0% |
| random8x3 | 100 000 | 6.24 | 3.38 | -46% | 0.6% |
| random8x3, 10% declared twice | 30 001 | 2.97 | 1.26 | -58% | 1.3% |
| dense32 | 3 201 | 7.83 | 2.09 | -73% | 0.5% |
| dense32 | 161 | 0.18 | 0.07 | -61% | 0.0% |
| random8x3, 10% declared twice | 4 001 | 0.30 | 0.16 | -47% | 0.0% |
| random8x3, 10% declared twice | 8 001 | 0.70 | 0.32 | -54% | 1.4% |
| random8x3, 10% declared twice | 16 001 | 1.48 | 0.66 | -55% | 2.7% |

- **Ten of 14 graphs are in the range or better.** The chain, `fan`, `diamonds2` at 100 000 nodes and `tree2` of a million fall short, with 28 to 34%.
- **The regression round four reported is gone.** `tree2` of a million, in a series with 1.2.0: 23.3 s with 1.2.0 (23.2 to 23.6), 24.8 with 1.3.1 (24.7 to 24.8), **16.8** with 1.6.1 (16.8 to 16.9).
- The chain of 1 000 nodes is left out: it takes 10 ms with both, which is the resolution of this clock.

## 3. The fold written as in Haskell

Expected: 20 to 45% less on every shape, the most on shapes with many edges. Predicted by us: 5 to 25%. **Partly met.** `round1`, the transcription of salmon's fold:

| shape | nodes | 1.3.1 | **1.6.1** | Haskell | 1.3.1 to 1.6.1 | Haskell / 1.6.1 | widest spread |
|---|---|---|---|---|---|---|---|
| chain | 100 000 | 1.34 | 1.34 | 2.11 | -0.4% | 1.58 | 13.3% |
| fan | 100 000 | 1.36 | 1.26 | 2.51 | -7.4% | 1.99 | 1.0% |
| tree2 | 100 000 | 1.38 | 1.36 | 2.21 | -1.4% | 1.62 | 1.6% |
| tree2 | 1 000 000 | 14.9 | 14.8 | 34.7 | -0.6% | 2.34 | 0.5% |
| diamonds2 | 100 000 | 1.85 | 1.69 | 3.08 | -8.9% | 1.82 | 0.9% |
| layered8x2 | 100 000 | 2.86 | 2.16 | 4.04 | -25% | 1.87 | 1.5% |
| random8x3 | 100 000 | 5.67 | 3.63 | 6.75 | -36% | 1.86 | 1.9% |
| random8x3, 10% declared twice | 30 001 | 3.31 | 2.06 | 3.59 | -38% | 1.74 | 1.0% |
| dense32 | 3 201 | 10.6 | 5.70 | 10.8 | -46% | 1.90 | 2.6% |
| chain | 1 000 000 | 14.2 | 14.1 | 33.9 | -0.5% | 2.41 | 4.0% |

- **Two groups.** Where nodes are shared a lot it gains 25 to 46%, more than we predicted. On chains and trees it gains nothing that matters (0.4 to 1.4%), and on `fan` and `diamonds2` 7 and 9%.
- Against salmon's own fold it is now 1.6 to 2.4 times as fast on one core. With 1.3.1 it was 1.0 to 2.4 times.

`round1-refs`, the same with short `Ref`s (11 characters in place of the whole key):

| shape | nodes | 1.3.1 | **1.6.1** | Haskell | 1.3.1 to 1.6.1 | Haskell / 1.6.1 | widest spread |
|---|---|---|---|---|---|---|---|
| chain | 100 000 | 1.58 | 1.27 | 2.11 | -20% | 1.66 | 13.3% |
| fan | 100 000 | 1.65 | 1.28 | 2.51 | -22% | 1.96 | 1.0% |
| tree2 | 100 000 | 1.50 | 1.19 | 2.21 | -21% | 1.86 | 1.5% |
| tree2 | 1 000 000 | 17.9 | 13.2 | 34.7 | -26% | 2.62 | 0.3% |
| diamonds2 | 100 000 | 2.14 | 1.62 | 3.08 | -24% | 1.89 | 2.0% |
| layered8x2 | 100 000 | 3.12 | 2.07 | 4.04 | -34% | 1.96 | 1.7% |
| random8x3 | 100 000 | 5.96 | 3.63 | 6.75 | -39% | 1.86 | 1.9% |
| random8x3, 10% declared twice | 30 001 | 3.42 | 2.02 | 3.59 | -41% | 1.78 | 1.0% |
| dense32 | 3 201 | 10.6 | 5.14 | 10.8 | -52% | 2.11 | 0.8% |
| chain | 1 000 000 | 18.7 | 15.2 | 33.9 | -19% | 2.24 | 4.0% |

- **All ten gain 19 to 52%.** The two chains are a hair under 20%.
- Short `Ref`s used to cost time. With 1.6.1 they save 2 to 13% on seven graphs of ten and change nothing on `random8x3`. `fan` is still 2% slower with them, the chain of a million 8%.

`conflicts`, 10% of the nodes declared twice, with our old workaround for `List`'s `bind` and as first written:

| shape | nodes | workaround, 1.3.1 | **1.6.1** | as first written, 1.3.1 | **1.6.1** | Haskell | workaround | as first written | widest spread |
|---|---|---|---|---|---|---|---|---|---|
| random8x3, 10% declared twice | 4 001 | 0.34 | 0.24 | 0.35 | 0.24 | 0.38 | -29% | -31% | 0.8% |
| random8x3, 10% declared twice | 8 001 | 0.79 | 0.50 | 0.81 | 0.50 | 0.79 | -36% | -38% | 7.3% |
| random8x3, 10% declared twice | 16 001 | 1.64 | 1.02 | 1.68 | 1.04 | 1.60 | -38% | -38% | 6.3% |
| random8x3, 10% declared twice | 30 001 | 3.23 | 1.98 | 3.31 | 1.99 | 3.58 | -39% | -40% | 1.2% |

- **Met on all four**, 29 to 40% less. The workaround stays unnecessary.

## 4. Compiling

Expected for release builds: cold 30 to 50% less, edits 10 to 20% less; `--dev` unchanged. Predicted by us: cold 23% less, edits 11% less. **Release: not met. `--dev`: met.** Round two's port,
seconds to a binary, the median of five and the range, the modes in turns, 4 CPUs. "Main" changes a string in the last module, "Dag" rewrites a function in a module
that others use, "cold" starts without any output but with the crates downloaded.

| | cold | Main | Dag | nothing changed |
|---|---|---|---|---|
| 1.3.1, release | 65.0 (64.8 to 65.4) | 22.1 (21.7 to 22.4) | 24.2 (24.0 to 24.9) | 0.45 |
| **1.6.1, release** | **49.3** (48.5 to 49.7) | 23.2 (23.0 to 23.3) | 24.4 (24.4 to 24.9) | 0.35 |
| change | **-24%** | **+4.6%** | no difference | |
| 1.3.1, `--dev` | 27.1 (26.5 to 27.5) | 3.3 (3.0 to 3.4) | 2.0 (1.8 to 2.2) | 0.40 |
| **1.6.1, `--dev`** | 27.8 (27.6 to 28.3) | **2.5** (2.2 to 2.6) | 1.9 (1.9 to 2.0) | 0.34 |
| change | +2.7% | **-24%** | no difference | |
| 1.3.1, release, `--daemon` | 65.5 | 21.9 | 25.0 | 0.02 |
| 1.6.1, release, `--daemon` | 50.5 | 23.6 | 24.9 | 0.02 |
| Haskell, `-O1` | | 4.2 (4.1 to 4.3) | | 0.28 |
| Haskell, `-O0` | | 2.8 (2.7 to 3.3) | | 0.32 |

- **A cold release build is a quarter shorter.** That is a real gain, below the expected range.
- **A release build after an edit did not get shorter.** After an edit of the last module it takes one second longer, with ranges that do not touch. With the daemon the difference is 1.7 s.
- The Haskell rows rebuild the reference program's one module and link it, so compare them with "Main" only, and loosely.
- `--locked` does what it did in 1.3.1.

## 5. The migrator's `run tree`, and `dedup`

Expected: a little faster or no slower. Predicted by us: 5% less, and no difference. **Met**, with one condition: 1.6.1 cannot build the migrator with `--single-threaded`, as every round did until now. So both versions
were also built without it, from the same source, and those are compared. Seconds of the whole process, for a history of so many files:

| shape | nodes | 1.3.1 with the flag | 1.3.1 | **1.6.1** | as first written, 1.3.1 | **1.6.1** | change | as first written | widest spread |
|---|---|---|---|---|---|---|---|---|---|
| files | 1 000 | 0.073 | 0.081 | 0.074 | 0.087 | 0.076 | -9.4% | -13% | 93.0% |
| files | 2 000 | 0.14 | 0.16 | 0.14 | 0.16 | 0.14 | -14% | -14% | 37.8% |
| files | 4 000 | 0.27 | 0.30 | 0.27 | 0.32 | 0.28 | -11% | -12% | 18.8% |

- **`run tree` takes 9 to 14% less time.** At 1 000 files the runs overlap, so read nothing into that line alone. At 4 000 one run of 1.6.1 with the workaround took 0.32 s, the other four 0.27.
- **Someone who used the flag gains nothing**: 1.3.1 with it and 1.6.1 without it take the same time.
- `run tree` peaks at 74 MB for 4 000 files, from 66.

`dedup`, dropping duplicate records, milliseconds, 15 runs:

| shape | nodes | `nub` 1.3.1 | **1.6.1** | `Set` 1.3.1 | **1.6.1** | `nub` | `Set` | widest spread |
|---|---|---|---|---|---|---|---|---|
| records | 1 000 | 0.39 | 0.42 | 0.27 | 0.29 | +8.4% | +7.0% | 73.9% |
| records | 2 000 | 0.70 | 0.72 | 0.62 | 0.67 | +3.1% | +8.1% | 85.9% |
| records | 4 000 | 1.42 | 1.51 | 1.06 | 1.13 | +6.7% | +6.2% | 77.0% |
| records | 8 000 | 2.64 | 2.97 | 1.98 | 2.23 | +12% | +13% | 75.0% |
| records | 16 000 | 7.77 | 5.96 | 4.04 | 4.32 | -23% | +6.7% | 79.7% |

- **No difference can be read here.** The runs vary by a factor of two, as in round four. The medians of 1.6.1 are 3 to 13% higher in nine lines of ten, all well inside the spread.

## 6. Memory

Expected: `Later` within 3%; `Lazy` 8 to 15% less on `random8x3` and `dense32`; round one 5 to 12% more on large `tree2`, `chain` and `fan`, and 6 to 10% less on `dense32` and `random8x3` with conflicts. Predicted by us:
much the same, with smaller gains. **Partly met.** Peak resident set of a process that folds and does nothing else, in MB. The runs differ by less than 1%.

| shape | nodes | Haskell | `Later` 1.3.1 | **1.6.1** | `Lazy` 1.3.1 | **1.6.1** | round one 1.3.1 | **1.6.1** | new `Ref` 1.3.1 | **1.6.1** | `Later` | `Lazy` | round one | new `Ref` |
|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|
| chain | 100 000 | 208 | 42 | 52 | 94 | 97 | 361 | 406 | 355 | 373 | +25% | +3.5% | +12% | +5.0% |
| fan | 100 000 | 233 | 82 | 86 | 92 | 86 | 265 | 321 | 259 | 287 | +5.3% | -6.3% | +21% | +11% |
| tree2 | 100 000 | 224 | 40 | 50 | 68 | 76 | 268 | 320 | 256 | 293 | +25% | +12% | +19% | +14% |
| tree2 | 1 000 000 | 2126 | 266 | 270 | 548 | 519 | 2610 | 3133 | 2489 | 2789 | +1.6% | -5.4% | +20% | +12% |
| diamonds2 | 100 000 | 301 | 52 | 74 | 133 | 150 | 409 | 447 | 392 | 407 | +43% | +12% | +9.3% | +3.9% |
| layered8x2 | 100 000 | 417 | 44 | 56 | 213 | 201 | 526 | 559 | 494 | 507 | +28% | -5.3% | +6.3% | +2.6% |
| random8x3 | 100 000 | 925 | 52 | 58 | 429 | 394 | 890 | 921 | 824 | 813 | +12% | -8.2% | +3.5% | -1.3% |
| random8x3, 10% declared twice | 30 001 | 595 | 38 | 41 | 161 | 150 | 468 | 459 | 425 | 393 | +6.4% | -7.1% | -2.1% | -7.5% |
| dense32 | 3 201 | 2158 | 16 | 18 | 1440 | 1245 | 2150 | 2155 | 1977 | 1807 | +14% | -14% | +0.2% | -8.6% |
| chain | 1 000 000 | 2136 | 266 | 264 | 817 | 803 | 3539 | 4006 | 3464 | 3658 | -0.7% | -1.6% | +13% | +5.6% |

- **`Later` is not within 3%**, but for the two graphs of a million. The others take 5 to 43% more. In absolute terms that is 2 to 22 MB.
- **`Lazy` is as expected** on `random8x3` (-8.2%) and `dense32` (-14%). `random8x3` with nodes declared twice has 7.1% less. Two graphs that the point did not name take 12% more.
- **`round1` takes more than expected**: 12 to 21% more on `tree2`, `chain` and `fan`. The gain on `dense32` and on conflicts did not come (+0.2% and -2.1%).
- **`round1-refs` is close to the expected range**: 5 to 14% more on the first group, 8.6 and 7.5% less on the second.
- Against Haskell, `round1` now peaks at 0.8 to 2.0 times as much. The whole run with checks on `tree2` of a million peaks at 3 667 MB, from 3 008; Haskell 2 360.

## 7. Sizes

Expected: 5 to 15% larger, purust itself 287 MB. Predicted by us: 8 to 10%. **Met.** MB, stripped:

| | 1.3.1 | **1.6.1** | | machine code alone, 1.3.1 | **1.6.1** | |
|---|---|---|---|---|---|---|
| round one's port | 2.66 | **2.98** | +12% | 2.05 | **2.32** | +13% |
| the same as first written | 7.47 | **7.81** | +4.5% | 5.58 | **5.87** | +5.2% |
| round two's | 3.54 | **4.03** | +14% | 2.75 | **3.20** | +16% |
| the migrator, without the flag | 8.54 | **9.06** | +6.1% | 6.45 | **6.89** | +6.9% |
| purust itself | 256 | **287** | +12% | | | |

This gives back what 1.3.0 had saved: round two's port was 3.97 MB with 1.2.0. One line grew a little less than expected, which counts as met.

## 8. Results

Expected and predicted: equal everywhere. **Met.** Each timed run prints a digest of its result. All 2 030 of them finished, and on each graph all programs agree: Haskell, 1.3.1, 1.6.1, and 1.1.0 and 1.2.0 where they ran.
The migrator's `run tree` prints the same lines with both. Two things do not show in a digest: the migrator that does not compile with the flag, and the chains that no longer finish (point 10).

## 9. The type checker and the server

Expected and predicted: as 1.3.1. **Met.**

- **All 30 cases of `probes/typecheck/` have the same verdict and the same error codes as with 1.3.1.** The one correct program that is still rejected is `valid-region-unused`, as announced.
- **0 of 951 request bodies altered** over TCP, TLS and a Unix socket, with either version. Everything else the probe checks is the same: chunked answers, kept connections, 100 requests, 20 at a time, TLS 1.2 and 1.3, signals.
- In the raw output of 1.3.1 the first request over TCP was refused. That was our script: it could read "listening" in the log of the server before. It is corrected, and a second run was clean.

## 10. Start, leaks and the stack

Expected: all unchanged, the stack limit perhaps a little higher. Predicted by us: unchanged. **Start and leaks: met. The stack: not met.**

- **Start**: round one's port 4.7 ms (4.0 to 5.5), from 5.0 (4.5 to 5.7); round two's 5.1 (4.8 to 5.7), from 5.0 (4.8 to 5.4). No difference. Haskell takes 5.3 and `/bin/true` in the same loop 2.7.
- **Leaks**: a graph with reference cycles still leaks, 20 to 304 MB over 100 folds. One without does not.

| the deepest chain that finished, three runs each | 1.3.1 | **1.6.1** |
|---|---|---|
| fold and checks, 8 MB stack | 10 000 (11 000 overflows) | **6 000** (7 000 overflows) |
| the fold alone, 8 MB stack | 12 000, the largest tried | 12 000, the largest tried |
| fold and checks, default stack of 1 GB | 1 000 000, the largest tried | **750 000** (800 000 overflows) |
| the fold alone, default stack | 1 600 000 (2 000 000 overflows) | 1 600 000 (2 000 000 overflows) |
| memory held when 2 000 000 overflows | 5 312 MB | **6 199 MB** |
| round two's fold, 5 000 000 nodes | 29.5 s, 1 444 MB | **20.7 s**, 1 417 MB |

- **What got shallower is the checks after the fold**, ordinary recursive code over maps and lists. They need between 1.4 and 1.8 times the stack (inferred from the 8 MB rows). The fold's own limit did not move, as far as these sizes show.
- **A program that worked can now abort.** 1.2.0 and 1.3.1 both finished the chain of a million in round four.
- `PURUST_STACK_SIZE=17179869184` (16 GB of address space) lets 1.6.1 finish the chain of a million, with 5.1 GB of memory.
- Round four had 8 000 as the last size that passes on 8 MB, for 1.3.1. The steps are finer here.

## Regressions, in one list

1. A foreign function that uses a thread becomes a panic under `--single-threaded`, without a warning.
2. A foreign file with a thread in it can lose `use` lines that it needs, and no longer compile, with or without the flag.
3. The checks after round one's fold, which are recursive, use 1.4 to 1.8 times the stack.
4. Peak memory: up to 21% more in round one's fold, up to 43% (22 MB) in the flat-array fold.
5. A release build after an edit of the last module takes 5% longer.
6. Binaries are 5 to 14% larger. The author announced this one.

## What was not tested

- 1.4.0, 1.5.0 and 1.6.0. So we cannot say which release brought which change.
- `run up` and `run down` of the migrator against PostgreSQL with 1.6.1: only `run tree`.
- Several cores: every timed program was pinned to one.
- arm64 and macOS, where the author measured, and building purust from its source.
- Which of the many changes made the folds faster, the memory larger or the stack deeper.
- The speed of the server, a client that reads slowly, or hostile input.

## How to repeat it

The steps are in `experiments/purescript-purust/README.md`, "The comparison". What is particular to this round, from `bench/`:

```sh
export PURUSTS="1.1.0=ddc170c29fbd50de3460c08b8777b103b6ee6ce532e0b512e4ac6fb7a5ba644c 1.2.0=53607277894cfb6afd25b62d7ba8c1b40b2807e46b531a32a45e7512b9f27d9c 1.3.1=5fba2ca13571fe0bfd9db3726c654869b4486d9d037a6b5f2771224a405596e5 1.6.1=1ea9cab3e10fa153fad78a8de7677496526fea280f0240cb269ae9f2abb3ef35"
export IMAGE=localhost/purs-bench
MIGRATORS="1.3.1 1.6.1" STEPS=build ./compare.sh OUT
VERSIONS="1.3.1 1.6.1" STEPS="facts start fold mem conflicts dedup tree" ./compare.sh OUT
VERSIONS="1.1.0 1.3.1 1.6.1" PROGRAMS="compact compact-lazy" STEPS=mem ./compare.sh OUT/flat              # point 1
VERSIONS="1.2.0 1.3.1 1.6.1" PROGRAMS=compact FOLD=tree2:1000000:0 STEPS=fold ./compare.sh OUT/whole      # point 2
VERSIONS="1.3.1 1.6.1" RUNS=15 STEPS=dedup ./compare.sh OUT/dedup
VERSIONS="1.3.1 1.6.1" LIMIT_RUNS=3 STEPS="limits summary" ./compare.sh OUT
```

`stack.sh` made the finer rows of point 10, and `../probes/threads/check.sh` shows the fault. The image builder now leaves out a program that does not compile and names it, in place of stopping.

## What this changes

Nothing for salmon. For purust's author: the speed is there, mostly beyond what we thought. The foreign files with threads are the thing to look at first, then the stack use of recursive code, then the memory of the flat-array fold.
