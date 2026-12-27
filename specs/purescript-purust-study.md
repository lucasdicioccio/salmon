# Study: rewriting salmon in PureScript, compiled to native binaries with purust

Status: a study with a small experiment, done on 2026-12-22. Nothing here changes salmon. The
experiment's source and the exact steps are in `experiments/purescript-purust/`, which is outside
`cabal.project` and every default build.

**Later:** `specs/purescript-purust-round-three.md` measures purust 1.1.0 and 1.2.0, where the stack
overflow at 1 000 000 nodes and the quadratic list `bind` are gone. The
figures and defects below are those of 1.0.0.

**Corrected on 2026-12-24: the comparison with Haskell was not fair, and one conclusion drawn from it was wrong.** The
first version timed the purust binary in a container limited to 4 CPUs and the Haskell one directly
on a busy laptop, all runs of one and then all of the other. It said that purust folds graphs with
shared nodes "about twice as fast". Measured again in one container image, under the same limits, in
turns, on an idle machine, the difference there is 1.1 to 1.3 times. What changed is in "Measurements"; the
recommendation is the same.

The question, from the owner: rewrite salmon in PureScript and use
[purust](https://github.com/0x000000000000000000001/purust) to get efficient binaries that need no
runtime, and graphs that span CPU architectures by cross-compiling, possibly with a "bootstrap
node". Start with a preliminary port of `salmon-core`.

Every statement below is one of: **measured** (run here, steps in the experiment's README),
**read** (in salmon's or purust's source or documentation, not run) or **inferred** (a conclusion
from the two, not checked).

## Recommendation

**Do not rewrite salmon in PureScript with purust. Keep the Haskell code, and get the two things
the rewrite was for by cheaper means: a bootstrap node that picks a binary by the target's
architecture, and a static aarch64 build of today's code.**

1. **The port of the pure core works, and it is the small part.** `salmon-core`, the per-node
   `foldDag`, `fromMagma`, `stuck` and the graph fixture were ported in a day, compiled by purust
   at the first attempt, and give the same results as the Haskell code on every graph tried,
   natively and on aarch64 under emulation (measured). But `salmon-core` is 403 lines out of about
   115 000 of Haskell source (read). The cost of a rewrite is in `salmon-ops`: 75 000 lines whose
   substance is STM, processes, POSIX, an HTTP server with TLS, and `Dynamic`.
2. **For that part purust has nothing to offer but its Rust FFI.** No STM, no Unix-domain
   sockets, no delivery of OS signals, an HTTP server that looks unable to read a large request
   body (read, in the library ports). The realistic shape of "salmon in PureScript" is a
   PureScript core over a large body of hand-written Rust, which is most of the cost and risk of
   a Rust rewrite with a second language and a young compiler added.
3. **purust is five months old, has one pseudonymous author, and its first release is four days
   old** (read). 301 of its 366 commits are titled "misc". The compiler is a 440 MB prebuilt
   binary. This is not a judgement of its quality, which surprised me favourably: it is a
   statement about who would fix the next bug.
4. **It is not the efficiency win the request assumed** (measured). The binaries are small
   (3.5 MB static, against 55 MB for a static salmon binary). At 100 000 nodes the fold is 1.1 to 1.6
   times as fast as GHC's (hardly at all on graphs that share many nodes), at a million nodes 1.9 times, on small graphs slower (0.5 to 0.7) and level
   on dense graphs, for 0.8 to 2.2 times the memory. Against that:
   the same source was quadratic in one place and used 17 times the memory in another, where
   Haskell did neither, until the port was changed; and recursion depth is bounded by a fixed
   1 GiB stack that a chain of 850 000 nodes overflows. Salmon's cost is not in the fold anyway:
   a run is dominated by the processes it starts.
5. **Cross-architecture graphs do not need a rewrite.** The directive a parent sends is JSON and
   is architecture-neutral already. What is missing is (a) a binary for the other architecture
   and (b) a node that knows which one to send. Neither exists today: nothing probes the target,
   nothing verifies the copy, and no aarch64 build of salmon has ever been made (read).

What I recommend doing instead, in order:

- **Build the bootstrap node in Haskell now** (sketch below): probe the target, choose the
  matching static binary from a manifest, copy it under a content-addressed name, verify its
  SHA-256 remotely, start it. It fixes three defects of today's self-upload whatever language
  salmon is written in.
- **Produce a static aarch64 build of today's code** by running the existing musl builder on an
  arm64 machine or under emulation. Not run in this study: it is the first thing to measure.
- **Keep the experiment** as it is, unbuilt, to repeat the comparison when purust has a year and
  some users behind it.

## What was done

**Ran:**

- purust 1.0.0 (prebuilt release, checksum verified) compiling the experiment, offline, in a
  rootless container; the Rust it emitted built with cargo 1.100.1 for four targets:
  `x86_64-unknown-linux-gnu`, `x86_64-unknown-linux-musl`, `aarch64-unknown-linux-gnu`,
  `aarch64-unknown-linux-musl`.
- The x86_64 binaries in the container; the aarch64 ones under `qemu-aarch64` (user mode) in the
  container.
- The same PureScript source through the ordinary toolchain (`purs` 0.15.17, `spago` 1.0.6) and
  run on Node 22.
- A Haskell program (`experiments/purescript-purust/haskell-ref/`) printing the same lines from
  salmon's own `Salmon.Op.*` and `Test.GraphFixture`, built with GHC 9.10.3; timed on the host at first,
  and since the correction in the same container as the purust binary.
- An `Aff` probe: two CPU-bound fibers and an `AVar`.

**Did not run:**

- purust built from its source. The release binary was used.
- Anything of `salmon-ops`' effectful side in PureScript: no process, socket, HTTP, TLS, signal
  or file-system code was ported or tried. What is said about those is read, not measured.
- A real aarch64 machine. Emulation only, so no aarch64 timing below means anything.
- A static or aarch64 build of the Haskell code. The sizes quoted for it are from
  `resources/module-notes.md`.
- purust's own test suite, benchmarks and performance claims.

## Evidence

### 1. The port

| Haskell | PureScript | how it ported |
|---|---|---|
| `Salmon.Op.Graph` | `Salmon.Op.Graph` | As is. `Vertices [a]` is `Vertices (Array a)`. `Foldable`/`Traversable` written by hand. No aeson instances. |
| `Salmon.Op.OpGraph` | `Salmon.Op.OpGraph` | As is, as a `newtype` over a record. |
| `Salmon.Op.Actions` | `Salmon.Op.Actions` | As is. `Act` is a record type, `Text` is `String`. |
| `Salmon.Op.Track` | `Salmon.Op.Track` | As is. `Contravariant`, `Divide` and `Divisible` come from a pure PureScript package. |
| `Salmon.Op.Eval` | `Salmon.Op.Eval` | **Redesigned** twice (laziness, then `Cofree`; below). |
| `Salmon.Op.GraphFold`, `Salmon.FoldBranch` | same | As is. |
| `Salmon.Op.G` | | Not ported: aeson instances for `Cofree Graph`. A JSON port exists (argonaut), not tried. |
| `Salmon.Op.Ref` | `Salmon.Op.Ref` | **Redesigned**: no `hashable` (below). |
| `Salmon.Op.Dag`: `foldDag`, `record`, `fromMagma`, `stuck`, `dagEdges`, `roots`, `leaves` | `Salmon.Op.Dag` | As is but for `stuck`'s loop. `HasField "ref" ext Ref` becomes a row type, `{ ref :: Ref \| r }`, which is nicer. |
| `Salmon.Op.Dag`: `mergeDag`, `collapseInto`, `addEdge`, `transposeOf`, `sameRepresentative` | | Not ported. The last needs `Extension` and `Dynamic`. |
| `Test.GraphFixture` | `Fixture` | As is but for 64-bit arithmetic (below). |

About 1 400 lines of PureScript, 40 of Rust and 30 of JavaScript.

What needed thought:

- **Laziness is load-bearing in `expand`, and PureScript is strict.** In Haskell
  `expand = unfoldM expandOne` in `Identity` builds a lazy `Cofree`, and `foldDag` is per node
  only because it never forces the occurrences it skips. A literal port builds every occurrence:
  40 nodes of `Diamonds 2` are 32 765 cells, and 100 would never finish (measured: the
  `expand-strict` command). The port has two functions: `expandLazy`, for graphs whose evaluation
  monad is `Data.Lazy.Lazy`, and a strict `expand` for any other monad. So the pure evaluation
  monad of an `Op` changes from `Identity` to `Lazy`, visibly, in every type that mentions it.
  Every other place where salmon leans on laziness without saying so would have to be found the
  same way: by the program not terminating, or by the next item.
- **PureScript's `Cofree` is lazy in the wrong place for `foldDag`.** It is a lazy pair of head
  and tail, so reading the head of a cell builds the first layer of its tail. `foldDag` reads the
  head of every predecessor of every node it walks. With the library `Cofree` the `Layered 32 32`
  shape took 1.3 GB at 161 nodes (Haskell: 75 MB) and ran out of 8 GB at 481 (measured). The
  port now uses its own type with a separately lazy tail (`Salmon.Op.Eval.Expanded`), after which
  the two use the same memory on that shape (78 MB, and 2.2 GB each at 3 201 nodes). The
  type-checker was happy with both versions.
- **`Int` is 32-bit and wraps** (measured: `2147483647 + 1` is `-2147483648`). The fixture's
  splitmix64 draws and one multiplication that overflows had to become foreign functions. In
  salmon proper this touches `Ref` (a 64-bit hash), sizes, timestamps and every counter.
- **`Ref` cannot be ported as it is.** `mkRef` uses `hashable`, whose values are unspecified
  across versions and are 64-bit. A port needs a specified hash, and then **every `Ref` changes**:
  ledgers, plan files and statuses written by a Haskell salmon would not match a PureScript one
  (inferred). The experiment sidesteps this by using the kind and key text as the `Ref`.
- **Stack depth.** `foldDag` recurses to the depth of the graph in both languages. GHC's stack
  grows on the heap; see the measurements for what happens here.
- **Monadic loops.** `stuck`'s recursive `drain` in `ST` became an explicit `while` over
  mutable references.
- **`Text` and `ByteString`.** `String` is UTF-16 code units in PureScript's semantics (purust
  keeps that, in its own encoding). Nothing in the core cared. There is no `ByteString`:
  salmon's byte handling would go through foreign buffers.
- **Type classes, records, rank-N, kind signatures, newtype deriving, where-bound recursion,
  operators**: nothing needed changing for purust. Its frontend accepted all 140 modules
  (17 packages) the first time.

Nothing failed to port for a reason specific to purust, so the "ports to PureScript but purust
cannot compile it" column is empty for this slice. Everything compiled by purust also compiled
with `purs`, and the two binaries print the same lines.

### 2. Same results

For each configuration the Haskell reference and the purust binary print the same node count,
edge count, roots, leaves, conflicts, and the same checksums over `dagOrder`, over every
dependency list and over every dependant list, in order (measured: the digest column of the
benchmark rows is equal for all 11 configurations in the table below, and for the `demo`
graph, which is built with `inject`, `overlaid`, `>*<`, `conquer`, `mapTracked`, `bindTracked`,
`using`, `using2` and printed through `foldWithContext` and `foldBranch`). That includes
`RandomLayered` drawn from a seed, and graphs with 10% of the nodes declared twice, where the
conflicts and the last-writer representative agree.

The aarch64 static binary prints the same under `qemu-aarch64` (measured, `demo` and two folds).

### 3. Measurements

Two sets, marked where they matter.

- **Start time, fold and the Haskell and purust rows of stack depth: measured again on 2026-12-24.** One container image
  (`experiments/purescript-purust/bench/`) holds both programs; every run had 4 CPUs, 8 GB and no swap; the programs took turns,
  each once per graph and that five times over, one process at a time. Intel Xeon E5-1410 v2 at 2.8 GHz (4 cores, 8
  threads), 94 GB, Linux 7.0, otherwise idle: the load average was 0.3 to 0.6 at the start and stayed about 1
  during the fold, which is the measurement itself. No run was throttled by the CPU limit. Cells are the median, and the
  lowest and highest of the five.
- **Everything else is from 2026-12-22**: 13th Gen Intel Core i7-1370P, 8 CPUs available, 30 GB, Linux 7.0, shared, with a
  load average between 5 and 12 from other work. Read those for orders of magnitude.

Haskell: GHC 9.10.3, `-O1`, `-threaded`, default RTS options (one capability, a 4 MB nursery, the copying
collector). purust 1.0.0: release profile (`opt-level = 3`, thin LTO), glibc, mimalloc, reference
counts that are not atomic, its default 1 GiB stack. Those are what each toolchain gives without being asked, and what salmon's
binaries use. Both programs are single-threaded, so the limit on CPUs does not favour either; what other RTS options
change is in round two.

**Size and dependencies** (measured, except the last two rows):

| binary | size | stripped | stripped, gzip -6 | needs at run time |
|---|---|---|---|---|
| experiment, purust, x86_64 glibc | 4.16 MB | 3.42 MB | 1.21 MB | `libc`, `libgcc_s` (`ldd`) |
| experiment, purust, x86_64 musl | 4.21 MB | 3.52 MB | 1.26 MB | nothing: static-pie |
| experiment, purust, aarch64 glibc | 3.99 MB | 3.10 MB | 1.12 MB | `libc`, `libgcc_s` |
| experiment, purust, aarch64 musl | 4.09 MB | 3.06 MB | 1.16 MB | nothing: static |
| Aff probe, purust, x86_64 glibc (with Tokio) | 2.24 MB | | | `libc`, `libgcc_s`, `libm` |
| Haskell reference, x86_64 glibc | 24.3 MB | 16.8 MB | 3.6 MB | `libc`, `libm`, `libgmp`, `libz` |
| `salmon-migrator`, static musl (read, `resources/module-notes.md`) | 86.2 MB | 54.7 MB | 13.0 MB | nothing |
| `rs/salmon-init`, static musl (read) | | about 0.6 MB | | nothing |

Not like for like: the purust binary holds the core and a fixture; the Haskell reference links
`salmon-ops` and uses a fraction of it; `salmon-migrator` is a whole application. A ported salmon
would add its Rust dependencies (Tokio, an HTTP server, TLS) to the first rows. The order of
magnitude between the two toolchains is real: a "hello" from purust is 0.77 MB.

**Start time** (measured):

| | per run, 300 runs of the `int` command | peak RSS of that run |
|---|---|---|
| `/bin/true` in the same loop | 1.5 ms (1.4–1.5) | |
| purust, x86_64 glibc | 3.5 ms (3.3–3.5) | 7.3 MB |
| Haskell reference | 2.8 ms (2.4–2.9) | 4.6 MB |
| `salmon-migrator`, static musl (read, another machine) | 3.6 ms | 13.6 MB |

Both start in two milliseconds or less once the loop's own cost is taken off, GHC's a little sooner. (The first version had it the other way
round, 1.9 against 2.7 ms, with only the purust one in a container.) Start time is not a reason to
change anything.

**Fold** (measured). `fold` is `expandLazy`/`evalDeps` then `foldDag`, then counting its nodes
and edges, which forces it (the checksums are timed apart); time is in-process; memory is the peak resident set of the whole process,
which also runs `dagOf`, `stuck` and `fromMagma` and keeps all their results alive, in both
programs.

| shape | nodes | Haskell fold | purust fold | ratio | Haskell whole run | purust whole run | Haskell peak RSS | purust peak RSS |
|---|---|---|---|---|---|---|---|---|
| chain | 1 000 | 9 ms (9–12) | 17 ms (14–18) | 0.5x | 0.0 s | 0.0 s | 12 MB | 16 MB |
| chain | 10 000 | 125 ms (123–138) | 173 ms (162–223) | 0.7x | 0.6 s | 0.5 s | 31 MB | 68 MB |
| chain | 100 000 | 2.40 s (2.34–2.66) | 1.86 s (1.82–2.15) | 1.3x | 7.3 s | 6.1 s | 230 MB | 503 MB |
| fan | 100 000 | 2.54 s (2.50–2.81) | 1.58 s (1.52–1.83) | 1.6x | 7.1 s | 5.1 s | 259 MB | 304 MB |
| tree2 | 100 000 | 2.51 s (2.22–2.51) | 2.01 s (1.70–2.21) | 1.2x | 7.6 s | 6.5 s | 273 MB | 348 MB |
| tree2 | 1 000 000 | 35.5 s (35.0–36.1) | 18.8 s (18.5–19.1) | 1.9x | 130.7 s | 70.7 s | 2 361 MB | 3 405 MB |
| diamonds2 | 100 000 | 3.35 s (3.05–3.37) | 2.62 s (2.39–2.70) | 1.3x | 10.0 s | 7.8 s | 382 MB | 489 MB |
| layered8x2 | 100 000 | 4.06 s (4.03–4.32) | 3.50 s (3.46–3.83) | 1.2x | 12.9 s | 9.6 s | 572 MB | 594 MB |
| random8x3 | 100 000 | 7.05 s (6.76–7.15) | 6.69 s (6.67–7.30) | 1.1x | 19.1 s | 14.4 s | 971 MB | 948 MB |
| random8x3 (10% declared twice) | 30 001 | 3.87 s (3.58–3.90) | 3.60 s (3.59–3.90) | 1.1x | 5.8 s | 5.6 s | 595 MB | 482 MB |
| dense32 | 3 201 | 11.3 s (11.1–11.6) | 10.8 s (10.8–11.4) | 1.0x | 13.2 s | 12.7 s | 2 158 MB | 2 159 MB |
| dense32 | 161 | 479 ms (331–577) | 286 ms (265–290) | 1.7x | 0.6 s | 0.3 s | 74 MB | 77 MB |
| random8x3 (10% declared twice) | 4 001 | 397 ms (382–678) | 397 ms (393–614) | 1.0x | 0.5 s | 0.6 s | 65 MB | 72 MB |
| random8x3 (10% declared twice) | 8 001 | 797 ms (789–1.09 s) | 892 ms (880–1.20 s) | 0.9x | 1.1 s | 1.4 s | 122 MB | 138 MB |
| random8x3 (10% declared twice) | 16 001 | 1.60 s (1.59–1.90) | 2.12 s (1.85–2.16) | 0.8x | 2.8 s | 3.1 s | 303 MB | 267 MB |

"ratio" is Haskell's fold time over purust's: above 1, purust is faster. All the
results are equal (digests).

Reading it:

- **At 100 000 nodes purust is 1.1 to 1.6 times as fast**, and least on the graph with the most
  edges (`random8x3`). On small graphs GHC is faster: up to twice, at 1 000 nodes and 9 ms.
- **At a million nodes it is 1.9 times as fast.** GHC's time grows faster than the graph (2.5 s to 35.5 s
  for ten times the nodes; 2.0 s to 18.8 s here), which is what a copying collector does with a large live heap. A
  larger nursery takes some of that back (round two).
- **On the dense shape the two are level, and with conflicts too** (0.8 to 1.1). At 161 nodes the
  dense shape looks better for purust, with GHC's times between 331 and 577 ms: I would not read much in it.
- **Memory: 0.8 to 2.2 times GHC's.** The chain is the worst case, and deep recursion is the
  likely reason (the stack it touches stays resident; inferred). It is lower than GHC's where nodes
  are declared twice.
- **Round two times the same fold in shorter runs**, with nothing after it: 1.0 to 1.3 on the graphs with
  sharing, 1.1 to 1.8 without, 1.9 at a million nodes. The two sets agree.
- **What was wrong before.** The first version of this table had ratios of 2.1 for `diamonds2` and 1.8 for
  `layered8x2` and `random8x3`; they are 1.3, 1.2 and 1.1 here. With it went the sentence "with sharing, the
  purust binary is about twice as fast". The memory columns were right: a peak does not depend on the load, and they are
  the same to 3%. The limits themselves
  matter to neither program: with 8 CPUs and 64 GB instead, `tree2` and `random8x3` at 100 000 nodes take the same times
  (three runs). So the difference came from the busy laptop or from its processor; which, I did not separate.
- **The comparison flatters neither side exactly.** The Haskell side runs salmon's real conflict
  test (`sameRepresentative`: shorthand, help, notes, rendered dynamics) over real `Extension`s;
  the port compares shorthand and help on a three-field record. `resources/graph-profiles.md` reports 1.1 s for Haskell on the chain of
  100 000, on another machine.
- **The same PureScript on Node 22**, for scale: `tree2` 100 000 in 3.0 s, `random8x3` 100 000
  in 12.4 s, and `diamonds2` 100 000 crashes (stack). Those ran in a container with the same limits as purust's, on the laptop of
  2026-12-22, where purust took 2.0 and 4.8 s. So purust is 1.5 to 2.6 times faster than
  PureScript's reference backend on this code, not the order of magnitude its README charts
  suggest for its own benchmarks.
- **An even earlier version said purust was two to three times faster throughout.** The
  Haskell program was parsing node names with `read` inside the timed region. It is mentioned
  because it is the kind of error a comparison like this invites, in either direction.

**Stack depth** (measured; one run each, of the whole `fold` command, and all but the Node row again on 2026-12-24). The generated `main` runs the program on a thread with a 1 GiB stack
(`PURUST_STACK_SIZE` overrides it; read in the generated `main.rs`, and not in purust's
documentation).

| | deepest chain tried that folds | fails |
|---|---|---|
| Haskell, GHC, default RTS options | 1 000 000 (129 s, 2.4 GB) | 5 000 000 with 8 GB: out of memory after 172 s |
| purust, default 1 GiB stack | 700 000 (46 s, 3.4 GB) | 850 000: `thread 'purust-main' has overflowed its stack`, abort |
| purust, `PURUST_STACK_SIZE` of 8 GiB | 1 000 000 (68 s, 4.8 GB) | |
| purust, 8 MiB stack (what any other thread gets) | 4 000 | 6 000 |
| `purs` on Node 22, default | 2 000 | 4 000: `RangeError`; with `--stack-size` raised, 100 000 kills the process |

So about 1.3 kB of stack per level of graph depth (inferred from the limits). A graph a
million deep is not a real workload, but 6 000 on an ordinary thread is within reach of one, and
`Aff` workers get 256 MiB (read). The cure is the same in any strict language: rewrite the walk
with an explicit work list. GHC is the one place where the recursive version is simply fine.

**A performance cliff** (measured). The first version of the port built the conflict list with a
`do` block in the `List` monad, the direct translation of Haskell's list comprehension. With
colliding declarations the purust binary was quadratic: `random8x3` with 10% colliders took
1.1 s at 4 001 nodes, 3.4 s at 8 001 and 11.9 s at 16 001, while the same source on Node took
1.4 s, 3.4 s and 5.9 s (both in the container on the laptop). Haskell is linear there: 0.40, 0.80 and 1.60 s, measured
again on 2026-12-24. Stack samples put the time in
`Data.List.Types.bindList`. Rewriting those six lines as a fold removed it (0.40, 0.89 and 2.12 s on 2026-12-24). The point is not
that one function: it is that code which is linear in Haskell and in PureScript's reference
backend can be quadratic here, and finding it took a debugger.

**Compile times** (measured, 4 CPUs, on the loaded machine):

| step | time |
|---|---|
| purust: 140 PureScript modules to a Cargo workspace, cold | 5.5 s |
| `cargo build --release` of that workspace (146 crates), cold, x86_64 glibc | 67 s |
| the same for each further target | 74 to 113 s |
| release rebuild after editing one PureScript module | 24 to 86 s |
| Aff probe (109 modules, Tokio), cold release | 79 s |

Not measured: purust's `--dev` profile, which is what its documentation recommends for the edit
loop, and `purs`. For Haskell: building `salmon-core`, `salmon-ops` and the reference took
several minutes here and was not timed on its own; salmon's first full static build is about 14
minutes (read). Thin LTO over the whole program on every release build is the price of the
small binary: at salmon's size the release build would be minutes (inferred).

**Concurrency probe** (measured):

Two CPU-bound loops in `Aff`: 6.5 s run one after the other, 3.8 s when forked, on two
different OS threads (the probe prints them); 6.2 s forked with `PURUST_AFF_WORKERS=1`. An `AVar`
handed a value between fibers. So fibers do run in parallel. Nothing else of salmon's concurrency
needs was tried: no cancellation, no child process, no socket, nothing like the STM transactions
the drivers are made of.

### 4. purust itself

Read, in the checkout at `e2e8e49` and through the public API of its sibling repositories, unless
marked otherwise.

- **Age and bus factor.** First commit 2026-07-30, 366 commits, one author under a pseudonym,
  one release (`v1.0.0`, 2026-12-18). 13 stars, 4 forks. Four issues ever, three from one outside
  user, each a real compiler bug closed within a day. Its frontend, `mu`, is a separate compiler
  by the same author, created 2026-12-03. The same account maintains sibling backends for Go,
  PHP, Java, Ruby and .NET.
- **Licence.** MIT for purust, `mu` and the backend-optimizer fork (© Arista). The library ports
  are MIT, BSD-3 or Apache-2.0. A binary links the runtime and the ports, so it carries their
  notices (inferred; the documentation does not say).
- **Coverage of PureScript.** The documentation claims 309 of 309 active upstream compiler
  fixtures (59 excluded) and 57 library ports. Here: 140 modules from 17 packages compiled
  without a change (measured). The documented fallback for a frontend difference is a fork of
  `purs`.
- **Libraries.** A PureScript package with JavaScript FFI needs a Rust port; 57 exist, all by
  the same author, each a fork that keeps the `.js` beside the new `.rs`. Pure packages work
  from the registry (measured: `lists`, `contravariant`, `transformers` and others).
- **FFI to Rust** is the strongest part (measured, on five small functions): a `.rs` file beside
  the `.purs`, plain `pub fn`, with `Int`, `Number`, `String`, `Array`, `Maybe`, `Either`,
  `Tuple` and records bridged, `Effect` wrapped, `async fn` run on Tokio, and third-party crates
  declared in an ordinary `Cargo.toml`. `Int` is carried as `i64`.
- **Memory.** Reference counting (`Rc`, or `Arc` when `Aff` is reachable) with in-place reuse.
  "Zero GC" is accurate and means what it says: **cycles are not collected**. The `aff` port's
  README states it; the main documentation does not. A long-running `serve` is the kind of
  program where a leak of that sort matters.
- **"100% safe Rust (zero `unsafe`)"** in the README is about FFI handle patterns. The runtime
  and the templates use `unsafe` several hundred times, including `unsafe impl Send/Sync` for
  the value type. That is normal for a runtime; it is not what a quick read of the README
  suggests.
- **Concurrency.** `Aff` fibers on a pool of OS threads with Tokio for waiting; `AVar` (an
  `MVar`); `Ref`. **No STM.** Cancellation is checked between instructions and does not
  interrupt running synchronous code.
- **What salmon needs and is not there:** Unix-domain sockets (the `net` port prints "IPC
  sockets are not supported", and `listenIpc` listens on TCP), OS signal delivery (handlers
  register but nothing installs a `sigaction`; inferred from the absence), a usable HTTP server
  (no `Content-Length`, chunked or keep-alive handling found; inferred), command-line parsing (no
  optparse port). Child processes with piped and streamed output exist. HTTPS exists through
  `native-tls`, which on Linux means the system's OpenSSL and so complicates a static build
  (inferred).
- **Targets.** Linux amd64 and arm64, macOS arm64. No Windows, no 32-bit. No cross-compile
  option and no static-linking documentation: both were done here by running cargo on the
  emitted workspace (measured).
- **Supply chain.** The release has checksums, an SBOM and Sigstore provenance (not verified
  here beyond the SHA-256). The compiler makes no network call of its own (measured: it ran with
  no network), but its normal mode runs `cargo build` without `--locked`, so crate versions float
  unless a `Cargo.lock` is kept. Nothing explains the 440 MB.

### 5. Cross-architecture

**The experiment** (measured). purust has no notion of a target; the workspace it emits is
ordinary Rust, and cargo cross-compiles it. From one x86_64 container:

| target | build | ran |
|---|---|---|
| `x86_64-unknown-linux-gnu` | 67 s | natively |
| `x86_64-unknown-linux-musl` (static-pie) | 109 s | natively |
| `aarch64-unknown-linux-gnu` | 92 s | `qemu-aarch64` with the cross sysroot |
| `aarch64-unknown-linux-musl` (static) | 74 s | `qemu-aarch64` |

All four print the same result lines as the Haskell reference for the `demo` graph and for a
seeded random graph with conflicts (equal digests). What it took: the rustup targets, the Debian
cross gcc (as the linker for the glibc target, and as the C compiler for mimalloc's C code on
both aarch64 targets), and `rust-lld` for the aarch64 musl link. That last combination worked
and is nobody's documented configuration. The emulated run is 10 to 16 times slower than native,
which says nothing about a real aarch64 machine.

This is the part of the request that purust, or rather Rust, makes easy. It is also the part
that depends least on what the experiment contains: there is no TLS, no system library and no
build script in it. The ported HTTP library uses `native-tls`, which would have to be replaced
(rustls) before a static build of a real salmon linked at all (inferred).

**Today's Haskell code** (read). A static musl build for x86_64 exists and has run on Debian
guests and in busybox (`SreBox.GuestFixtures`, `config build --static`). No aarch64 build of
salmon has ever been made, the builders pin an x86_64 GHC download, and the release workflow
builds on one x86_64 runner. The cheaper routes to "a binary for the other architecture", none
of them run here:

- run the same Alpine builder on an arm64 machine (GHC publishes aarch64 Linux bindists), or on
  x86_64 under `qemu-user` with binfmt, slowly;
- GHC as a cross-compiler, which Template Haskell (`file-embed`) makes awkward.

Either gives a 55 MB static binary per architecture with no source change, where a port gives a
4 MB one after a rewrite.

## What a rewrite would cost, package by package

Line counts are raw `wc -l` of tracked Haskell, comments included (read).

| package | size | what a PureScript port means |
|---|---|---|
| `salmon-core` | 8 modules, 403 lines | Done in this experiment but for the JSON instances. Days. |
| `salmon-ops`, `Salmon.Op.*` | 18 modules, about 3 000 lines | Pure: `Dag`, `Ledger`, `Rewrite`, `Status`, `Supervision`, `Window`. Ports like `Dag` did, with the same care for laziness. `Dynamic` (carried on every op as `dynamics :: [Dynamic]`, imported by 27 files) has no counterpart: PureScript has no `Typeable`. It becomes a closed sum or an open variant, a design change that reaches every rewrite and every node that carries a marker. |
| `salmon-ops`, drivers (`Actions/*`) | 12 900 lines, of which `Serve*` is 5 800 | `Concurrent`, `Upkeep`, `Serve` are built on STM (14 files; `Upkeep` alone has 61 uses) and `async`, with `mask`/`throwTo` in 21 files. There is no STM. Either the per-node state machines are redesigned around `AVar` and message passing, or the scheduler is written in Rust behind the FFI. This is the part of salmon whose correctness was hardest to get, and the part a port would have to re-derive. |
| `salmon-ops`, builtins (`Builtin/*`) | 57 200 lines | 90 files use `System.Process`, 40 `System.Posix`. Rendering is plain text and ports mechanically; the process layer (`Binary`, `Daemon`, `Detached`: detached stdin, output routing, close-on-exec) is exactly where the ported Node APIs are thinnest. Rust FFI over `std::process`/`nix`, by hand. |
| `salmon-ops`, `serve` surface | `Serve/{Socket,Http,Events,StatusSink}`, and 11 800 lines of UI and API document | Unix socket, HTTP with TLS and tokens, server-sent events, files embedded at compile time (Template Haskell). None of it is available in PureScript on purust: all of it would be Rust (hyper or axum, rustls) behind the FFI. The UI and the OpenAPI document would stay. |
| `salmon-ops`, the rest | | aeson with `Generic` in 103 files becomes hand-written or record-derived codecs, and the JSON must stay byte-compatible (`Test/ReportJsonSpec.hs` goldens). `optparse-generic` has no port. Crypto (`jose`, `crypton`, HMAC, SHA-256, X.509) becomes Rust crates behind the FFI. |
| `salmon-ops-recipes` | 41 modules, 15 300 lines; 192 test modules, 84 400 lines | Composition of builtins: mechanical once `salmon-ops` exists. The tests are the larger job and the real asset: many pin rendered files and `Ref`s by hash, and the `Ref`s all change. Layer 2 and 3 tests drive real containers and VMs through the process layer. |
| `salmon-ops-recipes-experimental` | 12 modules, 7 900 lines | Depends on `acme-not-a-joke` and `kitchen-sink`, Haskell libraries with no counterpart. Stays in Haskell or is dropped. |
| `salmon-apps` | 40 modules, 16 100 lines | `salmon-tui` is brick: no port. The rest follows `salmon-ops`. |
| `rs/` | 7 600 lines of Rust | Unaffected. It is also the precedent: where salmon needed a small static binary (`salmon-init`, about 600 KB), it was written in Rust directly. |

In total about 115 000 lines of source and 108 000 of tests. Only the `Op` layer and the text
rendering inside the builtins are pure in the way the core is. For the rest the port is a
redesign (STM, `Dynamic`) or Rust written by hand behind an FFI. I would not put a number of
weeks on it; the honest statement is that it is a rewrite of salmon's hardest parts in two new
languages, with the existing test suite unable to referee until its own harness is ported.

## Risks

- **The compiler.** One author, five months, a release four days old. A miscompilation in a
  tool that removes data directories is found in production. The quadratic `bind` above is the
  mild form of this risk, and it appeared within the first thousand lines.
- **Semantics that differ silently.** Strictness, 32-bit `Int`, UTF-16 strings, and no
  collection of cycles. None fails at compile time.
- **Running fleets.** New `Ref`s mean a ledger, a plan file or a status from the Haskell salmon
  does not match the rewritten one. A mixed fleet (Haskell parent, PureScript child) exchanges
  `Ref`s in JSON reports.
- **Losing what Haskell gives salmon today.** STM for the drivers, laziness for the per-node
  fold, `Dynamic` for rewrites, a growable stack, a mature profiler.
- **Two toolchains for one program.** Every builtin of substance would be half PureScript and
  half Rust.
- **Doing nothing has a risk too:** today a self-upload to another architecture fails late and
  unclearly, and a 55 MB binary per hop is slow on a poor link. Both are addressed below without
  a rewrite.

## Alternatives

| | what | gives | costs |
|---|---|---|---|
| **A** (recommended) | Stay on Haskell. Static musl builds per architecture, and a bootstrap node. | No runtime dependency (already true of the musl build on x86_64). Cross-architecture graphs. | The bootstrap node, some hundreds of lines in `Nodes/Self.hs`. An aarch64 builder: the existing Alpine/GHC builder on an arm64 runner or under emulation (about 14 minutes natively on x86_64 for a first full build, read; emulated, unknown). Binaries stay around 55 MB, 8 to 13 MB compressed (read). |
| **B** | A small agent on targets (Rust, or PureScript with purust), with the Haskell salmon as the commander. | A 1 to 4 MB static binary per architecture, built for every target from one machine in minutes (measured for this experiment's binary). | An agent that can run a directive must implement every builtin's `up`/`check`/`down`: that is `salmon-ops` again. An agent that only fetches, verifies and starts the real binary is the bootstrap node of A, and needs no more than `ssh` and `sha256sum` on the target. |
| **C** | Full rewrite in PureScript with purust. | Small binaries, easy cross-compilation, a somewhat faster fold. | The table above, and the risks. |
| **D** | Full rewrite in Rust. | The same as C. | If leaving Haskell were decided, this is the comparison C has to win, and I do not think it does: most of C is Rust already, and the part that would stay PureScript (the algebra of `Track` and `Cofree`) is 400 lines. |
| **E** | Cross-compile GHC to aarch64 from x86_64. | One build machine. | A GHC cross toolchain, and Template Haskell (`file-embed` in `Serve/Http.hs`) needs an external interpreter under emulation. Not tried. Running the native builder on arm64 is simpler. |

## Sketch: the bootstrap node

**Today** (read, `Salmon.Builtin.Nodes.Self` and `Nodes/Rsync.hs`). The binary finds itself with
`readSymbolicLink "/proc/self/exe"`. `uploadSelfWith` makes the remote directory over ssh, then
copies with `rsync --copy-links --times`. `callSelfOpts` runs
`ssh … [sudo] DIR/<basename> run up|down|tree [--json]` with the JSON directive on stdin. Nothing
asks the target what it is, nothing checks the bytes that arrived (the copy node has no `check`,
and rsync compares size and time), and a target of another architecture is discovered when the
remote shell reports an exec format error, with the wrong binary left in place (inferred).

**Proposed**, as a builtin beside `Self`, in Haskell, with the same call site shape
(`uploadAndCallSelf…`):

1. **Probe.** One ssh command: `uname -s -m`, and whether `/lib/ld-musl-*` or glibc is present
   (only to report; the binaries sent are static). Run at `up` time inside the node, not at graph
   build, so the node's `Ref`, `help` and `notes` do not depend on the answer and existing
   declarations render as they do today. A directive may pin the answer for targets that cannot
   be probed.
2. **Choose.** A manifest, given as a path in the directive: one entry per target triple with a
   path and a SHA-256, all built from the same commit, with that commit recorded. Same
   architecture and no manifest: `/proc/self/exe`, as today. No entry for the probed triple: fail
   there, saying which triple is missing, before anything is copied.
3. **Deliver** to `DIR/<name>-<triple>-<first 12 of the sha>`: content-addressed, so a stale or
   foreign binary is never mistaken for the right one and two versions can coexist during a
   change. The transport stays rsync (or `scp` where rsync is absent, which is itself a
   bootstrap problem today).
4. **Verify.** `check` is `sha256sum DIR/<that name>` on the target compared with the manifest:
   equal means skip, anything else means copy. The same comparison runs after the copy and
   before the first exec. This gives the copy node the `check` it lacks, and a digest of a public
   binary is not a secret. A signature (`salmon-fleet sign` exists) would matter only if the
   manifest travelled by a path other than the commander's own ssh session.
5. **Start.** Unchanged: `run up` with the directive on stdin, or `run serve --follow` for pull
   mode. Add one thing: the child refuses a directive whose recorded commit is not its own, so a
   version skew is an error message and not a JSON parse failure.
6. **Clean up.** Older `<name>-<triple>-*` files are removed by a separate node, never by the
   copy.

What a PureScript or Rust salmon would change in this sketch: only how the manifest's binaries
are made (one machine and two minutes, against one builder per architecture) and how long the
copy takes (4 MB against 55 MB). The node, the probe and the verification are the same. That is
the argument for building it first.

## Decisions for the owner

1. **Rewrite salmon in PureScript with purust?** Options: yes, start now; no; revisit later.
   **Recommended: no, and look again in about a year**, if purust then has other maintainers or
   visible users, has documented its leak and stack behaviour, and the experiment still compiles
   and agrees.
2. **Build the bootstrap node (probe, manifest, content-addressed copy, remote SHA-256) in
   Haskell?** Options: yes; only the verification; no. **Recommended: yes**, as its own feature.
3. **Make a static aarch64 build of today's salmon?** Options: arm64 CI runner; emulated build
   on the current machine; GHC cross-compilation; not now. **Recommended: try the emulated build
   once to learn its duration and size, then an arm64 runner if it is to be routine.**
4. **Keep `experiments/purescript-purust/` in the tree?** Options: keep, unbuilt; drop after
   reading. **Recommended: keep.** It is small, nothing builds it, and it is what makes decision
   1 cheap to revisit.
5. **Is binary size itself a goal?** If 55 MB per hop is the real pain, there are two cheap
   answers before any rewrite: compress in transit (rsync `-z`; 13 MB with gzip, read), and build
   per-role binaries with the `http-server` flag off. **Recommended: say which links are slow,
   and measure the transfer there.** Note that at the commit studied `salmon-ops` does not
   compile with `http-server` off (below).

## Found on the way

- **`salmon-ops` with `-http-server` does not build** at `1c2d422` (measured: `cabal build` with
  `constraints: salmon-ops -http-server`). `Salmon.Builtin.CommandLine` uses `Http.ReadOnly`,
  `Http.ReadWrite` and `Http.withHttpServerAccess`, which the stub in `src-no-http-server` does
  not export. Nothing in the default build exercises that flag. Not fixed here.
