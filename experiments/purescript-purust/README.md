# experiments/purescript-purust

A port of `salmon-core` and of the core of `Salmon.Op.Dag` to PureScript, compiled to native
binaries with [purust](https://github.com/0x000000000000000000001/purust) (a PureScript-to-Rust
compiler), and a Haskell program that prints the same lines from salmon's own code. In
`migrator/`, a port of `salmon-migrator` on top of it, with the operations it needs. It is the
experiment behind `specs/purescript-purust-study.md` (round one: the core) and
`specs/purescript-purust-round-two.md` (round two: memory, and the migrator), which have the
findings and the recommendations, and `specs/purescript-purust-round-three.md` (purust 1.1.0 and 1.2.0
measured with the same programs, and the code as it was first written) and
`specs/purescript-purust-round-four.md` (1.2.0 and 1.3.1, and the four defects round three reported) and
`specs/purescript-purust-round-five.md` (1.6.1 against its author's ten expectations). Read those first. To run the comparison of the two again, with
this purust or another, go straight to "The comparison".

**This is not a salmon package.** It is outside `cabal.project`, outside the `rs/` cargo workspace
and outside every default build and test run: nothing here is built unless you follow the steps
below. It is kept so the measurements in the study can be repeated, not as the start of a rewrite.
No third-party source and no binary is tracked: purust, its library ports and the crates are
fetched by the steps below, at the pins recorded here.

## What is here

| path | what |
|---|---|
| `src/Salmon/Op/{Graph,OpGraph,Actions,Track,Eval,GraphFold}.purs`, `src/Salmon/FoldBranch.purs` | `salmon-core`, module for module |
| `src/Salmon/Op/Dag.purs` | `foldDag` (per node, with conflicts), `record`, `fromMagma`, `stuck`, from `salmon-ops`, on maps and lists as in Haskell |
| `src/Salmon/Op/DagCompact.purs` | the same fold over numbered nodes and flat integer arrays, with its own stack (round two) |
| `src/Salmon/Op/Ref.{purs,rs,js}` | a `Ref` as 11 characters of a 64-bit hash (round one used the whole key) |
| `src/Salmon/Op/Later.purs` | an evaluation monad that keeps nothing, beside `Lazy` (round two) |
| `src/Fixture.purs` | `Test.GraphFixture`: the same unfold, so the same graphs |
| `src/Fixture/{Mix,Host}.{purs,rs,js}` | the foreign functions: 64-bit draws, arguments, a clock; in Rust for purust and in JavaScript for the ordinary toolchain |
| `src/Main.purs` | the commands: `demo`, `fold`, `foldc`, `mem`, `leak`, `expand-strict`, `int` |
| `migrator/` | the port of `salmon-migrator`: a package of its own over `src/Salmon/`, its Rust (`src/Salmon/Host.rs`), and the scripts that compare it with the Haskell binary (`test/`) |
| `haskell-ref/` | the same commands over salmon's own `Salmon.Op.*` and `Test.GraphFixture`; a cabal project of its own |
| `probes/aff/` | two CPU-bound `Aff` fibers and an `AVar`, to see whether fibers run in parallel |
| `probes/typecheck/` | small programs `purs` accepts or rejects, to compare purust's frontend with it (rounds three and four) |
| `probes/serve/` | an HTTP server on a Unix socket, TCP or TLS that handles signals, as a static musl binary (rounds three and four) |
| `spago.yaml` | the manifest purust reads, with the purust library ports pinned by commit |
| `registry/spago.yaml` | the same package against the plain PureScript registry, for `purs` and Node |
| `Containerfile` | Rust, the cross targets, qemu-user and GNU time, pinned by image digest |
| `bench/` | the comparison with Haskell: `compare.sh` runs all of it, `Containerfile` builds the one image it runs in, `measure.sh` is what runs there, `summary.py` makes the tables; `checks.sh` is the type checks, the edit loop and `--locked`; the `*as-first-written.patch` files take two workarounds out |

## Pins

| what | pin |
|---|---|
| purust | release `v1.0.0`, `purust-1.0.0-linux-amd64`, sha256 `9e8f0e24502d1f0e6c4410dd5fd8e1c64ec45e992e344070842574a3867b4488` |
| purust source read for the study | commit `e2e8e49f162fde7769384359a3ae1e65326a88a7` (13 commits after `v1.0.0`) |
| purust library ports | the commits in `spago.yaml` (those of purust's `bootstrap-sources.json` at `v1.0.0`) |
| PureScript registry package set | `77.10.1` |
| Rust | `rust:1-trixie` at the digest in `Containerfile` (rustc 1.100.1) |
| Haskell reference | GHC 9.10.3, cabal's default `-O1`, `-threaded -rtsopts -with-rtsopts=-T`; in the comparison, the library versions of `bench/haskell.freeze` |
| ordinary toolchain | `purescript@0.15.17`, `spago@1.0.6`, Node 22 (`node:22-bookworm`) |
| crates | `mimalloc 0.1.52` and its build dependencies; the Aff probe adds `tokio 1.55.0`; the migrator the four in `migrator/Cargo.toml`, and `ryu-js 1.0.4` through the JSON port |

The purust binary is a prebuilt release (440 MB). It was not rebuilt from source.

Those are the pins of rounds one and two and of the steps below. Rounds three (1.1.0, 1.2.0) and four (1.2.0, 1.3.1) used later
releases, with the library ports each records:

| what | pin |
|---|---|
| purust 1.1.0 | commit `086b0d44e201e67e6f4e0f5d76b1c0a8e98b02ac`, `purust-1.1.0-linux-amd64`, sha256 `ddc170c29fbd50de3460c08b8777b103b6ee6ce532e0b512e4ac6fb7a5ba644c` |
| purust 1.2.0 | commit `8a84f0e9d7bc2c3fd0e07fc58d5270ec7b33077e`, `purust-1.2.0-linux-amd64`, sha256 `53607277894cfb6afd25b62d7ba8c1b40b2807e46b531a32a45e7512b9f27d9c` |
| purust 1.3.1 | commit `05164f30e387138ed128898c632989ffdac5ff41`, `purust-1.3.1-linux-amd64`, sha256 `5fba2ca13571fe0bfd9db3726c654869b4486d9d037a6b5f2771224a405596e5` |

`gh attestation verify purust-1.3.1-linux-amd64 -R 0x000000000000000000001/purust --source-ref refs/tags/v1.3.1` checks that a release was built by
that repository's workflow from its tag.

## Reproducing

purust and everything it pulls in is third-party code: the steps run it only in rootless podman
containers that mount one scratch directory and nothing else. The compiler and the build run with
`--network=none`; only the two fetch steps (spago, `cargo fetch`) have network. Run the steps from
this directory. `W` is a new, empty scratch directory.

```sh
W=$(mktemp -d)   # scratch: sources go in, binaries come out, nothing else is mounted
mkdir -p "$W/bin" "$W/exp" "$W/plain" "$W/cargo" "$W/npm"
run() { net=$1; img=$2; shift 2; podman run --rm --network="$net" --cpus=4 --memory=8g \
  --cap-drop=ALL --security-opt=no-new-privileges -v "$W":/w -e HOME=/tmp -e CARGO_HOME=/w/cargo \
  -w /w "$img" "$@"; }

# 1. the image, and purust at its pin (checked, then only ever mounted)
podman build -t localhost/salmon-purs-study:1 -f Containerfile "$W/npm"
curl -fsSL -o "$W/bin/purust" \
  https://github.com/0x000000000000000000001/purust/releases/download/v1.0.0/purust-1.0.0-linux-amd64
echo "9e8f0e24502d1f0e6c4410dd5fd8e1c64ec45e992e344070842574a3867b4488  $W/bin/purust" | sha256sum -c
chmod +x "$W/bin/purust"

# 2. the sources, and the pinned ports (spago only fetches, but wants purs on its PATH)
cp -r src spago.yaml "$W/exp/"
run pasta docker.io/library/node:22-bookworm sh -c \
  'cd /w/npm && npm install --no-audit --no-fund spago@1.0.6 purescript@0.15.17 \
   && cd /w/exp && PATH=/w/npm/node_modules/.bin:$PATH spago fetch'

# 3. PureScript -> a Cargo workspace (no network), fetch crates, build (no network)
I=localhost/salmon-purs-study:1
run none  $I sh -c 'cd /w/exp && /w/bin/purust --main Main'
run pasta $I sh -c 'cd /w/exp/output/purust_output && cargo fetch'
run none  $I sh -c 'cd /w/exp/output/purust_output && cargo build --release --offline'
B=/w/exp/output/purust_output/target/release/purust_output

# 4. run it (in the container as well)
run none $I $B demo
run none $I $B fold diamonds2 100000 7 0 vertices
run none $I $B fold random8x3 100000 7 100 vertices   # 100 per mille of the nodes declared twice
run none $I $B expand-strict diamonds2 40               # the strict expansion: per path
run none $I $B int                                      # Int is 32-bit and wraps
```

`fold SHAPE SIZE SEED COLLISIONS_PER_MILLE vertices|connect|overlay` expands lazily, folds, and
checks the result against the closed-form counts, against `dagOf` (which shares no code with the
fold) and by rebuilding it with `fromMagma`. Shapes: `chain fan tree2 diamonds2 layered8x2
random8x3 dense32`, as in `resources/graph-profiles.md`.

### The Haskell reference

```sh
(cd haskell-ref && cabal build salmon-purs-ref)
H=$(cd haskell-ref && cabal list-bin salmon-purs-ref)
$H demo
$H fold diamonds2 100000 7 0 vertices
```

This is for looking at its output. **Do not time it like this against a binary in a container**: that
is the mistake the first versions of both studies made. Use "The comparison" below.

Every line except the one starting `time:` is the same as the PureScript binary's, for the same
arguments. `int` differs on purpose: Haskell's `Int` is 64-bit.

### Cross-compiling

purust has no cross-compile option; the Cargo workspace it emits is cross-compiled with cargo.

```sh
run none $I sh -c 'cd /w/exp/output/purust_output \
  && cargo build --release --offline --target x86_64-unknown-linux-musl \
  && CC_aarch64_unknown_linux_gnu=aarch64-linux-gnu-gcc \
     CARGO_TARGET_AARCH64_UNKNOWN_LINUX_GNU_LINKER=aarch64-linux-gnu-gcc \
     cargo build --release --offline --target aarch64-unknown-linux-gnu \
  && CC_aarch64_unknown_linux_musl=aarch64-linux-gnu-gcc \
     CARGO_TARGET_AARCH64_UNKNOWN_LINUX_MUSL_LINKER=rust-lld \
     cargo build --release --offline --target aarch64-unknown-linux-musl'
run none $I qemu-aarch64 /w/exp/output/purust_output/target/aarch64-unknown-linux-musl/release/purust_output demo
```

### The ordinary PureScript toolchain (JavaScript on Node)

```sh
cp -r src "$W/plain/" && cp registry/spago.yaml "$W/plain/"
run pasta docker.io/library/node:22-bookworm sh -c \
  'cd /w/plain && PATH=/w/npm/node_modules/.bin:$PATH spago build \
   && echo "import {main} from \"./output/Main/index.js\"; main();" > run.mjs && node run.mjs demo'
```

### The comparison

```sh
bench/compare.sh "$HOME/purust-results"
```

That builds one image with, for each purust, round one's port (from its own commit, with a `mem` command added), the
same without its workaround for `List`'s bind (`first`), round two's port, and the migrator with and without its
workaround for `Array.nub`; and the Haskell reference. It runs them under one set of limits (4 CPUs, 8 GB, no swap,
no network, nothing mounted), **every program pinned to one CPU core**, and writes the rows (`*.tsv`) and the tables
(`summary.md`). The programs run one at a time and take turns on each graph, five rounds, each round starting with
another program. It needs podman, git with this repository's history, python3, about 30 GB of disk and **an otherwise
idle machine**: the load before every run is in the rows. On an 8-thread 2.8 GHz Xeon, with two purusts, the build takes about
three quarters of an hour and the measurements about two and a half. It fails when a run fails or when two programs disagree on a result.

With other purusts, side by side:

```sh
PURUSTS="1.3.1=<sha256 of purust-1.3.1-linux-amd64> 1.4.0=<...>" bench/compare.sh OUT
PURUSTS=<commit> bench/compare.sh OUT      # through the JavaScript build in its repository
STEPS="mem summary" RUNS=7 bench/compare.sh OUT   # some steps, on the image already built
CORE= bench/compare.sh OUT                 # not pinned
VERSIONS=1.3.1 PROGRAMS=compact STEPS=mem bench/compare.sh OUT   # one program of one purust in the image
LIMIT_RUNS=3 STEPS=limits bench/compare.sh OUT                    # the deep chains three times
MIGRATORS=1.6.1 STEPS=build bench/compare.sh OUT                  # the migrator with this purust only
```

Before round three nothing was pinned, and round one's port was not run on the chain of 1 000 000, where 1.0.0 overflows
its stack: with that release the script now reports those runs as failed. `bench/results/purust-1.0.0/` holds the rows
behind the first two studies and `bench/results/round-three/`, `round-four/` and `round-five/` those of the later ones: `python3 bench/summary.py DIR` prints
their tables.

The library ports move to the commits that each purust records in its `bootstrap-sources.json`; `facts.tsv` lists what
was used. The commit form needs no release: it runs the compiler's own JavaScript build, `bin/purust.js`, as committed
there, which can be older than the sources beside it. A purust that wants another package set needs `registry:` changed
in `spago.yaml` by hand.

What the columns are: `fold` runs `fold SHAPE SIZE ...` of either program, which folds and then checks
the result, keeping everything alive; `mem` runs the fold alone and reads the process's own peak
(`VmHWM`) when it is done. The time is each program's own clock around the expansion and the fold.
`haskell-c` is GHC's compacting collector and `haskell-A64m` a 64 MB nursery in place of 4 MB;
`round1-refs` is round one's fold with round two's `Ref`, `compact-lazy` and `compact` are
`DagCompact.purs` on a graph in `Lazy` and in `Later`. `NAME@1.2.0` is that program through purust 1.2.0. The head of
`bench/measure.sh` says what `conflicts`, `dedup` and `tree` are.

The type checks, the edit loop and `--locked` run in other targets of the same `Containerfile`:

```sh
cd bench
for t in compilers edit haskell; do STEPS=build TARGET=$t IMAGE=localhost/purs-$t ./compare.sh OUT; done
in_() { img=$1; shift; podman run --rm --network=none --cpus=4 --memory=8g --memory-swap=8g --cap-drop=ALL \
  --security-opt=no-new-privileges -e CASES="$(tar cz -C ../probes typecheck | base64 -w0)" \
  --entrypoint bash localhost/purs-$img -c "$(cat checks.sh)" checks.sh "$@"; }
in_ compilers typecheck; in_ edit edit 5; in_ haskell edit-haskell 5; in_ edit locked
```

What stays resident after folding and forgetting, 100 times:

```sh
run none $I $B leak compact random8x3 10000 100
run none $I $B leak cycle random8x3 10000 100         # the same through a reference cycle
```

### The migrator

```sh
mkdir -p "$W/mig/src" && cp -r src/Salmon "$W/mig/src/" && cp -r migrator/src/. "$W/mig/src/" \
  && cp migrator/spago.yaml migrator/Cargo.toml "$W/mig/"
run pasta docker.io/library/node:22-bookworm sh -c \
  'cd /w/mig && PATH=/w/npm/node_modules/.bin:$PATH spago fetch'
run none  $I sh -c 'cd /w/mig && /w/bin/purust --main Migrator.Main --single-threaded'
run pasta $I sh -c 'cd /w/mig/output/purust_output && cargo fetch'
run none  $I sh -c 'cd /w/mig/output/purust_output && cargo build --release --offline'
cp "$W/mig/output/purust_output/target/release/purust_output" "$W/bin/purs-migrator"
```

**purust 1.6.1 rejects this with `--single-threaded`; leave the flag out there** (`specs/purescript-purust-round-five.md`, "The
fault"; `probes/threads/` reproduces it). The flag is there because purust switches every reference count to an atomic one when it sees
`std::thread` in a foreign module. Here a thread only feeds a child's standard input and touches
no PureScript value. `--main Migrator.Bench` builds the loops that time the foreign functions.

`purs-migrator config migrate|template|clone ...` and `purs-migrator run up|down|tree` take the
arguments and directives of `salmon-migrator`. **It is an experiment: do not point it at a database
you care about.**

The comparison needs a real cluster, so it runs in containers of their own, with no network. The
image holds what both binaries would otherwise install; the Haskell one must be built on a
distribution whose glibc is no newer than the image's.

```sh
podman build -t localhost/salmon-purs-pg:1 -f migrator/test/Containerfile migrator/test
cp "$(cabal list-bin salmon-migrator)" "$W/bin/hs-migrator"   # after `cabal build salmon-migrator`
mkdir -p "$W/lab" && cp -r migrator/test "$W/lab/"
lab() { podman run --rm --network=none --cpus=4 --memory=4g --security-opt=no-new-privileges \
  -v "$W/bin":/bins:ro -v "$W/lab":/lab localhost/salmon-purs-pg:1 bash -c "$1"; }
lab 'bash /lab/test/scenario.sh /bins/hs-migrator /lab/hs'
lab 'bash /lab/test/scenario.sh /bins/purs-migrator /lab/purs'
lab 'bash /lab/test/scenario.sh /bins/purs-migrator /lab/crossed /bins/hs-migrator'  # its directives
for f in "$W"/lab/hs/*.{exit,schema,data,state,login,oid}; do
  cmp "$f" "$W/lab/purs/${f##*/}"; cmp "$f" "$W/lab/crossed/${f##*/}"; done   # silent when equal
python3 migrator/test/reports.py "$W/lab/hs" "$W/lab/purs"
```

`scenario.sh` lists what is compared; it drops databases and roles, so run it in a container only.
`migrator/test/graphs.py` compares `salmon-migrator run dag` with the port's `run tree`, and
`migrator/test/peak.sh` samples a command's own peak memory, and `migrator/test/chain.sh N DIR`
writes a long history to give as `--owner-root DIR`. The foreign-function loops are `Migrator.Bench`
(`call|spawn|read|nub|set N [PATH]`) and `salmon-purs-ref ffi spawn|read N [PATH]`.

### The Aff probe

```sh
mkdir "$W/aff" && cp -r probes/aff/src probes/aff/spago.yaml "$W/aff/"
run pasta docker.io/library/node:22-bookworm sh -c \
  'cd /w/aff && PATH=/w/npm/node_modules/.bin:$PATH spago fetch'
run none  $I sh -c 'cd /w/aff && /w/bin/purust --main Main'
run pasta $I sh -c 'cd /w/aff/output/purust_output && cargo fetch'
run none  $I sh -c 'cd /w/aff/output/purust_output && cargo build --release --offline \
  && ./target/release/purust_output'
```

### The server probe

```sh
podman build -t localhost/purs-serve --build-arg COMPILERS=localhost/purs-compilers --build-arg PURUST=1.3.1 probes/serve
podman run --rm --network=none --cap-drop=ALL --cpus=4 --memory=4g localhost/purs-serve
```

`PURUST` is any version in the `compilers` image; the library ports move to its commits. purust 1.1.0 also needs
`--build-arg RUST_TARGET=x86_64-unknown-linux-gnu`. The checks post about a thousand bodies and take 4 to 10 minutes.

### Cleaning up

`podman rmi localhost/salmon-purs-study:1 localhost/salmon-purs-pg:1 localhost/salmon-purs-compare:1.2.0_1.3.1` and
remove `$W`. The comparison's build also leaves untagged layers of about 20 GB, which make the next build
short: `podman image prune` drops them. `haskell-ref/dist-newstyle/` is
ignored by git.
