#!/bin/bash
# The whole comparison of the graph fold, purust against Haskell, in one
# container image and under one set of limits.
#
# usage: bench/compare.sh OUTPUT_DIR
#
#   PURUSTS="1.6.1=SHA256 1.6.2=SHA256"      the releases to use, side by side
#                        (the default: round six's), or a commit of purust,
#                        without "=", through its own JavaScript build
#   RUNS=5  CPUS=4  MEMORY=8g                the published settings
#   CORE=3               every program is pinned to this one CPU; empty: not pinned
#   STEPS="build facts start fold mem conflicts dedup tree limits summary"   or some
#   MIGRATORS="1.6.1"    build the migrator with only these; empty: with all
#   VERSIONS="1.3.1 1.6.1"   only these of the image's purusts
#   PROGRAMS="compact"   only these programs, by the names of the tables
#   LIMIT_RUNS=1         how often each graph of `limits` is run
#   FOLD=... MEM=... CONFLICTS=... DEDUP=... TREE=...   other graphs and sizes
#
# Needs podman, git and python3 (for the summary), about 30 GB of disk and an
# otherwise idle machine. A clone must have the history: round one's port is
# taken from its own commit. Nothing is mounted in any container, and the
# measurements run with no network.
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd); exp=$(dirname "$here"); repo=$(git -C "$here" rev-parse --show-toplevel)
[ $# = 1 ] || { sed -n '2,/^set/p' "$0" | sed '$d;s/^# \{0,1\}//'; exit 2; }
mkdir -p "$1"; O=$(cd "$1" && pwd)

ROUND_ONE=0c05a1e4   # the commit of specs/purescript-purust-study.md
PURUSTS=${PURUSTS:-"1.3.1=5fba2ca13571fe0bfd9db3726c654869b4486d9d037a6b5f2771224a405596e5 1.6.1=1ea9cab3e10fa153fad78a8de7677496526fea280f0240cb269ae9f2abb3ef35 1.6.2=7ba7830640cf72e15328c3c1b2c629a7eb508f5ab4d10f27f77fcb7f245e3793"}
tag=$(for p in $PURUSTS; do printf %s_ "${p%%=*}"; done); tag=${tag%_}
IMAGE=${IMAGE:-localhost/salmon-purs-compare:$tag}
RUNS=${RUNS:-5} CPUS=${CPUS:-4} MEMORY=${MEMORY:-8g} CORE=${CORE-3}
STEPS=${STEPS:-"build facts start fold mem conflicts dedup tree limits summary"}
TARGET=${TARGET:-bench}   # or `compilers`, `edit`, `haskell`: the images checks.sh wants

build() {
  local ctx; ctx=$(mktemp -d); trap 'rm -rf "$ctx"' RETURN
  cp "$here"/{Containerfile,pins.mjs,measure.sh} "$exp/migrator/test/chain.sh" "$ctx/"
  # the Haskell reference and what it is built from, as they are in the work tree
  mkdir -p "$ctx/repo"
  (cd "$repo" && git ls-files -z salmon-core salmon-ops salmon-ops-recipes/test/Test/GraphFixture.hs \
      experiments/purescript-purust/haskell-ref | xargs -0 cp --parents -t "$ctx/repo")
  cp "$here/haskell.freeze" "$ctx/repo/experiments/purescript-purust/haskell-ref/cabal.project.freeze"
  mkdir -p "$ctx/src/round2" && cp -r "$exp"/{src,spago.yaml} "$ctx/src/round2/"
  # round one at its own commit, with a `mem` command added
  mkdir "$ctx/src/round1" && git -C "$repo" archive "$ROUND_ONE:experiments/purescript-purust" src spago.yaml | tar x -C "$ctx/src/round1"
  cp "$exp"/src/Fixture/Host.* "$ctx/src/round1/src/Fixture/"
  (cd "$ctx/src/round1" && patch -p1 < "$here/round-one-mem.patch")
  # the same without its workaround for `List`'s bind, and with a `dedup` command
  cp -r "$ctx/src/round1" "$ctx/src/first" && (cd "$ctx/src/first" && patch -p1 < "$here/as-first-written.patch")
  # the migrator, with and without its workaround for `Array.nub`
  mkdir -p "$ctx/src/mig/src" && cp -r "$exp"/src/Salmon "$exp"/migrator/src/. "$ctx/src/mig/src/"
  cp "$exp"/migrator/{spago.yaml,Cargo.toml} "$ctx/src/mig/"
  cp -r "$ctx/src/mig" "$ctx/src/mig-first" && (cd "$ctx/src/mig-first" && patch -p1 < "$here/migrator-as-first-written.patch")
  podman build -t "$IMAGE" --target "$TARGET" --build-arg PURUSTS="$PURUSTS" --build-arg MIGRATORS="${MIGRATORS:-}" "$ctx"
}

measure() { # STEP [RUNS]: one container, the same limits for every program in it
  podman run --rm --network=none --cpus="$CPUS" --memory="$MEMORY" --memory-swap="$MEMORY" \
    --cap-drop=ALL --security-opt=no-new-privileges -e CORE="$CORE" ${FOLD:+-e FOLD="$FOLD"} ${MEM:+-e MEM="$MEM"} \
    ${CONFLICTS:+-e CONFLICTS="$CONFLICTS"} ${DEDUP:+-e DEDUP="$DEDUP"} ${TREE:+-e TREE="$TREE"} \
    ${VERSIONS:+-e VERSIONS="$VERSIONS"} ${PROGRAMS:+-e PROGRAMS="$PROGRAMS"} \
    "$IMAGE" "$@" | tee "$O/$1.tsv"
}

settle() { # the load of a build, or of the last step, must not fall on the first program
  local i; for i in $(seq 30); do awk '$1 < 1.1 {f = 1} END {exit !f}' /proc/loadavg && return; sleep 10; done
  echo "warning: the machine is not idle, load $(cut -d' ' -f1-3 /proc/loadavg)" | tee -a "$O/log" >&2
}

for step in $STEPS; do
  case $step in build | facts | summary) ;; *) settle ;; esac
  echo "== $step: $(date -u +%FT%TZ), load $(cut -d' ' -f1-3 /proc/loadavg)" | tee -a "$O/log" >&2
  case $step in
    build) build ;;
    facts) measure "$step" ;;
    limits) measure "$step" "${LIMIT_RUNS:-1}" ;;
    start | fold | mem | conflicts | dedup | tree) measure "$step" "$RUNS" ;;
    summary) python3 -I "$here/summary.py" "$O" | tee "$O/summary.md" ;;
    *) echo "no such step: $step" >&2; exit 2 ;;
  esac
done
