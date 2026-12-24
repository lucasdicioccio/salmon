#!/bin/bash
# The whole comparison of the graph fold, purust against Haskell, in one
# container image and under one set of limits.
#
# usage: bench/compare.sh OUTPUT_DIR
#
#   PURUST_VERSION=1.0.0 PURUST_SHA256=...  the release to use (default: the studies')
#   PURUST_COMMIT=...    a commit of purust instead, through its own JavaScript build
#   RUNS=5  CPUS=4  MEMORY=8g                the published settings
#   STEPS="build facts start fold mem limits summary"   or some of them
#   FOLD=... MEM=...     other graphs, as SHAPE:SIZE:COLLISIONS_PER_MILLE
#
# Needs podman, git and python3 (for the summary), about 20 GB of disk and an
# otherwise idle machine. A clone must have the history: round one's port is
# taken from its own commit. Nothing is mounted in any container, and the
# measurements run with no network.
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd); exp=$(dirname "$here"); repo=$(git -C "$here" rev-parse --show-toplevel)
[ $# = 1 ] || { sed -n '2,/^set/p' "$0" | sed '$d;s/^# \{0,1\}//'; exit 2; }
mkdir -p "$1"; O=$(cd "$1" && pwd)

ROUND_ONE=0c05a1e4   # the commit of specs/purescript-purust-study.md
PURUST_COMMIT=${PURUST_COMMIT:-}
if [ -z "${PURUST_VERSION:-}" ]; then
  PURUST_VERSION=1.0.0 PURUST_SHA256=9e8f0e24502d1f0e6c4410dd5fd8e1c64ec45e992e344070842574a3867b4488
fi
if [ -z "$PURUST_COMMIT" ]; then : "${PURUST_SHA256:?the SHA-256 of purust-$PURUST_VERSION-linux-amd64}"; tag=v$PURUST_VERSION
else tag=${PURUST_COMMIT:0:12}; PURUST_SHA256=; fi
IMAGE=${IMAGE:-localhost/salmon-purs-compare:$tag}
RUNS=${RUNS:-5} CPUS=${CPUS:-4} MEMORY=${MEMORY:-8g}
STEPS=${STEPS:-"build facts start fold mem limits summary"}

build() {
  local ctx; ctx=$(mktemp -d); trap 'rm -rf "$ctx"' RETURN
  cp "$here"/{Containerfile,pins.mjs,measure.sh} "$ctx/"
  # the Haskell reference and what it is built from, as they are in the work tree
  mkdir -p "$ctx/repo"
  (cd "$repo" && git ls-files -z salmon-core salmon-ops salmon-ops-recipes/test/Test/GraphFixture.hs \
      experiments/purescript-purust/haskell-ref | xargs -0 cp --parents -t "$ctx/repo")
  cp "$here/haskell.freeze" "$ctx/repo/experiments/purescript-purust/haskell-ref/cabal.project.freeze"
  mkdir "$ctx/round2" && cp -r "$exp"/{src,spago.yaml} "$ctx/round2/"
  # round one at its own commit, with a `mem` command added
  mkdir "$ctx/round1" && git -C "$repo" archive "$ROUND_ONE:experiments/purescript-purust" src spago.yaml | tar x -C "$ctx/round1"
  cp "$exp"/src/Fixture/Host.* "$ctx/round1/src/Fixture/"
  (cd "$ctx/round1" && patch -p1 < "$here/round-one-mem.patch")
  podman build -t "$IMAGE" --build-arg PURUST_VERSION="$PURUST_VERSION" --build-arg PURUST_SHA256="${PURUST_SHA256:-}" \
    --build-arg PURUST_COMMIT="$PURUST_COMMIT" "$ctx"
}

measure() { # STEP [RUNS]: one container, the same limits for every program in it
  podman run --rm --network=none --cpus="$CPUS" --memory="$MEMORY" --memory-swap="$MEMORY" \
    --cap-drop=ALL --security-opt=no-new-privileges ${FOLD:+-e FOLD="$FOLD"} ${MEM:+-e MEM="$MEM"} \
    "$IMAGE" "$@" | tee "$O/$1.tsv"
}

settle() { # the load of a build, or of the last step, must not fall on the first program
  local i; for i in $(seq 30); do awk '$1 < 1.1 {f = 1} END {exit !f}' /proc/loadavg && return; sleep 10; done
  echo "warning: the machine is not idle, load $(cut -d' ' -f1-3 /proc/loadavg)" | tee -a "$O/log" >&2
}

for step in $STEPS; do
  case $step in start | fold | mem | limits) settle ;; esac
  echo "== $step: $(date -u +%FT%TZ), load $(cut -d' ' -f1-3 /proc/loadavg)" | tee -a "$O/log" >&2
  case $step in
    build) build ;;
    facts | limits) measure "$step" ;;
    start | fold | mem) measure "$step" "$RUNS" ;;
    summary) python3 -I "$here/summary.py" "$O" | tee "$O/summary.md" ;;
    *) echo "no such step: $step" >&2; exit 2 ;;
  esac
done
