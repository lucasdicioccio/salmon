#!/bin/sh
# usage: mem.sh LABEL RUNS COMMAND...
# Runs COMMAND SHAPE SIZE 7 COLLISIONS vertices (a `mem` command of either
# program) RUNS times per configuration and prints one tab-separated row each:
#   label shape size collisions fold_us base_kb peak_kb held_kb live_kb digest
# base is the peak resident set before the fold, peak when it finished, held
# what was resident then; live is GHC's only (0 elsewhere). The digest is of
# the counts and checksums over the result, equal when the results are.
set -u
LABEL=$1; RUNS=$2; shift 2
CONFIGS=${CONFIGS:-"chain:100000:0 fan:100000:0 tree2:100000:0 tree2:1000000:0 diamonds2:100000:0 layered8x2:100000:0 random8x3:100000:0 random8x3:30001:100 dense32:3201:0"}
out=$(mktemp)
for c in $CONFIGS; do
  shape=${c%%:*}; rest=${c#*:}; size=${rest%%:*}; coll=${rest#*:}
  i=0
  while [ $i -lt "$RUNS" ]; do
    i=$((i + 1))
    if "$@" "$shape" "$size" 7 "$coll" vertices > "$out" 2>/dev/null; then
      get() { sed -n "s/^mem:.* $1=\([0-9]*\).*/\1/p" "$out"; }
      live=$(get live)
      printf '%s\t%s\t%s\t%s\t%s\t%s\t%s\t%s\t%s\t%s\n' "$LABEL" "$shape" "$size" "$coll" \
        "$(get fold)" "$(get base)" "$(get peak)" "$(get held)" "${live:-0}" \
        "$(tail -1 "$out" | md5sum | cut -c1-12)"
    else
      printf '%s\t%s\t%s\t%s\tFAILED\n' "$LABEL" "$shape" "$size" "$coll"
    fi
  done
done
rm -f "$out"
