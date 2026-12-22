#!/bin/sh
# usage: bench.sh LABEL BINARY [RUNS]
# Runs each fold configuration RUNS times (default 3) under GNU time and prints
# one tab-separated row per run:
#   label shape size collisions fold_us sums_us dagOf_us stuck_us fromMagma_us wall_s maxrss_kb digest
# fold is the expansion and the fold alone; sums is the checksums over the result.
# The digest is the md5 of the result lines (everything but the "time:" line),
# so two implementations agree exactly when their digests do.
set -u
LABEL=$1; BIN=$2; RUNS=${3:-3}
CONFIGS=${CONFIGS:-"chain:1000:0 chain:10000:0 chain:100000:0 fan:100000:0 tree2:100000:0 tree2:1000000:0 diamonds2:100000:0 layered8x2:100000:0 random8x3:100000:0 random8x3:30001:100 dense32:3201:0"}
out=$(mktemp); tim=$(mktemp)
for c in $CONFIGS; do
  shape=${c%%:*}; rest=${c#*:}; size=${rest%%:*}; coll=${rest#*:}
  i=0
  while [ $i -lt $RUNS ]; do
    i=$((i + 1))
    if /usr/bin/time -f '%e %M' -o "$tim" $BIN fold "$shape" "$size" 7 "$coll" vertices > "$out" 2>/dev/null; then
      t=$(grep '^time:' "$out" | sed 's/time: //; s/[a-zA-Z]*=//g; s/us//g; s/ /\t/g')
      d=$(grep -v '^time:' "$out" | md5sum | cut -c1-12)
      printf '%s\t%s\t%s\t%s\t%s\t%s\t%s\n' "$LABEL" "$shape" "$size" "$coll" "$t" "$(tr ' ' '\t' < "$tim" | tail -1)" "$d"
    else
      printf '%s\t%s\t%s\t%s\tFAILED\t%s\n' "$LABEL" "$shape" "$size" "$coll" "$(tail -1 "$tim" | tr ' ' '\t')"
    fi
  done
done
