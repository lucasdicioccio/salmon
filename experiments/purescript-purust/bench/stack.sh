#!/bin/bash
# How deep a chain each command of round one's port finishes (rounds five and six):
#   podman run --rm --network=none --cpus=4 --memory=8g --memory-swap=8g --cap-drop=ALL \
#     --entrypoint bash IMAGE -c "$(cat stack.sh)"        in the `bench` image
#
#   VERSIONS="1.6.1 1.6.2"   only these of the image's purusts
#   RUNS=3
#   SMALL="6000 ..."         the sizes tried with a stack of 8 MB
#   FOLD="750000 ..."        the sizes of the whole run with the default stack
#   MEM="1600000 ..."        the same, the fold alone
# Then, with 8 MB, it halves the distance between a size that finishes and one
# that does not until they are 50 nodes apart: the rows `bisect`.
cd /bench; echo "stack	round	version	command	nodes	exit	peak_kb	last line of the error"
VERSIONS=${VERSIONS:-$(ls purust)}
one() { local st=$1 r=$2 v=$3 c=$4 n=$5 e; local env=(); [ $st = default ] || env=(env PURUST_STACK_SIZE=$st)
  /usr/bin/time -q -f %M -o /tmp/t "${env[@]}" taskset -c 3 purust/$v/round1 $c chain $n 7 0 vertices > /dev/null 2> /tmp/e; e=$?
  printf '%s\t%s\t%s\t%s\t%s\t%s\t%s\t%s\n' $st $r $v $c $n $e "$(tail -1 /tmp/t)" "$(grep -v '^$' /tmp/e | tail -1 | cut -c1-100)"; return $e; }
for r in $(seq ${RUNS:-3}); do
  for n in ${SMALL:-5000 6000 7000 8000 9000 10000 11000 12000 13000 14000 16000}; do for c in mem fold; do for v in $VERSIONS; do one 8388608 $r $v $c $n; done; done; done
  for n in ${FOLD:-750000 800000 1000000 1200000 1500000}; do for v in $VERSIONS; do one default $r $v fold $n; done; done
  for n in ${MEM:-1600000 2000000}; do for v in $VERSIONS; do one default $r $v mem $n; done; done
done
for c in mem fold; do for v in $VERSIONS; do
  low=1000 high=64000
  while [ $((high - low)) -gt 50 ]; do n=$(((low + high) / 2)); if one 8388608 bisect $v $c $n > /dev/null; then low=$n; else high=$n; fi; done
  for n in $low $high; do for r in 1 2 3; do one 8388608 bisect-$r $v $c $n; done; done
done; done
exit 0
