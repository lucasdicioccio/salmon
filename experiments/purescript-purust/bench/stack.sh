#!/bin/bash
# How deep a chain each command of round one's port finishes, in turns, 3 runs (round five):
#   podman run --rm --network=none --cpus=4 --memory=8g --memory-swap=8g --cap-drop=ALL \
#     --entrypoint bash IMAGE -c "$(cat stack.sh)"        in the `bench` image
cd /bench; echo "stack	round	version	command	nodes	exit	peak_kb	last line of the error"
one() { local st=$1 r=$2 v=$3 c=$4 n=$5 e; local env=(); [ $st = default ] || env=(env PURUST_STACK_SIZE=$st)
  /usr/bin/time -q -f %M -o /tmp/t "${env[@]}" taskset -c 3 purust/$v/round1 $c chain $n 7 0 vertices > /dev/null 2> /tmp/e; e=$?
  printf '%s\t%s\t%s\t%s\t%s\t%s\t%s\t%s\n' $st $r $v $c $n $e "$(tail -1 /tmp/t)" "$(grep -v '^$' /tmp/e | tail -1 | cut -c1-100)"; }
for r in 1 2 3; do for n in 5000 6000 7000 8000 9000 10000 11000 12000; do for c in mem fold; do for v in 1.3.1 1.6.1; do one 8388608 $r $v $c $n; done; done; done; done
for r in 1 2 3; do for v in 1.3.1 1.6.1; do for n in 1000000 1200000 1400000 1600000; do one default $r $v mem $n; done; done; done
for r in 1 2 3; do for v in 1.3.1 1.6.1; do for n in 750000 800000; do one default $r $v fold $n; done; done; done
for r in 1 2 3; do one 17179869184 $r 1.6.1 fold 1000000; done
