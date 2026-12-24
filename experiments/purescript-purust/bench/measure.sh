#!/bin/bash
# usage: measure.sh facts | start RUNS | fold RUNS | mem RUNS | limits
# Runs in the image that Containerfile builds; compare.sh starts it. Prints
# tab-separated rows on standard output, and lines starting with # for facts.
#
# One program runs at a time, and they take turns: every program once on a
# graph, then the next graph, and all of that RUNS times, each time starting
# with another program. So a slow minute of the machine falls on all of them.
#
#   fold  the `fold` command: the fold, then the checks, all results kept alive
#   mem   the `mem` command: the fold and nothing else
#   start 300 runs of the `int` command, timed together
#   limits single runs of what is expected to fail, or nearly
#
# fold_us is the program's own clock around the expansion and the fold. peak_kb
# is VmHWM read by the program when the fold is done (`mem` only); maxrss_kb is
# the same counter as the kernel reports it to GNU time when the process ends.
# The digest is of the result lines: equal between programs when the results are.
set -u
cd /bench || exit 1
SEED=7
FOLD=${FOLD:-"chain:1000:0 chain:10000:0 chain:100000:0 fan:100000:0 tree2:100000:0 tree2:1000000:0 diamonds2:100000:0 layered8x2:100000:0 random8x3:100000:0 random8x3:30001:100 dense32:3201:0 dense32:161:0 random8x3:4001:100 random8x3:8001:100 random8x3:16001:100"}
MEM=${MEM:-"chain:100000:0 fan:100000:0 tree2:100000:0 tree2:1000000:0 diamonds2:100000:0 layered8x2:100000:0 random8x3:100000:0 random8x3:30001:100 dense32:3201:0 chain:1000000:0"}
out=$(mktemp); tim=$(mktemp)

# the commands, by the name they have in the tables
program() { # KIND NAME
  case $1:$2 in
    fold:haskell) echo "./haskell fold" ;;
    fold:round1) echo "./round1 fold" ;;
    fold:compact) echo "./round2 foldc" ;;
    mem:haskell) echo "./haskell mem" ;;
    mem:haskell-c) echo "./haskell +RTS -c -RTS mem" ;;     # the compacting collector
    mem:haskell-A64m) echo "./haskell +RTS -A64m -RTS mem" ;; # a 64 MB nursery, not 4
    mem:round1) echo "./round1 mem" ;;
    mem:round1-refs) echo "./round2 mem round1" ;;          # round one's fold, round two's Ref
    mem:compact-lazy) echo "./round2 mem compact-lazy" ;;
    mem:compact) echo "./round2 mem compact" ;;
  esac
}
FOLDERS="haskell round1 compact"
MEMBERS="haskell haskell-c haskell-A64m round1 round1-refs compact-lazy compact"

one() { # KIND ROUND NAME SHAPE:SIZE:COLLISIONS COMMAND...
  local kind=$1 round=$2 name=$3 shape size coll status load fold peak digest
  IFS=: read -r shape size coll <<< "$4"; shift 4
  load=$(cut -d' ' -f1 /proc/loadavg)
  timeout 1800 /usr/bin/time -q -f '%M\t%e\t%U\t%S' -o "$tim" "$@" "$shape" "$size" $SEED "$coll" vertices > "$out" 2>/dev/null
  status=$?; fold=- peak=- digest=-
  if [ $status = 0 ]; then
    fold=$(sed -n 's/^\(mem\|time\):.*fold=\([0-9]*\)us.*/\2/p' "$out")
    if [ "$kind" = mem ]; then
      peak=$(sed -n 's/^mem:.* peak=\([0-9]*\).*/\1/p' "$out"); digest=$(tail -1 "$out" | md5sum | cut -c1-12)
    else digest=$(grep -v '^time:' "$out" | md5sum | cut -c1-12); fi
    if grep -q MISMATCH "$out"; then status=mismatch; fi
  fi
  printf '%s\t%s\t%s\t%s\t%s\t%s\t%s\t%s\t%s\t%s\t%s\t%s\n' "$kind" "$round" "$name" "$shape" "$size" "$coll" \
    "$status" "$fold" "$peak" "$(tail -1 "$tim")" "$load" "$digest"
}

turns() { # KIND RUNS CONFIGS NAMES
  local kind=$1 runs=$2 configs=$3 names round c k n
  read -ra names <<< "$4"; n=${#names[@]}
  for ((round = 1; round <= runs; round++)); do
    for c in $configs; do
      for ((k = 0; k < n; k++)); do
        name=${names[(k + round - 1) % n]}
        # its recursion overflows the 1 GiB stack here: `limits` shows it
        [ "$c" = chain:1000000:0 ] && [[ $name = round1* ]] && continue
        read -ra command <<< "$(program "$kind" "$name")"
        one "$kind" "$round" "$name" "$c" "${command[@]}"
      done
    done
  done
}

facts() {
  sed 's/^/# /' /versions/*
  echo "# $(sed -n 's/^model name.*: //p' /proc/cpuinfo | head -1), $(nproc) CPUs seen, Linux $(uname -r | cut -d. -f1,2)"
  echo "# limits: cpu.max=$(cat /sys/fs/cgroup/cpu.max) memory.max=$(cat /sys/fs/cgroup/memory.max) memory.swap.max=$(cat /sys/fs/cgroup/memory.swap.max)"
  echo "# transparent huge pages: $(cat /sys/kernel/mm/transparent_hugepage/enabled); governor: $(cat /sys/devices/system/cpu/cpu0/cpufreq/scaling_governor 2>/dev/null)"
  for b in haskell round1 round2; do echo "# $b: $(stat -c %s $b) bytes stripped, $(gzip -6 < $b | wc -c) gzipped, needs $(ldd $b | awk '/=>/{print $1}' | paste -s -d' ')"; done
  ./haskell +RTS --info | grep -E 'GHC version|RTS way' | sed 's/^/# /'
}

start() { # RUNS
  local round k names=(true haskell round1 round2) name a b command
  for ((round = 1; round <= $1; round++)); do
    for k in 0 1 2 3; do
      name=${names[(k + round - 1) % 4]}
      command=(./"$name" int); [ "$name" = true ] && command=(/bin/true)
      /usr/bin/time -q -f %M -o "$tim" "${command[@]}" > /dev/null
      a=$(date +%s%N); for ((i = 0; i < 300; i++)); do "${command[@]}" > /dev/null; done; b=$(date +%s%N)
      printf 'start\t%s\t%s\t-\t300\t-\t0\t%s\t-\t%s\t-\t-\t-\t%s\t-\n' "$round" "$name" $(((b - a) / 300000)) "$(tail -1 "$tim")" "$(cut -d' ' -f1 /proc/loadavg)"
    done
  done
}

limits() {
  one limits 1 haskell chain:1000000:0 ./haskell fold
  one limits 1 round1 chain:700000:0 ./round1 fold
  one limits 1 round1 chain:850000:0 ./round1 fold
  one limits 1 round1-stack8G chain:1000000:0 env PURUST_STACK_SIZE=8589934592 ./round1 fold
  one limits 1 round1-stack8M chain:4000:0 env PURUST_STACK_SIZE=8388608 ./round1 fold
  one limits 1 round1-stack8M chain:6000:0 env PURUST_STACK_SIZE=8388608 ./round1 fold
  one limits 1 compact-stack8M chain:1000000:0 env PURUST_STACK_SIZE=8388608 ./round2 mem compact
  one limits 1 compact chain:5000000:0 ./round2 mem compact
  one limits 1 haskell chain:5000000:0 ./haskell mem
}

case ${1:-} in
  facts) facts ;;
  start) start "$2" ;;
  fold) turns fold "$2" "$FOLD" "$FOLDERS" ;;
  mem) turns mem "$2" "$MEM" "$MEMBERS" ;;
  limits) limits ;;
  *) echo "usage: measure.sh facts | start RUNS | fold RUNS | mem RUNS | limits" >&2; exit 2 ;;
esac
status=$?
[ "$1" = facts ] || echo "# $1: $(grep -E '^(nr_periods|nr_throttled)' /sys/fs/cgroup/cpu.stat | paste -s -d' '), swap peak $(cat /sys/fs/cgroup/memory.swap.peak 2>/dev/null)"
exit $status
