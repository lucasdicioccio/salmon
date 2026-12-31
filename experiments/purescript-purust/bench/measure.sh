#!/bin/bash
# usage: measure.sh facts | limits [RUNS] | start RUNS | fold RUNS | mem RUNS | conflicts RUNS | dedup RUNS | tree RUNS
# Runs in the image that Containerfile builds; compare.sh starts it. Prints
# tab-separated rows on standard output, and lines starting with # for facts.
#
# One program runs at a time, and they take turns: every program once on a
# graph, then the next graph, and all of that RUNS times, each time starting
# with another program. So a slow minute of the machine falls on all of them.
# Every program, Haskell's too, is pinned to the CPU $CORE when that is set.
#
#   fold  the `fold` command: the fold, then the checks, all results kept alive
#   mem   the `mem` command: the fold and nothing else
#   conflicts  `fold` on graphs with nodes declared twice: round one's port with
#         its workaround for `List`'s bind (round1) and as first written (first)
#   dedup dropping the duplicates of N records, 5 times in the process: fold_us
#         is one of them. nub is `Array.nub`, in Haskell `nubOrd`; set is a `Set`
#   tree  the migrator's `run tree` on a history of N files, with its workaround
#         for `Array.nub` (mig) and as first written (mig-first), and both without
#         --single-threaded (-auto); purust only
#   start 300 runs of the `int` command, timed together
#   limits runs, one unless RUNS says more, of what is expected to fail, or nearly
#
# fold_us is the program's own clock around the expansion and the fold (in
# `tree`, the whole process). peak_kb is VmHWM read by the program when the fold
# is done (`mem` only); maxrss_kb is the same counter as the kernel reports it to
# GNU time when the process ends. The digest is of the result lines: equal
# between programs when the results are (`tree`: the same lines, in any order).
set -u
cd /bench || exit 1
SEED=7
CORE=${CORE-3}
FOLD=${FOLD:-"chain:1000:0 chain:10000:0 chain:100000:0 fan:100000:0 tree2:100000:0 tree2:1000000:0 diamonds2:100000:0 layered8x2:100000:0 random8x3:100000:0 random8x3:30001:100 dense32:3201:0 dense32:161:0 random8x3:4001:100 random8x3:8001:100 random8x3:16001:100"}
MEM=${MEM:-"chain:100000:0 fan:100000:0 tree2:100000:0 tree2:1000000:0 diamonds2:100000:0 layered8x2:100000:0 random8x3:100000:0 random8x3:30001:100 dense32:3201:0 chain:1000000:0"}
CONFLICTS=${CONFLICTS:-"random8x3:4001:100 random8x3:8001:100 random8x3:16001:100 random8x3:30001:100"}
DEDUP=${DEDUP:-"records:1000:0 records:2000:0 records:4000:0 records:8000:0 records:16000:0"}
TREE=${TREE:-"files:1000:0 files:2000:0 files:4000:0"}
out=$(mktemp); tim=$(mktemp)
pin=(); [ -n "$CORE" ] && pin=(taskset -c "$CORE")
VERSIONS=$(tr " " "\n" <<< "${VERSIONS:-$(ls purust)}")

# the commands, by the name they have in the tables: PROGRAM or PROGRAM@PURUST
program() { # KIND NAME
  local v=purust/${2#*@}
  case $1:${2%@*} in
    fold:haskell | conflicts:haskell) echo "./haskell fold" ;;
    fold:round1 | conflicts:round1) echo "$v/round1 fold" ;;
    conflicts:first) echo "$v/first fold" ;;
    fold:compact) echo "$v/round2 foldc" ;;
    mem:haskell) echo "./haskell mem" ;;
    mem:haskell-c) echo "./haskell +RTS -c -RTS mem" ;;     # the compacting collector
    mem:haskell-A64m) echo "./haskell +RTS -A64m -RTS mem" ;; # a 64 MB nursery, not 4
    mem:round1) echo "$v/round1 mem" ;;
    mem:round1-refs) echo "$v/round2 mem round1" ;;          # round one's fold, round two's Ref
    mem:compact-lazy) echo "$v/round2 mem compact-lazy" ;;
    mem:compact) echo "$v/round2 mem compact" ;;
    dedup:haskell-nub) echo "./haskell dedup nub" ;;
    dedup:haskell-set) echo "./haskell dedup set" ;;
    dedup:nub) echo "$v/first dedup nub" ;;
    dedup:set) echo "$v/first dedup set" ;;
    tree:*) echo "$v/${2%@*} run tree" ;;
  esac
}
each() { local n v; [ -n "${PROGRAMS:-}" ] && read -ra n <<< "$PROGRAMS" && set -- "${n[@]}"; for n in "$@"; do case $n in haskell*) echo "$n" ;; *) for v in $VERSIONS; do echo "$n@$v"; done ;; esac; done | paste -s -d' '; }

one() { # KIND ROUND NAME SHAPE:SIZE:COLLISIONS COMMAND...
  local kind=$1 round=$2 name=$3 shape size coll status load fold peak digest args input=/dev/null a b
  IFS=: read -r shape size coll <<< "$4"; shift 4
  args=("$shape" "$size" $SEED "$coll" vertices)
  case $kind in
    dedup) args=("$size" 5) ;;
    tree) args=() input=/tmp/tree/$size.json ;;
  esac
  load=$(cut -d' ' -f1 /proc/loadavg)
  a=$(date +%s%N)
  timeout 1800 /usr/bin/time -q -f '%M\t%e\t%U\t%S' -o "$tim" "${pin[@]}" "$@" "${args[@]}" > "$out" 2>/dev/null < "$input"
  status=$?; b=$(date +%s%N); fold=- peak=- digest=-
  if [ $status = 0 ]; then
    fold=$(sed -n 's/^\(mem\|time\):.*fold=\([0-9]*\)us.*/\2/p' "$out")
    case $kind in
      mem) peak=$(sed -n 's/^mem:.* peak=\([0-9]*\).*/\1/p' "$out"); digest=$(tail -1 "$out" | md5sum | cut -c1-12) ;;
      tree) fold=$(((b - a) / 1000)); digest=$(sort "$out" | md5sum | cut -c1-12) ;;
      dedup) digest=$(head -1 "$out" | md5sum | cut -c1-12) ;;
      *) digest=$(grep -v '^time:' "$out" | md5sum | cut -c1-12) ;;
    esac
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
        read -ra command <<< "$(program "$kind" "$name")"
        one "$kind" "$round" "$name" "$c" "${command[@]}"
      done
    done
  done
}

facts() {
  local b v
  sed 's/^/# /' /versions/*
  echo "# $(sed -n 's/^model name.*: //p' /proc/cpuinfo | head -1), $(nproc) CPUs seen, Linux $(uname -r | cut -d. -f1,2)"
  echo "# limits: cpu.max=$(cat /sys/fs/cgroup/cpu.max) memory.max=$(cat /sys/fs/cgroup/memory.max) memory.swap.max=$(cat /sys/fs/cgroup/memory.swap.max); every program pinned to CPU ${CORE:-(none)}"
  echo "# transparent huge pages: $(cat /sys/kernel/mm/transparent_hugepage/enabled); governor: $(cat /sys/devices/system/cpu/cpu0/cpufreq/scaling_governor 2>/dev/null)"
  for b in haskell purust/*/*; do echo "# $b: $(stat -c %s $b) bytes stripped, $(gzip -6 < $b | wc -c) gzipped, needs $(ldd $b | awk '/=>/{print $1}' | paste -s -d' ')"; done
  ./haskell +RTS --info | grep -E 'GHC version|RTS way' | sed 's/^/# /'
  # the most threads each program had while folding, unpinned: is any of it parallel?
  for b in ./haskell:mem $(for v in $VERSIONS; do echo "purust/$v/round1:mem purust/$v/round2:mem:round1 purust/$v/round2:mem:compact"; done); do
    read -ra command <<< "${b//:/ }"
    "${command[@]}" random8x3 100000 $SEED 0 vertices > /dev/null & v=$!; b=0
    while t=$(sed -n 's/^Threads:\t//p' /proc/$v/status 2>/dev/null) && [ -n "$t" ]; do [ "$t" -gt $b ] && b=$t; sleep 0.02; done
    echo "# threads: ${command[*]}: $b"
  done
}

start() { # RUNS
  local round k names name a b command
  read -ra names <<< "true $(each haskell round1 round2)"; n=${#names[@]}
  for ((round = 1; round <= $1; round++)); do
    for ((k = 0; k < n; k++)); do
      name=${names[(k + round - 1) % n]}
      command=("${pin[@]}" "purust/${name#*@}/${name%@*}" int)
      case $name in true) command=("${pin[@]}" /bin/true) ;; haskell) command=("${pin[@]}" ./haskell int) ;; esac
      /usr/bin/time -q -f %M -o "$tim" "${command[@]}" > /dev/null
      a=$(date +%s%N); for ((i = 0; i < 300; i++)); do "${command[@]}" > /dev/null; done; b=$(date +%s%N)
      printf 'start\t%s\t%s\t-\t300\t-\t0\t%s\t-\t%s\t-\t-\t-\t%s\t-\n' "$round" "$name" $(((b - a) / 300000)) "$(tail -1 "$tim")" "$(cut -d' ' -f1 /proc/loadavg)"
    done
  done
}

limits() { # ROUND
  local v n round=$1
  one limits "$round" haskell chain:1000000:0 ./haskell fold
  one limits "$round" haskell chain:2000000:0 ./haskell mem
  one limits "$round" haskell chain:5000000:0 ./haskell mem
  for v in $VERSIONS; do
    for n in 700000 850000 1000000; do one limits "$round" "round1@$v" chain:$n:0 "purust/$v/round1" fold; done
    for n in 2000000 3000000; do one limits "$round" "round1-mem@$v" chain:$n:0 "purust/$v/round1" mem; done
    for n in 4000 6000 8000 12000 16000 24000; do
      one limits "$round" "round1-stack8M@$v" chain:$n:0 env PURUST_STACK_SIZE=8388608 "purust/$v/round1" fold; done
    one limits "$round" "compact-stack8M@$v" chain:1000000:0 env PURUST_STACK_SIZE=8388608 "purust/$v/round2" mem compact
    one limits "$round" "compact@$v" chain:5000000:0 "purust/$v/round2" mem compact
  done
}

tree() { # RUNS: the same directive for all of them, written here
  local c n names= first; first=purust/$(echo "$VERSIONS" | head -1)/mig
  mkdir -p /tmp/tree/su; echo 'SELECT 1;' > /tmp/tree/su/tip.sql
  for c in $TREE; do n=${c#*:}; n=${n%:*}
    bash chain.sh "$n" "/tmp/tree/$n"
    "$first" config migrate --db appdb --db-owner app --db-passfile secrets/app.pass --superuser-root /tmp/tree/su --owner-root "/tmp/tree/$n" > "/tmp/tree/$n.json" || exit 1
  done
  for n in $(each mig mig-first mig-auto mig-first-auto); do
    if [ -x "purust/${n#*@}/${n%@*}" ]; then names="$names $n"; else echo "# not built: $n"; fi; done
  turns tree "$1" "$TREE" "$names"
}

case ${1:-} in
  facts) facts ;;
  start) start "$2" ;;
  fold) turns fold "$2" "$FOLD" "$(each haskell round1 compact)" ;;
  mem) turns mem "$2" "$MEM" "$(each haskell haskell-c haskell-A64m round1 round1-refs compact-lazy compact)" ;;
  conflicts) turns conflicts "$2" "$CONFLICTS" "$(each haskell round1 first)" ;;
  dedup) turns dedup "$2" "$DEDUP" "$(each haskell-nub haskell-set nub set)" ;;
  tree) tree "$2" ;;
  limits) for ((r = 1; r <= ${2:-1}; r++)); do limits "$r"; done ;;
  *) echo "usage: measure.sh facts | limits [RUNS] | start|fold|mem|conflicts|dedup|tree RUNS" >&2; exit 2 ;;
esac
status=$?
[ "$1" = facts ] || echo "# $1: $(grep -E '^(nr_periods|nr_throttled)' /sys/fs/cgroup/cpu.stat | paste -s -d' '), swap peak $(cat /sys/fs/cgroup/memory.swap.peak 2>/dev/null)"
exit $status
