#!/bin/bash
# What is not a race between two programs: what the compilers accept, how long
# an edit takes to become a binary, and `--locked`.
#
# usage: checks.sh typecheck            in the `compilers` image
#        checks.sh edit RUNS            in the `edit` image
#        checks.sh edit-haskell RUNS    in the `haskell` image
#        checks.sh locked               in the `edit` image
#
# It goes in as an argument, the type-check cases as a tar in $CASES:
#
#   podman run --rm --network=none --cpus=4 --memory=8g --memory-swap=8g --cap-drop=ALL \
#     --security-opt=no-new-privileges [-e CASES="$(tar cz -C ../probes typecheck | base64 -w0)"] \
#     --entrypoint bash IMAGE -c "$(cat checks.sh)" checks.sh edit 5
set -u
export CARGO_NET_OFFLINE=true
[ "${1:-}" = edit-haskell ] || export HOME=/tmp   # cabal finds its package index in its own home
versions=$(tr " " "\n" <<< "${VERSIONS:-$(ls /purust 2>/dev/null)}")   # VERSIONS="1.2.0 1.3.1": only these

typecheck() { # every case through purs and through each purust
  local c v dag=src/Salmon/Op/DagCompact.purs last; last=$(echo "$versions" | tail -1)   # purs gets the libraries of the last
  mkdir /tmp/cases && cd /tmp/cases && echo "$CASES" | base64 -d | tar xzo && cd typecheck || exit 1
  # the whole of round two's port, with one thing taken out of DagCompact
  mutant() { mkdir "$1" && cp -r "/b/$last/round2/src" "$1/" && sed -i "$2" "$1/$dag" && ! cmp -s "$1/$dag" "/b/$last/round2/$dag" || echo "no such line: $1" >&2; }
  mutant dagcompact-unchanged '1i-- the port as it is'
  mutant dagcompact-as-in-round-two '/^foldDag$/,/^newVisits/{s/forall m e$/forall m r/;s/ref :: Ref | e }/ref :: Ref | r }/g}'
  mutant dagcompact-Adjacency-not-exported '/^  , Adjacency$/d'
  mutant dagcompact-Conflict-not-exported '/^  , Conflict$/d'
  mutant dagcompact-growTo-inferred '/^  growTo :: /d'
  mutant dagcompact-eachEdge-inferred '/^    eachEdge :: /d'
  mutant dagcompact-among-inferred '/^    among :: /d'
  mutant dagcompact-pack-inferred '/^    pack :: /d'
  printf 'case\tpurs'; for v in $versions; do printf '\tpurust %s' "$v"; done; echo
  for v in $versions; do cp -r "/b/$v/round2" "/tmp/p-$v"; done   # for its libraries
  for c in *; do
    printf '%s' "$c"
    rm -rf /tmp/o; (cd "/tmp/p-$last" && purs compile -o /tmp/o --json-errors "/tmp/cases/typecheck/$c/**/*.purs" ".spago/p/*/src/**/*.purs" \
      ".spago/p/*/*/src/**/*.purs") > /tmp/log 2>&1
    verdict $?
    for v in $versions; do
      rm -rf "/tmp/p-$v/src" "/tmp/p-$v/output"; cp -r "$c" "/tmp/p-$v/src"
      (cd "/tmp/p-$v" && "/purust/$v/bin/purust" --main Main --json-errors) > /tmp/log 2>&1
      verdict $?
    done; echo
  done
}
verdict() { # EXIT: accepted, or the codes of the errors
  local codes; codes=$(tr '}' '\n' < /tmp/log | grep -o '"errorCode":"[A-Za-z]*"' | cut -d'"' -f4 | sort | uniq -c | awk '{print $2 "x" $1}' | paste -s -d' ')
  if [ "$1" = 0 ]; then printf '\taccepted'; else printf '\trejected: %s' "${codes:-$(tail -3 /tmp/log | tr '\n\t' '  ' | cut -c1-300)}"; fi
}

row() { # WHAT ROUND COMMAND...   seconds of wall clock, and whether it worked
  local what=$1 round=$2 a b s; shift 2
  a=$(date +%s%N); "$@" > /tmp/log 2>&1; s=$?; b=$(date +%s%N)
  printf '%s\t%s\t%s\t%s\t%s\n' "$what" "$round" "$s" "$(awk -v d=$((b - a)) 'BEGIN{printf "%.2f", d / 1e9}')" "$(cut -d' ' -f1 /proc/loadavg)"
  [ $s = 0 ] || tail -5 /tmp/log | sed 's/^/# /'
}

edit() { # RUNS: round two's port, 1 file changed, to a binary; the modes take turns
  local round k v mode modes=() flags at n
  for v in $versions; do modes+=("$v:release" "$v:dev"); "/purust/$v/bin/purust" --help 2>&1 | grep -q -- --daemon && modes+=("$v:dev-daemon" "$v:release-daemon"); done
  n=${#modes[@]}
  for mode in "${modes[@]}"; do cp -r "/b/${mode%:*}/round2" "/tmp/${mode/:/-}"; done
  echo "# what, round, exit, seconds, load before the next"
  for ((round = 1; round <= $1; round++)); do
    for ((k = 0; k < n; k++)); do
      mode=${modes[(k + round - 1) % n]}; v=${mode%:*}; at=/tmp/${mode/:/-}; cd "$at" || exit 1
      flags=(--main Main -o /tmp/app); case $mode in *:dev*) flags+=(--dev) ;; esac; case $mode in *-daemon) flags+=(--daemon) ;; esac
      compile() { "/purust/$v/bin/purust" "${flags[@]}"; }
      rm -rf output /tmp/app; row "$mode cold" "$round" compile
      row "$mode nothing-changed" "$round" compile
      sed -i "s/usage: demo[0-9]*/usage: demo$round/" src/Main.purs; row "$mode Main-changed" "$round" compile
      /tmp/app nonsense | grep -q "usage: demo$round " || echo "# $mode: the binary is not the edited one"
      # the same function said in another way, back and forth
      if grep -q 'roots dag = .*List.null' src/Salmon/Op/Dag.purs; then
        sed -i '/^roots dag = /s/List.null (dependantsOf dag r)/List.length (dependantsOf dag r) == 0/' src/Salmon/Op/Dag.purs
      else sed -i '/^roots dag = /s/List.length (dependantsOf dag r) == 0/List.null (dependantsOf dag r)/' src/Salmon/Op/Dag.purs; fi
      row "$mode Dag-changed" "$round" compile
      [ "$round" = 1 ] && /tmp/app fold random8x3 1000 7 100 vertices | grep -v ^time: | md5sum | sed "s/^/# $mode, result of a fold: /"
      [ "$round" = 1 ] && echo "# $mode: binary of $(stat -c %s /tmp/app) bytes"
      case $mode in *-daemon) "/purust/$v/bin/purust" daemon status | head -3 | sed 's/^/# /'; "/purust/$v/bin/purust" daemon stop > /dev/null ;; esac
    done
  done
}

edit_haskell() { # RUNS: the reference's own Main.hs changed (its libraries are built), -O1 and -O0
  local round o; cd /repo/experiments/purescript-purust/haskell-ref || exit 1
  for o in 1 0; do cabal build --offline -O$o --builddir=/tmp/dist$o salmon-purs-ref > /tmp/log 2>&1 || { tail /tmp/log; exit 1; }; done
  for ((round = 1; round <= $1; round++)); do
    for o in 1 0; do
      sed -i "s/usage: demo[0-9]*/usage: demo$round$o/" Main.hs
      row "haskell:-O$o Main-changed" "$round" cabal build --offline -O$o --builddir=/tmp/dist$o salmon-purs-ref
      row "haskell:-O$o nothing-changed" "$round" cabal build --offline -O$o --builddir=/tmp/dist$o salmon-purs-ref
    done
  done
}

locked() {
  local v
  for v in $versions; do
    echo "== purust $v"
    rm -rf /tmp/l; cp -r "/b/$v/round2" /tmp/l; cd /tmp/l || exit 1; rm -rf output Cargo.lock
    try() { "/purust/$v/bin/purust" --main Main --dev -o /tmp/app "$@" > /tmp/log 2>&1; echo "exit $?: $(grep -iE 'error|lock' /tmp/log | head -3 | tr '\n' '|' | cut -c1-400)"; }
    echo "no Cargo.lock, --locked:     $(try --locked)"
    rm -rf output; echo "no Cargo.lock, no --locked:  $(try)"
    cp output/purust_output/Cargo.lock Cargo.lock; cp Cargo.lock /tmp/kept
    rm -rf output; echo "the lock kept, --locked:     $(try --locked)"
    cmp Cargo.lock /tmp/kept && cmp output/purust_output/Cargo.lock /tmp/kept && echo "  the lock is untouched and is the one used"
    awk 'BEGIN{RS="";ORS="\n\n"} !/name = "mimalloc"/' /tmp/kept > Cargo.lock
    rm -rf output; echo "a stale lock, --locked:      $(try --locked)"
    rm -rf output; echo "a stale lock, no --locked:   $(try)"
  done
}

case ${1:-} in
  typecheck) typecheck ;;
  edit) edit "$2" ;;
  edit-haskell) edit_haskell "$2" ;;
  locked) locked ;;
  *) echo "usage: checks.sh typecheck | edit RUNS | edit-haskell RUNS | locked" >&2; exit 2 ;;
esac
