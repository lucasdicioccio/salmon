#!/bin/bash
# The whole of round six on a machine of its own (specs/purescript-purust-round-six.md):
# it builds, measures one thing at a time and writes as it goes. Started again, it
# goes on after the last step that ended. Nothing else may run on the machine.
#
# usage: round-six.sh WORK_DIR STEP...
#   WORK_DIR/out gets the results, WORK_DIR/log what the builds say,
#   WORK_DIR/steps a line for the beginning and the end of each step, with its seconds.
#   WORK_DIR/v holds `gh` and the attestations of the releases, for the step `verify`.
set -uo pipefail
here=$(cd "$(dirname "$0")" && pwd); W=$(realpath "$1"); shift
O=$W/out; export TMPDIR=$W/tmp; mkdir -p "$O" "$W/log" "$W/tmp" "$W/done"
cd "$here" || exit 1
V="1.3.1 1.6.1 1.6.2"; I=localhost/purs6
export PURUSTS="1.3.1=5fba2ca13571fe0bfd9db3726c654869b4486d9d037a6b5f2771224a405596e5 1.6.1=1ea9cab3e10fa153fad78a8de7677496526fea280f0240cb269ae9f2abb3ef35 1.6.2=7ba7830640cf72e15328c3c1b2c629a7eb508f5ab4d10f27f77fcb7f245e3793"
commits="1.3.1=05164f30e387138ed128898c632989ffdac5ff41 1.6.1=451a2066474556c5c98db536f63e92cd899cb37e 1.6.2=e2cf0ab58934b97ce5940ffd2fccbcd4e1326005"
limits=(--rm --network=none --cpus=4 --memory=8g --memory-swap=8g --cap-drop=ALL --security-opt=no-new-privileges)
bench=(podman run "${limits[@]}" --entrypoint bash $I-bench)
checks() { local i=$1; shift; podman run "${limits[@]}" -e VERSIONS="$V" -e CASES="${CASES:-}" --entrypoint bash $I-$i -c "$(cat checks.sh)" checks.sh "$@"; }
compare() { local to=$1 s=$2; shift 2; env IMAGE=$I-bench VERSIONS="$V" STEPS="$s" "$@" ./compare.sh "$to" > /dev/null; }

step_verify() { # the releases, before any of them is started; no credentials
  local p v
  for p in $commits; do v=${p%%=*}
    local sha; sha=$(tr ' ' '\n' <<< "$PURUSTS" | sed -n "s/^$v=//p")
    curl -fsSL -o "$W/v/p-$v" "https://github.com/0x000000000000000000001/purust/releases/download/v$v/purust-$v-linux-amd64" || return
    (cd "$W/v" && echo "$sha  p-$v" | sha256sum -c) || return
    (cd "$W/v" && HOME=$W/tmp GH_TOKEN=none ./gh attestation verify "p-$v" -R 0x000000000000000000001/purust --bundle "att-$v.jsonl" \
      --source-ref "refs/tags/v$v" --source-digest "${p#*=}" --format json --jq '.[].verificationResult.signature.certificate|[.sourceRepositoryURI,.sourceRepositoryRef,.sourceRepositoryDigest,.buildSignerURI,.runnerEnvironment]|join(" ")') || return
    echo "$v: sum and attestation in order"; rm "$W/v/p-$v"
  done
}
build() { env TARGET="$1" IMAGE=$I-$1 STEPS=build ./compare.sh "$O"; }
step_build-compilers() { build compilers; }
step_build-edit() { build edit; }
step_build-haskell() { build haskell; }
step_build-bench() { build bench; }
step_build-serve() { local v; for v in $V; do podman build -t $I-serve:$v --build-arg COMPILERS=$I-compilers --build-arg PURUST=$v ../probes/serve || return; done; }
step_build-pg() { podman build -t $I-pg -f ../migrator/test/Containerfile ../migrator/test; }

# the three fixes first
step_threads() { podman run "${limits[@]}" -e VERSIONS="$V" -v "$here/../probes/threads:/threads:ro" --entrypoint bash $I-edit /threads/check.sh > "$O/threads.txt"; }
step_tree() { compare "$O" "facts tree" RUNS=5; }
step_migrator() { # round two's scenario against a real PostgreSQL: 1.6.2 with the flag, beside 1.3.1
  local c v b; rm -rf "$W/lab"; mkdir -p "$W/lab" "$W/bins"; cp -r ../migrator/test "$W/lab/"
  c=$(podman create $I-bench) && podman cp "$c:/bench/purust" "$W/bins/" && podman rm "$c" > /dev/null || return
  for b in 1.3.1/mig 1.6.1/mig-auto 1.6.2/mig 1.6.2/mig-auto; do
    podman run --rm --network=none --cpus=4 --memory=4g --security-opt=no-new-privileges -v "$W/bins":/bins:ro -v "$W/lab":/lab $I-pg \
      bash -c "$(printf 'bash /lab/test/scenario.sh /bins/purust/%s /lab/%s' "$b" "${b/\//-}"); chmod -R a+rX /lab" || return
  done
  (cd "$W/lab" && for d in 1.6.1-mig-auto 1.6.2-mig 1.6.2-mig-auto; do local same=0 other=0
    for f in 1.3.1-mig/*.{exit,schema,data,state,login,oid}; do if cmp -s "$f" "$d/${f##*/}"; then same=$((same + 1)); else other=$((other + 1)); echo "$d: differs from 1.3.1: ${f##*/}"; fi; done
    echo "$d: $same files as with 1.3.1, $other not"; done; grep . 1.6.2-mig/*.exit) > "$O/migrator-postgres.txt"
}
step_stack() { "${bench[@]}" -c "$(cat stack.sh)" > "$O/stack.tsv"; }
# the matrix
step_start() { compare "$O" start RUNS=5; }
step_mem() { compare "$O" mem RUNS=5; }
step_fold() { compare "$O" fold RUNS=5; }
step_conflicts() { compare "$O" "conflicts" RUNS=5; }
step_dedup() { compare "$O" dedup RUNS=15; }
step_limits() { compare "$O" limits LIMIT_RUNS=3; }
step_summary() { compare "$O" summary; }
step_edit() { checks edit edit 5 > "$O/edit.tsv"; }
step_edit-haskell() { checks haskell edit-haskell 5 > "$O/edit-haskell.tsv"; }
step_locked() { checks edit locked > "$O/locked.txt"; }
step_leak() { local v h; for v in $V; do for h in round1 compact acyclic cycle; do
  echo "$v $h: $(podman run "${limits[@]}" --entrypoint /bench/purust/$v/round2 $I-bench leak $h random8x3 10000 100 | paste -s -d' ')"; done; done > "$O/leak.txt"; }
step_serve() { local v; for v in $V; do podman run --rm --network=none --cap-drop=ALL --cpus=4 --memory=4g $I-serve:$v > "$O/serve-$v.txt" 2>&1; done; }
step_typecheck() { CASES="$(tar cz -C ../probes typecheck | base64 -w0)" checks compilers typecheck > "$O/typecheck.tsv"; }
step_sizes() { local c; mkdir -p "$W/bins"; c=$(podman create $I-bench) && podman cp "$c:/bench/purust" "$W/bins/" && podman rm "$c" > /dev/null || return
  podman run "${limits[@]}" -v "$W/bins":/x:ro --entrypoint bash $I-edit -c 'cd /x/purust; for b in */*; do echo "$b .text $(readelf -SW $b | sed "s/^ *\[ *[0-9]*\] *//" | awk "\$1==\".text\"{print \$5}" | xargs -I{} printf "%d" 0x{}) file $(stat -c %s $b)"; done' > "$O/code-size.txt"
  podman run "${limits[@]}" --entrypoint sh $I-compilers -c 'stat -c "%n %s" /purust/*/bin/purust-native' >> "$O/code-size.txt"; }
# the small part that is also run on another machine, to compare what a task costs
PART="tree2:1000000:0 random8x3:100000:0"
step_part-fold() { mkdir -p "$O/part"; compare "$O/part" fold RUNS=2 FOLD="$PART"; }
step_part-mem() { compare "$O/part" mem RUNS=2 MEM="$PART" PROGRAMS="haskell round1 round1-refs compact"; }
step_part-edit() { checks edit edit 1 > "$O/part/edit.tsv"; }

at() { echo "$(date -u +%FT%TZ) $*" >> "$W/steps"; }
for s in "$@"; do
  [ -e "$W/done/$s" ] && continue
  for i in $(seq 30); do awk '$1 < 0.6 {f = 1} END {exit !f}' /proc/loadavg && break; sleep 10; done
  at "begin $s"; t=$(date +%s)
  if "step_$s" > "$W/log/$s.log" 2>&1; then touch "$W/done/$s"; at "end $s ok $(($(date +%s) - t))"
  else at "end $s FAILED $(($(date +%s) - t))"; case $s in build-compilers | build-bench | verify) at "STOPPED"; exit 1 ;; esac; fi
done
at "ALL DONE"
