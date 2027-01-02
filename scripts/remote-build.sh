#!/usr/bin/env bash
# Build and test a commit of salmon on another machine, over ssh, in a rootless podman container,
# or with --vm in a virtual machine made for the run and gone after it.
# See --help, and resources/remote-build.md for the guide. Self-test: scripts/remote-build-test.sh
set -uo pipefail

# haskell:9.10.3
IMAGE=docker.io/library/haskell@sha256:61f92129747dfe41ce9d701e7b1ed04cdd82248466abc8757067fe5fab748633
MAX_CPUS=4
IDLE=120       # seconds without a word from here after which the container ends itself
TIME_LIMIT=14400

usage() {
  cat <<'USAGE'
usage: scripts/remote-build.sh [options] [COMMIT]     build and test COMMIT (default: HEAD)
       scripts/remote-build.sh [--store NAME] size    show how big the kept store is
       scripts/remote-build.sh [--store NAME] clear   delete the kept store
       scripts/remote-build.sh vm-image [COMMIT]      make the image the virtual machines start from
                                                      (default: origin/master)
       scripts/remote-build.sh vm-status              show that image, and the machines running
       scripts/remote-build.sh summary LOG            print the summary of a fetched log again

Only what is committed is sent; nothing has to be pushed. The container gets the source and the
kept store, no file of the machine, no key and no agent. It needs the network, for packages.
It has no podman, systemd or KVM: the tests that need them are LEFT OUT and listed by name.
With --vm they run: a virtual machine has all three, and starts with a recent master already built.

  --vm                a throwaway virtual machine, not the container. Its size is set there
  --qemu-tests        with --vm: also the tests that start virtual machines of their own (long)

  --init-tests WHAT   with --qemu-tests: first make there what the tests that boot salmon-init need.
                      boot: for Test.InitBootVmSpec; all: for Test.InitReattachVmSpec and
                      Test.FollowSwitchVmSpec too (long); machine: only for
                      Test.SmallMachineVmSpec, Test.GeneralMachineVmSpec
                      and Test.InitCppVmSpec; role: only for
                      Test.DatabaseMachineVmSpec; fleet: only for
                      Test.FleetMachineVmSpec

  --suite PACKAGE     test this package (repeatable; default: salmon-ops-recipes)
  --no-tests          build only
  -p PATTERN          only the tests matching this tasty pattern
  --fresh-tree        rebuild salmon itself from nothing; compiled dependencies are still reused
  --store NAME        use another kept store (default: main); one store serves one run at a time
  --cpus N            1 to 4 (default 4)
  --memory SIZE       memory limit (default 16g)
  --index-state TIME  state of the package index (default 2026-12-15T00:00:00Z)
  --logs DIR          where to put log and summary (default: dist-newstyle/remote-build/RUN)
  -v, --verbose       show the whole log while it runs, not only the stages
  -h, --help

The machine is named by the environment, or by the shell file ~/.config/salmon/remote-build.conf
(another path: SALMON_REMOTE_BUILD_CONF), never in the repository:

  SALMON_REMOTE_BUILD_HOST=user@host
  SALMON_REMOTE_BUILD_SSH_OPTS="-i KEY -o IdentitiesOnly=yes ..."    (split on spaces)

Exit code: that of the build or tests (0: all that ran there passed). Else 64 bad arguments,
65 uncommitted changes, 69 no podman or no image there, 70 the virtual machine did not work or its
disk was full, 74 the run was cut short, 75 the store or every virtual machine is in use, 130 interrupted.
USAGE
}

die() { # die CODE MESSAGE
  echo "remote-build: $2" >&2
  exit "$1"
}

# ---- the summary: a log in, text out ---------------------------------------------------------

summary() { # summary LOG
  awk '
    function secs(s) { return int(s / 60) "m" sprintf("%02d", s % 60) "s" }
    /^@@remote-build / {
      if ($3 == "commit") commit = substr($0, index($0, " commit ") + 8)
      else if ($3 == "pattern") pattern = substr($0, index($0, " pattern ") + 9)
      else if ($3 == "stage") { at = $4; if (at ~ /^test:/) { suite = substr(at, 6); suites[++nsuites] = suite } }
      else if ($3 == "done") { times[++ntimes] = sprintf("%-32s %8s%s", $4, secs($6), $5 == 0 ? "" : "   FAILED (exit " $5 ")"); at = "" }
      else if ($3 == "disk-full") full = 1
      else if ($3 == "exit" && code == "") code = $4
      next
    }
    at !~ /^test:/ { next }
    { aside = sub(/^.*@@err /, "") } # stderr of the tests; the rest is the console
    aside && match($0, /^@@test (begin|end ok|end fail|why) /) {
      what = substr($0, RSTART + 7, RLENGTH - 8); rest = substr($0, RSTART + RLENGTH)
      if (what == "begin") { test = rest; begun[suite]++ }
      else if (what == "why") why[failedat] = rest
      else { if (what == "end fail") { failed[++nfailed] = rest; failedat = nfailed; failures[suite]++ } ; test = "" }
      next
    }
    match($0, /SKIPPED(:| \()/) {
      reason = substr($0, RSTART); sub(/^SKIPPED:? */, "", reason)
      if (!(reason in seen)) { seen[reason] = 1; reasons[++nreasons] = reason }
      if (test == "" || !aside) { unnamed[reason]++; nunnamed++ }
      else if (!((test, reason) in had)) {
        had[test, reason] = 1; names[reason] = names[reason] "      " test "\n"
        if (!(test in out)) { out[test] = 1; left[suite]++; nleft++ }
      }
    }
    /^All [0-9]+ tests passed/ { total[suite] = $2; took[suite] = $5 }
    /^[0-9]+ out of [0-9]+ tests failed/ { total[suite] = $4; bad[suite] = $1; took[suite] = $7 }
    END {
      print "commit " commit
      if (code == "") print "CUT SHORT: the run did not reach its end; nothing below is a result."
      if (full) print "THE DISK OF THE VIRTUAL MACHINE WAS FULL: the run was ended there; nothing below is a result."
      for (i = 1; i <= nsuites; i++) {
        s = suites[i]
        if (!(s in total)) { print s ": NO RESULT, the suite did not reach its end"; continue }
        print s ": " total[s] - left[s] - bad[s] " passed, " bad[s] + 0 " failed, " left[s] + 0 " LEFT OUT, of " total[s] " tests " took[s]
        if (begun[s] != total[s]) print "  the names below are incomplete: " begun[s] + 0 " of " total[s] " tests named themselves"
        if (bad[s] + 0 != failures[s] + 0) print "  only " failures[s] + 0 " of its " bad[s] + 0 " failures are named below: look for FAIL in the log"
      }
      if (pattern != "") print "ONLY the tests matching: " pattern
      if (!nsuites) print "NO TESTS were run"
      else if (nleft + nunnamed) print "NOT THE FULL SUITE: what is left out below still has to run on a machine with podman, systemd and KVM"
      if (nfailed) {
        print "\nfailed there:"
        for (i = 1; i <= nfailed; i++) { print "  " failed[i]; if (i in why) print "      " why[i] }
      }
      for (pass = 1; pass <= 2; pass++) {
        head = pass == 1 ? "left out there, wholly or in part, by reason:" : "left out because a variable was not set, as in any ordinary run:"
        for (i = 1; i <= nreasons; i++) {
          r = reasons[i]
          if ((r ~ /SALMON_[A-Z_]+( is not|=)|set SALMON_/) != (pass == 2)) continue
          if (head != "") { print "\n" head; head = "" }
          print "  " r; printf "%s", names[r]
          if (r in unnamed) print "      (" unnamed[r] " times, by tests that did not name themselves)"
        }
      }
      print "\ntimes:"
      for (i = 1; i <= ntimes; i++) print "  " times[i]
      print "\nexit " (code == "" ? "none" : code)
    }' "$1"
}

# ---- the other machine -----------------------------------------------------------------------

load_config() {
  local conf=${SALMON_REMOTE_BUILD_CONF:-$HOME/.config/salmon/remote-build.conf}
  # shellcheck disable=SC1090
  if [ -z "${SALMON_REMOTE_BUILD_HOST:-}" ] && [ -r "$conf" ]; then . "$conf"; fi
  [ -n "${SALMON_REMOTE_BUILD_HOST:-}" ] ||
    die 64 "which machine? set SALMON_REMOTE_BUILD_HOST, or write it in $conf (see --help)"
  read -r -a SSH_OPTS <<<"${SALMON_REMOTE_BUILD_SSH_OPTS:-}"
}

# remote SCRIPT ARG...: run a bash script there; stdin is passed on, so mind it. The login shell
# there may be any POSIX one, so the words are quoted for it here (printf %q writes for bash only).
remote() {
  local line="bash -c" word quote="'\\''"
  for word in "$1" remote-build "${@:2}"; do line+=" '${word//\'/$quote}'"; done
  exec ssh -T -a -x -o BatchMode=yes -o StrictHostKeyChecking=yes -o ConnectTimeout=15 \
    -o ServerAliveInterval=15 -o ServerAliveCountMax=4 "${SSH_OPTS[@]}" "$SALMON_REMOTE_BUILD_HOST" "$line"
}

# The container's name is the lock on the store: podman gives a name once, and the name goes with
# the container, however that ended.
# shellcheck disable=SC2016
START='
  volume=$1 run=$2 image=$3 cpus=$4 memory=$5 limit=$6 inside=$7; shift 7
  command -v podman >/dev/null || { echo "no podman on this machine"; exit 69; }
  case $(podman container inspect -f "{{.State.Status}}" "$volume" 2>/dev/null) in
    "") ;;
    exited | stopped | dead) podman rm "$volume" >/dev/null ;;
    *) echo "this store is in use by the run $(podman container inspect -f "{{index .Config.Labels \"salmon.run\"}}" "$volume")"; exit 75 ;;
  esac
  exec nice -n 15 ionice -c 3 podman run --rm -i --name "$volume" --label salmon.run="$run" \
    --hostname salmon-build --log-driver none --timeout "$limit" \
    --userns=keep-id:uid=1000,gid=1000 --user 1000:1000 --cap-drop=all --security-opt=no-new-privileges \
    --cpus "$cpus" --cpu-shares 128 --memory "$memory" --memory-swap "$memory" --pids-limit 4096 \
    -v "$volume:/store" "$image" bash -c "$inside" remote-build-inside "$run" "$@"
'
# shellcheck disable=SC2016
STOP='
  podman ps -aq --filter "label=salmon.run=$1" | xargs -r podman rm -f -t 0 >/dev/null
  test -z "$(podman ps -aq --filter "label=salmon.run=$1")"
'
# shellcheck disable=SC2016
SIZE='
  podman volume exists "$1" || { echo "no store $1"; exit 0; }
  podman unshare sh -c "cd \"\$1\" && du -sh --total cabal build 2>/dev/null" sh "$(podman volume inspect -f "{{.Mountpoint}}" "$1")"
'
# shellcheck disable=SC2016
CLEAR='
  podman volume exists "$1" || { echo "no store $1"; exit 0; }
  if podman container exists "$1"; then echo "the store is in use"; exit 75; fi
  podman volume rm "$1"
'

# The virtual machines: SreBox.ThrowawayVms put a socket there. A connection is a machine, and the
# machine ends with it.
# shellcheck disable=SC2016
VM_CONNECT='
  nc -N -U "$1" || echo "@@vm refused 69 no virtual machines on this machine: see salmon-throwaway-vms"
'
# shellcheck disable=SC2016
VM_GONE='
  for i in $(seq 60); do
    ps -eo args | grep -q "[-]name salmon-$1 " || exit 0
    sleep 0.5
  done
  exit 1
'
# shellcheck disable=SC2016
VM_STATUS='
  ls -lh /var/lib/salmon-vms/images 2>/dev/null || { echo "no virtual machines on this machine"; exit 69; }
  echo "running:"; ps -eo etime,rss,args | sed -n "s/^\( *[^ ]* *[^ ]*\) qemu-system-x86_64 -name \([^ ]*\) .*/\1 KB  \2/p"
'

# ---- one run ---------------------------------------------------------------------------------

stop_run() {
  trap '' INT TERM HUP
  kill "$ssh_pid" "$feed_pid" 2>/dev/null
  local stop=$STOP what=container
  if [ -n "$VM" ]; then stop=$VM_GONE what="virtual machine"; fi
  if (remote "$stop" "$RUN") </dev/null; then
    echo "remote-build: no $what of this run is left there" >&2
  else
    echo "remote-build: could not check there; the $what ends itself within $IDLE seconds" >&2
  fi
}

# The request to a virtual machine: a line, then a tar with entry.sh and what it wants.
vm_request() { # vm_request ARG...: the arguments of remote-build-inside.sh
  local dir=$scratch/request image=""
  mkdir "$dir" && cp "$HERE/remote-build-inside.sh" "$dir/inside.sh" && mv "$scratch/source.tar.gz" "$dir/" || return
  printf '%s\0' "$@" >"$dir/args"
  if [ "$VM" = image ]; then
    cp "$HERE/throwaway-vm/provision.sh" "$dir/entry.sh" && cp "$HERE/throwaway-vm/entry-run.sh" "$dir/run-inside.sh" &&
      cp "$HERE/throwaway-vm/pins.sh" "$HERE/throwaway-vm/images" "$dir/" || return
    touch "$dir/keep"
    echo SALMON_REMOTE_BUILD_ONLY=1 >"$dir/vars"
    # shellcheck source=scripts/throwaway-vm/pins.sh
    . "$HERE/throwaway-vm/pins.sh"
    image=" $(date -u +%Y%m%dT%H%M)-${commit:0:12} $BASE_URL $BASE_SHA512"
  else
    cp "$HERE/throwaway-vm/entry-run.sh" "$dir/entry.sh" || return
    {
      if [ $QEMU_TESTS = 1 ]; then echo SALMON_TEST_VMS=1; fi
      if [ -n "$INIT_TESTS" ]; then echo "SALMON_REMOTE_BUILD_INIT_TESTS=$INIT_TESTS"; fi
    } >"$dir/vars"
  fi
  tar cf "$scratch/request.tar" -C "$dir" . &&
    { echo "salmon-vm 1 $RUN $(stat -c %s "$scratch/request.tar")$image"; cat "$scratch/request.tar"; } >"$scratch/payload"
}

run_build() {
  local top commit note="" changes code line
  top=$(git rev-parse --show-toplevel) || exit 64
  commit=$(git rev-parse --verify --quiet "${COMMIT:-HEAD}^{commit}") || die 64 "no such commit: ${COMMIT:-HEAD}"
  changes=$(git -C "$top" status --porcelain | wc -l)
  if [ "$changes" != 0 ]; then
    [ -n "$COMMIT" ] || die 65 "$changes uncommitted or untracked files would not be sent: commit them, or name the commit to build (HEAD)"
    note=" (NOT sent: $changes uncommitted or untracked files here)"
  fi
  RUN=$(date -u +%Y%m%dT%H%M%S)-${commit:0:8}-$$
  LOGS=${LOGS:-$top/dist-newstyle/remote-build/$RUN}
  mkdir -p "$LOGS" || exit 64
  LOGS=$(cd "$LOGS" && pwd)
  log=$LOGS/log.txt
  scratch=$(mktemp -d) || exit 64
  trap 'rm -rf "$scratch"' EXIT
  git -C "$top" archive --format=tar "$commit" | gzip -1 >"$scratch/source.tar.gz" || die 64 "git archive failed"
  {
    echo "@@remote-build $RUN commit $commit$note"
    if [ -n "$PATTERN" ]; then echo "@@remote-build $RUN pattern $PATTERN"; fi
  } >"$log"
  echo "remote-build: $commit$note, log: $log"

  # The source, then a sign of life for as long as this script lives.
  local inside=("$(stat -c %s "$scratch/source.tar.gz")" "$IDLE" "$INDEX" "$CPUS" "$KEEP_TREE" "$PATTERN" "${SUITES[@]}")
  local start=("$START" "$VOLUME" "$RUN" "$IMAGE" "$CPUS" "$MEMORY" "$TIME_LIMIT" "$(cat "$HERE/remote-build-inside.sh")" "${inside[@]}")
  if [ -n "$VM" ]; then
    vm_request "$RUN" "${inside[@]}" || die 64 "could not put the request together"
    start=("$VM_CONNECT" "$VM_SOCKET")
  else
    mv "$scratch/source.tar.gz" "$scratch/payload"
  fi
  mkfifo "$scratch/in" "$scratch/out"
  {
    cat "$scratch/payload"
    while kill -0 $$ 2>/dev/null; do echo; sleep 10 >/dev/null; done
  } >"$scratch/in" 2>/dev/null &
  feed_pid=$!
  (remote "${start[@]}") <"$scratch/in" >"$scratch/out" 2>&1 &
  ssh_pid=$!
  while IFS= read -r line || [ -n "$line" ]; do
    printf '%s\n' "$line" >&4
    # a virtual machine's connection stays open until this side closes it
    case $line in "@@remote-build $RUN exit "* | "@@vm refused "*) [ -z "$VM" ] || kill "$feed_pid" 2>/dev/null ;; esac
    case $line in
      "@@remote-build $RUN stage "*) printf '%(%H:%M:%S)T  %s\n' -1 "${line##* }" ;;
      *) [ "$VERBOSE" = 0 ] || printf '%s\n' "$line" ;;
    esac
  done <"$scratch/out" 4>>"$log" &
  local show_pid=$!
  trap 'stop_run; echo "remote-build: INTERRUPTED, no result; log: $log" >&2; exit 130' INT TERM HUP
  wait "$ssh_pid"
  code=$?
  wait "$show_pid"
  kill "$feed_pid" 2>/dev/null

  if [ -n "$VM" ]; then
    code=$(sed -n "s/^@@remote-build $RUN exit \([0-9][0-9]*\)\$/\1/p" "$log" | head -n 1)
    if line=$(grep '^@@vm refused ' "$log"); then
      tail -n 12 "$log" | grep -v '^@@' >&2
      read -r _ _ code line <<<"$line"
      die "$code" "$line"
    fi
  fi
  if ! grep -q "^@@remote-build $RUN exit " "$log"; then
    case $code in
      69 | 75) tail -n 1 "$log" >&2; exit "$code" ;;
    esac
    stop_run
    code=74
  fi
  echo
  summary "$log" | tee "$LOGS/summary.txt"
  echo "log: $log"
  exit "$code"
}

# ---- arguments -------------------------------------------------------------------------------

HERE=$(cd "$(dirname "$0")" && pwd)
VM="" VM_SOCKET=/run/salmon-vm.sock QEMU_TESTS=0 INIT_TESTS=""
COMMIT="" SUITES=() TESTS=1 PATTERN="" KEEP_TREE=1 STORE=main CPUS=$MAX_CPUS MEMORY=16g
INDEX=2026-12-15T00:00:00Z LOGS="" VERBOSE=0 WORDS=() SIZED=""
while [ $# -gt 0 ]; do
  case "$1" in
    --suite | -p | --store | --cpus | --memory | --index-state | --logs | --init-tests)
      [ -n "${2:-}" ] || die 64 "$1 needs a value"
      case "$1" in --store | --cpus | --memory) SIZED=$1 ;; esac
      case "$1" in
        --suite) SUITES+=("$2") ;;
        -p) PATTERN=$2 ;;
        --store) STORE=$2 ;;
        --cpus) CPUS=$2 ;;
        --memory) MEMORY=$2 ;;
        --index-state) INDEX=$2 ;;
        --logs) LOGS=$2 ;;
        --init-tests) INIT_TESTS=$2 ;;
      esac
      shift ;;
    --vm) VM=run ;;
    --qemu-tests) QEMU_TESTS=1 ;;
    --no-tests) TESTS=0 ;;
    --fresh-tree) KEEP_TREE=0 ;;
    -v | --verbose) VERBOSE=1 ;;
    -h | --help) usage; exit 0 ;;
    -*) die 64 "unknown option $1 (see --help)" ;;
    *) WORDS+=("$1") ;;
  esac
  shift
done
[[ $STORE =~ ^[a-z0-9][a-z0-9-]*$ ]] || die 64 "a store's name is lower-case letters, digits and dashes"
[[ $CPUS =~ ^[1-9][0-9]*$ ]] && [ "$CPUS" -le $MAX_CPUS ] || die 64 "--cpus is 1 to $MAX_CPUS"
if [ "${WORDS[0]:-}" = vm-image ]; then
  [ $TESTS = 1 ] && [ ${#SUITES[@]} = 0 ] && [ -z "$PATTERN" ] || die 64 "vm-image builds everything and tests nothing"
  VM=image VM_SOCKET=/run/salmon-vm-image.sock SUITES=(salmon-ops-recipes salmon-apps)
fi
[ $QEMU_TESTS = 0 ] || { [ "$VM" = run ] && [ $TESTS = 1 ]; } || die 64 "--qemu-tests is for --vm, and for tests"
case "$INIT_TESTS" in "" | boot | all | machine | role | fleet) ;; *) die 64 "--init-tests is boot, all, machine, role or fleet" ;; esac
[ -z "$INIT_TESTS" ] || [ $QEMU_TESTS = 1 ] || die 64 "--init-tests is for --qemu-tests"
[ -z "$VM" ] || [ -z "$SIZED" ] || die 64 "$SIZED is for the container: a virtual machine has its own store and size"
if [ $TESTS = 0 ]; then
  [ ${#SUITES[@]} = 0 ] && [ -z "$PATTERN" ] || die 64 "--no-tests with --suite or -p"
elif [ ${#SUITES[@]} = 0 ]; then
  SUITES=(salmon-ops-recipes)
fi
VOLUME=salmon-build-$STORE

case "${WORDS[0]:-}" in
  summary) [ ${#WORDS[@]} = 2 ] && [ -r "${WORDS[1]}" ] || die 64 "summary needs a log file"; summary "${WORDS[1]}" ;;
  vm-status) [ ${#WORDS[@]} = 1 ] || die 64 "vm-status takes no argument"; load_config; remote "$VM_STATUS" </dev/null ;;
  vm-image)
    [ ${#WORDS[@]} -le 2 ] || die 64 "one commit at a time"
    COMMIT=${WORDS[1]:-origin/master}
    # every later run starts from what this commit's build leaves behind
    git merge-base --is-ancestor "$COMMIT" origin/master 2>/dev/null || die 64 "an image is made from a commit of origin/master only"
    load_config
    run_build ;;
  size | clear)
    [ ${#WORDS[@]} = 1 ] || die 64 "${WORDS[0]} takes no argument"
    load_config
    if [ "${WORDS[0]}" = size ]; then remote "$SIZE" "$VOLUME" </dev/null; else remote "$CLEAR" "$VOLUME" </dev/null; fi ;;
  *)
    [ ${#WORDS[@]} -le 1 ] || die 64 "one commit at a time"
    COMMIT=${WORDS[0]:-}
    load_config
    run_build ;;
esac
