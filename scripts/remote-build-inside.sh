#!/usr/bin/env bash
# The half of scripts/remote-build.sh that runs in the container, as its first process: when it
# exits, everything in the container ends. Not meant to be called by hand.
#
#   remote-build-inside.sh RUN SOURCE_BYTES IDLE_SECONDS INDEX_STATE JOBS KEEP_TREE PATTERN SUITE...
#
# stdin: SOURCE_BYTES bytes of a tar.gz of the source, then a newline every few seconds for as long
# as the caller is there. No newline for IDLE_SECONDS, or end of file, ends the run.
# Lines starting with "@@remote-build RUN" are for the caller; the rest is the log.
set -uo pipefail

RUN=$1 BYTES=$2 IDLE=$3 INDEX=$4 JOBS=$5 KEEP_TREE=$6 PATTERN=$7
shift 7
STORE=${SALMON_REMOTE_BUILD_STORE_DIR:-/store}
WORK=${SALMON_REMOTE_BUILD_WORK_DIR:-/tmp/salmon}
HOME_DIR=${SALMON_REMOTE_BUILD_HOME_DIR:-$WORK/home}

exec 3<&0 </dev/null 2>&1
trap 'exit 143' TERM INT
say() { printf '\n@@remote-build %s %s\n' "$RUN" "$*"; }

# stage NAME COMMAND...: run it, with its time and exit code reported
stage() {
  local name=$1 start=$SECONDS code=0
  shift
  say "stage $name"
  "$@" || code=$?
  say "done $name $code $((SECONDS - start))"
  return $code
}

unpack() {
  mkdir -p "$WORK/src" "$HOME_DIR" &&
    timeout 900 head -c "$BYTES" <&3 | tar xz --no-same-owner -C "$WORK/src"
}

update_index() {
  local stamp="$STORE/index-$INDEX"
  [ -e "$stamp" ] || { cabal update "hackage.haskell.org,$INDEX" && touch "$stamp"; }
}

# Everything the run needs from the network, first and up to three times: one refused download
# must not cost a build.
download() {
  local try
  for try in 1 2 3; do
    cabal build "$@" --only-download && return
    [ $try = 3 ] || sleep 20
  done
  return 1
}

# The tests' stderr, where they name themselves and say SKIPPED, comes back line by line, marked:
# written straight to the log it would mix with the console's stdout within a line.
run_tests() {
  { "$@" 2>&1 >&4 | sed -u -e '/^$/d' -e 's/^/@@err /'; } 4>&1
  return "${PIPESTATUS[0]}"
}

work() {
  local cabal=(-j"$JOBS" "--index-state=$INDEX") build="$STORE/build" suite code=0
  if [ "$KEEP_TREE" = 0 ]; then rm -rf "$build"; fi
  # where the tests ask `cabal list-bin` for the programs they start
  mkdir -p "$build"
  ln -s "$build" dist-newstyle
  cabal+=("--builddir=$build")
  stage index update_index || return
  stage downloads download "${cabal[@]}" all "${@/%/:tests}" || return
  stage dependencies cabal build "${cabal[@]}" all --only-dependencies || return
  stage build cabal build "${cabal[@]}" all || return
  for suite; do
    stage "build-tests:$suite" cabal build "${cabal[@]}" "$suite:tests" || return
  done
  # Tests that start virtual machines send them programs. Those run the Debian release a throwaway
  # machine runs, so there the programs just built are the ones to send.
  if [ -n "${SALMON_REMOTE_BUILD_GUEST_PROGRAMS:-}" ]; then
    mkdir -p "$SALMON_REMOTE_BUILD_GUEST_PROGRAMS" \
      && find "$build" -type f -path '*/x/*/build/*' -perm -u+x -exec ln -f -t "$SALMON_REMOTE_BUILD_GUEST_PROGRAMS" {} +
  fi
  # an image of the throwaway machines wants the suites built, not run
  if [ -n "${SALMON_REMOTE_BUILD_ONLY:-}" ]; then return 0; fi
  # what the tests that boot salmon-init need, made in the machine
  if [ -n "${SALMON_REMOTE_BUILD_INIT_TESTS:-}" ]; then
    stage init-tests bash scripts/throwaway-vm/init-tests.sh "$SALMON_REMOTE_BUILD_INIT_TESTS" "$SALMON_REMOTE_BUILD_GUEST_PROGRAMS" \
      "$WORK/init-tests.env" -j"$JOBS" "--index-state=$INDEX" || return
    # shellcheck disable=SC1091
    . "$WORK/init-tests.env"
  fi
  # One test at a time, each naming itself: that is how a skipped test is told from its neighbours.
  export SALMON_TEST_NAMED_RUNS=1 TASTY_NUM_THREADS=1
  local options=()
  if [ -n "$PATTERN" ]; then options=("--test-option=-p" "--test-option=$PATTERN"); fi
  for suite; do
    stage "test:$suite" run_tests cabal test "${cabal[@]}" "$suite" --test-show-details=direct "${options[@]}" || code=$?
  done
  return $code
}

caller_gone() {
  while IFS= read -r -t "$IDLE" -n 1 _ <&3; do :; done
  say "caller-gone"
}

stage source unpack || exit
export HOME="$HOME_DIR" CABAL_DIR="$STORE/cabal"
# The image's PATH starts in /root, closed to this user: a missing tool would then be "permission
# denied" rather than "not found", and the tests that ask would fail and not skip.
PATH=$(printf %s "$PATH" | tr : '\n' | grep -v '^/root' | paste -sd:)
cd "$WORK/src" || exit
work "$@" 3<&- &
worker=$!
caller_gone &
wait -n -p first
code=$?
[ "$first" = "$worker" ] || exit 74
# in a virtual machine this is not the end of the run: what runs the machine says that
say "${SALMON_REMOTE_BUILD_LAST_WORD:-exit} $code"
exit "$code"
