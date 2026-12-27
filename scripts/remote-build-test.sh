#!/usr/bin/env bash
# Self-test of scripts/remote-build.sh, without the other machine and without building anything:
# stand-in ssh, podman and cabal on PATH. Takes under a minute. Prints one line per check;
# exits 1 if any failed.
set -uo pipefail
HERE=$(cd "$(dirname "$0")" && pwd)
SCRIPT=$HERE/remote-build.sh
T=$(mktemp -d)
trap 'rm -rf "$T"' EXIT
failures=0

# expect NAME WANTED ACTUAL
expect() {
  if [ "$2" = "$3" ]; then echo "ok    $1"; else echo "FAIL  $1: wanted '$2', got '$3'"; failures=$((failures + 1)); fi
}
# holds NAME TEXT: the last output has this text; lacks: it has not
holds() { case $out in *"$2"*) echo "ok    $1" ;; *) echo "FAIL  $1: no '$2' in:"; echo "$out"; failures=$((failures + 1)) ;; esac; }
lacks() { case $out in *"$2"*) echo "FAIL  $1: '$2' in:"; echo "$out"; failures=$((failures + 1)) ;; *) echo "ok    $1" ;; esac; }
# call ARG...: run the script in the test repository, into $out and $code
call() { out=$(cd "$T/repo" && "$SCRIPT" "$@" 2>&1); code=$?; }

mkdir -p "$T/bin" "$T/repo" "$T/home" "$T/state"
export PATH="$T/bin:$PATH" HOME="$T/home" STATE="$T/state"
unset SALMON_REMOTE_BUILD_CONF SALMON_REMOTE_BUILD_HOST SALMON_REMOTE_BUILD_SSH_OPTS

# ssh: record the options, run the command line with a plain sh, as a login shell might be
cat >"$T/bin/ssh" <<'S'
#!/usr/bin/env bash
printf '%s\n' "$*" >>"$STATE/ssh"
[ ! -e "$STATE/unreachable" ] || { echo "ssh: no route" >&2; exit 255; }
exec sh -c "${@: -1}"
S
# podman: one container at a time, "running" while the file $STATE/container exists
cat >"$T/bin/podman" <<'S'
#!/usr/bin/env bash
case "$1 $2" in
  "container inspect")
    [ -e "$STATE/container" ] || exit 125
    case "$4" in *Status*) cat "$STATE/container" ;; *) echo other-run ;; esac ;;
  "container exists") [ -e "$STATE/container" ] ;;
  "volume exists") [ -e "$STATE/volume" ] ;;
  "volume inspect") echo "$STATE/volume" ;;
  "volume rm") rm -r "$STATE/volume"; echo "$3" ;;
  rm*) rm -f "$STATE/container"; echo "$*" >>"$STATE/rm"
       if [ -e "$STATE/pid" ]; then kill -9 "-$(cat "$STATE/pid")" 2>/dev/null; rm "$STATE/pid"; fi ;;
  "ps -aq") if [ -e "$STATE/container" ]; then echo 0123; fi ;;
  unshare*) shift; exec "$@" ;;
  run*)
    printf '%s\n' "$*" >"$STATE/run"
    echo running >"$STATE/container"; mkdir -p "$STATE/volume/cabal" "$STATE/volume/build"
    while [ "$1" != bash ]; do shift; done
    export SALMON_REMOTE_BUILD_STORE_DIR="$STATE/volume" SALMON_REMOTE_BUILD_WORK_DIR="$STATE/work"
    rm -rf "$STATE/work"
    exec 5<&0; setsid -w "$@" <&5 & # a session of its own, so that rm above can end all of it, as a container's end does
    pid=$!; echo $pid >"$STATE/pid"; wait $pid; code=$?
    kill -9 "-$pid" 2>/dev/null # what is left in a container ends with its first process
    rm -f "$STATE/container" "$STATE/pid"
    exit $code ;;
esac
S
# cabal: says what it was asked; `cabal test` prints $STATE/tests (as the suites do: names and
# SKIPPED to stderr, the rest to stdout) and exits with $STATE/code
cat >"$T/bin/cabal" <<'S'
#!/usr/bin/env bash
echo "cabal $*" | tee -a "$STATE/cabal"
case " $* " in
  *" test "*) grep -E '^(@@test|SKIPPED)' "$STATE/tests" >&2; grep -vE '^(@@test|SKIPPED)' "$STATE/tests"; [ ! -e "$STATE/hang" ] || { touch "$STATE/hanging"; sleep 20; }; exit "$(cat "$STATE/code")" ;;
  *" all "*) [ ! -e "$STATE/broken" ] || { echo "Foo.hs: error"; exit 1; } ;;
esac
S
chmod +x "$T"/bin/*

cat >"$STATE/tests" <<'S'
salmon-ops-recipes
  G
    one:
@@test begin salmon-ops-recipes.G.one
   OK
    two:
@@test end ok salmon-ops-recipes.G.one

@@test begin salmon-ops-recipes.G.two
SKIPPED: `podman` not found on PATH
SKIPPED: `podman` not found on PATH
OK

@@test end ok salmon-ops-recipes.G.two

@@test begin salmon-ops-recipes.H.three
@@test end fail salmon-ops-recipes.H.three
@@test why expected 1 but got 2

@@test begin salmon-ops-recipes.H.four
SKIPPED: SALMON_TEST_VMS is not 1
@@test end ok salmon-ops-recipes.H.four
1 out of 4 tests failed (12.50s)
S
echo 1 >"$STATE/code"
git -C "$T/repo" init -q
git -C "$T/repo" -c user.name=t -c user.email=t@example.org commit -q --allow-empty -m empty
echo source >"$T/repo/file"
git -C "$T/repo" add file
git -C "$T/repo" -c user.name=t -c user.email=t@example.org commit -q -m one
echo dist-newstyle >"$T/repo/.git/info/exclude"

echo "# arguments"
call --help; expect "--help exits 0" 0 $code; holds "--help names the variable" SALMON_REMOTE_BUILD_HOST
call --nope; expect "an unknown option" 64 $code
call -p; expect "an option without its value" 64 $code
call --cpus 8; expect "more than 4 CPUs" 64 $code
call --store ../x; expect "a store's name that is not one" 64 $code
call --no-tests -p x; expect "--no-tests with a pattern" 64 $code
call HEAD HEAD; expect "two commits" 64 $code
call; expect "no machine named" 64 $code; holds "no machine named: says what to set" "set SALMON_REMOTE_BUILD_HOST"
mkdir -p "$HOME/.config/salmon"
cat >"$HOME/.config/salmon/remote-build.conf" <<'S'
SALMON_REMOTE_BUILD_HOST=builder@machine.example
SALMON_REMOTE_BUILD_SSH_OPTS="-i /a/key -o IdentitiesOnly=yes"
S
call nosuchcommit; expect "no such commit" 64 $code
[ ! -e "$STATE/ssh" ]; expect "none of these called ssh" 0 $?

echo "# a whole run, with a failure and a test left out"
call; expect "the exit code of the tests comes back" 1 $code
holds "the counts" "salmon-ops-recipes: 1 passed, 1 failed, 2 LEFT OUT, of 4 tests (12.50s)"
holds "never the full suite" "NOT THE FULL SUITE"
holds "the failure by name, with its reason" "  salmon-ops-recipes.H.three
      expected 1 but got 2"
holds "the test left out by name, once" "  \`podman\` not found on PATH
      salmon-ops-recipes.G.two

left out because"
holds "what a variable asks for is apart" "as in any ordinary run:
  SALMON_TEST_VMS is not 1
      salmon-ops-recipes.H.four"
out=$(cat "$STATE/ssh"); holds "the key and options are passed" "-i /a/key -o IdentitiesOnly=yes builder@machine.example"
holds "strict host keys, no agent" "-T -a -x -o BatchMode=yes -o StrictHostKeyChecking=yes"
out=$(cat "$STATE/run")
for o in --rm --cap-drop=all --security-opt=no-new-privileges "--cpus 4" "--memory 16g" "-v salmon-build-main:/store"; do holds "podman gets $o" "$o"; done
lacks "one mount only" "$(printf '%s' "-v /")"
expect "the source arrived" source "$(cat "$STATE/work/src/file")"
[ ! -e "$STATE/container" ]; expect "no container left" 0 $?

echo "# passing, in part, and broken"
echo 0 >"$STATE/code"; printf '@@test begin s.a\n@@test end ok s.a\nAll 1 tests passed (0.10s)\n' >"$STATE/tests"
call -p '$0 ~ /it'"'"'s a/'; expect "a passing run" 0 $code
holds "a pattern is said in the summary" "ONLY the tests matching: \$0 ~ /it's a/"
lacks "nothing left out, nothing said" "NOT THE FULL SUITE"
out=$(tail -n 1 "$STATE/cabal"); holds "the pattern arrives whole" "--test-option=\$0 ~ /it's a/"
printf 'SKIPPED: no tool\nAll 5 tests passed (0.10s)\n' >"$STATE/tests"
call; holds "a suite that does not name its tests: said" "0 of 5 tests named themselves"
holds "and the reason still listed" "(1 times, by tests that did not name themselves)"
call --no-tests; expect "--no-tests" 0 $code; holds "--no-tests is said" "NO TESTS were run"
touch "$STATE/broken"
call; expect "a build that fails" 1 $code; holds "the stage that failed" "FAILED (exit 1)"; holds "no tests then" "NO TESTS were run"
rm "$STATE/broken"

echo "# uncommitted changes"
echo changed >"$T/repo/file"
call; expect "refused" 65 $code
call HEAD; expect "a commit named: built" 0 $code; holds "and said" "NOT sent: 1 uncommitted"
expect "what was built is the commit" source "$(cat "$STATE/work/src/file")"
git -C "$T/repo" checkout -q file

echo "# two at once, size, clear"
echo running >"$STATE/container"
call; expect "a store in use" 75 $code; holds "says by which run" "in use by the run other-run"
call clear; expect "clear refuses a store in use" 75 $code
echo exited >"$STATE/container"
call; expect "a dead container of that name is no lock" 0 $code
call size; expect size 0 $code; holds "size has a total" total
call clear; [ ! -e "$STATE/volume" ]; expect "clear deletes the volume" 0 $?
call size; holds "no store" "no store"

echo "# cut short"
touch "$STATE/unreachable"
call; expect "ssh fails" 74 $code; holds "is no result" "CUT SHORT"
rm "$STATE/unreachable"
touch "$STATE/hang"; echo "@@test begin s.a" >"$STATE/tests"
hanging() { for _ in $(seq 100); do [ ! -e "$STATE/hanging" ] || return 0; sleep 0.1; done; return 1; }
start_hanging() {
  rm -f "$STATE/hanging" "$STATE/rm"
  (cd "$T/repo" && exec "$SCRIPT" >"$T/out" 2>&1) &
  pid=$!
  hanging
}
start_hanging; kill -TERM $pid; wait $pid; expect "interrupted" 130 $?
out=$(cat "$T/out"); holds "interrupted: said" "INTERRUPTED, no result"; holds "interrupted: container checked" "no container of this run is left"
[ ! -e "$STATE/container" ]; expect "interrupted: no container" 0 $?
start_hanging; kill -9 "$(cat "$STATE/pid")"; wait $pid; expect "the container killed there" 74 $?
out=$(cat "$T/out"); holds "killed there: is no result" "NO RESULT, the suite did not reach its end"
rm "$STATE/hang"

echo "# the container's side alone: it ends when the caller is gone"
(cd "$T/repo" && git archive --format=tar.gz HEAD) >"$T/src.tgz"
inside() { SALMON_REMOTE_BUILD_STORE_DIR=$T/store SALMON_REMOTE_BUILD_WORK_DIR=$T/work timeout 20 bash "$HERE/remote-build-inside.sh" r1 "$(stat -c %s "$T/src.tgz")" 1 now 4 1 "" s; }
mkdir -p "$T/store"; touch "$STATE/hang"
{ cat "$T/src.tgz"; sleep 5; } | inside >"$T/out"; expect "silence" 74 $?
out=$(cat "$T/out"); holds "silence is said" caller-gone
inside <"$T/src.tgz" >"$T/out"; expect "end of file" 74 $?
rm "$STATE/hang"

cmp -s "$HERE/../salmon-ops-recipes/test/Test/NamedRuns.hs" "$HERE/../salmon-apps/test/Test/NamedRuns.hs"
expect "both suites hold the same Test.NamedRuns" 0 $?

echo
[ $failures = 0 ] && echo "all passed" || { echo "$failures FAILED"; exit 1; }
