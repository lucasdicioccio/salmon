#!/usr/bin/env bash
# Self-test of scripts/remote-build.sh, without the other machine and without building anything:
# stand-in ssh, podman, cabal and qemu on PATH. Takes under a minute. Prints one line per check;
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

echo "# a virtual machine: the caller, and what runs one, with stand-ins for the guest"
# nc: what systemd does with a connection to the socket, and with what is left when it ends
cat >"$T/bin/nc" <<'S'
#!/usr/bin/env bash
export VM_SLOTS=2 VM_IMAGE_SLOTS=2 VM_CPUS=1 VM_MEMORY_MB=1 VM_UNIT_MB=${UNIT_MB:-1} VM_IMAGE_UNIT_MB=1 VM_RESERVE_MB=1 VM_IDLE=${IDLE_S:-20} \
  VM_RESOLVERS="192.0.2.1 192.0.2.2" VM_IMAGES=$STATE/images VM_AGENT=/dev/null RUNTIME_DIRECTORY=$STATE/slots VM_WORK
VM_WORK=$(mktemp -d "$STATE/vm.XXXX"); export VM_NET=$VM_WORK/n
mode=run; case "$*" in *image*) mode=image ;; esac
exec 5<&0; setsid -w bash "$RUNNER" $mode <&5 &
pid=$!; echo $pid >"$STATE/vmpid"; wait $pid
kill -9 "-$pid" 2>/dev/null; rm -rf "$VM_WORK"
S
cat >"$T/bin/passt" <<'S'
#!/usr/bin/env bash
echo "passt $*" >"$STATE/passt"
exec python3 -c 'import socket, sys, time; s = socket.socket(socket.AF_UNIX); s.bind(sys.argv[1]); time.sleep(60)' "${@: -1}"
S
cat >"$T/bin/qemu-img" <<'S'
#!/usr/bin/env bash
echo "qemu-img $*" >>"$STATE/qemu-img"
if [ "$1" = convert ]; then echo saved >"${@: -1}"; fi
S
# the guest: its agent, with the entry of the request replaced by $STATE/entry
cat >"$T/bin/qemu-system-x86_64" <<'S'
#!/usr/bin/env bash
echo "qemu $*" >"$STATE/qemu"
result=$(sed 's/.*id=result,path=\([^ ]*\) .*/\1/' <<<"$*")
[ ! -e "$STATE/noboot" ] || { echo "kernel panic" >"$(dirname "$result")/console"; exit 0; }
[ ! -e "$STATE/slowboot" ] || sleep 20
echo ready >>"$result"
IFS= read -r bytes; rm -rf "$STATE/got"; mkdir "$STATE/got"; head -c "$bytes" | tar x -C "$STATE/got"
cd "$STATE/got" && bash "$STATE/entry"; echo "exit $?" >>"$result"
S
chmod +x "$T"/bin/*
export RUNNER=$HERE/throwaway-vm/run-machine.sh
mkdir -p "$STATE/images" "$STATE/slots"
cat >"$STATE/entry" <<'S'
mapfile -d '' args <args
echo "@@remote-build ${args[0]} stage test:s"
printf '@@err @@test begin s.a\n@@err @@test end ok s.a\nAll 1 tests passed (0.10s)\n'
echo "@@remote-build ${args[0]} done test:s 0 1"
echo "suites: ${args[*]:7}; pattern: ${args[6]}"
tar xzOf source.tar.gz file
exit "$(cat "$STATE/code")"
S
nothing_left() { [ -z "$(ls -d "$STATE"/vm.* 2>/dev/null)" ]; }
echo 0 >"$STATE/code"
call --vm; expect "no image yet" 69 $code; holds "says to make one" "vm-image"
echo x >"$STATE/images/main-old.qcow2"; ln -s main-old.qcow2 "$STATE/images/current"
call --vm -v -p "it's a"; expect "a passing run" 0 $code
holds "which image it came from" "image main-old"; holds "the source arrived" "source"
holds "the arguments arrive whole" "suites: salmon-ops-recipes; pattern: it's a"
holds "the same summary" "s: 1 passed, 0 failed, 0 LEFT OUT, of 1 tests"; holds "the time to a ready guest" "machine  "
nothing_left; expect "nothing left there" 0 $?
out=$(cat "$STATE/passt"); holds "no port of the host leads to the guest" "-t none -u none"; holds "nor the guest to the host" "--no-map-gw"
out=$(cat "$STATE/qemu"); lacks "no host file but the disk" virtfs; lacks "no port forwarded" hostfwd
echo 3 >"$STATE/code"; call --vm; expect "the exit code comes back" 3 $code; echo 0 >"$STATE/code"
call --qemu-tests; expect "--qemu-tests without --vm" 64 $code
call --vm; expect "the qemu tests are not asked for" "" "$(cat "$STATE/got/vars")"
call --vm --qemu-tests; expect "and then said to the suite" SALMON_TEST_VMS=1 "$(cat "$STATE/got/vars")"
call --vm --qemu-tests --init-tests boot; expect "what the tests of salmon-init need is asked for" "SALMON_TEST_VMS=1 SALMON_REMOTE_BUILD_INIT_TESTS=boot" "$(paste -sd' ' "$STATE/got/vars")"
call --vm --qemu-tests --init-tests machine; expect "and what the small machine needs" "SALMON_TEST_VMS=1 SALMON_REMOTE_BUILD_INIT_TESTS=machine" "$(paste -sd' ' "$STATE/got/vars")"
call --vm --qemu-tests --init-tests role; expect "and the machine with a database" "SALMON_TEST_VMS=1 SALMON_REMOTE_BUILD_INIT_TESTS=role" "$(paste -sd' ' "$STATE/got/vars")"
call --vm --qemu-tests --init-tests fleet; expect "and the fleet" "SALMON_TEST_VMS=1 SALMON_REMOTE_BUILD_INIT_TESTS=fleet" "$(paste -sd' ' "$STATE/got/vars")"
call --vm --init-tests boot; expect "but not without the qemu tests" 64 $code
call --vm --qemu-tests --init-tests x; expect "nor something else" 64 $code
call --vm --cpus 2; expect "its size is not the caller's" 64 $code
(exec 8>"$STATE/slots/slot-1" 9>"$STATE/slots/slot-2"; flock 8; flock 9; call --vm 8>&- 9>&-; expect "every slot taken" 75 $code; holds "is said" "all 2 machines are in use"; exit $failures); failures=$?
(exec 8>"$STATE/slots/slot-1"; flock 8; call --vm 8>&-; expect "the second slot is taken when the first is" 0 $code; exit $failures); failures=$?
UNIT_MB=99999999 call --vm; expect "machines that do not fit the host" 70 $code
touch "$STATE/noboot"; call --vm; expect "a guest that does not start" 70 $code; holds "its console is shown" "kernel panic"; rm "$STATE/noboot"
ask() { out=$(printf "$1" | "$T/bin/nc" 2>&1); }
ask 'hello\n'; holds "another protocol" "refused 64"
ask 'salmon-vm 1 ../x 10\n'; holds "a run's name that is not one" "refused 64 not a run's name"
ask 'salmon-vm 1 r 10x\n'; holds "a size that is not one" "refused 64 not a size"
ask 'salmon-vm 1 r 10\nabc'; holds "a request cut short" caller-gone
echo 'echo begun >"$STATE/hanging"; sleep 20' >"$STATE/entry"
gone_soon() { for _ in $(seq 50); do ! nothing_left || return 0; sleep 0.1; done; return 1; }
start_vm() { rm -f "$STATE/hanging"; (cd "$T/repo" && exec "$SCRIPT" --vm >"$T/out" 2>&1) & pid=$!; }
start_vm; hanging; kill -TERM $pid; wait $pid; expect "interrupted" 130 $?
gone_soon; expect "interrupted: nothing left there" 0 $?
start_vm; hanging; kill -9 "-$(cat "$STATE/vmpid")"; wait $pid; expect "the machine killed there" 74 $?
touch "$STATE/slowboot"; start_vm; sleep 1.5; kill -TERM $pid; wait $pid; gone_soon; expect "interrupted while it starts: nothing left there" 0 $?; rm "$STATE/slowboot"
IDLE_S=1; export IDLE_S; out=$({ printf 'salmon-vm 1 r 10240\n'; tar c -C "$T/repo" file; sleep 5; } | "$T/bin/nc" 2>&1); holds "a silent caller" caller-gone; unset IDLE_S

echo "# a machine whose disk is full: the entry that is sent, with stand-ins for the kernel's log and the run"
# the port is one socket for both directions, which the entry gets as stdin; stdout is a pipe of the agent's
cat >"$STATE/entry" <<'S'
exec python3 -c '
import os, socket, subprocess, threading, time
ours, port = socket.socketpair()
def pump():
    while data := ours.recv(4096): os.write(1, data)
threading.Thread(target=pump, daemon=True).start()
code = subprocess.Popen(["bash", "./entry.sh"], stdin=port, stdout=port).wait()
port.shutdown(socket.SHUT_WR); port.close(); time.sleep(0.3); os._exit(code)'
S
printf '#!/bin/sh\nexec /usr/bin/id -u\n' >"$T/bin/id"
printf '#!/bin/sh\ncat "$STATE/dmesg"\nexec sleep 30\n' >"$T/bin/dmesg"
printf '#!/bin/sh\necho the run goes on\nexec sleep "$(cat "$STATE/run-takes")"\n' >"$T/bin/runuser"
chmod +x "$T/bin/id" "$T/bin/dmesg" "$T/bin/runuser"
export SALMON_VM_SYSRQ=$STATE/sysrq
io_error() { echo "I/O error, dev $1, sector 68484096 op $2 flags 0x0 phys_seg 1 prio class 2"; }
full() { # full NAME: a machine that says nothing more, as a full one does, whose kernel log is $STATE/dmesg
  : >"$SALMON_VM_SYSRQ"; echo 40 >"$STATE/run-takes"; SECONDS=0; call --vm; expect "$1 ends the run" 70 $code
  holds "$1: the reason names the disk" "THE DISK OF THE VIRTUAL MACHINE WAS FULL"
  [ $SECONDS -lt 20 ]; expect "$1: at once" 0 $?
  gone_soon; expect "$1: nothing left there" 0 $?
}
{ echo "EXT4-fs (vda2): mounted filesystem"; io_error vda '0x1:(WRITE)'; } >"$STATE/dmesg"; full "a write that failed"
echo "Aborting journal on device vda2-8." >"$STATE/dmesg"; full "a journal given up"
{ echo "EXT4-fs (vda2): mounted filesystem"; io_error vda '0x0:(READ)'; io_error vdb '0x1:(WRITE)'; } >"$STATE/dmesg"
: >"$SALMON_VM_SYSRQ"; echo 1 >"$STATE/run-takes"
call --vm; expect "other words of the kernel end nothing" 0 $code; holds "and the run goes on" "exit 0"; lacks "and no disk is blamed" "WAS FULL"
expect "nor is the machine powered off by them" "" "$(cat "$SALMON_VM_SYSRQ")"
# the watcher alone: it powers the machine off itself, whether the caller hangs up or not
io_error vda '0x1:(WRITE)' >"$STATE/dmesg"; mkdir "$STATE/alone"; printf 'r1\0' >"$STATE/alone/args"; : >"$STATE/alone/vars"; echo 7 >"$STATE/run-takes"
(cd "$STATE/alone" && bash "$HERE/throwaway-vm/entry-run.sh" </dev/null >/dev/null 2>&1)
expect "the machine powers itself off" o "$(cat "$SALMON_VM_SYSRQ")"
rm "$T/bin/id" "$T/bin/dmesg" "$T/bin/runuser"
echo 'printf "@@remote-build %s disk-full\n@@remote-build %s exit 70\n@@remote-build %s exit 0\n" $(for _ in 1 2 3; do head -zn1 args | tr -d "\0"; echo; done); exit 0' >"$STATE/entry"
call --vm; expect "what the run says of itself after that does not count" 70 $code; holds "nor in the summary" "exit 70"

echo "# making an image"
call vm-image HEAD; expect "only of master" 64 $code
git -C "$T/repo" update-ref refs/remotes/origin/master HEAD
call vm-image -p x; expect "vm-image tests nothing" 64 $code
sum=$(grep -o 'BASE_SHA512=.*' "$HERE/throwaway-vm/pins.sh" | cut -d= -f2)
echo x >"$STATE/images/base-${sum:0:32}.qcow2"; echo x >"$STATE/images/base-older.qcow2"; echo x >"$STATE/images/main-older.qcow2"
echo 'ls' >"$STATE/entry"
call vm-image -v; expect "vm-image" 0 $code; holds "its pins are sent" pins.sh; holds "and what tells the guest to shut down properly" keep
[ "$(cat "$STATE/images/$(readlink "$STATE/images/current")")" = saved ]; expect "the new image is the current one" 0 $?
expect "the one before is kept, older ones are not" "2 main-old.qcow2" "$(ls "$STATE/images" | grep -c '^main-') $(cd "$STATE/images" && ls main-old*)"
[ ! -e "$STATE/images/base-older.qcow2" ]; expect "an older system image is not kept" 0 $?
echo 'exit 1' >"$STATE/entry"; before=$(readlink "$STATE/images/current")
call vm-image; expect "an image whose build fails" 1 $code; expect "is not saved" "$before" "$(readlink "$STATE/images/current")"

cmp -s "$HERE/../salmon-ops-recipes/test/Test/NamedRuns.hs" "$HERE/../salmon-apps/test/Test/NamedRuns.hs"
expect "both suites hold the same Test.NamedRuns" 0 $?
cmp -s "$HERE/../salmon-ops-recipes/test/Test/ServiceOrder.hs" "$HERE/../salmon-ops-recipes-experimental/test/Test/ServiceOrder.hs"
expect "both suites hold the same Test.ServiceOrder" 0 $?

echo
[ $failures = 0 ] && echo "all passed" || { echo "$failures FAILED"; exit 1; }
