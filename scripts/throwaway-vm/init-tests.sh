#!/usr/bin/env bash
# In a throwaway machine, after the build: what the tests that boot salmon-init need and its image
# does not have. Called by remote-build-inside.sh, for remote-build.sh --init-tests.
#
#   init-tests.sh boot|all|machine|role|fleet PROGRAMS ENV CABAL_OPTION...     from the root of the source
#
# PROGRAMS has the built programs; the tests' variables are written to ENV, for the shell.
#
# boot: a static salmon-init, and the Debian tree that Test.InitBootVmSpec boots (some minutes).
# all:  also a static busybox and the static fixtures of Test.InitReattachVmSpec and
#       Test.FollowSwitchVmSpec: salmon compiled once more (longer).
# machine: only a static salmon-machine, for Test.SmallMachineVmSpec, Test.GeneralMachineVmSpec and
#       Test.InitCppVmSpec.
# role: a static salmon-init and salmon-database-machine, the disk they are on by the commands of
#       resources/database-machine.md, and a psql, for Test.DatabaseMachineVmSpec.
# fleet: the same with salmon-fleet-machine and resources/machine-fleet.md, for Test.FleetMachineVmSpec.
# Uses sudo: not for a machine that is kept.
set -uo pipefail
WHAT=$1 PROGRAMS=$2 ENV=$3
shift 3
CABAL=("$@")
declare -A FIXTURES=(
  [salmon-init-supervisor-fixture]=SALMON_INIT_SUPERVISOR_FIXTURE
  [salmon-role-supervisor-fixture]=SALMON_ROLE_SUPERVISOR_FIXTURE
  [salmon-supervision-role-fixture]=SALMON_SUPERVISION_ROLE_FIXTURE
  [salmon-switch-role-fixture]=SALMON_SWITCH_ROLE_FIXTURE
)
echo 'export SALMON_INIT_VM_TRANSCRIPT=1 # their consoles, in the log' >"$ENV"
# where the tests look for it
BIN=rs/target/x86_64-unknown-linux-musl/release

salmon_init() {
  local t=$PROGRAMS/salmon-minimal-image
  "$t" config programs --out "$HOME/minimal" >"$HOME/programs.json" && "$t" run up <"$HOME/programs.json" &&
    mkdir -p "$BIN" && cp "$HOME/minimal/programs/salmon-init" "$BIN/" && ls -l "$BIN/salmon-init"
}

tree() {
  sudo "$PROGRAMS/salmon-qemu-init-rootfs-fixture" "$BIN/salmon-init" &&
    sudo rm -rf /var/lib/salmon-test-vms/init/root/var/cache/apt/archives/*.deb
}

# Debian's, unpacked and not installed; Alpine's has no httpd
busybox() {
  local dir
  dir=$(mktemp -d) && sudo apt-get update -q && (cd "$dir" && apt-get download busybox-static && dpkg-deb -x ./*.deb .) &&
    sudo install -m 0755 "$dir/usr/bin/busybox" /usr/bin/busybox && rm -rf "$dir"
}

# Linked statically against this machine's glibc, with the dependencies that are here already: the
# builder of salmon-guest-fixtures --static (musl, a GHC of its own) does not fit in this disk.
# In a build tree of their own, or the tests' would be built again.
fixtures() {
  local out=${ENV%/*}/static name var
  local cabal=("${CABAL[@]}" "--builddir=$out" --enable-executable-static)
  cabal build "${cabal[@]}" "${!FIXTURES[@]}" || return
  for name in "${!FIXTURES[@]}"; do
    var=${FIXTURES[$name]}
    printf 'export %s=%q\n' "$var" "$(cabal list-bin "${cabal[@]}" "$name" | tail -n 1)" >>"$ENV"
  done
  df -h / | tail -n 1
}

# as the guide says it (resources/minimal-image.md)
static() {
  local out=${ENV%/*}/static
  local cabal=("${CABAL[@]}" "--builddir=$out" --enable-executable-static)
  cabal build "${cabal[@]}" "$1" &&
    strip -o "$HOME/$1" "$(cabal list-bin "${cabal[@]}" "$1" | tail -n 1)" || return
  # the images need the room
  rm -rf "$out"
  ls -l "$HOME/$1" && df -h / | tail -n 1
}

machine() {
  static salmon-machine && echo "export SALMON_MACHINE_STATIC=$HOME/salmon-machine" >>"$ENV"
}

# The block of a guide's commands that makes a disk, the one with `config image`.
disk_commands() { # disk_commands GUIDE
  local commands
  commands=$(awk '/^```/ { if (inside && block ~ /config image/) printf "%s", block; inside = /^```sh/; block = ""; next } inside { block = block $0 "\n" }' "$1")
  [ -n "$commands" ] || { echo "no commands in $1 that make a disk" >&2; return 1; }
  printf '%s\n' "$commands"
}

role() {
  local commands
  commands=$(disk_commands resources/database-machine.md) || return
  salmon_init && static salmon-database-machine &&
    sudo apt-get install -q -y postgresql-client debootstrap &&
    { [ -e "$HOME/.ssh/id_ed25519" ] || ssh-keygen -q -t ed25519 -N '' -f "$HOME/.ssh/id_ed25519"; } &&
    d=$HOME/salmon-database-machine i=$PWD/$BIN/salmon-init bash -euxo pipefail -c "$commands" || return
  sudo rm -rf "$HOME/database/tree"
  printf 'export SALMON_DATABASE_MACHINE=%q SALMON_DATABASE_MACHINE_KEY=%q\n' "$HOME/database" "$HOME/.ssh/id_ed25519" >>"$ENV"
  ls -ls "$HOME/database" && df -h / | tail -n 1
}

fleet() {
  local commands
  commands=$(disk_commands resources/machine-fleet.md) || return
  salmon_init && static salmon-fleet-machine &&
    sudo apt-get install -q -y debootstrap curl python3 &&
    d=$HOME/salmon-fleet-machine i=$PWD/$BIN/salmon-init f=$PROGRAMS/salmon-fleet bash -euxo pipefail -c "$commands" &&
    mkdir "$HOME/fleet/programs" && cp "$HOME/salmon-fleet-machine" "$BIN/salmon-init" "$HOME/fleet/programs/" || return
  sudo rm -rf "$HOME/fleet/tree"
  printf 'export SALMON_FLEET_MACHINE=%q SALMON_FLEET_TOOL=%q\n' "$HOME/fleet" "$PROGRAMS/salmon-fleet" >>"$ENV"
  ls -ls "$HOME/fleet" && df -h / | tail -n 1
}

if [ "$WHAT" = machine ] || [ "$WHAT" = role ] || [ "$WHAT" = fleet ]; then
  "$WHAT"
  exit
fi
salmon_init && tree || exit
[ "$WHAT" = all ] || exit 0
busybox && fixtures
