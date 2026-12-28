#!/usr/bin/env bash
# entry.sh of a new image: turns Debian's cloud image into the machine the tests want, builds the
# commit in it with its test suites, and leaves both the store and the build tree there.
# Working directory: the unpacked request (pins.sh, run-inside.sh, inside.sh, args, vars, images, source.tar.gz, keep).
set -uo pipefail
. ./pins.sh
mapfile -d '' args <args
say() { printf '\n@@remote-build %s %s\n' "${args[0]}" "$*"; }
stage() { # stage NAME COMMAND...
  local name=$1 start=$SECONDS code=0
  shift
  say "stage $name"
  "$@" || code=$?
  say "done $name $code $((SECONDS - start))"
  return $code
}

system() {
  export DEBIAN_FRONTEND=noninteractive
  rm -f /etc/apt/sources.list /etc/apt/sources.list.d/*
  local at=https://snapshot.debian.org/archive
  cat >/etc/apt/sources.list <<X
deb $at/debian/$DEBIAN_SNAPSHOT trixie main
deb $at/debian/$DEBIAN_SNAPSHOT trixie-updates main
deb $at/debian-security/$DEBIAN_SNAPSHOT trixie-security main
X
  printf 'Acquire::Check-Valid-Until "false";\nAcquire::Retries "5";\n' >/etc/apt/apt.conf.d/80snapshot
  systemctl disable --now apt-daily.timer apt-daily-upgrade.timer unattended-upgrades.service 2>/dev/null
  apt-get update -q && apt-get upgrade -qy &&
    apt-get install -qy --no-install-recommends build-essential ca-certificates curl git gnupg libffi-dev \
      libgmp-dev libncurses-dev libnuma-dev pkg-config xz-utils zlib1g-dev zip \
      dbus-user-session catatonit aardvark-dns netavark nftables wireguard-tools \
      unzip qemu-system-x86 podman uidmap passt crun || return # here without what they recommend: a desktop's libraries
  # the tests' user: a manager of its own that is always there, KVM, a second group, sudo
  groupadd salmon-extra && useradd -m -u 1000 -s /bin/bash -G kvm,salmon-extra salmon && loginctl enable-linger salmon &&
    echo 'salmon ALL=(ALL) NOPASSWD: ALL' >/etc/sudoers.d/salmon &&
    install -d -o salmon -g salmon /store /work
}

fetch() { # fetch URL SHA256 FILE
  curl -fsSL --retry 5 -o "$3" "$1" && echo "$2  $3" | sha256sum -c --quiet
}

toolchain() {
  local t=/var/tmp/toolchain
  mkdir -p $t/ghc && fetch "$GHC_URL" "$GHC_SHA256" $t/ghc.tar.xz && fetch "$CABAL_URL" "$CABAL_SHA256" $t/cabal.tar.xz &&
    tar xJf $t/ghc.tar.xz -C $t/ghc --strip-components=1 && tar xJf $t/cabal.tar.xz -C /usr/local/bin cabal &&
    (cd $t/ghc && ./configure --prefix=/opt/ghc >/dev/null && make install >/dev/null) &&
    rm -rf $t /opt/ghc/share/doc && find /opt/ghc -name '*_p.a' -o -name '*.p_hi' -o -name '*.p_dyn_hi' | xargs -r rm -f
  /opt/ghc/bin/ghc --version && cabal --version
}

built() { find /store/build -type f -name "$1" -perm -u+x | head -n 1; }

# what the tests want, as this repository declares it for a developer's machine
test_tools() {
  local tool
  tool=$(built salmon-dev-host)
  [ -n "$tool" ] || return
  "$tool" config prereqs --user salmon >/run/dev-host.json && "$tool" run up </run/dev-host.json || return
  # tests that need a user's own units look for the directory of them
  runuser -u salmon -- mkdir -p /home/salmon/.config/systemd/user
}

# The guests of the qemu tests, each a Debian tree this repository's own fixtures make, all at the
# same time. One that cannot be made is said, with the end of its log, and leaves its tests out.
trees() {
  local at=/var/lib/salmon-test-vms name logs
  logs=$(mktemp -d)
  tree() { # tree NAME COMMAND...
    local name=$1 start=$SECONDS
    shift
    if "$@" >"$logs/$name" 2>&1; then echo "tree $name: $((SECONDS - start)) s"; else echo "no tree $name:"; tail -n 5 "$logs/$name"; fi
  }
  patroni() { "$(built salmon-patroni-rootfs)" config prereqs --owner salmon --guest "$1" | "$(built salmon-patroni-rootfs)" run up; }
  for name in hard-reset crontask interrupted-up; do
    mkdir -p "$at/$name" && tree $name cp -a "$at/smoke/root" "$at/$name/root" &
  done
  for name in wg-left wg-right; do tree $name "$(built salmon-wireguard-mesh-fixture)" rootfs salmon "$at/$name/root" & done
  for name in pg-primary pg-standby pg-template pg-backup pg-bouncer; do
    case $name in pg-backup | pg-bouncer) set -- $name ;; *) set -- postgres ;; esac
    tree $name "$(built salmon-qemu-pg-rootfs-fixture)" "$1" salmon "$at/$name/root" &
  done
  for name in 1 2 3; do tree patroni-$name patroni $name & done
  wait
  rm -rf "$at"/*/root/var/cache/apt/archives/*.deb "$logs"
  du -sh "$at"/*
}

# containers the tests start, so that a run does not ask the registries for them again
pull() {
  local image
  while read -r image; do
    [ -z "$image" ] || runuser -u salmon -- env HOME=/home/salmon XDG_RUNTIME_DIR=/run/user/1000 podman pull -q "$image" </dev/null || echo "not pulled: $image"
  done <images
}

leave() {
  cat >/etc/systemd/system/salmon-vm-agent.service <<X
[Unit]
Description=runs the command this machine was made for
Wants=network-online.target user@1000.service
After=network-online.target user@1000.service
[Service]
ExecStart=/usr/bin/bash /usr/local/sbin/salmon-vm-agent
# a command out of memory is a result to tell, and a machine without its agent is of no use
OOMPolicy=continue
ExecStopPost=/usr/bin/systemctl --no-block poweroff
[Install]
WantedBy=multi-user.target
X
  systemctl enable salmon-vm-agent.service
  touch /etc/cloud/cloud-init.disabled
  printf '[Match]\nName=en*\n[Network]\nDHCP=ipv4\nLinkLocalAddressing=no\n' >/etc/systemd/network/10-salmon.network
  rm -f /etc/netplan/*.yaml
  systemctl enable systemd-networkd
  systemctl disable ssh.service ssh.socket 2>/dev/null
  rm -f /etc/ssh/ssh_host_*
  sed -i 's/^GRUB_TIMEOUT=.*/GRUB_TIMEOUT=0/' /etc/default/grub && update-grub 2>/dev/null
  apt-get clean
  rm -rf /work/* /var/lib/apt/lists/* /var/log/journal/* /var/tmp/*
  fstrim -a
}

stage system system || exit
stage toolchain toolchain || exit
bash ./run-inside.sh || exit
stage test-tools test_tools || exit
stage trees trees
stage images pull
stage leave leave
