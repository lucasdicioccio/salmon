#!/bin/bash
# The throw-away machine the services are measured in, on a server that has
# KVM and other things to do. Run on that server, as a user with sudo.
#
#   vm.sh boot        make the disk, start with a network, for prepare.sh
#   vm.sh reboot      start again with no way out: nothing it holds can reach
#                     or be reached, but for ssh from this server's loopback
#   vm.sh ssh CMD...  |  vm.sh put FILE...  |  vm.sh stop  |  vm.sh remove
#
# Everything is in $SCALE_DIR and in one systemd slice, limited to 32 GB and
# four threads, whose weight gives way to everything else. The machine has a
# kernel of its own, so no table of the server's kernel can be filled by it.
set -euo pipefail
dir=${SCALE_DIR:-$HOME/scaletest}
port=${SCALE_PORT:-18922}
image=${SCALE_IMAGE:-https://cloud-images.ubuntu.com/releases/26.04/release/ubuntu-26.04-server-cloudimg-amd64.img}
opts=(-i "$dir/key" -o IdentitiesOnly=yes -o UserKnownHostsFile="$dir/known" -o StrictHostKeyChecking=accept-new -o ConnectTimeout=5 -o LogLevel=ERROR)

start() { # start NETDEV-OPTIONS
    sudo systemctl set-property --runtime scaletest.slice MemoryMax=32G CPUQuota=400% CPUWeight=20 IOWeight=20 TasksMax=2000
    sudo systemd-run --quiet --collect --unit=scaletest-vm --slice=scaletest.slice --uid="$(id -un)" -p RuntimeMaxSec=6h -p SupplementaryGroups=kvm \
        qemu-system-x86_64 -enable-kvm -cpu host -smp 4 -m 28G -display none -serial "file:$dir/console.log" \
        -drive "file=$dir/disk.qcow2,if=virtio,cache=none,discard=unmap" \
        -netdev "user,id=n,hostfwd=tcp:127.0.0.1:$port-:22$1" -device virtio-net-pci,netdev=n \
        -smbios "type=1,serial=ds=nocloud;s=http://10.0.2.2:18990/"
    for _ in $(seq 60); do
        ssh -n "${opts[@]}" -p "$port" root@127.0.0.1 true 2>/dev/null && return
        sleep 3
    done
    echo "the machine does not answer" >&2
    return 1
}

case $1 in
boot)
    mkdir -p "$dir/seed"
    cd "$dir"
    curl -fsSL -o base.img "$image"
    curl -fsSL -O "${image%/*}/SHA256SUMS" -O "${image%/*}/SHA256SUMS.gpg"
    gpgv -q --keyring /usr/share/keyrings/ubuntu-cloudimage-keyring.gpg SHA256SUMS.gpg SHA256SUMS
    [ "$(sha256sum < base.img | cut -d' ' -f1)" = "$(grep "[ *]${image##*/}\$" SHA256SUMS | cut -d' ' -f1)" ]
    [ -f key ] || ssh-keygen -q -t ed25519 -N '' -f key
    printf '#cloud-config\ndisable_root: false\nntp: {enabled: false}\nusers:\n  - name: root\n    ssh_authorized_keys: ["%s"]\n' "$(cat key.pub)" > seed/user-data
    printf 'instance-id: scale\nlocal-hostname: scale\n' > seed/meta-data
    : > seed/vendor-data
    qemu-img create -q -f qcow2 -F qcow2 -b base.img disk.qcow2 "${SCALE_DISK:-80G}"
    # the seed is served on the loopback for the first start only
    timeout 300 python3 -I -m http.server 18990 --bind 127.0.0.1 -d seed > /dev/null 2>&1 &
    start ""
    ssh -n "${opts[@]}" -p "$port" root@127.0.0.1 'cloud-init status --wait > /dev/null; touch /etc/cloud/cloud-init.disabled; systemctl disable -q --now systemd-resolved; rm /etc/resolv.conf; printf "nameserver 1.1.1.1\noptions use-vc\n" > /etc/resolv.conf'  # names over TCP: a UDP lookup would open ports on the server
    ;;
reboot)
    ssh -n "${opts[@]}" -p "$port" root@127.0.0.1 poweroff || true
    while systemctl is-active -q scaletest-vm; do sleep 1; done
    start ",restrict=on"
    ;;
ssh) shift; exec timeout "${SCALE_LIMIT:-3600}" ssh -n "${opts[@]}" -p "$port" root@127.0.0.1 "$@" ;;
put) shift; exec scp -q "${opts[@]}" -P "$port" "$@" root@127.0.0.1:/root/ ;;
stop) sudo systemctl stop scaletest-vm ;;
remove)
    sudo systemctl stop scaletest-vm 2>/dev/null || true
    sudo systemctl stop scaletest.slice
    sudo rm -rf /run/systemd/system.control/scaletest.slice.d
    rm -rf "$dir"
    ;;
esac
