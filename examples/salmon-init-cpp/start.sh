#!/bin/sh
# start.sh IMAGE [MACHINE_DISK]: a virtual machine from this image, its console here, and its port
# 8080 at localhost:8080. Run it in the directory the images were built in. Ctrl-C ends it.
set -eu
image=$1 machine=${2:-}
if [ -w /dev/kvm ]; then set -- -enable-kvm -cpu host; else set -- -cpu max; fi
set -- -name hello -machine q35 -m 256 -smp 1 "$@" -nodefaults -display none \
  -sandbox on,obsolete=deny,elevateprivileges=deny,spawn=deny,resourcecontrol=deny \
  -bios kernel/OVMF.fd \
  -drive "if=none,id=image,format=raw,readonly=on,file=$image" -device virtio-blk-pci,drive=image,bootindex=0
if [ -n "$machine" ]; then
  set -- "$@" -drive "if=none,id=machine,format=raw,readonly=on,file=$machine" -device virtio-blk-pci,drive=machine
fi
exec qemu-system-x86_64 "$@" -netdev user,id=net,hostfwd=tcp:127.0.0.1:8080-:8080 \
  -device virtio-net-pci,netdev=net,romfile= -device virtio-rng-pci -serial stdio
