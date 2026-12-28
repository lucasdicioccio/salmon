#!/usr/bin/env bash
# One throwaway virtual machine, on the machine that gives them out: what the units of
# SreBox.ThrowawayVms run, one process tree per connection. Not meant to be called by hand.
#
#   run-machine.sh run|image      with machine.env in the environment
#
# stdin and stdout are the caller's connection. It says one line, then sends BYTES bytes (a tar
# with entry.sh, which the guest runs as root), then a newline every few seconds for as long as
# it is there:
#
#   salmon-vm 1 RUN BYTES                         run: from the current image
#   salmon-vm 1 RUN BYTES NAME URL SHA512         image: from the system image at URL; saved as main-NAME
#
# Everything written goes to VM_WORK, a tmpfs of this unit alone. When this script ends, or is
# killed, systemd ends the rest and the tmpfs is gone: there is nothing to clean here.
set -uo pipefail

MODE=$1
exec 6<&0 </dev/null
RUN=-
say() { printf '@@remote-build %s %s\n' "$RUN" "$*"; }
refuse() { # refuse CODE MESSAGE
  printf '@@vm refused %s %s\n' "$1" "$2"
  exit "$1"
}

read_request() {
  local word version bytes name url sum rest
  IFS=' ' read -r -t 30 word version RUN bytes name url sum rest <&6 || refuse 64 "no request came"
  [ "$word $version" = "salmon-vm 1" ] || refuse 64 "this machine speaks version 1 of the request"
  [[ $RUN =~ ^[A-Za-z0-9][A-Za-z0-9-]{0,79}$ ]] || refuse 64 "not a run's name"
  [[ $bytes =~ ^[1-9][0-9]{0,9}$ ]] || refuse 64 "not a size"
  BYTES=$bytes
  if [ "$MODE" = image ]; then
    [[ $name =~ ^[A-Za-z0-9][A-Za-z0-9-]{0,79}$ ]] || refuse 64 "not an image's name"
    [[ $url =~ ^https://[A-Za-z0-9./_-]+$ ]] || refuse 64 "not an address to take the system image from"
    [[ $sum =~ ^[0-9a-f]{128}$ ]] || refuse 64 "not a SHA-512"
    NAME=$name URL=$url SUM=$sum
  fi
}

# The locks go with this process. An image needs as many slots as cover its memory.
take_slots() {
  local wanted=1 got=0 i fd kb unit=$VM_UNIT_MB
  if [ "$MODE" = image ]; then wanted=$VM_IMAGE_SLOTS unit=$VM_IMAGE_UNIT_MB; fi
  for ((i = 1; i <= VM_SLOTS && got < wanted; i++)); do
    exec {fd}>"$RUNTIME_DIRECTORY/slot-$i" || refuse 70 "cannot open a slot's lock"
    if flock -n "$fd"; then got=$((got + 1)); else exec {fd}>&-; fi
  done
  [ $got = "$wanted" ] || refuse 75 "all $VM_SLOTS machines are in use (this needs $wanted): try again later"
  kb=$(awk '$1 == "MemTotal:" { print $2 }' /proc/meminfo)
  [ $((VM_SLOTS * VM_UNIT_MB + VM_RESERVE_MB)) -le $((kb / 1024)) ] ||
    refuse 70 "$VM_SLOTS machines of $VM_UNIT_MB MB do not fit in this host: declare fewer or smaller ones"
  kb=$(awk '$1 == "MemAvailable:" { print $2 }' /proc/meminfo)
  [ $((unit + VM_RESERVE_MB)) -le $((kb / 1024)) ] ||
    refuse 75 "only $((kb / 1024)) MB of memory are free there: try again later"
}

# The system image, once; what is on disk was checked when it came.
fetch_base() {
  BASE=$VM_IMAGES/base-${SUM:0:32}.qcow2
  [ ! -e "$BASE" ] || return 0
  say "note fetching the system image"
  curl -fsSL --retry 3 --max-time 1800 -o "$VM_WORK/base" "$URL" &&
    echo "$SUM  $VM_WORK/base" | sha512sum -c --quiet &&
    cp "$VM_WORK/base" "$BASE.new" && mv "$BASE.new" "$BASE" && rm "$VM_WORK/base"
}

# A guest that has no agent yet: cloud-init puts it there and starts it, as a unit of its own: from
# within cloud-init, a package that starts a service would wait for the end of the boot, for ever.
seed() {
  mkdir "$VM_WORK/seed"
  printf 'instance-id: %s\nlocal-hostname: salmon-vm\n' "$RUN" >"$VM_WORK/seed/meta-data"
  cat >"$VM_WORK/seed/user-data" <<X
#cloud-config
package_update: false
ssh_pwauth: false
users: []
write_files:
  - {path: /usr/local/sbin/salmon-vm-agent, permissions: "0755", encoding: b64, content: $(base64 -w0 "$VM_AGENT")}
runcmd:
  - [systemd-run, --no-block, -p, OOMPolicy=continue, bash, /usr/local/sbin/salmon-vm-agent]
X
}

start_guest() { # start_guest BACKING
  local r resolvers=() drives=()
  for r in $VM_RESOLVERS; do resolvers+=(-D "$r"); done
  qemu-img create -q -f qcow2 -F qcow2 -b "$1" "$VM_WORK/disk.qcow2" 64G || return
  if [ "$MODE" = image ]; then
    seed
    drives=(-blockdev "driver=vvfat,node-name=seed,dir=$VM_WORK/seed,label=CIDATA,read-only=on" -device virtio-blk-pci,drive=seed)
  fi
  # In /tmp, the unit's own (PrivateTmp): AppArmor lets passt put a socket there and not in VM_WORK.
  local NET=${VM_NET:-/tmp/net.sock}
  # The guest's network: its connections become this process's, which the host's rules hold back.
  passt -f -q -4 -a 10.0.2.15 -n 24 -g 10.0.2.2 --no-map-gw -t none -u none "${resolvers[@]}" \
    -s "$NET" >"$VM_WORK/net.log" 2>&1 &
  for _ in $(seq 100); do [ ! -S "$NET" ] || break; sleep 0.05; done
  [ -S "$NET" ] || { cat "$VM_WORK/net.log"; return 1; }
  mkfifo "$VM_WORK/in"
  : >"$VM_WORK/result"
  # -vga: without a display device Debian's boot loader resets the machine.
  # cache=unsafe: nothing on this disk outlives the machine, but for an image, saved after a clean shutdown.
  qemu-system-x86_64 -name "salmon-$RUN" -nodefaults -no-user-config -display none -vga std -no-reboot \
    -sandbox on,obsolete=deny,elevateprivileges=deny,spawn=deny \
    -enable-kvm -cpu host -smp "$VM_CPUS" -m "$VM_MEMORY_MB" \
    -device virtio-blk-pci,drive=disk,bootindex=0 \
    -drive "id=disk,file=$VM_WORK/disk.qcow2,if=none,format=qcow2,cache=unsafe,werror=report,discard=unmap,detect-zeroes=unmap" "${drives[@]}" \
    -netdev "stream,id=net,server=off,addr.type=unix,addr.path=$NET" -device virtio-net-pci,netdev=net \
    -device virtio-rng-pci -device virtio-serial-pci \
    -chardev stdio,id=run,signal=off -device virtserialport,chardev=run,name=salmon.run \
    -chardev "file,id=result,path=$VM_WORK/result" -device virtserialport,chardev=result,name=salmon.result \
    -serial "file:$VM_WORK/console" <"$VM_WORK/in" &
  QEMU=$!
  exec 5>"$VM_WORK/in"
}

# The guest's agent writes "ready", and "exit N" at the end.
await_agent() {
  local i
  for ((i = 0; i < 3000; i++)); do
    ! grep -q '^ready' "$VM_WORK/result" || return 0
    kill -0 "$CALLER" 2>/dev/null || caller_gone
    kill -0 "$QEMU" 2>/dev/null || break
    sleep 0.1
  done
  echo "the guest did not get ready; the end of its console:"
  tail -c 4000 "$VM_WORK/console" | tr -cd '\11\12\40-\176'
  return 1
}

caller_gone() {
  say "caller-gone"
  exit 74
}

# Ends when the caller says nothing for a while, or is gone.
watch_caller() {
  while IFS= read -r -t "$VM_IDLE" -n 1 _; do :; done
}

# To the guest: how much, the request, then a sign of life for as long as this machine lives.
feed() {
  echo "$BYTES" && cat "$VM_WORK/request" && rm "$VM_WORK/request" || return
  while sleep 10 && echo 2>/dev/null; do :; done
}

save_image() {
  local file=$VM_IMAGES/main-$NAME.qcow2 previous began=$SECONDS
  previous=$(readlink "$VM_IMAGES/current")
  say "stage save"
  qemu-img convert -m 8 -W -O qcow2 -c -o compression_type=zstd "$VM_WORK/disk.qcow2" "$VM_IMAGES/current.new.qcow2" || return
  mv "$VM_IMAGES/current.new.qcow2" "$file" && ln -s "main-$NAME.qcow2" "$VM_IMAGES/current.new" && mv -T "$VM_IMAGES/current.new" "$VM_IMAGES/current" || return
  # the one before stays: a machine may be starting from it
  find "$VM_IMAGES" -maxdepth 1 -name 'main-*.qcow2' ! -name "main-$NAME.qcow2" ! -name "${previous:-none}" -delete
  find "$VM_IMAGES" -maxdepth 1 -name 'base-*' ! -name "${BASE##*/}" -delete
  say "note the new image is main-$NAME, $(du -h "$file" | cut -f1)"
  say "done save 0 $((SECONDS - began))"
}

# A function, so that all of this is read before it runs: the file may be replaced meanwhile.
main() {
  read_request
  take_slots
  started=$SECONDS
  say "stage machine"
  timeout 900 head -c "$BYTES" <&6 >"$VM_WORK/request"
  [ "$(stat -c %s "$VM_WORK/request")" = "$BYTES" ] || caller_gone
  watch_caller <&6 &
  CALLER=$!
  if [ "$MODE" = image ]; then
    rm -rf "$VM_IMAGES"/current.new*
    fetch_base || refuse 69 "could not get the system image"
  else
    BASE=$(readlink -e "$VM_IMAGES/current") || refuse 69 "there is no image yet: make one with vm-image"
    say "image $(basename "$BASE" .qcow2)"
  fi
  start_guest "$BASE" || refuse 70 "could not start a guest"
  await_agent || refuse 70 "the guest did not start"
  say "done machine 0 $((SECONDS - started))"
  feed >&5 &
  exec 5>&-
  wait -n "$QEMU" "$CALLER"
  if kill -0 "$QEMU" 2>/dev/null; then caller_gone; fi
  wait "$QEMU"
  code=$(sed -n 's/^exit \([0-9][0-9]*\)$/\1/p' "$VM_WORK/result")
  if [ -z "$code" ]; then
    echo "the guest ended before its command; the end of its console:"
    tail -c 4000 "$VM_WORK/console" | tr -cd '\11\12\40-\176'
    exit 70
  fi
  if [ "$MODE" = image ] && [ "$code" = 0 ]; then save_image || code=70; fi
  say "exit $code"
  exit "$code"
}

main
