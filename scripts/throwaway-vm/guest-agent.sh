#!/usr/bin/env bash
# In the guest, as root, once: take a number and that many bytes of tar from the machine's port,
# run its entry.sh with the port as stdin and stdout, report how it ended, power off.
set -uo pipefail
exec 3<>/dev/virtio-ports/salmon.run 4>/dev/virtio-ports/salmon.result
dir=/run/salmon-vm
mkdir -p "$dir"
echo ready >&4
code=70
if IFS= read -r bytes <&3 && head -c "$bytes" <&3 | tar x --no-same-owner -C "$dir"; then
  (cd "$dir" && bash ./entry.sh) <&3 2>&1 4>&- | cat >&3
  code=${PIPESTATUS[0]}
fi
echo "exit $code" >&4
# an image is saved from this disk, so its file systems are closed properly
if [ -e "$dir/keep" ]; then systemctl poweroff; else systemctl poweroff --force --force; fi
