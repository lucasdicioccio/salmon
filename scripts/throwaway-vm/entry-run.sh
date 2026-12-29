#!/usr/bin/env bash
# entry.sh of a run: the same script as in the container (inside.sh), as the user of the tests,
# under that user's own systemd manager. Working directory: the unpacked request.
set -uo pipefail
uid=$(id -u salmon)
for _ in $(seq 300); do [ ! -S "/run/user/$uid/bus" ] || break; sleep 0.1; done
mapfile -d '' args <args
mapfile -t vars <vars

# What the machine writes is kept by its host up to a size, and a write beyond it is an I/O error
# here. The file system then stops answering: no program starts, so the agent can neither say how
# the run ended nor power off. This waits for the kernel's word of it, says it to the caller over the
# port (stdin; stdout is a pipe of the agent), who hangs up, and powers off, all with what the
# shell has in itself.
disk_full() {
  local line
  while IFS= read -r line; do
    case $line in *"I/O error, dev vda, "*"(WRITE)"* | *"Aborting journal on device vda"*) ;; *) continue ;; esac
    printf '\n%s\n@@remote-build %s disk-full\n@@remote-build %s exit 70\n' "$line" "${args[0]}" "${args[0]}"
    read -r -t 5 _ <&8
    echo o >"${SALMON_VM_SYSRQ:-/proc/sysrq-trigger}"
    return
  done < <(exec dmesg --follow --notime)
}
exec 8<&0
disk_full >&8 2>&8 &

chmod 0755 .
runuser -u salmon -- env "XDG_RUNTIME_DIR=/run/user/$uid" \
  systemd-run --user --quiet --pipe --wait --collect --expand-environment=no \
  -E PATH=/opt/ghc/bin:/usr/local/bin:/usr/bin:/bin:/usr/sbin:/sbin -E LANG=C.UTF-8 \
  -E SALMON_REMOTE_BUILD_STORE_DIR=/store -E SALMON_REMOTE_BUILD_WORK_DIR=/work -E SALMON_REMOTE_BUILD_HOME_DIR=/home/salmon -E SALMON_REMOTE_BUILD_LAST_WORD=command-ended \
  -E SALMON_REMOTE_BUILD_GUEST_PROGRAMS=/home/salmon/.cache/salmon/guest-fixtures/debian-trixie \
  "${vars[@]/#/-E}" bash "$PWD/inside.sh" "${args[@]}" \
  < <(exec 2>/dev/null; cat source.tar.gz; cat)
