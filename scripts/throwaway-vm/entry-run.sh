#!/usr/bin/env bash
# entry.sh of a run: the same script as in the container (inside.sh), as the user of the tests,
# under that user's own systemd manager. Working directory: the unpacked request.
set -uo pipefail
uid=$(id -u salmon)
for _ in $(seq 300); do [ ! -S "/run/user/$uid/bus" ] || break; sleep 0.1; done
mapfile -d '' args <args
mapfile -t vars <vars
chmod 0755 .
runuser -u salmon -- env "XDG_RUNTIME_DIR=/run/user/$uid" \
  systemd-run --user --quiet --pipe --wait --collect --expand-environment=no \
  -E PATH=/opt/ghc/bin:/usr/local/bin:/usr/bin:/bin:/usr/sbin:/sbin -E LANG=C.UTF-8 \
  -E SALMON_REMOTE_BUILD_STORE_DIR=/store -E SALMON_REMOTE_BUILD_WORK_DIR=/work -E SALMON_REMOTE_BUILD_HOME_DIR=/home/salmon -E SALMON_REMOTE_BUILD_LAST_WORD=command-ended \
  -E SALMON_REMOTE_BUILD_GUEST_PROGRAMS=/home/salmon/.cache/salmon/guest-fixtures/debian-trixie \
  "${vars[@]/#/-E}" bash "$PWD/inside.sh" "${args[@]}" \
  < <(exec 2>/dev/null; cat source.tar.gz; cat)
