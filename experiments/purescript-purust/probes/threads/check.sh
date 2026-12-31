#!/bin/bash
# What purust makes of a foreign Rust file in which one function uses a thread
# (specs/purescript-purust-round-five.md). `called` should print 42, `uncalled`
# "hello world". It runs in the `edit` image of ../../bench/compare.sh:
#
#   podman run --rm --network=none --cap-drop=ALL -v "$PWD":/threads:ro \
#     --entrypoint bash IMAGE /threads/check.sh
export HOME=/tmp CARGO_NET_OFFLINE=true
for v in ${VERSIONS:-$(ls /purust)}; do
  cp -r "/b/$v/mig" /tmp/p && cd /tmp/p || exit 1   # for its libraries
  for case in called uncalled; do
    for flag in "" --single-threaded; do
      rm -rf src output /tmp/app; cp -r "/threads/$case" src
      if "/purust/$v/bin/purust" --main Main $flag -o /tmp/app > /tmp/log 2>&1; then
        said=$(/tmp/app 2>&1); echo "$v $case ${flag:-(no flag)}: compiles, exit $?: $(echo "$said" | paste -s -d' ' | cut -c1-200)"
      else echo "$v $case ${flag:-(no flag)}: DOES NOT COMPILE: $(grep -E '^error' /tmp/log | sort -u | head -2 | paste -s -d'|' | cut -c1-200)"; fi
    done
  done
  cd /; rm -rf /tmp/p
done
