#!/bin/bash
# usage: peak.sh COMMAND...   the command's own peak resident set, in kB, not
# its children's (`time` reports the largest of them all). Sampled: the last
# reading of VmHWM before it exits.
"$@" <&0 > /dev/null 2>&1 &
pid=$!; last=0
while v=$(awk '/VmHWM/{print $2}' /proc/$pid/status 2>/dev/null) && [ -n "$v" ]; do last=$v; sleep 0.005; done
wait $pid; echo "peak_kb=$last exit=$?"
