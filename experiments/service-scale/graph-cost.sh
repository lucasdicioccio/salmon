#!/bin/sh
# What salmon itself spends on 1000 and 3000 services: no server needed.
# From the repository's root, after building the experimental package:
#   experiments/service-scale/graph-cost.sh OUTDIR
set -eu
here=$(dirname "$0")
out=$1
flags="--project-file=cabal.perso.project ${SCALE_BUILDDIR:+--builddir=$SCALE_BUILDDIR}"
packages=
for p in salmon-core-0.1.0.0 salmon-ops-0.5.0.0 salmon-ops-recipes-experimental-0.1.0.0; do packages="$packages -package-id $p-inplace"; done
# the versions salmon-ops was built with: the store may have several
conf=$(find "${SCALE_BUILDDIR:-dist-newstyle}/packagedb" -name 'salmon-ops-0.5.0.0-inplace.conf')
for p in aeson containers mtl text; do packages="$packages -package-id $(grep -oE "\b$p-[0-9][^ ]*" "$conf" | head -1)"; done
mkdir -p "$out"
# shellcheck disable=SC2086
cabal exec $flags -- ghc -v0 $packages -O1 -threaded -rtsopts -outputdir "$out/obj" -o "$out/graph-cost" "$here/GraphCost.hs"
for kind in proxied hosted signin; do
    for n in 1000 3000; do
        python3 "$here/declare.py" $kind $n > "$out/$kind-$n.json"
        for what in problems fold up up-concurrent tend; do
            for _ in 1 2 3; do
                printf '%s\t%s\t' $kind $n
                timeout 300 "$out/graph-cost" $what "$out/$kind-$n.json" +RTS -T -M4g || echo "$what: failed or over 5 minutes"
            done
        done
    done
done
