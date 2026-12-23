#!/bin/bash
# usage: chain.sh N DIR   a history of N one-line migrations, each after the one before
mkdir -p "$2"; prev=
for i in $(seq "$1"); do { [ -n "$prev" ] && echo "-- migrate.after: $prev"; echo "SELECT $i;"; } > "$2/$i.sql"; prev=$i.sql; done
cp "$2/$1.sql" "$2/tip.sql"
