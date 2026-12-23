#!/bin/bash
# usage: scenario.sh BINARY OUT [CONFIGURED-BY]
# Everything the port is compared on, against the cluster of the container it
# runs in (it creates and drops databases and roles: disposable containers
# only). BINARY runs the directives, CONFIGURED-BY (default BINARY) prints them.
# OUT receives one file per step: exit code, report, and what is in the
# database and on disk afterwards. Random values (password bytes) are left out.
set -u
bin=$1; out=$2; conf=${3:-$1}
mkdir -p "$out"; out=$(realpath "$out")
fixture=$(realpath "$(dirname "$0")/fixture")
work=$(mktemp -d /root/work.XXXX); cp -r "$fixture/migrations" "$work/"; cd "$work" || exit 1
args=(--db appdb --db-owner app --db-passfile secrets/app.pass --db-extra-user reader)

admin() { runuser -u postgres -- psql -X -tA -d "${2:-postgres}" -c "$1" </dev/null 2>&1; }

state() { # state STEP DB
  { runuser -u postgres -- pg_dump --schema-only "$2" 2>&1 | grep -v '^\\\(un\)\?restrict'; } > "$out/$1.schema"
  { runuser -u postgres -- pg_dump --data-only --inserts "$2" 2>&1 | grep -v '^\\\(un\)\?restrict'; } > "$out/$1.data"
  { admin "SELECT rolname, rolcanlogin, rolsuper, left(rolpassword, 18) FROM pg_authid WHERE rolname !~ '^pg_' ORDER BY 1"
    admin "SELECT datname, pg_get_userbyid(datdba), datistemplate, datallowconn, shobj_description(oid, 'pg_database') FROM pg_database ORDER BY 1"
    find secrets /opt/salmon -printf '%M %u %g %s %p\n' 2>/dev/null | sed 's/^\(d[^ ]* [^ ]* [^ ]*\) [0-9]* /\1 - /' | sort -k5
  } > "$out/$1.state"
}

directive() { "$conf" config "$@"; }

apply() { # apply STEP VERB   (directive on stdin)
  "$bin" run "$2" > "$out/$1.report" 2> "$out/$1.stderr"
  echo "exit $?" > "$out/$1.exit"
}

directive migrate "${args[@]}" > "$out/migrate.json"

apply 1-first up < "$out/migrate.json";  state 1-first appdb
apply 2-again up < "$out/migrate.json";  state 2-again appdb

# a role whose password somebody changed
admin "ALTER ROLE reader PASSWORD 'changed'" > /dev/null
apply 3-drift up < "$out/migrate.json"
PGPASSWORD=$(cat secrets/reader.pass) psql -X -tA -h 127.0.0.1 -U reader appdb -c 'SELECT current_user, count(*) FROM customers' > "$out/3-drift.login" 2>&1

# a statement that fails, in the middle of a file
printf '%s\n' 'CREATE TABLE before_error (x int);' 'SELECT no_such_column FROM customers;' 'CREATE TABLE after_error (x int);' >> migrations/owner/011-seed.sql
apply 4-bad-sql up < "$out/migrate.json"; state 4-bad-sql appdb
cp "$fixture/migrations/owner/011-seed.sql" migrations/owner/

# a file psql cannot open: the node fails, and what stands on it is blocked
mv migrations/owner/011-seed.sql kept
apply 5-missing up < "$out/migrate.json"; state 5-missing appdb
mv kept migrations/owner/011-seed.sql

# the database refuses its owner
admin "ALTER ROLE app CONNECTION LIMIT 0" > /dev/null
apply 6-refused up < "$out/migrate.json"; state 6-refused appdb
admin "ALTER ROLE app CONNECTION LIMIT -1" > /dev/null

apply 7-down down < "$out/migrate.json"; state 7-down appdb

# templates and clones
oid() { admin "SELECT oid FROM pg_database WHERE datname = 'tpl'"; }
tpl=(--db tpl --db-owner app --db-passfile secrets/app.pass --db-extra-user reader)
directive template "${tpl[@]}" > "$out/template.json"
apply 8-template up < "$out/template.json"; state 8-template postgres; a=$(oid)
apply 9-template-again up < "$out/template.json"; b=$(oid)
echo '-- changed' >> migrations/owner/tip.sql
directive template "${tpl[@]}" > "$out/template-2.json"
apply 10-template-changed up < "$out/template-2.json"; c=$(oid)
[ "$a" = "$b" ] && echo "same oid when unchanged"  > "$out/10-template-changed.oid"
[ "$b" != "$c" ] && echo "new oid when changed" >> "$out/10-template-changed.oid"
directive clone --db copy --template tpl --db-owner app > "$out/clone.json"
apply 11-clone up < "$out/clone.json"; state 11-clone copy
apply 12-clone-again up < "$out/clone.json"
apply 13-clone-down down < "$out/clone.json"
admin "CREATE DATABASE copy" > /dev/null
apply 14-clone-foreign up < "$out/clone.json"
apply 15-clone-foreign-down down < "$out/clone.json"
directive clone --db appdb --template tpl --retain > "$out/clone-retain.json"
apply 16-template-down down < "$out/template-2.json"; state 16-template-down appdb

admin "DROP DATABASE IF EXISTS appdb" >/dev/null; admin "DROP DATABASE IF EXISTS copy" > /dev/null
admin "DROP ROLE IF EXISTS app" >/dev/null;  admin "DROP ROLE IF EXISTS reader" >/dev/null
rm -rf "$work" /opt/salmon
