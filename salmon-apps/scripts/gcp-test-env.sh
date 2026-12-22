#!/usr/bin/env bash
# From an account, a billing account and a project name to a finished run of
# the real-GCP tests: sets the project up with salmon-gcp-test-env, then runs
# the Layer 4 group in it. See resources/gcp-real-tests.md.
#
#   salmon-apps/scripts/gcp-test-env.sh --account EMAIL --billing-account ID --project PROJECT_ID [more options]
#
# Every argument goes to `salmon-gcp-test-env config` (--help lists them).
# SETUP_ONLY=1 stops before the tests. Creates billable resources.
set -euo pipefail
cd "$(dirname "$0")/../.."

cabal build salmon-apps:exe:salmon-gcp-test-env
bin="$(cabal list-bin salmon-gcp-test-env)"

work="$(mktemp -d)"
trap 'rm -rf "$work"' EXIT
"$bin" config "$@" > "$work/directive.json"
"$bin" run up < "$work/directive.json"

if [ "${SETUP_ONLY:-}" = 1 ]; then exit 0; fi

env_file="$(python3 -I -c 'import json, os, sys; d = json.load(open(sys.argv[1])); print(os.path.join(os.path.dirname(d["keyFile"]), d["project"] + ".env"))' "$work/directive.json")"
# shellcheck disable=SC1090
. "$env_file"
cabal test salmon-apps --test-show-details=direct --test-option=-p --test-option='/Layer 4/'
