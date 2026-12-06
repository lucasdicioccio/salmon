# Revision history for salmon-ops-recipes

## 0.4.0.2 -- 2026-12-06

Requires `salmon-ops ^>=0.4.0.1` (unchanged).

* `SreBox.PostgresPairPrereqs`: when a package is missing, refresh the apt lists once
  (`apt-get update`) before installing it. A fresh image with stale lists (e.g. GCE Ubuntu 24.04,
  no universe index) failed "Unable to locate package pgbouncer" on every run. A machine that
  already has every package still does no apt work. Covers the members' and the bouncer's
  packages; the rendered prerequisite script changes accordingly.

## 0.4.0.1 -- 2026-12-05

No change to the library's own code. Requires `salmon-ops ^>=0.4.0.1`.

* Tests (Layer 0, fake gcloud) for a failed read of an attached certificate, which need the fix in
  `salmon-ops` 0.4.0.1.

## 0.4.0.0 -- 2026-12-01

Requires `salmon-ops ^>=0.4.0.0`.

Breaking for code that builds a `SreBox.PostgresPair.Bouncer` with record syntax (two new fields);
a JSON directive without them reads as before.

* `SreBox.PostgresPair.Bouncer`: `bouncer_default_pool_size` and `bouncer_max_client_conn`
  (optional, defaulting to the 20 and 200 the ini always had), written to the bouncer's
  `pgbouncer.ini` and checked by `bouncerProblems` (positive, pool not above the client limit).

## 0.3.0.0 -- 2026-10-31

No change to the library's own code. Requires `salmon-ops ^>=0.3.0.0`, whose exports changed.

* Every external dependency now carries a PVP upper bound.
* Tests for the ClickHouse, PeerDB and `run serve` start-up/`--once`/`--json-log` additions of
  `salmon-ops` (Layer 0; Layer 2 under podman, PeerDB opt-in with `SALMON_TEST_PEERDB=1`).

## 0.2.0.0 -- 2026-10-23

Breaking: `SreBox.PostgresPair`'s records and some exported functions changed. Requires
`salmon-ops ^>=0.2.0.0`.

* `SreBox.PostgresPair`: one bouncer routing several databases, `hostssl` and SCRAM for
  replication and rewind, a member's SSH address separate from its replication address, every
  script under one `sudo` when the SSH login is not root.
* New `SreBox.PostgresPairPrereqs`: what a pair assumed was done first, as nodes.
* New `SreBox.PgVectorDemo`: index a directory of text and images into pgvector with a
  llama-server, clip.cpp or a model-free stand-in embedder, and search it by cosine distance.
* New `SreBox.WireGuardMesh`: declared peers, groups and policies unfolded per host.
* New `SreBox.Gcp.PlakarGcsBackup`; `SreBox.Gcp.VmProvision` exports the startup script that makes
  an instance trust the SSH CA.

## 0.1.0.0 -- 2026-10-01

* First release.
