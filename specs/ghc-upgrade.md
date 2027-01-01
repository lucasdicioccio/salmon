# Which GHC after 9.10.3?

Status: a trial, done on 2027-01-01. Nothing is upgraded: salmon is still made with GHC 9.10.3. The owner picks the version and the date.

## Recommendation: GHC 9.14.2, with cabal 3.18.2.0

Of the two versions tried, only this one is without both faults that made us look. **salmon needs no code change for it, and every public package
we tried compiles with it.** The price:

- **version bounds of five of our own packages on Hackage** (no new code: metadata revisions are enough), and six places in agents-exe;
- **two packages of other people** (`postgresql-simple`, `feed`) that compile but do not say so yet. Each program that uses them needs a line
  `allow-newer` in its `cabal.project` until they do. Its maintainers have not answered the request at `postgresql-simple`, open since May 2026;
- **cabal has to move at the same moment**, for everybody on the machine: see "cabal" below.

9.12.5 costs less (bounds of two of our packages, no `allow-newer` left afterwards), but it keeps the fault that stopped salmon's own server and tests, and GHC plans no
further 9.12 release. It would probably mean a second upgrade. 9.14 is the series GHC marks for long-term support, and 9.14.3 is planned.

## The two faults

| | 9.10.3 (today) | 9.12.5 | 9.14.2 |
|---|---|---|---|
| released | September 2025 | December 2026 | December 2026 |
| **A thread that waits is never woken** (GHC #26324) | **hangs** in 32 of 50 runs | 0 of 200 runs | 0 of 200 runs |
| **Waiting on a closed socket loses a lock for good** (GHC #21969) | **hangs, every time** | **hangs, every time** | gone |

Both were shown with a small program (`experiments/ghc-runtime-faults/`) on the same machine.

- The first is what hung agents-exe's tests. Its fix came with 9.12.4 and 9.14.1; the release notes of 9.12.5 and 9.14.2 do not repeat it, and we checked that both
  have it in their source. The 9.10 series does not have it: a 9.10.4 is planned, and on the day of the trial its branch had neither fix.
- The second stalled salmon's web server and its test suite (notes, "The suite hang's cause"). No release note names it. 9.14.2 has the change that removes the cause. A second, protective change
  (closing always gives the lock back) is only in GHC's development version.

## What has to change

"Compiles" means the package, its programs and its tests, with the newest packages on Hackage on that day.

| Package | 9.12.5 | 9.14.2 | Work |
|---|---|---|---|
| **salmon**, all packages | tests' `ghc-heap` bound. All tests that ran pass | the same, and `base` | done here |
| salmon's experimental package | compiles once kitchen-sink's bound is lifted | the same, with tramaj-hs, prodapi and `feed` | none of its own |
| **prodapi** | `cookie` bound of `prodapi-userauth`; compiles, its test suite passes | also `http-api-data` in three packages; `postgresql-simple` | small: bounds only. (The tests of `prodapi-pg` ask for `base` 4.19, so they don't resolve with 9.10.3 either) |
| **tramaj** | nothing | `base` bound of `tramaj-hs` and `tramaj-hpdf` | small: bounds only |
| **acme-not-a-joke** (three packages) | nothing | nothing | none |
| **microdns** | nothing | nothing of its own: waits for `prodapi-web` | none |
| **kitchen-sink** 0.5.0.0 (and 0.2.0.0, which salmon uses), from Hackage | `base` bound | `base` bound; `tramaj-hs`, prodapi, `feed` | small: bounds only |
| **agents-exe** | compiles, with a new `cabal.project.freeze` | also six uses of a record field in two files (`MCP/Server.hs`, `MCP/Server/Runtime.hs`), because it stops at warnings and 9.14 has a new one; `tramaj-hs`, prodapi, `postgresql-simple` | small: a freeze file; six lines of code for 9.14 |
| Private services | the packages they take from Hackage compile | compiles with `allow-newer` for `postgresql-simple` and `tramaj-hs` | their own code was not tried |

Nothing stopped compiling for good with either version. No package needed new code but agents-exe; with the new warning allowed it compiles too.
Compiling salmon and its tests from nothing, dependencies included, took 41 minutes with 9.12.5 and 44 with 9.14.2, on 2 CPUs.

**On Hackage** (nothing was uploaded):

| Package | Bound to widen | Needed for | Who |
|---|---|---|---|
| `kitchen-sink` 0.5.0.0, and 0.2.0.0 as long as salmon's experimental package needs it | `base <4.21` | both | the owner |
| `prodapi-userauth` | `cookie <0.5`, `http-api-data <0.7` | both (the second for 9.14) | the owner |
| `prodapi`, `prodapi-web` | `http-api-data <0.7` | 9.14 | the owner |
| `tramaj-hs` | `base <4.22` | 9.14 | the owner |
| `salmon-core`, `-ops`, `-ops-recipes`, `-apps` | `base <4.22` | 9.14, and only for people who take salmon from Hackage | the owner, with the next release |
| `postgresql-simple` 0.7.0.1 | `base <4.22`, `template-haskell <2.24` | 9.14 | its maintainers; asked in their issue 169, open since 4 May 2026 |
| `feed` 1.3.2.1 | `base <4.22` | 9.14 | its maintainers; done in their repository in August 2026, not released |

**cabal.** GHC 9.12.5 and 9.14.2 share the build slots with cabal in a new way that only cabal 3.18 knows, and cabal 3.18 no longer knows the old way of 9.10.3. With the wrong pair everything still builds, with
a warning, but the modules of a package compile one after another. The library `salmon-ops` alone, 4 CPUs, one run each:

| | cabal 3.16.1.0 | cabal 3.18.2.0 |
|---|---|---|
| GHC 9.10.3 | 174 s | 363 s |
| GHC 9.14.2 | 385 s | 167 s |

So the compiler and cabal should change on the same day, for everybody who shares the machine. cabal 3.18 also compiled the dependencies again, once.

**In salmon, on the day of the switch** (not done here): the version and its checksums in `scripts/throwaway-vm/pins.sh`, `scripts/remote-build.sh` (its container image),
`.github/workflows/release.yml`, `SreBox.GuestFixtures`, `SreBox.Arm64Build` and the image in `SreBox.BucketteNotifier`, and the documents that name it. There was no official `haskell` container image for 9.14.2 or 9.12.5
yet (the newest were 9.14.1 and 9.12.4).

**For editors**: the newest Haskell Language Server (2.15.0.0) supports GHC up to 9.14.1, according to GHC's status page, not 9.14.2.

## Tests

The same source, in the same container image, with each compiler. The container has no podman, systemd or qemu.

| Suite | 9.10.3 | 9.12.5 | 9.14.2 |
|---|---|---|---|
| `salmon-ops-recipes` | 5447: 5207 passed, 240 left out | the same | the same |
| `salmon-apps` | 802: 744 passed, 58 left out | the same | the same |
| `salmon-ops-acme` | 13 passed; the cases with an ACME server left out | the same | the same |
| `salmon-ops-recipes-experimental` | 402: 399 passed (some of them left out), 3 failed | the same | the same |
| `prodapi-pg` (prodapi's only suite) | passed | passed | passed |

- The tests left out by name are the same ones with all three. They need podman, a `systemd --user`, qemu, root, Node.js, `psql` or `ssh`, or are switched on by hand.
- The three failures are the same with all three: these tests call `systemctl` or `podman` and do not look first whether they are there.
- No test behaved differently with a new compiler. New warnings in salmon: none but the one about cabal, above.

## Not tried

- **The tests that start containers, systemd units and virtual machines, with a new compiler.** They are the ones that exercise running programs the most, and should be the first thing run after the switch.
- The test suites of tramaj, acme-not-a-joke, microdns, kitchen-sink and agents-exe (compiled, not run). So it is not shown that agents-exe's tests stop hanging.
- The speed and memory use of the programs made; static and arm64 builds; the release workflow; the private services' own code.
