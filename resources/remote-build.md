# Building and testing a commit on another machine

`scripts/remote-build.sh` builds a commit of salmon and runs a test suite on another machine, over ssh, in a
rootless podman container. It is for the times when the laptop is busy. It is **not** a replacement for the full suite:
the container has no podman, no systemd and no KVM, and the tests that need them are left out and listed by name.
With `--vm` the same command runs in [a throwaway virtual machine](#a-throwaway-virtual-machine), which has all three.

## Set it up once

The other machine needs rootless podman (5.x) and about 15 GB of disk. Nothing is installed on it. Which machine it is
stays out of the repository: write it in `~/.config/salmon/remote-build.conf` (or set the same variables in the
environment, or name another file with `SALMON_REMOTE_BUILD_CONF`):

```sh
SALMON_REMOTE_BUILD_HOST=user@host
SALMON_REMOTE_BUILD_SSH_OPTS="-i /path/to/key -o IdentitiesOnly=yes -o UserKnownHostsFile=/path/to/known_hosts"
```

The host key must already be known: the script never accepts a new one. It forwards no agent.

## Use it

```sh
scripts/remote-build.sh                       # HEAD: build all, then test salmon-ops-recipes
scripts/remote-build.sh --suite salmon-apps   # another suite; repeat --suite for several
scripts/remote-build.sh -p '/Harness/'        # only some tests, by tasty pattern
scripts/remote-build.sh --no-tests BRANCH     # build another commit
scripts/remote-build.sh size                  # how big the kept store is
scripts/remote-build.sh clear                 # delete it
```

- **What is sent** is the committed tree, so nothing has to be pushed. With uncommitted or untracked files the script
  refuses; naming the commit (`HEAD`) builds it anyway and says what was not sent.
- **What comes back** is the exit code, a summary, and the whole log, under `dist-newstyle/remote-build/`.
  0 means that every test that ran there passed. The other codes are in `--help`. A run cut short is never a result.
- **The summary** gives the counts, each failure with the start of its message, and the tests left out, by reason. Run those
  on a machine that has the tools, for instance `cabal test salmon-ops-recipes --test-option=-p --test-option='/Layer 2/'`.
  A test that only lacks a tool counts as passed for tasty; here it is subtracted.
- **Two runs at once**: the second is refused (exit 75), because one store serves one run. `--store NAME` gives it another
  store, empty at first.
- **Ctrl-C** ends the container and checks that it is gone. If the connection is lost, the container ends itself
  within two minutes. A laptop that sleeps for longer therefore loses its run.

## What is kept, and what the container can do

A named volume, `salmon-build-main`, holds the package index, the compiled dependencies and salmon's own build tree. GHC compares
sources by hash, so a kept build tree is reused from one commit to another; `--fresh-tree` rebuilds salmon itself from
nothing. If a result looks wrong, use that, then `clear`. The store grows with every dependency change: look at `size` now and then.

The container gets the source, that volume, 4 CPUs at most, 16 GB of memory, and low CPU and disk priority. It runs as an
unprivileged user with no capability and no way to gain one. It gets no other file of the machine, no key and no agent.
It does have the network, because cabal downloads packages, and the tests run with it too. All
runs that share a store trust each other: a commit's code can write into it.

## Measured

2026-12-27 and 28, on a machine with 4 cores (8 threads) and spinning disks, 4 CPUs allowed, `cabal build all` then the
`salmon-ops-recipes` suite; one run each, nothing else heavy running there.

| Stage | Empty store | Kept store, a string changed in `salmon-ops`, and two test modules | Kept store, a helper changed that most specs import |
|---|---|---|---|
| Index and downloads | 2 min 2 s | 12 s | 1 s |
| Dependencies | 7 min 38 s | 0 s | 0 s |
| `build all` | 4 min 55 s | 56 s | 1 s |
| The suite's build | 3 min 11 s | 23 s | 2 min 11 s |
| The suite | 6 min 50 s | 7 min 5 s | 6 min 45 s |
| **In all** | **24 min 37 s** | **8 min 40 s** | **9 min 3 s** |

A fourth run, with the kept store, after a rebase that brought changes deep in `salmon-ops`, with both suites: 15 min 30 s, 8 min 5 s of it building.

The store takes 4.3 GB after the first run (1.6 GB of cabal, 2.8 GB of build tree), 4.5 GB after a few more, and the image 6.4 GB.

**Against the laptop** (existing logs, not a paired measurement: other work beside it, other commits, `-j2` or 8 jobs):

- Building salmon alone, dependencies ready: `build all` took 5 min 49 s on the laptop (8 jobs, 23 December, a smaller tree), 4 min 55 s
  here. `salmon-ops`, `salmon-ops-recipes` and the suite, without `salmon-apps`: 9 min 5 s on the laptop at `-j2`; with `salmon-apps`, 8 min 6 s here.
- The suite took 58 to 66 min on the laptop in five full runs. **That is not comparable with 7 min here**: the laptop ran the tests
  that start containers and drive systemd, and the group of them that runs one after another is 28 to 30 min by itself. Here they are left out.

**What is left out there**: of 4829 tests, 4660 ran and passed and 169 were left out, wholly or in part. 47 of
these are left out of any ordinary run, because a variable asks for them (40 are the qemu tests of `SALMON_TEST_VMS`). The
other 122 are for the lack of:

- podman (77, with its quadlet generator): the container specs, the user-scope quadlets, OpenBao, the notifier;
- a `systemd --user` manager or its tools (23): the services, jobs and timers in user scope, `systemd-analyze`;
- `bwrap` (8), `node` (3), a supplementary group (3), and one or two each: `ssh`, `rsync`, `psql`, `plakar`, `zip`, qemu,
  root, an OpenSSL that can date a certificate in the future.

This list is of that day; the summary of each run is the one to read. `salmon-apps`: 729 passed and 8 were left out, of 737.

## A throwaway virtual machine

```sh
scripts/remote-build.sh --vm                  # HEAD in a fresh machine: build all, then salmon-ops-recipes
scripts/remote-build.sh --vm -p '/Layer 2/'   # --suite, -p, --no-tests, --logs, -v: as without --vm
scripts/remote-build.sh --vm --qemu-tests -p '/HardReset/'   # also tests that start virtual machines of their own
scripts/remote-build.sh vm-status             # the image the machines start from, and those running
scripts/remote-build.sh vm-image              # make that image again, from origin/master
```

The exit code, the summary, the log and the list of what is left out are the same. What differs:

- **A machine per run**, and up to four at once. Each starts from an image in which a commit of `master` is already built with both test
  suites, so only what the commit changes is compiled. Nothing it writes outlives it. When all four are in use the script exits with 75 and
  says so; it does not wait.
- **The tests that need podman or systemd run**, against the machine's own. With `--qemu-tests` so do those that start virtual machines
  (`SALMON_TEST_VMS=1`; nested KVM). All of them take two and a half hours more: name the ones wanted with `-p`.
  Those that boot `salmon-init` want `--init-tests` too, [see below](#what-boots-salmon-init).
- **Its size is set there**, not by the caller: 4 processors, 10 GB of memory, 9 GB of disk for what the run writes, four hours. `--cpus`, `--memory` and `--store` are refused with `--vm`.
- **A full disk ends the run.** More than those 9 GB: the machine goes at once, the script exits with 70 and the summary says `THE DISK OF THE
  VIRTUAL MACHINE WAS FULL`. What the log has until then is no result.
- **Its end is the caller's end.** Ctrl-C, a killed script, a killed `ssh`: the machine is gone within seconds. A caller that goes silent (a lost
  network, a laptop asleep) loses it after two minutes.

### What a machine can reach

DNS at two public resolvers, and public addresses on ports 80 and 443. Not: any address of the host that runs it (its public one
included), the other machines, private networks, IPv6, any other port. No port of the host leads to a machine. No key, token or file
of the caller or the host goes in; the request (the committed source and the scripts) comes over a channel of the hypervisor, so there is no ssh and
no key at all.

### Setting up the host

Needed there: KVM, `qemu-system-x86`, `qemu-utils`, `passt`, `nftables`, `nc` and `curl`. `salmon-throwaway-vms` installs none of them; it declares the
rest (two sockets, their units, a slice, a firewall table of its own, a system account):

```sh
t=$(cabal list-bin salmon-throwaway-vms)
$t config host --caller builder > vms.json    # in the checkout; --machines, --memory, --disk...: see --help
sudo $t run up < vms.json                     # on the host; `run down` takes it away again, the images too; the account stays
scripts/remote-build.sh vm-image              # then, from the laptop: the first image
```

The defaults want a host of 96 GB: a machine's disk is kept **in memory** (it is thrown away, and the host's disk is spared), so a machine takes up
to 20 GB of it. Smaller hosts: fewer machines, or smaller ones; a declaration that does not fit is refused at the first run.

### The image, and when to make it again

`vm-image` builds it from nothing: Debian's cloud image (by its SHA-512), Debian's packages as of a date (snapshot.debian.org), GHC and cabal (by their
SHA-256), all in `scripts/throwaway-vm/pins.sh`; then `salmon-dev-host`, the root file systems of the qemu tests, and the containers of
`scripts/throwaway-vm/images`. Not pinned: those last root file systems (Debian stable of the day) and the containers' tags. The Haskell
dependencies are the index state's.

It takes only a commit of `origin/master`, because every later run trusts what it leaves. Nothing makes it again by itself: an image that lags
behind `master` still works, each run then compiles the difference. Make it again when the machines' `build` stage gets long, and after a
change of dependencies or of `pins.sh`. It holds two of the four slots while it is made; the machines running keep the image they started
from, the next ones take the new one, and one older image is kept.

### Measured

2026-12-28, one run each unless said, on a server of 4 cores and 8 threads with 94 GB of memory that also serves other things.
The commit adds a module to `salmon-ops-recipes`, so everything above it is linked again.

| | container, warm store | machine | two machines side by side |
|---|---|---|---|
| Ready to build | 1 s | 10 s | 10 s, 11 s |
| `build all` | 1 s (built before) | 1 min 42 s | 2 min 34 s, 2 min 33 s |
| The suite's build | 24 s | 2 min 50 s | 4 min 36 s, 4 min 40 s |
| `salmon-ops-recipes`, 4877 tests | 7 min 18 s | 54 min | 53 min 33 s, 54 min 19 s |
| of these left out | 171 | 61 | 61 |
| The whole command | about 8 min | 59 min | 61 min, 62 min |

Another machine was at work during each of the machines' columns, and the container's build had less left to compile, so only the tests' rows compare
like with like. The time is the tests that the container leaves out: 37 minutes of containers (Patroni, failovers), 5 of user units; the
rest takes 11. For one of them use `-p`: a machine is ready in ten seconds.

The image: 59 min to make (dependencies 11, `build all` and suites 13, root file systems 11, toolchain and system 3, containers 1, saving 1; two other
machines were at work), 7.1 GB, and as much again for the one before.

### What boots salmon-init

The image has no static `salmon-init` and no tree for it. `--init-tests` makes them in the machine of the run, before the tests
(`scripts/throwaway-vm/init-tests.sh`), and puts the guests' consoles in the log:

```sh
# a Debian tree boots on salmon-init to a login: about 9 minutes, 3 of them for salmon-init and the tree
scripts/remote-build.sh --vm --qemu-tests --init-tests boot -p '/salmon-init boot/'
# and: the supervisor killed, and replaced by what its document names: about 16 minutes
scripts/remote-build.sh --vm --qemu-tests --init-tests all \
  -p '$0 ~ /salmon-init boot/ || $0 ~ /services survive/ || $0 ~ /the supervisor replaced by/'
```

```sh
# the images: the one whose supervisor is salmon; also the general machine and the C++ service (-p '/C++ service/')
scripts/remote-build.sh --vm --qemu-tests --init-tests machine -p '/small machine run by salmon/'
```

```sh
# a Debian with network, ssh and Postgres, its disk made by the commands of resources/database-machine.md
scripts/remote-build.sh --vm --qemu-tests --init-tests role -p '/a machine with a database/'
# seven machines that read what they run from one registry, by the commands of resources/machine-fleet.md
scripts/remote-build.sh --vm --qemu-tests --init-tests fleet -p '/a fleet of machines under salmon-init/'
```

The programs that `all`, `machine`, `role` and `fleet` add are linked statically against the machine's glibc, not musl as `salmon-guest-fixtures --static` does: that one
brings a GHC of its own, for which the machine's disk is too small.

### Still left out in a machine

As in any ordinary run, for want of a variable: the tests that start virtual machines (`--qemu-tests`; 41 on 2026-12-28, more since), PeerDB, Patroni behind HAProxy, the notifier's
build, `pg_textsearch`'s download, the build without the `http-server` flag, the big graph, rsync over a shim, `salmon-init` under `--pretend`. For want of something the
image does not have:

- with `--qemu-tests`, 8 of the 41 there were on 2026-12-28: the seven of `salmon-init` (without `--init-tests`) and the arm64 one (its root file system);
- `Debootstrap`: root (it is done by the image's making instead);
- `Cabal, Git, Npm, Spago take an Invoker`, `RunAs.Env`, `RunAs.Cwd`: the image `localhost/salmon-guest-builder`;
- `SelfUploadSpec` and `Bootstrap` over ssh: the image `localhost/salmon-self-upload-l2-ssh`;
- `SreBox.Experiments`: the image `localhost/salmon-tunnel-kit`;
- `Plakar`: `plakar`; `InitImage`: a built `salmon-init`; `Ownership ... as root`: `podman unshare`; a part of `OpenBao`: `agents-exe`.

## Changing the script

`scripts/remote-build-test.sh` tests it in about a minute without the other machine, with stand-in `ssh`, `podman`,
`cabal` and `qemu`. `scripts/remote-build-inside.sh` is the half that runs in the container. The names in the summary come from
`Test.NamedRuns`, in both test suites; a new test that lacks a tool must say `SKIPPED: why` on stderr to be listed by name.
