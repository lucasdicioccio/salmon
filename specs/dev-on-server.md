# Developing on a rented server: remote builds, or a machine per take

Status: **a study with a recommendation; its guests are built** (feature `f43033cd`), after a smaller first step
(2026-12-27, feature `fa22c8b9`). `scripts/remote-build.sh` sends a commit there, builds it and runs a suite, in a rootless container
or, with `--vm`, in a throwaway guest from an image of `master`; guide in `resources/remote-build.md`. The guests are section 6's
point 2, with two differences: their network is a user-space one (`passt`), without a bridge or forwarding on the host, and their disks are
in memory. There is no bucket, and nothing sends a build back to the laptop when the slots are full: the script says so and stops.

The study: projectz feature `48a97508`, 2026-12-23. The owner
asked how the robots that implement features could use a rented 8-core server: for compilation only, or by
living there; with a virtual machine per implementer as one idea; and whether a buckette bucket should
manage how full the machine is. The owner's decisions are listed at the end (section 8).

Each claim is marked: **[measured]** on 2026-12-23, by the runs in section 2; **[read]** in this repository,
in its notes or in a tool's own help; **[inferred]**: reasoning, not tried.

Words: a *take* is one implementer working on one feature. A *guest* is a KVM virtual machine. *Home* is the
laptop where the robots run today.

## 1. In short

- **The cheapest gain needs no server.** `cabal build all --semaphore` took half the time of today's plain
  `cabal build all`, on both machines: 13 min 10 s to 6 min 22 s on the shared laptop, 9 min 48 s to 4 min
  36 s on the server **[measured]**. It should be adopted first, whatever is decided below.
- **One build is only somewhat faster on the server** (1.3 to 1.4 times, against a laptop in use). What the
  server adds is *room*: four builds at once each finish about as fast as one does on the laptop today, and
  the laptop stays free.
- **A guest costs about 5 %** and is ready in 17 s **[measured]**, so isolation is nearly free here. Podman
  tests and a qemu test run inside a guest. With a golden image that holds `master`'s build
  tree, rebuilding everything, tests included, after a small edit takes under a minute **[measured]**.
- **Recommendation:** robots stay at home and send heavy builds and tests to a throwaway guest per take, at
  most four at once, with the limit enforced on the server. No credential goes there. A bucket comes second,
  in front of that limit and never instead of it.

## 2. What was measured

**The server**: an older Xeon with 4 cores and 8 threads (the "8 cores" are threads), 94 GB of memory, two
mirrored spinning disks, Ubuntu 26.04. Its disks were still doing the mirror's first synchronisation during
all runs, so disk-bound figures are pessimistic. An update of the host (4.3) also ran during the first part
of the four-guest run with 2 virtual CPUs, and two idle stray guests (6 % of a thread each) during the runs
after it. **The laptop**: i7-8565U, also 4 cores and 8 threads, 30 GB, NVMe. Two runs, one of each kind,
while it was shared with other work (load average 5 to 15 for the first, 7 to 9 for the second): a fair
picture of a working day, not of the hardware. Both: GHC 9.10.3, cabal 3.16.1.0, `master` at `2bde7971`,
`cabal build all` with cabal's defaults.

*Cold* is an empty cabal store, downloads included. *Warm* is a filled store and an empty build tree, which
is what a new worktree starts with.

| Run | Wall time | Notes |
|---|---|---|
| Server, cold: dependencies only | 7 min 31 s | 5.1 threads busy on average |
| Server, warm, one build | 9 min 45 s and 9 min 48 s | 1.4 threads busy; about 3 GB of memory |
| Server, warm, one build, `--semaphore -j8` | **4 min 36 s** | same 285 modules; GHC compiles modules in parallel |
| Server, warm, two at once | 10 min 14 s each | +4 % |
| Server, warm, four at once | 11 min 54 s each | +21 %; 12 GB of memory in all |
| Server, warm, with `--enable-tests` | 13 min 46 s | |
| Server, nothing to do / a comment in `Extension.hs` | 0.5 s / 39 s | GHC compares sources by hash; the 39 s is mostly relinking |
| Guest (8 virtual CPUs, 16 GB), cold: dependencies only | 8 min 2 s | +7 % |
| Guest (8 virtual CPUs, 16 GB), warm | 10 min 13 s | +5 % |
| Two guests at once (8 virtual CPUs each), warm | incomplete | stopped from outside at 9 min 33 s, in the last package: see 4.3 |
| Four guests at once (2 virtual CPUs, 8 GB each), warm | 14 min 10 s to 14 min 15 s | |
| Four guests at once (4 virtual CPUs, 12 GB each), warm, `--semaphore -j4` | 13 min 9 s to 13 min 34 s | the shape recommended here |
| Rootless podman, the store mounted `:O`, warm | 10 min 35 s | +8 % |
| Laptop, warm, while shared | 13 min 10 s | |
| Laptop, warm, `--semaphore -j8`, while shared | **6 min 22 s** | |

How to read it:

- **Plain `cabal build all` hardly uses the machine.** salmon is a few large packages in a chain, and by
  default GHC compiles a package's modules one after another. `--semaphore` lets cabal and GHC share one
  pool of threads.
- **The laptop's time moves with its load**, the server's repeated within 1 %.
- **Memory is not the constraint** at four builds. Threads are.
- **The slow disk is hidden by memory** during builds. It shows elsewhere: package installation took minutes.

## 3. The four options

| | 1. Robots at home, builds over ssh | 2. A guest per take | 3. A container per take | 4. Robots on the server |
|---|---|---|---|---|
| Speed | the server's own | about 5 % less than 1 | about 8 % less than 1 | as 1, 2 or 3, minus the sync |
| Boundary around a take | a Unix account; none between takes sharing it | its own kernel, disk and network | namespaces, shared kernel | whatever it is combined with |
| Root for the take's own tests | no (must not have it) | yes, inside the guest | only the container's | depends |
| Layer 2 (podman, user systemd) | on the host, shared ports clash | yes | nested podman: not tried | depends |
| Layer 3 (qemu) | needs grants on the host | yes: a qemu test ran inside the guest | needs `/dev/kvm` and a bridge passed in: not tried | depends |
| Credentials on the server | none | none | none | model login, GitHub, projectz |
| Work survives the machine | yes, it never left home | yes, if the worktree stays at home | same | only what was pushed |
| Laptop closed | everything stops | everything stops | everything stops | work goes on |

They are less four alternatives than two choices: **where the robot runs** (home, or 4) and **what a build
runs in** (the host, a container or a guest). Options 1, 2 and 3 share one interface, "sync a worktree to an
ssh target, run a command there, get its output and exit code back", and differ only in the target. That is
what lets a first step be small.

### 3.1 Robots at home, builds over ssh

- **In and out.** The worktree stays at home and is the only copy that matters. `git ls-files` through `rsync`
  sends 1130 files (64 MB) in 2.2 s the first time and 0.5 s after that **[measured]**. The list must also carry
  untracked, unignored files (`git ls-files -co --exclude-standard`) and delete what the take deleted;
  the ignored directories, where credentials live, are never sent. Only output and the exit code come back;
  a binary of 65 MB takes a few seconds at the 20 MB/s seen **[measured]**.
- **Isolation is the weak side.** A build runs arbitrary code (Template Haskell, `Setup.hs`, tests). An
  operator's account that can use sudo must never run one: the build would be root on a machine that also
  runs a public service. A build account has no sudo, is not in the `kvm` group, and holds no ssh key of its
  own. Even then all takes share one uid, unless each gets its own account.
- **Credentials.** The server gets a public key. The robot's side needs a private key that opens the build
  account only, not the operator's.
- **Loss.** A dropped connection must not kill a build nor leave it running for ever: run it as a transient unit
  with a run-time limit, follow its journal, and reattach by name. The measurements here were run detached
  for that reason.

### 3.2 A guest per take

- A **golden image** holds the OS, GHC, the package index and a filled cabal store. A take gets a
  qcow2 overlay on it: creating one takes no time, the guest writes only to its overlay, and deleting the file
  removes everything the take did.
- **Measured:** a guest answers ssh 17 s after its start. The golden image is 7.2 GB; a take's overlay grew
  by 1.7 GB for a full build. A cold store costs +7 %, a warm build +5 %.
- **A golden image that also holds `master`'s build tree is worth more than any hardware.** From such an
  image, a build with tests after editing one module took 45 s (in `salmon-apps`) and 55 s (in
  `salmon-ops-recipes`), against about 14 minutes from an empty tree; touching every file rebuilt nothing
  **[measured]**. An edit deep in `salmon-ops` that changes an interface rebuilds what depends on it and
  will cost more **[inferred]**. The same trick, a copied build tree, may work for worktrees at home: not
  tried.
- **Test layers in the guest.** `salmon-apps`' 694 tests pass. Of `salmon-ops-recipes`, Layers 0 and 2 ran
  for 25 minutes until stopped here, with the slowest cluster specs left; the one failure was a missing
  package (`catatonit`, which podman only recommends). Layer 3: `QemuSmokeSpec` booted its own guest inside
  the guest in 57 s, within the 40 to 70 s noted for the laptop. The larger Layer 3 specs were not run
  **[measured]**.
- **The overlay answers the cache question.** Every take starts from the full store and none can write to
  another's, because the backing file is never written. New dependencies are built into the overlay and lost
  with it; the golden image is rebuilt from `master` on a timer or when `*.cabal` changes, by a job that
  runs no take's code. The alternative, one shared writable store, is safe against accidents (cabal names
  each package by a hash of its inputs) but not against a take that writes into another package's directory
  **[inferred]**.
- **The network needs a decision.** qemu's user-mode network needs no change to the host, but it hands the
  guest the host's loopback at `10.0.2.2`: a service listening on the host's `127.0.0.1` answered the guest
  **[measured]**. With `passt --no-map-gw` in its place, `10.0.2.2` answered nothing, but the host's
  *public* address still did, ssh included **[measured]**. qemu's user network also left about 180 outbound
  UDP sockets open on all addresses while the guest retried its name lookups **[measured]**. An
  implementer's guest must not have that: put the guests in their own network namespace or bridge, with
  rules allowing the internet and refusing the host, the other guests and private ranges.
  `Nodes/NetNamespace.hs` and `SreBox.PinnedEgress` exist for this shape **[read]**.
- **Life cycle.** One transient systemd scope per guest (a scope, not a service: 4.3) with `RuntimeMaxSec`.
  A guest killed outright left no process, only its overlay file **[measured]**. On start, a sweep deletes
  overlays with no unit.

### 3.3 A container per take

- A warm build in rootless podman, with the network off, took 10 min 35 s, 8 % more than on the host
  **[measured]**.
- The same cache trick works: the store is mounted with podman's `:O` (an overlay discarded at exit).
- The kernel is shared with a public service, and takes that need systemd, podman or qemu (Layers 2 and 3)
  need a guest anyway. With 17 s and 5 % for a guest, a second mechanism for the remaining takes earns
  little here. It matters on machines without KVM, which is most small hourly ones.

### 3.4 Robots on the server

- What it buys: work goes on with the laptop closed, and the laptop stops being the bottleneck for the agents
  themselves. What the agents cost in memory was not measured.
- What it costs: three kinds of credential on an internet-facing machine.

| Credential | Without it, or limited |
|---|---|
| projectz key | A child key per take with an expiry and only `read`, `claim`, `mutate`, as today. The root key stays home: the relay stays home too, or mints from home |
| GitHub | None on the server: the home side fetches the branch over ssh and pushes. Else a token for one repository, contents and pull requests only, short-lived |
| Model provider's login | The hard one: a login is worth the whole account. Use a separate API key with a spending limit, never the personal login; better, a proxy at home or on another machine that adds the key, so the guest never holds it |

- If it is done, it is done **inside** the guest of option 2, with the three limits above, and implementers
  first. The relay holds the key that mints the others and should be the last to move, if ever.

## 4. How many at once, and what happens at the limit

**The numbers say four.** One plain warm build keeps 1.4 threads busy, because most of its time is one
module compiling after another. So plain builds share the machine well: two at once cost each 4 % more time,
four cost 21 %, and four together took 12 GB of memory **[measured]**. Parallel modules change the picture:
a build alone takes half the time, but four such builds fill all eight threads and none gains: four guests
of 4 virtual CPUs and 12 GB each took 13 min 9 s to 13 min 34 s with `--semaphore -j4` **[measured]**, what
one build takes on the laptop today. That is the full-house price, for four full builds started in the same
second. With a golden image that holds the build tree, most builds are far smaller, so the usual case is
much better than that **[inferred]**. Beyond four, everybody gets slower than at home, which defeats the
purpose; four guests of that size also leave half of the memory free. Past the limit nothing breaks until
memory runs out, which is why guests get a fixed amount.

### 4.1 A bucket for occupancy

The owner asked for buckette to be considered. It fits, with two reservations.

- **Occupancy is a reservation, not a consumption.** A bucket dimension in `locking` mode with a maximum of N
  and no replenishment, held and released but never committed, is a counter of slots: the balance never
  moves, only what is held. A budget (machine-hours, euros) is the other use: consumed at commit, refilled on a
  schedule. buckette models both; they should be two dimensions or two buckets, never one **[read]**.
- **Count slots, of one size.** Cores and memory as separate dimensions allow finer packing, but the
  measurements show one class of guest is enough here. A second dimension can be added later without
  changing callers' shape.
- **The client exists.** `buckette-cli pace --settle release --wait S --amounts slots=1 -- CMD` reserves with an
  expiry, refreshes every third of it, runs the command, releases, and passes its exit code on. A holder
  that dies stops refreshing and the slot returns at expiry (300 s by default) **[read]**. The same shape is in
  `Test.HeavyLease` (one `slots` unit around the qemu tier) **[read]**.
- **`salmon-buckette-gate` is not the piece to reuse.** It answers a training run's money question: it commits
  what was spent. It has not been run against a live bucket either **[read]**.
- **projectz's robot caps are a third thing**: takes and seconds per period for one robot. They
  limit a rate; ten robots inside their caps can still arrive together **[read]**.

**Who asks, when.** The wrapper asks, not the robot, once before it starts a guest, and holds until the
guest is gone. One slot per guest covers its builds, so no second question is asked per build.

**When refused.** `pace` waits up to `--wait` seconds, then exits 75 having run nothing **[read]**. Wait up
to about ten minutes, which is one build; past that, a light command runs on the laptop and a heavy one
(Layer 3) is handed back with a note. Never "run it on the server anyway".

**When buckette cannot be reached** (tried here against a local stand-in, no real bucket):

| Case | What `pace` does |
|---|---|
| Unreachable, or answers 503, at the start | exits 2 at once; the command does **not** run **[measured]** |
| Goes away while the command runs | warns at each refresh, keeps the command running past the lapse **[measured]** |
| Still away at the end, the command having succeeded | exits **2**, not 0 **[measured]** |

So by itself it fails closed, which would stop all work for as long as buckette is down, and exit 2 can mean
"nothing ran", "ran and succeeded" or the command's own 2. The wrapper must record whether and how the command
ended by itself. On "nothing ran" it goes on **without** the bucket, on the machine's own limit alone (4.2).
That is safe exactly because that limit does not depend on the bucket.

### 4.2 The limit on the machine itself

A bucket restrains those who ask. The machine must hold without it:

- **A fixed set of slot names.** Guests are `slot-1` to `slot-N`, one unit and one lock file each; there is no
  name for guest N+1. A start takes the first free lock or reports "full".
- **One systemd slice for all guests** with `MemoryMax`, a low `CPUWeight` and a low `IOWeight`, so public
  services keep their share whatever the guests do. salmon's `Systemd.Service` has no such
  settings yet **[read]**.
- **Disk.** Overlays under one directory with a quota or a separate filesystem, and a refusal to start under
  a floor of free space.

This raises a fair question: with one machine, the local locks already answer "is there room", and they are
reachable exactly when the machine is. What the bucket adds is a queue with an estimated wait, one view for
several laptops and robots, and the same question asked across several machines. The lease and the lock
disagree harmlessly: a lapsed lease with a guest still alive means the next caller gets a slot from the
bucket and "full" from the machine, and waits.

### 4.3 The host's own updates stop guests

Found by losing two runs. The server applies security updates each morning, and `needrestart` then restarts
every service that uses a replaced library. A guest started as a transient *service* is one: both guests
were stopped mid-build and started again, twice, in one update that lasted 37 minutes on these disks
**[measured]**. The next guests were started as transient *scopes*, which `needrestart` does not handle, and
survived the update's last minutes **[measured, once]**. The same mechanism restarted the public service
when packages were installed for this study, for about a second; the variable meant to prevent it was
dropped, because this Ubuntu's `sudo` ignores `-E` **[measured]**. So guests must be scopes, or be named in
`needrestart`'s exceptions, and installing packages on this host is never free of side effects.

## 5. What salmon already has, and what is missing

| Need | Today | Missing |
|---|---|---|
| Run a guest | `Nodes/Qemu.hs`: a guest as a systemd unit, graceful shutdown **[read]** | It boots a directory tree over 9p on a tap device. A golden image needs a disk image with an overlay, and either user-mode networking or a bridge with rules |
| Build a guest's system | `Debian/Debootstrap.hs`, `Debian/RootlessTree.hs` **[read]** | A disk image; or start from the distribution's cloud image, as here, with cloud-init |
| Prepare a host for the test layers | `salmon-dev-host`: its `run up` as root completed in a fresh guest in 3 min 50 s **[measured]** | `kvm` group membership; `catatonit`; GHC and cabal |
| Containers with an overlay store | `Nodes/Podman.hs`, quadlets **[read]** | Little |
| Keep services running | systemd nodes, `run serve`, `Supervision` **[read]** | Resource limits on units and slices |
| Isolated network | `Nodes/NetNamespace.hs`, `Nodes/Netfilter.hs` **[read]** | A recipe for "internet yes, host and neighbours no" |
| Occupancy | `Test.HeavyLease`, `buckette-cli pace` **[read]** | The bucket itself, and the wrapper |
| Take life cycle | `Systemd/Job.hs`, timers **[read]** | Start, stop, sweep and golden-image refresh |

For agent *sessions* the owner has already settled on rootless podman as enough isolation. This study does not
reopen that: here the guest is wanted because the takes need root, systemd and qemu for their
tests, and because the host is on the internet with a public service on it.

**Smaller hourly machines later.** The wrapper and the slot question carry over unchanged: the target
becomes a machine that is created and deleted, and the budget becomes the second, consumed dimension. The
golden image carries over as a provider snapshot. Guests inside such machines generally do not: many small
instances offer no nested KVM, so there one machine is one slot **[inferred]**.

**Other repositories.** The wrapper, slots, guests and network rules know nothing of salmon; only the golden
image does. One image per toolchain, shared slots. Start with salmon, and keep the image name a parameter.

## 6. Recommendation

**Keep the robots at home; send heavy builds and tests to throwaway guests on the server.** Options 1 and 2
together: 1 is the interface, 2 the target.

**First step, a few days, useful alone:**

0. Today, without the server: build with `--semaphore` (or `semaphore: True` in `cabal.project`).
1. A build account on the server without sudo, and a wrapper on the laptop: `rbuild -- cabal build all` syncs
   the worktree, runs the command there as a detached unit with a time limit, streams its output and exits
   with its code.
2. The target is a guest from a golden image (toolchain, store and `master`'s build tree), one per take,
   from a **fixed set of four slots** with locks on the server, in a slice with memory and CPU limits, on a
   network that cannot reach the host.
3. No bucket yet: the locks alone keep the machine safe, and the wrapper falls back to the laptop when it is
   told "full".

If the guest's network rules or the image take longer than hoped, the same wrapper pointed at the
build account, without a guest, is already usable for builds of the owner's own robots, with the
weaker isolation of 3.1.

**It leads to**, in this order, each only if the one before proves useful:

- the bucket in front of the slots, when more than one laptop or repository competes for them;
- the same wrapper on hourly machines, with a budget dimension;
- implementers running inside the guests (option 4), once the three credentials have the limits of 3.4.

Not recommended: containers as a separate mechanism on this machine; the relay on the server; a cabal store
that takes can write to.

## 7. What was not measured

As of the study; what the guests of feature `f43033cd` have measured since is in `resources/remote-build.md`.

- Anything with the shipped `buckette` service; `pace` was tried against a local stand-in only.
- The full test suite to its end, and any Layer 3 spec beyond the smoke test, in a guest or on the server.
- Tests of several takes at once. Only builds were run together.
- A cold store on the laptop. The laptop's two runs were made once each, on a machine in use.
- Two guests at once, to the end: the run was cut short in its last package.
- podman, systemd or qemu tests inside a container; the memory an agent itself needs; any robot on the server.
- A guest network that refuses the host's public address, neighbours and private ranges.
- The server after its disks finish synchronising. Guests here used qemu's `cache=unsafe`, which is right for
  throwaway guests and wrong for anything kept.
- Hourly machines, and any other repository's build.

## 8. Decisions for the owner

1. **`--semaphore` by default** in `cabal.project`, for everybody: yes (recommended), or only in the robots'
   commands?
2. **First step**: guests from the start (recommended), or plain ssh builds under an unprivileged account first?
3. **Slots**: four (recommended), or fewer to leave more for public services?
4. **Guest network rules**: may the first step add firewall rules that touch only the guests' bridge,
   leaving the host's own policy to its separate question (recommended), or should that be settled first?
5. **Bucket**: after the first step (recommended), from the start, or never on a single machine? And in which
   tenant?
6. **When the bucket cannot be reached**: go on with the machine's own limit (recommended), or stop?
7. **Robots on the server**: not now (recommended), or prepare it? If so: a separate, capped model-provider key,
   or a proxy that keeps the key elsewhere?
8. **Sharing the machine with public services**: accept guests beside a public service (recommended, with
   the reserved share), or keep the build machine for builds only and move the public services?
9. **Other repositories**: salmon first (recommended), or a second toolchain image at once?
