# What a thousand services cost on one machine

`salmon-sites` with 10, 100, 300 and 1000 fake services behind one nginx: how long an apply
takes, what each service holds in memory, what breaks first, and a sizing for 3000. Measured on
2026-12-26 with the scripts of `experiments/service-scale/`; nothing in salmon was changed.
**Since 2026-12-27 a pass reloads systemd once and watches its containers together**: 100 hosted services are applied
in 52 s and not 441, 300 in under 3 minutes and not 26. See "One reload a pass" below; the rest of this page is the
study as it was made, before that.

**In short.** Names led to somebody else's machine cost nearly nothing: 3000 apply in 3 s and hold
0.05 MB each. Small containers run well up to about 300 on the settings a distribution ships;
at 1000 one request in six fails until two kernel settings are raised, and 1023 is the most one
bridge can hold. Long before memory matters, *applying* them does: salmon has systemd read all its
units again for every container it starts, and waits three seconds more for each.

## How far to trust the figures

**They come from a virtual machine**, not from a machine with real services: `salmon-sites` owns
`nginx.service`, ports 80 and 443 and a timer, so fake services cannot run beside live ones. The VM
had 4 threads and 28 GB (Ubuntu 26.04, Linux 7.0, podman 5.7.0, nginx 1.28.3, all as shipped) on a
server with 8 threads, spinning disks and other work. A hosted service is busybox's web server with
one small page: the least a container can be. The callers ran inside the VM too.

What it says of memory was compared with the live services of that server, read and not touched:
systemd's account of each unit (`memory.current`, which includes podman's `conmon`).

| | in the VM | live, same software versions |
|---|---|---|
| a container | 0.98 MB at 100 services, 0.94 at 300 and 1000 | 4.4 MB (a one-page Go server), 8.4 MB (nginx, 9 processes) |
| a sign-in program | 3.8 MB | 5.8, 7.9 and 8.4 MB |
| nginx, few services | about 6 MB (4 workers) | 14.7 MB (8 workers) |

So the VM gives the floor, and a real small service holds **five to nine times** as much. Times were
not compared: no apply was made on the live machine.

*Measured* below means measured there; *estimated* figures are worked out from them, and say how.
Where three runs were made, the table has the median and (lowest to highest).

## Time to apply

Seconds. "First" starts from a machine that has the packages, the images and the certificate.
"Add one" applies the file with one more service. `run up` handles one node at a time;
"16 at once" is `run serve --once --max-concurrency 16`.

| | first | no change | add one |
|---|---|---|---|
| proxied, 10 | 3.5 (3.2 to 6.1) | 0.4 | 2.2 (2.1 to 4.3) |
| proxied, 100 | 3.6 (3.1 to 6.1) | 0.5 | 2.3 (2.2 to 4.4) |
| proxied, 300 | 3.4 (3.3 to 5.2) | 0.5 | 2.8 (2.5 to 4.2) |
| proxied, 1000 | 3.6 (3.3 to 5.9) | 0.6 | 3.0 (2.5 to 4.6) |
| proxied, 3000 | 3.2 (3.1 to 6.1) | 0.3 | 2.9 (2.8 to 5.2) |
| hosted, 10 | 44 (43 to 47) | 2.4 (2.2 to 2.5) | 8.7 (8.7 to 12) |
| hosted, 10, 16 at once | 12 (11 to 14) | 0.4 (0.4 to 0.5) | 6.5 (6.3 to 8.0) |
| hosted, 100 | 446 (443 to 446) | 20 (20 to 21) | 31 (30 to 35) |
| hosted, 100, 16 at once | 131 (127 to 133) | 3.7 (3.5 to 4.0) | 11 (10 to 13) |
| hosted, 300 | 1579 (one run) | 61 (59 to 61) | 82 (79 to 89) |
| hosted, 300, 16 at once | 651 (one run) | 13 (13 to 13) | 31 (31 to 34) |
| hosted, 300, no cap | **failed** after 177: 155 of 300 up | | |
| hosted, 1000 | not run (estimated: 3 hours) | 243 (241 to 252) | 331 (323 to 469) |
| hosted, 1000, 16 at once | **stopped** at 1800: 466 of 1000 up | | |
| a sign-in each, 10 | 14 (14 to 20) | 2.5 (2.5 to 2.6) | 6.0 (5.6 to 9.5) |
| a sign-in each, 100, 16 at once | 95 (one run) | 4.9 (4.7 to 6.0) | 11 (10 to 11) |
| one shared sign-in, 10 | 5.0 (4.4 to 9.9) | 1.1 (0.6 to 1.2) | 2.7 (2.6 to 4.4) |
| one shared sign-in, 100 | 4.4 (4.0 to 8.1) | 1.1 (0.6 to 1.1) | 2.9 (2.5 to 5.0) |
| one shared sign-in, 1000 | 4.5 (4.4 to 8.6) | 1.1 (0.7 to 1.1) | 2.8 (2.6 to 6.5) |
| 1000 machines of a tunnel, one service each | 12 (10 to 15) | 8.0 (4.2 to 8.0) | 8.8 (8.7 to 11) |

The proxied rows do not grow because nginx's configuration is one file, whatever is in it.

**Where a hosted service's time goes.**

- `run up` starts a container, waits for its port, then waits **3 seconds** more to see that it
  stays up: at 10 services, 3 of the 4.4 seconds each takes.
- Each start is preceded by `systemctl daemon-reload` (it was then; see "One reload a pass"), which reads *every* unit of the machine and
  runs podman's generator over every container file again. One takes 0.4 s with no container,
  1.3 s with 100, 2.9 to 5.4 s with 300 and **15 to 17 s with 1000**. systemd does one at a time,
  so more nodes at once do not help: that is why 300 take 651 s with 16 at once and not 100.
- With no change, salmon still asks podman and systemd about each container: about 0.24 s each.
- Adding one service costs *five* reloads: one for the container, four around nginx's unit. With
  1000 services that is 75 of the 331 s.

**What one reload for all would give** (measured, with `measure.py --bulk`: salmon writes the files,
then systemd reads them once and starts the units 16 at a time, without the 3 seconds):

| hosted | write the files | reload | start | total | with salmon, 16 at once |
|---|---|---|---|---|---|
| 100 | 10.6 | 1.1 | 11.4 | **23 s** | 131 s |
| 300 | 31 | 1.7 | 48 | **81 s** | 651 s |
| 1000 | 100 | 1.6 | 363 | **465 s** | over 1800 s, 466 up |

**A way to add one container today:** `config sites --file F --only NAME`, then `run up`: 20 s with
1000 services (19.9 to 20.5) instead of 331, 7 s with 300 instead of 82. It starts the container
alone; its name is led to it by the next full apply.

### One reload a pass

The first two changes of "What would help", made on 2026-12-27 and measured with the same scripts, in a VM
made the same way, the old and the new version one after the other in it. Seconds; the first apply was run once, the others
three times (median).

| | first, before | first, after | no change, before | after | add one, before | after |
|---|---|---|---|---|---|---|
| hosted, 100 | 441 | **52** | 20 | 17 | 31 | 23 |
| hosted, 100, 16 at once | 128 | **21** | 3.4 | 3.5 | 11 | 8.3 |
| hosted, 300 | 1580 | **159** | 63 | 60 | 80 | 68 |
| hosted, 300, 16 at once | 614 | **65** | 12 | 13 | 28 | 17 |

- systemd's reloads, counted in its journal over a whole step (a first apply, three with no change, three that add one,
  three with `--only`): 128 before and 11 after with 100 services, 328 and 11 with 300. Four of those are the script's own.
- With 16 at once it is now faster than the target measured with `--bulk` (23 and 81 s), probably because the files are
  written 16 at a time too.
- With no change nothing is gained: salmon still asks about each container (0.2 s each).
- `--only NAME` takes what it did, 5 s with 100 and 7 to 8 with 300: one container, one reload, the 3 seconds.
- **`run down` is as slow as it was**: 151 s for 100. It removes a file, reloads, and goes on to the next.
- Also tried there, with 20 services: the new version over what the old one had applied restarted nothing and reloaded nothing;
  ten changed at once took one reload, and those ten alone were restarted; a `run up` killed just after the files were written,
  and then a `daemon-reload` by somebody else, left 20 services with their old definition, and the next `run up` restarted
  all 20; of six added, one whose program exits failed under its own name and the five others came up.

Not measured again: 1000 services.

Taking all services away has the same cost per container: `run down` took 13 s for 10 hosted
services and 141 to 143 s for 100. Larger steps were cleared without salmon.

## What they hold

At rest, after the page cache was dropped. "Each" is the machine's use minus its use before.

| | whole machine | each | processes each | open files each |
|---|---|---|---|---|
| proxied, 1000 | nginx's processes: 93 MB | 0.05 MB | 0 | 0 |
| proxied, 3000 | nginx's processes: 191 MB | 0.05 MB | 0 | 0 |
| hosted, 100 | 791 MB | 1.2 to 1.3 MB | 2 | 44 |
| hosted, 300 | 1083 to 1269 MB | 1.5 to 2.1 MB | 2 | 43 |
| hosted, 1000 | 2682 MB | **2.1 MB** | 2 | 43 |
| a sign-in each, 100 | 1131 MB | 5.5 MB | 2 | 42 |
| one shared sign-in, 1000 | sign-in program: 18 MB; nginx's: 121 MB | 0.1 MB | 0 | 0 |

(The figures for nginx include 17 to 37 MB of the nginx that stands in for everybody's machines.)
Of a hosted service's 2.1 MB at 1000, 0.9 are in its own unit; the rest is outside it. The
kernel's own objects (slab), some of them in the units, grew from 0.5 MB each at 100 to 1.6 at 1000;
which ones make it grow was not traced. A machine of
a tunnel costs one kernel thread each.

salmon itself peaks at 138 to 142 MB in `run up` up to 300 services, 159 MB at 1000, and up to
195 MB with 16 nodes at once.

**Turning the machine off costs more than running it.** systemd stops all containers at once and
each stop is a podman process: with 1006 containers the VM's memory rose by 13 GB and the shutdown
took 5 minutes. Starting the machine with 1000 containers was not measured.

## How fast they answer

600 requests over all names, 300 at once, each with a TLS connection of its own; three runs.
"Alone" is one request after another.

| | alone | median | 95 of 100 within | per second | failed |
|---|---|---|---|---|---|
| proxied, 10 | 17 ms | 261 ms | 441 ms | 961 | 0 |
| proxied, 1000 | 17 | 234 | 448 | 835 | 0 |
| proxied, 3000 | 17 | 278 | 440 | 825 | 0 |
| hosted, 10 | 10 to 18 | 337 | 613 | 719 | 0 |
| hosted, 100 | 10 to 18 | 289 | 558 | 726 | 0 |
| hosted, 300 | 12 to 21 | 244 to 307 | 556 to 589 | 771 to 808 | 0 |
| **hosted, 1000** | 24 | 519 | **39 s** | 15 | **82 to 99 of 600** |
| hosted, 1000, two settings raised | | 525 | 1.3 s | 389 | 0 |
| a sign-in each, 100 | 17 | 294 | 571 | 686 | 0 |
| one shared sign-in, 1000 | 19 | 331 | 774 | 625 | 0 |

For the sign-in rows the answer is the redirection to the provider; nobody signed in. nginx takes
0.15 s to reload with 10 services, 0.8 s with 1000 and 1.8 s with 3000. **salmon restarts nginx
rather than reloading it whenever a service is added**, which cuts the open connections of all.

## What broke, in order

1. **About 110 containers: `fs.inotify.max_user_instances` (128 for root).** Each `conmon` takes
   one. Nothing fails visibly and the containers run, but nothing else run by root can watch a file:
   `systemctl --user` for root no longer starts, `journalctl -f` and `tail -f` complain. Raise it
   on a machine with more than 100 containers.
2. **300 containers with nothing holding salmon back** (`run serve --once` without
   `--max-concurrency`): it asks systemd for a reload for all of them at the same moment, and
   systemd drops the callers: 137 failed with `Reload daemon failed: Transport endpoint is not
   connected`, and 155 containers of 300 were up at the end. salmon's own threads were no trouble
   (250 MB). With 16 at once no reload failed. Give `serve` a cap on such a machine.
3. **Between 300 and 1000 containers: answers.** Two limits of the kernel at once, both counted
   while it happened: the table of neighbours (`net.ipv4.neigh.default.gc_thresh3`, 1024 for the
   whole machine, the containers' own entries included) was full about 800 times per run, and one
   question "who has this address" goes to all 1000 containers, more than a processor's queue of
   packets takes (`net.core.netdev_max_backlog`, 1000): 210 000 to 480 000 dropped per run. nginx
   gets "no route to host" and answers 502. In the VM, 600 requests, three runs each:

   | | failed | slowest | per second |
   |---|---|---|---|
   | as shipped | 69 to 75 | 39 to 60 s | 10 to 15 |
   | `netdev_max_backlog` 100000 | 6 to 8 | 37 to 60 s | 10 to 16 |
   | `gc_thresh3` 16384, `gc_thresh2` 8192 | 2 | 3.4 to 3.7 s | 162 to 176 |
   | both | **0** | 1.0 to 1.5 s | 386 to 439 |
   | as shipped again | 76 to 151 | 39 to 60 s | 10 to 15 |

4. **1023 containers: the bridge.** Linux gives a bridge 1023 ports. Of 1100 containers, 1023 ran
   and 77 failed with `netavark: create veth pair: Netlink error: Exchange full`, started again by
   systemd without end. No setting raises it: more containers need more networks, which
   `salmon-sites` cannot declare today.
5. **Two thousand answers in progress: nginx.** Its default of 1024 connections for a worker, two
   for each visitor, held 2020 visitors whose answer was slow with 4 workers; the next ones waited
   and gave up. With 8 workers, about twice that (estimated).
6. **254 machines: a tunnel's /24.** Refused when declared, with a clear message. A /16 took 1000.

## salmon's own part, without a machine

The same declarations with every action replaced by one that does nothing, on a laptop, three runs
(`graph-cost.sh`). Seconds, and the peak memory.

| | nodes | build and fold | walk, one by one | walk, all at once | tend |
|---|---|---|---|---|---|
| proxied, 1000 and 3000 | 36 | 0.01 and 0.04 | 0 | 0 | 0 |
| hosted, 1000 | 3 039 | 0.18, 23 MB | 0.02 | 0.12 to 0.14 | 0.2 to 0.3 |
| hosted, 3000 | 9 039 | 0.6 to 0.7, 71 MB | 0.1 | **0.75, 26 and 27** | 0.9 to 1.1, 121 MB |
| a sign-in each, 1000 | 9 040 | 2.4 to 2.7, 67 MB | 0.1 | 0.4 to 0.5 | 0.6 to 0.8, 115 MB |
| a sign-in each, 3000 | 27 040 | **13 to 16**, 164 MB | 0.3 to 0.4 | 2.1, 2.2 and **65** | 1.8 to 2.9, 269 MB |

Two things are not in proportion. Folding a sign-in each is quadratic: `keepingState` in
`SreBox.PublicSites` looks every node up in a list with one entry per sign-in (read in the code;
a set was not tried). And the concurrent walk over a wide graph is sometimes thirty times slower
for the same graph, which `graph-profiles.md` has as the unfixed part of its finding 3. Neither
matters beside what the containers themselves take.

## Sizing for 3000 services

| | proxied | hosted | a sign-in each | one shared sign-in |
|---|---|---|---|---|
| memory | 0.15 GB (measured) | 6 to 8 GB for the smallest container, 17 to 29 GB for small real ones | 16 to 30 GB | 0.35 GB |
| processes | 5 | 6 000 | 6 000 | 7 |
| first apply, `run up` | 3 s (measured) | about a day | about a day | 5 s |
| first apply, one reload for all | | about 45 minutes | | |
| no change | 0.3 s (measured) | 12 minutes | 12 minutes | 1 to 2 s |
| add one | 3 s (measured) | 16 minutes | 16 minutes | 3 to 4 s |
| needs | more connections for nginx if many answers are slow | at least 3 bridges, the kernel settings above | inotify; no bridge, the programs run in the host's network | |

Estimated, except where it says measured:

- *Memory, hosted*: 2.1 MB each as at 1000, or 2.7 if the kernel's share goes on growing; for real
  ones, the 4.4 to 8.4 MB of the live services plus the 1.2 MB that is outside their units. Leave
  room for the stop: 13 GB at 1000 would be about 40 GB at 3000 if all stop at once.
- *Memory, a sign-in each*: 5.5 MB as measured at 100; for the largest live one, its 8.4 plus
  the 1.7 that is outside its unit.
- *First apply, hosted*: 4 s each, plus a reload each that grows as measured (3.5 s at 300, 15 at
  1000, about 60 at 3000). The same sum gives 27 minutes for 300, where 26 were
  measured. *A sign-in each* takes 1.4 s and the same reloads, taken to grow alike (not measured
  past 100).
- *One reload for all*: 0.1 s to write each file; the starts took 48 s for 300 and 363 s for 1000,
  and are taken to go on growing that way.
- *No change*: 0.24 s each. *Add one*: that, plus five reloads.

**On one machine, then:** 3000 proxied services or 3000 behind one sign-in are fine as salmon is
today. For hosted ones, 100 are comfortable, 300 bearable (26 minutes for a first
apply, 11 with 16 at once), 1000 work with the settings raised but each change takes 5 minutes and
a first apply hours, and 3000 need the first two changes below
and three networks. A sign-in each is the costly way to protect many services; one shared does
the same for 18 MB.

## What would help, in order

1. One `daemon-reload` for a pass rather than one per container, going up and down. *Done going up; `run down` still
   does one per container.*
2. The 3 second hold for all containers together (*done*), or `--max-concurrency` for `run up`: today only
   `run serve --once` starts more than one at a time.
3. A sysctl node with the three kernel settings, for a machine that declares more than 100
   containers (`Nodes/Sysctl.hs` exists), and more than one network past 1000.
4. nginx reloaded, not restarted, when only its sites changed; `worker_connections` as a setting.
5. An apply that goes on when the certificate authority does not answer: `acme-account` has no
   check, so today *every* `run up` asks it, and fails if it is away.
6. `keepingState` with a set.

## Running it again

On a server with KVM, a user with `sudo` and `qemu-system-x86`, `qemu-utils` installed. Everything
is in one folder and one systemd slice (32 GB, 4 threads); nothing listens but one port on the
loopback, and `remove` leaves nothing. `salmon-sites` is in `salmon-ops-recipes-experimental`.

```sh
cd experiments/service-scale
./vm.sh boot                                            # the disk, checked against Ubuntu's signature
./vm.sh put declare.py measure.py prepare.sh salmon-sites
./vm.sh ssh 'install salmon-sites /usr/local/bin/ && bash prepare.sh'
./vm.sh reboot                                          # from here on without a network
./vm.sh ssh python3 measure.py proxied 1000 --held
./vm.sh ssh python3 measure.py hosted 100 --concurrency 16
./vm.sh ssh python3 measure.py hosted 1000 --bulk --keep
./vm.sh ssh python3 measure.py load 1000                # the kernel settings, one by one
./vm.sh remove
```

`measure.py` writes a line of JSON per measure. Restart the VM after a large step: `run down` and
a plain stop of hundreds of containers take minutes. The part without a machine is
`experiments/service-scale/graph-cost.sh OUTDIR`, from the repository's root.

**Not covered:** services with traffic of their own, images that differ, disks under load, a real
sign-in, a machine that starts with 1000 containers, a hosted apply under `serve`'s continuous
tending, IPv6.
