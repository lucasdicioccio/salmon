# A minimal machine image for one stateless job

Card `37754bf1`. The guide is `resources/minimal-image.md`; the code is `SreBox.MinimalImage`, the
binary `salmon-minimal-image`, and the guest's programs are `rs/salmon-init` and `rs/salmon-minimal`.

## What it is

A disk that boots by itself on a virtual machine with UEFI and holds five things: a kernel,
`salmon-init` as PID 1, a supervisor, one job's files, and two small configuration files. There is no
distribution, no libc, no shell, no package manager, no ssh and no login. It is for the stateless
part of a job: what the job writes is gone after a reboot, and the machine is changed by replacing it.

    /sbin/salmon-init                  PID 1: mounts, reaps, starts the supervisor again
    /sbin/salmon-minimal-supervisor    limits, secrets, packet rules, the job, its lines, the status
    /etc/salmon-init.conf              no process on the console; the supervisor
    /etc/salmon-minimal.json           the declaration, as the supervisor reads it
    /job/...                           the job
    /dev /proc /run /secrets /sys /tmp empty: places to mount on
    (boot partition) EFI/BOOT/BOOTX64.EFI   the kernel, with its command line inside

## Choices

**The supervisor is a small Rust program, not the Haskell role supervisor.** It runs as root beside
the job, so it should be little: about half a megabyte with libc as its only dependency, against some
55 MB for the static Haskell one. The salmon graph runs where the image is built. What is lost: the
job is not a node, and nothing in the guest follows a registry. A new job is a new image.

**The root cannot be written.** It is squashfs, a format without writing; the disk is attached
read-only as well. PID 1 mounts `/run` and `/dev` in memory; the supervisor puts a size and `noexec`
on them, then reads the mount table and starts nothing if a mount is not as it must be.

**The console has no process.** `salmon-init` ran one always. `[slot.console] command = none` in its
configuration (or `salmon_init.console=off`) switches it off; the default is what it was. PID 1 and
the supervisor write to the console, and nobody reads from it.

**Secrets come on a second small read-only disk**, with the machine's address, made for one machine
by `machineDisk`. The supervisor copies them to files of the job's user in memory, and remounts that
read-only. The job never sees the disk. The disk can add no right: ports, addresses and limits are in
the image. Channels weighed:

| channel | why (not) |
|---|---|
| the image, the kernel command line | excluded by the card: copied and shown everywhere |
| firmware variables (`fw_cfg`, SMBIOS) | one hypervisor's; needs a kernel interface more |
| a metadata service on the network | the job can ask it too; it needs a hole in the rules, and whoever answers first is believed |
| virtio-serial, vsock | a process on the host must be there at every boot; one more way out of the guest |
| **a second disk** | works on any hypervisor, needs no driver more, nothing to answer at boot. It must be kept as a secret on the host, and changing a secret takes a new disk and a restart |

**The job gives up its rights before it is the job.** The child enters its cgroup (memory with its
scratch space, processes, CPU), a process and a mount namespace; gets its own `/tmp`, `/proc`, and
five device files; hides `/sys` and `/run`; drops every capability from every set, the bounding one
included, with securebits locked; changes user; sets `no_new_privs` and a system call filter; and only
then calls `execve`. If any step fails there is no job. It is PID 1 of its namespace: when it ends, all
it started ends.

**Rules before the network, network before the job.** PID 1 brings no card up. The supervisor loads
the whole rule set in one nftables transaction over netlink (both chains drop by default), then gives
the card its address, then starts the job. The job's packets are told by its user; only root may talk
to the status sink. IPv4 only: the kernel has no IPv6 and no raw packets.

**The kernel is configured from nothing** (`tinyconfig` and the list `kernelOptions`), without
modules. Its command line is built in and it takes no other. The build checks each option of the list
against the finished configuration, as `olddefconfig` drops silently what does not fit.

**The build is repeatable.** The kernel tarball, the Rust image and the tools' base image are named by
digest, Debian's packages by a snapshot's date, crates by the lock file; time stamps, identifiers,
users and paths are fixed.

**The list of files is read back from the finished disk**, not taken from what was put in: `manifest.json`
has each file's path, mode, owner, size, SHA-256 and origin, and there is no image if the disk differs
from the declaration.

## What shows each property

`Test.MinimalImageVmSpec` boots images. Each protection has a check that lists what is wrong; the list
must be empty for an image as it is served, and must not be empty for a machine whose supervisor was
told to leave that one protection out. That supervisor is built with the feature `weaken` and is only
in the test's image; the serving one refuses such a machine disk.

| property | shown by | what is left out to see it fail |
|---|---|---|
| no shell, login, getty | the job lists every file it sees, compared with the manifest; typing on the console | a disk with one file more is refused (`compareEntries`, by QuickCheck) |
| read-only root; memory with a limit, no programs in it | writing in each directory, running a program from `/tmp` and from a `memfd`, filling `/tmp` | `mounts`, `extra` |
| gone after a reboot | a file is there, the machine is reset, it is not | |
| no rights, no way back | `/proc/self/status`; twenty ways to more rights | `rights` |
| cannot see or signal the supervisor | `/proc` and signal 0 to 400 process ids | `processes` |
| packets in and out | declared and undeclared addresses, a second port | `rules` |
| rules before the job | the order of the console's lines | |
| secrets for the job alone, and nowhere else | mode and owner; a search of image, manifest, command line, console, status | `secrets`, `logs` |
| repeatable, and as declared | everything built twice and compared | |
| visible from outside | each failure is looked for in what the sink got and on the console | |
| the job comes back | it exits, hangs, takes too much memory, forks | `limits` |

## Threats

Someone who controls the job **can**: use its CPU, memory and scratch space up to the limits; read its
own secrets and the job's files; talk to the declared addresses, and to whoever connects to its port,
so also send its secrets there; write lines on the console, at a limited rate and marked as the job's;
make it fail, which is seen. Until the job is restarted, not only until a reboot, what they put in its
memory stays: a restart by the supervisor clears the scratch space too.

They **cannot**, short of a fault in the kernel or the supervisor: change any file of the image or keep
anything over a restart; run a program that is not in the image, except by loading code into the job's
own memory; become another user; see, signal or trace another process; read the machine disk, the
kernel's log or its memory; open another port or reach another address; hide that the job died.

What stays exposed:

- **the kernel**: the system calls the filter lets through, its IPv4 and TCP, virtio, squashfs. It is
  the largest part and the one to keep new;
- **the job** itself, and what it was allowed to talk to. A declared address is allowed whole: the rules
  do not know what is said. Anything declared as the name server can carry data out;
- **the supervisor**: root in the guest. From the job it reads lines (it cuts and cleans them) and the
  status line of one HTTP answer; from the sink the same;
- **the status** goes in plain HTTP to one address. It has no secret, but it can be read and forged on
  the way: the sink belongs on a private network;
- **the console** shows a kernel's stack trace when the job runs out of memory, with kernel addresses in it:
  whoever reads the console learns where the kernel lies. The job cannot read it;
- **the host** and its hypervisor see everything, machine disks included. Nothing here is encrypted or
  signed: whoever can write the image's file can change the machine. Compare its SHA-256 with the
  manifest before a start; secure boot is not used.

A secret in a line of the job's is replaced where it appears as it is. One that the job encodes first
is not recognised.

**Keeping the kernel up to date**: change `kernelVersion` and `kernelSha256`, build, run the tests,
start the new image beside the old, move the traffic, stop the old one. Nothing is patched in place and
nothing in the image looks for updates, so somebody has to watch the kernel's releases.

## PID 1 and a program, without the rest

`salmon-minimal-image config plain` makes a disk of the kernel, `salmon-init`, an `/etc/salmon-init.conf` and programs. It is a first step
of [an example](../resources/init-cpp-service.md) and protects nothing: the program is root, sets the network up itself, and has no limit, no packet
rule and no filter. What is left of the above: the root that cannot be written, no other program, the kernel's own options, the list of
files read back from the disk. Refused at build: a configuration that starts nothing or names a program that is not there, and files
where PID 1 mounts. The image goes to `images/NAME-plain`.

## What a real program must fulfil

- **Static, or it brings its libraries**: declare each file, the loader at the path the program names
  included. Files go below `/job`; a program whose loader is `/lib64/...` must be linked with another
  path. Linux x86-64, and no `#!` scripts.
- **Certificates**: declare `/etc/ssl/certs/ca-certificates.crt` with its origin. They are as old as the image.
- **Time zones**: `/etc/localtime` is allowed. A program that wants the whole database needs it below
  `/job` and `TZDIR` in its environment. The clock is the host's, read at boot; there is no NTP.
- **Names**: there is no resolver. Give addresses, or declare `/etc/resolv.conf` and its server in
  `outgoing` (UDP and TCP 53), knowing that names carry data out. Rules are by address: a service whose
  addresses change cannot be declared by name.
- **A health check**: a path of its own port that answers 200 within two seconds, without a secret.
- **Process 1**: it must end on `SIGTERM` (a handler: the kernel ignores the default for PID 1 of a
  namespace; after three seconds it is killed) and wait for its own children.
- **Files**: only `/tmp` can be written, it counts as memory, and nothing there can be run. Programs that
  write code to a file first do not work; compiling in memory does.
- **Secrets** are files under `/secrets`, read-only. Its port is 1024 or above.
- It is one program. Two jobs are two machines.

## A machine that salmon runs

Card `46209409`. The same kernel and `salmon-init`, with salmon itself as the supervisor: the first step to
a small general machine that runs the programs it is told to. The nodes are `Nodes/NetInterface.hs`, the
role is `SreBox.SmallMachine`, its binary `salmon-machine`; `salmon-minimal-image config image --supervisor FILE`
makes the image. Without `--supervisor` everything above stays as it was.

    /sbin/salmon-init                  PID 1
    /sbin/salmon-machine               salmon, as the role supervisor: static, Haskell
    /sbin/salmon-minimal-run           holds one program in its limits (the Rust supervisor, told to `run`)
    /etc/salmon-init.json              the boot document, two seeds: `network`; `program --file ...`
    /etc/salmon-programs/NAME.json     what it runs: the same declaration as above
    /job/...                           the program

**The machine and what it runs are two declarations.** `network` knows no program. `program` is a file with the
user, port, limits and addresses of one program; its directive carries the whole of it, so it could as well
come from outside the image. Its nodes: the declaration written to `/run`, and a service of PID 1's that
stands on it and on the network. Both seeds declare the same network nodes, which fold to one.

**The nodes talk to the kernel themselves**, over a netlink socket, and start no program. The image has neither
`ip` nor a shell, and carrying them would add two programs a taken-over job could use, and a text output to
parse. What is needed is six kinds of message, about 200 lines without C, and the same code runs on a
Debian. The price: salmon itself must be root there (or have `CAP_NET_ADMIN`), where `Nodes/Routes.hs` borrows
the right through `capsh`; and it is for little-endian machines.

**An interface is named** by its name or by its hardware address. No match, or two, is a failure that says what is
there; `up` waits for a card that is still coming, ten seconds by default.

| node | `check` reads | `up` | `down` |
|---|---|---|---|
| `link` | up, and the MTU if one is declared | sets both | nothing: they are settings, and what they were is not known any more |
| `address` | the address with its prefix is on the interface | adds it, with salmon's mark | removes it if it has the mark |
| `defaultRoute` | the default route goes through this gateway and interface | sets it, with the mark | removes it if it has the mark |
| `resolver` | the file's bytes | writes it, with a first line that says so | removes it if it has that line, and puts back what was there |

**The mark is the kernel's own**: addresses and routes have a field for who made them (`IFA_PROTO`, Linux 5.18;
`rtm_protocol`), and salmon writes 83 there. No file has to remember it, and it is gone when the address is.
An address that was there before is left without the mark, and so stays after `down`.

**One's own login.** Nothing here flushes, and nothing without the mark is ever removed. On top of that an
interface is `Careful` unless it is declared `TakeOver`:

- an interface that has an address salmon did not put there is somebody's: no address is added, its MTU is not changed;
- a default route salmon did not set is not replaced, nor one added beside it;
- an address with an SSH session on it, and the route of its interface, are not removed. Sessions are seen on port 22 and in
  `SSH_CONNECTION`: a server on another port, seen through `sudo`, is missed;
- a `resolv.conf` that is not salmon's, a link to systemd's included, is not touched.

**Static IPv4 only.** DHCP would take: the exchange over UDP from an interface without an address (a raw packet socket,
which this kernel has not, or `SO_BINDTODEVICE` and broadcast), a lease kept and renewed by a managed node, and
address, route and resolver declared from an answer that comes after the graph is built. IPv6 would take the same
messages with longer addresses, and waiting for duplicate address detection.

### What shows it

In a virtual machine (`Test.SmallMachineVmSpec`), unless another place is named:

| property | shown by |
|---|---|
| the network by the nodes, the service from outside | power-on to a right answer over the forwarded port; the console has link, address, route, rules, program in this order |
| the service comes back | it ends, is killed for its memory and hangs; salmon has it started again each time, as the counts of the status say |
| the address comes back | the machine's own program deletes it, in the image for tests, just after power-on and after 45 s of calm |
| two machines from one image | with 10.0.2.15 and 10.0.2.16 on a switch, each connects to the other |
| the program is held as before | the checks of the other image, all empty here; it cannot open a netlink socket, and can with its rights left |
| name servers | the file the program sees has those of the machine disk, and it cannot write it |
| up, twice, down; somebody's address, route and other addresses stay; login; found by hardware address; missing and late interfaces; deleted interface and address under `serve` | `Test.SmallMachineNetworkSpec`, on a Debian in a network namespace |
| what is decided from what there is; the bytes | `Test.NetInterfaceSpec`, `Test.SmallMachineSpec`: unit tests and properties |

### Threats: what changes

The program is held exactly as in the other image, by the same code: limits, user, filter, hidden processes,
packet rules, secrets. What changes is above it:

- **the supervisor is large**: a Haskell program with an HTTP client, TLS and the whole of salmon in it runs as root, for one of half
  a megabyte that did only this. The program reaches it through nothing: no file, no process, no socket (`/run` is
  hidden). It reads the machine disk and the boot document, and PID 1's answers;
- **the serve socket** `/run/salmon-machine/serve.sock` takes commands from root. The program cannot see it;
- **the rules come with the program, after the address**: for a moment the card has an address and no rules. Nothing listens
  then, but the kernel answers. A machine without a program has no rules at all;
- **the name server** may come from the machine disk. It adds no right: the program's declaration must allow the packets.

### What was missing to fetch the programs

Written before the next section, which does all of it but name resolution. For a machine that follows a signed declaration and fetches what it names:

- **following**: `salmon-machine` with `--follow` in its serve flags. The registry's address, and the keys it trusts, belong on
  the machine disk or in the image; an HTTPS registry needs the authorities' certificates in the image, and names a
  resolver that works in a static binary (`getaddrinfo` of a static glibc loads libraries that are not there);
- **a place for programs**: every place that can be written runs nothing, by the mount options and the look at them
  (`mount_problems`). A fetched program needs a place in memory or on a disk of its own that is not `noexec`, read-only for the
  program itself, and its digest compared before it is started;
- **a node that fetches** by digest, and removes what nothing names any more;
- **more than one program**: the runner has one cgroup, one rule set and one lock, and refuses a second program. Each needs a
  cgroup and rules of its own, in a table that is changed by parts, and the ports must not collide;
- **secrets per program**: the machine disk has one set, given to the one program;
- **rules before the network**: a node for the rules of the machine itself, on which the network stands;
- **a clock** that is right enough for signatures and certificates: today it is the host's, read at boot.

## A machine that runs what a declaration names

Card `70968d14`. The image holds the kernel, `salmon-init` and `salmon-machine`, and no program. Which programs run is in
a signed declaration outside the machine. The code: `SreBox.SmallMachine` (the role), `SreBox.SmallMachine.Programs` (what a
declaration says and what follows from it, pure), `.Store` (the disk that is kept), `.Keeper` (what is done), `rs/salmon-minimal`
(`salmon-minimal-run program`, which holds each program).

    signer ──signs──▶ registry (any HTTP server of files)     LABEL.json, programs/SHA256
                          ▲ GET, every 10 s                    ┌──────────────┐
    status sink ◀──POST── salmon-machine ──────────────────────│ store (disk) │
                          │ asks PID 1                         └──────────────┘
                          ├─ salmon-minimal-run: program a, its user, cgroup, port, rules, secrets
                          └─ salmon-minimal-run: program b

**Pull mode as it is.** `salmon-machine` is a role supervisor with `--follow`, `--follow-key`, `--follow-cache`, `--status-sink` and
`--follow-refuse-older`. Nothing of the scheduler, the envelope, the verification or the cache is written a second time. A document of the
registry is one label's; its seeds are one directive per program.

### The declaration

What is signed is the pull mode's document. Each program is a seed:

```json
{ "salmon": 1, "id": "web@43", "label": "web", "published": "2026-12-28T20:00:00Z",
  "seeds": [ { "directive": {
    "salmon-program": 1, "version": "1.4",
    "files": [ { "path": "/job/hello", "sha256": "<64 hex>", "size": 412345, "executable": true } ],
    "run": { "salmon-minimal": 1, "name": "hello", "job": { ... }, "outgoing": [ ... ], "status": { ... } },
    "secrets": [ "token" ], "healthy_within_ms": 10000 } } ] }
```

`run` is the declaration of the image for one job, field by field: user, port, memory, processes, processor, scratch space, health check,
addresses. The whole document is looked at before anything of it is done, and refused whole, the one before staying in force, when a field
is missing or unknown, a file is outside `/job`, two programs share a name, a user or a port, the programs are larger than the machine
allows, or their memory together is more than the machine has.

**Who signs, and who is believed.** The signature is over the document, with its label, so over the digests, so over the programs' bytes.
The public keys are on the machine disk, beside the address, the registry, the label and the sink. Neither the registry nor the network is
trusted, nor the store.

**An address, not a name.** The registry and the sink are `http://A.B.C.D[:port][/path]`. A static glibc cannot resolve names: `getaddrinfo` loads
shared libraries that are not there. A resolver of our own would be some code, one more answer from the network to believe, and packets
to a name server from the one process that is root; HTTPS would need the authorities' certificates in the image, and a clock. All of that would protect
what the signature and the digests protect already. The price: a registry that moves needs new machine disks, and who listens on the way sees
which programs run. The clock is used for nothing that decides.

**A program has no address in the declaration.** It is fetched from the registry, at `programs/SHA256`. So a program is uploaded once, never
changes under its name, and salmon talks to two addresses, which are the only ones its packets may go to.

### From the registry to a running program

1. The document's signature, label, age and content are checked (`Follow`'s verifier, then `declarationProblems`).
2. Each file is read from the store, or fetched: no longer than the declared size, into a file system in memory of this version's own, as large as
   the declared sizes, mounted `noexec`.
3. That file system is made read-only. **Then** its files are read back and hashed. Only if each is the declared one is it mounted again
   without `noexec`, still read-only. There is no moment at which a place can be written and run, and nothing changes after the look.
4. The version running until now is stopped, the new one started. Until here a failure disturbs nothing.
5. The new version is on trial: it must answer its health check within `healthy_within_ms` (without a check: still run by then). If it ends or does
   not answer, it is stopped, remembered as refused with the reason, and the one before is started again. It is tried again when the
   declaration says something else about that program (another `version` is enough). With none before it, the same version is tried again, after
   10 s and then less and less often, up to every five minutes: nothing is lost by it, and a dependency may have come back.
6. Once it is healthy, the files of the version before go.

**Four parts a program.** `program NAME` is a one-shot node: steps 1 to 3, then "this is wanted". Its check hashes the files again. `program-keeper NAME` is a
managed node, whose text never changes, so a new version does not restart it: it does steps 4 to 6 (`Programs.choose` and
`Programs.after`, pure). PID 1 holds the runner, the runner holds the program. A program that is no longer declared is stopped, and its files go.

**The runner** does for each what it does for the one job of the other images, and to that: a cgroup, a file of secrets and a set of rules by name; the
program sees its files at `/job`, and those of no other; it is refused if they lie on a mount that can be written. The rules are one table, written anew from
the declarations of the programs that run, in one transaction. Two things are new because there are several:

- the loopback is for a program's own port only, and for the runner's health check. Programs that talk to themselves over other ports must
  use a Unix socket in `/tmp`;
- a program can only listen on its own port (Landlock): it could otherwise take another's while that one is being replaced. Landlock also keeps
  abstract Unix sockets apart. The kernel of this image has it in addition; the other images' kernel is as it was.

### What is kept over a restart

Memory is the only place programs are run from. A second, optional disk, the store, keeps the signed document, the programs it names and which version of each
was good, so a machine that starts while its registry is away runs what it ran. It has no file system, as the kernel has none that can be
written: a header, two copies of an index, and the files one after the other. An index is written after the files it names, over the older copy, so that
a power cut leaves the other one. Salmon takes only a disk that begins with the store's mark. Nothing on it is believed: the document's signature is verified again,
the programs hashed again, and "this version was good" counts only with the signed document that named it.

| the machine starts | with a store | without |
|---|---|---|
| the registry answers | what it says now | the same |
| it does not | what ran last, `mode: replay` in the status; the registry is asked again and again | nothing runs until it does |

While it runs, a registry that is away changes nothing. A document older than the last applied one is refused, over a restart too when there is a store.

### Status

The pull mode's status document, posted at every change and every 10 s, has a member more, `machine`: for each program the version wanted
and the one that runs, its state, health and starts, how it ended last, and why a version was refused or could not be fetched; and why the last declaration was
refused. `salmon-fleet programs DIR` makes a table of it.

### Like a kubelet, and not

| | |
|---|---|
| like | it follows a declaration and keeps to it; limits, health checks, restarts; a user and secrets of its own for each; it reports what runs; it goes on when the source is away |
| not | nobody decides what runs where: the declaration names machines by a label. No containers, images, layers or registry protocol. No network between machines, no service names, no volumes. No API on the machine: nobody can ask it for anything, no `exec`, no logs but the console. A version that fails goes back by itself, on each machine alone |

### Threats: what changes

*Nothing executable outside the image* is given up. In its place: nothing runs that was not named by its digest in a document signed with a key the
machine was started with; what runs was read-only before it was hashed and stays so; and no place can be written and run, in the machine or
in a program's view.

**Who holds the registry, without the key**, can: withhold a new declaration or a program, for good, which shows in the status (`id`, `published`) and not on the machine;
offer an older declaration, which is refused unless the machine lost its memory of the newer (no store, and a restart); see who asks; answer slowly
or without end (each download has a size and a time). They cannot make it run anything, or stop what runs.

**Who holds the key too** decides what runs, and so has the programs, their secrets, and what the rules allow a declaration to allow, which is any address. They do not have the machine:
a declaration cannot run anything as root, write outside `/tmp`, reach another program or salmon, or change the kernel, the keys or the registry. Bind keys to machines
by label and disk; a stolen key is taken away with new machine disks.

**Who holds the status sink** learns names, versions and failures. It is plain HTTP and can be forged on the way.

**Who controls one program** has what the threats above say, and beside that shares a kernel with the others: a fault in it reaches them. It cannot see their
files, processes, secrets or sockets, take their port, or use more than its share of memory. It can compete for the processor, up to its `cpu_percent`.

**The supervisor** now reads bytes from the network as root: the HTTP client's parser, JSON and the signature's come before any check. That is the largest new surface.
The bodies are bounded and the language is one in which a parser's fault is rarely a way in.

### What containers would need later

Not built. A runtime (or the runner taught the image format: layers to unpack, users, entry points), a writable file system with room for layers (ext4 or erofs in the kernel
and a disk with it), network namespaces and a bridge, the registry protocol with its names, TLS and tokens. Attack surface: unpacking
archives as root, a file system that parses what others wrote, and some 50 MB of runtime. A folder with its libraries covers a good part of what containers are used for.

## Measured

On a build machine's virtual machine (so nested KVM; one processor and 256 MB for the guest), 2026-12-28:

| | |
|---|---|
| the image | 12.6 MB, whole MiB per partition; the kernel in it 3.9 MB, `salmon-init` 0.56 MB, the supervisor 0.62 MB, the stand-in 0.44 MB |
| power-on to the job's first answer | 3.1 to 3.3 s over five starts, UEFI firmware included |
| the stand-in | 400 sieves up to 2,000,000 asked by eight clients in 4.2 s |
| first build | 7.5 minutes on four processors, most of it the kernel; 1.3 s for another image after that |

The image that salmon runs, next to it, same program and virtual machine, 25 starts each:

| | small supervisor | salmon |
|---|---|---|
| the image | 12.6 MB | 22.0 MB; `salmon-machine` is 45.3 MB before compression, stripped |
| power-on to the first answer | 2.8 to 3.7 s, median 3.0 | 3.2 to 4.0 s, median 3.5 |
| the deleted address is back | | after 0.7 s just after power-on, 18 s on a machine left alone for 45 s; at most about a minute |

The general machine, same virtual machine, 512 MB for the guest, two programs of 0.4 MB each, a registry and a sink on the host, the registry
asked every 5 s (the default is 10):

| | |
|---|---|
| the image | 22.0 MB, as the one before; `salmon-machine` is 45.9 MB before compression |
| power-on to both programs answering, empty store, fetched | 4.2 to 5.3 s |
| the same without the registry, from the store | 4.2 to 5.2 s; 4.4 to 5.4 s after a reset |
| publishing a version to its first answer | 4.4 to 9.6 s, median 5.7, thirty updates; most of it is the wait until the registry is asked |
| a registry that was away for some twenty seconds is back, to its new version answering | 12.9 to 16.8 s: a round that failed is tried again less and less often |

What was run and what was not is in the three sections of `resources/module-notes.md`.
