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

## Measured

On a build machine's virtual machine (so nested KVM; one processor and 256 MB for the guest), 2026-12-28:

| | |
|---|---|
| the image | 12.6 MB, whole MiB per partition; the kernel in it 3.9 MB, `salmon-init` 0.56 MB, the supervisor 0.62 MB, the stand-in 0.44 MB |
| power-on to the job's first answer | 3.1 to 3.3 s over five starts, UEFI firmware included |
| the stand-in | 400 sieves up to 2,000,000 asked by eight clients in 4.2 s |
| first build | 7.5 minutes on four processors, most of it the kernel; 1.3 s for another image after that |

What was run and what was not is in the section of `resources/module-notes.md`.
