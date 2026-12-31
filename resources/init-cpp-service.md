# A C++ service that boots

One small C++ program, and three ways to make it a virtual machine of its own: a kernel, `salmon-init` as process 1, and no
Linux distribution. The files are in [`examples/salmon-init-cpp`](../examples/salmon-init-cpp): copy them and put your own
program in the place of `hello.cpp`.

| | who starts the program | it runs as | when it ends | when the address goes |
|---|---|---|---|---|
| [1. Alone](#1-alone) | `salmon-init` | **root, without any limit** | started again | back when the program starts again |
| [2. In its limits](#2-in-its-limits) | a small supervisor | a user of its own, with limits and packet rules | started again | stays away |
| [3. In a salmon graph](#3-in-a-salmon-graph) | salmon | as in 2 | started again | **salmon puts it back** |

The third is what salmon is for. The first two are steps to it: the program is the same in all three.

## What you need

An ordinary Linux on x86-64 with rootless podman, qemu, `g++` with the static libraries (Debian and Ubuntu: `g++`; Fedora:
also `glibc-static` and `libstdc++-static`), and GHC 9.10.3 with cabal ([ghcup](https://www.haskell.org/ghcup/) installs both)
to build salmon. No root. With `/dev/kvm` open to you a machine starts in seconds; without it, much slower.

```sh
git clone https://github.com/lucasdicioccio/salmon && cd salmon
cabal update && cabal build salmon-minimal-image
salmon=$PWD
t=$(cabal list-bin salmon-minimal-image)
```

Then a copy of the example, which is yours to change, and the program. Everything below happens in that directory.

```sh
cp -r "$salmon/examples/salmon-init-cpp" ~/hello && cd ~/hello
g++ -std=c++17 -O2 -Wall -Wextra -static -o hello hello.cpp
```

`./hello 8080` runs right here as well. `start.sh` starts an image under qemu with its console in your terminal; the program's port
8080 is then this machine's. Ctrl-C ends it.

## 1. Alone

`salmon-init` starts the one command that `/etc/salmon-init.conf` names, and starts it again when it ends. This is
all of [the configuration](../examples/salmon-init-cpp/salmon-init.conf):

```ini
[slot.console]
command = none          # nobody can log in
[slot.supervisor]
command = /sbin/hello 8080 --address 10.0.2.15/24 --gateway 10.0.2.2
```

`salmon-init` brings up the loopback interface only. The program gives the network card its address itself, with `--address`:
that is what `bring_up` in `hello.cpp` is.

```sh
$t config plain --source "$salmon" --out . --name hello --conf salmon-init.conf --program /sbin/hello=./hello | $t run up
```

The first build compiles a kernel and takes some minutes and about 3 GB. Then:

```sh
./start.sh images/hello-plain/image.raw
```

and in another terminal:

```sh
curl localhost:8080/health
curl localhost:8080/
```

**The program is root here and nothing limits it**: it can use all the memory, reach any address and change the running machine. Only
the disk is safe, as it is read-only. A mistake in the program is a mistake of the whole machine: good for a first try, not for a
service that strangers reach.

## 2. In its limits

The same program, now described by [`hello.json`](../examples/salmon-init-cpp/hello.json): its user, port, memory, processes and health check. A small
supervisor starts it with those limits and without any right; packets come in to its port only, and it can open no connection of its own,
as `outgoing` is empty. The address belongs to the machine and not to the image, so it is on a small second disk.

```sh
$t config image --source "$salmon" --out . --declaration hello.json | $t run up
$t config machine --disk machine.img --address 10.0.2.15/24 --gateway 10.0.2.2 | $t run up
```

```sh
./start.sh images/hello/image.raw machine.img
```

The page now says `user 10000, process 1`: it sees no process but its own. What each field means, and what protects what, is in
[`minimal-image.md`](minimal-image.md) and [its spec](../specs/minimal-image.md).

## 3. In a salmon graph

The same declaration again. `salmon-init` starts salmon, and salmon has a graph: the network card, its address and the default
route are nodes, and the service is a node that stands on them. Salmon brings them up in that order and keeps looking at them. What
goes missing is put back, and only that: an address that is deleted comes back while the service goes on running.

Salmon goes into the image as one static program. On Debian and Ubuntu `libc6-dev`, `libgmp-dev` and `zlib1g-dev` have what it takes; it
compiles salmon once more. In the clone:

```sh
cabal build --builddir=dist-static --enable-executable-static salmon-machine
strip -o ~/hello/salmon-machine "$(cabal list-bin --builddir=dist-static --enable-executable-static salmon-machine)"
m=~/hello/salmon-machine
```

The graph can be read before anything boots. Back in `~/hello`:

```sh
"$m" config program --file hello.json --address 10.0.2.15/24 --gateway 10.0.2.2 | "$m" run tree
```

```
program (n207165834397952682) keeps hello running under salmon-init
  <- network
  <- file-contents
network (n2484931252215571298) the network of eth0 is up
  <- net-link
  <- net-address
  <- net-default-route
net-link (1748720968827740466) brings the interface eth0 up
net-address (n63042610285326301) gives eth0 the address 10.0.2.15/24
  <- net-link
net-default-route (n8142153092505574378) sets the default route: through 10.0.2.2 on eth0
  <- net-address
file-contents (n5907744845749287800) writes /run/salmon-machine/programs/hello.json with some contents
  <- shared-directory
shared-directory (8318737529567455591) ensures /run/salmon-machine/programs exists, including subdirs
```

`<-` is what a node stands on: `program`, the C++ service, on `network`, and that on the card, its address and the route. Now the image,
and the machine's disk of above:

```sh
$t config image --source "$salmon" --out . --declaration hello.json --supervisor "$m" | $t run up
$t config machine --disk machine.img --address 10.0.2.15/24 --gateway 10.0.2.2 | $t run up
```

```sh
./start.sh images/hello-salmon/image.raw machine.img
```

On the console `salmon-machine:` lines say what salmon does to the network, `job: hello:` lines are the program's.

**More in the graph.** A second program, or programs that change without a new image:
[a machine that runs what it is told to](minimal-image.md#a-machine-that-runs-what-it-is-told-to). For nodes of your own, in Haskell, start from
[`SreBox.SmallMachine`](../salmon-ops-recipes/src/SreBox/SmallMachine.hs): `programService` is the service on its network, `role` and `main'`
make it a program that `salmon-init` can start.

## What a service of your own must do

- **Be static**: `g++ -static`. There is no libc and no loader in the machine. (Or [bring them along](../specs/minimal-image.md#what-a-real-program-must-fulfil).)
- **Stay in the foreground**, and end when it cannot go on: it is started again, at once at first and then less and less often.
- **Have a handler for SIGTERM** and end on it. In 2 and 3 it is process 1 of its own namespace, for which the kernel ignores a
  SIGTERM without a handler; it is then killed after three seconds.
- **Answer its health path** with 200 within two seconds, also while a client is slow. After `failures` misses in a row it is killed and started again.
- **Write its log to standard output or error**: it goes to the console.
- **Listen on `0.0.0.0`**, on a port of 1024 or above, the one in the declaration.
- **Need no file**: the disk is read-only. In 2 and 3 `/tmp` is a little memory; in 1 only `/run` can be written. All of it is gone after a restart.
- **Need no name resolution**: there is none, and a static glibc cannot do it either. Give it addresses, and allow them in `outgoing`.

To use yours: build it as `hello`, or change `file_from`, `file_path`, `argv` and `name` in `hello.json` (and the command in
`salmon-init.conf`). The image's directory is called after `name`.

## Measured

On 2026-12-31, by `Test.InitCppVmSpec`, in qemu inside a virtual machine (nested KVM, 1 processor and 256 MB for each machine), beside
other work. `hello` is 1.0 MB, `salmon-init` 0.6 MB, the kernel 3.9 MB, `salmon-machine` 46 MB (about 11 MB of the image, compressed).

| | the image | power-on to the first answer, five starts | killed (SIGKILL, SIGTERM): it answers again within | address deleted: it answers again after |
|---|---|---|---|---|
| 1. Alone | 12 MiB | 2.8 to 3.2 s | 0.5 s, 0.5 s | not before the program is started again |
| 2. In its limits | 12 MiB | 3.0 to 4.0 s | 0.6 s, 0.6 s | not at all (looked for 10 s) |
| 3. In a salmon graph | 22 MiB | 3.2 to 3.7 s | 0.8 s, 1.3 s | 0.6 s just after power-on, 18 s on a machine that had been calm for 45 s |

Half a second of each time after a kill or a deletion is the test's own typing. Salmon looks at a node that is well less and less often,
at least once a minute: that is the longest an address can be missing.

The three images of this guide took 7 min 45 s to build with nothing there before (4 processors), 13 min 35 s beside another build; the static `salmon-machine` 4 min 20 s more,
with its dependencies there.

## Not tried

A disk that keeps data, TLS, names, IPv6, DHCP, a hypervisor other than qemu, real hardware, arm64, and a libc other than glibc
(a musl build should be smaller). The commands were run on Debian 13 only, by `Test.InitCppVmSpec`, except the two blocks with `cabal`:
the test machine builds the same programs in its own way. The names of Fedora's packages were not checked.
More than one service in a machine is another image, described above.
