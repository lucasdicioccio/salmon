# A minimal machine image for one stateless job

`salmon-minimal-image` builds a virtual machine's disk that holds a kernel, `salmon-init`, a supervisor
and one static program: no distribution, no shell, no ssh, no login. What it protects against, what
stays exposed and what a program must fulfil are in
[`specs/minimal-image.md`](../specs/minimal-image.md).

To begin with a small C++ service of one's own, and see the steps up to this: [`init-cpp-service.md`](init-cpp-service.md).

## Build an image

Rootless podman and the network are needed, no root. The first build takes some minutes (it compiles
a kernel) and about 3 GB.

```sh
t=$(cabal list-bin salmon-minimal-image)
$t config image --out ~/minimal | $t run up          # the stand-in job; from the checkout
```

This gives `~/minimal/images/standin/image.raw`, the disk, and `manifest.json` beside it: every file of the
disk with its SHA-256 and its origin, and the disk's own digest. The build reads the files back out
of the finished disk and fails if they are not exactly the declared ones.

For a program of your own, write its declaration:

```json
{ "decl_files": [
    { "file_path": "/job/hello", "file_from": "./hello", "file_origin": "our build 1.4", "file_executable": true } ],
  "decl_spec": {
    "salmon-minimal": 1, "name": "hello",
    "job": { "argv": ["/job/hello", "8080"], "env": {}, "uid": 10000, "gid": 10000, "port": 8080,
             "memory_bytes": 67108864, "scratch_bytes": 8388608, "processes": 32, "cpu_percent": null,
             "health": { "path": "/health", "every_ms": 1000, "failures": 3 } },
    "outgoing": [ { "to": "10.1.2.3/32", "protocol": "tcp", "port": 443 } ],
    "status": { "every_ms": 60000, "sink": { "address": "10.1.2.4", "port": 8000, "path": "/status" } } } }
```

```sh
$t config image --out ~/minimal --declaration hello.json | $t run up
```

Every field must be there and no other; `null` where there is nothing. All of it ends up in the
image: no secret belongs in `argv`, `env` or a file.

## Give a machine its address and secrets

One small disk for each machine. It holds the secrets as they are: keep it as you keep them.

```sh
$t config machine --disk ~/minimal/one.img --address 10.0.2.15/24 --gateway 10.0.2.2 --secret token=./token | $t run up
```

The job finds the secret in `/secrets/token`. To change one, run this again and restart the machine.

## Start it

With qemu and its user networking, as an ordinary user who may open `/dev/kvm`:

```sh
qemu-system-x86_64 -name standin -machine q35 -m 256 -smp 1 -enable-kvm -cpu host \
  -nodefaults -display none -sandbox on,obsolete=deny,elevateprivileges=deny,spawn=deny,resourcecontrol=deny \
  -bios kernel/OVMF.fd \
  -drive if=none,id=image,format=raw,readonly=on,file=images/standin/image.raw \
  -device virtio-blk-pci,drive=image,bootindex=0 \
  -drive if=none,id=machine,format=raw,readonly=on,file=one.img \
  -device virtio-blk-pci,drive=machine \
  -netdev user,id=net,hostfwd=tcp:127.0.0.1:8080-:8080 \
  -device virtio-net-pci,netdev=net,romfile= \
  -device virtio-rng-pci -serial stdio
```

(from `~/minimal`; `SreBox.MinimalImage.startArgs` renders these.) Then `curl localhost:8080/primes?upto=1000`.

Another hypervisor must offer UEFI without secure boot, virtio disks, one virtio network card and a first
serial port; only qemu was tried. 256 MB of memory were enough for a job limited to 64 MB. The disks' order
does not matter.

## A machine that salmon runs

The same kernel and the same program, with salmon in place of the small supervisor: salmon brings the network
up with its nodes, has PID 1 start the program in its limits, and puts back what goes missing. It is a first
step to [a machine that runs what it is told to](#a-machine-that-runs-what-it-is-told-to): here it is one program, declared in the image. It is
larger and starts later, and more code runs as root:
[the spec](../specs/minimal-image.md#a-machine-that-salmon-runs) says what that changes.

First the static supervisor. On a Debian with GHC, libc's static libraries and libgmp's are enough
(`libc6-dev`, `libgmp-dev`, `zlib1g-dev`); it takes as long as a build of salmon:

```sh
cabal build salmon-minimal-image
cabal build --builddir=dist-static --enable-executable-static salmon-machine
t=$(cabal list-bin salmon-minimal-image)
strip -o salmon-machine "$(cabal list-bin --builddir=dist-static --enable-executable-static salmon-machine)"
m=$PWD/salmon-machine
```

Then the image, and a disk for one machine, from the checkout:

```sh
$t config image --out ~/minimal --supervisor "$m" | $t run up          # the stand-in job; or --declaration
$t config machine --disk ~/minimal/one.img --address 10.0.2.15/24 --gateway 10.0.2.2 --nameserver 10.0.2.3 | $t run up
```

The image is `~/minimal/images/standin-salmon/image.raw`. Start it as the other one:

```sh
cd ~/minimal
exec qemu-system-x86_64 -name standin -machine q35 -m 256 -smp 1 -enable-kvm -cpu host \
  -nodefaults -display none -sandbox on,obsolete=deny,elevateprivileges=deny,spawn=deny,resourcecontrol=deny \
  -bios kernel/OVMF.fd \
  -drive if=none,id=image,format=raw,readonly=on,file=images/standin-salmon/image.raw \
  -device virtio-blk-pci,drive=image,bootindex=0 \
  -drive if=none,id=machine,format=raw,readonly=on,file=one.img \
  -device virtio-blk-pci,drive=machine \
  -netdev user,id=net,hostfwd=tcp:127.0.0.1:8080-:8080 \
  -device virtio-net-pci,netdev=net,romfile= \
  -device virtio-rng-pci -serial stdio
```

A second machine is a second disk with another address, and the same image. On one network each card needs a
hardware address of its own (`-device virtio-net-pci,...,mac=52:54:00:00:00:16`).

On the console, lines of `salmon-machine:` say what salmon does to the network, `serve:` what it thinks, `salmon-minimal:` and
`job:` are the program's, as before. An address or a program that goes missing is noticed within a minute, mostly sooner.

### The network nodes on another machine

`salmon-machine` sets up an interface of any Linux machine, as root:

```sh
salmon-machine config network --interface eth1 --address 10.0.0.2/24 | sudo salmon-machine run up
```

`--gateway`, `--nameserver`, `--mtu` and `--hardware-address` (in place of `--interface`) are there too. `run down` removes what
it added. An interface with an address of somebody else's, a default route or a `resolv.conf` that salmon did not make, and an
address with an SSH session on it are refused, unless `--take-over` is given. In a graph of one's own the nodes
are in `Salmon.Builtin.Nodes.NetInterface`.

## A machine that runs what it is told to

One image for any program: it holds the kernel, `salmon-init` and salmon, and no program. A machine disk says whom to
listen to, a declaration that you sign says what to run. The machine asks for it every few seconds, fetches the
programs it names, checks each against its digest before it can run, and runs each as its own user in its own limits.
What protects what, and what is not protected:
[the spec](../specs/minimal-image.md#a-machine-that-runs-what-a-declaration-names).

The static supervisor is that of the section above. With it, `salmon-minimal-image` and `salmon-fleet`:

```sh
cabal build salmon-minimal-image salmon-fleet
t=$(cabal list-bin salmon-minimal-image)
f=$(cabal list-bin salmon-fleet)
m=$PWD/salmon-machine
```

Once, from the checkout: the image, the key that signs, the machine's disk with the public half of it, and an
empty disk on which the machine keeps its programs over a restart. The registry and the status sink are given as
addresses: the machine looks up no names.

```sh
$t config general --out ~/general --supervisor "$m" | $t run up
$t config programs --out ~/general | $t run up          # the stand-in program, to have one to publish
$f keygen --out ~/general/key
$t config machine --disk ~/general/one.img --address 10.0.2.15/24 --gateway 10.0.2.2 \
  --follow http://10.0.2.2:8090 --label web --follow-key ~/general/key.pub \
  --name one --status-sink http://10.0.2.2:8090/status | $t run up
$t config store --disk ~/general/store.img | $t run up
```

The registry is a directory behind any HTTP server; the sink is anything that takes a `POST` of JSON. For a try,
both in one, which keeps the newest status of each machine in `~/general/statuses`:

```sh
mkdir -p ~/general/registry ~/general/statuses
cd ~/general/registry
exec python3 -c '
import http.server, json, os
class H(http.server.SimpleHTTPRequestHandler):
    def do_POST(self):
        body = self.rfile.read(int(self.headers["Content-Length"]))
        name = "".join(c for c in json.loads(body)["host"] if c.isalnum())
        with open("../statuses/new", "wb") as f: f.write(body)
        os.replace("../statuses/new", "../statuses/" + name + ".json")
        self.send_response(204); self.end_headers()
http.server.ThreadingHTTPServer(("127.0.0.1", 8090), H).serve_forever()'
```

A program is one static executable, or a folder with its libraries: `files` says where each file comes from and
where the program finds it, below `/job`. `run` is the `decl_spec` of the first section, without a sink of its own.
User, port and name must be its own among the programs of a machine. Save this as `~/general/primes.json`:

```json
{ "version": "1.0",
  "files": [ { "path": "/job/standin", "from": "PROGRAM", "executable": true } ],
  "run": {
    "salmon-minimal": 1, "name": "primes",
    "job": { "argv": ["/job/standin", "8081"], "env": {}, "uid": 10001, "gid": 10001, "port": 8081,
             "memory_bytes": 67108864, "scratch_bytes": 8388608, "processes": 32, "cpu_percent": 50,
             "health": { "path": "/health", "every_ms": 1000, "failures": 3 } },
    "outgoing": [],
    "status": { "every_ms": 60000, "sink": null } },
  "secrets": [],
  "healthy_within_ms": 10000 }
```

Publish it. Each `--program` is one program: a declaration names all that the machines of its label run, and a
program that is not in the next one is stopped and its files go. `run up` copies the files, by their digests, and
then signs the declaration and puts it in place.

```sh
sed -i "s|PROGRAM|$HOME/general/programs/salmon-standin-job|" ~/general/primes.json
$t config publish --registry ~/general/registry --label web --key ~/general/key --program ~/general/primes.json | $t run up
```

Start the machine:

```sh
cd ~/general
exec qemu-system-x86_64 -name one -machine q35 -m 512 -smp 1 -enable-kvm -cpu host \
  -nodefaults -display none -sandbox on,obsolete=deny,elevateprivileges=deny,spawn=deny,resourcecontrol=deny \
  -bios kernel-general/OVMF.fd \
  -drive if=none,id=image,format=raw,readonly=on,file=general/image.raw \
  -device virtio-blk-pci,drive=image,bootindex=0 \
  -drive if=none,id=machine,format=raw,readonly=on,file=one.img \
  -device virtio-blk-pci,drive=machine \
  -drive if=none,id=store,format=raw,file=store.img \
  -device virtio-blk-pci,drive=store \
  -netdev user,id=net,hostfwd=tcp:127.0.0.1:8081-:8081 \
  -device virtio-net-pci,netdev=net,romfile= \
  -device virtio-rng-pci -serial stdio
```

Then `curl localhost:8081/primes?upto=1000`, and what the machine says of itself:

```sh
$f programs ~/general/statuses
```

To update, change `version` and the file, and publish again: only the programs that changed are started anew. A
version that is not healthy within `healthy_within_ms`, or ends before that, is given up for the one before it, and
the table says why until another version is declared; one with none before it is tried again, less and less often. A declaration that the machine
does not take as a whole (another key, older than the one in force, larger than `--space-mb`) changes nothing, and is a line of the
table too. While the registry does not answer, everything goes on, over a restart too if there is a store.

A program's secrets are the machine's: `--secret NAME=FILE` of the machine disk, and `"secrets": ["NAME"]` lets a
program have it, in `/secrets/NAME`. No secret belongs in a declaration: who can read the registry can read it.

## Look after it

The console tells what happens, and the status goes there and to the sink as JSON: whether the job runs,
how often it was started and how it ended last, its health, memory and scratch space. Nothing can be
typed. Lines of the job's begin with `job: `.

| on the console | meaning |
|---|---|
| `!!! not started: WHY` | no job runs: no or a wrong machine disk, or a mount, rule or card that failed. It is tried again |
| `the job (pid N) ...; again in N ms` | it ended, and how; `(out of memory)`, `(health check)` |
| `!!! the job's scratch space is full` | `/tmp` of the job |
| `the job says too much` | lines are dropped; the status counts them |
| `the status sink does not take it` | it is tried again with the newest status |

A sink that hears nothing for longer than `every_ms` has a machine that is down or cut off.

To update the program or the kernel, build another image and start a machine from it. The kernel's
version and digest are `kernelVersion` and `kernelSha256` in `SreBox.MinimalImage`; nothing in the image
updates itself.

`$t config image ... | $t run down` removes an image, the programs and the kernel.
