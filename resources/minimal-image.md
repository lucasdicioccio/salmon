# A minimal machine image for one stateless job

`salmon-minimal-image` builds a virtual machine's disk that holds a kernel, `salmon-init`, a supervisor
and one static program: no distribution, no shell, no ssh, no login. What it protects against, what
stays exposed and what a program must fulfil are in
[`specs/minimal-image.md`](../specs/minimal-image.md).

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
