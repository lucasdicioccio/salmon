# A Debian machine with a database, started by salmon-init

A virtual machine with a whole Debian in it, but without systemd. `salmon-init` is process 1, and one static
program, `salmon-database-machine`, tells it what to run: the network, sshd, and Postgres. You log in with your ssh
key, and reach the database from outside with a password and TLS.

This is an experiment to see such a machine at work, not a replacement for a server you depend on: see [what it does
not do](#what-it-does-not-do).

## What you need

A Debian or Ubuntu on x86-64 with root (only to make the disk), `qemu-system-x86`, `psql`, rootless podman, and GHC 9.10.3
with cabal to build salmon. About 3 GB of free space. With `/dev/kvm` open to you the machine starts in seconds.

Three programs. `salmon-init` is built in a container, and the other two must be static. All of it runs in a clone of this
repository:

```text
cabal build salmon-minimal-image
$(cabal list-bin salmon-minimal-image) config programs --out ~/minimal | $(cabal list-bin salmon-minimal-image) run up
i=~/minimal/programs/salmon-init

cabal build --builddir=dist-static --enable-executable-static salmon-database-machine
strip -o ~/salmon-database-machine "$(cabal list-bin --builddir=dist-static --enable-executable-static salmon-database-machine)"
d=~/salmon-database-machine
```

On a Debian with GHC, libc's static libraries and libgmp's are enough for a static program. Make it on the Debian release that
the machine gets, or an older one.

## Make the disk

Give it your **public** key. A private key is refused.

```sh
mkdir -p ~/database
"$d" config image --out ~/database --salmon-init "$i" --authorized-key-file ~/.ssh/id_ed25519.pub > ~/database/image.json
sudo "$d" run up < ~/database/image.json
```

It downloads Debian's packages and takes a few minutes. Then `~/database` has the disk (`disk.img`, yours), a kernel and its
initrd, and `start.sh`. The folder `tree` is what the disk was made from; you may remove it (`sudo rm -rf ~/database/tree`).

A disk that is there is never written again, because it holds the machine's data. If you declare something else for the same
folder, `run up` refuses and says so: move the disk away, or give another `--out`.

`"$d" config image --help` has the rest: the machine's name, its address, the database's name, and who may reach it
(`--postgres-from`).

## Start it, log in, use the database

```sh
~/database/start.sh
```

The machine's console is now in this terminal. Nobody can log in there, since no account has a password. `Ctrl-a x` cuts the
power.

In another terminal, the first line logs in and runs one command; without the command you get a shell. The password of the
database was made by the machine when it first started:

```sh
ssh -p 2222 root@127.0.0.1 uptime
PGPASSWORD=$(ssh -p 2222 root@127.0.0.1 cat database/password) \
  psql "host=127.0.0.1 port=15432 user=app dbname=app sslmode=require" -c 'select version()'
```

With `/dev/kvm`, both answer about 12 seconds after the first start, in which the cluster is made, and 10 seconds after later ones. The disk
then takes about 1 GB. Until the database is there, `psql` says that the connection was closed or that the password is wrong.

Both ports are open on your own machine only (`127.0.0.1`). `start.sh` is made once from the declaration; to use other ports, edit a
copy of it.

## Stop it

```sh
ssh -p 2222 root@127.0.0.1 salmon-database-machine ctl poweroff
```

`ctl reboot` and `ctl halt` do what they say, and ctrl-alt-del is a reboot. The next `start.sh` has the same data, the same host key
and the same password.

`ctl status` shows what salmon thinks of each part. Postgres writes its log to `/var/log/postgresql/machine-DAY.log`, a file for
each day of the week. What sshd says is in `/run/salmon-init/log/sshd`.

## What happens to the data

Postgres writes each finished transaction to the disk before it says so. So no such transaction is lost when the power goes, when
Postgres is killed, or when a shutdown takes too long and is cut short.

In an ordinary shutdown salmon first asks Postgres to end (clients are cut off, the cluster is closed), with up to 20 seconds for it. After
30 seconds in all, `salmon-init` ends everything by force. Then it has the kernel write everything to the disk, and turns the
machine off. It does **not** unmount the file system. Everything written before is there, but the file system's journal is still open, and the
kernel reads it at the next start, as after a power cut. Two things follow:

- Something that reads the disk without a journal replay (`debugfs`, `e2fsck -n`) can see an old state. Mount it, or start the machine.
- A process that still writes *after* everything was written to the disk would lose that. By then all of them were killed.

## What it does not do

- **Updates.** The disk is made once. A newer `salmon-init` or `salmon-database-machine` does not come to a disk that is there, and nothing
  installs Debian's security updates. `apt` is in the machine, but nobody tried it there.
- **Backups.** The system and the data are on one disk, and the only copy is that one.
- **A certificate that others can check.** Postgres uses one that the machine made and signed itself. `sslmode=require` hides the traffic, but
  does not tell you who answers.
- **A first start that is cut off in the middle.** If the power goes while the cluster is being made, it can stay half made. Nothing is in it
  yet: make a new disk.
- **More than one day of it.** It was run for minutes, in qemu, never for days, and never on a real computer.
