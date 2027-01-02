# A small fleet that updates itself from one registry

Some virtual machines on your computer, all started from one disk by `salmon-init`, with no systemd in them. Each asks one
registry every few seconds what it is to run. You change the fleet by signing a document and putting it there. Nobody logs in to a machine.

The example has two kinds of machine: web servers that say their version, and a front that hands requests on to them.

```text
 you: salmon-fleet sign        your computer
        │
        ▼               registry.py, 127.0.0.1:8090
 registry/front.json ──┐                       ┌──► statuses/front-11.json
 registry/web-canary.json                      ├──► statuses/web-canary-21.json     salmon-fleet status
 registry/web.json   ──┤                       └──► statuses/web-22.json, ...
                       │ each asks for the document of its label, every 5 s,
                       │ and says how it is
        ┌──────────────┼────────────────┬────────────────┐
        ▼              ▼                ▼                ▼
   ┌──────────┐  ┌───────────────┐ ┌──────────┐    ┌──────────┐
   │ front-11 │  │ web-canary-21 │ │ web-22   │    │ web-23   │   ...
   └────▲─┬───┘  └───────▲───────┘ └────▲─────┘    └────▲─────┘
        │ └──────────────┴──────────────┴───────────────┘
        │                the machines' own network, 10.77.0.0/24
 a client, 127.0.0.1:8080
```

A machine's **label** says which document it reads. Its number is the end of its address. Nothing else differs between two machines.

## What you need

A Debian or Ubuntu on x86-64 with root (only to make the disk), `qemu-system-x86`, `python3`, `debootstrap`, rootless podman, and GHC
9.10.3 with cabal to build salmon. About 3 GB of free space, and 400 MB of memory for each machine. `/dev/kvm` should be open to you.

The machine's program must be static, and `salmon-init` is built in a container. In a clone of this repository:

```text
cabal build salmon-minimal-image salmon-fleet
$(cabal list-bin salmon-minimal-image) config programs --out ~/minimal | $(cabal list-bin salmon-minimal-image) run up
i=~/minimal/programs/salmon-init
f=$(cabal list-bin salmon-fleet)

cabal build --builddir=dist-static --enable-executable-static salmon-fleet-machine
strip -o ~/salmon-fleet-machine "$(cabal list-bin --builddir=dist-static --enable-executable-static salmon-fleet-machine)"
d=~/salmon-fleet-machine
```

## Make the disk

First a key pair. The public half goes on the disk, and the machines take only what the private half signed.

```sh
mkdir -p ~/fleet
"$f" keygen --out ~/fleet/key
"$d" config image --out ~/fleet --salmon-init "$i" --follow-key ~/fleet/key.pub > ~/fleet/image.json
sudo "$d" run up < ~/fleet/image.json
```

`~/fleet` then has the disk, a kernel, `start.sh` and `registry.py`. All machines read this one disk, and each writes to a small file of
its own in `machines/`. You may remove the folder `tree`.

## Start the registry and publish

The registry is a folder served over HTTP. This one also keeps what the machines say of themselves. Only your own computer can reach it.

```sh
python3 ~/fleet/registry.py
```

In another terminal, a function that signs a document for a label and puts it in place, and the first three documents:

```sh
publish() {
  label=$1; shift
  printf '{"salmon":1,"id":"%s","published":"%s","seeds":[{"seed":[%s]}]}' \
    "$label@$(date +%s)" "$(date -u +%FT%TZ)" "$(printf '"%s",' "$@" | sed 's/,$//')" |
    "$f" sign --key ~/fleet/key --label "$label" --out ~/fleet/new.json &&
    mv ~/fleet/new.json ~/fleet/registry/"$label".json
}
publish web-canary web --version 1
publish web web --version 1
publish front front --backend 10.77.0.21 --backend 10.77.0.22 --backend 10.77.0.23
```

The `mv` matters: a machine never reads half a document.

## Start the machines

`start.sh LABEL N [PORT]` starts one, with its console in your terminal (`Ctrl-a x` cuts its power). To have several in the
background, give each console a file:

```sh
cd ~/fleet
CONSOLE=file:front.console ./start.sh front 11 8080 &
CONSOLE=file:canary.console ./start.sh web-canary 21 &
CONSOLE=file:web-22.console ./start.sh web 22 &
CONSOLE=file:web-23.console ./start.sh web 23 &
```

See who answers, and how each machine is:

```sh
curl -s http://127.0.0.1:8080/
"$f" status ~/fleet/statuses
```

The first line is the version, the machine and the process. In the table, `9/9` after a document's name
means that all of it is there; `8/9` is a machine that is still at it.

## Publish a change

To the canary first. Look at it, then the others:

```sh
publish web-canary web --version 2
sleep 15
"$f" status ~/fleet/statuses
publish web web --version 2
```

Nothing does this for you: there is no order among machines of one label, and no automatic way back. If the canary is bad, publish its old
words again; the document needs a new time, which the function gives it.

A new `salmon-fleet-machine` is published the same way. Put the static program in `registry/binaries/`, and add to the `sign` command
`--binary FILE --binary-url http://10.0.2.2:8090/binaries/NAME`. Each machine fetches it, checks it, and continues with it. The web servers are not restarted.

## When something is wrong

| What | What the machine does |
|---|---|
| a document that is not signed by your key, for another label, older than the last, or with words it does not know | keeps what it has; `status` says `refused`, and why |
| a new program that does not pass its own check | keeps the old one and the old document; `status` says `refused`, and why |
| no registry | goes on, and also starts again, with the last document it took |
| reset or cut off during a change | takes the newest document when it is back |
| a document that is well formed but a bad idea, such as a front with addresses where nobody answers | **does it** |

The last row is what the canary is for.

## Stop

```sh
kill $(cat ~/fleet/machines/*.pid)
```

That is a power cut for the machines, which they are made to survive. Start one again and it goes on with what it had. To begin anew, remove `machines/`.

## What to expect

With `/dev/kvm`, a machine serves 15 to 25 seconds after its start. A change is on all machines within 5 or 6 seconds, as each asks every 5.
With the canary first it is 9 to 14. A machine that has just refused a document asks half as often, so the next good one may take up to 12 seconds.

While web servers restart, the front sends requests to the others. In the tests that was enough in 19 of 20 changes of all at once; in one,
nearly all restarted in the same half second, and 93 requests failed within a second. None failed in nine changes with the canary first. The front itself is one machine: when its
list of web servers changes, it is restarted, and requests of about a tenth of a second fail.

It was run with seven machines for minutes at a time, all on one computer, never for days.
