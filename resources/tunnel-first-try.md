# The self-hosted tunnel: first real try (one VPS edge, one kit)

A runbook for the owner to run by hand: one VPS as the tunnel's edge, reached over ssh, and one
join kit on a laptop serving a local web page at `https://hello.tun.example.com/`. It uses only
what is on `master` and what the container tests run (`Test.TunnelTurnupSshSpec`,
`Test.TunnelLayer2Spec`, `Test.TunnelKitJoinEdgeServeSpec`, `Test.TunnelHostFollow*Spec`; see
`specs/self-hosted-tunnel.md` and the module notes, "`SreBox.TunnelTurnup` and `salmon-tunnel`").
The commands and flags were checked against the source, and the example file was checked with
`config` and `run tree`. **None of it has run against a real machine, a real DNS delegation or
Let's Encrypt.** That is what this try is for. Each step says what is proven and what is new.

Every name, address and e-mail address below is a placeholder. Replace them consistently:

| Placeholder | Meaning |
|---|---|
| `203.0.113.7` | the VPS's public IPv4 address |
| `example.com` | a domain you control at a DNS provider that can add NS and A records |
| `tun.example.com` | the tunnel's subdomain, delegated to the edge |
| `hello` | the route name, so the page is `https://hello.tun.example.com/` |
| `salmon` | the login on the VPS (passwordless sudo) |
| `ops@example.com` | the ACME account's contact e-mail address |
| `~/tunnel` | the directory on the laptop (the "control machine") holding the turnup file, keys and kits |

In this try the laptop is both the control machine (it runs the turnup) and the kit's host (it
runs the kit and the service). They can be different machines. Only `kits/laptop/` has to reach
the kit's host.

## 0. Decide first

These are the owner's choices. The runbook doesn't assume them:

- **VPS**: the provider, region, size and monthly cost. The edge is small: the tests ran it in a
  container (WireGuard, nginx, microdns, one `salmon-tunnel run serve` loop). The smallest
  instance with 1 GB of RAM and a public IPv4 address is enough for a try. It must run
  **Ubuntu 26.04** (below, "glibc").
- **Domain**: which domain, and whether its DNS provider lets you add an `NS` record for a
  subdomain plus an `A` record for the name server's glue. Most do, and a registrar-only panel may
  not.
- **CAA**: none, plain `issue "letsencrypt.org"`, or also `accounturi=` (spec 9, question 9).
  Plain or none is fine for a try.

## 1. Prerequisites

### 1.1 The VPS

- **Ubuntu 26.04, x86_64.** `salmon-tunnel` and microdns are GHC binaries built on the laptop and
  uploaded as they are. They link against the build machine's glibc (2.43 on the workstation the
  tests ran on; Debian trixie's 2.41 is too old). If the laptop runs another distribution, build
  on a machine with the VPS's glibc or older, e.g. in an `ubuntu:26.04` container. A binary
  built against a newer glibc fails at once on the edge with `GLIBC_2.xx not found`.
- **A public IPv4 address**, used directly. `edge.public_address` defaults to `edge.ssh.host`
  when that host is an IPv4 literal, so put the address there, not a name.
- **Open inbound ports** in the provider's firewall (security group) and in any host firewall
  (`ufw` is inactive on stock cloud images; check it with `sudo ufw status`):

  | Port | For |
  |---|---|
  | tcp/22 | the turnup's ssh, rsync and `sudo` calls |
  | udp/53 | microdns, the zone's name server (resolvers and Let's Encrypt's validators query it) |
  | tcp/80 | nginx's redirect to 443 |
  | tcp/443 | nginx, the wildcard certificate |
  | udp/51820 | WireGuard (`edge.wg_port`) |

  tcp/53 is not needed: microdns answers over UDP only. microdns's web API (tcp/8053) must
  **not** be opened: the edge drops it on every interface but `lo`, and its `GET /registrations`
  answers without authentication.
- **A login with passwordless sudo**, reached with an ssh key. The turnup runs `sudo` over a
  non-interactive ssh session, so a password prompt cannot be answered:

  ```sh
  # on the VPS, as root (or through the provider's console)
  adduser --disabled-password --gecos '' salmon
  install -d -m 700 -o salmon -g salmon /home/salmon/.ssh
  # put the laptop's public key (step 1.3) into /home/salmon/.ssh/authorized_keys, owned by salmon, mode 600
  echo 'salmon ALL=(ALL) NOPASSWD:ALL' > /etc/sudoers.d/salmon && chmod 0440 /etc/sudoers.d/salmon
  ```

- **Packages, installed beforehand.** The edge directive installs what it lacks through
  `apt-get`, but every test ran on an image that already had them, so the apt path has never
  run. Install them yourself:

  ```sh
  sudo apt-get update
  sudo apt-get install -y --no-install-recommends \
      wireguard wireguard-tools iproute2 nftables procps nginx openssl ca-certificates \
      curl bind9-dnsutils rsync libgmp10 libffi8 zlib1g libnuma1
  ```

  `rsync` is what the uploads use. The four `lib*` are the GHC binaries' runtime libraries.
- **Free UDP port 53.** Ubuntu's `systemd-resolved` stub listens on `127.0.0.53:53`. The edge
  doesn't disable it: its port-53 check (`port53Free`) **refuses** while anything but `microdns`
  holds UDP 53, naming the holder. Turn the stub off and keep the VPS's own resolution working:

  ```sh
  sudo install -d /etc/systemd/resolved.conf.d
  printf '[Resolve]\nDNSStubListener=no\n' | sudo tee /etc/systemd/resolved.conf.d/no-stub.conf
  sudo ln -sf /run/systemd/resolve/resolv.conf /etc/resolv.conf
  sudo systemctl restart systemd-resolved
  sudo ss -H -lunp 'sport = :53'        # expect: nothing
  getent hosts acme-staging-v02.api.letsencrypt.org   # expect: an address (the VPS still resolves)
  ```

- **AppArmor.** Ubuntu 26.04's `wg` profile lets `wg` read keys under `/etc/wireguard/` only. The
  file below sets `edge.state_dir` to `/etc/wireguard/salmon-tunnel-tun`, the path every Layer 2
  test used, so no AppArmor override is needed. (The default state directory,
  `/var/lib/salmon-tunnel/tun`, relies on a local override of the profile that has run at Layer 0
  only. Avoid it for a first try.)

### 1.2 DNS

At `example.com`'s DNS provider, delegate the subdomain to the edge:

```
tun.example.com.      NS   ns.tun.example.com.
ns.tun.example.com.   A    203.0.113.7          ; the glue: the name server is inside the zone it serves
example.com.          CAA  0 issue "letsencrypt.org"   ; optional (step 0)
```

The edge's zone holds the apex, `ns` and one `A` record per route, all pointing at the edge.
microdns has no wildcard record, no SOA and no NS records, and serves UDP only. An unknown name
answers NOERROR with no answer, never NXDOMAIN. Resolvers mostly follow the parent's delegation
and glue, but **whether Let's Encrypt's validators accept a zone without an SOA has never been
checked**. Step 5 is the first time it is.

### 1.3 The control machine (the laptop)

- GHC 9.10.3 and cabal (as for the rest of salmon), Rust (for the kit), `git`.
- `wg` (`wireguard-tools`): the turnup makes the kit's key with `wg genkey`/`wg pubkey` locally.
- `ssh`, `rsync`, `dig`, `curl`, `openssl`.
- An ssh key the turnup can use **without a prompt** (every ssh call is non-interactive): an
  unencrypted key kept 0600 in `~/tunnel/keys/`, or a key loaded in `ssh-agent`.

```sh
mkdir -p ~/tunnel/keys ~/tunnel/bin && cd ~/tunnel
ssh-keygen -t ed25519 -N '' -C tunnel-edge -f keys/edge   # keys/edge.pub goes into the VPS's authorized_keys
```

Pin the VPS's host key. Get its fingerprint from the provider's console (or the VPS's
`ssh-keygen -lf /etc/ssh/ssh_host_ed25519_key.pub`), not from the network alone:

```sh
ssh-keyscan -t ed25519 203.0.113.7 > keys/edge.known_hosts
ssh-keygen -lf keys/edge.known_hosts      # must equal the console's fingerprint
ssh -i keys/edge -o UserKnownHostsFile=keys/edge.known_hosts -o BatchMode=yes salmon@203.0.113.7 sudo -n true && echo ok
```

For a port other than 22 the known-hosts line is `[203.0.113.7]:PORT ...`
(`ssh-keyscan -p PORT` writes it that way), and the file's `edge.ssh.port` says the port.

## 2. Build from source

No release ships the tunnel yet (releases 1 and 2), and no image is published.

### 2.1 `salmon-tunnel`

It is in `salmon-ops-recipes-experimental`, which `cabal.project` leaves out. Use a project file
of your own (`cabal.perso.project` is gitignored):

```sh
cd ~/code/salmon && git switch master && git pull
cat > cabal.perso.project <<'EOF2'
packages: salmon-core salmon-ops salmon-ops-recipes salmon-ops-recipes-experimental
semaphore: True
EOF2
cabal build --project-file=cabal.perso.project exe:salmon-tunnel
cp "$(cabal list-bin --project-file=cabal.perso.project exe:salmon-tunnel)" ~/tunnel/bin/
cabal build exe:salmon-report && cp "$(cabal list-bin exe:salmon-report)" ~/tunnel/bin/   # the DNS preflight, default project
```

That project file is the one the module notes' builds use (the last `salmon-tunnel` built that way
is the binary the example file of section 3 was checked with).
**Run `config` with the copy in `~/tunnel/bin`.** The directive records the path of the binary
that ran `config` (`turnup.self`), and that is the file the turnup uploads to the edge.

### 2.2 microdns

The turnup uploads it (`edge.microdns_upload`), so nothing is installed by hand on the edge. Use
the commit every test used:

```sh
git clone https://github.com/lucasdicioccio/microdns.git ~/code/microdns
cd ~/code/microdns && git checkout 97d6c41
cabal build exe:microdns && cp "$(cabal list-bin exe:microdns)" ~/tunnel/bin/microdns
```

### 2.3 The kit

Two kits read the same `join.json` and key. This try uses the **Rust kit** as a plain process on
the laptop: it needs no root, no capability and no container. It accepts TCP on its tunnel
address and splices it to `127.0.0.1:PORT` in its own network namespace (here, the laptop's).

```sh
cd ~/code/salmon/rs && cargo build --release -p salmon-tunnel-kit
cp target/release/salmon-tunnel-kit ~/tunnel/bin/
```

The other two shapes, for later:

- **The kit image**, as a sidecar of an unchanged service container:
  `podman build -f salmon-tunnel-kit/docker/Dockerfile -t localhost/salmon-tunnel-kit rs/`
  (from `~/code/salmon`), then `rs/salmon-tunnel-kit/docker/compose.yaml`'s shape. It has never
  run under a compose tool.
- **The kernel kit**: `salmon-tunnel config kit-join` in a `NET_ADMIN` container sharing the
  service's namespace (`specs/self-hosted-tunnel.md` 7.11). It needs an image with
  `salmon-tunnel`, `wireguard-tools`, `nftables` and `iproute2`, and none is built.

## 3. The turnup file

`~/tunnel/tunnel.json`. An unknown key is refused at every level. Relative paths are from the
file's directory.

```json
{
  "name": "tun",
  "domain": "tun.example.com",
  "acme": {
    "directory": "https://acme-staging-v02.api.letsencrypt.org/",
    "email": "ops@example.com"
  },
  "edge": {
    "ssh": {
      "host": "203.0.113.7",
      "user": "salmon",
      "identity": "keys/edge",
      "known_hosts": "keys/edge.known_hosts"
    },
    "state_dir": "/etc/wireguard/salmon-tunnel-tun",
    "microdns_upload": "bin/microdns"
  },
  "peers": [
    {"name": "laptop", "kind": "kit", "address": "10.77.0.20",
     "routes": [{"name": "hello", "port": 8080}]}
  ]
}
```

- **`acme.directory` is a base URL ending in `/`, not the directory URL.** `acme-not-a-joke-0.2`
  appends `directory` to it, so the file's own default
  (`https://acme-v02.api.letsencrypt.org/directory`) would fetch `.../directorydirectory` and fail.
  Always set it: staging is `https://acme-staging-v02.api.letsencrypt.org/`, production
  `https://acme-v02.api.letsencrypt.org/`. (The tests used `https://acmeshim/` in front of
  pebble, which is why they never hit this.)
- Defaults written out by `config`: `subnet` `10.77.0.0/24`, `edge.address` `10.77.0.1`,
  `edge.wg_port` 51820, `edge.wg_iface` `wg-tun`, `kits_dir` `kits`, `hosts_dir` `hosts`,
  `keepalive_seconds` 25, `edge.microdns_web_port` 8053, ssh `port` 22.
- `"microdns_tcp": true` in `edge` makes microdns answer DNS over TCP too. It needs a microdns that knows
  `--dnsTcp`, newer than the commit of section 2.2; leave it out here.
- The route's `port` is the port the edge dials on the kit's tunnel address. The kit forwards it to
  `127.0.0.1:8080` on the laptop. Add `"local_port": N` to forward it to another local port.
- A route may say `"probe": true`. The turnup then ends by waiting for `https://hello.tun.example.com/`
  to answer below 500. Leave it off: the kit isn't running yet at the first `run up`, and a
  staging certificate fails the probe's TLS check.
- Not used in this try: `edge.endpoint_name` (kits dial a DNS name instead of the address, and
  follow it if the edge moves; keeping that record is your DNS's job), host peers and
  `hosts_signing_key` (section 9).

Check the file before touching anything:

```sh
cd ~/tunnel
bin/salmon-tunnel config --file tunnel.json > directive.json   # exit 0, or every refusal listed
bin/salmon-tunnel run tree < directive.json
```

Expected tree (ids and absolute paths shortened):

```
salmon-tunnel (…) tunnel tun for *.tun.example.com
  <- tunnel-edge-public-key
  <- tunnel-kit-join
tunnel-edge-public-key (…) tunnel tun's edge public key, read back into ~/tunnel/kits/edge.pub
  <- deferred
deferred (…) tunnel tun's edge directive, over ssh to salmon@203.0.113.7
  <- tunnel-kit-public-key
tunnel-kit-public-key (…) kit laptop's public key at ~/tunnel/kits/laptop/public.key
  <- tunnel-kit-private-key
tunnel-kit-private-key (…) kit laptop's private key at ~/tunnel/kits/laptop/private.key
tunnel-kit-join (…) kit laptop's join.json at ~/tunnel/kits/laptop/join.json
  <- tunnel-edge-public-key
```

`directive.json` holds no secret, only paths, names, addresses and public keys.

## 4. Preflight

```sh
# the delegation, as the parent's servers hand it out; ns.tun.example.com expected
bin/salmon-report config --domain tun.example.com --ns ns.tun.example.com --caa letsencrypt.org \
  | bin/salmon-report run report
dig +short NS tun.example.com @"$(dig +short NS example.com | head -1)"
```

Before the edge is up, the "does each expected server hold the zone" probe fails, because nothing
answers on the edge yet. After step 5 it may still report that the servers disagree on NS and
SOA: microdns serves neither (1.2), so read that line as expected, not as a broken delegation.
The delegation line and the CAA line ("may letsencrypt.org issue for `tun.example.com` and
`*.tun.example.com`") are what matter here.

## 5. Turn the edge up (staging certificate)

```sh
cd ~/tunnel
bin/salmon-tunnel config --file tunnel.json > directive.json
bin/salmon-tunnel run up < directive.json
```

What one pass does, in order (the same order as `Test.TunnelTurnupSshSpec`, about 6 s against
containers; expect a minute or more here, with the uploads and a real ACME order):

1. Makes the kit's key pair: `kits/laptop/private.key` (0600, never overwritten) and `public.key`.
2. Over ssh: makes `~/tmp`, uploads `salmon-tunnel` and `microdns` there with rsync, and runs
   `sudo tmp/salmon-tunnel run up` with the edge directive on its standard input. On the edge:
   the WireGuard interface `wg-tun` (`10.77.0.1/24`, udp/51820, the kit's public key as its one
   peer), the nft tables `tunnel_tun` and `mesh_wg-tun`, microdns installed under
   `STATE_DIR/bin/microdns` and run by `salmon-microdns.service`, the wildcard `*.tun.example.com`
   ordered over DNS-01 through microdns, nginx with the route table, and the tending unit
   `salmon-tunnel-tun.service` (`run serve` on the same directive: it brings the interface back
   after a reboot and renews the certificate 14 days before expiry).
3. Reads the edge's public key back over ssh into `kits/edge.pub`.
4. Writes `kits/laptop/join.json`: endpoint `203.0.113.7:51820`, the edge's public key, address
   `10.77.0.20`, subnet, keepalive 25, ports `[8080]`. No secret is in it.

A second `run up` must succeed and change nothing (microdns keeps its PID, the kit keeps its
session: part 12, below).

**Checks**, in the order things are built:

```sh
E='ssh -i keys/edge -o UserKnownHostsFile=keys/edge.known_hosts salmon@203.0.113.7'
$E sudo wg show wg-tun                     # listening port 51820, one peer (the kit's public key), no handshake yet
$E systemctl is-active salmon-microdns.service nginx.service salmon-tunnel-tun.service   # active x3
dig +norecurse @203.0.113.7 hello.tun.example.com A    # aa flag, 203.0.113.7
dig hello.tun.example.com A                            # the same through your resolver (the delegation works)
echo | openssl s_client -connect 203.0.113.7:443 -servername hello.tun.example.com 2>/dev/null \
  | openssl x509 -noout -subject -issuer -ext subjectAltName -dates
#   SAN DNS:*.tun.example.com; issuer: Let's Encrypt's staging CA ("(STAGING)" in its name)
curl -k -sS -o /dev/null -w '%{http_code}\n' https://nonexistent.tun.example.com/  # 404 (the default server)
```

**Reading a failed pass.** The report names each node's outcome. A failed node blocks what stands
on it, so look at the first `Failed` one, not at the `Blocked` ones after it.

| Failed node / message | Likely cause |
|---|---|
| `deferred` with ssh's `Host key verification failed` or `REMOTE HOST IDENTIFICATION HAS CHANGED` | `keys/edge.known_hosts` doesn't pin the VPS's key. Nothing was uploaded (part 7, step 0). The kit's key pair *was* made, and later passes reuse it. |
| `deferred`, `Permission denied (publickey)` or `sudo: a password is required` | the key isn't in `authorized_keys`, or sudo isn't passwordless (1.1) |
| a GLIBC error from `tmp/salmon-tunnel` or microdns | built against a newer glibc than the VPS has (1.1) |
| the port-53 check, naming `systemd-resolved` or another process | the stub still holds UDP 53 (1.1) |
| the ACME node, `acme directory` | `acme.directory` isn't a base URL ending in `/` (section 3), or the VPS can't reach Let's Encrypt |
| the ACME node, `could not read authorization` | Let's Encrypt offered a challenge type without a `token` (pebble 2.10.3's `dns-persist-01` did this). `acme-not-a-joke-0.2` can't read such an authorization. Not salmon's to fix in the file: report it. |
| the ACME node, `No TXT records found` / `Correct value not found for DNS challenge` | Let's Encrypt didn't reach microdns: udp/53 closed at the provider, the delegation or glue wrong or not propagated (step 4's report), or the SOA question of 1.2 |
| `tunnel-edge-public-key` | ssh worked for the call but not for the read-back. Rerun: it's skipped once `kits/edge.pub` holds a key. |

On the edge, `sudo journalctl -u salmon-tunnel-tun.service -u salmon-microdns.service -u nginx.service`
shows the loop and the services. The loop's journal is chatty: directory nodes re-apply on a delay
ladder and each logs `Eval`/`Done`. That's expected.

## 6. Start the kit and the service

On the laptop, a service listening on loopback only, then the kit:

```sh
mkdir -p ~/tunnel/www && echo 'hello through the tunnel' > ~/tunnel/www/index.html
python3 -m http.server 8080 --bind 127.0.0.1 --directory ~/tunnel/www &
cd ~/tunnel
bin/salmon-tunnel-kit --config kits/laptop/join.json --key-file kits/laptop/private.key --check
#   edge 203.0.113.7:51820, tunnel address 10.77.0.20, ports 8080 to 127.0.0.1, keepalive 25s, public key …
bin/salmon-tunnel-kit --config kits/laptop/join.json --key-file kits/laptop/private.key
#   salmon-tunnel-kit: started: edge 203.0.113.7:51820, tunnel address 10.77.0.20, …
#   every 60 s: salmon-tunnel-kit: edge 203.0.113.7:51820 handshake Ns ago; connections open … accepted … refused …
```

The public key in `--check`'s line must be `kits/laptop/public.key`. The kit never prints the
private key. It dials out over UDP to the edge, so the laptop needs no open port and may be behind
a NAT. The keepalive keeps the NAT's mapping open.

**Checks:**

```sh
$E sudo wg show wg-tun latest-handshakes     # the kit's key, a recent timestamp (not 0)
$E curl -sS -m 5 http://10.77.0.20:8080/     # the page, from the edge over the tunnel
curl -k https://hello.tun.example.com/       # the page, through nginx (-k: staging certificate)
```

| Symptom | Likely cause |
|---|---|
| no handshake, the kit's line says `handshake none yet` | udp/51820 closed at the provider; a wrong `edge.pub` (the VPS was rebuilt: section 10); the kit's key not the edge's peer (`wg show` lists another key: rerun `run up`) |
| handshake, but `curl` gets 502 | nothing on `127.0.0.1:8080` on the laptop. The kit logs `port 8080: nothing answers on 127.0.0.1:8080 …, connection reset`. |
| handshake, `curl` gets 404 | the name isn't a route in the file (nginx's default server answers 404 for an unknown name) |
| `curl` can't resolve the name | DNS (step 5's `dig` lines) |

## 7. Switch to a production certificate

The certificate node's check is "not expiring within 14 days". It doesn't look at the issuer, so
changing `acme.directory` alone **won't** replace a valid staging certificate. Use a `run down`
followed by a `run up`. The down renames the certificate aside and keeps the WireGuard key and the
ACME account, so nothing the kit holds changes (parts 6 and 7 of the turnup tests: the up after
the down brought the edge back on its kept key, the kit untouched):

```sh
# edit tunnel.json: "directory": "https://acme-v02.api.letsencrypt.org/"
bin/salmon-tunnel config --file tunnel.json > directive.json
bin/salmon-tunnel run down < directive.json
bin/salmon-tunnel run up < directive.json
curl https://hello.tun.example.com/          # no -k: a production certificate
```

The down deletes the interface, so the kit's session goes with it. Expect the page back **up to
about three minutes** after the up (section 11). Production has rate limits (duplicate
certificates per week), so get everything right on staging first.

## 8. Reboot and re-apply (optional, but cheap)

- `$E sudo reboot`, then wait. `salmon-tunnel-tun.service` re-creates the interface, the nft
  tables, microdns and nginx. The page comes back without a `run up`. (Tested on a container
  restart, not on a real reboot.)
- `run up` again on a running edge: the interface and every session are kept, and the page is
  served at once with no wait (part 12, `Test.TunnelTurnupSshSpec`, PR
  https://github.com/lucasdicioccio/salmon/pull/332, not merged yet). Only a `run down`
  followed by a `run up` costs idle kits their outage.

## 9. Revoke and re-admit

Remove the peer from `peers` (or the whole kit), then:

```sh
bin/salmon-tunnel config --file tunnel.json > directive.json && bin/salmon-tunnel run up < directive.json
$E sudo wg show wg-tun peers                 # empty
dig +norecurse @203.0.113.7 hello.tun.example.com A   # NOERROR, no answer
curl -sS -o /dev/null -w '%{http_code}\n' https://hello.tun.example.com/   # 404, or no address
```

The kit keeps running and logs nothing unusual: a revoked kit can't tell a revoke from an outage,
and doesn't need to. Its files on the laptop stay. Put the peer back and `run up` again, and the
kit handshakes again within one keepalive with nothing done on its side (the kernel kit's re-admission, 7.20:
1 s). There is no server-side token: revoking means leaving the file.

Rotating a kit's key: `bin/salmon-tunnel config kit-rotate --file tunnel.json --peer laptop | bin/salmon-tunnel run up`,
then the turnup's `run up` (the edge swaps the peer), then restart the kit. It is cut off in
between. A new kit later: add the peer, then `config kit-issue --file tunnel.json --peer NAME | run up`
(or the whole turnup's `run up`, which issues it too).

## 10. Teardown

```sh
bin/salmon-tunnel config --file tunnel.json > directive.json && bin/salmon-tunnel run down < directive.json
```

It uploads the binary again and runs the edge directive's `run down` there. It reads every kit's
`public.key` first and refuses, before any ssh, if one is missing. Then stop the kit (Ctrl-C; it logs
`signal …, stopping` with its counters) and the service.

**Gone from the edge:** the peers, the `wg-tun` interface and the `tunnel_tun` table (each only
if it carries the marker `salmon:tunnel:tun` that salmon's `up` set; one without it is left and
reported), the zone, nginx's route table, the installed `STATE_DIR/bin/microdns`, and the tending
unit and its binary copy. `salmon-microdns.service` and `nginx.service` are stopped and disabled.

**Left on the edge, on purpose:**

- `STATE_DIR/wireguard/private.key`, the edge's identity. Every `join.json` names its public key,
  so a later `run up` serves the same kits with nothing reissued.
- `STATE_DIR/acme/account/account.jwk`, the ACME account.
- `STATE_DIR/microdns/` with its HMAC secret (its certificate is removed), and the certificate and
  key renamed aside under `STATE_DIR/acme/`.
- every package, the nft table `inet mesh_wg-tun` (no `down`), the uploads `~/tmp/salmon-tunnel`
  and `~/tmp/microdns`, and your `resolved.conf.d/no-stub.conf`.

**Left on the laptop:** `kits/laptop/{private.key,public.key,join.json}`, `kits/edge.pub`, and `hosts/`
if the turnup made it (no host peer here). Every file the turnup writes is kept.

To wipe the edge completely, by hand (salmon won't do this, and it **destroys the edge's key**:
every issued `join.json` becomes useless):

```sh
$E 'sudo rm -rf /etc/wireguard/salmon-tunnel-tun ~/tmp/salmon-tunnel ~/tmp/microdns; sudo nft delete table inet mesh_wg-tun'
rm ~/tunnel/kits/edge.pub   # the read-back is skipped while this file holds a key: remove it whenever the edge's key changes
```

Then remove the delegation (NS and glue) at the parent, or the name keeps pointing at the
address. Deleting the VPS itself is done at the provider.

## 11. Known limits

- **An idle kit after an edge `run down` + `run up` is unreachable for about two minutes**
  (accepted by the owner). The down deletes the interface. A kit with no traffic of its own comes
  back when WireGuard rekeys. The kernel kit takes up to about 120 s plus one keepalive after its
  last handshake (measured: 122 s). The Rust kit takes up to about 180 s plus one keepalive
  (measured: 185 s), because boringtun drops a session at 180 s rather than rekeying on a
  keepalive. A kit that sends data comes back within seconds. A `run up` without a down costs
  nothing (part 12).
- **A kit with `keepalive_seconds: 0` doesn't come back by itself** after an edge down/up. It
  returns about 2 s after it next sends something. The Rust kit sends nothing of its own, so with
  keepalive 0 it never comes back after a long outage until restarted. Keep the default 25.
- **A long edge outage** (more than about 270 s since the Rust kit's last handshake) used to leave
  the Rust kit dead until restarted. Fixed on `master` (part 11): it now handshakes again once per
  keepalive. Build the kit from current `master`.
- **No IPv6 inside the tunnel.** The tunnel subnet, both kits and the kernel kit's loopback DNAT
  are IPv4 only. The edge's endpoint may be IPv6 for the Rust kit, which re-resolves a name.
  nginx listens on IPv4 and IPv6, but the zone has `A` records only, so clients come in over IPv4.
- **A host following its document refuses a registry URL that carries a password**
  (`host-follow --registry https://user:secret@…` is refused at `config`, because the unit's
  `ExecStart=` and the journal would show it). Keep the credential on the host (a git credential
  helper or `~/.netrc`). Not used in this try (no host peer).
- One identifier per certificate: the wildcard only, never the apex itself (microdns keeps one
  dynamic TXT per name). `https://tun.example.com/` is not served.
- The tunnel's route names are in the file. No self-enrolment.

## 12. Record what happened

Whatever the outcome, write down what ran and what it did. Times matter for the limits above:
the pass's duration, how long the first certificate took, and the kit's return after step 7.
Do this the way the module notes record a Layer 2 run ("`SreBox.TunnelTurnup` and
`salmon-tunnel`"), with placeholders instead of the real domain and address.
