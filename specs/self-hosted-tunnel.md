# Self-hosted tunnel: WireGuard edge, wildcard HTTPS, a turnup binary, a container join kit

Status: **design only**. Nothing in this document is implemented. It surveys what salmon already
has, says what is new, and splits the work into features (last section). Owner request
(projectz feature `adf165d9`), 2026-12-11.

## 1. What is asked

A self-hosted equivalent of a Cloudflare Tunnel, built from salmon:

- A **public edge** machine: any box reachable over ssh, or a small GCP VM made for the purpose.
- A **WireGuard tunnel** from the edge to the hosts or containers that run the services. The
  service side dials out; nothing on it needs a public address or an open inbound port.
- A **reverse proxy on the edge** terminating HTTPS for a wildcard domain (`*.tun.example.com`)
  and forwarding each name over the tunnel to one backend.
- **DNS on microdns** running on the edge, authoritative for the tunnel's subdomain, which also
  answers the ACME DNS-01 challenge for the wildcard certificate. The operator's own DNS work is
  minimal: delegate the subdomain, and (optionally, recommended) add CAA records.
- A **salmon binary** (`seed → directive → ops`, the `salmon-apps/src/Migrator.hs` /
  `salmon-apps/src/Cloudrun.hs` shape) that prepares all of the above from one file.
- A **join kit**: a small binary plus a key, handed to a Docker image, so that the container joins
  the tunnel and its service is served behind the proxy.

## 2. Overview

```
             operator's DNS (parent zone example.com)
               tun.example.com.      NS  ns.tun.example.com.
               ns.tun.example.com.   A   <edge public IPv4>      (glue)
               example.com.          CAA 0 issue "letsencrypt.org"   (recommended)
                                │
   browser ── https://blog.tun.example.com ──┐
                                             ▼
   ┌─────────────────────────── edge (public IPv4) ───────────────────────────┐
   │ microdns  :53 udp/tcp   zone tun.example.com: SOA, NS, apex A,            │
   │                         *.tun A <edge>, _acme-challenge TXT (dynamic)     │
   │           web API on 127.0.0.1 only (HMAC-signed TXT posts)              │
   │ ACME client (salmon node) → wildcard cert *.tun.example.com              │
   │ reverse proxy :443 (and :80 → redirect)  route table: name → tunnel addr │
   │ wg0 10.77.0.1/24, listens on udp/51820, hub; no forwarding between spokes │
   └──────────────────────────────────▲────────────────────▲──────────────────┘
                                      │ WireGuard (spoke dials out, keepalive)
                    ┌─────────────────┘                    └──────────────┐
         host spoke (salmon-managed)                   container spoke (join kit)
         kernel WireGuard via WireGuardMesh            userspace WireGuard in the kit;
         10.77.0.10, service on :8080                  10.77.0.20; forwards tunnel tcp:8080
                                                       to 127.0.0.1:8080 in its netns
```

The edge is a **hub**: every spoke has the edge as its only peer, and the edge has every spoke as
a peer with a `/32` allowed-ip. The edge does not forward between spokes, so a spoke cannot reach
another spoke. The proxy opens connections *to* spokes; spokes open nothing to the edge except the
WireGuard session itself.

## 3. What exists, and what each piece reuses

| Need | Exists | Where | Gap |
|---|---|---|---|
| WireGuard interface, peers, keys | yes | `Nodes/WireGuard.hs`: `iface` (idempotent, `check`ed), `peerWith` (`PeerKeyValue`/`PeerKeyFile`, `check` from `wg show dump`, `down` removes the peer), `privateKey`/`publicKey` (generated once, kept) | the interface does not survive a reboot (documented in `iface`); no "remove peers that are not declared" node |
| Hub/spoke topology, policies, nft input chain | yes | `SreBox.WireGuardMesh`: `MeshSeed` → pure `genHost` → `hostOp`; peers without an endpoint dial out with keepalive; declared addresses, `validate` collects refusals; `hostDocument` for pull mode | `specs/wireguard-mesh.md` is referenced by the module and by CLAUDE.md but **is not in the tree**; no binary; no Layer 2/3 test |
| Roaming / NAT-bound peers through a control plane | yes, Layer 0 | `Nodes/Netbird.hs` (enrolment with a setup-key *file*, redaction of the key from error text), `SreBox.NetbirdControlPlane` (experimental) | an alternative, not the design here (section 9, Q6) |
| microdns server | yes | `SreBox.MicroDNS`: builds microdns from git (`CabalBuilding.microDNS`), uploads binary, self-signed cert, HMAC secret, zone file; systemd unit `systemdServiceWatchingKeyed` (restart on cert/key/secret change, keyed) | zone contents are free text; wildcard A, CAA answers and several TXT values on one name are **not verified** in microdns (Q3); the web API binds where its flags say (not checked for a loopback-only option) |
| ACME DNS-01 against microdns | yes, experimental package | `Nodes/Acme.hs` (`acmeAccount`, `acmeChallenge_dns01`, `check = checkCertNotExpiringSoon`), `SreBox.CertSigning.acmeSign` (posts the TXT through `microdns_cfg_postTxt`) | lives in `salmon-ops-recipes-experimental` (pulls `acme-not-a-joke`), not in the default package set; orders **one** identifier; a `*.` identifier has not been tried (Q2); the concrete `postTxt` is in the author's personal apps, not tracked |
| Reverse proxy | partly | `Nodes/Nginx.hs`: one `server{}` per name, HTTP upstreams, `restartService`; `Nodes/Haproxy.hs` (TCP, Patroni-shaped) | nginx renders no TLS listener, no wildcard, no websocket headers, no default server; one file per vhost (a dropped route's file stays); no reload on certificate change |
| Ssh-reachable box: upload self, run a directive there | yes | `Self.uploadAndCallSelfAsSudo` (as `MicroDNS.setupDNS` uses it), `RemoteFile.remoteFile`, `SecretDelivery.uploadSecretFile` | none |
| A GCP VM from an image, reachable over ssh | yes, Layer 0 + toy | `SreBox.Gcp.VmProvision` (`provisionedVmReadingHost` reads a reserved address), `Compute.address`, `Compute.firewallRule`, `Compute.gceInstance` (boot disk by image or family) | none for the shape; a live run is owed as for the rest of GCP |
| Reading a value produced during the pass | yes | `Nodes/Deferred.hs` (`deferred`) | none |
| One JSON file → turnup binary | yes, as a pattern | `salmon-apps/src/Cloudrun.hs`: unknown key refused, `turnupProblems` collects refusals, kept nodes on `down` | none (copy the pattern) |
| Containers as systemd services | yes | `Nodes/Podman/Quadlet.hs` (`quadletContainer`, keyed watch of files, binds) | no pod / shared-netns helper for a sidecar (section 7.4) |
| DNS preflight | partly | `salmon-report --domain D --ns S` (delegation probe) | no CAA probe |
| Waiting for a URL to answer | yes | `Nodes/Readiness.hs` | none |

New: the edge recipe, the turnup binary, the join kit binary, a peer-set prune node, nginx TLS
rendering, and whatever microdns lacks.

## 4. The edge

### 4.1 Turning it up

The turnup binary runs on the **control machine** (the operator's laptop or CI). It reaches the
edge one of two ways, chosen by the turnup file:

- **`edge.ssh`**: an existing box. Host, port, user, identity file and known-hosts file (paths).
  The binary uploads itself and runs the edge directive there, under sudo, exactly as
  `SreBox.MicroDNS.setupDNS` does with `Self.uploadAndCallSelfAsSudo`.
- **`edge.gcp`**: a VM made for the purpose. `SreBox.Gcp.VmProvision.provisionedVmReadingHost`
  with: a reserved **static** external address (`Compute.address`; the delegation's glue record
  points at it, so it must outlive the VM), firewall rules for udp/51820 (WireGuard), udp+tcp/53
  (DNS), tcp/443 and tcp/80, an instance from an image or image family, the ssh CA start-up
  script. The hand-off then runs the same edge directive as the ssh case.

Everything below runs **on the edge**, as one directive.

### 4.2 WireGuard hub

- The edge's private key is generated **on the edge** (`WG.privateKey`), kept, never sent. Its
  public key is read back once and written into every spoke's configuration (it is not a secret).
  Regenerating it would cut every spoke, so `down` keeps it (as `keptNode` in `Cloudrun.hs`).
- `WG.iface` for `wg0` with the hub address, and one `WG.peerWith (PeerKeyValue pub)` per spoke
  with allowed-ips `<spoke>/32` and no endpoint (spokes dial in).
- The nft input chain on `wg0` comes from `WireGuardMesh`'s generator: established/related, then
  nothing from spokes to the edge (the proxy initiates; replies ride on established), then drop.
  No `RouterDecl`, so the edge does not forward and spokes are isolated from one another.
- **New: a prune node** (`WG.peersExactly`, name to be chosen): its `check` lists peers in
  `wg show wg0 dump` that are not declared and answers `Failure` naming how many (never the keys'
  bytes in a reason beyond the public key, which is public); its `up` runs `wg set wg0 peer K
  remove` for each. Without it, revoking a kit under plain `run up` leaves the peer on the
  interface, because a node dropped from a declaration is only taken down by `run serve`'s
  ledger or an explicit `run down` of the old directive. This takes over the interface's whole
  peer set, so the interface must be dedicated to the tunnel: the turnup refuses a name it does
  not own (identity, section 8). `wg syncconf` is the obvious set verb but whether a peers-only
  file leaves the interface's private key alone was not checked; the prune node avoids the
  question.
- **Reboot.** `WG.iface` does not survive a reboot. Two options (Q5): run the edge's directive
  under `run serve` from a systemd unit (the tending loop re-creates the interface from `check`,
  and also renews the certificate, section 4.4), or a new `systemd-networkd` netdev node. The
  first reuses what exists and gives renewal for free; the recommendation is that.

### 4.3 DNS on microdns

- `SreBox.MicroDNS` installs microdns on the edge, authoritative for `tun.example.com`. The
  zone, rendered by the turnup from the file: SOA, `NS ns.tun.example.com.`, `ns` A and apex A to
  the edge's address, `*.tun.example.com. A <edge>`. With `edge.gcp` the address is only known
  once reserved, so the zone node sits in a `Deferred` sub-graph reading `Compute.readAddress`
  (as `provisionedVmReadingHost` does for the ssh host).
- The HMAC secret and microdns's self-signed cert are generated **on the edge** when the ACME
  client runs there (4.4): nothing needs to leave the box. Today `setupDNS` generates them on the
  control machine and rsyncs them up; the edge recipe needs a variant, or `setupDNS` grows an
  option that defaults to today's behaviour (convention: do not change what existing
  declarations render).
- The web API should listen on loopback only. Whether microdns has a bind-address flag was not
  checked (Q3); if not, the nft input chain on the public interface drops the web port.
- Port 53: Ubuntu images run `systemd-resolved`'s stub on `127.0.0.53:53`. microdns binding
  `0.0.0.0:53` collides with it. The edge recipe either binds microdns to the public address or
  declares a precondition node that refuses (with the reason) rather than disabling resolved.

### 4.4 The wildcard certificate

- `Acme.acmeAccount` and `Acme.acmeChallenge_dns01` **on the edge**, posting the TXT to
  microdns on loopback. The TLS key and the ACME account key are made on the edge and never leave
  it. The DNS-01 name for `*.tun.example.com` is `_acme-challenge.tun.example.com`, inside the
  zone microdns serves.
- The certificate is the wildcard only (`*.tun.example.com`). Adding the apex as a second name
  means two TXT values on one name at once; that needs microdns to hold both (Q3), so v1 leaves
  the apex out.
- Renewal: `acmeChallenge_dns01`'s `check` is `checkCertNotExpiringSoon`, so the edge's tending
  loop renews. The proxy must then **reload**: both `SreBox.MicroDNS` and
  `SreBox.KitchenSinkMultiSites` shipped exactly this defect (renewed cert on disk, old one
  served) before their units watched the files (module notes, "`SreBox.MicroDNS` (self-signed
  cert lifetime and restarts)"). The proxy's unit watches cert and key, keyed
  (`systemdServiceWatchingKeyed`), since the key must not have a plain digest in a world-readable
  unit.
- Packaging: the ACME builtin is in the experimental package. Either the turnup binary lives
  there (built only through `cabal.perso.project`), or `Nodes/Acme.hs` moves into the default
  set. The module notes say `acme-not-a-joke ^>=0.2` resolves from Hackage with a `filepath`
  bound that admits 1.5; whether that is enough to move it was not tried (Q2).

### 4.5 The reverse proxy

Recommendation: **nginx**, extended (Q1 lists the alternatives).

- One rendered file holding the whole route table (not one file per route): a route removed from
  the turnup file disappears under plain `run up`, the same set semantics as the prune node.
- A `listen 443 ssl` default server with the wildcard certificate that answers 404 for an
  unknown name; one `server{}` per route `NAME.tun.example.com` with `proxy_pass
  http://<spoke addr>:<port>`, `Host`/`X-Forwarded-*` as today, plus the `Upgrade`/`Connection`
  headers for websockets; port 80 redirects to 443.
- This is a new renderer beside `Nginx.renderVHost`, or options on it that default to rendering
  nothing new: existing `Nginx` callers must render byte-for-byte what they render today.
- The upstream leg is plain HTTP inside WireGuard. A service that wants end-to-end TLS is the
  HAProxy SNI-passthrough option of Q1, not v1.

## 5. The turnup binary: `salmon-tunnel`

Same protocol as every salmon binary (`CommandLine.execCommandOrSeed`):

```sh
salmon-tunnel config --file tunnel.json | salmon-tunnel run tree
salmon-tunnel config --file tunnel.json | salmon-tunnel run up
salmon-tunnel config kit-issue --file tunnel.json --peer blog | salmon-tunnel run up
salmon-tunnel config kit-rotate --file tunnel.json --peer blog | salmon-tunnel run up
```

### 5.1 The file

JSON, parsed by hand like `Cloudrun.hs`: **an unknown key is refused**, and a `*Problems`
function collects every refusal before anything runs. Sketch:

```json
{
  "name": "tun",
  "domain": "tun.example.com",
  "acme": {"directory": "https://acme-v02.api.letsencrypt.org/directory", "email": "ops@example.com"},
  "edge": {
    "ssh": {"host": "203.0.113.7", "port": 22, "user": "admin",
            "identity": "keys/edge", "known_hosts": "keys/edge.known_hosts"},
    "wg_port": 51820,
    "address": "10.77.0.1"
  },
  "subnet": "10.77.0.0/24",
  "kits_dir": "kits",
  "peers": [
    {"name": "nas",  "kind": "host", "address": "10.77.0.10", "public_key": "base64...",
     "routes": [{"name": "photos", "port": 2342}]},
    {"name": "blog", "kind": "kit",  "address": "10.77.0.20",
     "routes": [{"name": "blog", "port": 8080}]}
  ]
}
```

`edge.gcp` replaces `edge.ssh` with `project`, `zone`, `machine_type`, `image` or
`image_family`, `address_name`, `network`. Refusals include: a peer address outside the subnet
or equal to another's (`WireGuardMesh.validate` already does the address ones), a route name that
is not a single DNS label, two routes with one name, a route on a peer with no address, a `kit`
peer with an inline `public_key` (its key is issued, 5.3), a `host` peer without one.

### 5.2 The directive and the graph

The directive is the file with defaults written out. `run up` on the control machine:

1. (gcp) the address, firewall rules and instance, as 4.1.
2. For each `kit` peer, the local key pair under `kits_dir/<peer>/` (5.3), if not there yet.
3. The edge call: a `Deferred` node that reads the kits' public key files and the edge address
   at `up` time, builds the edge directive with every public key inline, uploads the binary and
   runs it there. Public keys are not secrets; they may be in the directive and its argv.
4. For each `host` peer, its spoke configuration (section 6).
5. For each route, a `Readiness` probe of `https://NAME.tun.example.com/` from the control
   machine, last, so `run up` ends with "it answers" or says which name does not. (Optional per
   route: a spoke that is not running yet would otherwise fail the pass.)

`run down` removes the routes, the proxy configuration and the peers. It **keeps** the edge's
WireGuard private key, the static address, the ACME account, and the kits' keys, and says so in
`notes` (the `keptNode` pattern): the delegation and every issued kit point at them.

### 5.3 Issuing, rotating and revoking a kit key

- **Issue** (`kit-issue`): `WG.privateKey` writes `kits_dir/<peer>/private.key` (0600) on the
  control machine, `WG.publicKey` writes `public.key`, and a non-secret `join.json` is written
  beside them: edge endpoint (`host:port`), edge public key, the peer's tunnel address, the
  subnet's prefix, the keepalive, and the ports to forward. `join.json` holds no secret, so its
  full contents may be in `notes`; `private.key` is in nothing but itself.
- **Hand-off to the container** is the operator's: mount `private.key` as a file (a Docker or
  podman secret, a read-only bind). The kit takes `--key-file PATH`, never the key as a value or
  an environment variable: `docker inspect` prints the environment.
- **Revoke**: remove the peer from the file and `run up`. The edge's prune node removes the
  WireGuard peer and the route table loses its routes. No server-side token exists to revoke.
- **Rotate** (`kit-rotate`): moves `private.key` aside under a timestamped name, issues a new
  pair; the next `run up` replaces the edge's peer (the old public key is pruned, the new one
  added). The container must be restarted with the new key; between the two it is cut off.
- A stolen kit key lets its holder stand in for **that one backend**: receive the proxied
  requests for that peer's routes. It reaches nothing else: the edge accepts nothing from spokes
  and forwards nothing between them.

## 6. Host spokes (salmon-managed machines)

A host spoke is a `WireGuardMesh` peer: the turnup builds a `MeshSeed` with the edge (endpoint)
and every host peer (no endpoint, keepalive), one policy `edge → host` on the routes' TCP ports,
no router. `genHost` gives each host's `HostSpec`; `hostOp` applies it. Delivery is the
operator's choice: over ssh like the edge (the file then needs ssh details per host), or
`hostDocument` for pull mode (the host already runs `serve --follow`). Each host generates its own
private key, as `WireGuardMesh` already does, and its public key goes in the file. Nothing new
here beyond the turnup's translation, and the missing `specs/wireguard-mesh.md` should be written
or its references removed.

## 7. The join kit

### 7.1 What it is

A small static binary, `salmon-tunnel-kit`, that:

1. reads `join.json` and the private key file;
2. runs WireGuard **in user space** with a user-space TCP/IP stack, so it needs no
   `CAP_NET_ADMIN`, no `/dev/net/tun`, no kernel module: it runs in an unprivileged container;
3. accepts TCP connections arriving through the tunnel on the declared ports and splices each to
   `127.0.0.1:<port>` in its own network namespace;
4. logs connection counts and handshake age, never the key, never `join.json`'s path contents
   beyond the edge endpoint.

It is not a salmon binary: it runs no graph and has no `up`/`down`. It is configured by salmon
(`kit-issue`) and its peer lives in salmon's edge declaration.

### 7.2 Language (Q4)

Haskell has no user-space WireGuard. The two mature user-space stacks are wireguard-go with its
`tun/netstack` package (gVisor's stack; what several Go tools use for exactly this) and Rust's
boringtun with a user-space stack such as smoltcp. A Rust kit could live in `rs/` beside
`salmon-serve-client` (outside every default build already); a Go kit would be the repository's
first Go. Recommendation: Go with wireguard-go netstack for v1, because that combination is the
one most used in production for "accept inbound TCP on a user-space WireGuard address"; the
Rust route needs that inbound path verified first. Not tried either way.

A host that grants `NET_ADMIN` can skip the kit and use kernel WireGuard through
`WireGuardMesh` like a host spoke.

### 7.3 Docker usage

Two shapes, both supported because the kit only ever dials `127.0.0.1`:

- **Wrapper**: the image's entrypoint is `salmon-tunnel-kit --config /run/tunnel/join.json
  --key-file /run/secrets/tunnel.key -- <the service's command>`; the kit starts the service as
  its child (stdin from `/dev/null`) and exits when it exits.
- **Sidecar**: an unmodified service image, and the kit in its own container sharing the
  service's network namespace (`network_mode: service:app` in compose, a pod or
  `Network=container:` with podman).

The sidecar needs no image change, so it is the documented default.

### 7.4 Under salmon (podman hosts)

A small recipe: `quadletContainer` for the service and one for the kit sharing its network, the
key placed by `SecretDelivery` (or already on the host) and bound read-only, the kit's quadlet
**watching** the key and `join.json` keyed (`Quadlet`'s keyed watch exists), so a rotated key
restarts the kit. Needs a shared-netns option on `Quadlet.Container` that renders nothing when
unset.

## 8. Conventions, point by point

- **Secrets.** The secrets are: the edge's WireGuard private key, microdns's HMAC secret and TLS
  key, the ACME account key and the certificate's key (all made on the edge and kept there), and
  each kit's private key (made on the control machine, handed to a container by the operator).
  None is in the file, the directive, `help`, `notes`, argv, a report or failure text, nor is a
  digest of any: where a fingerprint is needed (a unit or quadlet watching a key) it is the keyed
  one. Each is read at `up`/`check` time. The kit takes a key *file*. The kit-issue node's
  `notes` carry the public key only.
- **Idempotent `up`.** Interface: `ip address replace`, link added only if absent (existing).
  Peers: `wg set` (a set verb). Prune: removes only undeclared peers, so a second run removes
  nothing. Route table and zone: whole-file `filecontents`. Keys: generated only if absent.
  Certificate: `check` skips a certificate that is not expiring.
- **Identity guards.** The edge takes over an interface, a zone file, an nginx site file and a
  microdns unit that it names; before the prune node or a `down` acts on an interface, it must be
  one salmon made: the interface name is tunnel-specific (`wg-<name>` by default), and the prune
  node refuses an interface whose listen port or address is not the declared one rather than
  emptying someone else's peer set. A GCP delete is guarded by the ownership label, as elsewhere
  in `Nodes/Gcp/`; the static address is kept, not deleted. A kit key that already exists is
  never overwritten by `kit-issue` (rotation is a separate seed that moves it aside).
- **No child inherits stdin.** The binary's processes go through `Binary`
  (`execDetached`/`detachedStdin`); gcloud with `--quiet`. The kit's wrapper mode gives its child
  `/dev/null`.
- **Do not change what existing declarations render.** New options on `Nginx`, `MicroDNS.setupDNS`
  and `Quadlet.Container` default to rendering nothing, pinned in their specs.
- **Nothing decides a machine is dead.** The edge does not health-check spokes out of the route
  table; nginx answers 502 for a spoke that is down, and the operator removes a peer on purpose.

## 9. Open questions for the owner

1. **Which reverse proxy?** nginx (extend `Nodes/Nginx.hs`; recommended), kitchen-sink (the
   author's own, already serving multi-site TLS from ACME certs, but in the experimental
   package), Caddy (its own ACME would compete with salmon's and needs a microdns DNS plugin), or
   HAProxy in SNI passthrough (TLS ends at the spoke, which then needs the certificate: weaker).
2. **Where does the binary live, and does ACME move?** The ACME builtin is experimental. Keep
   `salmon-tunnel` in the experimental/personal build, or promote `Nodes/Acme.hs` (and
   `acme-not-a-joke`) into the default set? And has a wildcard identifier been ordered through
   `acme-not-a-joke` before?
3. **microdns's capabilities.** Wildcard A records, a CAA answer (or a clean empty answer: a CA
   looking up CAA for `x.tun.example.com` asks microdns before the parent, and a SERVFAIL there
   blocks issuance), two TXT values on one name, and a loopback-only web API. Which of these
   exist, and are changes to microdns in scope?
4. **The kit's language.** Go (wireguard-go netstack) or Rust (in `rs/`)?
5. **Edge reboot.** Run the edge directive under `run serve` from a systemd unit (recommended:
   also gives certificate renewal), or a `systemd-networkd` netdev node and a renewal timer?
6. **How join keys are issued and revoked.** This design: issued by the operator on the control
   machine, revoked by removal from the file, no server on the edge. The alternative is a
   registration endpoint on the edge accepting a single-use join token (NetBird's setup-key
   model), so a container generates its own key and enrols itself. That is a service to secure and
   a new failure mode; is self-enrolment wanted?
7. **Do peers register their own subdomain?** Here, no: names are in the turnup file. With
   self-enrolment (Q6) a token could carry the name it may claim. Wanted?
8. **Apex and several domains.** Is `tun.example.com` itself to be served, and is one tunnel
   ever to serve two domains (two zones, two certificates)?
9. **CAA strength.** Plain `issue "letsencrypt.org"`, or also `accounturi=` pinned to the edge's
   ACME account (stronger, but the parent record must change when the account does)?

## 10. Testing plan

- **Layer 0**: the file parser and every refusal; the rendered zone, route table and nginx file;
  the edge's `HostSpec`; `join.json`'s shape; that no node's `help`/`notes`/argv contains a
  private key's bytes (generate a key in the test, grep the folded graph); the prune node's
  `check` on hand-written `wg show dump` output.
- **Layer 2** (podman, skipped loudly without it): an edge container (microdns, nginx, user-space
  or kernel WireGuard as the runner allows), Let's Encrypt's `pebble` as the ACME server pointed
  at microdns for DNS-01, a kit sidecar in front of `nginx:alpine`, and a request to
  `https://blog.tun.test` resolved through microdns returning the page; then revoke and see it
  stop.
- **Live, by hand**: one GCP edge with a real delegation and Let's Encrypt staging, recorded in
  `resources/module-notes.md` with what ran and what did not.

## 11. Follow-up features

Sizes: S is about a day, M two to four days, L a week or more.

| # | Feature | Size | Depends on |
|---|---|---|---|
| F1 | Verify microdns: wildcard A, CAA answers, two TXT values per name, loopback web API; patch microdns (its own repository) where missing | M | – |
| F2 | ACME: try a wildcard order through `acme-not-a-joke`; decide and do the packaging (move `Nodes/Acme.hs` to the default set, or keep the binary experimental) | S–M | Q2 |
| F3 | `WG` prune node: remove undeclared peers from a dedicated interface, with the identity guard; Layer 0 on `wg show dump` fixtures | S | – |
| F4 | nginx TLS rendering: wildcard cert, one route-table file, default 404 server, websocket headers, 80→443, reload on cert change (keyed watch); existing rendering pinned unchanged | M | Q1 |
| F5 | `SreBox.TunnelEdge`: the edge directive (WireGuard hub via `WireGuardMesh`, prune, microdns zone with the edge-local secret/cert variant of `setupDNS`, ACME on the edge, proxy) | L | F1, F2, F3, F4 |
| F6 | `salmon-tunnel` binary: file parser and refusals, `config`/`run`, `kit-issue`/`kit-rotate`, the `Deferred` edge call, host spokes, `Readiness` per route | M–L | F5 |
| F7 | GCP edge option: static address, firewall rules, instance from image through `VmProvision` | M | F6 |
| F8 | Join kit binary (user-space WireGuard, inbound TCP splice to loopback, key from file, wrapper and sidecar modes), a Dockerfile/compose example | L | Q4 |
| F9 | Podman recipe for a kit sidecar: shared-netns option on `Quadlet.Container`, keyed watch of the key | S–M | F8 |
| F10 | Edge reboot survival and renewal: the edge's `run serve` systemd unit (or a networkd netdev node) | S–M | F5, Q5 |
| F11 | `salmon-report` CAA probe beside the existing delegation probe, as the operator's preflight | S | – |
| F12 | Layer 2 test: podman edge + pebble + microdns + kit sidecar, revoke | L | F5, F6, F8 |
| F13 | Write `specs/wireguard-mesh.md` (referenced, missing) or drop the references | S | – |
| F14 | (only if Q6/Q7 say yes) self-enrolment: join tokens, a registration endpoint on the edge, peers claiming a subdomain | L | F6 |
