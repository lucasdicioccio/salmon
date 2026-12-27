# Self-hosted tunnel: WireGuard edge, wildcard HTTPS, a turnup binary, a container join kit

Status: **mostly built, in `salmon-ops-recipes-experimental`; `salmon-tunnel` has not run against a
real machine.** The Rust join kit has: it ran across the internet and a NAT to a hub made by
`salmon-sites` (2026-12-23, `SreBox.TunnelledApp`), which is not this spec's edge.
Written as a design (2026-12-11), since filled in as the work landed: the edge recipe, the
`salmon-tunnel` turnup binary, host spokes and both join kits are built and run in Layer 2 tests
against containers (sections 5 to 7, and 7.5 onwards for what each part ran); the follow-up table
(section 11) says what each feature still owes. It surveys what salmon already
has, says what is new, and splits the work into features (last section). Owner request
(projectz feature `adf165d9`), 2026-12-11. The owner's answers to questions 1 to 4 and a local
check of microdns (projectz feature `498f6dae`, same day) are folded in: section 9 records the
decisions, section 4.3.1 what was run against microdns and what it did.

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
   │ microdns  :53 udp only  zone tun.example.com: apex A, ns A, one A per     │
   │                         route (no wildcard), _acme-challenge TXT (dynamic)│
   │           web API: binds 0.0.0.0, the nft input chain drops it (4.3.1)   │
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
| Hub/spoke topology, policies, nft input chain | yes | `SreBox.WireGuardMesh`: `MeshSeed` → pure `genHost` → `hostOp`; peers without an endpoint dial out with keepalive; declared addresses, `validate` collects refusals; `hostDocument` for pull mode | described in `specs/wireguard-mesh.md` (F13); no binary; no Layer 2/3 test; two routes over the interface collided in the fold, so an exit node lost one of its split routes (`specs/wireguard-mesh.md` 6.1; fixed since, salmon-ops 0.5.0.0) |
| Roaming / NAT-bound peers through a control plane | yes, Layer 0 | `Nodes/Netbird.hs` (enrolment with a setup-key *file*, redaction of the key from error text), `SreBox.NetbirdControlPlane` (experimental) | an alternative, not the design here (section 9, Q6) |
| microdns server | yes | `SreBox.MicroDNS`: builds microdns from git (`CabalBuilding.microDNS`), uploads binary, self-signed cert, HMAC secret, zone file; systemd unit `systemdServiceWatchingKeyed` (restart on cert/key/secret change, keyed) | checked locally (4.3.1): **no wildcard**, CAA served from the zone file and a clean empty answer elsewhere, two TXT values on one name only from the zone file (the API keeps one), **no loopback-only option** for the API, UDP only, no SOA/NS records |
| ACME DNS-01 against microdns | yes, experimental package | `Nodes/Acme.hs` (`acmeAccount`, `acmeChallenge_dns01`, `check = checkCertNotExpiringWithin` its `RenewalWindow`, 14 days by default), `SreBox.CertSigning.acmeSign` (posts the TXT through `microdns_cfg_postTxt`) | stays in `salmon-ops-recipes-experimental` (owner's decision, section 9); with salmon, `acme-not-a-joke` works only over microdns (DNS-01); orders **one** identifier; a wildcard alone is **issued by pebble** with a SAN CSR (4.4.1), a wildcard plus its apex is not (two TXT values); the concrete `postTxt` is in the author's personal apps, not tracked |
| Reverse proxy | partly | `Nodes/Nginx.hs`: one `server{}` per name, HTTP upstreams, `restartService`; `Nodes/Haproxy.hs` (TCP, Patroni-shaped) | nginx renders no TLS listener, no wildcard, no websocket headers, no default server; one file per vhost (a dropped route's file stays); no reload on certificate change |
| Ssh-reachable box: upload self, run a directive there | yes | `Self.uploadAndCallSelfAsSudo` (as `MicroDNS.setupDNS` uses it), `RemoteFile.remoteFile`, `SecretDelivery.uploadSecretFile` | none |
| A GCP VM from an image, reachable over ssh | yes, Layer 0 + toy | `SreBox.Gcp.VmProvision` (`provisionedVmReadingHost` reads a reserved address), `Compute.address`, `Compute.firewallRule`, `Compute.gceInstance` (boot disk by image or family) | none for the shape; a live run is owed as for the rest of GCP |
| Reading a value produced during the pass | yes | `Nodes/Deferred.hs` (`deferred`) | none |
| One JSON file → turnup binary | yes, as a pattern | `salmon-apps/src/Cloudrun.hs`: unknown key refused, `turnupProblems` collects refusals, kept nodes on `down` | none (copy the pattern) |
| Containers as systemd services | yes | `Nodes/Podman/Quadlet.hs` (`quadletContainer`, keyed watch of files, binds) | no pod / shared-netns helper for a sidecar (section 7.4) |
| DNS preflight | yes | `salmon-report --domain D --ns S --caa ISSUER` (delegation probe, and the CAA probe of F11: may ISSUER issue for D and `*.D`) | DNSSEC not checked; `accounturi=` reported, not judged |
| Waiting for a URL to answer | yes | `Nodes/Readiness.hs` | none |

New: the edge recipe, the turnup binary, the join kit binary, a peer-set prune node, nginx TLS
rendering, and the microdns changes listed in 4.3.1.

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
- **AppArmor (card `3494b183`, owner's answer on escalation `13cdf1f5`).** Ubuntu 26.04 enforces a
  `wg` profile letting `/usr/bin/wg` open files under `/etc/wireguard/` only, so `wg set IFACE
  private-key PATH` fails for the edge's default key path (`/var/lib/salmon-tunnel/NAME/wireguard/`).
  The key does not move: the edge declares a local override of the `wg` profile
  (`AppArmor.localOverride`, `/etc/apparmor.d/local/wg`: `PATH r,`), after the `wg` package and
  before every node that runs `wg`. It does nothing on a host without the profile, is not declared
  when the key is already under `/etc/wireguard/`, and `edge_wg_apparmor: "none"` turns it off (a
  host whose `local/wg` holds site rules, which the override refuses to take over). Layer 0 only;
  what ran is in the module notes ("`SreBox.TunnelEdge`", AppArmor).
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
  question. Built in F3; what it does is in `specs/wireguard-mesh.md` (section 4).
- **Reboot.** `WG.iface` does not survive a reboot. Two options (Q5): run the edge's directive
  under `run serve` from a systemd unit (the tending loop re-creates the interface from `check`,
  and also renews the certificate, section 4.4), or a new `systemd-networkd` netdev node. The
  first reuses what exists and gives renewal for free; the recommendation is that.
  **F10 (2026-12-12) built the recommended option**: the turnup's edge directive carries
  `edge_serve: "install"`, which adds a copy of the binary, the directive itself (as
  `"tending"`) and an enabled unit `salmon-tunnel-NAME.service` running `run serve
  --up-directive ... --listen ...` on it. A `run up` of the installing directive stops that
  unit before the first node it applies and starts it at the end, so the loop and the `run up`
  never act at once. What ran is in the module notes ("`SreBox.TunnelEdge`", F10).

### 4.3 DNS on microdns

- `SreBox.MicroDNS` installs microdns on the edge, authoritative for `tun.example.com`. The
  zone, rendered by the turnup from the file: `ns` A and apex A to the edge's address, and **one
  A record per route** (`blog.tun.example.com. A <edge>`). microdns has no wildcard (4.3.1), but
  every route name is in the turnup file (no self-enrolment, Q7), so the explicit records cover
  exactly the names the proxy serves, and adding a route rewrites the zone file (microdns reads
  it once at start: the unit must restart on a zone change, which `systemdServiceWatchingKeyed`
  does not watch today). microdns's zone format has no SOA or NS records. With `edge.gcp` the
  address is only known once reserved, so the zone node sits in a `Deferred` sub-graph reading
  `Compute.readAddress` (as `provisionedVmReadingHost` does for the ssh host).
- The HMAC secret and microdns's self-signed cert are generated **on the edge** when the ACME
  client runs there (4.4): nothing needs to leave the box. Today `setupDNS` generates them on the
  control machine and rsyncs them up; the edge recipe needs a variant, or `setupDNS` grows an
  option that defaults to today's behaviour (convention: do not change what existing
  declarations render).
- The web API should listen on loopback only. microdns has no bind-address flag: it listens on
  `0.0.0.0` (4.3.1). Until microdns grows one, the nft input chain on the public interface drops
  the web port, and the edge recipe declares that rule as a dependency of the microdns unit.
  This matters beyond the HMAC: `GET /registrations` answers without one.
- Port 53: Ubuntu images run `systemd-resolved`'s stub on `127.0.0.53:53`. microdns binding
  `0.0.0.0:53` collides with it. The edge recipe either binds microdns to the public address or
  declares a precondition node that refuses (with the reason) rather than disabling resolved.
  microdns's DNS socket also binds `0.0.0.0` with no address flag, so today it is the
  precondition node, or a bind-address flag added to microdns.

#### 4.3.1 microdns, checked locally (2026-12-11)

What was run: microdns cloned from `https://github.com/lucasdicioccio/microdns.git` at
`97d6c41` (version 0.2.0.0, the source `CabalBuilding.microDNS` builds), built with `cabal build
exe:microdns` (GHC 9.10.3) on the author's workstation, and run as an unprivileged local
process, not in a container and not on any shared machine: `microdns plain --dnsPort 15353
--dnsApex tun.example.test. --webHmacSecretFile <throwaway file> --webPort 18053 --zoneFile
<file>`. Queries with `dig @127.0.0.1 -p 15353 +norecurse`, API calls with `curl` and the HMAC
computed as microdns expects (`hex(hmac-sha256(secret, apex-param ++ leaf))`). The `tls`
subcommand (what `SreBox.MicroDNS` runs) was not run; it differs only in how the web listener
is wrapped. Zone file:

```
A tun.example.test. 192.0.2.1
A ns.tun.example.test. 192.0.2.1
CAA tun.example.test. "issue" "letsencrypt.org"
TXT two.tun.example.test. "first"
TXT two.tun.example.test. "second"
```

| Capability | Result | What was seen |
|---|---|---|
| Wildcard A | **does not work** | A zone file with `A *.tun.example.test. 192.0.2.1` makes microdns exit at start (`Prelude.read: no parse`): the zone parser's names admit letters, digits, `.`, `-`, `_` only. Through the API, `POST /register/a/%2A/192.0.2.9` is accepted (200) but stores a literal `*.tun.example.test.` that only an exact query for `*` matches: `blog.tun.example.test A` answers NOERROR with no answer. The lookup is exact-name only (`MicroDNS.Handler.lookupRecord`); the README says "there are no wildcards". |
| CAA | **works** | `tun.example.test CAA` answers `0 issue "letsencrypt.org"` (aa set) from the zone file. `blog.tun.example.test CAA` (no record) answers NOERROR with an empty answer, not SERVFAIL, so a CA's CAA walk is not blocked. CAA can only be set in the zone file (no API route). |
| Two TXT values on one name | **zone file only** | Two `TXT` lines on one name: both values come back. Through the API (the path ACME uses): `POST /register/txt/_acme-challenge/value-one` then `.../value-two`, both 200; the query returns `value-two` only. The API's `insertRR` replaces every record with the same name, whatever its type, so one dynamic TXT per name, and a dynamic TXT would also hide a dynamic A on that name. |
| Loopback-only API | **does not work** | No flag for it (`microdns plain --help`: dnsPort, dnsApex, webHmacSecretFile, webPort, zoneFile). `ss -lntu` showed the web port on `0.0.0.0:18053` (tcp) and DNS on `0.0.0.0:15353` (udp); the API answered on a non-loopback address of the host. `GET /registrations` answered 200 with the stored records and **no HMAC header**. |

Also seen, relevant to the edge:

- **DNS over UDP only.** `dig +tcp` was refused: nothing listens on tcp. A truncated answer has
  no TCP fallback. The answers this design needs are small, but the edge's firewall rule for
  tcp/53 is pointless until microdns serves TCP.
- **No SOA or NS records** in the zone format, and none synthesised: `SOA` and `NS` queries for
  the apex answer NOERROR with nothing, and an unknown name also answers NOERROR (never
  NXDOMAIN). Resolvers mostly follow the parent's delegation and glue, but this is not what an
  authoritative server is expected to return; a live check with Let's Encrypt staging is owed.
- **`POST /register/a` stores the address with its octets reversed**: `.../register/a/host1/192.0.2.10`
  answered `10.2.0.192`. The tunnel puts its A records in the zone file, so it is not affected;
  `SreBox.DNSRegistration` uses `/register/auto` (address from the socket), which was not run.

Changes to microdns that would close the gaps (its own repository; F1): a web bind-address flag
(and one for DNS), wildcard lookup, keeping several dynamic TXT values per name (with a delete
route, so a finished challenge can be withdrawn), authentication on `/registrations`, TCP, and
SOA/NS in the zone format. None is needed for v1 if the edge renders one A per route, firewalls
the web port, and orders a certificate with one identifier.

### 4.4 The wildcard certificate

- `Acme.acmeAccount` and `Acme.acmeChallenge_dns01` **on the edge**, posting the TXT to
  microdns on loopback. The TLS key and the ACME account key are made on the edge and never leave
  it. The DNS-01 name for `*.tun.example.com` is `_acme-challenge.tun.example.com`, inside the
  zone microdns serves.
- The certificate is the wildcard only (`*.tun.example.com`). Adding the apex as a second name
  means two TXT values on `_acme-challenge.tun.example.com` at once, and microdns's API keeps
  only the last one posted (4.3.1), so v1 leaves the apex out.
- **Tested against pebble (F2, 4.4.1):** the wildcard alone (`*.tun.example.test`, one
  identifier) is issued through `CertSigning.acmeSignWith` over microdns, provided the CSR
  carries a `subjectAltName` (`CommonNameAndSAN`; `acmeSign`'s CN-only CSR passes the challenge
  and is refused at finalize by pebble). The wildcard with its apex fails as expected. The
  fallback, one certificate per route name, each its own one-identifier DNS-01 order at
  `_acme-challenge.<route>` (one TXT at a time, which microdns supports), is issued too; nginx
  then holds one certificate per `server{}`. So the edge (F5) orders the wildcard alone with a
  SAN CSR; the per-route fallback stays available. Neither has run against Let's Encrypt
  (staging or production). The HTTP-01 route belongs to the kitchen-sink proxy (4.5), not to
  this one.
- Renewal: `acmeChallenge_dns01`'s `check` is `checkCertNotExpiringWithin` its renewal window
  (`Acme.RenewalWindow`, 14 days by default since feature `291943db`; it was a fixed day), so the
  edge's tending loop renews. The window is the file's optional `acme.renew_days` (5.1), carried
  as the edge directive's `edge_acme_renew_days`; absent, neither is written. The proxy must then **reload**: both `SreBox.MicroDNS` and
  `SreBox.KitchenSinkMultiSites` shipped exactly this defect (renewed cert on disk, old one
  served) before their units watched the files (module notes, "`SreBox.MicroDNS` (self-signed
  cert lifetime and restarts)"). The proxy's unit watches cert and key, keyed
  (`systemdServiceWatchingKeyed`), since the key must not have a plain digest in a world-readable
  unit.
#### 4.4.1 ACME over microdns, tested against pebble (2026-12-11)

What was run: `Test.AcmeMicrodnsSpec` (Layer 2, in `salmon-ops-recipes-experimental`'s test
suite), on the author's workstation: Let's Encrypt's `pebble` **2.9.0**
(`ghcr.io/letsencrypt/pebble:2.9.0`) in a disposable rootless podman container (`--network
host`, listening on loopback only, `PEBBLE_VA_NOSLEEP=1`, `PEBBLE_WFE_NONCEREJECT=0`,
`PEBBLE_AUTHZREUSE=0`, `-dnsserver` pointed at microdns), and microdns `97d6c41` (the binary built
for 4.3.1) as a local `plain` process serving `tun.example.test.` on a UDP port, its TXT API on a
loopback HTTP port with a throwaway HMAC secret. The salmon side is the real recipe:
`CertSigning.acmeSignWith` with `Acme.acmeAccount` and `Acme.acmeChallenge_dns01` run by
`upTree`, posting each proof to microdns's `/register/txt/<leaf>/<proof>` with
`MicroDNS.hmacHeader`. No public CA was contacted.

| Order | Result | What was seen |
|---|---|---|
| `*.tun.example.test` alone, SAN CSR | **issued** | one authorization (`tun.example.test`, wildcard), TXT at `_acme-challenge`; the certificate has `DNS:*.tun.example.test`, issuer `Pebble Intermediate CA` |
| `*.tun.example.test` alone, `acmeSign`'s CN-only CSR | **refused at finalize** | the DNS-01 challenge passes; pebble: `unauthorized: Order includes different number of DNSnames identifiers than CSR specifies` (it reads names from the SAN only). Whether Let's Encrypt accepts the CN-only CSR was not checked here |
| `*.tun.example.test` + `tun.example.test` in one order | **fails** | two authorizations for `tun.example.test`, two proofs posted to `_acme-challenge` in turn; microdns kept the second: the wildcard's authorization is `invalid` (`Correct value not found for DNS challenge`), the apex's is `valid`, the order is `invalid`. Driven through `acme-not-a-joke`'s dance directly: `acmeChallenge_dns01` orders one identifier only |
| per-route fallback: `blog.` and `api.tun.example.test`, one order each | **issued** | TXT at `_acme-challenge.blog` and `_acme-challenge.api`; each certificate has its own name |
| a proof posted at the wrong name | **`up` fails** | pebble: `No TXT records found for DNS challenge`; `upTree` returns `False` and no certificate is written |

Found on the way, and what changed:

- **A failed order left `up` successful.** The dance returns `()` whatever happened and the
  step handlers do not throw, so an invalid order ended `acmeChallenge_dns01`'s `up` normally
  with no certificate on disk (found by reading the code while writing the last case; that case
  only ran with the fix). `up` now throws with the server's reason when the dance ends in
  `InvalidOrder`, `OtherError` or `AcmeFailure`, or without a certificate.
- **The order was polled in a tight loop**: `CertSigning`'s handler ignored
  `WaitingForValidation`. It now sleeps 1 s per poll.
- **`acme-not-a-joke-0.2` against pebble** (not changed here; its own repository): it fetches
  `<base>directory` (pebble serves `/dir`), and its `Meta` requires `website`, `caaIdentities` and
  `termsOfService`, all optional in RFC 8555 (pebble 2.10.3 omits `website`, 2.9.0 also
  `caaIdentities`). The test serves pebble's directory through a small shim that adds them; every
  other request goes to pebble. Pebble **2.10.3** also offers a `dns-persist-01` challenge with
  no `token` in every authorization, and the library requires a token on every challenge, so it
  cannot read the authorization at all ("could not read authorization"): hence 2.9.0. If Let's
  Encrypt starts offering a token-less challenge type, salmon's ACME stops working until the
  library skips unknown challenges.

Not run: Let's Encrypt (staging or production), microdns's `tls` subcommand (the edge's), the
edge's own `postTxt` (in the author's personal apps), a renewal, the nginx reload on a new
certificate (those two since run by F10's Layer 2 steps, and a renewal that came due by time by feature `5527f284`'s), CAA (pebble 2.9.0 does not check it), and any of this on a real edge. (F12's Layer 2 test has since run
microdns's `tls` listener and the edge's `postTxtLoopback` against pebble, on an edge container.)

- Packaging (decided, section 9): the ACME code **stays experimental**. At this point,
  `acme-not-a-joke` with salmon works only over microdns (DNS-01 via microdns's TXT API); no
  other DNS provider and no HTTP-01 is wired. So `salmon-tunnel`, or at least its ACME part,
  lives in the experimental package and is built only through `cabal.perso.project`. Splitting
  the binary so that everything but the certificate builds in the default set is possible (the
  certificate path is then an operator-provided file) but is not planned.

### 4.5 The reverse proxy

Decided (section 9): **nginx** now, extended as below. Later, kitchen-sink with configured
HTTP-01 TLS is a second option; it is filed as its own feature (projectz `6cbf1a36`) and is not
part of this design's v1. With HTTP-01 each route name gets its own certificate from the proxy,
so it does not depend on microdns's wildcard or TXT limits.
First slice (2026-12-12): `SreBox.KitchenSinkEdge` takes the same routes; its ACME mode is
kitchen-sink's own, **TLS-ALPN-01 on port 443** (kitchen-sink 0.2/0.3 implement no HTTP-01), still
one certificate per route name. Layer 0 only; module notes, "`SreBox.KitchenSinkEdge`".

- One rendered file holding the whole route table (not one file per route): a route removed from
  the turnup file disappears under plain `run up`, the same set semantics as the prune node.
- A `listen 443 ssl` default server with the wildcard certificate that answers 404 for an
  unknown name; one `server{}` per route `NAME.tun.example.com` with `proxy_pass
  http://<spoke addr>:<port>`, `Host`/`X-Forwarded-*` as today, plus the `Upgrade`/`Connection`
  headers for websockets; port 80 redirects to 443.
- This is a new renderer beside `Nginx.renderVHost`, or options on it that default to rendering
  nothing new: existing `Nginx` callers must render byte-for-byte what they render today.
- The upstream leg is plain HTTP inside WireGuard. A service that wants end-to-end TLS is the
  HAProxy SNI-passthrough option, which the owner did not pick (9.1).

## 5. The turnup binary: `salmon-tunnel`

Same protocol as every salmon binary (`CommandLine.execCommandOrSeed`):

```sh
salmon-tunnel config --file tunnel.json | salmon-tunnel run tree
salmon-tunnel config --file tunnel.json | salmon-tunnel run up
salmon-tunnel config kit-issue --file tunnel.json --peer blog | salmon-tunnel run up
salmon-tunnel config kit-rotate --file tunnel.json --peer blog | salmon-tunnel run up
```

F6's first slice (2026-12-12) is `SreBox.TunnelTurnup` and the `salmon-tunnel` executable, both in
`salmon-ops-recipes-experimental`. Differences from the sketch below: `edge.microdns_bin` names a binary already on
the edge, or, since feature `4c244621`, `edge.microdns_upload` names one on the control machine that the turnup uploads
beside itself (`~/tmp/microdns`, over rsync with the edge's ssh options) and the edge installs as
`STATE_DIR/bin/microdns` (0755, compared by bytes, removed by the edge's `run down`; the two keys are exclusive; Layer
0, and Layer 2 for the edge's half, module notes), host spokes get a pull-mode document under `hosts_dir` (signed for
the peer's label when the file sets `hosts_signing_key`, section 6) and, for a host peer with its own `ssh`, the spoke
directive applied over ssh as the edge's is (section 6, feature `f9c8d9ba`), a route's `probe` defaults to false, the edge's public key is read back into `kits_dir/edge.pub`, and
`edge.gcp` was refused by name until F7. What ran is in `resources/module-notes.md` ("`SreBox.TunnelTurnup`").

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

`acme.renew_days` (optional, 1 or more; feature `291943db`): how many days before expiry the edge renews its
certificate. Absent, 14, and the directive is unchanged. Keep it shorter than the CA's certificates (90 days at
Let's Encrypt today), or every pass of the edge's loop orders a new one.

`edge.gcp` replaces `edge.ssh` with `project`, `zone`, `machine_type`, `image` or
`image_family`, `address_name`, `network`. F7's first slice (2026-12-12) adds `image_project`, `subnet`, `user`,
`keys_dir`, `disk_gb` and a required `ssh_source_ranges` (the hand-off's tcp/22), refuses `public_address` beside
`gcp`, writes the reserved address into `kits_dir/edge.address`; its second slice marks the instance and rules and deletes
them on `run down` under those marks (5.2); Layer 0 only
(module notes, "`SreBox.TunnelTurnup`", F7). Refusals include: a peer address outside the subnet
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
Built for `edge.ssh` (2026-12-12, F6's second slice): the turnup's edge call uploads the binary
again and runs the edge directive's `run down` there; the edge keeps the WireGuard key and the
ACME account with their directories (`TunnelEdge.keptOnDown`, escalation `5fed85bb`, option b),
and removes the serve unit's copy of the binary so its directory can go; the serve unit itself is
disabled (`systemctl disable --now`, `Systemd.disablingOnDown`, feature `c4633739`: Layer 0 for the edge, Layer 2
against a user manager), so no `multi-user.target.wants` link is left to a removed unit file. The certificate and its key
are renamed aside by their retained directories, not kept in place. Since the Layer 2 run (feature
`4f965d58`, 2026-12-12): no Debian package is removed, microdns's directory (its secret) is kept and
its self-signed certificate removed. Since feature `fbe643eb` (escalation `3ca836a5`, option B) the
edge's `run down` also deletes, last, the WireGuard interface and the `tunnel_NAME` nft table, each only
if it carries the marker `salmon:tunnel:NAME` that the `run up` creating it set (the interface's alias,
the table's comment); one without it is left and reported, and one already gone is nothing to do, so a
second `run down` succeeds. Spokes are other declarations on other machines and are not ordered before
it: taking the edge down cuts every live spoke (said in the root's help and notes). The mesh's
`mesh_IFACE` table stays (module notes, "`SreBox.TunnelEdge`", "What `run down` deletes last"). Since
feature `133a1b15` the edge's table and its `microdns-web` chain have a `check` (absent is `Failure`), so
`run up` and `serve`'s tending notice a deleted table and make it again, marked; under `serve`, renaming
the edge while keeping `edge_wg_iface` keeps the interface (same ref, one node, still wanted), but it
keeps the old name's marker, so the renamed declaration's `run down` leaves it and reports it. With `edge.gcp` (F7's second slice, 2026-12-12), `run down` deletes the instance and the two
firewall rules, each only if it carries the tunnel's ownership mark (the label `salmon-tunnel=NAME` on the
instance, the description `salmon:tunnel:NAME` on a rule; one without it is left), and keeps the address, the CA
and its metadata; the edge itself is not called. Layer 0 only.

### 5.3 Issuing, rotating and revoking a kit key

- **Issue** (`kit-issue`): `WG.privateKey` writes `kits_dir/<peer>/private.key` (0600) on the
  control machine, `WG.publicKey` writes `public.key`, and a non-secret `join.json` is written
  beside them: edge endpoint (`host:port`), edge public key, the peer's tunnel address, the
  subnet's prefix, the keepalive (6.1), and the ports to forward. `join.json` holds no secret, so its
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
here beyond the turnup's translation. What the mesh renders on a host, and what `down` and a
dropped peer do under each driver, is in `specs/wireguard-mesh.md` (section 2).

Built (feature `9ddf2fac`, 2026-12-12): pull mode only. With `hosts_signing_key` (a JWK private key from
`salmon-fleet keygen`, never under `hosts_dir`), each `hosts_dir/PEER.json` is a signed envelope of pull mode's own
signature scheme (`Follow.Signature`), labelled `PEER` inside what is signed; the host verifies before applying with
`salmon-tunnel run serve --follow REGISTRY --label PEER --follow-key PEER=KEY.pub`, so a document copied to another
host's address is refused there. Without the key the document is unsigned, as before. Layer 0 (the signing, the
node's check and up, and the directory registry plus verifier in process), and since feature `1a9eb5d5` Layer 2
(`Test.TunnelLayer2Spec` step 14b): a host in a rootless podman container with kernel WireGuard followed its signed
document with `run serve --follow DIR --label nas --follow-key nas=PUB`, served a page through the edge beside a kit,
and refused a document signed by another key, keeping what it had applied (module notes). The key may be Ed25519,
ECDSA (P-256, P-384, P-521) or RSA (2048 bits and up), made by `salmon-fleet keygen --alg` (feature `f10537ae`); a
symmetric key, a smaller RSA key or a key-agreement key is refused at `check` and `up`, naming the path, since it
would sign documents no host can verify. ECDSA and RSA signatures differ at each signing, so the node compares what
the host would apply, not bytes. Layer 0 and the follow loop in process only for those kinds; every Layer 2 pass
still signs with Ed25519.

Delivery over ssh (feature `f9c8d9ba`, 2026-12-13): a host peer may carry `ssh` (`host`, `port`, `user`,
`identity`, `known_hosts`, as `edge.ssh`). The turnup then, after the edge call and the key read-back, makes
`~/tmp` on the host over ssh, uploads itself there over rsync and runs `sudo tmp/salmon-tunnel run up` with the
host's `spoke` directive (the document's, built from `kits_dir/edge.pub` and the kits' public keys) on stdin;
`config host-push --file F --peer P` does that for one host alone from the keys a turnup left. `run down` runs
the directive's `run down` there before the edge's: the host's link to the edge goes, its interface, key and
packages stay (the spoke directive keeps the packages and the key's directory, which the mesh host alone would
have removed). Layer 0, and Layer 2 against a throwaway sshd in a rootless podman container with a pinned host
key (`Test.TunnelSshDeliverySpec`: up, up unchanged, refused under another pinned key, down, up again). The
turnup's own pass with an edge ran against containers (feature `2b268f83`, `Test.TunnelTurnupSshSpec`): one `run up`
uploaded the binary and microdns to an ssh-reached systemd edge, applied the edge directive with pebble, read the key
back and delivered a host's spoke over ssh on port 2222 (a WireGuard handshake followed); a second pass changed nothing;
a new microdns upload restarted microdns once; `run down` tore the host's link and then the edge down over ssh, keeping
both WireGuard keys and the ACME account. Since feature `c6d2b8b8` (part 7) the same pass runs with a kit peer
and `hosts_signing_key`: a wrong pinned edge key is refused by ssh before anything reaches the edge, the salmon-binary
kit joins with what the turnup issued and its service is served through the edge, the host document verifies for its
label only, and a `run up` after the `run down` brings the edge back on its kept key with both spokes handshaking
again (the kit untouched). Since feature `2b8c7dfa` (part 9) the pass signs with a P-256 key and then, rotated,
an RSA 2048 key (ES256 then PS512; each re-signed once and then left as it is), and the kit after the re-up is
idle: it came back on its own keepalive and WireGuard's rekey timer, about 2 minutes later (6.1). Since feature
`6a8949e6` (part 10) a second kit with `keepalive_seconds: 0` and a re-up with the idle kit's session already past
120 s are in the pass too (6.1). Since feature `c855f17f` (part 11) the Rust kit is in the pass too, beside the
salmon-binary kits, from what the turnup issued (served through the edge, back after each re-up, 6.1), and a long
edge outage it must come back from without a restart, which found and fixed a defect in the kit (6.1). Not run: the
GCP edge, a host under `run serve` in that pass, the edge re-applied without a `run down`, any real machine.

Under systemd, with its own `run down` (feature `777d5dc5`, part 6 of the Layer 2 follow-ups, 2026-12-13): on the
host, `salmon-tunnel config host-follow --peer PEER --registry REGISTRY [--follow-key KEY.pub] | salmon-tunnel run
up` installs `salmon-tunnel-host-PEER.service`, which runs `run serve --follow REGISTRY --label PEER --follow-key
PEER=KEY.pub` with a cache of the documents it applied, enabled at boot ("`SreBox.TunnelHost`"). Its `run down`
stops and disables the unit, then walks down the spoke the loop applied, read from that cache (verified again under
the key), not from the registry, which may no longer have it: the host's link to the edge goes, its interface, key
and packages stay. Layer 0, and Layer 2 in one systemd container (`Test.TunnelHostFollowSpec`: up, up unchanged, a
reboot of the container, the document revoked and kept, down from the cache, down again). Not run: another
registry kind, `edge.endpoint_name` with it, an edge at the other end (step 14b's), a real reboot.

### 6.1 Keepalive for a service host behind a NAT

The owner asks for a WireGuard `PersistentKeepalive` where the service-end host is behind a NAT.
The service side is the one that dials out, so it is the one that sends the keepalive: without
it, the NAT's UDP mapping expires after the spoke stops talking, and the edge, which has no
endpoint for the spoke and initiates every proxied connection, can no longer reach it until the
spoke happens to send something. The edge sets none (it does not know the spoke's address, and
a keepalive toward a roaming endpoint is useless).

- **Host spokes**: `WireGuardMesh` already sets 25 seconds on a peer link whenever the local
  host has no declared endpoint (`link_keepalive`), which is the NAT case. The turnup only has to
  leave the host's endpoint undeclared. `WG.peerWith`'s `check` compares the keepalive, so a
  changed value is applied by `run up`.
- **Kit spokes**: `join.json` carries the keepalive and the kit sets it on its only peer.
- **The turnup file**: a top-level `keepalive_seconds` (default 25, the value the WireGuard
  documentation suggests), overridable per peer; `0` turns it off for a peer with a public
  address. The default goes into `WireGuardMesh`'s link only through a new optional field that
  renders nothing when unset, so existing mesh declarations keep their peers' settings.
- **Built (F15, 2026-12-12):** `WireGuardMesh.PeerDecl.peer_keepalive` (absent from the JSON when unset; when set,
  on every link of that host, `0` sent as `persistent-keepalive 0`), and the turnup's `keepalive_seconds` on host
  peers, set only on the host's own mesh peer so the edge directive is unchanged. Layer 0 only; what ran is in
  `resources/module-notes.md` ("`SreBox.TunnelTurnup`").
- **An idle kit after an edge re-up (measured, part 9, feature `2b8c7dfa`).** An edge `run down` then `run up`
  makes a new interface, so the kit's session is gone and the edge has no endpoint for it. A kit with no traffic of
  its own came back 122 s after the re-up started (its session 15 s old then): its keepalives on the old session are
  dropped, and a packet sent on a session it initiated more than 120 s ago (`REKEY_AFTER_TIME`) starts a new
  handshake. So an idle kit is unreachable for up to about 120 s plus one keepalive after its last handshake; a kit
  with traffic of its own comes back within seconds. **Decided: no new default.** Kits already get 25 s in
  `join.json` by default, and it is what brings an idle kit back at all; a shorter one cannot shorten the 120 s, and
  `keepalive_seconds` per peer is already the opt-in. Nothing renders differently. Shortening the window would be
  the edge's business (not deleting its interface on a re-up), left open.
- **The edge cases (measured, part 10, feature `6a8949e6`).** A kit with `keepalive_seconds: 0` does not come back
  after an edge re-up on its own at all (still absent 122 s after it); the first packet it sends, on a session older
  than 120 s, brought it back 2 s later. A kit whose session was already older than 120 s when the re-up started
  came back 17 s after the re-up (its first keepalive past 120 s starts the handshake), against about two minutes
  with a fresh session. So the window is the session's distance to 120 s plus up to one keepalive. No decision
  changes; nothing renders differently.
- **The Rust kit (measured, part 11, feature `c855f17f`).** boringtun does not rekey on a keepalive at 120 s; it
  drops a session 180 s after it was made and the next keepalive starts a handshake. An idle Rust kit came back
  185 s after an edge re-up's start (its last handshake 16 s before it): its window is the session's distance to
  180 s plus up to one keepalive. Not changed (the owner accepted the idle-kit outage after an edge down/up).
  **A defect, fixed:** after an outage longer than its session plus boringtun's 90 s of handshake retries, the kit
  sent nothing more and never came back until restarted (boringtun waits to be asked for a handshake). The kit now
  asks once per keepalive interval while boringtun has given up, as kernel WireGuard's keepalive does; with
  keepalive `0` nothing changes. Nothing renders differently.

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

As a Rust kit it is not a salmon binary: it runs no graph and has no `up`/`down`. As a salmon
binary (7.2) it is one. Either way it is configured by salmon (`kit-issue`) and its peer lives
in salmon's edge declaration.

### 7.2 Language (decided, section 9)

The owner's answer: **Rust, or another salmon binary**. Go is out.

- **Rust**, in `rs/` beside `salmon-serve-client` (already outside every default build):
  boringtun for the WireGuard protocol and a user-space TCP/IP stack such as smoltcp, so the kit
  needs no `CAP_NET_ADMIN` and no `/dev/net/tun`. The inbound path (accept TCP on the tunnel
  address, splice to loopback) works with these crates (boringtun 0.7, smoltcp 0.14): F8's first
  slice, `rs/salmon-tunnel-kit`, section 7.5.
- **A salmon binary** (Haskell, in `salmon-apps`): Haskell has no user-space WireGuard, so such
  a kit drives **kernel** WireGuard through the existing `Nodes/WireGuard.hs` nodes inside the
  container. It then needs `NET_ADMIN` and the host's WireGuard module, i.e. the container
  shape the next paragraph already allows. In exchange it is an ordinary salmon binary
  (`config`/`run up`, a `check` on the handshake age, `run serve` for upkeep) with no second
  language.

Both satisfy the same `join.json` + key-file contract (5.3), so the choice is the kit's alone.
Suggested order: the salmon binary first for hosts that grant `NET_ADMIN` (it reuses tested
nodes), the Rust kit for unprivileged containers.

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

Built by F9 (2026-12-12): `Quadlet.containerNetworkOf` (`Network=container:NAME` plus
`Requires=`/`After=`/`PartOf=` the service, so a restarted service restarts the kit into its new
namespace) and `SreBox.TunnelSidecar` (`kitContainer`, `tunnelSidecar`). What ran is in
`resources/module-notes.md` ("`SreBox.TunnelSidecar`").

The kit's hardening (feature `34dfc83e`, 2026-12-12): `Quadlet.Container` renders
`DropCapability=`, `AddCapability=`, `ReadOnly=true` and `NoNewPrivileges=true` (each renders
nothing when unset), `Quadlet.hardened` sets the first, third and fourth, and
`Sidecar.sidecarHardened` gives the kit `compose.yaml`'s shape: every capability dropped, the
root read-only, no new privileges. It shipped opt-in; since feature `5461e77d` (the owner's
choice) it is **the default** (`True` in `sidecar`), so every kit declared before renders a new
quadlet and restarts once at its next `up`. `sidecarHardened = False` is the opt-out, for system
scope or rootful podman where a key file not owned by the container's user may need a capability
or `User=`; it renders the kit with podman's default capabilities, as before hardening. Run:
Layer 0, podman's generator in dry-run, and `Test.TunnelLayer2Spec` with the real kit image,
hardened, under user systemd (the kernel's view of the running kit checked: no capability in any
set, `NoNewPrivs`, root `ro`). System scope and rootful podman were not run.

### 7.5 What F8 built (2026-12-12)

`rs/salmon-tunnel-kit`, the Rust kit: `join.json` (shape in `rs/fixtures/join.json`, and since 7.8
`rs/fixtures/join-remap.json`, which F6's
`kit-issue` must write: `version`, `endpoint`, `edge_public_key`, `address`, `subnet`,
`keepalive_seconds`, `ports`, every key required), `--key-file`, the keepalive from `join.json`,
the inbound splice to `127.0.0.1:<port>`, the wrapper and sidecar modes, and `docker/`
(`Dockerfile`, `Dockerfile.wrapper`, `compose.yaml`). Tested in process against a boringtun
stand-in edge, and under rootless podman as a sidecar of an unchanged `nginx:alpine` with every
capability dropped. Kernel WireGuard interop was tested by F12's Layer 2 test (the edge's `wg-tun`); the images were built later (7.7); the
salmon-binary kit (kernel WireGuard) came later (7.11). What ran and what did not is in
`resources/module-notes.md` ("`rs/salmon-tunnel-kit`").

### 7.6 Following an edge that changes address (feature `6020e5cb`, 2026-12-12)

An edge may come back on another address (a rebuilt box, a provider's new IP). A kit dials what
`join.json`'s `endpoint` says; before this, a literal address meant reissuing `join.json` and
restarting every kit, and a name was resolved once at start, so a restart anyway.

- **The turnup**: an optional `edge.endpoint_name` (a DNS name, not an address). When set,
  `kit-issue` writes `NAME:wg_port` as every kit's `endpoint`; unset, the address as before
  (nothing renders differently). The edge directive keeps the address. Host spokes were given
  the address too at first, kernel WireGuard resolving an endpoint once; since 7.9 they dial the
  name and follow it with a node of their own. Keeping the record pointing at the edge is the
  operator's DNS, not salmon's.
- **The kit**: an endpoint whose host is not an address literal is looked up again while the
  session is stale, as `wireguard-tools`' `reresolve-dns.sh` does: no handshake for 135 s (a live
  session rekeys about every 120 s; with none yet, since the start or the last move), at most
  every 30 s, on a helper thread so traffic never waits on DNS. When the answer no longer holds
  the address in use, the kit moves to the first address of the same family (else the first),
  rebinding its UDP socket if the family changed, and starts a handshake there at once; the edge
  learns the kit's new source from it, as WireGuard always does. A failed or empty answer keeps
  the address in use. The first lookup is still at start, and its failure still exits the kit.
- What ran (in-process tests with a test resolver, shortened timings, an IPv4 and an IPv4-to-IPv6
  move) and what did not (a real DNS record changing, the default timings, kernel WireGuard on the
  far side of a move) is in `resources/module-notes.md` ("`rs/salmon-tunnel-kit`",
  "`SreBox.TunnelTurnup`").

### 7.7 The kit's images, built (feature `950468e5`, 2026-12-12)

`docker/Dockerfile` and `docker/Dockerfile.wrapper` were built as written under rootless podman,
local tags only (`localhost/salmon-tunnel-kit`, 1.4 MB, the static musl binary on `scratch`), and
nothing was pushed. The kit's own podman test runs the sidecar from that image in `compose.yaml`'s
shape and the wrapper image alone when they are named, and F12's Layer 2 test uses the image as
`SreBox.TunnelSidecar`'s kit when it is there instead of its stand-in. Building the wrapper found
that it inherited `nginx:alpine`'s `STOPSIGNAL SIGQUIT`, which the kit (PID 1) never sees, so a stop
waited out its timeout and killed it; the wrapper now sets `STOPSIGNAL SIGTERM`. Where and how
the images are published was decided on 2026-12-13 (the kit only, on ghcr.io, `kit-v*` tags,
amd64/arm64, digest pinning; `specs/publishing-images.md`) but nothing is published yet, and `compose.yaml` was not
run by a compose tool. What ran is in `resources/module-notes.md` ("`rs/salmon-tunnel-kit`").

Still open from the same card: bringing `compose.yaml` up with a compose tool; IPv6
**inside** the tunnel (the outer endpoint may now be IPv6); forwarding a tunnel port to a different
loopback port (done since, 7.8); the salmon-binary kit (kernel WireGuard, 7.2); re-resolving the edge's name for
host spokes (done since, 7.9). After 7.9, the card's part 4 still owes `compose.yaml` under a compose
tool, IPv6 inside the tunnel and the salmon-binary kit.

### 7.8 A service on another port than the one the edge dials (feature `e97a75b0`, 2026-12-12)

The edge's nginx proxies `NAME.DOMAIN` to `http://<spoke address>:<route port>`. Before this a
kit forwarded tunnel port P to `127.0.0.1:P` only, so the route's port had to be the port the
service listens on. Now a **kit** route may say where the service really is:

```json
{"name": "blog", "kind": "kit", "address": "10.77.0.20",
 "routes": [{"name": "blog", "port": 8080, "local_port": 80}]}
```

- **The turnup file**: an optional `local_port` on a route. The edge directive does not see it
  (the edge dials `port`, as before). Refused: `local_port` on a **host** peer's route (the edge
  dials the host's port itself; no kit is there to forward), a `local_port` outside 1 to 65535,
  and one tunnel port of a kit sent to two different local ports by two routes. Unset, nothing
  renders differently: the directive has no `local_port` key and `join.json` is byte for byte as
  before.
- **`join.json`**: an entry of `ports` is a bare port (forward to the same port, what every
  `join.json` held so far) or `{"port": P, "local_port": L}`; `kit-issue` writes the object only
  when the two differ (`rs/fixtures/join-remap.json`, which the Haskell renderer and the kit both
  test against). `version` stays 1: an older kit refuses an object entry by name
  (`ports: {...} is not a TCP port`) and exits 2, it does not forward to the wrong port. Two tunnel
  ports may go to one local port. The join node's notes and the kit's start and `--check` lines
  spell a remapped entry `8080->80`.
- **The kit**: listens on the tunnel port and splices to `127.0.0.1:local_port`. The local port is
  not open on the tunnel unless it is listed itself.
- What ran is in `resources/module-notes.md` ("`rs/salmon-tunnel-kit`", "`Test.TunnelLayer2Spec`").

### 7.9 A host spoke following the edge's name (feature `4bb5fc38`, 2026-12-13)

7.6 left host spokes on the edge's address: kernel WireGuard looks an endpoint name up once, when
it is set, so a host whose edge moved kept dialling the old address until its peer was set again
by hand. Now:

- **The node**: `WG.followEndpoint` (`Nodes/WireGuard.hs`), `reresolve-dns.sh`'s rule as a salmon
  node. Its `check` reads the peer's latest handshake from `wg show IF dump`; younger than 135 s,
  it is satisfied without asking DNS. Older (or none, or no endpoint yet), it looks the name up
  (`getaddrinfo`, as `wg` does) and is satisfied when one answer is the address in use, so a name
  with several addresses does not flap; otherwise it fails naming both, and `up` runs
  `wg set IF peer KEY endpoint NAME:PORT`, which resolves the name again and roams there. The next
  packet out (the host's keepalive) starts the handshake with the new address. A failed or empty
  lookup is `Unknown` and keeps the address in use; `up` then throws. `down` does nothing.
- **The mesh**: `PeerDecl.peer_follow_endpoint` (optional; absent from the JSON when unset) makes
  every host linking to that peer follow its name: the link carries `link_follow_endpoint`
  (written only when true) and `hostOp` adds the node after the peer, as a dependency of the host
  node only, so a failed lookup holds no route. Refused on a peer without an endpoint or with a
  literal one. Unset, no seed, host document or graph changes.
- **The turnup**: with `edge.endpoint_name`, a host's document dials `NAME:wg_port` and follows it
  (`hostSpecOf`); the host document node's notes say so. The edge directive and the edge's own
  view do not change. **This changes the host documents of files that already set
  `edge.endpoint_name`** (their hosts dialled the address before); no host is known to have
  applied one, and without `endpoint_name` the documents are byte for byte as before.
- Under `run serve` the tending loop re-runs the `check`, so a host following its document moves
  by itself once its session is stale; under `run up` the move happens at the next pass. How
  often the loop asks (so how often a stale host asks its resolver) is the loop's own interval;
  there is no 30 s floor like the kit's (decided in 7.10, from a run under `serve`).
- What ran: Layer 0 (the pure decision on dump fixtures, the node's shape, the mesh's flag,
  refusals and JSON, the turnup's document and graph) and **Layer 2**,
  `Test.TunnelHostSpokeSpec`: the real `salmon-tunnel run up` of a real `spoke` directive in a
  rootless podman container with kernel WireGuard, against two hand-made edges sharing one key;
  the spoke followed the name from the first edge to the second once its session was stale, and
  kept the first while the name still gave it. Not run: `run serve` tending it; a real DNS record
  changing (the name was in the container's `/etc/hosts`); a real edge over a real network.
  Details in `resources/module-notes.md` ("`WG.followEndpoint`").

### 7.10 The follow node under `run serve`, and no lookup floor (feature `4feb5931`, 2026-12-13)

7.9 ran the follow node under `run up` only. Now under `run serve` too, with nothing typed:
`Test.TunnelHostSpokeSpec`'s second case runs the spoke as a real host does,
`salmon-tunnel run serve --follow DIR --label nas` on a directory holding its document (one inline
`spoke` directive), stdin closed, so after the first convergence only the tending loop can act.
The edge's name is a **real DNS record** this time: microdns (`97d6c41`) in a container of its own
on port 53, the spoke's `resolv.conf` naming it (a podman network without aardvark-dns, so no
forwarder caches the record's 300 s TTL), the record changed by restarting microdns on a new zone.
An nftables counter in the spoke's own network namespace counts its DNS queries.

What it saw (2026-12-13, the author's workstation, podman 5.7, kernel 7.0): the loop applied the
document in 6 s and the spoke handshook with A; **0 DNS queries in 60 s of a fresh session**;
A gone, the session stale after about 140 s; **4 queries in 125 s while stale with the record
still on A** (two looks, an A and an AAAA query each: the loop's 60 s cap between looks of a
satisfied check), the endpoint kept on A; the record pointed at B, **the loop moved the endpoint
32 s later** (`Eval`/`Done` of the follow node in the serve log, the `wg set ... endpoint` it ran),
the spoke handshook with B and B counted bytes from it; a minute later still on B (the peer node
did not put the old address back); the serve log holds no byte of the spoke's private key.

**The lookup floor: not needed.** The kit has a 30 s floor because its loop ticks continuously.
Under `serve` a satisfied check's next look backs off by doubling from 500 ms to the loop's 60 s
cap (`Upkeep.delayCap`), so a stale spoke asks its resolver about once a minute in the steady
state, as measured, and a fresh one never. The one burst is the ladder's first minute or two
after `serve` starts or after a move (looks at 0.5, 1, 2, ... s; at most about eight lookups, and
only while the session is stale); a floor would only trim that. Under `run up` it is one lookup
per pass. So `WG.followEndpoint` keeps no rate limit of its own. The cost of the cap is latency:
a moved edge is followed at most about 60 s after the session goes stale (135 s after its latest
handshake), plus the record's own propagation.

Not run: a record served by a real provider's DNS (microdns stands for it, with no TTL or cache in
between), the spoke under systemd (the `host_follow` unit) during a move (run since, 7.12), a real edge over a real
network, IPv6 endpoints against a real `wg`.

Still open from the card (part 5): `compose.yaml` under a compose tool (none is installed on the
author's workstation, and none was installed for this), IPv6 **inside** the tunnel, and the
salmon-binary kit (kernel WireGuard, 7.2).

### 7.11 The salmon-binary kit, kernel WireGuard (feature `99a4efb0`, 2026-12-13)

7.2's other kit: `salmon-tunnel config kit-join` (`SreBox.TunnelKitJoin`), run in the service's
network namespace by a container that has `NET_ADMIN`. It reads the same `join.json` and key
file as the Rust kit, so the choice stays the kit's alone; nothing on the edge or in `kit-issue`
changes, and `join.json` is byte for byte what it was.

```sh
# the service owns the namespace; route_localnet must be set at its creation (below)
podman run -d --name blog --sysctl net.ipv4.conf.all.route_localnet=1 IMAGE
podman run -d --name blog-tunnel --network container:blog --cap-add NET_ADMIN \
    -v ./kits/blog/join.json:/run/tunnel/join.json:ro \
    -v ./kits/blog/private.key:/etc/wireguard/tunnel.key:ro \
    KIT-IMAGE sh -c 'salmon-tunnel config kit-join --join /run/tunnel/join.json \
        --key-file /etc/wireguard/tunnel.key > /run/kit.json \
        && exec salmon-tunnel run serve --up-directive /run/kit.json --listen /run/kit.sock'
```

(`KIT-IMAGE` is any image with `salmon-tunnel`, `wireguard-tools`, `nftables` and `iproute2`;
none is built. The `run serve` line ran since, as written, in 7.14; `--listen` is what keeps the
loop up once standard input, `/dev/null` in a detached container, has ended.)

- **What it declares**: the `WireGuardMesh` host of a kit (the interface, `wg-tun` unless told,
  with the kit's address and the subnet's prefix; one peer, the edge, on `join.json`'s endpoint,
  allowed-ips the subnet, its keepalive; `WG.followEndpoint` when the endpoint is a name); one
  DNAT rule per port to `127.0.0.1:local_port` (what the Rust kit's splice does), with one accept
  per local port in the mesh's input chain before its drop, so a port not listed, or the local
  port dialled directly, is dropped; `route_localnet` on the interface.
- **The key is provided, never made**: a missing file or one that is not a WireGuard key fails
  `up`. `config` reads `join.json` only; the key is read by `wg`, and by the key node to tell
  whether it is a key, never printed. `join.json` is now also **read in Haskell** with the Rust
  kit's rules, and both fixtures round-trip byte for byte.
- **Two constraints found under rootless podman**, which shape the usage above:
  the host's AppArmor profile for `wg` (Ubuntu) holds inside containers too and lets `wg` read
  keys under `/etc/wireguard/` only, so the key is mounted there and not at `/run/secrets/`; and
  `/proc/sys` is read-only in a container that joins another's namespace, so `route_localnet`
  must come from the service's container (`--sysctl net.ipv4.conf.all.route_localnet=1`); the
  kit checks it and fails `up` naming that flag when it is missing. Also found: salmon's
  `Sysctl.set` reports success when `sysctl -w` ignored a read-only key (it exits 0); left for
  the owner, see the module notes.
- **`run down`** removes the link to the edge; the interface, the rules and the key stay (they
  go with the container's namespace). Packages are kept.
- What ran: Layer 0 (`Test.TunnelKitJoinSpec`) and Layer 2 (`Test.TunnelKitJoinLayer2Spec`:
  a hand-made kernel WireGuard edge, `nginx:alpine` unchanged, the kit in its namespace; the edge
  got nginx's page through the tunnel on a remapped port, the service's own port was dropped, a
  second pass changed nothing, `run down` removed the link, and the two refusals above). Not run:
  the kit under `run serve` and a name endpoint (both ran since, 7.14), a kit image, the real edge directive and `kit-issue`
  at the other end, a service listening on loopback only, Docker. Details in
  `resources/module-notes.md` ("`SreBox.TunnelKitJoin`").

Still open from the card (part 6): `compose.yaml` under a compose tool (none installed here) and
IPv6 **inside** the tunnel (neither kit has it).

### 7.12 The host's unit with an edge, an HTTP registry and the edge's name (feature `b90eb6aa`, 2026-12-13)

Part 7 of the Layer 2 follow-ups, test-only (nothing renders differently): `Test.TunnelHostFollowEdgeSpec` runs the
`host_follow` unit (section 6, `SreBox.TunnelHost`) as an installed host does, which `Test.TunnelHostFollowSpec` did
not: the registry is **HTTP** (`--registry http://REGISTRY/hosts`, nginx serving the signed document), the file sets
**`edge.endpoint_name`** (a podman network alias resolved by aardvark-dns), and **an edge answers** (two hand-made
kernel WireGuard edges sharing one key, the edge before and after a move).

What it saw: the unit's loop fetched and applied the document at once; the host handshook with the edge on its own
keepalive; a republished document was applied after `304`s for the unchanged rounds (the HTTP registry's
`If-None-Match`); the name moved to the second edge and, with nothing typed, the unit's loop moved the endpoint
123 s later (the session going stale, then the follow node's next look, 7.10) and handshook there; `run down` left
no unit and no peer. Details in `resources/module-notes.md` ("`Test.TunnelHostFollowEdgeSpec`").

Still not run: git, DNS-index, bucket or HTTPS registries under the unit (git and a DNS index over HTTPS ran since,
7.13); the edge directive (rather than a
hand-made edge) at the other end of this unit (run since, 7.16); the kit image pulled from a throwaway local registry; the sidecar in
system scope or under rootful podman; a real machine.

### 7.13 The host's unit from a git registry and a DNS index over HTTPS (feature `654b897c`, 2026-12-13)

Part 8 of the Layer 2 follow-ups: `Test.TunnelHostFollowRegistriesSpec` runs the `host_follow` unit with the other
two kinds of `--follow` address, the edge answering: `git+git://registry.l2.test/hosts.git#main:hosts` (`git daemon`)
and `dns:hosts.l2.test` (dnsmasq's `TXT` announcing `https://registry.l2.test/hosts/nas.json`, nginx with a CA made
for the run and trusted by the host). Both applied at once and the host handshook with the edge; a commit, and a
record moved to a new digest, were applied; under the DNS index the store was not asked while the record stood, and
a record announcing a digest the store did not serve was refused with the document in force kept.

**Found and fixed:** under a git registry the loop's checkout is `STATE/cache/checkout`, and `run down` failed on the
cache directory's own `down`, which removes it only when empty. The teardown now removes that checkout; its notes
name it for a git registry only, so a directory, HTTP, DNS-index or bucket `host_follow` renders as before (pinned).

Still not run: bucket registries under the unit; git over HTTPS (run since, 7.17) or ssh; the edge directive (rather than a hand-made
edge) at the other end of the unit (run since, 7.16); the kit image pulled from a throwaway local registry; the sidecar in system scope
or under rootful podman; a real machine. Details in `resources/module-notes.md`
("`Test.TunnelHostFollowRegistriesSpec`").

### 7.14 The salmon-binary kit under `run serve`, following the edge's name (feature `fe1bc2f7`, 2026-12-13)

Part 7 of the join kit follow-ups, test-only: nothing renders differently (no option, no directive, `join.json`,
note or document changed). 7.11 ran the kernel kit under `run up` against a literal endpoint, and 7.10 ran
`WG.followEndpoint` under `run serve` for a host spoke; `Test.TunnelKitJoinServeSpec` runs the two together, in
7.11's container shape: the kit container's **own command** is `config kit-join ... > /run/kit.json && exec
salmon-tunnel run serve --up-directive /run/kit.json --listen /run/kit.sock`, `join.json` and the key bind-mounted
read-only (the key at `/etc/wireguard/tunnel.key`), stdin `/dev/null`, so after the first convergence only the
tending loop acts. `join.json`'s endpoint is a name (`edge.l2.test:51820`, a podman network alias resolved by
aardvark-dns, as in 7.12) and two hand-made kernel WireGuard edges share one key, the edge before and after a move.

What it saw (2026-12-13, the author's workstation, podman 5.7, kernel 7.0): the loop applied the directive and the
kit dialled A by name and handshook at once; **A got nginx's page through the tunnel** (8080 to the service's 80);
**0 DNS queries in 60 s of a fresh session**; A's interface gone, stale after about 140 s; **4 queries in 125 s while
stale with the name still on A**, the endpoint kept (the same once-a-minute rhythm as the host spoke, 7.10); the alias
moved to B and **the loop moved the endpoint 39 s later** (`Eval`/`Done` of the follow node and its `wg set ...
endpoint` in the serve log), the kit handshook with B and **B got nginx's page through the tunnel**; a minute later
still on B, one peer, the loop still running. The directive, the serve log and the container's output hold no byte of
the kit's private key. 372 s.

Not run: a kit image of its own (the host build is bind-mounted in the tunnel's test image); the real edge directive
and `kit-issue` at the other end (the edges are made by hand); a record served by a real provider's DNS; a service
listening on loopback only; Docker; IPv6 inside the tunnel (neither kit has it). Details in
`resources/module-notes.md` ("`Test.TunnelKitJoinServeSpec`").

Still open from the card (part 8): the kernel kit against the real edge directive with `kit-issue` at the other end,
IPv6 **inside** the tunnel, and `compose.yaml` under a compose tool (none installed here).

### 7.15 The salmon-binary kit against the real edge directive and `kit-issue` (feature `c18c9e10`, 2026-12-13)

Part 8 of the join kit follow-ups, test-only: nothing renders differently (no source module changed; every directive,
`join.json`, note and document is byte for byte what it was). `Test.TunnelKitJoinEdgeSpec` puts the kernel kit (7.11)
at the end of what an operator actually has: the edge made by the real edge directive (`edgeSpecOf` on the turnup
file, with microdns, an ACME wildcard from pebble and nginx) and the kit's files written by `kit-issue`. The service
listens on **loopback only** (`listen 127.0.0.1:80`), which is what the kit's DNAT to `127.0.0.1` with
`route_localnet` is for and what no test had served.

Layer 0: for one turnup file, the edge's mesh view and the kernel kit's view of `kit-issue`'s `join.json` agree (keys,
endpoint, the kit's `/32` on the edge, the edge's address in the kit's allowed-ips, the prefix, the dialled port being
a forwarded one), with and without `edge.endpoint_name`.

What it saw (2026-12-13, the author's workstation, podman 5.7, kernel 7.0, 22 s): `kit-issue`'s `join.json` read by
the Haskell reader and rendered back byte for byte; the kit handshook with the edge at once; a client resolved
`blog.tun.example.test` through microdns and **got the loopback-only service's page over TLS**, verified against
pebble's root, through the edge's nginx, the tunnel and the kit; port 80 was refused from the network and dropped
through the tunnel; a second `run up` changed no rule; `run down` stopped the page and `run up` brought it back. No
output held the kit's private key. Details in `resources/module-notes.md` ("`Test.TunnelKitJoinEdgeSpec`").

Not run: the kernel kit under `run serve` against the real edge and a revoke with the kernel kit (both ran since, 7.20);
a kit image of its own
(only the Rust kit is published, `specs/publishing-images.md`). Still open from the card: IPv6 **inside** the tunnel
(neither kit has it) and `compose.yaml` under a compose tool (none installed here).

### 7.16 The host's unit against the real edge directive (feature `15382fb6`, 2026-12-13)

Part 9 of the Layer 2 follow-ups, test-only: nothing renders differently (no source module changed).
`Test.TunnelHostFollowRealEdgeSpec` puts the `host_follow` unit (section 6) at the other end of the real edge
directive (`edgeSpecOf` on the turnup file, with microdns, an ACME wildcard from pebble and nginx), which 7.12 and 7.13
replaced with hand-made edges, and serves **a page from a service on the host** through it, which no test had done
for a host (7.15 did it for the kernel kit; the turnup's ssh pass saw a host's handshake only).

Layer 0: the edge's mesh view and the host's document agree for a host peer (keys, endpoint, the host's `/32` on the
edge, the edge's address in the host's allowed-ips, the prefix, the host's input rule admitting the edge on the
route's port). The host's document does not carry the host's own key, so it can be published before the host has
made its key and is the same afterwards; only the edge directive changes when the key is written into the file.

What it saw (2026-12-13, the author's workstation, podman 5.7, kernel 7.0, 51 s): the unit applied the document
fetched over HTTP and made the host's key; with that key in the file, the edge directive made the host its one peer
and they handshook; a client resolved `photos.tun.example.test` through microdns and **got the host's page over TLS**,
verified against pebble's root, through the edge's nginx and the tunnel; a republished document (keepalive 20) was
applied under the unit with the page still served; the edge directive without the host (a revoke at the edge) took
the peer and the page away and left the unit alone; with the host again, the host handshook 16 s later (the test
sending traffic from the host) and the page came back; `run down` left no unit, no peer and no page. No output, log or
journal held the host's private key or the signing key's `d`. Details in `resources/module-notes.md`
("`Test.TunnelHostFollowRealEdgeSpec`").

Not run: the re-admission with no traffic from the host; the edge's `run serve` tending the host's peer;
`edge.endpoint_name` with the real edge; git, DNS-index or bucket registries with the real edge; git over HTTPS
(run since with a hand-made edge, 7.17) or ssh; bucket registries under the unit; the kit image pulled from a throwaway local registry; the sidecar in system
scope or under rootful podman; a real machine.

### 7.17 The host's unit from git over HTTPS, with a credential (feature `8ca3a6b1`, 2026-12-13)

Part 10 of the Layer 2 follow-ups, test-only: nothing renders differently (no source module changed; Layer 0 pins a
`git+https://` registry's `config`, `ExecStart=`, checkout and teardown notes, the same as `git+git://`'s).
`Test.TunnelHostFollowRegistriesSpec` gains a case with `git+https://registry.l2.test/git/hosts.git#main:hosts`:
smart HTTP (`git http-backend`) behind nginx's TLS (the run's CA) and basic authentication, the edge hand-made as in
7.13. Without a credential on the host the unit ran and every round failed at once (git's prompt is off under the
loop) with nothing applied; with **the operator's** git credential helper in `/etc/gitconfig` (salmon's unit and argv
hold no credential) the loop cloned and applied and the host handshook; a force-pushed branch was followed; `run
down` removed the checkout. The password was in no output, journal, access log or checkout configuration. Details in
`resources/module-notes.md` ("git over HTTPS under the unit").

Open question for the owner: a registry URL carrying its password (`https://user:pass@host/...`) is accepted today
and would be written into the unit's `ExecStart=` and failure text; refusing it in `hostFollowProblems` would change
what such a directive does (it would fail), so it is not done here. **Decided since** (feature `0e61b420`): such a
URL is refused, the refusal quotes it with the password redacted and points to a git credential helper or netrc.

Not run: git over ssh (**run since**, 7.18); the edge's `run serve` tending the host's peer; the kit image pulled from a throwaway local
registry; bucket registries; a real machine.

### 7.18 The host's unit from git over ssh (feature `f763afd5`, 2026-12-13)

Part 11 of the Layer 2 follow-ups, test-only: no source module changed, so every directive, unit, note and document
renders as before (Layer 0 pins `git+ssh://git@registry.l2.test/srv/git/hosts.git#main:hosts` and the scp-like
`git+git@registry.l2.test:/srv/git/hosts.git#main:hosts`: `config` keeps them verbatim, `ExecStart=` carries them,
the directive has the keys it had, the checkout is the loop's and the teardown's notes name it with the same line as
for `git://`). A new module, `Test.TunnelHostFollowGitSshSpec`, runs 7.17's set-up from a new image
(`Containerfile.registries-ssh`: the registries image plus sshd and the ssh client) with sshd in the registry
container (host key made at start, public-key authentication only, one login `git` with `git-shell`). With no ssh
configuration on the host the unit ran and every round failed at once (`Host key verification failed.`: ssh has no
terminal under the unit to ask on, so it refuses rather than hangs) with nothing applied; with **the operator's**
drop-in in `/etc/ssh/ssh_config.d` naming a key the host made and a known-hosts file pinning the registry's host key,
but the key not yet authorized, rounds failed on `Permission denied (publickey)`; the key authorized at the registry
and `run up` again (the unit not restarted), the loop cloned over ssh and applied and the host handshook with the
edge; a force-pushed branch was followed; `run down` removed the checkout. salmon's unit, argv and directive hold no
ssh material; the host's ssh private key was in no output, journal or sshd log. Details in
`resources/module-notes.md` ("`Test.TunnelHostFollowGitSshSpec`").

Not run: the edge's `run serve` tending the host's peer; the kit image pulled from a throwaway local registry; bucket
registries; git over ssh with the real edge directive; an ssh key with a passphrase or an agent (**run since**, 7.19);
a host key rotated at the registry under the loop (**run since**, 7.19); a real forge or a real machine.

### 7.19 Git over ssh: the scp-like form, a passphrase key through an agent, a rotated host key (feature `81e25968`, 2026-12-14)

Part 12 of the Layer 2 follow-ups, test-only: no source module changed, so nothing renders differently. A second Layer
2 group in `Test.TunnelHostFollowGitSshSpec`, with its own containers, gives the registry in the scp-like form
(`git+git@registry.l2.test:/srv/git/hosts.git#main:hosts`). The host's key has a passphrase and is authorized from
the start: every round failed on `Permission denied (publickey)` (ssh cannot ask for the passphrase under the unit;
no hang) and nothing was applied. The operator's ssh agent on the host, named by `IdentityAgent` in the operator's
drop-in (nothing in salmon's unit or environment), made the next `run up` clone and apply without restarting the
unit. The registry's host key rotated under the loop with a commit pushed: rounds failed on `Host key verification
failed.` and the document in force stayed (peer, keepalive, checkout); the operator pinned the new key and the commit
was applied. Neither the private key nor its passphrase was in any output, journal or sshd log. Details in
`resources/module-notes.md` ("`Test.TunnelHostFollowGitSshSpec`", part 12).

Not run: the edge's `run serve` tending the host's peer; the kit image pulled from a throwaway local registry; bucket
registries; endpoint_name, git and DNS-index registries with the real edge; re-admission with keepalive only; hashed
`known_hosts` or `StrictHostKeyChecking=accept-new`; a real forge or a real machine.

### 7.20 The salmon-binary kit under `run serve` against the real edge; a revoke and a re-admission (feature `279795d9`, 2026-12-13)

Part 9 of the join kit follow-ups, test-only: nothing renders differently. `Test.TunnelKitJoinEdgeServeSpec` is
7.15's set-up (the real edge directive, `kit-issue`, a loopback-only service) with 7.14's kit container (its own
command `config kit-join ... && exec salmon-tunnel run serve ... --listen ...`, nothing typed into it) and
`edge.endpoint_name` set, so the kit dials the edge by name.

What it saw (2026-12-13, the author's workstation, podman 5.7, kernel 7.0, 213 s): the loop applied the directive and
the kit handshook with the edge by name; a client got the loopback-only page over TLS through the edge. **Revoke**
(5.3: the edge directive without the peer): the edge had no peer, the page went, the edge could not reach the kit's
address; the kit's session went stale 137 s later and a minute after that the kit's loop was still running, the edge
still its one peer on the same endpoint, nothing failed in its log: a revoked kit cannot tell a revoke from an outage,
and nothing on its side needs to. **Re-admission**: the edge directive with the peer again, and the kit handshook
1 s later with nothing done on its side (its 25 s keepalive retries the handshake), the page back. No output held
the kit's private key. Details in `resources/module-notes.md` ("`Test.TunnelKitJoinEdgeServeSpec`").

Not run: the edge's `run serve` tending the kit's peer; `kit-rotate` with the kernel kit; the name moving with the real
edge; a kit image of its own; Docker; a real machine.

Left for the owner (feature `279795d9`'s notes), not done:
- **IPv6 inside the tunnel.** Neither kit has it, and it is a design change, not a test: the turnup file has one IPv4
  `subnet`, `WireGuardMesh` parses IPv4 only (`parseIpv4 :: Text -> Maybe Word32`), `join.json`'s `address` is an
  IPv4 address in both readers (`Ipv4Addr` in the Rust kit), and the kernel kit's DNAT to a loopback-only service
  has no IPv6 counterpart (Linux has no `route_localnet` for `::1`; a DNAT to `::1` from another interface is not
  routed), so a v6 path to a loopback-only service needs a user-space relay or a service listening beyond loopback.
  The edge's nginx dials spokes over the tunnel's private IPv4 subnet, which has room for any number of spokes, so
  what IPv6 inside the tunnel would buy is not stated anywhere; whether it is wanted is the owner's call.
- **`compose.yaml` under a compose tool.** No compose tool (`podman-compose`, `docker compose`) is installed on the
  workstation the tests run on; installing one is the owner's call.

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

## 9. Decisions and open questions

### 9.1 Decided by the owner (2026-12-11)

1. **Reverse proxy: nginx for now** (4.5). Kitchen-sink with configured HTTP-01 TLS comes later,
   filed as its own feature (projectz `6cbf1a36`). Caddy and HAProxy SNI passthrough are not
   pursued.
2. **ACME stays experimental.** `Nodes/Acme.hs` and `acme-not-a-joke` do not move into the
   default package set. At this point, `acme-not-a-joke` with salmon works only over microdns
   (DNS-01 via microdns). A wildcard alone has since been issued by pebble over microdns, a
   wildcard plus its apex has not (4.4.1, F2).
3. **microdns.** The owner expected wildcard A, CAA, two TXT values on one name and a
   loopback-only API. Checked locally (4.3.1): CAA works; two TXT values work from the zone file
   but not through the API that ACME uses; wildcard A and a loopback-only API do not exist in
   microdns `97d6c41`. The design works around all three for v1 (one A per route, nft drop of
   the web port, one identifier per order); patching microdns is F1.
4. **Join kit: Rust, or another salmon binary** (7.2), not Go. **WireGuard PersistentKeepalive**
   on the service side when it is behind a NAT (6.1).

### 9.2 Open at first (5 to 7 since decided)

5. **Edge reboot.** Run the edge directive under `run serve` from a systemd unit (recommended:
   also gives certificate renewal), or a `systemd-networkd` netdev node and a renewal timer?
   F10 built the recommended option (4.2); the networkd alternative is not built.
   **Decided (owner, 2026-12-12): the edge runs under `run serve` from a systemd unit, as F10
   built it.** The networkd alternative is not pursued.
6. **How join keys are issued and revoked.** This design: issued by the operator on the control
   machine, revoked by removal from the file, no server on the edge. The alternative is a
   registration endpoint on the edge accepting a single-use join token (NetBird's setup-key
   model), so a container generates its own key and enrols itself. That is a service to secure and
   a new failure mode; is self-enrolment wanted?
   **Decided (owner, 2026-12-12): no.** Join keys are issued by the operator only (5.3); there is
   no registration server on the edge.
7. **Do peers register their own subdomain?** Here, no: names are in the turnup file. With
   self-enrolment (Q6) a token could carry the name it may claim. Wanted?
   **Decided (owner, 2026-12-12): no.** Route names are in the turnup file, written by the
   operator. F14 (self-enrolment) is therefore not wanted.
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
- **Layer 2, first slice (F12, 2026-12-12)**: `Test.TunnelLayer2Spec`. The edge is an Ubuntu 26.04 container booted
  with systemd and `NET_ADMIN` running the real edge directive (kernel WireGuard in its namespace, microdns, nginx);
  pebble validates through microdns; `kit-issue` runs in a control container; the Rust kit, beside an unchanged
  `nginx:alpine`, handshakes with the edge's kernel WireGuard; a client gets `https://blog.tun.example.test` through
  microdns and the proxy; removing the peer and running up again stops it (no peer, no record, 404). It found four
  defects (fixed) and two that need a decision (AppArmor's `wg` profile and `Systemd`'s missed restarts); what ran and
  what did not is in `resources/module-notes.md` ("`Test.TunnelLayer2Spec`").
- **Layer 2, `kit-rotate` and the edge's `run down` (feature `4f965d58`, 2026-12-12)**: the same test, extended. The
  rotation moves the pair aside and issues a new one, the edge swaps the peer, the old kit is cut off and the restarted
  one serves; the edge's `run down` keeps the WireGuard key and the ACME account byte for byte, and the `run up` after
  it serves through the untouched kit again. It found four defects in the edge's teardown (fixed) and one decision (the
  interface and nft table have no `down`).
- **Layer 2, the edge's teardown of its interface and table (feature `fbe643eb`, 2026-12-12)**: the same test; after
  the edge's `run down`, `wg-tun` and `tunnel_tun` (both marked) are gone, a second `run down` exits 0, and a third
  over a hand-made `wg-tun` and `tunnel_tun` without the marker leaves both and reports them.
- **Layer 2, the kit hardened (feature `34dfc83e`, 2026-12-12)**: the same test, the quadlet kit with
  `sidecarHardened` on the real kit image; every step passed, and the running kit was checked confined (no
  capabilities, no new privileges, read-only root) after its first start and after its restart on the rotated key.
- **Layer 2, renewal by time (feature `5527f284`, 2026-12-12)**: the same test. The forced renewal is ordered from a
  second pebble issuing certificates valid a day and three minutes; then, untouched, that certificate comes due and
  the edge's loop renews it from the first pebble, and nginx serves it (step 10b, module notes). Renewal under the
  one-day `checkend` is shown to come due by time alone; Let's Encrypt's own renewal was not run. Since feature
  `291943db` the default window is 14 days, and the test's turnup file sets `acme.renew_days: 1`.
- **Live, by hand**: one GCP edge with a real delegation and Let's Encrypt staging, recorded in
  `resources/module-notes.md` with what ran and what did not.
- **First real try, by hand (feature `cad9669a`, 2026-12-15)**: one VPS edge over ssh and one Rust kit on a
  laptop, staging then production. The owner runs it, following `resources/tunnel-first-try.md`, which also lists
  what to check at each step, how to read failures, what teardown leaves, and the known limits. Not run yet.

## 11. Follow-up features

Sizes: S is about a day, M two to four days, L a week or more.

| # | Feature | Size | Depends on |
|---|---|---|---|
| F1 | Patch microdns (its own repository) for what 4.3.1 found missing: web and DNS bind-address flags, wildcard lookup, several dynamic TXT values per name with a delete route, HMAC on `/registrations`, the reversed octets of `/register/a`; TCP and SOA/NS if wanted. The verification itself is done (4.3.1). Not needed for v1 | M | – |
| F2 | Test a wildcard certificate: order `*.<domain>` through `acme-not-a-joke` over microdns (Let's Encrypt staging or pebble), record what ran; if it fails, the per-route-name certificate fallback of 4.4. Packaging is decided: ACME stays experimental. Done against pebble (4.4.1) | S–M | – |
| F3 | `WG` prune node: remove undeclared peers from a dedicated interface, with the identity guard; Layer 0 on `wg show dump` fixtures. Done: `WireGuard.peersExactly` (4.2) | S | – |
| F4 | nginx TLS rendering: wildcard cert, one route-table file, default 404 server, websocket headers, 80→443, reload on cert change (keyed watch); existing rendering pinned unchanged. Done: `Nginx.Edge` (salmon-ops 0.5.0.0) | M | – |
| F5 | `SreBox.TunnelEdge` (experimental package, since it uses ACME): the edge directive (WireGuard hub via `WireGuardMesh`, prune, microdns zone with one A per route and the edge-local secret/cert variant of `setupDNS`, a microdns restart on zone change, the nft drop of microdns's web port, ACME on the edge, proxy). First slice done, Layer 0 only (module notes, "`SreBox.TunnelEdge`"); `run down`'s kept nodes done in F6's second slice | L | F2, F3, F4 |
| F6 | `salmon-tunnel` binary (built through `cabal.perso.project`): file parser and refusals, `config`/`run`, `kit-issue`/`kit-rotate`, the `Deferred` edge call, host spokes, `Readiness` per route. First slice done, Layer 0 only (module notes, "`SreBox.TunnelTurnup`"); second slice: `run down` over ssh with the edge's kept nodes (Layer 0 only); microdns's upload and signed host documents built since (Layer 0; Layer 2 for the edge's half of the upload); host delivery over ssh built since (feature `f9c8d9ba`, Layer 2 against a throwaway sshd with `host-push`); the turnup's own `run up` and `run down` with an ssh edge and an ssh host on port 2222, live against containers (feature `2b268f83`, `Test.TunnelTurnupSshSpec`); a run against a real machine still owed (the GCP edge's `run down` is F7's second slice) | M–L | F5 |
| F7 | GCP edge option: static address, firewall rules, instance from image through `VmProvision`. First slice done, Layer 0 only (module notes, "`SreBox.TunnelTurnup`", F7); second slice: ownership marks and the guarded teardown on `run down` (Layer 0 only); a live run still owed | M | F6 |
| F8 | Join kit (7.2: Rust in `rs/` with boringtun and a user-space stack, or a salmon binary driving kernel WireGuard with `NET_ADMIN`; not Go): `join.json` + key file, keepalive from `join.json`, inbound TCP splice to loopback, wrapper and sidecar modes, a Dockerfile/compose example. First step: prove the inbound path in the chosen language. First slice done in Rust (7.5); endpoint re-resolution and `edge.endpoint_name` (7.6); the images built (7.7); port remapping (7.8) | L | – |
| F9 | Podman recipe for a kit sidecar: shared-netns option on `Quadlet.Container`, keyed watch of the key. Done: `SreBox.TunnelSidecar` (7.4) | S–M | F8 |
| F10 | Edge reboot survival and renewal: the edge's `run serve` systemd unit (or a networkd netdev node). First slice done: the `run serve` unit, with the Layer 2 test's reboot and renewal (module notes, "`SreBox.TunnelEdge`", F10); renewal that comes due by time, Layer 2 (feature `5527f284`) | S–M | F5, Q5 |
| F11 | `salmon-report` CAA probe beside the existing delegation probe, as the operator's preflight. Done: `salmon-report --caa` (salmon-apps 0.5.0.0) | S | – |
| F12 | Layer 2 test: podman edge + pebble + microdns + kit sidecar, revoke. First slice done (`Test.TunnelLayer2Spec`, module notes): the real edge directive on a systemd container with kernel WireGuard, pebble over microdns, `kit-issue`, the Rust kit as a sidecar, a page over TLS, revoke; since then `kit-rotate` and the edge's `run down` (feature `4f965d58`); the quadlet sidecar (feature `bae678ad`), hardened (feature `34dfc83e`); a host spoke beside the kit, following its signed document under `run serve --follow` (feature `1a9eb5d5`); a host reached over ssh by `host-push`, against a throwaway sshd (feature `f9c8d9ba`, `Test.TunnelSshDeliverySpec`); a host following its document under systemd with its own `run down` (feature `777d5dc5`, `Test.TunnelHostFollowSpec`); the turnup's own ssh pass with an edge, a host on port 2222 and a new microdns upload restarting microdns (feature `2b268f83`, `Test.TunnelTurnupSshSpec`); that unit with an HTTP registry, `edge.endpoint_name` moving and a handshake with an edge (feature `b90eb6aa`, `Test.TunnelHostFollowEdgeSpec`, 7.12); that unit against the real edge directive, a host's page through the edge (feature `15382fb6`, `Test.TunnelHostFollowRealEdgeSpec`, 7.16); the sidecar in system scope still owed | L | F5, F6, F8 |
| F13 | Write `specs/wireguard-mesh.md` (referenced, missing) or drop the references. Done: `specs/wireguard-mesh.md` written | S | – |
| F14 | (not wanted: Q6/Q7 decided no, 9.2) self-enrolment: join tokens, a registration endpoint on the edge, peers claiming a subdomain. Needs microdns wildcard or dynamic A records (F1) | L | F6, F1 |
| F15 | Keepalive for NAT-bound spokes (6.1): `keepalive_seconds` in the turnup file (default 25, per-peer override, `0` off), an optional `WireGuardMesh` link field that renders nothing when unset, the value in `join.json`; Layer 0 on the rendered links. Done (6.1) | S | F6 |

Filed separately, not part of this list: kitchen-sink as the edge proxy with configured HTTP-01
TLS (projectz `6cbf1a36`), the owner's "later" option of 9.1.
