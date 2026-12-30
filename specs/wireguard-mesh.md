# WireGuard mesh, UPnP port mapping, NetBird peer

Status: **implemented**; the mesh ran once between two qemu guests, the port mapping and the
NetBird peer are Layer 0 only. This document describes what the code does today
(`SreBox.WireGuardMesh` in `salmon-ops-recipes`, `Salmon.Builtin.Nodes.WireGuard`,
`Salmon.Builtin.Nodes.PortMapping` and `Salmon.Builtin.Nodes.Netbird` in `salmon-ops`), written
after the fact: the module header of `SreBox.WireGuardMesh` and CLAUDE.md pointed here before
this file existed (F13 of `specs/self-hosted-tunnel.md`). Section 6 says what has been run and
what has not; read it before relying on any of this on a real machine. Per-module design notes
stay in `resources/module-notes.md` under the same names.

## 1. What it is for

Three ways for salmon-managed machines to reach one another privately:

| Need | Piece | Kind |
|---|---|---|
| Machines with stable endpoints (servers, a VPS, a home box with a forwarded port) talking over WireGuard, with per-group policies and optional routers | `SreBox.WireGuardMesh` | recipe: a pure generator plus one `Op` per host |
| A home box behind a router whose UDP port must be opened from the Internet | `Nodes/PortMapping.hs` | builtin: one UPnP-IGD mapping |
| Roaming or NAT-bound devices (laptops, phones, boxes behind CGNAT) | `Nodes/Netbird.hs` | builtin: enrol the machine as a NetBird peer |

The mesh deliberately does **not** rebuild NAT traversal, roaming or a control plane: a peer
with no endpoint can only dial out, and two such peers have no link. NetBird is the complement
for that case, not a part of the mesh; the two are not wired together anywhere. Likewise the
port mapping is a separate node: the mesh never opens a port on a gateway.

The self-hosted tunnel (`specs/self-hosted-tunnel.md`) builds its hub and host spokes on the mesh
and its peer-set prune on `WireGuard.peersExactly` (section 4).

## 2. `SreBox.WireGuardMesh`

### 2.1 The declaration: `MeshSeed`

One JSON document describes the whole mesh:

```json
{
  "mesh_subnet": "10.66.0.0/24",
  "mesh_iface": "wg0",
  "mesh_port": 51820,
  "mesh_privkey_path": "/etc/wireguard/wg0.key",
  "mesh_peers": [
    {"peer_name": "a", "peer_addr": "10.66.0.1", "peer_pubkey": "…=", "peer_endpoint": "a.example:51820", "peer_groups": ["web"]},
    {"peer_name": "b", "peer_addr": "10.66.0.2", "peer_pubkey": "…=", "peer_endpoint": "203.0.113.7:51820", "peer_groups": ["db"]},
    {"peer_name": "c", "peer_addr": "10.66.0.3", "peer_pubkey": "…=", "peer_endpoint": null, "peer_groups": ["web"]}
  ],
  "mesh_policies": [
    {"policy_from": ["web"], "policy_to": ["db"], "policy_protocol": "Tcp", "policy_ports": [{"port_from": 5432, "port_to": 5432}]}
  ],
  "mesh_routers": [
    {"router_peer": "b", "router_network": "192.168.5.0/24"}
  ]
}
```

- **Every host shares** the subnet, the interface name, the listen port and the private key path.
- **A peer's address is declared**, never derived from its position in the list, so adding or
  removing a peer renumbers nobody.
- **A public key travels inline** (it is not a secret; it is collected out of band, e.g. from
  `wg pubkey` on the host after a first run). No private key is in the seed.
- **An endpoint** is `host:port`, the host an IPv4 literal or a name. A name is resolved by `wg`
  when the peer is set, and only then; the peer's `check` does not compare an endpoint given as a
  name (`wg` shows the resolved address), so by default a changed address behind a name is not
  noticed. **`peer_follow_endpoint: true`** (optional, absent from the JSON when unset; since
  `specs/self-hosted-tunnel.md` 7.9) asks every host linking to that peer to follow its name:
  the link carries `link_follow_endpoint` (written only when true) and `hostOp` adds
  `WG.followEndpoint` after the peer, which looks the name up again once the session is stale
  (latest handshake 135 s old, `reresolve-dns.sh`'s rule) and sets the endpoint again when the
  name no longer gives the address in use. `validate` refuses it on a peer without an endpoint or
  with a literal one (`FollowNeedsName`). Unset, no seed, host spec or graph changes.
- **Groups** are free-form labels; **policies** go from groups to groups with a protocol (`Tcp`,
  `Udp`, `Icmp`, `AnyProto`) and, for TCP/UDP only, port ranges (none: every port).
- **Routers** are peers that also carry a network. `0.0.0.0/0` makes a peer the mesh's exit node;
  there is at most one, and its endpoint must be an IPv4 literal (its address is pinned off the
  tunnel, which needs an address, not a name).
- IPv4 only, throughout.

### 2.2 Validation

`validate` returns **every** refusal at once (`MeshError`, rendered by `renderError`), empty when
the seed is sound: a subnet that is not an IPv4 CIDR; a peer address that is not IPv4, or is
outside the subnet; duplicate peer names, addresses or public keys; an endpoint that is not
`host:port` with a port in 1..65535; a policy naming a group no peer belongs to, with ports on
ICMP/any, a bad or reversed range, or an empty side; a router naming an unknown peer or carrying
something that is not a CIDR; one network carried by two routers; two exit routers; an exit
router whose endpoint is not an IPv4 literal. `genHost` also refuses an unknown host name.
Nothing is produced from a refused seed (`genAll` is `Left` the whole list).

### 2.3 The fan-out: `genHost`/`genAll` → `HostSpec`

Pure. For host `me`, the `HostSpec` holds:

- `host_addr`: `me`'s address with the subnet's prefix length (`10.66.0.1/24`).
- `host_peers`, one `PeerLink` per other peer **when at least one of the two has an endpoint**:
  - allowed-ips `addr/32`, plus every network that peer routes;
  - the peer's endpoint, if any;
  - **keepalive 25 s when `me` has no endpoint** (the side that dials out keeps the NAT mapping
    open), none otherwise. `peer_keepalive` (F15 of the tunnel spec) overrides this for every link of
    the host that declares it, `0` included (sent as `persistent-keepalive 0`); unset, it renders nothing
    and is absent from the JSON.
- `host_routes`: every network routed by a linked peer, over the mesh interface; an exit router
  becomes the split pair `0.0.0.0/1` + `128.0.0.0/1` (the real default route is left alone).
- `host_exit_pins`: the exit router's endpoint address, kept off the tunnel.
- `host_forwards`: for a host that is itself a router, the mesh subnet (to masquerade).
- `host_input_rules`: one nft rule per policy whose `to` groups include `me`, accepting from the
  addresses of every peer in its `from` groups (sorted, deduplicated), rendered the way
  `nft list chain` prints it (a one-element set without braces), because `Netfilter.rule`'s
  `check` matches that text.

The `HostSpec` round-trips through JSON, so it is also the per-host directive.

### 2.4 The nodes: `hostOp`

`hostOp reporter binaries spec` is one `wireguard-mesh-host` node over three subtrees:

- **Peers.** `WG.server` (`wg set IF listen-port P private-key FILE`) over `WG.privateKey`
  (generated on the host with `wg genkey` if the file is absent, never read into a report, never
  sent anywhere) and `WG.iface` (`ip link add … type wireguard`, `ip address replace`, `ip link
  set up`; `check` reads `ip -o link`/`ip -o -4 address`). Then one `WG.peerWith (PeerKeyValue
  pubkey)` per link (`wg set IF peer K [endpoint E] allowed-ips A [persistent-keepalive N]`), each
  injected onto `WG.server` itself so it waits for the key and the port (pinned by
  `Test.WrapperOrderingSpec`). A peer's `check` reads `wg show IF dump` and compares allowed-ips
  (as sets), a literal endpoint and the keepalive; fields not declared are not compared. Its
  `down` is `wg set IF peer K remove`.
- **Routing.** `ip route replace NET dev IF` per entry in `host_routes`, after the peers and after
  every exit pin; the pin (`WireGuardVpn.pinHostRoute`) is a `/32` to the exit router's endpoint
  via the gateway the kernel uses for it at `up` time.
- **Forwarding** (routers only). `net.ipv4.ip_forward=1`; in table `inet filter`, a `forward`
  base chain with **policy drop** accepting established/related and anything arriving on the mesh
  interface; in table `inet nat`, a `postrouting` masquerade of the mesh subnet leaving by another
  interface. That forward chain's policy drop applies to everything the host forwards, not only
  mesh traffic: a router that already forwards for something else (containers, a LAN) needs that
  traffic accepted in the same chain by another declaration.
- **Filtering.** A table `inet mesh_IF` of its own with an `input` base chain `mesh-IF` (policy
  **accept**: ssh and everything not arriving on the mesh are untouched), holding in order:
  established/related on the mesh interface, one accept per `host_input_rules` entry, then a final
  drop of whatever else arrives over the mesh. A host with no policy towards it but with peers
  still gets the established rule and the drop; a host with no peers gets no chain.

What `down` and a changed declaration do, which follows from the builtins and is not special to
the mesh:

- **One exception, the tunnel edge only** (`SreBox.TunnelEdge.tunnelTeardown`; the owner's option B
  on escalation `3ca836a5`, features `fbe643eb` and `133a1b15`): the edge's `run down` deletes its
  WireGuard interface (`wg-NAME`, which holds the edge's private key in the kernel) and its own
  `tunnel_NAME` nft table, last, each only if it carries the marker `salmon:tunnel:NAME` that the `run
  up` creating it set; one already gone is nothing to do. The edge's table and its `microdns-web`
  chain also get a `check`, so a deleted table is noticed and re-made. The key file stays. Nothing
  below changes for a mesh host: `hostOp`, `WG.iface` and `Nft.table` are untouched.
- Only the peers have a `down`. The interface, the server settings, the private key, the routes,
  the sysctl and every nft rule have none: `run down` leaves them in place. **Not quite (found
  2026-12-13, feature `f9c8d9ba`):** the Debian package nodes the host declares (`wireguard`,
  `iproute2`, `nftables`) have the `deb` builtin's `down`, `apt-get remove -q PKG`, and the private
  key's directory node had its `FS.dir` `down`; a spoke's first `run down` over ssh ran both (apt failed
  only because it asked for confirmation). The tunnel's `spoke` directive wraps `hostOp`
  (`TunnelTurnup.spokeOp`) to keep the packages, as the edge keeps its own. Since escalation
  `adaf4623` (option C, 2026-12-20) no `deb` node removes anything on `down` unless its graph opts in
  with `packagesRemovedOnDown`.
- **The private key and its directory are kept** (feature `4c2a80a0`, the owner's answer, after the
  first end-to-end Layer 3 run failed on the key's directory): `hostOp` declares the key with
  `WG.privateKeyKept`, which stands on a `shared-directory` node for the key's directory, created if
  missing and never removed. `run down` succeeds and leaves the key; a later `up` finds it (its
  check is the file being there) and reuses it, so the public key in the seed still matches. An
  existing mesh renders one node differently (`directory` DIR becomes `shared-directory` DIR) and
  nothing restarts. Run at Layer 0 only; the VM spec asserts it but has not been re-run.
- A peer dropped from the seed is removed by `run serve`'s ledger (its node is retracted, so its
  `down` runs) or by a `run down` of the old directive. **Under a plain `run up` of the new
  directive it stays on the interface**; `WG.peersExactly` (section 4) is the node that fixes
  that, and the mesh does not use it yet.
- A dropped policy's nft rule, or a dropped route, stays in place under every driver (no `down`).
- `WG.server`'s `check` compares the interface's listen port and public key with the declared port
  and the key file: a satisfied node is not re-applied by `run up`, and under `serve` an interface
  re-created without its key gets it back.
- The interface does not survive a reboot; under `run serve` the tending loop re-creates it from
  `WG.iface`'s `check`.

### 2.5 Delivery

`hostDocument docid spec` wraps a host's `HostSpec` as a pull-mode `Document` with one inline
directive. The publisher signs it and publishes it under a label named for the host; the host
runs `run serve --follow REGISTRY --label HOST` (`specs/pull-mode.md`). A peer added to or removed
from the seed is then a small diff the ledger brings up and down, which is why `peerWith` has a
`down`. No `salmon-apps` binary wires a seed to a directive or to documents yet: a caller writes
its own `Configure` (or the tunnel's turnup does, F6).

### 2.6 What the mesh does not do

- No secret leaves a host; no private key is generated anywhere but where it is used.
- No NAT traversal, no relay, no roaming: two endpoint-less peers have no link.
- Policies govern traffic **to** a host on the mesh interface; traffic a router forwards is
  governed by the forward chain above, not by policies.
- No IPv6, no preshared keys, no MTU or fwmark settings.
- No UPnP mapping of the listen port (compose `PortMapping.portMapping` yourself).

## 3. `Nodes/PortMapping.hs`: one UPnP-IGD mapping

`portMapping reporter upnpcBinary PortMap{name, internal address, internal port, external port,
protocol, lease seconds}` keeps one mapping on the LAN's gateway through `upnpc` (miniupnpc).

- **Shape.** UPnP has no "set" verb, so it is the `Netfilter.rule` shape: `check` reads `upnpc -l`;
  `up` adds (`upnpc -e salmon:NAME -a ADDR IPORT EPORT PROTO LEASE`) only when the listing says the
  mapping is absent, points elsewhere under our marker, or has a quarter or less of its lease
  left; then it **lists again** and throws unless the mapping is there, because `upnpc`'s exit
  status is not trusted to reflect a gateway's refusal.
- **Identity.** The `Ref` is `("upnp-map", protocol, external port)`, the gateway's own key. A
  mapping on that port pointing at another target with another description is **refused**
  (`Taken`), never taken over. `down` deletes only a mapping whose description is our marker
  `salmon:NAME` (and verifies it is gone); an unmarked one is refused.
- **No gateway** (nothing answered, or a UPnP device that is not an IGD) is `Unknown` for
  `check` (a rebooting router is fixed by time; `serve` keeps looking) and a throw for `up`/`down`.
- **Double NAT.** A gateway whose own external address is private or CGNAT makes the mapping
  unreachable from the Internet: `check` answers `Failure` and `up` refuses, rather than
  reporting success for a mapping nobody can use.
- **The lease must be positive** (a permanent lease is not portable across routers); `up` throws
  otherwise. Routers forget mappings on reboot and leases expire; `check` notices, and under
  `serve` the tending loop re-adds.
- UPnP is unauthenticated on the LAN side and opens a port to the Internet: the node says so in
  its `help`/`notes`, is one port per node, and no recipe adds it by default.
- The pure parsers (`parseGateway`, `parseMappings`, `classifyAddress`) live in
  `PortMapping/Upnpc.hs` and are reused by `salmon-report`'s hairpin probe
  (`salmon-apps/src/Report/Hairpin.hs`). `gatewayExternalAddress` reads the IGD's external
  address (`upnpc -s`) for a caller that would rather not guess.
- Not done: NAT-PMP/PCP (`natpmpc`), a gateway-address `Dynamic`.

## 4. `WG.peersExactly`: the whole peer set of a dedicated interface

Added for the tunnel (F3 of `specs/self-hosted-tunnel.md`), in `Nodes/WireGuard.hs` beside
`peerWith`. It answers the gap of 2.4: under a plain `run up`, a peer dropped from a declaration
stays on the interface.

```haskell
peersExactly :: Reporter Report -> Track' (Binary "wg") -> Track' (Binary "ip")
             -> DedicatedIface -> [PeerKey] -> Op
data DedicatedIface = DedicatedIface {dedicatedName, dedicatedListenPort, dedicatedAddress}
```

- **It only removes.** Every peer in `wg show IF dump` whose public key is not among the declared
  `PeerKey`s (inline values, or key files read at `check`/`up` time) is removed with `wg set IF
  peer K remove`. Adding and updating stay `peerWith`'s job.
- **Identity guard.** It takes over a whole peer set, so the interface must be provably the one
  salmon made: the dump's interface line must carry the declared listen port and `ip -o -4
  address show dev IF` must list the declared address. Otherwise `check` answers `Failure` and
  `up` throws, and nothing is removed (an operator's own `wg0` is never emptied by name alone).
- `check`: `Success` with no undeclared peer, `Failure` naming how many and their public keys,
  `Unknown` when the dump, the addresses or a declared key file cannot be read. `up` is
  idempotent and throws on any failed removal. `down` does nothing: a prune has no inverse.
- **No secret in text.** `help`, `notes` and reasons name the interface, port, address and the
  declared public keys (or key file paths), never the dump, whose first field is the private
  key. `notes` list the declared keys, so a changed set changes the representative.
- **No edge of its own.** The node does not order itself after the interface or the peers; a
  caller that wants the prune after the declared peers are set injects those edges.
- The decision is the pure `planPrune`/`pruneCheck`.
- `SreBox.WireGuardMesh` does not use it. Its callers are the hubs of `SreBox.TunnelEdge` and
  `SreBox.PublicSites` (experimental package).

## 5. `Nodes/Netbird.hs`: a NetBird peer

`peer reporter netbirdBinary setupKeyTrack Enrolment{setup key file, management URL, hostname}`
enrols the machine with `netbird up --setup-key-file FILE [--management-url U] [--hostname H]`.

- **The effect site is the machine's one daemon** (`Ref` `("netbird-peer", "default-daemon")`),
  so two declarations collide in the fold instead of fighting.
- `check` is the pure `interpretStatus` over `netbird status --json`: connected (to the declared
  management URL, compared leniently by `sameManagement`) is `Success`; connecting is `Unknown`;
  a daemon that cannot be reached is `Failure`.
- **Never moved.** A peer connected to another management server is a `Failure` for `check` and a
  refusal (`EnrolledElsewhere`) for `up`; re-enrolling is the operator's decision (`netbird down`
  on purpose).
- **The setup key** is a pre-provisioned file named in argv as a path only, read at `up` time
  (an empty file is refused before anything runs, since the client would fall back to an
  interactive login), and its bytes are replaced in both output streams of a failed `netbird up`
  before they reach a report or the `CommandFailed` (`runRedacted`/`redact`).
- `down` is `netbird down`; the peer stays registered on the management server and its local
  state stays on disk.
- `netbirdRepository`/`package` install the client from upstream's apt repository (key file and
  fingerprint are the caller's); the package's post-install script installs and starts the
  daemon's service, so no unit is written.
- The management server it enrols against can be self-hosted with `SreBox.NetbirdControlPlane`
  (experimental package; see its notes, it has never been started).
- Not done: a non-default daemon address, deregistering a peer.

## 6. What has been run, and what has not

| Piece | Run | Not run |
|---|---|---|
| `WireGuardMesh` generator | Layer 0, `Test.WireGuardMeshSpec`: full mesh, a peer without an endpoint, two endpoint-less peers, renumbering, a router, an exit node, policy rendering (single port, ranges, ICMP, any), every refusal, JSON round-trips | — |
| `WireGuardMesh.hostOp` | Layer 0, `Test.WrapperOrderingSpec`: the folded graph of a three-peer host, every peer waiting for `wireguard-server`, no conflict; the key on a `shared-directory` node whose `down`, with the key node's, leaves a key and its directory in place (feature `4c2a80a0`). Layer 3, `Test.WireGuardMeshVmsSpec`, once on 2026-12-19 on rootless trees (see `resources/module-notes.md`): every step passed but the final `down`, which failed on the key's directory; that is what feature `4c2a80a0` changed, and the spec has not been re-run since | no Layer 2 test; the Layer 3 run above is the only time the recipe's commands ran on a host (it was written without qemu, which is why this cell used to say "never run"), outside its use as a hub by `salmon-tunnel` and `salmon-sites`; no binary unfolds a whole mesh |
| `hostDocument` | JSON round-trip of the `HostSpec` | never published, signed or followed |
| `WG.peersExactly` | Layer 0, `Test.WireGuardSpec`: hand-written dumps (keep, remove, empty declared set, no peers), refusals on another port, another address and a missing interface line, no private key in any plan, `help`/`notes` of the built node | on its own against a real `wg` interface: it ran as part of the tunnel edge (Layer 2, `Test.TunnelLayer2Spec`); not wired into the mesh |
| `PortMapping` | Layer 0, `Test.PortMappingSpec`; two real `upnpc` captures (no device answered; a device that is not an IGD) | the IGD listings are written from `upnpc.c`'s format and were never captured from a live router; no mapping was ever added or deleted on a gateway |
| `Netbird` | Layer 0, `Test.NetbirdSpec`: flags, JSON field names and `daemonStatus` values read in upstream's client sources (v0.80.0), hand-written status fixtures, redaction | nothing run against a daemon or a management server; the spelling of `management.url` in real output, whether the client ever echoes a key, and the release that introduced `--setup-key-file` are unobserved; an enrolment against a real management server is still owed |

### 6.1 A defect found while writing this

`Nodes/Routes.hs`' `route` keys its `Ref` on `(device, via)` and **not on the destination**. Two
routes over the mesh interface with no gateway therefore share one `Ref`, and the fold keeps the
last one and reports the other `Conflicting`. In the mesh this happens whenever a host has two or
more entries in `host_routes`: always for a host reaching an exit node (`0.0.0.0/1` and
`128.0.0.0/1`), and for a host reaching two routed networks. Checked in `cabal repl` on the
folded `hostOp` of a host reaching an exit router: one conflict, `route 128.0.0.0/1 dev wg0` kept
and `route 0.0.0.0/1 dev wg0` dropped, so half of the default traffic would not enter the tunnel.
`WireGuardVpn`'s client (`routeAllTraffic`, the same split pair) has the same collision by
reading (not checked in the repl). It is not fixed here: fixing it
changes the `ref` of every existing `ip-route` node, which CLAUDE.md asks to do deliberately, so
it was filed as its own work. **Fixed since:** the owner chose new refs everywhere; the `Ref` is
now `(destination, device, via)`, `Test.RoutesSpec` covers the exit host and the VPN client, and
existing hosts see each route re-applied once (see `resources/module-notes.md`).

## 7. Open work

- Wire `WG.peersExactly` into `hostOp` (opt-in, rendering nothing when off) or leave it to callers.
- A `salmon-apps` binary from seed to documents,
  and a Layer 2 test (two or three network namespaces or containers with kernel WireGuard).
- NAT-PMP/PCP in `PortMapping`; a NetBird enrolment against a running management server.
