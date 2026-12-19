# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

## What this is

Salmon is a Haskell library/toolkit for expressing infrastructure/provisioning/CI-CD operations
("xyz-dependencies") as DAGs of idempotent operations ("ops"), with uniform up/down/check
semantics regardless of whether a node is as small as "create a file" or as large as "turn a server up".

## Packages (cabal multi-package project)

- `salmon-core` — the core library: the `Graph`/`OpGraph` DAG representation and evaluation
  primitives. No IO-heavy deps; kept minimal on purpose.
- `salmon-ops` — IO-heavy primitives for provisioning/CI-CD tasks (files, systemd, debian
  packages, podman, postgres, wireguard, certificates, ssh, etc.), plus the CLI plumbing
  (`Salmon.Builtin.CommandLine`) that all salmon-based binaries use. Tries to stay light on
  cabal deps but allows heavier deps for genuinely deep tasks (e.g. cert generation/signing).
- `salmon-ops-recipes` — higher-level, opinionated "recipes" built out of `salmon-ops` builtins
  (e.g. `SreBox.PostgresMigrations`, `SreBox.PostgresPair`, `SreBox.MicroDNS`). This is where
  conventions get enforced (e.g. whether migrations ship and run locally vs. via a remote
  connstring). Kept deliberately free of heavy/unstable dependencies.
- `salmon-ops-recipes-experimental` — recipes that need heavier or less-stable dependencies:
  `SreBox.KitchenSinkBlog`/`SreBox.KitchenSinkMultiSites` (pull in the `kitchen-sink` library) and
  `SreBox.GeneratedSite` (builds/publishes kitchen-sink-generated sites via `SreBox.CabalBuilding`),
  plus `SreBox.CertSigning` and the `Salmon.Builtin.Nodes.Acme` builtin (pull in `acme-not-a-joke`),
  and `Salmon.Builtin.Nodes.PgTurret` (no heavy dependency: it is here because the extension it
  configures is a 0.0.0, and nothing enables it) and `SreBox.NetbirdControlPlane` (no heavy
  dependency either: it is here by the owner's decision, and nothing has run it). The package has
  a test suite, Layer 0 plus one Layer 2 group (ACME against pebble, see "ACME over microdns, tested
  against pebble"), which runs its tests one at a time (see "`SreBox.NetbirdControlPlane`").
  Split out of `salmon-ops-recipes` so that package's build stays fast; **not** part of the
  default `cabal.project` package set — it's only built via `cabal.perso.project` (see below).
- `salmon-apps` — blessed, project-useful binaries built from the above (e.g. `salmon-migrator`,
  see `Migrator.hs` / `MigratorApp.hs`; and `salmon-pgpair`, see `PgPair.hs`, whose directive is
  simply a `SreBox.PostgresPair.Pair` — moving a primary is then an edit to one word of the seed).
  `salmon-fleet` (`Fleet.hs`) is the odd one out: not a salmon binary in the seed → directive
  sense but the reader's side of `run serve --status-sink` — `salmon-fleet status DIR` folds a
  directory of status documents into one line per host (`Salmon.Actions.Fleet` is the fold; the
  binary only parses flags and prints). It never writes.
  `salmon-tui` (`Tui.hs`) is the other reader: a `brick` terminal over `Salmon.Client` (below)
  against `run serve --http PATH`'s socket, or `--http-tcp`'s listener given `https://HOST:PORT
  --token-file FILE [--cacert FILE]` — `salmon-tui PATH` reads `/dag` once, follows
  `/events`, and draws the node table with a `:` command line that is the only thing on the
  screen that touches the loop. `brick`/`vty` are dependencies of this package alone.
  `salmon-report` (`Report.hs`) is a read-only capabilities report: `config --name N --tcp H:P --echo URL` then `run report [--json]`. Probes are ordinary `Op`s whose `check` files a `Finding` (question, yes/no/unknown, evidence, method) in a `Collector`; its private driver evaluates every `check` concurrently with a per-probe timeout and never calls `up`. No third-party default (the external address comes from the gateway or a declared `--echo`); the filtering half of the NAT type is not done; the `natpmpc` parser's no-answer case is pinned by one captured run (`salmon-apps/test/fixtures/natpmpc-no-answer.txt`: natpmpc 20230423, public-address request only, against a home router without NAT-PMP, gateway redacted to 192.0.2.1); its answer case (`Public IP address : A`) is still hand-written, no NAT-PMP gateway was available. That run took about 128 s to give up (nine retries, 250 ms doubling), longer than `run report`'s default 10 s `--timeout`, so against such a gateway the probe reports `unknown` (timeout) rather than `no` unless `--timeout` is raised.
  Port probes (`--nmap HOST:PORTS`, repeatable, pure half in `Report/Nmap.hs`): one unprivileged connect scan per
  declared target (`nmap -sT -Pn -n -oG - -p PORTS HOST`, shared by that target's probes through `once`) and one finding
  per port: open is `yes`, closed is `no`, filtered is `unknown` with its meaning (`-Pn`, so a host that is away shows
  as filtered ports, not as "down"). Nothing is scanned unless declared: no default target, no default port list. A
  declaration is one host (a name, an IPv4 or a bracketed IPv6 address) and at most 128 ports; what nmap would expand
  into several hosts (`/24`, `1-9`, `*`, lists) or read as an option is refused at graph build as one `unknown` finding
  that runs nothing, and the `-p` value is re-rendered from the parsed numbers. `Spec`'s `FromJSON` is hand-written so
  a directive from before `specNmap` still reads. The parser's open/closed/ignored-state/IPv6/unresolved fixtures were
  captured from loopback scans (nmap 7.94SVN) and the binary was run end to end against loopback; the filtered
  fixture is hand-written, and no scan of another host, of UDP, or as root (where `-sT` is still forced) has been run.
  STUN probes (`--stun HOST:PORT`, repeatable, pure half in `Report/Stun.hs`, no library and no tool: the request is
  the 20-byte Binding header, RFC 8489): one finding per declared server (the mapped address it saw; silence or an
  error response is `no`, a name that does not resolve or a declaration that does not parse is `unknown`) and one on
  the NAT's *mapping* (RFC 4787). All servers of an address family are asked from one UDP socket (`scanStunWith`,
  shared through `once`), since comparing mappings means one local port: differing mapped addresses are `no`
  (destination-dependent, "symmetric"), equal ones are `yes` only across two distinct server *addresses* (two ports of
  one address leave it `unknown`, as does a single answer, and the evidence says to declare a second server), and a
  mapped address equal to the local one is `yes` as "nothing translates". A `yes` needs every family that answered.
  No default server and no default port; a name is resolved to one address and only it is sent to; the
  `OTHER-ADDRESS` a server advertises is printed and never contacted (it is not declared); an answer counts only from
  the address asked with the request's transaction id (12 bytes of `/dev/urandom`); integrity/fingerprint attributes
  are not verified. Filtering behaviour (needs `CHANGE-REQUEST` and a two-address server) is not looked at. Run
  against: the RFC 5769 response vectors, hand-built messages, and stand-in responders on `127.0.0.1`/`127.0.0.2` (in
  the spec, and the binary end to end against a throwaway loopback responder). **No real STUN server was contacted
  and no real NAT was exercised**: the translated cases are responders that lie about the address they saw, and IPv6
  has only the parser's vector, no exchange.
  DNS setup probes (`--domain D [--ns S]... [--zone PROJECT/ZONE] [--record [TYPE:]NAME[=V,..]]... [--resolver ADDR]`,
  pure half in `Report/Dns.hs`): the NS set the *parent's* servers hand out against the expected set (unregistered / no
  delegation / not delegated / partly / delegated); whether each expected server holds the zone (`aa`) and they agree on
  NS and SOA, which is how a deleted-and-recreated zone shows; and each declared name asked of the zone's servers and of
  a resolver (the system's unless `--resolver`), telling "wrong record" from "not propagated". The expected set is
  `--ns`, else `CloudDns.readNameServers` on `--zone` (a `gcloud ... describe`, read once per report), else every
  verdict is `unknown` with the handed-out set as evidence. All of it is `dig`; that gcloud read has not been run.
  CAA probe (`--domain D --caa ISSUER`, repeatable, the self-hosted tunnel's preflight, F11 of
  `specs/self-hosted-tunnel.md`; pure half in `Report/Caa.hs`): one finding per declared CA, "may ISSUER issue for D and
  `*.D`?". It is the RFC 8659 walk a CA does, asked of the resolver (`--resolver`, else the system's), one `dig CAA`
  per name from D (a `*.` stripped) up to its TLD: an empty NOERROR or NXDOMAIN climbs, the first CAA set found is the
  relevant one. For D only `issue` counts; for `*.D` `issuewild` when the set has any, else `issue`; no record of the
  tag that counts is "any CA may". No CAA anywhere is `yes` with the recommendation as meaning; a set that leaves the CA
  out is `no` with the exact record(s) to add; a critical flag on an unknown tag is `no`; SERVFAIL on a name is `no`
  (Let's Encrypt refuses on a failed lookup); a timeout, a resolver answering REFUSED, or record data that does not
  read as CAA (`\#` generic encoding) is `unknown`. `accounturi=`/`validationmethods=` are printed, not judged (the
  report does not know the account); DNSSEC is not checked; each declared CA walks separately (no `once`).
  `DomainSpec`'s `FromJSON` is now hand-written so a directive from before `domCaa` still reads; without `--caa` the
  report has the same probes as before. **Run:** Layer 0 (parser, walk over hand-written answers in `Identity`,
  permissions, verdicts, old-directive decoding) and one fixture captured by hand
  (`salmon-apps/test/fixtures/dig-caa-letsencrypt-org.txt`: dig 9.20.24, `CAA letsencrypt.org @1.1.1.1`, 2026-12-11),
  and the binary end to end (`config ... --caa letsencrypt.org`, `run report`) with a stand-in `dig` on `PATH`.
  **Not run:** the probe against any real resolver end to end, a SERVFAIL from a real zone, a CNAME'd name, a
  microdns-served zone, and a CA actually refusing.
  Inbound probes (`--inbound HOST:PORT[@LISTEN]`... `--vantage-ssh [USER@]HOST`... `[--vantage-ssh-config FILE]`, pure
  half and the listener in `Report/Inbound.hs`): each declared second machine is asked, over the operator's own `ssh`,
  to open a TCP connection to each declared external address and port; one finding per (target, vantage). The vantage
  runs one fixed command (`remoteCommand`: bash `/dev/tcp` under `timeout 4`, ending with its exit status on a marker
  line) in which only the host and port vary, both re-rendered from a strict alphabet (`Nmap.checkHost`) and parsed
  numbers; the destination is `[USER@]HOST` only and follows `--`. `ssh` runs with `BatchMode=yes` (a login that would
  prompt fails), `ConnectTimeout=4`, `-T` and a closed pipe for stdin; keys, ports, jump hosts and host keys are ssh's
  configuration (or the `-F` file), never read here. Connected is `yes`, refused or unanswered is `no` with its
  meaning, and a vantage that could not be asked or has no route is `unknown`. Without `@LISTEN` a `yes` only says
  *something* accepted at that address (the finding says so). With `@LISTEN`, `main` (`withInbound`, not `probesFor`)
  holds a listener on that local port, on every address, for the length of the report; it hands a random one-time
  token to whoever connects, and only a vantage that reads it back is a `yes` ("arrived at this host"); the token is
  not a credential and still stays out of findings and argv. A local port that cannot be bound is `unknown` and the
  vantage is not asked. `specInbound` defaults to empty, so older directives read and render the same probes. The two
  timeouts add up to 8s against the default `--timeout 10` per probe: a slow ssh login needs a larger `--timeout`.
  **Run:** Layer 0, plus the vantage's command run locally (`sh -c`, bash 5.2) against loopback listeners in the
  suite, and the binary end to end on loopback with a stand-in `ssh` on `PATH`. **Not run:** any real `ssh`, any
  second machine, any connection through a router or NAT; the timed-out, no-route and ssh-failure outputs are
  hand-written fixtures; a vantage whose login shell is not POSIX-like, or without bash/`timeout`, shows as `unknown`
  by design but was not tried. An HTTP "connect-back" service as the vantage is not done: there is no such service
  contract to speak to yet.
  Hairpin probes (`--hairpin [ADDR:]PORT[@LISTEN]`, repeatable, pure half and the one TCP connection in
  `Report/Hairpin.hs`): does a connection from this host to the gateway's external address and an *already mapped*
  port come back in? One finding per declared target. The probe opens no mapping and changes nothing on the gateway:
  it makes one TCP connection (3s to connect, 2s to read, nothing written) and reads `upnpc -l` (skipped with
  `--no-upnp`). The address is the declared `ADDR` (a dotted IPv4 literal, never a name), else the gateway's
  `ExternalIPAddress`, else the declared `--echo`'s answer (asked only then). With `@LISTEN` the report's own token
  listener (`Inbound.withListener`) is held on that port and the connection reads the token back. The judgement
  (`judgeHairpin`, evidence in, verdict out) is deliberately narrow. `yes`: the token read back, or, without a
  listener, an accepted connection on a port the gateway lists as mapped (the finding says no token was exchanged).
  `no`: only when the gateway lists the mapping as leading to this host *and* the listener's port, the listener saw
  nothing, and the connection was refused or answered by something else. Everything else is `unknown` with its
  evidence: no external address, a timeout (a firewall on either side looks the same), no route, a refusal or a
  foreign answer with no listed mapping to the listener, an address this host holds itself (`hairpinBlocked`: the
  UDP-connect route lookup says the connection would leave from that same address) or a loopback one, a local port
  that could not be bound; no address, an own or loopback address and an unbound port connect to nothing. So without UPnP a `no` cannot be reached, and a
  hand-made forwarding (not in `upnpc -l`) gets a `yes` only through `@LISTEN`. The refused-`no` carries its caveat
  in the meaning (a rejecting firewall on this host looks the same): an owner who wants that `unknown` flips one
  branch. `main` now holds the listeners of inbound and hairpin targets together (`withReportListeners`), so both may
  name one local port; they then share its token and its list of peers, which can only turn a hairpin `no` into
  `unknown`. `specHairpin` defaults to empty: older directives read and render the same probes. A slow `upnpc` discovery plus a 5s echo plus the connection can exceed the default
  `--timeout 10`. **Run:** Layer 0 (HUnit and QuickCheck properties over the declaration parser, the listing view,
  the address choice, the judgement and the token reader), the real `connectAttempt`/`localAddressToward` against
  loopback listeners in the suite with a loopback port *standing in* for the gateway's external port, and the binary
  end to end with `--no-upnp --no-natpmp` on loopback and unparseable targets (all `unknown`, as they must be).
  **Not run:** any gateway, any NAT, any real hairpin, `upnpc -l` itself (its listing is hand-written from
  `upnpc.c`'s format, as in `Test/PortMappingSpec.hs`), the echo fallback over HTTP, a connect timeout and a
  no-route error (those `Attempt`s are only fed to the judgement by hand).
  `salmon-docs-sync` (`DocsSync.hs`) is salmon on its own repo: `check` fingerprints the tracked inputs of
  `website/scripts/build-site.sh` against `docs/.docs-sync-stamp`; `up` rebuilds `docs/`, stamps, commits and pushes it.
  `salmon-toy-qemu-pg-ha` (`QemuPgHaToy.hs`) is the same pair on three qemu guests it makes for
  itself, with a client that keeps writing while the primary moves: a demo of
  `specs/pg-switchover.md`, and the throwaway-validation counterpart to `salmon-gcp-toy`. Its two
  seeds split along the only line that matters — `prereqs` is the part that needs root
  (debootstrap, an initrd that can mount a 9p root, handing `/etc/ssh` to whoever runs the rest),
  and everything after it is an unprivileged user with two capabilities granted once. Splitting
  them is also what makes the demo a demo: `prereqs` is slow and rarely changes, `up` is the one
  you re-run, and re-running it with one word changed is the whole show.
  It is also the one VM harness meant to be **driven live through `run serve --http`**
  (`salmon-apps/scripts/qemu-pg-ha-serve.sh`, `resources/postgres-pair.md` "Driving it live"): guests
  booted once and held, the next step of a scenario one `POST /command`. Four seeds exist for that:
  `guests` (the machines without the pair — the same nodes `up` declares, so a second holder that
  keeps them booted while the pair is retired), `writer` (the client as a `managed` action, since a
  one-shot client's `up` would hold the pass that is meant to move the primary under it; its tally
  is the `output` stream), and two faults as declarations whose `up` injects and `down` heals:
  `frozen --machine M` (`Qemu.pause`/`resume`, checked with `Qemu.runState`) and `partition --machine
  M --from N` (a blackhole route over ssh; never from the host, whose heal would travel the cut
  path). Load-bearing: moving the primary under `serve` is `up` of the new declaration *then* `down`
  of the old (a seed is its directive, so the two are briefly both live and the role node is
  `Conflicting`, newest wins) — `only` would retire guests, writer and faults too; the two
  declarations differ in the role node's representative alone, which `Test/QemuPgHaToySpec.hs` (in
  `salmon-apps`' test suite) asserts along with the overlap of the other seeds; the "answers ssh"
  node asks the monitor and fails at once for a paused guest, because `stopTending` waits for an
  `up` in flight and two minutes of polling would hold the line that resumes it; and a
  `--may-discard` left declared is a standing licence the tending loop will use. `Qemu.runState`
  reads `info status` off the human monitor (`interpretStatus`, pure; `Test/QemuShutdownSpec.hs`
  runs it and `pause`/`resume` against a real qemu process with no guest). **Not run with guests
  booted**: the session, the route inside a guest, the writer against a live pair.
  `salmon-cloudrun` (`Cloudrun.hs`) is a Cloud Run turnup from one JSON file (`config --file F`): services deployed
  from images already in a registry, each with its account (`{"create": ID}` or `{"email": A}`), plain `env`,
  `bind_secrets` (a variable or a mounted file, `secret`, `version` defaulting to `latest`), the top-level `secrets`
  the turnup itself makes (optionally filled from a `source_file`), and an optional regional external balancer with
  one serverless backend per routed service (`default_service`, `hosts`/`paths`, existing regional compute
  certificates by name). The directive is the declaration with its defaults written out (`Turnup`, hand-written JSON:
  **an unknown key is refused**, since a misspelt one is a setting silently dropped; `loadTurnup` makes a relative
  `source_file` absolute from the file's directory). `turnupProblems` collects every refusal (names GCP would refuse,
  duplicates, a binding or route naming nothing, two bindings on one variable or two secrets in one mount directory,
  an env value holding a comma since `--set-env-vars` splits on it, a balancer in front of an `internal` service, and
  `albProblems`); `config` refuses on any, and a hand-written directive with one becomes a single failing node and no
  resource. Load-bearing: **`run down` deletes only the services and the balancer.** Services carry
  `salmon-turnup=NAME` (`CloudRun.croOwner`, below); the secrets, service accounts, IAM grants, proxy-only subnet and
  APIs are *kept* (`keptNode`/`keptSecret` blank the builtin's `down` and say so in `notes`), because none carries a
  proof of who made it, a secret is data, and a grant or the one proxy-only subnet of a network may be shared.
  `keptSecret` is an `fmap` over the whole secret sub-graph on purpose (the version node declares the secret beneath
  it, and the copy declared beside it for the API edge must stay the same representative): it rewrites only nodes
  carrying the builtin's "destroys every version" note, so `gcloud`'s node is untouched. A service's account is granted
  `secretAccessor` on each bound secret unless `grant_secret_access: false`; every node sits on the optional
  `account` assertion. No secret byte is in the file, the directive, a node's text or argv. **Layer 0 only**
  (`Test/CloudrunSpec.hs`: parser, refusals, folded graph, the deploy's argv; `config` and `run tree` were run by hand
  on the documented example). No node's `up`, `check` or `down` has been run, with or without a stand-in, so the kept
  `down`s are asserted through their notes, not by running them. **Not run against a real project**; a live run still
  has to cover: `--update-labels` on a first deploy and the label showing in `metadata.labels`; `run services list
  --filter metadata.name=N --format=json --region R` returning `[]` for an absent service; several plain variables
  through one `--set-env-vars` per variable; a mounted file and a variable from secrets, with the grant landing before
  the deploy reads them (IAM propagation); the deployer's `actAs` on a created account; a serverless NEG behind the
  regional balancer end to end, HTTPS with an existing certificate included; `run down` then a second `run up`
  finding the kept secrets, accounts and subnet; and a foreign service of the same name being refused.
  Not done: building/pushing the image (`SreBox.Gcp.CloudRunDeploy`), Certificate Manager certificates and their DNS
  records, alerts, ownership marks on secrets and accounts (which is what would let `down` remove them).

`SreBox.WireGuardMesh` (in `salmon-ops-recipes`) is a WireGuard mesh declared once (`MeshSeed`: peers with declared
addresses, inline public keys, optional endpoints, groups; policies; routers) and unfolded by the pure `genHost`/`genAll`
into one `HostSpec` per host, which `hostOp` turns into nodes and `hostDocument` wraps as a pull-mode document (one inline
directive, label = host). Refusals are collected, not first-found (`validate`). It ships no secret: each host generates
its own private key and public keys travel in the seed. Policies are an input chain on the mesh interface only
(established, one accept per policy, final drop); an exit router's endpoint must be an IPv4 literal. Not done: the UPnP
node, a `salmon-apps` binary, a Layer 2 test. See `specs/wireguard-mesh.md` (written after the fact, F13 of the
tunnel spec; its section 6 is the run/not-run table).

**The Layer 3 mesh test (`Test.WireGuardMeshVmsSpec`) is written and has never run.** Two qemu guests
(`testVmAddr5`/`testVmAddr6`, new, so it shares no address with the Postgres specs) run
`salmon-wireguard-mesh-fixture` (`salmon-ops-recipes/fixtures/`, on the suite's PATH via `build-tool-depends`) copied over
ssh: `pubkey` makes the private key on the guest (`WG.privateKey`/`WG.publicKey`; only the public half comes back,
checked by `readPublicKey`), `up`/`down` run `hostOp` on a `HostSpec` made on the host by `genHost`, and `rootfs` builds
the two guest trees (`/var/lib/salmon-test-vms/wg-{left,right}/root`: `vmEssentials` plus wireguard-tools, nftables,
iproute2, procps, iputils-ping). The spec asserts ICMP both ways with a recorded handshake, TCP 22 through where a policy
allows it and dropped where none does, a second `up` leaving the peers alone, a **bridge-level** partition (the right
guest's tap taken off the bridge with `ip link set TAP nomaster`, the new `LinuxBridge.SetNoMaster`, exposed as
`Harness.detachFromBridge`/`reattachToBridge`; `VmAccess` now carries `vmTap`) held 190 s, past Reject-After-Time, after
which traffic must come back through a handshake at least 180 s newer than the last one before it, and `down` emptying
the peers. Its Layer 0 half (`tests`: the seed, the key reader, the `nomaster`/`master` argv, QuickCheck over random key
and address pairs and the `HostSpec` JSON trip) ran. **Not run (2026-12-16):** the VM half; the machine it was written on
has no `qemu-system-x86_64` (and no sudo to install it, nor to build the rootfses), so it skipped. Unverified with it:
that `hostOp`'s commands and nft text work on a host at all, that `ip link set nomaster` through `capsh` works
unprivileged, and the timings. **A known blocker for the whole guest-fixture approach on a newer host:** a binary linked
on that machine (Ubuntu, glibc 2.43) needs `GLIBC_2.43` for `acosf`/`asinf`/`sinhf`/... (`objdump -T`; GHC's `base`
references them), and a Debian stable guest has 2.41, so the fixture would not load there. The replication fixture of
the Postgres specs is in the same position. Building the fixture where the guest's libc is (a container of the guest's
suite) or a guest suite at least as new as the build host is what a first real run needs.

**`Routes.route`'s `Ref` is `(destination, device, via)`** (the destination as rendered: `default` or the raw
network, so `Default` and `RawNetwork "default"` are one site). It used to be `(device, via)`, so two routes over one
device and gateway collided in the fold: a mesh host reaching an exit router kept `128.0.0.0/1` and dropped `0.0.0.0/1`
(reported `Conflicting`, checked in `cabal repl`), and `WireGuardVpn.clientVpn`'s full tunnel kept `0.0.0.0/1` and
dropped `128.0.0.0/1` (seen in the test below, run against the old ref). The
owner chose new refs everywhere over an opt-in: **every existing `ip-route` node gets a new `Ref`**, so a host already
converged sees each of its routes as a new node once (`ip route replace`, the same command, so the kernel table ends
the same) and, under `serve`, the old ref retired (its `down` is a no-op: `route` has none). `help` is unchanged.
Layer 0 only, `Test.RoutesSpec`: two routes over one device and gateway stay two nodes, the mesh exit host and the
VPN client each fold to both halves with no conflict; three of its four cases fail against the old ref (the fourth,
one route declared twice stays one node, passes on both). No hash-pinned spec changed. No `ip` command was run.

**Per-peer keepalive (F15 of the tunnel spec).** `PeerDecl.peer_keepalive :: Maybe Int`, last field. Unset, a host's
links are what they were (25 s on every link when the host has no endpoint, none otherwise), and the field is absent
from the JSON (hand-written `ToJSON`, same keys in the same order as the generic one; the generic `FromJSON` reads a
missing field as unset), so existing seeds, their `HostSpec`s and every node they render are unchanged. Set, the value
is put as is on **every** link of that host, whether it has an endpoint or not; `0` is kept as `Just 0` (rendered
`persistent-keepalive 0`) rather than mapped to unset, because `wg set` without the word leaves a running keepalive in
place. `validate` refuses a value outside 0 to 65535 (`BadKeepalive`). Alongside, `WG.interpretWgDump` now takes a
declared `0` as matching the dump's `off` (before, a declared 0 never matched, so its `check` failed on every pass).
The peer node's `help`/`notes` did not show the keepalive at first, so under `serve` a changed keepalive was seen only
through the node's `check`; see the next paragraph.
**Run:** Layer 0 only (`Test.WireGuardMeshSpec`'s `keepalive` group, 8 cases; `Test.WireGuardSpec`'s argv and dump
cases, 4; with `WrapperOrderingSpec`, 74 passing).
**Not run:** `wg` with any of it; whether `wg show dump` prints `off` for 0 is from WireGuard's documentation and
earlier fixtures, not re-checked here.

**The peer node's notes carry its keepalive, always.** `WireGuard.peerWith` (and so `peer`, `peerKeepalive`, every
mesh link and the tunnel's hub/spokes) now has one note, `persistent-keepalive N`, or `persistent-keepalive none` when
unset (`0` renders as `persistent-keepalive 0`, distinct from none), so a changed keepalive is a changed representative
and `serve` re-applies the peer instead of relying on `check` alone. `help` and `ref` are unchanged. Before, the node had
no notes at all. **This breaks "do not change what existing declarations render", on purpose:** the owner waived the
rule for this one change (escalation 27df957d, projectz feature 8dda2cb6) because no WireGuard runs under salmon today,
so every existing peer node gets a new representative and is re-applied once (`wg set ... peer`, the same command). The
peer's endpoint and allowed-ips are still not in the notes. **Run:** Layer 0 only (`Test.WireGuardSpec`'s `peer` group:
the rendered notes for unset/25/0 and for a key-file peer; two peers differing only in keepalive are not
`Dag.sameRepresentative`, same keepalive is, the `Ref` does not move). **Not run:** `wg`, or a `serve` actually
restarting a peer.

**`WG.privateKey`'s file mode** (projectz feature 0fc8b0da). The key file used to be opened by `withFile ...
WriteMode`, so it was created 0666 minus the umask: 0644 under umask 022, so every edge and mesh host private key it
wrote was world-readable. `up` is now `writePrivateKey`: the file is opened by `withOwnerOnlyFile` (`open` with
`O_CREAT|O_TRUNC|O_CLOEXEC` and mode 0600, then `fchmod` 0600 before the writer starts), so the key bytes are never in a
wider file whatever the umask, including when a key is regenerated over an existing file. `help`, `ref`, `notes` and
`check` (`skipIfFileExists`) are unchanged, so no existing declaration renders differently. **Keys already written
0644 are left as they are**, by the owner's answer to escalation 18897646 ("do not worry about them"): `up` does not
chmod them (it does not run while the file exists) and no check reports or refuses the mode. Only `kitPrivateKey`
(experimental) refuses a loose existing key, as before. The same write-then-chmod window was in
`Follow.Signature.writeKeyPair` (`salmon-fleet keygen`: the JWK was written under the umask, then chmodded 0600); it
now opens the file 0600 the same way. Other private-key writers checked and left alone: `Certificates` (`openssl
genrsa -out` and `req -keyout` create their key output 0600 themselves) and `Keys.sshKey` (`ssh-keygen` writes 0600),
both seen 0600 under umask 022 with OpenSSL 3.5.5 and the local `ssh-keygen` in a temp dir,
NetBird's `writeOwnerOnly` (`openBinaryTempFile`, 0600), `SecretDelivery` (`createFile tmp 0o600`), the ClickHouse
toy's secrets (an empty file chmodded before the bytes go in). `WG.publicKey` keeps the umask (public). **Run:** Layer
0, `Test.WireGuardSpec`'s `privateKey` group (a fake writer, `sh -c printf`, into a temp dir under `withUmask 0o022`:
new file 0600, an existing 0644 file left 0600 and truncated, a failing writer throws and the file is 0600, a plain
write under the same umask is 0644, help/ref/notes unchanged) and `Test.FollowSignatureSpec`'s key file modes case.
**Not run:** a real `wg genkey` (not installed on the machine that ran the tests).

`WireGuard.peersExactly` (`Nodes/WireGuard.hs`, F3 of `specs/self-hosted-tunnel.md`) takes over the whole peer set of a
**dedicated** interface: every peer in `wg show IF dump` whose public key is not declared is removed with `wg set IF
peer K remove`. It only removes; adding/updating stays `peerWith`'s. It exists because under a plain `run up` a peer
dropped from the declaration stays on the interface (only `serve`'s ledger or a `run down` of the old directive takes
it off). The identity guard is `DedicatedIface`: name, listen port (the dump's interface line) and address (`ip -o -4
address show dev IF`); unless both port and address are the declared ones, `check` answers `Failure` and `up` throws,
so another interface's peers are never emptied. `check` is `Unknown` when the dump, the addresses or a declared key file
cannot be read; `down` is a no-op. Reasons name the interface, port, address and public keys, never the dump (its first
field is the private key). `notes` list the declared keys (values, or key file paths) so a changed set changes the
representative. The node adds no edge to the interface or the peers: a caller wanting the prune after them injects the
edges. The decision logic is the pure `planPrune`/`pruneCheck`. **Run:** Layer 0 only (`Test.WireGuardSpec`: hand-written
dump fixtures for keep/remove/empty set/no peers, refusal on another port, another address and a missing interface line,
no private key in any plan; help/notes of the built node). **Not run:** against a real `wg` interface. Wired into the tunnel
edge (`SreBox.TunnelEdge`, F5) after the hub, Layer 0 only.

**`WG.followEndpoint`** (`Nodes/WireGuard.hs`, feature `4bb5fc38`, `specs/self-hosted-tunnel.md` 7.9) re-resolves a
peer's endpoint **name**, the rule of `wireguard-tools`' `reresolve-dns.sh`: kernel WireGuard resolves a name once, when
`wg set ... endpoint` runs, and `peerWith`'s `check` does not compare a name endpoint (`wg` shows the address), so
nothing else ever follows a moved peer. `check`: the peer's latest handshake (`wg show IF dump`, field 5) younger than
`followStaleAfter` (135 s) is `Success` without a lookup; stale (or never, or no endpoint yet) the name is looked up
(`resolveEndpoint`: `getaddrinfo` for UDP, answers rendered numerically as the dump prints them, `[v6]:port` bracketed)
and an answer equal to the endpoint in use is `Success` (no flapping between a name's addresses), none is `Failure`
naming both; a failed or empty lookup, an unreadable dump, a key file not there yet, or the peer not on the interface is
`Unknown`. `up` re-reads and decides again: a move runs `wg set IF peer KEY endpoint NAME:PORT` (new `SetEndpoint`
command; `wg` resolves and takes the first answer), fresh or holding does nothing, a lookup failure, a missing peer or an
unreadable dump throws (the address in use stays). `down` does nothing. A literal endpoint is never looked up (`check`
`Success`, `up` a no-op, no `wg` run). `ref` is `wg-peer-endpoint-follow(-value)` on (interface, key file or key); `help`
names the endpoint, `notes` the 135 s rule and the key (public). The decision is pure (`peerSession`, `sessionStale`,
`followVerdict`, `followCheck`); `FollowOptions` swaps the threshold, resolver and clock (`followEndpointWith`). No
rate limit of its own: under `serve` the tending loop's interval is how often a stale peer asks its resolver, measured
(feature `4feb5931`, spec 7.10) at about one lookup a minute while stale (the 60 s `Upkeep.delayCap` between looks of a
satisfied check) and none while fresh, so no floor like the kit's 30 s was added.
`WireGuardMesh`: `PeerDecl.peer_follow_endpoint :: Maybe Bool` (last field, absent from the JSON when unset), copied to
`PeerLink.link_follow_endpoint :: Bool` (hand-written instances: the generic keys in the generic order, the new key only
when true, read as false when missing), and `hostOp` adds one follow node per followed link, injected after that link's
peer (the same `peerOp \`inject\` serverIface` the peer group holds, so one node in the fold) and a dependency of the
host node only (a failed lookup holds no route). `validate` refuses it without an endpoint or on a literal
(`FollowNeedsName`). Unset, every seed, host spec, document and graph is what it was (`WireGuardMeshSpec` pins a link's
JSON). **Run:** Layer 0, `Test.WireGuardSpec` "followEndpoint" (11 cases: the dump read, staleness at the boundary,
holds among several answers, moves, lookup failures, check verdicts and reasons, the argv, the node's help/notes/ref,
the literal and missing-key-file paths through the real `check`/`up` without `wg`, the system resolver on `localhost`
and on a `.invalid` name), `Test.WireGuardMeshSpec` "follow endpoint" (7 cases); and **Layer 2**, below
("`Test.TunnelHostSpokeSpec`"), under `run up` and (feature `4feb5931`) under `run serve` tending it, with a record on
microdns. **Not run:** a real provider's DNS; IPv6 endpoints against a real `wg` (only the rendering, through
`getaddrinfo` on `localhost`).

`Nginx.Edge` (`Nodes/Nginx/Edge.hs`, F4 of `specs/self-hosted-tunnel.md`) is nginx as the tunnel's TLS edge, a new
renderer beside `Nginx.renderVHost` (which is untouched and now pinned by a golden in `Test.NginxEdgeSpec`). Two files in
salmon's own directory (`/etc/nginx/salmon-edge` by default), each written whole by `filecontents`: `nginx.conf` (`daemon
off;`, workers as `www-data`, the edge certificate as the `http`-level default, the `$connection_upgrade` map, an
`include` of the table) and `routes.conf`, **the whole route table in one file**, so a dropped route disappears under a
plain `run up` (the per-vhost files of `Nginx.configFiles` leave a dropped route's file behind). The table is a port-80
default server redirecting every name to https, a `listen 443 ssl default_server` answering 404 for an unknown name, and
one `server{}` per route with `proxy_pass http://ADDR:PORT` (an IPv6 host bracketed), the usual `Host`/`X-Forwarded-*`,
`Upgrade`/`Connection` for websockets and `proxy_read_timeout 3600s` (nginx's 60s default would cut a quiet websocket). A
route may carry its own certificate (`route_tls`, the spec's one-certificate-per-route fallback if no wildcard can be had);
IPv6 listeners only with `edge_listen_ipv6`. `validate` collects refusals (non-lowercase-DNS or duplicate names, so no
`*`; hosts and paths that could end a directive; ports; the worker user); `configFiles` then throws instead of writing.
`setup` replaces the package's `nginx.service` (as `Haproxy.setup` does for haproxy, so Debian's default site, also on
port 80, is never loaded beside it) with a unit running `nginx -c nginx.conf` as root, through
`systemdServiceWatchingKeyed` on both files and every certificate and key: a renewed certificate or changed table
**restarts** nginx (not `nginx -s reload`, so open connections and websockets are cut once per change), and the key has
no plain digest in the world-readable unit. The caller's `Track' EdgeConfig` carries what must exist first (the ACME
node, the WireGuard interface). Paths only appear in `help`/`notes`/config; no file is read at graph build. **Run:**
Layer 0 (`Test.NginxEdgeSpec`: goldens of both files and the unit, watched files, IPv6 and per-route certificate
variants, every refusal, the table rewritten without a dropped route and an invalid config not written (real file IO in
a temp dir), the folded `setup` graph holding a keyed-watch key node and no byte of a generated key file in any
`help`/`notes`); by hand, the rendered files under `nginx:alpine` in podman (`nginx -t` ok; unknown name 404, port 80
301 to https, a route with its upstream down 502, over IPv4 and IPv6). **Run under systemd by the tunnel's Layer 2 test
(F12, `Test.TunnelLayer2Spec`)**, on Ubuntu 26.04 with the package's nginx installed and running: the unit never started
before, because `access_log /dev/stdout` cannot be opened when stdout is the journal's socket (`open() "/dev/stdout"
failed (6: No such device or address)`); it is now `access_log syslog:server=unix:/dev/log,tag=nginx_edge` (the golden
changed; nothing had deployed it). The package's nginx, already active under the name the unit replaces, was left
running on its default site: the service node's check saw active, enabled and no `NeedDaemonReload` (another unit's
`daemon-reload` earlier in the pass had cleared it, see `SreBox.TunnelEdge`'s restart guards). Through that test: a route
added and one removed are served after one pass (with the edge's guard), an unknown name is 404, the wildcard from
pebble verifies against pebble's root. **Not run:** the keyed restart on a real certificate renewal, port 80's redirect,
a websocket through it, IPv6.

Dependency direction is strictly `salmon-core` ← `salmon-ops` ← `salmon-ops-recipes` ←
`salmon-apps`, with `salmon-ops-recipes-experimental` branching off `salmon-ops-recipes` as an
alternate, heavier leaf (nothing in the default package set depends on it).

`cabal.project` has no `source-repository-package` pins and no `with-compiler`: the author's other
libraries (`acme-not-a-joke`, `prodapi-*`, `purescript-bridge`, `kitchen-sink`) resolve from Hackage,
and the build is on GHC 9.10.3. Hackage's `acme-not-a-joke-0.1.0.0` bounded `filepath <1.5` (GHC
9.10 ships 1.5) and needed `allow-newer: acme-not-a-joke:filepath`; the experimental package now
asks for `acme-not-a-joke ^>=0.2` (whose `filepath` bound admits 1.5, and whose API returns ACME
errors as `Either AcmeError`: `Salmon.Builtin.Nodes.Acme` rethrows them, so a rejected request
still fails `up` as the thrown exception of 0.1 did), so the pin is no longer needed, though
harmless. `cabal.perso.project` (untracked,
gitignored, alongside its `.perso.project.local`) carries an extra `salmon-personal-apps` package
used only by the author's personal, non-public binaries.

Every external `build-depends` of the four released packages (every component) is `^>=` the
version the solver picked on GHC 9.10.3 on 2026-10-31 (`base` keeps its own range), so a new
major on Hackage is excluded rather than tried. The lower bounds are therefore the versions that
were built, not the oldest that would work; nothing older was tried. Exception (2026-11-23): `kitchen-sink-0.2.0.0`
(and the `prodapi-*` it pulls) caps `aeson <2.3`, `containers <0.7`, `crypton <1.1`, `tls <2.3`,
and the TLS/JOSE stack under them, so with the tight bounds `cabal.perso.project` did not
resolve. These are widened to explicit ranges whose lower end is what the perso plan resolved:
`aeson >=2.2.5.1 && <2.4`, `containers >=0.6.8 && <0.8`, `crypton >=1.0.6 && <2.3`,
`crypton-connection >=0.4.5 && <0.5`, `crypton-x509{,-store,-validation} >=1.8.0 && <1.11`,
`http-client-tls >=0.3.6.4 && <0.5`, `jose >=0.11 && <0.14`, `jose-jwt >=0.10.0 && <0.12`,
`tls >=2.2.2 && <2.5`, `QuickCheck >=2.18.0.0 && <2.20` (tests). Both ends were built: the main
plan at the upper majors, the perso plan at exactly those lower versions; the majors in between
(`crypton-x509 1.9`, `jose 0.12`, `tls 2.3`, `http-client-tls 0.3.x` above 0.3.6.4) were not. No source change was
needed in the released packages for the older majors (salmon's keyed HMAC and JOSE code
compiled unchanged against crypton 1.0.6 and jose 0.11). The ranges stay compatible with a
kitchen-sink ported to the newer majors; they are not to be narrowed back while the experimental
package depends on a kitchen-sink that needs the older ones. Policy and how to widen a
bound are in `RELEASING.md` ("External bounds"). The 0.1.0.0/0.2.0.0 uploads on Hackage predate
them; 0.3.0.0 is the first to carry them, and `salmon-core` 0.1.0.0 (not re-released) gets them
only through a Hackage metadata revision. The experimental package has no bounds except
`acme-not-a-joke ^>=0.3` (0.2 until 2026-12-14, see below) and `kitchen-sink ^>=0.2` (2026-12-12,
feature ec2a3889): `kitchen-sink-0.3.0.0` breaks `SreBox.KitchenSinkMultiSites`, and the owner
chose to pin below 0.3 for now. The pin is in the experimental package's `.cabal`, not in
`cabal.perso.project`, because that file is untracked. **Porting `KitchenSinkMultiSites` (and
checking `KitchenSinkBlog`/`GeneratedSite`) to the 0.3 API is still owed**; lift the bound with it.
Run with the pin: a `cabal.perso.project` of the four packages plus the experimental one and
`allow-newer: acme-not-a-joke:filepath` resolved kitchen-sink-0.2.0.0, built the library and its
tests, and the suite passed (102; the microdns Layer 2 cases skipped, no `microdns` binary).

**`acme-not-a-joke ^>=0.3` (2026-12-14, feature 88b76e24).** 0.3.0.0 reads pebble's directory as
served: the `meta` fields are optional, and a base URL without a trailing slash is the directory's
full URL. So `Test.AcmeMicrodnsSpec` lost its directory shim and talks to `https://localhost:PORT/dir`,
and `Test.TunnelLayer2Spec`'s nginx `acmeshim` serves pebble's directory unchanged (it stays only so
that step 10 can point the edge at a second pebble). Pebble stayed at 2.9.0: 2.10.3 asks for some TXT
lookups over TCP and microdns answered UDP only (feature 4afb5708 moved it, see "ACME over microdns,
tested against pebble"). It resolves from Hackage
with no `allow-newer` (acme-not-a-joke-0.3.0.0, the -wai/-warp revisions and the kitchen-sink
0.2.0.0 revision that admit it). Run: see the PR of feature 88b76e24. **Not run:** the tunnel Layer 2
suites (no edge image here).

## `rs/`: experimental Rust clients of `run serve --http`

(The workspace also holds the tunnel's join kit, `rs/salmon-tunnel-kit`, and PID 1,
`rs/salmon-init`: each has its own section below. What follows is about the two client crates.)

A cargo workspace at the top of the tree, **outside `cabal.project`**: no cabal build needs a
Rust toolchain, and nothing here is built by `cabal build all` or by the release workflow (which
only runs on a `v*` tag and only runs cabal). `rs/Cargo.lock` is tracked; `rs/target/` is ignored.
It is a spike: a third client of the endpoints the web UI and `salmon-tui` already read, and it is
**read-only** — the two crates issue `GET /dag` and `GET /events` and nothing else, so neither can
stand a tending machine down.

- **`rs/salmon-serve-client`** is the protocol with no window in it, a port of
  `Salmon.Client.Model` and of the read half of `Salmon.Client.Http`. `model.rs` is the fold, rule
  for rule (two stamps, replays dropped per stamp, `rebase`, the resync request set by
  `declared`/`cleared`/`gap`, a node wanted down dropped by its `done`), and renders the same
  text (`Node::render_row`, `Model::render_header`, `Event::render_line`). `sse.rs` is
  `splitBlocks`/`parseBlock`. `http.rs` is a deliberately small blocking HTTP/1.1 client: one
  request per connection, a body framed by `Content-Length`, by chunks or by the connection
  ending, over the unix socket (`Client::unix`) or over TLS with a bearer token (`Client::tls`,
  rustls with `ring`). `follow.rs` is the loop a reader runs (`/dag`, then `/events?since=` its
  `seq`, re-read when the model asks) and `examples/follow.rs` prints it with no window.
- **`rs/fixtures/client-model.json` is the guard against the two folds drifting**: one snapshot,
  the recorded pass and the text expected after folding it. `Test/ClientModelSpec.hs` has a case
  that holds the file to its own `snapshot`/`recorded` and to what `Salmon.Client.Model` renders,
  and the Rust tests (`tests/model.rs`, and the window's `tests/dashboard.rs`) fold the same file.
  A change to the fold's text or to a wire shape fails the Haskell case until the file, and so the
  Rust side, is brought along. The other Layer 0 cases of the spec are ported one for one.
- **`model::Order` is the port of `Salmon.Client.Model`'s `Order`** (see `Client/Model.hs`
  below): `Model::order` was a `Vec<RefId>` and a removal was `retain`, the same pass over every
  node per removal as the Haskell list. It compares equal to a `Vec<RefId>` that reads the same,
  so the existing assertions on `m.order` are unchanged. `tests/order.rs` checks it against the
  `Vec` it replaces (unit cases, and pushes, removals and folds drawn from fixed seeds by a small
  generator of its own: the workspace has no property-testing crate and none was added) and folds
  a 50 000-node teardown. *Run:* `cargo test -p salmon-serve-client`. *Not run:* `salmon-gpui`,
  neither built nor tested with this change (it reads `nodes_in_order()` and never the field);
  the Rust fold was not timed before or after; the fixture did not change.
- **The token is handled as `salmon-tui` handles it**: named by file only (never an argument),
  refused when the file is readable by others or is not one word, sent as `Authorization: Bearer`
  on every request, kept in a type whose `Debug` is redacted, and in no error text. An address
  that is not `https://HOST:PORT` is refused before anything is read or sent; there is no switch
  that turns certificate verification off, and no plain HTTP over TCP.
- **Pinning differs from the Haskell client in one place, on purpose.** The certificate the tree
  mints for a listener (`Certificates.certificateAuthority`, i.e. `openssl req -x509`) is
  self-signed *and* `CA:TRUE`, and rustls' verifier refuses a CA presented as a server
  (`CaUsedAsEndEntity`), so `--cacert` with the tree's own certificate would never connect. A
  server certificate that is byte for byte one of those in `--cacert` is therefore accepted as
  the pin it is (`http.rs`'s `Pinned`): the name is still checked and the handshake still proves
  the server holds the key, but **the validity dates of a pinned certificate are not looked at**
  (crypton, in the Haskell client, does look). Any other certificate goes through the ordinary
  verification with `--cacert` as the only roots.
- **A reconnect after a server restart starts over.** The sequence counter is per process, so a
  snapshot numbered below the client's cursor is another server: `follow::join` drops the old
  model instead of rebasing onto it, which would keep the old cursor and drop every event of the
  new server as a replay.
- **`rs/salmon-gpui`** is the window, on gpui-kit `=0.7.1` (which pins the pre-release GPUI
  snapshot `gpui-pre 0.3.8`; any snapshot may change GPUI's API, so the exact pin plus the lock
  file are what keep it building, and moving either is a port). `feed.rs` runs the client on a
  thread and sends each snapshot it reads and then each event; the window keeps its own copy of the
  model and folds the events itself, so an event costs the same however large the DAG is and a
  burst is one redraw. `dashboard.rs` draws a header line (`render_header` plus the connection
  state), the node table (gpui-kit's virtualised `DataTable`; the six cells are `Node::cells`,
  the terminal's columns) and a panel for the selected node (help, state, last check and its
  reason, error, notes, edges, paths, the output ring). The selection is a node, not a row, so it
  follows the node when a re-read moves or drops rows. Not done, each a step of its own: the
  layered DAG drawing, the event log, and anything that writes.
- **Building it.** The protocol crate builds with any recent stable Rust and no system library:
  `cd rs && cargo test` (the workspace's `default-members` is that crate alone). The window needs
  a Rust recent enough for `gpui-pre` (1.93 is too old: `std::hint::cold_path`; 1.99 works) and
  GPUI's Linux libraries at link time (`libxkbcommon`, `libxkbcommon-x11`; fontconfig either
  through pkg-config or with `RUST_FONTCONFIG_DLOPEN=1`): `cargo test -p salmon-gpui`,
  `cargo run -p salmon-gpui -- PATH`, or
  `cargo run -p salmon-gpui -- https://HOST:PORT --token-file FILE [--cacert FILE]`.
- **What was run, and what was not.** Run: the protocol crate's tests on Rust 1.93 and 1.99 (the
  fold on the shared fixture; the transport against a canned server in the test process, over a
  unix socket and over TLS with throwaway certificates, including a wrong pin, a wrong name, a
  wrong token and a `CA:TRUE` pin); the `follow` example against a real
  `salmon-ops-serve-fixture run serve --http ... --http-tcp ...` through an `up` and a `down`,
  over the socket and over TLS with an `openssl req -x509` certificate pinned; and the window's
  two headless tests (gpui-kit's test platform: the real table and view, fed the recorded pass,
  read back with `TableState::dump`). **Never run: the window itself.** The binary links and its
  argument refusals were exercised, but no window has been opened on a display, so nothing is
  known about how it looks, about pointer selection (the tests set the selection on the table's
  state), or about the renderer on any GPU. macOS and Windows were not built. No CI builds `rs/`.
- **Seen while running against a real server, in the fold both clients share:** a snapshot read
  after the last `done` of a `down` pass but before the loop prunes still lists the retired nodes
  (`down`/`converged`), and the events that would drop them are then replays below its stamp, so
  they stay on screen until the next declaration. It is a property of `step`'s rule, ported
  as is; not checked in `salmon-tui`, which uses the same rule and re-reads on the same
  occasions (it also has `r` to re-read by hand; the window has no such key).

## `rs/salmon-tunnel-kit`: the self-hosted tunnel's join kit (F8)

The kit of `specs/self-hosted-tunnel.md` section 7, in Rust (the owner's choice, 9.1). A third
crate of the `rs/` workspace and one of its `default-members` (it needs no system library), so
`cd rs && cargo test` builds and tests it. It is **not a salmon binary**: no graph, no
`up`/`down`; salmon's side (writing `join.json`, the key, the edge's peer) is F6's.

- **What it does.** Reads `join.json` and `--key-file`, runs WireGuard in user space
  (boringtun `0.7`, the `noise::Tunn` alone, no `device` feature) with a user-space TCP/IP stack
  (smoltcp `0.14`, `medium-ip`, IPv4, TCP only), and accepts TCP on its tunnel address for the
  listed ports, splicing each connection to `127.0.0.1:<same port>`. No `CAP_NET_ADMIN`, no
  `/dev/net/tun`. Single-threaded, sleeping in `poll(2)` on the UDP socket and the loopback
  sockets, at most until boringtun's 250 ms timer tick or smoltcp's next deadline. It sends one
  handshake initiation at start (the edge has no endpoint for a spoke until it hears one).
- **`join.json`** (`src/join.rs`, fixture `rs/fixtures/join.json`): `version` (1), `endpoint`
  (`host:port`; a name is re-resolved, below), `edge_public_key`, `address`, `subnet` (CIDR),
  `keepalive_seconds` (`0` = off), `ports` (each a port, or since feature `e97a75b0`
  `{"port": P, "local_port": L}`, below). Every key is required, an unknown key is refused,
  and every refusal is collected, like the turnup file. **F6 must write exactly this shape**; the
  fixture is the contract; since feature `99a4efb0` `SreBox.TunnelKitJoin.parseJoin` reads it in
  Haskell with the same rules, and `Test.TunnelKitJoinSpec` parses both fixtures and renders them back.
- **What it accepts.** Datagrams only from the resolved edge endpoint; decrypted packets only
  from a source inside `subnet`; TCP only on the listed ports (anything else is reset by the
  stack). A connection whose loopback port does not answer is reset and counted `refused`. Up to
  256 connections at once; past that, new ones are reset until one ends. The stack takes ingress
  one packet at a time and puts a fresh listener back after each SYN: a smoltcp listener takes
  one SYN, and with a whole batch per `poll` two SYNs for one port in one batch saw the second
  reset (the concurrent test found it). A connection with unacknowledged data for 120 s is
  aborted; an idle one is never timed out.
- **Secrets.** The key is read from a file only; an unknown argument is refused *without being
  echoed* (a key pasted on the command line stays out of the log); key-file refusals name what is
  wrong, never the bytes; `PrivateKey`'s `Debug` is redacted and the bytes are zeroed on drop
  (best effort: boringtun keeps its own copy). The file's **mode is not checked**, unlike
  `salmon-tui`'s token: Docker/compose secrets are mounted `0444` and refusing them would refuse
  the documented hand-off. The log line is the edge endpoint, handshake age and connection
  counts, every 60 s; `--check` and the start line print the kit's *public* key.
- **Modes.** Sidecar: no command, runs until SIGTERM/SIGINT/SIGHUP (exit 0). Wrapper:
  `-- COMMAND ARGS`, the child gets `/dev/null` as stdin and an unblocked signal mask, the three
  signals are passed on to it, and the kit exits with its status (128+N for a signal). If the
  tunnel's UDP socket fails, the child gets SIGTERM and the kit exits 1. `docker/` has the image
  (`Dockerfile`, musl on `scratch`), the wrapper (`Dockerfile.wrapper`) and the sidecar
  (`compose.yaml`, the default shape, `cap_drop: [ALL]`, read-only).
- **Endpoint re-resolution** (feature `6020e5cb`, spec 7.6). An `endpoint` whose host is not an
  address literal is looked up again while the session is **stale**: no handshake for 135 s (with
  none, since the start or the last move), at most once every 30 s, `reresolve-dns.sh`'s rule for
  kernel WireGuard. The lookup runs on a helper thread (one at a time) and the loop picks up its
  answer at the next 250 ms tick, so the data path never waits on DNS. The answer moves the kit
  only when it no longer holds the address in use (a name with several addresses does not flap);
  it then takes the first of the same family, else the first, rebinds the UDP socket when the
  family changes (IPv4 to IPv6 and back), sends a forced handshake initiation there, and logs the
  move. A failed or empty lookup keeps the address in use and logs it. An idle session with no
  keepalive is stale after 135 s as well, so such a kit asks its resolver every 30 s; the answer is
  usually cached, and an unchanged one does nothing. A literal endpoint is never looked up after
  start; the **first** lookup is still at start and a failure there exits 1 (the container's
  restart policy retries), as before. `Kit::with_options` takes the resolver and the timings
  (tests); `Stats` gains `lookups`, `reresolved` and the address in use, which the status line
  prints beside a name. Datagrams are still accepted only from the address in use.
- **Not done (left for later slices of F8 or for F9/F12):** IPv6 inside the tunnel; a health/readiness probe or status endpoint; rate limiting beyond
  boringtun's handshake limiter; publishing the images anywhere
  (they are built locally; nothing is published yet; what to publish and how, decided by the owner on
  2026-12-13: the kit image only, on ghcr.io, `kit-v*` tags, amd64/arm64, digest pinning, is
  `specs/publishing-images.md`, feature `212a6946`). The salmon-binary kit
  (kernel WireGuard with `NET_ADMIN`, 7.2's other option) is now `SreBox.TunnelKitJoin` (below), which also reads
  `join.json` in Haskell.
- **What was run.** `cargo test -p salmon-tunnel-kit` (Rust 1.99.1, Linux): `tests/inbound.rs`
  dials the kit from a stand-in edge (boringtun + smoltcp, `tests/common`) over real WireGuard on
  127.0.0.1 UDP, in-process and unprivileged: 300 kB echoed through a loopback server and the
  close carried both ways, three concurrent connections on two ports, an undeclared port reset,
  a declared port with nothing behind it reset, and the keepalive (1 s gives datagrams on an
  idle tunnel; `0` gives none). `tests/files.rs`: the fixture, every refusal, key parsing and no
  key bytes in errors. `tests/binary.rs`: argv refusals, `--check`, the wrapper's exit status,
  stdin not inherited, SIGTERM passed on, the sidecar stopping on SIGTERM, no key in any output.
  `tests/podman.rs` (Layer 2, rootless podman, skipped loudly without podman or without the
  images present locally; it pulls nothing): `nginx:alpine` unchanged, the kit in a second
  container on `--network container:` with `--cap-drop all --read-only`, and the stand-in edge
  (the test binary itself) in a third in the same namespace; the edge got nginx's page through
  the tunnel. Run with the default `debian:bookworm-slim` and with
  `SALMON_KIT_TEST_IMAGE=docker.io/library/node:22-bookworm` (the binaries are built on the host
  and bind-mounted, so the image needs a glibc at least as old as the build's weak symbols
  allow; bookworm's 2.36 worked). **Since F12** (`Test.TunnelLayer2Spec`): the release build, as a sidecar of
  `nginx:alpine` with every capability dropped, handshook with **kernel WireGuard** (the edge container's `wg-tun`, set up
  by the edge directive) and carried an HTTPS request's proxied leg to the page, from a `join.json` and key written by
  `kit-issue`; the keepalive, the 120 s abort and the connection limit were not exercised there. **Not run:** a real
  edge over a real network; `compose.yaml` (never brought up by a compose tool: none is installed here; its shape
  was run by hand, below); any network with real loss or a NAT; throughput and CPU at idle were not measured.
- **The images, built and run** (feature `950468e5`, 2026-12-12; rootless podman 5.7, local tags only, nothing
  pushed). `podman build -f salmon-tunnel-kit/docker/Dockerfile -t localhost/salmon-tunnel-kit rs/` built as
  written (`rust:1-alpine` pulled, rustc 1.100.1, `--locked`, 44 s): a 1.4 MB image, the static musl binary alone
  on `scratch`, entrypoint `/salmon-tunnel-kit`. `Dockerfile.wrapper` built on it (`--pull=never`). `tests/podman.rs`
  takes them when named: `SALMON_KIT_TEST_KIT_IMAGE` runs the sidecar case on the image in `compose.yaml`'s shape
  (its own entrypoint, `--cap-drop all`, `--read-only`, `no-new-privileges`, the key bound at
  `/run/secrets/tunnel_key`) instead of the host build in a glibc image; `SALMON_KIT_TEST_WRAPPER_IMAGE` runs a new
  case, `layer2_wrapper_image`: the wrapper alone (nginx the kit's child, its default capabilities), the stand-in
  edge in its namespace gets nginx's page, then `podman stop` must exit 0. Both passed with the images; unset, the
  sidecar case runs the host build as before and the wrapper case is skipped loudly. **Found by that run:**
  `podman stop` of the wrapper waited out its timeout and killed it (137): `nginx:alpine` sets `STOPSIGNAL SIGQUIT`,
  the image inherited it, and the kit as PID 1 handles only SIGTERM/SIGINT/SIGHUP (a PID 1 never sees a signal it
  has no handler for). `Dockerfile.wrapper` now sets `STOPSIGNAL SIGTERM`, which the kit passes on (nginx's fast
  shutdown) and exits 0. A wrapper over another base image must check its `STOPSIGNAL` the same way; the kit was
  not changed to pass SIGQUIT on. **Also found:** every run of the sidecar case left its
  `salmon-kit-l2-PID-app` container running (five from earlier runs were up here). The `Drop` removed the app before
  the kit, and podman refuses to remove a container another one depends on (`--network container:`); it now removes
  newest first. Rerun with the host build: nothing left behind. The five old containers were left alone.
- **Re-resolution, what was run** (`cargo test -p salmon-tunnel-kit`, Rust 1.99.1, Linux):
  `tests/reresolve.rs`, in process with a test resolver (no DNS server asked) and the timings cut
  to 500 ms / 100 ms: a kit on a name hands shake with a stand-in edge, serves an echo through it,
  keeps it while lookups give the same address, then the edge is dropped and a second one (same
  key) comes up on another port, the resolver gives it, and the kit moves without a restart and
  serves through it; the same move from `127.0.0.1` to `[::1]` (the socket rebinds; skipped
  loudly without IPv6 loopback, it ran here); a failed and an empty lookup keep the edge; a
  literal endpoint is never looked up; `pick` and `is_literal`. `tests/binary.rs`: the binary with
  `localhost:PORT` (the system resolver, no DNS server) logs the address it resolved and prints
  it in the status line. **Not run:** a real DNS server or a changing record; the default 135 s /
  30 s timings (only the shortened ones); kernel WireGuard on the edge side of a move (the edge's
  roaming is WireGuard's own; the stand-in edge learns the kit's address from the handshake the
  same way); a real edge that changed address.
- **Coming back after a long edge outage** (feature `c855f17f`, found by `Test.TunnelTurnupSshSpec`'s step 9). When
  boringtun's handshake retries give up (no answer for `REKEY_ATTEMPT_TIME`, 90 s) or no new keys come for 540 s,
  it marks the handshake expired and sends nothing more, keepalives included, until asked for a handshake; the kit
  used to ask only at start and on a move to a new address, so an edge down for longer than about 180 + 90 s after
  the kit's last handshake left the kit dead until restarted. `Kit::tick` now starts a handshake again while
  boringtun reports `ConnectionExpired`, at most once per keepalive interval (`kit::restart_due`; never with keepalive
  `0`), logs it and counts it (`Stats::restarted`). Also measured there: an idle kit comes back after an edge re-up
  at a session age of up to 180 s plus a keepalive (boringtun drops a session at `REJECT_AFTER_TIME` and does not
  rekey on a keepalive at 120 s, as the kernel does). What ran: "`SreBox.TunnelTurnup` and `salmon-tunnel`", part 11.

- **The images' cases rerun after the cleanup-order fix** (feature `e97a75b0`, 2026-12-12). The two image cases of
  `tests/podman.rs` had run before the newest-first `Drop` and not since. Both images rebuilt from master
  (`localhost/salmon-tunnel-kit`, and the wrapper under a local tag of this run's own), then `cargo test` of the
  whole workspace with `SALMON_KIT_TEST_KIT_IMAGE` and `SALMON_KIT_TEST_WRAPPER_IMAGE` set: everything passed (the
  sidecar case on the image, the wrapper case, `podman stop` of the wrapper exiting 0), and the container list was
  the same before and after (no `salmon-kit-l2-*` left by it). The images were removed afterwards.
- **Port remapping** (feature `e97a75b0`, spec 7.8). An entry of `ports` may be `{"port": P, "local_port": L}`:
  the kit listens on tunnel port P and splices to `127.0.0.1:L` (`join::Forward`; a bare number is
  `Forward::same`). Both keys are required, nothing else is read in the object, a tunnel port is listed once (an
  object and a bare number for one port is "listed twice"), and two tunnel ports may share a local port. The
  local port is not open on the tunnel unless listed. `version` stays 1: a kit from before this refuses an object
  entry by name and exits 2 rather than forwarding to the wrong port. The start and `--check` lines spell it
  `9000->3000`; a refused connection names the local port. `rs/fixtures/join-remap.json` is the contract for the
  remapped form, read by `tests/files.rs` and rendered byte for byte by `TunnelTurnupSpec`, so for that file
  there is now a drift guard on both sides (the plain fixture already had the Haskell half).
  **Run:** `tests/files.rs` (the remapped fixture, an object entry, the equal-ports object read as a bare port,
  every refusal of an entry collected); `tests/inbound.rs` in process (tunnel ports 8080 and 8443 both to one
  echo server's port and a third same-port entry, 100 kB echoed on each; the local port dialled directly through
  the tunnel is reset; a remapped port whose local port has nothing behind it is reset and counted `refused`
  even though something answers on the tunnel port's own number); `tests/binary.rs` (`--check` prints
  `ports 8080,9000->3000`); `tests/podman.rs` `layer2_sidecar_remapped_port` (rootless podman, `nginx:alpine`
  unchanged, the edge dials 8080 and gets nginx's page from port 80), passing with the host build and with the
  kit image rebuilt from this branch; and Layer 2 end to end, `Test.TunnelLayer2Spec` (see there).
  **Not run:** a real edge over a real network; `compose.yaml` with a remapped `join.json`.

## `rs/salmon-init`: PID 1, milestone 1 of `specs/salmon-as-init.md` (feature `390c873a`)

A member of the `rs/` workspace (and of its `default-members`: it needs only libc, so a plain
`cd rs && cargo test` runs it), **outside `cabal.project`** like the rest of `rs/`. The binary is
meant to be built static: `cargo build -p salmon-init --release --target x86_64-unknown-linux-musl`
gives a `static-pie` ELF of about 600 KB. `Nodes/InitImage.hs` (its own section below) places it into an image.

- **What it does.** Stage 0 (`stage0.rs`): `reboot(RB_DISABLE_CAD)`, the signal handlers, mounts
  `/proc`, `/sys`, `/dev` (devtmpfs), `/dev/pts` (`gid=5,mode=0620,ptmxmode=0666`), `/run` (tmpfs,
  `mode=0755`), each `nosuid`, each skipped when its target is already a mount point (the stock
  Debian initrd moves its own in; checked by comparing `st_dev` with the parent's), fds 0-2 on
  `/dev/console` if any is closed, `lo` up. **No step can stop the boot**: a failure is one console
  line and the next step runs. Then the console (`/sbin/agetty -L ttyS0 115200 vt100`), started
  before the loop. The loop (`init.rs`): start the console if its backoff is over, `sigtimedwait`
  at most 1 s, act, reap with `waitpid(-1, WNOHANG)` until `0` or `ECHILD`, move a shutdown along.
- **Signals** follow busybox init: `SIGTERM` and `SIGINT` (ctrl-alt-del, once CAD is disabled)
  reboot, `SIGUSR1` halts, `SIGUSR2` powers off, `SIGHUP` re-reads the config file (below). Each of the six has a real (empty) handler, because the kernel
  drops a signal whose disposition is the default for PID 1, and all six are blocked and collected
  with `sigtimedwait`, so no code runs in a signal handler. Every other signal has no handler and
  is dropped by the kernel. A second shutdown signal does not change the command already chosen.
- **Shutdown** is `kill(-1, SIGTERM)` + `SIGCONT`, up to 5 s (`TERM_GRACE`) for `ECHILD`,
  `kill(-1, SIGKILL)` (repeated each turn), up to 2 s (`KILL_GRACE`), then `sync` and `reboot(2)`.
  There is no unmount: ordered shutdown is milestone 6. If `reboot(2)` fails PID 1 says so with
  `!!!` and stays `Parked`: still reaping, never respawning, never exiting.
- **The console's backoff** (`backoff.rs`) is the spec's PID-1 backoff with the spec's
  compiled-in defaults (100 ms, ×2, 30 s ceiling, reset after a 10 s run, shout after 5 quick
  failures in a row). It never gives up. The multiplier is an integer: no float parsing in PID 1.
  A failed `fork`/`exec` counts as a run of zero length.
- **Never exiting, never panicking.** The library denies `unwrap`/`expect`/`panic!` through clippy;
  `main` catches an unwinding panic around boot and around each turn (and sleeps a second after
  one, so a panic every turn cannot spin). Logging goes to stderr with `write_all` and ignores the
  error (`eprintln!` would panic with no console). As PID 1 argv is not parsed at all, so a stray
  kernel cmdline word (`single`, `1`) cannot stop the boot; anywhere else the binary refuses (exit
  2) unless given `--pretend`.
- **The seam.** Every effect goes through `sys::Sys`; `host::Host` is the only `unsafe` code.
  Between `fork` and `exec` the child only calls `sigprocmask` (the blocked set would otherwise be
  inherited across `exec`), `setsid`, `execv` and `_exit`; argv is built before the fork. `execv`
  does not search `PATH`, so `--pretend -- CMD` needs an absolute `CMD`.
- **`--pretend [-- CMD ARGS...]`** runs the same loop as a workstation process: it sets
  `PR_SET_CHILD_SUBREAPER` so orphans below it come to its reaper; mounts, `mkdir`, the console
  fds, `lo`, `sync` and `reboot(2)` are logged as "would ..."; "every process" is its own children
  (found by `ppid` in `/proc/<pid>/stat`) and their process groups, never `kill(-1)`. A pretend
  `reboot(2)` "succeeds", and that is where the pretend process exits 0.
- **What was run** (`cargo test -p salmon-init`, Rust 1.99.1, Linux, unprivileged): `tests/pure.rs`
  (proptest properties: the backoff is never zero and never above its ceiling for any policy and
  any run lengths, grows on quick failures and resets on a stable run; wait statuses decode; the
  `/proc/<pid>/stat` parse survives any command name; PID 1 ignores every argv, elsewhere only
  `--pretend` runs; unhandled signals are ignored; the mount table's order and `nosuid`);
  `tests/init_loop.rs` (the whole loop against a recording fake with a virtual monotonic clock:
  stage-0 order, already-mounted targets, every stage-0 failure reported and the console still
  started, the console's backoff to the 30 s ceiling and on for ever, orphans reaped, each signal to
  its `reboot(2)` command, `SIGKILL` after the grace period, survivors of `SIGKILL` not blocking
  the reboot, a failed `reboot(2)` parking, and a property: whatever orphans and console, a
  shutdown signal ends in one `sync` then one `reboot(2)` with every orphan reaped once);
  `tests/pretend.rs` (the real binary under `--pretend` with real signals and children: refusal
  without `--pretend`, an orphan reaped with no zombie left, `SIGUSR2`/`SIGTERM`/`SIGINT`/`SIGUSR1`
  each ending in its "would reboot(2)", a console ignoring `SIGTERM` killed after 5 s, a crashing
  and a missing console restarted with backoff). `cargo clippy` clean on the gnu and musl targets;
  the musl release build links static.
- **What was not run.** It has **never run as PID 1**: not in qemu (none on the machine it was
  written on), not in an unprivileged PID namespace (refused there: `unshare --user` is blocked by
  AppArmor's `apparmor_restrict_unprivileged_userns`). So the real mounts, `RB_DISABLE_CAD`,
  `/dev/console`, `lo` up, `kill(-1)`, `reboot(2)` and agetty on `ttyS0` are untested; the tests
  exercise the decisions and the pretend stand-ins only. The qemu boot and the image packaging are
  the features after this one.

### `rs/salmon-init`, milestone 2's config and backoff (feature `5db85b5d`)

- **`config.rs`** reads `/etc/salmon-init.conf` (`key = value`, `#` comments, `[slot.<name>]`,
  names `[a-z0-9_-]{1,32}`) and the `salmon_init.*` words of `/proc/cmdline`. Keys:
  `initial_delay`, `multiplier`, `max_delay`, `stable_after`, `report_after`, `give_up`, and
  `command` under `[slot.supervisor]` only. Durations are `<digits>ms|s|m|h`; the multiplier is a
  whole number (`2` and `2.0` are read, `1.5` is a bad line): no float parsing. Layering, last wins:
  compiled-in, file defaults, file `[slot.x]`, cmdline defaults, cmdline `salmon_init.slot.x.key`,
  then `salmon_init.backoff=off` (every slot a flat 100 ms, the compiled-in initial delay, whatever
  the file says). Also `salmon_init.conf=off` (do not read the file) and `salmon_init.supervisor=off`
  (no supervisor slot). Other cmdline words are not looked at.
- **Boot never fails on it.** Missing file: defaults, one line. A bad file (unreadable, over 64 KiB,
  not UTF-8, a NUL byte): one line, defaults. A bad line: `PATH:N: skipped: why`, the rest used.
  Echoed text is cut at 60 characters with control characters replaced. Each slot's resulting policy
  is logged as `config: <slot>: initial_delay=... give_up=never`.
- **`SIGHUP`** re-reads the file only (the cmdline is read once, at boot, and kept). A file that
  cannot be read, is bad, or has **any** bad line keeps the previous values entirely (stricter than
  boot, on purpose: the old values were working); a file that is gone is the defaults again. A
  changed policy restarts the slot's ladder at its initial delay and pulls a scheduled start in to
  `now + initial_delay` (the way out of a slot parked behind an enormous ceiling); an unchanged
  policy changes nothing. A supervisor `command` added on reload starts a supervisor slot; a changed
  one is used from its next start; a removed one is not started again (the running process is left).
- **`give_up` accepts only `never`.** Departure from the sketch, which lists it as a knob: PID 1
  "defers, never refuses" and "never decides whether something should run", and the only slots
  PID 1 respawns by itself are the console and the supervisor, both of which must never give up.
  Giving up is the supervisor's policy (`supGiveUpAfter`). An owner question in the PR.
- **Slots** (`backoff.rs`): `Slot::new` is respawned by PID 1 (console, supervisor);
  `Slot::on_request` is for the spawn protocol (built since, below): idle after its process ends until
  `request(now)`, which answers `Now`, `Running(pid)` or `Deferred { until }` and, deferred, starts
  by itself at `until` with no second request. `query()` is `Running`/`Deferred`/`Idle`. The spawn
  protocol (feature `cbd05b12`, next section) calls them.
- **The supervisor slot** exists only when the file sets `[slot.supervisor] command = /abs/path
  args...` (whitespace-split, no quoting, absolute first word). Compiled-in ceiling 5 s, never gives
  up, `!!!` on the console from the `report_after`-th quick failure in a row. It is started after the
  console. There is no compiled-in default command: an owner question.
- **`--pretend --conf FILE --cmdline FILE`** stand in for the two paths; without them a pretend run
  reads neither (the workstation's `/etc` and cmdline are not its own).
- **What was run** (`cargo test -p salmon-init`, Rust 1.99.1, unprivileged; `cargo clippy` gnu
  `--all-targets` and musl clean; the musl release build still links `static-pie`):
  `tests/config.rs` (the spec's example parses with no problem; bad lines by number; whole-file
  failures; cmdline words; layering; proptest: durations round-trip, a rendered file parses back to
  itself, any text/any bytes parse without panic with short control-free problems, every resolved
  policy is usable and `backoff=off` is flat 100 ms, non-`salmon_init.` words are ignored, a request
  is never refused and a deferral ends exactly when the slot is due, a reload never delays a start);
  `tests/init_loop.rs` (with no conf and no cmdline the boot's calls equal milestone 1's; an
  exit-immediately supervisor spaced 100 ms ... 3.2 s then 5 s for ever and shouted, the console
  untouched; per-slot sections; `backoff=off` escaping a 2 h initial delay; cmdline over file and
  `supervisor=off`; `conf=off`; bad files at boot; `SIGHUP` pulling a 1 h deferral in, keeping old
  values on a bad line or an unreadable file, defaults when the file is gone, adding and removing
  the supervisor; a property that the supervisor is always restarted within its ceiling);
  `tests/pretend.rs` (the real binary: `/bin/false` as the supervisor with `max_delay = 1s` is
  restarted 5 to 8 times in 4 s, `restarting in 1000ms`, `!!!`, one console start; `SIGHUP` with a
  bad line keeps the values, a fixed file applies them, a `--cmdline` file's `max_delay` wins).
- **What was not run**: the feature's VM test (an exit-immediately binary rate-limited under a
  real PID 1): no qemu on the machine. The `--pretend` test is the stand-in. Reading the real
  `/proc/cmdline` and `/etc/salmon-init.conf` as PID 1 is untested, like the rest of PID 1.
### `rs/salmon-init`, the spawn protocol (feature `cbd05b12`)

The rest of milestone 2: `protocol.rs` (messages), `json.rs` (a strict JSON subset by hand: the crate
stays libc-only), `ident.rs` (accounts), served from `init.rs`'s loop through new `Sys` methods
(`listen`, `io`, `send`, `hang_up`, `signal_group`, `ensure_dir`); the Haskell mirror is
`Salmon.Builtin.Nodes.SalmonInit.Protocol` in `salmon-ops` (types, aeson, frames, `spawnAs`; no socket:
the node that talks to PID 1 is milestone 3). `rs/fixtures/init-protocol.json` holds one example of
every message and is read by both sides (`tests/protocol.rs`, `Test.SalmonInitProtocolSpec`): each
decodes every entry and renders it back to the same JSON, and refuses every `refused` entry.

- **Wire.** One message is one `SOCK_SEQPACKET` record: a 4-byte big-endian length, then JSON; the
  prefix must match the record and the record be at most 64 KiB. Integers only (a fraction or exponent
  is refused), duplicate keys refused, nesting at most 8. Requests: `{"id", "op", ...}` with `op` one
  of `spawn` (`slot`, `argv`, optional `env`, `cwd`, `user`, `group`, `umask`), `attach`, `signal`
  (`slot`, `signal` 1-64), `query` (optional `slot`), `reboot`/`poweroff`/`halt`. Replies:
  `{"reply": id, "state": ...}` (`started`, `running`, `deferred` with `until_ms` (`CLOCK_MONOTONIC`)
  and `in_ms`, `idle`, `signalled`, `withdrawn`, `slots`, `shutting-down`) or `{"reply": id|null,
  "error": text}`. Events: `started`, `spawn-failed`, `exited` with `exited`/`signaled`/`wait_status`.
  **Unknown fields are refused**, not ignored (a dropped field would start a different service than
  the one asked for); the cost is that a newer client using a new field gets an error from an older
  PID 1. Slot names are the config's `[a-z0-9_-]{1,32}`; `console` and `supervisor` cannot be spawned
  or signalled (they can be queried and attached to).
- **Two ways in, one connection table.** A listening socket `/run/salmon-init/control` (mode `0600`,
  and the peer's `SO_PEERCRED` uid must be PID 1's euid), opened after the console starts and before
  the supervisor; and a connected socketpair end handed to the supervisor slot on fd 3, named by
  `SALMON_INIT_FD=3` in its environment (inherited environment plus that variable). A failed `listen`
  is one `!!!` line; the boot goes on and the supervisor still has its channel. At most 32 socket
  connections (the channel not counted); the 33rd is hung up on.
- **Spawn** is a `Slot::on_request` slot per name (at most 256, kept after they end so the backoff
  remembers; the policy is `[slot.<name>]` of the config), and `request()`: running answers
  `running` with its pid and starts nothing (re-adoption by a restarted supervisor is `attach` or this);
  too early answers `deferred` and starts by itself at `until`, sending `started` (or `spawn-failed`) to
  subscribers; otherwise it starts now and answers `started`. The latest request's command is the one
  the next start uses. PID 1 never restarts a spawned service when it ends: it sends `exited` to every
  connection subscribed to the slot (`spawn` and `attach` subscribe; a closed connection's
  subscriptions go with it) and the slot is idle. A failed start counts on the backoff like a
  zero-length run, so asking again at once is `deferred`. Spawns are refused once a shutdown began.
- **The child**, in order: signal mask cleared, `setsid` (its own session and group), stdin
  `/dev/null` and stdout/stderr appended to `/run/salmon-init/log/<slot>` (`0640`, created by PID 1;
  only when there is a run dir: the console and the supervisor keep the console), the channel on fd 3,
  `umask`, `setgroups`, `setgid`, `setuid` (that order), `chdir`, `execve` (or `execv` with no `env`).
  Every fd PID 1 holds is close-on-exec, and the fds a child is handed are first moved to 10 or above
  so `dup2` onto 0-3 cannot clobber one. A failure in any step up to `exec` is written (step byte +
  errno) on a close-on-exec pipe that PID 1 reads after `fork`, so it is answered as `exec: No such
  file or directory`, `setgroups: Operation not permitted`, ... rather than seen as an exit 127.
  That read blocks PID 1 until the child execs or fails (bounded by a local `chdir`/`execve`).
  **Changes what milestone 1 logs**: a console that cannot be exec'd is now `cannot start ...: exec:
  ...; retrying in` instead of `exited 127; restarting in` (`tests/pretend.rs` updated).
- **Accounts** are resolved in PID 1 before `fork` by parsing `/etc/passwd` and `/etc/group` (no NSS:
  a static musl binary has none, and the image's accounts are files): the first entry of the name
  wins, malformed and NIS `+`/`-` lines are skipped, supplementary groups are `initgroups(3)`'s (the
  chosen gid, then every group listing the user). `group` without `user` is refused. A user switch
  sets no `HOME`/`USER`: the environment is the request's `env`, or PID 1's.
- **Signal** goes to the slot's process group (`kill(-pid)`). On a slot whose start is deferred it
  **withdraws** the pending start (whatever the signal) and answers `withdrawn`: a signal for a
  process that does not exist yet is read as "do not start it" (the node's cancellation path).
- **A client that is not reading** (a `send` with `MSG_DONTWAIT` that fails) is hung up on, not waited
  for; its events are lost, so a client reconnects, `attach`es and `query`s.
- **Waiting** is now `poll` over a `signalfd` of the six blocked signals plus the sockets, one signal
  read per turn; if `signalfd` fails it falls back to `sigtimedwait`, capped at 100 ms while sockets
  are open.
- **`--pretend --run-dir DIR`** makes `DIR/control` and `DIR/log/` real; without it a pretend run has
  no socket (as before). Pretend reads the real `/etc/passwd` and `/etc/group`.
- **Haskell mirror.** `Request`/`Op`/`Spawn`, `Message` (`MsgReply`/`MsgEvent`), `Answer`,
  `SlotReport` (`Deferred` is what a `check` maps to `Unknown`), `Event`, `ExitStatus`, `encodeFrame`/
  `decodeFrame`, `encodeRequest` (after `checkRequest`, PID 1's checks), `decodeMessage`. Its
  `FromJSON Request` is as strict as PID 1. `spawnAs :: RunAs -> Spawn -> Spawn` shares the privilege
  spec's vocabulary: only names travel; the `Mechanism` (how a wrapper switches) is dropped because
  PID 1 switches itself, except `ViaSetpriv`'s group, which is kept.
- **What was run** (Rust 1.99.1, unprivileged, Linux): `cargo test -p salmon-init` on the gnu target
  and again with `--target x86_64-unknown-linux-musl`, all green: `tests/protocol.rs` (the fixture
  both ways; strict JSON; frames; proptest: any `Json` renders and parses back, any bytes parse or are
  refused without a panic, every request renders and decodes back, refusals are short and
  control-free, account files resolve like `initgroups` and never panic); `tests/spawn_loop.rs` (the
  loop against the fake: boot order, socket failure, spawn/exit event, deferral then a self-start with
  an event, running answers the same pid, a new connection attaching after the old one closed and
  getting the exit, signal to the group, withdrawal, query of every slot, reserved slots, the
  supervisor's channel serving requests, accounts resolved into the command, unreadable `passwd`,
  failed spawn, bad records, a deaf client, the connection cap, `poweroff` on the socket; a property
  over random scripts of spawns/signals/attaches/reconnects: every request answered, a spawn never
  refused, every `exited` names a pid started for that slot once per connection, a slot never has two
  processes); `tests/pretend_spawn.rs` (the real binary, a real socket: a service's stdout/stderr in
  its log file and `/dev/null` on stdin, exit code as an event; `setsid` checked in `/proc`, `SIGTERM`
  to the group reaching a grandchild; a second client attaching, `SIGKILL` from outside as an event,
  a respawn deferred then started by itself; `exec`/`chdir`/`setgroups` (unprivileged) failures
  answered with their step; an unknown user; `poweroff` on the socket ending in the pretend power-off;
  a `/bin/sh` supervisor reading `SALMON_INIT_FD=3` and getting a `query` answer over fd 3).
  `cargo clippy -p salmon-init --all-targets` and `--target x86_64-unknown-linux-musl` clean; the musl
  release build links `static-pie` (about 780 KB). Haskell: `Test.SalmonInitProtocolSpec` (the
  fixture; renderings; frames; `encodeRequest` refusals; `spawnAs`; QuickCheck round trips of
  requests, messages and frames).
- **What was not run.** Not as PID 1, again: no qemu on the machine. So a real user switch (root
  dropping to an account: only the unprivileged `EPERM` path ran), the socket under `/run` on a real
  tmpfs, services surviving a supervisor restart under a real PID 1 (the pretend test kills a client,
  not a supervisor process), and the milestone's VM tests (kill the supervisor, services survive) are
  untested. No Haskell client opens the socket yet (since: `Nodes/SalmonInit.hs`, below).

### `Nodes/SalmonInit.hs`: the `SalmonInit.service` node (feature `2a275741`, milestone 3)

A sibling of `Daemon.daemon` whose `managed` action holds a subscription to a PID 1 slot, not a
process (spec 1b). `service :: Reporter Report -> Client -> Service -> Op`, `Service` = a protocol
`Spawn` (its slot is the `Ref`: `mkRef "salmon-init" slot`) + `Daemon.Stop`.

- **`check` = `query`**: running `Success`, deferred `Unknown`, idle `Failure`; unreachable or an
  error answer is `Unknown` (ran, could not tell).
- **`managed` = `spawn`, then block on the slot's `exited`** (subscription registered locally before
  the request goes). A running slot answers `running` and starts nothing: that is the re-attach.
  Deferred waits for `started` (`spawn-failed` is thrown as `SpawnFailed`). Exit statuses map as a
  `Daemon`'s do (`Signaled n` is `ExitFailure (-n)`; a raw wait status of 0 is `ExitFailure 255`).
  A lost connection: reconnect after 100 ms and **`attach`** (not `spawn`, so a service that ended
  meanwhile is not restarted behind the policy's back): running is followed again, deferred
  waited for, idle is `LostExit`.
- **Cancellation** (async exceptions only) = on the current connection, `attach` (a fresh
  connection has no PID 1 subscription), `signal stop_signal`, `stop_grace` for the exit, `SIGKILL`,
  as long again; `withdrawn` for a deferred slot. Best effort, reported, never thrown. A synchronous
  failure of the action stops nothing.
- **`up` throws `NeedsSupervisor`**, as `Daemon`. **`down` stops the slot** (owner's answer, PR #381):
  `query`; idle is nothing (idempotent); running/deferred get the cancellation's stop (attach,
  `stop_signal`, grace, `SIGKILL`; deferred withdrawn). PID 1 unreachable, an error answer, or no exit
  seen after `SIGKILL` throws (`Disconnected`/`Refused`/`NotStopped`). Only a one-shot `run down`
  calls it: under `run serve` a managed node is skipped by both passes and the stop is
  `settleManaged`'s cancellation of its machine.
- **One connection per `Client`**, shared by every node given it (PID 1 caps sockets at 32): a
  reader thread routes replies by id and events by slot; a record it cannot route (unreadable, or a
  reply without an id) ends the connection so nothing waits forever; no answer in 10 s also ends
  it. The connection is opened on first use and reopened on the next use after it is lost.
  **No global client** (owner's answer, PR #381): a binary calls `newSystemClient` once at start and
  passes the `Client` to its `Track'` as an argument (the track stays pure). It uses `connectDefault`:
  the fd in `SALMON_INIT_FD` the first time (marked close-on-exec, made non-blocking, the variable
  unset so children do not read it), `/run/salmon-init/control` after.
- **Public text**: notes hold argv, cwd, user, group, umask and the environment's *names*; never its
  values (QuickCheck property). **Env values are fingerprinted under a key** (owner's answer, PR
  #381, as Quadlet): with `service_envKey = Just k` and an env, notes end with `env-values:
  hmac-sha256:BASE64` (HMAC-SHA256 of `"salmon-init-env\0"` then each entry as `LEN:` + bytes, in
  order), so a changed value is a changed representative and a restart under `serve`. `loadEnvKey
  path` = `Systemd.ensureWatchKeyAt` + `readWatchKeyAt` (32 random bytes, `0600`, never replaced);
  the binary loads it once at start, beside its client, and the `EnvKey`'s `Show` hides it. Note this
  key is read before the graph is built, not at `up`/`check` (the values it covers are in the
  declaration already). An env with no key is refused by `managed` (`EnvWithoutKey`, before PID 1 is
  asked) rather than run with values whose change would never restart it. Without an env, notes
  are byte-for-byte what they were, key or no key (QuickCheck + pinned). No value and no plain
  SHA-256 of a value or entry is in public text (QuickCheck); the HMAC is pinned for a fixed key.
- **`Salmon.Op.Reattach`** (new marker on `dynamics`, set only by this node) makes `Upkeep` hold a
  managed node's action even when its check is satisfied on the way in (`attemptFrom`'s `Left`
  branch), so a supervisor started over running services subscribes to each instead of polling it
  as an unowned effect. Without the marker nothing changes (`Daemon` with a probe would otherwise
  start a second process). `afterExit` is unchanged: a slot found running after an exit is polled.
- **What was run**: `Test.SalmonInitServiceSpec`. Layer 0 (shape, notes, the env HMAC pinned and its
  properties, `up` refusing and `down` with no PID 1 throwing, marker absent from `Daemon`; QuickCheck: ref is the slot's, env values never in notes, notes follow
  argv, exit mapping). Layer 1 against a fake PID 1 on real `SOCK_SEQPACKET` socketpairs (and one
  listening socket through `connectControl`): check states, spawn/exit, attach to running, deferred
  then started / failed, cancel (SIGTERM; SIGKILL after grace; withdraw), reconnect + attach, lost
  exit, two nodes sharing one connection, `down` (running stopped then idempotent, idle only queried,
  deferred withdrawn, SIGKILL after grace, `NotStopped`), `managed` refusing an unkeyed env, and under `Upkeep.withUpkeep`: a running slot is
  subscribed and restarted on exit, and the same node without the marker only polls. Layer 2
  (opt-in, `SALMON_INIT_BIN`): the real `salmon-init --pretend --run-dir` (unprivileged, not PID 1):
  exit 3 seen, a cancel stops `sleep`, and after the first client closes, a new client under Upkeep
  re-attaches to the service it left, sees an outside `SIGKILL` as `Signaled 9` and restarts it.
- **What was not run**: as PID 1 in a VM (the milestone's "kill the supervisor, services survive"
  boot test), the supervisor's fd-3 channel (`connectChannel`/`connectDefault`/`newSystemClient`), a
  user switch, `down` against the real `salmon-init`, and any recipe or binary using the node (none
  does yet). A converter from `Systemd.Service` to a `Spawn` is a separate follow-up card.
### `Builtin/RoleSupervisor.hs`: the role supervisor's entry point and `<role>ctl` (feature `faad9a41`, milestone 3)

`specs/salmon-as-init.md`, "The calling convention": one cabal-built role binary, three personalities chosen
from argv alone (`personality`, pure). `roleMain role reporter configure (\client -> track)` is a role's whole
`main`; `roleMainWith` adds the serve reporter and rewrites. The program gets the process's one
`SalmonInit.newSystemClient` (opened on first use), so its `SalmonInit.service` nodes share one connection.

- **Supervisor**: no argument *and* `SALMON_INIT_FD` set (salmon-init sets it for its supervisor slot). No argument
  without it prints usage and exits 1, so a shell never starts a supervisor by accident. It takes the fd-3 channel
  at once (one `query`, its answer one console line), puts `/dev/null` on fd 0 (the console is the getty's), reads
  `roleBootDocument` (default `/etc/salmon-init.json`) **as a pull-mode document** (`{"salmon": 1, "id", "seeds"}`,
  `Follow.Document`), and pushes its seeds as one `Serve.Batch` under origin `boot` (directives inline under label
  `boot`): every declaration, then one convergence pass. Then it is `run serve --listen roleListen` (default
  `/run/<role>/serve.sock`, its directory created) plus `roleServeArgs`, parsed by `run serve`'s own parser
  (`serveCommand`; `--once` and unparseable flags refused, exit 2 so PID 1 restarts it on its backoff).
  - A missing document, or one that cannot be read or parsed (`BootBroken why seeds`): `roleStaticSeeds` (the
    compiled-in seeds; none by default, an empty world). A broken one is said on the console (`bootMessage`: the
    path, "is broken" with the read/aeson error, "booting from N compiled-in seed(s) instead"; never seed content,
    pinned by a test with a secret-looking seed in both places), still serving; fixing it means restarting the
    supervisor. **Owner's answer on #396 (2026-12-19)**: broken falls back exactly like missing; until then a
    broken document declared nothing. The fallback is visible only on the console line, not as a serve report. A seed whose `Configure` fails is the loop's own `bad-seed`, the loop
    goes on. With `--follow` in `roleServeArgs` the document is not read: the follower (and its `--follow-cache`) is
    the source, which is how "or the cached follow document" is read.
  - **`quit` is refused**: a new `Serve.Ending`, `QuitRefused` (`UntilQuit` but `quit`/`exit` answer a `BadCommand`
    `quitRefusedText` and the loop reads on; no new report constructor, so no OpenAPI or golden change). It is also
    refused from a `load`ed file. Stdin is not a producer at all.
- **`CommandLine.execCommandOrSeedHooked`**: the old body of `execCommandOrSeedWithRewrites`, which is now it with
  `defaultServeHooks` (`hookFirstLines = []`, `hookEnding = Nothing`, `hookReadStdin = True`), so every existing
  binary runs exactly as before. The first lines go into the inbox right after `startupLines` (one producer pushes
  both, under the same start-up gate); with neither, no start-up producer at all, as before.
- **Client**: argv0 `<role>ctl` (a symlink) or a first argument `ctl`. `reboot`/`poweroff`/`halt` (alone) are a
  protocol `OpShutdown` on `roleInitControl` (`/run/salmon-init/control`, root only), so they work with the
  supervisor wedged. Anything else is one line (`ctlLine`: every word `Serve.quoteArg`ed, so the tokenizer reads the
  same words back; QuickCheck) on the serve socket, the write side shut, every JSON report line copied to stdout as
  bytes until the loop hangs up. Exit 1 when unreachable or a line is a `serve` `bad-command`/`bad-seed`/
  `bad-directive`/`bad-load` or a `converge-stop` with `ok: false` (`reportFailed`); `quit` therefore exits 1.
  Output is the socket's JSON, not text (owner decision listed on the PR).
- **Ordinary CLI**: any other argv, through `getRecord` and `execCommandOrSeedWithRewrites` (`config`, `run tree`, ...).
- **Fixture**: `SreBox.RoleSupervisorFixture` + executable `salmon-role-supervisor-fixture` (seed `--slot NAME
  --seconds N`, one `SalmonInit.service` node running `/bin/busybox sleep N`; an invalid slot name fails `Configure`).
  **Not** a `GuestFixtures.defaultTargets` entry, so the default guest-fixtures directive renders as before; build it
  with `salmon-guest-fixtures config build --static --target salmon-role-supervisor-fixture`.
- **Tests**: `Test.RoleSupervisorSpec` Layer 0 (personalities + property, ctl targets, `ctlLine` round trip
  property and parse, boot lines + property, `serveCommand` equal to the CLI's parse, follow/http flags, `--once`
  refused, defaults, `readBoot` missing/broken/wrong version/good, `reportFailed` + property) and Layer 1
  (`superviseRole` in-process on a temp socket with a file-writing role: the document's seed converged once, `status`
  answers, `quit` refused and the loop still serves, `up` and a failing seed from a client, `history` shows the boot
  declaration; a broken document converges the static seeds and is named on the console line; no document uses the
  static seeds).
  `Test.InitReattachVmSpec` gains a fourth boot, `RoleBoot` (Layer 3, opt-in): the role fixture as the supervisor
  slot (no argument) with `/etc/salmon-init.json` placed beside it. It waits for the channel line and `booting from
  /etc/salmon-init.json (id vm-boot-1, 1 seed(s))`, the node's `Spawned "sleeper" N`; checks the `sleep` is PID 1's
  child and the supervisor too, the socket exists; `ctl status` exits 0 with a `status` report naming the sleeper,
  `ctl quit` exits 1 with the refusal, a `salmon-role-supervisor-fixturectl` symlink in `/run/bin` answers
  `status --select sleeper`, the supervisor is still the same pid; then `ctl poweroff` (PID 1's socket) powers the
  guest off (seen on the monitor). It needs the static role fixture (`$SALMON_ROLE_SUPERVISOR_FIXTURE`, else the
  musl output directory); the other three boots are unchanged and still use `salmon-init-supervisor-fixture`.
- **What was run** (2026-12-19, qemu with KVM, the smoke tree's Debian 6.12 kernel, Ubuntu's static busybox, a musl
  `salmon-init` from this tree): `Test.RoleSupervisorSpec` (19 cases) three times; the role fixture built static by
  `salmon-guest-fixtures config build --static --target salmon-role-supervisor-fixture` (Alpine, ~55 MB); with
  `SALMON_TEST_VMS=1`, `-p '/services survive/'` all 20 cases twice, the `RoleBoot` boot ~8 s, so the first real
  boot of a cabal-built role supervisor under salmon-init as PID 1. The existing serve groups (`Salmon.Actions.Serve*`,
  `serve --json-log`, http-server flag, OpenAPI, status sink, report JSON, pass phase: 300 cases) pass unchanged;
  `cabal build all` passes.
  After the owner's broken-document change (same day, rebased on master): `cabal build all`; `-p '/role supervisor:
  entry point/'`, 16 cases (13 Layer 0 + 3 Layer 1) pass. The `RoleBoot` VM boot was **not** re-run (it uses a good
  document, which the change does not touch).
- **What was not run**: `--follow` from inside a guest (only the flag parsing is tested), `--http` in the guest, a
  supervisor restart by PID 1 while the role's socket is held (the stale socket is replaced by `Socket`'s own rule,
  untested here), `reboot`/`halt` (only `poweroff`), a build with `salmon-ops -http-server`, and any real role (the
  only role is the fixture). Note under salmon-init the loop's own text reports (`serve: ...`, including what a ctl
  client typed) go to the console.
## `Nodes/InitImage.hs`: salmon-init image assembly, and its boot test (feature `c174f970`)

`specs/salmon-as-init.md` Milestone 1 / Testing 1-2: the place the cargo and the cabal build meet,
as an `Op`. `assemble r tree img` is an `init-image` node (ref: the tree's path) over one
`init-image-file` node per placed file (ref: the file's host path, after `guestPath` normalises the
guest path), each standing on `tree` (the node that makes the root, e.g. `ensureVm9pBoot` injected
after `rootTree`; `realNoop` for a tree made elsewhere). `initPlacement` is `/sbin/salmon-init`
mode `0755`; `imageExtras` takes anything else (a supervisor, a `Literal` `/etc/salmon-init.conf`).
`initKernelArgs` (`init=/sbin/salmon-init`) goes in `vm_extra_kernel_args`.

- **Inputs are built already**: the binary is a host path; nothing here runs cargo (a root fixture
  would need root's cargo). Bytes are read at `up`/`check` time. **Not for secrets**: a `Literal`
  is shown in `notes` (so a changed conf is a changed representative); a `FromHostFile`'s bytes are
  not (only its path), so a rebuilt binary is not a changed representative, but `check` compares
  bytes and `up` replaces it.
- **`check`** is `Success` for a regular file (by `lstat`) with the source's exact bytes and mode.
  **`up`** writes `.NAME.salmon-tmp` beside the target, `chmod`s, renames over it (a 9p guest never
  sees half a binary). **`down`** removes only a regular file whose bytes are still the source's;
  anything else is reported `LeftInPlace`.
- **Containment**: the target's directory must exist (nothing is created) and, after
  `canonicalizePath`, be inside the canonical root. Debian's relative `sbin -> usr/sbin` passes; an
  absolute symlink out of the tree is refused, not followed onto the host.
- **`Qemu` additions** (nothing `setup` renders changed): `kernelCmdlineWith` (what `kernelCmdline`
  now calls; a property pins the old literal rendering), `ConsoleBoot`/`consoleBootArgs` (no unit, no
  bridge, `-nodefaults`, no NIC, monitor then serial on unix sockets, the serial `wait=on` so no
  output is lost, `-no-shutdown` so a power-off stays visible; a reboot still reboots), and
  `poweredOff`/`interpretPoweredOff` (`VM status: paused (shutdown)`; `runState` still reads that as
  `Paused`, through the shared `askStatus`/`statusLine`).
- **Fixture** `salmon-qemu-init-rootfs-fixture BINARY [ROOT]` (root; default
  `/var/lib/salmon-test-vms/init/root`): `rootTree` with only `linux-image-amd64`, `ensureVm9pBoot`,
  `assemble`, and a fixture-local node emptying root's password (`chroot passwd -d root`) so the
  getty leads to a shell. The guest has no network device at all.
- **`Test.InitBootVmSpec`** (Layer 3, outside the `heavy` group: no bridge, no fixed address, so a
  `-p` on it pulls in nothing): boots that tree with `consoleBootArgs`, expects salmon-init's
  `console: started /sbin/agetty` line and `login: `, logs in as root, checks
  `pid1=$(cat /proc/1/comm)` is `salmon-init`, sends `kill -USR2 1`, and waits for `poweredOff` on
  the monitor, then `sync, then` on the console. Skipped loudly without qemu, without root or
  `cap_dac_override` on qemu (the 9p export is `passthrough` of a root-owned tree), or without the
  tree. KVM when `/dev/kvm` opens, TCG otherwise.
- **What was run** (unprivileged, no qemu): `Test.InitImageSpec`, Layer 0 (guest paths, refs,
  help/notes pinned, graph shape by `foldDag`, changed representatives, kernel args,
  `consoleBootArgs` pinned with and without KVM, the power-off parser; QuickCheck: `guestPath`
  normal/idempotent/under the root, `..` refused, ref independent of spelling, `kernelCmdline`
  unchanged, half a status line is no answer) and Layer 1 in a temp tree (place, skip, replace,
  mode repair, literal conf, symlink escape refused, missing parent refused, `down` only what it
  placed, a property over random bytes and modes), and the real static musl `salmon-init` placed
  into a temp tree and executed from there (it refuses: not PID 1, exit 2).
- **What was not run**: the fixture (needs root: not built here), and **the boot test, never**:
  qemu is not installed on the machine this was written on. So agetty-on-`ttyS0` login, the empty
  password reaching a shell under Debian's PAM, `-no-shutdown` reporting `paused (shutdown)`
  after salmon-init's `reboot(RB_POWER_OFF)`, and the 9p boot of this tree are all unverified.
  salmon-init had still never run as PID 1 (since: `Test.InitReattachVmSpec`, below, booted it without root).

### `Test.InitReattachVmSpec`: kill the supervisor, services survive (feature `4b853800`, milestone 2's VM tests)

The first time salmon-init ran as PID 1. **No root anywhere**: the spec builds its own guest tree as the invoking
user in a temp directory with `InitImage.assemble` (salmon-init, a static busybox, the supervisor fixture, a stand-in
`/sbin/agetty` script that execs a busybox root shell, and `/etc/salmon-init.conf`), and boots it with
`Qemu.consoleBootArgs` plus `readOnlyRoot` (the 9p fsdev gets `readonly=on`) and `ro` after the tier's `rw` on the
kernel cmdline, so the guest cannot write into the tree (qemu here has `cap_chown`; a file the guest's root made would
be root's). The kernel and its 9p-capable initrd are read **by path** from an existing Debian tree
(`$SALMON_INIT_VM_KERNEL_ROOT`, default the smoke rootfs `/var/lib/salmon-test-vms/smoke/root`), not copied. This is
not card `3cd0511d` (building the debootstrapped rootfses rootless): it needs no Debian userland at all, and
`Test.InitBootVmSpec`'s root-built `init` tree (agetty, PAM login) is still unbuilt here.

- **`SreBox.InitSupervisorFixture`** + executable `salmon-init-supervisor-fixture` (salmon-ops-recipes `fixtures/`):
  the hardcoded service list, one `SalmonInit.service` node on slot `sleeper` (`/bin/busybox sleep 86400`), kept by
  `Upkeep.withUpkeep` over `newSystemClient` (the fd-3 channel); each node report is one console line,
  `salmon-init-supervisor-fixture: spawned|attached|started|exited SLOT pid=N [status=...]` (`renderReport`,
  `parseReportLine`). It is one of `GuestFixtures.defaultTargets` (the owner's answer on PR #389), so a plain
  `salmon-guest-fixtures config build --static | salmon-guest-fixtures run up` builds it and the VM cases no longer
  skip for want of it. Given any argument (`--help`, as `QemuSmokeSpec`'s second case runs every built fixture) it
  prints `usage: ...` to stderr and exits 1 without starting; with none (how salmon-init runs it) it tends.
- **What that changed for anyone running the default guest-fixtures directive** (both flavours): one more target
  built and copied out, `salmon-init-supervisor-fixture`, so `specTargets` in `config build` output gains it; the
  `guest-fixtures-build` node's `help` (which lists the targets) gains `, salmon-init-supervisor-fixture`, so its
  representative changes and the next `run up` runs it (it has no check and always runs anyway). Its `ref`
  (the output directory) and `notes` are unchanged, and so is every other node (Containerfile, image, volume,
  output directory). A directive saved before, with its own `specTargets`, renders as it did. The Debian-flavour
  build of it is a glibc binary no spec uses (the guest of `InitReattachVmSpec` has no libc; it reads the musl one).
- **Three boots** (a `sequentialTestGroup`, ~8 s each under KVM): *Reattach*: the conf's bad line 5 is reported and
  skipped; the service is PID 1's child; `kill -9` the supervisor; PID 1 restarts it; the new one reports `attached
  sleeper pid=S` (same pid, nothing started); the same `sleep` still runs, still PID 1's child, one of it; `kill S`
  is seen by the new supervisor (`exited ... status=signaled:15`) and it starts a new one (a subscription, not a
  poll). *CorruptConf*: a NUL byte, `ignored (it holds a NUL byte); compiled-in defaults`, no supervisor started,
  shell reached. *BackoffOff*: `/bin/busybox false` as the supervisor with `initial_delay = 1h` and
  `salmon_init.backoff=off` restarts every 100 ms (10 restarts awaited, the `!!!` lines included). Each ends with
  `kill -USR2 1`, the power-off seen on the monitor, and `sync, then` on the console.
- **Prerequisites** (each skipped loudly): `SALMON_TEST_VMS=1`, qemu, the kernel tree, and three **static** ELFs
  (`elfIsStatic`: no `PT_INTERP`): `$SALMON_INIT_BIN` else `../rs/target/x86_64-unknown-linux-musl/release/salmon-init`,
  `$SALMON_INIT_VM_BUSYBOX` else `/usr/bin/busybox` (`busybox-static`), `$SALMON_INIT_SUPERVISOR_FIXTURE` else the
  musl output under the guest fixtures' directory. `SALMON_INIT_VM_TRANSCRIPT=1` prints each serial transcript.
- **Run (2026-12-18, qemu 10.2.1, KVM, Ubuntu's busybox 1.37.0 static, the smoke tree's Debian 6.12 kernel)**: all 17
  cases passed, three times in a row (Layer 0 + the tree assembled + the three boots, ~24 s). Layer 0: the fixture's
  node (ref, `Reattach` marker, argv in notes); QuickCheck: report lines round-trip and are found after console noise,
  other reports parse as nothing, `readOnlyRoot` changes only the root fsdev and is idempotent, placements are valid,
  unique guest paths in the tree's directories, supervisor console lines parse to their pid, `elfIsStatic` on
  synthetic headers and arbitrary bytes. Seen on the way: as PID 1 under Debian's initrd every stage-0 mount is
  already there (`already mounted` x5); on power-off PID 1 logs `hanging up on a client that is not reading` for the
  supervisor's connection while it is being stopped (harmless, but noisy).
- **Run (2026-12-18, after the owner's answers, rebased on master `06b1622`)**: `salmon-guest-fixtures config build
  --static --out DIR | ... run up` (no `--target`; cached Alpine image and volume) built the five stripped static
  binaries; with `SALMON_GUEST_FIXTURES_DIR=DIR` and no `SALMON_INIT_SUPERVISOR_FIXTURE`, `-p '/services survive/'`
  passed all 17 cases twice (~25 s), nothing skipped. On the host, the musl fixture with `--help` prints its
  `usage:` line and exits 1. **Not run to a pass**: `QemuSmokeSpec`'s second case with the new fixture in it: on
  that day the smoke guest never answered SSH (`withVm: "root@10.99.0.2" never answered SSH`), in the first case
  too, which copies no fixture, so the guest's `--help` of the new binary was not seen.
- **Not run**: a supervisor that is a real `run serve` binary (the fixture is Upkeep alone: no seeds, no `World`);
  `status` from the new supervisor (milestone 5's check); a user switch; agetty/PAM login (the stand-in shell replaces
  them); a missing conf (the Rust tests cover it); salmon-init's own `/run` and `/dev` mounts (the initrd made them);
  TCG (only KVM was used).

## `SreBox.TunnelSidecar`: the join kit as a podman sidecar (F9)

The recipe of `specs/self-hosted-tunnel.md` 7.4: a service declared as a `Quadlet.Container`
(left as it would be without the tunnel) and the kit as a second quadlet in its network namespace
(`Quadlet.containerNetworkOf`, see the Quadlet entry), so the kit reaches the service on
`127.0.0.1` and nothing is published. `sidecar SERVICE IMAGE JOIN KEY` names it `SERVICE-tunnel`;
`kitContainer` is its quadlet (same scope, directory and `WantedBy` as the service; `Exec=` of
guest paths only, `/run/tunnel/join.json` and `/run/secrets/tunnel.key` as in the kit's
`compose.yaml`; both host files bound `:ro`); `tunnelSidecar` is the two nodes, the kit's file
standing on the service's node through the kit's `Track'` (`withService`), so a failed service
leaves the kit `Blocked` and the service's unit exists before the kit's file names it.

- **The key is watched, keyed** (`containerWatched = [join, key]`, the quadlet's HMAC line).
  Load-bearing, not a convenience: a file bind holds the inode the container started with, so a
  rotation that puts a new file in place is not seen by a running kit; the watch makes it a
  changed quadlet and a restart. Neither the key nor a plain digest is in the quadlet, the label,
  `help` or `notes` (`TunnelSidecarSpec` checks the base64, base64url and `hashBytes` forms).
  The key is read only when the quadlet is rendered (the file node's `up`/`check`).
- **Refusals** (`sidecarProblems`): a relative path or one with a colon (a relative host path
  is a *named volume* to podman), join file = key file, a service that is a job. The kit's image
  being the service's own is no longer refused (see "Found by that run" below). A refused
  declaration adds a `tunnel-sidecar-refused` node the kit's file stands on, whose `up` throws
  `InvalidSidecar` with the problems (they are in its `notes` too): only paths, no secret.
- **Hardening, the default** (opt-in in feature `34dfc83e`, PR #295; the default since feature
  `5461e77d`, the owner's answer to escalation `28cfe6b4`): `sidecarHardened` makes the kit's quadlet
  `Quadlet.hardened` (`DropCapability=ALL`, `ReadOnly=true`, `NoNewPrivileges=true`), `compose.yaml`'s
  shape, and is `True` in `sidecar`. This is a deliberate exception to "do not change what existing
  declarations render", accepted by the owner: every kit declared before renders a new quadlet and
  restarts once at its next `up`. The kit needs no capability: its UDP socket is unprivileged, it
  reaches the service on loopback, and rootless podman maps the operator to the container's root,
  which owns the key, so no `CAP_DAC_OVERRIDE`. **The opt-out** (`sidecarHardened = False`, renders
  the kit as before hardening, podman's default capabilities) is kept for system scope or rootful
  podman, where a key file not owned by the container's user may need a capability or `User=` to be
  read (not run). The default is a Haskell record default only: `Sidecar` has no JSON form and no
  directive builds one, so there is no `FromJSON` missing-field case to set. **Run:** Layer 0
  (`TunnelSidecarSpec`: the kit's pinned quadlet now has the three lines after `Network=`; "by default
  …": the default is `True`, the opt-out renders none of the three and nothing else changed), and
  Layer 2 in `Test.TunnelLayer2Spec` with the real kit image (see there, "The kit hardened"; since
  `5461e77d` it takes the recipe's default rather than setting the field). `QuadletUserSpec`'s
  sidecar case now runs its `sleep` stand-in hardened too. **Not run hardened:** system scope,
  rootful podman, `compose.yaml` itself.
- **Not done:** nothing waits for the
  tunnel's handshake (`containerReady` could, with a probe the kit does not offer yet); writing
  `join.json`/the key is F6's `kit-issue`, here they are pre-provisioned paths; no binary or
  directive uses the recipe yet.
- **What was run.** See the Quadlet entry for `containerNetworkOf`. `Test/TunnelSidecarSpec.hs`
  (Layer 0): the kit's quadlet text pinned, the service's node described as without the kit, the
  graph's shape (kit file → service node, kit file → watch key), the refusals and the refusal node,
  and a scratch render of the keyed watch (no key bytes or plain digest; a rotated key changes
  the fingerprint, the same key does not). `QuadletUserSpec` "a sidecar in the service's
  namespace…" (Layer 2, user scope, rootless podman, `nginx:alpine` for both, the stand-in kit
  running `sleep` under a local tag of the image): passed here (podman 5.7, systemd user manager): the sidecar
  fetched nginx's page from `127.0.0.1:80` with nothing published, the key bound and not writable, a second pass
  applied nothing, a key rotated by rename restarted the sidecar and not the service and the sidecar then read the
  new key, a service restarted by salmon (description changed) restarted the sidecar (`PartOf=`) which reached the
  page again, the next pass applied nothing, `down` removed both. **Found by that run:** with one image for both, the
  graph had a cycle and five nodes `Blocked`: `imageNode` was keyed on the reference and stood on its container's
  track, which for the kit holds the service. `sidecarProblems` refused the same reference for both (PR #267) until
  `imageNode` became one stage per container (feature 5647ac94, keyed on the reference, auth file and quadlet path):
  the kit's pull now comes after the service's unit and is a skip, and the refusal is gone. Run for that: Layer 0
  only (`TunnelSidecarSpec` "a kit of the service's own image is no cycle", `QuadletSpec` "a container tracking
  another of its image…"); the Layer 2 case above still uses a local tag of the image and was not rerun with one
  reference for both. **Since feature `bae678ad`** the recipe ran end to end in `Test.TunnelLayer2Spec` (see there): the real kit,
  in a stand-in image, dialled the edge from the recipe's quadlet under user systemd, and a `kit-rotate` was picked up by
  the keyed watch (the kit restarted, the service not) with the page back through it. **Since feature `950468e5`** the
  kit there is the real image (`localhost/salmon-tunnel-kit`, `docker/Dockerfile`'s static binary on `scratch`)
  when it is built: the recipe's quadlet, unamended, ran it end to end (see `Test.TunnelLayer2Spec`). **Not run:**
  system scope; a pull of the kit's image (it is only ever built locally).

## `SreBox.TunnelEdge`: the tunnel's edge directive (F5)

`specs/self-hosted-tunnel.md` section 4, in `salmon-ops-recipes-experimental` (it uses ACME). `EdgeSpec` is the
directive the turnup (F6) will hand the edge, JSON through `Generic`, with no secret in it: names, addresses, ports,
paths, spokes' public keys. `edgeOp` composes existing builtins and adds no new kind of effect except one check:

- **Hub**: the edge is one peer of a `WireGuardMesh` seed (`meshSeedFor`): the edge with an endpoint, each spoke
  without one and a `/32`, one `edge -> spoke-NAME` TCP policy per spoke on its route ports, no router.
  `edgeHost` (`genHost` for the edge) has no keepalive, no route, no forwarding and no accept rule, so `hostOp` renders
  an input chain of established/related then drop. The seed's first argument is the edge's public key, used only in a
  spoke's view (F6 reads it back from the edge); the edge's own view passes a placeholder.
- **Prune**: `WG.peersExactly` with `DedicatedIface` (interface, port, hub address with the subnet's prefix) and every
  spoke's key, injected after the hub.
- **microdns**: `MicroDNS.systemdMicroDNSWith` (new, below) with the zone watched and prerequisites: `dnsSecretFile`, a
  365-day self-signed certificate for `127.0.0.1`, both made on the edge under `edge_state_dir/microdns`; an nft rule in
  a table of the tunnel's own (`tunnel_NAME`, input chain `microdns-web`, policy accept) dropping the web port on every
  interface but `lo` (`iifname != "lo" tcp dport PORT drop`); and `port53Free`, which changes nothing and refuses while
  anything but `microdns` holds UDP port 53 (`ss -H -lunp`; resolved's stub is named, salmon does not disable it).
  The zone (`renderZone`) is apex, `ns`, then one `A` per route, all to the public address; `ns` is refused as a route
  label. The binary is a path already on the edge (`edge_microdns_bin`), or, since feature `4c244621`, a copy the
  edge installs there from the turnup's upload (`edge_microdns_upload`; see "`SreBox.TunnelTurnup`", "microdns
  upload").
- **ACME**: `CertSigning.acmeSignWith` with `CommonNameAndSAN` for `*.DOMAIN` alone at `_acme-challenge`, standing on
  the microdns unit. `postTxtLoopback` posts to `https://127.0.0.1:PORT/register/txt/LEAF/VALUE` with the HMAC header;
  TLS trusts only microdns's own certificate (`checkFQHN` off: the pin is the check); the secret is read at call time.
- **Proxy**: `Nginx.Edge.setup` with `nginxConfig` (every route on the wildcard certificate), standing on the ACME node
  and the pruned hub.
- `problems` collects every refusal (name, domain, public address, interface name, ports, paths, `https://` directory,
  email, route labels, duplicates across spokes, the mesh's and `Nginx.Edge.validate`'s); a refused directive is one
  `tunnel-edge-refused` node whose `up` throws `InvalidEdge` (paths, names and addresses only).

`SreBox.MicroDNS.systemdMicroDNSWith` / `UnitOptions` (`unit_watch_zone`, `unit_prerequisites`):
`defaultUnitOptions` adds nothing, and `systemdMicroDNS` is `systemdMicroDNSWith defaultUnitOptions` (same nodes,
notes, edges and watched files; `Test.TunnelEdgeSpec` compares the folded graphs). Prerequisites are injected under each
of the four file copies, not under the unit, so the copies wait for the files they copy. The zone file and the unit
file are siblings under `systemdServiceWatchingWith`: whether a changed zone restarts microdns in the same pass or the
next depends on the order the driver takes them in, which was not checked.

**Run:** Layer 0 (since F12 also Layer 2, see "`Test.TunnelLayer2Spec`"; two Layer 0 cases added there for the guards), `Test.TunnelEdgeSpec` (26 cases, with the whole experimental suite, 128 passing, the ACME Layer 2
cases skipped for want of a microdns binary): refusals, the zone, the edge's and a spoke's mesh views, the prune's
identity, the route table, the nft rule's text, the port-53 verdict on `ss` fixtures, the folded graph's order (hub ->
prune -> nginx; secret, certificate, nft rule and port check -> microdns unit -> ACME -> nginx), a dropped spoke gone
from the peers and the table, no byte of a key file under the state directory in any `help`/`notes`, the refusal
node, the JSON round trip, and the `UnitOptions` default. Built through a local project file with
`packages: salmon-core salmon-ops salmon-ops-recipes salmon-ops-recipes-experimental` and `constraints: kitchen-sink
==0.2.0.0`. **Not run:** any of it on a machine: no `wg`, `nft`, `ss`, microdns, nginx or ACME order was executed by this
recipe; the nft rule's listed form is assumed from `nft list`'s usual printing, not checked; `postTxtLoopback` never
talked to microdns's `tls` listener (whether its self-signed certificate validates under the pin was not checked);
`port53Free` against a real resolved; Let's Encrypt.

**What `run down` keeps (F6's second slice, 2026-12-12; escalation `5fed85bb`, option b).** `keptOnDown` (an `fmap`
over the whole edge graph, applied in every role) makes `down` a no-op on `keptRefs`: the WireGuard private key
(`wg-write-pk`, already without a `down`) and its `directory`, the ACME account key (`jwk`, idem) and its `directory`,
and adds `edgeKeptNote` to their notes (so those four nodes' representatives changed once; nothing else's did). Before,
both plain `FS.dir`s refused a non-empty directory on `down` (reported `Failed`, which blocks what they stand on). Not
kept, by reading: the certificate, its key and CSR, and microdns's self-signed key and CSR are under
`Certificates`' `retainedDir`s, so `down` renames them aside (a later `run up` orders a new certificate); the microdns
copies, the zone, nginx's files and the peers go. (Corrected by the Layer 2 run, "`Test.TunnelLayer2Spec`": the nft
rule and the interface have no `down` and stay; microdns's secret and certificate were not renamed aside but left in
place, and `microdns/` is now kept and its certificate removed; packages are kept.) `tunnel-edge-serve-binary` now has a
`down` that removes the copy (its notes say so instead of "kept by run down"), after the unit's `down` has stopped the
loop, so that `serve/`'s own `down` can find it empty. The serve unit's `down` was `Systemd`'s `stop`, which left the
`multi-user.target.wants` link dangling once the unit file was removed; since feature `c4633739` it is
`Systemd.disablingOnDown`'s (`systemctl disable --now`, and on a later `run down` the dangling link of an earlier one is
removed; see the Systemd notes). Only the serve unit's node changed (one more note); the microdns and nginx units kept
the plain `down`. Since feature `1760ba6f` that `down` is every authored service's default, so the serve unit no longer
applies `disablingOnDown` itself (its node renders the same: the note was already there), and the microdns and nginx
units have it too (one note each). **Run:** Layer 0 (`Test.TunnelEdgeSpec`, "installing: run down disables the serve unit …": the note on
that node only, its text, the argv); the `down` itself against a user manager only (Systemd notes). **Not run:** the
edge's `run down` with it, `Test.TunnelLayer2Spec` was not rerun.
**Run:** Layer 0, `Test.TunnelEdgeSpec` ("run down keeps", 4 cases, 7 since feature `4f965d58`): the kept note on exactly `keptRefs` in all three
roles with no conflict, the refs' default paths, the four nodes' `down` run on a temporary state directory leaving
every file and directory, the binary copy's `down` removing it and the socket and a second `down` doing nothing; since `4f965d58`
also `microdns/` kept full, its certificate removed, and `packagesKept` on a package that does not exist (a regression
fails there, not on the machine). **Run since (Layer 2, feature `4f965d58`):** the edge's `run down` and the `run up`
after it in `Test.TunnelLayer2Spec` (steps 13 and 14); it found the four defects listed there, fixed.
Also left: the per-route certificate fallback as an option; IPv6 listeners; CAA in the zone; a Layer 2 run (F12); the edge
reboot (F10, first slice below); the GCP address through `Deferred` (F7).

**What `run down` deletes last (feature `fbe643eb`, escalation `3ca836a5` option B, 2026-12-12).**
`tunnelTeardown` (an `fmap` over the whole edge, every role) gives the WireGuard interface (`wg-iface`) and the
`tunnel_NAME` nft table (`nft-table`) a `down`, guarded by identity: the marker `edgeMarker` = `salmon:tunnel:NAME`
(the GCP rules' description), set **only by the `up` that creates the thing**: the interface's `up` asks
`WG.linkExists` first and, when it was absent, runs `ip link set dev IFACE alias MARK` after the plain `up`; the
table's `up` runs `nft -j list table inet TABLE` and, when absent, `nft add table inet TABLE { comment "MARK" ; }`
(else the plain `nft add table`; `add table` with a comment on an existing table changes nothing anyway, checked
with nftables 1.1.6 on kernel 7.0). The `down` reads `ip -j link show dev IFACE` / `nft -j list table inet TABLE`
(`ifaceOwnership`/`tableOwnership`, pure): absent is nothing to do; the alias/comment exactly the marker deletes
(`ip link del dev IFACE`, `nft delete table inet TABLE`, the table's chains and rules with it); anything else is
left and reported (`TeardownLeft`, names and the marker only); a read that fails otherwise throws. Both nodes are
at the bottom of the edge (server, peers, prune, nginx stand on the interface; the chain, the web-port drop,
microdns, ACME and nginx on the table), so the driver takes their dependants down first. For a second `run down`:
the peers' `down` (`wg set IFACE peer K remove`) does nothing once the interface is gone, and microdns's and
nginx's service nodes' `down` was `standDown` (stop only when `is-active` says it runs): the plain `systemctl
stop` failed with `Unit ... not loaded` (exit 5). Since feature `1760ba6f` `tunnelTeardown` no longer touches
them: their default `down` is `Systemd.disablingOnDown`'s (`disable --now` while the unit file is there, then
stop-if-active and the own link), and `standDown` (still the serve unit's stop before a `run up` applies a
node, `standingDown`) is `Systemd.stopIfActive System`, the same code as that default's stop-if-active step. Also for it, in `salmon-ops`: `Filesystem.fileCopy`'s `down`
is now `removeFileIfPresent` (it failed on an absent copy; `filecontents` and `dir` already tolerated that), a
change to every caller's `down` from failing to succeeding on an absent target only.

What renders differently (a one-time representative change, nothing restarts: these nodes are not units and the
serve directive's bytes are unchanged): the interface's notes gain `ifaceTeardownNote` (which says taking the
edge down cuts every live spoke), the table's `tableTeardownNote`, the root's `edgeTeardownNote` and its help a
`; run down cuts every live spoke` suffix. No other node's help, notes or ref changes; the peers, units and
file copies change only `down`. An edge whose interface or table was made before this (no marker) keeps them on
`run down` and reports so; the serve loop re-creating them after a reboot marks them.

**Run:** Layer 0, `Test.TunnelEdgeSpec` "run down deletes the interface and the nft table" (6 cases: the argv,
ownership on `ip -j`/`nft -j` fixtures, the notes in every role and only those three nodes naming the marker, the
order on the way down, the peer refs covering every peer node) and `Test.FilesystemSpec` (a `fileCopy` down
absent, present, twice). By hand in a throwaway edge-image container (`--network none`, its own namespace): a
`run down` of the installing directive on a fresh edge (what a second one finds) exits 0; a marked `wg-tun` and
`tunnel_tun` are deleted; unmarked ones are left with both `TeardownLeft` lines. Layer 2, `Test.TunnelLayer2Spec`
step 13 extended (see there). **Not run:** an upgrade of an edge deployed before the marker; `standDown` on a
unit that is `failed`.

**The table and its chain are checked; a rename under `serve` (feature `133a1b15`, 2026-12-18).** The owner's
chat request restating option B (card `133a1b15`) found the `down`s above already on master; what it added:
`tunnelTeardown` also gives the `nft-table` `tunnel_NAME` a `check` (`tablePresence`, from the `down`'s own
`nft -j list table` read: there, marked or not, is `Success`; absent `Failure`; another failure `Unknown`) and
the `nft-chain` `microdns-web` one (`chainPresence`, `nft list chain inet TABLE microdns-web`). Before, both were
`Immaterial`: `run up` re-ran `nft add table/chain` every pass (harmless), and under `serve` both parked, so a
table deleted behind salmon's back was never re-made and the web-port drop's own check failed for ever (its
`up` cannot add a rule to a missing chain). The interface already had `WG.iface`'s check. Only `check` changes
on those two nodes, which is not part of a representative: no help, notes or ref changed, nothing restarts.
A `run up` now skips `nft add table/chain` when they are there. `specs/wireguard-mesh.md` 2.4 names the edge
as the one exception to "interfaces and tables are kept"; `hostOp`, `WG.iface` and `Nft.table` are unchanged.

A rename under `serve` (`up` new then `down` old, or `only` new), checked against `Salmon.Op.Ledger` and
`Serve.recordWith`/`retune`: a node is `TurnUp` while any live declaration's contribution holds its ref.
- With the default interface (`wg-` <> name) a rename renames the interface: `wg-NEW` is another node, made
  and marked by the new declaration, and `wg-OLD` goes down with the old one (deleted, it carries `OLD`'s
  marker). Both listen on `edge_wg_port`, so between the `up` and the `down` the new `wg-server` fails on the
  busy port and comes up once the old interface is gone (by reading; not run).
- With `edge_wg_iface` kept, the interface, server and peers are the same refs, still wanted after the
  retraction, so the old declaration's `down` does not touch them (Layer 0, below). Two caveats: while both
  are live, `wg-iface` is described twice with different notes (the marker's name), so it is reported
  `Conflicting` and the new description wins; and the interface keeps `OLD`'s alias (the new `up` found it
  there and does not mark what it did not create), so a later `run down` of the renamed edge leaves it and
  reports `TeardownLeft`. The tables are per name: `tunnel_OLD` goes, `tunnel_NEW` is made. Re-marking an
  interface that carries another tunnel's marker would be taking over; not done (an owner question).

**Run:** Layer 0, `Test.TunnelEdgeSpec` "the table and its chain are checked; a rename under serve" (4 cases:
`tablePresence`/`chainPresence` on fixtures; the two renames through `Ledger.declare`/`retract`, with the
marker caveat on `ifaceOwnership`). Layer 2, `Test.TunnelLayer2Spec` step 8b (see there). **Not run:** a
rename under a real `serve`; the port clash on the default rename.

**AppArmor's `wg` profile (card 3494b183, 2026-12-12).** The owner's answer (escalation `13cdf1f5`): the
edge declares an AppArmor override rather than moving its key. `wgAppArmorOverride` is
`LocalOverride "wg" [Allow KEY "r"] AbsentSkips` (KEY: `path_wg_private_key`), or nothing when the key is
already under `/etc/wireguard/` (the stock profile's `@{etc_rw}/wireguard/{,**}`; a `..` component or a
look-alike prefix such as `/etc/wireguard-x` does not count) or with `edge_wg_apparmor: "none"`. In
`edgeOp` the mesh's `binWg` track is wrapped so that every node using `wg` (genkey, the server, the
peers, the prune) stands on the override, which stands on the `wg` package (the package may be what
brings the profile on some distribution). `bin_apparmor_parser` (new `Binaries` field) is `ignoreTrack` in
`debianBinaries`: the override acts only where the profile exists, which comes with AppArmor's own
userspace, so installing AppArmor is not the edge's business. The rule reads the key only: `wg
genkey`/`pubkey` work on inherited descriptors, and AppArmor does not mediate directory traversal.
`run down` removes the override (salmon's file) after every `wg` node's `down`; the key itself is kept.

What renders differently, and why it is not opt-in: an existing edge with the default state directory gains
one node (`apparmor-local-override`, `/etc/apparmor.d/local/wg`) and its `wg` nodes gain that predecessor;
**no existing node's help, notes or ref changes** (Layer 0 compares them), and the serve unit's directive
file keeps its bytes (`edge_wg_apparmor` is not written when absent, by a hand `ToJSON` that drops only that
key), so nothing restarts. Opt-in would leave the default path broken on Ubuntu 26.04, which is the card.
On a host without the profile the node answers `Success` and does nothing. Risk: a host whose
`/etc/apparmor.d/local/wg` holds rules salmon did not write now fails the override's `up`
(`NotSalmons`), which blocks the interface; `edge_wg_apparmor: "none"` is the way out. The turnup file
(`SreBox.TunnelTurnup`) has no key for it yet. An edge under `/etc/wireguard` (the Layer 2 test's)
renders exactly as before.

**Run (2026-12-12): Layer 0 only**, `Test.TunnelEdgeSpec` "AppArmor's wg profile" (6 cases; the experimental
suite 223 passing, 4 Layer 2 ACME cases skipped for want of a microdns binary): the override's value for
the default path, none, `/etc/wireguard`, a look-alike prefix and `..`; one override node, no conflict, after
the `wireguard` package and before `wg-server`, `wg-peers-exactly` and `wg-write-pk`, its rule in its notes;
every other node's help and notes equal to the `none` graph's; the installing role; the JSON (absent not
written, the key set of an encoded directive equal to before, both values round-trip, others refused).
**Not run:** the override on a real host: no `apparmor_parser`, no profile loaded or reloaded, no `wg set`
against the overridden profile (whether `PATH r,` in `local/wg` is enough for `wg`'s `fopen` was not
checked on a kernel), and `Test.TunnelLayer2Spec` was not rerun (its state directory is under
`/etc/wireguard`, so its graph is unchanged). With the default path in that container the override could
not help: the profile that confines `wg` there is the host kernel's, and the image installs no `apparmor`
package (so `/etc/apparmor.d/wg` is presumably absent and the override skips; not checked).

**Restart guards (F12).** `restartWhenStale` follows each unit (`tunnel-edge-restart-if-stale`, keyed on the unit):
it restarts the unit when its unit file or a file it reads (nginx: `Nginx.Edge.watchedFiles`; microdns: the zone)
changed strictly after the unit's current activation began (`systemctl show --timestamp=us+utc` `InactiveExitTimestamp`
against each file's ctime; `staleVerdict` is the pure part). The ACME node stands on microdns's guard, the edge's root
on nginx's. Added because the Layer 2 run showed the service nodes alone leave a changed edge serving the old
configuration, for two reasons that are `Systemd`'s, not the edge's, and are **not fixed there** (a decision for every
caller; see "`Test.TunnelLayer2Spec`"): (1) `checkService` relies on `NeedDaemonReload`, and the first service node of a
pass to `daemon-reload` clears it for every other unit, so nginx's rewritten unit was skipped after microdns's
restart; (2) the unit file's watch line is computed before the watched files are rewritten in the same pass (the unit
file node does not stand on the service's `Track'`), so a changed table or zone reaches the unit one pass late, and the
next, unchanged pass restarts both services once more. A first version used `Systemd.restartServiceWatching`, whose
whole-second comparison restarted a unit a second time right after its service node had, and four passes in ~8 s ran
`salmon-microdns.service` into systemd's start limit (`restart` exited 1): hence microseconds.

**Under `run serve` (F10).** `EdgeSpec.edge_serve :: Maybe ServeRole` (absent decodes as `Nothing`; JSON
`"install"`/`"tending"`). `Nothing` and `ServeTending` build the edge exactly as before (Layer 0 compares the folded
graphs). `ServeInstall`, what `TunnelTurnup.edgeSpecOf` now always sends, adds above the edge's root:
`STATE_DIR/serve/salmon-tunnel` (`tunnel-edge-serve-binary`, a copy of `/proc/self/exe`, checked by comparing bytes
(`sameFileBytes` since feature `f9c8d9ba`: sizes, then 64 KiB chunks, both handles closed on return; it read both files
lazily before, which left their handles open when the bytes differed early, and GHC's lock then refused a write to the
copy, the failure the microdns install's case had shown; Layer 0, `Test.TunnelEdgeSpec` "the serve binary's check"),
written to `.new` then renamed, no `down`), `STATE_DIR/serve/edge.json` (`serveDirectiveJson`: `{"edge": SPEC}` with
`ServeTending`, the key `TunnelTurnup.Directive` decodes; no secret in it), the system unit `salmon-tunnel-NAME.service`
(`serveUnitConfig`: `BIN run serve --up-directive edge.json --listen STATE_DIR/serve/serve.sock`, root,
`Restart=on-failure`, `WantedBy=multi-user.target`; `--listen` is what keeps the loop alive with systemd's `/dev/null`
stdin), then `restartWhenStale` on the unit file, the directive and the binary, then `tunnel-edge-served`. Every node of
the edge is wrapped by `standingDown` (an `fmap` over the graph; help, notes and refs unchanged): its `up`/`down` first
stop the serve unit when it is active, `up` only when the node's own check, asked again, says `Failure`/`Unknown`
(`needsApplying`). So an unchanged directive leaves the loop running, and a changing one never has two processes acting
on the edge (the loop, left running on its old directive, would put a revoked peer back or prune a new one until
restarted). A `run up` that fails before the end leaves the unit stopped until a later successful `run up` or a reboot
(said in the root's notes). `problems` refuses a state directory whose socket path passes 100 bytes, installing only.
The turnup file has no key to turn it off.

**`wg-server` gets a check, on the edge only (`serverChecked`).** `WG.server` has no check (`Immaterial`), so under
`run serve` it parks after its first pass. The first Layer 2 run of F10 showed the consequence: after `ip link del
wg-tun` the loop re-created the interface (its check) and re-added the peer (its check), but the interface had no
private key and a random listen port, and the kit never handshook again. `serverChecked` replaces that one node's check
(ref `wg-server IFACE`) with `wg show IFACE listen-port`/`public-key` against the declared port and `wg pubkey` of the
key file (read at check time, given on a pipe; `serverVerdict` is the pure part; public keys only in its reasons). It
also changes the edge's `run up`: a satisfied `wg set` is no longer re-run each pass. **Not fixed in `WG.server`
itself** (adding a check changes every caller's `run up`, a decision): every other `WG.server` caller under `run serve`
(`WireGuardMesh.hostOp` on a host spoke) has the same gap.

**Run (F10, 2026-12-12, the author's workstation, podman 5.7, kernel 7.0):** Layer 0, `Test.TunnelEdgeSpec` (10 new
cases: no role and tending fold the same; installing keeps every edge node's description and orders edge root, binary
and directive before the unit and the guard; the unit's lines; the directive file decodes back to the tending spec; the
field's JSON; `needsApplying`; `standingDown` and `serverChecked` change no help/notes/edges; the socket refusal;
`serverVerdict`) and `Test.TunnelTurnupSpec` (1: the turnup sends `install`, and its unit's file decodes as `DirEdge`
of the tending spec). Layer 2, `Test.TunnelLayer2Spec` extended (see there); the whole experimental suite, 170 tests, passing with the ACME and tunnel Layer 2 cases running. Built through a local project file
(`packages: salmon-core salmon-ops salmon-ops-recipes salmon-ops-recipes-experimental`, `constraints: kitchen-sink
==0.2.0.0`, `allow-newer: acme-not-a-joke:filepath`). `salmon-ops` and `salmon-ops-recipes` are unchanged and their
suites were not rerun. **Not run:** the turnup's ssh path installing the unit (the test runs the edge directive with
`podman exec`); a real machine's reboot (a systemd container's `podman restart` stands in: same writable layer, new
network namespace, so no interface and no nft rules); a renewal that came due by time (the test replaces the
certificate with a one-day one on the same key; **run since** by feature `5527f284`, step 10b of
"`Test.TunnelLayer2Spec`"); Let's Encrypt; `run down` of the installing directive (the unit,
binary and directive have no teardown; the open escalation on F5's kept nodes); an operator on the socket. The edge's
other `Immaterial` nodes were not audited for `wg-server`'s parking gap beyond what the test exercises. The loop's
journal is chatty: directory nodes re-apply on the delay ladder (`supReapply`) and each logs `Eval`/`Done`.

**The ACME renewal window (feature `291943db`, owner's answer to escalation `5cb2c6d8`).** `acmeChallenge_dns01`'s
check was `checkCertNotExpiringSoon` (`openssl x509 -checkend 86400`), so a 90-day Let's Encrypt certificate was
renewed a day before it expired. It is now `Certificates.checkCertNotExpiringWithin` the `Challenger`'s
`challengerRenewal :: Acme.RenewalWindow` (seconds), **14 days by default** (`Acme.defaultRenewalWindow`;
`renewalWindowDays`). `CertSigning.AcmeConfig` has `acme_cfg_renewal` (a new required field: every construction in
the tree passes `defaultRenewalWindow` or the edge's value); `EdgeSpec` has `edge_acme_renew_days :: Maybe Int`
(refused below 1; not written when absent, so the edge directive and the serve unit's directive file keep their
bytes; carried to the serve unit's directive when set); the turnup file has `acme.renew_days` (optional, written out
only when set) which `edgeSpecOf` passes on. **What changes for an existing declaration:** only *when* it renews, 14
days before expiry instead of one; under `run serve` the running loop keeps its old check until it is restarted with
the new binary. Nothing it renders changes: same refs, help and notes (the window's note, "renews when the certificate
expires within N days", is rendered only for a window other than the default, so changing the window is a changed
representative: `run serve` re-checks the node, it does not re-order unless the new window makes the certificate
due), the same directive bytes. `checkCertNotExpiringSoon` (the self-signed and CA-signed openssl nodes) keeps its
day, and its failure text is unchanged ("expired or expiring within a day"). A window as long as the CA's
certificates makes every pass order a new one: nothing refuses that, since the lifetime is not known before the
order (Let's Encrypt's 6-day `shortlived` profile under the default would). `SreBox.KitchenSinkEdge`'s ACME is
kitchen-sink's own renewal, untouched. The Layer 2 test (`Test.TunnelLayer2Spec`, step 10b) depends on a one-day
window, so its turnup file sets `"renew_days": 1`, and step 9 now asserts the serve unit's directive carries it.
**Run:** see "`Test.TunnelLayer2Spec`", "The renewal window made a parameter".

## `Test.TunnelHostSpokeSpec`: a host spoke following the edge's name (Layer 2, feature `4bb5fc38`)

In the experimental suite. Rootless podman, a network of the test's own, three containers of
`localhost/salmon-tunnel-l2-edge:1` started with `--entrypoint sleep` (no systemd) and `--cap-add NET_ADMIN` in their
own user and network namespaces; no host port, nothing on the host's WireGuard, routes or nftables; nothing pulled or
built. Edges A and B: one private key (generated in A, copied to B through the test's memory, never printed), the
same `wg-tun` at `10.77.0.1/24` on 51820, made by hand with `ip`/`wg`. The spoke: `salmon-tunnel` bind-mounted, the
real `salmon-tunnel run up` of a `spoke` directive (`Mesh.genHost` of the tunnel's mesh shape: the edge on
`edge.l2.test:51820` with `peer_follow_endpoint`, the spoke keepalive 25, one policy edge -> spoke tcp/8080), the
name in the container's `/etc/hosts` (pointed at A by `--add-host`, rewritten in place to B later), key under
`/etc/wireguard` for AppArmor. Skipped loudly without podman, the image or the binary.

**Run (2026-12-13, the author's workstation, podman 5.7, kernel 7.0), passing in 158 s:** pass 1 brought the spoke up
(interface, key, nft input chain, the peer on the name; `wg` resolved it to A) and a handshake with A followed; the
follow node was `Skip` (no handshake yet, so stale; the name gave A, the address in use: holds). Pass 2, fresh:
`Skip`, still A. A's interface deleted, the spoke's latest handshake reached 140 s after 139 s of waiting. Pass 3,
stale, the name still on A: `Skip`, still A. `/etc/hosts` pointed at B; pass 4: the follow node ran (`Eval`, `Done`),
the endpoint became B's address, the spoke handshook with B and B counted bytes received from it. Pass 5: `Skip`,
still B. No pass printed the spoke's private key. Container and network lists were the same before and after.
This is also the first time a tunnel `spoke` directive (`WireGuardMesh.hostOp`) was applied with a real `wg`
anywhere (F15's "not run: a host applying its document with `wg`"), though through `run up` on stdin, not a
followed pull-mode document. **Not run here:** `run serve --follow` on the host (run since in
`Test.TunnelLayer2Spec` step 14b, without `endpoint_name`, so without the follow node); the turnup's own `hostSpecOf` output
(Layer 0 only: the test builds the same mesh shape directly, because a host's own view does not need its own key, while
the turnup file asks for it before the host has made one); a real edge, DNS server or network.

**Under `run serve` (feature `4feb5931`, spec 7.10), the second case.** Its own network (created `--disable-dns`, so
the spoke's `resolv.conf` names microdns itself and no aardvark-dns forwarder caches the record's 300 s TTL) and four
containers (`salmon-hss-*`): edges A and B as above, a DNS container running microdns (`SALMON_TEST_MICRODNS`, else the
PATH; skipped loudly without it) on port 53 with a one-line zone (`A edge.l2.test. IP`, the HMAC secret a throwaway, the
web console called by nothing and published nowhere), and the spoke resolving through it (`--dns`). The record changes
by restarting microdns on a new zone (`pointRecordAt`). The spoke runs `salmon-tunnel run serve --follow /srv/hosts
--label nas --follow-base 5` (`podman exec -d`, stdin `/dev/null`) on an unsigned document holding the same `spoke`
directive; an nft counter (`inet salmon_hs_dns`, in the spoke's namespace) counts its UDP/53 packets. **Run
(2026-12-13, podman 5.7, kernel 7.0), passing:** applied in 6 s; 0 queries in 60 s fresh; stale after about 140 s;
4 queries in 125 s stale with the record on A (two looks of A+AAAA), kept on A; the record on B, moved 32 s later with
no command typed (the serve log shows the follow node's `Eval`, the `wg set ... endpoint`, `Done`), handshake with B and
bytes counted there; still on B 65 s later; `run serve` still running; no byte of the private key in the serve log.
The asserted ceiling is 12 queries in the 125 s stale window. The serve log prints the edge's public key in the
`wg set` argv (public). NextLook events are not in serve's output, so the counter is the only view of how often the
loop looks. The case takes about 6.5 minutes, beside the first case's 2.5 (they run in parallel). Run twice with the same
numbers (the second time inside the whole experimental suite: 284 passing in 573 s; `Test.TunnelLayer2Spec` skipped, no
`salmon-tunnel-kit` binary; the two ssh specs skipped, their image not built); `cabal build all` built.

## `SreBox.TunnelTurnup` and `salmon-tunnel`: the tunnel's turnup (F6)

`specs/self-hosted-tunnel.md` section 5, in `salmon-ops-recipes-experimental` (the edge uses ACME), with the
executable `salmon-tunnel` (`app/SalmonTunnel.hs`) in the same package, so it builds only through a project file that
lists that package (`cabal.perso.project` or an ad hoc one), never through `cabal.project`.

- **The file** is parsed by hand like `Cloudrun.hs`: an unknown key is refused at every level, `edge` takes exactly
  one of `ssh` and `gcp` (`gcp` is F7's, below).
  `withDefaults` writes out what depends on other fields (public address = the ssh host when it is an IPv4 literal,
  `wg-NAME`, `/var/lib/salmon-tunnel/NAME`); `loadTunnel` makes `kits_dir`, `hosts_dir`, `identity` and
  `known_hosts` absolute from the file's directory. `turnupProblems` adds the turnup's own refusals (peer names,
  a kit with a `public_key`, a host without one or with one that is not base64 of 32 bytes, ranges,
  `kits_dir == hosts_dir`) to `TunnelEdge.problems` run on the edge directive with
  one distinct stand-in key per kit.
- **A kit route's `local_port`** (feature `e97a75b0`, spec 7.8): optional, rendered only when set (`whenSet`), so a
  file without it gives the same directive and the same `join.json` bytes. `joinDocOf` keeps (tunnel port, local
  port) pairs once each in declared order; `renderJoin` writes a bare port when they are equal, else
  `{"port": P, "local_port": L}`; the join node's notes say `8080->80`. The edge directive never sees it.
  Refused: on a host's route, outside 1 to 65535, one tunnel port of a kit to two local ports. **Run:** Layer 0,
  `TunnelTurnupSpec` "a kit route's local_port" (5 cases: `rs/fixtures/join-remap.json` byte for byte, the
  dedup, parse and render of the file, the refusals, the edge directive unchanged), and Layer 2 through
  `Test.TunnelLayer2Spec`, whose blog route is now remapped.
- **Seeds**: `config --file F`, `config kit-issue --file F --peer P`, `config kit-rotate --file F --peer P`. The
  directive is one of `turnup` (the file with defaults, plus this binary's path), `kit_issue`, `kit_rotate` (plus
  the kit's public key when `config` ran and a UTC stamp), `edge` (`TunnelEdge.EdgeSpec`, what the turnup sends) and
  `spoke` (`WireGuardMesh.HostSpec`, what a host document carries), so one binary runs on all three machines.
- **The turnup's graph** (control machine): each kit's key pair -> the edge call (`Deferred`, reading the kits'
  `public.key` at `up`, then `Self.uploadAndCallSelfAsSudoWith` into `~/tmp` with the file's identity, known-hosts
  file and a `Port=` only when it is not 22) -> `tunnel-edge-public-key` (`ssh ... sudo wg show IFACE public-key`
  into `kits_dir/edge.pub`, skipped while that file holds a key) -> each kit's `join.json` and each host's
  `hosts_dir/PEER.json` -> one `Readiness` wait per route with `"probe": true` (default false: a kit just issued is
  not running yet), answering below 500.
- **Kit keys**: `kitPrivateKey` does not use `WG.privateKey` (which, until the fix described under
  "`WG.privateKey`'s file mode", created the file with the process umask): it
  creates the 0700 directory and the file with `O_CREAT|O_EXCL` and mode 0600, lets `wg genkey` (stdin
  `/dev/null`) write into it, and removes it if that fails. A file already there is kept, and refused (naming its
  mode) when group or others may read it. `kit-rotate`'s move aside renames `private.key`/`public.key` to
  `*.STAMP` only while `public.key` is still the key `config` saw, so a second `run up` moves nothing.
- **`join.json`** is rendered by hand (`renderJoin`) in the layout of `rs/fixtures/join.json`; ports are the
  peer's route ports, once each, in declared order; keepalive is the peer's override or the top-level
  `keepalive_seconds` (default 25).
- **`edge.endpoint_name`** (optional, feature `6020e5cb`): a DNS name written into every `join.json` as
  `NAME:wg_port` instead of the address (`kitEndpoint`), so a kit follows an edge that changes address (the
  kit re-resolves it, see "`rs/salmon-tunnel-kit`"). Unset, nothing renders differently (`whenSet`; the join
  node's notes and file are byte for byte as before). The edge directive keeps the address. Host spokes kept it
  too until feature `4bb5fc38` (spec 7.9): `hostSpecOf` now gives the host's view of the edge peer
  `NAME:wg_port` with `peer_follow_endpoint`, so the spoke follows the name (`WG.followEndpoint`), and
  `hostDocumentNotes` adds "the host dials the edge at NAME:PORT and looks the name up again while its session is
  stale". That changes the host documents of a file that already set `endpoint_name` (no host is known to have
  applied one); unset, the documents and notes are byte for byte as before (`TunnelTurnupSpec`, 4 cases: set and
  unset documents, the spoke graph's one follow node after the edge's peer, the notes; the old "host spoke keeps the
  address" assertion was dropped). Refused when it is not a host name (labels of `[A-Za-z0-9-]`, 1 to
  63, no hyphen at either end, 253 in all, a trailing dot allowed) or is all digits and dots. Accepted with
  `edge.gcp` too (the reserved address does not move, but the operator may move the edge). Nobody here keeps
  the name's record pointing at the edge: the operator's DNS does. **Run:** Layer 0 (`Test.TunnelTurnupSpec`,
  6 new cases): unset renders no key and the address; set, the round trip, `join.json`'s endpoint, the edge
  directive and the host's link unchanged; the join node's notes either way; accepted and refused names; with
  `edge.gcp`, the join node's `up` writes the name once the address file is there. **Not run:** a kit on a
  `join.json` this wrote, against a real edge.
- **Host spokes** are delivered for pull mode only: `hosts_dir/PEER.json` is a `Follow.Document` with one inline
  `spoke` directive (`meshSeedFor` with the real edge key, `genHost`), signed only with `hosts_signing_key` (part 4,
  below). A host peer with its own `ssh` is also reached directly since feature `f9c8d9ba` ("Host delivery over ssh"
  below).
- **`run down`** (with `edge.ssh`, F6's second slice below) runs the edge directive's `run down` on the edge; every
  local file is kept and says so (`keptNote`). With `edge.gcp` nothing reaches the edge.

**Run:** Layer 0, `Test.TunnelTurnupSpec` (24 cases; the whole experimental suite, 152 passing, ACME Layer 2 cases
skipped for want of microdns): the spec's example file, defaults, unknown keys, every refusal, path anchoring, the
three seeds through optparse, every directive's JSON round trip, the edge directive rendered from the file,
`join.json` against `rs/fixtures/join.json` byte for byte, a host's document decoding back to its `spoke`
directive, the folded graphs' order, the refusal node, no private-key byte in any `help`/`notes`, the private key's
`check` on 0644/0600 files and the rotation's move aside, both on a temporary directory. By hand: `salmon-tunnel
config ... | salmon-tunnel run tree` for the turnup and `kit-issue`, and the refusals of `kit-issue` on a host peer
and `kit-rotate` without a key. Built through a local project file (`packages: salmon-core salmon-ops
salmon-ops-recipes salmon-ops-recipes-experimental`, `constraints: kitchen-sink ==0.2.0.0`).
**Not run:** any `run up`. `wg` was not installed on the machine, so `wg genkey`/`wg pubkey` into the 0600 file
never ran; no ssh, upload or edge call; the read-back; a host following its document; a route probe; Let's
Encrypt.

**`kit-issue` under `run up` (F12).** `Test.TunnelLayer2Spec` ran `config kit-issue | run up` in a container with `wg`:
the first run left an empty `private.key` and failed at `wg pubkey` (the binary's closed descriptor 0, fixed in
`CommandLine`; `kitPrivateKey` now also refuses an empty file after `wg genkey`); then the pair and `join.json` were
written, and the kit started from them reached the edge. The turnup's own graph (ssh, read-back, probes) and
`kit-rotate` still have not run.

**Left (F6 is not finished):** a real `run up` and `run down` of the turnup and the edge. (Host delivery over ssh is
built since feature `f9c8d9ba`, "Host delivery over ssh" below.) (Signing the host documents is
built since feature `9ddf2fac`, "Signed host documents" below.)
(Uploading microdns's binary is built since feature `4c244621`, "microdns upload" below.)

**`run down` over ssh (F6's second slice, 2026-12-12).** The ssh edge call's `down` (`edgeTeardown`, replacing the
`Deferred` node's own) reads the kits' public keys, then walks `sshEdgeCall ... CLI.Down` **up**: the upload, then
`sudo ~/tmp/salmon-tunnel run down` with the same edge directive (`edgeSpecOf`, so `edge_serve: install`) on stdin. A
`Deferred` `down` would walk the upload's and the call's own `down`s, which upload nothing and call nothing. The edge
removes peers by public key, so a missing or unreadable `kits_dir/PEER/public.key` is refused naming its path, before
any ssh (where `Deferred` would have done nothing silently); a turnup that never came up therefore fails its `run
down` there. The node's notes swap "`run down` does not reach the edge" for `edgeDownNote`. What the edge keeps is
"`SreBox.TunnelEdge`" (`keptOnDown`). `edge.gcp` is unchanged: `gcpEdgeCall` strips every `down` of its sub-graph,
the hand-off included, so `run down` reaches neither GCP nor the edge (until F7's second slice, below: the instance and
rules are now deleted under their ownership marks; the edge is still not called).
**Run:** Layer 0, `Test.TunnelTurnupSpec` ("run down", 3 cases): the call's notes; the teardown's walk folded, one ssh
call with notes `sudo tmp/salmon-tunnel run down` (and `run up` for the up walk); the refusal naming the missing
key's path, on a temporary directory, reaching nothing. By hand: `salmon-tunnel config --file F | salmon-tunnel run
down` on a file with no kit key: the probes, `join.json`, `edge.pub` were `Done` (kept), the edge call `Failed` with
the refusal, the kit's keys `Blocked`; no ssh ran. **Not run:** any ssh, upload or remote `run down`; the edge's
`run down` itself.

**Keepalive on host spokes (F15).** A host peer may now set `keepalive_seconds` (the refusal is gone); `keepaliveOf`
(the peer's, else the file's, default 25) feeds both a kit's `join.json` and a host's link to the edge. `hostSpecOf`
sets it on the host's own `PeerDecl` only (`peer_keepalive`), after `meshSeedFor`, so the edge directive (`Spoke` has no
keepalive field) and the edge's own view are the same whatever the value, and the edge sets none (spec 6.1). With the
default 25 a host's document is byte for byte what it was (the test compares it with the plain mesh view). A file that
already set a top-level `keepalive_seconds` other than 25 now changes its hosts' links too (before F15 it reached only
kits); `0` sends `persistent-keepalive 0`, which turns a running keepalive off.
**Run:** Layer 0 (`Test.TunnelTurnupSpec`, 4 new cases, the whole experimental suite 156 passing with the ACME Layer 2
cases skipped, built through the same kind of local project file: the parser with top-level and per-host values, range refusal, the host's
links under file, peer and 0 values, the default against the plain mesh view and its rendered document, the edge
directive and edge view unchanged). **Not run:** a host applying its document with `wg`; a spoke behind a real NAT.

**The GCP edge (F7), first slice. Layer 0 only: no gcloud ran, no GCP API was called, no credential was read.**
`edge.gcp` (spec 4.1, 5.1) takes `project`, `zone`, `image` or `image_family` (exactly one), and optional
`machine_type` (`e2-small`), `image_project`, `address_name` (`salmon-tunnel-NAME`), `network` (`default`), `subnet`
(the network), `user` (`salmon`), `keys_dir` (`gcp`, anchored to the file's directory) and `disk_gb` (10), plus
**`ssh_source_ranges`, required and with no default**: tcp/22 is not in the spec's list, but the hand-off and the key
read-back need it, so the operator names who may reach sshd. `public_address` is refused with `gcp` (GCP picks the
address). Refusals (`gcpProblems`): zone shape, image/family, GCP names, the login (spliced unquoted into
`VmProvision.caTrustStartupScript`, so `[a-z_][a-z0-9_-]*`), CIDRs, `keys_dir` with a comma or whitespace or equal
to `kits_dir`/`hosts_dir`, `disk_gb < 10`.
- **The graph** (`gcpEdgeCall`): `VmProvision.provisionedVmReading` (new: `provisionedVmReadingHost` generalised to a
  read returning more than the host; the old function is the `id` case, same nodes, refs, help and notes) with the
  regional external address, two firewall rules, the CA start-up script file under `keys_dir` and the kits' key pairs
  as prerequisites of the instance. The hand-off reads the address (`Compute.readAddress`) **and** the kits' public
  keys, and runs `DirEdge (edgeSpecOf t{public address = read} keys)` over the CA-signed key. Then
  `tunnel-edge-address` writes the address into `kits_dir/edge.address` (check: the file against a fresh
  `readAddress`), which `join.json`, the host documents and the public key's read-back read at `up`
  (`resolvedTunnel`, `edgeSshTarget`); the ssh path reads nothing new.
- **Firewall** (`gcpFirewallsOf`): `salmon-tunnel-NAME-public` allows `udp:WG_PORT,udp:53,tcp:53,tcp:80,tcp:443`
  from `0.0.0.0/0` (the spec gives the ports, not a source range; browsers, resolvers and spokes are anywhere), and
  `salmon-tunnel-NAME-ssh` allows `tcp:22` from `ssh_source_ranges`; both target only the tag the edge's instance
  carries. microdns's web port is not opened. tcp/53 is in because spec 4.1 lists it, though microdns answers UDP
  only (4.3.1). The rules go through `Compute.firewallRule`, so a drifted rule is put back by `run up`.
- **`run down` (first slice) deleted nothing**; the second slice below replaces that. The address must outlive the
  VM, and is still kept.
- **New options render nothing by default**: with `edge.ssh` the directive, every node and every note are what they
  were (the only code shared with the ssh path that changed is `joinFile`/`hostDocumentFile` going through
  `resolvedTunnel`, which is `Right t` for ssh, and `edgeCall` taking the key pairs it used to have injected).
**Run:** Layer 0, `Test.TunnelTurnupSpec` ("gcp edge (F7)", 10 cases, and the old "gcp is refused" case rewritten; the experimental suite 180 passing, the Layer 2 tunnel case skipped for want of the binary on PATH): parse, defaults, round trip, unknown key,
anchoring, every refusal, both rules' fields and the public rule's create argv (with `--quiet`), the WireGuard port
followed, the address's create argv and region, the instance's create argv (address, tag, image, start-up script, no
scopes or service account), the folded graph's order and no conflict, the kept notes, the ssh graph having no GCP
node, `join.json` failing without `edge.address` and using it once written (temporary directory). Built through a
local project file (`packages: salmon-core salmon-ops salmon-ops-recipes salmon-ops-recipes-experimental`). By
hand: `salmon-tunnel config --file F | salmon-tunnel run tree` on a gcp file (the tree above, nothing applied). The
`salmon-ops-recipes` GCP, `VmProvision` and `Deferred` cases pass (605); `salmon-apps` (`GcpToy`, the other caller) was
not rebuilt.
**Not run:** anything against GCP: no address reserved, no rule created or compared, no instance booted, the start-up
script never ran, no ssh, no hand-off, no read-back. Whether the CA-signed login reaches the edge directive's
`sudo` on a Debian image is as unverified as for `GcpToy`'s tier 2.
**Left:** a GCP teardown (ownership markers on Compute instances, a description marker on rules, then `down`); a live
run (spec section 10); uploading microdns's binary is still the ssh path's gap too.

**The GCP edge (F7), second slice: ownership marks and a guarded teardown (projectz `63902201`). Layer 0 only: no
gcloud ran, no GCP API was called.**
- **Marks, in `Gcp.Compute`, opt-in.** `Instance.instanceOwner :: Maybe OwnerLabel` (`OwnerLabel` moved from
  `Gcp.CloudRun` to `Gcp.Core`, re-exported by `CloudRun`, nothing else changed there): `Nothing` renders nothing and
  asks nothing. With a label, `create` passes `--labels k=v`; an existing instance is read with
  `describe --format=json(labels)` (`InstancesDescribeLabels`, `interpretInstanceOwnership`), one without the label
  is a `check` `Failure` and an `up` refusal before any start, stop or resize, and `down` deletes only one carrying
  it. `FirewallRule.firewallOwner :: Maybe Text` is a **description** marker (GCP firewall rules have no labels):
  `create` passes `--description M`; `LiveFirewall` now reads `description` (missing, null and `""` are none); a rule
  whose description is not exactly `M` is `FirewallRefused` (so a `Failure` and an `up` that throws, nothing
  updated: `update` never touches the description); `down` deletes only a marked rule
  (`interpretFirewallOwnership`). The guard is `Compute.ownedDown`: ours is deleted, absent is nothing, **a foreign
  one is left and the `down` succeeds** (as `CloudRun.croOwner` does), a describe that could not tell throws. Both
  nodes' notes say so when a mark is declared. `instanceRef`/`firewallRuleRef` are the nodes' refs, unchanged.
  Marking an existing unmarked resource is not done (unlike `LoadBalancing`'s leftovers node): a resource made
  without the mark is never adopted, it takes a hand `gcloud ... update`.
- **The tunnel.** The edge's instance carries `salmon-tunnel=NAME` (`gcpOwnerLabel`), both rules the description
  `salmon:tunnel:NAME` (`gcpOwnerMarker`, the shape of `salmon:lb:NAME`). `gcpEdgeCall` still strips every `down` of
  its sub-graph **except** the three refs of `gcpOwnedRefs`, which keep their guarded `down`: `run down` deletes the
  instance, then the rules (they are its prerequisites), each only if marked. Kept: the static address (spec 5.2 and 8: the
  glue record points at it), the CA's key, its project metadata (project-wide), the client key, the start-up script,
  the kits' keys and every local file. The edge directive's own `run down` is not called: the VM goes with its state.
  A new refusal: `salmon-tunnel-NAME-public` must be a GCP name (so NAME is a label value).
- **Renders differently** (only `edge.gcp`, never run against GCP): the instance's create argv gains
  `--labels salmon-tunnel=NAME` and its notes one line; each rule's create argv gains `--description
  salmon:tunnel:NAME` and its notes one line; the provision root's notes changed. `edge.ssh` and every other caller of
  `Compute` (`GcpToy`, the specs) pass `Nothing` and render as before (`Test/GcpSpec.hs` "the node renders what it
  rendered before" and the argv pins did not move).
**Run:** Layer 0. `Test/GcpSpec.hs` "Compute.instanceOwner" (2 cases: argv with and without, the labels describe,
notes and ref; ownership from JSON written in the API's shape) and one firewall drift case (create/update argv,
refusal, ownership, notes, ref); `Test/GcpQuietSpec.hs` covers the new command's `--quiet`; `Test.TunnelTurnupSpec`
(argv pins updated, the owned refs and their notes in the folded graph, the marks and the name refusal, the guard
over recorded-shape describe output with a counter for the delete). **Not run:** any gcloud call; whether
`--format=json(labels)` prints `{}` for an unlabelled instance (assumed; `{}` and a missing key both read as
foreign); a real `run down` of the edge. **Left:** a live run (spec section 10); the microdns upload (not natural
here: it is the ssh path's gap too, a separate upload node); adopting resources made before the marks.

**microdns upload (feature `4c244621`, 2026-12-12).** `edge.microdns_upload` (optional, a path on the control
machine, anchored to the file's directory like `identity`) and `edge.microdns_bin` are exclusive (the parser refuses
both, and an empty upload); with an upload the turnup directive does not write `microdns_bin` out. Unset, nothing
renders differently (the directive, the edge directive and every node are as before; the edge's `ToJSON` drops a
`Nothing` `edge_microdns_upload` like `edge_wg_apparmor`).
- **Turnup**: `microdnsUpload` is `Rsync.sendFileWith` with the edge's ssh options to `tmp/microdns`
  (`microdnsRemotePath`, beside this binary's own upload), injected under the ssh call in `sshEdgeCall ... CLI.Up`
  only (the `run down` walk uploads no microdns). With `edge.gcp` it is a `vmp_beforeCall` node of the hand-off (after
  the ssh probe, with the CA-signed key). `edgeSpecOf` sends `edge_microdns_upload = "tmp/microdns"` and
  `edge_microdns_bin = Edge.microdnsInstallPath` (`STATE_DIR/bin/microdns`).
- **Edge**: `EdgeSpec.edge_microdns_upload`. With it, `problems` requires `edge_microdns_bin` to be exactly
  `microdnsInstallPath` (so the `down` that removes it removes a file of the edge's own, never an operator's
  `/usr/local/bin/microdns`). `microdnsBinaryInstall` (`tunnel-edge-microdns-binary`, under microdns's
  prerequisites, so before the four copies into `/opt/rundir/microdns`) copies the upload (a relative path is from
  the run's working directory: the ssh login's home) to a sibling, chmod 0755, rename; `check` compares bytes (strict
  reads at first: a half-consumed lazy read kept the upload's handle open and locked it, seen in the Layer 0 case;
  `sameFileBytes`, chunked, since feature `f9c8d9ba`); `down`
  removes the copy and leaves the upload. `serveDirectiveJson` drops the upload, so the tending loop names only the
  installed copy and declares no install node. microdns's restart guard also watches `edge_microdns_bin` when it is
  the install path (in both directives): a new upload restarts microdns once; the `/opt/rundir` copy (an
  `Immaterial` `file-copy`, rewritten every pass) is not watched, or every pass would restart it.
**Run (2026-12-12, the author's workstation, podman 5.7):** Layer 0, `Test.TunnelEdgeSpec` "an uploaded microdns" (7
cases: install path, round trip, refusals, the unit's directive, the graph's order and the guard's notes, the
tending graph, nothing new without an upload; the install node's check/up/down on a temporary directory) and
`Test.TunnelTurnupSpec` "edge.microdns_upload" (6 cases: unset unchanged, the edge directive, round trip and
refusals, `loadTunnel` anchoring, the up walk's rsync node before the call and none in the down walk, the rsync argv
with `--rsh`). Layer 2, `Test.TunnelLayer2Spec` with the file setting `microdns_upload` and microdns bind-mounted at
`/root/tmp/microdns` (every `run` on the edge now in `/root`, as the ssh home would be): installed 0755, the same
bytes, the unit's `/opt/rundir` copy the same, nothing at `/usr/local/bin/microdns`; after the reboot the serve
unit's `edge.json` names the installed copy and no upload and microdns served the zone again; `run down` removed the
copy (and `bin/`) and left the upload; the `run up` after it installed it again. The whole experimental suite: 237
passing in 428 s (microdns `97d6c41` built into a temporary directory; the kit from `cargo build --release`, in the
stand-in image). **Not run:** the rsync upload itself (no ssh to any host), the gcp `vmp_beforeCall` node (inside the
hand-off's deferred graph, not reachable without gcloud; by reading only), a new upload restarting a running microdns.

**Signed host documents (feature `9ddf2fac`, part 4 of the turnup follow-ups, 2026-12-12).** A top-level
`hosts_signing_key` (optional; a JWK private key on the control machine, as `salmon-fleet keygen --out F` writes,
anchored to the file's directory like `identity`) makes every `hosts_dir/PEER.json` a signed envelope of
`Follow.Signature` (`signDocumentFor` with the label `PEER`, so the `label` member is inside what is signed): no new
scheme, the host verifies with the `serve` it already runs, `salmon-tunnel run serve --follow HOSTS_REGISTRY --label
PEER --follow-key PEER=KEY.pub` (a key bound to that label: a document planted at another host's address is refused
there). Unset, nothing renders differently: the directive has no key (`whenSet`), the node's help, ref and notes are
as before (pinned), and the document is the same bytes.
- **The label is the peer's name** (`hostDocumentLabel`), because the directory registry reads `DIR/LABEL.json`,
  which is where `hosts_dir/PEER.json` already is. A peer name is always a valid label (`[a-z0-9-]`); the refusal
  for one that is not is there for the day that changes.
- **The key** is read at `up` and `check` only (`readHostsSigningKey`): missing, readable by group or others
  (`looseMode`, as a kit's key), or not a JWK with private material, each refused naming the path, never the bytes
  (`readPrivateKeyFile`'s parse error is not passed on: aeson may quote what it could not parse). The notes name the
  key's path and the host's command line, nothing else (a public-key thumbprint would be allowed but needs the key
  read at graph build, so it is not there). Refused at `config`: an empty path, and a key under `hosts_dir`
  (lexically, after anchoring): that directory is what gets published to a registry.
- **The check compares what the host would apply**, not the envelope's bytes: the file must verify under the key's
  public half for the label (`verifyHostDocument`, which is `verifyEnvelopeFor` with `trustsOnly PEER`) and its inner
  document must be the one just rendered. Ed25519 signatures come out the same twice, but RSA-PSS or ECDSA keys
  (which `salmon-fleet` also signs with) would not, and a byte comparison would rewrite the file every pass. A new
  key, an unsigned file and a changed document are each `differs`; `up` signs and writes.
- **`up` writes beside and renames** (`PEER.json.tmp`, then `rename`), signed or not, so a host following the
  directory never reads half a document (it would refuse it, unsigned or not; nothing renders differently).
**Run (2026-12-12, the author's workstation):** Layer 0, `Test.TunnelTurnupSpec` "signed host documents (part 4)"
(8 cases): unset renders no key and the old notes and help; set, parse, round trip, `loadTunnel` anchoring, the
notes; refusals (empty, under `hosts_dir`, through `..`); sign then verify for `nas` back to the `spoke` directive
with the label inside, refused at another label, under another key, unsigned, tampered; the node on a temporary
directory (`withSystemTempDirectory`, a key from `Signature.generateKeyPair`/`writeKeyPair`): absent, `up`, `Success`,
no `.tmp` left, then `Follow.directoryRegistry` fetching label `nas` and `Signature.signedVerifier` with `trustsOnly
nas` handing back the document whose seed is the `spoke` directive, and the same bytes planted at `web.json` refused
for `web`; an unsigned file, a rotated key, each `differs` until `up`; a 0640 key, a truncated JWK, a JSON with only
`d`, a missing key, each refused at `check` and thrown by `up` with no byte of the private half in any reason, help or
note; the turnup's folded graph with a key has the same refs as without. The whole experimental suite: 256 passing
(the ACME and tunnel Layer 2 cases skipped: no microdns on PATH), built through a local `cabal.perso.project`. By
hand: `salmon-tunnel config --file F` with `hosts_signing_key` (anchored in the directive), `run tree` (the host
document's node in its place), and a file with the key under `hosts_dir` refused at `config`. **Not run then:** a host's `run serve --follow
... --follow-key` applying a signed document end to end; **run since** (feature `1a9eb5d5`, 2026-12-13) in
`Test.TunnelLayer2Spec` step 14b (see there): the node wrote and signed the document, a host's `run serve --follow
DIR --label nas --follow-key nas=PUB` applied it with kernel WireGuard and served a page through the edge, and refused
a document for `nas` signed by another key. **Still not run:** a registry other than a directory; any live `run
up`. (RSA and EC signing keys ran at Layer 0 since feature `f10537ae`, part 8, below.) (Delivery over ssh, which needs no signature, is built since feature `f9c8d9ba`,
below.)

**Host delivery over ssh (feature `f9c8d9ba`, part 5 of the turnup follow-ups, 2026-12-13).** A host peer may carry
`ssh` (`host`, `port`, `user`, `identity`, `known_hosts`, the edge's `SshDecl`; paths anchored to the file's directory
by `loadTunnel`). Unset, nothing renders differently (`whenSet`; no node is added). Refused: `ssh` on a kit, and on a
host the edge's own refusals (`sshProblems`, shared: an empty host or user, a port outside 1 to 65535, a comma or
whitespace in a path, which rsync's `--rsh` would split; the edge's messages are the same words as before).
- **The turnup** adds, per such host, `hostCall` (`deferred` `salmon-tunnel host NAME PEER`) after the edge call and
  the key read-back, before the probes: at `up` it builds the host's `spoke` directive (`readHostSpec`, the code the
  host document already used, from `kits_dir/edge.pub` and the kits' public keys; a missing one fails naming it,
  before any ssh), then walks `uploadAndCallSelf`: `mkdir -p tmp` over ssh (`remoteTmp`), this binary into `~/tmp`
  over rsync, `sudo tmp/salmon-tunnel run up` with the directive on stdin, all under the peer's identity, known-hosts
  file and port. The host document is still written (a host may follow it too). Nothing secret goes over the wire:
  the host makes its own private key, as every mesh host does.
- **`config host-push --file F --peer P`** (`DirHostPush`, `hostPushOp`): that host's call alone, without the edge,
  from the keys a turnup left on the control machine. `config` refuses a kit, a host without `ssh`, an unknown peer.
- **`run down`**: `hostTeardown` walks the same upload and `sudo tmp/salmon-tunnel run down` (as `edgeTeardown`
  does), before the edge's teardown. With nothing to build the directive from it is a no-op that says so
  (`NothingToTearDown`), not a failure, which would block the edge's own teardown.
- **Found by the Layer 2 run and fixed:** (1) rsync does not make the directory it copies into, and a fresh login has
  no `~/tmp`: the upload exited 3. `uploadAndCallSelf` (now also the edge's, with the microdns upload standing on the
  same `remoteTmp`) makes it first; inside the opaque deferred walk, so the turnup's outer graph is unchanged, but the
  edge's up walk has one more node (`Self.uploadAndCallSelfAsSudoWith`, used by other recipes, was unchanged and had
  the same gap; fixed there since feature `9314ab24`, and `uploadAndCallSelf`/`remoteTmp` here are now that helper
  and `Self.remoteDirectory`, the same nodes, see "The self upload's directory"). (2) **The spoke directive's `run down` ran `apt-get remove -q` for `wireguard`, `iproute2` and
  `nftables`** (the mesh host's `deb` nodes have a `down`; it failed only because apt asked for confirmation) and tried
  to remove the directory holding the key the host keeps. `spokeOp` (what `DirSpoke` now builds) applies
  `Edge.packagesKept` and keeps the key's directory: only `down`s change, help, notes and refs are the mesh's
  (compared in Layer 0), so a host already following its document re-applies nothing. A pull-mode host dropping its
  document under `serve` would have done the same before. `specs/wireguard-mesh.md` section 2 ("only the peers have a
  `down`") is wrong about the packages and the key's directory for `WireGuardMesh.hostOp` itself, which is unchanged
  for its other callers.
**Run (2026-12-13, the author's workstation, podman 5.7):** Layer 0, `Test.TunnelTurnupSpec` "host delivery over ssh
(part 5)" (10 cases: unset unchanged; parse, round trip, anchoring; refusals, the edge's messages unchanged; the
turnup's order and the call's notes; the walk's mkdir, upload and `sudo ... run up|down`, the host's ssh argv with
`Port=2222`; `host-push`'s seed, round trip, graph and its refusals in the graph and at `config`; `up` failing on a
missing `edge.pub` or kit key before any ssh, `down` a no-op then; `spokeOp` against the mesh host and its kept key
directory on a temporary directory; `readHostSpec` = `hostSpecOf`), the microdns case updated (one `mkdir` the upload
stands on) and the "calls" filters narrowed to `sudo` calls. Layer 2, `Test.TunnelSshDeliverySpec`: a throwaway sshd
in a container of `localhost/salmon-tunnel-l2-ssh:1` (`test/tunnel-l2/Containerfile.ssh`, the Layer 2 image plus
`openssh-server`, `sudo`, `rsync` and a login `salmon` with passwordless sudo), its host key and the client key
generated per run in a temporary directory, the host key pinned in a known-hosts file, and the control machine a
second container of the same image on the same podman network (so no ssh ran from the workstation and nothing read
its `~/.ssh`; no host port). `salmon-tunnel config host-push ... | salmon-tunnel run up` made `~/tmp`, uploaded the
binary, applied the spoke under sudo with kernel WireGuard (the edge's key as the one peer, at `192.0.2.1:51820`,
`10.77.0.10/24`, the host's own 0600 key); a second `run up` changed nothing; with a known-hosts file pinning another
key ssh refused ("REMOTE HOST IDENTIFICATION HAS CHANGED") and nothing was uploaded; `run down` removed the peer and
kept the interface, the key and the three packages; a last `run up` put the peer back; no output held the host's or
the client's private key. The edge was not there (only its public key), so no handshake: that is step 14b's. The
whole experimental suite: 275 passing in 162 s (the ACME and `Test.TunnelLayer2Spec` Layer 2 cases skipped: no microdns
on PATH; `Test.TunnelHostSpokeSpec` ran for real), built through a local `cabal.perso.project`; the image was removed
afterwards.
**Not run:** the turnup's own `run up` with an edge (its edge call, read-back and host call in one pass); the edge's
ssh call and its microdns rsync upload against a real sshd (they share `uploadAndCallSelf`/`remoteTmp` with what ran,
not the nodes themselves); a host on a non-22 port over ssh (only the argv); a live `run down` of the turnup.

**The turnup's own pass over ssh, live against containers (feature `2b268f83`, part 6 of the turnup follow-ups,
2026-12-13).** Test-only: no recipe code changed (so nothing here touches `Self.hs` or the upload code PR #308
changes). `Test.TunnelTurnupSshSpec` (Layer 2) runs `salmon-tunnel config --file F` then `run up|down` on its output in
a control container, with every machine a rootless podman container of `localhost/salmon-tunnel-l2-ssh:1` on a network
of the test's own: the **edge** booted with systemd (`/sbin/init`, sshd from the image's `ssh.socket`, port 22, reached
at its address, so the public address defaults to it), the **host** `nas` running `sshd -D -e -p 2222` only (pinned as
`[nas]:2222` in the known-hosts file), and pebble with the directory shim from `Test.TunnelLayer2Spec.startAcme`
(extracted from that spec's `setUp`, unchanged in behaviour). The client and both host keys are generated per run in a
throwaway container; the host makes its own WireGuard key before the run and only its public half goes in the file;
nothing of salmon's is in the edge before the turnup uploads it; no host port, no ssh from the workstation, no
`~/.ssh` read.
- **One `run up`** made `~/tmp` over ssh, uploaded `salmon-tunnel` and microdns (`edge.microdns_upload`, a path in
  the control container) over rsync as the login, ran the edge directive under sudo (kernel WireGuard, microdns
  installed from the upload under the state directory, the wildcard from pebble, nginx), read the edge's key back
  over ssh into `kits/edge.pub`, then delivered the host's spoke over ssh **on port 2222**: the host and the edge each
  have the other as their one peer, the host dials `EDGE:51820`, and they **completed a WireGuard handshake**;
  microdns answered `nas.DOMAIN` with the edge's address. About 6 s for the pass.
- **A second `run up`** succeeded and left microdns's `MainPID` as it was.
- **A new microdns upload** (the same binary with one byte appended, from another path; the edge directive is the
  same, `tmp/microdns`): installed, the `/opt/rundir` copy the unit runs is the new bytes, and **microdns was
  restarted** (a new `MainPID`) and answered again; the next pass left it running (restarted once).
- **`run down`** of the turnup: the host's teardown first (no peer left; its key and the three packages kept), then
  the edge's teardown over ssh (`edgeTeardown`'s up walk: upload, `sudo ... run down`): the interface and the nft
  table gone, microdns and the serve unit no longer active, the installed microdns removed and the upload left; the
  edge's WireGuard key and ACME account (`acme/account/account.jwk`) byte for byte; `kits/edge.pub` kept.
- No run's output held the edge's, the host's or the client's private key.
**Run (2026-12-13, the author's workstation, podman 5.7):** the case alone, passing in 27 s (setup included), and the
whole experimental suite: 283 passing in 894 s with no Layer 2 case skipped (`Test.TunnelLayer2Spec` with the kit in
its stand-in image, 661 s, after the `startAcme` extraction), through a local `cabal.perso.project`; microdns `97d6c41`
built into a temporary directory, the kit from `cargo build --release`; the ssh image was built for the run and
removed afterwards.
**Still not run then:** the GCP edge live; a kit peer; `hosts_signing_key`; a `run up` after the `run down`; the
edge refusing a wrong pinned host key. All but the GCP edge ran since (part 7, below).

**Part 7 of the turnup follow-ups (feature `c6d2b8b8`, 2026-12-13): a kit peer, signed documents, a refused edge
host key, and up after down, in the same ssh pass.** Test-only again: no recipe code changed, no option added, so
nothing renders differently (no hash to pin). `Test.TunnelTurnupSshSpec`'s file now has a kit peer `blog`
(`10.77.0.20`, route `blog` on tunnel port 8080 with `local_port` 80) and `hosts_signing_key` (`signing.jwk`, an
Ed25519 JWK made by the test process with `Signature.writeKeyPair`, 0600, outside `hosts_dir`) in every pass, and two
more containers: `nginx:alpine` as the kit's service (`--sysctl net.ipv4.conf.all.route_localnet=1`, a page of its own)
and the **salmon-binary kit** (`SreBox.TunnelKitJoin`, the ssh image on `--network container:` the service,
`NET_ADMIN`) fed with what the turnup issued on the control machine: `kits/blog/join.json` and `private.key`, copied to
`/etc/wireguard/tunnel.key` (AppArmor, see that section). The Rust kit was not used: same contract, and its half runs
in `Test.TunnelLayer2Spec`.
- **0. A wrong pinned edge key** (a known-hosts file pinning the host's key at the edge's address): `run up` failed
  with ssh's refusal in the report; the edge had no `~/tmp` (nothing uploaded), no `kits/edge.pub`, no
  `hosts/nas.json`, the host no interface. The kit's key pair **was** issued (it is the edge call's predecessor) and
  `join.json` was not (it needs the edge's key); every later pass used that same key.
- **1. up**: as part 6, plus: the edge's peers are the host and the kit (the kit's allowed-ips its `/32`), the host's
  one peer is still the edge (the kit is not a peer of the host); microdns answers `blog` too; `join.json` names
  `EDGE:51820` and the key read back; `hosts/nas.json` verifies under `signing.jwk.pub` for `nas`
  (`verifyHostDocument`, the spoke with the edge's key inside) and is refused for `web`. The kit's `config kit-join
  | run up` with those files: a handshake, then the edge's own nginx served the service's page for
  `https://blog.DOMAIN/` (`curl -k --resolve` on the edge; the issuer is checked on the certificate).
- **2. again**: the signed document's bytes, inode and mtime unchanged (the Ed25519 signature is stable and the check
  compares what the host would apply).
- **4. down** (the edge's teardown reading the kit's key): as part 6, plus the kit's `private.key` and `join.json`
  kept byte for byte, and the service's page no longer served through the edge.
- **5. up after down**, same file: succeeded; the edge came back on the key it kept, so `kits/edge.pub`, `join.json`
  and the kit needed nothing; both spokes its peers again, the host handshook (its peer re-added by the turnup), the
  **kit, untouched, handshook again** about 3 s later: its session was with the deleted interface, and WireGuard's own
  timers re-initiate when data goes unanswered (the test sends that data, a TCP attempt from the kit to `10.77.0.1`,
  every half second; a kit with no traffic of its own would wait for its keepalive and rekey timers, not measured);
  microdns active and answering both names, a wildcard from pebble on the same ACME account, the page served again;
  the document still verifies.
- **6. down again**: the edge's interface gone, the host without a peer.
- No output (the eight turnup runs, the refusal included, and the kit's) held the edge's, host's, kit's or client's
  private key or the signing key's `d`, nor did `hosts/nas.json` or `join.json`.
**Run (2026-12-13, the author's workstation, podman 5.7, kernel 7.0):** the case alone, passing in 33 s (42 s with
setup); microdns `97d6c41` built into a scratch directory, the ssh image built for the run and removed afterwards.
The whole experimental suite: 303 passing in 644 s, the only Layer 2 case skipped `Test.TunnelLayer2Spec` (no
`salmon-tunnel-kit` binary: the Rust kit was not built), through a local `cabal.perso.project`; `cabal build all` built.
**Still not run:** the GCP edge live (its hand-off and `vmp_beforeCall` upload); the Rust kit in this pass; a kit
with no traffic of its own after an edge re-up (how long its timers take); a host following its signed document
under `run serve` in this pass (step 14b of `Test.TunnelLayer2Spec` did, without ssh); RSA or EC signing keys; any
real machine.

**Part 8 of the turnup follow-ups (feature `f10537ae`, 2026-12-13): ECDSA and RSA `hosts_signing_key`.** No option
added and nothing renders differently: the directive names only the key's path, so the node's help, ref and notes
are the same whatever the key's kind (pinned: no `alg` in the directive, the one ref). What changed:
- **`readHostsSigningKey` refuses a key that cannot sign what a host verifies** (`Signature.signingAlgorithm`, see
  "Key kinds" under pull mode's signatures): a symmetric `oct` JWK (before, `up` signed with HS512, the check's
  verification refused that, so every pass rewrote the document, and the host would refuse it too), an RSA key
  under 2048 bits, an X25519 key. Refused at `check` (a `Failure` naming the path, why, and `salmon-fleet keygen
  --alg ...`) and thrown by `up`, nothing written, no key byte in any reason. Ed25519, P-256/P-384/P-521 and RSA
  2048 and up are used as they are.
- **`salmon-fleet keygen --alg`** makes the ECDSA and RSA pairs (the turnup's reason points at it).
- The check already compared what the host would apply (part 4), which is what makes a non-deterministic signature
  work: shown now with keys that have one.
**Run (2026-12-13, the author's workstation):** Layer 0, `Test.TunnelTurnupSpec` "RSA and EC host-document signing
keys (part 8)" (4 cases): for P-256, P-384, P-521, RSA 2048 and RSA 4096 on a temporary directory, absent, `up`,
`Success`, a fresh signature of the same document differs from the file yet the check still says `Success` and the
file's bytes are unchanged, the public file read back and `Follow.directoryRegistry` plus `Signature.signedVerifier`
(`trustsOnly nas`) handing back the `spoke` directive, refused at label `web`; a rotation Ed25519 -> P-256 -> RSA 2048,
each `differs` until `up`; a hand-written `oct` key and a 1024-bit RSA JWK refused at `check` and `up` with nothing
written and no key byte; the directive and ref unchanged by the kind. The whole experimental suite: 316 passing in
800 s through a local `cabal.perso.project` (the ACME/microdns, ssh and kit Layer 2 cases skipped: no microdns, no ssh
image, no kit binary; the host-spoke and host-follow Layer 2 cases ran); `salmon-ops-recipes`' `Follow` tests 100
passing; `salmon-apps` 188 passing; `cabal build all` built. **Not run:** the ssh pass
(`Test.TunnelTurnupSshSpec`) or any Layer 2 test with an ECDSA or RSA key (they still sign with Ed25519; the ssh
pass does since part 9, below); a host's
`run serve --follow-key` process verifying one (the loop ran in process, "Key kinds"); the other three items of the
part (the Rust kit in the ssh pass, an idle kit's recovery time after an edge re-up, a host under `run serve` in that
pass).

**Part 9 of the turnup follow-ups (feature `2b8c7dfa`, 2026-12-13): ECDSA and RSA signing keys in the ssh pass,
and how long an idle kit takes to come back after an edge re-up.** Test-only: no recipe code changed, no option
added, no default changed, so no directive, `join.json`, unit or host document renders differently (nothing to pin
beyond what part 8 pinned: the directive names only the key's path). `Test.TunnelTurnupSshSpec` changed:
- **The signing keys.** The test process makes a P-256 key (`signing.jwk`, `Signature.generateKeyPairOf KeyP256`)
  and an RSA 2048 key (`signing-rsa.jwk`). Steps 0 to 2 sign with the P-256 key: `hosts/nas.json`'s one signature
  is `ES256`, verifies for `nas` and not for `web`, and the second pass leaves its bytes, inode and mtime as they
  were although ECDSA signs with a fresh nonce (the check compares what the host would apply, part 4). From step 3
  on the file (`tunnel-2.json`) names the RSA key, a **rotation**: the pass re-signed the document `PS512`, which
  verifies under the RSA key's public half for `nas`, not for `web`, and no longer under the P-256 key; one more
  pass with the same key left the document byte for byte with the same inode and mtime (PSS's salt is random too).
  Step 5's document still verifies under the RSA key. No output and no published file holds either key's `d`.
- **The idle kit (step 5).** The test no longer sends anything from the kit after the edge's re-up: nothing leaves
  it but its own keepalive (`join.json`'s `keepalive_seconds`, the default 25). It waits up to 240 s for the
  edge to see a handshake from the kit and prints the time, with the kit's session age (its own `wg show
  latest-handshakes`) when the re-up started. **Measured:** the session 15 s old at the re-up's start, the kit
  back 122 s after it (116 s after the pass returned), i.e. at a session age of about 137 s. That is what the
  kernel's timers predict: the new interface drops the kit's keepalives (they are on the old session), keepalives
  do not arm WireGuard's "data sent, no answer" handshake timer, but every packet sent on a session the kit
  initiated more than `REKEY_AFTER_TIME` (120 s) ago starts a new handshake; so an idle kit comes back at a
  session age between 120 s and 120 s plus one keepalive interval, i.e. **up to about 145 s after its last
  handshake**, whatever the re-up took. Until then the edge cannot reach the kit (it has no endpoint for it), so
  its routes fail. A kit that sends data of its own comes back within seconds (part 7's run: about 3 s), and the
  host comes back at once (the turnup re-adds its peer, and `wg set` sends at once).
- **Decision: no new keepalive default.** Kits already have one: `keepalive_seconds` defaults to 25 in the turnup
  file and is always written to `join.json` (spec 6.1, F15), and the measurement shows that it is what brings an
  idle kit back at all (with `0`, an idle kit sends nothing and would not come back until it does; not run). A
  shorter keepalive only narrows the up-to-25 s tail on top of the 120 s rekey age, which it cannot shorten, and
  costs a packet per interval per kit; the per-peer `keepalive_seconds` override is already the opt-in for a
  kit that wants it. What would shorten the window is on the edge's side (an edge `run down` deletes the
  interface and so every session; an edge re-applied without a down should keep them, not measured), not the kit's: an owner question,
  not a change made here.
**Run (2026-12-13, the author's workstation, podman 5.7, kernel 7.0):** the case alone, passing in 149 s (158 s with
setup; the idle wait is most of it); microdns `97d6c41` built in a scratch directory of the worktree, the ssh image
built for the run (`localhost/salmon-tunnel-l2-ssh:1`, from the existing edge image) and removed afterwards.
The whole experimental suite: 324 passing in 1363 s, the only Layer 2 case skipped `Test.TunnelLayer2Spec` (no
`salmon-tunnel-kit` binary: the Rust kit was not built), through a local `cabal.perso.project`; `cabal build all` built; in it the ssh pass
measured the same thing again (session 15 s old at the re-up's start, the kit back 122 s after it).
**Still not run:** the Rust kit in this pass; a host following its signed document under `run serve` in this pass;
an idle kit with `keepalive_seconds: 0`, or with a session older than 120 s at the re-up (both ran since, part 10,
below); the GCP edge live; any real machine.

**Part 10 of the turnup follow-ups (feature `6a8949e6`, 2026-12-13): the idle kit's edge cases, `keepalive_seconds: 0`
and a session older than 120 s at the re-up.** Test-only: no recipe code changed, no option added, no default
changed, so no directive, `join.json`, unit or host document renders differently (a kit's `keepalive_seconds: 0` in
`join.json`, and the edge directive being the same whatever the keepalive, were already pinned at Layer 0 in
`Test.TunnelTurnupSpec`; `0` kept as 0 in the kit's mesh link in `Test.TunnelKitJoinSpec`). `Test.TunnelTurnupSshSpec`
changed:
- **A second kit peer, `quiet`** (`10.77.0.21`, `keepalive_seconds: 0`, route `quiet` on tunnel port 8081 to local
  80, nothing listening): the same salmon-binary kit in a container of its own on the test network (no service
  behind it, `route_localnet` set at creation as for the blog kit's service), fed with what the turnup issued. Its
  key pair is issued at step 0 like the other kit's; the edge has three peers from step 1; its `join.json` says
  `"keepalive_seconds": 0` and the kit's `wg show persistent-keepalive` says `off`; it handshakes once the test sends
  one TCP attempt from it into the tunnel (`curl -m 2 http://10.77.0.1:9/`, nothing need answer).
- **Step 5 (up after down)**, after the keepalive kit is back: the quiet kit had **not** come back on its own,
  122 s after the re-up's start (nothing is sent from it, so nothing brings it back, whatever its session's age);
  then one TCP attempt from it, its session 139 s old, and the edge saw its handshake **2 s later** (a packet on a
  session older than `REKEY_AFTER_TIME` starts a handshake at once, as predicted). So a kit with keepalive 0 is
  unreachable after an edge re-up until something leaves it, and then back within seconds.
- **Steps 7 and 8 (new): up with the idle kit's session older than 120 s.** After step 6's down the test waits
  until the blog kit's session (its own `latest-handshakes`) is 125 s old, the edge still down, then `run up`
  (9 s): the kit handshook **17 s after the up's end** (26 s after its start), against 115 s in step 5 with an
  18 s old session. Its keepalives on the old session go nowhere while the edge is down, and the first one sent
  after the session turned 120 s starts a handshake (retried every 5 s), so a kit whose session is already past
  120 s at the re-up is back within about one keepalive interval of it, not two minutes later; this run's first
  keepalive past 120 s fell after the up. The quiet kit had still not come back then; `blog` was served; step 8's
  `run down` removed the edge's interface.
- The quiet kit's key is checked like the others: in no output (the turnup runs, both kits' `run up`) and in no
  published file (its `join.json` included).
- Nothing about the keepalive default changes: part 9's decision stands (the window an idle kit is unreachable is
  set by the session's age against 120 s, plus up to one keepalive; with `0` it lasts until the kit sends).
**Run (2026-12-13, the author's workstation, podman 5.7, kernel 7.0):** the case alone, passing in 304 s (316 s
with setup; the two idle waits are most of it); microdns `97d6c41` built under the worktree, the ssh image built
for the run (`localhost/salmon-tunnel-l2-ssh:1`, from the existing edge image) and removed afterwards. The whole
experimental suite: 331 passing in 1633 s, the only Layer 2 case skipped `Test.TunnelLayer2Spec` (no `salmon-tunnel-kit` binary: the Rust kit was not built), and in it the ssh pass measured the same again (step 5: the keepalive kit back 123 s after the re-up's start with a 17 s old session, the quiet kit absent then and back 2 s after one TCP attempt; step 7: back 18 s after the up's end with a 125 s old session), through a local `cabal.perso.project`; `cabal build all` built.
**Still not run:** the Rust kit in this pass (**run since**, part 11, below); a host following its signed document under `run serve` in this pass;
the edge re-applied without a `run down` (whether the sessions survive); the GCP edge live; any real machine.

**Part 11 of the turnup follow-ups (feature `c855f17f`, 2026-12-13): the Rust kit in the ssh pass, and a defect it
found.** No Haskell source changed, no option added, no default changed: no directive, `join.json`, unit or host
document renders differently (the file gains a peer, which is the test's own). One fix in `rs/salmon-tunnel-kit`
(below, and in "`rs/salmon-tunnel-kit`"). `Test.TunnelTurnupSshSpec` changed:
- **A third kit peer, `rusty`** (`10.77.0.22`, route `rusty` on tunnel port 8082 to local 80, the default
  keepalive 25): the **Rust kit**, host-built (`cargo build --release -p salmon-tunnel-kit`), in the ssh image as
  the sidecar of a second `nginx:alpine` serving a page of its own (`--network container:`, `--cap-drop all`,
  `--read-only`, the turnup's `join.json` and `private.key` bound read-only: "`Test.TunnelLayer2Spec`"'s shape). Its
  binary is `SALMON_TEST_TUNNEL_KIT`, else `salmon-tunnel-kit` on the PATH, and is **optional**: without it the
  Rust kit's steps are skipped, said loudly, and the rest of the pass runs as before (the edge then has a fourth
  peer that never handshakes). Its key pair is issued at step 0 with the others; the edge has four peers from step 1;
  microdns answers `rusty`; its `join.json` names the edge's address and keepalive 25; its start line names the
  issued public key; it handshook and the edge's nginx served its service's page for `https://rusty.DOMAIN/`; not
  served after step 4's down.
- **The idle Rust kit after an edge re-up (step 5), measured:** back **185 s after the re-up's start**, its last
  handshake 16 s before it, i.e. at a session age of about 201 s, against 120 s for the kernel kit in the same pass.
  boringtun (0.7) does not rekey at 120 s on a keepalive (its `REKEY_AFTER_TIME` rekey needs *data* sent, and a
  keepalive is not data); it drops the session `REJECT_AFTER_TIME` (180 s) after it was made, and the next
  keepalive, finding no session, starts a handshake. So an idle Rust kit is unreachable after an edge re-up for up
  to about **180 s plus one keepalive** after its last handshake (the kernel kit: 120 s plus one). Not changed:
  the owner accepted the ~2 min idle-kit outage after an edge down/up, and this is the same window, a minute longer.
  Step 7 (the edge down again, then up when the kernel kit's session was 125 s old): the Rust kit, its last
  handshake 60 s before the up, came back 52 s after the up's end (its session reaching 180 s).
- **Step 9 (new, the Rust kit only): a long outage.** After step 8's down the test waits until the Rust kit's last
  handshake is 290 s old (its session gone at 180 s, then boringtun's 90 s of handshake retries,
  `REKEY_ATTEMPT_TIME`), then `run up`. **Found by this run:** the kernel kit came back within a keepalive, the
  Rust kit **never** did (`did not happen within 90s`; the container still running, not restarted). Once its retries
  have given up, boringtun marks the handshake expired, and `update_timers` then returns `ConnectionExpired` on every
  tick and sends nothing, keepalives included, until something asks it for a handshake; the kit asked only at start
  and when a name re-resolved to a new address (a literal endpoint, or a name whose address did not change, never).
  So any edge outage longer than about 270 s after a kit's last handshake left the Rust kit dead until restarted.
  **Fixed** (`kit.rs`, `tick`): while boringtun reports `ConnectionExpired` and `join.json` has a keepalive, the kit
  starts a handshake again at most once per keepalive interval (`kit::restart_due`), logs it (`edge E: no session
  and no answer to the last handshakes; handshaking again`, no key) and counts it (`Stats::restarted`). That is
  kernel WireGuard's behaviour: its persistent keepalive, finding no session, starts a handshake. A kit with
  keepalive `0` is unchanged (it sends nothing unprompted, and the Rust kit has no outbound data of its own, so such a
  kit still never comes back after an outage longer than that: not run, documented). After the fix, step 9 passed:
  the kit, not restarted, logged the restart and handshook again, and `rusty` was served; step 9 ends with a
  `run down`.
- The Rust kit's key is checked like the others: in no output (the turnup runs, the kit's logs) and in no published
  file (its `join.json` included).
- **Rust tests:** `tests/restart.rs`: `restart_due` (once per keepalive interval, never with `None` or `0`), and an
  `#[ignore]`d in-process case (about 100 s, boringtun's 90 s being constants: `cargo test -p salmon-tunnel-kit
  --test restart -- --ignored`): a kit toward an address with no edge for 95 s, then a stand-in edge bound there
  must see a handshake within 20 s. It **failed without the fix** (timed out waiting for the handshake) and passes
  with it.
**Run (2026-12-13, the author's workstation, podman 5.7, kernel 7.0, Rust 1.99.1):** the case alone with the
unfixed kit: everything up to step 9 passed (the numbers above), step 9 failed as described, in 735 s. With the
fixed kit, the whole experimental suite: **331 passing in 2583 s, no Layer 2 case skipped** (`Test.TunnelLayer2Spec`
ran too, the fixed host-built kit in its stand-in image), through a local `cabal.perso.project`; the ssh pass in it
633 s: step 5, the kernel kit back 122 s and the Rust kit 187 s after the re-up's start (their last handshakes 18 s
and 14 s before it), the quiet kit back 2 s after one TCP attempt; step 7, the kernel kit 1 s and the Rust kit 56 s
after the up's end; **step 9, the Rust kit's last handshake 290 s before the up: the kernel kit and the Rust kit
both handshook 3 s after the up's end**, the Rust kit not restarted and its log naming the restart. `(cd rs && cargo test)`: 62 passing, 2 ignored (the new long case, run by hand with and
without the fix as above, and an existing image case). microdns `97d6c41` built under the worktree; the ssh image
built for the run (`localhost/salmon-tunnel-l2-ssh:1`) and removed afterwards; `cabal build all` built.
**Still not run:** a host following its signed document under `run serve` in this pass (**run since**, part 12,
below); the edge re-applied without a `run down` (whether the sessions survive; **run since**, part 12); the Rust kit with keepalive `0` after an outage; the Rust kit's
published image (`localhost/salmon-tunnel-kit`, musl) in this pass (the host build only); the GCP edge live; any
real machine.

**Part 12 of the turnup follow-ups (feature `920b72b9`, 2026-12-14): a host under `run serve --follow` in the ssh
pass, and the edge re-applied without a `run down`.** Test-only: no source changed, no option added, no default
changed, so no directive, `join.json`, unit or host document renders differently (the file gains a peer, which is the
test's own). `Test.TunnelTurnupSshSpec` changed:
- **A second host peer, `media`** (`10.77.0.11`, route `media` on port 2344), **without `ssh`**: the turnup cannot
  reach it, so it only publishes `hosts/media.json`, signed for `media`. The host is a container of the ssh image
  (`NET_ADMIN`, no systemd, no sshd) with the real `salmon-tunnel` bound read-only, the test's `hosts_dir` bound
  read-only at `/srv/hosts` as its directory registry, its own WireGuard key (only the public half goes in the file)
  and nginx serving a page of its own on 2344. After step 1 it runs `salmon-tunnel run serve --follow /srv/hosts
  --label media --follow-key media=P256.pub --follow-key media=RSA.pub --follow-base 5`: both signing keys, any one
  suffices, which is how an operator rotates (the new key trusted before the turnup signs with it). It applied the
  document (the edge its one peer, on the key it made), handshook, microdns answered `media`, and the edge served its
  page for `https://media.DOMAIN/` **1 s after its serve started**. Step 3's rotation to the RSA key re-signed
  `hosts/media.json` too (verifies under the RSA key), the host refused no document and kept its link. Step 4's `run
  down` leaves it alone (its interface and peer stay: nothing reaches it); after step 5's up it came back on its own
  keepalive (25 s on its link, it has no endpoint) like the kernel kit: **82 s after the up's end**, its session 44 s old
  at the up, i.e. at a session age of about 130 s (the kernel's 120 s rekey on a keepalive), and `media` was served
  again. Its key is in no output,
  in no published file, nor in its serve log.
- **The edge re-applied without a `run down`.** Steps 2 and 3 are four `run up` passes on a running edge (the same
  file; a new microdns upload that restarts microdns; the signing key rotated; once more). Before them the test reads
  the edge's interface index and every peer's latest handshake; after them: **the same interface** (index 3 kept, not
  re-created), the same five peers, **no latest handshake went back or changed** (all five identical before and
  after), the quiet kit (keepalive 0, nothing sent from it since step 1) still has its session at the edge, and `blog`,
  `media` and `rusty` are served at once (one request each, no wait for a handshake). So a re-applied edge keeps
  every session: the ~2 min (kernel kit) or ~3 min (Rust kit) outage of an idle kit is a cost of a `run down`/`run
  up` only, which is the owner's accepted case (part 10's decision), not of an ordinary re-apply.
- **Found while running it: a kit that sent data less than 10 s before an edge down is back within seconds.** The
  first run did the requests above right before step 4's down, and in step 5 the kernel kit came back 2 s after the
  up's end (10 s after its start) and the Rust kit 101 s after its start, against 110 s and 175 s in a run of the
  unchanged test the same day. The kit's `wg show transfer` during the outage grew by 444 bytes in 20 s, three
  handshake initiations, with no TCP connection retransmitting (both in `TIME-WAIT`). Cause: the kit's last packet of
  a request is data (its TCP's last ACK), which arms WireGuard's "no answer in 15 s" handshake timer; the edge's
  passive keepalive, sent 10 s after it received data, is what disarms it, and an edge gone before that leaves it
  armed, so the kit retries a handshake every 5 s through the outage (for up to 90 s) and catches the edge as soon as
  it is up. Not a defect: a kit busy just before an outage comes back sooner than an idle one. The test now waits
  20 s with nothing sent after step 3's requests, so step 5 measures idle kits again.
**Run (2026-12-14, the author's workstation, podman 5.7, kernel 7.0, Rust 1.99.1):** the case alone, the first version (without the 20 s
wait), passing in 571 s, with the numbers above; the unchanged test the same day, 636 s (step 5: the kernel kit back
110 s and the Rust kit 175 s after the re-up's start, their sessions 30 s and 26 s old; step 7: 4 s and 54 s after
the up's end); a run with diagnostics (the kit's `wg show transfer`, `ss`, both kits' sockets) around step 4. Then,
with the 20 s wait, the whole experimental suite: **335 of 336 passing in 2812 s, no Layer 2 case skipped**, through a
local `cabal.perso.project`, the ssh case in 575 s: the re-applies kept interface 3 and all five handshakes
unchanged; step 5, the kernel kit back 86 s after the re-up's start (its session 48 s old, so at about 134 s: idle
again), the quiet kit not back then and back 2 s after one TCP attempt, `media` 82 s after the up's end, the Rust kit
89 s after the re-up's start, its last handshake 44 s before it (about 133 s, sooner than part 11's ~200 s: not
investigated); step 7, the kernel kit and the Rust kit 18 s after the up's end; step 9, both 3 s after the up's end.
The one failure is `Test.TunnelEdgeSpec`'s "the serve binary's check: a copy that differs in its first bytes can be
rewritten right after the check", `Disk quota exceeded` writing its copy under `/tmp` (`withShortTempDirectory` keeps
it there on purpose), an environment limit of that workstation's `/tmp` that day, untouched by this change, and the
same alone. microdns `97d6c41` and the Rust kit (`cargo build --release`) built under the worktree; the ssh image
built for the run; `cabal build all` built.
**Still not run:** the Rust kit with keepalive `0` after an outage; the Rust kit's published image
(`localhost/salmon-tunnel-kit`, musl) in this pass; `media` under the `host_follow` unit (systemd) rather than a
hand-started `run serve` in this pass (`Test.TunnelHostFollowRealEdgeSpec` ran the unit against the real edge directive,
without ssh); the GCP edge live; any real machine.

## `SreBox.TunnelHost`: a host spoke following its document under systemd (part 6 of the Layer 2 follow-ups, feature `777d5dc5`)

In the experimental package, the `host_follow` directive of `salmon-tunnel`, applied **on the host**: `config
host-follow --peer P --registry R [--follow-key K.pub] [--follow-base N] [--state-dir D] | run up` installs
`salmon-tunnel-host-P.service` (system scope, enabled for `multi-user.target`, `Restart=on-failure`), which runs a
copy of the binary as `run serve --follow R --label P [--follow-key P=K] [--follow-base N] --follow-cache D/cache
--listen D/serve.sock`: step 14b's hand-started loop, made a unit. `D` defaults to `/var/lib/salmon-tunnel-host/P`.
- **What the graph holds**: the state and cache directories, the binary's copy (`Edge.serveBinaryCopy`, so its ref is
  still `tunnel-edge-serve-binary`, keyed by the host's path), the unit, `Edge.restartWhenStale` watching the unit
  file, the binary and the follow key, and the spoke's teardown node under the unit. None of the spoke's nodes: those
  are the loop's, from the document, so this directive's `run up` and the loop never act on one node and nothing
  stands the loop down.
- **`run down`**: the unit's default `down` (`disablingOnDown`) stops and disables it and removes its file; then
  `spokeTeardown` (it also stops the unit if still active) reads **the loop's cache**, not the registry: the cache is
  what this host applied, while the registry may hold another document or none (a revoke). The entry is verified again
  under the follow key (label `P`), its one `spoke` directive is walked down with `TunnelTurnup.spokeOp` (the graph
  the loop built: peers go; interface, key and packages stay), then the entry is removed; the binary's copy, the
  socket and both directories follow; `/var/lib/salmon-tunnel-host` stays. No cache entry: `NothingToTearDown`, not
  a failure. An entry that does not verify or parse: the `down` throws and leaves the cache.
- **Refused** (`hostFollowProblems`, at `config` and as a failing node in the graph): a peer name outside the turnup's
  rule, an unparseable registry, a relative registry directory, key or state directory, whitespace or `%` in any of
  them (the unit's `ExecStart=` would split or expand them), a base outside 1 to 3600, a socket path over 100 bytes,
  and (feature `0e61b420`, the owner's choice) a registry URL whose userinfo carries a password
  (`scheme://user:password@host/...`, any scheme, `git+` included; `registryWithoutPassword`): it would be in
  `ExecStart=`, the journal's failure text and the checkout's configuration. The refusal points to a git credential
  helper or `~/.netrc` on the host, and every refusal of such a directive quotes the URL with the password replaced by
  `REDACTED` (also in the refused node's `notes` and its `up` failure). A user name alone (`git+ssh://git@host/...`)
  and the scp-like form are accepted as before; nothing a directive that passed before renders has changed. Run
  (2026-12-14): the new checks are Layer 0 (`Test.TunnelHostFollowSpec`'s refusals and `config` cases); the
  experimental suite filtered to `TunnelHostFollow` passed (23, the real-edge Layer 2 case skipped: no microdns),
  its existing Layer 2 cases included. A refused directive was not run on a host.
  `config` also refuses a follow key that does not load, and one that holds a private key (the signing key stays on
  the control machine; the refusal names the path, never key bytes). `config` makes a directory registry absolute.
- **Found by the Layer 2 run and fixed:** the unit's `systemctl` comes with a `systemd` package node whose `down` is
  `apt-get remove -q systemd`: the first `run down` failed on it (apt asked for confirmation; it would otherwise have
  removed systemd from the host). The whole graph is `Edge.packagesKept`, as the edge's is. Any other recipe
  declaring a unit through `Debian.systemctl` without that has the same `down` (audited under "What `run down`
  does to packages"; the wrapper is `Debian.Package.packagesKept` since feature `cb9ccf13`).
**Run (2026-12-13, the author's workstation, podman 5.7, kernel 7.0):** Layer 0, `Test.TunnelHostFollowSpec` (6
cases: the seed with and without a key, the directive's round trip and unknown keys, the unset fields absent from the
JSON; the argv and the rendered unit's `ExecStart=`, `Restart=`, `WantedBy=`, `User=`; every refusal, and the refused
graph's one node failing at `up`; `config` making paths absolute and refusing a missing key, a private key (without
printing its `d`) and a bad name; the graph's order and its watched files, with no WireGuard node in it;
`cachedSpoke` on a temporary directory: absent, signed for `nas`, signed by another key, for another label, a digest
that does not match, unsigned with and without a key, a document of two seeds, a seed that is not a spoke). Layer 2,
same module: one container of `localhost/salmon-tunnel-l2-edge:1` booted with systemd as init, `--network none` (no
network, no host port), `NET_ADMIN` in its own namespaces, `salmon-tunnel` bound read-only, a directory registry
holding the turnup's own `nas` document (`renderHostDocument` of `hostSpecOf`) signed for `nas` by an Ed25519 key made
in the test process. In the container: `run up` installed, enabled and started the unit; the loop logged `follow: nas
id=salmon-tunnel tun nas ... 1 seed(s) up` and made `wg-tun` (`10.77.0.10/24`, the edge as its one peer at
`192.0.2.1:51820`, the host's own 0600 key) and the cache entry; a second `run up` left the unit's `InvocationID`
alone; `podman restart` (a reboot as far as the container goes: same writable layer, new network namespace, so no
interface) brought the unit back at boot under a new `InvocationID` and the loop put the interface and the peer
back; the document deleted from the registry, the loop logged `document for nas is gone; its last declarations stay
in force` and kept the peer; `run down` left the unit `not-found`, no unit file and no `wants` link, no peer (walked
down from the cache, the registry being empty), the interface, the key and the three packages there, the state
directory gone; a second `run down` succeeded. No output, and no line of the container's journal, held the host's
private key or the signing key's `d`. The case ran in 21 s. The whole experimental suite: 282 passing in 181 s (the ACME and `Test.TunnelLayer2Spec` Layer 2 cases skipped: no microdns on PATH; `Test.TunnelSshDeliverySpec` skipped: its image was not built; `Test.TunnelHostSpokeSpec` ran for real), built through a local `cabal.perso.project`; `cabal build all` built.
**Not run:** a registry other than a directory under the unit (the argv takes any `--follow` address, only the
directory ran; **an HTTP registry ran since**, feature `b90eb6aa`, "`Test.TunnelHostFollowEdgeSpec`"; **git and a DNS index over HTTPS since**, feature `654b897c`, "`Test.TunnelHostFollowRegistriesSpec`", which found the teardown leaving a git checkout in the cache directory, fixed there); `edge.endpoint_name` together with the unit (the follow node, `Test.TunnelHostSpokeSpec`, ran under
`run up`; **run since under the unit, with a move**, same section); an edge at the other end (no handshake here: that is step 14b's; **run since**, a hand-made edge, same section); a real machine's reboot; a document
changing under the running unit (step 14b's pull, by hand); the follow key rotated (the restart guard watches it, not
run); system scope outside a container; the turnup delivering this directive over ssh (`host-push` delivers the spoke
directive itself, `Test.TunnelSshDeliverySpec`).

## `Test.TunnelHostFollowEdgeSpec`: the `host_follow` unit with an edge, an HTTP registry and `endpoint_name` (part 7 of the Layer 2 follow-ups, feature `b90eb6aa`)

Test-only: no recipe code changed, nothing renders differently. "`SreBox.TunnelHost`" ran the unit alone
(`--network none`, a directory registry, the edge a literal address nothing answered on); this runs what an installed
host does.
- **Layer 0** (2 cases): `config host-follow` keeps a URL registry as given (only a directory is made absolute), and
  the rendered unit's one `ExecStart=` carries it verbatim; the turnup's host document of a file with
  `edge.endpoint_name` links the edge at `NAME:51820` with `link_follow_endpoint` and keepalive 25, and a peer's
  `keepalive_seconds: 20` changes the document (the Layer 2 run's change).
- **Layer 2**: a podman network of the test's own **with aardvark-dns on** (the name is the network alias
  `edge.l2.test`, the file's `endpoint_name`; container names resolve too); no host port. Edges A and B: two
  containers of `localhost/salmon-tunnel-l2-edge:1` started with `sleep`, one WireGuard key between them, set up by
  hand as in "`Test.TunnelHostSpokeSpec`"; A carries the alias. The registry: nginx of the same image (`nginx -g
  'daemon off;'`, Ubuntu's default site) serving a directory with `nas.json`, the turnup's own document for `nas`
  (real edge key, `endpoint_name`) signed for `nas` by a key made in the test process, written through a rename. The
  host: the same image booted with systemd, `NET_ADMIN` in its own namespaces, `salmon-tunnel` bind-mounted. All
  through `salmon-tunnel config host-follow --registry http://REGISTRY/hosts --follow-key ... --follow-base 5 |
  salmon-tunnel run up|down` in the host.
- **Run (2026-12-13, the author's workstation, podman 5.7, kernel 7.0)**, 151 s: `run up` started the unit and the
  loop fetched the document over HTTP and applied it at once; `wg` had resolved `edge.l2.test` to A (through
  aardvark-dns, `getaddrinfo` in the host's namespace); the edges were given the host's **public** key (read from
  `wg show`) and the host's own keepalive brought a handshake with A, then data; the document republished with
  keepalive 20: nginx's log of the loop's requests read `200 304 304 304 200` (the HTTP registry's `If-None-Match`
  against nginx's `ETag`: unchanged rounds cross no body) and the loop set keepalive 20 (a second `1 seed(s) up` in
  the unit's journal); A disconnected from the network and the alias moved to B (`podman network disconnect`, then
  `connect --alias`): with nothing typed, **the unit's loop moved the endpoint to B 123 s after the name moved**
  (the session going stale at 135 s since the last handshake, then the follow node's next look), and the host
  handshook with B and sent it data; the unit stayed active; `run down` left the unit `not-found` and no peer
  (walked down from the cache); a second `run down` succeeded. No output, nginx log or journal line held the host's
  private key or the signing key's `d`. Containers and the network removed by name. Run twice (alone, then in the
  suite) with the same sequence and the same 123 s. The whole experimental suite: 306 passing in 353 s (the ACME and
  microdns-serve Layer 2 cases skipped: no microdns on PATH; the ssh image cases skipped: that image was not built),
  through a local `cabal.perso.project`; `cabal build all` built.
- **Not run:** another non-directory registry under the unit (git, DNS index, bucket; HTTPS: the URL was plain HTTP
  on the test network; **git and a DNS index over HTTPS ran since**, feature `654b897c`,
  "`Test.TunnelHostFollowRegistriesSpec`"); the edge made by the edge directive (by hand here, so no microdns, nginx routes or ACME at
  the edge; **run since**, feature `15382fb6`, "`Test.TunnelHostFollowRealEdgeSpec`"; the turnup's whole ssh pass with an edge ran in "`Test.TunnelTurnupSshSpec`", with the host under
  `host-push`, not this unit); the kit image pulled from a throwaway local registry; the sidecar in system scope or
  rootful podman (needs a privileged environment); a real machine; a real provider's DNS.

## `Test.TunnelHostFollowRegistriesSpec`: the `host_follow` unit from a git registry and a DNS index over HTTPS (part 8 of the Layer 2 follow-ups, feature `654b897c`)

The other two kinds of `--follow` address a host's unit can be given, with the edge answering:
`git+git://registry.l2.test/hosts.git#main:hosts` and `dns:hosts.l2.test` (whose record announces an `https://` URL).
- **Found by the Layer 2 run and fixed (`SreBox.TunnelHost`):** under a git registry the loop checks out into
  `STATE/cache/checkout` (`Registry.defaultWorkdir` of its `--follow-cache`; the unit passes no `--follow-workdir`),
  and `run down` failed: the cache directory's own `down` (`FS.dir`, `removeDirectory`) refused a non-empty
  directory (`removeDirectory: unsatisfied constraints (Directory not empty)`), blocking the state directory. Shown
  by the same test with the fix taken out. `spokeTeardown`'s `down` now removes that checkout recursively after the
  cache entry (`hostGitCheckout`: `Just` for a `git+` address only), whether or not there was a cache entry. Its notes
  (`spokeTeardownNotes`) gain one line naming the checkout **for a git registry only**; for directory, HTTP, DNS and
  bucket registries the notes are pinned to what they were (Layer 0), so those declarations render unchanged. A
  `host_follow` with a git registry declared before renders one more note.
- **Image:** `test/tunnel-l2/Containerfile.registries`, `localhost/salmon-tunnel-l2-registries:1` (the edge image plus
  `git` and `dnsmasq-base`, no service), local tag only; the test skips loudly without it.
- **Layer 0** (3 cases): `config host-follow` keeps both addresses verbatim and the unit's `ExecStart=` carries them;
  `hostGitCheckout` is where the loop really checks out (compared with `Registry.defaultWorkdir`) and `Nothing` for a
  directory, HTTP(S), DNS, `s3://` and `gs://` address; the teardown's notes as above.
- **Layer 2**: a podman network of the test's own **without aardvark-dns**; no host port. All containers of the new
  image. The edge: `sleep`, `wg-tun` by hand (one key, as in "`Test.TunnelHostSpokeSpec`"). The registry: `git daemon
  --export-all` over a bare repository (commits made in the container, `hosts/nas.json` on `main`, pushed locally)
  and nginx on 443 with a certificate from a CA made for the run in a throwaway container. dnsmasq at a fixed address
  (`.250` of the network) answering `edge.l2.test` (the file's `endpoint_name`), `registry.l2.test` and the `TXT` at
  `nas.hosts.l2.test`, restarted on a new configuration to change the record. The host: booted with systemd, `--dns`
  the dnsmasq address (its only resolver), the run's CA added with `update-ca-certificates`, `salmon-tunnel`
  bind-mounted. Documents are the turnup's own `nas` document, signed for `nas` by a key made in the test process.
- **Run (2026-12-13, the author's workstation, podman 5.7, kernel 7.0)**: **git**, 27 s: `run up`, the loop cloned
  over `git://` and applied at once; `wg` resolved `edge.l2.test` through dnsmasq; the edge given the host's public
  key, a handshake seen from the host; the checkout's `HEAD` was the served commit; 12 s of rounds on the same commit
  applied nothing more; a commit changing the keepalive to 20 was applied and the checkout followed the branch; `run
  down` left no unit, no peer and no state directory (checkout included); a second `run down` succeeded. **DNS index
  over HTTPS**, 34 s: the loop looked the record up and fetched the URL over HTTPS (the run's CA from the system
  store, `http-client-tls`), applied at once, handshake; for 15 s more the store was not asked again (nginx: one
  `200`) while dnsmasq logged the loop's `TXT` lookups; a record announcing the digest of a document the store does
  not serve: the loop refused it (`does not hash to what the index record nas.hosts.l2.test announces`, digests cut
  to 12 characters) and the keepalive stayed 25; the record fixed: the served document applied (keepalive 20); every
  fetch was an unconditional `200` (`200 200 200`); `run down` as for git. No output, journal, nginx log or dnsmasq
  log held the host's private key or the signing key's `d`. Containers and the network removed by name.
  Without the fix, the git case's `run down` failed on the cache directory as above. The whole experimental suite:
  311 passing in 416 s (the microdns Layer 2 cases skipped: no microdns on PATH; the ssh image cases skipped: that
  image was not built), through a local `cabal.perso.project`; `cabal build all` built.
- **Not run:** bucket registries (`s3://`, `gs://`) under the unit; HTTPS on the plain HTTP registry (only the DNS
  index's store was HTTPS; same `fetchUrl`); git over `https://` or `ssh://` (a private repository, credentials;
  **`https://` with basic authentication ran since**, feature `8ca3a6b1`, the next section);
  a git branch force-pushed under the loop; a real provider's DNS (dnsmasq stands for it, no TTL or cache between);
  the edge made by the edge directive at the other end (**run since** with an HTTP registry, feature `15382fb6`,
  "`Test.TunnelHostFollowRealEdgeSpec`"); the kit image pulled from a throwaway local registry; the
  sidecar in system scope or rootful podman; a real machine.

## git over HTTPS under the unit (part 10 of the Layer 2 follow-ups, feature `8ca3a6b1`)

A third case in `Test.TunnelHostFollowRegistriesSpec`. Test-only: no source module changed, so every directive,
unit, note and document renders as before. Layer 0 now pins `git+https://registry.l2.test/git/hosts.git#main:hosts`
too: `config host-follow` keeps it verbatim and `ExecStart=` carries it; `hostGitCheckout` is the loop's own
checkout (`Registry.defaultWorkdir`) and the URL the loop clones is the `https://` part; the teardown's notes name
the checkout, the same line as for `git://`.
- **Set-up added to the module's registry container** (same image, `localhost/salmon-tunnel-l2-registries:1`, no
  rebuild): nginx's `location /git/` with `auth_basic` (an `htpasswd` made with `openssl passwd -apr1 -in FILE` in
  the throwaway CA container, from a 32-hex-character password made in the test process and never on an argv) in
  front of **smart HTTP**: `git http-backend` behind a 30-line Perl CGI server on `127.0.0.1:8081` written by the
  test (the image has perl and git and nothing that runs a CGI; nginx buffers the body and sends its length, the
  request's headers go over as `HTTP_*`, `Git-Protocol` among them). The same bare repository `git daemon` serves.
- **Run (2026-12-13, the author's workstation, podman 5.7, kernel 7.0)**, 36 s: `run up` with that registry and no
  credential on the host: the unit active, every round failed (git's stderr in the journal: `terminal prompts
  disabled`; the loop's `GIT_TERMINAL_PROMPT=0`, so a refused round, not a hang), backing off (`2 failed
  round(s) in a row`), no peer, nginx answering only `401`; then **the operator's** credential helper (`git config
  --system credential.helper 'store --file=/etc/salmon-l2-git-credentials'`, a 0600 file; salmon's unit and argv
  carry no credential) and `run up` again (the unit not restarted): the loop's next round cloned over smart HTTP
  (authenticated `POST .../git-upload-pack` answered `200`, no dumb-protocol `objects/` request) and applied 12 s
  after that `run up` (the backoff), the host handshook with the edge; the checkout at the served commit and its
  `remote.origin.url` the URL as given; **the branch force-pushed** (`commit --amend`, `push --force`: the new commit
  does not descend from the loop's) was applied (keepalive 15) and the checkout followed it (`fetch` with the clone's
  forced refspec, then `reset --hard`); `run down` left no unit, no peer and no state directory (checkout included),
  a second `run down` succeeded. The password was in no output, journal line (the host's whole journal), nginx
  access log or checkout configuration; nor the host's private key or the signing key's `d`. The registry's answers
  to git, in order: `401 401 401 401 200 200 200 401 200 200` (git sends no credential before a `401`, so every
  round after the clone starts with one). The case removes the credential helper it set. Containers, the network
  and the temporary directory removed by exact name as before. The module's other two cases passed unchanged in the
  same run (6 cases, 108 s). Run twice (alone, then in the suite: 40 s, the same answers in the same order). The
  whole experimental suite: 327 of 331 passing in 833 s, through a local `cabal.perso.project` (skipped, as named in
  their output: the microdns Layer 2 cases, no microdns on PATH; the two ssh-image cases, that image not built). The
  4 failures were `Test.TunnelEdgeSpec` Layer 0 cases and were caused by the run's `TMPDIR`, set to a directory deep
  in the worktree to spare a nearly full `/tmp`: an edge state directory under it puts the serve socket's path over
  the 100-byte limit, so the graph is the one refused node. All 4 passed again with the default `/tmp`, and one
  failed again under the long `TMPDIR`. Those tests depended on the length of the temporary directory's path
  (since fixed, feature `82d254a8`: see "Tests that bind a unix socket" under Build). `cabal build all` built.
- **Not run:** git over `ssh://` (**run since**, feature `f763afd5`, "`Test.TunnelHostFollowGitSshSpec`"); a credential with a real forge (token scopes, a password rotated under the loop);
  a password in the URL itself (`https://user:pass@...`): refused by `hostFollowProblems` since feature `0e61b420`
  (see "Refused" above); git over HTTPS with the real edge directive at the other end; bucket registries; the kit image
  pulled from a throwaway local registry; the edge's `run serve` tending the host's peer; a real machine.

## `Test.TunnelHostFollowGitSshSpec`: the `host_follow` unit from git over ssh (part 11 of the Layer 2 follow-ups, feature `f763afd5`)

Test-only: no source module changed, so every directive, unit, note and document renders as before. The third git
transport under the unit, after `git://` and `https://` ("`Test.TunnelHostFollowRegistriesSpec`", "git over HTTPS
under the unit"). That module now exports its set-up (`acquireWith IMAGE VAR CONTAINERFILE PREFIX`, the `Host`
probes, `upAndHandshake`, `noSecrets`, `commitDocumentWith`, ...) and this module runs it from another image; its
own three cases are unchanged (only its skip message's wording, "after the images it is built from").
- **Image:** `test/tunnel-l2/Containerfile.registries-ssh`, `localhost/salmon-tunnel-l2-registries-ssh:1`: the
  registries image plus `openssh-server` and `openssh-client`, no host key, sshd's units disabled (a host booted from
  it runs no sshd), a login `git` with `git-shell` and no password. Local tag only; the test skips loudly without it
  (`SALMON_TEST_TUNNEL_REGISTRIES_SSH_IMAGE` names another).
- **Layer 0** (3 cases): `git+ssh://git@registry.l2.test/srv/git/hosts.git#main:hosts` and the scp-like
  `git+git@registry.l2.test:/srv/git/hosts.git#main:hosts` pass `hostFollowProblems`, `config host-follow` keeps them
  verbatim, `ExecStart=` carries them, the directive's JSON has exactly the keys it had; `Git.parseSource` gives the
  ssh URL, `main` and `hosts`; `hostGitCheckout` is `Registry.defaultWorkdir`'s checkout under the cache; the
  teardown's notes are the `git://` ones (the checkout line).
- **Layer 2**: the registries set-up (edge by hand, registry, dnsmasq, host booted with systemd; a network of its own,
  no aardvark-dns, no host port), plus in the registry `ssh-keygen -A`, `safe.directory '*'` (the bare repository is
  root's, served as `git`) and sshd started by `podman exec -d` (`PasswordAuthentication=no`,
  `KbdInteractiveAuthentication=no`, `PermitRootLogin=no`, `AllowUsers=git`, log to `/var/log/sshd.log`). The host
  makes its own key (`ssh-keygen` in `/etc/salmon-l2-git-ssh`); the test reads its public half and the registry's
  host public key, never any private key, and never the operator's `~/.ssh`.
- **Run (2026-12-13, the author's workstation, podman 5.7, kernel 7.0)**, 62 s and 66 s (two runs alone): `run up`
  with no ssh configuration on the host: the unit active, rounds failing at once with `Host key verification failed.`
  (no terminal under the unit, so ssh refuses the unknown key instead of asking; the loop sets nothing for ssh, only
  `GIT_TERMINAL_PROMPT=0`), `2 failed round(s) in a row`, no peer; **the operator's** drop-in
  `/etc/ssh/ssh_config.d/salmon-l2-git.conf` (`IdentityFile`, `IdentitiesOnly`, `UserKnownHostsFile` pinning the
  registry's host key) with the key not yet authorized: `git@registry.l2.test: Permission denied (publickey).`, the
  backoff at 22 s, sshd logging no accepted key; the key authorized and `run up` again: same `InvocationID` (not
  restarted), the loop cloned over ssh and applied 22 s and 28 s after that `run up` (the backoff), the host
  handshook with the edge, the checkout at the served commit with `remote.origin.url` the URL as given, sshd logged
  `Accepted publickey for git`; the branch force-pushed (keepalive 15) was applied and the checkout followed it; `run
  down` left no unit, no peer, no state directory (checkout included), a second `run down` succeeded. The unit file
  names no ssh material. No output, journal line (the host's whole journal), sshd log or checkout configuration held
  the host's ssh private key (its base64 lines), the host's WireGuard key or the signing key's `d`. The case removes
  the drop-in, the key directory and the authorized key it set. Containers and the network removed by exact name.
  The whole experimental suite: 335 passing in 907 s, this case in 65 s (applied 23 s after the second `run up`),
  `Test.TunnelHostFollowRegistriesSpec`'s three Layer 2 cases unchanged beside it, through a local
  `cabal.perso.project` with a short `TMPDIR` (skipped, as named in their output: the microdns Layer 2 cases, no
  microdns on PATH; the two ssh-image cases, no `localhost/salmon-tunnel-l2-ssh:1`); `cabal build all` built.
- **Not run (part 11):** a key with a passphrase or an ssh agent (**run since**, part 12 below); the registry's host
  key rotated under the loop (**run since**); `known_hosts` hashed or `StrictHostKeyChecking=accept-new`; the
  scp-like address in Layer 2 (**run since**); git over ssh with the real edge directive; the edge's `run serve`
  tending the host's peer; the kit image pulled from a throwaway local registry; bucket registries; a real forge or
  machine.
- **The ssh edge cases (part 12 of the Layer 2 follow-ups, feature `81e25968`).** Test-only again: no source module
  changed, nothing renders differently. A second Layer 2 group in the same module with a set-up of its own
  (containers and network prefixed `salmon-hfk-`, so it runs beside the first case), the same image. The registry's
  sshd start is split in two (`prepareSshd`: host keys, `safe.directory`, an empty `authorized_keys`; `launchSshd`:
  sshd and its ed25519 public key) so the host key can be rotated without unauthorizing the key; the registries
  module now also exports `randomHex`.
  - The case: the registry given **scp-like** (`git+git@registry.l2.test:/srv/git/hosts.git#main:hosts`); the
    host's key made **with a passphrase** (random per run, written to a 0600 file through stdin; `ssh-keygen -N
    "$(cat file)"` inside the throwaway host container, so it is on that container's `ssh-keygen` argv for its
    lifetime, never on the test's) and checked not to open without it, authorized at the registry from the start,
    pinned registry host key, the drop-in as in part 11 (`IdentityFile`, `IdentitiesOnly`, `UserKnownHostsFile`).
    Then **the operator's ssh agent** on the host (`ssh-agent -D -a /run/salmon-l2-ssh-agent.sock` by `podman exec
    -d`, the passphrase handed to `ssh-add` through `SSH_ASKPASS` + `SSH_ASKPASS_REQUIRE=force`, the passphrase file
    and askpass script removed afterwards), named by `IdentityAgent` in the drop-in: no environment variable, nothing
    in salmon's unit. Then the registry's **host key rotated** (sshd stopped, `ssh_host_*` removed, `ssh-keygen -A`,
    sshd started) and a commit pushed (keepalive 15); then the operator pins the new key in the known-hosts file.
  - **Run (2026-12-14, the author's workstation, podman, kernel 7.0)**, 68 s alone and 77 s in the whole suite:
    with the passphrase key and no agent every round failed at once on `git@registry.l2.test: Permission denied
    (publickey).` (ssh cannot read the passphrase under the unit, so it skips the key and offers nothing; no hang),
    `2 failed round(s) in a row`, nothing applied, sshd logged no accepted key; with the agent and `run up` again
    (same `InvocationID`, not restarted) the loop cloned and applied 13 to 15 s later, the host handshook with the
    edge, the checkout's `remote.origin.url` is the scp-like address as given, sshd logged `Accepted publickey for
    git`. After the rotation the rounds failed (`Host key verification failed.`; in the suite run 2 failed rounds
    and that line once in the unit's journal, 0 `replaying the cached document` lines) and **the document in force
    stayed**: the peer, its keepalive 25, the same number of applications, the checkout at the old commit, no new
    accepted login. The new key pinned (the unit untouched), the commit was applied (keepalive 15) and the checkout
    followed. The unit file names neither the key directory nor the agent socket. `run down` left no unit, no peer,
    no state directory. No output, the host's whole journal, the sshd log or the checkout's configuration held the
    ssh private key's base64 lines or the passphrase (nor the WireGuard key or the signing key's `d`). The case
    stops the agent and removes the drop-in, the key directory, the socket and the authorized key.
  - A first version waited for two `Host key verification failed` lines after the rotation and timed out at 90 s:
    the line is not in the journal once per failed round (the loop's journal shows it once over two failed rounds).
    The case now waits for two failed rounds and then asserts at least one such line. Why the line is not repeated
    each round was not looked into.
  - Whole experimental suite: 336 tests, 332 passing in 995 s with `TMPDIR` a long path under
    `~/.claude/` (because `/tmp`'s quota was full); the 4 failures are `Test.TunnelEdgeSpec` cases that build
    paths under `getTemporaryDirectory` ("no binary node", "no microdns directory node", "no self-signed certificate
    node", an empty `head`); with `TMPDIR=/var/tmp/s81` those 4 pass; which part of the path matters was
    not looked into (with a full `/tmp` one fails on the quota).
    Not investigated: they predate this change, which touches no such module. Skipped as before: the microdns Layer
    2 cases (no microdns on PATH).
  - **Not run (part 12):** `known_hosts` hashed or `StrictHostKeyChecking=accept-new` (**run since**, part 13,
    below); an agent forwarded or under another user; a hardware key; the host key rotated
    with the old key kept alongside (`HostKey` both, `UpdateHostKeys`); git over ssh with the real edge directive;
    the edge's `run serve` tending the host's peer; the kit image from a throwaway local registry; bucket
    registries; a real forge or machine.

- **Known hosts: a hashed file and `accept-new` (part 13, feature `45ccb1f5`).** Test-only, a third Layer 2 group of
  its own (containers `salmon-hfh-`), the same set-up and image. The host's key authorized from the start; the
  operator pins the registry's host key and hashes the file (`ssh-keygen -H`, the `.old` copy removed): every entry
  `|1|...`, the name nowhere in clear, `ssh-keygen -F` finds the key. The drop-in as in part 11.
  - **Run (2026-12-15, the author's workstation, podman, kernel 7.0), 46 s alone:** applied from the hashed pin at
    the first round (`run up`, the host handshook); the registry's host key rotated and a commit pushed (keepalive
    15): `Host key verification failed.`, 2 failed rounds, the document in force stayed (peer, keepalive 25, no new
    application, no new accepted login); the drop-in given `StrictHostKeyChecking accept-new` and `HashKnownHosts
    yes` and the old key forgotten (`ssh-keygen -R`): ssh learnt the new key by itself and the commit was applied
    (keepalive 15), the file holds only the new key, hashed (no name in clear); **rotated again, `accept-new`
    refused the changed key** (`Host key verification failed.`, 2 more failed rounds; it only adds hosts it has
    never seen), the document in force stayed (keepalive 15), the file still holds the key it learnt. The unit was
    never restarted (one `InvocationID`) and names no ssh material; `run down` left no unit, no peer, no state
    directory; no output, the host's whole journal, the sshd log or the checkout's configuration held the ssh
    private key's lines (nor the WireGuard key or the signing key's `d`). ssh's `Warning: Permanently added ...` line
    is **not** in the unit's journal (0 lines): the learnt key is visible only in the file.
  - **Fixed in part 12's case on the way:** "sshd accepted no new login" after the rotation compared with the count
    taken right after the agent's first clone, but the loop keeps logging in each round until the rotation, so a
    slow suite run saw 3 against 2 (the whole suite, 2026-12-15). The baseline is now taken after the rotation, in
    both cases. Run since: the three groups, 6 of 6, 189 s.
  - **Not run:** a host key rotated with the old key kept alongside (`UpdateHostKeys`); `CheckHostIP`/an address
    entry; the system-wide `/etc/ssh/ssh_known_hosts` instead of `UserKnownHostsFile`.

## `Test.TunnelHostFollowRealEdgeSpec`: the `host_follow` unit against the real edge directive (part 9 of the Layer 2 follow-ups, feature `15382fb6`)

Test-only, in the experimental package's suite: no source module changed, so every directive, unit, note and
document renders byte for byte as before (the existing fixture and golden cases still pass). The unit had met only
edges made by hand ("`Test.TunnelHostFollowEdgeSpec`", "`Test.TunnelHostFollowRegistriesSpec`": no microdns, nginx
route or ACME), and the real edge had met a host only under `host-push` and only to a handshake
("`Test.TunnelTurnupSshSpec`"). Here the unit and the real edge meet, and **a page served by the host** goes through.
- **Layer 0** (2 cases): for one turnup file with the host peer `nas` (route `photos` on 8080), the edge's view
  (`Edge.edgeHost` of `edgeSpecOf`) and the host's document (`hostSpecOf`) agree: each side's peer is the other's key;
  the host dials the edge's listener (`edgeEndpoint`), follows nothing, keepalive 25; the edge's allowed-ips for the
  host is `10.77.0.10/32` and it does not dial the host; the host's allowed-ips hold the edge's address; same prefix;
  the host's one input rule admits the edge's address on 8080 (`iifname "wg-tun" ip saddr 10.77.0.1 tcp dport 8080
  accept`). **The host's document does not carry the host's own key**: two files differing only in the host's
  `public_key` render the same document, which holds neither key, while the edge directives differ (the spoke's key).
  So the document can be published before the host has made its key, and is the same afterwards; the run relies on it.
- **Layer 2**, rootless podman, a network of the test's own (aardvark-dns on), nothing on a host port: the edge
  (`localhost/salmon-tunnel-l2-edge:1` booted with systemd, `NET_ADMIN`) runs the real `salmon-tunnel run up` of
  `edgeSpecOf`, with pebble 2.9.0 and the directory shim (`Test.TunnelLayer2Spec.startAcme`) and microdns bind-mounted
  where the upload puts it; the registry is nginx of the same image serving the signed `nas.json` (signed for `nas` by
  an Ed25519 key made in the test process, written through a rename); the host is the same image booted with systemd,
  `NET_ADMIN`, `salmon-tunnel` bind-mounted, its own nginx on 8080 serving a page with a fresh token. All host
  commands are `salmon-tunnel config host-follow --peer nas --registry http://REGISTRY/hosts --follow-key ...
  --follow-base 5 | salmon-tunnel run up|down` in the host.
- **Run (2026-12-13, the author's workstation, podman 5.7, kernel 7.0), passing in 51 s (59 s with set-up)**: the
  edge with no spoke; the document of a file with a placeholder host key published, `run up` of the unit, the loop
  applied it (the edge its one peer, dialled at the edge's address) and made the host's key; the host's public key
  read back (the operator's step) into the file, whose document was byte for byte the published one; the edge
  directive of that file: the host the edge's one peer, a handshake; **a client resolved `photos.tun.example.test`
  through microdns and got the host's page over TLS (pebble's chain its only trust) through the edge's nginx and the
  tunnel**; the document republished with keepalive 20: applied under the unit (a second `1 seed(s) up`), the edge
  directive the same, the page still served; **a revoke at the edge** (the edge directive without `nas`): no peer at
  the edge, no page, the unit active and the host still holding the edge as its peer; the edge directive with `nas`
  again: the host handshook **16 s** after the re-admission, with the test sending a TCP connect from the host to the
  edge's tunnel address every second (data sent and unanswered makes WireGuard handshake again; an idle peer
  with only its keepalive came back 122 s after an edge re-up in "`SreBox.TunnelTurnup` and `salmon-tunnel`", part 9),
  and the page came back; `run down`: the unit
  `not-found`, no peer on the host, no page; a second `run down` succeeded. No output, edge log, journal (host's and
  edge's) or registry access log held the host's private key or the signing key's `d`. Containers, the network and
  the temporary directory removed by exact name. microdns `97d6c41` built in a scratch directory of the worktree.
  The whole experimental suite: 330 passing in 1284 s, this case again in 52 s (16 s again for the re-admission),
  through a local `cabal.perso.project` (skipped, as named in their output: `Test.TunnelLayer2Spec`, no
  `salmon-tunnel-kit` binary, and the two ssh-image cases, no `localhost/salmon-tunnel-l2-ssh:1`); `cabal build all` built.
- **Part 13 (feature `45ccb1f5`), the edge's `run serve` tending the host's peer, and re-admission without the
  test's traffic.** Two changes to the same case: after the republish, the host's peer is **taken out at the edge by
  hand** (`wg set wg-tun peer KEY remove`) and the edge's own serve unit (`salmon-tunnel-tun.service`, installed by
  the edge directive's `ServeInstall`) must put it back, with the host's `/32`, without being restarted (same
  `InvocationID`), and the host must handshake and the page come back; and step 7 (the re-admission after the
  revoke) no longer sends the TCP connect from the host each second: the test sends nothing from the host's side.
  The case prints the TCP sockets over the tunnel on both sides at each wait (a diagnostic: what could make the host
  send data).
  - **Run (2026-12-15, the author's workstation, podman, kernel 7.0), passing three times (66 s and 70 s alone, 63 s
    in the whole suite):** the edge's loop put the host's peer back **15, 16 and 1 s** after it was removed by hand
    (its tending pass; the serve unit not restarted, 4 new lines naming `wg-tun` in its journal); the host
    handshook with the restored peer **1, 4 and 14 s** later, and the page came back. After the revoke and the
    re-admission (1 to 2 s apart), the host handshook **14 s** after the re-admission each time, with no traffic
    from the test (part 9: 16 s with a TCP connect every second). Both are far below the 120 s rekey age this note
    expected for keepalive alone. The socket diagnostic showed **no established TCP connection over the tunnel** on
    either side at either wait, only the host's `TIME-WAIT` sockets of the client's earlier requests (which send
    nothing), so nothing but WireGuard's own traffic (the keepalive, 20 s) went from the host. Which WireGuard timer
    makes the host handshake that soon (the session was a few seconds to a minute old each time) was not looked
    into; a session already stale at the re-admission (part 9's kit case: 122 s) was not run here.
  - Run with pebble 2.9.0 (the spec's default image): `ghcr.io/letsencrypt/pebble:2.10.3` (via
    `SALMON_TEST_PEBBLE_IMAGE`) failed the edge's first `run up` on the ACME order (`urn:ietf:params:acme:error:unauthorized`
    for `*.tun.example.test`); not looked into here.
- **Not run:** the re-admission after the host's session went stale (held revoked for over 180 s), and a packet
  capture of what the host sent; `edge.endpoint_name`
  with the real edge (the name would need a resolver the host uses; aardvark aliases stood for it with hand-made
  edges); a git, DNS-index or bucket registry with the real edge (only HTTP here); git over `https://` or `ssh://`
  (**`https://` ran since** with a hand-made edge, feature `8ca3a6b1`, "git over HTTPS under the unit");
  bucket registries under the unit at all (no S3 emulator here); the kit image pulled from a throwaway local registry;
  the sidecar in system scope or rootful podman; a real machine.

## `SreBox.TunnelKitJoin`: the salmon-binary kit, kernel WireGuard (spec 7.11, feature `99a4efb0`)

In the experimental package, the `kit_join` directive of `salmon-tunnel`, applied **in the service's network
namespace** (a container on `--network container:SERVICE` with `NET_ADMIN`): `config kit-join --join J --key-file K
[--name N] [--iface I] [--listen-port P] | run up`. The other kit of spec 7.2, beside `rs/salmon-tunnel-kit`: the same
`join.json` and key-file contract, kernel WireGuard instead of userspace.
- **`join.json` is read in Haskell now** (`parseJoin`, the Rust reader's rules: every key required, unknown keys
  refused, `version` 1, a port a bare number or `{"port", "local_port"}` with nothing else, a tunnel port once, the
  address inside the subnet, every refusal collected). `JoinDoc`, `renderJoin`, `renderForward`, `forwardNote` and
  `isWireGuardKey` moved here from `SreBox.TunnelTurnup`, which re-exports them unchanged: `kit-issue`'s bytes are
  what they were (`TunnelTurnupSpec`'s byte-for-byte fixture cases still pass), and both fixtures now parse and render
  back byte for byte, so there is a Haskell reader of the contract, not only a writer. `config` reads `join.json` (no
  secret) into the directive; it never reads the key.
- **The graph**: the mesh host of `WireGuardMesh` from `kitHostSpec` (the address with the subnet's prefix, one link,
  the edge on `join.json`'s endpoint with allowed-ips the subnet as a network, the keepalive as given, `0` kept as `0`,
  `WG.followEndpoint` when the endpoint is a name), through the new `Mesh.hostOpWith`, which takes the key node from
  the caller: here `providedKey`, satisfied when the file holds a WireGuard key, failing `up` otherwise ("never makes
  one": a key made here is one the edge does not carry), `down` a no-op. `Mesh.hostOp` is `hostOpWith` with
  `WG.privateKey`, so every existing mesh host, spoke and edge has the graph it had (`WrapperOrderingSpec`'s new case
  pins that only the key node and its directory differ). Forwarding: a DNAT rule per tunnel port in `inet kit_IFACE`
  (prerouting, dstnat) to `127.0.0.1:L`; one accept per local port in the mesh's input chain (`ip saddr SUBNET ip daddr
  127.0.0.1 tcp dport L ct status dnat accept`) before its final drop; and `route_localnet` (`routeLocalnet`). Every
  package node's `down` is a no-op (`Edge.packagesKept`). `run down` removes the edge peer; the interface, the rules,
  `route_localnet` and the key stay (they go with the container's namespace). A directive with problems
  (`kitJoinProblems`: name, an interface name usable as a sysctl path, the port, an absolute key path, and the join
  document's own problems) is one node failing at `up`.
- **Found by the Layer 2 run, and how the kit deals with each:**
  - **AppArmor**: Ubuntu's profile for `/usr/bin/wg` is enforced inside an unconfined rootless container too
    (`/proc/self/attr/current` said `crun (unconfined)`), and `wg set wg-tun private-key /run/secrets/tunnel.key`
    failed with `fopen: Permission denied` (`/dev/stdin` too); the same key under `/etc/wireguard/` worked. The salmon
    kit's key must be mounted under `/etc/wireguard/` on such hosts, not at the Rust kit's `/run/secrets/`. Documented
    (module header, the key node's notes, spec 7.11), not refused: a host without the profile takes any path.
  - **`/proc/sys` is read-only** in a container joining another's network namespace (podman mounts it `ro`), so the
    kit cannot set `route_localnet`, and without it the edge's connection to a DNATed port timed out. `all = 1`
    satisfies the kernel (`IN_DEV_ORCONF`), and podman sets it at the namespace owner's creation: `--sysctl
    net.ipv4.conf.all.route_localnet=1` on the **service's** container. `routeLocalnet` writes
    `/proc/sys/net/ipv4/conf/IFACE/route_localnet` itself, is satisfied by either value, and fails `up` naming that flag.
  - **Bug, not fixed here (owner's call): `Sysctl.set` reports success when nothing was set.** The first version used
    it; `sysctl -w` (procps) printed `sysctl: setting key "net.ipv4.conf.wg-tun.route_localnet", ignoring: Read-only
    file system` on stderr, `... = 1` on stdout, and **exited 0**, so the node was `Done` and `route_localnet` stayed 0.
    `Sysctl.set` has no `check`, so nothing notices. Its callers are `WireGuardVpn.serverVpn` and a mesh router's
    `net.ipv4.ip_forward`: in a container with a read-only `/proc/sys` they report forwarding on while it is off. Making
    `up` read the value back and throw changes `run up` for those callers, so it was left as it is; the kit does not
    use it. **Since feature `1f6a4647`** `Sysctl.set` has a read-back `check` (`up` still does not throw): see
    "`Nodes/Sysctl.hs`" below.
- **Run (2026-12-13, the author's workstation, podman 5.7, kernel 7.0):** Layer 0, `Test.TunnelKitJoinSpec` (19
  cases: both fixtures parse and render back byte for byte, refusals collected as the Rust kit spells them, the mesh
  view, follow on a name only (an IPv4 or bracketed IPv6 literal is not followed), the subnet rendered as a network,
  the DNAT and accept rules in nft's listing words, the folded graph (the provided key and no `wg-write-pk`, the
  `route_localnet` node standing on the interface, the peer on the key, one root, no conflict, a follow node only for a
  name), the refused directive, the seed and its options, `config` reading `join.json` and not the key, refusing a
  bad one with every problem named, an unknown directive key refused, the key node on a temporary directory (missing,
  not a key, a key; no bytes in a reason; `down` keeps it), the `route_localnet` node under a temporary root); and
  `WrapperOrderingSpec`'s `hostOpWith` case in `salmon-ops-recipes`. **Layer 2**, `Test.TunnelKitJoinLayer2Spec`: a
  podman network of the test's own; an edge container (`localhost/salmon-tunnel-l2-edge:1`, `wg-tun` 10.77.0.1/24 by
  hand, the kit's public key as a `/32` peer); `nginx:alpine` unchanged with `--sysctl
  net.ipv4.conf.all.route_localnet=1`; the kit (same image, `--network container:` nginx, `NET_ADMIN`, the host build
  of `salmon-tunnel` bound read-only, its key made in it under `/etc/wireguard/`, `join.json` from `renderJoin` with
  8080 to 80 and 9000 to 9000). The real `config kit-join` and `run up`: handshake; the edge's `curl
  http://10.77.0.20:8080/` got nginx's page; port 80 straight through the tunnel timed out (dropped) and 9000 was
  refused (nothing behind it); a second `run up` skipped the nft rules and left the ruleset byte for byte; `run down`
  left no peer, the key in place, and nothing reachable. A second service and kit without the sysctl: `run up`
  failed naming `--sysctl net.ipv4.conf.all.route_localnet=1`; a `kit-join` naming a key that is not there failed
  ("never makes one") and made none. No output held either kit's private key. 14 s. Nothing left behind (containers
  and network removed by name). The whole experimental suite: 303 passing in 190 s (the ACME, microdns-serve and ssh
  image Layer 2 cases skipped, as named in their output; `Test.TunnelLayer2Spec` and `Test.TunnelHostSpokeSpec`'s
  `run up` case ran), through a local `cabal.perso.project`; `cabal build all` built; `cabal test salmon-ops-recipes`
  focused on the WireGuard, `inject`, Routes and TunnelSidecar groups: 133 passing.
- **Not run:** the kit under `run serve` (so `WG.followEndpoint` tending a name, which ran for host spokes, 7.10)
  and a name endpoint at all here (the edge was a literal): both ran since, `Test.TunnelKitJoinServeSpec` (below);
  an image of its own (the host build was bind-mounted into the
  tunnel's test image, which has `wireguard-tools`, `nftables` and `iproute2`; a real kit image must carry them and
  `salmon-tunnel`, whose glibc must match); a host without Ubuntu's `wg` AppArmor profile; the edge directive and
  `kit-issue` at the other end (the edge was made by hand, as in `Test.TunnelHostSpokeSpec`) and a service listening on
  loopback only (nginx listens on all addresses here): both ran since, `Test.TunnelKitJoinEdgeSpec` (below); Docker;
  IPv6 inside the tunnel (neither kit has it).

## `Test.TunnelKitJoinServeSpec`: the kernel kit under `run serve`, following the edge's name (spec 7.14, feature `fe1bc2f7`)

Test-only, in the experimental package's suite: nothing renders differently (`SreBox.TunnelKitJoin` is unchanged, so
every directive, `join.json`, note and document is byte for byte what it was). It runs the kit as spec 7.11 documents
a kit container, which nothing had run: the container's own command is `salmon-tunnel config kit-join --join
/run/tunnel/join.json --key-file /etc/wireguard/tunnel.key --name blog > /run/kit.json && exec salmon-tunnel run serve
--up-directive /run/kit.json --listen /run/kit.sock`. `--listen` matters: without it the loop's only producer is
stdin, and a detached container's stdin is `/dev/null`, whose end ends the loop.
- **Set-up**: a podman network of the test's own with aardvark-dns on; edges A and B (`localhost/salmon-tunnel-l2-edge:1`
  with `sleep`, one WireGuard key between them, `wg-tun` 10.77.0.1/24 by hand, the kit's public key as a `/32` peer),
  A carrying the alias `edge.l2.test`; `nginx:alpine` unchanged with `--sysctl net.ipv4.conf.all.route_localnet=1`;
  the kit (same image, `--network container:` nginx, `NET_ADMIN`, the host build of `salmon-tunnel` bound read-only).
  `join.json` (from `renderJoin`, endpoint `edge.l2.test:51820`, 8080 to 80) and the key are files in a 0700 temporary
  directory of the test's, bind-mounted read-only; the key was made by `wg genkey` in A's container and carried in
  the test's memory, never printed. The AppArmor constraint of 7.11 held: the key mounted at `/etc/wireguard/` was
  read by `wg`. The kit's DNS queries are counted by an nft counter in the service's namespace.
- **Run (2026-12-13, the author's workstation, podman 5.7, kernel 7.0):** applied and handshook with A at once, A
  got nginx's page through the tunnel; 0 DNS queries in 60 s fresh; stale about 140 s after A's interface went;
  4 queries in 125 s stale with the name on A, kept on A; the alias moved to B (A and B disconnected, B reconnected
  with the alias), the loop moved the endpoint 39 s later, handshake with B, B got nginx's page through the tunnel;
  65 s later still on B, one peer, `run serve` still running; no byte of the kit's key in `/run/kit.json`, the serve
  log or `podman logs`; a `Done` line for the follow node in the serve log. 372 s, the case alone. Nothing left
  behind (containers, network and the temporary directory removed by name).
- **Not run:** a kit image of its own; the real edge directive and `kit-issue` at the other end (the edges are made by
  hand); a record served by a real provider's DNS (aardvark-dns stands for it); a loopback-only service; Docker;
  IPv6 inside the tunnel; the kit restarted under the loop (a `serve` restart re-reads `join.json` only through the
  container's command, so a rotated `join.json` needs the container restarted, as for the Rust kit).

## `Test.TunnelKitJoinEdgeSpec`: the kernel kit against the real edge directive and `kit-issue` (feature `c18c9e10`)

Part 8 of the join kit follow-ups, test-only, in the experimental package's suite: nothing renders differently (no
source module changed, so every directive, `join.json`, note and document is byte for byte what it was; the existing
fixture and golden cases still pass). The kernel kit had only met edges made by hand (`Test.TunnelKitJoinLayer2Spec`,
`Test.TunnelKitJoinServeSpec`), and the real edge had only met the Rust kit (`Test.TunnelLayer2Spec`).
- **Layer 0** (2 cases, an edge on its address and one with `edge.endpoint_name`): for one turnup file, the edge's
  view of the mesh (`Edge.edgeHost` of `edgeSpecOf`) and the kernel kit's (`kitHostSpec` of the `join.json` that
  `joinDocOf` renders, read back by `parseJoin`) agree: `join.json` renders back byte for byte and its `kit_join`
  has no problem; each side's peer is the other's key; the kit dials the edge's listener (the name when the file
  names it, and follows only then); the edge's allowed-ips for the kit is the kit's `/32`, the kit's allowed-ips
  hold the edge's address, both take the subnet's prefix; the edge does not dial the kit; the one port the edge
  dials (8080) is the tunnel port the kit forwards (to 80); `endpoint_name` leaves the edge directive's JSON as it was.
- **Layer 2**, rootless podman, a network of the test's own, nothing on a host port: the edge
  (`localhost/salmon-tunnel-l2-edge:1` booted with systemd, `NET_ADMIN`) runs the real `salmon-tunnel run up` of
  `edgeSpecOf` on the turnup file, with pebble 2.9.0 and the directory shim (`Test.TunnelLayer2Spec.startAcme`) and
  microdns bind-mounted where the upload puts it; `kit-issue` runs on a `--network none` control container; the
  service is `nginx:alpine` whose only server is `listen 127.0.0.1:80`, created with `--sysctl
  net.ipv4.conf.all.route_localnet=1`; the kit is the same image on `--network container:` the service with
  `NET_ADMIN`, `kit-issue`'s `join.json` and `private.key` bound read-only (the key at `/etc/wireguard/tunnel.key`),
  `config kit-join ... | run up` through `podman exec`.
- **Run (2026-12-13, the author's workstation, podman 5.7, kernel 7.0), passing in 22 s (27 s with set-up)**: the
  edge with no spoke (wildcard from pebble); `kit-issue`'s `join.json` parsed by the Haskell reader and rendered back
  byte for byte, naming the edge's address and key; the edge with the kit as its one peer; nginx listening on
  `127.0.0.1:80` alone (`netstat`) and port 80 refused from the network; the kit's `run up`, a handshake, the kit's
  one peer the edge's key; **a client resolved `blog.tun.example.test` through microdns and got the page over TLS
  (pebble's chain its only trust) through the edge's nginx, the tunnel and the kit's DNAT to the loopback-only
  service**; the service's port 80 dialled through the tunnel from the edge timed out (dropped); a second `run up`
  left the nft ruleset as it was and skipped the rules; `run down` left the kit no peer and the page stopped; `run up`
  brought it back. No byte of the kit's private key in `kit-issue`'s output, the four kit runs or the kit's directive.
  Nothing left behind (containers, network and the temporary directory removed by exact name). microdns `97d6c41`
  built in a scratch directory of the worktree. The whole experimental suite: 327 passing in 1224 s, through a local
  `cabal.perso.project` (skipped, as named in their output: `Test.TunnelLayer2Spec`, no `salmon-tunnel-kit` binary, and
  the two ssh-image cases, no `localhost/salmon-tunnel-l2-ssh:1`); `cabal build all` built.
- **Not run:** the kit under `run serve` against the real edge (7.14 ran it against hand-made edges) and a revoke
  (the edge directive without the peer) with the kernel kit: both ran since, `Test.TunnelKitJoinEdgeServeSpec`
  (below); the edge's `run serve` tending the kit's peer; a kit
  image of its own (decided in `specs/publishing-images.md`: only the Rust kit is published; the host build is
  bind-mounted in the test image); IPv6 inside the tunnel (neither kit has it); `compose.yaml` under a compose tool;
  Docker; a real machine.

## `Test.TunnelKitJoinEdgeServeSpec`: the kernel kit under `run serve` against the real edge, a revoke and a re-admission (feature `279795d9`)

Part 9 of the join kit follow-ups, test-only: no source module changed, so every directive, `join.json`, note and
document is byte for byte what it was. It reuses `Test.TunnelKitJoinEdgeSpec`'s set-up, which now exports its
helpers and takes `acquireWith PREFIX ALIAS` (the container prefix, and a podman network alias for the edge; that
spec's own case passes `"kje"` and no alias, so it runs as before).
- **Layer 2**, rootless podman, the same shape as `Test.TunnelKitJoinEdgeSpec` (the real edge directive with
  microdns, pebble's wildcard and nginx; `kit-issue` on a `--network none` control container; `nginx:alpine` on
  `127.0.0.1:80` only), except: the turnup file sets **`edge.endpoint_name`** (`edge.l2.test`, the edge's network
  alias), so `join.json` dials the name and the kit's directive carries the follow node; and the kit container's
  **own command** is spec 7.11's `config kit-join ... > /run/kit.json && exec salmon-tunnel run serve
  --up-directive /run/kit.json --listen /run/kit.sock`, stdin `/dev/null`, nothing typed into it.
- **Run (2026-12-13, the author's workstation, podman 5.7, kernel 7.0), passing in 213 s**: the loop applied the
  directive (the edge as the kit's one peer, on the address the name gives) and handshook within 6 s of the
  container's start; **a client got the loopback-only page over TLS** through the edge's nginx and the kit;
  **revoke**: the edge directive without the peer left the edge no peer, the page went, the edge could not reach the
  kit's `10.77.0.20:8080`; the kit's session went stale 137 s later, and a further 65 s on the kit's `run serve` was
  still running, the edge still its one peer on the same endpoint (the kit cannot tell a revoke from an outage, and
  does not try to), no page; **re-admission**: the edge directive with the peer again, and the kit handshook 1 s
  later with nothing done on its side (its keepalive is 25 s, so the 1 s is partly luck of timing: a stale session
  retries its handshake on the next keepalive), the page came back. The serve log: 76 lines, no `Failed` line. No
  byte of the kit's private key in `kit-issue`'s output, the directive, the serve log or the container's output.
  `Test.TunnelKitJoinEdgeSpec`'s Layer 0 and Layer 2 cases passed again in the same run (22 s). Containers, network
  and temporary directory removed by exact name. microdns `97d6c41`, built from a clean checkout in a scratch
  directory.
- **Not run:** the edge's `run serve` tending the kit's peer (the edge ran `run up` each time); a `kit-rotate` with
  the kernel kit; the name moving with the real edge (7.14 moved it between hand-made edges); a kit image of its own;
  Docker; a real machine; IPv6 inside the tunnel and `compose.yaml` under a compose tool (both left for the owner,
  spec 7.19).

## `Test.TunnelLayer2Spec`: the tunnel end to end under rootless podman (F12)

`specs/self-hosted-tunnel.md` section 10's Layer 2 test, first slice, in the experimental package's suite. One
podman network of the test's own; every container has its own network namespace; nothing binds a host port and
nothing touches the host's WireGuard, nginx, routes or nftables. It never pulls, and builds only the kit's stand-in
image (below, from the local edge image, `--pull=never`): without `podman`,
`openssl`, the images or the binaries it prints `SKIPPED` and passes.

- **Edge**: `localhost/salmon-tunnel-l2-edge:1`, built from `test/tunnel-l2/Containerfile` (Ubuntu 26.04 with systemd,
  `wireguard`, `nftables`, `iproute2`, `procps`, `nginx`, `openssl`, `curl`, `bind9-dnsutils`), booted with `/sbin/init`
  and `--cap-add NET_ADMIN` (in the container's user namespace). Ubuntu and not Debian because `salmon-tunnel`,
  microdns and the kit are built on the host and bind-mounted, and GHC's binaries need the host's glibc (2.43;
  trixie has 2.41). The real `salmon-tunnel run up` of the real `edge` directive runs there (`podman exec -i`), every
  package already installed, so no `apt-get` runs. The directive is `edgeSpecOf` on the turnup file and the kit's
  public key: what the turnup's edge call builds, without the ssh upload.
- **CA**: pebble 2.9.0 with `-dnsserver EDGE:53` (microdns). `acme-not-a-joke-0.2`'s directory needed
  `Test.AcmeMicrodnsSpec`'s shim; here an `nginx:alpine` container serves pebble's directory (with the meta fields
  added until acme-not-a-joke 0.3, unchanged since), as `https://acmeshim/`, with a certificate from a throwaway CA. The edge trusts that CA and pebble's minica
  (`update-ca-certificates`); the client trusts pebble's root and intermediate only.
- **Control machine**: `salmon-tunnel config kit-issue ... ; salmon-tunnel run up` in a throwaway container of the same
  image (`--network none`, it needs `wg`) on the bind-mounted turnup file; `kits_dir/edge.pub` is written by the test
  from `wg show wg-tun public-key` (the turnup reads it over ssh).
- **Spoke**: `nginx:alpine` unchanged, serving a page with a fresh token; the Rust kit as a sidecar (`--network
  container:`, `--cap-drop all --read-only`) with `kit-issue`'s `join.json` and `private.key` bound read-only.
- **Client**: a fresh container per request: `dig @EDGE blog.tun.example.test`, then `curl --cacert pebble-chain
  --resolve blog...:443:EDGE https://blog.tun.example.test/`.

**What ran (2026-12-12, the author's workstation, Ubuntu 26.04, podman 5.7, kernel 7.0)**, all passing, the whole
experimental suite (159 tests, the ACME Layer 2 cases of F2 included; `SALMON_TEST_MICRODNS` = microdns `97d6c41`, `SALMON_TEST_TUNNEL_KIT` = `cargo build
--release -p salmon-tunnel-kit`; `salmon-tunnel` from the PATH, which the test suite's `build-tool-depends` sets), twice, and
the case alone twice; `salmon-ops-recipes`'s suite (3040, `NginxEdgeSpec`'s new golden included) failed only the known
`SystemdJobSpec` generator case:

1. The edge with no spoke: the interface, the prune, the nft rule (its listed form matched, so a second pass leaves
   it), the port-53 check (nothing else on 53 in the container), microdns under systemd with the edge-made secret and
   certificate, the wildcard `*.tun.example.test` ordered from pebble through `postTxtLoopback` (so microdns's `tls`
   listener and the certificate pin work), nginx under systemd. The certificate's SAN and issuer are checked.
2. `kit-issue` in the control container: `private.key` 45 bytes and 0600, `join.json` naming the edge's endpoint and
   key, no private-key byte in what it printed.
3. The edge with the kit as a spoke: its key is the interface's one peer.
4. The kit's handshake with **kernel WireGuard** (the edge's `wg-tun`) and a request through it: the client resolved
   `blog.tun.example.test` to the edge through microdns and got the page over TLS verified against pebble's root;
   an unknown name answered 404; the kit's log holds no key byte.
5. The same directive again: exit 0, the page still served.
6. **Revoke**, the edge directive of the file without the peer under a plain `run up`: no peer left on the
   interface, no answer for the name from microdns, 404 for it from nginx.

Restarts per pass, as the test prints them: each of the four passes restarted `salmon-microdns.service` and
`nginx.service` once. Passes 1, 2 and 4 are changes; pass 3 is the unchanged directive restarting both because their
unit files' watch lines lag one pass (`SreBox.TunnelEdge`, restart guards).

**Found and fixed on the way:** `Debian.nft` installed `netfilter`, a package neither Debian nor Ubuntu has (now
`nftables`; `apt-get install netfilter` failed and blocked every nft node, after an `apt-get update` the edge did not
need); `Nginx.Edge`'s `access_log /dev/stdout` (above); the binary's closed descriptor 0 that left `kit-issue` with an
empty key (`CommandLine.stdinOnDevNull`, conventions); `kitPrivateKey` now also refuses an empty file after `wg genkey`
(which exits 0 when it cannot write); the edge's restart guards.

**Found, not fixed (a decision each):**

- **AppArmor confines `wg` to `/etc/wireguard`.** Ubuntu 26.04 ships an enforced `wg` profile (`/etc/apparmor.d/wg`)
  allowing files under `/etc/wireguard/` only; it attaches to `/usr/bin/wg` even in an unconfined container. `wg set
  IFACE private-key PATH` failed with `fopen: Permission denied` for the edge's default
  `/var/lib/salmon-tunnel/NAME/wireguard/private.key`, and would for any `WG` server node whose key is elsewhere on such
  a host. The test sets `state_dir` under `/etc/wireguard`. Moving the edge's (or `WireGuardMesh`'s) default key path
  changes what existing declarations render. `wg genkey`/`wg pubkey` on inherited descriptors are not affected.
  `Nodes/AppArmor.hs` (`localOverride`, below) now gives a declaration a way to allow the key path instead.
  **Fixed for the edge (card 3494b183)**, see "`SreBox.TunnelEdge`", "AppArmor's `wg` profile"; not for
  `WireGuardMesh` spokes or other `WG.server` callers.
- **`Systemd.systemdServiceWatching*` misses changes**, the two reasons in `SreBox.TunnelEdge`'s restart guards: a
  sibling's `daemon-reload` clears `NeedDaemonReload`, and the watch line lags the watched files by one pass. Every
  caller with two services in one graph, or a watched file written in the same pass, is exposed; the edge works
  around both. Since feature `29f32ee1`, `Systemd.systemdServiceWatchingFresh` is the opt-in fix (see Systemd);
  no caller is moved yet.
- `Debian.wg` installs `wireguard`, which on Debian trixie pulled a kernel image (`linux-image-rt-amd64`) into the
  first draft of the image; Ubuntu's `wireguard` does not.
- Loading the `wireguard` module: the first `ip link add ... type wireguard` in a rootless container loaded it on the
  host (it was not loaded before this work).

**F10 steps (2026-12-12), between the second pass and the revoke**, passing alone and with the whole suite. The edge
now has a fixed address on the test network (`--ip`, `.200` of the network's /24): a restarted container got a new
address otherwise (seen: `.2`, then `.105`), and the zone and `join.json` carry it.

7. The serve unit is active and enabled after the passes (each pass that changed something restarted it: `edge-0` and
   `edge-1` list `salmon-tunnel-tun.service` among their restarts).
8. `ip link del wg-tun`: the loop re-created it with its key, port and peer in 6 s, and the page came back through it.
   Before `serverChecked` the interface came back keyless on a random port and the page never did.
   8b. (Feature `133a1b15`, 2026-12-18, the whole case passing alone in 609 s on the author's workstation, podman 5.7,
   kernel 7.0, `salmon-tunnel` built from the branch.) `nft delete table inet tunnel_tun` under the loop: the table
   (marked again), its `microdns-web` chain and the web-port drop were back in 2 s, from the table's and the chain's
   new checks. The rest of the case, run down (steps 13 and 14) included, passed unchanged.
9. `podman restart` of the edge (systemd halts and boots again, the container's layer kept): the unit started the
   loop, which had `wg-tun` and its peer back before the test looked (0 s after `is-system-running`); the nft drop of
   microdns's web port was listed again; the page came back once the kit handshook again.
10. Renewal: `wildcard.pem` replaced by a one-day certificate on the same key; the loop's ACME check (expiring within
    a day) ordered a new one from pebble in 7 s, and nginx served the new serial 4 s later (`openssl s_client` from a
    client container), with the page over it.
11. The revoke as before, plus: 20 s later the interface still has no peer (the loop was restarted on the new
    directive) and the unit is active.

With the loop running, the unchanged pass (`edge-2`) restarted nothing: before F10 it restarted microdns and nginx
because of the watch line's lag; here the loop had already made that restart between the passes.

**`kit-rotate` and the edge's `run down` (feature `4f965d58`, 2026-12-12)**, between the renewal and the revoke, which
is now step 15. Run on the author's workstation (podman 5.7, kernel 7.0), microdns `97d6c41` built from its repository
into a temporary directory, the kit from `cargo build --release`:

11. `config kit-rotate --file F --peer blog | run up` in the control container: `private.key`/`public.key` moved to
    `*.STAMP` (one stamp for both; the aside private key is the one `kit-issue` made), a new pair (45 bytes, 0600,
    another key), `join.json` unchanged, no private-key byte (old or new) in the output. The same directive run again
    moved nothing (same files, same new key).
12. The edge directive on the new key: the new key is the interface's one peer, the old one pruned; the kit still
    running on the old key is cut off (nginx 502); started again on the new key (a new container: the bind holds the
    old inode) the page came back at once; no key byte in its log.
13. `run down` of the installing edge directive (the rotated peer still in it), exit 0: no peer on the interface, the
    serve unit stopped and its file gone, nginx's route table gone, microdns and nginx inactive, microdns not
    answering, no page; `wireguard/private.key` and `acme/account/account.jwk` byte for byte what they were (`cmp`
    against copies inside the container; nothing leaves it). Left in the state directory: those two, microdns's
    `hmac.secret`, the renamed-aside `key.STAMP`/`csr.STAMP` under `microdns/` and `acme/`, `acme/cert.STAMP`. Left
    outside it: `wg-tun` (no peer) and the nft chain `microdns-web` (neither has a `down`, below). **Since feature
    `fbe643eb`** both go (`TunnelEdge.tunnelTeardown`, below), and the step asserts it.
14. `run up` of the same directive again: the edge's public key is the one before `run down`, the account file is
    unchanged, a new wildcard was ordered from pebble, the serve unit is active, and the kit, **not restarted**, carried
    the page again 194 s after the pass (its own handshake retry; a restart would have been immediate).

Passing alone (547 s), and in the whole experimental suite (211 tests, the ACME Layer 2 cases running, none skipped); the kit came back 194 s after step 14 both times.

**The interface and table teardown (feature `fbe643eb`, 2026-12-12)**, the author's workstation (podman 5.7, kernel
7.0), microdns `97d6c41` and the kit from `cargo build --release`, the case alone, passing (410 s; a first attempt
failed at step 1's ACME order with an HTTP exception from the client and passed unchanged on the rerun, not
investigated). Step 13 now asserts, before the `run down`, that `wg-tun`'s `ifalias` and `tunnel_tun`'s comment are
`salmon:tunnel:tun` (the interface was re-created by the loop in steps 8 and 9, so the tending path marks it too),
and after it that both are gone (it ran with no `Failed`, no `Blocked`). Then a second `run down` of the same
directive: exit 0, nothing failed. Then `ip link add wg-tun type wireguard` and `nft add table inet tunnel_tun` by
hand and a third `run down`: exit 0, both left, and its output holds the two `TeardownLeft` lines; the test deletes
them by name. Step 14 (the `run up` after) asserts both are marked again; the untouched kit carried the page again
110 s after it.
Then the whole experimental suite, 243 tests, passing (the tunnel and ACME Layer 2 cases running); `salmon-ops-recipes`'s
suite without `/containers and VMs/`, 3076, failed only the known `SystemdJobSpec` generator case.

**Found by that run and fixed** (all in `SreBox.TunnelEdge`, Layer 0 cases added in `Test.TunnelEdgeSpec` "run down
keeps"):

- **The edge's `run down` ran `apt-get remove` on every package it declares** (`systemd`, `iproute2`, `openssl`,
  `nftables`, `wireguard`, `nginx`): `Debian.deb`'s `down`. It failed only because apt asks for confirmation (and
  refuses `systemd` as protected), and the failures blocked the rest of the teardown. `packagesKept` (since feature
  `cb9ccf13` an alias of `Debian.Package.packagesKept`, see "What `run down` does to packages") now makes every
  package node's `down` a no-op over the whole edge graph, the serve layer included (which declares `systemd` itself);
  the root's notes carry `edgePackagesNote`. Only `down` changes on the package nodes, so their representatives do
  not; the root's does (a note).
- **`serve/` refused its `down`**: the stopped loop leaves `serve.sock`. `tunnel-edge-serve-binary`'s `down` removes it
  after the copy (its notes name the socket).
- **`microdns/` refused its `down`**: nothing removes `hmac.secret` or `cert.pem` (no `down`), and the retained key and
  CSR directories are renamed aside inside it. `keptOnDown` now keeps that directory too, with `microdnsDirNote`
  (`keptRefs` and `edgeKeptNote` are unchanged). The module notes above said microdns's secret and certificate are
  renamed aside; they are not, they stay in place.
- **After `run down`, `run up` failed at the ACME order** (`cannot verify CertificateVerify`): microdns's self-signed
  certificate (`Certificates.selfSign`, check = expiry only, no `down`) survived while its key was renamed aside and
  regenerated, so microdns served a mismatched pair and the pinned loopback TLS call failed. `keptOnDown` gives that
  one node a `down` removing `cert.pem` (public), with `microdnsCertNote`; the next `run up` signs for the new key.
  `selfSign` itself still does not compare the certificate with its key (every caller with a retained key directory
  has the same trap after a `down`); not changed there, since adding a check changes every caller's `run up`.

**Found, not fixed (a decision each):**

- `run down` leaves the interface `wg-tun` (with its private key, listening, no peer) and the nft table
  `tunnel_tun` with its `microdns-web` drop: `WG.iface`, `WG.server` and `Nft.rule` have no `down`, as
  `specs/wireguard-mesh.md` section 2 says. Spec 5.2 asks only for the peers, which go. Whether the edge should delete
  its interface and table on `run down` (an edge-local `down`, like `serverChecked`) is the owner's call.
  **Decided (escalation `3ca836a5`, option B) and done in feature `fbe643eb`**: see "`SreBox.TunnelEdge`", "What
  `run down` deletes last". The mesh's own table `mesh_wg-tun` (its input chain on the interface) still has no
  `down` and stays; it matches nothing once the interface is gone. Not decided.
- The serve unit's `multi-user.target.wants` link is left dangling (known, "`SreBox.TunnelEdge`"). **Fixed** by
  feature `c4633739` (`Systemd.disablingOnDown`), Layer 0 for the edge, Layer 2 against a user manager; this test was not rerun.
  Since feature `1760ba6f` it is every authored service's default `down` (see the Systemd notes).

**The spoke as `SreBox.TunnelSidecar`'s quadlets under user systemd (feature `bae678ad`, 2026-12-12).** Where
podman's user generator and a `systemd --user` manager are there (else said loudly, `F12 SIDECAR NOT AS A QUADLET`,
and the plain `podman run` pair above), steps 4 and 12 and a new last step drive the recipe in-process through
`UpDown.upTree`/`downTree`: the service an unchanged `nginx:alpine` quadlet (user scope, `~/.config/containers/systemd`,
`Network=` the test's network, the page bound read-only, no `WantedBy`), the kit `TunnelSidecar.tunnelSidecar`'s own
quadlet, unamended, on `kit-issue`'s `join.json` and `private.key`. Its image is a stand-in for
`rs/salmon-tunnel-kit/docker/Dockerfile`'s (whose musl build is not run): `FROM` the edge image (the glibc the host-built
kit needs), the kit copied in as the entrypoint, built by the test as `localhost/salmon-f12-kit-SUFFIX:1` and removed
with the rest. Release stops both units, removes both quadlet files, reloads, resets them, removes the quadlet
directory's watch key only if the test made it and the directories it created if empty. Asserted and passing (the case
alone, 412 s; the whole experimental suite, 223 tests, none skipped, the ACME Layer 2 cases running), on the author's workstation (podman 5.7, kernel 7.0, microdns
`97d6c41` built into a temporary directory, the kit from `cargo build --release`):

- 4: the first pass fails nowhere and blocks nothing, both units active, the kit's container the one the test reads logs from,
  no key byte in the kit's quadlet file; a second pass applies nothing (the quadlet directory aside) and restarts
  neither unit (`InvocationID` and container id). The page then came through the tunnel as before.
- 12: after `kit-rotate` and the edge on the new key (the old kit cut off), one pass of the same graph applies exactly
  the kit's quadlet node: the rotated key is a watched file, so a changed quadlet; the kit's unit restarted, the
  service's not. The pass after that applies nothing. The page came back 0 s after that pass. This is the first time
  a tunnel was dialled through the recipe, and the keyed watch's restart on a rotated key carried real traffic.
- 14 (the edge's `run down` and `run up`): the quadlet kit, not restarted, carried the page again 113 s after the pass.
- 16, after the revoke: the graph's `run down` fails nowhere; both quadlet files, containers and units go
  (`LoadState=not-found`); the kit's key stays (not the recipe's).

No defect found by it. Not run with it: the kit's hardening (run since, below), system scope, a pull of the kit's
image, a reboot of the spoke's host.

**The blog route remapped (feature `e97a75b0`, 2026-12-12).** The blog peer's route is now `"port": 8080,
"local_port": 80`: `kit-issue` writes `{"port": 8080, "local_port": 80}` into `join.json` (asserted), the edge's
route table dials `10.77.0.20:8080` (asserted on `routes.conf`), and the kit forwards it to nginx's `127.0.0.1:80`.
So the same-port path is no longer what this test carries; the kit's own `tests/podman.rs` still runs it under
podman. Run: this case alone (`-p kit-rotate`, which also picks three Layer 0 cases), 4 passing, the Layer 2 case in
647 s, on the real kit image rebuilt from this branch (`SALMON_TEST_TUNNEL_KIT_IMAGE=localhost/salmon-tunnel-kit`),
the quadlet spoke hardened under user systemd, microdns `97d6c41` built into a temporary directory: every step
passed, the page through the remapped route, back 0 s after the rotation's restart and 111 s after the edge's
`run down`/`run up`; no container, network or quadlet file left behind.

**The real kit image instead of the stand-in (feature `950468e5`, 2026-12-12).** The test now takes the kit as
`Kit`: the image `SALMON_TEST_TUNNEL_KIT_IMAGE` names (it must be local, else the case is skipped with the build
command), else `localhost/salmon-tunnel-kit` if it is local (`podman build -f salmon-tunnel-kit/docker/Dockerfile -t
localhost/salmon-tunnel-kit rs/`; it says `F12 kit: the image ...`), else the host-built binary in the stand-in, said
loudly (`F12 KIT IMAGE IS A STAND-IN`). The quadlet spoke and the plain `podman run` pair both use the image's own
entrypoint; the test never builds, pulls or removes the real image (only its own stand-in). Run here with the image
built from `docker/Dockerfile` (rustc 1.100.1, musl, 1.4 MB): the whole experimental suite, 224 tests, passed, the
Layer 2 case in 464 s with every step above unchanged and passing on the real image: the first pass and the second
applying nothing, the page through the tunnel, `kit-rotate` picked up by the keyed watch (page back 0 s after the
kit's restart), the edge's `run down`/`run up` (page back after 113 s, the kit not restarted), the revoke and the
spoke's `run down`. The `F12 kit:` line was added after that run (only its build was checked); the run's choice of
the image is from the absence of the stand-in's line and its build.

**A host spoke beside the kit (14b, feature `1a9eb5d5`, 2026-12-13).** Between the edge's `run up` after `run down`
(14) and the revoke (15). A container `salmon-f12-host-SUFFIX` of the edge image, `--entrypoint sleep`, `--cap-add
NET_ADMIN` in its own user and network namespaces, on the test network; `salmon-tunnel` and the file's `hosts_dir`
bound read-only. The host makes its own key (`wg genkey` at the path its document names: the mesh's key path is the
edge's state directory, `/etc/wireguard/salmon-tunnel-tun/wireguard/private.key`, so under `/etc/wireguard` for
AppArmor) and only its public half leaves the container, into a third turnup file: the kit `blog` and the host peer
`nas` (`10.77.0.30`, route `nas` on 2342), with `hosts_signing_key` (an Ed25519 pair made in the test process by
`Signature.generateKeyPair`/`writeKeyPair`, what `salmon-fleet keygen` calls; the host gets the `.pub` by `podman cp`).
Then:

- the turnup's own `hostDocumentFile` node, run in the test process by `UpDown.upTree` on the loaded file (the node
  `run up` holds; the turnup's edge call is not used, the edge directive goes to the edge as in the other steps):
  `hosts_dir/nas.json` verifies for `nas` under the public half and not for another label, names the edge's key and
  `EDGE:51820`, holds no byte of the host's private key nor the JWK's `d`; a second pass applies nothing;
- the edge on `edgeSpecOf` of that file: the kit's and the host's keys are the interface's two peers;
- on the host, nginx on 2342 (the route) and 2343 (not in the policy) serving a fresh token, then `salmon-tunnel run
  serve --follow /srv/hosts --label nas --follow-key nas=/root/hosts.pub --follow-base 5 --listen SOCK` (stdin
  `/dev/null`: `--listen` keeps the loop alive, as the edge's unit does). It applied the document (`follow: nas ...
  1 seed(s) up`) before the first probe (`wg-tun` with the edge as its one peer, on the key the host made; the
  `mesh_wg-tun` table admitting 2342), and the client got the host's page over TLS through the edge at once,
  and the kit's page beside it. From the edge, `curl 10.77.0.30:2342` answered over the tunnel and `:2343` timed out
  (the mesh chain's drop);
- `nas.json` replaced (beside, then renamed) by the same inner document signed for `nas` by another key: the host
  logged `follow: refusing the document for nas` 5 s later, kept its interface and peer, and the page was still
  served. The turnup's node then saw the file not verify, rewrote it (one node applied), and it verifies again to the
  same inner document;
- the host's serve log holds no byte of its private key.

The revoke (the empty file) now also asserts the host's name is gone from the zone and its route answers 404.
Run: this case alone (`-p kit-rotate`, 4 passing, the Layer 2 case in 601 s), on the author's workstation (podman 5.7,
kernel 7.0), microdns `97d6c41` built into a temporary directory, the kit from `cargo build --release` in the stand-in
image (no `localhost/salmon-tunnel-kit` here), the quadlet spoke under user systemd; no container, network, image or
quadlet file of the test left behind. Then the whole experimental suite, 262 passing, none skipped (this case in
601 s, `Test.TunnelHostSpokeSpec` in 148 s, the ACME Layer 2 cases running); `cabal build all` built. **Not run:** the host under systemd or as a unit (`run serve` was started by
`podman exec -d`; **run since**, without an edge, by feature `777d5dc5`: "`SreBox.TunnelHost`"); the host's own `run down` (run since, there) or a peer dropped from its document under `serve`; `edge.endpoint_name`
with a host (the follow node: `Test.TunnelHostSpokeSpec`, under `run up`); a registry other than a directory; the
turnup's whole `run up` (its ssh edge call); ssh delivery of a host's document (not built); system scope.

**The kit hardened (feature `34dfc83e`, 2026-12-12).** The quadlet spoke's kit is now the recipe's with
`sidecarHardened = True` (`DropCapability=ALL`, `ReadOnly=true`, `NoNewPrivileges=true`); the unhardened default ran
in the runs above. After the first pass (step 4) and after the kit's restart on the rotated key (step 12),
`assertConfined` reads the running kit's process from the host: `CapInh`/`CapPrm`/`CapEff`/`CapBnd`/`CapAmb` all
zero and `NoNewPrivs: 1` in `/proc/PID/status`, its root mounted `ro` in `/proc/PID/mountinfo`; podman recorded
`caps=[] ro=true opts=[no-new-privileges]`. Run on the author's workstation (podman 5.7, kernel 7.0) with the real kit
image built from `docker/Dockerfile` under a tag of this run's own (`localhost/salmon-tunnel-kit-hardening:1`, through
`SALMON_TEST_TUNNEL_KIT_IMAGE`; never pushed, removed afterwards with the `rust:1-alpine` it pulled) and microdns
`97d6c41` built into a temporary directory: the whole experimental suite, 237 tests, passed, none skipped, the Layer 2
case in 405 s with every step unchanged and passing hardened: the page through the tunnel, the second pass applying
nothing, `kit-rotate` picked up by the keyed watch (page back 0 s after the kit's restart), the edge's `run down`/`run
up` (page back after 113 s, the kit not restarted), the revoke and the spoke's `run down`. No defect found. The plain
`podman run` fallback (no user generator) is unchanged (`--cap-drop all --read-only`, without no-new-privileges).
Since feature `5461e77d` hardening is the recipe's default and `spokeGraph` no longer sets the field: the kit's
`Quadlet.Container` is equal to the one that ran above, so this case was not rerun for that change (its build and the
rest of the experimental suite were).

**Renewal that comes due by time (feature `5527f284`, 2026-12-12).** Step 10 forced the loop's renewal with a forged
one-day certificate; nothing showed that a certificate which is *not* due becomes due on its own and is renewed
unaided. Now step 10's order goes to a **second pebble** (`salmon-f12-pebble-short-SUFFIX`, alias `pebble-short` on
the test's network, its listener certificate from the shim's throwaway CA, its default profile's `validityPeriod`
a day and 180 s; started in step 10, removed by name with the rest): the test points the shim's directory at it,
runs the unchanged edge directive once (`edge-short-account`: `Acme.acmeAccount` has no check, so the pass registers
the edge's account there; it restarted nothing), forges the one-day certificate as before, and puts the shim back on
the first pebble as soon as the renewed file is seen. Step 10's page check trusts both pebbles' chains. Then
**10b**, with nothing touched: the short certificate's validity is 86 579 s (a day and 179 s), it is not due when
read (`-checkend 86400` fails only once it expires within a day), it stays in place until 15 s or less before it came due
(polled with the edge's clock beside the serial), the loop's `acme-challenge` check flips by itself and the loop
orders from the first pebble, and nginx serves the new serial; the page then verifies against the first pebble's
chain alone, so the steps after it run on the state they had before. Passing alone (588 s) and in the whole experimental suite (237 tests, none skipped, the ACME Layer 2 cases running; the case 589 s). Seen, both times identically: due 179 s after
the short certificate's issue, the new one issued (its notBefore) 7 s after it came due, seen 9 s after, served at
once. Pebble does not backdate notBefore, so that 7 s is the loop's check interval plus the order. Run on the
author's workstation (podman 5.7, kernel 7.0, pebble 2.9.0, microdns `97d6c41` built into a temporary directory, the
kit host-built by `cargo build --release` in the stand-in image). No defect found; nothing outside the test changed.
**Not run:** a renewal by time against Let's Encrypt (its 90-day certificates came due on day 89 under the then
hard-coded one-day `checkend`; since feature `291943db` on day 76, the 14-day default), a renewal window other than
one day (the window is a parameter since feature `291943db`, but this test sets one day, `acme.renew_days: 1`), and
the edge being down when its certificate comes due.

**The renewal window made a parameter (feature `291943db`, 2026-12-13).** The turnup file here now sets
`"renew_days": 1` (the default became 14 days, under which 10b's short certificate would be due as soon as it is
issued), and step 9 asserts the serve unit's directive carries `"edge_acme_renew_days":1`. Run on the author's
workstation (podman 5.7, pebble 2.9.0, microdns `97d6c41` built into a temporary directory, the kit host-built by
`cargo build --release` in the stand-in image): the whole experimental suite, 265 tests, the ACME and tunnel Layer 2
cases running; the tunnel case passed in 598 s with step 10b unchanged (due 179 s after the short certificate's
issue, the new one issued 7 s after it came due, seen 8 s after, served 1 s later). Layer 0: `Test.TunnelEdgeSpec`
"the ACME renewal window" (5 cases, one of them `openssl` on a 7-day certificate: due under the default and under
30 days, not under one day) and `Test.TunnelTurnupSpec` "acme.renew_days" (3). **Found, not fixed:** two
`Test.TunnelEdgeSpec` "run down keeps" cases ("microdns's directory is kept by down", "microdns's self-signed
certificate is removed by down") fail when `TMPDIR` is not `/tmp` (here `~/.cache/...`, used because `/tmp` hit
its quota): they put the edge's state directory under `getTemporaryDirectory` and look nodes up by path, and the
graph differs there. They pass with the default `TMPDIR`, with or without this change. **Not run:** the 14-day
default on a live loop (no test waits two weeks; the check is the same `openssl -checkend` with another number, run
by the Layer 0 case), Let's Encrypt.

**Not run (left for later slices of F12):** the turnup's own graph (`config --file | run up`: the ssh upload and call,
the read-back over ssh, `Readiness` probes); a host spoke (`WireGuardMesh` on kernel WireGuard from a
pull-mode document); a pull of the
kit's image (it is built locally); port 80's redirect; a websocket; the turnup's `run down` over ssh (the edge's own `run down` ran,
above, through `podman exec`); a real machine's reboot; microdns over TCP, SOA/NS; CAA; Let's Encrypt; any real
network, NAT or loss.

How to run it:

```sh
podman pull ghcr.io/letsencrypt/pebble:2.9.0 docker.io/library/nginx:alpine docker.io/library/ubuntu:26.04
podman build -t localhost/salmon-tunnel-l2-edge:1 salmon-ops-recipes-experimental/test/tunnel-l2
(cd rs && cargo build --release -p salmon-tunnel-kit)
SALMON_TEST_MICRODNS=/path/to/microdns SALMON_TEST_TUNNEL_KIT=$PWD/rs/target/release/salmon-tunnel-kit \
  cabal test --project-file=cabal.perso.project salmon-ops-recipes-experimental --test-options='-p "/end to end/"'
```

## `SreBox.KitchenSinkEdge`: kitchen-sink as the tunnel's edge proxy (feature 6cbf1a36)

The owner's "later" option of `specs/self-hosted-tunnel.md` 4.5/9.1: kitchen-sink in place of
`Nginx.Edge`, in the experimental package (it needs the `kitchen-sink` library, pinned `^>=0.2`).
It takes the nginx edge's own `Route`s (`fromNginxEdge` converts a whole `EdgeConfig`) and renders
one `kitchen-sink multisite` JSON file (`multisite.json` in `/opt/rundir/ks-edge`, written whole, so a
dropped route is gone under a plain `run up`): one stanza per route, `SlashApiProxy host port`
(every path to the upstream over plain HTTP), `NoFiles`, and `FallbackWithOminousError` (404) for an
unknown name. Certificates (`KsEdgeTls`): `KsEdgeTlsFiles` serves files already on the edge (the
nginx edge's wildcard, as passed to `--tlsCertFile`/`--tlsKeyFile` and every route's stanza);
`KsEdgeTlsAcme` gives every route without its own `route_tls` an `AcmeCertificate` stanza, and
kitchen-sink orders, stores (`acme_state_dir`, default `acme-state` under the edge dir, a `FS.dir`
node, never removed with contents) and renews **one certificate per route name** itself, presenting
renewals without a restart. **That challenge is TLS-ALPN-01 on the HTTPS port, not HTTP-01**: it is
all kitchen-sink 0.2 and 0.3 implement (`KitchenSink.Engine.Acme`), so the feature's "HTTP-01" is not
what this renders; it keeps HTTP-01's property the spec wanted (per-name certificates, nothing from
microdns's wildcard or TXT API) but needs port 443, not 80, reachable from the CA. Whether HTTP-01
proper is still wanted (a kitchen-sink change) is for the owner. Differences from the nginx edge:
**no port 80 by default** (`ks_edge_http_port`; kitchen-sink has no redirect and would proxy the
routes in clear text there), no IPv6 switch (warp's default bind), and the unit (`salmon-ks-edge.service`,
root, `UMask=0077` because acme-not-a-joke writes the account and certificate keys with the
process umask) watches, keyed, the config file and every certificate/key **file**, never the ACME
state. acme-not-a-joke-warp reloads stored certificates at start, so a restart on a route change
does not re-order existing names (read in its source, not run). `validate` collects the nginx
edge's name/host/port refusals plus absolute paths, both ports, an ACME directory that is not
`letsencrypt`/`letsencrypt-staging`/an http(s) URL, contacts with spaces, ACME with no route;
`configFile` then throws instead of writing. `installBinary` copies a kitchen-sink executable onto
`ks_edge_binary`; `setup`'s `Track'` carries the caller's prerequisites. Argv holds paths, ports,
the ACME directory and contacts only; no file is read at graph build.

**How it plugs into `SreBox.TunnelEdge`** (https://github.com/lucasdicioccio/salmon/pull/268, not
edited here): replace `NginxEdge.setup ... bin_nginx prereqs (nginxConfig s)` with
`KsEdge.setup ... prereqs (KsEdge.fromNginxEdge mode (nginxConfig s))` and add the binary to the
prerequisites. With `mode = Nothing` the DNS-01 wildcard node stays as is; with `Just acme` it can be
dropped from the proxy's prerequisites (microdns still serves the routes' A records) and the edge's
443 must be reachable from the CA. A directive field choosing the proxy is left to that PR's owner.

**Run (2026-12-12):** Layer 0 only, `Test.KitchenSinkEdgeSpec` (16 cases): goldens of the JSON in
both modes, of the argv and of the unit; the JSON decoded by kitchen-sink 0.2's own `FromJSON`; watched
files per mode and with a route's own certificate; `fromNginxEdge` equal to the direct declaration;
every refusal; the file rewritten without a dropped route and an invalid one not written (real IO in a
temp dir); the folded `setup` graph with a keyed-watch key node and no byte of a generated key file in
any `help`/`notes`. Whole experimental suite: 118 passed (microdns Layer 2 skipped), through a local,
untracked `cabal.perso.project` (`constraints: kitchen-sink ==0.2.0.0`, `allow-newer:
acme-not-a-joke:filepath`). **Not run:** kitchen-sink itself on this config, any ACME order (pebble
would need kitchen-sink to trust its CA and acme-not-a-joke-0.2's directory shim, see F2's notes;
Let's Encrypt never), a websocket or `X-Forwarded-*` through kitchen-sink's proxy (not checked
what it forwards), the systemd unit, TunnelEdge wired to it.

## `Nodes/AppArmor.hs`: local profile overrides (feature 55db4b4a)

Asked by the owner: nodes to relax or tighten an AppArmor profile. First user: Ubuntu 26.04's enforced
`wg` profile only lets `wg` open files under `/etc/wireguard`, so the tunnel edge's key path fails
(card 3494b183, the F12 "found, not fixed" above). One node, `AppArmor.localOverride reporter
apparmorParser layout LocalOverride{overrideProfile, overrideRules, overrideIfProfileAbsent}`: it writes
`<layout>/local/<profile>` and reloads with `apparmor_parser -r <layout>/<profile>` (the profile file,
which includes the local one; `-r` on the local file would load nothing). `layout` is
`defaultLayout` (`/etc/apparmor.d`) outside tests. Rules: `Allow path access` relaxes, `Deny path
access` tightens (`deny PATH ACCESS,`), `RawRule line` is written as given for capability/network/owner
rules. A path with whitespace is quoted.

Design decisions, each deliberate:

- **Local overrides only.** No full-profile node, no `aa-disable`/`aa-complain`: the card says prefer
  local files and never disable a profile. A full profile needs its own unload (`apparmor_parser -R`,
  which fails on a profile not loaded) and ownership story; left until a declaration needs one.
- **Ownership by marker line.** Salmon's file starts with `# salmon apparmor local override for NAME`.
  A local file holding only blank and comment lines (the stubs older Ubuntu packages ship) is taken
  over; one holding any rule without the marker is someone's site policy: `up` throws `NotSalmons`,
  `down` leaves it, `check` says `Failure "not salmon's"`. One node owns one local file: two
  declarations for one profile share the `Ref` (`"apparmor-local-override"`, the local path) and the
  fold keeps the last (`Conflicting`), so a recipe merges its rules into one `LocalOverride`.
- **An override the profile never reads is refused.** `up` throws, and `check` fails, unless the profile
  holds `include if exists <local/NAME>`, `include <local/NAME>` or `#include <local/NAME>` (`includeOf`;
  `# include`, with a space, is a comment).
- **Absent profile**: `AbsentFails` throws; `AbsentSkips` makes `check` answer `Success` and `up` do
  nothing (not even create `local/`), for a recipe that also runs on hosts without the profile. Under
  `serve` the check notices a profile installed later.
- **The reload runs only when the file is not already right**, because `check` gates `up`. `check` reads
  the two files, never the kernel, so it cannot see a file in place that was never loaded. To keep that
  case narrow, `up` puts back the previous file (or removes its own) when the reload fails and
  rethrows; only a crash between the write and the reload, or the same bytes written by hand, leaves an
  unloaded file reported `Success`. Reading `/sys/kernel/security/apparmor` would need root and a
  compiled-policy hash to compare against; not attempted.
- **`down`** removes only a marked file, then reloads (skipped when the profile is gone). When the
  profile's include is **mandatory**, it writes the file empty instead, since a missing file would make
  the profile fail to parse. A failed reload puts salmon's file back and rethrows, so the next `down`
  tries again rather than finding nothing to do with the old rules still loaded.
- **Validation** (`overrideProblems`): a profile name that is one path component not starting with a
  dot; paths starting with `/` or `@{` and without quote/newline/NUL; access letters from
  `rwaxlkmiuUpPcC`; raw rules on one line ending with a comma. Both `check` (`Failure`) and `up`
  (throws) use it, so a bad rule never reaches `apparmor_parser`, which would reject the whole profile.
- `help` counts allow/deny/raw rules; `notes` list each rendered rule and a `content-hash`, so changing
  a rule is a representative change. Rules are paths and permissions, not secrets.

Nothing existing renders differently: a new module. First user: the tunnel edge (card 3494b183) declares
`LocalOverride "wg" [Allow keyPath "r"] AbsentSkips`, see "`SreBox.TunnelEdge`", "AppArmor's `wg` profile".

**Run (2026-12-12): Layer 0 only, `Test.AppArmorSpec` (17 cases).** Rendered file, argv, paths, `ref`,
`help`, `notes`, validation, `includeOf`, and the file logic of `check`/`up`/`down` in a temp directory
standing in for `/etc/apparmor.d` with a fake reload (counted, or throwing): skip/fail on an absent
profile, refusal without the include, takeover of a comment stub, refusal of a foreign file, restore on a
failed reload in both directions, emptying under a mandatory include. **Not run: anything against a
real AppArmor.** `apparmor_parser` never ran, no profile was loaded or reloaded, and whether the
rendered rules parse is not checked by AppArmor itself (it needs root and changes the host's policy; a
Layer 2 test would need a VM, since a container shares the host kernel's AppArmor).

## `Nodes/Sysctl.hs`: `set` reads the value back (feature `1f6a4647`)

`sysctl -w` (procps) on a read-only `/proc/sys` (a container's default mount, or one joining another's network
namespace) prints `setting key "K", ignoring: Read-only file system` on stderr, `K = V` on stdout, and exits 0, so
`Sysctl.set` reported `Done` while nothing changed (found under `SreBox.TunnelKitJoin` above). The owner chose
option B (escalation `819efbdb`): `set` gets a `check` and `up` is left as it is.

- **`check`** runs `sysctl -n KEY` (`readCommand`, empty stdin) and `compareReadBack`s the answer: exit 0 and the
  same words is `Success`; exit 0 and different words is `Failure "kernel parameter K is X, wanted Y"` (a kernel
  parameter is not a secret, and the wanted value is in `help` already). Values compare as `Text.words`: sysctl
  prints a multi-value key with a tab (`net.ipv4.ip_local_port_range` is `32768\t60999`) and a trailing newline,
  where a `Setting` is written with a space. Nothing else is normalised: a value the kernel prints differently
  from how it was written (`01`, hex) never matches, and the node is re-applied every pass, as it was before.
  An empty answer (a write-only key such as `net.ipv4.route.flush`) is a `Failure` for the same reason.
- **A key that cannot be read is `Unknown`, not `Failure`**: `sysctl -n` exiting non-zero (no such key: an
  interface not created yet, a module not loaded; an unreadable key) or `sysctl` not starting at all. The check
  ran and could not tell. Under `run up` `Unknown` runs `up` exactly like `Failure`, and `up` then fails loudly
  on a missing key, so nothing is hidden; under `run serve` `Unknown` restarts nothing, where `Failure` would
  re-apply a key it cannot look at on every re-check.
- **`up` does not throw on a mismatch** (owner's choice). The pass that ran `up` still reports the node `Done`
  on a read-only `/proc/sys`; the next look at the check (the following `run up`, or `run serve`'s re-checks)
  says `Failure`. Noticing it again is left to the serve state machine.
- **`run up` changes for existing callers (intended, owner-approved)**: a satisfied node is now `Skip`ped
  instead of re-applied. The callers are `WireGuardVpn.serverVpn`'s and a `WireGuardMesh` router's
  (`host_forwards` set) `net.ipv4.ip_forward = 1`. Nothing in `salmon-ops-recipes-experimental` reaches it
  (`TunnelKitJoin` and `TunnelEdge` pin `host_forwards = Nothing`), and no binary in `salmon-apps` calls it.
- **Nothing renders differently**: `ref` (`sysctl-set`, the key), `help` and `notes` (none) are unchanged and
  pinned by `Test.SysctlSpec`, so no representative changes; sysctl is not a service either, so nothing would
  restart. `sysctl -w KEY=VALUE` is unchanged.
- **`setVia wrap`** is `set` with every process it starts (both commands) passed through `wrap`; `set = setVia
  id`. The Layer 2 test forwards them into a container with it, instead of a PATH shim (the suite runs groups
  in parallel and `withPrependedPath` is process-global, so a shim could be raced away and reach the host's
  `sysctl`).
- **Run (2026-12-13, the author's workstation, rootless podman, kernel 7.0):** `Test.SysctlSpec`, 14 cases, in a focused `cabal test
  salmon-ops-recipes` (`Sysctl`, `WireGuard`, `Vpn`, `Mesh` patterns: 117 passed). Layer 0 (12): the comparison
  (same, different with the reason's text, tab against space, whitespace runs, a different field, `01` against `1`,
  an empty answer, a non-zero exit), a `sysctl` that cannot start is `Unknown`, both argvs, and `ref`/`help`/`notes`
  pinned for `set` and `setVia`. **Layer 2** (2), `ubuntu:24.04` (procps 4.0.4), `--network none`, the node's
  commands forwarded with `podman exec`, no `sysctl` run on the host: a default container (`/proc/sys` mounted
  `ro`): `net.ipv4.ip_forward` 0, `run up` returned success, the value stayed 0, the check said `Failure "kernel
  parameter net.ipv4.ip_forward is 0, wanted 1"`, and `net.salmon.no_such_key` was `Unknown`; a rootless
  `--privileged` container (its own netns writable): the check said `Failure` first, `run up` set
  `net.ipv4.ip_forward=1` and `net.ipv4.ip_local_port_range="20000 30000"` (read back as `20000\t30000`), both
  checks said `Success`, and a second `run up` reported the node `Skip`ped. **Not run**: `WireGuardVpn.serverVpn`
  or a mesh router end to end with the check, and `run serve`'s re-checks of a `Failure` sysctl node.

## `Nodes/RunAs.hs`: whose identity a command runs under (feature `7c12dc78`)

Step 1 of L1 in `specs/multi-user-privilege-separation.md`: `RunAs` (`RunAsSelf` | `RunAsUser Mechanism User`),
`Mechanism` (`ViaSudo` | `ViaRunuser` | `ViaSetpriv Group`), `defaultMechanism = ViaRunuser` (owner, 2026-09-26),
`runAsUser`, and the pure rewrite `applyRunAs :: RunAs -> CreateProcess -> CreateProcess`, with `runAsProcess`
keeping the original `CmdSpec` beside the result (`RunAsProcess`) for a report that wants what the node author wrote
rather than the wrapper, `describeRunAs` (`postgres via runuser`), and `commandAs`/`commandIOAs` applying it to every
rendering of a `Command`/`CommandIO`. Nothing that exists renders differently.

- **Its own module, not `Binary.hs`** (as the feature card said): it names `User.User`/`User.Group`, and `User.hs`
  imports `Binary.hs`. `User` and `Group` gained `deriving (Show, Eq, Ord)` for it (additive). Since step 2 the
  types and the rewrite are in `RunAs/Core.hs` and `User`/`Group` in `User/Identity.hs` (re-exported by `User.hs`,
  which gained an export list `(module Salmon.Builtin.Nodes.User, User (..), Group (..))`), so that `Binary.hs`
  can import them; `RunAs.hs` re-exports the core, `commandAs`/`commandIOAs` and the `Invoker` API. Every import
  that existed still resolves.
- **Load-bearing renderings**, pinned in `Test/RunAsSpec.hs`: `runuser -u U -- cmd args`, `sudo -n -u U -- cmd args`,
  `setpriv --reuid U --regid G --init-groups -- cmd args`. The `--` always ends the wrapper's options. `-n` on sudo
  (not in the spec's sketch) makes a rule that would prompt fail at once; a node's stdin is never a terminal anyway.
  `ViaSetpriv` carries the group because setpriv cannot look up a primary group and an unset gid stays root's.
- **`ShellCommand` is not refused**: it becomes `wrapper … -- /bin/sh -c STRING`, which is what `System.Process`
  runs for a `ShellCommand`; the string is one argv element, never re-quoted. The whole string then runs as the
  target account.
- Only `cmdspec` changes. `cwd`/`env` keep their values but not necessarily their meaning (sudo's `env_reset`, a cwd
  the target cannot enter); no cwd/env policy on `RunAs` in v1 (owner, 2026-09-26).
- `Hashable` is by hand, through the names, so an `Invoker`-taking node can put its `RunAs` in its `mkRef` key.
- **Run**: Layer 0 only, `Test/RunAsSpec.hs` (HUnit: every mechanism on a raw and a shell command, cwd/env/streams
  untouched, the original kept, `commandAs`/`commandIOAs`; QuickCheck: `RunAsSelf` is the identity, the command
  verbatim after the first `--`, a shell string as one argument, only `cmdspec` changes, the original recorded,
  distinct identities render distinctly and key distinct `Ref`s). **Not run**: no wrapper was ever executed, as
  root or otherwise; whether `runuser`/`sudo -n`/`setpriv` behave as documented on a real box (PATH lookup, env,
  PAM) is untested until a node uses this under Layer 2.

**Step 2: `Invoker`, `asSelf`, `withInvoker`** (feature `55fcdde5`), in `Binary.hs` and re-exported by `RunAs.hs`.
`Invoker x = Invoker {invoker_binary :: Track' (Binary x), invoker_runAs :: RunAs, invoker_identity :: Track' RunAs}`
(the spec's sketch); `asSelf t = Invoker t RunAsSelf ignoreTrack`. `withInvoker`, `withInvokerStdin`,
`withInvokerStdinTapped` (routing + line tap, the general one), `withInvokerStdinAtUp`, `withInvokerArgAtUp` and
`withInvokerIO` are the `withBinary*` family under an invoker: the `Command` goes through `applyRunAs` before it is
closed over (so `CommandStart`/`CommandStopped`/`CommandFailed` carry the wrapper argv: what ran), and
`run invoker_identity runAs` is `inject`ed after the binary's track.

- **`withBinary t = withInvoker (asSelf t)`**, literally; likewise `withBinaryStdin`, `withBinaryStdinTapped` (so
  `withBinaryWith`/`withBinaryStdinWith`), `withBinaryStdinAtUp`, `withBinaryArgAtUp`, `withBinaryIO`. Every call
  site goes through the invoker; none changed.
- **Load-bearing: a `RunAsSelf` invoker injects nothing**, not even the `realNoop` that `ignoreTrack` would add.
  An extra `Actionless` predecessor on every `withBinary` node would change every expanded graph; `asSelf` must
  leave the shape exactly `Connect (Vertices [binary]) <own predecessors>`, as `tracking` always made it. So
  `invoker_identity` is never run for `RunAsSelf` (switching nothing needs nothing). `applyRunAs RunAsSelf` is the
  identity on the `CreateProcess`, so argv, cwd, env and streams are as rendered.
- The invoker does **not** touch the node's `ref`/`help`. A node whose caller chooses the identity must put
  `invoker_runAs` in its `mkRef` key itself (a CLAUDE.md node-author convention since feature `21033f27`, the
  spec's step 5). `mkRef` hashes the whole key, so adding `RunAsSelf` to an existing node's key still changes its
  `ref`: a node converted from `withBinary` keeps its old key for `RunAsSelf` and extends it only for `RunAsUser`.
  The `runs as` note below does not replace this: two identities under one key are still one `Ref`, so one is
  dropped as `Conflicting`. The same convention: a node that sets `cwd` under an `Invoker` makes that directory
  enterable by the target identity (`applyRunAs` leaves `cwd` alone; the parent applies it before the wrapper).
- **`runs as <identity>` note** (owner, 2026-12-17, PR #358's question a): for any `RunAsUser`, `trackingInvoker`
  `amendNode`s `runsAsNote r` onto the node the consumer returns, appending `runs as postgres via runuser`
  (`describeRunAs`) to its `notes`, so `serve` sees a node moved to another identity as a changed representative.
  Only that node (not the binary or identity nodes; an `Actionless` result carries nothing). **`RunAsSelf` adds no
  note and no `amendNode`**: a self declaration renders exactly as before (ref, help, notes, dynamics, shape).
- **A failed wrapper is `WrapperFailed`, not `CommandFailed`** (owner, 2026-12-17, question b). `guardWrapper` (on
  every `withInvoker*` exec, never for `RunAsSelf`) rethrows a `CommandFailed` as
  `WrapperFailed r (WrapperRefused code) firstStderrLine` when `wrapperRefused` says so, and an `IOException` as
  `WrapperFailed r WrapperMissing ""` when `findExecutable` cannot find the wrapper. `wrapperRefused` is a
  **heuristic** on one process's exit: non-zero, and stderr's first line is the wrapper's own (`sudo: `,
  `runuser: `, `setpriv: `; for sudo also `… is not in the sudoers file` and `Sorry, user …`), but not "could not
  start the command" (`failed to execute`, `: command not found`), which stays the command's failure. A command
  printing such a first line itself is misread. Its `Show` (the report's failure text) is fixed text: identity,
  exit, a per-mechanism hint; never the stderr (kept in `wrapperFailed_stderr`, not shown). No report constructor
  or JSON field changes: a failure is still `{"kind":"failed","error":<show>}`, so `/openapi.json` is unchanged.
  `withInvokerIO` can only raise `WrapperMissing` (its caller reads the exit code). Existing `catch CommandFailed`
  sites see no change: none goes through a non-self invoker.
- The wrapper adds the account name (and `ViaSetpriv`'s group name) to argv, nothing else; no secret byte passes
  through an invoker. stdin handling is unchanged: the `Command` paths still feed a pipe holding the node's bytes,
  `withInvokerIO` still goes through `untrackedExecIO` (`detachedStdin`).
- **Run**: Layer 0/1, `Test/InvokerSpec.hs`: `asSelf`'s graph pinned against the shape `withBinary` always made; a
  `RunAsSelf` invoker with a non-trivial identity track renders the same graph as `asSelf`; real `sh` children
  through `asSelf` (cmdspec as rendered, no cwd/env, descriptor 0 a pipe holding exactly the given bytes, a
  non-zero exit thrown as `CommandFailed` with stderr kept); another identity (`runuser`, `nobody`) puts its
  provisioning before the binary and renders `runuser -u nobody -- sh -c ...`, observed by a reporter that throws on
  `CommandStart`, so **no wrapper was executed**. Every existing suite that goes through `withBinary` (all pins
  and goldens) now exercises `asSelf`. Follow-up (the owner's a/b): QuickCheck over the five `withInvoker*` shapes
  (self: representative, ref and graph shape identical to the bare node's; other identity: only the note
  appended), the note's text per mechanism and that only the consumer's node carries it, a `wrapperRefused` table,
  `WrapperFailed`'s text never holding stderr, and the **real** `runuser` and `setpriv` refusing a non-root caller
  (exit 1 / 127) surfacing as `WrapperFailed (WrapperRefused _)` (skipped as root or without the binary).
  **Not run**: an identity switch on a real box that succeeds; `sudo` refusing (never executed in tests);
  `WrapperMissing` (every wrapper is installed here).

**Step 4: the Postgres admin nodes run under an `Invoker`; `ChmodAdminScript` is gone** (feature `f5e260b9`).
`psqlAdminRun_Sudo` is now `psqlAdminRun`, rendering the bare command (`psql -p PORT ...`; `bash -c "psql ... || psql
... CREATE DATABASE"` for `CreateDB`). The twelve admin nodes (`database`, `user`, `userPassFile`, `group`, `grant`,
`databaseOnwership`, `groupMember`, `adminScript`, `replicationUser`, `alterSystemSet`, `reloadConf`,
`replicationSlot`) run it through `withInvoker`/`withInvokerStdinAtUp` with `postgresAdmin psql = Invoker psql
postgresAdminRunAs ignoreTrack`, `postgresAdminRunAs = runAsUser (User "postgres")` (the default mechanism, `runuser`).
So argv went from `sudo -u postgres psql ...` to `runuser -u postgres -- psql ...`, nothing else (pinned against a copy
of the old renderer by QuickCheck).

- **The `Invoker` is a parameter** (owner's answer on PR 376; the default kept every `Ref` until feature `063ed470`,
  below). Each admin node has an
  `...As` variant taking an `Invoker "psql"` where it took `Track' (Binary "psql")` (`databaseAs`, `userAs`,
  `userPassFileAs`, `groupAs`, `grantAs`, `databaseOnwershipAs`, `groupMemberAs`, `adminScriptAs`, `replicationUserAs`,
  `alterSystemSetAs`, `reloadConfAs`, `replicationSlotAs`); the old names are wrappers, `x ... psql = xAs ...
  (postgresAdmin psql)`, so no call site changed. `postgresAdminVia ViaSudo psql` is the invoker of a non-root salmon
  with a sudoers rule (`sudo -n -u postgres -- psql ...`; `-n`, so a rule that would prompt fails at once).
  `postgresAdminRef` keys the `Ref`: as built here, the bare old key for `postgresAdminRunAs` and `(key, runAs)` for any
  other identity; **since feature `063ed470`, `(key, runAs)` for every identity** (next bullet). One declaration
  through two identities is two effect sites (two nodes, not a `Conflicting` pair; both run their idempotent command). `groupMemberAs` declares its group with
  the same invoker. `adminScriptAs`'s copy is readable by the invoker's group (`adminScriptOwnershipFor`: the
  `ViaSetpriv` group, else the account's name as its per-user group, none for `RunAsSelf`; `postgres` for the default,
  so `adminScriptOwnership` is unchanged); the copy's `ref` has no identity in it, so one script run under two
  identities is one copy node, `Conflicting` if their groups differ. `userPassFileAs` is not built with `withInvoker`
  (its stdin is read at `up`), so it adds the notes (`runsAsNote`, then `envPolicyNote`) and the identity's
  provisioning predecessor itself, and runs its command through `Binary.untrackedInvokerExec` (the shared path since
  PR 378: `invokedCommand`, the environment policy at spawn, `captured`, `guardInvoker`, i.e. `checkCwdPolicy` then
  `guardWrapper`, since PR 379; it also appends `cwdPolicyNote` after `envPolicyNote`); under `inheritEnv` and
  `inheritCwd` that is the `guardWrapper r (untrackedExec (commandAs r …))` it ran before, and its notes are unchanged.
  **What does change** from master: each admin node's `notes` gain `runs as postgres via runuser` (`withInvoker`'s
  `runsAsNote`; `guardWrapper` is now exported by `Binary.hs`). Under `serve` that is a changed representative of each
  admin node: each idempotent command re-runs once under the new argv; no unit file changes. A refused or missing
  wrapper is `WrapperFailed`, not `CommandFailed`.
- **Every admin node's `Ref` names its identity** (feature `063ed470`, owner's decision on PR 376's follow-up: one rule,
  no exception for the default). `postgresAdminRef inv kind key = mkRef kind (key, inv.invoker_runAs)`, so the twelve
  nodes through `postgresAdmin` (every caller of the plain names: `SreBox.PostgresInit`, `SreBox.PostgresMigrations`'
  `adminScript`, `serverTls`/`serverTlsAfter`, `primaryReplicationSetup`, `SreBox.PgVectorDemo`'s `database`, ...)
  changed `Ref`; `help`, `notes`, argv and every other node (the admin script's copy and directories, the cluster) did
  not. **Down of every one of the twelve is the `noop` default (`pure ()`)**: no admin node sets `down`, so retiring the
  old `Ref` under `serve` (up new, then down old) runs nothing; `run up` sees nodes it has not seen, whose commands are
  idempotent (`IF NOT EXISTS`/`ALTER ... SET`/existence-guarded; `pg-user` has its password check), so it re-applies
  what has no check, as every pass already does. `adminScript`'s copy keeps its `ref` (no identity), so its
  `removeCopyUnlessSource` `down` is not involved; the script itself re-runs once under `serve` only if its node has no
  check, which it does not (`run up` ran it every pass anyway, so admin scripts must be idempotent already).
  - **Siblings on the same effect site**: `Logical.logicalWalLevel` (`pg-alter-system`, `wal_level`) and
    `Logical.logicalSlot` (`pg-replication-slot`) key with `postgresAdminRef (postgresAdmin psql)`, so they still
    collide with `primaryReplicationSetup`'s `wal_level` and `replicationSlot` declared through the default invoker
    (pinned in `Test/PeerDBSpec.hs`); both have no `down`, so their own `Ref` change is harmless too. They still run
    `sudo -u postgres` and take no `Invoker`; keying them on the runuser identity is a statement about the effect
    site, not about how they run.
  - **`cloneDatabase` and `SreBox.PostgresTemplate.template` re-keyed too** (owner's answer on PR 385: "re-key
    clone/template too, with a migration note"). Both key with `Postgres.cloneSiteRef psql port name =
    postgresAdminRef (postgresAdmin psql) "pg-db" (port, name)`, i.e. `database`'s `Ref` through the default invoker,
    so a `database`, a clone and a template of one name on one port are a `Conflicting` pair again. Like the
    `Logical` siblings they take no `Invoker` and still run `sudo -u postgres`; the identity in the `Ref` is the fixed
    default, so **the `Ref` depends on the port and the name only**, as the bare `(port, name)` did. `help`, `notes`,
    argv, `check`, `up`, `down` are unchanged. A `databaseAs` through another identity is another site, as for any
    admin node.
  - **Migration note: their `down` drops data, and it is not run by the re-key.** If the old clone node's `down` did
    run, it would drop the database the new node declares: `dropCloneSql` refuses only a database without the
    `salmon-clone:` comment, and this one is salmon's clone (same name, same comment); `dropTemplateSql` likewise
    passes the `salmon-template:` guard. The comment guards identity against *other people's* databases, not against
    salmon's own two declarations of one site. It cannot run, because an old and a new `Ref` for one clone never
    coexist in one `World`: (1) a `Ref` is computed by the binary's code, and within one process the clone/template
    `Ref` is a function of `(port, name)` only, so no directive change (retention, template, owner, fingerprint)
    retires it (pinned: `Test/PostgresAdminInvokerSpec.hs`, "a clone's or template's Ref depends on the port and the
    name only"); (2) this binary builds no node at the old bare `Ref` (pinned: "a clone and a template are at the default
    invoker's pg-db site, never the bare one"); (3) `serve` keeps no nodes across a restart: `World` is an `IORef`
    that starts empty, `quit` changes nothing on the way out, and the decided `World` journal (`specs/pull-mode.md`)
    records *seeds*, which the new binary re-expands with the new `Ref`. So upgrading a `serve` host means restarting
    it on the new binary, which ups the new `Ref`, whose `check` finds the marked clone (`Success`) or the stamped,
    locked template (`Success`) and does nothing; nothing goes down. **This stops holding** if a `World` journal ever
    records nodes or `Ref`s rather than seeds, or if one process could load two binaries' graphs: then a ref change
    of a clone/template would be a drop, and needs the ledger to refuse it. `run up`/`run down` one-shot: no
    change in effect (they compute every `Ref` fresh; `run down` with `Discard` drops the clone as it did); `run
    tree`/`run dag` and anything keyed on `Ref` (status sinks, `salmon-fleet`) see a new `Ref` for the same node.
    `Remote.remoteCloneDatabase`/`remoteTemplate` (`pg-remote-db`) are unchanged.
  - Binaries whose refs change: `salmon-migrator` (`PostgresInit`, `adminScript`) and `salmon-pgvector-demo`
    (`database`); `salmon-pgpair`, `salmon-toy-qemu-pg-ha`, the control plane and the experimental package
    (`PgTurret` uses no admin node) do not.
  - **Run**: Layer 0, `Test/PostgresAdminInvokerSpec.hs` (every default `Ref` is `(key, postgres via runuser)`; none of
    the twelve is at its old bare `Ref`), `Test/PostgresUserSpec.hs`, `Test/PostgresRemoteSpec.hs`,
    `Test/PeerDBSpec.hs` (sibling collisions kept); for the clone/template re-key, the three clone/template tests
    there, `Test/PostgresTemplateRemoteSpec.hs`'s updated pins, and Layer 2 `SreBox.PostgresTemplate` in podman (build,
    skip, rebuild, clone, refuse, drop through the re-keyed nodes). **Not run**: a `serve` rollout from an old binary
    over a live cluster (the claim that no clone/template `down` runs rests on the Layer 0 pins and the argument
    above), the qemu `config template` spec.
- **`runuser` needs the salmon process to be root** (it was `sudo`, which also worked from a non-root process with a
  sudoers rule); such a deployment passes `postgresAdminVia ViaSudo` to the `As` variants.
- **Not converted**: `psqlQuery_Sudo`/`psqlQueryIn_Sudo` (the checks: `checkUserPassword`, templates, clones,
  extensions, pending restart), `psqlBatchRun_Sudo`/`psqlBatchIn_Sudo`/`psqlBatchOrThrow_Sudo` (templates, clones,
  extensions, `PgTextSearch`, the experimental `PgTurret`): they still render `sudo -u postgres`, so `pg-user`'s
  `up` runs `runuser` and its `check` `sudo`, and a box still needs `sudo` for them.
- **`adminScript`** copies the script into `/opt/salmon/postgres/migrations/admin/` with `FS.fileCopyWith
  adminScriptOwnership` (group `postgres`, mode `0640`, owner left to the process, root in production) instead of
  `fileCopy` then `chmod a+r` (`ChmodAdminScript`, report `PGChmod`, both deleted, with the todo). Before, every admin
  script was world-readable; now only group `postgres` (and the owner) read it. `FS.fileCopyWith` (new, L2): `fileCopy`'s
  `ref` (`("file-copy", (src, tgt))`), `help`, predecessor and `down`, so the node is a changed representative, not a
  teardown that would remove the copy; the bytes are written by `writeFileWith` (temp sibling with the mode,
  `fchown`, rename); notes gain `ownershipNotes`; it has a `check` (bytes, owner, group, mode; `Unknown` when the
  source cannot be read), so a widened mode or an edited source is noticed. `noOwnership` is `fileCopy` itself.
  The admin directory stays a plain `dir` (root, 0755 under the usual umask, so `postgres` can traverse it).
  **Pre-existing, flagged here, fixed by feature `7d6a4d9b`** (below): the target was `adminScriptDir </> path`, and
  `</>` with an absolute `path` returns `path` itself, so an absolute script path was "copied" onto itself (and the
  copy's `down` removed the source).
- **`adminScript` with an absolute path** (feature `7d6a4d9b`, owner's option b). The target is
  `adminScriptCopyPath path`: `adminScriptDir </> path` for a relative path (unchanged, pinned), and for an absolute
  one `adminScriptDir/absolute/<tag>/<file name>`, `<tag>` the 12-character URL-safe base64 SHA-256 of the path
  (`FS.hashBytes`; the path, not the content, and the path is already in `help`), so two absolute scripts with the
  same file name do not share a copy. The `pg-admin-script` node keeps its `ref` and `help`; its `psql -f` argument
  and its copy node change: `("file-copy", (path, path))` becomes `("file-copy", (path, newTarget))`, plus a
  `directory` node for `.../absolute/<tag>`.
  **Transition, read before rolling out**: affected are declarations whose script path is absolute, i.e.
  `SreBox.PostgresMigrations.applyAdminScriptMigration`/`MigrateAdminScript` (`salmon-migrator`'s superuser
  migrations) with an absolute migration root; relative-root declarations render as before. The old copy node is
  `("file-copy", (src, src))`, whose `down` (as built before this change) deletes `src`, the migration file itself. A
  `down` of that old node, run by a binary built before this change (e.g. a `serve` still on the old binary
  retiring the old declaration, or an old `run down`), deletes the source once. With this change the source is not
  deleted by the new binary: no declaration renders a self-copy any more, and `FS.fileCopy`/`fileCopyWith`'s `down`
  is now `removeCopyUnlessSource`, which leaves a target that is its own source (same path by `equalFilePath`, or
  after `canonicalizePath` of both, so a symlink too). `serve` keeps no node across a restart, so upgrading the
  binary drops the old node without running its `down`. To be safe anyway: keep a copy of the migration tree (it is
  usually in git) before rolling out, and do not `down` an old declaration with the old binary. Also, since PR 376,
  the old in-place "copy" rewrote the source with the process as owner, group `postgres`, mode `0640`; the source
  keeps that owner and mode after the transition (nothing puts it back).
  `removeCopyUnlessSource` changes no render (only `down`'s behaviour for a self-copy).
  **Run**: Layer 0, `Test/PostgresAdminInvokerSpec.hs` (`adminScriptCopyPath` pinned for relative and absolute paths;
  the absolute node's `ref`, `help`, copy `ref`/notes, no self-copy, its directory node; the existing relative pin
  unchanged); Layer 1, `Test/FilesystemSpec.hs` (`down` of a self-copy, a differently spelled one, a symlinked
  source, under `fileCopy` and `fileCopyWith`, keeps the file; a real copy is still removed). **Not run**: an
  absolute-path `adminScript` end to end (`/opt` needs root here), nor a transition from an old binary.
- **Run**: Layer 0, `Test/PostgresAdminInvokerSpec.hs` (QuickCheck: every `PsqlAdmin` command's argv is the old
  `sudo` one with `runuser -u postgres --` for `sudo -u postgres`; the bare command names `psql`/`bash`; the port is
  in every command; no password in argv; each of the twelve nodes keeps its `ref` and `help` and has exactly the
  runs-as note; pins for `AdminScript`, `CreateDB`, the stdin role commands; `adminScript`'s copy node keeps the old
  copy `ref` with the ownership notes and nothing mentions `chmod`), `Test/PostgresUserSpec.hs` (argv pins and
  notes updated), `Test/FilesystemSpec.hs` (`fileCopyWith`: `noOwnership` is `fileCopy`, ref/help/kind/predecessor
  kept, rendering of `fileCopy` pinned, a lifecycle in a temp dir owned to the test's own group: mode `0640`, check,
  skip on a second pass, drift and source change noticed, down twice; `Unknown` without a source). Layer 2 (rootless
  podman, Debian containers, root inside): `runuser` added to the shims of `Test.PostgresInitSpec`,
  `Test.PostgresUserSpec`, `Test.PostgresTemplateSpec`, `Test.PgVectorDemoSpec` and `Test.PeerDBSpec`'s
  `withSudoShim`; the `chmod` shim is dropped from `PostgresInitSpec`/`PostgresTemplateSpec`. See the PR for which of
  these were run. **Not run**: `adminScript` end to end (the copy is written by the test process on the host, not
  in a container, and `/opt` needs root here), so `psql -f` reading a `0640 root:postgres` file as `postgres` was not
  observed; the qemu (Layer 3) Postgres tests; a salmon process as root on a real box. The `As` variants under
  another invoker (`ViaSudo`) are Layer 0 only (`another invoker` group of the same spec: refs, notes, argv by
  `commandAs`, the copy's ownership); no admin node was run through `sudo`.

**Step 6: `Cabal`, `Git`, `Npm`, `Spago` take an `Invoker`** (feature `3352f3d8`). Every smart constructor that took
`Track' (Binary x)` (`Cabal.build/install/test/sdist/upload/publish`, `Cabal.Instructions` whose field is now
`instructions_invoker`, `Npm.install`, `Spago.build/bundleApp`, `Git.repo/repoFull/addfiles/commit/tag/remote/push`)
takes an `Invoker x` and calls `withInvoker`; callers (`SreBox.CabalBuilding`, `SreBox.Postgrest`, the experimental
`GeneratedSite`/`KitchenSinkBlog`/`KitchenSinkMultiSites`) pass `asSelf`. `GeneratedSite.autoPublishGit` stays a
`Track' (Binary "git")` (it is also `justInstall`ed).

- **`invokerRef inv kind key`** (`Binary.hs`, re-exported by `RunAs.hs`) is how each converted node keys its `Ref`:
  `mkRef kind key` for `RunAsSelf` (the old key, so every existing `Ref` is unchanged) and `mkRef kind (key, runAs)`
  otherwise. Use it for the next conversion.
- **A clone under another identity declares its clone directory** (`Git.cloneDirs`): `dirWith` owner = the account
  (and, for `ViaSetpriv`, its group) on `repoClonedir </> repoLocalName`, after the enclosing `dir`. Only the clone
  directory is given away, never the enclosing one (shared, or `/opt`). Without it `git clone` as the account fails
  (Permission denied, observed). `RunAsSelf` declares only the enclosing `dir`, as before. Two accounts on one clone
  are one clone directory, so the fold reports that `directory` node `Conflicting`; self plus another account on one
  clone directory is **not** reported (self declares no clone-directory node) and would clash at run time.
- **`runsAsNote` is appended once**: a node with nested `withInvoker`s on one invoker (`Git.repo`'s clone and pull,
  `Git.tag`'s check and tag) carried the note twice before; `runsAsNote` now skips a note already there. Only
  `RunAsUser` nodes are affected, and none existed.
- **`SreBox.CabalBuilding.cabalRepoOnlyBuildAs r runAs provision ...`**: `cabalRepoOnlyBuild` with the clone and the
  build under one identity. Since PR 378 (owner's answer) it runs both in `cleanEnv ["PATH"]`
  (`cabalRepoOnlyBuildWith (cleanEnv ["PATH"])`, for self too), and `cabalRepoOnlyBuild = cabalRepoOnlyBuildWith
  inheritEnv r RunAsSelf ignoreTrack` (graph pinned equal); see the environment policy below.
  This is the "builds run as `builder`" recipe the spec asked for. `cabalRepoBuild` (install + `upx`) and
  `publishHackage` were not given one (below).
- **What this makes expressible, and what not** (the evidence for the L3 decision): a clone, a pull and a
  `cabal`/`npm`/`spago` build as `builder`, in one graph with root's nodes, ordered by ordinary edges, one process,
  `serve` unchanged. Not expressible by these nodes alone: (a) **environment**: salmon's own environment reaches the
  build (`runuser` set `HOME` to the account's and kept `PATH` and `CABAL_DIR`, observed): the guest-builder image's `CABAL_DIR=/cabal` made
  `cabal build` as `builder` fail until the test overrode it; no `env` policy on `Invoker` (owner, 2026-09-26;
  since feature `efd34790` an opt-in one, below);
  (b) **directories the node does not own**: `Cabal.install`'s `installdir`, `Spago.bundleApp`'s output directory
  and `Cabal.sdist`'s are plain `dir`s made by root; giving them away is not the node's call (`/opt/builds/bin` is
  then executed by root), and a caller's `dirWith` of the same path collides with the node's `dir` (same `Ref`);
  (c) **in-process work** (`dir`, `filecontents`, `Git.addfiles`' file nodes) still runs as root, so root-owned files
  land in the account's clone; (d) **mixed identities on one clone**: root's `git` refuses the account's clone
  ("dubious ownership", observed), so `Git.tag`/`commit`/`push` must run under the clone's identity; (e) **cwd**:
  `CabalBuilding`'s clone directory is relative (`./git-repos/`), so the account must be able to enter salmon's
  working directory; (f) a clone moved from self to an account is only re-owned at its top directory (`dirWith` is
  not recursive): the old contents stay root's and the pull fails; (g) **post-processing as root** (`upx` on the
  installed binary in `cabalRepoBuild`) runs root over a file the account wrote, which is exactly what the spec says
  contains nothing.
- **Run**: `Test/InvokerBuildToolsSpec.hs`. Layer 0: QuickCheck (500 cases) that every converted constructor under
  `asSelf` (and under `RunAsSelf` with a provisioning track) expands to the same graph as a copy of the pre-change
  constructor (shape, every `Ref`, every representative); the 16 root `Ref`s as literals; another identity changes
  only the root's `Ref` and appends the note once; two identities are two `Ref`s; keys are `(old key, runAs)`; every
  command's argv under `runuser -u builder --` with `cwd` kept (no process started); the clone directory's owner
  notes; the recipe's graph. Layer 2 (rootless podman, the guest-builder image, `--network none`, root in the
  container): the argv the nodes render run with `podman exec [-w cwd]`: the clone into root's `/srv/build` refused,
  the clone into a `builder`-owned clone directory made, the pull, `cabal build` failing with root's `CABAL_DIR` and
  succeeding with the account's, `dist-newstyle` owned by `builder`, root's `git` refusing the clone. **Not run**: a
  salmon process running these nodes as root on a real box (the container check runs the rendered argv, and
  reproduces `dirWith`'s chown with `mkdir`/`chown`; the pull's argv is `commandAs` of the same command, since the
  node picks pull only when the host has a `.git`); `npm`/`spago` as another account; `sudo`/`setpriv`; `serve`.

**Opt-in `Ownership` of build output directories** (feature `55ccc294`, after step 6; closes gaps (b) and (f)
above). `Cabal.installWith`, `Cabal.sdistWith` and `Spago.bundleAppWith` take an `Ownership` (the L2 type) first and
declare their output directory (the install directory, the sdist directory, the bundle target's directory) with
`FS.ownedOutputDir` instead of `dir`. `install`/`sdist`/`bundleApp` are the `…With noOwnership` of themselves and
`ownedOutputDir noOwnership` *is* `dir`, so every existing declaration renders as before (QuickCheck against copies of
the pre-change constructors and the plain ones, every `Ref` of the three graphs as literals). An ownership changes only
the directory node's notes (same `Ref`, so turning it on is a changed representative, not a teardown). What to pass:
`Binary.invokerOwnership inv` (`runAsOwnership` of its `RunAs`: nothing for self, the account, and setpriv's group);
it is still the caller's decision, since the account can then replace what the directory holds (an install directory
root executes from). `Cabal.Instructions` has `instructions_installdir_ownership`, which `installed` passes to
`installWith`; build one with `Cabal.instructions` (sets `noOwnership`: same `ref`/`help`/`notes` as before, pinned).
Adding the field breaks positional construction at compile time; a record construction that omits it compiles with a
`-Wmissing-fields` warning and fails when `installed` reads it (no caller in this repository). `Git.cloneDirs` (a clone
under another identity) uses `ownedOutputDir` too (RunAsUser only; self unchanged).

- **An existing tree whose owner differs is re-owned recursively** (owner's answer on the PR; the first version
  refused it). `up` is `dirWith`'s on the leaf (mkdir with the mode, opened `O_DIRECTORY|O_NOFOLLOW`, `fchown` then
  `fchmod`), then, through that descriptor, `reownTree`: every entry whose owner (or group, when set) differs gets the
  wanted owner/group; each keeps its own mode (a chown clears set-id bits, as `chown -R` does). Guards, so nothing
  outside the declared directory changes: names are resolved against the parent's descriptor (listed and lstat'ed via
  `/proc/self/fd/N`, so Linux only; re-owned with `lchown`, so a symlink is re-owned itself and never followed or
  descended into); a directory is opened `O_DIRECTORY|O_NOFOLLOW` before it is entered (one swapped for a link while
  walking is skipped); a directory on another filesystem (a mount point) is not entered and `up` throws `ForeignTree`;
  a non-directory with more than one hard link that needs re-owning is left alone and `up` throws `ForeignTree`
  naming it (its other names may be outside). Residual race: an entry replaced between its lstat and its `lchown`
  (by whoever can write that directory) gets the `lchown` instead, still a single name in the same directory, never
  followed. A path that normalises to `.`, `/` or empty is refused outright (`bundleApp … "app.js"` stands on `.`).
  `check` is the leaf's, then the first entry of another owner/group (`checkTreeOwnership`, lstat, `"to re-own: …"`),
  so a tree moved from self to an account is a `Failure` and `up` hands it over; (f) is now closed (the pull runs on
  a tree the account owns). The `up` is not atomic: a refusal mid-walk leaves what came before it re-owned (a rerun
  is idempotent). Cost: the tree is walked on every `check` (one lstat per entry, stopping at the first mismatch),
  which for a clone directory includes its `dist-newstyle`. What it hands over is everything under the path: an
  ownership belongs only on a directory the account's outputs go to.
- **Run**: `Test/OwnedOutputSpec.hs`. Layer 0: the rendering properties above, the same for `installed` of
  `Cabal.instructions` (QuickCheck against `install` and the pre-change constructor, literal `Ref`s and notes) and
  `installed` with an ownership equal to `installWith` of it; another ownership changes only the directory's notes;
  two ownerships are two representatives; `runAsOwnership`/`invokerOwnership`; the clone directory's note. In temp
  directories as the unprivileged test user (re-owning by group, to a supplementary group; skipped loudly without
  one): `check` naming the leaf, then the first entry under it; an up towards root failing on the leaf's `chown` with
  nothing under it touched; a nested tree re-grouped entirely with each entry's mode unchanged, the leaf's mode set,
  then satisfied, and a second `up` a no-op; missing and empty directories made; `.`/`./`/`/`/`""` refused; symlinks
  to a directory, a file and `/etc` re-owned themselves with their targets unchanged; a hard-linked file refused with
  its other name unchanged; a QuickCheck over random trees (satisfied as they are for the owner; re-grouped entirely
  by one `up`). As root under `podman unshare` (uid 0 in rootless podman's user namespace, `daemon`/`bin` mapped to
  subordinate ids): the leaf created `daemon`'s with its mode; root's and `bin`'s entries (a setuid file among them)
  and a link out of the tree re-owned to `daemon`, the link's target still root's; handed on to `bin` entirely; a hard
  link to a root-owned file outside refused, that file still root's. That case skips loudly when not uid 0
  (`podman unshare <test-binary> -p '/as root/'`). **Not run**: the other-filesystem refusal (needs a mount); `cabal
  install`, `cabal sdist` or `spago bundle-app` actually run as another account into a directory made this way (the
  step 6 container check covers clone and build only); a salmon process as real root; `serve` (the walk on every check).

**Environment policy: `invoker_env`** (feature `efd34790`, owner 2026-12-17/18: cover gap (a) above with a small
policy instead of L3). `Nodes/RunAs/Env.hs`, re-exported by `RunAs.hs`. `EnvPolicy` = `InheritEnv` (`inheritEnv`,
the default) | `ControlledEnv EnvSpec` (`cleanEnv allow`, `explicitEnv set unset`, `settingEnv`, `unsettingEnv`,
`keepingCallerIdentity`). `EnvSpec` = base (`FromCaller` | `OnlyFromCaller names`), target identity (`HOME`,
`USER`, `LOGNAME` of the account, on by default in both constructors), unset, set; `resolveEnv` applies them in
that order (set wins, one entry per name, sorted; a caller's duplicate name keeps its first entry, as `getenv`).

- **`Invoker` gained a fourth field, `invoker_env`; the constructor is now `InvokerWith`.** `Invoker b r i` is a
  bidirectional pattern synonym bundled with the type (`Invoker (..)` brings it) that fills in `inheritEnv`, so
  every positional `Invoker b r i` (tests, `CabalBuilding`, PR #376's `postgresAdmin`) compiles unchanged.
  Matching `Invoker` drops the policy: rebuild with `InvokerWith` or `withEnvPolicy`.
- **`inheritEnv` renders and computes nothing**: `invokedCommand` uses `applyRunAsEnv r inheritEnv = applyRunAs r`,
  the spawn step is `pure`, no `amendNode` (QuickCheck over every `withInvoker*` and every identity).
- **Values are computed at spawn time and travel only as the process environment.** `envAtSpawn` reads salmon's
  environment (or the command's own `env`, if it set one) when the command starts, looks the account up
  (`getUserEntryForName`; for self, the effective uid) only when the identity variables are asked for, and sets
  `env`. `untrackedExecSpawning atSpawn` (what `untrackedExecWith` is with `pure`) reports `CommandStart`,
  `CommandStopped` and `CommandFailed` with the *rendered* `CreateProcess`, so no value reaches report text.
  `withInvokerIO` applies it inside the `CommandIO` (nothing reports that one).
- **Wrappers keep what they are given** (`envWrapper`, names only): `runuser -m -u U --` (without `-m` runuser
  resets `HOME`/`USER`/`LOGNAME` itself), `setpriv` unchanged (never touches env), `sudo -n --preserve-env[=names]`
  (the list is allow-list ∪ identity ∪ set minus unset-not-set; bare `--preserve-env` over `FromCaller`). sudo is
  **best effort**: without `SETENV`/`env_keep` it refuses (`sudo: sorry, you are not allowed to preserve the
  environment`, read as `WrapperFailed` by the existing heuristic), and `env_delete`/`secure_path`/
  `always_set_home` still apply.
- **PATH**: the wrapper (or a self command) is found on salmon's own `PATH` (the process library searches the
  caller's; observed: `env` started with a clean env and no `PATH`); the command behind a wrapper is found on the
  computed `PATH` (glibc's default `/bin:/usr/bin` when absent). Keep `PATH` in a `cleanEnv` list.
- **Applies to `RunAsSelf` too** (opt-in, so nothing existing changes); the identity variables are then salmon's own
  account's.
- **Notes, not `Ref`**: a controlled policy appends `describeEnvPolicy` (`environment: clean, keeping PATH; HOME,
  USER, LOGNAME of the target`, names only) after the `runs as` note, once, so `serve` sees a policy change as a
  changed representative. **A changed `explicitEnv` value is not seen** (values are never in notes, nor a digest).
  The policy is not in `invokerRef`'s key: one command under two policies is one effect site (`Conflicting`).
- **Failures before anything starts** are `EnvPolicyFailed` (names only): an invalid name (empty, `=`, `,`, NUL),
  a NUL in a set value, an account with no database entry when its `HOME` was asked for.
- `explicitEnv` values are part of the declaration: not for secrets.
- **Secrets: `EnvFromFile name path`** (`settingEnvFromFiles`, owner's answer on PR 378; `envSpec_fromFile`, applied
  after the literal sets, so it wins, a later one over an earlier). `envAtSpawn` reads each file with salmon's own
  process (`readEnvFile`) every time the command starts, never at graph build; the value is the file's bytes with one
  trailing `\n` or `\r\n` dropped, decoded with the file-system encoding so the child gets the same bytes. Public:
  the name and the path (the note says `setting NAME from PATH`; `Show`; sudo's `--preserve-env=` list names it).
  Never anywhere: the content or a digest of it (not in argv, notes, `Ref`, reports, failures). **A missing or
  unreadable file, or one holding a NUL, fails the command before anything starts** (`EnvFileUnreadable name path
  why`, `why` being `ioeGetErrorString`: `does not exist`, `permission denied`; `EnvFileInvalidValue name path`),
  so the `up` (or a `check` running such a command) fails as a non-zero exit would, nothing reported. A changed
  content is not a changed representative under `serve` (nothing of it is in the notes); the next start reads it.
- **`cabalRepoOnlyBuildAs` defaults to `cleanEnv ["PATH"]`** (owner's answer on PR 378): it is
  `cabalRepoOnlyBuildWith (cleanEnv ["PATH"])`, for every identity, `RunAsSelf` included, so its clone (`Git.repo`)
  and build get salmon's `PATH` and the account's `HOME`/`USER`/`LOGNAME` and nothing else (no `CABAL_DIR`,
  `GIT_*`, `SSH_AUTH_SOCK`: an ssh remote needs `cabalRepoOnlyBuildWith` with a policy keeping the agent socket).
  This changed the recipe for existing callers: the clone's and the build's notes gain the policy's note (same
  `Ref`s), so under `serve` both re-run once. `cabalRepoOnlyBuild` (self) is `cabalRepoOnlyBuildWith inheritEnv`
  and unchanged (pinned equal). `SHELL` is not among the identity variables.
- **Run**: `Test/InvokerEnvSpec.hs`. Layer 0 (QuickCheck, 500 cases): `applyRunAsEnv r inheritEnv` is `applyRunAs r`;
  an `inheritEnv` invoker renders every `withInvoker*` node (representative, `Ref`, shape) as one without a policy,
  for self and every mechanism; `resolveEnv` (unique sorted names, set/unset, clean keeps only allowed/identity/set
  names, every value's provenance, identity variables, the empty spec is the caller's env); no value in argv, the
  note or `Show`; a controlled policy only appends its note. HUnit: each mechanism's argv, note texts, invalid
  names. Layer 1 (real children, as self, no wrapper): `env` by name under `cleanEnv` with no `PATH` sees only
  `HOME`/`USER`/`LOGNAME` of the account, `CommandStart`/`CommandStopped` carry `env = Nothing`; `explicitEnv` over a
  command's own `env`; `withInvokerIO`; an invalid name and an unknown account fail with nothing started. Layer 2
  (rootless podman, the guest-builder image, root in the container): the rendered `runuser -m` and `setpriv` argv,
  started with exactly `resolveEnv`'s environment (`podman exec … env -i`), hand the command exactly that
  environment; under `inheritEnv` runuser passes the image's `CABAL_DIR` and `cabal build` as `builder` fails; under
  `cleanEnv ["PATH"]` it succeeds and `dist-newstyle` is `builder`'s. **Not run**: `sudo` at all (none here, Layer 0
  argv only); `envAtSpawn`'s account lookup for another account succeeding (the account exists only in the
  container; the container check computes the same `resolveEnv` with the account's home given); a salmon process
  running a policy node as root; `serve`.
- **Run (PR 378 answers)**: Layer 0: the `resolveEnv` properties with `envSpec_fromFile` entries (the values the
  pure function is given win, every value's provenance); note text, sudo argv and `invalidNames` with file names;
  `cabalRepoOnlyBuildAs` against `cabalRepoOnlyBuildWith inheritEnv` (only the clone's and the build's notes gain
  the policy note, for self and `builder`; `Ref`s and shape the same), `cabalRepoOnlyBuild` pinned equal to
  `cabalRepoOnlyBuildWith inheritEnv RunAsSelf`; `userPassFileAs` under a policy (same `Ref`, the identity's note
  then the policy's, as `userAs`). Layer 1 (as self, `env` as the child): a file with a non-UTF-8 byte reaches the
  child byte for byte with its newline dropped, no report's `Show` contains it, the note names the path; rewritten,
  the next start sees the new content (`\r\n` dropped); over an `explicitEnv` literal of the same name the file
  wins; a missing file, a mode-000 file (skipped loudly as root) and a file with a NUL fail with nothing reported,
  naming the variable and path and not the content. **Not run**: an `EnvFromFile` under a wrapper
  (`runuser -m`/`setpriv`/`sudo`) or as another account (the file is read by salmon, so the wrapper only sees the
  environment, as for literal values); `cabalRepoOnlyBuildAs` itself run
  (`cabal build` under `cleanEnv ["PATH"]` as `builder` is the existing Layer 2 container check of the argv);
  `userPassFileAs` under a non-default policy against a live cluster; `serve`.

**Working-directory policy: `invoker_cwd`, and relative clone paths** (feature `27903c7f`, owner 2026-12-17/18:
cover gap (e) above with a small policy instead of L3; PR 379, rebased onto master after PR 378 merged).
`Nodes/RunAs/Cwd.hs`, re-exported by `RunAs.hs`. On top of the environment policy: `Invoker` gained a fifth field, `invoker_cwd :: CwdPolicy`; the pattern `Invoker b r i`
fills in `inheritCwd` too, so no positional caller changed (`InvokerWith` callers gained an argument: only
`Test/InvokerEnvSpec.hs`).

- **`CwdPolicy` = `InheritCwd` (`inheritCwd`, the default) | `AbsoluteCwd base` (`absoluteCwd`).** `inheritCwd`
  renders, checks and notes nothing (`applyCwdPolicy inheritCwd` is the identity; no `amendNode`; QuickCheck over
  every `withInvoker*` and identity). `absoluteCwd base`: a pure rewrite at render time in `invokedCommand` and
  `withInvokerIO` (no `cwd` → `base`; a relative `cwd` → `base </> cwd`; an absolute one kept; nothing else changes),
  so `CommandStart`/`CommandFailed` name the directory the child started in. Applies to `RunAsSelf` too (opt-in).
  A relative `base` is refused by `guardInvoker` (`checkCwdPolicy`, `CwdBaseNotAbsolute`) before anything starts.
- **Notes, not `Ref`**, like the environment policy: `working directory: <base>` appended last (after `runs as`
  and `environment:`), once (`cwdPolicyNote`); not in `invokerRef`. A path is public text.
- **Relative paths in argv are still the command's**: under `absoluteCwd` a command without a `cwd` resolves them
  under `base`, while salmon's in-process nodes (`dir`, `Git.cloneThenPull`'s `.git` check) resolve them against
  salmon's own working directory. Hence the clone rule below.
- **`Git.relativeCloneDir`**: `repo`/`repoFull` refuse (`RelativeCloneDir`, thrown at `up` before any process) a
  relative `repoClonedir` unless the invoker is the plain self one (`RunAsSelf` and `InheritCwd`), where it means
  what it always meant. Pure, so testable; ref/help/notes unchanged. Behaviour change only for a non-self or
  `absoluteCwd` git invoker with a relative clone directory (which existed only since step 6, in tests): it used to
  run, and worked only when the account could enter salmon's working directory.
- **`SreBox.CabalBuilding.cabalRepoOnlyBuildAs` takes the clone base** (new argument after the provisioning track),
  and so does `cabalRepoOnlyBuildWith` (after the track, the `EnvPolicy` still first); `cabalRepoOnlyBuildAs` is
  `cabalRepoOnlyBuildWith (cleanEnv ["PATH"])`. The two policies are independent: the environment policy is the
  caller's, the working-directory one follows the identity only. `cabalRepoOnlyBuild` is
  `cabalRepoOnlyBuildWith inheritEnv r RunAsSelf ignoreTrack "./git-repos/"` (graph pinned equal, every `Ref` unchanged). Under
  another identity both invokers get `absoluteCwd base` (both nodes note `working directory: <base>`); a relative
  base is refused at `up`. No running box used the non-self recipe, so no effect site moved.
- **`CwdUnreachable`, a diagnosis on failure only.** `guardWrapper` (non-self only), for a `CommandFailed` that is
  not the wrapper's, runs `diagnoseCwd`: the command's `cwd` (else salmon's) made absolute, every `ancestors`
  directory `stat`ed (following symlinks), and the account's uid and gids (`principalOf`: `getUserEntryForName`, the
  primary group, `ViaSetpriv`'s group, every group listing the account in `/etc/group` via `getAllGroupEntries`)
  checked with `searchable` (mode bits as the kernel reads them without ACLs: root always; owner class alone for the
  owner; group class for a member; other class else). The first directory that fails is reported: path, uid, gid,
  octal mode, and the original `CommandFailed`'s text after it (which was already the report text). Any lookup or
  `stat` failure, or everything searchable, rethrows the original. Never run before a command, so it never refuses
  something that would have worked; an ACL that opens a directory makes a failure *misattributed*, not a refusal.
  `withInvokerIO`'s callers read the exit code themselves, so it never diagnoses.
- Observed (Layer 2 probe, `builder` in the guest-builder image, `/root` 0700): `git clone` *to an absolute
  destination* works from cwd `/root`; a relative destination fails `could not create leading directories of
  './git-repos/r': Permission denied`. So `absoluteCwd` matters for commands with relative paths or no `cwd`, and
  the clone refusal is what closes gap (e).
- **Group database**: `getAllGroupEntries` threw on the development host (its NSS could not enumerate); then only
  the primary (and setpriv's) group is used, so a supplementary-group grant can be misreported as unreachable.
- **Run**: `Test/InvokerCwdSpec.hs`. Layer 0 (QuickCheck, 500 cases): `inheritCwd` is the identity and an
  `inheritCwd` invoker (also one set back from `absoluteCwd`, and `InvokerWith … inheritEnv inheritCwd`) renders
  every `withInvoker*` node like `Invoker b r i`, for self and every mechanism; `absoluteCwd`'s rewrite; its note
  appended last with `Ref` and graph unchanged; `searchable` per class (root, owner, group, other);
  `firstUnsearchable`; `ancestors`; the clone refusal table over identity × policy × path; the recipe's notes;
  `userPassFileAs` under `absoluteCwd` (the cwd note last, `Ref` unchanged).
  Layer 1 (as self, no wrapper): `sh -c 'pwd -P'` with no `cwd` under `absoluteCwd tmp` runs in `tmp` and
  `CommandStart` names it (also through `withInvokerIO`); a relative base and a builder relative clone are refused
  with no report emitted; `diagnoseCwd` against this host's `nobody` and a 0700 directory (blocked at an ancestor),
  `/` (not blocked), self and an unknown account (not diagnosed); `guardWrapper` turning a synthetic
  `CommandFailed` into `CwdUnreachable`, keeping it for `/`, and `WrapperFailed` still winning for a `runuser:`
  line. Layer 2 (rootless podman, guest-builder image, `/root` 0700): the relative clone argv as builder from `/root`
  fails `Permission denied`; a command rendered under `absoluteCwd /srv/build/out` (no cwd of its own, a relative
  `touch`) runs there as builder. Existing `Invoker`/`RunAs`/`Git`/`Cabal` groups pass (89 tests).
  **Not run**: `diagnoseCwd` after a real wrapper failure (needs salmon as root with a real account; the
  container check runs argv only); `CwdUnreachable` for setpriv/sudo; a salmon process running the recipe as root;
  `serve`.

## `Nodes/NetNamespace.hs`: persistent network namespaces (feature `34c209cb`)

Step 1 of `specs/netns-traffic-pinning.md`: `netns`, `moveInterface`, `inNetNamespace`/`wrapCommand`. A new
module; nothing existing renders differently and no existing builtin calls it yet.

- **`netns r ip (NetNs name)`**: `ip netns add NAME`. `ref` `("netns", name)`, `help` "creates network namespace
  NAME", no `notes`. `check`: `ip netns list`, first word of each line (`listedNamespaces`; iproute2 prints `NAME`
  or `NAME (id: N)`); listed is `Success`, absent `Failure`, `ip` not starting or exiting non-zero `Unknown`.
  `down`: `ip netns delete NAME` only when listed (a second `down` is a no-op). No ownership marker, like
  `LinuxBridge.bridge`: a namespace is a kernel object, not data. Deleting one destroys virtual devices still in it.
- **`moveInterface r ip ns dev ifaceOp`**: `ip link set dev DEV netns NAME`; `deps [netns .., ifaceOp]` (the caller
  passes whatever made the device). `ref` `("netns-interface", (name, dev))`. `check`: the namespace is listed,
  then `nsenter --net=/run/netns/NAME ip link show dev DEV` (`interpretLinkProbe`: exit 0 `Success`; stderr "does
  not exist" `Failure`; any other failure, e.g. no privilege to enter, `Unknown`). `down` moves the device back to
  **PID 1's namespace** (`nsenter ... ip link set dev DEV netns 1`) when it is inside, so the creating op's own
  `down` (e.g. `ip link delete`) finds it; PID 1's namespace is the host's on a host, the container's in a container.
- **Probes go through `nsenter`, not `ip netns exec`/`ip -n`**: both of those remount `/sys` for the namespace, and
  a rootless container refuses it ("mount of /sys failed: Operation not permitted", checked by hand, iproute2 7.3
  in alpine). A netlink query needs no `/sys`. So `moveInterface` also uses util-linux `nsenter` (not tracked as
  a `Binary`; it is on every Debian/Ubuntu host).
- **Privileges**: every changing command and the inside probe run under `capsh --inh=cap_net_admin,cap_sys_admin
  --addamb=...` (`capshAmbientCaps`, the `LinuxBridge.ipLinkCommand` reasoning). `ip netns add` mounts and
  unshares and entering is `setns`, so `cap_sys_admin` is added to the bridge's `cap_net_admin`. As root this is a
  no-op; unprivileged it needs both file caps on `capsh` (near root). `ip netns list` needs nothing.
- **`inNetNamespace ns cp`** rewrites `RawCommand p args` to `ip netns exec NAME p args` and `ShellCommand s` to
  `ip netns exec NAME sh -c s`, keeping env/cwd/streams; `wrapCommand` applies it to every process a `Command`
  prepares. It is deliberately **not** under `capsh` (that would hand `cap_sys_admin` ambient to whatever runs
  inside): it needs root. Step 2 (`Routes.routeAt`, `WireGuard.ifaceAt`, below) does **not** use it: it
  enters with `enterNetNs` (`capsh` + `nsenter`) instead.
- Names are validated (`netnsNameProblems`: one path component, no whitespace/control, <= 255 bytes;
  `devNameProblems`: kernel `dev_valid_name`, <= 15 bytes, no `/`, `:`, whitespace). `up` throws, `check` fails,
  nothing runs.
- `netnsVia`/`moveInterfaceVia wrap` pass every process through `wrap` (the tests' `podman exec`); `ref`, `help`,
  `notes` do not depend on it.
- Not done: `VethPair`/`vethIntoBridge` (step 5), `/etc/netns/NAME/resolv.conf`. Step 3 (`NetworkNamespacePath=`)
  landed separately as `Hardening`'s `harden_network_namespace_path` (#349); pass it `netnsPath`.
- **`loopbackUp r ip ns`** (feature `cb486976`, `loopbackUpVia wrap`): a new namespace's `lo` exists but is down,
  so nothing inside reaches `127.0.0.1`. `up` is `nsenter --net=/run/netns/NAME ip link set dev lo up` under the
  same `capsh` (`LoopbackUp`): the owner asked for `ip -n NS link set lo up`, which is the same netlink request, but
  `ip -n` remounts `/sys` like `ip netns exec` (see above), so the module's `nsenter` form is used. `deps [netns]`;
  `ref` `("netns-loopback", name)`, `help` "brings loopback up in network namespace NAME", no `notes`. `check`
  (`checkLoopbackUp`): namespace listed, then `ip -o link show dev lo` inside, `interpretLoopbackProbe`: `UP` among
  the `<...>` flags `Success` (a fresh one says `<LOOPBACK>`; `LOWER_UP` alone is not `UP`), otherwise `Failure`,
  non-zero probe exit `Unknown`. No `down`: deleting the namespace removes it, and taking `lo` down under a running
  service would only break it. Layer 2 in `Test.NetNamespaceSpec` (fresh `lo` is `Failure`, `run up`, `Success`,
  `ping 127.0.0.1` inside, second `run up` skips, `lo` set down by hand is noticed and restored).

**Run (2026-12-17, the author's workstation, rootless podman, kernel 7.0):** `cabal test salmon-ops-recipes -p
NetNamespace`, 23 passed. Layer 0 (14 HUnit): argv of every command and probe, `netnsPath`, `ref`/`help`/`notes`
of both nodes, the dependency edges of `moveInterface`, the `Via` wrapper changing nothing rendered,
`inNetNamespace` raw/shell/env/cwd, `wrapCommand`, list parsing, probe interpretation, unstartable `ip` is
`Unknown`, bad names fail without running, validation. QuickCheck (8): list render/parse round trip, valid names
accepted, slash/whitespace and >15-byte interface names refused, `inNetNamespace` argv shape, `wrapCommand` =
`inNetNamespace . prepare`, `capsh -c` string reads back word for word as the argv under a POSIX single-quote
reading, `ref`/`help` independent of the wrapper. **Layer 2** (1): `alpine:3` `--privileged` container (iproute2
7.3, util-linux, libcap, bash added with `apk`, so it needs network), every process forwarded with `podman exec`,
including the `capsh` wrapping (as the container's root): a dummy device moved into a namespace by `run up`, seen
inside with `nsenter` and gone from the container's namespace, both checks `Success`, another device `Failure`; a
second `run up` skipped both nodes; `run down` moved the dummy back, its own `down` deleted it, the namespace was
deleted; a second `run down` succeeded. **Not run**: anything on the host (unprivileged `unshare -rn` is refused
here: "write failed /proc/self/uid_map"), `capsh` with file capabilities as a non-root user, `inNetNamespace`
against a real process (`ip netns exec` needs the `/sys` remount a rootless container refuses), a WireGuard
interface, a systemd unit joined to a namespace.

## `Routes.routeAt`, `WireGuard.ifaceAt`: `ip` inside a namespace (feature `7558ee2e`)

Step 2 of `specs/netns-traffic-pinning.md`: the builtins that closed over their `ip` `Command` take a site.

- **`NetSite = HostNetwork | InNetNs NetNs`** (in `NetNamespace`), `atSite`, `siteCommand`, `siteSuffix`.
  `enterNetNs ns` turns argv into `capsh --inh/--addamb=cap_net_admin,cap_sys_admin -- -c 'nsenter'
  '--net=/run/netns/NAME' ARGV...` (a shell command: `... 'sh' '-c' S`), keeping env/cwd/streams. Chosen over the
  spec's `wrapCommand` (`ip netns exec`) because that one remounts `/sys`, which a rootless container refuses (seen
  again here: "mount of /sys failed"), and because it is how this module's own probes and `MoveOut` already enter.
  Same privilege story: root, or `capsh` with both file capabilities.
- **`Routes.route = routeAt HostNetwork`**, `routeIn ns = routeAt (InNetNs ns)`, `routeThrough wrap site` (a wrapper
  after the site's, the tests' `podman exec`), `routeCommand site`, `routeRef site`. On the host nothing renders
  differently: same argv, `ref` `("ip-route", (dst, dev, via))`, `help`, no `notes`; `up` is the same command (the
  site check is `pure ()`). In a namespace the `ref` is `("ip-route", (ns, dst, dev, via))` and `help` ends with
  ` in network namespace NAME`, so a host route and the same route in a namespace (or two namespaces) are distinct
  effect sites rather than a fold `Conflicting`. A namespace name `netnsNameProblems` refuses fails `up` before
  anything runs.
- **`WireGuard.iface = ifaceAt HostNetwork`**, `ifaceIn`, `ifaceVia wrap site`, `ifaceCommand site`, `ifaceRef`,
  `linkExistsVia`, `checkIfaceVia` (`linkExists`/`checkIface` unchanged, the host probes). In a namespace **both
  the three commands and the two `check` probes** run inside; `ref` `("wg-iface", (ns, name))`, `help` suffixed.
  `ifaceIn` *creates* the link inside, so its UDP socket lives in the namespace (WireGuard keeps the socket in the
  namespace of creation). The other pattern (host `iface` then `NetNamespace.moveInterface`) still has the
  problem that the host `iface`'s `check` loses the link once it is moved (so `serve` would re-create it on the
  host); that is unchanged and not solved here. Only `ip` is site-aware: `wg` nodes (`server`, `client`, peers)
  still run on the host, so a WireGuard interface inside a namespace cannot yet be configured with keys/peers by
  salmon. (Since feature `cb486976` they can: `clientAt`/`serverAt`/`peerWithAt`, and `ifaceFromHostIn` for pinning;
  see `SreBox.PinnedEgress` below.)
- **No edges added**: like `route` on the host, `routeIn`/`ifaceIn` do not depend on the namespace or the device;
  the caller orders them after `netns`/`moveInterface` and after the link is up (a down device fails `ip route
  replace` with "Device for nexthop is not up"). `route` has no `check` (Immaterial), unchanged.
- No Invoker variant (`withInvoker`): the site's `capsh` wrapping is the privilege story, as in `NetNamespace`.

**Run (2026-12-17, the author's workstation, rootless podman 5.7, kernel 7.0):** the test binary with `-p '/NetSite/
|| /Salmon.Builtin.Nodes.Routes/ || /Salmon.Builtin.Nodes.NetNamespace/ || /Salmon.Builtin.Nodes.WireGuard/'
--quickcheck-tests=500`, 99 passed; the WireGuardMesh/WireGuardVpn/tunnel Layer 0 groups, 70 passed (they build
hosts' routes and interfaces through `route`/`iface`). `Test.NetSiteSpec`: 10 HUnit (host argv/`ref`/`help` pinned
literally for both builtins, namespace argv/`ref`/`help`, host + two namespaces fold to three nodes with no
conflict, `up` and `check` seen running the entered argv through a recording wrapper, a bad namespace name fails
`up` with nothing run, `enterNetNs` on a shell command keeps env/cwd) and 8 QuickCheck (host variant = the old
rendering, argv/`ref`/`help` for any route/interface; namespace argv = `capsh` + `nsenter` + host argv; refs differ
host vs namespace and between namespaces; wrapper-independent `ref`/`help`; `atSite HostNetwork` is `id`).
**Layer 2** (1, in `Test.NetNamespaceSpec`'s privileged alpine container, every process through `podman exec`,
`capsh` included): a dummy moved into a namespace and set up, `routeIn` put `default` and `10.99.0.0/24` on it
inside (seen with `nsenter ... ip route show`), not in the container's own table, a second `run up` succeeded;
`ifaceIn` created a **kernel WireGuard link inside** the namespace with its address and up, `checkIfaceVia` at the
site `Success`, absent from the container's namespace, a second `run up` skipped it; `run down` deleted the
namespace. **Not run:** anything on the host itself (no root), `capsh` with file capabilities as a non-root user,
`wg` configuration of a link inside a namespace (not site-aware), a service joined to the namespace sending
traffic over the route.

## `SreBox.PinnedEgress`: one service's egress through WireGuard in a namespace (feature `cb486976`)

Step 4 of `specs/netns-traffic-pinning.md`, the worked example made real. Nothing existing renders differently.

- **`WireGuard.ifaceFromHostIn ns`** (`ifaceFromHostVia wrap`): `ip link add dev NAME netns NS type wireguard`
  (`AddWgInto`), run in salmon's own namespace, plain (no `capsh`, like the host `iface`; needs root or
  `cap_net_admin`+`cap_sys_admin`), only when the inside probe does not find the link; then `ip address replace` and
  `ip link set up` inside (`enterNetNs`); `check` is `checkIfaceVia` inside. WireGuard binds its socket in the
  **creating process's** namespace, so the encrypted traffic uses the host's uplink while the service sees only the
  link. `ifaceIn` is the wrong tool for pinning (its socket is inside, where there is no uplink). There is never a
  moment where the link is on the host, so `moveInterface`'s "host check fails after the move" gap does not arise on
  this path (it is unchanged for `iface` + `moveInterface`). A host link of the same name is a different link and is
  left alone. `ref` = `ifaceRef (InNetNs ns)` (= `ifaceIn`'s: same effect site, so declaring both is a fold
  `Conflicting`); `help` ends `in network namespace NS, its socket in the host's`. No `down`, like `iface`: deleting
  the namespace destroys it.
- **`wg` nodes at a site**: `serverAt`/`serverVia`, `clientAt`/`clientVia`, `peerWithAt`/`peerWithVia`, `peerRef`,
  `wgCommandVia`. `server`/`client`/`peerWith` are the `HostNetwork` variants: same argv, `ref`, `help`, `notes`
  (pinned literally and by property). In a namespace every `wg` process (`up`, `down`, the peer's `wg show dump`
  check) is entered with `enterNetNs`; key file paths are still salmon's (`nsenter --net` changes only the network
  namespace); `ref`s gain the namespace first (`("wg-server", (ns, name))`, `("wg-client", (ns, name, path))`,
  `("wg-peer"|"wg-peer-value", (ns, name, key))`); `help` gains ` in network namespace NS` (the host `server`/`client`
  keep their empty `help`). `peersExactly` and `SetEndpoint`-based nodes are still host-only.
- **The recipe** `pinnedEgress r bins spec` (`pinnedEgressVia wrap`): `netns` (and `NetNamespace.loopbackUp` after
  it, a dependency of the top node) -> `ifaceFromHostIn` -> `clientAt`
  (private key) -> `peerWithAt` (one peer, `PeerKeyValue`, endpoint, `allowed_ips` default `0.0.0.0/0`, optional
  keepalive) -> `routeIn` default dev the link (also after the link); optional `/etc/netns/NS/resolv.conf`
  (`FS.filecontents`, plus its directory node); a top node `pinned-egress` (`ref` `("pinned-egress", ns)`, `help`,
  notes: endpoint, allowed-ips). `joinNamespace spec h` sets `harden_network_namespace_path` to `/run/netns/NS`
  and, when `resolv_conf` is given, appends `BindPath /etc/netns/NS/resolv.conf (Just /etc/resolv.conf)` to
  `harden_bind_read_only_paths` (binds already there are kept); declare the unit as a dependant of `pinnedEgress`
  (which depends on the file node). JSON spec `{netns, iface, address, prefix, private_key_path,
  peer_public_key, peer_endpoint, allowed_ips?, keepalive?, resolv_conf?}`. `pinnedProblems` validates names/prefix
  for a `Configure` step; the top node throws them at `up`, after its predecessors (each refuses a bad namespace
  name itself first).
- **No leak by construction**: the namespace holds `lo` and the link and nothing else; no firewall rule, no policy
  route. With the peer gone or the link down a connection fails; nothing else can carry it.
- **Owner's answers (2026-12-18)**: the Layer 2 test is the bar for done (no Layer 3 VM); `lo` is brought up by a
  new node (`NetNamespace.loopbackUp`) the recipe depends on; `Hardening` gained `BindReadOnlyPaths=` (renders
  nothing by default) and `joinNamespace` uses it for the resolv.conf.
- **Not done**: IPv6 (`routeIn` is the IPv4 default; with no v6 route v6 simply fails inside).
- **AppArmor (found here)**: Ubuntu ships `/etc/apparmor.d/wg`, attached by path to `/usr/bin/wg`, allowing file
  reads only under `/etc/wireguard/`. It applies inside rootless containers too (path-based attachment):
  `wg set ... private-key /k` fails with `fopen: Permission denied`, even as root and even for `/dev/stdin`. Keep
  WireGuard private keys under `/etc/wireguard/` on Ubuntu hosts.

**Run (2026-12-18, first round, before the owner's answers; the second round is below):** test binary `-p '/SreBox.PinnedEgress/'
--quickcheck-tests=500`, 22 passed: Layer 0 (11 HUnit: host `server`/`client`/`peerWith` ref/help/notes pinned
literally and `wgCommandVia id` = `wgcommand`; namespace refs/help/argv; `clientVia`/`peerWithVia` `up`/`down` argv
seen through a recording wrapper; `ifaceFromHostVia`'s `up` sequence (probe inside, add from the host unentered,
address and up inside) and inside `check`; same-ref conflict with `ifaceIn`; bad namespace fails before running; the
recipe's nodes and every edge; resolv.conf node; `joinNamespace` rendering; JSON defaults; `pinnedProblems`) and 10
QuickCheck (host argv unchanged; namespace argv = capsh + nsenter + host argv; refs differ host/namespace and between
namespaces; host refs/help = old; wrapper-independent public text for the wg nodes and the recipe; `ifaceFromHostIn`
ref = `ifaceIn`'s and its argv; any valid spec folds to 6 nodes (8 with resolv.conf) with no conflict; two
namespaces share no node; JSON round trip; `joinNamespace`). **Layer 2** (1, 13 s): `alpine:3` `--privileged`
(iproute2, util-linux, libcap, wireguard-tools-wg, socat, nftables from `apk`, so it needs network), every process
of the recipe through `podman exec` including `capsh`. The container's namespace stands for the host; a namespace
`far` on a veth (`10.200.0.2`) is the far WireGuard end, set up by hand, running a TCP server that answers with the
source address it sees and an nft counter per incoming interface. `run up` of the recipe; the pinned namespace lists
exactly `lo` and `wgp0`, no `wgp0` in the container's namespace, `default dev wgp0` inside, iface check `Success`;
a process joined with `nsenter --net` (the service stand-in) reached `10.200.0.2:8080` and the far end saw
**`10.66.0.2`** (the tunnel address), clear-text counter 0, tunnel counter > 0; a second `run up` skipped netns,
iface and peer; far peer removed: no answer, clear counter still 0; link set down inside: no connection, clear
counter still 0, iface check `Failure "link not up"`; `run up` brought it back and the request went through the
tunnel again; control: the container's own namespace reached the far end as `10.200.0.1` and the clear counter
moved (so its zeros meant something); `run down` deleted the namespace and left no `wgp0`. Regressions: the
NetSite/NetNamespace/WireGuard*/Tunnel* Layer 0 groups (159 passed), `Test.NetNamespaceSpec` Layer 2 (2 passed),
`cabal build all`. **Not run**: a systemd unit joined with `NetworkNamespacePath=` (no systemd in the container,
user-scope systemd cannot join a root-owned namespace); a Layer 3 VM (the feature's original "done"); anything on
the host itself (no root); `serverAt` against a real link (only `clientAt` is used by the recipe); the
resolv.conf file read by anything; the experimental package's build (its tests use `WireGuard` only through
unchanged functions).

**Run (2026-12-18, second round, after the owner's answers; rebased on master 63d09c6):** test binary
`-p '/SreBox.PinnedEgress/ || /NetNamespace/ || /hardening/' --quickcheck-tests=500`, 82 passed, including both
Layer 2 groups: the PinnedEgress end-to-end (now also: loopback check `Success` inside and `ping 127.0.0.1` from the
joined process; the second `run up` also skips `netns-loopback`) and `Test.NetNamespaceSpec`'s new `loopbackUp`
Layer 2. Regressions: `(/PgBouncer/ || /Haproxy/ || /Etcd/ || /Patroni/ || /Salmon.Builtin.Nodes.Systemd/ ||
/NginxEdge/ || /WireGuard/ || /NetSite/) && !/Layer 2/ && !/Layer 3/`, 535 of 536 passed (the failure is the known,
unrelated `Systemd.Job` quadlet-generator test); `cabal build all`. By hand: `systemd-analyze verify` (systemd 259)
on a unit holding every pinned `BindReadOnlyPaths=` form plus `NetworkNamespacePath=`: accepted. **Not run**: a
systemd unit joined to the namespace or one with a `BindReadOnlyPaths=` started (no root; no systemd in the
container); the resolv.conf read by anything; a Layer 3 VM (the owner settled Layer 2 as the bar); the
experimental package's build (it builds `Service` with `noHardening` only).

## `SreBox.TerraformState`: reading a captured `terraform output -json` (feature `58d0431b`)

Step 1 of `specs/terraform-integration.md` (the read-only "Model A"): derivation logic for a `Configure` step,
not an `Op`. Nothing here writes or has an `up`/`down`; the only `terraform` it runs is the read-only
`output -json` of a `LiveWorkdir` (step 3, below).

- **Source and handle.** `TerraformSource` is `CapturedOutputs FilePath` (JSON
  `{"captured_outputs": PATH}`, unchanged) or `LiveWorkdir FilePath (Maybe Text)` (JSON `{"live_workdir": DIR}`
  plus an optional `"workspace"`; both keys, neither, or a workspace with a captured file are refused). An `OutputsHandle` is a source plus the spec's naming contract: a map from the
  name salmon asks for to the Terraform output's name, identity for an unmapped name (`capturedOutputs`,
  `renaming`, last pair wins; JSON `{"source": ..., "names": {...}}`, `names` optional).
- **Parsing.** `parseOutputs`/`readOutputs` accept an object of `{sensitive, type, value}`. A missing or
  non-boolean `sensitive` is refused (`NotOutputs`), not taken as `false`, since it is what tells a secret
  apart. `type` is not read. A missing output is a `gen`-time `MissingOutput` naming salmon's name, Terraform's
  name when they differ, and the captured file; `output :: FromJSON a => Text -> Outputs -> Either ReadError a`
  decodes a value (`WrongType` carries aeson's reason for a plain output).
- **Sensitive outputs.** `terraform output -json` prints them in clear, so the captured file is secret material
  (a pre-provisioned secret file like any other). `parseOutputs` keeps only the fact that one exists: its value
  is dropped, so `Outputs`'s derived `Show` and every `ReadError` are public. `output` refuses one
  (`SensitiveRefused`). `sensitiveOutput` checks existence at `gen` time and returns a `SensitiveOutput` (source
  and names, no value, with JSON instances so it can travel in a directive); `readSensitive` re-reads the file at
  `up`/`check` time and returns a `Secret a` whose `Show` is a fixed string (`revealSecret` takes it out).
  A sensitive value of the wrong type is `WrongType ... Nothing`: aeson's message is dropped. A file that is not
  JSON is `NotJson` with no parser message, because aeson's may quote the text. No digest of a value is
  computed. This differs from the spec's §4 sketch ("surface them as plain values at `gen` time"): a plain value
  at `gen` would land in the directive on stdout, which the secrets convention forbids.
- **Live root (`LiveWorkdir`, feature `28b93fc4`, step 3).** Reading runs `terraform -chdir=DIR output -json`
  (the `terraform` on `PATH`; `readOutputsWith`/`readSensitiveWith` take another program) at `gen`, and
  `readSensitive` runs it again at `up`/`check`. **Workspace (owner's answer on PR #377: `terraform workspace
  select`, as the spec says, not `TF_WORKSPACE`).** With a workspace: `workspace show`; if another one is
  selected, `workspace select WS`, `output -json`, then `workspace select PREVIOUS` whether or not the read
  failed (also on an exception); if WS is already selected, no select runs and nothing in the root is written. A
  workspace that does not exist is an error (terraform's "doesn't exist" in `CannotRead`), **never created**: no
  `-or-create`, because workspace management is a non-goal of the spec. Every run drops `TF_WORKSPACE` from the
  environment (it would override the selection, and `workspace select` refuses to run under it); without a
  workspace only `output -json` runs and the environment is untouched. `workspaceNameProblem` refuses an empty
  name, a leading `-` (it would be read as a flag, e.g. `-or-create`) and blanks, control characters or `/`, in
  the JSON decoder and again before anything runs; the name `workspace show` prints is checked the same way before
  it is selected back. A process-wide lock serialises the show/select/read/select-back sequence so two reads of
  one root in different workspaces in one salmon cannot interleave; **another process or a human selecting in the
  same root meanwhile is not excluded**, and while a read runs the root's selection is WS (a human's `terraform
  apply` in that window would use it). Stdin is an empty pipe closed at once for every run (what
  `Binary.execDetached` does); stdout, which holds sensitive values in clear, is only held in memory and is in no
  error. A failed run is `CannotRead` naming the subcommand, the exit code and the last 2000 characters of
  terraform's stderr (kept: the owner's answer on PR #377; it carries terraform's ANSI colour codes); a missing
  program is `CannotRead "cannot run ..."`. Not `Binary.untrackedExecOutput`: its `CommandFailed` carries stdout.
  `salmon-control-plane` anchors a relative `live_workdir` at the declaration's directory; `--terraform-outputs`
  still replaces either source with a file.
  **Run (2026-12-18, first version with `TF_WORKSPACE`):** a real `terraform` 1.9 under rootless podman fed
  `salmon-control-plane config` (see the PR history); superseded by the run below for the workspace handling.
  **Run (2026-12-18, `workspace select`, rebased on master):** `-p TerraformState` in `salmon-ops-recipes-test`
  (45, all passed) against a stub `terraform` that keeps a selected workspace and a list of existing ones (the call
  sequence, select and select back, no select when already selected, a missing workspace refused and not created,
  a failed read still selecting back, a bad name refused before any run, empty stdin, no `TF_WORKSPACE`; property:
  the selection is unchanged after any live read); `-p ControlPlane` in `salmon-apps-test` (104, all passed). By
  hand: `terraform` 1.9 (the `hashicorp/terraform` image under rootless podman, `--network=none`, local state, no
  provider, a wrapper script on `PATH`), a root with workspaces `default` and `blue`, read through
  `readOutputs`/`readSensitive` from a small program: `blue` from `default` read `blue`'s outputs and the sensitive
  one, and left `default` selected; no workspace read `default`; `green` was refused with terraform's "Workspace
  "green" doesn't exist" and `workspace list` still showed only `default` and `blue`; with `blue` already selected
  `.terraform/environment`'s mtime did not change; a missing root was refused at `workspace show`. **Not run:**
  `terraform` installed natively; an ambient `TF_WORKSPACE` against a real terraform (the podman wrapper passes no
  environment); a remote backend or one needing credentials (where `workspace select` may lock or prompt); a root
  needing `init`; two salmon processes reading one root.
- **Run (2026-12-17, the author's workstation):** `Test.TerraformStateSpec` (27 cases, `-p TerraformState`, all passed), Layer 0 only, on fixture documents
  written by the test in the shape `terraform output -json` prints (strings, a list, a number, a sensitive string
  and a sensitive object): unit cases for typed lookups, the name mapping, every error's text or constructor,
  `readSensitive` through a temporary file, and malformed documents; QuickCheck properties for parse round-trip,
  no sensitive value in any public text (including truncated documents and every lookup's error), a renamed
  lookup being the lookup under Terraform's name, JSON round-trip of handles and references, and `readSensitive`
  returning every written value. **Not run:** no `terraform` binary was run and no document came from a real
  `terraform output -json`. Its first caller is `salmon-control-plane`'s declaration (see "`cp_terraform`" under
  `salmon-control-plane`); no recipe uses it.

## Build

```sh
cabal build all
cabal build salmon-core salmon-ops salmon-ops-recipes salmon-apps   # individual packages
cabal build salmon-migrator                                          # a single executable

# the experimental/personal packages aren't in cabal.project's package set; build them via:
cabal build --project-file=cabal.perso.project salmon-ops-recipes-experimental salmon-personal-apps
```

`salmon-ops-recipes` has a real test suite (`cabal test salmon-ops-recipes`); the other packages
don't. It mixes cheap in-process assertions on graph shape/traversal with slower "Layer 2" tests
that dogfood the project's own `Podman` builtins to run real recipes against disposable
containers (see `salmon-ops-recipes/test/Test/Harness.hs` and `Test.PostgresInitSpec` for the
pattern) — those need a working `podman` on the machine running the tests and are skipped loudly
if it's missing.

`withContainer` publishes the host port its caller names, and a fixed port is shared by every
run of the suite on the host: `Test.PodmanSpec` used `18080` and failed on 2026-10-15 with a bare
"starting the sandbox container failed", which was `podman run` exiting 126 on `rootlessport
listen tcp 0.0.0.0:18080: bind: address already in use` (reproduced by holding a port with a
listener; what held 18080 that morning was not identified, and it was free again by 09:43). Since
then a failed pull or run fails with each failed podman command's argv, exit code and stderr
(`podmanFailures`), plus a hint when the port is taken; a run that fails at start has its
Created container removed (before, `bracket` never got the name, and each failure leaked one).
`Test.PodmanSpec` takes a kernel-chosen port (`freeTcpPort`); the Postgres/pgBackRest/pg_textsearch
specs still use fixed ports 15432-15441, each its own, so two concurrent suites still clash there.

**A heavy-ops lease around the qemu tier (`Test.HeavyLease`), off by default.** The host is
shared between projects, and two heavy runs at once (VMs, container fleets) starve each other. With
`BUCKETTE_HEAVY_BUCKET` set, `Main` puts the Layer 3 specs in one serialized subgroup under a
tasty `withResource` that holds one `slots` unit of that buckette bucket (a Locking dimension
with `raMaximum: 2`, no replenish; set up by the pacing service, not by salmon) for the whole
subgroup. Also required then, or the run fails at start: `BUCKETTE_BASE_URL` and
`BUCKETTE_HEAVY_KEY_FILE` (a key scoped to that bucket: reserve, refresh, release; provisioned out of
band, read at acquire time, sent only as the `Authorization` header, never printed). With the
gate unset `main` builds the tree it built before: same groups, same names, no lease code runs.
Protocol: `POST /buckets/:id/reservations` (`rrvAmounts {"slots":1}`, `rrvExpiresAt` now+10min,
`rrvMode Wait wcMaxDelaySecs 60`), asked again on each `ReserveShortfall` with the ETA
(`POST .../eta`) printed between attempts (a lease-scoped key likely cannot read it; it then
prints "eta unavailable (HTTP 403)"); a refresh thread (`.../reservations/:rid/refresh`,
`rfrExpiresAt` now+10min) every 3 min; release is `DELETE .../reservations/:rid` (a cancel; a commit
would spend the slot), run as the `withResource` finalizer on pass, failure or interrupt (tasty's
promise; an interrupt was not exercised here, and a killed run is freed by expiry). A
non-2xx reserve (bad key, frozen bucket) fails the lease and so every guarded test. A refresh
answered 400/404 means the hold lapsed: it says `LOST` on stderr and stops refreshing, and the
tier carries on unguarded. The routes, the `Wait` shape (polls every 500 ms, capped at 300 s,
then answers `ReserveShortfall`) and `ReserveSuccess.rsReservation.rvId` were checked against
the instance's `/docs/llm.md`, `/help/reservations` and `/openapi.json` on 2026-11-03 (readable
without a key). One deviation from the agreed contract: the transaction id is
`host:pid:tier:start:attempt`, not `host:pid:tier`, because buckette refuses (and holds nothing
for) a transaction id it saw in the last seven days, which a recycled pid or a second attempt
after a `Wait` ran out would hit. Not done: Layer 2 (podman) is not guarded; shelling out to a
`buckette-cli reserve` (it has no such command yet). The lease is taken even when every guarded
spec then skips for missing VM privileges. Run: `Test.HeavyLeaseSpec` only (the gate, the
bodies and answers, and acquire/wait/refresh/cancel, a 401 and an unreachable server against an
in-process warp fake). **Not run:** against a live bucket, and the qemu tier with or without the
lease.

**Every non-heavy test has a twenty-minute bound (`Main.bounded`); a mitigation. The hang's cause
was found later ("The suite hang's cause" below); the bound stays.** One run in three of `-p '!/containers and VMs/' --hide-successes` once hung for more
than two hours, last output after `Test.ServeEventsSpec` (projectz feature dc82a482); the test
was not identified. `bounded` sets tasty's `Timeout` to 20 min (the owner's choice over the
first 10, 2026-12-18) on every tree outside `heavy`
unless `--timeout`/`TASTY_TIMEOUT` was given (that wins), so the next such hang fails with the
test's name. The heavy tiers have no bound. A test stuck with async exceptions masked (e.g. in
`withAsync`'s uninterruptible cancel of a thread that swallows the cancel, the shape
`StatusSinkSpec.cancelledMidWrite` pins) would still hang: tasty's timeout is a `throwTo`.
*What was run* (2026-12-18, no other load on the host): the non-heavy suite 10 times in a
loop with a 600 s watchdog that would have dumped `/proc/<pid>/fd`, the children and their fds:
no hang, 283-343 s each, only the known `Systemd.Job` quadlet-generator failure, plus once
`ServeHttpSpec`'s "a chain of diamonds" failing "no answer within 10s to /command" (a timing
flake, not a hang, not touched). With the bound set to 1 us (temporarily): the bounded tests
failed, `--timeout 60s` overrode it, a heavy test passed. A standalone check that `process`
1.6.26.1's own pipes do not leak into children spawned concurrently: 300 `readCreateProcess`
alongside a spawn every 2 ms, none slow. *Not run:* the loop under load, which is the likeliest
condition for the original hang.

**The suite hang's cause: `QemuShutdownSpec` poisoned one of GHC's IO-manager locks (feature
c71d641a).** `withFake`'s connection thread closed the fake monitor's listener while the accept
loop could be between reading the listener's fd number and waiting on it. When the accept loop
lost that race it waited on a closed fd, and GHC 9.10.3's IO manager (`registerFd_`) failed
with `modifyFdOnce: invalid argument (Bad file descriptor)` (printed by the dying thread) but kept the
failed registration in its callback table. The next fd given that number then cannot be closed:
`closeFdWith` takes the callback-table locks under `uninterruptibleMask_`, `closeFd_` asks epoll
to drop an fd epoll never had, and the `ENOENT` it throws leaves before the locks are put back.
The fd stays open, and the lock that covers every fd with the same number mod 32 is gone for
good. From then on any wait on, or close of, such an fd blocks forever: uninterruptibly for a
close, which tasty's timeout cannot break, and the IO manager's own thread too if an event comes
in for one. *Evidence:* the 4 `ServeHttpSpec` "no answer within 10s" stalls of `e771bfed`'s
investigation (232 kept logs) are exactly the 4 runs whose log has that `modifyFdOnce` line
(7 logs have it). In both stalls with an fd dump, the stuck connection is fd 45, and fd 13
(45 - 32) is a stray socket. A standalone program on GHC 9.10.3 (wait on a closed fd 13, close
the next fd 13, then a waiter on fd 45) never wakes, while fd 46 works. Run alone,
`-p /Qemu.shutdown/` loses the race in 5 of 30 runs on master. *Fix:* the connection thread only
removes the socket path (a `listening` probe then fails to connect, which is what `shutdown`
polls for), and `withFake` closes the listener after `killThread` of the accept loop. The
listener is also close-on-exec now. With the fix, 0 of 30 runs print any EBADF line (master:
30 of 30, the dying accept loop). #393's one-connection-per-request clients only lowered the odds
that a poisoned lock lands on a `ServeHttpSpec` fd. *Not fixed:* GHC 9.10.3 itself. GHC's
master branch has `registerFd_` undo the registration when `modifyFdOnce` throws, which removes
the trigger. Its `closeFdWith` still puts the locks back only around `close(2)`. Until the
project's GHC has that change, any code that waits on a socket another thread may already have
closed can set this off. The product's listeners were not audited for it.

**Executable stand-ins are written by a child (`Test.Harness.writeExecutable`).** A spec that
writes a script and then execs it (or has the code under test exec it through `PATH`) failed
now and then with `bad interpreter: Text file busy` (ETXTBSY): `PostgresPairPrereqsSpec`'s
`sudo`/`psql`/`pg_lsclusters` stand-ins, `ClipCppSpec`'s `embed` stub. Cause, checked with
strace: GHC's `openFile`/`writeFile` opens with `O_WRONLY|O_CREAT|O_NOCTTY|O_NONBLOCK`, no
`O_CLOEXEC`, and `process` spawns through `clone(CLONE_VM|CLONE_VFORK)` without `close_fds`, so a
child another group spawns while the script is open for writing keeps that write descriptor
until the child exits; exec'ing an inode anything holds open for writing is ETXTBSY.
Write-then-rename does not help (same inode); `O_CLOEXEC` alone leaves the fork-to-exec window
of every other child. `writeExecutable` has `sh -c 'cat > "$1" && chmod 755 "$1"'` write it, so
the test process never holds the write end (the approach `PgTextSearchSpec` already used;
`GcpSpec` instead has bash read its fake `gcloud` as a script, which also works). The
podman `withShimmedPath` shims use it too. *What was run:* a standalone GHC reproducer (one
thread writes and execs a stand-in, four spawn `sleep 0.02` in a loop, `-N4`): `writeFile`
2000 runs 57 ETXTBSY and 4000 runs 48; a child writing it 2000 + 4000 runs, 0; an
`O_CLOEXEC` `openFd` 4000 runs, 0 (the remaining window is narrow, not closed). The suite
(2026-10-16, Layer 0 only: a temporary Main without the serialized heavy group and
`QemuShutdownSpec`): the stand-in specs plus the spawn-heavy ones (`-p` PostgresPairPrereqs,
ClipCpp, Binary, Daemon, Concurrent, Upkeep, Serve; `-j 8`; 20 busy-loop CPU hogs), 40 runs
each: before, 7 runs with ETXTBSY (`pg_lsclusters`, clip `extract`); after, 0. Whole Layer 0
suite, no hogs, 10 runs each: before 1 run with ETXTBSY, after 0. Both binaries also failed
6-7 of those 10 runs on `Serve.Http`/`Serve.Socket`/`Upkeep` timing tests (503 on sync, timed-out
hang-ups) on a host at load 10-20; that is a separate flake, not touched here. Not run: the
heavy group (podman `withShimmedPath`, `PgTextSearchSpec.sandboxTests`).
*Not fixed:* `Salmon.Builtin.Nodes.Filesystem`'s `up` (`ByteString.writeFile`) has the same
shape in the product: under `run up` on the concurrent driver or `serve`, a node's child forked
while another node writes a file inherits the write fd; if that file is later exec'd (a
rendered backup script, say) and the child is long-lived (a `managed` daemon), the exec fails
with ETXTBSY until the child exits. Not reproduced; an owner decision.

**Tests that bind a unix socket use a short temporary directory (`Test.Harness.withSocketDir`,
feature `82d254a8`).** A unix socket's path holds about 100 bytes (`sun_path`), and `withTempDir`
lives under `$TMPDIR`. With `$TMPDIR` a long path (a directory deep in a worktree, set to spare a
nearly full `/tmp`), every test that put a serve loop's `--listen`/`--http` socket, or a qemu
monitor's, under `withTempDir` failed with `PathTooLong` (salmon's own check, which is right) or
`pokeSockAddr: path is too long`. `withSocketDir` is under `$TMPDIR` when that is at most 32 bytes
and under `/tmp` otherwise (it fails, naming the reason, when there is no `/tmp`); keep large files
out of it. Used by the socket cases of `ServeSocketSpec`, `ServeHttpSpec`, `ServeTlsSpec`,
`ServeEventsSpec`, `ClientModelSpec`, every `QemuShutdownSpec` case and `PlakarSpec`'s real-plakar
case (plakar's cache socket under `$HOME`). The experimental suite has the same helper,
`Test.ShortTemp.withShortTempDirectory`, used by every `Test.TunnelEdgeSpec` case that had a
temporary state directory: with `edge_serve = Just ServeInstall`, `problems` refuses a state
directory whose serve socket passes 100 bytes, so 4 of them failed on the folded graph being the
one refused node. Those cases had fixed names under `$TMPDIR` and removed them only on success
(three were left behind by the failing run); they are now fresh and removed by the bracket. No
library code changed. *Run (2026-12-13):* with `TMPDIR` a 142-byte directory, before: 4 of 315
failing in the experimental suite (its Layer 0 and `SreBox`/`Salmon` groups, Layer 2 left out)
and 40 of 180 in `salmon-ops-recipes`'s `-p` Serve/Client/Qemu.shutdown/LlamaServer/Nginx.Edge;
after: 315 and 180 passing, and the same with the default `TMPDIR`. **Not run:** `PlakarSpec`'s
case (no `plakar` here) and the qemu case of `QemuShutdownSpec` (no qemu; skipped).
**The Layer 3 VM harness, later (feature `068fdee7`).** `withVmAt` kept its directory
(`salmon-ops-recipes-test-vm`, holding qemu's monitor socket) under `$TMPDIR`, and it broke as
predicted: on 2026-12-18 `QemuSmokeSpec` failed with `root@10.99.0.2 never answered SSH` whenever
it ran with a 57-byte `TMPDIR`. The socket path was 114 bytes; the VM's user unit
(`salmon-vm-salmon-test-vm-*.service`) shows qemu exiting 1 on `UNIX socket path ... is too long`
five times until systemd gave up, while the harness, which had seen the unit start, waited two
minutes for SSH. The same tree booted with `TMPDIR` unset. The shared smoke tree's `ca.pub`
rewritten by each run was a lead, not the cause. The directory is now under `shortTempBase`
(it holds the per-run keys and the socket, no disks: the root is the 9p tree), and on a
`waitForSsh` failure the harness prints the last 40 lines of the unit's journal (qemu's stderr and
the guest's serial console) before the VM is taken down. *Run (2026-12-18):* `-p '/real VM boot
via withVm/'` with `TMPDIR` the 57-byte directory, `SALMON_TEST_VMS=1`, no podman on `PATH`:
before, the smoke case fails as above; after, 3 runs with both cases of the group passing (the
smoke boot and the guest-fixture case). Not run: the journal print (no failing boot after the fix),
the other VM specs (`PostgresVms`, `PatroniVms`). **Still open:** each run writes its
CA and sshd drop-in into the shared smoke tree, and every single-VM test uses the fixed
`testVmAddr`, so two concurrent VM runs on one host still interfere.
**A large file under a short path (feature `45ccb1f5`).** The 4 `Test.TunnelEdgeSpec` cases a
long `TMPDIR` failed on in part 12's run (`81e25968`) were these, fixed above; confirmed
(2026-12-15): with `TMPDIR` an 88-byte path, the 72 `SreBox.TunnelEdge` cases pass. The one left
was "the serve binary's check: a copy that differs in its first bytes ...": it writes a copy of
the test binary, and with a long `TMPDIR` that copy went to `/tmp` (`Disk quota exceeded` on a
full `/tmp`). `Test.ShortTemp.withShortTempDirectoryOnDisk`, used by that case only: with a long
`TMPDIR` the directory is made under `TMPDIR` and the action gets a symbolic link to it from a
fresh directory under `/tmp`, so the path is short and the bytes are not on `/tmp`; the link is
removed first, then both directories. The action must not remove the path itself
(`removeDirectoryRecursive` refuses a directory link), which is why the other cases (small files,
some removing their directory between roles) keep `withShortTempDirectory`. *Run (2026-12-15):*
72 of 72 with the 88-byte `TMPDIR`, nothing left under `/tmp`.

**Synthetic graphs for scale (`salmon-ops-recipes/test/Test/GraphFixture.hs`).** A generator
`generateWith options shape size seed :: Op` for testing scale on purpose. It is a recursive
unfold: `successors` maps a node number to the numbers it depends on (node 0 is the root, a
dependency always has a larger number, so the numbering is a topological order) and the `Op`'s
`predecessors` are built on demand, with no memo table and nothing retained. Describing a
million nodes is one closure; whoever expands it pays, and only for what they expand.
Shapes: `Chain`, `Fan`, `Tree b` (no sharing: one occurrence per node), `Diamonds w`,
`Layered width sharing` and the seeded `RandomLayered width sharing` (sharing: the expansion is
exponentially larger than the graph). `counts shape size` gives nodes, edges, occurrences (the
size of the expanded `Cofree`, i.e. paths from the root to any node) and root-to-leaf paths in
closed form as `Integer`s, seed-independent even for the random shape because every node there
has exactly `sharing` dependencies. **Read `countOccurrences` before forcing the whole expansion
of a shape that shares** (`toList`, `query show` of every path, `Test.DagReference`): a large
chain of diamonds can be *described*, walked per node and, since `foldDag` went per node,
folded, but never visited occurrence by occurrence. The size is a requested node count; a shape
builds the largest graph not exceeding it and `counts` says what was built. `Options`: a fixed
`check` verdict, `managed` on every node (`holdUntilCancelled`), a `dynamics` payload by node
number, how edges are written (`Vertices` / a `Connect` per dependency / an `Overlay` per
dependency), and a fraction of colliding `Ref`s: exactly `colliderCount` non-root nodes are
declared twice (a leaf with the same `Ref` and a differing `help`, right after the real one),
which leaves nodes and edges unchanged, makes the second declaration the representative, and
adds one leaf to the expansion per occurrence of a colliding node. Nodes do no IO.
*What was run:* `Test.GraphFixtureSpec` (Layer 0) checks the closed forms against a walk of the
unfold, against the expansion and against `foldDag` at sizes up to 25, and a per-node walk of
every shape at 20 000 nodes. The million-node case is opt-in
(`SALMON_TEST_GRAPH_FIXTURE_SIZE=1000000`, with `+RTS -M4g`; the test binary is built with
`-rtsopts` for that): it was run once, every shape walked per node and `Chain` and `Tree 2`
expanded and folded, in about two minutes and 1.1 GiB. *Not run by that spec:* any driver or
measurement (the profiles below do both). `Fan` is left out of the large fold on purpose:
`Dag.record` kept a node's edges as a list it searched on each insert, so one node over a
million others was quadratic there (measured: 1.3 s at 10 000, see the profiles; fixed since,
see "Edge lists" under `Op/Dag.hs`; the spec was not changed to add it back).
`dagOf :: Op -> Dag Extension` builds what `foldDag . evalDeps` builds by visiting each node
once (same nodes, edges and `dagOrder`; first declaration of a colliding `Ref` wins and no
conflict is recorded). It predates the per-node `foldDag` and is kept because it shares no code
with it and does not go through `Dag.record`, which the profiles want to measure on its own.
`Test.GraphScaleSpec` checks it against the fold at sizes up to 25, and `Test.DagPerNodeSpec` at
3 001 nodes of diamond chain.

**Graph profiles (`salmon-ops-recipes/bench/GraphProfiles.hs`, `resources/graph-profiles.md`).**
A `benchmark` stanza (`cabal bench salmon-ops-recipes:graph-profiles`), so neither `cabal build
all` nor `cabal test` builds it. It times each graph operation (expand, fold, `fromMagma`,
`mergeDag`, `stuck`, both walks in both drivers, `startUpkeep`/`stopUpkeep`, rewrites, ledger
reads, outline/selectors/paths, the `serve` loop by the intervals between its own reports, the
`/dag` and `/status` renders, the client model) over seven fixture shapes at growing sizes, with
bytes allocated, and stops a series on a time budget, a timeout or the heap bound. **Each series
runs in a process of its own, and that is load-bearing:** an abandoned step leaves machines or a
loop behind, and in one process everything measured afterwards came out hundreds of times
slower. Operations that read the expansion are sized by occurrences, the others by nodes over a
`dagOf` graph. `--summarise FILE` prints the tables; the raw rows are checked in under
`resources/graph-profiles/`. The findings (all measured on one shared machine, indicative):
`foldDag` was per path (58-node diamond chain: 3.8 s, doubling per diamond, and a `serve`
declaration with it; **fixed since**, see `Op/Dag.hs` below: 100 000 nodes of diamond chain fold
in about 2 s); `Dag.stuck` was quadratic in depth and bounded every concurrent pass and
`startUpkeep` (chain of 3 000: 2 s; **fixed since**, see "`stuck` in one pass" under `Op/Dag.hs`;
rows `stuck-one-pass.tsv`: 2 ms at 3 000, 0.18 s at 100 000); a node with many edges was quadratic in `record`,
`fromMagma`, `transposeOf` and `Query.outline` (**fixed since**, see "Edge lists" under
`Op/Dag.hs`; rows `edge-lists-{before,after}.tsv`); listed paths cost depth per node in time and
memory; `Client.Model.step` was quadratic over a teardown; a supervisor over 100 000 nodes did
not fit in 4 GB. The `foldDag`, `Client.Model.step` and supervisor ones are fixed (see
`Op/Dag.hs`, `Client/Model.hs` and `Actions/Upkeep.hs` below; their before and after rows are
`folddag-per-node-{before,after}.tsv`, `client-step-{before,after}.tsv` and
`upkeep-retention-{before,after}.tsv`). The ordinary suite has a guard (`Test.GraphScaleSpec`): outline,
a selector, listed paths, `fromMagma`, `mergeDag`, `stuck` and the walks over the three sharing
shapes at 600 nodes within a minute each, which tells per-node from per-path and times
nothing. *Not run:* more than one capability, real nodes, a tending supervisor, the HTTP server
itself, and anything above 100 000 nodes except the handful of series in the last table.

`cabal.project.local` (tracked) carries `allow-newer` pins for `dhall-json` against `aeson`/`bytestring`/`text`;
don't remove these without checking the build still resolves.

## Core architecture (salmon-core)

Understanding these four modules (in `salmon-core/src/Salmon/Op/`) is a prerequisite for touching
anything in `salmon-ops*`:

- **`Graph`** (`Graph.hs`) — an algebraic graph (à la the Alga paper), with one simplification: a
  single `Vertices [a]` constructor instead of separate `empty`/`vertex`/`overlay` branches.
  Three constructors: `Vertices [a]`, `Connect g1 g2`, `Overlay g1 g2`.
- **`OpGraph`** (`OpGraph.hs`) — `OpGraph m node = OpGraph { predecessors :: m (Graph (OpGraph m node)), node :: node }`.
  A node centered on itself with an *effectful* recipe (`predecessors`, in monad `m`) for finding
  its dependency graph — this is what lets "create a file" and "turn a server up" be the same
  type despite wildly different dependency depth. `inject` adds a predecessor via `Connect`
  (ordering matters: "must happen before"); `overlaid` adds one via `Overlay` (co-occurring, no
  ordering implied).
- **`Track`** (`Track.hs`) — `Track m n a = Track { run :: a -> OpGraph m n }`, a contravariant/
  divisible functor: "given an `a`, I know how to produce the `OpGraph` that provisions it." This
  is the composition mechanism for builders — e.g. "if you need a database, here's a `Track` that
  turns a DB spec into the ops that create it." `Tracked` pairs a `Track` with a realized value so
  dependent ops can be built via `mapTracked`/`apTracked`/`bindTracked`/`using`.
- **`Eval`** (`Eval.hs`) — `expand :: OpGraph m node -> m (Cofree Graph (OpGraph m node))` walks
  the effectful `predecessors` recipes and materializes the full dependency graph.

`Actions`/`Act` (`Op/Actions.hs`) is the generic "bag of named effects" type; `Actionless` is the
monoidal no-op used so dependency-free ops still typecheck uniformly.

## salmon-ops layer

- **`Extension`** (`Salmon/Builtin/Extension.hs`) is the concrete payload every op in this repo
  carries: `help`, `notes`, a `ref` (dedup identity, see `Op/Ref.hs`), and IO actions `up`,
  `check` (an `IO CheckResult` answering "is my effect already in place", run before `up`),
  `down`, plus `dynamics :: [Dynamic]` for attaching arbitrary typed metadata that can be
  recovered later via `getDynamics`/`collectDynamics` (used e.g. to flatten "remote call" ops out
  of a graph). One more field, `managed :: Maybe (Output -> IO ExitCode)`, is the long-running
  counterpart to `up`: an action that blocks for as long as the node's effect is up and returns
  why it stopped. `Nothing` for nearly every node. It is two fields rather than an
  `OneShot ... | Managed ...` sum on purpose — the sum is the better type and would rewrite all
  106 `up =` sites in the tree for a feature a handful of nodes use. **Only `run serve` honours
  it** (see `Actions/Upkeep.hs`); the one-shot drivers call `up`, so a node with no meaningful
  `up` should throw from it rather than no-op. `Op = OpGraph Identity Actions'` is the type alias used everywhere in node/recipe
  code. Building a node normally goes through the `op :: ShortHand -> Identity (Graph Op) ->
  (Extension -> Extension) -> Op` helper, starting from `noop`/`nodeps`/`deps`. To change one
  node of an existing `Op` (add a `check`, a note, a different `help` to a builtin from outside
  it), use `amendNode :: (Extension -> Extension) -> Op -> Op`: the record update `op` itself
  does, leaving the predecessors as they were. An `fmap` over the `Op` is the hazard it avoids,
  since `OpGraph`'s `Functor` reaches every dependency. An `Actionless` node comes back unchanged.
  Pinned at Layer 0 by `Test.AmendNodeSpec`; `Self.remoteCallNode`, `Qemu`'s graceful `down` and
  `Cloudrun.keptNode`/`noted` use it (same expression, nothing they render changed).
- **`Nodes/Daemon.hs`** is the one builtin that fills in `managed`: a process salmon owns and
  keeps running, for where there is no systemd to hand the problem to (a container, a test
  harness, `specs/salmon-as-init.md`'s supervisor). `runDaemon` is the action, exposed so a node
  wanting more than `daemon` offers (a `check` of its own, dependencies, a richer `ref` key) can
  build on it rather than reimplement the teardown. That teardown is an **escalation, not a
  `cancel`**: signal the process *group*, wait `stop_grace`, then `SIGKILL` and wait again —
  recovered from the removed `Nodes/Supervised.hs` at `f9d7116`, because `withCreateProcess`
  sends `SIGTERM` and waits forever behind a service that ignores it, and because a service that
  forks workers has to take them with it (`create_group` is forced on regardless of what the
  caller's `CreateProcess` said). Its stdout/stderr are drained *while* it runs, not after, or a
  process that fills a pipe buffer blocks forever and looks wedged for a reason nobody can see.
  Its `up` **throws** `NeedsSupervisor` (a one-shot driver has nowhere to put an action that
  never returns, and a node that cannot be brought up should say so); its `down` is `pure ()`
  and that is not an inconsistency — under `serve` the process died when its machine was
  cancelled, and under `run down` this process never held one, so there is genuinely nothing to
  stop. See `Test/DaemonSpec.hs`, which covers exactly the parts a fake `IO ExitCode` cannot:
  signals, groups, and pipes.
- **`Nodes/Detached.hs`** (`detached`) is the one-shot counterpart of `Daemon`: a process that
  outlives the `run up` that started it, stopped later by a `run down` in another process (a
  developer's rig, a bench, a machine with no unit manager). Asked for by a customer who had
  written it themselves. **Needed only in rare situations: the preferred way to keep a process
  running is `run serve` with a `managed` node (`Daemon`), else a systemd unit.** The owner
  accepted the node on that condition, so the module header, the `detached` Haddock and the
  first `notes` line all say it. `up` starts the command in a **new session**, stdin `/dev/null`
  (`Binary.detachedStdin`), stdout+stderr appended to a log file, `close_fds`, optional cwd and
  env overlay, and writes a pid file; it does not wait. Under `serve` the child stays salmon's,
  and a forked `waitForProcess` reaps it. **It reopens the pidfile non-goal of
  `specs/per-node-state-machines.md`, with identity rather than `kill -0`**: the pid file holds
  (line 1) the pid and (line 2, JSON) the start time from `/proc/PID/stat` field 22, the boot id
  and the argv it was started with (and cwd). A process is *ours* only when all of them still
  hold against `/proc` and it is not a zombie; otherwise the pid file is **forgotten (removed,
  `Forgot` reported), never signalled**, and a bare pid is never a record. Stop is `Daemon.Stop`
  (shared type): signal the group (when it still leads it), grace, `SIGKILL`, grace, re-proving
  identity before each signal; `down` throws `StillRunning` if it survived. `check` is `Success`
  for ours-and-as-declared, `Failure` with a reason otherwise: ours but started with another argv
  or cwd is `Drifted`, and `up` stops it (identity-checked) before starting the new one, so a
  changed declaration does not orphan the old process. `detached_restartOnReplacedBinary`
  (off by default) also fails `check` when `/proc/PID/exe` reads `(deleted)`. Env values never
  reach `notes` or the pid file (names only), so an env-only change is not noticed until the
  next restart. Not for a program that rewrites its own argv (a process title): it never reads
  as ours, and `up` would start a second one. Readiness is a `Readiness.waitUntil` after it.
  Linux only. **Layer 0** (`Test/DetachedSpec.hs`, real `sleep`/`sh` children in a temp dir:
  up/skip/down, kill then up, four kinds of unrelated pid file signalled nothing, TERM ignored ->
  group killed, argv drift replaced). **Not run:** a real binary's `run up` exiting with the
  process left behind (the in-process tests only show the new session), a reboot with a stale
  pid file (covered only by a forged boot id), anything under `serve`.
- **Builtin nodes** live under `salmon-ops/src/Salmon/Builtin/Nodes/` — one module per concern
  (Filesystem, Systemd, Debian.Package, Podman, Postgres, WireGuard, Certificates, Ssh, Git,
  Netfilter, CronTask, Rsync, etc). Look at `Filesystem.hs` as the canonical small example of the
  `op` pattern (a value type like `Directory`/`FileContents`, a smart constructor returning `Op`
  that fills in `help`/`notes`/`ref`/`up`/`down`).
  **Shared system directories** (`Filesystem.sharedDir`, ref kind `shared-directory`): created if
  missing, never removed by `down`, for a directory salmon does not own alone (a package's
  `/etc/haproxy`, `/etc/sudoers.d`, `/etc/pgbouncer`, an nginx `conf.d`, or a config directory that
  also holds a pre-provisioned secret). `filecontentsInSharedDir` is `filecontents` with its
  predecessor swapped from `dir` to `sharedDir`; the file node's `ref`/`help`/`notes`/contents are
  unchanged (property-tested). Before, `run down` removed the file and then `dir`'s `down` reported
  the directory `Failed` (and blocked what stood under it), the same defect as the systemd unit
  directory (`Systemd.unitDirectory`, which, like the quadlet `unitDirNode`, keeps its own ref).
  Switched: `Haproxy.configFiles` (`haproxy_config_dir`), `PgBouncer.configFiles` (ini + userlist;
  `/etc/pgbouncer` also holds the pair's `routing.ini` and console passfile, never removed),
  `Nginx.configFiles` (`nginx_sites_dir`), `SreBox.Initialize` (`/etc/sudoers.d/salmon`),
  `Patroni.patroniMember`'s `patroni.yml` (`pat_config_dir` also holds the pre-provisioned
  `pat_secrets_file`), `PgBackRest.configuration`'s config file (its directory also holds the
  `conf.d` include path). What changes for an existing declaration is one predecessor node
  (`directory:<path>` becomes `shared-directory:<path>`), not any rendered file, so nothing restarts;
  under `serve` the old `directory` node is retracted once and its `down` refuses, the same red line
  one last time. Surveyed and **not** changed (data or salmon-owned directories, or keys with no
  `down`, where `dir` refusing is the right signal or the path is the caller's): `Etcd`'s data dir
  and config file, Patroni's `pgConfigDir` (`dir` + `ownedFile`; holds Postgres' config, Patroni's),
  PgBackRest's repo/log dirs, `WireGuard`/`Keys`/`Secrets`/`Podman` auth-file enclosing dirs,
  `PostgresBackup`'s `/opt/salmon/postgres`, `Tar`/`Git`/`Cabal`/`Spago`. Run: Layer 0 only,
  `Test/SharedDirSpec.hs` (a real `upTree`/`downTree` in a temp directory holding a stranger file:
  clean down, directory and stranger left, second down clean; the old `filecontents` shape reports
  `directory` `Failed` in the same setup; QuickCheck: the file node renders as `filecontents` and
  stands on exactly one `shared-directory`; graph shape for haproxy, pgbouncer, nginx, Initialize)
  plus one graph-shape case each in `Test/PatroniSpec.hs` and `Test/PgBackRestSpec.hs`. Not run:
  any of these builtins against a real `/etc`, a package, or under `serve`.
  `Filesystem` has three directory nodes with three `down`s: `dir` removes an *empty* directory
  and throws on any other (a signal that something in it was not declared or did not go down),
  `retainedDir` renames to a timestamped suffix, and **`scratchDir`** (opt-in, ref kind
  `scratch-directory`) removes the whole tree, for contents nobody can declare (logs of child
  processes, pid files, a transient dump; asked for by the projectz verification rig, whose own
  `stateDirectory` did `removePathForcibly` behind a parent-name check). The recursive delete is
  guarded by the directory's identity: `up` creates the leaf itself (never `createDirectoryIfMissing`
  on the leaf, and never adopts a directory that is already there) and writes `.salmon-scratch-dir`
  inside it with the declared path, device and inode; `down` deletes only when the path is, by
  `lstat`, a real directory whose device and inode match that claim, so a copied claim, a directory
  recreated at the same path or something mounted over it are refused. Also refused, at `up` as at
  `down`: relative or `.`/`..` paths, `/` and top-level directories, `$HOME` and its ancestors, a
  symlink at the path (dangling included), and a tree with a directory on another device
  underneath (walked without following symlinks; symlinks inside are removed, never followed). It
  has a real `check` (`Success` only for a matching claim), so a removed scratch directory is put
  back under `serve`. Known gaps: a crash between `mkdir` and the claim write leaves a directory
  that `up` refuses forever (manual `rmdir`, deliberately); something inside deleting the claim
  makes `down` refuse; the device walk and the delete are not atomic. A node declared inside a
  scratch directory must not stand on `dir` of the same path (as `filecontents` does via its
  enclosing directory), since that `dir`'s own `down` fails on the non-empty tree. Run: Layer 0 in
  temp dirs (`Test/FilesystemSpec.hs`: acceptance up/fill/down/down, pre-existing, copied claim,
  symlinks, deleted claim, path refusals, home, and a pin of what `dir` renders). Not run: the
  cross-device refusal (needs a mount) and any use under `serve`.
  (`fileCopyWith`, the same for a copy, came with feature `f5e260b9`: see "Step 4" under `RunAs`.)
  **Owner and mode at creation** (`Filesystem.Ownership`, `dirWith`, `filecontentsWith`; L2 of
  `specs/multi-user-privilege-separation.md`, feature `25b64031`). The spec's open question was
  settled as it leaned: separate `…With` constructors, so no existing call site changes;
  `dirWith noOwnership` *is* `dir` and `filecontentsWith noOwnership` *is* `filecontents` (pinned
  literally and by QuickCheck). `Ownership` carries user and group as names (`Maybe Text`, resolved
  at `up`/`check`, like `FileOwnership`), not `User.Owner` as the spec sketched, because `User`
  imports `Filesystem`; it derives nothing from the unmerged `RunAs` branch (PR #341). A set
  ownership keeps the node's `ref`, `help` and kind (turning a `dir` into a `dirWith` is a changed
  representative of the same node, not a teardown) and adds `owner …`/`group …`/`mode 0o…` notes so
  the change is seen. `dirWith`: parents as `dir`, the leaf by `mkdir(path, mode)`, then opened
  `O_DIRECTORY|O_NOFOLLOW` and `fchown` then `fchmod` (also on an existing directory, so `up` is a
  set); a symlink at the path is refused (`dir` follows it); it has a real `check` (lstat: a
  directory, owner, group, mode) and so no `supReapply`. `filecontentsWith`: never writes into the
  existing inode; a hidden sibling (`.NAME.salmon-new`, stale one removed first) is opened
  `O_CREAT|O_EXCL|O_CLOEXEC` with the mode, `fchown`/`fchmod`ed, written through the descriptor and
  renamed over the path, so the bytes never sit under the process's defaults and a `0400` file can be
  rewritten. Consequences for an existing path: a symlink there becomes a regular file (target left
  alone), hard links stop sharing; with no mode given the old file's permission bits are kept, with no
  owner the new inode is the process's. Its `check` is `checkFileContents` plus owner/group/mode, so a
  mode changed behind salmon's back is rewritten. The `O_CLOEXEC` also keeps the write fd out of
  children (the ETXTBSY shape noted under the test suite), for this path only; `filecontents` is
  unchanged. Run: Layer 0 in temp dirs (`Test/FilesystemSpec.hs`, "Ownership at creation"), as an
  unprivileged user owning to *itself*: exact modes past the umask (0777/0666, which a usual umask
  narrows; the umask itself is not set, it is process-wide), an existing directory fixed, the
  symlink refusal, a 0400 file written/skipped/rewritten, mode drift noticed and restored, mode kept
  when unset, a symlinked path replaced, stale temp cleared, a failed `up` (unknown user) leaving the
  old file and no temp; QuickCheck on rendering and `ownedTempPath`. **Not run:** a `chown` to another
  user (needs root), that no other process could ever observe the intermediate state (asserted by
  construction, not observed), anything under `serve`, and no call site uses these yet (the Postgres
  admin-script migration is the spec's next step).
  `Nodes/Patroni.hs` (`patroniMember`, `specs/pg-patroni.md`) is Patroni as a member: Patroni owns
  Postgres, so nothing in it starts/promotes a cluster or names a primary in a `ref`/`help`/`notes`.
  It uses postgresql-common's layout and **masks** Debian's `postgresql@V-C` unit
  (`Systemd.maskedUnit`) so nothing starts the data directory behind Patroni. Patroni is started on
  a config *directory*: `patroni.yml` is rendered here (fingerprint in `notes`), credentials are a
  pre-provisioned fragment in the same directory that the node only `chown`s and watches. The
  `check` is `GET /health` + `GET /patroni` (`interpretMember`): role reported never judged,
  transitional states `Unknown`, `pending_restart` parsed but not judged (that is the cluster
  config node's, which restarts pending members replicas-first per the spec).
  Two things a real Patroni (4.0.7, first run in `Test/PgBackRestSpec.hs`) required of that layout:
  `pat_pg_hba` is rendered under `postgresql.pg_hba`, not `bootstrap.pg_hba` (a replica never runs
  the bootstrap section, and with the configuration outside the data directory nothing else gives
  it a `pg_hba.conf`), and `pgConfSeed` lays an empty `postgresql.conf` in the config directory
  once (Patroni renames it to `postgresql.base.conf` and dies on the rename, after `initdb`, if it
  is absent). Debian's `patroni` also needs `python3-etcd` to speak to etcd at all.
  `Nodes/Patroni/PreferredLeader.hs` (`preferredLeader`) is the **opt-in** exception to "names no
  leader": a separate node, never pulled in by `patroniMember`, because with supervision on it moves
  the leader back after every failover. `ref` is the scope alone (two preferences for one cluster
  collide as `Conflicting`); the member is in `help`/`notes`. `check` is `GET /leader` on the
  preferred member, else a pure `decide` over `GET /cluster` + `GET /config`: a due switchover is
  `Failure`, an ineligible target is `Unknown` (serve restarts nothing). `up` re-reads the cluster,
  `POST /switchover {leader, candidate}` with basic auth from a pre-provisioned `user:password`
  file read at `up` time, then polls `/leader`; an ineligible target throws `SwitchoverSkipped`
  with nothing sent. Eligibility follows the Zalando operator: with `synchronous_mode` (`true` or
  `quorum`, read from `/config` since `/cluster` cannot show a missing sync standby) only a
  `sync_standby`/`quorum_standby`, never a fallback; otherwise `running`/`streaming`/`in archive
  recovery`; never a `nofailover` member; no leader means wait. `switchoverCandidate` (lowest lag)
  is exported for rolling maintenance. Run: Layer 0 (decision, parsers, properties) and `check`/`up`
  against an in-process warp fake of the REST API (`Test/PatroniPreferredLeaderSpec.hs`). **Never
  run against a real Patroni**: Patroni 4's exact `/cluster` fields, `/leader` codes and the
  `/switchover` auth behaviour are taken from its docs, not observed.
  `Nodes/Patroni/RollingMaintenance.hs` (`rollingMaintenance`, spec "Rolling maintenance of
  members") restarts every member that needs it: `pending_restart`, or a running `server_version`
  (from each member's own `GET /patroni`) below the declared `rm_server_version`. Two nodes, so the
  owner's 2026-09-26 decision is an edge plus a gate: `patroni-rolling-replicas` (replicas only, one
  at a time) and `patroni-rolling-leader` (depends on it, `Window.disruptive`: the switchover and the
  old leader's restart wait for `--maintenance-window`). `ref`s are the scope alone; members,
  addresses and target version are in `notes`. A pure `step` over `/cluster` + `/config` + every
  member's `/patroni` picks one action per observation (no progress file): any doubt (a member
  unreadable, not healthy, undeclared, declared-but-absent, answering under another name or scope,
  no leader, a `standby_leader`) is `Hold` (`Unknown`, nothing sent); then stale replicas by name;
  then a stale leader is switched away from to `switchoverCandidates` (PreferredLeader's policy)
  filtered to up-to-date members, or held with the leader left alone. A restart is `POST /restart
  {"role":"replica"}`, so Patroni itself refuses to restart a member that leads. `up` re-observes
  after each action and treats a `Hold` or the same step as settling for `rm_settle_seconds`
  (`MaintenanceStuck` after); a `Hold` before any action throws `MaintenanceHeld`. A Patroni
  package upgrade is not seen (restarting Postgres does not restart Patroni). Run: Layer 0 (step,
  parsers, properties incl. a simulated run and a run killed after every step) and `check`/`up`
  against three in-process warp fakes (`Test/PatroniRollingMaintenanceSpec.hs`). **Never run
  against a real Patroni or the three-VM harness**: `/patroni`'s `server_version`/`patroni.name`
  and `/restart`'s `role` condition are from Patroni's docs, not observed.
  `rollingMaintenanceAfter`/`rollingReplicasAfter` put the replicas node after given nodes; with `[]`
  they are the old functions node for node (pinned in `Test/PatroniClusterConfigSpec.hs`).
  `Nodes/Patroni/ClusterConfig.hs` (`clusterConfig`, spec "The cluster-wide config node", feature
  `faf72bf8`) is `ALTER SYSTEM`'s replacement: declared DCS keys (`Setting`: a path and a value,
  `Null` = absent; `parameter`, `dcsKey`, `absent`). Three layers, so the owner's 2026-09-26
  decision is edges and a gate: `patroni-cluster-config-patch` (check `GET /config` from the first
  declared member answering, comparing **only the declared keys**, scalars by their text so `"200"`
  = `200` but `"on"` /= `true`; an empty config is `Unknown`; `up` is one `PATCH /config` to that
  member, a wait of `loop_wait` + 2 s, a read-back), then `RollingMaintenance` after it (its
  `cc_restarts` value: pass the same one as any `rollingMaintenance` declared for the scope, so the
  two fold together), then `patroni-cluster-config` on top (check: keys in place **and** no member
  `pending_restart`, an unreadable member `Unknown`; `up` only verifies; `Window.disruptive` so that
  outside a window it is held with the leader's restart rather than failed). `ref`s are the scope plus
  the sorted declared key paths (two declarations owning different keys do not collide); the values
  and members are in `notes`, so **do not declare a secret here**. A **decrease** of
  `max_connections`, `max_prepared_transactions`, `max_locks_per_transaction`,
  `max_worker_processes` or `max_wal_senders` (absent = Patroni's default), or a value there that is
  not an integer, is refused by `up` with nothing sent (`ConfigRefused`): it needs the leader
  restarted in place first, which nothing here does; the operator does it by hand. Run: Layer 0
  (`Test/PatroniClusterConfigSpec.hs`: patch body, comparison, decrease guard, verdicts, properties
  incl. "after Patroni's merge no declared key differs" and "patching twice is patching once", node
  shape/text, and `check`/`up` against an in-process warp fake) and **Layer 2, T4 on a real Patroni**
  (`sandboxTests`, in the serialized heavy group): two members and
  one etcd in one container (Debian trixie's `patroni`, no systemd, no `restapi.authentication`),
  each REST API published to the host (`Harness.withContainerPorts`) and the nodes run from the
  test process with `runUp`. A restart-only `shared_buffers` and an increase of `max_connections`
  are patched; the replica restarts first (`pg_postmaster_start_time` before the leader's), the
  leader moves by the switchover, both show the new values, the top check reaches `Success`; a second
  `runUp` restarts nothing and keeps the leader (T3's half); a decrease is refused and `/config` is
  unchanged. This is the first run of `RollingMaintenance`'s `POST /restart {"role":"replica"}` and
  `POST /switchover` against a real Patroni: both behaved as its docs say.
  **Not run:** T4 on the three-VM harness (Layer 3: blocked, no qemu on the machine it was written
  on), `restapi.authentication` (the Layer 2 cluster has none, so the credentials file path is only
  exercised against the fake), `run serve` and an actual `--maintenance-window`.
  `Nodes/PgBackRest.hs` is the continuous archive (pgBackRest chosen over WAL-G), i.e. PITR, which
  `SreBox.PostgresBackup`'s `pg_dump` cannot give. `pgbackrest.conf` is rendered (no credential:
  bucket keys and the cipher passphrase are a pre-provisioned `*.conf` fragment, only `chown`ed,
  loaded through `--config-include-path`), and every command is a pure argv
  (`stanzaCreateArgs`/`backupArgs`/`restoreArgs`/`archiveCommand`/`restoreCommand`) naming the
  config file and stanza explicitly, so the same words serve a node, `archive_command`, Patroni and
  an operator. Load-bearing: **the repository must be shared** (a mount every member sees, or S3);
  `stanza`/`firstBackup` check the *repository* (`info --output=json`, `interpretStanza`/
  `interpretHasBackup`, readable from any member) but their `up` only succeeds on the current
  primary, so on other members they fail until the leader has done it — nothing names a primary;
  `restoredCluster` never passes `--delta`/`--force`, so pgBackRest itself refuses a non-empty data
  directory and the check leaves a directory holding a cluster alone; the one overwriting command,
  `replicaCreateCommand` (`--delta restore`), is handed to Patroni. `patroniArchive` makes the
  `Patroni.Archive` that `pat_archive` takes: `create_replica_methods: [pgbackrest, basebackup]`
  (`keep_data`, `no_params`), `recovery_conf.restore_command`, and `archive_mode`/`archive_command`
  as *local* `postgresql.parameters` (so they hold on a cluster bootstrapped earlier;
  `archive_mode` then shows as `pending_restart`). `patroniArchiveRecovering` is a custom bootstrap
  restoring a *new* scope to a target (rendered, never run). `backupScript`/`scheduledBackup` gate
  on Patroni's `/primary`, not the spec's `/replica`: a backup from a standby needs
  `backup-standby` and a second pg host, not rendered. `Test/PgBackRestSpec.hs` Layer 2 runs the
  rendered words in a container: PITR to a timestamp on a plain cluster, and two Patroni members
  on one etcd where the second is asserted (from Patroni's log) to have been made by pgBackRest.
  The filesystem nodes themselves and S3 are not exercised there. `Test/PatroniArchiveVmsSpec.hs`
  is T7 on the three-VM harness, driven the same way (pure output over ssh, `Patroni.checkMember`
  from the host): etcd on guest 2, the first member and the backup on guest 1, a configuration-only
  member on guest 3. The repository is *copied* from guest 1 to guest 3 after the backup (the
  guests have no shared mount), so the "every member reads one repository" half is simulated. On
  these 9p-root guests etcd cannot keep its data under `/var/lib` (bbolt's `mmap` fails) nor on
  `/run` (smaller than its 64 MB WAL preallocation); it uses `/dev/shm`. The Patroni harness uses
  its own addresses (`10.99.0.11`-`.13`), apart from the other VM specs' `.2`-`.5`.
  **T1 and T3** (feature `9b894d6f`), `Test/PatroniFailoverSpec.hs`: one scenario (`t1ThenT3`) written
  against a `Lab` (how a member's machine is reached, killed and brought back) and run on two labs.
  Layer 0: `t3Changes` (two observations of the cluster, each member's `/patroni` role,
  `pg_postmaster_start_time()`, Patroni's pid and `patroni.yml`'s digest+mtime, plus the DCS's
  `/config`; every difference is one line naming the member) and `t1Problems` (exactly one leader, not
  the old one, the old one a replica), with properties (no change against itself, order-free, any one
  perturbed field reported once naming its member, the T1 verdict's exact condition), and the
  constraint T3 puts on checks: `interpretMember`'s verdict is the same whatever role is reported
  (property), a rejoining member is `Unknown`, `patroni.yml` names no role. **Layer 2, run** (rootless
  podman, Debian trixie's Patroni, in the heavy group): two members and one etcd in one container as in
  T4, the controller (`clusterConfig` with a reload-only `work_mem`) run up first; the leader's
  "machine" is killed by `SIGKILL` to its Patroni and then its postmaster; the other member leads
  within ttl + loop_wait + 10s (asserted `<= 50s`; 28.3s in the run of 2026-12-18; the time is printed as a `NOTE:`), accepts a write,
  the killed member's Patroni is started again and it rejoins as a replica (pg_rewind) with both rows;
  then the controller is run up again, every `checkMember` and the controller's check are `Success`,
  each `patroni.yml` on disk is byte for byte `renderPatroni`, and an observation 12s later equals the
  one before the pass (no restart, no config write, no role change, `/config` unchanged).
  **What "run up on every member" is not**: no binary declares `patroniMember`, so the member graph's
  `up` is not run anywhere (not in the container, which has no systemd, nor on a guest); what is
  asserted is what it would find (its file node's content in place, its top check `Success`). **Layer 3,
  written, never run**: same scenario on the three-VM harness, etcd alone on guest 2 (so the kill never
  takes the DCS), members on guests 1 and 3 as an enabled `patroni.service` rendered from `unitConfig`
  (without the secrets-watch line `systemdServiceWatching` adds) with Debian's cluster unit masked; the
  kill is `sysrq b` two seconds out with the guest's tap taken off the bridge before it lands (a rebooted
  guest that reached etcd before its lease expired would take the lease back), the revival is putting
  the tap back and `waitForSsh` (now exported). Skipped here: the three `patroni-N` rootfses do not
  exist (built as root by `salmon-patroni-rootfs`), so `requirePatroniVmPrereqs` skips loudly. Not done:
  HAProxy in front ("writes through HAProxy resume"): writes are checked on the new leader directly.
  **T5, etcd quorum lost, and the `failsafe_mode` default** (feature `4b5c5d65`),
  `Test/PatroniQuorumSpec.hs`. **The default is off, Patroni's own**: `renderPatroni` writes no
  `failsafe_mode` (Layer 0 property over varied configs, plus the exact key list of `bootstrap.dcs`), so
  renders are unchanged. Opting in is `ClusterConfig.failsafeMode True`, a DCS key that Patroni applies
  without a restart. `failsafeMode False` is not the same as declaring nothing: it writes the key and owns it.
  The scenario (`t5`) is written against a `QuorumLab` and judges **writes**, tried through each member's
  own Postgres and timed from the loss (`WriteSample`; `readOnlyProblems`, `keptWritingProblems`, with unit
  cases and properties). It does not judge `/patroni`'s role, which lags behind (the T2 finding).
  **Layer 2, run** (rootless podman, Debian trixie's Patroni 4, heavy group): one `--init` container,
  three etcd members on 127.0.0.1 (ports 2379/2479/2579) and two Patroni members. With `/config`
  asserted free of `failsafe_mode`, two etcd members are stopped. No member takes a write after 60s
  (ttl + loop_wait + retry_timeout + 10); the leader's last write came at 16.3s and at 18.0s in the two runs of
  2026-12-19. Quorum comes back and the cluster settles. Then `clusterConfig [failsafeMode True]` is run
  up (check `Success`), the DCS's `/failsafe` key lists both members, and the same loss is repeated. The
  leader takes every write for 90s (51 writes in each run) and the replica takes none. Then the replica's Patroni is
  `SIGSTOP`ped (its Postgres keeps running): the leader stops taking writes (last at 8.8s in both runs), and nobody
  takes any after 60s. Quorum comes back and the cluster settles again. The run takes about 5 minutes.
  **Layer 3, written, never run**: an etcd member on each guest (`/dev/shm`, transient
  `salmon-t5-etcd` unit), members on guests 1 and 3 as `patroni.service`. Quorum loss is stopping the
  units on guests 2 and 3. It is skipped here by `requirePatroniVmPrereqs` (no rootfses).
  **Not run:** etcd over TLS, `restapi.authentication` (the leader's `POST /failsafe` to a member that
  requires auth), three or more Patroni members, a network partition instead of a stopped process, and
  HAProxy in front.
  **Jobs that run on exactly one member** (spec "Nodes that must run on exactly one member").
  `Patroni.pat_tags :: MemberTags` renders a top-level `tags:` section *appended* after everything
  else, and none at all for `noTags`, so an untagged member's `patroni.yml` is byte-identical to
  before (property-tested: the untagged render is a prefix of every tagged one). Predefined
  `nofailover`/`noloadbalance`/`nosync` are rendered only when true; custom tags are YAML strings
  (`customTags` drops reserved names and later duplicates). `dedicatedMember job` = `nofailover` +
  `job: "true"`. `MemberGate`/`memberGateUrl` is what a scheduled command asks on the member's own
  `pat_rest_connect_address` (plain HTTP): `OnLeader` = `/primary`, `ReplicaTagged` =
  `/replica?tag_K=V...`, `dedicatedGate job` the one matching `dedicatedMember job`. Read from
  Patroni 4.0.7's `api.py`/`tags.py` (Debian trixie package, inspected in a container): the query prefix is `tag_`; non-string tag values compare as
  lowercased `str()` (`true`); `/primary` ignores tags; `/replica` is 503 on a `noloadbalance`
  member, so that tag must not be on a dedicated member; a `nofailover` member never bootstraps a
  new cluster nor is elected, so it is a replica or nothing and keeps the tag across a failover of
  the others. `CronTask.gatedCrontask ... (Gate url)` writes the same `/etc/cron.d` file and `ref`
  as `crontask` with `curl -sf -o /dev/null 'url' || { rc=$?; [ "$rc" -eq 22 ] && exit 0; exit
  "$rc"; };` before the command (`%` escaped for cron): only an HTTP error status (curl 22) skips
  silently, anything else (nothing listening, no `curl`) fails the run so cron reports it. The URL
  is in `notes`; `help`/`ref` match the ungated node, and `crontask`'s own render is unchanged
  (`renderCronFile Nothing`, property-tested against the old formula). Not changed: PgBackRest's
  `backupScript` keeps its own `|| exit 0` gate (changing it would change a rendered script), and
  `SreBox.PostgresBackup` (pg_dump) has no gate (its `recentBackup` freshness node is per member
  and would dump everywhere anyway). Run: `Test/SingleMemberJobsSpec.hs` (Layer 0: renders, a pin,
  QuickCheck properties, and the rendered cron command run by `/bin/sh` + real `curl` against two
  in-process warp fakes of `/primary` and `/replica` written to Patroni's code as read: each gate
  opens on exactly one of a leader and a dedicated replica, a closed gate exits 0, nobody listening
  exits 7). Also run against a real Patroni 4.0.7 (Debian trixie, podman): `Test/PgBackRestSpec.hs`'s
  two-member case now declares member `b` as `dedicatedMember "backup"` and runs the rendered cron
  command on both members as `postgres`: `OnLeader` opens on `a` only, `dedicatedGate "backup"` on
  `b` only, an unknown tag on neither, each exiting 0. **Never run**: under a real cron daemon
  (the line is run by `sh -c` after cron's `\%` un-escaping is imitated), across a real failover,
  or with the REST API on TLS (not supported).
- **`Actions/UpDown.hs`** implements graph execution. Both directions run the same way: `expand`
  the `OpGraph` to a `Cofree Graph`, collapse that to a `Ref`-keyed DAG with `Salmon.Op.Dag`
  (below), then walk it. `upDag` walks it in dependency order — a node is applied once everything
  it depends on is done — evaluating `check` to decide `Skip` vs `Eval`+`up`. `downDag` walks the
  same structure the other way, running `down`. `upTree`/`downTree` are the expand-fold-walk
  wrappers over an `Op`. Both return `IO Bool`, `False` iff anything failed or was blocked.
  A node appears **once** whatever number of paths reach it, so there is no per-occurrence
  report; a `Ref` reached from two differently-described nodes is reported `Conflicting` (see
  `Op/Dag.hs`).
  Failure is contained in whichever direction the walk runs. Going up: `up` throwing is caught,
  reported `Failed`, and everything that (transitively) depends on it is `Blocked` instead of
  being evaluated against an unmet precondition — see "Conventions for node authors" below for
  what that means for how `up` must be written. Going down it is the mirror: a failed `down`
  leaves that node *still standing*, so every one of its predecessors is `Blocked` (unsafe to
  pull a dependency out from under a node that's still up), and a predecessor is blocked if
  *any* of its dependents was — one failure contains a whole still-standing sub-DAG.
  Walking the dependants direction is what teardown needs and is the reason the DAG carries both:
  a node must go down only after *every* node depending on it has, which for a predecessor shared
  by several dependents (the directory two files live in) a naive top-down walk gets wrong — it
  would remove that directory at the *first* dependent reached (a real "directory not empty" bug
  this used to have). A node's own `check` is never consulted for teardown (it answers "does my
  effect still need creating", which isn't the question a teardown asks), so there's no per-node
  "skip if already gone". If an edge set describes a **cycle**, the nodes on it never become
  ready; they're reported `Blocked` at the end of the walk rather than silently skipped.
  Both take an optional `Gate ext = Act ext -> IO Requirement` via `upTreeWith`/`downTreeWith`
  (or `upDag`/`downDag` directly) — a *caller*-supplied "does this traversal want to touch this
  node at all", asked before (and short-circuiting) the node's own `check`, and reported as a
  `Skip`. `upTree`/`downTree` are those with a gate that wants everything; the only real user is
  `Actions/Serve.hs` (below), which walks the union of several seeds' nodes and must leave other
  seeds' alone.
  **An asynchronous exception is not a node's failure.** Every place a driver runs a node's
  `up`/`check`/`down` catches through `UpDown.trySync`, which re-throws anything under
  `SomeAsyncException` (`cancel`'s `AsyncCancelled`, `killThread`, a `timeout` around the pass)
  and returns only synchronous exceptions as the `Left` that becomes `Failed`/`Failure`. Was a
  defect first: all three sites in `UpDown`, the two in `Concurrent` plus its per-node backstop,
  and the three in `Upkeep`'s machines (`up`, re-apply, `down`) used `try @SomeException`, so a
  cancel landing inside a node was reported as that node's `Failed` and the walk carried on
  (budgetz's control plane did not stop on SIGTERM and re-threw from its reporters as a
  workaround). Now the pass ends with the exception: sequentially it propagates out of
  `upDag`/`downDag`; concurrently `forConcurrently_` cancels every other node's thread and
  re-throws; an upkeep machine dies with it (`restarting` already let async through, so it is
  reported `Escaped` by `stopUpkeep`, not restarted). Synchronous failures, containment and
  `Contained` are unchanged. Consequence: an `up` that itself re-throws an async-typed exception
  synchronously (e.g. `wait` on an `Async` someone else cancelled) now ends the pass rather than
  failing the node, as with `UnliftIO.tryAny`. `Guarded`'s precondition `try` and `StatusSink`
  already did this and were not touched.
  **Run (Layer 0 only):** `Test.AsyncInterruptSpec` (cancel inside `up` for `upDag` and
  `upDagConcurrent`, inside `down` for `downDag` and `downDagConcurrent`, inside `check`; a
  `timeout` around `upDag`; a synchronous failure still `Failed`/`Blocked` in both drivers; an
  upkeep machine killed inside `up` reports no `Failed` and ends `Escaped ThreadKilled`), with
  `ContainedSpec`, `ConcurrentSpec`, `UpkeepSpec`, `UpDownTextSpec` through `cabal repl` of the
  test suite (109 passing); the seven interruption cases were also run against the unfixed drivers
  and all failed. **Not run:** `serve` being stopped mid-pass, a real binary on SIGTERM, budgetz's
  reporters without `rethrowInterruption`.
- **`Op/Contained.hs`** (with `Extension.contained`, used as `amendNode contained op`) is a node whose failure
  is reported but fails nothing beyond itself: a `Contained` marker on `dynamics`. **Going up only**, in both
  `UpDown.walk` and `Concurrent.walkConcurrent`: a marked node that failed or was `Blocked` releases its dependants
  as if it had succeeded (the concurrent driver keeps it out of `failedVar`, which is what neighbours read). After
  the walk, `UpDown.reportContained` takes every node that did not come up and computes `Contained.containment`:
  the least set holding the marked ones and every other one whose dependants (at least one) are all in it. Each
  is reported `Contained` (after its own `Failed`/`Blocked`, in `dagOrder`), and the pass returns `True` iff
  that is all of them. Load-bearing: the *least* fixed point (a cycle never contains itself, so a cycle still
  fails the pass); a node with a dependant that came up cleanly is not contained (only a marked node lets a
  dependant run); a node that explicitly depends on something *inside* the section (below the mark) is blocked
  and fails the pass as before. Teardown is untouched (`const False`): a marked node whose `down` failed is
  still standing and blocks its predecessors. The marker is filtered out of `Dag.Representative` like a pass
  phase (pass policy, not identity): marking renders nothing different and restarts nothing under `serve`, and
  two declarations differing only in the mark are not `Conflicting` (last writer wins). `upDag` and
  `upDagConcurrent` gained a `HasField "dynamics"` constraint to read the mark. New report `UpDown.Contained`
  (`kind: "contained"`, JSON and `UpDownText`; openapi `UpDown_contained`/`UpDownUntagged_contained`; goldens
  in `ReportJsonSpec`, `UpDownTextSpec`); serve's recorders ignore it (the node is already `Errored`/`Blocked`);
  the web UI shows it by its kind, and `Client.Model` (and the Rust port) keep the node's convergence and record
  `contained` as its last kind. `run up` prints `run up: N node(s) failed or were blocked inside a contained
  section; not counted against this pass` on stderr after the pass when N > 0, and exits 0 if that was all.
  **Not done:** `serve`'s `ConvergeStop` still counts a contained failed node as remaining (it is `Errored`),
  so `serve --once` exits 1 and the status sink says incomplete; Upkeep's machines do not read the mark (under
  supervision a dependant still waits for a failed contained node); no builtin or recipe uses it yet.
  **Run (Layer 0 only):** `Test.ContainedSpec` (the pure fixed point incl. a cycle; both up drivers: a failure
  under the mark blocks nothing and passes, the marked node failing itself, an explicit dependant inside the
  section is blocked and fails the pass, no mark is unchanged behaviour, a clean pass says nothing; teardown
  unchanged in both drivers; representative unchanged), plus `ConcurrentSpec`, `ReportJsonSpec`, `ServeApiSpec`,
  `UpDownTextSpec`, `DagSpec`, `DagPerNodeSpec`, `PassPhaseSpec`, `WindowSpec`, `ServeSpec`, `ClientModelSpec`,
  `ServeEventsSpec`, run together through `cabal repl` of the test suite (413 passing). **Not run:** the CLI's
  stderr line and exit code on a real binary, `serve` with a contained node, the Rust client (fixtures not
  regenerated).
- **`Op/Window.hs`** is the maintenance-window `Gate`: a pure `Window` value (`[Day:]HH:MM-HH:MM[@+HH:MM]`,
  crossing midnight allowed, fixed UTC offset since there is no tz database) and `windowGate`, which
  `Skippable`s every node marked `disruptive` (a `Dynamic` marker, like `Supervision`) outside all windows
  and tells a callback when the next opens. The window belongs to the *invocation*, the opt-in to the node.
  Under `run up` (`--maintenance-window`, repeatable; `--override-window`) a held node is a `Skip`,
  not a failure, so it does not block dependants.
  `run serve` takes the same two flags. The long-running drivers ask `holdOf :: Windows -> ext -> IO Hold`
  (`Windows` = spans + clock + `windowsRecheck`, 60s from `windowsAt`; `noWindows` is the old behaviour, and
  the clock is read only for a `disruptive` node). Entry points: `Serve.serveObservedWith`/`serveSayingWith`
  and `Upkeep.startUpkeepWith`; the old names pass `noWindows`. **Only bringing a node up is held**, never a
  teardown (same as `run down`). In serve's pass, `gateFor` asks the windows last, only for a node it would
  otherwise apply. A held node is filed in a per-pass `heldNow` map, and `recorder` drops its `Skip`
  instead of recording it `Converged` or printing it, saying `Tended (Upkeep.Held act until)` instead. The node stays outstanding:
  `ConvergeStop` counts it as remaining. `NodeState.nodeHeld :: Maybe (Maybe UTCTime)` is set by that gate and
  by a machine's `Held` report, and cleared by `setConvergence` (any later record). `status` appends
  ` [held by maintenance window until T]` to the summary line and the JSON gains `held_until` (both only
  while held, so nothing else renders differently). In Upkeep, `attemptFrom` asks `ctxHold` before acting.
  When held, the check is still consulted (an effect already in place settles as usual). Otherwise
  `heldBack` says `Held` once, leaves `Status` and `Tally` alone (like `awaiting`, so a never-up node's
  dependants keep waiting), and re-asks every `ctxRecheck`. It goes ahead with its original `Intent` once a
  window is open. `Recheck` re-asks now; **`Force` goes through a closed window**. An `up` already
  running is never interrupted when a window closes: the question is asked before an `up` starts. An
  adopted machine keeps the windows it started with. A held node is re-applied by its machine only while
  supervision is on and the loop is idle. With `supervise off` it waits for the next `converge` inside a window,
  and with `autoconverge off` it is untended like any other pending node. Openapi: `Upkeep_held`/
  `UpkeepUntagged_held`, `NodeState.held_until`; goldens `Upkeep.Held` (with and without an opening) and
  `Serve.StatusReport (held by a maintenance window)`.
  **Run (Layer 0 only):** `Test.WindowSpec` (holdOf; Upkeep: waits/says Held once/applies when an injected
  clock enters the window, a satisfied node is not held, `Force` goes through; serve: a pass holds the node
  with `nodeHeld` and not `Converged`, `status` text says until when, the idle machine applies it once the
  clock moves into the window), plus `ReportJsonSpec`, `ServeApiSpec`, `UpkeepSpec`, `ServeSpec`, `ServeModelSpec`,
  `ServeEventsSpec`, `ServeSocketSpec`, `ServeHttpSpec`, `StatusSinkSpec`, `ClientModelSpec`, `ConcurrentSpec`,
  `PatroniRollingMaintenanceSpec` unchanged and passing. **Not run:** the CLI flags on a real `serve` binary,
  a real wall-clock window, the web UI/TUI/Rust client (none renders `held`/`held_until` yet: `Client.Model`
  only records a machine's `held` as the node's last kind and ignores the pass's `tended` one, and
  `rs/fixtures` were not regenerated), a qemu/Patroni rolling maintenance under `serve`.
- **`Builtin/Guarded.hs`** (with `Op/Guard.hs`, the part `Dag` and `Upkeep` can import) is the pattern for an
  operation that cannot be undone, written once as a combinator over an existing node:
  `guarded :: Guarding -> IO Precondition -> Extension -> Extension`. Three rules.
  **Preconditions are in `check`**: effect absent and preconditions unmet is `Unknown`, and a satisfied check
  outranks them (an upgrade that happened is done). They are asked again at the top of `up`, which throws
  `PreconditionUnmet` instead of acting, because the one-shot drivers map `Unknown` to "run `up`": under `run up`
  the operation is *refused and reported failed*, and its dependants are `Blocked`. A probe that throws counts as
  unmet. **A failure parks**: `guarded` sets `supGiveUpAfter` (one, unless `guardingAttempts` says otherwise) on
  whatever `Supervision` the node already declared. **Siblings hold still**: `guardingHolds` is an explicit list
  of `Ref`s, carried on `dynamics` as a `Guard` (rendered by value in `Dag.showDynamic`, so a changed hold set is
  a changed representative).
  The hold set is explicit and not read off the graph, deliberately: an edge keeps a dependant from coming up
  *before* the node, but says nothing to a node that is already up, whose machine would notice its effect
  disturbed mid-operation and put it back; and the nodes to hold are usually not dependants at all.
  What `Upkeep` does with a node carrying a `Guard` (and nothing changes for a node without one):
  a `Consult`ed check answering `Unknown` *waits and looks again* (`awaiting`, said as `NextLook _ Unknown _`, on
  the doubling ladder; `Recheck` looks now) rather than acting, asked before the node says `Upping`, with the
  `Status` left unsettled so dependants keep waiting; a `PreconditionUnmet` thrown by `up` is reported `Failed`
  (the `Eval`/`Failed` pairing is kept) but **not counted** toward giving up; before `up` runs, `holdSiblings`
  claims the hold set in one STM transaction (`Under.underClaims`: held node to holders), posts `Pause` to each
  member's mailbox, and **waits until each has actually stopped** (`machinePaused`), since a sibling in the middle
  of its own `up` only reads its mailbox afterwards; `Resume` is posted when the operation completes, is parked,
  turns out not to be startable, or its machine leaves by any route (`restarting`'s `finally`). A failure that
  will be retried keeps the siblings held through the backoff. Three rules there are load-bearing: a node that is
  itself held claims nobody (two operations naming each other serialize instead of deadlocking); a sibling already
  paused by an operator is neither paused nor resumed by the hold, and one held by two operations resumes when the
  last lets go; a name no machine here is tending up is skipped. An operator's `Resume` to a held sibling is
  obeyed. `Force` does not bypass preconditions (it overrides the check, `up` asks again). One side effect on
  existing nodes: a node that has given up now honours `Pause` like every other state (it used to ignore it), so
  a hold can count on it.
  **Not done, and it matters under `run serve`:** the park lives in the node's machine, and `serve` rebuilds
  one-shot machines on every command (`stopTending`), so there the latch lasts until the next command, after
  which the node gets a fresh tally; a convergence pass is one-shot, so it pauses nobody and its failed attempt
  is `Errored`, not parked. Preconditions are enforced on both paths. Making the park survive a command needs a
  `serve`-side record and a gate verdict that blocks dependants (a `Skip` would let them proceed), which is its
  own piece of work, as is showing "parked" as its own state in `status`/the status sink. No report says *why* a
  sibling was paused. `managed` nodes are not guarded. No builtin uses `guarded` yet.
  Run: `Test/UpkeepSpec.hs`'s "a guarded operation" group, Layer 0, in-process. Never run against a real
  cluster, and not under `serve`.
- **`Actions/Concurrent.hs`** is the same two walks with one thread per node. Each node gets a
  `TVar Status` (`Op/Status.hs`) and blocks on `waitStability` over its neighbours — dependencies
  going up, dependants coming down — so STM's `retry` does the scheduling: no counters, no
  ready-queue, no wakeup channel. `Status` also carries a monotonic `statusEpoch`, bumped when a
  settled node unsettles, because `Stability` only answers "where is it now" and something
  watching a neighbour for *departures* needs "did it move while I wasn't looking": a node that
  fell over and recovered between two readings is `Stable` at both of them, and STM keeps no
  queue of what happened in between. Same `Report` stream, same `IO Bool`, same failure containment
  as the sequential drivers. Three things it has to do that they don't: every `runReporter` goes
  through one `MVar` (the caller's reporter isn't assumed thread-safe, and interleaved multi-line
  reports are garbage); `Dag.stuck` is consulted **before** the walk, because a thread waiting on
  a node in a cycle never wakes rather than being noticed at the end; and failure containment
  lives in a `TVar (Set Ref)` beside the statuses, not in `Status`, with "record the failure" and
  "settle" in one transaction — `waitStability` deliberately can't see whether a neighbour
  succeeded, since the two drivers answer "proceed past a failure?" differently.
  **`serve` converges through this, so convergence is parallel and unbounded**; `run up`/`run
  down` stay sequential. The only protection against two nodes contending for one resource is an
  edge between them (or a collection rewrite that makes them one node) — there is no concurrency
  cap, deliberately. `Op/Mailbox.hs` is the push side: a bounded per-node queue of `Instruction`s
  (`Force`/`Satisfy`/`Recheck`/`Pause`/`Resume`) that drops the oldest on overflow and reports
  the drop. See milestone 6 and `Test/ConcurrentSpec.hs`.
- **`Actions/Upkeep.hs`** is the *continuous* driver: a node is not applied once, it is
  **tended**. Same ordering (`waitStability`), same `Report` vocabulary (wrapped in
  `Upkeep.Acted`), but it does not return — each node runs `WaitUp/Upping/Up` (or
  `WaitDown/Downing/Down`) and keeps asking whether its effect is still there. The steady
  state is a check on an adaptive delay: doubling to a 60s cap while the effect is there,
  halving to a 500ms floor when it is not. Five things to know before touching it.
  **`Down` is terminal and `Up` is not** — `check` answers "does my effect need creating",
  and nothing answers "is it still gone", so a downkeep machine that arrives exits while an
  upkeep machine that arrives has only started. **`Unknown` restarts nothing**: the one-shot
  drivers map it to `Required` (safe over one pass of an idempotent action), but a loop that
  did the same would re-run `up` at the delay floor forever. **`Immaterial` is not even
  polled**: it is the verdict from a node with no `check` — the default, and so nearly every
  node in the tree — and it says asking costs what applying costs, which leaves nothing
  cheaper to put on a timer. Such a node *parks*: one look to learn it (what a machine knows
  on the way in is that its `up` ran, not what a check would say), then it blocks on its
  mailbox, its demoting dependencies and its own action, with no delay ladder at all. It is
  still reachable by `Force`/`Recheck` and still bounced by a `RestForOne` dependency; it has
  only stopped asking a question nobody wrote an answer to. A node may opt out of parking with
  `supReapply`: instead of blocking, it re-runs `up` on the same ladder — inverted, now a rate
  limit on how often `up` reruns rather than on how often a check is asked. Sound only for an
  `up` that is genuinely cheap *and* genuinely idempotent (`Filesystem.dir` is the node it
  exists for; a build or a clone is not), ignored for a node holding a running action (whose
  `up` throws by convention), and deliberately outside the `unsettle`/`WaitUp` path so a
  successful reapply never bumps `statusEpoch` and never fires a `RestForOne` watcher — a
  reapply is not the node going away and coming back, so nothing should be told it did. A
  reapply that *fails* rejoins the ordinary failure machinery (`supRestart`, `supGiveUpAfter`)
  exactly as a one-shot `up` failure would. See (R9) and `Test/UpkeepSpec.hs`'s `supReapply`
  group. **A failing `up` backs off** (doubles) while a *vanished effect*
  tightens (halves); only the latter is evidence to look sooner. **Failure is waited out, not
  contained**: where a one-shot pass reports `Blocked` and ends, here the dependency's own
  machine is still retrying, so the dependant keeps waiting and proceeds the moment it
  recovers. And **`Standing`** — the caller says whether a node is already where it wants to
  be, because a supervisor is normally started right after something else did the work, and
  a node with no `check` would otherwise have that work done again immediately.
  `Recheck`/`Pause`/`Resume` finally mean something here. See milestone 7 and
  `Test/UpkeepSpec.hs`.
  **Writing an `UpkeepSpec` case (two load-only flakes, fixed 2026-10-16).** `Eval` is said
  *before* `up` runs and `Done` after, so a case that reads something `up` writes (a counter,
  a flag) must `await` `donesOf`, never `evals`/`evalsOf`: seven cases (pause/resume, failing
  dependency, vanished effect, `Always` on `Completed`, dependant waits, demoted dependant,
  `supReapply` re-runs) awaited the `Eval` and read the counter before the `up` had bumped it,
  which only loses under load. And a case whose `up` blocks on a gate must open the gate on
  the way out (`finally (tryPutMVar gate ())`): `stopUpkeep` waits out an `up` in flight, so a
  failed assertion with the gate shut becomes a 10s "timed out" that hides it. "A sibling in
  the middle of its own up" had both: its operation's precondition was met from the start,
  so under load the operation could claim the replica before the replica's machine began,
  pause it in `WaitUp`, run, and release it into the blocking `up` (assertion fails, teardown
  hangs). The precondition is now unmet until the replica's `Eval` is seen, then met plus a
  `Recheck`. Its 300ms sleep is kept: it waits for a non-event, so it can only let a bug
  through, never flake. *Run:* `UpkeepSpec` + `ServeEventsSpec` alone (test `Main` cut to the
  two, restored), 20-core host, 20x under 40 `yes` hogs before (6 failing runs: pause/resume
  2, sibling 2 as timeouts, failing dependency 1, vanished effect 1, demoted dependant 1, one
  run with two) and 20x under 40 plus 30x under 60 hogs after (0). `ServeEventsSpec` (ring
  gap, the flaky-check case) failed in none of the 70 runs; its ring fix is in the
  "Startup window" note below. The full Layer 0 suite was not re-run under load for this change.
  A node with a `managed` action runs the same three states with one difference: `Up`
  additionally races the *action itself*, so the `ExitCode` it eventually yields is what the
  restart policy reads instead of a `CheckResult` (`Always`/`OnFailure`/`Never` mapped the
  systemd way, which is only expressible because something can tell `exit 0` from `exit 137`).
  Four things about that path are load-bearing. **The check is consulted before the policy** —
  a process that exits 0 because it daemonised is still up, and nothing else can say so; that
  one ordering handles double-forking for free. **The action runs under `withAsync`**, so
  cancelling the machine cancels the action and whatever bracket it is built from does the
  killing — which is the whole teardown story, and why `Nodes/Daemon.hs` needs no pid table.
  **A machine holding an action ignores the halt flag**: stopping a supervisor means "stop
  tending", so such a machine is *kept* (`Upkeep.Kept`) and adopted by the next supervisor
  rather than wound down — otherwise typing `status` would restart every service. And a
  `Settled` claim is **never** made about a managed node, because `Settled` means "the effect
  persists on its own" and a managed effect does not persist without its machine.
  One more ordering rule belongs to the same family and points the other way. When a node is
  sent back by a `RestForOne` dependency, **a machine that was holding the effect re-applies
  without consulting its check, and one that was not, consults**. Leaving `watch` cancels the
  action, so the effect is certainly gone and any check saying otherwise is stale by
  construction — a pidfile, a port something else holds, a log file that exists because the node
  ran earlier — and believing it would settle the node into `Up` holding nothing at all. The
  discriminator is *holding it right now*, not "has a `managed` action": a node whose action
  forked and exited is watched from `resting` as an unowned effect, and re-applying that one
  would start a second copy of something already running.
  Failure accounting lives in a per-machine `Tally` (consecutive failures, plus when the node
  last reached `Up`), which is what makes `supGiveUpAfter` usable: without `supStableAfter`
  resetting it, a service that falls over once a day reaches any finite limit eventually. A node
  that has given up is *parked*, not gone — `Force` or `Recheck` starts it over. See milestone 8.
  Lastly, **a node leaving `Up` can take its dependants with it**, though by default it does not.
  A dependency whose author wrote `supStrategy = RestForOne` sends every dependant that had
  reached `Up` back to `WaitUp`, to be brought up again on top of whatever it turns into —
  Erlang's strategy of the same name read along dependency edges, and a config file is the case
  for it. Four things make that affordable and are load-bearing. **It is opt-in on the node that
  goes away**, so a machine with no such dependency subscribes to no statuses at all and the
  whole watch is skipped rather than being a branch that never fires; the thundering herd simply
  does not arise. **The watch compares `statusEpoch`, not `Stability`**, or it would miss every
  departure short enough to matter — a rewritten config file is back in milliseconds. **It
  remembers which `TVar` that epoch came from**, since under `serve` a dependency gets a new
  machine on every command, and comparing across the two would read as a departure every time
  anyone typed anything. And **a dependency that has not been seen settled up yet cannot demote
  anybody**, which is what stops this undoing `Standing`. A second demotion inside the node's own
  `supStableAfter` is dropped (that is a flap, not a change); an isolated one is always honoured,
  whenever it comes. The cascade needed no code: a demoted node is itself no longer up, which is
  all a dependant of *it* that opted in has to see. See milestone 9.
  One structure exists only for adopted machines. `Upkeep.Under` is everything that belongs to a
  machine's *supervisor* rather than to its node — the statuses, the failure set, the neighbour
  lists, the halt flag — behind a `TVar` that `startUpkeep` rewrites on adoption. Without it an
  adopted machine watches state nobody maintains any more: it never sees a dependency move, it
  records its failures where no dependant reads them, and the first time it takes a path that
  heeds the halt flag (which, before `RestForOne`, it never did) it reads one that is
  permanently set and quietly exits, orphaning the process it holds.
  **What a machine costs to keep is its thread's stack, so nothing deep may run on it.** A
  machine's resting stack is 15 frames, under the runtime's first 1 KiB chunk; a thread that
  ever goes past that chunk is moved, frames and all, onto a `+RTS -kc` chunk (32 KiB) and
  stays there, since a machine never returns past those frames. `registerDelay` did exactly
  that: the insertion into the runtime's timer queue runs on the caller and deepens with the
  number of timeouts outstanding, so from about a thousand tended nodes up nearly every machine
  held 32 KiB (`STACK` was 949 MB of 1.05 GB live at 30 000 nodes; 100 000 did not fit in
  4 GB). Every nap's timeout is now registered by `napTimer` on a short-lived thread of its own
  (one `forkIO` per nap; the watchdog's single loop still calls `registerDelay` itself). After:
  about 3.9 kB live a node at 30 000 (`STACK` 27 MB), and 100 000 settled nodes in about 1 GB.
  The one other cost per nap is that thread; nothing else changed. `supervisorThreads` exposes
  the machines' threads for a caller measuring them. *Guarded by* `Test.UpkeepRetentionSpec`
  (clones every machine's stack at 3 000 nodes and compares with a fresh thread's; fails
  without the change, 2 500 to 2 750 of 3 000 machines at 4 093 words), with a unit case per
  fixture shape and a QuickCheck property (random graphs up to 40 nodes, a random script of
  `Recheck`/`Force`/`Satisfy`/`Pause`/`Resume`, checked for convergence, dependency order by a
  causal log of `check`/`up` entries, no unforced `up` under a satisfied check, and a clean
  stop). Anything new that runs on a machine and recurses with the size of the graph (a `Map`
  built there rather than in `startUpkeep`, a fold over every node) brings the 32 KiB back.
  Measured: `startUpkeep`/stable/`stopUpkeep` in-process over no-op nodes, before and after,
  `resources/graph-profiles.md` "Finding 6". *Not run:* real nodes, failing or restarting
  nodes, managed nodes beyond the benchmark's hold/adopt series, `+RTS -N`.
- **`Op/Supervision.hs`** is the per-node policy the above reads: `Restart`
  (`Always`/`OnFailure`/`Never`, default `OnFailure`), a `Strategy`
  (`OneForOne`/`RestForOne`, default `OneForOne`) and an optional watchdog, carried on
  `dynamics` rather than in a new `Extension` field — the same channel, and for the same
  reason, as `Package` and the collection rewrite. Three things that buys: nothing changes
  for the many nodes with no opinion, "a node that declares no watchdog is never considered
  wedged" is just `getDynamics` returning `[]`, and it is one line to add. Untyped and
  unenforced, so two conflicting policies on one node get a magma-conflict's treatment: take
  the first, report the rest. The policy reads a `CheckResult` for a node whose effect persists
  on its own and an `ExitCode` for one that owns a process. Two more fields exist only for the
  latter's sake: `supStableAfter` (having been up this long forgets the previous failures) and
  `supGiveUpAfter` (stop after this many consecutive ones, default never). `supStrategy` is the
  one field authored for somebody else's benefit — it says what this node's *going away* does to
  the nodes standing on it, and it goes on the config file rather than on the six services
  reading it, because only the file's author knows the content is load-bearing. Its default is
  the opposite kind from `supRestart`'s, deliberately: putting a node back is an active choice
  about that node, while bouncing its dependants is a decision about other people's nodes, so
  nothing happens until somebody says it should. `supReapply` is the field that opts a node out
  of parking on `Immaterial` and into re-running `up` on the loop instead — see
  `Actions/Upkeep.hs`'s summary above for what it does and why it is narrow; `Filesystem.dir` is
  the one builtin that sets it. Prefer amending `defaultSupervision` to spelling out every
  field — the record has grown three times now and will again.
  The watchdog only ever *reports*: killing a wedged `up` would need a bracket the node does not
  necessarily have.
- **`Op/Dag.hs`** is that collapse, lifted out and made pure: `foldDag` turns an expanded
  `Cofree Graph (OpGraph m (Actions ext))` into a `Dag` — one representative per `Ref`
  (`dagNodes`, the *magma*), `dagDependencies` **and** `dagDependants` (the direction the
  `Cofree` cannot answer and a teardown needs), and first-seen `dagOrder`. Two things it does
  that the old inline version didn't. First, edges from *every* occurrence of a node accumulate
  rather than only the first one's, which is what makes folding a second graph into an existing
  `Dag` (`mergeDag`) a merge rather than a replacement. Second, because a `Ref` is
  *location-addressed* — `mkRef` hashes a kind tag plus an author-chosen identity key, so an
  equal `Ref` means "the same effect site", not an equal node — two declarations can collide on
  one node; **last writer wins**, and the representative that lost is recorded in `dagConflicts`
  and reported by `downTree` as `UpDown.Conflicting`. The comparison behind that is
  `sameRepresentative`, on the only fields that *are* comparable (`shorthand`/`help`/`notes`/the
  rendering of `dynamics` — `up`/`check`/`down` are functions, and `Dynamic` renders as its type
  alone by default). One exception: `Salmon.Op.Supervision.Supervision` is rendered by value
  (`Dag.showDynamic`), specifically so a re-declaration that only changes a node's supervision
  policy is a differing representative and is not silently adopted by
  `Salmon.Actions.Upkeep.startUpkeep` with its old policy still in force (see (I5) in
  `specs/per-node-state-machines-remaining.md`). It is still a heuristic — every other `Dynamic`
  payload is unaffected — but strictly more than the zero available before. See
  `specs/per-node-state-machines.md` milestone 2 and `Test/DagSpec.hs`.
  **`foldDag` is per node, under a precondition.** It used to visit every *occurrence* (one per
  path from the root), which is exponential in stacked diamonds. It now recognises an occurrence
  by its *top*: its `Ref`, its act as far as the conflict test can tell, and the deduplicated
  list of its effective predecessors' `Ref`s. An occurrence whose top was already walked is not
  walked again, **and neither is anything below it**. That is only right for **coherent
  declarations**: any two occurrences with the same top have as many effective predecessors as
  each other, with the same tops, one for one in order (so, by induction, the same tree all the
  way down, up to the conflict test, which is assumed to be an equivalence). Nothing checks
  this: checking it is the per-path walk. A graph built by calling the same functions with the
  same arguments is coherent; so is `Test.GraphFixture`, colliders included. On a coherent
  expansion the nodes, both edge maps (order included) and `dagOrder` are what the old fold gave,
  each representative is one the conflict test cannot tell from the last occurrence in the tree
  (a second, backward walk settles that for contested `Ref`s only, since the last one may sit
  below a skipped occurrence), and the same `Ref`s are contested by the same declarations.
  **Two accepted differences (owner's decision, 2026-10-11).** (1) *Conflicts are one per
  declaration that lost, not one per flip:* a contested `Ref` with n distinguishable
  declarations gives n-1 `Conflict`s, each with the final representative as `conflictKept`; the
  old fold recorded one each time the representative changed, so 2k-1 for a node and its
  collider under a parent reached by k paths, and `run up`/`down` and `serve` printed that many
  `Conflicting` reports. With three or more declarations the pairs differ too (old: b over a, c
  over b; now: c over a, c over b). `mergeDag`/`record` are unchanged and still record one per
  replacement. No JSON golden, `/openapi.json` entry or UI code depended on the count; `Serve`
  keeps the newest conflict per `Ref`, whose `conflictKept` is the final representative as
  before. (2) *An incoherent declaration hides what is below it:* a unit declared twice with the
  same description, each over a file with the same path but different content, has two
  occurrences with the same top; the second is not walked, the second file is never met, **no
  `Conflicting` is reported and the first file is the representative** (it was the last). Nodes
  and edges that exist only below such an occurrence are missed the same way. Making the upper
  declarations differ in anything `sameRepresentative` sees (or in their predecessor `Ref`s) has
  both walked. This is pinned as a known difference in `Test.DagPerNodeSpec`
  (`hiddenBelowLookAlikes`, `prop_hiddenConflictIsLost`), not as wanted behaviour. With
  `\_ _ -> True` as the test, which declaration of a `Ref` is kept is unspecified (one of those walked;
  it was the last occurrence). **Cost:** one visit per distinct top plus one look at each of its
  predecessors, and a look at a predecessor reads *its* predecessors' `Ref`s, so it is
  dependencies x their dependencies per node (never more than the old fold paid: every
  occurrence looked at was visited before). The expansion must be lazy for any of this to help:
  `evalDeps` and `expandDag` over `Identity` are; an `expand` in a strict monad has paid per path
  before the fold is called. One node over many others was quadratic in `Dag.record`'s edge
  lists (the profile's finding 3): fixed since, see "Edge lists" just below.
  **Edge lists (finding 3).** `dagDependencies`/`dagDependants` are still `Map Ref [Ref]` in
  first-seen order without repeats (every consumer reads them as lists, and the order is what
  `dagOrder`-driven reports and the fold's tie-breaks see), but nothing builds them by "`elem`
  then `<> [x]`" any more. `record`, `mergeDag`, `foldDag` and `fromMagma` go through an internal
  `Building`: the `Dag` plus, per *touched* key, an `Edges` (a `Set Ref` beside the list
  reversed), so an insert is a `Set.member` and a cons; `built` reverses the touched lists back
  once and `Map.union`s them over the untouched entries. So a run of records costs what it
  touches, not the `Dag` it starts from (merging a small graph into a big one stays small), and a
  single `record` call is now one `Building` round trip (it pays `log k` per edge plus turning the
  touched lists into sets once, where it used to pay `k` per edge). `fromMagma`'s incoming lists
  and `transposeOf` cons and reverse once instead of `fromListWith (flip (<>))`, which appended on
  the right. `Query.outline` keeps a `Set` of children per entry and of roots beside the lists it
  already had, for `linked`; the lists, and so every order, are what they were. `transposeOf` is
  now exported (for the tests), and `Query` exports `outlineRoots`/`outlineChildren` (read-only).
  *What was run:* `Test.EdgeListSpec` (Layer 0) against `Test.EdgeListReference`, which keeps
  the appending `record`, `fromMagma`, `transposeOf`, `mergeDag` and `outline` verbatim: unit
  cases (a fan, a node forty others depend on recorded in a shuffled order, repeated edges and a
  self-edge, one node declared twice in either order, records onto a built `Dag`, `fromMagma` and
  `transposeOf` on both fans, the outline of a fan; each pins the order and compares with the
  reference), properties against the reference (2 000 runs of random records, from empty and
  onto a reference-built `Dag`, comparing nodes, both edge maps, order and conflicts; 1 000 each
  for `mergeDag`, `fromMagma` with edges outside the magma, `transposeOf` with repeats; 500
  fixture graphs of every shape and edge form, the fold against the per-occurrence fold run on the
  appending `record`, and the outline field by field), two laws (1 000 each: `transposeOf` twice
  is the identity on a closed map without repeats, up to order and exactly when lists are in key
  order; `fromMagma` is unchanged by re-inserting a present edge and inverts `dagEdges`), and a
  guard at 100 000 nodes (a fan through the fold, `fromMagma`, `mergeDag` and the outline, and
  every node over one through `fromMagma` and `transposeOf`, a minute each). The `graph-profiles`
  rows for these operations were re-run before and after (`resources/graph-profiles.md`, "After
  the edge lists"). *Not covered:* random record runs are at most 12 sites and 5 dependencies a
  step (the fixtures and the guard cover size); fixture properties have no colliding `Ref`s (the
  conflicts are covered by the random record runs); `addEdge` and `collapseInto` were not
  rewritten beyond `transposeOf` (`addEdge` still transposes the whole map per edge).
  *What was run:* `Test.DagPerNodeSpec` (Layer 0), with the old fold kept verbatim as
  `Test.DagReference.foldDagPerOccurrence` and the precondition as `Test.DagReference.coherent`:
  unit cases (every fixture shape at sizes up to 20, a colliding `Ref`, the conflict count, last
  in tree versus last walked, three declarations, edge merging, a cycle of `Ref`s, the opt-out,
  the known difference, 3 001 nodes of diamond chain with colliders against `dagOf`) and four
  QuickCheck properties (500 fixture graphs of every shape, edge form and collision fraction;
  2 000 coherent random recipes; 2 000 random recipes of either kind, on which the result is
  well-formed and claims no node, edge or contested `Ref` the reference lacks; 500 of the
  incoherent family). The `graph-profiles` rows for the fold, `query plan` and the `serve` loop
  were re-run before and after (`resources/graph-profiles.md`). *Not run or not covered:* random
  recipes are at most 9 declarations; fixture properties stop at 3 000 occurrences because the
  reference is per path; no property generates `notes` or `dynamics` differences (only `help`);
  a conflict test that is not an equivalence; a strict-monad expansion; no real recipe was
  audited for coherence beyond the existing suites passing.
  **`stuck` in one pass (finding 2).** `Dag.stuck` was Kahn's algorithm by rounds: each round
  filtered every remaining node for "nothing I wait on remains", so a graph `d` levels deep cost
  `d` rounds over up to every node (chain of 3 000: 2 s; it bounded every concurrent pass and
  every `startUpkeep`). It now numbers the nodes by their position among `dagNodes`' keys
  (`Map.lookupIndex`, no map of its own; it relies on the invariant that those keys are
  `dagOrder`'s nodes), keeps each node's count of distinct outstanding waits in an unboxed
  `STUArray`, and releases a node's waiters once when it becomes ready; what is left above zero
  is the answer. Same semantics as before, including the two edge cases a `waitsOn` can hit: a
  `Ref` the `Dag` does not hold is never waited for, and a repeated wait counts once (`all` did
  not care). This added `array` (a GHC boot package) to `salmon-ops`' dependencies: an `IntMap`
  of counts was tried first and was about three times slower and allocated about four times more.
  The old definition is kept verbatim as `Test.DagReference.stuckRounds`, for the tests and the
  benchmark. *What was run:* `Test.DagStuckSpec` (Layer 0): unit cases (acyclic and empty `Dag`s,
  a self-loop, a two-node cycle, a cycle with a tail above and below it in both directions, a
  wait on an unknown `Ref` and a repeated one, and a 30 001-node chain and chain of diamonds
  with and without a back edge at the bottom, a minute each) and six QuickCheck properties
  against `stuckRounds` in both directions: fixture shapes up to 200 requested nodes (also
  empty); the same with 1 to 4 random extra edges (cycles, self-loops); random digraphs of up to
  40 nodes; `foldDag` of fixtures with colliding `Ref`s (up to 60 nodes, so with conflicts); a
  random `waitsOn` table naming unknown `Ref`s and repeats; and, against plain reachability
  rather than either version, "stuck exactly when it reaches a cycle" (digraphs up to 30 nodes).
  Run locally at 2 000 cases each (the default run is QuickCheck's 100). The `graph-profiles`
  `stuck` series and the concurrent walks and `startUpkeep` on chain and diamonds2 were re-run
  (`resources/graph-profiles.md`, "After `stuck` in one pass"). *Not covered:* the properties stop
  at 200 nodes (the guard and the profiles cover size); `waitsOn` functions that are not a fixed
  table (every caller passes `dependenciesOf`, `dependantsOf` or a lookup in `dagDependencies`).
- **`Op/Ledger.hs`** is the other half: who still *wants* which nodes. One `Contribution` per
  declaration — a `Set Ref` and a `Set (Ref, Ref)` of precedence edges, plus a `contribLive`
  flag — keyed by whatever identifies the declaration. `desired` is the union of the live ones'
  refs; `precedenceOf` is the union over **all** of them, live and retiring. Two decisions worth
  knowing before touching it. It's a **set, not a refcount**: counting breaks four ways (a
  diamond double-counts its apex, a `down` of something never up goes negative, a re-declared
  seed reaches 2 so one `down` strands it, and two declarations wanting one node cancel each
  other) that a set gets structurally. And a retraction **retires rather than deletes**
  (`contribLive = False`, then `collect` drops it once none of its nodes is still coming down),
  because retracting is exactly when a declaration's edges matter most: they're the only
  remaining statement of what order to tear its nodes down in. See milestone 3 and
  `Test/LedgerSpec.hs`.
- **`Op/Rewrite.hs`** is where cross-declaration knowledge is allowed to live, and the only
  place it can. A recipe supplies `Track' directive`, i.e. `directive -> Op` — a function of *one
  directive in isolation* — so "batch this package with the other packages currently wanted up"
  isn't awkward to write in a recipe, it's inexpressible there. A `Rewrite ext = Phase ->
  Rewritten ext -> Rewritten ext` runs *after* the fold, over the whole magma, and that's simply
  where the missing information first exists. `dynamics` is its input channel (`collectDynamic`),
  which is what that field was always for. `Phase` carries `phaseDesired` (what's wanted up —
  every node for `run up`, nothing for `run down`, the ledger's `desired` under `serve`) and
  `phaseIgnored` (a plan's excluded refs, or a `converge --select`'s complement — a rewrite must
  not batch those, or it runs work the operator asked to skip). A phase that introduces a node
  records what it stands in for via `introduce`; `membersOf` is how the drivers keep speaking in
  declared terms — a batch is worth touching iff some member is, and what happens to it happened
  to all of them. Register phases with `CommandLine.execCommandOrSeedWithRewrites` /
  `Serve.serveWith`; they apply to `run up`/`run down`/`run serve` and, as of (R4), `run
  tree`/`run dag` — both now print the *computed* `Dag` (`Help.printDagTree` /
  `Dot.printDagCograph`: one line/node per `Ref`, dependencies indented underneath, no
  red/orange/gray edge coloring since a `Dag` has already collapsed `Connect`/`Overlay` into
  plain "depends on"). `query` (`Actions/Query.hs`) still displays the *declared* graph — its
  whole job is resolving `--select`/`--exclude` against `pathedNodes`'s tree positions, and a
  rewritten `Dag` has refs and edges but no paths for a pattern to match — but (R4)'s resolved
  fork means a pattern *can* now reach a rewrite-introduced node with no declared position of its
  own: `resolveRewrittenSelectors` resolves ordinary patterns as path globs exactly as before, and
  a `#`-prefixed one by `Ref` instead (a prefix of `shortRef`/the full ref text — the same text
  `renderAnnotated`'s own disambiguation suffix already prints, so a render's output pastes back in
  as a selector), expanded through `membersOf` to the declared nodes it stands in for. `query
  plan`'s exclusion set is still declared refs throughout (`phaseIgnored` and `collectDynamic` are
  both keyed that way), so addressing a batch by ref is equivalent to excluding every declared node
  that went into it. See milestone 5, (R4) in
  `specs/per-node-state-machines-remaining.md`, and `Test/QuerySpec.hs`.
  **Paths are matched, never listed.** The declared graph is a tree, so a shared dependency is a
  subtree again under each parent and the number of paths to a node doubles with every diamond
  above it; `pathedNodes`/`pathedRefs` list one entry per occurrence and are for `query show
  --no-dedupe` alone. Everything else goes through `Query.Outline` (`outline`: the same graph with
  one entry per `Ref`, descending into a `Ref` the first time it is met): `matchOutline` runs a
  pattern as an automaton over (node, pattern suffix) pairs, so a glob still selects a node by *any*
  of its paths; `outlinePaths` keeps the `pathLimit` (8) shortest per node, which is all
  `Serve.worldPaths` — `status`, `query`, `/dag`, `/status`, the status sink — now shows; and
  `outlineFirstPaths` is the deduped rendering.
  **Listed paths have a length cap** (feature 7af0b6ec, the profiles' finding 4). A path is as
  long as its node is deep, so listing even one path per node held nodes x depth segments (a
  chain of 10 000: 7.5 s, 8 GB). `outlinePaths limit cap` returns `ListedPath`s: the full path's
  rendered width (as `/a/b`) always, and every segment only when that width is at most `cap`;
  over it, the longest tail that fits (never less than the node's own segment), shown by
  `renderListedPath` as `**/tail`, a pattern that selects the node and maybe others. Defaults,
  proposed by the implementer for the owner to review, each one place to change:
  (1) `Query.pathCap = 256`, counted in **characters**, because the listing sorts by rendered
  length first, so every path at or under the cap sorts before every path over it and the
  spelled-out ones are exactly the uncapped listing's at or under the cap, same order, same
  positions; and characters are what a path costs to hold and send. 256 was not derived from a
  survey of real recipes' paths (none was made); the deepest path a `serve` test asserts, the
  49-node diamond chain of `ServeHttpSpec`, is 161 wide and unaffected. (2) A deeper path
  shows `**/` + tail (`renderListedPath`), not nothing, so the UI/TUI/Rust client still have a
  pasteable selector; `#ref` stays the exact address. (3) Ties among capped paths of equal width
  are broken by the tail read from the node upwards, step by step on what each step kept (not
  over every path), and capped paths that leave the same tail are listed once (the shortest), so
  a node can list fewer than 8. (4) **`query show` is not capped**: its lines are full paths by
  definition, it is a one-shot command the operator asked for, and `--no-dedupe` is per path by
  design; `query show --dedupe` still pays depth per node through `entryFirstPath`.
  `worldPaths` now sorts by the full width (`listedWidth`) before rendering, so a capped text,
  which is shorter, is never sorted ahead of a longer spelled-out path. The JSON shape is
  unchanged (still strings), so `/openapi.json` and the goldens are untouched; only a path over
  the cap renders differently (`QuerySpec`'s 60-diamond bottom node, 547 characters, now shows
  `**/left/top/left/.../bottom`). The pre-cap function is `Test.PathListReference`
  (`outlinePathsUncapped`), and `Test.ListedPathsSpec` holds the equivalence: QuickCheck over
  `Test.GraphFixture` shapes (chain, fan, tree, diamonds, layered, random layered; up to 30
  nodes) and random graphs with repeated shorthands of differing lengths, caps 1 to 200 and
  unbounded, limits 1 to 8 — spelled-out paths equal the reference's at or under the cap; with
  no cap reached the listing is the reference's; every exact path is a real root-to-node path and
  every tail the longest fitting tail of a real path of that width, and each rendering selects
  its node via `matchOutline`; the first width is the shortest path's; at most `limit`, no text
  twice. Run at 10 000 cases each, green; the default run is 100. `GraphScaleSpec` adds a
  20 000-node chain (about 1 s). Measured (`graph-profiles`, one run, shared machine; see
  `resources/graph-profiles.md`, "After the path cap"): paths per node on a chain went from
  10 000 nodes in 15 s and 11 GB to 100 000 in 4.5 s and 1.8 GB; `status` in the loop on a chain
  of 3 000 from 0.6 s to 48 ms. Not covered: graphs over 30 nodes in the properties (the
  reference lists every path), a cycle (the fixtures have none), and a shorthand that is itself
  `**`. Two limits: a later occurrence of a `Ref` is looked
  at one level deep (what is new directly under it is merged, which covers a node named again with
  one more dependency; a difference further down is not seen), and a `Ref` met under two shorthands
  keeps the first. `Dag.foldDag` used to walk every occurrence at declaration, so a declaration was
  exponential in stacked diamonds (about 7s for a 61-node chain, which is why `ServeHttpSpec`'s
  diamond chain stops at 49 nodes and `QuerySpec`'s 181-node one has no loop around it); it is per
  node now (see `Op/Dag.hs`), and those two tests were left at their sizes.
- **`Actions/Serve.hs`** is the long-running counterpart to the one-shot `upTree`: it keeps a
  `World` — a `worldLedger` of who's asked for what, a `worldMagma` of one representative per
  `Ref` (what each node *is*), a `NodeState` per node (a `Direction` it's wanted in plus whether
  it has `Converged` there), and `worldEpochs`, the declared seed / directive / graph, kept only
  for declarations that are still live. Everything else is derived: a node some live declaration
  asks for is wanted `TurnUp`, a node no live declaration still asks for is wanted `TurnDown`,
  and flipping a node's direction resets it to `Pending`. (I6): a re-declaration that keeps a
  node's `Ref` but changes what `Dag.sameRepresentative` can see about it (`help`/`notes`/
  `dynamics`) resets it to `Stale` instead of leaving it silently `Converged` — `record` compares
  the incoming declaration's representative against whatever was already in `worldMagma` for that
  `Ref`. **A retraction (`down`) redescribes nothing**: it neither overwrites the magma's
  representative nor makes anything `Stale`, and only adds nodes the magma had never heard of. Before
  that, `up A`, `up B`, `down A` on two seeds describing one node differently — the way to replace a
  declaration without `only` — put A's description back and re-applied the node as the declaration
  just withdrawn (`ServeSpec`'s "retiring the older of two declarations"). Retiring the *newer* one
  leaves the node as the newer described it. `Stale` is read exactly like `Pending` by `gateFor` (anything but `Converged` gets a
  pass's attention, and the node's own `check` decides from there, same as ever) but is kept as
  its own constructor rather than folded into `Pending` so `status` can tell "never touched" from
  "was up, now re-verifying". This is `Dag.sameRepresentative`'s usual blind spot — content baked
  into `up`'s closure with nothing else about the declaration changed compares *equal* — which is
  why `filecontents` now puts a `contentFingerprint` into its `notes` (see `Nodes/Filesystem.hs`
  above): without that, a re-declared config file's content change is invisible to this check too,
  and only its own `check` running on the tending loop (unaffected by any of this) would ever
  notice. (R3): `NodeState` also carries a
  `nodeStatus` snapshot — the node's own last `CheckResult` and output ring, taken by
  `stopTending` from the live `TVar` the instant before the `Upkeep.Supervisor` holding it is
  dropped, since that `TVar` is otherwise unreachable once the machine has stood down. Freshness
  rides the loop's own rhythm rather than needing its own: every command runs `stopTending`
  first, so `status`'s snapshot is never more than one command old, and a holding machine is
  re-adopted (and re-snapshotted) into the next supervisor rather than frozen at whenever it
  first started holding. Converging is then one teardown pass
  and one bring-up pass (both concurrent, see `Actions/Concurrent.hs`) with a gate that filters
  to "wanted in this pass, not yet converged" — so
  ordering, dedup and failure containment are exactly `run up`/`run down`'s, and all this module
  adds is the memory. Nodes left `Errored`/`Blocked` are retried by the next pass.
  **Between commands the nodes are tended** (`Actions/Upkeep.hs`), which closes the gap a pass
  leaves: an effect that goes away on its own is otherwise unnoticed until somebody types
  `converge`. The machines run **only while the loop is idle** — they start when nothing is
  waiting in the input and stand down before any command is handled (stopping *waits for* an
  `up`/`down` in flight rather than cutting it). That is deliberate twice over: a piped script
  has every line, EOF included, already queued before the first pass ends, so `serve < script`
  is never supervised and stays a deterministic sequence of passes; and starting machines only
  to stop them because a command had been queued all along would make "was this node acted
  on?" depend on thread timing. A node's convergence becomes its `Upkeep.Standing` rather than
  a filter — `gateFor` demands a node has *not* converged, `tendOf` uses convergence to decide
  whether to act or merely watch. `supervise on|off` is the switch; note a restricted
  `converge --select` scopes the *pass*, not the standing watch, so `supervise off` first if a
  pass must be the only thing touching anything. This is what replaced `serveWakingWith`, a
  "these nodes want attention" hook nothing ever drove: it existed because a node had no state
  of its own to block on.
  **The input is one inbox filled by a list of `Producer`s** (`serveProducers`), each on a
  thread of its own pushing `Line`s tagged with the `Origin` that typed them; `serveWith` is
  the one-producer case, `stdinProducer` over a `Handle`, and is unchanged for every caller.
  "Idle" is still `isEmptyTChan` on that one inbox, whoever fills it, and every command still
  runs `stopTending` first. The one decision the list adds: **only the `Stdin` origin's `Eof`
  ends the loop**; another producer's `Eof` is not a command (nothing acts, so nothing stands
  down) and is read past — a socket client hanging up or a fetcher going quiet must not take
  the server with it, so a loop with no `Stdin` producer ends only on `quit`. Such a hang-up is
  reported as `HungUp origin` at the moment the loop reads its `Eof` — which, the inbox being
  one queue, is after every line that origin typed has been handled, and is what whoever holds
  a connection for it waits for before closing.   **Whose report is it** is the loop's knowledge and nobody else's, so `serveAttributed` is the
  entry point that says: it takes reporters over `Attributed a` (a `Maybe Origin` beside the
  report) and stamps every report — the loop's own and the per-node ones a pass emits — with
  the origin of the line being handled, `Nothing` outside a command (the tending machines'
  reports). The mechanism is one private `IORef (Maybe Origin)` written in `loop` after
  `stopTending` and cleared when `step` returns, applied through `Reporter.pulls`; it is
  private on purpose, so the API is two contravariant reporters and no mutable state.
  `serveProducers`/`serveWith` are the same loop with the stamp thrown away.
  **`Actions/Serve/Socket.hs`** is the first producer beyond stdin (milestone 2 of
  `specs/generic-server.md`): `withUnixListener` binds a unix socket (bind, then chmod 0600,
  then listen — race-free without a process-global umask, because a bound-but-unlistened
  socket refuses connections; a stale file is replaced only if a connect to it fails, a live one
  is `AlreadyListening`, a non-socket is `NotASocket`, a path too long for `sun_path` is
  `PathTooLong` before anything is touched, and `run serve` refuses such a `--listen`/`--http`
  path up front), `listenerProducer` accepts connections
  and reads each as lines under its own `Origin "PATH#n"`, and `listenerReporters` wraps the
  loop's one `Reporter Tagged` so that a report stamped with a connection's origin is also
  written to that connection as `reportJSONLines` — clients always get JSON, the loop's stdout
  stays whatever `--json` said. Two ordering facts are load-bearing: a connection is closed on
  the loop's `HungUp` for it and **not** when its reader hits EOF (a client that half-closes
  after typing is still owed its reports, which the loop may not have reached yet), and the
  producer's own teardown closes every connection so a client attached when `quit` ends the
  loop reads EOF. Under `--listen`, `CommandLine` hands stdin over as `Origin "stdin"` rather
  than `Stdin`: with a socket to talk to the process must outlive whatever started it
  (`< /dev/null &`), so stdin's EOF is a hang-up like any client's and only `quit` — from
  anywhere — ends the loop. `Test/ServeSocketSpec.hs` drives it with real connections.
  **The `http-server` cabal flag** (manual, default on) is the only thing in `salmon-ops` that
  can leave a module out. Off (`constraints: salmon-ops -http-server`), `Serve.Http` is not
  built and warp, warp-tls and wai (19 packages of the library's closure: 132 → 113 non-boot
  units in the plan at `312bebb`) leave the plan; `CommandLine` imports the hidden
  `src-no-http-server/…/NoHttp.hs` under the name `Http` instead (one `CPP` import, an empty
  `Server`), and `run serve` refuses `--http`/`--http-tcp` before binding anything
  (`httpServerAvailable`). `Bind`/`TlsBind`/`SessionPolicy`/`readTokenFile` moved to
  `Serve/HttpBind.hs` so the options still parse; `Serve.Http` re-exports them, so its export
  list is unchanged. Everything else stays in both builds: serve over stdin and `--listen`,
  pull mode, the status sink, `Client.Http` (http-client-tls already brings `tls`, so cutting
  the TLS *client* too would cost https pull and is a separate decision). Nothing in the repo
  builds it off, and there is no CI: `SALMON_TEST_NO_HTTP_SERVER_BUILD=1` makes
  `Test/HttpServerFlagSpec.hs` build the library off into a temp `--builddir` and check its plan
  (run once, passing, when the flag was added); otherwise it skips loudly. The flag-off
  refusal path itself was not run as a binary.
  **`Actions/Serve/Http.hs`** is milestone 3: `run serve --http PATH` serves HTTP (warp) on a
  *second* unix socket, bound through the same `withUnixListener` (owner-only, live path
  refused) — its own path rather than protocol detection on `--listen`'s, because the line
  protocol reads through a `Handle` that cannot hand peeked bytes back, and sharing would have
  meant rewriting both over raw sockets plus a warp `Internal` shim for the price of one flag.
  **Reads bypass the inbox**: `GET /dag`, `/status`, `/history`, `/help/seed` read the loop's
  `World` cell through the accessor `serveObserved` hands its observer (`serveAttributed` is
  that with a no-op observer; the accessor is `readIORef`, nothing more), plus the (R3) tending
  snapshot already on each `NodeState` — so a read never runs `stopTending`, never wakes a
  machine, and answers while a node's `up` is still running in the loop; it is at most one
  command old. `/dag` is `worldDag` (magma plus the ledger's precedence, the structure a pass
  walks, *unrewritten*), one object per `Ref` in `dagOrder` with `dependencies`/`dependants`
  both ways and the `Act` projection — exactly the fields `Dag.sameRepresentative` compares
  (`shorthand`/`help`/`notes`/rendered `dynamics`, via `Dag.representative`) plus the loop's
  `direction`/`convergence`/`status` through `Tagged.nodeStatePairs`, one encoding not two. A
  node whose representative won a still-standing collision carries `conflict: {kept, replaced}`
  (`Tagged.representativeValue` of each side) — `Serve.Collision`, filled by `Serve.record` from
  both the fold's own `dagConflicts` and a differing representative that another *live*
  declaration still wants (which the loop now also reports `Conflicting` at declare time), kept
  while a holder of the losing side is live, dropped by `prune` otherwise. It
  exists from the first declaration on (every node `pending` under `autoconverge off`), and a
  retiring node is in it with `direction: down` until `prune` drops it. `/status` and
  `/history` are the objects `--json` prints for the commands (`history` folds the elided count
  in as a field); `/help/seed` is the seed parser's own `--help` (`CommandLine.seedHelpText`)
  and the command reference. **`POST /command`** is one line of the input language as one more
  `Producer`: the `Line` and its `Eof` are written in one STM transaction under an origin minted
  per request (`PATH#n`), so every arrival still runs `stopTending` first and nothing another
  producer types lands between the two. Sync (default) collects every report the loop stamps
  with that origin and answers, as a JSON array, on the loop's `HungUp` for it — Socket's
  closing rule, for the same reason; `?async` answers `202 {"seq": n}` at once. Report text is
  public, no redaction (spec decision). No token on the unix socket. `Test/ServeHttpSpec.hs`
  drives it with `http-client` over the socket and rebuilds `Help.dagLines` from `/dag`.
  **The spec's client opens one connection per request** (`managerIdleConnectionCount = 0`,
  feature `e771bfed`): with `http-client`'s pool, the first request sent on a reused keep-alive
  connection was now and then never read by the server (its bytes sat in the accepted socket's
  receive queue, warp's connection thread blocked, the fd absent from the IO manager's epoll
  set; warp 3.4.22 / network 3.2.16 / GHC 9.10.3), and the case failed "no answer within 10s"
  (about 1 run in 18 of the non-heavy suite, 3-4 copies at once; never with the Serve groups
  alone). The cause turned out not to be keep-alive: `QemuShutdownSpec` had poisoned a GHC
  IO-manager lock earlier in the same process (see "The suite hang's cause" under the test
  notes, feature c71d641a). Card `32c8e978` still asks whether a real keep-alive client (TUI,
  web UI, `rs/`) has its own stall. The same change marks the
  client sockets close-on-exec, and `Socket.closeOnExec` marks the serve listeners
  (`withUnixListener`, its stale-path probe, and `withTcpListener`): `network`'s `socket` does
  not set `SOCK_CLOEXEC` (its `accept` does), so every child a node spawned held the listener
  open. That is the only change to the server. *Run (2026-12-18):* the `Serve.Http` group
  alone 60 times with the old client and 60 with the new: no failure either way (the group alone never reproduced it, as before). The non-heavy suite in 6
  rounds of 4 copies at once (2 on master's client, 2 on the new one), 12 runs each: no "no answer
  within" on either side, so this loop did not reproduce "before" either (the investigation's
  figure, 3 hits in 54 such runs, is the only baseline); every other failure was podman/ClickHouse
  contention or the known `Systemd.Job` quadlet test, alike on both sides. `ServeSocketSpec`'s
  "the listening socket is close-on-exec" fails without the mark (12 of 12 old-side runs) and
  passes with it. *Not run:* a real keep-alive client against the marked listeners; the TCP
  listener's mark is covered by no test. `Test/ServeEventsSpec.hs`'s manager (already
  close-on-exec) also keeps no idle connections (owner's answer on #393); its `/events` streams
  are each one connection held for the read, as before.
  **`GET /` and `/ui/*` are the web UI** (milestone 7, first two steps): `salmon-ops/ui/`'s
  `index.html`/`ui.js`/`ui.css`, embedded at build time with `file-embed` (`embedDir` under
  `makeRelativeToProject`, so the set is closed at compile time and a path outside it is the
  ordinary 404; listed in `extra-source-files` so an edit is a rebuild). Plain ES module, no
  bundler, no framework, no vendored library: `ui.js` draws `/dag` as a layered graph — its own
  longest-path layering plus four barycentre sweeps, dependencies above dependants, one box per
  `Ref` coloured by `convergence` and dashed for `direction: down` — then subscribes to
  `/events?since=<the snapshot's seq>` and applies `updown`/`upkeep` events to the boxes
  (`acted` and `tended` unwrapped to the inner report) and `converge-start`/`converge-stop` to
  the header. It holds no state the server does not: `declared`, `cleared`, `converge-stop`, a
  `gap`, or the stream dropping each mean fetch `/dag` again and resubscribe from its `seq` (it
  closes the `EventSource` on error rather than let the browser reconnect, since the browser
  resumes by `Last-Event-ID`, which the server does not read). A click opens a side panel from
  the node object alone. **Every write is `POST /command?async`**, never the sync form (a sync
  `up` holds the request for the whole pass): the panel's `force`/`recheck`/`pause`/`resume`
  (`--select #<short ref>`), the header's `converge`/`supervise`/`autoconverge`/`fetch`/`clear`,
  the seed form (`/help/seed`'s text, a field for the words, `up`/`only`/`down`, `/history`
  under it with a `down` per active row) and a raw command line. The outcome is read off
  `/events` by the request's origin — the events carrying it outline the nodes touched and fill
  the log under the command line until the loop's `hung-up` for that origin. No `quit` on the
  page, and the page never handles a token. A browser cannot open a unix socket, so it is
  reached on milestone 8's TCP listener (below), signing in at `/auth`, or through a forward
  of the unix socket (`ssh -L`); see `resources/serve-supervision.md` §14.
  **Milestone 8, the same HTTP over a network**: `run serve --http-tcp HOST:PORT --tls-cert
  FILE --tls-key FILE --token-file FILE` adds a warp-tls listener (`Http.withHttpServerOn`
  over a list of `Bind`s — `BindUnix PATH | BindTls TlsBind`, no plaintext constructor) running
  the *same* `application` on the *same* `Server` (one ring, one counter, one inbox), behind
  `requireToken`, a middleware on the TCP listener only that wants `Authorization: Bearer
  <token>` on every route, `/events` included, compared in constant time (`sameSecret`) and
  answering `401 {"error": ...}` otherwise. It is a middleware so a route added to
  `application` later is covered without knowing the token exists. A browser cannot send that
  header (not on a navigation, not from `EventSource`), so the same middleware owns `/auth`:
  `GET /` without a credential is a `303` there, a form posting the token, answered with a
  `__Host-salmon-session` cookie (`HttpOnly; Secure; SameSite=Strict`) that it then accepts
  wherever it accepts the header. The cookie is 32 random bytes per sign-in, kept as its
  SHA-256 in the listener's `Sessions` — never the token, and gone on restart. `POST
  /auth/logout` (the page's *sign out*, a plain form) revokes it and expires the cookie, and an
  `/events` stream opened with that session is cut there and then (`untilEnded` races the
  response body against the session leaving the set) rather than living on in another tab;
  `GET /auth/session` is how the page knows to show the button. A session also ends on its own
  (`SessionPolicy`, `--session-lifetime` default 12h from sign-in, `--session-idle` default 1h
  unused, `0` for none): the lifetime ends it however busy, cutting an open stream on time, while
  an open `/events` stream counts as use so a watched page does not idle out. Ended sessions are
  swept at every sign-in and dropped when next presented, which is what bounds the store to one
  lifetime's worth of sign-ins; the cookie carries the lifetime as `Max-Age`, and a stale cookie on
  `/` is sent to `/auth?ended`. The clock is a `SessionClock` so tests move it. `CommandLine.
  validateTcpOptions` is the pure refusal: `--http-tcp` without all three files exits 1 naming
  the missing ones, the files without `--http-tcp` are refused, `:PORT` with no host is
  refused (spell `0.0.0.0`), `[::1]:PORT` for IPv6; `Http.readTokenFile` refuses a
  world-readable or empty file. Exactly one line goes to stderr on startup (`serve: exposing
  HTTP on HOST:PORT with TLS, token from FILE`), and the listener's `onException` drops
  warp-tls's `InsecureConnectionDenied` (a plain-HTTP client, answered 426 first) and TLS-level
  connection errors (curl closes without close-notify on every request) so it stays the only
  line. Origins over TCP are the client's `ADDR:PORT#n` (`originFor`), the socket's `PATH#n`
  as before. The certificate and key are loaded before binding, so a bad file throws
  `BadCredentials` here rather than dying on warp's thread. `Test/ServeTlsSpec.hs` mints a
  certificate with `Certificates.certificateAuthority` (v3; `selfSign`/`caSign` write X.509 v1,
  which crypton's validation rejects as `LeafNotV3`) and drives it with `http-client-tls`
  pinning exactly that certificate. Not done: client certificates, a read-only token.
  **`--http-read-only` (spectate-only)** is `Http.Access` (`ReadWrite`, the default and every
  version before it, | `ReadOnly`), a field of the one `Server`, chosen through
  `withHttpServerAccess` (`withHttpServerOn` is it with `ReadWrite`, so existing callers are
  untouched). Under `ReadOnly`, `POST /command` answers `403 {"error": ...}` whatever the line,
  sync or `?async`, text or JSON, on the unix and the TCP listener alike, **before the body is
  read**: no line is parsed, no origin minted, no `enqueued` event numbered, so a refused request
  leaves no trace on the loop. It is a check inside `application`, not a middleware, because it
  applies to both listeners. `GET /access` (`{"access": "read-write"|"read-only"}`, answered in
  both modes) is how the page knows: `ui.js`'s `checkAccess` adds `body.spectate`, the CSS hides
  every `.write` control (header world actions, the seed form, the panel's mailbox buttons,
  history's `down`, the command line) and `post` refuses locally; failing to ask leaves them shown,
  which the server still refuses. Stdin and `--listen` are untouched (the operator keeps control);
  the flag with neither `--http` nor `--http-tcp` exits 1. *Run:* `ServeHttpSpec`'s
  `readOnlyRefusesCommands` (six lines sync and async, a JSON body, the reads, stdin still
  declaring, `/access` both ways, schemas checked), and by hand against
  `salmon-ops-serve-fixture run serve --http P --http-read-only` with `curl`. *Not run:* the page
  in a browser under the flag (the CSS/JS path was syntax-checked only), and over `--http-tcp`
  (same `application`, not separately tested). Not done: `Host`/`Origin` checks in read-write
  mode, and a finer grain that would let a harmless `status` through.
  **`GET /openapi.json`** answers `salmon-ops/openapi/serve-api.openapi.json`, an OpenAPI 3.1 description of
  every route above, embedded at build time (`Http.openApiDocument`, so a server describes itself with the
  file its build was checked against). It is **hand-written, with a drift test rather than a generator**
  (`salmon-ops` stays light; the validator lives in the test suite as `Test/ServeApi.hs` and understands only
  the keywords the document uses, a new one failing `unsupportedKeywords`). The report union is a `oneOf` of
  one schema per `(stream, kind)`, and the checking is strict, an undeclared field being an error:
  `Test/ServeApiSpec.hs` validates every `Test/ReportJsonSpec.hs` golden as a report and as an event's `data:`,
  compares the `(stream, kind)` set both ways, and compares the routes in `Http.hs`'s source with the
  document's operations both ways; `ServeHttpSpec` and `ServeEventsSpec` validate every JSON response and
  every SSE event they read against the schema of that operation and status. So a new report constructor,
  a renamed field or a new route fails a test. The seed words of `POST /command` are binary-specific and the
  document says so instead of enumerating them; the event stream is described by `EventData` and prose, not
  AsyncAPI. Operations marked `x-tcp-only` are answered by the TCP listener's middleware only.
  **`Actions/Serve/Events.hs`** is milestone 4, `GET /events`: one numbered, replayable record
  of every report, as server-sent events (`id: N` / `data: {…}`, the `Tagged` object with `seq`
  added and `origin` — the object `history` entries use — when the report was stamped for a
  command). The `Events` value is the counter, a bounded ring (`Data.Sequence`, `--events-ring
  N`, default 2048) and a broadcast `TChan`, and `publish` writes all three in **one STM
  transaction**: that transaction is the critical section the spec's open question asks for.
  It could not be the concurrent driver's reporter `MVar`, because there is no single one —
  `Concurrent.walkConcurrent` makes a `reportLock` per walk and `Upkeep.startUpkeep` one per
  supervisor, each local to its function — but each of those is *held* while `runReporter` is
  called, so a numbering reporter whose whole effect is one transaction composes under all of
  them: within a driver, report order and sequence order agree; across drivers and machine
  threads, atomicity alone gives one total order. `Http.serverReporters` feeds it with
  `Events.eventsReporter` beside the loop's own reporter (stdout and `--listen` clients are
  unchanged), and unwraps `Serve.Tended` to the `upkeep` stream it came from. The `follow` stream is the pull-mode fetcher's reports (`Http.serverFollowReporter`, composed
  beside the fetcher's own reporter in `CommandLine`; no `origin`, never collected by a sync `POST`).
  **The event
  stream is the only place a client sees the tending machines at work** — a sync `POST` answers
  with the reports stamped for its command, and tending happens exactly when no command is
  being handled. Numbering is dense: every `POST /command` publishes an `enqueued` event
  (`stream: "server"`, with the `line`) numbered from the same counter, and that number is the
  `?async` answer, so "the reports of my command" is "events above `n` with my origin". `/dag`
  and `/status` carry `seq`, the last number handed out, read *before* the world so that an
  event landing between the two reads is replayed rather than skipped. `?since=N` replays what
  the ring still holds above `N` then continues live; if `N+1` has fallen off, the first event
  is a synthetic `{"kind":"gap","from":<oldest>,"stream":"server"}` with no `id`, never a
  silent skip. `?stream=serve,updown,upkeep,output,follow,server` and `?origin=NAME` filter server-side
  (the spec's "clients filter" is right about who decides, wrong about who pays). A comment
  line every `configKeepAlive` (15s) of silence keeps proxies and read timeouts from dropping
  an idle stream; a client hanging up is a failed write, which ends the stream and its
  subscription; the loop ending sets `serverStopped`, on which every open stream returns so
  warp's graceful shutdown is not held behind a subscriber. `**`output` is the live tail**: each line a *held* action (`managed`) writes through its `Output`
  callback is reported as `Upkeep.Output act line` — beside going into the node's ring, which stays the
  bounded backlog `/dag`'s `status.output` seeds a late client from — and filed on its own `output`
  stream (`{stream: "output", kind: "output", ref, line}`), so `?stream=output` is a tail and a client
  that filters to `upkeep` never reads a line. Not printed as text on a terminal. The same stream carries
  a second kind, `log` (`{stream: "output", kind: "log", ref, channel, line}`, `Tagged.FromNode`): a line
  any node said while its `up` was running, see `Builtin/NodeLog.hs` below. Those have no `node` object,
  no `origin` on `/events`, are never collected by a sync `POST`, and are not in the machine ring.
  **Per-node tails** (feature af1b16f9): beside the shared ring, `publish` keeps, in the same STM
  transaction, every event about one node (`Tagged.taggedNode`, which looks through `acted`/`tended`)
  in that node's own tail: the newest `configTailOutput` (256) of its `output` stream and, in a lane
  of their own, the newest `configTailReports` (64) `updown`/`upkeep` reports, so a node polled every
  few seconds does not push a build's output out with `next-look`s. At most `configTailNodes` (4096)
  nodes keep one; past that the quietest for longest goes (a loop whose declarations keep minting
  refs stays bounded). `/dag` reads the tails with `seq` in one transaction (`snapshotTails`) and
  gives each node `tail`: the events as `/events` sent them, none above the answer's `seq`. That,
  not `status.output`, is what a view of one node is seeded from, and the reason is load-bearing:
  `status.output` is a *tending machine's* ring, snapshotted by `stopTending` once per command, so it
  is `null` for a node only a pass has touched and one command stale otherwise, and a pass's
  one-shot `up` (`Concurrent`) has no ring that outlives the walk. Putting the lines in the machine
  ring (the note's first idea, an edit in `Upkeep`'s one-shot attempt) would have covered only
  re-applies under tending, not the `up` an operator types. The web UI's dock (`ui.js`: `toggleTail`,
  `seedTail`, `tailEntryOf`, `pushTailLine`) pins up to four windows, remembers the pinned refs in
  `localStorage`, closes one whose node is gone from the next `/dag`, and keeps per window the
  number of the newest event it shows: after every `/dag` each window takes the `tail` events above
  that number and a live event at or below it is dropped, so a reload refills a window with exactly
  what live showed (lines and `[updown]`/`[upkeep]` report lines, formatted by the same function) and
  a resubscription fills what the closed stream missed, each once. Against a server with no `tail`
  it falls back to `status.output` for an empty window, as before. `Client.Model.fromDag` seeds
  `nodeSaid` from the `tail`'s `log` events at the snapshot's number, and `rebase` keeps the old
  model's unless the fresh one is current to a later number. The Rust client (`rs/`) does not read
  `tail` (nor fold `output`). Tests: `Test/ServeEventsSpec.hs` (QuickCheck: a tail is the newest of
  each lane against the run filtered and cut; past the cap the kept nodes are the most recently
  heard from; and, Layer 1, a one-shot `up`'s `log` lines and its `eval`/`done` are in `/dag`'s tail
  afterwards, numbered up to its `seq`, with nothing about the node after it on `?since=`),
  `Test/ReportJsonSpec.hs` (`taggedNode` against every golden's encoding), `Test/ClientModelSpec.hs`
  (`saidFromTail`). Run by hand: `salmon-ops-serve-fixture run serve --http` with `--build 3`
  (`/events` carried the lines a second apart while the command ran; `/dag` afterwards had the
  build's 11 events with `status: null`; the real `ui.js` run under node against that `/dag`, a pin
  remembered, refilled the window with the 11 lines and took none of the replayed events twice;
  master's `ui.js` showed it empty). Not looked at in a browser.
  **Tail templates** (feature 7fee51f2, opt-in, first slice): a dock window's `template` button opens
  a textarea; an applied Tramaj template renders each of that window's lines (kept per ref in
  `localStorage`, `salmon-tail-templates`, newest 64; a window with none renders text exactly as
  before, and the default page loads nothing new). The contract is `ui/tail-template.js` (pure, no
  DOM, the evaluator passed in): `$ctx` is `{line, text, stream, kind, channel, seq, words, fields,
  node: {ref, short, shorthand, convergence}}`, every key always present (Tramaj refuses a missing
  path); Tramaj has no string builtins, so `words` (whitespace split, ≤ 64) and `fields` (the text
  as a JSON object, else its `key=value` words) are how a template matches content. `null` drops the
  line; a scalar is text; a document is drawn with phrasing tags only (`span b strong i em u s code
  mark small sub sup br`) and only `class`/`title`, built with `createElement`/text nodes, never
  HTML; another tag is an error, another attribute or an action is ignored; ≤ 512 nodes, depth ≤ 32
  per line. A failing line is shown raw and the window shows the first error once; a template that
  does not parse leaves all lines as text. Each line is evaluated once per template (cached on the
  entry, `drawnFor`), with the node as it was then. `ui.css` styles `t-err t-warn t-ok t-muted
  t-hl`. To carry what a template reads, window lines are now entries (`tailEntryOf`,
  `outputEntry`, `markedEntry`, `plainEntry`) whose `line` is the old text. **tramaj-js is
  vendored** under `ui/vendor/tramaj-js/` (MIT, `LICENSE` beside it): the eight ES modules compiled
  with the package's own `tsc` (`tsconfig.build.json`, no declarations or source maps) from
  `lucasdicioccio/tramaj` at `9822b47da2304b3d18f44309add72b2173aab907` (`tramaj-js` 0.2.0 in
  `package.json`, which postdates its local `dist/`), ~180 KB, embedded by `embedDir` like the rest
  of `ui/` and served same-origin at `/ui/vendor/...`; `ui.js` reaches it and `tail-template.js`
  with a dynamic `import()` on the first template only. No runtime fetch of third-party JS. No
  server, `/openapi.json` or report change (`/ui/{file}` already took nested paths); the Rust
  client and `salmon-tui` have no tail templates. Run: `salmon-ops/ui-test/tail-template.test.mjs`
  under node 20 (unit cases plus seeded properties: the identity template keeps every line, a
  first-word filter equals a JS filter, `words` is the whitespace split, random Node trees draw iff
  every tag is allowed with only class/title and their text kept; 12 seeds; a mutant allowing `div`
  and keeping the first class fails two cases), run by `Test/UiTailTemplateSpec.hs` (skipped loudly
  without `node`), and `Test/ServeHttpSpec.hs` (the vendored files and `tail-template.js` are served
  as JavaScript, the page names neither, `ui.js` has no static import). **Not run**: the editor, the
  lazy import and the drawing in a browser (no browser check was done), and a template against a
  real serve's stream. Open for the owner: vendoring vs a pinned npm build step, an upgrade recipe,
  a CSP (`script-src 'self'` would fit), tables/block layout, and sharing one template across nodes.
  **Card templates** (feature 458c16c8, opt-in): a node may carry a Tramaj template for its card,
  `withCardTemplate :: Text -> Extension -> Extension` (on a builtin, `amendNode (withCardTemplate
  src) o`). It is a `CardTemplate` in `dynamics` (`Salmon.Op.CardTemplate`); `Dag.representative`
  **filters it out**, so a template is presentation only: adding, changing or dropping one is no
  `Conflicting`, no `Stale`, no restart, and the node's `ref`/`help`/`notes`/rendered `dynamics` (and
  every report and golden) are unchanged. Under `serve` the newest declaration's template is what
  `/dag` serves (the magma is replaced by the new `Act`); within one fold, two look-alikes differing
  only by template keep the one walked first (the look-alike skip). `/dag` carries `template`
  (string) **only** on a node that has one (optional in `/openapi.json`'s `DagNode`). In the page,
  `ui/card-template.js` is the contract (pure, evaluator passed in): `$ctx` is `{ref: {full, short},
  shorthand, help, notes, dynamics, direction, convergence, machine, paths, dependencies,
  dependants (short refs), check: {verdict, reason} (an object even when never checked, since
  `branch` evaluates both arms), last, lastReason, output, conflict}`, every key present, all of it
  already public on `/dag` (the template does not see its own source). `null` means "draw the
  default card"; tags are the tail's plus `div p pre ul ol li dl dt dd table thead tbody tr th td
  h4 h5 hr details summary`, `class`/`title` only (`tail-template.js`'s `specOf`/`foldLine` take an
  allowlist now, the tail's unchanged by default). The card replaces the panel's help, notes,
  dynamics, last check, last event and output; title, badges, command buttons, paths,
  dependencies, dependants, full ref and seeds stay; a `default card` button switches back (per
  page). A template that does not parse, fails or whose evaluator does not load shows the error
  and the default card (no retry loop). Loaded through the same lazy `loadTemplating()` as tail
  templates (now three modules), only when a selected node has a template. The tui and the Rust
  client ignore `template`. `salmon-ops-serve-fixture ... --card` gives the bundle node an example.
  Tests: `Test/CardTemplateSpec.hs` (QuickCheck: a template changes neither representative nor
  ref/help/notes; other dynamics still compared; a mutant not filtering it fails both properties
  and the HTTP case), `ui-test/card-template.test.mjs` (unit + seeded properties, 12 seeds; run by
  `Test/UiTailTemplateSpec.hs`), `Test/ServeHttpSpec.hs` (`/dag` carries it on that node only,
  schema-valid; another template is no collision and the node stays converged). **Run by hand in
  Chrome** (the fixture under `serve --http` behind a loopback `socat`): the card drew from the
  template, the switch went to the default card and back, a plain node's panel was unchanged and
  a fresh page selecting it fetched no template module. **Not run**: a failing template in a
  browser, the tui/Rust clients against a `template`. Open for the owner: named template
  libraries vs inline sources, templating the graph box itself, and a CSP.
  **Builtin cards** (feature 91138a85, `Salmon.Builtin.Cards`, **opt-in**): card templates for
  four builtins, `fileContents path`, `directory path`, `systemdService cfg`, `pgDatabase port
  db` (each also as a `…Card` value), attached per node with `withCard src op` (=
  `amendNode . withCardTemplate`, root only). No builtin attaches its card itself, so no
  existing `/dag` changes; making them default is an owner decision (a one-line change per
  builtin plus `/dag` goldens). One skeleton (`renderCard`): help, identity facts (a table),
  the last check in the node's words (sentences per verdict, `Verdicts`), its reason, a
  conflict warning, what `up`/`down` do, then notes/dynamics/output folded. The baked-in
  values are only what `ref`/`help` already publish (paths, unit, scope, unit dir, database,
  port), quoted by `tramajString` (escapes `"` `\` `` ` `` and every control character); a file's
  contents, a password or a digest of either are never taken. The page's `check` comes from
  `/dag` only (live events do not update it), so a page loaded before the first check says
  "no check result on this page yet" until reloaded (seen in Chrome).
  Tests: `Test/BuiltinCardsSpec.hs` (a card leaves the builtin's representative, ref, help,
  notes and dependencies unchanged; renders each card and 300 random strings to JSON for
  `ui-test/builtin-cards.test.mjs`, which draws every card per verdict and conflict, checks
  the right sentence and only it, the facts and the reason, 200 seeded random contexts, and
  that every quoted string reads back as itself). Mutation-checked: dropping the backtick
  escape, and swapping the failure/unknown arms, each fail. `salmon-ops-serve-fixture … --card`
  also cards the fixture's file nodes. **Run by hand in Chrome**: the file card drew from the
  fixture's `/dag`, with paths wrapping (`td code { overflow-wrap: anywhere }`). **Not run**:
  the directory, systemd and Postgres cards in a browser (node-only), and any card against a
  real systemd or Postgres.
  **GCP and Postgres cards, and links out** (feature d8a79380, still **opt-in**):
  `Salmon.Builtin.Cards.Gcp` (instance, address, firewall rule, subnet, DNS zone, record set
  (`recordSet True` for a resolved one), bucket, secret, secret file, application LB root) and
  `Salmon.Builtin.Cards.Postgres` (user, userPassFile, replication user, replication slot,
  hba line, alter-system, server TLS), each taking the builtin's own declaration value. A
  `Card` now has `cardLinks :: [Link]` (label, url), drawn under the facts; an empty list
  renders exactly the template it did before. Every GCP card links to its Cloud console page,
  `consoleUrl segments project` (each segment and the project percent-encoded,
  `Cards.percentEncode`), built from the declaration's public names only; where a resource has
  no stable page (address, record set, regional ALB) the link is to the list or the zone.
  **The console URLs were never followed against a real project.** What a card never takes: a
  password (the pg cards take only the role), an instance's metadata (a startup script),
  a secret's bytes or any digest; for a password file, a secret file or a TLS key, the path
  only, and present/missing comes from the node's own check. The page side: `a` is a card tag
  (still not a tail tag), and its `href` is kept only when `safeHref` accepts it (an absolute
  `https:` URL with no user/password); `ui.js` sets `target=_blank`,
  `rel="noopener noreferrer"`, `referrerPolicy=no-referrer`. A spec carries an `href` key
  only on an `a`, so other specs are unchanged. Tests: `BuiltinCardsSpec` (all cases
  presentation-only; no card contains the fixture's password, metadata or contents; every GCP
  link is https console for its own project; one URL by hand, one encoded; `percentEncode`
  property: only unreserved + `%XX`, decodes back), `builtin-cards.test.mjs` (each card's
  links drawn as `a`s with exactly those hrefs), `card-template.test.mjs` (bad hrefs:
  `javascript:`, `data:`, `http:`, relative, credentials; `safeHref` property; an `href` on
  another tag ignored; a tail still refuses `a`). Mutation-checked: dropping the `https:`
  test in `safeHref` fails two tests. **Not run**: any of these cards in a browser (node-only),
  against real GCP or Postgres.
  **Docs pages per builtin** (feature 42358f5a): a `Card` has `cardDocs :: Maybe Text` (a page
  slug), and `renderCard` draws `allLinks` = `cardLinks` then `docsLink slug` (label `docs`,
  `docsBaseUrl <> "/builtin-<slug>.html"`, `docsBaseUrl` a constant: the GitHub Pages site,
  `https://lucasdicioccio.github.io/salmon`). Every existing card names a page. The pages are
  **hand-written** markdown, `resources/builtins/<slug>.md` (README = the index), mirrored by
  `sync-repo-docs.sh` to `builtin-<slug>.html` in the "Builtin nodes" sidebar group, so
  `salmon-docs-sync` already counts them as inputs. The link is in the template only (out of
  the representative): nothing restarts, and nodes without a card are unchanged. Tests:
  `BuiltinCardsSpec` (every card names a lowercase-dash slug, the docs link is its last link
  and is drawn, `resources/builtins/<slug>.md` exists; one URL by hand), `builtin-cards.test.mjs`
  (now fed `allLinks`, so the docs `a` is checked like a console one). **Run**: those specs,
  `sync-repo-docs.sh` and a `kitchen-sink produce` into a scratch directory (22 pages, the
  index's links resolve under `/salmon/`). **Not run**: a card's docs link in a browser, and
  `docs/` was **not** regenerated, so the published links 404 until the owner runs
  `build-site.sh`/`salmon-docs-sync`. A pages-only drift (a card sentence changed, its page
  not) is not tested. Open for the owner: overriding the base (for a fork) from `serve`.
  **On the kitchen-sink site** (feature 6b166715): the pages already are a kitchen-sink input
  (the mirror above writes `website/src/builtin-*.cmark`, a `documentation`-layout page each),
  so a produce puts them in `json/doc-search.json` and every documentation page's sidebar, and
  `docsLink` already points at those produced pages. What was missing is only the published
  copy: `docs/` predates them, so the live search and links lack them until `build-site.sh`
  (or `salmon-docs-sync up`) is run. `BuiltinCardsSpec` now also pins `docsBaseUrl` to
  `publishURL` + `basePath` of `website/src/kitchen-sink.json` (skipped loudly without the
  source tree), so moving the site breaks a test rather than every card's link. **Run**: a
  `build-site.sh` into a scratch directory: 76 pages, 41 `builtin-*.html` (40 cards + index),
  each with entries in `doc-search.json` and linked from `docs.html`'s sidebar. `docs/` not
  regenerated (no publish from the PR).
  **SSH, key/certificate, Patroni/pgBackRest/HAProxy cards** (feature e593a79b, still
  **opt-in**): `Salmon.Builtin.Cards.Keys` (`sshKey`, `sshCaSign` for `Keys.signKey`,
  `sshAvailable` and `metadataSshCa` from `Gcp.SshAccess`, `tlsKey`, `signingRequest`,
  `selfSigned`, `certificateAuthority`, `caSigned`, `jwkKey`, `wgPrivateKey`, `wgPublicKey`)
  and `Salmon.Builtin.Cards.Patroni` (`patroniMember`, `preferredLeader`,
  `pgBackRestConfiguration`/`Stanza`/`FirstBackup`/`Restore`, `haproxy` for `Haproxy.setup`'s
  service). A key or certificate card takes the declaration only (type, paths, CN, principals,
  validity) and never reads a file, so it cannot show a key, a fingerprint or a digest;
  present/missing is the node's own check, drawn as the verdict. A pgBackRest card names an S3
  archive by its kind only (no bucket, endpoint or path); a credentials file (Patroni's, the
  REST API's, pgBackRest's fragment) is shown by path. No card says who leads. One link only,
  `metadataSshCa`'s project metadata page (`consoleUrl ["compute","metadata"]`); Patroni's
  REST API is http and so not linked. A card's verdict sentences must not contain one another
  (`builtin-cards.test.mjs` checks each verdict draws only its own), which the first draft of
  three cards broke. Tests: the new cases in `BuiltinCardsSpec` (presentation-only, no S3
  bucket/endpoint on any card, drawn under tramaj-js). **Not run**: any of these cards in a
  browser, against real keys, Patroni, pgBackRest or HAProxy; the metadata console URL never
  followed. Left for later: Postgres templates and clones (`SreBox.PostgresTemplate`, in
  `salmon-ops-recipes`, so their cards belong there). Each new card has its page under
  `resources/builtins/` (`ssh-*`, `tls-*`, `jwk-key`, `wireguard-*`, `gcp-ssh-*`, `patroni-*`,
  `pgbackrest-*`, `haproxy-service`), hand-written from the card's sentences and the builtin's
  code; `docs/` not regenerated.
  **The rows view** (`ui.js`: `setView`, `renderRows`, `topoOrder`, `shownDeps`, `gutterLayout`) is an
  opt-in second view next to the graph, behind the header's `rows` button (the choice is remembered
  in `localStorage`, `salmon-view`; with nothing stored the page opens on the graph as before, and
  the only change to the default page is that button). One row per node in a topological order
  computed in the page (Kahn, ties in `/dag`'s order, since `dagOrder` is not dependency-first;
  what a cycle keeps from being ready is appended), with state, `#short` and shorthand, a "since"
  cell and a "progress" cell, and on the left a gutter drawn like `git log --graph`: a node's lane
  runs from its row to its last dependant's, a node takes the lane of a dependency that ends on its
  row (so a chain is one straight line), else the lowest free lane; lanes narrow past 280px rather
  than widen the gutter. Same selection, panel and edge highlight as the graph. A filter by state
  keeps the edges through hidden rows as dashed lines to the nearest shown dependencies. **No
  server change, so its times are the page's own**: a state is stamped when the page sees it
  change (a node in the first `/dag` has no "since"; one in a later `/dag` was just declared), a
  run is timed from `eval` to `done`/`failed` as they arrive, and a run already under way in a
  node's `tail` when the page first sees the node is shown as a lower bound (`running ≥ 3s`). A
  page reload loses them; a re-fetch of `/dag` keeps them. "progress" is the node's last
  `msg|` line (`NodeLog.say`) since its last `eval`, from the stream or seeded from `tail`; for a
  node that said nothing it shows the last failure reason, muted. The hidden view is not drawn
  (switching calls `render()`), and the graph's first fit waits until its viewport has a size. Run:
  the pure parts (`topoOrder`, `shownDeps`, `gutterLayout`, `tailRun`) extracted and checked under
  node on 200 random DAGs (dependencies precede, filtered edges are nearest shown ancestors, no two
  nodes share a lane over overlapping spans) and a 20k-node layered graph (~60ms, 101 lanes); the
  page in a private headless Chrome against `salmon-ops-serve-fixture run serve --http` (via
  `socat` to TCP) with `--build`, a seed failing under `/proc` (errored, blocked), the filter,
  selection, reload and a 600px width. Not done: server-side timestamps (would need `/dag` or
  `/status`, the openapi document and the goldens), a time-axis strip; the Rust client and
  `salmon-tui` have no rows view.
  Test/ServeEventsSpec.hs`: a
  seeded (`SALMON_EVENTS_SEED`) mid-pass disconnect-and-`?since=` equals an uninterrupted
  subscription; strictly increasing numbers across the three streams with `supervise on` and
  a node whose `check` always fails; ring overflow; `?async` then `?since=`; snapshot `seq`;
  filters; keep-alive and cleanup. One hazard it documents: the suite runs groups in parallel
  in one process and nothing in the tree passes `close_fds`, so a child spawned by another
  test inherits any fd not marked close-on-exec — `network`'s `socket` sets `SOCK_NONBLOCK`
  but not `SOCK_CLOEXEC` (its `accept` does), and `process`'s `createPipe` is plain — which
  showed up as a loop whose stdin never hit EOF and a hung-up client whose socket stayed open;
  the spec marks its own fds.
  **Startup window (load-bearing for every spec that forks a loop beside a server).** The
  socket is bound before the loop runs, `serveLoop` installs the read accessor
  (`serverObserver`) on its first line, and the inbox is published by `serverProducer` in a
  thread the loop *forks*: until both are in, a read answers `503 "the loop has not started"`
  and a command `503 "the loop is not taking commands"`. That is the server's correct answer
  for that moment (production has the same window, microseconds wide; nothing gates the bind
  on it), so the specs wait instead: `Http.awaitLoop server` (STM `retry` on both `TVar`s,
  bounded by a 10s `timeout` in the harness) after the `forkIO` in `ServeHttpSpec`,
  `ServeEventsSpec`, `ServeTlsSpec` and `ClientModelSpec`. Without it, the first `sync` of a
  case raced the fork and the full Layer 0 suite under load failed 1-3 serve cases per run.
  Separately, `ServeEventsSpec`'s ring-overflow case read `Events.lastSequence` right after
  `?async history` was *queued*; under load the history's own events landed after that read
  and the ring's window moved by two (`[21..28]` vs `[21..30]`); it now reads the number once
  the marker's `hung-up` is on the stream. *Run (2026-10-16, 20-core host, 20 extra `yes`
  CPU hogs, heavy group removed from `Main`):* full Layer 0 suite 5x before (9 serve-class
  failures: 8x 503 on the first `sync`, 1x ring) and 6x after (0 serve-class); the six serve
  specs alone (`ClientModel`, `ServeEvents`, `ServeHttp`, `ServeTls`, `ServeSocket`, `Serve`),
  40 hogs, 20x before (14 targeted failures: 11x 503 on a first command, the client's text
  being `Refused 503 "the loop is not taking commands"`, 3x ring) and 20x after (0). The
  untargeted flakes in that subset, seen both before and after: `ServeSocketSpec` "two clients
  interleaving" (own reporter saw 28 of 30), `ServeSpec` "up threw is retried" / "retired
  declaration survives a failed down" (an extra attempt) / "`converge --select` restricted to
  nothing", and `ServeTlsSpec`'s real 2s session expiry. Other flakes seen in the
  same runs and *not* addressed: `EdgeListSpec` 100k fan over a minute, `UpkeepSpec`
  pause/resume, supReapply and "a sibling in the middle of its own up" (10s timeouts; since fixed, see `Actions/Upkeep.hs`), `ServeSpec` "retired declaration survives a failed
  down" (teardown attempted twice), `PostgresPairPrereqsSpec` "Text file busy" on shimmed
  scripts (ETXTBSY; likely, not confirmed: a shim exec'd while a child forked by another thread still
  holds the shim's write fd),
  `FollowRegistrySpec` dns, a `ServeTlsSpec` read with an unminted
  cookie unanswered in 10s, and `QemuShutdownSpec`'s real-qemu run state.
  **`Actions/Serve/StatusSink.hs`** is milestone 5 of `specs/pull-mode.md`: `run serve
  --status-sink PATH|URL [--status-sink-interval S] [--status-sink-host NAME]` writes a JSON document
  about this host — `salmon-status: 1`, `host` (`--status-sink-host`, else `uname -n`), `written`, `mode`, `labels` (the document applied per
  followed label: id, sha256, when), `status` (the very object `status --json` prints) and `last`
  (the last `converge-stop` and the last follow-stream object, tagged, as `--json` prints them) —
  to a temp file renamed over `PATH`, so a reader never sees half of one — or, when the address
  has the shape of an `http(s)://` URL (`StatusSink.isUrl`), `POST`ed there as `application/json`
  (`postDocument`; non-2xx, a refused connection or a 10s timeout throw, so they are `SinkFailed`
  like an unwritable path; no auth beyond the URL). It is **a reporter and
  a timer, not a producer**: `sinkReporter` is composed beside the loop's `Reporter Tagged` with
  `reportBoth` and wakes the writer on `ConvergeStop` and `Follow.Injected`; `sinkObserver` is
  handed to `serveObserved` (sequenced after the HTTP server's) and reads the world through the
  same accessor `/status` does; a tick every interval rewrites it regardless. Nothing about it
  touches the inbox, so no write ever stands a machine down, and a host gone quiet is one whose
  `written` is old, not one whose file says all is well. A write that fails is `Serve.SinkFailed`
  — once per run of failures, re-armed by the next success, emitted from the sink's thread and
  attributed to nobody — and the loop keeps serving. **Load-bearing: `writeNow` re-throws an
  asynchronous exception** instead of reporting it. `withSink` ends the writer with `withAsync`'s
  cancel, which waits uninterruptibly for the writer to be gone; when `writeNow` caught that cancel
  as one more failed write (`SinkFailed ... AsyncCancelled`), the writer kept looping and the wait
  never returned, so `quit` never returned either under `--status-sink`. The test could not be
  interrupted either (in the hung runs SIGINT did nothing, and SIGTERM worked once and was
  ignored twice). This was a product defect, not only a test
  one. It was the Layer 0 hang (`StatusSinkSpec`'s two-host case, roughly 1 run in 100, more under
  load, whenever the cancel landed mid-write). `Test/StatusSinkSpec.hs` pins it by making the
  status read block, so the cancel always lands inside the write; `withHost` there runs the loop
  on its own thread and fails after 20s instead of hanging. The two `ServeSpec` ticker shells that
  were seen alive in hung runs were a consequence, not the cause: `quit` leaves a managed process
  running, so every run kept them until the process exited, and one that lost the race with
  its temp dir's removal outlived the suite. Those cases now let go of the ticker before
  leaving (`releaseManaged`: `autoconverge on`, `clear`, then wait for `Released`), and
  `withTickers` kills any recorded group that is still there. The shells spawn with `close_fds`,
  and `withSession` uses `privatePipe` and still ends its loop when the body throws. The fetcher's `Applied` gained `appliedAt`
  and its cell is made by the caller (`Follow.newApplied`, beside `newMode`) so `Followed` can
  carry `followedApplied :: IO [AppliedDocument]`; the spec's "the sink is an op in the host's
  graph" was not done, because a node runs *in* a pass and the sink must write *after* it. The
  fetcher's reports are the fourth `Tagged` stream (`FromFollow`, `stream: "follow"`) as of the
  same change — before it they printed as text whatever `--json` said, and no sink could see
  them. **`Actions/Fleet.hs`** is the reader: `readStatusDir` (every `*.json` that parses as a
  sink document, the rest listed with why) and a pure `fold` — one `Row` per document in host
  order, `converged`/`errored`/total read off `status.nodes[].convergence`, the label filter,
  `rowStale` past `optStale` (a visible fact, not a decision: nothing decides a host is dead) —
  which `salmon-fleet status DIR [--label L] [--stale S] [--json]` in `salmon-apps` is a thin
  command line over. Two documents naming one host are two rows; the fold reports, it does not
  pick. See `Test/StatusSinkSpec.hs`.

  `Test/ServeModelSpec.hs`'s "input producers" group drives the loop from two lockstep
  in-memory producers and checks the world matches the one-script run.
  **`Actions/Follow.hs` is the second producer**, pull mode (`specs/pull-mode.md`, milestones
  2–3): `run serve --follow DIR --label L [--label L]... [--follow-base S ...]` fetches a JSON
  `Document` per label from a `Registry` (`directoryRegistry`: one `<dir>/<label>.json` per
  label) and injects the *diff* against that label's previously applied document — `up` for
  seeds newly present, `down` for seeds gone from it and from every other followed label's
  document, since the ledger keys a declaration by its directive and cannot tell one label's
  copy from another's. Three things there are load-bearing. **Change is detected before
  injection** (the registry's stamp — mtime and size — decides whether to read, the sha256
  digest whether anything changed, and the seed-set diff whether anything is declared): an
  unchanged round is invisible to the loop, because every inbox entry stands the machines down
  and a poller that injected on every tick would starve supervision (`Test/FollowSpec.hs`'s
  "rewriting the same bytes injects nothing" is that rule as a test). **A diff is one `Batch`
  inbox entry**, a `Line` constructor the loop runs with `autoconverge` held off, restores to
  whatever the operator had set, and follows with one `converge` — one entry so nothing
  another producer types lands in the middle of it, and restored by the loop because only the
  loop knows the setting. **The fetcher is a named actor in `history`**: `Origin` grew
  `Loaded path` and `Fetched Provenance` (registry, label, document id, digest), every
  `Epoch`/`LogEntry` carries the origin of the line that made it, and `history` renders it as
  a trailing `[fetched ... label=... id=... sha256=...]` — a typed line renders as before. The
  first round runs synchronously and stdin is held behind it (`Follow.gated`), so the first
  convergence is what the registry says, and what it found is injected at once.
  **Tests publish registry documents by rename (`Test.Harness.replaceFile`), never in place**:
  the fetcher runs in the test's process, GHC locks files per process, and a document that
  stays malformed is re-read every round (its stamp is not kept), so an in-place write could
  land mid-read and throw "resource busy (file is locked)" in the test (seen once on `main`
  in "a document that cannot be read…"). The fetcher's side of the same lock is a contained
  `FetchFailed`, pinned by "a document held open for writing is a failed fetch…".
  **When every later round runs, and when what it found reaches the loop, is
  `Actions/Follow/Scheduler.hs`** (milestone 3): a pure step over a small state (consecutive
  failures, the next round's deadline, a pending change and when it was first and last seen)
  and one `IO` loop around it that takes a `Clock` from the caller — the system's, or a test's
  that moves time (`Test/FollowSchedulerSpec.hs`). Toward the registry, a ladder: a successful
  round (changed or not) polls at `base`, a failed one — the registry threw, or its bytes do not
  parse; a label with no document is *not* a failure — at `min(cap, base·factor^(n-1))`, every
  delay jittered so a fleet does not poll in step. Toward the loop, a quiet window: a changed
  document is set aside as that label's latest `Seen`, and injected once the registry has been
  quiet for `debounce` or `max_wait` after the first pending change, diffed against the document
  last *applied* — so three writes inside one window are one diff and one pass, and a
  half-published state is never applied. A window can close over several labels at once, which
  is why `Batch` carries `[(Origin, ServeCommand)]`: one inbox entry, each declaration still
  naming its own document in `history`. `fetch` is the one place inbound events touch the
  scheduler — a round now, the ladder forgotten, whatever is pending injected the moment the
  round is over — and since the loop cannot call into a producer, `serveFollowing` takes the
  hook it pulls (`serveProducers` is that with none; without `--follow`, `fetch` says nothing is
  being followed) and `Scheduler.Poke` is the flag the fetcher's clock wakes on. A round and an
  injection due at the same instant go round first, deliberately: a poke makes both due now, and
  its point is to inject what that round finds. The flags are `--follow-base` (30s;
  `--follow-interval` is its older name), `--follow-factor` (2), `--follow-cap` (10m),
  `--follow-jitter` (0.2), `--follow-debounce` (5s; 0 injects at the round that saw the change)
  and `--follow-max-wait` (60s).
  **The last applied document survives a restart** (milestone 4): with `--follow-cache DIR`,
  `injectPending` writes each label's just-applied document — bytes, digest, id — to
  `DIR/<label>.applied.json` (a temp file and a rename, so a crash mid-write leaves the previous
  entry), and the startup round replays it for any label whose fetch *failed* (the registry
  threw, or its bytes did not parse — a label the registry answers `Absent` for is not replayed,
  the registry answered). A replayed document is that label's `Seen` with no stamp, so it goes
  through the same diff and batch as a fetched one, and its digest is compared exactly as an
  applied one's is: a registry coming back with the same bytes injects nothing, which is the
  starvation rule across restarts. `Serve.Mode` is what `status` says about it — `interactive`
  (no `--follow`), `following` (the world is what the registry last said), `replay` (at least one
  label came from the cache) — and it is only ever *entered* at startup, because the cache stands
  in for a world, not for a round: before the first round there is nothing else, and after a
  successful one the world already is the registry's last word, a later failure changes nothing
  about it, and the scheduler's `Backoff` is what says the registry is gone. `Replay` turns to
  `Following` at the first later round in which every label answers. The loop reads the mode
  through `Serve.Followed` — the fetch hook and an `IO Mode`, one record in the slot the hook
  had, `Nothing` meaning interactive — and `StatusReport` carries it as its first field, so the
  text render's first line is `serve: mode: ...` and the JSON object has `mode`. `Document` also
  gained an optional `published` (RFC 3339; a *malformed* one is a parse error, not ignored), and
  `--follow-refuse-older` refuses a fetched document published before the one already applied
  *or pending* for its label (`Stale`, not injected) — off by default, and without `published`
  on both sides the latest is whatever the registry says. A cache entry that cannot be read
  (`BadCache`) or written (`CacheFailed`) is reported and otherwise ignored; the cache never
  takes the loop down. `directoryRegistry` now *throws* when its directory is missing rather than
  answering `Absent`, since that is the difference between "the registry is unreachable" and "no
  document for this label", and the cache hinges on it. See `Test/FollowCacheSpec.hs`.
  **The other registries are `Actions/Follow/Registry.hs`** (milestone 6), one `Registry` value
  per backend, each owning the template that turns a label into an address, chosen by the shape
  of `--follow` (`parseAddress`) and opened by `open`; `follower` and the scheduler see none of
  it. `Registry/Git.hs` (`git+URL[#BRANCH[:SUBDIR]]`): cloned once into `--follow-workdir` (default
  `checkout` under the cache directory, else a temp directory named by the repository), then
  `git fetch` and `git reset --hard` onto the branch every round, all through `Binary` with
  `GIT_TERMINAL_PROMPT=0`; the document is `SUBDIR/<label>.json` in the checkout and the *stamp is
  the commit*, so a round that finds the same commit reads nothing. The subdirectory comes after
  the branch, not after the URL, because URLs have colons of their own. `Registry/Http.hs`
  (`http(s)://...`, `{label}` placed or `/<label>.json` appended): the stamp is the `ETag`, else
  `Last-Modified`, sent back as `If-None-Match`/`If-Modified-Since` so an unchanged document is a
  `304` and no body crosses; `404` is `Absent`, anything else throws (a failed round). One manager
  per registry, `--follow-timeout` on the whole response. `Registry/Dns.hs` (`dns:ZONE`): one
  `TXT` at `<label>.ZONE` reading `v=salmon1 url=<https url> sha256=<hex>`; **the record's digest
  is the stamp**, so a round is one lookup and the URL is fetched only when the announced digest
  moved, and a body that does not hash to what the record announces throws `IndexMismatch` —
  a failed round with that reason, never applied. The resolver is a `Resolver` record so tests
  stub it; the shipped one shells out to `dig +short` (nothing in the tree resolved DNS before,
  and one TXT lookup did not buy a resolver library). The bucket backends (`s3://`, `gs://`) are
  the HTTP one under a URL template (virtual-hosted S3, GCS's `storage.googleapis.com`, or
  path-style under `--follow-bucket-endpoint`): public or presigned objects only, no SDK, no
  credentials. **`followVerify`** is the verify-before-inject hook: `Digest -> ByteString -> IO
  (Either Text ByteString)`, run on the raw bytes after the digest comparison and before the
  parser, on every backend *and on a cache replay* (a cache file is as writable as a registry
  file); a `Left` is `Rejected label digest reason`, a failed round, never injected and never
  cached; a `Right` is *the bytes the loop parses*. `noVerifier` hands back what it got and is
  the default — **unsigned mode is the default** — and `Binary.untrackedExecOutput` is
  `untrackedExec` handing stdout back, for `git rev-parse` and `dig`. See
  `Test/FollowRegistrySpec.hs`: a bare repo, a `warp` server with `ETag`s, a stubbed resolver.
  **`Actions/Follow/Signature.hs` is the verifier that fills the hook** (E2, the spec's "Signed
  documents"): `run serve --follow ... --follow-key FILE` (repeatable, any one matching signature
  accepts) sets `followVerify = signedVerifier keys`, and a document must then arrive as a
  *signed envelope*, `{"salmon-signed": 1, "document": <the document as fetched>, "signatures":
  [{"key": <id>, "alg": "EdDSA", "sig": <base64>}]}`, signed over the canonical bytes of the
  `document` member. Canonical means `Data.Aeson.encode` of the parsed `Value` — sorted keys
  (aeson 2's `KeyMap` is a `Map` under its default flag; the plan pins aeson 2.2.5.1) and one
  spelling per scalar — so a registry, proxy or pretty-printer re-serialising the envelope leaves
  the signature valid, and both signer and verifier parse-then-encode with the same function
  rather than depending on a canonical-JSON library. The verifier hands the loop the *inner*
  document, so what `Document`'s parser sees is exactly what was signed; the digest kept
  everywhere (change detection, `Rejected`, `history`, the cache) is that of the bytes *as
  fetched* — the envelope — because the cache keeps those bytes and a replay goes through the
  verifier as a fetch did (`readCacheEntry` is the read without the parse). Keys are **JWK
  files** — the format `Nodes/Keys.hs` already writes with `jose` — and the algorithm is EdDSA
  on Ed25519 (`jose` on `crypton`, already dependencies; RSA/EC keys sign with `bestJWSAlg`);
  `none` and the HMACs are refused outright since a public key verifies neither; the key id is
  the RFC 7638 SHA-256 thumbprint. Refusals name their cause: unsigned under a key, an envelope
  that does not parse, no signatures, or every signature failing (which key, and why). A
  `--follow-key` that does not load exits 1 with the path before any loop starts. `salmon-fleet
  keygen --out FILE` (FILE 0600 and FILE.pub) and `salmon-fleet sign --key FILE < doc > signed`
  are the controller's half. Out of scope: rotation/revocation beyond several `--follow-key`s,
  signing inside a registry. See `Test/FollowSignatureSpec.hs`.
  **Key kinds (feature `f10537ae`, 2026-12-13).** `salmon-fleet keygen --alg KIND` (default `ed25519`, so the
  command without it writes what it always did) also writes `p256`, `p384`, `p521` (ECDSA: ES256/ES384/ES512) and
  `rsa2048`, `rsa3072`, `rsa4096` (RSA-PSS: PS512) pairs (`Signature.generateKeyPairOf`, `KeyKind`). **The signer now
  refuses a key that signs nothing a host verifies** (`Signature.signingAlgorithm`, called by `signDocumentFor`, so
  by `salmon-fleet sign` too): a symmetric (`oct`) JWK, which `jose` would have used for HS512 (an envelope every
  follower refuses, whose `key` member was the thumbprint of the secret itself, and whose "public half" `writeKeyPair`
  would write to `.pub` is the secret); an RSA key under 2048 bits; an X25519 or X448 key. The reasons are fixed
  words, no key byte and no `jose` error text. Before this, the `oct` key signed; the other two already failed inside
  `jose` with its error's `show`. RSA-PSS salts and ECDSA draws a nonce, so two signings of one document differ: only
  what an envelope verifies to may be compared (the turnup's host document check does). **Run (2026-12-13):** Layer 0,
  `Test.FollowSignatureSpec` "every key kind" (each of the seven through the two files, the envelope's `alg`, two
  signings verifying to the same document, the envelopes equal only for Ed25519, refused at another label, tampered,
  under three other keys) and "a symmetric key, an RSA key under 2048 bits and an X25519 key" (hand-written JWKs:
  read as private keys, refused by `signingAlgorithm` and `signDocumentFor`, no key byte in the reason); Layer 1, the
  directory-registry loop with a cache (`followingSigned`) run again with a P-256 and an RSA 2048 pair: applied,
  tampered refused and never cached, cache replayed, swapped key refused. By hand, the built binary: `salmon-fleet
  keygen --alg p384|rsa3072` and without `--alg` (0600 and `.pub`), `sign --label nas` with each (`alg` ES384, PS512,
  EdDSA), `--alg rsa1024` refused listing the kinds, and `sign` with a hand-made `oct` key exiting 1 with the refusal.
  **Not run:** keys made by other tools (a
  PEM converted to JWK, an RSA JWK without the CRT members), Ed448 and secp256k1 (accepted by `bestJWSAlg`, not
  made by `keygen`, not tested), a host `run serve --follow-key` process (the loop ran in process).
  **A signature is bound to the address it was signed for.** `Verifier` takes the label the
  bytes were fetched *for* (`Label -> Digest -> ByteString -> ...`), because a registry that can
  be written to but not signed for could otherwise copy a validly signed `canary` document to
  `prod`'s address and every host following `prod` would apply it; the cache, read back through
  the same verifier, was exposed the same way. Two rules: the document names its label in a
  top-level `label` member — *inside* what is signed (a label beside the signatures would be
  unsigned) — and a mismatch is refused naming both labels; and a key may speak for some labels
  only (`--follow-key LABEL=FILE`, repeatable; a bare `FILE` speaks for any label, and
  `Signature.parseKeySpec` treats a path containing `=` as a path). `salmon-fleet sign --label L`
  writes the label and refuses a document already naming another. A signed document with no
  `label` (signed before this) is refused by default, the reason saying how to migrate; **`--follow-accept-unlabelled`**
  is the migration flag, off by default, and it does not weaken a document that does name a label.
  `--follow-refuse-older` is still opt-in, so an older signed document for the *same* label can
  still be replayed without it.
  `ServeCommand.DeclareInline` exists for a document's `{"directive": {...}}` entries and is
  never spelled by a line of the input language. And a `Configure` that throws is now a
  `BadSeed` report rather than the end of the loop, for typed and fetched lines alike —
  a document's author is not at the keyboard, and their typo must not cost a host its
  supervisor.
  (R2): `force`/`recheck`/`pause`/`resume [--select P]... [--exclude P]...` finally make
  `Op/Mailbox.hs`'s `Instruction`s reachable from the input language, reusing
  `parseSelection`/`resolveWorldSelectors` the same way `status`/`query`/`converge --select`
  already do. The one thing that isn't free: `stopTending` runs before *every* command, `status`
  included, so there is never a live mailbox to post into at the moment one of these is typed —
  a one-shot machine doesn't survive the command that named it the way a `Kept` one does. So the
  instruction is queued on `Tending` (`tendingPending`, a `Map Ref [Instruction]`) instead of
  posted, and `startTending` delivers the whole queue the moment the *next* supervisor's
  machines exist — both freshly started and adopted — then clears it: "force this node next
  time you look at it", the smaller of the two options and, per the node's own machine already
  treating a queued `Pause` followed by a `Resume` correctly in delivery order, the right one.
  A selected node that no live machine ever answers to (excluded, retired, never tended) drops
  the instruction silently, same as `Upkeep.instruct` always has; the operator already saw how
  many nodes matched at declare time (`Instructed`), which is a count of the selection, not a
  delivery receipt.
  A node with a `managed` action is handled differently again, and the difference is all about
  ordering. It is **invisible to both passes** (`gateFor` skips it, and `stateWriter` ignores
  that skip so the pass cannot claim it converged): there is nothing a one-shot `up` could do
  with it and nothing left for a one-shot `down` to do. Its machine is `Kept` across commands
  rather than stood down with the others. And `settleManaged` runs **before** a convergence
  pass, letting go of the machines for anything this world no longer wants up — that ordering is
  the point, because the down pass is what removes a daemon's config file and working directory,
  and it must not do so while the daemon is still running. Recording such a node down there is
  exact rather than optimistic: for an effect that only exists while something holds it,
  "nothing holds it" is what being down *is*. Leaving the loop leaves these processes running,
  which is what `quit`'s "changing nothing on the way out" has always promised. Neither pass
  touches a graph: `worldDag` rebuilds one walkable structure from the magma and the ledger's
  precedence via `Dag.fromMagma`, and both directions run over it. `epochGraph` survives for one
  reason only — `--select` resolves *path* patterns, and a `Dag` has `Ref`s and edges but no
  paths. Registered `Rewrite`s run once per convergence pass (not per declaration), because what
  they partition on is a property of the whole ledger at that moment.
- **`Client/Http.hs`** and **`Client/Model.hs`** are milestone 6 of `specs/generic-server.md`, the
  client's half, with no terminal in them. `Salmon.Client.Http` is a small typed client over
  `http-client` for the unix socket (`newUnixClient`) or an `--http-tcp` listener (`newTlsClient`:
  `https` only, a bearer token on every request, the server's certificate verified against
  `--cacert` alone when given and the system store otherwise, no switch to skip it): `dag`/`status`/`history`/
  `seedHelp` for the reads — which bypass the loop and never stand a machine down — `command`
  (sync, the reports) and `commandAsync` (the enqueue seq and origin), and `events`, which opens
  `/events` once with `?since=`/`?stream=`/`?origin=` and hands each event to a callback until it
  says stop or the stream ends; reconnecting is the caller's, with the last seq it saw.
  `Salmon.Client.Model` is the spec's `dag ⊕ events since the dag's seq`, pure: `fromDag` reads a
  `/dag` answer into one `Node` per ref in `dagOrder` (ref, shorthand, direction, convergence,
  last check, output ring, edges, paths), `step` folds one wire event — as *data*, never decoded
  back into the four report sums, so a kind the client was not written for still shows as a
  node's last event — and `rebase old fresh` joins a re-read snapshot to a model that has been
  folding. Two things are load-bearing. **Replays are dropped per stamp, and there are two
  stamps**: each node carries `nodeSeq` (the snapshot's, then each event's about it) and the
  loop-level fields (`modelPass`, `modelSupervised`, the resync request) carry `modelLoopSeq`,
  because a `/dag` snapshot says everything about the nodes and nothing about the loop — a client
  that re-reads after `declared` gets a seq past the whole pass, and one stamp would swallow the
  `converge-stop` of a pass whose start it had already shown. And **the model asks to be re-read
  rather than guessing** (`modelResync`, set by `declared`, `cleared` and `gap`): an event names
  nodes by ref and cannot describe a node the model has never seen, so the client holds no state
  the server does not, and a restart is one `/dag` read. **The `output` stream is folded into two
  fields**, because a snapshot covers one kind and not the other: a held action's `output` line is
  in the node's ring, so it is appended to `nodeOutput` under the node's stamp and a re-read
  replaces the lot; a `log` line (`Builtin/NodeLog.hs`, what a one-shot `up` said) is in no
  snapshot, so it goes to `nodeSaid` under its own stamp (`nodeSaidSeq`) and `rebase` carries it
  over, else the re-read every `declared` asks for would drop a build's tail as it starts.
  Neither sets `nodeLastKind`; both keep the last `outputKept` (200) lines. `salmon-tui` shows
  `tailLines` under the expanded node (what was said, else the ring), control characters
  blanked. Tested at Layer 0 only (`outputFolded`, the `log` events encoded by the server's own
  `Tagged.FromNode`); the TUI pane has not been looked at against a running `serve`, and the Rust
  client (`rs/`) does not fold this stream. A `/dag` answer's per-node `tail` (see `Events` above)
  seeds `nodeSaid` with what a one-shot `up` said, so a client connecting afterwards sees it.
  `renderNodeRow`/`renderHeader` are the
  text a terminal shows, kept here so `Test/ClientModelSpec.hs` can assert on it: a recorded
  pass folded onto a snapshot, replay and rebase, the SSE parser against what `Events` renders,
  and, at Layer 1, the client itself against a real `withHttpServer` (`dag`, `commandAsync`,
  `events` from that seq, the model converges).
  **The display order is `Model.Order`, not a list** (`modelOrder`; read it with `orderToList`).
  It was a list, and dropping a node filtered all of it, so a teardown (one `done` per node
  wanted down) was quadratic: 2.2 s and 4.3 GB allocated for 10 000 nodes (finding 5 of
  `resources/graph-profiles.md`). An `Order` is seat number to ref plus each ref's seats: the
  snapshot seats the refs once, a removal is a lookup and a delete, and nothing left is ever
  renumbered, which is what keeps the display order the snapshot's. Three things are deliberate:
  a ref a document lists twice keeps two seats and is removed from both (what `filter` did; `/dag`
  never sends one); `Eq` compares what is read, not the seats, so a model that dropped a node
  still equals one that never had it; and `step` never adds to the order, only `fromDag` does (a
  removed node comes back through a re-read snapshot and `rebase`). Measured after: 22 ms and
  21 MB at 10 000, 507 ms at 100 000 (one run each side, the same shared machine, indicative).
  `Test/ClientModelStepSpec.hs` holds `step` to the fold as it was, which is kept as a copy in
  the test tree (`Test/ClientModelReference.hs`, not to be improved): QuickCheck over generated
  scripts of events and re-read snapshots, 1 000 cases a property, compares everything a client
  reads after every step; further properties state the order's invariant without the reference
  and `Order` against the list operations; unit cases cover each position of a removal; one case
  folds a 100 000-node teardown within a minute. All Layer 0. *Not run:* the generated events are
  made up from the kinds the fold names, not recorded from a server; the scripts use eight refs,
  so only the scale case says anything about size; `salmon-tui` was built and its suite run but
  no terminal was looked at; `fromDag`, which now seats the order too (11 to 15 % more
  allocation than the day before; it keys the refs once for both maps), was timed after
  the change only. The web UI's fold (`salmon-ops/ui/ui.js`) was not changed because it never
  had the cost: it removes no node on an event, and its order is rebuilt only by a `/dag` read.
- **`Op/PassPhase.hs`** (feature 53211a0a, opt-in): a two-phase pass. A node is tagged
  `BuildPhase` (builds, checks: `amendNode inBuildPhase o`) or `DeployPhase` (pushes, deploys:
  `amendNode inDeployPhase o`); the tag (`Op/PassPhase/Tag.hs`, a `PassPhase` in `dynamics`) is
  scheduling only, so `Dag.representative` **filters it out** like a card template: tagging a node
  under a running `serve` is no restart, and two declarations disagreeing only on a node's phase do
  not conflict (newest wins). `PassPhase.barrier` is a `Rewrite`: among the nodes in
  `phaseDesired`, every deploy node gets every build node as a dependency (`builds x deploys`
  edges, added with one transpose; no synthetic barrier node, which would need a `Ref` and an
  action). A failed build then blocks every deploy through the drivers' ordinary containment: no
  new report constructor, no driver change, no `/openapi.json` change. Restricting to
  `phaseDesired` keeps the conservative partition: under `serve` a build being retracted is not
  made a dependency of a deploy that stays, and `run down` (nothing desired) is left as declared.
  `CommandLine.execCommandOrSeedWithRewrites` appends the barrier **last** to the registered
  rewrites, so it applies to `run up`/`run down`/`run serve`/`run tree`/`run dag` of every binary;
  with no tagged node it is the identity. A node a rewrite batches loses its tag (the batch node's
  dynamics are its own), so do not tag a node a rewrite collects. A build node that depends on a
  deploy node closes a cycle with the barrier: both are reported `Blocked` and the pass fails.
  `run up --phase build` (`RunUp`'s last field; only `build` parses, a deploy phase without its
  builds is what the barrier forbids) runs `PassPhase.buildSelection`: the build nodes and the
  closure of their dependencies; every other node gets a `Skip` from a gate
  (`CommandLine.buildPhaseGate`), and the exit code is the pass's verdict. It refuses, running
  nothing and exiting 1, when no node is tagged build (a dry run that tests nothing must not pass)
  or when a deploy node is among the build nodes' dependencies (it would deploy); a line on stderr
  says how many nodes run. Composes with `--plan` and the maintenance windows (all gates).
  Tests: `Test/PassPhaseSpec.hs` (Layer 0: the barrier's edges, builds-before-deploys order and
  containment under `upDag`, `phaseDesired` restriction, the cycle, the representative, the
  selection and its refusals, the gate, the flag parser). **Run**: those, on fake nodes recording
  their `up`. **Not run**: the concurrent driver and `serve` with tagged nodes (they only see edges,
  so nothing phase-specific is there to run, but no test exercises it), and a real build/push
  release. **Not done** (left open): `--phase build` for `run serve` (so `salmon-tui` can follow a
  dry run: a `--once` pass with the same gate), showing the phase on `/dag`/`run tree`, and tagging
  builtins: `Podman.imageHasId` (PR 219) is meant to be tagged build and `Podman.pushImageId`
  (PR 223) deploy by the recipe that declares them; no builtin tags itself.
- **`Builtin/CommandLine.hs`** wires all of the above into the CLI every salmon binary shares:
  `execCommandOrSeed` implements the two-phase protocol described below.
- **`Op/Configure.hs`**: `Configure m seed a = Configure { gen :: seed -> m a }` — deliberately
  kept possibly-pure (non-IO) so the "turn a human-facing seed into a directive" step can be
  hermetically separated from the IO-heavy "turn a directive into ops and run them" step.

`Postgres.hs`'s `psql`-based admin commands (`database`, `user`, `group`, `grant`, `adminScript`,
`replicationUser`, `alterSystemSet`, `replicationSlot`, etc.) all take an explicit `Port` and pass
it as `-p` to every `psql ...` invocation (run as `postgres` by `runuser`, see "Step 4" under `RunAs`) — this is what makes it possible to
target a specific named, non-`"main"` cluster (see `createCluster`/`ClusterName` above) rather
than always silently hitting whichever cluster happens to be on the default port. Existing callers
that only ever manage `"main"` pass `Postgres.localServer.serverPort` (5432); a caller managing
multiple clusters on one box passes each cluster's own port.

`Nodes/SecretDelivery.hs` is how a pre-provisioned secret gets onto a machine: a transport the *caller* declares,
never a recipe (recipes keep taking paths). Two of them. `uploadSecretFile` runs on the controlling machine and sends
a local file over ssh as the remote command's stdin (`sudo -n sh -c` under `WithSudo`) into a `0600` temp file beside
the destination, then chown/chmod/rename; its `check` runs `cmp` on the remote against the same stdin, then `stat`,
and `interpretProbe` reads the exit code (3 missing, 4 contents, 5 owner/mode, 255 — ssh not connecting — is
`Unknown`). `Gcp.SecretManager.secretFile` is the on-machine one: the instance reads the secret as its own service
account (`gcloud secrets versions access`, stdout captured in-process and deliberately *not* through the tracked
runner, whose report carries stdout) and `installSecretBytes` places it. Load-bearing: the bytes are read at
`up`/`check` time and never at graph build; they are in no argv, report, failure text, `help` or `notes`, **and
neither is any digest of them** (so, unlike `filecontents`, a re-declared secret is not `Stale` under `serve` — the
check is what notices); a mode granting anything to others is refused by `validatePlacement`, which is also the gate
on what gets spliced into a root shell; the `Ref` is `("secret-upload", host, path)` / `("secret-file", path)`, the
effect site; and the upload's `down` does not throw on ssh exit 255, because a failed `down` there would block the
teardown of the machine the file is on. `salmon-gcp-toy` tier 2 uses the upload through `vmp_beforeCall`.
`Test/SecretDeliverySpec.hs` runs the remote scripts under a local `sh`; neither transport has been run against a
real machine.

`SreBox.JWTSigning.signHmac` (an HS256 token from a key file, `Ref` `("sign-jwt", jwtPath)`) was a defect first:
its `up` did `print key`, writing the decoded signing key to stdout on every signing run (under `serve`, onto the
process's log). Fixed by deleting the `print` (feature 3ccf6812); nothing else changed: `help`, `ref`, `check` and
the token bytes are as before, and `Report`'s `Sign` carries the `Secret` record (type, size, path), never bytes.
`Test/JWTSigningSpec.hs` proves it by re-executing the test binary as a child (`unlessSigningChild` in `Main`,
keyed on `SALMON_TEST_JWT_SIGNING_CHILD`; capturing fd 1/2 in-process would swallow the parallel groups' output)
with a fresh 32-byte key from `/dev/urandom` per secret type, a reporter printing each `Report` to stdout and
stderr, and asserting neither stream holds the key file's bytes, the raw key, its `show`, hex or base64, nor its
SHA-256 in hex or base64. Two more defects were left for an owner decision (escalation 21efb1cb) and settled by
feature 3349f2f8:

- **Hex keys.** A `Secrets.Hex` key is the file's ASCII hex text, *undecoded*: the HMAC key is the 2N characters,
  not the N bytes they spell. That is kept exactly, so existing declarations keep writing the same tokens (pinned:
  a Layer 1 test verifies a `Hex` token under the hex text and not under the bytes, and the `help`, empty `notes`
  and `Ref` of a `Hex` declaration are asserted). The new `Secrets.HexDecoded` (in `Salmon.Builtin.Nodes.Secrets`;
  named for what the consumer does with the file, since the file itself is the same `openssl rand -hex` output as
  `Hex`'s, and `sharedSecretFile` generates it the same way) decodes the hex with `base16-bytestring` after
  stripping surrounding ASCII whitespace, so the key is the N bytes. New declarations opt in; no existing caller
  was moved (`Migrator.Ops`, `PostgresMigrations`, `GcpToy` use `Hex` for passwords, not for signing). A file that
  is not valid hex (a non-hex character, an odd length) fails `up` with
  `sign-jwt <jwt>: the key file <path> is declared HexDecoded but is not valid hex (<decoder message>)`; the
  decoder's message is an offset or "invalid bytestring size", never the character.
- **Errors.** `up` now throws (`userError`) when `hmacKey` or `Jose.hmacEncode` returns a `Left`, instead of
  dropping it with `for_` and succeeding without a token. The text is `renderSignError`: the token path, the key
  file's path and the decoder's or jose's error (`show JwtError`, whose constructors carry library texts), no key
  byte nor digest. HS256 over a `ByteString` key cannot fail in `jose-jwt`, so the jose branch is exercised
  through `signWith Jose.RS256` (Layer 0); a malformed `HexDecoded` file is exercised through a real `up`
  (Layer 1: one `Failed` node, no token file, the exception text free of the file's bytes, the key, their hex,
  base64, `show` and SHA-256).

Run: the Layer 0/1 tests above, including a real signing round trip that verifies a `HexDecoded` token with
`Jose.hmacDecode` under the decoded bytes and by recomputing HMAC-SHA256 with `cryptohash-sha256`, and the
no-key-on-output child run for `HexDecoded`. Not run: any downstream consumer verifying a `HexDecoded` token.

`Nodes/RemoteFile.hs` (`remoteFile`) is the same ssh transport for a file that is *not* a secret (a unit file, a
configuration file), asked for by a downstream stack that shipped its units `0640` through `uploadSecretFile` and
hand-wrote `ssh` for the rest. It reuses `SecretDelivery`'s `Placement`, `Elevation`, `DeliveryCommand`,
`remoteCommand`, `removeScript` and `interpretProbe`; the placement goes through `validateFilePlacement`, which is
`validatePlacement` minus the "nothing for others" rule (that rule is now applied on top of it; what
`validatePlacement` accepts and the texts it refuses with are unchanged). Differences from the secret upload, all on
purpose: the contents are a `ByteString` given at graph build, fed on a pipe; `notes` carry their full hex SHA-256,
so a re-declared file is a changed representative under `serve`; `check` compares `sha256sum` of the remote file with
that digest (embedded in the probe script) and then `stat` owner/mode, sending nothing; `up` writes a `0600` temp,
refuses (exit 7, old file kept) when what arrived does not hash to the declared digest, then chown/chmod/rename; a
missing directory is created `0755` by whoever runs the script (root under `WithSudo`); an empty file is allowed. The
`Ref` is `("remote-file", host, path)`, a different kind from `secret-upload`, so a secret and a non-secret at one
path are not reported as colliding. `down` tolerates ssh exit 255 like the upload. Needs `sha256sum`, `stat -c`,
`mktemp` on the remote (GNU coreutils). Run: `Test/RemoteFileSpec.hs` (Layer 0) runs both scripts under a local
`sh`, including through `remoteCommand`'s quoting, and checks the rendered ssh argv, `help`/`notes`/`ref`, and that
an invalid placement fails before any connection. **Not run:** the ssh leg, `sudo -n`, a chown to another owner, or
any real remote machine.

`Nodes/Rsync.hs` has `sendFile`, `sendDir`, `receiveFile` and `receiveDir` (each with a `...With` taking
`Ssh.ClientOpts`, passed through `--rsh` since rsync has no `-i`). `receiveDir` is `sendDir` in the other direction,
asked for by a downstream benchmark that had to archive a results directory on the remote before it could fetch it.
Paths mean what they mean to rsync: a remote path with no trailing slash lands as a directory of that name *under*
the local one. It is the only one of the four with a `check`: `rsync --dry-run --itemize-changes` over the same
operands (`ProbeReceiveDir`), read by `interpretProbe`. Load-bearing: the fetch and the probe both carry `--times`
(`sendDir` does not), because without it the local copies get the transfer's time, rsync's size-and-time comparison
never finds a file up to date, and the check would say `Failure` forever; the parser is lopsided on purpose
(`classifyProbeLine`: only a blank line, a `skipping ...` remark, or an itemized line with update `.` and no
attribute named is harmless, anything unrecognised is `Pending`), since a wrong `Pending` costs an rsync run that
transfers nothing and a wrong `Success` leaves a stale copy for good; a non-zero exit is `Unknown`, not `Failure`
(ssh not connecting, but also rsync's exit 23 on a dangling symlink under `--copy-links`, which fails `up` too);
the `Failure` text counts the differing items and names none; the `Ref` is `("rsync-receivedir", remote path, local
directory, user, host)` and leaves the ssh options out. Nothing is deleted: no `--delete`, and `down` is `pure ()`
as for `receiveFile`. The check costs an ssh connection and a walk of both directories every time something asks,
which under `serve` is every look a supervisor takes. `sendFile`/`sendDir`/`receiveFile` were left as they were
(same argv, `ref`, `help`, and still no `check`: adding one would change `run up` for their callers); `sendDir`'s
`Ref` still omits the remote path, so two `sendDir`s of one directory to two places on one host collide.
`Test/RsyncSpec.hs` is Layer 0 plus QuickCheck properties for the argv, the parser/verdict and the refs. What was
run with a real rsync (3.2.7): the module's flags between two *local* directories (in the default suite, skipped
without `rsync`), and the node itself end to end (`check`/`up`/`check`, change, again) through an `ssh` shim that
runs the command locally, which is opt-in (`SALMON_TEST_RSYNC_SSH_SHIM`, see the spec's header) because the suite
will not put a fake `ssh` on its process-wide `PATH`. **Never run over a real ssh connection or against a remote
machine**, nor under `serve`.

`Builtin/NodeLog.hs` is the per-node logging event: a `Line` (the node's `Ref`, a `Channel` — `Stdout`, `Stderr`,
`Message` — and one line of text) that a node `emit`s, or `say`s for a progress message of its own, *while its `up` is
still running*. `Extension.up` is `IO ()` and a recipe is a `directive -> Op` that does not know which driver will run
it, so the listener is found through one process-wide registry (`withSink`, several at once, each seeing every line,
removed on the way out) rather than threaded through 106 `up` sites; with no sink registered `emit` does nothing.
`CommandLine` registers one for `run up`/`run down` (the pass's own `Reporter Tagged`, so text or `--json`) and for
`run serve` (that, plus `Http.serverNodeLogReporter` onto `/events`). On the wire it is `Tagged.FromNode`: stream
`output`, kind `log`; as text, `  [<short ref>] out| line` (`err|`, `msg|`). Lines are handed to sinks under one lock
but are not serialised against the drivers' own reports, so a sink writes each line in one call. What is said is public
like report text: never a secret. `run up`/`run down`/`run serve` also set stdout to line buffering, since a pass
redirected to a file otherwise reported in 8k blocks. Under `run serve` the sink is registered by `Serve.serveSaying`,
which stamps each line from the loop's "line being handled" cell like every report: so a `--listen` client is sent
the lines said during the pass its own command started (`Socket.listenerNodeLogReporter`, the `--json` object), and
lines said while a node is tended between commands reach no client (a held action saying something while a command is
handled is stamped with that command, as its reports are). `/events` still carries them with no `origin`. Tested in
`Test/ServeSocketSpec.hs` (`nodeLinesReachTheirClient`) and by hand with `socat` against the serve fixture's
`--build`. Not done: the line carries no shorthand (only the ref).

**Default routing, and why ordinary builtins have empty tails** (finding of feature af1b16f9, a proposal, not done):
every command is `captured` unless its node opts in, and the only opt-ins are `Podman.BuildOptions.buildOutput`
(default `captured`), `ClipCpp`'s cmake and the `Self` remote modes. So an ordinary builtin says nothing while it
runs, and its tail is the `[updown] eval`/`done`/`failed: ...` report lines only (a failure's text carries what was
captured, stdout and stderr, through `CommandFailed`). That is why the owner saw empty tails. Proposed, for the owner to
decide: (1) no global flip, for the secrets reason above; (2) opt in, node by node, the long-running commands whose
output is plainly not secret: Debian package installs, `podman build`/`pull`, `systemctl` start/restart, `git clone`,
`cabal build`, certificate *requests* (not key material), by changing their default `Routing` to `streamed`; output
routing is not part of `notes`, so this renders nothing differently and restarts nothing, but it does change what
`run up` prints, which is why it is a decision; (3) leave `captured` every command that reads or prints a credential
(`gcloud secrets`, `psql` with statements, `SecretDelivery`, registry logins, `wg`/`netbird` keys, token CLIs).

`Binary.Routing` is where a command's stdout and stderr go, a `Sink` each, chosen per command by the node author:
`Capture` (whole, in memory, until exit: the default, and what `withBinary`/`withBinaryStdin`/`untrackedExec` still
do, through the same `readCreateProcessWithExitCode`), `Stream n` (each line reported as it is read *and* the last `n`
bytes of whole lines kept for the final report, `tailOf`), `Discard` (`/dev/null`) and `AppendTo FILE`. `captured`,
`streamed` (64 KiB tails), `streamedKeeping`, `discarded`, `appendedTo` are the usual values; `withBinaryWith`,
`withBinaryStdinWith`, `untrackedExecWith` take one, and `runRouted` is the process runner under them (both pipes
drained while the process runs, a command that never reads its stdin is not a failure, cancellation terminates it
through `withCreateProcess`). Load-bearing: **there is no global switch**, because a command whose output can hold a
secret (a CLI printing a token, a `psql` echoing a statement) must stay `captured` and only its author knows; a streamed
line is a `CommandOutput` report from `untrackedExecWith`, but under `withBinary*With` it goes to `NodeLog` under the
enclosing node's ref and is **not** handed to the recipe's reporter as well (which still gets `CommandStart` and a
`CommandStopped` carrying the tail), so a printing reporter does not print each line twice; a streamed tail always
ends in a newline and drops `\r`, so a caller parsing output should not stream it; `AppendTo` the same file for both
streams opens it once. No existing node changed what it does; the one opt-in so far is `Podman.BuildOptions.buildOutput`
(default `captured`, not part of `notes`). `CommandIO`/`withBinaryIO` is untouched: its caller already owns the
`CreateProcess` streams. `Test/BinaryOutputSpec.hs` runs it against `/bin/sh` (a line arriving while the command is
held open, a 1.4 MB stream kept as 64 bytes, each sink, a node's lines reaching a sink under its ref) and
`Test/ServeEventsSpec.hs` reads a node's lines off `/events`; the `CommandLine` wiring itself (the text line under
`run up`, a real long build under `serve`) has not been run by a test.

Remote calls and what they say while running (`Nodes/Ssh.hs`, `Nodes/Self.hs`). `Ssh.call`/`callWith` are `captured`
and declare the node they always did; `Ssh.callRouted` takes a `Binary.Routing` (same `ref`, `help`, `notes`, so
turning it on restarts nothing) and `Ssh.callTapped` also a `Binary.LineTap`, a pure `Channel -> Text -> [(Channel,
Text)]` between a streamed line and the node's log (`Binary.withBinaryStdinTapped`; `plainLines` is the identity; it
changes what is *said*, never the tail kept for `CommandStopped`). The self-call has one general form,
`Self.callSelfOpts`/`uploadAndCallSelfOpts` over a `CallOpts` (ssh client options, sudo or not, `RemoteOutput`), and
`callSelf`, `callSelfAsSudo*`, `uploadAndCallSelf*` are it at fixed options. `RemoteOutput` is the opt-in:
`RemoteCaptured` (default), `RemoteLines` (the remote salmon's text, line by line, same node) and `RemoteReports` (the
remote is run with `--json`, only for `up`/`down`, and `Self.remoteReportLines` re-tells each report). Load-bearing:
**a remote report nests under the calling node as text**, a `log` line under the caller's ref reading `remote: done
[<remote short ref>] <shorthand>` (a remote node's own line keeps its channel, an error is one line per line,
`acted`/`tended` wrappers are looked through, a stdout line that is not a report and every stderr line pass as they
are), so there is no new event, field or route and nothing to add to `/openapi.json`, at the price that a client
cannot rebuild the remote graph; `--json` is part of the remote argv, so a `RemoteReports` call is a *different* node
(another `ref`) from the captured one; and the opt-in is the caller's statement that nothing the other side prints is
a secret. Not done: `VmProvisionConfig` has no field for it (its callers still get `captured`), no recipe opts in,
`PostgresPair.sshToTarget` and `SecretDelivery` are untouched on purpose. `Test/RemoteOutputSpec.hs` pins the
unchanged refs, runs the re-telling over lines encoded by `Tagged` itself, and holds a `/bin/sh` open in place of
`ssh` to show a report is said while the command runs. Run by hand, not by a test: a binary calling itself through a
stand-in `ssh` on `PATH` (a script that drops the host and runs the rest locally), in all three modes, text and
`--json`. **Never run: a real ssh hop**, sudo on the far side, or any of it under `run serve`.

**The self upload's directory (feature `9314ab24`).** rsync does not make the directory it copies into, and a fresh
login has no `~/tmp`, so every `Self.uploadSelf*`/`uploadAndCallSelf*` into `tmp` exited 3 on a machine never logged
into before (found by the tunnel's `Test.TunnelSshDeliverySpec`, PR #306, which worked around it in the tunnel only).
`uploadSelfWith` (so every upload-and-call, `VmProvision`'s upload and `DNSRegistration`'s) now injects
`Self.uploadDirectory` onto the copy: `Self.remoteDirectory` = `Ssh.callWith ... "mkdir" ["-p", DIR] ""`, as the login
(never sudo), no `check` (Immaterial: re-run each pass, and `mkdir -p` is idempotent; it creates and never removes).
None for `""` or `.`. Its `ref` is the plain ssh call's (`ssh-run` over the path, user, host, args), so every upload
into one directory of one login is one node, and the tunnel's `remoteTmp` is that node by construction. **What
renders differently:** one new `ssh:call` node (`calls mkdir on HOST with args -p tmp and stdin `, notes `mkdir -p
tmp`) below every self upload; the copy (`rsync:sendfile`) and the call keep their `ref`, `help` and `notes`
(`Test.DeferredSpec` "the copy and the call render as before"), so nothing running restarts; the tunnel's graphs
are node for node what they were. Load-bearing: the mkdir is the copy's *predecessor*, so whatever a caller injects
onto the copy is the mkdir's sibling, not before it: `VmProvision.handOff` re-declares the mkdir standing on its ssh
probe (same `ref`, so the fold unions its dependencies; else it could run before the VM answers;
`assertHandOffOrdering` pins it). **Not fixed:** a recipe's own sibling uploads into `tmp/` (MicroDNS's cert, key
and secret, Postgrest's, PostgresInit's and PostgresMigrations' secret files, DNSRegistration's token and pem,
KitchenSink's) are injected onto the *call*, siblings of the copy, and in a one-shot pass run first: on a fresh login
they still exit 3 until each is made to stand on `Self.remoteDirectory` (or `Rsync.sendFile` makes its parent). Run
(2026-12-13, podman 5.7): Layer 0, `Test.DeferredSpec` (the copy stands on the mkdir, its notes and help, one shared
node for two uploads and the plain ssh call's ref, none for `""`/`.`, the copy and call unchanged, the VM hand-off's
mkdir after the probe; `Test.WrapperOrderingSpec`'s Postgrest case unchanged). Layer 2, `Test.SelfUploadSpec`: a
throwaway sshd in a container of `localhost/salmon-self-upload-l2-ssh:1` (`test/self-upload-l2/Containerfile`,
built on an Ubuntu 26.04 base, e.g. the tunnel's edge image, plus sshd, sudo, rsync and a login `salmon` with
passwordless sudo and no `~/tmp`), host and client keys generated per run, the host key pinned, the control machine a
second container on a network of the test's own (no host port, no ssh from the workstation), running
`salmon-ops-self-upload-fixture` (`salmon-ops/fixtures/SelfUploadFixture.hs`: `config push ... | run up` calls
`uploadAndCallSelfAsSudoWith`, the remote run writes a marker under sudo). It made `~/tmp` (the login's), uploaded,
wrote the root-owned marker; a second run passed; `--remote-dir tmp/a/b` was made whole; no output held the client
key. With the mkdir taken out the same test failed with rsync's `change_dir "/home/salmon/tmp" failed` (exit 3).
`Test.TunnelSshDeliverySpec` re-run against the shared node passed. **Not run:** `VmProvision` against a real VM;
any of it under `run serve`; a non-default ssh port.

**An ssh call's standard input is not public** (`Ssh.callTapped`, so every `Ssh.call*` and every `Self` call;
feature 0d034411). It used to be in `help` verbatim and in the `ref`'s key, which for a self-call is the machine's
whole directive; the `ref` is a fast unkeyed `hashable` hash, so even there it was an offline guessing aid for a
low-entropy field. Now a non-empty input shows as `Ssh.stdinTag`: `hmac-sha256:` and 22 base64url characters (128
bits) of an HMAC-SHA256 under `Ssh.callKey`, in `help` (`... and stdin hmac-sha256:...`) and in the `ref` key in the
input's place (`callRef`), so two inputs are still two nodes and the same input one. **The key is persistent on
purpose**: `$SALMON_CALL_KEY_FILE`, else `$XDG_STATE_HOME/salmon/call.key` (`~/.local/state/salmon/call.key`), made
once (`Systemd.ensureWatchKeyAt`: 32 random bytes, `0600`, `link(2)`, never replaced), because a `ref` is matched
across processes (`query plan` then `run up --plan`) and a node a plan excludes must not run in the next process. It is
read through `unsafePerformIO` once per process, when the first call with an input is rendered: hidden IO at graph
build, allowed because the key carries no secret bytes and an `Op` is pure. If the file cannot be made or read (a
read-only home), the key is made for the process alone and every tag reads `hmac-sha256-ephemeral:`, which is the cue
that refs of such calls will not match across processes. **This changes rendering**: every call with a non-empty input
(every self-call, whose input is at least `[]`) gets a new `ref` and `help` once, and again whenever the key file is
lost; calls with an empty input (`mkdir -p` and the like) render exactly as before. The key is per user and machine, so
two operators (or two machines) render different refs for the same self-call. Not addressed: what the *remote* graph's
nodes say (`run tree` expands `CLI.RemoteOp`; each remote node's own `help` is its own builtin's affair).
`Test/RemoteOutputSpec.hs` "standard input is not public" pins: no input bytes and no plain SHA-256 (hex or base64) of
them in `help`/`notes`/shorthand, the tagged `ref`, distinct/equal inputs, a self-call directive kept out of `help`, the
tag against a Python `hmac` vector, and the key file made once `0600` in a temp dir. Run: that spec and
`Test/DeferredSpec.hs` in `cabal repl` with `SALMON_CALL_KEY_FILE` pointed at a scratch file (the full suite run would
make the real `~/.local/state/salmon/call.key`). **Not run**: any real ssh hop, the ephemeral fallback on a real
read-only home, a plan made and applied by two processes.

**Extra ssh options** (`Ssh.ClientOpts.optExtra :: [(String, String)]`, feature cd6bff6c, asked for by budgetz,
which needs `BatchMode`, `ConnectTimeout` and `ServerAliveInterval`/`ServerAliveCountMax` on every call and was
splicing them into `sshRun`'s argv). `clientArgs` renders each pair as `-o Key=Value`, in order, *after* the
identity and known-hosts flags, so every `clientArgs` user carries them: `sshRun`, `RemoteFile`, `SecretDelivery`,
the `SshAccess` probe and rsync's `--rsh`. Load-bearing: ssh keeps the **first** value of an option, so an extra
cannot override `optIdentity`/`optKnownHosts`, nor the probe's own `ConnectTimeout=5`/`BatchMode=yes` (which come
before `clientArgs`); the default `[]` adds nothing to any argv; and the options are in no `ref`, `help` or `notes`,
so setting them restarts nothing. Through `sshRun` a value is one argv element (spaces kept); rsync's `--rsh` joins
the flags with spaces, so a value with whitespace does not survive there (not quoted, not rejected). Adding the field
broke positional `ClientOpts a b` constructions: the in-tree ones now use `noClientOpts{...}`, and an out-of-tree
caller must do the same. Run: Layer 0 only (`Test/GcpSpec.hs` "Ssh.ClientOpts", `Test/RemoteOutputSpec.hs`: argv
order, the rsync `--rsh`, an unchanged `ref`/`help`/`notes`). **Not run**: any real ssh connection with these options.

`Podman.buildImage` builds with the Containerfile's own directory as context (the build runs *in* that directory, no
context argument) and no `--target`; `Podman.buildImageWith` takes a `BuildOptions` for the two cases that does not
cover: `buildContext` (the context is passed as the positional argument, `-f` gets the Containerfile's path as given,
and the working directory is left alone, so a relative path is relative to the salmon process for both) and
`buildTarget` (`--target`, one stage of a multi-stage file; several images from one file are several nodes). The `ref`
stays the tag alone, the options go in `notes` only when they are not the default, so a plain `buildImage` node is
described as before. `Test/PodmanCommandSpec.hs` holds the argv, `Test/PodmanSpec.hs` a real multi-stage build.

`Podman.imageHasId TAG ID` is a gate, not an effect: "the local image tagged TAG has this id", for a release that
must push only the image a dry run looked at (the dry run reads ids with `probeImageId`). Its `check` is
`podman image exists TAG` then `podman image inspect --format {{.Id}} TAG` (`imageStateFrom`); `interpretImageId`
reads the declared id as `Success`, another id or no image as `Failure` naming both, a podman that cannot answer as
`Unknown`. Its `up` probes again and throws `ImageIdMismatch` unless the id is the declared one, so the dependant (the
push) is `Blocked`; it never builds, pulls or retags, and `down` is nothing. `ImageId` is only made by `mkImageId`,
which drops `sha256:`, space and case and refuses anything not 64 hex digits (a short id could never match, so it is
refused where it is declared rather than failing every pass). The `ref` is the tag alone (`podman-image-id`): two ids
asserted for one tag collide, the id is in `notes`. Beside a build of the same tag it must depend on that build. A
gate before a `push` by tag still leaves a window between the check and the push; `pushImageId` (below) closes it.
Run: Layer 0 (`Test/PodmanCommandSpec.hs` "imageHasId", with QuickCheck
properties) and Layer 2 (`Test/PodmanSpec.hs`: build, read the id, the gate passes and its dependant runs; rebuild
the tag from other content, the gate fails and the dependant does not run). Not run: anything under `serve`.

`Podman.pushImageId OPTS ID DEST` pushes by id: `podman push [--authfile F] [--tls-verify=false] --digestfile TMP ID
DEST`. The source is the content-addressed id, so the local tag is never read and cannot move between a check and the
push (an id no longer in the store fails the push). After a push that exited 0, the manifest digest podman wrote to a
fresh temporary file (`withDigestFile`, removed whatever happens; the path is chosen at `up`, hence
`Binary.withBinaryArgAtUp`, a `withBinary` whose argument is given at `up`) is read back (`verifyPushedDigest`),
reported as `PushedImageDigest`, and compared with `pushExpectedDigest` when set: another digest throws
`PushedDigestMismatch DEST EXPECTED PUSHED`. That comparison is *after* the bytes went, so the destination tag then
names the unexpected manifest; nothing is retagged or deleted at the registry. An unreadable digest file fails the node
too. `ManifestDigest` is only made by `mkManifestDigest`, which requires `sha256:` (a bare 64-hex string is refused: it
is an image id's shape, and an id is the config's digest, never the manifest's). The `ref` is `push`'s
(`podman-push`, destination and auth file): both write the same remote tag. The id, the expected digest and an
unverified registry go in `notes`; `help` names the id's first 12 digits and the destination. No `check` (asking the
registry for the tag's digest is not done; `Immaterial`, like `push`), `down` is nothing, and there is no
log-in-again variant like `pushLoggingIn` yet. `push` and every existing declaration render as before.
`Gcp.ArtifactRegistry.dockerImageReference REPO IMAGE TAG` spells `LOCATION-docker.pkg.dev/PROJECT/REPO/IMAGE:TAG` for
a docker-format repository (another format, or an empty image or tag, is a `Left`), the destination to give
`pushImageId`. Run: Layer 0 (`Test/PodmanCommandSpec.hs` "pushImageId", argv, refs, notes and the digest verdict with
QuickCheck properties; `Test/GcpSpec.hs` for the reference) and Layer 2 (`Test/PodmanSpec.hs`, podman 4.9.3 rootless,
a `registry:2` container on a loopback port over plain HTTP: push the id, pull it back and read the same id; rebuild
the tag, push the old id expecting the first digest, the registry still serves the old image and the second push wrote
the same digest; a wrong expected digest throws `PushedDigestMismatch`; after `rmi` of the id the push fails). **Not
run: a push to Artifact Registry**, TLS or an `--authfile` against a real registry, anything under `serve`.

`Podman.runContainer` has a `check` (before, it had none, so it was `Immaterial` and a second `run up` failed at
`podman run` on the name). The name is the effect site, as for its `down` (`podman rm -f NAME`). The check runs
`podman container exists NAME`, then `podman container inspect --format {{.State.Status}} NAME`
(`probeContainer`/`containerStateFrom`); `interpretContainerState` reads `running` as in place, no container or a
leftover that is not running (`configured`, `created`, `initialized`, `exited`, `stopped`) as `Failure`, and
anything else (`paused`, `stopping`, `removing`, an unknown word, a podman that cannot answer) as `Unknown`. `up`
probes again and removes such a leftover with `podman rm NAME` (no `-f`: one that started meanwhile is refused, not
killed), then runs as before; a running or paused container under the name still makes the run fail. Decided
conservatively, without the owner: only the name is compared (a running container from another image or with other
options reads as in place, which is what the customer who reported it asked for), and a stopped leftover is
removed and run again rather than `podman start`ed (its old options would otherwise stay). `ref`, `help` and `notes`
are unchanged. What changed for callers: `run up` skips a running container, and under `serve` the node is now
watched, so a container that stops is run again on the next tending. Run: Layer 0 (`Test/PodmanCommandSpec.hs`
"runContainer's check", with QuickCheck properties) and Layer 2 (`Test/PodmanSpec.hs`: `run up` twice, the second
does not run `podman run`; `podman stop`, `run up` removes and re-runs it). Not run: anything under `serve`.

`Podman.login` has no `check`: it logs in once per pass and, being `Immaterial`, once per `serve` session, so an
hour-long registry token is not renewed by it. Two nodes cover the two ways that bites. `Podman.loginExpiring` takes a
`Credential` (secret and lifetime), writes the expiry to `AUTHFILE.expires` after a login that worked, and its `check`
(`interpretLoginStamp`) fails once less than `loginRefreshMargin` (120s) is left, so `run up` logs in only when needed
and `serve` tends the credential; a lifetime not above the margin is refused (`CredentialTooShort`). The check and stamp
sit on the login node alone (`expiring`, applied inside `loginNode`): put on the whole `Op` they reached the auth file's
directory, a predecessor, which renewed the stamp without logging in. `Podman.pushLoggingIn` is `push` that logs in
again in its own `up`, because no check on a login node helps *within* a pass: the pass is past that node when a build
has taken an hour. It keeps `push`'s `Ref` and still wants a login node declared for the teardown. `CloudRunDeploy`
uses it (its token's lifetime is not known, so its login stays the plain one). `Test/PodmanCommandSpec.hs` "login
renewal" is Layer 0 with a stand-in for the authentication; neither node has run `podman login` against a registry.

`Nodes/Podman/Quadlet.hs` (`quadletContainer`) is a container as a systemd service: a `NAME.container` file in
`/etc/containers/systemd` that podman's generator turns into `NAME.service` at every `daemon-reload`. It is
`systemdService` for that file and reuses its mechanism: written through `filecontents`, checked with the same
`systemctl show` (`Systemd.checkUnit`), and systemd answers `NeedDaemonReload=yes` for a generated unit whose *source*
file changed, so a new image reference or a changed env file (hashed in, as `systemdServiceWatching` does) is a reload and
restart. Load-bearing: **the check also asks the running container** (`checkContainer`): `daemon-reload` is
machine-wide, so once anything else has run one (a sibling quadlet's `up`, a pass interrupted between writing the files
and restarting) systemd reads `NeedDaemonReload=no` for a unit still running the container it was started with. The
written file (`renderQuadlet`) therefore carries `Label=salmon.quadlet=<quadletFingerprint>` (a hash of the declaration
plus the watched files' fingerprint), and after the unit reads `Success` the check compares the label `podman container
inspect` prints with the declared fingerprint (`interpretStarted`; a podman that cannot answer is `Unknown`). A quadlet
written before the label existed is restarted once; a generated unit's `UnitFileState` is `generated` and it cannot be `enable`d (`[Install]` is the
generator's, so `up` is reload + restart); the file node's `down` reloads after removing, or the unit outlives its file;
left alone the pull happens *inside the service's start*, which on a restart is after the old container was stopped,
so `quadletContainer` pulls first: `imageNode` (`podman-quadlet-image`, keyed on the reference, the auth file and the
container's quadlet path, so one per container, help `pulls IMG for NAME.service ...`) is a dependency of the *file*, with
the caller's `Track'` injected ahead of it. It was keyed on the reference and auth file alone, one node shared by the
containers of an image, until two of them with one's track holding the other made a cycle (the shared pull stood on
both tracks, so on the other's unit and under it) and five nodes `Blocked`, with no error (feature 5647ac94). Per
container, the second pull stands on the first container's unit and is a skip. Moving an existing declaration onto
this is a changed `ref` for the image node only (the `.container` text, the file and unit nodes are unchanged): under
`serve` the old shared ref should retire (its `down` is nothing) and the new ones come up satisfied by `podman image
exists`, with no unit restart. That is reasoned, not run: only Layer 0 (`QuadletSpec` "each have their own pull",
"a container tracking another of its image…") has been run on it. The `Track'` is also a dependency of
the file itself (for `quadletJob` too), not only its sibling under the unit node: a failed precondition (a migration)
then leaves the file `Blocked` and the old image declared, where it used to leave the new image written under the old
container. An `inject` on the returned `Op` is still a sibling of the file, so preconditions go in the track (Layer 0
graph shape only; the failing-precondition pass has not been run against a real unit). Its `check`
is `podman image exists` (present is a skip and never reaches a registry; an exit other than 0/1 is `Unknown`), its
`up` is `podman pull [--authfile]` throwing `ImageUnavailable`, its `down` nothing. An unpullable reference therefore
fails there with the file and node `Blocked`: the old file, unit and container stay as they were. The rendered file is
unchanged by this. Not covered: `quadletJob` (its first run still pulls), a tag moved at the registry, an image removed
after the pass (`containerStartTimeout` still bounds that start's pull); credentials go through
`PodmanArgs=--authfile=`, since podman 4.9's generator refuses the `AuthFile=` key; the `ref` is `"systemd-unit"
NAME.service`, the same site as an authored unit; a moving tag (`:latest`) is not a change it can see; the quadlet
directory is its own node (`podman-quadlet-dir`), created if missing and never removed, since `Filesystem.dir`'s `down`
refuses a non-empty directory and that one holds every quadlet on the machine (and the file node's extras are applied to
the file node only — an `fmap` over the `Op` reaches its dependencies too, which made two quadlets' shared directory a
`Conflicting` pair).
**The watched files' digest is keyed.** The quadlet file is world-readable, so is the unit generated from it, and
`systemctl show` prints its `ExecStart` (label included) to any local user, while the env file is usually `0600`: a
plain hash of it in any of those is an offline guessing aid for a low-entropy secret, which is why `SecretDelivery`
puts no digest anywhere. So the trailing comment is `# salmon-watches: hmac-sha256:...` (`keyedWatchLine`) under a
per-directory key, `<containerUnitDir>/.salmon-watch.key` (`watchKeyNode`, `podman-quadlet-key`: 32 random bytes,
`0600`, made once with `link(2)`, never replaced and never removed by `down`, since a new key is a new fingerprint for
every quadlet there), and `quadletFingerprint` (which hashes that line in) says nothing without the key. Only a quadlet
that watches something stands on the key; one that watches nothing is the file and nodes it was. Rendering without a
readable key throws `WatchKeyUnusable`, with no fallback to a plain hash (outside a graph: `ensureWatchKey` first).
**The upgrade restarts no service**: `checkContainer` also accepts a running container whose label is
`unkeyedFingerprint` (the pre-key fingerprint of the *current* declaration and files, pinned in `QuadletSpec`), and
`up`, after its reload, skips the restart for exactly that case (`interpretAdoptable`), so the pass after an upgrade
rewrites each watching quadlet and reloads once. The old label stays on such a container (its owner's `podman inspect`
only) until its next restart; `interpretRunning`'s failure text no longer quotes the running label. Costs: a container
*job* that watches a file has its quadlet rewritten too, so `completedQuadletJob` runs it once more;
`Systemd.systemdServiceWatching` still writes a plain hash into its (world-readable) unit file by default (the keyed
form is the opt-in `systemdServiceWatchingKeyed`, see Systemd below; the key primitives now live in `Systemd`); the
threat is a local user or a copy of those files, not root or the owner. `QuadletUserSpec` runs the upgrade in user
scope (an old-style file, started, then the node: same `InvocationID` and container, then a rotated env file restarts
it); system scope has not been run.
`Gcp.ArtifactRegistry.instanceLogin` is the other half for a GCE instance: `Podman.login` as `oauth2accesstoken` with
the metadata server's token for the instance's own service account, plus a `check` on the token's recorded expiry
(`AUTHFILE.expires`), so the credential is renewed by `run up` only when needed and tended under `serve`. The check
and the stamp are put on the login node alone (it is `Podman.loginExpiring`, above): an `fmap` over the `Op` also
reached the auth file's enclosing directory, a predecessor, which then renewed the stamp without logging in, so an
expired login was skipped (`instanceLoginWith` takes the token's source, for the test that holds this).
**Readiness is opt-in and lives in `up` alone.** The generated service is `Type=notify` over `--sdnotify=conmon`, so
`systemctl restart` returns 0 once the container *exists*: one whose entrypoint dies at boot was reported done while
systemd restarted it into `failed`. `containerReady = Just Readiness{..}` (`stillUp HOLD`, `readyWhen PROBE TIMEOUT`;
`ProbeTcp host port` or `ProbeCommand cmd args`, both asked from the host as whoever runs salmon) makes `up` go on to
`awaitReady`: the unit is sampled (`systemctl show`: `ActiveState`, `NRestarts`) every half second, the probe must
answer within its timeout, then the unit must stay `active` with the restart count of the first look for `readyHold`
seconds; anything else throws `NotReady` at the look that saw it. Nothing is rendered, so the file, the label and the
fingerprint are the same with and without it and declaring it restarts nothing (it adds one `ready:` line to the
node's `notes`; `Nothing`, the default, is the node as it was, pinned in `QuadletSpec`). Not done: the `check` is
unchanged, so a later pass sampling a crash-looping unit while `active` still skips it; nothing is rolled back (the old
container is gone by then); `Notify=healthy`/`HealthCmd` (podman 5) is not rendered; refused on a job. `awaitReady`
runs in tests against a scripted unit and clock only: the real `systemctl` sampling, both probes and the node's `up`
with readiness have not been run against a container. `Probe`, `describeProbe` and `runProbe` now live in
`Nodes/Readiness.hs` (re-exported here unchanged; the described text is pinned in `ReadinessSpec`).

`Nodes/Readiness.hs` (`waitUntil`) is the stand-alone wait for a service started by someone else (`podman run -d`, a
detached process, a unit): a node whose `check` asks a probe once and whose `up` asks every `waitEvery` ms (250 by
default) until yes or `waitDeadline` seconds, then throws `NotReadyInTime`, so its dependants are `Blocked`. The
question is a `Probe` (`untilProbe`; `pgIsReady HOST PORT` is the host's `pg_isready --quiet`, `podmanExec NAME CMD
ARGS` asks inside a container) or any `IO Bool` (`untilIO`, e.g. an HTTP health check the caller writes). A "no" from
`check` is `Unknown`, not `Failure`: the node cannot make the service answer, so under `serve` it restarts nothing (the
node running the service is the one whose check should notice it gone); under `run up` it means "wait". `down` does
nothing. The `Ref` is `wait-until` + the author's key alone; the probe's text is in `help`/`notes`, so it must carry no
secret on its argv. Each attempt is cut at 5s or the time left (at least 100ms), and a throw is "no"; command probes
run with a closed stdin pipe. It is new, so no existing declaration renders differently. Run: Layer 0 only
(`ReadinessSpec`: in-process `IO Bool` probes through `upTree` — turns true after 2s is `Done`, never true with a 1s
deadline is `Failed` + dependant `Blocked`, already true is `Skip` — the poll loop on a fake clock, and `true`/`false`
as command probes). Not run: `pg_isready`, `podman exec` or a TCP probe against a real service.
`containerBinds` (`Bind`, `bind HOST GUEST` to start from) is a bind mount that says what `containerVolumes` cannot:
`:U`/`:z`/`:Z` after the access mode (`renderBind`, one more `Volume=` line after the plain ones), and a host
directory created ahead of the quadlet file by `hostDirNode` (`podman-quadlet-bind-dir`, keyed on the path), with an
optional owner (`chown`'s argument) and octal mode. Load-bearing: **owner and mode are applied at creation only** and
the `check` is "a directory is there" — an image's entrypoint takes its data directory for its own user (postgres
does), and a pass putting the declared owner back would pull it from under a running server; a failed chown/chmod
removes the directory just made, so the next pass does not read it as satisfied; **`down` is nothing**, since the
directory holds the container's data and `Filesystem.dir`'s `down` would block the file's teardown on a non-empty
one; owner and mode are in the directory node's `notes`, never in the quadlet, so stating them restarts nothing; an
empty `containerBinds` (the default) renders nothing and adds no node, pinned in `QuadletSpec`. `bindProblems` refuses
a relative path, a colon, an owner beside `:U`, a non-octal mode. Not done: a named volume. A chown to another user,
which needs root, has not been run.
`containerKeepId` (`Maybe KeepId`; `keepId`, `keepIdAs UID GID`) renders `UserNS=keep-id[:uid=N,gid=N]` (a key 4.9's
generator accepts, and passes through unchecked): the user running a rootless container is mapped to one uid inside it
and **the container's process runs as that uid**, so what it writes into a bind is the operator's on the host, where
`:U` alone makes it a subordinate uid's. Load-bearing: `Nothing` renders nothing (text, label, `ref`/`help`/`notes`
of existing declarations unchanged, pinned in `QuadletSpec`), and setting it is a changed quadlet, so one restart of
that container; it is **refused in `Systemd.System` scope** (`keepIdProblems`, with ids outside 0..65535), since
rootful podman refuses it at the start, after the old container was stopped; the process no longer starts as the
container's root, so an entrypoint that needs root does not get it; and data already written under the default mapping
belongs to a subordinate uid the new mapping reads as a stranger's, for which `bindChown` (`:U`) beside it is the
migration (podman chowns to the container's user, now the operator), so the two are not refused together. Run: Layer
0, the generator's dry-run, and one `QuadletUserSpec` case from a repl (a rootless `nginx:alpine` as uid 101 writing
into a created bind, the file owned by the host user). The `:U` migration was done by hand with `podman run`, not by a
test; no real image with a root-needing entrypoint (postgres) has been run under it; the first start under a new
mapping took about ten seconds here (podman re-maps the image's layers), inside `TimeoutStartSec`.
`containerNetworkOf` (`Maybe Podman.ContainerName`, for a sidecar: the tunnel kit, `SreBox.TunnelSidecar`) renders
`Network=container:NAME` and, in `[Unit]` after the caller's own `After=` line, `Requires=`, `After=` and `PartOf=`
`NAME.service`. Load-bearing: **`PartOf=`**, since the namespace is the other container's and is replaced with it: a
sidecar left running after the service restarted sits in a namespace nothing else is in. With it, salmon's restart of
the service (`up`) is a restart of the sidecar too, and the sidecar's next `check` reads its own label, unchanged,
as satisfied. Podman 5's `Network=NAME.container` would add the dependency itself; 4.9's generator does not know it,
so the dependency is spelled out. `Nothing` renders nothing (text, label, `ref`/`help`/`notes` unchanged, pinned by
the existing hashes in `QuadletSpec`); setting it is a changed quadlet. Refused (`networkOfProblems`) beside
`containerNetwork` or `containerPorts` (podman refuses both at the start, after the old container was stopped), for
its own name, an empty name or one with `/`/space/tab. Not checked: that the other container is in the same scope
and directory (the recipe makes it so), and that it is declared at all (the caller's track should hold its node).
Whether systemd's *own* automatic restart of the service (`Restart=on-failure`) carries the sidecar along has not
been checked (only `systemctl restart` was). Run: Layer 0 (`QuadletSpec` "network namespace of another container"),
podman 5.7's generator in dry-run (`--network container:app` and the three dependencies kept), and the Layer 2 case `QuadletUserSpec` "a sidecar in the service's namespace…" (user scope, see the
`SreBox.TunnelSidecar` entry). Seen there: two quadlets of one image reference, one's track holding the other, were a
cycle through the then shared `imageNode`; it is per container now (see the pull above).
**Hardening keys (feature `34dfc83e`).** `containerDropCapabilities`/`containerAddCapabilities` (`[Text]`, podman's
names, `ALL` for every one) render one `DropCapability=`/`AddCapability=` line each, space-separated;
`containerReadOnly` renders `ReadOnly=true` and `containerNoNewPrivileges` `NoNewPrivileges=true`, all in
`[Container]` after the `Network=` lines. Empty/`False` renders nothing (text, label, `ref`/`help`/`notes` unchanged,
pinned by the existing goldens and hashes); setting any is a changed quadlet, so one restart. `hardened` sets
`DropCapability=ALL`, `ReadOnly=true` and `NoNewPrivileges=true` and keeps what is added. Refused: a capability that is
empty or holds anything but letters, digits and `_` (a space would be read as two names). Not checked: that a name is
a capability podman knows (podman refuses it at the start, after the old container was stopped). Run: Layer 0
(`QuadletSpec` "hardening"), podman 5.7's user generator in dry-run (`--cap-drop all --cap-add net_bind_service
--read-only --security-opt=no-new-privileges`), and at Layer 2 through `SreBox.TunnelSidecar` (the kit under user
systemd, `Test.TunnelLayer2Spec`, see there). System scope not run.
`Test/QuadletSpec.hs` is Layer 0 plus podman's generator in dry-run. `Test/QuadletUserSpec.hs` is Layer 2: the node
itself through `upTree`/`downTree` in **user scope** (`~/.config/containers/systemd`, `systemctl --user`, rootless
podman, `nginx:alpine` if already pulled, a local tag of it for the image change), asserting up/skip/restart-on-change/
down, and that of two changed quadlets sharing one `daemon-reload` the one never restarted is not skipped (also in the form a deployment met it: env files rotated, the image unchanged, one quadlet's file rewritten beside a failed injected predecessor and reloaded by its sibling's `up` — the label carries the watched files' fingerprint, so the next pass restarts it), and that a healthy container re-declared onto an unpullable image (a refused
local port) fails at the pull with its service, container and file untouched; skipped loudly without `podman-user-generator`, a user manager or the image. System scope has not been run by a
test, nor has a successful pull from a registry or one through an auth file (the tests' images are already local), the metadata path has not been run on an instance. **The GCP toy's tier 3 declares both** (`GcpToy.pageServer`, on the VM
side of the hand-off: `Debian.deb podman` under `instanceLogin` under the quadlet's `Track'`, `salmon-toy-page.container` in
system scope publishing `--lb-port` onto the image's port 80; the image, `…/<prefix>-repo/page:<tag>`, is an
`nginx:alpine` with the page copied in, built and pushed by the control side as a prerequisite of the *instance*
(`pagePushed`, sharing tier 1's login node), and the instance is created as `<prefix>-sa` with `cloud-platform`, the
account and its `roles/artifactregistry.reader` grant being prerequisites too). Load-bearing there: the instance's account
and scopes are tier 3's only (a tier-2 instance and the peer are declared as before, pinned in `Test/GcpToySpec.hs`), both
are fixed at creation like the `-lb` tag, and the unit is not named `salmon-toy-web`, which the toy's earlier authored unit
was and which would shadow a generated one. It replaced `webServer` (a `python3 -m http.server` unit), so a VM provisioned
by the older toy is not converted. Run for this: `Test/GcpToySpec.hs` (Layer 0, both graphs), podman 4.9.3's system
generator in dry-run on the rendered file, and the page image built and served by hand with rootless podman. **Not run: any
of it against GCP** — system scope, the metadata login, the authenticated pull and the instance flags are still from
documentation until the developer's tier-3 run.

**`systemdService`'s unit file stands on `Systemd.unitDirectory`, not `Filesystem.dir`** (`Systemd.unitFileNode`).
It was `Filesystem.filecontents` with its default predecessor, `Filesystem.dir` of the unit directory, whose `down`
refuses a non-empty directory: so `run down` of one service among several removed the unit file and then reported
`/etc/systemd/system` (or the user unit directory) `Failed`, blocking whatever stood under it. `unitDirectory` (moved
here from `Systemd.Job`, which re-exports it) is created if missing and never removed, one node per directory keyed
`"systemd-unit-dir"`, so authored services and jobs in one directory now share it without a `Conflicting` pair. The
unit file node's `ref`/`help`/`notes` and the rendered file are unchanged (property-tested); what changes for an
existing declaration is the predecessor, so under `serve` the old `"directory"` node of that path is retracted once
and its `down` refuses, the same red line one last time (nothing restarts). Run for this: `Test/SystemdSpec.hs`
"the unit directory" (a real `upTree`/`downTree` of the unit file in a temp directory holding another unit, the old
shape reported `Failed` in the same setup, graph shape, QuickCheck properties). Not run: the service node's own
`down` (`systemctl stop`) in that teardown. The other builtins with the same shape now use
`Filesystem.filecontentsInSharedDir` (see "Shared system directories" under `Filesystem`); `CronTask` and
`AptRepository` write their files without a directory node and are not affected.

`Nodes/Systemd/Job.hs` is jobs under systemd, which `systemdService` cannot declare: its check wants `ActiveState=active`
and its `up` restarts, so an idle oneshot unit reads as broken and is run at every pass. Three nodes, separate on
purpose. `jobService` *installs* a `Type=oneshot` unit (no `[Install]`) and starts nothing: the check is
`Systemd.checkLoaded` (`interpretLoaded`: `LoadState=loaded` and `NeedDaemonReload=no`), `up` is a reload after which a
unit systemd still does not hold is thrown, `down` stops a run under way unless systemd never heard of the unit
(`systemctl stop` exits 5 for one). `timerUnit` is a `.timer` that is enabled and waiting, checked with the service
check since a timer is long-lived; `up` is reload/enable/restart, `down` is `disable --now` (new `SystemCtlCall`s
`Disable` and `StartUnit`); `scheduledJob` is the timer standing on the job. `runJob` is `systemctl start`, which for a
oneshot unit waits and fails when the command does; it has no check, so it runs at every pass. Load-bearing: command
words go through `Systemd.literalArg` (`$` as `$$`, `%` as `%%`, since systemd substitutes both inside quotes;
`quoteArg`, now top-level, is unchanged for authored services); the unit directory is `unitDirectory`, created and never
removed (`Filesystem.dir`'s `down` refuses a non-empty one); a changed schedule needs no restart, since systemd re-arms
a waiting timer at `daemon-reload` (seen on 255); a calendar expression is not judged by `timerProblems`, a timer
systemd cannot read fails to start; `jobService` does not read how the last run went. The container equivalent is
`Quadlet.quadletJob` over `Quadlet.containerJob` (`containerExec` renders `Exec=`, `containerLifetime = RunToCompletion`
renders `Type=oneshot`, for which podman 4.9's generator runs the container in the foreground): same install-only
shape, and a `timerUnit` or `runJob` names its `serviceTarget`. `Test/SystemdJobSpec.hs` is Layer 0 plus
`systemd-analyze verify` on the rendered units and the quadlet generator's dry-run on the container job (its
`ExecStart` is compared as words after systemd's unquoting, `execWords` in the spec: podman 5.7.0 writes a space inside a
quoted word as `\x20` where earlier versions wrote the space, and the two give systemd the same argv, seen by running
both lines under user systemd 259; nothing salmon renders changed); its
`userTests` run the nodes against this user's systemd in user scope (install without running, skip, re-arm, re-install,
run, failing run, down twice). Not run: system scope, a timer actually firing, a container job actually running, and
`serve` tending any of it.

**A timer's `down` once its file is gone** (feature `702f1ed9`, 2026-12-13, found by #298). `timerUnit`'s `down` was
`disable --now` only when `timerPath` existed, and nothing otherwise: a timer file removed by something else (or a
`down` interrupted between the file node and the timer node) left `WANTEDBY.wants/NAME.timer` dangling, and a timer
systemd still held loaded kept waiting. It is now `timerDownSteps`, the same steps as `Systemd.disableSteps` for an
authored service (and the same `Systemd.DisableStep` type): file there, `disable --now` (unchanged); file gone,
`stop` only when `Systemd.isActive` says it runs, then the link at `timerWantsLinkPath` removed only when it is a
symbolic link to exactly `timerPath` (absolute, as `enable` writes it; relative or elsewhere is left). The `stop` is
`Binary.untrackedExec` through the node's reporter, not one more `withSystemctl` (which would add an occurrence of
the binary's node to the declared graph). Only `down` changed: `ref`, `help`, `notes` and the rendered timer are the
same (pinned in `Test/SystemdJobSpec.hs`), so nothing restarts and no representative changes; no note was added,
unlike #298's authored services, since the documented `down` was already `disable --now`. `Systemd.hs` is untouched
(it reuses #298's exported `isActive`, `DisableStep`, `disableStepArgv`). **Run:** Layer 0 (`SystemdJobSpec`, "timer
down: no enable link left dangling": the steps in both scopes for each link target, the node's representative as
literals, and the node's own `down` on a temporary directory with a user-scope nonexistent timer, removing its dangling
link and not another, twice); Layer 2 (`userTests`, "a timer whose file went away"): a uniquely named user timer, `up`,
its file removed by hand with no reload (systemd keeps it `active`), `down` stops it and removes the link, a second
`down` is clean, and a hand-made dangling link (an older `down`'s leftover) is removed by the next; run with the other five `userTests` from a repl (it sits in the serialized tier: a filter on it pulls in every heavy test before it). The test cleanup
now also removes a dangling wants link (`doesFileExist` is false for one). **Not run:** system scope (argv only),
a timer triggering a quadlet job.

`Job.completedRun` is `runJob` with a check, the node that reads how the last run went (`completedJob` /
`completedScheduledJob` are it standing on the job; same `Ref` as `runJob`, `"systemd-job-run"` and the unit).
`checkLastRun` asks `systemctl show --timestamp=us+utc` (systemd 247+) for `LoadState`/`ActiveState`/`Result`/
`ExecMainStatus`/`ExecMainStartTimestamp` and the mtimes of `completionWritten` (for a `Job`: its unit file and
`EnvironmentFile`; a script or config is the caller's to add; a missing file is not counted), and `interpretLastRun`
(pure) answers `Completed` when the last run succeeded and *started* after every such write, a `Failure` when it failed
(naming `Result` and the exit status), never ran, or predates a write, `Unknown` while a run is under way. `up` is
`systemctl start`, so a job whose last run failed fails every pass until a run succeeds. Load-bearing, all seen on
systemd 255: **systemd forgets a successful run** unless something keeps the unit loaded (a waiting timer triggering it
does; with nothing referring to it the unit is collected as the run ends and reads like one never run), it forgets a
failed one at `reset-failed`, and everything at a reboot. `jobStamp` (off by default, so existing units render as
before) is for those cases: `ExecStartPre=touch STAMP.running` and `ExecStartPost=mv -f STAMP.running STAMP`, so
`STAMP`'s mtime is when the last successful run started and a `STAMP.running` newer than it is a run that did not
succeed; the check takes the later of systemd's record and the stamp, and `down` removes both files. The stamp's
directory is the caller's (existing, writable by the job's user). Without a timer and without a stamp the node runs at
every pass, as `runJob` does. `Test/SystemdJobSpec.hs`: Layer 0 on `show` lines captured from 255, and two `userTests`
cases (stamped job: run, skip, re-run after a watched file is written, failing every pass also after `reset-failed`,
cleared by a success, down; timer and no stamp: run then skip). Those user-scope cases sit in the serialized tier and
were run on their own from a repl. Not run: system scope (root, `User=`), an actual reboot, a `Persistent=true` timer
firing, and `serve` tending it.

`Job.launchedRun` (`launchedJob` is it standing on `jobService`) is `completedRun` for a job too long to wait for: the
same declaration and the same `Ref` (`"systemd-job-run"` and the unit, so declaring both for one unit is a conflict),
whose `up` is `systemctl start --no-block` (new `SystemCtlCall` `StartUnitNoBlock`) and returns. `runJob`,
`completedRun` and every rendered unit are what they were (their `help`/`notes`/`ref` and `lastRunProperties` are
written out in `Test/SystemdJobSpec.hs`); `checkLastRun` only moved its reading into `readRun`. Three pure steps:
`classifyRun` (a `RunState`: `interpretLastRun` keeping its branches apart, plus *when* a failure happened, from
`InactiveEnterTimestamp`, or from `STAMP.running`'s time where systemd forgot), `launchDecision` (what `up` does) and
`runOutcome` (how it reads after). The check is `runVerdict . classifyRun`, which a property holds equal to
`interpretLastRun` for every input, so it is `Unknown` while the job runs. Load-bearing: **a start is queued only for a
job at rest whose last run does not count** (never run, older than a file in `completionWritten`, or failed *before*
such a file was written). A running job is left alone, a completed one is not run again, and **a failed run is
reported (`RunFailed`) and not retried** until something it stands on is written after the failure (or the operator
runs `reset-failed` and removes `STAMP.running`): unlike `completedRun`, whose `up` re-runs a failed job at every pass,
since here a pass that asks must not be a job run twice. A failure whose time is not known is reported, never retried.
**A stamp is required** (`launchProblems`, thrown as `CannotLaunch` at `up`): with nothing referring to the unit
systemd forgets a successful run as it ends and the next pass would start it again. **"In progress" is a thrown
`RunInProgress`**, because a driver knows an `up` as done or failed and nothing between: dependants are not run
against an unfinished job, the pass exits non-zero, and the report's text says "in progress, neither failed nor
done". A third outcome in the drivers and the report vocabulary would be the honest version of this and is not built
(it touches `UpDown`/`Concurrent`/`Serve`, the JSON reports and `/openapi.json`). `Polling` (`noWait` by default; a
wait shows in `notes`, none renders nothing) is a bounded wait inside `up`: it asks again every `pollingEvery` seconds
for at most `pollingWait`. There is no reconnection in it: each pass is its own call, so a dropped link costs a pass
and not the run, and "one command that returns when the job is over" is the caller repeating the pass. The read right
after the start can come before systemd shows the queued run, so there a state that would be started from reads as
pending, not as a reason to start another (`runOutcome`). `down` removes the stamps and stops nothing (`jobService`'s
`down` stops a run). Run: Layer 0 (HUnit on `show` lines captured from systemd 255 around a real `start --no-block`,
and QuickCheck properties over generated `show` output and evidence), and one `userTests` case against this user's
systemd 255 from a repl (started and returned while the unit is `activating`; a second pass starts nothing; found
completed and skipped; a bounded wait seeing a run through; a failing job found failed by a later pass and not run
again, also after `reset-failed`; run again after a watched file is written; repaired; down). Not run: system scope,
over ssh or with a link actually dropping, a reboot mid-run, a job longer than a few seconds, a container job
(`launchedRun (Quadlet.containerCompletion c)` injected with `quadletJob` is the composition, untried), `run serve`
tending it (its `up` throws while the job runs, so what the supervisor's retries look like there is unseen), and
the concurrent driver.

The container job has the same two halves. `Quadlet.containerStamp` (off by default; refused by `containerProblems` on
a `LongRunning` container, where `ExecStartPost` would mean "ready", not "finished") renders the same two lines in the
quadlet's `[Service]`, which podman's generator keeps around its own `ExecStart=`; they run on the *host*, as whoever
the unit runs as. `containerCompletion` is the `Completion` (the quadlet file, `watchedFiles`, the stamp) and
`completedQuadletJob` is `completedRun` standing on `quadletJob`. A container job with a timer is the caller's
composition (`completedRun (containerCompletion c)` injected with the `timerUnit`); with neither timer nor stamp it
runs at every pass. With the stamp unset the rendered file, the `ref`, `help` and `notes` are what they were, which
`QuadletSpec`/`SystemdJobSpec` pin against hashes worked out outside the code: a long-running quadlet must not restart
because of this. Load-bearing, found by the first real run: **`quadletJob`'s check is `checkJobInstalled`, not
`checkLoaded` alone.** systemd unloads a job nothing refers to as its run ends, and asking about it loads it again from
the generator's *last output* with `NeedDaemonReload=no`, so a rewritten quadlet read as installed and the old command
ran (and succeeded). The check now also wants the unit's `ExecStart` to carry `salmon.quadlet=<quadletFingerprint>`
(`interpretGenerated`), the label `renderQuadlet` already wrote; a job file from before the label is reloaded once,
which starts nothing. Run: Layer 0, the generator's dry-run, and one `QuadletUserSpec` case in user scope from a repl
(stamped container job: run, skip, re-install and re-run on a changed command, failing also after `reset-failed`,
cleared by a success, down). Not run: system scope, a container job behind a timer, a watched file changing, a
reboot, `serve`.

`Nodes/Deferred.hs` (`deferred`) is a sub-graph built at `up` from a value another node of the same pass produced: the
node holds a read (`IO (Maybe a)`) and a recipe (`a -> Op`), and its `up` reads, builds and runs a nested `upTree`
(`down` the same with `downTree`), throwing if the nested walk fails. It is the `PostgresTemplate` opaque-walk shape
with the graph a function of the read, and exists because an `Op` is built before any `up` runs. Load-bearing: the
read never runs at declaration; a read finding nothing fails `up` (`Unresolved`) and makes `down` a reported no-op;
the node has no dependencies, so the caller injects the producer; **only what needs the value goes inside**, since
`down` tears the whole sub-graph down and a node also declared outside (a project, an API, the producer) would go
with it; the inside is invisible to `run tree`/`dag`/`query`, rewrites and `serve`'s per-node state, and with no
`check` the node is `Immaterial`, so under `serve` it parks and its inner nodes are not tended.
`VmProvision.provisionedVmReadingHost` (and `provisionedVmReading`, its generalisation to a read returning more than the host, used by `salmon-tunnel`'s GCP edge, F7) is the one user: `provisionedVm` with the ssh host read
(`Compute.readAddress`) once the instance is up, the instance/CA/signed key ordinary nodes and the ssh probe,
`vmp_beforeCall` nodes and remote call deferred, so a VM behind a reserved external address is created and provisioned
in one pass. The GCP toy's tier 2 uses it when `--vm-ip` is absent. `Test/DeferredSpec.hs` is Layer 0 (in-process
nodes, and the recipe's declared shape); the one-pass path has never been run against a real project.

`Gcp.Core.declaredAccount` asserts who the GCP nodes act as. Every one of them shells out to `gcloud`, and so does
`Core.printAccessToken`: all act as gcloud's *active account*, which `applicationDefaultCredentials` (a different
credential, used by nothing in the tree) says nothing about. The node's `check` reads `gcloud config get-value account`
(`interpretAccount`, pure: case-insensitive match, empty or `(unset)` is no account, a non-zero exit is a `Failure`) and
its `up` throws on anything but a match, so dependants are `Blocked` before anything is created. It never sets the
account (that is the operator's machine configuration), is keyed `"gcp-account" account`, and is opt-in: a recipe that
does not declare one behaves as before (`salmon-gcp-toy --account EMAIL` is the one caller). The check is once per pass,
not `--account` on every call (`Core.withAccount` exists for a caller that wants that). Never run against a real gcloud.
The address is never in what a pass prints: the note is `declared account digest: sha256:<16 hex>`
(`Core.accountDigest`, SHA-256 of the stripped, case-folded address; an unkeyed digest of a guessable value, so it
hides the address from the page, not from someone holding a candidate) and the `Ref` is `mkRef`'s hash of the
address, which never showed it. The address appears only in failure text (mismatch, no active account), where the
operator needs it. Before this the note was `declared account: <address>`, so `run tree` and every report printed it
(asked for by an operator who could not strip it, the reporter being built before any directive is read); the
changed note changes the representative once, harmless for a node that only checks. Layer 0 only (`Test/GcpSpec.hs`,
"Core.declaredAccount": the folded node's help/notes carry no address, the digest is pinned).

`Gcp.CloudRun.croOwner :: Maybe OwnerLabel` makes a service's name an address rather than a proof of who made it.
`Nothing` (the default) is the node as it was: same argv, `ref`, `help`, no `notes`, a deploy over whatever has the
name and a `down` that deletes it. With a label the deploy passes `--update-labels k=v` (so other labels stay), the
`check` fails a service lacking it (read from the same `describe`, `metadata.labels`), `up` refuses to deploy over one
and `down` deletes only a service that carries it, leaving a foreign one in place. `up`/`down` ask through
`run services list --filter metadata.name=N --format=json` (`RunListNamed`, `interpretOwnership`, pure), not
`describe`: an empty listing exits 0, where a failed `describe` cannot be told from an absent service, and a failed or
unreadable listing is `Undetermined`, on which both throw. Only entries whose `metadata.name` is exactly the name
count. Layer 0 only (`Test/GcpSpec.hs`, "CloudRun options", on JSON written from the API's resource shape, not
captured); `salmon-cloudrun` is the one caller.

`Gcp.Compute.Instance` carries `instanceScopes :: AccessScopes`: `DefaultScopes` passes nothing (the command, `ref`,
`help` and empty `notes` every instance had), `DeclaredScopes` is `--scopes` with the scopes as written (gcloud aliases
or full URIs; `[]` is `--no-scopes`) and a `scopes: ...` note. Load-bearing: **scopes are create-time only and the node
never changes them** unless `instanceScopeChange` permits it, below (GCP wants the instance stopped for that). With scopes declared, `check` runs a second `describe`
(`serviceAccounts[].scopes`) on an instance that exists and `interpretInstanceScopes` compares exact sets of URIs
(`scopeAliases` expands the aliases); a difference is a `Failure` naming both sets, and `up` throws the same words
*before* any start/stop/resume, so a running machine is neither stopped nor re-created. The remedy is the operator's
(stop, `gcloud compute instances set-service-account`, start; or down then up). An unknown alias (`scopeProblems`) is a
`Failure`/throw before any call. Layer 0 only (`Test/GcpSpec.hs`, "Compute.instanceScopes"): the alias table is from
gcloud's documentation and the shape of that `describe` output has not been observed (the parser keeps the `https://`
words whatever separates them); nothing was run against a real project.

`Gcp.Compute.Instance` carries `instanceScopeChange :: ScopeChange`, the machine type's permission applied to the
scopes (asked for by budgetz's GCP stack, whose machines keep gcloud's default scopes and so write backups with a
delivered service-account key). `RefuseScopeChange` is exactly the behaviour above, kept byte-identical: no note, the
same command/`ref`/`help`, `up` refuses *before* any other call with the words it always had (a test pins the failure
text). `MayStopToChangeScopes` is the opt-in: `up` stops a `RUNNING` instance, runs
`gcloud compute instances set-service-account NAME [--service-account SA] --scopes ...|--no-scopes`, and starts it
again unless the declaration is `PoweredOff`, and the node carries a `scopes: may stop to change them` note. The pure
`compareScopes` gives a `ScopeVerdict` and `planExistingInstanceScoped` (of which `planExistingInstance` is the
`RefuseScopeChange`/`ScopesAsDeclared` case) decides the whole sequence with the machine type, before the run limit:
one stop serves a permitted resize and a permitted scope change, a refused machine type stays a refusal whatever the
scopes permit, and unread scopes or an unsettled/`SUSPENDED` instance are a reason and no call. Load-bearing:
- `set-service-account` without `--service-account` gives the instance the project's default compute account (per
  gcloud's help), which is also what `create` gave an instance declared with `instanceServiceAccount = Nothing`.
- Standing permission, like `MayStopToResize`: under `serve` a later change of `instanceScopes` stops the machine
  again. With `DefaultScopes` nothing is compared, so the permission never stops anything.
- A failed `set-service-account` leaves the instance stopped; the next pass finds it `TERMINATED` with the old scopes,
  sets them and starts it.
- Adding the field is source-breaking for record constructions of `Instance` (every one in this repo declares
  `RefuseScopeChange`); a construction that omits it is only a `-Wmissing-fields` warning and fails at `check`/`up`.
Layer 0 only (`Test/GcpSpec.hs`, "Compute.instanceScopeChange": HUnit cases and QuickCheck properties over the
comparison, the plan, the argv and what is rendered). **Not run**: the IO sequencing in `gceInstance`, with a real or a
stand-in gcloud (same reason as the machine type); the `set-service-account` argv is from gcloud's documentation; no
stop/rescope/start was ever run against a real project.

`Gcp.Compute.gceInstance` compares an existing instance's **machine type** with `instanceMachineType` (it used to
create with it and never look again, so a retyped declaration converged on the old machine). Both answers the request
allowed are built, and the declaration picks: `instanceMachineTypeChange = RefuseMachineTypeChange` is the scopes
precedent (a `Failure` from `check` and a throw from `up`, both naming the running and the declared type, nothing
stopped, started or re-created; it renders nothing, so command, `ref`, `help` and `notes` are what they were), and
`MayStopToResize` is the explicit permission, like the pair's `pair_may_discard`: `up` stops a `RUNNING` instance, runs
`set-machine-type`, and starts it again unless the declaration is `PoweredOff`, and the node carries a
`machine type: T (may stop to resize)` note (so a retyped declaration is a changed node under `serve`). Refusal alone
was not chosen because the resize that prompted this was done by hand for want of anything else; reconciling without a
permission was never on the table (GCP resizes only a stopped instance, about 130 s of outage on that one occasion).
Load-bearing:
- **This changes `run up` for every existing caller**, on purpose: `check` runs one more `describe`
  (`--format=value(machineType.basename())`) on an instance that exists, and an instance whose type differs, which used
  to pass, now fails the node until the declaration or the machine is changed. `salmon-gcp-toy --vm-machine-type` is
  such a caller (it declares the refusal).
- The whole sequence is decided by the pure `planExistingInstance` before the first call; a `StopStep` is only planned
  for a `PoweredOff` declaration or for the permission meeting a differing type (a QuickCheck property). Without the
  permission a differing type refuses even on a `TERMINATED` instance (it is not started as another machine than the
  declared one).
- An unreadable type (`parseLiveMachineType` wants exactly one word whose last path segment is `[a-z0-9-]+`, or the
  describe failed) is `MachineTypeUndetermined`: a `Failure`/throw under either declaration, never a difference, so a
  misread output cannot stop a machine. The price is that if gcloud's output is not the shape assumed, every instance
  node fails loudly rather than passing.
- `MayStopToResize` is a standing permission: under `serve` a failing check is repaired by `up`, so a later retype
  stops the machine again without another word. A `SUSPENDED` or transitional instance is not resized (a reason, no
  call). A failed `set-machine-type` leaves the instance stopped and the node failed; the next pass finds it
  `TERMINATED` with the old type, sets it and starts it.
Layer 0 only (`Test/GcpSpec.hs`, "Compute.instanceMachineType": HUnit cases and QuickCheck properties over the parser,
the comparison, the plan and what is rendered). **Not run**: the IO sequencing in `gceInstance` (`check`'s and `up`'s
calls) has no test, with a real or a stand-in gcloud, because the node execs `gcloud` from `PATH` and the suite shares
one process; the `describe` projection and `set-machine-type` argv are from gcloud's documentation, not observed; no
stop/resize/start was ever run against a real project.

`Gcp.Compute.Instance` carries `instanceRunLimit :: RunLimit`, a **maximum run time after which GCP stops the instance
itself** (the action is always `STOP`). `NoRunLimit` passes nothing, asks nothing (no describe, no clock) and leaves
command, `ref`, `help` and `notes` what they were; `MaxRunDuration seconds` is `--max-run-duration Ns` (counted by GCP
from each start; 30 s to 120 days, else `runLimitProblems` fails check and `up` before any call) and `RunUntil date` is
`--termination-time` (RFC 3339 UTC, to the second), both with `--instance-termination-action STOP` and a `run limit: ...`
note (a re-declared limit is a changed node under `serve`). What it is for: under `serve`, `interpretInstanceStatus`
said `Failure "instance is TERMINATED"` and `up` started the machine again, undoing the limit. Now, **once the deadline
has passed, a `TERMINATED` instance is the declared state of a `PoweredOn` declaration** (`Success`) and `up` starts
nothing. The shape is the machine type's: a pure `judgeRunLimit` (declared limit, current time, one more `describe`)
gives a `RunLimitVerdict`, which the pure check `interpretInstanceRun` and the same pure `planExistingInstance` take as
an argument; the clock is read in `gceInstance` only. Decisions, each load-bearing:
- **Where the deadline is read.** For a date, the declaration. For a duration, the instance: `lastStartTimestamp` plus
  the duration, and only when the instance holds the declared duration. Not a local marker, and *not*
  `terminationTimestamp`, which the filing proposed: gcloud's help says it is removed whenever the VM is stopped (when
  the check needs it), and the v1 API messages shipped with the SDK (573) do not have the field at all (beta/alpha
  only). The start *request* precedes the moment GCP counts from, and GCP's documentation allows the stop 30 s of
  lateness, hence `runLimitGrace` (300 s): a `RUNNING` instance is `Unknown` for that long after its deadline, then a
  `Failure` naming the deadline. The local clock is compared with GCP's timestamps; nothing corrects a skewed one.
- **After the deadline nothing starts, resumes or stops a declared-running instance.** `TERMINATED`: the plan without
  its start. Anything else: a reason and no call; GCP stops a `RUNNING` one, and this node never stops a machine
  declared running (the machine-type property "a stop is only planned by a stopped declaration or a permitted resize"
  still holds, restated as "a stop is planned exactly when it was without a limit"). `PoweredOff` is not changed by a
  deadline. An absent instance whose declared date has passed is not created (`planAbsentInstance`; GCP would refuse).
- **A limit that differs on an existing instance is reconciled only where the machine is stopped anyway**, because
  `set-scheduling` only works on a `TERMINATED` instance (its own help): `SetSchedulingStep` goes first on a stopped
  instance, right after the stop when a `PoweredOff` declaration or a permitted resize already stops a running one,
  and otherwise the check is a `Failure` and `up` a throw naming both limits (the scopes precedent; the remedy is to
  stop it, after which the next `up` sets the limit and starts it). `set-scheduling` also clears the other kind of
  limit. A date that has passed is a deadline whatever the instance holds. Removing the option does **not** clear the
  limit on the instance (`NoRunLimit` asks nothing): GCP keeps stopping it and the node keeps starting it until
  `gcloud compute instances set-scheduling --clear-max-run-duration` is run by hand on the stopped instance.
- **Composition with `MayStopToResize`.** A permitted resize of an expired, stopped instance sets the type and leaves
  it off; an expired `RUNNING` one is not stopped to resize (a reason); a resize that stops the machine anyway also
  sets a differing limit in that window.
- **Starting an expired instance again is a new declaration** (another duration, a later date: `up` sets it on the
  stopped instance and starts it), or for a duration a start by hand, which moves the deadline. `force` on an unchanged
  declaration starts nothing. Known wart: if the start fails right after a successful `set-scheduling` of a duration
  and the previous start is more than that duration ago, the next pass reads the instance as expired and leaves it off.
  A hand-stopped instance is likewise left off once its deadline passes; before it, it is started as before.
- An unreadable limit (`parseLiveRunLimit`: not a JSON object, or a field present and not a number / RFC 3339 date; the
  describe failed; no `lastStartTimestamp` on an instance holding the duration) is `RunLimitUndetermined`: a
  `Failure`/throw, never "expired" and never a reason to start or set anything.
- `DELETE` as the action is not offered. An instance holding it reads as a differing limit.
Layer 0 only (`Test/GcpSpec.hs`, "Compute.instanceRunLimit": HUnit cases and QuickCheck properties over the rendered
arguments, the parser, the verdict over time, the check and the plan, including "before the deadline the verdict is
today's for every status" and "without a limit, for every status, exit code and time"). **Not run**: anything against
GCP. The flag names, `set-scheduling` needing a stopped instance and the fate of `terminationTimestamp` are from
`gcloud ... --help` (SDK 573, read locally) and GCP's "limit the run time of a VM" page; the `describe` field names are
from the SDK's v1 API messages; **the JSON that `describe --format=json(...)` really prints was never observed** (the
parser accepts seconds as a string or a number and dates with `Z` or an offset), nor was `--clear-termination-time`
beside `--max-run-duration` on an instance holding neither, nor what `lastStartTimestamp` reads after a `set-scheduling`.
The IO sequencing in `gceInstance` has no test, as for the machine type. `salmon-gcp-toy` has no flag for a limit (its
later nodes need the VM up), so the run that would show a machine staying off under `serve` needs a small declaration
of its own.

**A failed describe is not "not found"** (`Gcp.Core.Presence`), for `Compute.subnet`, `firewallRule`, `instanceGroup`
and `instanceGroupMember`. These used to read *any* non-zero exit of `describe` (`list-instances` for a membership) as
absent: a describe failing for a reason of its own (a token being renewed, a network error, a 5xx) made `up` create a
resource that existed, GCP answered "already exists" to every retry and everything behind the node was blocked
(budgetz's buckette, release v13: a proxy-only subnet, 36 nodes blocked), and `down` skipped the delete silently.
Now `Core.describePresence` reads exit code and stderr three ways: `Present`; `Absent` only when stderr says GCP did not
find it (`Core.isNotFound`: `was not found`, `notFound`, `NOT_FOUND`); `Undetermined` otherwise. The `check` is
`Failure` for absent and `Unknown` for undetermined (`Core.presenceCheck`). Since the one-shot drivers run `up` on
`Unknown` too, `up` asks again itself (`Core.ensurePresent`: up to `afterEnableRetries` asks, `afterEnableDelay`
apart, creates only on `Absent`, a failed create is settled by one more ask so "already exists" ends as present, and a
create failing while the thing stays absent is retried as `retryingIO` did). `down` is `Core.downUnlessAbsent`: deletes
on present, skips on absent, **throws** on undetermined. Kept as before: the `ref`, `help`, commands and argv of all four;
a subnet of that name with another purpose still fails `up` (now with the check's reason before any create, not with
the create's "already exists") and is still left alone by `down`; a membership whose *group* was not found is absent.
Changed for callers: the exported `interpret*` functions take stderr (`interpretGroupMembership` the whole
`(code, out, err)`), `groupMembershipPresence` is new, and `instanceGroupMember`'s `up` now retries like the others
(an `add-instances` that keeps failing fails ~50 s later than before). Layer 0 only (`Test/GcpSpec.hs`, "Compute (tier
3 resources)": the verdicts on not-found and other failures, and `ensurePresent`/`downUnlessAbsent` over scripted
answers). **Not run**: anything against GCP; the not-found stderr in the tests is written from gcloud's message format,
not captured, and which of the three markers each command really prints was not observed. Converted since:
`ArtifactRegistry` (feature 91543718) and `Compute.address`, the instance's `down`, `SecretManager.secret`,
`Iam.serviceAccount` and `Iam.customRole` (feature 435b83a2, below). Still not converted, with the reason, in that
paragraph; `Core.downIfPresent` itself is unchanged.

**`ArtifactRegistry.artifactRepository` reads its describe the same way** (feature 91543718, from a budgetz drill on
2026-12-07: a transient `describe` failure right after the repository was created made `up` run `create`, which failed
`ALREADY_EXISTS` on all six retries and blocked everything after it). Its `check` is now `interpretRepoDescribe name
code err` (`Core.presenceCheck` over `repoPresence`, which is `Core.describePresence`), `up` is `Core.ensurePresent`
(it was `retryingIO` over the bare create) and `down` is `Core.downUnlessAbsent` (it was `downIfPresent`, which also
skipped the delete on any failed describe). Kept: `ref`, `help`, the argv of every command. Changed for callers:
`interpretRepoDescribe` takes stderr; `repoPresence` is new. Layer 0 only (`Test/GcpSpec.hs`,
"ArtifactRegistry.interpretRepoDescribe": the verdicts, and `ensurePresent` over `repoPresence` for the drill's
sequence, transient then `NOT_FOUND` then a create failing `ALREADY_EXISTS` then present, which creates once and
settles). **Not run**: anything against GCP; the `NOT_FOUND: Requested entity was not found.` stderr in the test is
written from gcloud's message format, not captured.

**The audit of the other GCP nodes** (feature 435b83a2, after the ArtifactRegistry drill). Moved to
`Core.describePresence` / `Core.ensurePresent` / `Core.downUnlessAbsent`, the same three-way reading as the paragraphs
above:
- `Compute.address`: `check` is `interpretAddress addr code err out`; `up` is `ensurePresent` (was `retryingIO` over the
  create), and an address of that name that is there but not the declared one (no IP, another literal) fails `up` with
  the check's reason before any create (it used to fail with the create's "already exists"); `down` is
  `downUnlessAbsent`, still leaving such an address alone. `addressPresence` is new; `interpretAddressDescribe` and
  `interpretAddress` take stderr.
- `Compute.gceInstance`'s `down` only: `downUnlessAbsent` over `instancePresence` (one more describe of the status,
  reading stderr). `interpretInstancePresence` now takes stderr (it took the status, unused) and is `Unknown` on an
  undetermined describe. The instance's **`up` is not converted**: `planInstanceUp` still reads any failed describe as
  `CreateInstance` (documented there as deliberate), and changing it touches the whole scoped/resize/run-limit plan;
  a transient describe there still ends in a create failing "already exists" for that pass.
- `SecretManager.secret`, `Iam.serviceAccount` (`up` is `ensurePresent` then the same `awaitVisible`) and
  `Iam.customRole`. `customRole`'s `up` was a bare create with no retry: it now asks and retries at the
  `afterEnableRetries` pace like the others, so a create that keeps failing fails ~50 s later than before. `secretPresence`,
  `serviceAccountPresence`, `rolePresence` are new; the `interpret*Describe` functions take stderr.
Kept: `ref`, `help`, `notes` and the argv of every command of every node. Layer 0 only (`Test/GcpSpec.hs`, "describe
presence (address, instance down, secret, service account, custom role)": per node, the verdicts on not-found, a
transient failure and no stderr; `ensurePresent` over the node's presence function for transient, then not found, then a
create failing `ALREADY_EXISTS`, then present (creates once, settles); never a create over describes that cannot tell;
`downUnlessAbsent` deleting, skipping and failing). **Not run**: anything against GCP; the not-found stderr in the
tests is written from gcloud's message format, not captured.

Left as they are, and why:
- `Storage.bucket` (and its binding/lifecycle/website `down`s), `CloudDns` zone and record set, `CloudRun`'s
  `interpretServicePresence`: from memory, these commands' not-found errors are worded `gs://B not found: 404`,
  `HTTPError 404: The 'parameters.managedZone' resource named 'Z' does not exist` and `Cannot find service [S]`, none
  of which carry `Core.isNotFound`'s markers. Converted as is, an absent bucket/zone/service would read as undetermined
  and `up` would never create it. Each needs its own not-found marker, ideally from captured stderr, before moving.
  (The record set's `up` reads any failed describe as "create", and its `down` skips on any failure.)
- `ResourceManager.project`: `gcloud projects describe` answers a project that does not exist and one you may not see
  with the same error (GCP does not tell them apart on purpose), so there is no "absent" to read; its `up` is a bare
  create.
- `Iam.iamBinding` / `iamBindingAtRunTime`, `Storage.bucketIamBinding`: they read a policy, not a resource; a failed
  `get-iam-policy` is `Failure` and `up` is an add-binding that is idempotent, so a transient read costs a harmless
  re-add, not an `ALREADY_EXISTS` loop.
- `LoadBalancing`: the node's check is a script and its `up` an idempotent script; `interpretLbDescribe` is not used by
  a node. `Logging`, `Monitoring`, `Uptime`, `Dashboard`, `Billing` already separate a failed lookup (`LookupFailed`) or
  read `NOT_FOUND`.

**`Compute.firewallRule` compares an existing rule with its declaration** (feature 959a5bb2, filed from a downstream
stack that kept a separate rule per port and a manual `firewall-rules update` step because of it). The
check used to be "a rule of that name exists": a port added to the declaration was never opened, one removed never
closed. Now the describe asks for `--format=json` and `judgeFirewall` reads it (`parseLiveFirewall`) and compares
(`compareFirewall`): `allowed` as a set of (protocol, port or range) pairs, so order, GCP grouping ports into entries
and `80-80` against `80` do not count (`parseFirewallAllow` reads the declared `--allow` text the same way; a protocol
without ports is "every port", not equal to any one port); `sourceRanges` and `targetTags` as sets. A declaration
with **no** source range does not compare ranges (what GCP holds then was not observed) and its update does not pass
`--source-ranges`; no declared target tag means the rule must have none, and the update clears them
(`--target-tags=`). A difference is a `Failure` naming both sides; `up` (after `Core.ensurePresent`, which creates as
before) describes again and runs `FirewallUpdate` (`firewall-rules update NAME --allow ... [--source-ranges ...]
--target-tags=...`, every compared field set to the declared value: gcloud's help says each flag overrides). The
network (last URL segment), the direction (`INGRESS`, the default when the field is missing) and the action (a
non-empty `denied`) cannot be updated: a difference there is a `Failure` and `up` throws naming it, and nothing
deletes a rule to recreate it. A present rule whose JSON cannot be read is `Unknown` and a throw for `up`. Not read
or compared: `sourceTags`, service accounts, `priority`, `disabled`, logging, `destinationRanges`. Kept: `ref`,
`help`, `notes`, the create and delete argv (pinned in `Test/GcpSpec.hs`), the node's dependencies (the update's
`withBinary` is the same gcloud track), `interpretFirewallDescribe` (presence only, no longer the node's check).
Changed for callers: a drifted rule is now repaired by `run up` and reported by `check`; a rule matching its
declaration behaves as before. Layer 0 only (`Test/GcpSpec.hs`, "Compute.firewallRule drift": the parse, the
verdicts, the plan, the argv, two QuickCheck properties; `Test/BuiltinCardsSpec.hs` for the card). **Not run**:
anything against GCP. The describe JSON in the tests is written from the Compute API's `Firewall` resource shape, not
captured; whether GCP spells back ports, ranges (`10.0.0.1` against `10.0.0.1/32`) or numeric protocols as declared,
and whether gcloud accepts `--target-tags=` to clear the tags (its help shows the bare flag for `--source-ranges`),
were not observed.

**`Gcp.SshAccess` reachability is also a plain function** (feature 9c7e1575, asked by a downstream stack that waits
for a machine to come back after a reboot and was running `sshAvailableWithin`'s `up` with a one-attempt policy to get
a probe). `probeSsh :: SshEndpoint -> IO (Either Text ())` is one attempt (the node's `check`), `waitSshReachable ::
ProbePolicy -> SshEndpoint -> IO (Either SshUnreachable ())` the node's waiting loop returning its failure instead of
throwing it, `sshProbeArgs` the argv (pure), and `waitReachableWith` the loop over any one-attempt probe (for tests).
The "timeout" is the policy: attempts × (ssh's 5 s connect timeout + the delay) bounds the wait. The node now calls
these: its `ref`, `help`, argv, host-key-mismatch handling and the `SshUnreachable` it throws are unchanged; the one
behaviour change is that the loop no longer sleeps `probeDelayMicros` after the *last* failed attempt before failing
(the node's `up` fails one delay sooner). Run: `Test/SshAccessProbeSpec.hs` (7 cases: the argv pinned with and
without client options, the loop over scripted answers including the forget-on-mismatch path, and one real
`waitSshReachable` against a closed loopback port, which needs `ssh` on PATH and was run with OpenSSH 10.2) and the
existing `ssh-available` card case. **Not run**: a probe against a host that answers, or across a reboot. No release
or tag was cut: a caller pins the merge commit.

`Gcp.CloudDns.managedZone` is a public Cloud DNS zone (`gcloud dns managed-zones`), keyed `"gcp-dns-zone" (project,
zone name)`; enabling `dnsApi` is the caller's dependency, as for every `Gcp.*` node. Its `check` reads `describe
--format json` and compares the DNS name (dot and case normalised by `fqdn`): a zone of that name serving another
domain is a `Failure` naming both, `up` then fails on "already exists" and `down` leaves it alone, since a zone's DNS
name is immutable and the zone may be somebody else's. Cloud DNS refuses to delete a zone holding records beyond its
apex `NS`/`SOA`, so record nodes must depend on the zone. `readNameServers` is the out-of-graph read (like
`Compute.readAddress`) of the name servers Cloud DNS assigned, which cannot be known at declaration: what goes to the
registrar, and what a delegation probe compares with. The GCP toy declares it under `--dns-zone DNS_NAME` (tier 0) with
a node that prints them. Layer 0 only (`Test/GcpSpec.hs`, on a description written from the API's resource shape, not
captured); never run against a real project.

`Gcp.CloudDns.recordSet` is a record set in such a zone (`A`, `AAAA`, `CNAME`, `TXT`, `MX`; `gcloud dns record-sets`), keyed
`"gcp-dns-record" (project, zone name, name, type)` with TTL and data in `notes`. Its `check` reads `describe --format
json` and compares TTL and data as a set (`interpretRecordDescribe`); `up` describes, then `create`s or `update`s
(`recordUpCommand`), since there is no "set" verb. Load-bearing: the name and type are the effect site, so unlike the
zone a record made by hand is **taken over** by `up` and deleted by `down` whatever it holds; the node has no
dependency of its own, so the caller injects the zone (it may also be one salmon does not manage); a `TXT` is declared
unquoted and quoted/escaped/split at 255 by `txtRdata`, compared through `txtContent`; `--rrdatas` switches to gcloud's
`^DELIM^` form when a datum holds a comma (`renderRrdatas`); `recordSetProblems` (no data, a `CNAME` with several
targets or at the apex, a name outside the zone) is a `Failure` for `check` and a throw for `up` before anything is
sent. An `MX` datum is `"PREFERENCE HOST"`: `mxRecordSet zone name ttl [MailExchanger 10 "mx1.example.net", ...]`
writes them (`mxDatum`), apex or subdomain alike, and `parseMxDatum` puts both the declared and the read-back spelling
in one form (decimal preference, lower-cased dotted host), so the comparison ignores order, case and the trailing dot;
a datum that is not that, a preference above 65535, an address for a host, a host twice, or a null MX (`0 .`) with
company are `recordSetProblems`. `resolvedRecordSet` is the same node with data read at `check`/`up` time (`IO (Maybe [Text])`, `Nothing` being
`Unknown`/a throw), for an address GCP picks: `Gcp.LoadBalancing.readAddress` is that read for a balancer's forwarding
rule, and the GCP toy uses both to point `lb.DNS_NAME` at its balancer (`--dns-zone` at tier 3). Layer 0 only: no
record-set command has been run against a real project, so the `describe` JSON shape, the `^DELIM^` escaping, how Cloud
DNS spells back a `TXT`, an `AAAA` or an `MX`, and the toy's tier 3 record are unverified.

`Gcp.LoadBalancing.applicationLoadBalancer` is one *declaration* for a whole *regional external* (or, see below,
global or internal) Application Load Balancer, unfolded into a node per resource under a root that keeps the old `ref` (`gcp-application-lb`): `lbParts` is
the pure list (a `PartSpec` per health check, per group's named ports, per backend service, per NEG, per backend
attachment, the URL map, per DNS authorization, per certificate, the address, the proxies, the forwarding rules), each
with its dependencies and the bash lines of its `up` (`describe`-guarded creates), its read-only check (lines
`interpretLbCheck` judges) and its `down`. So progress, concurrency under `serve`, failure and retry are per resource,
and teardown is the edges backwards. Load-bearing: **`inject` on the returned node orders nothing among the
resources** (they are the root's dependencies too), so prerequisites (APIs, the proxy-only subnet, the instance
groups) go to `applicationLoadBalancerAfter`, which puts them under every resource node; attachments on one backend
service are chained, since two `add-backend` on one service must not run at once; an attachment's `down` is a
`remove-backend`, because a NEG still attached cannot be deleted; a `ComputeCertificate` is a node whose `up` only
fails when it is absent; the root's `up` does nothing and its `check` is the backends' health (`Unknown` while not
`HEALTHY`); `albProblems` is every node's `Failure`/throw. `applicationLoadBalancerPart` hands back one resource's
node (the toy hangs each authorization's DNS record on its `DnsAuthorizationPart`, not on the balancer).
`renderLbScript`/`renderLbCheckScript`/`renderLbDeleteScript` are the same lines concatenated, run by no node. Beyond the default backend service (`albBackends`, `<name>-backend`) it takes named ones (`albServices`,
`<name>-<service>-backend`, each with its own backends, health check and `--timeout`), `albHostRules` (hosts to a
`ServiceRef`, with `PathRule`s) and `albCertificates`. Load-bearing: a regional balancer cannot use the classic
Google-managed `compute ssl-certificates`, so `ManagedCertificate` is a regional **Certificate Manager** certificate
over one DNS authorization per domain, whose `CNAME` (name and data both GCP's) the caller publishes
(`dnsAuthorizations`, `readDnsAuthorizationRecord`; the toy does it with a nested `CloudDns.recordSet` walk) — the
certificate is `PROVISIONING`, and the check `Unknown`, until that resolves publicly. Any certificate turns on a
`<name>-https-proxy` and a `:443` rule `<name>-https-fw`, and both forwarding rules then sit on a reserved address
`<name>-ip` (`readAddress` reads the HTTPS rule's); with none, the scripts are what they were. Host rules make the URL
map a whole-map `url-maps import` (JSON on stdin, `renderUrlMap`) on every `up`, and a timeout an `update` on every
`up`: those are the two "set" verbs, everything else is created once — except the HTTPS proxy's certificate list,
which is *compared* and moved (`target-https-proxies update`) only when it differs and every declared managed
certificate is `ACTIVE`; until then the proxy keeps what it serves and its check is `Unknown`. What its `up` does
meanwhile: in a declaration with a `DomainSetCertificate`, a certificate still being issued is a **pending swap, not a
failure** — `up` names it and prints `PENDING certificate swap` on stderr, touches nothing and succeeds, so the pass
exits 0 and the root (and what hangs on it) is not `Blocked` for the minutes-to-an-hour of issuance; a later pass, or
the tending loop when the check turns to `Failure`, moves the proxy. A `FAILED` or absent certificate still fails the
node, and a declaration with no `DomainSetCertificate` renders the script it did (the proxy's `up` fails on any
certificate not `ACTIVE`; pinned as a literal in `Test/GcpSpec.hs`). The exit status therefore no longer says whether
a swap is done: the proxy's check, or the `PENDING` line, does. **A DNS authorization's record goes on that
authorization's node** (`applicationLoadBalancerPart` with `DnsAuthorizationPart`), never on the root, which sits
behind the certificates the records are needed to issue. That is half of replacing a certificate on a live balancer; the other half is
`DomainSetCertificate base domains`, whose resource is `base-<domainSetTag>` (`certificateResource`), so a changed
set is a *new* certificate node beside the old (Certificate Manager certificates are immutable), with authorizations
still named after the base so shared names reuse theirs. Each base gets a `SupersededCertificatesPart` node after the
proxy that lists the base's certificates (bare `base`, or `base-<8 hex>`) and deletes those neither declared nor on
the proxy (one still on the proxy is skipped and said, a `WAITING` line and so `Unknown` for the check); a managed certificate's own `down` refuses while the proxy lists it, since `serve` tears down before it
brings up. A `ManagedCertificate` keeps its declared name, and one whose domains differ from the declared ones is now
a `PROBLEM` line (a `Failure`) and a failing `up` instead of nothing; an `ACTIVE` certificate with a `FAILED`
authorization attempt or a past `expireTime` is a `PROBLEM` too. The proxy's URL map is named at creation only.
**`AttachedManagedCertificate name`** is a Certificate Manager certificate somebody else made and keeps (a customer's
host, whose issuance waits on a record in a zone nobody here controls). It has no node: salmon never creates it,
never writes its description, never deletes it (the leftovers node skips it, having never marked it, and
`albProblems` refuses one named like a superseded certificate of a declared `DomainSetCertificate` base, since that
node deletes by name). The HTTPS proxy's `up` and check read each one's `managed.state` and list it only when it is
`ACTIVE`: one a read shows is not (`PROVISIONING`, `FAILED`) is left off with a line on stderr, without failing and
without holding up the other certificates or a pending swap, and the check is `Success` for a proxy serving the
declared certificates plus the attached ones that are `ACTIVE` now. **A failed read is not "absent"** (it was, in the
first version: `|| st=''`, so a gcloud/API error or a lost permission took a serving certificate off the proxy). A
read that exits non-zero is no answer, whatever the cause; gcloud answers an absent certificate that way too, so absent
is no answer either. The proxy keeps that certificate exactly as it is (listed if `have`, read before the certificates,
lists it; off if not), `up` says `could not be read; <proxy> keeps it as it is: listed|off` on stderr and goes on with
the rest of the list, and the check prints a `WAITING` line (`Unknown`). Only a successful read that is not `ACTIVE`
takes one off. In `up` the proxy's own list is read under `set -e`, so a failed read of the proxy fails the node rather
than leaving `have` empty. Only a proxy whose certificates are all attached, none `ACTIVE` or kept, fails its `up` (a
proxy cannot serve none; with no proxy yet an unreadable one is not kept, there being nothing to keep). It mixes with the two managed kinds, not with
`ComputeCertificate`, and `albProblems` refuses more than 100 certificates in all on one proxy (GCP's limit for
Certificate Manager certificates attached to a regional proxy). A declaration with none renders what it did.
**Layer 0 only** (`Test/GcpSpec.hs` against the fake gcloud): never run against GCP; the 100 is from Google's
documentation, read for buckette's custom domains. The failed-read cases are injected with the fake's
`FAKE_GCLOUD_FAIL='certificates describe cust-cert'` (it now also matches `<collection> <verb> <name>`); real gcloud's
exit codes for a permission error versus NOT_FOUND were not looked at, which is why no stderr is parsed.
`albProblems` (undeclared or duplicate service,
host in two rules, mixed certificate kinds, ...) is a `Failure`/throw before any call. The URL map's check compares
hosts **as a set** (a declared host the map lacks, and a host of the map no rule declares, so a removed rule is
imported away; a map with no rule is imported only when the live one has hosts, otherwise created once and never set).
A host rule added by hand to `<name>-url-map` is therefore removed by the next `up`. Services and path rules are seen
only through the map's fingerprint (below). A rule's target (`ServiceRef`) may also be a **backend bucket** (`NamedBucket n` of
`albBuckets`: a regional `backend-buckets` resource `<name>-<n>-bucket` over a Cloud Storage bucket that is the
caller's, its `--gcs-bucket-name` compared and updated) or a **redirect** the balancer answers itself (`RedirectTo
Redirect{host, path, https, code}`, `redirectToHost` for an apex to its `www`; `urlRedirect`/`defaultUrlRedirect` in
the map). Every map with host rules carries a fingerprint of its declaration as `description` (`urlMapStamp`). For a
map naming a bucket or a redirect the check **requires** it, so a changed target is re-imported; for a map of
services only it is a finding only when the live description is *another* `salmon:` fingerprint, so a map written
before those were stamped (no description) is left alone on upgrade and its host-to-service moves stay unseen until
something else imports it. That leniency is also the hedge on an unverified assumption: nobody has checked that
`description` survives `url-maps import` on a real project. `bucketResource` is exported (the backend bucket's name).
A `PathRule` has a third field, `pathRuleRewrite` (`KeepPath`, or `RewritePrefix "/x"`: GCP's `pathPrefixRewrite`, a
`routeAction.urlRewrite` beside the rule's `service`, replacing the part of the path the rule matched — so `/` with
`RewritePrefix "/index.html"` is a bucket's main page). `KeepPath` renders no `routeAction`, so a map without rewrites
and its fingerprint are what they were; a map with one is among those whose fingerprint the check requires; a rule
that redirects and rewrites, or a prefix not starting with `/`, is an `albProblems` entry. There is no rewrite on a
host rule's default, no `hostRewrite`. Never imported into a real project: that a regional external balancer takes
`routeAction.urlRewrite` on a `pathRules` entry (with a service, or with a backend bucket) and what "matched" means
for an exact pattern are read from GCP's documentation only.
**One resource's own prerequisites** go through `applicationLoadBalancerWith` (a `Part -> [Op]` beside the
every-resource list; `applicationLoadBalancerAfter` is it with `const []`, and `applicationLoadBalancerPartWith` takes
the same function to hand back the same node). `backendBucketPart alb n` names an `albBuckets` entry's node and
`afterStorageBuckets alb (\b -> [...])` is the function that orders each backend bucket after its Cloud Storage
bucket's nodes and nothing else after them, so no caller looks the part up in `lbParts`. Layer 0 (`Test/GcpSpec.hs`,
the DAG's edges).
**A rule routing to a backend bucket is refused by default** (`albBucketRoutes = RefuseBucketRoutes`, an `albProblems`
entry: every node's `Failure` and throw before any call), after an outage on a downstream deployment. Observed, on one
live regional external balancer (europe-west1, 2026-10-05): a URL map with one path matcher on a regional backend
bucket made every matcher on a backend service answer 503 (`failed_to_pick_backend`) while the backends were `HEALTHY`
and the bucket's host served; importing the same map minus that host rule and matcher restored the service hosts in 80
seconds; a redirect-only matcher stayed in and is cleared. The service rules render identically with and without the
bucket, so the difference is not in what salmon writes about them; the cause is not known, and neither is whether a
*global* balancer (`GlobalBalancer`, which refuses bucket routes by default too; nobody here has run one) mixes the two. The map's default is
always a backend service, so any bucket route here is such a mixed map. Load-bearing: **`albBuckets` with no rule
naming it is not refused** — the resource alone serves nothing and was not seen to harm, and keeping it declared is
what makes "drop the rule" a one-line repair; **the repair is the declaration without the rule and one pass** (the
map's check finds the undeclared host and `up` re-imports without it, which the refusal's text says; a declaration
still naming the route changes nothing, live map included, since the map's node refuses with the rest); the bucket
dropped too is deleted by `LeftoversPart` after the import, but only if a pass ever marked it — one dropped in the
first pass of a version with that part is left for a command by hand. The opt-in is
`AllowBucketRoutesKnownToHaveBrokenALiveBalancer`, said in the root's `notes`, changing no script, for a throwaway
balancer only.
`albHttp` is what port 80 does and is **opt-in**: `HttpCreatedOnce` (the default) is the proxy created on the
balancer's map and never set again, so a proxy another writer repointed stays put; `ServeHttp` and `RedirectToHttps
code` make this node the writer of the HTTP proxy's map (compared, `target-http-proxies update` when it differs), the
latter onto a second redirect-only map `<name>-http-redirect-url-map` (`renderHttpRedirectUrlMap`); `NoHttp` is no
proxy and no `:80` rule plus a node whose `up` deletes the ones there. The last two are refused without a
certificate. `Test/GcpSpec.hs` pins by checksum that a declaration using none of this renders every script and part
as it did before (the pins moved with the set comparison: the check scripts, the rule-less map's `up`, and the
description on a map of services). **What a balancer made and no longer declares is removed by its last node,
`LeftoversPart`** (`gcp-lb-leftovers`, after the URL map, the proxies and the superseded certificates; nothing else
depends on it but the root). It deletes six kinds of resource, each under a proof of ownership and never while in
use: a backend bucket named `<name>-<n>-bucket` whose `description` is `ownershipMarker` (`salmon:lb:<name>`: the
balancer is in the marker because `web-eu-x-bucket` has balancer `web`'s shape), once no URL map of the project names
it; a backend service named `<name>-<n>-backend` carrying the marker, on the same rule (deleting it detaches its
backends; its NEGs, and the named ports on its instance groups, are left); a health check carrying the marker, once
no backend service and no managed instance group's autohealing of the project names it (any scope: a same-named one
elsewhere holds it too), planned after the services so one freed in the same pass goes in it; a Certificate Manager certificate carrying the marker, once no HTTPS proxy of the project serves it (so not the
old certificate of a pending swap); a DNS authorization carrying the marker, once no certificate of the location uses
it; and `<name>-http-redirect-url-map` when the declaration is no longer `RedirectToHttps`, its description is one of
the five fingerprints this module writes for that map, and no proxy is on it. Load-bearing: **the marker is written
by that same node** (`update --description`, on declared resources that exist and have *no* description), so every
other part's script is byte-identical to before (the checksum pins did not move; they are now taken with this part's
lines cut out) and **the first pass after an upgrade marks and deletes nothing** — a resource dropped from the
declaration before it was ever marked, or carrying somebody's description, is never deleted and takes a command by
hand; a listing only enumerates candidates; it never writes a proxy, so under `HttpCreatedOnce` a proxy left on the
redirect map keeps it there (a `NOTE`, not a finding) and a map of that name without the fingerprint is not ours;
references are looked for with a here-string, since `printf | grep -q` under `pipefail` can read as "not in use";
what is in use is `WAITING` (`Unknown`); **a failed delete or marking fails that node, and so the root** (chosen over
an `up` that succeeds while its check keeps failing, which `Upkeep` would re-run at its delay floor), but it is the
last node, so everything serving traffic was applied first; a listing that fails (Certificate Manager disabled on a
plain balancer) is said and is nothing to clean. Health checks are weaker ground than the rest: their names are the
caller's, so only the marker says one is this balancer's, and a declared health check with no description is marked
by this balancer even if somebody made it first (as a bucket of its name shape is) — only a `TCP` one, since `update
tcp` is the verb this module has; any other type is a `NOTE` and stays unmarked. The node waits on every declared
service, attachment and health check (two writers of one resource race on its fingerprint), and an undeclared
`<name>-<n>-backend` with no description at all is said (`NOTE ... no ownership mark, so not deleted`) for a hand
delete. Run only against the stand-in `gcloud`: whether `backend-services list`/`health-checks list` without a scope
flag list both scopes, whether `instance-groups managed list --format='value(autoHealingPolicies[].healthCheck)'`
prints what the grep reads, and whether GCP refuses a health check in use, have not been seen on a project. Not done:
any of it at teardown; a NEG, HTTPS proxy/rule/address no longer declared (a balancer that drops all its certificates keeps its HTTPS proxy,
which keeps the certificate `WAITING`); a certificate two balancers declare is marked by the first only. Also not
done: a default (unmatched-host) redirect, a path rewrite in a rule, a dependency hook
on a bucket's node, the bucket itself, a toy flag. `salmon-gcp-toy --tier 3 --dns-zone D --lb-https` declares all of
the rest. **Layer 0 only**:
`Test/GcpSpec.hs` asserts the graph's shape and runs the scripts, whole and resource by resource, against a stand-in
`gcloud` (a shell function, not a recording), so none of the HTTPS, rule or timeout calls has met a real project, and
neither has `remove-backend`, the certificate swap (how a proxy lists its certificates and how `managed.domains` reads
are assumed) or the unfolded graph (in particular concurrent gcloud calls under `serve`); `resources/gcp-toy-validation.md` ("The HTTPS run") lists the
commands and what is unverified.
**A global balancer** is `albScope = GlobalBalancer` (`LoadBalancerScope`; `RegionalBalancer` is the default, set by
`httpLoadBalancer`, and renders every script as before: the checksum pins did not move). It is the same `lbParts`,
nodes, edges, checks and `LeftoversPart`, with every resource global (`--global`; the references a resource makes to
another say `--global-<flag>` where they said `--<flag>-region`, `referenceScope`; Certificate Manager at
`--location=global`; URL map targets and the leftovers' greps on `/global/...`; a backend bucket created without
`--load-balancing-scheme`, which the help says is what a global external one takes) and no proxy-only subnet. Why it
exists: one address in front of Cloud Run replicas in several regions (asked for by a downstream stack that handed
clients one `*.run.app` URL per replica). The new backend `CloudRunBackendIn region service` is a serverless NEG
`<service-neg>-<region>` **in that region** (NEGs stay regional, so a plain `CloudRunBackend` on a global balancer is
still in `albRegion`/`$REGION`, the only `$REGION` left in its scripts, pinned by a test); one backend service holds
one per region, attached one after the other like every attachment; `globalHttpLoadBalancer name project region
[(region, service)]` is the short form. Load-bearing: **the `ref`s of a global balancer say `global` where a regional
one's say the region** (`locationKey`), so a global and a regional balancer of one name are distinct nodes (and
distinct GCP resources); the root's `help` is `global application load balancer <name>`. New `albProblems`: a
*regional* balancer naming `CloudRunBackendIn` another region; one backend service with two Cloud Run backends in one
region (counted after the existing collapse of identical backend keys, so two plain `CloudRunBackend` on one service
are still silently one, as before); a global balancer with `albNetwork`. Adding the record field breaks positional or
full-record constructions (the toy and one test were updated); `httpLoadBalancer` plus record update is unaffected.
**Layer 0 only** (`Test/GcpSpec.hs`, "LoadBalancing/a global balancer": the parts and edges, the rendered flags, the
DAG's refs against a regional twin, the problems, `bash -n` on every script, and up/check/down against the stand-in
`gcloud`, which ignores scope flags). **Never run against a real project**: every flag is read from `gcloud ...
--help` (SDK 573, locally); not observed are whether a global HTTPS proxy lists a Certificate Manager certificate under
`sslCertificates` (the swap and leftovers code reads that field, as for the regional one), `PER_PROJECT_RECORD` DNS
authorizations at `location=global`, the `get-health` of a global service over NEGs, which region GCP routes to, and
the downstream stack switching to it. `salmon-gcp-toy` and `salmon-cloudrun` declare no global balancer.
**An internal balancer** is `albScheme = InternalManaged subnet` (`LoadBalancingScheme`; `ExternalManaged` is the
default, set by `httpLoadBalancer`, and renders every script as before: the checksum pins did not move;
`internalHttpLoadBalancer name project region network subnet backends hc` is the short form). Asked for by budgetz,
whose stack front for a core-only stack in a customer's own project should be reachable only inside that network. It
is a *regional internal* Application Load Balancer: the same `lbParts`, nodes, edges, checks and `LeftoversPart`, with
`--load-balancing-scheme=INTERNAL_MANAGED` on the backend services and both forwarding rules, the rules also on
`--subnet=<subnet> --subnet-region=$REGION` (after `--network`), and, with a certificate, the shared `<name>-ip`
reserved in that subnet with `--purpose=SHARED_LOADBALANCER_VIP` (what lets the HTTP and HTTPS rules share an internal
address). The subnet is an ordinary one the clients reach; the proxy-only subnet (`REGIONAL_MANAGED_PROXY`) is still the
caller's prerequisite, as for a regional external balancer, and one serves both schemes in a region and network.
Load-bearing: **a scheme is fixed at creation and every resource here is created once**, so an internal declaration's
backend services and forwarding rules read `loadBalancingScheme` back: another is a `PROBLEM` (a `Failure`) for the
check and a refusal (exit 1, "a scheme is set at creation, delete it to change it") for the `up`, never a delete.
Those lines are added to internal declarations only; an external one does not check its scheme, so an external
declaration over an internal balancer of the same name is not seen. The `ref`s do not change with the scheme (same
names in the same region are the same GCP resources), and the root's `help` says `internal application load balancer
<name>`, its notes `internal (INTERNAL_MANAGED) on subnet <subnet>`. New `albProblems`: an internal `GlobalBalancer`
(cross-region internal is not done), no `albNetwork`, an empty subnet, any `albBuckets` (not done). **Left to the
caller**: whether it answers from somewhere (an uptime check cannot reach an internal address; the root's check is the
backends' `get-health`, as for any balancer), the firewall rules letting the proxy-only subnet and the health checkers
reach the backends, and the DNS clients resolve (`readAddress` reads the internal address as it does an external one).
**Layer 0 only** (`Test/GcpSpec.hs`, "LoadBalancing/an internal balancer": parts and edges against the external twin,
the rendered flags, the root's help and notes, the problems, `bash -n`, and up/check/down plus a scheme mismatch
against the stand-in `gcloud`, which now records `--load-balancing-scheme`). **Never run against a real project**: the
flags are read from GCP's documentation and `gcloud ... --help`; not observed are a Certificate Manager certificate
(and its DNS authorization) on a regional internal HTTPS proxy, `SHARED_LOADBALANCER_VIP` on a real address,
`get-health` of an internal service, and how `describe --format='value(loadBalancingScheme)'` spells the scheme.
`salmon-gcp-toy` and `salmon-cloudrun` declare no internal balancer.

`Gcp.Storage` has three settings nodes beside `bucket` (whose `ref`/`help`/`notes` are unchanged), each with no
dependency of its own, so the caller injects the bucket. `bucketIamBinding` is one unconditional binding on the bucket's
policy, keyed `"gcp-bucket-iam-binding" (bucket, role, member)`: `check` reads `get-iam-policy --format json`
(`interpretBucketPolicy`; a binding with a `condition` does not count), `up` is `add-iam-policy-binding`, `down` removes
it only if the check finds it. `Member` has `AllUsers` (with `roles/storage.legacyObjectReader`: public read without
listing). `bucketLifecycle` takes the rules as data (`LifecycleRule`, `expireAfterDays`) and is keyed
`"gcp-bucket-lifecycle" bucket`: a bucket has one lifecycle configuration, so the declared rules **replace** whatever is
there, hand-made rules included, and `[]` clears; `up` writes `renderLifecycle` to a temp file for `update
--lifecycle-file`; the check compares live and declared rules as JSON values (nulls and empty lists pruned, order
aside), so a live condition the module has no field for is a difference; a rule with no condition is refused.
`bucketWebsite` (main page suffix, not-found page; `"gcp-bucket-website" bucket`) sets both, a `Nothing` clearing.
Both read `describe --raw --format json` and look under the API's member name and gcloud's own (`lifecycle` /
`lifecycle_config`, `website` / `website_config`). **Layer 0 only** (`Test/GcpSpec.hs`, on JSON written from the API's
resource shape, not captured): no command here has met a real project, so `--raw`, the described shapes and how the API
spells back a rule are unverified.

`Gcp.Iam.iamBindingAtRunTime` is `iamBinding` for a principal known only when the node runs (`RunTimeIamBinding`,
`RunTimePrincipal {runTimePrincipalLabel, resolvePrincipal :: IO Principal}`). Asked for by budgetz's GCP stack, whose
own node grants `roles/logging.logWriter`/`roles/monitoring.metricWriter` to the Compute Engine default service account
(`NUMBER-compute@developer.gserviceaccount.com`, named after the project *number*). `defaultComputeServiceAccount
project` resolves it with `gcloud projects describe P --format value(projectNumber) --quiet` (`ProjectNumberDescribe`,
read by the pure `interpretProjectNumber`: only a run of digits is a number). `check`, `up` and `down` each resolve
first (never at graph build), then run exactly `iamBinding`'s commands and policy reading on the resolved binding; an
unresolvable principal is a `Failure` for `check` and a throw for `up`/`down`. The `ref` is `"gcp-iam-binding"
(label, role, resource)`, so it is not the same effect site as an `iamBinding` naming the resolved member explicitly
(two nodes for one grant, and the `down` of either removes it). `iamBinding`, `Principal` and their rendering are
unchanged. **Layer 0 only** (`Test/GcpSpec.hs`: the describe argv, the number parser, the email, the node's
`help`/`ref` built with a resolver that throws if forced, and `check` on an unresolvable principal): no command here
has met a real project; that `value(projectNumber)` prints the bare number is from gcloud's documentation.

`Gcp.Storage.bucketContents` publishes a local directory under a bucket (or a prefix) with `gcloud storage rsync`,
keyed `"gcp-bucket-contents" (bucket, prefix)`, the bucket being the caller's dependency. `rsync` takes one
`--cache-control` per invocation and narrows only by an `--exclude` regex, so a directory is published in
`contentsPasses`: one pass per `CacheRule` (a glob and a header, first match wins; `*`/`?` within a segment, `**`
across, a glob with no slash matching a file name at any depth), each excluding everything that is not its own
(`globRegex`, a negative lookahead), then one for the rest. Excluded destination objects are not removed by
`--delete-unmatched-destination-objects` (`contentsDeleteExtraneous`), so the passes' removals add up to the whole
destination's. `check` is the same passes with `--dry-run`, read by the pure `parseDryRun`/`interpretContentsDryRun`
off **stderr** (stdout is empty, and the exit code is 0 with or without differences): `Would copy`/`Would remove` are
a `Failure`, `Would set mtime` is not (with `--checksums-only`, which every invocation passes, it is all a file with
the same bytes and a newer mtime gives, so another checkout is not a difference), another `Would` line is `Unknown`,
a non-zero exit a `Failure` with gcloud's `ERROR` line. The directory is read at `check`/`up` time only; a missing or
*empty* one is a `Failure`/throw, since publishing nothing over a site is what a failed build would ask for. `down` is
declared (`contentsOnDown`): `LeaveObjects` does nothing, and then a `bucket` node underneath cannot go down in the
same pass (GCS refuses to delete a non-empty bucket); `EmptyDestination` syncs an empty temp directory over the
destination, removing everything under it whoever put it there, and does nothing if the bucket is gone. The dry-run
tests in `Test/GcpSpec.hs` are on output captured from a real gcloud (573.0.0), `--exclude` case included. **Not
verified**: any non-dry run; that `--cache-control` is stored on the objects a pass copies; that `--exclude` is matched
against the path relative to the directory for every regex generated here (they were checked against Python's `re`,
and one of that shape was in the capture); the emptying `down`. Known gap: the dry-run compares content, so a
`Cache-Control` declared differently for bytes already published is not a difference and reaches an object only when
its content next changes. Each check costs one listing of both sides per pass.

`Gcp.Monitoring` alert policies take any condition (feature 53a0176e): `Policy` holds `[Condition]`, one of
`OnCloudRun target CloudRunCondition` (the four Cloud Run conditions, unchanged), `Threshold MetricThreshold` (any
monitoring filter, `Aggregation`s, a `Comparison`, a threshold and a duration: VM metrics, log-based metrics through
`logBasedMetricFilter`, uptime checks through `uptimeCheckFailing`), `Absence MetricAbsence` (`conditionAbsent`) and
`MatchedLog LogMatch` (`conditionMatchedLog`, optional label extractors), plus `poAlertStrategy :: Maybe AlertStrategy`
(notification rate limit, auto-close). `monitoringPolicy`/`monitoringPolicyAfter` are the node; identity (display
name, `ref` `"gcp-monitoring-policy" (project, display name)`) and the fingerprint label are as before. Load-bearing:
`AlertPolicy` is now `cloudRunPolicy` of a `Policy` and `alertPolicy`/`renderPolicy`/`policyFingerprint`/`lookupPolicy`/
`interpretPolicyList` keep their `AlertPolicy` signatures; a `Nothing` or empty strategy adds no key, so an existing
Cloud Run policy renders to the same bytes and keeps its fingerprint (pinned by a hash in `Test/GcpSpec.hs`, taken
from the code before the change) and its node keeps its `help`/`notes`; a strategy appends one note. Breaking for
callers matching on it: `MonitoringCommand`'s `Policies*` constructors carry a `Policy`. `policyProblems` (no
condition; a log match beside others or without a rate limit, both refused by Google) makes `up` throw before any
command; `check` does not consult it. Combiner is still `OR` only; uptime checks themselves and log-based metrics
themselves are not declared here (the conditions name them by id/name). **Layer 0 only** (`Test/GcpSpec.hs` "Monitoring":
rendered JSON, argv, fingerprint, problems, node `help`/`notes`). No command has met a real project: that `gcloud alpha
monitoring policies create --policy` accepts `alertStrategy`, `conditionAbsent` and `conditionMatchedLog` inline, that
the uptime condition's shape (`ALIGN_NEXT_OLDER`/`REDUCE_COUNT_FALSE` over `resource.label.*`, 1200s) is what the API
accepts for every check resource type, and that the API echoes nothing that would make a log-match policy differ
from its fingerprint are all unverified.

`Gcp.Monitoring.notificationChannel` keeps the address off argv (feature ad64440c): a channel's labels were
`--channel-labels`/`--update-channel-labels email_address=...`, so a failed create printed the address in salmon's
report of the command. Now `channelContent` (`{"labels":{...}}`) goes on the command's standard input through
`untrackedExec`'s pipe, as `--channel-content-from-file -`; create keeps `--display-name`/`--type` on argv (gcloud lets
flags override the content), update is `--channel-content-from-file - --fields labels` (a field-masked replace of the
labels map, where `--update-channel-labels` merged: the same for an email channel, whose only label is the address).
Load-bearing: a channel command's `Binary.Report`s and its `CommandFailed` have every label value replaced by
`<redacted>` in what the command printed (`redactChannelReport`/`redactChannelFailure`), in case gcloud or the API
echoes it in an error, and `ChannelKind`'s `Show` elides the address (a `Report` carries the `MonitoringCommand`, so
the derived one printed it). The node's `ref`, `help`, `check` and failure text are unchanged and never held it; the
argv of create/update changed, which restarts nothing. The `list` output does hold the address and is only parsed,
never reported. **Run**: Layer 0 (`Test/GcpSpec.hs` "Monitoring", in `cabal repl`: argv of list/create/update holds no
address, the stdin JSON, a redacted report/failure/`show`); gcloud 573.0.0's own `MessageFromString` +
`ModifyNotificationChannel` parsed that JSON offline into the intended `NotificationChannel`, and its
`FileContents` reads `-` as stdin (read in its source). **Not run**: any create or update against a real project.

`Gcp.Uptime`, `Gcp.Dashboard`, `Gcp.Logging` and `Gcp.Billing.budget` (feature 12b7d9ca, asked for by budgetz's GCP
stack, whose `Observability/{Resources,Alerting}.hs` hold its own versions). Five nodes, each with a `check` that
compares declared settings and a `down`:
- `uptimeCheck` (`"gcp-uptime-check" (project, display name)`): an `uptime-url` HTTP(S) check (host, path, port,
  period, timeout, ≥3 `UptimeRegion`s), `gcloud monitoring uptime` (GA). Identity is the display name (server-assigned
  id). The check compares **fields** read back from `list-configs` (host, `useSsl`, port, path, `period`/`timeout` as
  `"60s"`, `selectedRegions` as the API's `USA_OREGON` spelling), not a fingerprint. `up` updates path/port/period/
  timeout/regions in place (`--set-regions`); another host or protocol is refused (no update flag; delete-and-recreate
  would change the check id an alert condition names).
- `dashboard` (`"gcp-monitoring-dashboard" (project, display name)`): the body is the API's dashboard JSON minus
  `displayName`/`labels`/`etag`/`name` (`dashboardProblems`). Compared by a `salmon-fingerprint` label (display name and
  body), as alert policies are, since the read-back body carries generated fields; a console edit that keeps the label
  is unseen. Update replaces the whole dashboard with the listed `etag`. The JSON goes on **stdin**
  (`--config-from-file -`), for size rather than secrecy.
- `logMetric` (`"gcp-log-metric" (project, name)`): a counter only (`--log-filter`; no distribution metrics). The name
  is chosen, so it is the identity; `check` compares the filter and the whole description.
- `logBucketRetention` (`"gcp-log-bucket-retention" (project, location, bucket)`, `defaultLogBucket` = `_Default` in
  `global`): `check` reads `retentionDays` from `buckets describe --format json`, `up` is `buckets update
  --retention-days`. **`down` does nothing**: the prior value is unknown, and shortening retention deletes logs.
- `Billing.budget` (`"gcp-billing-budget" (account, display name)`): whole `bgUnits` in a declared `bgCurrency`
  (`--budget-amount 100EUR`; gcloud reads `100.5` as 100 units and 5 nanos, so no fractions), `ThresholdRule`s
  (fraction and `SpendBasis`, always passed with `basis=`), optional `bgProject`. `check` compares currency, units
  (string or number, `nanos` 0), rules as a set (a missing `spendBasis` is `CURRENT_SPEND`) and the project filter,
  which the API gives as `projects/NUMBER`: `check`/`up` resolve it with `Iam.readProjectNumber` (`projects/ID` also
  accepted). Update is `--budget-amount`, `--clear-threshold-rules` then one `--add-threshold-rule` each (gcloud's hook
  clears then appends), and `--filter-projects`; another currency, or a project filter to be cleared, is refused.
  `--quiet` (via `gcloudProc`) is what stops the first-run prompt the stack met; `budgetsApi` must be enabled on the
  quota project.
Load-bearing, ownership: uptime checks and dashboards carry the user label `managed-by=salmon`
(`Monitoring.ownerLabelKey`/`ownerLabelValue`); a log metric's description ends with the line
`salmon:log-metric:NAME` (`metricMarker`; the API gives metrics no labels). A same-named resource **without** the
marker is a `check` `Failure`, an `up` refusal and is left by `down`: so a dashboard or metric made by the stack's own
nodes is not taken over until it is deleted or labelled. A budget has neither labels nor a description: `up` updates a
same-named one, `down` deletes one only if it matches the declaration in full. The existing alert policies and
channels do not carry the label (unchanged). `Monitoring` now also exports `textField`/`nestedTextField`/`firstLine`/
`shortId` for these modules. Not done: the stack's "contain a budget for an account without billing rights, print the
command and go on" (that is a recipe's choice of containment, not the node's), status-code matchers, TCP checks,
distribution metrics, creating log buckets, budget notification channels/Pub/Sub. Known gap: an uptime alert
condition (`uptimeCheckFailing`) needs the check id, which is server-assigned and so not known at graph build.
**Run**: Layer 0 only, `Test/GcpObservabilitySpec.hs` (22 cases, in `cabal repl`: argv of every command, the pure
readers on JSON written from the APIs' documented shapes, problems, node `help`/`notes`); flag names and the budget
hooks were read from gcloud 573.0.0's `--help` and source offline. **Not run**: any command against a real project or
billing account, so every list/describe shape (notably `period`/`timeout` spellings, `selectedRegions` for a check
created with all regions, whether dashboard label values round-trip, int64 rendering of budget `units`), the GA
`uptime update` id form, and the budget update mask are unverified.

`Nodes/PortMapping.hs` asks the LAN gateway for a UPnP-IGD port map through `upnpc` (the `Netfilter.rule`
shape: `check` lists, `up` adds only if absent and re-lists to verify, since `upnpc`'s exit status is not
trusted). Load-bearing: the mapping is keyed `("upnp-map", protocol, externalPort)`, a mapping on that port
pointing at another host is refused rather than taken over, `down` deletes only one whose description is
`salmon:NAME`, no gateway (nothing answered, or a device that is not an IGD) is `Unknown` for `check` and a
throw for `up`/`down`, and a private/CGNAT external address is a `Failure`/refusal (double NAT). The pure
parsers live in `PortMapping/Upnpc.hs` for reuse by a capabilities report; `Test/PortMappingSpec.hs` covers
them on captured output (the no-device and not-an-IGD ones are real; the IGD listing is from `upnpc.c`'s
format, never seen on a live IGD). NAT-PMP/PCP and a gateway-address `Dynamic` are not done
(`gatewayExternalAddress` is the IO accessor instead).

`Nodes/Netbird.hs` enrols a machine as a NetBird peer, the complement to `SreBox.WireGuardMesh` for roaming or
NAT-bound devices (salmon does not rebuild NAT traversal). `peer` runs `netbird up --setup-key-file FILE` (plus
`--management-url`/`--hostname` when declared) and its `check` is the pure `interpretStatus` over `netbird status
--json`. Load-bearing: the setup key is only ever a path in argv, is read at `up` time, and a failed `netbird up` has
the key's bytes replaced in both streams before they reach a report or the `CommandFailed` (`runRedacted`/`redact`,
since the client's error text is not ours); the ref is the machine's one daemon (`("netbird-peer", "default-daemon")`),
so two declarations collide instead of fighting; a peer *connected* to a management URL other than the declared one is
a `Failure` for `check` and a refusal (`EnrolledElsewhere`) for `up`, never a re-enrolment; an empty key file is refused
before anything runs (the client would fall back to an interactive login); `Connecting` is `Unknown`; `down` is
`netbird down` and leaves the peer registered on the management server. `package`/`netbirdRepository` install the
client from upstream's apt repository through `AptRepository` (key file and fingerprint are the caller's); the
package's post-install script installs and starts the daemon's service, so no unit is written here. **Layer 0 only**
(`Test/NetbirdSpec.hs`): flags, JSON field names and `daemonStatus` values were read in upstream's client sources
(v0.80.0 was current), the status fixtures are hand-written, and nothing was run against a daemon or a management
server. Unobserved: how `management.url` is spelled in real output (hence the lenient `sameManagement`), whether the
client ever echoes a key, which release introduced `--setup-key-file`/`daemonStatus`. Not done: a non-default daemon
address, deregistering a peer, and **an enrolment against a real management server, still owed** (the control-plane
recipe below exists but has never been started).

`SreBox.GeneratedSite.autoPublishSite` (in `salmon-ops-recipes-experimental`, used by no app) is the
"watch a generated site and publish it" pipeline as **one node**, because a freshness trigger has to be a
`check` and `generateSite`'s chain of clone/build/add/commit/tag/push nodes has none: under `serve` every one
of them parks after its first pass, and its commit fails on a second pass with nothing to commit. The node's
`check` compares the source remote's branch head (`git ls-remote`) with a stamp file under
`autoPublishStateDir` (in neither repository) holding the source revision it last published: equal is
`Success`, moved or no stamp is `Failure`, an unreachable remote is `Unknown` (restarts nothing). So under
`serve` the trigger is upkeep's own delay ladder (60s cap) and no watcher or timer was added. `up` pulls both
clones `--ff-only`, runs the producer (source clone → output clone), `git add -A`, commits only when
`status --porcelain` is non-empty (message gains a `Salmon-Source-Revision:` trailer), and pushes only when the
local head differs from the output remote's; the branch push is not forced, only the declared tag is. The
stamp is written last, so a failed push is retried. `notes` carry the clone dirs, never the remote URLs (a URL
may hold a token). `generateSite`/`generateKitchenSinkSite` are untouched and render what they did.
`autoPublishKitchenSinkSite` wires kitchen-sink's build and `produce --srcDir SRC/site-src`. Run:
`Test/GeneratedSiteSpec.hs`, pure decisions plus one `upTree` against real `git` on local bare repositories
with `cp` as producer (publish, fresh skip, forced `up` with nothing to commit, source moves, republish).
Not run: kitchen-sink's `produce` through this node, a remote over the network, or `run serve` itself.

**Refresh hooks** (feature e749521d): `SreBox.KitchenSinkRefresh` (in `salmon-ops-recipes`, no new dependency) calls a
kitchen-sink site's refresh hook, whose contract was read in kitchen-sink's `KitchenSink.Engine.RefreshHook`
(kitchensink-tech/kitchensink PR 61, merge 99d23345): `POST` on `--refreshPath` (default `/_kitchen-sink/refresh`,
`defaultRefreshPath`), `Authorization: Bearer <token>` compared with the trimmed content of the site's
`--refreshTokenFile`, 202 when scheduled, 401/405 otherwise. salmon's side of it: the token file is a
pre-provisioned path in the declaration (`refreshTokenFile`, the same bytes as the site's `--refreshTokenFile`;
salmon neither generates nor ships it), read at call time; first line, trimmed, refused when empty or holding a
control character (the refusal names the path only). It goes to `curl -K - URL` in the stdin configuration
(`fail`, `request = POST`, `max-time = 30`, the header, an optional `cacert`), the LlamaServer precedent: argv,
reports and `CommandFailed` carry the URL and curl's status line, never the token; output stays captured; no
digest of it anywhere. A non-2xx makes curl exit 22 and `untrackedExec` throw. **What triggers it**:
`AutoPublish.autoPublishRefreshHooks` (default `[]`) on `autoPublishSite`; `autoPublishKitchenSinkSiteRefreshing`
is `autoPublishKitchenSinkSite` with hooks (and `curl`'s install in the prerequisites only when there are hooks).
`up` writes `<stateDir>/<name>.refresh-pending` (the output head) before a push, and after the push stage calls
every hook, in order, only while that marker is there, then removes it; so a pass that pushes nothing calls
nothing, a refused call fails `up` before the stamp is written (the check keeps failing) and the next pass calls
the hooks again although it has nothing to push. Hooks added to a deployment whose output is already pushed fire
at the next push, not before. With no hooks nothing changes: same notes, ref, dependencies and no file touched
(`Test/GeneratedSiteSpec.hs` pins the notes and the dependency count); with hooks, `notes` gain one line per hook
(URL and token path) and the `ref` is unchanged. Not done: `SreBox.KitchenSinkMultiSites` (it runs kitchen-sink's
`multisite`, which has no refresh hook; it replaces files and restarts the unit), the GitHub-signature trigger,
generating or delivering the token. **Run (Layer 0, 2026-12-12):** `Test/KitchenSinkRefreshSpec.hs` (5 cases: the
rendered configuration with a quote and a backslash in the token, argv holding only the URL, the token checks, and
calls over the real `curl` to a loopback warp server answering as kitchen-sink's hook does: nothing pending calls
nothing, pending calls once and clears, a 401 throws, keeps the marker and leaks the token into neither the
exception nor any `Binary.Report`, the retry, an empty token file refused before any call); `Test/GeneratedSiteSpec.hs`
(3 new cases, the experimental suite built through a local, uncommitted project file with `constraints: kitchen-sink
==0.2.0.0`, only `-p GeneratedSite` run: 13 passing): no hooks renders the same notes and dependency count, a hook adds
one note line and keeps the ref, and `autoPublishSite` against local bare git repositories plus that fake hook (first
push calls, a fresh pass and a forced `up` call nothing, a moved source calls, a wrong token fails the pass after the
push and leaves the check failing, the next pass calls again with nothing to push). **Not run:** a real kitchen-sink
`serve` with `--refreshTokenFile` (no Layer 2: no kitchen-sink image was built here), TLS (`cacert`) against anything,
`run serve`, `autoPublishKitchenSinkSiteRefreshing` itself (it needs kitchen-sink built), the full test suites.

`SreBox.NetbirdControlPlane` (in `salmon-ops-recipes-experimental`, used by no app) is a self-hosted NetBird control
plane over two quadlets, what a `Netbird.peer` enrols against (`managementUrl`). **It is not the "management, signal,
relay, coturn" of its filing**: read in `netbirdio/netbird` at tag `v0.80.0` (`infrastructure_files/getting-started.sh`,
`combined/config.yaml.example`, `combined/cmd/config.go`), upstream's quickstart is now `netbirdio/netbird-server` (the
*combined server*: management, signal, relay and STUN in one process, one `config.yaml`, no coturn and no TURN) plus
`netbirdio/dashboard`; the four-container layout is still in upstream's tree as the older setup and is not built here.
Decisions, each load-bearing:
- **Images are pinned** (`serverImage` `docker.io/netbirdio/netbird-server:0.80.0`, `dashboardImage`
  `docker.io/netbirdio/dashboard:v2.94.0`; both tags were checked to exist on Docker Hub, upstream's script says
  `latest`), and `problems` refuses a reference with no tag or digest, or `:latest`. The configuration keys are those of
  that server release: re-read `combined/cmd/config.go` before moving the pin (`upstreamConfigKeys` in the spec is that
  list, written by hand).
- **The identity provider is the embedded one and there is no field for an external OIDC provider.** The combined
  server always runs the embedded Dex (no key switches it on; `server.auth` only says where it is reached), users and
  external providers are added in the Dashboard, and `server.auth` has no connector key at that tag
  (`buildEmbeddedIdPConfig` never sets `StaticConnectors`). The only file route upstream has is the older layout's
  undocumented `EmbeddedIdP.StaticConnectors` in `management.json`, client secret inline. The owner asked for the
  optional field only if it could be declared from files beside the embedded provider; it cannot, so it was not built.
- **Secrets.** `server.authSecret` (relay), `server.store.encryptionKey` and `server.auth.sessionCookieEncryptionKey`
  exist only as values inside `config.yaml` (upstream has no file or environment form for the first two). The recipe
  takes three `SecretFile` paths, reads them at `up`/`check` only, and writes them nowhere but that file, `0600`,
  through a temporary file and a rename. The node's `notes` are `publicConfig`: the same rendering with each secret
  replaced by the path it is read from, so a changed setting is a changed representative and a changed secret is not.
  `check` compares the file byte for byte in-process and says "is not what is declared", never what differs; a refused
  secret is named by its path and the fault in its *form* (`secretProblem`: no byte, no length, no digest). `Secrets`
  has no `Show`. The server's quadlet watches the file through Quadlet's keyed digest, so a rotated secret is one
  restart. **Rotating `store.encryptionKey` makes the existing store unreadable**; nothing here guards that.
- A secret must be printable ASCII with no space, quote or backslash, and every public value written into
  `config.yaml`, `dashboard.env` or a quadlet is held to characters that need no quoting (`problems`), so the
  renderers quote nothing and escape nothing.
- **TLS and the routing between the two containers are the caller's.** Both HTTP ports are published on
  `cpBindAddress` (loopback by default, upstream's "exposed ports" variant: dashboard 8080, server 8081) and
  `proxyRoutes` is upstream's route table for a reverse proxy in front (gRPC over h2c, WebSocket, HTTP, catch-all);
  no reverse-proxy node is declared. Only STUN (3478/udp) is published on every address.
- `cpConfigDir` is its own node (`netbird-config-dir`), created `0700` if missing and never removed; the data
  directory is a Quadlet bind (`podman-quadlet-bind-dir`), never removed either. `down` of the two file nodes removes
  a file only when its first line is `marker`; anything else at that path is left.
- The caller's `Track' ControlPlane` (podman, the secrets' delivery) is applied ahead of both files, which are ahead
  of their quadlets, so a missing secret leaves the old `config.yaml`, the old quadlet and the running container.
- `cpReadyTimeout` (default 120s, a number chosen without watching a start) makes `up` wait for the server's
  published port (`Quadlet.containerReady`); it is never rendered.

Run: Layer 0 only (`Test/NetbirdControlPlaneSpec.hs`, unit cases and QuickCheck properties: rendered `config.yaml`,
`dashboard.env` and quadlets against text and against the hand-copied upstream key lists, `problems`, `secretProblem`,
the fold's shape and refs, no secret or digest of one in any `help`/`notes`/verdict/exception, and the two file nodes
and the directory node against a scratch directory), plus the two rendered quadlets of the starting point fed by hand
to podman 4.9.3's generator in dry-run, which made a `podman run` of each with the ports, mounts and env file
declared (no test does this). **Never run**: the images were not pulled, no NetBird server has parsed a rendered
`config.yaml`, no container was started, no dashboard was opened, no peer enrolled; the trusted-proxy CIDR a podman-published port presents to the server was not observed. Not offered: a
Postgres store, an initial owner (`server.auth.owner`), external STUN/relay/signal, upstream's own Traefik and
reverse-proxy containers.

**The experimental test suite runs one test at a time** (`test/Main.hs` sets `TASTY_NUM_THREADS=1` unless it is set;
`-j` still wins). In parallel, with the spec above in it, between one run in six and one in two hung under GHC 9.10.3
with every test thread `BlockedOnBlackHole`; the same binary with `-j1` did not in 140 runs. Observed with the debug
RTS: threads each folding one shared `Op` (`Dag.foldDag`), the owner of a node's `ref` thunk blocked inside `mkRef`'s
`printf` on a black hole whose owner was itself blocked on that `ref` (`+RTS -Ds`: "thread 104 blocked on black hole
owned by thread 105" and the reverse). No lock is involved and no code of this recipe is on those stacks. It matches
GHC's #26324 (lost wakeups in `threadPaused` for threads blocked on black holes, fixed on GHC master in September
2025); that this compiler has that bug was not shown, and a build with a fixed GHC was not tried. Not reproduced by six
parallel folds of one shared `Op` in a module of their own (0 of 60), so the trigger is narrower than "parallel folds".
**Worth a look outside this package**: the default suite folds shared `Op`s in parallel too and has an unexplained
hang about one full run in 15, and `Actions/Concurrent.hs` evaluates one graph from many threads; neither was
examined here.

`Nodes/Haproxy.hs` is HAProxy as a TCP router in front of a Patroni cluster (`specs/pg-patroni.md`, "Routing to
the leader", option 3), in `Nginx.hs`'s shape with `PgBouncer.setup`'s unit: a config value, the pure `renderConfig`,
and salmon's own `haproxy.service` (`-W -db`, as `haproxy_user`) through `Systemd.systemdServiceWatching` on
`haproxy.cfg`. Load-bearing: **the config names members, never a primary** — every `Member` is rendered under every
`Listener`, and a listener's `Role` only picks the `option httpchk` path on each member's Patroni REST port
(`/primary`, `/replica`, `/replica?lag=N`, `/read-only`), so a failover is HAProxy's checks moving traffic with no
reload and a `run up` after one changes nothing; `on-marked-down shutdown-sessions` is what makes a demoted leader's
clients reconnect. A changed member list *is* a config change and so a restart (connections dropped). `validate`
collects what HAProxy would refuse (duplicate names/ports, names or hosts that split into words, empty lists) and
`configFiles` throws them rather than write the file. `patroniRouter` is the usual 5000/5001 pair. No `check` beyond
the unit's, no TLS, no recipe or binary wiring it to `patroniMember` yet; see `Test/HaproxySpec.hs` (Layer 0 only).

`Nodes/Monitoring.hs` is `specs/pg-ha-control-plane.md` §5 at its stub scope (feature 4229c8d5): a metrics agent per
machine and a scrape-target list, **no collector, alert rules or dashboards** (the stack is still an open question
there). Two pieces in `Haproxy.hs`'s shape. The agent is Prometheus' node_exporter (`AgentConfig`, `nodeExporter addr`,
`setup`): it has no config file, so `agentArgs` (listen address, `--collector.X`/`--no-collector.X`,
`--collector.disable-defaults`, verbatim extra flags) go into salmon's own unit, named like Debian's packaged
`prometheus-node-exporter.service` so it replaces that one in `/etc/systemd/system` rather than fighting it for :9100;
a changed flag is a changed unit, hence a restart. `validateAgent` collects objections (non-absolute executable, bad
host/port, collector names outside `[a-z0-9_]`, a collector both enabled and disabled, extra flags that are not one
`--flag[=value]` word free of `" ' \ % $ ;`, so systemd passes them through untouched) and `setup` then puts a refusing
node (`monitoring-invalid-agent`, notes = the objections) before the unit, so nothing is installed or written. The
scrape targets are a Prometheus `file_sd_configs` JSON file (`ScrapeTargets`, `scrapeTargets`, pure `renderTargets`:
groups and targets in declared order, labels sorted, strings escaped by aeson, IPv6 hosts bracketed), written with
`filecontentsInSharedDir`: the collector re-reads the file itself, so a change needs no restart and nothing here knows
how the collector runs; `down` removes the file (targets gone), never the directory. `validateTargets` refuses bad
label names (`__`-prefixed ones like `__metrics_path__` are allowed), hosts, ports and duplicate targets in a group;
the node throws them (`monitoring-invalid-scrape-targets`) and writes nothing. `agentTarget host cfg` joins the two.
Nothing is secret (plain HTTP, no auth): where the agent listens is the caller's choice. No hardening by default
(`agent_hardening = noHardening`): a profile for node_exporter (it reads `/proc`, `/sys` and statfs's every mount) was
not worked out. **Run**: Layer 0, `Test/MonitoringSpec.hs` (unit-file and file_sd goldens, refusals, graph shape, a
real up/down of the target file in a temp directory; QuickCheck: the file parses back as JSON to the declared labels
and targets with quotes, backslashes, newlines and non-ASCII in values, generated lists validate and a bad port is
caught, a target's host/port read back from its rendering, a valid agent's `ExecStart=` is one unquoted word per
argument). Hand-run once (2026-12-18, rootless podman, host network, upstream `prom/node-exporter` and
`prom/prometheus` images, latest): node_exporter started with `agentArgs`'s output (collector flags honoured, no
`node_md_`/`promhttp_` series), and Prometheus with `file_sd_configs` on `renderTargets`'s output discovered and
scraped it (`health: up`, the quoted/accented label intact), then dropped it without a restart when the file became
`[]`. **Not run**: `setup` itself (salmon's unit under systemd, Debian's package, the `prometheus` user), `run down`,
anything under `serve`, a collector reading a YAML-named file, any control-plane wiring (none exists).

`Nodes/ClickHouse.hs` is a ClickHouse server and what lives in it. The server is the official image as a system-scope
quadlet (`serverOp`/`serverContainer`): a data directory bound at `/var/lib/clickhouse` (created if missing, never
removed, the entrypoint chowns it), and two drop-ins salmon writes in `serverConfigDir` and binds read-only, which are
`containerWatched` (a changed one is a restart): `salmon-server.xml` in `config.d` (`renderServerConfig`: listen
hosts, ports, scalar settings, values XML-escaped, element names refused by `configProblems` at `up`) and
`salmon-admin.xml` in `users.d` (`renderAdminAccess`). Load-bearing: **the admin drop-in confines `default` to
loopback** (`<networks replace="replace">` with `::1`/`127.0.0.1`) while giving it `access_management`; the packaged
`users.xml` lets `default` in from anywhere with an empty password, so a published port without it is an open server.
Every SQL node runs `clickhouse-client` as that `default`, with no password, through a `Client`: the host's
(`LocalClient`) or the container's own via `podman exec -i` (`InContainer`, what `serverClient` gives); statements go
on stdin, `--multiquery`. A remote or password-protected administrator is not covered. `database` is `CREATE
DATABASE IF NOT EXISTS`, checked on `system.databases`. `userPassFile` reads a pre-provisioned file at `up`/`check`
(verbatim, trailing newline included, as `Postgres.userPassFile`) and sends `CREATE USER IF NOT EXISTS` then `ALTER
USER ... IDENTIFIED WITH sha256_hash BY H SALT S` (fresh 16-byte salt each `up`; ClickHouse masks it in
`system.query_log`), so a rotated file reaches the server; it runs through `setUser`, not `untrackedExec`, because a
syntax error quotes the statement: the hash and salt are redacted from the reported and thrown output. Its check
cannot compare hashes (`system.users` shows the scheme only), so it **logs in** as the user with the password in
`CLICKHOUSE_PASSWORD` (`podman exec -e CLICKHOUSE_PASSWORD`, the value never on an argv): `AUTHENTICATION_FAILED` is
`Failure`, any other error `Unknown`. `grant` is `GRANT privs ON db.* TO user` (it needs the user and database: `inject` them, as the spec does), checked on `system.grants` rows at
database level; **a compound privilege (`ALL`, `CREATE`) is stored expanded**, so declare the names `SHOW GRANTS`
lists or the check never reads satisfied (seen on 25.8: `GRANT ALL ON db.*` stored as some forty rows). Nothing here
drops or revokes: `down` of database, user and grant is nothing, the server's `down` stops the container. Refs are
keyed on `clientKey` (container or `localhost:PORT`) plus the name, so two servers on one box do not collide. Run:
Layer 0 (`Test/ClickHouseSpec.hs`: rendering, quoting, the hash against `sha256sum`, the statements, the verdicts,
the quadlet's lines) and Layer 2 against `docker.io/clickhouse/clickhouse-server:25.8` under rootless podman (`podman
run` with both drop-ins mounted, not the quadlet): the three nodes up, all three checks `Success`, a second pass
applying nothing, a rotated password file read `Failure` then put back by `up`, `default`'s allowed hosts read back as
`localhost` only, the hash absent from `query_log`. ClickHouse counts every address of its machine as local, so a
client inside the container on its own address is let in; a refused remote `default` was not tried. Not run: `serverOp` as a system quadlet (its readiness probe
included), `LocalClient` against a packaged install, a non-default TCP port. For PeerDB (`3c21e832`): the target user
is `userPassFile` + `grant` on the target database; PeerDB itself reads the same password file.
`sourceReadGrant` (`GRANT READ ON S3 TO user`, checked on the `system.grants` row with `access_type = READ`,
`access_object = S3`) was added for PeerDB, which refuses a ClickHouse peer whose user may not read S3 (it stages
rows there).

`Nodes/ClickHouse/Cluster.hs` (feature `bb9b9cca`) is ClickHouse as a replicated and sharded cluster. To carry it,
`ClickHouse.Server` grew three fields that default to nothing, so an existing declaration renders the same quadlet
(pinned line by line in `Test/ClickHouseClusterSpec.hs`): `serverDropIns` (further `config.d` files: written in
`serverConfigDir` by `dropInFile`, refused at `up` on a bad name or the drop-in's own problems, bound read-only and
watched), `serverEnvFile` (`EnvironmentFile=`) and `serverNetwork` (`Network=`). **Secrets are never in a rendered
file**: the cluster drop-in says `<secret from_env="VAR" />` and `<password from_env="VAR" />` and the values are in
the pre-provisioned env file podman reads at start, which the quadlet already watches through its keyed HMAC (so a
rotated file restarts the member and no digest is public); nothing in salmon reads it. Keeper: `renderKeeperConfig`
(`server_id`, client port, `raft_configuration replace="replace"`, because the standalone image ships a one-member
list a merge would add to), embedded through `keeperDropIn` or standalone through `keeperServerOp` (the official
`clickhouse-keeper` image, whose drop-in directory is **`keeper_config.d`**, not `config.d`: seen on 25.8, a file in
`config.d` is ignored). Load-bearing, seen on 25.8: **a member of an ensemble of several answers nothing before
there is a quorum**: a standalone one opens no client port (not even `ruok`), a server embedding one does not answer
`SELECT 1` ("waiting for quorum"). So no member waits for itself: `keeperContainer` has no readiness, and
`embeddedKeeperMember` sets the new `serverWaitReady` (default `True`, never rendered) to `False`; a graph that
starts the members one after another would otherwise wait on the first for members started after it. The graph
waits once, after all of them, with `keeperQuorum`: a `Readiness.waitUntil` asking every listed member for a session
(`clickhouse-keeper-client -q "ls '/'"`), preferring none; nothing reads `mntr` or names a leader.
`keeperAliveProbe` (`ruok` over bash's `/dev/tcp`; the images have no `nc`) is there for a member already in a quorum. Cluster drop-in (`renderClusterConfig`):
`remote_servers` (shards × replicas, `internal_replication`, optional weight), `macros` (`memberMacros`: cluster,
shard, replica), `zookeeper` (rendered `replace`), `interserver_http_host` (the default in a container is its id,
which the other replicas cannot resolve) and `interserver_http_credentials`; `memberConfig` is the usual shape. Checks:
`clusterVisible` reads `system.clusters` against the declared rows (a difference is a `Failure` naming it; `up` only
waits, since the server reloads `remote_servers` and the quadlet restarts on a changed drop-in) and `keeperConnected`
reads `system.zookeeper` at `/` (`Unknown` when `SELECT 1` fails, `Failure` with the server's error otherwise).
`clusterDatabase` is `Replicated(path, '{shard}', '{replica}')` declared on every member (its ref is
`ClickHouse.database`'s, so both for one name on one server conflict; `up` reads the engine back and throws
`WrongEngine` rather than convert or drop an existing database) or `ON CLUSTER` declared once (checked through
`clusterAllReplicas`, so `Unknown` while a replica does not answer; a member down at `up` fails the node after
`distributed_ddl_task_timeout` and the queued task runs when it is back). A cluster secret matters beyond
authentication: without it a member's query to another runs as `default` with no password, which
`renderAdminAccess` only lets in from loopback, so `clusterAllReplicas` (the `ON CLUSTER` check) needs the secret.
`onClusterClause` is exported for later DDL (schema migrations). Run: Layer 0 (renders, refusals, quadlet lines,
SQL, readings) and Layer 2 under rootless podman on a fresh network, containers started with the arguments their
quadlet would give (binds without the data directory, `--env-file`, `--network` and the name as alias): three
`clickhouse-server:25.8` each embedding a Keeper member, cluster `main` of shards (ch1, ch2) and (ch3), a secret and
interserver credentials from the env file; quorum, sessions, `system.clusters`, a `Replicated` database on each and
an `ON CLUSTER` one, a second pass applying nothing, a `ReplicatedMergeTree` made once reaching every member and its
rows the other replica of shard 1 (an interserver fetch with the credentials). And three `clickhouse-keeper:25.8`:
a lone member answers no `ruok` for 15s, then with the other two `keeperQuorum` holds and each answers `imok`. Not run: either quadlet as a system unit, a
Keeper root (`clusterKeeperRoot`), a non-default port, TLS between members, a member stopped during `ON CLUSTER`,
a changed topology on running members, `WrongEngine` against a real server.

`Nodes/ClickHouse/Backup.hs` is backups as files with ClickHouse's own `BACKUP`/`RESTORE`, on a schedule, shipped
to GCS. It is its own module and edits nothing in `Nodes/ClickHouse.hs`: a server that takes backups is declared
with `backupServerOp` instead of `serverOp`, which is the same quadlet plus a third drop-in (`salmon-backups.xml`,
fixed text: a local disk `backups` at `/var/lib/clickhouse-backups/`, the only `allowed_disk`/`allowed_path`),
bound read-only and watched, and the host backup directory bound read-write. That directory is `backupDirectory`
(`FS.sharedDir`: created, never removed); its bind does not create it. The image's entrypoint chowns every disk
path of the configuration to `clickhouse` at start, so the files are that user's, mode `0640` (seen on 25.8).
A backup is a run of a rendered `/bin/sh` script (`renderBackupScript`) by a system-scope `Systemd.Job`
(`backupJob`: stamp next to the script, run as root, who can read and prune the container user's files):
`BACKUP DATABASE ... TO Disk('backups', 'NAME-YYYYMMDDTHHMMSSZ.zip')` through the server's client, the statement
on its stdin; then, with a `GcsTarget`, `gcloud storage rsync` of this plan's files only (an `--exclude` of
everything not matching `backupFileRegex`), argv rendered by `Storage.storageCommand`, **never deleting in the
bucket** (retention there is `Storage.bucketLifecycle`'s); then, with `planKeepLocal`, the oldest local files of
this plan removed. `set -eu` stops a failed backup from shipping or pruning. `scheduledBackup` is the timer
(`Job.scheduledJob`) under `Job.completedRun` on that job, whose completion also counts the script as written: the
node that says how the last run went, and the pass that schedules the first backup takes it. GCS credentials are
gcloud's own or a pre-provisioned file whose **path** is exported as `CLOUDSDK_AUTH_CREDENTIAL_FILE_OVERRIDE`;
salmon never reads it. `restore` puts one database of one file back (optionally `AS` another name), from the
directory or fetched first with `gcloud storage cp` (`Storage.ObjectCopy`, added for it) to `FILE.download` and
renamed. **It is guarded by identity**: a restored database carries the comment `salmon-restore: FILE database
DB` (`ALTER DATABASE ... MODIFY COMMENT`, accepted by 25.8); the check is `Success` only for that comment; `up`
restores into an absent database, drops then restores an empty one (no table), does nothing for its own restore,
and **refuses a database holding tables that is not this restore** unless the declaration sets
`restoreMayDiscard` (the operator's flag, as `pair_may_discard`). A `RESTORE` over an existing database fails in
ClickHouse anyway (`CANNOT_RESTORE_DATABASE`, a different definition), which is why the flag's path is a `DROP
DATABASE ... SYNC` first. Run: Layer 0 (`Test/ClickHouseBackupSpec.hs`: the drop-in, the quadlet, the script with
and without GCS, the pattern through `grep -E`, the job, the restore SQL, the readings and decisions, the
`gcloud storage cp` argv) and Layer 2 against `clickhouse-server:25.8` under rootless podman (`podman run` with
the three drop-ins and the directory, not the quadlet): the rendered script run three times as root of podman's
user namespace (`podman unshare sh SCRIPT`, standing for the job's root), two files kept; the database dropped,
`restore` up, row counts equal, check `Success`, a second pass applying nothing; another file over data written
since refused (count unchanged), then replaced with the flag; restores `AS` an absent and into an empty
database. Not run: the job and timer under systemd (`Systemd.Job` has its own Layer 2), `backupServerOp` as a
system quadlet, anything against GCS (shipping and fetching are Layer 0 only: no bucket reachable from the test
host), a restore fetched from GCS, `LocalClient`. Not covered: incremental backups (`base_backup`), and **`ON
CLUSTER`** (left for after the cluster nodes land: a cluster backup to a local disk writes on each host's own
disk, which wants its own design), a remote or password-protected administrator.

CDC from PostgreSQL into ClickHouse through PeerDB is two modules. `Nodes/Postgres/Logical.hs` is the source's
side, as the `postgres` OS user like the rest of `Nodes/Postgres.hs`: `logicalWalLevel` (`ALTER SYSTEM SET wal_level
= logical` + reload, checked on what the files say, falling back to the running value; the restart is
`restartClusterIfPending`'s, `inject` it after), `replicationRole` (`ALTER ROLE ... WITH REPLICATION` on a role
declared elsewhere, checked on `pg_roles`), `publication` (exactly the declared tables: `CREATE` through `\gexec`
when missing, then `SET TABLE`, then a `salmon-publication:` comment, one transaction; **an existing publication
without the comment is refused**, so salmon never takes over a hand-made one) and `logicalSlot` (`pgoutput`, in
one database; a slot of that name of another kind is refused). Load-bearing: `logicalWalLevel`'s `Ref` is
`alterSystemSet`'s for `wal_level` on that port, and `logicalSlot`'s is the physical `replicationSlot`'s (the slot
name, no port, as that node had it): the same effect sites, so a declaration that also uses
`primaryReplicationSetup` (which writes `replica`) gets a `Conflicting` rather than two nodes fighting each pass.
**Nothing in the module has a `down`**: a publication or slot dropped under a mirror breaks it, and PostgreSQL
will not start below `logical` while a logical slot exists. An unread slot keeps WAL: cap it with
`max_slot_wal_keep_size` (`defaultReplicationTuning` does). `Nodes/PeerDB.hs` speaks PeerDB's flow API (the
grpc-gateway JSON on `flow-api`'s 8113) with `http-client`, no child process: `peer` (Postgres source or
ClickHouse target; `POST /v1/peers/create` with `allow_update`, the password read from a file at `up` and only in
the request body; the check is `GET /v1/peers/info/NAME` compared on type/host/port/user/database/TLS switch,
404 is `Failure`) and `mirrorOp` (`POST /v1/mirrors/status` first; none: `POST /v1/flows/cdc/create`; one with the
declared peers and table mappings: nothing; other peers or tables, or `STATUS_FAILED`/`TERMINAT*`: **`up` throws
and changes nothing**: changing, resyncing or recreating a mirror is the operator's. `STATUS_PAUSED` reads
`Success`, salmon does not resume a pause; setup/snapshot states read `Unknown`). **A declared slot goes with no
initial snapshot**: PeerDB fails a snapshot on a slot it did not create (`irrecoverable_existing_slot`, the
mirror goes `STATUS_FAILED`, seen at `stable-v0.37.12`), so `mirrorProblems` refuses the pair before anything is
sent; such a mirror streams from the slot's creation and copies none of the rows already there. Requests use protobuf field
names, answers come in lowerCamelCase (seen at `stable-v0.37.12`). A peer's password is shown back as `********`,
so **a rotated password file is not noticed by the check** and reaches PeerDB only when the node is forced; PeerDB's
answers are cut of the password before they are thrown. Not covered: running PeerDB itself (catalog, Temporal,
object store, `flow-api`, workers: upstream's compose file is seven services, none in salmon yet; the caller's
`Track' Api` stands for it), a `flow-api` with a password or TLS, dropping anything. Run: Layer 0
(`Test/PeerDBSpec.hs`: the SQL, the bodies, the readings on answers copied from `stable-v0.37.12`), and Layer 2
opt-in with `SALMON_TEST_PEERDB=1` (`sandboxTests`): upstream's services at `stable-v0.37.12` started by
`podman run` on one network (not the UI, not the pgwire `peerdb-server`), a `postgres:17-alpine` source (its
`psql` reached through a `sudo` shim; the restart is `podman restart`, not `pg_ctlcluster`) and
`clickhouse-server:25.8` (run on the author's host, 76s with images cached). It runs: `logicalWalLevel` from
`replica` (check `Failure`, `up`, check `Success`, restart, running value `logical`); then one graph of the CDC
role (`Postgres.userPassFile` + `replicationRole`), the publication, a declared slot, the ClickHouse database,
user, grant and `READ ON S3`, both peers and two mirrors (one on PeerDB's own slot with a snapshot, one on the
declared slot without); every check `Success` after one pass; the snapshot rows in ClickHouse, then an insert and
an update through both mirrors; PeerDB active on the declared slot; a second pass applying nothing that has a
check; another table set on a mirror read `Failure` and refused by `up`; a slot-plus-snapshot mirror refused
without PeerDB being asked; a hand-made publication refused; `down` succeeding and leaving the mirrors running and
both publications in place. Peers name hosts by container address (podman's resolver timed out on a fresh
container once). Not run: `restartClusterIfPending` after `logicalWalLevel` (no `pg_ctlcluster` in the image), a
rotated peer password, a peer with TLS, a mirror that PeerDB itself fails while running. The role's `SELECT` on the
table and `CREATE` on the database (PeerDB's `_peerdb_internal` schema) are granted by hand there: no node declares
them yet.

`Nodes/ClickHouse/Migrations.hs` applies ClickHouse schema migrations: a directory's `.sql` files, ordered by file
name, each applied once and recorded in a ledger table `salmon_migrations` (`name`, `checksum`, `applied_at`;
`MergeTree ORDER BY name`) in a database the caller names (`default` always exists; another is a prerequisite the
caller passes in, e.g. `ClickHouse.database`). Planning is in the seed stage (`loadMigrationsDir`, pure
`planMigrations`): the SHA-256 of each file is computed there and carried in the `Migration` and in the node's
`notes`, so an edited file is a changed representative. One node per file, each `inject`ing the previous one, the
first the ledger node. **A recorded migration is never re-applied**: recorded with the planned checksum it is done
(check `Success`, `up` nothing); recorded with another checksum the check is a `Failure` naming both and **`up`
throws `MigrationChecksumMismatch` and sends nothing**; unrecorded, `up` re-hashes the file (an edit after `config`
throws `MigrationFileChanged`), sends it on `clickhouse-client --multiquery`'s stdin (`adminRun`), then inserts the
row. Two client calls, no transaction (ClickHouse has none for DDL): a file that fails part-way, or whose row was not
written, runs again in full next pass, so migrations must tolerate a rerun (`IF NOT EXISTS`). A missing ledger or
database reads as nothing applied (`UNKNOWN_TABLE`/`UNKNOWN_DATABASE`), any other error `Unknown`. Rows for files
not in the plan are ignored. This is stricter than the Postgres migrator (`SreBox.PostgresMigrations`), which records
nothing and re-runs every script each pass (no `check`). Cluster hook: `migrationsOnCluster` is a clause supplied by
the caller (``Just " ON CLUSTER `main`"``, what the cluster module's `onClusterClause` renders), added to the
ledger's `CREATE TABLE` and substituted for the token `{{on_cluster}}` in files (removed when `Nothing`); the
checksum is of the file as written. With a cluster the ledger is a local table on every member and rows are written
only on the server salmon talks to. Nothing renders differently for existing declarations (a new module). Run:
Layer 0 (`Test/ClickHouseMigrationsSpec.hs`: ordering and filtering, refused names, checksums against `sha256sum`,
the SQL with and without the clause, the ledger's readings, the graph's edges) and Layer 2 against
`clickhouse-server:25.8` under rootless podman (14s, image cached): the ledger in a missing database read as
pending, two files applied in order (one opening with a comment line, one statement with no trailing `;`), every
check `Success`, a second pass applying nothing, a third file applied alone, an applied file edited read `Failure`
and refused by `up` with nothing run. Not run here: a migration failing part-way, a `LocalClient`. The cluster
clause against a cluster and a `run up` through a binary were run by `salmon-toy-clickhouse` (below).

`salmon-toy-clickhouse` (`salmon-apps/src/ClickHouseToy.hs`, feature `34f7f5aa`) is the four ClickHouse modules
wired end to end, the counterpart of `salmon-toy-qemu-pg-ha` and `salmon-gcp-toy`. Two seeds. `up` declares a
podman network, three servers `PREFIX-1..3` each embedding a member of one Keeper ensemble, cluster `main` of **one
shard of three replicas** (so member 1 holds all the data and a backup of it is a backup of the cluster), the
quorum wait, each member's Keeper session and view of the cluster, database `toy` `ON CLUSTER`, the migrations of
a directory applied through member 1 with `migrationsOnCluster = Just (onClusterClause "main")` (two ship in
`salmon-apps/clickhouse-toy/migrations`), and `scheduledBackup` of `toy` on member 1 (`OnCalendar hourly` by
default; the pass that schedules it takes the first backup). `drill` is a fourth server `PREFIX-drill` on **no
network and in no cluster of the three**: its own one-member Keeper and a one-member cluster `drill` on
`localhost` (shard macro `01`, as `main`'s), binding the same backup directory; it `restore`s `toy` from one file
(by default the newest of this prefix, listed by `config` through `podman unshare ls`, since the directory is the
containers' user's), so a drill reads a backup without touching what it is a backup of, and the replicated tables
it recreates register in the drill's own Keeper. **Podman, not qemu**, and rootless: every container is a
**user-scope quadlet** (the modules' own quadlets, scope and unit directory amended, no `WantedBy`), the backup job
and timer are user-scope units. qemu guests on the shared host are slow, need the capabilities the pg toy asks
for and leak when a run is killed; three servers here start in seconds and leave nothing a `run down` and a
`podman unshare rm -rf ROOT` do not remove. Consequences of rootless: the data and backup directories belong to a
subordinate uid, so the plan keeps every local file (`planKeepLocal = Nothing`: pruning would be the user's `rm`
of files not theirs), and a stopped server's unit may be left `failed` (clear it with `systemctl --user
reset-failed`). Secrets: the cluster secret and interserver password are in `ROOT/secrets/cluster.env`, written
once by the toy's `inventSecrets` (random, mode `0600` before anything is in it, never rewritten: a new value is a
restart of every member), read only by podman; nothing in `help`, `notes`, argv or a rendered file holds them.
GCS shipping is off unless `--gcs-bucket`/`--gcs-project` are given (credentials gcloud's own or `--gcs-credentials
FILE`, the path only). To carry this, three changes in `salmon-ops`, none rendering differently: `serverOpIn` and
`backupServerOpIn` are `serverOp`/`backupServerOp` with the quadlet amended and further prerequisites of the
drop-ins (the env file and the network must exist before the quadlet file is written and its watched files read;
an `inject` on the result would have been beside the file, not before it); **`backupServerOp` did not write the
server's `serverDropIns`** (a backup-taking cluster member's quadlet bound a Keeper and a cluster drop-in nobody
wrote, and the container failed at start on the missing bind source: a defect, fixed); and the drop-ins node of
both was keyed by its shorthand alone, so **two servers in one graph were one node** and `Conflicting`: it is now
keyed `clickhouse-config-files` + the configuration directory (a changed `Ref` for an effect-free aggregate node, no
file or quadlet changes).

Demo (`t=$(cabal list-bin salmon-toy-clickhouse)`, run from the repository root):

```sh
$t config up --root $HOME/chtoy --migrations salmon-apps/clickhouse-toy/migrations | $t run up
podman exec -i chtoy-1 clickhouse-client --query "INSERT INTO toy.events (at, kind, value) SELECT now(), 'demo', number FROM numbers(1000)"
podman exec chtoy-3 clickhouse-client --query "SELECT count() FROM toy.events"   # 1000: replicated
systemctl --user start clickhouse-backup-chtoy.service                           # a backup now, as the timer would
$t config drill --root $HOME/chtoy | $t run up                                   # the newest backup, restored on chtoy-drill
podman exec chtoy-drill clickhouse-client --query "SELECT count() FROM toy.events"
$t config drill --root $HOME/chtoy | $t run down
$t config up --root $HOME/chtoy --migrations salmon-apps/clickhouse-toy/migrations | $t run down
podman unshare rm -rf $HOME/chtoy
```

Run: Layer 0 (`salmon-apps` `Test/ClickHouseToySpec.hs`: the directive's JSON, both graphs folded with no
conflict and the expected nodes, the members' drop-ins and secrets by reference, the clause, the shipped
migrations, the job's scope, the script with and without a bucket, the drill's isolation and guard, the newest
backup); and Layer 2 opt-in with `SALMON_TEST_CLICKHOUSE_TOY=1` (47s here, image cached), the same binary's graphs
in process on a prefix of its own against podman 4.9.3 and this user's systemd: `up`, a second pass restarting no
member (container start times equal), 1000 rows inserted on member 1 read on member 3, the ledger's two rows, the
job started by hand writing a second file, the drill restoring it (count and sum equal, the marker), a second drill
pass, both `down`s, no container left; whatever happens, a cleanup removes containers, network, unit files, failed
records and the root. The same steps were also run by hand through the binary. Not run: GCS shipping or a drill
from GCS (Layer 0 only), the timer firing on its own, a drill with `--may-discard` over a different `toy`, a member
stopped mid-way, a qemu variant (none written).

`Debian.Package.deb`/`debs` depend on an `aptIndex` node (same module), which is what makes them work on a
machine whose index was never refreshed (a fresh cloud image: `apt-get install` fails with "no installation
candidate" for some packages and not others). Its `check` is `Success` when the packages are already
installed (so a graph naming packages it has still runs as an ordinary user) or when `apt-cache policy`
reports a candidate for each (`interpretAptPolicy`: `Candidate: (none)` or no stanza is no candidate —
`apt-cache show` is not used, it succeeds for a name merely referred to); otherwise `up` runs `apt-get
update`. So on a machine with a usable index nothing is refreshed, and it is not a freshness guarantee.
Three things are load-bearing. A virtual name (`ssh-client`) or a typo never gets a candidate, so a refresh
*this process* ran within `aptIndexFreshFor` (1h) satisfies the check — otherwise `Upkeep` would re-run
`apt-get update` at its delay floor. Refreshes are serialised by a process-global `MVar` and the question is
re-asked under it, so many index nodes becoming ready at once under `serve` run one update;
`AptRepository`'s own update takes the same lock (`recordingAptIndexRefresh`), since a `deb` installed from
a repository depends on both nodes in no order. And
`batchPackages` collapses the wanted index nodes into one (`AptIndexFor` on `dynamics`), which the install
batch inherits as a dependency; on the way down they are left as declared, their `down` being nothing. A
harness that shims `apt-get`/`dpkg-query` into a sandbox must shim `apt-cache` too.

**What `run down` does to packages (feature `cb9ccf13`, escalation `202e9103` option B, 2026-12-13).** `deb` and
`debs` have a `down`: `apt-get remove -q PKG...` for what they install, so a `run down` (or `serve` retiring a
declaration) removes every package the graph declared, `Debian.OS` installers included: `Debian.systemctl` is a
`systemd` package node, `Debian.wg`/`ip`/`nft`/`sysctl` are `wireguard`/`iproute2`/`nftables`/`procps`,
`Debian.rsync`/`ssh` on the *commanding* machine for anything going through `Self`. The owner kept this: the
builtins do not change. What has stopped it so far is apt (as root, `remove` without `-y` asks, and the detached
stdin aborts the prompt; `systemd` is protected; as an ordinary user it fails on the lock), and the failed `down`
then blocks the teardown below it. **The rule:** a recipe whose packages are the machine's rather than its own wraps
its graph in `Debian.Package.packagesKept`, which makes every `deb` node's `down` a no-op (an `fmap`, so the whole
graph). Only `down` changes: refs, help, notes and `dynamics` do not, so an existing declaration can adopt it without
a changed representative (pinned in `Test.DebianPackageSpec` "packagesKept": same refs, `sameRepresentative` on
every node, the package node's `down` runs nothing, another node's still runs). It moved there from
`SreBox.TunnelEdge` (which keeps `Edge.packagesKept` as an alias, so the tunnel recipes are unchanged). Two limits:
it sees `deb` nodes only (`isPackageNode`: a `Package` on `dynamics`); a `debs` set carries none and keeps its
`down`. And it does nothing in a binary registering `batchPackages` (`salmon-migrator`): on the way down the rewrite
replaces the wrapped nodes with one `apt-get remove` batch built from the same `Package`s.
**Audit (2026-12-13, nothing changed):** no recipe in `salmon-ops-recipes` applies `packagesKept`, so each removes
on `run down` what it declares. Shared system packages among them: `MicroDNS` and `Postgrest` (`systemd` through
`Debian.systemctl`, plus `openssl`/`rsync`/`git-core`), `Initialize` (`passwd`, `coreutils`), `DNSRegistration`
(`curl`, `openssl`, `rsync`), `PostgresMigrations` (`rsync`, `openssl`), `PostgresInit` (`postgresql`,
`postgresql-client`, `postgresql-common`, `rsync`), `CabalBuilding` (`git-core`, `upx-ucl`, `libpq-dev`, `rsync`);
in `salmon-ops`, `Self` (`rsync`, `ssh-client` on the commanding machine). `WireGuardMesh.hostOp`, `WireGuardVpn`,
`TunnelSidecar` and `PgVectorDemo` take their binaries as arguments, so the caller decides: the only caller passing
`Debian.wg`/`ip`/`nft` is `SreBox.TunnelEdge`, which wraps (as do `TunnelHost`, `TunnelKitJoin` and
`TunnelTurnup.spokeOp`). In `salmon-apps`, `GcpToy` (`systemd`, `podman`, `ssh-client`), `PgVectorDemo`
(`systemd`), `PgBackup` (`bash`, `rsync`) and `Migrator` (`openssl`, under `batchPackages`) do not wrap. Which of
those should keep their packages is the owner's call; none was changed, since adopting the wrapper changes what
their `run down` does.

`Debian.AptRepository`: the suite is `FixedSuite`, `CodenameSuffixed suffix` or `CodenameInfixed prefix suffix`
(Google's `google-cloud-ops-agent-<codename>-2`), the codename read from `/etc/os-release` when the sources node
runs. The key is `repoKey :: SigningKey` (was `repoKeyFile`/`repoKeyFingerprint`, a breaking rename for anyone
building the record by hand; `pgdg`/`netbirdRepository` keep their signatures): `KeyFile path fingerprint`, as
before and rendering the same help/notes/paths (pinned in `AptRepositorySpec`), or `KeyBytes bytes (Maybe
fingerprint)`, written by the key node itself, installed as `.asc` when it starts with an armor header and `.gpg`
otherwise. The bytes are a *public* key, so their sha256 is in the key and index nodes' notes: a changed embedded key
is a changed representative. A declared fingerprint is checked by feeding the bytes to `gpg --show-keys` on stdin
(tried by hand with gpg 2.4 on an armored and a binary export; the node itself has not been run against `/etc/apt`).
Layer 0 only: suite resolution, destination extension, the notes and the digest.

Template databases: `Postgres.cloneDatabase` (a `CREATE DATABASE … TEMPLATE` node, whose
`Retention` says whether `down` drops it — `retainedClone` for an open PR's environment,
`disposableClone` for a test fixture or a merged PR) and
`SreBox.PostgresTemplate.template` (build, then lock with `IS_TEMPLATE`/`ALLOW_CONNECTIONS false`),
surfaced as `salmon-migrator config template …`. Two things about them are load-bearing. **The
template's build is an opaque nested walk inside its `up`**, not an ordinary dependency: a walk
applies dependencies before asking a dependant's check, so migrations as dependencies would run
against the locked template on every pass after the first. The check compares a fingerprint of the
inputs stamped in the database comment, and anything but a match is rebuilt *from nothing*, never
migrated in place. And **both can drop databases**, so each is marked in its comment
(`salmon-template:`/`salmon-clone:`) and every drop or adopt refuses an unmarked database: the name
is the caller's to choose and nothing else says who made it. `database`, `cloneDatabase` and
`template` share the `Ref` `"pg-db"` at `(port, name)`, because they are the same effect site (with the default
invoker's identity in the key since feature `063ed470`: `Postgres.cloneSiteRef`; see "Every admin node's `Ref` names
its identity" for the migration note).

**Templates and clones over a connection string** (projectz feature `e00866b3`, step 1 of
`specs/pg-patroni.md`'s phased plan): `SreBox.PostgresTemplate.remoteTemplate` and
`Remote.remoteCloneDatabase` (`remoteRetainedClone`/`remoteDisposableClone`), the local nodes through
a `Remote.Admin`. What is load-bearing:
- **The same SQL, guards and verdicts.** `prepare/lock/dropTemplateSql`, `cloneDatabaseSql`,
  `dropCloneSql`, `inspect*Sql`, `interpret*Row` are the local ones unchanged, so every drop and adopt
  is behind the same `salmon-template:`/`salmon-clone:` refusal, and the fingerprint is checked the
  same way. The build is still an opaque nested walk inside `up`, between prepare and lock.
- **Only the transport differs**: each batch goes through `Remote.upWith`/`psqlRemoteRun` (the admin
  password read at `up`/`check`, on stdin into `PGPASSWORD`, never argv/help/notes). An unreadable
  password file or an unrenderable member list fails `up` before any statement or build and makes
  the check `Unknown`.
- **Refs**: `Remote.databaseRef`, i.e. `pg-remote-db` at `(host, port, name)` (or the routed
  `siteText`), shared with `remoteDatabase` as the local three share `pg-db`. No cluster dependency.
  `help` appends `at SITE`; `notes` are `templateNotes`/`cloneNotes`, now top-level and used by the
  local nodes too with the same text (pinned).
- **Admin rights**: a superuser does everything; a `CREATEDB` admin builds, locks, clones and drops
  what it owns (run). The lock's `pg_terminate_backend` fails without `pg_signal_backend` if another
  role is still connected to the template (not run). The admin must not be connected to the database
  it drops (its conninfo's db is normally `postgres`). Through a routed admin a failover between
  prepare and lock fails the lock and the next pass starts over (reasoned, not run).
Run: Layer 0 in `Test.PostgresTemplateRemoteSpec` (help/notes/refs pinned, local ones pinned
unchanged; QuickCheck: refs follow site and name only, inputs show in notes, no secret in
help/notes/ref/argv even as a `password` option, one shared argv with no `env`, the marker guard
ahead of the drop/create for any name, the template verdict; unreadable password and empty routed
list fail `up` without walking the build). Layer 2 in the same module, run: `postgres:16-alpine`
over TCP only, `log_statement = all`; as the superuser build, skip, rebuild from nothing, clone,
refuse to replace/adopt/drop a hand-made database, retained down keeps data, disposable and template
down drop; as a `CREATEDB` admin build, clone and drop its own; neither password in the server log
or reports. Not run: a managed server, a routed admin against Patroni, PostgreSQL other than 16, the
`salmon-migrator config template` surface (still local only), Layer 3.

**`salmon-migrator config template|clone --conninfo STR --admin-password-file PATH`** (projectz feature
`21fa86ad`): the connection-string form of both commands, new `Spec` constructors `RemoteBuildTemplate`/`RemoteClone`
over `remoteTemplate`/`remoteCloneDatabase`. What is load-bearing:
- **Existing seeds print the same bytes.** Without `--conninfo` the parsers and `configure` take the old paths; the
  four directives (`template`, `migrate`, `clone`, `clone --retain`) are pinned byte for byte in
  `salmon-apps` `Test.MigratorSpec` from the binary before the change, and their `run tree`/`run dag` output was
  compared by hand, identical. `migrate` takes no `--conninfo`.
- **The string is parsed once, at `config`** (`Remote.adminFromConninfo`, keyword/value or `postgresql://` URI):
  `host`/`user` required, `port` 5432 and `dbname` = user by default (libpq's), the last of a repeated keyword, every
  other keyword kept as `admin_options` (public: argv). **Refused**: `password`, `sslpassword`, `passfile` (any case,
  also as URI query parameters), a password in a URI's user part, several hosts/ports (`routedAdmin` is not reachable
  from this CLI). The error text never quotes the string (a property in the spec feeds random secrets to six shapes).
  The admin password is a separate pre-provisioned file, read at `up`/`check` as by every `Remote` node.
- **The remote build mirrors the local one, over libpq**: the superuser migrations as the admin connected to the
  template database, then the owner role and extra users (`remoteUserPassFile`, passwords generated where the graph
  runs into the same files as locally), the database given to the owner (`ALTER DATABASE … OWNER TO`, no check: it
  is inside the nested build, which starts from nothing), then the owner migrations as the owner, **each file** after
  those (`PGMigrate.MigrateWith`, a new `MigrateStyle`: the migration walk with the caller's node per file). Every
  connection takes the admin's server and options. Files are read at `up` and sent on stdin **without**
  `ON_ERROR_STOP` (`Remote.psqlRemoteScriptRun`), as the local build's `psql -f FILE` (`adminScript`, `userScript`):
  a failing statement is reported on stderr, the rest of the file runs, psql exits 0 and the build goes on. Owner's
  decision (2026-12-19): a file behaves the same whichever way it is applied. A connection or authentication failure
  still fails the step; every statement salmon writes itself (roles, `OWNER TO`, the template's steps, clones) keeps
  `ON_ERROR_STOP` (`psqlRemoteRun`). Both argvs are pinned in `Test.MigratorSpec`.
- **Kept, by the owner's decision**: a password in the connection string is refused (the admin password comes only
  from `--admin-password-file`), and so are multi-host strings.
- The fingerprint is `fingerprintInputs`, unchanged: the site is not in it (it is in the `Ref`).
Run: Layer 0 and Layer 2 in `salmon-apps` `Test.MigratorSpec` (`postgres:16-alpine` over TCP, `log_statement=all`,
as the superuser `postgres`): build, locked and owned by the owner, check holds, a second pass evaluates nothing;
clone holds the superuser migration's extension, the owner's row, the owner owns the table, the extra user logs in
with its generated password; a changed migration rebuilds from nothing (new oid), a new clone sees it, an old one does
not; the changed file holds a failing statement before an `INSERT`, and the remote build carries on past it and
succeeds exactly as the local build's own argv (`psqlAdminRun`'s `AdminScript`, pointed at the container through
`PGHOST`) does on a scratch database: exit 0, the error on stderr, the `INSERT` applied in both; clones and template
go down; no password (admin or generated) in the server log or the reports. Not run: a
non-superuser admin (the `OWNER TO` needs the admin to be able to `SET ROLE` to the owner on PostgreSQL 16, which a
`CREATEROLE` admin is not by default), TLS options against a real server, a managed server, the shipped binary's
`run up` (its `debs` node wants `apt`; the test runs the same graph in-process with the tools not installed), Layer 3.

Roles (`Postgres.user`, `Postgres.userPassFile`, the `pg-user` node). **Its check compares the
declared password with the verifier in `pg_authid.rolpassword`** (`checkUserPassword`, the pure
reading in `interpretRoleAuthRow`): the declared password is run through the stored verifier's own
parameters (SCRAM-SHA-256 iterations and salt, or MD5 salted by the role name) and the results
compared. No login is attempted, so the answer does not depend on `pg_hba.conf` and leaves no failed
authentication in the server log. Before it, the node had no check (`Immaterial`): it re-ran its
`ALTER ROLE … PASSWORD` every pass, a drift or a rotation reported as a plain `Done`, and under
`serve` it parked. Now a satisfied role is skipped (the deliberate behaviour change for existing
callers), and a missing role, `NOLOGIN`, no password or another password is a `Failure` naming the
role and nothing else (no verifier, no key, no password: pinned by property in
`Test.PostgresUserSpec`). `Unknown`, so `up` runs as before, when the cluster cannot be asked, the
passfile cannot be read yet, the verifier's scheme is not one of those two, the iteration count is
above 1,000,000, or the password is not pure ASCII under SCRAM (PostgreSQL SASLpreps such a password
first; that normalization is not reimplemented). PBKDF2 is computed here over `cryptohash-sha256`'s
HMAC; the encoders are pinned against vectors from Python's `hashlib` and, at Layer 2, against
PostgreSQL 15's own verifiers (create, drift by hand, rotation, `NOLOGIN`, MD5) in a podman
container. The role is matched by exact name as `CreateUser`'s own existence guard is, so a name with
upper case (which `CreateUser` leaves unquoted and PostgreSQL folds) is never found and `up` runs
every pass, as before. `ref`, `help` and `notes` are unchanged. Not done: a `Supervision` policy
(e.g. `RestForOne` so a migration or bouncer is bounced when a password is corrected) now that
there is a check to drive it; `CreateReplicationUser`'s node has no such check yet.

**The password is not in argv.** `pg-user` and `pg-replication-user` used to run `psql -c "… ALTER
ROLE … PASSWORD '…'"`, i.e. the password in argv (readable by every local user in `/proc` while
psql runs, and printed by `Binary.CommandStart`). Their SQL now goes on psql's stdin
(`psqlAdminStdin`; argv is `runuser -u postgres -- psql -p PORT -X -q -v ON_ERROR_STOP=1 -v
VERBOSITY=terse -f -`, `sudo -u postgres` before feature `f5e260b9`): `-X` so a `.psqlrc` cannot turn on `ECHO` and copy the statement into the
captured output (and so into `CommandFailed`), `VERBOSITY=terse` so an error does not quote the
`LINE 1:` it failed on, `ON_ERROR_STOP` because a script read from stdin otherwise exits 0 after an
error. The password is now a `quoteLiteral` (it was spliced between bare quotes, so a `'` in it broke
the statement and put the rest of the password in the syntax error). The check never had it in argv
(it sends the role name only). The SQL is otherwise the same and `ref`/`help`/`notes` are unchanged.
For `Postgres.user`/`replicationUser` the stdin bytes are built from the in-memory `Password` the
declaration already holds; `userPassFile` still reads the file at `up` time. Run: Layer 0 in
`Test.PostgresUserSpec` (argv by property, stdin, and a run through a recording stand-in whose
argv, reports and `CommandFailed` text are checked for the password) and Layer 2 there against
PostgreSQL 15 in podman (the existing lifecycle, plus a password with a quote and a backslash, a
failing statement failing `up`, and the replication role's attributes and password). Not run: Layer
3.

**The role SQL carries a verifier, not the password** (feature b02ecc0b). With `log_statement =
ddl|all` the server logged `ALTER ROLE … PASSWORD '<plaintext>'`. For a pure-ASCII password
`psqlAdminStdin` now computes the verifier client-side, as psql's `\password` does: the script reads
`password_encryption` with `\gset` and `\if`s between an MD5 verifier (`md5` or `on`) and a
SCRAM-SHA-256 one (4096 iterations, a 16-byte salt from `crypton`'s `getRandomBytes`, drawn at every
`up`), so the scheme stored is the one the server would have chosen. That randomness is why
`user`/`replicationUser` use `Binary.withBinaryStdinAtUp` (same dependency on the binary as
`withBinaryStdin`, stdin made at `up`); `psqlAdminStdinSalted` is the pure form. The verifiers are
the same `scramVerifier`/`md5Verifier` the drift check (`checkUserPassword`) recomputes, so it reads
what `up` stores. What is still logged under `log_statement`: the verifier (an MD5 one is enough to
log in with the `md5` method; a SCRAM one is not, but can be attacked offline). **Still plaintext**:
a password with a non-ASCII character (PostgreSQL SASLpreps it before deriving the SCRAM keys, not
reimplemented here), so a server logging DDL logs it. Needs psql 10+ (`\if`); a 9.x psql fails `up`.
`ref`/`help`/`notes` unchanged. Run: Layer 0 (stdin by property never holds an ASCII password and
holds both verifiers; the exact script; fresh salt per call; the run through a recording stand-in)
and Layer 2 against PostgreSQL 15 in podman (a client logs in over TCP with the verifier salmon
computed; with `log_statement = all` the log holds `PASSWORD 'SCRAM-SHA-256$4096:…` and not the
password; under `password_encryption = md5` the stored verifier is the MD5 one and the check reads
it). Not run: Layer 3, a PostgreSQL < 14 server, a PostgreSQL 16+ `scram_iterations` other than 4096
(salmon always sends 4096).

**`pg-script` no longer puts the password in argv** (`psqlUserRun`, used by `userScript` and
`userScriptInMemoryPass`). It used to run `psql postgresql://user:password@host:port/db -f
SCRIPT`. It now runs `bash -c "IFS= read -r -d '' PGPASSWORD || true; export PGPASSWORD; exec psql
\"$@\" </dev/null" psql postgresql://user@host:port/db -f SCRIPT` with the password's bytes on
bash's stdin (`passwordStdin`): the password is in psql's environment only (readable by the same
user and root), and in no argv and no `CreateProcess` (whose `env` a `CommandStart` report shows,
which is why `PGPASSWORD` is not set there). Not a PGPASSFILE: `.pgpass` is line-based and strips a
trailing newline, and the passwords `pgPassword` makes (`openssl rand -hex`) end with one, which
the role's password (set by `userPassFile` from the same file) keeps; `read -d ''` keeps it, as the
URL did. Behaviour otherwise unchanged (libpq takes `PGPASSWORD` exactly as it took the URL's
password; psql's stdin was an empty pipe and is now `/dev/null`); needs `bash` on the target. The
URL's other parts are still not percent-encoded. `ref`/`help`/`notes` unchanged. Run: Layer 0
(argv by property, the exact argv, no `env`, a run through a stand-in `psql` on a per-process `PATH`
that sees `PGPASSWORD` byte for byte including a trailing newline, with reports and `CommandFailed`
free of it) and Layer 2 (the host's `psql` through the container's published port: a `userScript`
whose password file ends with a newline runs its script; a wrong password fails `up`; no password
in the server log).

**Connection-string admin nodes** (`Nodes/Postgres/Remote.hs`, projectz feature `10cd9dc3`, step 1 of
`specs/pg-patroni.md` "Reaching the leader"): `remoteDatabase`, `remoteUser`/`remoteUserPassFile`,
`remoteGroup`, `remoteGroupMember`, `remoteGrant`, reaching PostgreSQL through libpq as a named admin
role (`Remote.Admin`: a `ConnString FilePath` whose path is the admin's pre-provisioned password
file, plus extra libpq keywords such as `sslmode`) instead of `sudo -u postgres psql -p PORT`. A new
module rather than a widening of `Postgres.hs`, so the local nodes render exactly as before. What is
load-bearing:
- **One argv for every statement, no secret in it.** `bash -c "IFS= read -r -d '' PGPASSWORD ||
  true; export PGPASSWORD; exec psql \"$@\"" psql -X -w -q -v ON_ERROR_STOP=1 -v VERBOSITY=terse -d
  CONNINFO -f -`; stdin is the admin password, a NUL, then the SQL. bash's `read` takes a pipe byte
  by byte, so psql reads exactly the script. The admin password is read at `up`/`check` time, never
  at graph build. The role SQL carries a verifier as the local `pg-user`'s does (same `\gset`/`\if`
  on `password_encryption`, same non-ASCII plaintext exception).
- **Keyword/value conninfo**, every value single-quoted with `\`/`'` escaped, the declared host,
  port, user and dbname last (libpq keeps the last of a repeated keyword, so an option cannot
  redirect); a `password` option is dropped (argv is public).
- **Identifiers are quoted** (`quoteIdent`), unlike the local nodes: an upper-case or quoted name is
  created as written and the checks (exact-name lookups) find it. Lower-case names behave as locally.
- **Every node has a check** (the local `database`/`group`/`grant` have none): `pg_database`,
  `pg_roles`, `pg_auth_members`, the database's ACL through `aclexplode` for the grantee by name
  (not `has_database_privilege`, which counts `PUBLIC`'s default `CONNECT`), and for a login role the
  local `interpretRoleAuthRow` over `pg_authid`. `CREATE DATABASE` is check-then-act inside psql
  (`SELECT … WHERE NOT EXISTS … \gexec`). An unreachable server, a refused login or an unreadable
  admin password file is `Unknown`.
- **Refs are new kinds keyed by the site**: `pg-remote-db`/`-user`/`-group` on `(host, port, name)`,
  `pg-remote-member` on `(host, port, group, member)`, `pg-remote-grant` on `(host, port, db,
  role)`. A local and a remote declaration of the same database are two nodes even when they reach
  the same cluster; the same cluster named by two hosts (VIP, HAProxy) is two sites too.
- **Managed servers** (an admin with `CREATEDB CREATEROLE`, not a superuser, as Cloud SQL's): the
  role check cannot read `pg_authid` and is `Unknown`, so `up` re-sets the same password each pass;
  the other four converge and are skipped.
- Nothing is dropped by these five (`down` is nothing); templates and clones over a conninfo are
  below ("Templates and clones over a connection string"). Not done: a `Supervision` policy, cards, a TLS client-certificate admin with no password (the password file is
  required).
Run: Layer 0 in `Test.PostgresRemoteSpec` (the exact argv and conninfo; a reimplemented libpq
conninfo parser reading back host/port/user/dbname by property for names with quotes, backslashes,
spaces and `$`; a dropped `password` option; options not overriding the site; stdin framing; a run
through a stand-in `psql` seeing `PGPASSWORD` byte for byte and the script alone on stdin, reports
and `CommandFailed` free of both; the exact SQL; quoted identifiers and literals read back by a reimplemented PostgreSQL lexer (value and an empty rest, by property; the first oracle undid a `''` doubling `quoteIdent` never does and failed on any name holding `''`, a test bug, bug e9dc3168, now a fixed case whose rendered `CREATE ROLE` was also run against `postgres:16-alpine`); the role script never holding an ASCII password and
holding verifiers the check accepts, by property; the grant reading by property; help/refs/notes;
the local `database` unchanged). Layer 2 in the same module, run: `postgres:16-alpine` in podman,
published on a free host port and reached only by the host's psql (18) over TCP, with
`log_statement = all`. As the superuser (admin password with a quote and a backslash): a database
named `Odd'Db`, a group, a login role from a password file ending in a newline, its membership and a
grant; every check fails before and holds after one walk, a second walk evaluates no node, the role
logs in over TCP to `Odd'Db` and is a member; a password changed by hand is seen and put back; a
wrong admin password fails `up` and makes a check `Unknown`; the server log holds the SCRAM verifier
and neither password. As a `CREATEDB CREATEROLE` admin: the same shape converges, the role check is
`Unknown` and a second walk evaluates only that node. Not run: Cloud SQL or any managed server,
HAProxy/VIP routing to a Patroni leader, `sslmode`/TLS options, PostgreSQL other than 16, Layer 3.

**Routing to the leader with libpq multi-host strings** (`Nodes/Postgres/MultiHost.hs`, the
`admin_routing` of `Remote.Admin`, `PgBouncer.leaderUpstream`; projectz feature `02c7b43b`,
`specs/pg-patroni.md` "Routing to the leader" option 1). A `MultiHost` is every member (`Server`s,
in the order libpq tries them) plus a `target_session_attrs`; `leader` is `read-write`. Nothing names
a primary: after a failover the same text reaches the new leader at the next connect. What is
load-bearing:
- **Opt-in, nothing existing renders differently.** `Remote.admin` sets `admin_routing = Nothing`,
  and such an admin's conninfo, `help` and refs are what they were (pinned in
  `Test.PostgresMultiHostSpec`, besides the existing `PostgresRemoteSpec` pins). `Admin`'s JSON
  omits a `Nothing` routing (`omitNothingFields`), so an old directive reads and an unrouted admin
  writes the same keys. `Postgres.connstring`/`connstringWithoutPassword` and `PgBouncer.renderIni`
  are untouched and now pinned byte for byte.
- **A routed admin** (`routedAdmin`) replaces the connection string's server (no longer used) with
  `host='a,b,c' port='p1,p2,p3' target_session_attrs='…'`, after the options, so an option cannot
  redirect it. Its nodes are keyed by `siteText` (`a:5432,b:5432 (read-write)`) instead of
  `(host, port)`: the routed endpoint is another effect site than any one member, as a VIP already is.
  A list that cannot be rendered (`multiHostProblems`: no member, an empty host, a host with `,`,
  whitespace or URL structure, a port outside 1..65535, a member twice) makes `up` throw and every
  check `Unknown` without running psql.
- **The URL form** (`multiHostConnstring`, `…WithoutPassword`) percent-encodes user, password and
  database (the single-server `connstring` does not, and is left so) and brackets IPv6 hosts. It
  holds the password: for a file written at `up`, never for `help`/`notes`/argv. No recipe uses it yet.
- **PgBouncer cannot do this.** PgBouncer 1.24.1 (Debian trixie, checked in a container) takes
  `host=a,b` but round-robins over it with no role check, and refuses `target_session_attrs`
  ("unrecognized connection parameter"; the ini then fails to load). So a member list in an
  `UpstreamDb` would send writes to replicas. `leaderUpstream host listener db` builds the upstream
  from a HAProxy listener and refuses any but a `/primary` one: the ini is the same text across a
  failover, so the bouncer is not restarted. Nothing refuses a comma in a hand-built `UpstreamDb`.
- libpq routes at connect time only: a session already open on a demoted leader stays there.
Run: Layer 0 in `Test.PostgresMultiHostSpec` (exact keyword/value, URL and site renders; target
spellings; QuickCheck: percent-encoding decodes back, no password in the password-less URL,
member order kept, JSON round-trip, generated members have no problem and a separator or URL
character is refused, libpq's reading of a routed conninfo gives the declared hosts/ports/target
whatever the options say, refs depend on the members and target only; refs and help of all five
routed nodes; a bad list fails `up` and checks `Unknown`; `leaderUpstream` accepts only `Primary`;
the pins above). Layer 2 in the same module: two `postgres:16-alpine` containers, the first listed
set `default_transaction_read_only=on` by `ALTER SYSTEM` (which `read-write` refuses as it refuses a
standby); a routed `remoteDatabase` is missing, then created on the writable one only; after the two
swap roles by `ALTER SYSTEM` and a reload, a second database lands on the other, the declaration
unchanged. **Not run:** a real Patroni failover through it (Layer 3, the T2/T6 scenarios), a
bouncer behind HAProxy, a server in recovery (rather than read-only by default), `prefer-standby`
or the other targets against a server, the URL form with any client.

Streaming replication (`primaryReplicationSetup`/`standbyReplicationSetup`, and the switchover
recipe sketched in `specs/pg-switchover.md` on top of them). **`standbyReplicationSetup` is the
one builtin in the tree whose `up` runs `rm -rf` on somebody's data**, so what guards it is the
point: the *system identifier*, read from the primary over a physical replication connection
(`IDENTIFY_SYSTEM`, which is `replication=true` — `replication=database` is the logical kind and
`pg_hba.conf` matches it against the database name, so the replication role's own line refuses
it) and locally from `pg_controldata`. Same identifier means the directory already belongs to
that cluster, promoted or not, and is left alone; a different one is cloned over only if that
cluster is pristine (nothing in `base/` at or above OID 16384) and otherwise refused. The guard
it replaced was `standby.signal`'s presence, which *promotion deletes* — so a promoted standby
read as "never cloned" and the next `run up` deleted the machine that had just become the
primary. `defaultReplicationTuning` turns on `wal_log_hints` (without it, or checksums,
`pg_rewind` can never rejoin an old primary, and it is restart-only so it has to be set before
there is data to lose) and caps `max_slot_wal_keep_size` (an uncapped slot lets a standby that
stays down fill the *primary's* disk). `startCluster`/`stopCluster` check `pg_lsclusters` rather
than running commands that exit non-zero when there is nothing to do, and
`restartClusterIfPending` — what `primaryReplicationSetup` uses — checks
`pg_settings.pending_restart`, the same "the file changed, the running thing is stale" shape as
systemd's `NeedDaemonReload`. `restartCluster` and `promoteCluster` stay unconditional: a
restart is not a state, and "not in recovery" is a fact about a *pair* of machines that one of
them cannot answer alone.

`Salmon.Builtin.Nodes.PgTurret` (in `salmon-ops-recipes-experimental`, used by no recipe) makes one
cluster ship its log lines through the `pg_turret` extension: `pgTurret` is the artifact's files
(`pg-turret-file`, compared byte for byte), then `preloadLibrary`, then `restartClusterIfPending`,
then `pg-turret-settings`, then `Postgres.extension` for the databases of `turretFunctionsIn`
(empty by default: the SQL objects are counters, the hook comes from the preloaded library). It
takes a pre-built artifact as three paths and does not build one. Load-bearing:
- **Every setting name is copied from the extension's `src/lib.rs` at commit `5c7407af`**
  (`upstreamNames` in `Test/PgTurretSpec.hs` is that list, written by hand), with the ranges it
  registers (`problems`). The extension is single-maintainer and unversioned: re-read that file
  before trusting any name against a newer build.
- `preloadLibrary` (now `Postgres.preloadLibrary` in `salmon-ops`, with its pure parts: it moved
  when `PgTextSearch` needed the same node, `PgTurret` re-exports it, and its `ref`/`help`/`notes`
  are pinned in `Test/PgTextSearchSpec.hs`) is a read-modify-write of `shared_preload_libraries`
  (`ALTER SYSTEM SET` replaces the whole value). **An emptied list is `ALTER SYSTEM RESET`, not
  `= ''`**: PostgreSQL 17 writes `= ''` as `'""'`, a list of one library with an empty name, and
  does not start at its next restart (`FATAL: could not access file ""`). That is what the node's
  `down` rendered until the `pg_textsearch` Layer 2 test restarted a cluster after a teardown; the
  "empty round trip" below had read the value back and never restarted on it. A `RESET` drops
  `ALTER SYSTEM`'s entry, so a value in `postgresql.conf` itself applies again. Its failures are
  now `PostgresError`, not `PgTurretError`. It reads the list from `pg_file_settings`, not from the running
  server, because a library another node added and that still waits for its restart is only in
  the files; it does not filter on `error IS NULL`, because that column is how
  `pg_file_settings` marks exactly those entries. It ends with `pg_reload_conf()`: **without a
  reload `pg_settings.pending_restart` stays false** and `restartClusterIfPending` would see
  nothing to do (observed on a stock PostgreSQL 16; `primaryReplicationSetup` sets restart-only
  settings with no reload before the same check, which is worth a look and was not looked at
  here). Two `preloadLibrary` nodes need an edge between them, and an `alterSystemSet` of the
  same parameter undoes it every pass.
- The settings come **after** the restart: a server without the library loaded answers
  `unrecognized configuration parameter` to `ALTER SYSTEM SET pg_turret.*` (observed on 16). For
  the same reason `down` skips the reset when the library is not in the running list.
- All `pg_turret.*` settings are `sighup`, so the settings node reloads and never restarts.
  `num_workers` is the exception in effect: the extension reads it once at load, PostgreSQL does
  not flag it `pending_restart`, and this node does not restart for it.
- Credentials (`http.api_key`, `kafka.api_key`, `kafka.api_secret`) are `SecretFile` paths read at
  `up`/`check`. The batch goes to `psql` on stdin, not through `Binary`'s tracked commands (their
  reports and `CommandFailed` carry the output); the failure text is `psql`'s stderr after `scrub`.
  The `check` query holds names only and the comparison is done in-process; a credential that
  differs is named by setting and path. The batch first turns off `log_statement`,
  `log_min_error_statement`, `log_min_duration_statement` and `pg_stat_statements.track_utility`
  for its session.
- **What that does not cover, and cannot while the extension takes credentials as settings**:
  the settings are not superuser-only (any role can `SHOW pg_turret.http.api_key`), they sit in
  `postgresql.auto.conf`, and on reload the postmaster logs `parameter "..." changed to "..."`
  with the new value (observed), into the log this extension ships.
- Left out on purpose: the Sentry adapter (its settings are registered but the worker reads a
  JSON file written by a SQL function instead, by reading the source), any recipe wiring, Patroni
  (where `shared_preload_libraries` belongs to the cluster-wide config), a build recipe.
- `defaultFilter` excludes `^pg_turret: `, the worker's own failure lines, which the hook would
  otherwise capture and send on the next poll. By reading the source, the filter state is set in
  the worker's process only, so it may not apply to ordinary backends' lines at all.

Run: Layer 0 (`cabal test --project-file=cabal.perso.project salmon-ops-recipes-experimental`),
and the rendered statements fed by hand to a stock `postgres:16-alpine` container **without the
extension**: the list read/merge/empty round trip, `pending_restart` with and without a reload,
the refusal of unknown `pg_turret.*` names, the session settings keeping a statement out of the
server log under `log_statement=all`, the JSON the check reads. **Never run**: anything with
`pg_turret` loaded (no artifact was built; the upstream repository ships a binary for 18 that was
not executed), so `up` as a whole, the settings round trip through a real `pg_turret.*` name,
`CREATE EXTENSION`, the restart step, `down`, the self-logging loop and its exclusion, and the
Debian paths and `sudo -u postgres` plumbing of this node are untested. No Layer 2 test exists.
(`preloadLibrary` and `restartClusterIfPending` have since been run for real, by `PgTextSearch`'s
Layer 2 test below. After the move the package was rebuilt and its suite re-run with an ad hoc
project file, since `cabal.perso.project` is not tracked.)

`Salmon.Builtin.Nodes.PgTextSearch` (in `salmon-ops`, used by no recipe) makes one cluster able to
build and use `bm25` indexes with Timescale's `pg_textsearch`. `pgTextSearch` is, in order:
`pg-textsearch-version-gate` → `pg-textsearch-files` → `Postgres.preloadLibrary` → the restart →
`pg-textsearch-loaded` → `pg-textsearch-settings` (only if a setting is declared) and one
`Postgres.extension` per database. Everything below was read off release **v1.5.1** (2026-10);
re-read upstream before trusting it against a later one. Load-bearing:
- **A release zip is not a tree of files**: it holds one entry, a Debian package
  (`pg-textsearch-postgresql-<major>_<version>-1_<arch>.deb`), whose content is the `.so` under
  `usr/lib/postgresql/<major>/lib` and the control file and scripts under
  `usr/share/postgresql/<major>/extension`. `releaseFiles` verifies the zip against the pinned
  sha256 (a public artifact's digest, shown in the notes: not a secret), refuses a zip holding
  anything but that one package for the declared major, version and this machine's architecture,
  unpacks it in a temporary directory with `dpkg-deb -x` (**no `dpkg -i`**: nothing is registered
  and no maintainer script runs; the package `Depends` on `postgresql-<major>` or TimescaleDB's)
  and copies the files into `pg_config --pkglibdir` and `--sharedir/extension`, each by rename.
  `planInstall` refuses a package holding any file it has no place for, on purpose: a later
  release shipping something more should be read by a person before root copies it.
- `ptsPgConfig` is the server's own `pg_config` (`debianPgConfig`), not the one on `PATH`, which on
  Debian comes with `libpq-dev` and may be of another major. It is also the files node's `Ref`.
- The files node's `check` reads the installed control file's `default_version` and looks for the
  library and that version's script: no zip, no hash, no server, so it answers on a standby and
  after the zip is gone. It does **not** see a library rebuilt under the same version.
- Files the Debian package of that name owns (`/var/lib/dpkg/info/pg-textsearch-postgresql-N.list`)
  are neither replaced nor removed. Otherwise `down` removes `pg_textsearch.so`,
  `pg_textsearch.control` and `pg_textsearch--*.sql` whoever put them there (a `make install`
  included): there is no proof of authorship beyond the names.
- The gate is a floor **and a ceiling** (17 and 18), and also refuses a supported server that is
  not of the declared major; `Postgres.extension` only has a floor. An unreachable server is
  `Unknown` for `check` and a throw for `up`.
- **The restart is declared, with no default** (`Restart`): `RestartWhenPending cluster` is
  `restartClusterIfPending`, a real restart of the whole cluster; `RestartLeftToOperator` declares
  no restart node, and `pg-textsearch-loaded` then throws until somebody has restarted. The files
  come before the preload entry and the entry before any restart, because a server asked to
  preload a library it cannot find does not start.
- `pg-textsearch-loaded` asks the running server for `pg_textsearch.library_version` (the control
  file's `default_version`, compiled into the library). It is the only thing that notices a
  release replaced under a running server: PostgreSQL does not report that as `pending_restart`,
  so **an upgrade is never restarted for**, under either `Restart`.
- The ten settings are the README's table, checked against `src/mod.c`; sizes are written with
  their unit and compared, without it, to `pg_settings.setting`. None is restart-only at v1.5.1
  (`memory_limit` is `sighup`, three are `user`, the rest `superuser`), but the node reads
  `pg_settings.context` and `pending_restart` instead of keeping that list, and its `up` reads
  the values back and throws if one is not in effect. `user`/`superuser` settings can also be set
  per role or database, which this node neither does nor looks at.
- Left out on purpose: BM25 indexes (schema: migrations), managed background compaction
  (`pg_durable`), a build from source, any transport for the zip, and Patroni, where
  `shared_preload_libraries` belongs to the cluster-wide configuration and `preloadLibrary`
  would fight it. On a pair, declare it on each member with no database on the standby; whether
  a standby without the library can replay `bm25` WAL was not tried.

Run: Layer 0 and QuickCheck properties (`Test/PgTextSearchSpec.hs`); Layer 1, `releaseFiles` for
real on a package built in the test with `dpkg-deb` and a stand-in `pg_config` (install, digest
and version refusals, upgrade, `down`); and Layer 2, **once by hand on 2026-10-11**, in a
`debian:trixie` container with PostgreSQL 17 and upstream's `pg-textsearch-v1.5.1-pg17-amd64.zip`:
`up` twice (one restart, then none, every check satisfied), the settings and their contexts, a
`bm25` index ranking two documents, `down` refused while the index exists and clean after, and a
restart on what `down` left. The Layer 2 test needs `SALMON_TEST_PG_TEXTSEARCH_ZIP` and is
skipped without it, so **no default run executes it**. In it the files are copied by the node
into a temporary directory and from there into the container by the test (`podman cp`): the
node's own write under `/usr/lib/postgresql` as root was never run. **Never run**: PostgreSQL 18,
arm64, `RestartLeftToOperator` against a server, `ptsUpgrade` (`ALTER EXTENSION UPDATE`), an
upgrade of a loaded library, the dpkg-owned refusal, a standby, a setting that is restart-only
(none exists upstream), and anything under `serve`.

`Salmon.Builtin.Nodes.ClipCpp` (in `salmon-ops`, used by no recipe) is clip.cpp for a
`vector(N)` column that holds text and images together: `clipBuild` (a pinned commit, compiled),
`clipModel` (`LlamaServer.ggufModel` under its own kind), and `clipCpp` on top, whose check
embeds a fixed string and an image and compares both lengths with the declared dimension. There
is no server; `embed` is what a loader calls, one process per input. Load-bearing, all **read
from the upstream sources at `knownCommit` and not run**:
- The binary is `extract`. It has no `--version`, so the build's check is a stamp (commit,
  remote, options) written after a successful build; a different stamp removes the build
  directory first.
- `extract` writes `.npy` files into **its current directory** and **exits 0 when it could not
  read an input**. `embed` runs it in a fresh directory with one input and wants the one file;
  the exit code alone proves nothing.
- The vectors are not normalised, and since June 2025 the image preprocessing is bicubic with a
  centre crop (the README still says linear). Vectors from another commit or another tool are
  not comparable, which is why the commit must be a full object id (`validCommit`).
- The submodules are fetched whole on purpose (a shallow one may not hold the recorded commit).
- The text to embed is on the command line, hence public.
- `laionViTB32` carries the sha256 the model hub lists; the file was never downloaded.

Run: Layer 0 (`Test/ClipCppSpec.hs`: arguments, stamp, the `.npy` parser on a **hand-written**
fixture, graph shape) and `embed`/`clipCheck` against a shell stub of `extract`. **Never run**:
the `git` and `cmake` steps, any real `extract` (so its flags, its file names and its file
format as this module reads them), any model, the 512 dimensions of ViT-B/32, `debianTools` on
a real machine, `down`. No Layer 2 test exists.

`SreBox.PgVectorDemo` (in `salmon-ops-recipes`; binary `salmon-pgvector-demo` in `salmon-apps`)
is the demo on top of `PgVector` and the two embedders: walk a directory, embed each file,
upsert the vectors, search by cosine distance. Graph: `pgvector` (and the caller's database and
package source) ← `schema` ← `indexDirectory` → the embedder's node. Load-bearing:
- **The width is typed once**: `schema` takes the embedder's `embDimension`, and its `up` refuses
  (a `DO` block, before any `CREATE`) a table whose `embedding` has another width; the remedy is
  another `--table`, not an `ALTER`. Above 2000 dimensions there is no `hnsw` index. It is a node
  with a `check` rather than a `SreBox.PostgresMigrations` file because the file-based migration
  reader has nowhere to take the width from.
- **Rows record their embedder** (`embName`: tool, model sha256 prefix, clip commit). A row from
  another embedder is pending, and `search` reads only this embedder's rows: vectors of two
  models are not comparable. A changed `embName` re-embeds everything.
- **Idempotent by `(path, content_hash, embedder)`**; `path` (relative to the directory) is the
  primary key and the write is an upsert. `check` walks and hashes every file, so it is O(size
  of the directory) per pass.
- **Nothing is deleted**: rows of removed files are counted (`StaleRows`), and neither `down`
  drops a row or the table.
- **The walk** (`classify`/`walk`): recursive, sorted, hidden names and symlinks skipped (not
  followed), kind by extension, whole files under a cap (64 KiB text, 10 MiB images), no
  chunking; every skip is reported with its reason.
- SQL goes to `sudo -u postgres psql` on **stdin** (a vector literal is too long for `-c`); paths
  and the embedder name are public, contents are not, except that `clipEmbedder` puts a text
  file on `extract`'s argv (that module's own caveat).
- `hashEmbedder` is a sha256 stand-in with no meaning, so the whole path runs with no model.
  `llamaEmbedder` uses the new `LlamaServer.llamaEmbed` (body and key to `curl` on stdin,
  width checked); the binary runs the server as `llamaServerSystemd`.

Run: Layer 0 (`Test/PgVectorDemoSpec.hs`: classify, walk on a temp directory, the SQL, the
verdicts, pending/stale, hit parsing, the stand-in) and `llamaEmbed` against
`LlamaServerSpec`'s fake server over real `curl`. Layer 2, **run once on 2026-10-17**
(`sandboxTests`, in the `heavy` group): `debian:trixie` with PostgreSQL 17 and Debian's
`postgresql-17-pgvector`, `sudo` shimmed, the stand-in embedder: extension, schema, three files
indexed, a second `up` embeds nothing, a changed file alone is re-embedded, another width is
seen by the schema check, a file's own content and an image find themselves first, `down`
leaves the rows. That test builds the graph from `Postgres.extension` rather than `pgVectorDemo`,
so the package node and the binary's database/cluster wiring were **not** run. **Never run**:
`llamaEmbedder`/`clipEmbedder` with any real model, the `salmon-pgvector-demo` binary beyond
`config` and `run tree`, `search` from the binary, the PGDG source, anything under `serve`.

`SreBox.PostgresPair` is the pair above that cluster pair: two machines, one declared primary,
and `pairRole` — a node that *states where the primary is* rather than an action that moves it.
Its `check` asks both machines and every bouncer; its `up` takes steps until the declaration
holds, both over ssh from a **controlling** machine (never a member: the member that dies may be
the one running it). A pair is three kinds of node (`pairOp`): `member`, which makes a machine
able to be *either* half and says nothing about which — so a switchover edits one declaration,
the role node's — `bouncerSetup`, and the role node on top. `salmon-pgpair` is the binary,
`salmon-toy-qemu-pg-ha` the demo, `resources/postgres-pair.md` the guide, `specs/pg-switchover.md` the
argument. What follows is the list of things that are load-bearing; each was a defect first.

- **Nothing decides a machine is dead.** Salmon has no consensus, so a failover needs the
  operator to name, in `pair_may_discard`, the side whose un-replicated writes may go; without it
  the node refuses, and the same field is what allows one of two primaries to be rewound onto the
  other. A *crashed* peer is in that category for a reason worth knowing: `pg_controldata`'s
  checkpoint location is the end of the WAL only for a cluster that shut down cleanly (the last
  record is then a shutdown checkpoint), so for a crashed one "the standby has reached its
  checkpoint" reads as "the standby has everything" precisely when it is least likely to be true
  — hence `o_clean`, read from `Database cluster state`, with any value other than `shut
  down`/`shut down in recovery` counting as a crash.
- **A standby is asked two questions about its upstream**, where it *is* streaming from and where
  it is *told* to (`o_upstream` / `o_configured`), because a partition empties the first and
  leaves the second. Reading only the first, a standby that cannot reach its primary looks exactly
  like somebody else's standby — and the answer to that one is `Rejoin`, which stops it and then
  fails, so a broken link would take the standby down. Pointed here but not connected is
  `AwaitStreaming`: wait, then report `Unknown`.
- **The state is re-derived every turn** (`observe` → `nextStep` → act → observe), so an `up`
  killed mid-switchover is finished by the next one. There is no progress file that could disagree
  with the machines, and that property is what to protect when changing `nextStep`.
- **`Degraded` is `Unknown`**, the one verdict `Upkeep` acts on by continuing to look — "the
  primary is where it should be and the peer is unreachable" must not start anything.
- **The `ref` is keyed on the pair, never on the side**, so moving the primary changes that node
  rather than declaring a second one; the declared side rides in `notes`, where `serve` sees it as
  a change.
- **An old primary rejoins through `pg_rewind`** onto the new one's history, never a re-clone —
  which is what `wal_log_hints` above is for — and three things sit around that command. The node
  writes `primary_conninfo` itself, because `pg_rewind` may decide no rewind was needed and what
  it then does about `-R` is not worth betting a second primary on. It *deletes*
  `primary_slot_name`, because slots are not replicated and a standby naming a slot the new
  primary never heard of retries forever while looking healthy to every query but
  `pg_stat_wal_receiver`. And it completes a crashed target's recovery itself, in single-user mode
  with `-c config_file=` (pg_rewind's own attempt assumes Debian keeps postgresql.conf in the data
  directory, which it does not) and with `wal_keep_size` pinned to what `pg_wal` already holds —
  as `StopMember` pins it too, since any clean shutdown ends in a checkpoint and a checkpoint
  recycles the very WAL a rewind reads back to where the histories parted. The rejoin takes the
  pin off once it has been used.
- **The two system identifiers are compared before anything else is decided**, and a mismatch
  refuses whatever else is declared — `pair_may_discard` included, since it says whose *writes*
  may go and presumes one cluster, rather than licensing a pass to rewind a real cluster onto a
  stranger that happens to answer at the right address.
- **Two rules exist because a declaration can arrive at a bad moment.** The peer is stopped only
  once the declared primary is *streaming* from it (a clean stop hands the tail over through that
  connection, so stopping it without one strands whatever the standby lacks — an outage made out
  of a healthy pair by a declaration). And a declared primary that is behind a *stopped* peer
  starts that peer rather than waiting, since nothing arrives from a stopped machine however long
  anyone waits.
- **Each member streams with a slot the pair names** (`slotNameFor`, derived rather than declared
  so that a rejoining member computes the same name the member it rejoins would), which the rejoin
  creates on the peer over the replication connection and then verifies, and whose stale twin —
  the slot this member held while it was the primary — it drops, since a slot nobody consumes pins
  every segment behind it. The primary reports its slots' `wal_status`, because a slot that fell
  off `max_slot_wal_keep_size` is the one observation saying a standby can never catch up: that is
  `Degraded` naming the slot, not a `Rejoin`, since `pg_rewind` would succeed and change nothing,
  and re-seeding means wiping a machine — an operator's decision, like `pair_may_discard`.
- **A lost slot is diagnosed always and acted on only when declared.** The role node reports a
  standby whose slot is `lost` as `Degraded` and does nothing; `pair_reseed` (`--reseed SIDE`) is
  the operator saying that side may be rebuilt, and only then does `nextStep` say `Reseed`. The
  wipe is behind the same system-identifier guard as the seed clone (the pair's own cluster or an
  empty directory; a stranger's is refused), and the lost slot is dropped *after* the clone, so a
  pass killed half-way still reads "lost, declared" and resumes. `pair_seed` cannot do this — it
  is the first clone and leaves a same-cluster directory alone. The Layer 3 case for it is
  written (`Test.PostgresSwitchoverSpec`, S6 continued) and has not been run.
- **A promotion can keep the WAL the member it replaces needs to come back** (opt-in,
  `pair_keep_lost_member_slot`, `--keep-lost-member-slot` on `salmon-pgpair`; asked for by a
  user whose failover drills hit "requested WAL segment ... has already been removed" on the
  rejoin, because the new primary's first checkpoints recycled the WAL from the fork point). The
  `Promote` script first makes a physical slot named `slotNameFor` the *peer* on the standby,
  **before** `pg_promote`: a physical slot reserved in recovery starts at the last restartpoint's
  redo, at or before the fork; made after, it races the checkpoint the promotion requests. It is
  kept if already there (a pass that died before promoting), replaced only if `lost` and
  inactive, and neither failure stops the promotion (stderr only: the promotion is for the
  clients). Because it carries the name the peer streams with, a rejoin *adopts* it
  (`standbyTail`'s create-if-missing) rather than dropping it, and a re-seed drops it as the
  lost-slot path always did. Bounded by the `max_slot_wal_keep_size` (10GB) `memberScript`
  already sets; past it the slot is `lost` and the existing "re-seed by declaration only" rule
  applies. Absent or `false` renders the exact promote script and role notes of before; `true`
  adds one role-node notes line. Not done, on purpose: an "explicitly forget this member"
  declaration (a declared drop would, left declared, also drop a merely partitioned standby's
  slot; until there is a safe shape for it, forgetting is `pg_drop_replication_slot` by hand or
  the cap), and a per-pair cap (the GUC is server-wide). The probe now reports each slot's
  `active` and retained bytes (`Slot`, `slot=name:status:active:bytes`, the old two-field form
  still parses), and `Degraded` for an unreachable or absent peer appends the primary's slot for
  it (`describeSlot`: name, retained bytes, status) so `serve`/a fleet can alert on it. Run:
  Layer 0 only (`Test.PostgresPairSpec`, "a slot for the member a promotion replaces"). **Not
  run** against a real Postgres: the reserve-in-recovery position, the slot surviving promotion
  and the rejoin streaming from it are from the PostgreSQL source and docs, not observed; no
  Layer 3 case covers it.

- **A member has two addresses and only one of them is its name.** `member_host` is how the peer
  and the bouncers reach it (hba lines, `primary_conninfo`, the routing file, what `o_upstream` is
  compared with, the `ref`s, the reports); `member_ssh_host` (optional, absent meaning
  `member_host`; `--ssh-a`/`--ssh-b` on `salmon-pgpair`) is where the controller's ssh goes and is
  read by `sshLogin` alone, so a controller outside a VPC can reach members on their external
  addresses while they replicate on internal ones. `Test.PostgresPairSpec` renders every script
  the recipe can send and asserts none contains the ssh address.

- **The ssh login need not be root, and the privilege is taken once.** Every script the recipe
  sends assumes root (hba appends, `pg_ctlcluster`, installs into `/etc/pgbouncer`, `systemctl`),
  and stock cloud images refuse root logins. `remoteCommand` — the words after the login, and the
  only place `sshToTarget` (so also `PostgresPairPrereqs`) gets them — puts the whole script under
  one `sudo -n bash -c` when `member_ssh_user`/`bouncer_ssh_user` is not `root`, and renders a
  root login exactly as before. One wrapper rather than a prefix per line because a wrapper cannot
  miss a line and the scripts stay the same text whoever logs in (`Test.PostgresPairSpec` asserts
  both); `-n` because a sudo that wants a password must fail, not prompt; the locale export stays
  inside the script since sudo resets the environment. `--ssh-user` on `salmon-pgpair` (default
  `root`) sets it for both members and the bouncer. Not run: the qemu switchover spec with a
  non-root login — the guests have only root, and the Layer 3 tier was not exercised for this.

- **What the two members' connections to each other must be is declared, and the weak one is the
  default with the plain name.** `pair_conn_security` (`Maybe ConnSecurity`, absent meaning
  `PlainMd5`; `--conn-security plain|tls-scram|tls-cert` on `salmon-pgpair`) covers every
  connection one member makes to the other — streaming, `pg_basebackup`, `pg_rewind`, the slot
  bookkeeping: `PlainMd5` is `host ... md5` and no `sslmode` (what every pair was, and what a
  directive without the field still is, script for script); `TlsScram` is `hostssl ...
  scram-sha-256` with `sslmode=require`/`verify-ca`/`verify-full` (`ServerCheck`) and the roles'
  passwords re-stored as SCRAM; `TlsClientCert` is `hostssl ... cert` with a certificate per role
  (`CN` = role name). All certificate files are pre-provisioned paths on both members, never
  issued or moved here. Four things are load-bearing. **The pair's own hba lines are replaced,
  not appended** (`hbaLinesRetired`, exact whole-line matches only): hba is first-match and
  `host` matches TLS too, so yesterday's `host ... md5` line left above today's `hostssl` line
  makes the option a no-op that reads as if it worked; everything else in the file, including a
  wider line somebody else wrote above, is untouched. **The cluster is asked whether it serves
  TLS (`SHOW ssl`, and `ssl_ca_file` for certificates) before hba is touched**, since a `hostssl`
  line on `ssl = off` matches nothing and would cut replication to report that TLS is missing;
  afterwards `pg_hba_file_rules` is asked whether the file loaded. **The member script realigns a
  standby's `primary_conninfo`** (`ALTER SYSTEM`, only when it already points at the peer and
  differs) so a choice changed on a running pair reaches the connection already configured —
  which is why `memberTests` no longer forbids the word `primary_conninfo` in that script and
  instead asserts the script is identical whichever side is declared primary. And **the first
  clone gets it from `PGSSL*` environment** exported ahead of `Postgres.cloneFromPrimaryScript`
  (which builds its own connection), every other connection saying it in its string.
  `securityProblems` refuses paths that are not plain absolute words, in `up` and in
  `salmon-pgpair config`. Verified by hand against two Debian trixie / Postgres 17 containers
  (plain → tls-scram → switchover → tls-cert with verify-full → switchover → fresh seed → back to
  plain, plus both refusals), with ssh replaced by `podman exec`; not run in the Layer 3 tier,
  and not on Postgres older than 17. Not done: `channel_binding`, a CRL, per-member client
  certificate paths, the reseed path under TLS (rendered and syntax-checked only), and the
  demoted side's leftover (unused) `primary_conninfo` on a primary is only rewritten at its next
  rejoin.

- **Traffic moves through pgbouncer's admin console**: `PAUSE`, rewrite, `RELOAD`, `RESUME`, never
  a restart, since a restart drops the clients the bouncer is there to hold. That is why the
  routing lives in its own file pulled in by `%include` and deliberately *not* among
  `systemdServiceWatching`'s watched files: the ini has one writer (`bouncerSetup`, which renders
  it with `PgBouncer.renderIni` over ssh and restarts on change — `PgBouncer.setup` is the local
  equivalent, and watches the ini the same way) and the routing file has another (the role node, which does not), and one
  file with two writers is how a switchover becomes an outage.
- **A bouncer's pool size and client limit are the declaration's, defaulting to what they were.**
  `bouncer_default_pool_size`/`bouncer_max_client_conn` (`Maybe Int`, read through `poolSize`/
  `maxClientConn`, absent meaning 20/200, the literals `bouncerSetupScript` used to write) reach the
  ini through `PgBouncer.BouncerConfig`. A bouncer declaring neither renders the same script and the
  same `notes`; declaring either adds a `pool:` line to `bouncerSetup`'s notes, because the node has
  no `check` and a size change must change the representative for `serve` to re-apply it (which
  restarts pgbouncer). `bouncerProblems` refuses a non-positive count and a pool above the client
  limit, on the effective values. Run: Layer 0 only (`Test.PostgresPairSpec`, rendered ini, notes,
  problems, JSON); no live pgbouncer was resized.
- **More server settings on both members (`pair_server_settings`, `Maybe (Map Text Text)`, feature
  `8ca82400`).** What a hardware profile sizes (`shared_buffers`, `max_connections`, ...). `memberSettings`
  is the replication tuning (`defaultReplicationTuning`), with `max_wal_senders`,
  `max_replication_slots` and `max_slot_wal_keep_size` replaced in place when declared, then the other
  declared names in key order; `memberScript` sets them with `ALTER SYSTEM SET` before its existing
  pending-restart check, so a setting that needs a restart restarts the member (the primary too: an
  outage, as a changed `wal_log_hints` always was). Dropping a setting leaves it set (nothing is
  `RESET`). `settingsProblems` (also in `refuseBadSecurity`, so a hand-written directive runs nothing)
  refuses a name that is not a plain setting name (it is spliced unquoted), the pair's own settings
  (`pairOwnedSettings`: replication, `primary_*`, files, `port`, `ssl`/`ssl_*`) and an empty value or
  one with a line break. Declared settings add a `server settings:` line to `member`'s notes (the node
  has no `check`; a changed value must change the representative). **Absent, nothing changes**: same
  script, same notes, and `ToJSON Pair` drops the key (generic otherwise; directives are encoded
  through `Value`, so the bytes are those from before: checked by `cmp` of `salmon-pgpair config` and
  `salmon-control-plane config` output before and after). Values are public text (notes, argv).
  Run: Layer 0 (`Test.PostgresPairSpec`, 10 cases and 4 QuickCheck properties). **Not run:** no
  live cluster was given a setting or restarted by one.
- **A bouncer routes a list of databases, and every alias has to agree.** `routedDatabases` is
  `bouncer_alias`/`bouncer_dbname` followed by the optional `bouncer_more_databases` (absent in a
  directive written before it, so such a directive is the one-database bouncer it was;
  `salmon-pgpair --also-db NAME`, repeatable). They share one routing file (`routingLines`, used by
  both writers), are paused one by one and each checked, and move in one rewrite and one `RELOAD`
  before each is resumed and checked. The probe (`parseBouncerStates`) yields one `BouncerState` per
  *alias*, not per bouncer, because `nextStep` reads them as a set and a bouncer summed up as one
  state would have to lie whenever its databases disagree: nothing stops the old primary until every
  alias is held, and nothing is `Done` until every alias is at the primary and unpaused. That is
  also how a database added to a standing bouncer gets routed: `bouncerSetup` never rewrites an
  existing routing file, the new alias reads as going nowhere, and the role node repoints (to where
  the others already are, so nobody moves). A database *removed* stays in the file until the next
  repoint. `bouncerProblems` refuses an alias routed twice (only one could ever be observed) and
  an extra name that is not a plain word. Two `Bouncer`s on one host still do not work — one ini,
  one service — which is why it is a list on one. Hand-run against a real pgbouncer with two
  writers; no Layer 3 case declares a bouncer, so the full switchover with two databases is
  unverified.

`SreBox.PostgresPairPrereqs` is what the pair assumes was done first, as nodes (`pairWithPrereqs` = `pairOp` plus
them): `memberPrereqs` (packages if missing, the named cluster exists, the two passfiles), `bouncerPrereqs` (packages,
console passfile, auth file) and `applications` (per member: `pg_hba` lines on either half, role/password/database on
whichever is the primary). Load-bearing: every secret is a `SecretFile` — a path *on the target machine* that somebody
else provisioned, installed to where the pair reads it with owner and mode — so no transport is chosen and no content is
in a script, `notes` or a report (the `ALTER ROLE … PASSWORD` goes to `psql` on stdin with its output withheld, since
psql quotes the statement it failed on). The auth file is copied only when it differs and pgbouncer is
`try-restart`ed only then. **Applications are ordered after the role node**, because a member about to be cloned is a
pristine cluster not in recovery and a database made there makes the seed clone refuse. Ordering against the pair's own
nodes is declared by naming them again with one more dependency (same `Ref`, same representative, so the fold merges
edges). `validate` collects refusals; a node whose declaration fails it throws. `salmon-toy-qemu-pg-ha` uses it (its
`inventSecrets` only leaves files); `salmon-pgpair` does not. See `Test/PostgresPairPrereqsSpec.hs`, which runs the
install and password scripts against stand-ins on `PATH`. Not run: any Layer 3 spec with it.
Packages (members' and bouncer's, one `packagesFragment`): `dpkg-query` per package, and only if something is missing,
`apt-get update` once then `apt-get install -y` of the missing ones. The update was a defect first: a GCE Ubuntu 24.04
image ships stale lists with no `universe` index, so `apt-get install pgbouncer` failed "Unable to locate package" on
every run. The script is not in `notes`, so no representative changed. Run only against `dpkg-query`/`apt-get`
stand-ins (Layer 0); not re-run on a fresh image.

`SreBox.AppInstance` is one application instance (the control plane's "internaltool", or any
service holding a database connection) on its own machine, connected to one bouncer of a pair
(phase 3 of `specs/pg-ha-control-plane.md`, feature `c54e980d`). It has the shape of
`SreBox.Postgrest` and is not a generalization of it: an `AppInstanceConfig` on the commanding
machine (`setupAppInstance`: the binary goes over rsync, then a self-call with `sudo` hands the
target an `AppInstanceSetup`), and `systemdAppInstance` on the target (copy the binary, write the
connection string, a unit `salmon-app-NAME.service` under `/opt/rundir/app-instance/NAME`). Three
decisions, each different from PostgREST on purpose:
- **No secret travels, and none is made.** PostgREST's recipe generates a password on the
  commanding machine and uploads a connection string holding it. Here the role's password is a
  `.pgpass` file already on the app machine (`app_passfile`, the format
  `PostgresPairPrereqs.app_passfile` uses on the members), and `connstringFile` assembles the
  connection string *on the target when `up` runs*: written `0600` (an empty file is made and
  chmodded before anything is in it, then renamed into place), password percent-encoded, `.pgpass`
  escapes undone (`pgpassPassword`). Its `check` compares the file with what the passfile makes
  now, so a rotated password is a `Failure` that names neither password. The unit watches the
  connection string and the binary through `systemdServiceWatchingFresh KeyedDigest`, so a rotation
  or a new binary restarts the instance and the world-readable unit holds no plain digest. The
  binary is read whole at every check for that digest.
- **The role and its database are not made here.** They belong to `PostgresPairPrereqs.Application`,
  done on the primary. `appInstanceOnPair` takes the nodes to wait for (the caller passes
  `pairWithPrereqs`) and injects them onto the *remote call*. Injecting them onto the grouping node
  would make them siblings of the work, the `postgrestMigratedApi` defect.
- **One connection string, to one named bouncer** (`app_bouncer`, resolved by `configOnPair` to the
  bouncer's client port and a routed alias; `app_bouncer_host` when clients reach it on another
  address than the controller's ssh). Every bouncer of a `PostgresPair` routes to the declared
  primary, so a second "replica" string would name the same server. Spreading instances over
  bouncers, or a multi-host libpq string, belongs to the later fan-out steps.
How the program learns the path is declared (`app_connstring_flag`: a separate word, glued when it
ends in `=`, or the path alone when empty), and nothing in the module is PostgREST's.
`instanceProblems`/`setupProblems` collect refusals: names, hosts, identifiers, absolute
passfile, no line break or empty argument. A declaration that does not resolve is still an
`app-instance` node with the same `ref`: its notes list the problems and its `up` refuses. `$`
and `%` in arguments are doubled before `Systemd.render_start` quotes (`literalArg` would quote
twice). The program runs as root, like PostgREST's. A non-root service user would need the
connection string's owner set, which is not done. Two instances whose binaries share a basename
on one machine share `tmp/BASENAME` for the upload (as `cabalBinUpload` does).
Run: Layer 0 only, `Test.AppInstanceSpec` (31 cases: the declaration, the pinned unit, both
folded graphs, QuickCheck properties for encoding, `.pgpass` parsing, no password in public text,
problems iff resolution, rendering determinism, name injectivity). `connstringFile` is *run*
against a temporary directory: written `0600`, satisfied, rotation noticed, a mode drift
noticed, a missing passfile refused, `down` twice. **Not run:** the rsync push, the self-call,
systemd on a real machine, an app actually connecting through a real pgbouncer, and any Layer
2/3 case. `salmon-control-plane` (below, "`salmon-control-plane`") is its first caller.

`Test.PostgresPairSpec` is the whole table at Layer 0, refusals included;
`Test.PostgresSwitchoverSpec` moves a real primary between two VMs and back, stops a controller
after each step in turn to show a plain pass finishes what it left, kills a primary outright to
show the failover refused without the flag and rewound with it, and partitions the two machines —
once between themselves, where the right answer is to do nothing, and once hiding the old primary
from the controller as well, which is the only way to reach two primaries and the one case where
salmon knowingly discards acknowledged writes. Those partitions are `nft` rules built from
`Netfilter`'s own vocabulary and shipped over ssh, since the guests have no salmon on them; the
one that hides a machine from the controller is handed to the machine as cut-wait-heal, because
the command that would lift it would have to travel the path it cut. `Test.PostgresVms` holds what
those specs share, and the reason it exists is that **a rootfs is a host directory that outlives
its VM**: a spec that moved the primary leaves the next one starting from a standby, so each
normalizes on the way in (`ensurePrimary`, `resetCluster`) rather than assuming.

**Unplanned failover under clients (`Test.PgPairUnplannedFailoverSpec`, feature `963a9d99`).** S3
with S1's client, plus a second client through PostgREST in front of the same pgbouncer, driven
through the whole `pairOp` (members, bouncer, role: what `salmon-pgpair run up` runs) rather than
`pairRole` alone: A's *machine* dies under the clients, `primary = B, may_discard = A` fails over,
A comes back and is rewound by the next pass, then B's *cluster* is killed and the pair fails
back with `may_discard = B`. Asserted: each pass succeeds, the member node of the dead side
reports `LeftToRole`, the same pgbouncer process (pid) serves throughout, data directories are
rewound (inodes kept) not re-cloned, clients fail only between a crash and the end of the pass
answering it (plus 45 s for PostgREST to reconnect) and succeed after each, and every
acknowledged row is on the final primary except rows acknowledged in the 5 s before a crash.
Found and fixed: **no unplanned failover could happen through `pairOp` at all.** The role node
is injected after both member nodes, a failed `up` blocks dependants, and the member node of a
dead machine always fails (ssh 255, or `psql` with no server), so the role was `Blocked` — for a
dead machine and for a crashed cluster alike; S3/S5 never saw it because they run `pairRole`
alone. `memberLeftToRole` (pure): when the member script fails, the side is observed, and if it
is the side declared in `pair_may_discard` (never the primary) and is `Unreachable` or `Stopped`,
the node reports `LeftToRole` and succeeds; a declared side that is serving still fails as
before. Nothing rendered changes (`ref`/`help`/`notes`/script); the extra probe runs only after a
failure. Found and **not fixed** (owner decision): a machine that dies and comes back boots its
cluster itself (Debian enables the unit) as the stale primary, and that crash recovery's
checkpoint recycles the WAL `pg_rewind` needs from it back to the last checkpoint before the
divergence, so the rejoin fails ("could not find previous WAL record") with the pair's own
settings, which set no `wal_keep_size`; the replica's slot on it starts at the divergence, not
before. The test declares `pair_server_settings = {wal_keep_size = 256MB}`, which
`salmon-pgpair` has no flag for. S3 and S5 do not meet this because their dead cluster stays
dead until the rejoin's own single-user recovery (which does set `wal_keep_size`). Also seen: a
dead *machine* need not make a client fail — the bouncer's in-flight server connection is not
reset and the client may just wait until the repoint (one run: 446 psql and 482 PostgREST writes
acknowledged, 51 psql failures, all in the cluster-crash outage, none lost). How the lab works: three
systemd containers (Debian trixie, PostgREST copied from its upstream image) on a podman
network of their own with fixed addresses; the pair's `ssh` goes through `sshShim` prepended to
`PATH` (process-global, hence the serialized group), which turns a login to a lab container
into `podman exec … sh -c "<words>"` and hands every other login to the real ssh; a machine's
death is `podman kill -s KILL`. Run: Layer 0 and Layer 2 on this host. The Layer 3 instance
(`PgPairDemoSpec.clientsAcrossAFailover`, death = cluster killed + guest partitioned from
everything until it heals itself) is written and **not run**: no Postgres or bouncer rootfs here.

## Conventions for node authors

None of this is enforced by the type system — these are conventions every existing builtin
follows, and new ones should too.

**Idempotency.** `up` must be safe to run twice. Prefer, in rough order of how commonly they
apply:
- `replace` over `add` for anything that has it (e.g. `ip route replace`, used by
  `Salmon.Builtin.Nodes.Routes.route`; `ALTER SYSTEM SET`, which is a set rather than an insert).
- A `DO $$ IF NOT EXISTS (...) THEN ... END IF; END $$;` guard for a bare `CREATE` that has no
  `IF NOT EXISTS`/`CREATE OR REPLACE` form but *is* allowed to run inside one — e.g. `CREATE ROLE`
  (see `Postgres.CreateUser`/`CreateGroup`/`CreateReplicationUser`) or a physical replication slot
  (`Postgres.EnsurePhysicalReplicationSlot`).
- A shell-level check-then-act when even that isn't available — e.g. `CREATE DATABASE`, which
  Postgres refuses to run inside a transaction/DO block at all (`Postgres.CreateDB`: `psql -tAc
  "SELECT 1 FROM pg_database WHERE datname = '...'" | grep -q 1 || psql -c 'CREATE DATABASE
  ...'`).
- Append-if-missing for config file lines with no SQL/CLI equivalent at all (`grep -qxF ... ||
  echo ... >>`, see `Postgres.ensureHbaLineScript`, the `pg_hba.conf` case — there's no `ALTER
  SYSTEM` for that file).

`nft add rule` itself is *not* idempotent — reapplying the same graph would append a duplicate
rule every time instead of a no-op, since nft rule handles aren't content-addressed the way a
file path or a SQL role name is. `Netfilter.rule` instead uses `check` for this (rather than a
SQL/shell guard): `skipIfNftRuleExists` shells out to `nft list chain` and reports `Success` if
a line matching the rule's own rendered text is already there — the same "does the effect already
exist" shape as `Salmon.Actions.UpDown.skipIfFileExists`, just backed by a command's output
instead of the filesystem. Worth remembering as a template for any other node whose underlying
tool has no idempotent "set" verb at all (nothing to `replace`, no `IF NOT EXISTS`): check output,
skip via `check`, rather than trying to force the command itself to be idempotent.

**`Netfilter.rule` has a `down`, and a Layer 3 test against real traffic (feature `c7e1d0be`).**
Until then the rule's `down` was the default no-op, so `run down` left every rule in place.
`down` (`deleteNftRule`) lists the chain with `nft -a list chain` and deletes, by handle
(`nft delete rule ... handle N`, the new `DeleteRule` command), every rule whose listed text is
*exactly* the rule's words (`ruleHandles`, pure; a block-opening line such as the chain's own is
skipped). Exact where `check`'s `skipIfNftRuleExists` is a substring match, so a `down` never
deletes a different rule whose text contains this one; a rule `nft` prints back in other words
(`counter` grows its counts) is seen by neither. A chain that cannot be listed has nothing to
remove and `down` succeeds. `nft-table`/`nft-chain` still have no `down`: shared by many rules,
they are kept like shared directories. `ref`, `help`, `notes` and the `add` argv are unchanged
(pinned in the spec); no recipe in the tree declares `Netfilter.rule` yet, so no `run down`
changes behaviour for an existing caller.
`Test.NetfilterVmsSpec.vmTests` boots **two guests from the one smoke tree at once**
(`Test.Harness.withVmsSharingRootAt`, at `testVmAddr7`/`testVmAddr8` = 10.99.0.8/.9): one CA
and client key for both, because each `withVmAt` rewrites the tree's `etc/ssh/ca.pub` and sshd
reads it at every login, so two nested `withVmAt`s on one tree lock the harness out of the first
guest. `withVmAt` is now `bootVmAt` behind its own CA, unchanged in behaviour. The two-rule graph
(drop TCP 2222 and ICMP echo from B) runs **on the host**, with `nft` on `PATH` a shim that runs
`nft` on A over ssh (the smoke guest has no salmon), so the node's own `up`/`check`/`down` argv
reach A's kernel. A second sshd on A at 2222 (pid file under `/run`) is the listener. Claimed:
before `up` B reaches 22, 2222 and pings, the check says absent; after `up` B's connect to 2222
times out (dropped, not refused) and its ping goes unanswered while B still reaches 22 and the
host still reaches 2222 and pings; a second `up` lists each rule once; after `down` the check
says absent, neither rule is listed, B reaches 2222 and pings again. Nothing of it is written to
the shared tree (kernel state, `/run`); the table and the second sshd are removed in a `finally`.
Note that `-p` on it pulls in the whole qemu tier before it (tasty runs a selected test's
`sequentialTestGroup` predecessors). *Run (2026-12-19):* `-p '/Netfilter.rule (Layer 3/'`,
`SALMON_TEST_VMS=1`, KVM, no podman on `PATH`: passes (about 90 s for the case), twice; Layer 0
10 cases, QuickCheck at 5000. **Not run:** the graph from a salmon *on* the guest (the shim is the
transport), the two guests on distinct trees, concurrent runs (card `2ce1db2d`).

**`check`, not `prelim`.** `Extension` used to carry both a `prelim :: IO Requirement`
(implemented by 22 nodes, consulted by `upTree`) and a never-implemented `check :: IO ()` with a
never-called `Actions/Check.hs` behind it, plus an equally dead `notify`. Those are merged: there
is one `check :: IO CheckResult`
(`Success`/`Skipped`/`Completed`/`Failure Text`/`Unknown`/`Immaterial`), `UpDown.requirement`
maps it to the old `Required`/`Skippable`, and `Actions/Check.hs` / `Actions/Notify.hs` are
gone. Four of the six describe the effect; the other two describe a decision somebody made
about the node. `Skipped` has exactly one producer — `Query.forceSkip` — and means "someone
decided to treat this as satisfied", as opposed to `Success` which is a statement about the
effect. `Immaterial` is the node *author's* equivalent: "there is nothing here worth asking
about", because applying the effect costs about what finding out would (`mkdir -p` against
`doesDirectoryExist`, `ip route replace` — the whole family whose idempotency comes from the
underlying tool having a "set" verb). It is the **default** for a node that sets no `check`,
which `Unknown` used to be, and it means `up` runs, matching the old `pure Required` default;
the one-shot drivers cannot tell the two apart, since running an idempotent `up` once is
precisely the cheap thing being claimed. They part company under `Actions/Upkeep.hs`, where
`Immaterial` parks a node instead of polling it — and the split leaves `Unknown` meaning only
what it says, a check that ran and could not tell, which it could not do while it doubled as
"nobody wrote a check". A `check` that *throws* is contained as a `Failure` rather than killing
the traversal, which `prelim` (evaluated outside `upTree`'s `try`) did not do. See
`specs/per-node-state-machines.md` milestone 1 and `Test/CheckSpec.hs`.

Two consequences worth naming now that `run serve` tends its nodes. **A node's `check` is the
only thing that can notice its effect going away**, and it is therefore also the only thing that
can fire a `RestForOne` — a config node with no `check` never notices its own file changing, so
nothing standing on it is ever bounced. A node with no `check` answers `Immaterial`, which the
upkeep FSM parks rather than polls (see `Actions/Upkeep.hs` above), so such a node is brought
up once and thereafter watched by nothing at all. That is not a loss of coverage relative to
before — a 60s poll that could only ever return "I cannot tell" was never coverage — but it
does make the shape of the gap explicit: **the only thing standing between a node and being
supervised is somebody writing its `check`**. Two builtins have had one written for them so
far, `Systemd.systemdService` and `Filesystem.filecontents`; most still don't, and
`Filesystem.dir` in particular means a directory removed behind salmon's back is not put back.
Adding one is per-node work and changes what `run up` does for existing callers (a node whose
check says `Success` stops being re-applied), so it is a deliberate decision rather than a
mechanical sweep. `Netfilter.rule`'s `skipIfNftRuleExists` is the template, and
`Op/Supervision.hs` is where a node states what should happen when its check says the effect
is gone.

`Systemd.systemdService` is the one that has been done, and it is the worked example of what
writing a real one costs — and of why the default is a claim rather than an absence: left
alone, a unit that can be stopped, crash, or be `systemctl disable`d behind salmon's back
would answer `Immaterial`, i.e. "nothing here worth asking about", which is simply false. `checkService` shells out once to `systemctl show` for three
properties and `interpretShow` (pure, so it is testable without a systemd — see
`Test/SystemdSpec.hs`) draws the verdict. Each property earns its place for a reason that only
shows up in the writing. **`ActiveState`** is the effect itself, but its *transitional* values
(`activating`/`deactivating`/`reloading`) map to `Unknown` rather than `Failure`: a service
part-way through starting has not gone away, and calling it gone is how a slow starter becomes a
restart loop — the first place in this tree where `Unknown` is the right answer rather than the
absence of one. **`UnitFileState`** catches a unit somebody `systemctl disable`d, which is still
running and so invisible to `ActiveState` right up until the next reboot. And
**`NeedDaemonReload`** is what makes a *changed* unit file take effect at all: this node's own
dependency rewrites the file before the check runs, so nothing on disk can still testify that
the running service is stale, and systemd's own record of "the file changed since I loaded it"
is the only thing that remembers. The behaviour change lands here too — a unit that is
installed, enabled, loaded and running is now **skipped** by `run up` rather than
reloaded-enabled-restarted every time.

`Filesystem.checkFileContents` is the second, and it is the one that made the first actually
work. It compares the bytes on disk with the bytes the node would write — not
`skipIfFileExists`, which would call a file holding the wrong thing satisfied, which is the
failure mode a config node most needs to catch. Reading them back costs nothing that isn't
already spent, since `up` is about to encode the same contents anyway; the file's *size* is
compared first so that a node holding a few hundred bytes doesn't read whatever enormous thing
has replaced its path. The reason text names the file and never quotes it, because failure text
goes into reports and these files include pgbouncer userlists and postgrest configs with
signing keys in them. The consequence worth knowing: **`systemdService` writes its unit file
through this node, and systemd decides `NeedDaemonReload` from that file's mtime.** Rewriting
byte-identical contents on every pass therefore reported a changed unit on every pass, which
made `checkService` say `Failure` on every pass and restart a healthy service — so the "a
healthy unit is now skipped" claim above was true of `checkService` alone and false of the
graph it sits in until this landed. One hazard, confined to the `EncodeFileContents (IO a)`
instance: the check runs the encoder, so a non-deterministic generator (a timestamp) makes the
node rewrite its file every pass. That is the safe direction, and nothing in the tree uses that
instance today. See `Test/FilesystemSpec.hs`.

`Systemd.systemdServiceWatching` is the same mechanism pointed at the *other* files a service
reads — a `pgbouncer.ini`, a `postgrest.conf`. `checkService` asks only after the unit file, so
a changed config file left the running process serving the old configuration forever: the unit
is active, enabled and loaded as written, so the node is skipped. Rather than a second check,
the watched files' contents are hashed into a comment at the end of the unit file, which makes
a config change a *unit* change, which is what `NeedDaemonReload` already notices. It is the
one caller of the `EncodeFileContents (IO a)` instance above, and so inherits its hazard
harmlessly (the encoder reads the watched files twice, and a file changing between those reads
is picked up next pass). `PgBouncer.setup` is the first user. Note what the reaction is: a
**restart**, which drops the connections a bouncer exists to hold — moving traffic gently is a
`PAUSE`/`RELOAD`/`RESUME` for the node orchestrating the move (`specs/pg-switchover.md`), not
something this node should try to do on its own.
**The plain digest is a guessing aid, and the keyed one is opt-in.** The unit file is
world-readable and the watched files are often secret (pgbouncer's userlist, Patroni's secrets
file), so `# salmon-watches: BASE64` (a plain SHA-256 of `watchedFrames`) lets a local user check
guesses at a low-entropy secret offline. `systemdServiceWatchingKeyed` writes
`# salmon-watches: hmac-sha256:BASE64` instead (`keyedWatchLine`, the same construction and
vector as Quadlet's) under `<config_unit_dir>/.salmon-watch.key` (`unitWatchKeyNode`,
`systemd-unit-watch-key`: 32 random bytes, `0600`, made once with `link(2)`, never replaced,
never removed by `down`), with no fallback to a plain hash when the key is unreadable
(`WatchKeyUnusable`). The key primitives (`watchKeyFile`, `ensureWatchKeyAt`, `readWatchKeyAt`,
`checkWatchKeyAt`, `interpretWatchKey`) moved here from Quadlet, which now delegates to them with
the same text and behaviour. **It is not the default**, because moving an existing declaration to
the keyed line rewrites its unit file and so restarts the service once, and there is no Quadlet-style
adoption here: systemd keeps no copy of the loaded file to compare with, only `NeedDaemonReload`.
So `systemdServiceWatching` (and its four callers: `PgBouncer`, `Haproxy`, `Patroni`, `Etcd`)
renders exactly what it did, pinned in `Test/SystemdSpec.hs`; switching a caller is an owner
decision (one restart per service). Layer 0 only: the keyed file and key are written by a real
`upTree` in a temp directory, no systemd has loaded one.
**`Systemd.systemdServiceWatchingFresh digest` is the opt-in variant without the two misses** (feature `29f32ee1`;
the owner chose "one per caller": an opt-in variant, callers moved one at a time, each with its own decision about the
restart). `systemdServiceWatching*` misses a change two ways: (1) `checkService` learns of a changed unit file from
`NeedDaemonReload`, which the first service node of a pass to `daemon-reload` clears for every unit, so a second unit
changed in the same pass is skipped and keeps its old configuration; (2) the unit file node and the service's `Track'`
are siblings, so the watch line can be computed before the `Track'` rewrites the watched files, and the change lands one
pass late. The variant's unit file node stands on `run t cfg` (`unitFileNodeStanding`, an edge, so any driver writes the
watched files first), and its check (`checkServiceFresh`, judged by the pure `interpretShowFresh`) is `interpretShow`
plus, when that says `Success`, the unit file's ctime against `InactiveExitTimestamp` (`systemctl show
--timestamp=us+utc`, `TZ=UTC`, strictly after is a `Failure` naming the file; an active unit whose start cannot be read
is `Unknown`). The unit file is rewritten only when its bytes change (`checkFileContents`), so its ctime moves exactly
when the rendered unit (watch line included) does; watched files are not stat'ed themselves (a `touch` restarts nothing).
It renders what `systemdServiceWatchingWith` renders (same nodes, refs, help, notes and bytes; the shared part is
`authoredService`), so **moving a caller changes no representative and restarts nothing by itself**; its first check
restarts a unit only if its unit file is newer than its start, i.e. it was serving a stale configuration. The only graph
change is the extra edge (a `Track'` that stands on the unit file would now be a cycle). Needs systemd >= 248 for
`--timestamp=` (older: the check is `Unknown`, applied every pass). Known edge: a coarse kernel ctime can read a write
landing within a clock tick after the start as before it. **No caller is moved yet**: `PgBouncer`, `Haproxy`,
`Patroni`, `Etcd` (plain), `SreBox.MicroDNS`, `KitchenSinkMultiSites`, `KitchenSinkEdge` (keyed) are unchanged, and
`SreBox.TunnelEdge` keeps its `restartWhenStale` guards (moving its two units would make them redundant; a decision
each). **Run:** Layer 0 (`Test/SystemdSpec.hs`, "systemdServiceWatchingFresh: …": verdicts, same representatives as
`systemdServiceWatchingWith` for both digests, the one extra edge, folded graphs equal, a real `upTree` of the unit file
taking the digest of what the `Track'` wrote in the same pass); Layer 2 (`SystemdSpec.userTests`, in the serialized
heavy group): two uniquely named `systemctl --user` services in one graph, both watched files changed, both restarted in
that one pass (`InactiveExitTimestampMonotonic` moved for each), and an unchanged third pass restarted neither, against
this host's systemd user manager. **Not run:** system scope, any real caller, anything under `serve`.
**`Systemd.disablingOnDown cfg` makes one authored service's `run down` disable it** (feature `c4633739`,
2026-12-12). Every `authoredService` `enable`s on `up` and only `stop`s on `down`; the unit file node under it then
removes the file, so `UNIT_DIR/WANTEDBY.wants/UNIT` is left pointing at nothing. The amendment (an `fmap` matching the
node whose ref is `systemd-unit` + the target, so it reaches a `Track'` below without touching any other node) swaps
that node's `down` for `disableSteps` and adds one note (`disablingNote`: the unit and the link's path). With the unit
file there: `systemctl [--user] disable --now UNIT` (it runs before the unit file node's own `down`). With it gone (a
second `run down`, or one from before this): `stop` only when `is-active` says it runs (a `stop` of a unit systemd does
not know exits non-zero, so the plain `down` fails a second `run down`), and the link is removed when it is a symbolic
link to exactly `UNIT_DIR/UNIT` (what `enable` writes); a link elsewhere is left. ~~Opt-in, not the default~~:
**the default since feature `1760ba6f`** (below). Not done: a `daemon-reload` after the unit file goes (systemd keeps the unit as
`not-found` until the next one; harmless, not tidied). **Run:** Layer 0 (`Test/SystemdSpec.hs`, "disablingOnDown: …", 4
cases: the argv in both scopes, the steps with and without the unit file and for each link target, the folded graph
with one more note on exactly that node, and the link removal on a temporary directory leaving another link); Layer 2
(`SystemdSpec.userTests`): one uniquely named `systemctl --user` service, `run up` (active, `enabled`, link there), `run
down` (link and unit file gone, not active after a `daemon-reload`), a second `run down` clean, then the plain graph's
`up` and `down` leaving the link dangling and the disabling graph's `down` removing it. **Not run:** system scope (the
tunnel edge's unit is a system unit; only its argv is checked).
**That `down` is every authored service's default** (feature `1760ba6f`, 2026-12-12, the owner's option A on
escalation `7a8f9986`). `authoredService` (so `systemdService`, `systemdServiceWatching`, `systemdServiceWatchingKeyed`,
`systemdServiceWatchingFresh`, and every caller of them) builds the service node with `down = downDisablingUsing
disable stop cfg` (the node's own `withBinary` `disable --now` and `stop`, so they are reported like its other calls;
the `is-active` read is unreported) and `notes = [disablingNote cfg]`. `up`, the check, `ref`, `help` and the unit file
node (bytes, `ref`, `help`, `notes`) are unchanged, so nothing restarts; the representative of each service node
changes once, by that one note (owner-accepted). The nodes whose notes change: the `systemd-service` node of
`PgBouncer.setup` (`pgbouncer.service`), `Haproxy.setup` (`haproxy.service`), `Patroni.patroniMember`
(`patroni.service`), `Etcd.etcdMember`/`etcdJoinMember` (`etcd.service`), `Nginx.Edge.setup` (its `edge_unit`),
`LlamaServer.llamaServerSystemd`, `Qemu.setup` (`salmon-vm-NAME.service`, user or system scope; its graceful shutdown
still runs first), `SreBox.Postgrest`, `SreBox.MicroDNS` (`salmon-microdns.service`), and in the experimental package
`KitchenSinkBlog`, `KitchenSinkEdge`, `KitchenSinkMultiSites` and the tunnel edge's microdns and nginx units. The
tunnel edge's serve unit already had the note (no change). Not authored services, so untouched: quadlet services
(generated, no enable link; `NetbirdControlPlane`, `TunnelSidecar`, ClickHouse are quadlets), `Systemd.Job`'s jobs
(`stopIfKnown`) and timers (`disable` when the file is there; a timer whose file is gone left its link, fixed since
by feature `702f1ed9`, see the `Systemd.Job` notes), `restartService`/`restartServiceWatching`/`maskedUnit` (units salmon does not write).
**Opt-out:** `Systemd.stoppingOnDown reporter cfg` on the graph puts back the plain `systemctl [--user] stop` (through
the reporter) and takes the note off, so the node renders what it did before. `disablingOnDown` stays: on an authored
service it changes nothing (the note is added only when missing), and over `stoppingOnDown` it puts the default back.
`Systemd.stopIfActive scope unit` (`isActive`, then `stop`, throwing `CommandFailed` when the stop fails) is the step
the default uses once the file is gone, and what the tunnel edge's `standDown` now is (#296 had its own copy, system
scope only). The builtin's card and `resources/builtins/systemd-service.md` say the new `down`. **Run:** Layer 0
(`Test/SystemdSpec.hs`, "the default down of every authored service": a property over the four entry points, both
scopes, random dirs/names/watched files, that the service node is `("systemd-service", "installs a systemd-unit and
up it", [disablingNote cfg])` and `[]` notes under `stoppingOnDown`, every other node identical; a pin of one config's
unit file bytes, its file node against `filecontents`, the service's ref/help/note as literals; the steps and argv in
both scopes with the file there and gone; two services in one graph each with its own note); one case per recipe
spec pinning the exact note of its one service node (`PgBouncerSpec`, `HaproxySpec`, `PatroniSpec`, `EtcdSpec`,
`NginxEdgeSpec`, and `KitchenSinkEdgeSpec` and `TunnelEdgeSpec` in the experimental package, the latter for the serve,
microdns and nginx units). Layer 2 (`SystemdSpec.userTests`, the case "the default down (disablingOnDown's)"): a
uniquely named `systemctl --user` service with no amendment, `up`, `down` (link and file gone), a second `down`
clean, then the opt-out's `up`/`down` leaving the link dangling and the default `down` removing it; cleaned up by
exact name. **Not run:** system scope for real (argv only), any recipe's `down` against a real systemd (they share
the code path the Layer 2 case runs), `LlamaServer`/`Qemu`/`Postgrest`/`MicroDNS`/`KitchenSinkBlog`/`MultiSites`
graphs at Layer 0 (they go through the same `authoredService`; their notes were not pinned one by one).
**`Systemd.Service` has a `service_hardening :: Hardening`** (feature `2c7439ad`, Tier A of
`specs/service-sandboxing.md`, phase 1). `Hardening` carries ten of `systemd.exec(5)`'s directives
(`ProtectSystem=` as `Maybe ProtectSystemLevel` with `ProtectReadOnly`/`ProtectFull`/`ProtectStrict` for
`yes`/`full`/`strict`, `ProtectHome`, `PrivateTmp`, `NoNewPrivileges`, `ReadWritePaths` one line per path quoted
by `quoteArg`, `CapabilityBoundingSet`, `RestrictAddressFamilies`, `ProtectHostname`, `PrivateIPC`,
`PrivateNetwork`); `render_hardening` writes one line per field that differs from `noHardening`, appended after
`WorkingDirectory=`, in both scopes. **`noHardening` renders nothing**, and it is what every existing
declaration now passes (the positional constructors in `PgBouncer`, `Haproxy`, `Etcd`, `Patroni`, `LlamaServer`,
`Nginx.Edge`, `Qemu`, `SreBox.Postgrest`, `SreBox.MicroDNS`, and in the experimental package `KitchenSinkBlog`,
`KitchenSinkEdge`, `KitchenSinkMultiSites`, `TunnelEdge`, `TunnelHost`), so no unit file changes and nothing
restarts. One departure from the spec's sketch: `harden_capability_bounding_set` is `Maybe [Text]`, since an
empty list cannot both mean "drop all" (`CapabilityBoundingSet=`, which `Just []` writes) and be the default that
writes nothing (`Nothing`). `PgBouncer.systemdConfig` and `Haproxy.systemdConfig` are now top-level (they were
`where`-bound in `setup`; same value) so their bytes can be pinned and so a hardening card can amend them. No
recipe is hardened yet: that is the PgBouncer card (`d7b20b92`, no capabilities per the owner's 2026-09-26
decision, needs `ReadWritePaths=` for its socket dir), and it must stay opt-in, since adding a directive changes
the unit file and restarts the service. Not done: `AmbientCapabilities=` (a non-root service that must bind a low
port needs it, the bounding set alone does not grant), `SystemCallFilter=` (a non-goal), `PrivateDevices=`, the
`ProtectKernel*` family; `%` specifiers in a `ReadWritePaths` path are not escaped. **Run:** Layer 0
(`Test/SystemdHardeningSpec.hs`): QuickCheck properties that a `noHardening` service renders what a verbatim copy
of the previous `render_service` (master c922262) renders, for random services in both scopes, and so does
`render_config`; that a hardened service is the old section with `render_hardening`'s lines appended; that the
lines are empty exactly for `noHardening`, one per non-default field, each a known directive, and read back
(quotes undone) as the `Hardening` they came from; same lines in either scope; pinned lines for every directive and
the three levels, and one hardened unit's bytes. Pins of the unhardened unit files' bytes, taken from master before
the change: `PgBouncerSpec`, `HaproxySpec`, `EtcdSpec`, `PatroniSpec` (new), plus the existing ones in
`NginxEdgeSpec`, `SystemdSpec`, `KitchenSinkEdgeSpec` and the tunnel specs. By hand, not in the suite: `systemd-analyze verify`
(system and `--user`, systemd 259) accepted a unit carrying every directive as `render_hardening` writes them,
with no warning on any of them (a `ProtectSystem=bogus` is reported, so the check reads them); a `systemd-run --user` with
`ProtectSystem=strict`, `PrivateTmp`, `ReadWritePaths` **did not sandbox anything on this host**: Ubuntu's
`kernel.apparmor_restrict_unprivileged_userns=1` denies the user manager the namespaces, and systemd starts the
service unconfined (for `ProtectHostname` it logs "ignoring namespace setup"; `CapabilityBoundingSet=` in a user
unit fails the start, 218/CAPABILITIES). So a user-scope Layer 2 test here would pass without proving anything,
and none was written. **Not run:** any directive's effect on a real system-scope service (needs root), any
hardened recipe, `salmon-personal-apps` (not in this checkout; the experimental package and its tests were
built through a project file listing the four packages, and its Layer 0 tests pass).
**`PgBouncer.hardening`, the first recipe profile** (feature `d7b20b92`, phase 2 of `specs/service-sandboxing.md`).
Opt-in: `setupHardened` (= `setupWith hardening`) and `hardenedSystemdConfig`; `setup` is `setupWith noHardening` and
`systemdConfig` is `systemdConfigWith noHardening`, so the existing unit renders the bytes `PgBouncerSpec` pinned
(switching a declaration to `setupHardened` rewrites `pgbouncer.service` and restarts it once). The profile:
`ProtectSystem=strict`, `ProtectHome`, `PrivateTmp`, `NoNewPrivileges`, `CapabilityBoundingSet=` (empty, the owner's
2026-09-26 decision), `RestrictAddressFamilies=AF_UNIX AF_INET AF_INET6`, `ProtectHostname`, `PrivateIPC`; no
`ReadWritePaths=`, because under `renderIni`'s ini pgbouncer writes nothing but its socket (no `logfile`, no
`pidfile`). **The socket is the tradeoff**: the ini sets no `unix_socket_dir`, so it goes to the compiled default
`/tmp`, which `strict` makes read-only; with `PrivateTmp` the bind succeeds but the socket is visible only inside
the service, so **local clients must use TCP** (a caller that needs it shared sets `harden_private_tmp = False`,
`harden_read_write_paths = ["/tmp"]`). Same nodes, refs and notes as `setup`; only the unit's bytes differ.
**Run:** Layer 0 (`PgBouncerSpec`): the hardened unit's bytes pinned; the profile's capabilities, paths and network
fields; `setupHardened`'s service notes equal `setup`'s; QuickCheck over config dirs that `systemdConfigWith
noHardening` is `systemdConfig`, that `systemdConfig` is the pre-change unit with the dir substituted, and that the
hardened unit is the plain one with `render_hardening hardening` after `WorkingDirectory=`. By hand, those exact
bytes as a **system-scope** unit under systemd as PID 1 in a rootless podman container (Debian trixie, its
`pgbouncer` 1.24.1 and `postgresql` 17): `systemd-analyze verify` clean; `systemd-analyze security` 5.4 MEDIUM
(the same unit without the profile: 9.2 UNSAFE); the service started and stayed up, and its `/proc/PID` showed
`CapBnd`/`CapEff` 0, `NoNewPrivs: 1`, `Seccomp: 2`, `/` mounted `ro`, `/home` and `/root` `ro`, a private
writable `/tmp` (no socket in the container's `/tmp`); over TCP the admin console answered `SHOW VERSION` and
`PAUSE`/`RELOAD`/`RESUME`, and a query on `app` reached the upstream through a host-name upstream (`localhost`,
c-ares resolved it to `::1` with no `AF_NETLINK`). Two things the run needed that are not about the profile: the
container needs `--cap-add SYS_ADMIN` (without it systemd cannot build the namespaces and the start fails 217/USER),
and Postgres 17's default `scram-sha-256` hba refused pgbouncer's md5 userlist ("wrong password type") until the
hba said `md5`, which `PgBouncer.renderUserlist` already implies. **Not run:** a hardened pgbouncer on a real host
or VM (the container's kernel is this host's, but its systemd is in a user namespace), salmon itself driving
`setupHardened` (the unit was copied in by hand), a low listen port (the profile cannot bind one), a user-scope
run (proves nothing here, see above), Layer 2/3 tests.
**`PgBouncer.bouncer_auth`: an md5 userlist cannot answer a SCRAM upstream** (feature `8e96116f`, the "wrong
password type" above). pgbouncer logs in to Postgres with what its auth file holds; an md5 hash answers an md5
challenge and nothing else, and Postgres 14+ defaults to `scram-sha-256`. A SCRAM verifier in the userlist is no way
out: pgbouncer can log in with one only when it is byte-identical to the one the server stores (same salt and
iterations), and this module does not know how the role's password was set. So `ScramAuth` (opt-in, a new
`BouncerConfig` field; `Md5Auth` is what every declaration rendered) writes `auth_type = scram-sha-256` and a
**cleartext** userlist (`renderCleartextUserlist`: `"user" "password"`, a `"` doubled, a newline or NUL refused at
`up` naming the user only), through `FS.filecontentsWith` `0600` `postgres:postgres` (from creation, still on the
`shared-directory`), and the unit's watch line keyed (`KeyedDigest`, so the graph gains the unit directory's
`systemd-unit-watch-key`), since a plain SHA-256 of cleartext passwords in a world-readable unit is a guessing aid.
Clients must then use SCRAM to the bouncer. Moving a declaration to it rewrites the ini, the userlist and the unit:
one restart. `SreBox.PostgresPair` sets `Md5Auth` (its ini as before; its auth file is the operator's, and a
cleartext or SCRAM entry there already answers a SCRAM upstream under `auth_type = md5`). **Run:** Layer 0
(`PgBouncerSpec`): `Md5Auth`'s ini pinned byte for byte, `ScramAuth`'s is it with the one line changed, the userlist
node's notes for both, the key node only under `ScramAuth`, no password in any help or note, the escape and the
refusal. Layer 2 (`Test.PgBouncerScramSpec`, in `heavy`, ~11 s with the sandbox spec's image cached): Postgres 17's
untouched hba and a SCRAM-stored role in a rootless podman container (Debian trixie, pgbouncer 1.24.1); `Md5Auth`'s
files fail a query with `wrong password type` in pgbouncer's log, `ScramAuth`'s pool it with the client held to
`require_auth=scram-sha-256` (and `require_auth=md5` refused), with a password holding `"` and a space. **Not run:**
salmon's file nodes writing the userlist as `postgres` (needs root; the test copies it in and chowns it), the unit
under systemd with the keyed line, a real host or VM, pgbouncer older than 1.24.1.
**`PgBouncer.AuthUserPasswordFile`: no password at graph build** (feature `80b35765`, the owner's option b).
`AuthUser user password` held the cleartext from graph build on, against the Secrets rule. It is kept and
`DEPRECATED` (the data constructor, through `{-# DEPRECATED data AuthUser #-}` with `ExplicitNamespaces`, so the
type name stays warning-free, and the `auth_password` selector, now partial), and renders exactly what it did. The
new constructor `AuthUserPasswordFile user path` names a pre-provisioned file read verbatim (a trailing newline is
part of it, as `Postgres.userPassFile` reads it to set the role's password) and as UTF-8, by `userPassword`, inside
`renderUserlist`/`renderCleartextUserlist`, which are the userlist file node's `IO` contents, so at `up`/`check` only;
an `IO` file node gives no content-derived note. Under `Md5Auth` the content goes to `openssl` on stdin. Failures name
the user and the path, never the content: a newline/NUL under `ScramAuth` (so a file ending in `\n` is refused there,
with a hint), invalid UTF-8 (the decoder's message, which shows the byte, is dropped), a missing file. **What a file
user changes:** nothing but where the password comes from. `protectedUserlist` is `ScramAuth` alone: there the
userlist is written `0600` `postgres:postgres` and the unit's watch line is keyed (`KeyedDigest`), file user or not.
Under `Md5Auth` a file user's userlist is written and watched exactly like an `AuthUser` md5 userlist with the same
password (default mode, plain digest of the userlist in the unit; same graph, same bytes, pinned). **This is a
deliberate exception to the Secrets rule:** an md5 entry answers pgbouncer's md5 challenge (password-equivalent
there), so a plain SHA-256 of it in a world-readable unit is a guessing aid; the owner chose the plain digest and
default mode for `Md5Auth` on PR https://github.com/lucasdicioccio/salmon/pull/384 and filed a separate card to
tighten every md5 userlist (`AuthUser` or file, one restart) later. Do not tighten it here piecemeal. A rotated file
reaches the bouncer the way any userlist change does: the userlist node's `check` re-reads it and the userlist is
rewritten, then the unit's watch line over the userlist changes (a restart; with `systemdServiceWatching`'s one pass
of lag); under `ScramAuth` no digest of the content is public on the way. There were no in-tree callers
outside tests (`SreBox.PostgresPair` passes `bouncer_users = []` and a pre-provisioned auth file); the experimental
package has none. **Run:** Layer 0 (`PgBouncerSpec`, group "AuthUserPasswordFile"): `AuthUser`'s md5 userlist pinned
byte for byte; a file renders the md5 and cleartext userlists the inline password does; a rotated file renders the new
password; graph build and fold of `setup` with a missing file reads nothing; no ref/help/note differs with the
file's content or holds it; under `Md5Auth` a file user's graph (every ref, help, note) equals the inline one and its
userlist is the inline user's md5 byte for byte; under `ScramAuth` a file user's graph equals the inline one (0600,
keyed); the refusals.
Layer 2: `Test.PgBouncerScramSpec`'s last step, `ScramAuth` with the password from a file on the host, pools a
query through pgbouncer 1.24.1 to Postgres 17 in rootless podman. **Not run:** an `Md5Auth` file user against a live
bouncer (rendered output is equal to the inline one, which is what the md5 spec feeds pgbouncer), salmon's file node
writing the userlist as `postgres` (needs root), a rotation restarting a real unit, a real host or VM.
**`PgBouncer.AuthQueryAuth`: pgbouncer's `auth_query`, no per-user secret stored** (feature `f39c7280`, the
owner's decision on PR https://github.com/lucasdicioccio/salmon/pull/375). Opt-in, a third `BouncerAuth` constructor
carrying an `AuthQuery` (`authQuery user path` gives the defaults): the ini is `ScramAuth`'s plus `auth_user`,
`auth_query = SELECT usename, passwd FROM <schema>.<function>($1)` and, if set, `auth_dbname` (pgbouncer 1.20+),
right after `auth_file`; `Md5Auth`/`ScramAuth` render nothing new (their ini pins are unchanged). pgbouncer looks a
user missing from the auth file up through the lookup role, authenticates the client against the verifier, and logs
in upstream with the client's own SCRAM keys (pass-through), so salmon and pgbouncer store no password, verifier or
hash for those users. The auth file holds `bouncer_users` (still needed for the admin console's users) and, last, the
lookup role, whose password is a pre-provisioned file read verbatim at `up`/`check` (`renderAuthQueryUserlist`
reuses `AuthUserPasswordFile`): so `protectedUserlist` is now "not `Md5Auth`" (0600 `postgres:postgres`, keyed watch
line), and the graph is `ScramAuth`'s (same refs, pinned). Names are written unquoted in the ini, so
`authQueryProblems` refuses a name that is not `[a-z_][a-z0-9_]*` (63 max), the lookup role also in `bouncer_users`,
and an `auth_dbname` that is no declared alias; the refusal is thrown by the auth file node's `IO` contents before any
file is read (so at `up`, and pgbouncer is not set up on that config), its text names what it refuses (no secret is
involved). The Postgres side is a new module, `Salmon.Builtin.Nodes.PgBouncer.AuthQuery` (kept out of `PgBouncer`,
which does not import `Postgres`): `lookupRole` is `Postgres.userPassFile` on the same password file, and
`lookupFunction` (ref `pgbouncer-auth-query-function` (port, db, schema, function); after the database and the role)
runs one transaction as the `postgres` OS user in one database: refuse a schema or function of those names whose
comment lacks `salmon-pgbouncer-auth-query:` (never adopted), `CREATE SCHEMA IF NOT EXISTS`, mark it, `REVOKE ALL ...
FROM PUBLIC`, `GRANT USAGE` to the role; `CREATE OR REPLACE FUNCTION ... LANGUAGE sql STABLE SECURITY DEFINER SET
search_path = pg_catalog, pg_temp`, every name qualified, returning `pg_authid`'s verifier only for a login,
non-superuser role whose password is stored as SCRAM and whose `VALID UNTIL` has not passed (an md5 hash is
password-equivalent; a superuser never comes through the bouncer); mark it with the role's name, revoke `EXECUTE` from
`PUBLIC`, grant it to the role alone. Its check compares marker+role, body (`prosrc`), `prosecdef`, `proconfig`,
`PUBLIC`'s `EXECUTE` (a NULL ACL counts as granted) and the role's; `down` drops a marked function and refuses an
unmarked one, the schema stays. Defaults chosen conservatively (owner questions on the PR): schema `pgbouncer` (as
pgbouncer's docs), function `salmon_user_lookup` (salmon's own, so a hand-made `user_lookup` is untouched), a
`pgbouncer` schema salmon did not make is refused, the function owned by the `postgres` role that creates it, no
`auth_dbname` (pgbouncer's default: declare the function in every database a client may ask for). **Run:** Layer 0
(`PgBouncerSpec`, group "AuthQueryAuth"): the ini pinned against `ScramAuth`'s, `auth_dbname` only when set, the
auth file (lookup role last, rotation, escaping), the graph equal to `ScramAuth`'s with the userlist 0600 and keyed,
graph build reads no file and nothing in ref/help/notes follows its content, the refusals before any read, the
function's SQL and check verdicts, the function node's ref/help/notes/predecessors. Layer 2 (`PgBouncerScramSpec`'s
second case, its own container, ~10 s cached): Postgres 17 and pgbouncer 1.24.1, default hba; `lookupFunctionSql`
applied twice, `inspectLookupFunctionSql` read back as `Success`; asked as `postgres` the function gives `alice`'s
SCRAM verifier and nothing for a superuser, an md5-stored role or an unknown name; `alice` cannot run it; a
hand-made schema is refused; the auth file holds the lookup role alone, and `alice` (in no auth file) queries
through the bouncer with `require_auth=scram-sha-256`; the superuser, the md5 role and a wrong password are refused;
with `auth_dbname = app` she gets in on `app2`, whose database has no function; `dropLookupFunctionSql` leaves the
check at "does not exist". **Not run:** the two nodes through salmon itself (they use `sudo -u postgres`; the test
feeds their SQL to `psql` in the container), the auth file written by salmon's file node as `postgres`, the unit
under systemd with this ini, a real host or VM, pgbouncer older than 1.24.1, `lookupRole` (it is
`Postgres.userPassFile`, whose own specs stand).
**`PgBouncer.setupSandboxed`: Tier A and Tier B together** (feature `0b614d85`, phase 4 of
`specs/service-sandboxing.md`). Opt-in, like `setupHardened` (`setup` and `setupHardened` render the bytes they did and
have the graphs they had): its unit is `sandboxedSystemdConfig`, i.e. `sandboxedHardening` for systemd's directives and
`ExecStart=` passed through `Bwrap.wrapStart Bwrap.bwrapExecutable sandbox`; the `bwrap` install (a new
`Track' (Binary "bwrap")` argument) is a dependency of the `pgbouncer-setup` node, next to pgbouncer's. Same service
node, ref and notes as `setup`. `systemdConfigWrapped h wrap` is the general form (`systemdConfigWith h` is it with
`id`). `sandbox` is `defaultBwrapConfig` plus `--bind /tmp /tmp` (bwrap's read-only root would cover the `/tmp`
systemd gives the service, where the socket goes; the bind hands that same `/tmp` back, so private-or-shared stays
`PrivateTmp=`'s decision), `--unshare-pid` (what no systemd directive gives) and `--unshare-uts`. **Load-bearing:
`sandboxedHardening` is `hardening` without `ProtectHostname=yes`**: that directive has systemd mount
`/proc/sys/kernel/{hostname,domainname}` read-only over the service's procfs, and the kernel refuses a fresh procfs
(bwrap's `--proc`) in a user namespace when a procfs is partly covered: the unit fails with `bwrap: Can't mount proc
on /proc: Operation not permitted` and gives up after its restarts. Found by removing the profile's directives one at a
time (only that one mattered); bwrap's `--unshare-uts` takes its place. The same rule is why the container below needs
`--security-opt unmask=ALL` (podman covers parts of `/proc`). Composition facts seen in the run: systemd's main PID is
`bwrap`; with `KillMode=process` a stop signals bwrap only and the sandbox goes with it (nothing left, checked); the
unprivileged bwrap's user namespace works under `NoNewPrivileges=yes` and an empty `CapabilityBoundingSet=` (pgbouncer
ends with `CapBnd`/`CapEff` 0, `NoNewPrivs` 1). **Run:** Layer 0 (`PgBouncerSpec`): the sandboxed unit's bytes pinned;
the two profiles (everything else default, `sandboxedHardening` = `hardening` minus one line); same service notes as
`setup`; the graph's refs are `setup`'s plus bwrap's install and `setupHardened`'s are `setup`'s; QuickCheck over
config dirs that the sandboxed unit is the hardened one minus `ProtectHostname=yes` with `ExecStart=` behind bwrap,
that after `--` comes the plain `ExecStart=` word for word, and that `systemdConfigWrapped _ id` gives the old units.
Layer 2 (`Test.PgBouncerSandboxSpec`, first in `heavy`, ~10 s with the image cached, ~35 s building it): those bytes as
a **system-scope** unit under systemd 257 as PID 1 in a rootless podman container (Debian trixie, pgbouncer 1.24.1,
Postgres 17, bubblewrap from trixie; `--cap-add SYS_ADMIN SYS_PTRACE --security-opt unmask=ALL`), the ini and
userlist from `renderIni`/`renderUserlist` copied in: the admin console answers, a query is pooled to Postgres
(md5 role and hba, as in the phase-2 run; upstream `127.0.0.1`, the container's loopback has no `::1`), main PID is
bwrap, pgbouncer has its own mount/IPC/user/PID/UTS namespaces and the host's network, a read-only `/` and `/home`
and a writable `/tmp`, and a stop leaves no process; then the same unit with `ProtectHostname=yes` fails with bwrap's
proc error in the journal and nothing serves (kept so a systemd that changes this is noticed). By hand on that unit:
`systemd-analyze verify` clean, `systemd-analyze security` 5.4 MEDIUM (it rates the unit's directives; bwrap's
namespaces are not counted). **Not run:** salmon driving `setupSandboxed` (its file nodes write `/etc` on the host,
which needs root; the files were copied in), a real host or VM (no root, no VM privileges here), another systemd
than 257, a kernel or AppArmor policy refusing unprivileged user namespaces to the service (bwrap would exit non-zero
and the unit fail), the socket shared (`PrivateTmp=no`) under bwrap, a user-scope unit (proves nothing on this host).
**`Hardening` also carries `harden_network_namespace_path :: Maybe FilePath`** (feature `5a2323f5`, §3 of
`specs/netns-traffic-pinning.md`): `NetworkNamespacePath=`, the service joins the namespace that file names
(`/run/netns/NAME` for an `ip netns add` one; `NetNamespace.netnsPath` in the unmerged NetNamespace builtin, PR #346,
gives that path, and its `netns` op must be a dependency of the service node, nothing in the type enforces it). It
is a `Hardening` field, not the spec's separate `Service` field, so that `noHardening` (`Nothing`) covers every
existing declaration with no construction site touched and it sits by `harden_private_network`, which systemd
ignores once the path is set. Written last in `render_hardening`, `%` doubled, never quoted. Load-bearing, from
`systemd-analyze verify` (systemd 259) on hand-written units: systemd keeps quotes literally (a quoted value is
"not absolute, ignoring"), so `quoteArg` must not be used here; a relative path is **ignored with only a warning
and the service starts in the host's namespace**: nothing in salmon refuses one; spaces are accepted unquoted; `%n`
would be expanded as a specifier, hence the doubling. A newline in the path is not guarded (nor in any other
field). **Run:** Layer 0 only (`Test/SystemdHardeningSpec.hs`, extended): the generator now sets the field, so the
existing properties (empty exactly for `noHardening`, one line per field, read-back, same in either scope, appended
to the old section) cover it; plus properties that `Nothing` writes no line and `Just` exactly one, appended last
whatever else is set, and pins of the escaping and of one unit's bytes. The four recipe byte pins from #347
(`PgBouncerSpec`, `HaproxySpec`, `EtcdSpec`, `PatroniSpec`) still pass. **Not run:** a service actually joining a
namespace (needs root to create one in `/run/netns`; in user scope systemd needs unprivileged user namespaces,
which this host's AppArmor denies, so a user unit would prove nothing).
**`Hardening` also carries `harden_bind_read_only_paths :: [BindPath]`** (feature `cb486976`, so a unit joined to
a pinned namespace can see `/etc/netns/NS/resolv.conf` as `/etc/resolv.conf`: `NetworkNamespacePath=` does not do
the bind `ip netns exec` does). `BindPath {bind_source, bind_destination :: Maybe FilePath}`; one
`BindReadOnlyPaths=SRC[:DST]` line per entry, written right after `ReadWritePaths=` (so `NetworkNamespacePath=`
stays last); empty (the `noHardening` default) writes nothing, so every existing unit is byte-identical (the
legacy-renderer properties and the recipe byte pins still pass). `render_bind_path`, load-bearing, found with
`systemd-analyze verify` (systemd 259) on hand-written units: `%` doubled in each part (specifiers are expanded);
`:` is **always** written `\:`, because systemd splits `SRC:DST` on a colon even inside double quotes (`"/a:b":/c`
is refused as "path is not absolute: b"); a part with whitespace, a quote, a backslash, `$` or a backtick is
double-quoted, a backslash written `\\`, and a double quote written `"'"'"` (close, single-quoted `"`, reopen):
systemd **refuses `\"`** in this directive ("Failed to parse BindReadOnlyPaths, ignoring") and drops the line with
only a warning. Every form pinned in `SystemdHardeningSpec` was accepted by `verify` (which only says whether it
parsed, not what path it read). A source starting with `-` would mean "ignore if missing" (not guarded; paths are
meant to be absolute). The source must exist at start, so its writer must be a dependency of the service node. **Run:** Layer 0
(`SystemdHardeningSpec`: the generator sets the field, so emptiness, line count, read-back with a `SRC[:DST]`
splitter and scope-independence cover it; a count property; pins of the escaping and of one unit with
`NetworkNamespacePath=` and a resolv.conf bind). **Not run:** a unit with the directive actually started.
**`Systemd.restartServiceWatching` is the same question for a unit salmon does not write** (one a
package owns: `google-cloud-ops-agent` and its `config.yaml`). `restartService` has no check (it
restarts every pass) and `systemdServiceWatching` writes the unit, so neither fits. Its `check`
(`checkRestartWatching`, judged by the pure `interpretRestartWatch`) is one `systemctl show`
(`ActiveState`, `InactiveExitTimestamp`, under `TZ=UTC LC_ALL=C` so the time parses without knowing
the zone) and a `stat` of each watched file: a file whose **ctime** is in or after the second the
current activation began is a `Failure` naming the path, and `up` is `systemctl restart`.
Load-bearing: nothing is recorded, so no state and no digest of (often secret) files exists anywhere;
ctime, not mtime, because dpkg and `cp -p` put an old mtime on new bytes; `InactiveExitTimestamp` is
taken before any `ExecStartPre=`, so a change during activation counts as after; precision is the
second (all `systemctl show` prints on every version), so `up` first waits (≤2s) until the clock is
past the newest watched change's second, else a write-then-restart in one second restarts twice. A
missing file is not a change; a unit not running is a `Failure` (`restart` starts it), transitional
states and an unreadable start are `Unknown`; `NeedDaemonReload` is not asked (the unit and its
reload are the package's); `down` does nothing. Anything touching the inode (chmod, touch, a package
rewriting the same bytes) is one extra restart, the safe direction; a clock stepped backwards after
the start hides a change until the next restart; a file the unit writes itself must not be watched.
`notes` list the scope and paths only (contents are read at check time), so a changed file shows
through the check, not the representative; callers put the file-writing nodes in its `Track'`. Ref
is `systemd-restart-watching` + (scope, unit). It is new: `restartService` and every existing
declaration render as before. Run: Layer 0 (`Test/SystemdSpec.hs`, "restarting a unit a package
owns…": verdicts, timestamp formats, ctimes of a temp file, the wait, node shape and that notes hold
no content), and once from a repl against this host's systemd 255, read-only: `systemd-journald` with
`/etc/hostname` was `Success`, adding a just-written file was `Failure` naming it, an unknown unit
`Failure "the unit is inactive"`. **Not run**: `up` (a real restart), user scope, a package-owned
unit such as the ops agent, anything under `serve`.
(I6): `EncodeFileContents` also carries `contentFingerprint :: a -> Maybe Text`, a pure,
stable hash of the content an instance would write (`Nothing` by default — the `IO a` instance
keeps it, since its whole point is that content isn't known until the encoder runs).
`filecontents` puts the fingerprint into `notes` when its instance has one, which is what lets a
re-declaration that only changes a node's content register as a genuine
`Salmon.Op.Dag.Representative` change under `run serve` — see `Serve.record`'s `Stale` below —
rather than one indistinguishable from "nothing changed" at all. `Text`/`ByteString`/`String`/
`Aeson.Value` all have one; only the `IO a` hazard instance opts out.

**Failure must not be swallowed.** `Extension.up :: IO ()` has no way to signal failure in its
type — the only way a failure becomes visible to `upTree` (see above) is if `up` *throws*.
`Binary.untrackedExec`, which almost every builtin's `up` goes through via `withBinary`, does this
automatically: it checks the subprocess's exit code and throws `CommandFailed` on non-zero, so
most node authors don't need to think about this at all. The two places that do need explicit
handling:
- Anything built on the lower-level `withBinaryIO`/`CommandIO` (hands back a raw `ProcessHandle`
  instead of a checked result — used where stdin/stdout need redirecting, e.g.
  `WireGuard.privateKey`/`publicKey`) has to check `waitForProcess`'s `ExitCode` itself; use
  `Binary.checkExitCode label` (throws `CommandFailedSimple`).
- A node whose `up` recursively runs its own nested `upTree` (e.g.
  `PostgresMigrations.remoteMigrateOpaqueSetup`'s continuation) must check the returned `Bool` and
  `throwIO` if it's `False` — the outer traversal has no other way to learn the nested one failed.

**No process started for a node inherits the pass's standard input.** Under `run serve` that input
is the command channel (a terminal, a script, a fifo): a child that prompts blocks the pass with
nothing in the reports saying a node waits on input, and competes with the loop's reader for the
bytes (it can eat a `quit`; a line meant for the loop can answer its prompt). `untrackedExec` and
every `readCreateProcessWithExitCode p ""` already give the child a pipe that is closed at once.
The two paths that called a bare `createProcess` did inherit, and now go through
`Binary.detachedStdin`: `untrackedExecIO` (so `withBinaryIO`) and `Daemon.runDaemon`. It replaces
`Inherit` with `/dev/null` (not `NoStream`: a closed descriptor 0 is handed to the child's next
`open`) and leaves a `CreateProcess` that names its input (`UseHandle`, `CreatePipe`) alone. For an
`up`/`check` written outside the library, `Binary.execDetached` is the replacement for
`System.Process.callProcess`, which inherits. With no input to read, a prompt can only fail, so
`Gcp.Core.gcloudProc` appends `--quiet` to every invocation (`quietly`, before any `--`) and the
load-balancer scripts, which call `gcloud` from bash, start with `CLOUDSDK_CORE_DISABLE_PROMPTS=1`.
`Test/BinarySpec.hs` and `Test/DaemonSpec.hs` ask real children what their descriptor 0 is.
**The binary's own descriptor 0** was the gap: `run up|down|tree|dag|query` read the directive
lazily, which closes standard input at its end, so the next file the process opened got
descriptor 0, and a node handing that file to a child as `UseHandle` stdout, with `detachedStdin`
replacing the child's input, had the child's `dup2(/dev/null, 0)` overwrite it before `dup2(0, 1)`.
Seen in the tunnel's Layer 2 test (F12): `kit-issue`'s `wg genkey` wrote its key into a read-only
`/dev/null` (`EBADF`), exited 0, and left an empty `private.key`. `CommandLine.stdinOnDevNull` now
points descriptor 0 at `/dev/null` once the directive is read (`withGraphAndBytes`; `serve` keeps
its stdin). Run: through that Layer 2 test only; no Layer 0 case asks a binary's descriptor 0. Nothing
else in the four packages starts a process another way (no `callProcess`, no other `createProcess`).
`Test/GcpQuietSpec.hs` prepares one sample of every constructor of every `Command "gcloud"` type
under `Nodes/Gcp/` (both load-balancer scopes, every part) and asserts `--quiet` before any `--`, or,
for a `bash -c` script, the disable-prompts export as its first line. It is compiled with
`-Werror=incomplete-patterns` and holds a total match per command type, so a new constructor fails
the build there until it has a sample. Rendered scripts outside `Nodes/Gcp/` carry their own
`--quiet`: `ClickHouse.Backup` renders `Storage.storageCommand`'s argv, and `SreBox.PostgresBackup`'s
upload line was the one call without it (added; this changes the rendered backup script of a
declaration that ships to GCS, a file node whose next `up` rewrites it, with no unit restarted).
Not run against a real project: what each gcloud command does with its default under `--quiet`.

**Inject onto the node that does the work, not onto a node grouping it.** A node built with
`op name (deps [...]) id` (or one setting only `help`/`ref`) has no effect, and `x \`inject\` y`
adds `y` to `x`'s predecessors only: the fold reads all of a node's predecessors as "depends on",
unordered among themselves, so `y` is a *sibling* of the nodes `x` groups. A one-shot pass visits
siblings in listed order (and `inject` lists `y` first), which hid it; a failed `y` did not stop
the work, and `run serve` converges siblings concurrently. `Self` was the first case fixed (the
call is now the node returned). The sweep (feature 492abed7) fixed, edges only:
`PostgresInit.setupPG` (grants and the ownership after the database, a role after the groups and
the database: injected onto `pg-user-grants`/`pg-db-ownership`/`pg-users`, they were siblings;
a grant could run before `CREATE DATABASE`); `Migrator.Ops`' init (the owner's password file was
injected onto `pg-setup`, a sibling of the owner role that reads it; the owner is now
`FS.Generated` by that same secret node, which drops the owner's `pre-existing-file` placeholder
node, the one change to the node set); `Postgrest.postgrestMigratedApi` (migration and init were
both injected onto the effect-less `postgrest` node, siblings of the service and of each other:
now the migration waits for the init and the service's call for the migration, through
`PostgresMigrations.remoteMigrateOpaqueSetupAfter`); `PostgresTls.postgresClientCertAuth` (the
material was a sibling of `ALTER SYSTEM SET ssl...` and the reload under `pg-server-tls`:
`Postgres.serverTlsAfter`); `WireGuardMesh.hostOp` and `WireGuardVpn.serverVpn` (each peer now
waits for `wireguard-server`; a peer on an interface with no key yet is accepted by the kernel, so
this was intent rather than a failure); `Gcp.PostgrestCloudRun` (the entrypoint the Containerfile
copies, and the secrets and grants the revision mounts, were siblings of the build and the
deploy: `CloudRunDeploy.buildPushDeployAfter beforeBuild beforeDeploy`); `GcpToy` tier 1 (the Run
API, repository and account onto `gcp-cloudrun-deploy`, the monitoring API onto
`gcp-cloudrun-alerts`: also `CloudRunAlerts.standardAlertsAfter`/`Monitoring.alertPolicyAfter`,
which put it under each channel too). Each `*After` with `[]` is the old function's graph; the
old injections onto the grouping nodes are kept, so those nodes' edges are as they were. Neither
list of `buildPushDeployAfter` may hold the recipe's own repository node (a self-edge).
**Run (Layer 0 only):** `Test.WrapperOrderingSpec` (six recipes, every working node has the
prerequisite below it on the folded `Dag`, no conflicts) and `Test.GcpToySpec` "tier 1"; all
seven fail against the previous sources. The `ref`/shorthand/`help`/`notes`/`dynamics` of every
node of the six fixtures were compared before and after: identical. Not run: any of these recipes
against Postgres, WireGuard or GCP, and `Migrator` had no graph test then (its `Spec` is exported now, see feature `21fa86ad`).
Left as found: `KitchenSinkMultiSites` (experimental, not built here) injects `mkRemoteDir` onto
the effect-less `uploads-ks-stanza-certs`/`-src` nodes, so the rsyncs do not wait for the
directory; `DNSRegistration.registerMachine` lists its cron task beside the token and key moves, unordered
(not looked into). `WireGuardVpn.clientVpn`'s `128/1 \`inject\` 0/1 \`inject\` pin` (left as found
here; `inject` has no fixity declaration, so it is `infixl 9` and both are siblings under `128/1`)
was fixed later (feature 8d5bfd3c): the `0/1` route now has the pin injected itself, so both halves
of the full tunnel wait for the host route to the server and the tunnel's own packets cannot be
routed into it. One edge added, `0/1 -> pin`; the `128/1` node keeps both of its edges; no `ref`,
`help`, `notes` or `dynamics` changed, so no representative changes. **Run (Layer 0 only):**
`Test.WrapperOrderingSpec` "WireGuardVpn.clientVpn: both full-tunnel routes wait for the server
pin" (fails against the previous source). Not run: `ip route` or `wg`.

**Inject fixity: chained infix `inject`/`overlaid` (feature f3d77d77).** Neither has a fixity
declaration, so both are `infixl 9`: ``a `inject` b `inject` c`` is ``(a `inject` b) `inject` c``,
`b` and `c` both predecessors of `a` and unordered between themselves, not a chain (PR #284 found
it in `WireGuardVpn.clientVpn`, which it fixes; not touched here). The audit read every chained
infix use in `git ls-files '*.hs'` (no operator aliases exist; `foldl inject` is the explicit
"all siblings" form and was not counted). **Fixed, with parentheses** (edges only, no `ref`/`help`/
`notes`/`dynamics` changed, so no representative and no rendered file differs):
`Filesystem.replaceDirectory` (``delete3 `inject` move2 `inject` move1``: the move of `src` onto
`tgt` did not wait for `tgt`'s move to the trash; now ``delete3 `inject` (move2 `inject` move1)``;
users: `KitchenSinkBlog`, `KitchenSinkMultiSites`); `PostgresMigrations`' nested walk at `up`
(``apply `inject` uploads `inject` prepare``: the rsyncs into the directories the preparation makes
did not wait for it; parenthesizing alone would not do, as `collapse` returns the root migration's
upload with the others below it, so each upload is now injected the preparation, in the exported
`remoteMigrationWalk`). Both worked under a one-shot walk only because siblings are visited in
listed order; now a failed preparation/first move blocks what follows instead of letting it run.
**Run (Layer 0 only):** `Test.InjectChainSpec` (the parse itself pinned on three `noop`s;
`replaceDirectory`'s folded graph; `remoteMigrationWalk` with stand-in nodes); the last two fail
against the previous sources. Not run: a real `replaceDirectory` or remote migration.
**Checked, siblings intended, left as is:** `Track.using3` (three independent values; a chain
would put `t3` under `t2`); `TunnelTurnup.turnupOp`'s `hostDocs` (`edgeKey` already stands on
`call`; the redundant sibling edge is the only form that does not declare `edgeKey` again with an
extra predecessor); `DNSRegistration.setupRegistration` (the call reads both uploads);
`VmProvision.provisionedVmReading` (as `provisionedVm`'s `handOff [vm, signedClient]`);
`PgVectorDemo.pgVectorDemo` and `Test.PgVectorDemoSpec` (the index needs the tables and the
embedder, which are independent); `PostgresInit.setupPG`'s `pg-basics` (a role after the groups and
the database, as its haddock says); `Postgrest.postgrestMigratedApi` (the migration already waits
for the init through `remoteMigrateOpaqueSetupAfter`); `GcpToy` `pagePushed`, the Cloud Run deploy
(run API, repository, account), `balancerRecord` (zone and balancer, as its haddock says),
`membership` (group and instance); `QemuPgHaToy.vmUnit` and `trustsTheCa`'s `signed` (client and CA
keys); `CloudRunDeploy`'s `pushed` (build and login); `WireGuardMesh.hostOp`'s `forwarding` (the
forward chain and the NAT rule); `Test.ClickHouseClusterSpec` (connected and visible under the
database); `DotFixture.childO` (two overlays, as its comment says);
`PostgresReplicationFixture.primaryOp` (the replication user carries its own server track);
`Nginx.setup` (configuration files, which make their shared directory, and the package). Already
parenthesized: `Test.ClickHouseSpec`, `Test.PeerDBSpec`. **Ambiguous, not changed:**
`PostgresReplicationFixture.standbyOp`: the passfile and the package are siblings, but the passfile
is chowned to `postgres`, a user the package creates, so it may have meant the chain (the Layer 3
port bakes postgres into the rootfs, which hides it).
**What a fixity declaration would change (not added; the owner's call).** An explicit `infixl 9`
changes no parse and only documents this. An `infixr 9` for both would turn every
unparenthesized chain above into a chain: `Track.using3` would make `t2` depend on `t3`; the
"siblings intended" sites would each gain one edge between their siblings (`uploadPem` after
`uploadToken`, `vm` after `signedClient`, `tables` after the embedder, the groups after the
database, `built` after `loggedIn` in `CloudRunDeploy` and `GcpToy`, the repository after the
account in the Cloud Run deploy, the zone after the balancer, the group after the instance, the
CA trust after the bridge address, one key after the other, the forward chain after the NAT rule,
`commonLeaf` over `realNoop` in `DotFixture`, the configuration after the package in `Nginx`, the
passfile after the package in `standbyOp`), mostly harmless serialization, but several of those
nodes are declared elsewhere without that edge (`GcpToy`'s `repository spec`, under the page's login), and
`hostDocs` would declare `edgeKey` again with `call` injected; `clientVpn` (if #284 has not landed)
would get the chain it wanted. Precedence below 9 also changes how a chain mixes with other
operators (``a `inject` b <> c``); none was found. `Test.InjectChainSpec`'s first case pins the
current parse, so a fixity change fails it on purpose: re-read this list then.

## The seed → spec → ops CLI protocol

Every salmon binary (see `salmon-apps/src/Migrator.hs` as the worked example) exposes two
subcommands via `Salmon.Builtin.CommandLine.execCommandOrSeed`:

```sh
my-salmon config <seed-args...>          # seed (human/CLI-friendly) -> JSON-encoded directive on stdout
my-salmon run up|down|tree|dag           # reads a JSON directive on stdin, expands it into an Op graph, executes/prints it
my-salmon run up --phase build           # only the nodes marked build (inBuildPhase) and their dependencies; see Op/PassPhase.hs
my-salmon run serve                      # reads a stream of seed declarations on stdin, converges after each
my-salmon run serve --follow DIR --label L [--label L]... [--follow-base S] [--follow-debounce S] ...
                                         # the same loop, also fetching documents from DIR (pull mode)
my-salmon run serve --follow DIR --label L --follow-cache CACHE [--follow-refuse-older]
                                         # ... replaying CACHE's last applied document when DIR is unreachable at startup
my-salmon run serve --follow git+URL#BRANCH:SUBDIR | https://host/path | dns:ZONE | s3://B/P | gs://B/P --label L
                                         # the other registries (Salmon.Actions.Follow.Registry), chosen by the address's shape;
                                         # --follow-timeout S, --follow-workdir DIR, --follow-bucket-endpoint URL are theirs
my-salmon run serve --follow REG --label L --follow-key [LABEL=]PUB.jwk [--follow-key PUB2.jwk] [--follow-accept-unlabelled]
                                         # ... requiring every document (cache replay included) to be a signed envelope one of
                                         # these keys signed (Salmon.Actions.Follow.Signature); without --follow-key, unsigned
my-salmon run serve --listen PATH        # the same, also accepting the line protocol on a unix socket at PATH
my-salmon run serve --http PATH          # the same, also serving HTTP on a unix socket at PATH:
                                         # GET /dag /status /history /help/seed, POST /command[?async],
                                         # GET /events[?since=N&stream=..&origin=..] (SSE; --events-ring N),
                                         # GET / (the web UI; forward the socket to a TCP port to open it)
my-salmon run serve --http-tcp HOST:PORT --tls-cert FILE --tls-key FILE --token-file FILE
                                         # the same HTTP over TCP with TLS, every request needing
                                         # `Authorization: Bearer <token>`; all three files or it refuses;
                                         # a browser signs in at /auth for a session lasting
                                         # --session-lifetime S (12h) / --session-idle S (1h, an open stream is use)
my-salmon run serve --status-sink PATH|URL [--status-sink-interval S] [--status-sink-host NAME]
                                         # the same, also writing this host's status document to PATH
                                         # (atomically) after every pass and injection, and every S seconds;
                                         # `host` is NAME, else `uname -n`
salmon-fleet status DIR [--label L] [--stale S] [--json]
                                         # one line per host from a directory of such documents; reads only
salmon-tui PATH                          # a terminal over --http PATH: /dag once, /events live, `:` to type a command
salmon-tui https://HOST:PORT --token-file FILE [--cacert FILE]
                                         # the same over --http-tcp, pinning FILE's certificate when given
salmon-fleet keygen --out FILE [--alg K] # a signing pair: FILE (JWK, 0600) and FILE.pub (for --follow-key); K is ed25519
                                         # (default), p256, p384, p521, rsa2048, rsa3072 or rsa4096
salmon-fleet sign --key FILE [--label L] < doc.json  # the document wrapped in a signed envelope, on stdout (or --out FILE); --label puts the label inside what is signed
```

Typical usage pipes them together: `my-salmon config 123 | my-salmon run up`. This split exists so
that config generation (which may be impure/human-parametrized) and execution (which must be
IO/hermetic and is meant to run unattended, e.g. on a remote box) are distinct, independently
inspectable steps — the JSON directive is the contract between them. `run tree` prints a
human-readable dependency tree (`Actions.Help`); `run dag` prints Graphviz dot output
(`Actions.Dot`); `run down` tears the directive's graph down (`downTree`).

`run up`/`run down`/`run serve` take `--json` (milestone 1 of `specs/generic-server.md`): the
binary's text reporters are replaced by one JSON object per line on stdout, flushed per report,
so `run up --json | jq` streams. `Salmon.Reporter.Tagged` is the whole of it — a `Tagged` sum of
the four report streams (`Serve.Report`, `UpDown.Report Extension`, `Upkeep.Report Extension`,
and, since the status sink needed to see it, `Follow.Report`)
tagged by `stream` (not `origin`, which names who typed a command), the four `ToJSON` instances (orphans, kept together there because the two
parametric streams are only encodable at `Extension`, which `UpDown` cannot import), and two
reporters over the sum: `reportTexts`, which dispatches back to the four text reporters
unchanged, and `reportJSONLines`. `CommandLine` builds exactly one `Reporter Tagged` per run and
`contramap`s it into the two the drivers take, so `--json` is a choice of reporter and not a
second reporting mechanism; the `Reporter` stays contravariant and text output is byte-identical
without the flag. Every object has a `kind` (constructor, kebab-cased), a `ref` as
`{short, full}` (`Op/Ref.hs`'s `shortRef`, moved there from `Query` for this) where the report is
about one node, and named fields; a nested report (`Upkeep.Acted`, `Serve.Tended`) reuses the
inner instance under `report`. Report text is public and encoded verbatim, per the spec's
decision. `Test/ReportJsonSpec.hs` holds a golden object per constructor of all four streams, and one for
the status sink document.
A fifth constructor, `FromNode`, carries what a node says while it works (`Builtin/NodeLog.hs`), on the `output` stream.
Not covered: a node's own `Binary.Report`s (handed a `reportPrint` by the recipe, printed as
text regardless; the lines of a *streamed* command are the exception, they are `FromNode`), and sequence numbers
(a later milestone).

`run serve --json-log FILE` (`ReportTextJsonLog`) is both: the text reporters on stdout as without
a flag, and `reportJSONLines` on FILE (opened for appending before anything is bound; an unopenable
path exits 1) composed beside them with `reportBoth` into the loop's one `Reporter Tagged`, so the
file holds exactly the objects `--json` would print — node output, follow stream and status sink
triggers included. It excludes `--json` (an optparse `<|>`, so giving both is a parse error), and
`run up`/`run down` do not take it; `taggedFor` maps it to the text reporter and `serve` adds the
file. The handle is never closed (each report is flushed; the process ends with the loop). It is a
`ReportFormat` constructor rather than a new `RunServe` field so the positional constructor did not
grow. Run: the parse cases (`Test/ServeJsonLogSpec.hs`) and one `salmon-ops-serve-fixture run serve
--json-log` by hand (text on stdout, 11 parseable lines in the file, `serve`/`updown` streams).
Not run: with `--listen`/`--http`, follow or a status sink attached.

**`Salmon.Reporter.UpDownText`** is the readable text reporter for `run up`/`run down`
(`Reporter (UpDown.Report Extension)`), opt-in: a binary passes `UpDownText.reportText` where it
passed `reportPrint`, whose output (the derived `Show` of the report and its `Act`) is unchanged,
so nothing that parses it breaks, and every binary in `salmon-apps` still passes `reportPrint`.
One line per report: the kind (the JSON `kind`, padded to 7), `#` + `shortRef` (what a `#`
selector matches), `shorthand: help`, and after ` -- ` the exception's `show` (as the JSON
`error`), the instruction, or the dropped count. Every control character but a tab in those is
escaped (`showLitChar`), so one report is exactly one line; it is for people, not to parse
(`--json` is the machine form). `Test/UpDownTextSpec.hs`: a golden line per constructor,
QuickCheck properties (one line, kind agrees with the JSON `kind`, `#shortRef` second, clean help
verbatim), and a real `upTree` over three nodes printing six lines. Layer 0 only; no binary was
switched to it, so no `run up` of a shipped binary was run with it.

`run serve` is the odd one out: it reads *seeds* (not a directive) as command lines, one
declaration per line, and keeps converging a `Salmon.Actions.Serve.World` across all of them —
see `Actions/Serve.hs` above for the state it maintains. Its input language is:

```
up <seed args...>      # declare this seed up (added to the active set)
only <seed args...>    # declare this seed up and retire every other one
down <seed args...>    # retire this seed (its nodes go down unless another seed still wants them)
clear                  # retire every seed
converge               # re-attempt whatever hasn't converged (e.g. after fixing what made it fail)
supervise on|off       # whether to tend nodes while the loop is idle (default on)
status | history       # dump the per-node state (first line: `mode: interactive|following|replay`) /
                       # the seed+graph history (each entry annotated [loaded <file>] or
                       # [fetched <registry> label=.. id=.. sha256=..] unless typed)
fetch                  # (--follow) fetch the followed documents now, ladder forgotten, and apply
                       # whatever is pending without waiting out the quiet window
quit                   # leave the loop, changing nothing on the way out
```

Seed args are parsed with the binary's own `ParseRecord seed` — the same words that would follow
`config` — so a seed is identified by the directive it configures to, not by its spelling.
`--listen PATH` (beside `--max-concurrency`/`--no-autoconverge`/`--json`) accepts the same lines
on a unix socket from any number of clients, each answered on its own connection as JSON lines;
see `Actions/Serve/Socket.hs` above and `resources/serve-supervision.md` §13. `--http PATH` serves
the same world over HTTP on a second socket — `curl --unix-socket PATH http://x/dag`, and
`POST /command` with a line as the body — see `Actions/Serve/Http.hs` above and §14.
`--http-tcp HOST:PORT` puts the same HTTP on a network, and only with `--tls-cert`,
`--tls-key` and `--token-file` all given — there is no plaintext option — see §14's "Reaching
it over the network".
`--status-sink PATH` writes the host's status document there after every pass and injection and
on a timer — see `Actions/Serve/StatusSink.hs` above and §12's "Status flows back" — and
`salmon-fleet status DIR` folds a directory of them.
`--once` (`Serve.Ending`: `UntilQuit`, every version before it, | `AfterFirstPass`, through
`serveSayingEnding`) is a one-pass session for a release script: the loop ends once the command
that ran the first convergence pass is done (a declaration's auto-converge, an explicit
`converge`, a fetched batch), leaving whatever is queued behind it unread — a piped script's
later lines and the rest of a `load`ed file included, so exactly one pass runs — and the process
exits 0 only when that pass's `ConvergeStop` was `ok` with 0 left; 1 when it was not, or when
input ended / `quit` came before any pass. The verdict is read off the loop's own report stream
in `CommandLine` (no new `Report` constructor, so the JSON stream, openapi and goldens are
unchanged; the loop emits no `Stopped` on this exit). It starts with supervision off: there is
no "between passes" in a one-pass session, and a node tended while declarations wait under
`autoconverge off` would be acted on outside the pass being judged. `--linger SECONDS` (only
with `--once`; refused otherwise) keeps the brackets of `--listen`/`--http`/`--http-tcp`/the sink
open that long after the loop returns: reads answer from the final `World` (the accessor
outlives the loop), `POST /command` answers 503 (the HTTP producer is gone), nothing is tended.
*Run:* `ServeSpec`'s five `--once` cases (queued input unread, a failed pass, `autoconverge off`
then `converge`, a `load`ed file stopped mid-way, no pass at all), and by hand with
`salmon-ops-serve-fixture run serve --once [--http P --linger N]` (exit codes, a `curl` read
during linger). *Not run:* `--once` with `--follow` (the first fetched batch is the pass; an
unreachable registry with no cache means no pass, so the loop waits for stdin/`quit`), and
`salmon-tui` against a lingering socket.
`salmon-tui PATH` is a terminal client of
`--http PATH` (and `salmon-tui https://HOST:PORT --token-file FILE [--cacert FILE]` of
`--http-tcp`) — see `Client/Http.hs`/`Client/Model.hs` above and §14's last paragraph.

`--no-supervise` and `--up-directive FILE` (repeatable) are `CommandLine.StartupOptions`: the lines
`supervise off` then `up-directive 'FILE'` (each path through `Serve.quoteArg`, so any name
survives `tokenize`), pushed by `Serve.linesProducer` under `Origin "startup"` before any other
producer runs — every producer, stdin, sockets, HTTP and the follower alike, is `Follow.gated` on
it, the same device that puts the fetcher's first round ahead of stdin. They are the commands as if
typed: an `--up-directive` converges at once unless `--no-autoconverge` holds it, history says
`[via startup]`, a later `supervise on` is obeyed, and a missing FILE exits 1 before anything is bound.
It pushes no `Eof` (nobody waits for that origin to hang up). The flags do not change how the loop
ends: with no `--listen`/`--http`, stdin's end still ends it after the start-up lines are handled,
so a service keeps stdin open or gives a listener. `--once --up-directive F` is "apply this
directive in one pass and exit with the verdict": the directive's auto-converge is the one pass,
`--no-supervise` is redundant there (`--once` already starts with supervision off), and a second
`--up-directive` is never read (its line is queued behind the pass), so several directives under
`--once` must be one file. With `--no-autoconverge` the pass waits for a typed `converge`. *Run:*
`ServeSpec`'s parse, `quoteArg` round-trip, start-up-first and `--once --up-directive` cases (the
last two wire `linesProducer` + a gated stdin over `serveProducers`/`serveSayingEnding`, not
`execCommandOrSeed`), and `salmon-ops-serve-fixture run serve --no-supervise --up-directive F` by
hand. *Not run:* with `--follow`, `--listen` or `--http`.

To build one of these binaries: define a `seed` type, a `directive`/`Spec` type (`FromJSON`/
`ToJSON`), a `Configure IO seed Spec`, and a `Track' Spec` that turns a `Spec` into an `Op` by
composing builtin nodes and/or recipes.

## Naming/vocabulary from the salmon-core README

- **builtins**: mostly atomic nodes, DAGs with small diameter (this is `salmon-ops/.../Nodes/`).
- **recipes/apps**: combinations of builtins; many equivalent graphs may be valid.
- **configs**: user-provided choices, evaluated on the commanding machine.
- **setup**: machine-rationalized, evaluated on the local (target) machine.
- **prefs**: conventions parametrized by domain/service.

## Things to be careful about in this working tree

The working directory contains many *untracked* directories (`git-repos/`, `images/`, `secrets/`,
`certs/`, `tls/`, `jwk-keys/`, `ssh-keys/`, `tokens/`, `wg-tmp/`, `working/`, `acme/`, etc.) that
are scratch space, cloned dependency repos, or credential material for the author's personal
infra — not part of the `salmon` project itself. `git ls-files` is the source of truth for what's
actually part of this repository (the cabal packages above, the Rust workspace under `rs/`,
and root-level `README.md`/`cabal.project*`). Don't read from or write into those directories
unless a task explicitly concerns them.

## `SreBox.MicroDNS` (self-signed cert lifetime and restarts)

microdns's cert was self-signed with openssl's default 30 days, and its unit was a plain `systemdService`: a
renewed cert was copied to `/opt/rundir/microdns/` but the running service (it reads cert, key and HMAC secret once,
at start) was never restarted, so the box served the expired cert and the ACME DNS-01 POST failed with
`CertificateExpired`. Now the cert is signed for 365 days (`Certificates.selfSignForDays`; plain `selfSign` keeps
its argv, so other callers are unchanged) and the unit is `systemdServiceWatchingKeyed [cert, key, secret]`
(keyed: the key and secret must not have a plain digest in the world-readable unit). Run: build only, and the
openssl argv by hand (gives a 365-day cert); deployed to the box with the watching unit, which then served the
renewed cert. The 365-day cert itself is only made once the current 30-day one nears expiry (or is moved aside).

`SreBox.KitchenSinkMultiSites` had the same defect: renewed ACME certs were copied to each stanza's `cert.pem`/`cert.key`
under `/opt/rundir/ks/services/` but the plain `systemdService` never restarted kitchen-sink, which loads them at start,
so dicioccio.fr kept serving the old Let's Encrypt cert. Its unit now watches every stanza's cert and key plus the
fallback (or last-resort) pair, keyed. A renewal restarts the one process serving every site (a short outage for all of
them). Run: deployed to the box (2026-11-12); dicioccio.fr then served the renewed cert.

## `SreBox.DnsFanout` (one name, several A records, for several nginx LBs; feature `61f4c7ea`)

Step 4 of `specs/pg-ha-control-plane.md`'s plan, §6's "DNS fan-out first": one name answered with every
load-balancer box's address, clients choosing among them. Pure; the nodes that publish it are the existing ones.

- **Why not `SreBox.DNSRegistration`.** microdns keeps one *dynamic* record per name: `POST /register/auto/NAME`
  (and `/register/a/...`) replaces every earlier dynamic record of that fqdn (`insertRR` in microdns's
  `DynamicRegistration`, read on GitHub, 2026-12-17). Two LB boxes running the registration cron for one name would
  take turns each minute, not add up. So `DNSRegistration` is unchanged and a fan-out name is not registered
  dynamically; it goes into microdns's **zone file**, whose `A` lines for one name microdns answers together.
- **microdns.** `zoneWithFanouts fanouts base` appends, per fan-out, a `-- salmon fan-out: NAME.` comment and one
  `A NAME. ADDRESS` line per address to the zone text a caller already passes (`microdns_cfg_zonefileContents`).
  No fan-out returns `base` unchanged (byte for byte), so a caller that adds none renders what it rendered. microdns
  reads the zone once, at start: a deployment whose fan-out changes should set `MicroDNS.unit_watch_zone` (which
  rewrites the unit's watch line once, so one restart when turned on). Not done for anyone here: there is no caller.
- **Cloud DNS.** `cloudDnsRecordSet zone ttl fanout` is one `CloudDns.RecordSet` of type A holding every address, for
  the existing `CloudDns.recordSet` (whose check compares data as a set, and whose effect site is name+type: it
  takes over what is there).
- **Canonical.** Addresses are parsed strictly (dotted decimal, no leading zero, each octet <= 255), sorted
  numerically and deduplicated, so instance order or a repeated address changes neither the zone lines nor the record
  set (nor, so, any `notes`). Refusals (public text): no address, a non-IPv4 address, an empty/over-long label or
  name, a character outside `[A-Za-z0-9_-]`, a `*` that is not the whole leftmost label, and two fan-outs for one
  name (`fanoutsProblems`). IPv6/AAAA is not supported.
- **The LBs.** `FrontLb` (a name, `[LbInstance label address]`, one `Nginx.NginxConfig`): `frontFanout` is the
  instances' addresses under the name, `frontInstances` pairs every instance with the same config (each box runs
  `Nginx.setup` on it, unchanged), `frontProblems` adds two instances with one label or one address, and no vhost
  whose `server_name` is the name (nginx would answer with its default server). Nothing here decides an instance is
  dead or drops it from the list; VRRP/keepalived stays future work.

**Run:** Layer 0 only, `Test.DnsFanoutSpec` (24 cases, QuickCheck properties also at 1000 tests): the zone lines and
their order, the appended zone, the wildcard, the refusals, the JSON round trip, the IPv4 parser (render/parse
identity, >255 and leading-zero refusals), the record set and `CloudDns.interpretRecordDescribe` taking the live set
in another order as `Success`, the record data equal to the zone lines' addresses, order/repeat invariance of both
renderings, and the front-LB derivation and refusals. **Not run:** microdns loading a zone with these lines (its
parser's `A` syntax and multi-record answers were read in its source, not exercised), any `dig` against it, nginx
on two boxes, any Cloud DNS call. `salmon-control-plane` (next section) uses `frontProblems`,
`cloudDnsRecordSet` and the `Fanout` type; `zoneWithFanouts` still has no caller.

## `salmon-control-plane` (`ControlPlane.{Seed,Gen,Spec,Ops}`, feature `459c95e2`)

Phase 5 of `specs/pg-ha-control-plane.md` (§4), first slice: one JSON declaration (`config --file F`, explicit
enumeration, relative binaries read from the file's directory) unfolded into a `SreBox.PostgresPair` with its
`PostgresPairPrereqs`, `SreBox.AppInstance` instances, nginx boxes and Cloud DNS fan-outs. The split mirrors
Migrator's, with the derivation in its own pure module (`ControlPlane.Gen.gen :: SelfPath -> ControlPlaneSeed ->
Either [Text] Plan`; `problems` collects every refusal, including the recipes' own `securityProblems`,
`bouncerProblems`, `Prereqs.validate`, `App.instanceProblems` and `DnsFanout.frontProblems` on what was derived).
The directive is a sum: `ControlPlane Plan` on the commanding machine, `AppTarget AppInstanceSetup` and `LbTarget
LbSetup` for the self-calls (the binary is what runs on the app and LB machines).

- **One role and one database per application, not per instance.** The spec sketched per-instance roles; one
  database's tables are owned by one role and `PostgresPairPrereqs` grants nothing to another, so N roles would be
  N logins of which one can read the data. Role = app name with `-` as `_`; database declared or the role's;
  passfiles `DIR/ROLE.pgpass` under `cp_member_passfile_dir` (members) and `cp_app_passfile_dir` (app machines),
  pre-provisioned. Two apps colliding on a role or on a database are refused.
- **Every bouncer routes every application's database** (alias = name = the database), appended to
  `bouncer_more_databases`; one already routed under that alias is left alone, routed to another dbname is refused.
  Moving an instance to another bouncer is then an edit that changes no bouncer.
- **An instance's bouncer**: its pin (`inst_bouncer`), else the pair's bouncers in turn, in declaration order, over
  the app's unpinned instances (`assignBouncers`). Dropping an unpinned instance can move the ones after it (their
  connection string changes, so they restart): pin to avoid that. Instances are `APP.LABEL`, the label declared so
  that it survives others coming and going.
- **hba clients**: every bouncer as the members see it (`ba_for_members`, else `bouncer_ssh_host`); the apps
  connect to `ba_for_apps`, else `bouncer_ssh_host`.
- **LB boxes**: one `LbSetup` for all (a vhost per app, upstreams every instance at `app_http_port`, sorted so
  instance order renders nothing different). On the box: `Nginx.configFiles` plus `justInstall nginx`, then
  `Systemd.restartServiceWatching` of the package's `nginx.service` over the vhost files, **not** `Nginx.setup`
  (which restarts on every pass). A dropped vhost's file stays (as with `Nginx.configFiles` anywhere). Plain HTTP
  to the instances; no TLS at the LB.
- **DNS** (optional `cp_dns`, an existing Cloud DNS zone): one A record set per app name holding every box's
  address, each injected after every box's node, so a name is published after what it points at is configured.
  Boxes do not wait for instances (nginx answers 502 meanwhile).
- **Order**: each instance's remote call after `pairWithPrereqs` (via `appInstanceOnPair`'s `after`); nothing else.
- Self-calls use `Ssh.noClientOpts` (no per-machine identity or known-hosts file yet) and `tmp` under the login's
  home; the logins need passwordless sudo.

**Run:** Layer 0 only, `Test.ControlPlaneSpec` in `salmon-apps-test` (44 cases; QuickCheck properties also at 1000
tests): the example's roles, routes, assignments, connection strings, vhost golden, zone lines, JSON round trips;
14 refusals; the folded deployment (no conflict, each remote call on the pair, each record set after every box) and
the box's graph; properties over generated seeds (unfolds, every instance resolves on the derived pair, pins kept and
the rest balanced within one, routes only added, upstreams = instances whatever their order, fan-out = boxes'
addresses, round trips, folds without conflict). By hand: `config` on an example file, `run tree` of the deployment
and of an `LbTarget`, a refused declaration naming both of its problems; the rendered vhost text passed `nginx -t`
in `nginx:alpine` (podman, no network). **Not run:** anything against a machine: the pair, the pushes and
self-calls, an app connecting through a bouncer, nginx on a box, a Cloud DNS call. **Not done:** the Patroni tier
(the owner's choice for real traffic; since done as a second declaration shape, see "`cp_patroni`" below), monitoring
(phase 7), microdns publication of the fan-out, per-machine ssh options.

### `cp_profile`: a hardware profile and its tier (`ControlPlane.Seed.HardwareProfile`, feature `8ca82400`)

Phase 6 of `specs/pg-ha-control-plane.md` (§3). An optional `cp_profile`: `profile_tier` (`"shared"` or
`"dedicated"`) and optional `profile_pg_settings` (a map), `profile_bouncer_max_client_conn`,
`profile_bouncer_default_pool_size`, `profile_app_instance_count`. Data, not a code fork: both tiers go
through the same recipes, and two profiles alike but for the tier give the same plan.

- **Sizes go where the recipes already take them** (`Gen.profiled`, inside `derivedPair`): the settings
  under the pair's own `pair_server_settings` (a key the pair declares keeps its value), the pool sizes
  on every bouncer that leaves its own unset. `defaultReplicationTuning`'s sizes are reached through
  the same map. No profile, or one with nothing to give, leaves the pair as it was (an absent field
  stays absent).
- **The tier decides where an instance may run** (`Gen.tierProblems`): `dedicated` refuses two
  instances of the deployment on one machine and an instance on a member's or a bouncer's machine;
  `shared` refuses nothing (today's behaviour). Machines are compared by name (`inst_ssh_host` against
  each other, the members' `member_host`/ssh host, the bouncers' ssh hosts): one machine under two
  names is not caught, and other deployments on the machine cannot be seen from one declaration.
- **The instance count is a check**, not a generator: each application must enumerate exactly that
  many instances (instances stay enumerated, each with its machine).
- Refused besides: a non-positive count or size; what the recipes refuse on the result (a pool above
  the client limit through `bouncerProblems`, a bad setting through `settingsProblems`).
- **No invented numbers.** Neither tier carries default sizes: a `shared_buffers` larger than the
  machine keeps PostgreSQL from starting after the restart the setting asks for, and a pool size is
  bounded by `max_connections` across databases, so the values are the operator's to write. The plan
  carries no tier (it is checked at `config` time only; a hand-written directive is not checked
  against one).
- **A declaration without `cp_profile` gives the same directive bytes** (a fixture captured from the
  binary before this change, `test/fixtures/control-plane-directive-before-profiles.json`, compared in
  `Test.ControlPlaneSpec`). The seed's own `ToJSON` gains `cp_profile` (`null`); the seed's JSON is not
  the directive.

**Run:** Layer 0, `Test.ControlPlaneSpec` (`-p ControlPlane`, 103 cases with the Terraform spec, also at
`--quickcheck-tests 1000`): the byte fixture; sizes reaching the member script, the bouncers and the
nodes' notes; declared values winning; an empty shared profile giving the plan of none; the two tiers
alike giving one plan; tier JSON; 7 refusals and one acceptance; properties (no profile or an empty one
derives the plan of none, no directive carries the key without a profile, declared wins and the
profile fills, a profile changes no node's ref and folds without conflict, `dedicated` refuses exactly
the shared machines and `shared` none, the instance count, JSON round trips). By hand: `cmp` of
`salmon-control-plane config` and `salmon-pgpair config` output from master and from this branch
(identical), and `config` of a dedicated declaration (accepted) and of a refused one naming both its
problems. **Not run:** anything on a machine; no profile has sized a live member or bouncer. **Not
decided here** (owner questions from PR 364, unchanged): one role per application or per instance,
round-robin or label-hash bouncer assignment, a Patroni variant for the app tier (the profile sizes the
pair only; a Patroni cluster would take the same values once the seed has one).

### `cp_terraform`: machine addresses from a captured `terraform output -json` (`ControlPlane.Terraform`, feature `7a797aee`)

Step 2 of `specs/terraform-integration.md`. An optional `cp_terraform` in the declaration: an `OutputsHandle`
(`tf_outputs`, with its name mapping) and `tf_addresses`, bindings `{"member": "A"|"B" | "bouncer": NAME | "app":
APP, "instance": LABEL | "lb_box": LABEL, "field": F, "output": NAME[, "index": I]}`. Bindable fields:
`member_host`, `member_ssh_host`, `bouncer_ssh_host`, `ba_for_members`, `ba_for_apps`, `inst_ssh_host`,
`inst_lb_host`, `box_address`, `box_ssh_host`; anything else is refused, as is a field bound twice.

- **Override, else read, on the JSON.** `loadSeedWith` reads the file as a `Value`, reads the captured outputs
  (relative path: from the declaration's directory; `config --terraform-outputs PATH` replaces the file), fills
  each bound field the declaration leaves out or writes `null` (`fillAddresses`), then decodes the seed. Done on
  the JSON because the fields are required `Text` in `Pair.Member`/`Pair.Bouncer`/... and those types are
  shared with `salmon-pgpair`: no type changed. A written field wins and its output is not looked at (a hand
  override works while an output is missing). `ba_for_*` for a bouncer with no `cp_bouncer_addresses` entry adds
  one. After filling the seed is the hand-typed one, so `Gen.gen` (unchanged, does not read `cp_terraform`)
  derives and refuses as usual, and the directive is byte-identical to the hand-typed declaration's.
- **Refusals** (all collected, at `config` time, naming the machine, the field, the output and the file): a
  missing output, a sensitive one (an address is not a secret, `SensitiveRefused`), not a string, `index` on a
  non-list or out of range, an empty value, a machine the declaration does not have. No value of the document is
  in any of them beyond the type decoder's message for a non-sensitive output.
- A declaration without `cp_terraform` loads as before (the error text of a malformed file now comes from
  decoding a `Value` first). The seed's `ToJSON` now has a `cp_terraform` key (`null`); the seed's JSON is not
  part of the directive.

**Run:** Layer 0, `Test.ControlPlaneTerraformSpec` in `salmon-apps-test` (`-p ControlPlane`, 81 cases with
`Test.ControlPlaneSpec`, also at `--quickcheck-tests 1000`): filling the example's addresses gives the
hand-typed seed and plan; overrides, `null`, optional fields, the added bouncer entry, list elements, the
handle's renaming; 13 refusals, every refusal reported, no sensitive value in one; `loadSeed`/`loadSeedWith` through temporary files
(relative captured path, `--terraform-outputs`, a missing file, the flag without `cp_terraform`, an old
declaration); properties over generated seeds (left-out addresses read back give the hand-typed seed and plan,
with renamed and list outputs; with every address written nothing is read; filling is idempotent; a declaration
without the key decodes as before; binding JSON round trip; no sensitive value in any refusal). By hand: `config`
of a declaration with member, bouncer and box addresses left to a fixture outputs file printed the same bytes
as the hand-typed declaration; a short outputs file was refused naming four bindings. **Not run:** no
`terraform` binary, no output document from a real root; the live `terraform output -json` variant (step 3)
is not done.

### `cp_patroni`: the Patroni variant (`ControlPlane.Patroni.{Seed,Gen,Ops}`, `ControlPlane.Front`, feature `589890d7`)

The owner's answer on PR 373 ("file a Patroni card"): a declaration with a `cp_patroni` key (and no `cp_pair`) has
a Patroni cluster as its database tier. Same applications, load balancers, DNS fan-out and profile as the pair's
declaration (`ControlPlane.Gen`'s derivations, now taking their parts: `lbSetupFor`, `planLbs`, `planDns`,
`appListProblems`, `lbProblems`, `profileProblems`, `tierProblemsOn`; the box and DNS nodes moved to
`ControlPlane.Front`, unchanged). Four new `Spec` constructors, appended (the others' encoding unchanged):
`PatroniControlPlane PatroniPlan`, `PatroniMemberTarget MemberSetup`, `PatroniBouncerTarget BouncerSetup`,
`PatroniHaproxyTarget HaproxySetup`.

- **Nothing names a leader.** Each member is a self-call running `Patroni.patroniMember` (`patroniConfigOf`: every
  member renders the same `patroni.yml` but for its name and addresses, property-tested).
- **HAProxy on its own boxes** (owner's answer on PR 388, "Separate HAProxy boxes"): `cp_haproxy_boxes`, each
  `hb_name`, `hb_ssh_user`, `hb_ssh_host`, optional `hb_for_members` (the source address members see; the role's
  `pg_hba` lines name it), `hb_for_bouncers` (what bouncers connect to), `hb_listen_port` (5000). Each box is a
  self-call (`haproxyTargetOp`) running `Haproxy.setup`, one listener on `*` asking `/primary` of every member;
  every box renders the same `haproxy.cfg` but for its name and port. Each bouncer machine (`bouncerTargetOp`) now
  runs only `PgBouncer.setup`, every database to its box's listener through `PgBouncer.leaderUpstream`. A failover
  changes no file. `pb_for_members` is gone (members no longer see bouncers); the `pg_hba` lines are per role and
  **HAProxy box** (TCP passthrough: the member sees the box). A box and a bouncer may share a machine on distinct
  ports (same port refused).
- **A bouncer's box: one, by hash of its name** (`haproxyOfBouncer`: the rendezvous hash over box names keyed by
  the bouncer's name, the same `labelHashBouncer`), unless it pins one (`pb_haproxy`). Chosen as the conservative
  form: `UpstreamDb`/`leaderUpstream` carry one host, and PgBouncer's multi-host `host=a,b` would be a new
  rendering and a version dependency. Cost: a box that is down takes its bouncers' traffic with it until the
  declaration pins them elsewhere or drops the box (removing a box moves only its bouncers, property-tested).
  Owner question on PR 388: list every box in PgBouncer's `host=` instead.
- **HAProxy's `maxconn`** (global and per member) is what *every* bouncer may open (sum of `default_pool_size` times
  the roles over the bouncers, 100 minimum), so one box left alone never queues what PgBouncer may open, and moving
  a bouncer between boxes changes no box's file (tested).
- **No `16/main` from the package**: every member package is installed after a postgresql-common drop-in
  (`/etc/postgresql-common/createcluster.d/salmon-patroni.conf`, `create_main_cluster = false`), since Debian's
  `postgresql-V` otherwise creates and starts `V/main`, whose data directory Patroni would adopt. A machine where
  that already happened keeps it (nothing removes a data directory); drop it by hand. The drop-in's effect was
  read from postgresql-common's documentation, not observed.
- **Roles and databases**: one per application (owner's decision, as the pair variant). On each member, after
  Patroni, `patroni-cluster-applications` runs the pair's own statements (`Prereqs.applicationStatements`, extracted
  from `applicationsScript` without changing its text) through `runuser -u postgres -- psql`, only if
  `pg_is_in_recovery()` answers `f`; `t` does nothing and succeeds (as the pair's replica does), anything else (no
  answer) fails. Each role's `pg_hba.conf` line per HAProxy box (as the members see it, `Prereqs.hbaLines`) is appended
  to the declared `cluster_pg_hba`, which Patroni writes on every member; the declaration must hold `local all
  postgres peer` (refused otherwise).
- **Bouncer choice by label hash** (`labelHashBouncer`, owner's decision): rendezvous hashing, FNV-1a 64 of
  `APP.LABEL`, NUL, bouncer name, written out so a dependency cannot move it; pins win. Adding/removing instances
  moves none; removing a bouncer moves only its instances (properties). The pair variant still round-robins:
  switching it is feature `a1b1c35f` (held by the owner), and would change existing declarations' connection strings.
- **Order**: each instance's remote call after every member's call (whichever led made the role) and after its own
  bouncer's call, not the others'; each bouncer's call after its own HAProxy box's. Members and boxes wait for nothing.
- **Secrets**: Patroni's credentials fragment (`cluster_secrets_file`, inside the config dir, refused otherwise),
  the role `.pgpass` files on members and app machines, and on each bouncer a raw password file per role
  (`cp_bouncer_password_dir/ROLE`, `AuthUserPasswordFile`, read verbatim, so a trailing newline is part of it):
  all pre-provisioned (the raw bouncer files were accepted by the owner on PR 388). Bouncers use `ScramAuth`
  (cleartext auth file `0600`), so md5 and scram upstream lines both work.
- **Sizes**: profile pool sizes on bouncers that leave them unset (then the pair's defaults 200/20); profile
  settings go to the *bootstrap* parameters under `cluster_bootstrap_parameters`. After bootstrap Patroni reads
  them from etcd: changing them needs `Patroni/ClusterConfig.clusterConfig`, **not wired**.
- `loadDeclarationWith` picks the shape; `cp_patroni` with `cp_pair`, `cp_terraform` or `--terraform-outputs` is
  refused (Terraform addresses not read for this shape yet). A pair declaration still gives the same directive
  bytes (the PR 373 fixture, still compared).

**Run:** Layer 0, `Test.ControlPlanePatroniSpec` in `salmon-apps-test` (`-p ControlPlane`, with the pair's and
Terraform's, also at `--quickcheck-tests 1000`): the derivation, the rendered `patroni.yml`, `haproxy.cfg` (and
`Haproxy.validate`) and a `pgbouncer.ini` golden, the refusals (HAProxy boxes' among them), the folded deployment
(no conflict, instance after every member and its own bouncer only, bouncer after its own box only), member,
HAProxy-box and bouncer target graphs, declaration loading, properties (generated seeds unfold and fold, hash
order-independence and stability for instances and for bouncers' boxes, pins, spread, hba lines, JSON round trips), and the members' applications script run by `sh` against a stand-in `runuser` (not in
recovery: statements run with the password on stdin only; in recovery: nothing; no answer: fails; missing
passfile: fails naming the path). By hand: `config` of `test/fixtures/control-plane-patroni-declaration.json` and
`run tree` of its directive; the pair's fixture declaration still configures to the pinned bytes (modulo the self
path); the rendered `haproxy.cfg` passed `haproxy -c` (HAProxy 3.4, alpine, podman) and the rendered
`pgbouncer.ini` loaded and listened (PgBouncer 1.26.1, alpine, with a stand-in auth file; no upstream behind it).
After the separate-boxes change, again by hand: `config`/`run tree` of the fixture declaration (two boxes, each
bouncer after its box), a box's rendered `haproxy.cfg` (`bind *:5000`) passed `haproxy -c` (HAProxy 3.2.29, alpine
3.22, podman), and a bouncer's `pgbouncer.ini` (its box's host replaced by `127.0.0.1`) loaded and listened
(PgBouncer 1.24.0, alpine 3.22, stand-in auth file, no upstream).
**Not run:** anything on a machine: no etcd or Patroni started from these files, no HAProxy routing to a member, no self-call, no app through a bouncer to a leader, no failover. Layer 2 was
not attempted (the member and bouncer targets need systemd, sudo and ssh self-calls; the existing Patroni container
harness starts Patroni by hand); Layer 3 needs `SALMON_TEST_VMS=1` and root-built rootfses, not run. **Follow-ups,
filed as their own cards** (owner's answer on PR 388): etcd deployment, taken as existing, plain HTTP, no TLS
(feature `dd4f7cd9`); profile settings after bootstrap through `Patroni/ClusterConfig`/`rollingMaintenance`
(feature `a0bacc4c`); `cp_terraform` addresses for members, HAProxy boxes and bouncers (feature `64583417`); a
`/replica` listener for read traffic (feature `7e985e8a`); monitoring (feature `aa79a491`).

## ACME over microdns, tested against pebble (F2 of the self-hosted tunnel)

`Test.AcmeMicrodnsSpec` (experimental package's test suite, Layer 2) orders certificates through
`SreBox.CertSigning.acmeSignWith` (with `Salmon.Builtin.Nodes.Acme`'s `acmeAccount` and
`acmeChallenge_dns01`, run by `upTree`) from a local pebble in a disposable rootless podman
container, whose DNS-01 lookups go to a local microdns process; the proofs go to microdns's
`/register/txt` API with `MicroDNS.hmacHeader`. Results, and the full record, are in
specs/self-hosted-tunnel.md, 4.4.1: a wildcard alone is issued (with a SAN CSR), a wildcard plus
its apex is not (microdns's API keeps one TXT per name: the first-posted authorization is
invalid), and one order per route name is issued.

Changes it brought:

- `Acme.acmeChallenge_dns01`'s `up` **throws when the order fails** (`danceEnding`: an
  `InvalidOrder`, `OtherError` or `AcmeFailure` step, or a dance that ends without `Done`), with
  the server's problem or the order's body as the reason (no key material: the account key only
  signs). Before, the dance returned `()` and the handler did not throw, so a failed order was a
  successful `up` with no certificate (its `check` would then ask again on the next pass).
- `CertSigning`'s step handler sleeps 1 s on `WaitingForValidation` (it polled the order in a
  tight loop).
- `CertSigning.acmeSignWith r opensslBin csrNames`: the openssl provider (`ignoreTrack` in the
  test, instead of `Debian.openssl`'s apt node) and `CsrNames`. `CommonNameOnly` is what
  `acmeSign` renders, unchanged; `CommonNameAndSAN` uses `Certificates.signingRequestWithSAN`
  (new `GenCSRWithSAN`: the same `openssl req` plus `-addext subjectAltName=DNS:<domain>`).
  pebble refuses a CN-only CSR at finalize ("Order includes different number of DNSnames
  identifiers than CSR specifies"); whether Let's Encrypt still accepts one was not checked.
  `signingRequest` keeps its argv.

How to run it (it skips loudly, as passing, without podman, openssl, the image or microdns; it
never pulls):

```sh
podman pull ghcr.io/letsencrypt/pebble:2.10.3
git clone https://github.com/lucasdicioccio/microdns && (cd microdns && git checkout 7ecd5d8 && cabal build exe:microdns)
SALMON_TEST_MICRODNS="$(cd microdns && cabal list-bin microdns)" \
  cabal test --project-file=cabal.perso.project salmon-ops-recipes-experimental --test-options='-p ACME'
```

`SALMON_TEST_PEBBLE_IMAGE` overrides the image. Pebble 2.10.3 did not work with
`acme-not-a-joke-0.2` (its token-less `dns-persist-01` challenge made every authorization
unreadable), and pebble's directory needed the test's shim (the library wanted `<base>directory`
and `meta.website`/`caaIdentities`/`termsOfService`). acme-not-a-joke 0.3 fixed both and the shim
is gone (2026-12-14). 2.10.3 also asks for some TXT over TCP, so the tests stayed on 2.9.0 until
microdns answered over TCP (microdns `main` since `7ecd5d8`, its PR #10; no tag carries it yet,
0.3.0.0 is UDP only). Since 2026-12-15 (feature 4afb5708) the five suites that start pebble
(`Test.AcmeMicrodnsSpec`, `Test.TunnelLayer2Spec`, `Test.TunnelKitJoinEdgeSpec`,
`Test.TunnelHostFollowRealEdgeSpec`, `Test.TunnelTurnupSshSpec`) use 2.10.3, and the microdns they
are given must be that `main` (what `SreBox.CabalBuilding.microDNS` builds); with 0.3.0.0 two of
`Test.AcmeMicrodnsSpec`'s five cases fail with "connection refused" on the DNS port. Run for that
move on the author's workstation (podman, pebble 2.10.3 already pulled, microdns `7ecd5d8` built
into a temporary directory, `salmon-tunnel` from the branch, the Rust kit host-built): the ACME
group (5 Layer 2 cases, 18 tests with the Layer 0 ones matching `-p ACME`), `Test.TunnelLayer2Spec`
(607 s, with the host-built kit in the stand-in image), `Test.TunnelKitJoinEdgeSpec` (27 s),
`Test.TunnelHostFollowRealEdgeSpec` (58 s) and `Test.TunnelTurnupSshSpec` (584 s), each alone; all
passed. **Not run:** the whole experimental suite in one process, and the real kit image (none was
built). `Test.TunnelLayer2Spec`'s nginx `acmeshim` stays: step 10 needs the edge's directory URL
unchanged while the shim's directory moves to a second pebble and back (the loop renews unaided,
no re-up), which changing the turnup file's directory would not test.
Pebble runs with `--network host` (to reach microdns on loopback) and binds loopback only; the
shim and microdns bind loopback; ports are picked from the pid and the clock.

What ran (2026-12-11, the author's workstation): the five cases above, all passing, plus the
whole experimental suite (102 tests) and the skip path (a missing image). The local
`cabal.perso.project` (untracked) needed `constraints: kitchen-sink ==0.2.0.0`: with Hackage's
kitchen-sink-0.3.0.0, `SreBox.KitchenSinkMultiSites` does not compile (`SiteStanza` takes a new
`Maybe ForwardAuthConfig`), on master too. Not run: Let's Encrypt (staging or production), the
edge's own `postTxt`, microdns's `tls` subcommand, a renewal, CAA checking (pebble does not), any
of it on a real edge.

## `Nodes/Bwrap.hs`: bubblewrap argv, `wrapStart`, `runSandboxed` (feature `b03d23ed`)

Tier B of `specs/service-sandboxing.md` (step 3 of its phased plan). No node and no state: a sandbox is an argv.

- **`BwrapConfig`** names everything: `bwrap_root` (`RootReadOnly` is `--ro-bind / /`, `NoRoot` is an empty root),
  `bwrap_dev`/`bwrap_proc` (`--dev /dev`, `--proc /proc`), `bwrap_tmpfs`, `bwrap_binds` (`BindMount host guest
  ReadOnly|ReadWrite`, `--ro-bind`/`--bind`), the `--unshare-net|pid|ipc|cgroup` flags, `bwrap_uts`, and
  `--die-with-parent`/`--new-session`. `defaultBwrapConfig` renders `--ro-bind / / --dev /dev --proc /proc
  --die-with-parent --new-session`: the network is shared on purpose (the spec's network-namespace tradeoff).
  Deviations from the spec's sketch: `bwrap_uts :: Uts` (`SharedUts | OwnUts (Maybe Text)`) replaces the spec's
  `bwrap_unshare_uts` flag plus `bwrap_hostname`, because bwrap refuses `--hostname` without `--unshare-uts`
  (checked by hand); root, `/dev`, `/proc` and tmpfs mounts are fields rather than fixed.
- **`bwrapArgs`** renders in mount order (root, `/dev`, `/proc`, tmpfs, binds in list order, so a bind may land
  inside a tmpfs and a later bind covers an earlier one), then namespaces, then process flags. An off flag renders
  nothing. **`sandboxedArgv`** adds `--`, the command and its arguments.
- **`wrapStart bwrapPath cfg start`** is a pure `Systemd.Start -> Systemd.Start`; the spec's sketch also took a
  `Track' (Binary "bwrap")` it could not use (a `Start` carries no dependency). Install bwrap as a dependency of
  the service yourself. `bwrapExecutable = "/usr/bin/bwrap"` (Debian/Ubuntu). An unwrapped `Start` renders as
  before: nothing existing changes, no existing recipe calls `wrapStart` yet (step 4 of the plan is open).
- **`runSandboxed cfg cmd`** keeps the `Command`'s type (it still names the wrapped binary) and swaps the
  `CreateProcess`'s `cmdspec` for `bwrap` from `PATH` (`sandboxCreateProcess` takes the path); a `ShellCommand`
  becomes `/bin/sh -c` inside. Working directory, environment and streams are kept, so the stdin rule is the
  runner's as before. **`withSandboxedBinary bwrapTrack cfg binTrack cmd arg k`** is `withBinary` on it, with the
  `bwrap` install `inject`ed into the continuation's node (not into the wrapped binary's install, whose
  representative would change).
- **Not here**: no check that unprivileged user namespaces are allowed (bwrap exits non-zero and the runner
  throws, as the spec leans), no seccomp, no `--setenv`/`--chdir`/`--ro-bind-try`, no firejail.
- **Run** (`Test.BwrapSpec`, bwrap 0.11.1, this machine): Layer 0 pins of the default and full argv, the
  `ExecStart=` line of a wrapped service, `runSandboxed` on raw and shell commands, `withSandboxedBinary`'s
  predecessors; QuickCheck: the argv parses back to the config with an independent parser (the one ambiguous case,
  a first `--ro-bind / /` bind under `NoRoot`, is the same mount as `RootReadOnly` and is excluded), and the
  wrappers leave the command, cwd and env intact. Layer 2 with a real bwrap: output comes back, a shell command,
  read-only root refuses a write, a read-write bind writes through to the host, a read-only bind inside a tmpfs
  refuses one, `OwnUts` hostname, `--unshare-net` leaves only `lo` in `/proc/net/dev`, `--unshare-pid`, and
  `exit 3` surfaces as `CommandFailed` 3. Layer 2 under the user's own systemd manager (`userTests`, in the
  serialized user-systemd group): a `systemdService` whose `Start` is `wrapStart`ed comes up active, sees its own
  hostname, gets `Read-only file system` writing `/etc`, writes into its one read-write bind, and `run down`
  stops it. (Being last in that `AllFinish` group, `-p Bwrap` pulls in every heavy test before it; it was run
  with the group lifted out of `heavy` locally.) **Not run** here: a system-scope unit, a wrapped real service, Tier A and B
  together (since run with PgBouncer, feature `0b614d85`: `PgBouncer.setupSandboxed` above), a kernel with unprivileged user namespaces disabled, `NoRoot` with a hand-bound command.

## `DevHost` and `salmon-dev-host`: the dev host's prerequisites (feature `70194c67`)

One root-run binary that installs what the test layers need on a development host, so the suite stops skipping
for want of a tool (owner's request; the answer to bug `4c42a9dc`'s "the dev host has no qemu"). The usual seed →
directive → ops shape (`salmon-apps/src/DevHost.hs`, `PatroniRootfs.hs`'s skeleton):

```sh
t=$(cabal list-bin salmon-dev-host)
$t config prereqs > dev-host.json   # unprivileged; --user U, --root DIR, --without-rootfs
$t run tree < dev-host.json         # unprivileged review
sudo $t run up < dev-host.json
```

- **What it declares, and where each item comes from** (`DevHost.hostPackages`; the reasons ride on the group
  nodes' `notes`, which `run tree` does not print: it prints `help`, one line per package). Layer 3: `qemu-system-x86` (`Qemu.setup`, `withVmAt`, `requirePgVmPrereqs`), `debootstrap` and
  `debian-archive-keyring` (every guest is a `Debootstrap.Stable`, i.e. Debian, tree; Ubuntu's debootstrap only
  *suggests* that keyring), `libcap2-bin` (`capsh` under every `LinuxBridge` `ip`, `getcap` in `hasVmPrivileges`),
  `iproute2`, `openssh-client` (`sshToVm`/`scpToVm`/`ensureVmSshAccess`). Layer 2 and host tools the specs
  `requireExecutable`: `podman` (and its quadlet generator), `uidmap` and `passt` (rootless podman; only
  *recommended* by Ubuntu's podman), `bubblewrap`, `openssl`, `postgresql-client`, `curl`, `rsync`, `systemd`
  (`systemd-analyze`), `nodejs` (the UI checks; the owner's `node` comes from nvm, which root does not see).
  Then the two grants of `salmon-qemu-host-setup-fixture` (`cap_net_admin` on `/usr/sbin/capsh`,
  `cap_dac_override,cap_chown,cap_fowner` on `/usr/bin/qemu-system-x86_64`, each after the package bringing its
  binary; fixed paths because qemu does not exist yet when `config` runs), and the smoke rootfs with exactly
  `salmon-qemu-smoke-rootfs-fixture`'s three nodes (same refs), unless `--without-rootfs`.
- **Left out on purpose:** `plakar` (no Debian/Ubuntu package; an upstream apt repository would mean a new
  signing key, the owner's call); `qemu-utils`, `ovmf`, `cloud-image-utils`, `genisoimage` (nothing uses them:
  guests boot `-kernel`/`-initrd` over 9p, no disk image, no UEFI, no cloud-init); `kvm` group membership (on
  this host `/dev/kvm` carries a logind ACL for the seat user; a headless host would need `usermod -aG kvm`, no
  node does that yet); the Postgres, Patroni and WireGuard guest rootfses (they have their own binaries, and the
  Postgres and WireGuard ones are only useful once the glibc question below is settled); GHC/cabal themselves.
- **Idempotent, and `run down` removes no package.** Each package is a `deb` with its `dpkg-query` check (a
  provider counts: `postgresql-client-18` satisfies `postgresql-client`), the grants have `getcap`, the rootfs
  nodes theirs. The graph is under `packagesKept`, so `run down` only takes the two grants back (and leaves the
  rootfs, whose nodes have no `down`). An upgrade of `qemu-system-x86`/`libcap2-bin` drops a grant; `run up`
  again restores it.
- **Granting `cap_net_admin` to `capsh` lets any local user raise it.** That is the tier's documented design
  (`specs/qemu-test-vms-progress.md` §0.2); the grants group's `help` says so, so `run tree` shows it.
- **Distro fit.** Written on Ubuntu 26.04 (glibc 2.43): `Nodes/Debian/Package.hs` fits (apt/dpkg; every name
  above has a candidate there, checked with `apt-cache policy`). On Debian proper the names are the same except
  that `debian-archive-keyring` is already installed. Paths assume merged `/usr`.

**Run / not run (2026-12-17):** Layer 0 (`Test.DevHostSpec`: the package set, one node each, grants after their
packages, the smoke rootfs's refs, a reason per package, no collisions, the directive's JSON) and `config`/`run
tree`/`run dag` unprivileged. **`run up` has not been run**: no root on the machine it was written on. Not
verified: that debootstrap of Debian `stable` from Ubuntu 26.04 with that keyring succeeds, that the grants then
satisfy `hasVmPrivileges`, and that the Layer 3 specs pass afterwards.

### Guest fixtures and glibc (bug `4c42a9dc`): option 1 chosen, see `GuestFixtures` below

`salmon-postgres-replication-fixture` (and the WireGuard mesh fixture of PR #340) is built on the host and
copied into a guest. Linked on Ubuntu 26.04 it needs `GLIBC_2.43` (libm float symbols GHC's `base` references);
a Debian stable guest has 2.41, so it does not load. `salmon-dev-host` does not settle this. The options:

1. **Build the fixtures in a container of the guest's release** (`podman run debian:stable` with the repo
   bind-mounted, GHC 9.10.3 via ghcup and a persistent cabal store volume; the harness would then resolve the
   fixture from that build instead of `cabal list-bin`). Faithful (exactly the guest's libc), keeps the guests
   Debian; costs a GHC download and a full dependency build the first time, and a new piece in the harness.
2. **Guests at the host's release** (a `Debootstrap` suite for Ubuntu, `archive.ubuntu.com`, a kernel named
   `linux-image-virtual` rather than `linux-image-amd64`). Cheapest; every rootfs rebuilt; the guests stop being
   Debian, and the 9p initramfs fix (`ensureVm9pBoot`) has only been validated on Debian kernels. Only the
   direction matters: a guest newer than the build host is fine.
3. **Link the fixtures statically.** glibc-static still `dlopen`s NSS for user and host lookups at run time
   and needs a matching glibc for those (nodes they link do: `Filesystem`'s owners, `WireGuard`, `Readiness`), so in practice this means musl (an Alpine
   container), which is option 1 with a different image.

Recommended: 1 if the guests should stay Debian (what production runs), 2 if speed of getting a first Layer 3
run matters more. Either is a change to the harness and the rootfs builders, not to this binary.

### `GuestFixtures` and `salmon-guest-fixtures`: the guest fixtures built in a Debian container (feature `07b258be`)

Option 1 above, the owner's choice (the musl/static option 3 is a separate card, `66e9e0e1`). The nodes are
`SreBox.GuestFixtures` (salmon-ops-recipes, so the test harness can import the path convention); the binary is
`salmon-apps/src/GuestFixtures.hs`, the usual seed -> directive -> ops shape, **unprivileged**:

```sh
t=$(cabal list-bin salmon-guest-fixtures)
$t config build > gf.json     # from the checkout; --source DIR, --out DIR, --target NAME (repeatable)
$t run up < gf.json           # first run: the image (~GHC download) and a full dependency build
```

- **Three nodes**: the Containerfile (`<out>/builder/Containerfile`, a directory of its own because it is the build
  context), `Podman.buildImage` of `localhost/salmon-guest-builder:trixie-ghc9.10.3-cabal3.16.1.0`, and
  `guest-fixtures-build` (ref: the output directory): `podman run --rm --name salmon-guest-fixtures-build` with the
  checkout at `/src:ro`, the named volume `salmon-guest-fixtures-cabal-trixie-ghc9.10.3` at `/cabal` (`CABAL_DIR`:
  index, store and `--builddir`, so rebuilds are incremental) and `<out>/debian-trixie` at `/out`. The script runs
  `cabal update` from `/` (inside `/src` it tries to create `/src/dist-newstyle` on the read-only mount), `cabal build`
  of the targets, then copies each `cabal list-bin` to `/out/.NAME.tmp` and renames it. Rootless, so the outputs are
  the invoking user's.
- **Pins**, all in `SreBox.GuestFixtures`: base `docker.io/library/debian:trixie@sha256:1c2fd309...` (Debian 13.8,
  glibc 2.41), ghcup 0.2.6.2 checked by sha256, GHC 9.10.3, cabal 3.16.1.0 (the host's). **Trixie, not
  `debian:stable`**: a guest rootfs debootstrapped from `stable` today stays trixie after `stable` moves, and only a
  builder newer than the guest breaks. The tag names the pins; change them together.
- **Default targets**: every binary a Layer 3 spec copies into a guest: `salmon-postgres-replication-fixture`
  (`Test.PostgresVms`), `salmon-wireguard-mesh-fixture` (`Test.WireGuardMeshVmsSpec`), `salmon-pg-backup`
  (`Test.PgBackupSpec`), `salmon-migrator` (`Test.MigratorTemplateSpec`).
- **Harness wiring**: `Test.Harness.guestBinary NAME hostBuild` returns `$SALMON_GUEST_FIXTURES_DIR` (else
  `$XDG_CACHE_HOME/salmon/guest-fixtures`) `/debian-trixie/NAME` when it exists, else runs the spec's old resolution
  (`cabal list-bin` or the PATH lookup); either way it prints a `NOTE:` line naming which one. All four specs above go
  through it, after their own prerequisites, so a machine without qemu prints nothing new. Every guest is Debian
  (`Debootstrap.Stable`), so there is no per-guest choice. Under `sudo`, set `SALMON_GUEST_FIXTURES_DIR` (the cache
  would be root's).
- **Not checked against the source**: a container build is as fresh as its last `run up`; nothing compares it with
  the checkout. The build node has no `check` (asking costs what the incremental build costs), so each `run up`
  rebuilds. `run down` removes the Containerfile and the builder image (the builtin's `down`), and leaves the outputs
  (`sharedDir`) and the volume (`podman volume rm` by hand). A run killed mid-build can leave the named container:
  `podman rm -f salmon-guest-fixtures-build`.

**Run (2026-12-17, Ubuntu 26.04, rootless podman 5.7.0):** Layer 0, `Test.GuestFixturesSpec` (6 cases: the digest
pin, the toolchain pins, the mounts, the targets and the copy-through-rename, the graph's order and no conflicts, the
directive's JSON). The image built (first build by hand from the same Containerfile text, then the node reused its
layers). The four default targets built in the container (first by a hand-run `podman run` of the same image and
volume, then `salmon-guest-fixtures run up`, which found them up to date and copied them out). `objdump -T`: the
highest `GLIBC_` version each of the four needs is **2.34**; the host build of the WireGuard fixture needs **2.43**.
In a clean `debian:trixie` container (same digest), each container-built binary loads and prints its usage, while the
host-built WireGuard fixture fails with `` version `GLIBC_2.43' not found ``. **Not run:** any VM (no qemu, no sudo
here), so `guestBinary` has not been exercised on a guest and no Layer 3 spec has passed with these binaries;
the other VM specs (`Test.PatroniVms`, `Test.PgPairDemoSpec`) run their salmon binary on the host and copy none, so
they are not wired; `salmon-toy-qemu-pg-ha` was not looked at.

### `GuestFixtures --static`: the guest fixtures linked statically against musl (feature `66e9e0e1`)

Option 3 above, which the owner asked for beside option 1 ("the two things should be feasible"). A second
`Flavour` of `SreBox.GuestFixtures`, `MuslStatic`, selected by `salmon-guest-fixtures config build --static` (the
directive gains `"specStatic": true`; without the flag the key is absent, so a Debian directive, and everything the
Debian flavour renders, is what it was: the same Containerfile path, tag, volume, container name, `help`, `notes`
and `ref`s, pinned by `Test.GuestFixturesSpec`).

- **Builder**: `docker.io/library/alpine:3.22@sha256:9db29348...` (Alpine 3.22.8, digest from `podman image inspect`
  on 2026-12-17), `apk add` with `gmp-static`, `zlib-static`, `ncurses-static` (vty-unix's terminfo, linked through
  `salmon-apps`) and `build-base`/`binutils`; the same ghcup (same sha256) installs GHC 9.10.3's Alpine bindist
  and cabal 3.16.1.0. Tag `localhost/salmon-guest-builder:alpine3.22-musl-ghc9.10.3-cabal3.16.1.0`, volume
  `salmon-guest-fixtures-cabal-alpine3.22-musl-ghc9.10.3`, container `salmon-guest-fixtures-build-musl`, context
  `<out>/builder-musl/`, outputs `<out>/musl-static/`: nothing is shared with the Debian flavour, so both can be
  declared together without a `Conflicting` (tested).
- **Build**: the Debian script plus `--enable-executable-static` on `cabal build` and `cabal list-bin`, and a
  `readelf -l | grep INTERP` refusal before each copy, so a binary that is still dynamic never lands in `/out`.
  The copy is **stripped** (`strip -o /out/.NAME.tmp "$bin"`, Alpine's binutils; owner's decision 2026-12-17): only
  the copy, so the build directory keeps its symbols and the cabal configuration (hence the cached build in the
  volume) is unchanged; not cabal's `--enable-executable-stripping`, which is a configuration flag. The Debian
  flavour's script still `cp`s, unstripped, and renders exactly as before.
- **UPX: measured, not adopted** (owner: "consider upx-packing them if it makes sense"). UPX 5.0.2 (Alpine 3.22's
  `upx`), on the stripped binaries, 8-core host, `--help` run 20 times in `debian:bookworm-slim`:

  | | `salmon-migrator` | `salmon-postgres-replication-fixture` |
  |---|---|---|
  | unstripped | 86.2 MB | 50.4 MB |
  | stripped (adopted) | 54.7 MB, 3.6 ms per start, 13.6 MB max RSS | 33.9 MB, 5.0 ms |
  | stripped + `upx` (default NRV) | 12.2 MB, 243 ms, 55 MB max RSS | 7.2 MB, 140 ms |
  | stripped + `upx --best --lzma` | 8.2 MB, 935 ms, 52 MB max RSS | 4.9 MB, 664 ms |
  | stripped, `gzip -6` / `xz -6` (for scale) | 13.0 / 8.3 MB | 7.6 / 4.9 MB |

  (`--lzma --best` took 86 s to pack the four; under `busybox` the LZMA starts were 0.6-1.1 s each.) All packed
  binaries ran and printed their usage in `debian:bookworm-slim` and `busybox`. `/proc/self/exe` (what
  `Self.readSelfPath_linux`, hence `salmon-pg-backup`'s over-ssh upload, reads) still names the packed file on disk
  under UPX 5.0.2 (a static probe, packed the same way, printed its own path), so a self-upload would copy the
  packed binary and still work. Why not: the fixtures go into the guests by `scp` over a local qemu link, where
  saving ~45 MB per binary is well under a second, while every start pays 0.14-0.9 s of decompression and ~40 MB
  of private memory (the image is unpacked into anonymous pages, so nothing is shared between processes or with the
  page cache), and the fixtures are started repeatedly (`run up`, `check`s, the specs' re-runs). A compressed
  transfer (`scp -C`, `rsync -z`) gets the same bytes on the wire without the per-start cost. Not added, not even
  off by default.
- **Harness**: `lookupGuestBinary` (so `Test.Harness.guestBinary`) takes `debian-trixie/NAME` first (exactly the
  guests' glibc), then `musl-static/NAME`, then the host build; the `NOTE:` line names the path, hence the flavour.
- **Lookups.** musl has no NSS: `getpwnam`/`getgrnam` read `/etc/passwd` and `/etc/group`, `getaddrinfo` reads
  `/etc/hosts` and `/etc/resolv.conf`, itself. On a debootstrapped guest (files-only `nsswitch.conf`) that is what
  glibc would do. What a static musl binary cannot see: a user, group or host known only to an NSS module (LDAP,
  `sss`, `systemd`'s `nss-myhostname`/`nss-resolve`, e.g. the guest's own hostname when it is not in `/etc/hosts`).
  No fixture is known to rely on one; not checked on a guest.
- **Which fixtures can't go static**: none of the four default targets; all linked static with no source change and
  no extra C dependency (crypton's and zlib's C are bundled or `zlib-static`; no libpq: the Postgres nodes shell out
  to `psql`).

**Run (2026-12-17, Ubuntu 26.04, rootless podman 5.7.0):** Layer 0, `Test.GuestFixturesSpec` (12 cases, 6 of them
new: the Debian directive unchanged and old directives decode, the Alpine pin and static packages, the musl mounts
and names, the static script and its interpreter check before the copy, both flavours in one graph without conflicts,
and a QuickCheck property that both scripts build and copy every target). The image built by hand from the same text,
then `salmon-guest-fixtures run up` of a `--static` directive (every image layer a cache hit, then the full dependency
build in the fresh volume, about 14 minutes) produced the four binaries: `file` says "statically linked" and `ldd`
"not a dynamic executable" for each. Each runs and prints its usage in `debian:bookworm-slim` (glibc 2.36, older than
the guests') and in `busybox` (no libc at all). A separate static probe from the same image and store
(`getUserEntryForName`, `getGroupEntryForName`, `getAddrInfo`), run in `debian:bookworm-slim`, resolved a user and a
group made by `useradd`/`groupadd`, `nobody`/`nogroup`, a name added to `/etc/hosts`, and `deb.debian.org` over DNS.
**Not run:** any VM (no qemu, no sudo here): no Layer 3 spec has run with these binaries, and no fixture's `up` has
run statically against a real guest's users or hosts.
**Run (2026-12-18), the strip:** `Test.GuestFixturesSpec` (the static script strips the copy after the interpreter
check and never `cp`s; the Debian script neither strips nor changes); `salmon-guest-fixtures run up` of the
`--static` directive against the cached image and volume, after the rebase on master (no dependency rebuilt, only
salmon's own changed modules and the four links); the four outputs (`file`: "statically linked, stripped",
54.7/54.7/33.9/35.5 MB) each print their usage in `debian:bookworm-slim` and `busybox`.

### Layer 3 on the dev host: the tier's first boots, and the fixtures on a real guest (bug `4c42a9dc`)

The host is Ubuntu 26.04 (glibc 2.43), qemu 10.2.1, `/dev/kvm` opened through a logind ACL (the user is not in the
`kvm` group), the grants and the smoke rootfs from `salmon-dev-host` (`/var/lib/salmon-test-vms/smoke/root`,
Debian 13.8, glibc 2.41). No sudo.

- **Opt-in switch: `SALMON_TEST_VMS=1`** (`Test.Harness.vmTierOptedIn`). Before, the tier was "opt-in by having built
  the machine for it"; once `salmon-dev-host` had run, a plain `cabal test salmon-ops-recipes` booted the smoke guest.
  Every Layer 3 prerequisite check (`QemuSmokeSpec`, `PostgresVms` (replication, switchover, pgpair),
  `PatroniVms`, `PgBackupSpec`, `MigratorTemplateSpec`, `WireGuardMeshVmsSpec`, `InitBootVmSpec`) now asks it first
  and skips loudly without it. `DebootstrapSpec` keeps its own `SALMON_TEST_RUN_DEBOOTSTRAP` and root check.
  `QemuShutdownSpec` (a qemu process, no guest) is not gated.
- **KVM is asked, not assumed**: `withVmAt` passed `vm_enable_kvm = True` whatever the host, though its haddock
  called it best-effort; it now asks `kvmUsable` (`/dev/kvm` openable read-write, as `InitBootVmSpec` already did),
  so a host without KVM boots under TCG instead of qemu refusing to start. Same command line here.
- **`QemuSmokeSpec`'s second case**: every binary `salmon-guest-fixtures` built (both flavours, under
  `$SALMON_GUEST_FIXTURES_DIR` or the cache) is copied into the guest's `/tmp` (a tmpfs, one at a time, never into
  the shared 9p tree) and run with `--help`; it must print its own `usage:` (not the exit code: the fixtures'
  parsers exit 1 on `--help`). No container build: skipped loudly. It boots its own guest at `testVmAddr2`, after
  the first case (`sequentialTestGroup`).
- **A `-p` on a VM spec runs every Layer 2 spec before it** (`heavy` is a `sequentialTestGroup`, and tasty pulls in
  dependencies), ten minutes here. To run only the qemu tier, run with a `PATH` that lacks `podman` (the Layer 2
  specs skip on `requireExecutable`); that is how the runs below were made.

**Run (2026-12-18):** `salmon-guest-fixtures config build --static` + `run up` (cached Alpine image and volume)
gave the four stripped static binaries. With `SALMON_TEST_VMS=1`: `QemuSmokeSpec` both cases **passed** (each case
40-70 s under KVM, boot and teardown included; each of the four musl fixtures prints its usage on the Debian 13.8 guest). **Negative control**:
the host build of `salmon-wireguard-mesh-fixture` (`objdump -T`: needs `GLIBC_2.43`) put where the musl one would
be fails the same case on the guest with `` libm.so.6: version `GLIBC_2.43' not found ``, which is the bug, now seen
on a guest. No qemu process, user unit or tap was left behind. Without the switch, every qemu spec printed
`SKIPPED: SALMON_TEST_VMS is not 1`.
**Not run, for want of root** (each skips loudly, naming its `sudo` build command): every rootfs other than the smoke
one is debootstrapped as root under `/var/lib/salmon-test-vms`, and none exists here, so `PostgresReplicationSpec`,
`PostgresSwitchoverSpec`, `PgPairDemoSpec`, `PgBackupSpec`, `MigratorTemplateSpec`, `PatroniHarnessSpec`,
`PatroniArchiveVmsSpec`, `WireGuardMeshVmsSpec` and `InitBootVmSpec` did not boot. Consequently no fixture's `up`
has run on a guest yet, statically linked or not (the musl NSS caveat above still stands), and `guestBinary`'s
resolution is exercised only by the skip paths. The Debian-flavour (trixie) fixture outputs were not rebuilt.

## `Test.CertClockVmSpec` and `SreBox.CertClock`: certificate issuance and rotation against a guest's own clock (Layer 3, feature `d0ff846c`)

The `Certificates` builtins never read a clock themselves: the check is `openssl x509 -checkend 86400` (compares
`notAfter` with the local clock) and issuance is `openssl x509 -req` / `openssl req -x509` (stamps `notBefore` with
the local clock). So each machine renews by its own clock. This test moves a guest's clock and checks exactly that.

- **`SreBox.CertClock`** (salmon-ops-recipes): one graph under a root directory: a CA (`certificateAuthority`, 90
  days), a leaf it signs (`caSign`, 30 days), and a self-signed certificate (`selfSignForDays`, 10 days). Three
  lifetimes, so one clock jump can make one due and not the others. Also the pure part the test compares against:
  `CertFacts` (serial, notBefore, notAfter) read from `openssl x509 -noout -serial -startdate -enddate` (`factsArgv`,
  certificates only, never a key), and `dueAt`/`expectedRenewals`, the check's model. Nothing existing renders
  differently: the module is new and uses the builtins as they are.
- **`salmon-cert-clock-fixture up DIR`** (`salmon-ops-recipes/fixtures/CertClockFixture.hs`): `upTree` of that graph.
  It is not in `GuestFixtures.defaultTargets`; build it with
  `salmon-guest-fixtures config build --static --target salmon-cert-clock-fixture | salmon-guest-fixtures run up`.
- **`Test.CertClockVmSpec.vmTests`** (qemu tier, right after `QemuSmokeSpec`; opt-in `SALMON_TEST_VMS=1`) boots the
  **smoke** guest with `withVm`. Everything goes under the guest's `/tmp` (tmpfs), never into the 9p tree. Before it
  moves the clock it stops the guest's timers (`systemctl stop '*.timer'`) and runs `journalctl --relinquish-var`, so
  no timer fires on the jump and no journal entry from the future lands in the shared tree. It resets the guest's
  clock to the host's in a `finally`, before the guest is shut down. It sets the guest's clock with `date -u -s @N`,
  in the guest, not with qemu's `-rtc base=` (under KVM a Linux guest takes its wall clock from kvmclock, not the
  emulated RTC, as far as the author knows; not tried). The ssh client certificate `withVm` signs has no `-V`, so
  ssh survives the jumps. Six passes: now, now again, +9.5 days, +29.5 days, +89.5 days, back to now. Each pass
  checks:
  - the re-issued set equals both the scenario's and `expectedRenewals` at the guest's time;
  - every new `notBefore` lies inside the guest's pass, and more than (offset - 1) days after the host's time;
  - the host's own `checkCertNotExpiringSoon`, run on a copy of every certificate the guest replaced, says
    `Success` (the host would not have renewed it);
  - the leaf verifies against the CA by the guest's clock.
- **The guest has `libssl3` but no `openssl` command and no `openssl.cnf`** (`openssl req` refuses to run without
  one). The test uses the guest's own if the tree has one. Otherwise it uses `$SALMON_CERT_CLOCK_OPENSSL` (and
  `$SALMON_CERT_CLOCK_OPENSSL_CONF`), or copies `/usr/bin/openssl` and `/etc/ssl/openssl.cnf` out of the Debian
  guest-fixtures builder image (`GuestFixtures.builderTag`, trixie: the guest's release) with
  `podman run --rm --network none`. `OPENSSL_CONF` then points at the copied file. If none of these is available, it
  skips loudly, as it does without the opt-in, privileges, qemu, the rootfs or the fixture.
- **Found, pinned, not changed: a certificate from the future is kept.** After the clock goes back (the last pass),
  nothing is re-issued, although the leaf no longer verifies (`certificate is not yet valid`): `-checkend` reads
  `notAfter` only. A machine whose clock was ahead and is then corrected keeps serving certificates that its peers
  (and itself) reject until the clock catches up. `dueAt` models this (a QuickCheck property says `notBefore` plays
  no part) and the Layer 3 pass asserts it. Whether the builtins' check should also fail on `notBefore > now` is an
  owner question: it would change `run up` for existing callers.
- **Layer 0 / 1** (`Test.CertClockVmSpec.tests`): the graph via `foldDag` (refs, the leaf after its CA, no
  conflict), the root node's help/notes pinned, the paths, lifetimes and `checkendArgv`, the date parser on
  openssl's space-padded day, `setClockArgv` pinned. QuickCheck: the date and facts round-trips, `factsArgv` names
  no key, a fresh certificate is not due and is due from a day before its end on, due is monotone in the clock,
  `notBefore` plays no part, and a missing certificate is always due. The scenario is also simulated through the
  model. Layer 1 runs the graph on the host twice: nothing is re-issued and the leaf verifies.

**Run (2026-12-18, qemu 10.2.1, KVM, the smoke guest = Debian 13.8, no root):** Layer 0/1 (14 cases). The Layer 3 case
passed twice, about 60 s each, with the fixture built static in the Alpine musl container. `openssl` 3.5.10 and its
`openssl.cnf` came from the trixie builder image; the guest's `libssl3` is 3.5.9. They were passed through the two
variables, because `PATH` had no `podman`: otherwise tasty would also have pulled in the Layer 2 specs ahead of the
qemu tier. **Negative control**: with the clock-setting replaced by "set to the host's time", the case failed at
+9.5 days ("expected: [Self] but got: []"). Both skip paths were seen (no opt-in; no fixture). Afterwards no qemu
process was left, and the smoke tree had no new file dated in the future. **Not run:** the in-test `podman` copy from
the builder image (the same `podman run ... cp` was run by hand and produced the two files used); `-rtc base=`;
TCG; a guest whose own `openssl` is installed; the ACME node (`checkCertNotExpiringWithin` with its 14-day window:
same mechanism, not exercised here); `run serve` noticing a certificate coming due as the clock moves (each pass
here is a fresh `run up`).
### `Test.InterruptedUpVmSpec`: `kill -9` mid-up, then the next `run up` converges (feature `bc0341d3`)

Failure injection on a real guest, with no root and no new rootfs: it boots the **smoke** guest (the one rootfs this
host has) and runs `SreBox.InterruptedUp` there through `salmon-interrupted-up-fixture`, a static musl binary copied
into the guest's `/tmp`. Independent of PR 389 (no shared helper; the overlap is only the idea of a rootless guest).

- **The pass** (`SreBox.InterruptedUp`): `shared-directory STATE` <- `file-contents STATE/service.sh` <-
  `systemd-service NAME.service` (plain `systemdService`, unit file in `/etc/systemd/system`) <- `wait-until NAME`
  (`STATE/ready` exists, up to a deadline) <- `file-contents STATE/converged`. The service script appends to
  `STATE/starts` at each start, removes `ready`, sleeps, creates `ready`, then `exec sleep infinity`. So the pass
  sits in the `wait-until` node after the service node has returned: the window the test interrupts. `down` takes
  the unit (disable --now), its file, the script and the marker; `STATE` is a `sharedDir` and stays.
- **The shared tree is not written.** The smoke root is a writable 9p export of a root-owned tree shared by every
  smoke boot, so the guest first mounts an `overlay` on `/etc/systemd/system` with its upper layer in `/run`: the
  unit file and the `enable` link live in guest memory. Checked after the runs: nothing `salmon-iu*` in the tree.
- **Case 1, the driver is killed**: `kill -9` the `run up` process while the service is active and not ready
  (start delay 20 s, deadline 90 s). The pass's status is 137 and the marker absent; the next `run up` exits 0,
  writes the marker, and leaves the service alone (same `MainPID`, one line in `starts`: the service node was
  skipped by its `check`, not re-applied); a third pass changes nothing (same `MainPID` and `starts`); `run down`
  exits 0, the unit is inactive and its file, the script and the marker are gone.
- **Case 2, the service is killed**: `kill -9` the unit's `MainPID` every 4 s while the pass waits (start delay
  6 s, deadline 15 s), so it never becomes ready: the pass fails at its deadline (non-zero, not 137), no marker.
  systemd restarts the unit each time (`Restart=on-failure`), at most four starts in any 10 s, under the default
  `StartLimitBurst=5`. The next `run up` exits 0 and writes the marker, a third changes nothing, `run down` as above.
- **Opt-in and skips**: in the qemu tier after `QemuSmokeSpec` (one 9p tree, never two guests on it), behind
  `SALMON_TEST_VMS=1`, the smoke prerequisites, and the fixture (`GuestFixtures.lookupGuestBinary`); without it the
  skip names `salmon-guest-fixtures config build --static | salmon-guest-fixtures run up`.
- **A default target** (the owner's answer on PR #390): `salmon-interrupted-up-fixture` is one of
  `GuestFixtures.defaultTargets`, after `salmon-init-supervisor-fixture`, so a plain build makes it and
  `QemuSmokeSpec`'s second case starts it on the guest with `--help`: its parser prints `usage: ...` and exits 1
  (any argument other than `up SPEC` / `down SPEC`), touching nothing. **What that changed for anyone running the
  default guest-fixtures directive** (both flavours): one more target built and copied out, so `specTargets` in
  `config build` output gains it, and the `guest-fixtures-build` node's `help` (which lists the targets) gains
  `, salmon-interrupted-up-fixture`, so its representative changes and the next `run up` runs it (it has no check
  and always runs anyway). Its `ref` and `notes` are unchanged, as is every other node. A directive saved before,
  with its own `specTargets`, renders as it did. The Debian-flavour (glibc) build of it is built but no spec uses it.
- **Layer 0** (`InterruptedUp (Layer 0 ...)`): graph shape by `foldDag`, the unit file and the script pinned, help;
  QuickCheck: the spec's JSON round-trips, two names in one graph have no conflict and share only the unit
  directory, the script's order (rm ready < sleep < touch ready < exec). And the host's shell, run locally with
  `close_fds`: `launchPass` (background pass, pid/rc files; a `SIGKILL`ed stand-in leaves 137, an exit 3 leaves 3) and
  `killWhileAlive` (kills a victim until the pass ends).

**Run (2026-12-18, qemu 10.2.1, KVM, the smoke guest Debian 13.8 / systemd 257, the fixture from the Alpine musl
container):** both cases passed in three separate runs (case 2 in five), about 65 s each case (boot and teardown included), with
`PATH` lacking `podman` so the Layer 2 specs ahead of them skipped. **Negative control**: expecting two service
starts after case 1 failed with "expected: 2, but got: 1" (three times). Layer 0 passed. `cabal build all` green. No qemu process, user unit or tap was
left. **Not run / not covered**: a package install interrupted (the guest has no network route, and `apt` would
write the shared tree); `kill -9` while `systemctl restart` itself blocks (a `Type=simple` unit returns at once, and
`Systemd.Service` has no `ExecStartPre`/`Type=notify` to make it slow without changing what existing declarations
render); the start-limit case (`start-limit-hit`, whose recovery by the next pass is not tested and may need a
`reset-failed`: card `39d86f48`, test it and `reset-failed` in `up` if it fails); `run serve` instead of `run up`;
TCG; a Debian-flavour (glibc) build of the fixture. The shared smoke guest with its in-guest overlay is kept until
rootless rootfses exist (card `3cd0511d`); moving failure-injection specs to their own rootfs is card `a5f2ab25`.
