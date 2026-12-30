# A tunnel desk: an agents-exe session shows its app with one tool call

Status: design, nothing built. The owner answered the questions at the end on 2026-12-30, all as recommended; cards 1 and 2
are next.

Asked for by the owner on 2026-12-30: let an agent that runs in an agents-exe container show the app it wrote, with as
little ceremony as possible, and without a tunnel token that could leak from the container.

Claims about salmon were read in the code at `9c0ae707`, about
[agents-exe](https://github.com/lucasdicioccio/agents-exe) at `9a68f939`, about Podman in the manual and program of
version 5.7. **Nothing was run for this document**; *untried* marks what the design depends on and nobody has seen
work.

## In short

- The agent calls one tool, `show`, with a port. A person who is signed in opens the address it gives back.
- **The container gets no token, and none is needed.** The tool runs on the machine, outside the container, and
  agents-exe itself tells it which session called.
- **The desk is a program, not a server.** `show` runs as long as the page is up. When it ends, the page is gone.
- Most of it exists: `salmon-publish` already puts many apps of one machine behind one tunnel and one sign-in.
- agents-exe needs no change.

## 1. What the owner gets

Somebody asks an agent for a page that draws sales figures. The agent, in its container:

1. writes the app and starts it in the background with its `bash` tool, on port 8000;
2. calls `show` with `{"port": 8000, "name": "sales"}`;
3. gets `https://sales-k7m2q9xw-box1.example.net`, open until 18:40, and says so in the conversation.

The person clicks, passes the usual sign-in if they have not yet, and sees the app. They ask for changes, the agent
edits the files, and the same address shows the result. At 18:40, or when the agent stops it, the page is gone. In the
address, `box1` is the machine, and the desk makes the middle part.

## 2. The parts

```
 visitor ──TLS──▶ hub: nginx, sign-in, *.example.net
                   │
                   │  A. another machine: through the tunnel     B. the same machine: a unix socket
                   ▼
 ┌─ the machine that runs agents-exe, all under agents-exe's own account ────────────┐
 │  gateway (nginx, one per machine)       agents-exe ──starts──▶ show (one per page)│
 │       │ a unix socket per page                                                    │
 │       ▼                                                                           │
 │  helper (one per page): in the session container's network, and nothing else      │
 │       │ 127.0.0.1:8000                                                            │
 │       ▼                                                                           │
 │  session container: the app                                                       │
 └───────────────────────────────────────────────────────────────────────────────────┘
```

| Part | What it does | Today |
|---|---|---|
| hub | TLS, sign-in; sends every name ending in `-box1` to that machine. Set up once, by root | exists (`SreBox.PublicSites`, `experiments`) |
| tunnel's kit | carries requests to the gateway; case A only | exists (`rs/salmon-tunnel-kit`) |
| gateway | leads a name to its page, or answers 404 or "not running" | exists (`SreBox.Experiments`) |
| helper | passes bytes between a socket and the app's port, in a locked-down container | **new**; the gateway's nginx image can do it (*untried*) |
| `show` | checks, starts the helper, adds the name, waits, takes both away | **new** |
| sweep | a timer, every minute: removes what a killed `show` left | **new** |

**All but the hub runs as the account agents-exe runs as.** The session containers are in that account's own Podman;
besides root, nobody else can put something in their network. A desk under another account would need a way to give
orders to this one: more power, not less.

**A. agents-exe on another machine.** `salmon-publish laptop up` makes the gateway and the tunnel there, as on any
laptop today. The hub needs its usual entry for the machine, once. This fits an agents-exe that somebody runs under
their own account.

**B. agents-exe on the hub's machine**, where `salmon-sites config agents` puts it. There is no tunnel, so no tunnel
key. The kit would not work there anyway: the firewall rules of the recipe (`guardRules`) refuse the account every
address of its own machine. nginx reaches the gateway through a unix socket, as it already reaches agents-exe. Two
things are missing: names that lead to a socket (`edge_gate` knows only host and port), and a machine in `experiments`
that is not on the tunnel.

One thing does not exist in either case: a recipe that sets up agents-exe on a second server and brings its own page
through the tunnel. The desk does not need it, and this document does not propose it.

Several machines are several desks that do not know each other. Names end in the machine's, so they cannot clash.

## 3. The life of a page

| Moment | What happens |
|---|---|
| **Request** | agents-exe starts `show`, with the session's id in its environment |
| **Checks** | the port and the name are well formed, the limits of [section 6](#6-other-risks) are not reached, the session has a running container |
| **Start** | the helper joins the container's network. If nothing answers on the port within some seconds, the call fails and says so. Otherwise the gateway gets the name |
| **Up** | `show` looks every few seconds: is the time over, is it still the same container? |
| **App crashes** | the address says "not running". The agent starts the app again |
| **Time over** | `show` removes the name, then the helper, and ends |
| **Container stopped or saved** | agents-exe first ends the session's service processes, `show` among them, so it cleans up |
| **Container restored** | agents-exe tells the model which processes were not kept. The agent starts the app and calls `show`: same address |
| **Container replaced** (recovery) | `show` sees that its container is gone, and ends |
| **Session deleted** | agents-exe ends its processes, as above |
| **agents-exe restarted** | a normal stop saves the containers, so pages end. After a crash, a page lasts until its container goes or its time is over |
| **`show` killed** | the sweep removes the page within a minute. Podman ends the helper at the time limit in any case (`--timeout`) |
| **Machine rebooted** | no page starts again. The sweep removes the leftover names |

Three points decide this shape.

**A page must keep its container alive.** Five minutes after an agent's last answer, agents-exe saves the container
and removes it, with every process in it. The person would open a dead page. A live *service* process of the session
prevents this, and agents-exe counts those that run outside the container too (`usesSandboxHere`; *untried*). So
`show` is a service. The price: a page occupies one of the containers that may run at once (`running`, 4 by default in
the recipe).

**The helper must not depend on the container.** Podman's usual way to share a network, `--network container:NAME`,
ties the two: Podman refuses to remove a container that another depends on, and agents-exe removes with `podman rm
-f`, without `--depend`. A leftover helper would then block that session. Joining by path (`--network ns:PATH`, the
path from `podman inspect`) should make no such tie (*untried*, the first thing to try). If it does not work, a small
program started in that network with `podman unshare nsenter` can do the same, less locked down.

**The desk remembers nothing worth keeping.** Each page has a file that its `show` holds locked. The kernel drops the
lock when the process ends, however it ends, and the sweep removes what nobody holds. No desk can be "down" when a
session ends, and `run serve --journal` has nothing to bring back.

The same session gets the same address because the middle part is computed: a keyed fingerprint (HMAC) of the
session's id and the chosen name. No other session gets it, not even later. That matters because a browser keeps
storage and background scripts per address, and a reused address would hand them to the next app.

## 4. Which session is asking

agents-exe puts `AGENT_SESSION_ID` in the environment of the tools it starts, and replaces an inherited value. The
model chooses a tool's arguments, not that variable. A tool marked `"runs": "host"` runs outside the container.

| | A service tool on the machine | An HTTP tool with the session's id bound |
|---|---|---|
| Change in agents-exe | none | a new kind of bound value. Today it is a constant or a declared parameter |
| A listening server, and a secret for it | no | yes: other programs of the machine can reach its port |
| Keeps the container alive | yes | no: the call leaves no process, so the page dies five minutes later |
| A desk on another machine | no | possible |

**Recommendation: the service tool.** The binding would be a good feature of agents-exe, but this does not need it.

`show` asks agents-exe for the session's sandbox (`GET /v1/sessions/:id/sandbox`, so agents-exe has to run as a
server, with `--socket`). The answer has the container's real name, and the owner's session when a helper agent shares
its caller's container. `show` then checks the label `agents-exe.session` on that container.

**Can a session touch another's page?** From its container it reaches neither the desk's files, nor Podman, nor
agents-exe's socket. The tool acts for the session that called it, and no argument names a page or a session.
agents-exe lets a session list and stop only its own processes. The operator has `list` and `remove` on the machine.
*People* are not kept apart: everybody the sign-in lets in shares one agents-exe and all its sessions, as today.

## 5. Secrets

| Secret | Where | Who can read it | What stealing it gives | How to replace it |
|---|---|---|---|---|
| Tunnel key (case A) | a `0600` file; only the kit's container gets it | agents-exe's account, root | to pose as this machine: receive the requests for its names and answer them. Not the sign-in's cookie, which nginx removes; not another machine | delete it, `laptop up`, put the new public half in the hub's file |
| Key of the addresses | a `0600` file | the same | to compute addresses, which protect nothing | delete it; addresses change |
| Sign-in's client secret and cookie key | on the hub, untouched by the desk | root, the sign-in's user | to sign in as anybody | as today |
| LLM keys | untouched by the desk | agents-exe's account, root | to spend the owner's LLM budget | as today |

**None is in a session's container.** Somebody who breaks out of one becomes agents-exe's account and gets the tunnel
key. They also get the LLM keys, which are worth more.

**The three ways, compared**

| | Nothing in the container (proposed) | A token in the container | A tunnel per session, prepared in the image (the owner's idea) |
|---|---|---|---|
| Tool calls | one | one | none: the page is there from the start |
| What a session can leak | nothing | a token that opens pages until it expires | a tunnel key, good for that one name until the hub forgets it |
| In a snapshot | nothing | the token, if it is ever in a file | the key, if it is in a file |
| On the hub, per session | nothing | nothing | a key and an address, made in advance |
| On the machine | the desk | the desk, listening | nothing |

The tunnel per session has the fewest moving parts, keeps sessions apart best (the hub ties each key to one address),
and works where we control nothing but the image. Against it here:

- One image serves many sessions, so a key *in* it is the same for all. A key per session has to be handed over at the
  start, and agents-exe gives no secret when it creates a container, on purpose: a snapshot would keep it.
- The agent is root in its container and has the internet. A trick in a web page it reads can make it send the key
  away.
- A page is reachable without anybody having asked for it.
- In case B the container cannot reach the hub at all.

It is the better answer for containers on machines that are not ours. Its other half is kept: every page is a name
under one wildcard.

## 6. Other risks

**The page is written by an agent, which may have been tricked.** Treat it as a stranger's page at an address of
yours.

| Risk | What stops it | What does not |
|---|---|---|
| It takes the visitor's session | nginx removes the sign-in's cookie from what it passes on | a false login form. Only the address gives it away |
| It acts on another page, or on agents-exe, through the visitor's browser | nginx refuses requests that another site makes, except opening a link | a link that changes something when opened |
| It sets cookies for the whole domain | nginx narrows those in the answer's headers | a script can still set them, sign the visitor out, and confuse other sites under the same registered domain |
| It learns who visits | no name or account is passed on | the visitor's IP address, and what they type |

So **the pages belong under a registered domain that the owner uses for nothing else**. A subdomain is not enough for
the third line. agents-exe's own page has to be under the same domain (`agentsAddition`); there the second line
protects it. A second domain for the shown pages alone would need a second sign-in on the hub, which `PublicSites`
does not have.

**Who may look:** whoever the shared sign-in lets in. `show` has no "public" option, and the hub refuses public names
for a machine unless its entry says `public`. Those signed in can also list a machine's pages, so an address is no
secret.

**Limits**, in a file of the operator: 2 pages at once on the machine, 1 per session, 4 hours by default and 24 at
most. The app stays within its container's memory and processor limits. Not limited: traffic, and the share one page
takes of the gateway's 1024 connections.

**What the helper can reach:** the session's network, as the session itself, and one directory with one socket. No
capability, a read-only image, no secret. The app can answer it with any bytes, but cannot see its socket. On the
hub's machine the recipe's firewall rules keep sessions away from the machine and from private networks. On a laptop
nothing does: **an app shown from there can reach the home network**, and could show it to whoever is signed in.

**What is logged:** `show` writes a line at the start and at the end (session, address, port, why it ended). The hub's
nginx logs each request with the visitor's IP address and the full path, **query included**, as for all experiments
today. The gateway logs no requests.

## 7. What is reused, what is missing

**Reused unchanged:** the hub's `experiments`, `edge_gate` and shared sign-in, the tunnel's kit, the gateway (case A),
and the firewall rules on the account.

| Missing | Where |
|---|---|
| a session's container as a third kind of source, beside an image and a local port | `SreBox.Experiments` |
| `show`, `sweep`, `list`, `remove` | a new binary in `salmon-apps`, on that recipe, as `salmon-publish` is |
| the tool in the agent's template, the limits, the timer; the `bash` tool's description, which says that processes do not stay | `SreBox.AgentsExe` |
| names that lead to a socket, a machine without a tunnel (case B) | `Nginx.Edge`, `SreBox.PublicSites` |

**Not reused:** the request folder of `salmon-database-worker`. It separates a program that strangers talk to from a
program with power. Here the asker, agents-exe, already is the account with the power, and a followed folder can take
a minute to answer.

**agents-exe:** nothing is required. Two changes would help:

- *The address in the tool's answer.* A service's call answers with a process handle. The line with the address
  follows as a message, which should reach the model at its next step (*untried*).
- *A quiet end.* The end of a service is a message too, and may wake the model, which costs a call.

## 8. The first slice, and the cut

**First slice: cards 1 and 2.** On a laptop where `salmon-publish` works, an agents-exe run by the same user shows a
session's app behind the sign-in. The tool is one entry in the agent's file, written by hand.

**The test, without a real server,** as in `Test.ExperimentsSpec` (the user's systemd, rootless Podman): a container
with agents-exe's labels and a small web server in it, and a stand-in for agents-exe's socket.

- `show` gives an address, the gateway serves the app under it and a 404 under another.
- `podman rm -f` of the container works while the page is up, and the page goes away.
- After `kill -9` of `show`, one sweep leaves no helper, no name and no file.
- The same session gets the same address, another session another one.
- From inside the container, no socket, key or file of the desk can be found.
- A limit of a few seconds ends the page.

The sign-in and the tunnel have tests of their own (`Test.ExperimentsEdgeSpec`, the kit's). Then once by hand, with a
real agents-exe and a stand-in for the LLM: the container outlives its idle five minutes while the page is up, and is
saved after.

| # | Card | Size | Needs |
|---|---|---|---|
| 1 | Try the *untried* points in throwaway containers: joining a network by path and removing the container meanwhile; nginx as the helper; a service on the machine that keeps a container alive; the address reaching the model | small | |
| 2 | The new source in `SreBox.Experiments`, the binary, the test above, a page in the guide | medium | 1 |
| 3 | Case B on the hub: names to a socket, a machine without a tunnel | medium | 2 |
| 4 | `SreBox.AgentsExe`: the tool, the limits and the timer, from `agents.json` | small | 3 |
| 5 | The hub's log without queries for experiments; a limit of connections per page | small | |
| 6 | `show` also starts the app, given a command: one call in all | small | 2 |

## 9. Decided by the owner (2026-12-30)

Each question got the recommended answer.

1. **Which machine first?** A laptop (case A), since the hub's software does not change. If your agents
   are on the hub's machine, cards 3 and 4 are what you are waiting for, and they follow directly.
2. **A registered domain for these pages, used for nothing else?** Yes, before anybody but you looks at a
   page. For a first try alone, the present one will do.
3. **How long, and how many?** 4 hours by default, 24 at most, one page per session, two per machine.
   Each page holds one of the containers that may run at once, so raise that number (`running`) by two where the
   memory allows.
4. **Pages without a sign-in?** No, and no option for it. A person who wants something public uses
   `salmon-publish`.

## Where this departs from the first idea

The first idea, written in a hurry on the card, was an HTTP tool with a hidden token, and a desk that listens all the
time.

- **No token, no server.** Both ends are the same account of the same machine; a token between them protects nothing.
- **Not an HTTP tool.** It cannot carry the session's id today, and it would let the container be saved five minutes
  later.
- **The helper does not share the container's network by name.** That would keep agents-exe from removing the
  container.
- **An unguessable name is no protection,** since those signed in can list them. It is there so that no address is
  used twice.
