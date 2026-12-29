# Scaleway: Elastic Metal servers

`Salmon.Builtin.Nodes.Scaleway.*` (package `salmon-ops`) has three nodes for Scaleway's dedicated servers:

| Node | `up` | `down` |
|---|---|---|
| `ElasticMetal.server` | waits until a server that is there is ready; changes nothing | nothing |
| `ElasticMetal.installedServer` | installs an operating system on it, **which erases its disks**, if the declaration allows it | nothing |
| `ElasticMetal.orderedServer` | **orders a server, which is billed**, and waits for it | **deletes it, disks included** |

Written from public documentation, tested against a stand-in, and **run once against Scaleway**, on 2026-12-29: one hourly
server, ordered, installed over and deleted ("What was seen"). Read "What is not known" before relying on the rest.

## Declaring

```haskell
import Salmon.Builtin.Nodes.Scaleway.CloudInit (CloudInit (..))
import Salmon.Builtin.Nodes.Scaleway.Core
import Salmon.Builtin.Nodes.Scaleway.ElasticMetal

api :: Api
api = scaleway "/etc/salmon/scaleway-secret-key"   -- an API key's secret key, and nothing else in the file

project :: Project
project = Project "11111111-1111-4111-8111-111111111111"

rented :: ServerOrder
rented = ServerOrder
    { orderKey = "web-1"                 -- names this order in the Project; never use it again for another one
    , orderProject = project
    , orderZone = Zone "ZONE"
    , orderOffer = "OFFER"
    , orderBilling = Hourly
    , orderServerName = "web-1"
    , orderFirstInstall = Just OsInstall
        { installOs = Os "22222222-2222-4222-8222-222222222222"
        , installHostname = "web-1"
        , installSshKeys = ["33333333-3333-4333-8333-333333333333"]   -- ids of keys registered in the Project
        , installUser = Nothing
        , installCloudInit = Just (Reachable "deploy" ["ssh-ed25519 AAAA... me"])
        }
    , orderRecordFile = "/var/lib/salmon/scaleway/web-1.json"         -- the directory must exist
    , orderPace = every 120 30                                        -- 120 looks, 30 seconds apart
    }

node = orderedServer reporter api rented
```

What needs the server's address is built once it is known, with `Nodes.Deferred`:

```haskell
deferred r Deferred
    { deferredName = "web-1"
    , deferredHelp = "what runs on web-1"
    , deferredRead = orderedServerAddress api rented      -- or: serverAddress api (ServerRef project zone theId)
    , deferredGraph = \address ->
        onTheMachine (Remote "deploy" address)
            `inject` waitUntil (untilProbe "web-1-ssh" (ProbeTcp address 22) 600)   -- Nodes.Readiness
    } `inject` node
```

**Wait for ssh**, as above. Scaleway says that an install is completed before the installed system has started, so the node is done
one to three minutes before anybody can log in.

The login is yours to give. Each image has a user of its own: `ubuntu` on Ubuntu, where root cannot log in, and `root` on Debian.
With another user, what needs root goes through `sudo`.

To install on a server that is there, say which server may be erased and what is on it now:

```haskell
installedServer reporter api ServerInstall
    { installServer = ServerRef project zone theId
    , installWhat = ...
    , installErase = Just (Erase theId (ListedOs (Os theOldSystem)))
    , installRecordFile = "/var/lib/salmon/scaleway/web-1-install.json"
    , installPace = every 120 30
    }
```

`Nothing` in `installErase` only looks. `NoListedOs` is for a server on which Scaleway lists no system, and `UnlistedOs` for one
that answers ping all the same, or is in rescue mode: a system installed by hand is not listed.

## What keeps it from ordering twice, erasing or deleting

- **The mark.** An order sends the tag `salmon-order:KEY`. It is looked for before ordering. Only a server with that very tag,
  read again by its id just before, is deleted; a server rented by hand has none, and a name proves nothing. A server of the
  declared *name* without the mark stops the order.
- **The record.** A file, on the disk before the order leaves. If the answer is lost and no marked server is in the list, nothing
  is ordered any more: look in the console, and remove the file if nothing was ordered. Keep these files. From a second machine,
  or without them, only the mark protects, and Scaleway does not say how soon a new server is in the list.
- **No clear answer is a failure**: a timeout, a server error, a page that is not JSON, a list that does not add up. No request
  is repeated by itself.
- **The permission to erase is spent once used.** It names the server and the system on it; after the install it fits no more. If
  somebody puts the old system back by hand, the record of the install stops a second one.
- **Changes are reported, not applied**: another cloud-init document, hostname or key on an installed server
  (`LeftAlone`), another billing period. Another offer for the same key fails.
- `down` refuses a server that is protected, that somebody subscribed to a commitment, or whose deletion is scheduled.

## Money

From Scaleway's documentation, the prices in its published test recordings and its API (October and December 2026, without tax;
they change):

- The price is read from the API just before ordering, and reported.
- Hourly: billed for the 60 minutes that begin ("a server order at 11h32 will be paid until 12h32"), and until the server is
  *deleted*. A stopped server stays allocated. The cheapest x86 offer seen was `EM-A116X-SSD` at EUR 0.077 an hour, without a setup
  fee (the same on 2026-12-29, when only one of six zones had any left).
- Monthly: a one-time fee of one month is due at once, and is not given back. For orders since April 2026 there is no voucher for
  it either. From monthly one cannot go back to hourly. What deleting in the middle of a month costs is not written.
- An order here never subscribes to a commitment (`commitment_period`), and an image with a paid licence is refused.
- Deleting wipes the disks for good. Flexible IPs go back to the pool and **are billed until deleted there**.

## Cloud-init

- Which images know it: the API says so for each (`cloud_init_supported`), and salmon asks. In December 2026: Ubuntu 22.04, 24.04
  and 26.04, and Debian 12 and 13, among others.
- Which *offers* know it: they carry the tag `cloud-init`. No field and no documentation says so. It is concluded from a published
  recording of December 2025, where the offer that was refused with "cloud-init is not supported on this offer" had no such tag
  and the one that was accepted had it. In December 2026 a few offers lacked it, and the same offer can have it in one zone and
  not in another. salmon refuses such an order before it is sent: Scaleway's own refusal is a `503`, which cannot be told from an accident
  and would leave a person to look.
- It is sent as the server's `user_data`, in base64: with the order, or before the install. 16 KiB at most, a limit found in the
  Terraform provider only.
- When it runs: the changelog says at first boot; the Terraform provider's page says that a changed document applies after a
  reboot. Seen: at the first boot of each install, the document handed over last. salmon never changes the document of an
  installed server, so what a reboot does with a changed one was not tried.
- `cloud-init status` can say `degraded done` and be fine: it asks for the document before the network is up, and
  again after.
- **Whoever may read the server can read the document**: the API gives it back, and cloud-init keeps a copy on the machine. No
  secret in it. `Reachable user keys` makes a user with your keys and `sudo`; do the rest with salmon over ssh.

## What was seen

One run, on 2026-12-29, with a key limited to a Project of its own: an hourly `EM-A116X-SSD` in `pl-waw-3`, Ubuntu 24.04, a `Reachable`
cloud-init. Times from the order:

| After | |
|---|---|
| 0 s | `up`: the order is answered in 0.7 s, with the tag, the document and the state `ordered`; it has no address yet |
| 41 s | `ready`, with its addresses; the install is `installing` |
| 10 min 8 s | the install is `completed`, and `up` ends |
| 10 min 27 s | `up` again: two reads, nothing ordered |
| 13 min | ssh answers. The cloud-init's user is in, `sudo` works |
| 13 min 52 s | `installedServer`: Debian 13 over Ubuntu, permitted for that system, with another document |
| 23 min 40 s | completed. `up` again sends nothing. ssh answers 77 seconds later, with the new document's user |
| 25 min 4 s | `up` of the order: orders nothing, reports the other system and the other document |
| 25 min 10 s | `down`: deleted, and `404` within 21 seconds. A second `down` finds nothing |

No server, flexible IP or key was left, read apart from salmon. **Cost: one begun hour, EUR 0.077** without tax, from the price and
the billing rule: the bill was not seen.

What was not as the stand-in had it (it is corrected):

- A new server has no address until it is delivered. `orderedServerAddress` is then `Nothing`, as intended.
- `ping_status` is no measure of the system: the installer answers ping before the install is over, and Scaleway said "unknown" of a
  machine that did answer. So `NoListedOs` can fit a server that something runs on; the permission is yours to weigh.
- Offers have tags, `cloud-init` among them (see "Cloud-init").

Also answered: a page of a list holds at most 100 entries (more is refused), and at least 48 without asking; monthly offers are still
sold, nearly all with a one-time fee; a deleted server is a `404` by its id and is gone from the list.

## What is not known

Not found in the documentation, or found to say two things, and not shown by the one run. For each, what salmon does:

| Open | Here |
|---|---|
| Whether an order can be sent twice safely (no idempotency key was found) | mark, record, and never again without a person |
| How soon a new server, and its tags, are in the list (it was there when looked for a minute later) | the record; not relied upon |
| Whether a key that may order but not list gets an error or an empty list | **give the key the right to read all servers of the Project** |
| Whether a `5xx` or a `409` can come after the order was accepted | unclear, so: maybe |
| How often one may ask (a look every 20 seconds was fine) | the pace is yours |
| Whether a server without a system answers ping (an example shows one) | then `UnlistedOs` has to be said |
| The limits on tags | one tag, of at most 76 characters |

## Not here

Reboot, rescue mode, flexible IPs, private networks, partitioning, registering ssh keys, images that need a password (Windows,
Proxmox), a switch to monthly billing, commitments, and Instances (virtual machines). For those, "Scaleway.Core" and
"Scaleway.Guard" are made to be shared: a product gives a `Goods` (how to list, read and delete it).

## Never tried for real

A lost or unclear answer, a refused order, a second machine without the record, a monthly order, an install that fails, a server
without a system, `installedServer` with `NoListedOs` or `UnlistedOs`, `server` waiting for one that is busy, `Deferred` after an
order, a protected or committed server, any other offer or zone. For another real run: a Project of its own, a key that sees nothing
else, a budget, and a clean-up that does not depend on the test's end: whatever carries the `salmon-order:` tag of that run
is to go.

## Sources

Read on 2026-12-29. `www.scaleway.com` answers automated readers with a `403`, so these are the public repositories the pages and
clients are made from; **the API reference itself was not read**.

- Documentation, [scaleway/docs-content](https://github.com/scaleway/docs-content) at `220b0a92`, `pages/elastic-metal/`:
  [create](https://www.scaleway.com/en/docs/elastic-metal/setup-lifecycle/create-server/),
  [install](https://www.scaleway.com/en/docs/elastic-metal/setup-lifecycle/install-server/),
  [reinstall](https://www.scaleway.com/en/docs/elastic-metal/setup-lifecycle/reinstall-server/) ("permanently erases the disk"),
  [delete](https://www.scaleway.com/en/docs/elastic-metal/setup-lifecycle/delete-server/),
  [billing period](https://www.scaleway.com/en/docs/elastic-metal/setup-lifecycle/change-billing-period/),
  [rescue mode](https://www.scaleway.com/en/docs/elastic-metal/monitoring-recovery/use-rescue-mode/),
  [FAQ](https://www.scaleway.com/en/docs/elastic-metal/faq/),
  [cloud-init](https://www.scaleway.com/en/docs/elastic-metal/concepts/glossary/#cloud-init),
  [one API call](https://www.scaleway.com/en/docs/elastic-metal/api-cli/elastic-metal-with-api/),
  [the command line](https://www.scaleway.com/en/docs/elastic-metal/api-cli/elastic-metal-with-cli/); the changelog of
  2025-10-31 (cloud-init).
- The API's requests, answers and states: [scaleway-sdk-go](https://github.com/scaleway/scaleway-sdk-go) at `12bf62ae`,
  `api/baremetal/v1/baremetal_sdk.go`, `scw/errors.go`, `api/iam/v1alpha1/iam_sdk.go`.
- Recorded exchanges: [scaleway-cli](https://github.com/scaleway/scaleway-cli) at `39942341`,
  `internal/namespaces/baremetal/v1/testdata/`, and
  [terraform-provider-scaleway](https://github.com/scaleway/terraform-provider-scaleway),
  `internal/services/baremetal/testdata/` (order, delivery, install, a cloud-init document, its change, a refusal, a deletion).
- The 16 KiB, and what the provider reinstalls on: its `docs/resources/baremetal_server.md`.

`scw`, Scaleway's command, can describe, list, order, install, reboot (also into rescue mode), start, stop, update and delete these
servers, add options and flexible IPs. salmon does not run it: its exit code does not tell a refused order from a lost answer, and
a cloud-init document would be in its arguments.
