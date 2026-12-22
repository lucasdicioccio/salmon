# Prompting a person: steps salmon cannot do itself

Status: design for the owner to decide on; nothing here is implemented. Asked for in chat about console steps such as
Google's consent screen. The nodes for that screen wait for this document.

"Read" below means read in the source or in the linked page on 2026-12-22. What was tried, and what is only inferred,
is listed under [Evidence](#evidence).

## Recommendation

**A node never prompts. It declares a question and reads an answer file; whatever runs the graph does the asking.**

- **Question**: data on the node (title, steps, a few typed non-secret fields). **Answer**: a small file on the machine
  that evaluates the graph, tied to what the question was about. **Waiting**: a new outcome that blocks dependants like
  a failure does, but is not reported or counted as one.
- **Asking is a property of the driver**, so all the options are front ends over one question and one store:
  `run up --ask` in the terminal, markdown-eye (a), `run serve`'s own page (b), a page `run up` starts itself (d), and
  for a host nobody can reach, the status sink out and the signed document back (c).
- **Build (b) as the main surface, with the terminal first**; (d) comes with (b), because it is the same form and the
  same handler; (a) is an optional asker for a desktop, not the mechanism.
- **The first version refuses secret fields.** The person puts the secret in a file, and the node checks the file.

The reason is one constraint in today's code. If an `up` blocks until a person answers, then under `run serve` the pass
does not end, and the loop is a single consumer: every command, `quit` included, and every document a follower fetches
waits behind it (`Actions/Serve.hs`: `stopTending` waits for an `up` in flight). Under `run up` it holds the whole
sequential walk. So the question must outlive the attempt.

## What a prompt is

| Kind | Example | First version |
|---|---|---|
| Instruction to carry out | "create the consent screen with these values" | yes; confirmed by a probe if there is one, else by a tick box |
| Value to supply | the OAuth client id | yes, non-secret text with a validator |
| Choice | which of three regions | yes, a closed list |
| Approval | "may I fail over now?" | later: it is worth only as much as the identity behind it (see [Trust](#trust)), and it must expire |
| Secret | the OAuth client secret | refused: path and probe instead (see [Secrets](#secrets)) |

One question has steps and zero or more fields, so "create the client and tell me its id" is one question, not two.

```haskell
data Question = Question
    { questionName  :: Text                 -- key: file name, Ref, and wire id
    , questionTitle :: Text
    , questionSteps :: [Step]               -- text, optional https link, optional values to copy
    , questionAbout :: [(Text, Text)]       -- what the answer is valid for: project, redirect URI, ...
    , questionFields :: [Field]             -- Confirm | TextField validator hint | Choice [Text]
    , questionProbe :: Maybe (IO CheckResult)
    , questionUndo  :: [Step]               -- printed by down
    , questionDir   :: FilePath             -- where the answer file goes
    }
```

Everything here is public, like `help` and `notes`. The steps are plain text, so the terminal, the TUI, markdown-eye
and a browser can all show them. A recipe that wants a nicer card in the page can add `withCardTemplate` (Tramaj), as
any node can today.

## Node semantics

**`check`** answers, in order:

1. A probe that says the effect is there, and no fields to fill: `Success`, whoever did it and whenever.
2. No current answer: `Failure "waiting for an answer: TITLE"`.
3. An answer, but the probe disagrees: `Failure "answered, but: REASON"`. An answer never outranks a probe.
4. An answer, and the probe is satisfied or absent: `Success`. The wire says which (`basis: probe` or
   `basis: answer`), so nothing claims to have verified what a person only said.
5. A probe that could not tell: `Unknown`, passed through.

It is `Failure` and not `Unknown` on purpose. Once a node is up, `Upkeep` leaves `Unknown` alone (`restarts` acts on
`Failure` only), so an answer deleted later would never be asked for again.

**`up`** succeeds if the check would, and otherwise throws `AwaitingAnswer`. It never blocks and never reads a
terminal. A driver that knows nothing about questions sees a failed `up` and blocks the dependants, which is safe.

**`down`** removes the answer file, which salmon wrote, and prints `questionUndo`. It asks nothing: a failed `down`
blocks the teardown of everything underneath, and what a person did in a console is theirs to undo.

**Waiting, as the drivers see it.** The drivers recognise `AwaitingAnswer`, as `Upkeep` already recognises
`PreconditionUnmet`, and report `Waiting` where they would report `Failed`:

- Dependants are not run. They are reported `Blocked`, with the refs they wait for when a question is the only cause.
- Independent branches carry on.
- A pass's verdict has three values: converged, waiting, failed. A failure outranks waiting.
- Under `run serve` the node's convergence is `waiting`, and `Upkeep` puts it in the existing `awaiting` state: not
  counted toward `supGiveUpAfter`, dependants held, looked at again on the ladder that tops out at one minute.
- `Force` does not bypass a question, as it does not bypass a precondition.
- A `Contained` question holds up nothing above it, like any contained node.

**A second `up`** finds the answer and skips. **A later loss** (file removed, probe failing) reopens the question, with
the previous values prefilled. Dependants already up are not disturbed unless the node declares `RestForOne`.

**Relation to `Builtin/Guarded.hs`.** Same shape: refused to start is not failed, and nothing starts on a timer. But a
guard protects an operation salmon performs, while here there is none. This is therefore a separate marker on
`dynamics`, and `guarded` nodes keep reporting exactly what they report today. A window hold (`Op/Window.hs`) is not
reusable either: a held node is a `Skip`, and in one pass a skip lets its dependants run.

## Answers

One file per question, `questionDir/NAME.json`, mode 0600:

```json
{ "salmon-answer": 1, "question": "google-oauth-client",
  "about": "<sha256 of questionAbout and the fields' shapes>",
  "values": { "client_id": "1234-abc.apps.googleusercontent.com" },
  "by": "alice", "via": "run up --ask", "at": "2026-12-22T09:00:00Z" }
```

- **Location**: a path in the declaration, as recipes already do for other files. There is no global default. A node's
  `check` cannot see a driver flag, and dependants need a path known when the graph is built.
- **Restarts**: it survives them, being a file. A running `serve` notices a file written by another process within a
  minute, or at once with `recheck`.
- **Stale**: the answer is stale when `about` no longer matches. A new redirect URI asks again; a corrected typo in the
  steps does not. The digest covers the public question, never the answer.
- **Two people at once**: the file is created with `link(2)`, so the second gets "already answered by NAME", and must
  say `--replace` to overwrite.
- **Timeout and cancel**: a question has no deadline; unanswered is simply still waiting. Closing a form or pressing
  Ctrl-C answers nothing. To withdraw a question, withdraw the declaration.
- **Audit**: each accepted answer is appended to `questionDir/answers.log` (who, how, when, values), and `serve` emits
  an `answered` event.
- **Using a value**: the consumer reads the file at `up`, or a small node renders it into the format the consumer wants.
  `Nodes/Deferred.hs` works for a graph that must be built from the value, but hides that graph from `serve`.
  A question must not sit inside a deferred graph: declare it outside and `inject` it, as that module already advises.

## Where the person is

| Running | What happens |
|---|---|
| `run up` (as today) | Never asks, never hangs. Prints each open question at the end, exits 75 if waiting is all that is wrong |
| `run up --ask` in a terminal | Runs a pass, asks **all** the open questions together, runs again for what was not done, until none are left |
| The same, with nobody there (CI, cron) | Refused before the first node runs: "--ask needs a terminal" |
| `run serve` with a page | The node shows as waiting, the page has a "waiting for you" list and the form |
| `salmon-tui` | Same list, a form in the terminal, same HTTP route |
| Rust clients | Read-only today, so they show the question and its steps, and do not answer |
| Any host, any time | `run questions` lists them, `run answer NAME --value k=v` answers; both read the directive on stdin |

Two details matter:

- `run up` reads its directive on stdin and then points stdin at `/dev/null` (`stdinOnDevNull`), so asking opens
  `/dev/tty`. That works with a piped directive, and fails cleanly when there is no terminal.
- The second pass skips nodes the first one finished, through the existing `Gate`, so an `up` with no `check` does not
  run twice.

Exit code 75 is `EX_TEMPFAIL`, "try again later", so a script can tell waiting from broken. `run serve --once` uses it
too.

## The four options compared

| | (a) markdown-eye | (b) form in what follows the graph | (d) page started by salmon |
|---|---|---|---|
| What exists | A native Linux window. A `form` block of typed fields goes in on stdin, answers come out as JSON on stdout, cancel is exit 1 | Page, SSE stream, token and session sign-in, SSO front, TUI | warp and the page's files, behind the `http-server` build flag |
| Plain `run up`, no `serve` | Yes, on a desktop | No | Yes, with `--ask=web` |
| Person on another machine | No: it needs a display where it runs | Yes: `--http-tcp`, the SSO front, or `ssh -L` to the socket | Only through `ssh -L`, see below |
| Asks later, survives a restart | No: one process, one window | Yes | For the life of that `run up` |
| Several questions | A window each, or one combined form | A list | One page listing all |
| Verdict | An optional asker, `--ask=markdown-eye` | **The main surface** | The browser form for `run up` |

**Tramaj has no form today.** It evaluates a template to a document. An element can carry `action(...)`, but the
Halogen and React folds wire that to clicks and put continuous input "out of scope", and `specs/chat-hosts.md` there
refuses `form` and `input` tags. Salmon's own card contract (`ui/card-template.js`) ignores actions and allows neither
tag. So in (b) the form is drawn from the typed `Question`, and Tramaj stays what it is here: optional presentation.
Adding input elements to Tramaj would touch six implementations, and the terminal would still need the typed fields.

**markdown-eye does no validation**, and it has a `password` type that a first version must not use. Salmon turns a
`Question` into its markdown and its `form` block (`entry`, `list`, `question`), then validates what comes back.

### Option (d) in detail

The driver starts the page, not the node. That removes most of the difficulties:

- **Lifetime and ports**: one listener per `run up --ask=web`, on a port the kernel picks, open only while questions
  are. Several nodes asking share it, and two runs cannot clash.
- **Learning the URL**: printed on the terminal once it listens. No report or `--json` line carries it, and without a
  terminal `--ask` is refused, so it does not end up in a CI log.
- **Who may answer**: a random token, valid for that run, in the URL's fragment (`#t=...`), so no request line or
  `Referer` carries it. The page sends it back in a header; the server compares it with `sameSecret`, and checks `Host`.
  It is needed even on loopback, which every local user can reach.
- **Remote host**: bound to loopback only. The message also prints the `ssh -L` command to type. It never listens on a
  network: that is `run serve --http-tcp`, with its certificate and token.
- **Under `run serve`**: never started. Serve's own page shows the same form.
- **Built without `http-server`**: `--ask=web` is refused with the message `--http` already gives, and the terminal and
  `run answer` still work.

**(b) and (d) share everything but the listener**: one JSON form of `Question`, one script that draws it, one handler
that validates and stores, one answer file.

## Remote nodes

The rule that decides most cases: **the question belongs to the machine that evaluates the graph, so declare it where a
person is.** Google's console has nothing to do with the web server. Ask on the operator's machine, and send the
result with the nodes that already exist (`RemoteFile`, `SecretDelivery`).

| Case | Question out | Answer back |
|---|---|---|
| Graph evaluated here, effect elsewhere over ssh | It is local; nothing to do | Local |
| A parent runs `run up` over ssh (`Self.callSelf`) | The remote run exits 75, which ssh passes on; the parent's node is `Waiting`, not `Failed`. The parent then reads them with `run questions --json` over the same ssh | The parent's own `--ask` puts them to the person and sends each answer with `run answer NAME`; without `--ask` it only lists them |
| A reachable host running `serve` | Its page, through `ssh -L` or the SSO front | The same page |
| A follower with no inbound access | In the status document it already sends | In the signed document it already fetches |

For the ssh case: there is no terminal on the far side, because the directive travels on stdin and `callSelf` passes no
`-t`. So the remote run never asks; its parent does. All three calls send the same directive on stdin, and the remote
side validates and stores, as it would locally. A self-call also carries the remote graph (`RemoteOp`), so `run dag`
can show the questions beforehand, but only the remote host knows which are already answered.

For the follower:

- **Out**: the status document (`Serve/StatusSink.hs`) gains the open questions. `salmon-fleet questions DIR` folds
  them over the fleet, grouping hosts that ask the same thing. That fold is the aggregator; no new service.
- **Back**: the label's document gains an optional `answers` list: question, `about`, values, `by`, and a `host` when
  the answer is for one host only. `salmon-fleet answer` adds an entry, and `salmon-fleet sign` signs it as usual.
- The follower validates each entry exactly as a local answer, stores it, and rechecks the node. An entry for a
  question it does not have, or with another `about`, is reported and ignored. Replaying an old document is harmless.
- Removing an entry does not un-answer: `answers` are deliveries, not part of the desired set.
- An older follower ignores `answers`, since the document parser reads only the fields it knows. It keeps waiting.

## Trust

An answer is worth what a command is worth: whoever can answer can already declare an `up`. So it uses the same doors.

| Door | Who is let in | What `by` says |
|---|---|---|
| Terminal, `run answer` | Whoever can write the answer directory | The Unix login |
| Unix socket | File permissions | The socket and request number |
| `--http-tcp` | The shared token, or a session made from it | The client's address, not a person |
| SSO front | Its allow-list | Today, nothing: `serve` does not read the header the front sends |
| Signed document | A key trusted for that label | The signer's text, under that key |

`run serve --http-read-only` refuses answers as it refuses commands.

The SSO front already sends `X-Forwarded-Email` (oauth2-proxy's `--pass-user-headers`, on by default). An opt-in
`--http-user-header NAME`, on the unix socket only, would record it. It is right only when the front is the socket's
one client, so it stays off by default. Approvals should wait for it.

## Secrets

The first version has no secret field, and no constructor for one. Instead, a step gives the exact command to put the
bytes in a file (`install -m 600 /dev/stdin PATH`), and the probe checks that the file exists, is not empty, and is not
readable by others. The bytes never pass through a question, an answer, a report, `/events`, the sink or a document.
No digest of them is published either.

People will still paste a secret into the wrong box, so:

- The form says that answers are public.
- A validator runs **before** anything is stored or published, and its error never quotes the value. A client id must
  end in `.apps.googleusercontent.com`.
- This is why answers get their own route. `POST /command` publishes the line on `/events` as `enqueued` before anyone
  has looked at it, so a mistyped secret would already be out.

If secret entry is wanted later, it is a second kind of field whose value goes straight to
`SecretDelivery.installSecretBytes` and never to the answer file. The status sink and the document could never carry it.

## Wire and compatibility

| Where | Change |
|---|---|
| `/dag`, `/status`, `--json status`, sink | `question` on nodes that have one (public fields, `state`, `basis`, `by`, `at`); convergence value `waiting`; `waits_for` on nodes blocked only by questions |
| `/events` | `waiting` (updown stream), `answered` (serve stream, without the values) |
| `converge-stop` | `ok` stays true when only waiting is left, with `remaining` above 0, as a window hold does today |
| `POST /answer` | New. JSON body only. 200, 400 (invalid, value not quoted), 403 (read-only), 404, 409 (already answered, or `about` changed) |
| Pull document, status document | Optional `answers`; `question` fields. Neither format version changes |
| `/openapi.json`, `ReportJsonSpec`, `ServeApiSpec` | All of the above, in the same change |

A graph without a question produces the same bytes as before everywhere, pinned by the existing goldens. Existing
clients keep working: the Haskell and Rust models hold convergence as text and ignore event kinds they do not know,
and show the new state at their next read. The page's header counts `blocked` as errored, and must leave out nodes
blocked only by a question.

## Example 1: Google's consent screen and client secret

**What Google allows** (read in its documentation):

- The one API that created such clients, the IAP OAuth Admin API, has been deprecated since 22 January 2025, with
  [shutdown listed for 19 March 2026](https://docs.cloud.google.com/iap/docs/deprecations). Google's
  [migration page](https://docs.cloud.google.com/iap/docs/deprecations/migrate-oauth-client) sends custom clients to
  the console. It only ever made clients
  [owned by IAP, under an internal brand](https://docs.cloud.google.com/sdk/gcloud/reference/iap/oauth-clients/create).
- `gcloud iam oauth-clients` is for
  [workforce identity federation](https://docs.cloud.google.com/iam/docs/workforce-manage-oauth-app), not Google
  accounts.
- We found no other public API for an ordinary web client. That is an absence of evidence, not a statement by Google.
- The full client secret can be seen and downloaded
  [once, at creation](https://support.google.com/cloud/answer/15549257?hl=en). Clients unused for six months are
  deleted. Changes take from five minutes to a few hours to apply.
- The console pages are [Branding](https://support.google.com/cloud/answer/15549049?hl=en),
  [Audience](https://support.google.com/cloud/answer/15549945?hl=en) and Clients. An external app in testing allows 100
  test users, whose consent lasts seven days.

**The declaration.** One question, `google-oauth-client`, on the operator's machine, in front of the nodes that deliver
to the host running `SreBox.SsoFront`. It is *about* the project and the redirect URI, the latter from
`SsoFront.redirectUrl` rather than typed twice. Its steps link to the three pages with the values to copy (app name,
support email, authorized domain, audience, redirect URI), then say where to save the secret. One field, `client_id`.
The probe checks the secret file.

**End to end:**

1. `my-salmon config ... | my-salmon run up --ask`. The project and API nodes run; the question waits; the delivery and
   the front are blocked; anything unrelated finishes.
2. The terminal shows the steps. The person works through the console, saves the secret with the printed command, and
   pastes the client id. Pasting the secret there is refused, and not echoed back in the error.
3. The answer is stored, the probe finds the secret, and the second pass delivers both and starts the front.
4. A second `run up` skips the question. A new public URL makes it stale, and it asks again with the old id prefilled.
5. In CI the same command without `--ask` prints the question and exits 75.

**What the consumer card must add**: `SsoFront` takes the client id as text at graph build and puts it in argv, but the
answer exists only later. oauth2-proxy has no client-id file, but it reads `OAUTH2_PROXY_CLIENT_ID`, and `Quadlet`
already supports a watched `EnvironmentFile`. So: an option to take the id from an env file rendered from the answer.

**What this cannot verify**: that the consent screen looks right. A file that exists is not a working client. Google's
token endpoint should distinguish a wrong client from a wrong code (RFC 6749 section 5.2), so a stronger probe may be
possible, and it would notice a client deleted for inactivity. That is untested, and belongs to that card.

## Example 2: a follower behind a home router

`web-3` follows label `edge` with no inbound access, and takes part in a WireGuard mesh. Its router speaks no UPnP, so
`Nodes/PortMapping.hs` cannot open the port. A person must, and must say which public port they used.

1. The document's seed declares the question `router-forward`, *about* the internal address and UDP 51820, with fields
   `public_port` and a tick box. No probe: a host cannot reliably test its own forward from inside.
2. The pass ends with the node `waiting` and its dependants blocked. Everything else on `web-3` converges and is tended.
3. The next status document carries the question. The operator runs `salmon-fleet questions DIR`:

   ```text
   router-forward   web-3   2h   Forward a UDP port to 192.0.2.7:51820
   ```

4. The operator configures the router, adds the answer with `salmon-fleet answer` (`--host web-3`,
   `--question router-forward`, `--value public_port=51821`, `--confirm`), signs the document and publishes it.
5. `web-3` fetches it, verifies the signature and the label, validates and stores the answer, and rechecks. The
   endpoint node reads the port. The status document now says `basis: answer, by: alice`, never "verified".
6. The internal address changes: `about` differs, the old answer is stale, and the question is back in the fold. The
   answer still in the document is reported as stale and ignored.

If the host dies meanwhile, its row goes stale like any other. Nothing decides on its behalf.

## Slices

Sizes are guesses, in lines including tests.

1. **Ask from a terminal** (about 1,300). `Question`, the store and the node; `Waiting` through both one-shot drivers,
   `Upkeep` and `serve`; exit 75; `run up --ask` with the terminal and markdown-eye, `run questions`, `run answer`; the
   read side of the wire with OpenAPI and goldens. The page shows a waiting node, without a form.
   *Done when* example 1 runs up to the front on a fake probe. The consent-screen card can start here.
2. **Answer in a browser** (about 1,000). `POST /answer`, the page's list and form, the TUI's form, `run up --ask=web`
   on the same form and handler, and `--http-user-header` if chosen.
   *Done when* a question is answered in a real browser through `serve` and through `run up`.
3. **Remote and fleet** (about 800). Asking and answering through `callSelf`, questions in the sink, `salmon-fleet questions` and
   `answer`, `answers` in documents, the Rust clients' display.
   *Done when* example 2 runs with a signed directory registry, and a parent answers a remote run's question over ssh.

Not planned: secret fields, approvals, reminders (e-mail, chat), localisation, multi-page forms.

## Decisions for the owner

1. **Is the driver the one to ask, and the node only declares?** Otherwise each node opens its own page or terminal and
   blocks. *Recommended: the driver asks.* Everything else rests on this.
2. **Does `run up` ask on its own when it has a terminal?** Automatic, or only with `--ask`. *Recommended: only with
   `--ask`*, so no existing script starts to hang.
3. **What does a run that only waits exit with?** 75, 1 like a failure, or 0. *Recommended: 75.* 0 would let CI believe
   it had finished.
4. **Secret fields?** Refused, with a file and a probe instead, or a masked field from the start. *Recommended:
   refused.*
5. **How does an answer reach a follower?** In its signed document, or through a new channel such as an answers
   directory. *Recommended: the document*, which reuses the signature, the label rule, the cache and the history.
6. **Record the SSO e-mail as who answered?** An opt-in header flag in slice 2, or not at all. *Recommended: opt-in.*
7. **Does markdown-eye go in slice 1?** As `--ask=markdown-eye`, or left out. *Recommended: in.* It is the best view of
   long steps on a desktop, for perhaps a hundred lines.

## Evidence

**Read in this repository**: `Builtin/Guarded.hs`, `Op/{Guard,Window,Contained,Status,CardTemplate}.hs`,
`Actions/{UpDown,Concurrent,Upkeep,Serve}.hs`, `Actions/Serve/{Http,Events,StatusSink}.hs`,
`Actions/Follow.hs` and `Follow/Signature.hs`, `Actions/Fleet.hs`, `Builtin/CommandLine.hs`,
`Nodes/{Self,Ssh,Deferred,SecretDelivery}.hs`, `SreBox/SsoFront.hs`, the page, both client models, the specs for
`serve` and pull mode. The large modules were read in the parts that matter here, not from end to end.

**Read elsewhere** (public repositories): [markdown-eye](https://github.com/lucasdicioccio/markdown-eye) at `a2d96c7`
(README, form code, its `interrogate` skill); [tramaj](https://github.com/lucasdicioccio/tramaj) at `aff1666` (README,
the reference's actions section, `chat-hosts.md`, both folds);
[oauth2-proxy's options](https://oauth2-proxy.github.io/oauth2-proxy/configuration/overview/); Google's pages linked in
example 1.

**Tried**: a shell stand-in that reads a piped directive, points stdin at `/dev/null`, then opens `/dev/tty`. It asks
and reads the answer under a pseudo-terminal, and fails to open the device under `setsid`.

**Inferred, not run**: every statement about how the new outcome will behave in the drivers; that `serve` blocks behind
a waiting `up`; that older followers and clients ignore the additions; `ssh -L` to the page. Google's console and APIs
were not touched, and markdown-eye was not started.
