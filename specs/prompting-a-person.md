# Prompting a person: steps salmon cannot do itself

Status: design, with the owner's [decisions](#decisions) of 2026-12-22 applied. **Slice 1 is implemented**
(2026-12-23), with Google's consent screen as its first use; [Slices](#slices) says where it differs from the text here.
Slices 2 and 3 are not. Asked for in chat about console steps such as Google's consent screen.

"Read" below means read in the source or in the linked page on 2026-12-22. What was tried, and what is only inferred,
is listed under [Evidence](#evidence).

## The design in short

**A node never prompts. It declares a question and reads an answer file; whatever runs the graph does the asking.**

- **Question**: data on the node (title, steps, a few typed fields). **Answer**: a small file on the machine that
  evaluates the graph, tied to what the question was about. **Waiting**: a new outcome that blocks dependants like
  a failure does, but is not reported or counted as one.
- **Asking is a property of the driver**, so all the options are front ends over one question and one store:
  `run up --ask` in the terminal, markdown-eye (a), `run serve`'s own page (b), a page `run up` starts itself (d), and
  for a host nobody can reach, the status sink out and the signed document back (c).
- **(b) is the main surface, but the terminal and markdown-eye (a) come first**; (d) comes with (b), because it is the
  same form and the same handler.
- **A field can be secret, from the first slice.** It is masked where it is typed, and goes straight to its own file
  with an owner and a mode. The answer file, the log, every report and every status document say only that it was given.
  A follower's document is signed but not private, so there the value is also encrypted to the one host it is for. See
  [Secrets](#secrets).

The reason is one constraint in today's code. If an `up` blocks until a person answers, then under `run serve` the pass
does not end, and the loop is a single consumer: every command, `quit` included, and every document a follower fetches
waits behind it (`Actions/Serve.hs`: `stopTending` waits for an `up` in flight). Under `run up` it holds the whole
sequential walk. So the question must outlive the attempt.

## What a prompt is

| Kind | Example | First version |
|---|---|---|
| Instruction to carry out | "create the consent screen with these values" | yes; confirmed by a probe if there is one, else by a tick box |
| Value to supply | the OAuth client id | yes, public text with a validator |
| Choice | which of three regions | yes, a closed list |
| Approval | "may I fail over now?" | later: it is worth only as much as the identity behind it (see [Trust](#trust)), and it must expire |
| Secret | the OAuth client secret | yes, one line, masked, stored in its own file (see [Secrets](#secrets)) |

One question has steps and zero or more fields, so "create the client, and give me its id and its secret" is one
question, not three.

```haskell
data Question = Question
    { questionName  :: Text                 -- key: file name, Ref, and wire id
    , questionTitle :: Text
    , questionSteps :: [Step]               -- text, optional https link, optional values to copy
    , questionAbout :: [(Text, Text)]       -- what the answer is valid for: project, redirect URI, ...
    , questionFields :: [Field]             -- Confirm | TextField validator hint | Choice [Text]
                                            -- | SecretField Placement SecretShape
    , questionProbe :: Maybe (IO CheckResult)
    , questionUndo  :: [Step]               -- printed by down
    , questionDir   :: FilePath             -- where the answer file goes
    }
```

Everything here is public, like `help` and `notes`: a `SecretField` says where the secret goes and what it looks like,
never what it is. The steps are plain text, so the terminal, the TUI, markdown-eye and a browser can all show them. A
recipe that wants a nicer card in the page can add `withCardTemplate` (Tramaj), as any node can today.

## Node semantics

**`check`** answers, in order:

1. A probe that says the effect is there, and no fields to fill: `Success`, whoever did it and whenever.
2. No current answer: `Failure "waiting for an answer: TITLE"`.
3. An answer, but the probe disagrees, or a secret field's file is missing, empty, or has the wrong owner or mode:
   `Failure "answered, but: REASON"`. An answer never outranks a probe.
4. An answer, and the probe is satisfied or absent: `Success`. The wire says which (`basis: probe` or
   `basis: answer`), so nothing claims to have verified what a person only said.
5. A probe that could not tell: `Unknown`, passed through.

It is `Failure` and not `Unknown` on purpose. Once a node is up, `Upkeep` leaves `Unknown` alone (`restarts` acts on
`Failure` only), so an answer deleted later would never be asked for again.

**`up`** succeeds if the check would, and otherwise throws `AwaitingAnswer`. It never blocks and never reads a
terminal. A driver that knows nothing about questions sees a failed `up` and blocks the dependants, which is safe.

**`down`** removes the answer file, which salmon wrote, and prints `questionUndo`. A secret's file goes too, if it is
still the one salmon installed (see [Secrets](#secrets)). It asks nothing: a failed `down`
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
the previous values prefilled, secrets excepted. Dependants already up are not disturbed unless the node declares
`RestForOne`.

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
  "secrets": { "client_secret": { "path": "/home/alice/web/client-secret", "inode": 1311768, "mtime": "..." } },
  "by": "alice", "via": "run up --ask", "at": "2026-12-22T09:00:00Z" }
```

- **Location**: a path in the declaration, as recipes already do for other files. There is no global default. A node's
  `check` cannot see a driver flag, and dependants need a path known when the graph is built.
- **Restarts**: it survives them, being a file. A running `serve` notices a file written by another process within a
  minute, or at once with `recheck`.
- **Secrets are not in it**: `secrets` names the file each one went to, and identifies that file for `down`. No value, no
  length, no digest.
- **Stale**: the answer is stale when `about` no longer matches. A new redirect URI asks again; a corrected typo in the
  steps does not. The digest covers the public question, never the answer. A stale answer does not delete or move a
  stored secret: see [Stale secrets](#stale-secrets).
- **Two people at once**: storing takes a lock on the question (`flock` on `questionDir/NAME.lock`), so the second gets
  "already answered by NAME" before anything of theirs is written, and must say `--replace` to overwrite. `link(2)` on
  the answer file alone is not enough, since the loser's secret would already be in place.
- **Timeout and cancel**: a question has no deadline; unanswered is simply still waiting. Closing a form or pressing
  Ctrl-C answers nothing. To withdraw a question, withdraw the declaration.
- **Audit**: each accepted answer is appended to `questionDir/answers.log` (who, how, when, values, and for a secret
  only the word `stored` or `kept`), and `serve` emits an `answered` event.
- **Using a value**: the consumer reads the file at `up` (for a secret, its own file, by the path recipes already take),
  or a small node renders it into the format the consumer wants. `Nodes/Deferred.hs` works for a graph that must be
  built from the value, but hides that graph from `serve`. A question must not sit inside a deferred graph: declare it
  outside and `inject` it, as that module already advises.

## Where the person is

| Running | What happens |
|---|---|
| `run up` (as today) | Never asks, never hangs. Prints each open question at the end, exits 75 if waiting is all that is wrong |
| `run up --ask` in a terminal | Runs a pass, asks **all** the open questions together, runs again for what was not done, until none are left |
| The same, with nobody there (CI, cron) | Refused before the first node runs: "--ask needs a terminal" |
| `run serve` with a page | The node shows as waiting, the page has a "waiting for you" list and the form |
| `salmon-tui` | Same list, a form in the terminal, same HTTP route |
| Rust clients | Read-only today, so they show the question and its steps, and do not answer |
| Any host, any time | `run questions` lists them, `run answer NAME --value k=v` answers, `--secret k` asks for a secret masked; both read the directive on stdin |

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
| Secret field | Masked; comes back on a pipe only salmon reads | Masked; `POST` over the socket or TLS | Masked; `POST` over loopback |
| Verdict | An optional asker, `--ask=markdown-eye`, in the first slice | **The main surface** | The browser form for `run up` |

**Tramaj has no form today.** It evaluates a template to a document. An element can carry `action(...)`, but the
Halogen and React folds wire that to clicks and put continuous input "out of scope", and `specs/chat-hosts.md` there
refuses `form` and `input` tags. Salmon's own card contract (`ui/card-template.js`) ignores actions and allows neither
tag. So in (b) the form is drawn from the typed `Question`, and Tramaj stays what it is here: optional presentation.
Adding input elements to Tramaj would touch six implementations, and the terminal would still need the typed fields.

**markdown-eye does no validation.** Salmon turns a `Question` into its markdown and its `form` block (`entry`, `list`,
`question`, and `password` for a secret), then validates what comes back.

### Option (d) in detail

The driver starts the page, not the node. That removes most of the difficulties:

- **Lifetime and ports**: one listener per `run up --ask=web`, on a port the kernel picks, open only while questions
  are. Several nodes asking share it, and two runs cannot clash.
- **Learning the URL**: printed on the terminal once it listens. No report or `--json` line carries it, and without a
  terminal `--ask` is refused, so it does not end up in a CI log.
- **Who may answer**: a random token, valid for that run, in the URL's fragment (`#t=...`), so no request line or
  `Referer` carries it. The page sends it back in a header; the server compares it with `sameSecret`, and checks `Host`.
  It is needed even on loopback, which every local user can reach.
- **When the run ends**: the form works only while the event stream the page opened is still up. When it closes, the page
  clears and disables every field, so a tab left open cannot send a secret to whichever process gets the port next.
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
| A parent runs `run up` over ssh (`Self.callSelf`) | The remote run exits 75, which ssh passes on; the parent's node is `Waiting`, not `Failed`. The parent then reads them with `run questions --json` over the same ssh | The parent's own `--ask` puts them to the person and sends each answer with `run answer NAME --answer-on-stdin`; without `--ask` it only lists them |
| A reachable host running `serve` | Its page, through `ssh -L` or the SSO front | The same page |
| A follower with no inbound access | In the status document it already sends | In the signed document it already fetches |

For the ssh case: there is no terminal on the far side, because the directive travels on stdin and `callSelf` passes no
`-t`. So the remote run never asks; its parent does. All three calls send the same directive on stdin, and the remote
side validates and stores, as it would locally. With `--answer-on-stdin`, stdin is one object holding the directive and
the answer, so no value is in an argv on either machine. A self-call also carries the remote graph (`RemoteOp`), so `run
dag` can show the questions beforehand, but only the remote host knows which are already answered.

For the follower:

- **Out**: the status document (`Serve/StatusSink.hs`) gains the open questions. `salmon-fleet questions DIR` folds
  them over the fleet, grouping hosts that ask the same thing. That fold is the aggregator; no new service.
- **Back**: the label's document gains an optional `answers` list: question, `about`, values, `by`, `at`, and a `host`
  when the answer is for one host only. A secret is there only as `sealed`, and such an entry must name its host (see
  [In a follower's document](#in-a-followers-document)). `salmon-fleet answer` adds an entry, and `salmon-fleet sign`
  signs it as usual.
- The follower validates each entry exactly as a local answer, stores it, and rechecks the node. An entry for a
  question it does not have, or with another `about`, is reported and ignored.
- **Replay**: the follower keeps, beside the answer, the `at` of the last document entry it accepted for each question,
  and ignores an earlier one. An old document therefore cannot put back an old value or a rotated secret. The same entry
  seen again applies only if there is no current answer. A later one overwrites a current answer only if it says
  `replace`, the same rule as `--replace`.
- **Signed only**: a follower running without `--follow-key` ignores `answers`, and says so.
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

A `SecretField` is masked where it is typed and write-only after that: whoever may answer may set it, and no route,
command or document gives it back. The rules every way of asking keeps:

- **One path for the bytes.** They go from the asker to `SecretDelivery.installSecretBytes` and nowhere else, in a type
  whose `Show` prints `<secret>` and which has no `ToJSON`. That function already refuses a mode that lets others read,
  writes a `0600` temporary file beside the destination, sets the owner, and renames.
- **Never at graph build.** The driver holds the bytes only while it stores an answer, between passes. `check` and `up`
  look at the file, as for any other secret.
- **Never published**: not in a report, `help`, `notes`, an argv, failure text, `/dag`, `/status`, `/events`, the answer
  file, `answers.log`, the sink, or a document in clear. No digest and no length either. What is published is the field's
  name, its path, and whether it is set.
- **Errors are fixed text.** `SecretShape` is data (a prefix, a minimum and a maximum length), not a function, so an
  author cannot quote the value in a message: "client_secret does not look like a Google client secret". A body or an
  answer that is not valid JSON is refused without the decoder's message, because aeson's repeats the input (tried, see
  [Evidence](#evidence)).
- **One line, at most 4 KiB**, stored exactly, with no newline added. Private keys and other files keep the older way: a
  step with the command (`install -m 600 /dev/stdin PATH`) and a probe on the file.

Not protected: the process's memory is not scrubbed, so swap and core dumps are as exposed as for any secret salmon
reads today. Root on the machine sees everything.

### Storing

The placement (`path`, owner, group, mode) is in the declaration, `0600` and the current user unless it says otherwise.
Its directory is its own node, and storing refuses one that others can write to. Under the question's lock:

1. Validate every field. If one is wrong, nothing is written.
2. On `--replace`, remove the old answer file, which reopens the question.
3. Install the secrets, then write the answer file last. It is the commit.

A crash in between leaves the question open, never an old client id marked as answered beside a new secret. Consumers
notice a replaced secret as they do today: `uploadSecretFile`'s check compares the bytes, and a quadlet that watches the
file has its keyed fingerprint.

**`down`** removes the file only if its inode and modification time are the ones recorded at installation. One that
someone else has put there since is left, and the report says so. This also covers a renamed question that keeps the
path: the old declaration's `down` does not delete the new one's secret. A file that was there before and only `kept` is
recorded as not salmon's, and is never removed.

### Stale secrets

A new `about` asks again, but the stored secret may still be right: a new redirect URI does not change the client's
secret. So:

- The file stays where it is, and dependants that are up are not disturbed.
- The field comes back empty, never prefilled, with a tick box: "keep the one stored at PATH". Ticked, no bytes travel,
  and the log says `kept`. The command line has `--keep client_secret`. It is never the default.
- The same tick box is offered when a valid file is there but no answer is, for a secret someone provisioned by hand.
- A file that was deleted, or whose mode was loosened, fails the check and reopens the question. Contents that changed
  by hand are not noticed: the file is the truth, and saying it changed would need a digest.

### Each way of asking

| Way | How a secret travels | Notes |
|---|---|---|
| `run up --ask`, `run answer NAME --secret k` | `/dev/tty`, echo off | Refused if echo cannot be turned off. Echo is restored on Ctrl-C and errors, and the rest of a multi-line paste is discarded before that. The terminal says "received", not how long it was |
| `run answer NAME --secret-from k=FILE` | Read from a file or an inherited descriptor (`/dev/fd/3`) | For scripts. `--value` on a secret field is refused, with advice to rotate it: it was in an argv. There is no environment variable, since children inherit it |
| `--ask=markdown-eye` | Its stdout, a pipe to salmon | See below |
| `serve`'s page | `POST /answer`, over the unix socket (or `ssh -L`) or TLS | See below |
| `run up --ask=web` | The same route, plain HTTP on loopback | Never leaves the machine, except inside `ssh -L`. Only root can watch loopback |
| `salmon-tui` | A masked field, the same route | Slice 2 |
| Rust clients | They do not | They show the question and say where to answer |
| A parent over ssh | Inside ssh, on the remote's stdin | See below |
| A follower's document | Encrypted to that host | See [below](#in-a-followers-document) |
| A follower with no key for that | **It cannot** | The question is listed with "answer on the host": `run answer` there, or its page |

**markdown-eye** prints all the answers as JSON on its stdout when the form is submitted. Salmon must read that pipe
itself, as `Gcp.SecretManager.secretFile` reads gcloud, and not through the tracked runner, whose `CommandStopped` report
carries stdout. It never passes a secret as the form's `default`, so if another field is refused the window comes back
with the secret empty. It checks for a display first, and refuses `--ask=markdown-eye` without one.

**The page** draws a secret as a password input, outside any card template, which could otherwise imitate or read it. It
is cleared after every send, refused or not, and is never put in `localStorage` or a URL. The browser may still offer to
save it. The handler caps the body and stores the answer itself, and only a `recheck` goes on the inbox, so no
command line, `enqueued` event or history entry has the bytes. Behind the SSO front, oauth2-proxy and whatever ends TLS
see the request in clear. That is inherent to answering there.

**Over ssh**, the parent asks masked and sends the secret in the `--answer-on-stdin` object. It must not use `Ssh.call`:
that is a node, with a tag of its stdin in `help`. The driver makes this call itself, reports only host, question and
exit code, and keeps the output captured. A remote `sudo` set to log its input (`log_input`) would record it, as it would
any directive.

### In a follower's document

A signature proves who wrote a document. It hides nothing: whoever can read the registry, its git history, a proxy's
cache or the follower's cache can read the document. **So a secret never goes into it in clear, and is encrypted
("sealed") to the one host it is for.**

```json
{ "question": "google-oauth-client", "host": "web-3", "about": "<sha256>",
  "by": "alice", "at": "2026-12-22T09:00:00Z",
  "values": { "client_id": "1234-abc.apps.googleusercontent.com" },
  "sealed": { "client_secret": { "to": "<key id>", "box": "<base64>" } } }
```

- **The host's key** is an X25519 pair made on the host by `run answer-key FILE`, which prints the public half. The file
  is `0600`, never replaced silently, never leaves the host, and is given to `run serve --answer-key FILE`. The status
  document shows its public half. The signing key cannot serve: it is the operator's, and signs only.
- **The box** is HPKE (RFC 9180), from the `hpke` package, which `tls` already brings into the build. It is bound to the
  label, host, question, `about`, field and `at`, so it cannot be moved to another entry. The value is padded first, so
  its length does not show. It does not say who sealed it, since the key is public: the document's signature does.
  Sealing is randomised: nobody can test a guess against it, and the document's published `sha256` is a digest of
  ciphertext.
- **`salmon-fleet answer --secret client_secret --host web-3 --host-key FILE`** asks masked, seals, and forgets the
  value. The key comes from the operator's own file, not from the status document. **The sink is not authenticated, so
  someone who can write to it could otherwise publish their own key and be sent the secret.** A key there that differs
  from the file is an error.
- **The same distrust applies to the fields.** A forged status could call a secret field plain text. The operator says
  `--secret` or `--value`, and a disagreement with the status is an error, not a silent downgrade.
- **On the follower**: signature and label first, then unseal, validate, store, recheck. A box for another key, or one
  that does not open, is reported by question and field only, and the node stays waiting. A secret field given in clear
  under `values` is refused, with advice to rotate it.
- **Several hosts, one secret**: one entry per host, each sealed separately.
- **Afterwards**: remove the entry once the status says it was answered. Git history keeps the ciphertext, and there is
  no forward secrecy: if the host's key leaks later, rotate every secret ever sealed to it.
- **A rebuilt host** has a new key, so old boxes do not open and the question comes back, to be sealed again.

People will still paste a secret into a field that is not one, so:

- The form marks every other field as public.
- A `TextField`'s validator also runs **before** anything is stored or published, and its error never quotes the value. A
  client id must end in `.apps.googleusercontent.com`.
- This is also why answers get their own route. `POST /command` publishes the line on `/events` as `enqueued` before
  anyone has looked at it.

## Wire and compatibility

| Where | Change |
|---|---|
| `/dag`, `/status`, `--json status`, sink | `question` on nodes that have one (public fields, `state`, `basis`, `by`, `at`; for a secret field its name, path and whether it is set); convergence value `waiting`; `waits_for` on nodes blocked only by questions |
| `/events` | `waiting` (updown stream), `answered` (serve stream, field names only) |
| `converge-stop` | `ok` stays true when only waiting is left, with `remaining` above 0, as a window hold does today |
| `POST /answer` | New. JSON body only. 200, 400 (invalid; neither the value nor the JSON decoder's message is quoted), 403 (read-only), 404, 409 (already answered, or `about` changed) |
| Pull document, status document | Optional `answers`, with `sealed`; `question` fields and the host's public answer key. Neither format version changes |
| `/openapi.json`, `ReportJsonSpec`, `ServeApiSpec` | All of the above, in the same change |

A graph without a question produces the same bytes as before everywhere, pinned by the existing goldens. Existing
clients keep working: the Haskell and Rust models hold convergence as text and ignore event kinds they do not know,
and show the new state at their next read. The page's header counts `blocked` as errored, and must leave out nodes
blocked only by a question.

## Example 1: Google's consent screen and client secret

**What Google allows** (read in its documentation):

- The one API that created such clients, the IAP OAuth Admin API, has been deprecated since 22 January 2025, with
  [shutdown listed for 19 March 2026](https://docs.cloud.google.com/iap/docs/deprecations). Google's [migration
  page](https://docs.cloud.google.com/iap/docs/deprecations/migrate-oauth-client) sends custom clients to the console.
  It only ever made clients [owned by IAP, under an internal
  brand](https://docs.cloud.google.com/sdk/gcloud/reference/iap/oauth-clients/create).
- `gcloud iam oauth-clients` is for [workforce identity
  federation](https://docs.cloud.google.com/iam/docs/workforce-manage-oauth-app), not Google accounts.
- We found no other public API for an ordinary web client. That is an absence of evidence, not a statement by Google.
- The full client secret can be seen and downloaded [once, at
  creation](https://support.google.com/cloud/answer/15549257?hl=en). Clients unused for six months are deleted. Changes
  take from five minutes to a few hours to apply.
- The console pages are [Branding](https://support.google.com/cloud/answer/15549049?hl=en),
  [Audience](https://support.google.com/cloud/answer/15549945?hl=en) and Clients. An external app in testing allows 100
  test users, whose consent lasts seven days.

**The declaration.** One question, `google-oauth-client`, on the operator's machine, in front of the nodes that deliver
to the host running `SreBox.SsoFront`. It is *about* the project and the redirect URI, the latter from
`SsoFront.redirectUrl` rather than typed twice. Its steps link to the three pages with the values to copy (app name,
support email, authorized domain, audience, redirect URI). Two fields: `client_id`, and `client_secret`, a secret placed
`0600` on the operator's machine, from where `uploadSecretFile` takes it to the host. `SsoFront` wants that file without
a trailing newline, which is how it is stored. No probe beyond the check of the file.

**End to end:**

1. `my-salmon config ... | my-salmon run up --ask`. The project and API nodes run; the question waits; the delivery and
   the front are blocked; anything unrelated finishes.
2. The terminal shows the steps. The person works through the console, pastes the client id, then pastes the secret at
   a prompt that shows nothing. Swapping the two is refused, and neither is echoed back in the error.
3. The secret goes to its file, the answer is stored, and the second pass delivers both and starts the front.
4. A second `run up` skips the question. A new public URL makes it stale, and it asks again with the old id prefilled and
   an offer to keep the stored secret.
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

Had the question also asked for a secret, say the router's admin password, step 4 would add `--secret` and `--host-key`,
and the document would carry it sealed to `web-3`.

If the host dies meanwhile, its row goes stale like any other. Nothing decides on its behalf.

## Slices

Sizes are guesses, in lines including tests.

1. **Ask from a terminal or markdown-eye** (implemented; what was run is in `resources/module-notes.md`). `Question` with its secret field, the store and the node;
   `Waiting` through both one-shot drivers, `Upkeep` and `serve`; exit 75; `run up --ask` in the terminal and
   `--ask=markdown-eye`, `run questions`, `run answer`; the read side of the wire with OpenAPI and goldens. The page
   shows a waiting node, without a form.
   *Done when* example 1 runs up to a stand-in for the front, and a test that answers with a known secret finds it, its
   digests and its encodings in no output, event, status, answer file or log, as `Test/JWTSigningSpec.hs` does for
   signing keys. That includes the refusals: a bad shape, broken JSON, a failed store.
   *Built differently from the text above*: a `SecretField` takes a `SecretPlace` (path, mode, an optional owner) and
   one `Shape`, the same type a `TextField` takes, so neither can quote a value; the project id and API nodes of example
   1 are the caller's own; `awaiting-answers` (serve stream) is new, said before `converge-stop`; an unanswered node
   under `serve` whose answer another process writes is found on the retry ladder, within a minute.
   *Left to slice 2*: the `answered` event, since nothing answers through `serve` yet, and the TUI, which shows the
   state and not the question.
2. **Answer in a browser** (about 1,150). `POST /answer`, the page's list and form, the TUI's form, `run up --ask=web`
   on the same form and handler, and `--http-user-header`.
   *Done when* a question with a secret is answered in a real browser through `serve` and through `run up`, and the same
   leak test passes on `/events` and `/history`.
3. **Remote and fleet** (about 1,200). Asking and answering through `callSelf`, questions in the sink, `salmon-fleet
   questions` and `answer`, `answers` in documents, sealed secrets with the host's key, the Rust clients' display.
   *Done when* example 2 runs with a signed directory registry, once with a secret; a box for another host, a replayed
   document and a substituted key are refused; and a parent answers a remote run's question over ssh.

Until slice 3, a follower's question, secret or not, is answered on that host with `run answer`, or on its page.

Not planned: approvals, multi-line secrets, reminders (e-mail, chat), localisation, multi-page forms.

## Decisions

Made by the owner on 2026-12-22.

| | Question | Decision |
|---|---|---|
| 1 | Who asks? | Whatever runs the graph. The node only declares |
| 2 | Does a plain `run up` ask? | Only with `--ask`, so no existing script starts to hang |
| 3 | Exit code when only a question is left | 75. A real failure still outranks it |
| 4 | Secret fields | A masked field from the start. This document had recommended a file and a probe instead |
| 5 | How an answer reaches a follower | In its signed document |
| 6 | The SSO e-mail as who answered | An opt-in flag, `--http-user-header`, in slice 2 |
| 7 | markdown-eye | In the first slice, as `--ask=markdown-eye` |

### Decided since

Decisions 4 and 5 together raised the first; the others follow from 4. The owner took the recommended answer to all four
on 2026-12-22, and the text above already assumed them.

| | Question | Decision |
|---|---|---|
| 8 | How does the operator learn a follower's encryption key? | Copied once from the host, over a channel already trusted (such as the step that installs `--follow-key`), and compared with the status. Taking it from the status document would let whoever can write to the sink receive the secret. For slice 3 |
| 9 | Does `down` delete a stored secret? | Yes, if the file is still the one salmon installed. A credential left behind by a teardown is worse than having to make another. Implemented |
| 10 | May a stored secret be kept when its question goes stale? | Yes, by an explicit tick each time. Always asking again would force a new Google secret for every change of URL. Implemented |
| 11 | Multi-line secrets, such as a private key? | Not as a field: a file and a check on it. Browsers and markdown-eye mask only single-line inputs |

## Evidence

**Read in this repository**: `Builtin/Guarded.hs`, `Op/{Guard,Window,Contained,Status,CardTemplate}.hs`,
`Actions/{UpDown,Concurrent,Upkeep,Serve}.hs`, `Actions/Serve/{Http,Events,StatusSink}.hs`, `Actions/Follow.hs` and
`Follow/Signature.hs`, `Actions/Fleet.hs`, `Builtin/CommandLine.hs`,
`Nodes/{Self,Ssh,Binary,Deferred,SecretDelivery}.hs`, `Nodes/Gcp/SecretManager.hs`, `SreBox/SsoFront.hs`, the page, both
client models, the specs for `serve` and pull mode. The large modules were read in the parts that matter here, not from
end to end.

**Read elsewhere** (public repositories): [markdown-eye](https://github.com/lucasdicioccio/markdown-eye) at `a2d96c7`
(README, form code including `password`, its `interrogate` skill); [tramaj](https://github.com/lucasdicioccio/tramaj) at
`aff1666` (README, the reference's actions section, `chat-hosts.md`, both folds); [oauth2-proxy's
options](https://oauth2-proxy.github.io/oauth2-proxy/configuration/overview/); Google's pages linked in example 1.

**Tried**: a shell stand-in that reads a piped directive, points stdin at `/dev/null`, then opens `/dev/tty`. It asks
and reads the answer under a pseudo-terminal, and fails to open the device under `setsid`.

Also aeson's `eitherDecode` (2.2.5.1 and 2.3.3.0) on malformed bodies holding a made-up secret: two of three error
messages repeated it, for instance `Unexpected "GOCSPX-hunter2", expecting JSON value`. `hpke` 0.4.0 was seen in an
existing build plan, as a dependency of `tls`.

**Inferred when this was written** (slice 1 has since run some of it, see `resources/module-notes.md`): every statement about how the new outcome will behave in the drivers; that `serve` blocks behind
a waiting `up`; that older followers and clients ignore the additions; `ssh -L` to the page; everything about secret
fields beyond the two points above, including masking in a terminal or browser and sealing with `hpke`. Google's console
and APIs were not touched, and markdown-eye was not started.
