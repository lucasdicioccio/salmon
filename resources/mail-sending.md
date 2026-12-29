# Programs that send mail

`salmon-mail-sending` lets the programs of one machine send mail (a failed
backup, a password reset) through a mail provider, as a domain of yours, with
the DNS records that receivers check.

```
a program -> Postfix on 127.0.0.1:25, its queue -> the provider -> the world
```

It only sends. It accepts mail for nobody, has no open port and needs no MX.
Receiving mail is another matter, and another machine or at least another
Postfix: see [The machine's Postfix](#the-machines-postfix).

**It has never delivered a message to a real mailbox.** It was tried in a closed
test network, with the real Postfix and a real microdns, and **stand-ins** for
the provider, the receiver and Google's DNS. No real provider, domain, receiving
server or public DNS has seen it. So watch
[the first real message](#the-first-real-message).

## What you need

- An account at a mail provider that takes mail over SMTP with a login, and
  what it gives you for your domain: an SPF `include`, and its DKIM records.
- A name to send from, best one of its own below your domain
  (`app.example.org`), so that its records and its reputation are apart from
  those of your own mail.
- An address read elsewhere, for replies and for what could not be delivered.
- A Debian or Ubuntu machine with Postfix 3.7 or later in its distribution,
  and no other mail server on it.

## The declaration

`mail.json`, with no secret in it:

```json
{
  "domain": "app.example.org",
  "provider": { "host": "smtp.provider.example", "port": 587 },
  "login_file": "/etc/salmon/mail-login",
  "replies": "ops@example.org",
  "per_hour": 100,
  "dns": {
    "spf": ["include:spf.provider.example"],
    "dkim": [
      { "selector": "s1", "txt": "v=DKIM1; k=rsa; p=MIIB..." },
      { "selector": "s2", "cname": "s2.dkim.provider.example" }
    ],
    "dmarc": { "policy": "none", "reports": "dmarc@example.org" }
  }
}
```

| Key | |
|---|---|
| `provider.port` | 587 when not said. 465 is spoken with TLS from the first byte. 25 is refused |
| `provider.ca_file` | authorities to trust instead of the machine's, for a provider of your own |
| `login_file` | a file on the machine: `USER:PASSWORD` on one line, readable by root alone |
| `per_hour` | how many messages, and recipients, all programs of the machine may send together in an hour; 100 when not said |
| `sendmail_users` | accounts that may use the `sendmail` command; `["root"]` when not said. The hourly limit does not see it |
| `dns.spf` | who may send for the domain: `include:NAME`, `ip4:ADDRESS`, `ip6:ADDRESS`, `a`, `mx`, `a:NAME`, `mx:NAME`. The text ends in `~all` |
| `dns.dkim` | one entry per selector, `txt` or `cname`, as the provider gives it |
| `dns.dmarc` | `policy` is `none` when not said: receivers only report |
| `dns.server` | whom to ask whether the records are there; the machine's resolver when not said. One of the domain's own name servers sees a new record first |
| `dns.other_texts` | texts that others have at the same name, which stay (Google's DNS only) |
| `dns.replaces` | texts of an earlier declaration that may now go (Google's DNS only) |
| `dns.google` | `project`, `zone` (its name there) and `domain` of a zone in Google's DNS |

## 1. The DNS records

They come first: until DNS answers with them, the machine is not set up.

**Anywhere**: print them and paste them where your DNS is.

```sh
salmon-mail-sending records --file mail.json
```

What no program can settle is printed first, on lines with `;`: how many of
SPF's ten lookups the text itself takes (what the provider's `include` looks up
counts too, and is not counted), a DKIM key under 2048 bits, and DMARC reports
that go to another domain, which has to agree with a record of its own.

**In Google's DNS**, on a machine where `gcloud` is logged in:

```sh
salmon-mail-sending config google-dns --file mail.json | salmon-mail-sending run up
```

A text at one of these names that nobody declared is never dropped: `run up`
stops and shows it with yours. If it belongs to somebody else, put it under
`other_texts`. If it is a second SPF text, move its senders to `spf` and the
text to `replaces`: two SPF texts are an error to receivers. Your own text of
before is such a text too: when you change `spf` or `dmarc`, put the old text
under `replaces` for that run. `run down` takes out only the declared texts.
Changing a DKIM key under the same selector works the same way, but use a new
selector.

**In our own microdns** (`salmon-microdns-zone`), if it serves the zone:

```sh
salmon-mail-sending records --json --file mail.json > records.json
salmon-microdns-zone config zone --domain example.org ... --records records.json | sudo salmon-microdns-zone run up
```

That file has to hold all the records of the zone: the zone is exactly what is
declared.

## 2. The machine

```sh
salmon-mail-sending config server --file mail.json > server.json   # anywhere
sudo salmon-mail-sending run up < server.json                      # on the machine
```

It installs Postfix without starting it, asks DNS for every record for up to a
minute, and stops with the names of those that are missing or differ. Then it
writes the login and the settings and starts Postfix. Run again, it changes
nothing. After a new password in `login_file`, run it again: Postfix is
restarted with it.

Programs send to `127.0.0.1`, port 25, without a login or TLS. The `From`
address must be at the domain, or the message is refused on the spot.

### The first real message

It needs three things that salmon cannot make: an account at a provider, a
domain whose DNS you can change, and a mailbox of your own at a big mail
company. Send one message there and look at its headers:
`Authentication-Results` should say `spf=pass`, `dkim=pass` and `dmarc=pass`.
Look under spam too. If nothing arrives, `mailq` says why it waits. Let programs
use it only after that.

If salmon writes the records in Google's DNS, look at the zone before and after:
that part, too, has only met a stand-in.

## Later

- **The provider is away**: messages wait in the queue and are tried again for
  five days. `mailq` shows them and why they wait, `postqueue -f` tries now.
- **A wrong certificate**: nothing is said to such a server, not even the
  login. The messages wait, and `mailq` says `Server certificate not verified`.
- **Not delivered**: if the provider refuses a message at once, a notice goes
  to `replies`. What a receiver refuses later is the provider's to tell; most
  send it to an address or a web hook set in your account there.
- **Over the limit**: a program gets a temporary refusal (450) until the hour
  is over. It is one limit for the whole machine.
- **A new DKIM key**: ask the provider for a second selector; declare both, and
  apply the DNS part; let the provider sign with the new one; a few days
  later, when no message signed with the old one is on its way, declare only the
  new one. In Google's DNS, delete the old selector's record by hand: a record
  that is no longer declared is not looked for.
- **Tightening DMARC**: read the reports for a few weeks, then `quarantine`,
  then `reject`. There is no `pct`: RFC 9989 took it out.
- **Records that vanish later**: the next `run up` fails and names them.
  Postfix keeps running with its settings meanwhile.

`run down` with the same directive stops Postfix and removes the login and the
settings. The package stays, and so does the queue: the next `run up` sends
what waits there. To drop the queue, `postsuper -d ALL` before `run down`. A
Postfix that is not this domain's is left alone.

## What is always changed in a message

- `Reply-To` is `replies`, whatever the program wrote.
- The address in SMTP (where SPF looks, and where failures go) is
  `bounces@DOMAIN`. It needs no mailbox: Postfix here sends such mail to
  `replies`, and the provider usually puts its own address there.
- Mail to `root@`, `postmaster@` or `bounces@` the domain goes to `replies`.

## The machine's Postfix

A Postfix has one set of settings. This one writes its name on the first line
of `/etc/postfix/main.cf`, and refuses a machine where that file is somebody
else's, another declaration of salmon's included, or where another program
provides `sendmail` (installing Postfix would remove it). So this and a
recipe that receives mail never mix: on one machine, the second is
refused, until one of them brings a Postfix of its own.

## Not here

Receiving, a DKIM key of our own (signing without a provider), delivery
without a provider, containers with a network of their own (their `127.0.0.1`
is not the machine's), more than one domain on a machine.
