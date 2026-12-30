# A mail server of our own, for sending

`salmon-mail-server` turns a machine into a mail server that your programs
send through. Each program has an account: a name, a password made on the
machine, the addresses it may write from, and a limit an hour. The server
signs the messages and gives them to the receivers itself, or to a mail
company.

```
a program, here or elsewhere -> 587 or 465, TLS and a login -> the queue -> the receivers
```

It only sends. It has no mailbox and accepts mail for nobody. Without a login
it accepts nothing at all, from anywhere, the machine itself included.

If all your programs are on one machine and a mail company has your DKIM key,
[`salmon-mail-sending`](mail-sending.md) is smaller. A machine has one or the
other: its Postfix has one owner.

**It has never delivered a message to a real mailbox.** It was tried in a closed
test network, with the real Postfix, Dovecot, rspamd and microdns, and
**stand-ins** for the receiver and the mail company. No real receiver, domain,
public DNS, reverse name, open port 25 or mail company has seen it. So watch
[the first real message](#the-first-real-message).

## What you need

- A machine with **Debian 13**, or another distribution that has Dovecot 2.4
  and `policyd-rate-limit`. No other mail server on it.
- A name for the server (`mail.example.org`), with a certificate and its key
  in files. Whatever renews your certificates goes on doing it.
- A name to send from, best one of its own (`app.example.org`), so that its
  reputation is apart from that of your own mail.
- An address read elsewhere, for notices of what could not be delivered.
- Ports 587 and 465 open to your programs.

To deliver without a mail company, also:

- **a reverse name**: the machine's public address leads back to the server's
  name. Whoever gives you the address sets it, usually in their console;
- **port 25 open outwards**. Most hosts close it until you ask;
- patience: a new address has no reputation, and big receivers may put its
  first messages under spam whatever the records say.

## The declaration

`server.json`, with no secret in it:

```json
{
  "domain": "app.example.org",
  "host": "mail.example.org",
  "certificate": {
    "chain": "/etc/letsencrypt/live/mail.example.org/fullchain.pem",
    "key": "/etc/letsencrypt/live/mail.example.org/privkey.pem"
  },
  "notices": "ops@example.org",
  "accounts": [
    {
      "name": "shop",
      "senders": ["shop@app.example.org", "no-reply@app.example.org"],
      "per_hour": 200,
      "password_file": "/etc/shop/mail-password",
      "password_owner": "shop"
    }
  ],
  "delivery": {
    "directly": { "addresses": ["192.0.2.25"], "port_25_probe": "mx.example.net" }
  },
  "selectors": ["s1"],
  "dns": { "dmarc": { "reports": "dmarc@example.org" } }
}
```

| Key | |
|---|---|
| `host` | the server's name: programs connect to it, the certificate has it, and it is the reverse name |
| `accounts[].senders` | the only addresses the account may write from, in the `From` line and in SMTP |
| `accounts[].per_hour` | messages in any hour, each counted once per recipient; 100 when not said |
| `accounts[].password_file` | on this machine. Made with a new password if it is not there |
| `accounts[].password_owner` | the only user who can read it (it must exist); `root` when not said |
| `accounts[].passwords` | numbers of the passwords, `[1]` when not said; see [A new password](#a-new-password) |
| `delivery.directly` | `addresses`: the public addresses the machine sends from. `port_25_probe`: a mail server elsewhere, to see whether port 25 is open; its greeting is read and nothing is sent |
| `delivery.through` | `provider` (`host`, `port`, `ca_file`) and `login_file`, a file with `USER:PASSWORD`: a mail company delivers |
| `selectors` | names of our DKIM keys, `["s1"]` when not said. The first signs, all are in DNS |
| `dns` | as for [salmon-mail-sending](mail-sending.md#the-declaration). `spf` may be left out when the server delivers itself: its addresses are added |

With a mail company:

```json
"delivery": {
  "through": {
    "provider": { "host": "smtp.provider.example", "port": 587 },
    "login_file": "/etc/salmon/mail-login"
  }
},
"dns": { "spf": ["include:spf.provider.example"], "dmarc": { "reports": "dmarc@example.org" } }
```

## 1. The keys and the DNS records

The server's keys come first, because DNS needs their public half. On the server:

```sh
salmon-mail-server config keys --file server.json | sudo salmon-mail-server run up
salmon-mail-server records --file server.json
```

Paste what the second prints where your DNS is. Or let salmon write it, as in
the [other guide](mail-sending.md#1-the-dns-records):

```sh
salmon-mail-server config google-dns --file server.json > dns.json   # on the server
salmon-mail-server run up < dns.json                                 # where gcloud is
salmon-mail-server records --json --file server.json                 # for salmon-microdns-zone --records
```

The server's own name needs an address record (A, or AAAA) too, and that is
yours to add.

## 2. The server

```sh
salmon-mail-server config server --file server.json | sudo salmon-mail-server run up
```

Before Postfix gets any settings, this asks for up to a minute (DNS, then the rest) and stops with
the name of everything that is missing: a DNS record, the reverse name, the
address of the server's name, port 25, a certificate that is not for the name,
has run out or has another key. Run again, it changes and restarts nothing.

## 3. A program

| | |
|---|---|
| Server | `mail.example.org`: the name on the certificate, not an address or `localhost` |
| Port | 587 with STARTTLS, or 465 with TLS from the start |
| Login | the account's name and the password in its file, by `PLAIN` or `LOGIN` |
| From | one of the account's `senders` |

A program on another machine or in a container needs the password brought to
it; "Salmon.Builtin.Nodes.SecretDelivery" is one way.

What a program may be told:

| | |
|---|---|
| `530` | no TLS yet |
| `535` | the account or the password is wrong |
| `554` with "Access denied" | it did not log in |
| `554` with "is not one of this account" | the `From` or the sender is not one of its addresses |
| `450` | over its limit: try later |
| other `4..` | a part of the server is starting: try again |

## The first real message

It needs a domain whose DNS you can change, a mailbox of your own at a big mail
company, and a way out: a machine that may use port 25, whose address has the
server's name as its reverse name, or else an account at a mail company. Most
hosts give port 25 and a reverse name only on request.

Send one message to your mailbox and look at its headers:
`Authentication-Results` should say `spf=pass`, `dkim=pass` and `dmarc=pass`.
Look under spam too. If nothing arrives, `mailq` says why it waits. Let programs
use the server only after that.

## Later

### Accounts

Add or remove one in the file and run `run up`. The others notice nothing. A removed
account cannot log in from then on; a connection it has open lasts until it
closes, some minutes at most. Its password file stays, for you to delete.
Accounts do not wait for DNS: one can be taken away while DNS does not answer.

### A new password

The first number in `passwords` is the one in the file, the second is still
good:

1. `"passwords": [2, 1]`, `run up`: a new password is in the file, and both work.
2. Restart the program, if it reads the file only when it starts.
3. `"passwords": [2]`, `run up`: the old one is refused.

If a password has leaked, go to `[2]` at once: the program is refused until it
reads its file again. To bring a password of your own, put it in the file
before `run up`: one line, 16 to 200 characters without spaces.

### A new DKIM key

1. `"selectors": ["s1", "s2"]`; `config keys`, then the DNS part, then
   `config server`. `s1` still signs.
2. `"selectors": ["s2", "s1"]`, `config server`: `s2` signs.
3. A few days later, when no message signed with `s1` is on its way,
   `"selectors": ["s2"]`, and take the old record out of DNS.

A selector signs only once DNS answers with its key; until then `run up` stops
and the one before goes on. Never use the name of an old one again.

### The certificate

Nothing to do: Postfix reads the files again within seconds of their change.
If the chain and the key are replaced one after the other, a program that
connects between the two is put off, and tries again.

### When something is away

- **A receiver**: messages wait, and are tried for five days. `mailq` shows
  them and why; `postqueue -f` tries now.
- **Not delivered**: a notice goes to `notices`, not to the program.
- **A part of the server** (`salmon-mail-login`, `-sign`, `-limits`): nothing
  is accepted without it. `journalctl -u 'salmon-mail-*' -u postfix`.

### Taking it down

`run down` stops the server and removes its settings and the table of
passwords. The packages, the queue, the DKIM keys
(`/var/lib/salmon-mail/dkim`) and the programs' password files stay, so
the next `run up` goes on where it was.

## What is always changed in a message

- The address in SMTP (where SPF looks, and where failures go) is
  `bounces@DOMAIN`. It needs no mailbox: here such mail goes to `notices`.
- `Date` and `Message-ID` are added when they are missing.
- The first `Received` line has the address the program connected from, which
  every receiver can read.

## Good to know

- The domain has no MX and perhaps no address. Some receivers refuse such a
  sender: give `app.example.org` an address record if one does.
- `sendmail` on the machine is for root alone, for the notices of the system. It
  has no limit, and its messages are signed as well.
- The packages' own `dovecot`, `rspamd` and `policyd-rate-limit` services are
  masked, unless they were installed before.
- The three parts take about 90 MB of memory.
- One domain on a machine. One server: two of them do not share a limit.
- Nothing slows a guesser of passwords much. The passwords made here cannot be
  guessed; one of your own should not be a word.

## Not here

Receiving, mailboxes, reading mail, more than one domain, and the judgement of
content: an account that was taken over can send bad mail up to its limit.
