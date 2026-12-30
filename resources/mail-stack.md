# A program, its database and its mail, in one go

`salmon-mail-server config stack` sets up one machine from one file: a
[mail server](mail-server.md), a Postgres database, and a program that uses
both. The program gets its account on the mail server and its passwords from
salmon. Nobody types or copies one.

The example is `projectz-server`, which sends its mail itself. Any program that
takes its settings from environment variables will do.

**It has never delivered a message to a real mailbox.** It was tried in a closed
test network, with a **stand-in** for projectz-server: a small program that
reads the same variables. projectz itself, a real domain, public DNS and a real
receiver have not been tried. What the first real message needs is in the
[mail server's guide](mail-server.md#the-first-real-message); the program then
sends it to a mailbox of yours.

## What you need

- What the [mail server needs](mail-server.md#what-you-need): Debian 13, a
  name, a certificate for it, and a way to deliver.
- The program as a file on the machine. projectz-server is built from the
  `Containerfile` of its repository; copy the program out of the image, with
  what it needs to run. A container is not run here.

## The file

`stack.json`, with no secret in it:

```json
{
  "name": "projectz",
  "command": ["/opt/projectz/projectz-server"],
  "senders": ["no-reply@app.example.org"],
  "mail_server": {
    "domain": "app.example.org",
    "host": "mail.example.org",
    "certificate": {
      "chain": "/etc/letsencrypt/live/mail.example.org/fullchain.pem",
      "key": "/etc/letsencrypt/live/mail.example.org/privkey.pem"
    },
    "notices": "ops@example.org",
    "delivery": {
      "directly": { "addresses": ["192.0.2.25"], "port_25_probe": "mx.example.net" }
    },
    "dns": {
      "dmarc": { "reports": "dmarc@example.org" },
      "google": { "project": "my-project", "zone": "example-org", "domain": "example.org" }
    }
  }
}
```

| Key | |
|---|---|
| `name` | of the service (`salmon-app-NAME`), the account on the mail server, and the database and its login (a dash becomes `_`) |
| `command` | the program, by its whole path, and its arguments |
| `senders` | the addresses it may write from; the first is its `MAIL_FROM` |
| `mail_server` | as in [its guide](mail-server.md#the-declaration). `accounts` there are for other programs: this one's is added |
| `env` | other settings, for anybody to read |
| `env_file` | a file on the machine with the program's other secrets, `NAME=VALUE` lines |
| `port` | 587 when not said, or 465 |
| `per_hour`, `passwords` | as for [an account](mail-server.md#the-declaration) |
| `variables` | see [Another program](#another-program) |

## Setting it up

```sh
salmon-mail-server config stack --file stack.json | sudo salmon-mail-server run up
```

In this order: the DKIM keys, the DNS records, the mail server with the
account, the database, the program. What cannot be done stops what comes
after it, and is named. Run it again after putting it right.

**The DNS records** are written in the same run when `dns.google` is there and
`gcloud`, on this machine, may change the zone. Otherwise leave `dns.google`
out, and write them first:

```sh
salmon-mail-server config keys --file stack.json | sudo salmon-mail-server run up
salmon-mail-server records --file stack.json    # paste these where your DNS is
```

The address record of `mail.example.org` and the reverse name are yours to add.

## What the program gets

| Variable | |
|---|---|
| `SMTP_HOST` | the mail server's name, the one on the certificate |
| `SMTP_PORT`, `SMTP_TLS` | `587` and `starttls`, or `465` and `tls` |
| `SMTP_USER`, `SMTP_PASSWORD` | its account |
| `MAIL_FROM` | the first of `senders` |
| `DATABASE_URL` | its database, on this machine |

They are in `/etc/salmon-stack/NAME/environment`, which root alone can read.
systemd hands them to the service. The service runs as a user of its own that
exists only while it runs, and can write to `/var/lib/salmon-app-NAME` alone.

### Another program

Name its own variables; they replace the ones above:

```json
"variables": {
  "MAIL_URL": "smtps://{user}:{password_in_url}@{host}:{port}",
  "PG_DSN": "{database_url}"
}
```

There are `{host}`, `{port}`, `{tls}`, `{user}`, `{password}`,
`{password_in_url}`, `{from}` and `{database_url}`.

## Later

### A new password

Change the numbers and run `run up`; the program is restarted by it.

1. `"passwords": [2, 1]`: a new one is made and given to the program. The old one is still good.
2. `"passwords": [2]`: the old one is refused.

If the password has leaked, go to `[2]` at once: mail is refused for the few
seconds until the program has started again.

For the database, put another one in
`/etc/salmon-stack/NAME/database-password` (16 characters or more, no line
break) and run `run up`.

### Taking it down

`run down` stops and removes the program's service, the file with its
variables, the mail server's settings and, with `dns.google`, the records.

It keeps Postgres running, with the database and its login, the files with the passwords, the DKIM
keys, the program and its directory, and the packages. The next `run up` goes on
where it was. To be rid of the data too, drop the database and the login, and
delete `/etc/salmon-stack/NAME`.

## Good to know

- A database or a login of that name that was there before is refused, not
  taken over.
- `run up` is over when the program has stayed up for three seconds. If it does
  not, `journalctl -u salmon-app-NAME` has the reason.
- One stack on a machine: the mail server is part of it. A server that
  `salmon-mail-server config server` made there for the same domain becomes part of the
  stack, and `run down` takes it away as well.
- The certificate, the reverse name and port 25 are looked at before Postfix
  starts, as [without a program](mail-server.md#2-the-server).
