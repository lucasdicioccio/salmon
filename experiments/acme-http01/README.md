# A certificate by HTTP-01, with the published packages

One small program that serves a page over HTTPS and gets, then renews, its own
Let's Encrypt certificate by the HTTP-01 challenge. It uses only packages from
Hackage: `acme-not-a-joke` 0.3.0.0, `acme-not-a-joke-wai` 0.1.0.1 and
`acme-not-a-joke-warp` 0.1.0.0, pinned in `cabal.project`.

It is outside the repository's builds and has its own `cabal.project`:

```sh
cd experiments/acme-http01
cabal build
$(cabal list-bin acme-http01) staging www.example.org ./state 8081 8445
```

Both ports are on loopback, for a server whose ports 80 and 443 belong to nginx. In nginx's `http` block, for that one name:

```nginx
server {
    listen 80;
    server_name www.example.org;

    location ^~ /.well-known/acme-challenge/ {
        proxy_pass http://127.0.0.1:8081;
    }
    location / {
        return 301 https://$host$request_uri;
    }
}
```

and on 443 the connections for that name are passed on undecrypted (a `stream`
server with `ssl_preread`) to `127.0.0.1:8445`. The proof itself needs port 80 only.

`staging` gives certificates no browser trusts, with generous limits. Use it
until everything works, then `production` with **another state directory**.

## What was seen (2026-12-26)

On a public server behind such an nginx, with other sites on the same ports:

| | authority | program | asked to served |
|---|---|---|---|
| first order | staging | this one | 13 s |
| renewal, without a new proof | staging | this one | 5 s |
| renewal, with a new proof | staging | this one | 13 s |
| first order | staging | kitchen-sink, main branch at `c5d3537`, `--acmeChallenge http-01` | 13 s |
| renewal, with a new proof | staging | same | 18 s |
| first order, the only one | production | this one | 17 s, trusted by curl |

Let's Encrypt fetched the proof seven times in each first order.

**The renewals** were forced: the stored certificate was replaced by a
self-signed one of the same key that fell due two minutes after the start. The
same process then ordered a new one and served it. With the same account the
authority remembered the earlier proof and did not ask again, so a renewal
that goes well soon after an order does not show that the path still works. A new
account (`account.jwk` moved away) made it ask.

**Two failures**, on staging, each with a new account. The published certificate
manager says the same for both:

```text
no certificate, next attempt at ...: the ACME server could not validate the challenge
```

The authority does say why, and the library can fetch it (`fetchAuthorization`).
With `explain` as last argument, this program does (names and addresses replaced here):

- nginx answers the path with another page:
  `urn:ietf:params:acme:error:unauthorized: The key authorization file from the server did not match this challenge. Expected "..." (got "<html>another site</html>")`
- nginx closes the connection without an answer (`return 444`):
  `urn:ietf:params:acme:error:connection: 192.0.2.10: Fetching http://www.example.org/.well-known/acme-challenge/...: Error getting validation data`

The program goes on after a failure and tries again: two minutes later at first, then with growing delays.

**Not run**: a port 80 that is really closed or filtered, the program on port 80
itself, IPv6, several names, a renewal at the production authority, a
renewal that falls due by itself.
