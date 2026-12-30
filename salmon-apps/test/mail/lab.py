"""The other side of Test.MailSendingLabSpec: a mail provider and a big receiver, for a network with no way out.

lab.py provider DIR RECEIVER   submission on 587 (STARTTLS, then a login), signs with DKIM, passes on to RECEIVER:25
lab.py receiver DIR            port 25; judges SPF, DKIM and DMARC by the DNS server in /etc/resolv.conf
lab.py resolver DIR ZONE DNS   port 53; what names.json has ({"NAME TYPE": [DATA]}), and asks DNS for what is in ZONE

DIR has cert.pem, key.pem, login ("user:password") and signing.json ({"domain", "selector", "key"}), read again for
each connection or message. What happened goes to DIR/log.jsonl, one JSON object a line, never with a password.
"""

import json
import smtplib
import socket
import ssl
import sys
import threading
import time

import authheaders
import dkim
from aiosmtpd.controller import Controller
from aiosmtpd.smtp import SMTP, AuthResult

ROLE, DIR = sys.argv[1], sys.argv[2]


def log(what, **more):
    with open(f"{DIR}/log.jsonl", "a") as out:
        out.write(json.dumps({"what": what, **more}) + "\n")


def text(b):
    return b.decode("utf-8", "replace")


def sender(envelope):
    """Empty for a non-delivery notice, which aiosmtpd gives as <>."""
    return "" if envelope.mail_from in (None, "<>") else envelope.mail_from


class Provider:
    async def handle_RCPT(self, server, session, envelope, address, options):
        if address.startswith("nobody@"):
            return "550 5.1.1 no such mailbox"
        envelope.rcpt_tos.append(address)
        return "250 2.1.5 ok"

    async def handle_DATA(self, server, session, envelope):
        with open(f"{DIR}/signing.json") as f:
            by = json.load(f)
        message = envelope.content
        if by.get("sign", True):
            message = (
                dkim.sign(message, by["selector"].encode(), by["domain"].encode(), by["key"].encode(), include_headers=[b"from", b"to", b"subject", b"reply-to"])
                + message
            )
        log("accepted", tls=session.ssl is not None, login=session.authenticated, sender=sender(envelope), to=envelope.rcpt_tos, message=text(envelope.content))
        with smtplib.SMTP(sys.argv[3], 25, local_hostname="out.provider.test", timeout=20) as onward:
            onward.sendmail(sender(envelope), envelope.rcpt_tos, message)
        return "250 2.0.0 accepted"


class Receiver:
    async def handle_RCPT(self, server, session, envelope, address, options):
        if address.startswith("nobody@"):
            return "550 5.1.1 no such mailbox"
        envelope.rcpt_tos.append(address)
        return "250 2.1.5 ok"

    async def handle_DATA(self, server, session, envelope):
        verdict = authheaders.authenticate_message(
            envelope.content, "receiver.test", ip=session.peer[0], mail_from=envelope.mail_from, helo=session.host_name, spf=True, dkim=True, dmarc=True
        )
        log("received", sender=sender(envelope), to=envelope.rcpt_tos, verdict=verdict, message=text(envelope.content))
        return "250 2.0.0 received"


class Recorded(SMTP):
    """What the client said, by its first word."""

    async def _said(self, word, arg, then):
        log("said", word=word, tls=self.session.ssl is not None)
        return await then(arg)

    async def smtp_EHLO(self, arg):
        return await self._said("EHLO", arg, super().smtp_EHLO)

    async def smtp_STARTTLS(self, arg):
        return await self._said("STARTTLS", arg, super().smtp_STARTTLS)

    async def smtp_AUTH(self, arg):
        return await self._said("AUTH", arg, super().smtp_AUTH)

    async def smtp_MAIL(self, arg):
        return await self._said("MAIL", arg, super().smtp_MAIL)


def login(server, session, envelope, mechanism, given):
    with open(f"{DIR}/login", "rb") as f:
        user, password = f.read().strip().split(b":", 1)
    ok = given.login == user and given.password == password
    log("login", mechanism=mechanism, ok=ok)
    return AuthResult(success=ok)


class Submission(Controller):
    def factory(self):
        context = ssl.create_default_context(ssl.Purpose.CLIENT_AUTH)
        context.load_cert_chain(f"{DIR}/cert.pem", f"{DIR}/key.pem")
        return Recorded(self.handler, hostname="smtp.provider.test", tls_context=context, require_starttls=True, authenticator=login, auth_required=True)


class Inbound(Controller):
    def factory(self):
        return SMTP(self.handler, hostname="receiver.test")


def resolve(raw, zone, upstream):
    import dns.flags, dns.message, dns.query, dns.rcode, dns.rdatatype, dns.rrset

    question = dns.message.from_wire(raw)
    asked = question.question[0]
    name, kind = asked.name.to_text().lower().rstrip("."), dns.rdatatype.to_text(asked.rdtype)
    with open(f"{DIR}/names.json") as f:
        names = json.load(f)
    known = any(k.split()[0] == name for k in names)
    if not known and (name == zone or name.endswith("." + zone)):
        # a server that starts again is asked again, as a resolver does
        for _ in range(20):
            try:
                answer = dns.query.udp(dns.message.make_query(asked.name, asked.rdtype), upstream, timeout=0.5)
                answer.id = question.id
                return answer.to_wire()
            except Exception:
                time.sleep(0.1)
    answer = dns.message.make_response(question, recursion_available=True)
    if not known:
        answer.set_rcode(dns.rcode.NXDOMAIN)
    elif f"{name} {kind}" in names:
        answer.answer.append(dns.rrset.from_text(asked.name, 1, "IN", kind, *names[f"{name} {kind}"]))
    return answer.to_wire()


def resolver(zone, upstream):
    here = socket.socket(socket.AF_INET, socket.SOCK_DGRAM)
    here.bind(("0.0.0.0", 53))

    def one(raw, peer):
        here.sendto(resolve(raw, zone, upstream), peer)

    while True:
        threading.Thread(target=one, args=here.recvfrom(4096), daemon=True).start()


if ROLE == "resolver":
    log("ready")
    resolver(sys.argv[3], sys.argv[4])
elif ROLE == "provider":
    Submission(Provider(), hostname="0.0.0.0", port=587).start()
else:
    Inbound(Receiver(), hostname="0.0.0.0", port=25).start()
log("ready")
threading.Event().wait()
