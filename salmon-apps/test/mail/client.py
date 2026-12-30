"""A program that sends mail, for Test.MailServerLabSpec.

client.py             tries what is on stdin, a JSON list of messages (below); prints one JSON list: "sent", or what came instead
client.py loop DIR    sends DIR/message.json again and again until DIR/stop is there; DIR/tries has a line for each, DIR/done is the end

A message (or, with only_login, just the login): host, port, tls ("yes", "no", "after": the commands are first tried without), user and password (or password_file, read
for each), mechanism, source, envelope, headers, to. The server's certificate and name are always checked.
"""

import json
import os
import smtplib
import ssl
import sys
import time

CONTEXT = ssl.create_default_context(cafile="/etc/lab-ca.pem")


def connect(m):
    port, more = m.get("port", 587), {"timeout": m.get("timeout", 30), "source_address": (m["source"], 0) if "source" in m else None}
    # the name is what is checked, whatever address is dialled
    host = m.get("host", "mail.lab.test")
    if port == 465:

        class Direct(smtplib.SMTP_SSL):
            def _get_socket(self, there, p, timeout):
                raw = smtplib.socket.create_connection((m.get("address", there), p), timeout, self.source_address)
                return self.context.wrap_socket(raw, server_hostname=there)

        s = Direct(host, port, context=CONTEXT, **more)
    else:
        s = smtplib.SMTP(m.get("address", host), port, **more)
        s._host = host
        s.ehlo()
        if m.get("tls") == "after":
            s.mail(m["envelope"])
            s.rcpt(m["to"])
        if m.get("tls") != "no":
            s.starttls(context=CONTEXT)
    s.ehlo()
    return s


def attempt(m):
    try:
        s = connect(m)
        try:
            if "offers" in m:
                return s.esmtp_features.get("auth", "").strip()
            if m.get("user"):
                s.user, s.password = m["user"], m["password"] if "password" in m else open(m["password_file"]).read().strip()
                mechanism = m.get("mechanism", "PLAIN")
                s.auth(mechanism, getattr(s, "auth_" + mechanism.lower()))
            if m.get("only_login"):
                return "sent"
            if "raw_auth" in m:
                return str(s.docmd("AUTH", m["raw_auth"]))
            to = m["to"] if isinstance(m["to"], list) else [m["to"]]
            code, said = s.mail(m["envelope"])
            if code != 250:
                return f"MAIL {code} {said}"
            for t in to:
                code, said = s.docmd("RCPT", "TO:" + (t if t.startswith("<") else f"<{t}>"))
                if code != 250:
                    return f"RCPT {code} {said}"
            code, said = s.data((m["headers"] + "\r\n\r\nhello\r\n").encode("latin-1"))
            return "sent" if code == 250 else f"DATA {code} {said}"
        finally:
            s.close()
    except smtplib.SMTPAuthenticationError as e:
        return f"AUTH {e.smtp_code}"
    except smtplib.SMTPDataError as e:
        return f"DATA {e.smtp_code} {e.smtp_error}"
    except Exception as e:
        return repr(e)


if sys.argv[1:2] == ["loop"]:
    where = sys.argv[2]
    m = json.load(open(f"{where}/message.json"))
    n = 0
    with open(f"{where}/tries", "w") as out:
        while not os.path.exists(f"{where}/stop"):
            began = time.time()
            n += 1
            r = attempt({**m, "headers": m["headers"] + f"\r\nSubject: {m['name']}-{n}-"})
            print(f"{time.time() - began:.2f}", r, file=out, flush=True)
            time.sleep(m.get("pause", 0))
    open(f"{where}/done", "w")
else:
    print(json.dumps([attempt(m) for m in json.load(sys.stdin)]))
