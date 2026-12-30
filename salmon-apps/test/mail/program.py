"""A stand-in for projectz's server, for Test.MailStackLabSpec: a program that sends mail and keeps its data in Postgres.

What it has in common with the real one: it reads SMTP_HOST, SMTP_PORT, SMTP_USER, SMTP_PASSWORD, SMTP_TLS, MAIL_FROM and
DATABASE_URL once, when it starts, and a half configuration ends it with the reason. It logs in by AUTH LOGIN only, over
TLS, and checks the certificate and its name. It writes one message each time it starts, and then what is in its table.
"""

import os
import smtplib
import ssl
import sys
import time

import psycopg2

NAMES = ["SMTP_HOST", "SMTP_PORT", "SMTP_USER", "SMTP_PASSWORD", "SMTP_TLS", "MAIL_FROM", "DATABASE_URL"]
missing = [n for n in NAMES if not os.environ.get(n)]
if missing:
    sys.exit("half a configuration, without " + " ".join(missing))
HOST, PORT, USER, PASSWORD, TLS, FROM, DATABASE = (os.environ[n] for n in NAMES)
if TLS not in ("starttls", "tls"):
    sys.exit("SMTP_TLS is neither starttls nor tls")


def send(subject):
    context = ssl.create_default_context()
    if TLS == "tls":
        s = smtplib.SMTP_SSL(HOST, int(PORT), context=context, timeout=30)
    else:
        s = smtplib.SMTP(HOST, int(PORT), timeout=30)
        s.starttls(context=context)
    try:
        s.ehlo()
        s.user, s.password = USER, PASSWORD
        s.auth("LOGIN", s.auth_login)
        s.sendmail(FROM, ["user@big.test"], f"From: {FROM}\r\nTo: user@big.test\r\nSubject: {subject}\r\n\r\nhello\r\n")
    finally:
        s.close()


db = psycopg2.connect(DATABASE)
db.autocommit = True
sql = db.cursor()
sql.execute("CREATE TABLE IF NOT EXISTS outbox (id serial PRIMARY KEY, subject text NOT NULL, state text NOT NULL DEFAULT 'waits')")
sql.execute("INSERT INTO outbox (subject) SELECT 'started-' || (count(*) + 1) || '-' FROM outbox WHERE subject LIKE 'started-%'")
while True:
    sql.execute("SELECT id, subject FROM outbox WHERE state = 'waits' ORDER BY id")
    for i, subject in sql.fetchall():
        try:
            send(subject)
            state = "sent"
        except smtplib.SMTPAuthenticationError as e:
            state = f"AUTH {e.smtp_code}"
        except Exception as e:
            state = type(e).__name__
        print(subject, state, flush=True)
        sql.execute("UPDATE outbox SET state = %s WHERE id = %s", (state, i))
    time.sleep(0.3)
