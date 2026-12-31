#!/bin/bash
# Runs in the probe's image, with no network. One line per check.
cd /tmp || exit 1
S=/serve/serve
say() { printf '%-46s %s\n' "$1" "$2"; }
same() { [ "$(sha256sum < "$1")" = "$(sha256sum < "$2")" ] && echo "the same $(stat -c %s "$1") bytes" || echo "DIFFERENT: $(stat -c %s "$1") sent, $(stat -c %s "$2") back"; }
# what an altered body is made of: for each 64 KiB block of what came back, where it was in what was sent (random
# bytes, so a block is found once); prints the runs, "sent from-to"
runs() { perl -e 'local $/; open A,"<",$ARGV[0]; open B,"<",$ARGV[1]; $a=<A>; $b=<B>; my ($o,@r)=(0);
  while ($o < length $b) { my $w=substr($b,$o,16); my $at=index($a,$w); if ($at<0) { push @r,"? at $o"; last }
    my $n=16; my $s=1<<20; while ($s) { if (substr($a,$at+$n,$s) eq substr($b,$o+$n,$s) && $o+$n < length $b) { my $l=length substr($b,$o+$n,$s); $n+=$l; last if !$l } else { $s>>=1 } }
    push @r,"$at-".($at+$n); $o+=$n } print scalar(@r)," runs: ",join(", ",@r[0..($#r<7?$#r:7)]),"\n"' "$1" "$2"; }
again() { # NAME URL CURL-OPTIONS... : is it rare, and from which size on
  local n=$1 u=$2 size bad i; shift 2
  for size in 1000 60000 200000 1000000 5000000; do
    head -c $size big > part; bad=0
    for i in $(seq 50); do curl -sS -m 60 "$@" --data-binary @part -H 'Expect:' -o back "$u/"; cmp -s part back || bad=$((bad + 1)); done
    say "$n: POST $size bytes, 50 times" "$bad came back altered"
  done
  for how in 'Content-Length: 20000000' 'Transfer-Encoding: chunked'; do
    bad=0; rm -f why
    for i in $(seq 12); do curl -sS -m 60 "$@" --data-binary @big -H 'Expect:' -H "$how" -o back "$u/"; cmp -s big back || { bad=$((bad + 1)); [ -s why ] || runs big back > why; }; done
    say "$n: POST 20 MB, ${how%%:*}, 12 times" "$bad came back altered$([ -s why ] && echo "; the first of them, $(cat why)")"
  done
  # the order and the end of the body, when one side is slow or there are many
  head -c 2000000 big > part; bad=0
  for i in 1 2 3; do curl -sS -m 60 "$@" --limit-rate 1M --data-binary @part -H 'Expect:' -o back "$u/"; cmp -s part back || bad=$((bad + 1)); done
  say "$n: POST 2 MB at 1 MB/s, 3 times" "$bad came back altered"
  bad=$(seq 40 | xargs -P8 -I{} sh -c 'curl -sS -m 60 "$@" --data-binary @part -H Expect: -o back.{} "$0/"; cmp -s part back.{} || echo bad; rm -f back.{}' "$u" "$@" | grep -c bad)
  say "$n: POST 2 MB, 40 times, 8 at once" "$bad came back altered"
}
up() { rm -f log; "$S" "$@" > log 2>&1 & pid=$!; for _ in $(seq 100); do grep -qs listening log && return; sleep 0.05; done; say "start $1" "NO: $(cat log)"; }
down() { kill -TERM $pid; for _ in $(seq 100); do kill -0 $pid 2>/dev/null || break; sleep 0.05; done
  if kill -0 $pid 2>/dev/null; then say "$1: SIGTERM" "STILL RUNNING after 5 s"; kill -KILL $pid; fi
  wait $pid; say "$1: SIGTERM" "exit $?; log: $(paste -s -d'|' log)"; }

say "file" "$(file -b $S | cut -d, -f1-5)"
say "ldd" "$(ldd $S 2>&1 | xargs)"
say "size" "$(stat -c %s $S) bytes stripped"
say "crates" "$(paste -s -d' ' /serve/crates | tr -s '\t "' ' ')"
head -c 20000000 /dev/urandom > big; head -c 1000 big > small

http() { # NAME URL CURL-OPTIONS...
  local n=$1 u=$2; shift 2
  say "$n: GET" "$(curl -sS -m 20 "$@" -w ' %{http_code} HTTP/%{http_version}' "$u/" 2>&1 | xargs)"
  say "$n: three writes, no length" "$(curl -sS -m 20 "$@" -D head "$u/parts" 2>&1 | xargs) [$(grep -iE 'transfer|length|connection' head | tr -d '\r' | paste -s -d,)]"
  curl -sS -m 60 "$@" --data-binary @big -H 'Expect:' -o back "$u/" 2>&1; say "$n: POST 20 MB, Content-Length" "$(same big back)"
  curl -sS -m 60 "$@" --data-binary @big -H 'Expect:' -H 'Transfer-Encoding: chunked' -o back "$u/" 2>&1; say "$n: POST 20 MB, chunked" "$(same big back)"
  curl -sS -m 20 "$@" --data-binary @big -o back "$u/" 2>&1; say "$n: POST 20 MB, Expect: 100-continue" "$(same big back)"
  say "$n: 5 requests, connections opened" "$(curl -sS -m 20 "$@" -o /dev/null -o /dev/null -o /dev/null -o /dev/null -o /dev/null -w '%{num_connects} ' "$u/" "$u/" "$u/parts" "$u/parts" "$u/" 2>&1)"
  say "$n: 100 requests, 20 at once" "$(seq 100 | xargs -P20 -I{} curl -sS -m 30 "$@" -o /dev/null -w '%{http_code}\n' "$u/" 2>&1 | sort | uniq -c | xargs)"
}

up unix /tmp/s.sock
say "unix: the socket" "$(stat -c '%F %a' /tmp/s.sock 2>&1)"
http unix http://localhost --unix-socket /tmp/s.sock; again unix http://localhost --unix-socket /tmp/s.sock
kill -HUP $pid; sleep 0.3; kill -HUP $pid; sleep 0.3
say "unix: alive after two SIGHUP" "$(curl -sS -m 5 --unix-socket /tmp/s.sock http://localhost/ 2>&1); $(grep -c SIGHUP log) logged"
down unix
say "unix: the socket afterwards" "$([ -e /tmp/s.sock ] && echo 'still there' || echo removed)"

up http 8080; http http http://127.0.0.1:8080; again http http://127.0.0.1:8080; down http

openssl req -x509 -newkey rsa:2048 -nodes -keyout key.pem -out cert.pem -days 2 -subj /CN=localhost -addext subjectAltName=DNS:localhost 2>/dev/null
openssl req -x509 -newkey rsa:2048 -nodes -keyout /dev/null -out other.pem -days 2 -subj /CN=other 2>/dev/null
up tls 8443 key.pem cert.pem; http tls https://localhost:8443 --cacert cert.pem --resolve localhost:8443:127.0.0.1
again tls https://localhost:8443 --cacert cert.pem --resolve localhost:8443:127.0.0.1
for v in 1.2 1.3; do say "tls: version $v" "$(curl -sS -m 10 --cacert cert.pem --resolve localhost:8443:127.0.0.1 --tlsv$v --tls-max $v -o /dev/null -w '%{http_code}' https://localhost:8443/ 2>&1)"; done
say "tls: version 1.1" "$(curl -sS -m 10 --cacert cert.pem --resolve localhost:8443:127.0.0.1 --tlsv1.1 --tls-max 1.1 -o /dev/null -w '%{http_code}' https://localhost:8443/ 2>&1 | xargs)"
say "tls: a client that does not know the CA" "$(curl -sS -m 10 --cacert other.pem --resolve localhost:8443:127.0.0.1 https://localhost:8443/ 2>&1 | head -1)"
down tls
