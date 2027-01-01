#!/bin/bash
# Points 1 and 2 of specs/tunnel-desk.md: a locked-down nginx that joins a session container's network by
# path, and what happens to both when the session's container is saved and removed the way agents-exe does it.
#
#   PREFIX=desk WORK=~/desk SESSION_IMAGE=... NGINX_IMAGE=... ROUNDS=5 ./helper.sh
#
# SESSION_IMAGE needs python3. Everything it makes is named $PREFIX-*; it removes all of it. Rootless only.
set -u
PREFIX=${PREFIX:-desk}; WORK=${WORK:?}; ROUNDS=${ROUNDS:-5}
SESSION_IMAGE=${SESSION_IMAGE:-docker.io/library/python:3.13-alpine}
NGINX_IMAGE=${NGINX_IMAGE:-docker.io/library/nginx:1.31.9-alpine}
here=$(cd "$(dirname "$0")" && pwd)
s=$PREFIX-session; h=$PREFIX-helper; c=$PREFIX-control
bad=0
say() { printf '%-4s %s\n' "$1" "$2"; [ "$1" = ok ] || bad=1; }
want() { local what=$1; shift; if "$@" >"$WORK/out" 2>&1; then say ok "$what"; else say BAD "$what: $(head -c 300 "$WORK/out")"; fi; }
refused() { local what=$1; shift; if "$@" >"$WORK/out" 2>&1; then say BAD "$what: it worked"; else say ok "$what: $(tail -n 1 "$WORK/out" | head -c 160)"; fi; }
clean() { podman rm -f -t 2 "$h" "$c" "$s" >/dev/null 2>&1; podman rmi "localhost/$PREFIX-saved" >/dev/null 2>&1; rm -rf "$WORK/page"; }
get() { curl -sS -m 5 --unix-socket "$WORK/page/page.sock" http://app/; }
says() { [ "$(get)" = "$1" ]; }
running() { [ "$(podman inspect --format '{{.State.Running}}' "$1" 2>/dev/null)" = true ]; }

# As agents-exe makes it: podman create --init ... sleep infinity, on podman's default rootless network.
session() {
    podman create --init --name "$s" --cpus 1 --memory 512m "$SESSION_IMAGE" sleep infinity >/dev/null && podman start "$s" >/dev/null || return 1
    podman exec -d "$s" sh -c "mkdir -p /app && cd /app && echo $1 > index.html && echo \$\$ > /app/pid && exec python3 -m http.server 8000 --bind 127.0.0.1" >/dev/null
    for _ in $(seq 50); do podman exec "$s" python3 -c 'import socket; socket.create_connection(("127.0.0.1", 8000))' 2>/dev/null && return; sleep 0.1; done
    return 1
}
remove() { local t; t=$(date +%s%N); podman rm -f -t 2 "$1" >/dev/null || return 1; echo "     rm took $(( ($(date +%s%N) - t) / 1000000 )) ms"; }
netns() { podman inspect --format '{{.NetworkSettings.SandboxKey}}' "$s"; }
# helper PORT [extra podman options]
helper() {
    local port=$1; shift
    rm -rf "$WORK/page"; mkdir -p -m 0700 "$WORK/page"
    sed "s/APP_PORT/$port/" "$here/nginx.conf" > "$WORK/nginx.conf"
    # No --userns keep-id: see README.md. Uid 0 inside, without a capability, is the account outside.
    podman run -d --name "$h" --network "ns:$(netns)" --user 0:0 \
        --cap-drop all --security-opt no-new-privileges --read-only --pull never --memory 64m --pids-limit 16 \
        -v "$WORK/nginx.conf:/etc/desk/nginx.conf:ro" -v "$WORK/page:/run/page" "$@" \
        "$NGINX_IMAGE" nginx -c /etc/desk/nginx.conf >/dev/null || return 1
    for _ in $(seq 50); do [ -S "$WORK/page/page.sock" ] && return; sleep 0.1; done
    podman logs "$h"; return 1
}

mkdir -p "$WORK"; clean
podman version --format 'podman {{.Client.Version}}'; uname -r; podman run --rm --pull never "$NGINX_IMAGE" nginx -v 2>&1 | tail -1
namespaces=$(ls "$XDG_RUNTIME_DIR/netns" 2>/dev/null | wc -l)

echo "== the helper, and its session removed under it, $ROUNDS times"
for i in $(seq "$ROUNDS"); do
    want "round $i: a session with an app on 127.0.0.1:8000" session "round-$i"
    want "round $i: the helper starts" helper 8000
    want "round $i: the app answers through the socket" says "round-$i"
    want "round $i: podman commit --pause while the helper runs" podman commit --pause -q "$s" "localhost/$PREFIX-saved"
    want "round $i: still answers" says "round-$i"
    want "round $i: podman rm -f -t 2 of the session" remove "$s"; cat "$WORK/out"
    refused "round $i: the session is gone" podman container exists "$s"
    want "round $i: the helper still runs" running "$h"
    refused "round $i: and has nothing to lead to" get
    podman rm -f -t 2 "$h" >/dev/null; [ -e "$WORK/page/page.sock" ] && echo "     the socket file stayed"
    podman rmi "localhost/$PREFIX-saved" >/dev/null
done

echo "== control: the same removal without a helper"
for i in $(seq "$ROUNDS"); do session alone; want "podman rm -f -t 2" remove "$s"; cat "$WORK/out"; done

echo "== control: the network shared by name"
session control; podman run -d --name "$c" --network "container:$s" --pull never "$SESSION_IMAGE" sleep 60 >/dev/null
refused "podman rm -f -t 2 of the session is refused" podman rm -f -t 2 "$s"
podman rm -f -t 2 "$c" >/dev/null; want "and works once the other is gone" podman rm -f -t 2 "$s"

echo "== control: the helper with the gateway's --userns keep-id"
session control
refused "it does not start" podman run --rm --name "$h" --network "ns:$(netns)" --userns keep-id:uid=101,gid=101 --pull never "$NGINX_IMAGE" true
podman rm -f -t 2 "$h" "$s" >/dev/null 2>&1

echo "== a helper that goes first leaves the session as it was"
session stays; helper 8000; podman rm -f -t 2 "$h" >/dev/null
want "the app still answers inside" podman exec "$s" python3 -c 'import urllib.request; assert urllib.request.urlopen("http://127.0.0.1:8000/").read() == b"stays\n"'
want "the session still resolves names and reaches the internet" podman exec "$s" python3 -c 'import urllib.request; urllib.request.urlopen("https://example.com/", timeout=10)'

echo "== control: a port nobody listens on, and an app that comes back"
helper 8001; refused "the wrong port does not answer" get; podman rm -f -t 2 "$h" >/dev/null
helper 8000; want "the right one does" says stays
podman exec "$s" sh -c 'kill $(cat /app/pid)'; sleep 0.5; refused "the app stopped" get
podman exec -d "$s" sh -c 'cd /app && exec python3 -m http.server 8000 --bind 127.0.0.1' >/dev/null; sleep 1; want "the app started again, same helper" says stays

echo "== as the gateway reaches it: another nginx, --userns keep-id, the page's directory mounted read-only"
cat > "$WORK/gateway.conf" <<'G'
daemon off; worker_processes 1; pid /tmp/nginx.pid; error_log stderr error;
events { worker_connections 64; }
http { proxy_buffering off; proxy_temp_path /tmp/p; client_body_temp_path /tmp/b; fastcgi_temp_path /tmp/f; uwsgi_temp_path /tmp/u; scgi_temp_path /tmp/s; server { listen 127.0.0.1:8080; location / { proxy_pass http://unix:/run/ports/page.sock; } } }
G
podman exec "$s" sh -c 'head -c 50000000 /dev/urandom > /app/big'
podman run -d --name "$c" --network none --userns keep-id:uid=101,gid=101 --cap-drop all --security-opt no-new-privileges --read-only --pull never \
    -v "$WORK/gateway.conf:/etc/gateway.conf:ro" -v "$WORK/page:/run/ports:ro" "$NGINX_IMAGE" nginx -c /etc/gateway.conf >/dev/null; sleep 1
there=$(podman exec "$s" sha256sum /app/big | cut -c1-64); here_=$(podman exec "$c" sh -c 'wget -qO- http://127.0.0.1:8080/big | sha256sum' | cut -c1-64)
want "50 MB come through gateway, socket and helper unchanged" [ "$there" = "$here_" ]
podman rm -f -t 2 "$c" >/dev/null

echo "== locked down"
podman exec "$h" sh -c 'id; grep -E "^(Cap|NoNewPrivs|Seccomp:)" /proc/1/status'
refused "no write to the image" podman exec "$h" touch /etc/desk/x
refused "no write to its configuration" podman exec "$h" sh -c 'echo x >> /etc/desk/nginx.conf'
refused "no second listener below 1024" podman exec "$h" nc -l -p 80 -w 1
echo "     owner and mode of the socket, outside: $(stat -c '%U %a' "$WORK/page/page.sock"), its directory: $(stat -c %a "$WORK/page")"
refused "the session does not see the socket" podman exec "$s" sh -c 'find / -name page.sock 2>/dev/null | grep .'
echo "     what listens in the session's network:"; podman exec "$s" cat /proc/net/tcp | awk '$4=="0A"{print "     " $2}'
podman kill -s KILL "$h" >/dev/null; podman wait "$h" >/dev/null
[ -e "$WORK/page/page.sock" ] && echo "     killed: the socket file stays"
refused "killed: nothing answers" get
podman rm -f -t 2 "$h" >/dev/null

echo "== the time limit is podman's too"
helper 8000 --timeout 5; want "the page answers" says stays; sleep 7
refused "over after --timeout" running "$h"; refused "nothing answers" get

clean; sleep 1
echo "== left: $(podman ps -a --format '{{.Names}}' | grep -cE "^$PREFIX-(session|helper|control)$") containers, $(( $(ls "$XDG_RUNTIME_DIR/netns" 2>/dev/null | wc -l) - namespaces )) network namespaces"
[ $bad = 0 ] && echo "== all as wanted" || { echo "== SOMETHING IS NOT"; exit 1; }
