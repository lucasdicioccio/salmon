#!/usr/bin/env python3
"""Points 3 and 4 of specs/tunnel-desk.md: a real `agents-exe serve` with rootless podman, and a stand-in for the LLM.

  AGENTS_EXE=... PREFIX=desk WORK=~/desk SESSION_IMAGE=localhost/... NGINX_IMAGE=localhost/... try-agents-exe.py [IDLE [ROUNDS]]

IDLE is the idle time of the sessions' containers in seconds (10). No real LLM is asked and no key is used. The
server listens on a unix socket only, the stand-in on 127.0.0.1. Every container and image is named PREFIX-*: a
wrapper named `podman` adds the prefix to the names agents-exe chooses. All of it is removed at the end.
WORK/llm.jsonl has every request the stand-in got, whole."""
import http.server, json, os, re, shutil, signal, subprocess, sys, threading, time

E = os.environ
idle = int(sys.argv[1]) if len(sys.argv) > 1 else 10
rounds = int(sys.argv[2]) if len(sys.argv) > 2 else 3
prefix, work, here = E.get("PREFIX", "desk"), os.path.abspath(E["WORK"]), os.path.dirname(os.path.realpath(__file__))
podman = shutil.which("podman")
address = re.compile(r"https://[a-z]+-[0-9a-f]{8}-box1\.example\.net")
lock = threading.Lock(); asked = {}; t0 = time.time(); bad = []

def sh(*argv): return subprocess.run(argv, capture_output=True, text=True, stdin=subprocess.DEVNULL).stdout
def say(s): print(f"{time.time() - t0:6.1f}  {s}", flush=True)
def want(what, ok, detail=""):
    say(f"{'ok  ' if ok else 'BAD '} {what}{': ' + str(detail) if detail != '' else ''}")
    if not ok: bad.append(what)

# ---- the stand-in: the prompt says what "the model" does, one step per request; after that it repeats the address it was given

class Model(http.server.BaseHTTPRequestHandler):
    def log_message(self, *_): pass
    def do_POST(self):
        now = time.time(); body = json.loads(self.rfile.read(int(self.headers["Content-Length"])))
        text = lambda m: m["content"] if isinstance(m.get("content"), str) else json.dumps(m.get("content"))
        msgs = body["messages"]
        at = max(i for i, m in enumerate(msgs) if m["role"] == "user" and "SCRIPT" in text(m))
        script = json.loads(text(msgs[at]).split("SCRIPT", 1)[1].split("TPIRCS")[0])
        step = sum(m["role"] == "assistant" for m in msgs[at:])
        where = [(i - len(msgs), m["role"], text(m)) for i, m in enumerate(msgs) if address.search(text(m)) and m["role"] != "assistant"]
        with lock:
            asked.setdefault(script["id"], []).append({"at": now, "step": step, "address": where, "last": [msgs[-1]["role"], text(msgs[-1])]})
            with open(f"{work}/llm.jsonl", "a") as f: f.write(json.dumps({"at": now, "id": script["id"], "step": step, "body": body}) + "\n")
        handle = re.findall(r'"process":"(p-[0-9a-f]+)"', "".join(text(m) for m in msgs if m["role"] == "tool"))
        message, why = {"role": "assistant", "content": ""}, "stop"
        if step < len(script["do"]) and "call" in script["do"][step]:
            d = script["do"][step]; why = "tool_calls"
            message["tool_calls"] = [{"id": f"call_{step}_{int(now * 1000)}", "type": "function", "function": {"name": d["call"], "arguments": json.dumps(d["with"]).replace("HANDLE", handle[-1] if handle else "")}}]
        else:
            message["content"] = "The page is at " + address.search(where[-1][2])[0] if where else "I have no address."
        out = json.dumps({"id": "x", "object": "chat.completion", "created": int(now), "model": "stand-in", "choices": [{"index": 0, "finish_reason": why, "message": message}],
                          "usage": {"prompt_tokens": 1, "completion_tokens": 1, "total_tokens": 2}}).encode()
        self.send_response(200); self.send_header("Content-Type", "application/json"); self.send_header("Content-Length", str(len(out))); self.end_headers(); self.wfile.write(out)

# ---- agents-exe

def setup(llm):
    for d in ("bin", "home", "pages", "inside", "outside"): os.makedirs(f"{work}/{d}", exist_ok=True)
    open(f"{work}/llm.jsonl", "w").close(); open(f"{work}/show.log", "w").close()
    shutil.copy(f"{here}/box", f"{work}/inside/box"); shutil.copy(f"{here}/nginx.conf", f"{work}/outside-nginx.conf")
    for n in ("show", "show_now"):
        os.makedirs(f"{work}/outside/{n}.d", exist_ok=True)
        shutil.copy(f"{here}/show", f"{work}/outside/{n}.d/{n}"); shutil.copy(f"{here}/nginx.conf", f"{work}/outside/{n}.d/nginx.conf")
    u = "[0-9a-f]{8}-[0-9a-f]{4}-"
    with open(f"{work}/bin/podman", "w") as f:
        f.write(f"""#!/bin/bash
# agents-UUID and localhost/agents-exe/ get the prefix {prefix}- on their way in, and lose it on their way out
export HOME={os.path.expanduser('~')}
a=(); for x in "$@"; do a+=("$(sed -E 's#(^| )agents-({u})#\\1{prefix}-agents-\\2#; s#localhost/agents-exe/#localhost/{prefix}-agents-exe/#' <<<"$x"; echo .)"); a[-1]=${{a[-1]%$'\\n'.}}; done
case "$1" in exec|unshare|start|run) exec {podman} "${{a[@]}}" ;; esac
set -o pipefail; {podman} "${{a[@]}}" | sed -E 's#{prefix}-agents-#agents-#g'
""")
    os.chmod(f"{work}/bin/podman", 0o755)
    for slug, ignore in (("desk", False), ("careless", True)):
        with open(f"{work}/{slug}.json", "w") as f:
            json.dump({"tag": "OpenAIAgentDescription", "contents": {
                "slug": slug, "flavor": "OpenAIv1", "modelUrl": f"http://127.0.0.1:{llm}/v1", "apiKeyId": "", "modelName": "stand-in", "announce": "a test", "systemPrompt": ["A test."],
                "bashToolboxes": [{"tag": "SingleTool", "contents": {"Path": f"{work}/inside/box"}}]
                    + [{"tag": "SingleTool", "contents": {"Path": f"{work}/outside/{n}.d/{n}", "runs": "host"}} for n in ("show", "show_now")],
                "sessionSandbox": {"image": E["SESSION_IMAGE"], "workdir": "/work", "net": "private", "resources": {"cpus": 1, "memoryMb": 256}, "start": "first-run",
                                   "idle": {"afterSeconds": idle, "then": "snapshot", "ignoreServices": ignore}, "snapshot": {"kind": "filesystem", "keep": 3}}}}, f)

def serve():
    env = dict(E, PATH=f"{work}/bin:{E['PATH']}", HOME=f"{work}/home", DESK_WORK=work, DESK_PREFIX=prefix, DESK_NGINX=E["NGINX_IMAGE"])
    out = open(f"{work}/server.log", "a")
    p = subprocess.Popen([E["AGENTS_EXE"], "--agent-file", f"{work}/desk.json", "--agent-file", f"{work}/careless.json", "serve", "--socket", f"{work}/agents.sock", "--no-tcp",
                          "--db", f"{work}/agents.db", "--session-sandbox", "podman", "--session-sandbox-images", E["SESSION_IMAGE"], "--session-sandbox-host-id", prefix, "--session-sandbox-max-running", "16"],
                         env=env, cwd=work, stdin=subprocess.DEVNULL, stdout=out, stderr=out)
    for _ in range(150):
        if p.poll() is not None: break
        if sh("curl", "-s", "--unix-socket", f"{work}/agents.sock", "http://x/v1/agents").startswith("["): return p
        time.sleep(0.2)
    sys.exit("agents-exe did not start:\n" + open(f"{work}/server.log").read()[-3000:])

def api(method, path, body=None):
    out = sh("curl", "-s", "--unix-socket", f"{work}/agents.sock", "-X", method, "-H", "Content-Type: application/json", *(["-d", json.dumps(body)] if body else []), f"http://x/v1{path}")
    return json.loads(out) if out.strip() else None

# ---- what is looked at

def up(sid): return sh(podman, "inspect", "--type", "container", "--format", "{{.State.Running}}", f"{prefix}-agents-{sid}").strip() == "true"
def saved(sid): return len([l for l in sh(podman, "images", "--format", "{{.Repository}}").splitlines() if sid in l])
def until(test, limit):
    end = time.time() + limit
    while time.time() < end:
        if test(): return time.time()
        time.sleep(0.25)
def shown(sid): return [l for l in map(json.loads, open(f"{work}/show.log")) if l["session"] == sid]

app = {"call": "bash_box", "with": {"script": "mkdir -p /work && cd /work && echo hello > index.html && { nohup python3 -m http.server 8000 --bind 127.0.0.1 >/dev/null 2>&1 & } ; sleep 0.5"}}
def show(seconds, tool="show", port=8000): return {"call": f"bash_{tool}", "with": {"port": str(port), "name": "sales", "seconds": str(seconds)}}
def begin(id, do, agent="desk"):
    r = api("POST", "/sessions", {"agent": agent, "prompt": "SCRIPT" + json.dumps({"id": id, "do": do}) + "TPIRCS"})
    return r.get("session_id") or r["session"]["session_id"] if r and "error" not in r else sys.exit(f"no session: {r}")
def last(id, sid):
    """The time of the model's last answer, once the session's run is over."""
    until(lambda: asked.get(id) and api("GET", f"/sessions/{sid}").get("status") == "idle", 60); return asked[id][-1]["at"]
def heard(id):
    """At which step the address was in the request first, and where."""
    for a in asked.get(id, []):
        if a["address"]: return a["step"], a["address"][0][1], a["at"], a["address"][0][2]

def control(i):
    id = f"control-{i}"; sid = begin(id, [app]); end = last(id, sid)
    want(f"{id}: the container is up after the last answer", up(sid))
    gone = until(lambda: not up(sid), idle + 20)
    want(f"{id}: no show: the container goes, and is saved", gone and saved(sid) == 1, f"{gone - end:.1f} s after the last answer" if gone else "still up")

def page(i, tool):
    id = f"page-{tool}-{i}"; seconds = idle * 2 + 10
    sid = begin(id, [app, show(seconds, tool)]); until(lambda: shown(sid), 60); began = shown(sid)[0]
    want(f"{id}: the page is up", began["what"].startswith("up on"), began["what"])
    quiet = last(id, sid); time.sleep(3)
    want(f"{id}: the model answers right after `show`: it has a handle, no address, and is not woken for it", not heard(id), asked[id][-1]["last"])
    api("POST", f"/sessions/{sid}/messages", {"prompt": "SCRIPT" + json.dumps({"id": id, "do": [{"call": "bash_box", "with": {"script": "true"}}]}) + "TPIRCS"})
    until(lambda: heard(id), 20); h = heard(id)
    want(f"{id}: the person writes again: the address is not in the first request, but in the one after a tool call", bool(h) and h[0] == 1, f"step {h[0]}, as {h[1]}: {h[3][:300]}" if h else asked[id][-1])
    quiet = last(id, sid); down = until(lambda: not up(sid), began["at"] + seconds - 2 - time.time())
    want(f"{id}: the container is still up {time.time() - quiet:.0f} s after the last answer, with {idle} s of idle time", not down)
    over = until(lambda: len(shown(sid)) > 1, 15); what = shown(sid)[-1]
    want(f"{id}: show ends by itself", what["what"] == "ended: time over", what["what"])
    end = last(id, sid); gone = until(lambda: not up(sid), idle + 20)
    want(f"{id}: then the container goes, and is saved", gone and saved(sid) == 1, f"{gone - end:.1f} s after the last answer, {gone - what['at']:.1f} s after show ended; asked after the end: {[a['last'][1][:160] for a in asked[id] if a['at'] > what['at']]}" if gone else "still up")
    want(f"{id}: nothing left of the page", not os.path.exists(f"{work}/pages/{sid}") and not sh(podman, "ps", "-aq", "--filter", f"name={prefix}-helper-{sid}").strip())

def steps(i, tool, pause):
    """The model does not stop after `show`: it makes one more call, of `pause` seconds."""
    id = f"steps-{tool}-{pause}s-{i}"; sid = begin(id, [app, show(8, tool), {"call": "bash_box", "with": {"script": f"sleep {pause}"}}, {"call": "bash_box", "with": {"script": "sleep 2"}}])
    until(lambda: heard(id), 30); h = heard(id)
    want(f"{id}: the address reaches the model", bool(h), f"in the request of step {h[0]} (show was step 1), as {h[1]}" if h else "")

def tail(i):
    """What works every time: after `show`, the model asks agents-exe's `processes` tool what the service said."""
    id = f"tail-{i}"; sid = begin(id, [app, show(8), {"call": "processes", "with": {"command": "tail", "process": "HANDLE"}}])
    until(lambda: heard(id), 30); h = heard(id)
    want(f"{id}: show, then processes tail: the address is in that call's answer", bool(h) and h[0] == 3 and h[1] == "tool", h[3][:300] if h else asked[id][-1])

def careless(i):
    id = f"careless-{i}"; sid = begin(id, [app, show(idle * 2 + 10)], "careless"); until(lambda: shown(sid), 60); end = last(id, sid)
    gone = until(lambda: not up(sid), idle + 20)
    want(f"{id}: ignoreServices: the container goes though show runs", bool(gone), f"{gone - end:.1f} s after the last answer" if gone else "still up")
    until(lambda: len(shown(sid)) > 1, 15); want(f"{id}: and show ended", len(shown(sid)) > 1, shown(sid)[-1]["what"])

def wrong(i):
    id = f"wrong-{i}"; sid = begin(id, [app, show(30, port=8001)]); until(lambda: len(asked.get(id, [])) > 2, 60)
    want(f"{id}: a port nobody listens on: the call fails", "nothing answers on port 8001" in asked[id][2]["last"][1], asked[id][2]["last"][1][:300])

def deleted(i, kill):
    id = f"deleted{'-show-killed' if kill else ''}-{i}"; sid = begin(id, [app, show(300)]); until(lambda: shown(sid), 60); last(id, sid)
    helper = f"{prefix}-helper-{sid}"
    if kill:
        os.kill(shown(sid)[0]["pid"], signal.SIGKILL)
        time.sleep(3); want(f"{id}: the helper is left over", helper in sh(podman, "ps", "--format", "{{.Names}}"))
    said = api("DELETE", f"/sessions/{sid}"); gone = until(lambda: not sh(podman, "ps", "-aq", "--filter", f"name={prefix}-agents-{sid}").strip(), 30)
    want(f"{id}: agents-exe removes the container", bool(gone), "" if gone else said)
    if kill: sh(podman, "rm", "-f", "-t", "2", helper)
    else: until(lambda: len(shown(sid)) > 1, 10); want(f"{id}: show cleaned up", helper not in sh(podman, "ps", "-a", "--format", "{{.Names}}"), shown(sid)[-1]["what"])

def together(*jobs):
    def one(f, *a):
        try: f(*a)
        except BaseException as e: want(f"{f.__name__}{a}", False, repr(e))
    ts = [threading.Thread(target=one, args=j) for j in jobs]
    for t in ts: t.start()
    for t in ts: t.join()

def clean():
    for n in sh(podman, "ps", "-a", "--format", "{{.Names}}").split():
        if re.match(f"{re.escape(prefix)}-(agents|helper)-", n): sh(podman, "rm", "-f", "-t", "1", n)
    for n in sh(podman, "images", "--format", "{{.Repository}}:{{.Tag}}").split():
        if f"/{prefix}-agents-exe/" in n: sh(podman, "rmi", n)

model = http.server.ThreadingHTTPServer(("127.0.0.1", 0), Model); threading.Thread(target=model.serve_forever, daemon=True).start()
for f in ("agents.db", "agents.db-shm", "agents.db-wal", "server.log"):
    if os.path.exists(f"{work}/{f}"): os.remove(f"{work}/{f}")
clean(); setup(model.server_address[1]); server = serve()
try:
    for i in range(1, rounds + 1):
        together((control, i), (page, i, "show"), (page, i, "show_now"), (careless, i), (wrong, i))
        if idle <= 30: together((steps, i, "show", 0), (steps, i, "show", 3), (steps, i, "show_now", 0), (steps, i, "show_now", 3), (tail, i), (deleted, i, False), (deleted, i, True))
    id = "stopped"; sid = begin(id, [app, show(300)]); until(lambda: shown(sid), 60); last(id, sid)
    server.terminate(); server.wait(60)
    want("stopped: agents-exe ended while a page was up: show too, and the container is saved", len(shown(sid)) > 1 and not up(sid) and saved(sid) == 1, shown(sid)[-1]["what"])
finally:
    if server.poll() is None: server.terminate(); server.wait(60)
    clean()
say("all as wanted" if not bad else f"{len(bad)} NOT AS WANTED: {bad}"); sys.exit(bool(bad))
