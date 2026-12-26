#!/usr/bin/env python3
"""Applies N fake services with salmon-sites and measures them, one JSON line
per measure on standard output. As root, in a machine that is thrown away
afterwards (vm.sh): it replaces nginx's unit and drops the page cache.

    measure.py KIND N [--first 3] [--concurrency 16] [--bulk] [--held] [--clear | --keep]

A "first apply" starts from a machine that has the packages, the container
images and the certificate. An "add" applies the declaration with one more
service, a new one each time. `measure.py clear 0` takes away what an
interrupted run left; `measure.py load N` asks the N hosted services that run
now, under several settings of the kernel.
"""
import argparse, glob, json, os, re, resource, shutil, socket, ssl, subprocess, sys, time

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import declare

SITES = "/usr/local/bin/salmon-sites"
WORK = "/root/scale"
LIMIT = 1800
TAG = {}
CONCURRENCY = 0


def say(what, **kv):
    print(json.dumps({**TAG, "what": what, **{k: round(v, 4) if isinstance(v, float) else v for k, v in kv.items()}}), flush=True)


def sh(cmd, **kw):
    return subprocess.run(cmd, shell=True, capture_output=True, text=True, **kw)


def salmon(args, stdin, out, limit=LIMIT):
    """wall and processor seconds (children included), and salmon's own peak memory"""
    before = resource.getrusage(resource.RUSAGE_CHILDREN)
    t = time.monotonic()
    with open(stdin) as i, open(out, "w") as o:
        p = subprocess.Popen([SITES, *args], stdin=i, stdout=o, stderr=subprocess.STDOUT)
        peak, code = 0, None
        while code is None:
            try:
                peak = int(re.search(r"VmHWM:\s+(\d+)", open(f"/proc/{p.pid}/status").read()).group(1))
            except (OSError, AttributeError):
                pass
            if time.monotonic() - t > limit:
                p.kill()
                p.wait()
                code = "stopped at the limit"
                break
            try:
                code = p.wait(0.005 if time.monotonic() - t < 2 else 0.05)
            except subprocess.TimeoutExpired:
                pass
    wall = time.monotonic() - t
    after = resource.getrusage(resource.RUSAGE_CHILDREN)
    return {"wall_s": wall, "cpu_s": after.ru_utime + after.ru_stime - before.ru_utime - before.ru_stime, "salmon_mb": peak / 1024, "exit": code}


def directive(kind, n):
    src, dst = f"{WORK}/{kind}-{n}.json", f"{WORK}/{kind}-{n}.directive"
    with open(src, "w") as f:
        json.dump(declare.declaration(kind, n), f)
    r = salmon(["config", "sites", "--file", src], "/dev/null", dst)
    if r["exit"] != 0:
        say("config-refused", text=open(dst).read()[:600], **r)
        sys.exit(1)
    return dst, r


def apply(kind, n, d, out):
    """`run up`, or the loop of `run serve` for one pass, so many nodes at a time"""
    if not CONCURRENCY:
        return salmon(["run", "up"], d, out)
    with open(f"{WORK}/line", "w") as f:
        f.write(f"up sites --file {WORK}/{kind}-{n}.json\n")
    return salmon(["run", "serve", "--once", *(["--max-concurrency", str(CONCURRENCY)] if CONCURRENCY > 0 else [])], f"{WORK}/line", out)


def only(kind, n):
    """the last service alone, with `--only`: it leaves the others unread"""
    d = f"{WORK}/only.directive"
    salmon(["config", "sites", "--file", f"{WORK}/{kind}-{n}.json", "--only", declare.name(n - 1)], "/dev/null", d)
    say("add-only", **salmon(["run", "up"], d, f"{WORK}/only.log"))


def bulk(d):
    """What an apply would cost with one daemon-reload for all: salmon writes
    the files while systemctl refuses to act, then systemd reads them once and
    starts the units, 16 at a time. A `run up` after it finds the services as
    it would have left them."""
    os.makedirs(f"{WORK}/shim", exist_ok=True)
    with open(f"{WORK}/shim/systemctl", "w") as f:
        f.write('#!/bin/sh\ncase "$1" in show|cat|is-*) exec /usr/bin/systemctl "$@";; esac\nexit 1\n')
    os.chmod(f"{WORK}/shim/systemctl", 0o755)
    t = time.monotonic()
    path = os.environ["PATH"]
    os.environ["PATH"] = f"{WORK}/shim:{path}"
    files = salmon(["run", "up"], d, f"{WORK}/bulk.log")
    os.environ["PATH"] = path
    r = time.monotonic()
    sh("systemctl daemon-reload")
    reload_s = time.monotonic() - r
    s = time.monotonic()
    p = sh("ls /etc/containers/systemd | sed -n 's/container$/service/p' | xargs -r -n 1 -P 16 systemctl start 2>&1 | tail -5")
    say("bulk", files_s=files["wall_s"], reload_s=reload_s, start_s=time.monotonic() - s, wall_s=time.monotonic() - t, said=p.stdout[-500:])


def reloads():
    ts = []
    for _ in range(3):
        t = time.monotonic()
        sh("systemctl daemon-reload")
        ts.append(round(time.monotonic() - t, 3))
    say("daemon-reload", seconds=ts)


def machine():
    """what the machine holds now; memory after the page cache is dropped"""
    takes = []
    for _ in range(5):  # free pages come back late: the lowest of five
        sh("sync; echo 3 > /proc/sys/vm/drop_caches; sleep 1")
        takes.append(dict(re.findall(r"(\w+):\s+(\d+)", open("/proc/meminfo").read())))
    mem = max(takes, key=lambda m: int(m["MemAvailable"]))
    mb = lambda k: int(mem[k]) / 1024
    pids = [p for p in os.listdir("/proc") if p.isdigit()]
    inotify = threads = 0
    for p in pids:
        try:
            threads += len(os.listdir(f"/proc/{p}/task"))
            inotify += sum(1 for f in os.listdir(f"/proc/{p}/fd") if os.readlink(f"/proc/{p}/fd/{f}") == "anon_inode:inotify")
        except OSError:
            pass
    groups = {}
    for p in pids:
        try:
            comm = open(f"/proc/{p}/comm").read().strip()
            pss = int(re.search(r"^Pss:\s+(\d+)", open(f"/proc/{p}/smaps_rollup").read(), re.M).group(1))
        except (OSError, AttributeError):
            continue
        g = groups.setdefault(comm, [0, 0.0])
        g[0] += 1
        g[1] += pss / 1024
    top = {k: [v[0], round(v[1], 1)] for k, v in sorted(groups.items(), key=lambda kv: -kv[1][1])[:8]}
    units = {}
    for f in glob.glob("/sys/fs/cgroup/system.slice/*-p[0-9]*.service"):  # each service as systemd accounts it, conmon included
        try:
            stat = dict(l.split() for l in open(f + "/memory.stat").read().splitlines())
            for k, v in (("all", open(f + "/memory.current").read()), ("anon", stat["anon"]), ("kernel", stat["kernel"])):
                units.setdefault(k, []).append(int(v) / 2**20)
        except OSError:
            pass
    unit = {k: round(sorted(v)[len(v) // 2], 2) for k, v in units.items()}
    arp = open("/proc/net/stat/arp_cache").read().splitlines()
    count = lambda col: sum(int(l.split()[arp[0].split().index(col)], 16) for l in arp[1:])
    return {"used_mb": mb("MemTotal") - mb("MemAvailable"), "slab_mb": mb("Slab"), "unit_mb": unit, "processes": len(pids), "threads": threads,
            "open_files": int(open("/proc/sys/fs/file-nr").read().split()[0]), "inotify": inotify,
            "arp_entries": int(arp[1].split()[0], 16), "arp_full": count("table_fulls"), "disk_mb": shutil.disk_usage("/").used / 1e6, "pss_mb": top}


def load(n, requests=600, at_once=300, clients=3):
    """`requests` requests over all the names, `at_once` at a time, each on a connection of its own"""
    curls, t = [], None
    for c in range(clients):
        conf = f"{WORK}/load{c}.curl"
        with open(conf, "w") as f:
            for i in range(c, requests, clients):
                f.write(f'url = "https://{declare.name(i * max(1, n // requests) % n)}.{declare.DOMAIN}/"\noutput = /dev/null\n')
    t = time.monotonic()
    for c in range(clients):
        curls.append(subprocess.Popen(["curl", "-s", "-k", "-Z", "--parallel-immediate", "--parallel-max", str(at_once // clients), "-m", "60", "-H", "Connection: close",
                                       "--connect-to", "::127.0.0.1:443", "-w", "%{http_code} %{time_total}\n", "-K", f"{WORK}/load{c}.curl"], stdout=subprocess.PIPE, text=True))
    rows = [l.split() for c in curls for l in c.communicate()[0].splitlines()]
    wall = time.monotonic() - t
    codes = {}
    for c, _ in rows:
        codes[c] = codes.get(c, 0) + 1
    ms = sorted(float(s) * 1000 for _, s in rows)
    pick = lambda q: ms[min(len(ms) - 1, int(q * len(ms)))]
    say("load", requests=requests, at_once=at_once, codes=codes, per_s=requests / wall, p50_ms=pick(0.5), p95_ms=pick(0.95), max_ms=ms[-1])


def network():
    """packets dropped because a processor's queue was full, and refusals of the kernel's one table of neighbours"""
    arp = open("/proc/net/stat/arp_cache").read().splitlines()
    full = arp[0].split().index("table_fulls")
    return (sum(int(l.split()[1], 16) for l in open("/proc/net/softnet_stat")), sum(int(l.split()[full], 16) for l in arp[1:]))


def tuned(n):
    default = {"net.core.netdev_max_backlog": 1000, "net.ipv4.neigh.default.gc_thresh3": 1024, "net.ipv4.neigh.default.gc_thresh2": 512}
    backlog = {"net.core.netdev_max_backlog": 100000}
    table = {"net.ipv4.neigh.default.gc_thresh3": 16384, "net.ipv4.neigh.default.gc_thresh2": 8192}
    for label, change in (("default", {}), ("backlog", backlog), ("neighbours", table), ("both", {**backlog, **table}), ("default again", {})):
        for k, v in {**default, **change}.items():
            sh(f"sysctl -w {k}={v}")
        for _ in range(3):
            sh("ip neigh flush all")
            time.sleep(5)
            dropped, full = network()
            load(n)
            after = network()
            say("network", settings=label, dropped=after[0] - dropped, table_full=after[1] - full)


def held(n):
    """visitors whose answer takes a minute: how many until others get none"""
    resource.setrlimit(resource.RLIMIT_NOFILE, (65536, 65536))
    tls = ssl._create_unverified_context()
    host = f"{declare.name(0)}.{declare.DOMAIN}"
    visitors, seen = [], {}
    for k in range(500, 3001, 250):
        try:
            while len(visitors) < k:
                c = tls.wrap_socket(socket.create_connection(("127.0.0.1", 443), 2), server_hostname=host)
                c.sendall(f"GET /slow HTTP/1.1\r\nHost: {host}\r\n\r\n".encode())
                visitors.append(c)
        except OSError as e:
            seen["refused"] = f"{type(e).__name__} at {len(visitors)}"
        codes = [sh(f"curl -s -k -m 3 -o /dev/null -w '%{{http_code}}' --connect-to ::127.0.0.1:443 https://{host}/").stdout for _ in range(10)]
        seen[k] = codes.count("200")
        if seen[k] < 5 or "refused" in seen:
            break
    for c in visitors:
        c.close()
    say("held", answers_of_10_with_this_many_open=seen)


def one_at_a_time(n, requests=50):
    ms = []
    for i in range(requests):
        r = sh(f"curl -s -k -o /dev/null --connect-to ::127.0.0.1:443 -w '%{{time_total}}' https://{declare.name(i * max(1, n // requests) % n)}.{declare.DOMAIN}/")
        ms.append(float(r.stdout) * 1000)
    ms.sort()
    say("alone", requests=requests, p50_ms=ms[len(ms) // 2], max_ms=ms[-1])


def until(test, limit=60):
    t = time.monotonic()
    while time.monotonic() - t < limit:
        if test():
            return time.monotonic() - t
        time.sleep(0.002)
    return -1.0


def answers():
    try:
        socket.create_connection(("127.0.0.1", 443), 1).close()
        return True
    except OSError:
        return False


def nginx():
    conf = "/etc/nginx/salmon-edge/nginx.conf"
    t = time.monotonic()
    sh(f"nginx -t -c {conf}")
    parse = time.monotonic() - t
    pid = open("/run/nginx.pid").read().strip()
    kids = lambda: set(sh(f"pgrep -P {pid}").stdout.split())
    old = kids()
    sh(f"kill -HUP {pid}")
    reload_s = until(lambda: kids() and not (kids() & old))
    t = time.monotonic()
    sh("systemctl restart nginx")
    until(answers)
    say("nginx", test_s=parse, reload_s=reload_s, restart_s=time.monotonic() - t)
    time.sleep(3)  # systemd refuses more than five starts in ten seconds


def down(d):
    r = salmon(["run", "down"], d, f"{WORK}/down.log")
    say("down", **r)
    sh("systemctl daemon-reload; systemctl reset-failed")


def clear():
    """Every container and its file gone, without salmon: `run down` reloads systemd for each one too"""
    t = time.monotonic()
    sh("systemctl stop salmon-sites-renew.timer nginx; cd /etc/containers/systemd && systemctl stop $(ls | sed -n 's/container$/service/p'); rm -f /etc/containers/systemd/*.container; podman rm -fa -t 0; systemctl daemon-reload; systemctl reset-failed")
    say("clear", wall_s=time.monotonic() - t, still_running=int(sh("podman ps -q | wc -l").stdout))


def main():
    global CONCURRENCY
    p = argparse.ArgumentParser()
    p.add_argument("kind")
    p.add_argument("n", type=int)
    p.add_argument("--first", type=int, default=3, help="how many times the first apply is measured")
    p.add_argument("--bulk", action="store_true", help="put the containers up outside salmon first, see bulk()")
    p.add_argument("--held", action="store_true", help="also count the slow answers nginx can hold")
    p.add_argument("--clear", action="store_true", help="remove the containers at the end without `run down`")
    p.add_argument("--keep", action="store_true", help="leave the services up")
    p.add_argument("--concurrency", type=int, default=0, help="apply with `run serve --once`, this many nodes at a time (-1: no limit)")
    a = p.parse_args()
    CONCURRENCY = a.concurrency
    TAG.update(kind=a.kind, n=a.n, concurrency=a.concurrency)
    os.makedirs(WORK, exist_ok=True)
    if a.kind == "clear":
        return clear()
    if a.kind == "load":
        return tuned(a.n)
    d, r = directive(a.kind, a.n)
    say("config", **r)
    r = salmon(["run", "tree"], d, f"{WORK}/tree.log")
    say("tree", nodes=sum(1 for l in open(f"{WORK}/tree.log") if not l.startswith(" ")), **r)
    say("before", **machine())
    if a.bulk:
        bulk(d)
        say("bulk-up", **machine())
        a.first = 1
    for k in range(a.first):
        r = apply(a.kind, a.n, d, f"{WORK}/first-{a.kind}-{a.n}.log")
        say("first", **r)
        if r["exit"] != 0:
            say("failed", tail=open(f"{WORK}/first-{a.kind}-{a.n}.log", errors="replace").read()[-1500:])
            say("after", running=int(sh("podman ps -q | wc -l").stdout), **machine())
            if a.clear:
                clear()
            sys.exit(1)
        if k + 1 < a.first:
            down(d)
    for _ in range(3):
        say("same", **apply(a.kind, a.n, d, f"{WORK}/same.log"))
    say("after", **machine())
    reloads()
    if a.kind != "spokes":  # nobody is at the far end
        one_at_a_time(a.n)
        for _ in range(3):
            load(a.n)
    if a.held:
        held(a.n)
    for _ in range(3):
        nginx()
    for k in range(1, 4):
        d, _ = directive(a.kind, a.n + k)
        say("add", **apply(a.kind, a.n + k, d, f"{WORK}/add.log"))
    if a.kind == "hosted":
        for k in range(4, 7):
            directive(a.kind, a.n + k)
            only(a.kind, a.n + k)
    if a.clear:
        clear()
    elif not a.keep:
        down(d)
        time.sleep(5)
        say("left", **machine())


main()
