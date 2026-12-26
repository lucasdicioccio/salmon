#!/usr/bin/env python3
"""Prints a declaration for `salmon-sites config sites` with N fake services.

    declare.py KIND N > sites.json

KIND is `proxied` (a name led to a port of this machine, standing in for
somebody's own machine), `hosted` (a small container each), `signin` (a
sign-in program each before a proxied service), `shared` (proxied services
behind one sign-in) or `spokes` (proxied services on N machines of a tunnel,
which are only declared). `--subnet` is the tunnel's network.
"""
import argparse, base64, hashlib, ipaddress, json

STANDIN, HOSTED, SIGNIN = 10000, 14000, 18000  # below the kernel's outgoing ports (32768 and up)
STATE = "/var/lib/scale"
DOMAIN = "apps.example.org"
CA = "https://ca.example.org:9443/directory"  # a stand-in (prepare.sh), which signs nothing


def name(i):
    return f"p{i:04d}"


def sign_in(port, target, image):
    return {"provider": "github", "image": image, "client_id": "fake", "client_secret_file": f"{STATE}-in/client.secret",
            "allow": ["octocat"], "loopback_port": port, "host": "127.0.0.1", "port": target}


def declaration(kind, n, image="localhost/tiny:1", proxy_image="localhost/oauth2-proxy:1", subnet="10.99.0.0/16"):
    def backend(i):
        if kind == "hosted":
            return {"container": {"image": image, "port": 8080, "loopback_port": HOSTED + i, "args": [], "hardened": True}}
        if kind == "signin":
            return {"sign_in": sign_in(SIGNIN + i, STANDIN + i, proxy_image)}
        if kind == "spokes":
            return {"at": {"host": str(net[i + 2]), "port": 8080}}
        return {"at": {"host": "127.0.0.1", "port": STANDIN + i}}

    net = ipaddress.ip_network(subnet)
    d = {
        "address": "192.0.2.10", "state_dir": STATE, "run_dir": "/opt/scale",
        "dns": {"zone": "example.org", "port": 5353, "certificate": f"{STATE}-in/dns.pem", "secret": f"{STATE}-in/dns.secret"},
        "projects_domain": DOMAIN, "projects_ca": CA,
        "projects": [{"name": name(i), "backend": backend(i)} for i in range(n)],
        "kitchen_sink": [], "ufw": False,
    }
    if kind in ("shared", "spokes"):
        def key(i):  # 32 bytes that nobody holds the private half of
            return base64.b64encode(hashlib.sha256(b"spoke%d" % i).digest()).decode()
        k = n if kind == "spokes" else 1
        d["tunnel"] = {"interface": "wg-scale", "subnet": subnet, "address": str(net[1]), "port": 51820,
                       "spokes": [{"name": f"m{i:04d}", "address": str(net[i + 2]), "public_key": key(i)} for i in range(k)]}
    if kind == "shared":
        s = sign_in(SIGNIN, 1, proxy_image)
        d["experiments"] = {"sign_in": {"name": "login", **{f: s[f] for f in ("provider", "image", "client_id", "client_secret_file", "allow", "loopback_port")}},
                            "laptops": [], "projects": [name(i) for i in range(n)]}
    return d


if __name__ == "__main__":
    p = argparse.ArgumentParser()
    p.add_argument("kind", choices=["proxied", "hosted", "signin", "shared", "spokes"])
    p.add_argument("n", type=int)
    p.add_argument("--subnet", default="10.99.0.0/16")
    a = p.parse_args()
    print(json.dumps(declaration(a.kind, a.n, subnet=a.subnet)))
