# The four untried points of the tunnel desk

Small scripts behind "What was tried" in [`specs/tunnel-desk.md`](../../specs/tunnel-desk.md). They are sketches to learn
from, not the desk, which is `salmon-desk`: no gateway's route, no limits, no lock, and an address that leads nowhere. Outside the repository's
builds.

| File | What it is |
|---|---|
| `helper.sh` | points 1 and 2: nginx as the helper, in the network of a session's container, and the removal of that container under it |
| `nginx.conf` | the helper's configuration: a unix socket to one port of the session's loopback |
| `try-agents-exe.py` | points 3 and 4: a real `agents-exe serve`, a stand-in for the LLM, real containers |
| `show` | the service tool that runs on the machine, as an agent would get it. As `show_now`, its lines are mailed at once |
| `box` | the agent's shell inside its container |

They need rootless Podman, Python 3 and curl, and the two images already pulled; nothing listens outside `127.0.0.1` and unix
sockets, and no LLM is asked. Everything they make is named `PREFIX-*` and removed at the end.

```sh
export WORK=$HOME/desk-try PREFIX=desk-try NGINX_IMAGE=docker.io/library/nginx:1.31.9-alpine

SESSION_IMAGE=docker.io/library/python:3.13-alpine ROUNDS=5 ./helper.sh

# idle time in seconds, rounds. About a minute per round with 10, eleven with 300.
AGENTS_EXE=/path/to/agents-exe SESSION_IMAGE=docker.io/library/python:3.13-alpine ./try-agents-exe.py 10 3
```

`try-agents-exe.py` ends with "all as wanted", which includes what is *not* as one would wish: the address does not
reach a model that answers right after `show`. `$WORK/llm.jsonl` has each request the stand-in got, whole.

Two details to copy with care:

- `podman` is a wrapper here. It only puts the prefix in front of the names that agents-exe chooses.
- The program runs with a `HOME` of its own, because agents-exe writes a template of its settings in an empty one.
