#!/usr/bin/env python3
"""usage: graphs.py HASKELL-DAG PORT-TREE

Compare the graphs the two binaries would walk: `salmon-migrator run dag` (dot)
and the port's `run tree`, by node kind, as multisets of nodes and edges.
`dag` hangs one
`remote-call-details` node on the root, for drawing only: it is left out."""
import re, sys
from collections import Counter

dot = open(sys.argv[1]).read()
names = dict(re.findall(r'(n?\d+)\[.*?label="([^"]*)"', dot))
DRAWN = "remote-call-details"
edges = Counter((names[a], names[b]) for a, b in re.findall(r'(n?\d+)\s*->\s*(n?\d+)', dot) if names[a] != DRAWN)
nodes = Counter(l for l in names.values() if l != DRAWN)

rows = [l.split("\t") for l in open(sys.argv[2]).read().splitlines()]
kind = lambda s: s.split(" ")[0]
pnodes = Counter(kind(r[1]) for r in rows if r[0] == "node")
pedges = Counter((kind(r[1]), kind(r[2])) for r in rows if r[0] == "edge")
flipped = Counter({(b, a): n for (a, b), n in pedges.items()})

print("nodes", sum(nodes.values()), sum(pnodes.values()), "same" if nodes == pnodes else (nodes - pnodes, pnodes - nodes))
print("edges", sum(edges.values()), sum(pedges.values()), "same" if edges in (pedges, flipped) else (edges - pedges, pedges - edges))
