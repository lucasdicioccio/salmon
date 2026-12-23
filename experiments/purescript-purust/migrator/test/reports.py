#!/usr/bin/env python3
"""usage: reports.py HASKELL-OUT PORT-OUT

Compare the reports `scenario.sh` left: what was skipped, tried, done, failed
or blocked, by kind and description, in order. The Haskell binary prints its
reports with `show`; the lines of the nodes' own reports are left out."""
import glob, os, re, sys

NODE = re.compile(r'(Skip|Eval|Done|Blocked|Failed|Conflicting)\b.*?\(?Act \{shorthand = "([^"]*)", extension = \[ n?\d+ : (.*?) \]\}')

def haskell(path):
    text = open(path).read()
    return [(v.lower(), s, h.replace('\\"', '"')) for v, s, h in NODE.findall(text)]

def port(path):
    rows = [l.split("\t") for l in open(path).read().splitlines() if "\t" in l]
    return [tuple(r) for r in rows]

same = True
for path in sorted(glob.glob(os.path.join(sys.argv[1], "*.report"))):
    name = os.path.basename(path)
    a, b = haskell(path), port(os.path.join(sys.argv[2], name))
    verdict = "same order" if a == b else "same set" if sorted(a) == sorted(b) else "DIFFERENT"
    same &= verdict != "DIFFERENT"
    print(f"{name}\t{len(a)}\t{len(b)}\t{verdict}")
    if a != b:
        for x in sorted(set(a) ^ set(b))[:12]:
            print("   ", "haskell" if x in a else "port", x)
sys.exit(not same)
