"""usage: summary.py DIR: the tables of a comparison, from the .tsv files that
compare.sh left in DIR. Each cell is the median, then the lowest and the
highest run. Exits 1 when a run failed or two programs disagree on a result."""
import collections
import os
import statistics
import sys

COLUMNS = "kind round name shape size coll status fold_us peak_kb maxrss_kb wall_s user_s sys_s load digest".split()


def rows(directory, step):
    path = os.path.join(directory, step + ".tsv")
    if not os.path.exists(path):
        return
    with open(path) as lines:
        for line in lines:
            if not line.startswith("#") and line.strip():
                yield dict(zip(COLUMNS, line.rstrip("\n").split("\t")))


def spread(values, show):
    low, mid, high = min(values), statistics.median(values), max(values)
    return f"{show(mid)} ({show(low)} to {show(high)})" if show(low) != show(high) else show(mid)


def seconds(us):
    s = float(us) / 1e6
    return f"{s * 1000:.0f} ms" if s < 0.1 else f"{s:.2f} s" if s < 10 else f"{s:.1f} s"


def megabytes(kb):  # 10^6 bytes would be 2% more; the studies divide kB by 1024
    return f"{float(kb) / 1024:.0f}"


def base(name):  # round1@1.2.0 is the program round1, through purust 1.2.0
    return name.split("@")[0]


def table(title, by, names, field, show, ratio=None):
    """One column for each program, then the ratio of the medians of ratio[0]
    and ratio[1], one for each purust if there are several."""
    pairs = []
    if ratio:
        tops, bottoms = ([n for n in names if base(n) == r] for r in ratio)
        pairs = [(a, b) for a in tops for b in bottoms if len(tops) == 1 or len(bottoms) == 1]
    print(f"\n### {title}\n")
    print("| shape | size | " + " | ".join(names + [f"{a}/{b}" for a, b in pairs]) + " |")
    print("|" + "---|" * (2 + len(names) + len(pairs)))
    for (shape, size, coll), cells in by.items():
        line = [shape + (f", {int(coll) // 10}% declared twice" if coll != "0" else ""), f"{int(size):,}".replace(",", " ")]
        good = {n: [float(r[field]) for r in cells.get(n, []) if r["status"] == "0"] for n in names}
        for name in names:
            failed = [r["status"] for r in cells.get(name, []) if r["status"] != "0"]
            line.append((spread(good[name], show) if good[name] else "") + (f" ({len(failed)} failed: {', '.join(sorted(set(failed)))})" if failed else ""))
        for a, b in pairs:
            line.append(f"{statistics.median(good[a]) / statistics.median(good[b]):.2f}" if good[a] and good[b] else "")
        print("| " + " | ".join(line) + " |")


def main(directory):
    wrong = 0
    for step in ("facts", "start", "fold", "mem", "conflicts", "dedup", "tree", "limits"):
        path = os.path.join(directory, step + ".tsv")
        if os.path.exists(path):
            with open(path) as lines:
                print("".join(l[2:] for l in lines if l.startswith("#")), end="")
    every = {}
    for step in ("fold", "mem", "conflicts", "dedup", "tree"):
        by = every[step] = collections.OrderedDict()
        for r in rows(directory, step):
            by.setdefault((r["shape"], r["size"], r["coll"]), collections.OrderedDict()).setdefault(r["name"], []).append(r)
            if r["status"] != "0":
                wrong += 1
                print("FAILED", r)
        for config, cells in by.items():
            digests = {r["digest"] for runs in cells.values() for r in runs if r["status"] == "0"}
            if len(digests) != 1:
                wrong += 1
                print("DIFFERENT RESULTS", step, config, digests)
        if by:
            loads = [float(r["load"]) for r in rows(directory, step)]
            counts = {len(runs) for cells in by.values() for runs in cells.values()}
            print(f"\n{step}: {sorted(counts)} runs each, load average before a run {min(loads)} to {max(loads)}, median {statistics.median(loads)}")

    start = collections.OrderedDict()
    for r in rows(directory, "start"):
        start.setdefault(r["name"], []).append(r)
    if start:
        print("\n### Start: ms per run, over 300 runs, and peak MB\n\n| program | ms | MB |\n|---|---|---|")
        for name, runs in start.items():
            print(f"| {name} | {spread([float(r['fold_us']) / 1000 for r in runs], lambda v: f'{v:.2f}')} | {spread([float(r['maxrss_kb']) / 1024 for r in runs], lambda v: f'{v:.1f}')} |")

    names = lambda by: list(dict.fromkeys(n for cells in by.values() for n in cells))
    order = lambda by, wanted: sorted((n for n in names(by) if base(n) in wanted), key=lambda n: (wanted.index(base(n)), n))
    if every["fold"]:
        by = every["fold"]
        cols = order(by, ["haskell", "round1", "compact"])
        table("`fold`: fold time", by, cols, "fold_us", seconds, ("haskell", "round1"))
        table("`fold`: the whole run, s", by, cols, "wall_s", lambda v: f"{v:.1f}")
        table("`fold`: peak resident set of the whole run, MB", by, cols, "maxrss_kb", megabytes, ("round1", "haskell"))
    if every["mem"]:
        by = every["mem"]
        cols = order(by, ["haskell", "haskell-c", "haskell-A64m", "round1", "round1-refs", "compact-lazy", "compact"])
        table("`mem`: peak resident set when the fold is done, MB", by, cols, "peak_kb", megabytes, ("haskell", "compact"))
        table("`mem`: fold time", by, cols, "fold_us", seconds, ("haskell", "compact"))
    if every["conflicts"]:
        by = every["conflicts"]
        cols = order(by, ["haskell", "round1", "first"])
        table("`conflicts`: fold time, with the workaround for `List`'s bind (round1) and as first written (first)", by, cols, "fold_us", seconds, ("haskell", "first"))
    if every["dedup"]:
        by = every["dedup"]
        table("`dedup`: ms to drop the duplicates of so many records, once", by, order(by, ["haskell-nub", "haskell-set", "nub", "set"]), "fold_us", lambda us: f"{us / 1000:.2f}")
    if every["tree"]:
        by = every["tree"]
        table("`tree`: the migrator's `run tree`, the whole process, with the workaround for `Array.nub` (mig) and as first written (mig-first), and without `--single-threaded` (-auto)", by, order(by, ["mig", "mig-first", "mig-auto", "mig-first-auto"]), "fold_us", seconds)
    limits = list(rows(directory, "limits"))
    if limits:
        print("\n### Limits\n\n| program | graph | runs: exit | fold | whole run | peak MB |\n|---|---|---|---|---|---|")
        groups = collections.OrderedDict()
        for r in limits:
            groups.setdefault((r["name"], r["shape"], r["size"]), []).append(r)
        for (name, shape, size), runs in groups.items():
            exits = ", ".join(f"{n}: {s}" for s, n in collections.Counter(r["status"] for r in runs).items())
            folds = [float(r["fold_us"]) for r in runs if r["fold_us"] != "-"]
            print(f"| {name} | {shape} {size} | {exits} | {spread(folds, seconds) if folds else ''} | {spread([float(r['wall_s']) for r in runs], lambda v: f'{v:.1f} s')} | {spread([float(r['maxrss_kb']) for r in runs], megabytes)} |")
    return 1 if wrong else 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1]))
