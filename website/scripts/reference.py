#!/usr/bin/env python3
"""Generates the website's reference pages from the source tree, so they
cannot drift from it:

    reference.py builtins  > website/src/reference-builtins.cmark
    reference.py recipes   > website/src/reference-recipes.cmark
    reference.py binaries  > website/src/reference-binaries.cmark
    reference.py maturity  > website/src/maturity.cmark
    reference.py check                 # exit 1 if the scan finds nothing

Run from the repository root (sync-repo-docs.sh does). Inputs, all tracked:

- the modules: every .hs under salmon-ops/src/Salmon/Builtin/Nodes/ (the
  builtins), salmon-ops-recipes/src/SreBox/ (the recipes) and
  salmon-ops-recipes-experimental/src/ (both, experimental); a module's
  summary is the first paragraph of its Haddock header, else its line in the
  README's tables;
- the binaries: every `executable` stanza of every package's .cabal file, the
  release workflow (which ones are published), resources/salmon-apps.md;
- the test suites: every spec module a test-suite Main imports, scanned for
  which layer each test case reaches (below);
- resources/module-notes.md, read only to *lower* a claim: a test the notes
  say was written and never run is shown as such. Nothing in the notes can
  raise a claim.

How a test case gets its layer (a static scan, not a test run): a case is a
`testCase`/`testProperty` in a spec module. Its expression, and every
top-level definition it reaches in the test sources, is searched for the
harness's markers: qemu (Layer 3: `withVm`, ...), podman or user-scope
systemd (Layer 2: `withContainer`, `requireExecutable "podman"`,
`systemctl --user`, ...), real IO in a scratch place (Layer 1: `runUp`,
`withTempDir`, ...). A case with none is Layer 0. A module is exercised by a
case if the case (or what it reaches) names something the spec imported from
that module.
"""
import os
import re
import sys
from collections import defaultdict

GITHUB = "https://github.com/lucasdicioccio/salmon/blob/master"

PACKAGES = [
    # (package, source root, module prefix filter, kind)
    ("salmon-ops", "salmon-ops/src", "Salmon.Builtin.Nodes.", "builtin"),
    ("salmon-ops-recipes", "salmon-ops-recipes/src", "SreBox.", "recipe"),
    ("salmon-ops-recipes-experimental", "salmon-ops-recipes-experimental/src", "Salmon.Builtin.Nodes.", "builtin"),
    ("salmon-ops-recipes-experimental", "salmon-ops-recipes-experimental/src", "SreBox.", "recipe"),
]

TEST_SUITES = [
    ("salmon-ops-recipes", "salmon-ops-recipes/test"),
    ("salmon-apps", "salmon-apps/test"),
    ("salmon-ops-recipes-experimental", "salmon-ops-recipes-experimental/test"),
]

# ---------------------------------------------------------------- modules


def module_name(root, path):
    return os.path.relpath(path, root)[:-3].replace(os.sep, ".")


def haddock_header(text):
    """The module's Haddock header (before `module`), as plain lines."""
    head = text.split("\nmodule ", 1)[0]
    m = re.search(r"\{-\s*\|(.*?)-\}", head, re.S)
    if m:
        return m.group(1)
    lines = [l for l in head.split("\n") if l.startswith("--")]
    out, on = [], False
    for l in lines:
        if l.startswith("-- |"):
            on = True
            out.append(l[4:])
        elif on:
            out.append(l[2:].lstrip(" ") if l.startswith("-- ") else l[2:])
    return "\n".join(out)


def first_paragraph(text):
    paras = [p.strip() for p in re.split(r"\n\s*\n", text.strip()) if p.strip()]
    return " ".join(paras[0].split()) if paras else ""


def haddock_to_md(s):
    s = s.replace("\\/", "/")
    s = re.sub(r"@([^@]+)@", r"`\1`", s)
    s = re.sub(r'"([A-Z][A-Za-z0-9_]*(?:\.[A-Z][A-Za-z0-9_]*)+)"', r"`\1`", s)
    s = re.sub(r"(?<![\w`])'([A-Za-z_][\w.']*?)'(?=s\b)", r"`\1`", s)
    s = re.sub(r"(?<![\w`])'([A-Za-z_][\w.']*?)'(?![\w])", r"`\1`", s)
    s = re.sub(r"__([^_][^_]*?)__", r"**\1**", s)
    s = re.sub(r"(?<![\w/<`])/([^/\s][^/]*?)/(?![\w>])", r"*\1*", s)
    s = re.sub(r"(?<![\w`&])#(\d+)\b", r"&#35;\1", s)
    s = s.replace("|", "&#124;")
    return s


def shorten(s, limit=420):
    if len(s) <= limit:
        return s
    # cut at the last sentence end before the limit, outside a code span
    cut = None
    for m in re.finditer(r"[.;:](\s)", s[:limit]):
        if s[: m.start()].count("`") % 2 == 0:
            cut = m.start() + 1
    if cut and cut > 80:
        return s[:cut].rstrip(":;") + (" …" if s[cut - 1] in ";:" else "")
    return s[:limit].rsplit(" ", 1)[0] + " …"


def readme_lines():
    """`Module` -> description, from the README's Builtin nodes and Recipes tables."""
    out = {}
    try:
        text = open("README.md").read()
    except OSError:
        return out
    for line in text.split("\n"):
        m = re.match(r"^\|\s*(`[^|]+`)\s*\|\s*(.+?)\s*\|\s*$", line)
        if not m:
            continue
        for name in re.findall(r"`([A-Za-z.*]+)`", m.group(1)):
            out.setdefault(name, m.group(2))
    return out


def inventory():
    """[(kind, package, module, path, summary)] for every builtin and recipe module."""
    readme = readme_lines()
    seen, mods = set(), []
    for pkg, root, prefix, kind in PACKAGES:
        for dirpath, _, files in os.walk(root):
            for f in sorted(files):
                if not f.endswith(".hs"):
                    continue
                path = os.path.join(dirpath, f)
                mod = module_name(root, path)
                if not mod.startswith(prefix) or mod in seen:
                    continue
                seen.add(mod)
                text = open(path).read()
                summary = first_paragraph(haddock_header(text))
                short = mod[len("Salmon.Builtin.Nodes."):] if mod.startswith("Salmon.Builtin.Nodes.") else mod[len("SreBox."):]
                if summary:
                    summary = haddock_to_md(summary)
                else:
                    summary = readme.get(short, "")
                mods.append((kind, pkg, mod, path, short, summary))
    mods.sort(key=lambda m: (m[0], m[1] != "salmon-ops" and m[1] != "salmon-ops-recipes", m[2].lower()))
    return mods


# ---------------------------------------------------------------- tests

L3_MARKERS = r"\b(withVm|withVmAt|withVmsSharingRootAt|sshToVm|scpToVm|ensureTestBridge|waitForSsh|vmTierOptedIn|detachFromBridge|reattachToBridge)\b"
L2_MARKERS = (
    r"\b(podmanTrack|withContainer|withContainerPorts|podmanExec_|podmanExecCapture|withShimmedPath)\b"
    r'|"podman"|"systemd-run"|"systemctl"[^\n]*"--user"|"--user"[^\n]*"systemctl"'
)
L1_MARKERS = (
    r"\b(runUp|runUpCapturing|runDown|runDownCapturing|withTempDir|withSocketDir|upTree|downTree"
    r"|withSystemTempDirectory|withTempDirectory|readProcess|readProcessWithExitCode|createProcess|requireExecutable)\b"
)
HARNESS_FILES = {"Harness.hs"}

IDENT = re.compile(r"(?<![\w'.])([a-z_][\w']*)")
QUAL = re.compile(r"\b([A-Z][\w']*(?:\.[A-Z][\w']*)*)\.[a-zA-Z_]")


def strip_comments(text):
    text = re.sub(r"\{-.*?-\}", lambda m: "\n" * m.group(0).count("\n"), text, flags=re.S)
    return re.sub(r"--(?![>!#$%&*+./<=?@\\^|~:]).*", "", text)


def parse_imports(text):
    """[(module, alias or None, [names] or None)]"""
    out = []
    for m in re.finditer(r"^import\s+(qualified\s+)?([A-Z][\w.]*)(\s+qualified)?\s*(as\s+([A-Z][\w.]*))?\s*(hiding\s*)?(\((?:[^()]|\([^()]*\))*\))?",
                         text, re.M):
        qualified = bool(m.group(1) or m.group(3))
        mod, alias, hiding, lst = m.group(2), m.group(5), m.group(6), m.group(7)
        names = None
        if lst and not hiding:
            names = re.findall(r"[A-Za-z_][\w']*", re.sub(r"\([^()]*\)", "", lst[1:-1]))
        out.append((mod, alias or (mod if qualified else None), names, qualified))
    return out


def top_level_decls(text):
    """name -> body text (all clauses and the signature), for column-0 definitions."""
    decls = defaultdict(str)
    cur = None
    for line in text.split("\n"):
        if line and not line[0].isspace():
            m = re.match(r"^([a-z_][\w']*)\b", line)
            cur = m.group(1) if m and not line.startswith(("import", "module")) else None
        if cur:
            decls[cur] += line + "\n"
    return decls


def layer_of_text(s):
    """the layers a piece of test code reaches: Layer 2 and 3 both when it
    reaches both (a scenario written for a container and for a guest), else
    the one it reaches; {0} when it reaches no harness at all"""
    deep = {l for l, pat in ((3, L3_MARKERS), (2, L2_MARKERS)) if re.search(pat, s)}
    if deep:
        return deep
    if re.search(L1_MARKERS, s):
        return {1}
    return {0}


def merge_layers(a, b):
    deep = {l for l in a | b if l >= 2}
    return deep or {max(a | b)}


def suite_specs(test_root):
    main = os.path.join(test_root, "Main.hs")
    if not os.path.exists(main):
        return []
    mods = re.findall(r"^import\s+(?:qualified\s+)?(Test\.[\w.]+)", open(main).read(), re.M)
    return sorted(set(mods))


def scan_tests(inventory_mods):
    """{module: {layer: set(spec)}} and {spec: path}."""
    known = set(inventory_mods)
    # every helper definition across the test sources (but the harness's own,
    # whose names are the markers)
    files = {}
    for _, root in TEST_SUITES:
        tdir = os.path.join(root, "Test")
        if not os.path.isdir(tdir):
            continue
        for dirpath, _, fs in os.walk(tdir):
            for f in fs:
                if f.endswith(".hs"):
                    files[os.path.join(dirpath, f)] = strip_comments(open(os.path.join(dirpath, f)).read())

    per_file = {}
    for path, text in files.items():
        imports = parse_imports(text)
        decls = {} if os.path.basename(path) in HARNESS_FILES else top_level_decls(text)
        per_file[path] = (imports, decls)

    def modules_named(text, imports):
        hit = set()
        quals = set(QUAL.findall(text))
        idents = set(re.findall(r"[A-Za-z_][\w']*", text))
        for mod, alias, names, qualified in imports:
            if mod not in known:
                continue
            if alias and alias in quals:
                hit.add(mod)
            elif not qualified:
                if names is None or any(n in idents for n in names):
                    hit.add(mod)
        return hit

    # resolve every definition of a file (and the shared helper modules) to a
    # layer and a set of modules, to a fixpoint
    shared = {}
    for path, (imports, decls) in per_file.items():
        if not os.path.basename(path).endswith("Spec.hs"):
            for name, body in decls.items():
                shared.setdefault(name, (path, body))

    memo = {}

    def resolve(path, name, stack):
        key = (path, name)
        if key in memo:
            return memo[key]
        if key in stack:
            return ({0}, set())
        imports, decls = per_file[path]
        body = decls.get(name)
        if body is None:
            if name in shared and shared[name][0] != path:
                return resolve(shared[name][0], name, stack)
            return ({0}, set())
        stack = stack | {key}
        layer, mods = expr_info(path, body, stack, own=name)
        memo[key] = (layer, mods)
        return memo[key]

    def expr_info(path, text, stack, own=None):
        imports, decls = per_file[path]
        layer = layer_of_text(text)
        mods = modules_named(text, imports)
        for ident in set(IDENT.findall(text)):
            if ident == own:
                continue
            if ident in decls or ident in shared:
                l, ms = resolve(path, ident, stack)
                layer = merge_layers(layer, l)
                mods |= ms
        return layer, mods

    result = defaultdict(lambda: defaultdict(set))
    spec_paths, spec_cases = {}, defaultdict(lambda: defaultdict(int))
    for _, root in TEST_SUITES:
        for spec in suite_specs(root):
            path = os.path.join(root, *spec.split(".")) + ".hs"
            if path not in per_file:
                continue
            spec_paths[spec] = path
            text = files[path]
            # a case: from `testCase "..."`/`testProperty "..."` to the next case or group
            starts = [m for m in re.finditer(r"\b(testCase|testProperty|testCaseSteps|testCaseInfo)\s+(\"(?:[^\"\\]|\\.)*\"|\(?[^\s]+)", text)]
            for i, m in enumerate(starts):
                end = starts[i + 1].start() if i + 1 < len(starts) else len(text)
                chunk = text[m.end():end]
                chunk = re.split(r"\btestGroup\b|^\S", chunk, maxsplit=1, flags=re.M)[0]
                layers, mods = expr_info(path, chunk, frozenset())
                spec_cases[spec][max(layers)] += 1
                for layer in layers:
                    for mod in mods:
                        result[mod][layer].add(spec)
    return result, spec_paths, spec_cases


def notes_never_run():
    """{(spec, layer)} the notes say were written and never run. Read to
    lower a claim only."""
    never = set()
    try:
        lines = open("resources/module-notes.md").read().split("\n")
    except OSError:
        return never
    spec_re = re.compile(r"Test[./]([A-Z]\w*Spec)")
    last_spec, last_spec_at = None, -100
    for i, line in enumerate(lines):
        if line.startswith("#"):
            last_spec = None
        for m in spec_re.finditer(line):
            last_spec, last_spec_at = "Test." + m.group(1), i
        low = line.lower()
        lm = re.search(r"layer ([0-3])[^.]*?(written,? (and has )?never (been )?run|never run)", low)
        direct = re.search(r"\(`?test\.(\w+spec)`?\) is written and has never run", low)
        if direct:
            never.add(("Test." + next(s for s in spec_re.findall(line)), 3))
        elif lm and last_spec and i - last_spec_at <= 40:
            never.add((last_spec, int(lm.group(1))))
    return never


# ---------------------------------------------------------------- pages

CSS = '''=base:main-css.tramaj-json
{ "format": "css"
, "contents":
  [ ""
  , "@import \\"`$ctx.pathPrefix`/css/dev.css\\";"
  , "@import \\"`$ctx.pathPrefix`/css/colors.css\\";"
  , "@import \\"`$ctx.pathPrefix`/css/article.css\\";"
  , "@import \\"`$ctx.pathPrefix`/css/navigation.css\\";"
  , "@import \\"`$ctx.pathPrefix`/css/documentation.css\\";"
  , "@import \\"`$ctx.pathPrefix`/css/reference.css\\";"
  ]
}
'''


def header(title, summary, order, keywords, group="Reference", topic="reference"):
    kw = ", ".join('"%s"' % k for k in keywords)
    date = os.environ.get("SALMON_SITE_DATE", "1970-01-01T00:00:00Z")
    return f'''=base:build-info.json
{{"layout":"documentation"
,"publicationStatus":"Public"
,"group":"{group}"
,"order":{order}
}}

=base:preamble.json
{{"author": "Lucas DiCioccio"
,"date": "{date}"
,"title": "{title}"
}}

=base:topic.json
{{"topics":["{topic}"]
,"keywords":[{kw}]
}}

=base:social.json
{{"twitter": "lucasdicioccio"
,"linkedin": "lucasdicioccio"
,"github": "lucasdicioccio"
,"mastodon": "https://fosstodon.org/@lucasdicioccio"
}}

=base:summary.cmark
{summary}

=base:main-content.cmark

'''


def esc(s):
    return s.replace("&", "&amp;").replace("<", "&lt;").replace(">", "&gt;")


def md_inline(s):
    """the few inline forms the summaries use, as HTML (inside a raw table)"""
    s = esc(s).replace("&amp;#", "&#")
    s = re.sub(r"`([^`]+)`", r"<code>\1</code>", s)
    s = re.sub(r"\*\*([^*]+)\*\*", r"<strong>\1</strong>", s)
    s = re.sub(r"(?<![\w*])\*([^*\s][^*]*)\*(?![\w*])", r"<em>\1</em>", s)
    s = re.sub(r"\[([^\]]+)\]\(([^)\s]+)\)", lambda m: '<a href="%s">%s</a>' % (link(m.group(2)), m.group(1)), s)
    return s


def link(target):
    if re.match(r"^[a-z]+:", target) or target.startswith("/") or target.startswith("#"):
        return target
    m = re.fullmatch(r"resources/([^/]+)\.md(#.*)?", target)
    if m:
        return "/docs-%s.html%s" % (m.group(1), m.group(2) or "")
    m = re.fullmatch(r"specs/([^/]+)\.md(#.*)?", target)
    if m:
        return "/specs-%s.html%s" % (m.group(1), m.group(2) or "")
    return "%s/%s" % (GITHUB, target)


def layers_summary(cov, mod, never):
    """the short maturity cell used by the reference tables"""
    layers = cov.get(mod, {})
    if not layers:
        return "no test"
    top = max(layers)
    word = {0: "Layer 0", 1: "Layer 1", 2: "Layer 2", 3: "Layer 3"}[top]
    if top >= 2 and all((s, top) in never for s in layers[top]):
        word += " (written, never run)"
    return word


def anchor(mod):
    return "m-" + mod.lower().replace(".", "-")


def page_modules(kind):
    mods = [m for m in inventory() if m[0] == kind]
    cov, _, _ = scan_tests([m[2] for m in inventory()])
    never = notes_never_run()
    if kind == "builtin":
        title = "Builtin nodes"
        out = header(title, "Every builtin node module, generated from the source tree: what each covers and the deepest test layer that exercises it.", 210,
                     ["builtins", "nodes", "reference"])
        intro = '''Builtins are the near-atomic nodes: one module per concern, each giving
`Op`s with `up`, `down` and usually a `check`. Recipes ([Recipes](/reference-recipes.html))
compose them. This list is generated from the modules under
`salmon-ops/src/Salmon/Builtin/Nodes/` (and the experimental package's), each
summarised by the first paragraph of its module documentation; it cannot miss a
module. Some builtins also have a one-page card, linked from the serve web UI:
see [Builtin node cards](/builtin-index.html).
'''
    else:
        title = "Recipes"
        out = header(title, "Every recipe module (SreBox), generated from the source tree: what each composes and the deepest test layer that exercises it.", 220,
                     ["recipes", "srebox", "reference"])
        intro = '''Recipes are opinionated compositions of [builtins](/reference-builtins.html),
where the project's own conventions get enforced: a Postgres pair, a WireGuard
mesh, a Cloud Run deploy. This list is generated from the `SreBox.*` modules of
`salmon-ops-recipes` (and of the experimental package, which needs heavier
dependencies and is not in the default build), each summarised by the first
paragraph of its module documentation.
'''
    out += f"# {title}\n\n{intro}\n"
    out += '''The **Tests** column is the deepest test layer that exercises the module in the
test suite (Layer 0 pure, 1 real IO in a scratch directory, 2 podman or
user-scope systemd, 3 qemu). It says a test *exists*, not that it ran on a given
day: see the [maturity matrix](/maturity.html) for the detail and how it is
computed.

'''
    for pkg in sorted({m[1] for m in mods}, key=lambda p: (p != "salmon-ops" and p != "salmon-ops-recipes", p)):
        rows = [m for m in mods if m[1] == pkg]
        exp = " (experimental, not in the default build)" if "experimental" in pkg else ""
        out += f"## `{pkg}`{exp}\n\n<table class=\"reference\">\n<thead><tr><th>Module</th><th>Covers</th><th>Tests</th></tr></thead>\n<tbody>\n"
        for _, _, mod, path, short, summary in rows:
            s = md_inline(shorten(summary)) if summary else "<em>No module documentation yet.</em>"
            tests = layers_summary(cov, mod, never)
            out += (f'<tr id="{anchor(mod)}"><td><a href="{GITHUB}/{path}"><code>{esc(short)}</code></a></td>'
                    f'<td>{s}</td><td><a href="/maturity.html#{anchor(mod)}">{esc(tests)}</a></td></tr>\n')
        out += "</tbody>\n</table>\n\n"
    return out + CSS


def cabal_executables():
    out = []
    for pkgdir in sorted(os.listdir(".")):
        if not os.path.isdir(pkgdir):
            continue
        for f in os.listdir(pkgdir):
            if not f.endswith(".cabal"):
                continue
            text = open(os.path.join(pkgdir, f)).read()
            for m in re.finditer(r"^executable\s+(\S+)\s*\n((?:[ \t]+.*\n|\s*\n)*)", text, re.M):
                body = m.group(2)
                main = re.search(r"main-is:\s*(\S+)", body)
                dirs = re.search(r"hs-source-dirs:\s*(\S+)", body)
                flag = re.search(r"^\s*if\s+!?flag\((\S+)\)", body, re.M)
                out.append((pkgdir, m.group(1), main.group(1) if main else None,
                            dirs.group(1) if dirs else ".", flag.group(1) if flag else None))
    return out


def apps_sections():
    """binary -> first paragraph of its section in resources/salmon-apps.md"""
    out = {}
    try:
        text = open("resources/salmon-apps.md").read()
    except OSError:
        return out
    for m in re.finditer(r"^### (\S+)\s*\n(.*?)(?=^#|\Z)", text, re.M | re.S):
        out[m.group(1)] = first_paragraph(m.group(2))
    return out


def main_description(pkg, src):
    """the main module's Haddock header, else that of the module whose `main`
    it calls (`main = X.main`), looked up in the package's src/"""
    text = open(src).read()
    desc = first_paragraph(haddock_header(text))
    if not desc:
        m = re.search(r"^main\s*=\s*([A-Z][\w.]*)\.main\b", text, re.M)
        if m:
            alias = m.group(1)
            target = alias
            for mod, al, _, _ in parse_imports(text):
                if al == alias or mod == alias:
                    target = mod
            path = os.path.join(pkg, "src", *target.split(".")) + ".hs"
            if os.path.exists(path):
                desc = first_paragraph(haddock_header(open(path).read()))
    return haddock_to_md(desc)


def page_binaries():
    exes = cabal_executables()
    released = set()
    try:
        wf = open(".github/workflows/release.yml").read()
        m = re.search(r"cabal build ([^\n]+)", wf)
        if m:
            released = set(m.group(1).split())
    except OSError:
        pass
    sections = apps_sections()
    readme = readme_lines()
    out = header("Binaries", "Every executable the repository builds, generated from the cabal files: what it is for, which package builds it, and which are released.", 230,
                 ["binaries", "executables", "reference"])
    out += '''# Binaries

Every salmon binary is a small `Main` over a recipe and speaks the same
command line ([Getting started](/getting-started.html)): `config` turns seed
arguments into a JSON directive, `run up|down|tree|dag|serve` reads one. This
list is generated from every `executable` stanza of the repository's cabal
files, so a new binary appears here when it is added. The longer entries (a
command line, a seed, what has been run) are in
[The salmon-apps binaries](/docs-salmon-apps.html).

Prebuilt Linux x86-64 builds of the binaries marked **released** are attached
to each [GitHub release](https://github.com/lucasdicioccio/salmon/releases);
everything else is built from source (`cabal build <name>`).

'''
    groups = [
        ("Applications", lambda e: e[0] == "salmon-apps"),
        ("Experimental", lambda e: e[0] == "salmon-ops-recipes-experimental"),
        ("Test fixtures", lambda e: e[0] not in ("salmon-apps", "salmon-ops-recipes-experimental")),
    ]
    for gname, pred in groups:
        rows = [e for e in exes if pred(e)]
        if not rows:
            continue
        out += f"## {gname}\n\n"
        if gname == "Test fixtures":
            out += ("Built for the test suite (a real binary for a test to run, copy into a\n"
                    "container or a VM, or kill); not meant to be used directly.\n\n")
        if gname == "Experimental":
            out += ("Built only with `--project-file=cabal.perso.project`: heavier or\n"
                    "less stable dependencies, outside the default build.\n\n")
        out += '<table class="reference">\n<thead><tr><th>Binary</th><th>Package</th><th>What it is for</th></tr></thead>\n<tbody>\n'
        for pkg, name, main, srcdir, flag in sorted(rows, key=lambda e: e[1]):
            desc = sections.get(name) or readme.get(name, "")
            src = os.path.normpath(os.path.join(pkg, srcdir, main)) if main else None
            if not desc and src and os.path.exists(src):
                desc = main_description(pkg, src)
            text = md_inline(shorten(desc)) if desc else "<em>Not documented yet.</em>"
            if name in sections:
                text += ' <a href="/docs-salmon-apps.html#%s">More.</a>' % name
            badges = []
            if name in released:
                badges.append("<strong>released</strong>")
            if flag:
                badges.append("flag <code>%s</code>" % esc(flag))
            tag = ("<br>" + ", ".join(badges)) if badges else ""
            code = f'<a href="{GITHUB}/{src}"><code>{esc(name)}</code></a>' if src else f"<code>{esc(name)}</code>"
            out += f"<tr><td>{code}{tag}</td><td><code>{esc(pkg)}</code></td><td>{text}</td></tr>\n"
        out += "</tbody>\n</table>\n\n"
    return out + CSS


GCP_FLAG = ('its tests drive a stand-in <code>gcloud</code>; what met a real project: '
            '<a href="/log-gcp-coverage.html">GCP coverage</a>')


SCALEWAY_FLAG = 'its tests drive a stand-in for the API; run once against Scaleway'


def page_maturity():
    mods = inventory()
    cov, spec_paths, spec_cases = scan_tests([m[2] for m in mods])
    never = notes_never_run()
    total_cases = sum(sum(c.values()) for c in spec_cases.values())
    by_layer = defaultdict(int)
    for c in spec_cases.values():
        for l, n in c.items():
            by_layer[l] += n
    out = header("Maturity matrix", "Which test layers exercise each builtin and recipe, computed from the test suite at build time, with the caveats the module notes record.", 240,
                 ["maturity", "tests", "layers", "reference"])
    out += f'''# Maturity matrix

How far each builtin and recipe has been tested, per test layer. The layers
are the test suite's ([How we test recipes](/log-how-we-test.html) explains
them):

- **Layer 0**: pure, in-process. The graph's shape, rendered files and
  command lines, parsers. Runs on every `cabal test`.
- **Layer 1**: real IO in a scratch directory (a temporary directory, a
  stand-in binary on `PATH`). Runs on every `cabal test`.
- **Layer 2**: a real service in a disposable rootless podman container, or
  under user-scope systemd. Runs where podman is installed; skipped, loudly,
  where it is not.
- **Layer 3**: a whole machine, a qemu guest. Opt-in
  (`SALMON_TEST_VMS=1`) and needs prepared guest images.

**How this page is made.** It is generated when the site is built, by
[`website/scripts/reference.py`]({GITHUB}/website/scripts/reference.py), from
the test sources: each test case of every spec module the suites run is
scanned for the harness functions it reaches (a qemu guest, a podman
container, a scratch directory), and attributed to the builtin and recipe
modules whose functions it names. It is a static scan, not a test result: a
mark says a test at that layer *exists and is in the suite*, not that it
passed on a given day. The module notes are read only to **lower** a claim:
where every test at Layer 2 or 3 for a module is one the notes describe as
written and never run, the mark is hollow. They never raise one. What actually ran, and when, is in the
[module notes](/docs-module-notes.html), module by module.

This scan found {total_cases} test cases in {len(spec_cases)} spec modules:
{by_layer[0]} at Layer 0, {by_layer[1]} at Layer 1, {by_layer[2]} at Layer 2,
{by_layer[3]} at Layer 3. Not covered here: the Rust crates under `rs/`
(`cargo test`) and the drivers and `serve` loop, which are not builtins.

Legend: **●** a test in the suite reaches the module at that layer; **○**
the only tests at that layer are ones the notes say were written and never
run; blank: none. Hover a mark for the spec modules.

'''
    for kind, label in (("builtin", "Builtin nodes"), ("recipe", "Recipes")):
        rows = [m for m in mods if m[0] == kind]
        tested = sum(1 for m in rows if cov.get(m[2]))
        out += f"## {label}\n\n{tested} of {len(rows)} modules are reached by at least one test.\n\n"
        out += ('<table class="reference matrix">\n<thead><tr><th>Module</th><th>L0</th><th>L1</th><th>L2</th><th>L3</th>'
                '<th>Specs</th><th>Notes</th></tr></thead>\n<tbody>\n')
        for _, pkg, mod, path, short, _ in rows:
            layers = cov.get(mod, {})
            cells = []
            for l in range(4):
                specs = sorted(layers.get(l, ()))
                if not specs:
                    cells.append("<td></td>")
                elif l >= 2 and all((s, l) in never for s in specs):
                    cells.append('<td class="never" title="%s">○</td>' % esc(", ".join(specs)))
                else:
                    cells.append('<td class="yes" title="%s">●</td>' % esc(", ".join(specs)))
            allspecs = sorted({s for ss in layers.values() for s in ss})
            shown = allspecs[:4]
            spec_links = ", ".join('<a href="%s/%s">%s</a>' % (GITHUB, spec_paths[s], esc(s[len("Test."):])) for s in shown)
            if len(allspecs) > 4:
                spec_links += " +%d" % (len(allspecs) - 4)
            flags = []
            if short.startswith("Gcp."):
                flags.append(GCP_FLAG)
            if short.startswith("Scaleway."):
                flags.append(SCALEWAY_FLAG)
            for l in (2, 3):
                lspecs = layers.get(l, ())
                if lspecs and all((s, l) in never for s in lspecs):
                    flags.append("notes: its Layer %d test was written, never run" % l)
            if "experimental" in pkg:
                flags.append("experimental package")
            out += (f'<tr id="{anchor(mod)}"><td><a href="{GITHUB}/{path}"><code>{esc(short)}</code></a></td>'
                    + "".join(cells) + f"<td>{spec_links}</td><td>{'; '.join(flags)}</td></tr>\n")
        out += "</tbody>\n</table>\n\n"
    return out + CSS


def main():
    cmd = sys.argv[1] if len(sys.argv) > 1 else ""
    if cmd == "builtins":
        sys.stdout.write(page_modules("builtin"))
    elif cmd == "recipes":
        sys.stdout.write(page_modules("recipe"))
    elif cmd == "binaries":
        sys.stdout.write(page_binaries())
    elif cmd == "maturity":
        sys.stdout.write(page_maturity())
    elif cmd == "check":
        mods = inventory()
        cov, specs, cases = scan_tests([m[2] for m in mods])
        exes = cabal_executables()
        n = sum(sum(c.values()) for c in cases.values())
        print(f"{len(mods)} modules, {len(cov)} reached by tests, {len(specs)} specs, {n} cases, {len(exes)} executables")
        if not mods or not specs or not n or not exes:
            sys.exit(1)
    else:
        sys.stderr.write(__doc__)
        sys.exit(2)


if __name__ == "__main__":
    main()
