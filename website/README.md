# The salmon website

A [Kitchen-Sink](https://kitchensink-tech.github.io/) site, the same shape as
[tramaj's](https://github.com/lucasdicioccio/tramaj/tree/main/website). A
page is a `.cmark` file split into *sections* (content, metadata, CSS);
Kitchen-Sink assembles them into a static site.

- `src/` — the source: `kitchen-sink.json` (site config), the hand-written
  pages (`index.cmark`, `getting-started.cmark`, the hubs `docs.cmark`,
  `howtos.cmark`, `builtins.cmark` (the Reference index) and `log.cmark`, the
  log articles `log-*.cmark`, `llms.txt`),
  the layout pages (`topics`, `hashtags`, `glossary`) and the CSS/JS they
  reference, plus committed illustration sources: `*.dot` files (rendered by
  Kitchen-Sink via `dot` to `/gen/images/<name>.dot.png`, referenced from a
  page as `![caption](/gen/images/<name>.dot.png)`) and `=generator:cmd.json`
  sections inside a page (`{"cmd","args","target"}`, run at produce/serve
  time, published under `/gen/out/<page>__<target>` — for mechanical output,
  like the getting-started page's `run tree` listing, that must not be
  pasted by hand). **Requires `graphviz`** (the `dot` binary) to produce or
  serve any page with a `.dot` illustration.
- `scripts/` — `sync-repo-docs.sh` regenerates the mirrored pages
  (`docs-*.cmark` from `resources/`, `specs-*.cmark` and `specs.cmark` from
  `specs/`); `mirror.py` and `md_tables_to_html.py` are what it runs.
  `reference.py` generates the reference pages (`reference-builtins`,
  `reference-recipes`, `reference-binaries`) from the module sources and
  cabal files, and the maturity matrix (`maturity.cmark`) from a static scan
  of the test suites; its header says how a test gets its layer. Those
  outputs are gitignored:
  the repository's markdown is the source of truth, the site is a view of it.
  `build-site.sh` runs the sync and then `kitchen-sink produce` into `docs/`.
- `../docs/` — the produced site, tracked: GitHub Pages serves it from
  `master`, the way tramaj's is served (its guides moved to `resources/` to
  free the name).
- `www/` — the dev server's output directory (gitignored).

## How the site is organised

The sidebar groups, in order, come from each page's `group` and `order`
(`build-info.json`): **Start here** (under 100), **Articles** (1xx), **How-tos**
(2xx), **Reference** (3xx), **Builtin node cards** (4xx), **Log** (5xx),
**Developer notes** (7xx), **Design specs** (8xx). A guide under `resources/`
gets its place from `guide_place` in `sync-repo-docs.sh`: a new guide lands in
Articles until it is given one. Log articles are written for the site, in
`src/log-*.cmark`, topic `log` (so they also have a feed, `topics/log.atom`).

## Regenerate and preview

```sh
./website/scripts/sync-repo-docs.sh
mkdir -p website/www/gen/out website/www/gen/images   # Kitchen-Sink doesn't create these itself
kitchen-sink serve --srcDir website/src --outDir website/www --servMode DEV --httpPort 7655
```

Then open http://localhost:7655/. The dev server rebuilds on file changes
under `src/`; re-run the sync script after editing anything under
`resources/`, `specs/` or the README. The `mkdir` only matters for pages
using a `.dot` illustration or a `=generator:cmd.json` section — without it,
those specific pages 404 while everything else still serves.

To produce what GitHub Pages serves, and commit it:

```sh
./website/scripts/build-site.sh          # -> docs/
git add docs
```

`kitchen-sink.json`'s `basePath` is `/salmon`, so every absolute `/x.html`
link and every CSS import (through `$ctx.pathPrefix`) resolves under
`https://lucasdicioccio.github.io/salmon/`.

## Learn more

- [Features](https://kitchensink-tech.github.io/features.html) — what
  Kitchen-Sink can do.
- [Sections](https://kitchensink-tech.github.io/sections.html) — the
  section format used inside each `.cmark` file.
