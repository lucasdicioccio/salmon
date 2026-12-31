#!/usr/bin/env bash
# Regenerates the mirrored pages of website/src from the repository:
#
#   resources/<name>.md -> website/src/docs-<name>.cmark
#   resources/builtins/<slug>.md -> website/src/builtin-<slug>.cmark (README.md -> builtin-index.cmark)
#   specs/<name>.md     -> website/src/specs-<name>.cmark
#   the source tree     -> website/src/reference-{builtins,recipes,binaries}.cmark (reference.py)
#   the test suites     -> website/src/maturity.cmark  (reference.py)
#   the specs' Status:  -> website/src/specs.cmark      (one line per spec)
#
# so the site never needs hand-copying when a doc changes. Everything this
# writes is mechanical output, not a source of truth — gitignored (see
# .gitignore) and regenerated fresh each run, including the "generated" date.
# build-site.sh runs this and then produces the site.
set -euo pipefail
cd "$(dirname "$0")/../.."  # repo root

OUT=website/src
MIRROR="python3 website/scripts/mirror.py"
GITHUB="https://github.com/lucasdicioccio/salmon/blob/master"
DATE="$(date -u +%Y-%m-%dT%H:%M:%SZ)"
export SALMON_SITE_DATE="$DATE"

title_of() { sed -n '1s/^# //p' "$1"; }

# the sentence after "# Title": the first non-empty paragraph, joined
summary_of() {
  awk 'NR>1 && NF {print; next} NR>1 && !NF && seen {exit} {if (NR>1 && NF) seen=1}' "$1" \
    | tr '\n' ' ' | sed -e 's/  */ /g' -e 's/ $//' | cut -c1-240
}

# where a guide sits on the site: "group order" (sidebar group, position).
# The groups, in sidebar order: Start here (<100), Articles (1xx), How-tos
# (2xx), Reference (3xx), Builtin node cards (4xx), Log (5xx, hand-written
# log-*.cmark), Developer notes (7xx), Design specs (8xx).
guide_place() {
  case "$1" in
    salmon-core) echo "Articles 110" ;;
    serve-supervision) echo "Articles 120" ;;
    postgres-pair) echo "Articles 130" ;;
    patroni) echo "Articles 135" ;;
    comparison) echo "Articles 140" ;;
    salmon-ops-patterns) echo "Articles 150" ;;
    howto-ops) echo "How-tos 210" ;;
    tunnel-first-try) echo "How-tos 230" ;;
    init-cpp-service) echo "How-tos 235" ;;
    gcp-toy-validation) echo "How-tos 240" ;;
    gcp-real-tests) echo "How-tos 245" ;;
    scaleway) echo "How-tos 250" ;;
    salmon-apps) echo "Reference 335" ;;
    graph-profiles) echo "Developer_notes 720" ;;
    remote-build) echo "Developer_notes 730" ;;
    module-notes) echo "Developer_notes 710" ;;
    *) echo "Articles 199" ;;
  esac
}

# resources/: the guides
for src in resources/*.md; do
  name="$(basename "$src" .md)"
  read -r group order <<<"$(guide_place "$name")"
  $MIRROR --kind docs --source "$src" --title "$(title_of "$src")" --topic docs \
    --keywords "guide, documentation" --group "${group//_/ }" --order "$order" --summary "$(summary_of "$src")" \
    --github "$GITHUB/$src" --date "$DATE" > "$OUT/docs-$name.cmark"
done

# resources/builtins/: one page per builtin node, each linked from its web UI
# card (Salmon.Builtin.Cards.docsLink). The README is the group's index.
rm -f "$OUT"/builtin-*.cmark
for src in resources/builtins/*.md; do
  name="$(basename "$src" .md)"
  if [ "$name" = README ]; then
    page=index order=400
  else
    page="$name" order=410
  fi
  $MIRROR --kind docs --source "$src" --title "$(title_of "$src")" --topic reference \
    --keywords "builtins, nodes" --group "Builtin node cards" --order "$order" --summary "$(summary_of "$src")" \
    --github "$GITHUB/$src" --date "$DATE" > "$OUT/builtin-$page.cmark"
done

# specs/: the design sketches, each headed by a Status: line
for src in specs/*.md; do
  name="$(basename "$src" .md)"
  status="$(grep -m1 -i '^status:' "$src" | sed 's/^[Ss]tatus: *//' | cut -c1-240)"
  $MIRROR --kind specs --source "$src" --title "$(title_of "$src")" --topic specs \
    --keywords "spec, design" --group "Design specs" --order 810 --summary "Status: $status" \
    --github "$GITHUB/$src" --date "$DATE" > "$OUT/specs-$name.cmark"
done

# the reference pages and the maturity matrix, generated from the source
# tree and the test suites (reference.py says how)
for page in builtins recipes binaries; do
  python3 website/scripts/reference.py "$page" > "$OUT/reference-$page.cmark"
done
python3 website/scripts/reference.py maturity > "$OUT/maturity.cmark"

# the specs index: title, status, link, one entry per spec
{
  cat <<EOF
=base:build-info.json
{"layout":"documentation"
,"publicationStatus":"Public"
,"group":"Design specs"
,"order":800
}

=base:preamble.json
{"author": "Lucas DiCioccio"
,"date": "$DATE"
,"title": "Specs"
}

=base:topic.json
{"topics":["specs"]
,"keywords":["design", "roadmap", "status"]
}

=base:social.json
{"twitter": "lucasdicioccio"
,"linkedin": "lucasdicioccio"
,"github": "lucasdicioccio"
,"mastodon": "https://fosstodon.org/@lucasdicioccio"
}

=base:summary.cmark
The design sketches under specs/, each headed by a Status line saying what of it has shipped.

=base:main-content.cmark

# Specs

The \`specs/\` directory holds design sketches: opinionated documents to react
to, some of which then got built. Each starts with a **Status** line saying
what of it has shipped, which is reproduced here. These pages are generated
from the [salmon repository]($GITHUB/../tree/master/specs) — the repository
is the canonical source, and may be ahead of what is published here.

EOF
  for src in specs/*.md; do
    name="$(basename "$src" .md)"
    status="$(grep -m1 -i '^status:' "$src" | sed 's/^[Ss]tatus: *//')"
    printf -- '- [**%s**](/specs-%s.html) — *Status:* %s\n' "$(title_of "$src")" "$name" "$status"
  done
  cat <<'EOF'

=base:main-css.tramaj-json
{ "format": "css"
, "contents":
  [ ""
  , "@import \"`$ctx.pathPrefix`/css/dev.css\";"
  , "@import \"`$ctx.pathPrefix`/css/colors.css\";"
  , "@import \"`$ctx.pathPrefix`/css/article.css\";"
  , "@import \"`$ctx.pathPrefix`/css/navigation.css\";"
  , "@import \"`$ctx.pathPrefix`/css/documentation.css\";"
  ]
}
EOF
} > "$OUT/specs.cmark"

echo "synced $(ls $OUT/docs-*.cmark | wc -l) docs, $(ls $OUT/builtin-*.cmark | wc -l) builtin pages, $(ls $OUT/specs-*.cmark | wc -l) specs, 3 reference pages, maturity.cmark, specs.cmark"
