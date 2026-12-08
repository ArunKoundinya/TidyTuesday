#!/usr/bin/env bash
# Build the whole site into _site, one page at a time.
#
#     scripts/build.sh
#
# Why not `quarto render`? It renders everything in one go and stops at the first
# page that fails (the Diwali dashboard needs R packages such as sf, gganimate and
# av), leaving _site half-empty. This script instead:
#   1. renders every page on its own;
#   2. if a page fails, puts back its published copy from the gh-pages branch
#      (and the site_libs files it needs), so nothing goes missing;
#   3. renders the home page last, so its listings and RSS feed see every page;
#   4. undoes images that rendering redraws (e.g. the word clouds), but only ones
#      that had no uncommitted changes before the build;
#   5. checks every page for missing files;
#   6. updates the table of analyses in README.md (scripts/update_readme.py).
# Then publish with:
#     quarto publish gh-pages --no-render --no-prompt --no-browser
set -uo pipefail
cd "$(dirname "$0")/.."

[ -x .venv/bin/python ] && export QUARTO_PYTHON="$PWD/.venv/bin/python"

render() {   # render one file quietly; succeed only if Quarto says it wrote the output
  quarto render "$1" 2>&1 | sed 's/\x1b\[[0-9;]*m//g' > "$log"
  grep -q "^Output created" "$log"
}

restore_from_published() {   # copy a page's published folder (and any missing site_libs) back into _site
  local dir=$1
  git ls-tree --name-only -r origin/gh-pages -- "$dir/" site_libs images | while read -r f; do
    [ -e "_site/$f" ] && continue
    mkdir -p "_site/$(dirname "$f")"
    git show "origin/gh-pages:$f" > "_site/$f"
  done
}

log=$(mktemp)
trap 'rm -f "$log"' EXIT
before=$(git diff --name-only)                     # files already changed by you: never touched
git fetch -q origin gh-pages || echo "warning: couldn't fetch gh-pages; failed pages can't be restored"
rm -rf _site

ok=0; restored=()
pages=( $(ls tidy-analysis/*/*.qmd | grep -v '/_') about.qmd gallery.qmd confirm.qmd unsubscribe.qmd )
for f in "${pages[@]}"; do
  if render "$f"; then
    echo "ok        $f"; ok=$((ok + 1))
  else
    dir=$(dirname "$f")
    echo "FAILED    $f  ($(grep -m1 -iE 'error' "$log" | cut -c1-90))"
    if [ "$dir" != "." ] && git rev-parse -q --verify origin/gh-pages >/dev/null; then
      restore_from_published "$dir" && restored+=("$dir") && echo "          -> using the published copy from gh-pages"
    fi
  fi
done

if render index.qmd; then echo "ok        index.qmd"; ok=$((ok + 1)); else echo "FAILED    index.qmd"; cat "$log"; exit 1; fi

# Pages restored from gh-pages weren't rendered, so Quarto left them out of the sitemap
for dir in "${restored[@]}"; do
  url="https://arunkoundinya.github.io/TidyTuesday/$dir/index.html"
  grep -q "$url" _site/sitemap.xml || sed -i "s|</urlset>|  <url>\n    <loc>$url</loc>\n  </url>\n</urlset>|" _site/sitemap.xml
done

# Rendering re-runs the Python analyses, which redraw their saved images. Put back any
# that were clean before the build (and their copies in _site).
for f in $(git diff --name-only -- tidy-analysis); do
  grep -qxF "$f" <<< "$before" && continue
  git checkout -q -- "$f" && cp "$f" "_site/$f" 2>/dev/null
  echo "reverted  $f (redrawn by the render)"
done

# The README's table of analyses, from each analysis's front matter
python3 scripts/update_readme.py

# Every local link and image on every page must exist
python3 - <<'EOF'
import glob, os, re
bad = 0
for f in glob.glob("_site/**/*.html", recursive=True):
    if "/site_libs/" in f:
        continue
    for src in re.findall(r'(?:src|href)="([^"#?]+)', open(f, encoding="utf-8").read()):
        if src.startswith(("http", "mailto", "data:", "//", "javascript")):
            continue
        p = os.path.normpath(os.path.join(os.path.dirname(f), src))
        if src.endswith("/"):
            p = os.path.join(p, "index.html")
        if not os.path.exists(p):
            bad += 1
            print(f"missing   {os.path.relpath(f, '_site')} -> {src}")
print(f"link check: {'all files present' if not bad else str(bad) + ' missing'}")
EOF

echo
echo "Built $ok pages${restored:+, ${#restored[@]} restored from gh-pages (${restored[*]})}."
echo "Preview: python3 -m http.server 8765 -d _site   then open http://localhost:8765"
echo "Publish: quarto publish gh-pages --no-render --no-prompt --no-browser"
