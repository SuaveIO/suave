#!/usr/bin/env bash
# Write website/content/sitemap.xml: every page of the site, the API reference
# included when it has been generated. A page's lastmod is the date of its last
# commit; generated pages (the reference) take today's date.
set -euo pipefail

ROOT="$(cd "$(dirname "$0")/.." && pwd)"
CONTENT="$ROOT/website/content"
OUT="$CONTENT/sitemap.xml"
TODAY="$(date -u +%Y-%m-%d)"

{
  echo '<?xml version="1.0" encoding="UTF-8"?>'
  echo '<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">'
  (cd "$CONTENT" && find . -type f -name '*.html' -not -path './reference/content/*' | sed 's#^\./##' | LC_ALL=C sort) |
  while IFS= read -r rel; do
    case "$rel" in
      index.html) path="" ;;
      */index.html) path="${rel%index.html}" ;;
      *) path="$rel" ;;
    esac
    date="$(git -C "$ROOT" log -1 --format=%cs -- "website/content/$rel" 2>/dev/null || true)"
    [[ -n "$date" ]] || date="$TODAY"
    printf '  <url><loc>https://suave.io/%s</loc><lastmod>%s</lastmod></url>\n' "$path" "$date"
  done
  echo '</urlset>'
} > "$OUT"

echo "Sitemap: $(grep -c '<loc>' "$OUT") pages in website/content/sitemap.xml"
