set -euo pipefail

RSS_DIR=/var/lib/openclaw/rss
FEEDS="$RSS_DIR/feeds.tsv"
SEEN="$RSS_DIR/seen.txt"

mkdir -p "$RSS_DIR"
touch "$FEEDS" "$SEEN"

parse() {
  python3 - "$1" <<'PY'
import sys, xml.etree.ElementTree as ET
try:
    root = ET.parse(sys.argv[1]).getroot()
except Exception:
    sys.exit(0)
def txt(el, tag):
    e = el.find(tag)
    return e.text.strip() if (e is not None and e.text) else ""
items = []
for it in root.iter("item"):
    title = txt(it, "title")
    link = txt(it, "link")
    guid = txt(it, "guid") or link or title
    date = txt(it, "pubDate")
    items.append((guid, date, title, link))
if not items:
    ns = "{http://www.w3.org/2005/Atom}"
    for it in root.iter(ns + "entry"):
        t = it.find(ns + "title")
        title = t.text.strip() if (t is not None and t.text) else ""
        le = it.find(ns + "link")
        link = le.get("href", "") if le is not None else ""
        d = it.find(ns + "updated")
        if d is None:
            d = it.find(ns + "published")
        date = d.text.strip() if (d is not None and d.text) else ""
        g = it.find(ns + "id")
        gid = g.text.strip() if (g is not None and g.text) else ""
        items.append((gid or link or title, date, title, link))
for gid, date, title, link in items[:10]:
    print("\t".join((gid, date, title, link)))
PY
}

case "${1:-}" in
  add)
    url="${2:?url mancante}"
    name="${3:-$(printf '%s' "$url" | sed 's#^https\?://##; s#[/:?&=]#_#g' | cut -c1-40)}"
    printf '%s\t%s\n' "$name" "$url" >> "$FEEDS"
    echo "aggiunto: $name -> $url"
    ;;
  list)
    cat "$FEEDS"
    ;;
  remove)
    key="${2:?nome o url mancante}"
    tmp=$(mktemp)
    grep -v -F "$key" "$FEEDS" > "$tmp" || true
    mv "$tmp" "$FEEDS"
    echo "rimosso: $key"
    ;;
  fetch)
    while IFS=$'\t' read -r name url; do
      [ -n "$url" ] || continue
      echo "## $name"
      tmp=$(mktemp)
      if curl -fsS --max-time 20 "$url" -o "$tmp" 2>/dev/null; then
        parse "$tmp" | awk -F'\t' '{print "- " $3 " — " $4 " (" $2 ")"}'
      else
        echo "(fetch fallito)"
      fi
      rm -f "$tmp"
    done < "$FEEDS"
    ;;
  check)
    found=0
    while IFS=$'\t' read -r name url; do
      [ -n "$url" ] || continue
      tmp=$(mktemp)
      if curl -fsS --max-time 20 "$url" -o "$tmp" 2>/dev/null; then
        while IFS=$'\t' read -r gid date title link; do
          [ -n "$gid" ] || continue
          if ! grep -Fxq "$gid" "$SEEN"; then
            echo "[$name] $title — $link ($date)"
            printf '%s\n' "$gid" >> "$SEEN"
            found=1
          fi
        done < <(parse "$tmp")
      fi
      rm -f "$tmp"
    done < "$FEEDS"
    [ "$found" -eq 1 ] || echo "nessun elemento nuovo"
    ;;
  *)
    echo "uso: homelab-rss {add <url> [nome]|list|remove <nome|url>|fetch|check}" >&2
    exit 1
    ;;
esac
