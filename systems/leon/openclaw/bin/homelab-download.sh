set -euo pipefail

: "${NC_BASE_URL:?NC_BASE_URL non impostata}"
: "${NC_USER:?NC_USER non impostato}"
: "${NC_APP_PASSWORD:?NC_APP_PASSWORD non impostata}"

check_url() {
  case "$1" in
    http://* | https://*) : ;;
    *) echo "url non valido" >&2; exit 1 ;;
  esac
}

case "${1:-}" in
  audio)
    url="${2:?url mancante}"
    check_url "$url"
    yt-dlp --no-playlist -x --audio-format mp3 --audio-quality 0 \
      -o "/mnt/media/music/%(title)s.%(ext)s" -- "$url"
    if [ -n "${NAVIDROME_URL:-}" ] && [ -n "${NAVIDROME_API_KEY:-}" ]; then
      curl -fsS -G "${NAVIDROME_URL%/}/rest/startScan" \
        --data "apiKey=$NAVIDROME_API_KEY" --data "v=1.16.1" --data "c=openclaw" --data "f=json" >/dev/null || true
    fi
    echo "audio scaricato in /mnt/media/music"
    ;;
  video)
    url="${2:?url mancante}"
    check_url "$url"
    tmpdir=$(mktemp -d)
    trap 'rm -rf "$tmpdir"' EXIT
    yt-dlp --no-playlist -o "$tmpdir/%(title)s.%(ext)s" -- "$url"
    f=$(find "$tmpdir" -maxdepth 1 -type f -printf '%T@ %p\n' | sort -n | tail -1 | cut -d' ' -f2-)
    [ -n "$f" ] || { echo "download fallito" >&2; exit 1; }
    name=$(basename "$f")
    enc=$(python3 -c 'import sys,urllib.parse;print(urllib.parse.quote(sys.argv[1]))' "$name")
    base="${NC_BASE_URL%/}/remote.php/dav/files/$NC_USER"
    curl -fsS -u "$NC_USER:$NC_APP_PASSWORD" --request MKCOL "$base/Inbox-Bot" >/dev/null 2>&1 || true
    curl -fsS -u "$NC_USER:$NC_APP_PASSWORD" --request PUT --upload-file "$f" "$base/Inbox-Bot/$enc" >/dev/null
    echo "video caricato su Nextcloud: /Inbox-Bot/$name"
    ;;
  *)
    echo "uso: homelab-download {audio <url>|video <url>}" >&2
    exit 1
    ;;
esac
