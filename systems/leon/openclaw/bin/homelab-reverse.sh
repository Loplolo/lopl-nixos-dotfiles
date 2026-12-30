set -euo pipefail

file="${1:?immagine mancante}"
[ -r "$file" ] || { echo "file non leggibile: $file" >&2; exit 1; }
: "${NC_BASE_URL:?NC_BASE_URL non impostata}"
: "${NC_USER:?NC_USER non impostato}"
: "${NC_APP_PASSWORD:?NC_APP_PASSWORD non impostata}"

base="${NC_BASE_URL%/}"
auth="${NC_USER}:${NC_APP_PASSWORD}"
davroot="$base/remote.php/dav/files/$NC_USER"
ocsshares="$base/ocs/v2.php/apps/files_sharing/api/v1/shares"

echo "== trace.moe (anime) =="
curl -fsS --max-time 40 "https://api.trace.moe/search?anilistInfo" -F "image=@$file" \
  | jq -r 'if (.result | length) == 0 then "nessun match" else (.result[:3][] | "\(.anilist.title.romaji // .anilist.title.english // "?") ep \(.episode // "?") sim \((.similarity * 100) | floor)% \(.from | floor)s-\(.to | floor)s \(.image)") end' \
  || echo "trace.moe non disponibile"

echo "== ricerca inversa (link) =="
name="reverse-$(date +%s)-$(basename "$file")"
enc=$(python3 -c 'import sys,urllib.parse;print(urllib.parse.quote(sys.argv[1]))' "$name")
curl -fsS -u "$auth" --request MKCOL "$davroot/Inbox-Bot" >/dev/null 2>&1 || true
curl -fsS -u "$auth" --request PUT --upload-file "$file" "$davroot/Inbox-Bot/$enc" >/dev/null
expire=$(date -d "+1 days" +%F)
resp=$(curl -fsS -u "$auth" -H 'OCS-APIRequest: true' -H 'Accept: application/json' -X POST \
  --data-urlencode "path=/Inbox-Bot/$name" --data "shareType=3" --data "permissions=1" --data-urlencode "expireDate=$expire" \
  "$ocsshares")
share=$(printf '%s' "$resp" | jq -r '.ocs.data.url // empty')
if [ -z "$share" ]; then
  echo "impossibile creare la share pubblica temporanea"
  exit 1
fi
pub=$(python3 -c 'import sys,urllib.parse;print(urllib.parse.quote(sys.argv[1], safe=""))' "$share")
echo "share temporanea (1 giorno): $share"
echo "Google Lens: https://lens.google.com/uploadbyurl?url=$pub"
echo "Yandex: https://yandex.com/images/search?rpt=imageview&url=$pub"
echo "Bing: https://www.bing.com/images/searchbyimage/upload?cbir=sbi&imgurl=$pub"
echo "TinEye: https://tineye.com/search?url=$pub"
