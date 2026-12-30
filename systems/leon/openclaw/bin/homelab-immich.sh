set -euo pipefail

: "${IMMICH_URL:?IMMICH_URL non impostata}"
: "${IMMICH_API_KEY:?IMMICH_API_KEY non impostata}"

base="${IMMICH_URL%/}"
auth=(-H "x-api-key: $IMMICH_API_KEY")
json=(-H 'Content-Type: application/json')

resolve_album_id() {
  local arg="$1" resp id
  if [[ "$arg" =~ ^[0-9a-fA-F]{8}-[0-9a-fA-F]{4}-[0-9a-fA-F]{4}-[0-9a-fA-F]{4}-[0-9a-fA-F]{12}$ ]]; then
    if curl -fsS "${auth[@]}" "$base/api/albums/$arg" >/dev/null 2>&1; then
      printf '%s\n' "$arg"
      return 0
    fi
  fi
  resp=$(curl -fsS -G "${auth[@]}" "$base/api/albums" --data-urlencode "name=$arg")
  id=$(printf '%s' "$resp" | jq -r 'if type == "array" then (.[0].id // empty) else empty end')
  if [ -z "$id" ]; then
    echo "album non trovato: $arg" >&2
    return 1
  fi
  printf '%s\n' "$id"
}

print_album_assets() {
  local id="$1" page=1 resp next
  while :; do
    resp=$(curl -fsS "${auth[@]}" "${json[@]}" -X POST "$base/api/search/metadata" \
      -d "$(jq -nc --arg id "$id" --argjson page "$page" '{albumIds:[$id], size:1000, page:$page}')")
    printf '%s' "$resp" | jq -r '.assets.items[]? | "\(.id)\t\(.type // "?")\t\(.originalFileName // "?")"'
    next=$(printf '%s' "$resp" | jq -r '.assets.nextPage // empty')
    [ -n "$next" ] || break
    case "$next" in *[!0-9]*) break ;; esac
    [ "$next" -gt "$page" ] || break
    page="$next"
  done
}

case "${1:-}" in
  search)
    q="${2:?query mancante}"
    curl -fsS "${auth[@]}" "${json[@]}" \
      -X POST "$base/api/search/smart" \
      -d "$(jq -nc --arg q "$q" '{query:$q, size:10}')" \
      | jq -r '.assets.items[]? | "\(.id)\t\(.originalFileName // "?")"'
    ;;

  find)
    f="${2:?nome file mancante}"
    curl -fsS "${auth[@]}" "${json[@]}" \
      -X POST "$base/api/search/metadata" \
      -d "$(jq -nc --arg f "$f" '{originalFileName:$f, size:10}')" \
      | jq -r '.assets.items[]? | "\(.id)\t\(.originalFileName // "?")"'
    ;;

  albums)
    filter="${2:-}"
    curl -fsS "${auth[@]}" "$base/api/albums" \
      | jq -r --arg q "$filter" '
          .[]
          | select($q == "" or ((.albumName // "") | ascii_downcase | contains($q | ascii_downcase)))
          | "\(.id)\t\(.assetCount)\t\(.albumName)"'
    ;;

  album)
    target="${2:?album mancante}"
    id=$(resolve_album_id "$target")
    meta=$(curl -fsS "${auth[@]}" "$base/api/albums/$id")
    printf '%s' "$meta" | jq -r '"album: \(.albumName)\nid: \(.id)\nasset: \(.assetCount)\ncondiviso: \(.shared)\ndescrizione: \(.description // "")\ncreato: \(.createdAt)"'
    print_album_assets "$id"
    ;;

  album-create)
    name="${2:?nome album mancante}"
    shift 2
    desc=""
    asset_ids=()
    while [ "$#" -gt 0 ]; do
      case "$1" in
        --description)
          desc="${2:?valore --description}"
          shift 2
          ;;
        --asset)
          asset_ids+=("${2:?valore --asset}")
          shift 2
          ;;
        *)
          echo "opzione non valida: $1" >&2
          exit 1
          ;;
      esac
    done
    if [ "${#asset_ids[@]}" -gt 0 ]; then
      ids=$(printf '%s\n' "${asset_ids[@]}" | jq -R . | jq -s .)
    else
      ids='[]'
    fi
    body=$(jq -nc --arg n "$name" --arg d "$desc" --argjson ids "$ids" '{albumName:$n, description:$d, assetIds:$ids}')
    curl -fsS "${auth[@]}" "${json[@]}" -X POST "$base/api/albums" -d "$body" \
      | jq -c '{id: .id, albumName: .albumName, assetCount: .assetCount}'
    ;;

  album-update)
    target="${2:?album mancante}"
    shift 2
    name_set=0
    name=""
    desc_set=0
    desc=""
    while [ "$#" -gt 0 ]; do
      case "$1" in
        --name)
          name="${2:?valore --name}"
          name_set=1
          shift 2
          ;;
        --description)
          desc="${2:?valore --description}"
          desc_set=1
          shift 2
          ;;
        *)
          echo "opzione non valida: $1" >&2
          exit 1
          ;;
      esac
    done
    if [ "$name_set" -eq 0 ] && [ "$desc_set" -eq 0 ]; then
      echo "specifica --name o --description" >&2
      exit 1
    fi
    id=$(resolve_album_id "$target")
    body=$(jq -nc --arg n "$name" --arg d "$desc" --argjson hn "$name_set" --argjson hd "$desc_set" \
      '{} + (if $hn == 1 then {albumName:$n} else {} end) + (if $hd == 1 then {description:$d} else {} end)')
    curl -fsS "${auth[@]}" "${json[@]}" -X PATCH "$base/api/albums/$id" -d "$body" \
      | jq -c '{id: .id, albumName: .albumName, description: .description, assetCount: .assetCount}'
    ;;

  album-add | album-remove)
    act="${1#album-}"
    target="${2:?album mancante}"
    shift 2
    [ "$#" -gt 0 ] || { echo "servono asset id" >&2; exit 1; }
    id=$(resolve_album_id "$target")
    ids=$(printf '%s\n' "$@" | jq -R . | jq -s .)
    body=$(jq -nc --argjson ids "$ids" '{ids:$ids}')
    if [ "$act" = "add" ]; then
      method=PUT
      verb=aggiunti
    else
      method=DELETE
      verb=rimossi
    fi
    curl -fsS "${auth[@]}" "${json[@]}" -X "$method" "$base/api/albums/$id/assets" -d "$body" >/dev/null
    echo "asset $verb: album $id ($#)"
    ;;

  album-delete)
    target="${2:?album mancante}"
    [ "${3:-}" = "--confirm" ] || { echo "conferma richiesta: homelab-immich album-delete <album> --confirm" >&2; exit 1; }
    id=$(resolve_album_id "$target")
    curl -fsS "${auth[@]}" -X DELETE "$base/api/albums/$id" >/dev/null
    echo "album eliminato: $id"
    ;;

  upload)
    shift
    [ "$#" -gt 0 ] || { echo "file mancante" >&2; exit 1; }
    album=""
    files=()
    while [ "$#" -gt 0 ]; do
      case "$1" in
        --album)
          album="${2:?valore --album}"
          shift 2
          ;;
        *)
          files+=("$1")
          shift
          ;;
      esac
    done
    [ "${#files[@]}" -gt 0 ] || { echo "file mancante" >&2; exit 1; }
    album_id=""
    if [ -n "$album" ]; then
      album_id=$(resolve_album_id "$album")
    fi
    for file in "${files[@]}"; do
      [ -r "$file" ] || { echo "file non leggibile: $file" >&2; exit 1; }
      did="openclaw-$(cksum "$file" | cut -d' ' -f1)"
      now=$(date -u +%Y-%m-%dT%H:%M:%S.000Z)
      resp=$(curl -fsS "${auth[@]}" -X POST "$base/api/assets" \
        -F "assetData=@$file" \
        -F "deviceAssetId=$did" \
        -F "deviceId=openclaw" \
        -F "fileCreatedAt=$now" \
        -F "fileModifiedAt=$now")
      if [ -n "$album_id" ]; then
        asset_id=$(printf '%s' "$resp" | jq -r '.id // empty')
        [ -n "$asset_id" ] || { echo "upload fallito: $file" >&2; exit 1; }
        body=$(jq -nc --arg id "$asset_id" '{ids:[$id]}')
        curl -fsS "${auth[@]}" "${json[@]}" -X PUT "$base/api/albums/$album_id/assets" -d "$body" >/dev/null
        printf '%s' "$resp" | jq -c --arg album "$album_id" --arg file "$file" '{id: .id, status: .status, album: $album, file: $file}'
      else
        printf '%s' "$resp" | jq -c --arg file "$file" '{id: .id, status: .status, file: $file}'
      fi
    done
    ;;

  stats)
    curl -fsS "${auth[@]}" "$base/api/assets/statistics"
    echo
    ;;

  *)
    echo "uso: homelab-immich {search <q>|find <file>|albums [filtro]|album <id|nome>|album-create <nome> [--description D] [--asset ID]...|album-update <id|nome> [--name N] [--description D]|album-add <id|nome> <assetId...>|album-remove <id|nome> <assetId...>|album-delete <id|nome> --confirm|upload <file...> [--album <id|nome>]|stats}" >&2
    exit 1
    ;;
esac
