set -euo pipefail

: "${NC_BASE_URL:?NC_BASE_URL non impostata}"
: "${NC_USER:?NC_USER non impostato}"
: "${NC_APP_PASSWORD:?NC_APP_PASSWORD non impostata}"

base="${NC_BASE_URL%/}"
auth="${NC_USER}:${NC_APP_PASSWORD}"
davroot="$base/remote.php/dav/files/$NC_USER"
ocsshares="$base/ocs/v2.php/apps/files_sharing/api/v1/shares"
bookmarks="$base/index.php/apps/bookmarks/public/rest/v2"
inbox="/Inbox-Bot"
outdir="${OPENCLAW_OUTPUT_DIR:-/var/lib/openclaw/output}"

urlenc() { python3 -c 'import sys,urllib.parse;print(urllib.parse.quote(sys.argv[1], safe="/"))' "$1"; }
nc_norm() { python3 -c 'import posixpath,sys;p=posixpath.normpath("/" + sys.argv[1].lstrip("/"));print("/" if p in (".", "") else p)' "$1"; }

dav_url() {
  local p
  p=$(nc_norm "$1")
  if [ "$p" = "/" ]; then
    printf '%s/' "$davroot"
  else
    printf '%s%s' "$davroot" "$(urlenc "$p")"
  fi
}

parent_of() {
  local p
  p=$(nc_norm "$1")
  p="${p%/*}"
  [ -n "$p" ] || p="/"
  printf '%s\n' "$p"
}

remote_path() {
  case "$1" in
    /*) nc_norm "$1" ;;
    *) nc_norm "$inbox/$1" ;;
  esac
}

nc_mkdir_one() {
  local p code
  p=$(nc_norm "$1")
  [ "$p" = "/" ] && return 0
  code=$(curl -sS -o /dev/null -w '%{http_code}' -u "$auth" -X MKCOL "$(dav_url "$p")")
  case "$code" in
    201 | 204 | 405) return 0 ;;
    *)
      echo "mkdir fallita (HTTP $code): $p" >&2
      return 1
      ;;
  esac
}

ensure_dirs() {
  local p cur="" part
  local IFS='/'
  local -a parts=()
  p=$(nc_norm "$1")
  [ "$p" = "/" ] && return 0
  read -r -a parts <<< "${p#/}"
  for part in "${parts[@]}"; do
    [ -n "$part" ] || continue
    cur="$cur/$part"
    nc_mkdir_one "$cur"
  done
}

propfind() {
  local target="$1" depth="$2"
  curl -fsS -u "$auth" -X PROPFIND -H "Depth: $depth" -H 'Content-Type: application/xml' \
    --data '<?xml version="1.0"?><d:propfind xmlns:d="DAV:"><d:prop><d:displayname/><d:resourcetype/><d:getcontentlength/><d:getlastmodified/><d:getcontenttype/></d:prop></d:propfind>' \
    "$target"
}

usage() {
  echo "uso: homelab-nc {quota|ls [path]|info <path>|find <termine>|get <path>|download <path> [nome]|put <path> <testo>|put-file <file> <path>|mkdir <path>|mv <src> <dst> [--overwrite]|cp <src> <dst> [--overwrite]|rm <path> --confirm|share <path> [--days N] [--password P] [--write]|shares [path]|unshare <id>|bookmark list [limite|all]|bookmark search <termine>|bookmark add <url> [titolo]|bookmark delete <id> --confirm|cal [giorni]|tasks}" >&2
}

case "${1:-}" in
  quota)
    curl -fsS -u "$auth" --request PROPFIND -H 'Depth: 0' \
      --data '<?xml version="1.0"?><d:propfind xmlns:d="DAV:"><d:prop><d:quota-available-bytes/><d:quota-used-bytes/></d:prop></d:propfind>' \
      "$davroot/" \
      | grep -Eo 'quota-(available|used)-bytes>-?[0-9]+' \
      | awk -F'>' '{if ($1 ~ /available/) a=$2; else u=$2} END {if (a=="") print "quota unavailable"; else if (a+0 < 0) printf "used %.1f GB / available illimitata\n", u/1e9; else printf "used %.1f GB / available %.1f GB\n", u/1e9, a/1e9}' \
      || echo "quota unavailable"
    ;;

  ls)
    p=$(nc_norm "${2:-/}")
    propfind "$(dav_url "$p")" 1 | python3 -c '
import sys, urllib.parse, xml.etree.ElementTree as ET
user = sys.argv[1]
root = ET.fromstring(sys.stdin.buffer.read())
ns = {"d": "DAV:"}
prefix = "/remote.php/dav/files/" + user + "/"
rows = []
responses = root.findall("d:response", ns)
for resp in responses[1:]:
    href = resp.findtext("d:href", default="", namespaces=ns)
    path = urllib.parse.unquote(href)
    if path.startswith(prefix):
        path = path[len(prefix):]
    path = path.strip("/")
    if not path:
        continue
    name = path.rsplit("/", 1)[-1]
    isdir = resp.find(".//d:resourcetype/d:collection", ns) is not None
    if isdir:
        rows.append((name.lower(), "d", "", name + "/"))
    else:
        size = resp.findtext(".//d:getcontentlength", default="", namespaces=ns)
        rows.append((name.lower(), "f", size, name))
for _, kind, size, name in sorted(rows):
    if kind == "d":
        print("d\t" + name)
    else:
        print("f\t" + size + "\t" + name)
' "$NC_USER"
    ;;

  info)
    p=$(nc_norm "${2:?path mancante}")
    propfind "$(dav_url "$p")" 0 | python3 -c '
import sys, xml.etree.ElementTree as ET
root = ET.fromstring(sys.stdin.buffer.read())
ns = {"d": "DAV:"}
resp = root.find("d:response", ns)
if resp is None:
    print("non trovato", file=sys.stderr)
    sys.exit(1)
isdir = resp.find(".//d:resourcetype/d:collection", ns) is not None
size = resp.findtext(".//d:getcontentlength", default="", namespaces=ns)
mod = resp.findtext(".//d:getlastmodified", default="", namespaces=ns)
ctype = resp.findtext(".//d:getcontenttype", default="", namespaces=ns)
print("tipo: " + ("cartella" if isdir else "file"))
if not isdir:
    print("dimensione: " + (size or "0"))
print("modificato: " + mod)
if ctype:
    print("mime: " + ctype)
'
    ;;

  find | search)
    term="${2:?termine mancante}"
    curl -fsS -u "$auth" -H 'OCS-APIRequest: true' -H 'Accept: application/json' -G \
      "$base/ocs/v2.php/search/providers/files/search" --data-urlencode "term=$term" \
      | jq -r '(.ocs.data.entries // [])[0:20][] | "\(.attributes.path // .resourceUrl)\t\(.title // "")"'
    ;;

  get)
    p=$(nc_norm "${2:?path mancante}")
    curl -fsS -u "$auth" "$(dav_url "$p")"
    ;;

  download)
    p=$(nc_norm "${2:?path mancante}")
    if [ -n "${3:-}" ]; then
      name=$(basename "$3")
    else
      name=$(basename "$p")
    fi
    [ -n "$name" ] && [ "$name" != "/" ] || { echo "nome non valido" >&2; exit 1; }
    mkdir -p "$outdir"
    dest="$outdir/$name"
    curl -fsS -u "$auth" -o "$dest" "$(dav_url "$p")"
    printf '%s\n' "$dest"
    ;;

  put)
    path="${2:?path mancante}"
    text="${3:?testo mancante}"
    p=$(remote_path "$path")
    ensure_dirs "$(parent_of "$p")"
    curl -fsS -u "$auth" -X PUT --data-binary "$text" "$(dav_url "$p")" >/dev/null
    echo "ok: $p"
    ;;

  put-file)
    file="${2:?file locale mancante}"
    path="${3:?path remoto mancante}"
    [ -r "$file" ] || { echo "file non leggibile: $file" >&2; exit 1; }
    p=$(remote_path "$path")
    ensure_dirs "$(parent_of "$p")"
    curl -fsS -u "$auth" -X PUT --upload-file "$file" "$(dav_url "$p")" >/dev/null
    echo "ok: $p"
    ;;

  mkdir)
    p=$(nc_norm "${2:?path mancante}")
    ensure_dirs "$p"
    echo "ok: $p"
    ;;

  mv | cp)
    cmd="$1"
    src=$(nc_norm "${2:?sorgente mancante}")
    dst=$(nc_norm "${3:?destinazione mancante}")
    shift 3
    overwrite=F
    while [ "$#" -gt 0 ]; do
      case "$1" in
        --overwrite)
          overwrite=T
          shift
          ;;
        *)
          echo "opzione non valida: $1" >&2
          exit 1
          ;;
      esac
    done
    [ "$src" != "$dst" ] || { echo "sorgente e destinazione coincidono" >&2; exit 1; }
    ensure_dirs "$(parent_of "$dst")"
    if [ "$cmd" = "mv" ]; then
      method=MOVE
      verb=spostato
    else
      method=COPY
      verb=copiato
    fi
    code=$(curl -sS -o /dev/null -w '%{http_code}' -u "$auth" -X "$method" \
      -H "Destination: $(dav_url "$dst")" -H "Overwrite: $overwrite" "$(dav_url "$src")")
    case "$code" in
      201 | 204) echo "$verb: $src -> $dst" ;;
      412)
        echo "destinazione già esistente: $dst (usa --overwrite)" >&2
        exit 1
        ;;
      404)
        echo "sorgente non trovato: $src" >&2
        exit 1
        ;;
      *)
        echo "$cmd fallito (HTTP $code): $src -> $dst" >&2
        exit 1
        ;;
    esac
    ;;

  rm)
    p=$(nc_norm "${2:?path mancante}")
    [ "${3:-}" = "--confirm" ] || { echo "conferma richiesta: homelab-nc rm <path> --confirm" >&2; exit 1; }
    [ "$p" != "/" ] || { echo "rimozione della root non consentita" >&2; exit 1; }
    curl -fsS -u "$auth" -X DELETE "$(dav_url "$p")" >/dev/null
    echo "rimosso: $p"
    ;;

  share)
    path="${2:?path mancante}"
    shift 2
    days=7
    password=""
    write=0
    while [ "$#" -gt 0 ]; do
      case "$1" in
        --days)
          days="${2:?valore --days}"
          shift 2
          ;;
        --password)
          password="${2:?valore --password}"
          shift 2
          ;;
        --write)
          write=1
          shift
          ;;
        *)
          echo "opzione non valida: $1" >&2
          exit 1
          ;;
      esac
    done
    case "$days" in '' | *[!0-9]*) echo "days non valido" >&2; exit 1 ;; esac
    path=$(nc_norm "$path")
    permissions=1
    if [ "$write" -eq 1 ]; then
      if propfind "$(dav_url "$path")" 0 | grep -q '<d:collection'; then
        permissions=15
      else
        permissions=3
      fi
    fi
    expire=$(date -d "+$days days" +%F)
    args=(--data-urlencode "path=$path" --data "shareType=3" --data "permissions=$permissions" --data-urlencode "expireDate=$expire")
    if [ -n "$password" ]; then
      args+=(--data-urlencode "password=$password")
    fi
    resp=$(curl -sS -u "$auth" -H 'OCS-APIRequest: true' -H 'Accept: application/json' -X POST "${args[@]}" "$ocsshares")
    status=$(printf '%s' "$resp" | jq -r '.ocs.meta.statuscode // empty')
    if [ "$status" != "200" ]; then
      printf '%s' "$resp" | jq -r '"errore: \(.ocs.meta.message // "condivisione fallita")"' >&2
      exit 1
    fi
    printf '%s' "$resp" | jq -r '.ocs.data | "url: \(.url)\nid: \(.id)\nscadenza: \(.expiration // "nessuna")"'
    ;;

  shares)
    path="${2:-}"
    if [ -n "$path" ]; then
      path=$(nc_norm "$path")
      resp=$(curl -sS -u "$auth" -H 'OCS-APIRequest: true' -H 'Accept: application/json' -G "$ocsshares" \
        --data-urlencode "path=$path" --data "reshares=true")
    else
      resp=$(curl -sS -u "$auth" -H 'OCS-APIRequest: true' -H 'Accept: application/json' "$ocsshares")
    fi
    status=$(printf '%s' "$resp" | jq -r '.ocs.meta.statuscode // empty')
    if [ "$status" != "200" ]; then
      printf '%s' "$resp" | jq -r '"errore: \(.ocs.meta.message // "lettura condivisioni fallita")"' >&2
      exit 1
    fi
    printf '%s' "$resp" | jq -r '.ocs.data[]? | "\(.id)\t\(.share_type)\t\(.path)\t\(.url // "") \(.expiration // "")"'
    ;;

  unshare)
    id="${2:?share id mancante}"
    case "$id" in '' | *[!0-9]*) echo "id non valido" >&2; exit 1 ;; esac
    resp=$(curl -sS -u "$auth" -H 'OCS-APIRequest: true' -H 'Accept: application/json' -X DELETE "$ocsshares/$id")
    status=$(printf '%s' "$resp" | jq -r '.ocs.meta.statuscode // empty')
    if [ "$status" != "200" ]; then
      printf '%s' "$resp" | jq -r '"errore: \(.ocs.meta.message // "eliminazione condivisione fallita")"' >&2
      exit 1
    fi
    echo "share $id eliminata"
    ;;

  bookmark)
    act="${2:-list}"
    case "$act" in
      list)
        limit="${3:-20}"
        case "$limit" in
          all) params=(--data "page=-1") ;;
          '' | *[!0-9]*)
            echo "limite non valido" >&2
            exit 1
            ;;
          *) params=(--data "limit=$limit") ;;
        esac
        curl -fsS -u "$auth" -G "$bookmarks/bookmark" "${params[@]}" \
          | jq -r '.data[]? | "\(.id)\t\(.title // "")\t\(.url // "")"'
        ;;
      search)
        term="${3:?termine mancante}"
        resp=$(curl -fsS -u "$auth" -G "$bookmarks/bookmark" --data "page=-1")
        printf '%s' "$resp" | jq -r --arg t "$term" '
          [.data[]?
           | select(((.title // "") | test($t; "i")) or ((.url // "") | test($t; "i")))
           | "\(.id)\t\(.title // "")\t\(.url // "")"][0:20][]'
        ;;
      add)
        url="${3:?url mancante}"
        title="${4:-$url}"
        body=$(jq -nc --arg u "$url" --arg t "$title" '{url:$u, title:$t}')
        resp=$(curl -fsS -u "$auth" -H 'Content-Type: application/json' -X POST "$bookmarks/bookmark" -d "$body")
        printf '%s' "$resp" | jq -r 'if .status == "success" then "salvato: id=\(.item.id) \(.item.title) -> \(.item.url)" else "errore: \(.data // "sconosciuto")" end'
        ;;
      delete)
        id="${3:?id mancante}"
        case "$id" in '' | *[!0-9]*) echo "id non valido" >&2; exit 1 ;; esac
        [ "${4:-}" = "--confirm" ] || { echo "conferma richiesta: homelab-nc bookmark delete <id> --confirm" >&2; exit 1; }
        curl -fsS -u "$auth" -X DELETE "$bookmarks/bookmark/$id" >/dev/null
        echo "bookmark eliminato: $id"
        ;;
      *)
        usage
        exit 1
        ;;
    esac
    ;;

  cal | tasks)
    mode="$1"
    if [ "$mode" = "cal" ]; then
      days="${2:-60}"
      case "$days" in
        '' | *[!0-9]* | 0) echo "giorni non validi" >&2; exit 1 ;;
      esac
      [ "$days" -le 3660 ] || { echo "troppi giorni (max 3660)" >&2; exit 1; }
    else
      days=0
    fi
    query=$(python3 - "$mode" "$days" <<'PY'
import datetime as dt
import sys

mode = sys.argv[1]
days = int(sys.argv[2])
if mode == "cal":
    now = dt.datetime.now().astimezone()
    start = now.replace(hour=0, minute=0, second=0, microsecond=0)
    end = start + dt.timedelta(days=days)
    fmt = lambda d: d.astimezone(dt.timezone.utc).strftime("%Y%m%dT%H%M%SZ")
    s, e = fmt(start), fmt(end)
    print(f"""<?xml version="1.0" encoding="utf-8"?>
<c:calendar-query xmlns:d="DAV:" xmlns:c="urn:ietf:params:xml:ns:caldav">
  <d:prop><d:getetag/><c:calendar-data><c:expand start="{s}" end="{e}"/></c:calendar-data></d:prop>
  <c:filter><c:comp-filter name="VCALENDAR"><c:comp-filter name="VEVENT"><c:time-range start="{s}" end="{e}"/></c:comp-filter></c:comp-filter></c:filter>
</c:calendar-query>""")
else:
    print("""<?xml version="1.0" encoding="utf-8"?>
<c:calendar-query xmlns:d="DAV:" xmlns:c="urn:ietf:params:xml:ns:caldav">
  <d:prop><d:getetag/><c:calendar-data/></d:prop>
  <c:filter><c:comp-filter name="VCALENDAR"><c:comp-filter name="VTODO"/></c:comp-filter></c:filter>
</c:calendar-query>""")
PY
)
    if [ "$mode" = "cal" ]; then
      url="$base/remote.php/dav/calendars/$NC_USER/personal/"
    else
      url="$base/remote.php/dav/calendars/$NC_USER/my-tasks/"
    fi
    tmp=$(mktemp)
    trap 'rm -f "$tmp"' EXIT
    if ! curl -fsS -u "$auth" -X REPORT -H 'Depth: 1' -H 'Content-Type: application/xml; charset=utf-8' --data-binary "$query" "$url" > "$tmp"; then
      echo "lettura calendario Nextcloud fallita" >&2
      exit 1
    fi
    python3 - "$mode" "$days" "$tmp" <<'PY'
import datetime as dt
import re
import sys
import xml.etree.ElementTree as ET

mode = sys.argv[1]
days = int(sys.argv[2])
path = sys.argv[3]

with open(path, "rb") as fh:
    root = ET.fromstring(fh.read())
ns = {"d": "DAV:", "c": "urn:ietf:params:xml:ns:caldav"}


def unescape(value):
    return re.sub(r"\\([\\,;nN])", lambda m: " " if m.group(1) in ("n", "N") else m.group(1), value)


def parse_blocks(text):
    lines = []
    for raw in text.replace("\r\n", "\n").replace("\r", "\n").split("\n"):
        if raw.startswith((" ", "\t")) and lines:
            lines[-1] += raw[1:]
        else:
            lines.append(raw)
    blocks = []
    cur = None
    depth = 0
    for line in lines:
        if line == "BEGIN:VEVENT" or line == "BEGIN:VTODO":
            cur = {"_component": line.split(":", 1)[1]}
            depth = 0
            continue
        if cur is None:
            continue
        if line == "END:VEVENT" or line == "END:VTODO":
            blocks.append(cur)
            cur = None
            depth = 0
            continue
        if line.startswith("BEGIN:"):
            depth += 1
            continue
        if line.startswith("END:"):
            depth = max(0, depth - 1)
            continue
        if depth > 0 or ":" not in line:
            continue
        head, value = line.split(":", 1)
        parts = head.split(";")
        name = parts[0].upper()
        if name not in cur:
            cur[name] = value
            cur["_params_" + name] = [p.upper() for p in parts[1:]]
    return blocks


def parse_time(block, name):
    raw = block.get(name)
    if not raw:
        return None, False
    params = block.get("_params_" + name, [])
    if "VALUE=DATE" in params or (len(raw) == 8 and "T" not in raw):
        return dt.date(int(raw[0:4]), int(raw[4:6]), int(raw[6:8])), True
    if raw.endswith("Z"):
        value = dt.datetime.strptime(raw, "%Y%m%dT%H%M%SZ").replace(tzinfo=dt.timezone.utc)
        return value.astimezone(), False
    value = dt.datetime.strptime(raw, "%Y%m%dT%H%M%S")
    return value.astimezone(), False


blocks = []
for resp in root.findall("d:response", ns):
    data = resp.findtext(".//c:calendar-data", namespaces=ns)
    if data:
        blocks.extend(parse_blocks(data))

now = dt.datetime.now().astimezone()

if mode == "cal":
    start_bound = now.replace(hour=0, minute=0, second=0, microsecond=0)
    horizon = start_bound + dt.timedelta(days=days)
    rows = []
    for block in blocks:
        if block.get("_component") != "VEVENT":
            continue
        summary = unescape(block.get("SUMMARY", "")).strip() or "(senza titolo)"
        try:
            start_value, all_day = parse_time(block, "DTSTART")
            if start_value is None:
                continue
            end_value, _ = parse_time(block, "DTEND")
        except (ValueError, TypeError):
            continue
        if all_day:
            start_dt = dt.datetime.combine(start_value, dt.time.min).astimezone()
            end_date = end_value if isinstance(end_value, dt.date) and not isinstance(end_value, dt.datetime) else start_value + dt.timedelta(days=1)
            end_dt = dt.datetime.combine(end_date, dt.time.min).astimezone()
            if end_dt <= start_dt:
                end_dt = dt.datetime.combine(start_value + dt.timedelta(days=1), dt.time.min).astimezone()
            if end_dt <= now or start_dt >= horizon:
                continue
            last_day = end_dt.date() - dt.timedelta(days=1)
            date_field = start_dt.date().isoformat()
            if last_day > start_dt.date():
                date_field = f"{date_field}..{last_day.isoformat()}"
            time_field = "tutto il giorno"
        else:
            start_dt = start_value
            end_dt = end_value if isinstance(end_value, dt.datetime) else start_dt
            if end_dt <= start_dt:
                end_dt = start_dt
            if end_dt <= now or start_dt >= horizon:
                continue
            date_field = start_dt.date().isoformat()
            if end_dt > start_dt:
                if end_dt.date() == start_dt.date():
                    time_field = f"{start_dt:%H:%M}-{end_dt:%H:%M}"
                else:
                    time_field = f"{start_dt:%H:%M}-{end_dt:%d/%m %H:%M}"
            else:
                time_field = f"{start_dt:%H:%M}"
        summary = summary.replace("\t", " ").replace("\n", " ")
        rows.append((start_dt, summary.lower(), date_field, time_field, summary))
    if not rows:
        print(f"nessun evento nei prossimi {days} giorni")
    else:
        for _, _, date_field, time_field, summary in sorted(rows):
            print(f"{date_field}\t{time_field}\t{summary}")
else:
    rows = []
    for block in blocks:
        if block.get("_component") != "VTODO":
            continue
        status = block.get("STATUS", "").upper()
        if status in ("COMPLETED", "CANCELLED"):
            continue
        if block.get("COMPLETED"):
            continue
        try:
            if int(block.get("PERCENT-COMPLETE", "0")) >= 100:
                continue
        except ValueError:
            pass
        summary = unescape(block.get("SUMMARY", "")).strip() or "(senza titolo)"
        summary = summary.replace("\t", " ").replace("\n", " ")
        due_dt = None
        due_label = "senza scadenza"
        try:
            due_value, date_only = parse_time(block, "DUE")
        except (ValueError, TypeError):
            due_value, date_only = None, False
        if due_value is not None:
            if date_only:
                due_dt = dt.datetime.combine(due_value, dt.time.min).astimezone()
                due_label = due_value.isoformat()
                overdue = due_value < now.date()
            else:
                due_dt = due_value
                due_label = f"{due_value:%Y-%m-%d %H:%M}"
                overdue = due_dt < now
            if overdue:
                due_label += " (scaduto)"
        rows.append((due_dt is None, due_dt or dt.datetime.max.replace(tzinfo=dt.timezone.utc), summary.lower(), due_label, summary))
    if not rows:
        print("nessun task aperto")
    else:
        for _, _, _, due_label, summary in sorted(rows):
            print(f"{due_label}\t{summary}")
PY
    ;;

  *)
    usage
    exit 1
    ;;
esac
