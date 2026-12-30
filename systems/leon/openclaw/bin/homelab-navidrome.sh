set -euo pipefail

: "${NAVIDROME_URL:?NAVIDROME_URL non impostata}"
: "${NAVIDROME_API_KEY:?NAVIDROME_API_KEY non impostata}"

base="${NAVIDROME_URL%/}"
common=(--data "apiKey=$NAVIDROME_API_KEY" --data "v=1.16.1" --data "c=openclaw" --data "f=json")

api() {
  local ep="$1"
  shift
  curl -fsS -G "$base/rest/$ep" "${common[@]}" "$@"
}

require_ok() {
  local resp="$1"
  if ! printf '%s' "$resp" | jq -e '."subsonic-response".status == "ok"' >/dev/null; then
    printf '%s' "$resp" | jq -r '."subsonic-response".error.message // "richiesta Navidrome fallita"' >&2
    exit 1
  fi
}

save_queue_ids() {
  [ "$#" -gt 0 ] || { echo "servono id canzone" >&2; return 1; }
  local args=() i
  for i in "$@"; do args+=(--data-urlencode "id=$i"); done
  api savePlayQueue "${args[@]}" --data-urlencode "current=$1" >/dev/null
}

recent_songs() {
  local want="${1:-10}" scan_albums aid
  case "$want" in '' | *[!0-9]* | 0)
    echo "numero non valido: $want" >&2
    return 1
    ;;
  esac
  scan_albums=$((want + 5))
  [ "$scan_albums" -le 60 ] || scan_albums=60
  local albums
  albums=$(api getAlbumList2 --data "type=recent" --data "size=$scan_albums" \
    | jq -r '."subsonic-response".albumList2.album[]?.id // empty')
  local -a lines=()
  if [ -n "$albums" ]; then
    mapfile -t lines < <(
      while IFS= read -r aid; do
        [ -n "$aid" ] || continue
        api getAlbum --data-urlencode "id=$aid" \
          | jq -r '."subsonic-response".album.song[]?
              | select(.played != null and .played != "")
              | [.played, .id, .title, (.artist // ""), (.album // "")] | @tsv'
      done <<< "$albums" | sort -r
    )
  fi
  if [ "${#lines[@]}" -eq 0 ]; then
    echo "nessun brano ascoltato"
    return 0
  fi
  local i=0
  while [ "$i" -lt "${#lines[@]}" ] && [ "$i" -lt "$want" ]; do
    printf '%s\n' "${lines[$i]}"
    i=$((i + 1))
  done
}

sub="${1:-}"
case "$sub" in
  search)
    q="${2:?query mancante}"
    api search3 \
      --data-urlencode "query=$q" \
      --data "artistCount=3" --data "albumCount=5" --data "songCount=10" \
      | jq -r '
        ."subsonic-response" as $r
        | ($r.searchResult3 // {}) as $s
        | (($s.artist // [])[]? | "artist\t\(.id)\t\(.name)"),
          (($s.album // [])[]? | "album\t\(.id)\t\(.name)\(if .artist then " - " + .artist else "" end)"),
          (($s.song // [])[]? | "song\t\(.id)\t\(.title)\(if .artist then " - " + .artist else "" end)")'
    ;;

  albums)
    type_arg="${2:-newest}"
    size="${3:-25}"
    case "$size" in '' | *[!0-9]* | 0) echo "numero non valido: $size" >&2; exit 1 ;; esac
    case "$type_arg" in
      recent | recently-played) type=recent ;;
      newest | recently-added) type=newest ;;
      frequent | most-played) type=frequent ;;
      random) type=random ;;
      starred | favorites | favourites) type=starred ;;
      artist | alpha | alphabetical) type=alphabeticalByArtist ;;
      name | alphabetical-name) type=alphabeticalByName ;;
      highest | top) type=highest ;;
      *)
        echo "tipo non valido: $type_arg" >&2
        exit 1
        ;;
    esac
    resp=$(api getAlbumList2 --data "type=$type" --data "size=$size")
    require_ok "$resp"
    printf '%s' "$resp" | jq -r '
      ."subsonic-response".albumList2.album[]?
      | "\(.id)\t\(.name)\t\(.artist // "")\t\(.year // "")\t\(.playCount // 0)\t\(.played // "")"'
    ;;

  album)
    id="${2:?album id mancante}"
    resp=$(api getAlbum --data-urlencode "id=$id")
    require_ok "$resp"
    printf '%s' "$resp" | jq -r '
      def fmt: (. // 0) as $s | "\($s / 60 | floor):\($s % 60 | tostring | if length < 2 then "0" + . else . end)";
      ."subsonic-response".album as $a
      | "album: \($a.name)\nid: \($a.id)\nartista: \($a.artist // $a.displayArtist // "")\nanno: \($a.year // "")\nbrani: \($a.songCount // 0)\ndurata: \($a.duration | fmt)\nriproduzioni: \($a.playCount // 0)\nultima: \($a.played // "")",
        ($a.song[]? | "\(.id)\t\(.track // 0)\t\(.title)\t\(.duration | fmt)")'
    ;;

  artists)
    limit="${2:-100}"
    case "$limit" in '' | *[!0-9]* | 0) echo "numero non valido: $limit" >&2; exit 1 ;; esac
    resp=$(api getArtists)
    require_ok "$resp"
    printf '%s' "$resp" | jq -r --argjson n "$limit" '
      [."subsonic-response".artists.index[]?.artist[]?
       | "\(.id)\t\(.name)\t\(.albumCount // 0) album"][0:$n][]'
    ;;

  artist)
    id="${2:?artist id mancante}"
    resp=$(api getArtist --data-urlencode "id=$id")
    require_ok "$resp"
    printf '%s' "$resp" | jq -r '
      ."subsonic-response".artist as $a
      | "artista: \($a.name)\nid: \($a.id)\nalbum: \($a.albumCount // 0)",
        ($a.album[]? | "\(.id)\t\(.name)\t\(.year // "")\t\(.playCount // 0)\t\(.played // "")")'
    ;;

  top)
    artist="${2:?artista mancante}"
    count="${3:-10}"
    case "$count" in '' | *[!0-9]* | 0) echo "numero non valido: $count" >&2; exit 1 ;; esac
    resp=$(api getTopSongs --data-urlencode "artist=$artist" --data "count=$count")
    require_ok "$resp"
    printf '%s' "$resp" | jq -r '
      def fmt: (. // 0) as $s | "\($s / 60 | floor):\($s % 60 | tostring | if length < 2 then "0" + . else . end)";
      ."subsonic-response".topSongs.song[]? | "\(.id)\t\(.title)\t\(.artist // "")\t\(.duration | fmt)"'
    ;;

  song)
    id="${2:?song id mancante}"
    resp=$(api getSong --data-urlencode "id=$id")
    require_ok "$resp"
    printf '%s' "$resp" | jq -r '
      def fmt: (. // 0) as $s | "\($s / 60 | floor):\($s % 60 | tostring | if length < 2 then "0" + . else . end)";
      ."subsonic-response".song as $s
      | "id: \($s.id)\ntitolo: \($s.title)\nartista: \($s.artist // "")\nalbum: \($s.album // "")\nalbumId: \($s.albumId // "")\nartistaId: \($s.artistId // "")\nanno: \($s.year // "")\ndurata: \($s.duration | fmt)\nriproduzioni: \($s.playCount // 0)\nultima: \($s.played // "")\npreferito: \(if $s.starred then "sì" else "no" end)"'
    ;;

  random)
    count="${2:-10}"
    case "$count" in '' | *[!0-9]* | 0) echo "numero non valido: $count" >&2; exit 1 ;; esac
    resp=$(api getRandomSongs --data "size=$count")
    require_ok "$resp"
    printf '%s' "$resp" | jq -r '
      def fmt: (. // 0) as $s | "\($s / 60 | floor):\($s % 60 | tostring | if length < 2 then "0" + . else . end)";
      ."subsonic-response".randomSongs.song[]? | "\(.id)\t\(.title)\t\(.artist // "")\t\(.album // "")\t\(.duration | fmt)"'
    ;;

  starred)
    resp=$(api getStarred2)
    require_ok "$resp"
    out=$(printf '%s' "$resp" | jq -r '
      ."subsonic-response".starred2 as $s
      | if (($s.artist // []) | length) + (($s.album // []) | length) + (($s.song // []) | length) == 0
        then "nessun preferito"
        else
          (($s.artist // [])[]? | "artist\t\(.id)\t\(.name)"),
          (($s.album // [])[]? | "album\t\(.id)\t\(.name)\(if .artist then " - " + .artist else "" end)"),
          (($s.song // [])[]? | "song\t\(.id)\t\(.title)\(if .artist then " - " + .artist else "" end)")
        end')
    printf '%s\n' "$out"
    ;;

  star | unstar)
    kind="${2:?tipo mancante (song|album|artist)}"
    shift 2
    [ "$#" -gt 0 ] || { echo "servono id" >&2; exit 1; }
    case "$kind" in
      song | songs) param=id ;;
      album | albums) param=albumId ;;
      artist | artists) param=artistId ;;
      *)
        echo "tipo non valido: $kind" >&2
        exit 1
        ;;
    esac
    for id in "$@"; do
      resp=$(api "$sub" --data-urlencode "$param=$id")
      require_ok "$resp"
    done
    if [ "$sub" = "star" ]; then verb=aggiunti; else verb=rimossi; fi
    echo "preferiti $verb: $kind ($#)"
    ;;

  recent | recently-played)
    recent_songs "${2:-10}"
    ;;

  last | last-played)
    recent_songs 1
    ;;

  now | now-playing)
    resp=$(api getNowPlaying)
    require_ok "$resp"
    out=$(printf '%s' "$resp" | jq -r '
      ."subsonic-response".nowPlaying.entry[]?
      | "\(.username // "")\t\(.playerName // "")\t\(.title // "")\(if .artist then " - " + .artist else "" end)\(if .album then " [" + .album + "]" else "" end)\t\(.minutesAgo // 0)m fa"')
    if [ -n "$out" ]; then printf '%s\n' "$out"; else echo "nessun brano in riproduzione"; fi
    ;;

  queue)
    act="${2:-get}"
    case "$act" in
      get)
        resp=$(api getPlayQueue)
        require_ok "$resp"
        printf '%s' "$resp" | jq -r '
          ."subsonic-response".playQueue as $q
          | if (($q.entry // []) | length) == 0
            then "queue vuota"
            else ($q.entry | to_entries[] | "\(if .value.id == $q.current then "*" else " " end)\t\(.key)\t\(.value.id)\t\(.value.title)\(if .value.artist then " - " + .value.artist else "" end)")
            end'
        ;;
      clear)
        api savePlayQueue >/dev/null
        echo "queue svuotata"
        ;;
      set)
        shift 2 || true
        save_queue_ids "$@"
        echo "queue aggiornata ($# brani)"
        ;;
      add)
        shift 2 || true
        [ "$#" -gt 0 ] || { echo "servono id canzone" >&2; exit 1; }
        existing=$(api getPlayQueue | jq -r '."subsonic-response".playQueue.entry[]?.id // empty')
        ids=()
        if [ -n "$existing" ]; then
          mapfile -t ids <<< "$existing"
        fi
        ids+=("$@")
        save_queue_ids "${ids[@]}"
        echo "queue aggiornata (${#ids[@]} brani)"
        ;;
      album)
        id="${3:?album id mancante}"
        resp=$(api getAlbum --data-urlencode "id=$id")
        require_ok "$resp"
        mapfile -t ids < <(printf '%s' "$resp" | jq -r '."subsonic-response".album.song[]?.id // empty')
        [ "${#ids[@]}" -gt 0 ] && [ -n "${ids[0]:-}" ] || { echo "album senza brani" >&2; exit 1; }
        save_queue_ids "${ids[@]}"
        echo "queue aggiornata (${#ids[@]} brani da album $id)"
        ;;
      playlist)
        id="${3:?playlist id mancante}"
        resp=$(api getPlaylist --data-urlencode "id=$id")
        require_ok "$resp"
        mapfile -t ids < <(printf '%s' "$resp" | jq -r '."subsonic-response".playlist.entry[]?.id // empty')
        [ "${#ids[@]}" -gt 0 ] && [ -n "${ids[0]:-}" ] || { echo "playlist senza brani" >&2; exit 1; }
        save_queue_ids "${ids[@]}"
        echo "queue aggiornata (${#ids[@]} brani da playlist $id)"
        ;;
      *)
        echo "uso: homelab-navidrome queue {get|set <id>...|add <id>...|album <albumId>|playlist <playlistId>|clear}" >&2
        exit 1
        ;;
    esac
    ;;

  playlist)
    act="${2:-list}"
    case "$act" in
      list)
        resp=$(api getPlaylists)
        require_ok "$resp"
        printf '%s' "$resp" | jq -r '."subsonic-response".playlists.playlist[]? | "\(.id)\t\(.name)\t\(.songCount // 0) brani"'
        ;;
      show)
        id="${3:?playlistId mancante}"
        resp=$(api getPlaylist --data-urlencode "id=$id")
        require_ok "$resp"
        printf '%s' "$resp" | jq -r '
          def fmt: (. // 0) as $s | "\($s / 60 | floor):\($s % 60 | tostring | if length < 2 then "0" + . else . end)";
          ."subsonic-response".playlist as $p
          | "playlist: \($p.name) (\($p.songCount // 0) brani)",
            ($p.entry // [] | to_entries[] | "\(.key)\t\(.value.id)\t\(.value.title)\(if .value.artist then " - " + .value.artist else "" end)\t\(.value.duration | fmt)")'
        ;;
      create)
        name="${3:?nome mancante}"
        shift 3 || true
        song_ids=()
        album_id=""
        while [ "$#" -gt 0 ]; do
          case "$1" in
            --album)
              album_id="${2:?album id mancante}"
              shift 2
              ;;
            *)
              song_ids+=("$1")
              shift
              ;;
          esac
        done
        if [ -n "$album_id" ]; then
          resp=$(api getAlbum --data-urlencode "id=$album_id")
          require_ok "$resp"
          mapfile -t album_songs < <(printf '%s' "$resp" | jq -r '."subsonic-response".album.song[]?.id // empty')
          song_ids=("${album_songs[@]}" "${song_ids[@]}")
        fi
        args=()
        for i in "${song_ids[@]}"; do args+=(--data-urlencode "songId=$i"); done
        resp=$(api createPlaylist --data-urlencode "name=$name" "${args[@]}")
        require_ok "$resp"
        printf '%s' "$resp" | jq -r '."subsonic-response".playlist.id // "creata"'
        ;;
      add)
        id="${3:?playlistId mancante}"
        shift 3 || true
        song_ids=()
        album_id=""
        while [ "$#" -gt 0 ]; do
          case "$1" in
            --album)
              album_id="${2:?album id mancante}"
              shift 2
              ;;
            *)
              song_ids+=("$1")
              shift
              ;;
          esac
        done
        if [ -n "$album_id" ]; then
          resp=$(api getAlbum --data-urlencode "id=$album_id")
          require_ok "$resp"
          mapfile -t album_songs < <(printf '%s' "$resp" | jq -r '."subsonic-response".album.song[]?.id // empty')
          song_ids=("${album_songs[@]}" "${song_ids[@]}")
        fi
        [ "${#song_ids[@]}" -gt 0 ] || { echo "servono song id o --album" >&2; exit 1; }
        args=()
        for i in "${song_ids[@]}"; do args+=(--data-urlencode "songIdToAdd=$i"); done
        resp=$(api updatePlaylist --data-urlencode "playlistId=$id" "${args[@]}")
        require_ok "$resp"
        echo "aggiunti ${#song_ids[@]} brani alla playlist $id"
        ;;
      remove)
        id="${3:?playlistId mancante}"
        shift 3 || true
        [ "$#" -gt 0 ] || { echo "servono indici canzone" >&2; exit 1; }
        args=()
        for i in "$@"; do args+=(--data-urlencode "songIndexToRemove=$i"); done
        resp=$(api updatePlaylist --data-urlencode "playlistId=$id" "${args[@]}")
        require_ok "$resp"
        echo "rimossi dalla playlist $id"
        ;;
      rename)
        id="${3:?playlistId mancante}"
        name="${4:?nuovo nome mancante}"
        resp=$(api updatePlaylist --data-urlencode "playlistId=$id" --data-urlencode "name=$name")
        require_ok "$resp"
        echo "playlist rinominata: $id -> $name"
        ;;
      delete)
        id="${3:?playlistId mancante}"
        [ "${4:-}" = "--confirm" ] || { echo "conferma richiesta: homelab-navidrome playlist delete <id> --confirm" >&2; exit 1; }
        resp=$(api deletePlaylist --data-urlencode "id=$id")
        require_ok "$resp"
        echo "playlist $id eliminata"
        ;;
      *)
        echo "uso: homelab-navidrome playlist {list|show <id>|create <nome> [--album <albumId>] [songId...]|add <id> [--album <albumId>] [songId...]|remove <id> <index...>|rename <id> <nuovo>|delete <id> --confirm}" >&2
        exit 1
        ;;
    esac
    ;;

  upload)
    file="${2:?file mancante}"
    subdir="${3:-}"
    [ -r "$file" ] || { echo "file non leggibile: $file" >&2; exit 1; }
    root="/mnt/media/music"
    if [ -n "$subdir" ]; then
      case "$subdir" in
        /* | *..*)
          echo "sottocartella non valida: $subdir" >&2
          exit 1
          ;;
      esac
      dir="$root/$subdir"
      mkdir -p "$dir"
    else
      dir="$root"
    fi
    dest="$dir/$(basename "$file")"
    [ -e "$dest" ] && { echo "esiste già: $dest" >&2; exit 1; }
    cp "$file" "$dest"
    api startScan >/dev/null
    echo "caricato: $dest"
    ;;

  scan)
    if [ "${2:-start}" = "status" ]; then
      resp=$(api getScanStatus)
      require_ok "$resp"
      printf '%s' "$resp" | jq -r '."subsonic-response".scanStatus | "scansione: \(.scanning)\tbrani: \(.count)"'
    else
      api startScan >/dev/null
      echo "rescan avviato"
    fi
    ;;

  *)
    echo "uso: homelab-navidrome {search <q>|albums [tipo] [N]|album <id>|artists [N]|artist <id>|top <artista> [N]|song <id>|random [N]|starred|star|unstar <song|album|artist> <id...>|recent [N]|last|now|queue ...|playlist ...|upload <file> [sottocartella]|scan [status]}" >&2
    exit 1
    ;;
esac
