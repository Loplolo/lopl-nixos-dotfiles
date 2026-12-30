set -euo pipefail

: "${MICROBIN_URL:?MICROBIN_URL non impostata}"

base="${MICROBIN_URL%/}"
authopt=()
if [ -n "${MICROBIN_USER:-}" ] && [ -n "${MICROBIN_PASSWORD:-}" ]; then
  authopt=(-u "$MICROBIN_USER:$MICROBIN_PASSWORD")
fi

case "${1:-}" in
  create)
    if [ "${2:-}" = "--file" ]; then
      file="${3:?file mancante}"
      curl -fsS "${authopt[@]}" -F "file=@$file" "$base/api/paste"
    else
      text="${2:?testo mancante}"
      curl -fsS "${authopt[@]}" -F "content=$text" "$base/api/paste"
    fi
    ;;
  *)
    echo "uso: homelab-microbin create [--file <f>] <testo>" >&2
    exit 1
    ;;
esac
