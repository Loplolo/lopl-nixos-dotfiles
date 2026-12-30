set -euo pipefail

case "${1:-}" in
  password | pass)
    len="${2:-24}"
    case "$len" in '' | *[!0-9]*) echo "len non valido" >&2; exit 1 ;; esac
    openssl rand -base64 $((len * 2)) | tr -dc 'A-Za-z0-9' | head -c "$len"
    echo
    ;;
  hex)
    bytes="${2:-16}"
    case "$bytes" in '' | *[!0-9]*) echo "bytes non valido" >&2; exit 1 ;; esac
    openssl rand -hex "$bytes"
    ;;
  uuid)
    uuidgen
    ;;
  *)
    echo "uso: homelab-gen {password [len]|hex [bytes]|uuid}" >&2
    exit 1
    ;;
esac
