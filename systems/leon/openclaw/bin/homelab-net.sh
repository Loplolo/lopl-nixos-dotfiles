set -euo pipefail

case "${1:-}" in
  ping)
    host="${2:-1.1.1.1}"
    case "$host" in
      *[!A-Za-z0-9.:-]*) echo "host non valido" >&2; exit 1 ;;
    esac
    ping -c 4 -W 5 "$host"
    ;;
  speedtest)
    speedtest-cli --simple
    ;;
  *)
    echo "uso: homelab-net {ping [host]|speedtest}" >&2
    exit 1
    ;;
esac
