set -euo pipefail

[ "$#" -gt 0 ] || { echo "uso: homelab-checksum <file...>" >&2; exit 1; }
sha256sum "$@"
