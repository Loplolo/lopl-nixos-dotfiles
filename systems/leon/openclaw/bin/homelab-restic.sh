set -euo pipefail

f=/var/lib/openclaw/restic-audit.json
[ -r "$f" ] || { echo "report restic non disponibile"; exit 1; }
jq -r '"snapshots: \(.snapshot_count) | ultimo: \(.latest_snapshot // "nessuno") | generato: \(.generated)"' "$f"
