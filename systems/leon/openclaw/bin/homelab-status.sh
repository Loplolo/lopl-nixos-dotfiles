set -euo pipefail

secs=$(cut -d. -f1 /proc/uptime)
printf 'leon up %dd %dh, load %s\n' \
  "$((secs / 86400))" "$((secs % 86400 / 3600))" "$(cut -d' ' -f1-3 /proc/loadavg)"

free -h | awk '/^Mem:/ {gsub(/i/,"",$3); gsub(/i/,"",$2); printf "mem %s used / %s total\n", $3, $2}'

for m in / /var/lib /mnt/storage; do
  if mountpoint -q "$m" 2>/dev/null; then
    df -h --output=used,size,pcent "$m" | tail -n1 | awk -v m="$m" '{printf "%s: %s / %s (%s)\n", m, $1, $2, $3}'
  else
    printf '%s: not mounted\n' "$m"
  fi
done

failed=$(systemctl --failed --no-legend --plain 2>/dev/null | awk '{print $1}' | tr '\n' ' ' || true)
[ -z "$failed" ] && echo "failed units: none" || echo "failed units: $failed"

for u in caddy phpfpm-nextcloud postgresql redis-nextcloud coolwsd forgejo \
  immich-server navidrome adguardhome syncthing tailscaled sshd; do
  s=$(systemctl is-active "$u.service" 2>/dev/null || true)
  [ "$s" = "active" ] || echo "down: $u ($s)"
done

if command -v tailscale >/dev/null 2>&1; then
  ts=$(tailscale status --json 2>/dev/null || true)
  if [ -n "$ts" ]; then
    peers=$(printf '%s' "$ts" | jq -r '[.Peer[]? | select(.Online)] | length' 2>/dev/null || printf '?')
    selfhost=$(printf '%s' "$ts" | jq -r '.Self.DNSName // .Self.HostName // "leon"' 2>/dev/null || printf 'leon')
    echo "tailscale: $selfhost, $peers peers online"
  else
    echo "tailscale: unavailable (tailscaled=$(systemctl is-active tailscaled.service 2>/dev/null || echo unknown))"
  fi
else
  echo "tailscale: cli unavailable"
fi

for spec in \
  "nextcloud http://127.0.0.1:8081/status.php" \
  "immich http://127.0.0.1:2283/api/server/ping" \
  "microbin http://127.0.0.1:8125/" \
  "syncthing http://127.0.0.1:8384/rest/noauth/health" \
  "navidrome http://127.0.0.1:4533/rest/ping" \
  "homeassistant http://127.0.0.1:8123/" \
  "adguard http://127.0.0.1:3001/"; do
  name=${spec%% *}
  url=${spec#* }
  code=$(curl -sS -o /dev/null -w '%{http_code}' --max-time 10 "$url" 2>/dev/null || printf '000')
  if [ "$code" != "000" ]; then echo "ok: $name ($code)"; else echo "down: $name"; fi
done

conf=$(find /home/lopl/Documents/Notes -name '*.sync-conflict-*' 2>/dev/null | wc -l || true)
if [ "$conf" -gt 0 ]; then echo "sync-conflicts: $conf in Documents/Notes"; else echo "sync-conflicts: 0"; fi
