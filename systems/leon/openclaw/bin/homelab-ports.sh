set -euo pipefail

{
  ss -Hltn 2>/dev/null | awk '{print "tcp", $4}'
  ss -Hlun 2>/dev/null | awk '{print "udp", $4}'
} | sort -u | while read -r proto addr; do
  port="${addr##*:}"
  host="${addr%:*}"
  case "$host" in
    127.* | "[::1]" | "::1") tag="loopback" ;;
    100.* | "[fd7a:115c:a1e0:"*) tag="tailscale" ;;
    0.0.0.0 | "*" | "[::]" | "::") tag="EXPOSED" ;;
    *) tag="other" ;;
  esac
  printf '%-9s %-4s %-6s %s\n' "$tag" "$proto" "$port" "$addr"
done | sort

echo "firewall: nftables=$(systemctl is-active nftables.service 2>/dev/null || echo unknown)"
