set -euo pipefail

loc="${1:-}"
curl -fsS --max-time 15 "https://wttr.in/${loc// /+}?format=3" || true
echo
j1=$(curl -fsS --max-time 15 "https://wttr.in/${loc// /+}?format=j1" 2>/dev/null || true)
lat=$(printf '%s' "$j1" | jq -r '.nearest_area[0].latitude // empty' 2>/dev/null || true)
lon=$(printf '%s' "$j1" | jq -r '.nearest_area[0].longitude // empty' 2>/dev/null || true)
if [ -n "$lat" ] && [ -n "$lon" ]; then
  curl -fsS --max-time 15 \
    "https://air-quality-api.open-meteo.com/v1/air-quality?latitude=$lat&longitude=$lon&current=us_aqi,pm2_5,pm10" \
    | jq -r '.current | "aria: AQI \(.us_aqi) | PM2.5 \(.pm2_5) | PM10 \(.pm10)"' || true
fi
