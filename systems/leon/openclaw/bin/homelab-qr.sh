set -euo pipefail

text="${1:?testo mancante}"
outdir="${OPENCLAW_QR_DIR:-/var/lib/openclaw/qr}"
mkdir -p "$outdir"
f="$outdir/qr-$(printf '%s' "$text" | sha256sum | cut -c1-12).png"
qrencode -o "$f" -s 6 -m 2 "$text"
printf '%s\n' "$f"
