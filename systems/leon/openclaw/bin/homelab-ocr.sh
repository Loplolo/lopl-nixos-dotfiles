set -euo pipefail

img="${1:?immagine mancante}"
lang="${2:-eng}"
[ -r "$img" ] || { echo "file non leggibile: $img" >&2; exit 1; }
tesseract "$img" stdout -l "$lang"
