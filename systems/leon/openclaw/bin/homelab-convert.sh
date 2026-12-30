set -euo pipefail

out=/var/lib/openclaw/output
mkdir -p "$out"

case "${1:-}" in
  image)
    in="${2:?input mancante}"
    outname="${3:-$(basename "${in%.*}").jpg}"
    magick "$in" -resize '1600x1600>' -quality 80 "$out/$outname"
    printf '%s\n' "$out/$outname"
    ;;
  gif)
    in="${2:?video mancante}"
    outname="${3:-$(basename "${in%.*}").gif}"
    ffmpeg -y -loglevel error -i "$in" \
      -vf "fps=12,scale=480:-1:flags=lanczos,split[s0][s1];[s0]palettegen[p];[s1][p]paletteuse" \
      "$out/$outname"
    printf '%s\n' "$out/$outname"
    ;;
  org)
    in="${2:?file mancante}"
    fmt="${3:-md}"
    base=$(basename "${in%.*}")
    case "$fmt" in
      md)
        pandoc -f org -t gfm -o "$out/$base.md" "$in"
        printf '%s\n' "$out/$base.md"
        ;;
      html)
        pandoc -f org -t html5 -s -o "$out/$base.html" "$in"
        printf '%s\n' "$out/$base.html"
        ;;
      *)
        echo "formato non supportato (md|html)" >&2
        exit 1
        ;;
    esac
    ;;
  *)
    echo "uso: homelab-convert {image <in> [out]|gif <video> [out]|org <in> [md|html]}" >&2
    exit 1
    ;;
esac
