set -euo pipefail

NOTES=/home/lopl/Documents/Notes

resolve() {
  local p="$1" abs
  abs=$(realpath -m "$NOTES/$p" 2>/dev/null || true)
  case "$abs" in
    "$NOTES"/*) printf '%s\n' "$abs" ;;
    *) echo "path outside Notes" >&2; exit 1 ;;
  esac
}

case "${1:-}" in
  search)
    rg -i --no-heading "${2:?termine mancante}" "$NOTES" || true
    ;;
  list)
    if [ -n "${2:-}" ]; then
      find "$NOTES" -maxdepth 1 -name "${2}*.org" -printf '%f\n' 2>/dev/null | sort || true
    else
      find "$NOTES" -maxdepth 1 -name '*.org' -printf '%f\n' 2>/dev/null | sort || true
    fi
    ;;
  read)
    f=$(resolve "${2:?file mancante}")
    [ -f "$f" ] || { echo "not found: ${2}" >&2; exit 1; }
    cat "$f"
    ;;
  todo)
    rg -N '^\*+ TODO' "$NOTES/TODO.org" 2>/dev/null || true
    ;;
  append)
    name="${2:?nome file mancante}"
    shift 2
    [ "$#" -gt 0 ] || { echo "testo mancante" >&2; exit 1; }
    text="$*"
    case "$name" in
      TODO.org | spese.org | inbox/*.org) ;;
      *)
        echo "file non consentito: $name (ammessi: TODO.org, spese.org, inbox/*.org)" >&2
        exit 1
        ;;
    esac
    printf '%s\n' "$text" >> "$NOTES/$name"
    echo "ok: $name"
    ;;
  *)
    echo "uso: homelab-notes {search <t>|list [p]|read <f>|todo|append <file> <testo>}" >&2
    exit 1
    ;;
esac
