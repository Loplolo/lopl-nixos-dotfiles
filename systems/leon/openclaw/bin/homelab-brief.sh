set -euo pipefail

echo "Agenda (prossimi 60 giorni):"
homelab-nc cal 60 || echo "agenda non disponibile"
echo
echo "Task aperti:"
homelab-nc tasks || echo "task non disponibili"
echo
echo "TODO aperti:"
todo=$(grep -hE '^\*+ TODO' /home/lopl/Documents/Notes/TODO.org 2>/dev/null | head -20 || true)
if [ -n "$todo" ]; then
  printf '%s\n' "$todo"
else
  echo "nessun TODO"
fi
