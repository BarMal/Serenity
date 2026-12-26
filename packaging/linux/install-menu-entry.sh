#!/usr/bin/env bash
# Adds Serenity to your applications menu and to "Open with", for the folder this script is in:
#   ./install-menu-entry.sh            add it, or point it here again after moving the folder
#   ./install-menu-entry.sh --remove   take it away
# It writes only to your own home, and does not make Serenity the default for any file.
set -euo pipefail

here="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
data="${XDG_DATA_HOME:-$HOME/.local/share}"
entry="$data/applications/serenity.desktop"
icon="$data/icons/hicolor/256x256/apps/serenity.png"

refresh() {
  if command -v update-desktop-database >/dev/null; then
    update-desktop-database -q "$data/applications" || true
  fi
}

case "${1:-}" in
  --remove)
    rm -f "$entry" "$icon"
    refresh
    echo "Serenity is no longer in your applications menu."
    exit 0
    ;;
  "") ;;
  *)
    echo "usage: $0 [--remove]" >&2
    exit 2
    ;;
esac

launcher="$here/bin/Serenity"
if [[ "$launcher" == *[\"\`\$\\]* || "$launcher" == *$'\n'* ]]; then
  echo "A menu entry cannot name a folder with \", \`, \$ or \\ in it. Please move Serenity from: $here" >&2
  exit 1
fi

mkdir -p "$(dirname "$entry")" "$(dirname "$icon")"
cp "$here/share/icons/hicolor/256x256/apps/serenity.png" "$icon"
while IFS= read -r line; do
  case "$line" in
    Exec=*) printf 'Exec="%s" %%F\n' "${launcher//%/%%}" ;;
    *) printf '%s\n' "$line" ;;
  esac
done <"$here/share/applications/serenity.desktop" >"$entry"
refresh
echo "Serenity is in your applications menu."
