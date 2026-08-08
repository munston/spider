#!/usr/bin/env sh
# WRITE-PROTECTED - do not edit. Governed by write-protected-file-do-not-edit.txt (rule 4).
# This installer must remain install-only: every onepush call below passes --install-only.
# Do not add test/document phases here; use Elliot for full onepush when evidence is required.
set -eu

GIZMOS=$(CDPATH= cd -- "$(dirname -- "$0")" && pwd)
MACHINE="$GIZMOS/machine.gizmo"
ELLIOT="$MACHINE/elliot.bat"

echo "[1/3] wires installer"
sh "$MACHINE/self.wires/installer.sh"

echo "[2/3] gizmos-and-gadgets onepush --install-only"
sh "$MACHINE/gizmos-and-gadgets.wires/onepush.sh" --install-only

echo "[2b/3] elliot onepush --install-only"
sh "$MACHINE/elliot.wires/onepush.sh" --install-only

echo "[3/3] additional gizmos via elliot"
for dir in "$GIZMOS"/*; do
  [ -d "$dir" ] || continue
  base=$(basename "$dir")
  case "$base" in
    machine.gizmo|inbox) continue ;;
  esac
  gzbase=${base%.gizmo}
  [ -f "$dir/$gzbase.gadgets" ] || continue
  # Drive every gadget declared in the authority, not just the
  # gizmo-named one (multi-gadget gizmos like nvidia carry siblings).
  grep '^gadget ' "$dir/$gzbase.gadgets" | while read -r _ gadget _; do
    echo "  elliot onepush: $base gadget $gadget"
    sh "$ELLIOT" --authority "$dir/$gzbase.gadgets" --target "$gadget" onepush --install-only
  done
done

echo "installed $(basename "$GIZMOS")"
