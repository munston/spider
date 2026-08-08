#!/usr/bin/env sh
set -eu

GIZMOS=$(CDPATH= cd -- "$(dirname -- "$0")" && pwd)
MACHINE="$GIZMOS/machine.gizmo"
ELLIOT="$MACHINE/elliot.sh"

remove_dir() {
  if [ -d "$1" ]; then
    rm -rf "$1"
    echo "removed transient: ${1#"$GIZMOS"/}"
  fi
}

remove_file() {
  if [ -f "$1" ]; then
    rm -f "$1"
    echo "removed transient: ${1#"$GIZMOS"/}"
  fi
}

clean_transient_state() {
  remove_dir "$GIZMOS/agent-sandbox/run/layer/workspace"

  find "$GIZMOS" -type d -name 'mailbox-orphan-backup-*' -print |
  while IFS= read -r dir; do
    remove_dir "$dir"
  done

  find "$GIZMOS" -type d \( \
    -name '.wires-cabal' -o \
    -name '.wires-verification' -o \
    -name '.onepush' -o \
    -name '.onepush-bootstrap' -o \
    -name 'dist-newstyle' \
  \) -print |
  while IFS= read -r dir; do
    remove_dir "$dir"
  done

  find "$GIZMOS" -type f \( \
    -name 'documentation.stamp' -o \
    -name 'cabal.project.local' -o \
    -name 'cabal-raw.log' \
  \) -print |
  while IFS= read -r file; do
    remove_file "$file"
  done
}

echo "uninstalling additional gizmos via elliot"
for dir in "$GIZMOS"/*; do
  [ -d "$dir" ] || continue
  base=$(basename "$dir")
  case "$base" in
    machine.gizmo|inbox) continue ;;
  esac
  gzbase=${base%.gizmo}
  [ -f "$dir/$gzbase.gadgets" ] || continue
  while IFS= read -r gadget; do
    [ -n "$gadget" ] || continue
    echo "  elliot uninstall: $base gadget $gadget"
    sh "$ELLIOT" --authority "$dir/$gzbase.gadgets" --target "$gadget" uninstall
  done <<EOF_GADGETS
$(grep '^gadget ' "$dir/$gzbase.gadgets" | awk '{print $2}')
EOF_GADGETS
done

echo "uninstalling machine.gizmo via elliot"
sh "$ELLIOT" --target self uninstall
sh "$ELLIOT" uninstall

clean_transient_state

echo "uninstalled $(basename "$GIZMOS")"
