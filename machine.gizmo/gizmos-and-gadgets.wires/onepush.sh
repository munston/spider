#!/usr/bin/env sh
set -eu

ROOT=$(CDPATH= cd -- "$(dirname -- "$0")" && pwd)
AUTH="$ROOT/../machine.gadgets"
RUNTIME="$ROOT/bin/gizmo-runtime"
GADGET=gizmos-and-gadgets
PROJECTS="$ROOT/projects"

case "$(uname -s 2>/dev/null || echo unknown)" in
  MINGW*|MSYS*|CYGWIN*) EXE_SUFFIX=".exe" ;;
  *) EXE_SUFFIX="" ;;
esac

while [ $# -gt 0 ]; do
  case "$1" in
    --install-only) shift ;;
    --buttons)
      shift
      shift
      ;;
    *)
      echo "unsupported option: $1"
      echo "allowed options are --install-only and --buttons <path>"
      exit 1
      ;;
  esac
done

all_host_tools_fresh() {
  [ -x "$RUNTIME$EXE_SUFFIX" ] || return 1
  "$RUNTIME$EXE_SUFFIX" bin-fresh "$AUTH" "$GADGET" operations-hs >/dev/null 2>&1 || return 1
  "$RUNTIME$EXE_SUFFIX" bin-fresh "$AUTH" "$GADGET" merlin >/dev/null 2>&1 || return 1
  "$RUNTIME$EXE_SUFFIX" bin-fresh "$AUTH" "$GADGET" gizmo-runtime >/dev/null 2>&1 || return 1
}

mkdir -p "$ROOT/bin"

if all_host_tools_fresh; then
  echo "skip gizmos-and-gadgets host tools: install freshness ok"
  exit 0
fi

echo "building gizmos-and-gadgets host tools: stale or missing"
WIRES="$ROOT/../self.wires/bin/wires$EXE_SUFFIX"
if [ ! -x "$WIRES" ]; then
  echo "wires executable not found: $WIRES" >&2
  exit 1
fi
"$WIRES" cabal-exec build-exe "$PROJECTS" \
  --copy operations-hs "$ROOT/bin" \
  --copy merlin "$ROOT/bin" \
  --copy gizmo-runtime "$ROOT/bin"