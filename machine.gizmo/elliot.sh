#!/usr/bin/env sh
set -eu
ROOT=$(CDPATH= cd -- "$(dirname -- "$0")" && pwd)
AUTH="$ROOT/machine.gadgets"
RUNTIME="$ROOT/gizmos-and-gadgets.wires/bin/gizmo-runtime"
[ -x "$RUNTIME" ] || { echo "gizmo-runtime not installed: $RUNTIME" >&2; exit 1; }
if [ "$#" -eq 0 ]; then
  set -- repl
fi
exec "$RUNTIME" run-program-in "$AUTH" elliot elliot "$ROOT" "$@"
