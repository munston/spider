#!/usr/bin/env sh
set -eu
ROOT=$(CDPATH= cd -- "$(dirname -- "$0")" && pwd)
if [ "$#" -ne 0 ]; then echo 'uninstaller accepts no arguments' >&2; exit 2; fi
RUNTIME_EXE="$ROOT/../../machine.gizmo/gizmos-and-gadgets.wires/bin/gizmo-runtime.exe"
GADGETS_FILE="$ROOT/../llambda-site.gadgets"
if [ ! -x "$RUNTIME_EXE" ]; then echo "gizmo runtime not found: $RUNTIME_EXE" >&2; exit 1; fi
"$RUNTIME_EXE" clean "$GADGETS_FILE" 'google-cloud-console'
