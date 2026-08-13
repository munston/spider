#!/usr/bin/env sh
set -eu
ROOT=$(CDPATH= cd -- "$(dirname -- "$0")" && pwd)
RUNTIME_EXE='C:\GIZMOS\llambda.gizmos\machine.gizmo\gizmos-and-gadgets.wires\bin\gizmo-runtime.exe'
GADGETS_FILE='C:\GIZMOS\llambda.gizmos\machine.gizmo\machine.gadgets'
GADGET_NAME='gizmos-and-gadgets'
INSTALL_ONLY=0
BUTTONS_EXE=""
while [ "$#" -gt 0 ]; do
  case "$1" in
    --install-only) INSTALL_ONLY=1; shift ;;
    --buttons) BUTTONS_EXE="$2"; shift 2 ;;
    *) echo "unsupported option: $1"; exit 1 ;;
  esac
done
if [ ! -f "$ROOT/.build/build.buttons" ] || [ ! -f "$ROOT/.install/install.buttons" ]; then
  "$RUNTIME_EXE" refresh-gadget-lifecycle "$GADGETS_FILE" "$GADGET_NAME"
fi
if [ -z "$BUTTONS_EXE" ]; then
  BUTTONS_EXE=$("$RUNTIME_EXE" resolve-program-path "$GADGETS_FILE" "$GADGET_NAME" buttons)
fi
"$BUTTONS_EXE" "$ROOT/.build/build.buttons"
"$BUTTONS_EXE" "$ROOT/.install/install.buttons"
if [ "$INSTALL_ONLY" = "1" ]; then exit 0; fi
"$BUTTONS_EXE" "$ROOT/.test/test.buttons"
