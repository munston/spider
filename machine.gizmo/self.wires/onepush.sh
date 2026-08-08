#!/usr/bin/env sh
set -eu

ROOT=$(CDPATH= cd -- "$(dirname -- "$0")" && pwd)
INSTALL_ONLY=0
BUTTONS_EXE="$ROOT/bin/buttons"

while [ "$#" -gt 0 ]; do
  case "$1" in
    --install-only)
      INSTALL_ONLY=1
      shift
      ;;
    --buttons)
      if [ "$#" -lt 2 ]; then
        echo "missing value for --buttons" >&2
        exit 1
      fi
      BUTTONS_EXE="$2"
      shift 2
      ;;
    *)
      echo "unsupported option: $1" >&2
      echo "allowed options are --install-only and --buttons <path>" >&2
      exit 1
      ;;
  esac
done

if [ ! -f "$BUTTONS_EXE" ]; then
  echo "buttons executable not found: $BUTTONS_EXE" >&2
  exit 1
fi

"$BUTTONS_EXE" "$ROOT/.build/build.buttons"
"$BUTTONS_EXE" "$ROOT/.install/install.buttons"
if [ "$INSTALL_ONLY" = 1 ]; then
  exit 0
fi
"$BUTTONS_EXE" "$ROOT/.test/test.buttons"
"$BUTTONS_EXE" "$ROOT/.document/document.buttons"
