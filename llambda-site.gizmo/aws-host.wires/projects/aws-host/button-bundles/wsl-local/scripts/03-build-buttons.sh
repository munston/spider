#!/usr/bin/env bash
set -euo pipefail

if [ -f "$HOME/.ghcup/env" ]; then
  . "$HOME/.ghcup/env"
fi

workspace="/mnt/c/Users/guyas/Desktop/my_code"
cd "$workspace/buttons"
mkdir -p bin-wsl
cabal v2-install exe:buttons --install-method=copy --installdir="$PWD/bin-wsl" --overwrite-policy=always
"$PWD/bin-wsl/buttons" --help || true
echo "built WSL buttons: $PWD/bin-wsl/buttons"
