#!/usr/bin/env bash
set -euo pipefail

if [ -f "$HOME/.ghcup/env" ]; then
  . "$HOME/.ghcup/env"
fi

workspace="/mnt/c/Users/guyas/Desktop/my_code"
cd "$workspace/swifts"
mkdir -p bin-wsl
cabal v2-install exe:swifts --install-method=copy --installdir="$PWD/bin-wsl" --overwrite-policy=always
"$PWD/bin-wsl/swifts" jobs || true
echo "built WSL swifts: $PWD/bin-wsl/swifts"
