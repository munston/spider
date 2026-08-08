#!/usr/bin/env bash
set -euo pipefail

if [ -f "$HOME/.ghcup/env" ]; then
  . "$HOME/.ghcup/env"
fi

workspace="/mnt/c/Users/guyas/Desktop/my_code"
cd "$workspace/aws-host"
mkdir -p bin-wsl
cabal v2-install exe:aws-host-cli --install-method=copy --installdir="$PWD/bin-wsl" --overwrite-policy=always
"$PWD/bin-wsl/aws-host-cli" check-env
echo "built WSL aws-host-cli: $PWD/bin-wsl/aws-host-cli"
