#!/usr/bin/env bash
set -euo pipefail

echo "WSL kernel: $(uname -a)"
command -v bash
command -v ssh
command -v scp

if command -v ghc >/dev/null 2>&1; then
  echo "GHC: $(ghc --numeric-version)"
else
  echo "GHC: not installed yet"
fi

if command -v cabal >/dev/null 2>&1; then
  echo "Cabal: $(cabal --numeric-version)"
else
  echo "Cabal: not installed yet"
fi
