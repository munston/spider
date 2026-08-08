#!/usr/bin/env bash
set -euo pipefail

if [ -f "$HOME/.ghcup/env" ]; then
  . "$HOME/.ghcup/env"
fi

if ! command -v ghcup >/dev/null 2>&1; then
  curl -fsSL https://get-ghcup.haskell.org -o /tmp/bootstrap-haskell.sh
  BOOTSTRAP_HASKELL_NONINTERACTIVE=1 BOOTSTRAP_HASKELL_MINIMAL=1 sh /tmp/bootstrap-haskell.sh
fi

export PATH="$HOME/.ghcup/bin:$PATH"
ghcup install ghc recommended
ghcup set ghc recommended
ghcup install cabal recommended
cabal update

echo "GHCUP=$(command -v ghcup)"
ghcup --version
echo "GHC=$(command -v ghc)"
ghc --version
echo "CABAL=$(command -v cabal)"
cabal --version
