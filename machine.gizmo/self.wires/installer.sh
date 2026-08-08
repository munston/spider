#!/usr/bin/env sh
set -eu
ROOT=$(CDPATH= cd -- "$(dirname -- "$0")" && pwd)
TOP="$ROOT/bin"
PROJECTS="$ROOT/projects/bin"
SELF="$ROOT/projects/self"
SEED="$SELF/codfish"
REBUILD=0
while [ "$#" -gt 0 ]; do
  case "$1" in
    --rebuild-bootstrap) REBUILD=1 ;;
    *) echo "unsupported option: $1" >&2; exit 1 ;;
  esac
  shift
done
complete_set() {
  dir=$1
  for exe in buttons garrage gofur wires codfish; do
    [ -s "$dir/$exe" ] && [ -x "$dir/$exe" ] || return 1
  done
}
TOP_OK=0
PROJECTS_OK=0
complete_set "$TOP" && TOP_OK=1 || true
complete_set "$PROJECTS" && PROJECTS_OK=1 || true
if [ "$REBUILD" -eq 0 ] && [ "$TOP_OK" -eq 1 ] && [ "$PROJECTS_OK" -eq 1 ]; then
  echo "skip self bootstrap: deployed toolsets present"
else
  echo "[bootstrap] deploy self tools"
  if [ "$TOP_OK" -eq 0 ] && [ "$PROJECTS_OK" -eq 0 ]; then
    mkdir -p "$TOP" "$PROJECTS"
    (cd "$SEED" && cabal install all:exes --project-file=cabal.project --install-method=copy --installdir="$TOP" --overwrite-policy=always)
    for exe in buttons garrage gofur wires codfish; do
      cp -f "$TOP/$exe" "$PROJECTS/$exe"
      chmod +x "$TOP/$exe" "$PROJECTS/$exe"
    done
  elif [ "$TOP_OK" -eq 1 ] && [ "$PROJECTS_OK" -eq 0 ]; then
    sh "$SELF/deploy-to-projects.sh"
  elif [ "$TOP_OK" -eq 0 ] && [ "$PROJECTS_OK" -eq 1 ]; then
    sh "$SELF/deploy-to-top.sh"
  else
    sh "$SELF/deploy-to-top.sh"
    sh "$SELF/deploy-to-projects.sh"
  fi
  complete_set "$TOP" || { echo "top-level bootstrap deployment incomplete" >&2; exit 1; }
  complete_set "$PROJECTS" || { echo "projects-level bootstrap deployment incomplete" >&2; exit 1; }
fi
mkdir -p "$ROOT/.build" "$ROOT/.install" "$ROOT/.test" "$ROOT/.document"
[ -e "$ROOT/.build/build.buttons" ] || : > "$ROOT/.build/build.buttons"
[ -e "$ROOT/.install/install.buttons" ] || : > "$ROOT/.install/install.buttons"
[ -e "$ROOT/.test/test.buttons" ] || : > "$ROOT/.test/test.buttons"
[ -e "$ROOT/.document/document.buttons" ] || : > "$ROOT/.document/document.buttons"
"$TOP/wires" --shielding-contract >/dev/null
