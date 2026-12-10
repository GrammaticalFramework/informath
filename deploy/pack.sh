#!/usr/bin/env bash
# Makes the archive to copy to the server: the committed source (git archive HEAD),
# the compiled grammars of share/ (which git does not keep), and the symbol tables
# given as arguments, which go to the menu of the page in addition to share/*.dkgf.
#
#   deploy/pack.sh [table.dkgf ...]      -> out/informath-deploy.tar.gz
#
# Then: scp out/informath-deploy.tar.gz <server>: and see deploy/README.md.
set -euo pipefail
cd "$(dirname "$0")/.."

for f in share/InformathFull.pgf share/InformathEng.pgf; do
  [ -f "$f" ] || { echo "missing $f: build it with make full_grammar" >&2; exit 1; }
done
if ! git diff --quiet HEAD -- src app web share informath.cabal stack.yaml deploy; then
  echo "warning: changes that are not committed are not included (the archive has HEAD)" >&2
fi

TMP=$(mktemp -d)
trap 'rm -rf "$TMP"' EXIT
mkdir "$TMP/informath"
git archive HEAD | tar -x -C "$TMP/informath"
cp share/InformathFull.pgf share/InformathEng.pgf "$TMP/informath/share/"
mkdir -p "$TMP/informath/tables"
for t in "$@"; do
  case "$t" in
    *.dkgf) cp "$t" "$TMP/informath/tables/" ;;
    *) echo "not a symbol table (.dkgf): $t" >&2; exit 1 ;;
  esac
done
git log -1 --format='%h %cd' --date=short > "$TMP/informath/deploy/VERSION"

mkdir -p out
tar -czf out/informath-deploy.tar.gz -C "$TMP" informath
echo "out/informath-deploy.tar.gz: $(cat "$TMP/informath/deploy/VERSION"), $(du -h out/informath-deploy.tar.gz | cut -f1)," \
     "tables: share/*.dkgf${*:+ $*}"
