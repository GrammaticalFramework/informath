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
# the generated modules, which git does not keep either: src/Informath.hs (from the
# grammar, by make), the parsers and printers of Dedukti, Agda, Lean, Rocq (by BNFC)
MODULES=$(awk '/other-modules:/ {f = 1; next}
               f && /^ *[A-Z][A-Za-z0-9.]*,? *$/ {gsub(/[ ,]/, ""); print; next}
               f {f = 0}' informath.cabal | sort -u)
for m in $MODULES; do
  for d in app src src/typetheory; do
    f=$d/$(echo "$m" | tr . /).hs
    if [ -f "$f" ]; then
      [ -f "$TMP/informath/$f" ] || { mkdir -p "$(dirname "$TMP/informath/$f")"; cp "$f" "$TMP/informath/$f"; }
      break
    fi
  done
done
[ -f "$TMP/informath/src/Informath.hs" ] || { echo "missing src/Informath.hs: build it with make" >&2; exit 1; }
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
