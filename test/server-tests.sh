#!/bin/bash
# Tests of RunInformath -server (doc/server.md): make server_tests [RUN=<binary>]
#
# 1. The server gives the same output as the command line, on test inputs with
#    various flags, symbol tables, base modules, entries and Agda/Lean/Rocq source.
# 2. The safety checks hold: requests from other pages, formalism input by GET,
#    flags that use files, source that could run programs are all refused.
#
# Run from the root of Informath (INFORMATH_ROOT is set to it).

RUN=${1:-RunInformath}
export INFORMATH_ROOT=$(pwd)
OUT=out/server-tests
mkdir -p $OUT
GRAMMAR=-grammar=share/InformathFull.pgf
PORT=$(python3 -c 'import socket; s = socket.socket(); s.bind(("127.0.0.1", 0)); print(s.getsockname()[1])')
U=http://localhost:$PORT

"$RUN" -server -port=$PORT -timeout=120 $GRAMMAR -public-url=https://informath.example.org -max-input=2000000 \
  -symboltable-menu=share/baseconstants.dkgf,test/natdrop.dkgf \
  -base-menu=share/baseconstants.dk,test/natdedrules.dk >$OUT/server.log 2>&1 &
SERVER=$!
trap 'kill $SERVER 2>/dev/null' EXIT
for i in $(seq 1 120); do curl -s -o /dev/null $U/info && break; sleep 1; done
curl -s -o /dev/null $U/info || { echo "the server did not start:"; cat $OUT/server.log; exit 1; }

failures=0
pass() { echo "  ok: $1"; }
fail() { echo "  FAILED: $1"; failures=$((failures + 1)); }

# same <name> <command line args> -- <server form fields>: the outputs must be the same;
# the standard input of the command line is $STDIN, if given
same() {
  local name=$1; shift
  local cli=() srv=()
  while [ "$1" != "--" ]; do cli+=("$1"); shift; done; shift
  for f in "$@"; do srv+=(--data-urlencode "$f"); done
  "$RUN" $GRAMMAR "${cli[@]}" <${STDIN:-/dev/null} >$OUT/$name.cli 2>/dev/null
  curl -s $U/run "${srv[@]}" >$OUT/$name.srv
  if [ -s $OUT/$name.cli ] && cmp -s $OUT/$name.cli $OUT/$name.srv
  then pass "$name ($(wc -l < $OUT/$name.cli | tr -d ' ') lines)"
  else fail "$name: see diff $OUT/$name.cli $OUT/$name.srv"
  fi
}

# status <name> <expected HTTP status> <curl args>
status() {
  local name=$1 expected=$2; shift 2
  local got=$(curl -s -o $OUT/$name.status -w '%{http_code}' "$@")
  if [ "$got" = "$expected" ]; then pass "$name ($got)"; else fail "$name: status $got, expected $expected"; fi
}

echo "## the server gives the same output as the command line"
same exx test/exx.dk -- format=dk input@test/exx.dk
same exx-fre -to-lang=Fre test/exx.dk -- format=dk args=-to-lang=Fre input@test/exx.dk
same exx-json -json test/exx.dk -- format=dk args=-json input@test/exx.dk
same exx-lean -to-formalism=lean test/exx.dk -- format=dk args=-to-formalism=lean input@test/exx.dk
same exx-latex -to-symbolic-latex test/exx.dk -- format=dk args=-to-symbolic-latex input@test/exx.dk
same exx-latex-doc -to-latex-doc test/exx.dk -- format=dk args=-to-latex-doc input@test/exx.dk
same bullets -bullet-lists test/bullet_lists.dk -- format=dk args=-bullet-lists input@test/bullet_lists.dk
same mathcore test/mathcore_examples.dk -- format=dk input@test/mathcore_examples.dk
same natural test/natural.tex -- format=tex input@test/natural.tex
same sigma test/sigma.dktex -- format=dktex input@test/sigma.dktex
same proof-text -proof-text -base=test/natdedrules.dk -add-symboltables=test/natdrop.dkgf test/natdedproofs.dk -- \
  format=dk args=-proof-text base=natdedrules.dk symboltables=baseconstants.dkgf,natdrop.dkgf input@test/natdedproofs.dk
same proof-statements -proof-text -proof-statements -base=test/natdedrules.dk -add-symboltables=test/natdrop.dkgf test/natdedproofs.dk -- \
  format=dk "args=-proof-text -proof-statements" base=natdedrules.dk symboltables=baseconstants.dkgf,natdrop.dkgf input@test/natdedproofs.dk
printf 'coprime : "#1 and #2 are coprime"\nperfect : "#1 is perfect"\n' >$OUT/entries.dkgf
printf 'coprime : Elem Nat -> Elem Nat -> Prop.\nperfect : Elem Nat -> Prop.\nc : (n : Elem Nat) -> Proof (coprime n (succ n)).\np : Proof (perfect 6).\n' >$OUT/entries-input.dk
same entries -add-symboltables=$OUT/entries.dkgf $OUT/entries-input.dk -- \
  format=dk input@$OUT/entries-input.dk entries@$OUT/entries.dkgf
echo "prime number" >$OUT/find-gf.txt
STDIN=$OUT/find-gf.txt same find-gf -find-gf -- format=stdin args=-find-gf input@$OUT/find-gf.txt
same from-rocq -from-formalism=rocq test/formalisms/sources/Example.v -- format=v input@test/formalisms/sources/Example.v
same from-lean -from-formalism=lean test/formalisms/sources/Example.lean -- format=lean input@test/formalisms/sources/Example.lean

echo "## the safety checks"
status other-site 403 -H 'Sec-Fetch-Site: cross-site' "$U/run?format=dk&input=p%20:%20Proof%20(even%200)."
status other-origin 403 -H 'Origin: https://example.com' $U/run --data-urlencode format=dk --data-urlencode 'input=p : Proof (even 0).'
status other-host 403 -H "Host: example.com:$PORT" $U/info
status public-url 200 -H 'Host: informath.example.org' -H 'Origin: https://informath.example.org' $U/run --data-urlencode format=dk --data-urlencode 'input=p : Proof (even 0).'
status public-url-http 403 -H 'Host: informath.example.org' -H 'Origin: http://informath.example.org' $U/run --data-urlencode format=dk --data-urlencode 'input=p : Proof (even 0).'
head -c 2100000 /dev/zero | tr '\0' x >$OUT/large.txt
status too-large 413 $U/run --data-urlencode format=dk --data-urlencode input@$OUT/large.txt
status typed-address 200 -H 'Sec-Fetch-Site: none' "$U/run?format=dk&input=p%20:%20Proof%20(even%200)."
status formalism-by-get 405 "$U/run?format=lean&input=def%20x%20:%3D%201"
printf 'def x := 1\n#eval IO.println "hi"\n' >$OUT/eval.lean
status lean-eval 400 $U/run --data-urlencode format=lean --data-urlencode input@$OUT/eval.lean
status lean-import 400 $U/run --data-urlencode format=lean --data-urlencode 'input=import Lean'
status rocq-redirect 400 $U/run --data-urlencode format=v --data-urlencode 'input=Redirect "x" Print nat.'
status rocq-require 400 $U/run --data-urlencode format=v --data-urlencode 'input=Require Import Foo.'
status agda-exec 400 $U/run --data-urlencode format=agda --data-urlencode 'input={-# OPTIONS --allow-exec #-}'
status file-flag 400 $U/run --data-urlencode format=dk --data-urlencode args=-base=/etc/passwd --data-urlencode input=x
status unknown-table 400 $U/run --data-urlencode format=dk --data-urlencode symboltables=../x.dkgf --data-urlencode input=x
status unknown-base 400 $U/run --data-urlencode format=dk --data-urlencode base=../x.dk --data-urlencode input=x
status bad-entry 400 $U/run --data-urlencode format=dk --data-urlencode 'entries=x : "no such words here"' \
  --data-urlencode 'input=p : Proof (even 0).'

echo "## the other requests"
status page 200 $U/
status help 200 $U/help
status info 200 $U/info
status base-module 200 "$U/base-module?name=natdedrules.dk"
status search 200 "$U/symboltables?q=prime"
status check-entries 200 $U/check-entries --data-urlencode entries@$OUT/entries.dkgf
printf 'def isSmall (n : Nat) : Prop := n < 10\n' >$OUT/draft.lean
curl -s $U/draft-entries --data-urlencode format=lean --data-urlencode input@$OUT/draft.lean >$OUT/draft-lean.json
if grep -q 'isSmall : \\"#1 is small\\"' $OUT/draft-lean.json; then pass "draft-entries-lean"; else fail "draft-entries-lean: $(cat $OUT/draft-lean.json)"; fi
status draft-formalism-by-get 405 -G $U/draft-entries --data-urlencode format=lean --data-urlencode input@$OUT/draft.lean
status katex 200 $U/katex/katex.min.js
status katex-font 200 $U/katex/fonts/KaTeX_Main-Regular.woff2
status katex-other-file 404 --path-as-is $U/katex/fonts/../../../Makefile
status macros 200 $U/macros
curl -s $U/draft-entries --data-urlencode format=dk --data-urlencode 'input=perfect : Elem Nat -> Prop.' >$OUT/draft.json
if grep -q 'perfect : \\"#1 is perfect\\"' $OUT/draft.json; then pass "draft-entries"; else fail "draft-entries: $(cat $OUT/draft.json)"; fi

if [ $failures = 0 ]; then echo "all server tests passed"; else echo "$failures server tests FAILED"; exit 1; fi
