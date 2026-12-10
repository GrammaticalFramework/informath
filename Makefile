RUN  := RunInformath
OPEN := open  # pdf viewer command
GF   ?= gf

# Some colors to improve the readability
lightgreen := \033[1;32m
neutral    := \033[0m

# for binary_packages
ARCH := macos-arm
# ARCH := linux-x86
VERSION := 0.4

GF_FILES := $(wildcard grammars/*.gf)

lang=Eng
synonyms=1
symbolics=1
sampling=20

.PHONY: all usual haddock server server_tests Dedukti Agda Lean Rocq demo devdemo RunInformath felix_test felix_set_test baseconstants top100

# by default, builds Eng Fre Swe ; use full_grammar or all_grammars for more languages
all: Dedukti Agda Rocq Lean english_grammar multi_grammar RunInformath rootlink

english_grammar: share/InformathEng.pgf

felix_test:
	$(MAKE) -B english_grammar
	stack build informath:exe:felix2informath informath:exe:RunInformath
	env -u NAPROCHE_LIB stack test informath:test:felix-translation
	stack exec -- test/felix-cli-test.sh

felix_set_test:
	@if [ -z "$(NAPROCHE_LIB)" ]; then \
		echo "felix_set_test requires nonempty NAPROCHE_LIB" >&2; \
		exit 2; \
	fi
	@if [ ! -f "$(NAPROCHE_LIB)/set.tex" ] || [ ! -r "$(NAPROCHE_LIB)/set.tex" ]; then \
		echo "felix_set_test requires a readable regular file at $(NAPROCHE_LIB)/set.tex" >&2; \
		exit 2; \
	fi
	$(MAKE) -B english_grammar
	stack build informath:exe:felix2informath informath:exe:RunInformath
	@set -eu; \
		felix_library=$$(CDPATH= cd -- "$(NAPROCHE_LIB)" && pwd); \
		work_dir=$$(mktemp -d "$${TMPDIR:-/tmp}/informath-felix-set.XXXXXX"); \
		trap 'rm -rf "$$work_dir"' EXIT HUP INT TERM; \
		NAPROCHE_LIB="$$felix_library" \
			stack exec -- felix2informath "$$felix_library/set.tex" \
				>"$$work_dir/set.gft"; \
		test -s "$$work_dir/set.gft"; \
		INFORMATH_ROOT="$(CURDIR)" \
			stack exec -- RunInformath -variations -nbest=3 \
				"$$work_dir/set.gft" >"$$work_dir/set.txt"; \
		test -s "$$work_dir/set.txt"



RunInformath:
	stack install

# RunInformath -server: the same output as the command line, and the safety checks (test/server-tests.sh)
server_tests:
	test/server-tests.sh $(RUN)

# RunInformath as a server with a web page at http://localhost:8080/ (doc/server.md);
# e.g. make server SERVER_FLAGS="-port=8093 -symboltable-menu=..."
server:
	$(RUN) -server $(SERVER_FLAGS)

# doc/InformathAPI.html; haddock writes a page for every module, of which only this one is kept
haddock:
	@set -e; out=$$(mktemp -d "$${TMPDIR:-/tmp}/informath-haddock.XXXXXX"); \
		stack exec -- haddock --html --title=RunInformath --optghc=-XHaskell2010 -o "$$out" --optghc=-isrc --optghc=-isrc/typetheory src/InformathAPI.hs; \
		cp "$$out/InformathAPI.html" doc/; \
		rm -rf "$$out"

devel: english_grammar RunInformath rootlink

rootlink:
	export INFORMATH_ROOT=$(CURDIR)

multi_grammar:
	cd grammars ; "$(GF)" --make --probs=Informath.probs -optimize-pgf InformathEng.gf InformathSwe.gf InformathFre.gf InformathLatex.gf ; mv Informath.pgf ../share/InformathFull.pgf

my_grammar:
	cd grammars ; "$(GF)" --make -optimize-pgf --probs=Informath.probs InformathEng.gf InformathFre.gf next/InformathCze.gf InformathLatex.gf ; mv Informath.pgf ../share/InformathFull.pgf

full_grammar:
	cd grammars ; "$(GF)" --make -optimize-pgf --probs=Informath.probs InformathEng.gf InformathSwe.gf InformathFre.gf InformathGer.gf next/InformathCze.gf InformathLatex.gf ; mv Informath.pgf ../share/InformathFull.pgf

# the full grammar without German, whose compilation is the slowest
nogerman_grammar:
	cd grammars ; "$(GF)" --make -optimize-pgf --probs=Informath.probs InformathEng.gf InformathSwe.gf InformathFre.gf next/InformathCze.gf InformathLatex.gf ; mv Informath.pgf ../share/InformathFull.pgf

next_grammar:
	cd grammars ; "$(GF)" --make -optimize-pgf --probs=Informath.probs InformathEng.gf next/InformathFin.gf next/InformathCze.gf next/InformathPol.gf InformathLatex.gf ; mv Informath.pgf ../share/InformathFull.pgf

all_grammars: english_grammar
	cd grammars ; "$(GF)" --make -optimize-pgf --probs=Informath.probs Informath???.gf next/Informath???.gf InformathLatex.gf ; mv Informath.pgf ../share/InformathFull.pgf


share/InformathEng.pgf: $(GF_FILES)
	cd grammars ; "$(GF)" --make -optimize-pgf -output-format=haskell -haskell=lexical --haskell=gadt -lexical=Name,Noun,Noun1,Noun2,Noun3,NounC,Fam,Fam2,Adj,Adj2,Adj3,AdjC,AdjE,Fun,Fun2,FunC,Verb,Verb2,VerbC,Label,ProperName,Compar,Const,Oper,Oper2,Environment,Prep,Dep,Dep2,DepC --probs=Informath.probs InformathEng.gf InformathLatex.gf ; mv Informath.pgf ../share/InformathEng.pgf ; mv Informath.hs ../src
	python3 scripts/unquote-gadt.py src/Informath.hs


Dedukti:
	cd src/typetheory ; bnfc -m -p Dedukti --haskell-gadt Dedukti.bnf ; make

Agda:
	cd src/typetheory ; bnfc -m -p Agda --haskell-gadt Agda.bnf ; make

Lean:
	cd src/typetheory ; bnfc -m -p Lean --haskell-gadt Lean.bnf ; make

Rocq:
	cd src/typetheory ; bnfc -m -p Rocq --haskell-gadt Rocq.bnf ; make


clean-typetheory:
	cd src/typetheory && \
	for dir in Agda Rocq Dedukti Lean; do \
		rm -rf "$$dir"/*; \
	done
	rm src/typetheory/Makefile
	rm src/typetheory/Makefile.bak

clean-grammars:
	rm grammars/*.gfo
	rm grammars/extraction/*.gfo
	rm src/Informath.hs
	rm share/*.pgf

clean-full:
	make clean-typetheory
	make clean-grammars
	rm stack.yaml.lock
	rm -rf .stack-work


demo:
	echo "${lightgreen}## The first user demo, only requiring Informath and Latex${neutral}"
	echo "${lightgreen}## converting some simple arithmetic statements to English${neutral}"
	$(RUN) -to-lang=Eng test/exx.dk
	echo "${lightgreen}## parsing generated English with conversions back to Dedukti${neutral}"
	$(RUN) -to-lang=Eng test/exx.dk >out/exx.txt
	$(RUN) -from-lang=Eng out/exx.txt | grep -v UN
	echo "${lightgreen}## parsing examples from Chartrand et al. with conversions to Dedukti${neutral}"
	$(RUN) -from-lang=Eng test/gflean-data.txt | grep -v UN
	cat share/baseconstants.dk test/exx.dk >out/bexx.dk
	echo "${lightgreen}## converting some simple arithmetic statements to Agda${neutral}"
	$(RUN) -to-formalism=agda test/exx.dk
	echo "${lightgreen}## converting some simple arithmetic statements to Rocq${neutral}"
	$(RUN) -to-formalism=rocq test/exx.dk
	echo "${lightgreen}## converting some simple arithmetic statements to Lean${neutral}"
	$(RUN) -to-formalism=lean test/exx.dk
	echo "${lightgreen}# converting some set theory statements to LaTeX${neutral}"
	$(RUN) -to-latex-doc -variations -sampling=10 test/sets.dk >out/sets.tex
	echo "${lightgreen}consider pdflatex out/sets.tex${neutral}"
	echo "${lightgreen}## creating and displaying a LaTeX document from a sample of 100 theorems${neutral}"
	$(RUN) -to-latex-doc -variations -to-lang=$(lang) -synonyms=$(synonyms) -symbolics=$(symbolics) -sampling=20 test/top100.dk >out/top100.tex
	cd out ; pdflatex top100.tex ; $(OPEN) top100.pdf

multidemo:
	make demo
	echo "${lightgreen}## converting some simple arithmetic statements to French${neutral}"
	$(RUN) -to-lang=Fre test/exx.dk
	echo "${lightgreen}## converting some simple arithmetic statements to Swedish${neutral}"
	$(RUN) -to-lang=Swe test/exx.dk

fulldemo:
	make multidemo
	echo "${lightgreen}## converting some simple arithmetic statements to German${neutral}"
	$(RUN) -to-lang=Ger test/exx.dk


devtest:
	make multidemo
	make baseconstants
	make top100check
	make typechecks
	make sets
	make sigma
	make naproche
	make interpret_naproche
	make natural_deduction
	make symboltest


typechecks:
	echo "${lightgreen}## converting some simple arithmetic statements to Agda${neutral}"
	echo "open import BaseConstants\n\n" >out/exx.agda
	$(RUN) -to-formalism=agda test/exx.dk >>out/exx.agda
	cp -p share/BaseConstants.agda out/
	echo "${lightgreen}## checking the generated file in Agda${neutral}"
	cd out ; agda --prop exx.agda
	echo "${lightgreen}## converting some simple arithmetic statements to Rocq${neutral}"
	$(RUN) -to-formalism=rocq test/exx.dk >out/exx.v
	cat share/BaseConstants.v out/exx.v >out/bexx.v
	echo "${lightgreen}## checking the generated file in Rocq${neutral}"
	rocq compile out/bexx.v
	echo "${lightgreen}## converting some simple arithmetic statements to Lean${neutral}"
	$(RUN) -to-formalism=lean test/exx.dk >out/exx.lean
	echo "${lightgreen}## checking the generated file in Lean${neutral}"
	cat share/BaseConstants.lean out/exx.lean >out/bexx.lean
	lean out/bexx.lean


# rewrite rules and structures translated to Agda, Lean and Rocq: see test/formalisms/*.dk
# all must type-check in all targets, except conversion.dk in Lean;
# algebra.dk is test/algebra.dk with its selectors, by scripts/structure_selectors.py
formalism_tests:
	mkdir -p out/formalisms
	python3 scripts/structure_selectors.py test/algebra.dk -no-check -combined=out/formalisms/algebra.dk
	cp test/formalisms/*.dk out/formalisms/
	cd out/formalisms ; for f in rules conversion structures ; do \
	  cat ../../share/baseconstants.dk $$f.dk >$${f}_dk.dk ; dk check $${f}_dk.dk || exit 1 ; \
	done ; dk check algebra.dk || exit 1
	cd out/formalisms ; for f in rules conversion structures algebra ; do \
	  $(RUN) -to-formalism=agda $$f.dk >$$f.agda ; agda --prop $$f.agda || exit 1 ; \
	  $(RUN) -to-formalism=rocq $$f.dk >$$f.v ; rocq compile -allow-rewrite-rules -w -eta-in-pattern $$f.v || exit 1 ; \
	  (echo "abbrev Set := Type" ; $(RUN) -to-formalism=lean $$f.dk) >$$f.lean ; \
	done
	cd out/formalisms ; for f in rules structures algebra ; do lean $$f.lean || exit 1 ; done
	echo "${lightgreen}## expected to fail in Lean: conversion modulo rules${neutral}"
	! lean out/formalisms/conversion.lean >/dev/null

# RunInformath -from-formalism on the sources of test/formalisms/sources: exported
# to Dedukti by scripts/<formalism>/ (Agda needs its backend: cd scripts/agda &&
# cabal build agda-export), read in English, and converted to the other formalisms
from_formalism_tests:
	mkdir -p out/from-formalism
	cp test/formalisms/sources/* out/from-formalism/
	cd out/from-formalism ; for f in agda:agda lean:lean rocq:v ; do \
	  form=$${f%%:*} ; suf=$${f##*:} ; \
	  echo "${lightgreen}## $$form${neutral}" ; \
	  $(RUN) -from-formalism=$$form -export-dir=$$form Example.$$suf >$$form.txt || exit 1 ; \
	  cat $$form.txt ; \
	  ! grep -q "NOT EXPORTED\|UNSUPPORTED" $$form/Example.dk || exit 1 ; \
	  for t in agda lean rocq ; do \
	    $(RUN) -from-formalism=$$form -export-dir=$$form Example.$$suf -to-formalism=$$t >$$form-to-$$t.txt 2>/dev/null || exit 1 ; \
	  done ; \
	  $(RUN) -from-formalism=$$form -export-dir=$$form Example.$$suf -proof-text >$$form-proofs.tex 2>/dev/null || exit 1 ; \
	  grep -q "tabular" $$form-proofs.tex || exit 1 ; \
	  $(RUN) -from-formalism=$$form -export-dir=$$form Example.$$suf -to-html-doc -to-lang=Eng,Fre >$$form.html 2>/dev/null || exit 1 ; \
	  grep -q 'class="foldable"' $$form.html || exit 1 ; \
	  echo "$$form: $$(grep -c 'class="entry"' $$form.html) entries, $$(grep -c 'class="foldable"' $$form.html) proof texts -> out/from-formalism/$$form.html" ; \
	done
	echo "${lightgreen}## lean tactic proofs${neutral}"
	cd out/from-formalism ; \
	  $(RUN) -from-formalism=lean -export-dir=lean-tactics ../../scripts/lean/tests/Tactics.lean -proof-text >lean-tactics.tex 2>/dev/null || exit 1 ; \
	  n=$$(grep -c '"kind": "theorem"' lean-tactics/Tactics.json) ; p=$$(grep -c 'begin{tabular}' lean-tactics.tex) ; \
	  echo "Tactics.lean: $$n theorems, $$p proof texts -> out/from-formalism/lean-tactics.tex" ; \
	  [ "$$n" = "$$p" ] || exit 1

top100:
	echo "${lightgreen}## creating and displaying a LaTeX document from a sample of 100 theorems${neutral}"
	$(RUN) -to-latex-doc -variations -to-lang=$(lang) -sampling=$(sampling) -synonyms=$(synonyms)  -symbolics=$(symbolics) test/top100.dk >out/top100$(lang).tex
	cd out ; pdflatex top100$(lang).tex ; $(OPEN) top100$(lang).pdf

top100verbal:
	echo "${lightgreen}## creating and displaying a LaTeX document from a sample of 100 theorems with a parsed symboltable${neutral}"
	$(RUN) -to-latex-doc -variations -to-lang=$(lang) -synonyms=$(synonyms) -symboltables=test/verbalconstants.dkgf -symbolics=$(symbolics) test/top100.dk >out/top100$(lang).tex
	cd out ; pdflatex top100$(lang).tex ; $(OPEN) top100$(lang).pdf

top100profile:
	echo "${lightgreen}## creating and displaying a LaTeX document from a sample of 100 theorems with a parsed symboltable with profiles${neutral}"
	$(RUN) -to-latex-doc -variations -to-lang=$(lang) -synonyms=$(synonyms) -symboltables=test/profileconstants.dkgf -symbolics=$(symbolics) -sampling=$(sampling) test/top100.dk >out/top100$(lang).tex
	cd out ; pdflatex top100$(lang).tex ; $(OPEN) top100$(lang).pdf

top100check:
	echo "${lightgreen}## type-checking the theorems in Dedukti${neutral}"
	cat share/baseconstants.dk test/top100.dk >out/texx.dk
	dk check out/texx.dk

top100single:
	echo "${lightgreen}## generating only the best-ranked verbalizations of 100 theorems${neutral}"
	$(RUN) -to-latex-doc -to-lang=$(lang) test/top100.dk >out/top100.tex
	cd out ; pdflatex top100.tex ; $(OPEN) top100.pdf
	cat share/baseconstants.dk test/top100.dk >out/texx.dk
	dk check out/texx.dk

top100symbolic:
	echo "${lightgreen}## generating the maximally symbolic verbalizations of 100 theorems${neutral}"
	$(RUN) -to-latex-doc -to-lang=$(lang) -force-symbolic test/top100.dk >out/top100.tex
	cd out ; pdflatex top100.tex ; $(OPEN) top100.pdf
	cat share/baseconstants.dk test/top100.dk >out/texx.dk
	dk check out/texx.dk

top100latex:
	echo "${lightgreen}## generating 100 theorems in standard logical notation${neutral}"
	$(RUN) -to-latex-doc -to-symbolic-latex test/top100.dk >out/top100latex.tex
	cd out ; pdflatex top100latex.tex ; $(OPEN) top100latex.pdf

sets:
	echo "${lightgreen}# checking some set theory statements and generating LaTeX${neutral}"
	cat share/baseconstants.dk test/sets.dk >out/sexx.dk
	dk check out/sexx.dk
	$(RUN) -variations -to-latex-doc -to-lang=$(lang) -synonyms=$(synonyms)  -symbolics=$(symbolics) test/sets.dk >out/sets.tex
	cd out ; pdflatex sets.tex ; $(OPEN) sets.pdf

maps:
	echo "${lightgreen}# checking some maps theory statements and generating LaTeX${neutral}"
	cat share/baseconstants.dk test/maps.dk >out/mapsx.dk
	dk check out/mapsx.dk
	$(RUN) -to-latex-doc -to-lang=$(lang) -add-symboltables=test/maps.dkgf test/maps.dk >out/maps.tex
	cd out ; pdflatex maps.tex ; $(OPEN) maps.pdf

topo:
	echo "${lightgreen}# checking some topology statements and generating LaTeX${neutral}"
	dk check test/topo.dk
	$(RUN) -to-latex-doc -to-lang=$(lang) -add-symboltables=test/topo.dkgf test/topo.dk >out/topo.tex
	cd out ; pdflatex topo.tex ; $(OPEN) topo.pdf

sigma:
	echo "${lightgreen}# generating some expressions with sums and integrals${neutral}"
	$(RUN) -variations -to-latex-doc test/sigma.dk >out/sigma.tex
	cd out ; pdflatex sigma.tex ; $(OPEN) sigma.pdf

embedded_sigma:
	echo "${lightgreen}# generating some expressions with sums and integrals in embedded tex${neutral}"
	$(RUN) -variations -nbest=3 test/sigma.dktex >out/emsigma.tex
	cd out ; pdflatex emsigma.tex ; $(OPEN) emsigma.pdf

hott_demo:
	echo "${lightgreen}# generating Homotopy Type Theory statements${neutral}"
	$(RUN) -variations -nbest=10 -to-latex-doc -symboltables=test/hott_demo.dkgf test/hott_demo.dk >out/hott_demo.tex
	cd out ; pdflatex hott_demo.tex ; $(OPEN) hott_demo.pdf

symboltest:
	echo "${lightgreen}# testing an example-based symbol table${neutral}"
	dk check test/symboltest.dk
	RunInformath -base=test/symboltest.dk test/symboltest.dkgf
	RunInformath -add-symboltables=test/symboltest.dkgf -variations -to-latex-doc test/symboltest.dk

natural_deduction:
	$(RUN) -to-latex-doc -symboltables=test/natural_deduction.dkgf test/natural_deduction_proofs.dk >out/nd.tex
	cd out ; pdflatex nd.tex ; $(OPEN) nd.pdf

natural_deduction_rules:
	echo "${lightgreen}## generating some natural deduction proofs${neutral}"
	$(RUN) -to-latex-doc -symboltables=test/natural_deduction.dkgf test/natural_deduction.dk >out/ndr.tex
	cd out ; pdflatex ndr.tex ; $(OPEN) ndr.pdf

proof_units:
	echo "${lightgreen}proof units have no Dedukti formalization so far${neutral}"
#	$(RUN) -add-symboltables=test/proof_units.dkgf -to-lang=$(lang) test/proof_units.dk

bnf:
	stack runghc scripts/InformathBNF.hs > doc/informath-bnf.md

algebra:
	python3 scripts/structure_selectors.py test/algebra.dk
	RunInformath -add-symboltables=test/algebra.dkgf,test/algebra_selectors.dkgf -to-latex-doc -force-symbolic test/algebra.dk  >out/talg.tex
	cd out ; pdflatex talg.tex ; $(OPEN) talg.pdf

mathcore_examples:
	$(RUN) -add-symboltables=test/natural_deduction.dkgf -mathcore test/mathcore_examples.dk

mathextensions_examples:
	$(RUN) -add-symboltables=test/natural_deduction.dkgf test/mathextensions_examples.dk

naproche:
	echo "${lightgreen}## parsing and regenerating a Naproche document without going through Dedukti${neutral}"
	$(RUN) -translate -to-latex-doc -variations -synonyms=$(synonyms)  -symbolics=$(symbolics) -to-lang=$(lang) test/naproche-zf-set.tex >out/napzf.tex
	cd out ; pdflatex napzf.tex ; $(OPEN) napzf.pdf

godement_syntax:
	echo "${lightgreen}## parsing Godement-style sentences and verbalizing their MathCore semantics${neutral}"
	INFORMATH_ROOT=$(CURDIR) $(RUN) -translate-core -to-latex-doc -add-symboltables=test/godement_syntax.dkgf test/godement_syntax.tex >out/godement_syntax.tex
	cd out ; pdflatex -interaction=nonstopmode godement_syntax.tex ; $(OPEN) godement_syntax.pdf

interpret_naproche:
	echo "${lightgreen}## parsing and regenerating a Naproche document going through Dedukti${neutral}"
	$(RUN) test/naproche-zf-set.tex | grep -v "UN"  | grep ":" >tmp/napzf.dk
	$(RUN) -to-latex-doc -variations -synonyms=$(synonyms)  -symbolics=$(symbolics) -nbest=100 -to-lang=$(lang) tmp/napzf.dk >out/inapzf.tex
	cd out ; pdflatex inapzf.tex ; $(OPEN) inapzf.pdf

baseconstants:
	$(RUN) -to-latex-doc -variations share/baseconstants.dk >out/baseconstants.tex
	cd out ; pdflatex baseconstants.tex ; $(OPEN) baseconstants.pdf

parallel:
	tail -150 share/baseconstants.dk >tmp/parallel.dk
	cat test/exx.dk >>tmp/parallel.dk
	cat test/sets.dk >>tmp/parallel.dk
	cat test/top100.dk >>tmp/parallel.dk
	$(RUN) -parallel-data -variations -no-ranking tmp/parallel.dk >tmp/parallel-informath.jsonl

parallel-def:
	tail -150 share/baseconstants.dk >tmp/parallel.dk
	cat test/exx.dk >>tmp/parallel.dk
	cat test/sets.dk >>tmp/parallel.dk
	$(RUN) -parallel-data  -variations -no-ranking -no-unlex -dedukti-tokens tmp/parallel.dk >tmp/parallel-def-train.jsonl

matita:
	$(RUN) -symboltables=test/empty.dkgf test/mini-matita.dk

gflean:
	echo "${lightgreen}## parsing examples from Chartrand et al. with conversions to Dedukti${neutral}"
	$(RUN) test/gflean-data.txt

fermat:
	$(RUN) -add-symboltables=test/fermat.dkgf -variations test/fermat.dk

cartesian:
	$(RUN) -add-symboltables=test/cartesian.dkgf -variations  test/cartesian.dk

bind:
	$(RUN) -add-symboltables=test/bind.dkgf -variations test/bind.dk

prooftextdemo:
	$(RUN) -proof-text -base=test/natdedrules.dk -add-symboltables=test/natdrop.dkgf test/natdedproofs.dk >out/prooftextdemo.tex
	cd out ; pdflatex prooftextdemo.tex ; $(OPEN) prooftextdemo.pdf

binary_packages:
	cp -p `which RunInformath` tmp/
	cp -p share/InformathEng.pgf share/InformathFull.pgf tmp/
	cd tmp ; strip RunInformath ; tar cvfz RunInformath-$(VERSION)-$(ARCH).tgz RunInformath ; tar cvfz Informath-grammars-$(VERSION).tgz InformathEng.pgf InformathFull.pgf
	ls -l tmp/*.tgz

just_binary:
	cp -p `which RunInformath` tmp/
	cd tmp ; strip RunInformath ; tar cvfz RunInformath-$(VERSION)-$(ARCH).tgz RunInformath
	ls -l tmp/*.tgz

clean-typetheory:
	rm -r src/typetheory/Agda
	rm -r src/typetheory/Dedukti
	rm -r src/typetheory/Lean
	rm -r src/typetheory/Rocq
	rm src/typetheory/Makefile

clean-pgf:
	rm share/InformathEng.pgf
	rm share/InformathFull.pgf

clean-gf:
	rm grammars/*.gfo
	rm grammars/extraction/*.gfo

clean-full:
	make clean-typetheory
	make clean-pgf
	make clean-gf
	rm stack.yaml.lock
