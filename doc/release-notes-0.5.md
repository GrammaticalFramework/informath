# Informath 0.5, December 2026

Informath can now be used in a web browser, reads Agda, Lean and Rocq files directly, writes proofs as text, and informalizes faster and in more natural language. It has been tested on larger material: Lean's Mathlib, and Godement's *Algebra* formalized in Rocq, Lean and Agda.

## Highlights

**Better and faster readings with the default settings.** An example from `test/top100.dk`:

> 0.4: *p* ≥ *n* and *p* is prime for some natural number *p* for every natural number *n*.
>
> 0.5: Let *n* ∈ ℕ. Then there exists *p* ≥ *n* in ℕ, such that *p* is prime.

Generating the whole file took 28 seconds with 0.4 and takes 0.4 seconds now (Apple M2).

**A server with a web page.** Type `RunInformath -server` and open `http://localhost:8080/`. The page has the command-line options, symbol tables that you can search and extend, drafts of missing entries, rendered formulas, and links to the places of errors. There is also a web API, and [deploy/](https://github.com/GrammaticalFramework/informath/tree/informath-0.5/deploy) has files for running the server on the internet (not yet tried on a real Ubuntu machine). See [doc/server.md](https://github.com/GrammaticalFramework/informath/blob/informath-0.5/doc/server.md).

**Agda, Lean and Rocq files as input.** `RunInformath -from-formalism=agda|lean|rocq <file>` informalizes a source file, or converts it to another formalism if combined with `-to-formalism`. In the other direction, `-to-formalism` now also translates rewrite rules and structures. See [what each system needs](https://github.com/GrammaticalFramework/informath/blob/informath-0.5/README.md#reading-agda-lean-and-rocq-files).

**Proof texts.** `-proof-text` now gives readable texts, in several languages, for proof terms and for tactic proofs read from Lean and Rocq. `-proof-text-with-statements` shows the theorems together with their proofs.

**Informath in Lean's editor.** The command `#informalize` shows the reading of a Lean declaration in VS Code. It uses the server and is found in [mathlib-informath/informalize](https://github.com/GrammaticalFramework/mathlib-informath/tree/main/informalize).

## Language

- Hypotheses on variables are combined: "let *n* be an even natural number", "let *x*, *y* ∈ *A* such that ...".
- Bounded quantifiers: "for all real numbers *ε* > 0"; negated existence: "there exists no ...".
- Algebraic structures, also as extensions: "a monoid is a semigroup *M* with ... such that ...".
- Definitions by cases: equations with "=", and conditions with a large left brace.
- Propositions as bullet lists, with `-bullet-lists`.
- Constants without a symbol table entry are shown as *c*(*x*, *y*) when their arguments are formulas.
- Larger vocabulary, including words for Mathlib's definitions in English, French, German, Swedish and Czech. Many of them were generated automatically and have not been checked by native speakers.
- French has been corrected in many places, and the experimental Czech, Finnish and Polish grammars have been extended.

## Symbol tables

- New directives. See the [table in doc/informalization-pipeline.md](https://github.com/GrammaticalFramework/informath/blob/informath-0.5/doc/informalization-pipeline.md).
  - `#HIDE`, `#IMPLICIT`, `#EXCLUDE`: hide implicit arguments, leave out the introductions of variables of given types, and leave out whole declarations
  - `#COERCION`, `#NEGATION`, `#FOLD`: read a combination of constants in a simpler way
  - `#VERBAL`, `#TYPENOUN`: prefer words to symbols, and name the elements of a type
- Entries are checked against the types of their constants, and Dedukti comments `(; ... ;)` are allowed.

## Other new options

- `-to-symbolic-latex`: statements in standard logical notation
- `-to-html-doc`: an HTML document with sources, readings in several languages, and proofs that can be folded
- `-typecheck`: when parsing text, keep only the readings that type-check in Dedukti
- `-roundtrip-safe` and `-check-nlg-semantics`: generate only variants whose meaning can be restored, or check this for all variants; see [doc/nlg-and-semantics.md](https://github.com/GrammaticalFramework/informath/blob/informath-0.5/doc/nlg-and-semantics.md)
- `-proof-trees`, `-proof-indent`, `-proof-goals`, `-godement`, `-force-symbolic` and others: see `RunInformath -help`

## Examples and tools

- [Mathlib informalized](https://grammaticalframework.github.io/mathlib-informath/mathlib-informath.html), and [the theorems of the list of 100 proved in Lean](https://github.com/GrammaticalFramework/mathlib-informath/tree/main/examples/100theorems)
- [Godement Tinkered](https://github.com/GrammaticalFramework/informath/blob/informath-0.5/tinkered/godement-tinkered.pdf) and [Godement bricolé](https://github.com/GrammaticalFramework/informath/blob/informath-0.5/tinkered/godement-bricole.pdf): *Algebra* formalized in Rocq by Claude agents and read back by Informath, in English and French
- [autoformalize/](https://github.com/GrammaticalFramework/informath/tree/informath-0.5/autoformalize): templates for autoformalization experiments with Claude Code
- [regression/](https://github.com/GrammaticalFramework/informath/tree/informath-0.5/regression): a regression test suite

## Upgrading from 0.4

- Take the program and the grammars from the same release: the 0.5 program does not work properly with the 0.4 grammars.
- The server and `-from-formalism` also need the files of this repository, with `INFORMATH_ROOT` pointing to it.
- The default readings have changed, so stored outputs will differ. Parsing has changed too: "and" between hypotheses now gives separate hypotheses, and "both A and B" gives one conjunction.
- `make` now builds the grammar for English, French and Swedish only. Use `make full_grammar` to add German and Czech, or `make all_grammars` for Finnish and Polish as well. Polish also needs `MarkupPol` from the source of the GF Resource Grammar Library, if your installed library lacks it.

## Known issues

- Parsing natural language to Dedukti is 3 to 5 times slower than in 0.4 on our test files `gflean-data.txt` and `naproche-zf-set.tex`, and one more example fails to parse in each.
- The Czech, Finnish and Polish grammars are still experimental.

## How it was made

Most of the work since 0.4 was done with Claude Code: 266 of the 313 commits before these notes are co-authored by Claude. The slides [What Claude Code has contributed to Informath](https://github.com/GrammaticalFramework/informath/blob/informath-0.5/doc/claude-commits-slides.pdf) go through them task by task, with the prompts, the outcomes, and what went wrong.

Thanks to @amelieled for cleaning up the Haskell code, the Makefile and the documentation, and to @inariksit for a fix on Mac.

**Full Changelog**: https://github.com/GrammaticalFramework/informath/compare/informath-0.4...informath-0.5
