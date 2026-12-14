# RunInformath as a server

`RunInformath -server` reads the grammar, the base module and the symbol tables once,
and then answers HTTP requests at `http://localhost:8080/`, where a web page sends them.
Each request works like a command line: flags, an input format and an input text.
The answer is what the command line would print.

```
make server                          # = RunInformath -server
RunInformath -server -port=8093 -timeout=30 \
  -symboltable-menu=share/baseconstants.dkgf,<dir>/definitions.dkgf,<dir>/mathlib.dkgf,<dir>/structures.dkgf
```

The server listens only on localhost.

At startup, the server checks that its grammar has all functions of `share/InformathEng.pgf`,
which is compiled together with `src/Informath.hs` and so has the functions whose trees the program builds.
If any are missing, it warns on standard error and in a banner on the page, because they would be
shown as `[Function]` in the output. This happens when the full grammar is older than the English one,
for instance after a `git pull` without `make full_grammar` (or `make multi_grammar`).

## Flags at startup and in requests

The flags given at startup hold for all requests. They include those that build the environment:
`-base`, `-grammar`, `-symboltables`, `-add-symboltables` and `-symboltable-lang`.
`-grammar` defaults to `share/InformathFull.pgf`, so that all its languages can be used.
The server itself has these flags:

| flag | meaning | default |
|------|---------|---------|
| `-port=<int>` | the port | 8080 |
| `-timeout=<seconds>` | the time limit of each request | 60 |
| `-symboltable-menu=<file.dkgf>+` | the symbol tables that requests can choose | the tables in `share/` |
| `-base-menu=<file.dk>+` | the base modules that requests can choose | the modules in `share/` |
| `-public-url=<url>+` | the addresses (`https://informath.example.org`) at which a proxy serves the page: requests with that `Host` and `Origin` are accepted too | none |
| `-formalisms=<name>+` | the formalisms whose source can be sent: `agda`, `lean`, `rocq`, or `none`; the others are refused with 403 and not on the page | all |
| `-max-jobs=<int>` | translations (`/run`, `/check-entries`, `/draft-entries`, `/macros`) at a time; more are refused with 503 | 4 |
| `-max-input=<int>` | the largest request in characters; larger ones are refused with 413 | 1000000 |

The tables of `-symboltables` or `-add-symboltables` (by default `share/baseconstants.dkgf`)
are always in the menu, and they are the default choice. In the same way, the modules of `-base`
(by default `share/baseconstants.dk`) are always in the base module menu, and the default choice.

A request can give any other flag of `RunInformath -help`, such as `-to-lang`, `-languages`,
`-to-formalism`, `-variations`, `-json` or `-proof-text`. It can also give `-from-lang`:
the morphology of each language is built the first time a request uses it.
Flags that read or write files or run exports (`-from-formalism`, `-export-dir`, `-loop`, ...)
are refused with status 400; Agda, Lean and Rocq source is sent as input instead (below).

## The requests

| request | answer |
|---------|--------|
| `GET /` | the web page, `web/index.html` (read at each request, so it can be edited while the server runs) |
| `GET /help` | `RunInformath -help` |
| `GET /info` | JSON: the languages, the flags allowed in requests, the symbol table menu, the time limit, the warnings of the grammar check |
| `POST /run` or `GET /run` | form fields `args`, `format`, `input`, optionally `symboltables`, `entries` and `base` |
| `GET /macros`, `POST /macros` | `symboltables`, `entries`: the LaTeX macros of the tables and entries, in JSON, for KaTeX |
| `GET /katex/...` | KaTeX (`web/katex/`): `katex.min.js`, `katex.min.css` and the fonts, no other files |
| `POST /draft-entries` | form fields `input`, `format`, `symboltables`, `base`, `entries`: JSON with drafts of entries for the constants of a Dedukti, Agda, Lean or Rocq input that have none (theorems excepted), and notes; for text input, the words that are not in the grammar |
| `POST /check-entries` | form fields `entries`, `symboltables`, `format`, `input`: the entries parsed one by one, and the table checked against the input if it is Dedukti |
| `GET /base-module?name=...` | the text of a base module in the menu |
| `GET /symboltables?q=...&tables=...` | JSON: the lines of the tables (default all in the menu) that contain `q`, case ignored; at most 1000, with the total count |

`format` is the suffix that the input file would have on the command line: `dk`, `tex` (or `txt`, `md`),
`dktex`, `gft`, `dkgf`, `json`, or `agda`, `lean`, `v` (Rocq). With `stdin`, or no format, the input is
standard input, as with `-formalize`, `-find-gf`, `-linearize` or plain Dedukti.

With `agda`, `lean` or `v`, the input is written in a fresh temporary directory (an Agda file named
after its `module` line, the others `Input`) and read as with `-from-formalism`: exported to Dedukti
by `scripts/<formalism>/`, with the symbol table of the export added to the chosen tables, and with
the same flags as a `.dk` file (`-proof-text`, `-to-html-doc`, `-to-formalism`, ...). The directory is
removed afterwards. If the export fails, the answer has the messages of Agda, Lean or Rocq.

`symboltables` is a comma-separated list of names in the menu (file names). Like `-symboltables`, it replaces
the default tables, and the tables are read in the order of the menu, later entries overriding earlier ones.
Each combination is built when it is first asked for and then kept: the first request with
the 27,000 lines of the Mathlib definitions takes about 0.3 seconds, and later ones are as fast as the others.

`base` is a comma-separated list of names in the base module menu. Like `-base`, it replaces the default
base module: the modules are read as one, in the order of the menu. The base module is used by `-typecheck`
and `-proof-text`, and in the proof texts of Agda, Lean and Rocq input, where the export's rules are added to it. Each module is parsed when first used.

`entries` are symbol table lines typed in on the page, in the syntax of `.dkgf` files. They are added after the
chosen tables, so they override them, and they are not kept: a request with entries builds its table anew.
Each entry is first parsed with the grammar, as with `-try-symboltable`; if some cannot be, the request is refused
(status 400) with the report. `/check-entries` gives the report without running anything, and if all entries
can be parsed, it also checks the whole table against the Dedukti input, as `RunInformath <file>.dkgf` checks
a table against the base module: the constants of the input (not theorems) that have no entry, a `#i` beyond
the arguments of a constant, and forms whose types do not fit the constant's. The Link button puts the page's state (format, flags, language, input, tables, base modules, entries) in the
fragment of the page's address (`#...`, which is not sent to the server) and copies the link; opening it restores
the state. Copy command copies shell commands that do the same on the command line (the input and the entries
written to files with here-documents, then `RunInformath` with the tables and base modules as paths), and Copy
curl the same request to the server with `curl --data-urlencode`.

In error messages, the locations (Dedukti's "line 3, column 7", `Input.lean:2:21`, `File "./Input.v", line 4`,
`M.agda:3.5-6`, and "line 2 BAD" of the entries) are links that select the line in the input or the entries; the
first is selected at once. The cursor's line and column are shown under the input.

Text output is shown with its formulas (`$...$`) rendered by KaTeX, which the server serves itself from
`web/katex/` (version and license in its README), so the page needs nothing from the internet. The macros of
the chosen symbol tables and of your entries (`\Natural`, `\divides`, ...) are given to KaTeX. The "rendered
math" checkbox switches back to the raw text. LaTeX documents (`-to-latex-doc`, `-proof-text`) are shown as
a page: their sections, tables (the proof texts), lists and paragraphs as HTML, with the formulas by KaTeX
and the macros of the document's `\newcommand`s; `prooftree`s, which KaTeX cannot draw, stay as LaTeX.
Code (`-to-formalism`, `-formalize`, ...) and JSON are always shown raw.

The page's Draft entries button asks for drafts: for each constant without an entry, phrases made of its
name (split at `__`, `_` and capitals, without a leading "is" or "has") and type ("#1 is perfect", "#1 and #2 are
coprime", "the cube of #1", ...) are parsed with the grammar, and the first that can be is the draft; if none can,
the draft is a comment to edit. For Agda, Lean and Rocq input (by POST only), the drafts are made for its export to
Dedukti, with the constants named as in the export (Agda's `even` is `even_`) and with the symbol tables that the
export gives. The page's Example button loads
some entries with a Dedukti input that uses them.

```
curl localhost:8080/run --data-urlencode format=dk --data-urlencode args=-to-lang=Fre \
     --data-urlencode input='prop10 : Proof (even 0).'
```

### As URLs

All requests except Agda, Lean and Rocq input can be given as URLs, with the form fields as query
parameters, and so typed in the browser's address bar, linked to, or fetched by a script:

```
http://localhost:8080/run?format=dk&input=prop10 : Proof (even 0).
http://localhost:8080/run?format=dk&args=-to-lang=Fre -variations&input=prop10 : Proof (even 0).
http://localhost:8080/run?format=tex&input=every natural number is even or odd .
http://localhost:8080/run?format=dk&args=-to-symbolic-latex&input=p : Proof (forall Nat (n => Eq (plus n 0) n)).
http://localhost:8080/run?format=dk&input=p : Proof (coprime 2 3).&entries=coprime : "%231 and %232 are coprime"
http://localhost:8080/run?format=stdin&args=-find-gf&input=prime number
http://localhost:8080/symboltables?q=coprime&tables=mathlib.dkgf
http://localhost:8080/check-entries?entries=perfect : "%231 is perfect"
```

A browser encodes spaces and most other characters itself, but these must be written as escapes:
`#` as `%23` (else it starts the fragment of the URL), `+` as `%2B` (else it is a space), `&` as `%26`
and, in a value, `%` as `%25`. Outside a browser, `curl -G --data-urlencode` encodes everything:

```
curl -G localhost:8080/run --data-urlencode format=dk --data-urlencode 'input=prop10 : Proof (even 0).'
```

Agda, Lean and Rocq input can only be sent by POST (status 405 otherwise): a GET can be made by any web
page (a link, an image) without the `Origin` header that the safety check uses.

The answer is `text/plain`, or `text/html` with `-to-html-doc`. An error, such as a Dedukti parse error,
has status 500 and the message, and a request over the time limit has status 503.

## From Lean's editor: `#informalize`

The project [mathlib-informath](https://github.com/GrammaticalFramework/mathlib-informath)
uses the server from inside Lean: `#informalize c` in a Lean file shows the
reading of the declaration `c` in Lean's infoview (VS Code), and `informal c :
"..."` gives an entry for a constant in the format of a `.dkgf` line. The Lean
side exports the declaration to Dedukti and sends it to `/run`, with
`/macros`, `/draft-entries` and `/check-entries`. The server needs that
project's symbol tables in its menu; its `informalize/README.md` tells how to
set everything up from scratch.

## Safety

Exporting Agda, Lean or Rocq source means elaborating it, and elaboration can run programs.
So the server has three safeguards:

1. **A check of the source** (`src/FormalismFilter.hs`). The input is refused (status 400, with the
   lines and reasons) if it contains, anywhere, also in comments and strings:
   - Lean: `#eval`, `run_cmd`, `run_elab`, `run_meta`, `run_tac`, `initialize`, the commands that define
     syntax and elaborators (`elab`, `macro`, `syntax`, ...), `unsafe`, `implemented_by`, `extern`, `init`,
     `native_decide` and `native`, the elaborator attributes, `include_str`; and any `import` other than of `Init`.
     Without the Lean library, the file cannot reach the elaborator, so it cannot define new commands or tactics.
   - Rocq: `Load`, `Declare ML Module` and `Add ML Path` (the token `ML`), `LoadPath`, `Redirect`, `Extraction`,
     `Cd`, `Drop`; and any `Require` other than of the standard library (`From Stdlib Require Import Lia`,
     `Require Import Stdlib.Arith`; also `Coq` and `Corelib`).
   - Agda: `--allow-exec`, without which type checking cannot run programs.

   A keyword is always written as the same token, so it cannot be hidden; a false alarm in a comment
   only means that the comment must be changed. But this is a denylist: it lowers the risk, and does not
   prove the input harmless.
2. **Only the server's own page.** A request whose `Host` header is not `localhost:<port>` or `127.0.0.1:<port>`
   (DNS rebinding), whose `Origin` header is another site's, or whose `Sec-Fetch-Site` header (which browsers
   give with every request) is not `same-origin` or `none` (an address typed in), gets status 403: another web
   page open in the browser could otherwise send requests to the server. As older browsers do not give
   `Sec-Fetch-Site`, Agda, Lean and Rocq input is only accepted by POST, which always has an `Origin`.
3. **The time limit kills the export.** The export runs in a process group of its own, which is interrupted
   at the time limit, with the Lean, Rocq or Agda process that the script started.

The server listens on localhost only. To offer it on the internet, put it behind a proxy with HTTPS and
give the proxy's address with `-public-url`; `deploy/` has the files and a script for doing it on Ubuntu with
nginx and systemd (`deploy/README.md`). There the formalisms are off (`-formalisms=none`) unless you enable them.

## Code

`src/InformathServer.hs` is the server. To run a request, it calls `runText` of `app/RunInformath.hs`, the
same function that the command line uses on the contents of its input file, or for Agda, Lean and Rocq
`fromFormalism`, as `-from-formalism` does. It calls `runText` with the
environment of the request, `envWithFlags` of `src/InformathAPI.hs` applied to the request's flags,
with the chosen symbol table. The HTTP library is `httpd-shed`, which GF also uses.
