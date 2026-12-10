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

The tables of `-symboltables` or `-add-symboltables` (by default `share/baseconstants.dkgf`)
are always in the menu, and they are the default choice.

A request can give any other flag of `RunInformath -help`, such as `-to-lang`, `-languages`,
`-to-formalism`, `-variations`, `-json` or `-proof-text`. It can also give `-from-lang`:
the morphology of each language is built the first time a request uses it.
Flags that read or write files or run exports (`-from-formalism`, `-export-dir`, `-loop`, ...)
are refused with status 400.

## The requests

| request | answer |
|---------|--------|
| `GET /` | the web page, `web/index.html` (read at each request, so it can be edited while the server runs) |
| `GET /help` | `RunInformath -help` |
| `GET /info` | JSON: the languages, the flags allowed in requests, the symbol table menu, the time limit, the warnings of the grammar check |
| `POST /run` or `GET /run` | form fields `args`, `format`, `input`, optionally `symboltables` |
| `GET /symboltables?q=...&tables=...` | JSON: the lines of the tables (default all in the menu) that contain `q`, case ignored; at most 1000, with the total count |

`format` is the suffix that the input file would have on the command line: `dk`, `tex` (or `txt`, `md`),
`dktex`, `gft`, `dkgf` or `json`. With `stdin`, or no format, the input is standard input, as with
`-formalize`, `-find-gf`, `-linearize` or plain Dedukti.

`symboltables` is a comma-separated list of names in the menu (file names). Like `-symboltables`, it replaces
the default tables, and the tables are read in the order of the menu, later entries overriding earlier ones.
Each combination is built when it is first asked for and then kept: the first request with
the 27,000 lines of the Mathlib definitions takes about 0.3 seconds, and later ones are as fast as the others.

```
curl localhost:8080/run --data-urlencode format=dk --data-urlencode args=-to-lang=Fre \
     --data-urlencode input='prop10 : Proof (even 0).'
```

The answer is `text/plain`, or `text/html` with `-to-html-doc`. An error, such as a Dedukti parse error,
has status 500 and the message, and a request over the time limit has status 503.

## Code

`src/InformathServer.hs` is the server. To run a request, it calls `runText` of `app/RunInformath.hs`, the
same function that the command line uses on the contents of its input file. It calls `runText` with the
environment of the request, `envWithFlags` of `src/InformathAPI.hs` applied to the request's flags,
with the chosen symbol table. The HTTP library is `httpd-shed`, which GF also uses.

## Not yet

- Symbol table entries typed in on the page, parsed and checked (as with `-try-symboltable`) and added to the chosen tables.
- A choice of base modules as well (needed by `-typecheck` and `-proof-text` with other theories than the default).
