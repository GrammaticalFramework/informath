#!/usr/bin/env python3
"""Compare probability files for ranking: how the best readings change.

    python3 scripts/probs_test.py BASE.probs CAND.probs [CAND2.probs ...]
    python3 scripts/probs_test.py compiled my.probs --lang=Fre --diff=out.md
    python3 scripts/probs_test.py compiled my.probs \\
        --corpus='mathlib.dk::-add-symboltables=table.dkgf -bullet-lists' --chunk=20

Each .probs file has lines "fun prob", as grammars/Informath.probs; the name
`compiled` stands for the probabilities compiled into the grammar (no -probs).
RunInformath reads the corpus once with each file (-json -probs=FILE), keeps
the best reading of each statement, and prints for each file:

  readings     statements read (and failures, with no reading)
  formula%     share of the characters of the readings inside $...$
  chars        mean characters per reading
  verbal       relations written in words that have a formula, such as
               "is equal to", "is less than", "divides", "is an element of"
  let-be       hypotheses "Let x be ..." / "Let x and y be ...", as opposed to
               "Let $x \\in A$"
  changed      best readings different from the first file's,
               more formula / more words / same share

--diff=FILE writes the changed readings (first file, candidate) as Markdown,
with the more formula ones and the more verbal ones apart. The corpus is a
list of "file.dk" or "file.dk::extra flags"; the default is Informath's test
files read in the regression suite (exx, top100, sets, maps, topo, algebra,
cartesian).
"""
import argparse, json, os, re, subprocess, sys

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
DEFAULT_CORPUS = [
    'test/exx.dk', 'test/top100.dk', 'test/sets.dk', 'test/cartesian.dk', 'test/algebra.dk',
    'test/maps.dk::-add-symboltables=test/maps.dkgf',
    'test/topo.dk::-add-symboltables=test/topo.dkgf',
]
VERBAL = [r'\bis equal to\b', r'\bare equal\b', r'\bis distinct from\b', r'\bare distinct\b',
          r'\bis (?:strictly )?less than\b', r'\bis (?:strictly )?greater than\b',
          r'\bdivides\b', r'\bis an element of\b', r'\bare elements of\b', r'\bis a subset of\b',
          r'\bthe sum of\b', r'\bthe product of\b', r'\bthe difference (?:of|between)\b',
          r'\bthe quotient of\b']
LET_BE = r'\b(?:Let|let) (?:\$[^$]*\$(?:,| and)? ?)+be\b'


def runinformath():
    built = sorted((os.path.join(d, 'RunInformath') for d, _, fs in os.walk(os.path.join(ROOT, '.stack-work'))
                    if 'RunInformath' in fs and d.endswith(os.path.join('build', 'RunInformath'))),
                   key=os.path.getmtime)
    return built[-1] if built else 'RunInformath'


def pieces(path, chunk):
    """The file, or with --chunk its declarations (separated by blank lines) in
    files of chunk declarations each, so that one that fails or hangs costs only
    its chunk."""
    if not chunk:
        return [path]
    import tempfile
    blocks = [b for b in re.split(r'\n\s*\n', open(path, encoding='utf-8').read()) if b.strip()]
    d = tempfile.mkdtemp(prefix='probs_test')
    out = []
    for k in range(0, len(blocks), chunk):
        f = os.path.join(d, '%05d.dk' % k)
        open(f, 'w', encoding='utf-8').write('\n\n'.join(blocks[k:k + chunk]) + '\n')
        out.append(f)
    return out


def read(run, probs, corpus, lang, chunk=0, timeout=120):
    """name -> best reading, for one probability file."""
    out, failures = {}, 0
    for spec in corpus:
        path, _, extra = spec.partition('::')
        cmd = [run, '-json', '-no-back-to-dedukti', '-languages=' + lang] + \
              (['-probs=' + probs] if probs != 'compiled' else []) + extra.split()
        for piece in pieces(path, chunk):
            try:
                r = subprocess.run(cmd + [piece], capture_output=True, text=True, cwd=ROOT,
                                   timeout=timeout if chunk else None)
            except subprocess.TimeoutExpired:
                failures += chunk
                continue
            if r.returncode:
                if chunk:
                    failures += chunk
                    continue
                sys.exit('RunInformath failed on %s with %s:\n%s' % (path, probs, r.stderr[-800:]))
            for i, line in enumerate(r.stdout.split('\n')):
                if not line.strip().startswith('{'):
                    continue
                j = json.loads(line)
                ws = j.get('originalDedukti', '').split()
                name = '%s:%s' % (os.path.basename(path),
                                  (ws[1] if ws and ws[0] in ('def', 'thm', 'inj') else ws[0]) if ws else i)
                res = (j.get('nlgResults') or {}).get('Informath' + lang) or []
                if res:
                    out[name] = res[0]['lin']
                else:
                    failures += 1
    return out, failures


def math_share(s):
    inside = sum(len(m) for m in re.findall(r'\$[^$]*\$', s))
    return inside / max(1, len(s))


def stats(readings):
    rs = list(readings.values())
    n = max(1, len(rs))
    chars = sum(len(r) for r in rs)
    inside = sum(sum(len(m) for m in re.findall(r'\$[^$]*\$', r)) for r in rs)
    return {
        'formula%': 100.0 * inside / max(1, chars),
        'chars': chars / n,
        'verbal': sum(len(re.findall(p, r)) for r in rs for p in VERBAL),
        'let-be': sum(len(re.findall(LET_BE, r)) for r in rs),
    }


def main():
    ap = argparse.ArgumentParser(description=__doc__.split('\n')[0])
    ap.add_argument('probs', nargs='+', help='.probs files; "compiled" for the grammar\'s own')
    ap.add_argument('--corpus', action='append', help='file.dk or "file.dk::flags" (repeatable)')
    ap.add_argument('--lang', default='Eng')
    ap.add_argument('--chunk', type=int, default=0,
                    help='read in chunks of this many declarations (blank-line separated); '
                         'a chunk that fails or times out counts as failures')
    ap.add_argument('--timeout', type=int, default=120, help='seconds per chunk (with --chunk)')
    ap.add_argument('--diff', help='write the changed readings to this Markdown file')
    args = ap.parse_args()
    if 'INFORMATH_ROOT' not in os.environ:
        os.environ['INFORMATH_ROOT'] = ROOT
    corpus = args.corpus or DEFAULT_CORPUS
    run = runinformath()
    results = []
    for p in args.probs:
        if p != 'compiled' and not os.path.exists(p):
            sys.exit('no such file: ' + p)
        readings, failures = read(run, os.path.abspath(p) if p != 'compiled' else p, corpus, args.lang, args.chunk, args.timeout)
        results.append((p, readings, failures))
    base = results[0][1]
    print('%-28s %9s %9s %7s %7s %7s  %s' % ('probabilities', 'readings', 'formula%', 'chars', 'verbal', 'let-be',
                                            'changed (more formula / more words / same)'))
    diffs = []
    for p, readings, failures in results:
        s = stats(readings)
        changed = [(k, base[k], readings[k]) for k in readings if k in base and readings[k] != base[k]]
        more_f = [c for c in changed if math_share(c[2]) > math_share(c[1]) + 1e-9]
        more_w = [c for c in changed if math_share(c[2]) < math_share(c[1]) - 1e-9]
        same = len(changed) - len(more_f) - len(more_w)
        print('%-28s %5d%s %9.1f %7.1f %7d %7d  %s' % (
            os.path.basename(p)[:28], len(readings), ('/%d' % failures if failures else '   ').ljust(4),
            s['formula%'], s['chars'], s['verbal'], s['let-be'],
            '%d (%d / %d / %d)' % (len(changed), len(more_f), len(more_w), same) if p is not results[0][0] else '-'))
        if p is not results[0][0]:
            diffs.append((p, more_f, more_w, [c for c in changed if c not in more_f and c not in more_w]))
    if args.diff:
        with open(args.diff, 'w', encoding='utf-8') as f:
            f.write('# Readings changed by the probabilities (against %s, %s)\n' % (results[0][0], args.lang))
            for p, more_f, more_w, same in diffs:
                f.write('\n## %s\n' % p)
                for title, cs in (('More formula', more_f), ('More words', more_w), ('Same share', same)):
                    f.write('\n### %s (%d)\n\n' % (title, len(cs)))
                    for k, a, b in sorted(cs):
                        f.write('- `%s`\n  - before: %s\n  - after: %s\n' % (k, a, b))
        print('changed readings -> ' + args.diff)


if __name__ == '__main__':
    main()
