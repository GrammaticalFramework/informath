#!/usr/bin/env python3
"""Mark the rewrite rules of doc/nlg-and-semantics.md that were added by
Claude: a rule line (a line of a code block with ==> or ==>>) gets
"(Claude <commit>)" at its end if

  * it uses a function of the grammar that Claude added
    (doc/grammar-provenance.tsv, scripts/grammar-provenance.py): the rule
    cannot be older than the function; or
  * the first commit that wrote a line of Haskell with both its left-hand
    function and its right-hand function (G<lhs>...G<rhs>, the way the passes
    are written: one clause per line) was made with Claude (a Co-Authored-By:
    Claude trailer); or
  * the present code has a clause whose pattern starts with G<lhs> and whose
    result, on that line or the next three, has G<rhs>, and the first commits
    that wrote those result lines (git log -S, the line as it is now) were all
    made with Claude.

The left-hand function is the first function of the grammar on the line
(on a line that starts with ==>, that of the rule before it), the right-hand
one the first after the arrow. A rule whose code was rewritten by Claude
counts by its first version. Old marks are removed first, so the script can
be run again after the document changes.

    python3 scripts/grammar-provenance.py > doc/grammar-provenance.tsv
    python3 scripts/mark-claude-rules.py [-n]      # -n: only print
"""
import re, subprocess, sys

DOC = 'doc/nlg-and-semantics.md'
MARK = re.compile(r'\s+\(Claude [0-9a-f]{7,}\)$')

prov = {}
for l in open('doc/grammar-provenance.tsv', encoding='utf-8').read().split('\n')[1:]:
    if l:
        f, d, h, c = l.split('\t')
        prov[f] = (h, c == 'yes')

cache = {}
def first_code_commit(lhs, rhs):
    key = (lhs, rhs)
    if key not in cache:
        out = subprocess.run(['git', 'log', '--reverse', '-G', r'\bG%s\b.*\bG%s\b' % (lhs, rhs),
                              '--format=%h %(trailers:key=Co-Authored-By,valueonly,separator=;)', '--', '*.hs'],
                             capture_output=True, text=True).stdout.split('\n')
        line = out[0] if out and out[0] else ''
        cache[key] = (line.split(' ')[0], 'claude' in line.lower()) if line else None
    return cache[key]

# rules whose commit is known from reading it, where the evidence above
# misses it or finds another (a rule line, by its text, and the commit)
KNOWN = [
    ('==>  PropHypo (AndProp [p, q1, ..., qn])*', '67be119'),       # samePredicate
    ('==>  Noun1Prop n (AndExp [e, e1, ..., en])', '67be119'),      # groupProps, nouns
    ('CoreNotProp (ExistProp aks p)   ==>  ExistNoProp aks p*', '9e031c0'),
    ('Noun1Prop n (BothAndExp x y)', '67be119'),
    ('Noun1Prop n e                     ==>  AndProp', '67be119'),
    ('PropClause p     ==>', '8178447'),                            # splitClauses
    ('VarsHypo xs k                     ==>  BareVarsHypo', '2b3c701'),
]

SRC = {}
def src_lines():
    if not SRC:
        import glob
        for path in glob.glob('src/*.hs'):
            SRC[path] = open(path, encoding='utf-8').read().split('\n')
    return SRC

def clause_commit(lhs, rhs):
    key = ('clause', lhs, rhs)
    if key in cache:
        return cache[key]
    found = []
    for path, ls in src_lines().items():
        for i, l in enumerate(ls):
            if re.match(r'\s*G%s\b' % re.escape(lhs), l):
                for j in range(i, min(i + 4, len(ls))):
                    if re.search(r'\bG%s\b' % re.escape(rhs), ls[j].split('->', 1)[-1] if j == i else ls[j]):
                        found.append(ls[j].strip()); break
    commits = []
    for text in found[:6]:
        out = subprocess.run(['git', 'log', '--reverse', '-S', text, '--format=%h %(trailers:key=Co-Authored-By,valueonly,separator=;)',
                              '--', '*.hs'], capture_output=True, text=True).stdout.split('\n')
        if out and out[0]:
            commits.append((out[0].split(' ')[0], 'claude' in out[0].lower()))
    cache[key] = commits[0] if commits and all(c for _, c in commits) else None
    return cache[key]

def funs(text):
    return [t for t in re.findall(r"\b[A-Z][\w']*", text) if t in prov]

def main():
    dry = '-n' in sys.argv
    lines = open(DOC, encoding='utf-8').read().split('\n')
    incode, last_lhs, n, marked = False, None, 0, 0
    for k, line in enumerate(lines):
        if line.startswith('```'):
            incode = not incode
        line = MARK.sub('', line)
        lines[k] = line
        if not (line.startswith('    ') or incode) or '==>' not in line:
            continue
        n += 1
        left, right = line.split('==>', 1)
        right = right.lstrip('>')
        lf = funs(left)
        lhs = lf[0] if lf else last_lhs
        if lf:
            last_lhs = lf[0]
        rf = funs(right.split('|')[0])
        why = next((h for text, h in KNOWN if text in line), None)
        for f in ([] if why else funs(line.split('  |')[0] if '  |' in line else line)):
            if prov[f][1]:
                why = prov[f][0]; break
        if not why and lhs and rf:
            c = first_code_commit(lhs, rf[0])
            if c and c[1]:
                why = c[0]
            elif not c or not c[1]:
                c = clause_commit(lhs, rf[0])
                if c:
                    why = c[0]
        if why:
            marked += 1
            lines[k] = line + '   (Claude %s)' % why
            if dry:
                print(lines[k].strip())
    print('%d rule lines, %d marked as added by Claude' % (n, marked), file=sys.stderr)
    if not dry:
        open(DOC, 'w', encoding='utf-8').write('\n'.join(lines))

main()
