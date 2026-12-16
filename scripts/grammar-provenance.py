#!/usr/bin/env python3
"""Who added each function of the abstract syntax: the first commit, in the
whole history (all directories, all versions of the grammar), whose diff
declares it in a .gf file (a line "F : ..." or "F, G : ..."), and whether
that commit was made with Claude (its message has a Co-Authored-By: Claude
trailer, as every commit made with Claude Code has had since July 2026).

    python3 scripts/grammar-provenance.py > doc/grammar-provenance.tsv

doc/grammar-provenance.tsv: function, date, commit, claude (yes/no). It is
read by scripts/InformathBNF.hs, which marks the rules of functions added by
Claude in doc/informath-bnf.md, and by scripts/mark-claude-rules.py for
doc/nlg-and-semantics.md. A function that was renamed counts as added when
its present name first appeared; one added, removed and added again, at its
first addition.
"""
import re, subprocess, sys

DECL = re.compile(r'^\+\s*(?:fun\s+|data\s+)?([A-Z][\w\']*(?:\s*,\s*[A-Z][\w\']*)*)\s*:\s')

def main():
    log = subprocess.run(['git', 'log', '--reverse', '-p', '-U0', '--no-renames',
                          '--format=@@COMMIT %h %ad %(trailers:key=Co-Authored-By,valueonly,separator=;)',
                          '--date=short', '--', '*.gf'],
                         capture_output=True, text=True, errors='replace').stdout
    first, commit = {}, None
    for line in log.split('\n'):
        if line.startswith('@@COMMIT '):
            parts = line.split(' ', 3)
            commit = (parts[1], parts[2], 'yes' if re.search(r'claude', parts[3] if len(parts) > 3 else '', re.I) else 'no')
            continue
        m = DECL.match(line)
        if m and commit:
            for f in re.split(r'\s*,\s*', m.group(1)):
                first.setdefault(f, commit)
    # only the functions that the present grammars declare
    import glob
    present = set()
    for path in glob.glob('grammars/*.gf'):
        for line in open(path, encoding='utf-8', errors='replace'):
            m = DECL.match('+' + line)
            if m:
                present.update(re.split(r'\s*,\s*', m.group(1)))
    print('function\tdate\tcommit\tclaude')
    for f in sorted(first):
        if f not in present:
            continue
        h, d, c = first[f]
        print('%s\t%s\t%s\t%s' % (f, d, h, c))

main()
