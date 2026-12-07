"""Compare formalizations of the same text in different systems (Rocq, Lean,
Agda, Dedukti...), each read by Informath into an index.json.

    python3 compare_formalizations.py [options] DIR ...

Each DIR holds a formalization: its sources (.v, .lean, .agda, .dk) and the
index.json made by scripts/rocq/rocq-index.py (readings, formulas, proof
texts). The output is Markdown tables:

- size: source files, lines of code without comments and blank lines, and
  their characters; lines of the proofs (proofSource of the declarations);
- coverage: declarations by kind, proof texts, and the counts of the comment
  markers given by -marker (e.g. PENDING, AXIOM) and of the tags of
  sentences of the text (-tag);
- text: words of the readings and proof texts, lines of the proof texts
  (full and, if there are, shortened): total, mean, median, maximum;
- the longest proof texts;
- with -chapters, declarations and proof texts by chapter (the number in the
  module name).

Options:

  -sources=DIR:GLOB     the sources of DIR (default: the files of a known
                        extension in DIR and its subdirectories, except build
                        directories and subdirectories with an index.json of
                        their own); may be repeated
  -name=DIR:NAME        the column name of DIR (default: its base name)
  -marker=NAME:REGEX    count the lines of the sources matching REGEX
  -tag=REGEX            count the distinct sentence ids (group 1) in the sources
  -chapters             a table by chapter
  -update=FILE          replace the tables in FILE between the lines
                        <!-- generated:NAME --> and <!-- /generated:NAME -->
                        (NAME: size, coverage, text, longest, chapters),
                        leaving the rest of FILE as it is

For example, in a project with rocq/, lean/ and agda/:

  python3 compare_formalizations.py -marker='PENDING:(--|\\(\\*) PENDING' \\
      -chapters -update=COMPARISON.md rocq lean agda
"""
import glob, json, os, re, statistics, sys

COMMENTS = {  # line comment, block open, block close (nested)
    '.v': (None, '(*', '*)'),
    '.lean': ('--', '/-', '-/'),
    '.agda': ('--', '{-', '-}'),
    '.dk': (None, '(;', ';)'),
}
BUILD_DIRS = {'out', '_build', '.lake', '.git', '__pycache__', 'node_modules', 'prelude'}


def strip_comments(src, ext):
    "the source without its comments, in one pass, so that a block opener inside a line comment is not one"
    line, opens, closes = COMMENTS[ext]
    out, depth, i, n = [], 0, 0, len(src)
    while i < n:
        if depth == 0 and line and src.startswith(line, i):
            j = src.find('\n', i)
            i = n if j < 0 else j
            continue
        if src.startswith(opens, i):
            depth += 1; i += len(opens); continue
        if depth and src.startswith(closes, i):
            depth -= 1; i += len(closes); continue
        if not depth:
            out.append(src[i])
        i += 1
    return ''.join(out)


def code_lines(src, ext):
    return [l for l in strip_comments(src, ext).split('\n') if l.strip()]


def default_sources(d):
    found = []
    for root, dirs, files in os.walk(d):
        dirs[:] = sorted(x for x in dirs if x not in BUILD_DIRS and not x.startswith('.')
                         and not os.path.exists(os.path.join(root, x, 'index.json')))
        found += [os.path.join(root, f) for f in sorted(files) if os.path.splitext(f)[1] in COMMENTS]
    # Dedukti only if there is nothing else (it is the export otherwise)
    other = [f for f in found if not f.endswith('.dk')]
    return other or found


def proof_rows(d, key):
    p = d.get(key) or {}
    return p.get('Eng') or []


def words(t):
    return len(re.findall(r'\S+', t))


def stats(xs):
    if not xs:
        return dict(total=0, mean=0, median=0, max=0)
    return dict(total=sum(xs), mean=round(statistics.mean(xs), 1), median=statistics.median(xs), max=max(xs))


def chapter_of(module):
    m = re.search(r'(\d+)\D*$', module or '')
    return int(m.group(1)) if m else None


def decl_name(d):
    for k in ('agda', 'lean', 'coq', 'dk'):
        if d.get(k):
            return d[k]
    return '?'


def measure(d, sources, markers, tag):
    files = sources or default_sources(d)
    size = dict(files=len(files), code_lines=0, code_chars=0)
    marks = {name: 0 for name in markers}
    tags = set()
    for f in files:
        src = open(f, encoding='utf-8').read()
        lines = code_lines(src, os.path.splitext(f)[1])
        size['code_lines'] += len(lines)
        size['code_chars'] += sum(len(l) for l in lines)
        for name, rx in markers.items():
            marks[name] += sum(1 for l in src.split('\n') if re.search(rx, l))
        if tag:
            tags |= set(re.findall(tag, src))
    index = json.load(open(os.path.join(d, 'index.json'), encoding='utf-8'))
    ds = index['declarations'] if isinstance(index, dict) else index
    ext = os.path.splitext(files[0])[1] if files else '.dk'
    size['proof_code_lines'] = sum(len(code_lines(x.get('proofSource') or '', ext)) for x in ds)
    kinds = {}
    for x in ds:
        kinds[x.get('kind', '?')] = kinds.get(x.get('kind', '?'), 0) + 1
    full = [(len(proof_rows(x, 'proof')), decl_name(x)) for x in ds if proof_rows(x, 'proof')]
    short = [len(proof_rows(x, 'proofShort')) for x in ds if proof_rows(x, 'proofShort')]
    text = dict(reading_words=sum(words((x.get('readings') or {}).get('Eng', '')) for x in ds),
                proof_words=sum(words(' '.join(str(r[1]) for r in proof_rows(x, 'proof'))) for x in ds),
                full=stats([n for n, _ in full]), short=stats(short) if short else None)
    chapters = {}
    for x in ds:
        c = chapter_of(x.get('module'))
        a = chapters.setdefault(c, [0, 0])
        a[0] += 1
        a[1] += bool(proof_rows(x, 'proof'))
    return dict(size=size, declarations=len(ds), kinds=kinds, proof_texts=len(full), markers=marks,
                tagged=len(tags) if tag else None, text=text, longest=sorted(full, reverse=True)[:5],
                chapters=chapters)


def num(x):
    if isinstance(x, float):
        return num(int(x)) if x.is_integer() else '%.1f' % x
    if isinstance(x, int):
        return '{:,}'.format(x).replace(',', ' ')
    return str(x)


def table(header, rows):
    out = ['| ' + ' | '.join(header) + ' |', '|' + '---|' * len(header)]
    out += ['| ' + ' | '.join(num(c) for c in r) + ' |' for r in rows]
    return '\n'.join(out)


def tables(names, ms, with_chapters):
    cols = [''] + names
    t = {}
    t['size'] = table(cols, [
        ['source files'] + [m['size']['files'] for m in ms],
        ['lines of code (no comments, no blank lines)'] + [m['size']['code_lines'] for m in ms],
        ['characters of code'] + [m['size']['code_chars'] for m in ms],
        ['lines of proofs'] + [m['size']['proof_code_lines'] for m in ms],
    ])
    kinds = sorted({k for m in ms for k in m['kinds']})
    rows = [['declarations'] + [m['declarations'] for m in ms]]
    rows += [['- ' + k] + [m['kinds'].get(k, 0) for m in ms] for k in kinds]
    rows += [['proof texts'] + [m['proof_texts'] for m in ms]]
    rows += [[name] + [m['markers'][name] for m in ms] for name in ms[0]['markers']]
    if ms[0]['tagged'] is not None:
        rows += [['sentences of the text tagged'] + [m['tagged'] for m in ms]]
    t['coverage'] = table(cols, rows)
    rows = [['words of the readings'] + [m['text']['reading_words'] for m in ms],
            ['words of the proof texts'] + [m['text']['proof_words'] for m in ms]]
    for key, label in (('full', 'proof text lines'), ('short', 'shortened proof text lines')):
        if any(m['text'][key] for m in ms):
            for s in ('total', 'mean', 'median', 'max'):
                rows.append(['%s, %s' % (label, s)] + [(m['text'][key] or {}).get(s, '–') for m in ms])
    t['text'] = table(cols, rows)
    t['longest'] = table(['', 'longest proof texts (lines)'],
                         [[n, ', '.join('`%s` %d' % (x.rpartition('.')[2], k) for k, x in m['longest'])]
                          for n, m in zip(names, ms)])
    if with_chapters:
        chs = sorted({c for m in ms for c in m['chapters'] if c is not None})
        t['chapters'] = table(['§'] + ['%s decl. / proofs' % n for n in names],
                              [[c] + ['%d / %d' % tuple(m['chapters'].get(c, [0, 0])) for m in ms] for c in chs])
    return t


def update(path, ts):
    text = open(path, encoding='utf-8').read() if os.path.exists(path) else ''
    for name, tab in ts.items():
        begin, end = '<!-- generated:%s -->' % name, '<!-- /generated:%s -->' % name
        if begin in text and end in text:
            a, b = text.index(begin) + len(begin), text.index(end)
            text = text[:a] + '\n' + tab + '\n' + text[b:]
    open(path, 'w', encoding='utf-8').write(text)


def main(argv):
    opts = [a for a in argv if a.startswith('-')]
    dirs = [a.rstrip('/') for a in argv if not a.startswith('-')]
    if not dirs:
        print(__doc__); return
    sources, names, markers, tag, upd = {}, {}, {}, None, None
    for o in opts:
        k, _, v = o.lstrip('-').partition('=')
        if k == 'sources':
            d, _, g = v.partition(':')
            sources.setdefault(d.rstrip('/'), []).extend(sorted(glob.glob(os.path.join(d, g))))
        elif k == 'name':
            d, _, n = v.partition(':')
            names[d.rstrip('/')] = n
        elif k == 'marker':
            n, _, rx = v.partition(':')
            markers[n] = rx
        elif k == 'tag':
            tag = v
        elif k == 'update':
            upd = v
    ms = [measure(d, sources.get(d), markers, tag) for d in dirs]
    ts = tables([names.get(d, os.path.basename(d)) for d in dirs], ms, '-chapters' in opts)
    if upd:
        update(upd, ts)
        print('updated', upd, ':', ', '.join(ts))
    else:
        for name, tab in ts.items():
            print('<!-- generated:%s -->\n%s\n<!-- /generated:%s -->\n' % (name, tab, name))


if __name__ == '__main__':
    main(sys.argv[1:])
