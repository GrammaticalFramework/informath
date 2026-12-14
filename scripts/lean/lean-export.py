#!/usr/bin/env python3
"""Export the declarations of a Lean file to Informath's Dedukti dialect.

    python3 $INFORMATH/scripts/lean/lean-export.py File.lean [-out=<dir>] [-mapping=<file.tsv>] [-project=<dir>]
    # -> <dir>/File.dk, File.json, File-hide.dkgf, File-deps.dk, File-proofs.dk,
    #    File-tactics.json  (default <dir>: out)
    python3 $INFORMATH/scripts/lean/lean-tactic-units.py File <dir>
    # -> <dir>/File-tactic-units.json, for RunInformath -tactic-proof

Lean elaborates the file and Export.lean (next to this script) translates its
declarations (see there). No Lake project is needed for a file that imports
Lean's own libraries only. A file in a Lake project (a lakefile.lean or
lakefile.toml in its directory or above) is elaborated with `lake env` in
the project's directory, so that it can import the project's dependencies,
Mathlib say, which must be built; the project's Lean version must be one
that Export.lean compiles with.

The constants of mapping.tsv (next to this script) become Informath's base
constants; -mapping=<file.tsv> adds the lines of a project's own mapping,
which override those.

With -project=<dir> (a project like ../rocq's, with a config.py), the
structures of the file are exported as the Rocq exporter exports Records:
as Informath structures, unless the config says RECORDS_AS_STRUCTURES =
False (see structures() below).
"""
import glob, json, os, re, subprocess, sys, tempfile

HERE = os.path.dirname(os.path.abspath(__file__))
# the version of Lean that Export.lean is written for
LEAN_VERSION = (4, 36)


def too_old(lean, cwd, messages):
    """What to say if Export.lean itself did not compile (its errors are in
    the messages) and Lean is older than it is written for; else None."""
    if not re.search(r'Export\.lean:\d+:\d+: error', messages):
        return None
    r = subprocess.run(lean + ['--version'], cwd=cwd, capture_output=True, text=True)
    m = re.search(r'version (\d+)\.(\d+)[^\s,)]*', r.stdout)
    if not m or (int(m.group(1)), int(m.group(2))) >= LEAN_VERSION:
        return None
    return ('Lean is too old: this is %s, and Informath\'s scripts/lean/Export.lean, which does not compile with it, '
            'is written for Lean %d.%d.\n'
            'Install a newer Lean with elan, and make it the default (elan default <toolchain>) or set\n'
            'ELAN_TOOLCHAIN=<toolchain> when starting RunInformath, e.g. leanprover/lean4:v4.36.0-rc1.\n'
            'For a file in a Lake project, the version is that of the project\'s lean-toolchain.'
            % ((m.group(0),) + LEAN_VERSION))


def lake_root(d):
    """The directory of the Lake project that d is in, if any."""
    d = os.path.abspath(d)
    while True:
        if any(os.path.exists(os.path.join(d, f)) for f in ('lakefile.lean', 'lakefile.toml')):
            return d
        parent = os.path.dirname(d)
        if parent == d:
            return None
        d = parent


def load_config(d):
    """The settings of a project's config.py, as a dict."""
    path = os.path.join(d, 'config.py')
    conf = {'__file__': path}
    if os.path.exists(path):
        exec(compile(open(path).read(), path, 'exec'), conf)
    return conf


def top_args(s):
    """The top-level arguments of a Dedukti application or binder list: the
    parenthesized groups and the atoms of s."""
    out, depth, cur = [], 0, ''
    for c in s.strip():
        if c == '(':
            if depth == 0 and cur.strip():
                out.append(cur.strip())
                cur = ''
            depth += 1
            cur += c
        elif c == ')':
            depth -= 1
            cur += c
            if depth == 0:
                out.append(cur.strip())
                cur = ''
        elif c == ' ' and depth == 0:
            if cur.strip():
                out.append(cur.strip())
            cur = ''
        else:
            cur += c
    if cur.strip():
        out.append(cur.strip())
    return out


def prop_fields(ctor_line, fields):
    """The fields whose constructor arguments are proofs, from the constructor's
    declaration (mkR : (X : Elem Obj) -> ... -> (perp_in : Proof (...)) -> Str R)."""
    ty = ctor_line.split(' : ', 1)[1]
    binders = [a for a in top_args(ty.replace(' -> ', ' ')) if a.startswith('(') and ' : ' in a]
    binders = binders[len(binders) - len(fields):] if len(binders) >= len(fields) else binders
    return [fld for fld, b in zip(fields, binders) if b[1:].split(' : ', 1)[1].startswith('Proof')]


def token(name):
    return re.compile(r"(?<![\w'])%s(?![\w'])" % re.escape(name))


def by_constructor(dk, known, renames, mang):
    """A definition whose body is a structure's constructor applied to its
    fields (compositionLaw E := mkLawOfComposition (mappings E E) (...) p) as
    ../rocq/rocq-export.py has it: the constant declared, with a rewrite rule
    for each field that is not a proof (lawSet (compositionLaw E) --> mappings
    E E), which Informath reads as "the set of the law ... is ..."."""
    ctors = {}
    for n, s in known.items():
        ctors[renames[mang(n) + '__' + s['ctor']]] = s

    def one(m):
        name, ty, body = m.group(1), m.group(2), m.group(3)
        xs = []
        while True:
            mm = re.match(r"([\w']+) => (.*)$", body, re.S)
            if not mm:
                break
            xs.append(mm.group(1))
            body = mm.group(2)
        args = top_args(body)
        if not args or args[0] not in ctors:
            return m.group(0)
        s = ctors[args[0]]
        fields, fargs = s['fields'], args[1:]
        nparams = len(fargs) - len(fields)
        if nparams < 0:
            return m.group(0)
        params, fargs = fargs[:nparams], fargs[nparams:]
        lhs = ' '.join([name] + xs)
        lhs = '(%s)' % lhs if xs else lhs
        rules = ['[%s] %s --> %s' % (', '.join(xs), ' '.join([fld] + params + [lhs]), a)
                 for fld, a in zip(fields, fargs) if fld not in s.get('propFields', [])]
        if not rules:
            return m.group(0)
        return 'def %s : %s.\n%s.' % (name, ty, '\n'.join(rules))
    return re.sub(r"(?m)^def ([\w']+) : (.*?) :=\n  (.*?)\.$", one, dk)


def structures(out, mod, conf):
    """A Lean structure R of the project as an Informath structure, as
    ../rocq/rocq-export.py exports a Record: its kind R : Structure (with its
    parameters: Str Ring -> Structure), its constructor mkR (R.mk; a
    constructor of another name keeps its name) into Str R, and its fields
    by their own names (R.groupLaw is groupLaw: field names are to be unique
    in the project), all in the block of R; a variable of type R is of type
    Str R. The constructor's arguments are named as the project says
    (config.py FIELD_VARIABLES: field -> variable, lawSet -> X). The
    structures of the modules exported before (out/*.json) are renamed in
    this module's export as well; the module's json gets the constructor and
    the fields of each structure."""
    as_structures = conf.get('RECORDS_AS_STRUCTURES', True)
    fvars = conf.get('FIELD_VARIABLES', {})
    dkf = os.path.join(out, mod + '.dk')
    dk = open(dkf).read()
    decls = json.load(open(os.path.join(out, mod + '.json')))
    # the structures of this module: their constructor and fields, from the blocks
    tags = re.findall(r'\(; //LEAN:(\S+) ;\)', dk)
    blocks = dict(re.findall(r'\(; //LEAN:(\S+) ;\)\n([^\n]*)', dk))
    own = {}
    for d in decls:
        if d['kind'] == 'structure':
            n = d['lean']
            # the constructor and the fields: the declarations R.x that are
            # constants (not defs or theorems in R's namespace, R.IsEmbedded),
            # the fields taking the structure as their argument self
            parts = [t[len(n) + 1:] for t in tags if t.startswith(n + '.') and '.' not in t[len(n) + 1:]
                     and not blocks.get(t, '').startswith('def ')
                     and (t == tags[tags.index(n) + 1] or '(self : ' in blocks.get(t, ''))]
            ctor = parts[0] if parts else 'mk'
            own[n] = {'ctor': ctor, 'fields': parts[1:]}
    known = dict(own)
    for jf in glob.glob(os.path.join(out, '*.json')):
        if os.path.basename(jf)[:-5] == mod or jf.endswith('-tactics.json') or jf.endswith('-tactic-units.json'):
            continue
        try:
            for d in json.load(open(jf)):
                if isinstance(d, dict) and d.get('kind') == 'structure' and 'structureCtor' in d:
                    known.setdefault(d['lean'], {'ctor': d['structureCtor'], 'fields': d['fields'],
                                                 'propFields': d.get('propFields', [])})
        except (ValueError, KeyError):
            pass
    if not known:
        return
    mang = lambda n: n.replace('.', '__')
    renames = {}
    for n, s in known.items():
        r = mang(n)
        renames[r + '__' + s['ctor']] = 'mk' + r.split('__')[-1] if s['ctor'] == 'mk' else s['ctor']
        for fld in s['fields']:
            # by its bare name, unless another structure has a field of that name (FD.lhs, MVD.lhs)
            shared = sum(fld in t['fields'] for t in known.values()) > 1
            renames[r + '__' + fld] = r + '__' + fld if shared else fld
    kinds = [mang(n) for n in known]

    def rename(t):
        for a, b in renames.items():
            t = token(a).sub(b, t)
        if as_structures:
            for k in kinds:
                t = re.sub(r"(?<![\w'])Elem (\(?)%s(?![\w'])" % re.escape(k), r'Str \1%s' % k, t)
        return t

    def kind_line(m):
        line = m.group(0)
        if not as_structures:
            return line
        # the parameters without their names, as the Rocq exporter has them: Str Ring -> Structure
        head, ty = line.split(' : ', 1)
        ty = re.sub(r"\([\w']+ : ((?:[^()]|\([^()]*\))*)\) -> ", r'\1 -> ', ty)
        return head + ' : ' + re.sub(r'(Set|Type)\.$', 'Structure.', ty)

    for n, s in own.items():
        r = mang(n)
        # the block of R: its own tag, then the constructor's and the fields' without theirs
        for part in [s['ctor']] + s['fields']:
            dk = re.sub(r'\n*\(; //LEAN:%s ;\)\n' % re.escape(n + '.' + part), '\n', dk)
    dk = rename(dk)
    for n, s in own.items():
        r = mang(n)
        dk = re.sub(r'(?m)^%s : .*$' % re.escape(r), kind_line, dk)
        ctor = renames[r + '__' + s['ctor']]

        def ctor_line(m):
            line = m.group(0)
            for fld in s['fields']:
                if fld in fvars:
                    line = token(fld).sub(lambda _: fvars[fld], line)
            return line
        dk = re.sub(r'(?m)^%s : .*$' % re.escape(ctor), ctor_line, dk)
    # the data fields of each structure (not the proofs), for definitions by a constructor
    for n, s in own.items():
        ctor = renames[mang(n) + '__' + s['ctor']]
        m = re.search(r'(?m)^%s : .*$' % re.escape(ctor), dk)
        s['propFields'] = prop_fields(m.group(0), s['fields']) if m else []
    dk = by_constructor(dk, known, renames, mang)
    open(dkf, 'w').write(dk)
    # the constants declared for the module (earlier structures among them)
    deps = os.path.join(out, mod + '-deps.dk')
    if os.path.exists(deps):
        t = rename(open(deps).read())
        for k in kinds:
            t = re.sub(r'(?m)^%s : .*$' % re.escape(k), kind_line, t)
        open(deps, 'w').write(t)
    for suffix in ('-proofs.dk', '-hide.dkgf'):
        p = os.path.join(out, mod + suffix)
        if os.path.exists(p):
            open(p, 'w').write(rename(open(p).read()))
    tac = os.path.join(out, mod + '-tactics.json')
    if os.path.exists(tac):
        steps = json.load(open(tac))

        def walk(x):
            if isinstance(x, str):
                return rename(x)
            if isinstance(x, list):
                return [walk(y) for y in x]
            if isinstance(x, dict):
                return {k: (walk(v) if k in ('before', 'after', 'hyps', 'target') else v) for k, v in x.items()}
            return x
        json.dump([walk(s) for s in steps], open(tac, 'w'), ensure_ascii=False)
    for d in decls:
        if d['lean'] in own:
            s = own[d['lean']]
            d['structureCtor'] = s['ctor']
            d['constructor'] = renames[mang(d['lean']) + '__' + s['ctor']]
            d['fields'] = s['fields']
            d['propFields'] = s.get('propFields', [])
    json.dump(decls, open(os.path.join(out, mod + '.json'), 'w'), ensure_ascii=False, indent=0)


def rule_patterns(dk):
    """The rules of dk with every argument of a left-hand side that is a function
    type, (Elem A -> Prop) in List__nil (Elem A -> Prop), made a fresh pattern
    variable: patterns cannot contain arrows (in Dedukti nor in Informath), and
    such arguments are type arguments that typing determines."""
    def one(m):
        binds, lhs, rhs = m.group(1), m.group(2), m.group(3)
        out, i, n, new = [], 0, 0, []
        while i < len(lhs):
            if lhs[i] == '(':
                depth, j = 0, i
                while True:
                    depth += {'(': 1, ')': -1}.get(lhs[j], 0)
                    if depth == 0:
                        break
                    j += 1
                arg = lhs[i:j + 1]
                if _arrow_at_top(arg):
                    n += 1
                    v = 'T_%d' % n
                    while re.search(r'(?<![\w\'])%s(?![\w\'])' % v, m.group(0)):
                        n += 1
                        v = 'T_%d' % n
                    new.append(v)
                    out.append(v)
                    i = j + 1
                    continue
                out.append('(')
                i += 1
                continue
            out.append(lhs[i])
            i += 1
        if not new:
            return m.group(0)
        return '[%s] %s --> %s' % (', '.join([b for b in [binds.strip()] if b] + new), ''.join(out), rhs)
    return re.sub(r'(?m)^\[([^\]]*)\] (.*?) --> (.*)$', one, dk)


def _arrow_at_top(arg):
    """Whether the parenthesized arg is a function type: an arrow at its own depth."""
    depth = 0
    for k, c in enumerate(arg):
        depth += {'(': 1, ')': -1}.get(c, 0)
        if depth == 1 and arg[k:k + 2] == '->':
            return True
    return False


def main():
    files = [a for a in sys.argv[1:] if not a.startswith('-')]
    opts = dict(a[1:].split('=', 1) for a in sys.argv[1:] if a.startswith('-') and '=' in a)
    if len(files) != 1 or not files[0].endswith('.lean'):
        sys.exit(__doc__)
    path = os.path.abspath(files[0])
    out = os.path.abspath(opts.get('out', 'out'))
    os.makedirs(out, exist_ok=True)
    mapping = open(os.path.join(HERE, 'mapping.tsv')).read()
    if 'mapping' in opts:
        mapping += '\n' + open(opts['mapping']).read()
    with tempfile.NamedTemporaryFile('w', suffix='.tsv', delete=False) as f:
        f.write(mapping)
        mfile = f.name
    try:
        root = lake_root(os.path.dirname(path))
        lean = ['lake', 'env', 'lean'] if root else ['lean']
        cwd = root or os.path.dirname(path)
        r = subprocess.run(lean + ['--run', os.path.join(HERE, 'Export.lean'), path, out, mfile],
                           cwd=cwd, capture_output=True, text=True)
    finally:
        os.remove(mfile)
    old = too_old(lean, cwd, r.stdout + r.stderr) if r.returncode else None
    if old:
        sys.exit(old)
    sys.stdout.write(r.stdout)
    sys.stderr.write(r.stderr)
    if r.returncode == 0:
        dkf = os.path.join(out, os.path.basename(path)[:-5] + '.dk')
        if os.path.exists(dkf):
            text = rule_patterns(open(dkf).read())
            open(dkf, 'w').write(text)
    if r.returncode == 0 and 'project' in opts:
        structures(out, os.path.basename(path)[:-5], load_config(opts['project']))
    sys.exit(r.returncode)


if __name__ == '__main__':
    main()
