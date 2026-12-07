"""Agda's internal terms, as agda-export (Main.hs) writes them in JSON, and
their translation to Informath's Dedukti dialect.

The encoding is shallow, as in the hott-llm formalization of Rijke's book
(version 1): a type is a Set, its elements are Elem A, and a universe UU l is
Set itself; universe levels are dropped, as the book leaves them out.  A
function type is a Dedukti arrow in a binder, (f : (Elem A -> Elem B)), and
in the position of a type Pi A (x => B) (dependent) or Arr A B.  Agda's
implicit arguments are kept, so that the Dedukti has all arguments, and
hide.dkgf lists them (#HIDE) for the readings, which show what Rijke writes.

Terms (agda-export):

    ["var", name, elims]  ["def", qname, elims]  ["con", qname, elims]
    ["lam", hiding, name, body]  ["pi", hiding, name, dom, cod]
    ["sort", text]  ["lit", text]  ["level"]  ["other", text]

with elims [["app", hiding, term] | ["proj", qname]].
"""
import re
import unicodedata

LEVEL = 'Agda.Primitive.Level'
LEVEL_OPS = ('Agda.Primitive.lzero', 'Agda.Primitive.lsuc', 'Agda.Primitive._⊔_')
UNIVERSE_NAMES = ('UU',)          # the book's UU l, which is Set l

# characters of Agda names and their Dedukti spelling
CHARS = {
    '-': '_', 'ℕ': 'N', 'ℤ': 'Z', 'ℚ': 'Q', 'ℝ': 'R', 'Σ': 'Sigma', 'Π': 'Pi', '𝟙': 'unit', '𝟘': 'empty',
    '𝟚': 'two', '∙': 'concat', '⁻¹': 'inv', '∘': 'comp', '×': 'prod', '↔': 'iff', '≃': 'equiv', '~': 'htpy',
    '＝': 'Id', '≡': 'eq', '≤': 'leq', '<': 'lt', '+': 'plus', '·': 'dot', '¬': 'neg', '⊔': 'join', '→': 'to',
    '∀': 'all', '∃': 'ex', '⊢': 'turnstile', 'λ': 'lambda', '∈': 'in', '′': "'", '″': "''",
}
# Informath's base constants, which the names must not take
BASE_NAMES = set('''0 1 2 3 4 5 6 7 8 9 Cardinal Circle Complex Dig Elem Enum Eq Eqt Equ Geq Gt Int Leq List Lt Nat
Neq Num Polynomial Proof Prop Rat Real Set Vector abs and angleBetween arccos arcsin arctan area binomial bool
cardinality cartesian combinations combinationsFromSet complement congruent cons cos degree denumerable difference
disjoint div divide divisible divisor dotProduct element empty emptyset enum123 enumset equalset even exists
factorial false finite forall fst function gcd if iff infinite infinity inhabited integral intersection irrational
isRoot legendre length log member minus nd neg negative negativePart ni nil nn norm not notelement odd or orthogonal
pi plus positive positivePart pow powerset prime radius rational sigma sin sqrt square subset subseteq succ suchthat
superset superseteq tan times union universeset vectorPlus def thm Type'''.split())


def ident(name):
    """An Agda name (the last part of a qualified one) as a Dedukti identifier."""
    s = name
    if s.startswith('_') or s.endswith('_'):      # a mixfix operator: _∙_ is concat
        s = s.strip('_')
    out = []
    for ch in s:
        if ch in CHARS:
            out.append(CHARS[ch])
        elif ch.isascii() and (ch.isalnum() or ch in "_'"):
            out.append(ch)
        elif unicodedata.category(ch).startswith('L'):
            n = unicodedata.name(ch, '')
            m = re.search(r'(?:LETTER|SMALL|CAPITAL) (\w+)$', n)
            out.append(m.group(1).lower() if m and 'SMALL' in n else (m.group(1).capitalize() if m else 'u%X' % ord(ch)))
        elif ch.isdigit():
            out.append(str(unicodedata.digit(ch, 0)))
        else:
            out.append('u%X' % ord(ch))
    s = re.sub(r'_+', '_', ''.join(out)).strip('_') or 'x'
    if s[0].isdigit():
        s = 'n' + s
    return s


def short(qname):
    """The last part of a qualified Agda name: book.05-identity-types.concat is concat."""
    parts = qname.split('.')
    # a module name has dots, an operator name may too (_._ is rare): the last part
    return parts[-1] if parts[-1] else qname


def paren(s):
    s = s.strip()
    if re.fullmatch(r"[A-Za-z0-9_']+", s):
        return s
    if s.startswith('(') and s.endswith(')'):
        depth = 0
        for i, c in enumerate(s):
            depth += c == '('
            depth -= c == ')'
            if depth == 0 and i < len(s) - 1:
                break
        else:
            return s
    return '(%s)' % s


# the names that the Lean and Rocq exports also avoid (scripts/lean/Export.lean),
# avoided in the logic of Informath, so that the names are the same as theirs
LOGIC_BASE_NAMES = set('In bmem ite map max pair setof triple'.split())


class Names:
    """The Dedukti names of the Agda constants, distinct from each other and
    from Informath's base constants (and, in the logic of Informath, from the
    names the Lean and Rocq exports avoid)."""
    def __init__(self, logic=False):
        self.dk = {}
        self.base = BASE_NAMES | LOGIC_BASE_NAMES if logic else BASE_NAMES
        self.taken = set(self.base)

    def __call__(self, qname):
        if qname not in self.dk:
            base = ident(short(qname))
            n, i = base, 1
            while n in self.taken:
                # a base constant's name gets _ (neg_), a second one a number (unit2)
                n = base + '_' if base in self.base and i == 1 else '%s%d' % (base, i + 1)
                i += 1
            self.dk[qname] = n
            self.taken.add(n)
        return self.dk[qname]


class Translator:
    """Agda terms to Dedukti.  ctx: variable name -> 'level' | 'type' (a type
    or a family of types) | 'elem' (an element or a function)."""
    def __init__(self, env, names, propositions=(), variable_names=None):
        self.env = env            # qname -> definition (agda-export JSON)
        self.names = names
        # the names of variables by their types: the defaults, extended by the project's
        self.variable_names = dict(self.VARIABLE_NAMES, **(variable_names or {}))
        self.fresh_count = 0
        # the type families read as propositions (Curry-Howard): their elements
        # are proofs, Proof (Id A x y), and a definition into one is a theorem
        self.propositions = set(propositions)
        # the logic of Informath (prelude/Informath/Logic.agda): Agda's Prop
        # is Prop, an element of a proposition is a Proof, a function type
        # into a proposition is an implication or a universal statement
        self.logic = any(q.startswith('Informath.Logic.') for q in env)
        # Agda constant -> (Informath base constant, whether all its arguments
        # are kept, or only the explicit ones): mapping.tsv
        self.mapping = {}
        # the records exported as Informath structures -> their number of parameters
        self.records = {}
        # the Agda types of the variables in scope, where known (for the
        # parameters of projections, which Agda's terms leave out)
        self.types = {}
        # the variables that are propositions or predicates (R : Prop, P : Obj -> Prop)
        self.prop_vars = set()

    def is_prop_type(self, t):
        """Whether t is an application of one of the PROPOSITIONS families (Id
        x y); in the logic of Informath, any proposition: a constant or
        variable into Prop applied, or a function type into a proposition."""
        if t[0] in ('def', 'con') and short(t[1]) in self.propositions:
            return True
        if not self.logic:
            return False
        if t[0] == 'pi':
            return self.is_prop_type(t[4])
        if t[0] == 'var':
            return self.var(t[1], {}) in self.prop_vars
        if t[0] in ('def', 'con'):
            d = self.env.get(t[1])
            return d is not None and self.ends_in_prop(d['type'])
        return False

    def is_prop_sort(self, t):
        return t[0] == 'sort' and t[1].startswith('Prop')

    def ends_in_prop(self, t):
        """Whether t is Prop or a function type into Prop (a predicate)."""
        while t[0] == 'pi':
            t = t[4]
        return self.is_prop_sort(t)

    def is_record_type(self, t):
        return t[0] == 'def' and t[1] in self.records

    def declare(self, v, t):
        """A variable v of the Agda type t comes into scope."""
        self.types[v] = t
        if self.logic and self.ends_in_prop(t):
            self.prop_vars.add(v)
        else:
            self.prop_vars.discard(v)

    def prop(self, t, ctx):
        """A proposition: a function type is an implication (if A B) or a
        universal statement (forall A (x => B))."""
        if t[0] == 'pi':
            _, h, x, dom, cod = t
            dep = x not in ('_', '') and self.occurs(x, cod)
            if not dep and self.is_prop_type(dom):
                # A -> false is not A, as the prelude defines it (Agda unfolds
                # it in the arguments it infers)
                c = self.prop(cod, ctx)
                if c == 'false':
                    return 'not %s' % paren(self.prop(dom, ctx))
                return 'if %s %s' % (paren(self.prop(dom, ctx)), paren(c))
            v = self.binder(x, ctx, dom)
            self.declare(v, dom)
            ctx2 = dict(ctx, **{v: 'elem'})
            return 'forall %s (%s => %s)' % (paren(self.set(dom, ctx)), v, self.prop(self.rename(cod, x, v), ctx2))
        return self.term(t, ctx)

    def is_prop_family(self, t):
        """Whether t is a function type into a proposition: (x : A) -> x = x."""
        while t[0] == 'pi':
            t = t[4]
        return self.is_prop_type(t)

    # ---- variables
    def var(self, x, ctx):
        """The Dedukti name of a bound variable (its Agda name, made an identifier)."""
        v = ident(x) if x not in ('_', '') else 'x'
        if v in BASE_NAMES:
            v = v + '_'
        return v

    def fresh(self, base, ctx):
        i = 0
        while True:
            n = base if i == 0 else '%s%d' % (base, i)
            if n not in ctx:
                return n
            i += 1

    # names for variables by their types, as a mathematician would choose them,
    # keyed by the short Agda name of the type, 'function', 'type', or '' for
    # the rest; a project extends or replaces them with VARIABLE_NAMES in its
    # config.py (Translator(..., variable_names=...))
    VARIABLE_NAMES = {'Id': 'pqrs', '_＝_': 'pqrs', 'ℕ': 'nmkl', 'Nat': 'nmkl', 'ℤ': 'klmn',
                      'function': 'fgh', 'type': 'ABCD', '': 'xyzuvw',
                      # in the logic of Informath: hypotheses, and propositions
                      'proof': ['h', 'h1', 'h2', 'h3', 'h4', 'h5', 'h6', 'h7', 'h8', 'h9'],
                      'prop': 'RSTPQ'}

    def type_key(self, t):
        """The key of a type in VARIABLE_NAMES: its short Agda name, 'function', 'type', or ''."""
        if t is None:
            return ''
        if self.logic and self.is_prop_type(t):
            return 'proof'
        if self.logic and self.ends_in_prop(t):
            return 'prop'
        if t[0] == 'pi':
            return 'type' if self.is_kind(t) else 'function'
        if self.is_universe(t):
            return 'type'
        if t[0] == 'def':
            return short(t[1])
        return ''

    def has_names(self, t):
        """Whether the names of variables of type t are given (not the default ones)."""
        k = self.type_key(t)
        return k != '' and k in self.variable_names

    def pick(self, t, ctx, hint=None):
        """A name for a new variable of type t: the first of its VARIABLE_NAMES
        not in ctx, else the hint (Agda's name), else a primed or numbered one."""
        cands = self.name_candidates(t)
        if hint and hint not in ('_', '') and not self.has_names(t):
            v = self.var(hint, ctx)
            return v if v not in ctx else self.fresh(v, ctx)
        for c in cands:
            if c not in ctx and c not in self.env_names:
                return c
        return self.fresh(cands[0], ctx)

    def binder(self, x, ctx, typ=None):
        """A name for a new bound variable: Agda's, or for _ one chosen by its
        type (p, q for identifications, n, m for natural numbers, f, g for
        functions), and a fresh one for shadowing."""
        v = self.var(x, ctx)
        if x in ('_', ''):
            for c in self.name_candidates(typ):
                if c not in ctx and c not in self.env_names:
                    return c
            return self.fresh('x', ctx)
        if v in ctx:
            v = self.fresh(v, ctx)
        return v

    env_names = set()
    lambda_vars = set()   # the variables of the lambdas of the declaration
    unknown_params = []   # projections whose parameters could not be found (all translators)
    declaring = None      # the short name of the constant being declared

    def name_candidates(self, t):
        names = self.variable_names.get(self.type_key(t)) or self.variable_names.get('', 'xyzuvw')
        names = list(names) if isinstance(names, (list, tuple)) else list(names.replace(' ', ''))
        return names + [n + "'" for n in names]

    # ---- what a term is
    def is_level_type(self, t):
        return t[0] == 'def' and t[1] == LEVEL

    def is_level(self, t, ctx):
        if t[0] == 'level':
            return True
        if t[0] == 'var':
            return ctx.get(self.var(t[1], ctx)) == 'level'
        if t[0] == 'def':
            return t[1] in LEVEL_OPS
        return False

    def is_universe(self, t):
        return t[0] == 'sort' or (t[0] == 'def' and short(t[1]) in UNIVERSE_NAMES)

    def is_kind(self, t):
        """Whether the type t is a universe or a function into one (A -> UU l):
        its elements are types or families of types."""
        while t[0] == 'pi':
            t = t[4]
        return self.is_universe(t)

    def kept_args(self, elims, ctx):
        """The applied arguments without the levels: (hiding, term)."""
        return [(e[1], e[2]) for e in elims if e[0] == 'app' and not self.is_level(e[2], ctx)]

    # ---- types of bound variables (binders), and terms
    def binder_type(self, t, ctx):
        """The Dedukti type of a variable of the Agda type t."""
        if self.is_prop_sort(t):
            return 'Prop'
        if self.logic and t[0] == 'pi' and self.is_prop_type(t):
            return 'Proof %s' % paren(self.prop(t, ctx))
        if self.is_record_type(t):
            return 'Str %s' % paren(self.term(t, ctx))
        if self.is_universe(t):
            return 'Set'
        if t[0] == 'pi':
            _, h, x, dom, cod = t
            if self.is_level_type(dom):
                return self.binder_type(cod, dict(ctx, **{self.var(x, ctx): 'level'}))
            v = self.binder(x, ctx, dom)
            d = self.binder_type(dom, ctx)
            ctx2 = dict(ctx, **{v: 'type' if self.is_kind(dom) else 'elem'})
            c = self.binder_type(self.rename(cod, x, v), ctx2)
            if x not in ('_', '') and self.occurs(x, cod):
                return '((%s : %s) -> %s)' % (v, d, c)
            return '(%s -> %s)' % (d, c)
        if self.is_prop_type(t):
            return 'Proof %s' % paren(self.term(t, ctx))
        return 'Elem %s' % paren(self.set(t, ctx))

    def set(self, t, ctx):
        """A type in the position of a set (an argument of a type former)."""
        if self.is_prop_sort(t):
            return 'Prop'
        if self.is_universe(t):
            return 'UU'
        if t[0] == 'pi':
            _, h, x, dom, cod = t
            if self.is_level_type(dom):
                return self.set(cod, dict(ctx, **{self.var(x, ctx): 'level'}))
            v = self.binder(x, ctx, dom)
            ctx2 = dict(ctx, **{v: 'type' if self.is_kind(dom) else 'elem'})
            if x not in ('_', '') and self.occurs(x, cod):
                return 'Pi %s (%s => %s)' % (paren(self.set(dom, ctx)), v, self.set(self.rename(cod, x, v), ctx2))
            return 'Arr %s %s' % (paren(self.set(dom, ctx)), paren(self.set(cod, ctx2)))
        return self.term(t, ctx)

    def term(self, t, ctx):
        k = t[0]
        if k == 'var':
            return self.app(self.var(t[1], ctx), t[2], ctx, t)
        if k in ('def', 'con'):
            if self.logic:
                t = [k, t[1], self.eta_args(t)]
            if t[1] in self.mapping:
                name, keep = self.mapping[t[1]]
                elims = t[2] if keep else [e for e in t[2] if not (e[0] == 'app' and e[1] != 'v')]
                return self.app(name, elims, ctx, t)
            if self.is_universe(t):
                return 'UU'
            return self.app(self.names(t[1]), t[2], ctx, t)
        if k == 'lam':
            _, h, x, body = t
            v = self.binder(x, ctx)
            # in the logic of Informath, the variables of the lambdas of a
            # proof are distinct (two cases assuming r would be one line)
            if self.logic:
                while v in self.lambda_vars:
                    v = self.fresh(re.sub(r'\d+$', '', v) or 'x', set(ctx) | self.lambda_vars)
                self.lambda_vars.add(v)
            # a lambda over a level is dropped with the level
            if self.is_level_lambda(t):
                return self.term(body, dict(ctx, **{self.var(x, ctx): 'level'}))
            return '%s => %s' % (v, self.term(self.rename(body, x, v), dict(ctx, **{v: 'elem'})))
        if k == 'pi':
            return self.prop(t, ctx) if self.logic and self.is_prop_type(t) else self.set(t, ctx)
        if k == 'sort':
            return 'Prop' if self.is_prop_sort(t) else 'UU'
        if k == 'lit':
            return t[1].strip('"')
        if k == 'level':
            return 'lzero'
        return 'unknown'

    def is_level_lambda(self, t):
        return False

    def app(self, head, elims, ctx, src=None):
        out = head
        for i, e in enumerate(elims):
            if e[0] == 'proj':
                # a projection of a structure: its parameters, which Agda leaves
                # out, from the type of the projected term (act M is act L M)
                params = []
                f = self.env.get(e[1], {})
                rec = self.field_record(e[1])
                if rec and self.records.get(rec) and src is not None:
                    rt = self.type_of(src[:2] + [elims[:i]])
                    if rt and rt[0] == 'def' and rt[1] == rec:
                        params = [paren(self.arg(a[2], ctx)) for a in rt[2] if a[0] == 'app' and not self.is_level(a[2], ctx)]
                    else:
                        self.unknown_params.append('%s in %s' % (short(e[1]), self.declaring))
                out = ' '.join([self.names(e[1])] + params + [paren(out)])
            elif not self.is_level(e[2], ctx):
                out = '%s %s' % (out, paren(self.arg(e[2], ctx)))
        return out

    def arg(self, a, ctx):
        if self.logic and a[0] == 'pi' and self.is_prop_type(a):
            return self.prop(a, ctx)
        if a[0] == 'pi' or self.is_universe(a):
            return self.set(a, ctx)
        return self.term(a, ctx)

    # ---- predicates as λs
    def eta_args(self, t):
        """The arguments of a constant, a predicate among them eta-expanded
        where Agda has contracted it (Exists Obj R is exists Obj (x => R x),
        setOf X Bijective is setOf X (f => Bijective f)): always for the
        constants of the mapping (exists), and for a constant otherwise (a
        predicate variable stays, read by the FUNCTION_FORMS of the project)."""
        d = self.env.get(t[1])
        if not d:
            return t[2]
        ty, out = d['type'], []
        always = t[1] in self.mapping
        for e in t[2]:
            if e[0] != 'app' or ty is None or ty[0] != 'pi':
                out.append(e)
                ty = None
                continue
            dom, a = ty[3], e[2]
            # a predicate (always for exists), or a function given as a
            # constant partly applied (mappingBy X Y (glue g h U))
            if dom[0] == 'pi' and (self.ends_in_prop(dom) or not self.is_kind(dom)) and \
                    a[0] in ('var', 'def', 'con') and \
                    ((always and self.ends_in_prop(dom)) or a[0] in ('def', 'con')):
                a = self.eta(a, dom)
            out.append([e[0], e[1], a])
            ty = ty[4]
        return out

    def eta(self, a, dom):
        used = set()
        def names(u):
            if isinstance(u, list):
                if len(u) >= 2 and u[0] in ('var', 'lam', 'pi') and isinstance(u[1 if u[0] == 'var' else 2], str):
                    used.add(u[1 if u[0] == 'var' else 2])
                for w in u:
                    names(w)
        names(a)
        xs, d = [], dom
        cands = [c for c in 'xyzuvw' + 'abcdefg']
        while d[0] == 'pi':
            x = next(c for c in cands if c not in used and c not in xs)
            xs.append(x)
            d = d[4]
        body = [a[0], a[1], list(a[2]) + [['app', 'v', ['var', x, []]] for x in xs]]
        for x in reversed(xs):
            body = ['lam', 'v', x, body]
        return body

    # ---- the types of terms, for the parameters of projections
    def field_record(self, f):
        """The record of a field (its qualified name less the last part)."""
        r = f.rsplit('.', 1)[0]
        return r if r in self.records else None

    def type_of(self, t):
        """The Agda type of a term, where it can be found: a variable's from
        its binder, a constant's from its declaration, instantiated by the
        arguments and projections applied."""
        k = t[0]
        if k == 'var':
            ty = self.types.get(self.var(t[1], {}))
        elif k == 'def':
            ty = self.env.get(t[1], {}).get('type')
        else:
            return None
        cur = [k, t[1], []]
        for e in t[2] if len(t) > 2 else []:
            if ty is None:
                return None
            if e[0] == 'app':
                if ty[0] != 'pi':
                    return None
                ty = self.subst(ty[4], ty[2], e[2])
            else:
                rec = self.field_record(e[1])
                if not rec or ty[0] != 'def' or ty[1] != rec:
                    return None
                ft = self.env.get(e[1], {}).get('type')
                for a in ty[2]:
                    if a[0] != 'app' or ft is None or ft[0] != 'pi':
                        continue
                    ft = self.subst(ft[4], ft[2], a[2])
                if ft is None or ft[0] != 'pi':
                    return None
                ty = self.subst(ft[4], ft[2], cur)
            cur = [cur[0], cur[1], cur[2] + [e]]
        return ty

    def subst(self, t, x, s):
        """t with the term s for the variable x."""
        if x in ('_', ''):
            return t
        def go(u):
            if isinstance(u, list) and u:
                if u[0] == 'var' and len(u) >= 3 and u[1] == x:
                    es = [go(w) for w in u[2]]
                    if s[0] in ('var', 'def', 'con'):
                        return [s[0], s[1], list(s[2]) + es]
                    return s if not es else ['other', 'applied']
                if u[0] == 'lam' and u[2] == x:
                    return u
                if u[0] == 'pi' and u[2] == x:
                    return u[:3] + [go(u[3]), u[4]]
                return [go(w) for w in u]
            return u
        return go(t)

    # ---- variables in terms
    def occurs(self, x, t):
        if isinstance(t, list):
            if len(t) >= 2 and t[0] == 'var' and t[1] == x:
                return True
            if t and t[0] in ('lam',) and t[2] == x:
                return False
            if t and t[0] == 'pi' and t[2] == x and x != '_':
                return self.occurs(x, t[3])
            return any(self.occurs(x, u) for u in t[1:])
        return False

    def rename(self, t, x, v):
        """t with the variable x named v (the Dedukti name chosen for it); the
        JSON names variables by their Agda names, which the translation keeps
        unless they clash, so that renaming is rare."""
        if v == self.var(x, {}) or x == '':
            return t
        def go(u):
            if isinstance(u, list):
                if len(u) >= 2 and u[0] == 'var' and u[1] == x:
                    return ['var', v] + [go(w) for w in u[2:]]
                if u and u[0] == 'lam' and u[2] == x:
                    return u
                # (a pi named _ is not dependent: it binds nothing, and a _
                # in its body is the variable of a lambda named _ outside)
                if u and u[0] == 'pi' and u[2] == x and x != '_':
                    return u[:3] + [go(u[3]), u[4]]
                return [go(w) for w in u]
            return u
        return go(t)

    # ---- declarations
    def decl_type(self, t, ctx=None, params=0, hints=None):
        """An Agda type as a Dedukti declaration type: its leading binders as
        binders, (A : Set) -> (x : Elem A) -> Elem B; and the hidden argument
        positions among those kept (1-based), and the context.  The first
        params binders (a constructor's parameters, which Agda leaves out of
        the constructor's applications) are not counted in the positions."""
        ctx = dict(ctx or {})
        parts, hidden, i, n = [], [], 0, 0
        while t[0] == 'pi':
            _, h, x, dom, cod = t
            n += 1
            # an anonymous binder named as the clause names its variable
            if x in ('_', '') and hints and n <= len(hints) and hints[n - 1]:
                x = hints[n - 1]
            if self.is_level_type(dom):
                ctx[self.var(x, ctx)] = 'level'
                t = cod
                continue
            v = self.binder(x, ctx, dom)
            bt = self.binder_type(dom, ctx)
            self.declare(v, dom)
            parts.append('(%s : %s)' % (v, bt))
            if n > params:
                i += 1
                if h != 'v':
                    hidden.append(i)
            ctx[v] = 'type' if self.is_kind(dom) else ('proof' if self.is_prop_family(dom) else 'elem')
            t = self.rename(cod, x, v)
        if self.is_prop_sort(t):
            res = 'Prop'
        elif self.logic and self.is_prop_type(t):
            res = 'Proof %s' % paren(self.prop(t, ctx))
        elif self.is_record_type(t):
            res = 'Str %s' % paren(self.term(t, ctx))
        elif self.is_universe(t):
            # a family of the PROPOSITIONS (Id) is a predicate
            res = 'Prop' if self.declaring in self.propositions else 'Set'
        elif self.is_prop_type(t):
            res = 'Proof %s' % paren(self.term(t, ctx))
        else:
            res = 'Elem %s' % paren(self.set(t, ctx))
        return ' -> '.join(parts + [res]), hidden, ctx

    def pattern(self, p, ctx):
        """A clause pattern as a Dedukti pattern."""
        k = p[0]
        if k == 'var':
            return self.var(p[1], ctx)
        if k == 'con':
            args = [self.pattern(q, ctx) for h, q in p[2] if not self.level_pattern(q, ctx)]
            return ' '.join([self.names(p[1])] + [paren(a) for a in args])
        if k == 'lit':
            return p[1].strip('"')
        return '_'

    def level_pattern(self, p, ctx):
        return p[0] == 'var' and ctx.get(self.var(p[1], ctx)) == 'level'
