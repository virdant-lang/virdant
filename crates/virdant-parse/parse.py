#!/usr/bin/env python3
#> Tiny generic LR(1) parser. Usage: parse.py GRAMMAR.json INPUT
import json, sys

def sym_text(s):
    if 'terminal' in s:
        return s['terminal']
    nt = s['nonterminal']
    return nt if isinstance(nt, str) else nt_text(nt)

def nt_text(nt):
    if 'symbol' in nt:
        return sym_text(nt['symbol']) + ('+' if nt.get('repeat') else '')
    return '(' + ' '.join(sym_text(x) for x in nt['symbols']) + ')' + ('+' if nt.get('repeat') else '')

def sym_key(s):
    if 'terminal' in s:
        return ('T', sym_text(s))
    nt = s['nonterminal']
    return ('N', nt if isinstance(nt, str) else nt_text(nt))

data = json.load(open(sys.argv[1]))
prods = []
for p in data['productions']:
    lhs = p['lhs']
    lkey = ('N', lhs) if isinstance(lhs, str) else ('N', nt_text(lhs))
    prods.append((lkey, [sym_key(s) for s in p['rhs']]))

#> Start symbol: a plain-named nonterminal that never appears on any rhs.
used = {s for _, rhs in prods for s in rhs}
start = sorted({l for l, _ in prods if isinstance(l[1], str) and not l[1].startswith('(')} - used)[0]
prods.append((('N', '~S~'), [start]))  # augmented production, index len(prods)-1

terms = {s[1] for _, rhs in prods for s in rhs if s[0] == 'T'}

#> FIRST sets; '' marks epsilon.
first = {}
while True:
    changed = False
    for lhs, rhs in prods:
        f = first.setdefault(lhs, set())
        add, nullable = set(), True
        for s in rhs:
            sf = {s[1]} if s[0] == 'T' else first.setdefault(s, set())
            add |= sf - {''}
            if '' not in sf:
                nullable = False
                break
        if nullable:
            add.add('')
        if not add <= f:
            f |= add
            changed = True
    if not changed:
        break

def closure(items):
    out, todo = set(items), list(items)
    while todo:
        p, dot, la = todo.pop()
        rhs = prods[p][1]
        if dot == len(rhs) or rhs[dot][0] == 'T':
            continue
        X = rhs[dot]
        las, nullable = set(), True
        for s in rhs[dot + 1:]:
            sf = {s[1]} if s[0] == 'T' else first.setdefault(s, set())
            las |= sf - {''}
            if '' not in sf:
                nullable = False
                break
        if nullable:
            las.add(la)
        for q, (l, _) in enumerate(prods):
            if l == X:
                for la2 in las:
                    if (q, 0, la2) not in out:
                        out.add((q, 0, la2))
                        todo.append((q, 0, la2))
    return frozenset(out)

def move(items, X):
    moved = [(p, d + 1, la) for p, d, la in items
             if d < len(prods[p][1]) and prods[p][1][d] == X]
    return closure(moved) if moved else None

#> Canonical LR(1) collection -> ACTION / GOTO.
states = {closure({(len(prods) - 1, 0, '$')}): 0}
action, gotos = {}, {}
work = [next(iter(states))]
while work:
    st = work.pop()
    i = states[st]
    act = {}
    got = {}
    for p, d, la in st:
        rhs = prods[p][1]
        if d < len(rhs):
            X = rhs[d]
            if X not in got:
                nx = move(st, X)
                if nx not in states:
                    states[nx] = len(states)
                    work.append(nx)
                got[X] = states[nx]
        elif p == len(prods) - 1 and la == '$':
            if la in act and act[la] != ('accept', None):
                sys.exit('conflict')
            act[la] = ('accept', None)
        else:
            if la in act and act[la] != ('reduce', p):
                sys.exit(f'conflict in state {i} on {la!r}')
            act[la] = ('reduce', p)
    action[i] = act
    gotos[i] = got

def fmt(p):
    lhs, rhs = prods[p]
    return f"{lhs[1]} => {' '.join(s[1] for s in rhs) if rhs else 'ε'}"

#> Naive tokenizer: longest literal match against the grammar's terminals
#> (quotes are syntax, so they are stripped only for matching the input),
#> otherwise a bare word; all-digit words become 'Nat' if the grammar has it.
def strip_quotes(t):
    return t[1:-1] if t.startswith('"') and t.endswith('"') else t

def tokenize(text):
    stripped = {strip_quotes(t) for t in terms}
    lits = sorted((t for t in stripped if t and t != '$'), key=len, reverse=True)
    out, i = [], 0
    while i < len(text):
        if text[i].isspace():
            i += 1
            continue
        for lit in lits:
            if text.startswith(lit, i):
                out.append(lit)
                i += len(lit)
                break
        else:
            j = i
            while j < len(text) and (text[j].isalnum() or text[j] == '_'):
                j += 1
            if j == i:
                sys.exit(f'tokenizer: unexpected char {text[i]!r}')
            w = text[i:j]
            i = j
            out.append('Nat' if w.isdigit() and 'Nat' in stripped else w)
    return out

tokens = tokenize(open(sys.argv[2]).read()) + ['$']
verbatim = {strip_quotes(t): t for t in terms}
print(f'{len(prods) - 1} productions, start {start[1]}, {len(states)} LR(1) states')

stack = [(0, '')]
tree = []
i, step = 0, 1
while True:
    state = stack[-1][0]
    tok = tokens[i]
    tokv = verbatim.get(tok, tok)
    ns = gotos[state].get(('T', tokv), gotos[state].get(('T', tok)))
    act = action[state].get(tokv)
    if ns is None and act is None:
        sys.exit(f'parse error: unexpected {tok!r} in state {state}')
    if ns is not None:
        kind, arg = 'shift', ns
    else:
        kind, arg = act
    if kind == 'shift':
        print(f'{step:3}. shift  {tok} -> state {arg}')
        stack.append((arg, tok))
        tree.append((tokv, []))
        i += 1
    elif kind == 'reduce':
        print(f'{step:3}. reduce {fmt(arg)}')
        lhs, rhs = prods[arg]
        kids = [tree.pop() for _ in rhs][::-1]
        tree.append((lhs[1], kids))
        for _ in rhs:
            stack.pop()
        ns = gotos[stack[-1][0]][lhs]
        print(f'      goto   [{lhs[1]}] -> state {ns}')
        stack.append((ns, lhs[1]))
    else:
        print(f'{step:3}. accept')
        break
    step += 1

#> Parse tree; skip the artificial ~S~ / __Calc wrappers.
root = tree[0]
while root[0] in ('~S~', '__Calc') and len(root[1]) == 1:
    root = root[1][0]
print('parse tree:')

def render(node, prefix='', is_last=True, is_root=True):
    if is_root:
        print(node[0])
    else:
        print(prefix + ('└── ' if is_last else '├── ') + node[0])
    child_prefix = ('    ' if is_last else '│   ') if not is_root else ''
    for k, kid in enumerate(node[1]):
        render(kid, prefix + child_prefix, k == len(node[1]) - 1, False)

render(root)
