#!/usr/bin/env python3
#> Interprets the LR(1) table emitted by:
#>   virdant-parse grammar --table --json virdant.grammar > table.json
#> Usage: parse.py [--json] grammar.grammar tokens.json
#> Builds the table for the grammar via virdant-parse (cached next to it),
#> then parses the token stream with it.
import argparse, json, os, subprocess, sys

def render_name(name):
    if isinstance(name, str):
        return name
    if 'symbols' in name:
        return '(' + ' '.join(render_symbol(s) for s in name['symbols']) + ')'
    return render_symbol(name['symbol']) + name.get('repeat', '')

def render_symbol(symbol):
    if 'terminal' in symbol:
        return symbol['terminal']
    return render_name(symbol['nonterminal'])

#> Conflicted cells: shift wins; among reduces, the earlier production wins.
def resolve(cells):
    if len(cells) == 1:
        return cells[0]
    shifts = [c for c in cells if 'shift' in c]
    if shifts:
        return shifts[0]
    return min((c for c in cells if 'reduce' in c), key=lambda c: c['reduce'])

def fmt(p, productions):
    lhs, rhs = productions[p]
    return f"{lhs} => {' '.join(rhs) if rhs else 'ε'}"

#> Map each token to its terminal. The lexer's kind is authoritative:
#> token classes (Ident, Nat, Word, Str, DocComment, ...) match by kind;
#> keywords and punctuation match by text (their kinds aren't terminals).
def tokenize(tokens_path, terminals):
    raw = json.load(open(tokens_path))
    tokens = []
    for t in raw:
        tokv = f"\"{t['kind']}\"" if f"\"{t['kind']}\"" in terminals else (
            f"\"{t['text']}\"" if f"\"{t['text']}\"" in terminals else None)
        tokens.append((t['text'], tokv))
    tokens.append(('EOF', 'EOF'))
    return tokens

def render(node, prefix='', is_last=True, is_root=True):
    if is_root:
        print(node[0])
    else:
        print(prefix + ('└── ' if is_last else '├── ') + node[0])
    child_prefix = ('    ' if is_last else '│   ') if not is_root else ''
    for k, kid in enumerate(node[1]):
        render(kid, prefix + child_prefix, k == len(node[1]) - 1, False)

def tree_json(node):
    return {'name': node[0], 'children': [tree_json(kid) for kid in node[1]]}

def main():
    ap = argparse.ArgumentParser(description='Parse a token stream with the LR(1) table for a grammar.')
    ap.add_argument('--json', action='store_true', help='print a JSON dump of the parse steps and the parse tree')
    ap.add_argument('grammar', help='path to the .grammar file')
    ap.add_argument('tokens', help='path to the token stream JSON')
    args = ap.parse_args()
    grammar_path, tokens_path = args.grammar, args.tokens
    table_path = os.path.splitext(grammar_path)[0] + '.table.json'
    subprocess.run(
        ['cargo', 'run', '--quiet', '--bin', 'virdant-parse', '--',
         'grammar', '--table', '--json', grammar_path],
        check=True,
        stdout=open(table_path, 'w'),
    )
    data = json.load(open(table_path))
    productions = [
        (render_name(p['lhs']), [render_symbol(s) for s in p['rhs']])
        for p in data['productions']
    ]
    main_table = data['tables'][0]
    terminals = set(main_table['terminals'])
    states = main_table['states']

    tokens = tokenize(tokens_path, terminals)

    if args.json:
        steps = []
    else:
        n_conflicts = len(main_table.get('conflicts', []))
        print(f"{len(productions)} productions, start {main_table['start']}, {len(states)} states"
              + (f', {n_conflicts} conflicts resolved (shift wins)' if n_conflicts else ''))

    stack = [0]
    tree = []
    i, step = 0, 1
    while True:
        state = stack[-1]
        text, tokv = tokens[i]
        if tokv is None:
            sys.exit(f'parse error: token {text!r} does not name any terminal')
        cells = states[state]['actions'].get(tokv)
        if cells is None:
            sys.exit(f'parse error: unexpected {text!r} in state {state}')
        cell = resolve(cells)
        if 'shift' in cell:
            ns = cell['shift']
            if args.json:
                steps.append({'step': step, 'action': 'shift', 'token': text, 'state': ns})
            else:
                print(f'{step:3}. shift  {text} -> state {ns}')
            stack.append(ns)
            tree.append((text, []))
            i += 1
        elif 'reduce' in cell:
            p = cell['reduce']
            lhs, rhs = productions[p]
            if args.json:
                steps.append({'step': step, 'action': 'reduce', 'production': p,
                              'rule': fmt(p, productions), 'goto': None})
            else:
                print(f'{step:3}. reduce {fmt(p, productions)}')
            kids = [tree.pop() for _ in rhs][::-1]
            for _ in rhs:
                stack.pop()
            goto = states[stack[-1]]['gotos']
            ns = next((g['state'] for g in goto if render_name(g['nonterminal']) == lhs), None)
            if ns is None:
                sys.exit(f'parse error: no goto for {lhs!r} from state {stack[-1]}')
            if args.json:
                steps[-1]['goto'] = ns
            else:
                print(f'      goto   [{lhs}] -> state {ns}')
            stack.append(ns)
            tree.append((lhs, kids))
        else:
            if args.json:
                steps.append({'step': step, 'action': 'accept'})
            else:
                print(f'{step:3}. accept')
            break
        step += 1

    #> Skip the artificial __Package wrapper.
    root = tree[0]
    while root[0].startswith('__') and len(root[1]) == 1:
        root = root[1][0]
    if args.json:
        print(json.dumps({'steps': steps, 'tree': tree_json(root)}, indent=2))
    else:
        print('parse tree:')
        render(root)

if __name__ == '__main__':
    main()
