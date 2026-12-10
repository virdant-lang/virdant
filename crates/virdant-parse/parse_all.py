#!/usr/bin/env python3
#> Runs every .vir file through the LR(1) table built from virdant.grammar and
#> reports misbehavior:
#>   anything under tests/errors/  -> may pass or fail individually (the model
#>                                    grammar is more permissive by design);
#>                                    but at least ONE of them must fail
#>   everything else               -> must parse
#>
#> Usage: parse_all.py [--grammar PATH] [DIR_OR_FILE ...]
#> With no arguments, scans <repo>/tests/.

import argparse
import json
import os
import subprocess
import sys

HERE = os.path.dirname(os.path.abspath(__file__))
ROOT = os.path.abspath(os.path.join(HERE, '..', '..'))
BINARY = os.path.join(ROOT, 'target', 'debug', 'virdant-parse')
STEP_LIMIT = 1_000_000
COMMENT_KINDS = {'Comment', 'SlashStar', 'StarSlash', 'Error'}


def fail(message):
    sys.exit(message)


def ensure_binary():
    if os.path.exists(BINARY):
        return
    result = subprocess.run(
        ['cargo', 'build', '--quiet', '-p', 'virdant-parse'],
        cwd=ROOT,
    )
    if result.returncode != 0 or not os.path.exists(BINARY):
        fail(f'could not build {BINARY}')


def load_table(grammar_path):
    result = subprocess.run(
        [BINARY, 'grammar', '--table', '--json', grammar_path],
        capture_output=True, text=True,
    )
    if result.returncode != 0:
        fail(f'grammar failed: {result.stderr.strip()}')
    return json.loads(result.stdout)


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


def resolve(cells):
    if len(cells) == 1:
        return cells[0]
    shifts = [c for c in cells if 'shift' in c]
    if shifts:
        return shifts[0]
    return min((c for c in cells if 'reduce' in c), key=lambda c: c['reduce'])


def tokenize_file(path, terminals):
    result = subprocess.run(
        [BINARY, 'tokenize', path, '--json'],
        capture_output=True, text=True,
    )
    if result.returncode != 0:
        return None, result.stderr.strip().splitlines()[-1]
    tokens = []
    for t in json.loads(result.stdout):
        if t['kind'] in COMMENT_KINDS:
            continue
        terminal = f'"{t["kind"]}"' if f'"{t["kind"]}"' in terminals else (
            f'"{t["text"]}"' if f'"{t["text"]}"' in terminals else None)
        if terminal is None:
            return None, f'token {t["text"]!r} does not name any terminal'
        tokens.append((t['text'], terminal))
    tokens.append(('EOF', 'EOF'))
    return tokens, None


def drive(table, productions, tokens):
    states = table['states']
    stack = [0]
    i = 0
    steps = 0
    while True:
        if steps >= STEP_LIMIT:
            return None, f'exceeded {STEP_LIMIT} steps'
        state = stack[-1]
        text, tokv = tokens[i]
        cells = states[state]['actions'].get(tokv)
        if cells is None:
            return None, f'no action for {text!r} in state {state}'
        cell = resolve(cells)
        if 'shift' in cell:
            stack.append(cell['shift'])
            i += 1
        elif 'reduce' in cell:
            p = cell['reduce']
            lhs, rhs = productions[p]
            if len(rhs) > len(stack):
                return None, f'cannot reduce: stack has {len(stack)} entries, production needs {len(rhs)}'
            for _ in rhs:
                stack.pop()
            gotos = states[stack[-1]]['gotos']
            ns = next((g['state'] for g in gotos if render_name(g['nonterminal']) == lhs), None)
            if ns is None:
                return None, f'no goto for {lhs!r} from state {stack[-1]}'
            stack.append(ns)
        else:
            return steps, None
        steps += 1


def collect_files(inputs):
    files = []
    for path in inputs:
        if os.path.isdir(path):
            for dirpath, _dirs, names in os.walk(path):
                files.extend(os.path.join(dirpath, name) for name in names if name.endswith('.vir'))
        else:
            files.append(path)
    return sorted(os.path.abspath(path) for path in files)


def main():
    ap = argparse.ArgumentParser(description='Check every .vir file against the .grammar LR(1) table.')
    ap.add_argument('--grammar', help='path to the .grammar file (default: repo virdant.grammar)')
    ap.add_argument('inputs', nargs='*', help='directories or .vir files (default: <repo>/tests)')
    args = ap.parse_args()

    ensure_binary()
    grammar_path = args.grammar or os.path.join(HERE, 'virdant.grammar')
    data = load_table(grammar_path)
    productions = [(render_name(p['lhs']), [render_symbol(s) for s in p['rhs']]) for p in data['productions']]
    main_table = data['tables'][0]
    states = main_table['states']
    terminals = set(main_table['terminals'])

    inputs = args.inputs or [os.path.join(ROOT, 'tests')]
    files = collect_files(inputs)
    if not files:
        fail('no .vir files found')

    ok_pass = ok_fail = scanned_error_files = 0
    unexpected_fail = 0
    for path in files:
        is_error_test = 'errors' in path.split(os.sep)
        tokens, error = tokenize_file(path, terminals)
        if error is None:
            _steps, error = drive(main_table, productions, tokens)
        if is_error_test:
            scanned_error_files += 1
            if error is not None:
                ok_fail += 1
            else:
                ok_pass += 1
        elif error is None:
            ok_pass += 1
        else:
            unexpected_fail += 1
            print(f'{path} failed unexpectedly: {error}')

    print(
        f'{len(files)} file(s): {ok_pass} passed, {ok_fail} of '
        f'{scanned_error_files} error tests failed, '
        f'{unexpected_fail} failed unexpectedly'
    )
    if unexpected_fail > 0 or (scanned_error_files > 0 and ok_fail == 0):
        sys.exit(1)


if __name__ == '__main__':
    main()
