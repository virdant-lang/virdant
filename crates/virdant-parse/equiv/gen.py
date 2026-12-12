#!/usr/bin/env python3
#> Translates virdant.grammar and virdant.prod.grammar into Lean definitions.
#>
#> Usage: gen.py [REF_GRAMMAR PROD_GRAMMAR [OUTPUT_DIR]]
#> Defaults: ../virdant.grammar ../virdant.prod.grammar Equiv/Generated
#>
#> The output is four Lean modules that give the sublanguage proof its view of
#> the two grammars. Everything is in namespace Equiv:
#>
#>   Tok.lean       Tok, the terminals. Both grammars must declare the same
#>                  tokens, so one type serves both.
#>   Ref.lean       for virdant.grammar, in namespace Equiv.Ref:
#>                    NT           the nonterminals, one constructor per rule
#>                    rhs          each rule's right-hand side as an `Rx` (see
#>                                 Equiv/Rx.lean), with ? * + and groups kept
#>                                 as opt / star / plus and nested alts
#>                    grammar      the `Grammar` built from rhs
#>                    all, mem_all a list of every nonterminal and a proof that
#>                                 it is complete, so the per-rule checks can
#>                                 cover them all
#>   Prod.lean      the same for virdant.prod.grammar, in namespace Equiv.Prod.
#>   SameName.lean  sameName, which maps each reference nonterminal to the
#>                  production nonterminal of the same name, if one exists; it
#>                  is the default translation in Equiv/Sublang.lean.
#>
#> The proof trusts this translation, so it is kept literal: one Lean rule per
#> grammar rule, in the same order, with no simplification.
#>
#> The reader mirrors src/grammar.lalrpop: rules `Name := alt | alt ;`,
#> atoms are "literal", Name, or ( alts ), each with an optional ? * + suffix,
#> and `token Name;` / `token "literal";` declare terminals. `//` starts a
#> line comment.

import os
import re
import sys
from string import Template

HERE = os.path.dirname(os.path.abspath(__file__))

TOKEN_RE = re.compile(
    r'(?P<ws>[ \t\r\n]+)|(?P<comment>//[^\n]*)|(?P<str>"[^"\n]*")'
    r'|(?P<ident>[a-zA-Z_][a-zA-Z0-9_]*)|(?P<punct>:=|[|?*+();])'
)


def lex(text, path):
    pos = 0
    out = []
    while pos < len(text):
        m = TOKEN_RE.match(text, pos)
        if not m:
            line = text.count('\n', 0, pos) + 1
            sys.exit(f'{path}:{line}: unexpected character {text[pos]!r}')
        pos = m.end()
        kind = m.lastgroup
        if kind in ('ws', 'comment'):
            continue
        value = m.group(kind)
        if kind == 'str':
            out.append(('str', value[1:-1]))
        elif kind == 'ident':
            out.append(('kw', value) if value == 'token' else ('ident', value))
        else:
            out.append(('p', value))
    return out


class Parser:
    def __init__(self, toks, path):
        self.toks = toks
        self.i = 0
        self.path = path

    def peek(self):
        return self.toks[self.i] if self.i < len(self.toks) else None

    def next(self):
        tok = self.peek()
        if tok is None:
            sys.exit(f'{self.path}: unexpected end of grammar')
        self.i += 1
        return tok

    def expect(self, tok):
        got = self.next()
        if got != tok:
            sys.exit(f'{self.path}: expected {tok}, got {got}')

    def grammar(self):
        token_kinds = []
        token_lits = []
        rules = []
        while self.peek() is not None:
            if self.peek() == ('kw', 'token'):
                self.next()
                kind, value = self.next()
                if kind == 'ident':
                    token_kinds.append(value)
                elif kind == 'str':
                    token_lits.append(value)
                else:
                    sys.exit(f'{self.path}: bad token declaration')
                self.expect(('p', ';'))
            else:
                kind, name = self.next()
                if kind != 'ident':
                    sys.exit(f'{self.path}: expected rule name, got {name}')
                self.expect(('p', ':='))
                alts = self.alternatives()
                self.expect(('p', ';'))
                rules.append((name, alts))
        return token_kinds, token_lits, rules

    def alternatives(self):
        alts = [self.alternative()]
        while self.peek() == ('p', '|'):
            self.next()
            alts.append(self.alternative())
        return alts

    def alternative(self):
        atoms = []
        while True:
            tok = self.peek()
            if tok is None or tok in (('p', '|'), ('p', ';'), ('p', ')')):
                return ('seq', atoms)
            atoms.append(self.atom())

    def atom(self):
        kind, value = self.next()
        if kind == 'str':
            item = ('lit', value)
        elif kind == 'ident':
            item = ('name', value)
        elif (kind, value) == ('p', '('):
            item = ('group', self.alternatives())
            self.expect(('p', ')'))
        else:
            sys.exit(f'{self.path}: unexpected {value!r} in rule')
        tok = self.peek()
        if tok in (('p', '?'), ('p', '*'), ('p', '+')):
            self.next()
            item = ({'?': 'opt', '*': 'star', '+': 'plus'}[tok[1]], item)
        return item


def read_grammar(path):
    with open(path) as f:
        text = f.read()
    kinds, lits, rules = Parser(lex(text, path), path).grammar()
    names = [name for name, _ in rules]
    dups = {n for n in names if names.count(n) > 1}
    if dups:
        sys.exit(f'{path}: duplicate rules: {sorted(dups)}')
    overlap = set(names) & set(kinds)
    if overlap:
        sys.exit(f'{path}: names both rules and token kinds: {sorted(overlap)}')

    def check(node):
        tag = node[0]
        if tag == 'lit':
            if node[1] not in lits:
                sys.exit(f'{path}: undeclared literal token "{node[1]}"')
        elif tag == 'name':
            if node[1] not in kinds and node[1] not in names:
                sys.exit(f'{path}: undefined symbol {node[1]}')
        elif tag in ('opt', 'star', 'plus'):
            check(node[1])
        elif tag == 'group':
            for alt in node[1]:
                check(alt)
        elif tag == 'seq':
            for atom in node[1]:
                check(atom)

    for _, alts in rules:
        for alt in alts:
            check(alt)
    return kinds, lits, rules


HEADER = """\
-- Generated by gen.py from virdant.grammar and virdant.prod.grammar.
-- Do not edit by hand; rerun `make` (or `python3 gen.py`)."""

TOK_FILE_TEMPLATE = Template("""\
$header

namespace Equiv

/-- Terminals shared by both grammars. -/
inductive Tok where
$tokens
  deriving DecidableEq, Repr

end Equiv
""")

GRAMMAR_FILE_TEMPLATE = Template("""\
$header
import Equiv.Rx
import Equiv.Generated.Tok

namespace Equiv.$namespace

/-- Nonterminals of `$file`. -/
inductive NT where
$constructors
  deriving DecidableEq, Repr

open Rx in
def rhs : NT → Rx Tok NT
$rules

def grammar : Grammar Tok NT := ⟨rhs⟩

def all : List NT := [$all]

theorem mem_all (A : NT) : A ∈ all := by
  cases A <;> simp [all]

end Equiv.$namespace
""")

SAME_NAME_FILE_TEMPLATE = Template("""\
$header
import Equiv.Generated.Ref
import Equiv.Generated.Prod

namespace Equiv

/-- The production nonterminal with the same name, if any. -/
def sameName : Ref.NT → Option Prod.NT
$same_name

end Equiv
""")

CONSTRUCTOR_TEMPLATE = Template("  | $name")

RULE_TEMPLATE = Template("""\
  | .$name =>
    $rhs""")

SAME_NAME_TEMPLATE = Template("  | .$name => $target")

TERMINAL_TEMPLATE = Template("t .$name")
NONTERMINAL_TEMPLATE = Template("n .$name")
SUFFIX_TEMPLATE = Template("$op ($rx)")
SEQS_TEMPLATE = Template("seqs [$rxs]")
ALTS_TEMPLATE = Template("alts ($first) [$rest]")


def lean_name(s):
    if '»' in s or '«' in s:
        sys.exit(f'cannot encode {s!r} as a Lean identifier')
    return f'«{s}»'


def render_rx(node, kinds):
    tag = node[0]
    if tag == 'lit':
        return TERMINAL_TEMPLATE.substitute(name=lean_name(node[1]))
    if tag == 'name':
        template = TERMINAL_TEMPLATE if node[1] in kinds else NONTERMINAL_TEMPLATE
        return template.substitute(name=lean_name(node[1]))
    if tag in ('opt', 'star', 'plus'):
        return SUFFIX_TEMPLATE.substitute(op=tag, rx=render_rx(node[1], kinds))
    if tag == 'group':
        return render_alts(node[1], kinds)
    if tag == 'seq':
        atoms = node[1]
        if len(atoms) == 1:
            return render_rx(atoms[0], kinds)
        return SEQS_TEMPLATE.substitute(rxs=', '.join(render_rx(a, kinds) for a in atoms))
    raise ValueError(node)


def render_alts(alts, kinds):
    parts = [render_rx(a, kinds) for a in alts]
    if len(parts) == 1:
        return parts[0]
    return ALTS_TEMPLATE.substitute(first=parts[0], rest=', '.join(parts[1:]))


def render_grammar(namespace, path, kinds, rules):
    return GRAMMAR_FILE_TEMPLATE.substitute(
        header=HEADER,
        namespace=namespace,
        file=os.path.basename(path),
        constructors='\n'.join(
            CONSTRUCTOR_TEMPLATE.substitute(name=lean_name(name)) for name, _ in rules
        ),
        rules='\n'.join(
            RULE_TEMPLATE.substitute(name=lean_name(name), rhs=render_alts(alts, kinds))
            for name, alts in rules
        ),
        all=', '.join(f'.{lean_name(name)}' for name, _ in rules),
    )


def render_tok(kinds, lits):
    return TOK_FILE_TEMPLATE.substitute(
        header=HEADER,
        tokens='\n'.join(
            CONSTRUCTOR_TEMPLATE.substitute(name=lean_name(name)) for name in kinds + lits
        ),
    )


def render_same_name(ref_rules, prod_rules):
    prod_names = {name for name, _ in prod_rules}
    return SAME_NAME_FILE_TEMPLATE.substitute(
        header=HEADER,
        same_name='\n'.join(
            SAME_NAME_TEMPLATE.substitute(
                name=lean_name(name),
                target=f'some .{lean_name(name)}' if name in prod_names else 'none',
            )
            for name, _ in ref_rules
        ),
    )


def main():
    args = sys.argv[1:]
    ref_path = args[0] if len(args) > 0 else os.path.join(HERE, '..', 'virdant.grammar')
    prod_path = args[1] if len(args) > 1 else os.path.join(HERE, '..', 'virdant.prod.grammar')
    out_dir = args[2] if len(args) > 2 else os.path.join(HERE, 'Equiv', 'Generated')

    ref_kinds, ref_lits, ref_rules = read_grammar(ref_path)
    prod_kinds, prod_lits, prod_rules = read_grammar(prod_path)
    if ref_kinds != prod_kinds or ref_lits != prod_lits:
        sys.exit('the two grammars declare different tokens')
    if set(ref_kinds) & set(ref_lits):
        sys.exit('a token kind and a literal token share a name')

    files = {
        'Tok.lean': render_tok(ref_kinds, ref_lits),
        'Ref.lean': render_grammar('Ref', ref_path, ref_kinds, ref_rules),
        'Prod.lean': render_grammar('Prod', prod_path, prod_kinds, prod_rules),
        'SameName.lean': render_same_name(ref_rules, prod_rules),
    }

    os.makedirs(out_dir, exist_ok=True)
    for name, text in files.items():
        with open(os.path.join(out_dir, name), 'w') as f:
            f.write(text)


if __name__ == '__main__':
    main()
