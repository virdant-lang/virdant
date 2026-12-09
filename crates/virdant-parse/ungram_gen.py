#!/usr/bin/env python3

import sys

sys.path.insert(0, '/tmp')
from ungram_check import Parser, tokenize

LEXICAL = {'Ident', 'Nat', 'Word', 'Str', 'DocComment', 'DocBang'}
SKIP_TOKENS = {'{', '}', '(', ')', '[', ']', ','}
KEYWORDS = set(
    "as break const continue crate else enum extern false fn for if impl in "
    "let loop match mod move mut pub ref return self Self static struct super "
    "trait true type unsafe use while async await dyn abstract become box do "
    "final macro override priv typeof unsized virtual yield try gen default".split()
)

TOKEN_NAMES = {'=>': 'FatArrow', '..': 'DotDot'}

SYM = {
    '&': 'And', '|': 'Pipe', '^': 'Caret', '!': 'Bang', '<': 'Lt', '>': 'Gt',
    '=': 'Eq', '+': 'Plus', '-': 'Minus', '~': 'Tilde', '#': 'Hash',
    '$': 'Dollar', '.': 'Dot', ':': 'Colon', '?': 'Question', '*': 'Star',
    '(': 'LParen', ')': 'RParen', '[': 'LBracket', ']': 'RBrace'.replace('RBrace', 'RBracket'),
    '{': 'LBrace', '}': 'RBrace', ',': 'Comma', '@': 'At',
}


def mangle(tok):
    if tok in SKIP_TOKENS:
        return None
    if tok in TOKEN_NAMES:
        return TOKEN_NAMES[tok]
    if all(c in SYM for c in tok):
        name = ''.join(SYM[c] for c in tok)
    else:
        name = ''.join(part.capitalize() for part in tok.split('_'))
    if name in KEYWORDS:
        name += '_'
    return name


def escape_field(name):
    return name + '_' if name in KEYWORDS else name


def snake(name):
    out = []
    for i, ch in enumerate(name):
        if ch.isupper() and i > 0:
            out.append('_')
        out.append(ch.lower())
    return escape_field(''.join(out))


def pascal(name):
    out = ''.join(part.capitalize() for part in name.split('_'))
    return out + '_' if out in KEYWORDS else out


def type_of(inner):
    kind = inner[0]
    if kind == 'node':
        return 'Box<%s>' % inner[1]
    if kind == 'token':
        return 'String' if inner[1] in LEXICAL else None
    if kind == 'opt':
        t = type_of(inner[1])
        return 'Option<%s>' % t if t else None
    if kind == 'rep':
        t = type_of(inner[1])
        return 'Vec<%s>' % t if t else None
    if kind == 'labeled':
        return type_of(inner[2])
    return None


def collect_fields(seq):
    fields = []
    for item in seq:
        if item[0] == 'labeled':
            label, inner = item[1], item[2]
            t = type_of(inner)
            if t is not None:
                fields.append((escape_field(label), t))
        elif item[0] == 'node':
            fields.append((snake(item[1]), 'Box<%s>' % item[1]))
        elif item[0] == 'token' and item[1] in LEXICAL:
            fields.append((snake(item[1]), 'String'))
        elif item[0] in ('opt', 'rep'):
            inner = item[1]
            if inner[0] == 'token' and inner[1] in LEXICAL:
                fields.append((snake(inner[1]), type_of(item)))
    return fields


def base_name(alt):
    if alt[0] == 'node':
        return alt[1]
    if alt[0] == 'labeled':
        return pascal(alt[1])
    if alt[0] == 'token':
        return mangle(alt[1])
    if alt[0] in ('opt', 'rep'):
        inner = alt[1]
        if inner[0] == 'node':
            return inner[1]
        if inner[0] == 'token':
            return mangle(inner[1])
    if alt[0] == 'seq':
        names = []
        for t in alt[1]:
            if t[0] == 'token':
                names.append(mangle(t[1]))
            elif t[0] == 'labeled' and t[2][0] == 'token':
                names.append(mangle(t[2][1]))
        names = [n for n in names if n]
        if names:
            return ''.join(names)
        node_names = [snake(t[1][1]) for t in alt[1] if t[0] == 'node']
        if node_names:
            return ''.join(pascal(n) for n in node_names)
        for t in alt[1]:
            if t[0] == 'labeled':
                return pascal(t[1])
    return 'Variant'


def variant(alt, used):
    if alt[0] == 'node':
        return alt[1], 'Box<%s>' % alt[1]
    if alt[0] == 'token':
        name = mangle(alt[1])
        if alt[1] in LEXICAL:
            return name, 'String'
        return name, None
    if alt[0] == 'labeled':
        inner = alt[2]
        if inner[0] == 'node' and inner[1] not in ('opt', 'rep'):
            return inner[1], 'Box<%s>' % inner[1]
        if inner[0] == 'token' and inner[1] in LEXICAL:
            return mangle(inner[1]), 'String'
    if alt[0] in ('opt', 'rep', 'labeled'):
        seq = [alt] if alt[0] == 'labeled' else [alt]
        fields = collect_fields(seq)
        name = base_name(alt)
        return pick(name, fields, used)
    fields = collect_fields(alt[1])
    if not fields:
        return base_name(alt), None
    name = base_name(alt)
    return pick(name, fields, used)


def pick(name, fields, used):
    if name not in used:
        if not fields:
            return name, None
        return name, fields
    if fields:
        last = fields[-1][1]
        last = last.replace('Box<', '').replace('Vec<', '').replace('Option<', '').rstrip('>')
        candidate = name + last
        if candidate not in used:
            return candidate, fields
    n = 2
    while name + str(n) in used:
        n += 1
    return name + str(n), fields


def render_fields(fields, indent, prefix='pub '):
    return ''.join('%s%s%s: %s,\n' % (indent, prefix, n, t) for n, t in fields)


def generate(path):
    src = open(path).read()
    p = Parser(tokenize(src))
    p.parse()
    out = []
    out.append('#![allow(dead_code)]')
    out.append('')
    for name, rule in p.nodes.items():
        if rule[0] == 'alt':
            used = set()
            variants = []
            for alt in rule[1]:
                vname, vfields = variant(alt, used)
                used.add(vname)
                if vfields is None:
                    variants.append('    %s,' % vname)
                elif isinstance(vfields, str):
                    variants.append('    %s(%s),' % (vname, vfields))
                else:
                    body = render_fields(vfields, '        ', '')
                    variants.append('    %s {\n%s    },' % (vname, body))
            out.append('pub enum %s {' % name)
            out.extend(variants)
            out.append('}')
            out.append('')
        else:
            if rule[0] == 'seq':
                fields = collect_fields(rule[1])
                if not fields:
                    out.append('pub struct %s;' % name)
                else:
                    out.append('pub struct %s {' % name)
                    out.append(render_fields(fields, '    ').rstrip('\n'))
                    out.append('}')
            elif rule[0] == 'node':
                out.append('pub struct %s(pub Box<%s>);' % (name, rule[1]))
            elif rule[0] == 'token':
                if rule[1] in LEXICAL:
                    out.append('pub struct %s(pub String);' % name)
                else:
                    out.append('pub struct %s;' % name)
            elif rule[0] in ('opt', 'rep'):
                inner = rule[1]
                if inner[0] == 'node':
                    t = ('Option<Box<%s>>' if rule[0] == 'opt' else 'Vec<%s>') % inner[1]
                else:
                    t = ('Option<String>' if rule[0] == 'opt' else 'Vec<String>')
                out.append('pub struct %s(pub %s);' % (name, t))
            elif rule[0] == 'labeled':
                out.append('pub struct %s(pub %s);' % (name, type_of(rule)))
            out.append('')
    return '\n'.join(out)


if __name__ == '__main__':
    sys.stdout.write(generate(sys.argv[1]))
