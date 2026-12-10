#!/usr/bin/env python3
#> Tokenizes a *.expr calculator source file into the JSON token format
#> used by tokens.json, so parse.py can consume it directly.
#> Usage: tokenize.py example01.expr
import json
import sys

#> Token kinds: "Nat" matches the "Nat" terminal by kind; punctuation
#> matches terminals by text, so kind and text are both the symbol.
PUNCT = set('+-*/();')


def tokenize(src):
    tokens = []
    line, col = 1, 1
    i, n = 0, len(src)
    while i < n:
        c = src[i]
        if c == '\n':
            i += 1
            line += 1
            col = 1
            continue
        if c in ' \t\r':
            i += 1
            col += 1
            continue
        start = i
        start_line, start_col = line, col
        if c.isdigit():
            while i < n and src[i].isdigit():
                i += 1
                col += 1
            kind = 'Nat'
        elif c in PUNCT:
            i += 1
            col += 1
            kind = c
        else:
            sys.exit(f'tokenize error: unexpected {c!r} at {line}:{col}')
        text = src[start:i]
        tokens.append({
            'kind': kind,
            'text': text,
            'length': len(text),
            'offset': start,
            'linecol': [start_line, start_col],
        })
    return tokens


def main():
    if len(sys.argv) != 2:
        sys.exit(f'usage: {sys.argv[0]} <file.expr>')
    src = open(sys.argv[1]).read()
    print(json.dumps(tokenize(src), indent=2))


if __name__ == '__main__':
    main()
