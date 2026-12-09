#!/usr/bin/env python3
import sys

IDENT = set('abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789_')

def strip_comments(src: str) -> str:
    out = []
    i = 0
    n = len(src)
    while i < n:
        c = src[i]
        if c == '/' and i + 1 < n and src[i + 1] in '/*':
            i = skip_comment(src, i, out)
            continue
        if c == '"' or (c in 'br' and is_string_start(src, i)):
            i = copy_string(src, i, out)
            continue
        if c == "'":
            i = copy_char_or_lifetime(src, i, out)
            continue
        out.append(c)
        i += 1
    return ''.join(out)

def only_ws(chars) -> bool:
    return all(ch in ' \t' for ch in chars)

def skip_comment(src: str, i: int, out: list) -> int:
    end = skip_comment_text(src, i)
    line_begin = _rfind_newline(out) + 1
    nl = src.find('\n', end)
    after = src[end:nl if nl != -1 else len(src)]
    if only_ws(out[line_begin:]) and only_ws(after):
        del out[line_begin:]
        return nl + 1 if nl != -1 else len(src)
    return end

def _rfind_newline(out: list) -> int:
    for k in range(len(out) - 1, -1, -1):
        if out[k] == '\n':
            return k
    return -1

def skip_comment_text(src: str, i: int) -> int:
    if src[i + 1] == '/':
        j = src.find('\n', i)
        return len(src) if j == -1 else j
    depth = 0
    j = i
    while j < len(src):
        if src.startswith('/*', j):
            depth += 1
            j += 2
        elif src.startswith('*/', j):
            depth -= 1
            j += 2
            if depth == 0:
                return j
        else:
            j += 1
    return len(src)

def at_boundary(src: str, i: int) -> bool:
    return i == 0 or src[i - 1] not in IDENT

def is_string_start(src: str, i: int) -> bool:
    if not at_boundary(src, i):
        return False
    j = i
    if src[j] == 'b':
        j += 1
    if j < len(src) and src[j] == 'r':
        j += 1
    if j < len(src) and src[j] == '#':
        j += 1
        return j < len(src) and src[j] == '"'
    return j < len(src) and src[j] == '"'

def copy_string(src: str, i: int, out: list) -> int:
    j = i
    if src[j] == 'b':
        j += 1
    raw = False
    if j < len(src) and src[j] == 'r':
        raw = True
        j += 1
    hashes = 0
    while j < len(src) and src[j] == '#':
        hashes += 1
        j += 1
    out.append(src[i:j + 1])
    j += 1
    if raw:
        terminator = '"' + '#' * hashes
        end = src.find(terminator, j)
        if end == -1:
            out.append(src[j:])
            return len(src)
        out.append(src[j:end + len(terminator)])
        return end + len(terminator)
    while j < len(src):
        c = src[j]
        out.append(c)
        if c == '\\' and j + 1 < len(src):
            out.append(src[j + 1])
            j += 2
            continue
        if c == '"':
            return j + 1
        j += 1
    return len(src)

def copy_char_or_lifetime(src: str, i: int, out: list) -> int:
    j = i + 1
    if j < len(src) and (src[j].isalpha() or src[j] == '_'):
        k = j
        while k < len(src) and src[k] in IDENT:
            k += 1
        if k < len(src) and src[k] == "'":
            out.append(src[i:k + 1])
            return k + 1
        out.append(src[i:k])
        return k
    if j < len(src) and src[j] == '\\':
        while j < len(src) and src[j] != "'":
            if src[j] == '\\' and j + 1 < len(src):
                j += 2
            else:
                j += 1
        if j < len(src):
            out.append(src[i:j + 1])
            return j + 1
    out.append(src[i])
    return i + 1

def main():
    if len(sys.argv) != 2:
        print(f"usage: {sys.argv[0]} <file.rs>", file=sys.stderr)
        sys.exit(1)
    path = sys.argv[1]
    with open(path, 'r') as f:
        src = f.read()
    stripped = strip_comments(src)
    if src.startswith('/') or src.lstrip().startswith('//'):
        stripped = stripped.lstrip('\n')
    with open(path, 'w') as f:
        f.write(stripped)

if __name__ == '__main__':
    main()
