# virdant-parse

Experimental crate holding the **documentation grammar** (`virdant.grammar`)
and tools that parse `.vir` files with an LR(1) table built from it.
This is separate from the real compiler grammar
(`virdant/src/syntax/virdant.lalrpop`); `GRAMMAR.txt` (repo root) is a copy of
the real grammar.

## Binaries (`cargo build -p virdant-parse`)

### `virdant-parse`
- `virdant-parse tokenize <file.vir> [--json] [--color] [--strip-comments]` —
  dump the token stream.
- `virdant-parse grammar <grammar.grammar> --table [--json]` — build the LR(1)
  table and print it (text or JSON). Reduce/reduce conflicts are a hard error
  and include an example ambiguous token stream; shift/reduce conflicts are
  tolerated and resolved shift-first.

### `grammar-summary`
    grammar-summary [--grammar PATH]
One-page summary of a grammar: symbol, production, state, item, action, and
conflict counts for the LR(1) table, without printing the table itself.
Symbols and productions are given as totals with breakdowns — written vs
synthetic nonterminals, and productions expanded from written alternatives
vs synthetic helper productions (inline `?`/`*`/`+` flattening and groups).

### `parse-all`
    parse-all [--grammar PATH] <file.vir>...
Parses files through the table and reports each failure with the offending
token, state, and parse stack.

### `parse-watch`
    parse-watch <file.vir> [grammar.grammar]
Interactive TUI: steps through the LR parse one shift/reduce at a time.

## Scripts

### `parse_all.py`
    python3 parse_all.py [--grammar PATH] [DIR_OR_FILE ...]   # default: <repo>/tests
Batch checker. Valid-code files must parse; `tests/errors/` files may pass or
fail individually, but at least one must fail. Failing valid-code files are
printed with the reason; exits nonzero on unexpected failures (or when no
error test fails).

### `parse.py`
    python3 parse.py [--json] <file with tokens> <grammar>
Parses a token stream with the table cached next to the grammar.

### `ungram_gen.py`
    python3 ungram_gen.py <virdant.asdl>
Generates `virdant.ungram` (Rust node structs) from the ASDL spec. Note:
`virdant.ungram` tracks the ASDL, not `virdant.grammar`.

## Files

- `virdant.grammar` — the documentation grammar (source of truth here)
- `virdant.table.json`, `virdant.grammar.json` — generated artifacts
- `virdant.asdl` / `virdant.ungram` — AST node spec / generated Rust structs
- `SIMPLE.grammar` — minimal example grammar for testing the table builder
- `GRAMMAR_ISSUES.md` — known gaps vs the real grammar
