# equiv

Lean proof that `../virdant.grammar` generates a sublanguage of
`../virdant.prod.grammar`:

```lean
theorem Equiv.Sublang.ref_sublang_prod (w : List Tok) :
    Ref.grammar.Lang .«Package» w → Prod.grammar.Lang .«Package» w
```

## Usage

```sh
make          # regenerate Equiv/Generated/ if needed, then check the proof
make report   # per-nonterminal ok/FAIL report
make clean
```

`make` succeeds only if the whole proof checks and the main theorem depends on
no axioms beyond `propext` and `Quot.sound` (`Equiv/Axioms.lean` rejects
`sorry` and `native_decide`). If an obligation fails, it prints the failing
reference nonterminals.

## Files

- `gen.py` — reads both `.grammar` files and writes `Equiv/Generated/`:
  - `Tok.lean` — the token type `Tok`, shared by both grammars;
  - `Ref.lean`, `Prod.lean` — nonterminals `Ref.NT`/`Prod.NT` and their
    right-hand sides as regular expressions over symbols;
  - `SameName.lean` — the same-name map `sameName`.
- `Equiv/Rx.lean` — extended CFGs (`Rx`, `Grammar`, `Matches`) and the
  simulation theorem: if each reference rule `A := α`, with nonterminals
  translated by `τ`, is included in `τ A`, then the whole language is included.
- `Equiv/Check.lean` — a bounded backtracking checker for those per-rule
  inclusions, and `check_sound`, its proof of soundness.
- `Equiv/Sublang.lean` — the translation `τ` and per-rule left-unfolding
  hints.
- `Equiv/Proof.lean` — the final theorem; obligations are discharged by
  `decide +kernel`.
- `Equiv/Axioms.lean` — pins the axioms the final theorem may use.

## What is trusted

- `gen.py` faithfully transcribes the grammars (it mirrors
  `src/grammar.lalrpop`).
- The statement of `ref_sublang_prod` and the definitions in `Equiv/Rx.lean`.

`τ`, the hints and the checker are not trusted: any choice that makes the
check succeed yields a valid proof.

The theorem is about the languages of the grammars as context-free grammars.
It says nothing about the LR(1) table built from them; shift/reduce conflicts
resolved shift-first could make the table reject strings the grammar
generates.
