//! The references query: finding references to a resolved symbol.
//!
//! A thin adapter over the compiler's `SymbolReferences(symbol_id)`
//! query (`virdant::queries::symbol_references`), which builds on
//! `SymbolTable` resolution and `ElementAnalysis` rather than raw name
//! matching.  The JSON contract — a `location` plus a `kind` label of
//! `"of"`, `"expr"`, or `"target"` — is unchanged.

use virdant::analysis::symbols::Symbol;
use virdant::db::Db;
use virdant::queries::symbol_references::SymbolReferenceKind;

pub use virdant::queries::symbol_references::SymbolReferenceEntry;

/// The JSON label for a reference kind, as served by the `references`
/// query: `"of"`, `"expr"`, or `"target"`.
pub fn kind_label(kind: SymbolReferenceKind) -> &'static str {
    match kind {
        SymbolReferenceKind::Of => "of",
        SymbolReferenceKind::Expr => "expr",
        SymbolReferenceKind::Target => "target",
    }
}

pub fn references(db: &Db, target: &Symbol) -> Vec<SymbolReferenceEntry> {
    db.get_symbol_references(target.id()).iter().cloned().collect()
}
