//! Per-item query collecting every `match` node, determining the
//! subject's type, and delegating to
//! `types::match_coverage::check_match_coverage` to report
//! non-exhaustive or unreachable arms, plus the
//! `MissingMatchCases(location)` query exposing the missing cases as
//! structured data for clients.

use std::sync::Arc;

use crate::analysis::symbols::SymbolId;
use crate::analysis::Location;
use crate::db::Builder;
use crate::diagnostics::Diagnostic;
use crate::syntax::ast::{AstNode, AstNodeId};
use crate::syntax::payload::AstNodePayload;
use crate::types::match_coverage::{check_match_coverage, MissingCase};
use crate::types::Type;

pub(crate) fn build_match_coverage(
    builder: &mut Builder,
    symbol_id: SymbolId,
) -> Arc<Vec<Diagnostic>> {
    let mut diagnostics: Vec<Diagnostic> = Vec::new();

    let symboltable = builder.get_symboltable();
    let symbol = symboltable.symbol(symbol_id);
    let parsing = builder.get_parsing(symbol.package());
    let item_node = parsing.ast_node(builder.get_symbol_location(symbol.id()).ast_node_id());

    if item_node.contains_errors() {
        return Arc::new(diagnostics);
    }

    let mut match_node_ids: Vec<(AstNodeId, Option<bstr::BString>)> = Vec::new();
    collect_match_nodes(&item_node, None, &mut match_node_ids);

    for (node_id, it_context) in match_node_ids {
        let node = parsing.ast_node(node_id);
        let Some(subject) = node.match_subject() else { continue };
        let subject_typ: Type = match builder.get_typeof(subject.location()) {
            Ok(typ) => typ,
            Err(_) => continue,
        };
        let outcome = check_match_coverage(
            builder,
            &node,
            it_context.as_deref().map(bstr::BStr::new),
            &subject_typ,
        );
        diagnostics.extend(outcome.diagnostics);
    }

    Arc::new(diagnostics)
}

/// The `MissingMatchCases(location)` query: the missing cases of the
/// `match` node at `location`, as structured data.  This is what the
/// `vir ls` "Add missing match cases" quickfix consumes, so it shares
/// the coverage checker (and its renderer) with the compiler's
/// "not covered" diagnostics rather than re-deriving either.
///
/// Empty when the match is exhaustive, has an `else` (which covers
/// everything), is exempt from exhaustiveness checking, or its subject
/// fails to typecheck.
pub(crate) fn build_missing_match_cases(
    builder: &mut Builder,
    location: Location,
) -> Arc<Vec<MissingCase>> {
    let item = crate::types::typing::item_for(builder, location.clone());
    let symboltable = builder.get_symboltable();
    let symbol = symboltable.symbol(item.id());
    let parsing = builder.get_parsing(symbol.package());
    let item_node = parsing.ast_node(builder.get_symbol_location(item.id()).ast_node_id());

    if item_node.contains_errors() {
        return Arc::new(Vec::new());
    }

    let mut match_node_ids: Vec<(AstNodeId, Option<bstr::BString>)> = Vec::new();
    collect_match_nodes(&item_node, None, &mut match_node_ids);

    for (node_id, it_context) in match_node_ids {
        let node = parsing.ast_node(node_id);
        if node.location() != location {
            continue;
        }
        let Some(subject) = node.match_subject() else { break };
        let subject_typ: Type = match builder.get_typeof(subject.location()) {
            Ok(typ) => typ,
            Err(_) => break,
        };
        let outcome = check_match_coverage(
            builder,
            &node,
            it_context.as_deref().map(bstr::BStr::new),
            &subject_typ,
        );
        return Arc::new(outcome.missing);
    }

    Arc::new(Vec::new())
}

/// Collects every `match` node with the `it`-context of its enclosing
/// it-block (the dotted instance name, threaded through Submodule,
/// Component, and Socket bodies).
fn collect_match_nodes(
    node: &AstNode<'_>,
    it_context: Option<&bstr::BStr>,
    out: &mut Vec<(AstNodeId, Option<bstr::BString>)>,
) {
    if matches!(node.payload(), AstNodePayload::Match) {
        out.push((node.id(), it_context.map(bstr::BString::from)));
    }
    let instantiation_name = match node.payload() {
        AstNodePayload::Submodule(submodule) => Some(node.parsing.string(submodule.name.text)),
        AstNodePayload::Component(component) => Some(node.parsing.string(component.name.text)),
        AstNodePayload::Socket(socket) => Some(node.parsing.string(socket.name)),
        _ => None,
    };
    if let Some(name) = instantiation_name {
        let it_block = node
            .children()
            .into_iter()
            .find(|c| matches!(c.payload(), AstNodePayload::It));
        if let Some(it_block) = it_block {
            let block = &it_block.children()[0];
            let ctx = match it_context {
                Some(ctx) => {
                    let mut joined = bstr::BString::from(ctx);
                    joined.push(b'.');
                    joined.extend_from_slice(name);
                    joined
                }
                None => bstr::BString::from(name),
            };
            collect_match_nodes(block, Some(bstr::BStr::new(&ctx)), out);
            for child in node.children() {
                if matches!(child.payload(), AstNodePayload::It) {
                    continue;
                }
                collect_match_nodes(&child, it_context, out);
            }
            return;
        }
    }
    for child in node.children() {
        collect_match_nodes(&child, it_context, out);
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::analysis::symbols::SymbolKind;
    use crate::common::source::Source;
    use crate::db::Db;
    use crate::diagnostics::DiagnosticPayload;
    use crate::package::{PackageId, PackageTable};
    use crate::types::match_coverage::render_missing_case;
    use bstr::{BString, ByteSlice};

    /// A project exercising every missing-case shape: enum, union,
    /// bit, exhaustible word, too-wide word, and an `else`-covered
    /// match.
    fn db_with_project() -> Db {
        let root = std::path::PathBuf::from(env!("CARGO_MANIFEST_DIR"));
        let builtin = std::fs::read_to_string(root.join("../lib/builtin.vir")).unwrap();
        let scratch = r#"
            pub enum type Color {
                Red   = 0w2
                Green = 1
                Blue  = 2
            }

            pub union type Cell {
                Empty
                Full(value : Word[4])
            }

            pub mod Top {
                incoming clock : Clock
                incoming sel : Bit
                incoming small : Word[2]
                incoming wide : Word[12]
                incoming color : Color
                incoming cell : Cell

                outgoing e : Bit dependson color
                outgoing u : Bit dependson cell
                outgoing b : Bit dependson sel
                outgoing w : Bit dependson small
                outgoing x : Bit dependson wide
                outgoing d : Bit dependson color

                e := match color {
                    with #Red => true
                    with #Green => false
                }

                u := match cell {
                    with @Empty => true
                }

                b := match sel {
                    with true => false
                }

                w := match small {
                    with 0 => true
                    with 1 => false
                }

                x := match wide {
                    with 0w12 => true
                }

                d := match color {
                    with #Red => true
                    with #Green => false
                    with #Blue => false
                    else => false
                }
            }
        "#;
        let mut db = Db::new();
        let names: Vec<BString> = vec![BString::from("builtin"), BString::from("scratch")];
        db.set_packages(PackageTable::new(names));
        let packages = db.get_packages();
        for (name, text) in [("builtin", builtin.as_str()), ("scratch", scratch)] {
            let package = packages.id(BString::from(name).as_bstr()).unwrap();
            db.set_source(package, Source::new(package, text.to_string().into()));
        }
        db
    }

    /// Renders a missing-case list in the diagnostic format: the
    /// first three spellings, then `, ...`.
    fn render_capped(db: &Db, cases: &[MissingCase]) -> BString {
        let mut out: Vec<u8> = Vec::new();
        let cap = std::cmp::min(cases.len(), 3);
        for (i, case) in cases.iter().take(cap).enumerate() {
            if i > 0 { out.extend_from_slice(b", "); }
            out.extend_from_slice(&render_missing_case(db, case));
        }
        if cases.len() > 3 {
            out.extend_from_slice(b", ...");
        }
        BString::from(out)
    }

    /// Invariant: for every `match` node in the project, rendering
    /// the `MissingMatchCases` query result with the diagnostic's
    /// 3-case cap equals the `MatchNotExhaustive` diagnostic's
    /// `missing` text, and the query result is empty exactly when no
    /// such diagnostic fires.
    #[test]
    fn quickfix_suggestions_match_diagnostics() {
        let db = db_with_project();

        let symboltable = db.get_symboltable();
        let top = symboltable
            .items()
            .into_iter()
            .find(|sym| sym.kind == SymbolKind::ModDef && sym.name() == "Top")
            .unwrap();

        let diagnostics = db.get_match_coverage(top.id());
        let not_exhaustive: Vec<_> = diagnostics
            .iter()
            .filter_map(|diag| match &diag.payload {
                DiagnosticPayload::MatchNotExhaustive(payload) => {
                    Some((diag.region.clone(), payload.missing.clone()))
                }
                _ => None,
            })
            .collect();

        let package = top.package();
        let parsing = db.get_parsing(package);
        let item_node =
            parsing.ast_node(db.get_symbol_location(top.id()).ast_node_id());

        let mut match_node_ids: Vec<(AstNodeId, Option<bstr::BString>)> = Vec::new();
        collect_match_nodes(&item_node, None, &mut match_node_ids);
        assert_eq!(match_node_ids.len(), 6, "expected the six scratch matches");

        let mut checked_not_exhaustive = 0;
        for (node_id, _it_context) in match_node_ids {
            let node = parsing.ast_node(node_id);
            let cases = db.get_missing_match_cases(node.location());

            let diagnostic = not_exhaustive
                .iter()
                .find(|(region, _missing)| *region == node.region());
            match diagnostic {
                Some((_region, missing)) => {
                    assert!(
                        !cases.is_empty(),
                        "diagnostic fires but quickfix query is empty at {:?}",
                        node.region()
                    );
                    assert_eq!(
                        &render_capped(&db, &cases),
                        missing,
                        "quickfix spellings differ from the diagnostic at {:?}",
                        node.region()
                    );
                    checked_not_exhaustive += 1;
                }
                None => {
                    assert!(
                        cases.is_empty(),
                        "quickfix query suggests {:?} but no diagnostic fires at {:?}",
                        cases,
                        node.region()
                    );
                }
            }
        }
        assert_eq!(checked_not_exhaustive, 5, "expected five non-exhaustive matches");
    }

    /// Invariant: each missing case carries its expected payload
    /// (`Slot` for slots, `WordLit` with the subject's width, empty
    /// for an `else`-covered match), and `render_missing_case` spells
    /// each case as it is written in a `with` arm.
    #[test]
    fn missing_case_shapes_and_spellings() {
        let db = db_with_project();

        let symboltable = db.get_symboltable();
        let color = symboltable
            .items()
            .into_iter()
            .find(|sym| sym.kind == SymbolKind::EnumDef && sym.name() == "Color")
            .unwrap();
        let cell = symboltable
            .items()
            .into_iter()
            .find(|sym| sym.kind == SymbolKind::UnionDef && sym.name() == "Cell")
            .unwrap();

        // Enum subject: the missing enumerant is a Slot, spelled `#Name`.
        let enum_cases = db.get_missing_match_cases(find_match(&db, color.package(), 0));
        assert_eq!(enum_cases.len(), 1);
        assert_eq!(
            render_missing_case(&db, &enum_cases[0]),
            BString::from("#Blue")
        );

        // Union subject: the missing ctor is a Slot spelled with its
        // payload parameter name, `@Full(value)`.
        let union_cases = db.get_missing_match_cases(find_match(&db, cell.package(), 1));
        assert_eq!(union_cases.len(), 1);
        match &union_cases[0] {
            MissingCase::Slot(slot_id) => {
                assert_eq!(
                    symboltable.symbol(*slot_id).name(),
                    BString::from("Full").as_bstr()
                );
            }
            other => panic!("expected Slot, got {:?}", other),
        }
        assert_eq!(
            render_missing_case(&db, &union_cases[0]),
            BString::from("@Full(value)")
        );

        // Too-wide word: the query still reports the missing values,
        // carrying the subject's width so renderers can filter.
        let wide_cases = db.get_missing_match_cases(find_match(&db, color.package(), 4));
        assert!(matches!(
            wide_cases.as_slice(),
            [
                MissingCase::WordLit(1, 12),
                MissingCase::WordLit(2, 12),
                MissingCase::WordLit(3, 12),
                MissingCase::WordLit(4, 12),
            ]
        ));

        // An `else`-covered match: nothing missing.
        let else_cases = db.get_missing_match_cases(find_match(&db, color.package(), 5));
        assert!(else_cases.is_empty());
    }

    /// The i-th `match` node in `Top`, in pre-order (the order
    /// `collect_match_nodes` produces).
    fn find_match(db: &Db, package: PackageId, index: usize) -> Location {
        let symboltable = db.get_symboltable();
        let top = symboltable
            .items()
            .into_iter()
            .find(|sym| sym.kind == SymbolKind::ModDef && sym.name() == "Top")
            .unwrap();
        let parsing = db.get_parsing(package);
        let item_node = parsing.ast_node(db.get_symbol_location(top.id()).ast_node_id());
        let mut match_node_ids: Vec<(AstNodeId, Option<bstr::BString>)> = Vec::new();
        collect_match_nodes(&item_node, None, &mut match_node_ids);
        let (node_id, _it_context) = match_node_ids[index].clone();
        parsing.ast_node(node_id).location()
    }
}
