//! The `SymbolReferences(symbol_id)` query: every reference to a resolved
//! symbol, built on `SymbolTable` resolution and `ElementAnalysis`
//! rather than raw name matching.

use std::sync::Arc;

use crate::analysis::element::{ElementKind, ReferenceKind};
use crate::analysis::symbols::{Symbol, SymbolId, SymbolKind, SymbolTable};
use crate::analysis::Location;
use crate::db::Builder;
use crate::package::PackageTable;
use crate::syntax::ast::AstNode;
use crate::syntax::payload::AstNodePayload;

/// One reference to a target symbol, as served by the
/// `SymbolReferences(symbol_id)` query.  `Of` marks `Ofness`
/// references (type positions, `of` clauses, platform `for`
/// clauses), `Expr` marks component references in expressions, and
/// `Target` marks driver targets and `unused` marks.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SymbolReferenceEntry {
    pub location: Location,
    pub kind: SymbolReferenceKind,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum SymbolReferenceKind {
    Of,
    Expr,
    Target,
}

pub(crate) fn build_symbol_references(
    builder: &mut Builder,
    symbol_id: SymbolId,
) -> Arc<Vec<SymbolReferenceEntry>> {
    let target = builder.get_symboltable().symbol(symbol_id);
    let entries = match target.kind() {
        // Elements of a moddef: the reference set lives in the parent
        // moddef's `ElementAnalysis`, which already resolves every
        // expression path (including dotted field-access paths).
        SymbolKind::Component | SymbolKind::Submodule | SymbolKind::Socket => {
            element_references(builder, &target)
        }
        // Items: every `Ofness` node across every package whose
        // (qualified or unqualified) name resolves to the target.
        _ => item_references(builder, &target),
    };
    Arc::new(entries)
}

/// Item references: every `Ofness` AST node in every package whose name
/// resolves (via `SymbolTable::resolve_item`) to the target item.
/// Resolution, not spelling: a bare name in a package that merely
/// *imports* the target's package does not count, since bare names
/// never resolve into imported packages.
fn item_references(builder: &mut Builder, target: &Symbol) -> Vec<SymbolReferenceEntry> {
    let packages = builder.get_packages();
    let symboltable = builder.get_symboltable();
    let mut entries = Vec::new();
    for package in packages.ids() {
        let parsing = builder.get_parsing(package);
        walk_ofness(
            &parsing.root(),
            &packages,
            &symboltable,
            target,
            &mut entries,
        );
    }
    entries
}

fn walk_ofness<'p>(
    node: &AstNode<'p>,
    packages: &PackageTable,
    symboltable: &SymbolTable,
    target: &Symbol,
    entries: &mut Vec<SymbolReferenceEntry>,
) {
    if let AstNodePayload::Ofness(ofness) = node.payload() {
        let parsing = node.parsing;
        let target_package = match ofness.package {
            Some(pkg) => packages.id(parsing.string(pkg)),
            None => Some(parsing.package()),
        };
        let name = parsing.string(ofness.name);
        let resolves_to_target = target_package
            .and_then(|pkg| symboltable.resolve_item(name, pkg))
            .is_some_and(|symbol| symbol.id() == target.id());
        if resolves_to_target {
            entries.push(SymbolReferenceEntry {
                location: node.location(),
                kind: SymbolReferenceKind::Of,
            });
        }
    }
    for child in node.children() {
        walk_ofness(&child, packages, symboltable, target, entries);
    }
}

/// Element references: every use of the target element recorded by its
/// declaring moddef's `ElementAnalysis`, classified by reference kind.
///
/// Synthetic elements (platform-inherited ports) have no `SymbolId` in
/// the symbol table, so they cannot be reference targets; uses of them
/// are attributed to the element tree only.
fn element_references(builder: &mut Builder, target: &Symbol) -> Vec<SymbolReferenceEntry> {
    let Some(expected_kind) = element_kind_for(target.kind()) else {
        return vec![];
    };
    let Some(parent_id) = target.parent_id() else {
        return vec![];
    };
    let parent = builder.get_symboltable().symbol(parent_id);
    let analysis = builder.get_element_analysis(parent.id());
    let Some(element_id) = analysis
        .elements()
        .find(|(_, element)| {
            element.kind() == expected_kind && element.location() == target.location()
        })
        .map(|(id, _)| id)
    else {
        return vec![];
    };
    analysis
        .references()
        .iter()
        .filter(|(_, (id, _))| *id == element_id)
        .map(|(location, (_, kind))| SymbolReferenceEntry {
            location: *location,
            kind: reference_kind(*kind),
        })
        .collect()
}

fn element_kind_for(kind: SymbolKind) -> Option<ElementKind> {
    match kind {
        SymbolKind::Component => Some(ElementKind::Component),
        SymbolKind::Submodule => Some(ElementKind::Submodule),
        SymbolKind::Socket => Some(ElementKind::Socket),
        _ => None,
    }
}

fn reference_kind(kind: ReferenceKind) -> SymbolReferenceKind {
    match kind {
        ReferenceKind::Expr => SymbolReferenceKind::Expr,
        ReferenceKind::DriverTarget | ReferenceKind::Unused => SymbolReferenceKind::Target,
    }
}
