//! Syntax-derived queries: collecting an item's `ExprRoot`s, gathering all
//! parse diagnostics, and mapping a `Location` to its source `Region`.

use std::sync::Arc;

use crate::analysis::location::Location;
use crate::analysis::symbols::SymbolId;
use crate::common::source::Region;
use crate::types::ExprRoot;
use crate::db::Builder;
use crate::diagnostics::Diagnostic;

pub(crate) fn find_exprroots(builder: &mut Builder, symbol_id: SymbolId) -> Arc<Vec<ExprRoot>> {
    let symboltable = builder.get_symboltable();
    let symbol = symboltable.symbol(symbol_id);
    let package = symbol.location().package();
    let parsing = builder.get_parsing(package);
    let item_node = parsing.ast_node(symbol.location().ast_node_id());

    let mut ast_node_ids = vec![];
    crate::analysis::package::PackageAnalysis::add_item_expr_roots(item_node, &mut ast_node_ids);
    Arc::new(
        ast_node_ids
            .into_iter()
            .map(|ast_node_id| ExprRoot::new(Location::new(package, ast_node_id)))
            .collect(),
    )
}

pub(crate) fn build_syntax_errors(builder: &mut Builder) -> Arc<Vec<Diagnostic>> {
    let mut diagnostics = vec![];
    let packages = builder.get_packages();
    for package in packages.ids() {
        let parsing = builder.get_parsing(package);
        diagnostics.extend(parsing.diagnostics());
    }

    Arc::new(diagnostics)
}

pub(crate) fn build_location_region(builder: &mut Builder, location: Location) -> Region {
    let parsing = builder.get_parsing(location.package());
    let node = parsing.ast_node(location.ast_node_id());
    node.region()
}
