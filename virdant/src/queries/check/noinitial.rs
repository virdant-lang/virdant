use bstr::BString;
use indexmap::IndexMap;

use crate::analysis::Location;
use crate::analysis::memory_image::memory_image_annotation;
use crate::analysis::symbols::{SymbolId, SymbolKind, SymbolTable};
use crate::db::Builder;
use crate::diagnostics::{self, Diagnostic};
use crate::package::PackageId;
use crate::syntax::payload::AstNodePayload;

pub(super) fn check(builder: &mut Builder, diagnostics: &mut Vec<Diagnostic>) {
    let symboltable = builder.get_symboltable();

    let mut tops: Vec<(SymbolId, BString)> = vec![];
    for item in symboltable.items() {
        if item.kind() != SymbolKind::ModDef {
            continue;
        }
        let platform_id = match builder.get_platform_for(item.id()) {
            Ok(Some(platform_id)) => platform_id,
            Ok(None) | Err(_) => continue,
        };
        if !crate::analysis::platform::platform_noinitial(builder, platform_id) {
            continue;
        }
        let platform_name: BString = symboltable.symbol(platform_id).name().to_owned().into();
        tops.push((item.id(), platform_name));
    }
    if tops.is_empty() {
        return;
    }

    let mut flagged: indexmap::IndexSet<Location> = indexmap::IndexSet::new();
    for (top_id, platform_name) in tops {
        flag_initials_under_top(builder, top_id, &platform_name, &mut flagged, diagnostics);
    }
}

fn flag_initials_under_top(
    builder: &mut Builder,
    top_id: SymbolId,
    platform_name: &BString,
    flagged: &mut indexmap::IndexSet<Location>,
    diagnostics: &mut Vec<Diagnostic>,
) {
    let symboltable = builder.get_symboltable();

    let mut visited: indexmap::IndexSet<SymbolId> = indexmap::IndexSet::new();
    visited.insert(top_id);
    let mut parents: IndexMap<SymbolId, SymbolId> = IndexMap::new();
    let mut queue: std::collections::VecDeque<SymbolId> = std::collections::VecDeque::new();
    queue.push_back(top_id);
    while let Some(mod_id) = queue.pop_front() {

        let module_path = module_path_to_top(&symboltable, &parents, mod_id);

        flag_module_initials(builder, mod_id, &module_path, platform_name, flagged, diagnostics);

        for target in instantiation_targets(builder, mod_id) {
            if visited.insert(target) {
                parents.insert(target, mod_id);
                queue.push_back(target);
            }
        }
    }
}

fn module_path_to_top(
    symboltable: &SymbolTable,
    parents: &IndexMap<SymbolId, SymbolId>,
    mod_id: SymbolId,
) -> Vec<BString> {
    let mut module_path: Vec<BString> = vec![];
    let mut cur = mod_id;
    loop {
        module_path.push(mod_fqn(symboltable, cur));
        match parents.get(&cur) {
            Some(&parent) => cur = parent,
            None => break,
        }
    }
    module_path.reverse();
    module_path
}

fn mod_fqn(symboltable: &SymbolTable, id: SymbolId) -> BString {
    symboltable.symbol(id).fqn().to_owned().into()
}

fn flag_module_initials(
    builder: &mut Builder,
    mod_id: SymbolId,
    module_path: &[BString],
    platform_name: &BString,
    flagged: &mut indexmap::IndexSet<Location>,
    diagnostics: &mut Vec<Diagnostic>,
) {
    let driver_analysis = builder.get_driver_analysis(mod_id);
    for (_comp_id, locs) in driver_analysis.initials() {
        for loc in locs {
            if flagged.insert(*loc) {
                diagnostics.push(Diagnostic::new(
                    crate::queries::check_initial::initial_stmt_region(builder, loc),
                    diagnostics::InitialNoinitialPlatform {
                        platform: platform_name.clone(),
                        path: module_path.to_owned(),
                    },
                ));
            }
        }
    }

    let location = builder.get_symboltable().symbol(mod_id).location();
    let parsing = builder.get_parsing(location.package());
    let moddef_node = parsing.ast_node(location.ast_node_id());
    for stmt in moddef_node.children() {
        let AstNodePayload::Component(component) = stmt.payload() else { continue };
        if component.kind != crate::common::ComponentKind::Memory {
            continue;
        }
        if let Some((_, _, arg_region)) =
            memory_image_annotation(&parsing, &stmt)
        {
            diagnostics.push(Diagnostic::new(
                arg_region,
                diagnostics::MemoryImageNoinitial {
                    component: parsing.string(component.name.text).to_owned(),
                    platform: platform_name.clone(),
                    path: module_path.to_owned(),
                },
            ));
        }
    }
}

fn instantiation_targets(builder: &mut Builder, mod_id: SymbolId) -> Vec<SymbolId> {
    let symboltable = builder.get_symboltable();
    let symbol = symboltable.symbol(mod_id);
    let location = symbol.location();
    let parsing = builder.get_parsing(location.package());
    let node = parsing.ast_node(location.ast_node_id());

    let mut result = vec![];
    for stmt in node.children() {
        let AstNodePayload::Submodule(_submodule) = stmt.payload() else { continue };
        let ofness_node = stmt.child(1);
        let AstNodePayload::Ofness(ofness) = ofness_node.payload() else { continue };
        let packages = builder.get_packages();
        let target_package: Option<PackageId> = match ofness.package {
            Some(pkg) => packages.id(parsing.string(pkg)),
            None => Some(location.package()),
        };
        let target_name = parsing.string(ofness.name);
        let Some(target_symbol) =
            target_package.and_then(|pkg| symboltable.resolve_item(target_name, pkg))
        else {
            continue;
        };
        if target_symbol.kind() != SymbolKind::ModDef {
            continue;
        }
        result.push(target_symbol.id());
    }
    result
}
