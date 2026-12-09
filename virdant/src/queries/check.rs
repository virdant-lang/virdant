use std::sync::Arc;

use bstr::BString;

use crate::analysis::symbols::{Symbol, SymbolKind};
use crate::db::Builder;
use crate::diagnostics::{Diagnostic, DiagnosticPayload};
use crate::package::PackageId;

mod cycles;
mod enums;
mod generics;
mod memories;
mod noinitial;
mod package;
mod platform;
mod sockets;
mod style;

pub(crate) use sockets::resolve_mono_socket;

pub(crate) fn check(builder: &mut Builder) -> Arc<Vec<Diagnostic>> {
    let mut diagnostics = vec![];

    let packages = builder.get_packages();
    for package in packages.ids() {
        diagnostics.extend(builder.get_check_package(package).iter().cloned());
    }
    diagnostics.extend(cross_package_checks(builder).iter().cloned());

    finalize_diagnostics(builder, &mut diagnostics);

    Arc::new(diagnostics)
}

pub(crate) fn cross_package_checks(builder: &mut Builder) -> Arc<Vec<Diagnostic>> {
    let mut diagnostics = vec![];

    let symboltable = builder.get_symboltable();
    diagnostics.extend(symboltable.diagnostics.clone());

    let type_index = builder.get_type_index();
    diagnostics.extend(type_index.diagnostics());

    crate::queries::pubcheck::check_pub_visibility(builder, &mut diagnostics);
    crate::queries::pubcheck::check_pub_surface(builder, &mut diagnostics);
    crate::queries::pubcheck::check_for_mods_pub(builder, &mut diagnostics);
    crate::queries::pubcheck::check_unused_non_pub(builder, &mut diagnostics);

    cycles::check(builder, &mut diagnostics);
    noinitial::check(builder, &mut diagnostics);

    diagnostics.extend(builder.get_combinational_cycle_check().iter().cloned());

    Arc::new(diagnostics)
}

pub(crate) fn check_package(builder: &mut Builder, package: PackageId) -> Arc<Vec<Diagnostic>> {
    let mut diagnostics = vec![];

    diagnostics.extend(builder.get_parsing(package).diagnostics());

    package::check(builder, package, &mut diagnostics);

    let symboltable = builder.get_symboltable();
    let items: Vec<Symbol> = symboltable.items_in(package);

    style::check(builder, &items, &mut diagnostics);

    for item in &items {
        if item.kind == SymbolKind::Platform {
            continue;
        }
        diagnostics.extend(builder.check_drivers(item.id()).iter().cloned());
        diagnostics.extend(builder.check_initial(item.id()).iter().cloned());
    }

    for item in &items {
        if item.kind == SymbolKind::Platform {
            continue;
        }
        diagnostics.extend(builder.get_match_coverage(item.id()).iter().cloned());
    }

    for item in &items {
        if item.kind == SymbolKind::ModDef {
            let element_analysis = builder.get_element_analysis(item.id());
            diagnostics.extend(element_analysis.diagnostics().iter().cloned());
        }
        diagnostics.extend(builder.typecheck(item.id()).iter().cloned());

        if item.kind == SymbolKind::ModDef {
            let clock_analysis = builder.get_clockcheck(item.id());
            diagnostics.extend(clock_analysis.diagnostics().iter().cloned());
        }

        if item.kind == SymbolKind::ModDef {
            crate::analysis::platform::check_platform_ports_for(
                builder, item.id(), &mut diagnostics);
        }
    }

    enums::check(builder, &items, &mut diagnostics);
    generics::check(builder, &items, &mut diagnostics);
    sockets::check(builder, &items, &mut diagnostics);
    platform::check(builder, &items, &mut diagnostics);
    memories::check(builder, &items, &mut diagnostics);

    for item in &items {
        if item.kind == SymbolKind::ModDef {
            let dependson_analysis = builder.get_dependson_analysis(item.id());
            diagnostics.extend(dependson_analysis.diagnostics());
        }
    }
    crate::queries::dependson::check_socketdefs(builder, &items, &mut diagnostics);

    Arc::new(diagnostics)
}

pub(crate) fn diagnostics_for(builder: &mut Builder, package: PackageId) -> Arc<Vec<Diagnostic>> {
    let mut diagnostics: Vec<Diagnostic> = builder
        .get_check_package(package)
        .iter()
        .filter(|diag| diag.region().package() == package)
        .cloned()
        .collect();

    diagnostics.extend(
        builder
            .get_cross_package_checks()
            .iter()
            .filter(|diag| diag.region().package() == package)
            .cloned(),
    );

    finalize_diagnostics(builder, &mut diagnostics);

    Arc::new(diagnostics)
}

fn finalize_diagnostics(builder: &mut Builder, diagnostics: &mut Vec<Diagnostic>) {
    let mut warned: indexmap::IndexSet<(BString, BString, BString)> = indexmap::IndexSet::new();
    diagnostics.retain(|d| {
        if let DiagnosticPayload::ReferencedWhileNotPub(d) = &d.payload {
            warned.insert((d.item.clone(), d.package.clone(), d.referencing_package.clone()))
        } else {
            true
        }
    });

    let packages = builder.get_packages();
    diagnostics.sort_by_key(|d| {
        let region = d.region();
        let package_name = packages.name(region.package()).to_owned();
        let start = region.start();
        let end = region.end();
        (package_name, start.line(), start.col(), end.line(), end.col())
    });
}
