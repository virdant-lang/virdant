//! The front-end diagnostic checks. `check` aggregates the whole
//! project: one memoized `CheckPackage` query per package (this
//! module's `check_package`, holding everything attributable to a
//! single package) plus `cross_package_checks` (checks whose diagnostics
//! span or depend on several packages). `diagnostics_for` reports one
//! package's diagnostics without materializing the rest. All diagnostic
//! output is sorted by source region.

use std::sync::Arc;

use bstr::BStr;
use bstr::BString;
use bstr::ByteSlice;
use indexmap::IndexMap;
use indexmap::IndexSet;

use crate::analysis::annotations::{memory_style_annotation, MemoryStyle};
use crate::analysis::memory_image::{self, memory_image_annotation, MemoryImage, MemoryImageKind};
use crate::analysis::element::{fold_self, resolve_it_path_to_owned};
use crate::analysis::symbols::{Symbol, SymbolId, SymbolKind, SymbolTable};
use crate::analysis::Location;
use crate::common::graph::{Graph, VertIndex};
use crate::common::source::{LineCol, Region, Span};
use crate::common::WordValue;
use crate::db::Builder;
use crate::diagnostics::{self, Diagnostic, DiagnosticPayload};
use crate::diagnostics::EnumPartiallySpecified;
use crate::diagnostics::EnumPayloadEnumerant;
use crate::package::PackageId;
use crate::syntax::ast::item_children;
use crate::syntax::payload::AstNodePayload;
use crate::syntax::token::KEYWORDS;

/// A directed edge in the module instantiation graph:
/// `parent_id` has a `mod ... of (target_vert)` statement at `region`.
struct ModEdge {
    parent_id: SymbolId,
    region: Region,
    parent_vert: VertIndex,
    target_vert: VertIndex,
}

fn package_name_is_keyword(name: &str) -> bool {
    KEYWORDS.contains(&name)
}

/// Check that the package's name (unless it is `builtin`) does not
/// collide with a keyword and is a valid package name.
fn check_package_names(builder: &mut Builder, package: PackageId, diagnostics: &mut Vec<Diagnostic>) {
    let packages = builder.get_packages();
    let package_name = packages.name(package).to_str_lossy().into_owned();
    if package_name == "builtin" {
        return;
    }
    if package_name_is_keyword(&package_name) {
        let parsing = builder.get_parsing(package);
        let root_node = parsing.root();
        diagnostics.push(Diagnostic::new(
            root_node.region(),
            diagnostics::Unknown {
                message: format!(
                    "Package name '{}' is a keyword",
                    package_name,
                ).into(),
            },
        ));
    } else if !crate::util::is_valid_package_name(BStr::new(package_name.as_bytes())) {
        // The package name comes from the `.vir` file's stem, so a
        // bad name is fixed by renaming the file.  Anchor the
        // diagnostic at the very start of the file: the problem is
        // with the file as a whole, not any one construct in it.
        let region = Region::new(
            package,
            Span::new(LineCol::new(1, 1), LineCol::new(1, 2)),
        );
        diagnostics.push(Diagnostic::new(
            region,
            diagnostics::InvalidPackageName {
                package: package_name.into(),
            },
        ));
    }
}

/// Check that every `@name` annotation in the package uses a name
/// Virdant knows.  Name-level only: a known name in the wrong place is a
/// separate, future misplaced-annotation check.
fn check_annotations(builder: &mut Builder, package: PackageId, diagnostics: &mut Vec<Diagnostic>) {
    let parsing = builder.get_parsing(package);
    check_annotations_in(&parsing.root(), &parsing, diagnostics);
}

/// Warn about `import` statements that are never exercised: imports
/// only enable qualified references (`pkg::Item`), so a package that
/// never appears as a qualifier contributes nothing and should be
/// deleted. Reported as a `Warning` at the `import` statement.
///
/// Unresolved imports are skipped: they already produce an
/// `UnresolvedImportError`, and warning about them too would just add
/// noise on top of the resolution failure. The builtin package is
/// imported implicitly, so an explicit `import builtin` is treated like
/// any other import: only used if some `builtin::Item` appears.
fn check_unused_imports(builder: &mut Builder, package: PackageId, diagnostics: &mut Vec<Diagnostic>) {
    let packages = builder.get_packages();

    let parsing = builder.get_parsing(package);
    let mut imported: IndexMap<PackageId, Region> = IndexMap::new();
    let mut used: IndexSet<PackageId> = IndexSet::new();
    let mut stack = vec![parsing.root()];
    while let Some(node) = stack.pop() {
        match node.payload() {
            AstNodePayload::Import(import) => {
                if let Some(pkg) = packages.id(parsing.string(import.package)) {
                    imported.insert(pkg, node.region());
                }
            }
            AstNodePayload::Ofness(ofness) => {
                if let Some(pkg) = ofness.package {
                    if let Some(pkg) = packages.id(parsing.string(pkg)) {
                        used.insert(pkg);
                    }
                }
            }
            _ => {}
        }
        for child in node.children() {
            stack.push(child);
        }
    }
    for (pkg, region) in imported {
        if !used.contains(&pkg) {
            diagnostics.push(Diagnostic::new(
                region,
                diagnostics::UnusedImport {
                    imported_package: packages.name(pkg).to_owned(),
                },
            ));
        }
    }
}

/// Error on qualified references (`pkg::Item`) to packages which are
/// not imported. Imports enable qualified references, so `pkg::Item`
/// requires an `import pkg` statement — except for the implicitly
/// imported builtin package and a package referencing itself.
///
/// This also catches qualifiers naming a package which does not exist
/// at all (`UnresolvedPackage`): without this check such a reference
/// would silently fall back to a bare-name lookup in the referencing
/// package.
fn check_qualified_references(builder: &mut Builder, package: PackageId, diagnostics: &mut Vec<Diagnostic>) {
    let packages = builder.get_packages();

    let parsing = builder.get_parsing(package);
    let imports: IndexSet<PackageId> = builder
        .get_package_analysis(package)
        .imports()
        .into_iter()
        .collect();
    let mut stack = vec![parsing.root()];
    while let Some(node) = stack.pop() {
        if let AstNodePayload::Ofness(ofness) = node.payload() {
            if let Some(pkg_name) = ofness.package {
                let pkg_name = parsing.string(pkg_name);
                match packages.id(pkg_name) {
                    Some(pkg) if pkg == package || imports.contains(&pkg) => {}
                    Some(_) => {
                        diagnostics.push(Diagnostic::new(
                            node.region(),
                            diagnostics::PackageNotImported {
                                package: pkg_name.to_owned(),
                            },
                        ));
                    }
                    None => {
                        diagnostics.push(Diagnostic::new(
                            node.region(),
                            diagnostics::UnresolvedPackage {
                                package: pkg_name.to_owned(),
                            },
                        ));
                    }
                }
            }
        }
        for child in node.children() {
            stack.push(child);
        }
    }
}

/// Whether an item declaration carries the `builtin` modifier.  A
/// `builtin type` declaration (`BuiltinDef`) is its own item kind, not
/// a modified item, so it does not count here.
fn item_is_builtin_marked(node: &crate::syntax::ast::AstNode<'_>) -> bool {
    match node.payload() {
        AstNodePayload::ModDef(m) => m.is_builtin,
        AstNodePayload::StructDef(s) => s.is_builtin,
        AstNodePayload::UnionDef(u) => u.is_builtin,
        AstNodePayload::EnumDef(e) => e.is_builtin,
        AstNodePayload::SocketDef(s) => s.is_builtin,
        AstNodePayload::Platform(p) => p.is_builtin,
        _ => false,
    }
}

/// The `builtin` modifier marks items provided by the `builtin`
/// package itself (`lib/builtin.vir`), so it may only appear there.
/// Anywhere else it is a hard error.
fn check_builtin_modifier(builder: &mut Builder, items: &[Symbol], diagnostics: &mut Vec<Diagnostic>) {
    let packages = builder.get_packages();
    let builtin_package = packages.builtin();
    for item in items {
        if item.location().package() == builtin_package {
            continue;
        }
        let location = item.location();
        let parsing = builder.get_parsing(location.package());
        let node = parsing.ast_node(location.ast_node_id());
        if item_is_builtin_marked(&node) {
            diagnostics.push(Diagnostic::new(
                node.region(),
                diagnostics::BuiltinOutsideBuiltinPackage {
                    item: item.name().to_owned(),
                },
            ));
        }
    }
}

/// The clock rules for a socketdef's channels, checked once at the
/// socketdef (the analog of a moddef's clock structure):
///
/// - A channel typed `Clock` is a clock and needs no clause.
/// - With no Clock channels, clause-less channels are flexible (the
///   instantiating module resolves them); nothing to check here.
/// - With exactly one, clause-less channels are implicitly `on` it, so
///   an explicit `on` naming that clock channel is redundant.
/// - With more than one, every non-Clock channel must carry an explicit
///   `on` or `async` clause.
fn check_socketdef_domains(builder: &mut Builder, items: &[Symbol], diagnostics: &mut Vec<Diagnostic>) {
    for item in items {
        if item.kind() != SymbolKind::SocketDef {
            continue;
        }
        let location = item.location();
        let parsing = builder.get_parsing(location.package());
        let node = parsing.ast_node(location.ast_node_id());

        let mut channels: Vec<(
            bstr::BString,
            Option<crate::types::Type>,
            bool,
            Option<bstr::BString>,
            crate::common::source::Region,
        )> = vec![];
        for child in node.children() {
            let AstNodePayload::Channel(channel) = child.payload() else {
                continue;
            };
            let typ = child
                .typ()
                .and_then(|typ_node| builder.get_type_at(typ_node.location()));
            let on_path = child
                .on_clause()
                .and_then(|on| on.path())
                .map(|interned| parsing.string(interned).to_owned());
            channels.push((
                parsing.string(channel.name.text).to_owned(),
                typ,
                channel.is_async,
                on_path,
                child.region(),
            ));
        }
        let clock_names: Vec<&bstr::BString> = channels
            .iter()
            .filter(|(_, typ, _, _, _)| typ.as_ref() == Some(&crate::types::Type::Clock))
            .map(|(name, _, _, _, _)| name)
            .collect();
        for (name, typ, is_async, on_path, region) in &channels {
            if typ.as_ref() == Some(&crate::types::Type::Clock) {
                continue;
            }
            // `async` is its own clause: the channel needs nothing else.
            if *is_async {
                continue;
            }
            if let Some(on_path) = on_path {
                // Naming the socket's unique Clock channel is redundant:
                // clause-less channels are implicitly `on` it.
                if clock_names.len() == 1 && clock_names[0].as_bstr() == on_path.as_bstr() {
                    diagnostics.push(Diagnostic::new(
                        *region,
                        diagnostics::RedundantOnClause { component: name.clone() },
                    ));
                }
                continue;
            }
            if clock_names.len() >= 2 {
                diagnostics.push(Diagnostic::new(
                    *region,
                    diagnostics::MissingDomainClause {
                        component: name.clone(),
                        reason: bstr::BString::from(
                            "the socket has multiple Clock channels",
                        ),
                    },
                ));
            }
        }
    }
}

/// An `on <CLOCK>` clause written on a socketdef channel or a platform
/// port resolves *within its own item*: a socketdef or platform is
/// checked as a self-contained item, not a macro expanded into the
/// instantiating module, so the written name must denote a Clock-typed
/// sibling channel (or port) of the same item.  This is the analog of a
/// moddef's rule that an `on` clause must name a Clock-typed component
/// of the module.
fn check_socketdef_and_platform_on_clauses(
    builder: &mut Builder,
    items: &[Symbol],
    diagnostics: &mut Vec<Diagnostic>,
) {
    for item in items {
        let kind = item.kind();
        if kind != SymbolKind::SocketDef && kind != SymbolKind::Platform {
            continue;
        }
        let location = item.location();
        let parsing = builder.get_parsing(location.package());
        let node = parsing.ast_node(location.ast_node_id());

        let mut decls: Vec<(
            bstr::BString,
            Option<crate::types::Type>,
            Option<(bstr::BString, crate::common::source::Region)>,
        )> = vec![];
        for child in node.children() {
            let (name, typ, on_clause) = match child.payload() {
                AstNodePayload::Channel(channel) => (
                    parsing.string(channel.name.text).to_owned(),
                    child.typ(),
                    child.on_clause(),
                ),
                AstNodePayload::Component(component) => (
                    // Platform ports: component declarations.  (Moddefs
                    // are separate items with their own namespace, and
                    // their `on` clauses are checked by typing.)
                    parsing.string(component.name.text).to_owned(),
                    child.typ(),
                    child.on_clause(),
                ),
                _ => continue,
            };
            let typ = typ.and_then(|typ_node| builder.get_type_at(typ_node.location()));
            let on = on_clause.and_then(|on| {
                on.path()
                    .map(|interned| (parsing.string(interned).to_owned(), on.region()))
            });
            decls.push((name, typ, on));
        }

        for (_name, _typ, on) in &decls {
            let Some((on_path, on_region)) = on else { continue };
            let sibling = decls
                .iter()
                .find(|(sibling_name, _, _)| sibling_name.as_bstr() == on_path.as_bstr());
            match sibling {
                Some((_, Some(sibling_typ), _)) if sibling_typ == &crate::types::Type::Clock => {}
                Some((_, Some(sibling_typ), _)) => {
                    diagnostics.push(Diagnostic::new(
                        *on_region,
                        diagnostics::WrongType {
                            expected: crate::types::render::render_type_in_package(
                                builder.db(),
                                on_region.package(),
                                &crate::types::Type::Clock,
                            )
                            .into(),
                            actual: crate::types::render::render_type_in_package(
                                builder.db(),
                                on_region.package(),
                                sibling_typ,
                            )
                            .into(),
                        },
                    ));
                }
                // The sibling's type failed to resolve: reported there.
                Some((_, None, _)) => {}
                None => {
                    diagnostics.push(Diagnostic::new(
                        *on_region,
                        diagnostics::Unknown {
                            message: format!("Unknown component {}", on_path).into(),
                        },
                    ));
                }
            }
        }
    }
}


/// A non-`builtin` item must not share its name with an item of the
/// `builtin` package: the builtin package is implicitly in scope, so
/// such a name collides with a builtin item (`Bit`, `Word`, `Sync`,
/// ...).
fn check_builtin_name_shadowing(builder: &mut Builder, items: &[Symbol], diagnostics: &mut Vec<Diagnostic>) {
    let packages = builder.get_packages();
    let builtin_package = packages.builtin();
    let symboltable = builder.get_symboltable();
    for item in items {
        if item.location().package() == builtin_package {
            continue;
        }
        if !symboltable.builtin_names.contains(item.name()) {
            continue;
        }
        let location = item.location();
        let parsing = builder.get_parsing(location.package());
        let node = parsing.ast_node(location.ast_node_id());
        if item_is_builtin_marked(&node) || item.kind == SymbolKind::BuiltinDef {
            continue;
        }
        diagnostics.push(Diagnostic::new(
            node.region(),
            diagnostics::BuiltinNameShadow {
                item: item.name().to_owned(),
            },
        ));
    }
}

fn check_annotations_in(
    node: &crate::syntax::ast::AstNode<'_>,
    parsing: &crate::syntax::parsing::Parsing,
    diagnostics: &mut Vec<Diagnostic>,
) {
    if let AstNodePayload::Annotation(annotation) = node.payload() {
        let name = parsing.string(annotation.name).to_str_lossy().into_owned();
        if !crate::analysis::annotations::is_known_annotation(&name) {
            diagnostics.push(Diagnostic::new(
                node.region(),
                diagnostics::UnknownAnnotation {
                    name: name.into(),
                },
            ));
        }
    }
    for child in node.children() {
        check_annotations_in(&child, parsing, diagnostics);
    }
}

/// The whole-project diagnostic set: every package's `CheckPackage`
/// plus the cross-package checks, sorted by source region.  Clients
/// that only need one package's diagnostics should prefer
/// `diagnostics_for`.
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

/// The checks that cannot be attributed to a single package: the
/// global symbol-table and type-index diagnostics, the pub-visibility
/// checks (a reference connects two packages, and both ends get a
/// diagnostic), module-instantiation cycles, `@noinitial` platform
/// enforcement over the whole module hierarchy, combinational-cycle
/// checking over every module's dependency graph, and the
/// `ReferencedWhileNotPub` de-duplication, which must see the whole
/// set to collapse duplicates.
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

    // Check for recursive module instantiations.
    check_mod_cycles(builder, &mut diagnostics);

    // `@noinitial` platforms: every module reachable through the module
    // hierarchy from a top module bound to such a platform must not
    // contain `initial` statements.
    check_platform_noinitial(builder, &mut diagnostics);

    // Check for combinational loops in module dependency graphs.
    // The check runs over each module's potentiality graph: local
    // actual edges plus declared edges (its own and its immediate
    // submodule instances').
    diagnostics.extend(builder.get_combinational_cycle_check().iter().cloned());

    Arc::new(diagnostics)
}

/// Every check attributable to one package: its syntax errors and
/// package-level checks (package name, annotations, unused imports,
/// qualified references, builtin shadowing), plus all per-item checks
/// of its items (drivers, initial, match coverage, typecheck,
/// clockcheck, platform ports, ...).  Checks spanning packages live in
/// `cross_package_checks`.
pub(crate) fn check_package(builder: &mut Builder, package: PackageId) -> Arc<Vec<Diagnostic>> {
    let mut diagnostics = vec![];

    diagnostics.extend(builder.get_parsing(package).diagnostics());

    check_package_names(builder, package, &mut diagnostics);
    check_annotations(builder, package, &mut diagnostics);
    check_unused_imports(builder, package, &mut diagnostics);
    check_qualified_references(builder, package, &mut diagnostics);

    let symboltable = builder.get_symboltable();
    // The package's items, fetched once and shared by every item-level
    // check below (see `SymbolTable::items_in` on why not to re-fetch).
    let items: Vec<Symbol> = symboltable.items_in(package);

    check_builtin_modifier(builder, &items, &mut diagnostics);
    check_builtin_name_shadowing(builder, &items, &mut diagnostics);
    check_socketdef_domains(builder, &items, &mut diagnostics);
    check_socketdef_and_platform_on_clauses(builder, &items, &mut diagnostics);

    // Terminator-style validation for `if`/`match` arms and `let`
    // bodies runs before the driver checks so that style-mismatch
    // scopes are reported with their own diagnostic rather than as
    // missing drivers.
    check_terminator_style(builder, &items, &mut diagnostics);

    for item in &items {
        // Platform items are unvalidated data (they have no drivers
        // and no match arms); running module checks on them would
        // falsely flag their `outgoing` ports as undriven.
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

        // Clock checking: assigns a clock domain to every component
        // and subexpression, after typechecking.
        if item.kind == SymbolKind::ModDef {
            let clock_analysis = builder.get_clockcheck(item.id());
            diagnostics.extend(clock_analysis.diagnostics().iter().cloned());
        }

        // Exact port match for modules with a `for` clause.
        if item.kind == SymbolKind::ModDef {
            crate::analysis::platform::check_platform_ports_for(
                builder, item.id(), &mut diagnostics);
        }
    }

    // `default` clauses are grammatically allowed wherever outgoing
    // components are declared (the rule is shared with platforms), but
    // semantically only platform `outgoing` ports may carry one.
    check_default_clause_placement(builder, &items, &mut diagnostics);

    // Check for duplicate enumerant values in enum types.
    // Only the first duplicate per value is reported (as an Error).
    check_duplicate_enum_values(builder, &items, &mut diagnostics);

    // Check that enum types do not mix enumerants with and without explicit values.
    check_enum_partially_specified(builder, &items, &mut diagnostics);

    // Check that enum types do not declare payload enumerants
    // (enumerants with parameters); those belong to union types.
    check_enum_payload_enumerants(builder, &items, &mut diagnostics);

    // Check that enum types have an inferrable width from the first enumerant.
    check_enum_unknown_width(builder, &items, &mut diagnostics);

    // Check that declared generic parameters have known kinds.
    check_generic_param_kinds(builder, &items, &mut diagnostics);

    // Check that `:=:` socket connections match on mono sockets: the
    // socketdef together with its type arguments (PLANv2 §6).
    check_socket_connections(builder, &items, &mut diagnostics);

    // Check that no `ext mod` declares generic parameters: ext mods
    // never support generics (a hard rule, not a missing feature).
    check_ext_mod_generics(builder, &items, &mut diagnostics);

    // Platform ports describe the board's pins, not a module's internal
    // realization: a platform's `outgoing` ports must be declared plain
    // `outgoing`, never `outgoing wire` or `outgoing reg`.
    check_platform_outgoing_kinds(builder, &items, &mut diagnostics);

    // Memory image validation: the image file must be
    // readable, well-formed, and no longer than the declared depth.
    check_memory_images(builder, &items, &mut diagnostics);

    // `@memory_style` validation: the value must be "block" or "ff",
    // and "block" is rejected on memories with combinational reads
    // (block RAM cannot serve asynchronous reads).
    check_memory_styles(builder, &items, &mut diagnostics);

    // `dependson` contract checks: carrier kinds, entry legality,
    // exhaustiveness, and unused entries, per module; entry legality per
    // socketdef.
    for item in &items {
        if item.kind == SymbolKind::ModDef {
            let dependson_analysis = builder.get_dependson_analysis(item.id());
            diagnostics.extend(dependson_analysis.diagnostics());
        }
    }
    crate::queries::dependson::check_socketdefs(builder, &items, &mut diagnostics);

    Arc::new(diagnostics)
}

/// One package's diagnostics: every diagnostic `check` would report
/// whose region is anchored in the package.  That is the package-
/// anchored half of its `CheckPackage` (its own analyses can also
/// warn at a non-`pub` item's definition site in another package;
/// those copies belong to that other package's set) plus the
/// cross-package checks anchored in the package (a pub-visibility
/// warning can anchor at a definition in this package for a reference
/// made from another, and the global symbol-table/type-index
/// diagnostics anchor wherever they arise).  The convenience the LSP
/// wants: one package's diagnostics without materializing the whole
/// project's.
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

/// Post-process a diagnostic set into its reportable form: collapse
/// duplicate `ReferencedWhileNotPub` warnings, and order by source
/// region (package name, then start and end position).
///
/// `ReferencedWhileNotPub` (the definition-site half of a
/// non-`pub`-reference warning) is emitted by several independent
/// analyses — the per-item element/platform/typedef analyses inside
/// `CheckPackage`s *and* the pub-visibility walk inside
/// `cross_package_checks`. All copies for one (item, package,
/// referencing package) anchor at the same region and carry the same
/// payload, so collapsing per key is order-independent.  `check` runs
/// it over the whole concatenated set; `diagnostics_for` runs it over
/// its package-anchored set, where every `ReferencedWhileNotPub` copy
/// comes from the cross-package checks: the per-item analyses only
/// ever anchor this warning at the referenced item's definition in
/// another package (a same-package reference returns early in
/// `check_item_reference`), so those copies are filtered out by
/// region before dedup.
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

/// Check the terminator style of every scope-bearing construct —
/// `if`/`match` arms and `let` bodies — against its context,
/// enforcing the invariant: `{` means "this scope performs"; `=>`
/// means "this scope produces".  An `if`/`match`/`let` used as an
/// expression must terminate in a value (`=> <expr>`, or a chained
/// bare `if`/`match`); one used as a statement must terminate in a
/// block or a chained `if`/`match`.  The grammar accepts both forms
/// everywhere; this pass reports the mismatches as errors.
fn check_terminator_style(
    builder: &mut Builder,
    items: &[Symbol],
    diagnostics: &mut Vec<Diagnostic>,
) {
    for item in items {
        if item.kind != SymbolKind::ModDef {
            continue;
        }
        let location = item.location();
        let parsing = builder.get_parsing(location.package());
        let node = parsing.ast_node(location.ast_node_id());
        check_terminator_style_in(&node, diagnostics);
    }
}

/// Which construct a checked terminator belongs to.  The style rule is
/// shared; this only selects the diagnostic payloads.
#[derive(Clone, Copy, PartialEq, Eq)]
enum ScopeOwner {
    /// An `if`/`match` arm.
    Arm,
    /// A `let` binding scope.
    Let,
}

/// The two ways a terminator can violate the style invariant.
#[derive(Clone, Copy)]
enum ScopeViolation {
    /// A `{ ... }` terminator in expression position: the scope
    /// performs where it must produce.
    BlockInExpression,
    /// A value (`=> <expr>`) terminator in statement position: the
    /// scope produces where it must perform.
    ValueInStatement,
}

fn scope_violation_payload(
    owner: ScopeOwner,
    violation: ScopeViolation,
) -> DiagnosticPayload {
    match (owner, violation) {
        (ScopeOwner::Arm, ScopeViolation::BlockInExpression) => {
            DiagnosticPayload::ArmBlockNeedsArrow
        }
        (ScopeOwner::Arm, ScopeViolation::ValueInStatement) => {
            DiagnosticPayload::ArmNeedsBlock
        }
        (ScopeOwner::Let, ScopeViolation::BlockInExpression) => {
            DiagnosticPayload::LetBlockNeedsArrow
        }
        (ScopeOwner::Let, ScopeViolation::ValueInStatement) => {
            DiagnosticPayload::LetArrowNeedsBlock
        }
    }
}

fn check_terminator_style_in(
    node: &crate::syntax::ast::AstNode<'_>,
    diagnostics: &mut Vec<Diagnostic>,
) {
    match node.payload() {
        AstNodePayload::If | AstNodePayload::Match => {
            let is_expression = node.is_expression_position();
            let children = node.children();
            let arms: Vec<
                (Option<crate::syntax::ast::AstNode<'_>>, crate::syntax::ast::AstNode<'_>),
            > = if matches!(node.payload(), AstNodePayload::If) {
                crate::syntax::ast::if_arm_children(&children)
                    .into_iter()
                    .map(|(guard, body)| (guard.cloned(), body.clone()))
                    .collect()
            } else {
                crate::syntax::ast::match_arm_children(&children)
                    .into_iter()
                    .map(|(pat, body)| (pat.cloned(), body.clone()))
                    .collect()
            };
            for (_guard, body) in arms {
                check_terminator_body(&body, is_expression, ScopeOwner::Arm, diagnostics);
            }
        }
        AstNodePayload::Let => {
            let is_expression = node.is_expression_position();
            if let Some(body) = node.let_body() {
                check_terminator_body(&body, is_expression, ScopeOwner::Let, diagnostics);
            }
        }
        _ => {}
    }
    for child in node.children() {
        check_terminator_style_in(&child, diagnostics);
    }
}

/// Check one terminator (an `if`/`match` arm body or a `let` body)
/// against the enclosing construct's position.
fn check_terminator_body(
    body: &crate::syntax::ast::AstNode<'_>,
    is_expression: bool,
    owner: ScopeOwner,
    diagnostics: &mut Vec<Diagnostic>,
) {
    let block_children = body.children();
    let single_child = block_children.first();
    // A single child that is itself a scope-bearing construct (`if`,
    // `match`, or `let`): the chained form, legal in both contexts.
    // `Let` is an `is_expr` node, so it must be excluded explicitly —
    // otherwise a block whose only statement is a `let` would look
    // like a single-expression block.
    let is_single_scope_form = single_child.is_some_and(|c| {
        matches!(
            c.payload(),
            AstNodePayload::If | AstNodePayload::Match | AstNodePayload::Let
        )
    });
    // A single-expression block that is not itself a chained
    // `if`/`match`/`let`: the expression form written inside braces.
    let is_single_expr_block =
        single_child.is_some_and(|c| c.is_expr()) && !is_single_scope_form;

    match body.payload() {
        AstNodePayload::ArmBlock => {
            if is_single_scope_form {
                // `{ if { ... } }` / `{ match { ... } }` /
                // `{ let ... }`: a chained scope wrapped in braces.
                // Treated as the chain form, which is legal in both
                // contexts; the idiomatic fix (dropping the braces) is
                // left to the user.  The inner scope's own terminator
                // style is checked when the walker reaches it.
            } else if is_expression {
                // A block terminator in expression position performs
                // where the scope must produce.  For arms, blocks that
                // cannot produce a value are also reported by the
                // typechecker (`check_arm_block`), so the style pass
                // only reports the single-expression form, which the
                // typechecker would otherwise accept by unwrapping it.
                // For `let` bodies the style pass reports every block
                // form: its `LetBlockNeedsArrow` diagnostic suggests
                // the `=>` fix directly, which is more actionable than
                // the typechecker's generic block error (which
                // `check_let` also emits for multi-statement and
                // empty blocks).
                if is_single_expr_block || owner == ScopeOwner::Let {
                    diagnostics.push(Diagnostic::new(
                        body.region(),
                        scope_violation_payload(owner, ScopeViolation::BlockInExpression),
                    ));
                }
            } else if is_single_expr_block {
                // A single bare expression wrapped in braces performs
                // nothing; report it as a value terminator in
                // statement position.
                diagnostics.push(Diagnostic::new(
                    body.region(),
                    scope_violation_payload(owner, ScopeViolation::ValueInStatement),
                ));
            }
        }
        // A bare `if`/`match`/`let` terminator is the chained form,
        // which is legal in both contexts.  A bare `let` arm body is
        // neither a value nor a block at the arm level; its own
        // terminator style is checked when the walker reaches the let
        // itself (with the let inheriting the arm's position).
        AstNodePayload::If | AstNodePayload::Match | AstNodePayload::Let => {}
        // Any other expression terminator comes from a `=>` scope: a
        // value, which only fits expression context.
        _ if body.is_expr() && !is_expression => {
            diagnostics.push(Diagnostic::new(
                body.region(),
                scope_violation_payload(owner, ScopeViolation::ValueInStatement),
            ));
        }
        _ => {}
    }
}

/// Check that `default` clauses only appear on outgoing ports in
/// platform definitions. The grammar accepts `default` on outgoing
/// components in plain mod definitions too (the rule is shared), so
/// this is a semantic check, not a syntactic one.
fn check_default_clause_placement(
    builder: &mut Builder,
    items: &[Symbol],
    diagnostics: &mut Vec<Diagnostic>,
) {
    for item in items {
        if item.kind != SymbolKind::ModDef {
            continue;
        }
        let location = item.location();
        let parsing = builder.get_parsing(location.package());
        let node = parsing.ast_node(location.ast_node_id());
        check_default_clauses_in(&node, &parsing, diagnostics);
    }
}

fn check_default_clauses_in(
    node: &crate::syntax::ast::AstNode<'_>,
    parsing: &crate::syntax::parsing::Parsing,
    diagnostics: &mut Vec<Diagnostic>,
) {
    for child in node.children() {
        if let AstNodePayload::Component(component) = child.payload() {
            if let Some(clause) = child.default_clause() {
                diagnostics.push(Diagnostic::new(
                    clause.region(),
                    diagnostics::DefaultOutsidePlatformPort {
                        port: parsing.string(component.name.text).to_owned(),
                    },
                ));
            }
        }
        check_default_clauses_in(&child, parsing, diagnostics);
    }
}

/// Platform ports must be declared plain `outgoing` (`PlatformWireRegPort`).
/// A module bound by `for` may still realize a platform `outgoing` port as
/// `outgoing wire` or `outgoing reg` — the port match compares directions
/// only — but a platform definition itself may not: a platform describes
/// the board's pins, not the implementing module's internal realization.
fn check_platform_outgoing_kinds(
    builder: &mut Builder,
    items: &[Symbol],
    diagnostics: &mut Vec<Diagnostic>,
) {
    for item in items {
        if item.kind != SymbolKind::Platform {
            continue;
        }
        let location = item.location();
        let parsing = builder.get_parsing(location.package());
        let node = parsing.ast_node(location.ast_node_id());
        for child in item_children(&node) {
            let AstNodePayload::Component(component) = child.payload() else { continue };
            let declared = match component.kind {
                crate::common::ComponentKind::OutgoingWire => "wire",
                crate::common::ComponentKind::OutgoingReg => "reg",
                _ => continue,
            };
            diagnostics.push(Diagnostic::new(
                child.region(),
                diagnostics::PlatformWireRegPort {
                    port: parsing.string(component.name.text).to_owned(),
                    declared: BString::from(declared),
                },
            ));
        }
    }
}

/// Check each port synthesized from a platform `default <EXPR>` clause:
/// the default expression's type must match the platform port's type.
/// The expression itself is type-checked in the platform's own context
/// (it is an exprroot of the platform item); a mismatch is reported
/// here, pointing at the platform's expression.
/// Check for enumerants of the same enum type that share the same value.
/// Only the first duplicate per value is reported (as an Error);
/// further duplicates for the same value are silently ignored.
fn check_duplicate_enum_values(
    builder: &mut Builder,
    items: &[Symbol],
    diagnostics: &mut Vec<Diagnostic>,
) {
    let symboltable = builder.get_symboltable();
    for item in items {
        if item.kind != SymbolKind::EnumDef {
            continue;
        }
        let typedef = builder.get_typedef(item.id());
        // Map value -> (name, region) of the first occurrence.
        let mut first: IndexMap<WordValue, (BString, crate::common::source::Region)> = IndexMap::new();
        let mut already_reported: std::collections::HashSet<WordValue> = std::collections::HashSet::new();
        for (enumerant_id, value) in &typedef.enumerant_values {
            let enumerant_symbol = symboltable.symbol(*enumerant_id);
            if let Some((_prev_name, prev_region)) = first.get(value) {
                if already_reported.insert(*value) {
                    diagnostics.push(Diagnostic::new(
                        prev_region.clone(),
                        diagnostics::DuplicateEnumValue {
                            enum_name: item.name().to_owned(),
                            value: *value,
                        },
                    ));
                }
            } else {
                let parsing = builder.get_parsing(enumerant_symbol.package());
                let enumerant_node = parsing.ast_node(enumerant_symbol.location().ast_node_id());
                first.insert(*value, (enumerant_symbol.name().to_owned(), enumerant_node.region()));
            }
        }
    }
}

/// Check that no enumerant of an enum type carries parameters.  Enum
/// types map named values to bit patterns; variants with payloads are
/// declared with `union type` instead.  A payload enumerant is an
/// `Enumerant` node with `Param` children, so this catches both
/// grammatical forms: `Name(param : T)` and `Name(param : T) = value`.
/// (`Name()` with an empty parameter list leaves no trace in the AST,
/// parses the same as a plain `Name`, and is accepted.)
fn check_enum_payload_enumerants(
    builder: &mut Builder,
    items: &[Symbol],
    diagnostics: &mut Vec<Diagnostic>,
) {
    for item in items {
        if item.kind != SymbolKind::EnumDef {
            continue;
        }
        let parsing = builder.get_parsing(item.package());
        let enumdef_node = parsing.ast_node(item.location().ast_node_id());
        for enumerant_node in enumdef_node.children() {
            let AstNodePayload::Enumerant(enumerant) = enumerant_node.payload() else { continue; };
            let has_params = enumerant_node
                .children()
                .into_iter()
                .any(|child| child.is_param());
            if has_params {
                diagnostics.push(Diagnostic::new(
                    enumerant_node.region(),
                    DiagnosticPayload::EnumPayloadEnumerant(EnumPayloadEnumerant {
                        enum_name: item.name().to_owned(),
                        enumerant_name: parsing.string(enumerant.name).to_owned(),
                    }),
                ));
            }
        }
    }
}

/// Check that enum types do not mix enumerants with explicit values and
/// enumerants without. When no enumerant specifies a value, the enum type
/// is one-hot encoded by default; mixing the two styles is ambiguous and
/// reported as an Error.
fn check_enum_partially_specified(
    builder: &mut Builder,
    items: &[Symbol],
    diagnostics: &mut Vec<Diagnostic>,
) {
    for item in items {
        if item.kind != SymbolKind::EnumDef {
            continue;
        }
        let parsing = builder.get_parsing(item.package());
        let enumdef_node = parsing.ast_node(item.location().ast_node_id());
        let mut any_specified = false;
        let mut any_missing = false;
        for enumerant_node in enumdef_node.children() {
            let AstNodePayload::Enumerant(_) = enumerant_node.payload() else { continue; };
            // The value expression, if any, is the first expression
            // child.  (Enumerants never carry parameters in valid
            // source: `Param` children are rejected by
            // check_enum_payload_enumerants.)
            if enumerant_node.children().into_iter().any(|child| child.is_expr()) {
                any_specified = true;
            } else {
                any_missing = true;
            }
        }
        if any_specified && any_missing {
            diagnostics.push(Diagnostic::new(
                enumdef_node.region(),
                DiagnosticPayload::EnumPartiallySpecified(EnumPartiallySpecified {
                    enum_name: item.name().to_owned(),
                }),
            ));
        }
    }
}

/// Check that every declared generic parameter has a known kind
/// (`Type` or `Nat`), on every item kind which accepts a generic
/// parameter declaration list.
fn check_generic_param_kinds(
    builder: &mut Builder,
    items: &[Symbol],
    diagnostics: &mut Vec<Diagnostic>,
) {
    for item in items {
        let parsing = builder.get_parsing(item.package());
        let item_node = parsing.ast_node(item.location().ast_node_id());
        let Some(generics_node) = crate::types::typedef::generics_decl_of(&item_node) else {
            continue;
        };
        for param_node in generics_node.children() {
            let AstNodePayload::KindParam(_kind_param) = param_node.payload() else { continue };
            let AstNodePayload::Kind(kind) = param_node.child(0).payload() else { continue };
            let kind_name = parsing.string(kind.name);
            if !matches!(kind_name.as_bytes(), b"Type" | b"Nat") {
                diagnostics.push(Diagnostic::new(
                    param_node.region(),
                    diagnostics::UnknownKind {
                        kind: kind_name.to_owned(),
                    },
                ));
            }
        }
    }
}

/// Check that every enum type has an inferrable width from its first enumerant.
/// When the first enumerant has no explicit width (e.g. `= 0` instead of `= 0w8`),
/// the enum width cannot be determined and an error is reported.
fn check_enum_unknown_width(
    builder: &mut Builder,
    items: &[Symbol],
    diagnostics: &mut Vec<Diagnostic>,
) {
    for item in items {
        if item.kind != SymbolKind::EnumDef {
            continue;
        }
        let typedef = builder.get_typedef(item.id());
        if typedef.width.is_none() {
            let parsing = builder.get_parsing(item.package());
            let enumdef_node = parsing.ast_node(item.location().ast_node_id());
            diagnostics.push(Diagnostic::new(
                enumdef_node.region(),
                DiagnosticPayload::EnumUnknownWidth,
            ));
        }
    }
}

/// For every top module bound (`for`) to a `@noinitial` platform, walk
/// the module hierarchy reachable from that top (the top itself
/// included) and flag each `initial` statement as
/// `InitialNoinitialPlatform`, naming the instantiation chain from the
/// top module down to the module containing the statement.  Each
/// `initial` statement is flagged at most once, even when reachable
/// through several tops or platforms.
fn check_platform_noinitial(builder: &mut Builder, diagnostics: &mut Vec<Diagnostic>) {
    let symboltable = builder.get_symboltable();

    // Tops: modules whose `for` clause resolves to a `@noinitial`
    // platform.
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

/// Walk the module hierarchy reachable from one top module (the top
/// itself included) and push an `InitialNoinitialPlatform` diagnostic
/// for each `initial` statement found, naming the instantiation chain
/// from the top module down to the module containing the statement.
/// An `initial` statement whose RHS location is already in `flagged`
/// is skipped, so a statement reachable through several tops is
/// reported once.
fn flag_initials_under_top(
    builder: &mut Builder,
    top_id: SymbolId,
    platform_name: &BString,
    flagged: &mut indexmap::IndexSet<Location>,
    diagnostics: &mut Vec<Diagnostic>,
) {
    let symboltable = builder.get_symboltable();

    // Breadth-first walk from the top.  `parents[child]` is the
    // module that instantiates `child`, so each reachable module's
    // chain up to the top can be reconstructed.  Mark-on-enqueue
    // keeps each module visited once and its parent the shortest
    // instantiation chain.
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

/// Chain of fully-qualified module names (`package::Mod`, as the
/// `ModuleCycle` diagnostic prints them) following the `parents`
/// instantiation chain from `mod_id` back to its top module, ordered
/// top module -> ... -> `mod_id`.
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

/// Fully-qualified name of a symbol (`package::Name`).
fn mod_fqn(symboltable: &SymbolTable, id: SymbolId) -> BString {
    symboltable.symbol(id).fqn().to_owned().into()
}

/// Push an `InitialNoinitialPlatform` diagnostic for every `initial`
/// statement in `mod_id`, naming `module_path` as the instantiation
/// chain the statement is reachable through.  An `initial` statement
/// whose RHS location is already in `flagged` is skipped.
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

    // Memory images are gated exactly like `initial` statements: a
    // memory whose contents come from an image annotation cannot
    // exist under a `@noinitial` platform.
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

/// SymbolIds of the ModDefs a module instantiates via its `mod X of Y`
/// statements.  Unresolvable targets and non-ModDef targets are
/// skipped (they are reported elsewhere).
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

/// Build a graph of ModDef items, with edges for each `mod X of Y` statement.
/// For each edge `parent -> target`, check whether `target` can reach `parent`
/// (i.e. a back-edge).  When it can, we flag the `mod` statement as part of a cycle.
fn check_mod_cycles(builder: &mut Builder, diagnostics: &mut Vec<Diagnostic>) {
    let symboltable = builder.get_symboltable();

    // Graph vertices are SymbolIds of ModDef items.
    let mut graph: Graph<SymbolId> = Graph::new();
    let mut edges: Vec<ModEdge> = vec![];

    // Map SymbolId -> VertIndex so we can reuse existing vertices.
    let mut vertex_map: IndexMap<SymbolId, VertIndex> = IndexMap::new();
    let mut get_or_add_vert = |g: &mut Graph<SymbolId>, id: SymbolId| -> VertIndex {
        *vertex_map.entry(id).or_insert_with(|| g.add_vert(id))
    };

    for item in symboltable.items() {
        if item.kind() != SymbolKind::ModDef {
            continue;
        }
        let parent_id = item.id();
        let parent_vert = get_or_add_vert(&mut graph, parent_id);

        let location = item.location();
        let parsing = builder.get_parsing(location.package());
        let ast_node = parsing.ast_node(location.ast_node_id());

        for stmt in ast_node.children() {
            let AstNodePayload::Submodule(_submodule) = stmt.payload() else {
                continue;
            };
            let ofness_node = stmt.child(1);
            let AstNodePayload::Ofness(ofness) = ofness_node.payload() else {
                continue;
            };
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
            let target_id = target_symbol.id();
            let target_vert = get_or_add_vert(&mut graph, target_id);

            graph.add_edge(parent_vert, target_vert);
            edges.push(ModEdge {
                parent_id,
                region: stmt.region(),
                parent_vert,
                target_vert,
            });
        }
    }

    // For each edge, check if `target` can reach `parent` (back-edge detection).
    for edge in &edges {
        let Some(back_path) = graph.path(edge.target_vert, edge.parent_vert) else {
            continue;
        };
        // back_path goes target -> ... -> parent (inclusive of parent).
        // The cycle is: parent, target, ..., parent.
        // Drop the duplicate trailing parent for the FQN list.
        let mut cycle_ids: Vec<SymbolId> = vec![edge.parent_id];
        for vi in back_path.iter().take(back_path.len().saturating_sub(1)) {
            cycle_ids.push(graph[*vi]);
        }
        let cycle_fqns: Vec<BString> = cycle_ids
            .iter()
            .map(|id| symboltable.symbol(*id).fqn().to_owned().into())
            .collect();

        diagnostics.push(Diagnostic::new(
            edge.region.clone(),
            diagnostics::ModuleCycle {
                module_cycle: cycle_fqns,
            },
        ));
    }
}

/// Check that every `:=:` socket connection connects two instances of
/// the *same* mono socket: the same socketdef instantiated at the same
/// type arguments (PLANv2 §6).  Two instances of the same socketdef
/// with different arguments are different mono sockets and do not
/// connect; the diagnostic names both instantiations and points at the
/// connection.
fn check_socket_connections(
    builder: &mut Builder,
    items: &[Symbol],
    diagnostics: &mut Vec<Diagnostic>,
) {
    let item_ids: Vec<SymbolId> = items
        .iter()
        .filter(|item| item.kind == SymbolKind::ModDef)
        .map(|item| item.id())
        .collect();
    for item in item_ids {
        let location = builder.get_symboltable().symbol(item).location();
        let parsing = builder.get_parsing(location.package());
        let node = parsing.ast_node(location.ast_node_id());
        check_connection_nodes(builder, item, &node, None, diagnostics);
    }
}

/// Recursively walk `node`'s statement tree, tracking the `it`-context
/// (the dotted instance name of the enclosing submodule), checking
/// every `BidirectionalDriver`.
fn check_connection_nodes(
    builder: &mut Builder,
    item: SymbolId,
    node: &crate::syntax::ast::AstNode<'_>,
    it_context: Option<&bstr::BStr>,
    diagnostics: &mut Vec<Diagnostic>,
) {
    use crate::syntax::payload::AstNodePayload;

    match node.payload() {
        AstNodePayload::BidirectionalDriver => {
            let parsing = node.parsing();
            let lhs = node.child(0);
            let rhs = node.child(1);
            let lhs_path = lhs
                .path()
                .map(|p| resolve_it_path_to_owned(parsing.string(p), it_context));
            let rhs_path = rhs
                .path()
                .map(|p| resolve_it_path_to_owned(parsing.string(p), it_context));
            if let (Some(lhs_path), Some(rhs_path)) = (lhs_path, rhs_path) {
                let element_analysis = builder.get_element_analysis(item);
                let lhs_component = element_analysis
                    .resolve_dotted(lhs_path.as_bstr())
                    .and_then(|id| element_analysis.component(id));
                let rhs_component = element_analysis
                    .resolve_dotted(rhs_path.as_bstr())
                    .and_then(|id| element_analysis.component(id));
                let is_net = |component: &Option<&crate::analysis::element::Element>| {
                    component
                        .map(|component| component.component_kind().is_net())
                        .unwrap_or(false)
                };
                if is_net(&lhs_component) && is_net(&rhs_component) {
                    let lhs_typ = lhs_component.and_then(|component| component.typ().cloned());
                    let rhs_typ = rhs_component.and_then(|component| component.typ().cloned());
                    if let (Some(lhs_typ), Some(rhs_typ)) = (lhs_typ, rhs_typ) {
                        if lhs_typ != rhs_typ {
                            diagnostics.push(Diagnostic::new(
                                node.region(),
                                diagnostics::WrongType {
                                    expected: crate::types::render::render_type_in_package(
                                        builder.db(),
                                        node.region().package(),
                                        &lhs_typ,
                                    )
                                    .into(),
                                    actual: crate::types::render::render_type_in_package(
                                        builder.db(),
                                        node.region().package(),
                                        &rhs_typ,
                                    )
                                    .into(),
                                },
                            ));
                        }
                    }
                }
                let lhs_socket = resolve_mono_socket(builder, item, lhs_path.as_bstr());
                let rhs_socket = resolve_mono_socket(builder, item, rhs_path.as_bstr());
                if let (Some(lhs_socket), Some(rhs_socket)) = (lhs_socket, rhs_socket) {
                    if lhs_socket.socketdef != rhs_socket.socketdef
                        || lhs_socket.args != rhs_socket.args
                    {
                        diagnostics.push(Diagnostic::new(
                            node.region(),
                            diagnostics::SocketConnectMismatch {
                                lhs: lhs_socket.rendered,
                                rhs: rhs_socket.rendered,
                            },
                        ));
                    }
                }
            }
            return;
        }
        AstNodePayload::Submodule(submodule) => {
            // Recurse into the It-block body, using the submodule
            // instance name as the new `it`-context so `it.foo` paths
            // inside resolve to the instance.
            let parsing = node.parsing();
            let name = parsing.string(submodule.name.text);
            let new_context = match it_context {
                Some(ctx) => {
                    let mut joined = bstr::BString::from(ctx);
                    joined.push(b'.');
                    joined.extend_from_slice(name);
                    joined
                }
                None => bstr::BString::from(name),
            };
            for child in node.children() {
                if matches!(child.payload(), AstNodePayload::It) {
                    let block = &child.children()[0];
                    for stmt in block.children() {
                        check_connection_nodes(builder, item, &stmt, Some(new_context.as_bstr()), diagnostics);
                    }
                }
            }
            return;
        }
        _ => {}
    }

    for child in node.children() {
        check_connection_nodes(builder, item, &child, it_context, diagnostics);
    }
}

/// A socket instance resolved at a `:=:` connection side, together
/// with its mono identity: the socketdef and its type arguments
/// (composed through the enclosing submodule instances).
pub(crate) struct MonoSocket {
    socketdef: SymbolId,
    args: Vec<crate::types::Type>,
    rendered: BString,
}

/// Resolve one `:=:` side path (already it-rewritten) to its mono
/// socket: walk the instance prefix through submodule statements
/// (composing written type arguments with the enclosing instance's
/// arguments), then find the socket instance named by the last path
/// segment in the innermost module.
pub(crate) fn resolve_mono_socket(
    builder: &mut Builder,
    item: SymbolId,
    path: &bstr::BStr,
) -> Option<MonoSocket> {
    use crate::syntax::payload::AstNodePayload;
    use crate::types::substitute::substitute;

    let path = fold_self(path);
    let segments: Vec<&[u8]> = path.split(|b| *b == b'.').collect();
    let (socket_name, instance_segments) = segments.split_last()?;

    let symboltable = builder.get_symboltable();

    // Walk the instance prefix through submodule statements, composing
    // each instance's written arguments with the enclosing environment.
    let mut current_moddef = item;
    let mut env: Vec<crate::types::Type> = vec![];
    for instance_name in instance_segments {
        let location = symboltable.symbol(current_moddef).location();
        let parsing = builder.get_parsing(location.package());
        let def_node = parsing.ast_node(location.ast_node_id());
        let sub_stmt = def_node.children().into_iter().find(|stmt| {
            matches!(
                stmt.payload(),
                AstNodePayload::Submodule(submodule)
                    if parsing.string(submodule.name.text) == *instance_name
            )
        })?;
        let (target_symbol, written_args) =
            crate::types::typedef::instantiation_target(builder, &sub_stmt)?;
        env = written_args
            .iter()
            .map(|arg| substitute(arg, &env))
            .collect();
        current_moddef = target_symbol.id();
    }

    // Find the socket instance in the innermost module.
    let location = symboltable.symbol(current_moddef).location();
    let parsing = builder.get_parsing(location.package());
    let def_node = parsing.ast_node(location.ast_node_id());
    let socket_stmt = def_node.children().into_iter().find(|stmt| {
        matches!(
            stmt.payload(),
            AstNodePayload::Socket(socket) if parsing.string(socket.name) == socket_name
        )
    })?;
    let (socket_symbol, written_args) =
        crate::types::typedef::instantiation_target(builder, &socket_stmt)?;
    let args: Vec<crate::types::Type> = written_args
        .iter()
        .map(|arg| substitute(arg, &env))
        .collect();

    let params = crate::types::typedef::params_of_item(builder, &socket_symbol);
    let rendered = crate::types::render::render_mono_item_in_package(
        builder.db(),
        symboltable.symbol(current_moddef).location().package(),
        socket_symbol.id(),
        &params,
        &args,
    );

    Some(MonoSocket {
        socketdef: socket_symbol.id(),
        args,
        rendered: rendered.into(),
    })
}

/// Check that no `ext mod` declares generic parameters: ext mods never
/// support generics (they parameterize through `@parameter`
/// annotations instead).  This is a hard rule, not a missing feature.
fn check_ext_mod_generics(
    builder: &mut Builder,
    items: &[Symbol],
    diagnostics: &mut Vec<Diagnostic>,
) {
    for item in items {
        if item.kind != SymbolKind::ModDef {
            continue;
        }
        let location = item.location();
        let parsing = builder.get_parsing(location.package());
        let node = parsing.ast_node(location.ast_node_id());
        let AstNodePayload::ModDef(moddef) = node.payload() else { continue };
        if !moddef.is_ext {
            continue;
        }
        let Some(decl) = crate::types::typedef::generics_decl_of(&node) else {
            continue;
        };
        diagnostics.push(Diagnostic::new(
            decl.region(),
            diagnostics::ExtModGenerics {
                item: item.fqn().to_owned(),
            },
        ));
    }
}



/// Validate every `@image`/`@image_hex`/`@image_inline` memory
/// annotation: the file must exist and parse (for the file-based
/// kinds), and hold no more words than the declared depth (shorter
/// images are fine: the rest reads as unspecified).  Element widths
/// above 64 bits are not supported (hex parsing is `u64`-based).
fn check_memory_images(
    builder: &mut Builder,
    items: &[Symbol],
    diagnostics: &mut Vec<Diagnostic>,
) {
    for item in items {
        if item.kind() != SymbolKind::ModDef {
            continue;
        }
        let element_analysis = builder.get_element_analysis(item.id());
        let location = item.location();
        let parsing = builder.get_parsing(location.package());
        for id in element_analysis.components() {
            let component = element_analysis.component(id).unwrap();
            if component.component_kind() != crate::common::ComponentKind::Memory {
                continue;
            }
            let Some(depth) = component.depth() else { continue };
            let Some((kind, image_arg, arg_region)) =
                memory_image_annotation(
                    &parsing,
                    &parsing.ast_node(component.location().ast_node_id()),
                )
            else {
                continue;
            };
            let elem_width = match component.typ() {
                Some(crate::types::Type::Word(width)) => *width,
                _ => continue,
            };
            if elem_width > 64 {
                diagnostics.push(Diagnostic::new(
                    arg_region,
                    diagnostics::MemoryImageNotSupported {
                        component: element_analysis.path_string(id),
                        reason: format!(
                            "element widths above 64 bits are not supported for images in v1 (Word[{elem_width}])"
                        ).into(),
                    },
                ));
                continue;
            }
            // The image's bytes: an `@image_inline` literal carries
            // its own (escape-decoded) bytes; the file-based kinds are
            // read from disk, relative to the project root.  A file
            // that cannot be read is not diagnosed here: whether an
            // image can be loaded is a build-time check, so a missing
            // file compiles and the content checks below are skipped.
            let image = MemoryImage::resolve(
                builder.db().project_root(),
                kind,
                image_arg.as_bstr(),
            );
            let image_bytes: bstr::BString = match image.bytes() {
                Ok(bytes) => bytes,
                Err(_) => continue,
            };
            let words = match kind {
                MemoryImageKind::Hex => {
                    let text = String::from_utf8_lossy(&image_bytes);
                    match memory_image::parse_hex_image(&text, elem_width) {
                        Ok(words) => words,
                        Err(reason) => {
                            diagnostics.push(Diagnostic::new(
                                arg_region,
                                diagnostics::MemoryImageNotSupported {
                                    component: element_analysis.path_string(id),
                                    reason: reason.into(),
                                },
                            ));
                            continue;
                        }
                    }
                }
                MemoryImageKind::Raw
                | MemoryImageKind::Inline => {
                    match memory_image::parse_raw_image(&image_bytes, elem_width) {
                        Some(words) => words,
                        None => {
                            diagnostics.push(Diagnostic::new(
                                arg_region,
                                diagnostics::MemoryImageNotSupported {
                                    component: element_analysis.path_string(id),
                                    reason: "raw binary images need an element width of at most 64 bits in v1"
                                        .into(),
                                },
                            ));
                            continue;
                        }
                    }
                }
            };
            if words.len() as u32 > depth {
                diagnostics.push(Diagnostic::new(
                    arg_region,
                    diagnostics::MemoryImageTooLong {
                        component: element_analysis.path_string(id),
                        path: image_arg,
                        depth,
                    },
                ));
            }
        }
    }
}

/// Validate every `@memory_style` memory annotation.
///
/// The value must be `"block"` or `"ff"` (`"distributed"` is
/// deliberately not accepted: on iCE40 it is a hard Yosys error with no
/// fallback, so Virdant never emits it).  `"block"` is rejected on a
/// memory that is read combinationally — block RAM cannot serve
/// asynchronous reads, so Yosys's mapping would fail with its late,
/// location-free `no valid mapping found` error; this check turns that
/// into a source-level diagnostic anchored at the annotation.
///
/// `"block"` on a write-site-less memory (a ROM) is permitted: it
/// overrides the sparse-ROM auto-logic default, and a dense ROM may be
/// cheaper in block RAM.
fn check_memory_styles(
    builder: &mut Builder,
    items: &[Symbol],
    diagnostics: &mut Vec<Diagnostic>,
) {
    for item in items {
        if item.kind() != SymbolKind::ModDef {
            continue;
        }
        let element_analysis = builder.get_element_analysis(item.id());
        let dependency_graph = builder.get_dependency_graph(item.id());
        let location = item.location();
        let parsing = builder.get_parsing(location.package());
        // Component paths by id, to name the combinational readers in
        // diagnostics.
        let mut paths: IndexMap<crate::analysis::element::ElementId, BString> =
            IndexMap::new();
        for id in element_analysis.components() {
            paths.insert(id, element_analysis.path_string(id));
        }
        for id in element_analysis.components() {
            let component = element_analysis.component(id).unwrap();
            if component.component_kind() != crate::common::ComponentKind::Memory {
                continue;
            }
            let Some((value, arg_region)) = memory_style_annotation(
                &parsing,
                &parsing.ast_node(component.location().ast_node_id()),
            ) else {
                continue;
            };
            let Some(style) = MemoryStyle::from_annotation_value(value.as_bstr()) else {
                diagnostics.push(Diagnostic::new(
                    arg_region,
                    diagnostics::MemoryStyleInvalid {
                        component: element_analysis.path_string(id),
                        value,
                    },
                ));
                continue;
            };
            if style != MemoryStyle::Block {
                continue;
            }
            // Combinational readers: every dependency edge pointing at
            // this memory with combinational kind.  A read inside a
            // clocked driver (`on`/`when clock`) is a sequential edge —
            // a synchronous read port, which block RAM serves; a read
            // in any combinational driver (`it := mem[addr]`, guards of
            // combinational drivers, platform `default` expressions) is
            // an asynchronous read port, which it cannot.
            let memory_id = id;
            let readers: Vec<BString> = dependency_graph
                .edges()
                .iter()
                .flat_map(|(reader, edges)| {
                    edges
                        .iter()
                        .filter(|edge| {
                            edge.dependee == memory_id
                                && edge.kind == crate::analysis::dependency::EdgeKind::Combinational
                        })
                        .map(move |_| *reader)
                })
                .map(|reader| paths.get(&reader).cloned().unwrap_or_else(|| BString::from("?")))
                .collect();
            if !readers.is_empty() {
                diagnostics.push(Diagnostic::new(
                    arg_region,
                    diagnostics::MemoryStyleBlockAsyncRead {
                        component: element_analysis.path_string(id),
                        readers,
                    },
                ));
            }
        }
    }
}
