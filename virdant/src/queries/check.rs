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

struct ModEdge {
    parent_id: SymbolId,
    region: Region,
    parent_vert: VertIndex,
    target_vert: VertIndex,
}

fn package_name_is_keyword(name: &str) -> bool {
    KEYWORDS.contains(&name)
}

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

fn check_annotations(builder: &mut Builder, package: PackageId, diagnostics: &mut Vec<Diagnostic>) {
    let parsing = builder.get_parsing(package);
    check_annotations_in(&parsing.root(), &parsing, diagnostics);
}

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
            if *is_async {
                continue;
            }
            if let Some(on_path) = on_path {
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

    check_mod_cycles(builder, &mut diagnostics);

    check_platform_noinitial(builder, &mut diagnostics);

    diagnostics.extend(builder.get_combinational_cycle_check().iter().cloned());

    Arc::new(diagnostics)
}

pub(crate) fn check_package(builder: &mut Builder, package: PackageId) -> Arc<Vec<Diagnostic>> {
    let mut diagnostics = vec![];

    diagnostics.extend(builder.get_parsing(package).diagnostics());

    check_package_names(builder, package, &mut diagnostics);
    check_annotations(builder, package, &mut diagnostics);
    check_unused_imports(builder, package, &mut diagnostics);
    check_qualified_references(builder, package, &mut diagnostics);

    let symboltable = builder.get_symboltable();
    let items: Vec<Symbol> = symboltable.items_in(package);

    check_builtin_modifier(builder, &items, &mut diagnostics);
    check_builtin_name_shadowing(builder, &items, &mut diagnostics);
    check_socketdef_domains(builder, &items, &mut diagnostics);
    check_socketdef_and_platform_on_clauses(builder, &items, &mut diagnostics);

    check_terminator_style(builder, &items, &mut diagnostics);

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

    check_default_clause_placement(builder, &items, &mut diagnostics);

    check_duplicate_enum_values(builder, &items, &mut diagnostics);

    check_enum_partially_specified(builder, &items, &mut diagnostics);

    check_enum_payload_enumerants(builder, &items, &mut diagnostics);

    check_enum_unknown_width(builder, &items, &mut diagnostics);

    check_generic_param_kinds(builder, &items, &mut diagnostics);

    check_socket_connections(builder, &items, &mut diagnostics);

    check_ext_mod_generics(builder, &items, &mut diagnostics);

    check_platform_outgoing_kinds(builder, &items, &mut diagnostics);

    check_memory_images(builder, &items, &mut diagnostics);

    check_memory_styles(builder, &items, &mut diagnostics);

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

#[derive(Clone, Copy, PartialEq, Eq)]
enum ScopeOwner {
    Arm,
    Let,
}

#[derive(Clone, Copy)]
enum ScopeViolation {
    BlockInExpression,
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

fn check_terminator_body(
    body: &crate::syntax::ast::AstNode<'_>,
    is_expression: bool,
    owner: ScopeOwner,
    diagnostics: &mut Vec<Diagnostic>,
) {
    let block_children = body.children();
    let single_child = block_children.first();
    let is_single_scope_form = single_child.is_some_and(|c| {
        matches!(
            c.payload(),
            AstNodePayload::If | AstNodePayload::Match | AstNodePayload::Let
        )
    });
    let is_single_expr_block =
        single_child.is_some_and(|c| c.is_expr()) && !is_single_scope_form;

    match body.payload() {
        AstNodePayload::ArmBlock => {
            if is_single_scope_form {
            } else if is_expression {
                if is_single_expr_block || owner == ScopeOwner::Let {
                    diagnostics.push(Diagnostic::new(
                        body.region(),
                        scope_violation_payload(owner, ScopeViolation::BlockInExpression),
                    ));
                }
            } else if is_single_expr_block {
                diagnostics.push(Diagnostic::new(
                    body.region(),
                    scope_violation_payload(owner, ScopeViolation::ValueInStatement),
                ));
            }
        }
        AstNodePayload::If | AstNodePayload::Match | AstNodePayload::Let => {}
        _ if body.is_expr() && !is_expression => {
            diagnostics.push(Diagnostic::new(
                body.region(),
                scope_violation_payload(owner, ScopeViolation::ValueInStatement),
            ));
        }
        _ => {}
    }
}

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

fn check_platform_noinitial(builder: &mut Builder, diagnostics: &mut Vec<Diagnostic>) {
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

fn check_mod_cycles(builder: &mut Builder, diagnostics: &mut Vec<Diagnostic>) {
    let symboltable = builder.get_symboltable();

    let mut graph: Graph<SymbolId> = Graph::new();
    let mut edges: Vec<ModEdge> = vec![];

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

    for edge in &edges {
        let Some(back_path) = graph.path(edge.target_vert, edge.parent_vert) else {
            continue;
        };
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

pub(crate) struct MonoSocket {
    socketdef: SymbolId,
    args: Vec<crate::types::Type>,
    rendered: BString,
}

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
