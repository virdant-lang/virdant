use bstr::BStr;
use bstr::ByteSlice;
use indexmap::IndexMap;
use indexmap::IndexSet;

use crate::analysis::symbols::{Symbol, SymbolKind};
use crate::common::source::{LineCol, Region, Span};
use crate::db::Builder;
use crate::diagnostics::{self, Diagnostic};
use crate::package::PackageId;
use crate::syntax::payload::AstNodePayload;
use crate::syntax::token::KEYWORDS;

pub(super) fn check(
    builder: &mut Builder,
    package: PackageId,
    diagnostics: &mut Vec<Diagnostic>,
) {
    check_package_names(builder, package, diagnostics);
    check_annotations(builder, package, diagnostics);
    check_unused_imports(builder, package, diagnostics);
    check_qualified_references(builder, package, diagnostics);

    let symboltable = builder.get_symboltable();
    let items: Vec<Symbol> = symboltable.items_in(package);

    check_builtin_modifier(builder, &items, diagnostics);
    check_builtin_name_shadowing(builder, &items, diagnostics);
    check_socketdef_domains(builder, &items, diagnostics);
    check_socketdef_and_platform_on_clauses(builder, &items, diagnostics);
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
