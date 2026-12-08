//! Platform items: accessors for reading platform data (`@fpga`,
//! `@part`, `@pin`, `@period_ns`), resolution of a module's `for`
//! clause, and the per-module exact port match.  Platforms are
//! unvalidated data: these are plain functions over the platform
//! item's AST, not queries, and nothing here validates annotation
//! values or cardinalities (OVERVIEW Decision 13).

use bstr::{BStr, BString};
use bstr::ByteSlice;

use crate::analysis::location::Location;
use crate::analysis::ports::Port;
use crate::analysis::symbols::{SymbolId, SymbolKind};
use crate::common::{ComponentKind, PortDir};
use crate::db::Builder;
use crate::diagnostics;
use crate::diagnostics::Diagnostic;
use crate::syntax::ast::item_children;
use crate::syntax::ast::AnnotationValue;
use crate::syntax::payload::AstNodePayload;
use crate::types::Type;

/// A platform port with its declaration location and, for `outgoing`
/// ports carrying one, the location of the `default <EXPR>` expression.
#[derive(Debug, Clone)]
pub struct PlatformPortInfo {
    pub name: BString,
    pub dir: PortDir,
    pub typ: Option<Type>,
    /// Whether the port was declared `async`.
    pub is_async: bool,
    /// The path written in the port's `on <CLOCK>` clause, if any.
    pub on_path: Option<BString>,
    /// Location of the port's declaration statement in the platform.
    pub location: Location,
    /// Location of the `default <EXPR>` expression, for `outgoing`
    /// ports that declare one.
    pub default_expr: Option<Location>,
}

/// Every `incoming`/`outgoing` port of a platform, in declaration
/// order, with its declaration location and default-expression
/// location. Used by component analysis to synthesize ports a module
/// bound to the platform does not declare.
pub fn platform_ports_detailed(
    builder: &mut Builder,
    platform_id: SymbolId,
) -> Vec<PlatformPortInfo> {
    let mut result = vec![];
    let symboltable = builder.get_symboltable();
    let symbol = symboltable.symbol(platform_id);
    debug_assert_eq!(symbol.kind(), SymbolKind::Platform);

    let package = symbol.location().package();
    let parsing = builder.get_parsing(package);
    let node = parsing.ast_node(symbol.location().ast_node_id());

    for child in item_children(&node) {
        let AstNodePayload::Component(component) = child.payload() else { continue };
        let dir = match component.kind {
            ComponentKind::Incoming => PortDir::Input,
            ComponentKind::Outgoing => PortDir::Output,
            // `outgoing wire`/`outgoing reg` are not allowed in
            // platform definitions (`PlatformWireRegPort`, checked in
            // `queries/check.rs`); such declarations are skipped here.
            // A module's `outgoing wire`/`outgoing reg` port still
            // satisfies a platform's plain `outgoing` port: the port
            // match compares directions only.
            _ => continue,
        };
        let typ_node = match child.typ() {
            Some(typ_node) => typ_node,
            None => continue,
        };
        let typ = builder.get_type_at(typ_node.location());
        let default_expr = child.default_expr().map(|expr| expr.location());
        let on_path = child
            .on_clause()
            .and_then(|on| on.path())
            .map(|interned| parsing.string(interned).to_owned());
        result.push(PlatformPortInfo {
            name: parsing.string(component.name.text).to_owned(),
            dir,
            typ,
            is_async: component.is_async,
            on_path,
            location: child.location(),
            default_expr,
        });
    }
    result
}

/// Does this platform carry a bare `@noinitial` annotation?
///
/// `@noinitial` marks the platform as forbidding `initial` statements:
/// every module reachable through the module hierarchy from a top
/// module bound (`for`) to this platform must not contain any
/// `initial` statements (checked in `queries/check.rs`).
pub fn platform_noinitial(builder: &mut Builder, symbol_id: SymbolId) -> bool {
    let symboltable = builder.get_symboltable();
    let symbol = symboltable.symbol(symbol_id);
    debug_assert_eq!(symbol.kind(), SymbolKind::Platform);

    let package = symbol.location().package();
    let parsing = builder.get_parsing(package);
    let node = parsing.ast_node(symbol.location().ast_node_id());
    node.annotations().iter().any(|annotation| {
        annotation
            .annotation_name()
            .map(|name| parsing.string(name) == BStr::new("noinitial"))
            .unwrap_or(false)
    })
}

pub fn platform_fpga(builder: &mut Builder, symbol_id: SymbolId) -> Option<BString> {
    first_str(builder, symbol_id, "fpga")
}

pub fn platform_part(builder: &mut Builder, symbol_id: SymbolId) -> Option<BString> {
    first_str(builder, symbol_id, "part")
}

fn first_str(builder: &mut Builder, symbol_id: SymbolId, name: &str) -> Option<BString> {
    let symboltable = builder.get_symboltable();
    let symbol = symboltable.symbol(symbol_id);
    debug_assert_eq!(symbol.kind(), SymbolKind::Platform);

    let package = symbol.location().package();
    let parsing = builder.get_parsing(package);
    let node = parsing.ast_node(symbol.location().ast_node_id());
    match node.annotation_values(&parsing, name).into_iter().next() {
        Some(AnnotationValue::Str(value)) => Some(value),
        _ => None,
    }
}

/// (port name, pin string) for every `Incoming`/`Outgoing` port
/// carrying a `@pin` annotation.
pub fn platform_pins(builder: &mut Builder, symbol_id: SymbolId) -> Vec<(BString, BString)> {
    platform_ports(builder, symbol_id, |parsing, child, port_name| {
        let Some(value) = child
            .annotation_values(parsing, "pin")
            .into_iter()
            .next()
        else { return None; };
        Some((port_name, pin_value_to_string(value)))
    })
}

/// (port name, pin string, period_ns) for every Clock-typed incoming
/// port carrying both a `@pin` and a `@period_ns` annotation.
pub fn platform_clocks(builder: &mut Builder, symbol_id: SymbolId)
    -> Vec<(BString, BString, f64)>
{
    platform_ports(builder, symbol_id, |parsing, child, port_name| {
        if !is_clock_port(parsing, child) {
            return None;
        }
        let Some(pin) = child
            .annotation_values(parsing, "pin")
            .into_iter()
            .next()
        else { return None; };
        let Some(value) = child
            .annotation_values(parsing, "period_ns")
            .into_iter()
            .next()
        else { return None; };
        let Some(period_ns) = period_value_to_f64(value) else { return None; };
        Some((port_name, pin_value_to_string(pin), period_ns))
    })
}

/// (clock port name, pin, period_ns) for every Clock-typed incoming
/// port carrying a `@period_ns` annotation.
///
/// Unlike [`platform_clocks`], the `@pin` is *optional*: virtual
/// platforms (`virt::Virt`, `virt::VirtVga`) declare clock periods
/// but no pins.  Ports without a `@period_ns` are skipped.  Used by
/// `vir build` to emit `build/virmanifest.json`.
pub fn platform_clock_meta(
    builder: &mut Builder,
    symbol_id: SymbolId,
) -> Vec<(BString, Option<BString>, Option<f64>)> {
    platform_ports(builder, symbol_id, |parsing, child, port_name| {
        if !is_clock_port(parsing, child) {
            return None;
        }
        let pin = child
            .annotation_values(parsing, "pin")
            .into_iter()
            .next()
            .map(pin_value_to_string);
        let period = child
            .annotation_values(parsing, "period_ns")
            .into_iter()
            .next()
            .and_then(period_value_to_f64);
        if period.is_none() {
            return None;
        }
        Some((port_name, pin, period))
    })
}

/// The platform's port list, in declaration order.  A public
/// manifest-data accessor: the `get_ports_of` database getter is
/// crate-private, but external tools (`vir build` →
/// `build/virmanifest.json`) read the platform through these.
pub fn platform_port_list(
    builder: &mut Builder,
    symbol_id: SymbolId,
) -> std::sync::Arc<Vec<Port>> {
    builder.get_ports_of(symbol_id)
}

/// The bit width of a platform port's type (1 for `Bit`/`Clock`,
/// `n` for `Word[n]`, ...; 0 for an untyped port).  Public for the
/// same manifest-data reasons as [`platform_port_list`].
pub fn platform_port_width(
    builder: &mut Builder,
    port: &Port,
) -> crate::common::Width {
    port.typ
        .as_ref()
        .map(|typ| crate::types::width::type_width(builder, typ))
        .unwrap_or(0)
}

/// Walks the platform item's `Incoming`/`Outgoing` ports, mapping each
/// through `f`; `None` drops the port from the result.
fn platform_ports<T>(
    builder: &mut Builder,
    symbol_id: SymbolId,
    mut f: impl FnMut(&crate::syntax::parsing::Parsing, &crate::syntax::ast::AstNode<'_>, BString)
        -> Option<T>,
) -> Vec<T> {
    let mut result = vec![];
    let symboltable = builder.get_symboltable();
    let symbol = symboltable.symbol(symbol_id);
    debug_assert_eq!(symbol.kind(), SymbolKind::Platform);

    let package = symbol.location().package();
    let parsing = builder.get_parsing(package);
    let node = parsing.ast_node(symbol.location().ast_node_id());

    for child in item_children(&node) {
        let AstNodePayload::Component(component) = child.payload() else { continue };
        if !matches!(component.kind,
            ComponentKind::Incoming | ComponentKind::Outgoing)
        {
            continue;
        }
        let port_name: BString = parsing.string(component.name.text).to_owned();
        if let Some(entry) = f(&parsing, &child, port_name) {
            result.push(entry);
        }
    }
    result
}

/// Is this component node an `incoming` port of type `Clock`?
fn is_clock_port(
    parsing: &crate::syntax::parsing::Parsing,
    child: &crate::syntax::ast::AstNode<'_>,
) -> bool {
    let Some(typ_node) = child.typ() else { return false };
    let AstNodePayload::Ofness(ofness) = typ_node.child(0).payload() else {
        return false;
    };
    parsing.string(ofness.name.clone()) == b"Clock"
}

fn pin_value_to_string(value: AnnotationValue) -> BString {
    match value {
        AnnotationValue::Nat(nat) => nat.to_string().into(),
        AnnotationValue::Str(s) => s,
        AnnotationValue::Bool(b) => b.to_string().into(),
    }
}

fn period_value_to_f64(value: AnnotationValue) -> Option<f64> {
    match value {
        AnnotationValue::Nat(nat) => Some(nat as f64),
        AnnotationValue::Str(s) => s.to_str_lossy().parse::<f64>().ok(),
        AnnotationValue::Bool(b) => Some(if b { 1.0 } else { 0.0 }),
    }
}

/// Resolve a module's `for` clause to the platform item's symbol.
///
/// - `Ok(None)`: no `for` clause, or the module is an `ext` mod (no
///   ports to match, no meaningful binding).
/// - `Err(diagnostic)`: the clause names an unresolvable item
///   (`UnresolvedItem`) or a non-platform item (`ExpectedPlatform`).
/// - `Ok(Some(platform_symbol_id))`: the clause resolved to a
///   platform.
fn resolve_platform_for(
    builder: &mut Builder,
    moddef_symbol_id: SymbolId,
) -> Result<Option<SymbolId>, Diagnostic> {
    let symboltable = builder.get_symboltable();
    let symbol = symboltable.symbol(moddef_symbol_id);
    debug_assert_eq!(symbol.kind(), SymbolKind::ModDef);

    let package = symbol.location().package();
    let parsing = builder.get_parsing(package);
    let node = parsing.ast_node(symbol.location().ast_node_id());

    if let AstNodePayload::ModDef(mod_def) = node.payload() {
        if mod_def.is_ext {
            return Ok(None);
        }
    }

    let Some(for_node) = node.platform_for() else {
        return Ok(None);
    };
    let AstNodePayload::Ofness(ofness) = for_node.payload() else {
        return Ok(None);
    };

    let symboltable = builder.get_symboltable();

    let name: BString = parsing.string(ofness.name).to_owned();
    let platform_symbol = match ofness.package {
        Some(pkg) => {
            let packages = builder.get_packages();
            let pkg_id = packages.id(parsing.string(pkg));
            pkg_id.and_then(|pkg_id| symboltable.resolve_item(name.as_bstr(), pkg_id).cloned())
        }
        None => {
            // Bare name: the defining package only (builtin names resolve
            // in the builtin package); imports enable only qualified
            // references.
            symboltable.resolve_item(name.as_bstr(), package).cloned()
        }
    };

    let Some(platform_symbol) = platform_symbol else {
        return Err(Diagnostic::new(
            for_node.region(),
            diagnostics::UnresolvedItem {
                item: name,
            },
        ));
    };

    if platform_symbol.kind() != SymbolKind::Platform {
        return Err(Diagnostic::new(
            for_node.region(),
            diagnostics::ExpectedPlatform {
                item: platform_symbol.name().to_owned(),
            },
        ));
    }

    let mut pub_diagnostics = vec![];
    crate::queries::pubcheck::check_item_reference(
        builder,
        &platform_symbol,
        package,
        for_node.region(),
        &mut pub_diagnostics,
    );
    if let Some(diagnostic) = pub_diagnostics.into_iter().next() {
        return Err(diagnostic);
    }

    Ok(Some(platform_symbol.id()))
}

/// The platform-port obligation of one module (`PlatformFor` query
/// result): which platform its `for` clause resolved to, and which of
/// that platform's ports the module must still declare itself.
///
/// A platform port counts as satisfied only when the module declares
/// a port of that path in its own body — a declared (non-synthetic)
/// element whose kind `is_port()`.  Synthetic ports (the platform
/// ports `ElementAnalysis` inherits on the module's behalf) are
/// excluded by construction, so `missing` is exactly the set of
/// ports the "add missing platform ports" quickfix should offer.
/// It is also the set `ElementAnalysis` will synthesize as synthetic
/// elements, except that synthesis additionally skips `Bidir` and
/// default-less `outgoing` ports (which cannot be synthesized).
///
/// `platform` is `None` — and `missing` empty — when the module has
/// no `for` clause, is an `ext` mod, or its clause does not resolve;
/// the resolution diagnostic itself is carried by `PlatformFor`.
#[derive(Debug, Clone)]
pub struct PortRequirement {
    pub platform: Option<SymbolId>,
    pub missing: Vec<Port>,
}

pub(crate) fn build_platform_for(
    builder: &mut Builder,
    moddef_symbol_id: SymbolId,
) -> Result<Option<SymbolId>, Diagnostic> {
    resolve_platform_for(builder, moddef_symbol_id)
}

pub(crate) fn build_required_ports(
    builder: &mut Builder,
    moddef_symbol_id: SymbolId,
) -> std::sync::Arc<PortRequirement> {
    let platform_id = match builder.get_platform_for(moddef_symbol_id) {
        Ok(Some(platform_id)) => platform_id,
        Ok(None) | Err(_) => {
            return std::sync::Arc::new(PortRequirement {
                platform: None,
                missing: vec![],
            })
        }
    };

    let platform_ports = builder.get_ports_of(platform_id);
    let element_analysis = builder.get_element_analysis(moddef_symbol_id);
    let declared_port_paths: Vec<BString> = element_analysis
        .components()
        .iter()
        .filter_map(|&id| element_analysis.component(id))
        .filter(|element| {
            !element.synthetic() && element.component_kind().is_port()
        })
        .map(|element| element_analysis.path_string(element.id()))
        .collect();

    let missing = platform_ports
        .iter()
        .filter(|platform_port| {
            !declared_port_paths.iter().any(|path| path == &platform_port.path)
        })
        .cloned()
        .collect::<Vec<Port>>();

    std::sync::Arc::new(PortRequirement {
        platform: Some(platform_id),
        missing,
    })
}

/// The exact port match for one module (Decision 5): every module port
/// must have a same-name, same-direction, same-type platform port, and
/// vice versa.
pub fn check_platform_ports_for(
    builder: &mut Builder,
    moddef_symbol_id: SymbolId,
    diagnostics: &mut Vec<Diagnostic>,
) {
    let platform_id = match builder.get_platform_for(moddef_symbol_id) {
        Ok(Some(platform_id)) => platform_id,
        Ok(None) => return,
        Err(diagnostic) => {
            diagnostics.push(diagnostic);
            return;
        }
    };

    let module_ports = builder.get_ports_of(moddef_symbol_id);
    let platform_ports = builder.get_ports_of(platform_id);

    let symboltable = builder.get_symboltable();
    let platform_name: BString = symboltable.symbol(platform_id).name().to_owned().into();
    let module_package = symboltable.symbol(moddef_symbol_id).location().package();
    let module_parsing = builder.get_parsing(module_package);
    let moddef_node =
        module_parsing.ast_node(symboltable.symbol(moddef_symbol_id).location().ast_node_id());

    for module_port in module_ports.iter() {
        let Some(platform_port) = platform_ports
            .iter()
            .find(|p| p.path == module_port.path)
        else {
            // The module declares a port the platform does not have.
            diagnostics.push(Diagnostic::new(
                module_port_region(builder, moddef_symbol_id, &module_port.path),
                diagnostics::PlatformExtraPort {
                    platform: platform_name.clone(),
                    port: module_port.path.clone(),
                },
            ));
            continue;
        };

        if module_port.dir != platform_port.dir {
            diagnostics.push(Diagnostic::new(
                module_port_region(builder, moddef_symbol_id, &module_port.path),
                diagnostics::PlatformPortDirMismatch {
                    port: module_port.path.clone(),
                    expected: platform_port.dir,
                    actual: module_port.dir,
                },
            ));
        }

        if module_port.typ != platform_port.typ {
            let region = module_port_region(builder, moddef_symbol_id, &module_port.path);
            let current = region.package();
            let db = builder.db();
            let render = |typ: &Type| {
                crate::types::render::render_type_in_package(db, current, typ)
            };
            diagnostics.push(Diagnostic::new(
                region,
                diagnostics::PlatformPortTypeMismatch {
                    port: module_port.path.clone(),
                    expected: render(platform_port.typ.as_ref().unwrap_or(&Type::Bit)).into(),
                    actual: render(module_port.typ.as_ref().unwrap_or(&Type::Bit)).into(),
                },
            ));
        }
    }

    for platform_port in platform_ports.iter() {
        if !module_ports.iter().any(|p| p.path == platform_port.path) {
            // The platform requires a port the module does not declare.
            diagnostics.push(Diagnostic::new(
                moddef_node.region(),
                diagnostics::PlatformMissingPort {
                    platform: platform_name.clone(),
                    port: platform_port.path.clone(),
                },
            ));
        }
    }
}

fn module_port_region(builder: &mut Builder, moddef_id: SymbolId, port_name: &BString) -> crate::common::source::Region {
    let symboltable = builder.get_symboltable();
    match symboltable.slot(moddef_id, port_name.as_bstr()) {
        Some(slot) => {
            let location = slot.location();
            builder.get_location_region(location)
        }
        None => {
            let symbol = symboltable.symbol(moddef_id);
            let location = symbol.location();
            builder.get_location_region(location)
        }
    }
}
