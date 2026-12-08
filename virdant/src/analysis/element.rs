use std::borrow::Cow;
use std::sync::Arc;

use bstr::{BStr, BString, ByteSlice};
use indexmap::{IndexMap, IndexSet};

use crate::analysis::Location;
use crate::analysis::domain::Domain;
use crate::analysis::symbols::{Symbol, SymbolId, SymbolKind};
use crate::common::source::{LineCol, Region, Span};
use crate::common::{ChannelDir, ComponentKind, Flow, PortDir, SocketRole};
use crate::db::Builder;
use crate::diagnostics::{self, Diagnostic};
use crate::package::PackageId;
use crate::syntax::ast::{AstNode, AstNodeId, if_arm_children, match_arm_children};
use crate::syntax::parsing::Parsing;
use crate::syntax::payload::AstNodePayload;
use crate::types::Type;
use crate::types::substitute::substitute;

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub struct ElementId(u32);

impl ElementId {
    pub fn index(self) -> usize {
        self.0 as usize
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum ElementKind {
    Root,
    Submodule,
    Socket,
    Component,
}

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct ElementPath(Vec<BString>);

impl std::fmt::Display for ElementPath {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        if self.0.is_empty() {
            return write!(f, "self");
        }
        let mut first = true;
        for segment in &self.0 {
            if !first {
                f.write_str(".")?;
            }
            first = false;
            f.write_str(segment.to_str_lossy().as_ref())?;
        }
        Ok(())
    }
}

impl ElementPath {
    pub fn segments(&self) -> &[BString] {
        &self.0
    }

    pub fn parent(&self) -> Option<ElementPath> {
        if self.0.is_empty() {
            None
        } else {
            Some(ElementPath(self.0[..self.0.len() - 1].to_vec()))
        }
    }

    pub fn extends(&self, prefix: &ElementPath) -> bool {
        self.0.len() >= prefix.0.len()
            && self.0[..prefix.0.len()] == prefix.0[..]
    }

    pub(crate) fn last(&self) -> Option<&BStr> {
        self.0.last().map(|segment| segment.as_bstr())
    }

    pub(crate) fn push(&mut self, segment: BString) {
        self.0.push(segment);
    }

    pub(crate) fn from_names(segments: Vec<BString>) -> ElementPath {
        ElementPath(segments)
    }
}

#[derive(Debug, Clone)]
pub struct Element {
    id: ElementId,
    kind: ElementKind,
    location: Location,
    name_region: Option<Region>,

    flow: Option<Flow>,
    component_kind: Option<ComponentKind>,
    typ: Option<Type>,
    synthetic: bool,
    default_expr: Option<Location>,
    depth: Option<u32>,
    clock: Option<BString>,
    domain: Option<Domain>,
    socket_channel: bool,
    submodule_owned: bool,

    instantiated: Option<SymbolId>,
}

impl Element {
    pub fn id(&self) -> ElementId {
        self.id
    }

    pub fn kind(&self) -> ElementKind {
        self.kind
    }

    pub fn location(&self) -> Location {
        self.location
    }

    pub fn name_region(&self) -> Option<&Region> {
        self.name_region.as_ref()
    }

    pub fn flow(&self) -> Flow {
        self.flow.expect("flow of a non-component element")
    }

    pub fn component_kind(&self) -> ComponentKind {
        self.component_kind
            .expect("component kind of a non-component element")
    }

    pub fn typ(&self) -> Option<&Type> {
        self.typ.as_ref()
    }

    pub fn synthetic(&self) -> bool {
        self.synthetic
    }

    pub fn default_expr(&self) -> Option<Location> {
        self.default_expr
    }

    pub fn depth(&self) -> Option<u32> {
        self.depth
    }

    pub fn clock(&self) -> Option<&BString> {
        self.clock.as_ref()
    }

    pub fn domain(&self) -> Option<&Domain> {
        self.domain.as_ref()
    }

    pub fn socket_channel(&self) -> bool {
        self.socket_channel
    }

    pub fn submodule_owned(&self) -> bool {
        self.submodule_owned
    }

    pub fn instantiated(&self) -> Option<SymbolId> {
        self.instantiated
    }

    pub fn can_sink(&self) -> bool {
        matches!(self.flow(), Flow::Sink | Flow::Duplex)
    }

    pub fn can_source(&self) -> bool {
        matches!(self.flow(), Flow::Source | Flow::Duplex)
    }
}

#[derive(Debug)]
pub struct ElementAnalysis {
    moddef: SymbolId,
    root: ElementId,
    elements: IndexMap<ElementId, Element>,
    canonical: IndexMap<ElementId, ElementPath>,
    children_of: IndexMap<ElementId, Vec<ElementId>>,
    parents: IndexMap<ElementId, Option<ElementId>>,

    implicit_clock: Option<ElementId>,
    clock_sources: Vec<ElementId>,
    clock_canonical: IndexMap<ElementId, ElementId>,
    platform: Option<SymbolId>,
    references: IndexMap<Location, (ElementId, ReferenceKind)>,
    diagnostics: Vec<Diagnostic>,
}

impl ElementAnalysis {

    pub fn moddef_symbol_id(&self) -> SymbolId {
        self.moddef
    }

    pub fn root(&self) -> ElementId {
        self.root
    }

    pub fn element(&self, id: ElementId) -> Option<&Element> {
        self.elements.get(&id)
    }

    pub fn component(&self, id: ElementId) -> Option<&Element> {
        self.elements
            .get(&id)
            .filter(|e| e.kind == ElementKind::Component)
    }

    pub fn is_component(&self, id: ElementId) -> bool {
        self.element(id)
            .is_some_and(|e| e.kind == ElementKind::Component)
    }

    pub fn path_of(&self, id: ElementId) -> Option<&ElementPath> {
        self.canonical.get(&id)
    }

    pub fn parent_of(&self, id: ElementId) -> Option<ElementId> {
        self.parents
            .get(&id)
            .copied()
            .flatten()
    }

    pub fn children_of(&self, id: ElementId) -> &[ElementId] {
        self.children_of
            .get(&id)
            .map(|children| children.as_slice())
            .unwrap_or(&[])
    }

    pub fn subtree(&self, id: ElementId) -> Vec<ElementId> {
        let mut out = Vec::new();
        self.walk_subtree(id, &mut out);
        out
    }

    fn walk_subtree(&self, id: ElementId, out: &mut Vec<ElementId>) {
        out.push(id);
        for &child in self.children_of(id) {
            self.walk_subtree(child, out);
        }
    }

    pub fn elements(&self) -> impl Iterator<Item = (ElementId, &Element)> {
        self.elements
            .iter()
            .map(|(id, element)| (*id, element))
    }

    pub fn components(&self) -> Vec<ElementId> {
        self.subtree(self.root)
            .into_iter()
            .filter(|&id| self.is_component(id))
            .collect()
    }

    pub fn component_at(&self, location: Location) -> Option<ElementId> {
        self.references
            .get(&location)
            .map(|(id, _)| *id)
    }

    pub fn resolve_names(&self, segments: &[BString]) -> Option<ElementId> {
        self.resolve(&ElementPath::from_names(segments.to_vec()))
    }

    pub fn type_of_names(&self, segments: &[BString]) -> Option<Type> {
        self.resolve_names(segments)
            .and_then(|id| self.component(id))
            .and_then(|e| e.typ.clone())
    }

    pub fn resolve_dotted(&self, path: &BStr) -> Option<ElementId> {
        let segments: Vec<BString> = path
            .split(|&b| b == b'.')
            .map(BString::from)
            .collect();
        self.resolve_names(&segments)
    }

    pub fn type_of_dotted(&self, path: &BStr) -> Option<Type> {
        self.resolve_dotted(path)
            .and_then(|id| self.component(id))
            .and_then(|e| e.typ.clone())
    }

    pub fn clock_canonical_by_path(&self, path: &BStr) -> Option<ElementId> {
        self.resolve_dotted(path)
            .and_then(|id| self.clock_canonical(id))
    }

    pub fn resolve_it(&self, path: &BStr, it_context: Option<&BStr>) -> Option<ElementId> {
        if path == b"it" {
            return it_context.and_then(|ctx| self.resolve_dotted(ctx));
        }
        if let Some(rest) = path.strip_prefix(b"it.") {
            let ctx = it_context?;
            let mut segments: Vec<BString> = ctx
                .split(|&b| b == b'.')
                .map(BString::from)
                .collect();
            segments.extend(rest.split(|&b| b == b'.').map(BString::from));
            return self.resolve_names(&segments);
        }
        self.resolve_dotted(path)
    }

    pub fn resolve(&self, path: &ElementPath) -> Option<ElementId> {
        let mut segments = path.segments();
        if segments.first().map(|s| s.as_bstr()) == Some(b"self".as_bstr()) {
            segments = &segments[1..];
        }
        let mut cur = self.root;
        for segment in segments {
            let mut found = None;
            for &child in self.children_of(cur) {
                if self.canonical.get(&child).and_then(|p| p.last()) == Some(segment.as_bstr()) {
                    found = Some(child);
                    break;
                }
            }
            cur = found?;
        }
        Some(cur)
    }

    pub fn path_string(&self, id: ElementId) -> BString {
        let path = self
            .canonical
            .get(&id)
            .unwrap_or_else(|| panic!("unknown ElementId {id:?}"));
        self.display_path(path)
    }

    pub fn display_path(&self, path: &ElementPath) -> BString {
        BString::from(path.to_string())
    }

    pub fn implicit_clock(&self) -> Option<ElementId> {
        self.implicit_clock
    }

    pub fn clock_count(&self) -> usize {
        self.clock_sources.len()
    }

    pub fn clock_sources(&self) -> &[ElementId] {
        &self.clock_sources
    }

    pub fn clock_canonical(&self, id: ElementId) -> Option<ElementId> {
        self.clock_canonical.get(&id).copied()
    }

    pub fn platform(&self) -> Option<SymbolId> {
        self.platform
    }

    pub fn diagnostics(&self) -> &[Diagnostic] {
        self.diagnostics.as_slice()
    }

    pub fn references(&self) -> &IndexMap<Location, (ElementId, ReferenceKind)> {
        &self.references
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Shape {
    Declared,
    SubmodulePort,
    SubmoduleChannel,
    OwnChannel,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum ReferenceKind {
    Expr,
    DriverTarget,
    Unused,
}

pub(crate) fn build_element_analysis(
    builder: &mut Builder,
    symbol_id: SymbolId,
) -> Arc<ElementAnalysis> {
    let moddef_location = builder.get_symboltable().symbol(symbol_id).location();
    let flat = build_flat_analysis(builder, symbol_id);
    Arc::new(ElementAnalysis::from_flat(flat, moddef_location))
}

#[derive(Debug)]
struct FlatAnalysis {
    moddef: SymbolId,
    components: Vec<(BString, Element)>,
    diagnostics: Vec<Diagnostic>,
    implicit_clock: Option<ElementId>,
    clock_sources: Vec<ElementId>,
    clock_canonical: IndexMap<ElementId, ElementId>,
    platform: Option<SymbolId>,
    references: IndexMap<Location, (ElementId, ReferenceKind)>,
}

impl FlatAnalysis {
    fn component(&self, id: ElementId) -> Option<&Element> {
        self.components.get(id.index()).map(|(_, element)| element)
    }

    fn path_of(&self, id: ElementId) -> Option<BString> {
        self.components.get(id.index()).map(|(path, _)| path.clone())
    }

    fn resolve(&self, path: &BStr) -> Option<Element> {
        let path = path.strip_prefix(b"self.").unwrap_or(path);
        self.components
            .iter()
            .find(|(path_, _)| path_ == path)
            .map(|(_, element)| element.clone())
    }

    fn component_at(&self, location: Location) -> Option<Element> {
        let (id, _) = self.references.get(&location)?;
        self.component(*id).cloned()
    }
}

impl ElementAnalysis {
    fn from_flat(flat: FlatAnalysis, moddef_location: Location) -> ElementAnalysis {
        let root = ElementId(0);
        let mut analysis = ElementAnalysis {
            moddef: flat.moddef,
            root,
            elements: IndexMap::new(),
            canonical: IndexMap::new(),
            children_of: IndexMap::new(),
            parents: IndexMap::new(),
            implicit_clock: None,
            clock_sources: Vec::new(),
            clock_canonical: IndexMap::new(),
            platform: None,
            references: IndexMap::new(),
            diagnostics: Vec::new(),
        };
        analysis.insert_root(moddef_location);

        let mut all_paths: IndexMap<ElementPath, ElementId> = IndexMap::new();
        all_paths.insert(ElementPath::from_names(Vec::new()), root);
        let mut flat_ids: Vec<ElementId> = Vec::new();

        for (path, element) in &flat.components {
            let segments: Vec<BString> = path
                .split(|&b| b == b'.')
                .map(BString::from)
                .collect();
            let shape = match (
                element.submodule_owned,
                element.socket_channel,
                segments.len(),
            ) {
                (false, false, 1) => Shape::Declared,
                (true, false, 2) => Shape::SubmodulePort,
                (true, true, 3) => Shape::SubmoduleChannel,
                (false, true, 2) => Shape::OwnChannel,
                _ => panic!("unexpected element shape: {path:?}"),
            };
            let id = analysis.register_shape(shape, &segments, element, &mut all_paths);
            flat_ids.push(id);
        }

        let flat_id = |id: ElementId| flat_ids[id.index()];

        analysis.implicit_clock = flat.implicit_clock.map(flat_id);
        analysis.clock_sources = flat.clock_sources.iter().map(|&id| flat_id(id)).collect();
        analysis.clock_canonical = flat
            .clock_canonical
            .iter()
            .map(|(id, source)| (flat_id(*id), flat_id(*source)))
            .collect();
        analysis.platform = flat.platform;
        analysis.references = flat
            .references
            .iter()
            .map(|(location, (id, kind))| (location.clone(), (flat_id(*id), *kind)))
            .collect();
        analysis.diagnostics = flat.diagnostics;
        let moddef_package = moddef_location.package();
        for (&id, path) in &analysis.canonical {
            if analysis.resolve(path) != Some(id) {
                let region = analysis
                    .element(id)
                    .and_then(|element| element.name_region().cloned())
                    .unwrap_or_else(|| {
                        Region::new(
                            moddef_package,
                            Span::new(LineCol::new(1, 1), LineCol::new(1, 1)),
                        )
                    });
                analysis.diagnostics.push(Diagnostic::new(
                    region,
                    diagnostics::Internal {
                        message: format!(
                            "element {id:?}'s canonical path does not re-resolve to itself"
                        )
                        .into(),
                    },
                ));
            }
        }
        analysis
    }

    fn insert_root(&mut self, location: Location) {
        let root = self.root;
        self.elements.insert(
            root,
            Element {
                id: root,
                kind: ElementKind::Root,
                location,
                name_region: None,
                flow: None,
                component_kind: None,
                typ: None,
                synthetic: false,
                default_expr: None,
                depth: None,
                clock: None,
                domain: None,
                socket_channel: false,
                submodule_owned: false,
                instantiated: None,
            },
        );
        self.canonical.insert(root, ElementPath::from_names(Vec::new()));
        self.parents.insert(root, None);
        self.children_of.insert(root, Vec::new());
    }

    fn insert(
        &mut self,
        parent: ElementId,
        path: ElementPath,
        element: Element,
    ) -> ElementId {
        let id = element.id;
        debug_assert_eq!(id, ElementId(self.elements.len() as u32));
        self.elements.insert(id, element);
        self.canonical.insert(id, path.clone());
        self.parents.insert(id, Some(parent));
        self.children_of.entry(parent).or_default().push(id);
        self.children_of.entry(id).or_default();
        id
    }

    fn ensure_prefix(
        &mut self,
        parent: ElementId,
        name: &BString,
        kind: ElementKind,
        template: &Element,
        all_paths: &mut IndexMap<ElementPath, ElementId>,
    ) -> ElementId {
        let mut path = self.canonical.get(&parent).unwrap().clone();
        path.push(name.clone());
        if let Some(&existing) = all_paths.get(&path) {
            debug_assert_eq!(
                self.element(existing).map(|e| e.kind()),
                Some(kind),
                "path {:?} reused across different element kinds",
                self.display_path(&path),
            );
            return existing;
        }
        let id = ElementId(self.elements.len() as u32);
        let element = Element {
            id,
            kind,
            location: template.location,
            name_region: template.name_region.clone(),
            flow: None,
            component_kind: None,
            typ: None,
            synthetic: false,
            default_expr: None,
            depth: None,
            clock: None,
            domain: None,
            socket_channel: false,
            submodule_owned: template.submodule_owned,
            instantiated: None,
        };
        self.insert(parent, path.clone(), element);
        all_paths.insert(path, id);
        id
    }

    fn register_shape(
        &mut self,
        shape: Shape,
        segments: &[BString],
        template: &Element,
        all_paths: &mut IndexMap<ElementPath, ElementId>,
    ) -> ElementId {
        let mut parent = self.root;
        let prefixes: Vec<(BString, ElementKind)> = match shape {
            Shape::Declared => Vec::new(),
            Shape::SubmodulePort => {
                vec![(segments[0].clone(), ElementKind::Submodule)]
            }
            Shape::SubmoduleChannel => vec![
                (segments[0].clone(), ElementKind::Submodule),
                (segments[1].clone(), ElementKind::Socket),
            ],
            Shape::OwnChannel => vec![(segments[0].clone(), ElementKind::Socket)],
        };
        for (name, kind) in &prefixes {
            parent = self.ensure_prefix(parent, name, *kind, template, all_paths);
        }

        let leaf = segments.last().unwrap().clone();
        let mut path = self.canonical.get(&parent).unwrap().clone();
        path.push(leaf);
        let id = ElementId(self.elements.len() as u32);
        let mut element = template.clone();
        element.id = id;
        self.insert(parent, path.clone(), element);
        all_paths.insert(path, id);
        id
    }
}

fn drives_channel(role: SocketRole, dir: ChannelDir) -> bool {
    matches!(
        (role, dir),
        (SocketRole::Forward, ChannelDir::Outgoing) | (SocketRole::Reverse, ChannelDir::Incoming)
    )
}

fn word_lit_value(spelling: &[u8]) -> Option<u32> {
    let text = std::str::from_utf8(spelling).ok()?;
    let text: String = text.chars().filter(|c| *c != '_').collect();
    let value_text = if let Some(rest) = text.strip_prefix("0b") {
        return u32::from_str_radix(rest, 2).ok();
    } else if let Some(rest) = text.strip_prefix("0x") {
        return u32::from_str_radix(rest, 16).ok();
    } else if let Some((_, value)) = text.split_once('w') {
        value.to_owned()
    } else {
        text
    };
    value_text.parse::<u32>().ok()
}

fn check_memory_shape(
    stmt: &AstNode<'_>,
    typ: Option<&Type>,
    diagnostics: &mut Vec<Diagnostic>,
) -> Option<u32> {
    let typ_node = stmt.typ().unwrap();
    match typ {
        Some(Type::Word(n)) => {
            if *n == 0 || (*n & (*n - 1)) != 0 {
                diagnostics.push(Diagnostic::new(
                    typ_node.region(),
                    diagnostics::MemoryElementNotPowerOf2Word {
                        typ: format!("Word[{n}]").into(),
                    },
                ));
                return None;
            }
        }
        Some(other) => {
            diagnostics.push(Diagnostic::new(
                typ_node.region(),
                diagnostics::MemoryElementNotPowerOf2Word {
                    typ: format!("{other}").into(),
                },
            ));
            return None;
        }
        None => return None,
    }

    let depth_expr = stmt.depth_expr()?;
    let depth = match depth_expr.payload() {
        AstNodePayload::ExprWordLit(_) => {
            word_lit_value(stmt.parsing.text(depth_expr.span()))
        }
        _ => None,
    };
    let Some(depth) = depth else {
        diagnostics.push(Diagnostic::new(
            depth_expr.region(),
            diagnostics::MemoryDepthNotLiteral,
        ));
        return None;
    };
    if depth == 0 || (depth & (depth - 1)) != 0 {
        diagnostics.push(Diagnostic::new(
            depth_expr.region(),
            diagnostics::MemoryDepthNotPowerOf2 { depth },
        ));
        return None;
    }
    Some(depth)
}

fn instantiation_args_node<'p>(node: &'p AstNode<'p>) -> Option<AstNode<'p>> {
    node.children()
        .into_iter()
        .find(|child| matches!(child.payload(), AstNodePayload::GenericsParams(_)))
}

fn moddef_is_ext(builder: &mut Builder, def_symbol: &Symbol) -> bool {
    let location = def_symbol.location();
    let parsing = builder.get_parsing(location.package());
    let def_node = parsing.ast_node(location.ast_node_id());
    matches!(def_node.payload(), AstNodePayload::ModDef(moddef) if moddef.is_ext)
}

fn checked_instantiation_args(
    builder: &mut Builder,
    args_node: Option<&AstNode<'_>>,
    instantiation_region: crate::common::source::Region,
    def_symbol: &Symbol,
    def_is_ext: bool,
    diagnostics: &mut Vec<Diagnostic>,
) -> Option<Vec<Type>> {
    if def_is_ext {
        let def_has_generics = {
            let location = def_symbol.location();
            let parsing = builder.get_parsing(location.package());
            let def_node = parsing.ast_node(location.ast_node_id());
            crate::types::typedef::generics_decl_of(&def_node).is_some()
        };
        if def_has_generics || args_node.is_some() {
            let region = args_node
                .map(|node| node.region())
                .unwrap_or(instantiation_region);
            diagnostics.push(Diagnostic::new(
                region,
                diagnostics::ExtModGenerics {
                    item: def_symbol.fqn().to_owned(),
                },
            ));
            return None;
        }
        return Some(vec![]);
    }
    crate::types::typedef::resolve_instantiation_args(
        builder,
        args_node,
        def_symbol,
        instantiation_region,
        diagnostics,
    )
}

fn join_paths(parts: &[&BStr]) -> BString {
    let mut joined = BString::new(Vec::new());
    for (i, part) in parts.iter().enumerate() {
        if i > 0 {
            joined.push(b'.');
        }
        joined.extend_from_slice(part);
    }
    joined
}

fn build_flat_analysis(builder: &mut Builder, moddef: SymbolId) -> FlatAnalysis {
    let mut flat = FlatAnalysis {
        moddef,
        components: vec![],
        diagnostics: vec![],
        implicit_clock: None,
        clock_sources: vec![],
        clock_canonical: IndexMap::new(),
        platform: None,
        references: IndexMap::new(),
    };

    let mut regs_without_on: Vec<(BString, Region)> = vec![];
    let mut written_ons: Vec<(BString, Region, BString)> = vec![];
    let mut ons_to_resolve: Vec<ElementId> = vec![];
    let mut deferred_ons: Vec<(ElementId, Vec<BString>)> = vec![];
    let mut deferred_socket_clocks: Vec<(ElementId, BString)> = vec![];

    let symboltable = builder.get_symboltable();
    let location = symboltable.symbol(moddef).location();

    let parsing = builder.get_parsing(location.package());
    let item_ast = parsing.ast_node(location.ast_node_id());
    let mut components_seen: IndexSet<BString> = IndexSet::new();

    let package_analysis = builder.get_package_analysis(location.package());
    for import in package_analysis.imports() {
        if import == location.package() {
            continue;
        }
        builder.get_package_analysis(import);
    }

    for stmt in item_ast.children() {
        match stmt.payload() {
            AstNodePayload::Component(component) => {
                let id = ElementId(flat.components.len() as u32);
                let path = parsing.string(component.name.text).to_owned();
                let typ_node = stmt.typ().unwrap();
                let typ = match builder.get_type_at(typ_node.location()) {
                    Ok(typ) => Some(typ),
                    Err(_) => None,
                };

                let depth = if component.kind == ComponentKind::Memory {
                    check_memory_shape(&stmt, typ.as_ref(), &mut flat.diagnostics)
                } else {
                    None
                };

                if matches!(component.kind, ComponentKind::Reg | ComponentKind::OutgoingReg)
                    && matches!(typ.as_ref(), Some(Type::Clock) | Some(Type::Reset))
                {
                    flat.diagnostics.push(Diagnostic::new(
                        typ_node.region(),
                        diagnostics::UnstorableRegType {
                            component: path.clone().into(),
                            typ: typ.as_ref().unwrap().to_string().into(),
                        },
                    ));
                }

                let flow = match component.kind {
                    ComponentKind::Incoming => Flow::Source,
                    ComponentKind::Outgoing => Flow::Sink,
                    ComponentKind::OutgoingWire => Flow::Duplex,
                    ComponentKind::OutgoingReg => Flow::Duplex,
                    ComponentKind::Reg => Flow::Duplex,
                    ComponentKind::Wire => Flow::Duplex,
                    ComponentKind::Memory => Flow::Duplex,
                    ComponentKind::Bus | ComponentKind::Net => Flow::Duplex,
                };
                let component_kind = component.kind;
                let is_async = component.is_async;
                let mut domain = None;
                if component.is_async {
                    domain = Some(Domain::Async);
                } else if typ.as_ref() != Some(&Type::Clock)
                    && stmt.on_clause().is_some()
                {
                    ons_to_resolve.push(id);
                }
                let component = Element {
                    id,
                    location: stmt.location(),
                    name_region: Some(Region::new(stmt.package(), stmt.parsing().span(component.name.span))),
                    typ: typ.clone(),
                    flow: Some(flow),
                    component_kind: Some(component_kind),
                    synthetic: false,
                    default_expr: None,
                    socket_channel: false,
                    submodule_owned: false,
                    depth,
                    domain,
                    clock: None,
                    kind: ElementKind::Component,
                    instantiated: None,
                };
                let memory_needs_clock = component_kind != ComponentKind::Memory
                    || stmt.children().first().map_or(true, |annotations| {
                        !annotations.children().iter().any(|annotation| {
                            matches!(
                                annotation.payload(),
                                AstNodePayload::Annotation(annotation)
                                    if matches!(
                                        parsing.string(annotation.name).as_bytes(),
                                        b"image" | b"image_hex" | b"image_inline"
                                    )
                            )
                        })
                    });
                if matches!(component_kind, ComponentKind::Reg | ComponentKind::OutgoingReg)
                    || (component_kind == ComponentKind::Memory && memory_needs_clock)
                {
                    if is_async {
                        ()
                    } else {
                        match stmt.clock() {
                            None => regs_without_on.push((path.clone(), stmt.region())),
                            Some(clock_node) => {
                                let written_clock = clock_node
                                    .path()
                                    .map(|interned| parsing.string(interned).to_owned());
                                if let Some(written_clock) = written_clock {
                                    written_ons.push((path.clone(), clock_node.region(), written_clock));
                                }
                            }
                        }
                    }
                } else if let Some(clock_node) = stmt.on_clause() {
                    let written_clock = clock_node
                        .path()
                        .map(|interned| parsing.string(interned).to_owned());
                    if let Some(written_clock) = written_clock {
                        written_ons.push((path.clone(), clock_node.region(), written_clock));
                    }
                }
                if !components_seen.contains(&path) {
                    components_seen.insert(path.clone());
                    flat.components.push((path.clone(), component));
                }
            }
            AstNodePayload::Submodule(module) => {
                let instance_name = parsing.string(module.name.text);
                let Some(ofness_node) = stmt.ofness() else {
                    continue;
                };
                let AstNodePayload::Ofness(ofness) = ofness_node.payload() else {
                    continue;
                };
                let packages = builder.get_packages();
                let submodule_name = parsing.string(ofness.name);
                let qualifier = ofness
                    .package
                    .and_then(|pkg| packages.id(parsing.string(pkg)));
                let submodule_symbol = match crate::analysis::package::resolve_item_reference(
                    builder,
                    submodule_name,
                    location.package(),
                    qualifier,
                ) {
                    Some(symbol) => symbol,
                    None => {
                        flat.diagnostics.push(
                            Diagnostic::new(
                                ofness_node.region(),
                                diagnostics::UnresolvedItem {
                                    item: submodule_name.to_owned(),
                                },
                            )
                        );
                        continue;
                    }
                };
                let submodule_location = submodule_symbol.location();
                crate::queries::pubcheck::check_item_reference(
                    builder,
                    &submodule_symbol,
                    stmt.package(),
                    ofness_node.region(),
                    &mut flat.diagnostics,
                );
                let submodule_is_ext = moddef_is_ext(builder, &submodule_symbol);
                let Some(submodule_args) = checked_instantiation_args(
                    builder,
                    instantiation_args_node(&stmt).as_ref(),
                    stmt.region(),
                    &submodule_symbol,
                    submodule_is_ext,
                    &mut flat.diagnostics,
                ) else {
                    continue;
                };
                let submodule_parsing = builder.get_parsing(submodule_location.package());
                let submodule_ast = submodule_parsing.ast_node(submodule_location.ast_node_id());
                for submodule_stmt in submodule_ast.children() {
                    match submodule_stmt.payload() {
                        AstNodePayload::Component(component) => {
                            if !matches!(component.kind, ComponentKind::Incoming | ComponentKind::Outgoing | ComponentKind::OutgoingWire | ComponentKind::OutgoingReg | ComponentKind::Bus) {
                                continue;
                            }
                            let id = ElementId(flat.components.len() as u32);
                            let port_name = submodule_parsing.string(component.name.text);
                            let path = bstr::BString::from(
                                format!("{}.{}", instance_name.to_str_lossy(), port_name.to_str_lossy()).into_bytes()
                            );
                            let typ_node = submodule_stmt.typ().unwrap();
                            let typ = match builder.get_type_at(typ_node.location()) {
                                Ok(typ) => Some(substitute(&typ, &submodule_args)),
                                Err(_) => None,
                            };
                            let flow = match component.kind {
                                ComponentKind::Incoming => Flow::Sink,
                                ComponentKind::Outgoing => Flow::Source,
                                ComponentKind::OutgoingWire => Flow::Source,
                                ComponentKind::OutgoingReg => Flow::Source,
                                ComponentKind::Reg => Flow::Duplex,
                                ComponentKind::Wire => Flow::Duplex,
                                ComponentKind::Bus | ComponentKind::Net => Flow::Duplex,
                                ComponentKind::Memory => Flow::Duplex,
                            };
                            let component_kind = component.kind;
                            let component = Element {
                                id,
                                location: stmt.location(),
                                name_region: Some(Region::new(stmt.package(), stmt.parsing().span(module.name.span))),
                                typ,
                                flow: Some(flow),
                                component_kind: Some(component_kind),
                                socket_channel: false,
                                submodule_owned: true,
                                synthetic: false,
                                default_expr: None,
                                depth: None,
                                clock: None,
                                domain: None,
                                kind: ElementKind::Component,
                                instantiated: None,
                            };
                            if !components_seen.contains(&path) {
                                components_seen.insert(path.clone());
                                flat.components.push((path, component))
                            }
                        }
                        AstNodePayload::Socket(submodule_socket) => {
                            let socket_instance_name = submodule_parsing.string(submodule_socket.name);
                            let Some(socket_ofness_node) = submodule_stmt.ofness() else {
                                continue;
                            };
                            let AstNodePayload::Ofness(socket_ofness) = socket_ofness_node.payload() else {
                                continue;
                            };
                            let socket_package: Option<PackageId> = match socket_ofness.package {
                                Some(pkg) => packages.id(submodule_parsing.string(pkg)),
                                None => Some(submodule_location.package()),
                            };
                            let socket_name = submodule_parsing.string(socket_ofness.name);
                            let Some(socket_symbol) = socket_package.and_then(|pkg| symboltable.resolve_item(socket_name, pkg)) else {
                                continue;
                            };

                            let socket_symbol = socket_symbol.clone();
                            crate::queries::pubcheck::check_item_reference(
                                builder,
                                &socket_symbol,
                                submodule_stmt.package(),
                                socket_ofness_node.region(),
                                &mut flat.diagnostics,
                            );
                            let Some(socket_args) = checked_instantiation_args(
                                builder,
                                instantiation_args_node(&submodule_stmt).as_ref(),
                                submodule_stmt.region(),
                                &socket_symbol,
                                false,
                                &mut flat.diagnostics,
                            ) else {
                                continue;
                            };
                            let mono_socket_args: Vec<Type> = socket_args
                                .iter()
                                .map(|arg| substitute(arg, &submodule_args))
                                .collect();

                            let socket_def_location = socket_symbol.location();
                            let socket_def_parsing = builder.get_parsing(socket_def_location.package());
                            let socket_def_ast = socket_def_parsing.ast_node(socket_def_location.ast_node_id());

                            let mut channel_decls: Vec<(AstNode<'_>, crate::syntax::payload::Channel, Option<Type>)> = vec![];
                            for channel_stmt in socket_def_ast.children() {
                                let AstNodePayload::Channel(channel) = channel_stmt.payload() else {
                                    continue;
                                };
                                let typ_node = channel_stmt.typ().unwrap();
                                let typ = match builder.get_type_at(typ_node.location()) {
                                    Ok(typ) => Some(substitute(&typ, &mono_socket_args)),
                                    Err(_) => None,
                                };
                                channel_decls.push((channel_stmt.clone(), channel, typ));
                            }
                            let socket_clock_count = channel_decls
                                .iter()
                                .filter(|(_, _, typ)| typ.as_ref() == Some(&Type::Clock))
                                .count();
                            let unique_clock_path: Option<BString> = if socket_clock_count == 1 {
                                channel_decls
                                    .iter()
                                    .find(|(_, _, typ)| typ.as_ref() == Some(&Type::Clock))
                                    .map(|(_, channel, _)| {
                                        join_paths(&[
                                            instance_name.as_bstr(),
                                            socket_instance_name.as_bstr(),
                                            socket_def_parsing.string(channel.name.text).as_bstr(),
                                        ])
                                    })
                            } else {
                                None
                            };
                            for (channel_stmt, channel, typ) in channel_decls {
                                let id = ElementId(flat.components.len() as u32);

                                let channel_name = socket_def_parsing.string(channel.name.text);
                                let path = bstr::BString::from(
                                    format!("{}.{}.{}",
                                        instance_name.to_str_lossy(),
                                        socket_instance_name.to_str_lossy(),
                                        channel_name.to_str_lossy()).into_bytes()
                                );
                                let flow = if drives_channel(submodule_socket.role, channel.dir) {
                                    Flow::Source
                                } else {
                                    Flow::Sink
                                };
                                let kind = match flow {
                                    Flow::Sink => Some(ComponentKind::Incoming),
                                    Flow::Source => Some(ComponentKind::Outgoing),
                                    Flow::Duplex => None,
                                };
                                let domain = if channel.is_async {
                                    Some(Domain::Async)
                                } else if typ.as_ref() == Some(&Type::Clock) {
                                    None
                                } else if channel_stmt.on_clause().is_some() {
                                    None
                                } else {
                                    match socket_clock_count {
                                        0 => Some(Domain::sync_var(0)),
                                        1 => {
                                            deferred_socket_clocks.push((
                                                id,
                                                unique_clock_path.clone().unwrap(),
                                            ));
                                            None
                                        }
                                        _ => None,
                                    }
                                };
                                if let Some(on_clause) = channel_stmt.on_clause()
                                    && let Some(path) = on_clause.path()
                                {
                                    deferred_ons.push((
                                        id,
                                        vec![join_paths(&[
                                            instance_name,
                                            socket_instance_name,
                                            socket_def_parsing.string(path),
                                        ])],
                                    ));
                                }
                                let component = Element {
                                    id,
                                    location: stmt.location(),
                                    name_region: Some(Region::new(
                                        stmt.package(),
                                        stmt.parsing().span(module.name.span),
                                    )),
                                    typ,
                                    flow: Some(flow),
                                    component_kind: kind,
                                    socket_channel: true,
                                    submodule_owned: true,
                                    synthetic: false,
                                    default_expr: None,
                                    depth: None,
                                    clock: None,
                                    domain,
                                    kind: ElementKind::Component,
                                    instantiated: None,
                                };
                                if !components_seen.contains(&path) {
                                    components_seen.insert(path.clone());
                                    flat.components.push((path, component))
                                }
                            }
                        }
                        _ => continue,
                    }
                }
            }
            AstNodePayload::Socket(socket) => {
                let instance_name = parsing.string(socket.name);
                let Some(ofness_node) = stmt.ofness() else {
                    continue;
                };
                let AstNodePayload::Ofness(ofness) = ofness_node.payload() else {
                    continue;
                };
                let packages = builder.get_packages();
                let socket_package: Option<PackageId> = match ofness.package {
                    Some(pkg) => packages.id(parsing.string(pkg)),
                    None => Some(location.package()),
                };
                let socket_name = parsing.string(ofness.name);
                let Some(socket_symbol) = socket_package.and_then(|pkg| symboltable.resolve_item(socket_name, pkg)) else {
                    continue;
                };
                let socket_symbol = socket_symbol.clone();
                crate::queries::pubcheck::check_item_reference(
                    builder,
                    &socket_symbol,
                    stmt.package(),
                    ofness_node.region(),
                    &mut flat.diagnostics,
                );

                let Some(socket_args) = checked_instantiation_args(
                    builder,
                    instantiation_args_node(&stmt).as_ref(),
                    stmt.region(),
                    &socket_symbol,
                    false,
                    &mut flat.diagnostics,
                ) else {
                    continue;
                };

                let socket_location = socket_symbol.location();
                let socket_parsing = builder.get_parsing(socket_location.package());
                let socket_ast = socket_parsing.ast_node(socket_location.ast_node_id());

                let mut channel_decls: Vec<(AstNode<'_>, crate::syntax::payload::Channel, Option<Type>)> = vec![];
                for socket_stmt in socket_ast.children() {
                    let AstNodePayload::Channel(channel) = socket_stmt.payload() else {
                        continue;
                    };
                    let typ_node = socket_stmt.typ().unwrap();
                    let typ = match builder.get_type_at(typ_node.location()) {
                        Ok(typ) => Some(substitute(&typ, &socket_args)),
                        Err(_) => None,
                    };
                    channel_decls.push((socket_stmt.clone(), channel, typ));
                }
                let socket_clock_count = channel_decls
                    .iter()
                    .filter(|(_, _, typ)| typ.as_ref() == Some(&Type::Clock))
                    .count();
                let unique_clock_path: Option<BString> = if socket_clock_count == 1 {
                    channel_decls
                        .iter()
                        .find(|(_, _, typ)| typ.as_ref() == Some(&Type::Clock))
                        .map(|(_, channel, _)| {
                            join_paths(&[
                                instance_name.as_bstr(),
                                socket_parsing.string(channel.name.text).as_bstr(),
                            ])
                        })
                } else {
                    None
                };
                for (socket_stmt, channel, typ) in channel_decls {
                    let id = ElementId(flat.components.len() as u32);

                    let port_name = socket_parsing.string(channel.name.text);
                    let path = bstr::BString::from(
                        format!("{}.{}", instance_name.to_str_lossy(), port_name.to_str_lossy()).into_bytes()
                    );
                    let drives = drives_channel(socket.role, channel.dir);
                    let flow = if drives {
                        Flow::Sink
                    } else {
                        Flow::Source
                    };
                    let kind = if drives {
                        Some(ComponentKind::Outgoing)
                    } else {
                        Some(ComponentKind::Incoming)
                    };
                    let domain = if channel.is_async {
                        Some(Domain::Async)
                    } else if typ.as_ref() == Some(&Type::Clock) {
                        None
                    } else if socket_stmt.on_clause().is_some() {
                        None
                    } else {
                        match socket_clock_count {
                            0 => Some(Domain::sync_var(0)),
                            1 => {
                                deferred_socket_clocks
                                    .push((id, unique_clock_path.clone().unwrap()));
                                None
                            }
                            _ => None,
                        }
                    };
                    if let Some(on_clause) = socket_stmt.on_clause()
                        && let Some(on_path) = on_clause.path()
                    {
                        deferred_ons.push((
                            id,
                            vec![join_paths(&[instance_name, socket_parsing.string(on_path)])],
                        ));
                    }
                    let component = Element {
                        id,
                        location: stmt.location(),
                        name_region: Some(Region::new(
                            stmt.package(),
                            stmt.parsing().span(socket.name_span),
                        )),
                        typ,
                        flow: Some(flow),
                        component_kind: kind,
                        socket_channel: true,
                        submodule_owned: false,
                        synthetic: false,
                        default_expr: None,
                        depth: None,
                        clock: None,
                        domain,
                        kind: ElementKind::Component,
                        instantiated: None,
                    };
                    if !components_seen.contains(&path) {
                        components_seen.insert(path.clone());
                        flat.components.push((path, component))
                    }
                }
            }
            _ => (),
        }
    }

    if matches!(symboltable.symbol(moddef).kind(), SymbolKind::ModDef) {
        match crate::analysis::platform::resolve_platform_for(builder, moddef) {
            Ok(Some(platform_id)) => {
                flat.platform = Some(platform_id);
                let platform_ports =
                    crate::analysis::platform::platform_ports_detailed(builder, platform_id);
                for platform_port in platform_ports {
                    if components_seen.contains(&platform_port.name) {
                        continue;
                    }
                    let id = ElementId(flat.components.len() as u32);
                    let (flow, kind, default_expr) = match platform_port.dir {
                        PortDir::Input => (Flow::Source, Some(ComponentKind::Incoming), None),
                        PortDir::Output => match platform_port.default_expr {
                            Some(expr_location) =>
                                (Flow::Sink, Some(ComponentKind::Outgoing), Some(expr_location)),
                            None => continue,
                        },
                        PortDir::Bidir => continue,
                    };
                    let domain = if platform_port.is_async {
                        Some(Domain::Async)
                    } else {
                        None
                    };
                    if let Some(on_path) = &platform_port.on_path {
                        deferred_ons.push((id, vec![on_path.clone()]));
                    }
                    let component = Element {
                        id,
                        location: platform_port.location,
                        name_region: None,
                        typ: platform_port.typ,
                        flow: Some(flow),
                        component_kind: kind,
                        socket_channel: false,
                        submodule_owned: false,
                        synthetic: true,
                        default_expr,
                        depth: None,
                        clock: None,
                        domain,
                        kind: ElementKind::Component,
                        instantiated: None,
                    };
                    components_seen.insert(platform_port.name.clone());
                    flat.components.push((platform_port.name, component));
                }
            }
            Ok(None) => {}
            Err(_) => {}
        }
    }

    let clock_classes = compute_clock_classes(&item_ast, &mut flat);
    let clock_count = clock_classes.sources.len();
    let implicit_clock_id = if clock_count == 1 {
        Some(clock_classes.sources[0])
    } else {
        None
    };
    flat.implicit_clock = implicit_clock_id;
    flat.clock_sources = clock_classes.sources.clone();
    flat.clock_canonical = clock_classes.canonical.clone();

    check_clock_provenance(&parsing, &item_ast, &mut flat);

    let has_unsafe_clocks = item_ast.annotations().into_iter().any(|annotation| {
        matches!(
            annotation.payload(),
            AstNodePayload::Annotation(annotation)
                if parsing.string(annotation.name).as_bytes() == b"unsafe_clocks"
        )
    });

    let mut clock_domains: Vec<(ElementId, Option<Domain>)> = vec![];
    for (_, component) in &flat.components {
        if component.typ.as_ref() != Some(&Type::Clock) {
            continue;
        }
        let domain = match flat.clock_canonical.get(&component.id) {
            Some(source) => flat.path_of(*source).map(Domain::sync),
            None if component.submodule_owned
                && component.component_kind == Some(ComponentKind::Incoming) =>
            {
                Some(Domain::sync_var(0))
            }
            None => None,
        };
        clock_domains.push((component.id, domain));
    }
    for (component_id, domain) in clock_domains {
        if let Some((_, component)) = flat
            .components
            .iter_mut()
            .find(|(_, component)| component.id == component_id)
        {
            component.domain = domain;
        }
    }

    if clock_count == 1 && !has_unsafe_clocks {
        let unique_class = implicit_clock_id;
        for (component, region, written_clock) in written_ons {
            let written_class = flat
                .resolve(written_clock.as_bstr())
                .filter(|clock| clock.typ.as_ref() == Some(&Type::Clock))
                .and_then(|clock| flat.clock_canonical.get(&clock.id).copied());
            if written_class == unique_class {
                flat.diagnostics.push(Diagnostic::new(
                    region,
                    diagnostics::RedundantOnClause { component },
                ));
            }
        }
    } else {
        for (component, region) in regs_without_on {
            flat.diagnostics.push(Diagnostic::new(
                region,
                diagnostics::MissingOnClause { component },
            ));
        }
    }

    {
        let implicit_clock_path = implicit_clock_id
            .and_then(|id| flat.path_of(id));
        let mut slots: Vec<Option<BString>> = vec![];
        for (_path, component) in flat.components.iter() {
            if component.component_kind != Some(ComponentKind::Memory) {
                slots.push(None);
                continue;
            }
            let decl = parsing.ast_node(component.location().ast_node_id());
            let clock: Option<BString> = match decl.clock() {
                Some(clock_node) => clock_node
                    .path()
                    .map(|interned| parsing.string(interned).to_owned())
                    .and_then(|written| {
                        flat
                            .resolve(written.as_bstr())
                            .filter(|clock| clock.typ.as_ref() == Some(&Type::Clock))
                            .and_then(|clock| flat.clock_canonical.get(&clock.id).copied())
                            .and_then(|source| flat.path_of(source))
                    }),
                None => implicit_clock_path.clone(),
            };
            slots.push(clock);
        }
        let mut slot_index = 0;
        for (_path, component) in flat.components.iter_mut() {
            component.clock = slots[slot_index].clone();
            slot_index += 1;
        }
    }

    if clock_count > 0 {
        for &owner_id in &ons_to_resolve {
            let clock_class = flat
                .component(owner_id)
                .map(|component| component.location.ast_node_id())
                .and_then(|ast_node_id| {
                    let decl = parsing.ast_node(ast_node_id);
                    decl.on_clause()
                        .and_then(|clock_node| clock_node.path())
                })
                .and_then(|interned| {
                    flat.resolve(parsing.string(interned))
                })
                .filter(|clock| clock.typ.as_ref() == Some(&Type::Clock))
                .and_then(|clock| {
                    flat
                        .clock_canonical
                        .get(&clock.id)
                        .and_then(|source| flat.path_of(*source))
                });
            if let Some(class_source) = clock_class {
                if let Some((_, component)) = flat
                    .components
                    .iter_mut()
                    .find(|(_, component)| component.id == owner_id)
                {
                    component.domain = Some(Domain::sync(class_source));
                }
            }
        }
    }
    for (component_id, clock_path) in &deferred_socket_clocks {
        let clock_class = flat
            .resolve(clock_path.as_bstr())
            .filter(|clock| clock.typ.as_ref() == Some(&Type::Clock))
            .and_then(|clock| {
                flat
                    .clock_canonical
                    .get(&clock.id)
                    .and_then(|source| flat.path_of(*source))
            });
        if let Some(class_source) = clock_class
            && let Some((_, component)) = flat
                .components
                .iter_mut()
                .find(|(_, component)| component.id == *component_id)
        {
            component.domain = Some(Domain::sync(class_source));
        }
    }

    if let Some(implicit_clock) = flat.implicit_clock
        .and_then(|id| flat.path_of(id))
    {
        for (_, component) in flat.components.iter_mut() {
            if component.submodule_owned {
                continue;
            }
            if component.typ.as_ref() == Some(&Type::Clock) {
                continue;
            }
            if component.domain.is_none() {
                component.domain = Some(Domain::sync(implicit_clock.clone()));
            }
        }
    }

    let has_async_component = item_ast.children().into_iter().any(|child| {
        matches!(
            child.payload(),
            AstNodePayload::Component(payload) if payload.is_async
        )
    });
    if clock_count == 0 && !has_async_component {
        for (_, component) in flat.components.iter_mut() {
            if component.submodule_owned {
                continue;
            }
            if component.typ.as_ref() == Some(&Type::Clock) {
                continue;
            }
            if matches!(
                component.component_kind,
                Some(ComponentKind::Reg | ComponentKind::OutgoingReg | ComponentKind::Memory)
            ) {
                continue;
            }
            if component.domain.is_none() {
                component.domain = Some(Domain::sync_var(0));
            }
        }
    }

    for (component_id, candidates) in &deferred_ons {
        let clock_class = candidates
            .iter()
            .find_map(|clock_path| {
                flat
                    .resolve(clock_path.as_bstr())
                    .filter(|clock| clock.typ.as_ref() == Some(&Type::Clock))
                    .and_then(|clock| {
                        flat
                            .clock_canonical
                            .get(&clock.id)
                            .and_then(|source| flat.path_of(*source))
                    })
            });
        if let Some(class_source) = clock_class
            && let Some((_, component)) = flat
                .components
                .iter_mut()
                .find(|(_, component)| component.id == *component_id)
        {
            component.domain = Some(Domain::sync(class_source));
        }
    }

    collect_references(&item_ast.children(), &mut flat, None);

    if let Some(platform_id) = flat.platform {
        let platform_name: BString =
            symboltable.symbol(platform_id).name().to_owned().into();
        for (location, (component_id, kind)) in flat.references.iter() {
            if !matches!(kind, ReferenceKind::Expr) {
                continue;
            }
            let component = flat.component(*component_id).unwrap();
            if !component.synthetic {
                continue;
            }
            flat.diagnostics.push(Diagnostic::new(
                builder.get_location_region(location.clone()),
                diagnostics::UseUndeclaredPlatformPort {
                    platform: platform_name.clone(),
                    port: flat.path_of(*component_id).unwrap(),
                },
            ));
        }
    }

    flat
}


#[derive(Debug, Default)]
pub struct ClockClasses {
    pub sources: Vec<ElementId>,
    pub canonical: IndexMap<ElementId, ElementId>,
}

fn compute_clock_classes(
    item_ast: &AstNode<'_>,
    flat: &mut FlatAnalysis,
) -> ClockClasses {
    let mut classes = ClockClasses::default();

    let clock_ids: Vec<ElementId> = flat
        .components
        .iter()
        .filter(|(_, component)| component.typ.as_ref() == Some(&Type::Clock))
        .map(|(_, component)| component.id)
        .collect();

    let mut parent: IndexMap<ElementId, ElementId> =
        clock_ids.iter().map(|&id| (id, id)).collect();

    let mut is_source: IndexSet<ElementId> = IndexSet::new();
    for (_, component) in &flat.components {
        if component.typ.as_ref() != Some(&Type::Clock) {
            continue;
        }
        let source = match component.submodule_owned {
            false => {
                !component.synthetic
                    && component.component_kind == Some(ComponentKind::Incoming)
            }
            true => component.flow == Some(Flow::Source),
        };
        if source {
            is_source.insert(component.id());
        }
    }

    let mut definitions: Vec<(ElementId, ElementId)> = vec![];
    collect_clock_definitions(item_ast, flat, &mut definitions);
    for (target, source) in &definitions {
        let root_target = clock_class_root(&parent, *target);
        let root_source = clock_class_root(&parent, *source);
        if root_target != root_source {
            if root_target.index() <= root_source.index() {
                parent.insert(root_source, root_target);
            } else {
                parent.insert(root_target, root_source);
            }
        }
    }

    let implicit_root: Option<ElementId> = {
        let mut source_roots: IndexSet<ElementId> = IndexSet::new();
        for &id in &clock_ids {
            if is_source.contains(&id) {
                source_roots.insert(clock_class_root(&parent, id));
            }
        }
        if source_roots.len() == 1 {
            source_roots.into_iter().next()
        } else {
            None
        }
    };

    let parsing = item_ast.parsing();
    let mut guarded_merges: Vec<(ElementId, ElementId)> = vec![];
    let mut mixed_conditionals: Vec<(Region, ElementId, ElementId)> = vec![];
    let mut top_level: Vec<(ElementId, ElementId)> = vec![];
    for stmt in item_ast.children() {
        collect_guarded_defs(
            &stmt,
            parsing,
            flat,
            &parent,
            implicit_root,
            &mut guarded_merges,
            &mut mixed_conditionals,
            &mut top_level,
        );
    }
    for (target, root) in &guarded_merges {
        let root_target = clock_class_root(&parent, *target);
        let root_source = clock_class_root(&parent, *root);
        if root_target != root_source {
            if root_target.index() <= root_source.index() {
                parent.insert(root_source, root_target);
            } else {
                parent.insert(root_target, root_source);
            }
        }
    }

    let mut root_source: IndexMap<ElementId, ElementId> = IndexMap::new();
    for &id in &clock_ids {
        if !is_source.contains(&id) {
            continue;
        }
        let root = clock_class_root(&parent, id);
        if root_source.contains_key(&root) {
            continue;
        }
        root_source.insert(root, id);
        classes.sources.push(id);
    }
    for &id in &clock_ids {
        let root = clock_class_root(&parent, id);
        if let Some(&source) = root_source.get(&root) {
            classes.canonical.insert(id, source);
        }
    }

    for (region, left, right) in mixed_conditionals {
        let render = |root: ElementId| -> BString {
            let source = root_source.get(&root).copied().unwrap_or(root);
            format!("clocked by `{}`", component_path(flat, source)).into()
        };
        flat.diagnostics.push(Diagnostic::new(
            region,
            diagnostics::DomainMismatch {
                left: render(left),
                right: render(right),
            },
        ));
    }
    classes
}

fn collect_clock_definitions<'p>(
    node: &AstNode<'p>,
    flat: &FlatAnalysis,
    out: &mut Vec<(ElementId, ElementId)>,
) {
    match node.payload() {
        AstNodePayload::If | AstNodePayload::Match => {}
        AstNodePayload::Driver(_) | AstNodePayload::InitialDriver | AstNodePayload::IndexedDriver(_) => {
            if let Some((target, source)) = clock_driver_pair(node, flat) {
                out.push((target.id(), source.id()));
            }
        }
        _ => {
            for child in node.children() {
                collect_clock_definitions(&child, flat, out);
            }
        }
    }
}

fn clock_class_root(
    parent: &IndexMap<ElementId, ElementId>,
    mut id: ElementId,
) -> ElementId {
    while parent[&id] != id {
        id = parent[&id];
    }
    id
}

fn clock_driver_pair(
    node: &AstNode<'_>,
    flat: &FlatAnalysis,
) -> Option<(Element, Element)> {
    let parsing = node.parsing();
    let it_context = find_it_context(node);
    let resolve = |interned| -> Option<Element> {
        let mut name = parsing.string(interned).to_owned();
        resolve_it_path(
            &mut name,
            it_context.as_ref().map(|context| context.as_bstr()),
        );
        flat.resolve(name.as_bstr())
    };
    let target = node
        .target()
        .and_then(|path| resolve(path))
        .or_else(|| {
            node.driver_target_node()
                .and_then(|target_node| {
                    flat.component_at(target_node.location())
                })
        });
    let target = target?;
    if target.typ.as_ref() != Some(&Type::Clock) {
        return None;
    }
    let rhs = node.driver()?;
    if !matches!(rhs.payload(), AstNodePayload::ExprReference) {
        return None;
    }
    let rhs_path = rhs.path()?;
    let source = resolve(rhs_path)?;
    if source.typ.as_ref() != Some(&Type::Clock) {
        return None;
    }
    Some((target, source))
}

fn component_clock_root(
    component: &Element,
    parsing: &Parsing,
    flat: &FlatAnalysis,
    parent: &IndexMap<ElementId, ElementId>,
    implicit_root: Option<ElementId>,
) -> Option<ElementId> {
    if component.typ.as_ref() == Some(&Type::Clock) {
        return Some(clock_class_root(parent, component.id()));
    }
    let decl = parsing.ast_node(component.location().ast_node_id());
    decl.on_clause()
        .and_then(|clock_node| clock_node.path())
        .and_then(|interned| flat.resolve(parsing.string(interned)))
        .filter(|clock| clock.typ.as_ref() == Some(&Type::Clock))
        .map(|clock| clock_class_root(parent, clock.id()))
        .or(implicit_root)
}

fn expr_clock_roots(
    node: &AstNode<'_>,
    parsing: &Parsing,
    flat: &FlatAnalysis,
    parent: &IndexMap<ElementId, ElementId>,
    implicit_root: Option<ElementId>,
) -> Vec<ElementId> {
    match node.payload() {
        AstNodePayload::ExprReference => {
            let it_context = find_it_context(node);
            let Some(path) = node.path() else { return vec![] };
            let mut name = parsing.string(path).to_owned();
            resolve_it_path(&mut name, it_context.as_ref().map(|context| context.as_bstr()));
            flat
                .resolve(name.as_bstr())
                .and_then(|component| {
                    component_clock_root(&component, parsing, flat, parent, implicit_root)
                })
                .into_iter()
                .collect()
        }
        _ => node
            .children()
            .into_iter()
            .flat_map(|child| {
                expr_clock_roots(&child, parsing, flat, parent, implicit_root)
            })
            .collect(),
    }
}

fn collect_guarded_defs<'p>(
    node: &AstNode<'p>,
    parsing: &Parsing,
    flat: &FlatAnalysis,
    parent: &IndexMap<ElementId, ElementId>,
    implicit_root: Option<ElementId>,
    merges: &mut Vec<(ElementId, ElementId)>,
    mixed: &mut Vec<(Region, ElementId, ElementId)>,
    level: &mut Vec<(ElementId, ElementId)>,
) {
    match node.payload() {
        AstNodePayload::If | AstNodePayload::Match => {
            if node.is_expression_position() {
                return;
            }
            let mut cond_roots: IndexSet<ElementId> = IndexSet::new();
            let mut arm_pairs: Vec<(ElementId, ElementId)> = vec![];
            match node.payload() {
                AstNodePayload::If => {
                    let children = node.children();
                    for (guard, body) in if_arm_children(&children) {
                        if let Some(guard) = guard {
                            cond_roots.extend(expr_clock_roots(
                                guard,
                                parsing,
                                flat,
                                parent,
                                implicit_root,
                            ));
                        }
                        let mut sub_level = vec![];
                        collect_guarded_defs(
                            body,
                            parsing,
                            flat,
                            parent,
                            implicit_root,
                            merges,
                            mixed,
                            &mut sub_level,
                        );
                        arm_pairs.extend(sub_level);
                    }
                }
                AstNodePayload::Match => {
                    if let Some(subject) = node.subject() {
                        cond_roots.extend(expr_clock_roots(
                            &subject,
                            parsing,
                            flat,
                            parent,
                            implicit_root,
                        ));
                    }
                    let children = node.children();
                    for (_pat, body) in match_arm_children(&children) {
                        let mut sub_level = vec![];
                        collect_guarded_defs(
                            body,
                            parsing,
                            flat,
                            parent,
                            implicit_root,
                            merges,
                            mixed,
                            &mut sub_level,
                        );
                        arm_pairs.extend(sub_level);
                    }
                }
                _ => unreachable!(),
            }
            let mut all_roots = cond_roots.clone();
            for (_, root) in &arm_pairs {
                all_roots.insert(*root);
            }
            if cond_roots.len() > 1 {
                return;
            }
            match all_roots.len() {
                0 => {}
                1 => {
                    let root = *all_roots.iter().next().unwrap();
                    for (target, _) in arm_pairs {
                        merges.push((target, root));
                    }
                }
                _ => {
                    let mut roots = all_roots.iter();
                    let left = *roots.next().unwrap();
                    let right = *roots.next().unwrap();
                    mixed.push((node.region(), left, right));
                }
            }
        }
        AstNodePayload::Driver(_) | AstNodePayload::InitialDriver | AstNodePayload::IndexedDriver(_) => {
            if let Some((target, source)) = clock_driver_pair(node, flat) {
                level.push((target.id(), clock_class_root(parent, source.id())));
            }
        }
        _ => {
            for child in node.children() {
                collect_guarded_defs(
                    &child,
                    parsing,
                    flat,
                    parent,
                    implicit_root,
                    merges,
                    mixed,
                    level,
                );
            }
        }
    }
}

fn check_clock_provenance(
    parsing: &Parsing,
    item_ast: &AstNode<'_>,
    flat: &mut FlatAnalysis,
) {
    for stmt in item_ast.children() {
        let AstNodePayload::Component(payload) = stmt.payload() else {
            continue;
        };
        if !matches!(
            payload.kind,
            ComponentKind::Outgoing | ComponentKind::OutgoingWire
        ) {
            continue;
        }
        let name = parsing.string(payload.name.text);
        let Some(component) = flat.resolve(name.as_bstr()) else {
            continue;
        };
        if component.typ.as_ref() != Some(&Type::Clock) {
            continue;
        }
        let deps: Vec<Element> = stmt
            .dependson_entries()
            .into_iter()
            .filter_map(|entry| entry.path())
            .filter_map(|interned| flat.resolve(parsing.string(interned)))
            .filter(|dep| dep.typ.as_ref() == Some(&Type::Clock))
            .collect();
        if deps.len() > 1 {
            flat.diagnostics.push(Diagnostic::new(
                stmt.region(),
                diagnostics::DomainMismatch {
                    left: render_clock_class(flat, &deps[0]),
                    right: render_clock_class(flat, &deps[1]),
                },
            ));
            continue;
        }
        let declared = deps.first().map(|dep| dep.id());
        let class_source = flat.clock_canonical.get(&component.id).copied();
        match (declared, class_source) {
            (Some(dep), Some(source)) => {
                if source != dep {
                    flat.diagnostics.push(Diagnostic::new(
                        stmt.region(),
                        diagnostics::MissingClockDependson {
                            component: name.to_owned(),
                            clock: component_path(flat, source),
                        },
                    ));
                }
            }
            (None, Some(source)) => {
                let is_incoming = flat
                    .component(source)
                    .map(|source| {
                        !source.submodule_owned
                            && source.component_kind == Some(ComponentKind::Incoming)
                    })
                    .unwrap_or(false);
                if is_incoming {
                    flat.diagnostics.push(Diagnostic::new(
                        stmt.region(),
                        diagnostics::MissingClockDependson {
                            component: name.to_owned(),
                            clock: component_path(flat, source),
                        },
                    ));
                }
            }
            _ => {}
        }
    }
}

fn component_path(flat: &FlatAnalysis, id: ElementId) -> BString {
    flat
        .path_of(id)
        .unwrap_or_else(|| BString::from("<?clock?>"))
}

fn render_clock_class(flat: &FlatAnalysis, component: &Element) -> BString {
    match flat.clock_canonical.get(&component.id) {
        Some(source) => {
            let path = component_path(flat, *source);
            format!("clocked by `{}`", path).into()
        }
        None => BString::from("<?clock?>"),
    }
}


pub(crate) fn is_shadowed_by_pattern(
    parsing: &Parsing,
    start_id: AstNodeId,
    name: &BStr,
) -> bool {
    let mut child_id = start_id;
    loop {
        let child = parsing.ast_node(child_id);
        let parent_node = match child.parent() {
            Some(p) => p,
            None => return false,
        };
        let parent_id = parent_node.id();
        let parent = parsing.ast_node(parent_id);
        match parent.payload() {
            AstNodePayload::Match => {
                let children = parent.children();
                for (pat_opt, body) in match_arm_children(&children) {
                    if body.id() == child_id {
                        if let Some(pat) = pat_opt {
                            if let AstNodePayload::PatIdent(pat_ident) = pat.payload() {
                                if parsing.string(pat_ident.name) == name {
                                    return true;
                                }
                            }
                            if let AstNodePayload::PatCtor(_) = pat.payload() {
                                for var in pat.children() {
                                    if let Some(interned) = var.path() {
                                        if parsing.string(interned) == name {
                                            return true;
                                        }
                                    }
                                }
                            }
                        }
                    }
                }
            }
            AstNodePayload::Let => {
                let bindings = parent.let_bindings();
                let scope_limit = bindings
                    .iter()
                    .position(|b| b.id() == child_id)
                    .unwrap_or(bindings.len());
                for binding in bindings.iter().take(scope_limit) {
                    if let Some(binding_name) = binding.let_binding_name() {
                        if parsing.string(binding_name) == name {
                            return true;
                        }
                    }
                }
            }
            _ => {}
        }
        if parent.is_item() {
            return false;
        }
        child_id = parent_id;
    }
}

fn collect_references_in_expr(
    expr: &AstNode,
    flat: &mut FlatAnalysis,
    it_context: Option<&BStr>,
) {
    let parsing = expr.parsing;
    let mut stack: Vec<AstNodeId> = vec![expr.id()];
    while let Some(node_id) = stack.pop() {
        let node = parsing.ast_node(node_id);
        if let Some(path_node) = node.tapped() {
            if let Some(component) =
                resolve_path_component(
                    &path_node,
                    &parsing,
                    flat,
                    it_context,
                )
            {
                flat.references.insert(
                    path_node.location(),
                    (component.id(), ReferenceKind::Expr),
                );
            }
        }
        if matches!(node.payload(), AstNodePayload::ExprReference) {
            if let Some(path) = node.path() {
                let mut name = parsing.string(path).to_owned();

                if name.starts_with(b"it.") || name == b"it" {
                    if let Some(ctx) = it_context {
                        if name == b"it" {
                            name = ctx.to_owned();
                        } else {
                            let suffix: BString = name[3..].to_owned().into();
                            name = ctx.to_owned();
                            name.push(b'.');
                            name.extend_from_slice(&suffix);
                        }
                    } else {
                        flat.diagnostics.push(
                            Diagnostic::new(
                                node.region(),
                                diagnostics::DiagnosticPayload::ItNotInItBlock,
                            ),
                        );
                        continue;
                    }
                }

                if is_shadowed_by_pattern(parsing, node_id, name.as_bstr()) {
                    continue;
                }

                if let Some(component) = flat.resolve(name.as_bstr()) {
                    flat.references.insert(
                        node.location(),
                        (component.id(), ReferenceKind::Expr),
                    );
                }
            }
        }
        for child in node.children() {
            stack.push(child.id());
        }
    }
}

fn collect_references(
    stmts: &[AstNode],
    flat: &mut FlatAnalysis,
    it_context: Option<&BStr>,
) {
    for stmt in stmts {
        match stmt.payload() {
            AstNodePayload::Driver(..) | AstNodePayload::InitialDriver => {
                let parsing = stmt.parsing;
                if let Some(target) = stmt.target() {
                    let mut target_str = parsing.string(target).to_owned();
                    if let Some(ctx) = it_context {
                        if target_str.starts_with(b"it.") {
                            let suffix: BString = target_str[3..].to_owned().into();
                            target_str = ctx.to_owned();
                            target_str.push(b'.');
                            target_str.extend_from_slice(&suffix);
                        } else if target_str == b"it" {
                            target_str = ctx.to_owned();
                        }
                    }
                    if let Some(component) = flat.resolve(target_str.as_bstr())
                        && let Some(target_node) = stmt.driver_target_node()
                    {
                        flat.references.insert(target_node.location(), (component.id(), ReferenceKind::DriverTarget));
                    }
                }
                if let Some(expr_node) = stmt.driver() {
                    collect_references_in_expr(
                        &expr_node,
                        flat,
                        it_context,
                    );
                }
            }
            AstNodePayload::BidirectionalDriver => {
                let parsing = stmt.parsing;
                if let (Some(lhs_node), Some(rhs_node)) = (stmt.connection_lhs(), stmt.connection_rhs()) {
                    for side_node in [&lhs_node, &rhs_node] {
                        if let Some(side_path) = side_node.path() {
                            let mut side_str = parsing.string(side_path).to_owned();
                            if let Some(ctx) = it_context {
                                if side_str.starts_with(b"it.") {
                                    let suffix: BString = side_str[3..].to_owned().into();
                                    side_str = ctx.to_owned();
                                    side_str.push(b'.');
                                    side_str.extend_from_slice(&suffix);
                                } else if side_str == b"it" {
                                    side_str = ctx.to_owned();
                                }
                            }
                            if let Some(component) =
                                flat.resolve(side_str.as_bstr())
                            {
                                flat.references
                                    .insert(side_node.location(), (component.id(), ReferenceKind::Expr));
                            }
                        }
                    }
                }
            }
            AstNodePayload::Submodule(submodule) => {
                let name = stmt.parsing.string(submodule.name.text);
                let children = stmt.children();
                if let Some(it_block) = children
                    .iter()
                    .find(|c| matches!(c.payload(), AstNodePayload::It))
                    && let Some(block) = it_block.it_body()
                {
                    let name_with_context =
                        if let Some(ctx) = it_context {
                            let mut new_name = BString::from(ctx);
                            new_name.push(b'.');
                            new_name.extend_from_slice(name);
                            new_name
                        } else {
                            BString::from(name)
                        };
                    collect_references(
                        &block.children(),
                        flat,
                        Some(name_with_context.as_bstr()),
                    );
                }
            }
            AstNodePayload::Component(component) => {
                let name = stmt.parsing.string(component.name.text);
                for child in stmt.children() {
                    if matches!(child.payload(), AstNodePayload::ExprReference) {
                        if let Some(path) = child.path() {
                            let mut ref_name = stmt.parsing.string(path).to_owned();
                            if let Some(ctx) = it_context {
                                if ref_name.starts_with(b"it.") {
                                    let suffix: BString = ref_name[3..].to_owned().into();
                                    ref_name = ctx.to_owned();
                                    ref_name.push(b'.');
                                    ref_name.extend_from_slice(&suffix);
                                } else if ref_name == b"it" {
                                    ref_name = ctx.to_owned();
                                }
                            }
                            if let Some(component) =
                                flat.resolve(ref_name.as_bstr())
                            {
                                flat.references.insert(
                                    child.location(),
                                    (component.id(), ReferenceKind::Expr),
                                );
                            }
                        }
                    } else if let Some(block) = child.it_body() {
                        let name_with_context =
                            if let Some(ctx) = it_context {
                                let mut new_name = BString::from(ctx);
                                new_name.push(b'.');
                                new_name.extend_from_slice(name);
                                new_name
                            } else {
                                BString::from(name)
                            };
                        collect_references(
                            &block.children(),
                            flat,
                            Some(name_with_context.as_bstr()),
                        );
                    } else if component.kind == ComponentKind::Memory
                        && matches!(child.payload(), AstNodePayload::ModDefStmtBlock)
                    {
                        let name_with_context =
                            if let Some(ctx) = it_context {
                                let mut new_name = BString::from(ctx);
                                new_name.push(b'.');
                                new_name.extend_from_slice(name);
                                new_name
                            } else {
                                BString::from(name)
                            };
                        collect_references(
                            &child.children(),
                            flat,
                            Some(name_with_context.as_bstr()),
                        );
                    }
                }
            }
            AstNodePayload::OnRegion => {
                if let (Some(clock_expr), Some(body)) = (stmt.on_region_clock(), stmt.on_region_body()) {
                    collect_references_in_expr(&clock_expr, flat, it_context);
                    collect_references(&body.children(), flat, it_context);
                }
            }
            AstNodePayload::IndexedDriver(_) => {
                let parsing = stmt.parsing;
                if let Some(target) = stmt.target() {
                    let mut target_str = parsing.string(target).to_owned();
                    if let Some(ctx) = it_context {
                        if target_str.starts_with(b"it.") {
                            let suffix: BString = target_str[3..].to_owned().into();
                            target_str = ctx.to_owned();
                            target_str.push(b'.');
                            target_str.extend_from_slice(&suffix);
                        } else if target_str == b"it" {
                            target_str = ctx.to_owned();
                        }
                    }
                    if let Some(component) = flat.resolve(target_str.as_bstr())
                        && let Some(target_node) = stmt.driver_target_node()
                    {
                        flat.references.insert(target_node.location(), (component.id(), ReferenceKind::DriverTarget));
                    }
                }
                if let Some(index_node) = stmt.driver_index() {
                    collect_references_in_expr(
                        &index_node,
                        flat,
                        it_context,
                    );
                }
                if let Some(expr_node) = stmt.driver() {
                    collect_references_in_expr(
                        &expr_node,
                        flat,
                        it_context,
                    );
                }
            }
            AstNodePayload::Socket(socket) => {
                let name = stmt.parsing.string(socket.name);
                for child in stmt.children() {
                    if let Some(block) = child.it_body() {
                        let name_with_context =
                            if let Some(ctx) = it_context {
                                let mut new_name = BString::from(ctx);
                                new_name.push(b'.');
                                new_name.extend_from_slice(name);
                                new_name
                            } else {
                                BString::from(name)
                            };
                        collect_references(
                            &block.children(),
                            flat,
                            Some(name_with_context.as_bstr()),
                        );
                    }
                }
            }
            AstNodePayload::Let => {
                for binding in stmt.let_bindings() {
                    if let Some(rhs) = binding.let_binding_expr() {
                        collect_references_in_expr(&rhs, flat, it_context);
                    }
                }
                if let Some(body) = stmt.let_body() {
                    if matches!(body.payload(), AstNodePayload::ArmBlock) {
                        collect_references(&body.children(), flat, it_context);
                    } else {
                        collect_references(&[body.clone()], flat, it_context);
                    }
                }
            }
            AstNodePayload::If => {
                let children = stmt.children();
                for (guard, body) in if_arm_children(&children) {
                    if let Some(guard) = guard {
                        collect_references_in_expr(guard, flat, it_context);
                    }
                    if matches!(body.payload(), AstNodePayload::ArmBlock) {
                        collect_references(
                            &body.children(),
                            flat,
                            it_context,
                        );
                    } else {
                        collect_references(&[body.clone()], flat, it_context);
                    }
                }
            }
            AstNodePayload::Match => {
                let children = stmt.children();
                if let Some(subject) = children.first() {
                    collect_references_in_expr(subject, flat, it_context);
                }
                for (_pat_opt, body) in match_arm_children(&children) {
                    match body.payload() {
                        AstNodePayload::ArmBlock => {
                            collect_references(
                                &body.children(),
                                flat,
                                it_context,
                            );
                        }
                        _ => {
                            collect_references(
                                &[body.clone()],
                                flat,
                                it_context,
                            );
                        }
                    }
                }
            }
            AstNodePayload::ModDefStmtUnused => {
                let parsing = stmt.parsing;
                if let Some(path_node) = stmt.unused_path_node()
                    && let Some(path_interned) = path_node.path()
                {
                    let mut resolved =
                        parsing.string(path_interned).to_owned();
                    resolve_it_path(
                        &mut resolved,
                        find_it_context(&stmt).as_deref().map(BStr::new),
                    );
                    if let Some(component) =
                        flat.resolve(resolved.as_bstr())
                    {
                        flat.references
                            .insert(path_node.location(), (component.id(), ReferenceKind::Unused));
                    }
                }
            }
            AstNodePayload::ModDefStmtBlock => {
                collect_references(
                    &stmt.children(),
                    flat,
                    it_context,
                );
            }
            _ => {}
        }
    }
}

fn resolve_path_component(
    node: &AstNode<'_>,
    parsing: &Parsing,
    flat: &mut FlatAnalysis,
    it_context: Option<&BStr>,
) -> Option<Element> {
    if let Some(path_interned) = node.path() {
        let mut resolved = parsing.string(path_interned).to_owned();
        if resolved.starts_with(b"it.") || resolved == b"it" {
            if let Some(ctx) = it_context {
                if resolved == b"it" {
                    resolved = ctx.to_owned();
                } else {
                    let suffix: BString = resolved[3..].to_owned().into();
                    resolved = ctx.to_owned();
                    resolved.push(b'.');
                    resolved.extend_from_slice(&suffix);
                }
            }
        }
        return flat.resolve(resolved.as_bstr());
    }
    None
}

pub(crate) fn fold_self<'a>(path: &'a BStr) -> Cow<'a, BStr> {
    match path.strip_prefix(b"self.") {
        Some(stripped) => Cow::Borrowed(BStr::new(stripped)),
        None => Cow::Borrowed(path),
    }
}

pub(crate) fn fold_self_in_place(path: &mut BString) {
    if path.starts_with(b"self.") {
        let stripped = path[5..].to_vec();
        path.clear();
        path.extend_from_slice(&stripped);
    }
}

pub(crate) fn resolve_it_path(
    path: &mut BString,
    it_context: Option<&BStr>,
) {
    if path.starts_with(b"it.") || path == b"it" {
        if let Some(ctx) = it_context {
            if path == b"it" {
                *path = ctx.to_owned();
            } else {
                let suffix: BString = path[3..].to_owned().into();
                path.clear();
                path.extend_from_slice(ctx);
                path.push(b'.');
                path.extend_from_slice(&suffix);
            }
        }
    }
}

pub(crate) fn resolve_it_path_to_owned(
    path: &BStr,
    it_context: Option<&BStr>,
) -> BString {
    let mut resolved = BString::from(path);
    resolve_it_path(&mut resolved, it_context);
    resolved
}

pub(crate) fn find_it_context(node: &AstNode<'_>) -> Option<BString> {
    let parsing = node.parsing();
    let mut current_id = node.id();
    while let Some(parent_id) = parsing.ast_node(current_id).parent {
        let parent = parsing.ast_node(parent_id);
        match parent.payload() {
            AstNodePayload::Submodule(module) => {
                return Some(parsing.string(module.name.text).to_owned());
            }
            AstNodePayload::Component(component) => {
                return Some(parsing.string(component.name.text).to_owned());
            }
            AstNodePayload::Socket(socket) => {
                return Some(parsing.string(socket.name).to_owned());
            }
            _ => {}
        }
        current_id = parent_id;
    }
    None
}
