use std::sync::Arc;

use bstr::{BStr, BString, ByteSlice};
use indexmap::IndexMap;

use crate::analysis::Location;
use crate::analysis::component::{ComponentAnalysis, ComponentId, ReferenceKind};
use crate::analysis::domain::Domain;
use crate::analysis::symbols::SymbolId;
use crate::common::source::Region;
use crate::common::{ComponentKind, Flow};
use crate::db::Builder;
use crate::diagnostics::Diagnostic;
use crate::syntax::ast::AstNode;
use crate::syntax::payload::AstNodePayload;
use crate::types::Type;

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

    component_elements: IndexMap<ComponentId, ElementId>,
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

    pub(crate) fn resolve_dotted(&self, path: &BStr) -> Option<ElementId> {
        let segments: Vec<BString> = path
            .split(|&b| b == b'.')
            .map(BString::from)
            .collect();
        self.resolve_names(&segments)
    }

    pub(crate) fn type_of_dotted(&self, path: &BStr) -> Option<Type> {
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
        let mut cur = self.root;
        for segment in path.segments() {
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
        if path.0.is_empty() {
            return BString::from("self");
        }
        let mut out = BString::from(Vec::new());
        for (i, segment) in path.0.iter().enumerate() {
            if i > 0 {
                out.push(b'.');
            }
            out.extend_from_slice(segment);
        }
        out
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

    pub fn element_of(&self, component_id: ComponentId) -> Option<ElementId> {
        self.component_elements.get(&component_id).copied()
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Shape {
    Declared,
    SubmodulePort,
    SubmoduleChannel,
    OwnChannel,
}

pub(crate) fn build_element_analysis(
    builder: &mut Builder,
    symbol_id: SymbolId,
) -> Arc<ElementAnalysis> {
    let component_analysis = builder.get_component_analysis(symbol_id);
    let moddef_location = builder.get_symboltable().symbol(symbol_id).location();
    let analysis =
        ElementAnalysis::from_component_analysis(symbol_id, moddef_location, &component_analysis);
    debug_assert_eq!(
        analysis.component_elements.len(),
        component_analysis.components().len(),
        "element transform lost or duplicated components"
    );
    Arc::new(analysis)
}

impl ElementAnalysis {
    fn from_component_analysis(
        moddef: SymbolId,
        moddef_location: Location,
        component_analysis: &ComponentAnalysis,
    ) -> ElementAnalysis {
        let root = ElementId(0);
        let mut analysis = ElementAnalysis {
            moddef,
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
            component_elements: IndexMap::new(),
        };
        analysis.insert_root(moddef_location);

        let mut all_paths: IndexMap<ElementPath, ElementId> = IndexMap::new();
        all_paths.insert(ElementPath::from_names(Vec::new()), root);

        for (path, component) in component_analysis.components() {
            let segments: Vec<BString> = path
                .split(|&b| b == b'.')
                .map(BString::from)
                .collect();
            let shape = match (
                component.submodule_owned(),
                component.socket_channel(),
                segments.len(),
            ) {
                (false, false, 1) => Shape::Declared,
                (true, false, 2) => Shape::SubmodulePort,
                (true, true, 3) => Shape::SubmoduleChannel,
                (false, true, 2) => Shape::OwnChannel,
                _ => panic!("unexpected component shape: {path:?}"),
            };
            analysis.register_shape(shape, &segments, &component, &mut all_paths);
        }

        analysis.carry_over(component_analysis);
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
        template: &crate::analysis::component::Component,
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
            location: template.location(),
            name_region: template.name_region(),
            flow: None,
            component_kind: None,
            typ: None,
            synthetic: false,
            default_expr: None,
            depth: None,
            clock: None,
            domain: None,
            socket_channel: false,
            submodule_owned: template.submodule_owned(),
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
        component: &crate::analysis::component::Component,
        all_paths: &mut IndexMap<ElementPath, ElementId>,
    ) {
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
            parent = self.ensure_prefix(parent, name, *kind, component, all_paths);
        }

        let leaf = segments.last().unwrap().clone();
        let mut path = self.canonical.get(&parent).unwrap().clone();
        path.push(leaf);
        let id = ElementId(self.elements.len() as u32);
        let element = Element {
            id,
            kind: ElementKind::Component,
            location: component.location(),
            name_region: component.name_region(),
            flow: Some(component.flow()),
            component_kind: component.kind(),
            typ: component.typ(),
            synthetic: component.synthetic(),
            default_expr: component.default_expr(),
            depth: component.depth(),
            clock: component.clock(),
            domain: component.domain().cloned(),
            socket_channel: component.socket_channel(),
            submodule_owned: component.submodule_owned(),
            instantiated: None,
        };
        self.insert(parent, path.clone(), element);
        all_paths.insert(path, id);
        self.component_elements.insert(component.id(), id);
    }

    fn carry_over(&mut self, component_analysis: &ComponentAnalysis) {
        for (component_id, element_id) in &self.component_elements {
            if let Some(canonical) = component_analysis.clock_canonical(*component_id) {
                let canonical_element = self.component_elements[&canonical];
                self.clock_canonical.insert(*element_id, canonical_element);
            }
        }
        self.implicit_clock = component_analysis
            .implicit_clock()
            .map(|component_id| self.component_elements[&component_id]);
        self.clock_sources = component_analysis
            .clock_sources()
            .iter()
            .map(|component_id| self.component_elements[component_id])
            .collect();

        self.platform = component_analysis.platform();

        self.references = component_analysis
            .references()
            .iter()
            .map(|(location, (component_id, kind))| {
                (
                    location.clone(),
                    (self.component_elements[component_id], *kind),
                )
            })
            .collect();

        self.diagnostics = component_analysis.diagnostics();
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
