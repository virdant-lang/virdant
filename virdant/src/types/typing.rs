//! Defines the `Typing` struct, the central type-inference and checking
//! engine annotating AST nodes with types and collecting diagnostics,
//! plus `ExprRoot`, `Primitive`, and `Tag` types, orchestrating the
//! `check` and `infer` submodules.

mod check;
mod infer;

use std::sync::Arc;

use bstr::{BStr, BString, ByteSlice};
use indexmap::IndexSet;
use indexmap::IndexMap;

use crate::analysis::element::{ElementAnalysis, ElementId};
use crate::analysis::element::{find_it_context, fold_self_in_place, resolve_it_path};
use crate::analysis::symbols::{Symbol, SymbolId};
use crate::common::WordValue;
use crate::common::{BinOp, ComponentKind, Flow, UnOp as UnOp, Width};
use crate::db::Builder;
use crate::diagnostics::{self, Diagnostic, DiagnosticLevel, DiagnosticPayload};
use crate::analysis::location::Location;
use crate::package::PackageId;
use crate::syntax::ast::{AstNode, AstNodeId, match_arm_children};
use crate::syntax::parsing::Parsing;
use crate::syntax::payload::{self, AstNodePayload};
use crate::types::context::Referent;

use super::context::TypingContext;
use super::substitute::substitute;
use super::typ::Type;

#[derive(Debug)]
pub struct Typing {
    item: Symbol,
    exprroot: ExprRoot,
    typs: IndexMap<AstNodeId, Type>,
    /// Cache of let-binding beta-reduction checks within this pass,
    /// keyed by the RHS expression node.  Each expression is annotated
    /// exactly once, so the RHS of a `let` binding must be checked at
    /// most once per pass: the first use of the binding checks it, and
    /// later uses reuse the recorded result (`None` = the check failed).
    let_attempts: IndexMap<AstNodeId, Option<Type>>,
    diagnostics: Vec<Diagnostic>,
    use_locations: IndexMap<BString, Vec<Location>>, // TODO should be use for Referents
    tags: IndexMap<Location, Tag>,
}

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct ExprRoot {
    pub location: Location,
}

impl ExprRoot {
    pub fn new(location: Location) -> ExprRoot {
        ExprRoot { location }
    }

    pub fn location(&self) -> Location {
        self.location.clone()
    }

    pub fn package(&self) -> PackageId {
        self.location.package()
    }
}

#[derive(Debug, Clone)]
pub enum Primitive {
    Any,
    All,
    Cast,
    TryCast,
    Word,
    Sext,
    Zext,
    Trunc,
    Mux,
    AsClock,
}


#[derive(Debug, Clone)]
pub enum Tag {
    None,
    SymbolResolution(SymbolId),
    PrimitiveResolution(Primitive),
    ReferentResolution(Referent),
}

impl Tag {
    pub fn symbol_id(&self) -> Option<SymbolId> {
        if let Tag::SymbolResolution(symbol_id) = self {
            Some(*symbol_id)
        } else {
            None
        }
    }

    pub fn primitive(&self) -> Option<Primitive> {
        if let Tag::PrimitiveResolution(primitive) = self {
            Some(primitive.clone())
        } else {
            None
        }
    }
}

impl Typing {
    pub fn item(&self) -> &Symbol {
        &self.item
    }

    pub fn diagnostics(&self) -> Vec<Diagnostic> {
        self.diagnostics.clone()
    }

    pub fn tag(&self, location: Location) -> Tag {
        if let Some(tag) = self.tags.get(&location).cloned() {
            tag
        } else {
            Tag::None
        }
    }

    pub fn reference_use_locations(&self) -> &IndexMap<BString, Vec<Location>> {
        &self.use_locations
    }

    pub fn use_component(&mut self, path: &BStr, location: Location) {
        if !self.use_locations.contains_key(path) {
            self.use_locations.insert(path.to_owned(), vec![]);
        }
        self.use_locations.get_mut(path).unwrap().push(location);
    }

    pub(crate) fn type_of_node(&self, id: AstNodeId) -> Option<&Type> {
        self.typs.get(&id)
    }

    /// Whether a value of type `a` is acceptable where `b` is
    /// expected.  Identical types are compatible; `Bit` and `Reset`
    /// are mutually compatible.
    fn compatible_typs(a: &Type, b: &Type) -> bool {
        a == b
            || matches!(
                (a, b),
                (Type::Bit, Type::Reset) | (Type::Reset, Type::Bit)
            )
    }

    fn flag_wrong_type<'p>(&mut self, builder: &Builder, node: &AstNode<'p>, expected: &Type, actual: &Type) {
        let db = builder.db();
        let current = node.region().package();
        let diag: Diagnostic = Diagnostic::new(
            node.region(),
            diagnostics::WrongType {
                expected: crate::types::render::render_type_in_package(db, current, expected).into(),
                actual: crate::types::render::render_type_in_package(db, current, actual).into(),
            },
        );
        self.diagnostics.push(diag);
    }

    fn flag_unknown<'p, S: Into<BString>>(&mut self, node: &AstNode<'p>, message: S) {
        self.diagnostics.push(Diagnostic::new(
            node.region(),
            diagnostics::Unknown {
                message: message.into(),
            },
        ));
    }

    fn flag_not_word_type<'p>(&mut self, builder: &Builder, node: &AstNode<'p>, typ: &Type) {
        let db = builder.db();
        let current = node.region().package();
        self.diagnostics.push(Diagnostic::new(
            node.region(),
            diagnostics::NotWordType {
                typ: crate::types::render::render_type_in_package(db, current, typ).into(),
            },
        ));
    }

    fn flag_cant_infer<'p>(&mut self, node: &AstNode<'p>) {
        self.diagnostics.push(Diagnostic::new(
            node.region(),
            DiagnosticPayload::CantInfer,
        ));
    }

    fn annotate(&mut self, node: &AstNode<'_>, typ: &Type) {
        let previous = self.typs.insert(node.id(), typ.clone());
        if let Some(previous_typ) = previous {
            if previous_typ != *typ {
                panic!("Node is already annotated with {previous_typ:?}, can't annotate with {typ:?} at {:?}", node.region());
            }
            // Redundant but consistent annotation: restore the original
            // entry (insert already replaced it with an equal type, so
            // no action is needed).
        }
    }

    // True when any expression resolved to a referent whose type couldn't be determined
    // upstream (e.g. a component whose type annotation failed to resolve). In that case
    // the cascade is already explained by an upstream diagnostic, and any missing
    // annotations downstream are expected.
    fn has_unresolved_referent(&self, builder: &mut Builder, symbol_id: SymbolId) -> bool {
        let element_analysis = builder.get_element_analysis(symbol_id);
        for tag in self.tags.values() {
            if let Tag::ReferentResolution(Referent::Component(component_id)) = tag {
                if element_analysis
                    .component(*component_id)
                    .and_then(|e| e.typ().cloned())
                    .is_none()
                {
                    return true;
                }
            }
        }
        false
    }

    // Checks that in a clean typecheck, all expressions in the tree have an annotation.
    pub fn validate(&mut self, builder: &mut Builder, parsing: &Parsing, symbol_id: SymbolId) {
        if self.diagnostics.iter().any(|diag| diag.level() == DiagnosticLevel::Error) {
            return;
        }
        if builder
            .get_element_analysis(symbol_id)
            .diagnostics()
            .iter()
            .any(|diag| diag.level() == DiagnosticLevel::Error)
        {
            return;
        }
        if self.has_unresolved_referent(builder, symbol_id) {
            return;
        }

        let root_id = self.exprroot.location().ast_node_id();
        let mut queue = vec![root_id];
        while let Some(node_id) = queue.pop() {
            let node = parsing.ast_node(node_id);
            if node.is_expr() && !self.typs.contains_key(&node.id()) {
                self.flag_unknown(&node, "Missing annotation");
            }

            for child in node.children() {
                queue.push(child.id());
            }
        }
    }
}

pub(crate) fn build_type_at(builder: &mut Builder, location: Location) -> Result<Type, Vec<Diagnostic>> {
    let type_index = builder.get_type_index();
    if let Some(typ) = type_index.type_at(location) {
        Ok(typ.clone())
    } else {
        Err(vec![]) // TODO do I actually need diagnostics here?
    }
}

pub(crate) fn typecheck(builder: &mut Builder, symbol_id: SymbolId) -> Arc<Vec<Diagnostic>> {
    let mut diagnostics = vec![];
    let symboltable = builder.get_symboltable();

    let exprroots = builder.get_exprroots();
    let item = symboltable.symbol(symbol_id);

    let mut use_locations: IndexMap<BString, IndexSet<Location>> = IndexMap::new();
    // Paths marked with an `unused` statement, mapped to the locations
    // of the `unused` statements themselves.  Kept apart from
    // `use_locations` so that a mark does not masquerade as a use.
    let mut unused_marks: IndexMap<BString, IndexSet<Location>> = IndexMap::new();

    let parsing = builder.get_parsing(item.package());
    let node: AstNode = parsing.ast_node(item.location().ast_node_id());
    let is_moddef = matches!(node.payload(), AstNodePayload::ModDef(_));
    let element_analysis = if is_moddef {
        Some(builder.get_element_analysis(symbol_id))
    } else {
        None
    };
    if !node.contains_errors() {
        diagnostics.extend(typecheck_item(builder, item, &exprroots, &mut use_locations));
        let mut already_unused: IndexSet<BString> = IndexSet::new();
        collect_unused(node.clone(), &mut use_locations, &mut already_unused, &mut unused_marks, &mut diagnostics);
        if let Some(element_analysis) = &element_analysis {
            collect_bidirectional_drivers(builder, symbol_id, node.clone(), &mut use_locations, element_analysis, &mut diagnostics);
            collect_irrelevant_driver_blocks(node.clone(), element_analysis, &mut diagnostics);
        }
    }

    if let AstNodePayload::ModDef(moddef) = node.payload() && !moddef.is_ext {
        // Unused varibles and read from sink warnings
        let element_analysis = element_analysis.as_ref().unwrap();
        // When this module declares exactly one Clock-typed component,
        // regs may omit their `on` clause and are implicitly clocked
        // by it.  That implicit use is not written as an expression (no
        // `on <CLOCK>` reference exists to record a use location), so
        // the implicit clock is exempt from the unused-signal warning
        // as long as some reg/outgoing reg/memory actually omits its
        // `on` clause.  A module whose regs all name their clock
        // explicitly (or that has no regs or memories at all) has no
        // implicit use, and the clock is reported unused like any other
        // unreferenced signal.
        let has_implicitly_clocked_reg = node
            .children()
            .into_iter()
            .any(|stmt| {
                matches!(
                    stmt.payload(),
                    AstNodePayload::Component(component)
                        if matches!(
                            component.kind,
                            ComponentKind::Reg
                                | ComponentKind::OutgoingReg
                                | ComponentKind::Memory
                        ) && stmt.clock().is_none()
                )
            });
        for id in element_analysis.components() {
            let component = element_analysis.component(id).unwrap();
            let path = element_analysis.path_string(id);
            // An `unused` mark claims the component is never used.  If
            // the component does have use locations (or is the implicit
            // clock of a reg omitting its `on` clause), the claim is
            // false and is flagged as an error.
            let implicitly_used = element_analysis.implicit_clock() == Some(id)
                && has_implicitly_clocked_reg;
            // An `outgoing` port of the module itself is a sink-only
            // component: it is driven here and read only by the parent,
            // so `unused` (which means "never read here") is
            // meaningless on it.  An `outgoing wire` is Duplex
            // (readable internally), but declaring one already signals
            // the intent to use it, so marking it `unused` warns
            // rather than errors.  Socket channels carry other kinds,
            // so they are not caught here.  The mark itself is not a
            // read and never triggers ReadFromSink; marking a sink is
            // only ever the error below.
            let is_outgoing_sink = component.component_kind() == ComponentKind::Outgoing
                && component.flow() == Flow::Sink;
            let is_outgoing_wire = component.component_kind() == ComponentKind::OutgoingWire;
            if unused_marks.contains_key(&path) {
                if is_outgoing_sink {
                    for location in &unused_marks[&path] {
                        let region = builder.get_location_region(location.clone());
                        diagnostics.push(Diagnostic::new(
                            region,
                            diagnostics::UnusedOnSink {
                                path: path.clone(),
                            },
                        ));
                    }
                } else if is_outgoing_wire {
                    for location in &unused_marks[&path] {
                        let region = builder.get_location_region(location.clone());
                        diagnostics.push(Diagnostic::new(
                            region,
                            diagnostics::UnusedOnOutgoingWire {
                                path: path.clone(),
                            },
                        ));
                    }
                } else if use_locations.contains_key(&path) || implicitly_used {
                    for location in &unused_marks[&path] {
                        let region = builder.get_location_region(location.clone());
                        diagnostics.push(Diagnostic::new(
                            region,
                            diagnostics::UnusedButUsed {
                                path: path.clone(),
                            },
                        ));
                    }
                }
            }
            if component.can_source()
                && !use_locations.contains_key(&path)
                && !unused_marks.contains_key(&path)
                && !component.synthetic()
                // A component whose type failed to resolve is already
                // diagnosed; do not pile an unused warning on it.
                && component.typ().is_some()
                && (element_analysis.implicit_clock() != Some(id)
                    || !has_implicitly_clocked_reg)
                && !matches!(
                    component.component_kind(),
                    ComponentKind::OutgoingReg
                        | ComponentKind::Bus
                        | ComponentKind::Net
                )
            {
                // Underline just the declared name, not the whole
                // declaration (which can include a driver block).
                let region = component
                    .name_region()
                    .copied()
                    .unwrap_or_else(|| builder.get_location_region(component.location()));
                diagnostics.push(Diagnostic::new(
                    region,
                    diagnostics::UnusedSource {
                        path: path.into(),
                    },
                ));
            } else if component.flow() == Flow::Sink && use_locations.contains_key(&path) {
                for location in &use_locations[&path] {
                    let region = builder.get_location_region(location.clone());
                    diagnostics.push(Diagnostic::new(
                        region,
                        diagnostics::ReadFromSink {
                            path: path.clone(),
                        },
                    ));
                }
            }
        }
    }

    Arc::new(diagnostics)
}

fn typecheck_item(
    builder: &mut Builder,
    item: Symbol,
    exprroots: &[ExprRoot],
    use_locations: &mut IndexMap<BString, IndexSet<Location>>,
) -> Vec<Diagnostic> {
    let mut diagnostics = vec![];
    for exprroot in exprroots {
        if exprroot.package() == item.package() && item_for(builder, exprroot.location()).id() == item.id() {
            let typing = builder.get_typing(exprroot.clone());
            diagnostics.extend(typing.diagnostics());

            let typing_use_locations = typing.reference_use_locations();
            for (path, locations) in typing_use_locations.iter() {
                if !use_locations.contains_key(path.as_bstr()) {
                    use_locations.insert(path.clone(), IndexSet::new());
                }
                let t = use_locations.get_mut(path.as_bstr()).unwrap();
                t.extend(locations.clone());
            }
        }
    }
    diagnostics
}

fn collect_unused(
    node: AstNode<'_>,
    use_locations: &mut IndexMap<BString, IndexSet<Location>>,
    already_unused: &mut IndexSet<BString>,
    unused_marks: &mut IndexMap<BString, IndexSet<Location>>,
    diagnostics: &mut Vec<crate::diagnostics::Diagnostic>,
) {
    if let AstNodePayload::ModDefStmtUnused = node.payload() {
        let path_node = node.child(0);
        if let Some(path) = path_node.path() {
            let parsing = node.parsing();
            let path_str = parsing.string(path);
            let mut resolved_path = path_str.to_owned();
            let it_context = find_it_context(&node);

            if resolved_path.starts_with(b"it.") || resolved_path == b"it" {
                // `it` outside an it block is an error.
                let Some(ctx) = &it_context else {
                    diagnostics.push(Diagnostic::new(
                        path_node.region(),
                        diagnostics::DiagnosticPayload::ItNotInItBlock,
                    ));
                    return;
                };
                // Rewrite `it` / `it.foo` to the enclosing context name.
                resolve_it_path(&mut resolved_path, Some(ctx.as_bstr()));
            } else if let Some(ctx) = &it_context {
                // Inside an it-block: flag paths that use the component name
                // directly instead of 'it'.
                let mut ctx_dot = ctx.to_owned();
                ctx_dot.push(b'.');
                if resolved_path == ctx.as_bytes()
                    || resolved_path.starts_with(ctx_dot.as_bytes())
                {
                    diagnostics.push(Diagnostic::new(
                        path_node.region(),
                        diagnostics::NotIt {
                            component: ctx.to_owned(),
                        },
                    ));
                }
            }

            if already_unused.contains(&resolved_path) {
                diagnostics.push(Diagnostic::new(
                    path_node.region(),
                    diagnostics::RedundantUnused {
                        path: resolved_path.clone(),
                    },
                ));
            } else {
                already_unused.insert(resolved_path.clone());
            }
            unused_marks.entry(resolved_path).or_default().insert(path_node.location());
        }
    }
    for child in node.children() {
        collect_unused(child, use_locations, already_unused, unused_marks, diagnostics);
    }
}


/// Warns about it-blocks that make no use of the component they are
/// attached to.
///
/// An it-block exists to describe how the component it is attached to
/// relates to the rest of the module: its drivers should read `it`
/// (the component flows into what the block drives) or drive `it`
/// (the block defines the component's value).  A block in which no
/// reference resolves to the component at all is irrelevant: its
/// drivers run unconditionally, exactly as they would if they were
/// written at moddef level, so the block communicates nothing and can
/// be removed (or is missing the `it` it meant to use).
///
/// For a submodule instance or socket, a reference to any of its
/// channels (`it.a`, spelled `it` or by the instance's name) counts
/// as a use of the instance.
///
/// An `it`-prefixed path that resolves to no component -- eg a side of
/// a whole-socket `:=:` connection (`m.busif :=: it.busif`), where the
/// socket instance itself is not a component -- still counts: the
/// path's it-context is checked, so `it` is only credited to the block
/// it actually refers to.
///
/// A reference to the component by its bare name still counts as a
/// use (the block does depend on it); the `NotIt` warning already
/// asks for it to be spelled `it`.  So does an `unused` mark: a block
/// whose only content is `unused it` (the idiom for silencing the
/// unused-signal warning on, say, a clock) is deliberate, not
/// irrelevant.
///
/// An empty block is not reported here: `EmptyDriverBlock` already
/// covers it.
fn collect_irrelevant_driver_blocks(
    node: AstNode<'_>,
    element_analysis: &ElementAnalysis,
    diagnostics: &mut Vec<Diagnostic>,
) {
    if matches!(
        node.payload(),
        AstNodePayload::Component(_)
            | AstNodePayload::Submodule(_)
            | AstNodePayload::Socket(_)
    ) {
        let parsing = node.parsing();
        let name = match node.payload() {
            AstNodePayload::Component(component) => parsing.string(component.name.text).to_owned(),
            AstNodePayload::Submodule(module) => parsing.string(module.name.text).to_owned(),
            AstNodePayload::Socket(socket) => parsing.string(socket.name).to_owned(),
            _ => unreachable!(),
        };
        if let Some(it_block) = node
            .children()
            .into_iter()
            .find(|c| matches!(c.payload(), AstNodePayload::It))
        {
            let block = &it_block.children()[0];
            // An empty block already warns via `EmptyDriverBlock`.
            if !block.children().is_empty() {
                let owner_ids: IndexSet<ElementId> = element_analysis
                    .resolve_dotted(name.as_bstr())
                    .map(|owner| {
                        let mut ids = IndexSet::new();
                        ids.insert(owner);
                        ids.extend(element_analysis.children_of(owner).iter().copied());
                        ids
                    })
                    .unwrap_or_default();
                if !walk_uses_owner(&block, element_analysis, &owner_ids, name.as_bstr()) {
                    diagnostics.push(Diagnostic::new(
                        node.region(),
                        diagnostics::IrrelevantDriverBlock {
                            component: name,
                        },
                    ));
                }
            }
        }
    }
    for child in node.children() {
        collect_irrelevant_driver_blocks(child, element_analysis, diagnostics);
    }
}

/// Whether `node` or any node in its subtree records a reference (of
/// any kind: expression use, driver target, or `unused` mark) to one
/// of the components in `owner_ids`, or contains an `it`-prefixed
/// path in the owner's it-context that resolves to no component
/// (eg a whole-socket `:=:` side).
fn walk_uses_owner(
    node: &AstNode<'_>,
    element_analysis: &ElementAnalysis,
    owner_ids: &IndexSet<ElementId>,
    owner_name: &BStr,
) -> bool {
    if element_analysis
        .component_at(node.location())
        .is_some_and(|id| owner_ids.contains(&id))
    {
        return true;
    }
    if let Some(path_interned) = node.path() {
        let raw = node.parsing().string(path_interned);
        if (raw.as_bytes() == b"it" || raw.starts_with(b"it."))
            && find_it_context(node).is_some_and(|ctx| ctx.as_bstr() == owner_name)
        {
            return true;
        }
    }
    node.children()
        .into_iter()
        .any(|child| walk_uses_owner(&child, element_analysis, owner_ids, owner_name))
}

fn collect_bidirectional_drivers(
    builder: &mut Builder,
    item: SymbolId,
    node: AstNode<'_>,
    use_locations: &mut IndexMap<BString, IndexSet<Location>>,
    element_analysis: &crate::analysis::element::ElementAnalysis,
    diagnostics: &mut Vec<Diagnostic>,
) {
    if let AstNodePayload::BidirectionalDriver = node.payload() {
        let parsing = node.parsing();

        for child_idx in 0..2 {
            let path_node = node.child(child_idx);
            if let Some(path) = path_node.path() {
                let path_str = parsing.string(path);
                let original_path = path_str.to_owned();
                let mut resolved_path = path_str.to_owned();
                resolve_it_path(
                    &mut resolved_path,
                    find_it_context(&node).as_deref().map(BStr::new),
                );
                fold_self_in_place(&mut resolved_path);

                if let Some(comp) = element_analysis
                    .resolve_dotted(resolved_path.as_bstr())
                    .and_then(|id| element_analysis.component(id))
                {
                    if comp.can_source() {
                        use_locations.entry(resolved_path.clone()).or_default().insert(path_node.location());
                    }
                } else {
                    // If resolution fails, check if it's a socket prefix
                    // (i.e., there are components that start with this path).
                    let mut is_socket_prefix = false;
                    let mut prefix = String::new();
                    prefix.push_str(resolved_path.to_str_lossy().as_ref());
                    prefix.push('.');

                    for id in element_analysis.components() {
                        if element_analysis.path_string(id).to_str_lossy().starts_with(&prefix) {
                            is_socket_prefix = true;
                            break;
                        }
                    }

                    // An empty socket (no channels) registers no
                    // components, so a connection side naming the socket
                    // instance itself (`baz.foo`) fails the prefix check
                    // even though it is a valid socket reference.
                    // Resolve it structurally: if the path names a socket
                    // instance, accept it (there is simply nothing to
                    // connect or mark used).
                    let is_socket_instance = !is_socket_prefix
                        && crate::queries::check::resolve_mono_socket(
                            builder,
                            item,
                            resolved_path.as_bstr(),
                        )
                        .is_some();

                    if !is_socket_prefix && !is_socket_instance {
                        // The resolved path is neither a direct component nor a
                        // socket prefix; generate an error.
                        // Use original path if it was an "it" reference
                        let error_path = if path_str.starts_with(b"it.") || path_str == b"it" {
                            original_path
                        } else {
                            resolved_path.clone()
                        };
                        diagnostics.push(Diagnostic::new(
                            path_node.region(),
                            diagnostics::Unknown {
                                message: format!("Unknown component {}", error_path.to_str_lossy()).into(),
                            },
                        ));
                    }
                }

                let mut prefix = String::new();
                prefix.push_str(resolved_path.to_str_lossy().as_ref());
                prefix.push('.');

                for id in element_analysis.components() {
                    let comp_path = element_analysis.path_string(id);
                    if comp_path.to_str_lossy().starts_with(&prefix) {
                        if element_analysis.component(id).unwrap().can_source() {
                            use_locations.entry(comp_path).or_default().insert(path_node.location());
                        }
                    }
                }
            }
        }
    }

    for child in node.children() {
        collect_bidirectional_drivers(builder, item, child, use_locations, element_analysis, diagnostics);
    }
}


pub(crate) fn item_for(builder: &mut Builder, location: Location) -> Symbol {
    let symboltable = builder.get_symboltable();
    let parsing = builder.get_parsing(location.package());

    let mut node = parsing.ast_node(location.ast_node_id());
    loop {
        if node.is_item() {
            let name = node.name().unwrap();
            let name_str = parsing.string(name);
            return symboltable
                .resolve_item_in_package(name_str, location.package())
                .unwrap()
                .clone();
        }

        if let Some(parent) = node.parent() {
            node = parsing.ast_node(parent.id());
        } else {
            let region = builder.get_location_region(location.clone());
            panic!("No containing item found for location {location:?} at {region:?}");
        }
    }
}

pub(crate) fn build_typing(builder: &mut Builder, exprroot: ExprRoot) -> Arc<Typing> {
    let location = exprroot.location();
    let parsing = builder.get_parsing(location.package());

    let mut current_id = location.ast_node_id();
    // REVIEW walk up until you find the containing item ast node.
    let item_name = loop {
        let current = parsing.ast_node(current_id);
        if current.is_item() {
            break parsing
                .string(current.name().expect("expected containing item to have a name"))
                .to_owned();
        }
        current_id = current
            .parent()
            .expect("expected expr root to be contained in an item")
            .id();
    };
    let symboltable = builder.get_symboltable();
    let item = symboltable
        .resolve_item_in_package(item_name.as_bstr(), location.package())
        .unwrap();
    let context = builder.get_typing_context(item.id());
    let context = extend_context_for_enclosing_stmt_matches(builder, &parsing, location.ast_node_id(), context);

    let node = parsing.ast_node(location.ast_node_id());
    let expected_typ = builder.get_expected_type(exprroot.clone());

    // Check if the expression is the RHS of a driver whose LHS target is
    // unusable in the component analysis: either the component does not
    // exist, or it exists but its declared type failed to resolve.  If so,
    // we still type-check the RHS to catch errors like unknown references,
    // but we skip validate() so that cascading "Missing annotation"
    // diagnostics (caused by the absent expected type) are suppressed.
    let mut skip_validate = false;
    if expected_typ.is_none() {
        if let Some(parent) = node.parent() {
            if matches!(parent.payload(), AstNodePayload::Driver(_)) {
                let mut lhs_path = parsing.string(parent.child(0).path().unwrap()).to_owned();
                // Resolve "it" references, mirroring the logic in build_expected_type.
                let mut ancestor_id = parent.parent().unwrap().id();
                let mut resolved_it_name = None;
                loop {
                    let ancestor = parsing.ast_node(ancestor_id);
                    if ancestor.is_item() { break; }
                    if lhs_path.starts_with(b"it.") || lhs_path == b"it" {
                        if let AstNodePayload::Submodule(module) = ancestor.payload() {
                            resolved_it_name = Some(parsing.string(module.name.text));
                        } else if let AstNodePayload::Component(component) = ancestor.payload() {
                            resolved_it_name = Some(parsing.string(component.name.text));
                        } else if let AstNodePayload::Socket(socket) = ancestor.payload() {
                            resolved_it_name = Some(parsing.string(socket.name));
                        }
                    }
                    ancestor_id = ancestor.parent().unwrap().id();
                }
                if let Some(name) = resolved_it_name {
                    if lhs_path.starts_with(b"it.") {
                        let suffix = lhs_path[3..].to_owned();
                        lhs_path.clear();
                        lhs_path.extend_from_slice(name);
                        lhs_path.push(b'.');
                        lhs_path.extend_from_slice(&suffix);
                    } else {
                        lhs_path = name.to_owned();
                    }
                }
                let element_analysis = builder.get_element_analysis(item.id());
                match element_analysis
                    .resolve_dotted(lhs_path.as_bstr())
                    .and_then(|id| element_analysis.component(id))
                {
                    // The LHS component does not exist (already diagnosed).
                    None => {
                        skip_validate = true;
                    }
                    // The LHS component exists but its declared type failed
                    // to resolve (already diagnosed at the declaration): the
                    // driver has no expected type, so the RHS stays
                    // unannotated.  Skip validate() to suppress the
                    // cascading "Missing annotation" diagnostics.
                    Some(component) if component.typ().is_none() => {
                        skip_validate = true;
                    }
                    Some(_) => {}
                }
            }
        }
    }

    let diagnostics = vec![];
    let mut typing = Typing {
        item: item.clone(),
        exprroot: exprroot.clone(),
        typs: IndexMap::new(),
        let_attempts: IndexMap::new(),
        diagnostics,
        use_locations: IndexMap::new(),
        tags: IndexMap::new(),
    };

    // if there is no expected type, you can't type check the expression.
    if let Some(expected_typ) = expected_typ {
        let _ = typing.check(builder, context, &node, &expected_typ);
    } else {
        // Still run type inference to catch errors like unknown components,
        // even if we don't have an expected type
        match typing.infer(builder, context, &node) {
            Ok(None) => {
                // Only report "can't infer" if it's not a driver expression
                if !matches!(node.parent().unwrap().payload(), AstNodePayload::Driver(_)) {
                    typing.diagnostics.push(Diagnostic::new(
                        node.region(),
                        diagnostics::Todo {
                            message: format!("Can't typecheck expression because we don't know what type it should have").into(),
                        },
                    ));
                }
            }
            Ok(Some(typ)) => {
                typing.typs.insert(node.id(), typ);
            }
            _ => (),
        }
    }

    if !skip_validate {
        typing.validate(builder, &parsing, item.id());
    }

    Arc::new(typing)
}


/// Walk up from `start_id` through the AST, collecting pattern-bound variable bindings
/// from any enclosing `ModDefStmtMatch` arms, and push them onto `context`.
/// This allows pattern-bound variables (e.g. `r` in `with @Done(r) => { result := r }`)
/// to be resolved when type-checking driver expressions inside statement-level match arms.
fn extend_context_for_enclosing_stmt_matches(
    builder: &mut Builder,
    parsing: &Parsing,
    start_id: AstNodeId,
    mut context: TypingContext,
) -> TypingContext {
    // Collect all ancestor IDs walking upward from start_id, stopping at item boundaries.
    // The vec is innermost-first (closest ancestor at index 0).
    let mut ancestor_ids: Vec<AstNodeId> = vec![];
    let mut current_id = start_id;
    loop {
        let node = parsing.ast_node(current_id);
        if node.is_item() {
            break;
        }
        match node.parent {
            Some(parent_id) => {
                ancestor_ids.push(parent_id);
                current_id = parent_id;
            }
            None => break,
        }
    }

    // For each enclosing ModDefStmtMatch ancestor, determine which arm contains start_id
    // by checking which arm block is itself an ancestor of start_id.
    // Collect (subject_location, Option<pat_node_id>) pairs; ancestors are innermost-first.
    // `else` arms contribute no pattern bindings, so the pat id is None.
    let mut arm_pats: Vec<(Location, Option<AstNodeId>)> = vec![];
    for &ancestor_id in &ancestor_ids {
        let ancestor = parsing.ast_node(ancestor_id);
        if let AstNodePayload::Match = ancestor.payload() {
            let children = ancestor.children();
            for (pat_opt, block) in match_arm_children(&children) {
                if ancestor_ids.contains(&block.id()) {
                    arm_pats.push((children[0].location(), pat_opt.map(|p| p.id())));
                    break;
                }
            }
        }
    }

    // ancestor_ids are innermost-first, so arm_pats are innermost-first too.
    // Reverse so outermost bindings are pushed first (innermost can shadow outermost).
    arm_pats.reverse();
    for (subject_location, pat_id_opt) in arm_pats {
        let Some(pat_id) = pat_id_opt else { continue };
        let subject_typ = match builder.get_typeof(subject_location) {
            Ok(t) => t,
            Err(_) => continue,
        };
        let pat_node = parsing.ast_node(pat_id);
        context = extend_context_with_stmt_match_pat(builder, &pat_node, &subject_typ, context);
    }

    context
}

/// Given a `ModDefStmtMatch` arm pattern node and the expected (subject) type, extend the
/// typing context with any variables bound by the pattern.  Only `PatCtor` patterns with
/// named payload variables and `PatIdent` patterns contribute bindings;
/// `PatEnumerant`, `PatDontcare`, and `else` arms do not.
fn extend_context_with_stmt_match_pat(
    builder: &mut Builder,
    pat_node: &AstNode<'_>,
    expected_typ: &Type,
    mut context: TypingContext,
) -> TypingContext {
    match pat_node.payload() {
        AstNodePayload::PatIdent(pat_ident) => {
            // Ident patterns bind the entire subject value to the identifier.
            let var_name = pat_node.parsing().string(pat_ident.name).to_owned();
            context = context.push_local(var_name, pat_node.location(), expected_typ.clone());
        }
        AstNodePayload::PatCtor(pat_ctor) => {
            let ctor_name = pat_node.parsing().string(pat_ctor.name);
            let Type::Usual(typedef_id, args) = expected_typ else { return context; };
            let symboltable = builder.get_symboltable();
            let Some(ctor_symbol) = symboltable.slot(*typedef_id, ctor_name) else { return context; };
            let ctor_symbol_id = ctor_symbol.id();
            let sig = builder.get_ctor_signature(ctor_symbol_id);
            let children = pat_node.children();
            for (child, (_param_name, param_typ)) in children.iter().zip(sig.parameters.iter()) {
                // Substitute the def's generic parameters with the
                // type arguments of the subject type, then recurse:
                // nested ctor patterns bind their own payloads, and
                // ident patterns (at any depth) bind the payload.
                let param_typ = substitute(param_typ, args);
                context = extend_context_with_stmt_match_pat(
                    builder, child, &param_typ, context,
                );
            }
        }
        _ => {}
    }
    context
}
