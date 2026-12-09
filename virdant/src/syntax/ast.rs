//! The `AstNode` handle (borrowing a `Parsing`) plus `AstNodeId`, with
//! accessors for parent/children, payload, region/span, names, paths,
//! docstrings, driver targets, and annotation data, plus
//! `match_arm_children`/`if_arm_children` iterators.

use bstr::{BStr, BString, ByteSlice};

use crate::analysis::Location;
use crate::common::{ComponentKind, DriverType, Id, Strength};
use crate::package::PackageId;
use crate::common::source::{Region, Span};
use crate::syntax::payload::{self, AstNodePayload};
use crate::syntax::parsing::{InternedString, Parsing};

#[derive(Clone, Copy, PartialEq, Eq, Hash)]
pub struct AstNodeId(pub Id);

/// The `on`-clause of a component or memory declaration, as written:
/// either `on <CLOCK>` or the bare `async` modifier.
#[derive(Clone, Copy, Debug)]
pub enum OnClause {
    /// `on <EXPR>`: carries the clock expression node's id.
    Clock(AstNodeId),
    /// The bare `async` modifier: the component's domain is `Async`.
    Async,
}

#[derive(Clone)]
pub struct AstNode<'a> {
    pub parsing: &'a Parsing,
    pub id: AstNodeId,
    pub payload: AstNodePayload,
    pub parent: Option<AstNodeId>,
}

impl<'p> std::fmt::Debug for AstNode<'p> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "{:?} {:?}", self.id, &self.payload)
    }
}

fn pub_prefix(is_pub: bool) -> &'static str {
    if is_pub { "pub " } else { "" }
}

fn builtin_prefix(is_builtin: bool) -> &'static str {
    if is_builtin { "builtin " } else { "" }
}

impl<'p> AstNode<'p> {
    pub fn id(&self) -> AstNodeId {
        self.id
    }

    /// The `LetBinding` nodes of a `Let`: every child except the last
    /// (the body).
    pub fn let_bindings(&self) -> Vec<AstNode<'p>> {
        let children = self.children();
        let mut bindings = children;
        bindings.pop();
        bindings
    }

    /// The body of a `Let` (the last child): an `ArmBlock` (statement
    /// form), an `Expr` (`=>` form), or an `If`/`Match` (chained form).
    pub fn let_body(&self) -> Option<AstNode<'p>> {
        self.children().pop()
    }

    /// Whether this `Let` node's body is an `ArmBlock` (the statement
    /// form, which performs rather than produces a value).
    pub fn let_is_statement(&self) -> bool {
        self.let_body()
            .is_some_and(|body| matches!(body.payload(), AstNodePayload::ArmBlock))
    }

    /// The `Str`-literal argument of an `Annotation` node: its unquoted
    /// text (the interned span includes the quotes as written) and the
    /// argument's region (for diagnostics).  `None` when the argument
    /// is not a `Str` literal.
    pub fn annotation_str_arg(&self) -> Option<(BString, Region)> {
        let arg = self.children().into_iter().next()?;
        let AstNodePayload::ExprStrLit(strlit) = arg.payload() else {
            return None;
        };
        Some((unquote(self.parsing.string(strlit.literal)), arg.region()))
    }

    /// The name of a `LetBinding` node.
    pub fn let_binding_name(&self) -> Option<InternedString> {
        match &self.payload {
            AstNodePayload::LetBinding(binding) => Some(binding.name.clone()),
            _ => None,
        }
    }

    /// The RHS `Expr` of a `LetBinding` node (its last child).
    pub fn let_binding_expr(&self) -> Option<AstNode<'p>> {
        self.children().pop()
    }

    pub fn parsing(&self) -> &Parsing {
        self.parsing
    }

    pub fn spelling(&self) -> &BStr {
        self.parsing.source[self.span()].as_bstr()
    }

    /// The parent node, tied to the parsing's lifetime (not the
    /// borrow of `self`): every field of `AstNode` is a copyable
    /// handle, so the returned node does not depend on `&self`.
    pub fn parent(&self) -> Option<AstNode<'p>> {
        let parsing = self.parsing;
        if let Some(parent) = &self.parent {
            Some(parsing.ast_node(*parent))
        } else {
            None
        }
    }

    /// The `n`-th child, tied to the parsing's lifetime (not the borrow
    /// of `self`), so multi-level accessors like `default_expr` can
    /// return grandchild nodes.
    pub fn child(&self, mut n: u16) -> AstNode<'p> {
        let mut ast_node_id = 0;
        loop {
            if self.parsing.parents[ast_node_id] == self.id {
                if n == 0 {
                    let ast_node_id = AstNodeId(ast_node_id.try_into().unwrap());
                    return self
                        .parsing
                        .ast_node(ast_node_id);
                }
                n -= 1;
            }
            ast_node_id += 1;
        }
    }

    pub fn children(&self) -> Vec<AstNode<'p>> {
        let mut result = vec![];
        let num_children = self.parsing.num_children[self.id.index()];
        for i in 0..num_children {
            result.push(self.child(i.try_into().unwrap()));
        }
        result
    }

    pub fn contains_errors(&self) -> bool {
        let mut queue = vec![self.id()];
        while let Some(node_id) = queue.pop() {
            let node = self.parsing.ast_node(node_id);
            if let AstNodePayload::Error = node.payload() {
                return true;
            }
            for child in node.children() {
                queue.push(child.id());
            }
        }
        false
    }

    pub fn payload(&self) -> AstNodePayload {
        self.payload.clone()
    }

    pub fn region(&self) -> Region {
        Region::new(self.parsing.source.package(), self.span())
    }

    pub fn span(&self) -> Span {
        self.parsing.spans[self.id.index()]
    }

    pub fn location(&self) -> Location {
        Location::new(self.package(), self.id)
    }

    pub fn package(&self) -> PackageId {
        self.parsing.package()
    }

    #[allow(dead_code)]
    pub fn dump(&self) {
        self.dump_level(0);
    }

    #[allow(dead_code)]
    pub fn dump_level(&self, level: usize) {
        use bstr::io::BufReadExt;

        let padding = " ".repeat(4 * level);
        let spelling = self.spelling();
        if spelling.byte_lines().collect::<Vec<_>>().len() == 1 {
            eprintln!(
                "{padding}{:}    {:?}    @{} {spelling:?}",
                self.summary(),
                self.id(),
                self.span()
            );
        } else {
            eprintln!(
                "{padding}{:}    {:?}    @{}",
                self.summary(),
                self.id(),
                self.span()
            );
        }
        for child in self.children() {
            child.dump_level(level + 1);
        }
    }

    pub fn summary(&self) -> String {
        let parsing = self.parsing;
        match &self.payload {
            AstNodePayload::Error => format!("Error"),
            AstNodePayload::Package(_) => format!("Package"),
            AstNodePayload::Import(import) => format!("Import {}", parsing.string(import.package.clone())),
            AstNodePayload::ModDef(mod_def) => {
                let ext = if mod_def.is_ext {
                    "ext "
                } else {
                    ""
                };
                let builtin = if mod_def.is_builtin {
                    "builtin "
                } else {
                    ""
                };
                let pub_ = if mod_def.is_pub {
                    "pub "
                } else {
                    ""
                };
                format!("ModDef {pub_}{ext}{builtin}{}", parsing.string(mod_def.name.clone()))
            }
            AstNodePayload::StructDef(struct_def) => format!("StructDef{}{}{}", pub_prefix(struct_def.is_pub), builtin_prefix(struct_def.is_builtin), parsing.string(struct_def.name.clone())),
            AstNodePayload::UnionDef(union_def) => format!("UnionDef{}{}{}", pub_prefix(union_def.is_pub), builtin_prefix(union_def.is_builtin), parsing.string(union_def.name.clone())),
            AstNodePayload::EnumDef(enum_def) => format!("EnumDef{}{}{}", pub_prefix(enum_def.is_pub), builtin_prefix(enum_def.is_builtin), parsing.string(enum_def.name.clone())),
            AstNodePayload::BuiltinDef(builtin_def) => format!("BuiltinDef{}{}", pub_prefix(builtin_def.is_pub), parsing.string(builtin_def.name.clone())),
            AstNodePayload::FnDef(_fn_def) => format!("FnDef"),
            AstNodePayload::SocketDef(socket_def) => format!("SocketDef{}{}{}", pub_prefix(socket_def.is_pub), builtin_prefix(socket_def.is_builtin), parsing.string(socket_def.name.clone())),
            AstNodePayload::Platform(platform) => format!("Platform {}{}{}", pub_prefix(platform.is_pub), builtin_prefix(platform.is_builtin), parsing.string(platform.name.clone())),
            AstNodePayload::Component(component) => format!("Component {:?} {}", component.kind, parsing.string(component.name.text.clone())),
            AstNodePayload::DefaultClause => format!("DefaultClause"),
            AstNodePayload::Driver(_driver) => format!("Driver"),
            AstNodePayload::IndexedDriver(driver) => format!("IndexedDriver {:?}", driver.index),
            AstNodePayload::OnRegion => format!("OnRegion"),
            AstNodePayload::BidirectionalDriver => format!("BidirectionalDriver"),
            AstNodePayload::InitialDriver => format!("InitialDriver"),
            AstNodePayload::Submodule(_module) => format!("Module"),
            AstNodePayload::ModDefStmtBlock => format!("ModDefStmtBlock"),
            AstNodePayload::ArmBlock => format!("ArmBlock"),
            AstNodePayload::If => format!("If"),
            AstNodePayload::Match => format!("Match"),
            AstNodePayload::Let => format!("Let"),
            AstNodePayload::LetBinding(let_binding) => format!("LetBinding {}", parsing.string(let_binding.name.clone())),
            AstNodePayload::ModDefStmtUnused => format!("ModDefStmtUnused"),
            AstNodePayload::Annotations(_) => format!("Annotations"),
            AstNodePayload::Annotation(annotation) => format!("Annotation {}", parsing.string(annotation.name.clone())),
            AstNodePayload::DependsonList => format!("DependsonList"),
            AstNodePayload::Socket(_socket) => format!("Socket"),
            AstNodePayload::WhereClause => format!("WhereClause"),
            AstNodePayload::WhereClauseItem => format!("WhereClauseItem"),
            AstNodePayload::Field(_field) => format!("Field"),
            AstNodePayload::Ctor(_ctor) => format!("Ctor"),
            AstNodePayload::Enumerant(_enumerant) => format!("Enumerant"),
            AstNodePayload::Channel(_channel) => format!("Channel"),
            AstNodePayload::Param(_param) => format!("Param"),
            AstNodePayload::GenericsParams(_params) => format!("GenericsParams"),
            AstNodePayload::GenericsNat(nat) => format!("GenericsNat {:?}", parsing.string(nat.value.clone())),
            AstNodePayload::Generics => format!("Generics"),
            AstNodePayload::KindParam(kind_param) => format!("KindParam {}", parsing.string(kind_param.name.clone())),
            AstNodePayload::Kind(_kind) => format!("Kind"),
            AstNodePayload::Type(_) => format!("Type"),
            AstNodePayload::ExprReference => format!("ExprReference"),
            AstNodePayload::ExprTap => format!("ExprTap"),
            AstNodePayload::ExprParen => format!("ExprParen"),
            AstNodePayload::ExprBitLit(_expr_bit_lit) => format!("ExprBitLit"),
            AstNodePayload::ExprWordLit(_expr_word_lit) => format!("ExprWordLit"),
            AstNodePayload::ExprStrLit(_expr_str_lit) => format!("ExprStrLit"),
            AstNodePayload::ExprBinOp(_expr_bin_op) => format!("ExprBinOp"),
            AstNodePayload::ExprUnOp(_expr_un_op) => format!("ExprUnOp"),
            AstNodePayload::ExprField(_expr_field) => format!("ExprField"),
            AstNodePayload::ExprFn => format!("ExprFn"),
            AstNodePayload::ExprCtor(_expr_ctor) => format!("ExprCtor"),
            AstNodePayload::ExprEnumerant(_expr_enumerant) => format!("ExprEnumerant"),
            AstNodePayload::ExprStruct => format!("ExprStruct"),
            AstNodePayload::ExprIndex(_expr_index) => format!("ExprIndex"),
            AstNodePayload::ExprIndexRange(_expr_index_range) => format!("ExprIndexRange"),
            AstNodePayload::ExprIndexDyn => format!("ExprIndexDyn"),
            AstNodePayload::ExprWord => format!("ExprWord"),
            AstNodePayload::ExprZext => format!("ExprZext"),
            AstNodePayload::ExprSext => format!("ExprSext"),
            AstNodePayload::ExprAs => format!("ExprAs"),
            AstNodePayload::ExprHole => format!("ExprHole"),
            AstNodePayload::ExprDontcare => format!("ExprDontcare"),
            AstNodePayload::Assign(_assign) => format!("Assign"),
            AstNodePayload::PatCtor(_pat_ident) => format!("PatCtor"),
            AstNodePayload::PatEnumerant(_pat_enumerant) => format!("PatEnumerant"),
            AstNodePayload::PatWordLit(_pat_word_lit) => format!("PatWordLit"),
            AstNodePayload::PatBitLit(_pat_bit_lit) => format!("PatBitLit"),
            AstNodePayload::PatIdent(_pat_ident) => format!("PatIdent"),
            AstNodePayload::PatDontcare => format!("PatDontcare"),
            AstNodePayload::Ofness(_ofness) => format!("Ofness"),
            AstNodePayload::It => format!("It"),
            AstNodePayload::Path(_path) => format!("Path"),
        }
    }

    pub fn is_item(&self) -> bool {
        matches!(&self.payload,
            AstNodePayload::ModDef(_) |
            AstNodePayload::StructDef(_) |
            AstNodePayload::UnionDef(_) |
            AstNodePayload::EnumDef(_) |
            AstNodePayload::BuiltinDef(_) |
            AstNodePayload::FnDef(_) |
            AstNodePayload::SocketDef(_) |
            AstNodePayload::Platform(_)
        )
    }

    pub fn doc_string(&self) -> Option<&InternedString> {
        match &self.payload {
            AstNodePayload::Package(p) => p.doc_string.as_ref(),
            AstNodePayload::ModDef(m) => m.doc_string.as_ref(),
            AstNodePayload::StructDef(s) => s.doc_string.as_ref(),
            AstNodePayload::UnionDef(u) => u.doc_string.as_ref(),
            AstNodePayload::EnumDef(e) => e.doc_string.as_ref(),
            AstNodePayload::BuiltinDef(b) => b.doc_string.as_ref(),
            AstNodePayload::FnDef(f) => f.doc_string.as_ref(),
            AstNodePayload::SocketDef(s) => s.doc_string.as_ref(),
            AstNodePayload::Platform(p) => p.doc_string.as_ref(),
            AstNodePayload::Component(c) => c.doc_string.as_ref(),
            AstNodePayload::Socket(s) => s.doc_string.as_ref(),
            AstNodePayload::Field(f) => f.doc_string.as_ref(),
            AstNodePayload::Ctor(c) => c.doc_string.as_ref(),
            AstNodePayload::Enumerant(e) => e.doc_string.as_ref(),
            AstNodePayload::Channel(c) => c.doc_string.as_ref(),
            AstNodePayload::Param(p) => p.doc_string.as_ref(),
            AstNodePayload::Submodule(s) => s.doc_string.as_ref(),
            _ => None,
        }
    }

    pub fn name(&self) -> Option<InternedString> {
        match &self.payload {
            AstNodePayload::ModDef(mod_def) => Some(mod_def.name.clone()),
            AstNodePayload::UnionDef(union_def) => Some(union_def.name.clone()),
            AstNodePayload::StructDef(struct_def) => Some(struct_def.name.clone()),
            AstNodePayload::FnDef(fn_def) => Some(fn_def.name.clone()),
            AstNodePayload::SocketDef(socket_def) => Some(socket_def.name.clone()),
            AstNodePayload::BuiltinDef(builtin_def) => Some(builtin_def.name.clone()),
            AstNodePayload::EnumDef(enum_def) => Some(enum_def.name.clone()),
            AstNodePayload::Platform(platform) => Some(platform.name.clone()),
            _ => None,
        }
    }

    pub fn typ(&self) -> Option<AstNode<'_>> {
        match &self.payload {
            // A `memory` statement's children are [Annotations, DEPTH,
            // TYPE, OnClause?, ItBlock?]: the type sits behind the
            // depth expression.
            AstNodePayload::Component(component) if component.kind == ComponentKind::Memory => {
                Some(self.child(2))
            }
            AstNodePayload::Component(_component) => Some(self.child(1)),
            AstNodePayload::Channel(_channel) => Some(self.child(1)),
            _ => None,
        }
    }

    /// The depth expression of a `memory` statement (`1024` in
    /// `memory mem[1024] : Word[32]`): the first child after the
    /// Annotations wrapper.  `None` for non-memory statements.
    pub fn depth_expr(&self) -> Option<AstNode<'_>> {
        match &self.payload {
            AstNodePayload::Component(component) if component.kind == ComponentKind::Memory => {
                Some(self.child(1))
            }
            _ => None,
        }
    }

    /// The `for`-clause node (`Ofness`) of a `ModDef`, if present.
    pub fn platform_for(&self) -> Option<AstNode<'_>> {
        if !matches!(self.payload(), AstNodePayload::ModDef(_)) {
            return None;
        }
        self.children().into_iter().find(|c|
            matches!(c.payload(), AstNodePayload::Ofness(_)))
    }

    /// The `of`-clause node (`Ofness`) of a `Submodule` or `Socket`
    /// instantiation, if present.
    pub fn ofness(&self) -> Option<AstNode<'_>> {
        if !matches!(self.payload(), AstNodePayload::Submodule(_) | AstNodePayload::Socket(_)) {
            return None;
        }
        self.children().into_iter().find(|c|
            matches!(c.payload(), AstNodePayload::Ofness(_)))
    }

    pub fn path(&self) -> Option<InternedString> {
        match &self.payload {
            AstNodePayload::ExprReference => self.child(0).path(),
            AstNodePayload::Path(path) => Some(path.path.clone()),
            AstNodePayload::PatIdent(pat_ident) => Some(pat_ident.name.clone()),
            _ => None,
        }
    }

    pub fn import_package(&self) -> Option<InternedString> {
        match &self.payload {
            AstNodePayload::Import(import) => Some(import.package.clone()),
            _ => None
        }
    }

    pub fn target(&self) -> Option<InternedString> {
        match &self.payload {
            AstNodePayload::Driver(_) | AstNodePayload::InitialDriver | AstNodePayload::IndexedDriver(_) => {
                let target_node = self.child(0);
                target_node.path()
            }
            _ => None
        }
    }

    /// The target path node of a driver statement (`counter` in
    /// `counter <= x`), for callers that need its region/location,
    /// not just its path.
    pub fn driver_target_node(&self) -> Option<AstNode<'_>> {
        match &self.payload {
            AstNodePayload::Driver(_)
            | AstNodePayload::InitialDriver
            | AstNodePayload::IndexedDriver(_) => Some(self.child(0)),
            _ => None,
        }
    }

    /// The left-hand operand of a bidirectional connection
    /// (`net_a` in `net_a :=: net_b`).
    pub fn connection_lhs(&self) -> Option<AstNode<'_>> {
        match &self.payload {
            AstNodePayload::BidirectionalDriver => Some(self.child(0)),
            _ => None,
        }
    }

    /// The right-hand operand of a bidirectional connection
    /// (`net_b` in `net_a :=: net_b`).
    pub fn connection_rhs(&self) -> Option<AstNode<'_>> {
        match &self.payload {
            AstNodePayload::BidirectionalDriver => Some(self.child(1)),
            _ => None,
        }
    }

    /// The subject expression of a `match` (`c` in
    /// `match c { with #Red => ... }`).
    pub fn match_subject(&self) -> Option<AstNode<'_>> {
        if !matches!(self.payload(), AstNodePayload::Match) {
            return None;
        }
        self.children().into_iter().next()
    }

    pub fn unused_path_node(&self) -> Option<AstNode<'_>> {
        match &self.payload {
            AstNodePayload::ModDefStmtUnused => Some(self.child(0)),
            _ => None,
        }
    }

    pub fn it_body(&self) -> Option<AstNode<'_>> {
        match &self.payload {
            AstNodePayload::It => Some(self.child(0)),
            _ => None,
        }
    }

    pub fn on_region_clock(&self) -> Option<AstNode<'_>> {
        match &self.payload {
            AstNodePayload::OnRegion => Some(self.child(0)),
            _ => None,
        }
    }

    pub fn on_region_body(&self) -> Option<AstNode<'_>> {
        match &self.payload {
            AstNodePayload::OnRegion => Some(self.child(1)),
            _ => None,
        }
    }

    pub fn driver_type(&self) -> Option<DriverType> {
        match &self.payload {
            AstNodePayload::Driver(driver) => Some(driver.driver_type),
            AstNodePayload::IndexedDriver(driver) => Some(driver.driver_type),
            _ => None
        }
    }

    pub fn driver_strength(&self) -> Option<Strength> {
        match &self.payload {
            AstNodePayload::Driver(driver) => Some(driver.strength),
            AstNodePayload::IndexedDriver(driver) => Some(driver.strength),
            _ => None
        }
    }

    pub fn driver(&self) -> Option<AstNode<'_>> {
        match &self.payload {
            AstNodePayload::Driver(_) | AstNodePayload::InitialDriver => Some(self.child(1)),
            // An indexed driver's RHS: child 2 when the index is
            // dynamic (the index `Expr` is child 1), child 1 when the
            // index is a constant carried in the payload.
            AstNodePayload::IndexedDriver(payload::IndexedDriver {
                index: payload::IndexedDriverIndex::Const(_),
                ..
            }) => Some(self.child(1)),
            AstNodePayload::IndexedDriver(_) => Some(self.child(2)),
            _ => None
        }
    }

    /// The index expression of an indexed driver with a dynamic index
    /// (`addr` in `it[dyn addr] <= data`), or `None` for a constant
    /// index, whose value the payload carries (`const_driver_index`).
    pub fn driver_index(&self) -> Option<AstNode<'_>> {
        match &self.payload {
            AstNodePayload::IndexedDriver(payload::IndexedDriver {
                index: payload::IndexedDriverIndex::Dyn,
                ..
            }) => Some(self.child(1)),
            _ => None
        }
    }

    /// The constant index of an indexed driver (`3` in `mem[3] <= data`),
    /// or `None` for a dynamic index (`mem[dyn addr] <= data`).
    pub fn const_driver_index(&self) -> Option<u16> {
        match &self.payload {
            AstNodePayload::IndexedDriver(payload::IndexedDriver {
                index: payload::IndexedDriverIndex::Const(index),
                ..
            }) => Some(*index),
            _ => None
        }
    }

    pub fn clock(&self) -> Option<AstNode<'_>> {
        match &self.payload {
            AstNodePayload::Component(component) => {
                if component.kind == ComponentKind::Reg
                    || component.kind == ComponentKind::OutgoingReg
                    || component.kind == ComponentKind::Memory
                {
                    self.on_clause()
                } else {
                    None
                }
            }
            _ => None
        }
    }

    /// The `on <CLOCK>` clause of a component declaration, whatever its
    /// kind.  Unlike `clock`, which only sees the clause on the kinds it
    /// actually clocks (`reg`/`outgoing reg`), this sees the clause on
    /// every component kind, so diagnostics can judge its redundancy.
    pub fn on_clause(&self) -> Option<AstNode<'_>> {
        match &self.payload {
            AstNodePayload::Component(component) => {
                // A `memory` statement's children are [Annotations,
                // DEPTH, TYPE, OnClause?, ItBlock?]: skip the depth
                // expression as well.
                let skip = 2 + if component.kind == ComponentKind::Memory { 1 } else { 0 };
                for child in self.children().into_iter().skip(skip) {
                    if matches!(
                        child.payload(),
                        AstNodePayload::It
                            | AstNodePayload::DefaultClause
                            | AstNodePayload::DependsonList
                            // A memory's body block: never the `on`
                            // clause (an `It`-wrapped block is skipped
                            // above; a memory body is bare).
                            | AstNodePayload::ModDefStmtBlock,
                    ) {
                        continue;
                    }
                    return Some(child);
                }
                None
            }
            AstNodePayload::Channel(_) => {
                for child in self.children().into_iter().skip(2) {
                    if matches!(child.payload(), AstNodePayload::DependsonList) {
                        continue;
                    }
                    return Some(child);
                }
                None
            }
            _ => None
        }
    }

    /// The `dependson <PATH>, ...` list of a component declaration or
    /// socketdef channel, if present. The list node's children are one
    /// `Path` node per entry, in written order.
    pub fn dependson_list(&self) -> Option<AstNode<'_>> {
        match &self.payload {
            AstNodePayload::Component(_) | AstNodePayload::Channel(_) => {
                self.children().into_iter().find(|child| {
                    matches!(child.payload(), AstNodePayload::DependsonList)
                })
            }
            _ => None,
        }
    }

    /// The entry `Path` nodes of this component's/channel's `dependson`
    /// list, in written order. Empty when there is no list.
    pub fn dependson_entries(&self) -> Vec<AstNode<'_>> {
        match self.dependson_list() {
            Some(list) => list.children(),
            None => vec![],
        }
    }

    /// The `where` clause of a socket instance declaration, if present.
    pub fn where_clause(&self) -> Option<AstNode<'_>> {
        match &self.payload {
            AstNodePayload::Socket(_) => self
                .children()
                .into_iter()
                .find(|child| matches!(child.payload(), AstNodePayload::WhereClause)),
            _ => None,
        }
    }

    /// The `it.<CH> dependson <PATH>, ...` item nodes of this socket
    /// instance's `where` clause, in written order. Each item's children
    /// are the carrier `Path` followed by the `DependsonList`.
    pub fn where_items(&self) -> Vec<AstNode<'_>> {
        match self.where_clause() {
            Some(clause) => clause.children(),
            None => vec![],
        }
    }

    /// The `default <EXPR>` clause of an outgoing component, if present.
    /// Only meaningful on platform declarations; on mod definitions it is
    /// a semantic error (see `DefaultOutsidePlatformPort`).
    pub fn default_clause(&self) -> Option<AstNode<'_>> {
        match &self.payload {
            AstNodePayload::Component(_component) => {
                self.children().into_iter().find(|child| {
                    matches!(child.payload(), AstNodePayload::DefaultClause)
                })
            }
            _ => None,
        }
    }

    /// The expression of this component's `default <EXPR>` clause, if present.
    pub fn default_expr(&self) -> Option<AstNode<'_>> {
        match self.default_clause() {
            Some(clause) => Some(clause.child(0)),
            None => None,
        }
    }

    pub fn is_expr(&self) -> bool {
        matches!(self.payload(),
            AstNodePayload::ExprReference |
            AstNodePayload::ExprParen |
            AstNodePayload::If |
            AstNodePayload::Match |
            AstNodePayload::Let |
            AstNodePayload::ExprBitLit(_) |
            AstNodePayload::ExprWordLit(_) |
            AstNodePayload::ExprStrLit(_) |
            AstNodePayload::ExprBinOp(_) |
            AstNodePayload::ExprUnOp(_) |
            AstNodePayload::ExprFn |
            AstNodePayload::ExprCtor(_) |
            AstNodePayload::ExprEnumerant(_) |
            AstNodePayload::ExprStruct |
            AstNodePayload::ExprIndex(_) |
            AstNodePayload::ExprIndexDyn |
            AstNodePayload::ExprIndexRange(_) |
            AstNodePayload::ExprWord |
            AstNodePayload::ExprZext |
            AstNodePayload::ExprDontcare |
            AstNodePayload::ExprSext |
            AstNodePayload::ExprHole
        )
    }

    pub fn is_pat(&self) -> bool {
        matches!(
            self.payload(),
            AstNodePayload::PatCtor(_) |
            AstNodePayload::PatEnumerant(_) |
            AstNodePayload::PatWordLit(_) |
            AstNodePayload::PatBitLit(_) |
            AstNodePayload::PatIdent(_) |
            AstNodePayload::PatDontcare
        )
    }

    pub fn is_param(&self) -> bool {
        matches!(self.payload(), AstNodePayload::Param(_))
    }

    /// Whether this `If`/`Match` node is used as an *expression*
    /// (the RHS of a driver, an operand, a guard, a `match` subject, an
    /// arm body of an enclosing expression-position `if`/`match)`
    /// rather than as a *statement* (a direct statement of a module
    /// body, an It-block, or the statement list of an arm block).
    ///
    /// A bare `If`/`Match` arm body (written without `=>` and without
    /// braces) inherits the position of its enclosing `If`/`Match`.
    ///
    /// The chained scope form also inherits: an `If`/`Match`/`Let` that
    /// is the sole child of a `{ ... }` block which is itself an arm
    /// body or a `let` body takes that construct's position.  (The
    /// typechecker treats the chained form the same way, so the style
    /// pass must not judge it as a statement.)  A scope among other
    /// statements of a block is a statement.
    pub fn is_expression_position(&self) -> bool {
        let parsing = self.parsing;
        let mut node_id = self.id;
        loop {
            let node = parsing.ast_node(node_id);
            let Some(parent_id) = node.parent else { return false };
            let parent = parsing.ast_node(parent_id);
            match parent.payload() {
                AstNodePayload::ModDef(_)
                | AstNodePayload::Platform(_)
                | AstNodePayload::ModDefStmtBlock
                | AstNodePayload::It => return false,
                AstNodePayload::ArmBlock => {
                    // The chained scope form: see the doc comment.  The
                    // block must itself be an arm body or a `let` body,
                    // not a driver block or a module statement list.
                    let is_chain_form = parent.children().len() == 1
                        && parent.parent.is_some_and(|grandparent_id| {
                            matches!(
                                parsing.ast_node(grandparent_id).payload(),
                                AstNodePayload::If
                                    | AstNodePayload::Match
                                    | AstNodePayload::Let
                            )
                        });
                    if is_chain_form {
                        node_id = parent_id;
                    } else {
                        return false;
                    }
                }
                AstNodePayload::If => {
                    // A guard is in expression position; a bare arm body
                    // inherits the enclosing if's position.
                    let children = parent.children();
                    let is_guard = if_arm_children(&children)
                        .into_iter()
                        .any(|(guard, _)| guard.is_some_and(|g| g.id() == node_id));
                    if is_guard {
                        return true;
                    }
                    node_id = parent_id;
                }
                AstNodePayload::Match => {
                    // The subject (child 0) is in expression position;
                    // an arm body inherits the enclosing match's position.
                    if parent.child(0).id() == node_id {
                        return true;
                    }
                    node_id = parent_id;
                }
                AstNodePayload::Let => {
                    // A binding's right-hand side is always an
                    // expression; a `let`'s body inherits the `let`'s
                    // own position.
                    if parent.let_body().is_some_and(|body| body.id() == node_id) {
                        node_id = parent_id;
                    } else {
                        return true;
                    }
                }
                _ => return true,
            }
        }
    }

    pub fn subject(&self) -> Option<AstNode<'_>> {
        match &self.payload {
            AstNodePayload::ExprParen => Some(self.child(0)),
            AstNodePayload::If => None,
            AstNodePayload::Match => Some(self.child(0)),
            AstNodePayload::ExprUnOp(_expr_un_op) => Some(self.child(0)),
            AstNodePayload::ExprField(_) => Some(self.child(0)),
            AstNodePayload::ExprFn => Some(self.child(1)), // skips over the Ofness
            AstNodePayload::ExprIndex(_expr_index) => Some(self.child(0)),
            AstNodePayload::ExprIndexRange(_expr_index_range) => Some(self.child(0)),
            AstNodePayload::ExprIndexDyn => Some(self.child(0)),
            AstNodePayload::ExprAs => Some(self.child(0)),
            _ => None,
        }
    }

    pub fn index(&self) -> Option<AstNode<'_>> {
        match &self.payload {
            AstNodePayload::ExprIndexDyn => Some(self.child(1)),
            _ => None,
        }
    }

    /// The path tapped by a `bus.tap` expression.
    pub fn tapped(&self) -> Option<AstNode<'_>> {
        match &self.payload {
            AstNodePayload::ExprTap => Some(self.child(0)),
            _ => None,
        }
    }

    /// The expression assigned by a struct-field assignment (`name = expr`).
    pub fn assign_expr(&self) -> Option<AstNode<'_>> {
        match &self.payload {
            AstNodePayload::Assign(_) => Some(self.child(0)),
            _ => None,
        }
    }

    /// Returns the Annotations wrapper node (always present for annotatable nodes).
    pub fn annotations_node(&self) -> AstNode<'_> {
        self.child(0)
    }

    /// Iterate all annotation children of this node.
    pub fn annotations(&self) -> Vec<AstNode<'_>> {
        let child0 = self.child(0);
        let ann_id = child0.id;
        let num_children = self.parsing.num_children[ann_id.index()];
        let mut result = Vec::with_capacity(num_children as usize);
        let mut ast_node_id = 0usize;
        while result.len() < num_children as usize {
            if self.parsing.parents[ast_node_id] == ann_id {
                let child_id = AstNodeId(ast_node_id.try_into().unwrap());
                result.push(self.parsing.ast_node(child_id));
            }
            ast_node_id += 1;
        }
        result
    }

    /// The annotation name, if this is an Annotation node.
    pub fn annotation_name(&self) -> Option<InternedString> {
        match &self.payload {
            AstNodePayload::Annotation(a) => Some(a.name.clone()),
            _ => None,
        }
    }

    /// The argument expressions of this annotation (the `ArgList` between
    /// its parens), if this is an Annotation node.  Empty for a bare
    /// `@name` annotation (no parens) as well as for `@name()`.
    pub fn annotation_args(&self) -> Vec<AstNode<'_>> {
        match &self.payload {
            AstNodePayload::Annotation(_) => self.children(),
            _ => vec![],
        }
    }

    /// All argument values of `@<name>(...)` annotations on this node, in
    /// source order.  Bare `@name` annotations (no args) contribute
    /// nothing.  Only literal (`Nat`/`Word`/`Str`) arguments are
    /// recognized; other expressions are silently skipped, since
    /// annotation values are unvalidated data.
    pub fn annotation_values(&self, parsing: &Parsing, name: &str) -> Vec<AnnotationValue> {
        let mut result = vec![];
        for annotation in self.annotations() {
            let Some(annotation_name) = annotation.annotation_name() else { continue };
            if parsing.string(annotation_name) == BStr::new(name) {
                for arg in annotation.annotation_args() {
                    if let Some(value) = annotation_arg_value(&arg, parsing) {
                        result.push(value);
                    }
                }
            }
        }
        result
    }

    /// (name, optional value) pairs for every `@parameter("NAME"[, VALUE])`
    /// annotation on this node, in source order.
    pub fn parameter_annotations(&self, parsing: &Parsing) -> Vec<(BString, Option<AnnotationValue>)> {
        let mut result = vec![];
        for annotation in self.annotations() {
            let Some(annotation_name) = annotation.annotation_name() else { continue };
            if parsing.string(annotation_name) != BStr::new("parameter") {
                continue;
            }
            let args = annotation.annotation_args();
            if args.is_empty() {
                continue;
            }
            let Some(AnnotationValue::Str(name)) = annotation_arg_value(&args[0], parsing) else {
                continue;
            };
            let value = args.get(1).and_then(|arg| annotation_arg_value(arg, parsing));
            result.push((name, value));
        }
        result
    }

    pub fn args(&self) -> Option<Vec<AstNode<'_>>> {
        match &self.payload {
            AstNodePayload::ExprFn => {
                let args = self.children().into_iter().skip(1).collect();
                Some(args)
            }
            _ => None,
        }
    }
}

impl AstNodeId {
    pub fn index(&self) -> usize {
        self.0 as usize
    }
}

impl std::fmt::Debug for AstNodeId {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "AstNodeId({})", self.0)
    }
}

/// Iterate the arms of a `match` node (either `ModDefStmtMatch` or `ExprMatch`).
///
/// `children` must be the children slice of a match node: index 0 is the subject,
/// and the remainder consists of arms.  Each `with Pat => body` arm contributes
/// two consecutive children (pattern, body); each `else => body` arm contributes
/// a single child (body) because the grammar omits the pattern node.
///
/// Yields `(Some(pat_node), body_node)` for `with` arms and `(None, body_node)` for
/// `else` arms, in source order.
pub fn match_arm_children<'a, 'p>(
    children: &'a [AstNode<'p>],
) -> Vec<(Option<&'a AstNode<'p>>, &'a AstNode<'p>)> {
    let arm_children = if children.is_empty() { &[][..] } else { &children[1..] };
    let mut out = Vec::new();
    let mut idx = 0;
    while let Some(first) = arm_children.get(idx) {
        if first.is_pat() {
            let Some(body) = arm_children.get(idx + 1) else { break };
            out.push((Some(first), body));
            idx += 2;
        } else {
            out.push((None, first));
            idx += 1;
        }
    }
    out
}

/// Iterate the arms of an `if` node (each arm a `when` clause or an `else`).
///
/// `children` must be the children slice of an if node (no subject, just arms).
/// Each `when Expr => body` arm contributes two consecutive children (guard, body);
/// each `else => body` arm contributes a single child (body) because the grammar
/// omits the guard node.
///
/// Yields `(Some(guard_node), body_node)` for `when` arms and `(None, body_node)` for
/// `else` arms, in source order.
pub fn if_arm_children<'a, 'p>(
    children: &'a [AstNode<'p>],
) -> Vec<(Option<&'a AstNode<'p>>, &'a AstNode<'p>)> {
    let mut out = Vec::new();
    let mut idx = 0;
    while let Some(first) = children.get(idx) {
        // Check if there's a next child
        if let Some(body) = children.get(idx + 1) {
            // There is a next child, so this is a when arm (guard + body)
            out.push((Some(first), body));
            idx += 2;
        } else {
            // No next child, so this must be the else arm (body only)
            out.push((None, first));
            idx += 1;
        }
    }
    out
}

/// Returns the structural children of `node`, skipping the leading
/// `Annotations` wrapper node and any `Annotation` children.
pub fn item_children<'p>(node: &'p AstNode<'p>) -> Vec<AstNode<'p>> {
    node.children().into_iter()
        .filter(|c| !matches!(c.payload(),
            AstNodePayload::Annotations(_)
            | AstNodePayload::Annotation(_)
        ))
        .collect()
}

/// The value of an annotation: the nat form (`@pin(35)`), the str form
/// (`@pin("A1")`, stored unquoted), or the bool form (`@keep(true)`).
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum AnnotationValue {
    Nat(u64),
    Str(BString),
    Bool(bool),
}

/// Strips the surrounding double quotes from a `Str` token's interned
/// span (`Str` values keep their quotes as written in the source).
pub(crate) fn unquote(s: &BStr) -> BString {
    let s = s.as_bytes();
    let s = s.strip_prefix(b"\"").unwrap_or(s);
    let s = s.strip_suffix(b"\"").unwrap_or(s);
    BString::from(s.to_vec())
}

/// Interprets an annotation argument expression as an `AnnotationValue`,
/// if it is a literal (`Nat`/`Word`/`Str`/`true`/`false`).  Any other
/// expression form (references, calls, binops, etc.) yields `None`.
pub(crate) fn annotation_arg_value(node: &AstNode<'_>, parsing: &Parsing) -> Option<AnnotationValue> {
    match node.payload() {
        AstNodePayload::ExprWordLit(lit) => {
            let literal = parsing.string(lit.literal).to_str_lossy();
            let (value, _width) = crate::util::parse_word_literal(&literal);
            Some(AnnotationValue::Nat(value))
        }
        AstNodePayload::ExprStrLit(lit) => {
            Some(AnnotationValue::Str(unquote(parsing.string(lit.literal))))
        }
        AstNodePayload::ExprBitLit(lit) => {
            Some(AnnotationValue::Bool(lit.literal))
        }
        _ => None,
    }
}

/// Resolve a reference to a `let`-bound name: walk up from `start`
/// through the AST, checking each enclosing `Let`'s bindings for
/// `name`.  A binding's scope is the let's body ("written to its
/// right"), so a reference inside a binding's own RHS sees only the
/// *earlier* bindings of that same let.  Bindings shadow outer scopes
/// innermost-first.  Returns the RHS `Expr` node of the innermost
/// matching binding, or `None` when the name is not let-bound here.
pub fn resolve_let_binding<'p>(
    start: &AstNode<'p>,
    name: &BStr,
) -> Option<AstNode<'p>> {
    let mut current = start.clone();
    // The innermost `LetBinding` on the ancestor path, when the
    // reference sits inside a binding's own RHS.
    let mut binding_on_path: Option<AstNodeId> = None;
    loop {
        let parent = current.parent()?;
        match parent.payload() {
            AstNodePayload::LetBinding(_) => {
                binding_on_path = Some(parent.id());
            }
            AstNodePayload::Let => {
                let bindings = parent.let_bindings();
                let in_scope: Vec<AstNode<'p>> = match &binding_on_path {
                    Some(bind_id) => {
                        // The reference is inside one of this let's
                        // binding RHS expressions: only the bindings
                        // *before* it are in scope.
                        let idx = bindings
                            .iter()
                            .position(|b| b.id().0 == bind_id.0)
                            .unwrap_or(0);
                        bindings[..idx].to_vec()
                    }
                    None => bindings,
                };
                for binding in in_scope {
                    let matches_name = binding
                        .let_binding_name()
                        .is_some_and(|n| binding.parsing().string(n) == name);
                    if matches_name {
                        return binding.let_binding_expr();
                    }
                }
                binding_on_path = None;
            }
            _ => {}
        }
        current = parent;
    }
}

/// What a name binding resolves to: either a `let` binding's RHS
/// expression, or a pattern-bound variable.
#[derive(Clone, Debug)]
pub enum NameBinding<'p> {
    Let(AstNode<'p>),
    Pattern,
}

/// Resolve the innermost binding for `name` visible at `start`.
///
/// Two kinds of bindings can be in scope: `let` bindings (found by
/// walking the ancestor chain exactly as in [`resolve_let_binding`])
/// and pattern-bound variables, whose scope begins at the `match`
/// node owning the pattern (passed by the caller as `pattern_scope`).
///
/// The lexically innermost binding wins.  Walk the ancestor chain
/// from the reference outward and return at the first node that
/// establishes a binding for `name`: a `Let` whose bindings (subject
/// to the binding-on-path scope rule) contain `name`, or the
/// `pattern_scope` match node.  In particular, a `let` inside a match
/// arm shadows the arm's pattern variables, while a pattern binding
/// shadows `let` bindings from outside the match.
pub fn resolve_binding<'p>(
    start: &AstNode<'p>,
    name: &BStr,
    pattern_scope: Option<AstNodeId>,
) -> Option<NameBinding<'p>> {
    let mut current = start.clone();
    // The innermost `LetBinding` on the ancestor path, when the
    // reference sits inside a binding's own RHS.
    let mut binding_on_path: Option<AstNodeId> = None;
    loop {
        let parent = current.parent()?;
        if pattern_scope.is_some_and(|scope| scope == parent.id()) {
            // The match node owning the pattern binding is reached
            // before any let binding: the pattern binding is the
            // innermost one.
            return Some(NameBinding::Pattern);
        }
        match parent.payload() {
            AstNodePayload::LetBinding(_) => {
                binding_on_path = Some(parent.id());
            }
            AstNodePayload::Let => {
                let bindings = parent.let_bindings();
                let in_scope: Vec<AstNode<'p>> = match &binding_on_path {
                    Some(bind_id) => {
                        // The reference is inside one of this let's
                        // binding RHS expressions: only the bindings
                        // *before* it are in scope.
                        let idx = bindings
                            .iter()
                            .position(|b| b.id() == *bind_id)
                            .unwrap_or(0);
                        bindings[..idx].to_vec()
                    }
                    None => bindings,
                };
                for binding in in_scope {
                    let matches_name = binding
                        .let_binding_name()
                        .is_some_and(|n| binding.parsing().string(n) == name);
                    if matches_name {
                        if let Some(rhs) = binding.let_binding_expr() {
                            return Some(NameBinding::Let(rhs));
                        }
                    }
                }
                binding_on_path = None;
            }
            _ => {}
        }
        current = parent;
    }
}
