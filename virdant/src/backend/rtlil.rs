//! The RTLIL code-generation backend: lowers the checked `Db` into
//! Yosys' RTLIL text format (one `design.il`), mirroring the Verilog
//! backend's semantics one-for-one.
//!
//! Strategy (per the plan): duplicate, do not share.  This file is
//! the semantic twin of `backend/verilog.rs` — same mono-module
//! expansion, same clock inference, same tagged-union bit encodings,
//! same driver-tree traversal — re-spelled as RTLIL wires, cells, and
//! processes.  Where the two backends' behavior could diverge, a
//! `// BACKENDS-DIVERGE:` comment marks it; resolution is Phase 3
//! material.
//!
//! Mapping decisions (each documented at its use site):
//!
//! * Modules are fully qualified (`\top::Top`), one `design.il`.
//! * User-visible names are public (`\name`); every
//!   compiler-generated name is private (`$temp$N`, `$proc$N`), so
//!   Yosys' `opt_clean` pruning discipline applies from day one.
//! * Combinational logic is a cell graph: binops → `$add`/`$sub`/
//!   `$and`/..., unary ops → `$neg`/`$not`/`$logic_not`, `when`
//!   expressions → `$mux` chains, match expressions → a `$pmux` with
//!   masked-compare selects per arm.  `$pmux` (rather than an
//!   inlined `switch`) is used for match *expressions* because RTLIL
//!   cells are pure combinational logic: a `$pmux` result feeds any
//!   context, sequential included, with none of the Verilog backend's
//!   always@(*)-sensitivity pitfalls (which is also why the
//!   constant-subject fast path the Verilog backend needs does not
//!   exist here).  Match *statements* inside a latched driver keep
//!   the tree shape as a process `switch` (RTLIL case patterns carry
//!   `z` wildcard bits, like `casez`, and match in order).
//! * Clocked drivers become `process` blocks — `sync posedge` plus
//!   nested `switch`es mirroring the if/match tree shape — with the
//!   register's next value held in a `$next$<reg>` temp, committed by
//!   an `update` in the sync rule.
//! * RTLIL is strict about sigspec widths: operands are fitted
//!   (zero-extended / low-truncated) explicitly at every assignment
//!   and cell input; nothing relies on Verilog-style context sizing.
//! * Memories: `memory` declarations, `$memrd` reads inside
//!   expressions, one write `process` per memory whose sync rule
//!   carries the write sites in driver order, and `$meminit_v2` cells
//!   for image contents (hex files are parsed at emit time — there is
//!   no `$readmemh` in RTLIL).

mod ast;
mod emit;

use indexmap::IndexMap;
use std::hash::{Hash, Hasher};
use std::sync::Arc;

use bstr::ByteSlice;

use crate::analysis::drivers::{Driver, DriverIf, DriverMatch, WriteIndex};
use crate::analysis::annotations::{memory_style_annotation, MemoryStyle};
use crate::analysis::element::{resolve_it_path_to_owned, ElementAnalysis, ElementId};
use crate::analysis::memory_image::{self, memory_image_annotation, MemoryImage, MemoryImageKind};
use crate::analysis::location::Location;
use crate::analysis::symbols::{Symbol, SymbolId, SymbolTable};
use crate::common::{self, ComponentKind, DriverType, TypeScheme, Width, WordValue};
use crate::db::Db;
use crate::package::PackageId;
use crate::syntax::ast::{AnnotationValue, AstNode, AstNodeId};
use crate::syntax::payload::AstNodePayload;
use crate::types::substitute::substitute;
use crate::types::typing::Primitive;
use crate::types::typing::Tag;
use crate::types::context::Referent;
use crate::types::{Type, Typing};
use crate::util::parse_word_literal;

use self::ast::{
    Case, Cell, Const, Memwr, Memory, Module, Param, ProcStmt, Process, Rtlil, SigSpec, Sync,
    SyncKind, Wire,
};
use crate::backend::Backend;

/// Must be one of: "x", "z", "0", "1".
///
// BACKENDS-DIVERGE: the Verilog backend pads tagged-union payloads
// with ones (PADDING_FILL = "1") while `typelayout.rs` zero-pads.
// This backend keeps the Verilog behavior (ones) until the divergence
// is resolved in Phase 3.
const PADDING_FILL: &str = "1";

/// The clock a reg is clocked by: either an explicit `on <EXPR>` clause,
/// or — when the module declares exactly one Clock-typed component —
/// that component as the implicit `on` (it is as if the user had written
/// `on <the_one_clock>`).
#[derive(Clone)]
enum ClockSource {
    /// The AstNodeId of the explicit `on <EXPR>` clause expression.
    Explicit(AstNodeId),
    /// The local name of the module's unique Clock-typed component.
    Implicit(String),
}

/// Accumulates the cells and private temp wires generated while
/// converting expressions (every operation becomes a cell with a temp
/// output), plus the pattern-variable substitution scope.
///
/// Unlike the Verilog backend's `ExprScheduler`, there is no
/// `in_sequential` flag and no sequential-statement queue: match
/// expressions lower to `$pmux` cells, which are combinational and
/// therefore usable from sequential contexts directly.
struct Scheduler {
    counter: usize,
    cells: Vec<Cell>,
    wires: Vec<Wire>,
    /// Substitution map: bound pattern-variable names → their RTLIL
    /// extraction sigspecs.
    subst: IndexMap<String, SigSpec>,
    /// For each pattern-bound name in `subst`, the AST node id of the
    /// `match` node whose arm pattern bound it.  This lets a `let`
    /// binding shadow the pattern variable (and vice versa) by
    /// lexical scope.
    subst_scope: IndexMap<String, AstNodeId>,
}

impl Scheduler {
    fn new() -> Self {
        Scheduler {
            counter: 0,
            cells: vec![],
            wires: vec![],
            subst: IndexMap::new(),
            subst_scope: IndexMap::new(),
        }
    }

    /// Remove the substitution entries (and their scope registrations)
    /// recorded for a match arm's bound pattern variables.
    fn remove_bound_keys(&mut self, bound_keys: &[String]) {
        for key in bound_keys {
            self.subst.shift_remove(key);
            self.subst_scope.shift_remove(key);
        }
    }

    /// Allocate a fresh private temp wire, declared with `width` bits.
    /// The name is `$`-prefixed (the private-name marker).
    fn fresh_temp_name(&mut self, kind: &str, width: Width) -> String {
        let raw = format!("$temp${kind}${}", self.counter);
        self.counter += 1;
        self.wires.push(Wire::private(&raw, width));
        raw
    }

    /// Finish a cell whose output is a fresh private temp wire;
    /// returns the output sigspec.  (Cell and wire names live in one
    /// namespace in Yosys, so the cell gets its own `$cell$` name.)
    fn cell_output(&mut self, mut cell: Cell, width: Width) -> SigSpec {
        let name = self.fresh_temp_name("op", width);
        cell.name = format!("$cell${name}");
        cell.connects.push(("Y".to_string(), SigSpec::Slice(name.clone(), 0, width)));
        self.cells.push(cell);
        SigSpec::Slice(name, 0, width)
    }

    /// A two-input primitive cell (`$add`, `$eq`, ...) with explicit
    /// operand and result widths.
    fn binary_cell(
        &mut self,
        kind: &str,
        a: SigSpec,
        a_width: Width,
        b: SigSpec,
        b_width: Width,
        y_width: Width,
    ) -> SigSpec {
        let cell = Cell::new(kind, "")
            .param("A_SIGNED", Param::Int(0))
            .param("A_WIDTH", Param::Int(a_width as i64))
            .param("B_SIGNED", Param::Int(0))
            .param("B_WIDTH", Param::Int(b_width as i64))
            .param("Y_WIDTH", Param::Int(y_width as i64))
            .connect("A", a)
            .connect("B", b);
        self.cell_output(cell, y_width)
    }

    /// A one-input primitive cell (`$not`, `$reduce_or`, ...).
    fn unary_cell(&mut self, kind: &str, a: SigSpec, a_width: Width, y_width: Width) -> SigSpec {
        let cell = Cell::new(kind, "")
            .param("A_SIGNED", Param::Int(0))
            .param("A_WIDTH", Param::Int(a_width as i64))
            .param("Y_WIDTH", Param::Int(y_width as i64))
            .connect("A", a);
        self.cell_output(cell, y_width)
    }

    /// The next process name (processes are private objects,
    /// `$`-prefixed).
    fn fresh_process_name(&mut self) -> String {
        let name = format!("$proc${}", self.counter);
        self.counter += 1;
        name
    }
}

/// One monomorphized instantiation of a generic mod def: the def
/// together with concrete type arguments.  Emitted as one RTLIL
/// module with a hash-mangled name.
#[derive(Clone)]
struct MonoModule {
    /// The type arguments of this instantiation.
    args: Vec<Type>,
    /// The emitted module name (hash-mangled).
    name: String,
    /// Human-readable origin, e.g. `design::Fifo[Word[8]]`.
    origin: String,
    /// `(port_name, width)` for the parent's wire declarations.
    ports: Vec<(String, Width)>,
    /// `@parameter` annotations declared on the def, in order.
    declared_params: Vec<(String, Option<AnnotationValue>)>,
}

/// Converts the Db (checked analysis database) directly into its RTLIL
/// representation.
///
/// Caller must have verified that the database is free of errors (e.g. via
/// `virdant::util::check_db`); this function performs no validation and assumes
/// the input is well-formed.
pub fn convert_db_to_rtlil(db: &Db) -> Rtlil {
    let mut converter = Converter::new(db);
    converter.run()
}

struct Converter<'d> {
    db: &'d Db,
    /// "package::Module" -> list of (port_name, width)
    module_ports: IndexMap<String, Vec<(String, Width)>>,
    /// "package::Module" -> emitted module name
    emitted_module_names: IndexMap<String, String>,
    /// "package::Module" -> [(param name, declared default, in @parameter order)]
    module_declared_params: IndexMap<String, Vec<(String, Option<AnnotationValue>)>>,
    /// Discovered instantiations of generic mod defs, keyed by
    /// `(def, args)`.  Insertion order is deterministic (packages, then
    /// item order, then depth-first through nested instances), so the
    /// emitted mono modules are stable.
    mono_modules: IndexMap<(SymbolId, Vec<Type>), MonoModule>,
    /// The type arguments of the mono module currently being converted
    /// (`[]` outside a generic def's instantiation).  Every type
    /// fetched from the (generic) analysis is substituted with these
    /// before use.
    mono_env: Vec<Type>,
}

impl<'d> Converter<'d> {
    fn new(db: &'d Db) -> Self {
        Converter {
            db,
            module_ports: IndexMap::new(),
            emitted_module_names: IndexMap::new(),
            module_declared_params: IndexMap::new(),
            mono_modules: IndexMap::new(),
            mono_env: vec![],
        }
    }

    fn run(&mut self) -> Rtlil {
        self.build_module_info();
        let mut modules = vec![];
        let packages = self.db.get_packages();
        for package in packages.ids() {
            modules.extend(self.convert_package(package));
        }
        Rtlil { modules }
    }

    fn build_module_info(&mut self) {
        let symboltable = self.db.get_symboltable();
        let packages = self.db.get_packages();
        for package in packages.ids() {
            let parsing = self.db.get_parsing(package);
            for item_ast in parsing.root().children() {
                let AstNodePayload::ModDef(moddef) = item_ast.payload() else {
                    continue;
                };

                // A generic mod def is never emitted at def level: it
                // has no concrete port widths.  Its instantiations are
                // discovered below and emitted as mono modules.
                if item_generics(&item_ast).is_some() {
                    continue;
                }

                let moddef_name = parsing.string(moddef.name.clone()).to_str_lossy().into_owned();
                let module_path = qualified_module_name(&self.db.get_packages().name(package).to_str_lossy(), &moddef_name);
                let emitted_name = if let Some(cell) = cell_annotation(&self.db, package, &item_ast) {
                    // Yosys matches ext-mod instantiations against its
                    // native cell names (e.g. `SB_RAM40_4K`), so the
                    // `@cell` name is the emitted name.
                    cell
                } else {
                    module_path.clone()
                };
                self.emitted_module_names.insert(module_path.clone(), emitted_name);

                let moddef_symbol = symboltable
                    .resolve_item_in_package(parsing.string(moddef.name), package)
                    .unwrap();
                let ports_of = self.db.get_ports_of(moddef_symbol.id());
                let mut ports = vec![];
                for port in ports_of.iter() {
                    use bstr::ByteSlice;
                    let name = port.path.to_str_lossy().into_owned();
                    let width = port.clone().typ.map(|t| type_width(&t, self.db)).unwrap_or(0);
                    ports.push((name, width));
                }
                self.module_ports.insert(module_path.clone(), ports);

                let params = item_ast.parameter_annotations(&parsing);
                if !params.is_empty() {
                    let declared: Vec<(String, Option<AnnotationValue>)> = params.into_iter()
                        .map(|(name, value)| (name.to_str_lossy().into_owned(), value))
                        .collect();
                    self.module_declared_params.insert(module_path, declared);
                }
            }
        }

        // Discover every instantiation of a generic mod def reachable
        // from a non-generic module, recursively.  Instantiations are
        // keyed by `(def, args)`; identical arguments share one mono
        // module.
        let packages = self.db.get_packages();
        for package in packages.ids() {
            let parsing = self.db.get_parsing(package);
            for item_ast in parsing.root().children() {
                if !matches!(item_ast.payload(), AstNodePayload::ModDef(_)) {
                    continue;
                }
                if item_generics(&item_ast).is_some() {
                    continue;
                }
                for stmt in item_ast.children() {
                    if !matches!(stmt.payload(), AstNodePayload::Submodule(_)) {
                        continue;
                    }
                    let Some((target_symbol, args)) = instantiation_target(self.db, &stmt) else {
                        continue;
                    };
                    if !target_is_generic(self.db, &target_symbol) {
                        continue;
                    }
                    self.register_mono_module(target_symbol.id(), args);
                }
            }
        }
    }

    /// Register the mono module for instantiating the generic def
    /// `def` at `args` (concrete in this context), computing its ports
    /// with the arguments substituted, then recursing into the def's
    /// own instantiations with the arguments composed.
    fn register_mono_module(&mut self, def: SymbolId, args: Vec<Type>) {
        let key = (def, args.clone());
        if self.mono_modules.contains_key(&key) {
            return;
        }

        let db = self.db;
        let symbol = db.get_symboltable().symbol(def);
        let def_location = symbol.location();
        let def_parsing = db.get_parsing(def_location.package());
        let def_node = def_parsing.ast_node(def_location.ast_node_id());
        let AstNodePayload::ModDef(moddef) = def_node.payload() else {
            return;
        };
        let moddef_name = def_parsing.string(moddef.name.clone()).to_str_lossy().into_owned();
        let module_path = qualified_module_name(
            &db.get_packages().name(def_location.package()).to_str_lossy(),
            &moddef_name,
        );

        let def_params = target_params(db, &symbol);
        let origin = crate::types::render::render_mono_item(db, def, &def_params, &args);
        let name = mono_module_name(&module_path, &args);

        // Ports with the instance's type arguments substituted.
        let ports_of = db.get_ports_of(def);
        let mut ports = vec![];
        for port in ports_of.iter() {
            let port_name = port.path.to_str_lossy().into_owned();
            let width = port
                .typ
                .clone()
                .map(|t| type_width(&substitute(&t, &args), db))
                .unwrap_or(0);
            ports.push((port_name, width));
        }

        // `@parameter` annotations declared on the def.
        let declared_params: Vec<(String, Option<AnnotationValue>)> = def_node
            .parameter_annotations(&def_parsing)
            .into_iter()
            .map(|(name, value)| (name.to_str_lossy().into_owned(), value))
            .collect();

        self.mono_modules.insert(
            key.clone(),
            MonoModule {
                args,
                name,
                origin,
                ports,
                declared_params,
            },
        );

        // Recurse into this def's own instantiations, composing the
        // written arguments (which may mention this def's parameters)
        // with this instance's arguments.
        for stmt in def_node.children() {
            if !matches!(stmt.payload(), AstNodePayload::Submodule(_)) {
                continue;
            }
            let Some((target_symbol, written_args)) = instantiation_target(db, &stmt) else {
                continue;
            };
            if !target_is_generic(db, &target_symbol) {
                continue;
            }
            let mono_args: Vec<Type> = written_args
                .iter()
                .map(|arg| substitute(arg, &key.1))
                .collect();
            self.register_mono_module(target_symbol.id(), mono_args);
        }
    }

    /// Build the merged parameter list for a submodule instantiation.
    /// Walks the declared parameters first (using instance-supplied override
    /// or declared default), then appends any instance-supplied names not
    /// in the declared list.  `declared` is the target's `@parameter`
    /// declaration list (def-level or mono-module-level).
    fn build_submodule_parameters(
        &self,
        stmt: &AstNode,
        declared: Option<&[(String, Option<AnnotationValue>)]>,
    ) -> Vec<(String, Param)> {
        use crate::syntax::ast::AnnotationValue;
        // Instance-supplied @parameter annotations.
        let supplied: Vec<(String, Option<AnnotationValue>)> = stmt
            .parameter_annotations(&self.db.get_parsing(stmt.package()))
            .into_iter()
            .map(|(name, value)| (name.to_str_lossy().into_owned(), value))
            .collect();

        let Some(declared) = declared else {
            // Target has no declared parameters; emit only instance-supplied values
            // that have a value (not just a name).
            return supplied.into_iter()
                .filter_map(|(name, value)| value.map(|v| (name, render_param_value(&v))))
                .collect();
        };

        // Build a lookup from instance-supplied names to their values.
        let supplied_map: IndexMap<String, Option<AnnotationValue>> =
            supplied.into_iter().collect();

        let mut result: Vec<(String, Param)> = Vec::with_capacity(declared.len());

        // Walk declared params: use instance override if present, else declared default.
        for (decl_name, decl_default) in declared {
            let rendered = supplied_map.get(decl_name.as_str())
                .and_then(|v| v.as_ref())
                .or(decl_default.as_ref())
                .map(render_param_value);
            if let Some(rendered) = rendered {
                result.push((decl_name.clone(), rendered));
            }
        }

        // Append any instance-supplied names not in the declared list.
        for (name, value) in supplied_map.iter() {
            if !declared.iter().any(|(d, _)| d == name) {
                if let Some(v) = value {
                    result.push((name.clone(), render_param_value(v)));
                }
            }
        }

        result
    }

    fn convert_package(&mut self, package: PackageId) -> Vec<Module> {
        let parsing = self.db.get_parsing(package);
        let symboltable = self.db.get_symboltable();
        let mut modules = vec![];
        for item_ast in parsing.root().children() {
            let AstNodePayload::ModDef(moddef) = item_ast.payload() else {
                continue;
            };
            if moddef.is_ext {
                // Ext mod defs are not emitted: the toolchain's own
                // Verilog (read alongside `design.il`) or Yosys' known
                // cells provide them.
                continue;
            }
            if item_generics(&item_ast).is_some() {
                // A generic mod def: emit one module per discovered
                // instantiation of it (in discovery order), each with
                // its own arguments in scope.  An uninstantiated
                // generic def emits nothing.
                let moddef_symbol = symboltable
                    .resolve_item_in_package(parsing.string(moddef.name), package)
                    .unwrap();
                let keys: Vec<(SymbolId, Vec<Type>)> = self
                    .mono_modules
                    .keys()
                    .filter(|(def, _)| *def == moddef_symbol.id())
                    .cloned()
                    .collect();
                for key in keys {
                    let Some(mono) = self.mono_modules.get(&key) else {
                        continue;
                    };
                    self.mono_env = mono.args.clone();
                    let item_ast = item_ast.clone();
                    modules.push(self.convert_moddef(package, item_ast, Some(mono)));
                }
                self.mono_env = vec![];
            } else {
                self.mono_env = vec![];
                modules.push(self.convert_moddef(package, item_ast, None));
            }
        }
        modules
    }

    /// Convert one mod def to an RTLIL module.  `mono` names the
    /// mono-module instantiation being converted (`None` for a plain
    /// non-generic def); when present, every type fetched from the
    /// (generic) analysis is substituted with `self.mono_env` — the
    /// instance's type arguments — before use.
    fn convert_moddef(
        &self,
        package: PackageId,
        item_ast: AstNode,
        mono: Option<&MonoModule>,
    ) -> Module {
        let AstNodePayload::ModDef(moddef) = item_ast.payload() else {
            panic!("expected ModDef");
        };
        let parsing = self.db.get_parsing(package);
        let moddef_name = parsing.string(moddef.name.clone()).to_str_lossy().into_owned();
        let module_path = qualified_module_name(&self.db.get_packages().name(package).to_str_lossy(), &moddef_name);
        let module_name = match mono {
            Some(mono) => mono.name.clone(),
            None => self.emitted_module_names[&module_path].clone(),
        };

        let symboltable = self.db.get_symboltable();
        let moddef_symbol = symboltable
            .resolve_item_in_package(parsing.string(moddef.name), package)
            .unwrap();
        let element_analysis = self.db.get_element_analysis(moddef_symbol.id());

        let mut module = Module {
            name: module_name,
            ..Module::default()
        };
        if let Some(mono) = mono {
            // The readable origin of a hash-mangled mono module name,
            // mirroring the Verilog backend's `//` origin comment.
            module.comments.push(format!("mono: {}", mono.origin));
        }
        let mut scheduler = Scheduler::new();
        // reg name -> the clock it is clocked by: an explicit `on <EXPR>`
        // clause, or — when this module declares exactly one Clock-typed
        // component — that component as the implicit `on`.
        let mut sequential_regs: IndexMap<String, ClockSource> = IndexMap::new();
        let implicit_clock: Option<String> = element_analysis
            .implicit_clock()
            .map(|id| element_analysis.path_string(id).to_str_lossy().into_owned());
        // The module's registers (including outgoing regs and wires
        // clocked by an explicit `on`), for the `\init` default.
        let mut reg_wires: IndexMap<String, Width> = IndexMap::new();
        // Memory write processes, keyed by the memory's name: one
        // process per memory, all write sites in driver order.
        let mut memory_processes: IndexMap<String, Process> = IndexMap::new();

        // Gather ports using get_ports_of, substituting the mono
        // instantiation's type arguments when converting a generic def.
        let ports_of = self.db.get_ports_of(moddef_symbol.id());
        for (port_number, port) in ports_of.iter().enumerate() {
            use bstr::ByteSlice;
            let name = port.path.to_str_lossy().into_owned();
            let width = port.typ.clone().map(|t| type_width(&self.mono_substitute(t), self.db)).unwrap_or(0);
            let is_outgoing_reg = element_analysis
                .resolve_dotted(port.path.as_bstr())
                .and_then(|id| element_analysis.component(id))
                .is_some_and(|element| element.component_kind() == ComponentKind::OutgoingReg);
            if is_outgoing_reg {
                reg_wires.insert(name.clone(), width);
            }
            module.wires.push(Wire {
                port: Some((port.dir, port_number as u32)),
                ..Wire::public(name, width)
            });
        }

        // First pass: wires, memories, instances, on
        for stmt in item_ast.children() {
            match stmt.payload() {
                AstNodePayload::Component(component) => {
                    let name = parsing.string(component.name.text.clone()).to_str_lossy().into_owned();
                    let typ = element_analysis.type_of_dotted(parsing.string(component.name.text)).unwrap();
                    let typ = self.mono_substitute(typ);
                    let width = type_width(&typ, self.db);
                    match component.kind {
                        ComponentKind::Incoming | ComponentKind::Outgoing
                        | ComponentKind::OutgoingWire => {
                            // Ports are now handled by get_ports_of above.
                        }
                        ComponentKind::OutgoingReg => {
                            // The port wire was declared above; register
                            // the clock like a reg.
                            let children = stmt.children();
                            let clock_child = children.iter().skip(2).find(|c| !matches!(c.payload(), AstNodePayload::It));
                            if let Some(clock_node) = clock_child {
                                sequential_regs.insert(name.clone(), ClockSource::Explicit(clock_node.id()));
                            } else if let Some(implicit_clock_name) = &implicit_clock {
                                sequential_regs.insert(name.clone(), ClockSource::Implicit(implicit_clock_name.clone()));
                            }
                        }
                        ComponentKind::Wire => {
                            let children = stmt.children();
                            let clock_child = children.iter().skip(2).find(|c| !matches!(c.payload(), AstNodePayload::It));
                            if let Some(clock_node) = clock_child {
                                // Wire with explicit `on clock` — treat exactly like a Reg.
                                sequential_regs.insert(name.clone(), ClockSource::Explicit(clock_node.id()));
                                reg_wires.insert(name.clone(), width);
                            }
                            module.wires.push(Wire::public(&name, width));
                        }
                        ComponentKind::Reg => {
                            // Regs with `on clock` have a non-ItBlock child after the type.
                            let children = stmt.children();
                            let clock_child = children.iter().skip(2).find(|c| !matches!(c.payload(), AstNodePayload::It));
                            if let Some(clock_node) = clock_child {
                                sequential_regs.insert(name.clone(), ClockSource::Explicit(clock_node.id()));
                            } else if let Some(implicit_clock_name) = &implicit_clock {
                                sequential_regs.insert(name.clone(), ClockSource::Implicit(implicit_clock_name.clone()));
                            }
                            reg_wires.insert(name.clone(), width);
                            module.wires.push(Wire::public(&name, width));
                        }
                        ComponentKind::Memory => {
                            // A behavioral memory: declared with
                            // `memory`, written from the driver
                            // analysis (one process per memory), read
                            // through `$memrd` cells in expressions.
                            let component_info =
                                element_analysis
                                    .resolve_dotted(parsing.string(component.name.text).as_bstr())
                                    .and_then(|id| element_analysis.component(id));
                            let Some(depth) = component_info.and_then(|c| c.depth()) else {
                                // Invalid depth: already diagnosed.
                                continue;
                            };
                            let mut attributes = vec![];
                            // `@memory_style`: the check phase has
                            // already validated the value, so an
                            // unparseable one is silently dropped
                            // here rather than mis-emitted.
                            if let Some(style) = memory_style_annotation(&parsing, &stmt)
                                .and_then(|(value, _)| {
                                    MemoryStyle::from_annotation_value(value.as_bstr())
                                })
                            {
                                attributes.push(("\\ram_style".to_string(), style.yosys_value().to_string()));
                            }
                            module.memories.push(Memory {
                                name: name.clone(),
                                width,
                                size: depth,
                                attributes,
                            });
                            // Image initialization becomes `$meminit_v2`
                            // cells (one per word, like Yosys' own
                            // output), for every image kind: hex files
                            // are parsed here instead of being left to
                            // `$readmemh`, which `read_rtlil` cannot
                            // execute.
                            let words = self.memory_image_words(package, &stmt, width);
                            for (index, value) in words.into_iter().enumerate() {
                                let addr_width = 32;
                                let cell = Cell::new("$meminit_v2", format!("meminit${name}${index}"))
                                    .param("ABITS", Param::Int(addr_width as i64))
                                    .param("MEMID", Param::Str(format!("\\{name}")))
                                    .param("PRIORITY", Param::Int(index as i64))
                                    .param("WIDTH", Param::Int(width as i64))
                                    .param("WORDS", Param::Int(1))
                                    .connect("ADDR", SigSpec::Const(Const::value(index as WordValue, addr_width)))
                                    .connect("DATA", SigSpec::Const(Const::value(value, width)))
                                    .connect("EN", SigSpec::Const(Const::fill('1', width)));
                                module.cells.push(cell);
                            }
                        }
                        ComponentKind::Net => {
                            module.wires.push(Wire::public(&name, width));
                        }
                        ComponentKind::Bus => {}
                    }
                }
                AstNodePayload::Submodule(module_stmt) => {
                    let raw_name = parsing.string(module_stmt.name.text).to_str_lossy().into_owned();
                    // Resolve the target and this instance's type
                    // arguments.  A generic target refers to its
                    // discovered mono module, with the written arguments
                    // composed with the current mono instantiation's
                    // arguments; a non-generic target uses the def-level
                    // registration.
                    let (ports_info, sub_name, declared_params) =
                        match instantiation_target(self.db, &stmt) {
                            Some((target_symbol, written_args))
                                if target_is_generic(self.db, &target_symbol) =>
                            {
                                let mono_args: Vec<Type> = written_args
                                    .iter()
                                    .map(|arg| self.mono_substitute(arg.clone()))
                                    .collect();
                                let mono =
                                    self.mono_modules.get(&(target_symbol.id(), mono_args))
                                        .expect("mono module of an instantiation must have been discovered");
                                (
                                    mono.ports.clone(),
                                    mono.name.clone(),
                                    Some(mono.declared_params.as_slice()),
                                )
                            }
                            _ => {
                                // The Ofness child may sit at different indices depending
                                // on whether an Annotations child is present, so locate it by
                                // payload rather than a hard-coded index.
                                let ofness_node = stmt.children().iter()
                                    .find(|c| matches!(c.payload(), AstNodePayload::Ofness(_)))
                                    .cloned()
                                    .expect("Submodule node must have an Ofness child");
                                let mod_path = render_ofness_path(ofness_node, self.db, package, &symboltable);
                                let ports_info = self.module_ports.get(&mod_path).cloned().unwrap_or_default();
                                let sub_name = self.emitted_module_names.get(&mod_path)
                                    .cloned()
                                    .unwrap_or_else(|| mod_path.clone());
                                let declared_params = self.module_declared_params.get(&mod_path).map(|v| v.as_slice());
                                (ports_info, sub_name, declared_params)
                            }
                        };
                    for (port_name, width) in &ports_info {
                        module.wires.push(Wire::public(format!("{raw_name}.{port_name}"), *width));
                    }
                    let mut cell = Cell::new(sub_name, raw_name.clone());
                    for (port_name, width) in &ports_info {
                        cell = cell.connect(
                            port_name,
                            SigSpec::Slice(format!("{raw_name}.{port_name}"), 0, *width),
                        );
                    }
                    cell.params = self.build_submodule_parameters(&stmt, declared_params);
                    module.cells.push(cell);
                }

                _ => {}
            }
        }

        // Second pass: drivers via DriverAnalysis
        let mut hole_regions: Vec<String> = vec![];

        let driver_analysis = self.db.get_driver_analysis(moddef_symbol.id());
        for (comp_id, comp_drivers) in driver_analysis.drivers() {
            let Some(component) = element_analysis.component(*comp_id) else { continue };
            let path = element_analysis.path_string(*comp_id).to_str_lossy().into_owned();
            let Some(typ) = component.typ().cloned().map(|t| self.mono_substitute(t)) else { continue };
            let net = component.component_kind().is_net();

            for driver in comp_drivers {
                // Bidirectional drivers are emitted by the dedicated pass below.
                if matches!(driver, Driver::Bidirectional(_)) {
                    continue;
                }

                // A memory's driver tree is its write site: collect the
                // write leaves with their accumulated enable conditions
                // and record them in the memory's write process.
                if component.component_kind() == ComponentKind::Memory {
                    let Some(clock) = component.clock() else {
                        continue; // unresolved clock: already diagnosed
                    };
                    let Some(depth) = component.depth() else {
                        continue; // invalid depth: already diagnosed
                    };
                    let clock_name = clock.to_str_lossy().into_owned();
                    let process = memory_processes.entry(path.clone()).or_insert_with(|| {
                        let name = scheduler.fresh_process_name();
                        Process {
                            name,
                            attributes: vec![],
                            body: vec![],
                            syncs: vec![Sync {
                                kind: SyncKind::Posedge(clock_name.clone()),
                                updates: vec![],
                                memwrs: vec![],
                            }],
                        }
                    });
                    // The address width: wide enough for the memory's
                    // depth and for every dynamic index expression.
                    let mut abits = memory_abits(depth);
                    for index_width in self.write_index_widths(package, driver) {
                        abits = abits.max(index_width);
                    }
                    // Collect the write leaves with their accumulated
                    // enable conditions.  The leaves' address and data
                    // expressions are converted during the walk, so
                    // pattern-variable substitutions from an enclosing
                    // match arm are still in scope.
                    let word_width = type_width(&typ, self.db);
                    let mut leaves = vec![];
                    self.collect_write_leaves(package, driver, None, abits, word_width, &typ, &mut scheduler, &mut leaves);
                    for (condition, addr, data) in leaves {
                        // The write enable: the accumulated driver-tree
                        // condition (each write leaf fires only when its
                        // when/match path is taken), replicated across
                        // the word's bits.  An unconditional leaf
                        // writes every cycle, like Verilog's unguarded
                        // nonblocking write.
                        let en = match &condition {
                            Some(condition) => SigSpec::Concat(
                                std::iter::repeat(condition.clone())
                                    .take(word_width as usize)
                                    .collect(),
                            ),
                            None => SigSpec::Const(Const::fill('1', word_width)),
                        };
                        process.syncs[0].memwrs.push(Memwr {
                            mem: path.clone(),
                            addr: fit_to_width(addr, abits),
                            data: fit_to_width(data, word_width),
                            en,
                            priority: Const::xs(0),
                        });
                    }
                    continue;
                }

                // Collect holes from this driver tree
                for region in self.collect_driver_holes(driver) {
                    hole_regions.push(region);
                }

                // For latched-driver wires without an explicit `on clock`, infer the clock
                // from any sequential reg already found in this module.
                let latched = driver.driver_type() == DriverType::Latched;
                let clock_source = sequential_regs.get(&path).cloned().or_else(|| {
                    if latched { sequential_regs.values().next().cloned() } else { None }
                });

                if let Some(clock_source) = clock_source {
                    // A latched driver always targets a register: the
                    // wire was declared as a Reg / clocked Wire in the
                    // first pass, or is an outgoing reg port.
                    reg_wires.entry(path.clone()).or_insert_with(|| type_width(&typ, self.db));
                    let clock_sig = match &clock_source {
                        ClockSource::Explicit(clock_id) => {
                            let clock_node = parsing.ast_node(*clock_id);
                            let clock_type = self.node_type(package, &clock_node).unwrap();
                            self.convert_expr(package, clock_node, &clock_type, &mut scheduler)
                        }
                        ClockSource::Implicit(implicit_clock_name) => {
                            SigSpec::Slice(implicit_clock_name.clone(), 0, 1)
                        }
                    };
                    let clock_name = self.clock_wire_name(clock_sig);
                    let width = type_width(&typ, self.db);
                    let next_name = scheduler.fresh_temp_name("next", width);
                    // Hold default: the register keeps its value unless
                    // a driver arm assigns it (no else = hold, like the
                    // Verilog backend's empty default arm).
                    let mut body = vec![ProcStmt::Assign(
                        SigSpec::Slice(next_name.clone(), 0, width),
                        SigSpec::Slice(path.clone(), 0, width),
                    )];
                    match driver {
                        Driver::If(driver_if) if driver_if.driver_type == DriverType::Latched => {
                            self.append_latched_driver_when(package, &driver_if, &typ, &path, &next_name, &mut scheduler, &mut body);
                        }
                        Driver::Match(driver_match) if driver_match.driver_type == DriverType::Latched => {
                            self.append_latched_driver_match(package, driver_match, &typ, &path, &next_name, &mut scheduler, &mut body);
                        }
                        _ => {
                            let expr = self.convert_driver_to_sig(package, driver, &typ, net, &mut scheduler);
                            body.push(ProcStmt::Assign(
                                SigSpec::Slice(next_name.clone(), 0, width),
                                fit_to_width(expr, width),
                            ));
                        }
                    }
                    module.processes.push(Process {
                        name: scheduler.fresh_process_name(),
                        attributes: vec![],
                        body,
                        syncs: vec![Sync {
                            kind: SyncKind::Posedge(clock_name),
                            updates: vec![(path.clone(), SigSpec::Slice(next_name, 0, width))],
                            memwrs: vec![],
                        }],
                    });
                } else {
                    // Combinational driver: a `connect` onto the
                    // component's wire.  An absent driver leaves the
                    // wire undriven (or driven by its z/x default,
                    // mirroring the Verilog backend's `assign x = 1'bz`).
                    let expr = self.convert_driver_to_sig(package, driver, &typ, net, &mut scheduler);
                    let target_width = type_width(&typ, self.db);
                    module.connects.push((
                        SigSpec::Slice(path.clone(), 0, target_width),
                        fit_to_width(expr, target_width),
                    ));
                }
            }
        }

        // Handle bidirectional drivers (socket connections).
        // Recurse into Submodule It-blocks to find nested :=: statements,
        // resolving `it.*` paths to the actual submodule instance name.
        collect_bidirectional_connects(
            item_ast.children(),
            self.db,
            &element_analysis,
            None,
            &mut module,
        );

        // Explicit `initial` values, keyed by wire name. These are built from
        // DriverAnalysis (not from the first pass) so that outgoing regs,
        // which have no separate internal wire, are included.
        let mut initial_values: IndexMap<String, SigSpec> = IndexMap::new();
        for (comp_id, locs) in driver_analysis.initials() {
            let Some(component) = element_analysis.component(*comp_id) else { continue };
            let Some(typ) = component.typ().cloned().map(|t| self.mono_substitute(t)) else { continue };
            let Some(loc) = locs.first() else { continue };
            let expr_parsing = self.db.get_parsing(loc.package());
            let expr_node = expr_parsing.ast_node(loc.ast_node_id());
            let expr = self.convert_expr(package, expr_node, &typ, &mut scheduler);
            let name = element_analysis.path_string(*comp_id).to_str_lossy().into_owned();
            initial_values.insert(name, fit_to_width(expr, type_width(&typ, self.db)));
        }

        // Every register gets an initial value: its explicit `initial`
        // if it is a compile-time constant (an `init` attribute), else
        // an init process; otherwise 0.
        for (name, width) in &reg_wires {
            let initial = initial_values.shift_remove(name).unwrap_or_else(|| SigSpec::Const(Const::zeros(*width)));
            if let Some(constant) = const_of_sig(&initial) {
                set_wire_init(&mut module, name, fit_const(constant, *width));
            } else {
                let init_name = scheduler.fresh_temp_name("init", *width);
                module.processes.push(Process {
                    name: scheduler.fresh_process_name(),
                    attributes: vec![],
                    body: vec![ProcStmt::Assign(
                        SigSpec::Slice(init_name.clone(), 0, *width),
                        initial,
                    )],
                    syncs: vec![Sync {
                        kind: SyncKind::Init,
                        updates: vec![(name.clone(), SigSpec::Slice(init_name, 0, *width))],
                        memwrs: vec![],
                    }],
                });
            }
        }
        // Remaining explicit initials (e.g. outgoing regs not in the
        // first-pass registry — none today, but the Verilog backend
        // keeps the same guard).
        for (name, expr) in initial_values {
            let width = expr.width();
            let Some(constant) = const_of_sig(&expr) else {
                let init_name = scheduler.fresh_temp_name("init", width);
                module.processes.push(Process {
                    name: scheduler.fresh_process_name(),
                    attributes: vec![],
                    body: vec![ProcStmt::Assign(
                        SigSpec::Slice(init_name.clone(), 0, width),
                        expr,
                    )],
                    syncs: vec![Sync {
                        kind: SyncKind::Init,
                        updates: vec![(name.clone(), SigSpec::Slice(init_name, 0, width))],
                        memwrs: vec![],
                    }],
                });
                continue;
            };
            set_wire_init(&mut module, &name, fit_const(constant, width));
        }

        // Memory write processes join the module.
        for (_, process) in memory_processes {
            module.processes.push(process);
        }

        // Hole notes: the Verilog backend prints `$display` messages
        // in simulation; RTLIL has no display mechanism, so the hole
        // regions are recorded as comments in `design.il`.
        // BACKENDS-DIVERGE: hole visibility differs from the Verilog
        // backend's `$display` under simulation (`vir run` pins the
        // Verilog backend, so simulation parity is unaffected).
        for region in hole_regions {
            module.comments.push(format!("HOLE: ? at {region}"));
        }

        // Collect any temp wires/cells generated by expression
        // conversion (match expressions, operator cells, ...).
        module.cells.extend(scheduler.cells.drain(..));
        module.wires.extend(scheduler.wires.drain(..));

        module
    }

    /// The image words of an `@image`/`@image_hex`/`@image_inline`
    /// memory: hex files are parsed here (there is no `$readmemh` in
    /// RTLIL), raw files and inline strings are word-packed.
    /// Unreadable images are skipped — the check phase validated them.
    fn memory_image_words(&self, package: PackageId, stmt: &AstNode<'_>, width: Width) -> Vec<WordValue> {
        let parsing = self.db.get_parsing(package);
        let Some((kind, arg, _)) = memory_image_annotation(&parsing, stmt) else {
            return vec![];
        };
        let image = MemoryImage::resolve(self.db.project_root(), kind, arg.as_bstr());
        let bytes = match image.bytes() {
            Ok(bytes) => bytes,
            Err(_) => return vec![],
        };
        match image.kind {
            MemoryImageKind::Raw | MemoryImageKind::Inline => {
                memory_image::parse_raw_image(&bytes, width).unwrap_or_default()
            }
            MemoryImageKind::Hex => {
                match std::str::from_utf8(&bytes) {
                    Ok(text) => memory_image::parse_hex_image(text, width).unwrap_or_default(),
                    Err(_) => vec![],
                }
            }
        }
    }

    /// Reduce a clock sigspec to the wire name the `sync posedge`
    /// rule needs.  Clock expressions are component references (a
    /// plain path, possibly beta-reduced through a `let` to another
    /// reference), so the sigspec is a wire slice; anything else is a
    /// backend limitation.
    fn clock_wire_name(&self, clock: SigSpec) -> String {
        match clock {
            SigSpec::Slice(name, 0, 1) => name,
            SigSpec::Concat(mut items) if items.len() == 1 => {
                self.clock_wire_name(items.remove(0))
            }
            _ => panic!("clock expression does not lower to a single wire"),
        }
    }

    /// Recursively collects the region strings of all `?` (hole) nodes in a driver tree.
    fn collect_driver_holes(&self, driver: &Driver) -> Vec<String> {
        match driver {
            Driver::Expr(_, loc) => {
                let parsing = self.db.get_parsing(loc.package());
                let expr_node = parsing.ast_node(loc.ast_node_id());
                collect_ast_holes(expr_node, self.db)
            }
            Driver::Write { index, rhs, .. } => {
                let mut holes = vec![];
                let mut parts = vec![rhs.clone()];
                if let WriteIndex::Dyn(index) = index {
                    parts.push(index.clone());
                }
                for loc in parts {
                    let parsing = self.db.get_parsing(loc.package());
                    let expr_node = parsing.ast_node(loc.ast_node_id());
                    holes.extend(collect_ast_holes(expr_node, self.db));
                }
                holes
            }
            Driver::Bidirectional(_) => vec![],
            Driver::Absent => vec![],
            Driver::If(driver_if) => {
                let mut holes = vec![];
                for (_, sub_driver) in &driver_if.clauses {
                    holes.extend(self.collect_driver_holes(sub_driver));
                }
                if let Some(else_driver) = &driver_if.else_clause {
                    holes.extend(self.collect_driver_holes(else_driver));
                }
                holes
            }
            Driver::Match(driver_match) => {
                let mut holes = vec![];
                for (_, sub_driver) in &driver_match.arms {
                    holes.extend(self.collect_driver_holes(sub_driver));
                }
                if let Some(else_driver) = &driver_match.else_clause {
                    holes.extend(self.collect_driver_holes(else_driver));
                }
                holes
            }
        }
    }

    /// The widths of every dynamic write index in a memory driver
    /// tree, for sizing the write process's address sigspecs.
    fn write_index_widths(&self, package: PackageId, driver: &Driver) -> Vec<Width> {
        match driver {
            Driver::Write { index, .. } => match index {
                WriteIndex::Const(_) => vec![],
                WriteIndex::Dyn(index) => {
                    let parsing = self.db.get_parsing(index.package());
                    let node = parsing.ast_node(index.ast_node_id());
                    vec![self.node_width(package, &node)]
                }
            },
            Driver::Expr(..) | Driver::Bidirectional(_) | Driver::Absent => vec![],
            Driver::If(driver_if) => {
                let mut widths = vec![];
                for (_, sub_driver) in &driver_if.clauses {
                    widths.extend(self.write_index_widths(package, sub_driver));
                }
                if let Some(else_driver) = &driver_if.else_clause {
                    widths.extend(self.write_index_widths(package, else_driver));
                }
                widths
            }
            Driver::Match(driver_match) => {
                let mut widths = vec![];
                for (_, sub_driver) in &driver_match.arms {
                    widths.extend(self.write_index_widths(package, sub_driver));
                }
                if let Some(else_driver) = &driver_match.else_clause {
                    widths.extend(self.write_index_widths(package, else_driver));
                }
                widths
            }
        }
    }

    /// Collect the write leaves of a memory driver tree, each with its
    /// accumulated enable condition: the conjunction of the guards
    /// along its when/match path (first-match-wins included — a match
    /// arm is additionally guarded by the earlier arms *not* matching,
    /// which is what Verilog's ordered `casez` gives for free).
    ///
    /// The leaf's address and data expressions are converted during
    /// the walk, so pattern-variable substitutions from an enclosing
    /// match arm are still in scope.
    #[allow(clippy::too_many_arguments)]
    fn collect_write_leaves(
        &self,
        package: PackageId,
        driver: &Driver,
        condition: Option<SigSpec>,
        abits: Width,
        word_width: Width,
        elem_typ: &Type,
        scheduler: &mut Scheduler,
        leaves: &mut Vec<(Option<SigSpec>, SigSpec, SigSpec)>,
    ) {
        match driver {
            Driver::Write { index, rhs, .. } => {
                let addr = match index {
                    // A constant index: a write to one word.
                    WriteIndex::Const(index) => {
                        SigSpec::Const(Const::value(u64::from(*index), abits))
                    }
                    WriteIndex::Dyn(index) => {
                        let index_parsing = self.db.get_parsing(index.package());
                        let index_node = index_parsing.ast_node(index.ast_node_id());
                        let index_typ =
                            self.node_type(package, &index_node).unwrap_or(Type::Word(32));
                        self.convert_expr(package, index_node, &index_typ, scheduler)
                    }
                };
                let rhs_parsing = self.db.get_parsing(rhs.package());
                let rhs_node = rhs_parsing.ast_node(rhs.ast_node_id());
                let data = self.convert_expr(package, rhs_node, elem_typ, scheduler);
                leaves.push((condition, fit_to_width(addr, abits), fit_to_width(data, word_width)));
            }
            // Non-write leaves contribute nothing (a memory's driver
            // tree is its write sites).
            Driver::Expr(..) | Driver::Bidirectional(_) | Driver::Absent => {}
            Driver::If(driver_if) => {
                // Right-associative clause chain: clause i fires when
                // every earlier guard was false and guard_i is true;
                // the else arm fires when every guard was false.
                let mut missed: Option<SigSpec> = None;
                for (cond_loc, sub_driver) in &driver_if.clauses {
                    let cond_parsing = self.db.get_parsing(cond_loc.package());
                    let cond_node = cond_parsing.ast_node(cond_loc.ast_node_id());
                    let cond_type = self.node_type(package, &cond_node).unwrap_or(Type::Bit);
                    let guard = self.convert_expr(package, cond_node, &cond_type, scheduler);
                    let guard = fit_to_width(guard, 1);
                    let arm_condition = self.and_all(&[
                        condition.clone(),
                        Some(guard.clone()),
                        missed.clone(),
                    ], scheduler);
                    self.collect_write_leaves(package, sub_driver, arm_condition, abits, word_width, elem_typ, scheduler, leaves);
                    missed = self.and_all(&[missed, Some(self.not_sig(guard, scheduler))], scheduler);
                }
                if let Some(else_driver) = &driver_if.else_clause {
                    let else_condition = self.and_all(&[condition, missed], scheduler);
                    self.collect_write_leaves(package, else_driver, else_condition, abits, word_width, elem_typ, scheduler, leaves);
                }
            }
            Driver::Match(driver_match) => {
                let db = self.db;
                let subject_parsing = db.get_parsing(driver_match.subject.package());
                let subject_node = subject_parsing.ast_node(driver_match.subject.ast_node_id());
                let subject_typ = self.node_type(package, &subject_node).unwrap();
                let subject_sig = self.convert_expr(package, subject_node, &subject_typ, scheduler);
                let subject_sig = fit_to_width(subject_sig, type_width(&subject_typ, db));

                let mut missed: Option<SigSpec> = None;
                for (pat_loc, sub_driver) in &driver_match.arms {
                    let pat_parsing = db.get_parsing(pat_loc.package());
                    let pat_node = pat_parsing.ast_node(pat_loc.ast_node_id());
                    let mut bound_keys: Vec<String> = vec![];
                    let (mask, required) = self.build_pattern_bits(&pat_node, &subject_sig, &subject_typ, scheduler, &mut bound_keys);
                    let matches_arm = self.masked_compare(&subject_sig, &mask, &required, scheduler);
                    // Bound pattern variables scope over this arm's
                    // leaves; they are registered above and removed
                    // below, after the recursion.
                    let arm_condition = self.and_all(&[
                        condition.clone(),
                        Some(matches_arm.clone()),
                        missed.clone(),
                    ], scheduler);
                    self.collect_write_leaves(package, sub_driver, arm_condition, abits, word_width, elem_typ, scheduler, leaves);
                    scheduler.remove_bound_keys(&bound_keys);
                    missed = self.and_all(&[missed, Some(self.not_sig(matches_arm, scheduler))], scheduler);
                }
                if let Some(else_driver) = &driver_match.else_clause {
                    let else_condition = self.and_all(&[condition, missed], scheduler);
                    self.collect_write_leaves(package, else_driver, else_condition, abits, word_width, elem_typ, scheduler, leaves);
                }
            }
        }
    }

    /// Convert a `Driver` tree to a sigspec (for combinational drivers).
    /// `Driver::If` becomes a right-associative `$mux` chain
    /// (`cond ? then : else`); `Driver::Match` becomes a `$pmux`.
    fn convert_driver_to_sig(
        &self,
        package: PackageId,
        driver: &Driver,
        typ: &Type,
        net: bool,
        scheduler: &mut Scheduler,
    ) -> SigSpec {
        match driver {
            Driver::Expr(_, loc) => {
                let parsing = self.db.get_parsing(loc.package());
                let expr_node = parsing.ast_node(loc.ast_node_id());
                self.convert_expr(package, expr_node, typ, scheduler)
            }
            Driver::Bidirectional(_) => unreachable!("Bidirectional drivers are emitted directly, not via convert_driver_to_sig"),
            Driver::Write { .. } => unreachable!("memory write drivers are emitted by the memory-write pass, not convert_driver_to_sig"),
            Driver::Absent => self.driver_default_sig(typ, net),
            Driver::If(driver_if) => self.convert_driver_when_to_sig(package, driver_if, typ, net, scheduler),
            Driver::Match(driver_match) => self.convert_match_driver_to_sig(package, driver_match, typ, net, scheduler),
        }
    }

    /// The value an absent (or missing-else) driver arm leaves:
    /// high-impedance for nets (no driver), `x` for registers.
    fn driver_default_sig(&self, typ: &Type, net: bool) -> SigSpec {
        let width = type_width(typ, self.db);
        if net {
            SigSpec::Const(Const::zs(width))
        } else {
            SigSpec::Const(Const::xs(width))
        }
    }

    fn convert_driver_when_to_sig(
        &self,
        package: PackageId,
        driver_if: &DriverIf,
        typ: &Type,
        net: bool,
        scheduler: &mut Scheduler,
    ) -> SigSpec {
        let else_sig = match &driver_if.else_clause {
            Some(else_driver) => self.convert_driver_to_sig(package, else_driver, typ, net, scheduler),
            None => self.driver_default_sig(typ, net),
        };

        driver_if.clauses.iter().rev().fold(else_sig, |acc, (cond_loc, sub_driver)| {
            let cond_parsing = self.db.get_parsing(cond_loc.package());
            let cond_node = cond_parsing.ast_node(cond_loc.ast_node_id());
            let cond_type = self.node_type(package, &cond_node).unwrap_or(Type::Bit);
            let cond_sig = self.convert_expr(package, cond_node, &cond_type, scheduler);
            let then_sig = self.convert_driver_to_sig(package, sub_driver, typ, net, scheduler);
            self.mux_cell(cond_sig, then_sig, acc, type_width(typ, self.db), scheduler)
        })
    }

    /// A `$mux` cell: `Y = S ? B : A`, output on a fresh temp wire.
    fn mux_cell(
        &self,
        cond: SigSpec,
        then_sig: SigSpec,
        else_sig: SigSpec,
        width: Width,
        scheduler: &mut Scheduler,
    ) -> SigSpec {
        let cell = Cell::new("$mux", "")
            .param("WIDTH", Param::Int(width as i64))
            .connect("A", fit_to_width(else_sig, width))
            .connect("B", fit_to_width(then_sig, width))
            .connect("S", fit_to_width(cond, 1));
        scheduler.cell_output(cell, width)
    }

    /// Convert a latched `Driver::Match` into a `$pmux` cell: one
    /// masked comparison per arm (the select), the arm values
    /// concatenated (the data), the else value (or the driver
    /// default) as `A`.  (For *latched* match drivers the process
    /// form — `append_latched_driver_match` — is used instead; this
    /// is the combinational path.)
    fn convert_match_driver_to_sig(
        &self,
        package: PackageId,
        driver_match: &DriverMatch,
        typ: &Type,
        net: bool,
        scheduler: &mut Scheduler,
    ) -> SigSpec {
        let db = self.db;
        let subject_parsing = db.get_parsing(driver_match.subject.package());
        let subject_node = subject_parsing.ast_node(driver_match.subject.ast_node_id());
        let subject_typ = self.node_type(package, &subject_node).unwrap();
        let subject_sig = self.convert_expr(package, subject_node, &subject_typ, scheduler);
        let subject_width = type_width(&subject_typ, db);
        let subject_sig = fit_to_width(subject_sig, subject_width);

        let mut arms = vec![];
        for (pat_loc, sub_driver) in &driver_match.arms {
            let pat_parsing = db.get_parsing(pat_loc.package());
            let pat_node = pat_parsing.ast_node(pat_loc.ast_node_id());
            let mut bound_keys: Vec<String> = vec![];
            let (mask, required) = self.build_pattern_bits(&pat_node, &subject_sig, &subject_typ, scheduler, &mut bound_keys);
            let arm_sig = self.convert_driver_to_sig(package, sub_driver, typ, net, scheduler);
            scheduler.remove_bound_keys(&bound_keys);
            arms.push((mask, required, arm_sig));
        }

        let default = match &driver_match.else_clause {
            Some(else_driver) => self.convert_driver_to_sig(package, else_driver, typ, net, scheduler),
            None => self.driver_default_sig(typ, net),
        };

        self.assemble_pmux(&subject_sig, subject_width, arms, default, type_width(typ, db), scheduler)
    }

    /// Assemble a `$pmux` cell from per-arm (mask, required, value)
    /// triples: each arm gets a masked-compare select and a
    /// width-fitted data slice; the default is the `A` input.  First
    /// matching select wins, like Verilog `casez`.
    fn assemble_pmux(
        &self,
        subject: &SigSpec,
        _subject_width: Width,
        arms: Vec<(String, String, SigSpec)>,
        default: SigSpec,
        result_width: Width,
        scheduler: &mut Scheduler,
    ) -> SigSpec {
        if arms.is_empty() {
            return fit_to_width(default, result_width);
        }
        let mut selects = vec![];
        let mut values = vec![];
        for (mask, required, value) in arms {
            selects.push(self.masked_compare(subject, &mask, &required, scheduler));
            values.push(fit_to_width(value, result_width));
        }
        let cell = Cell::new("$pmux", "")
            .param("WIDTH", Param::Int(result_width as i64))
            .param("S_WIDTH", Param::Int(selects.len() as i64))
            .connect("A", fit_to_width(default, result_width))
            .connect("B", SigSpec::Concat(values))
            .connect("S", SigSpec::Concat(selects));
        scheduler.cell_output(cell, result_width)
    }

    /// A one-bit comparison `(subject & mask) == required`, as two
    /// cells into fresh temps.  When the mask is all-ones (a literal
    /// pattern), the `$and` is skipped.
    fn masked_compare(
        &self,
        subject: &SigSpec,
        mask: &str,
        required: &str,
        scheduler: &mut Scheduler,
    ) -> SigSpec {
        let subject_width = subject.width();
        let all_ones = !mask.contains('0');
        let masked = if all_ones {
            subject.clone()
        } else {
            let mask_const = SigSpec::Const(Const { bits: mask.to_string() });
            scheduler.binary_cell("$and", subject.clone(), subject_width, mask_const, subject_width, subject_width)
        };
        let required_const = SigSpec::Const(Const { bits: required.to_string() });
        scheduler.binary_cell("$eq", masked, subject_width, required_const, subject_width, 1)
    }

    /// Append the statements lowering a latched `Driver::If` into the
    /// process body computing `$next$<reg>`: a nested `switch` per
    /// clause, with the else branch (or the hold default) in the
    /// default case.  The nesting mirrors the Verilog backend's
    /// right-associative `if` chain.
    fn append_latched_driver_when(
        &self,
        package: PackageId,
        driver_if: &DriverIf,
        typ: &Type,
        path: &str,
        next_name: &str,
        scheduler: &mut Scheduler,
        body: &mut Vec<ProcStmt>,
    ) {
        // Build the nested switches from the last clause backwards: each
        // clause's default case holds the next clause's switch (or the
        // else arm's statements).  An absent else arm leaves the
        // default case empty: the next-value temp keeps the hold
        // assignment, so the register holds, like the Verilog
        // backend's empty default arm.
        let mut acc_else: Option<Vec<ProcStmt>> = match &driver_if.else_clause {
            Some(else_driver) => Some(self.latched_driver_stmts(package, else_driver, typ, path, next_name, scheduler)),
            None => None,
        };

        for (cond_loc, sub_driver) in driver_if.clauses.iter().rev() {
            let cond_parsing = self.db.get_parsing(cond_loc.package());
            let cond_node = cond_parsing.ast_node(cond_loc.ast_node_id());
            let cond_type = self.node_type(package, &cond_node).unwrap_or(Type::Bit);
            let cond_sig = self.convert_expr(package, cond_node, &cond_type, scheduler);
            let then_stmts = self.latched_driver_stmts(package, sub_driver, typ, path, next_name, scheduler);
            let switch = ProcStmt::Switch(
                fit_to_width(cond_sig, 1),
                vec![
                    Case {
                        pattern: Some(SigSpec::Const(Const::value(1, 1))),
                        body: then_stmts,
                    },
                    Case {
                        pattern: None,
                        body: acc_else.take().unwrap_or_default(),
                    },
                ],
            );
            acc_else = Some(vec![switch]);
        }
        body.extend(acc_else.unwrap_or_default());
    }

    /// Append the statements lowering a latched `Driver::Match` into
    /// the process body: a `switch` on the subject with one case per
    /// arm (pattern bits as `z` wildcards, like `casez`), the else arm
    /// (or hold) as the default case.  First match wins, like Verilog.
    fn append_latched_driver_match(
        &self,
        package: PackageId,
        driver_match: &DriverMatch,
        typ: &Type,
        path: &str,
        next_name: &str,
        scheduler: &mut Scheduler,
        body: &mut Vec<ProcStmt>,
    ) {
        let db = self.db;
        let subject_parsing = db.get_parsing(driver_match.subject.package());
        let subject_node = subject_parsing.ast_node(driver_match.subject.ast_node_id());
        let subject_typ = self.node_type(package, &subject_node).unwrap();
        let subject_sig = self.convert_expr(package, subject_node, &subject_typ, scheduler);
        let subject_sig = fit_to_width(subject_sig, type_width(&subject_typ, db));

        let mut cases: Vec<Case> = vec![];
        for (pat_loc, sub_driver) in &driver_match.arms {
            let pat_parsing = db.get_parsing(pat_loc.package());
            let pat_node = pat_parsing.ast_node(pat_loc.ast_node_id());
            let mut bound_keys: Vec<String> = vec![];
            let (mask, required) = self.build_pattern_bits(&pat_node, &subject_sig, &subject_typ, scheduler, &mut bound_keys);
            let arm_stmts = self.latched_driver_stmts(package, sub_driver, typ, path, next_name, scheduler);
            scheduler.remove_bound_keys(&bound_keys);
            cases.push(Case {
                pattern: Some(SigSpec::Const(Const { bits: pattern_to_case_bits(&mask, &required) })),
                body: arm_stmts,
            });
        }

        if let Some(else_driver) = &driver_match.else_clause {
            let else_stmts = self.latched_driver_stmts(package, else_driver, typ, path, next_name, scheduler);
            cases.push(Case { pattern: None, body: else_stmts });
        }

        // No else clause: no default case — the switch leaves the
        // next-value temp untouched and the register holds, matching
        // the Verilog backend's empty default arm.
        if !cases.is_empty() {
            body.push(ProcStmt::Switch(subject_sig, cases));
        }
    }

    /// The process-body statements for one latched driver leaf.
    fn latched_driver_stmts(
        &self,
        package: PackageId,
        driver: &Driver,
        typ: &Type,
        path: &str,
        next_name: &str,
        scheduler: &mut Scheduler,
    ) -> Vec<ProcStmt> {
        let width = type_width(typ, self.db);
        match driver {
            Driver::Expr(_, loc) => {
                let parsing = self.db.get_parsing(loc.package());
                let expr_node = parsing.ast_node(loc.ast_node_id());
                let expr = self.convert_expr(package, expr_node, typ, scheduler);
                vec![ProcStmt::Assign(
                    SigSpec::Slice(next_name.to_string(), 0, width),
                    fit_to_width(expr, width),
                )]
            }
            Driver::Bidirectional(_) => unreachable!("Bidirectional drivers are emitted directly, not via latched_driver_stmts"),
            // A memory write: handled by the memory-write pass, never
            // reaches here.
            Driver::Write { .. } => unreachable!("memory write drivers are emitted by the memory-write pass, not latched_driver_stmts"),
            // No assignment here: inside a clocked process, assigning
            // nothing means the register holds its value.
            Driver::Absent => vec![],
            Driver::If(driver_if) => {
                let mut body = vec![];
                self.append_latched_driver_when(package, driver_if, typ, path, next_name, scheduler, &mut body);
                body
            }
            Driver::Match(driver_match) => {
                let mut body = vec![];
                self.append_latched_driver_match(package, driver_match, typ, path, next_name, scheduler, &mut body);
                body
            }
        }
    }

    // -----------------------------------------------------------------------
    // Expression conversion: every operation becomes a cell with a
    // fresh private temp-wire output; only references, constants,
    // slices, and concatenations are sigspecs directly.
    // -----------------------------------------------------------------------

    /// The memory a reference/tap node resolves to, when it is one:
    /// its name, word width, and depth.
    fn memory_info_of(&self, _package: PackageId, node: &AstNode) -> Option<(String, Width, u32)> {
        let typing = self.typing_for(node);
        let Tag::ReferentResolution(Referent::Component(component_id)) = typing.tag(node.location()) else {
            return None;
        };
        let element_analysis = self.db.get_element_analysis(typing.item().id());
        let component = element_analysis.component(component_id)?;
        if component.component_kind() != ComponentKind::Memory {
            return None;
        }
        let name = element_analysis.path_string(component_id).to_str_lossy().into_owned();
        let typ = component.typ().cloned().map(|t| self.mono_substitute(t))?;
        let word_width = type_width(&typ, self.db);
        let depth = component.depth()?;
        Some((name, word_width, depth))
    }

    /// A combinational memory read: a `$memrd` cell with no clock
    /// (asynchronous read, like the Verilog backend's `mem[addr]`).
    fn memrd_cell(
        &self,
        scheduler: &mut Scheduler,
        mem_name: &str,
        word_width: Width,
        abits: Width,
        addr: SigSpec,
    ) -> SigSpec {
        // `$memrd` reads through its DATA port (not Y, like the
        // arithmetic cells), so the output temp wire is wired by hand.
        let out_name = scheduler.fresh_temp_name("memrd", word_width);
        let cell = Cell::new("$memrd", format!("$cell${out_name}"))
            .param("ABITS", Param::Int(abits as i64))
            .param("CLK_ENABLE", Param::Int(0))
            .param("CLK_POLARITY", Param::Int(0))
            .param("MEMID", Param::Str(format!("\\{mem_name}")))
            .param("TRANSPARENT", Param::Int(0))
            .param("WIDTH", Param::Int(word_width as i64))
            .connect("ADDR", fit_to_width(addr, abits))
            .connect("CLK", SigSpec::Const(Const::xs(1)))
            .connect("EN", SigSpec::Const(Const::xs(1)))
            .connect("DATA", SigSpec::Slice(out_name.clone(), 0, word_width));
        scheduler.cells.push(cell);
        SigSpec::Slice(out_name, 0, word_width)
    }

    fn convert_expr(
        &self,
        package: PackageId,
        node: AstNode,
        typ: &Type,
        scheduler: &mut Scheduler,
    ) -> SigSpec {
        let typing = self.typing_for(&node);
        match node.payload() {
            AstNodePayload::ExprTap => {
                let path_node = node.child(0);
                let path_typing = self.typing_for(&path_node);
                let referent = path_typing.tag(path_node.location());
                match referent {
                    Tag::ReferentResolution(Referent::Component(component_id)) => {
                        let element_analysis = self.db.get_element_analysis(path_typing.item().id());
                        let name = element_analysis
                            .path_string(component_id)
                            .to_str_lossy()
                            .into_owned();
                        SigSpec::Slice(name, 0, self.node_width(package, &node))
                    }
                    _ => unreachable!("tap operand must resolve to a component"),
                }
            }
            AstNodePayload::ExprReference => {
                let path = node.parsing.string(node.path().unwrap()).to_str_lossy().into_owned();
                let mut path_str = path.clone();
                if path_str.starts_with("it.") || path_str == "it" {
                    let mut current_id = node.id();
                    while let Some(parent_id) = node.parsing.ast_node(current_id).parent {
                        let parent = node.parsing.ast_node(parent_id);
                        let mut resolved_name = None;
                        if let AstNodePayload::Submodule(module) = parent.payload() {
                            resolved_name = Some(node.parsing.string(module.name.text).to_str_lossy().into_owned());
                        } else if let AstNodePayload::Component(component) = parent.payload() {
                            resolved_name = Some(node.parsing.string(component.name.text).to_str_lossy().into_owned());
                        } else if let AstNodePayload::Socket(socket) = parent.payload() {
                            resolved_name = Some(node.parsing.string(socket.name).to_str_lossy().into_owned());
                        }

                        if let Some(name) = resolved_name {
                            if path_str.starts_with("it.") {
                                path_str = format!("{}.{}", name, &path_str[3..]);
                            } else {
                                path_str = name;
                            }
                            break;
                        }
                        current_id = parent_id;
                    }
                }
                // Check whether this reference is bound by a pattern
                // variable substitution or a `let` binding: it
                // beta-reduces to the binding's expression, which
                // carries its own annotations (via its expr root).
                // When both are in scope, the lexically innermost
                // binding wins: a `let` inside the match arm shadows
                // the pattern variable, while a pattern binding
                // shadows `let`s from outside the match.
                let binding = node.path().and_then(|name_interned| {
                    let name = node.parsing.string(name_interned);
                    crate::syntax::ast::resolve_binding(
                        &node,
                        name,
                        scheduler.subst_scope.get(&path_str).copied(),
                    )
                });
                match binding {
                    Some(crate::syntax::ast::NameBinding::Let(rhs)) => {
                        let rhs_typ = self
                            .db
                            .get_typeof(rhs.location())
                            .map(|t| self.mono_substitute(t))
                            .unwrap_or_else(|_| typ.clone());
                        return self.convert_expr(package, rhs, &rhs_typ, scheduler);
                    }
                    Some(crate::syntax::ast::NameBinding::Pattern) | None => {
                        if let Some(subst_sig) = scheduler.subst.get(&path_str) {
                            return subst_sig.clone();
                        }
                    }
                }
                SigSpec::Slice(path_str, 0, self.node_width(package, &node))
            }
            AstNodePayload::ExprBitLit(expr_bit_lit) => {
                SigSpec::Const(Const::value(expr_bit_lit.literal as WordValue, 1))
            }
            AstNodePayload::ExprWordLit(expr_word_lit) => {
                let literal = node.parsing.string(expr_word_lit.literal).to_str_lossy().into_owned();
                let (value, lit_width) = parse_word_literal(&literal);
                let width = lit_width
                    .unwrap_or_else(|| type_width(typ, self.db));
                SigSpec::Const(Const::value(value, width))
            }
            AstNodePayload::ExprBinOp(expr_bin_op) => {
                let lhs = node.child(0);
                let rhs = node.child(1);
                let lhs_type = self.node_type(package, &lhs).unwrap();
                let rhs_type = self.node_type(package, &rhs).unwrap();
                let lhs_sig = self.convert_expr(package, lhs, &lhs_type, scheduler);
                let rhs_sig = self.convert_expr(package, rhs, &rhs_type, scheduler);
                let width = self.node_width(package, &node);
                match expr_bin_op.op {
                    common::BinOp::AddCarry | common::BinOp::SubBorrow => {
                        // Arithmetic is self-truncating, so zero-extend
                        // both operands to the widened result width: the
                        // extra MSB of `{1'b0, a} op {1'b0, b}` is the
                        // carry/borrow-out.
                        let kind = match expr_bin_op.op {
                            common::BinOp::AddCarry => "$add",
                            _ => "$sub",
                        };
                        scheduler.binary_cell(
                            kind,
                            fit_to_width(lhs_sig, width),
                            width,
                            fit_to_width(rhs_sig, width),
                            width,
                            width,
                        )
                    }
                    _ => {
                        let kind = match expr_bin_op.op {
                            common::BinOp::Lt => "$lt",
                            common::BinOp::Lte => "$le",
                            common::BinOp::Gt => "$gt",
                            common::BinOp::Gte => "$ge",
                            common::BinOp::Eq => "$eq",
                            common::BinOp::Neq => "$ne",
                            common::BinOp::Add => "$add",
                            common::BinOp::Sub => "$sub",
                            common::BinOp::And | common::BinOp::LogicalAnd => "$and",
                            common::BinOp::Or | common::BinOp::LogicalOr => "$or",
                            common::BinOp::Xor | common::BinOp::LogicalXor => "$xor",
                            common::BinOp::AddCarry | common::BinOp::SubBorrow => {
                                unreachable!("carry/borrow ops are handled above")
                            }
                        };
                        // Comparisons produce a single bit; the rest
                        // produce the operand-context width.
                        let y_width = matches!(kind, "$lt" | "$le" | "$gt" | "$ge" | "$eq" | "$ne")
                            .then_some(1)
                            .unwrap_or(width);
                        scheduler.binary_cell(
                            kind,
                            lhs_sig,
                            type_width(&lhs_type, self.db),
                            rhs_sig,
                            type_width(&rhs_type, self.db),
                            y_width,
                        )
                    }
                }
            }
            AstNodePayload::ExprUnOp(expr_un_op) => {
                let child = node.child(0);
                let child_type = self.node_type(package, &child).unwrap();
                let child_sig = self.convert_expr(package, child, &child_type, scheduler);
                let child_width = type_width(&child_type, self.db);
                match expr_un_op.op {
                    common::UnOp::Neg => scheduler.unary_cell("$neg", child_sig, child_width, self.node_width(package, &node)),
                    common::UnOp::Inv => scheduler.unary_cell("$not", child_sig, child_width, self.node_width(package, &node)),
                    // Verilog `!` is a one-bit logical negation.
                    common::UnOp::Not => scheduler.unary_cell("$logic_not", child_sig, child_width, 1),
                }
            }
            AstNodePayload::If => {
                let children = node.children();
                self.convert_when_expr(package, &children, typ, scheduler)
            }
            AstNodePayload::ExprIndex(expr_index) => {
                let child = node.child(0);
                // A memory read lowers to a `$memrd` cell; a bit
                // select of a word lowers to a sigspec slice.
                if let Some((mem_name, word_width, depth)) = self.memory_info_of(package, &child) {
                    let abits = memory_abits(depth);
                    return self.memrd_cell(
                        scheduler,
                        &mem_name,
                        word_width,
                        abits,
                        SigSpec::Const(Const::value(expr_index.index as WordValue, abits)),
                    );
                }
                let child_type = self.node_type(package, &child).unwrap();
                let subject = self.convert_expr(package, child, &child_type, scheduler);
                slice_sig(&subject, u32::from(expr_index.index), 1)
            }
            AstNodePayload::ExprIndexDyn => {
                let subject = node.child(0);
                let index_expr = node.child(1);
                if let Some((mem_name, word_width, _depth)) = self.memory_info_of(package, &subject) {
                    let index_type = self.node_type(package, &index_expr).unwrap();
                    let addr = self.convert_expr(package, index_expr, &index_type, scheduler);
                    // The address width is the index expression's own
                    // width (the type system guarantees it covers the
                    // memory's depth).
                    let abits = addr.width().max(1);
                    return self.memrd_cell(scheduler, &mem_name, word_width, abits, addr);
                }
                let subject_type = self.node_type(package, &subject).unwrap();
                let index_type = self.node_type(package, &index_expr).unwrap();
                let subject_sig = self.convert_expr(package, subject, &subject_type, scheduler);
                let index_sig = self.convert_expr(package, index_expr, &index_type, scheduler);
                let subject_width = subject_sig.width();
                let index_width = index_sig.width();
                // A dynamic bit select: `$shiftx` shifts the subject
                // right by the index with zero fill, taking the
                // selected bit (0 when the index is out of range).
                scheduler.binary_cell(
                    "$shiftx",
                    subject_sig,
                    subject_width,
                    index_sig,
                    index_width,
                    1,
                )
            }
            AstNodePayload::ExprIndexRange(expr_index_range) => {
                let child = node.child(0);
                let child_type = self.node_type(package, &child).unwrap();
                let subject = self.convert_expr(package, child, &child_type, scheduler);
                // Exclusive on top: x[hi..lo] is bits hi-1 down to lo.
                let lo = expr_index_range.index_lo;
                let width = expr_index_range.index_hi - lo;
                slice_sig(&subject, u32::from(lo), width)
            }
            AstNodePayload::ExprAs | AstNodePayload::ExprParen => {
                let inner = self.convert_expr(package, node.child(0), typ, scheduler);
                fit_to_width(inner, self.node_width(package, &node))
            }
            AstNodePayload::ExprHole => {
                let width = self.node_or_expected_width(package, &node, typ);
                SigSpec::Const(Const::xs(width))
            }
            AstNodePayload::ExprDontcare => {
                let width = self.node_or_expected_width(package, &node, typ);
                SigSpec::Const(Const::xs(width))
            }
            AstNodePayload::ExprCtor(_ctor) => {
                self.convert_ctor_expr(package, node, typ, &typing, scheduler)
            }
            AstNodePayload::ExprEnumerant(_enumerant) => {
                self.convert_enumerant_expr(&node, &typing, typ)
            }
            AstNodePayload::ExprFn => {
                let tag = typing.tag(node.location());
                let arg = node.child(1);
                match tag {
                    crate::types::typing::Tag::SymbolResolution(_symbol_id) => todo!(),
                    crate::types::typing::Tag::PrimitiveResolution(primitive) => {
                        match primitive {
                            Primitive::Any => {
                                let arg_type = self.node_type(package, &arg).unwrap();
                                let arg_sig = self.convert_expr(package, arg, &arg_type, scheduler);
                                let arg_width = arg_sig.width();
                                scheduler.unary_cell("$reduce_or", arg_sig, arg_width, 1)
                            }
                            Primitive::All => {
                                let arg_type = self.node_type(package, &arg).unwrap();
                                let arg_sig = self.convert_expr(package, arg, &arg_type, scheduler);
                                let arg_width = arg_sig.width();
                                scheduler.unary_cell("$reduce_and", arg_sig, arg_width, 1)
                            }
                            Primitive::Cast => {
                                let arg_type = self.node_type(package, &arg).unwrap();
                                let arg_sig = self.convert_expr(package, arg, &arg_type, scheduler);
                                fit_to_width(arg_sig, self.node_or_expected_width(package, &node, typ))
                            }
                            Primitive::TryCast => self.convert_trycast(package, node, typ, scheduler),
                            Primitive::Zext => self.convert_zext(package, node, typ, scheduler),
                            Primitive::Sext => self.convert_sext(package, node, typ, scheduler),
                            Primitive::AsClock => self.convert_asclock(package, node, scheduler),
                            Primitive::Trunc => self.convert_trunc(package, node, typ, scheduler),
                            Primitive::Word => {
                                let children = node.children();
                                let mut exprs = Vec::new();
                                for i in 0..children.len() - 1 {
                                    let child = node.child(1 + i as u16);
                                    let child_type = self.node_type(package, &child).unwrap();
                                    exprs.push(self.convert_expr(package, child, &child_type, scheduler));
                                }
                                SigSpec::Concat(exprs)
                            }
                            Primitive::Mux => {
                                // mux(cond, a, b) -> $mux
                                let cond_node = node.child(1);
                                let a_node = node.child(2);
                                let b_node = node.child(3);
                                let cond_type = self.node_type(package, &cond_node).unwrap();
                                let a_type = self.node_type(package, &a_node).unwrap();
                                let b_type = self.node_type(package, &b_node).unwrap();
                                let cond_sig = self.convert_expr(package, cond_node, &cond_type, scheduler);
                                let a_sig = self.convert_expr(package, a_node, &a_type, scheduler);
                                let b_sig = self.convert_expr(package, b_node, &b_type, scheduler);
                                self.mux_cell(cond_sig, a_sig, b_sig, self.node_width(package, &node), scheduler)
                            }
                        }
                    }
                    crate::types::typing::Tag::ReferentResolution(_) => unreachable!(),
                    crate::types::typing::Tag::None => unreachable!(),
                }
            }
            AstNodePayload::Match => {
                self.convert_match_expr(package, node, typ, scheduler)
            }
            AstNodePayload::ExprStruct => {
                // Get the struct type to determine field order
                let Type::Usual(typedef_symbol_id, type_args) = typ else {
                    panic!("ExprStruct must have a struct type, got {:?}", typ);
                };

                // Get the struct fields in their definition order
                let struct_fields = self.db.get_struct_fields(*typedef_symbol_id);

                // Build a map from field name to expression value
                use std::collections::HashMap;
                use bstr::ByteSlice;
                let mut field_sigs: HashMap<String, SigSpec> = HashMap::new();
                let parsing = self.db.get_parsing(package);

                for assign_node in node.children() {
                    let AstNodePayload::Assign(assign) = assign_node.payload() else {
                        continue;
                    };
                    let field_name = parsing.string(assign.name).to_str_lossy().into_owned();
                    let expr_node = assign_node.child(0);

                    // Get the field type to convert the expression correctly,
                    // substituting the struct def's generic parameters with the
                    // type arguments of this instantiation.
                    let field_type = struct_fields.iter()
                        .find(|f| f.name.to_str_lossy() == field_name)
                        .and_then(|f| f.typ.clone())
                        .map(|typ| crate::types::substitute::substitute(&typ, type_args))
                        .unwrap_or_else(|| Type::Word(8)); // fallback

                    let field_sig = self.convert_expr(package, expr_node, &field_type, scheduler);
                    field_sigs.insert(field_name, field_sig);
                }

                // Pack fields so the FIRST field occupies the LOW bits and the
                // LAST field the high bits, matching `ExprField`'s bit-offset
                // arithmetic.  A concatenation `{e0, e1, ...}` places `e0` in
                // the MSBs, so the fields are emitted in REVERSE definition
                // order: `{last, ..., second, first}` puts `first` in the LSBs.
                let mut packed_exprs = vec![];
                for field in struct_fields.iter().rev() {
                    let field_name = field.name.to_str_lossy().into_owned();
                    if let Some(field_sig) = field_sigs.get(&field_name) {
                        packed_exprs.push(field_sig.clone());
                    } else {
                        // Field not provided - this should have been caught by type checking
                        // Use a zero value as fallback
                        let field_width = field.typ.as_ref()
                            .map(|t| type_width(t, self.db))
                            .unwrap_or(0);
                        packed_exprs.push(SigSpec::Const(Const::zeros(field_width)));
                    }
                }

                SigSpec::Concat(packed_exprs)
            }
            AstNodePayload::ExprField(field) => {
                // Field projection: extract a field from a packed struct
                let subject_node = node.child(0);
                let subject_typ = typing.type_of_node(subject_node.id())
                    .map(|t| self.mono_substitute(t.clone()))
                    .unwrap_or_else(|| Type::Word(8));

                let Type::Usual(typedef_symbol_id, type_args) = &subject_typ else {
                    panic!("ExprField subject must have a struct type, got {:?}", subject_typ);
                };

                // Get the struct fields to determine bit positions,
                // substituting the def's generic parameters with the
                // subject's type arguments before measuring widths.
                let struct_fields = self.db.get_struct_fields(*typedef_symbol_id);
                let parsing = self.db.get_parsing(package);
                let field_name = parsing.string(field.field);

                // Fields are packed: first field in lower bits, last field in higher bits
                use bstr::ByteSlice;
                let mut bit_offset: Width = 0;
                let mut field_width: Width = 0;
                let mut found = false;

                for struct_field in &struct_fields {
                    let current_field_width = struct_field.typ.as_ref()
                        .map(|t| type_width(&crate::types::substitute::substitute(t, type_args), self.db))
                        .unwrap_or(0);

                    if struct_field.name == field_name {
                        field_width = current_field_width;
                        found = true;
                        break;
                    }

                    bit_offset += current_field_width;
                }

                if !found {
                    panic!("Field {} not found in struct", field_name.to_str_lossy());
                }

                let subject_sig = self.convert_expr(package, subject_node, &subject_typ, scheduler);

                if field_width == 0 {
                    // Zero-width field (shouldn't happen in practice)
                    SigSpec::Const(Const::zeros(0))
                } else if bit_offset == 0 && field_width == type_width(&subject_typ, self.db) {
                    // Field is the entire struct (only field)
                    subject_sig
                } else {
                    slice_sig(&subject_sig, bit_offset as u32, field_width)
                }
            }
            AstNodePayload::Let => {
                // An expression-position `let` evaluates to its body: the
                // bindings are pure, so every reference to a bound name
                // beta-reduces to the binding's RHS (handled when the
                // reference nodes themselves are converted), and the `let`
                // node itself contributes nothing but its body's value.
                let body = node.let_body().expect("expression-position `let` without a body");
                if matches!(body.payload(), AstNodePayload::ArmBlock) {
                    panic!("statement-form `let` (ArmBlock body) cannot appear in expression position");
                }
                let body_type = self.node_type(package, &body).unwrap_or_else(|| typ.clone());
                self.convert_expr(package, body, &body_type, scheduler)
            }
            _ => panic!("unsupported expr in conversion: {}", node.summary()),
        }
    }

    /// Convert a `match` expression into a `$pmux`: one masked
    /// comparison per arm, the arm values as the data inputs, and the
    /// else arm (or an `x` default) as `A`.
    fn convert_match_expr(
        &self,
        package: PackageId,
        node: AstNode,
        typ: &Type,
        scheduler: &mut Scheduler,
    ) -> SigSpec {
        let children = node.children();
        let subject = children[0].clone();
        let subject_typ = self.node_type(package, &subject).unwrap();
        let subject_sig = self.convert_expr(package, subject, &subject_typ, scheduler);
        let subject_width = type_width(&subject_typ, self.db);
        let subject_sig = fit_to_width(subject_sig, subject_width);
        let result_width = type_width(typ, self.db);

        let mut arms: Vec<(String, String, SigSpec)> = vec![];
        let mut else_sig: Option<SigSpec> = None;
        let mut idx = 1;
        while idx < children.len() {
            let (pat, body) = if children[idx].is_pat() {
                let pat = children[idx].clone();
                let body = children[idx + 1].clone();
                idx += 2;
                (Some(pat), body)
            } else {
                let body = children[idx].clone();
                idx += 1;
                (None, body)
            };

            let mut bound_keys: Vec<String> = vec![];
            let (mask, required) = match pat.as_ref().map(|p| p.payload()) {
                None => {
                    // The else arm: its body is the pmux default.
                    else_sig = Some(self.convert_expr(package, body, typ, scheduler));
                    continue;
                }
                Some(AstNodePayload::PatEnumerant(_)) => {
                    let pat = pat.unwrap();
                    self.build_enumerant_pattern_bits(&pat, &subject_typ)
                }
                Some(AstNodePayload::PatCtor(_)) => {
                    let pat = pat.unwrap();
                    self.build_ctor_pattern_bits(&pat, &subject_sig, &subject_typ, scheduler, &mut bound_keys)
                }
                Some(AstNodePayload::PatWordLit(pat_word_lit)) => {
                    let pat = pat.unwrap();
                    let literal = pat.parsing.string(pat_word_lit.literal).to_str_lossy().into_owned();
                    let (value, _lit_width) = parse_word_literal(&literal);
                    let width = type_width(&subject_typ, self.db);
                    ("1".repeat(width as usize), format!("{:0>width$b}", value, width = width as usize))
                }
                Some(AstNodePayload::PatBitLit(pat_bit_lit)) => {
                    ("1".to_string(), if pat_bit_lit.literal { "1".to_string() } else { "0".to_string() })
                }
                Some(AstNodePayload::PatIdent(_) | AstNodePayload::PatDontcare) => {
                    let pat = pat.unwrap();
                    self.build_pattern_bits(&pat, &subject_sig, &subject_typ, scheduler, &mut bound_keys)
                }
                _ => unreachable!("expected pattern node"),
            };
            // Convert body with pattern-variable substitutions in scope
            let body_sig = self.convert_expr(package, body, typ, scheduler);
            // Remove pattern-variable substitutions
            scheduler.remove_bound_keys(&bound_keys);
            arms.push((mask, required, body_sig));
        }

        let default = else_sig
            .map(|sig| fit_to_width(sig, result_width))
            .unwrap_or_else(|| SigSpec::Const(Const::xs(result_width)));
        self.assemble_pmux(&subject_sig, subject_width, arms, default, result_width, scheduler)
    }

    fn convert_when_expr(
        &self,
        package: PackageId,
        children: &[AstNode],
        typ: &Type,
        scheduler: &mut Scheduler,
    ) -> SigSpec {
        // Children are encoded by the parser as flat sequences:
        //   when arm  => 2 children (guard, body)
        //   else arm  => 1 child  (body)
        // Build a right-associative `$mux` chain.
        let mut clauses: Vec<(SigSpec, SigSpec)> = vec![];
        let mut else_sig: Option<SigSpec> = None;

        let mut idx = 0;
        while idx + 1 < children.len() {
            let guard = &children[idx];
            let body = &children[idx + 1];
            let guard_type = self.node_type(package, guard).unwrap();
            let guard_sig = self.convert_expr(package, guard.clone(), &guard_type, scheduler);
            let body_sig = self.convert_when_arm_body(package, body, typ, scheduler);
            clauses.push((guard_sig, body_sig));
            idx += 2;
        }

        // If one child remains, it is the else arm body.
        if let Some(remainder) = children.get(idx) {
            else_sig = Some(self.convert_when_arm_body(package, remainder, typ, scheduler));
        }

        // When there is no else arm, emit x-bits (consistent with
        // the absent-driver default).
        let result = else_sig
            .map(|sig| fit_to_width(sig, type_width(typ, self.db)))
            .unwrap_or_else(|| SigSpec::Const(Const::xs(type_width(typ, self.db))));
        clauses.into_iter().rev().fold(result, |acc, (guard_sig, body_sig)| {
            self.mux_cell(guard_sig, body_sig, acc, type_width(typ, self.db), scheduler)
        })
    }

    fn convert_when_arm_body(
        &self,
        package: PackageId,
        body: &AstNode,
        typ: &Type,
        scheduler: &mut Scheduler,
    ) -> SigSpec {
        if matches!(body.payload(), AstNodePayload::ModDefStmtBlock) {
            // Extract single expr from block
            let block_children = body.children();
            if block_children.len() == 1 && block_children[0].is_expr() {
                self.convert_expr(package, block_children[0].clone(), typ, scheduler)
            } else {
                panic!("if arm body block with multiple statements in expr context")
            }
        } else if matches!(body.payload(), AstNodePayload::If) {
            self.convert_when_expr(package, &body.children(), typ, scheduler)
        } else if matches!(body.payload(), AstNodePayload::Match) {
            let body_type = self.node_type(package, body).unwrap();
            self.convert_expr(package, body.clone(), &body_type, scheduler)
        } else if body.is_expr() {
            self.convert_expr(package, body.clone(), typ, scheduler)
        } else {
            panic!("unexpected if arm body: {:?}", body.payload())
        }
    }

    fn convert_zext(&self, package: PackageId, node: AstNode, typ: &Type, scheduler: &mut Scheduler) -> SigSpec {
        // child(0) is function name, child(1) is the argument
        let inner = node.child(1);
        let inner_type = self.node_type(package, &inner).unwrap();
        let target_width = self.node_or_expected_width(package, &node, typ);
        let source_width = self.node_width(package, &inner);
        let extend_by = target_width.checked_sub(source_width)
            .unwrap_or_else(|| panic!("cannot zext from {source_width} to {target_width}"));
        let inner_sig = self.convert_expr(package, inner, &inner_type, scheduler);
        if extend_by == 0 {
            return inner_sig;
        }
        SigSpec::Concat(vec![
            SigSpec::Const(Const::zeros(extend_by)),
            inner_sig,
        ])
    }

    fn convert_trunc(&self, package: PackageId, node: AstNode, typ: &Type, scheduler: &mut Scheduler) -> SigSpec {
        // child(0) is function name, child(1) is the argument
        let inner = node.child(1);
        let inner_type = self.node_type(package, &inner).unwrap();
        let target_width = self.node_or_expected_width(package, &node, typ);
        let source_width = self.node_width(package, &inner);
        let inner_sig = self.convert_expr(package, inner, &inner_type, scheduler);
        if source_width == target_width {
            return inner_sig;
        }
        // Truncate: take the lower `target_width` bits of the source.
        slice_sig(&inner_sig, 0, target_width)
    }

    fn convert_sext(&self, package: PackageId, node: AstNode, typ: &Type, scheduler: &mut Scheduler) -> SigSpec {
        // child(0) is function name, child(1) is the argument
        let inner = node.child(1);
        let inner_type = self.node_type(package, &inner).unwrap();
        let target_width = self.node_or_expected_width(package, &node, typ);
        let source_width = self.node_width(package, &inner);
        let extend_by = target_width.checked_sub(source_width)
            .unwrap_or_else(|| panic!("cannot sext from {source_width} to {target_width}"));
        let inner_sig = self.convert_expr(package, inner.clone(), &inner_type, scheduler);
        if extend_by == 0 {
            return inner_sig;
        }
        let fill = if source_width == 1 {
            inner_sig.clone()
        } else {
            slice_sig(&inner_sig, source_width as u32 - 1, 1)
        };
        SigSpec::Concat(vec![
            SigSpec::Concat(std::iter::repeat(fill).take(extend_by as usize).collect()),
            inner_sig,
        ])
    }

    fn convert_asclock(&self, package: PackageId, node: AstNode, scheduler: &mut Scheduler) -> SigSpec {
        let inner = node.child(1);
        let inner_type = self.node_type(package, &inner).unwrap();
        self.convert_expr(package, inner, &inner_type, scheduler)
    }

    /// Convert a `trycast(v)` expression into its packed value.
    ///
    /// The node's type is `Valid[E]` for an enum type `E` as wide as
    /// the subject word.  Validity is the disjunction over the
    /// enumerants of `E`: each enumerant requires its tag bits — and
    /// any padding above its payload — to match the canonical
    /// encoding, while its payload bits are don't-cares.  The result
    /// is `@Valid(v)` (the `Valid` tag above the subject bits) when
    /// valid, and the canonical `@Invalid()` encoding otherwise.
    fn convert_trycast(
        &self,
        package: PackageId,
        node: AstNode,
        typ: &Type,
        scheduler: &mut Scheduler,
    ) -> SigSpec {
        let Type::Usual(valid_sym, valid_args) = typ else {
            unreachable!("trycast expression must have a Usual (Valid[E]) type, got {typ:?}")
        };
        let Type::Usual(elem_sym, elem_args) = &valid_args[0] else {
            unreachable!("trycast element type must be a Usual (enum) type")
        };
        let layout = tagged_layout(self.db, *valid_sym, valid_args);
        let elem_layout = tagged_layout(self.db, *elem_sym, elem_args);
        let elem_width = elem_layout.tag_width + elem_layout.max_payload;
        let total = layout.tag_width + layout.max_payload;

        let subject = node.child(1);
        let subject_typ = self.node_type(package, &subject).unwrap();
        let v = self.convert_expr(package, subject, &subject_typ, scheduler);
        let v = fit_to_width(v, elem_width);

        // Validity of the subject word as an inhabitant of the element
        // enum: one comparison per enumerant, (v & mask) == required,
        // where the mask keeps the enumerant's tag bits and the
        // padding above its payload (within the enum's own width), and
        // required is the enumerant's tag value (payload bits
        // don't-care, padding must be zero).
        let mut terms = Vec::new();
        for (_slot_sym, tag_value, arg_widths) in &elem_layout.slots {
            let payload_width: Width = arg_widths.iter().sum();
            // LSB-first mask chars, then reversed to MSB-first.
            let mut mask_chars = vec!['0'; elem_width as usize];
            for bit in 0..elem_layout.tag_width as usize {
                mask_chars[bit] = '1';
            }
            for bit in (elem_layout.tag_width + payload_width) as usize..elem_width as usize {
                mask_chars[bit] = '1';
            }
            // required: the tag value where the mask is 1, else 0.
            let mut required_chars = vec!['0'; elem_width as usize];
            for (bit, mask_char) in mask_chars.iter().enumerate() {
                if *mask_char == '1' {
                    required_chars[bit] = if (tag_value >> bit) & 1 == 1 { '1' } else { '0' };
                }
            }
            let mask: String = mask_chars.into_iter().rev().collect();
            let required: String = required_chars.into_iter().rev().collect();
            terms.push(self.masked_compare(&v, &mask, &required, scheduler));
        }

        let valid = match terms.len() {
            0 => SigSpec::Const(Const::zeros(1)),
            _ => {
                let mut iter = terms.into_iter();
                let mut acc = iter.next().unwrap();
                for term in iter {
                    acc = scheduler.binary_cell("$or", acc, 1, term, 1, 1);
                }
                acc
            }
        };

        // Result: `@Valid(v)` when the subject decodes, the canonical
        // `@Invalid()` encoding otherwise.  Tag at the LSB, payload
        // (the subject bits, or zeros) above.
        let Some((valid_tag, _)) = layout
            .slots
            .iter()
            .find(|(_, _, arg_widths)| !arg_widths.is_empty())
            .map(|(_, tag, _)| (*tag, ()))
        else {
            panic!("trycast result type has no payload enumerant: {typ:?}");
        };
        let Some((invalid_tag, _)) = layout
            .slots
            .iter()
            .find(|(_, _, arg_widths)| arg_widths.is_empty())
            .map(|(_, tag, _)| (*tag, ()))
        else {
            panic!("trycast result type has no payload-less enumerant: {typ:?}");
        };
        let mut then_exprs = vec![v];
        then_exprs.push(SigSpec::Const(Const::value(valid_tag, layout.tag_width)));
        let mut else_exprs = Vec::new();
        // BACKENDS-DIVERGE (mirrors the Verilog backend): the invalid
        // encoding zero-pads its payload even though ctor values pad
        // with PADDING_FILL ones.
        if layout.max_payload > 0 {
            else_exprs.push(SigSpec::Const(Const::zeros(layout.max_payload)));
        }
        else_exprs.push(SigSpec::Const(Const::value(invalid_tag, layout.tag_width)));

        self.mux_cell(
            valid,
            SigSpec::Concat(then_exprs),
            SigSpec::Concat(else_exprs),
            total,
            scheduler,
        )
    }

    /// Convert a constructor expression (`@Name(args)`) of a union ctor
    /// or an enum payload enumerant into its packed value.
    ///
    /// Layout (LSB→MSB): tag | argN | ... | arg0 | padding.
    fn convert_ctor_expr(
        &self,
        package: PackageId,
        node: AstNode,
        typ: &Type,
        typing: &Arc<Typing>,
        scheduler: &mut Scheduler,
    ) -> SigSpec {
        let Type::Usual(typedef_sym, args) = typ else {
            unreachable!("ctor expression must have a typedef type, got {typ:?}")
        };
        let ctor_symbol_id = typing.tag(node.location()).symbol_id().unwrap();
        let layout = tagged_layout(self.db, *typedef_sym, args);
        let (tag_value, arg_widths) = layout.slot(ctor_symbol_id);

        let tag_sig = SigSpec::Const(Const::value(tag_value, layout.tag_width));

        if layout.max_payload == 0 {
            // No payload at all: just return the tag word.
            return tag_sig;
        }

        // Build the full value: {padding, arg0, ..., argN, tag}
        // This ensures the tag is always at consistent LSB bit positions
        // regardless of which ctor variant is used, enabling matching.
        let this_sig = self.db.get_ctor_signature(ctor_symbol_id);
        let arguments = node.children();
        let this_payload_width: Width = arg_widths.iter().sum();
        let padding_width = layout.max_payload - this_payload_width;

        let mut exprs = vec![];
        if padding_width > 0 {
            exprs.push(padding_expr(padding_width));
        }
        // Arguments in order (first arg at higher bits than last arg),
        // substituting the def's generic parameters with the type args.
        for (arg, (_param_name, param_typ)) in arguments.iter().zip(this_sig.parameters.iter()) {
            let param_typ = crate::types::substitute::substitute(param_typ, args);
            exprs.push(self.convert_expr(package, arg.clone(), &param_typ, scheduler));
        }
        // Tag at LSB (least significant, rightmost in concat)
        exprs.push(tag_sig);

        SigSpec::Concat(exprs)
    }

    /// Convert an enumerant expression (`#Name`) into its packed
    /// value: for enums whose enumerants carry payloads, the payload
    /// bits are filled with padding (mirroring `@Name(...)`);
    /// otherwise the value is the bare tag word.
    fn convert_enumerant_expr(
        &self,
        node: &AstNode,
        typing: &Arc<Typing>,
        typ: &Type,
    ) -> SigSpec {
        let Type::Usual(typedef_sym, args) = typ else {
            unreachable!("{:?} type is {:?}", node.region(), typ)
        };
        let enumerant_symbol_id = typing.tag(node.location()).symbol_id().unwrap();
        let layout = tagged_layout(self.db, *typedef_sym, args);
        let (value, _) = layout.slot(enumerant_symbol_id);

        if layout.max_payload > 0 {
            SigSpec::Concat(vec![
                padding_expr(layout.max_payload),
                SigSpec::Const(Const::value(value, layout.tag_width)),
            ])
        } else {
            let width: Width = type_width(typ, self.db);
            SigSpec::Const(Const::value(value, width))
        }
    }

    // -----------------------------------------------------------------------
    // Pattern encoding: the same bit encodings as the Verilog
    // backend, as (mask, required) MSB-first bit strings over the
    // match subject.  `?` positions are don't-cares (wildcards in
    // `casez`, mask-0 bits in a `$pmux` select).
    // -----------------------------------------------------------------------

    /// Encode a pattern AST node into `(mask, required)` strings over
    /// the subject, registering any bound variables into
    /// `scheduler.subst` and recording their keys in `bound_keys`.
    fn build_pattern_bits(
        &self,
        pat_node: &AstNode,
        subject_sig: &SigSpec,
        subject_typ: &Type,
        scheduler: &mut Scheduler,
        bound_keys: &mut Vec<String>,
    ) -> (String, String) {
        match pat_node.payload() {
            AstNodePayload::PatEnumerant(_) => {
                self.build_enumerant_pattern_bits(pat_node, subject_typ)
            }
            AstNodePayload::PatCtor(_) => {
                self.build_ctor_pattern_bits(pat_node, subject_sig, subject_typ, scheduler, bound_keys)
            }
            AstNodePayload::PatWordLit(pat_word_lit) => {
                let literal = pat_node.parsing.string(pat_word_lit.literal).to_str_lossy().into_owned();
                let (value, _lit_width) = parse_word_literal(&literal);
                let width = type_width(subject_typ, self.db);
                ("1".repeat(width as usize), format!("{:0>width$b}", value, width = width as usize))
            }
            AstNodePayload::PatBitLit(pat_bit_lit) => {
                ("1".to_string(), if pat_bit_lit.literal { "1".to_string() } else { "0".to_string() })
            }
            AstNodePayload::PatIdent(pat_ident) => {
                // Ident patterns match everything and bind the entire subject to the variable.
                let var_name = pat_node.parsing.string(pat_ident.name).to_str_lossy().into_owned();
                scheduler.subst.insert(var_name.clone(), subject_sig.clone());
                if let Some(scope) = pat_node.parent() {
                    scheduler.subst_scope.insert(var_name.clone(), scope.id());
                }
                bound_keys.push(var_name);
                let width = type_width(subject_typ, self.db);
                ("0".repeat(width as usize), "0".repeat(width as usize))
            }
            AstNodePayload::PatDontcare => {
                // Dontcare patterns match everything without binding.
                let width = type_width(subject_typ, self.db);
                ("0".repeat(width as usize), "0".repeat(width as usize))
            }
            _ => unreachable!("expected pattern node"),
        }
    }

    /// Encode a `@Name(...)` ctor (or payload enumerant) pattern into
    /// `(mask, required)` strings.
    ///
    /// Layout (LSB→MSB): tag | argN | ... | arg0 | padding.  Nested
    /// ctor / enumerant patterns are encoded recursively: each nested
    /// tag contributes exact bits at its position within the subject,
    /// and every bound variable (at any nesting depth) is registered
    /// as a bit-slice of the subject.
    fn build_ctor_pattern_bits(
        &self,
        pat_node: &AstNode,
        subject_sig: &SigSpec,
        subject_typ: &Type,
        scheduler: &mut Scheduler,
        bound_keys: &mut Vec<String>,
    ) -> (String, String) {
        let Type::Usual(typedef_sym, args) = subject_typ else {
            unreachable!("ctor pattern subject must be a typedef type, got {subject_typ:?}")
        };
        let layout = tagged_layout(self.db, *typedef_sym, args);
        let total_width = layout.tag_width + layout.max_payload;
        // LSB-first pattern bits, one per subject bit; '?' = don't-care.
        let mut pattern_bits = vec!['?'; total_width as usize];
        let scope = pat_node.parent().map(|p| p.id());
        self.encode_pattern_bits(
            pat_node,
            subject_sig,
            subject_typ,
            0,
            &mut pattern_bits,
            scheduler,
            bound_keys,
            scope,
        );
        let pattern: String = pattern_bits.into_iter().rev().collect();
        let mask: String = pattern.chars().map(|c| if c == '?' { '0' } else { '1' }).collect();
        let required: String = pattern.chars().map(|c| if c == '?' { '0' } else { c }).collect();
        (mask, required)
    }

    /// Recursively encode `pat_node` into `pattern_bits` (LSB-first,
    /// one entry per bit of the top-level subject, '?' = don't-care),
    /// registering every bound variable (at any nesting depth) into
    /// `scheduler.subst` as a bit-slice of `subject_sig`.
    ///
    /// `base` is the bit offset of this sub-pattern's subject within
    /// the top-level subject.  `scope` is the AST node owning the
    /// top-level pattern (the match node), used for shadowing
    /// resolution of bound variables.
    #[allow(clippy::too_many_arguments)]
    fn encode_pattern_bits(
        &self,
        pat_node: &AstNode,
        subject_sig: &SigSpec,
        subject_typ: &Type,
        base: u16,
        pattern_bits: &mut Vec<char>,
        scheduler: &mut Scheduler,
        bound_keys: &mut Vec<String>,
        scope: Option<AstNodeId>,
    ) {
        let width = type_width(subject_typ, self.db);
        // Place the exact bits of `value` (zero-extended to `bit_width`)
        // into the pattern at [base, base + bit_width).
        let place_bits = |value: WordValue, bit_width: usize, pattern_bits: &mut [char]| {
            let bits = format!("{:0>width$b}", value, width = bit_width);
            for (i, c) in bits.chars().rev().enumerate() {
                pattern_bits[base as usize + i] = c;
            }
        };
        let mut bind_var = |var_name: String, lo: u16, var_width: u16, scheduler: &mut Scheduler| {
            let expr = slice_sig(subject_sig, lo as u32, var_width);
            scheduler.subst.insert(var_name.clone(), expr);
            if let Some(scope) = scope {
                scheduler.subst_scope.insert(var_name.clone(), scope);
            }
            bound_keys.push(var_name);
        };
        match pat_node.payload() {
            AstNodePayload::PatIdent(pat_ident) => {
                // Ident patterns match everything and bind the entire
                // sub-subject to the variable.
                let var_name = pat_node.parsing().string(pat_ident.name).to_str_lossy().into_owned();
                bind_var(var_name, base, width, scheduler);
            }
            AstNodePayload::PatDontcare => {}
            AstNodePayload::PatWordLit(pat_word_lit) => {
                let literal = pat_node.parsing().string(pat_word_lit.literal).to_str_lossy().into_owned();
                let (value, _lit_width) = parse_word_literal(&literal);
                place_bits(value, width as usize, pattern_bits);
            }
            AstNodePayload::PatBitLit(pat_bit_lit) => {
                pattern_bits[base as usize] = if pat_bit_lit.literal { '1' } else { '0' };
            }
            AstNodePayload::PatEnumerant(pat_enumerant) => {
                let Type::Usual(typedef_sym, args) = subject_typ else {
                    unreachable!("enumerant pattern subject must be a typedef type, got {subject_typ:?}")
                };
                let symboltable = self.db.get_symboltable();
                let enumerant_name = pat_node.parsing().string(pat_enumerant.name);
                let enumerant_sym = symboltable
                    .slot(*typedef_sym, enumerant_name)
                    .unwrap_or_else(|| panic!("unknown enumerant name {enumerant_name} in pattern"));
                let layout = tagged_layout(self.db, *typedef_sym, args);
                let (tag_value, _) = layout.slot(enumerant_sym.id());
                place_bits(tag_value, layout.tag_width as usize, pattern_bits);
            }
            AstNodePayload::PatCtor(pat_ctor) => {
                let Type::Usual(typedef_sym, args) = subject_typ else {
                    unreachable!("ctor pattern subject must be a typedef type, got {subject_typ:?}")
                };
                let symboltable = self.db.get_symboltable();
                let ctor_name = pat_node.parsing().string(pat_ctor.name);
                let ctor_slot = symboltable
                    .slot(*typedef_sym, ctor_name)
                    .unwrap_or_else(|| panic!("unknown ctor name {ctor_name} in pattern"));
                let layout = tagged_layout(self.db, *typedef_sym, args);
                let (tag_value, arg_widths) = layout.slot(ctor_slot.id());
                place_bits(tag_value, layout.tag_width as usize, pattern_bits);
                // Compute arg bit ranges relative to `base`:
                // tag at [base, base + tag_width), then args last-to-first.
                let mut bit_ranges = vec![(0u16, 0u16); arg_widths.len()];
                let mut current_lo = layout.tag_width;
                for j in (0..arg_widths.len()).rev() {
                    let w = arg_widths[j];
                    bit_ranges[j] = (current_lo, current_lo + w.saturating_sub(1));
                    current_lo += w;
                }
                let sig = self.db.get_ctor_signature(ctor_slot.id());
                for (j, (child, (_param_name, param_typ))) in
                    pat_node.children().iter().zip(sig.parameters.iter()).enumerate()
                {
                    let arg_typ = substitute(param_typ, args);
                    let (rel_lo, _rel_hi) = bit_ranges[j];
                    self.encode_pattern_bits(
                        child,
                        subject_sig,
                        &arg_typ,
                        base + rel_lo,
                        pattern_bits,
                        scheduler,
                        bound_keys,
                        scope,
                    );
                }
            }
            _ => unreachable!("expected pattern node"),
        }
    }

    /// Encode a `#Name` enumerant pattern into `(mask, required)`
    /// strings.
    ///
    /// For enums whose enumerants carry payloads, the payload bits are
    /// matched as wildcards above the tag, mirroring how the ctor
    /// value is packed.
    fn build_enumerant_pattern_bits(
        &self,
        pat_node: &AstNode,
        subject_typ: &Type,
    ) -> (String, String) {
        let Type::Usual(typedef_sym, args) = subject_typ else {
            unreachable!("enumerant pattern subject must be an enum type, got {subject_typ:?}")
        };
        let symboltable = self.db.get_symboltable();
        let AstNodePayload::PatEnumerant(pat_enumerant) = pat_node.payload() else {
            unreachable!("expected PatEnumerant node")
        };
        let enumerant_name = pat_node.parsing().string(pat_enumerant.name);
        let enumerant_sym = symboltable
            .slot(*typedef_sym, enumerant_name)
            .unwrap_or_else(|| panic!("unknown enumerant name {enumerant_name} in pattern"));
        let layout = tagged_layout(self.db, *typedef_sym, args);
        let (value, _) = layout.slot(enumerant_sym.id());

        if layout.max_payload > 0 {
            let tag_bin = format!("{:0>width$b}", value, width = layout.tag_width as usize);
            let wildcards = "?".repeat(layout.max_payload as usize);
            // MSB-first: wildcards (the payload) above, tag at the LSB.
            let pattern = format!("{wildcards}{tag_bin}");
            let mask: String = pattern.chars().map(|c| if c == '?' { '0' } else { '1' }).collect();
            let required: String = pattern.chars().map(|c| if c == '?' { '0' } else { c }).collect();
            (mask, required)
        } else {
            let width = type_width(subject_typ, self.db);
            let required = format!("{:0>width$b}", value, width = width as usize);
            ("1".repeat(width as usize), required)
        }
    }

    fn typing_for(&self, node: &AstNode) -> Arc<Typing> {
        let exprroot = self.db.get_exprroot_for(node.location());
        self.db.get_typing(exprroot)
    }

    /// Substitute the current mono instantiation's type arguments into
    /// `typ`.  A no-op outside a generic def's instantiation (mono
    /// types substitute to themselves).
    fn mono_substitute(&self, typ: Type) -> Type {
        if self.mono_env.is_empty() {
            typ
        } else {
            substitute(&typ, &self.mono_env)
        }
    }

    fn node_type(&self, package: PackageId, node: &AstNode) -> Option<Type> {
        let typ = self.db.get_typeof(Location::new(package, node.id())).ok();
        typ.map(|t| self.mono_substitute(t))
    }

    fn node_width(&self, package: PackageId, node: &AstNode) -> Width {
        self.node_type(package, node).map(|t| type_width(&t, self.db)).unwrap_or(0)
    }

    fn node_or_expected_width(&self, package: PackageId, node: &AstNode, expected: &Type) -> Width {
        self.node_type(package, node)
            .map(|t| type_width(&t, self.db))
            .unwrap_or_else(|| type_width(expected, self.db))
    }

    /// Conjoin one-bit sigspecs, skipping `None`s; `None` when every
    /// part is absent.
    fn and_all(&self, parts: &[Option<SigSpec>], scheduler: &mut Scheduler) -> Option<SigSpec> {
        let defined: Vec<SigSpec> = parts.iter().flatten().cloned().collect();
        match defined.len() {
            0 => None,
            1 => Some(defined.into_iter().next().unwrap()),
            _ => {
                let mut iter = defined.into_iter();
                let mut acc = iter.next().unwrap();
                for part in iter {
                    acc = scheduler.binary_cell("$and", acc, 1, part, 1, 1);
                }
                Some(acc)
            }
        }
    }

    /// The one-bit negation of a one-bit sigspec.
    fn not_sig(&self, sig: SigSpec, scheduler: &mut Scheduler) -> SigSpec {
        scheduler.unary_cell("$not", fit_to_width(sig, 1), 1, 1)
    }
}

// ---------------------------------------------------------------------------
// SigSpec helpers
// ---------------------------------------------------------------------------

/// Fit `sig` to exactly `target` bits: zero-extend when narrower,
/// truncate the low bits when wider.  RTLIL has no implicit context
/// sizing, so every assignment and cell input is fitted explicitly.
fn fit_to_width(sig: SigSpec, target: Width) -> SigSpec {
    let width = sig.width();
    if target == width {
        sig
    } else if target > width {
        if width == 0 {
            SigSpec::Const(Const::zeros(target))
        } else {
            SigSpec::Concat(vec![SigSpec::Const(Const::zeros(target - width)), sig])
        }
    } else {
        slice_sig(&sig, 0, target)
    }
}

/// Bits `[lo, lo + width)` of `sig`, digging through wire slices,
/// constants, and concatenations.
fn slice_sig(sig: &SigSpec, lo: u32, width: Width) -> SigSpec {
    if width == 0 {
        return SigSpec::Concat(vec![]);
    }
    match sig {
        SigSpec::Const(constant) => {
            let len = constant.bits.len();
            let start = len - lo as usize - width as usize;
            SigSpec::Const(Const {
                bits: constant.bits[start..start + width as usize].to_string(),
            })
        }
        SigSpec::Slice(name, offset, _) => SigSpec::Slice(name.clone(), offset + lo, width),
        SigSpec::Concat(items) => {
            // Items are MSB-first; walk from the LSB end.
            let mut pieces = vec![];
            let mut skip = lo;
            let mut remaining = width;
            for item in items.iter().rev() {
                if remaining == 0 {
                    break;
                }
                let item_width = u32::from(item.width());
                if skip >= item_width {
                    skip -= item_width;
                    continue;
                }
                let take = (item_width - skip).min(u32::from(remaining)) as Width;
                pieces.push(slice_sig(item, skip, take));
                remaining -= take;
                skip = 0;
            }
            pieces.reverse();
            if pieces.len() == 1 {
                pieces.pop().unwrap()
            } else {
                SigSpec::Concat(pieces)
            }
        }
    }
}

/// Evaluate a sigspec to a constant, when every bit is known at
/// compile time (used for register `init` values).
fn const_of_sig(sig: &SigSpec) -> Option<Const> {
    match sig {
        SigSpec::Const(constant) => Some(constant.clone()),
        SigSpec::Slice(..) => None,
        SigSpec::Concat(items) => {
            let mut bits = String::new();
            for item in items {
                bits.push_str(&const_of_sig(item)?.bits);
            }
            Some(Const { bits })
        }
    }
}

/// Zero-extend or truncate a constant to `width` bits.
fn fit_const(constant: Const, width: Width) -> Const {
    let current = constant.width();
    if current == width {
        constant
    } else if current < width {
        let mut bits = "0".repeat((width - current) as usize);
        bits.push_str(&constant.bits);
        Const { bits }
    } else {
        Const {
            bits: constant.bits[(current - width) as usize..].to_string(),
        }
    }
}

/// Set the `init` attribute of the named wire (a register's power-up
/// value).
fn set_wire_init(module: &mut Module, name: &str, constant: Const) {
    for wire in module.wires.iter_mut() {
        if wire.name == name {
            wire.init = Some(constant);
            return;
        }
    }
}

/// The address width of a memory of `depth` words: enough bits to
/// index the last word, at least one.
fn memory_abits(depth: u32) -> Width {
    if depth <= 1 {
        return 1;
    }
    let mut bits: Width = 0;
    let mut rest = depth - 1;
    while rest > 0 {
        bits += 1;
        rest >>= 1;
    }
    bits.max(1)
}

/// The expression filling `width` bits of unused payload above a ctor's
/// arguments.  `PADDING_FILL` controls the value: "x" (don't-care),
/// "z" (high-impedance), "0" (zeros), "1" (ones).
fn padding_expr(width: Width) -> SigSpec {
    match PADDING_FILL {
        "x" => SigSpec::Const(Const::xs(width)),
        "z" => SigSpec::Const(Const::zs(width)),
        "0" => SigSpec::Const(Const::zeros(width)),
        "1" => SigSpec::Const(Const::fill('1', width)),
        _ => unreachable!("PADDING_FILL must be one of: \"x\", \"z\", \"0\", \"1\""),
    }
}

/// The RTLIL case constant for a (mask, required) pattern: exact bits
/// where the mask is 1, `-` wildcards elsewhere.  (RTLIL case
/// wildcards are `-`, not `z`: a `z` bit in a `$eq` comparison is an
/// unknown value, not a don't-care, and Yosys' `proc` lowers case
/// patterns through `$eq`.)
fn pattern_to_case_bits(mask: &str, required: &str) -> String {
    mask.chars()
        .zip(required.chars())
        .map(|(m, r)| if m == '1' { r } else { '-' })
        .collect()
}

fn qualified_module_name(package_name: &str, module_name: &str) -> String {
    format!("{package_name}::{module_name}")
}

/// The `Generics` declaration of a mod def item node, if it declares
/// one.
fn item_generics<'p>(item_ast: &'p AstNode<'p>) -> Option<AstNode<'p>> {
    crate::types::typedef::generics_decl_of(item_ast)
}

/// The generic parameter list of the item owning `symbol`: empty when
/// the item is not generic.
fn target_params(db: &Db, symbol: &Symbol) -> Vec<crate::types::typedef::TypeParam> {
    let location = symbol.location();
    let parsing = db.get_parsing(location.package());
    let node = parsing.ast_node(location.ast_node_id());
    match crate::types::typedef::generics_decl_of(&node) {
        Some(decl) => crate::types::typedef::parse_generics_decl(&decl),
        None => Vec::new(),
    }
}

/// Whether the item owning `symbol` declares generic parameters.
fn target_is_generic(db: &Db, symbol: &Symbol) -> bool {
    !target_params(db, symbol).is_empty()
}

/// Resolve the target def of a socket or submodule instantiation node
/// and its type arguments, as written.  The component analysis has
/// already kind-checked the arguments (conversion only runs on checked
/// designs); returns `None` if the target or arguments do not resolve.
fn instantiation_target(db: &Db, stmt: &AstNode<'_>) -> Option<(Symbol, Vec<Type>)> {
    let ofness_node = stmt
        .children()
        .iter()
        .find(|c| matches!(c.payload(), AstNodePayload::Ofness(_)))?
        .clone();
    let AstNodePayload::Ofness(ofness) = ofness_node.payload() else {
        return None;
    };
    let parsing = db.get_parsing(stmt.package());
    let packages = db.get_packages();
    let target_package = match ofness.package {
        Some(pkg) => packages.id(parsing.string(pkg)),
        None => Some(stmt.package()),
    };
    let name = parsing.string(ofness.name);
    let symboltable = db.get_symboltable();
    let symbol = target_package
        .and_then(|pkg| symboltable.resolve_item(name, pkg))?
        .clone();
    let args = instance_args_of(db, stmt, &symbol)?;
    Some((symbol, args))
}

/// Resolve the type arguments written on an instantiation node against
/// the target def's parameter list.  Returns the arguments *as
/// written*: inside a generic def they may mention that def's
/// parameters (`Param`), to be composed by the caller.
fn instance_args_of(db: &Db, stmt: &AstNode<'_>, def_symbol: &Symbol) -> Option<Vec<Type>> {
    let args_node = stmt
        .children()
        .iter()
        .find(|c| matches!(c.payload(), AstNodePayload::GenericsParams(_)))
        .cloned();
    let params = target_params(db, def_symbol);
    let arg_nodes: Vec<AstNode<'_>> = match &args_node {
        Some(node) => node.children(),
        None => vec![],
    };
    if arg_nodes.len() != params.len() {
        return None;
    }
    let type_index = db.get_type_index();
    let mut args: Vec<Type> = Vec::with_capacity(arg_nodes.len());
    for arg in &arg_nodes {
        match arg.payload() {
            AstNodePayload::Type(_) => {
                args.push(type_index.type_at(arg.location())?.clone());
            }
            AstNodePayload::GenericsNat(nat) => {
                let spelling = arg.parsing().string(nat.value).to_str_lossy().into_owned();
                args.push(Type::Word(spelling.parse().ok()?));
            }
            _ => return None,
        }
    }
    Some(args)
}

/// The RTLIL name of a mono module: the def's qualified module path,
/// a `#`, then a hash of the type arguments (`top::Reg#bde2499a`) —
/// the same scheme as the Verilog backend, unescaped (RTLIL
/// identifiers need no escaping).
fn mono_module_name(module_path: &str, args: &[Type]) -> String {
    let mut hasher = std::collections::hash_map::DefaultHasher::new();
    args.hash(&mut hasher);
    let hash = (hasher.finish() & 0xFFFF_FFFF) as u32;
    format!("{module_path}#{hash:08x}")
}

/// The `@cell("...")` annotation on a mod def, if any. Only meaningful
/// for ext mods, whose instantiations must use the toolchain's native
/// cell name (e.g. `SB_RAM40_4K`) for yosys to recognize the primitive.
fn cell_annotation(db: &Db, package: PackageId, item_ast: &AstNode<'_>) -> Option<String> {
    let AstNodePayload::ModDef(moddef) = item_ast.payload() else {
        return None;
    };
    if !moddef.is_ext {
        return None;
    }
    let parsing = db.get_parsing(package);
    use crate::syntax::ast::AnnotationValue;
    item_ast
        .annotation_values(&parsing, "cell")
        .into_iter()
        .next()
        .map(|value| match value {
            AnnotationValue::Str(s) => s,
            AnnotationValue::Nat(n) => n.to_string().into(),
            AnnotationValue::Bool(b) => b.to_string().into(),
        })
        .map(|s| s.to_str_lossy().into_owned())
}

/// Tag+payload packing info for a union or enum type instantiation:
/// the width of the tag, the widest payload across all ctors /
/// enumerants, and per-slot tag values and argument widths.
struct TaggedLayout {
    tag_width: Width,
    max_payload: Width,
    /// `(slot_symbol_id, tag_value, arg_widths)` in slot order.
    slots: Vec<(SymbolId, WordValue, Vec<Width>)>,
}

impl TaggedLayout {
    fn slot(&self, symbol_id: SymbolId) -> (WordValue, &[Width]) {
        for (slot_id, tag_value, arg_widths) in &self.slots {
            if *slot_id == symbol_id {
                return (*tag_value, arg_widths);
            }
        }
        panic!("slot {symbol_id:?} not found in layout");
    }
}

/// Compute the `TaggedLayout` of the union or enum instantiation
/// `Type::Usual(sym, args)`, substituting generic members with `args`.
///
/// Unions use a one-hot tag (bit `i` per ctor `i`); enums use their
/// enumerant values as tags, at the enum's declared (tag) width.
fn tagged_layout(db: &Db, sym: SymbolId, args: &[Type]) -> TaggedLayout {
    let symboltable = db.get_symboltable();
    let typedef = db.get_typedef(sym);
    let slot_symbols: Vec<SymbolId> = symboltable
        .slots(sym)
        .iter()
        .map(|slot| slot.id())
        .collect();

    let tag_width: Width = match typedef.kind {
        TypeScheme::UnionDef => slot_symbols.len().try_into().unwrap(),
        TypeScheme::EnumDef => typedef.width.unwrap_or_else(|| {
            slot_symbols.len().try_into().unwrap()
        }),
        _ => panic!("tagged_layout on a non-tagged type"),
    };

    let mut slots = Vec::with_capacity(slot_symbols.len());
    for (index, slot_id) in slot_symbols.iter().enumerate() {
        let tag_value: WordValue = match typedef.kind {
            TypeScheme::UnionDef => 1u64 << index,
            _ => *typedef
                .enumerant_values
                .get(slot_id)
                .unwrap_or(&0),
        };
        let sig = db.get_ctor_signature(*slot_id);
        let arg_widths: Vec<Width> = sig
            .parameters
            .iter()
            .map(|(_name, typ)| type_width(&crate::types::substitute::substitute(typ, args), db))
            .collect();
        slots.push((*slot_id, tag_value, arg_widths));
    }

    let max_payload: Width = slots
        .iter()
        .map(|(_, _, arg_widths)| arg_widths.iter().sum::<Width>())
        .max()
        .unwrap_or(0);

    TaggedLayout { tag_width, max_payload, slots }
}

/// The bit width of the mono type `typ`, delegating to the shared
/// `types::width::type_width` (which recurses through `Usual`
/// argument lists and substitutes generic members before measuring).
fn type_width(typ: &Type, db: &Db) -> Width {
    let mut ctx = db;
    crate::types::width::type_width(&mut ctx, typ)
}

fn render_param_value(value: &AnnotationValue) -> Param {
    match value {
        AnnotationValue::Nat(n) => Param::Int(*n as i64),
        AnnotationValue::Str(s) => Param::Str(s.to_str_lossy().into_owned()),
        AnnotationValue::Bool(b) => Param::Const(Const::value(if *b { 1 } else { 0 }, 1)),
    }
}

fn render_ofness_path(ofness_node: AstNode, db: &Db, package: PackageId, symboltable: &SymbolTable) -> String {
    let AstNodePayload::Ofness(ofness) = ofness_node.payload() else {
        panic!("expected Ofness node");
    };
    let module_name = ofness_node.parsing.string(ofness.name).to_str_lossy();
    let module_package = match ofness.package {
        Some(pkg) => ofness_node.parsing.string(pkg).to_str_lossy().into_owned(),
        None => {
            // Resolve unqualified names through the symbol table, so that
            // builtin items (e.g. Sync in the "builtin" package) are found
            // even when no package prefix is written.
            if symboltable.builtin_names.contains(module_name.as_bytes()) {
                "builtin".to_string()
            } else {
                db.get_packages().name(package).to_str_lossy().into_owned()
            }
        }
    };
    format!("{module_package}::{module_name}")
}

/// Recursively collects the region strings of all `?` (hole) nodes within an expression.
fn collect_ast_holes(node: AstNode<'_>, db: &crate::db::Db) -> Vec<String> {
    let mut holes = vec![];
    match node.payload() {
        AstNodePayload::ExprHole => holes.push(node.region().display(db)),
        _ => {
            for child in node.children() {
                holes.extend(collect_ast_holes(child, db).into_iter());
            }
        }
    }
    holes
}

/// Walk `stmts` recursively and emit `connect`s for every `:=:`
/// bidirectional socket connection, including those nested inside
/// Submodule It-blocks.  `it_context` holds the resolved prefix for
/// `it.*` references (the submodule instance name, dotted for nested
/// contexts).
///
/// BACKENDS-DIVERGE: a net-to-net connection lowers to a single
/// `connect` alias (the two wires become one net), where the Verilog
/// backend emits a bidirectional `tran` element; and weak drive
/// strengths (the `#-` pull form) are dropped, since RTLIL has no
/// signal strengths.  Tristate *drivers* (`1'bz` mux arms) survive:
/// RTLIL constants carry `z` bits.
fn collect_bidirectional_connects<'a>(
    stmts: Vec<AstNode<'a>>,
    db: &Db,
    element_analysis: &ElementAnalysis,
    it_context: Option<&bstr::BStr>,
    module: &mut Module,
) {
    use crate::common::Flow;
    for stmt in stmts {
        match stmt.payload() {
            AstNodePayload::BidirectionalDriver => {
                let parsing = stmt.parsing;
                let lhs_node = stmt.child(0);
                let rhs_node = stmt.child(1);
                let Some(lhs_path) = lhs_node.path() else { continue };
                let Some(rhs_path) = rhs_node.path() else { continue };
                let lhs_str = resolve_it_path_to_owned(
                    parsing.string(lhs_path),
                    it_context,
                );
                let rhs_str = resolve_it_path_to_owned(
                    parsing.string(rhs_path),
                    it_context,
                );

                let lhs_prefix = format!("{}.", lhs_str.to_str_lossy());
                let rhs_prefix = format!("{}.", rhs_str.to_str_lossy());

                if let (Some(lhs_id), Some(rhs_id)) = (
                    element_analysis.resolve_dotted(lhs_str.as_bstr()),
                    element_analysis.resolve_dotted(rhs_str.as_bstr()),
                ) {
                    let is_net = |id: ElementId| {
                        element_analysis
                            .component(id)
                            .is_some_and(|element| element.component_kind().is_net())
                    };
                    if is_net(lhs_id) && is_net(rhs_id) {
                        // A bidirectional connection between two nets:
                        // one alias connects the two wires.
                        module.connects.push((
                            SigSpec::Slice(
                                element_analysis.path_string(lhs_id).to_str_lossy().into_owned(),
                                0,
                                element_analysis
                                    .component(lhs_id)
                                    .and_then(|element| element.typ())
                                    .map(|t| type_width(t, db))
                                    .unwrap_or(1),
                            ),
                            SigSpec::Slice(
                                element_analysis.path_string(rhs_id).to_str_lossy().into_owned(),
                                0,
                                element_analysis
                                    .component(rhs_id)
                                    .and_then(|element| element.typ())
                                    .map(|t| type_width(t, db))
                                    .unwrap_or(1),
                            ),
                        ));
                        continue;
                    }
                }

                for lhs_id in element_analysis.components() {
                    let lhs_full_path = element_analysis.path_string(lhs_id);
                    let lhs_path_str = lhs_full_path.to_str_lossy();
                    if !lhs_path_str.starts_with(&lhs_prefix) {
                        continue;
                    }
                    let suffix = &lhs_path_str[lhs_prefix.len()..];
                    let rhs_full_path_str = format!("{}{}", rhs_prefix, suffix);
                    let rhs_full_path = bstr::BString::from(rhs_full_path_str.as_bytes());
                    let Some(rhs_id) = element_analysis.resolve_dotted(rhs_full_path.as_bstr())
                    else {
                        continue;
                    };
                    let Some(lhs_component) = element_analysis.component(lhs_id) else { continue };
                    let Some(rhs_component) = element_analysis.component(rhs_id) else { continue };
                    let (target_path, source_path) =
                        match (lhs_component.flow(), rhs_component.flow()) {
                            (Flow::Source, Flow::Sink) => (
                                rhs_full_path.to_str_lossy().into_owned(),
                                lhs_full_path.to_str_lossy().into_owned(),
                            ),
                            (Flow::Sink, Flow::Source) => (
                                lhs_full_path.to_str_lossy().into_owned(),
                                rhs_full_path.to_str_lossy().into_owned(),
                            ),
                            _ => continue,
                        };
                    let width = lhs_component
                        .typ()
                        .map(|t| type_width(t, db))
                        .unwrap_or(1);
                    module.connects.push((
                        SigSpec::Slice(target_path, 0, width),
                        SigSpec::Slice(source_path, 0, width),
                    ));
                }
            }
            AstNodePayload::Submodule(submodule) => {
                // Recurse into the It-block body, using the submodule instance name
                // as the new `it` context so that nested `it.*` references resolve
                // to the correct wire prefix (e.g. `it.instr_mem` -> `cpu.instr_mem`).
                let name = stmt.parsing.string(submodule.name.text);
                let children = stmt.children();
                // A Submodule with a body has an Ofness child, an optional
                // Annotations child, and an It child.  Find the It-block by
                // payload rather than by fixed index so that the optional
                // Annotations child (added by the annotations feature) does
                // not shift the It-block out from under us.
                let it_block = children.iter()
                    .find(|c| matches!(c.payload(), AstNodePayload::It));
                if let Some(it_block) = it_block {
                    let block = &it_block.children()[0];
                    let name_bstr = if let Some(ctx) = it_context {
                        let mut new_name = bstr::BString::from(ctx);
                        new_name.push(b'.');
                        new_name.extend_from_slice(name);
                        new_name
                    } else {
                        bstr::BString::from(name)
                    };
                    collect_bidirectional_connects(
                        block.children(),
                        db,
                        element_analysis,
                        Some(name_bstr.as_bstr()),
                        module,
                    );
                }
            }
            _ => {}
        }
    }
}

// ---------------------------------------------------------------------------
// Backend
// ---------------------------------------------------------------------------

/// The RTLIL backend: converts the checked `Db` to RTLIL with
/// [`convert_db_to_rtlil`], then writes one `design.il` under
/// `builddir`.
pub struct RtlilBackend;

impl Backend for RtlilBackend {
    fn name(&self) -> &'static str {
        "rtlil"
    }

    fn emit(&self, db: &Db, builddir: &std::path::Path) -> Result<(), String> {
        let rtlil = convert_db_to_rtlil(db);
        rtlil
            .write_in_dir(builddir)
            .map_err(|error| format!("writing RTLIL: {error}"))
    }
}
