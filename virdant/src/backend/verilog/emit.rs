//! The Verilog pretty-printer: a `Writer` (indent-aware output),
//! the `write` methods for every AST type, the `write_in_dir`/
//! `write_to_stdout` entry points, and the `Normalizer` pass that
//! lifts sub-expressions into temp wires for iverilog
//! compatibility.

use std::io::Write;

use indexmap::IndexSet;

use crate::common::{PortDir, Radix, Strength, Width};

use super::ast::{
    Assign, Always, BinOp, Element, Expr, Initial, Memory, MemoryInit, Module, Port, PortKind,
    Reg, Submodule, Tran, UnOp, Verilog, VerilogFile, Wire,
};
use super::expr;
use super::macros::{verilog_write, verilog_writeln};
use super::names::valid_verilog_name;
use super::stmt;
use super::stmt::Stmt;

const DIR_WIDTH: usize = 6;
const KIND_WIDTH: usize = 4;
const WIDTH_WIDTH: usize = 10;

// `pub(super)`: the statement `write` methods in `stmt.rs` (and the
// macros they expand) share this writer.
pub(super) struct Writer<'f> {
    pub(super) file: &'f mut dyn Write,
    pub(super) indent: u16,
    pub(super) skip_indent: bool,
}

impl<'f> Writer<'f> {
    pub(super) fn new(file: &'f mut dyn Write) -> Writer<'f> {
        Writer {
            file,
            indent: 0,
            skip_indent: false,
        }
    }

    pub(super) fn indent(&mut self) {
        self.indent += 1;
    }

    pub(super) fn dedent(&mut self) {
        self.indent -= 1;
    }

    pub(super) fn skip_indent(&mut self) {
        // disabled later by a call to verilog_write
        self.skip_indent = true;
    }
}

impl Verilog {
    pub fn validate(&self) -> Result<(), ()> {
        // TODO check all verilog names are valid file paths
        // TODO check all verilog names are all unique
        for verilog_file in &self.files {
            verilog_file.validate()?;
        }
        Ok(())
    }

    pub fn write_in_dir(&self, dir: &std::path::Path) -> std::io::Result<()> {
        self.validate().unwrap();
        for verilog_file in &self.files {
            let filepath = dir.join(verilog_file.name.clone());
            let mut file = std::fs::File::create(filepath)?;
            let mut writer = Writer::new(&mut file);
            verilog_file.write_to_file(&mut writer)?;
        }
        Ok(())
    }

    pub fn write_to_stdout(&self) -> std::io::Result<()> {
        self.validate().unwrap();
        for verilog_file in &self.files {
            let stdout = &mut std::io::stdout();
            let mut writer = Writer::new(stdout);
            writeln!(writer.file, "// {}", &verilog_file.name)?;
            verilog_file.write_to_file(&mut writer)?;
        }
        Ok(())
    }
}

impl VerilogFile {
    pub fn validate(&self) -> Result<(), ()> {
        for module in &self.modules {
            module.validate()?;
        }
        Ok(())
    }

    fn write_to_file(&self, writer: &mut Writer) -> std::io::Result<()> {
        for module in &self.modules {
            if module.is_ext {
                continue;
            }
            module.write(writer)?;
        }
        Ok(())
    }
}

impl Module {
    pub fn validate(&self) -> Result<(), ()> {
        // TODO check all port names are unique
        // TODO check that all module names are unique
        for element in &self.elements {
            element.validate()?;
        }
        Ok(())
    }

    fn write(&self, writer: &mut Writer) -> std::io::Result<()> {
        let name = &self.name;
        if let Some(origin) = &self.origin {
            verilog_writeln!(writer, "// {origin}")?;
        }
        verilog_writeln!(writer, "module {name}(")?;
        writer.indent();
        for (i, port) in self.ports.iter().enumerate() {
            let is_last = i + 1 == self.ports.len();
            port.write(writer, is_last)?;
        }
        writer.dedent();
        verilog_writeln!(writer, ");")?;

        writer.indent();
        for element in &self.elements {
            element.write(writer)?;
        }
        writer.dedent();

        verilog_writeln!(writer, "endmodule")?;
        verilog_writeln!(writer)?;
        Ok(())
    }
}

impl Port {
    fn write(&self, f: &mut Writer, is_last: bool) -> std::io::Result<()> {
        let dir = match self.dir {
            PortDir::Input => "input",
            PortDir::Output => "output",
            PortDir::Bidir => "inout",
        };
        let kind = match self.kind {
            PortKind::Wire => "wire",
            PortKind::Reg => "reg",
        };
        let comma = if is_last { "" } else { "," };
        let width = display_width(self.width);
        let name = &self.name;
        verilog_writeln!(
            f,
            "{dir:<DIR_WIDTH$} {kind:<KIND_WIDTH$} {width:>WIDTH_WIDTH$}  {name}{comma}"
        )?;

        Ok(())
    }
}

impl Element {
    pub fn validate(&self) -> Result<(), ()> {
        // TODO check no names conflict with verilog keywords
        // TODO check no duplicate names
        Ok(())
    }

    fn write(&self, f: &mut Writer) -> std::io::Result<()> {
        match self {
            Element::Wire(wire) => wire.write(f),
            Element::Reg(reg) => reg.write(f),
            Element::Memory(memory) => memory.write(f),
            Element::Assign(assign) => assign.write(f),
            Element::Always(always) => always.write(f),
            Element::Initial(initial) => initial.write(f),
            Element::Submodule(submodule) => submodule.write(f),
            Element::Tran(tran) => tran.write(f),
        }
    }
}

impl Tran {
    fn write(&self, f: &mut Writer) -> std::io::Result<()> {
        let a = &self.a;
        let b = &self.b;
        if self.width <= 1 {
            verilog_writeln!(f, "tran ({a} , {b} );")?;
        } else {
            for i in 0..self.width {
                verilog_writeln!(f, "tran ({a}[{i}] , {b}[{i}] );")?;
            }
        }
        Ok(())
    }
}

impl Wire {
    fn write(&self, f: &mut Writer) -> std::io::Result<()> {
        let kind = "wire";
        let name = &self.name;
        let width = display_width(self.width);
        verilog_write!(f, "{kind:<KIND_WIDTH$} {width:>WIDTH_WIDTH$}  {name}")?;

        if let Some(expr) = &self.expr {
            f.skip_indent();
            verilog_write!(f, " = ")?;
            f.skip_indent();
            expr.write(f)?;
        }
        f.skip_indent();
        verilog_writeln!(f, ";")?;
        Ok(())
    }
}

impl Memory {
    fn write(&self, f: &mut Writer) -> std::io::Result<()> {
        let name = &self.name;
        let width = display_width(self.width);
        let last = self.depth - 1;
        // The mapping-intent attribute precedes the `reg` declaration,
        // on the declaration itself (not the module): the placement
        // Yosys's Verilog frontend reads it from.  The attribute name
        // and value are Yosys's spellings — `ram_style` (honored on
        // RAMs and ROMs alike) and `"logic"` for the flip-flop
        // mapping — not Virdant's `@memory_style`/`"ff"`.
        if let Some(style) = &self.memory_style {
            verilog_writeln!(f, "(* ram_style = \"{}\" *)", style.yosys_value())?;
        }
        // The array range renders in the zero column: the memory is a
        // declaration, not a driven signal.
        verilog_writeln!(f, "reg {width:>WIDTH_WIDTH$}  {name} [0:{last}];")?;
        if let Some(MemoryInit::Readmemh { file }) = &self.init {
            verilog_writeln!(f, "initial $readmemh(\"{file}\", {name});")?;
        }
        Ok(())
    }
}

impl Reg {
    fn write(&self, f: &mut Writer) -> std::io::Result<()> {
        let kind = "reg";
        let name = &self.name;
        let width = display_width(self.width);
        verilog_write!(f, "{kind:<KIND_WIDTH$} {width:>WIDTH_WIDTH$}  {name}")?;

        if let Some(expr) = &self.expr {
            f.skip_indent();
            verilog_write!(f, " = ")?;
            f.skip_indent();
            expr.write(f)?;
        }
        f.skip_indent();
        verilog_writeln!(f, ";")?;
        Ok(())
    }
}

fn display_width(width: Width) -> String {
    if width < 2 {
        String::new()
    } else {
        let top = width - 1;
        format!("[{top}:0]")
    }
}

impl Assign {
    fn write(&self, writer: &mut Writer) -> std::io::Result<()> {
        let name = &self.name;
        match self.strength {
            Strength::Strong => verilog_write!(writer, "assign {name} = ")?,
            Strength::Weak => verilog_write!(writer, "assign (weak1, weak0) {name} = ")?,
        }
        self.expr.write(writer)?;
        writeln!(writer.file, ";")?;
        Ok(())
    }
}

impl Always {
    fn write(&self, writer: &mut Writer) -> std::io::Result<()> {
        if let Some(clock) = &self.clock {
            verilog_write!(writer, "always @(posedge ")?;
            clock.write(writer)?;
            writer.skip_indent();
            verilog_writeln!(writer, ") begin")?;
        } else {
            verilog_writeln!(writer, "always @(*) begin")?;
        }
        writer.indent();
        for stmt in &self.stmts {
            stmt.write(writer)?;
        }
        writer.dedent();
        verilog_writeln!(writer, "end")?;
        Ok(())
    }
}

impl Initial {
    fn write(&self, writer: &mut Writer) -> std::io::Result<()> {
        verilog_writeln!(writer, "initial begin")?;
        writer.indent();
        for stmt in &self.stmts {
            stmt.write(writer)?;
        }
        writer.dedent();
        verilog_writeln!(writer, "end")?;
        Ok(())
    }
}

impl Submodule {
    fn write(&self, writer: &mut Writer) -> std::io::Result<()> {
        let submodule_name = &self.submodule_name;
        let name = &self.name;

        if self.parameters.is_empty() {
            if self.ports.is_empty() {
                verilog_writeln!(writer, "{submodule_name} {name}();")?;
                return Ok(());
            }
            verilog_writeln!(writer, "{submodule_name} {name}(")?;
            writer.indent();
            write_ports(writer, &self.ports, &self.name)?;
            writer.dedent();
            verilog_writeln!(writer, ");")?;
        } else {
            let param_width = self.parameters.iter().map(|(n, _)| n.len()).max().unwrap_or(0);
            verilog_writeln!(writer, "{submodule_name} #(")?;
            writer.indent();
            for (i, (param_name, param_value)) in self.parameters.iter().enumerate() {
                let comma = if i + 1 == self.parameters.len() { "" } else { "," };
                verilog_writeln!(writer, ".{param_name:<param_width$}({param_value}){comma}")?;
            }
            writer.dedent();
            if self.ports.is_empty() {
                verilog_writeln!(writer, ") {name}();")?;
            } else {
                verilog_writeln!(writer, ") {name}(")?;
                writer.indent();
                write_ports(writer, &self.ports, &self.name)?;
                writer.dedent();
                verilog_writeln!(writer, ");")?;
            }
        }
        Ok(())
    }
}

fn write_ports(writer: &mut Writer, ports: &[String], instance_name: &str) -> std::io::Result<()> {
    let port_width = ports.iter().map(|p| valid_verilog_name(p).len()).max().unwrap_or(0);
    for (i, port) in ports.iter().enumerate() {
        let comma = if i + 1 == ports.len() { "" } else { "," };
        let port_name = valid_verilog_name(port);
        let wire_name = valid_verilog_name(&format!("{instance_name}.{port}"));
        verilog_writeln!(writer, ".{port_name:<port_width$}({wire_name}){comma}")?;
    }
    Ok(())
}

// ---------------------------------------------------------------------------
// Normalization pass: lift Concat/Repeat sub-expressions into SSA temp wires
// so that the emitted Verilog is accepted by iverilog.
//
// Problematic patterns:
//   1. A `Repeat` appearing directly inside a `Concat` — the nested parens
//      confuse iverilog's parser.
//   2. A `Concat` or `Repeat` used as the subject of `Index` / `IndexRange` —
//      iverilog only permits bit-selects on plain identifiers.
//   3. Any non-`Reference` subject of `Index` / `IndexRange`, most notably a
//      slice whose subject is itself a slice (`x[hi..lo][hi2..lo2]`).  The
//      emitter would produce a chained part-select (`x[hi-1:lo][hi2-1:lo2]`),
//      which is not legal Verilog: iverilog rejects it at elaboration and
//      yosys silently mis-elaborates it to a different bit range.  Such
//      subjects are lifted into a temp wire so exactly one range-select is
//      applied to a plain identifier, preserving Virdant's slice semantics.
//
// Temp-wire names use the prefix `__vir_tmp_` followed by a counter.  The
// counter is incremented until an unused name is found, guaranteeing that
// generated names never shadow any user-defined identifier from the VirIR.
// ---------------------------------------------------------------------------

/// Returns the known bit-width of an expression, or `None` when it cannot be
/// determined without external type information.
pub(super) fn compute_expr_width(expr: &Expr) -> Option<Width> {
    match expr {
        Expr::BitLit(_) => Some(1),
        Expr::WordLit(w) => Some(w.width),
        Expr::Concat(c) if c.width > 0 => Some(c.width),
        Expr::Repeat(r) if r.width > 0 => Some(r.width),
        Expr::Index(_) => Some(1),
        Expr::BinOp(b) if b.width > 0 => Some(b.width),
        Expr::UnOp(u) if u.width > 0 => Some(u.width),
        Expr::If(i) if i.width > 0 => Some(i.width),
        Expr::IndexRange(r) => {
            // IndexRange bounds are always emitted as constant literals
            // (see `conversion.rs`), with `index_hi` already decremented to
            // the Verilog MSB.  The selected width is therefore
            // `index_hi - index_lo + 1`.
            match (const_index_value(&r.index_hi), const_index_value(&r.index_lo)) {
                (Some(hi), Some(lo)) if hi >= lo => Some((hi - lo + 1) as Width),
                _ => None,
            }
        }
        Expr::XLit(x) => Some(x.width),
        Expr::ZLit(z) => Some(z.width),
        _ => None,
    }
}

/// Extracts a constant integer from a Verilog IR index expression, or `None`
/// when the index is not a literal.
fn const_index_value(expr: &Expr) -> Option<u64> {
    match expr {
        Expr::WordLit(w) => Some(w.value),
        _ => None,
    }
}

struct Normalizer {
    used_names: IndexSet<String>,
    counter: usize,
    new_elements: Vec<Element>,
}

impl Normalizer {
    fn fresh_name(&mut self, hint: &str) -> String {
        loop {
            let name = format!("\\temp${hint}_{} ", self.counter);
            self.counter += 1;
            if !self.used_names.contains(&name) {
                self.used_names.insert(name.clone());
                return name;
            }
        }
    }

    /// Replace `expr` with a reference to a fresh temp wire, and record the
    /// wire declaration + continuous assignment for later insertion.
    fn extract_to_tmp(&mut self, expr: &mut Expr, width: Width, hint: &str) {
        let name = self.fresh_name(hint);
        let old = std::mem::replace(
            expr,
            Expr::Reference(expr::Reference { name: name.clone() }),
        );
        self.new_elements.push(Element::Wire(Wire { name: name.clone(), width, expr: None }));
        self.new_elements.push(Element::Assign(Assign { name, expr: old, strength: Strength::Strong }));
    }

    fn normalize_expr(&mut self, expr: &mut Expr) {
        match expr {
            Expr::BinOp(b) => {
                self.normalize_expr(b.lhs.as_mut());
                self.normalize_expr(b.rhs.as_mut());
            }
            Expr::UnOp(u) => {
                self.normalize_expr(u.expr.as_mut());
            }
            Expr::If(i) => {
                self.normalize_expr(i.cond.as_mut());
                self.normalize_expr(i.then_expr.as_mut());
                self.normalize_expr(i.else_expr.as_mut());
            }
            Expr::Concat(c) => {
                for child in c.exprs.iter_mut() {
                    self.normalize_expr(child);
                }
                // Extract any Repeat children so they aren't nested inside {}.
                for child in c.exprs.iter_mut() {
                    let width = if matches!(child, Expr::Repeat(_)) {
                        compute_expr_width(child)
                    } else {
                        None
                    };
                    if let Some(w) = width {
                        self.extract_to_tmp(child, w, "word");
                    }
                }
            }
            Expr::Repeat(r) => {
                self.normalize_expr(r.count.as_mut());
                for child in r.exprs.iter_mut() {
                    self.normalize_expr(child);
                }
            }
            Expr::Index(i) => {
                self.normalize_expr(i.subject.as_mut());
                self.normalize_expr(i.index.as_mut());
                // Only a plain identifier (Reference) is a valid bit-select
                // subject in iverilog.  Anything else — Concat, Repeat,
                // literals, or complex expressions — must be lifted into a wire.
                let subject_width = if !matches!(i.subject.as_ref(), Expr::Reference(_)) {
                    compute_expr_width(i.subject.as_ref())
                } else {
                    None
                };
                if let Some(w) = subject_width {
                    self.extract_to_tmp(i.subject.as_mut(), w, "index");
                }
            }
            Expr::IndexRange(i) => {
                self.normalize_expr(i.subject.as_mut());
                self.normalize_expr(i.index_hi.as_mut());
                self.normalize_expr(i.index_lo.as_mut());
                let subject_width = if !matches!(i.subject.as_ref(), Expr::Reference(_)) {
                    compute_expr_width(i.subject.as_ref())
                } else {
                    None
                };
                if let Some(w) = subject_width {
                    self.extract_to_tmp(i.subject.as_mut(), w, "indexrange");
                }
            }
            // Leaf nodes — nothing to do.
            Expr::Reference(_) | Expr::BitLit(_) | Expr::WordLit(_) | Expr::StrLit(_) | Expr::XLit(_) | Expr::ZLit(_) => {}
        }
    }

    fn normalize_stmt(&mut self, stmt: &mut Stmt) {
        match stmt {
            Stmt::AssignBlocking(a) => self.normalize_expr(&mut a.expr),
            // A memory write's word index is an rvalue in the emitted
            // statement, but it may itself be a chained/non-`Reference`
            // select (e.g. unpacking a tagged socket channel), which
            // iverilog rejects and yosys can mis-elaborate.  Normalize it
            // like any other expression.
            Stmt::AssignNonBlocking(a) => {
                if let Some(index) = a.index.as_mut() {
                    self.normalize_expr(index);
                }
                self.normalize_expr(&mut a.expr);
            }
            Stmt::Display(d) => {
                for e in d.exprs.iter_mut() {
                    self.normalize_expr(e);
                }
            }
            Stmt::Assert(a) => {
                for e in a.exprs.iter_mut() {
                    self.normalize_expr(e);
                }
            }
            Stmt::Case(c) => {
                self.normalize_expr(&mut c.subject);
                for item in c.items.iter_mut() {
                    for s in item.stmts.iter_mut() {
                        self.normalize_stmt(s);
                    }
                }
            }
            Stmt::CaseZ(c) => {
                self.normalize_expr(&mut c.subject);
                for item in c.items.iter_mut() {
                    for s in item.stmts.iter_mut() {
                        self.normalize_stmt(s);
                    }
                }
            }
            Stmt::If(if_stmt) => {
                self.normalize_expr(&mut if_stmt.cond);
                for s in if_stmt.stmts.iter_mut() {
                    self.normalize_stmt(s);
                }
                for s in if_stmt.else_stmts.iter_mut() {
                    self.normalize_stmt(s);
                }
            }
            Stmt::Fatal | Stmt::Finish => {}
        }
    }
}

impl Verilog {
    /// Normalize every module in every file in place.
    pub fn normalize(&mut self) {
        for file in self.files.iter_mut() {
            file.normalize();
        }
    }
}

impl VerilogFile {
    /// Normalize every module in this file in place.
    pub fn normalize(&mut self) {
        for module in self.modules.iter_mut() {
            module.normalize();
        }
    }
}

impl Module {
    /// Lift `Concat`/`Repeat` sub-expressions that cannot be used directly in
    /// certain Verilog contexts (as bit-select subjects or nested inside a
    /// concatenation) into fresh `wire` + `assign` SSA temporaries.
    pub fn normalize(&mut self) {
        // Seed the used-name set with every declared port, wire, and reg so
        // that generated names are guaranteed never to collide.
        let used_names: IndexSet<String> = self.ports.iter()
            .map(|p| p.name.clone())
            .chain(self.elements.iter().filter_map(|e| match e {
                Element::Wire(w) => Some(w.name.clone()),
                Element::Reg(r) => Some(r.name.clone()),
                Element::Memory(m) => Some(m.name.clone()),
                _ => None,
            }))
            .collect();

        let mut norm = Normalizer { used_names, counter: 0, new_elements: Vec::new() };

        for element in self.elements.iter_mut() {
            match element {
                Element::Assign(assign) => norm.normalize_expr(&mut assign.expr),
                Element::Always(always) => {
                    if let Some(clock) = always.clock.as_mut() {
                        norm.normalize_expr(clock);
                    }
                    for stmt in always.stmts.iter_mut() {
                        norm.normalize_stmt(stmt);
                    }
                }
                Element::Initial(initial) => {
                    for stmt in initial.stmts.iter_mut() {
                        norm.normalize_stmt(stmt);
                    }
                }
                Element::Memory(_) => {}
                Element::Wire(wire) => {
                    if let Some(expr) = wire.expr.as_mut() {
                        norm.normalize_expr(expr);
                    }
                }
                Element::Reg(reg) => {
                    if let Some(expr) = reg.expr.as_mut() {
                        norm.normalize_expr(expr);
                    }
                }
                Element::Submodule(_) => {}
                Element::Tran(_) => {}
            }
        }

        if !norm.new_elements.is_empty() {
            // Prepend the new wire declarations and assigns so they appear
            // before any element that references them.
            norm.new_elements.extend(std::mem::take(&mut self.elements));
            self.elements = norm.new_elements;
        }
    }
}

impl stmt::Case {
    pub(super) fn write(&self, writer: &mut Writer) -> std::io::Result<()> {
        verilog_write!(writer, "case (")?;
        self.subject.write(writer)?;
        writer.skip_indent();
        verilog_writeln!(writer, ")")?;
        writer.indent();
        for item in &self.items {
            item.write(writer)?;
        }
        writer.dedent();
        verilog_writeln!(writer, "endcase")?;
        Ok(())
    }
}

impl stmt::CaseZ {
    pub(super) fn write(&self, writer: &mut Writer) -> std::io::Result<()> {
        verilog_write!(writer, "casez (")?;
        self.subject.write(writer)?;
        writer.skip_indent();
        verilog_writeln!(writer, ")")?;
        writer.indent();
        for item in &self.items {
            item.write(writer)?;
        }
        writer.dedent();
        verilog_writeln!(writer, "endcase")?;
        Ok(())
    }
}

impl stmt::CaseItem {
    pub(super) fn write(&self, writer: &mut Writer) -> std::io::Result<()> {
        match &self.pattern {
            stmt::CasePattern::Default => verilog_write!(writer, "default")?,
            pattern => {
                verilog_write!(writer, "")?;
                pattern.write(writer)?;
            }
        }

        writer.skip_indent();
        verilog_writeln!(writer, ": begin")?;
        writer.indent();
        for stmt in &self.stmts {
            stmt.write(writer)?;
        }
        writer.dedent();
        verilog_writeln!(writer, "end")?;
        Ok(())
    }
}

impl stmt::CasePattern {
    pub(super) fn write(&self, writer: &mut Writer) -> std::io::Result<()> {
        match self {
            stmt::CasePattern::Expr(expr) => expr.write(writer)?,
            stmt::CasePattern::PatternLit(pattern_lit) => pattern_lit.write(writer)?,
            stmt::CasePattern::Default => write!(writer.file, "default")?,
        }
        Ok(())
    }
}

impl stmt::PatternLit {
    pub(super) fn write(&self, writer: &mut Writer) -> std::io::Result<()> {
        let width = self.width;
        let pattern = &self.pattern;
        match self.radix {
            Radix::Dec => write!(writer.file, "{width}'d{pattern}")?,
            Radix::Hex => write!(writer.file, "{width}'h{pattern}")?,
            Radix::Bin => write!(writer.file, "{width}'b{pattern}")?,
        }
        Ok(())
    }
}

impl Expr {
    pub(super) fn write(&self, writer: &mut Writer) -> std::io::Result<()> {
        match self {
            Expr::Reference(reference) => write!(writer.file, "{}", reference.name)?,
            Expr::BinOp(expr_bin_op) => {
                write!(writer.file, "(")?;
                expr_bin_op.lhs.write(writer)?;
                match expr_bin_op.op {
                    BinOp::Pow => write!(writer.file, " ** ")?,
                    BinOp::Mul => write!(writer.file, " * ")?,
                    BinOp::Div => write!(writer.file, " / ")?,
                    BinOp::Mod => write!(writer.file, " % ")?,
                    BinOp::Add => write!(writer.file, " + ")?,
                    BinOp::Sub => write!(writer.file, " - ")?,
                    BinOp::Shl => write!(writer.file, " << ")?,
                    BinOp::Shr => write!(writer.file, " >> ")?,
                    BinOp::AShl => write!(writer.file, " <<< ")?,
                    BinOp::AShr => write!(writer.file, " >>> ")?,
                    BinOp::Lt => write!(writer.file, " < ")?,
                    BinOp::Lte => write!(writer.file, " <= ")?,
                    BinOp::Gt => write!(writer.file, " > ")?,
                    BinOp::Gte => write!(writer.file, " >= ")?,
                    BinOp::Eq => write!(writer.file, " == ")?,
                    BinOp::Ne => write!(writer.file, " != ")?,
                    BinOp::CaseEq => write!(writer.file, " === ")?,
                    BinOp::CaseNe => write!(writer.file, " !== ")?,
                    BinOp::BitAnd => write!(writer.file, " & ")?,
                    BinOp::BitXor => write!(writer.file, " ^ ")?,
                    BinOp::BitXnor => write!(writer.file, " ^~ ")?,
                    BinOp::BitOr => write!(writer.file, " | ")?,
                    BinOp::LogAnd => write!(writer.file, " && ")?,
                    BinOp::LogOr => write!(writer.file, " || ")?,
                }
                expr_bin_op.rhs.write(writer)?;
                write!(writer.file, ")")?;
            }
            Expr::UnOp(expr_un_op) => {
                match expr_un_op.op {
                    UnOp::Pos => write!(writer.file, "+")?,
                    UnOp::Neg => write!(writer.file, "-")?,
                    UnOp::LogNot => write!(writer.file, "!")?,
                    UnOp::BitNot => write!(writer.file, "~")?,
                    UnOp::RedAnd => write!(writer.file, "&")?,
                    UnOp::RedNand => write!(writer.file, "~&")?,
                    UnOp::RedOr => write!(writer.file, "|")?,
                    UnOp::RedNor => write!(writer.file, "~|")?,
                    UnOp::RedXor => write!(writer.file, "^")?,
                    UnOp::RedXnor => write!(writer.file, "~^")?,
                }
                write!(writer.file, "(")?;
                expr_un_op.expr.write(writer)?;
                write!(writer.file, ")")?;
            }
            Expr::BitLit(expr_bit_lit) => {
                if expr_bit_lit.value {
                    write!(writer.file, "1'b1")?
                } else {
                    write!(writer.file, "1'b0")?
                }
            }
            Expr::WordLit(expr_word_lit) => {
                let width = expr_word_lit.width;
                let value = expr_word_lit.value;
                match expr_word_lit.radix {
                    Radix::Dec => write!(writer.file, "{width}'d{value}")?,
                    Radix::Hex => write!(writer.file, "{width}'h{value:x}")?,
                    Radix::Bin => write!(writer.file, "{width}'b{value:b}")?,
                }
            }
            Expr::StrLit(expr_str_lit) => {
                let value = str_escape(&expr_str_lit.value);
                write!(writer.file, "{value}")?;
            }
            Expr::If(expr_if) => {
                write!(writer.file, "(")?;
                expr_if.cond.write(writer)?;
                write!(writer.file, " ? ")?;
                expr_if.then_expr.write(writer)?;
                write!(writer.file, " : ")?;
                expr_if.else_expr.write(writer)?;
                write!(writer.file, ")")?;
            }
            Expr::Concat(concat) => {
                write!(writer.file, "({{")?;
                for (i, expr) in concat.exprs.iter().enumerate() {
                    if i > 0 {
                        write!(writer.file, ", ")?;
                    }
                    expr.write(writer)?;
                }
                write!(writer.file, "}})")?;
            }
            Expr::Repeat(repeat) => {
                write!(writer.file, "({{")?;
                repeat.count.write(writer)?;
                write!(writer.file, "{{")?;
                for (i, expr) in repeat.exprs.iter().enumerate() {
                    if i > 0 {
                        write!(writer.file, ", ")?;
                    }
                    expr.write(writer)?;
                }
                write!(writer.file, "}}}})")?;
            }
            Expr::Index(index) => {
                write!(writer.file, "(")?;
                index.subject.write(writer)?;
                write!(writer.file, "[")?;
                index.index.write(writer)?;
                write!(writer.file, "])")?;
            }
            Expr::IndexRange(index) => {
                index.subject.write(writer)?;
                write!(writer.file, "[")?;
                index.index_hi.write(writer)?;
                write!(writer.file, ":")?;
                index.index_lo.write(writer)?;
                write!(writer.file, "]")?;
            }
            Expr::XLit(x_lit) => {
                let width = x_lit.width;
                write!(writer.file, "{width}'bx")?;
            }
            Expr::ZLit(z_lit) => {
                let width = z_lit.width;
                write!(writer.file, "{width}'bz")?;
            }
        }
        Ok(())
    }
}

fn str_escape(s: &str) -> String {
    // FIXME This should handle Verilog style escape strings
    // and should escape all quotes, etc.
    format!("\"{s}\"")
}
