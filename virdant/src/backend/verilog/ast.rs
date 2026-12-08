//! The Verilog IR data types: `Verilog`/`VerilogFile`/`Module`/
//! `Element`/`Expr` and their subtypes.  Produced by the conversion
//! ([`super::convert_db_to_verilog`]) and consumed by the emitter
//! ([`super::emit`]).

use crate::common::{PortDir, Strength, Width};

use super::expr;
use super::stmt::Stmt;

#[derive(Debug)]
pub enum PortKind {
    Wire,
    Reg,
}

#[derive(Debug)]
pub struct Verilog {
    pub files: Vec<VerilogFile>,
}

#[derive(Debug)]
pub struct VerilogFile {
    pub name: String,
    pub modules: Vec<Module>,
}

#[derive(Debug)]
pub struct Module {
    pub name: String,
    pub is_ext: bool,
    pub ports: Vec<Port>,
    pub elements: Vec<Element>,
    /// A human-readable comment naming where this module came from,
    /// emitted as a `//` line above the declaration.  Used by the
    /// monomorphized modules of generic mod defs, whose mangled names
    /// alone are not readable.
    pub origin: Option<String>,
}

#[derive(Debug)]
pub struct Port {
    pub name: String,
    pub kind: PortKind,
    pub dir: PortDir,
    pub width: Width,
}

#[derive(Debug)]
pub enum Element {
    Wire(Wire),
    Reg(Reg),
    Memory(Memory),
    Assign(Assign),
    Always(Always),
    Initial(Initial),
    Submodule(Submodule),
    Tran(Tran),
}

#[derive(Debug)]
pub struct Wire {
    pub name: String,
    pub width: Width,
    pub expr: Option<Expr>,
}

#[derive(Debug)]
pub struct Reg {
    pub name: String,
    pub width: Width,
    pub expr: Option<Expr>,
}

/// A behavioral memory: `reg [width-1:0] name [0:depth-1];`
/// Writes live in an `Always` element's indexed
/// nonblocking assignments; reads are ordinary `Index` expressions
/// over the memory name; `init` emits the image initialization.
#[derive(Debug)]
pub struct Memory {
    pub name: String,
    /// Element width (`n` in `Word[n]`).
    pub width: Width,
    /// Number of words (a power of two).
    pub depth: u32,
    pub init: Option<MemoryInit>,
    /// The `@memory_style` mapping intent, lowered to a
    /// `(* ram_style = ... *)` attribute on the declaration (Yosys's
    /// `memory_libmap` reads it to steer block-RAM-vs-flip-flop
    /// mapping).  `None` when the memory carries no `@memory_style`
    /// annotation: the attribute is omitted and Yosys decides.
    pub memory_style: Option<crate::analysis::annotations::MemoryStyle>,
}

/// How a memory's contents are initialized at simulation start.
#[derive(Debug)]
pub enum MemoryInit {
    /// A text hex file, one word per line: emitted as
    /// `$readmemh("<file>", name);` in an initial block.  The path is
    /// resolved (absolute) at conversion time; a file shorter than
    /// the depth leaves the remaining words at their simulation
    /// initial values.
    Readmemh { file: String },
}

#[derive(Debug)]
pub struct Assign {
    pub name: String,
    pub expr: Expr,
    pub strength: Strength,
}

#[derive(Debug)]
pub struct Tran {
    pub a: String,
    pub b: String,
    pub width: Width,
}

#[derive(Debug)]
pub struct Always {
    pub clock: Option<Expr>,
    pub stmts: Vec<Stmt>,
}

#[derive(Debug)]
pub struct Initial {
    pub stmts: Vec<Stmt>,
}

#[derive(Debug)]
pub struct Submodule {
    pub name: String,
    pub submodule_name: String,
    pub ports: Vec<String>,
    pub parameters: Vec<(String, String)>,
}

#[derive(Debug, Clone)]
pub enum Expr {
    Reference(expr::Reference),
    BinOp(expr::BinOp),
    UnOp(expr::UnOp),
    BitLit(expr::BitLit),
    WordLit(expr::WordLit),
    StrLit(expr::StrLit),
    If(expr::If),
    Concat(expr::Concat),
    Repeat(expr::Repeat),
    Index(expr::Index),
    IndexRange(expr::IndexRange),
    XLit(expr::XLit),
    ZLit(expr::ZLit),
}

#[derive(Debug, Clone)]
pub enum BinOp {
    Pow,
    Mul,
    Div,
    Mod,
    Add,
    Sub,
    Shl,
    Shr,
    AShl,
    AShr,
    Lt,
    Lte,
    Gt,
    Gte,
    Eq,
    Ne,
    CaseEq,
    CaseNe,
    BitAnd,
    BitXor,
    BitXnor,
    BitOr,
    LogAnd,
    LogOr,
}

#[derive(Debug, Clone)]
pub enum UnOp {
    Pos,
    Neg,
    LogNot,
    BitNot,
    RedAnd,
    RedNand,
    RedOr,
    RedNor,
    RedXor,
    RedXnor,
}
