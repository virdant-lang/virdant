//! The RTLIL intermediate representation: a small typed model of the
//! subset of Yosys' RTLIL text format the backend emits.  Emitted by
//! `emit` as a single `design.il`.
//!
//! The model is deliberately narrower than RTLIL itself: only what
//! Virdant's lowering needs — wires, memories, cells, processes with
//! nested `switch`es, and module-level `connect`s.

use crate::common::{PortDir, Width, WordValue};

/// One design: the modules of every package, emitted as a single
/// `design.il` (modules are fully qualified, so no per-package files).
#[derive(Debug, Default)]
pub struct Rtlil {
    pub modules: Vec<Module>,
}

/// A module: `\package::Module` (fully qualified), its ports declared
/// as input/output wires, and its logic as wires, memories, cells,
/// processes, and connects.
#[derive(Debug, Default)]
pub struct Module {
    /// The module name without the leading `\`, e.g. `top::Top`.
    pub name: String,
    /// Module-level attributes (`\blackbox`, ...).
    pub attributes: Vec<(String, String)>,
    /// All wires: ports (with their direction and port number) first,
    /// then internal wires, in declaration order.
    pub wires: Vec<Wire>,
    pub memories: Vec<Memory>,
    pub cells: Vec<Cell>,
    pub processes: Vec<Process>,
    pub connects: Vec<(SigSpec, SigSpec)>,
    /// Free-form notes (hole locations), emitted as `#` comments.
    pub comments: Vec<String>,
}

/// A wire: user-visible (public, spelled `\name`) or
/// compiler-generated (private, spelled `$name`).  Every name string
/// in this model carries its own marker: private names begin with
/// `$`, public names are bare (the `\` is added by the writer).
/// Either may carry an `init` attribute (a register's initial value)
/// or arbitrary attributes.
#[derive(Debug)]
pub struct Wire {
    pub name: String,
    pub width: Width,
    /// Set when the wire is a port: its direction and port-order
    /// number (a single counter shared by inputs and outputs, in
    /// declaration order, like Yosys' own output).
    pub port: Option<(PortDir, u32)>,
    /// `init` attribute: the register's power-up value.
    pub init: Option<Const>,
    pub attributes: Vec<(String, String)>,
}

impl Wire {
    pub fn public(name: impl Into<String>, width: Width) -> Wire {
        Wire {
            name: name.into(),
            width,
            port: None,
            init: None,
            attributes: vec![],
        }
    }

    pub fn private(name: impl Into<String>, width: Width) -> Wire {
        Wire {
            name: name.into(),
            width,
            port: None,
            init: None,
            attributes: vec![],
        }
    }
}

/// A memory: `memory width W size S \name`.
#[derive(Debug)]
pub struct Memory {
    pub name: String,
    pub width: Width,
    pub size: u32,
    pub attributes: Vec<(String, String)>,
}

/// A cell: a primitive (`$add`, `$mux`, `$memrd`, ...) or a submodule
/// instance (`top::Ram`).  Cell names follow the marker convention:
/// compiler-generated cells are private (`$name`), submodule
/// instances public.
#[derive(Debug)]
pub struct Cell {
    pub attributes: Vec<(String, String)>,
    /// Cell type: a primitive name (`$add`) or a module name
    /// (`top::Ram`), without the leading `\`.
    pub kind: String,
    /// Cell name (private names `$`-prefixed).
    pub name: String,
    pub params: Vec<(String, Param)>,
    pub connects: Vec<(String, SigSpec)>,
}

impl Cell {
    pub fn new(kind: impl Into<String>, name: impl Into<String>) -> Cell {
        Cell {
            attributes: vec![],
            kind: kind.into(),
            name: name.into(),
            params: vec![],
            connects: vec![],
        }
    }

    pub fn param(mut self, name: impl Into<String>, value: Param) -> Cell {
        self.params.push((name.into(), value));
        self
    }

    pub fn connect(mut self, port: impl Into<String>, signal: SigSpec) -> Cell {
        self.connects.push((port.into(), signal));
        self
    }
}

/// A cell parameter value: an integer, a string, or a constant
/// sigspec (`1'1`).
#[derive(Debug)]
pub enum Param {
    Int(i64),
    Str(String),
    Const(Const),
}

/// A process: the RTLIL form of a clocked always block.  The body
/// computes the register's next value(s) into a private temp wire
/// (starting from a hold default), and the `sync` rule commits it on
/// the clock edge — or, for `memwr`, describes a memory write.
#[derive(Debug)]
pub struct Process {
    pub name: String,
    pub attributes: Vec<(String, String)>,
    pub body: Vec<ProcStmt>,
    pub syncs: Vec<Sync>,
}
/// A statement inside a process body.
#[derive(Debug)]
pub enum ProcStmt {
    /// `assign <lhs> <rhs>`: lhs is a (temp) wire sigspec.
    Assign(SigSpec, SigSpec),
    /// `switch <signal> ... end`: cases are tried in order, first
    /// match wins (like Verilog `casez`, which the case patterns
    /// mirror via `z` wildcard bits).  A case with no pattern is the
    /// default.
    Switch(SigSpec, Vec<Case>),
}

/// One arm of a `switch`.
#[derive(Debug)]
pub struct Case {
    /// `None` = the default case (matches anything).
    pub pattern: Option<SigSpec>,
    pub body: Vec<ProcStmt>,
}

/// A `sync` rule at the end of a process.
#[derive(Debug)]
pub struct Sync {
    pub kind: SyncKind,
    /// `update <wire> <value>`: commit a register's next value.
    pub updates: Vec<(String, SigSpec)>,
    /// `memwr <mem> <addr> <data> <en> <priority>`: memory writes.
    pub memwrs: Vec<Memwr>,
}

#[derive(Debug)]
pub enum SyncKind {
    Posedge(String),
    Negedge(String),
    /// Fires once at initialization (`sync init`).
    Init,
    /// Fires continuously (`sync always`).
    Always,
}

/// A memory write site inside a `sync` rule.
#[derive(Debug)]
pub struct Memwr {
    /// The memory's name (without the leading `\`).
    pub mem: String,
    pub addr: SigSpec,
    pub data: SigSpec,
    /// One enable bit per memory-word bit.
    pub en: SigSpec,
    /// Write priority mask (one bit per write port); the backend
    /// emits a single `x`-constant (no explicit priorities).
    pub priority: Const,
}

/// A constant: `width` bits, MSB first, each `0`, `1`, `x`, or `z`.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Const {
    pub bits: String,
}

impl Const {
    pub fn zeros(width: Width) -> Const {
        Const { bits: "0".repeat(width as usize) }
    }

    pub fn xs(width: Width) -> Const {
        Const { bits: "x".repeat(width as usize) }
    }

    pub fn zs(width: Width) -> Const {
        Const { bits: "z".repeat(width as usize) }
    }

    /// A `value` zero-padded to `width` bits.
    pub fn value(value: WordValue, width: Width) -> Const {
        Const {
            bits: format!("{:0>width$b}", value, width = width as usize),
        }
    }

    /// A constant of `width` bits filled with `fill` (`0`/`1`/`x`/`z`).
    pub fn fill(fill: char, width: Width) -> Const {
        Const { bits: fill.to_string().repeat(width as usize) }
    }

    pub fn width(&self) -> Width {
        self.bits.len() as Width
    }
}

/// A signal: a constant, a bit-range of a wire, or a concatenation
/// (MSB first, like Verilog `{a, b}` — `a` occupies the high bits).
///
/// Whole wires are always represented as the full-width slice, so a
/// `SigSpec` knows its own width.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum SigSpec {
    Const(Const),
    /// Bits `[offset, offset + width)` of a wire; the name follows
    /// the marker convention (private wires `$`-prefixed).
    Slice(String, u32, Width),
    Concat(Vec<SigSpec>),
}

impl SigSpec {
    pub fn width(&self) -> Width {
        match self {
            SigSpec::Const(constant) => constant.width(),
            SigSpec::Slice(_, _, width) => *width,
            SigSpec::Concat(items) => items.iter().map(SigSpec::width).sum(),
        }
    }
}
