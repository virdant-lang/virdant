//! Defines shared primitive type aliases and core enums used across the compiler
//! and re-exports utility submodules

pub mod math;
pub mod graph;
pub mod union;
pub mod source;

pub type Id = u32;

pub type Width = u16;
pub type WordValue = u64;

#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub enum ComponentClass {
    Port,
    SubPort,
    Wire,
    Reg,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub enum Flow {
    Source,
    Sink,
    Duplex,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum DriverType {
    Continuous,
    Latched,
}

#[derive(Copy, Clone, PartialEq, Eq, Debug, Hash)]
pub enum ChannelDir {
    Outgoing,
    Incoming,
}

#[derive(Copy, Clone, PartialEq, Eq, Debug, Hash)]
pub enum PortDir {
    Input,
    Output,
    Bidir,
}

#[derive(Copy, Clone, PartialEq, Eq, Debug, Hash)]
pub enum Strength {
    Strong,
    Weak,
}

#[derive(Copy, Clone, PartialEq, Eq, Debug, Hash)]
pub enum SocketRole {
    Forward,
    Reverse,
}

#[derive(Copy, Clone, PartialEq, Eq, Debug, Hash)]
pub enum Perspective {
    Exterior,
    Interior,
}

#[derive(Copy, Clone, PartialEq, Eq, Debug, Hash)]
pub enum ItemKind {
    ModDef,
    UnionDef,
    StructDef,
    EnumDef,
    BuiltinDef,
    FnDef,
    SocketDef,
}

#[derive(Copy, Clone, PartialEq, Eq, Debug, Hash)]
pub enum TypeScheme {
    BuiltinDef,
    UnionDef,
    StructDef,
    EnumDef,
}

#[derive(Copy, Clone, PartialEq, Eq, Debug, Hash)]
pub enum ComponentKind {
    Incoming,
    Outgoing,
    OutgoingWire,
    OutgoingReg,
    Reg,
    Memory,
    Wire,
    Bus,
    Net,
}

impl ComponentKind {
    /// Whether this kind is a tristate net kind: a `Bus` or a `Net`,
    /// whose read is a tap and whose value can come from more than one
    /// driver.
    pub fn is_net(self) -> bool {
        matches!(self, ComponentKind::Bus | ComponentKind::Net)
    }

    /// Whether this kind is a register kind: a `Reg` or an
    /// `OutgoingReg`, which only takes latched drivers.
    pub fn is_register(self) -> bool {
        matches!(self, ComponentKind::Reg | ComponentKind::OutgoingReg)
    }

    /// Whether this kind declares a public port: an `Incoming`, an
    /// `Outgoing`, an `OutgoingWire`, an `OutgoingReg`, or a `Bus`.
    pub fn is_port(self) -> bool {
        matches!(
            self,
            ComponentKind::Incoming
                | ComponentKind::Outgoing
                | ComponentKind::OutgoingWire
                | ComponentKind::OutgoingReg
                | ComponentKind::Bus
        )
    }
}

#[derive(Copy, Clone, PartialEq, Eq, Debug, Hash)]
pub enum BinOp {
    LogicalAnd,
    LogicalOr,
    LogicalXor,
    Lt,
    Lte,
    Gt,
    Gte,
    Eq,
    Neq,
    Add,
    Sub,
    AddCarry,
    SubBorrow,
    And,
    Or,
    Xor,
}

#[derive(Copy, Clone, PartialEq, Eq, Debug, Hash)]
pub enum UnOp {
    Neg,
    Inv,
    Not,
}

#[derive(Copy, Clone, PartialEq, Eq, Debug, Hash)]
pub enum Radix {
    Dec,
    Hex,
    Bin,
}

impl ItemKind {
    pub fn is_typedef(&self) -> bool {
        match self {
            ItemKind::ModDef => false,
            ItemKind::UnionDef => true,
            ItemKind::StructDef => true,
            ItemKind::EnumDef => true,
            ItemKind::BuiltinDef => true,
            ItemKind::FnDef => false,
            ItemKind::SocketDef => false,
        }
    }
}
