//! Defines every diagnostic type emitted by the compiler

use bstr::{BStr, BString};

use crate::common::{DriverType, Width, WordValue};
use crate::common::PortDir;
use crate::common::source::Region;

pub type Type = BString;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum DiagnosticLevel {
    Error,
    Warning,
    Info,
}

#[derive(Clone, Debug)]
pub struct Diagnostic {
    pub region: Region,
    pub payload: DiagnosticPayload,
}

#[derive(Clone, Debug)]
pub enum DiagnosticPayload {
    /// `import` statement names a package which does not exist.
    SyntaxError(SyntaxError),
    /// A purely lexical/formatting problem: something about how the
    /// source text is laid out, not what it means.
    FormattingError(FormattingError),
    ImportCycle(ImportCycle),
    /// `import` statement names a package which does not exist.
    UnresolvedImportError(UnresolvedImportError),
    /// Package contains two or more `import` statements naming the same package.
    /// Lists regions to all such statements.
    DuplicateImport(DuplicateImport),
    /// Package imports a package but never references it via a
    /// qualified name (`pkg::Item`).
    UnusedImport(UnusedImport),
    /// A qualified reference (`pkg::Item`) names a package which the
    /// referencing package does not import.
    PackageNotImported(PackageNotImported),
    /// Two items share the same name in the same package.
    /// Lists regions to all such item declarations.
    DuplicateItem(DuplicateItem),
    /// An item declaration used the `builtin` modifier outside the
    /// `builtin` package.  The `builtin` modifier marks items provided
    /// by the builtin package itself, so it may only appear in
    /// `lib/builtin.vir`.
    BuiltinOutsideBuiltinPackage(BuiltinOutsideBuiltinPackage),
    /// A non-`builtin` item has the same name as an item of the
    /// `builtin` package, so the two names collide.
    BuiltinNameShadow(BuiltinNameShadow),
    /// Two items share the same name in the same package.
    /// Lists regions to all such item declarations.
    DuplicateSlot(DuplicateSlot),
    /// Failed to resolve a package.
    UnresolvedPackage(UnresolvedPackage),
    /// A package's name — derived from its `.vir` file's stem — is not
    /// a valid identifier, so no other file can ever `import` it.
    InvalidPackageName(InvalidPackageName),
    /// Failed to resolve an item.
    UnresolvedItem(UnresolvedItem),
    /// Failed to resolve a type.
    UnresolvedType(UnresolvedType),
    /// A `reg` component is missing an `on` clause.
    MissingOnClause(MissingOnClause),
    /// A `reg` component has an explicit `on` clause naming the module's
    /// unique clock. The module's implicit clock already covers it, so
    /// the `on` clause can be omitted.
    RedundantOnClause(RedundantOnClause),
    /// Two subexpressions of one combinational expression sit on
    /// incompatible clock domains (distinct clocks cannot be combined).
    DomainMismatch(DomainMismatch),
    /// A component of a multi-clock (or `@unsafe_clocks`) module lacks
    /// an explicit `on` or `async` clause.
    MissingDomainClause(MissingDomainClause),
    /// A clocked component (`reg`, `outgoing reg`, `memory`) was
    /// declared `async`.
    AsyncRegister(AsyncRegister),
    /// A `reg` or `outgoing reg` was declared with a `Clock` or `Reset`
    /// type.  Registers store data; clocks and resets are identities
    /// wired through, never state.
    UnstorableRegType(UnstorableRegType),
    /// A flexible module instance is used on two different clock domains.
    FlexibleInstanceClockConflict(FlexibleInstanceClockConflict),
    /// A driver's expression (or an enclosing `when` guard, or an
    /// indexed write's index) sits on a clock domain the driven
    /// component cannot accept: the driving domain must upcast to the
    /// target's declared domain (`Constant <= Sync(c) <= Async`).
    DriverDomainMismatch(DriverDomainMismatch),
    /// A Clock-typed target was driven by a driving expression that is
    /// not a plain clock reference.  Clocks are defined, not assigned.
    ConditionalClockDriver(ConditionalClockDriver),
    /// A Clock-typed target was driven under a condition (an
    /// enclosing guard, or an `else` arm).  A conditional cannot
    /// change which clock the target denotes.
    GuardedClockDriver(GuardedClockDriver),
    /// An outgoing Clock-typed port is driven from an incoming clock
    /// port without declaring the provenance: it must carry
    /// `dependson <clock>` so the parent's checker can identify the
    /// exported clock.
    MissingClockDependson(MissingClockDependson),
    /// A `driver` statement used the wrong driver type.
    /// Eg, a `reg` used `:=` or a `wire` used `<=`.
    WrongDriverType(WrongDriverType),
    /// A reg component has no drivers.
    NoRegDrivers(NoRegDrivers),
    /// Component has no drivers.
    NoDrivers(NoDrivers),
    /// Component has multiple drivers.
    MultipleDrivers(MultipleDrivers),
    /// A `memory` component's element type is not `Word[n]` with `n` a
    /// power of two.
    MemoryElementNotPowerOf2Word(MemoryElementNotPowerOf2Word),
    /// A `memory` component's depth is not a literal constant
    MemoryDepthNotLiteral(MemoryDepthNotLiteral),
    /// A `memory` component's depth is not a power of two.
    MemoryDepthNotPowerOf2(MemoryDepthNotPowerOf2),
    /// A memory index is not exactly `Word[k]` where `depth == 2^k`.
    MemoryIndexWidth(MemoryIndexWidth),
    /// A constant memory index is not within the declared depth.
    MemoryIndexOutOfRange(MemoryIndexOutOfRange),
    /// A write to a memory appears outside a clocked write context
    /// (an `on` region, or the implicit single-clock context).
    MemoryWriteOutsideOnRegion(MemoryWriteOutsideOnRegion),
    /// Two sibling write clauses with non-exclusive guards write the
    /// same memory in one write site.
    OverlappingMemoryWrites(OverlappingMemoryWrites),
    /// A memory word was written with `:=` instead of `<=`.  Accepted
    /// with this warning so fixing it never changes legality.
    MemoryAssignInsteadOfLassign(MemoryAssignInsteadOfLassign),
    /// A memory component was referenced without an index
    /// (`mem` instead of `mem[dyn i]` / `mem[3]`).
    MemoryUsedWithoutIndex(MemoryUsedWithoutIndex),
    /// An indexed driver targets a component that is not a memory.
    IndexedDriverNotMemory(IndexedDriverNotMemory),
    /// An `on` region inside a memory body names a clock other than
    /// the memory's own clock.
    MemoryOnRegionClockMismatch(MemoryOnRegionClockMismatch),
    /// A statement other than a memory write appeared inside a memory
    /// body's `on` region.
    MemoryOnRegionNonWrite(MemoryOnRegionNonWrite),
    /// An `initial` statement targets a memory (not supported; use
    /// image annotations).
    MemoryInitialUnsupported(MemoryInitialUnsupported),
    /// A memory image file holds more words than the declared depth
    /// (a shorter file is fine: the rest reads as unspecified).
    MemoryImageTooLong(MemoryImageTooLong),
    /// A memory image in a form not supported (e.g. an element
    /// width above 64 bits).
    MemoryImageNotSupported(MemoryImageNotSupported),
    /// A memory image on a `@noinitial` platform: image initialization
    /// is disallowed, exactly like `initial` statements.
    MemoryImageNoinitial(MemoryImageNoinitial),
    /// A `@memory_style` annotation's value is not `"block"` or
    /// `"ff"`.
    MemoryStyleInvalid(MemoryStyleInvalid),
    /// `@memory_style("block")` on a memory that is read
    /// combinationally: block RAM cannot serve asynchronous reads, so
    /// the mapping would be impossible (Yosys's late `no valid mapping
    /// found` error, caught here at check time).
    MemoryStyleBlockAsyncRead(MemoryStyleBlockAsyncRead),
    /// A `bus`/`net` component was referenced without `tap`.
    NetReadWithoutTap(NetReadWithoutTap),
    /// `tap` was applied to a component that is not a `bus` or `net`.
    TapNotOnNet(TapNotOnNet),
    /// Incoming signal has a driver.
    DriverForSink(DriverForSink),
    /// A component could not be resolved.
    UnresolvedComponent(UnresolvedComponent),
    /// A path uses the component name instead of `it` inside a driver block.
    NotIt(NotIt),
    /// An internal compiler invariant was violated. This is always a
    /// bug in the compiler, never in the user's program.
    Internal(Internal),
    /// A driver block (it-block) makes no use of the component it is
    /// attached to: nothing inside the block reads or drives `it`, so
    /// the block's drivers do not depend on (or drive) the component at
    /// all and the block is irrelevant.
    IrrelevantDriverBlock(IrrelevantDriverBlock),
    /// A component could not be resolved.
    UnresolvedCtor(UnresolvedCtor),
    /// A component could not be resolved.
    UnusedSource(UnusedSource),
    /// Read from a component which is a sink.
    /// Eg, a read from an `outgoing` port.
    ReadFromSink(ReadFromSink),
    /// A component could not be resolved.
    UnfilledHole(UnfilledHole),
    ModuleCycle(ModuleCycle),
    /// Failed to resolve a method.
    UnresolvedMethod(UnresolvedMethod),
    WrongType(WrongType),
    Unknown(Unknown),
    DoesntFit(DoesntFit),
    NotWordType(NotWordType),
    CantTruncate(CantTruncate),
    Todo(Todo),
    /// A `match` does not cover every value of its subject.
    MatchNotExhaustive(MatchNotExhaustive),
    /// A `with` arm overlaps with an earlier `with` arm.
    MatchOverlappingArm(MatchOverlappingArm),
    /// A docstring (`//>` or `//!`) whose content does not start with a space.
    /// The convention is `//> text` or `//! text`, not `//>text` or `//!text`.
    InvalidDocstring(InvalidDocstring),
    /// Two enumerants of the same enum type have the same value.
    DuplicateEnumValue(DuplicateEnumValue),
    /// An enum type specifies values for some but not all enumerants.
    EnumPartiallySpecified(EnumPartiallySpecified),
    /// An enumerant of an enum type carries parameters (payload enumerants).
    EnumPayloadEnumerant(EnumPayloadEnumerant),
    /// A single-bit index `a[i]` where `i >= width` of the subject `Word[n]`.
    IndexOutOfBounds(IndexOutOfBounds),
    /// A bit range `a[hi..lo]` where the bounds exceed the width of the subject.
    IndexRangeOutOfBounds(IndexRangeOutOfBounds),
    /// A bit range `a[hi..lo]` where `hi < lo` (empty/invalid range).
    InvalidIndexRange(InvalidIndexRange),
    /// A dynamic word index `a[i]` where `a: Word[n]`, `i: Word[k]`,
    /// but `n != 2^k`.
    InvalidWordIndexWidth(InvalidWordIndexWidth),
    /// A dynamic word index `a[i]` where the subject or index is not a Word type.
    IndexNotWordType(IndexNotWordType),
    /// A single component is unused multiple times
    RedundantUnused(RedundantUnused),
    /// A component marked `unused` is actually used in the module.
    UnusedButUsed(UnusedButUsed),
    /// An `unused` statement marks an `outgoing` (sink) component of
    /// the module itself.
    UnusedOnSink(UnusedOnSink),
    /// An `unused` statement marks an `outgoing wire`.  Declaring an
    /// outgoing wire already signals the intent to use it, so this
    /// warns (it is not an error like a plain `outgoing` mark).
    UnusedOnOutgoingWire(UnusedOnOutgoingWire),
    /// Latched driver from a component to itself
    RedundantDriver(RedundantDriver),
    /// An `initial` statement targets a component which is not a register.
    InitialForNonReg(InitialForNonReg),
    /// A register has more than one `initial` statement.
    InitialMultiple(InitialMultiple),
    /// An `initial` statement appears inside an `if` or `match` block.
    InitialInsideIfMatch(InitialInsideIfMatch),
    /// An `initial` statement's value does not infer a constant clock
    /// domain: literals, enumerants, and references to
    /// provably-constant components are supported; other component
    /// references are not.
    InitialNotConstant(InitialNotConstant),
    /// An `initial` statement appears in a module reachable from a top
    /// module bound to a `@noinitial` platform.  The path names the
    /// instantiation chain from the top module down to the module
    /// containing the `initial` statement.
    InitialNoinitialPlatform(InitialNoinitialPlatform),
    /// A combinational loop was detected in a module's dependency graph.
    /// All edges in the cycle are combinational, which would causal, which would cause
    /// simulation to never converge.
    CombinationalLoop(CombinationalLoop),
    /// A cycle in the `dependson` relation (potentiality graph): the
    /// declared comb dependencies close a loop even if no actual comb
    /// path exists today.
    DependsonCycle(DependsonCycle),
    /// `dependson` used on a component kind that may not carry it.
    DependsonBadCarrier(DependsonBadCarrier),
    /// A `dependson` entry does not resolve to a legal dependee.
    DependsonBadEntry(DependsonBadEntry),
    /// An `outgoing` port has an actual/potential combinational
    /// dependency on an `incoming` port it does not declare.
    DependsonUndeclared(DependsonUndeclared),
    /// An `outgoing` port declares a `dependson` entry it does not (and
    /// cannot potentially) depend on. Warning: an unused `dependson`.
    DependsonUnused(DependsonUnused),
    /// A `where` clause on a socket instance declaration named its
    /// carrier as `<SOCKET>.<CHANNEL>` instead of `it.<CHANNEL>`.
    /// Warning.
    WhereNotIt(WhereNotIt),
    ImportNotAtTopError,
    /// `it` keyword used outside of an `ItBlock`.
    ItNotInItBlock,
    CantInfer,
    WrongArgCount,
    /// The `else` arm covers no values not already covered by earlier `with` arms.
    MatchRedundantElse,
    /// A `match` has more than one `else` arm.
    MatchMultipleElse,
    /// An `else` arm appears before the last position in a `match`.
    MatchElseNotLast,
    /// An enum type's first enumerant does not have an inferrable width.
    EnumUnknownWidth,
    /// A driver block is empty.
    EmptyDriverBlock,
    /// An `if`/`match` arm uses a `{ ... }` block for a value where the
    /// if/match is used as an expression; the idiomatic arm form is
    /// `when <cond> => <expr>` (or `with <pat> => <expr>`).
    ArmBlockNeedsArrow,
    /// An `if`/`match` arm produces a value where the if/match is used
    /// as a statement; the idiomatic arm form is `when <cond> { <stmts> }`
    /// (or `with <pat> { <stmts> }`) with driver statements.
    ArmNeedsBlock,
    /// A `let` binding's body is a block (`{ ... }`) but the `let` is
    /// used in an expression position, where the binding's scope must
    /// produce a value (`=> <expr>`).
    LetBlockNeedsArrow,
    /// A `let` binding's body produces a value (`=> <expr>`) but the
    /// `let` is used in a statement position, where the binding's scope
    /// must perform driver statements (`{ <stmts> }`).
    LetArrowNeedsBlock,
    /// A `{ ... }` block is used in a position that requires an
    /// expression producing a value (e.g. a match arm on the
    /// right-hand side of a driver).  Blocks drive signals; only
    /// `=>` arms produce values.
    BlockAsExpression,
    /// A module's `for` clause names an item which is not a platform.
    ExpectedPlatform(ExpectedPlatform),
    /// A module's port set is missing a port required by its platform.
    PlatformMissingPort(PlatformMissingPort),
    /// A module explicitly drives a platform port which it does not
    /// declare.  Synthesized platform ports may be left untouched (the
    /// platform `default` drives them), but driving one requires an
    /// explicit declaration in the mod def.
    DriveUndeclaredPlatformPort(DriveUndeclaredPlatformPort),
    /// A module uses (reads) a platform port which it does not declare.
    /// Synthesized platform ports may be left untouched, but any use of
    /// one — including as a reg's `on <CLOCK>` clock — requires an
    /// explicit declaration in the mod def.
    UseUndeclaredPlatformPort(UseUndeclaredPlatformPort),
    /// A module declares a port which its platform does not have.
    PlatformExtraPort(PlatformExtraPort),
    /// A module port's direction does not match its platform's port direction.
    PlatformPortDirMismatch(PlatformPortDirMismatch),
    /// A module port's type does not match its platform's port type.
    PlatformPortTypeMismatch(PlatformPortTypeMismatch),
    /// A platform definition declares a port as `outgoing wire` or
    /// `outgoing reg`.  Platform ports must be declared plain
    /// `outgoing`: a platform describes the board's pins, not the
    /// implementing module's internal realization.
    PlatformWireRegPort(PlatformWireRegPort),
    /// A mod definition (not a platform) declares an `outgoing` port
    /// with a `default` clause.
    DefaultOutsidePlatformPort(DefaultOutsidePlatformPort),
    /// A `@name` annotation whose name Virdant does not know.
    UnknownAnnotation(UnknownAnnotation),
    /// A parsed feature whose semantics are not implemented yet
    /// (e.g. generic socket/mod defs in the types-only generics slice).
    NotYetImplemented(NotYetImplemented),
    /// An `ext mod` declares generic parameters, or an ext-mod
    /// instantiation supplies type arguments.  This is a hard rule:
    /// ext mods never support generics (they parameterize through
    /// `@parameter` annotations instead).
    ExtModGenerics(ExtModGenerics),
    NotPub(NotPub),
    ReferencedWhileNotPub(ReferencedWhileNotPub),
    /// A `pub` mod's `for`-clause platform is not `pub`.
    PlatformNotPub(PlatformNotPub),
    UnusedNonPub(UnusedNonPub),
    TypeNotPub(TypeNotPub),
    TopNotPub(TopNotPub),
    TopGenerics(TopGenerics),
    /// A `:=:` connects two socket instances of the same socketdef
    /// instantiated at different type arguments (different mono
    /// sockets).  Names both instantiations.
    SocketConnectMismatch(SocketConnectMismatch),
    /// A type reference supplies the wrong number of type arguments.
    TypeArgCount(TypeArgCount),
    /// A type argument does not have the kind its parameter declares
    /// (e.g. `Valid[8]`: a `Nat` literal given to a `Type` parameter).
    TypeArgKind(TypeArgKind),
    /// A generic parameter is declared with an unknown kind
    /// (neither `Type` nor `Nat`).
    UnknownKind(UnknownKind),
    /// A ctor or enumerant carries payload parameters but was used
    /// without them (e.g. `#Name` where `@Name(...)` is required).
    CtorRequiresArgs(CtorRequiresArgs),
    /// A ctor pattern `@Name(...)` supplies the wrong number of
    /// sub-patterns for the variant's payload parameters: too few
    /// (e.g. `@Bar()` on a one-parameter variant) or too many.
    PatCtorArity(PatCtorArity),
    /// A pattern variable's type ascription (`x : T`) does not match
    /// the type of the value being matched.
    PatternAscriptionMismatch(PatternAscriptionMismatch),
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SyntaxError {
    pub message: BString,
}

/// A purely lexical/formatting problem: something about how the source
/// text is laid out, not what it means.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct FormattingError {
    pub message: BString,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ImportCycle {
    pub package_cycle: Vec<BString>,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct UnresolvedImportError {
    pub imported_package: BString,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct DuplicateImport {
    pub imported_package: BString,
}

/// An `import` statement names a package that the importing package
/// never uses via a qualified name (`pkg::Item`). Reported at the
/// `import` statement as a warning; the fix is deleting the import.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct UnusedImport {
    pub imported_package: BString,
}

/// A qualified reference `pkg::Item` names a package which is not
/// imported by the referencing package. Imports enable qualified
/// references, so the fix is adding `import pkg`. Reported as an
/// `Error` at the qualified reference.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct PackageNotImported {
    pub package: BString,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct DuplicateItem {
    pub item: BString,
}

/// The `builtin`-modified item that lives outside the `builtin` package.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct BuiltinOutsideBuiltinPackage {
    pub item: BString,
}

/// The non-`builtin` item whose name collides with a `builtin` item.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct BuiltinNameShadow {
    pub item: BString,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct DuplicateSlot {
    pub item: BString,
    pub slot: BString,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct UnresolvedPackage {
    pub package: BString,
}

/// A package name that is not a valid identifier.  Package names come
/// from `.vir` file stems, so the fix is renaming the file.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct InvalidPackageName {
    pub package: BString,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct UnresolvedItem {
    pub item: BString,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct UnresolvedType {
    pub typ: BString,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct MissingOnClause {
    pub component: BString,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct RedundantOnClause {
    pub component: BString,
}

/// Two subexpressions of one combinational expression sit on
/// incompatible clock domains: distinct clocks (`Sync(c1)`,
/// `Sync(c2)`) can never be combined.  Both domains are rendered
/// ("clocked by `clk`", "async", "constant").
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct DomainMismatch {
    pub left: BString,
    pub right: BString,
}

/// A component of a multi-clock (or `@unsafe_clocks`) module has no
/// `on` or `async` clause.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct MissingDomainClause {
    pub component: BString,
    /// Why the module needs explicit clauses ("the module has multiple
    /// clocks" or "the module is marked `@unsafe_clocks`").
    pub reason: BString,
}

/// A clocked component (`reg`, `outgoing reg`, `memory`) is declared
/// `async`, which is never legal: clocked components always live on a
/// `Sync` domain.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct AsyncRegister {
    pub component: BString,
}

/// A `reg` or `outgoing reg` carries a `Clock` or `Reset` type, which
/// is never legal: registers store data, and clocks/resets are
/// identities that are wired through, not state.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct UnstorableRegType {
    pub component: BString,
    pub typ: BString,
}

/// A submodule instance of a clockless ("flexible") module is used on
/// two different clock domains; a flexible module resolves to one
/// domain per instantiation, so an instance cannot serve two clocks.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct FlexibleInstanceClockConflict {
    pub instance: BString,
    pub left: BString,
    pub right: BString,
}

/// A driver drives a component from an incompatible clock domain: the
/// driving expression's domain must upcast to the target's declared
/// domain, and downcasting is never allowed.  Both domains are
/// rendered ("clocked by `clk`", "async", "constant").
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct DriverDomainMismatch {
    pub target: BString,
    pub target_domain: BString,
    pub expr_domain: BString,
}

/// A Clock-typed target was driven by a driving expression that is
/// not a plain reference to a clock.  Clocks are defined, not assigned.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ConditionalClockDriver {
    pub target: BString,
}

/// A Clock-typed target was driven under a condition (an enclosing
/// guard, or an `else` arm).  A conditional cannot change which clock
/// the target denotes: the gating is pointless.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct GuardedClockDriver {
    pub target: BString,
}

/// An outgoing Clock-typed port aliases an incoming clock port without
/// declaring `dependson <clock>`.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct MissingClockDependson {
    pub component: BString,
    pub clock: BString,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct WrongDriverType {
    pub target: BString,
    pub expected_driver_type: DriverType,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct NoRegDrivers {
    pub target: BString,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct NoDrivers {
    pub target: BString,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct MultipleDrivers {
    pub target: BString,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct MemoryElementNotPowerOf2Word {
    /// The offending element type, rendered (`Word[12]`, `Bit`, ...).
    pub typ: BString,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct MemoryDepthNotLiteral;

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct MemoryDepthNotPowerOf2 {
    pub depth: u32,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct MemoryIndexWidth {
    pub component: BString,
    /// The required index width `k` (`depth == 2^k`).
    pub expected: Width,
    /// The offending index type, rendered.
    pub got: BString,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct MemoryIndexOutOfRange {
    pub depth: u32,
    pub index: u32,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct MemoryWriteOutsideOnRegion {
    pub component: BString,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct OverlappingMemoryWrites {
    pub component: BString,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct MemoryAssignInsteadOfLassign {
    pub component: BString,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct MemoryUsedWithoutIndex {
    pub component: BString,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct IndexedDriverNotMemory {
    pub target: BString,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct MemoryOnRegionClockMismatch {
    pub component: BString,
    /// The memory's resolved clock, rendered.
    pub clock: BString,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct MemoryOnRegionNonWrite;

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct MemoryInitialUnsupported {
    pub component: BString,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct MemoryImageTooLong {
    pub component: BString,
    pub path: BString,
    pub depth: u32,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct MemoryImageNotSupported {
    pub component: BString,
    pub reason: BString,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct MemoryImageNoinitial {
    pub component: BString,
    pub platform: BString,
    /// Fully-qualified module names, from the top module bound to the
    /// platform down to the module declaring the memory.
    pub path: Vec<BString>,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct MemoryStyleInvalid {
    pub component: BString,
    pub value: BString,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct MemoryStyleBlockAsyncRead {
    pub component: BString,
    /// Paths of the components that read the memory combinationally.
    pub readers: Vec<BString>,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct NetReadWithoutTap {
    pub source: BString,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct TapNotOnNet {
    pub source: BString,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct DriverForSink {
    pub target: BString,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct UnresolvedComponent {
    pub path: BString,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct NotIt {
    pub component: BString,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Internal {
    pub message: BString,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct IrrelevantDriverBlock {
    pub component: BString,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct UnresolvedCtor {
    pub ctor: BString,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct UnusedSource {
    pub path: BString,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ReadFromSink {
    pub path: BString,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct UnfilledHole {
    pub name: Option<BString>,
    pub typ: Option<BString>,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ModuleCycle {
    pub module_cycle: Vec<BString>,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct UnresolvedMethod {
    pub method: BString,
    pub subject_typ: Type,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct WrongType {
    pub expected: Type,
    pub actual: Type,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Unknown {
    pub message: BString,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct DoesntFit {
    pub value: WordValue,
    pub width: Width,
    pub minwidth: Width,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct NotWordType {
    pub typ: Type,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct CantTruncate {
    pub source_width: Width,
    pub target_width: Width,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Todo {
    pub message: BString,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct MatchNotExhaustive {
    pub subject_typ: Type,
    pub missing: BString,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct MatchOverlappingArm {
    pub overlap: BString,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct InvalidDocstring {
    pub content: BString,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct DuplicateEnumValue {
    pub enum_name: BString,
    pub value: WordValue,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct EnumPartiallySpecified {
    pub enum_name: BString,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct EnumPayloadEnumerant {
    pub enum_name: BString,
    pub enumerant_name: BString,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct IndexOutOfBounds {
    pub array_width: Width,
    pub index: u16,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct IndexRangeOutOfBounds {
    pub array_width: Width,
    pub index_hi: u16,
    pub index_lo: u16,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct InvalidIndexRange {
    pub array_width: Width,
    pub index_hi: u16,
    pub index_lo: u16,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct InvalidWordIndexWidth {
    pub array_width: Width,
    pub index_width: Width,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct IndexNotWordType {
    pub typ: BString,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct RedundantUnused {
    pub path: BString,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct UnusedButUsed {
    pub path: BString,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct UnusedOnSink {
    pub path: BString,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct UnusedOnOutgoingWire {
    pub path: BString,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct RedundantDriver {
    pub path: BString,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct InitialForNonReg {
    pub target: BString,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct InitialMultiple {
    pub target: BString,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct InitialInsideIfMatch {
    pub target: BString,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct InitialNotConstant {
    pub target: BString,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct InitialNoinitialPlatform {
    pub platform: BString,
    /// Fully-qualified module names, from the top module bound to the
    /// platform down to the module containing the `initial` statement.
    pub path: Vec<BString>,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct CombinationalLoop {
    pub components: Vec<BString>,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct DependsonCycle {
    pub components: Vec<BString>,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct DependsonBadCarrier {
    pub component: BString,
    pub reason: BString,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct DependsonBadEntry {
    pub entry: BString,
    pub reason: BString,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct DependsonUndeclared {
    pub port: BString,
    pub missing: BString,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct DependsonUnused {
    pub port: BString,
    pub entry: BString,
}

/// A `where` clause on a socket instance declaration named its carrier
/// as `<SOCKET>.<CHANNEL>` instead of `it.<CHANNEL>`.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct WhereNotIt {
    pub carrier: BString,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ExpectedPlatform {
    pub item: BString,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct PlatformMissingPort {
    pub platform: BString,
    pub port: BString,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct DriveUndeclaredPlatformPort {
    pub platform: BString,
    pub port: BString,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct UseUndeclaredPlatformPort {
    pub platform: BString,
    pub port: BString,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct PlatformExtraPort {
    pub platform: BString,
    pub port: BString,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct DefaultOutsidePlatformPort {
    pub port: BString,
}

/// An annotation whose name Virdant does not know.  Kept as a dedicated
/// variant (rather than the generic `Unknown`) so later plans can attach
/// "did you mean" suggestions or per-slot refinements to a stable variant.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct UnknownAnnotation {
    pub name: BString,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct PlatformPortDirMismatch {
    pub port: BString,
    pub expected: PortDir,
    pub actual: PortDir,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct PlatformPortTypeMismatch {
    pub port: BString,
    pub expected: BString,
    pub actual: BString,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct PlatformWireRegPort {
    pub port: BString,
    /// The form used in the platform: `"wire"` or `"reg"`.
    pub declared: BString,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct NotYetImplemented {
    pub feature: BString,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ExtModGenerics {
    pub item: BString,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct NotPub {
    pub item: BString,
    pub package: BString,
}

/// A non-`pub` item is never referenced anywhere in the project.
/// Reported at the item's *definition* as a warning, so the author
/// knows the item is dead code (or that they forgot to reference it).
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct UnusedNonPub {
    pub item: BString,
}

/// A `pub` mod's platform (its `for` clause) is not `pub`.  A hard
/// error at the `for` clause: the platform is part of the mod's public
/// interface surface, and a public surface must be transitively `pub`.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct PlatformNotPub {
    pub platform: BString,
    pub moddef: BString,
}

/// A non-`pub` item is referenced from another package.
/// Reported at the item's *definition* as a warning, naming the package
/// that references it, so the author knows where to add `pub` (or that
/// their item is being depended on while private).
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ReferencedWhileNotPub {
    pub item: BString,
    pub package: BString,
    pub referencing_package: BString,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct TopNotPub {
    pub item: BString,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct TypeNotPub {
    pub typ: BString,
    pub owner: BString,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct TopGenerics {
    pub item: BString,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SocketConnectMismatch {
    /// The rendered mono socket of the left-hand side,
    /// e.g. `Pipe[Word[8]]`.
    pub lhs: BString,
    /// The rendered mono socket of the right-hand side.
    pub rhs: BString,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct TypeArgCount {
    pub typ: BString,
    pub expected: usize,
    pub actual: usize,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct TypeArgKind {
    /// The generic type being instantiated.
    pub typ: BString,
    /// The parameter whose kind was violated.
    pub param: BString,
    /// The kind the parameter declares.
    pub expected: BString,
    /// What was written instead ("a type" or "a Nat literal").
    pub actual: BString,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct UnknownKind {
    pub kind: BString,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct CtorRequiresArgs {
    pub ctor: BString,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct PatCtorArity {
    pub ctor: BString,
    pub expected: usize,
    pub actual: usize,
}

/// A pattern variable's type ascription (`x : T`) does not match the
/// type of the value being matched.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct PatternAscriptionMismatch {
    pub var: BString,
    pub ascribed: Type,
    pub actual: Type,
}

////////////////////////////////////////////////////////////////////////////////////////////////////

impl Diagnostic {
    pub fn new(region: Region, payload: impl Into<DiagnosticPayload>) -> Self {
        Self { region, payload: payload.into() }
    }

    pub fn region(&self) -> Region {
        self.region.clone()
    }

    pub fn message(&self) -> BString {
        use bstr::ByteSlice;
        match &self.payload {
            DiagnosticPayload::SyntaxError(d) => format!("Syntax Error: {}", d.message).into(),
            DiagnosticPayload::FormattingError(d) => format!("Formatting Error: {}", d.message).into(),
            DiagnosticPayload::ImportNotAtTopError => "Import not at top of file".into(),
            DiagnosticPayload::ImportCycle(d) => {
                debug_assert!(d.package_cycle.len() > 0);
                if d.package_cycle.len() > 1 {
                    let package_cycle = d
                        .package_cycle
                        .iter()
                        .map(|package| package.to_string())
                        .collect::<Vec<_>>()
                        .join(" ");
                    format!("Import cycle: {package_cycle}").into()
                } else {
                    format!("Package imports itself: {}", &d.package_cycle[0]).into()
                }
            }
            DiagnosticPayload::UnresolvedImportError(d) => format!("Unresolved import: {}", d.imported_package).into(),
            DiagnosticPayload::DuplicateImport(_) => "Duplicate import".into(),
            DiagnosticPayload::UnusedImport(d) => format!(
                "Import `{}` is unused",
                d.imported_package,
            ).into(),
            DiagnosticPayload::PackageNotImported(d) => format!(
                "Package `{}` is not imported: add `import {}`",
                d.package, d.package,
            ).into(),
            DiagnosticPayload::DuplicateItem(_) => "Duplicate Item".to_owned().into(),
            DiagnosticPayload::BuiltinOutsideBuiltinPackage(d) => format!(
                "The `builtin` modifier may only be used in the `builtin` package: item `{}`",
                d.item,
            ).into(),
            DiagnosticPayload::BuiltinNameShadow(d) => format!(
                "Item `{}` has the same name as a `builtin` item in the `builtin` package; rename it",
                d.item,
            ).into(),
            DiagnosticPayload::DuplicateSlot(_) => "Duplicate slot".into(),
            DiagnosticPayload::UnresolvedPackage(d) => format!("Unresolved package {}", d.package).into(),
            DiagnosticPayload::InvalidPackageName(d) => {
                format!(
                    "Package name '{}' is not a valid identifier; rename the source file",
                    d.package,
                ).into()
            }
            DiagnosticPayload::UnresolvedItem(d) => format!("Unresolved item {}", d.item).into(),
            DiagnosticPayload::UnresolvedType(d) => format!("Unresolved type {}", d.typ).into(),
            DiagnosticPayload::MissingOnClause(d) => format!("Missing on clause for reg {}", d.component).into(),
            DiagnosticPayload::DomainMismatch(d) => {
                format!(
                    "Domain mismatch: cannot combine {} with {}",
                    d.left, d.right,
                ).into()
            }
            DiagnosticPayload::MissingDomainClause(d) => {
                format!(
                    "Missing `on` or `async` clause for {}: {}",
                    d.component, d.reason,
                ).into()
            }
            DiagnosticPayload::AsyncRegister(d) => {
                format!(
                    "`{}` cannot be `async`: registers and memories are clocked",
                    d.component,
                ).into()
            }
            DiagnosticPayload::UnstorableRegType(d) => {
                format!(
                    "`{}` cannot be a register: {} is not a storable type",
                    d.component, d.typ,
                ).into()
            }
            DiagnosticPayload::FlexibleInstanceClockConflict(d) => {
                format!(
                    "Instance `{}` of a clockless module is used on both {} and {}; a clockless module resolves to a single domain per instantiation",
                    d.instance, d.left, d.right,
                ).into()
            }
            DiagnosticPayload::DriverDomainMismatch(d) => {
                format!(
                    "Domain mismatch: cannot drive `{}` ({}) with {}",
                    d.target, d.target_domain, d.expr_domain,
                ).into()
            }
            DiagnosticPayload::RedundantOnClause(d) => {
                format!(
                    "Redundant `on` clause: `{}`",
                    d.component,
                ).into()
            }
            DiagnosticPayload::ConditionalClockDriver(d) => {
                format!(
                    "`{}` is a clock and may only be driven by a reference to a clock: clocks are defined, not assigned",
                    d.target,
                ).into()
            }
            DiagnosticPayload::GuardedClockDriver(d) => {
                format!(
                    "`{}` is a clock: a conditional cannot change which clock it denotes — drive it unconditionally",
                    d.target,
                ).into()
            }
            DiagnosticPayload::MissingClockDependson(d) => {
                format!(
                    "outgoing clock `{}` is driven from `{}`; declare `dependson {}`",
                    d.component, d.clock, d.clock,
                ).into()
            }
            DiagnosticPayload::WrongDriverType(d) => {
                let driver_type_str = match d.expected_driver_type {
                    DriverType::Continuous => ":=",
                    DriverType::Latched => "<=",
                };
                format!(
                    "Wrong driver type for {}, expected {driver_type_str}",
                    d.target,
                ).into()
            }
            DiagnosticPayload::NoRegDrivers(d) => format!("No drivers for {}", d.target).into(),
            DiagnosticPayload::NoDrivers(d) => format!("No drivers for {}", d.target).into(),
            DiagnosticPayload::MultipleDrivers(d) => format!("Multiple drivers for {}", d.target).into(),
            DiagnosticPayload::MemoryElementNotPowerOf2Word(d) => format!(
                "memory element type must be `Word[n]` with n a power of 2, found {}",
                d.typ,
            ).into(),
            DiagnosticPayload::MemoryDepthNotLiteral(_) =>
                "memory depth must be a literal constant".into(),
            DiagnosticPayload::MemoryDepthNotPowerOf2(d) => format!(
                "memory depth must be a power of 2, found {}",
                d.depth,
            ).into(),
            DiagnosticPayload::MemoryIndexWidth(d) => format!(
                "index into memory {} must be exactly Word[{}] (depth 2^{}), found {}",
                d.component, d.expected, d.expected, d.got,
            ).into(),
            DiagnosticPayload::MemoryIndexOutOfRange(d) => format!(
                "index {} out of range for memory depth {}",
                d.index, d.depth,
            ).into(),
            DiagnosticPayload::MemoryWriteOutsideOnRegion(d) => format!(
                "write to memory {} outside a clocked write context (an `on` region, or a module with exactly one `Clock`)",
                d.component,
            ).into(),
            DiagnosticPayload::OverlappingMemoryWrites(d) => format!(
                "overlapping writes to memory {}: sibling write clauses with non-exclusive guards may both fire in one cycle",
                d.component,
            ).into(),
            DiagnosticPayload::MemoryAssignInsteadOfLassign(d) => format!(
                "use `<=` to write memory {} (a memory write commits on the clock edge)",
                d.component,
            ).into(),
            DiagnosticPayload::MemoryUsedWithoutIndex(d) => format!(
                "memory {} must be indexed: `{}[dyn i]` or `{}[c]`",
                d.component, d.component, d.component,
            ).into(),
            DiagnosticPayload::IndexedDriverNotMemory(d) => format!(
                "indexed driver target {} is not a memory",
                d.target,
            ).into(),
            DiagnosticPayload::MemoryOnRegionClockMismatch(d) => format!(
                "`on` region in memory {} must name the memory's clock {}",
                d.component, d.clock,
            ).into(),
            DiagnosticPayload::MemoryOnRegionNonWrite(_) =>
                "only writes to the memory are allowed inside an `on` region".into(),
            DiagnosticPayload::MemoryInitialUnsupported(d) => format!(
                "`initial` is not supported on memory {}; initialize with @image/@image_hex instead",
                d.component,
            ).into(),

            DiagnosticPayload::MemoryImageTooLong(d) => format!(
                "memory image {} holds more words than the declared depth {}",
                d.path, d.depth,
            ).into(),
            DiagnosticPayload::MemoryImageNotSupported(d) => format!(
                "memory image for {} not supported: {}",
                d.component, d.reason,
            ).into(),
            DiagnosticPayload::MemoryImageNoinitial(d) => format!(
                "memory image initialization for {} is disallowed on `@noinitial` platform {} (reachable via {})",
                d.component,
                d.platform,
                d.path.iter().map(|m| m.to_str_lossy().into_owned()).collect::<Vec<_>>().join(" -> "),
            ).into(),
            DiagnosticPayload::MemoryStyleInvalid(d) => format!(
                "unknown @memory_style value \"{}\" for memory {}; expected \"block\" or \"ff\"",
                d.value, d.component,
            ).into(),
            DiagnosticPayload::MemoryStyleBlockAsyncRead(d) => format!(
                "memory {} is @memory_style(\"block\"), but block RAM cannot serve combinational reads; it is read combinationally by {}",
                d.component,
                d.readers.iter().map(|r| format!("'{}'", r)).collect::<Vec<_>>().join(", "),
            ).into(),
            DiagnosticPayload::DriverForSink(d) => format!("Driver for sink {}", d.target).into(),
            DiagnosticPayload::UnresolvedComponent(d) => format!("Unresolved component {}", d.path).into(),
            DiagnosticPayload::ItNotInItBlock => "'it' used outside of an it block".into(),
            DiagnosticPayload::NotIt(d) => {
                format!(
                    "'{}' should be written as 'it' inside of this driver block",
                    d.component,
                ).into()
            }
            DiagnosticPayload::Internal(d) => {
                format!("Internal compiler error: {}", d.message).into()
            }
            DiagnosticPayload::IrrelevantDriverBlock(d) => {
                format!(
                    "Driver block for '{}' is irrelevant: it makes no use of 'it'",
                    d.component,
                ).into()
            }
            DiagnosticPayload::NetReadWithoutTap(d) => {
                format!(
                    "{} is not guaranteed to have a value. Use `tap {}` to assert it will.",
                    d.source,
                    d.source,
                ).into()
            }
            DiagnosticPayload::TapNotOnNet(d) => {
                format!(
                    "`tap` may only be applied to a `bus` or `net`: {} is neither",
                    d.source,
                ).into()
            }
            DiagnosticPayload::UnresolvedCtor(d) => format!("Unresolved constructor {}", d.ctor).into(),
            DiagnosticPayload::UnusedSource(d) => format!("Unused signal {}", d.path).into(),
            DiagnosticPayload::ReadFromSink(d) => format!("Read from sink {}", d.path).into(),
            DiagnosticPayload::UnfilledHole(d) => {
                let name = if let Some(name) = &d.name {
                    name.as_bstr()
                } else {
                    BStr::new("?")
                };
                if let Some(typ) = &d.typ {
                    format!("Unfilled hole: {name} : {typ}").into()
                } else {
                    format!("Unfilled hole: {name}").into()
                }
            }
            DiagnosticPayload::ModuleCycle(d) => {
                let cycle = d
                    .module_cycle
                    .iter()
                    .map(|m| m.to_string())
                    .collect::<Vec<_>>();
                format!("Module cycle: {}", cycle.join(", ")).into()
            }
            DiagnosticPayload::UnresolvedMethod(d) => format!("Unresovled method: {} on type {}", d.method, d.subject_typ).into(),
            DiagnosticPayload::WrongType(d) => {
                format!(
                    "Wrong type: Expected {} but found {}",
                    d.expected, d.actual,
                ).into()
            }
            DiagnosticPayload::Unknown(d) => d.message.to_string().into(),
            DiagnosticPayload::DoesntFit(d) => {
                format!(
                    "Value doesn't fit: {} is a {}-bit value, but literal is type builtin::Word[{}]",
                    d.value, d.minwidth, d.width,
                ).into()
            }
            DiagnosticPayload::NotWordType(d) => format!("Expected type {} which is not a Word type", d.typ).into(),
            DiagnosticPayload::CantInfer => "Can't infer".into(),
            DiagnosticPayload::WrongArgCount => "Wrong arg count".into(),
            DiagnosticPayload::CantTruncate(d) => {
                format!(
                    "Cannot truncate Word[{}] to the larger type Word[{}]",
                    d.source_width, d.target_width,
                ).into()
            }
            DiagnosticPayload::Todo(d) => format!("TODO: {}", d.message).into(),
            DiagnosticPayload::MatchNotExhaustive(d) => {
                format!(
                    "Non-exhaustive match on {}: not covered: {}",
                    d.subject_typ, d.missing,
                ).into()
            }
            DiagnosticPayload::MatchOverlappingArm(d) => format!("Overlapping match arm: {}", d.overlap).into(),
            DiagnosticPayload::MatchRedundantElse => "Redundant else arm: all values are already covered".into(),
            DiagnosticPayload::MatchMultipleElse => "Multiple else arms in match".into(),
            DiagnosticPayload::MatchElseNotLast => "else arm must be the last arm of the match".into(),
            DiagnosticPayload::InvalidDocstring(d) => {
                format!(
                    "Invalid docstring: content must start with a space, got {:?}",
                    d.content,
                ).into()
            }
            DiagnosticPayload::EnumUnknownWidth => "Enum type's first enumerant does not have an inferrable width. Add an explicit width, e.g. `= 0wN`.".into(),
            DiagnosticPayload::DuplicateEnumValue(d) => {
                format!(
                    "Duplicate enum value: enumerants of {} share value {}",
                    d.enum_name, d.value,
                ).into()
            }
            DiagnosticPayload::EnumPartiallySpecified(d) => {
                format!(
                    "Enum type {} specifies values for some but not all enumerants. Either give every enumerant a value, or none (which defaults to one-hot encoding).",
                    d.enum_name,
                ).into()
            }
            DiagnosticPayload::EnumPayloadEnumerant(d) => {
                format!(
                    "Enumerant {} of enum type {} carries parameters. Enum types cannot have payload enumerants; declare a union type with constructor variants instead.",
                    d.enumerant_name, d.enum_name,
                ).into()
            }
            DiagnosticPayload::InvalidWordIndexWidth(d) => {
                format!(
                    "Invalid word index width: Word[{}] indexed by Word[{}] requires {} == 2^{}",
                    d.array_width, d.index_width, d.array_width, d.index_width,
                ).into()
            }
            DiagnosticPayload::IndexOutOfBounds(d) => {
                format!(
                    "Bit index {} out of bound for Word[{}]",
                    d.index, d.array_width,
                ).into()
            }
            DiagnosticPayload::IndexRangeOutOfBounds(d) => {
                format!(
                    "Bit range {}..{} out of bounds for Word[{}]",
                    d.index_hi, d.index_lo, d.array_width,
                ).into()
            }
            DiagnosticPayload::InvalidIndexRange(d) => {
                format!(
                    "Invalid bit range {}..{}: upper bound must be greater than or equal to lower bound",
                    d.index_hi, d.index_lo,
                ).into()
            }
            DiagnosticPayload::IndexNotWordType(d) => format!("Expected a Word type: {}", d.typ).into(),
            DiagnosticPayload::EmptyDriverBlock => "Empty driver block".into(),
            DiagnosticPayload::ArmBlockNeedsArrow => {
                "For expression-based conditionals, use `=>` instead of `{ ... }`".into()
            }
            DiagnosticPayload::ArmNeedsBlock => {
                "For statement-based conditionals, use `{ ... }` instead of `=>`".into()
            }
            DiagnosticPayload::LetBlockNeedsArrow => {
                "For a `let` used as an expression, use `=>` instead of `{ ... }`".into()
            }
            DiagnosticPayload::LetArrowNeedsBlock => {
                "For a `let` used as a statement, use `{ ... }` instead of `=>`".into()
            }
            DiagnosticPayload::BlockAsExpression => {
                "A block cannot be used as an expression: `{ ... }` produces no value. Use `=>` to produce a value here.".into()
            }
            DiagnosticPayload::RedundantUnused(d) => format!("Redundant `unused`: {}", d.path).into(),
            DiagnosticPayload::UnusedButUsed(d) => format!("Marked `unused` but used: {}", d.path).into(),
            DiagnosticPayload::UnusedOnSink(d) => format!("`unused` on outgoing {}", d.path).into(),
            DiagnosticPayload::UnusedOnOutgoingWire(d) =>
                format!("Marked `unused` but declared `outgoing wire`: {}", d.path).into(),
            DiagnosticPayload::RedundantDriver(d) => format!("Redundant driver: {}", d.path).into(),
            DiagnosticPayload::InitialForNonReg(d) => {
                format!("initial targets non-register component {}", d.target).into()
            }
            DiagnosticPayload::InitialMultiple(d) => {
                format!("multiple initial statements for register {}", d.target).into()
            }
            DiagnosticPayload::InitialInsideIfMatch(d) => {
                format!(
                    "initial statement for {} must not appear inside an if/match block",
                    d.target,
                ).into()
            }
            DiagnosticPayload::InitialNotConstant(d) => {
                format!(
                    "initial value for {} must be a constant clock-domain expression",
                    d.target,
                ).into()
            }
            DiagnosticPayload::InitialNoinitialPlatform(d) => {
                let path = d
                    .path
                    .iter()
                    .map(|module| module.to_string())
                    .collect::<Vec<_>>()
                    .join(" ");
                format!(
                    "initial statement appears in platform {} with @noinitial: {}",
                    d.platform,
                    path,
                ).into()
            }
            DiagnosticPayload::CombinationalLoop(d) => {
                format!(
                    "Combinational loop detected: {}",
                    d.components
                        .iter()
                        .map(|c| String::from_utf8_lossy(c).into_owned())
                        .collect::<Vec<_>>()
                        .join(" -> "),
                ).into()
            }
            DiagnosticPayload::DependsonCycle(d) => {
                format!(
                    "Cycle in the `dependson` relation: {}",
                    d.components
                        .iter()
                        .map(|c| String::from_utf8_lossy(c).into_owned())
                        .collect::<Vec<_>>()
                        .join(" -> "),
                ).into()
            }
            DiagnosticPayload::DependsonBadCarrier(d) => {
                format!(
                    "`dependson` is not allowed on `{}`: {}",
                    d.component, d.reason,
                ).into()
            }
            DiagnosticPayload::DependsonBadEntry(d) => {
                format!(
                    "Bad `dependson` entry `{}`: {}",
                    d.entry, d.reason,
                ).into()
            }
            DiagnosticPayload::DependsonUndeclared(d) => {
                format!(
                    "`{}` could combinationally depend on `{}` but does not declare it; add `{}` to `{}`'s `dependson`",
                    d.port, d.missing, d.missing, d.port,
                ).into()
            }
            DiagnosticPayload::DependsonUnused(d) => {
                format!(
                    "Unused `dependson`: `{}` declares it may depend on `{}` but does not",
                    d.port, d.entry,
                ).into()
            }
            DiagnosticPayload::WhereNotIt(d) => {
                format!(
                    "'{}' should be written as 'it' in a `where` clause",
                    d.carrier,
                ).into()
            }
            DiagnosticPayload::ExpectedPlatform(d) => format!("Expected a platform: {} is not a platform", d.item).into(),
            DiagnosticPayload::PlatformMissingPort(d) => format!("Module is missing port {} required by platform {}", d.port, d.platform).into(),
            DiagnosticPayload::DriveUndeclaredPlatformPort(d) => format!("`{}` is declared in platform `{}`, but not declared in this module; declare it explicitly to drive it", d.port, d.platform).into(),
            DiagnosticPayload::UseUndeclaredPlatformPort(d) => format!("`{}` is declared in platform `{}`, but not declared in this module; declare it explicitly to use it", d.port, d.platform).into(),
            DiagnosticPayload::PlatformExtraPort(d) => format!("Module has port {} which platform {} does not declare", d.port, d.platform).into(),
            DiagnosticPayload::DefaultOutsidePlatformPort(d) => format!("`default` on outgoing port {} is only allowed in a platform definition", d.port).into(),
            DiagnosticPayload::UnknownAnnotation(d) => format!("Unknown annotation '@{}'", d.name.to_str_lossy()).into(),
            DiagnosticPayload::PlatformPortDirMismatch(d) => {
                format!(
                    "Port {} has direction {:?} but platform expects {:?}",
                    d.port, d.actual, d.expected,
                ).into()
            }
            DiagnosticPayload::PlatformPortTypeMismatch(d) => {
                format!(
                    "Port {} has type {} but platform expects {}",
                    d.port, d.actual, d.expected,
                ).into()
            }
            DiagnosticPayload::PlatformWireRegPort(d) => {
                format!(
                    "Platform port {} is declared `outgoing {}`; platform ports must be declared plain `outgoing`",
                    d.port, d.declared.to_str_lossy(),
                ).into()
            }
            DiagnosticPayload::NotYetImplemented(d) => {
                format!("Not yet implemented: {}", d.feature).into()
            }
            DiagnosticPayload::ExtModGenerics(d) => {
                format!(
                    "ext mod {} cannot have generics: ext mods do not support type parameters \
                     (use @parameter annotations instead)",
                    d.item,
                ).into()
            }
            DiagnosticPayload::NotPub(d) => {
                format!(
                    "`{}` is not pub in package `{}`; mark it `pub` to reference it from other packages",
                    d.item,
                    d.package,
                ).into()
            }
            DiagnosticPayload::ReferencedWhileNotPub(d) => {
                format!(
                    "`{}` is not pub but referenced from package `{}`",
                    d.item,
                    d.referencing_package,
                ).into()
            }
            DiagnosticPayload::PlatformNotPub(d) => {
                format!(
                    "Platform `{}` is not pub: the public interface surface area of `{}` is not all pub",
                    d.platform,
                    d.moddef,
                ).into()
            }
            DiagnosticPayload::UnusedNonPub(d) => {
                format!(
                    "Item `{}` is unused and not `pub`",
                    d.item,
                ).into()
            }
            DiagnosticPayload::TopNotPub(d) => {
                format!(
                    "Top module {} must be `pub`",
                    d.item,
                ).into()
            }
            DiagnosticPayload::TypeNotPub(d) => {
                format!(
                    "`{}` is not pub: the public surface of `{}` must be transitively pub",
                    d.typ,
                    d.owner,
                ).into()
            }
            DiagnosticPayload::TopGenerics(d) => {
                format!(
                    "top module {} cannot have generic parameters: a top module must be a concrete instantiation",
                    d.item,
                ).into()
            }
            DiagnosticPayload::SocketConnectMismatch(d) => {
                format!(
                    "Cannot connect {} to {}: mismatched socket instantiations",
                    d.lhs, d.rhs,
                ).into()
            }
            DiagnosticPayload::TypeArgCount(d) => {
                format!(
                    "Type {} takes {} type argument{}, but {} {} given",
                    d.typ,
                    d.expected,
                    if d.expected == 1 { "" } else { "s" },
                    d.actual,
                    if d.actual == 1 { "was" } else { "were" },
                ).into()
            }
            DiagnosticPayload::TypeArgKind(d) => {
                format!(
                    "Type argument mismatch: parameter {} of {} expects {}, but found {}",
                    d.param, d.typ, d.expected, d.actual,
                ).into()
            }
            DiagnosticPayload::UnknownKind(d) => {
                format!(
                    "Unknown kind {}: generic parameters must be declared as `: Type` or `: Nat`",
                    d.kind,
                ).into()
            }
            DiagnosticPayload::CtorRequiresArgs(d) => {
                format!(
                    "Ctor {} requires arguments: use @{}(...)",
                    d.ctor, d.ctor,
                ).into()
            }
            DiagnosticPayload::PatCtorArity(d) => {
                format!(
                    "Pattern @{} has wrong number of arguments: expected {}, but found {}",
                    d.ctor, d.expected, d.actual,
                ).into()
            }
            DiagnosticPayload::PatternAscriptionMismatch(d) => {
                format!(
                    "Pattern variable {} is ascribed type {}, but the matched value has type {}",
                    d.var, d.ascribed, d.actual,
                ).into()
            }
        }
    }

    /// A stable code string identifying the diagnostic's payload
    /// variant ("UnusedImport", "WrongDriverType", ...).  Published by
    /// `vir-ls` as the LSP diagnostic `code` so editors can filter,
    /// suppress, or key quickfixes off it; the spelling is the
    /// `DiagnosticPayload` variant name and must stay stable across
    /// refactors (payload shapes may change; codes may not).
    pub fn code(&self) -> &'static str {
        match &self.payload {
            DiagnosticPayload::SyntaxError(_) => "SyntaxError",
            DiagnosticPayload::FormattingError(_) => "FormattingError",
            DiagnosticPayload::ImportCycle(_) => "ImportCycle",
            DiagnosticPayload::UnresolvedImportError(_) => "UnresolvedImportError",
            DiagnosticPayload::DuplicateImport(_) => "DuplicateImport",
            DiagnosticPayload::UnusedImport(_) => "UnusedImport",
            DiagnosticPayload::PackageNotImported(_) => "PackageNotImported",
            DiagnosticPayload::DuplicateItem(_) => "DuplicateItem",
            DiagnosticPayload::BuiltinOutsideBuiltinPackage(_) => "BuiltinOutsideBuiltinPackage",
            DiagnosticPayload::BuiltinNameShadow(_) => "BuiltinNameShadow",
            DiagnosticPayload::DuplicateSlot(_) => "DuplicateSlot",
            DiagnosticPayload::UnresolvedPackage(_) => "UnresolvedPackage",
            DiagnosticPayload::InvalidPackageName(_) => "InvalidPackageName",
            DiagnosticPayload::UnresolvedItem(_) => "UnresolvedItem",
            DiagnosticPayload::UnresolvedType(_) => "UnresolvedType",
            DiagnosticPayload::MissingOnClause(_) => "MissingOnClause",
            DiagnosticPayload::RedundantOnClause(_) => "RedundantOnClause",
            DiagnosticPayload::DomainMismatch(_) => "DomainMismatch",
            DiagnosticPayload::MissingDomainClause(_) => "MissingDomainClause",
            DiagnosticPayload::AsyncRegister(_) => "AsyncRegister",
            DiagnosticPayload::UnstorableRegType(_) => "UnstorableRegType",
            DiagnosticPayload::FlexibleInstanceClockConflict(_) => "FlexibleInstanceClockConflict",
            DiagnosticPayload::DriverDomainMismatch(_) => "DriverDomainMismatch",
            DiagnosticPayload::ConditionalClockDriver(_) => "ConditionalClockDriver",
            DiagnosticPayload::GuardedClockDriver(_) => "GuardedClockDriver",
            DiagnosticPayload::MissingClockDependson(_) => "MissingClockDependson",
            DiagnosticPayload::WrongDriverType(_) => "WrongDriverType",
            DiagnosticPayload::NoRegDrivers(_) => "NoRegDrivers",
            DiagnosticPayload::NoDrivers(_) => "NoDrivers",
            DiagnosticPayload::MultipleDrivers(_) => "MultipleDrivers",
            DiagnosticPayload::MemoryElementNotPowerOf2Word(_) => "MemoryElementNotPowerOf2Word",
            DiagnosticPayload::MemoryDepthNotLiteral(_) => "MemoryDepthNotLiteral",
            DiagnosticPayload::MemoryDepthNotPowerOf2(_) => "MemoryDepthNotPowerOf2",
            DiagnosticPayload::MemoryIndexWidth(_) => "MemoryIndexWidth",
            DiagnosticPayload::MemoryIndexOutOfRange(_) => "MemoryIndexOutOfRange",
            DiagnosticPayload::MemoryWriteOutsideOnRegion(_) => "MemoryWriteOutsideOnRegion",
            DiagnosticPayload::OverlappingMemoryWrites(_) => "OverlappingMemoryWrites",
            DiagnosticPayload::MemoryAssignInsteadOfLassign(_) => "MemoryAssignInsteadOfLassign",
            DiagnosticPayload::MemoryUsedWithoutIndex(_) => "MemoryUsedWithoutIndex",
            DiagnosticPayload::IndexedDriverNotMemory(_) => "IndexedDriverNotMemory",
            DiagnosticPayload::MemoryOnRegionClockMismatch(_) => "MemoryOnRegionClockMismatch",
            DiagnosticPayload::MemoryOnRegionNonWrite(_) => "MemoryOnRegionNonWrite",
            DiagnosticPayload::MemoryInitialUnsupported(_) => "MemoryInitialUnsupported",
            DiagnosticPayload::MemoryImageTooLong(_) => "MemoryImageTooLong",
            DiagnosticPayload::MemoryImageNotSupported(_) => "MemoryImageNotSupported",
            DiagnosticPayload::MemoryImageNoinitial(_) => "MemoryImageNoinitial",
            DiagnosticPayload::MemoryStyleInvalid(_) => "MemoryStyleInvalid",
            DiagnosticPayload::MemoryStyleBlockAsyncRead(_) => "MemoryStyleBlockAsyncRead",
            DiagnosticPayload::NetReadWithoutTap(_) => "NetReadWithoutTap",
            DiagnosticPayload::TapNotOnNet(_) => "TapNotOnNet",
            DiagnosticPayload::DriverForSink(_) => "DriverForSink",
            DiagnosticPayload::UnresolvedComponent(_) => "UnresolvedComponent",
            DiagnosticPayload::NotIt(_) => "NotIt",
            DiagnosticPayload::Internal(_) => "Internal",
            DiagnosticPayload::IrrelevantDriverBlock(_) => "IrrelevantDriverBlock",
            DiagnosticPayload::UnresolvedCtor(_) => "UnresolvedCtor",
            DiagnosticPayload::UnusedSource(_) => "UnusedSource",
            DiagnosticPayload::ReadFromSink(_) => "ReadFromSink",
            DiagnosticPayload::UnfilledHole(_) => "UnfilledHole",
            DiagnosticPayload::ModuleCycle(_) => "ModuleCycle",
            DiagnosticPayload::UnresolvedMethod(_) => "UnresolvedMethod",
            DiagnosticPayload::WrongType(_) => "WrongType",
            DiagnosticPayload::Unknown(_) => "Unknown",
            DiagnosticPayload::DoesntFit(_) => "DoesntFit",
            DiagnosticPayload::NotWordType(_) => "NotWordType",
            DiagnosticPayload::CantTruncate(_) => "CantTruncate",
            DiagnosticPayload::Todo(_) => "Todo",
            DiagnosticPayload::MatchNotExhaustive(_) => "MatchNotExhaustive",
            DiagnosticPayload::MatchOverlappingArm(_) => "MatchOverlappingArm",
            DiagnosticPayload::InvalidDocstring(_) => "InvalidDocstring",
            DiagnosticPayload::DuplicateEnumValue(_) => "DuplicateEnumValue",
            DiagnosticPayload::EnumPartiallySpecified(_) => "EnumPartiallySpecified",
            DiagnosticPayload::IndexOutOfBounds(_) => "IndexOutOfBounds",
            DiagnosticPayload::IndexRangeOutOfBounds(_) => "IndexRangeOutOfBounds",
            DiagnosticPayload::InvalidIndexRange(_) => "InvalidIndexRange",
            DiagnosticPayload::InvalidWordIndexWidth(_) => "InvalidWordIndexWidth",
            DiagnosticPayload::IndexNotWordType(_) => "IndexNotWordType",
            DiagnosticPayload::RedundantUnused(_) => "RedundantUnused",
            DiagnosticPayload::UnusedButUsed(_) => "UnusedButUsed",
            DiagnosticPayload::UnusedOnSink(_) => "UnusedOnSink",
            DiagnosticPayload::UnusedOnOutgoingWire(_) => "UnusedOnOutgoingWire",
            DiagnosticPayload::RedundantDriver(_) => "RedundantDriver",
            DiagnosticPayload::InitialForNonReg(_) => "InitialForNonReg",
            DiagnosticPayload::InitialMultiple(_) => "InitialMultiple",
            DiagnosticPayload::InitialInsideIfMatch(_) => "InitialInsideIfMatch",
            DiagnosticPayload::InitialNotConstant(_) => "InitialNotConstant",
            DiagnosticPayload::InitialNoinitialPlatform(_) => "InitialNoinitialPlatform",
            DiagnosticPayload::CombinationalLoop(_) => "CombinationalLoop",
            DiagnosticPayload::DependsonCycle(_) => "DependsonCycle",
            DiagnosticPayload::DependsonBadCarrier(_) => "DependsonBadCarrier",
            DiagnosticPayload::DependsonBadEntry(_) => "DependsonBadEntry",
            DiagnosticPayload::DependsonUndeclared(_) => "DependsonUndeclared",
            DiagnosticPayload::DependsonUnused(_) => "DependsonUnused",
            DiagnosticPayload::WhereNotIt(_) => "WhereNotIt",
            DiagnosticPayload::ImportNotAtTopError => "ImportNotAtTopError",
            DiagnosticPayload::ItNotInItBlock => "ItNotInItBlock",
            DiagnosticPayload::CantInfer => "CantInfer",
            DiagnosticPayload::WrongArgCount => "WrongArgCount",
            DiagnosticPayload::MatchRedundantElse => "MatchRedundantElse",
            DiagnosticPayload::MatchMultipleElse => "MatchMultipleElse",
            DiagnosticPayload::MatchElseNotLast => "MatchElseNotLast",
            DiagnosticPayload::EnumUnknownWidth => "EnumUnknownWidth",
            DiagnosticPayload::EnumPayloadEnumerant(_) => "EnumPayloadEnumerant",
            DiagnosticPayload::EmptyDriverBlock => "EmptyDriverBlock",
            DiagnosticPayload::ArmBlockNeedsArrow => "ArmBlockNeedsArrow",
            DiagnosticPayload::ArmNeedsBlock => "ArmNeedsBlock",
            DiagnosticPayload::LetBlockNeedsArrow => "LetBlockNeedsArrow",
            DiagnosticPayload::LetArrowNeedsBlock => "LetArrowNeedsBlock",
            DiagnosticPayload::BlockAsExpression => "BlockAsExpression",
            DiagnosticPayload::ExpectedPlatform(_) => "ExpectedPlatform",
            DiagnosticPayload::PlatformMissingPort(_) => "PlatformMissingPort",
            DiagnosticPayload::DriveUndeclaredPlatformPort(_) => "DriveUndeclaredPlatformPort",
            DiagnosticPayload::UseUndeclaredPlatformPort(_) => "UseUndeclaredPlatformPort",
            DiagnosticPayload::PlatformExtraPort(_) => "PlatformExtraPort",
            DiagnosticPayload::PlatformPortDirMismatch(_) => "PlatformPortDirMismatch",
            DiagnosticPayload::PlatformPortTypeMismatch(_) => "PlatformPortTypeMismatch",
            DiagnosticPayload::PlatformWireRegPort(_) => "PlatformWireRegPort",
            DiagnosticPayload::DefaultOutsidePlatformPort(_) => "DefaultOutsidePlatformPort",
            DiagnosticPayload::UnknownAnnotation(_) => "UnknownAnnotation",
            DiagnosticPayload::NotYetImplemented(_) => "NotYetImplemented",
            DiagnosticPayload::ExtModGenerics(_) => "ExtModGenerics",
            DiagnosticPayload::NotPub(_) => "NotPub",
            DiagnosticPayload::ReferencedWhileNotPub(_) => "ReferencedWhileNotPub",
            DiagnosticPayload::PlatformNotPub(_) => "PlatformNotPub",
            DiagnosticPayload::UnusedNonPub(_) => "UnusedNonPub",
            DiagnosticPayload::TypeNotPub(_) => "TypeNotPub",
            DiagnosticPayload::TopNotPub(_) => "TopNotPub",
            DiagnosticPayload::TopGenerics(_) => "TopGenerics",
            DiagnosticPayload::SocketConnectMismatch(_) => "SocketConnectMismatch",
            DiagnosticPayload::TypeArgCount(_) => "TypeArgCount",
            DiagnosticPayload::TypeArgKind(_) => "TypeArgKind",
            DiagnosticPayload::UnknownKind(_) => "UnknownKind",
            DiagnosticPayload::CtorRequiresArgs(_) => "CtorRequiresArgs",
            DiagnosticPayload::PatCtorArity(_) => "PatCtorArity",
            DiagnosticPayload::PatternAscriptionMismatch(_) => "PatternAscriptionMismatch",
        }
    }

    pub fn level(&self) -> DiagnosticLevel {
        match self.payload {
            DiagnosticPayload::NoRegDrivers(_)
            | DiagnosticPayload::NotIt(_)
            | DiagnosticPayload::IrrelevantDriverBlock(_)
            | DiagnosticPayload::UnusedSource(_)
            | DiagnosticPayload::ReadFromSink(_)
            | DiagnosticPayload::UnfilledHole(_)
            | DiagnosticPayload::EmptyDriverBlock
            | DiagnosticPayload::RedundantDriver(_)
            | DiagnosticPayload::DependsonUnused(_)
            | DiagnosticPayload::WhereNotIt(_)
            | DiagnosticPayload::RedundantOnClause(_)
            | DiagnosticPayload::UnusedOnOutgoingWire(_)
            | DiagnosticPayload::ReferencedWhileNotPub(_)
            | DiagnosticPayload::MemoryAssignInsteadOfLassign(_)
            | DiagnosticPayload::UnusedNonPub(_)
            | DiagnosticPayload::UnusedImport(_)
            | DiagnosticPayload::GuardedClockDriver(_) => DiagnosticLevel::Warning,
            DiagnosticPayload::Todo(_) => DiagnosticLevel::Info,
            _ => DiagnosticLevel::Error,
        }
    }
}

impl std::fmt::Display for DiagnosticLevel {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        let name = match self {
            DiagnosticLevel::Error => "Error",
            DiagnosticLevel::Warning => "Warning",
            DiagnosticLevel::Info => "Info",
        };
        write!(f, "{name}")
    }
}

macro_rules! from_diagnostic {
    ($($t:ident),* $(,)?) => {
        $(
            impl From<$t> for DiagnosticPayload {
                fn from(d: $t) -> Self {
                    Self::$t(d)
                }
            }
        )*
    };
}

from_diagnostic! {
    SyntaxError, FormattingError, ImportCycle, UnresolvedImportError, DuplicateImport, DuplicateItem,
    BuiltinOutsideBuiltinPackage, BuiltinNameShadow,
    DuplicateSlot, UnresolvedPackage, InvalidPackageName, UnresolvedItem, UnresolvedType, MissingOnClause,
    PackageNotImported,
    RedundantOnClause, WrongDriverType, NoRegDrivers, NoDrivers, MultipleDrivers,
    ConditionalClockDriver, GuardedClockDriver, MissingClockDependson,
    MemoryElementNotPowerOf2Word, MemoryDepthNotLiteral, MemoryDepthNotPowerOf2, MemoryIndexWidth,
    MemoryIndexOutOfRange, MemoryWriteOutsideOnRegion, OverlappingMemoryWrites,
    MemoryAssignInsteadOfLassign, MemoryUsedWithoutIndex, IndexedDriverNotMemory,
    MemoryOnRegionClockMismatch, MemoryOnRegionNonWrite, MemoryInitialUnsupported,
    MemoryImageTooLong, MemoryImageNotSupported,
    MemoryImageNoinitial,
    MemoryStyleInvalid, MemoryStyleBlockAsyncRead,
    NetReadWithoutTap, TapNotOnNet,
    DriverForSink, UnresolvedComponent, NotIt, IrrelevantDriverBlock, UnresolvedCtor, UnusedSource, ReadFromSink,
    Internal,
    UnfilledHole, ModuleCycle, UnresolvedMethod, WrongType, Unknown, DoesntFit, NotWordType,
    CantTruncate, Todo, MatchNotExhaustive, MatchOverlappingArm, InvalidDocstring,
    DuplicateEnumValue, EnumPartiallySpecified, EnumPayloadEnumerant, IndexOutOfBounds, IndexRangeOutOfBounds, InvalidIndexRange,
    InvalidWordIndexWidth, IndexNotWordType, RedundantUnused, RedundantDriver, UnusedButUsed,
    UnusedOnSink, UnusedOnOutgoingWire,
    CombinationalLoop, DependsonCycle, DependsonBadCarrier, DependsonBadEntry,
    DependsonUndeclared, DependsonUnused, WhereNotIt,
    InitialForNonReg, InitialMultiple, InitialInsideIfMatch, InitialNotConstant, InitialNoinitialPlatform,
    ExpectedPlatform, PlatformMissingPort, PlatformExtraPort, PlatformPortDirMismatch,
    DriveUndeclaredPlatformPort, UseUndeclaredPlatformPort,
    PlatformPortTypeMismatch, PlatformWireRegPort, DefaultOutsidePlatformPort, UnknownAnnotation, NotYetImplemented, TypeArgCount,
    TypeArgKind, UnknownKind,
    CtorRequiresArgs, PatCtorArity, PatternAscriptionMismatch, ExtModGenerics, NotPub, ReferencedWhileNotPub, PlatformNotPub, UnusedNonPub, TypeNotPub, TopNotPub, TopGenerics, SocketConnectMismatch,
    UnusedImport,
    DomainMismatch, MissingDomainClause, AsyncRegister, UnstorableRegType, DriverDomainMismatch,
    FlexibleInstanceClockConflict,
}
