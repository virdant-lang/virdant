# Diagnostics

Cheat sheet mapping `vir check` diagnostics to cause and fix.

* Run `vir check` early and often. Errors fail the build; warnings do not.
* Message fragments below are quoted from `tests/errors/**` and `tests/warnings/**`.
  When docs and tests disagree, the tests win.
* Families mirror the directories under `tests/errors/`.

## Errors

### add_carry

* `+.` / `-.` (add-with-carry / subtract-with-borrow) require operands of the
  *same* width, and yield `Word[n+1]` (the extra top bit is the carry/borrow).
  See ./literals-and-builtins.md for operator details.
* Message: `Expected Word[4] but found Word[5]` (pointed at the driver).
* Assign the `+.` result to a `Word[n+1]` target; use plain `+` / `-` when you
  want a same-width wrapped result.

```virdant
pub mod AddCarry {
    incoming a : Word[4]
    incoming b : Word[4]
    // BAD:    outgoing out : Word[4] { it := a +. b }
    //   => "Expected Word[4] but found Word[5]"
    outgoing out : Word[5] dependson a, b {
        it := a +. b
    }
}
```

### cycles

* `Combinational loop detected` — a cycle through continuous drivers
  (`x := y; y := z; z := x`). Break it with a `reg`.
* Loops are detected *through conditionals too*:
  * Drivers inside a `when` arm depend on the arm's guard: driving the guarded
    wire inside its own `when` arm is a loop.
  * Drivers inside a `match` arm depend on the match subject: driving the
    subject wire inside its own arm is a loop.
* ``Cycle in the `dependson` relation`` — a cycle in the declared `dependson`
  graph (ports, socket channels, submodule declarations). It is an error even
  if no real combinational path exists yet; trim a `dependson` entry or cut
  the path with a `reg`.
* `Module cycle: pkg::A, pkg::B` — module instantiation cycle (self-, mutual,
  or chained). Restructure so the instance graph is acyclic.

```virdant
// BAD: driver inside a `when` arm depends on the arm's guard.
mod WhenLoop {
    wire w : Bit
    if {
        when w {
            w := true   // "Combinational loop detected"
        }
    }
}

// BAD: driver inside a `match` arm depends on the match subject.
mod MatchLoop {
    wire w : Bit
    match w {
        with true {
            w := false  // "Combinational loop detected"
        }
        with false {
            w := true   // "Combinational loop detected"
        }
    }
}
```

### clocks

Clock-domain checking: every component and expression lives on a clock
domain (`clocked by <clock>`, `async`, or `constant`), derived from the
module's incoming clock ports. See ./driver-blocks.md and ./memory.md.

* `Domain mismatch: cannot combine clocked by `clk_a` with clocked by `clk_b``
  — two distinct clock domains were combined in one expression, connection
  (`:=:`), or conditional. Move the logic under one clock and cross clock
  domains through registers.
* ``Domain mismatch: cannot drive `r` (clocked by `clock`) with async`` —
  a clocked component (reg, memory, `on`-clauses component) was driven from
  an `async` or foreign-clock expression. Driver RHS, guards, and memory
  write index/data must all be on the target's clock (or `constant`).
* `` `w` is a clock and may only be driven by a reference to a clock: clocks
  are defined, not assigned`` — a Clock-typed component was driven by a
  computed expression (e.g. a `mux` over clocks). Clocks are identities:
  alias them with a plain reference (`w := clk_a`).
* ``outgoing clock `clk_out` is driven from `clk_in`; declare `dependson
  clk_in``` — an outgoing Clock port driven from an incoming clock must
  declare its provenance (`outgoing clk_out : Clock dependson clk_in`).
* ``Missing `on` or `async` clause for X: <reason>`` — in a module with
  zero or multiple clocks (or one marked `@unsafe_clocks`), every non-Clock
  component needs an explicit `on` or `async` clause; the reason spells out
  which case applies ("the module has multiple clocks", "the module has no
  clocks", "the module is marked `@unsafe_clocks`"). Socketdefs with
  multiple `Clock` channels report the same error with reason "the socket
  has multiple Clock channels".
* `` `r` cannot be `async`: registers and memories are clocked`` —
  `reg`/`outgoing reg`/`memory` may not be declared `async`.
* `` `r` cannot be a register: Clock is not a storable type`` (same for
  `Reset`) — a `reg` or `outgoing reg` may not be typed `Clock` or
  `Reset`: registers store data, while clocks and resets are identities
  wired through, never state.  Clock-typed *non*-registers (`incoming`
  clock ports, wires, socket channels) remain the way clocks flow.
* ``Instance `link` of a clockless module is used on both clocked by `clk_a`
  and clocked by `clk_b`; a clockless module resolves to a single domain per
  instantiation`` — a clock-polymorphic (zero-clock, no `async`) instance
  was touched by two different clocks. Instantiate it twice, once per clock.

### dependson

* `dependson` is a **declaration modifier only**; the old statement form
  (`clk_out dependson clk_in`) is gone:
  `Syntax Error: Unexpected token: "dependson"`.
* Entries must be the module's own `incoming` ports:
  * ``Bad `dependson` entry `X`: is not an `incoming` port of this module``
    (outgoing port, wire, or submodule path).
  * ``Bad `dependson` entry `X`: could not be resolved to an element of this module``.
* Carrier restriction — `dependson` is allowed **only** on `outgoing` and
  `outgoing wire`:
  * ``` `dependson` is not allowed on `X`: internal signals may not declare
    `dependson`; only `outgoing` and `outgoing wire` may ```
  * ``` `dependson` is not allowed on `X`: a registered output (`outgoing reg`)
    cannot change in the same cycle ```
  * ``` `dependson` is not allowed on `X`: `bus` is tristate; ... not yet supported ```
  * ``` `dependson` is not allowed on `X`: `incoming` ports may not declare `dependson` ```
* Socket channel lists: a channel may only `dependson` channels of the
  opposite direction word of the same socket, and vice versa:
  ``a `outgoing` channel may only `dependson` channels of the opposite direction word``
* `where` clauses on socket instance declarations (the moddef-local way to
  declare a driven channel's dependency on other sockets' channels or plain
  `incoming` ports — see ./dependson.md):
  * ``` `dependson` is not allowed on `X`: is not a driven channel of socket
    instance `Y`: a `forward` socket drives `outgoing` channels, not `incoming` ``` —
    the carrier named a receiving channel (or a nonexistent channel, or
    another socket instance: ``names socket `Z`, but this `where` clause is
    attached to socket instance `Y```).
  * ``` `dependson` is not allowed on `X`: declares the same channel in more
    than one `where` clause ```
  * ``Bad `dependson` entry `X`: is not a receiving channel or `incoming` port
    of this module`` — a `where` entry must be a plain `incoming` port or a
    receiving channel of one of the module's own socket instances; a driven
    channel, an outgoing port, or a submodule path is rejected.
* Exhaustiveness (under-declaration is an error, not just a style issue):
  `` `out` could combinationally depend on `inp` but does not declare it ``
  * The declared set must cover every `incoming` the port can combinationally
    reach — directly, through wires, through submodule port declarations, and
    through submodule socket obligations.
  * The same rule applies to every **driven socket channel**: its declared
    set is its socketdef obligations plus its `where` entries, and the check
    universe is every incoming component of the module (plain `incoming`
    ports and any socket instance's receiving channels). A drive gated on
    another socket's channel or on a plain `incoming` port without a `where`
    clause is this same error.
  * An absent list counts as empty; `outgoing reg` is exempt (registered
    outputs cannot change in the same cycle).
  * Declaring *too much* is only a warning (see Warnings, `` Unused `dependson` ``
    below).
* See the reference documentation ("The `dependson` List").

### drivers

* `Multiple drivers for X` — the same target is driven twice on one path:
  * Two plain drivers in the same scope.
  * Two drivers inside the *same* `when`/`with` arm.
  * Drivers in **separate** conditional blocks, even if the guards look
    complementary (`when reset { r <= true }` in one `if` plus
    `when !reset { r <= false }` in another `if` is still two drivers).
    Arms of the *same* `if`/`match` are one logical driver; a second
    standalone conditional is always a second driver.
* `No drivers for X` — every driveable target needs exactly one driver:
  outgoing ports and internal wires (`:=`), regs (`<=`), submodule/ext-mod
  `incoming` ports, socket sink channels when not `:=:`-connected.
* `Wrong driver type for X` — `<=` is only for `reg`/`outgoing reg`;
  `:=` for everything else.
* `Driver for sink X` — you drove a *source*: a submodule's `incoming` port
  from the parent, or the wrong socket side (a socket instance's driven
  channels are sources, its receiving channels are sinks). Set submodule
  inputs inside the instance's `it` block instead: `it.inp := ...`.
* `Missing on clause for reg X` — with zero or two-or-more clock sources a
  `reg` (or non-image `memory`) needs an explicit `on` clause. With exactly
  one clock the clause is optional (see the ``Redundant `on` clause``
  warning below). Clock sources include socket `Clock` channels and
  submodule clock outputs, not just declared `Clock` ports.
* ``Redundant `unused`: X`` — the same path marked `unused` twice (also when an
  it-block `unused it` aliases a later `unused r`).
* ``Marked `unused` but used: X`` — the marked component is read (directly or
  implicitly: a unique Clock is "used" by a reg relying on the implicit `on`
  clause). Remove the mark or stop reading it.
* `` `unused` on outgoing X `` — the module's own plain `outgoing` port is
  sink-only, so `unused` is meaningless there (`outgoing reg` / `outgoing
  wire` / submodule outgoing ports are fine: they are readable).
* `initial` errors:
  * `initial targets non-register component X`.
  * `initial value for X must be a constant clock-domain expression`.
  * `multiple initial statements for register X`.
  * `initial statement for X must not appear inside an if/match block`.
  * `Unresolved component X` for a bad target.

### match

* Non-exhaustive matches — cover every case or end with `else`:
  * `Non-exhaustive match on Bit: not covered: false`
  * `not covered: #Blue` (enum — one enumerant omitted)
  * `not covered: @Bar` (union — one constructor omitted)
  * `Non-exhaustive match` (Word subject — add `else` or cover all values)
* `Overlapping match arm: X` — a later arm covers an already-covered case:
  duplicate literal (`with true` twice, `with 0` twice, duplicate `@Foo`),
  or an open pattern (`with x`, `with ?`) shadowing or shadowed by
  anything.
* `else` placement:
  * `else arm must be the last arm of the match` (no `with` after `else`).
  * `Multiple else arms in match`.
  * `Redundant else arm` — every enumerant is already covered, so the `else`
    is unreachable; drop it.
* Arm pattern must match the subject's type:
  * Word pattern on an enum subject: `... which is not a Word type`.
  * Enumerant pattern on a Word subject: `PatEnumerant expects an enum type`.
  * Constructor pattern on a Word subject: `Unresolved constructor Foo`.
  * Bit pattern on an enum subject: `Wrong type`.
  * Unknown constructor name in a pattern:
    `Unresolved constructor Nope`.
* Payload-bearing constructors match with `@Some(x)`, never `#Some`.
* `Enumerant X of enum type Y carries parameters` — an enum type
  declared an enumerant with parameters (`Name(param : T)` or
  `Name(param : T) = value`). Enum types cannot have payload
  enumerants; declare a union type for payload-carrying variants.
* A ctor pattern needs exactly one sub-pattern per payload parameter,
  too few or too many:
  `Pattern @Bar has wrong number of arguments: expected 1, but found 0`.
  Bind or discard each payload with a name or `?`
  (`with @Bar(value)`, `with @Bar(?)`).
* Literal sub-patterns must fit the payload's type and width
  (`with @Val(1w8)` against a `Word[4]` payload:
  `Wrong type: Expected Word[4] but found Word[8]`).

### memory

The `memory` statement: shape, indexing, write-site, and image rules.  See
./memory.md for the full picture.

* `memory depth must be a power of 2, found N` — the bracketed depth must be
  a literal power of two; `memory mem[8 + 8]` is
  `memory depth must be a literal constant`.
* `memory element type must be `Word[n]` with n a power of 2, found T` — the
  element type must be `Word[n]` (`Bit` or `Word[12]` are rejected).
* `index into memory mem must be exactly Word[K] (depth 2^K), found T` — a
  dynamic index must have *exactly* the address width; narrow a wider
  address explicitly (`addr[4..0]`), never rely on truncation.
* `index N out of range for memory depth D` — a constant index past the
  last word.
* `memory mem must be indexed: `mem[dyn i]` or `mem[c]`` — a memory cannot
  be read whole or sliced; index it to a word first.
* `overlapping writes to memory mem` — two sibling `when` clauses with
  non-exclusive guards both write the memory and may collide in one cycle;
  use `when`/`else` or `match` arms instead.
* `write to memory mem outside a clocked write context` — a write outside an
  `on` region needs a resolvable clock (explicit clause or a single-Clock
  module), and a body with an `on` region keeps its writes inside it.
* `` `on` region in memory mem must name the memory's clock CLK`` — a body
  region's clock must be the memory's own clock slot.
* `only writes to the memory are allowed inside an `on` region` — reads and
  drivers of other components belong at the top level of the body.
* `indexed driver target X is not a memory` — indexed LHSes write memory
  words only.
* `Multiple drivers for mem` — a memory has exactly one write site (the
  existing multiple-drivers machinery).
* ``use `<=` to write memory mem`` (warning) — `:=` parses and writes but
  warns; a memory write commits on the clock edge.
* `initial` errors:
  * `` `initial` is not supported on memory mem; initialize with
    @image/@image_hex instead``.
* Image errors:
  * `memory image PATH holds more words than the declared depth D`.
  * `memory image for mem not supported: ...` (element widths above 64
    bits in v1, malformed hex lines).
  * `memory image initialization for mem is disallowed on `@noinitial`
    platform P` — images are gated exactly like `initial`.
  * An image memory may also declare a write site: the image words are
    its initial contents and writes commit on the clock edge.  Whether
    the combination is supported is a toolchain property, checked
    late-binding when a bitstream build resolves the FPGA family — not
    at `vir check` time.
* `@memory_style` errors (see ./memory.md#mapping-intent-memory_style):
  * `unknown @memory_style value "X" for memory mem; expected "block" or
    "ff"` — only `"block"` and `"ff"` are accepted (`"distributed"` is
    never emitted: it is a hard synthesis error on iCE40).
  * `memory mem is @memory_style("block"), but block RAM cannot serve
    combinational reads; it is read combinationally by ...` — `"block"`
    is rejected on a memory with combinational (`dependson`) read ports;
    drop the annotation or make the reads synchronous (read inside the
    memory's `on` region).

### naming

* File names must be valid package identifiers
  (`[_a-zA-Z][_a-zA-Z0-9]*`, snake_case). Hyphens are compile errors:
  `bad-name.vir: file name is not a valid package identifier`.
  Rename the file (e.g. `bad_name.vir`); the file stem is the package name.
* `Duplicate Item` — two same-named top-level items in one package (only the
  second is flagged). `Duplicate slot` — an enumerant repeated in an enum.
* `Unresolved import: X` — the imported package does not exist. Imports only
  accept identifiers, another reason file names cannot contain hyphens.
* `` Import `X` is unused `` (unused_import) — a package is imported but never
  referenced via a qualified name (`pkg::Item`); delete the import. Unresolved
  imports are exempt (they get the error above instead).
* `Unresolved type X` — a port/type annotation names a nonexistent type.
* `Unresolved component X` — a driver statement names a nonexistent target.
* `Unknown component X` — an expression references a nonexistent name,
  including bad submodule paths (`it.mem`, `it.carry`).
* `self` alone is the module itself, not a component; reading it is an
  error (see ./modules.md for the `self` keyword). `self.it` has no
  special error either: it fails like any other unknown member path.
* Let bindings do not pull unrelated names into scope; referencing anything
  not bound is `Unknown component X`.

### platforms

* Ports must match the platform exactly:
  * `Module has port X which platform P does not declare`.
  * `Module is missing port X required by platform P` (also for platform
    `outgoing` ports that have no `default`).
* `default` clauses:
  * ``` `default` on outgoing port X is only allowed in a platform definition ```
* Platform ports must be declared plain `outgoing` in the platform
  definition: `outgoing wire` or `outgoing reg` there is an error
  (``` Platform port X is declared `outgoing wire`; platform ports must
  be declared plain `outgoing` ```). A module bound by `for` may still
  realize a platform's plain `outgoing` port as `outgoing wire` or
  `outgoing reg` — the port match compares directions only.
  * A platform default whose type does not match the port is reported at the
    platform's expression (`Wrong type: Expected Word[4] but found Bit`).
  * A module may omit a defaulted platform port entirely, or declare and
    drive it — but driving a platform port it does *not* declare is an error:
    ``` `exit` is declared in platform `Virt`, but not declared in this
    module; declare it explicitly to drive it ```
* `@noinitial` platform (propagates through the whole instance hierarchy):
  `initial statement appears in platform Virt with @noinitial: top::Top top::Sub`
* Top modules must be concrete:
  `top module top::Fifo cannot have generic parameters`
  (`pub mod`s may be generic; tops may not).

### style

* `let` terminator — `{` means "performs", `=>` means "produces":
  * Statement-position `let` must end in `{ ... }`:
    ``For a `let` used as a statement, use `{ ... }` instead of `=>` ``
  * A statement `let` whose block contains only a bare expression is flagged
    the same way — use `=>` (or actually perform statements).
  * Chaining is legal in both positions: `let x = b if { ... }`.
* `if` / `match` arm style:
  * Expression position (right-hand side of a driver) must use `=>` arms:
    ``For expression-based conditionals, use `=>` instead of `{ ... }` ``
  * Statement position must use `{ ... }` driver blocks:
    ``For statement-based conditionals, use `{ ... }` instead of `=>` ``
* A block in expression position produces no value (reported by the
  typechecker; often when a `{ ... }` arm wraps a chained `let`, which
  the arm-style rule above exempts):
  ``A block cannot be used as an expression: `{ ... }` produces no value. Use `=>` to produce a value here. ``
  Rewrite the arm (or `let` body) to produce a value with `=>`.
* A braced chained scope producing a value is legal: an `if`/`match`/
  `let` that is the sole child of a `{ ... }` block which is itself an
  arm body or `let` body inherits that construct's position, so
  `with #Slt { if { when c => x else => y } }` checks as an expression.
* See ./control-flow.md for when to use which form.

### syntax

* `Syntax Error: Tabs are not allowed in Virdant. Use 4 spaces instead.`
  Tabs are dropped by the lexer, so a stray tab flags exactly once per line
  instead of cascading into parse errors. Never emit tabs; see
  ./coding-conventions.md.
* `Line must be indented by a multiple of 4 spaces` — every line holding a
  token starts at 0/4/8/... columns. Comment-only lines are exempt.
* `Doccomment must be followed by a space` — `//>Baz` and `//!>Bar` are
  invalid; write `//> Baz` / `//! Bar`.
* `Syntax Error` / `Unexpected token` — general parser errors (e.g. `@` in a
  type annotation). A valid module next to broken ones does not gain extra
  diagnostics from the breakage.

## Warnings

Warnings do not fail `vir check`, but an agent should treat them as work
items, not noise.

* ``Unused `dependson`: `out` declares it may depend on `inp` but does not``
  (dependson_unused) — trim the entry. `ext mod` declarations are exempt;
  applies to port lists and to `where`-clause entries on socket instance
  declarations alike.
* `'X' should be written as 'it' in a `where` clause` (where_clause) — a
  socket instance's `where` clause spelled its carrier as
  `<SOCKET>.<CHANNEL>`; write `it.<CHANNEL>` (see ./dependson.md).
* `Empty driver block` (empty_driver_block) — an it-block with no drivers;
  add a driver or delete the block.
* `No drivers for X` on a `reg`/`outgoing reg` (no_reg_drivers) — a register
  with no `<=` driver; a wire with no driver is an *error* instead.
* `'X' should be written as 'it' inside of this driver block` (not_it /
  not_it_initial) — inside a component's it-block, refer to the component as
  `it`, never by its own name (covers drivers, `initial`, and `unused`).
* Platform-synthesized ports (platform_ports_no_unused) — an omitted
  `incoming` platform port or defaulted `outgoing` port is synthesized and
  does *not* raise `Unused signal`; no `unused` bookkeeping needed for them.
* `Read from sink X` (read_from_sink) — reading an outgoing port, which can
  only be driven; restructure so the value flows forward.
* `Redundant driver: X` (redundant_driver) — `r <= r` (including `it <= it`
  and mixed `it`/explicit forms) is a no-op latch; delete it.
* `` Redundant `on` clause: `X `` (redundant_on_clause) — with exactly one
  clock source, an explicit `on` naming it on any component kind is
  equivalent to omitting it; omit it. `on <another clock>` (e.g. a
  submodule's clock output) never warns. With zero or two or more clocks an
  explicit clause is required (see the `Missing on clause for reg` error
  above). The same rule applies to a socketdef channel naming the
  socketdef's unique `Clock` channel.
* `` `w` is a clock: a conditional cannot change which clock it denotes —
  drive it unconditionally`` (guarded_clock_driver) — a guarded driver to a
  Clock-typed target is legal (it joins the target into the driving clock's
  class) but the gating is pointless; move the driver out of the
  conditional.
* `trailing space` (trailing_spaces) — one warning per offending line; strip
  trailing whitespace.
* `` Item `X` is unused and not `pub` `` (unused_non_pub) — unused private item;
  delete it, use it, or mark `pub`. `mod` defs are exempt (any mod is a
  potential `--top` target).
* ``Marked `unused` but declared `outgoing wire`: X`` (unused_outgoing_wire)
  — declaring an `outgoing wire` already declares intent to use it; drop the
  mark (or switch the port to plain `outgoing`). The mark still suppresses
  `Unused signal` for the wire.
* `Unused signal X` (unused_source) — a driven-but-never-read source
  (incoming port, wire, submodule outgoing port, clock with no regs). Read
  it, or add `unused X` to silence it deliberately.
