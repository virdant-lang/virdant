//! The `Sim` runtime: combinational propagation (`flow`), register
//! transfer on clock edges, a `SimLock` for batching writes, clock
//! attachment, and the `run` loop draining the scheduler, plus
//! elaboration lookup and callback registration helpers (`at`,
//! `after`, `on_change`, `on_clock`).

use crate::analysis::symbols::SymbolId;
use crate::analysis::elaboration::{SignalId, Elaboration};
use crate::analysis::memory_image::MemoryImageOverrides;
use crate::common::{ComponentKind, SocketRole, Width};
use crate::db::Db;
use crate::sim::bits::BitPat;
use crate::sim::circuit::Circuit;
use crate::sim::eval::{Context, Value};
use crate::sim::expr::Referent;
use crate::sim::layout::{TypeId, TypeLayoutIndex};
use crate::sim::scheduler::{Callback, Event, EventCallback, Scheduler};
use crate::sim::state::State;
use crate::types::Type;
use indexmap::IndexSet;
use std::cell::RefCell;
use std::io::Write;
use std::ops::Deref;
use std::rc::Rc;
use std::sync::Arc;

use bstr::{BStr, BString, ByteSlice};

/// Strategy for choosing the value of uninitialized registers and
/// top-level incoming ports.  There are no X or Z values: every cell
/// always carries a fully-defined bit pattern.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub enum InitStrategy {
    /// Pseudorandom bit patterns (seeded from the wall clock).
    #[default]
    Random,
    /// Pseudorandom bit patterns from an explicit seed: two runs with
    /// the same seed see the same uninitialized values, so simulations
    /// are reproducible.
    Seeded(u64),
}

impl InitStrategy {
    pub(super) fn value(&self, typ_id: TypeId, width: Width, rng: &mut u64) -> Value {
        match self {
            InitStrategy::Random | InitStrategy::Seeded(_) => {
                Value::new(typ_id, BitPat::random(width, rng))
            }
        }
    }
}


/// A lock that defers circuit settlement until dropped.
/// While held, call `.set()` to accumulate signal changes without flowing.
pub struct SimLock<'a> {
    sim: &'a mut Sim,
}

impl<'a> Deref for SimLock<'a> {
    type Target = Sim;

    fn deref(&self) -> &Self::Target {
        self.sim
    }
}

impl<'a> SimLock<'a> {
    /// Write `value` to `signal_id`. Settlement is deferred until this lock is dropped.
    pub fn set(&mut self, signal_id: SignalId, value: Value) {
        self.sim.set_without_flow(signal_id, value);
    }
}

impl<'a> Drop for SimLock<'a> {
    fn drop(&mut self) {
        self.sim.unlock();
    }
}

pub struct Sim {
    circuit: Circuit,
    state: State,
    sched: Scheduler,
    /// Persistent watcher table (`on_change`/`on_clock`): registered
    /// once, swept in place at each settlement.  No per-fire
    /// re-registration, no queue rebuild.
    watchers: Vec<Watcher>,
    /// Optional callback fired whenever simulated time moves forward
    /// (`advance_time`), handed the new time in picoseconds.  The VCD
    /// dumper registers one so that pure time advancement — no value
    /// changes — still stamps the trace's timeline; without it, a
    /// trace's last segment would be truncated to the last change.
    /// Set by the VCD dumper; `None` otherwise.
    time_marker: Option<Box<dyn Fn(u64)>>,
    /// Offset (ps) added to the VCD timestamps of every non-`Clock`
    /// signal (see `vcd.rs`).  0 by default.  The poke tester sets this
    /// to a twentieth of its clock period so that tick-driven changes
    /// render a visible sliver after the clock edge that caused them,
    /// teaching that logic does not settle instantaneously.
    vcd_offset_ps: u64,
    /// True while the watcher dispatch loop is running.  A nested
    /// `unlock()` (a callback's own `lock()`/`set()`/`unlock()`) must
    /// only settle the circuit (`flow`), never re-sweep the table —
    /// dispatch happens exactly once per settlement, in the outermost
    /// unlock.
    dispatching: bool,
}

/// How a watcher decides to fire.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum WatchKind {
    /// Fire when the observed value differs from the last one this
    /// watcher saw (`on_change`).
    Change,
    /// Fire on a 0→1 transition of bit 0 (`on_clock`).
    ClockRising,
}

/// One persistent entry in `Sim`'s watcher table.
struct Watcher {
    signal: SignalId,
    kind: WatchKind,
    /// The last value *this watcher* observed.  Per-watcher (not shared
    /// circuit state), so each watcher observes each value change
    /// exactly once, regardless of settlement/commit ordering.
    last: Value,
    /// False once the callback ran after `finish()` was requested: the
    /// watcher must not survive into a subsequent `run()`.
    alive: bool,
    /// `Rc<RefCell<_>>` so the callback can be invoked with `&mut Sim`
    /// while the table itself is only borrowed (the engine never
    /// re-registers a watcher; the shared cell exists purely for the
    /// borrow checker).
    callback: Rc<RefCell<Callback>>,
}

/// A clock timing specification.  Holds only the period; the signal to
/// drive is supplied separately when calling [`Sim::attach_clock`].
/// Construct with [`Clock::with_period_ps`] or [`Clock::with_freq_hz`].
#[derive(Debug, Clone, Copy)]
pub struct Clock {
    pub period_ps: u64,
}

impl Clock {
    /// Specify the clock by its full period in picoseconds.
    pub fn with_period_ps(period_ps: u64) -> Clock {
        Clock { period_ps }
    }

    /// Specify the clock by its frequency in Hz.  Converts to picoseconds
    /// via `1_000_000_000_000 / freq_hz`; the period is truncated to the
    /// nearest picosecond.
    pub fn with_freq_hz(freq_hz: u64) -> Clock {
        let period_ps = 1_000_000_000_000u64 / freq_hz;
        Clock { period_ps }
    }
}

/// The decoded constructor of a union/enum [`Value`]: which
/// constructor was selected, and the typed payloads it carries.
///
/// Returned by [`Sim::decode_ctor`].  This is the public face of the
/// type-layout machinery: callers never see `TypeLayoutIndex`,
/// `TypeId`, or raw bit patterns.
#[derive(Clone, Debug)]
pub struct Ctor {
    /// The selected constructor's name, e.g. `"Valid"`.
    pub name: String,
    /// The constructor's data, one [`Value`] per type parameter, in
    /// declaration order.  Each payload carries its parameter's type,
    /// so it can be compared with `==` or, if it is itself a
    /// union/enum, decoded further with [`Sim::decode_ctor`].  Empty
    /// for constructors with no data (e.g. `Invalid`).
    pub payloads: Vec<Value>,
}

#[derive(Debug)]
pub enum SimError {}

impl std::fmt::Debug for Sim {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("Sim")
            .field("scheduler", &self.sched)
            .finish_non_exhaustive()
    }
}

impl Sim {
    pub fn new(
        db: &Db,
        top: SymbolId,
        strategy: InitStrategy,
        memory_image_overrides: &MemoryImageOverrides,
    ) -> Sim {
        let circuit = Circuit::new(db, top, memory_image_overrides);

        let mut sim = Sim {
            state: State::new(circuit.elaboration.as_ref(), &circuit.type_layout_index, &strategy, &circuit.memories),
            circuit,
            sched: Scheduler::new(),
            watchers: Vec::new(),
            time_marker: None,
            vcd_offset_ps: 0,
            dispatching: false,
        };

        sim.apply_constant_values();
        sim.apply_initials();
        sim.flow_all();
        sim
    }

    /// Settles the provably-constant components
    /// (`Circuit::constant_exprs` and `Circuit::constant_aliases`) into
    /// the state before `initial` statements run, so an `initial` may
    /// reference a constant-valued `wire`.  Dependencies resolve in
    /// repeated rounds: a constant depends only on constants, so the
    /// rounds terminate within one pass per component.
    fn apply_constant_values(&mut self) {
        let mut settled: IndexSet<SignalId> = IndexSet::new();
        loop {
            let mut progressed = false;
            for (signal_id, refs) in &self.circuit.constant_referents {
                if settled.contains(signal_id) {
                    continue;
                }
                if !refs.iter().all(|(_, id)| settled.contains(id)) {
                    continue;
                }
                let Some(expr) = self.circuit.constant_exprs.get(signal_id) else { continue };
                let entries: Vec<(Referent, Value)> = refs
                    .iter()
                    .map(|(r, id)| (r.clone(), self.state.get(*id)))
                    .collect();
                let context = Context::new(entries, self.circuit.type_layout_index.clone());
                let value = expr.eval(&context);
                self.state.set_val(*signal_id, value);
                settled.insert(*signal_id);
                progressed = true;
            }
            for (sink_id, peer_id) in &self.circuit.constant_aliases {
                if settled.contains(sink_id) || !settled.contains(peer_id) {
                    continue;
                }
                let value = self.state.get(*peer_id);
                self.state.set_val(*sink_id, value);
                settled.insert(*sink_id);
                progressed = true;
            }
            if !progressed {
                break;
            }
        }
    }

    /// Set every register with an `initial` statement to its initial
    /// value (registers without one keep their `InitStrategy` value).
    /// `initial` expressions are constant clock-domain expressions
    /// (gated by `check_initial`), evaluated against a context binding
    /// each expression's resolved referents; the constant components
    /// they name were settled by `apply_constant_values`.  Propagation
    /// happens in the following `flow_all`.
    fn apply_initials(&mut self) {
        let initials: Vec<(SignalId, Arc<crate::sim::expr::Expr>)> = self
            .circuit
            .initial_exprs
            .iter()
            .map(|(id, expr)| (*id, expr.clone()))
            .collect();
        if initials.is_empty() {
            return;
        }

        for (signal_id, expr) in initials {
            let entries: Vec<(Referent, Value)> = self
                .circuit
                .initial_referents
                .get(&signal_id)
                .map(|refs| {
                    refs.iter()
                        .map(|(r, id)| (r.clone(), self.state.get(*id)))
                        .collect()
                })
                .unwrap_or_default();
            let context = Context::new(entries, self.circuit.type_layout_index.clone());
            let value = expr.eval(&context);
            self.state.set_val(signal_id, value);
        }
        self.flow();
    }

    pub(super) fn type_layout_index(&self) -> &TypeLayoutIndex {
        &self.circuit.type_layout_index
    }

    /// The circuit's [`TypeLayoutIndex`]: the public seam for tools that
    /// need type information at runtime (bit widths, `Type` <-> `TypeId`
    /// resolution, constructor encoding/decoding) — e.g. the `vir poke`
    /// tester, which evaluates script expressions over [`Value`]s and
    /// renders them round-trippably.
    pub fn layouts(&self) -> &TypeLayoutIndex {
        &self.circuit.type_layout_index
    }

    /// Encode a constructor application as a [`Value`] of type `typ`:
    /// `ctor_name` selects a constructor of the union/enum `typ` by
    /// name; each argument is checked against its parameter's type
    /// (re-tagged) and encoded tag-first through the type layout.
    /// Returns `None` when `typ` is not a union/enum, the constructor
    /// name is unknown, or an argument has the wrong width.
    ///
    /// The symmetric counterpart of [`Sim::decode_ctor`] — the public
    /// face of [`TypeLayoutIndex::encode_ctor`].
    pub fn encode_ctor_by_name(
        &self,
        typ: &Type,
        ctor_name: &str,
        args: &[Value],
    ) -> Option<Value> {
        let typ_id = self.layouts().type_id(typ);
        let (ctor_sym, param_types) = self.layouts().ctor_slot_by_name(typ_id, ctor_name)?;
        if param_types.len() != args.len() {
            return None;
        }
        let mut arg_pats = Vec::with_capacity(args.len());
        for (arg, param_typ) in args.iter().zip(param_types.iter()) {
            let param_width = self.layouts().type_width(param_typ);
            if arg.width() != param_width {
                return None;
            }
            arg_pats.push(arg.with_typ(self.layouts().type_id(param_typ)).bitpat());
        }
        let bits = self.layouts().encode_ctor(typ_id, ctor_sym, &arg_pats)?;
        Some(Value::new(typ_id, bits))
    }

    /// Encode a struct literal as a [`Value`] of `typ`: `fields` gives
    /// `(field name, field value)` pairs, which may come in any order —
    /// they are matched to the struct's declared slots by name.  Every
    /// declared field must be present exactly once (duplicates leave a
    /// slot unfilled), and each value must match its field's width.
    /// Returns `None` when `typ` is not a struct, a name is unknown or
    /// duplicated, or a value has the wrong width.
    ///
    /// The counterpart of [`Sim::decode_struct_fields`] — the public
    /// face of [`TypeLayoutIndex::encode_struct`].
    pub fn encode_struct_by_name(
        &self,
        typ: &Type,
        fields: &[(String, Value)],
    ) -> Option<Value> {
        let typ_id = self.layouts().type_id(typ);
        let slots = self.layouts().fields(typ)?;
        if slots.len() != fields.len() {
            return None;
        }
        let mut pats = vec![None; slots.len()];
        for (name, value) in fields {
            let index = slots
                .iter()
                .position(|slot| slot.name.as_bstr() == name.as_bytes())?;
            if pats[index].is_some() {
                return None;
            }
            let field_typ = &slots[index].param_types[0];
            if value.width() != self.layouts().type_width(field_typ) {
                return None;
            }
            pats[index] = Some(value.with_typ(self.layouts().type_id(field_typ)).bitpat());
        }
        let pats: Vec<BitPat> = pats.into_iter().collect::<Option<Vec<_>>>()?;
        let bits = self.layouts().encode_struct(typ, &pats)?;
        Some(Value::new(typ_id, bits))
    }

    /// Decode a [`Value`] of struct type into its fields, in
    /// declaration order: `(field name, field value)` pairs.  Returns
    /// `None` when the value's type is not a struct (or the bit pattern
    /// has the wrong width).
    ///
    /// The counterpart of [`Sim::decode_ctor`] for structs, which have
    /// no constructor to decode — the public face of
    /// [`TypeLayoutIndex::decode_struct`].
    pub fn decode_struct_fields(&self, value: &Value) -> Option<Vec<(String, Value)>> {
        let typ = self.layouts().type_of(value.typ_id()).clone();
        let fields = self.layouts().fields(&typ)?;
        let bits = self.layouts().decode_struct(&typ, &value.bitpat())?;
        Some(fields
            .iter()
            .zip(bits)
            .map(|(field, bits)| {
                let field_value = Value::new(self.layouts().type_id(&field.param_types[0]), bits);
                (String::from_utf8(field.name.to_vec()).unwrap_or_default(), field_value)
            })
            .collect())
    }

    /// Decode a value whose type is a union or enum into the
    /// constructor it currently is.  Returns `None` when the value's
    /// type is not a union/enum (e.g. a plain `Word` or `Bit` — there
    /// is no "variant" to decode), or the bit pattern is not a valid
    /// inhabitant of the type (unknown tag, non-zero padding above the
    /// payload; mid-simulation this can happen transiently, before the
    /// logic has settled).
    pub fn decode_ctor(&self, value: &Value) -> Option<Ctor> {
        let (slot, payload_bits) = self
            .circuit
            .type_layout_index
            .decode_ctor(value.typ_id(), &value.bitpat())?;
        let payloads = slot
            .param_types
            .iter()
            .zip(payload_bits)
            .map(|(typ, bits)| Value::new(self.circuit.type_layout_index.type_id(typ), bits))
            .collect();
        let name = String::from_utf8(slot.name.to_vec()).unwrap_or_else(|_| {
            panic!("constructor name was not valid UTF-8: {:?}", slot.name)
        });
        Some(Ctor { name, payloads })
    }

    /// Set the offset (ps) added to every non-`Clock` signal's VCD
    /// timestamps (0 by default).  Clocks stamp at their true time: they
    /// are the reference the offset is measured from.  See `vcd.rs`.
    pub fn set_vcd_offset_ps(&mut self, ps: u64) {
        self.vcd_offset_ps = ps;
    }

    pub(crate) fn vcd_offset_ps(&self) -> u64 {
        self.vcd_offset_ps
    }

    /// Stream a VCD trace of every dumpable signal to `writer`.  The header
    /// and an initial `$dumpvars` snapshot are written synchronously; per-
    /// signal `on_change` watchers are registered to write subsequent value
    /// changes.  A final `flush()` is registered to fire from `Sim::run`'s
    /// end-of-simulation hook.  See `vcd.rs` for the bit-layout seam.
    ///
    /// `filter` restricts which signals are dumped: `None` dumps every
    /// signal; `Some(shared)` dumps according to the shared signal list
    /// (an empty list — `None` inside — is every signal).  The list is
    /// shared (`Rc<RefCell<_>>`) and read per value change, so a driver
    /// can grow it after attaching — newly listed signals start
    /// appearing in the trace from their next change.
    pub fn attach_vcd<W: Write + 'static>(
        &mut self,
        writer: W,
        filter: Option<crate::sim::vcd::VcdSignalSet>,
    ) {
        crate::sim::vcd::attach(self, writer, filter);
    }

    /// Evaluate every driven component, repeating until the
    /// combinational network reaches a fixpoint.
    ///
    /// Used at construction: there are no X values, so a component whose
    /// random-initialized bits happen to equal its computed value would
    /// never look "changed" and its dependents would keep stale random
    /// values.  A full-network pass makes every value consistent with
    /// the (initial) register values before the run starts.
    fn flow_all(&mut self) {
        loop {
            let mut changed = false;

            let ids: Vec<SignalId> = self
                .circuit
                .elaboration
                .components()
                .iter()
                .map(|c| c.id())
                .collect();
            for signal_id in ids {
                // Alias-driven components (bare-reference drivers and
                // socket connections) have no expr of their own: their
                // value is a copy of the peer's.  A register in this
                // position must still get its pending staged here —
                // otherwise it would carry the random `InitStrategy`
                // pending into the first clock edge (the dirty-driven
                // `flow` only restages it when the peer's value changes,
                // which may not happen before the first edge).
                if let Some(peer_id) = self.circuit.aliases[signal_id.index()] {
                    if self.circuit.registers[signal_id.index()] {
                        self.state.set_reg(signal_id, self.state.get(peer_id));
                    }
                    continue;
                }
                let Some(expr) = self.circuit.exprs[signal_id.index()].clone() else {
                    continue;
                };
                let context = Context::context_for_component(&self.circuit, &self.state, signal_id);
                let new_value = expr.eval(&context);
                if self.circuit.registers[signal_id.index()] {
                    // A register's driver computes its *next* value; the
                    // current value only changes on a clock edge.
                    self.state.set_reg(signal_id, new_value);
                } else if self.state.get(signal_id) != new_value {
                    self.state.set_val(signal_id, new_value);
                    changed = true;
                }
            }

            // Socket-connection aliases copy their peer's value.
            let alias_pairs: Vec<(SignalId, SignalId)> = self
                .circuit
                .elaboration
                .components()
                .iter()
                .filter_map(|c| {
                    self.circuit.aliases[c.id().index()]
                        .map(|source| (c.id(), source))
                })
                .collect();
            for (sink, source) in alias_pairs {
                let value = self.state.get(source);
                if self.state.get(sink) != value {
                    self.state.set_val(sink, value);
                    changed = true;
                }
            }

            if !changed {
                break;
            }
        }
        self.state.clear_dirty();
    }

    /// Apply one rising clock edge on `signal_id`: transfer every
    /// register this signal clocks (through the sensitivity graph),
    /// then settle (`flow`) and dispatch value-change watchers — the
    /// same settlement an edge applied through `set` would get.
    pub fn tick(&mut self, signal_id: SignalId) {
        self.tick_inner(signal_id);
        self.unlock();
    }

    /// The propagation-only core of [`Sim::tick`]: register transfers
    /// through the sensitivity graph plus `flow`, with no watcher
    /// dispatch.  The recursion inside `tick_prop` uses this so inner
    /// edges settle silently; watchers dispatch once, on the outermost
    /// `tick`.
    fn tick_inner(&mut self, signal_id: SignalId) {
        self.tick_prop(signal_id);
        self.flow();
    }

    /// Commit a rising edge of `signal_id`'s clock domain, in two
    /// phases so that no member of the domain ever sees another
    /// member's post-edge value — the nonblocking semantics of the
    /// emitted Verilog.
    ///
    /// Phase 1 evaluates every memory's write site — (enable,
    /// address, data) — against pre-edge values and stages the
    /// resulting writes (registers need no staging: `flow` already
    /// sampled their next values into the `set_vals` pendings, so
    /// their write sites ran pre-edge too).  Phase 2 then transfers
    /// the registers and applies the staged memory writes together.
    /// Committing member by member instead — the register
    /// immediately, the memory write site evaluated against live
    /// values — would let a memory declared after a register sample
    /// that register's post-edge value, making a write site's
    /// sampling depend on declaration order.
    ///
    /// Each member commits at most once per settlement (the
    /// `mark_committed` guard), so a clock alias rising again later
    /// in the same flow re-runs both phases as a no-op.
    fn commit_domain(&mut self, signal_id: SignalId) {
        let m = self.circuit.clock_sensitivity_count(signal_id);
        // Phase 1: stage memory write sites against pre-edge values.
        for i in 0..m {
            let id = self.circuit.clock_sensitivity_at(signal_id, i);
            if self.circuit.is_memory(id) {
                self.stage_memory_write(id);
            }
        }
        // Phase 2: transfer the registers, then apply the staged
        // writes.  Neither reads live values (the register copies
        // its staged pending; the write applies a sampled word), so
        // the two loops cannot interact.
        for i in 0..m {
            let id = self.circuit.clock_sensitivity_at(signal_id, i);
            if !self.circuit.is_memory(id) {
                self.state.transfer(id);
            }
        }
        for (mem_id, index, value) in self.state.drain_pending_memory_writes() {
            self.state.set_memory_word(mem_id, index, value);
        }
    }

    /// Stage a memory's write site for the current clock-edge commit:
    /// sample the (enable, address, data) expressions against
    /// pre-edge values and queue the write
    /// (`State::stage_memory_write`) without touching the words
    /// (read-during-write sees the old value because the words are
    /// only updated by phase 2; at most one write fires — overlapping
    /// guards are rejected by analysis).
    fn stage_memory_write(&mut self, mem_id: SignalId) {
        // At most one commit per settlement, like a register: a clock
        // alias rising again later in the same flow must not re-write
        // with post-edge values.
        if !self.state.mark_committed(mem_id) {
            return;
        }
        let (enable, address, data) = {
            let writes = &self.circuit.memory(mem_id).writes;
            (
                writes.enable.clone(),
                writes.address.clone(),
                writes.data.clone(),
            )
        };
        let context = Context::context_for_component(&self.circuit, &self.state, mem_id);
        if !enable.eval(&context).get_bit(0) {
            return;
        }
        let index = address.eval(&context).to_u64() as usize;
        let value = data.eval(&context);
        self.state.stage_memory_write(mem_id, index, value);
    }

    fn tick_prop(&mut self, signal_id: SignalId) {
        // Iterate by index against the immutable Circuit so we can recurse
        // mutably into `self.tick` / `self.transfer` without cloning the
        // sensitivity IndexSet on every step.
        let n = self.circuit.sensitivity_count(signal_id);
        for i in 0..n {
            let inner = self.circuit.sensitivity_at(signal_id, i);
            self.tick_inner(inner);
        }

        self.commit_domain(signal_id);
    }

    fn flow(&mut self) {
        while let Some(signal_id) = self.state.pop_dirty() {
            let n = self.circuit.sensitivity_count(signal_id);
            for i in 0..n {
                let update_signal_id = self.circuit.sensitivity_at(signal_id, i);
                // Aliases (socket connections `:=:`, and bare-reference
                // drivers resolved by the elaboration): the value is a
                // copy of the peer's.  Edge detection below applies to
                // alias copies too (e.g. a clock routed through a bare
                // reference or a socket connection).
                let new_value = if let Some(peer_id) = self.circuit.aliases[update_signal_id.index()] {
                    self.state.get(peer_id)
                } else {
                    let expr = self.circuit.exprs[update_signal_id.index()].clone().unwrap();
                    let context = Context::context_for_component(&self.circuit, &self.state, update_signal_id);
                    let v = expr.eval(&context);
                    v
                };
                if self.circuit.registers[update_signal_id.index()] {
                    self.state.set_reg(update_signal_id, new_value);
                } else {
                    // orchestrator (flow + edge transfers + watchers) and
                    // would recurse re-entrantly into the loop we're in.
                    let old = self.state.get(update_signal_id);
                    let rising = is_rising(&old, &new_value);
                    self.state.set_val(update_signal_id, new_value);
                    // If this signal is a clock wire that just had a
                    // rising edge (e.g. a submodule port driven by `clk`),
                    // transfer the registers it clocks — the same thing
                    // `set()` does for the top-level clock.
                    if rising {
                        self.commit_domain(update_signal_id);
                    }
                }
            }
        }
        // The settlement has reached quiescence.  Reset the per-settlement
        // commit markers so the next settlement's clock edges (including
        // alias-domain edges detected mid-`flow`) commit fresh.
        self.state.clear_committed();
    }

    /// Settle the circuit after a batch of writes: propagate (`flow`),
    /// then dispatch value-change watchers.
    ///
    /// Dispatch is single-phase and non-reentrant: a nested `unlock()`
    /// (from a watcher callback's own `lock()`/`set()`/`unlock()`) only
    /// runs `flow()`; the sweep happens exactly once, in the outermost
    /// unlock.  This makes double-firing structurally impossible — the
    /// old implementation re-ran the watcher scan inside nested unlocks
    /// while transitions were still uncommitted, re-draining freshly
    /// re-registered watchers (one extra callback fire per event).
    fn unlock(&mut self) {
        self.flow();

        if self.dispatching {
            return;
        }

        self.dispatching = true;
        // Sweep-and-fire loop: each pass fires, in registration order,
        // every watcher whose observed value differs from the last value
        // it saw.  Callbacks may drive signals (settled by their nested
        // flow-only unlocks) or register more watchers; if any callback
        // fired, sweep again until a full pass fires nothing — cascades
        // still settle within this same unlock, without nested sweeps.
        // The loop runs to quiescence even past `finish()`: watchers
        // firing after the shutdown request die instead of persisting
        // (as the old re-arm check did), but their final cascades still
        // fire.
        loop {
            if !self.dispatch_pass() {
                break;
            }
        }
        self.dispatching = false;

        // Watchers whose callback ran after `finish()` was requested do
        // not survive into a subsequent `run()` (the old one-shot queue
        // achieved this by skipping the re-register step).
        if self.sched.is_shutdown_requested() {
            self.watchers.retain(|w| w.alive);
        }
    }

    /// One sweep-and-fire pass over the watcher table, in registration
    /// order.  Each watcher compares the live value against its own
    /// last-seen value; watchers that observe a change fire (for
    /// `ClockRising`, only on a 0→1 transition of bit 0), each updating
    /// its own last-seen value as it fires.  Returns true when any
    /// callback fired (the circuit state may have changed; the caller
    /// sweeps again).
    fn dispatch_pass(&mut self) -> bool {
        let mut fired = false;
        let mut i = 0;
        while i < self.watchers.len() {
            // Decide (and observe) with immutable access, then act, so
            // the callback call below can take `&mut self`.  Watchers
            // registered by callbacks during this pass append to the
            // table and are visited here too; their `last` starts at the
            // current value, so they first fire on a later transition.
            let (fire, observed) = {
                let watcher = &self.watchers[i];
                let current = self.state.peek(watcher.signal);
                if *current == watcher.last {
                    (false, None)
                } else {
                    let fire = match watcher.kind {
                        WatchKind::Change => true,
                        WatchKind::ClockRising => {
                            !watcher.last.get_bit(0) && current.get_bit(0)
                        }
                    };
                    (fire, Some(current.clone()))
                }
            };
            if let Some(value) = observed {
                self.watchers[i].last = value;
            }
            if fire {
                fired = true;
                let callback = self.watchers[i].callback.clone();
                (callback.borrow_mut())(self);
                if self.sched.is_shutdown_requested() {
                    self.watchers[i].alive = false;
                }
            }
            i += 1;
        }
        fired
    }

    fn set_without_flow(&mut self, signal_id: SignalId, value: Value) {
        let old = self.state.get(signal_id);
        let rising = is_rising(&old, &value);
        self.state.set_val(signal_id, value);
        if rising {
            self.commit_domain(signal_id);
        }
    }

    pub fn get(&self, signal_id: SignalId) -> Value {
        self.state.get(signal_id)
    }

    /// The interned [`TypeId`] of `signal_id`'s type — for constructing
    /// `Value`s of that type without cloning the `Type`.
    pub fn component_type_id(&self, signal_id: SignalId) -> TypeId {
        self.circuit.type_layout_index.type_id(&self.elaboration().component(signal_id).typ())
    }

    pub fn now(&self) -> u64 {
        self.sched.time_ps()
    }

    /// Advance simulated time by `ps` picoseconds without running the
    /// scheduler.  For the peek/poke tester: clocks are driven by
    /// manual `tick` edges instead of the `run` event loop (the only
    /// other thing that moves time), so each tick advances the clock
    /// explicitly to give the VCD trace — which stamps changes from
    /// `now()` — a progressing timeline.
    ///
    /// Must not be called with scheduled events pending (they would
    /// fire late); poke mode never schedules any.
    pub fn advance_time(&mut self, ps: u64) {
        self.sched.advance_ps(ps);
        if let Some(marker) = &self.time_marker {
            marker(self.sched.time_ps());
        }
    }

    /// Register the time-marker callback fired by [`Sim::advance_time`]
    /// (see the `time_marker` field).  The VCD dumper registers the
    /// only one; a second registration would replace it, but a `Sim`
    /// carries at most one trace.
    pub(crate) fn set_time_marker(&mut self, cb: Box<dyn Fn(u64)>) {
        self.time_marker = Some(cb);
    }

    /// Acquire a lock that defers circuit settlement.  While the lock is held,
    /// calls to `set()` accumulate signal changes without propagating them.
    /// When the lock is dropped, all accumulated changes are settled in a single
    /// `flow()` pass, and any watchers that fired are invoked.
    pub fn lock(&mut self) -> SimLock<'_> {
        SimLock { sim: self }
    }

    /// Request that the run loop stop dispatching after the current
    /// callback returns.  Safe to call from inside a callback; a watcher
    /// whose callback calls `finish()` is removed from the watcher table
    /// and does not survive into a subsequent `run()`.
    pub fn finish(&mut self) {
        self.sched.request_shutdown();
    }

    /// Drive `signal` as a free-running square wave described by `clock`.
    /// The signal is initialised low immediately and the first toggle is
    /// scheduled `period_ps / 2` from now, so the first rising edge
    /// happens at `now + period_ps / 2`.
    pub fn attach_clock(&mut self, signal: SignalId, clock: Clock) {
        let half = clock.period_ps / 2;
        {
            let typ_id = self.component_type_id(signal);
            let mut lock = self.lock();
            lock.set(signal, Value::from_bool(typ_id, false));
        }
        self.register_clock_toggle(signal, half);
    }

    /// Drain the queue.  Order:
    ///   1. All `Event::StartOfSimulation` entries fire, in FIFO order.
    ///   2. While the queue contains an `Event::AfterDelay` entry and
    ///      `finish()` has not been requested: pop the soonest one (FIFO
    ///      tiebreak), advance simulated time to its deadline, and fire
    ///      it.  Each callback may itself register more entries and
    ///      trigger `set()`s; value-change watchers are dispatched by
    ///      the persistent watcher table at each settlement
    ///      (`Sim::unlock`), not through the queue.
    ///   3. All `Event::EndOfSimulation` entries fire, in FIFO order.
    /// Watchers (`on_change`/`on_clock`) persist across `run()` calls;
    /// only a watcher whose callback called `finish()` is removed.
    pub fn run(&mut self) -> Result<(), SimError> {
        let start_callbacks = self.sched.drain_lifecycle(|e| matches!(e, Event::StartOfSimulation));
        for mut cb in start_callbacks {
            cb(self);
        }

        while !self.sched.is_shutdown_requested() {
            if let Some(mut cb) = self.sched.next_after_delay() {
                cb(self);
            } else {
                break;
            }
        }

        let end_callbacks = self.sched.drain_lifecycle(|e| matches!(e, Event::EndOfSimulation));
        for mut cb in end_callbacks {
            cb(self);
        }
        Ok(())
    }

    /// Bounded variant of [`Sim::run`] for incremental drivers (the
    /// wasm web demo): behaves like `run`, but stops dispatching once
    /// simulation time reaches `end_ps` (or earlier, if `finish()` is
    /// requested or the queue starves).  End-of-simulation callbacks
    /// are left queued: unlike `run`, the run may be resumed with a
    /// later `run_until` (or concluded with `run`).  Start-of-simula-
    /// tion callbacks fire on the first call only.
    ///
    /// NOTE: like `run`, a `finish()` requested inside a callback is
    /// reset by the next call's start-of-simulation drain; callers
    /// that must not resume after `finish()` should track that
    /// themselves.
    pub fn run_until(&mut self, end_ps: u64) -> Result<(), SimError> {
        let start_callbacks = self.sched.drain_lifecycle(|e| matches!(e, Event::StartOfSimulation));
        for mut cb in start_callbacks {
            cb(self);
        }

        while !self.sched.is_shutdown_requested() {
            if let Some(mut cb) = self.sched.next_after_delay_until(end_ps) {
                cb(self);
            } else {
                break;
            }
        }
        Ok(())
    }

}

////////////////////////////////////////////////////////////////////////////////
// Elaboration functions
////////////////////////////////////////////////////////////////////////////////
impl Sim {
    pub(super) fn elaboration(&self) -> Arc<Elaboration> {
        self.circuit.elaboration.clone()
    }

    pub fn signal<S: AsRef<BStr>>(&mut self, path: S) -> SignalId {
        let elaboration = self.elaboration();
        elaboration.resolve(path).unwrap().id()
    }

    pub fn try_resolve<S: AsRef<BStr>>(&self, path: S) -> Option<SignalId> {
        self.elaboration().resolve(path).map(|c| c.id())
    }

    pub fn component_kind(&self, signal_id: SignalId) -> ComponentKind {
        self.elaboration().component(signal_id).component_kind()
    }

    /// The live words of memory `signal_id`, or `None` for any other
    /// component (surfaces memory words to `vir poke`).
    pub fn memory_words(&self, signal_id: SignalId) -> Option<std::sync::Arc<Vec<Value>>> {
        if self.circuit.is_memory(signal_id) {
            Some(self.state.memory_words(signal_id))
        } else {
            None
        }
    }

    pub fn component_type(&self, signal_id: SignalId) -> Type {
        self.elaboration().component(signal_id).typ()
    }

    pub fn full_name(&self, signal_id: SignalId) -> BString {
        self.elaboration().component(signal_id).path().clone()
    }

    /// Iterate over the direct children of `parent` (a path-prefix relation on the flat
    /// elaboration component list).  `parent_path` is the dotted path the children must
    /// extend by exactly one segment.  Yields `(id, leaf_name)` pairs.
    ///
    /// Use `children_of_root()` for the synthetic top scope (`"top"`), since the top
    /// module itself is not a component in the elaboration.
    pub fn children_of(&self,
        parent: SignalId,
    ) -> Vec<(SignalId, BString)> {
        let parent_path = self.elaboration().component(parent).path().clone();
        self.children_of_path(parent_path.as_slice())
    }

    pub fn children_of_root(&self) -> Vec<(SignalId, BString)> {
        self.children_of_path(b"top")
    }

    /// Iterate over the direct child *components* of the module whose
    /// elaborated path prefix is `prefix` (e.g. `"top"` or
    /// `"top.foo"`).  Like [`Sim::children_of`], but addressed by path
    /// instead of by a component id — submodule instances are not
    /// components, so a nested module has no SignalId to pass.
    pub fn children_of_path(&self, prefix: &[u8]) -> Vec<(SignalId, BString)> {
        self.children_with_prefix(prefix)
    }

    /// The submodule *instances* directly under the module whose
    /// elaborated path prefix is `prefix`, one leaf name per instance
    /// (e.g. `"foo"` under `"top"`).  Submodule instances are not
    /// components, so `cd`-style navigation needs this list to know
    /// which prefixes name modules at all.
    pub fn module_children(&self, prefix: &[u8]) -> Vec<BString> {
        let elaboration = self.elaboration();
        let mut out = Vec::new();
        for (_, module_prefix) in elaboration.modules() {
            let path: &[u8] = module_prefix.as_slice();
            if path.len() <= prefix.len() + 1 { continue; }
            if &path[..prefix.len()] != prefix { continue; }
            if path[prefix.len()] != b'.' { continue; }
            let rest = &path[prefix.len() + 1..];
            if rest.contains(&b'.') { continue; }
            out.push(BString::from(rest.to_vec()));
        }
        out
    }

    /// True when `prefix` names a module in the elaboration — the top
    /// (`"top"`) or any submodule instance path.
    pub fn has_module_prefix(&self, prefix: &[u8]) -> bool {
        let elaboration = self.elaboration();
        elaboration.modules().iter().any(|(_, module_prefix)| module_prefix.as_slice() == prefix)
    }

    /// The moddef symbol of the module instance whose elaborated path
    /// prefix is `prefix` (e.g. `SymbolId(Adder)` for `"top.add"`).
    /// For the top module itself (`"top"`) this is the top moddef.
    pub fn module_symbol(&self, prefix: &[u8]) -> Option<SymbolId> {
        let elaboration = self.elaboration();
        elaboration
            .modules()
            .iter()
            .find(|(_, module_prefix)| module_prefix.as_slice() == prefix)
            .map(|(moddef, _)| *moddef)
    }

    /// The socket instances directly under the module whose elaborated
    /// path prefix is `prefix`, one `(leaf name, socketdef symbol)`
    /// pair per instance (e.g. `("mem", SymbolId(Mem))` under
    /// `"top.core"`).
    pub fn socket_children(&self, prefix: &[u8]) -> Vec<(BString, SymbolId)> {
        let elaboration = self.elaboration();
        let mut out = Vec::new();
        for socket in elaboration.sockets() {
            let path = socket.prefix();
            if path.len() <= prefix.len() + 1 { continue; }
            if &path[..prefix.len()] != prefix { continue; }
            if path[prefix.len()] != b'.' { continue; }
            let rest = &path[prefix.len() + 1..];
            if rest.contains(&b'.') { continue; }
            out.push((BString::from(rest.to_vec()), socket.socketdef()));
        }
        out
    }

    /// The role of the socket instance whose elaborated path prefix is
    /// `prefix` (e.g. `SocketRole::Reverse` for `"top.inp"`), or `None`
    /// when `prefix` does not name a socket instance.
    pub fn socket_role(&self, prefix: &[u8]) -> Option<SocketRole> {
        let elaboration = self.elaboration();
        elaboration
            .sockets()
            .iter()
            .find(|socket| socket.prefix().as_bstr() == prefix.as_bstr())
            .map(|socket| socket.role())
    }

    /// The module instances in the elaboration: `(moddef symbol, path
    /// prefix)` pairs, in elaboration order (`"top"` first, then
    /// submodules as discovered).  Backing for `show`'s per-module
    /// grouping.
    pub fn modules(&self) -> Vec<(SymbolId, BString)> {
        self.elaboration().modules().to_vec()
    }

    /// The socket instances in the elaboration, each with its
    /// fully-qualified channel prefix (e.g. `"top.mem"`) and socketdef
    /// symbol.  Backing for `show`'s per-socket grouping.
    pub fn sockets(&self) -> Vec<(SymbolId, BString)> {
        self.elaboration()
            .sockets()
            .iter()
            .map(|socket| (socket.socketdef(), BString::from(socket.prefix())))
            .collect()
    }

    fn children_with_prefix(&self, prefix: &[u8]) -> Vec<(SignalId, BString)> {
        let elaboration = self.elaboration();
        let mut out = Vec::new();
        for comp in elaboration.components() {
            let path: &[u8] = comp.path().as_slice();
            if path.len() <= prefix.len() + 1 { continue; }
            if &path[..prefix.len()] != prefix { continue; }
            if path[prefix.len()] != b'.' { continue; }
            let rest = &path[prefix.len() + 1..];
            if rest.contains(&b'.') { continue; }
            out.push((comp.id(), BString::from(rest.to_vec())));
        }
        out
    }
}

////////////////////////////////////////////////////////////////////////////////
// Scheduler functions
////////////////////////////////////////////////////////////////////////////////
impl Sim {
    /// Register `cb` to fire at absolute simulation time `t_ps`.  If
    /// `t_ps` is in the past, the callback fires at the next dispatch
    /// step.  Same-time callbacks fire in registration (FIFO) order.
    pub fn at(&mut self, t_ps: u64, cb: Callback) {
        self.sched.register(EventCallback {
            event: Event::AfterDelay { at_ps: t_ps },
            callback: Some(cb),
        });
    }

    /// Register `cb` to fire `delay_ps` after the current simulation time.
    pub fn after(&mut self, delay_ps: u64, cb: Callback) {
        let t_ps = self.sched.time_ps().saturating_add(delay_ps);
        self.at(t_ps, cb);
    }

    /// Register `cb` to fire when `run()` begins, before any timed entries
    /// dispatch.  Multiple registrations fire in order.
    pub fn at_start(&mut self, cb: Callback) {
        self.sched.register(EventCallback {
            event: Event::StartOfSimulation,
            callback: Some(cb),
        });
    }

    /// Register `cb` to fire when `run()` is about to return — either
    /// because the queue drained or because a callback called `finish()`.
    /// Multiple registrations fire in order.
    pub fn at_end(&mut self, cb: Callback) {
        self.sched.register(EventCallback {
            event: Event::EndOfSimulation,
            callback: Some(cb),
        });
    }

    /// Register `cb` to fire every time `signal`'s value changes.
    /// Adds a persistent entry to the watcher table: no re-registration
    /// happens — the entry is swept in place at each settlement, firing
    /// (in registration order, after `flow()`) whenever the signal's
    /// value differs from the last value *this watcher* observed.
    ///
    /// If `cb` calls `sim.finish()`, the watcher is removed from the
    /// table: it does not survive into a subsequent `run()`.
    pub fn on_change(&mut self, signal: SignalId, cb: Callback) {
        let last = self.state.get(signal);
        self.watchers.push(Watcher {
            signal,
            kind: WatchKind::Change,
            last,
            alive: true,
            callback: Rc::new(RefCell::new(cb)),
        });
    }

    /// Register `cb` to fire every time `clock`'s value has a rising edge
    /// (0→1 transition on a `Bit` signal).  Adds a persistent entry to
    /// the watcher table: no re-registration happens — the entry is
    /// swept in place at each settlement, in registration order.
    ///
    /// The watcher tracks the last value *it* observed (per-watcher
    /// state, not shared circuit state), so each rising edge is observed
    /// exactly once regardless of settlement ordering.
    ///
    /// If `cb` calls `sim.finish()`, the watcher is removed from the
    /// table: it does not survive into a subsequent `run()`.
    pub fn on_clock(&mut self, clock: SignalId, cb: Callback) {
        let last = self.state.get(clock);
        self.watchers.push(Watcher {
            signal: clock,
            kind: WatchKind::ClockRising,
            last,
            alive: true,
            callback: Rc::new(RefCell::new(cb)),
        });
    }

    /// Register a callback by raw [`EventCallback`] — the uniform API
    /// behind `at`/`after`/`at_start`/`at_end`/`on_change`.  An
    /// `Event::ValueChange` entry is routed into the persistent watcher
    /// table (equivalent to `on_change`); every other event joins the
    /// scheduler queue.
    pub fn register(&mut self, event_cb: EventCallback) {
        match event_cb.event {
            Event::ValueChange { signal } => {
                if let Some(cb) = event_cb.callback {
                    self.on_change(signal, cb);
                }
            }
            _ => self.sched.register(event_cb),
        }
    }

    /// Internal: schedule one half-period toggle for `clock`.  The callback
    /// toggles the signal and re-arms itself for `half_period_ps` later.
    fn register_clock_toggle(&mut self, clock: SignalId, half_period_ps: u64) {
        self.after(half_period_ps, Box::new(move |sim| {
            let current = sim.state.get(clock);
            let next = current.toggled();
            {
                let mut lock = sim.lock();
                lock.set(clock, next);
            }
            sim.register_clock_toggle(clock, half_period_ps);
        }));
    }
}

/// Intentionally-empty hook for tracing register transfers when
/// debugging; params kept for call-site readability.
pub fn debug_transfer(_id: crate::analysis::elaboration::SignalId, _v: &Value) {
}

/// 0→1 transition on a 1-bit signal.  Keeps `set()`'s edge detection
/// safe on non-clock (and multi-bit) signals.
fn is_rising(old: &Value, new: &Value) -> bool {
    old.width() == 1 && !old.get_bit(0) && new.get_bit(0)
}
