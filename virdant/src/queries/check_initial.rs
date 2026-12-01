//! Validates `initial` statements per module: the target must be a
//! register (`reg` / `outgoing reg`), the value must be a constant
//! clock-domain expression, and each register may have at most one
//! `initial` statement. Emits `InitialForNonReg`, `InitialNotConstant`,
//! `InitialMultiple`; a memory target emits `MemoryInitialUnsupported`
//! instead.
//!
//! The authority on constant-ness is the clock-domain lattice: the
//! value must infer `Domain::Constant` under a substitution that
//! treats the module's provably-constant components as `Constant`
//! (see `constant_clocking`). No component ever carries
//! `Domain::Constant` itself; a component qualifies when it is
//! stateless combinational (`wire`/`net`/`outgoing`/`outgoing wire`)
//! with a single unconditional expression driver whose inferred
//! domain is `Constant` under the set built so far — so chains of
//! constant-valued wires qualify too. The simulator mirrors this
//! rule: `Sim::apply_constant_values` settles exactly these components
//! before evaluating initials.
//!
//! Placement (`InitialInsideIfMatch`) and resolution
//! (`UnresolvedComponent`) errors are reported during driver analysis.

use std::sync::Arc;

use indexmap::IndexSet;

use crate::analysis::component::{ComponentAnalysis, ComponentId};
use crate::analysis::domain::Domain;
use crate::analysis::drivers::{Driver, DriverAnalysis};
use crate::analysis::Location;
use crate::analysis::symbols::SymbolId;
use crate::clocks::Clocking;
use crate::common::ComponentKind;
use crate::common::source::Region;
use crate::db::Builder;
use crate::diagnostics::{self, Diagnostic};
use crate::syntax::payload::AstNodePayload;

/// Validates all `initial` statements in the module identified by `symbol_id`.
/// Skips external modules.
///
/// Emits these diagnostics:
/// - [`InitialForNonReg`]: the target is not a `reg` or `outgoing reg`.
/// - [`InitialMultiple`]: a register has more than one `initial` statement
///   (reported on every statement after the first).
pub(crate) fn check_initial(builder: &mut Builder, symbol_id: SymbolId) -> Arc<Vec<Diagnostic>> {
    let mut diagnostics = vec![];
    let symboltable = builder.get_symboltable();

    let symbol = symboltable.symbol(symbol_id);
    let moddef_node_id = builder.get_symbol_ast(symbol.id());
    let parsing = builder.get_parsing(symbol.package());
    let moddef_node = parsing.ast_node(moddef_node_id);

    match moddef_node.payload() {
        AstNodePayload::ModDef(mod_def) if !mod_def.is_ext => (),
        _ => return Arc::new(diagnostics),
    }

    let component_analysis = builder.get_component_analysis(symbol_id);
    let driver_analysis = builder.get_driver_analysis(symbol_id);
    let mut clocking = constant_clocking(builder, symbol_id, &component_analysis, &driver_analysis);

    for (comp_id, locs) in driver_analysis.initials() {
        let Some(component) = component_analysis.component(*comp_id) else { continue };

        // `initial` on a memory is not supported: contents come from
        // `@image`/`@image_hex`/`@image_inline`.
        if component.kind() == Some(ComponentKind::Memory) {
            for loc in locs {
                diagnostics.push(Diagnostic::new(
                    initial_stmt_region(builder, loc),
                    diagnostics::MemoryInitialUnsupported {
                        component: component.path(),
                    },
                ));
            }
            continue;
        }

        let is_reg = matches!(
            component.kind(),
            Some(ComponentKind::Reg | ComponentKind::OutgoingReg),
        );

        if !is_reg {
            for loc in locs {
                diagnostics.push(Diagnostic::new(
                    initial_stmt_region(builder, loc),
                    diagnostics::InitialForNonReg {
                        target: component.path(),
                    },
                ));
            }
            continue;
        }

        // The value must infer `Domain::Constant` under the
        // provably-constant substitution (see the module docs).
        //
        // TODO: relax further — conditionally-driven components whose
        // guards are all constant, and references into submodule
        // internals (`inst.sig`), are still rejected.
        for loc in locs {
            let parsing = builder.get_parsing(loc.package());
            let rhs_node = parsing.ast_node(loc.ast_node_id());
            // `None`: the subtree cannot be inferred (an unresolvable
            // name or a cyclic `let`, diagnosed elsewhere) — do not
            // cascade.
            if clocking.infer_expr(&rhs_node) != Some(Domain::Constant) {
                diagnostics.push(Diagnostic::new(
                    initial_stmt_region(builder, loc),
                    diagnostics::InitialNotConstant {
                        target: component.path(),
                    },
                ));
            }
        }

        for loc in locs.iter().skip(1) {
            diagnostics.push(Diagnostic::new(
                initial_stmt_region(builder, loc),
                diagnostics::InitialMultiple {
                    target: component.path(),
                },
            ));
        }
    }

    Arc::new(diagnostics)
}

/// Region of the whole `initial` statement, given the location of its RHS expression.
pub(crate) fn initial_stmt_region(builder: &mut Builder, rhs_loc: &Location) -> Region {
    let parsing = builder.get_parsing(rhs_loc.package());
    let rhs_node = parsing.ast_node(rhs_loc.ast_node_id());
    match rhs_node.parent() {
        Some(stmt) => stmt.region(),
        None => rhs_node.region(),
    }
}

/// Builds a fresh `Clocking` whose reference inference treats the
/// module's provably-constant components as `Domain::Constant` (the
/// module docs define what qualifies).  Fresh, not the shared
/// `get_clockcheck`: the single-domain fast path skips the check walk,
/// leaving it without memoized domains.
///
/// Each round infers with a *fresh* `Clocking`: domains memoized
/// before the set grew are stale (a reference that inferred `Sync` may
/// infer `Constant` once its component joins the set). The loop ends
/// on the round that adds nothing, so the returned `Clocking` carries
/// the complete set.
fn constant_clocking(
    builder: &mut Builder,
    symbol_id: SymbolId,
    component_analysis: &Arc<ComponentAnalysis>,
    driver_analysis: &Arc<DriverAnalysis>,
) -> Clocking {
    let mut constant_ids: IndexSet<ComponentId> = IndexSet::new();
    let candidates: Vec<(ComponentId, Location)> = driver_analysis
        .drivers()
        .iter()
        .filter_map(|(comp_id, drivers)| {
            let component = component_analysis.component(*comp_id)?;
            if !matches!(
                component.kind(),
                Some(
                    ComponentKind::Wire
                        | ComponentKind::OutgoingWire
                        | ComponentKind::Outgoing
                        | ComponentKind::Net
                ),
            ) {
                return None;
            }
            // One unconditional expression driver: conditional drivers
            // (`when`/`match`) may leave the component undriven in
            // some arms, and memory/bidirectional drivers are not
            // expression drivers at all.
            let [Driver::Expr(_, loc)] = drivers.as_slice() else { return None };
            Some((*comp_id, loc.clone()))
        })
        .collect();

    loop {
        let mut clocking = Clocking::new(
            builder.get_symboltable().symbol(symbol_id).clone(),
            component_analysis.clone(),
        );
        clocking.set_constant_components(constant_ids.clone());
        let mut changed = false;
        for (comp_id, loc) in &candidates {
            if constant_ids.contains(comp_id) {
                continue;
            }
            let parsing = builder.get_parsing(loc.package());
            let node = parsing.ast_node(loc.ast_node_id());
            // `None` (unresolvable name, cyclic let) never qualifies.
            if clocking.infer_expr(&node) == Some(Domain::Constant) {
                constant_ids.insert(*comp_id);
                changed = true;
            }
        }
        if !changed {
            return clocking;
        }
    }
}
