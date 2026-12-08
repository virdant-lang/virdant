//! Implements the module-level clock-checking pass of the `Clocking`
//! engine: the submodule clock binding, the skip rules
//! (`@unsafe_clocks`, single-domain fast paths), the declaration-level
//! domain checks (`async` registers, missing `on`/`async` clauses), and
//! the walk that establishes the expression roots handed to the
//! `infer` pass.

use super::*;
use bstr::{BString, ByteSlice};
use crate::analysis::element::{ElementAnalysis, ElementId};
use crate::analysis::domain::Clock;
use crate::analysis::dependency::resolve_it_path_to_owned;
use crate::common::source::Region;
use crate::common::ComponentKind;
use crate::db::Builder;
use crate::diagnostics;
use crate::syntax::ast::{AstNode, if_arm_children, match_arm_children};
use crate::syntax::payload::AstNodePayload;
use crate::syntax::parsing::Parsing;
use crate::types::Type;

impl Clocking {
    /// Clockchecks the mod def this `Clocking` was built for: assigns
    /// a clock [`Domain`] to every component and every subexpression
    /// and verifies the domain rules.  The skip rules and
    /// declaration-level checks live in `check_moddef` below; the
    /// per-expression domain rules live in the `infer` submodule.
    pub(crate) fn check(&mut self, builder: &mut Builder) {
        let parsing = builder.get_parsing(self.item.package());
        let node = parsing.ast_node(builder.get_symbol_ast(self.item.id()));

        if let AstNodePayload::ModDef(mod_def) = node.payload()
            && !mod_def.is_ext
        {
            self.check_moddef(builder, &node);
        }
    }

    /// The module-level checks of one mod def.
    fn check_moddef(&mut self, builder: &mut Builder, node: &AstNode<'_>) {
        let unsafe_clocks = has_annotation(node, b"unsafe_clocks".as_bstr());
        // The clock count is the number of sourced clock classes,
        // computed by the component analysis's clock-class resolution:
        // a module may acquire clocks internally, from
        // the clock outputs of its instances, and such clocks count.
        let clock_count = self.element_analysis().clock_count();
        let has_submodules = contains_submodule(node);

        // Submodule clock binding must run before everything else: the
        // checks below (and the walk) see submodule-owned components
        // through the mapped domains it produces — including flexible
        // instances, whose per-instance mode is pinned here from this
        // module's usage.  Socket instances get the same treatment: the
        // socket's unique Clock channel binds through the module's
        // driver, and flexible socket channels resolve per usage.
        let has_socket_instances = contains_socket(node);
        if has_submodules || has_socket_instances {
            // A module's own socket instances need no binding pass: the
            // clock-class resolution in the component analysis already
            // relates each socket's Clock channel — through the module's
            // definitions — to the clock the module drives it from, and
            // the channels implicitly `on` it inherit that class.
            // Submodule instances do need the
            // mapping pass: their components' domains live in the
            // submodule's own view and are mapped onto the parent's
            // instance paths here.
            let mut flexible_instances = self.bind_submodule_clocks(builder, node);
            flexible_instances.extend(self.flexible_socket_instances(builder));
            self.resolve_flexible_instances(node, flexible_instances);
        }

        // A register (or memory) can never be `async`: clocked components
        // always live on a `Sync` domain, whatever the module's clocks.
        self.check_async_registers(node);

        if unsafe_clocks {
            // Clockchecking is disabled, but the safety net is the
            // annotations themselves: every declared component must carry
            // an explicit `on` or `async` clause.
            self.flag_unclad_components(
                node,
                "the module is marked `@unsafe_clocks`",
            );
        } else {
            if clock_count == 0 {
                // Zero clocks: with no `async` component the module is
                // flexible (every unclad component is `Flexible`) and
                // nothing is flagged; with one, the module is pinned
                // async and the remaining unclad components have no
                // domain at all.
                if has_async_components(node) {
                    self.flag_unclad_components(node, "the module has no clocks");
                }
            } else if clock_count >= 2 {
                // Multi-clock module: no unique clock, so nothing can be
                // inferred and every component needs an explicit `on` (or
                // `async`) clause.  (In a unique-clock module the unannotated
                // components keep their implicit `Sync(<unique clock>)`, mixed
                // with `async` or not.)  `reg`/`outgoing reg` (and
                // clock-needing memories) without a clause were already
                // reported as `MissingOnClause` by the component analysis; the
                // remaining kinds are diagnosed here.
                self.flag_unclad_components(node, "the module has multiple clocks");
            }

            // The single-domain fast path skips the walk: in a
            // unique-clock module every local component is
            // `Sync(<unique clock>)`, in a flexible zero-clock module
            // every one is `Sync(<the module's clock variable>)` — no
            // local join or driver can fail either way.  A module with
            // submodule instances never takes it: boundary drivers must
            // be checked against the mapped parent domains.
            let fast_path =
                clock_count <= 1 && !has_async_components(node) && !has_submodules;
            if !fast_path {
                // Color every subexpression of the module and check
                // the module's drivers and connections.
                self.skipped = false;
                self.walk(builder, node, None, &[], false);
            }
        }
    }

    /// Maps each submodule instance's components into the parent's
    /// view, filling `submodule_domains` with the parent-view domain of
    /// every inherited component of the module.
    ///
    /// Each incoming clock of a submodule — a port, or an inward channel
    /// of one of its sockets — is a free variable in the submodule's
    /// definition: the submodule's own clock analysis phrases its
    /// internal `Sync` domains in terms of that variable.  The
    /// component analysis's clock-class resolution has already
    /// instantiated those variables: the module's definitions driving
    /// the instance's clock ports are clock definitions, so the
    /// parent-side port's clock class *is* the bound clock.
    /// Mapping a child component clocked by the
    /// child's clock class `c` therefore resolves the parent-side
    /// component `<instance>.c` to its clock class.  Child components
    /// that are `async` or `Constant` keep their domains; a child clock
    /// the parent never bound leaves the child components clocked by it
    /// unmapped, and so unchecked here — while the unbound port itself
    /// carries the instance's abstract clock variable, assigned by the
    /// component analysis.
    ///
    /// A component of a *flexible* child (a zero-clock, nothing-`async`
    /// module) is clocked by the child's clock variable and mapped
    /// through as the parent's abstract variable too;
    /// `resolve_flexible_instances` substitutes it — pinning the whole
    /// instance to one shared `Sync` class, or leaving it unbound, which
    /// the parent's view treats as `Async`.  The instances
    /// with flexible components are returned for that.
    fn bind_submodule_clocks(
        &mut self,
        builder: &mut Builder,
        node: &AstNode<'_>,
    ) -> Vec<FlexibleInstance> {
        let parsing = node.parsing();
        let mut flexible_instances: Vec<FlexibleInstance> = vec![];

        for stmt in node.children() {
            let AstNodePayload::Submodule(module) = stmt.payload() else {
                continue;
            };
            let instance_name = parsing.string(module.name.text).to_owned();
            let Some(ofness_node) = stmt.ofness() else {
                continue;
            };
            let AstNodePayload::Ofness(ofness) = ofness_node.payload() else {
                continue;
            };
            // An unresolved submodule name was already reported by the
            // component analysis when it registered the instance's ports.
            let packages = builder.get_packages();
            let submodule_name = parsing.string(ofness.name);
            let qualifier =
                ofness.package.and_then(|pkg| packages.id(parsing.string(pkg)));
            let Some(submodule_symbol) = crate::analysis::package::resolve_item_reference(
                builder,
                submodule_name,
                self.item.package(),
                qualifier,
            ) else {
                continue;
            };
            let child_analysis = builder.get_element_analysis(submodule_symbol.id());

            let mut instance_prefix = bstr::BString::from(instance_name.clone());
            instance_prefix.push(b'.');
            let mut flexible_components: Vec<ElementId> = vec![];
            for child_id in child_analysis.components() {
                let child_path = child_analysis.path_string(child_id);
                let Some(child_domain) = child_analysis
                    .component(child_id)
                    .and_then(|e| e.domain().cloned())
                else {
                    continue;
                };
                let mut parent_path = instance_prefix.clone();
                parent_path.extend_from_slice(&child_path);
                let Some(parent_id) =
                    self.element_analysis().resolve_dotted(parent_path.as_bstr())
                else {
                    continue;
                };
                let mapped = match child_domain {
                    Domain::Async | Domain::Constant => Some(child_domain),
                    // A flexible child's components are clocked by the
                    // child's clock variable: the parent-side abstract
                    // variable stands in until pinning substitutes it.
                    Domain::Sync(Clock::Var(_)) => Some(Domain::sync_var(0)),
                    // A child component clocked by the child's clock
                    // class `c` takes the class bound to the parent-side
                    // component `<instance>.c`.
                    Domain::Sync(Clock::Class(child_clock)) => {
                        let mut port_path = instance_prefix.clone();
                        port_path.extend_from_slice(&child_clock);
                        self.element_analysis()
                            .resolve_dotted(port_path.as_bstr())
                            .and_then(|port| {
                                self.element_analysis()
                                    .clock_canonical(port)
                                    .map(|canonical| {
                                        self.element_analysis().path_string(canonical)
                                    })
                            })
                            .map(Domain::sync)
                    }
                };
                if let Some(domain) = mapped {
                    let flexible = matches!(domain, Domain::Sync(Clock::Var(_)));
                    self.submodule_domains.insert(parent_id, domain);
                    if flexible {
                        flexible_components.push(parent_id);
                    }
                }
            }
            if !flexible_components.is_empty() {
                flexible_instances.push(FlexibleInstance {
                    name: instance_name,
                    region: stmt.region(),
                    components: flexible_components,
                });
            }
        }
        flexible_instances
    }

    /// The flexible socket instances: each socket instance (of a
    /// zero-Clock-channel socketdef) whose channels are clocked by the
    /// socketdef's clock variable, grouped under the instance's name —
    /// resolved per usage like flexible submodule instances.
    fn flexible_socket_instances(&self, builder: &mut Builder) -> Vec<FlexibleInstance> {
        let mut groups: IndexMap<BString, Vec<ElementId>> = IndexMap::new();
        let mut regions: IndexMap<BString, Region> = IndexMap::new();
        for id in self.element_analysis().components() {
            let component = self.element_analysis().component(id).unwrap();
            let path = self.element_analysis().path_string(id);
            if !component.socket_channel()
                || component.submodule_owned()
                || !matches!(component.domain(), Some(Domain::Sync(Clock::Var(_))))
            {
                continue;
            }
            let Some(dot) = path.iter().position(|byte| *byte == b'.') else {
                continue;
            };
            let instance = BString::from(path[..dot].to_vec());
            groups
                .entry(instance.clone())
                .or_default()
                .push(component.id());
            regions
                .entry(instance)
                .or_insert_with(|| builder.get_location_region(component.location()));
        }
        groups
            .into_iter()
            .map(|(name, components)| FlexibleInstance {
                region: regions[&name],
                name,
                components,
            })
            .collect()
    }

    /// Flags every top-level clocked component (`reg`, `outgoing reg`,
    /// `memory`) declared `async`, which is never legal.
    fn check_async_registers(&mut self, node: &AstNode<'_>) {
        let parsing = node.parsing();
        for component in top_level_components(node) {
            let AstNodePayload::Component(payload) = component.payload() else {
                unreachable!()
            };
            if payload.is_async
                && matches!(
                    payload.kind,
                    ComponentKind::Reg | ComponentKind::OutgoingReg | ComponentKind::Memory
                )
            {
                let name = parsing.string(payload.name.text).to_owned();
                self.diagnostics.push(Diagnostic::new(
                    component.region(),
                    diagnostics::AsyncRegister { component: name },
                ));
            }
        }
    }

    /// Flags every declared component that carries no domain clause at
    /// all (see `unclad_components`), with `reason` explaining why the
    /// module requires explicit clauses.
    fn flag_unclad_components<S: Into<BString> + Clone>(&mut self, node: &AstNode<'_>, reason: S) {
        for (name, region) in
            unclad_components(node, node.parsing(), self.element_analysis())
        {
            self.diagnostics.push(Diagnostic::new(
                region,
                diagnostics::MissingDomainClause {
                    component: name,
                    reason: reason.clone().into(),
                },
            ));
        }
    }

    /// Visits every expression-bearing node of the module.  Domains of
    /// plain subexpressions are filled in by the recursion inside
    /// `infer`; this walk establishes the roots (driver RHSes, guards,
    /// arm bodies, `let` bindings, `on` clauses), applies the
    /// `if`/`match` join rules in both expression and statement
    /// position, and checks the module's drivers and connections
    /// against the domains the checker established.
    ///
    /// `context` is the component whose it-block (or memory body)
    /// encodes the walk's current position — the component an `it`
    /// driver target names (`initial` targets are not registered as
    /// references, so their `it` needs this context to resolve).
    /// `guards` stacks the enclosing statement-position `when` guards
    /// and `match` subjects — each as its domain and canonical
    /// [`Location`]: a driver gated by a guard is partly driven by it,
    /// so the guard's domain must also upcast to the driven
    /// component's declared domain.
    fn walk(
        &mut self,
        builder: &mut Builder,
        node: &AstNode<'_>,
        context: Option<ElementId>,
        guards: &[(Domain, Location)],
        conditional: bool,
    ) {
        match node.payload() {
            AstNodePayload::Component(payload) => {
                if let Some(clause) = node.on_clause() {
                    self.infer(&clause);
                }
                let name = node.parsing().string(payload.name.text);
                let context = self
                    .element_analysis()
                    .resolve_dotted(name.as_bstr());
                for child in node.children() {
                    self.walk(builder, &child, context, guards, conditional);
                }
            }
            AstNodePayload::Socket(payload) => {
                // Drivers inside a socket instance's it-block target
                // its channels (`it.ack := it.req`).
                let name = node.parsing().string(payload.name);
                let context = self
                    .element_analysis()
                    .resolve_dotted(name.as_bstr());
                for child in node.children() {
                    self.walk(builder, &child, context, guards, conditional);
                }
            }
            AstNodePayload::Driver(_) | AstNodePayload::InitialDriver => {
                if let Some(rhs) = node.driver() {
                    self.infer(&rhs);
                }
                self.check_driver(builder, node, context, guards, conditional);
            }
            AstNodePayload::IndexedDriver(_) => {
                if let Some(index) = node.driver_index() {
                    self.infer(&index);
                }
                if let Some(rhs) = node.driver() {
                    self.infer(&rhs);
                }
                self.check_driver(builder, node, context, guards, conditional);
            }
            AstNodePayload::BidirectionalDriver => {
                self.check_connection(node);
            }
            AstNodePayload::OnRegion => {
                // The region's clock is checked against the memory's
                // domain by the memory-write checks (the clock itself
                // is always `Async`, so it must not join here).
                let children = node.children();
                if let Some(clock) = children.first() {
                    self.infer(clock);
                }
                for child in node.children() {
                    self.walk(builder, &child, context, guards, conditional);
                }
            }
            AstNodePayload::If => {
                // When the guards conflict among themselves, the `if`
                // is already diagnosed (`DomainMismatch`); its guards
                // then do not constrain the drivers beneath it, or
                // every driver would cascade the same error.
                let joined = self.infer(node);
                let children = node.children();
                // The whole `if` acts on a single clock domain: an
                // `else` arm is guarded by the negations of the
                // preceding conditions, which denote the same domains
                // as the conditions themselves.
                let condition_guards: Vec<(Domain, Location)> = if joined.is_some() {
                    if_arm_children(&children)
                        .into_iter()
                        .filter_map(|(guard, _)| guard)
                        .filter_map(|guard| {
                            self.infer(guard).map(|domain| (domain, guard.location()))
                        })
                        .collect()
                } else {
                    vec![]
                };
                for (guard, body) in if_arm_children(&children) {
                    let mut arm_guards = guards.to_vec();
                    if joined.is_some() {
                        match guard {
                            Some(guard) => {
                                if let Some(domain) = self.infer(guard) {
                                    arm_guards.push((domain, guard.location()));
                                }
                            }
                            // An `else` arm carries no guard *expression*, but
                            // it is still guarded: by the negations of the
                            // preceding conditions.
                            None => arm_guards.extend(condition_guards.iter().cloned()),
                        }
                    }
                    self.walk(builder, &body, context, &arm_guards, true);
                }
            }
            AstNodePayload::Match => {
                self.infer(node);
                let children = node.children();
                // A statement-position `match` selects the driven
                // value with its subject, so the subject constrains
                // the drivers in its arms exactly like a guard.
                let mut arm_guards = guards.to_vec();
                if let Some(subject) = node.subject()
                    && let Some(domain) = self.infer(&subject)
                {
                    arm_guards.push((domain, subject.location()));
                }
                for (_pat, body) in match_arm_children(&children) {
                    self.walk(builder, &body, context, &arm_guards, true);
                }
            }
            AstNodePayload::Let => {
                self.infer(node);
                for child in node.children() {
                    self.walk(builder, &child, context, guards, conditional);
                }
            }
            _ => {
                for child in node.children() {
                    self.walk(builder, &child, context, guards, conditional);
                }
            }
        }
    }

    /// Checks one driver statement against the component it drives:
    /// every contributor to the driven value — the driving expression,
    /// an indexed write's index, and each enclosing `when` guard or
    /// `match` subject — must upcast to the target's declared domain.
    /// Downcasting is never allowed, so in particular a `reg` (whose
    /// declared domain is always `Sync(<its clock>)`) can only be
    /// driven from its own clock's domain (or by constants).
    fn check_driver(
        &mut self,
        builder: &mut Builder,
        node: &AstNode<'_>,
        context: Option<ElementId>,
        guards: &[(Domain, Location)],
        conditional: bool,
    ) {
        let Some(target) = self.driver_target(node, context) else {
            return;
        };
        let target_name = self.element_analysis().path_string(target);

        // Clocks are defined, not assigned: a Clock-typed target
        // admits only drivers whose driving expression is a plain
        // reference to a Clock-typed thing (`ConditionalClockDriver`
        // otherwise).  A guarded driver of a plain clock reference
        // warns (`GuardedClockDriver`), but only when the target's
        // class is resolved — an unresolved class means the enclosing
        // conditional is mixed (or the driving clock unsourced), and
        // an error is already reported for it.  How a guarded driver
        // contributes to the target's clock class is decided by
        // component analysis.  What is local to the checker: guards
        // are checked against the target's class when that class is
        // resolved (a guard on a foreign clock is a real
        // `DriverDomainMismatch`), the checks do not cascade when the
        // class is unresolved, and the driving expression is never
        // checked against the target (a plain clock reference is in
        // the target's class by construction of the merge, and a
        // driver that binds an instance clock port is checked
        // definitionally).
        // A driver target that names a submodule instance or a socket
        // element is not a component and is not driven here.
        let Some(target_element) = self.element_analysis().component(target) else { return; };
        if target_element.typ() == Some(&Type::Clock) {
            let is_plain_clock_reference = node.driver().is_some_and(|rhs| {
                if !matches!(rhs.payload(), AstNodePayload::ExprReference) {
                    return false;
                }
                let Some(path) = rhs.path() else { return false };
                let context_path = context.and_then(|context| {
                    self.element_analysis().path_of(context)
                }).map(|p| self.element_analysis().display_path(p));
                let name = resolve_it_path_to_owned(
                    node.parsing().string(path),
                    context_path.as_ref().map(|path| path.as_bstr()),
                );
                self.element_analysis()
                    .resolve_dotted(name.as_bstr())
                    .is_some_and(|id| {
                        // A clock path can also name a socket or
                        // submodule element, which is not a clock.
                        self.element_analysis()
                            .component(id)
                            .is_some_and(|element| element.typ() == Some(&Type::Clock))
                    })
            });
            if !is_plain_clock_reference {
                self.diagnostics.push(Diagnostic::new(
                    node.region(),
                    diagnostics::ConditionalClockDriver {
                        target: target_name.clone(),
                    },
                ));
                return;
            }
            if let Some(target_domain) = self.component_domain(target) {
                if !guards.is_empty() || conditional {
                    self.diagnostics.push(Diagnostic::new(
                        node.region(),
                        diagnostics::GuardedClockDriver {
                            target: target_name.clone(),
                        },
                    ));
                }
                for (domain, guard) in guards {
                    if !self.guard_checks.insert((*guard, target)) {
                        continue;
                    }
                    if !domain.upcasts_to(&target_domain) {
                        self.diagnostics.push(Diagnostic::new(
                            builder.get_location_region(*guard),
                            diagnostics::DriverDomainMismatch {
                                target: target_name.clone(),
                                target_domain: self.render_domain(&target_domain),
                                expr_domain: self.render_domain(domain),
                            },
                        ));
                    }
                }
            }
            return;
        }

        // A submodule-owned target takes its bound parent domain; an
        // undetermined domain (missing clause) was already diagnosed —
        // do not cascade.
        let Some(target_domain) = self.component_domain(target) else {
            return;
        };

        // The driving expression (and an indexed write's index) is
        // this driver's own; each is checked here.
        let mut contributors: Vec<(Region, Domain)> = vec![];
        if let Some(index) = node.driver_index()
            && let Some(domain) = self.infer(&index)
        {
            contributors.push((index.region(), domain));
        }
        if let Some(rhs) = node.driver()
            && let Some(domain) = self.infer(&rhs)
        {
            contributors.push((rhs.region(), domain));
        }
        for (region, domain) in contributors {
            if !domain.upcasts_to(&target_domain) {
                self.diagnostics.push(Diagnostic::new(
                    region,
                    diagnostics::DriverDomainMismatch {
                        target: target_name.clone(),
                        target_domain: self.render_domain(&target_domain),
                        expr_domain: self.render_domain(&domain),
                    },
                ));
            }
        }

        // The enclosing guards are shared by every driver they gate:
        // each (guard, target) pair is judged once, so one bad guard
        // is reported once per component it wrongly gates, not once
        // per driver beneath it.
        for (domain, guard) in guards {
            if !self.guard_checks.insert((*guard, target)) {
                continue;
            }
            if !domain.upcasts_to(&target_domain) {
                self.diagnostics.push(Diagnostic::new(
                    builder.get_location_region(*guard),
                    diagnostics::DriverDomainMismatch {
                        target: target_name.clone(),
                        target_domain: self.render_domain(&target_domain),
                        expr_domain: self.render_domain(domain),
                    },
                ));
            }
        }
    }

    /// Resolves the component a driver statement drives.  Regular
    /// driver targets are registered as references by the component
    /// analysis (including `it`-context rewrites); `initial` targets
    /// are not, so their written path is resolved here, rewriting
    /// `it`/`it.` through the enclosing component.
    fn driver_target(
        &self,
        node: &AstNode<'_>,
        context: Option<ElementId>,
    ) -> Option<ElementId> {
        let target_node = node.driver_target_node()?;
        if let Some(id) = self
            .element_analysis()
            .component_at(target_node.location())
        {
            return Some(id);
        }
        let path = node.target()?;
        let context_path = context
            .and_then(|context| self.element_analysis().path_of(context))
            .map(|p| self.element_analysis().display_path(p));
        let name = resolve_it_path_to_owned(
            node.parsing().string(path),
            context_path.as_ref().map(|path| path.as_bstr()),
        );
        self.element_analysis().resolve_dotted(name.as_bstr())
    }

    /// Checks one `:=:` / `#=#` connection: both operands join to one
    /// domain.  A connection is bidirectional, so neither side is
    /// "expected"; the operands join exactly as the operands of a
    /// combinational expression do — in particular, two distinct
    /// clock domains can never be connected.
    fn check_connection(&mut self, node: &AstNode<'_>) {
        let Some(lhs) = node.connection_lhs() else {
            return;
        };
        let Some(rhs) = node.connection_rhs() else {
            return;
        };
        let lhs_domain = self
            .element_analysis()
            .component_at(lhs.location())
            .and_then(|id| self.component_domain(id));
        let rhs_domain = self
            .element_analysis()
            .component_at(rhs.location())
            .and_then(|id| self.component_domain(id));
        if let (Some(Domain::Sync(lhs_clock)), Some(Domain::Sync(rhs_clock))) =
            (lhs_domain, rhs_domain)
            && lhs_clock != rhs_clock
        {
            self.diagnostics.push(Diagnostic::new(
                node.region(),
                diagnostics::DomainMismatch {
                    left: self.render_domain(&Domain::Sync(lhs_clock)),
                    right: self.render_domain(&Domain::Sync(rhs_clock)),
                },
            ));
        }
    }

    /// Resolves the per-instance mode of every flexible submodule
    /// instance mapped by `bind_submodule_clocks`: the module's usage
    /// decides it.  Every driver, guard, and connection contributor on
    /// a `Sync(c)` domain that touches one of the instance's
    /// components records `c`; an instance touched by one clock is
    /// pinned to `Sync(c)` across all its flexible components, an
    /// untouched instance stays `Flexible` (the all-async mode), and
    /// an instance touched by two clocks is a
    /// `FlexibleInstanceClockConflict`, left `Flexible` so checking
    /// does not cascade.  Runs before the walk, sharing `infer`'s memo
    /// table.
    fn resolve_flexible_instances(
        &mut self,
        node: &AstNode<'_>,
        instances: Vec<FlexibleInstance>,
    ) {
        if instances.is_empty() {
            return;
        }
        let parsing = node.parsing();

        // An owner map from each flexible parent-side component to its
        // instance, and one clock set per instance.
        let mut owner: IndexMap<ElementId, usize> = IndexMap::new();
        for (index, instance) in instances.iter().enumerate() {
            for &component in &instance.components {
                owner.insert(component, index);
            }
        }
        let mut instance_clocks: Vec<IndexSet<BString>> =
            vec![IndexSet::new(); instances.len()];

        // The drivers, with the guards the walk would check them
        // against, and the module's connections: each contributes the
        // clocks of its `Sync`-domain sides to every flexible instance
        // its references touch.
        // The usage scan infers subexpression domains against the
        // pre-pinning world (flexible components still on their clock
        // variables).  Substitution invalidates those domains, so
        // snapshot the memo table and the diagnostics here: after
        // pinning, everything the scan inferred is dropped and the walk
        // re-infers it — and re-reports it — against the pinned
        // parent-view domains.
        let domains_before: IndexSet<AstNodeId> = self.domains.keys().copied().collect();
        let diagnostics_before = self.diagnostics.len();
        let scans: Vec<DriverScan<'_>> = self.collect_driver_checks(node, None, vec![]);
        for scan in &scans {
            // The clock domains in play: the driven component's, the
            // driving expression's (and an indexed write's index's),
            // and the enclosing guards'.
            let mut clocks: Vec<BString> = vec![];
            if let Some(target) = self.driver_target(&scan.driver, scan.context)
                && let Some(Domain::Sync(Clock::Class(clock))) = self.component_domain(target)
            {
                clocks.push(clock);
            }
            if let Some(index) = scan.driver.driver_index()
                && let Some(Domain::Sync(Clock::Class(clock))) = self.infer(&index)
            {
                clocks.push(clock);
            }
            if let Some(rhs) = scan.driver.driver()
                && let Some(Domain::Sync(Clock::Class(clock))) = self.infer(&rhs)
            {
                clocks.push(clock);
            }
            for (domain, _) in &scan.guards {
                if let Domain::Sync(Clock::Class(clock)) = domain {
                    clocks.push(clock.clone());
                }
            }
            if clocks.is_empty() {
                continue;
            }
            let mut regions: Vec<Region> = vec![scan.driver.region()];
            regions.extend(scan.guards.iter().map(|(_, region)| *region));
            self.record_sync_touches(
                parsing,
                &regions,
                &clocks,
                &owner,
                &mut instance_clocks,
            );
        }

        let connections = collect_connections(node);
        for connection in &connections {
            let mut clocks: Vec<BString> = vec![];
            for side in connection
                .connection_lhs()
                .into_iter()
                .chain(connection.connection_rhs())
            {
                if let Some(id) = self
                    .element_analysis()
                    .component_at(side.location())
                    && let Some(Domain::Sync(Clock::Class(clock))) = self.component_domain(id)
                {
                    clocks.push(clock);
                }
            }
            if clocks.is_empty() {
                continue;
            }
            self.record_sync_touches(
                parsing,
                &[connection.region()],
                &clocks,
                &owner,
                &mut instance_clocks,
            );
        }

        // Pin the single-clock instances; report the conflicted ones.
        // An instance touched by no clock leaves its clock variable
        // unbound — the all-async mode: every flexible component of the
        // instance is treated as `Async` in the parent's view.
        // Substitution (`pinning`): a recorded domain never changes
        // once recorded — except here, where the instantiation site
        // substitutes the clock variable.  Everything the usage scan
        // inferred is dropped now, and the walk re-infers it against
        // the substituted parent-view domains.
        let scanned_nodes: Vec<AstNodeId> = self
            .domains
            .keys()
            .copied()
            .filter(|node_id| !domains_before.contains(node_id))
            .collect();
        for node_id in scanned_nodes {
            self.domains.shift_remove(&node_id);
        }
        self.diagnostics.truncate(diagnostics_before);

        for (instance, clocks) in instances.iter().zip(&instance_clocks) {
            let clocks: Vec<BString> = clocks.iter().cloned().collect();
            match clocks.as_slice() {
                [] => {
                    for &component in &instance.components {
                        self.submodule_domains.insert(component, Domain::Async);
                    }
                }
                [clock] => {
                    for &component in &instance.components {
                        self.submodule_domains
                            .insert(component, Domain::sync(clock.clone()));
                    }
                }
                [left, right, ..] => {
                    self.diagnostics.push(Diagnostic::new(
                        instance.region,
                        diagnostics::FlexibleInstanceClockConflict {
                            instance: instance.name.clone(),
                            left: self.render_domain(&Domain::sync(left.clone())),
                            right: self.render_domain(&Domain::sync(right.clone())),
                        },
                    ));
                }
            }
        }
    }

    /// Records, for each instance owning a referenced component under
    /// one of `regions`, every clock in `clocks`.
    fn record_sync_touches(
        &self,
        parsing: &Parsing,
        regions: &[Region],
        clocks: &[BString],
        owner: &IndexMap<ElementId, usize>,
        instance_clocks: &mut [IndexSet<BString>],
    ) {
        for (location, (component_id, _kind)) in
            self.element_analysis().references().iter()
        {
            let Some(&instance) = owner.get(component_id) else {
                continue;
            };
            let reference_region = parsing.ast_node(location.ast_node_id()).region();
            if regions.iter().any(|region| {
                region.package() == reference_region.package()
                    && region.span().contains_span(reference_region.span())
            }) {
                instance_clocks[instance].extend(clocks.iter().cloned());
            }
        }
    }

    /// Collects every driver statement of the module with the guards
    /// the walk would check it against, mirroring `walk`'s guard
    /// propagation, for the flexible-instance usage scan.
    fn collect_driver_checks<'p>(
        &mut self,
        node: &AstNode<'p>,
        context: Option<ElementId>,
        guards: Vec<(Domain, Region)>,
    ) -> Vec<DriverScan<'p>> {
        match node.payload() {
            AstNodePayload::Component(payload) => {
                let name = node.parsing().string(payload.name.text);
                let context = self
                    .element_analysis()
                    .resolve_dotted(name.as_bstr());
                let mut out = vec![];
                for child in node.children() {
                    for scan in self.collect_driver_checks(&child, context, guards.clone()) {
                        out.push(scan);
                    }
                }
                out
            }
            AstNodePayload::Socket(payload) => {
                let name = node.parsing().string(payload.name);
                let context = self
                    .element_analysis()
                    .resolve_dotted(name.as_bstr());
                let mut out = vec![];
                for child in node.children() {
                    for scan in self.collect_driver_checks(&child, context, guards.clone()) {
                        out.push(scan);
                    }
                }
                out
            }
            AstNodePayload::Driver(_) | AstNodePayload::InitialDriver | AstNodePayload::IndexedDriver(_) => {
                vec![DriverScan {
                    driver: node.clone(),
                    context,
                    guards,
                }]
            }
            AstNodePayload::If => {
                // Same rule as the walk: when the guards conflict among
                // themselves, they do not constrain the drivers beneath.
                let joined = self.infer(node);
                let children = node.children();
                let mut out = vec![];
                for (guard, body) in if_arm_children(&children) {
                    let mut arm_guards = guards.clone();
                    if joined.is_some()
                        && let Some(guard) = guard
                        && let Some(domain) = self.infer(guard)
                    {
                        arm_guards.push((domain, guard.region()));
                    }
                    for scan in self.collect_driver_checks(body, context, arm_guards) {
                        out.push(scan);
                    }
                }
                out
            }
            AstNodePayload::Match => {
                self.infer(node);
                let children = node.children();
                let mut arm_guards = guards;
                if let Some(subject) = node.subject()
                    && let Some(domain) = self.infer(&subject)
                {
                    arm_guards.push((domain, subject.region()));
                }
                let mut out = vec![];
                for (_pat, body) in match_arm_children(&children) {
                    for scan in self.collect_driver_checks(body, context, arm_guards.clone()) {
                        out.push(scan);
                    }
                }
                out
            }
            AstNodePayload::Let => {
                self.infer(node);
                let mut out = vec![];
                for child in node.children() {
                    for scan in self.collect_driver_checks(&child, context, guards.clone()) {
                        out.push(scan);
                    }
                }
                out
            }
            _ => {
                let mut out = vec![];
                for child in node.children() {
                    for scan in self.collect_driver_checks(&child, context, guards.clone()) {
                        out.push(scan);
                    }
                }
                out
            }
        }
    }
}

/// A submodule instance of a flexible (zero-clock) module: the
/// parent-side components mapped `Flexible` by the submodule clock
/// binding, resolved per instance by `Clocking::resolve_flexible_instances`.
struct FlexibleInstance {
    name: BString,
    region: Region,
    components: Vec<ElementId>,
}

/// One driver statement of the module with the guards the walk would
/// check it against, collected by the flexible-instance usage scan.
/// Guards are kept as (domain, region): their references are found by
/// region containment.
struct DriverScan<'p> {
    driver: AstNode<'p>,
    context: Option<ElementId>,
    guards: Vec<(Domain, Region)>,
}

/// Collects every `:=:` / `#=#` connection statement of the module
/// (recursively, through it-blocks and component bodies).
fn collect_connections<'p>(node: &AstNode<'p>) -> Vec<AstNode<'p>> {
    if matches!(node.payload(), AstNodePayload::BidirectionalDriver) {
        return vec![node.clone()];
    }
    let mut out = vec![];
    for child in node.children() {
        for connection in collect_connections(&child) {
            out.push(connection);
        }
    }
    out
}

/// The `Component` statements at the top level of a mod def.
fn top_level_components<'p, 'a>(moddef: &AstNode<'p>) -> Vec<AstNode<'p>> {
    moddef
        .children()
        .into_iter()
        .filter(|child| matches!(child.payload(), AstNodePayload::Component(_)))
        .collect()
}

/// Whether any top-level component of the mod def is declared `async`.
fn has_async_components(moddef: &AstNode<'_>) -> bool {
    top_level_components(moddef).into_iter().any(|component| {
        matches!(
            component.payload(),
            AstNodePayload::Component(payload) if payload.is_async
        )
    })
}

/// The declared components of the module that carry no domain clause
/// at all: not `async`, no `on` clause, not Clock-typed (clocks are
/// always `Async` and carry no clause), and not
/// `reg`/`outgoing reg`/`memory` (those can never be `async` at all; a
/// missing clock there is `MissingOnClause`'s business, already
/// reported by the component analysis).  Callers decide what the
/// missing clause means (no clocks, multiple clocks, or
/// `@unsafe_clocks`).
fn unclad_components(
    moddef: &AstNode<'_>,
    parsing: &Parsing,
    element_analysis: &ElementAnalysis,
) -> Vec<(bstr::BString, Region)> {
    top_level_components(moddef)
        .into_iter()
        .filter_map(|component| {
            let AstNodePayload::Component(payload) = component.payload() else {
                unreachable!()
            };
            if payload.is_async || component.on_clause().is_some() {
                return None;
            }
            if matches!(
                payload.kind,
                ComponentKind::Reg
                    | ComponentKind::OutgoingReg
                    | ComponentKind::Memory
            ) {
                return None;
            }
            let name = parsing.string(payload.name.text).to_owned();
            // The declared domain is no guide here: unique-clock
            // inference has already filled every unset domain in a
            // unique-clock module.  The annotation itself is the test.
            if element_analysis
                .resolve_dotted(name.as_bstr())
                .and_then(|id| element_analysis.component(id))
                .and_then(|element| element.typ())
                .is_some_and(|typ| typ == &Type::Clock)
            {
                return None;
            }
            Some((name, component.region()))
        })
        .collect()
}

/// Whether any statement of the mod def (recursively) instantiates a
/// submodule (`mod foo of Bar`).
fn contains_submodule(node: &AstNode<'_>) -> bool {
    if matches!(node.payload(), AstNodePayload::Submodule(_)) {
        return true;
    }
    node.children().into_iter().any(|child| contains_submodule(&child))
}

/// Whether any statement of the mod def (recursively) instantiates a
/// socket (`forward socket foo of Bar`).
fn contains_socket(node: &AstNode<'_>) -> bool {
    if matches!(node.payload(), AstNodePayload::Socket(_)) {
        return true;
    }
    node.children().into_iter().any(|child| contains_socket(&child))
}

/// Whether the mod def carries an `@name` annotation.
fn has_annotation(node: &AstNode<'_>, name: &bstr::BStr) -> bool {
    let parsing = node.parsing();
    node.annotations().into_iter().any(|annotation| {
        annotation
            .annotation_name()
            .map(|annotation_name| parsing.string(annotation_name) == name)
            .unwrap_or(false)
    })
}

