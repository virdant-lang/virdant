//! Implements exhaustiveness and overlap checking for `match`
//! expressions, validating arm patterns against the subject type and
//! detecting unreachable arms, multiple/final `else` clauses, emitting
//! coverage diagnostics.

use bstr::{BString, ByteSlice};
use bstr::BStr;
use indexmap::IndexMap;

use crate::analysis::element::ElementAnalysis;
use crate::analysis::symbols::{SymbolId, SymbolKind};
use crate::common::DriverType;
use crate::common::{Width, WordValue};
use crate::common::source::Region;
use crate::db::{Builder, Db};
use crate::diagnostics::{self, Diagnostic, DiagnosticPayload};
use crate::syntax::ast::{AstNode, match_arm_children};
use crate::syntax::payload::AstNodePayload;
use crate::types::substitute::substitute;
use crate::types::Type;
use crate::util::min_word_width;

/// One case not covered by any arm of a `match`, as structured data.
/// Clients (the `vir ls` "Add missing match cases" quickfix, future
/// explain modes) render from this instead of re-deriving coverage
/// from the rendered diagnostic text.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum MissingCase {
    /// A union ctor or enum enumerant slot which no arm covers.
    Slot(SymbolId),
    /// A word-literal value which no arm covers, together with the
    /// subject's width.  The width travels with the case so renderers
    /// can cap enumeration for wide subjects (the `vir ls` quickfix
    /// skips suggestions for words wider than 10 bits).
    WordLit(u64, Width),
    /// A bit-literal value which no arm covers.
    BitLit(bool),
}

/// The structured result of checking one `match` node: the diagnostics
/// to report, plus the missing cases as structured data.
pub(crate) struct MatchCoverage {
    pub diagnostics: Vec<Diagnostic>,
    /// Cases no arm covers, in reporting order.  Empty when the match
    /// has an `else` (which covers everything) or is exempt from
    /// exhaustiveness checking.
    pub missing: Vec<MissingCase>,
}

pub(crate) fn check_match_coverage(
    builder: &mut Builder,
    match_node: &AstNode<'_>,
    it_context: Option<&BStr>,
    subject_typ: &Type,
) -> MatchCoverage {
    let mut diagnostics: Vec<Diagnostic> = Vec::new();
    let children = match_node.children();
    let arms = match_arm_children(&children);

    // Structural pass: multiple else, else-not-last.
    let mut else_regions: Vec<Region> = Vec::new();
    let mut first_else_idx: Option<usize> = None;
    for (i, (pat, body)) in arms.iter().enumerate() {
        if pat.is_none() {
            else_regions.push(body.region());
            if first_else_idx.is_none() {
                first_else_idx = Some(i);
            }
        }
    }
    for region in else_regions.iter().skip(1) {
        diagnostics.push(Diagnostic::new(region.clone(), DiagnosticPayload::MatchMultipleElse));
    }
    if let Some(idx) = first_else_idx {
        if idx + 1 < arms.len() {
            diagnostics.push(Diagnostic::new(arms[idx].1.region(), DiagnosticPayload::MatchElseNotLast));
        }
    }

    let has_else = first_else_idx.is_some();
    let category = subject_category(builder, subject_typ);
    if matches!(category, Category::Other) {
        return MatchCoverage { diagnostics, missing: Vec::new() };
    }

    // A match whose drivers all target `bus`/`net` components is exempt
    // from exhaustiveness: a missing case drives nothing, leaving the
    // net floating. This covers both statement-level matches and a
    // match written directly as the RHS of a `#=` driver on a net
    // (the tristate idiom).
    let net_exempt = {
        let item = crate::types::typing::item_for(builder, match_node.location());
        if matches!(item.kind(), SymbolKind::ModDef) {
            let element_analysis = builder.get_element_analysis(item.id());
            driver_rhs_net_target(&element_analysis, match_node, it_context)
                || (!match_node.is_expression_position()
                    && arms_only_net_drivers(&element_analysis, it_context, &arms))
        } else {
            false
        }
    };
    if net_exempt {
        return MatchCoverage { diagnostics, missing: Vec::new() };
    }

    // Shape pass: validate every arm pattern against the subject type,
    // in both match positions.  The typing pass validates arm patterns
    // only when a match fails to infer its type (and never for
    // statement-level matches), so this pass is the single authority
    // for pattern shape: ctor patterns must name a variant of a
    // union/enum subject with exactly one sub-pattern per payload
    // parameter, each sub-pattern itself well-formed, and literal
    // patterns must match the subject's type.
    for (pat_opt, _body) in &arms {
        let Some(pat) = pat_opt else { continue };
        check_pat_shape(builder, pat, subject_typ, &mut diagnostics);
    }

    // Coverage pass: record what each arm covers to report overlapping
    // arms and non-exhaustive matches.
    let mut overlap: Option<(Region, BString)> = None;
    let mut covered_syms: IndexMap<SymbolId, (&AstNode<'_>, Region)> = IndexMap::new();
    let mut covered_words: IndexMap<WordValue, Region> = IndexMap::new();
    let mut covered_bits: IndexMap<bool, Region> = IndexMap::new();
    let mut any_pattern_seen = false;

    for (pat_opt, _body) in &arms {
        let Some(pat) = pat_opt else { continue };
        if overlap.is_some() { break; }
        let parsing = builder.get_parsing(pat.package());
        match pat.payload() {
            AstNodePayload::PatIdent(pat_ident) => {
                // Ident patterns match everything, so they overlap with any prior pattern.
                if any_pattern_seen {
                    let name = parsing.string(pat_ident.name).to_str_lossy().into_owned();
                    overlap = Some((pat.region(), name.into()));
                }
                any_pattern_seen = true;
            }
            AstNodePayload::PatDontcare => {
                // Dontcare patterns match everything, so they overlap with any prior pattern.
                if any_pattern_seen {
                    overlap = Some((pat.region(), "?".into()));
                }
                any_pattern_seen = true;
            }
            AstNodePayload::PatCtor(pat_ctor) => {
                let Type::Usual(typedef_id, _args) = subject_typ else {
                    continue;
                };
                let symboltable = builder.get_symboltable();
                let name = parsing.string(pat_ctor.name);
                let Some(sym) = symboltable.slot(*typedef_id, name) else { continue };
                let sym_id = sym.id();
                if let Some((prev_pat, _prev_region)) = covered_syms.get(&sym_id) {
                    // Two arms on the same ctor overlap only when their
                    // sub-patterns overlap: `@Valid(@Valid(x))` and
                    // `@Valid(@Invalid())` are disjoint, while
                    // `@Valid(x)` overlaps any later `@Valid(...)`.
                    if ctor_pats_overlap(prev_pat, pat, subject_typ, builder) {
                        overlap = Some((pat.region(), format!("@{}", name.to_str_lossy()).into()));
                    }
                } else {
                    covered_syms.insert(sym_id, (pat, pat.region()));
                }
                any_pattern_seen = true;
            }
            AstNodePayload::PatEnumerant(pat_enum) => {
                let Type::Usual(typedef_id, _args) = subject_typ else {
                    continue;
                };
                let symboltable = builder.get_symboltable();
                let name = parsing.string(pat_enum.name);
                let Some(sym) = symboltable.slot(*typedef_id, name) else { continue };
                // An enumerant carrying payload parameters must be
                // matched with `@Name(...)`, not `#Name`; it is not
                // covered by a `#Name` pattern.
                if !builder.get_ctor_signature(sym.id()).parameters.is_empty() {
                    continue;
                }
                let sym_id = sym.id();
                if covered_syms.contains_key(&sym_id) {
                    overlap = Some((pat.region(), format!("#{}", name.to_str_lossy()).into()));
                } else {
                    covered_syms.insert(sym_id, (pat, pat.region()));
                }
                any_pattern_seen = true;
            }
            AstNodePayload::PatWordLit(pat_word) => {
                if !matches!(subject_typ, Type::Word(_)) {
                    continue;
                }
                let literal = parsing.string(pat_word.literal).to_str_lossy().into_owned();
                let value = parse_word_literal_value(&literal);
                if covered_words.contains_key(&value) {
                    overlap = Some((pat.region(), format!("{}", value).into()));
                } else {
                    covered_words.insert(value, pat.region());
                }
                any_pattern_seen = true;
            }
            AstNodePayload::PatBitLit(pat_bit) => {
                if !matches!(subject_typ, Type::Bit | Type::Reset) {
                    continue;
                }
                let value = pat_bit.literal;
                if covered_bits.contains_key(&value) {
                    overlap = Some((pat.region(), format!("{}", value).into()));
                } else {
                    covered_bits.insert(value, pat.region());
                }
                any_pattern_seen = true;
            }
            _ => continue,
        }
    }

    if let Some((region, witness)) = overlap {
        diagnostics.push(Diagnostic::new(
            region,
            diagnostics::MatchOverlappingArm { overlap: witness },
        ));
        return MatchCoverage { diagnostics, missing: Vec::new() };
    }

    let missing = compute_missing(
        &category,
        &covered_syms,
        &covered_words,
        &covered_bits,
    );
    let exhausted = missing.is_empty();

    // Statement-level matches whose arm bodies contain only latched drivers
    // (<=) are exempt from exhaustiveness and redundant-else checks.
    let latched_exempt = !match_node.is_expression_position()
        && arms_only_latched_drivers(&arms);
    if latched_exempt {
        return MatchCoverage { diagnostics, missing: Vec::new() };
    }

    if has_else {
        if exhausted {
            diagnostics.push(Diagnostic::new(
                match_node.region(),
                DiagnosticPayload::MatchRedundantElse,
            ));
        }
        // An `else` covers everything, so nothing is missing.
        MatchCoverage { diagnostics, missing: Vec::new() }
    } else if !missing.is_empty() {
        diagnostics.push(Diagnostic::new(
            match_node.region(),
            diagnostics::MatchNotExhaustive {
                subject_typ: crate::types::render::render_type_in_package(
                    builder.db(),
                    match_node.region().package(),
                    subject_typ,
                )
                .into(),
                missing: format_missing(builder.db(), &missing),
            },
        ));
        MatchCoverage { diagnostics, missing }
    } else {
        MatchCoverage { diagnostics, missing }
    }
}

/// Validate a (sub-)pattern of a ctor pattern against the type it is
/// matched against.  The typing pass validates arm patterns only when
/// a match fails to infer its type (and never for statement-level
/// matches), so the coverage pass performs the shape checks for every
/// arm pattern: nested ctor patterns must name a variant of the
/// payload type with one sub-pattern per payload parameter,
/// enumerant patterns must not carry parameters, and literal
/// patterns must match the payload's type.
fn check_pat_shape(
    builder: &mut Builder,
    node: &AstNode<'_>,
    typ: &Type,
    diagnostics: &mut Vec<Diagnostic>,
) {
    match node.payload() {
        AstNodePayload::PatCtor(pat_ctor) => {
            let Type::Usual(typedef_id, args) = typ else {
                diagnostics.push(Diagnostic::new(
                    node.region(),
                    diagnostics::UnresolvedCtor {
                        ctor: node.parsing().string(pat_ctor.name).to_owned(),
                    },
                ));
                return;
            };
            let symboltable = builder.get_symboltable();
            let name = node.parsing().string(pat_ctor.name);
            let Some(sym) = symboltable.slot(*typedef_id, name) else {
                diagnostics.push(Diagnostic::new(
                    node.region(),
                    diagnostics::UnresolvedCtor {
                        ctor: name.to_owned(),
                    },
                ));
                return;
            };
            let sig = builder.get_ctor_signature(sym.id());
            let parameters: Vec<Type> = sig
                .parameters
                .iter()
                .map(|(_param_name, param_typ)| substitute(param_typ, args))
                .collect();
            let children = node.children();
            if children.len() != parameters.len() {
                diagnostics.push(Diagnostic::new(
                    node.region(),
                    diagnostics::PatCtorArity {
                        ctor: name.to_owned(),
                        expected: parameters.len(),
                        actual: children.len(),
                    },
                ));
            } else {
                for (child, param_typ) in children.iter().zip(parameters.iter()) {
                    check_pat_shape(builder, child, param_typ, diagnostics);
                }
            }
        }
        AstNodePayload::PatEnumerant(pat_enumerant) => {
            let Type::Usual(typedef_id, _args) = typ else {
                diagnostics.push(Diagnostic::new(
                    node.region(),
                    diagnostics::Unknown {
                        message: "PatEnumerant expects an enum type".into(),
                    },
                ));
                return;
            };
            let symboltable = builder.get_symboltable();
            let name = node.parsing().string(pat_enumerant.name);
            let Some(sym) = symboltable.slot(*typedef_id, name) else {
                diagnostics.push(Diagnostic::new(
                    node.region(),
                    diagnostics::Unknown {
                        message: "Unknown enumerant name in pattern".into(),
                    },
                ));
                return;
            };
            if !builder.get_ctor_signature(sym.id()).parameters.is_empty() {
                diagnostics.push(Diagnostic::new(
                    node.region(),
                    diagnostics::CtorRequiresArgs {
                        ctor: name.to_owned(),
                    },
                ));
            }
        }
        AstNodePayload::PatWordLit(_) => {
            let Type::Word(width) = typ else {
                diagnostics.push(Diagnostic::new(
                    node.region(),
                    diagnostics::NotWordType {
                        typ: crate::types::render::render_type_in_package(
                            builder.db(),
                            node.region().package(),
                            typ,
                        )
                        .into(),
                    },
                ));
                return;
            };
            let (value, explicit_width) =
                crate::util::parse_word_literal(node.spelling().to_str_lossy().as_ref());
            if let Some(explicit_width) = explicit_width {
                let actual = Type::Word(explicit_width);
                if actual != *typ {
                    diagnostics.push(Diagnostic::new(
                        node.region(),
                        diagnostics::WrongType {
                            expected: crate::types::render::render_type_in_package(
                                builder.db(),
                                node.region().package(),
                                typ,
                            )
                            .into(),
                            actual: crate::types::render::render_type_in_package(
                                builder.db(),
                                node.region().package(),
                                &actual,
                            )
                            .into(),
                        },
                    ));
                    return;
                }
            }
            let minwidth = min_word_width(value);
            if minwidth > *width {
                diagnostics.push(Diagnostic::new(
                    node.region(),
                    diagnostics::DoesntFit {
                        value,
                        width: *width,
                        minwidth,
                    },
                ));
            }
        }
        AstNodePayload::PatBitLit(_) => {
            if !matches!(typ, Type::Bit | Type::Reset) {
                diagnostics.push(Diagnostic::new(
                    node.region(),
                    diagnostics::WrongType {
                        expected: crate::types::render::render_type_in_package(
                            builder.db(),
                            node.region().package(),
                            typ,
                        )
                        .into(),
                        actual: crate::types::render::render_type_in_package(
                            builder.db(),
                            node.region().package(),
                            &Type::Bit,
                        )
                        .into(),
                    },
                ));
            }
        }
        AstNodePayload::PatIdent(pat_ident) => {
            // An ident pattern matches any payload type; with a type
            // ascription (`x : T`), the ascribed type must be the
            // payload's type.
            let Some(typ_node) = node.children().into_iter().next() else { return };
            let Some(ascribed) = builder.get_type_index().type_at(typ_node.location()).cloned()
            else {
                // The ascribed type failed to resolve; the type index
                // already diagnosed it at the type node.
                return;
            };
            if ascribed != *typ {
                let render = |t: &Type| {
                    crate::types::render::render_type_in_package(
                        builder.db(),
                        node.region().package(),
                        t,
                    )
                    .into()
                };
                diagnostics.push(Diagnostic::new(
                    typ_node.region(),
                    diagnostics::PatternAscriptionMismatch {
                        var: node.parsing().string(pat_ident.name).to_owned(),
                        ascribed: render(&ascribed),
                        actual: render(typ),
                    },
                ));
            }
        }
        // Dontcare sub-patterns match any payload type.
        _ => {}
    }
}

/// True when two ctor (`@Name(...)`) patterns on the same subject type
/// can both match a single value.  Arms with different ctors are
/// disjoint; arms with the same ctor overlap exactly when their
/// sub-patterns overlap pairwise.
fn ctor_pats_overlap(
    a: &AstNode<'_>,
    b: &AstNode<'_>,
    subject_typ: &Type,
    builder: &mut Builder,
) -> bool {
    let AstNodePayload::PatCtor(a_ctor) = a.payload() else { return true };
    let AstNodePayload::PatCtor(b_ctor) = b.payload() else { return true };
    let Type::Usual(typedef_id, args) = subject_typ else { return true };
    let symboltable = builder.get_symboltable();
    let a_name = a.parsing().string(a_ctor.name);
    let b_name = b.parsing().string(b_ctor.name);
    let Some(a_sym) = symboltable.slot(*typedef_id, a_name) else { return true };
    let Some(b_sym) = symboltable.slot(*typedef_id, b_name) else { return true };
    if a_sym.id() != b_sym.id() {
        return false;
    }
    let sig = builder.get_ctor_signature(a_sym.id());
    let a_children = a.children();
    let b_children = b.children();
    if a_children.len() != b_children.len() {
        // Arity mismatch is reported by the shape pass; stay
        // conservative.
        return true;
    }
    for ((child_a, child_b), (_param_name, param_typ)) in
        a_children.iter().zip(b_children.iter()).zip(sig.parameters.iter())
    {
        let param_typ = substitute(param_typ, args);
        if !pattern_nodes_overlap(child_a, child_b, &param_typ, builder) {
            return false;
        }
    }
    true
}

/// True when two pattern AST nodes can both match a single value of
/// `typ`.  Ident and dontcare patterns match anything; literal
/// patterns overlap only with the same value; ctor patterns recurse.
fn pattern_nodes_overlap(
    a: &AstNode<'_>,
    b: &AstNode<'_>,
    typ: &Type,
    builder: &mut Builder,
) -> bool {
    use AstNodePayload::*;
    match (a.payload(), b.payload()) {
        (PatIdent(_), _) | (_, PatIdent(_)) => true,
        (PatDontcare, _) | (_, PatDontcare) => true,
        (PatCtor(_), PatCtor(_)) => ctor_pats_overlap(a, b, typ, builder),
        (PatWordLit(lit_a), PatWordLit(lit_b)) => {
            let literal_a = a.parsing().string(lit_a.literal).to_str_lossy().into_owned();
            let literal_b = b.parsing().string(lit_b.literal).to_str_lossy().into_owned();
            parse_word_literal_value(&literal_a) == parse_word_literal_value(&literal_b)
        }
        (PatBitLit(lit_a), PatBitLit(lit_b)) => lit_a.literal == lit_b.literal,
        // Mismatched kinds (e.g. word literal vs ctor) come from a
        // typing error; stay conservative.
        _ => true,
    }
}

fn subtree_only_net_drivers(
    element_analysis: &ElementAnalysis,
    node: &AstNode<'_>,
    it_context: Option<&BStr>,
) -> bool {
    let parsing = node.parsing();
    match node.payload() {
        AstNodePayload::Driver(_) => {
            let Some(target) = node.target() else { return false };
            let path = parsing.string(target).to_owned();
            element_analysis
                .resolve_it(path.as_bstr(), it_context)
                .and_then(|id| element_analysis.component(id))
                .map(|element| element.component_kind().is_net())
                .unwrap_or(false)
        }
        AstNodePayload::BidirectionalDriver => false,
        _ => {
            for child in node.children() {
                if !subtree_only_net_drivers(element_analysis, &child, it_context) {
                    return false;
                }
            }
            true
        }
    }
}

fn arms_only_net_drivers(
    element_analysis: &ElementAnalysis,
    it_context: Option<&BStr>,
    arms: &[(Option<&AstNode<'_>>, &AstNode<'_>)],
) -> bool {
    for (_pat, body) in arms {
        if !subtree_only_net_drivers(element_analysis, body, it_context) {
            return false;
        }
    }
    true
}

fn driver_rhs_net_target(
    element_analysis: &ElementAnalysis,
    match_node: &AstNode<'_>,
    it_context: Option<&BStr>,
) -> bool {
    let Some(parent) = match_node.parent() else { return false };
    if !matches!(parent.payload(), AstNodePayload::Driver(_)) {
        return false;
    }
    let parsing = parent.parsing();
    let Some(target) = parent.target() else { return false };
    let path = parsing.string(target).to_owned();
    element_analysis
        .resolve_it(path.as_bstr(), it_context)
        .and_then(|id| element_analysis.component(id))
        .map(|element| element.component_kind().is_net())
        .unwrap_or(false)
}

fn arms_only_latched_drivers(arms: &[(Option<&AstNode<'_>>, &AstNode<'_>)]) -> bool {
    for (_pat, body) in arms {
        if !subtree_only_latched_drivers(body) {
            return false;
        }
    }
    true
}

fn subtree_only_latched_drivers(node: &AstNode<'_>) -> bool {
    match node.payload() {
        AstNodePayload::Driver(driver) => {
            matches!(driver.driver_type, DriverType::Latched)
        }
        AstNodePayload::BidirectionalDriver => false,
        _ => {
            for child in node.children() {
                if !subtree_only_latched_drivers(&child) {
                    return false;
                }
            }
            true
        }
    }
}

enum Category {
    Union { slots: Vec<(SymbolId, String)> },
    /// Enum slots: `(symbol, name, param_names)`.  A non-empty
    /// `param_names` can only occur on a program that already failed
    /// check_enum_payload_enumerants (enums never declare payload
    /// enumerants); such slots report in ctor form.
    Enum { slots: Vec<(SymbolId, String, Vec<String>)> },
    Bit,
    WordExhaustible { width: Width },
    WordTooWide { width: Width },
    Other,
}

fn subject_category(builder: &mut Builder, subject_typ: &Type) -> Category {
    match subject_typ {
        Type::Bit | Type::Reset => Category::Bit,
        Type::Word(width) => {
            if *width <= 10 {
                Category::WordExhaustible { width: *width }
            } else {
                Category::WordTooWide { width: *width }
            }
        }
        Type::Usual(typedef_id, _args) => {
            let symboltable = builder.get_symboltable();
            let symbol = symboltable.symbol(*typedef_id);
            match symbol.kind() {
                SymbolKind::UnionDef => {
                    let slots: Vec<(SymbolId, String)> = symboltable
                        .slots(*typedef_id)
                        .iter()
                        .map(|s| (s.id(), s.name().to_str_lossy().into_owned()))
                        .collect();
                    Category::Union { slots }
                }
                SymbolKind::EnumDef => {
                    let slots: Vec<(SymbolId, String, Vec<String>)> = symboltable
                        .slots(*typedef_id)
                        .iter()
                        .map(|s| {
                            let params = builder
                                .get_ctor_signature(s.id())
                                .parameters
                                .iter()
                                .map(|(name, _)| name.to_str_lossy().into_owned())
                                .collect();
                            (s.id(), s.name().to_str_lossy().into_owned(), params)
                        })
                        .collect();
                    Category::Enum { slots }
                }
                _ => Category::Other,
            }
        }
        _ => Category::Other,
    }
}

fn compute_missing(
    category: &Category,
    covered_syms: &IndexMap<SymbolId, (&AstNode<'_>, Region)>,
    covered_words: &IndexMap<WordValue, Region>,
    covered_bits: &IndexMap<bool, Region>,
) -> Vec<MissingCase> {
    match category {
        Category::Union { slots } => {
            slots.iter()
                .filter(|(id, _)| !covered_syms.contains_key(id))
                .map(|(id, _)| MissingCase::Slot(*id))
                .collect()
        }
        Category::Enum { slots } => {
            slots.iter()
                .filter(|(id, _, _)| !covered_syms.contains_key(id))
                .map(|(id, _, _)| MissingCase::Slot(*id))
                .collect()
        }
        Category::Bit => {
            let mut missing: Vec<MissingCase> = Vec::new();
            for value in [false, true] {
                if !covered_bits.contains_key(&value) {
                    missing.push(MissingCase::BitLit(value));
                }
            }
            missing
        }
        Category::WordExhaustible { width } => {
            let total: u64 = 1u64 << width;
            let mut missing: Vec<MissingCase> = Vec::new();
            for v in 0..total {
                if !covered_words.contains_key(&v) {
                    missing.push(MissingCase::WordLit(v, *width));
                }
            }
            missing
        }
        Category::WordTooWide { width } => {
            // A wide word is not exhaustible in practice; report a few
            // sample values in the diagnostic.  The width travels with
            // each case so renderers can skip suggesting them.
            let mut missing: Vec<MissingCase> = Vec::new();
            let mut v: u64 = 0;
            while missing.len() < 4 {
                if !covered_words.contains_key(&v) {
                    missing.push(MissingCase::WordLit(v, *width));
                }
                v += 1;
            }
            missing
        }
        Category::Other => Vec::new(),
    }
}

/// Renders a missing case as the pattern spelling a user would write
/// in a `with` arm.  This is the single authority for case spelling:
/// the compiler's "not covered" diagnostic and the `vir ls`
/// "Add missing match cases" quickfix both render through it.
pub fn render_missing_case(db: &Db, case: &MissingCase) -> BString {
    match case {
        MissingCase::Slot(slot_id) => {
            let symboltable = db.get_symboltable();
            let symbol = symboltable.symbol(*slot_id);
            let name = symbol.name();
            let signature = db.get_ctor_signature(*slot_id);
            let parameters: Vec<&BStr> = signature
                .parameters
                .iter()
                .map(|(param_name, _param_typ)| param_name.as_bstr())
                .collect();
            match symbol.kind() {
                SymbolKind::Enumerant => {
                    if parameters.is_empty() {
                        // A nullary enumerant is matched as `#Name`,
                        // except in an enum which also carries payload
                        // enumerants (an already-rejected program):
                        // there `#Name` cannot match, so the ctor form
                        // `@Name()` is the canonical spelling.
                        let has_payload = symbol
                            .parent_id
                            .map(|parent| {
                                symboltable
                                    .slots(parent)
                                    .iter()
                                    .any(|s| !db.get_ctor_signature(s.id()).parameters.is_empty())
                            })
                            .unwrap_or(false);
                        if has_payload {
                            BString::from(format!("@{}()", name))
                        } else {
                            BString::from(format!("#{}", name))
                        }
                    } else {
                        render_ctor_pattern(name, &parameters)
                    }
                }
                // Union ctors always match in ctor form, even when
                // nullary.
                _ => render_ctor_pattern(name, &parameters),
            }
        }
        MissingCase::WordLit(value, _width) => BString::from(format!("{}", value)),
        MissingCase::BitLit(value) => BString::from(format!("{}", value)),
    }
}

fn render_ctor_pattern(name: &BStr, parameters: &[&BStr]) -> BString {
    let mut out: Vec<u8> = Vec::new();
    out.extend_from_slice(b"@");
    out.extend_from_slice(name);
    out.extend_from_slice(b"(");
    for (i, parameter) in parameters.iter().enumerate() {
        if i > 0 { out.extend_from_slice(b", "); }
        out.extend_from_slice(parameter);
    }
    out.extend_from_slice(b")");
    BString::from(out)
}

fn format_missing(db: &Db, missing: &[MissingCase]) -> BString {
    let mut out: Vec<u8> = Vec::new();
    let cap = std::cmp::min(missing.len(), 3);
    for (i, case) in missing.iter().take(cap).enumerate() {
        if i > 0 { out.extend_from_slice(b", "); }
        out.extend_from_slice(&render_missing_case(db, case));
    }
    if missing.len() > 3 {
        out.extend_from_slice(b", ...");
    }
    BString::from(out)
}

fn parse_word_literal_value(literal: &str) -> WordValue {
    let trimmed = if let Some((value, _width)) = literal.split_once('w') {
        value.to_string()
    } else {
        literal.to_string()
    };
    let trimmed = trimmed.replace('_', "");
    if let Some(hex) = trimmed.strip_prefix("0x") {
        u64::from_str_radix(hex, 16).unwrap_or(0)
    } else if let Some(bin) = trimmed.strip_prefix("0b") {
        u64::from_str_radix(bin, 2).unwrap_or(0)
    } else {
        trimmed.parse().unwrap_or(0)
    }
}
