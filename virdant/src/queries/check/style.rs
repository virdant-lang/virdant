use crate::analysis::symbols::{Symbol, SymbolKind};
use crate::db::Builder;
use crate::diagnostics::{self, Diagnostic, DiagnosticPayload};
use crate::syntax::payload::AstNodePayload;

pub(super) fn check(
    builder: &mut Builder,
    items: &[Symbol],
    diagnostics: &mut Vec<Diagnostic>,
) {
    check_terminator_style(builder, items, diagnostics);
    check_default_clause_placement(builder, items, diagnostics);
}

fn check_terminator_style(
    builder: &mut Builder,
    items: &[Symbol],
    diagnostics: &mut Vec<Diagnostic>,
) {
    for item in items {
        if item.kind != SymbolKind::ModDef {
            continue;
        }
        let location = item.location();
        let parsing = builder.get_parsing(location.package());
        let node = parsing.ast_node(location.ast_node_id());
        check_terminator_style_in(&node, diagnostics);
    }
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum ScopeOwner {
    Arm,
    Let,
}

#[derive(Clone, Copy)]
enum ScopeViolation {
    BlockInExpression,
    ValueInStatement,
}

fn scope_violation_payload(
    owner: ScopeOwner,
    violation: ScopeViolation,
) -> DiagnosticPayload {
    match (owner, violation) {
        (ScopeOwner::Arm, ScopeViolation::BlockInExpression) => {
            DiagnosticPayload::ArmBlockNeedsArrow
        }
        (ScopeOwner::Arm, ScopeViolation::ValueInStatement) => {
            DiagnosticPayload::ArmNeedsBlock
        }
        (ScopeOwner::Let, ScopeViolation::BlockInExpression) => {
            DiagnosticPayload::LetBlockNeedsArrow
        }
        (ScopeOwner::Let, ScopeViolation::ValueInStatement) => {
            DiagnosticPayload::LetArrowNeedsBlock
        }
    }
}

fn check_terminator_style_in(
    node: &crate::syntax::ast::AstNode<'_>,
    diagnostics: &mut Vec<Diagnostic>,
) {
    match node.payload() {
        AstNodePayload::If | AstNodePayload::Match => {
            let is_expression = node.is_expression_position();
            let children = node.children();
            let arms: Vec<
                (Option<crate::syntax::ast::AstNode<'_>>, crate::syntax::ast::AstNode<'_>),
            > = if matches!(node.payload(), AstNodePayload::If) {
                crate::syntax::ast::if_arm_children(&children)
                    .into_iter()
                    .map(|(guard, body)| (guard.cloned(), body.clone()))
                    .collect()
            } else {
                crate::syntax::ast::match_arm_children(&children)
                    .into_iter()
                    .map(|(pat, body)| (pat.cloned(), body.clone()))
                    .collect()
            };
            for (_guard, body) in arms {
                check_terminator_body(&body, is_expression, ScopeOwner::Arm, diagnostics);
            }
        }
        AstNodePayload::Let => {
            let is_expression = node.is_expression_position();
            if let Some(body) = node.let_body() {
                check_terminator_body(&body, is_expression, ScopeOwner::Let, diagnostics);
            }
        }
        _ => {}
    }
    for child in node.children() {
        check_terminator_style_in(&child, diagnostics);
    }
}

fn check_terminator_body(
    body: &crate::syntax::ast::AstNode<'_>,
    is_expression: bool,
    owner: ScopeOwner,
    diagnostics: &mut Vec<Diagnostic>,
) {
    let block_children = body.children();
    let single_child = block_children.first();
    let is_single_scope_form = single_child.is_some_and(|c| {
        matches!(
            c.payload(),
            AstNodePayload::If | AstNodePayload::Match | AstNodePayload::Let
        )
    });
    let is_single_expr_block =
        single_child.is_some_and(|c| c.is_expr()) && !is_single_scope_form;

    match body.payload() {
        AstNodePayload::ArmBlock => {
            if is_single_scope_form {
            } else if is_expression {
                if is_single_expr_block || owner == ScopeOwner::Let {
                    diagnostics.push(Diagnostic::new(
                        body.region(),
                        scope_violation_payload(owner, ScopeViolation::BlockInExpression),
                    ));
                }
            } else if is_single_expr_block {
                diagnostics.push(Diagnostic::new(
                    body.region(),
                    scope_violation_payload(owner, ScopeViolation::ValueInStatement),
                ));
            }
        }
        AstNodePayload::If | AstNodePayload::Match | AstNodePayload::Let => {}
        _ if body.is_expr() && !is_expression => {
            diagnostics.push(Diagnostic::new(
                body.region(),
                scope_violation_payload(owner, ScopeViolation::ValueInStatement),
            ));
        }
        _ => {}
    }
}

fn check_default_clause_placement(
    builder: &mut Builder,
    items: &[Symbol],
    diagnostics: &mut Vec<Diagnostic>,
) {
    for item in items {
        if item.kind != SymbolKind::ModDef {
            continue;
        }
        let location = item.location();
        let parsing = builder.get_parsing(location.package());
        let node = parsing.ast_node(location.ast_node_id());
        check_default_clauses_in(&node, &parsing, diagnostics);
    }
}

fn check_default_clauses_in(
    node: &crate::syntax::ast::AstNode<'_>,
    parsing: &crate::syntax::parsing::Parsing,
    diagnostics: &mut Vec<Diagnostic>,
) {
    for child in node.children() {
        if let AstNodePayload::Component(component) = child.payload() {
            if let Some(clause) = child.default_clause() {
                diagnostics.push(Diagnostic::new(
                    clause.region(),
                    diagnostics::DefaultOutsidePlatformPort {
                        port: parsing.string(component.name.text).to_owned(),
                    },
                ));
            }
        }
        check_default_clauses_in(&child, parsing, diagnostics);
    }
}
