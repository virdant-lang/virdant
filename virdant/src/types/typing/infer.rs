//! Implements the type-inference pass of the `Typing` engine,
//! synthesizing a type for an expression from its structure and
//! context, handling references, literals, indexing, binary/unary
//! operators, function calls, constructors, and word operations.

use super::*;
use crate::util::log2;

/// Natural width of a widthless word literal: binary (`0b...`) digits
/// count as one bit each and hex (`0x...`) digits as four bits each,
/// with `_` separators ignored.  Other spellings (e.g. decimal) have
/// no self-evident width and yield `None`.
fn natural_word_width(spelling: &[u8]) -> Option<Width> {
    if let Some(digits) = spelling.strip_prefix(b"0b") {
        Some(digits.iter().filter(|b| **b != b'_').count() as Width)
    } else if let Some(digits) = spelling.strip_prefix(b"0x") {
        Some((digits.iter().filter(|b| **b != b'_').count() * 4) as Width)
    } else {
        None
    }
}

impl Typing {
    pub(super) fn infer<'p>(
        &mut self,
        builder: &mut Builder,
        context: TypingContext,
        node: &AstNode<'p>,
    ) -> Result<Option<Type>, ()> {
        match node.payload() {
            AstNodePayload::ExprReference => Ok(self.infer_reference(builder, context, &node)?),
            AstNodePayload::ExprBitLit(_expr_bit_lit) => {
                self.annotate(&node, &Type::Bit);
                Ok(Some(Type::Bit))
            }
            AstNodePayload::ExprWordLit(_expr_word_lit) => {
                // TODO I shouldn't be doing string manip here.
                let path = node.spelling();
                if path.contains(&b'w') {
                    let parts: Vec<_> = path.split(|ch| *ch == b'w').collect();
                    let width: Width = std::str::from_utf8(parts[1]).unwrap().parse().unwrap();
                    self.annotate(&node, &Type::Word(width));
                    Ok(Some(Type::Word(width)))
                } else {
                    Ok(None)
                }
            }
            AstNodePayload::ExprStrLit(_expr_str_lit) => Ok(self.infer_str(&node)?),
            AstNodePayload::ExprIndex(index) => {
                Ok(self.infer_index(builder, context, &node, index)?)
            }
            AstNodePayload::ExprIndexDyn => {
                Ok(self.infer_index_dyn(builder, context, &node)?)
            }
            AstNodePayload::ExprIndexRange(indexrange) => {
                Ok(self.infer_index_range(builder, context, &node, indexrange)?)
            }
            AstNodePayload::ExprWord => Ok(self.infer_word(builder, context, &node)?),
            AstNodePayload::Match => Ok(self.infer_match(builder, context, &node)?),
            AstNodePayload::ExprAs => {
                let subject = node.child(0);
                let typ_node = node.child(1);
                let maybe_typ = builder
                    .get_type_index()
                    .type_at(typ_node.location())
                    .cloned();
                if let Some(typ) = maybe_typ {
                    let _ = self.check(builder, context, &subject, &typ);
                    self.annotate(&node, &typ);
                    Ok(Some(typ))
                } else {
                    // The `as` type failed to resolve; the type index
                    // already diagnosed it at the type node.  Flag the
                    // expression so the validate pass does not cascade
                    // "Missing annotation" noise.
                    self.flag_unknown(node, "The type in `as` could not be resolved");
                    Err(())
                }
            }
            AstNodePayload::ExprBinOp(_expr_bin_op) => self.infer_binop(builder, context, node),
            AstNodePayload::Let => self.infer_let(builder, context, node),
            AstNodePayload::ExprUnOp(expr_un_op) => {
                self.infer_unop(builder, context, node, expr_un_op.op)
            }
            AstNodePayload::ExprTap => self.infer_tap(builder, node),
            AstNodePayload::ExprFn => self.infer_fn(builder, context, node),
            AstNodePayload::ExprField(field) => self.infer_field(builder, context, node, field),
            AstNodePayload::ExprCtor(_expr_ctor) => {
                // Constructors are not inferred from their arguments:
                // they are checked against an expected type, which
                // supplies the type arguments of the enclosing type.
                Ok(None)
            }
            AstNodePayload::ExprParen => {
                if let Some(typ) = self.infer(builder, context, &node.subject().unwrap())? {
                    self.annotate(&node, &typ);
                    Ok(Some(typ))
                } else {
                    Ok(None)
                }
            }
            _ => Ok(None),
        }
    }

    /// Infer a `match` expression from its arm bodies: every arm body
    /// must infer to the same type.  Arm patterns are validated (and
    /// annotated) only by the check pass's `check_match`, which runs
    /// whenever this inference fails.  When the subject or any arm body
    /// is uninferable (or the arms disagree), infer nothing: the caller
    /// falls back to checking the match against an expected type.
    fn infer_match<'p>(
        &mut self,
        builder: &mut Builder,
        context: TypingContext,
        node: &AstNode<'p>,
    ) -> Result<Option<Type>, ()> {
        let subject = node.subject().unwrap();
        let Some(subject_typ) = self.infer(builder, context.clone(), &subject)? else {
            // Do not flag here: the check pass re-infers the subject and
            // reports CantInfer exactly once.
            return Ok(None);
        };

        let children = node.children();
        let mut result: Option<Type> = None;
        let mut idx = 1;
        while idx < children.len() {
            if children[idx].is_pat() {
                let pat = &children[idx];
                let expr = &children[idx + 1];
                let arm_context = super::extend_context_with_stmt_match_pat(
                    builder, pat, &subject_typ, context.clone(),
                );
                match self.infer_match_arm_expr(builder, arm_context, expr)? {
                    Some(typ) => {
                        if let Some(prev) = &result {
                            if prev != &typ {
                                return Ok(None);
                            }
                        } else {
                            result = Some(typ);
                        }
                    }
                    None => return Ok(None),
                }
                idx += 2;
            } else {
                let expr = &children[idx];
                match self.infer_match_arm_expr(builder, context.clone(), expr)? {
                    Some(typ) => {
                        if let Some(prev) = &result {
                            if prev != &typ {
                                return Ok(None);
                            }
                        } else {
                            result = Some(typ);
                        }
                    }
                    None => return Ok(None),
                }
                idx += 1;
            }
        }

        if let Some(typ) = &result {
            self.annotate(node, typ);
        }
        Ok(result)
    }

    /// Infer the body expression of a match arm.  Falls back to the
    /// natural width of widthless binary/hex word literals (`0b0001`,
    /// `0x5A`), whose width comes from their digit count rather than
    /// from the surrounding context.  The literal node is annotated
    /// with its natural width so downstream queries find a type even
    /// when the surrounding `check` short-circuits on the inferred
    /// match type.
    fn infer_match_arm_expr<'p>(
        &mut self,
        builder: &mut Builder,
        context: TypingContext,
        expr: &AstNode<'p>,
    ) -> Result<Option<Type>, ()> {
        if let Some(typ) = self.infer(builder, context, expr)? {
            return Ok(Some(typ));
        }
        if let AstNodePayload::ExprWordLit(_) = expr.payload() {
            let spelling = expr.spelling();
            if let Some(width) = natural_word_width(spelling) {
                let typ = Type::Word(width);
                self.annotate(expr, &typ);
                return Ok(Some(typ));
            }
        }
        Ok(None)
    }

    fn infer_word<'p>(
        &mut self,
        builder: &mut Builder,
        context: TypingContext,
        node: &AstNode<'p>,
    ) -> Result<Option<Type>, ()> {
        // We can assume we have a width-less WordLit here, since it would have been inferred earlier.
        let mut total_width = 0;
        let mut uninferred_child = false;
        let args = node.args().unwrap();

        for child in args {
            match self.infer(builder, context.clone(), &child) {
                // A widthless argument contributes no width: report
                // CantInfer at that argument and bail out below,
                // without annotating the node, so the check pass does
                // not cascade a spurious "Wrong type" on top of the
                // partial width.
                Ok(None) => {
                    self.diagnostics.push(Diagnostic::new(
                        child.region(),
                        DiagnosticPayload::CantInfer,
                    ));
                    uninferred_child = true;
                }
                Ok(Some(typ)) => {
                    let width = match &typ {
                        Type::Bit | Type::Reset => 1,
                        Type::Word(w) => *w,
                        Type::Usual(_symbol_id, _args) => {
                            if !typ.is_mono() {
                                self.diagnostics.push(Diagnostic::new(
                                    node.region(),
                                    diagnostics::Todo {
                                        message: "Generic type in word(...) is not supported yet".into(),
                                    },
                                ));
                                0
                            } else {
                                crate::types::width::type_width(builder, &typ)
                            }
                        }
                        Type::Param(_) | Type::Clock => {
                            self.diagnostics.push(Diagnostic::new(
                                node.region(),
                                diagnostics::Todo {
                                    message: format!("Invalid type in word(...): {typ:?}").into(),
                                },
                            ));
                            uninferred_child = true;
                            0
                        }
                    };
                    total_width += width;
                }
                Err(_) => uninferred_child = true,
            }
        }

        if uninferred_child {
            return Err(());
        }

        self.annotate(&node, &Type::Word(total_width));
        Ok(Some(Type::Word(total_width)))
    }

    fn infer_str<'p>(&mut self, _node: &AstNode<'p>) -> Result<Option<Type>, ()> {
        // TODO
        Ok(None)
    }

    /// Infer an expression-position `let` without an expected type:
    /// check each binding's RHS (annotating it in this pass and
    /// registering the beta-reduction cache), then infer the body's
    /// type.
    fn infer_let<'p>(
        &mut self,
        builder: &mut Builder,
        context: TypingContext,
        node: &AstNode<'p>,
    ) -> Result<Option<Type>, ()> {
        for binding in node.let_bindings() {
            let Some(rhs) = binding.let_binding_expr() else { continue };
            // The RHS's expected type: the ascribed type for typed
            // bindings, or (untyped) the expected type at the binding's
            // first use in the body — the same query that types the
            // binding RHS's own expr root.
            let result = match builder
                .get_expected_type(crate::types::ExprRoot::new(rhs.location()))
            {
                Some(expected_rhs) => {
                    let result = self.check(builder, context.clone(), &rhs, &expected_rhs);
                    self.let_attempts
                        .insert(rhs.id(), if result.is_ok() { Some(expected_rhs) } else { None });
                    result
                }
                None => match self.infer(builder, context.clone(), &rhs) {
                    // `infer` annotates the RHS node itself when it
                    // succeeds — no extra annotation here, or the node
                    // would be annotated twice.
                    Ok(Some(typ)) => {
                        self.let_attempts.insert(rhs.id(), Some(typ));
                        Ok(())
                    }
                    Ok(None) => {
                        self.flag_cant_infer(&rhs);
                        self.let_attempts.insert(rhs.id(), None);
                        Err(())
                    }
                    Err(()) => {
                        self.let_attempts.insert(rhs.id(), None);
                        Err(())
                    }
                },
            };
            if result.is_err() {
                return Err(());
            }
        }

        let Some(body) = node.let_body() else {
            self.flag_unknown(node, "let without a body");
            return Err(());
        };
        if matches!(body.payload(), AstNodePayload::ArmBlock) {
            // A `{ ... }` body drives signals but produces no value;
            // the `let` sits in a position that requires an expression.
            self.diagnostics.push(Diagnostic::new(
                node.region(),
                diagnostics::DiagnosticPayload::BlockAsExpression,
            ));
            return Err(());
        }
        match self.infer(builder, context, &body)? {
            Some(typ) => {
                self.annotate(node, &typ);
                Ok(Some(typ))
            }
            None => Ok(None),
        }
    }

    fn infer_binop<'p>(
        &mut self,
        builder: &mut Builder,
        context: TypingContext,
        node: &AstNode<'p>,
    ) -> Result<Option<Type>, ()> {
        let lhs = node.child(0);
        let rhs = node.child(1);

        let AstNodePayload::ExprBinOp(binop) = node.payload() else {
            unreachable!()
        };
        match binop.op {
            BinOp::Lt | BinOp::Lte | BinOp::Gt | BinOp::Gte | BinOp::Eq | BinOp::Neq => {
                // A comparison is inferrable whenever either operand
                // is inferrable.  If both are, they must be
                // compatible; if only one is, the other is checked
                // against it.  The result is always a Bit.
                let lhs_typ = self.infer(builder, context.clone(), &lhs)?;
                let rhs_typ = self.infer(builder, context.clone(), &rhs)?;
                match (lhs_typ, rhs_typ) {
                    (Some(lhs_typ), Some(rhs_typ)) => {
                        if !Self::compatible_typs(&lhs_typ, &rhs_typ) {
                            self.flag_wrong_type(builder, node, &lhs_typ, &rhs_typ);
                            return Err(());
                        }
                    }
                    (Some(lhs_typ), None) => {
                        self.check(builder, context.clone(), &rhs, &lhs_typ)?;
                    }
                    (None, Some(rhs_typ)) => {
                        self.check(builder, context.clone(), &lhs, &rhs_typ)?;
                    }
                    (None, None) => {
                        self.flag_cant_infer(node);
                        return Err(());
                    }
                }
                self.annotate(node, &Type::Bit);
                Ok(Some(Type::Bit))
            }
            BinOp::Add | BinOp::Sub | BinOp::And | BinOp::Or | BinOp::Xor => {
                // An arithmetic/bitwise op is inferrable whenever
                // either operand is inferrable.  If both are, they
                // must be compatible; if only one is, the other is
                // checked against it.  The result takes their common
                // type.
                let lhs_typ = self.infer(builder, context.clone(), &lhs)?;
                let rhs_typ = self.infer(builder, context.clone(), &rhs)?;
                let typ = match (lhs_typ, rhs_typ) {
                    (Some(lhs_typ), Some(rhs_typ)) => {
                        if !Self::compatible_typs(&lhs_typ, &rhs_typ) {
                            self.flag_wrong_type(builder, node, &lhs_typ, &rhs_typ);
                            return Err(());
                        }
                        lhs_typ
                    }
                    (Some(lhs_typ), None) => {
                        self.check(builder, context.clone(), &rhs, &lhs_typ)?;
                        lhs_typ
                    }
                    (None, Some(rhs_typ)) => {
                        self.check(builder, context.clone(), &lhs, &rhs_typ)?;
                        rhs_typ
                    }
                    (None, None) => {
                        self.flag_cant_infer(node);
                        return Err(());
                    }
                };
                self.annotate(node, &typ);
                Ok(Some(typ))
            }
            BinOp::AddCarry | BinOp::SubBorrow => {
                // Add-with-carry / subtract-with-borrow work like `Add`
                // / `Sub`: both operands must be compatible, and a
                // width-less operand is checked against the other's
                // type.  The result is the operands' common type
                // widened by one bit, carrying the carry-out (for
                // `AddCarry`) or the borrow-out (for `SubBorrow`) in
                // the most-significant bit.
                let lhs_typ = self.infer(builder, context.clone(), &lhs)?;
                let rhs_typ = self.infer(builder, context.clone(), &rhs)?;
                let typ = match (lhs_typ, rhs_typ) {
                    (Some(lhs_typ), Some(rhs_typ)) => {
                        if !Self::compatible_typs(&lhs_typ, &rhs_typ) {
                            self.flag_wrong_type(builder, node, &lhs_typ, &rhs_typ);
                            return Err(());
                        }
                        lhs_typ
                    }
                    (Some(lhs_typ), None) => {
                        self.check(builder, context.clone(), &rhs, &lhs_typ)?;
                        lhs_typ
                    }
                    (None, Some(rhs_typ)) => {
                        self.check(builder, context.clone(), &lhs, &rhs_typ)?;
                        rhs_typ
                    }
                    (None, None) => {
                        self.flag_cant_infer(node);
                        return Err(());
                    }
                };
                let typ = match typ {
                    Type::Word(w) => Type::Word(w + 1),
                    // A `Bit` is a one-bit word: adding two of them
                    // with carry produces a two-bit result.
                    Type::Bit => Type::Word(2),
                    typ => typ,
                };
                self.annotate(node, &typ);
                Ok(Some(typ))
            }
            BinOp::LogicalAnd | BinOp::LogicalOr | BinOp::LogicalXor => {
                let lhs_ok = self
                    .check(builder, context.clone(), &lhs, &Type::Bit)
                    .is_ok();
                let rhs_ok = self.check(builder, context, &rhs, &Type::Bit).is_ok();
                if lhs_ok && rhs_ok {
                    self.annotate(node, &Type::Bit);
                    Ok(Some(Type::Bit))
                } else {
                    Err(())
                }
            }
        }
    }

    fn infer_index_dyn<'p>(
        &mut self,
        builder: &mut Builder,
        context: TypingContext,
        node: &AstNode<'p>,
    ) -> Result<Option<Type>, ()> {
        // Dynamic index: a[i] where a: Word[n], i: Word[k], and n == 2^k
        let subject = node.subject().unwrap();
        let index = node.index().unwrap();

        // A memory read: the subject resolves to a `memory`
        // component; the index must be exactly `Word[k]` where
        // `depth == 2^k`, and the result is the element type.
        {
            let element_analysis = builder.get_element_analysis(self.item.id());
            if let Some(memory) = element_analysis.component_at(subject.location()) {
                if element_analysis.component(memory).unwrap().component_kind() == ComponentKind::Memory {
                    return self.infer_memory_read_dyn(builder, context, node, &subject, &index, memory);
                }
            }
        }

        // Infer subject type: a must be Word[n]
        let Ok(Some(subject_typ)) = self.infer(builder, context.clone(), &subject) else {
            self.flag_cant_infer(&subject);
            return Err(());
        };

        let Type::Word(n) = subject_typ else {
            self.diagnostics.push(Diagnostic::new(
                subject.region(),
                diagnostics::IndexNotWordType {
                    typ: crate::types::render::render_type_in_package(
                        builder.db(),
                        subject.region().package(),
                        &subject_typ,
                    )
                    .into(),
                },
            ));
            return Err(());
        };

        let k = match log2(n) {
            Some(k) => k,
            None => {
                self.diagnostics.push(Diagnostic::new(
                    node.region(),
                    diagnostics::InvalidWordIndexWidth {
                        array_width: n,
                        index_width: 0,
                    },
                ));
                return Err(());
            }
        };

        let expected_index_type = Type::Word(k);

        self.check(builder, context, &index, &expected_index_type)?;

        self.annotate(node, &Type::Bit);
        Ok(Some(Type::Bit))
    }

    /// Mark a memory read's subject (a bare reference to the memory
    /// component) as a resolved component reference, mirroring what
    /// `infer_reference` does for ordinary references.  `infer_reference`
    /// itself never runs for these subjects — the read paths resolve
    /// the memory directly so the index rule can use the depth,
    /// not the element width.
    fn tag_memory_subject(
        &mut self,
        memory: ElementId,
        path: BString,
        subject: &AstNode<'_>,
        elem_typ: &Type,
    ) {
        let referent = Referent::Component(memory);
        self.tags
            .insert(subject.location(), Tag::ReferentResolution(referent));
        self.use_component(path.as_bstr(), subject.location());
        // Annotate the subject like `infer_reference` would: the node
        // is an expression in the tree, and the validate pass flags
        // un-annotated expression nodes.  (The element type is nominal
        // here — a bare memory reference is not a valid expression,
        // but the read node's own type is what consumers use.)
        self.annotate(subject, elem_typ);
    }

    /// A dynamic memory read `mem[dyn idx]`: the index must be
    /// exactly `Word[k]` where `depth == 2^k`, and the read's type is
    /// the element type.
    fn infer_memory_read_dyn(
        &mut self,
        builder: &mut Builder,
        context: TypingContext,
        node: &AstNode<'_>,
        subject: &AstNode<'_>,
        index: &AstNode<'_>,
        memory: ElementId,
    ) -> Result<Option<Type>, ()> {
        let element_analysis = builder.get_element_analysis(self.item.id());
        let memory_element = element_analysis.component(memory).unwrap();
        let Some(element_typ) = memory_element.typ().cloned() else {
            // The memory's element type failed to resolve; the type
            // index already diagnosed it at the declaration.  Record
            // the referent so the validate pass's
            // `has_unresolved_referent` guard recognizes the cascade
            // instead of flagging "Missing annotation".
            self.tags.insert(
                subject.location(),
                Tag::ReferentResolution(Referent::Component(memory)),
            );
            self.use_component(element_analysis.path_string(memory).as_bstr(), subject.location());
            return Err(());
        };
        self.tag_memory_subject(memory, element_analysis.path_string(memory), subject, &element_typ);
        self.annotate(node, &element_typ);
        // An invalid depth was already diagnosed at the declaration;
        // the node keeps its (element) type.  Type the index so its
        // nodes carry annotations, and flag it if it stays
        // uninferred so the validate pass does not cascade "Missing
        // annotation" noise.
        let Some(depth) = memory_element.depth() else {
            if matches!(self.infer(builder, context.clone(), index), Ok(None)) {
                self.flag_cant_infer(index);
            }
            return Err(());
        };
        // The depth is validated as a power of two by the component
        // analysis; `trailing_zeros` extracts `k` (`depth == 2^k`).
        let k = depth.trailing_zeros() as Width;

        // The index must be exactly `Word[k]`.
        let expected = Type::Word(k);
        match self.infer(builder, context, index)? {
            Some(actual) if actual == expected => {}
            Some(actual) => {
                self.diagnostics.push(Diagnostic::new(
                    index.region(),
                    diagnostics::MemoryIndexWidth {
                        component: element_analysis.path_string(memory),
                        expected: k,
                        got: format!("{actual}").into(),
                    },
                ));
                return Err(());
            }
            None => {
                self.flag_cant_infer(index);
                return Err(());
            }
        }

        self.annotate(node, &element_typ);
        Ok(Some(element_typ))
    }

    /// A constant memory read `mem[c]`: the result
    /// is the element type; the index must name a word in range.
    fn infer_memory_read_const(
        &mut self,
        builder: &mut Builder,
        node: &AstNode<'_>,
        subject: &AstNode<'_>,
        index: payload::ExprIndex,
        memory: ElementId,
    ) -> Result<Option<Type>, ()> {
        let element_analysis = builder.get_element_analysis(self.item.id());
        let memory_element = element_analysis.component(memory).unwrap();
        let Some(element_typ) = memory_element.typ().cloned() else {
            // The memory's element type failed to resolve; the type
            // index already diagnosed it at the declaration.  Record
            // the referent so the validate pass's
            // `has_unresolved_referent` guard recognizes the cascade
            // instead of flagging "Missing annotation".
            self.tags.insert(
                subject.location(),
                Tag::ReferentResolution(Referent::Component(memory)),
            );
            self.use_component(element_analysis.path_string(memory).as_bstr(), subject.location());
            return Err(());
        };
        self.tag_memory_subject(memory, element_analysis.path_string(memory), subject, &element_typ);
        self.annotate(node, &element_typ);
        let Some(depth) = memory_element.depth() else {
            return Err(());
        };

        if index.index as u32 >= depth {
            self.diagnostics.push(Diagnostic::new(
                node.region(),
                diagnostics::MemoryIndexOutOfRange {
                    depth,
                    index: index.index as u32,
                },
            ));
            return Err(());
        }

        self.annotate(node, &element_typ);
        Ok(Some(element_typ))
    }

    fn infer_index<'p>(
        &mut self,
        builder: &mut Builder,
        context: TypingContext,
        node: &AstNode<'p>,
        index: payload::ExprIndex,
    ) -> Result<Option<Type>, ()> {
        let subject = node.subject().unwrap();
        let region = node.region();

        // A memory read at a constant index: the
        // result is the element type; the index must be in range.
        {
            let element_analysis = builder.get_element_analysis(self.item.id());
            if let Some(memory) = element_analysis.component_at(subject.location()) {
                if element_analysis.component(memory).unwrap().component_kind() == ComponentKind::Memory {
                    return self.infer_memory_read_const(builder, node, &subject, index, memory);
                }
            }
        }
        if let Some(subject_typ) = self.infer(builder, context, &subject)? {
            self.typs.insert(subject.id(), subject_typ.clone());
            if let Type::Word(width) = &subject_typ {
                // TODO check
                if index.index < *width {
                    self.annotate(&node, &Type::Bit);
                    Ok(Some(Type::Bit))
                } else {
                    self.diagnostics.push(Diagnostic::new(
                        region,
                        diagnostics::IndexOutOfBounds {
                            array_width: *width,
                            index: index.index,
                        },
                    ));
                    Err(())
                }
            } else {
                // Mirror infer_index_dyn: a non-Word subject is a real
                // error, not a TODO.  The Error-level diagnostic also
                // keeps the validate pass from cascading "Missing
                // annotation" noise.
                self.diagnostics.push(Diagnostic::new(
                    subject.region(),
                    diagnostics::IndexNotWordType {
                        typ: crate::types::render::render_type_in_package(
                            builder.db(),
                            subject.region().package(),
                            &subject_typ,
                        )
                        .into(),
                    },
                ));
                Err(())
            }
        } else {
            self.flag_cant_infer(&subject);
            Err(())
        }
    }

    fn infer_index_range<'p>(
        &mut self,
        builder: &mut Builder,
        context: TypingContext,
        node: &AstNode<'p>,
        indexrange: payload::ExprIndexRange,
    ) -> Result<Option<Type>, ()> {
        let subject = node.subject().unwrap();
        let region = node.region();

        // A memory cannot be sliced: index it to a
        // word first, then slice the word.
        {
            let element_analysis = builder.get_element_analysis(self.item.id());
            if let Some(memory) = element_analysis.component_at(subject.location()) {
                if element_analysis.component(memory).unwrap().component_kind() == ComponentKind::Memory {
                    self.diagnostics.push(Diagnostic::new(
                        node.region(),
                        diagnostics::MemoryUsedWithoutIndex {
                            component: element_analysis.path_string(memory),
                        },
                    ));
                    return Err(());
                }
            }
        }
        if let Some(subject_typ) = self.infer(builder, context, &subject)? {
            self.typs.insert(subject.id(), subject_typ.clone());
            if let Type::Word(width) = &subject_typ {
                if indexrange.index_lo > indexrange.index_hi {
                    self.diagnostics.push(Diagnostic::new(
                        region,
                        diagnostics::InvalidIndexRange {
                            array_width: *width,
                            index_hi: indexrange.index_hi,
                            index_lo: indexrange.index_lo,
                        },
                    ));
                    Err(())
                } else if indexrange.index_hi > *width {
                    self.diagnostics.push(Diagnostic::new(
                        region,
                        diagnostics::IndexRangeOutOfBounds {
                            array_width: *width,
                            index_hi: indexrange.index_hi,
                            index_lo: indexrange.index_lo,
                        },
                    ));
                    Err(())
                } else {
                    let typ = Type::Word(indexrange.index_hi - indexrange.index_lo);
                    self.annotate(&node, &typ);
                    Ok(Some(typ))
                }
            } else {
                // Mirror infer_index_dyn: a non-Word subject is a real
                // error, not a TODO.  The Error-level diagnostic also
                // keeps the validate pass from cascading "Missing
                // annotation" noise.
                self.diagnostics.push(Diagnostic::new(
                    subject.region(),
                    diagnostics::IndexNotWordType {
                        typ: crate::types::render::render_type_in_package(
                            builder.db(),
                            subject.region().package(),
                            &subject_typ,
                        )
                        .into(),
                    },
                ));
                Err(())
            }
        } else {
            self.flag_cant_infer(&subject);
            Err(())
        }
    }

    fn infer_field<'p>(
        &mut self,
        builder: &mut Builder,
        context: TypingContext,
        node: &AstNode<'p>,
        field: payload::ExprField,
    ) -> Result<Option<Type>, ()> {
        // A field projection `foo->x` infers from its subject: once the
        // subject's type is known (a struct typedef with type arguments),
        // the field's type is fully determined by the struct definition.
        let subject = node.subject().unwrap();
        let Some(subject_typ) = self.infer(builder, context, &subject)? else {
            // Subject couldn't be inferred; leave the projection uninferred.
            // In check mode, check_field produces the diagnostic.
            return Ok(None);
        };

        let Type::Usual(typedef_id, args) = &subject_typ else {
            self.flag_unknown(node, "Should be a typedef type");
            return Err(());
        };

        let struct_fields = builder.get_struct_fields(*typedef_id);
        let field_name = node.parsing().string(field.field);

        let Some(struct_field) = struct_fields
            .into_iter()
            .filter(|field_| field_.name() == field_name)
            .next()
        else {
            self.flag_unknown(node, format!("Unknown field {field_name}"));
            return Err(());
        };

        let Some(field_typ) = struct_field.typ() else {
            // The field's declared type failed to resolve; the type
            // index already diagnosed it at the struct definition.
            // Error-level so the validate pass does not cascade
            // "Missing annotation" noise.
            self.flag_unknown(node, format!("Type of field {field_name} could not be resolved"));
            return Err(());
        };
        // Substitute the generic parameters of the struct def with the
        // type arguments at this use site.
        let field_typ = substitute(field_typ, args);

        self.annotate(node, &field_typ);
        Ok(Some(field_typ))
    }

    fn infer_fn<'p>(
        &mut self,
        builder: &mut Builder,
        context: TypingContext,
        node: &AstNode<'p>,
    ) -> Result<Option<Type>, ()> {
        let children = node.children();
        let fn_ofness = node.child(0);
        let args = &children[1..];

        let AstNodePayload::Ofness(ofness) = fn_ofness.payload() else {
            unreachable!()
        };
        let fn_name = fn_ofness.parsing().string(ofness.name);
        //        let fn_item = builder.get_symboltable().resolve_item_in_package(fn_name, node.package());
        let fn_name: &[u8] = fn_name.into();

        match fn_name {
            b"any" => {
                // TODO stricter type checking
                if let Some(_typ) = self.infer(builder, context, &args[0])? {
                    self.tags
                        .insert(node.location(), Tag::PrimitiveResolution(Primitive::Any));
                    self.annotate(node, &Type::Bit);
                    Ok(Some(Type::Bit))
                } else {
                    todo!()
                }
            }
            b"all" => {
                // TODO stricter type checking
                if let Some(_typ) = self.infer(builder, context, &args[0])? {
                    self.tags
                        .insert(node.location(), Tag::PrimitiveResolution(Primitive::All));
                    self.annotate(node, &Type::Bit);
                    Ok(Some(Type::Bit))
                } else {
                    todo!()
                }
            }
            b"word" => {
                self.tags
                    .insert(node.location(), Tag::PrimitiveResolution(Primitive::Word));
                self.infer_word(builder, context, &node)
            }
            b"mux" => {
                self.tags
                    .insert(node.location(), Tag::PrimitiveResolution(Primitive::Mux));
                self.infer_mux(builder, context, node, args)
            }
            b"asclock" => {
                self.tags
                    .insert(node.location(), Tag::PrimitiveResolution(Primitive::AsClock));
                let subject = node.subject().unwrap();

                // Infer the subject directly rather than checking it
                // against Bit: a `check` here would annotate the
                // subject even when this function goes on to return
                // `Ok(None)`, and a later visit would annotate it
                // again.
                match self.infer(builder, context, &subject)? {
                    Some(typ) if matches!(typ, Type::Bit | Type::Reset) => {
                        self.annotate(&node, &Type::Clock);
                        Ok(Some(Type::Clock))
                    }
                    Some(typ) => {
                        self.flag_wrong_type(builder, node, &Type::Bit, &typ);
                        Err(())
                    }
                    None => Ok(None),
                }
            }
            _ => Ok(None),
        }
    }

    /// Infer the type of a `mux(cond, a, b)` expression.
    ///
    /// A mux is inferrable whenever either of its data arms (`a` or
    /// `b`) is inferrable.  If both arms are inferrable, they must
    /// match.  If only one is, the other is checked against it.
    ///
    /// When neither arm is inferrable, the condition is left
    /// untouched for `check_mux`, which is reached exactly when this
    /// function returns `Ok(None)`.
    fn infer_mux<'p>(
        &mut self,
        builder: &mut Builder,
        context: TypingContext,
        node: &AstNode<'p>,
        args: &[AstNode<'p>],
    ) -> Result<Option<Type>, ()> {
        // mux(cond, a, b) requires exactly 3 arguments
        if args.len() != 3 {
            self.flag_unknown(node, format!("mux requires exactly 3 arguments, got {}", args.len()));
            return Err(());
        }

        let cond = &args[0];
        let a = &args[1];
        let b = &args[2];

        let a_typ = self.infer(builder, context.clone(), a)?;
        let b_typ = self.infer(builder, context.clone(), b)?;

        let typ = match (a_typ, b_typ) {
            (None, None) => return Ok(None),
            (Some(a_typ), Some(b_typ)) => {
                if !Self::compatible_typs(&a_typ, &b_typ) {
                    self.flag_wrong_type(builder, node, &a_typ, &b_typ);
                    return Err(());
                }
                a_typ
            }
            (Some(typ), None) => {
                self.check(builder, context.clone(), b, &typ)?;
                typ
            }
            (None, Some(typ)) => {
                self.check(builder, context.clone(), a, &typ)?;
                typ
            }
        };

        // The mux is inferrable from its arms, so the condition is
        // checked here rather than in `check_mux`.
        self.check(builder, context.clone(), cond, &Type::Bit)?;

        self.annotate(node, &typ);
        Ok(Some(typ))
    }

    fn infer_unop<'p>(
        &mut self,
        builder: &mut Builder,
        context: TypingContext,
        node: &AstNode<'p>,
        op: UnOp,
    ) -> Result<Option<Type>, ()> {
        let subject = node.subject().unwrap();

        match op {
            UnOp::Inv | UnOp::Neg => {
                let Some(subject_typ) = self.infer(builder, context, &subject)? else {
                    self.flag_cant_infer(&subject);
                    return Err(());
                };

                if let Type::Word(width) = subject_typ {
                    self.annotate(&node, &Type::Word(width));
                    Ok(Some(Type::Word(width)))
                } else {
                    self.flag_not_word_type(builder, &subject, &subject_typ);
                    Err(())
                }
            }
            UnOp::Not => {
                let Some(subject_typ) = self.infer(builder, context, &subject)? else {
                    self.flag_cant_infer(&subject);
                    return Err(());
                };

                if matches!(subject_typ, Type::Bit | Type::Reset) {
                    self.annotate(&node, &Type::Bit);
                    Ok(Some(Type::Bit))
                } else {
                    self.flag_wrong_type(builder, &subject, &Type::Bit, &subject_typ);
                    Err(())
                }
            }
        }
    }

    fn infer_tap<'p>(
        &mut self,
        builder: &mut Builder,
        node: &AstNode<'p>,
    ) -> Result<Option<Type>, ()> {
        let path_node = node.child(0);
        let element_analysis = builder.get_element_analysis(self.item.id());
        let Some(id) = element_analysis.component_at(path_node.location()) else {
            self.flag_tap_not_on_net(node);
            return Err(());
        };
        let component = element_analysis.component(id).unwrap();
        if !component.component_kind().is_net() {
            self.flag_tap_not_on_net(node);
            return Err(());
        }
        let referent = Referent::Component(id);
        self.tags
            .insert(path_node.location(), Tag::ReferentResolution(referent));
        self.use_component(element_analysis.path_string(id).as_bstr(), node.location());
        if let Some(typ) = component.typ().cloned() {
            self.annotate(node, &typ);
            Ok(Some(typ))
        } else {
            Err(())
        }
    }

    fn flag_tap_not_on_net(&mut self, node: &AstNode<'_>) {
        self.diagnostics.push(Diagnostic::new(
            node.region(),
            diagnostics::TapNotOnNet {
                source: node.spelling().to_owned(),
            },
        ));
    }

    fn infer_reference<'p>(
        &mut self,
        builder: &mut Builder,
        context: TypingContext,
        node: &AstNode<'p>,
    ) -> Result<Option<Type>, ()> {
        // Resolve the reference by AST location through
        // `ElementAnalysis::component_at`, which reads the collected
        // references map (so `it`- and dotted-qualified references need
        // no string manipulation here).
        let element_analysis = builder.get_element_analysis(self.item.id());
        if let Some(id) = element_analysis.component_at(node.location()) {
            let component = element_analysis.component(id).unwrap();
            if component.component_kind() == ComponentKind::Memory {
                // A memory is readable only through indexing:
                // `mem[dyn i]` / `mem[c]`.
                self.diagnostics.push(Diagnostic::new(
                    node.region(),
                    diagnostics::MemoryUsedWithoutIndex {
                        component: element_analysis.path_string(id),
                    },
                ));
                return Err(());
            }
            if component.component_kind().is_net() {
                self.diagnostics.push(Diagnostic::new(
                    node.region(),
                    diagnostics::NetReadWithoutTap {
                        source: node.spelling().to_owned(),
                    },
                ));
                return Err(());
            }
            let referent = Referent::Component(id);
            self.tags
                .insert(node.location(), Tag::ReferentResolution(referent));
            self.use_component(element_analysis.path_string(id).as_bstr(), node.location());
            if let Some(typ) = component.typ().cloned() {
                self.annotate(&node, &typ);
                Ok(Some(typ))
            } else {
                Err(())
            }
        } else {
            // Fall back to name-based context lookup, for pattern-bound
            // locals and non-moddef items.
            let parsing = node.parsing();
            let path = parsing.string(node.path().unwrap());
            let path_str = path.to_owned();
            if let Some((referent, typ)) = context.get(path_str.clone()) {
                self.tags
                    .insert(node.location(), Tag::ReferentResolution(referent));
                if let Some(typ) = typ {
                    self.annotate(&node, &typ);
                    Ok(Some(typ))
                } else {
                    Err(())
                }
            } else if let Some(rhs) = crate::syntax::ast::resolve_let_binding(&node, path) {
                // A reference to a `let`-bound name in an inference-only
                // context (no expected type flows here): use the type
                // the binding's RHS was annotated with by its own expr
                // root (derived from the binding's first usage).  Uses
                // of components inside the RHS are already recorded by
                // the RHS root's own typing.
                //
                // The binding's RHS may already have been checked in
                // this pass (`check_let`/`infer_let` check every binding
                // before the body): reuse the recorded type rather than
                // re-entering the RHS's own typing query — for a `let`
                // nested inside the current expression, that query's
                // expr root is this very pass, and re-entering it would
                // recurse forever.
                if let Some(cached) = self.let_attempts.get(&rhs.id()).cloned() {
                    return match cached {
                        Some(typ) => {
                            self.annotate(&node, &typ);
                            Ok(Some(typ))
                        }
                        None => Err(()),
                    };
                }
                match builder.get_typeof(rhs.location()) {
                    Ok(typ) => {
                        self.annotate(&node, &typ);
                        Ok(Some(typ))
                    }
                    Err(_) => {
                        // Error-level (not a Todo): an untyped let
                        // binding really can't be typed here, and the
                        // validate pass must not add "Missing
                        // annotation" noise on top.
                        self.flag_unknown(
                            node,
                            format!(
                                "Can't infer the type of let binding `{}`; annotate it (`let {} : T = ...`) or use it where a type is expected",
                                path_str.to_str_lossy(),
                                path_str.to_str_lossy(),
                            ),
                        );
                        Err(())
                    }
                }
            } else if path == BStr::new(b"self") {
                self.flag_unknown(
                    node,
                    "self names the module itself; it is not a component and cannot be read",
                );
                Err(())
            } else {
                self.flag_unknown(node, format!("Unknown component {}", path));
                Err(())
            }
        }
    }
}
