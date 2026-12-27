//! The right-hand side of `andthen` / `orelse` / `notandthen`.
//!
//! Raku runs the RHS with the LHS as its topic, and *calls* it with the LHS
//! only when the source wrote a block or a routine there, parenthesized or not:
//! `5 andthen -> $x { $x * 3 }` and `5 andthen sub ($x) { $x * 3 }` are 15.
//! Any other RHS is a value, even when that value is Code: a `&var`, or an
//! expression that yields a Callable (`%cb andthen .<code>` is the callback
//! itself). The choice is made here,
//! from the syntax, not at run time from the RHS value.

use super::*;

impl Compiler {
    /// Whether `rhs` is a block or routine literal, which the operator calls
    /// with the LHS.
    /// A Whatever-curried closure (`5 andthen * + 1`, `%h andthen *<key>`) is
    /// called too, as rakudo (RakuAST) does: it is 6, not a WhateverCode. A
    /// bare `*` is not curried and stays the value `*`. The curried RHS
    /// reaches here either as the `WhateverCurry` priming marker (ADR-0033)
    /// or as the closure it expands to.
    // Cost: O(g), g = nesting depth of the parentheses around the RHS.
    pub(super) fn andthen_rhs_is_code_literal(rhs: &Expr) -> bool {
        let mut rhs = rhs;
        while let Expr::Grouped(inner) = rhs {
            rhs = inner;
        }
        match rhs {
            Expr::AnonSub { .. }
            | Expr::AnonSubParams { .. }
            | Expr::Lambda { .. }
            | Expr::WhateverCurry(..) => true,
            Expr::DoStmt(stmt) => matches!(**stmt, Stmt::SubDecl { .. }),
            _ => false,
        }
    }

    /// `[andthen] A, B, C` as `A andthen B andthen C` when an operand after the
    /// first is a code literal, which the operator calls: the fold of a list of
    /// values has lost what was written. `None` for any other reduction.
    // Cost: O(n), n = operands, plus cloning them when it applies.
    pub(super) fn andthen_reduction_chain(op: &str, operands: &Expr) -> Option<Expr> {
        let op = match op {
            "andthen" => TokenKind::AndThen,
            "orelse" => TokenKind::OrElse,
            "notandthen" => TokenKind::NotAndThen,
            _ => return None,
        };
        let Expr::ArrayLiteral(items) = operands else {
            return None;
        };
        let (first, rest) = items.split_first()?;
        if !rest.iter().any(Self::andthen_rhs_is_code_literal) {
            return None;
        }
        Some(
            rest.iter()
                .fold(first.clone(), |chain, operand| Expr::Binary {
                    left: Box::new(chain),
                    op: op.clone(),
                    right: Box::new(operand.clone()),
                    form: Default::default(),
                }),
        )
    }

    /// Compile the RHS of `andthen`/`orelse` with the LHS (on the stack) as
    /// its topic, leaving the operator's result. A block literal is called
    /// with the LHS (`__mutsu_andthen_finalize`); any other RHS is the result
    /// as it evaluates.
    pub(super) fn compile_andthen_rhs(&mut self, rhs: &Expr, calls_rhs: bool) {
        if !calls_rhs {
            // The LHS is only the topic: `SetTopic` consumes it.
            self.code.emit(OpCode::SetTopic);
            self.compile_expr(rhs);
            return;
        }
        self.code.emit(OpCode::Dup);
        self.code.emit(OpCode::SetTopic);
        self.compile_expr(rhs);
        let finalize_name_idx = self
            .code
            .add_constant(Value::str_from("__mutsu_andthen_finalize"));
        self.code.emit(OpCode::CallFunc {
            name_idx: finalize_name_idx,
            arity: 2,
            arg_sources_idx: None,
            literal_native_args: 0,
            static_arg_types: crate::opcode::StaticArgTypes::NONE,
        });
    }

    /// Whether `rhs` writes the topic that `andthen` gives it, which is the
    /// container of the left-hand side: a write to `$_`, or a block with a
    /// writable parameter.
    // Cost: O(n), n = nodes of `rhs`.
    fn writes_andthen_topic(rhs: &Expr) -> bool {
        if !Self::andthen_rhs_is_code_literal(rhs) {
            return super::body_scans::writes_topic(&[Stmt::Expr(rhs.clone())]);
        }
        match rhs.peel_parens() {
            Expr::AnonSub {
                body,
                is_block: true,
                ..
            } => super::body_scans::writes_topic(body),
            Expr::AnonSubParams { param_defs, .. } => param_defs.first().is_some_and(|param| {
                param
                    .traits
                    .iter()
                    .any(|name| matches!(name.as_str(), "rw" | "raw"))
            }),
            _ => false,
        }
    }

    /// `left OP right` when `right` writes its topic: the left-hand side is
    /// bound to a temporary, whose container the topic is. `false`, with
    /// nothing emitted, for any other operands.
    // Cost: O(n), n = nodes of the operands.
    pub(super) fn compile_topic_writing_andthen(
        &mut self,
        left: &Expr,
        op: &TokenKind,
        right: &Expr,
    ) -> bool {
        if !Self::writes_andthen_topic(right) {
            return false;
        }
        // `a andthen b andthen c` is `a andthen (b andthen c)`: `c` runs with
        // the topic `b` either way.
        let (mut first, mut rest) = (left, right.clone());
        while let Expr::Binary {
            left,
            op: inner,
            right,
            form,
        } = first
            && inner == op
            && !Self::andthen_rhs_is_code_literal(right)
        {
            rest = Expr::Binary {
                left: right.clone(),
                op: inner.clone(),
                right: Box::new(rest),
                form: *form,
            };
            first = left;
        }
        let (decl, held) = crate::ast::call_result::bind_call_result(first.clone());
        self.compile_stmt(&decl);
        self.compile_expr(&held);
        if matches!(op, TokenKind::OrElse) {
            self.code.emit(OpCode::Dup);
        }
        self.code.emit(OpCode::CallDefined);
        let undefined = self.code.emit(OpCode::JumpIfFalse(0));
        if matches!(op, TokenKind::AndThen) {
            self.compile_on_topic(held, &rest);
            let end = self.code.emit(OpCode::Jump(0));
            self.code.patch_jump(undefined);
            self.emit_empty_slip();
            self.code.patch_jump(end);
            return true;
        }
        if matches!(op, TokenKind::NotAndThen) {
            self.emit_empty_slip();
        }
        let end = self.code.emit(OpCode::Jump(0));
        self.code.patch_jump(undefined);
        if matches!(op, TokenKind::OrElse) {
            self.code.emit(OpCode::Pop);
        }
        self.compile_on_topic(held, &rest);
        self.code.patch_jump(end);
        true
    }

    /// `rhs` with the container of the variable `topic` as its topic. A block
    /// literal is called with it.
    // Cost: O(n), n = nodes of `rhs`.
    fn compile_on_topic(&mut self, topic: Expr, rhs: &Expr) {
        if Self::andthen_rhs_is_code_literal(rhs) {
            self.compile_expr(&Expr::CallOn {
                target: Box::new(rhs.clone()),
                args: vec![topic],
            });
            return;
        }
        self.in_topic_scope_if(true, |c| {
            c.compile_stmt(&Stmt::Assign {
                name: "_".to_string(),
                expr: topic,
                op: AssignOp::Bind,
                target_is_sigilless: false,
            });
            c.compile_expr(rhs);
        });
    }

    /// `Empty`, an empty Slip, vanishes in a list.
    // Cost: O(1) plus the constant's lookup.
    fn emit_empty_slip(&mut self) {
        let empty = self.code.add_constant(Value::slip(vec![]));
        self.code.emit(OpCode::LoadConst(empty));
    }

    /// `a notandthen b notandthen c`: the first defined operand ends the whole
    /// chain with `Empty`; an undefined one is the topic of the next, and the
    /// last is the answer. Parentheses around `a notandthen b` keep it a value
    /// of its own.
    // Cost: O(n), n = operands of the chain, plus compiling each once.
    pub(super) fn compile_notandthen_chain(&mut self, left: &Expr, right: &Expr) {
        let mut rest = vec![right];
        let mut first = left;
        while let Expr::Binary {
            left,
            op: TokenKind::NotAndThen,
            right,
            ..
        } = first
        {
            rest.push(right);
            first = left;
        }
        self.compile_expr(first);
        let mut ends = Vec::with_capacity(rest.len());
        for operand in rest.into_iter().rev() {
            self.code.emit(OpCode::SaveTopic);
            self.code.emit(OpCode::Dup);
            self.code.emit(OpCode::CallDefined);
            let undefined = self.code.emit(OpCode::JumpIfFalse(0));
            self.code.emit(OpCode::RestoreTopic);
            self.code.emit(OpCode::Pop);
            // `Empty`, an empty Slip, vanishes in a list.
            let empty = self.code.add_constant(Value::slip(vec![]));
            self.code.emit(OpCode::LoadConst(empty));
            ends.push(self.code.emit(OpCode::Jump(0)));
            self.code.patch_jump(undefined);
            let calls = Self::andthen_rhs_is_code_literal(operand);
            self.compile_andthen_rhs(operand, calls);
            self.code.emit(OpCode::RestoreTopic);
        }
        for end in ends {
            self.code.patch_jump(end);
        }
    }
}
