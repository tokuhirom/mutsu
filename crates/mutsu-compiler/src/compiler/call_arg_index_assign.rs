use super::*;

impl Compiler {
    /// The assignment inside a parenthesised assignment argument
    /// (`f(($x -= 2))`). The parser keeps the written parentheses as
    /// `Expr::Grouped` so `.AST` can render them, but the argument machinery
    /// (an `is rw` parameter binding the assigned container) keys on the bare
    /// assignment, which `(...)` does not change. A parenthesised declaration
    /// (`f((my $ = 7))`) and an element (`f((@a[0]))`) are passed the same way.
    // Cost: O(1).
    pub(super) fn peel_assign_parens(arg: &Expr) -> &Expr {
        match arg {
            Expr::Grouped(inner)
                if matches!(
                    inner.as_ref(),
                    Expr::AssignExpr { .. }
                        | Expr::IndexAssign { .. }
                        | Expr::CompoundAssign { .. }
                        | Expr::Index { .. }
                        | Expr::MultiDimIndex { .. }
                ) || matches!(inner.as_ref(), Expr::DoStmt(stmt)
                    if matches!(stmt.as_ref(), Stmt::VarDecl { .. } | Stmt::DeclCompoundGroup(_))) =>
            {
                inner
            }
            other => other,
        }
    }

    /// The variable or term inside the parentheses of `f(($x))`, which passes
    /// what `f($x)` does; any other argument as it is. Not for the source of a
    /// `:=`, where `($x)` binds the container the parentheses answer.
    // Cost: O(d), d = parentheses around the argument.
    pub(super) fn peel_variable_parens(arg: &Expr) -> &Expr {
        let bare = arg.peel_parens();
        let variable = matches!(
            bare,
            Expr::Var(_)
                | Expr::ArrayVar(_)
                | Expr::HashVar(_)
                | Expr::CodeVar(_)
                | Expr::BareWord(_)
        );
        if variable && matches!(arg, Expr::Grouped(_)) {
            bare
        } else {
            arg
        }
    }

    /// The element `arg` assigns to, when `arg` is an element assignment whose
    /// subscripts can be named a second time without evaluating anything.
    // Cost: O(d), d = subscript chain depth.
    fn repeatable_assigned_element(arg: &Expr) -> Option<Expr> {
        let Expr::IndexAssign {
            target,
            index,
            is_positional,
            ..
        } = Self::peel_assign_parens(arg)
        else {
            return None;
        };
        (Self::assigns_to_element(arg)
            && Self::is_repeatable_subscript_part(target)
            && Self::is_repeatable_subscript_part(index))
        .then(|| Expr::Index {
            target: target.clone(),
            index: index.clone(),
            is_positional: *is_positional,
            spelling: Default::default(),
        })
    }

    /// The variable or element an assignment argument hands over (`$f($x = v)`,
    /// `&f(@a[1] = v)`), for the source the VM records for that argument.
    /// `None` when naming it again would evaluate something twice.
    // Cost: O(d), d = subscript chain depth.
    pub(super) fn assign_arg_source(arg: &Expr) -> Option<Expr> {
        Self::assigned_scalar_arg(arg).or_else(|| Self::repeatable_assigned_element(arg))
    }

    /// `$x` of the argument `$x = v`.
    // Cost: O(|name|).
    fn assigned_scalar_arg(arg: &Expr) -> Option<Expr> {
        match Self::peel_assign_parens(arg) {
            Expr::AssignExpr {
                name,
                is_bind: false,
                ..
            } if !name.starts_with(['@', '%', '&', '$'])
                && !crate::qualified::is_qualified_str(name) =>
            {
                Some(Expr::Var(name.clone()))
            }
            _ => None,
        }
    }

    /// Whether `arg` is an assignment argument that
    /// [`Self::compile_gated_assigned_arg`] can split into "assign, then pass
    /// what was assigned to". `scalars` allows `$x = v`, which only the
    /// callee-less `CallOn` forms need: a named call has a `VarRef` of its own
    /// for that one.
    // Cost: O(d), d = subscript chain depth.
    pub(super) fn is_assigned_arg(arg: &Expr, scalars: bool) -> bool {
        Self::assigns_to_element(arg)
            || Self::assigns_through_accessor(arg)
            || scalars && Self::assigned_scalar_arg(arg).is_some()
    }

    /// The value of a `CallOn` argument, before its container is marked.
    // Cost: O(n), n = nodes of `arg`.
    pub(super) fn compile_call_on_arg_value(&mut self, arg: &Expr) {
        self.compile_arg_expr(arg);
        self.maybe_promote_attr_arg_read(arg);
    }

    /// The two container-candidate producers of a `CallOn` argument: a plain
    /// variable/accessor source and a subscript source.
    // Cost: O(1).
    pub(super) fn mark_call_on_arg(
        &mut self,
        callee: crate::opcode::RwArgCallee,
        positional: Option<u32>,
        stack_offset: u32,
        arg: &Expr,
    ) {
        self.mark_arg_as_rw_container_candidate_callee(
            callee.clone(),
            positional,
            stack_offset,
            arg,
        );
        self.mark_slip_arg(arg, stack_offset as usize, |_| callee.clone());
        self.mark_arg_index_as_container_candidate_callee(callee, positional, stack_offset, arg);
    }

    /// Emit the two-way compile of an assigned-element argument (see
    /// [`Self::is_assigned_arg`]), decided at run time on the real
    /// callee: when it binds this positional to the caller's container,
    /// `split` runs (the assignment, then the element itself); every other
    /// callee gets `ordinary`, the assignment expression's own value (a native
    /// array's `@a[0] = -1` is `-1`, a user `ASSIGN-POS`'s result is its own).
    ///
    /// `stack_offset` is the number of argument values already above the
    /// callee, which only a gate that finds its callee or its invocant on the
    /// stack reads. That gate expects one more value on top, so a placeholder is pushed for it.
    // Cost: O(1) plus the two compiled arms.
    pub(super) fn compile_gated_assigned_arg(
        &mut self,
        arg: &Expr,
        callee: crate::opcode::RwArgCallee,
        positional: Option<u32>,
        stack_offset: u32,
        ordinary: impl FnOnce(&mut Self),
        split: impl FnOnce(&mut Self, &Expr),
    ) {
        let placeholder = matches!(
            callee,
            crate::opcode::RwArgCallee::Code
                | crate::opcode::RwArgCallee::Method { .. }
                | crate::opcode::RwArgCallee::DynamicMethod
                | crate::opcode::RwArgCallee::HyperMethod { .. }
                | crate::opcode::RwArgCallee::HyperDynamicMethod
        );
        if placeholder {
            self.code.emit(OpCode::LoadNil);
        }
        self.code.emit(OpCode::RwArgCalleeBindsContainer(Box::new(
            crate::opcode::RwArgCalleeMark {
                positional: positional.unwrap_or(crate::opcode::RWARG_POSITIONAL_UNKNOWN),
                stack_offset,
                callee,
            },
        )));
        // `JumpIfTrue` only peeks; negate and branch on the popping form.
        self.code.emit(OpCode::Not);
        let to_split = self.code.emit(OpCode::JumpIfFalse(0));
        if placeholder {
            self.code.emit(OpCode::Pop);
        }
        ordinary(self);
        let to_end = self.code.emit(OpCode::Jump(0));
        self.code.patch_jump(to_split);
        if placeholder {
            self.code.emit(OpCode::Pop);
        }
        if let Some(scalar) = Self::assigned_scalar_arg(arg) {
            self.compile_expr(arg);
            self.code.emit(OpCode::Pop);
            split(self, &scalar);
        } else if let Some(source) = self.assigned_accessor_source(arg) {
            split(self, &source);
        } else if let Some(element) = self.stored_element(arg) {
            if let Expr::Ternary {
                cond,
                then_expr,
                else_expr,
            } = element
            {
                self.compile_expr(&cond);
                let ordinary_element = self.code.emit(OpCode::JumpIfFalse(0));
                self.compile_expr(&then_expr);
                let end = self.code.emit(OpCode::Jump(0));
                self.code.patch_jump(ordinary_element);
                split(self, &else_expr);
                self.code.patch_jump(end);
            } else {
                split(self, &element);
            }
        } else {
            self.compile_expr(arg);
        }
        self.code.patch_jump(to_end);
    }

    /// [`Self::compile_gated_assigned_arg`] of a method call.
    // Cost: O(n), n = nodes of `arg`.
    pub(super) fn compile_assigned_method_arg(
        &mut self,
        method: &str,
        positional: Option<u32>,
        below: u32,
        arg: &Expr,
    ) {
        let name_idx = self.code.add_constant(Value::str(method.to_string()));
        let callee = crate::opcode::RwArgCallee::Method { name_idx };
        self.compile_gated_assigned_arg(
            arg,
            callee.clone(),
            positional,
            below,
            |c| c.compile_method_arg_with_escape(arg, false),
            |c, element| {
                c.compile_method_arg_with_escape(element, false);
                c.mark_arg_index_as_container_candidate_callee(callee, positional, below, element);
            },
        );
    }

    // Cost: O(d), d = expression depth.
    fn is_repeatable_subscript_part(expr: &Expr) -> bool {
        let mut check = RepeatableSubscript { repeatable: true };
        crate::ast_visit::Visit::visit_expr(&mut check, expr);
        check.repeatable
    }
}

/// Whether evaluating a subscript chain twice is indistinguishable from once:
/// it contains only variables, literals, `self`, subscripts and zero-argument
/// method calls (accessors).
struct RepeatableSubscript {
    repeatable: bool,
}

impl<'ast> crate::ast_visit::Visit<'ast> for RepeatableSubscript {
    fn visit_expr(&mut self, expr: &'ast Expr) {
        match expr {
            Expr::Var(_)
            | Expr::ArrayVar(_)
            | Expr::HashVar(_)
            | Expr::Literal(_)
            | Expr::Index { .. } => crate::ast_visit::walk_expr(self, expr),
            Expr::BareWord(name) if name == "self" => {}
            Expr::MethodCall {
                args,
                modifier: None,
                ..
            } if args.is_empty() => crate::ast_visit::walk_expr(self, expr),
            _ => self.repeatable = false,
        }
    }
}
