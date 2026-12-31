//! Writing through what a call returned: `l() += 3`, `$o.m() ~= "x"`,
//! `$o.count++` (#23584).
//!
//! The call runs once and its result is bound to a temporary
//! (`mutsu_syntax::ast::call_result`). An assignment to the temporary stores
//! into the container it is bound to ([`OpCode::AssignThroughLocal`]).
//!
//! Some method calls answer a value although the assignment `$o.m = v` has a
//! place to write: an accessor of a role mixed into a value, a `callsame` to an
//! accessor, a delegated attribute. For those the store assigns through the
//! method, as `$o.m = v` does. The invocant is a variable, or a temporary of its
//! own, so it is evaluated once either way.

use super::*;
use crate::ast::call_result;

/// Whether the arguments of a `BIND-KEY` or `BIND-POS` bind a scalar variable.
/// An array or hash is assigned as a whole, not through a container.
// Cost: O(1).
fn binds_scalar(args: &[Expr]) -> bool {
    match args.get(1) {
        Some(Expr::Var(_)) => true,
        Some(Expr::DoStmt(stmt)) => {
            matches!(stmt.as_ref(), Stmt::VarDecl { name, .. } if !name.starts_with(['@', '%', '&']))
        }
        _ => false,
    }
}

/// Whether the method call `call` changes an element itself and answers that
/// element (`@a.ASSIGN-POS(0, 5)`), so that asking it again would undo an
/// assignment to its result.
// Cost: O(1).
pub(super) fn changes_element(call: &Expr) -> bool {
    let Expr::MethodCall { name, args, .. } = call else {
        return false;
    };
    name.with_str(|name| match name {
        "ASSIGN-KEY" | "ASSIGN-POS" => true,
        "BIND-KEY" | "BIND-POS" => binds_scalar(args),
        _ => false,
    })
}

impl Compiler {
    /// Remember the method call `decl` binds a temporary to.
    // Cost: O(1) for any other declaration; O(n) to copy the call, n = its size.
    pub(super) fn note_call_result(&mut self, name: &str, source: &Expr) {
        if call_result::is_call_result_name(name) && matches!(source, Expr::MethodCall { .. }) {
            self.call_result_methods
                .insert(name.to_string(), source.clone());
        }
    }

    /// Compile an assignment to a temporary bound to what a call returned: the
    /// value is stored into the container, and is left on the stack. Returns
    /// `false`, emitting nothing, for any other name.
    // Cost: O(n) besides compiling `value`, n = size of the method call.
    pub(super) fn compile_call_result_store(&mut self, name: &str, value: &Expr) -> bool {
        if !call_result::is_call_result_name(name) {
            return false;
        }
        let Some(&slot) = self.local_map.get(name) else {
            return false;
        };
        self.with_escape(true, |c| c.compile_expr(value));
        if let Some(call) = self.call_result_methods.get(name).cloned() {
            self.code.emit(OpCode::LocalHoldsContainer(slot));
            let to_method = self.code.emit(OpCode::JumpIfFalse(0));
            self.code.emit(OpCode::AssignThroughLocal(slot));
            let to_end = self.code.emit(OpCode::Jump(0));
            self.code.patch_jump(to_method);
            // `$o.?nope = 3`: with no such method the call returned Nil, which
            // the store refuses.
            let to_nil_end = matches!(
                call,
                Expr::MethodCall {
                    modifier: Some('?'),
                    ..
                }
            )
            .then(|| {
                self.compile_expr(&Expr::Binary {
                    left: Box::new(Expr::Var(name.to_string())),
                    op: TokenKind::EqEqEq,
                    right: Box::new(Expr::Literal(crate::ast::Literal::NIL)),
                    form: Default::default(),
                });
                let to_store = self.code.emit(OpCode::JumpIfFalse(0));
                self.code.emit(OpCode::AssignThroughLocal(slot));
                let to_end = self.code.emit(OpCode::Jump(0));
                self.code.patch_jump(to_store);
                to_end
            });
            let stored = format!("__mutsu_call_result_value_{}", self.code.constants.len());
            let stored_idx = self.code.add_constant(Value::str(stored.clone()));
            self.emit_store_by_name(stored_idx);
            self.compile_method_store(call, Expr::Var(stored));
            self.code.patch_jump(to_end);
            if let Some(to_end) = to_nil_end {
                self.code.patch_jump(to_end);
            }
        } else {
            self.code.emit(OpCode::AssignThroughLocal(slot));
        }
        let name_idx = self.variable_name_constant(name);
        self.code
            .emit(OpCode::TagContainerRef(name_idx, Some(slot)));
        true
    }

    /// Compile `%h.BIND-KEY("a", my $x) = 5`: the call binds the element, and
    /// the value goes into the container it answers. Returns `false`, emitting
    /// nothing, for any other assignment.
    // Cost: O(n) compile time, n = size of the assignment.
    pub(super) fn compile_bound_element_store(
        &mut self,
        form: crate::lvalue_call::LvalueCallForm,
        args: &[Expr],
    ) -> bool {
        let Some(crate::lvalue_call::LvalueCall::AssignMethod(call)) =
            crate::lvalue_call::classify(form.name(), args)
        else {
            return false;
        };
        let (Expr::Literal(method), Expr::ArrayLiteral(call_args)) =
            (call.method, call.method_args)
        else {
            return false;
        };
        let Some(method) = method
            .as_str()
            .filter(|method| matches!(*method, "BIND-KEY" | "BIND-POS"))
        else {
            return false;
        };
        if !binds_scalar(call_args) {
            return false;
        }
        let (decl, result) = call_result::bind_call_result(Expr::MethodCall {
            target: Box::new(call.invocant.clone()),
            name: Symbol::intern(method),
            args: call_args.clone(),
            modifier: None,
            quoted: false,
            sugar: false,
        });
        self.compile_stmt(&decl);
        let slot = self.call_result_slot(&result);
        self.with_escape(true, |c| c.compile_expr(call.value));
        self.code.emit(OpCode::AssignThroughLocal(slot));
        true
    }

    /// `call = value` for a method call.
    // Cost: O(n) compile time, n = size of `call`.
    fn compile_method_store(&mut self, call: Expr, value: Expr) {
        let Expr::MethodCall {
            target, name, args, ..
        } = call
        else {
            unreachable!("only method calls are remembered");
        };
        let target_var = target.var_key().or_else(|| match target.as_ref() {
            Expr::BareWord(word) => Some(word.clone()),
            _ => None,
        });
        self.compile_expr(&crate::lvalue_call::assign_method(
            *target,
            Expr::Literal(crate::ast::Literal::str(name.resolve())),
            args,
            value,
            crate::lvalue_call::AssignMethodHints {
                target_var,
                preserve_hash_entries: true,
                ..Default::default()
            },
        ));
    }

    /// The slot of the temporary `result`.
    // Cost: O(1).
    fn call_result_slot(&mut self, result: &Expr) -> u32 {
        let Expr::Var(name) = result else {
            unreachable!("a call's result is bound to a variable");
        };
        self.alloc_local(name)
    }

    /// The method call the temporary `result` is bound to, if it is one.
    // Cost: O(n), n = size of the call.
    fn call_result_method(&self, result: &Expr) -> Option<Expr> {
        match result {
            Expr::Var(name) => self.call_result_methods.get(name).cloned(),
            _ => None,
        }
    }

    /// Step what the temporary `result` is bound to.
    // Cost: O(1).
    fn emit_step_through(&mut self, result: &Expr, label: &str) {
        let slot = self.call_result_slot(result);
        let label_idx = self.code.add_constant(Value::str(label.to_string()));
        self.code.emit(OpCode::StepThroughLocal { slot, label_idx });
    }

    /// Compile `++`/`--` on a call (`l()++`, `$obj.count++`, `--gk().count`) or on
    /// an assignment through a call (`++(l() += 3)`). Returns `false`, emitting
    /// nothing, for any other operand.
    // Cost: O(n) compile time, n = size of `operand`.
    pub(super) fn compile_incdec_call_result(
        &mut self,
        operand: &Expr,
        inc: bool,
        prefix: bool,
    ) -> bool {
        let label = step_label(prefix, inc);
        if let Expr::CompoundAssign { expanded, .. } = operand
            && let Some(result) = call_result::bound_temporary(expanded)
        {
            self.compile_expr(operand);
            self.code.emit(OpCode::Pop);
            self.emit_step_through(&result, label);
            return true;
        }
        // `$($x)++`: the item contextualizer names the same container.
        if let Expr::Contextualizer {
            kind: crate::ast::ContextKind::Item,
            inner,
        } = operand
            && !matches!(inner.peel_parens(), Expr::ArrayLiteral(_))
        {
            let operand = Box::new(inner.peel_parens().clone());
            let op = if inc {
                TokenKind::PlusPlus
            } else {
                TokenKind::MinusMinus
            };
            self.compile_expr(&Self::incdec_of(operand, &op, !prefix));
            return true;
        }
        if !call_result::is_container_call(operand) {
            return false;
        }
        let (decls, result) = call_result::bind_call(operand.clone());
        for decl in &decls {
            self.compile_stmt(decl);
        }
        let Some(call) = self.call_result_method(&result) else {
            self.emit_step_through(&result, label);
            return true;
        };
        self.emit_step_call(&result, call, (prefix, inc));
        true
    }

    /// Drop the value of an assignment to the temporary `result`, which is
    /// read next. A store that went through the method, for want of a container,
    /// has left the temporary bound to what the method answered before it: ask
    /// again (`for ($o.list = 4, 5) { $_++ }` over an `@` attribute).
    // Cost: O(n) compile time, n = size of the method call.
    pub(super) fn finish_call_result_store(&mut self, result: &Expr) {
        self.code.emit(OpCode::Pop);
        // The store names the temporary as the source of a topic to come.
        self.code.emit(OpCode::ClearContainerRefTag);
        self.ask_call_result_again(result);
    }

    /// Bind the temporary `result` to what its method call answers now, unless
    /// it holds a container.
    // Cost: O(n) compile time, n = size of the method call.
    pub(super) fn ask_call_result_again(&mut self, result: &Expr) {
        let Some(rebind) = self
            .call_result_method(result)
            .and_then(|call| call_result::rebind_call_result(result, call))
        else {
            return;
        };
        let slot = self.call_result_slot(result);
        self.code.emit(OpCode::LocalHoldsContainer(slot));
        self.code.emit(OpCode::Not);
        let to_end = self.code.emit(OpCode::JumpIfFalse(0));
        self.outside_container_position(|c| c.compile_stmt(&rebind));
        self.code.patch_jump(to_end);
    }

    /// Step the temporary `result`, which an assignment through a method just
    /// stored into (`($o.a = 4)++`). `false`, with nothing emitted, when it is
    /// not bound to what a method answered.
    // Cost: O(n) compile time, n = size of the method call.
    pub(super) fn step_assigned_call(&mut self, result: &Expr, inc: bool, prefix: bool) -> bool {
        let Some(call) = self.call_result_method(result) else {
            return false;
        };
        self.emit_step_call(result, call, (prefix, inc));
        true
    }

    /// Step what the method call `call` answered, bound to the temporary
    /// `result`: its container, or without one the value, which is then
    /// assigned through the method. `(prefix, inc)` choose the operator.
    // Cost: O(n) compile time, n = size of the method call.
    fn emit_step_call(&mut self, result: &Expr, call: Expr, (prefix, inc): (bool, bool)) {
        let label = step_label(prefix, inc);
        let slot = self.call_result_slot(result);
        self.code.emit(OpCode::LocalHoldsContainer(slot));
        let to_method = self.code.emit(OpCode::JumpIfFalse(0));
        self.emit_step_through(result, label);
        let to_end = self.code.emit(OpCode::Jump(0));
        self.code.patch_jump(to_method);
        // Step a copy of the value, then assign it through the method.
        let n = self.code.constants.len();
        let stepped = call_result::step_name(label, n);
        let answer = format!("__mutsu_call_result_answer_{n}");
        let stepped_idx = self.code.add_constant(Value::str(stepped.clone()));
        let answer_idx = self.code.add_constant(Value::str(answer.clone()));
        self.compile_expr(result);
        self.code.emit(OpCode::DerefContainer);
        self.emit_store_by_name(stepped_idx);
        self.code.emit(match (prefix, inc) {
            (true, true) => OpCode::PreIncrement(stepped_idx, None),
            (true, false) => OpCode::PreDecrement(stepped_idx, None),
            (false, true) => OpCode::PostIncrement(stepped_idx, None),
            (false, false) => OpCode::PostDecrement(stepped_idx, None),
        });
        self.emit_store_by_name(answer_idx);
        self.compile_method_store(call, Expr::Var(stepped));
        self.code.emit(OpCode::Pop);
        self.compile_expr(&Expr::Var(answer));
        self.code.patch_jump(to_end);
    }

    /// Compile `$o.m ~~ s/a/b/` or `l()[0] ~~ tr/a/b/`, a match that changes what
    /// a call returned or an element of it. Returns `false`, emitting nothing,
    /// for any other left side.
    // Cost: O(n) compile time, n = size of the match.
    pub(super) fn compile_subst_on_call_result(
        &mut self,
        left: &Expr,
        op: &TokenKind,
        right: &Expr,
    ) -> bool {
        let changed = |left: Expr| Expr::Binary {
            left: Box::new(left),
            op: op.clone(),
            right: Box::new(right.clone()),
            form: Default::default(),
        };
        let left = left.peel_parens();
        if let Ok((decl, element)) = call_result::hoist_call_root(left.clone()) {
            self.compile_expr(&Expr::desugar_block(vec![
                decl,
                Stmt::Expr(changed(element)),
            ]));
            return true;
        }
        // The invocant's temporary marks the form compiled below, which reads
        // the value the method returned and assigns through the method.
        let Expr::MethodCall { target, .. } = left else {
            return false;
        };
        if matches!(target.as_ref(), Expr::Var(name) if self.subst_invocants.contains_key(name)) {
            return false;
        }
        let (invocant, invocant_name) = call_result::bind_call_result(target.as_ref().clone());
        self.compile_stmt(&invocant);
        let mut call = left.clone();
        if let Expr::MethodCall { target, .. } = &mut call {
            **target = invocant_name.clone();
        }
        let (decl, result) = call_result::bind_call_result(call.clone());
        self.compile_stmt(&decl);
        let slot = self.call_result_slot(&result);
        self.code.emit(OpCode::LocalHoldsContainer(slot));
        let to_method = self.code.emit(OpCode::JumpIfFalse(0));
        self.compile_expr(&changed(result.clone()));
        let to_end = self.code.emit(OpCode::Jump(0));
        self.code.patch_jump(to_method);
        if let Expr::Var(name) = invocant_name {
            self.subst_invocants.insert(name, result);
        }
        self.compile_expr(&changed(call));
        self.code.patch_jump(to_end);
        true
    }

    /// Compile `($x) ~~ s/a/b/` or `(c ?? $x !! $y) ~~ tr/a/b/`: what the left
    /// side answers is bound to a temporary, and the match changes the variable
    /// or element behind it, or refuses to when there is none. Returns `false`,
    /// emitting nothing, for a left side that has a form of its own.
    // Cost: O(n) compile time, n = size of the match.
    pub(super) fn compile_subst_on_container(
        &mut self,
        left: &Expr,
        op: &TokenKind,
        right: &Expr,
    ) -> bool {
        let changed = |left: Expr| Expr::Binary {
            left: Box::new(left),
            op: op.clone(),
            right: Box::new(right.clone()),
            form: Default::default(),
        };
        let inner = left.peel_parens();
        match inner {
            Expr::Var(_) => {
                if matches!(left, Expr::Var(_)) {
                    return false;
                }
                self.compile_expr(&changed(inner.clone()));
                return true;
            }
            // `(my $y = $x) ~~ s///` runs the declaration first, and a literal
            // is refused as it is.
            Expr::DoStmt(stmt) => {
                let scalar = |name: &str| !name.starts_with(['@', '%', '&']);
                match stmt.as_ref() {
                    Stmt::VarDecl { name, .. } if scalar(name) => return false,
                    // `(temp $x) ~~ s///`, `(my $y := $x) ~~ s///`: the
                    // statement runs, and the variable it names is changed.
                    Stmt::Let {
                        name, index: None, ..
                    } if scalar(name) => {
                        self.compile_stmt(stmt);
                        self.compile_expr(&changed(Expr::Var(name.clone())));
                        return true;
                    }
                    // `(my $y ~= "x") ~~ s///`
                    stmt if let Some(Stmt::VarDecl { name, .. }) =
                        crate::ast::decl_compound_assign::declared(stmt)
                        && scalar(name) =>
                    {
                        self.compile_stmt(stmt);
                        self.compile_expr(&changed(Expr::Var(name.clone())));
                        return true;
                    }
                    Stmt::BindGroup(stmts)
                        if let Some(Stmt::VarDecl { name, .. }) = stmts.first()
                            && scalar(name) =>
                    {
                        self.compile_stmt(stmt);
                        self.compile_expr(&changed(Expr::Var(name.clone())));
                        return true;
                    }
                    _ => {}
                }
            }
            Expr::MethodCall { .. } => return false,
            // `($_ = "x") ~~ s///`, `(@a[0] ~= "x") ~~ s///`: the assignment
            // runs, and the variable or element it stored into is changed.
            _ if let Some(assigned) = assigned_place(inner) => {
                self.compile_expr(inner);
                self.code.emit(OpCode::Pop);
                self.compile_expr(&changed(assigned));
                return true;
            }
            Expr::Index { target, index, .. }
                if matches!(
                    target.as_ref(),
                    Expr::Var(_) | Expr::ArrayVar(_) | Expr::HashVar(_)
                ) && matches!(
                    index.as_ref(),
                    Expr::Literal(_) | Expr::Var(_) | Expr::Binary { .. }
                ) =>
            {
                if matches!(left, Expr::Index { .. }) {
                    return false;
                }
                self.compile_expr(&changed(inner.clone()));
                return true;
            }
            _ => {}
        }
        let (decl, result) = call_result::bind_call_result(inner.clone());
        self.compile_stmt(&decl);
        self.compile_expr(&changed(result));
        true
    }
}

/// The name of the operator `++` or `--`.
// Cost: O(1).
fn step_label(prefix: bool, inc: bool) -> &'static str {
    match (prefix, inc) {
        (true, true) => "prefix:<++>",
        (true, false) => "prefix:<-->",
        (false, true) => "postfix:<++>",
        (false, false) => "postfix:<-->",
    }
}

/// The variable or element the assignment `expr` stores into, when naming it
/// again after the assignment names the same one and runs nothing.
// Cost: O(1).
fn assigned_place(mut expr: &Expr) -> Option<Expr> {
    while let Expr::CompoundAssign { expanded, .. } = expr {
        expr = expanded;
    }
    match expr {
        Expr::AssignExpr {
            name,
            is_bind: false,
            ..
        } if !name.starts_with(['@', '%', '&']) => Some(Expr::Var(name.clone())),
        Expr::IndexAssign {
            target,
            index,
            is_positional,
            spelling,
            ..
        } if matches!(
            target.as_ref(),
            Expr::Var(_) | Expr::ArrayVar(_) | Expr::HashVar(_)
        ) && matches!(index.as_ref(), Expr::Literal(_) | Expr::Var(_)) =>
        {
            Some(Expr::Index {
                target: target.clone(),
                index: index.clone(),
                is_positional: *is_positional,
                spelling: *spelling,
            })
        }
        _ => None,
    }
}
