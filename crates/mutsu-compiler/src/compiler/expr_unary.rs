use super::*;

impl Compiler {
    pub(super) fn compile_expr_unary(&mut self, op: &TokenKind, expr: &Expr) {
        if matches!(op, TokenKind::PlusPlus | TokenKind::MinusMinus)
            && self.compile_incdec_through_ternary(expr, op.clone(), false)
        {
            return;
        }
        // Constant folding (ADR-0006 §2.1): `-1` / `-(2 * 3)` collapse to one
        // LoadConst instead of a LoadConst + Negate pair.
        if let Some(folded) = self.try_const_fold_unary(op, expr) {
            let idx = self.code.add_constant(folded);
            self.code.emit(OpCode::LoadConst(idx));
            return;
        }
        match op {
            TokenKind::Minus => {
                self.compile_expr(expr);
                self.code
                    .note_interp_part_names(vec![self.interpolation_part_name(expr)]);
                self.code.emit(OpCode::Negate);
            }
            TokenKind::Bang => {
                self.compile_expr(expr);
                self.code.emit(OpCode::Not);
            }
            TokenKind::Ident(name) if name == crate::token_kind::NOT_THREADED => {
                self.compile_expr(expr);
                self.code.emit(OpCode::NotThreaded);
            }
            TokenKind::Question => {
                self.compile_expr(expr);
                self.code.emit(OpCode::BoolCoerce);
            }
            TokenKind::Plus => {
                self.compile_expr(expr);
                self.code
                    .note_interp_part_names(vec![self.interpolation_part_name(expr)]);
                self.code.emit(OpCode::NumCoerce);
            }
            TokenKind::Tilde => {
                self.compile_expr(expr);
                // Names the operand for the "uninitialized value ... in string
                // context" warning, keyed by the `StrCoerce` op index like an
                // interpolation part.
                self.code
                    .note_interp_part_names(vec![self.interpolation_part_name(expr)]);
                self.code.emit(OpCode::StrCoerce);
            }
            TokenKind::Caret => {
                self.compile_expr(expr);
                self.code.emit(OpCode::UptoRange);
            }
            TokenKind::MetaAssignIdentity(identity) => {
                self.compile_expr(expr);
                self.code.emit(OpCode::MetaAssignIdentity(*identity));
            }
            TokenKind::Ident(name) if name == "so" => {
                self.compile_expr(expr);
                self.code.emit(OpCode::BoolCoerce);
            }
            TokenKind::PlusPlus => {
                // `++($x)` is `++$x` — see the postfix twin.
                let expr = expr.peel_parens();
                let step = |operand: Expr| Expr::Unary {
                    op: TokenKind::PlusPlus,
                    expr: Box::new(operand),
                    word: false,
                };
                if self.compile_runtime_key_step(expr, step) {
                    return;
                }
                let scope_target = self.scope_name_step_target(expr);
                let expr = scope_target.as_ref().unwrap_or(expr);
                if let Some(var) = Self::temp_call_var(expr) {
                    // `++temp $c`: `temp $c` temporizes `$c` (saved for restoration
                    // at scope exit) and yields it as an lvalue, so the `++`
                    // increments the live variable. Emit the temp save, then the
                    // pre-increment on the underlying variable.
                    self.emit_temp_save(&var);
                    let slot = self.local_map.get(&var).copied();
                    let name_idx = self.code.add_constant(Value::str(var));
                    self.code.emit(OpCode::PreIncrement(name_idx, slot));
                } else if let Expr::Var(name) = expr
                    && self.outer_write_undeclared(name)
                {
                    // `++$OUTER::x` of a name the outer scope lacks: `Nil`.
                    self.compile_incdec_nomatch(
                        "prefix:<++>",
                        &Expr::Literal(crate::ast::Literal::NIL),
                    );
                } else if let Expr::Var(name) = expr {
                    // `$OUTER::x++` writes the binding `OUTER::` names (#10676, #10827).
                    let outer_target = self.outer_write_target(name, false);
                    let name = outer_target.as_ref().unwrap_or(name);
                    if name.starts_with('!') && name.len() > 1 {
                        self.alloc_local(name);
                    }
                    let name_idx = self.code.add_constant(Value::str(name.clone()));
                    let slot = self.local_map.get(name).copied();
                    self.code.emit(OpCode::PreIncrement(name_idx, slot));
                } else if let Expr::BareWord(name) = expr {
                    if self.names_sigilless_binding(name) {
                        // The term key of the sigilless binding (ADR-12441).
                        let key = crate::term_names::term_key(name);
                        let slot = self.local_map.get(key.as_str()).copied();
                        let name_idx = self.code.add_constant(Value::str(key));
                        self.code.emit(OpCode::PreIncrement(name_idx, slot));
                    } else {
                        self.compile_incdec_nomatch("prefix:<++>", expr);
                    }
                } else if let Some(var_name) = Self::extract_vardecl_name(expr) {
                    self.compile_expr(expr);
                    self.code.emit(OpCode::Pop);
                    let slot = self.local_map.get(&var_name).copied();
                    let name_idx = self.code.add_constant(Value::str(var_name));
                    self.code.emit(OpCode::PreIncrement(name_idx, slot));
                } else if let Some(name) = Self::assign_expr_lvalue_name(expr)
                    && !name.starts_with('@')
                    && !name.starts_with('%')
                {
                    // `++($x .= method)`: the `.=` mutator assigns back into `$x`
                    // and yields it as an lvalue, so the prefix `++` increments the
                    // live variable. Emit the assignment (leaving its value on the
                    // stack), drop it, then pre-increment the scalar. `.=` and the
                    // `OP=` forms arrive wrapped in their compound-assignment
                    // marker, which `assign_expr_lvalue_name` sees through --
                    // `compile_expr` still gets the marker so its RMW origin is
                    // not lost.
                    let name = name.to_string();
                    self.compile_expr(expr);
                    self.code.emit(OpCode::Pop);
                    let slot = self.local_map.get(&name).copied();
                    let name_idx = self.code.add_constant(Value::str(name));
                    self.code.emit(OpCode::PreIncrement(name_idx, slot));
                } else if super::expr_postfix::is_slice_step(expr) {
                    self.compile_incdec_nomatch("prefix:<++>", expr);
                } else if let Expr::Index {
                    target,
                    index,
                    is_positional,
                    ..
                } = expr
                {
                    if let Some(name) = self.written_container_name(target) {
                        self.compile_expr(index);
                        let target_slot = self
                            .local_map
                            .get(&name)
                            .copied()
                            .or_else(|| self.private_aggregate_attr_slot(&name));
                        let name_idx = self.code.add_constant(Value::str(name));
                        self.note_subscript_key(index, *is_positional);
                        self.code.emit(OpCode::PreIncrementIndex(
                            name_idx,
                            target_slot,
                            *is_positional,
                        ));
                    } else {
                        // Nested index (e.g. ++$foo[0][0])
                        self.compile_nested_prefix_incdec(expr, true);
                    }
                } else if self.compile_multidim_incdec(expr, true, false) {
                } else if !self.compile_incdec_call_result(expr, true, true) {
                    self.compile_incdec_nomatch("prefix:<++>", expr);
                }
            }
            TokenKind::MinusMinus => {
                // `--($x)` is `--$x` — see the postfix twin.
                let expr = expr.peel_parens();
                let step = |operand: Expr| Expr::Unary {
                    op: TokenKind::MinusMinus,
                    expr: Box::new(operand),
                    word: false,
                };
                if self.compile_runtime_key_step(expr, step) {
                    return;
                }
                let scope_target = self.scope_name_step_target(expr);
                let expr = scope_target.as_ref().unwrap_or(expr);
                if let Some(var) = Self::temp_call_var(expr) {
                    // `--temp $c`: temporize `$c` then pre-decrement it (see the
                    // `++temp` case above).
                    self.emit_temp_save(&var);
                    let slot = self.local_map.get(&var).copied();
                    let name_idx = self.code.add_constant(Value::str(var));
                    self.code.emit(OpCode::PreDecrement(name_idx, slot));
                } else if let Expr::Var(name) = expr
                    && self.outer_write_undeclared(name)
                {
                    // `++$OUTER::x` of a name the outer scope lacks: `Nil`.
                    self.compile_incdec_nomatch(
                        "prefix:<-->",
                        &Expr::Literal(crate::ast::Literal::NIL),
                    );
                } else if let Expr::Var(name) = expr {
                    // `$OUTER::x++` writes the binding `OUTER::` names (#10676, #10827).
                    let outer_target = self.outer_write_target(name, false);
                    let name = outer_target.as_ref().unwrap_or(name);
                    if name.starts_with('!') && name.len() > 1 {
                        self.alloc_local(name);
                    }
                    let name_idx = self.code.add_constant(Value::str(name.clone()));
                    let slot = self.local_map.get(name).copied();
                    self.code.emit(OpCode::PreDecrement(name_idx, slot));
                } else if let Expr::BareWord(name) = expr {
                    if self.names_sigilless_binding(name) {
                        // The term key of the sigilless binding (ADR-12441).
                        let key = crate::term_names::term_key(name);
                        let slot = self.local_map.get(key.as_str()).copied();
                        let name_idx = self.code.add_constant(Value::str(key));
                        self.code.emit(OpCode::PreDecrement(name_idx, slot));
                    } else {
                        self.compile_incdec_nomatch("prefix:<-->", expr);
                    }
                } else if let Some(var_name) = Self::extract_vardecl_name(expr) {
                    self.compile_expr(expr);
                    self.code.emit(OpCode::Pop);
                    let slot = self.local_map.get(&var_name).copied();
                    let name_idx = self.code.add_constant(Value::str(var_name));
                    self.code.emit(OpCode::PreDecrement(name_idx, slot));
                } else if let Some(name) = Self::assign_expr_lvalue_name(expr)
                    && !name.starts_with('@')
                    && !name.starts_with('%')
                {
                    // `--($x .= method)`: see the `++` case above — the `.=`
                    // mutator yields `$x` as an lvalue for the pre-decrement.
                    let name = name.to_string();
                    self.compile_expr(expr);
                    self.code.emit(OpCode::Pop);
                    let slot = self.local_map.get(&name).copied();
                    let name_idx = self.code.add_constant(Value::str(name));
                    self.code.emit(OpCode::PreDecrement(name_idx, slot));
                } else if super::expr_postfix::is_slice_step(expr) {
                    self.compile_incdec_nomatch("prefix:<-->", expr);
                } else if let Expr::Index {
                    target,
                    index,
                    is_positional,
                    ..
                } = expr
                {
                    if let Some(name) = self.written_container_name(target) {
                        self.compile_expr(index);
                        let target_slot = self
                            .local_map
                            .get(&name)
                            .copied()
                            .or_else(|| self.private_aggregate_attr_slot(&name));
                        let name_idx = self.code.add_constant(Value::str(name));
                        self.note_subscript_key(index, *is_positional);
                        self.code.emit(OpCode::PreDecrementIndex(
                            name_idx,
                            target_slot,
                            *is_positional,
                        ));
                    } else {
                        // Nested index (e.g. --$foo[0][0])
                        self.compile_nested_prefix_incdec(expr, false);
                    }
                } else if self.compile_multidim_incdec(expr, false, false) {
                } else if !self.compile_incdec_call_result(expr, false, true) {
                    self.compile_incdec_nomatch("prefix:<-->", expr);
                }
            }
            TokenKind::IntBitNeg => {
                self.compile_expr(expr);
                self.code.emit(OpCode::IntBitNeg);
            }
            TokenKind::BoolBitNeg => {
                self.compile_expr(expr);
                self.code.emit(OpCode::BoolBitNeg);
            }
            TokenKind::StrBitNeg => {
                self.compile_expr(expr);
                self.code.emit(OpCode::StrBitNeg);
            }
            TokenKind::Pipe => {
                let names_pair = std::mem::take(&mut self.slip_is_argument);
                self.compile_slip_operand(expr);
                self.code.emit(if names_pair {
                    OpCode::MakeSlip
                } else {
                    OpCode::MakeListSlip(0)
                });
            }
            _ => {
                self.compile_expr(expr);
                let op_name = format!("prefix:<{}>", super::helpers::token_kind_to_op_name(op));
                let name_idx = self.code.add_constant(Value::str(op_name));
                self.code.emit(OpCode::CallFunc {
                    name_idx,
                    arity: 1,
                    arg_sources_idx: None,
                    literal_native_args: 0,
                    static_arg_types: crate::opcode::StaticArgTypes::NONE,
                });
            }
        }
    }

    /// If `expr` is `temp $var` parsed as a `Call("temp", [Var])` (i.e. `temp`
    /// used as an lvalue expression rather than a statement, such as the operand
    /// of `++`/`--`), return the underlying simple variable name.
    pub(super) fn temp_call_var(expr: &Expr) -> Option<String> {
        if let Expr::Call { name, args, .. } = expr
            && name.as_str() == "temp"
            && args.len() == 1
            && let Expr::Var(var) = &args[0]
        {
            return Some(var.clone());
        }
        // Parenthesized `(temp $x)` parses to a `Let { is_temp: true }` wrapped in
        // a `DoStmt` rather than a `temp` call, so `(temp $x)++` reaches here too.
        if let Expr::DoStmt(stmt) = expr
            && let Stmt::Let {
                name,
                index: None,
                is_temp: true,
                ..
            } = stmt.as_ref()
        {
            return Some(name.clone());
        }
        None
    }

    /// Emit a `temp` save for the named scalar variable: its current value is
    /// pushed onto the let-saves stack and restored at the enclosing scope's exit.
    pub(super) fn emit_temp_save(&mut self, var: &str) {
        let slot = self.local_map.get(var).copied();
        let name_idx = self.code.add_constant(Value::str(var.to_string()));
        self.code.emit(OpCode::LetSave {
            name_idx,
            is_temp: true,
            slot,
        });
    }

    /// Emit an ELEMENT `let`/`temp` (`temp @a[i] = v`, `temp $t[1]<k>[1] = v`):
    /// save the element `container[key]`, then run the element assignment
    /// `assign` (if any), so scope exit writes the old value back into that
    /// element in place (#9434). When the container does not exist yet,
    /// `LetSaveElem` leaves `True` and the element is saved again once the
    /// assignment has vivified the path; the container and key expressions are
    /// evaluated a second time only then.
    pub(super) fn compile_let_save_elem(
        &mut self,
        container: &Expr,
        key: &Expr,
        is_positional: bool,
        is_temp: bool,
        assign: Option<&Expr>,
    ) {
        self.compile_expr(container);
        self.compile_expr(key);
        self.code.emit(OpCode::LetSaveElem {
            is_temp,
            is_positional,
        });
        if let Some(assign) = assign {
            self.compile_expr(assign);
            self.code.emit(OpCode::Pop);
        }
        let saved = self.code.emit(OpCode::JumpIfFalse(0));
        self.compile_expr(container);
        self.compile_expr(key);
        self.code.emit(OpCode::LetSaveElemVivified {
            is_temp,
            is_positional,
        });
        self.code.patch_jump(saved);
    }
}
