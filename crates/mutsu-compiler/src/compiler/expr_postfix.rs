use super::*;
use crate::opcode::compound_store_sites::CompoundStore;
use crate::symbol::Symbol;

impl Compiler {
    /// Compile `++`/`--` applied to a call of a named routine (`++f()`,
    /// `f()--`, ...).
    ///
    /// Raku's `prefix:<++>` binds its argument `is rw`, so this is legal exactly
    /// when the routine hands back a container — an `is rw` routine, or one
    /// whose tail is an explicit `return-rw`. The compiler cannot decide that
    /// here (the routine may be declared later in the file), so it emits a call
    /// to `__mutsu_incdec_named_sub_lvalue`, which resolves the routine at
    /// runtime and falls back to the very same `X::Multi::NoMatch` the plain
    /// `__mutsu_incdec_nomatch` path raises when it is not rw-capable.
    ///
    /// Returns `false` for compiler-internal lowerings, so the caller keeps its
    /// existing fallback.
    pub(super) fn compile_incdec_named_sub_lvalue(
        &mut self,
        expr: &Expr,
        inc: bool,
        prefix: bool,
    ) -> bool {
        let Expr::Call { name, args, .. } = expr else {
            return false;
        };
        // `++nqp::atposref_i(@a, $i)` steps the element reference the op hands
        // back (Fasta's hot loop); every other `nqp::` op is no lvalue.
        if name.with_str(|n| {
            n.starts_with("__mutsu_")
                || (n.starts_with("nqp::") && !n.starts_with("nqp::atposref_"))
        }) {
            return false;
        }
        let op_label = match (prefix, inc) {
            (true, true) => "prefix:<++>",
            (true, false) => "prefix:<-->",
            (false, true) => "postfix:<++>",
            (false, false) => "postfix:<-->",
        };
        self.compile_expr(&crate::lvalue_call::incdec_named_sub(
            name.resolve(),
            args.clone(),
            op_label,
        ));
        true
    }

    /// Compile postfix ++ on variable/index/method target.
    pub(super) fn compile_expr_postfix_inc(&mut self, expr: &Expr) {
        // `($x)++` is `$x++` — the parenthesization marker the parser
        // records for every `(...)` must not hide the lvalue from the
        // shape dispatch below.
        let expr = expr.peel_parens();
        let step = |operand: Expr| Expr::PostfixOp {
            op: TokenKind::PlusPlus,
            expr: Box::new(operand),
        };
        if self.compile_runtime_key_step(expr, step) {
            return;
        }
        let scope_target = self.scope_name_step_target(expr);
        let expr = scope_target.as_ref().unwrap_or(expr);
        if let Some(var) = Self::temp_call_var(expr) {
            // `(temp $c)++`: `temp $c` temporizes `$c` (saved for restoration at
            // scope exit) and yields it as an lvalue, so `++` post-increments the
            // live variable — mirrors the prefix `++temp $c` handling.
            self.emit_temp_save(&var);
            let slot = self.local_map.get(&var).copied();
            let name_idx = self.code.add_constant(Value::str(var));
            self.code.emit(OpCode::PostIncrement(name_idx, slot));
        } else if let Expr::Var(name) = expr
            && self.outer_write_undeclared(name)
        {
            // `$OUTER::x++` of a name the outer scope lacks: `Nil` (#17839).
            self.compile_incdec_nomatch("postfix:<++>", &Expr::Literal(crate::ast::Literal::NIL));
        } else if let Expr::Var(name) = expr {
            // `$OUTER::x++` writes the binding `OUTER::` names (#10676, #10827).
            let outer_target = self.outer_write_target(name, false);
            let name = outer_target.as_ref().unwrap_or(name);
            if name.starts_with('!') && name.len() > 1 {
                self.alloc_local(name);
            }
            let name_idx = self.code.add_constant(Value::str(name.clone()));
            let slot = self.local_map.get(name).copied();
            self.code.emit(OpCode::PostIncrement(name_idx, slot));
        } else if let Expr::BareWord(name) = expr {
            if self.names_sigilless_binding(name) {
                // Sigilless rw binding (e.g. for-loop `-> \v { v++ }`): the bare
                // word IS the env var (no local slot), so increment it by name.
                // The term key of the sigilless binding (ADR-12441).
                let key = crate::term_names::term_key(name);
                let slot = self.local_map.get(key.as_str()).copied();
                let name_idx = self.code.add_constant(Value::str(key));
                self.code.emit(OpCode::PostIncrement(name_idx, slot));
            } else {
                self.compile_incdec_nomatch("postfix:<++>", expr);
            }
        } else if let Some(var_name) = Self::extract_vardecl_name(expr) {
            // state/my declarator in expression position: `state $x++`, `my $x.++`
            self.compile_expr(expr);
            self.code.emit(OpCode::Pop);
            let slot = self.local_map.get(&var_name).copied();
            let name_idx = self.code.add_constant(Value::str(var_name));
            self.code.emit(OpCode::PostIncrement(name_idx, slot));
        } else if let Expr::Index {
            target,
            index,
            is_positional,
            ..
        } = expr
        {
            if let Some(name) = self.postfix_index_name(target) {
                self.compile_expr(index);
                // §1.5: bake the base container's scope-correct slot (as
                // `IndexAssignExprNamed` already does), so a shadowing inner
                // `my $b` is not resolved to the outer `$b`'s slot by name.
                let target_slot = self
                    .local_map
                    .get(&name)
                    .copied()
                    .or_else(|| self.private_aggregate_attr_slot(&name));
                let name_idx = self.code.add_constant(Value::str(name));
                self.code.emit(OpCode::PostIncrementIndex(
                    name_idx,
                    target_slot,
                    *is_positional,
                ));
            } else {
                // Nested index (e.g. $foo[0][0]++): read old value, increment,
                // write back via IndexAssign, and return old value.
                self.compile_nested_postfix_incdec(expr, true);
            }
        } else if self.compile_postfix_incdec_method_lvalue(expr, true)
            || self.compile_multidim_incdec(expr, true, true)
        {
        } else if let Expr::AssignExpr {
            name,
            is_bind: true,
            ..
        } = expr
            && !name.starts_with(['@', '%', '&'])
        {
            // `($x := $y)++` binds, then steps the variable `$x` now names.
            self.compile_expr(expr);
            self.code.emit(OpCode::Pop);
            let slot = self.local_map.get(name).copied();
            let name_idx = self.code.add_constant(Value::str(name.clone()));
            self.code.emit(OpCode::PostIncrement(name_idx, slot));
        } else if !self.compile_incdec_named_sub_lvalue(expr, true, false) {
            self.compile_incdec_nomatch("postfix:<++>", expr);
        }
    }

    /// `op` applied to an operand with no container to step: evaluate the
    /// operand (`++(++$x)` steps `$x` first, as in Raku) and raise the
    /// `X::Multi::NoMatch` that names its type.
    pub(super) fn compile_incdec_nomatch(&mut self, op: &str, operand: &Expr) {
        self.compile_expr(&Expr::Call {
            name: Symbol::intern("__mutsu_incdec_nomatch"),
            args: vec![
                Expr::Literal(crate::ast::Literal::str(op.to_string())),
                operand.clone(),
            ],
            listop: false,
        });
    }

    /// Compile postfix -- on variable/index/method target.
    pub(super) fn compile_expr_postfix_dec(&mut self, expr: &Expr) {
        // `($x)++` is `$x++` — the parenthesization marker the parser
        // records for every `(...)` must not hide the lvalue from the
        // shape dispatch below.
        let expr = expr.peel_parens();
        let step = |operand: Expr| Expr::PostfixOp {
            op: TokenKind::MinusMinus,
            expr: Box::new(operand),
        };
        if self.compile_runtime_key_step(expr, step) {
            return;
        }
        let scope_target = self.scope_name_step_target(expr);
        let expr = scope_target.as_ref().unwrap_or(expr);
        if let Some(var) = Self::temp_call_var(expr) {
            // `(temp $c)--`: temporize `$c` then post-decrement it (see the
            // `(temp $c)++` case above).
            self.emit_temp_save(&var);
            let slot = self.local_map.get(&var).copied();
            let name_idx = self.code.add_constant(Value::str(var));
            self.code.emit(OpCode::PostDecrement(name_idx, slot));
        } else if let Expr::Var(name) = expr
            && self.outer_write_undeclared(name)
        {
            // `$OUTER::x++` of a name the outer scope lacks: `Nil` (#17839).
            self.compile_incdec_nomatch("postfix:<-->", &Expr::Literal(crate::ast::Literal::NIL));
        } else if let Expr::Var(name) = expr {
            // `$OUTER::x++` writes the binding `OUTER::` names (#10676, #10827).
            let outer_target = self.outer_write_target(name, false);
            let name = outer_target.as_ref().unwrap_or(name);
            if name.starts_with('!') && name.len() > 1 {
                self.alloc_local(name);
            }
            let name_idx = self.code.add_constant(Value::str(name.clone()));
            let slot = self.local_map.get(name).copied();
            self.code.emit(OpCode::PostDecrement(name_idx, slot));
        } else if let Expr::BareWord(name) = expr {
            if self.names_sigilless_binding(name) {
                // Sigilless rw binding (e.g. for-loop `-> \v { v-- }`) — env var.
                // The term key of the sigilless binding (ADR-12441).
                let key = crate::term_names::term_key(name);
                let slot = self.local_map.get(key.as_str()).copied();
                let name_idx = self.code.add_constant(Value::str(key));
                self.code.emit(OpCode::PostDecrement(name_idx, slot));
            } else {
                self.compile_incdec_nomatch("postfix:<-->", expr);
            }
        } else if let Some(var_name) = Self::extract_vardecl_name(expr) {
            self.compile_expr(expr);
            self.code.emit(OpCode::Pop);
            let slot = self.local_map.get(&var_name).copied();
            let name_idx = self.code.add_constant(Value::str(var_name));
            self.code.emit(OpCode::PostDecrement(name_idx, slot));
        } else if let Expr::Index {
            target,
            index,
            is_positional,
            ..
        } = expr
        {
            if let Some(name) = self.postfix_index_name(target) {
                self.compile_expr(index);
                let target_slot = self
                    .local_map
                    .get(&name)
                    .copied()
                    .or_else(|| self.private_aggregate_attr_slot(&name));
                let name_idx = self.code.add_constant(Value::str(name));
                self.code.emit(OpCode::PostDecrementIndex(
                    name_idx,
                    target_slot,
                    *is_positional,
                ));
            } else {
                // Nested index (e.g. $foo[0][0]--): read old value, decrement,
                // write back via IndexAssign, and return old value.
                self.compile_nested_postfix_incdec(expr, false);
            }
        } else if self.compile_postfix_incdec_method_lvalue(expr, false)
            || self.compile_multidim_incdec(expr, false, true)
        {
        } else if let Expr::AssignExpr {
            name,
            is_bind: true,
            ..
        } = expr
            && !name.starts_with(['@', '%', '&'])
        {
            // `($x := $y)--` binds, then steps the variable `$x` now names.
            self.compile_expr(expr);
            self.code.emit(OpCode::Pop);
            let slot = self.local_map.get(name).copied();
            let name_idx = self.code.add_constant(Value::str(name.clone()));
            self.code.emit(OpCode::PostDecrement(name_idx, slot));
        } else if !self.compile_incdec_named_sub_lvalue(expr, false, false) {
            self.compile_incdec_nomatch("postfix:<-->", expr);
        }
    }

    /// Compile postfix ++/-- on a nested index expression (e.g. `$foo[0][0]++`).
    /// `expr` is the full Index expression (the operand of PostfixOp).
    /// `increment` is true for ++, false for --.
    ///
    /// Strategy:
    /// 1. Read old value into tmp_val
    /// 2. PostIncrement/PostDecrement on tmp_val (returns old value, stores new)
    /// 3. Save old value to tmp_old
    /// 4. Write back tmp_val (which now has new value) via IndexAssign
    /// 5. Return tmp_old (the old value before increment)
    fn compile_nested_postfix_incdec(&mut self, expr: &Expr, increment: bool) {
        let op = if increment {
            TokenKind::PlusPlus
        } else {
            TokenKind::MinusMinus
        };
        if self.compile_incdec_through_bound_root(expr, |elem| Expr::PostfixOp {
            op,
            expr: Box::new(elem),
        }) {
            return;
        }
        if let Expr::Index {
            target,
            index,
            is_positional,
            ..
        } = expr
        {
            // The read and the write-back both subscript with `index`; evaluate
            // it once when it is anything but a literal or a variable
            // (`@$a[$++]++` must advance the state variable once).
            if !matches!(index.as_ref(), Expr::Literal(_) | Expr::Var(_)) {
                let tmp_key = format!("__mutsu_nested_incdec_key_{}", self.code.constants.len());
                let tmp_key_idx = self.code.add_constant(Value::str(tmp_key.clone()));
                self.compile_expr(index);
                self.code.emit(OpCode::SetGlobal(tmp_key_idx));
                let hoisted = Expr::Index {
                    target: target.clone(),
                    index: Box::new(Expr::Var(tmp_key)),
                    is_positional: *is_positional,
                    spelling: Default::default(),
                };
                return self.compile_nested_postfix_incdec_hoisted(&hoisted, increment);
            }
            self.compile_nested_postfix_incdec_hoisted(expr, increment);
        }
    }

    fn compile_nested_postfix_incdec_hoisted(&mut self, expr: &Expr, increment: bool) {
        if let Expr::Index {
            target,
            index,
            is_positional,
            ..
        } = expr
        {
            let tmp_val = format!("__mutsu_nested_incdec_val_{}", self.code.constants.len());
            let tmp_val_idx = self.code.add_constant(Value::str(tmp_val.clone()));
            let tmp_old = format!("__mutsu_nested_incdec_old_{}", self.code.constants.len());
            let tmp_old_idx = self.code.add_constant(Value::str(tmp_old));

            // 1. Read current value and store in tmp_val
            self.compile_expr(expr);
            self.code.emit(OpCode::SetGlobal(tmp_val_idx));

            // 2. PostIncrement/PostDecrement on tmp_val:
            //    - pushes old value on stack
            //    - sets tmp_val = old +/- 1
            if increment {
                self.code.emit(OpCode::PostIncrement(tmp_val_idx, None));
            } else {
                self.code.emit(OpCode::PostDecrement(tmp_val_idx, None));
            }
            // Stack now has old value; tmp_val has new value
            self.code.emit(OpCode::SetGlobal(tmp_old_idx));

            // 3. Write back the new value (tmp_val) via IndexAssign. Preserve the
            //    subscript's positional/associative kind so an autovivified
            //    intermediate container is a Hash for `%h<a><b>++` (associative)
            //    and an Array for `@a[0][1]++` (positional) — a hardcoded `true`
            //    here wrongly made `%h<a><b>++` create an Array.
            let assign_expr = Expr::IndexAssign {
                target: target.clone(),
                index: index.clone(),
                value: Box::new(Expr::Var(tmp_val)),
                is_positional: *is_positional,
                spelling: Default::default(),
            };
            let start = self.code.ops.len();
            self.compile_expr(&assign_expr);
            self.code
                .mark_store(start, CompoundStore::step(true, increment));
            self.code.emit(OpCode::Pop);

            // 4. Push the old value as the result of the post-increment expression
            self.code.emit(OpCode::GetGlobal(tmp_old_idx));
        }
    }
}
