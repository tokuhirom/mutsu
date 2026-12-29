//! Integer division/mod, gcd/lcm, infix min/max, string/list repeat (`xx`),
//! and function composition ops.
use super::*;
use std::sync::Arc;

impl Interpreter {
    /// Fast path for `@var.shift xx N` and `@var.pop xx N`.
    /// Drains N elements in bulk instead of running a thunk N times.
    fn try_bulk_shift_pop(
        &mut self,
        data: &crate::value::SubData,
        n: usize,
    ) -> Result<Option<Vec<Value>>, RuntimeError> {
        use crate::ast::{Expr, Stmt};
        if data.body.len() != 1 {
            return Ok(None);
        }
        let (var_name, is_shift) = match &data.body[0] {
            Stmt::Expr(Expr::MethodCall {
                target, name, args, ..
            }) if args.is_empty() && (name.as_str() == "shift" || name.as_str() == "pop") => {
                let vname = match target.as_ref() {
                    Expr::Var(v) => v.clone(),
                    Expr::ArrayVar(v) => format!("@{}", v),
                    _ => return Ok(None),
                };
                (vname, name.as_str() == "shift")
            }
            _ => return Ok(None),
        };
        // Look up the array in env
        let arr_key = if var_name.starts_with('@') {
            var_name.clone()
        } else {
            format!("@{}", var_name)
        };
        let target_val = self
            .env()
            .get(&arr_key)
            .or_else(|| self.env().get(&var_name))
            .cloned()
            .unwrap_or(Value::NIL);
        // A shared `ContainerRef` cell is the binding, not a different kind of
        // value: deref to reach the array and write the drained result back
        // THROUGH the cell below, so every alias (and the owner's local slot,
        // which holds the same cell) observes it. Without this the whole bulk
        // path silently bailed the moment a container took a cell, and
        // `@o.shift xx $_` fell back to one closure call per repetition -- 33ms
        // to 4s on a 1200-element drain.
        let cell = match target_val.view() {
            ValueView::ContainerRef(c) => Some(c.clone()),
            _ => None,
        };
        let target_val = if cell.is_some() {
            target_val.deref_container()
        } else {
            target_val
        };
        let Some((arc_items, kind)) = target_val.into_array() else {
            return Ok(None);
        };
        if !kind.is_real_array() {
            return Ok(None);
        }
        let mut items = (*arc_items).clone();
        let actual_n = n.min(items.len());
        let result = if is_shift {
            let rest = items.split_off(actual_n);
            let shifted = items;
            items = crate::value::ArrayData::new(rest);
            shifted
        } else {
            // pop
            let split_at = items.len().saturating_sub(actual_n);
            let popped: Vec<Value> = items.drain(split_at..).rev().collect();
            crate::value::ArrayData::new(popped)
        };
        // Write the mutated array back
        let new_arr = Value::array_with_kind(crate::gc::Gc::new(items), kind);
        if let Some(cell) = cell {
            Value::store_through_cell(&cell, &new_arr);
        } else {
            let lookup_key = if self.env().contains_key(&arr_key) {
                &arr_key
            } else {
                &var_name
            };
            self.env_mut().insert(lookup_key.to_string(), new_arr);
        }
        Ok(Some(result.into_items()))
    }

    /// Interpreter-native implementation of xx-repeat for thunks.
    /// Compiles the thunk body once and runs it N times via `run_reuse`,
    /// avoiding the interpreter roundtrip through `eval_xx_repeat_thunk`.
    fn vm_xx_repeat_thunk(
        &mut self,
        data: &crate::gc::Gc<crate::value::SubData>,
        n: usize,
    ) -> Result<Vec<Value>, RuntimeError> {
        // The compiler bakes every compiler-generated `xx` thunk into the
        // enclosing code object's closure pool. Invoke that bytecode through
        // the normal closure-call ABI: it installs the closure's own captured
        // environment and upvalues, then restores the caller state. Running
        // it as a bare reusable block would instead inherit the caller's frame
        // layout, which is not a closure invocation and can bind a capture to
        // the wrong local slot.
        if let Some(code) = &data.compiled_code {
            let empty_fns = crate::opcode::CompiledFns::default();
            let fns = data.compiled_fns.as_deref().unwrap_or(&empty_fns);
            let mut out = Vec::with_capacity(n);
            for _ in 0..n {
                let value = self.call_compiled_closure(data, code, Vec::new(), fns)?;
                if let ValueView::Slip(items) = value.view() {
                    out.extend(items.iter().cloned());
                } else {
                    out.push(value.into_repetition());
                }
            }
            return Ok(out);
        }

        // RAII (`MarkContextGuard`,
        // `todo/deep/mark-context-flags-leak-across-live-call-boundary.md`):
        // this drives the thunk body directly via `run_reuse` rather than
        // `with_nested_registers` (which the map/grep eager loops go through
        // and which already isolates this flag family) -- isolate it here so
        // a caller's pending `:=` mark does not leak into the thunk's own
        // vardecl/store opcodes across the `n` repeated runs below.
        let _mark_context_guard = crate::vm::vm_call_state_guard::MarkContextGuard::new(self);
        // Save env keys that the thunk captures
        let touched_keys: Vec<String> = data.env.keys().map(|k| k.resolve()).collect();
        let saved: Vec<(String, Option<Value>)> = touched_keys
            .iter()
            .map(|k| (k.clone(), self.env().get(k).cloned()))
            .collect();

        // Install captured env
        for (k, v) in data.env.iter() {
            if matches!(
                self.env().get_sym(*k).map(Value::view),
                Some(ValueView::Array(..))
            ) && matches!(v.view(), ValueView::Array(..))
            {
                continue;
            }
            self.env_mut().insert_sym(*k, v.clone());
        }

        // Runtime-created Sub values do not carry bytecode. Keep their legacy
        // AST compilation fallback, but only for that genuinely uncompiled
        // shape.
        let mut compiler = crate::compiler::Compiler::new();
        let (code, compiled_fns) = compiler.compile(&data.body);
        let code = Arc::new(code);

        // Run N times, collecting results
        let mut out = Vec::with_capacity(n);
        let saved_stack = std::mem::take(&mut self.stack);
        let saved_locals_base = self.locals.push_frame(0);
        // `run_reuse` executes the thunk's compiled ops directly on `self`
        // without resetting `self.upvalues` (unlike `with_nested_registers`,
        // which the map/grep eager loops go through) -- so a `GetUpvalue` in
        // the thunk body would otherwise index whatever array the ENCLOSING
        // frame installed, silently reading an unrelated capture on an index
        // collision. Install the thunk's own upvalues for the duration. See
        // todo/tickets/inline-closure-exec-sites-skip-upvalue-array-install.md.
        let saved_upvalues = std::mem::replace(&mut self.upvalues, data.upvalues.clone());

        for _ in 0..n {
            match self.run_reuse(&code, &compiled_fns) {
                Ok(()) => {
                    let val = self.env().get("_").cloned().unwrap_or(Value::NIL);
                    // A Slip result contributes its elements per repetition
                    // (`Slip(1,2) xx *` is 1,2,1,2,… — same as the
                    // value-repeat path's Slip handling).
                    if let ValueView::Slip(items) = val.view() {
                        out.extend(items.iter().cloned());
                    } else {
                        out.push(val.into_repetition());
                    }
                }
                Err(e) => {
                    self.stack = saved_stack;
                    self.locals.pop_frame(saved_locals_base);
                    self.upvalues = saved_upvalues;
                    // Restore env
                    for (k, orig) in saved {
                        match orig {
                            Some(v) => {
                                self.env_mut().insert(k, v);
                            }
                            None => {
                                self.env_mut().remove(&k);
                            }
                        }
                    }
                    return Err(e);
                }
            }
        }

        self.stack = saved_stack;
        self.locals.pop_frame(saved_locals_base);
        self.upvalues = saved_upvalues;
        // Restore env, but keep mutations to arrays (e.g. shift/pop
        // inside the thunk should persist).
        for (k, orig) in saved {
            // If the thunk mutated an array variable (e.g. via .shift),
            // keep the mutated version instead of restoring the original.
            let current = self.env().get(&k).cloned();
            let should_keep_current = matches!(
                (
                    orig.as_ref().map(Value::view),
                    current.as_ref().map(Value::view)
                ),
                (Some(ValueView::Array(..)), Some(ValueView::Array(..)))
            );
            if should_keep_current {
                continue;
            }
            match orig {
                Some(v) => {
                    self.env_mut().insert(k, v);
                }
                None => {
                    self.env_mut().remove(&k);
                }
            }
        }
        Ok(out)
    }

    pub(super) fn exec_int_div_op(&mut self) -> Result<(), RuntimeError> {
        let right = self.stack.pop().unwrap();
        let left = self.stack.pop().unwrap();
        // Two plain small `Int`s, as `%` has it: nothing to coerce or thread.
        if !self.plain_infix_override("infix:<div>")
            && left.as_int().is_some()
            && right.as_int().is_some_and(|b| b != 0)
        {
            self.stack.push(crate::builtins::int_div(&left, &right));
            return Ok(());
        }
        let result = self.eval_counting_with_junctions(left, right, |vm, l, r| {
            // ADR-0071: the native implementation is one candidate of
            // `&infix:<div>`, so a user `multi` that out-narrows it takes the
            // call. Free unless such a routine is in scope.
            if let Some(result) = vm.try_user_infix("infix:<div>", &l, &r)? {
                return Ok(result);
            }
            if let Some(failure) = vm.object_by_zero_failure("div", &l, &r)? {
                return Ok(failure);
            }
            let (l, r) = vm.defined_integer_operands("div", l, r)?;
            // Text that is no number divides by a zero first.
            if let Some(failure) = crate::runtime::utils::str_numeric_operand_failure(&l)
                && r.to_f64() != 0.0
            {
                return Ok(failure);
            }
            Ok(crate::builtins::int_div(&l, &r))
        })?;
        self.stack.push(result);
        Ok(())
    }

    pub(super) fn exec_int_mod_op(&mut self) -> Result<(), RuntimeError> {
        let right = self.stack.pop().unwrap();
        let left = self.stack.pop().unwrap();
        // Two plain small `Int`s, as `%` has it: nothing to coerce or thread.
        if !self.plain_infix_override("infix:<mod>")
            && let Some(a) = left.as_int()
            && let Some(b) = right.as_int()
            && b != 0
        {
            self.stack
                .push(Value::int(crate::builtins::arith::int_mod_i64(a, b)));
            return Ok(());
        }
        let result = self.eval_counting_with_junctions(left, right, |vm, l, r| {
            // ADR-0071, as for `div` above.
            if let Some(result) = vm.try_user_infix("infix:<mod>", &l, &r)? {
                return Ok(result);
            }
            let (l, r) = vm.defined_integer_operands("mod", l, r)?;
            // Text that is no number throws here, where `%` answers a Failure.
            for operand in [&l, &r] {
                if let Some(failure) = crate::runtime::utils::str_numeric_operand_failure(operand) {
                    crate::vm::vm_var_ops::throw_if_failure(&failure)?;
                }
            }
            // `mod` is `%` on the operands' numeric values: floored for
            // integers, exact for rationals (`7.5 mod 2` is 1.5), with the same
            // `using %` Failure for a zero divisor; an `Int` over a non-`Int`
            // `Real` is the `Real, Real` candidate.
            crate::builtins::arith_mod_op(l, r)
        })?;
        self.stack.push(result);
        Ok(())
    }

    pub(super) fn exec_gcd_op(&mut self) -> Result<(), RuntimeError> {
        if self.thread_infix("infix:<gcd>", Self::exec_gcd_op)? {
            return Ok(());
        }
        let right = self.stack.pop().unwrap();
        let left = self.stack.pop().unwrap();
        // ADR-0071, as for `div` above. `gcd` reduces both operands to `Int`,
        // so a user candidate is the only way to give it another type at all
        // (Math::NumberTheory's `(10 + 15i) gcd 25` over Gaussian integers).
        if let Some(result) = self.try_user_infix("infix:<gcd>", &left, &right)? {
            self.stack.push(result);
            return Ok(());
        }
        let (left, right) = self.defined_integer_operands("gcd", left, right)?;
        self.stack.push(crate::builtins::int_gcd(&left, &right));
        Ok(())
    }

    pub(super) fn exec_lcm_op(&mut self) -> Result<(), RuntimeError> {
        if self.thread_infix("infix:<lcm>", Self::exec_lcm_op)? {
            return Ok(());
        }
        let right = self.stack.pop().unwrap();
        let left = self.stack.pop().unwrap();
        // ADR-0071, as for `gcd` above.
        if let Some(result) = self.try_user_infix("infix:<lcm>", &left, &right)? {
            self.stack.push(result);
            return Ok(());
        }
        let (left, right) = self.defined_integer_operands("lcm", left, right)?;
        self.stack.push(crate::builtins::int_lcm(&left, &right));
        Ok(())
    }

    /// Infix `min` / `max`; `chained` as in `OpCode::InfixMin`.
    // Cost: as `min_max_values`.
    pub(super) fn exec_min_max_op(
        &mut self,
        is_min: bool,
        chained: bool,
    ) -> Result<(), RuntimeError> {
        let (left, right) = self.pop_fetched_operands()?;
        let result = match self.min_max_of_junction(is_min, &left, &right)? {
            Some(chosen) => chosen,
            None => self.min_max_values(is_min, chained, left, right)?,
        };
        self.stack.push(result);
        Ok(())
    }

    // Cost: O(n), n = chars of the left operand: the result is one repeat strand
    // (ADR-0120); O(n * c), c = repeat count, only when it has to be built flat
    // (under `STRAND_MIN_BYTES`, or copies that compose -- see str_prim::repeat).
    pub(super) fn exec_string_repeat_op(&mut self) -> Result<(), RuntimeError> {
        if self.thread_infix("infix:<x>", Self::exec_string_repeat_op)? {
            return Ok(());
        }
        let right = self.stack.pop().unwrap();
        let left = self.stack.pop().unwrap();
        let right = self.fetch_proxy_operand(right)?;
        let left = self.fetch_proxy_operand(left)?;
        // A user `infix:<x>` candidate answers first (`x=` compiles to this op
        // too, so its compound form reaches the candidate as well).
        if let Some(result) = self.try_user_infix("infix:<x>", &left, &right)? {
            self.stack.push(result);
            return Ok(());
        }
        let (left, right) = (left.into_deref(), right.into_deref());

        self.refuse_outside_any("x", &left, &right)?;
        let right = self.undefined_repeat_count("x", &left, right)?;

        // Whatever on RHS produces a WhateverCode closure
        if matches!(right.view(), ValueView::Whatever) {
            self.stack.push(self.make_x_whatevercode(left));
            return Ok(());
        }

        let right = self.repeat_count_operand(right)?;
        crate::runtime::Interpreter::refuse_zero_denominator_count(&right)?;
        let Some(n_raw) = crate::runtime::Interpreter::parse_repeat_count(&right)? else {
            // `'a' x Inf` is a Failure (X::NYI), not an exception.
            self.stack.push(RuntimeError::nyi_failure("Cat object"));
            return Ok(());
        };
        let n = n_raw.max(0) as usize;
        // Infix `x` stringifies its LEFT operand via `.Str` (the right operand is
        // a repeat count and must stay numeric, so it is NOT run through this),
        // so an operand whose class defines a user `Str` must dispatch it —
        // `coerce_to_str` alone only knows `.gist` (rendering `Foo()`). This is
        // an internal redispatch with no surrounding CallMethod op, so drain any
        // captured-outer writeback into the caller's slot, mirroring
        // `exec_concat_op`.
        let left = if crate::builtins::is_buf_like(&left) {
            super::vm_coerce_concat_ops::concat_operand_stringy(left)?
        } else {
            left
        };
        let caller_code = self.current_code;
        let left = self.coerce_stringy_operand(left)?;
        self.reconcile_caller_after_internal_dispatch(caller_code);
        let result = crate::builtins::str_prim::repeat(&left, n)?;
        self.stack.push(result);
        Ok(())
    }

    // Cost: O(k * s), k = repeat count up to 10**6, s = Slip width (every
    // element built eagerly, as Rakudo does for a finite count); above that or
    // for `xx *`, O(1) and a lazy stage building each repetition on pull.
    pub(super) fn exec_list_repeat_op(
        &mut self,
        fresh: bool,
        thunk: bool,
    ) -> Result<(), RuntimeError> {
        // Only a Junction as the count threads; it takes one on the left along.
        let threaded = self.stack.last().is_some_and(Value::is_junction_value)
            && match (fresh, thunk) {
                (_, true) => {
                    self.thread_infix("infix:<xx>", |vm| vm.exec_list_repeat_op(false, true))?
                }
                (true, false) => {
                    self.thread_infix("infix:<xx>", |vm| vm.exec_list_repeat_op(true, false))?
                }
                (false, false) => {
                    self.thread_infix("infix:<xx>", |vm| vm.exec_list_repeat_op(false, false))?
                }
            };
        if threaded {
            return Ok(());
        }
        let right = self.stack.pop().unwrap();
        let right = self.fetch_operand_proxy(right)?;
        let left = self.stack.pop().unwrap();

        // Fast path for xx-reeval thunks (compiler-generated repeat blocks)
        let code = match left.view() {
            ValueView::Sub(data) => Some(data.clone()),
            ValueView::WeakSub(weak) => weak.upgrade(),
            _ => None,
        };
        let is_code = code.is_some() || matches!(left.view(), ValueView::Routine { .. });
        let (count, right) = self.repeat_count(&left, &right)?;
        if thunk
            && let Some(data) = &code
            && let Some(n) = count
            && (n <= Self::REPEAT_EAGER_LIMIT as i64 || matches!(right.view(), ValueView::Int(_)))
        {
            let n = usize::try_from(n).unwrap_or(0);
            // Fast path: @var.shift xx N or @var.pop xx N — bulk drain
            if let Some(items) = self.try_bulk_shift_pop(data, n)? {
                let items = items.into_iter().map(Value::into_repetition).collect();
                self.stack.push(Value::seq(items));
                return Ok(());
            }
            let items = self.vm_xx_repeat_thunk(data, n)?;
            self.stack.push(Value::seq_bare_values(items));
            return Ok(());
        }

        // A counted repetition holds the value, an endless one the container.
        let result = match count {
            // A code object is a value here: only a thunk is called.
            Some(n) if is_code && !thunk && n <= Self::REPEAT_EAGER_LIMIT as i64 => {
                Value::seq_bare_values(vec![left; usize::try_from(n).unwrap_or(0)])
            }
            Some(_) if !thunk => {
                self.repeat_counted(&left.into_repetition(), &right, count, fresh)?
            }
            // In a Slip the code object is an element, which no pull calls.
            _ if is_code && !thunk => {
                self.repeat_counted(&Value::slip(vec![left]), &right, count, fresh)?
            }
            _ => self.repeat_counted(&left, &right, count, fresh)?,
        };
        self.stack.push(result);
        Ok(())
    }

    pub(super) fn exec_function_compose_op(&mut self) -> Result<(), RuntimeError> {
        let right = self.stack.pop().unwrap();
        let left = self.stack.pop().unwrap();
        // A declared `multi infix:<o>` is a candidate of the core operator.
        let composed = match self.try_user_infix("infix:<o>", &left, &right)? {
            Some(value) => value,
            None => self.compose_operands(left, right)?,
        };
        self.stack.push(composed);
        Ok(())
    }
}
