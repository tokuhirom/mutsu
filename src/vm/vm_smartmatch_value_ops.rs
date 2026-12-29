use super::*;

impl Interpreter {
    // Cost: O(d + c), d = modulo cost, c = operator dispatch and any user call.
    pub(super) fn exec_divisible_by_op(&mut self) -> Result<(), RuntimeError> {
        let right = self.stack.pop().unwrap();
        let left = self.stack.pop().unwrap();
        // Thread over junctions
        if matches!(left.view(), ValueView::Junction { .. })
            || matches!(right.view(), ValueView::Junction { .. })
        {
            let result = self.eval_counting_with_junctions(left, right, |vm, l, r| {
                vm.divisible_by_values(l, r)
            })?;
            self.stack.push(result);
            return Ok(());
        }
        let result = self.divisible_by_values(left, right)?;
        self.stack.push(result);
        Ok(())
    }

    /// `$a %% $b` is `$a % $b == 0`. Compute the modulo with the exact-rational
    /// semantics of `arith_mod` (so Rat/Num/BigInt operands work, not just Int),
    /// then test the remainder for zero. A zero divisor is a soft `Failure`
    /// (dividend and `infix:<%%>`, matching Rakudo) — it is returned, not
    /// thrown, so `grep: 10 %% *` treats it as false instead of dying.
    pub(super) fn divisible_by_values(
        &mut self,
        left: Value,
        right: Value,
    ) -> Result<Value, RuntimeError> {
        if let Some(value) = self.try_user_infix("infix:<%%>", &left, &right)? {
            return Ok(value);
        }
        let (left, right) = (left.into_deref(), right.into_deref());
        // Two plain `Int`s with a non-zero divisor: `coerce_numeric` and
        // `arith_mod` would land on this same floored modulus
        // (`int_mod_i64`, ADR-0118) after building and dispatching on
        // coerced copies of both operands (#19323).
        if let (ValueView::Int(a), ValueView::Int(b)) = (left.view(), right.view())
            && b != 0
        {
            return Ok(Value::truth(crate::builtins::arith::int_mod_i64(a, b) == 0));
        }
        if let Some(failure) = self.object_by_zero_failure("%%", &left, &right)? {
            return Ok(failure);
        }
        let (left, right) = self.defined_integer_operands("%%", left, right)?;
        crate::vm::vm_arith_ops::throw_if_not_a_number(&left)?;
        crate::vm::vm_arith_ops::throw_if_not_a_number(&right)?;
        let (l, r) = runtime::coerce_numeric(left.clone(), right);
        if !r.truthy() {
            return Ok(RuntimeError::divide_by_zero_failure(
                Some(left),
                Some("infix:<%%>"),
            ));
        }
        let remainder = crate::builtins::arith_mod(l, r)?;
        if Self::is_failure_value(&remainder) {
            return Ok(remainder);
        }
        Ok(Value::truth(!remainder.truthy()))
    }

    // Cost: O(d + c), d = modulo cost, c = operator dispatch and any user call.
    pub(super) fn exec_not_divisible_by_op(&mut self) -> Result<(), RuntimeError> {
        let right = self.stack.pop().unwrap();
        let left = self.stack.pop().unwrap();
        // Thread over junctions
        if matches!(left.view(), ValueView::Junction { .. })
            || matches!(right.view(), ValueView::Junction { .. })
        {
            // `!%%` is the negation of `%%`: one Bool of the whole Junction.
            let divisible = self.eval_counting_with_junctions(left, right, |vm, l, r| {
                vm.divisible_by_values(l, r)
            })?;
            let result = Value::truth(!divisible.truthy());
            self.stack.push(result);
            return Ok(());
        }
        let result = self.not_divisible_by_values(left, right)?;
        self.stack.push(result);
        Ok(())
    }

    /// `$a !%% $b` is `not ($a %% $b)`. Negating a `Failure` in a boolean
    /// context marks it handled and reads as `False` (so `!%%` itself never
    /// dies on a zero divisor), matching Rakudo's `6 !%% 0` => `True`.
    fn not_divisible_by_values(
        &mut self,
        left: Value,
        right: Value,
    ) -> Result<Value, RuntimeError> {
        let result = self.divisible_by_values(left, right)?;
        if Self::is_failure_value(&result) {
            result.mark_failure_handled();
        }
        Ok(Value::truth(!result.truthy()))
    }
}
