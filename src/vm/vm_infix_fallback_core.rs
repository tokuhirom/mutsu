//! The core bodies of the operators whose generic infix-call route must
//! still coerce and autothread like their opcodes do (#18478).
use super::*;

/// A core binary operator body over two owned operands.
type CoreBinary = fn(&mut Interpreter, Value, Value) -> Result<Value, RuntimeError>;

impl Interpreter {
    /// The core answer of `name` over `call_args` when `name` is a string or
    /// numeric comparison or `~`; `None` for every other operator. Reached
    /// from [`Self::call_infix_fallback`] once user candidates declined.
    // Cost: the operator's own cost (O(p) for a string comparison, p = common
    // prefix; O(n) for `~` over n result bytes); O(1) to decline.
    pub(super) fn core_comparison_or_concat(
        &mut self,
        name: &str,
        call_args: &[Value],
    ) -> Result<Option<Value>, RuntimeError> {
        // `eq ne lt gt le ge` reach here when the compiler kept the generic
        // infix-call route for a user candidate that does not apply at run
        // time (a module's operator that is out of scope here, #18478). The
        // core operator coerces with `.Stringy` and autothreads a Junction
        // operand, which the fallback's reduction table does not.
        if call_args.len() == 2
            && let Some(kind) = super::vm_operator_values::StrCmp::from_op(name)
        {
            return self
                .str_cmp_values_core(
                    kind,
                    crate::vm::vm_infix_fallback::unwrap_operand_value(call_args[0].clone()),
                    crate::vm::vm_infix_fallback::unwrap_operand_value(call_args[1].clone()),
                )
                .map(Some);
        }
        // `~` likewise, folded through its one implementation (`infix_concat`
        // threads a Junction operand and coerces with `.Stringy`).
        if name == "~" && call_args.len() >= 2 {
            let mut acc = self.fetch_proxy_for_store(
                crate::vm::vm_infix_fallback::unwrap_operand_value(call_args[0].clone()),
            )?;
            for rhs in &call_args[1..] {
                let rhs = self.fetch_proxy_for_store(
                    crate::vm::vm_infix_fallback::unwrap_operand_value(rhs.clone()),
                )?;
                acc = self.infix_concat(acc, rhs)?;
            }
            return Ok(Some(acc));
        }
        // The numeric comparisons likewise, through the one implementation
        // their opcodes and `&infix:<==>` share.
        if call_args.len() == 2 {
            let compare: Option<CoreBinary> = match name {
                "==" => Some(Self::num_eq_values),
                "!=" => Some(Self::num_ne_values),
                "≠" => Some(Self::num_ne_core_values),
                "<" => Some(Self::num_lt_values),
                "<=" => Some(Self::num_le_values),
                "≤" => Some(Self::num_le_core_values),
                ">" => Some(Self::num_gt_values),
                ">=" => Some(Self::num_ge_values),
                "≥" => Some(Self::num_ge_core_values),
                _ => None,
            };
            if let Some(compare) = compare {
                let left = self.fetch_proxy_for_store(
                    crate::vm::vm_infix_fallback::unwrap_operand_value(call_args[0].clone()),
                )?;
                let right = self.fetch_proxy_for_store(
                    crate::vm::vm_infix_fallback::unwrap_operand_value(call_args[1].clone()),
                )?;
                return compare(self, left, right).map(Some);
            }
        }
        Ok(None)
    }

    /// The core `*`, `/` or `-`, in either spelling, over two operands; `None`
    /// for every other operator. A declaration of one spelling leaves the
    /// other one, and what its own candidates decline, to the core routine,
    /// which coerces and threads as the opcode does: an object without a
    /// `.Numeric` throws, a non-numeric string is a Failure.
    // Cost: the operation's own cost, times the eigenstates of a Junction;
    // O(1) to decline.
    pub(super) fn core_spelled_arithmetic(
        &mut self,
        name: &str,
        call_args: &[Value],
    ) -> Result<Option<Value>, RuntimeError> {
        let operation: CoreBinary = match name {
            "*" | "\u{00D7}" => Self::mul_core_values,
            "/" | "\u{00F7}" => Self::div_core_values,
            "-" | "\u{2212}" => Self::sub_core_values,
            _ => return Ok(None),
        };
        let [left, right] = call_args else {
            return Ok(None);
        };
        let left = self.fetch_proxy_for_store(
            crate::vm::vm_infix_fallback::unwrap_operand_value(left.clone()),
        )?;
        let right = self.fetch_proxy_for_store(
            crate::vm::vm_infix_fallback::unwrap_operand_value(right.clone()),
        )?;
        self.eval_counting_with_junctions(left, right, operation)
            .map(Some)
    }

    // Cost: O(d), d = digits of the operands (O(1) for machine numbers).
    fn mul_core_values(&mut self, left: Value, right: Value) -> Result<Value, RuntimeError> {
        let _overflow = self.rat_overflow_scope_for(&left, &right);
        if let Some(result) = self.range_instance_arithmetic("*", &left, &right)? {
            return Ok(result);
        }
        Ok(
            match self.coerce_numeric_bridge_pair_strict("*", left, right)? {
                Ok((l, r)) => crate::builtins::arith_mul(l, r),
                Err(failure) => failure,
            },
        )
    }

    // Cost: O(d²), d = digits of the operands (O(1) for machine numbers).
    fn div_core_values(&mut self, left: Value, right: Value) -> Result<Value, RuntimeError> {
        let _overflow = self.rat_overflow_scope_for_div(&left, &right);
        if let Some(result) = self.range_instance_arithmetic("/", &left, &right)? {
            return Ok(result);
        }
        match self.coerce_numeric_bridge_pair_strict("/", left, right)? {
            Ok((l, r)) => crate::builtins::arith_div(l, r),
            Err(failure) => Ok(failure),
        }
    }

    // Cost: O(d), d = digits of the operands (O(1) for machine numbers).
    fn sub_core_values(&mut self, left: Value, right: Value) -> Result<Value, RuntimeError> {
        let _overflow = self.rat_overflow_scope_for(&left, &right);
        if let Some(result) = self.range_instance_arithmetic("-", &left, &right)? {
            return Ok(result);
        }
        if crate::builtins::arith::is_temporal_operand(&left)
            || crate::builtins::arith::is_temporal_operand(&right)
        {
            return Ok(crate::builtins::arith_sub(left, right));
        }
        Ok(
            match self.coerce_numeric_bridge_pair_strict("-", left, right)? {
                Ok((l, r)) => crate::builtins::arith_sub(l, r),
                Err(failure) => failure,
            },
        )
    }
}
