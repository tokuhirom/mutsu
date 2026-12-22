//! Undefined operands of the arithmetic infixes where no opcode sees them: the
//! metaoperators (`[+] Int, 1`, `Any,2 Z+ 1,1`), the routine forms and `.sum`.
//!
//! The rules are those of `$a + $b` (`coerce_numeric_bridge_pair_strict`):
//! `Mu` has no candidate, a numeric type object throws
//! `X::Numeric::Uninitialized`, `Nil` and every other type object warn and
//! count as their zero (#23106).

use crate::builtins::method_table::collections::list_aggregate;
use crate::runtime::Interpreter;
use crate::runtime::methods_signature_errors::make_multi_no_match_error_detailed;
use crate::runtime::undefined_numeric::routine_no_match;
use crate::symbol::Symbol;
use crate::value::{RuntimeError, Value, ValueView};

/// Whether `value` is a type object or `Nil`.
// Cost: O(1).
pub(crate) fn is_undefined_operand(value: &Value) -> bool {
    value.is_package_value() || value.is_nil()
}

/// Whether `op` is an infix whose catch-all candidate is
/// `a.Numeric op b.Numeric`.
// Cost: O(1).
pub(crate) fn numifies_operands(op: &str) -> bool {
    matches!(op, "+" | "-" | "*" | "/" | "%" | "**")
}

/// `X::Multi::NoMatch` when either operand is `Mu`, which no candidate takes.
// Cost: O(1).
pub(super) fn refuse_mu_operand(op: &str, left: &Value, right: &Value) -> Result<(), RuntimeError> {
    let is_mu = |v: &Value| matches!(v.view(), ValueView::Package(name) if name == crate::sym!("Mu"));
    if is_mu(left) || is_mu(right) {
        return Err(routine_no_match(
            &format!("infix:<{op}>"),
            &[left.clone(), right.clone()],
        ));
    }
    Ok(())
}

impl Interpreter {
    /// The numbers `left op right` works on when an operand is undefined.
    // Cost: O(1), plus a user class's `Numeric` call.
    pub(crate) fn numify_undefined_operands(
        &mut self,
        op: &str,
        left: Value,
        right: Value,
    ) -> Result<(Value, Value), RuntimeError> {
        refuse_mu_operand(op, &left, &right)?;
        for operand in [&left, &right] {
            if operand.is_package_value() {
                crate::vm::vm_comparison_ops::check_type_object_in_numeric_context(operand)?;
            }
        }
        Ok((
            self.numify_undefined_operand(left)?,
            self.numify_undefined_operand(right)?,
        ))
    }

    // Cost: O(1), plus a user class's `Numeric` call.
    fn numify_undefined_operand(&mut self, value: Value) -> Result<Value, RuntimeError> {
        if value.is_nil() {
            return self.raise_resumable_warning("Use of Nil in numeric context", Value::int(0));
        }
        let number = self.warn_uninitialized_numeric(value, None)?;
        // A user `Numeric` may itself answer a type object.
        if is_undefined_operand(&number) {
            return self.call_method_with_values(number, "Numeric", Vec::new());
        }
        Ok(number)
    }

    /// `.sum` of a list with an undefined element, or of a type object.
    /// `None` for every other call.
    // Cost: O(1) unless `method` is `sum`; else O(e), e = elements.
    pub(crate) fn undefined_sum(
        &mut self,
        target: &Value,
        method: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        if method != "sum" || !args.is_empty() {
            return None;
        }
        if let ValueView::Package(name) = target.view() {
            let name = name.resolve();
            return (name != "Mu" && Interpreter::is_builtin_type(&name)).then(|| {
                Err(make_multi_no_match_error_detailed(
                    method,
                    &crate::value::user_facing_type_name(&name),
                    false,
                    "",
                    &[],
                ))
            });
        }
        if let ValueView::Array(..) = target.view() {
            if !list_aggregate::has_undefined_addend(target) {
                return None;
            }
        } else if !target.is_seq_value() {
            return None;
        }
        let items = crate::runtime::utils::value_to_list_for_receiver(target);
        if !items.iter().any(is_undefined_operand) {
            return None;
        }
        Some(self.sum_with_undefined(&items))
    }

    /// The routine form, `sum(@a)` / `sum(Any, 1)`.
    // Cost: O(1) unless the routine is `sum`; else O(e), e = elements.
    pub(super) fn undefined_sum_sub(
        &mut self,
        name: Symbol,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        if name != crate::sym!("sum") {
            return None;
        }
        if let [only] = args {
            if only.is_nil() {
                return Some(Err(make_multi_no_match_error_detailed(
                    "sum",
                    "Nil",
                    false,
                    "",
                    &[],
                )));
            }
            return self.undefined_sum(only, "sum", &[]);
        }
        if !args.iter().any(is_undefined_operand) {
            return None;
        }
        Some(self.sum_with_undefined(args))
    }

    // Cost: O(e) additions, e = |items|.
    fn sum_with_undefined(&mut self, items: &[Value]) -> Result<Value, RuntimeError> {
        list_aggregate::validate_sum_items(items)?;
        let plus = crate::compiled_operator::InfixShape::lower("+");
        let mut total = Value::int(0);
        for item in items {
            total = self.eval_infix_leaf(plus.as_ref(), &total, item)?;
        }
        Ok(total)
    }
}
