//! Operands that are not `Any`: `Mu`, `Junction`, and the classes declared
//! `is Mu`. The infix operators take `Any`, so Rakudo has no candidate for them (`Mu eq "a"`, `3 === Mu`).

use crate::runtime::Interpreter;
use crate::runtime::undefined_numeric::routine_no_match;
use crate::value::{RuntimeError, Value, ValueView};

impl Interpreter {
    /// Whether `value` is a type object or an object of a type outside `Any`.
    /// A `Junction` value is not one: the operators thread over it.
    // Cost: O(1), plus the memoized type check of a user class.
    pub(crate) fn is_outside_any(&mut self, value: &Value) -> bool {
        let name = match value.view() {
            ValueView::Package(name) => name,
            ValueView::Instance { class_name, .. } => class_name,
            _ => return false,
        };
        if name == crate::sym!("Mu") || value.is_package_value() && name == crate::sym!("Junction")
        {
            return true;
        }
        self.types.user_declared_classes.contains(name.as_str())
            && !self.instance_matches_core_any(value)
            && !self.type_matches_value("Any", value)
    }

    /// `X::Multi::NoMatch` for `infix:<op>` when an operand is outside `Any`.
    // Cost: O(1), plus the memoized type check of a user class.
    pub(crate) fn refuse_outside_any(
        &mut self,
        op: &str,
        left: &Value,
        right: &Value,
    ) -> Result<(), RuntimeError> {
        if self.is_outside_any(left.descalarize()) || self.is_outside_any(right.descalarize()) {
            let name = if op.contains(['<', '>']) {
                format!("infix:«{op}»")
            } else {
                format!("infix:<{op}>")
            };
            return Err(routine_no_match(&name, &[left.clone(), right.clone()]));
        }
        Ok(())
    }

    /// [`Self::refuse_outside_any`] for `eqv`, which takes a type object of
    /// any kind, but not beside an object outside `Any`.
    // Cost: as `refuse_outside_any`; one operand is asked when both are of one
    // class.
    pub(crate) fn refuse_unlikenable(
        &mut self,
        left: &Value,
        right: &Value,
    ) -> Result<(), RuntimeError> {
        if of_one_class(left, right) && !self.is_outside_any(left.descalarize()) {
            return Ok(());
        }
        for operand in [left, right] {
            let operand = operand.descalarize();
            if !operand.is_package_value() && self.is_outside_any(operand) {
                return self.refuse_outside_any("eqv", left, right);
            }
        }
        Ok(())
    }

    /// [`Self::refuse_outside_any`] for a prefix operator.
    // Cost: O(1), plus the memoized type check of a user class.
    pub(crate) fn refuse_prefix_outside_any(
        &mut self,
        name: &str,
        operand: &Value,
    ) -> Result<(), RuntimeError> {
        if self.is_outside_any(operand.descalarize()) {
            return Err(routine_no_match(name, std::slice::from_ref(operand)));
        }
        Ok(())
    }

    /// [`Self::refuse_outside_any`] for `===`, which takes two type objects of
    /// any kind.
    // Cost: as `refuse_outside_any`.
    pub(crate) fn refuse_unidentifiable(
        &mut self,
        left: &Value,
        right: &Value,
    ) -> Result<(), RuntimeError> {
        if left.descalarize().is_package_value() && right.descalarize().is_package_value() {
            return Ok(());
        }
        self.refuse_outside_any("===", left, right)
    }
}

/// Whether both operands are objects of the same class.
// Cost: O(1).
pub(crate) fn of_one_class(left: &Value, right: &Value) -> bool {
    matches!(
        (left.descalarize().view(), right.descalarize().view()),
        (
            ValueView::Instance { class_name: a, .. },
            ValueView::Instance { class_name: b, .. },
        ) if a == b
    )
}
