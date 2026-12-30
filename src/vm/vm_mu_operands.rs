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
        if value.is_package_value() && crate::sym_in!(name, "Mu" | "Junction") {
            return true;
        }
        self.types.user_declared_classes.contains(name.as_str())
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
