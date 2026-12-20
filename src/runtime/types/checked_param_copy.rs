use super::*;

impl Interpreter {
    /// The compiled method binder checks the original argument, then copies
    /// an `@`/`%` parameter's aggregate, just as the general binder does. An aggregate constraint
    /// describes the argument's container type, not each copied element.
    // Cost: O(n + c), n = copied container elements, c = parameter type check cost.
    pub(crate) fn checked_method_param_copy(
        &mut self,
        pd: &ParamDef,
        value: Value,
        predicate_verified: bool,
    ) -> Result<Value, RuntimeError> {
        let value = self.check_and_coerce_param_type(pd, value, None, None, predicate_verified, false)?;
        Ok(if pd.name.starts_with(['@', '%']) {
            value.deitemize_for_sigil_bind().into_param_copy(pd.name.chars().next().unwrap())
        } else {
            // A `$` copy is a fresh Scalar holding the same Array or Hash,
            // as in rakudo (#22954).
            value
        })
    }
}
