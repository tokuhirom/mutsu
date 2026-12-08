//! Caret metamethod dispatch for expression receivers.

use super::*;

impl Interpreter {
    /// Prepare a call to the receiver's HOW with its type as the first argument.
    // Cost: O(a) to build the argument list, a = supplied arguments, plus the
    // receiver's HOW lookup.
    pub(super) fn prepare_compiled_caret_meta(
        &mut self,
        target: &Value,
        meta_method: &str,
        args: Vec<Value>,
    ) -> Result<(Value, Vec<Value>), RuntimeError> {
        // The HOW of the receiver is a reflection answer, not a method call.
        let how = loan_env!(self, dispatch_how(target, &[]))?;
        let mut how_args = Vec::with_capacity(args.len() + 1);
        let type_target =
            crate::runtime::Interpreter::meta_call_type_target(&how, meta_method, target);
        how_args.push(type_target);
        how_args.extend(args);
        Ok((how, how_args))
    }
}
