//! Caret metamethod dispatch for expression receivers.

use super::*;

impl Interpreter {
    /// Call the receiver's HOW with the original type as the first argument.
    /// The built-in HOW lane shares the guard used by the named-receiver path;
    /// a custom method still reaches the ordinary metaclass dispatcher.
    // Cost: O(a) to build the argument list, a = supplied arguments, plus the
    // selected metamethod's own cost.
    pub(super) fn dispatch_compiled_caret_meta(
        &mut self,
        target: Value,
        method: &str,
        meta_method: &str,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        // The HOW of the receiver is a reflection answer, not a method call.
        let how = loan_env!(self, dispatch_how(&target, &[]))?;
        let mut how_args = Vec::with_capacity(args.len() + 1);
        let type_target =
            crate::runtime::Interpreter::meta_call_type_target(&how, meta_method, &target);
        how_args.push(type_target);
        how_args.extend(args);
        if let Some(result) = loan_env!(
            self,
            try_builtin_how_meta_lane(&how, meta_method, &how_args)
        ) {
            return result;
        }
        // CARRIER: MOP dispatch through the receiver's HOW. See ledger §C.
        crate::vm::vm_stats::record_method_fallback(method);
        loan_env!(self, call_method_with_values(how, meta_method, how_args))
    }
}
