use super::*;

impl Interpreter {
    /// The Iterator protocol on a built-in `Iterator` instance, answered by the
    /// rows of the `Iterator` and `PredictiveIterator` roles found by their
    /// owner (ADR-11276 §9.126): the one implementation every dispatch path
    /// shares, which commits the advance through the instance's shared cell.
    /// `None` (fall through to the interpreter) for any other receiver or name.
    // Cost: O(1) to find the row; the row's own cost (see
    // `Interpreter::builtin_iterator_call`).
    pub(super) fn try_native_iterator(
        &mut self,
        target: &Value,
        method: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        // Only a built-in iterator: the other opaque shapes (an enum member whose
        // enum composes a role of its own) answer through the by-name dispatch.
        if !matches!(
            target.receiver_shape()?,
            crate::value::DispatchShape::Iterator | crate::value::DispatchShape::PredictiveIterator
        ) {
            return None;
        }
        let owners = crate::builtins::method_table::opaque_owners_of(target)?;
        let answer =
            crate::builtins::method_table::invoke_owner(self, owners, method, args, || {
                target.clone()
            });
        #[cfg(debug_assertions)]
        if answer.is_some() {
            super::vm_iterator_site_lane::note_native_iterator_answer();
        }
        answer
    }
}
