use super::*;

impl Interpreter {
    /// Interpreter-native `.iterator` construction, mirroring
    /// `Interpreter::dispatch_iterator_method`: an already-built `Iterator`
    /// instance returns itself; a `Seq` falls through (consumed-state tracking +
    /// `squish` env mutation are interpreter-owned); any other receiver builds an
    /// `Iterator` instance via the single `builtins::iterator_construct` impl.
    /// Returns `None` to fall through to the interpreter.
    pub(crate) fn try_native_iterator_construct(target: &Value, method: &str) -> Option<Value> {
        if method != "iterator" {
            return None;
        }
        // Already an Iterator instance: identity (interpreter's early return).
        if let ValueView::Instance { class_name, .. } = target.view()
            && class_name == crate::sym!("Iterator")
        {
            return Some(target.clone());
        }
        // An instance of a `Seq` subclass iterates the Seq it carries, which
        // the interpreter owns.
        if crate::builtins::native_base::seq_payload(target).is_some() {
            return None;
        }
        // Seq: consumed-state + `squish` env mutation are interpreter-owned.
        // HyperSeq/RaceSeq: single-iterator consumed-state is interpreter-owned too.
        if matches!(
            target.view(),
            ValueView::Seq(_) | ValueView::HyperSeq(_) | ValueView::RaceSeq(_)
        ) {
            return None;
        }
        Some(crate::builtins::iterator_construct::build_iterator_instance(target))
    }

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
