//! `Routine::WrapHandle.restore`, the handler of its row (ADR-11276 §9.160).

use super::*;

impl Interpreter {
    /// `Routine::WrapHandle.restore`: take the wrapper this handle stands for
    /// out of its routine's (or method candidate's) wrap chain. `True` the
    /// first time, `False` on every later call (raku).
    // Cost: O(w), w = wrappers in the chain.
    pub(crate) fn wrap_handle_restore(&mut self, attributes: &AttrMap) -> Result<Value, RuntimeError> {
        let handle_id = attributes
            .get("handle-id")
            .and_then(|v| v.as_int().map(|i| i as u64));
        // Method-candidate handle (`.^lookup(...).candidates[N].wrap(...)`):
        // ADR-0019 E10's "unwrap method-wrap leak" fix — this handle shape
        // used to carry no way to locate its `Registry::method_wrap_chains`
        // entry, so `.restore()` silently did nothing and still reported
        // success. See `method_wrap_handle_attrs` (`methods_sub.rs`).
        let method_candidate_key = attributes
            .get("wrap-class")
            .and_then(|v| v.as_str().map(str::to_string))
            .zip(
                attributes
                    .get("wrap-method")
                    .and_then(|v| v.as_str().map(str::to_string)),
            )
            .zip(
                attributes
                    .get("wrap-candidate-idx")
                    .and_then(|v| v.as_int().map(|i| i as usize)),
            );
        if let (Some(((cls, meth), idx)), Some(handle_id)) = (method_candidate_key, handle_id) {
            // A second `.restore()` on an already-restored handle is a
            // no-op that answers `False`, not an error (raku: `$h.restore`
            // is `True` once, `False` on every later call).
            // The handle keeps the method object it wrapped: a clone's wrap
            // is removed from the clone (ADR-21055 M1).
            let own = attributes
                .get("wrapped-sub")
                .map(|v| Self::unwrap_callable_mixin(v.clone()))
                .and_then(|v| match v.view() {
                    ValueView::Sub(data) => Some(data.routine_cell.clone()),
                    _ => None,
                });
            return Ok(Value::truth(self.types.registry_mut().remove_method_wrap(
                own.as_ref(),
                &cls,
                &meth,
                idx,
                handle_id,
            )));
        }
        // The routine's handle keeps the wrapped routine: the chain lives on
        // it (ADR-20889 W1), however long the handle outlives its scope.
        let wrapped = attributes
            .get("wrapped-sub")
            .map(|v| Self::unwrap_callable_mixin(v.clone()));
        if let (Some(wrapped), Some(handle_id)) = (wrapped, handle_id)
            && let ValueView::Sub(data) = wrapped.view()
        {
            let target = Value::sub_value(data.clone());
            let removed = self.edit_wrap_chain(&target, &data, |chain| {
                let before = chain.len();
                chain.retain(|(hid, _)| *hid != handle_id);
                chain.len() != before
            });
            // A second `.restore()` on an already-restored handle is a
            // no-op that answers `False`, not `True` again (raku).
            return Ok(Value::truth(removed));
        }
        Err(RuntimeError::new(
            "Invalid WrapHandle: missing wrapped routine or handle-id",
        ))
    
    }
}
