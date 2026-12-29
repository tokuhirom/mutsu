//! Element assignment through an object's own subscript protocol.

use super::*;

impl Interpreter {
    /// `target[idx] = val` (or `target{idx} = val`) where `target` is an
    /// object that implements `ASSIGN-POS` / `ASSIGN-KEY` itself -- a class
    /// that declares it, or a role mixed into the object supplies it. Calls
    /// that method and answers `Some(result)`; `None` for any other target,
    /// leaving the caller's built-in container paths in place. A role that
    /// only `handles` the method forwards it to an attribute, and the mixin
    /// delegation path owns that write, so it is declined too.
    // Cost: O(1) to decline a non-object target; otherwise one method
    // resolution plus the call.
    pub(crate) fn assign_through_subscript_protocol(
        &mut self,
        target: &Value,
        idx: &Value,
        val: &Value,
        is_positional: bool,
    ) -> Option<Result<Value, RuntimeError>> {
        let method = if is_positional {
            "ASSIGN-POS"
        } else {
            "ASSIGN-KEY"
        };
        let object = target.deref_container();
        let object = object.descalarize();
        let dispatches = match object.view() {
            ValueView::Mixin(_, mixins) => {
                self.types.mixin_composes_method(object, method)
                    && self
                        .types
                        .delegated_mixin_attr_key(mixins, method)
                        .is_none()
            }
            ValueView::Instance { class_name, .. } => {
                self.has_user_method(class_name.as_str(), method)
            }
            _ => false,
        };
        if !dispatches {
            return None;
        }
        let resolved_index = (is_positional && crate::vm::vm_var_assign_ops::index_has_code(idx))
            .then(|| self.resolve_whatever_index_for_target(idx.clone(), Some(object)));
        let idx = resolved_index.as_ref().unwrap_or(idx);
        if let Some(result) = self.assign_slice_through_protocol(object, idx, val, is_positional) {
            return Some(result);
        }
        let idx_arg = match idx.view() {
            ValueView::Array(items, _) if items.len() == 1 => items[0].clone(),
            _ => idx.clone(),
        };
        // `postcircumfix:<[ ]>` hands `ASSIGN-POS` the subscript as an `Int`
        // (`@o[2.9] = v` calls `ASSIGN-POS(2, v)`), as it does for `AT-POS`.
        let idx_arg =
            if is_positional && !crate::vm::vm_positional_index_key::is_int_as_written(&idx_arg) {
                crate::vm::vm_positional_index_key::positional_index_as_int(idx_arg)
            } else {
                idx_arg
            };
        Some(self.call_protocol_method(
            object.clone(),
            Symbol::intern(method),
            vec![idx_arg, val.clone()],
        ))
    }

    /// A slice assignment to an object with its own `ASSIGN-KEY`/`ASSIGN-POS`:
    /// one call per key, each taking the next value (`Nil` past the end).
    /// A positional slice of an object with its own `AT-POS` writes into what
    /// that answers instead, as rakudo's does. `None` unless `idx` is a slice.
    // Cost: O(n) calls, n = keys.
    pub(crate) fn assign_slice_through_protocol(
        &mut self,
        object: &Value,
        idx: &Value,
        val: &Value,
        is_positional: bool,
    ) -> Option<Result<Value, RuntimeError>> {
        let keys = slice_subscript_keys(idx)?;
        if is_positional && let Some(read) = self.step_accessor(object, true) {
            return Some(self.store_into_accessor_answers(object, read, idx, val.clone()));
        }
        let mut values = crate::value::to_list::value_to_list(val).into_iter();
        let mut results = Vec::with_capacity(keys.len());
        for key in keys {
            let v = values.next().unwrap_or(Value::NIL);
            // One key through the single-key protocol call above.
            match self.assign_through_subscript_protocol(object, &key, &v, is_positional) {
                Some(Ok(r)) => results.push(r),
                Some(Err(e)) => return Some(Err(e)),
                None => return None,
            }
        }
        Some(Ok(Value::array(results)))
    }
}

/// The keys of a slice subscript; `None` for a single key, an itemized list and
/// the one-item list that `<k>` parses to among them.
// Cost: O(n), n = keys.
pub(crate) fn slice_subscript_keys(idx: &Value) -> Option<Vec<Value>> {
    let idx = idx.deref_container();
    if !crate::vm::vm_hyper_method_ops::hyper_subscript_index_is_slice(&idx) {
        return None;
    }
    if let ValueView::Array(items, _) = idx.view()
        && items.len() == 1
    {
        return None;
    }
    Some(crate::runtime::value_to_list(&idx))
}
