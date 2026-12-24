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
        let resolved_index = (is_positional
            && crate::vm::vm_var_assign_ops::index_has_code(idx))
        .then(|| self.resolve_whatever_index_for_target(idx.clone(), Some(object)));
        let idx = resolved_index.as_ref().unwrap_or(idx);
        if is_positional
            && let Some(result) = self.assign_slice_through_assign_pos(object, idx, val)
        {
            return Some(result);
        }
        let idx_arg = match idx.view() {
            ValueView::Array(items, _) if items.len() == 1 => items[0].clone(),
            _ => idx.clone(),
        };
        // `postcircumfix:<[ ]>` hands `ASSIGN-POS` the subscript as an `Int`
        // (`@o[2.9] = v` calls `ASSIGN-POS(2, v)`), as it does for `AT-POS`.
        let idx_arg = if is_positional {
            crate::vm::vm_positional_index_key::positional_index_as_int(idx_arg)
        } else {
            idx_arg
        };
        Some(self.try_compiled_method_or_interpret(
            object.clone(),
            method,
            vec![idx_arg, val.clone()],
        ))
    }

    /// A slice assignment to an object with its own `ASSIGN-POS`
    /// (`@o[1, 2] = a, b`): one call per index, each taking the next value
    /// (`Nil` past the end). `None` unless `idx` is a list of other than one
    /// index.
    // Cost: O(n) calls, n = indices.
    pub(crate) fn assign_slice_through_assign_pos(
        &mut self,
        object: &Value,
        idx: &Value,
        val: &Value,
    ) -> Option<Result<Value, RuntimeError>> {
        let idx = idx.deref_container().descalarize().clone();
        let indices: Vec<Value> = match idx.view() {
            ValueView::Array(items, _) if items.len() != 1 => items.iter().cloned().collect(),
            ValueView::Seq(items) if items.len() != 1 => items.iter().cloned().collect(),
            _ => return None,
        };
        let mut values = crate::value::to_list::value_to_list(val).into_iter();
        let mut results = Vec::with_capacity(indices.len());
        for i in indices {
            let v = values.next().unwrap_or(Value::NIL);
            // One index through the single-index protocol call above.
            match self.assign_through_subscript_protocol(object, &i, &v, true) {
                Some(Ok(r)) => results.push(r),
                Some(Err(e)) => return Some(Err(e)),
                None => return None,
            }
        }
        Some(Ok(Value::array(results)))
    }
}
