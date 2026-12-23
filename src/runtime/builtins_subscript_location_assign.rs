//! `X<k> = v` / `X[i] = v` through an object that serves the subscript
//! protocol itself, for a receiver reached through an expression or a chain.
use super::*;
use crate::value::ValueView;

impl Interpreter {
    /// Store `val` at `target{idx}` / `target[idx]` when `target` is an object
    /// (a class instance, or one with a role mixed in) that implements the
    /// subscript protocol: its `ASSIGN-KEY`/`ASSIGN-POS` if it has one, else
    /// the location its rw `AT-KEY`/`AT-POS` hands back (an `is rw` accessor
    /// returning a `Proxy`, Red's JSON items), else what its `AT-KEY`/`AT-POS`
    /// answered. `None` leaves every other target to the container paths.
    // Cost: O(1) to decline; otherwise one method resolution plus the call(s).
    pub(crate) fn assign_through_object_location(
        &mut self,
        target: &Value,
        idx: &Value,
        val: &Value,
        is_positional: bool,
    ) -> Option<Result<(), RuntimeError>> {
        let object = target.deref_container();
        let object = object.descalarize();
        if !matches!(
            object.view(),
            ValueView::Instance { .. } | ValueView::Mixin(..)
        ) {
            return None;
        }
        if let Some(result) = self.assign_through_subscript_protocol(object, idx, val, is_positional)
        {
            return Some(result.map(|_| ()));
        }
        let accessor = self.object_subscript_accessor(object, is_positional)?;
        // A `handles <AT-KEY>` forwarder answers its delegate's element as a
        // plain value; the store goes through the delegate's own element
        // container, as the variable-rooted `$obj{k} = v` does.
        if let ValueView::Instance { class_name, .. } = object.view() {
            let delegates = match self.resolve_method_with_owner(
                class_name.as_str(),
                accessor,
                std::slice::from_ref(idx),
            ) {
                Ok(resolved) => resolved.is_some_and(|(_, def)| def.delegation.is_some()),
                Err(e) => return Some(Err(e)),
            };
            if delegates {
                return Some(
                    self.assign_method_lvalue_with_values(
                        None,
                        object.clone(),
                        accessor,
                        vec![idx.clone()],
                        val.clone(),
                        false,
                    )
                    .map(|_| ()),
                );
            }
        }
        let location =
            match self.call_method_with_values(object.clone(), accessor, vec![idx.clone()]) {
                Ok(location) => location,
                Err(e) => return Some(Err(e)),
            };
        if let Some(assigned) = self.assign_lvalue_container(&location, val.clone()) {
            return Some(assigned.map(|_| ()));
        }
        // An accessor that is not rw answered a value (#23408).
        let ValueView::Instance { class_name, .. } = object.view() else {
            return None;
        };
        self.types.instance_is_plain_user_object(class_name.as_str())
            .then(|| self.assign_to_accessor_value(location, val.clone()).map(|_| ()))
    }
}
