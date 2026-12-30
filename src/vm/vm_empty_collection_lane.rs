//! `new` without arguments on the type objects of the setting's own `Hash`
//! and `Array` (`Hash.new`, `$value.WHAT.new`), built before the method call's
//! general path looks for a user method of the name along the ancestors.

use super::*;

impl Interpreter {
    /// The empty collection, with the receiver taken off the stack; `None`
    /// leaves the call to the general path.
    // Cost: O(1).
    pub(super) fn try_empty_collection_lane(
        &mut self,
        method_sym: crate::symbol::Symbol,
        arity: u32,
        modifier_idx: Option<u32>,
        quoted: bool,
    ) -> Option<Result<Value, RuntimeError>> {
        if arity != 0
            || method_sym != crate::symbol::wk::new_method()
            || modifier_idx.is_some()
            || quoted
            || self.accessor_ref().get()
        {
            return None;
        }
        let class = match self.stack.last()?.view() {
            ValueView::Package(class)
                if class == crate::sym!("Hash") || class == crate::sym!("Array") =>
            {
                class
            }
            _ => return None,
        };
        if self.types.user_declared_classes.contains(class.as_str())
            || self.types.registry().method_sym_ever_wrapped(method_sym)
            || self.types.find_method_on(class)
            || self.has_user_method_sym(class.as_str(), method_sym)
        {
            return None;
        }
        let made = self.try_native_aggregate_construct_for_package(class, &[])?;
        self.stack.pop();
        self.dispatch.call_arg_source_slots.clear();
        self.dispatch.set_pending_call_arg_sources(None);
        Some(made)
    }
}
