//! One step of `@objects».name`, and the text an object has as an element of
//! a joined list, answered by what the plain call `$object.name` replays.
//!
//! The hyper loop and `join` send an element that is an object through the
//! interpreter's whole method dispatch. For an object of a user class the two
//! usual answers are already decided per `(class, name)`: the generated
//! accessor's read ([`Interpreter::try_plain_accessor_value`]) and the user
//! method's call plan ([`Interpreter::try_internal_method_plan_call`]). Both
//! refuse a wrapped method and a class with its own `^find_method`.

use super::*;
use crate::symbol::Symbol;

impl Interpreter {
    /// What `item.method_sym` answers when `item`, in a container or not, is an
    /// object that the hyper does not descend into, and `method_sym` a public
    /// accessor, a user method of its class or `Mu.clone`. `None`, with nothing run, when
    /// the hyper loop's own dispatch must decide.
    // Cost: O(1) lookups, plus the read or the call.
    pub(super) fn hyper_object_step(
        &mut self,
        item: &Value,
        method_sym: Symbol,
    ) -> Option<Result<Value, RuntimeError>> {
        let held;
        let object = if item.is_container_ref() {
            held = item.deref_container();
            &held
        } else {
            item
        };
        // An object that iterates is walked, not called.
        if !object.is_instance_value() || object.is_iterable_instance() {
            return None;
        }
        self.try_plain_accessor_value(object, method_sym)
            .or_else(|| self.try_internal_method_plan_call(method_sym, object))
            .or_else(|| self.try_clone_instance_lane(object, method_sym, &[]))
            .inspect(|_| {
                crate::vm::vm_stats::record_dispatch_entry_outcome("hypermethodcall", "object")
            })
    }

    /// `object.Str` for an element of a list being joined. `None`, with
    /// nothing run, when the general method call must answer.
    // Cost: O(1) lookups, plus the call.
    pub(crate) fn joined_object_str(
        &mut self,
        object: &Value,
    ) -> Option<Result<Value, RuntimeError>> {
        let str_sym = crate::sym!("Str");
        if let Some(result) = self.try_internal_method_plan_call(str_sym, object) {
            return Some(result);
        }
        let ValueView::Instance { class_name, .. } = object.view() else {
            return None;
        };
        if self.types.find_method_on(class_name) || self.has_user_method(class_name.as_str(), "Str")
        {
            return None;
        }
        self.try_native_method(object, str_sym, &[])
    }
}
