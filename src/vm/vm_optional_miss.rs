//! Deciding whether a `.?method` call missed on its own receiver.

use crate::runtime::Interpreter;
use crate::value::{RuntimeError, Value, ValueView};

impl Interpreter {
    /// Whether `error` is the optional call's own miss on `receiver`, which
    /// `.?` answers with `Nil`. A miss inside a method that was found
    /// propagates instead (#19113).
    ///
    /// The value-level check ([`RuntimeError::is_method_not_found_for_receiver`])
    /// knows the core type hierarchy only. A user class that inherits from a
    /// core type (`class B is Array`) dispatches a miss under the parent's
    /// name, and only the registry knows the receiver is one.
    // Cost: O(m), m = the receiver class's MRO length; for a receiver with
    // roles mixed in, that of `.^name`.
    pub(crate) fn optional_call_missed_receiver(
        &mut self,
        error: &RuntimeError,
        name: &str,
        receiver: &Value,
    ) -> bool {
        if error.is_invalid_qualifier_for(name) {
            return true;
        }
        if self.receiver_class_declares_missed_method(error, name, receiver) {
            return false;
        }
        if error.is_method_not_found_for_receiver(name, receiver) {
            return true;
        }
        if !error.is_method_not_found_for(name) {
            return false;
        }
        error.method_not_found_typename().is_some_and(|typename| {
            // A receiver with roles mixed in is named with them: `Sub+{R}`.
            if typename.contains("+{") {
                self.composed_type_name(receiver)
                    .is_some_and(|own| own == typename)
            } else {
                self.type_matches_value(&typename, receiver)
            }
        })
    }

    /// Whether the miss names another type than the receiver's own class
    /// while that class declares `name`: the receiver's lookup then found the
    /// method, so the miss came from inside its body (`class C { method
    /// close { Any.close } }; C.new.?close`, #22258) and is not `.?`'s to
    /// answer, even though the receiver also smartmatches the missed type.
    // Cost: O(1) amortized (the per-`(class, method)` user-method memo); a
    // memo miss walks the receiver class's MRO, O(m).
    fn receiver_class_declares_missed_method(
        &mut self,
        error: &RuntimeError,
        name: &str,
        receiver: &Value,
    ) -> bool {
        if !error.is_method_not_found_for(name) {
            return false;
        }
        let class = match receiver.descalarize().view() {
            ValueView::Instance { class_name, .. } => class_name,
            _ => return false,
        };
        error.method_not_found_typename().is_some_and(|typename| {
            // The error names a lexical class by its declared name.
            typename != class.as_str()
                && typename != crate::value::user_facing_type_name(class.as_str())
        }) && self.has_user_method_of(class, crate::symbol::Symbol::intern(name))
    }
}
