//! A role-mixed type object in string context (`Int but R`, #20654).
//!
//! A `but` mixin over a type object is still a type object: rakudo
//! stringifies it to `""` with the uninitialized-value warning, naming the
//! composed type (`Use of uninitialized value $t of type Int+{R} in string
//! context.`). mutsu delegated `.Str` to the wrapped type object, which named
//! `Int`, and prefix `~` and interpolation rendered its gist, `(Int+{R})`.

use super::Interpreter;
use crate::value::{Value, ValueView};

impl Interpreter {
    /// The composed type name (`Int+{R}`) a role-mixed type object reports
    /// in the uninitialized-value warning of a string coercion. `None` for
    /// any other value, and for a mixed type object whose composition or
    /// base class supplies a `Str` or `Stringy` of its own, which the caller
    /// dispatches instead.
    // Cost: O(r + m), r = roles composed into the value, m = the base class's
    // MRO length for the user-method probes.
    pub(crate) fn mixed_type_object_str_warn_name(&mut self, value: &Value) -> Option<String> {
        // Tag-probed first: a lazy Match reaches the string coercions once per
        // capture, and `view()` would materialize it.
        if !value.is_mixin_value() {
            return None;
        }
        let ValueView::Mixin(inner, mixins) = value.view() else {
            return None;
        };
        let ValueView::Package(base) = inner.view() else {
            return None;
        };
        let is_role_mixin = mixins.keys().any(|k| k.starts_with("__mutsu_role__"));
        if !is_role_mixin
            || crate::value::types::allomorph_type_name(inner.as_ref(), mixins).is_some()
            || mixins.added_method("Str").is_some()
            || mixins.added_method("Stringy").is_some()
            || self.types.mixin_composes_method(value, "Str")
            || self.types.mixin_composes_method(value, "Stringy")
        {
            return None;
        }
        let base = base.resolve();
        if base == "Mu"
            || self.has_user_method(&base, "Str")
            || self.has_user_method(&base, "Stringy")
        {
            return None;
        }
        self.mixin_instance_type_name(value, inner, mixins).ok()
    }
}
