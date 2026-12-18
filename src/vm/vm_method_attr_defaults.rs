//! Registering a method call's attribute `is default(...)` values.
//!
//! A method body reads an attribute's default by its twigil names (`$!x`,
//! `$.x`, `@!x`, ...): `.VAR.default` and a `Nil` store resolve them through
//! the name-keyed `attr_var_defaults` table (`runtime_var_default`). Method
//! dispatch fills that table for the call's owner and receiver classes
//! before the body runs, and skips the work while the last registration for
//! the same class pair is still in effect (`attr_var_defaults_are_current`).
//!
//! Every frame that runs a method body does this through
//! [`Interpreter::register_method_attr_var_defaults`]: the fast binder, and a
//! planned call's lean and slot frames (`run_method_call_plan`), so a class
//! with defaulted attributes no longer has to leave the planned frames.
//! A method kernel (`vm_method_kernel`) needs none: its listed ops only read
//! attribute values, never a default.

use super::*;
use crate::vm::vm_method_dispatch::ATTR_ALIAS_META_PREFIX;

impl Interpreter {
    /// Register the `is default(...)` of every attribute in `attrs` for a
    /// call of a method declared by `owner_class` on a `receiver_class`
    /// instance, unless the registration for that pair is still current.
    /// `has_defaults` is `attr_default_classes` for the same pair; a pair
    /// with no defaults at all costs nothing.
    // Cost: O(1) expected while the pair's registration is current;
    // otherwise O(n), n = attributes of the instance.
    pub(super) fn register_method_attr_var_defaults(
        &mut self,
        owner_sym: Symbol,
        receiver_sym: Symbol,
        has_defaults: (bool, bool),
        attrs: &crate::value::InstanceAttrs,
    ) {
        if !(has_defaults.0 || has_defaults.1)
            || self
                .types
                .attr_var_defaults_are_current(owner_sym, receiver_sym)
        {
            return;
        }
        let (owner_class, receiver_class) = (owner_sym.as_str(), receiver_sym.as_str());
        let attr_names: Vec<&'static str> = attrs
            .as_map()
            .keys()
            .map(|k| k.as_str())
            .filter(|k| !k.contains('\0') && !k.starts_with(ATTR_ALIAS_META_PREFIX))
            .collect();
        for attr_name in attr_names {
            if let Some(def) =
                self.attr_default_for_call(owner_class, receiver_class, has_defaults, attr_name)
            {
                self.types.set_attr_var_defaults(attr_name, def);
            }
        }
        self.types
            .note_attr_var_defaults_current(owner_sym, receiver_sym);
    }
}
